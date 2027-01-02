"""Rollback and rollout order for comin.

Rollback: confirm a healthy system, undo an unhealthy one. Order: a server waits until the ones
before it run the same commit and are healthy.

comin activates a new system without making it the boot default. "Confirmed" means the system
profile, which is the boot default. deploy-rs writes the same profile, so its deploys are
confirmed from the start.

`Guard` takes the decisions, `Host` is everything it can see or do on the machine. The tests
replace `Host` with a fake one.
"""

import argparse
import fcntl
import json
import os
import subprocess
import sys
import time
from collections.abc import Callable, Mapping
from dataclasses import asdict, dataclass
from datetime import datetime
from pathlib import Path
from typing import IO, Any, Protocol

PROFILE = Path("/nix/var/nix/profiles/system")
COMIN_STORE = Path("/var/lib/comin/store.json")
REJECTED_UNIT = "comin-guard-rejected.service"

CHECK_INTERVAL = 10  # seconds
PASSES_NEEDED = 3  # in a row, so a unit that crashes soon after its start is noticed

# switch-to-configuration activated the system, but a unit is failed, even one that already was.
UNITS_FAILED = "exit status 4"
# comin's own message, internal/store/store.go.
INTERRUPTED = "comin stopped before the deployment finished"

# No host key check: only public data is sent and read. The servers find each other by tailnet
# address, and WireGuard already proves who answers there.
SSH_OPTIONS = (
    "IdentitiesOnly=yes",
    "BatchMode=yes",
    "ConnectTimeout=5",
    "StrictHostKeyChecking=no",
    "UserKnownHostsFile=/dev/null",
    "LogLevel=ERROR",
)
SSH_FLAGS = [word for option in SSH_OPTIONS for word in ("-o", option)]


@dataclass(frozen=True)
class Config:
    """Written by rollback-guard.n.nix."""

    units: list[str]
    internet_urls: list[str]
    peers: list[str]  # user@address of the other servers
    earlier: list[str]  # the peers that must run a commit before this server
    own_login: str  # user@address the peers log in to
    ssh_key: str
    check_timeout: int
    trial_timeout: int


@dataclass(frozen=True)
class Deploy:
    """What comin tells its postDeploymentCommand."""

    system: str
    failed: bool
    error: str
    commit: str


@dataclass(frozen=True)
class Generation:
    """A commit that comin has evaluated. `system` is empty if that failed."""

    commit: str
    system: str
    testing: bool  # from this server's own testing branch
    problem: str = ""  # why comin has no system to deploy: it runs no hook then


@dataclass(frozen=True)
class Report:
    """What a server tells the next ones about the last commit it has seen."""

    commit: str
    settled: bool  # it runs that commit, confirmed, or the commit changes nothing there


@dataclass(frozen=True)
class Rejection:
    reason: str
    system: str
    commit: str
    date: str
    confirmed: str  # the confirmed system at that time

    def __str__(self) -> str:
        return f"{self.reason}\nsystem: {self.system}\ncommit: {self.commit}\ndate: {self.date}"


class HostApi(Protocol):
    # Systems, as store paths.
    def current_system(self) -> str: ...
    def confirmed_system(self) -> str: ...
    def bootable_systems(self) -> set[str]: ...

    # Changes.
    def switch_to_confirmed(self) -> None: ...
    def make_boot_default(self, system: str) -> bool: ...
    def reboot(self) -> None: ...

    # Health.
    def unit_active(self, unit: str) -> bool: ...
    def failed_units(self) -> set[str] | None: ...
    def url_answers(self, url: str) -> bool: ...
    def on_tailnet(self) -> bool: ...
    def reachable_from(self, peer: str) -> bool: ...
    def switch_running(self) -> bool: ...

    # State.
    def rejection(self) -> Rejection | None: ...
    def save_rejection(self, rejection: Rejection) -> None: ...
    def clear_rejection(self) -> None: ...
    def report_rejection(self) -> None: ...
    def failed_before(self) -> set[str]: ...
    def save_failed_before(self, units: set[str]) -> None: ...
    def trial_start(self) -> float | None: ...
    def save_trial_start(self, uptime: float | None) -> None: ...
    def set_busy(self, busy: bool) -> None: ...
    def is_busy(self) -> bool: ...
    def on_hold(self) -> bool: ...

    # Rollout.
    def last_generation(self) -> Generation | None: ...
    def take_interrupted_deploy(self) -> Deploy | None: ...
    def waiting_generation(self) -> Generation | None: ...
    def accept_waiting(self) -> None: ...
    def publish(self, report: Report) -> None: ...
    def report_of(self, peer: str) -> Report | None: ...

    def uptime(self) -> float: ...
    def sleep(self, seconds: float) -> None: ...


class Guard:
    def __init__(self, config: Config, host: HostApi, log: Callable[[str], None] = print) -> None:
        self.config = config
        self.host = host
        self.log = log

    # After a deploy

    def deployed(self, deploy: Deploy) -> None:
        """comin has finished a deploy: confirm the new system or undo it."""
        self.host.set_busy(True)
        try:
            self._judge(deploy)
        finally:
            self.host.set_busy(False)
        self._publish()

    def _judge(self, deploy: Deploy) -> None:
        current = self.host.current_system()
        confirmed = self.host.confirmed_system()

        if deploy.failed and self.host.switch_running():
            # Only one switch can run at a time, and comin's has ended.
            self._reject("another deploy was running", deploy)
            self.host.report_rejection()
        elif deploy.failed and not deploy.error.endswith(UNITS_FAILED):
            self._roll_back(f"activation failed: {deploy.error}", deploy)
        elif deploy.system == confirmed:
            self.host.clear_rejection()
        elif current != deploy.system:
            # comin activates nothing when NixOS forbids changing something live (switch inhibitors).
            self._reject("needs a reboot: deploy it with deploy-rs, activated on the next boot", deploy)
            self.host.report_rejection()
        else:
            self.log(f"checking {current}")
            problem = self.wait_until_healthy()
            if (self.host.current_system(), self.host.confirmed_system()) != (current, confirmed):
                self.log("another deploy took over: leaving it alone")
            elif problem is None:
                self._confirm(deploy)
            else:
                self._roll_back(problem, deploy)

    def _confirm(self, deploy: Deploy) -> None:
        if self.host.make_boot_default(deploy.system):
            self.host.clear_rejection()
            self.log(f"confirmed {deploy.system}")
        else:
            self._roll_back("the boot loader could not be updated", deploy)

    def _roll_back(self, reason: str, deploy: Deploy) -> None:
        self._reject(reason, deploy)
        self.log(f"switching back to {self.host.confirmed_system()}")
        self.host.switch_to_confirmed()
        problem = self.wait_until_healthy()
        if problem is None:
            self.host.report_rejection()
        else:
            self.log(f"still unhealthy after switching back ({problem}): rebooting")
            self.host.reboot()

    def _reject(self, reason: str, deploy: Deploy) -> None:
        self.log(reason)
        date = datetime.now().astimezone().isoformat(timespec="seconds")
        confirmed = self.host.confirmed_system()
        self.host.save_rejection(Rejection(reason, deploy.system, deploy.commit, date, confirmed))

    # Health

    def find_problem(self) -> str | None:
        """The first failed check, or None when all pass."""
        for unit in self.config.units:
            if not self.host.unit_active(unit):
                return f"{unit} is not active"
        failed = self.host.failed_units()
        if failed is None:
            return "systemd doesn't answer"
        new_failures = failed - self.host.failed_before()
        if new_failures:
            return f"newly failed units: {' '.join(sorted(new_failures))}"
        if not any(self.host.url_answers(url) for url in self.config.internet_urls):
            return "no internet access"
        if not self.host.on_tailnet():
            return "not connected to the tailnet"
        # The way back in, with the servers' shared key. Your own key and root's are not tested.
        if not any(self.host.reachable_from(peer) for peer in self.config.peers):
            return "no other server can log in to this one over SSH"
        return None

    def wait_until_healthy(self) -> str | None:
        """None once every check passed several times in a row, else the last problem."""
        deadline = self.host.uptime() + self.config.check_timeout
        problem: str | None = None
        passes = 0
        while self.host.uptime() < deadline:
            found = self.find_problem()
            if found is None:
                passes += 1
                if passes == PASSES_NEEDED:
                    return None
            else:
                passes = 0
                problem = found
            self.host.sleep(CHECK_INTERVAL)
        return problem or "the health checks took too long"

    # Every minute

    def watch(self) -> None:
        """Undo what comin left unfinished, and reboot if the host stays unconfirmed or stuck."""
        if not (self.host.on_hold() or self.host.is_busy() or self.host.switch_running()):
            interrupted = self.host.take_interrupted_deploy()
            if interrupted is not None:
                self.host.set_busy(True)
                try:
                    self._roll_back("comin stopped during the switch", interrupted)
                finally:
                    self.host.set_busy(False)
                return

        trial = self._trial()
        if trial is None:
            self.host.save_trial_start(None)
            if not self.host.is_busy():
                self._watch_confirmed()
            return
        if self.host.on_hold():
            return

        now = self.host.uptime()
        start = self.host.trial_start()
        if start is None:
            self.host.save_trial_start(now)
        elif now - start >= self.config.trial_timeout:
            reason = (
                f"not confirmed within {self.config.trial_timeout} s: "
                f"rebooting into {self.host.confirmed_system()}"
            )
            self._reject(reason, Deploy(trial, failed=True, error="", commit="unknown"))
            self.host.reboot()

    def _watch_confirmed(self) -> None:
        """Between deploys: during one, its failures must not become the baseline."""
        failed = self.host.failed_units()
        if failed is not None:
            self.host.save_failed_before(failed)

        last = self.host.last_generation()
        self._publish()

        rejection = self.host.rejection()
        if last is not None and last.problem and (rejection is None or rejection.commit != last.commit):
            self._reject(last.problem, Deploy(last.system, failed=True, error="", commit=last.commit))
            rejection = self.host.rejection()
        if rejection is None:
            return
        current = self.host.current_system()
        confirmed = self.host.confirmed_system()
        runs_last_commit = last is not None and last.system == current == confirmed
        if runs_last_commit or current == confirmed != rejection.confirmed:
            self.host.clear_rejection()  # solved by a later commit or with deploy-rs
        else:
            self.host.report_rejection()

    def _trial(self) -> str | None:
        # A switch that hangs may have stopped the network before it changed the current system.
        if self.host.switch_running():
            return "unfinished switch"
        current = self.host.current_system()
        return None if current in self.host.bootable_systems() else current

    # Rollout order

    def _publish(self) -> None:
        last = self.host.last_generation()
        if last is not None:
            settled = last.system == self.host.current_system() == self.host.confirmed_system()
            self.host.publish(Report(last.commit, settled))

    def gate(self) -> None:
        """Let comin build and deploy the waiting commit once every earlier server has settled on it.

        All of them, not only the previous one: that one may have had nothing to change.
        """
        waiting = self.host.waiting_generation()
        if waiting is None:
            return
        if not waiting.testing:
            for peer in self.config.earlier:
                if self.host.report_of(peer) != Report(waiting.commit, settled=True):
                    self.log(f"{waiting.commit} waits for {peer}")
                    return
        if self.host.waiting_generation() != waiting:
            return  # replaced while the servers answered
        self.log(f"{waiting.commit} may be deployed")
        self.host.accept_waiting()

    def status(self) -> None:
        self.log(f"current:   {self.host.current_system()}")
        self.log(f"confirmed: {self.host.confirmed_system()}")
        rejection = self.host.rejection()
        if rejection is not None:
            self.log(f"rejected:\n{rejection}")


class Host:
    """The real machine."""

    def __init__(
        self,
        config: Config,
        state: Path = Path("/var/lib/comin-guard"),  # persisted
        run: Path = Path("/run/comin-guard"),
    ) -> None:
        self.config = config
        self.rejected_file = state / "rejected"
        self.interrupted_file = state / "interrupted"  # the last one that was undone
        self.failed_before_file = run / "failed-before"
        self.trial_file = run / "trial"
        self.busy_file = run / "busy"
        self.busy_lock: IO[str] | None = None
        self.hold_file = run / "hold"
        self.report_file = run / "report.json"

    def prepare(self) -> None:
        self.rejected_file.parent.mkdir(parents=True, exist_ok=True)
        self.trial_file.parent.mkdir(parents=True, exist_ok=True)

    @staticmethod
    def _run(*command: str | Path, timeout: float | None = None) -> bool:
        return subprocess.run(command, timeout=timeout, stdin=subprocess.DEVNULL).returncode == 0

    @staticmethod
    def _output(*command: str, timeout: float = 30) -> str | None:
        """stdout of the command, or None when it fails or takes too long."""
        try:
            done = subprocess.run(
                command,
                timeout=timeout,
                stdin=subprocess.DEVNULL,
                stdout=subprocess.PIPE,
                stderr=subprocess.DEVNULL,
                text=True,
            )
        except subprocess.TimeoutExpired:
            return None
        return done.stdout if done.returncode == 0 else None

    # Systems

    @staticmethod
    def _system_of(path: Path) -> str:
        """The real system behind a path: deploy-rs wraps it in a directory of links."""
        return str((path / "nixos-version").resolve(strict=True).parent)

    def current_system(self) -> str:
        return self._system_of(Path("/run/current-system"))

    def confirmed_system(self) -> str:
        return self._system_of(PROFILE)

    def bootable_systems(self) -> set[str]:
        generations = PROFILE.parent.glob(f"{PROFILE.name}-*-link")
        return {self._system_of(p) for p in (Path("/run/booted-system"), PROFILE, *generations)}

    # Changes

    def switch_to_confirmed(self) -> None:
        if not self._run(PROFILE / "bin/switch-to-configuration", "test"):
            print("switching back reported errors")

    def make_boot_default(self, system: str) -> bool:
        """On failure, the previous system stays the boot default."""
        previous = PROFILE.resolve(strict=True)
        if self._set_boot_default(Path(system)):
            return True
        if not self._set_boot_default(previous):
            print("could not restore the boot entries")
        return False

    def _set_boot_default(self, system: Path) -> bool:
        return self._run("nix-env", "--profile", PROFILE, "--set", system) and self._run(
            system / "bin/switch-to-configuration", "boot"
        )

    def reboot(self) -> None:
        self._run("systemctl", "reboot")

    # Health

    def unit_active(self, unit: str) -> bool:
        return self._output("systemctl", "is-active", unit) is not None

    def failed_units(self) -> set[str] | None:
        # A service that crashes and restarts forever never counts as failed.
        states = "--state=failed,auto-restart"
        listed = self._output("systemctl", "list-units", states, "--plain", "--no-legend")
        if listed is None:
            return None
        return {line.split()[0] for line in listed.splitlines() if line.strip()} - {REJECTED_UNIT}

    def url_answers(self, url: str) -> bool:
        command = ("curl", "--silent", "--fail", "--location", "--max-time", "10", "--output", "/dev/null")
        return self._output(*command, url) is not None

    def on_tailnet(self) -> bool:
        try:
            status = json.loads(self._output("tailscale", "status", "--json", timeout=10) or "{}")
        except json.JSONDecodeError:
            return False
        return status.get("BackendState") == "Running" and bool((status.get("Self") or {}).get("Online"))

    def reachable_from(self, peer: str) -> bool:
        """Ask another server to log in to this one."""
        login_back = ["ssh", "-n", "-i", ".ssh/id_ed25519", *SSH_FLAGS, self.config.own_login, "true"]
        return self._ssh(peer, " ".join(login_back)) is not None

    def _ssh(self, peer: str, command: str) -> str | None:
        return self._output("ssh", "-i", self.config.ssh_key, *SSH_FLAGS, peer, command)

    def switch_running(self) -> bool:
        return self._output("pgrep", "--full", "bin/switch-to-configuration (test|switch)") is not None

    # State

    @staticmethod
    def _read(path: Path) -> str | None:
        return path.read_text() if path.exists() else None

    def rejection(self) -> Rejection | None:
        text = self._read(self.rejected_file)
        return Rejection(**json.loads(text)) if text else None

    def save_rejection(self, rejection: Rejection) -> None:
        self.rejected_file.write_text(json.dumps(asdict(rejection)))
        os.sync()  # a reboot may follow

    def clear_rejection(self) -> None:
        self.rejected_file.unlink(missing_ok=True)
        self._output("systemctl", "reset-failed", REJECTED_UNIT)

    def report_rejection(self) -> None:
        """Make the unit fail, which Grafana reports."""
        if self._output("systemctl", "is-failed", REJECTED_UNIT) is None:
            self._output("systemctl", "start", REJECTED_UNIT)

    def failed_before(self) -> set[str]:
        return set((self._read(self.failed_before_file) or "").split())

    def save_failed_before(self, units: set[str]) -> None:
        self.failed_before_file.write_text("\n".join(sorted(units)))

    def trial_start(self) -> float | None:
        text = self._read(self.trial_file)
        return float(text) if text else None

    def save_trial_start(self, uptime: float | None) -> None:
        if uptime is None:
            self.trial_file.unlink(missing_ok=True)
        else:
            self.trial_file.write_text(str(uptime))

    def set_busy(self, busy: bool) -> None:
        """A lock, not a marker file: it ends with the process, even a killed one."""
        if busy:
            self.busy_lock = self.busy_file.open("w")
            fcntl.flock(self.busy_lock, fcntl.LOCK_EX)
        elif self.busy_lock is not None:
            self.busy_lock.close()
            self.busy_lock = None

    def is_busy(self) -> bool:
        with self.busy_file.open("w") as lock:
            try:
                fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
            except BlockingIOError:
                return True
        return False

    def on_hold(self) -> bool:
        return self.hold_file.exists()

    # Rollout

    def _comin_status(self) -> Any:
        """None while comin starts. Its store file misses commits that it hasn't deployed."""
        status = self._output("comin", "status", "--json")
        return json.loads(status) if status else None

    def last_generation(self) -> Generation | None:
        return last_generation(self._comin_status())

    def take_interrupted_deploy(self) -> Deploy | None:
        """A deploy during which comin died. Returned once."""
        found = self._unfinished_deployment()
        if found is None or found["uuid"] == self._read(self.interrupted_file):
            return None
        status = self._comin_status()
        # Without an answer, comin is starting, or it is down for good.
        deploying = status["deployer"]["is_deploying"] if status else self.unit_active("comin.service")
        if deploying or self._unfinished_deployment() != found:
            return None
        self.interrupted_file.write_text(found["uuid"])
        os.sync()
        generation = as_generation(found["generation"])
        return Deploy(generation.system, failed=True, error="", commit=generation.commit)

    @staticmethod
    def _unfinished_deployment() -> Any:
        return unfinished_deployment(json.loads(COMIN_STORE.read_text())) if COMIN_STORE.exists() else None

    def waiting_generation(self) -> Generation | None:
        return waiting_generation(self._comin_status())

    def accept_waiting(self) -> None:
        self._run("comin", "confirmation", "accept")

    def publish(self, report: Report) -> None:
        # Replaced in one step: another server may be reading it.
        new = self.report_file.with_suffix(".new")
        new.write_text(json.dumps(asdict(report)))
        new.chmod(0o644)
        new.replace(self.report_file)

    def report_of(self, peer: str) -> Report | None:
        return parse_report(self._ssh(peer, f"cat {self.report_file}"))

    # Time. Not the clock: time sync can move it.

    def uptime(self) -> float:
        return time.monotonic()

    def sleep(self, seconds: float) -> None:
        time.sleep(seconds)


def find_generation(store: Any, uuid: str) -> Any:
    # comin forgets a generation once newer ones are built, but keeps it in its deployment.
    known = store["generations"] + [d["generation"] for d in store["deployments"]]
    return next(g for g in known if g["uuid"] == uuid)


def as_generation(raw: Any) -> Generation:
    git = raw["source"]["git"]
    problem = ""
    if raw.get("eval_status") == "failed":
        problem = f"evaluation failed, 'systemctl restart comin' tries again: {raw.get('eval_err')}"
    elif raw.get("build_status") == "failed":
        problem = f"build failed: {raw.get('build_err')}"
    return Generation(
        git["selected_commit_id"], raw["out_path"], bool(git["selected_branch_is_testing"]), problem
    )


def unfinished_deployment(store: Any) -> Any:
    """comin's newest deployment, if comin didn't finish it."""
    newest = max(store["deployments"], key=lambda d: d.get("created_at") or "", default=None)
    if newest is None:
        return None
    # comin marks it as failed when it starts again, but may save that much later.
    unfinished = newest["status"] in ("init", "running") or newest.get("error_msg") == INTERRUPTED
    return newest if unfinished else None


def parse_report(text: str | None) -> Report | None:
    """None if unreadable. The other server may run a newer guard, so extra fields are fine."""
    try:
        raw = json.loads(text or "")
        return Report(str(raw["commit"]), raw["settled"] is True)
    except (ValueError, KeyError, TypeError):
        return None


def last_generation(status: Any) -> Generation | None:
    raw = status and status["builder"]["generation"]
    return as_generation(raw) if raw else None


def waiting_generation(status: Any) -> Generation | None:
    last = last_generation(status)
    if last is None:
        return None
    # comin skips the confirmation of the build when the system is already in the store.
    waiting = (status["build_confirmer"]["submitted"], status["deploy_confirmer"]["submitted"])
    return last if status["builder"]["generation"]["uuid"] in waiting else None


def deploy_from_comin(env: Mapping[str, str], store: Any) -> Deploy:
    """comin passes the id of the generation; its store has the system."""
    return Deploy(
        system=find_generation(store, env["COMIN_GENERATION"])["out_path"],
        failed=env["COMIN_STATUS"] == "failed",
        error=env.get("COMIN_ERROR_MSG", ""),
        commit=env.get("COMIN_GIT_SHA", "unknown"),
    )


def main() -> int:
    parser = argparse.ArgumentParser(prog="comin-guard", description="Rollback for comin.")
    parser.add_argument("--config", type=Path, required=True, help=argparse.SUPPRESS)
    parser.add_argument(
        "command",
        choices=["status", "deployed", "watch", "gate", "rejected"],
        help="status is for you; comin and systemd run the others",
    )
    args = parser.parse_args()
    config = Config(**json.loads(args.config.read_text()))
    host = Host(config)
    guard = Guard(config, host)

    if args.command == "status":
        guard.status()
        return 0
    if args.command == "rejected":
        rejection = host.rejection()
        print(rejection or "nothing rejected")
        return 0 if rejection is None else 1

    host.prepare()
    if args.command == "deployed":
        guard.deployed(deploy_from_comin(os.environ, json.loads(COMIN_STORE.read_text())))
    elif args.command == "gate":
        guard.gate()
    else:
        guard.watch()
    return 0


if __name__ == "__main__":
    sys.exit(main())
