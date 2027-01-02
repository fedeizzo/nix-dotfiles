"""Decisions of the guard, on a fake host with a fake clock. Run by the package build."""

import unittest
from collections.abc import Callable

from comin_guard import (
    Config,
    Deploy,
    Generation,
    Guard,
    HostApi,
    Rejection,
    Report,
    as_generation,
    deploy_from_comin,
    last_generation,
    parse_report,
    unfinished_deployment,
    waiting_generation,
)

CONFIG = Config(
    units=["sshd.service"],
    internet_urls=["https://a", "https://b"],
    peers=["anvil@forge", "mixer@homelab"],
    earlier=["anvil@forge", "mixer@homelab"],
    own_login="titan@100.64.0.4",
    ssh_key="/key",
    check_timeout=300,
    trial_timeout=900,
)


EARLIER = Rejection("earlier problem", "bad", "abc", "2027-01-01", confirmed="old")


class FakeHost:
    """Healthy, and running the confirmed system "old". Each test breaks what it needs."""

    def __init__(self) -> None:
        self.current = "old"
        self.profile = "old"
        self.booted = "old"
        self.generations = {"old"}
        self.boot_loader_works = True
        self.reboots = 0

        self.active = {"sshd.service"}
        self.failed: set[str] | None = set()
        self.urls = {"https://a", "https://b"}
        self.tailnet = True
        self.reaching_peers = {"anvil@forge", "mixer@homelab"}
        self.switching = False

        self.rejected: Rejection | None = None
        self.reported = False
        self.baseline: set[str] = set()
        self.trial: float | None = None
        self.busy = False
        self.hold = False
        self.last: Generation | None = None
        self.interrupted: Deploy | None = None
        self.waiting: Generation | None = None
        self.on_report: Callable[[], None] = lambda: None
        self.accepted = False
        self.published: Report | None = None
        self.reports: dict[str, Report] = {}
        self.now = 1000.0
        self.on_sleep: Callable[[], None] = lambda: None
        self.on_switch_back: Callable[[], None] = lambda: None

    def current_system(self) -> str:
        return self.current

    def confirmed_system(self) -> str:
        return self.profile

    def bootable_systems(self) -> set[str]:
        return {self.booted, self.profile} | self.generations

    def switch_to_confirmed(self) -> None:
        self.current = self.profile
        self.on_switch_back()

    def make_boot_default(self, system: str) -> bool:
        if self.boot_loader_works:
            self.profile = system
        return self.boot_loader_works

    def reboot(self) -> None:
        self.reboots += 1

    def unit_active(self, unit: str) -> bool:
        return unit in self.active

    def failed_units(self) -> set[str] | None:
        return self.failed

    def url_answers(self, url: str) -> bool:
        return url in self.urls

    def on_tailnet(self) -> bool:
        return self.tailnet

    def reachable_from(self, peer: str) -> bool:
        return peer in self.reaching_peers

    def switch_running(self) -> bool:
        return self.switching

    def rejection(self) -> Rejection | None:
        return self.rejected

    def save_rejection(self, rejection: Rejection) -> None:
        self.rejected = rejection

    def clear_rejection(self) -> None:
        self.rejected = None
        self.reported = False

    def report_rejection(self) -> None:
        self.reported = True

    def failed_before(self) -> set[str]:
        return self.baseline

    def save_failed_before(self, units: set[str]) -> None:
        self.baseline = units

    def trial_start(self) -> float | None:
        return self.trial

    def save_trial_start(self, uptime: float | None) -> None:
        self.trial = uptime

    def set_busy(self, busy: bool) -> None:
        self.busy = busy

    def is_busy(self) -> bool:
        return self.busy

    def on_hold(self) -> bool:
        return self.hold

    def last_generation(self) -> Generation | None:
        return self.last

    def take_interrupted_deploy(self) -> Deploy | None:
        taken, self.interrupted = self.interrupted, None
        return taken

    def waiting_generation(self) -> Generation | None:
        return self.waiting

    def accept_waiting(self) -> None:
        self.accepted = True

    def publish(self, report: Report) -> None:
        self.published = report

    def report_of(self, peer: str) -> Report | None:
        self.on_report()
        return self.reports.get(peer)

    def uptime(self) -> float:
        return self.now

    def sleep(self, seconds: float) -> None:
        self.now += seconds
        self.on_sleep()


class GuardTest(unittest.TestCase):
    def setUp(self) -> None:
        self.host = FakeHost()
        host: HostApi = self.host
        self.guard = Guard(CONFIG, host, log=lambda _: None)

    def deploy(self, error: str = "", activated: bool = True) -> None:
        if activated:
            self.host.current = "new"
        self.guard.deployed(Deploy("new", bool(error), error, "abc"))

    def assert_rejected(self, reason: str) -> None:
        assert self.host.rejected is not None
        self.assertIn(reason, self.host.rejected.reason)

    def assert_rolled_back(self, reason: str) -> None:
        self.assertEqual((self.host.current, self.host.profile), ("old", "old"))
        self.assert_rejected(reason)
        self.assertFalse(self.host.busy)


class Deployed(GuardTest):
    def test_healthy_system_is_confirmed(self) -> None:
        self.host.rejected = EARLIER
        self.deploy()
        self.assertEqual((self.host.current, self.host.profile), ("new", "new"))
        self.assertIsNone(self.host.rejected)
        self.assertEqual(self.host.reboots, 0)

    def test_lockout_is_rolled_back(self) -> None:
        self.host.reaching_peers = set()
        self.host.on_switch_back = lambda: self.host.reaching_peers.add("anvil@forge")
        self.deploy()
        self.assert_rolled_back("no other server can log in")
        self.assertTrue(self.host.reported)
        self.assertEqual(self.host.reboots, 0)

    def test_reboots_when_switching_back_does_not_help(self) -> None:
        self.host.tailnet = False
        self.deploy()
        self.assert_rolled_back("not connected to the tailnet")
        self.assertEqual(self.host.reboots, 1)

    def test_failed_activation_is_rolled_back_even_if_healthy(self) -> None:
        self.deploy(error="fails with exit status 2")
        self.assert_rolled_back("activation failed: fails with exit status 2")

    def test_unit_that_crashes_after_the_first_check(self) -> None:
        def crash_on_new_system() -> None:
            self.host.failed = {"bad.service"} if self.host.current == "new" else set()

        self.host.on_sleep = self.host.on_switch_back = crash_on_new_system
        self.deploy()
        self.assert_rolled_back("newly failed units: bad.service")
        self.assertEqual(self.host.reboots, 0)

    def test_slow_start_is_given_time(self) -> None:
        self.host.active = set()

        def start_later() -> None:
            if self.host.now >= 1100:
                self.host.active = {"sshd.service"}

        self.host.on_sleep = start_later
        self.deploy()
        self.assertEqual(self.host.profile, "new")

    def test_unit_that_had_already_failed_is_ignored(self) -> None:
        self.host.failed = self.host.baseline = {"old-problem.service"}
        self.deploy(error="fails with exit status 4")
        self.assertEqual(self.host.profile, "new")

    def test_one_site_and_one_peer_are_enough(self) -> None:
        self.host.urls = {"https://b"}
        self.host.reaching_peers = {"mixer@homelab"}
        self.deploy()
        self.assertEqual(self.host.profile, "new")

    def test_boot_loader_failure_is_rolled_back(self) -> None:
        self.host.boot_loader_works = False
        self.deploy()
        self.assert_rolled_back("boot loader")

    def test_change_that_needs_a_reboot_is_only_reported(self) -> None:
        self.deploy(activated=False)
        self.assert_rolled_back("needs a reboot")
        self.assertTrue(self.host.reported)
        self.assertEqual(self.host.reboots, 0)

    def test_same_system_changes_nothing(self) -> None:
        self.guard.deployed(Deploy("old", False, "", "abc"))
        self.assertEqual(self.host.profile, "old")
        self.assertIsNone(self.host.rejected)

    def test_pending_boot_deploy_is_kept(self) -> None:
        # deploy-rs --boot, then a push that comin can't activate either.
        self.host.profile = "next"
        self.deploy(activated=False)
        self.assertEqual((self.host.current, self.host.profile), ("old", "next"))
        self.assert_rejected("needs a reboot")

    def test_deploy_rs_during_the_check_is_left_alone(self) -> None:
        def deploy_rs() -> None:
            self.host.current = self.host.profile = "manual"

        self.host.on_sleep = deploy_rs
        self.deploy()
        self.assertEqual((self.host.current, self.host.profile), ("manual", "manual"))

    def test_silent_systemd_is_a_problem(self) -> None:
        self.host.failed = None
        self.deploy()
        self.assert_rolled_back("systemd doesn't answer")


class Watch(GuardTest):
    def test_reboots_an_unconfirmed_system_after_the_timeout(self) -> None:
        self.host.current = "new"
        self.guard.watch()
        self.host.now += 899
        self.guard.watch()
        self.assertEqual(self.host.reboots, 0)
        self.host.now += 1
        self.guard.watch()
        self.assertEqual(self.host.reboots, 1)
        self.assert_rejected("not confirmed within 900 s")

    def test_reboots_a_stuck_switch(self) -> None:
        self.host.switching = True
        self.guard.watch()
        self.host.now += 900
        self.guard.watch()
        self.assertEqual(self.host.reboots, 1)

    def test_hold_prevents_the_reboot(self) -> None:
        self.host.current = "new"
        self.host.hold = True
        self.guard.watch()
        self.host.now += 9999
        self.guard.watch()
        self.assertEqual(self.host.reboots, 0)

    def test_pending_boot_deploy_is_not_a_trial(self) -> None:
        # deploy-rs --boot: the profile is ahead of the running system.
        self.host.profile = "next"
        self.guard.watch()
        self.assertIsNone(self.host.trial)

    def test_end_of_a_trial_resets_the_timer(self) -> None:
        self.host.trial = 5.0
        self.guard.watch()
        self.assertIsNone(self.host.trial)

    def test_baseline_is_frozen_while_a_deploy_is_judged(self) -> None:
        self.host.failed = {"bad.service"}
        self.host.busy = True
        self.guard.watch()
        self.assertEqual(self.host.baseline, set())
        self.host.busy = False
        self.guard.watch()
        self.assertEqual(self.host.baseline, {"bad.service"})

    def test_rejection_is_reported_again_after_a_reboot(self) -> None:
        self.host.rejected = EARLIER
        self.guard.watch()
        self.assertTrue(self.host.reported)

    def test_rejection_is_not_reported_during_a_deploy(self) -> None:
        # The failed unit would make the switch fail.
        self.host.rejected = EARLIER
        self.host.switching = True
        self.guard.watch()
        self.host.switching = False
        self.host.busy = True
        self.guard.watch()
        self.assertFalse(self.host.reported)

    def test_rejection_ends_when_deploy_rs_solves_it(self) -> None:
        self.host.rejected = EARLIER
        self.host.profile = "fixed"
        self.guard.watch()
        self.assertIsNotNone(self.host.rejected)  # not running yet
        self.host.current = "fixed"
        self.guard.watch()
        self.assertIsNone(self.host.rejected)


class Unfinished(GuardTest):
    """What comin leaves behind without running the hook."""

    def setUp(self) -> None:
        super().setUp()
        self.host.interrupted = Deploy("new", True, "", "c2")

    def test_interrupted_switch_is_undone(self) -> None:
        self.host.active = set()  # stopped by the switch
        self.host.on_switch_back = lambda: self.host.active.add("sshd.service")
        self.guard.watch()
        self.assert_rolled_back("comin stopped during the switch")
        self.assertTrue(self.host.reported)
        self.assertEqual(self.host.reboots, 0)

    def test_interrupted_switch_is_undone_once(self) -> None:
        self.host.tailnet = False
        self.guard.watch()
        self.guard.watch()
        self.assertEqual(self.host.reboots, 1)

    def test_interrupted_switch_waits_for_another_deploy(self) -> None:
        for blocker in ("switching", "busy", "hold"):
            setattr(self.host, blocker, True)
            self.guard.watch()
            self.assertIsNotNone(self.host.interrupted)
            setattr(self.host, blocker, False)

    def test_switch_refused_because_another_deploy_runs(self) -> None:
        self.host.interrupted = None
        self.host.switching = True
        self.host.on_switch_back = lambda: self.fail("disturbed the other deploy")
        self.deploy(error="fails with exit status 1", activated=False)
        self.assert_rejected("another deploy was running")
        self.assertTrue(self.host.reported)

    def test_failed_evaluation_is_reported_until_a_later_commit_works(self) -> None:
        self.host.interrupted = None
        self.host.last = Generation("c2", "", testing=False, problem="evaluation failed")
        self.guard.watch()
        self.assert_rejected("evaluation failed")
        self.assertTrue(self.host.reported)

        self.host.last = Generation("c3", "old", testing=False)
        self.guard.watch()
        self.assertIsNone(self.host.rejected)
        self.assertFalse(self.host.reported)


class Rollout(GuardTest):
    def setUp(self) -> None:
        super().setUp()
        self.host.waiting = Generation("c2", "new", testing=False)
        self.host.reports = {"anvil@forge": Report("c2", True), "mixer@homelab": Report("c2", True)}

    def assert_gate(self, accepted: bool) -> None:
        self.guard.gate()
        self.assertEqual(self.host.accepted, accepted)

    def test_starts_when_every_earlier_server_has_settled(self) -> None:
        self.assert_gate(True)

    def test_waits_for_all_of_them(self) -> None:
        # forge had nothing to change; homelab rejected the commit or isn't done.
        self.host.reports["mixer@homelab"] = Report("c2", False)
        self.assert_gate(False)

    def test_waits_while_an_earlier_server_is_on_another_commit(self) -> None:
        self.host.reports["anvil@forge"] = Report("c1", True)
        self.assert_gate(False)

    def test_waits_for_an_unreachable_server(self) -> None:
        del self.host.reports["anvil@forge"]
        self.assert_gate(False)

    def test_commit_replaced_while_the_servers_answer_is_not_accepted(self) -> None:
        def replace() -> None:
            self.host.waiting = Generation("c3", "newer", testing=False)

        self.host.on_report = replace
        self.assert_gate(False)

    def test_own_testing_branch_does_not_wait(self) -> None:
        self.host.waiting = Generation("t1", "new", testing=True)
        self.assert_gate(True)

    def test_nothing_waiting(self) -> None:
        self.host.waiting = None
        self.assert_gate(False)

    def test_confirmed_commit_is_published_as_settled(self) -> None:
        self.host.last = Generation("c2", "new", testing=False)
        self.deploy()
        self.assertEqual(self.host.published, Report("c2", True))

    def test_rejected_commit_is_not_settled(self) -> None:
        self.host.last = Generation("c2", "new", testing=False)
        self.host.reaching_peers = set()
        self.deploy()
        self.assertEqual(self.host.published, Report("c2", False))

    def test_commit_that_changes_nothing_is_settled(self) -> None:
        # comin doesn't deploy it, so only the timer notices.
        self.host.last = Generation("c3", "old", testing=False)
        self.guard.watch()
        self.assertEqual(self.host.published, Report("c3", True))

    def test_commit_that_fails_to_evaluate_is_not_settled(self) -> None:
        self.host.last = Generation("c3", "", testing=False)
        self.guard.watch()
        self.assertEqual(self.host.published, Report("c3", False))


def raw_generation(uuid: str, system: str) -> dict[str, object]:
    git = {"selected_commit_id": "abc", "selected_branch_is_testing": None}
    return {"uuid": uuid, "out_path": system, "source": {"git": git}}


class FromComin(unittest.TestCase):
    def test_system_is_looked_up_by_generation(self) -> None:
        store = {
            "generations": [raw_generation("2", "/nix/store/b")],
            "deployments": [{"generation": raw_generation("1", "/nix/store/a")}],
        }
        env = {"COMIN_STATUS": "failed", "COMIN_ERROR_MSG": "no"}
        for uuid, system in (("2", "/nix/store/b"), ("1", "/nix/store/a")):
            deploy = deploy_from_comin({**env, "COMIN_GENERATION": uuid}, store)
            self.assertEqual(deploy, Deploy(system, True, "no", "unknown"))

    def test_generation(self) -> None:
        self.assertEqual(as_generation(raw_generation("1", "/a")), Generation("abc", "/a", testing=False))


    def test_problem(self) -> None:
        raw = raw_generation("1", "")
        self.assertIn("no network", as_generation({**raw, "eval_status": "failed", "eval_err": "no network"}).problem)
        self.assertIn("disk full", as_generation({**raw, "build_status": "failed", "build_err": "disk full"}).problem)
        self.assertEqual(as_generation({**raw, "build_status": "built"}).problem, "")

    def test_unfinished_deployment(self) -> None:
        def newest(status: str, error: str = "") -> bool:
            older = {"uuid": "1", "created_at": "2027-01-01T10:00:00Z", "status": "running"}
            last = {"uuid": "2", "created_at": "2027-01-02T10:00:00Z", "status": status, "error_msg": error}
            dummy = {"uuid": "0", "created_at": None, "status": "done"}
            found = unfinished_deployment({"deployments": [last, older, dummy]})
            return found is not None and found["uuid"] == "2"

        self.assertTrue(newest("init"))
        self.assertTrue(newest("running"))
        self.assertTrue(newest("failed", "comin stopped before the deployment finished"))
        self.assertFalse(newest("failed", "fails with exit status 2"))
        self.assertFalse(newest("done"))
        self.assertIsNone(unfinished_deployment({"deployments": []}))

    def test_report_from_another_guard_version(self) -> None:
        self.assertEqual(parse_report('{"commit": "c2", "settled": true, "x": 1}'), Report("c2", True))
        for unreadable in (None, "", "{", "[]", '{"commit": "c2"}'):
            self.assertIsNone(parse_report(unreadable))

    def status(self, build: str = "", deploy: str = "") -> dict[str, object]:
        return {
            "builder": {"generation": raw_generation("2", "/new")},
            "build_confirmer": {"submitted": build},
            "deploy_confirmer": {"submitted": deploy},
        }

    def test_waiting_for_either_confirmation(self) -> None:
        new = Generation("abc", "/new", testing=False)
        self.assertEqual(waiting_generation(self.status(build="2")), new)
        self.assertEqual(waiting_generation(self.status(deploy="2")), new)
        self.assertIsNone(waiting_generation(self.status()))

    def test_older_waiting_generation_is_ignored(self) -> None:
        # comin is evaluating a newer one.
        self.assertIsNone(waiting_generation(self.status(build="1")))

    def test_comin_that_is_starting(self) -> None:
        self.assertIsNone(last_generation(None))
        self.assertIsNone(last_generation({"builder": {"generation": None}}))
        self.assertIsNone(waiting_generation(None))


if __name__ == "__main__":
    unittest.main()
