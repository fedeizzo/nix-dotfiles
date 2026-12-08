// node --test test/  (no Herdr imports: feed.js is pure)
import { test } from "node:test";
import assert from "node:assert/strict";
import { Feed, aliasTable, mergeSessions, needsGet, parseDetail, parseLs, parseMachines, resolveAddress, resolveParent, sigOf, splitAddress } from "../feed.js";

// `hc machine ls --json` on this laptop (hc 0.1.23), trimmed.
const MACHINES = parseMachines(JSON.stringify({ machines: [
  { name: "mixer", host: "homelab", state: "connected" },
  { name: "anvil", host: "forge", state: "connected" },
  { name: "titan", host: "kronos", state: "connected" },
] }));
const ALIASES = aliasTable(MACHINES, "oven");

test("splitAddress", () => {
  assert.deepEqual(splitAddress("t21"), { machine: "", id: "t21" });
  assert.deepEqual(splitAddress("anvil/t1n"), { machine: "anvil", id: "t1n" });
  assert.equal(splitAddress("anvil/t1n/x"), null);
  assert.equal(splitAddress(""), null);
  assert.equal(splitAddress(null), null);
  assert.equal(splitAddress("rm -rf"), null);
});

test("aliases: names, host names, and this laptop", () => {
  assert.equal(ALIASES.get("mixer"), "mixer");
  assert.equal(ALIASES.get("homelab"), "mixer");
  assert.equal(ALIASES.get("forge"), "anvil");
  assert.equal(ALIASES.get("oven"), "");
});

test("a machine name wins over another machine's host name", () => {
  const a = aliasTable([{ name: "a", host: "b" }, { name: "b", host: "x" }], null);
  assert.equal(a.get("b"), "b");
});

// Every case below was seen from this laptop's hc on 2026-12-08, except where noted.
test("parent on this laptop, seen from the laptop: bare id", () => {
  // `hc run --on anvil` from laptop t17: laptop's ls shows parent "t17"
  assert.equal(resolveParent("t17", ALIASES), "t17");
});

test("parent on the same remote machine: the laptop prefixes it", () => {
  // anvil/t1s ran `hc run` on anvil: laptop's ls shows parent "anvil/t1s"
  assert.equal(resolveParent("anvil/t1s", ALIASES), "anvil/t1s");
});

test("cross-machine parent named by host name maps to the laptop's machine name", () => {
  // mixer/t25 ran `hc run --on anvil`: laptop's ls shows anvil/t1r with parent "homelab/t25"
  assert.equal(resolveParent("homelab/t25", ALIASES), "mixer/t25");
  assert.notEqual(resolveParent("homelab/t25", ALIASES), "anvil/t25");
});

test("a remote core's own view: bare is that machine, the laptop is its host name", () => {
  // `hc exec --on anvil -- hc get t1t`: parent "t1s"; `... hc get t1q`: parent "oven/t17"
  assert.equal(resolveParent("t1s", ALIASES, "anvil"), "anvil/t1s");
  assert.equal(resolveParent("oven/t17", ALIASES, "anvil"), "t17");
  // the brief's case, from homelab's view: a bare parent is homelab's, not the child's machine
  assert.equal(resolveParent("t21", ALIASES, "mixer"), "mixer/t21");
});

test("an unknown prefix stays as reported", () => {
  assert.equal(resolveParent("ghost/t3", ALIASES), "ghost/t3");
});

test("no parent, or junk", () => {
  assert.equal(resolveParent(null, ALIASES), null);
  assert.equal(resolveParent("", ALIASES), null);
  assert.equal(resolveParent("not an address", ALIASES), null);
  assert.equal(resolveAddress("titan/t4", ALIASES), "titan/t4");
});

const LS = {
  hidden_finished: 0,
  machines: [{ name: "mixer", state: "connected" }, { name: "anvil", state: "connected" }, { name: "titan", state: "connecting" }],
  terminals: [
    { address: "t17", agent: "claude-code", cwd: "/home/oven/nix-dotfiles", state: "live", status: "working", turn: 502, where: "nix-dotfiles / 1" },
    { address: "mixer/t25", agent: "sh", cwd: "/home/mixer", parent: "t17", state: "live", turn: 0, where: "nix-dotfiles / 1" },
    { address: "anvil/t1r", agent: "sleep", cwd: "/home/anvil", parent: "homelab/t25", state: "live", turn: 0, where: "nix-dotfiles / 1" },
    { address: "anvil/t1f", agent: "zsh", state: "finished", exit_code: 0, turn: 0 },
    { address: "bad address", agent: "zsh" },
    "junk",
  ],
};

test("parseLs keeps good rows and drops junk", () => {
  const ls = parseLs(JSON.stringify(LS));
  assert.equal(ls.terminals.length, 4);
  assert.deepEqual(ls.machines.map((m) => m.name), ["mixer", "anvil", "titan"]);
  assert.equal(ls.terminals[1].parent, "t17");
  assert.equal(ls.terminals[0].parent, null);
  assert.equal(parseLs("not json"), null);
  assert.equal(parseLs({ machines: [] }), null);
});

test("parseDetail reads hc get and Herdr's terminals() alike", () => {
  const get = parseDetail({ title: "PR review skill", status: { app: "claude-code", msg: "1 monitor still running", state: "working" }, records: { bmiablozg: { app: "claude-code", state: "working", title: "remote reviewers" } }, created_ms: 10, finished_ms: null, status_ms: 20, parent: null });
  assert.equal(get.msg, "1 monitor still running");
  assert.deepEqual(get.records, [{ id: "bmiablozg", app: "claude-code", state: "working", title: "remote reviewers" }]);
  const live = parseDetail({ status: "working", report: { app: "claude-code", msg: "Reading x" }, records: null, program: { icon: "icons/claude.svg" } });
  assert.equal(live.msg, "Reading x");
  assert.equal(live.icon, "icons/claude.svg");
  assert.deepEqual(live.records, []);
});

test("mergeSessions resolves every parent to a canonical key", () => {
  const ls = parseLs(LS);
  const s = mergeSessions(ls.terminals, new Map(), ALIASES);
  const by = Object.fromEntries(s.map((x) => [x.key, x]));
  assert.equal(by["mixer/t25"].parent, "t17");
  assert.equal(by["anvil/t1r"].parent, "mixer/t25");
  assert.equal(by["anvil/t1r"].machine, "anvil");
  assert.equal(by.t17.machine, "");
});

test("change detection: new, moved, unchanged, live", () => {
  const ls = parseLs(LS).terminals;
  const seen = new Map();
  assert.deepEqual(needsGet(ls, seen, new Set()), ["t17", "mixer/t25", "anvil/t1r", "anvil/t1f"]);
  for (const t of ls) seen.set(t.address, sigOf(t));
  assert.deepEqual(needsGet(ls, seen, new Set()), []);
  const moved = ls.map((t) => (t.address === "t17" ? { ...t, turn: 503 } : t.address === "anvil/t1r" ? { ...t, state: "finished" } : t));
  assert.deepEqual(needsGet(moved, seen, new Set()), ["t17", "anvil/t1r"]);
  // Herdr's live view already has t17: no get for it
  assert.deepEqual(needsGet(moved, seen, new Set(["t17"])), ["anvil/t1r"]);
  // a status change alone counts
  assert.deepEqual(needsGet(ls.map((t) => (t.address === "mixer/t25" ? { ...t, status: "idle" } : t)), seen, new Set()), ["mixer/t25"]);
  // capped per poll
  assert.equal(needsGet(ls, new Map(), new Set(), 2).length, 2);
});

// A fake hc: ls, machine ls and get from fixtures; records every call.
function fakeHc(state) {
  return async (args) => {
    state.calls.push(args.join(" "));
    if (args[0] === "ls") return { code: 0, stdout: JSON.stringify(state.ls) };
    if (args[0] === "machine") return { code: 0, stdout: JSON.stringify({ machines: [{ name: "mixer", host: "homelab" }, { name: "anvil", host: "forge" }] }) };
    if (args[0] === "get") return { code: 0, stdout: JSON.stringify({ title: `title of ${args[1]}`, created_ms: 1, finished_ms: args[1] === "anvil/t1f" ? 5 : null }) };
    return { code: 1, stdout: "" };
  };
}

test("Feed: one ls per tick, gets only for what changed, nothing else asked of hc", async () => {
  const state = { calls: [], ls: LS };
  const feed = new Feed({ hc: fakeHc(state), live: () => [{ address: "t17", report: { app: "claude-code", msg: "Reading" }, records: {} }], sleep: () => new Promise(() => {}), now: () => 1000, localHost: async () => "oven" });
  assert.equal(await feed.tick(), true);
  assert.deepEqual(state.calls, ["machine ls --json", "ls --all --json", "get mixer/t25 --json", "get anvil/t1r --json", "get anvil/t1f --json"]);
  const by = Object.fromEntries(feed.sessions.map((x) => [x.key, x]));
  assert.equal(by.t17.msg, "Reading");
  assert.equal(by["anvil/t1r"].parent, "mixer/t25");
  assert.equal(by["anvil/t1f"].finishedMs, 5);
  state.calls = [];
  assert.equal(await feed.tick(), false); // nothing moved
  assert.deepEqual(state.calls, ["ls --all --json"]);
  state.ls = { ...LS, terminals: LS.terminals.filter((t) => t.address !== "anvil/t1r") };
  assert.equal(await feed.tick(), true); // a --rm child went away
  assert.ok(!feed.sessions.some((s) => s.key === "anvil/t1r"));
  for (const c of state.calls) assert.match(c, /^(ls --all --json|machine ls --json|get \S+ --json)$/);
});

test("Feed: a failed ls keeps the last model and says so", async () => {
  const state = { calls: [], ls: LS };
  let fail = false;
  const hc = fakeHc(state);
  const feed = new Feed({ hc: (a) => (fail ? Promise.resolve({ code: 1, stdout: "" }) : hc(a)), sleep: () => new Promise(() => {}), localHost: async () => null });
  await feed.tick();
  const n = feed.sessions.length;
  fail = true;
  assert.equal(await feed.tick(), true);
  assert.equal(feed.state.kind, "error");
  assert.equal(feed.sessions.length, n);
});

test("Feed: a call that never answers is given up after its budget", async () => {
  let slept = 0;
  const feed = new Feed({ hc: () => new Promise(() => {}), sleep: async (ms) => { slept += 1; assert.equal(ms, 8000); }, localHost: async () => null });
  assert.equal(await feed.tick(), true);
  assert.equal(feed.state.kind, "error");
  assert.ok(slept >= 2); // machine ls and ls each ran out their budget
});
