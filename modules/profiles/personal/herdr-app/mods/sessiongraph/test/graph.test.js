// node --test test/  (no Herdr imports: graph.js is pure)
import { test } from "node:test";
import assert from "node:assert/strict";
import { CARD_H, CARD_W, GX, KEEP_MS, ROW_H, ago, buildGraph, dock, edgeCurves, expired, layout, ringOf } from "../graph.js";

const NOW = 10 * 3600e3;
const s = (key, o = {}) => ({
  key, machine: key.includes("/") ? key.split("/")[0] : "", agent: "claude-code", where: "", state: "live", status: "idle", turn: 1,
  parent: null, title: "", msg: "", app: "", records: [], createdMs: 0, finishedMs: null, statusMs: null, detailed: true, ...o,
});
const MACHINES = ["", "mixer", "anvil", "titan"];
const REGIONS = MACHINES.map((name) => ({ name, label: name || "oven", state: "connected" }));

test("plain shells hide unless they are part of a tree, or the toggle is on", () => {
  const list = [s("t1", { agent: "zsh" }), s("t2"), s("mixer/t3", { agent: "sleep", parent: "t2" }), s("anvil/t4", { agent: "zsh" }), s("anvil/t5", { agent: "zsh", parent: "anvil/t4" })];
  const keys = buildGraph(list, { now: NOW, machines: MACHINES }).nodes.map((n) => n.key);
  assert.deepEqual(keys.sort(), ["anvil/t4", "anvil/t5", "mixer/t3", "t2"]);
  assert.equal(buildGraph(list, { now: NOW, machines: MACHINES, showShells: true }).nodes.length, 5);
});

test("depth follows spawns across machines", () => {
  const list = [s("t17"), s("mixer/t25", { agent: "sh", parent: "t17" }), s("anvil/t1r", { agent: "sleep", parent: "mixer/t25" }), s("titan/t4")];
  const g = buildGraph(list, { now: NOW, machines: MACHINES });
  const d = Object.fromEntries(g.nodes.map((n) => [n.key, n.depth]));
  assert.deepEqual(d, { t17: 0, "mixer/t25": 1, "anvil/t1r": 2, "titan/t4": 0 });
  assert.deepEqual(g.edges.map((e) => [e.from, e.to, e.cross]), [["t17", "mixer/t25", true], ["mixer/t25", "anvil/t1r", true]]);
});

test("edges are active while either end works", () => {
  const g = buildGraph([s("t1", { status: "working" }), s("t2", { parent: "t1" }), s("t3", { parent: "t2" })], { now: NOW });
  assert.deepEqual(g.edges.map((e) => e.active), [true, false]);
  const fin = buildGraph([s("t1", { status: "working", state: "finished", finishedMs: NOW }), s("t2", { parent: "t1" })], { now: NOW });
  assert.equal(fin.edges[0].active, false); // a finished session is not working, whatever it last said
});

test("finished sessions stay for the window, then go", () => {
  const old = s("t1", { state: "finished", finishedMs: NOW - KEEP_MS - 1 });
  const recent = s("t2", { state: "finished", finishedMs: NOW - 60e3 });
  const unknown = s("t3", { state: "finished", detailed: false });
  assert.equal(expired(old, NOW), true);
  assert.equal(expired(recent, NOW), false);
  assert.equal(expired(unknown, NOW), true);
  assert.equal(expired(old, NOW, 3 * KEEP_MS), false);
  assert.deepEqual(buildGraph([old, recent, unknown], { now: NOW }).nodes.map((n) => n.key), ["t2"]);
  assert.equal(ringOf(recent), "finished");
});

test("a child whose parent has gone keeps a note of it and becomes a root", () => {
  const g = buildGraph([s("t1", { state: "finished", finishedMs: 0 }), s("anvil/t2", { parent: "t1" })], { now: NOW, machines: MACHINES });
  assert.equal(g.nodes[0].depth, 0);
  assert.equal(g.nodes[0].ghostParent, "t1");
  assert.equal(g.edges.length, 0);
});

test("a parent cycle does not hang and draws no backward edge", () => {
  const g = buildGraph([s("t1", { parent: "t2" }), s("t2", { parent: "t1" })], { now: NOW });
  assert.equal(g.nodes.length, 2);
  assert.ok(g.edges.every((e) => g.byKey.get(e.from).depth < g.byKey.get(e.to).depth));
});

test("layout: columns by depth, regions stacked in machine order, no overlaps", () => {
  const list = [
    s("t17", { createdMs: 1 }), s("t18", { createdMs: 2 }),
    s("mixer/t21", { createdMs: 1 }), s("mixer/t25", { parent: "t17", createdMs: 3 }),
    s("anvil/t1r", { parent: "mixer/t25", agent: "sleep", createdMs: 4 }), s("anvil/t1s", { parent: "mixer/t25", createdMs: 5 }),
    s("titan/t4"),
  ];
  const g = buildGraph(list, { now: NOW, machines: MACHINES });
  const L = layout(g, REGIONS);
  const p = L.pos;
  assert.equal(p["mixer/t25"].x - p.t17.x, CARD_W + GX);
  assert.equal(p["anvil/t1r"].x, p["anvil/t1s"].x);
  assert.deepEqual(L.regions.map((r) => r.name), MACHINES);
  for (let i = 1; i < L.regions.length; i++) assert.ok(L.regions[i].y >= L.regions[i - 1].y + L.regions[i - 1].h);
  // every card inside its machine's region
  for (const n of g.nodes) {
    const r = L.regions.find((x) => x.name === n.machine);
    assert.ok(p[n.key].y >= r.y && p[n.key].y + p[n.key].h <= r.y + r.h, n.key);
  }
  // no two cards overlap
  const boxes = Object.values(p);
  for (let i = 0; i < boxes.length; i++) for (let j = i + 1; j < boxes.length; j++) {
    const a = boxes[i], b = boxes[j];
    const apart = a.x + a.w <= b.x || b.x + b.w <= a.x || a.y + a.h <= b.y || b.y + b.h <= a.y;
    assert.ok(apart, `overlap ${i} ${j}`);
  }
  // a child in its parent's region sits level with it
  const tree = buildGraph([s("t1"), s("t2", { parent: "t1" })], { now: NOW });
  const T = layout(tree, [{ name: "", label: "oven" }]).pos;
  assert.equal(T.t2.y, T.t1.y);
});

test("layout: an empty machine still gets a region; open cards grow by their records", () => {
  const recs = [{ id: "a", title: "Skill test review PR 1802", state: "working" }, { id: "b", title: "monitor", state: "working" }];
  const g = buildGraph([s("t1", { records: recs }), s("t2")], { now: NOW, machines: MACHINES });
  const shut = layout(g, REGIONS);
  const open = layout(g, REGIONS, new Set(["t1"]));
  assert.equal(shut.regions.find((r) => r.name === "titan").count, 0);
  assert.equal(open.pos.t1.h, CARD_H + 24 + 2 * ROW_H + 1);
  assert.ok(open.pos.t2.y >= open.pos.t1.y + open.pos.t1.h);
});

test("edge curves run from the parent's right port to the child's left port", () => {
  const g = buildGraph([s("t1"), s("anvil/t2", { parent: "t1" })], { now: NOW, machines: MACHINES });
  const L = layout(g, REGIONS);
  const [e] = edgeCurves(g, L);
  assert.equal(e.curve.x1, L.pos.t1.x + CARD_W);
  assert.equal(e.curve.x2, L.pos["anvil/t2"].x);
  assert.ok(e.curve.y2 > e.curve.y1); // anvil's region is below this laptop's
});

test("layout of 30 sessions stays fast", () => {
  const list = [];
  for (let i = 0; i < 30; i++) list.push(s(`${MACHINES[i % 4] ? `${MACHINES[i % 4]}/` : ""}t${i}`, { parent: i > 3 ? `${MACHINES[(i - 4) % 4] ? `${MACHINES[(i - 4) % 4]}/` : ""}t${i - 4}` : null, createdMs: i }));
  const t0 = performance.now();
  for (let k = 0; k < 100; k++) edgeCurves(buildGraph(list, { now: NOW, machines: MACHINES }), layout(buildGraph(list, { now: NOW, machines: MACHINES }), REGIONS));
  assert.ok((performance.now() - t0) / 100 < 5);
});

test("dock: working agents, most recently changed first, at most four", () => {
  const list = [1, 2, 3, 4, 5].map((i) => s(`t${i}`, { status: "working", statusMs: i }));
  list.push(s("t9", { status: "idle" }), s("t8", { status: "working", state: "finished" }), s("t7", { status: "working", agent: "sleep" }));
  assert.deepEqual(dock(list).map((x) => x.key), ["t5", "t4", "t3", "t2"]);
});

test("ago", () => {
  assert.equal(ago(NOW - 5e3, NOW), "5s");
  assert.equal(ago(NOW - 120e3, NOW), "2 min");
  assert.equal(ago(null, NOW), "");
});
