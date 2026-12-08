// The session graph as data: which sessions show, how deep each sits in its spawn tree,
// where every card and region goes, and the connectors between them. Pure: no Herdr
// imports, so node tests drive it with plain objects. World units; main.js scales them.

export const CARD_W = 400;
export const CARD_H = 128;
export const GX = 120; // between columns
export const GY = 40; // between cards in a column
export const PAD = 48; // inside a region, around its cards
export const REGION_HEAD = 56; // a region's label band
export const REGION_GAP = 48; // between regions
export const EMPTY_H = 56; // a region with no sessions: its note
export const ROW_H = 44; // one record row in an open card
export const KEEP_MS = 2 * 3600e3; // finished sessions stay, faded, this long

const SHELLS = new Set(["zsh", "bash", "sh", "fish", "nu", "dash", "ksh", "tcsh", "csh", "pwsh", "xonsh", "elvish"]);
const AGENT_NAMES = new Set(["claude-code", "claude", "codex", "pi", "opencode", "gemini", "aider", "amp", "cursor-agent", "crush", "goose", "copilot", "kiro", "qwen", "droid"]);

// An agent reports a status (app), is a known agent program, or runs records of its own.
export const isAgent = (s) => Boolean(s.app) || AGENT_NAMES.has(s.agent) || (s.records ?? []).length > 0;
export const isShell = (s) => SHELLS.has(s.agent);
export const isLive = (s) => s.state !== "finished";
export const isWorking = (s) => isLive(s) && s.status === "working";

// A finished session goes once its window has passed. One whose end time is not known
// yet (no get has answered) waits for it rather than flashing up for a poll.
export function expired(s, now, keepMs = KEEP_MS) {
  if (isLive(s)) return false;
  if (s.finishedMs == null) return !s.detailed;
  return now - s.finishedMs > keepMs;
}

// The ring in a card's corner.
export function ringOf(s) {
  if (!isLive(s)) return "finished";
  if (["working", "blocked", "done", "idle"].includes(s.status)) return s.status;
  return "none";
}

const byAge = (a, b) => (a.createdMs ?? 0) - (b.createdMs ?? 0) || a.key.localeCompare(b.key, "en", { numeric: true });

// machines: canonical names in the order regions stack ("" = this laptop, first).
// Returns the visible nodes in drawing order (a spawn tree depth-first), each with its
// depth, and the edges between visible ones.
export function buildGraph(sessions, { now, keepMs = KEEP_MS, showShells = false, machines = [""] } = {}) {
  const alive = sessions.filter((s) => !expired(s, now, keepMs));
  const byKey = new Map(alive.map((s) => [s.key, s]));
  const kids = new Map();
  for (const s of alive) {
    if (!s.parent || s.parent === s.key || !byKey.has(s.parent)) continue;
    if (!kids.has(s.parent)) kids.set(s.parent, []);
    kids.get(s.parent).push(s);
  }
  // A shell shows when it is part of a tree: started by something, or starting something.
  const shown = new Set(alive.filter((s) => showShells || isAgent(s) || kids.has(s.key) || byKey.has(s.parent)).map((s) => s.key));
  const parentOf = (s) => (s.parent && s.parent !== s.key && shown.has(s.parent) ? s.parent : null);

  const order = [...machines];
  for (const s of alive) if (shown.has(s.key) && !order.includes(s.machine)) order.push(s.machine);
  const rank = (m) => order.indexOf(m);

  const nodes = [];
  const depth = new Map();
  const visit = (s, d, path) => {
    if (depth.has(s.key) || path.has(s.key)) return;
    depth.set(s.key, d);
    nodes.push({ ...s, depth: d, parent: parentOf(s), ghostParent: s.parent && !parentOf(s) ? s.parent : null, children: 0 });
    path.add(s.key);
    for (const k of (kids.get(s.key) ?? []).filter((x) => shown.has(x.key)).sort(byAge)) visit(k, d + 1, path);
    path.delete(s.key);
  };
  const roots = alive.filter((s) => shown.has(s.key) && !parentOf(s)).sort((a, b) => rank(a.machine) - rank(b.machine) || byAge(a, b));
  for (const r of roots) visit(r, 0, new Set());
  // A cycle (a parent that names its own child) has no root: start it at its oldest.
  for (const s of alive.filter((x) => shown.has(x.key) && !depth.has(x.key)).sort(byAge)) visit(s, 0, new Set());

  const at = new Map(nodes.map((n) => [n.key, n]));
  for (const n of nodes) if (n.parent && at.has(n.parent)) at.get(n.parent).children += 1;
  const edges = nodes.filter((n) => n.parent && at.has(n.parent) && depth.get(n.parent) < n.depth).map((n) => {
    const p = at.get(n.parent);
    return { from: p.key, to: n.key, active: isWorking(p) || isWorking(n), cross: p.machine !== n.machine };
  });
  return { nodes, edges, machines: order, byKey: at };
}

export const detailHeight = (n) => {
  const k = (n.records ?? []).length;
  return k ? k * ROW_H + (k - 1) : 64;
};

// regions: [{ name, label, state }] in stacking order; open: keys of cards showing records.
export function layout(graph, regions, open = new Set()) {
  const maxDepth = graph.nodes.reduce((m, n) => Math.max(m, n.depth), 0);
  const width = PAD * 2 + (maxDepth + 1) * CARD_W + maxDepth * GX;
  const colX = (d) => PAD + d * (CARD_W + GX);
  const pos = {};
  const boxes = [];
  let top = 0;
  for (const r of regions) {
    const list = graph.nodes.filter((n) => n.machine === r.name);
    const inner = top + REGION_HEAD;
    const next = {};
    let bottom = inner + EMPTY_H;
    for (const n of list) {
      const detailH = open.has(n.key) ? detailHeight(n) : 0;
      const h = CARD_H + (detailH ? 24 + detailH : 0);
      const parent = n.parent ? pos[n.parent] : null;
      // Beside its parent when the parent is in this region, else under what is in the column.
      const y = Math.max(next[n.depth] ?? inner + 8, parent && graph.byKey.get(n.parent)?.machine === r.name ? parent.y : -Infinity);
      const x = colX(n.depth);
      pos[n.key] = { x, y, w: CARD_W, h, nodeX: x, nodeY: y, nodeW: CARD_W, nodeH: CARD_H, detailW: CARD_W, detailH };
      next[n.depth] = y + h + GY;
      bottom = Math.max(bottom, y + h + PAD);
    }
    boxes.push({ ...r, x: 0, y: top, w: width, h: bottom - top, count: list.length });
    top = bottom + REGION_GAP;
  }
  return { pos, regions: boxes, width, height: Math.max(top - REGION_GAP, 200) };
}

const curveH = (x1, y1, x2, y2, bend) => ({ x1, y1, ax: x1 + bend, ay: y1, bx: x2 - bend, by: y2, x2, y2 });

// Right port of the parent to the left port of the child: x always grows, as a child
// sits one column right of its parent, whichever region either is in.
export function edgeCurves(graph, L) {
  return graph.edges.filter((e) => L.pos[e.from] && L.pos[e.to]).map((e) => {
    const a = L.pos[e.from], c = L.pos[e.to];
    const x1 = a.nodeX + a.nodeW, y1 = a.nodeY + a.nodeH / 2, x2 = c.nodeX, y2 = c.nodeY + c.nodeH / 2;
    return { ...e, kind: e.active ? "active" : "need", arrow: true, curve: curveH(x1, y1, x2, y2, Math.max(48, (x2 - x1) / 2)) };
  });
}

// The run dock: up to four working sessions, the most recently changed first.
export function dock(sessions, limit = 4) {
  return sessions.filter((s) => isWorking(s) && isAgent(s)).sort((a, b) => (b.statusMs ?? 0) - (a.statusMs ?? 0) || byAge(a, b)).slice(0, limit);
}

export const ago = (ms, now) => {
  if (ms == null) return "";
  const s = Math.max(0, Math.round((now - ms) / 1000));
  return s < 60 ? `${s}s` : s < 3600 ? `${Math.round(s / 60)} min` : s < 172800 ? `${Math.round(s / 3600)} h` : `${Math.round(s / 86400)} d`;
};

export const cut = (s, n) => (s.length > n ? `${s.slice(0, n - 1).trimEnd()}…` : s);
