// Session Graph: a live map of agent sessions on every machine herdr-core reaches, which
// session started which, what each is doing, and the subagents inside each. Read-only:
// it asks hc for `ls`, `get` and `machine ls`, and never sends to a terminal, kills one or
// changes a label. Frame and colours follow agenttrail's map (MIT, Kelly Sun); see README.

import { View, div, svg, image, PathBuilder } from "gpui-kit";
import { h_flex, v_flex } from "gpui-base";
import { appHome, exec, hc, nextCommand, panes, props, run, settings, terminals } from "herdr";
import * as fs from "fs/promises";
import { CALL_MS, Feed, POLL_MS } from "./feed.js";
import { CARD_H, CARD_W, KEEP_MS, ROW_H, ago, buildGraph, cut, dock, edgeCurves, isLive, isWorking, layout, ringOf } from "./graph.js";

const MOD = "sessiongraph";
const ASSET = `mods/${MOD}`;
const SANS = "Geist";
const MONO = "Geist Mono";
const DOT = 24; // background dots: fixed to the screen, they neither pan nor zoom
const MAX_ZOOM = 1.8;
const NARROW = 560; // below this, open on a live card at a readable zoom
const SIDE_DOCK = 1040; // below this the dock moves to the bottom and shows one
// Herdr kills a render at 50 ms and never calls it again, so a slow frame sheds detail
// rather than finish: past this, record rows, then whole cards, are skipped for the frame.
const RENDER_BUDGET_MS = 28;
const LABELS = { mixer: "homelab" }; // this laptop's name for a machine -> its region's label
const ICONS = { "claude-code": "icons/claude.svg", claude: "icons/claude.svg", codex: "icons/codex.svg" }; // for finished sessions, which Herdr no longer describes

// agenttrail's tokens (Map's public/index.html :root).
const DARK = { bg: "#000000", surface: "#181818", raised: "#1f1f1f", hover: "#272727", line: "#313131", text: "#ffffff", soft: "#d1d1d1", dim: "#9b9b9b", faint: "#686868", accent: "#e9a23b", danger: "#db6b67", success: "#7aa36a", done: "#3f7f57", completeText: "#70a784", completeBg: "#3f7f572e", region: "#18181880", overlay: "#181818", card: "#181818", cardLive: "#2f271c", cardHover: "#1f1f1f", dot: "#31313159" };
const LIGHT = { ...DARK, bg: "#ffffff", surface: "#f9f8f7", raised: "#f3f2f0", hover: "#eeecea", line: "#00000024", text: "#000000", soft: "#000000c7", dim: "#666666", faint: "#0000007a", accent: "#955f12", success: "#3f7f57", region: "#f9f8f780", overlay: "#ffffff", card: "#ffffff", cardLive: "#fdf5e9", cardHover: "#f9f8f7", dot: "#00000018" };

const isObj = (v) => v !== null && typeof v === "object" && !Array.isArray(v);
const lit = () => settings()?.dark === false;
const STATUS = { working: "Working", idle: "Idle, waiting", done: "Done", blocked: "Blocked", none: "Running" };

// exec has a timeout and kills what overruns; hc() is the fallback when hc is not on PATH.
async function runHc(args) {
  try { return await exec("hc", args, { timeout: CALL_MS }); } catch { return hc(args); }
}
async function localHost() {
  const r = await exec("uname", ["-n"], { timeout: 5000 });
  return r.code === 0 ? r.stdout.trim() : null;
}

export default class SessionGraph extends View {
  init(_props, cx) {
    const p = props() ?? {};
    this.keepMs = typeof p.keepHours === "number" && p.keepHours > 0 ? p.keepHours * 3600e3 : KEEP_MS;
    this.showShells = Boolean(p.showShells);
    this.labels = { ...LABELS, ...(isObj(p.labels) ? p.labels : {}) };
    this.debug = Boolean(p.debug);
    this.size = null;
    this.zoom = 1;
    this.minZoom = 0.1;
    this.pan = { x: 0, y: 0 };
    this.placed = false;
    this.auto = true; // no one has moved the view yet: it follows the graph as it grows
    this.open = new Set(); // cards showing their records
    this.press = null;
    this.geo = null;
    this.stats = { renders: 0, totalMs: 0, maxMs: 0, shed: 0, worstNarrow: 0, worstFull: 0 };
    this.sleep = (ms) => new Promise((r) => setTimeout(r, ms));
    this.feed = new Feed({ hc: runHc, live: () => terminals(), sleep: (ms) => this.sleep(ms), localHost });
    cx.spawn(async (cx) => {
      this.sleep = (ms) => cx.sleep(ms);
      for (;;) {
        await this.feed.tick().catch(() => false);
        this.reshape(); // also every poll: finished cards leave their window with the clock
        cx.notify(); // ages tick at the poll rate
        await Promise.race([cx.sleep(POLL_MS), new Promise((wake) => { this.wake = wake; })]);
      }
    });
    cx.spawn(async (cx) => {
      for (;;) {
        const command = await nextCommand();
        if (command === "zoom-in") this.nudge(1.18);
        else if (command === "zoom-out") this.nudge(0.85);
        else if (command === "fit") { this.auto = false; this.fit(); }
        else if (command === "live") this.goLive();
        else if (command === "shells") this.toggleShells();
        else continue;
        cx.notify();
      }
    });
    if (this.debug) cx.spawn(async (cx) => {
      for (;;) {
        await cx.sleep(1000);
        await fs.writeFile(`${appHome()}/${MOD}-stats.json`, JSON.stringify({ ...this.stats, nodes: this.geo?.g.nodes.length ?? 0, zoom: this.zoom, size: this.size, state: this.feed.state, at: Date.now() }));
      }
    });
  }

  // ---- the graph, rebuilt each poll; connectors only when a card moved.

  regions() {
    const f = this.feed;
    return [{ name: "", label: f.host || "this laptop", state: "local" }, ...f.machines.map((m) => ({ name: m.name, label: this.labels[m.name] ?? m.name, state: m.state }))];
  }

  reshape() {
    const now = Date.now();
    const base = this.regions();
    const g = buildGraph(this.feed.sessions, { now, keepMs: this.keepMs, showShells: this.showShells, machines: base.map((r) => r.name) });
    for (const k of [...this.open]) if (!g.byKey.has(k)) this.open.delete(k);
    const regions = g.machines.map((name) => base.find((r) => r.name === name) ?? { name, label: name, state: "unknown" });
    const L = layout(g, regions, this.open);
    const edges = edgeCurves(g, L);
    const sig = JSON.stringify([L.pos, edges.map((e) => [e.from, e.to, e.kind])]);
    if (sig !== this.geoSig) { this.geoSig = sig; this.edgeCache = null; }
    this.geo = { g, L, edges, dock: dock(g.nodes) };
    if (!this.placed) this.place();
    else if (this.auto) this.follow();
  }

  toggleShells() {
    this.showShells = !this.showShells;
    this.reshape();
  }

  toggle(key) {
    this.auto = false;
    if (this.open.has(key)) this.open.delete(key);
    else this.open.add(key);
    this.reshape();
  }

  // Double-click: show that terminal without writing to it. Its pane if one shows it,
  // else a peek over the tab. A finished terminal has nothing to show.
  show(n) {
    if (!isLive(n)) return;
    if (panes().some((p) => p.terminal === n.address)) run("pane.focus", { terminal: n.address });
    else run("terminal.peek", { terminal: n.address });
  }

  // ---- where the view looks.

  narrow() {
    return (this.size?.width ?? 0) < NARROW;
  }

  stage() {
    return { width: this.size?.width ?? 0, height: Math.max(0, (this.size?.height ?? 0) - this.headH()) };
  }

  headH() {
    return this.narrow() ? 44 : 64;
  }

  place() {
    if (!this.geo || !this.size) return;
    this.placed = true;
    this.follow();
  }

  // A panel opens on the newest working session at a readable size; a wide view fits all.
  follow() {
    const key = this.narrow() ? this.geo.dock[0]?.key : null;
    if (key) this.focusCard(key);
    else this.fit();
  }

  focusCard(key) {
    const pos = this.geo?.L.pos[key];
    if (!pos) return;
    const box = this.stage();
    this.zoom = Math.max(this.minZoom, Math.min(1, (box.width - 32) / CARD_W));
    const z = this.zoom;
    this.pan = { x: box.width / 2 - (pos.nodeX + pos.nodeW / 2) * z, y: (this.narrow() ? 60 : 80) - pos.nodeY * z };
  }

  goLive() {
    const key = this.geo?.dock[0]?.key;
    if (!key) return;
    this.auto = true;
    this.focusCard(key);
  }

  fit() {
    if (!this.geo || !this.size) return;
    const { width: w, height: h } = this.geo.L;
    const box = this.stage();
    const margin = this.narrow() ? 32 : 96;
    const best = Math.min(1.2, (box.width - margin) / w, (box.height - margin) / h);
    this.minZoom = Math.max(0.04, Math.min(0.1, best));
    this.zoom = Math.max(this.minZoom, best);
    this.pan = { x: (box.width - w * this.zoom) / 2, y: Math.max(56, (box.height - h * this.zoom) / 2) };
  }

  nudge(factor) {
    this.auto = false;
    this.zoomBy(factor);
  }

  zoomBy(factor, origin) {
    const box = this.stage();
    const point = origin ?? { x: box.width / 2, y: box.height / 2 };
    const next = Math.max(this.minZoom, Math.min(MAX_ZOOM, this.zoom * factor));
    const wx = (point.x - this.pan.x) / this.zoom, wy = (point.y - this.pan.y) / this.zoom;
    this.pan = { x: point.x - wx * next, y: point.y - wy * next };
    this.zoom = next;
  }

  resized(size) {
    const before = this.stage();
    this.size = size;
    if (!this.placed) return this.place();
    if (this.auto) return this.follow();
    const after = this.stage();
    this.pan = { x: this.pan.x + (after.width - before.width) / 2, y: this.pan.y + (after.height - before.height) / 2 };
  }

  // ---- connectors: GPU paths built once per zoom (and layout), only moved by a pan.

  edgeLayer(c) {
    const key = `${this.zoom}|${lit()}`;
    if (this.edgeCache?.key !== key) {
      const z = this.zoom;
      const paths = [];
      for (const e of this.geo.edges) {
        const { x1, y1, ax, ay, bx, by, x2, y2 } = e.curve;
        const color = e.kind === "active" ? c.accent : e.cross ? c.faint : c.line;
        let path = PathBuilder.stroke(e.kind === "active" ? 1.5 : 1.5);
        if (e.kind === "active") path = path.dash_array([5, 8]);
        paths.push({ path: path.move_to(x1 * z, y1 * z).cubic_bezier_to(x2 * z, y2 * z, ax * z, ay * z, bx * z, by * z).build(), color });
        const s = 10.5; // agenttrail's marker: 7 units of a 1.5 stroke
        paths.push({ path: PathBuilder.fill().add_polygon([[(x2 - s) * z, (y2 - s / 2) * z], [x2 * z, y2 * z], [(x2 - s) * z, (y2 + s / 2) * z]], true).build(), color });
      }
      this.edgeCache = { key, paths };
    }
    const { width, height } = this.geo.L;
    const layer = (p) => window.paint_path(p.path, p.color).absolute().left(0).top(0).w(width * this.zoom).h(height * this.zoom);
    return div().absolute().left(this.pan.x).top(this.pan.y).w(1).h(1).children(this.edgeCache.paths.map(layer));
  }

  // About 40 dashed lines: a grid of polygons once cost agenttrail 40 ms and its view.
  grid(c) {
    const { width, height } = this.size;
    const key = `${width}x${height}|${lit()}`;
    if (this.gridCache?.key !== key) {
      let path = PathBuilder.stroke(2).dash_array([2, DOT - 2]);
      for (let y = 1; y < height; y += DOT) path = path.move_to(0, y).line_to(width, y);
      this.gridCache = { key, path: path.build() };
    }
    return window.paint_path(this.gridCache.path, c.dot).absolute().left(0).top(0).size_full();
  }

  // ---- cards: every length is a world length times the zoom.

  text(str, { x, y, size, color, mono = false, weight = 400, right = null }) {
    const z = this.zoom;
    const el = div().absolute().top((y - size * 0.975) * z).whitespace_nowrap().text_size(size * z).line_height(`${size * 1.25 * z}px`)
      .font_family(mono ? MONO : SANS).font_weight(weight).text_color(color).child(str);
    return right == null ? el.left(x * z) : el.right(right * z);
  }

  ring(size, x, y, color, width) {
    const z = this.zoom;
    return div().absolute().left((x - size / 2) * z).top((y - size / 2) * z).w(size * z).h(size * z).rounded(size * z).border(width * z).border_color(color);
  }

  disc(c, x, y, color, child) {
    const z = this.zoom;
    return div().absolute().left((x - 9) * z).top((y - 9) * z).w(18 * z).h(18 * z).rounded(18 * z).bg(color).flex().items_center().justify_center()
      .text_size(12 * z).font_weight(700).font_family(SANS).text_color("#ffffff").child(child);
  }

  statusIcon(c, n, w) {
    const z = this.zoom, x = w - 26, y = 26;
    const check = () => svg(`${ASSET}/check.svg`).w(18 * z).h(18 * z).text_color("#ffffff");
    const ring = ringOf(n);
    if (ring === "working") return [this.ring(18, x, y, c.line, 2), svg(`${ASSET}/arc.svg`).absolute().left((x - 11) * z).top((y - 11) * z).w(22 * z).h(22 * z).text_color(c.accent).spin(1100)];
    if (ring === "done") return [this.disc(c, x, y, c.done, check())];
    if (ring === "blocked") return [this.disc(c, x, y, c.danger, "!")];
    if (ring === "finished") return [n.exitCode && n.exitCode !== 0 ? this.disc(c, x, y, c.danger, "!") : this.disc(c, x, y, c.faint, check())];
    return [this.ring(18, x, y, ring === "idle" ? c.dim : c.faint, 2)];
  }

  agentIcon(c, n, x, y, size) {
    const z = this.zoom;
    const box = (el) => el.absolute().left((x - size / 2) * z).top((y - size / 2) * z).w(size * z).h(size * z);
    const icon = n.icon || ICONS[n.agent];
    if (icon) return n.tint ? box(svg(icon)).text_color(c.soft) : box(image(icon));
    return box(div()).flex().items_center().justify_center().text_size(11 * z).font_weight(700).font_family(MONO).text_color(c.dim).child(String(n.agent || "?")[0].toUpperCase());
  }

  card(c, n, pos, now) {
    const z = this.zoom, w = pos.nodeW, h = pos.nodeH;
    const open = this.open.has(n.key);
    const working = isWorking(n);
    const live = isLive(n);
    const edge = open || working ? c.accent : n.status === "blocked" && live ? c.danger : c.line;
    const strong = edge !== c.line;
    const recs = n.records.length;
    const third = working && n.msg ? n.msg : live ? STATUS[ringOf(n)] ?? STATUS.none : `Finished${n.exitCode != null ? ` · exit ${n.exitCode}` : ""}`;
    const age = ago(n.createdMs, now);
    const meta = [n.key, n.turn ? `turn ${n.turn}` : "", age, n.ghostParent ? `from ${n.ghostParent}` : ""].filter(Boolean).join(" · ");
    const ports = [0, w].map((x) => div().absolute().left((x - 4) * z).top((h / 2 - 4) * z).w(8 * z).h(8 * z).rounded(8 * z).bg(c.raised).border(1).border_color(c.faint));
    return div().id(`n-${n.key}`).absolute()
      .left(this.pan.x + pos.nodeX * z).top(this.pan.y + pos.nodeY * z).w(w * z).h(h * z)
      .rounded(12 * z).bg(working ? c.cardLive : c.card).border(strong ? 1.5 : 1).border_color(edge).cursor_pointer()
      .when(!live, (el) => el.opacity(0.45))
      .hover((s) => s.bg(c.cardHover).border_color(strong ? edge : c.faint))
      .on_mouse_down("left", (_e, cx) => cx.stop_propagation())
      .on_click((e, cx) => {
        this.toggle(n.key); // on a double-click this undoes the first click's toggle
        if (e.click_count >= 2) this.show(n);
        cx.notify();
      })
      .child(this.text(cut(n.where || n.cwd || n.agent, 44), { x: 16, y: 24, size: 11, color: c.faint, mono: true, weight: 500 }))
      .children(this.statusIcon(c, n, w))
      .child(this.agentIcon(c, n, w - 56, 26, 16))
      .child(this.text(cut(n.title || n.agent || n.key, 34), { x: 16, y: 52, size: 15, color: c.text, weight: 600 }))
      .child(this.text(cut(third, 56), { x: 16, y: 76, size: 12, color: working && n.msg ? c.soft : c.dim }))
      .child(this.text(cut(meta, 60), { x: 16, y: 96, size: 11, color: c.faint, mono: true }))
      .child(this.text(recs ? (open ? "HIDE RECORDS ↑" : `SHOW RECORDS ↓ · ${recs}`) : open ? "NO RECORDS ↑" : "NO RECORDS", { x: 16, y: 118, size: 11, color: open ? c.accent : recs ? c.dim : c.faint, mono: true, weight: 500 }))
      .when(n.children > 0, (el) => el.child(this.text(`${n.children} SPAWNED`, { right: 16, y: 118, size: 11, color: c.faint, mono: true })))
      .children(ports);
  }

  recordRow(c, r, top) {
    const z = this.zoom;
    const st = r.state;
    const marker = st === "working"
      ? div().w(22 * z).h(22 * z).rounded(22 * z).border(1.5 * z).border_color(c.accent).flex_none().relative()
        .child(svg(`${ASSET}/arc.svg`).absolute().left(-1.5 * z).top(-1.5 * z).w(22 * z).h(22 * z).text_color(c.accent).spin(1100))
      : st === "done" || st === "finished"
        ? div().w(22 * z).h(22 * z).rounded(22 * z).bg(c.done).flex().items_center().justify_center().flex_none().child(svg(`${ASSET}/check.svg`).w(18 * z).h(18 * z).text_color("#ffffff"))
        : div().w(22 * z).h(22 * z).rounded(22 * z).border(1.5 * z).border_color(c.faint).flex_none();
    const pill = st === "working" ? null : [st ? st[0].toUpperCase() + st.slice(1) : "Unknown", st === "done" ? c.completeText : c.dim, st === "done" ? c.completeBg : c.hover];
    return h_flex().absolute().left(0).top(top * z).w(CARD_W * z).h(ROW_H * z).px(8 * z).gap(8 * z).items_center()
      .child(div().w(24 * z).h(24 * z).flex().items_center().justify_center().flex_none().child(marker))
      .child(div().flex_1().min_w(0).truncate().text_size(12 * z).font_weight(500).font_family(SANS).text_color(c.text).child(r.title))
      .when(st === "working", (el) => el.child(div().flex_none().text_size(12 * z).text_color(c.dim).child("Running")))
      .when(Boolean(pill), (el) => el.child(div().flex_none().h(22 * z).px(8 * z).rounded(22 * z).bg(pill[2]).text_color(pill[1]).text_size(11 * z).flex().items_center().child(pill[0])));
  }

  detail(c, n, pos) {
    const z = this.zoom;
    const x = this.pan.x + pos.nodeX * z, y = this.pan.y + (pos.nodeY + pos.nodeH + 24) * z;
    const stageH = this.stage().height;
    const rows = [];
    n.records.forEach((r, i) => {
      const ry = y + i * (ROW_H + 1) * z;
      if (ry > stageH || ry + ROW_H * z < 0) return; // off screen: never built
      if (Date.now() - this.t0 > RENDER_BUDGET_MS) { this.shed += 1; return; }
      rows.push(this.recordRow(c, r, i * (ROW_H + 1)));
    });
    return [
      div().absolute().left(x + pos.nodeW / 2 * z).top(y - 24 * z).w(1).h(24 * z).bg(c.faint),
      div().id(`d-${n.key}`).absolute().left(x).top(y).w(pos.detailW * z).h(pos.detailH * z).rounded(16 * z).bg(c.surface).overflow_hidden()
        .on_mouse_down("left", (_e, cx) => cx.stop_propagation())
        .children(n.records.length ? rows : [this.text("No subagents or monitors.", { x: 16, y: 38, size: 12, color: c.dim })]),
    ];
  }

  canvas(c, now) {
    const { width, height } = this.stage();
    const z = this.zoom;
    const { g, L } = this.geo;
    const regions = L.regions.map((r) => {
      const label = `${String(r.label).toUpperCase()} · ${r.state === "local" ? "THIS LAPTOP" : String(r.state).toUpperCase()}`;
      const bad = r.state !== "local" && r.state !== "connected";
      return div().absolute().left(this.pan.x + r.x * z).top(this.pan.y + r.y * z).w(r.w * z).h(r.h * z).rounded(26 * z).bg(c.region).border(1.5).border_color(bad ? c.danger + "88" : c.line)
        .child(this.text(label, { x: 28, y: 38, size: 15, color: bad ? c.danger : c.faint, mono: true, weight: 600 }))
        .when(r.count === 0, (el) => el.child(this.text("No agent sessions", { x: 28, y: 86, size: 12, color: c.faint })));
    });
    const nodes = g.nodes.flatMap((n) => {
      if (Date.now() - this.t0 > RENDER_BUDGET_MS) { this.shed += 1; return []; } // a missing card beats a dead view
      const pos = L.pos[n.key];
      const x = this.pan.x + pos.x * z, y = this.pan.y + pos.y * z;
      if (x > width || y > height || x + pos.w * z < 0 || y + pos.h * z < 0) return []; // a mod pays per element
      return [this.card(c, n, pos, now), ...(pos.detailH ? this.detail(c, n, pos) : [])];
    });
    return [...regions, this.edgeLayer(c), ...nodes];
  }

  // ---- overlays, fixed to the pane.

  tool(c, id, child, action, on = false) {
    return div().id(id).w(28).h(28).flex().flex_none().items_center().justify_center().rounded(8).text_color(on ? c.accent : c.dim).text_size(16).cursor_pointer()
      .hover((s) => s.bg(c.hover).text_color(c.text)).on_click(action).child(child);
  }

  tools(c) {
    const inset = this.narrow() ? 8 : 24;
    return h_flex().id("tools").absolute().left(inset).top(inset).p(4).gap(4).items_center().rounded(12).border(1).border_color(c.line).bg(c.overlay).shadow_lg()
      .on_mouse_down("left", (_e, cx) => cx.stop_propagation())
      .child(this.tool(c, "zoom-out", "−", (_e, cx) => { this.nudge(0.85); cx.notify(); }))
      .child(div().w(44).text_center().text_size(11).font_family(MONO).text_color(c.dim).child(`${Math.round(this.zoom * 100)}%`))
      .child(this.tool(c, "zoom-in", "+", (_e, cx) => { this.nudge(1.18); cx.notify(); }))
      .child(div().w(1).h(16).mx(4).bg(c.line))
      .child(this.tool(c, "fit", svg(`${ASSET}/fit.svg`).w(14).h(14), (_e, cx) => { this.auto = false; this.fit(); cx.notify(); }))
      .when(this.geo.dock.length > 0, (el) => el.child(this.tool(c, "live", svg(`${ASSET}/live.svg`).w(14).h(14), (_e, cx) => { this.goLive(); cx.notify(); })));
  }

  regionLabel(machine) {
    return machine ? this.labels[machine] ?? machine : this.feed.host || "this laptop";
  }

  dockCard(c, n, now) {
    return v_flex().id(`run-${n.key}`).px(14).py(12).rounded(14).border(1).border_color(c.line).bg(c.overlay).shadow_lg().flex_none().cursor_pointer()
      .hover((s) => s.border_color(c.faint))
      .on_click((_e, cx) => { this.auto = false; this.focusCard(n.key); cx.notify(); })
      .child(h_flex().gap(8).items_center()
        .child(div().flex_none().text_size(13).font_weight(600).text_color(c.text).child(this.regionLabel(n.machine)))
        .child(div().flex_1().min_w(0).truncate().text_size(11.5).text_color(c.faint).child(`· ${n.where || n.key}`))
        .child(div().flex_none().w(6).h(6).rounded(6).bg(c.success).loop("opacity", { from: 0.35, to: 1, period: 1600 }))
        .child(div().flex_none().text_size(11.5).text_color(c.faint).child(ago(n.createdMs, now))))
      .child(div().mt(6).truncate().text_size(12.5).text_color(n.msg ? c.text : c.dim).child(n.msg || "Working"))
      .when(Boolean(n.title), (el) => el.child(div().mt(5).truncate().text_size(11.5).font_family(MONO).text_color(c.dim).child(n.title)));
  }

  dockView(c, now) {
    const list = this.geo.dock;
    if (!list.length) return div();
    const low = (this.size?.width ?? 0) < SIDE_DOCK;
    const shown = low ? list.slice(0, 1) : list;
    const box = v_flex().id("dock").absolute().gap(low ? 6 : 10);
    return (low ? box.left(8).right(8).bottom(8) : box.right(24).top(24).w(340))
      .on_mouse_down("left", (_e, cx) => cx.stop_propagation())
      .when(!low, (el) => el.child(div().px(10).py(5).rounded(10).border(1).border_color(c.line).bg(c.overlay).truncate().text_size(10.5).font_weight(600).font_family(MONO).text_color(c.faint)
        .child(`NOW · ${list.length} WORKING`)))
      .children(shown.map((n) => this.dockCard(c, n, now)));
  }

  header(c) {
    const narrow = this.narrow();
    const s = this.feed.state;
    const nodes = this.geo?.g.nodes ?? [];
    const working = nodes.filter(isWorking).length;
    const live = nodes.filter(isLive).length;
    const machines = this.feed.machines.length + 1;
    const pill = s.kind === "error" ? [c.danger, "hc not answering"] : s.kind === "loading" ? [c.dim, "Reading hc"] : working ? [c.success, narrow ? `${working} working` : `Working · ${working}`] : [c.dim, "Idle"];
    return h_flex().h(narrow ? 44 : 64).px(narrow ? 12 : 24).gap(narrow ? 8 : 10).items_center().flex_none().bg(c.bg).border_b(1).border_color(c.hover)
      .child(svg(`${ASSET}/mark.svg`).w(narrow ? 22 : 28).h(narrow ? 22 : 28).flex_none().text_color(c.accent))
      .child(v_flex().flex_1().min_w(0).child(div().truncate().text_size(14).font_weight(600).text_color(c.text).child("Session graph"))
        .when(!narrow, (el) => el.child(div().truncate().text_size(12).text_color(c.dim).child(`${live} live · ${nodes.length - live} finished · ${machines} machines`))))
      .child(h_flex().flex_none().h(24).px(8).gap(6).items_center().rounded(8).border(1).border_color(c.line).text_size(12).text_color(pill[0])
        .child(div().w(6).h(6).rounded(6).bg(pill[0]))
        .child(pill[1]))
      .child(this.tool(c, "shells", svg(`${ASSET}/shells.svg`).w(14).h(14), (_e, cx) => { this.toggleShells(); cx.notify(); }, this.showShells));
  }

  notice(c) {
    const s = this.feed.state;
    const words = s.kind === "error" ? [s.error, "hc ls --all --json did not answer. The view tries again every 3 seconds."] : ["Reading hc…", null];
    return v_flex().id("notice").size_full().p(this.narrow() ? 16 : 24)
      .child(div().text_size(14).font_weight(600).text_color(c.text).child(words[0]))
      .when(Boolean(words[1]), (el) => el.child(div().mt(6).text_size(13).text_color(c.dim).child(words[1])));
  }

  render() {
    const started = Date.now();
    this.t0 = started;
    this.shed = 0;
    const c = lit() ? LIGHT : DARK;
    const now = Date.now();
    const ready = Boolean(this.geo && this.size && this.feed.state.at);
    const root = v_flex().id("root").size_full().min_h(0).bg(c.bg).font_family(SANS)
      .on_size_change((size, cx) => {
        if (size.width === this.size?.width && size.height === this.size?.height) return;
        this.resized(size);
        cx.notify();
      })
      .child(this.header(c))
      .child(div().id("canvas").relative().flex_1().min_h(0).overflow_hidden().bg(c.bg)
        .when(Boolean(this.press), (el) => el.cursor_grabbing())
        .when(ready && !this.press, (el) => el.cursor_grab())
        .on_mouse_down("left", (e, cx) => { this.press = { x: e.position.x, y: e.position.y, px: this.pan.x, py: this.pan.y }; cx.notify(); })
        .on_mouse_move((e, cx) => {
          if (!this.press) return;
          this.auto = false;
          this.pan = { x: this.press.px + e.position.x - this.press.x, y: this.press.py + e.position.y - this.press.y };
          cx.notify();
        })
        .on_mouse_up("left", (_e, cx) => { this.press = null; cx.notify(); })
        .on_hover((hovered, cx) => { if (!hovered && this.press) { this.press = null; cx.notify(); } })
        .on_scroll_wheel((e, cx) => {
          this.auto = false;
          if (e.modifiers.platform || e.modifiers.control) {
            const local = e.local_position ?? { x: e.position.x, y: e.position.y - this.headH() };
            this.zoomBy(Math.exp(Math.max(-60, Math.min(60, e.delta.y)) * 0.004), local);
          } else this.pan = { x: this.pan.x + e.delta.x, y: this.pan.y + e.delta.y };
          cx.notify();
        })
        .when(ready, (el) => el.child(this.grid(c)).children(this.canvas(c, now)).child(this.tools(c)).child(this.dockView(c, now)))
        .when(!ready && Boolean(this.size), (el) => el.child(this.notice(c))));
    const ms = Date.now() - started;
    this.stats.renders += 1;
    this.stats.totalMs += ms;
    if (this.shed) this.stats.shed += 1;
    this.stats.maxMs = Math.max(this.stats.maxMs, ms);
    const worst = this.narrow() ? "worstNarrow" : "worstFull";
    this.stats[worst] = Math.max(this.stats[worst], ms);
    return root;
  }
}
