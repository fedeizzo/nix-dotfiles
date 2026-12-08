// The session graph's data: what hc says about every terminal on every machine, merged
// into one list of sessions with resolved parents. No Herdr imports: the host passes in
// `hc` (runs hc with a time budget), `live` (Herdr's terminals()), `sleep` and `now`.
// Read-only: the only hc verbs used are `ls`, `get` and `machine ls`.

export const POLL_MS = 3000;
export const MACHINES_MS = 60000; // host names change rarely: `hc machine ls` once a minute
export const CALL_MS = 8000; // budget for one hc call; exec stops at 30 s anyway
export const GETS_PER_TICK = 12; // a burst of new terminals is spread over a few polls
export const VERBS = [["ls", "--all", "--json"], ["machine", "ls", "--json"], ["get"]]; // all this mod ever asks hc

// ---- shapes: hc is local and trusted, but a bad field must never crash a render.

const isObj = (v) => v !== null && typeof v === "object" && !Array.isArray(v);
const text = (v, d = "") => (typeof v === "string" ? v.slice(0, 500) : typeof v === "number" && Number.isFinite(v) ? String(v) : d);
const num = (v) => (typeof v === "number" && Number.isFinite(v) ? v : null);
const ADDRESS = /^(?:([A-Za-z0-9._-]{1,64})\/)?(t[0-9a-z]{1,12})$/;

// "t21" -> { machine: "", id: "t21" }; "anvil/t1n" -> { machine: "anvil", id: "t1n" }; junk -> null.
export function splitAddress(a) {
  const m = typeof a === "string" ? ADDRESS.exec(a) : null;
  return m ? { machine: m[1] ?? "", id: m[2] } : null;
}

export const joinAddress = (machine, id) => (machine ? `${machine}/${id}` : id);

// ---- address resolution.
//
// A parent is written relative to whoever answers. Seen from this laptop's hc (0.1.23):
//   bare "t17"         a terminal on this laptop (the core rewrites its own host name away)
//   "anvil/t1s"        a machine by this laptop's name for it
//   "homelab/t25"      a machine by its host name, when the core could not map it (the
//                      laptop calls that machine "mixer"; anvil, which spawned nothing
//                      itself, learnt the name "homelab" from the spawner)
// Seen from a remote core's own `hc ls` a bare id is that machine's, and this laptop shows
// up by its host name ("oven/t17"). So: bare -> the viewer; a prefix -> through the alias
// table (machine name, its host name, this laptop's host name); anything else stays raw.

// aliases: prefix -> canonical machine ("" = this laptop).
export function aliasTable(machines, localHost) {
  const map = new Map();
  for (const m of machines) if (m.host && !map.has(m.host)) map.set(m.host, m.name);
  if (localHost) map.set(localHost, ""); // after hosts: this laptop is never another machine
  for (const m of machines) map.set(m.name, m.name); // a name always means itself
  return map;
}

export function resolveAddress(addr, aliases, viewer = "") {
  const a = splitAddress(addr);
  if (!a) return null;
  if (!a.machine) return joinAddress(viewer, a.id);
  return aliases.has(a.machine) ? joinAddress(aliases.get(a.machine), a.id) : addr;
}

export const resolveParent = (parent, aliases, viewer = "") => (parent == null || parent === "" ? null : resolveAddress(parent, aliases, viewer));

export const machineOf = (key) => splitAddress(key)?.machine ?? "";

// ---- parsing hc's JSON.

export function parseLs(raw) {
  const d = typeof raw === "string" ? safeJson(raw) : raw;
  if (!isObj(d) || !Array.isArray(d.terminals)) return null;
  const machines = (Array.isArray(d.machines) ? d.machines : []).filter(isObj).map((m) => ({ name: text(m.name), state: text(m.state, "unknown") })).filter((m) => splitAddress(`${m.name}/t1`));
  const terminals = d.terminals.filter(isObj).filter((t) => splitAddress(t.address)).map((t) => ({
    address: t.address, agent: text(t.agent), where: text(t.where), state: text(t.state, "live"), status: text(t.status),
    turn: num(t.turn) ?? 0, cwd: text(t.cwd), parent: typeof t.parent === "string" ? t.parent : null, exitCode: num(t.exit_code),
  }));
  return { machines, terminals };
}

export function parseMachines(raw) {
  const d = typeof raw === "string" ? safeJson(raw) : raw;
  if (!isObj(d) || !Array.isArray(d.machines)) return null;
  return d.machines.filter(isObj).map((m) => ({ name: text(m.name), host: text(m.host), state: text(m.state, "unknown") })).filter((m) => m.name);
}

function safeJson(s) {
  try { return JSON.parse(s); } catch { return null; }
}

const cleanRecords = (r) => (isObj(r) ? Object.entries(r).filter(([, v]) => isObj(v)).map(([id, v]) => ({ id: text(id), app: text(v.app), state: text(v.state), title: text(v.title) || text(id) })) : []);

// What `hc get --json` and Herdr's terminals() add to an ls row. Both carry the same
// fields; terminals() names the agent's report `report` where get names it `status`.
export function parseDetail(raw) {
  const d = typeof raw === "string" ? safeJson(raw) : raw;
  if (!isObj(d)) return null;
  const rep = isObj(d.report) ? d.report : isObj(d.status) ? d.status : {};
  return {
    title: text(d.title), msg: text(rep.msg), app: text(rep.app), records: cleanRecords(d.records),
    createdMs: num(d.created_ms), finishedMs: num(d.finished_ms), statusMs: num(d.status_ms),
    parent: typeof d.parent === "string" ? d.parent : null,
    icon: isObj(d.program) ? text(d.program.icon) : "", tint: isObj(d.program) && d.program.tint === true,
  };
}

// ---- change detection: which terminals need an `hc get` this poll.

export const sigOf = (t) => `${t.state}|${t.status}|${t.turn}`;

// New terminals, and ones whose state, status or turn moved since the last get, unless
// Herdr's live view already has them (it carries everything get would). A get that failed
// leaves the old sig, so it is asked again next poll.
export function needsGet(terminals, seen, liveKeys, limit = GETS_PER_TICK) {
  const out = [];
  for (const t of terminals) {
    if (liveKeys.has(t.address)) continue;
    if (seen.get(t.address) === sigOf(t)) continue;
    out.push(t.address);
    if (out.length >= limit) break;
  }
  return out;
}

// ---- the merged model.

// rows: ls rows; details: address -> detail; aliases as above. Parents come from ls,
// which has them for every row; a detail's parent only fills a gap.
export function mergeSessions(rows, details, aliases) {
  return rows.map((t) => {
    const d = details.get(t.address) ?? null;
    const key = resolveAddress(t.address, aliases) ?? t.address;
    return {
      key, address: t.address, machine: machineOf(key), agent: t.agent, where: t.where, cwd: t.cwd,
      state: t.state, status: t.status, turn: t.turn, exitCode: t.exitCode,
      parent: resolveParent(t.parent ?? d?.parent ?? null, aliases),
      title: d?.title ?? "", msg: d?.msg ?? "", app: d?.app ?? "", records: d?.records ?? [],
      createdMs: d?.createdMs ?? null, finishedMs: d?.finishedMs ?? null, statusMs: d?.statusMs ?? null, icon: d?.icon ?? "", tint: d?.tint ?? false,
      detailed: Boolean(d),
    };
  });
}

// state.kind: loading | ok | error (hc failed: the last good model stays, with the error)
export class Feed {
  constructor({ hc, live = () => null, sleep, now = Date.now, localHost = async () => null }) {
    Object.assign(this, { hc, live, sleep, now, localHost });
    this.machines = []; // from ls: {name, state}
    this.hosts = []; // from machine ls: {name, host}
    this.hostsAt = -Infinity;
    this.host = undefined; // this laptop's host name, once known
    this.aliases = new Map();
    this.details = new Map(); // address -> detail (get or live)
    this.seen = new Map(); // address -> sig at the last get
    this.sessions = [];
    this.state = { kind: "loading", error: null, at: null };
    this.sig = "";
    this.busy = false;
  }

  bounded(work) {
    return Promise.race([work, this.sleep(CALL_MS).then(() => null)]);
  }

  async call(args) {
    const r = await this.bounded(this.hc(args).catch(() => null));
    return r && r.code === 0 ? r.stdout : null;
  }

  async refreshHosts() {
    if (this.host === undefined) this.host = (await this.bounded(this.localHost().catch(() => null))) || null;
    if (this.now() - this.hostsAt < MACHINES_MS) return;
    const list = parseMachines(await this.call(["machine", "ls", "--json"]));
    if (list) { this.hosts = list; this.hostsAt = this.now(); }
  }

  // Herdr's live view, by address: free, current, and with the agent's report.
  liveDetails() {
    const out = new Map();
    let list = null;
    try { list = this.live(); } catch { list = null; }
    for (const t of Array.isArray(list) ? list : []) {
      if (!isObj(t) || !splitAddress(t.address)) continue;
      const d = parseDetail(t);
      if (d) out.set(t.address, d);
    }
    return out;
  }

  // Resolves true when what to draw changed.
  async tick() {
    if (this.busy) return false;
    this.busy = true;
    try {
      await this.refreshHosts();
      const ls = parseLs(await this.call(["ls", "--all", "--json"]));
      if (!ls) return this.settle({ kind: "error", error: "hc ls gave no answer", at: this.state.at });
      this.machines = ls.machines;
      this.aliases = aliasTable([...this.hosts, ...ls.machines], this.host);
      const live = this.liveDetails();
      for (const [a, d] of live) this.details.set(a, d);
      for (const a of needsGet(ls.terminals, this.seen, new Set(live.keys()))) {
        const d = parseDetail(await this.call(["get", a, "--json"]));
        if (!d) continue;
        this.details.set(a, d);
        const row = ls.terminals.find((t) => t.address === a);
        if (row) this.seen.set(a, sigOf(row));
      }
      const here = new Set(ls.terminals.map((t) => t.address));
      for (const a of [...this.details.keys()]) if (!here.has(a)) { this.details.delete(a); this.seen.delete(a); }
      this.sessions = mergeSessions(ls.terminals, this.details, this.aliases);
      return this.settle({ kind: "ok", error: null, at: this.now() });
    } finally {
      this.busy = false;
    }
  }

  // Changed means a session or machine changed, never only the clock.
  settle(state) {
    const sig = JSON.stringify({ k: state.kind, e: state.error, m: this.machines, s: this.sessions });
    this.state = state;
    if (sig === this.sig) return false;
    this.sig = sig;
    return true;
  }
}
