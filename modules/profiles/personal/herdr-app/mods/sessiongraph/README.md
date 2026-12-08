# Session Graph

A herdr-app mod for this laptop. It draws a live graph of agent sessions on every
machine herdr-core reaches: which session spawned which, what each one is doing now,
and the subagents and monitors running inside each. Read-only.

Installed by home-manager: `modules/profiles/personal/herdr-app.h.nix` adds this
folder to `fi.herdrApp.extraMods`, and the herdr-app activation copies it to
`~/.config/herdr-app/mods/sessiongraph`. Edit it here, not in `~/.config`. To try a
change without a new generation, copy the folder over the installed one.

## Design note

### Data flow

```
every 3 s (main.js loop)
  Feed.tick()                                     feed.js, pure
    hc machine ls --json        once a minute     host names, for parent aliases
    hc ls --all --json          every poll        every terminal, live and finished, with parent
    terminals()                 every poll        Herdr's live view: report.msg, records, title, times
    hc get <addr> --json        only when needed  finished or changed terminals Herdr no longer describes
    mergeSessions()             one list, every parent resolved to a canonical key
  buildGraph() / layout() / edgeCurves() / dock() graph.js, pure
  render()                                        main.js, the view
```

- `hc ls --all` is the source of structure. On hc 0.1.23 it already carries `parent`
  (omitted when null), but not `records`, `status.msg`, `title` or times.
- Herdr's `terminals()` is a free, live copy of every *live* terminal on every
  machine, with `report` (`{app, state, msg}`) and `records`. It has no finished
  terminals. Live sessions therefore never need `hc get`.
- `hc get` runs only for terminals not in `terminals()` whose `state|status|turn`
  differs from the last get (`needsGet`), at most 12 per poll. In practice that is
  a terminal that just finished (for `finished_ms`, `exit_code`, last records) and
  each finished terminal once at startup.
- Every hc call goes through `exec("hc", …, {timeout: 8000})` and is also raced
  against an 8 s sleep, so a hung call costs one poll, never the loop. `hc()` is
  the fallback if `hc` is not on PATH.
- The view redraws every poll so ages tick. Connectors are rebuilt only when the
  zoom or a card position changes.

### How addresses are resolved (`feed.js`)

A parent is written relative to whoever answers. Seen from this laptop's `hc`:

| case (verified 2026-12-08) | laptop's `ls` shows | resolves to |
|---|---|---|
| laptop `t17` ran `hc run --on anvil` | `parent: "t17"` | `t17` (this laptop) |
| `anvil/t1s` ran `hc run` on anvil | `parent: "anvil/t1s"` | `anvil/t1s` |
| `mixer/t25` (homelab) ran `hc run --on anvil` | `parent: "homelab/t25"` | `mixer/t25` |

The laptop's core rewrites its own host name to a bare id and prefixes same-machine
parents, but a parent on a *third* machine keeps that machine's **host name**
(`homelab`), while this laptop calls it `mixer`. A remote core's own view (`hc exec
--on anvil -- hc get t1q`) shows bare ids as its own and this laptop as `oven/t17`.

So `resolveParent(parent, aliases, viewer = "")`:
- bare `tN` belongs to the viewer (this laptop for `ls` here);
- `X/tN` maps `X` through the alias table: each machine's name, each machine's
  `host` from `hc machine ls`, and this laptop's host name (`uname -n`) to "";
- an unknown prefix stays as reported; the card shows `from <parent>` and the
  child becomes a root.

Region labels use this laptop's machine names, with `mixer` shown as `HOMELAB`
(`LABELS` in `main.js`, or a `labels` prop).

### Poll cadence

- `hc ls --all --json`: every 3 s, and the loop never overlaps itself.
- `hc machine ls --json`: once a minute.
- `hc get`: only for new or changed terminals Herdr's live view lacks, ≤ 12 a poll.
- Each `ls`/`get` takes about 5 ms locally.

### Verified on this laptop, and not

Verified on 2026-12-08 (herdr-app 0.1.20, hc 0.1.23):
- `hc ls --all --json` lists every machine's terminals with prefixes. One `ls` is
  enough, so there is no `hc exec --on <m>` per machine.
- The three parent cases in the table above, by spawning `sleep` children.
- `terminals()` holds all live terminals on every machine, with `report.msg` and
  `records`, and no finished ones.
- Done-when run: a homelab terminal ran `hc run --on anvil --bg --rm -- sleep 30`.
  Through `feed.js` and `graph.js` against live hc, the anvil child showed
  `parent mixer/t26`, depth 2, within one poll. It left the graph when it ended.
- In the panel: regions per machine with state, cards with `status.msg`, records
  (titan and homelab subagents and a monitor) under SHOW RECORDS, cross-region
  dashed edges, dock. Worst render 4 ms with 15 cards (debug stats).
- `herdr-app check` passes; `node --test test/` passes.

Not verified:
- A render with 30 cards. The pure layout of 30 takes under 5 ms in tests, and
  15 cards rendered in 4 ms.
- Double-click: it calls `pane.focus {terminal}` if a pane shows that terminal,
  else `terminal.peek {terminal}`. Neither writes to the terminal. Not clicked
  through by hand.
- Whether `terminals()` maps `homelab/…` parents to `mixer/…` itself. The mod does
  not rely on it: parents come from `ls` and are resolved here.
- A machine in a state other than `connected`. Its region border turns red with
  the state word.

## What it draws

- Header: mark, `N live · M finished · K machines`, a status pill, and the shells
  toggle.
- Dotted canvas with one region per machine (`OVEN · THIS LAPTOP`,
  `HOMELAB · CONNECTED`, `ANVIL · …`, `TITAN · …`), stacked in that order.
- One card per agent terminal, plus any terminal that is part of a spawn tree. Plain
  shells are hidden unless the toggle is on. Each card shows `where`, the title, an
  agent icon, a status ring (spinner, idle, done, blocked, finished), `status.msg`
  while working, `address · turn · age`, and SHOW RECORDS / `N SPAWNED`.
- Columns by spawn depth (roots on the left, across machines); rows grouped by
  machine; a child sits level with its parent when they share a region.
- Finished terminals stay faded for 2 h (`keepHours` prop).
- Parent edges: a solid curve with an arrowhead. They are dashed in accent while
  either end works. Cross-machine edges are lighter and run between regions.
- Dock: up to four working sessions with machine, `where`, `status.msg`, age and
  title. Under 1040 px wide it shows one, at the bottom. Click one to centre its card.
- Tools: zoom −/+, fit, live. Drag or scroll to pan; ctrl/cmd-scroll zooms.
- Click a card to open its records; double-click to focus or peek its terminal.

Commands for keys or `herdr-app do`: `sessiongraph.zoom-in`, `zoom-out`, `fit`,
`live`, `shells`.

Props (all optional): `keepHours` (2), `showShells` (false), `labels`
(`{ "mixer": "homelab" }`), `debug` (writes `sessiongraph-stats.json` with render
timings to the app home; the only thing this mod ever writes).

## Files

- `mod.json`: `place: right`, `size: 340`.
- `main.js`: the view, render budget (sheds record rows, then cards, past 28 ms).
- `feed.js`: polling, parsing, change detection, address resolution. No Herdr imports.
- `graph.js`: visibility, depth, layout, edges, dock. No Herdr imports.
- `test/`: `node --test test/`.
- `*.svg`: own icons. Agent marks come from Herdr's `icons/`.

Frame, colours and the render-budget approach follow agenttrail
(github.com/sodiumsun/agenttrail, `herdr/agenttrail`, MIT, © 2026 Kelly Sun).
There is no expand/collapse, so agenttrail's `hostOf` is not needed.
