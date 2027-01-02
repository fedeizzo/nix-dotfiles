---
name: herdr-nodes
description: Run jobs or start Claude sessions on the other nodes, mixer (homelab), anvil (forge) and titan (kronos), through herdr-core's `hc`, as children of the current session. Only when the user explicitly asks to run, delegate or spawn something on another machine or node; never on Claude's own initiative.
disable-model-invocation: true
---

# Running work on other nodes with `hc`

herdr-core (`hc`) runs programs in terminals that stay alive, here or on another
machine. The user invoked this skill to move work off this machine: long builds,
tests, benchmarks, parallel jobs, or a whole Claude session working on its own.
Spawn on other nodes only what the user asked for; don't start extra jobs or
sessions there on your own.

**Run `hc` directly in this session, never through `ssh <node> hc ...`.** `hc run`
takes the parent from `$HC_TERMINAL_ID`, the terminal it runs in, and the parent
can't be changed later. SSH doesn't pass that variable on, so a terminal started
that way has no parent: it doesn't show in the Herdr window and can't tell this
session when it finishes.

## The nodes

| `--on` name | host | user | notes |
|---|---|---|---|
| `mixer` (on homelab itself: no `--on`) | homelab | mixer | main server, 32 cores, 125 GiB |
| `anvil` | forge | anvil | 32 cores, 123 GiB, AMD iGPU with unified memory; runs llama-swap models |
| `titan` | kronos | titan | 32 cores, 187 GiB, Strix Halo iGPU with 180 GiB for the GPU; runs llama-swap models |

Start with `hc machine ls`: it lists the names `--on` accepts and whether each
is `connected`. A machine in any other state can't take work right now; tell the
user instead of trying. The laptop (oven) knows all three nodes, homelab knows anvil
and titan. anvil and titan know no machines themselves, so a session
started there can't spawn further: give it all the work it needs.

homelab and forge (anvil) are wired directly by two USB4 cables. For a job that
needs two nodes at once (tensor-parallel inference, distributed jobs, large
transfers), use homelab and anvil; titan (kronos) is not on the link. Measured
`ib_write_bw` across both cables is about 65-70 Gb/s (about 40-46 Gb/s if the
boot-time H2H setting did not apply), not 80. The cables carry RDMA only, not IP:
`thunderbolt_net` is blacklisted and the donnerkeule driver (`thunderbolt_ibverbs`)
exposes them as ibverbs devices; one QP on any of them stripes across both cables.
Device names follow the USB4 domain (`usb4_rdma0`/`1` on one, `usb4_rdma5`/`6` on
the other) and a name disappears when its cable is down: take the first device
`ibv_devices` lists. The job must speak ibverbs (e.g. `gufo --tp-rdma-device
<dev> --tp-token-file <file>`, `ib_write_bw -d <dev> -x 1`). RoCE GIDs come
from the `tbv0` dummy netdev: 192.168.240.1 on homelab, 192.168.240.2 on forge.
Setup traffic goes over the tailnet: perftest on TCP 18515 (either host can be
the server), a gufo pair on rank 0's `--tp-bind` port and the next two (rank 0
on forge, `--tp-bind 100.64.0.3:29630`, so 29630-29632). No other machine can
reach those ports.

homelab is the infrastructure host (tailnet coordinator, DNS, reverse proxy,
databases). Cap a heavy job there (`systemd-run --user -p MemoryMax=...`, or a GPU
memory limit) so it cannot starve those services. `gufo-usb4-status` (read-only) shows
each cable's speed. Never `rmmod thunderbolt*`, start the `gufo-usb4-h2h` unit, or
unbind/reset the USB4 controllers on either host: on Linux 7.3 that leaves the
cable dead until a reboot and can hang the machine. A cable at 10 Gb/s per lane
needs a replug; tell the user.

Every node has `claude` on PATH. Repositories and files are **not** shared: a
path on one machine means nothing on another. The default working folder on a
remote node is that user's home (`/home/anvil`, `/home/titan`, `/home/mixer`).

## Models on each node

Models that `gufo-model-sync` keeps on each node, in `/var/lib/gufo/models/<model>`
(`/data/gufo/models/<model>` on homelab):

@gufoModels@

- Pick a node that already has the model. Large ones are over 300 GB: don't download or
  copy one to another node unless the user asks.
- The directory is read-only for you, and the daily sync deletes models that aren't declared for
  the node. Keep your own downloads in your home.
- The table is what each node is configured to have. A new model may not be downloaded yet: check
  with `hc exec --on titan -- ls /var/lib/gufo/models/<model>`.
- A model on disk is not loaded, and may not fit next to the ones that are.

## Commands

```sh
hc machine ls                                   # what --on accepts from here
hc exec --on anvil -- nproc                     # one-shot, no terminal: prints output, returns its exit code
hc run --on titan --bg --name bench -- sh -c 'cd ~/repo && make bench'
                                                # long job in its own terminal; prints its address, e.g. titan/t7
hc wait titan/t7                                # block until it stops working (use instead of sleep)
hc read titan/t7                                # its screen and history
hc get titan/t7 --json                          # state, exit_code, parent, status
hc ls --all --json                              # every terminal on every machine
hc file read --on anvil ~/repo/out.log          # read a file there
hc put titan/t7 ./input.tar                     # send a file beside a terminal
```

`hc run` options that matter:
- `--bg`: start it and return at once; without it `hc run` waits like a shell.
- `--on <machine>`: where it runs; its address is `<machine>/tN`.
- `--cwd <dir>`: working folder on that machine (default: its home).
- `--name <n>`: unique name among live terminals. On another machine, use it with
  the machine in front: `titan/bench`, not `bench`.
- `--rm`: remove the terminal once it exits; leave it off when you need to read
  the output afterwards.
- `--outlive-parent`: keep it running when this session ends. Without it, the
  child ends with its parent. It is still this session's child.
- `--no-notify`: don't type notes about it into this terminal. By default `hc`
  types a note into the parent when the child finishes.
- `--label k=v`: tag it, e.g. `--label task=bench`.

## Starting a Claude session on another node

Give the session everything it needs, since it shares no context or files with you:

```sh
hc run --on titan --bg --outlive-parent --name titan-review \
  --cwd ~/src/project -- claude "Review the diff on branch X and write findings to REVIEW.md"
```

Then check that it is a child of this session. This must print `true`:

```sh
hc get titan/titan-review --json | jq --arg me "$HC_TERMINAL_ID" '$me != "" and .parent == $me'
```

The child then shows under this session in the Herdr window, and `hc` types a note
here when it finishes. If it prints `false`, the session was started outside this
terminal (see the top of this page). Start it again from here: `hc kill` the one you
started, then run the same `hc run` with `claude --resume <session-id>`, in the same
`--cwd`. The id is the name of the newest file in
`~/.claude/projects/<folder with - for />/` on that node. If `$HC_TERMINAL_ID` is
empty, this session doesn't run in Herdr and can't have children: tell the user.

Follow it with `hc wait titan/titan-review`, `hc read titan/titan-review`, or
`hc file read --on titan ~/src/project/REVIEW.md`.

Make sure the repository exists on that node first: check with `hc exec --on
titan -- test -d ~/src/project`, or clone it there.

## Rules

- Read-only towards other people's work: never `send`, `keys`, `interrupt`,
  `kill` or `rm` a terminal you didn't start.
- forge and kronos keep large language models loaded in GPU memory. Ask before
  starting jobs that need a lot of RAM or GPU there: they can evict the models
  other services depend on.
- Prefer `--bg` plus `hc wait` over a foreground `hc run` for anything longer
  than a minute.
- Report the address (`titan/t7`) or name (`titan/bench`) of everything you start, so the
  user can follow or stop it.
- Clean up: `hc rm <t>` for finished terminals you no longer need, unless you
  started them with `--rm`.
