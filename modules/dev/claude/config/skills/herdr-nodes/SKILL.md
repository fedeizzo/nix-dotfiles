---
name: herdr-nodes
description: Run jobs or start Claude sessions on the other nodes, anvil (forge) and titan (kronos), from homelab through herdr-core's `hc`. Only when the user explicitly asks to run, delegate or spawn something on another machine or node; never on Claude's own initiative.
disable-model-invocation: true
---

# Running work on other nodes with `hc`

herdr-core (`hc`) runs programs in terminals that stay alive, here or on another
machine. The user invoked this skill to move work off homelab: long builds,
tests, benchmarks, parallel jobs, or a whole Claude session working on its own.
Spawn on other nodes only what the user asked for; don't start extra jobs or
sessions there on your own.

## The nodes

| `--on` name | host | user | notes |
|---|---|---|---|
| (none: here) | homelab | mixer | main server, 32 cores, 125 GiB |
| `anvil` | forge | anvil | 32 cores, 123 GiB, AMD iGPU with unified memory; runs llama-swap models |
| `titan` | kronos | titan | 32 cores, 187 GiB, Strix Halo iGPU with 180 GiB for the GPU; runs llama-swap models |

Start with `hc machine ls`: it lists the names `--on` accepts and whether each
is `connected`. A machine in any other state can't take work right now; tell the
user instead of trying. anvil and titan know no machines themselves, so a session
started there can't spawn further: give it all the work it needs.

Every node has `claude` on PATH. Repositories and files are **not** shared: a
path on one machine means nothing on another. The default working folder on a
remote node is that user's home (`/home/anvil`, `/home/titan`, `/home/mixer`).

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
- `--name <n>`: unique name among live terminals, usable instead of the address.
- `--rm`: remove the terminal once it exits; leave it off when you need to read
  the output afterwards.
- `--outlive-parent`: keep it running when this session ends. Without it, the
  child ends with its parent.
- `--no-notify`: don't type notes about it into this terminal. By default `hc`
  types a note into the parent when the child finishes.
- `--label k=v`: tag it, e.g. `--label task=bench`.

## Starting a Claude session on another node

Give the session everything it needs, since it shares no context or files with you:

```sh
hc run --on titan --bg --outlive-parent --name titan-review \
  --cwd ~/src/project -- claude "Review the diff on branch X and write findings to REVIEW.md"
```

Then use `hc wait titan-review`, `hc read titan-review`, or `hc file read --on
titan ~/src/project/REVIEW.md`. The child records this terminal as its `parent`,
so it shows up under this session in Herdr's session graph.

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
- Report the address (`titan/t7`) or `--name` of everything you start, so the
  user can follow or stop it.
- Clean up: `hc rm <t>` for finished terminals you no longer need, unless you
  started them with `--rm`.
