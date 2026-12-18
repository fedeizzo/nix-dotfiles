# Documentation

These rules apply to everything under `docs/` and to the Markdown files next to
the code. They keep the documentation short, current and readable by people and
agents alike.

## Layout

| Path | Holds |
| --- | --- |
| `README.md` (repo root) | What the repository is, the devices, the layout and the devshell commands |
| `AGENTS.md` (repo root) | Rules for agents and the module architecture |
| `docs/README.md` | The documentation index: every page in reading order |
| `docs/*.md` | One topic per page that spans several hosts or modules |
| `docs/decisions.md` | Why things are the way they are, one short entry per choice |
| `docs/backlog.md` | Open ideas and TODOs, grouped by host or area |
| `modules/**/README.md`, `modules/hosts/<host>/*.md` | Notes about a single module or host, next to its code |

A page in `docs/` explains how something works across the repository. A note
that matters for one host or one module lives next to its code, such as
[`modules/hosts/homelab/DISASTER_RECOVERY.md`](../modules/hosts/homelab/DISASTER_RECOVERY.md).
`docs/` links to it instead of repeating it.

Every page starts with a `# Title` line, a blank line and a one- or two-sentence
summary. A new page in `docs/` is added to [`README.md`](README.md).

## Style

Plain, direct and exact.

- Address the reader as "you". Use the active voice. Contractions are fine.
- Prefer plain words to jargon. When a term is needed, put it in **bold** and
  define it the first time it appears on the page. Use one name for one concept
  across all pages.
- Lead with what the reader does or gets; follow with why only when the reader
  needs it to decide something.
- Give numbers exactly, with units, and date measurements: "As of December
  2026, ...".
- Use tables only to compare things across the same columns. Use a numbered list
  only when order matters.
- Mark warnings (trust, exposure, data loss) with a blockquote starting with
  `**Warning:**`.
- Use plain Markdown that renders on GitHub. Code blocks name their language.
- Refer to code by path (`modules/system/nix/nix.n.nix`) and to options by
  their full name (`fi.services`), so an agent can search for them.

## Concision

Every sentence must earn its place; a reader should find the answer without
reading the whole page.

- One topic per page. One fact lives in one place; elsewhere, link to it.
- Budget: 250 lines per page. Over budget means split the page.
- Pages describe the current configuration only: no history ("used to", "now",
  "recently"), no migration notes. Rationale goes in `decisions.md`; history
  stays in the version control log.
- Don't copy option lists or long config blocks: show what the reader needs and
  point to the file that defines the rest.
- Cut filler: "simply", "just", "easily", "basically", "obviously", "note
  that", "it is worth", "seamless".

## Keeping docs current

- A change in behavior updates the page that owns it in the same commit.
- A new page in `docs/` needs a reason a section of an existing page can't
  cover; prefer extending an existing page.
- A finished backlog item is deleted from `backlog.md`, not ticked.
- Figures are the nix-topology SVGs in `assets/`, regenerated with `topology`.
  The prose must still say everything a figure shows, because agents read the
  text, not the picture.
