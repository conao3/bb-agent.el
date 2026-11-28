# AGENTS.md

`bb-agent.el` is an Emacs Lisp package: an Emacs frontend for bb that follows and drives agent threads through the `bb` CLI and `bb-events`.

## Layout

- `bb-agent.el`: the entry point; `M-x bb-agent` and the package header.
- `bb-agent-core.el`: options, running the `bb` CLI and bb-events, choices, and caches.
- `bb-agent-timeline.el`: turns thread events into items and draws the timeline, as the GUI's timeline does.
- `bb-agent-thread.el`: the thread buffer: following events, cards, and thread actions.
- `bb-agent-compose.el`: the composer for follow-ups and new threads.
- `bb-agent-list.el`: the thread list.
- `test/bb-agent-tests.el`: tests written with cort. The test file does not provide a feature, as MELPA requires.
- `test/fake-bb`, `test/fake-bb-events`: stand-ins for the `bb` CLI and bb-events that return canned output and record their calls under `BB_FAKE_DIR`.
- `Keg`: package recipe and development dependencies for keg.
- `Makefile`: the deps (vow from GitHub), build, lint, test, and check targets.
- `flake.nix`: the development shell (Emacs, GNU Make, keg), `nix run` (Emacs with the package and vow loaded), and `nix fmt`.
- `.github/workflows/ci.yml`: runs `make check` on every Emacs version in the matrix.
- `.github/workflows/release.yml`: on manual dispatch from master, bumps the `;; Version:` header of `bb-agent.el` and the version of `bb-agent` in `flake.nix`, runs `make check`, pushes the commit with the tag `v<version>`, and creates the GitHub Release. Release with `gh workflow run release.yml --ref master -f version_bump=patch`; never push tags by hand.

## Verification

Run the checks inside the development shell:

```sh
nix develop --command make check
```

`make check` runs `keg lint` and the cort tests. CI runs the same target. Changes to what the buffers show are also checked against a real bb server in a GUI Emacs, side by side with the bb GUI.

## Conventions

- Prefix every symbol with `bb-agent-`; private symbols use `bb-agent--`.
- Every action calls the `bb` CLI, or bb-events for what the CLI cannot do (`interactions resolve-interaction` for allowing a command for the session). Read live changes only from bb-events lines: `changes follow-changes` for the list and `threads follow-events` for a thread. bb-agent.el does not talk to the bb server itself.
- Asynchronous calls use vow (`vow-process` through `bb-agent--run`). Interactive commands that need a result before asking the user wait with `vow-wait`; the action after the question runs asynchronously.
- Pass user text to the CLI through `--message-file` / `--prompt-file` (a private temporary file), never as an argument, so text that starts with `-` is not read as an option.
- A buffer refreshes at most once at a time; a notification during a refresh runs one more refresh afterwards.
- Keep the lower bound of `Package-Requires` in the CI matrix. The lower bound is the latest stable Emacs release at the time the package is created.
- When a workflow or a `uses:` line changes, run `gh actions-lock` and commit `.github/workflows/actions.lock` together with the workflow.
