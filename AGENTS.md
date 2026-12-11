# Agent Guidelines — Deckmacs

This is **deckmacs**, the public modular Emacs distribution and multi-agent workspace flake (`github:ldeck/deckmacs`), consumed by `decknix` and standalone Nix Emacs setups.

## Rules for AI Agents

### 1. Documentation Must Stay Current

**Every feature, keybinding, workbench, sidebar, or module change must ship with its documentation updates in the same commit.**

- **mdBook site (`docs/src/` & `docs/src/SUMMARY.md`):**
  - Update the relevant page under `docs/src/` (`emacs.md`, `agent-shell/keybindings.md`, `agent-shell/workbenches.md`, `agent-shell/coordinator.md`, etc.) whenever behaviour, commands, or keybindings change.
  - Register every new `.md` page in `docs/src/SUMMARY.md` under a clear category (zero orphaned pages, zero broken links).
  - Keep `docs/src/agent-shell/` in sync with `decknix/docs/src/modules/ai/agent-shell/` whenever shared Agent Shell docs change.
- **Public docs name no private org projects:** this repository is **public (MIT)**. Never include private org names, internal repositories, internal hosts, or Slack channel IDs in code, comments, tests, or docs; use neutral placeholders (`acme/widgets`, `example-org`, `ORG-123`).

### 2. Elisp & Testing Conventions

- All Elisp files use `;;; -*- lexical-binding: t; -*-` and must byte-compile with zero warnings.
- Every new package under `modules/home/agent-shell/<name>/` must ship ERT tests under `modules/home/agent-shell/tests/` registered via `mkEmacsTestedPackage` in `modules/home/agent-shell.nix`.
- Never run blocking calls (`emacsclient -e` with I/O or network) against the user's live Emacs daemon; run ERT and byte-compilation in batch Emacs (`emacs -Q --batch`).
- Never perform subprocesses or network I/O on the `*Agent Sidebar*` paint path; read atomic JSON feeds cached by `mtime`.

### 3. Git & Commits

- Commit directly to `main` after each logical unit of work using path-scoped commits: `git commit -m "..." -- <paths>`.
- Identity comes from Nix-managed global `includeIf` (`lachlan.deck@gmail.com`); never override `user.email` locally and never add AI co-author trailers.
- Conventional commits: `feat(scope):`, `fix(scope):`, `docs(scope):`, `refactor(scope):`, `ci(scope):`.
- The Nix-managed pre-commit build guard runs a full system build (including all ERT tests) from staged index trees; export `TMPDIR=/private/tmp` under heavy I/O and never bypass with `--no-verify`.
