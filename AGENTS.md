# AGENTS.md

## Scope and structure
- Pure Emacs Lisp package (GPL-3.0-or-later) integrating Emacs with CMake projects. No Makefile/Cask/build system — load or byte-compile the `.el` files directly.
- Single-package Emacs Lisp repo (not a monorepo). Main entrypoint is `cmake-integration.el`.
- `cmake-integration.el` explicitly `require`s all modules; if you add a new `cmake-integration-*.el` module, add a matching `require` there or it will not load.
- `tests/` holds ERT tests plus sample CMake projects used as fixtures.

## Naming/shorthand (easy to miss)
- Source uses `read-symbol-shorthands: (("ci-" . "cmake-integration-"))` in file-local variables.
- So `ci-foo` in code is the same symbol as `cmake-integration-foo`.
- Grep with `ci-...` when editing source; grep with `cmake-integration-...` when checking README/user-facing names.
- Use the `ci-...` shorthand only in code (function/variable names, comments). In documentation always write the full `cmake-integration-...` name.
- "Documentation" here means docstrings, `;;; Commentary:` blocks and `README.md`. Docstrings are user-visible (via `C-h f`/`C-h v`) and `ci-` is only a file-local read syntax, not the real symbol name, so never write `ci-...` inside a docstring or Commentary block — always write `cmake-integration-...` there. The same applies to references to variables/faces/functions inside those strings.
- Keep the file-local `read-symbol-shorthands` block when creating new module files.

## Project assumptions in runtime code
- Project root is whatever Emacs `project-current` returns (`cmake-integration-core.el`).
- CMake project detection checks for `CMakeLists.txt` at that project root (`cmake-integration-project-mode.el`).
- Target discovery depends on CMake File API replies in the build dir (`.cmake/api/v1/reply`), so configure must run before target-dependent commands work.

## Tests (ERT)
- Run all tests from `tests/`:
  - `emacs -Q --batch -l run-tests.el`
- Run a single test/selector:
  - `emacs -Q --batch -l run-tests.el test-ci--create-target`
- `tests/run-tests.el` assumes dependencies are sibling directories of this repo: `../f`, `../s`, `../dash`, `../tablist` (it manually extends `load-path`).
- Tests use fixture projects under `tests/test-project*` plus checked-in CMake File API reply data; no live CMake invocation is required for the test suite itself.

## Conventions / gotchas
- Log via `ci-log-info` (defined in `cmake-integration-logging.el`) instead of raw `message`.
- `README.md` documents variables with their full `cmake-integration-*` names; source writes them with the `ci-` shorthand. They are the same symbols — do not rename one to "match" the other.

## Validation and hygiene
- No repo-local build/lint task runner or CI workflow is present; use the ERT run above as the main verification step.
- Pre-commit config only enforces basic text hygiene (trailing whitespace, EOF newline, mixed line endings, etc.) via `.pre-commit-config.yaml`.
- `*.elc` files are ignored (`.gitignore`); if behavior looks stale, remove old `.elc` artifacts before re-testing.
