# Launcher and layout

The `zero/` package implements Symbolize's `0` command plane. The Devenv shell exposes the entrypoint on `PATH` as both `zero` and `0` via `dev-devenv/zero.nix`. Both names invoke the same command plane, and `0` is the working command name across repository documentation, automation, and `--help`.

## Package layout

Each module in `zero/` owns one operational boundary:

| Path               | Ownership                                                                                                                                                                                                                                                                               |
| ------------------ | --------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| `zero/__main__.py` | Package entrypoint invoking `zero.cli.main`.                                                                                                                                                                                                                                            |
| `zero/cli.py`      | Click CLI composition root and parent-owned command aliasing (`AliasedGroup`).                                                                                                                                                                                                          |
| `zero/lib.py`      | `Runner`, `PYTEST_SUITE_DIRS`, `PYTEST_PARALLEL_THRESHOLD`, `ZeroError`, `find_repo_root`, subprocess execution and timed status lines (`run_cmd`, `timed_step`, `run_timed_cmd`), Git-backed file discovery (`git_ls_files`, `nix_files`), `count_pytest_tests`, and command builders. |
| `zero/tst.py`      | Shared pytest helpers for `zero/*_test.py` (RAM-backed temp directories and isolated Git environments).                                                                                                                                                                                 |

## Wrapper and CLI contract

The Devenv shell wrapper (`0` / `zero` in `dev-devenv/zero.nix`) resolves the physical current working directory with `pwd -P` and walks ancestor directories looking for `zero/__main__.py`. When it finds a match, it enters that repository root with `CDPATH="" cd -- "$current"`, prepends `${final.symbolize-python}/bin` and `${final.symbolize-nix}/bin` to `PATH`, sets `PYTHONPATH` strictly to the repository root (supporting `PYTHONSAFEPATH=1` and isolating `0` and its subprocesses from ambient `PYTHONPATH` entries), and runs `${final.symbolize-python}/bin/python3 -m zero "$@"`. If no checkout is found or `cd` fails, the wrapper writes an error to stderr and exits `1` before starting Python.

When `zero.cli.main` is entered directly in Python (such as `python3 -m zero` from the checkout root, or from another directory when `zero` is on `PYTHONPATH`), it applies the same ancestor check and enters the repository root before Click parses arguments. On exit, it restores the previous working directory. If finding or entering the root fails, it prints a Click error and exits non-zero. Because both entry paths enter the repository root before argument parsing, relative `--root` paths passed to `0 proj` from a nested subdirectory resolve against the repository root rather than the caller's original working directory.

Inside a checkout, bare `0`, `0 help`, and `0 --help` print root help and exit `0`. `0 help` accepts no subcommand arguments; inspect subcommand options with `0 <command> --help`. `AliasedGroup` renders command aliases inline in `--help` output (for example, `check (c)` and `proj (p)`). Root aliases map `f` to `fix`, `c` to `check`, and `p` to `proj`.

## Fixes

`0 fix` (`0 f`) runs `0 fix lint` followed by `0 fix fmt`. Each underlying step emits a timed `[PASS]` or `[FAIL]` status line and aborts on the first failure. When all steps pass, the commands emit `[PASS] fix-lint`, `[PASS] fix-fmt`, or `[PASS] fix`.

- `0 fix lint` (`0 f l`) runs `ruff check --fix` (emitting `py-lint`) across `zero/` and `proj/`.
- `0 fix fmt` (`0 f f`) runs `ruff format` (emitting `py-fmt`) across `zero/` and `proj/`, then runs `nixfmt -- <paths>` (emitting `nix-fmt`) across first-party `.nix` files discovered via [checks and tests: Git-backed inventory](checks.md#git-backed-inventory) when any exist. If `git_ls_files` or `nix_files` raises `ZeroError`, `0 fix fmt` emits `[FAIL] nix-fmt` after `py-fmt` and exits non-zero.

## Project command boundary

`proj/` is not owned by the command plane and has no Python import dependency on `zero/`. `zero/cli.py` mounts `proj.cli.project_group` on the root `AliasedGroup` as `0 proj` (`0 p`) via `add_command` without mutating `proj/` objects.

`zero.cli.main` passes the resolved `<repo>` `Path` through Click's context (`ctx.obj`). Using that context, `proj.cli.project_group` resolves `.tmp/<project-name>.sqlite3` at `<repo>` (falling back to the repository root when invoked directly) unless `--root` overrides it (resolved relative to `<repo>` when invoked via `0`). `zero/` delegates `0 proj` argument parsing, database and domain operations, and output presentation to the [project system](../proj/README.md) without duplicating or narrowing its contracts.
