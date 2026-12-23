# Checks and tests

Every `0 check` command (standalone and grouped) emits a timed `[PASS]` or `[FAIL]` status summary line.

## File discovery

File discovery uses `fd_files`, which runs `fd --hidden --type f --print0 --no-ignore-parent --no-require-git --strip-cwd-prefix --exclude .git` with optional `--extension` and `--exclude` flags followed by `.`, returning sorted unique repository-relative paths with any leading `./` stripped. It omits `--no-ignore` so repository-local ignore files (such as `.gitignore`) still filter results even outside a Git repository. `nix_files` calls `fd_files` with `extensions=('nix',)` and `excludes=('vendor', 'dev-devenv/node-packages')`, skipping symlinks via `--type f`.

## Check subcommands

Standalone `0 check` (`0 c`) subcommands run individual validation tools. Python formatting, linting, and static typing are scoped to `zero/` and `proj/` by `pyproject.toml`; `dev-buck/ghc_dep_scan.py` is outside `0 check`'s current Python scope. `dprint` uses the configuration and exclusions in `dprint.json` (see [launcher and layout: offline `dprint` integration](launcher.md#offline-dprint-integration)).

### Grouped subcommands

Bare `0 check [--release]` runs the eight subcommands below in order without aborting on the first failure before reporting overall `check` status. Buck2 `fmt`, `lint`, `build`, and `test` steps default to debug mode and accept `--release` (either on `0 check --release` or on the subcommand). Passing `0 check --release` with a subcommand that does not accept `--release` (`type`, `gen`, `vendor`, `licenses`, `browser`, `ztest`, `ptest`) fails with `ZeroError`. `gen` keeps its `ZERO_GEN_MODE` (or `release`) default inside grouped `0 check` and `0 check --release`.

| Subcommand | Alias | Step label   | Behaviour                                                                                                                                                                                                                                                                                                                                                                                      |
| ---------- | ----- | ------------ | ---------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| `fmt`      | `f`   | `check-fmt`  | Runs `ruff format --check` (`py-fmt`), `dprint check` (`dprint`), `nixfmt --check -- <paths>` (`nix-fmt`, when `nix_files` via `fd` is non-empty), and `buck2 bxl -m <mode> dev_buck//format.bxl:check` (`buck-fmt`; debug by default, `--release` for release), without short-circuiting. Fails `nix-fmt` (after `py-fmt` and `dprint`, before `buck-fmt`) if `nix_files` raises `ZeroError`. |
| `lint`     | `l`   | `check-lint` | Runs `ruff check` (`py-lint`), `buck2 bxl -m <mode> dev_buck//clippy.bxl:check` (`buck-lint`; debug by default, `--release` for release), `eslint --config dev-eslint/index.json --cache --cache-location build/eslint-cache --ignore-path .gitignore --max-warnings 0 --ext js,cjs,mjs` (`js-lint`), and `sqlfluff lint --nocolor .` (`sql-lint`), without short-circuiting.                  |
| `type`     | —     | `type`       | Runs `ty check --python <sys.prefix> --error-on-warning` across `zero/` and `proj/`.                                                                                                                                                                                                                                                                                                           |
| `gen`      | `g`   | `gen`        | Runs `buck2 run -m <mode> //dev-gen:symbolize-dev-gen-exe -- --check` (`ZERO_GEN_MODE` or `release` by default; `--debug` overrides to `debug`) to verify generated files, vendor closures, and third-party licences.                                                                                                                                                                          |
| `build`    | `b`   | `build`      | Queries targets with `buck2 uquery` (`rust_binary`, `haskell_binary`, `haskell_test`, and development/production `_esbuild_manifest` via `buck_build_targets(release=...)`) and runs `buck2 build -m <mode>` (debug by default; `--release` for release).                                                                                                                                      |
| `test`     | `t`   | `test`       | Runs `buck2 test -m <mode> <targets...>` (defaults to debug `//...`; accepts `--release` and optional target arguments).                                                                                                                                                                                                                                                                       |
| `ztest`    | —     | `ztest`      | Runs the `zero/` suite under [Python tests](#python-tests).                                                                                                                                                                                                                                                                                                                                    |
| `ptest`    | —     | `ptest`      | Runs the `proj/` suite under [Python tests](#python-tests).                                                                                                                                                                                                                                                                                                                                    |

### Standalone-only subcommands

These subcommands are invoked explicitly and are not included in grouped `0 check`. `vendor` and `licenses` run subsets already executed inside `gen`, whereas `browser` runs only when invoked explicitly.

| Subcommand | Alias | Step label | Behaviour                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                           |
| ---------- | ----- | ---------- | ------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| `vendor`   | —     | `vendor`   | Runs `buck2 run -m <mode> //dev-gen:symbolize-dev-gen-exe -- --check-vendor` (`ZERO_GEN_MODE` or `release` by default; `--debug` overrides to `debug`).                                                                                                                                                                                                                                                                                                                                                             |
| `licenses` | —     | `licenses` | Runs `buck2 run -m <mode> //dev-gen:symbolize-dev-gen-exe -- --check-licenses` (`ZERO_GEN_MODE` or `release` by default; `--debug` overrides to `debug`) to verify third-party licence compliance.                                                                                                                                                                                                                                                                                                                  |
| `browser`  | —     | `browser`  | Discovers regular `src/*_browser_driver_main.gleam` files across deduplicated `gleam_members` in `workspace.bzl`; fails closed (`[FAIL] browser`) when no browser tests are discovered. When any discovered spec references `manifest_path()`, builds debug `^_esbuild_manifest$` targets (`esbuild-manifest`) discovered via `buck2 uquery`. Then runs `gleam build` (`<label>:build`) once per distinct resolved build directory and `gleam run --module <module>` (`<label>`) in each run directory (fail-fast). |

## Python tests

The command-plane and project suites use function-based pytest modules in `zero/` and `proj/`. `pyproject.toml` configures `[tool.pytest.ini_options]` with `testpaths = ["zero", "proj"]`, `python_files = ["*_test.py"]`, `python_classes = []`, `xfail_strict = true`, and `addopts = ["--strict-markers", "--durations=0", "--durations-min=0"]`, reporting every test duration.

Use `0 check ztest` for `zero/` tests and `0 check ptest` for `proj/` tests. Grouped `0 check` runs both suites.

```sh
0 check ztest -k nix_files
0 check ztest --nodeid cli_test.py::test_help_and_aliases
0 check ptest -k goals
```

Both test commands accept `-k` keyword expressions, `-m` marker expressions, repeated `--nodeid` selectors, and `--parallel` / `--no-parallel`:

- **`--nodeid` normalization:** accepts `<file>_test.py::<test>` or `<suite_dir>/<file>_test.py::<test>`, stripping a single leading `<suite_dir>/` prefix when present. Missing `::` separators, empty file parts (`::test`), empty selectors (`foo_test.py::`), absolute paths, `..` segments, and filenames not ending in `_test.py` are rejected (emitting `Error: ...` and `[FAIL] <suite>`).
- **Adaptive parallelism:** unfiltered runs without `--parallel` or `--no-parallel` count `^def test_` matches across `*_test.py` in the suite directory and pass `-n auto` when the count is at least `PYTEST_PARALLEL_THRESHOLD` (`32`). Smaller unfiltered suites and all filtered runs stay in the main process unless `--parallel` is given, and `--no-parallel` forces single-process execution.
