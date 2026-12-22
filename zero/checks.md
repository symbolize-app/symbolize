# Checks and tests

Every `0 check` command (standalone and grouped) emits a timed `[PASS]` or `[FAIL]` status summary line.

## Git-backed inventory

Git-backed checks read repository paths from `git_ls_files` (`git ls-files -z --cached --others --exclude-standard`), which unions `--cached` with non-ignored untracked files on disk. `nix_files` filters that inventory to `.nix` paths outside `vendor/` and `dev-devenv/node-packages/` that `lstat` as non-symlink regular files, skipping missing paths (`FileNotFoundError`, `NotADirectoryError`) and raising `ZeroError` on other `OSError`s.

## Check subcommands

Standalone `0 check` (`0 c`) subcommands run individual validation tools. Python formatting, linting, and static typing are scoped to `zero/` and `proj/` by `pyproject.toml`; `dev-buck/ghc_dep_scan.py` is outside `0 check`'s current Python scope.

| Subcommand | Alias | Step label   | Behaviour                                                                                                                                                                                                                                    |
| ---------- | ----- | ------------ | -------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| `fmt`      | `f`   | `check-fmt`  | Runs `ruff format --check` (`py-fmt`) across `zero/` and `proj/`, plus `nixfmt --check -- <paths>` (`nix-fmt`) when `nix_files` is non-empty, without short-circuiting. Fails `nix-fmt` if `git_ls_files` or `nix_files` raises `ZeroError`. |
| `lint`     | `l`   | `check-lint` | Runs `ruff check` (`py-lint`) across `zero/` and `proj/`.                                                                                                                                                                                    |
| `type`     | —     | `type`       | Runs `ty check --python <sys.prefix> --error-on-warning` across `zero/` and `proj/`.                                                                                                                                                         |
| `ztest`    | —     | `ztest`      | Runs the `zero/` suite under [Python tests](#python-tests).                                                                                                                                                                                  |
| `ptest`    | —     | `ptest`      | Runs the `proj/` suite under [Python tests](#python-tests).                                                                                                                                                                                  |

Grouped `0 check` fetches `git_ls_files` once and shares that inventory with `fmt` (emitting `[FAIL] nix-fmt` if `git_ls_files` or `nix_files` fails). It runs `fmt`, `lint`, `type`, `ztest`, and `ptest` without aborting on the first failure before reporting overall `check` status.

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
