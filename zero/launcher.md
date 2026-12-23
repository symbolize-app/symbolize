# Launcher and layout

The `zero/` package implements Symbolize's `0` command plane. The Devenv shell exposes the entrypoint on `PATH` as both `zero` and `0` via `dev-devenv/zero.nix`. Both names invoke the same command plane, and `0` is the working command name across repository documentation, automation, and `--help`.

## Package layout

Each module in `zero/` owns one operational boundary:

| Path               | Ownership                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                               |
| ------------------ | ----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| `zero/__main__.py` | Package entrypoint invoking `zero.cli.main`.                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                            |
| `zero/cli.py`      | Click CLI composition root, workflow and check runners (`do_fix_*`, `do_check_*`, `do_build`, `do_gen`, `do_dev`, `do_run`, `do_easyrsa_*`, `do_clean`), and parent-owned command aliasing (`AliasedGroup`).                                                                                                                                                                                                                                                                                                                                                            |
| `zero/lib.py`      | `Workspace`, `BrowserTestSpec`, `Runner`, `Prober`, `PYTEST_SUITE_DIRS`, `PYTEST_PARALLEL_THRESHOLD`, `ZeroError`, `find_repo_root`, subprocess execution and timed status lines (`run_cmd`, `probe_cmd`, `timed_step`, `run_timed_cmd`), `fd`-backed file discovery (`fd_files`, `nix_files`), `read_workspace`, `buck_uquery`, `buck_build_targets`, `esbuild_manifest_targets`, `discover_browser_tests`, `apply_buck_fmt_diffs`, `procfile_watchman_processes`, `easyrsa_pki_dir`, `gen_mode`, `normalize_buck_target`, `count_pytest_tests`, and command builders. |
| `zero/tst.py`      | Shared pytest helpers for `zero/*_test.py` (RAM-backed temp directories and isolated Git environments).                                                                                                                                                                                                                                                                                                                                                                                                                                                                 |

## Wrapper and CLI contract

The Devenv shell wrapper (`0` / `zero` in `dev-devenv/zero.nix`) resolves the physical current working directory with `pwd -P` and walks ancestor directories looking for `zero/__main__.py`. When it finds a match, it enters that repository root with `CDPATH="" cd -- "$current"`, prepends `${final.fd}/bin`, `${final.symbolize-dprint}/bin`, `${final.symbolize-python}/bin`, and `${final.symbolize-nix}/bin` to `PATH`, sets `PYTHONPATH="$current"` (overriding ambient `PYTHONPATH` entries, compatible with an external `PYTHONSAFEPATH=1`, and inherited by child processes), and runs `${final.symbolize-python}/bin/python3 -m zero "$@"`. If no checkout is found or `cd` fails, the wrapper writes an error to stderr and exits `1` before starting Python.

When `zero.cli.main` is entered directly in Python (such as `python3 -m zero` from the checkout root, or from another directory when `zero` is on `PYTHONPATH`), it applies the same ancestor check and enters the repository root before Click parses arguments. On exit, it restores the previous working directory. If finding or entering the root fails, it prints a Click error and exits non-zero. Because both entry paths enter the repository root before argument parsing, relative `--root` paths passed to `0 proj` from a nested subdirectory resolve against the repository root rather than the caller's original working directory.

Inside a checkout, bare `0`, `0 help`, and `0 --help` print root help and exit `0`. `0 help` accepts no subcommand arguments; inspect subcommand options with `0 <command> --help`. `AliasedGroup` renders command aliases inline in `--help` output (for example, `check (c)` and `proj (p)`).

Root commands are `fix`, `check`, `build`, `gen`, `dev`, `run`, `easyrsa`, `clean`, `proj`, and `help`. Root aliases map `f` to `fix`, `c` to `check`, `b` to `build`, `g` to `gen`, `d` to `dev`, and `p` to `proj`.

## Offline `dprint` integration

`dev-devenv/dprint.nix` packages `symbolize-dprint`, a wrapper around `dprint` from `nixpkgs-unstable` that runs fully offline by injecting `--plugins` with seven bundled WASM plugins from `dprint-plugins`:

- `dprint-plugin-typescript`
- `dprint-plugin-json`
- `dprint-plugin-markdown`
- `dprint-plugin-toml`
- `g-plane-malva`
- `g-plane-markup_fmt`
- `g-plane-pretty_yaml`

The wrapper injects `--plugins` (before `--` when present) for `fmt`, `check`, `file-paths`, `resolved-config`, `format-times`, `incremental-state`, the legacy `output-file-paths`, `output-resolved-config`, and `output-format-times` aliases, `lsp`, `editor-info`, and `editor-service`. It passes arguments through unchanged when `--plugins`, `--plugins=*`, `-h`, `--help`, `-V`, `--version`, or `-v` appears before `--`, or for other subcommands.

`dprint.json` sets shared defaults (`lineWidth: 75`, `indentWidth: 2`, `useTabs: false`, `newLineKind: "lf"`, `incremental: true`), configures the JSON plugin with `trailingCommas: "jsonc"` (covering `.json`, `.jsonc`, and the associated `**/.watchmanconfig` files), enables `markup.styleIndent: true` for HTML `<style>` blocks, sets `markdown.textWrap: "never"`, `typescript` (`semiColons: "asi"`, `quoteStyle: "preferSingle"`), `toml` (`cargo.applyConventions: true`), and `malva`/`yaml` single-quote preferences. It excludes `**/vendor/**`, `dev-devenv/node-packages/**`, `.buck-cache/**`, `.devenv/**`, `.nix-cache/**`, `.tmp/**`, `build/**`, `buck-out/**`, and `**/*.svg`.

## Environment variables

- `ZERO_GEN_MODE`: Buck2 mode passed to `//dev-gen:symbolize-dev-gen-exe` by `0 gen` and `0 check` `gen`/`vendor`/`licenses` when `--debug` is not passed, and to `buck2 build -m <mode> --show-output` for four `vendor//` targets (`better-sqlite3-11.1.2:better-sqlite3`, `esbuild-0.19.5:esbuild`, `esbuild-0.19.5:main.js`, `puppeteer-25.9.0:injected`) by `dev-node-loader/register.mjs` (loaded via `NODE_OPTIONS` in `dev-devenv/environment.nix`). Both `zero/lib.py`'s `gen_mode()` and `dev-node-loader/register.mjs` default to `release` when unset or empty; `dev-devenv/environment.nix` exports `release`.
- `ZERO_WATCHMAN_CLIENT_MODE`: Buck2 mode exported by `dev-devenv/environment.nix` (as `release`) and expanded by Overmind in `Procfile` (generated from `Procfile.in`) when launching `//dev-watchman-client`.
- `EASYRSA_PKI`: PKI directory path exported by `dev-devenv/environment.nix` (as `${config.devenv.root}/.pki`) and read by `easyrsa_pki_dir()`. Relative paths resolve against the repository root; when unset, empty, or whitespace-only, it defaults to `.pki/`.

## Workflow commands

- `0 build [--release]` (`0 b`): defaults to debug mode (`--release` selects release); queries Buck2 targets dynamically via `buck2 uquery` (`kind("^(rust_binary|haskell_binary|haskell_test)$", //...) + attrfilter(mode, "<development|production>", kind("^_esbuild_manifest$", //...))`, selecting `development` by default and `production` for `--release`), then runs `buck2 build -m <mode> <targets...>`, emitting timed `build`.
- `0 gen [--debug]` (`0 g`): runs `buck2 run -m <mode> //dev-gen:symbolize-dev-gen-exe`, defaulting to `ZERO_GEN_MODE` (or `release` when unset/empty) and overriding to `debug` when `--debug` is passed; emits timed `gen`.
- `0 dev` (`0 d`): discovers processes in `Procfile` whose command mentions `watchman` (`procfile_watchman_processes`) and runs `overmind start --no-port` with `--auto-restart=<names>` when any match.
- `0 run [--release] <target> [args...]`: defaults to debug mode (`--release` selects release), normalizes `<target>` (prefixing `//` unless it starts with `//`, `root//`, or `@`; rejecting empty targets and targets starting with `-` with `ZeroError` — pass `--` before target flags), and runs `buck2 run -m <mode> <target> [-- <args...>]`. Unknown options after `<target>` pass through verbatim via `ignore_unknown_options` and `click.UNPROCESSED`; forwarding `--help` or `--release` to the target requires `--` (`0 run <target> -- --help`).
- `0 easyrsa`: manages local PKI certificates under `EASYRSA_PKI` (default `.pki/`) with three subcommands:
  - `init`: runs `easyrsa init-pki` (`easyrsa-init`) if the PKI path is not an existing directory.
  - `ca`: probes `easyrsa show-ca` via `probe_cmd` (succeeding immediately on exit `0` and raising `ZeroError` on `OSError` such as a missing `easyrsa` binary); otherwise runs `init` and `easyrsa build-ca` (`easyrsa-ca`).
  - `server`: probes `easyrsa verify-cert symbolize-gateway` via `probe_cmd` (succeeding immediately on exit `0` and raising `ZeroError` on `OSError` such as a missing `easyrsa` binary); otherwise runs `ca` and `easyrsa --san=IP:::1 build-server-full symbolize-gateway` (`easyrsa-server`).
- `0 clean`: runs `buck2 clean` (`buck-clean`) and removes `build/eslint-cache` (`eslint-clean`) without short-circuiting, reporting overall `clean` status.

## Fixes

`0 fix [--release]` (`0 f`) runs `0 fix lint` followed by `0 fix fmt`. Buck2 formatting steps default to debug mode; `--release` applies to `0 fix` and `0 fix fmt` (passing `0 fix --release fmt` propagates to `fmt`, while `0 fix --release lint` fails with `ZeroError`). Each underlying step emits a timed `[PASS]` or `[FAIL]` status line and aborts on the first failure. When all steps pass, the commands emit `[PASS] fix-lint`, `[PASS] fix-fmt`, or `[PASS] fix`.

- `0 fix lint` (`0 f l`) runs in order (fail-fast):
  1. `py-lint`: `ruff check --fix` (scoped to `zero/` and `proj/` by `pyproject.toml`).
  2. `js-lint`: `eslint --config dev-eslint/index.json --cache --cache-location build/eslint-cache --ignore-path .gitignore --max-warnings 0 --ext js,cjs,mjs --fix`.
  3. `sql-lint`: `sqlfluff fix --nocolor --force .`.
- `0 fix fmt [--release]` (`0 f f`) runs in order (fail-fast):
  1. `py-fmt`: `ruff format` (scoped to `zero/` and `proj/` by `pyproject.toml`).
  2. `dprint`: `dprint fmt`.
  3. `nix-fmt`: `nixfmt -- <paths>` across first-party `.nix` files discovered via [checks and tests: file discovery](checks.md#file-discovery) when any exist. If `nix_files` raises `ZeroError`, `0 fix fmt` emits `[FAIL] nix-fmt` after `dprint` and aborts before `buck-fmt`, exiting non-zero.
  4. `buck-fmt`: `apply_buck_fmt_diffs`, which runs `buck2 bxl -m <mode> dev_buck//format.bxl:diff` (`debug` by default, `release` with `--release`), resolves each returned diff path against the repository root, deduplicates by resolved path preserving first-seen order, and applies non-empty existing regular files via `git apply --`.

## Project command boundary

`proj/` is not owned by the command plane and has no Python import dependency on `zero/`. `zero/cli.py` mounts `proj.cli.project_group` on the root `AliasedGroup` as `0 proj` (`0 p`) via `add_command` without mutating `proj/` objects.

`zero.cli.main` passes the resolved `<repo>` `Path` through Click's context (`ctx.obj`). Using that context, `proj.cli.project_group` resolves `.tmp/<project-name>.sqlite3` at `<repo>` (falling back to the repository root when invoked directly) unless `--root` overrides it (resolved relative to `<repo>` when invoked via `0`). `zero/` delegates `0 proj` argument parsing, database and domain operations, and output presentation to the [project system](../proj/README.md) without duplicating or narrowing its contracts.
