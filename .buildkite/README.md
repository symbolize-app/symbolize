# Buildkite CI

This directory defines Symbolize's pull-request merge-gate pipeline in Buildkite. Repository files ([`pipeline.yml`](pipeline.yml) and [`ci-check.sh`](ci-check.sh)) define the job step and execution commands, whereas external Buildkite and GitHub settings govern pipeline identity, build triggers, commit-status publishing, and cache-volume persistence.

## Pipeline identity

- **Organization:** `dan-cecile`
- **Repository:** `symbolize-app/symbolize`
- **Pipeline:** `symbolize`
- **Default branch:** `main`

Buildkite and GitHub configure those identity bindings, pull-request and branch triggers, and commit-status reporting externally. Within the repository, [`pipeline.yml`](pipeline.yml) defines one `:nix: Check` step with key `check`, running `./.buildkite/ci-check.sh` on the `default` agent queue with `.nix-cache` and `.buck-cache` mounted in the `symbolize` cache volume.

## Execution

[`pipeline.yml`](pipeline.yml) invokes [`ci-check.sh`](ci-check.sh). The script:

1. Installs Determinate Nix v3.14.0 (`--determinate --init none --no-confirm`), starts `determinate-nixd daemon`, and verifies that the daemon becomes ready before continuing.
2. Builds pinned Devenv 2.2.2 (`github:NixOS/nixpkgs/e8be7818e19ada32105a8af937a6a473b38167ca#devenv`, matching [setup: Nix package manager](../setup.md#nix-package-manager) and `devenv.lock`) with `nix build --verbose --no-link --print-out-paths`, configuring `.nix-cache` as an extra substituter, and prepends its `bin/` directory to `PATH`.
3. Builds the repository's slim CI Devenv shell environment with `devenv --no-tui --profile ci build shell` (configuring `.nix-cache` via `--nix-option extra-substituters`) and extracts the `shell` store path from its JSON output. That profile sets `symbolize.ci = true` in `devenv.nix`, omitting interactive and browser tooling (`chromium`, `easyrsa`, `overmind`, `watchman`, `haskell-language-server`, `implicit-hie`, `node2nix`, `rust-src`, and `rust-analyzer`) and adding `bazel-remote` from `nixpkgs-unstable`.
4. Copies both the Devenv binary and the CI shell store-path closures (the shell closure includes the `devenv-profile` and `tasks.json` store paths) into `.nix-cache` with parallel `zstd` compression immediately after the builds succeed.
5. Writes an ephemeral `.buckconfig.local` for CI (removed on exit), enters `devenv --no-tui --profile ci shell` (again passing `.nix-cache` via `--nix-option extra-substituters`), starts a local `bazel-remote` REAPI cache backed by `.buck-cache` on `127.0.0.1:9092` (gRPC) and `127.0.0.1:9093` (HTTP), waits until the gRPC listener accepts connections, runs `0 check --release`, then stops the Buck2 daemon and `bazel-remote` cleanly while preserving `0 check --release`'s exit status.

The pipeline's validation step therefore runs all eight grouped checks in `0 check --release` (`fmt`, `lint`, `type`, `gen`, `build`, `test`, `ztest`, and `ptest`, with Buck2 format, lint, build, and test steps in release mode and `gen` at its `ZERO_GEN_MODE` / release default), as documented in [checks and tests](../zero/checks.md). Standalone-only subcommands `vendor` and `licenses` already run inside `gen`, while `browser` remains standalone and is not invoked by grouped `0 check --release`.

## Build cache

[`pipeline.yml`](pipeline.yml) mounts both `.nix-cache` and `.buck-cache` in a Buildkite cache volume named `symbolize`.

### Nix store cache (`.nix-cache`)

Within each job, [`ci-check.sh`](ci-check.sh) addresses `$(pwd)/.nix-cache` through a temporary `/tmp` symlink so Nix's `file://` store parser handles workspace paths containing whitespace or URI-reserved characters cleanly. Before building, it passes `extra-substituters` set to `<cache-uri>?priority=10&trusted=1`, giving `.nix-cache` higher substitution priority than default-priority remote substituters such as `cache.nixos.org` at priority `40` for those commands only. Immediately after both builds succeed and before `0 check --release` runs, the script copies both store paths and their runtime closures into `.nix-cache` using `compression=zstd&parallel-compression=true`; build-only derivation inputs outside those closures are not copied.

### Buck2 action cache (`.buck-cache`)

Before running `0 check --release`, [`ci-check.sh`](ci-check.sh) creates `.buck-cache`, reports its size, and writes an ephemeral `.buckconfig.local` (deleted on exit and never committed) configuring:

- `[buck2] file_watcher = fs_hash_crawler` so Buck2 runs without Watchman (omitted from `--profile ci`),
- `[buck2] digest_algorithms = SHA256` and `default_allow_cache_upload = true` (supported by `buck2` from `nixpkgs-unstable`) so Buck2 computes SHA-256 digests and uploads local action results by default,
- `[buck2_re_client]` pointing `action_cache_address`, `engine_address`, and `cas_address` at `127.0.0.1:9092` with `tls = false` and `instance_name = symbolize`, and
- `[build] execution_platforms = dev_buck//:ci_execution_platform`, defined in `dev-buck/platforms.bzl` with local execution enabled, remote execution disabled, and both `remote_cache_enabled = True` and `allow_cache_uploads = True`.

Inside the CI Devenv shell, the script launches `bazel-remote` (from `nixpkgs-unstable`) with `--dir "$buck_cache_dir" --max_size 6 --grpc_address 127.0.0.1:9092 --http_address 127.0.0.1:9093` and verifies that the gRPC port is listening before starting `0 check --release`. On both success and failure, the script kills the Buck2 daemon, sends `SIGTERM` to `bazel-remote` and waits for it to exit, deletes `.buckconfig.local` and temporary log/PID files, and reports the resting `.buck-cache` size.

Across builds, persistence and eviction of the `symbolize` cache volume are governed externally by Buildkite's hosted cache-volume lifecycle, which commits updated volume snapshots from passing jobs, abandons volume changes from failed jobs, and evicts unused volumes under Buildkite's retention policy.

Repository-local tooling ignores these paths: `.gitignore` lists `.buck-cache`, `.buckconfig.local`, and `.nix-cache` (propagated to `.buckconfig`, `.sqlfluffignore`, and `.watchmanconfig` by `0 gen`), and `dprint.json` excludes `.buck-cache/**` and `.nix-cache/**`.

## Inspecting builds

Inspect CI builds with `bk`, an external Buildkite CLI installed and authenticated (`bk configure`) outside the Devenv shell. The root [`.bk.yaml`](../.bk.yaml) sets `selected_org: dan-cecile` as the repository-local default organization for `bk`:

```sh
bk build list --pipeline dan-cecile/symbolize
bk build list --pipeline dan-cecile/symbolize --branch <name>
bk build view <number> --pipeline dan-cecile/symbolize
bk build watch <number> --pipeline dan-cecile/symbolize
```

In a colocated Jujutsu checkout, `.git/HEAD` is detached at `@-` ([source control: colocated Git export](../source-control.md#colocated-git-export)), so omitting `<number>` causes `bk build view` and `bk build watch` to attempt current-branch resolution against the detached `HEAD` rather than matching a branch name. Select `<number>` from `bk build list`—filtering by branch or published Jujutsu bookmark with `--branch <name>` (for example, `main` or `<bookmark>`)—and pass `<number>` explicitly.
