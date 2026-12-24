# Setup

Install Nix and pinned Devenv before building Symbolize, starting local services, or running repository checks. When using Jujutsu, also initialize a colocated checkout.

## Nix package manager

1. Install Nix 2.32.4 with the Determinate Systems 3.14.0 installer:

   ```sh
   curl --proto '=https' --tlsv1.2 -sSf -L https://install.determinate.systems/nix/tag/v3.14.0 | sh -s -- install
   ```

2. Start a new shell, or source `/nix/var/nix/profiles/default/etc/profile.d/nix-daemon.sh` in the current shell, so `nix` is on `PATH`.
3. Install Devenv 2.2.2 in the default Nix profile, matching `require_version: '2.2.2'` in [`devenv.yaml`](devenv.yaml), `nixpkgs-unstable` in [`devenv.lock`](devenv.lock), and [`.buildkite/ci-check.sh`](.buildkite/ci-check.sh):

   ```sh
   nix profile install github:NixOS/nixpkgs/e8be7818e19ada32105a8af937a6a473b38167ca#devenv
   ```

### Upgrade

1. **Nix:** uninstall, then run the install command above.

   ```sh
   /nix/nix-installer uninstall
   # Then run the install command above
   ```

2. **Devenv:** when `require_version` in [`devenv.yaml`](devenv.yaml) or the `nixpkgs-unstable` revision in [`devenv.lock`](devenv.lock) changes, replace the pinned Nixpkgs revision below and reinstall the profile entry.

   ```sh
   nix profile remove devenv
   nix profile install github:NixOS/nixpkgs/e8be7818e19ada32105a8af937a6a473b38167ca#devenv
   ```

## Devenv shell

Hook Devenv into your shell with `devenv hook <shell>` (for example, Zsh below) and allow this repository checkout:

```sh
echo 'eval "$(devenv hook zsh)"' >> "$HOME/.zshrc"
devenv allow
```

[`devenv.yaml`](devenv.yaml) sets `reload: false` to disable Devenv auto-reload so Watchman remains the sole file watcher.

In a shell with the Devenv hook enabled and the repository allowed, `0`, `zero`, and the other development tools are available directly on `PATH`. Use `devenv --no-tui shell -- COMMAND...` (or `devenv shell -- COMMAND...` interactively) when working outside a hooked shell or invoking a one-off command against the repository environment:

```sh
devenv --no-tui shell -- 0 check
```

[`devenv.nix`](devenv.nix) defines two profiles:

- **Default local shell (`devenv shell`):** includes interactive, browser, editor, and local-service tooling (`chromium`, `easyrsa`, `overmind`, `watchman`, `haskell-language-server`, `implicit-hie`, `node2nix`, `rust-src`, and `rust-analyzer`).
- **CI profile (`devenv --profile ci shell`):** sets `symbolize.ci = true` to omit those local-only tools and include `bazel-remote` from `nixpkgs-unstable` for [Buildkite CI](.buildkite/README.md).

Entering the shell runs `enterShell` in [`dev-devenv/environment.nix`](dev-devenv/environment.nix), which unsets ambient `NODE_PATH` and `PYTHONPATH`, loads `$DEVENV_ROOT/.env` if present, creates `build/`, refreshes the `dev-hlint/relude-hlint.yaml` and `svc-gateway-guest-run/.font/*` symlinks, and prepends the active Node package binaries to `PATH`. It also exports environment variables including `EASYRSA_PKI`, `EASYRSA_NO_PASS`, `NODE_OPTIONS`, `NODE_OPTIONS_PRODUCTION`, `DBMATE_*`, `RUST_BACKTRACE`, `LC_ALL`, `OVERMIND_SOCKET`, `ZERO_GEN_MODE=release`, `ZERO_WATCHMAN_CLIENT_MODE=release`, and (outside `--profile ci`) `SYMBOLIZE_CHROMIUM_EXECUTABLE`. Run `devenv-tool-versions` inside the shell to print installed tool versions.

The [command plane](zero/README.md) documents `0` commands, checks, and test selection, and the [project system](proj/README.md) documents `0 proj`.

### Tool inventory

[`devenv.nix`](devenv.nix) imports [`dev-devenv/packages.nix`](dev-devenv/packages.nix) and [`dev-devenv/environment.nix`](dev-devenv/environment.nix), and applies `rust-overlay` plus eight local overlays from `dev-devenv/`:

- **Shared build and system tools ([`dev-devenv/packages.nix`](dev-devenv/packages.nix)):** `buck2` and `gleam` (both from `nixpkgs-unstable`), `curl`, `dbmate`, `fd`, `gcc`, `gnumake`, `go`, `git`, `perl`, `pkg-config`, `sqlfluff`, `sqlite-interactive`, `tcl`, `unzip`, and `woff2`.
- **Command plane ([`dev-devenv/zero.nix`](dev-devenv/zero.nix)):** `zero` and its `0` alias.
- **Offline `dprint` wrapper ([`dev-devenv/dprint.nix`](dev-devenv/dprint.nix)):** `symbolize-dprint`, wrapping `dprint` from `nixpkgs-unstable` with seven bundled WASM plugins from `dprint-plugins` so formatting runs offline without downloading plugins (see [launcher and layout: offline `dprint` integration](zero/launcher.md#offline-dprint-integration)).
- **Python tooling ([`dev-devenv/python.nix`](dev-devenv/python.nix)):** `symbolize-python`, providing Python 3.13 (`python313`) with `click`, `pytest`, `pytest-xdist`, and `wcwidth`, plus `ruff` and `ty` (all from `nixpkgs-unstable`).
- **Nix tooling ([`dev-devenv/nix.nix`](dev-devenv/nix.nix)):** `symbolize-nix`, providing `nixfmt` and `nil` (both from `nixpkgs-unstable`).
- **Haskell tooling ([`dev-devenv/haskell.nix`](dev-devenv/haskell.nix)):** `zlib`, GHC 9.8 (`ghc98`), `hlint`, and `ormolu` in both profiles; `haskell-language-server` and `implicit-hie` in the default local shell only.
- **Node and ESLint tooling ([`dev-devenv/node.nix`](dev-devenv/node.nix)):** Node.js 22 (`nodejs_22`) and `eslint-8.56.0` in both profiles; `node2nix` in the default local shell only.
- **Rust tooling ([`dev-devenv/rust.nix`](dev-devenv/rust.nix)):** `openssl` and pinned nightly Rust `2025-04-28` (`minimal` with `rustfmt` and `clippy`) in both profiles; `rust-src` and `rust-analyzer` in the default local shell only. Nightly Rust is required because [`rustfmt.toml`](rustfmt.toml) enables `unstable_features = true`.
- **Assets ([`dev-devenv/assets.nix`](dev-devenv/assets.nix)):** `relude` `v1.2.2.0` `.hlint.yaml` (`symbolize-relude-hlint-path`) and `Literata` `3.103` fonts (`.ttf` and compressed `.woff2`) (`symbolize-font-literata-path` and `symbolize-font-path`).
- **Local-only tools (`!config.symbolize.ci`):** `chromium`, `easyrsa`, `overmind`, and `watchman`.
- **CI-only tool (`config.symbolize.ci`):** `bazel-remote` from `nixpkgs-unstable`.

The remaining JavaScript build and runtime dependencies are checked out under `vendor/` and referenced through explicit paths; no Node package-manager install is required.

## Easy-RSA

In the default local shell (`easyrsa` is omitted from `--profile ci`), generate the local development PKI and server certificate under `EASYRSA_PKI` (default `.pki/`):

```sh
0 easyrsa server
```

Trust the local CA certificate at `.pki/ca.crt` (or `$EASYRSA_PKI/ca.crt` when `EASYRSA_PKI` is overridden) on your host:

- **Ubuntu:**

  ```sh
  sudo cp .pki/ca.crt /usr/local/share/ca-certificates
  sudo update-ca-certificates
  ```

- **Arch Linux:**

  ```sh
  sudo trust anchor .pki/ca.crt
  ```

- **Chrome and Firefox:** open the browser settings UI and manually import `.pki/ca.crt`.

## Visual Studio Code

Install [Visual Studio Code](https://code.visualstudio.com/docs/setup/setup-overview) and open the repository checkout to use the workspace configuration in `.vscode/settings.json` and extension recommendations in `.vscode/extensions.json`.

## External workflow tools

Repository workflows also use CLI tools installed and configured outside Devenv:

- **`jj` (Jujutsu):** colocated source control, governed by [source control](source-control.md).
- **`rg` (ripgrep):** ignore-respecting repository search.
- **`bk` (Buildkite CLI):** inspecting CI build state, governed by [Buildkite CI](.buildkite/README.md).
- **`gh` (GitHub CLI):** querying pull requests and upstream GitHub issues.

## Source control

Install Jujutsu separately via the [official installation and setup guide](https://docs.jj-vcs.dev/latest/install-and-setup/). Do not run `jj git init --colocate` in a checkout that already contains `.jj/`. From a new Git checkout, initialize Jujutsu with the existing Git repository as its colocated backend:

```sh
jj git init --colocate
jj status
```

[Source control](source-control.md) documents the Jujutsu repository model and working commands.
