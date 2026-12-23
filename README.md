# Symbolize <img width="30" height="30" src="art/favicon.svg?raw=true"/>

[Vision](vision.md)

## Setup

### Nix package manager

1. Install Nix 2.15.0 (pinned via Determinate Systems 0.9.1 installer)
1. Install Devenv 2.2.2 in the default user profile

```sh
curl --proto '=https' --tlsv1.2 -sSf -L https://install.determinate.systems/nix/tag/v0.9.1 | sh -s -- install
nix profile install github:NixOS/nixpkgs/e8be7818e19ada32105a8af937a6a473b38167ca#devenv
```

#### Upgrade

1. Nix: uninstall, then reinstall
1. Devenv: replace the pinned Devenv version and corresponding Nixpkgs revision below, then reinstall the profile entry

```sh
nix profile remove devenv
nix profile install github:NixOS/nixpkgs/e8be7818e19ada32105a8af937a6a473b38167ca#devenv
```

### Devenv

1. Hook Devenv into Zsh
1. Allow this repo

```sh
echo 'eval "$(devenv hook zsh)"' >> $HOME/.zshrc
devenv allow
```

Devenv auto-reload is disabled for this project so Watchman remains the sole file watcher.

Devenv provides Node, Chromium, ESLint, dprint, the `0` / `zero` command plane ([Command plane](zero/README.md)), the `0 proj` project system ([Project system](proj/README.md)), and the native toolchain. The remaining JavaScript build/runtime dependencies are checked out under `vendor/` and are used through explicit paths; no Node package-manager install is required.

### Easy-RSA

General:

```sh
0 easyrsa server
```

Ubuntu:

```sh
sudo cp .pki/ca.crt /usr/local/share/ca-certificates
sudo update-ca-certificates
```

Arch Linux:

```sh
sudo trust anchor .pki/ca.crt
```

Chrome & Firefox:

- Navigate settings UI to manually import `.pki/ca.crt`

## Visual Studio Code

1. Install [Visual Studio Code](https://code.visualstudio.com/docs/setup/setup-overview)
1. Run the command `Tasks: Allow Automatic Tasks in Folder`

## Commands

Common commands are listed below; run `0 --help` or see [Command plane](zero/README.md) for the full list.

- `0 check` (`0 c`) — run grouped validation checks (debug Buck2 mode by default; `--release` for release mode)
- `0 fix` (`0 f`) — apply lint fixes and format the codebase (debug Buck2 mode by default; `--release` for release mode)
- `0 build` (`0 b`) — build Buck2 workspace targets (debug by default; `--release` for release mode)
- `0 gen` (`0 g`) — run `dev-gen` code generation (release or `ZERO_GEN_MODE` by default; `--debug` for debug mode)
- `0 dev` (`0 d`) — start the Overmind local development environment
- `0 run <target>` — run a Buck2 target with optional trailing arguments (debug by default; `--release` for release mode)
- `0 easyrsa` — manage local development Easy-RSA PKI certificates
- `0 clean` — clean Buck2 outputs and remove `build/eslint-cache`
- `0 proj` (`0 p`) — manage project state (see [Project system](proj/README.md))

## Continuous integration

Buildkite is the pull-request merge gate, running `0 check --release` via `.buildkite/ci-check.sh`. See [Buildkite CI](.buildkite/README.md) for pipeline identity, caching, and build inspection.

## License

This project is licensed under the terms of the [MIT license](LICENSE-MIT) and the [Apache License (Version 2.0)](LICENSE-APACHE), at your option.
