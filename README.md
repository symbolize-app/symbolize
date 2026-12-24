# Symbolize <img width="30" height="30" src="art/favicon.svg?raw=true"/>

[Vision](vision.md) defines the product aims and design principles guiding Symbolize.

## Contributing

The [contribution guide](CONTRIBUTING.md) sets the acceptance baseline for every change, grounding clearly correct work in Symbolize's vision, subtractive design, and governing documentation. Contributors use it whenever proposing, implementing, or reviewing repository work.

## Setup

Consult the [setup guide](setup.md) to install and configure the local development environment before building Symbolize, starting local services, or running repository checks.

## Source control

Consult the [source-control guide](source-control.md) when working with Symbolize's colocated Jujutsu repository, maintaining changes, recovering operations, or publishing branches.

## Commands

Common commands are listed below; run `0 --help` or see [command plane](zero/README.md) for the full list.

- `0 check` (`0 c`) — run grouped validation checks (debug Buck2 mode by default; `--release` for release mode)
- `0 fix` (`0 f`) — apply lint fixes and format the codebase (debug Buck2 mode by default; `--release` for release mode)
- `0 build` (`0 b`) — build Buck2 workspace targets (debug by default; `--release` for release mode)
- `0 gen` (`0 g`) — run `dev-gen` code generation (`ZERO_GEN_MODE` or release by default; `--debug` for debug mode)
- `0 dev` (`0 d`) — start the Overmind local development environment
- `0 run <target>` — run a Buck2 target with optional trailing arguments (debug by default; `--release` for release mode)
- `0 easyrsa` — manage local development Easy-RSA PKI certificates
- `0 clean` — clean Buck2 outputs and remove `build/eslint-cache`
- `0 proj` (`0 p`) — manage project state (see [project system](proj/README.md))

## Project system

Meaningful work runs through the [project system](proj/README.md), which tracks charters, stages, tasks, goals, and handoff state under `.tmp/` via `0 proj`.

## Agent system

The Symbolize agent system ([`sys.md`](sys.md)) sets the operating contract for LLM agents working in the repository, binding them to repository authority, context recovery, tool rules, and handoff expectations. Its requirements govern agents rather than humans; human contributors consult it when maintaining agent behaviour.

## Continuous integration

Buildkite is the pull-request merge gate, running `0 check --release` via [`.buildkite/ci-check.sh`](.buildkite/ci-check.sh). See [Buildkite CI](.buildkite/README.md) for pipeline identity, caching, and build inspection.

## Licence

This project is dual-licensed under the [MIT License](LICENSE-MIT) and the [Apache License, Version 2.0](LICENSE-APACHE), permitting use, copying, and modification under either licence.
