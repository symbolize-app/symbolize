# Command plane

The command plane (`zero/`) is Symbolize's repository CLI, exposed on `PATH` as `0` and `zero` by Devenv and anchored to the enclosing checkout. It covers formatting and lint fixes (`0 fix`), validation checks and test suites (`0 check`), Buck2 builds, code generation, runs, and cleanup (`0 build`, `0 gen`, `0 run`, `0 clean`), local Overmind services (`0 dev`), local Easy-RSA PKI setup (`0 easyrsa`), and the project system (`0 proj`).

## Checks and tests

[Checks and tests](checks.md) specifies every `0 check` subcommand, `fd`-backed file discovery, and the Python test runner, serving contributors running validation steps or diagnosing check failures.

## Launcher and layout

[Launcher and layout](launcher.md) specifies how the `0` command plane is packaged, launched, configured, and wired to its commands and tools. Follow it when invoking `0` commands directly, diagnosing environment integration, or modifying `zero/` internals.
