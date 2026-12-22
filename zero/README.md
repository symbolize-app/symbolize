# Command plane

The command plane (`zero/`) is Symbolize's repository CLI, exposed on `PATH` as `0` and `zero` by Devenv and anchored to the enclosing checkout. Contributors invoke it to format Python and Nix files and lint Python files (`0 fix`), run validation checks and test suites (`0 check`), and operate the project system (`0 proj`).

## Checks and tests

[Checks and tests](checks.md) specifies every `0 check` subcommand, the Git-backed file inventory, and the Python test runner, serving contributors running validation steps or diagnosing check failures.

## Launcher and layout

[Launcher and layout](launcher.md) defines the `zero/` package boundaries, the Devenv wrapper and CLI entry contracts, `0 fix`, and how `0 proj` is mounted, serving contributors invoking `0` directly or modifying command-plane internals.
