from __future__ import annotations

import os
import sys
from collections.abc import Callable, Mapping, MutableMapping, Sequence
from pathlib import Path, PurePosixPath
from typing import Never

import click

from proj.cli import project_group
from zero.lib import (
  PYTEST_SUITE_DIRS,
  Runner,
  ZeroError,
  count_pytest_tests,
  find_repo_root,
  git_ls_files,
  nix_files,
  nix_fmt_cmd,
  py_fmt_cmd,
  py_lint_cmd,
  pytest_cmd,
  run_cmd,
  run_timed_cmd,
  timed_step,
  ty_check_cmd,
)


def _raise_click_error(err: ZeroError) -> Never:
  message = str(err)
  if not message:
    raise click.exceptions.Exit(err.exit_code) from err
  exc = click.ClickException(message)
  exc.exit_code = err.exit_code
  raise exc from err


class AliasedGroup(click.Group):
  def __init__(
    self,
    name: str | None = None,
    commands: (
      MutableMapping[str, click.Command] | Sequence[click.Command] | None
    ) = None,
    aliases: Mapping[str, str] | None = None,
    *,
    invoke_without_command: bool = False,
    no_args_is_help: bool | None = None,
    subcommand_metavar: str | None = None,
    chain: bool = False,
    result_callback: Callable[..., object] | None = None,
    **attrs: object,
  ) -> None:
    super().__init__(
      name=name,
      commands=commands,
      invoke_without_command=invoke_without_command,
      no_args_is_help=no_args_is_help,
      subcommand_metavar=subcommand_metavar,
      chain=chain,
      result_callback=result_callback,
      **attrs,
    )
    self._aliases = dict(aliases) if aliases else {}

  def get_command(
    self, ctx: click.Context, cmd_name: str
  ) -> click.Command | None:
    target = self._aliases.get(cmd_name, cmd_name)
    return super().get_command(ctx, target)

  def _aliases_for(self, target: str) -> tuple[str, ...]:
    return tuple(
      alias for alias, mapped in self._aliases.items() if mapped == target
    )

  def format_commands(
    self, ctx: click.Context, formatter: click.HelpFormatter
  ) -> None:
    commands: list[tuple[str, click.Command]] = []
    for subcommand in self.list_commands(ctx):
      cmd = self.get_command(ctx, subcommand)
      if cmd is None or cmd.hidden:
        continue
      aliases = self._aliases_for(subcommand)
      label = (
        f'{subcommand} ({", ".join(aliases)})' if aliases else subcommand
      )
      commands.append((label, cmd))

    if not commands:
      return
    limit = formatter.width - 6 - max(len(label) for label, _ in commands)
    rows = [
      (label, cmd.get_short_help_str(limit)) for label, cmd in commands
    ]
    if rows:
      with formatter.section('Commands'):
        formatter.write_dl(rows)

  def invoke(self, ctx: click.Context) -> object:
    try:
      return super().invoke(ctx)
    except ZeroError as err:
      _raise_click_error(err)


def _repo(ctx: click.Context) -> Path:
  if isinstance(ctx.obj, Path):
    return ctx.obj
  return find_repo_root()


def _exit_on_fail(ok: bool) -> None:
  if not ok:
    sys.exit(1)


def _run_steps(
  steps: Sequence[tuple[str, Sequence[str]]],
  *,
  cwd: Path,
  runner: Runner,
  fail_fast: bool,
) -> bool:
  ok = True
  for label, cmd in steps:
    if not run_timed_cmd(label, list(cmd), cwd=cwd, runner=runner):
      if fail_fast:
        return False
      ok = False
  return ok


def _fail_step(label: str, err: ZeroError) -> bool:
  def _emit() -> bool:
    click.echo(f'Error: {err}', err=True)
    return False

  return timed_step(label, _emit)


def _resolve_fmt_steps(
  repo: Path,
  *,
  check: bool,
  inventory: Sequence[str] | ZeroError | None = None,
) -> tuple[list[tuple[str, tuple[str, ...]]], ZeroError | None]:
  steps: list[tuple[str, tuple[str, ...]]] = [
    ('py-fmt', py_fmt_cmd(check=check)),
  ]
  if isinstance(inventory, ZeroError):
    return steps, inventory
  try:
    nix_paths = nix_files(repo, inventory)
  except ZeroError as err:
    return steps, err
  if nix_paths:
    steps.append(('nix-fmt', nix_fmt_cmd(nix_paths, check=check)))
  return steps, None


def do_fix_fmt(repo: Path, runner: Runner = run_cmd) -> bool:
  def _step() -> bool:
    steps, nix_err = _resolve_fmt_steps(repo, check=False)
    if not _run_steps(steps, cwd=repo, runner=runner, fail_fast=True):
      return False
    if nix_err is not None:
      return _fail_step('nix-fmt', nix_err)
    return True

  return timed_step('fix-fmt', _step)


def do_fix_lint(repo: Path, runner: Runner = run_cmd) -> bool:
  steps: list[tuple[str, Sequence[str]]] = [
    ('py-lint', py_lint_cmd(fix=True)),
  ]
  return timed_step(
    'fix-lint',
    lambda: _run_steps(steps, cwd=repo, runner=runner, fail_fast=True),
  )


def do_fix_all(repo: Path, runner: Runner = run_cmd) -> bool:
  return timed_step(
    'fix',
    lambda: do_fix_lint(repo, runner) and do_fix_fmt(repo, runner),
  )


def do_check_fmt(
  repo: Path,
  runner: Runner = run_cmd,
  *,
  inventory: Sequence[str] | ZeroError | None = None,
) -> bool:
  def _step() -> bool:
    steps, nix_err = _resolve_fmt_steps(
      repo, check=True, inventory=inventory
    )
    ok = _run_steps(steps, cwd=repo, runner=runner, fail_fast=False)
    if nix_err is not None:
      _fail_step('nix-fmt', nix_err)
      ok = False
    return ok

  return timed_step('check-fmt', _step)


def do_check_lint(repo: Path, runner: Runner = run_cmd) -> bool:
  steps: list[tuple[str, Sequence[str]]] = [
    ('py-lint', py_lint_cmd()),
  ]
  return timed_step(
    'check-lint',
    lambda: _run_steps(steps, cwd=repo, runner=runner, fail_fast=False),
  )


def do_check_type(repo: Path, runner: Runner = run_cmd) -> bool:
  return run_timed_cmd(
    'type',
    list(ty_check_cmd()),
    cwd=repo,
    runner=runner,
  )


def validate_nodeid(suite_dir: str, raw: str) -> str:
  hint = (
    f'Invalid node ID: {raw!r}. '
    f"Expected '<file>_test.py::<test>' or "
    f"'{suite_dir}/<file>_test.py::<test>'."
  )
  rel_file, sep, selector = raw.partition('::')
  if not sep or not rel_file or not selector:
    raise ZeroError(hint)
  rel_path = PurePosixPath(rel_file)
  if rel_path.is_absolute() or '..' in rel_path.parts:
    raise ZeroError(hint)
  norm = rel_path.as_posix()
  prefix = f'{suite_dir}/'
  if norm.startswith(prefix):
    norm = norm.removeprefix(prefix)
  if not norm or not norm.endswith('_test.py'):
    raise ZeroError(hint)
  return f'{suite_dir}/{norm}::{selector}'


def do_check_pytest(
  suite: str,
  repo: Path,
  *,
  keyword: str | None = None,
  marker: str | None = None,
  nodeids: Sequence[str] = (),
  parallel: bool | None = None,
  runner: Runner = run_cmd,
) -> bool:
  suite_dir = PYTEST_SUITE_DIRS[suite]

  def _step() -> bool:
    try:
      rewritten = [validate_nodeid(suite_dir, nid) for nid in nodeids]
      filtered = bool(keyword or marker or rewritten)
      test_count = (
        count_pytest_tests(repo, suite_dir)
        if parallel is None and not filtered
        else None
      )
    except ZeroError as err:
      click.echo(f'Error: {err}', err=True)
      return False
    cmd = list(
      pytest_cmd(
        suite,
        keyword=keyword,
        marker=marker,
        targets=rewritten,
        parallel=parallel,
        test_count=test_count,
      )
    )
    return runner(cmd, repo) == 0

  return timed_step(suite, _step)


def do_check_all(repo: Path, *, runner: Runner = run_cmd) -> bool:
  def _step() -> bool:
    inv: list[str] | ZeroError
    try:
      inv = git_ls_files(repo)
    except ZeroError as err:
      inv = err

    checks: list[Callable[[], bool]] = [
      lambda: do_check_fmt(repo, runner, inventory=inv),
      lambda: do_check_lint(repo, runner=runner),
      lambda: do_check_type(repo, runner),
      lambda: do_check_pytest('ztest', repo, runner=runner),
      lambda: do_check_pytest('ptest', repo, runner=runner),
    ]
    ok = True
    for check in checks:
      if not check():
        ok = False
    return ok

  return timed_step('check', _step)


@click.group(
  cls=AliasedGroup,
  name='0',
  aliases={
    'f': 'fix',
    'c': 'check',
    'p': 'proj',
  },
  invoke_without_command=True,
  help='Symbolize repository command plane.',
)
@click.pass_context
def cli(ctx: click.Context) -> None:
  if not isinstance(ctx.obj, Path):
    ctx.obj = find_repo_root()
  if ctx.invoked_subcommand is None:
    click.echo(ctx.get_help())


@cli.command('help', help='Show root command-plane help.')
@click.pass_context
def help_cmd(ctx: click.Context) -> None:
  assert ctx.parent is not None
  click.echo(ctx.parent.get_help())


cli.add_command(project_group, name='proj')


@cli.group(
  'fix',
  cls=AliasedGroup,
  aliases={'f': 'fmt', 'l': 'lint'},
  invoke_without_command=True,
  help='Apply lint fixes and format the codebase.',
)
@click.pass_context
def fix_group(ctx: click.Context) -> None:
  if ctx.invoked_subcommand is None:
    _exit_on_fail(do_fix_all(_repo(ctx)))


@fix_group.command(
  'fmt',
  help='Format Python and Nix files.',
)
@click.pass_context
def fix_fmt_cmd(ctx: click.Context) -> None:
  _exit_on_fail(do_fix_fmt(_repo(ctx)))


@fix_group.command(
  'lint',
  help='Apply Ruff lint fixes across Python code and tests.',
  short_help='Apply Python lint fixes.',
)
@click.pass_context
def fix_lint_cmd(ctx: click.Context) -> None:
  _exit_on_fail(do_fix_lint(_repo(ctx)))


@cli.group(
  'check',
  cls=AliasedGroup,
  aliases={
    'f': 'fmt',
    'l': 'lint',
  },
  invoke_without_command=True,
  help='Run repository checks (all checks when no subcommand is given).',
)
@click.pass_context
def check_group(ctx: click.Context) -> None:
  if ctx.invoked_subcommand is None:
    _exit_on_fail(do_check_all(_repo(ctx)))


@check_group.command(
  'fmt',
  help='Check Python and Nix formatting.',
)
@click.pass_context
def check_fmt_cmd(ctx: click.Context) -> None:
  _exit_on_fail(do_check_fmt(_repo(ctx)))


@check_group.command(
  'lint',
  help='Run Ruff lint checks across Python code and tests.',
  short_help='Run Python lint checks.',
)
@click.pass_context
def check_lint_cmd(ctx: click.Context) -> None:
  _exit_on_fail(do_check_lint(_repo(ctx)))


@check_group.command(
  'type',
  help='Run ty static type checking across Python code and tests.',
)
@click.pass_context
def check_type_cmd(ctx: click.Context) -> None:
  _exit_on_fail(do_check_type(_repo(ctx)))


def _pytest_command(suite: str, description: str) -> click.Command:
  suite_dir = PYTEST_SUITE_DIRS[suite]

  @click.command(suite, help=description)
  @click.option(
    '-k',
    'keyword',
    default=None,
    help='Filter tests by pytest keyword expression.',
  )
  @click.option(
    '-m',
    'marker',
    default=None,
    help='Filter tests by pytest marker expression.',
  )
  @click.option(
    '--nodeid',
    'nodeids',
    multiple=True,
    help=(
      "Select a test node ID ('<file>_test.py::<test>' or "
      f"'{suite_dir}/<file>_test.py::<test>'); repeatable."
    ),
  )
  @click.option(
    '--parallel/--no-parallel',
    default=None,
    help=(
      'Force pytest-xdist parallel workers or single-process execution.'
    ),
  )
  @click.pass_context
  def _cmd(
    ctx: click.Context,
    keyword: str | None,
    marker: str | None,
    nodeids: tuple[str, ...],
    parallel: bool | None,
  ) -> None:
    _exit_on_fail(
      do_check_pytest(
        suite,
        _repo(ctx),
        keyword=keyword,
        marker=marker,
        nodeids=nodeids,
        parallel=parallel,
      )
    )

  return _cmd


check_group.add_command(
  _pytest_command('ztest', 'Run command-plane Python tests in zero/.'),
  name='ztest',
)
check_group.add_command(
  _pytest_command('ptest', 'Run project workflow Python tests in proj/.'),
  name='ptest',
)


def main(argv: Sequence[str] | None = None) -> None:
  try:
    repo = find_repo_root()
    prev = Path.cwd()
    os.chdir(repo)
  except ZeroError as err:
    if str(err):
      exc = click.ClickException(str(err))
      exc.exit_code = err.exit_code
      exc.show()
    sys.exit(err.exit_code)
  except OSError as err:
    click.ClickException(str(err)).show()
    sys.exit(1)
  try:
    cli.main(
      args=list(argv) if argv is not None else None,
      prog_name='0',
      obj=repo,
    )
  finally:
    os.chdir(prev)
