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
  BrowserTestSpec,
  Prober,
  Runner,
  ZeroError,
  apply_buck_fmt_diffs,
  buck_build_cmd,
  buck_build_targets,
  buck_clean_cmd,
  buck_fmt_check_cmd,
  buck_lint_cmd,
  buck_run_cmd,
  buck_test_cmd,
  count_pytest_tests,
  dev_gen_cmd,
  discover_browser_tests,
  dprint_cmd,
  easyrsa_build_ca_cmd,
  easyrsa_build_server_cmd,
  easyrsa_init_cmd,
  easyrsa_pki_dir,
  easyrsa_show_ca_cmd,
  easyrsa_verify_cert_cmd,
  esbuild_manifest_targets,
  find_repo_root,
  js_lint_cmd,
  nix_files,
  nix_fmt_cmd,
  overmind_start_cmd,
  probe_cmd,
  procfile_watchman_processes,
  py_fmt_cmd,
  py_lint_cmd,
  pytest_cmd,
  run_cmd,
  run_timed_cmd,
  sql_lint_cmd,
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

  def resolve_command(
    self, ctx: click.Context, args: list[str]
  ) -> tuple[str | None, click.Command | None, list[str]]:
    cmd_name, cmd, rest = super().resolve_command(ctx, args)
    if cmd is not None and cmd_name is not None:
      return self._aliases.get(cmd_name, cmd_name), cmd, rest
    return cmd_name, cmd, rest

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


def _default_build_targets(repo: Path, release: bool) -> list[str]:
  return buck_build_targets(repo, release=release)


def _default_manifest_targets(repo: Path, release: bool) -> list[str]:
  return esbuild_manifest_targets(repo, release=release)


def _resolve_fmt_steps(
  repo: Path,
  *,
  check: bool,
) -> tuple[
  list[tuple[str, tuple[str, ...]]],
  ZeroError | None,
]:
  pre_steps: list[tuple[str, tuple[str, ...]]] = [
    ('py-fmt', py_fmt_cmd(check=check)),
    ('dprint', dprint_cmd(check=check)),
  ]
  try:
    nix_paths = nix_files(repo)
  except ZeroError as err:
    return pre_steps, err
  if nix_paths:
    pre_steps.append(('nix-fmt', nix_fmt_cmd(nix_paths, check=check)))
  return pre_steps, None


def do_fix_fmt(
  repo: Path,
  runner: Runner = run_cmd,
  *,
  release: bool = False,
) -> bool:
  def _buck_fmt() -> bool:
    try:
      return apply_buck_fmt_diffs(repo, release=release, runner=runner)
    except ZeroError as err:
      click.echo(f'Error: {err}', err=True)
      return False

  def _step() -> bool:
    pre_steps, nix_err = _resolve_fmt_steps(repo, check=False)
    if not _run_steps(pre_steps, cwd=repo, runner=runner, fail_fast=True):
      return False
    if nix_err is not None:
      return _fail_step('nix-fmt', nix_err)
    return timed_step('buck-fmt', _buck_fmt)

  return timed_step('fix-fmt', _step)


def do_fix_lint(repo: Path, runner: Runner = run_cmd) -> bool:
  steps: list[tuple[str, Sequence[str]]] = [
    ('py-lint', py_lint_cmd(fix=True)),
    ('js-lint', js_lint_cmd(fix=True)),
    ('sql-lint', sql_lint_cmd(fix=True)),
  ]
  return timed_step(
    'fix-lint',
    lambda: _run_steps(steps, cwd=repo, runner=runner, fail_fast=True),
  )


def do_fix_all(
  repo: Path,
  runner: Runner = run_cmd,
  *,
  release: bool = False,
) -> bool:
  return timed_step(
    'fix',
    lambda: (
      do_fix_lint(repo, runner)
      and do_fix_fmt(repo, runner, release=release)
    ),
  )


def do_check_fmt(
  repo: Path,
  runner: Runner = run_cmd,
  *,
  release: bool = False,
) -> bool:
  def _step() -> bool:
    pre_steps, nix_err = _resolve_fmt_steps(repo, check=True)
    ok = _run_steps(pre_steps, cwd=repo, runner=runner, fail_fast=False)
    if nix_err is not None:
      _fail_step('nix-fmt', nix_err)
      ok = False
    if not run_timed_cmd(
      'buck-fmt',
      list(buck_fmt_check_cmd(release=release)),
      cwd=repo,
      runner=runner,
    ):
      ok = False
    return ok

  return timed_step('check-fmt', _step)


def do_check_lint(
  repo: Path,
  runner: Runner = run_cmd,
  *,
  release: bool = False,
) -> bool:
  steps: list[tuple[str, Sequence[str]]] = [
    ('py-lint', py_lint_cmd()),
    ('buck-lint', buck_lint_cmd(release=release)),
    ('js-lint', js_lint_cmd()),
    ('sql-lint', sql_lint_cmd()),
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


def do_check_gen(
  repo: Path,
  runner: Runner = run_cmd,
  *,
  debug: bool = False,
) -> bool:
  mode = 'debug' if debug else None
  return run_timed_cmd(
    'gen',
    list(dev_gen_cmd('--check', mode=mode)),
    cwd=repo,
    runner=runner,
  )


def do_check_build(
  repo: Path,
  runner: Runner = run_cmd,
  *,
  release: bool = False,
  discover_targets: Callable[
    [Path, bool], Sequence[str]
  ] = _default_build_targets,
) -> bool:
  return do_build(
    repo,
    release=release,
    runner=runner,
    discover_targets=discover_targets,
  )


def do_check_test(
  repo: Path,
  *,
  release: bool = False,
  targets: Sequence[str] = ('//...',),
  runner: Runner = run_cmd,
) -> bool:
  resolved = targets or ('//...',)
  return run_timed_cmd(
    'test',
    list(buck_test_cmd(release=release, targets=resolved)),
    cwd=repo,
    runner=runner,
  )


def do_check_vendor(
  repo: Path,
  runner: Runner = run_cmd,
  *,
  debug: bool = False,
) -> bool:
  mode = 'debug' if debug else None
  return run_timed_cmd(
    'vendor',
    list(dev_gen_cmd('--check-vendor', mode=mode)),
    cwd=repo,
    runner=runner,
  )


def do_check_licenses(
  repo: Path,
  runner: Runner = run_cmd,
  *,
  debug: bool = False,
) -> bool:
  mode = 'debug' if debug else None
  return run_timed_cmd(
    'licenses',
    list(dev_gen_cmd('--check-licenses', mode=mode)),
    cwd=repo,
    runner=runner,
  )


def do_check_browser(
  repo: Path,
  runner: Runner = run_cmd,
  *,
  discover: Callable[[Path], Sequence[BrowserTestSpec]] = (
    discover_browser_tests
  ),
  discover_manifests: Callable[
    [Path, bool], Sequence[str]
  ] = _default_manifest_targets,
) -> bool:
  def _step() -> bool:
    try:
      specs = list(discover(repo))
    except ZeroError as err:
      click.echo(f'Error: {err}', err=True)
      return False
    if not specs:
      click.echo('Error: No browser tests discovered.', err=True)
      return False
    if any(spec.needs_esbuild_manifest for spec in specs):
      try:
        manifest_targets = discover_manifests(repo, False)
        manifest_cmd = list(
          buck_build_cmd(manifest_targets, release=False)
        )
      except ZeroError as err:
        click.echo(f'Error: {err}', err=True)
        return False
      if not run_timed_cmd(
        'esbuild-manifest', manifest_cmd, cwd=repo, runner=runner
      ):
        return False
    built_dirs: set[str] = set()
    for spec in specs:
      for build_dir in spec.build_dirs:
        if build_dir in built_dirs:
          continue
        if not run_timed_cmd(
          f'{spec.label}:build',
          ['gleam', 'build'],
          cwd=repo / build_dir,
          runner=runner,
        ):
          return False
        built_dirs.add(build_dir)
      if not run_timed_cmd(
        spec.label,
        ['gleam', 'run', '--module', spec.module],
        cwd=repo / spec.run_dir,
        runner=runner,
      ):
        return False
    return True

  return timed_step('browser', _step)


def do_build(
  repo: Path,
  *,
  release: bool = False,
  runner: Runner = run_cmd,
  discover_targets: Callable[
    [Path, bool], Sequence[str]
  ] = _default_build_targets,
) -> bool:
  def _step() -> bool:
    try:
      targets = discover_targets(repo, release)
      cmd = buck_build_cmd(targets, release=release)
    except ZeroError as err:
      click.echo(f'Error: {err}', err=True)
      return False
    return runner(list(cmd), repo) == 0

  return timed_step('build', _step)


def do_gen(
  repo: Path,
  runner: Runner = run_cmd,
  *,
  debug: bool = False,
) -> bool:
  mode = 'debug' if debug else None
  return run_timed_cmd(
    'gen',
    list(dev_gen_cmd(mode=mode)),
    cwd=repo,
    runner=runner,
  )


def do_dev(
  repo: Path,
  runner: Runner = run_cmd,
  *,
  discover_restart: Callable[
    [Path], Sequence[str]
  ] = procfile_watchman_processes,
) -> int:
  return runner(list(overmind_start_cmd(discover_restart(repo))), repo)


def do_run(
  repo: Path,
  target: str,
  args: Sequence[str] = (),
  *,
  release: bool = False,
  runner: Runner = run_cmd,
) -> int:
  return runner(list(buck_run_cmd(target, args, release=release)), repo)


def do_easyrsa_init(repo: Path, runner: Runner = run_cmd) -> bool:
  if easyrsa_pki_dir(repo).is_dir():
    return True
  return run_timed_cmd(
    'easyrsa-init', list(easyrsa_init_cmd()), cwd=repo, runner=runner
  )


def do_easyrsa_ca(
  repo: Path,
  runner: Runner = run_cmd,
  *,
  prober: Prober = probe_cmd,
) -> bool:
  if prober(list(easyrsa_show_ca_cmd()), repo):
    return True
  if not do_easyrsa_init(repo, runner):
    return False
  return run_timed_cmd(
    'easyrsa-ca',
    list(easyrsa_build_ca_cmd()),
    cwd=repo,
    runner=runner,
  )


def do_easyrsa_server(
  repo: Path,
  runner: Runner = run_cmd,
  *,
  prober: Prober = probe_cmd,
) -> bool:
  if prober(list(easyrsa_verify_cert_cmd()), repo):
    return True
  if not do_easyrsa_ca(repo, runner, prober=prober):
    return False
  return run_timed_cmd(
    'easyrsa-server',
    list(easyrsa_build_server_cmd()),
    cwd=repo,
    runner=runner,
  )


def do_clean(repo: Path, runner: Runner = run_cmd) -> bool:
  def _eslint_clean() -> bool:
    cache_path = repo / 'build' / 'eslint-cache'
    try:
      cache_path.unlink(missing_ok=True)
    except OSError as err:
      click.echo(f'Error: Failed to remove eslint-cache: {err}', err=True)
      return False
    return True

  def _step() -> bool:
    buck_ok = run_timed_cmd(
      'buck-clean', list(buck_clean_cmd()), cwd=repo, runner=runner
    )
    eslint_ok = timed_step('eslint-clean', _eslint_clean)
    return buck_ok and eslint_ok

  return timed_step('clean', _step)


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


_FIX_RELEASE_SUBCOMMANDS = frozenset({'fmt'})
_CHECK_RELEASE_SUBCOMMANDS = frozenset({'fmt', 'lint', 'build', 'test'})


def _effective_release(ctx: click.Context, release: bool) -> bool:
  return release or bool(ctx.parent and ctx.parent.params.get('release'))


def do_check_all(
  repo: Path,
  *,
  release: bool = False,
  runner: Runner = run_cmd,
) -> bool:
  def _step() -> bool:
    checks: list[Callable[[], bool]] = [
      lambda: do_check_fmt(repo, runner=runner, release=release),
      lambda: do_check_lint(repo, runner=runner, release=release),
      lambda: do_check_type(repo, runner=runner),
      lambda: do_check_gen(repo, runner=runner),
      lambda: do_check_build(repo, runner=runner, release=release),
      lambda: do_check_test(repo, release=release, runner=runner),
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
    'b': 'build',
    'g': 'gen',
    'd': 'dev',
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


@cli.command(
  'build',
  help='Build Buck2 workspace targets (debug by default).',
  short_help='Build Buck2 targets.',
)
@click.option(
  '--release',
  is_flag=True,
  default=False,
  help='Build Buck2 targets in release mode.',
)
@click.pass_context
def build_cmd(ctx: click.Context, release: bool) -> None:
  _exit_on_fail(do_build(_repo(ctx), release=release))


@cli.command(
  'gen',
  help=(
    'Run dev-gen code generation (release or ZERO_GEN_MODE by default).'
  ),
  short_help='Run code generation.',
)
@click.option(
  '--debug',
  is_flag=True,
  default=False,
  help='Run dev-gen in debug mode (overrides ZERO_GEN_MODE).',
)
@click.pass_context
def gen_cmd(ctx: click.Context, debug: bool) -> None:
  _exit_on_fail(do_gen(_repo(ctx), debug=debug))


@cli.command(
  'dev',
  help='Start the Overmind local development environment.',
  short_help='Start local dev services.',
)
@click.pass_context
def dev_cmd(ctx: click.Context) -> None:
  rc = do_dev(_repo(ctx))
  if rc != 0:
    sys.exit(rc)


@cli.command(
  'run',
  context_settings={'ignore_unknown_options': True},
  help=(
    'Run a Buck2 target with optional trailing arguments '
    '(debug by default).'
  ),
  short_help='Run a Buck2 target.',
)
@click.argument('target')
@click.option(
  '--release',
  is_flag=True,
  default=False,
  help='Run the Buck2 target in release mode.',
)
@click.argument('args', nargs=-1, type=click.UNPROCESSED)
@click.pass_context
def run_subcmd(
  ctx: click.Context,
  target: str,
  release: bool,
  args: tuple[str, ...],
) -> None:
  rc = do_run(_repo(ctx), target, args, release=release)
  if rc != 0:
    sys.exit(rc)


@cli.group(
  'easyrsa',
  cls=AliasedGroup,
  help='Manage local development Easy-RSA PKI certificates.',
  short_help='Manage local PKI certs.',
)
def easyrsa_group() -> None:
  pass


@easyrsa_group.command(
  'init',
  help='Initialize local PKI directory if missing.',
)
@click.pass_context
def easyrsa_init_subcmd(ctx: click.Context) -> None:
  _exit_on_fail(do_easyrsa_init(_repo(ctx)))


@easyrsa_group.command(
  'ca',
  help='Initialize PKI and build the local CA certificate if missing.',
  short_help='Build local CA cert.',
)
@click.pass_context
def easyrsa_ca_subcmd(ctx: click.Context) -> None:
  _exit_on_fail(do_easyrsa_ca(_repo(ctx)))


@easyrsa_group.command(
  'server',
  help='Ensure PKI and CA exist, then build the gateway server cert.',
  short_help='Build gateway server cert.',
)
@click.pass_context
def easyrsa_server_subcmd(ctx: click.Context) -> None:
  _exit_on_fail(do_easyrsa_server(_repo(ctx)))


@cli.command(
  'clean',
  help='Clean Buck2 outputs and remove build/eslint-cache.',
  short_help='Clean build artifacts.',
)
@click.pass_context
def clean_cmd(ctx: click.Context) -> None:
  _exit_on_fail(do_clean(_repo(ctx)))


@cli.group(
  'fix',
  cls=AliasedGroup,
  aliases={'f': 'fmt', 'l': 'lint'},
  invoke_without_command=True,
  help=(
    'Apply lint fixes and format the codebase '
    '(debug Buck2 mode by default).'
  ),
)
@click.option(
  '--release',
  is_flag=True,
  default=False,
  help='Run Buck2 formatting steps in release mode.',
)
@click.pass_context
def fix_group(ctx: click.Context, release: bool) -> None:
  if ctx.invoked_subcommand is None:
    _exit_on_fail(do_fix_all(_repo(ctx), release=release))
  elif release and ctx.invoked_subcommand not in _FIX_RELEASE_SUBCOMMANDS:
    raise ZeroError(
      f"'--release' is not supported for '0 fix {ctx.invoked_subcommand}'."
    )


@fix_group.command(
  'fmt',
  help=(
    'Format Python, dprint, Nix, and Buck2-managed files '
    '(debug Buck2 mode by default).'
  ),
  short_help='Format repository files.',
)
@click.option(
  '--release',
  is_flag=True,
  default=False,
  help='Run Buck2 formatting in release mode.',
)
@click.pass_context
def fix_fmt_cmd(ctx: click.Context, release: bool) -> None:
  _exit_on_fail(
    do_fix_fmt(_repo(ctx), release=_effective_release(ctx, release))
  )


@fix_group.command(
  'lint',
  help='Apply Ruff, ESLint, and SQLFluff lint fixes.',
  short_help='Apply lint fixes.',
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
    'g': 'gen',
    'b': 'build',
    't': 'test',
  },
  invoke_without_command=True,
  help=(
    'Run repository checks (all checks when no subcommand is given; '
    'debug Buck2 mode by default).'
  ),
)
@click.option(
  '--release',
  is_flag=True,
  default=False,
  help='Run Buck2 check steps in release mode.',
)
@click.pass_context
def check_group(ctx: click.Context, release: bool) -> None:
  if ctx.invoked_subcommand is None:
    _exit_on_fail(do_check_all(_repo(ctx), release=release))
  elif (
    release and ctx.invoked_subcommand not in _CHECK_RELEASE_SUBCOMMANDS
  ):
    raise ZeroError(
      "'--release' is not supported for "
      f"'0 check {ctx.invoked_subcommand}'."
    )


@check_group.command(
  'fmt',
  help=(
    'Check Python, dprint, Nix, and Buck2-managed formatting '
    '(debug Buck2 mode by default).'
  ),
  short_help='Check formatting.',
)
@click.option(
  '--release',
  is_flag=True,
  default=False,
  help='Run Buck2 format checks in release mode.',
)
@click.pass_context
def check_fmt_cmd(ctx: click.Context, release: bool) -> None:
  _exit_on_fail(
    do_check_fmt(_repo(ctx), release=_effective_release(ctx, release))
  )


@check_group.command(
  'lint',
  help=(
    'Run Ruff, Buck2 clippy, ESLint, and SQLFluff lint checks '
    '(debug Buck2 mode by default).'
  ),
  short_help='Run lint checks.',
)
@click.option(
  '--release',
  is_flag=True,
  default=False,
  help='Run Buck2 clippy in release mode.',
)
@click.pass_context
def check_lint_cmd(ctx: click.Context, release: bool) -> None:
  _exit_on_fail(
    do_check_lint(_repo(ctx), release=_effective_release(ctx, release))
  )


@check_group.command(
  'type',
  help='Run ty static type checking across Python code and tests.',
)
@click.pass_context
def check_type_cmd(ctx: click.Context) -> None:
  _exit_on_fail(do_check_type(_repo(ctx)))


@check_group.command(
  'gen',
  help=(
    'Verify generated files, vendor closures, and licenses '
    '(release or ZERO_GEN_MODE by default).'
  ),
  short_help='Check generated files.',
)
@click.option(
  '--debug',
  is_flag=True,
  default=False,
  help='Run dev-gen in debug mode (overrides ZERO_GEN_MODE).',
)
@click.pass_context
def check_gen_cmd(ctx: click.Context, debug: bool) -> None:
  _exit_on_fail(do_check_gen(_repo(ctx), debug=debug))


@check_group.command(
  'build',
  help='Build Buck2 workspace targets (debug by default).',
  short_help='Build Buck2 targets.',
)
@click.option(
  '--release',
  is_flag=True,
  default=False,
  help='Build Buck2 targets in release mode.',
)
@click.pass_context
def check_build_cmd(ctx: click.Context, release: bool) -> None:
  _exit_on_fail(
    do_check_build(_repo(ctx), release=_effective_release(ctx, release))
  )


@check_group.command(
  'test',
  help='Run Buck2 tests (defaults to debug //...).',
  short_help='Run Buck2 tests.',
)
@click.option(
  '--release',
  is_flag=True,
  default=False,
  help='Run Buck2 tests in release mode.',
)
@click.argument('targets', nargs=-1)
@click.pass_context
def check_test_cmd(
  ctx: click.Context, release: bool, targets: tuple[str, ...]
) -> None:
  _exit_on_fail(
    do_check_test(
      _repo(ctx),
      release=_effective_release(ctx, release),
      targets=targets or ('//...',),
    )
  )


@check_group.command(
  'vendor',
  help=(
    'Run standalone dev-gen vendor closure checks '
    '(release or ZERO_GEN_MODE by default).'
  ),
  short_help='Check vendor closure.',
)
@click.option(
  '--debug',
  is_flag=True,
  default=False,
  help='Run dev-gen in debug mode (overrides ZERO_GEN_MODE).',
)
@click.pass_context
def check_vendor_cmd(ctx: click.Context, debug: bool) -> None:
  _exit_on_fail(do_check_vendor(_repo(ctx), debug=debug))


@check_group.command(
  'licenses',
  help=(
    'Run standalone dev-gen third-party license checks '
    '(release or ZERO_GEN_MODE by default).'
  ),
  short_help='Check vendor licenses.',
)
@click.option(
  '--debug',
  is_flag=True,
  default=False,
  help='Run dev-gen in debug mode (overrides ZERO_GEN_MODE).',
)
@click.pass_context
def check_licenses_cmd(ctx: click.Context, debug: bool) -> None:
  _exit_on_fail(do_check_licenses(_repo(ctx), debug=debug))


@check_group.command(
  'browser',
  help='Run standalone Gleam browser test suites.',
  short_help='Run browser tests.',
)
@click.pass_context
def check_browser_cmd(ctx: click.Context) -> None:
  _exit_on_fail(do_check_browser(_repo(ctx)))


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
