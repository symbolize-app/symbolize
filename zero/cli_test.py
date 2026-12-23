from __future__ import annotations

import os
import subprocess
import sys
from collections.abc import Iterator, Sequence
from pathlib import Path

import click
import pytest
from click.testing import CliRunner

from zero.cli import (
  AliasedGroup,
  cli,
  do_build,
  do_check_all,
  do_check_browser,
  do_check_build,
  do_check_fmt,
  do_check_gen,
  do_check_licenses,
  do_check_lint,
  do_check_pytest,
  do_check_test,
  do_check_vendor,
  do_clean,
  do_dev,
  do_easyrsa_ca,
  do_easyrsa_init,
  do_easyrsa_server,
  do_fix_all,
  do_fix_fmt,
  do_fix_lint,
  do_gen,
  do_run,
  main,
  validate_nodeid,
)
from zero.lib import (
  PYTEST_PARALLEL_THRESHOLD,
  BrowserTestSpec,
  Runner,
  ZeroError,
)
from zero.tst import (
  init_git_repo,
  ram_tempdir,
  run_git,
  scrub_git_environ,
)

_DEBUG_TARGETS = ['root//dev-sim:sim', 'root//svc:manifest']
_RELEASE_TARGETS = ['root//dev-sim:sim', 'root//svc:manifest-release']
_ESLINT_CMD = [
  'eslint',
  '--config',
  'dev-eslint/index.json',
  '--cache',
  '--cache-location',
  'build/eslint-cache',
  '--ignore-path',
  '.gitignore',
  '--max-warnings',
  '0',
  '--ext',
  'js,cjs,mjs',
]


def _fake_targets(_repo: Path, release: bool) -> list[str]:
  return list(_RELEASE_TARGETS if release else _DEBUG_TARGETS)


@pytest.fixture
def shm_repo(monkeypatch: pytest.MonkeyPatch) -> Iterator[Path]:
  with ram_tempdir(prefix='zero-cli-test-') as root:
    home = root / 'home'
    home.mkdir()
    repo = root / 'repo'
    env = scrub_git_environ(monkeypatch, home)
    init_git_repo(repo, env=env)
    (repo / 'zero').mkdir()
    (repo / 'zero' / '__main__.py').write_text('', encoding='utf-8')
    (repo / 'README.md').write_text('# Root\n', encoding='utf-8')
    (repo / 'a.nix').write_text('{}\n', encoding='utf-8')
    (repo / 'Procfile').write_text(
      'watchman__server: watchman --foreground\n'
      'docs: python3 -m http.server\n'
      'rust__build: buck2 run //dev-watchman-client -- --mode rust\n',
      encoding='utf-8',
    )
    run_git(
      ['add', 'Procfile', 'README.md', 'a.nix', 'zero/__main__.py'],
      repo=repo,
      env=env,
    )
    run_git(['commit', '-q', '-m', 'feat: init'], repo=repo, env=env)
    yield repo


def test_help_and_aliases(shm_repo: Path) -> None:
  runner = CliRunner()
  bare = runner.invoke(cli, [], obj=shm_repo)
  help_sub = runner.invoke(cli, ['help'], obj=shm_repo)
  help_flag = runner.invoke(cli, ['--help'], obj=shm_repo)
  assert bare.exit_code == 0
  assert help_sub.exit_code == 0
  assert help_flag.exit_code == 0
  assert bare.output == help_sub.output
  assert bare.output == help_flag.output

  extra = runner.invoke(cli, ['help', 'extra'], obj=shm_repo)
  assert extra.exit_code == 2

  for expected in (
    'Symbolize repository command plane.',
    'check (c)',
    'fix (f)',
    'proj (p)',
  ):
    assert expected in help_flag.output

  fix_help = runner.invoke(cli, ['fix', '--help'], obj=shm_repo)
  assert fix_help.exit_code == 0
  for expected in ('fmt (f)', 'lint (l)', 'Apply lint fixes and format'):
    assert expected in fix_help.output

  check_help = runner.invoke(cli, ['check', '--help'], obj=shm_repo)
  assert check_help.exit_code == 0
  for expected in ('fmt (f)', 'lint (l)', 'type', 'ztest', 'ptest'):
    assert expected in check_help.output

  ztest_help = runner.invoke(
    cli, ['check', 'ztest', '--help'], obj=shm_repo
  )
  assert ztest_help.exit_code == 0
  assert "'<file>_test.py::<test>'" in ztest_help.output
  assert "'zero/<file>_test.py::<test>'" in ztest_help.output

  ptest_help = runner.invoke(
    cli, ['check', 'ptest', '--help'], obj=shm_repo
  )
  assert ptest_help.exit_code == 0
  assert "'proj/<file>_test.py::<test>'" in ptest_help.output


def test_fix_aborts_on_first_failure(
  shm_repo: Path,
  monkeypatch: pytest.MonkeyPatch,
  capsys: pytest.CaptureFixture[str],
) -> None:
  calls: list[list[str]] = []
  buck_fmt_calls: list[tuple[Path, bool]] = []

  def fake_apply(
    repo: Path, *, release: bool = False, runner: Runner
  ) -> bool:
    del runner
    buck_fmt_calls.append((repo, release))
    return True

  monkeypatch.setattr('zero.cli.apply_buck_fmt_diffs', fake_apply)

  def fail_ruff_fmt(cmd: Sequence[str], cwd: Path | None) -> int:
    assert cwd == shm_repo
    calls.append(list(cmd))
    return 1 if cmd[:2] == ['ruff', 'format'] else 0

  assert do_fix_fmt(shm_repo, runner=fail_ruff_fmt) is False
  assert calls == [['ruff', 'format']]
  assert buck_fmt_calls == []

  calls.clear()

  def fail_py_lint(cmd: Sequence[str], cwd: Path | None) -> int:
    assert cwd == shm_repo
    calls.append(list(cmd))
    return 1 if cmd[:2] == ['ruff', 'check'] else 0

  assert do_fix_lint(shm_repo, runner=fail_py_lint) is False
  assert calls == [['ruff', 'check', '--fix']]

  calls.clear()
  assert do_fix_all(shm_repo, runner=fail_py_lint) is False
  assert calls == [['ruff', 'check', '--fix']]

  calls.clear()
  assert do_fix_all(shm_repo, runner=fail_ruff_fmt) is False
  assert calls == [
    ['ruff', 'check', '--fix'],
    [*_ESLINT_CMD, '--fix'],
    ['sqlfluff', 'fix', '--nocolor', '--force', '.'],
    ['ruff', 'format'],
  ]

  calls.clear()
  assert do_fix_all(
    shm_repo, runner=lambda cmd, _cwd: calls.append(list(cmd)) or 0
  )
  assert calls == [
    ['ruff', 'check', '--fix'],
    [*_ESLINT_CMD, '--fix'],
    ['sqlfluff', 'fix', '--nocolor', '--force', '.'],
    ['ruff', 'format'],
    ['dprint', 'fmt'],
    ['nixfmt', '--', 'a.nix'],
  ]
  assert do_fix_all(shm_repo, release=True, runner=lambda _c, _w: 0)
  assert buck_fmt_calls == [(shm_repo, False), (shm_repo, True)]

  def fail_apply(
    _repo: Path, *, release: bool = False, runner: Runner
  ) -> bool:
    del release, runner
    return False

  monkeypatch.setattr('zero.cli.apply_buck_fmt_diffs', fail_apply)
  capsys.readouterr()
  assert do_fix_fmt(shm_repo, runner=lambda _c, _w: 0) is False
  assert '[FAIL] buck-fmt (' in capsys.readouterr().out

  def raise_apply(
    _repo: Path, *, release: bool = False, runner: Runner
  ) -> bool:
    del release, runner
    raise ZeroError('diff exploded')

  monkeypatch.setattr('zero.cli.apply_buck_fmt_diffs', raise_apply)
  assert do_fix_fmt(shm_repo, runner=lambda _c, _w: 0) is False
  captured = capsys.readouterr()
  assert 'Error: diff exploded' in captured.err
  assert '[FAIL] buck-fmt (' in captured.out


def test_check_non_short_circuit(
  shm_repo: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
  monkeypatch.delenv('ZERO_GEN_MODE', raising=False)
  monkeypatch.setattr('zero.cli.buck_build_targets', _fake_targets)
  calls: list[list[str]] = []

  def fail_ruff(cmd: Sequence[str], _cwd: Path | None) -> int:
    calls.append(list(cmd))
    return 1 if cmd[0] == 'ruff' else 0

  assert do_check_fmt(shm_repo, runner=fail_ruff) is False
  assert calls == [
    ['ruff', 'format', '--check'],
    ['dprint', 'check'],
    ['nixfmt', '--check', '--', 'a.nix'],
    ['buck2', 'bxl', '-m', 'debug', 'dev_buck//format.bxl:check'],
  ]

  calls.clear()
  assert do_check_lint(shm_repo, runner=fail_ruff) is False
  assert calls == [
    ['ruff', 'check'],
    ['buck2', 'bxl', '-m', 'debug', 'dev_buck//clippy.bxl:check'],
    _ESLINT_CMD,
    ['sqlfluff', 'lint', '--nocolor', '.'],
  ]

  calls.clear()
  assert do_check_all(shm_repo, runner=fail_ruff) is False
  assert calls == [
    ['ruff', 'format', '--check'],
    ['dprint', 'check'],
    ['nixfmt', '--check', '--', 'a.nix'],
    ['buck2', 'bxl', '-m', 'debug', 'dev_buck//format.bxl:check'],
    ['ruff', 'check'],
    ['buck2', 'bxl', '-m', 'debug', 'dev_buck//clippy.bxl:check'],
    _ESLINT_CMD,
    ['sqlfluff', 'lint', '--nocolor', '.'],
    ['ty', 'check', '--python', sys.prefix, '--error-on-warning'],
    [
      'buck2',
      'run',
      '-m',
      'release',
      '//dev-gen:symbolize-dev-gen-exe',
      '--',
      '--check',
    ],
    ['buck2', 'build', '-m', 'debug', *_DEBUG_TARGETS],
    ['buck2', 'test', '-m', 'debug', '//...'],
    ['pytest', 'zero'],
    ['pytest', 'proj'],
  ]

  calls.clear()
  assert (
    do_check_all(
      shm_repo,
      release=True,
      runner=lambda cmd, _cwd: calls.append(list(cmd)) or 0,
    )
    is True
  )
  assert calls == [
    ['ruff', 'format', '--check'],
    ['dprint', 'check'],
    ['nixfmt', '--check', '--', 'a.nix'],
    ['buck2', 'bxl', '-m', 'release', 'dev_buck//format.bxl:check'],
    ['ruff', 'check'],
    ['buck2', 'bxl', '-m', 'release', 'dev_buck//clippy.bxl:check'],
    _ESLINT_CMD,
    ['sqlfluff', 'lint', '--nocolor', '.'],
    ['ty', 'check', '--python', sys.prefix, '--error-on-warning'],
    [
      'buck2',
      'run',
      '-m',
      'release',
      '//dev-gen:symbolize-dev-gen-exe',
      '--',
      '--check',
    ],
    ['buck2', 'build', '-m', 'release', *_RELEASE_TARGETS],
    ['buck2', 'test', '-m', 'release', '//...'],
    ['pytest', 'zero'],
    ['pytest', 'proj'],
  ]


def test_check_errors_do_not_abort_all(
  shm_repo: Path,
  capsys: pytest.CaptureFixture[str],
  monkeypatch: pytest.MonkeyPatch,
) -> None:
  monkeypatch.delenv('ZERO_GEN_MODE', raising=False)

  def fail_nix(_repo: Path) -> list[str]:
    raise ZeroError('fd failed: boom')

  def fail_targets(_repo: Path, *, release: bool = False) -> list[str]:
    del release
    raise ZeroError('uquery failed: boom')

  monkeypatch.setattr('zero.cli.nix_files', fail_nix)
  monkeypatch.setattr('zero.cli.buck_build_targets', fail_targets)

  calls: list[list[str]] = []
  ok = do_check_all(
    shm_repo, runner=lambda cmd, _cwd: calls.append(list(cmd)) or 0
  )
  assert ok is False
  captured = capsys.readouterr()
  assert 'Error: fd failed: boom' in captured.err
  assert 'Error: uquery failed: boom' in captured.err
  assert '[FAIL] nix-fmt (' in captured.out
  assert '[FAIL] build (' in captured.out
  assert '[PASS] buck-fmt (' in captured.out
  assert calls == [
    ['ruff', 'format', '--check'],
    ['dprint', 'check'],
    ['buck2', 'bxl', '-m', 'debug', 'dev_buck//format.bxl:check'],
    ['ruff', 'check'],
    ['buck2', 'bxl', '-m', 'debug', 'dev_buck//clippy.bxl:check'],
    _ESLINT_CMD,
    ['sqlfluff', 'lint', '--nocolor', '.'],
    ['ty', 'check', '--python', sys.prefix, '--error-on-warning'],
    [
      'buck2',
      'run',
      '-m',
      'release',
      '//dev-gen:symbolize-dev-gen-exe',
      '--',
      '--check',
    ],
    ['buck2', 'test', '-m', 'debug', '//...'],
    ['pytest', 'zero'],
    ['pytest', 'proj'],
  ]

  fix_calls: list[list[str]] = []
  assert (
    do_fix_fmt(
      shm_repo, runner=lambda cmd, _cwd: fix_calls.append(list(cmd)) or 0
    )
    is False
  )
  captured = capsys.readouterr()
  assert fix_calls == [['ruff', 'format'], ['dprint', 'fmt']]
  assert 'Error: fd failed: boom' in captured.err
  assert '[FAIL] nix-fmt (' in captured.out
  assert '[FAIL] fix-fmt (' in captured.out


def test_check_pytest_zero_error_emits_fail_and_does_not_abort_all(
  shm_repo: Path,
  capsys: pytest.CaptureFixture[str],
  monkeypatch: pytest.MonkeyPatch,
) -> None:
  monkeypatch.setattr('zero.cli.buck_build_targets', _fake_targets)
  bad = shm_repo / 'zero' / 'bad_test.py'
  bad.write_bytes(b'\xff\xfe')
  calls: list[list[str]] = []
  ok = do_check_all(
    shm_repo, runner=lambda cmd, _cwd: calls.append(list(cmd)) or 0
  )
  assert ok is False
  captured = capsys.readouterr()
  assert 'Error: Failed to read zero/bad_test.py:' in captured.err
  assert '[FAIL] ztest (' in captured.out
  assert '[PASS] ptest (' in captured.out
  assert '[FAIL] check (' in captured.out
  assert ['pytest', 'proj'] in calls

  bad.unlink()
  assert (
    do_check_pytest(
      'ztest',
      shm_repo,
      nodeids=('bad_nodeid',),
      runner=lambda _cmd, _cwd: 0,
    )
    is False
  )
  captured = capsys.readouterr()
  assert 'Error: Invalid node ID:' in captured.err
  assert '[FAIL] ztest (' in captured.out


def test_pytest_nodeid_validation_and_parallelism(shm_repo: Path) -> None:
  assert validate_nodeid('zero', 'lib_test.py::test_x') == (
    'zero/lib_test.py::test_x'
  )
  assert validate_nodeid('zero', 'zero/lib_test.py::test_x') == (
    'zero/lib_test.py::test_x'
  )
  assert validate_nodeid('zero', 'zero/sub/a_test.py::test_a') == (
    'zero/sub/a_test.py::test_a'
  )
  bad_nodeids = (
    'lib_test.py',
    '::test_x',
    'lib_test.py::',
    '/abs_test.py::test_x',
    '../up_test.py::test_x',
    'zero/../up_test.py::test_x',
    'zero/::test_x',
    'lib.py::test_x',
    'zero/lib.py::test_x',
  )
  for raw in bad_nodeids:
    with pytest.raises(ZeroError) as err_info:
      validate_nodeid('zero', raw)
    assert str(err_info.value) == (
      f'Invalid node ID: {raw!r}. '
      "Expected '<file>_test.py::<test>' or "
      "'zero/<file>_test.py::<test>'."
    )

  calls: list[list[str]] = []

  def rec(cmd: Sequence[str], _cwd: Path | None) -> int:
    calls.append(list(cmd))
    return 0

  assert do_check_pytest('ztest', shm_repo, runner=rec) is True
  assert (
    do_check_pytest('ztest', shm_repo, parallel=True, runner=rec) is True
  )
  many_tests = '\n'.join(
    f'def test_{i}() -> None:\n  pass\n'
    for i in range(PYTEST_PARALLEL_THRESHOLD)
  )
  (shm_repo / 'zero' / 'many_test.py').write_text(
    many_tests, encoding='utf-8'
  )
  assert do_check_pytest('ztest', shm_repo, runner=rec) is True
  assert (
    do_check_pytest('ztest', shm_repo, parallel=False, runner=rec) is True
  )
  assert (
    do_check_pytest(
      'ptest', shm_repo, keyword='db', marker='fast', runner=rec
    )
    is True
  )
  assert (
    do_check_pytest(
      'ztest',
      shm_repo,
      nodeids=('zero/lib_test.py::test_a',),
      parallel=True,
      runner=rec,
    )
    is True
  )
  assert calls == [
    ['pytest', 'zero'],
    ['pytest', '-n', 'auto', 'zero'],
    ['pytest', '-n', 'auto', 'zero'],
    ['pytest', 'zero'],
    ['pytest', '-k', 'db', '-m', 'fast', 'proj'],
    ['pytest', '-n', 'auto', 'zero/lib_test.py::test_a'],
  ]


def test_proj_mount_and_main_chdir(
  shm_repo: Path,
  capsys: pytest.CaptureFixture[str],
) -> None:
  runner = CliRunner()
  proj_res = runner.invoke(cli, ['p', 'list'], obj=shm_repo)
  assert proj_res.exit_code == 0
  assert proj_res.output == (
    'Name  Status  Objective  Summary  Next action\n'
    '----  ------  ---------  -------  -----------\n'
  )

  nested = shm_repo / 'nested'
  nested.mkdir()
  prev = Path.cwd()
  os.chdir(nested)
  try:
    with pytest.raises(SystemExit) as ok_exit:
      main(['help'])
    assert ok_exit.value.code == 0
    assert Path.cwd() == nested.resolve()

    with pytest.raises(SystemExit) as err_exit:
      main(['help', 'extra'])
    assert err_exit.value.code == 2
    assert Path.cwd() == nested.resolve()
  finally:
    os.chdir(prev)

  with ram_tempdir(prefix='zero-no-repo-') as outside:
    os.chdir(outside)
    try:
      capsys.readouterr()
      with pytest.raises(SystemExit) as missing_exit:
        main(['help'])
      assert missing_exit.value.code == 1
      assert capsys.readouterr().err == (
        'Error: zero/__main__.py not found in parent directories.\n'
      )
    finally:
      os.chdir(prev)


def test_aliased_group_converts_zero_error() -> None:
  @click.group(cls=AliasedGroup, aliases={'b': 'boom'})
  def grp() -> None:
    pass

  @grp.command('boom')
  def boom() -> None:
    raise ZeroError('custom error', exit_code=3)

  @grp.command('silent')
  def silent() -> None:
    raise ZeroError('', exit_code=4)

  runner = CliRunner()
  res_msg = runner.invoke(grp, ['b'])
  assert res_msg.exit_code == 3
  assert 'Error: custom error' in res_msg.output

  res_silent = runner.invoke(grp, ['silent'])
  assert res_silent.exit_code == 4
  assert res_silent.output == ''


def test_check_standalone_and_top_level_helpers(
  shm_repo: Path,
  monkeypatch: pytest.MonkeyPatch,
  capsys: pytest.CaptureFixture[str],
) -> None:
  monkeypatch.delenv('ZERO_GEN_MODE', raising=False)
  calls: list[tuple[list[str], Path | None]] = []

  def rec(cmd: Sequence[str], cwd: Path | None) -> int:
    calls.append((list(cmd), cwd))
    return 0

  assert do_check_gen(shm_repo, runner=rec) is True
  assert do_check_gen(shm_repo, debug=True, runner=rec) is True
  assert do_check_vendor(shm_repo, runner=rec) is True
  assert do_check_vendor(shm_repo, debug=True, runner=rec) is True
  assert do_check_licenses(shm_repo, runner=rec) is True
  assert do_check_licenses(shm_repo, debug=True, runner=rec) is True
  assert (
    do_check_build(shm_repo, runner=rec, discover_targets=_fake_targets)
    is True
  )
  assert (
    do_check_build(
      shm_repo,
      release=True,
      runner=rec,
      discover_targets=_fake_targets,
    )
    is True
  )
  assert do_check_test(shm_repo, runner=rec) is True
  assert (
    do_check_test(
      shm_repo,
      release=True,
      targets=('//dev-gen:test',),
      runner=rec,
    )
    is True
  )
  assert (
    do_build(shm_repo, runner=rec, discover_targets=_fake_targets) is True
  )
  assert (
    do_build(
      shm_repo,
      release=True,
      runner=rec,
      discover_targets=_fake_targets,
    )
    is True
  )
  assert do_gen(shm_repo, runner=rec) is True
  assert do_gen(shm_repo, debug=True, runner=rec) is True

  def rc_runner(cmd: Sequence[str], cwd: Path | None) -> int:
    calls.append((list(cmd), cwd))
    return 7

  assert (
    do_dev(
      shm_repo,
      runner=rc_runner,
      discover_restart=lambda _r: ['watchman__server', 'rust__build'],
    )
    == 7
  )
  assert (
    do_dev(shm_repo, runner=rc_runner, discover_restart=lambda _r: []) == 7
  )
  assert (
    do_run(
      shm_repo,
      'svc-gateway-host-run',
      ('--port', '8080'),
      release=True,
      runner=rc_runner,
    )
    == 7
  )

  gen_base = [
    'buck2',
    'run',
    '-m',
    'release',
    '//dev-gen:symbolize-dev-gen-exe',
  ]
  gen_debug = [
    'buck2',
    'run',
    '-m',
    'debug',
    '//dev-gen:symbolize-dev-gen-exe',
  ]
  assert calls == [
    ([*gen_base, '--', '--check'], shm_repo),
    ([*gen_debug, '--', '--check'], shm_repo),
    ([*gen_base, '--', '--check-vendor'], shm_repo),
    ([*gen_debug, '--', '--check-vendor'], shm_repo),
    ([*gen_base, '--', '--check-licenses'], shm_repo),
    ([*gen_debug, '--', '--check-licenses'], shm_repo),
    (['buck2', 'build', '-m', 'debug', *_DEBUG_TARGETS], shm_repo),
    (['buck2', 'build', '-m', 'release', *_RELEASE_TARGETS], shm_repo),
    (['buck2', 'test', '-m', 'debug', '//...'], shm_repo),
    (['buck2', 'test', '-m', 'release', '//dev-gen:test'], shm_repo),
    (['buck2', 'build', '-m', 'debug', *_DEBUG_TARGETS], shm_repo),
    (['buck2', 'build', '-m', 'release', *_RELEASE_TARGETS], shm_repo),
    (gen_base, shm_repo),
    (gen_debug, shm_repo),
    (
      [
        'overmind',
        'start',
        '--no-port',
        '--auto-restart=watchman__server,rust__build',
      ],
      shm_repo,
    ),
    (['overmind', 'start', '--no-port'], shm_repo),
    (
      [
        'buck2',
        'run',
        '-m',
        'release',
        '//svc-gateway-host-run',
        '--',
        '--port',
        '8080',
      ],
      shm_repo,
    ),
  ]

  def fail_discover(_r: Path, _rel: bool) -> list[str]:
    raise ZeroError('no targets')

  capsys.readouterr()
  assert (
    do_build(shm_repo, runner=rec, discover_targets=fail_discover) is False
  )
  captured = capsys.readouterr()
  assert 'Error: no targets' in captured.err
  assert '[FAIL] build (' in captured.out

  clean_calls: list[list[str]] = []

  def clean_rec(cmd: Sequence[str], _cwd: Path | None) -> int:
    clean_calls.append(list(cmd))
    return 0

  assert do_clean(shm_repo, runner=clean_rec) is True
  cache = shm_repo / 'build' / 'eslint-cache'
  cache.parent.mkdir(parents=True)
  cache.write_text('cache', encoding='utf-8')
  assert do_clean(shm_repo, runner=clean_rec) is True
  assert not cache.exists()

  cache.mkdir()
  capsys.readouterr()
  assert do_clean(shm_repo, runner=clean_rec) is False
  captured = capsys.readouterr()
  assert 'Error: Failed to remove eslint-cache:' in captured.err
  assert '[FAIL] eslint-clean (' in captured.out
  assert clean_calls == [['buck2', 'clean']] * 3


def test_do_check_browser(
  shm_repo: Path, capsys: pytest.CaptureFixture[str]
) -> None:
  specs_with_manifest = [
    BrowserTestSpec(
      label='dev-esbuild:sw',
      build_dirs=(),
      run_dir='dev-esbuild',
      module='sw_main',
      needs_esbuild_manifest=True,
    ),
    BrowserTestSpec(
      label='svc-guest',
      build_dirs=('svc-guest',),
      run_dir='svc-guest',
      module='guest_main',
      needs_esbuild_manifest=False,
    ),
    BrowserTestSpec(
      label='svc-guest:sw',
      build_dirs=('svc-guest',),
      run_dir='svc-guest',
      module='guest_sw_main',
      needs_esbuild_manifest=False,
    ),
  ]
  specs_no_manifest = [specs_with_manifest[1]]
  calls: list[tuple[list[str], Path | None]] = []

  def ok_rec(cmd: Sequence[str], cwd: Path | None) -> int:
    calls.append((list(cmd), cwd))
    return 0

  def fake_manifests(_repo: Path, release: bool) -> list[str]:
    assert release is False
    return ['root//svc-guest:manifest']

  assert (
    do_check_browser(
      shm_repo,
      runner=ok_rec,
      discover=lambda _r: specs_with_manifest,
      discover_manifests=fake_manifests,
    )
    is True
  )
  assert calls == [
    (
      ['buck2', 'build', '-m', 'debug', 'root//svc-guest:manifest'],
      shm_repo,
    ),
    (['gleam', 'run', '--module', 'sw_main'], shm_repo / 'dev-esbuild'),
    (['gleam', 'build'], shm_repo / 'svc-guest'),
    (['gleam', 'run', '--module', 'guest_main'], shm_repo / 'svc-guest'),
    (
      ['gleam', 'run', '--module', 'guest_sw_main'],
      shm_repo / 'svc-guest',
    ),
  ]

  calls.clear()
  assert (
    do_check_browser(
      shm_repo,
      runner=ok_rec,
      discover=lambda _r: specs_no_manifest,
      discover_manifests=lambda _r, _rel: pytest.fail('unexpected query'),
    )
    is True
  )
  assert calls == [
    (['gleam', 'build'], shm_repo / 'svc-guest'),
    (['gleam', 'run', '--module', 'guest_main'], shm_repo / 'svc-guest'),
  ]

  calls.clear()
  assert (
    do_check_browser(
      shm_repo,
      runner=lambda cmd, cwd: calls.append((list(cmd), cwd)) or 1,
      discover=lambda _r: specs_with_manifest,
      discover_manifests=fake_manifests,
    )
    is False
  )
  assert len(calls) == 1

  calls.clear()
  assert (
    do_check_browser(
      shm_repo,
      runner=lambda cmd, cwd: (
        calls.append((list(cmd), cwd))
        or int(list(cmd) == ['gleam', 'build'])
      ),
      discover=lambda _r: specs_with_manifest,
      discover_manifests=fake_manifests,
    )
    is False
  )
  assert calls[-1] == (['gleam', 'build'], shm_repo / 'svc-guest')

  calls.clear()
  assert (
    do_check_browser(
      shm_repo,
      runner=lambda cmd, cwd: (
        calls.append((list(cmd), cwd))
        or int(list(cmd) == ['gleam', 'run', '--module', 'sw_main'])
      ),
      discover=lambda _r: specs_with_manifest,
      discover_manifests=fake_manifests,
    )
    is False
  )
  assert len(calls) == 2

  def fail_discover(_r: Path) -> list[BrowserTestSpec]:
    raise ZeroError('bad workspace')

  def fail_manifests(_r: Path, _rel: bool) -> list[str]:
    raise ZeroError('manifest query failed')

  capsys.readouterr()
  assert (
    do_check_browser(
      shm_repo,
      runner=ok_rec,
      discover=fail_discover,
      discover_manifests=fake_manifests,
    )
    is False
  )
  assert 'Error: bad workspace' in capsys.readouterr().err

  assert (
    do_check_browser(
      shm_repo,
      runner=ok_rec,
      discover=lambda _r: specs_with_manifest,
      discover_manifests=fail_manifests,
    )
    is False
  )
  assert 'Error: manifest query failed' in capsys.readouterr().err

  assert (
    do_check_browser(
      shm_repo,
      runner=ok_rec,
      discover=lambda _r: specs_with_manifest,
      discover_manifests=lambda _r, _rel: [],
    )
    is False
  )
  assert 'must not be empty' in capsys.readouterr().err

  assert (
    do_check_browser(
      shm_repo,
      runner=lambda _c, _w: pytest.fail('unexpected command'),
      discover=lambda _r: [],
      discover_manifests=lambda _r, _rel: pytest.fail('unexpected query'),
    )
    is False
  )
  captured = capsys.readouterr()
  assert 'Error: No browser tests discovered.' in captured.err
  assert '[FAIL] browser (' in captured.out


def test_easyrsa_idempotency_env_and_failures(
  shm_repo: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
  monkeypatch.delenv('EASYRSA_PKI', raising=False)
  calls: list[list[str]] = []
  probed: list[list[str]] = []

  def rec(cmd: Sequence[str], cwd: Path | None) -> int:
    assert cwd == shm_repo
    calls.append(list(cmd))
    return 0

  def ok_probe(cmd: Sequence[str], cwd: Path | None) -> bool:
    assert cwd == shm_repo
    probed.append(list(cmd))
    return True

  def false_probe(cmd: Sequence[str], cwd: Path | None) -> bool:
    assert cwd == shm_repo
    probed.append(list(cmd))
    return False

  assert do_easyrsa_init(shm_repo, runner=rec) is True
  assert calls == [['easyrsa', 'init-pki']]

  (shm_repo / '.pki').mkdir()
  calls.clear()
  assert do_easyrsa_init(shm_repo, runner=rec) is True
  assert calls == []

  custom_pki = shm_repo / 'custom-pki'
  monkeypatch.setenv('EASYRSA_PKI', 'custom-pki')
  assert do_easyrsa_init(shm_repo, runner=rec) is True
  assert calls == [['easyrsa', 'init-pki']]
  custom_pki.mkdir()
  calls.clear()
  assert do_easyrsa_init(shm_repo, runner=rec) is True
  assert calls == []
  monkeypatch.delenv('EASYRSA_PKI', raising=False)

  assert do_easyrsa_ca(shm_repo, runner=rec, prober=ok_probe) is True
  assert probed == [['easyrsa', 'show-ca']]
  assert calls == []

  probed.clear()
  assert do_easyrsa_server(shm_repo, runner=rec, prober=ok_probe) is True
  assert probed == [['easyrsa', 'verify-cert', 'symbolize-gateway']]
  assert calls == []

  (shm_repo / '.pki').rmdir()
  probed.clear()
  calls.clear()
  assert (
    do_easyrsa_server(shm_repo, runner=rec, prober=false_probe) is True
  )
  assert probed == [
    ['easyrsa', 'verify-cert', 'symbolize-gateway'],
    ['easyrsa', 'show-ca'],
  ]
  assert calls == [
    ['easyrsa', 'init-pki'],
    ['easyrsa', 'build-ca'],
    ['easyrsa', '--san=IP:::1', 'build-server-full', 'symbolize-gateway'],
  ]

  calls.clear()
  assert (
    do_easyrsa_ca(
      shm_repo,
      runner=lambda cmd, _w: calls.append(list(cmd)) or 1,
      prober=false_probe,
    )
    is False
  )
  assert calls == [['easyrsa', 'init-pki']]

  calls.clear()

  def fail_ca(cmd: Sequence[str], _cwd: Path | None) -> int:
    calls.append(list(cmd))
    return 1 if cmd[1] == 'build-ca' else 0

  assert (
    do_easyrsa_server(shm_repo, runner=fail_ca, prober=false_probe)
    is False
  )
  assert calls == [['easyrsa', 'init-pki'], ['easyrsa', 'build-ca']]

  def missing_binary(cmd: Sequence[str], _cwd: Path | None) -> bool:
    raise ZeroError(f'Failed to run {cmd[0]}: not found')

  with pytest.raises(ZeroError, match='Failed to run easyrsa'):
    do_easyrsa_ca(shm_repo, runner=rec, prober=missing_binary)
  with pytest.raises(ZeroError, match='Failed to run easyrsa'):
    do_easyrsa_server(shm_repo, runner=rec, prober=missing_binary)


def test_cli_wiring_aliases_run_dev_and_easyrsa(
  shm_repo: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
  runner = CliRunner()
  root_help = runner.invoke(cli, ['--help'], obj=shm_repo)
  assert root_help.exit_code == 0
  for expected in (
    'build (b)',
    'check (c)',
    'clean',
    'dev (d)',
    'easyrsa',
    'fix (f)',
    'gen (g)',
    'proj (p)',
    'run',
  ):
    assert expected in root_help.output

  for args in (
    ['c', '--help'],
    ['c', 'b', '--help'],
    ['c', 't', '--help'],
    ['c', 'g', '--help'],
    ['easyrsa', '--help'],
  ):
    res = runner.invoke(cli, args, obj=shm_repo)
    assert res.exit_code == 0

  seen: list[tuple[list[str], Path | None]] = []
  ret_code = 0

  def fake_run(
    cmd: Sequence[str], *, cwd: Path | None, check: bool
  ) -> subprocess.CompletedProcess[bytes]:
    assert check is False
    seen.append((list(cmd), cwd))
    return subprocess.CompletedProcess(
      args=list(cmd), returncode=ret_code, stdout=b'', stderr=b''
    )

  monkeypatch.setattr('zero.lib.subprocess.run', fake_run)

  res_run = runner.invoke(
    cli,
    ['run', 'svc-gateway-host-run', '--', '--port', '8080'],
    obj=shm_repo,
  )
  assert res_run.exit_code == 0

  res_rel = runner.invoke(
    cli,
    ['run', '--release', '//dev-sim', '--flag', 'value'],
    obj=shm_repo,
  )
  assert res_rel.exit_code == 0

  res_empty = runner.invoke(cli, ['run', ''], obj=shm_repo)
  assert res_empty.exit_code == 1
  assert 'Buck2 target must not be empty.' in res_empty.output

  res_flag = runner.invoke(
    cli, ['run', '--relase', 'dev-sim'], obj=shm_repo
  )
  assert res_flag.exit_code == 1
  assert (
    "Invalid Buck2 target: '--relase'. Pass -- before target flags."
    in res_flag.output
  )

  res_dev_ok = runner.invoke(cli, ['dev'], obj=shm_repo)
  assert res_dev_ok.exit_code == 0

  ret_code = 42
  res_dev_err = runner.invoke(cli, ['d'], obj=shm_repo)
  assert res_dev_err.exit_code == 42

  assert seen == [
    (
      [
        'buck2',
        'run',
        '-m',
        'debug',
        '//svc-gateway-host-run',
        '--',
        '--port',
        '8080',
      ],
      shm_repo,
    ),
    (
      [
        'buck2',
        'run',
        '-m',
        'release',
        '//dev-sim',
        '--',
        '--flag',
        'value',
      ],
      shm_repo,
    ),
    (
      [
        'overmind',
        'start',
        '--no-port',
        '--auto-restart=watchman__server,rust__build',
      ],
      shm_repo,
    ),
    (
      [
        'overmind',
        'start',
        '--no-port',
        '--auto-restart=watchman__server,rust__build',
      ],
      shm_repo,
    ),
  ]

  (shm_repo / 'Procfile').unlink()
  res_no_procfile = runner.invoke(cli, ['dev'], obj=shm_repo)
  assert res_no_procfile.exit_code == 1
  assert 'Failed to read Procfile:' in res_no_procfile.output

  def raise_missing(
    cmd: Sequence[str], *, cwd: Path | None, check: bool
  ) -> subprocess.CompletedProcess[bytes]:
    del cmd, cwd, check
    raise FileNotFoundError(2, 'easyrsa not found')

  monkeypatch.setattr('zero.lib.subprocess.run', raise_missing)
  res_missing_rsa = runner.invoke(cli, ['easyrsa', 'ca'], obj=shm_repo)
  assert res_missing_rsa.exit_code == 1
  assert 'Failed to run easyrsa:' in res_missing_rsa.output


def test_mode_flags_propagation_and_rejection(
  shm_repo: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
  runner = CliRunner()
  seen: list[tuple[str, bool]] = []

  def fake_build(
    _repo: Path, *, release: bool = False, **_kwargs: object
  ) -> bool:
    seen.append(('build', release))
    return True

  def fake_run(
    _repo: Path,
    target: str,
    args: Sequence[str] = (),
    *,
    release: bool = False,
  ) -> int:
    suffix = f':{" ".join(args)}' if args else ''
    seen.append((f'run:{target}{suffix}', release))
    return 0

  def fake_fix_all(
    _repo: Path, *, release: bool = False, **_kwargs: object
  ) -> bool:
    seen.append(('fix', release))
    return True

  def fake_fix_fmt(
    _repo: Path, *, release: bool = False, **_kwargs: object
  ) -> bool:
    seen.append(('fix-fmt', release))
    return True

  def fake_fix_lint(_repo: Path, **_kwargs: object) -> bool:
    seen.append(('fix-lint', False))
    return True

  def fake_check_all(
    _repo: Path, *, release: bool = False, **_kwargs: object
  ) -> bool:
    seen.append(('check', release))
    return True

  def fake_check_fmt(
    _repo: Path, *, release: bool = False, **_kwargs: object
  ) -> bool:
    seen.append(('check-fmt', release))
    return True

  def fake_check_lint(
    _repo: Path, *, release: bool = False, **_kwargs: object
  ) -> bool:
    seen.append(('check-lint', release))
    return True

  def fake_check_build(
    _repo: Path, *, release: bool = False, **_kwargs: object
  ) -> bool:
    seen.append(('check-build', release))
    return True

  def fake_check_test(
    _repo: Path, *, release: bool = False, **_kwargs: object
  ) -> bool:
    seen.append(('check-test', release))
    return True

  monkeypatch.setattr('zero.cli.do_build', fake_build)
  monkeypatch.setattr('zero.cli.do_run', fake_run)
  monkeypatch.setattr('zero.cli.do_fix_all', fake_fix_all)
  monkeypatch.setattr('zero.cli.do_fix_fmt', fake_fix_fmt)
  monkeypatch.setattr('zero.cli.do_fix_lint', fake_fix_lint)
  monkeypatch.setattr('zero.cli.do_check_all', fake_check_all)
  monkeypatch.setattr('zero.cli.do_check_fmt', fake_check_fmt)
  monkeypatch.setattr('zero.cli.do_check_lint', fake_check_lint)
  monkeypatch.setattr('zero.cli.do_check_build', fake_check_build)
  monkeypatch.setattr('zero.cli.do_check_test', fake_check_test)

  for args, expected in (
    (['build'], ('build', False)),
    (['build', '--release'], ('build', True)),
    (['run', 'dev-sim'], ('run:dev-sim', False)),
    (['run', '--release', 'dev-sim'], ('run:dev-sim', True)),
    (
      ['run', '--release', 'dev-sim', '--', '--release'],
      ('run:dev-sim:--release', True),
    ),
    (
      ['run', '--release', 'dev-sim', '--debug'],
      ('run:dev-sim:--debug', True),
    ),
    (['run', 'dev-sim', '--debug'], ('run:dev-sim:--debug', False)),
    (['fix'], ('fix', False)),
    (['fix', '--release'], ('fix', True)),
    (['fix', 'fmt'], ('fix-fmt', False)),
    (['fix', 'fmt', '--release'], ('fix-fmt', True)),
    (['fix', '--release', 'fmt'], ('fix-fmt', True)),
    (['fix', '--release', 'f'], ('fix-fmt', True)),
    (['fix', 'lint'], ('fix-lint', False)),
    (['check'], ('check', False)),
    (['check', '--release'], ('check', True)),
    (['check', 'fmt'], ('check-fmt', False)),
    (['check', 'fmt', '--release'], ('check-fmt', True)),
    (['check', '--release', 'fmt'], ('check-fmt', True)),
    (['check', '--release', 'f'], ('check-fmt', True)),
    (['check', 'lint'], ('check-lint', False)),
    (['check', 'lint', '--release'], ('check-lint', True)),
    (['check', '--release', 'lint'], ('check-lint', True)),
    (['check', '--release', 'l'], ('check-lint', True)),
    (['check', 'build'], ('check-build', False)),
    (['check', 'build', '--release'], ('check-build', True)),
    (['check', '--release', 'build'], ('check-build', True)),
    (['check', '--release', 'b'], ('check-build', True)),
    (['check', 'test'], ('check-test', False)),
    (['check', 'test', '--release'], ('check-test', True)),
    (['check', '--release', 'test'], ('check-test', True)),
    (['check', '--release', 't'], ('check-test', True)),
  ):
    res = runner.invoke(cli, args, obj=shm_repo)
    assert res.exit_code == 0, (args, res.output)
    assert seen[-1] == expected

  for bad_args, err_text in (
    (['fix', '--release', 'lint'], "'0 fix lint'"),
    (['fix', '--release', 'l'], "'0 fix lint'"),
    (['check', '--release', 'type'], "'0 check type'"),
    (['check', '--release', 'gen'], "'0 check gen'"),
    (['check', '--release', 'g'], "'0 check gen'"),
    (['check', '--release', 'vendor'], "'0 check vendor'"),
    (['check', '--release', 'licenses'], "'0 check licenses'"),
    (['check', '--release', 'browser'], "'0 check browser'"),
    (['check', '--release', 'ztest'], "'0 check ztest'"),
    (['check', '--release', 'ptest'], "'0 check ptest'"),
  ):
    res = runner.invoke(cli, bad_args, obj=shm_repo)
    assert res.exit_code == 1, (bad_args, res.output)
    assert f"'--release' is not supported for {err_text}." in res.output

  gen_calls: list[list[str]] = []

  def fake_gen_run(
    cmd: Sequence[str], *, cwd: Path | None, check: bool
  ) -> subprocess.CompletedProcess[bytes]:
    assert cwd == shm_repo
    assert check is False
    gen_calls.append(list(cmd))
    return subprocess.CompletedProcess(
      args=list(cmd), returncode=0, stdout=b'', stderr=b''
    )

  monkeypatch.setattr('zero.lib.subprocess.run', fake_gen_run)
  monkeypatch.delenv('ZERO_GEN_MODE', raising=False)
  assert runner.invoke(cli, ['gen'], obj=shm_repo).exit_code == 0
  monkeypatch.setenv('ZERO_GEN_MODE', 'debug')
  assert runner.invoke(cli, ['gen'], obj=shm_repo).exit_code == 0
  monkeypatch.setenv('ZERO_GEN_MODE', 'release')
  assert (
    runner.invoke(cli, ['gen', '--debug'], obj=shm_repo).exit_code == 0
  )
  assert runner.invoke(cli, ['check', 'gen'], obj=shm_repo).exit_code == 0
  assert (
    runner.invoke(cli, ['check', 'gen', '--debug'], obj=shm_repo).exit_code
    == 0
  )
  assert (
    runner.invoke(cli, ['check', 'vendor'], obj=shm_repo).exit_code == 0
  )
  assert (
    runner.invoke(
      cli, ['check', 'vendor', '--debug'], obj=shm_repo
    ).exit_code
    == 0
  )
  assert (
    runner.invoke(cli, ['check', 'licenses'], obj=shm_repo).exit_code == 0
  )
  assert (
    runner.invoke(
      cli, ['check', 'licenses', '--debug'], obj=shm_repo
    ).exit_code
    == 0
  )
  gen_rel = [
    'buck2',
    'run',
    '-m',
    'release',
    '//dev-gen:symbolize-dev-gen-exe',
  ]
  gen_dbg = [
    'buck2',
    'run',
    '-m',
    'debug',
    '//dev-gen:symbolize-dev-gen-exe',
  ]
  assert gen_calls == [
    gen_rel,
    gen_dbg,
    gen_dbg,
    [*gen_rel, '--', '--check'],
    [*gen_dbg, '--', '--check'],
    [*gen_rel, '--', '--check-vendor'],
    [*gen_dbg, '--', '--check-vendor'],
    [*gen_rel, '--', '--check-licenses'],
    [*gen_dbg, '--', '--check-licenses'],
  ]

  for rejected_args in (
    ['build', '--debug'],
    ['fix', '--debug'],
    ['fix', 'fmt', '--debug'],
    ['check', '--debug'],
    ['check', 'fmt', '--debug'],
    ['check', 'lint', '--debug'],
    ['check', 'build', '--debug'],
    ['check', 'test', '--debug'],
    ['gen', '--release'],
    ['check', 'gen', '--release'],
    ['check', 'vendor', '--release'],
    ['check', 'licenses', '--release'],
  ):
    res = runner.invoke(cli, rejected_args, obj=shm_repo)
    assert res.exit_code == 2, (rejected_args, res.output)

  monkeypatch.setattr('zero.cli.do_run', do_run)
  res_run_debug = runner.invoke(
    cli, ['run', '--debug', 'dev-sim'], obj=shm_repo
  )
  assert res_run_debug.exit_code == 1, res_run_debug.output
  assert (
    "Invalid Buck2 target: '--debug'. Pass -- before target flags."
    in res_run_debug.output
  )

  build_help = runner.invoke(
    cli, ['check', 'build', '--help'], obj=shm_repo
  )
  assert build_help.exit_code == 0
  assert 'debug by default' in build_help.output
  test_help = runner.invoke(cli, ['check', 'test', '--help'], obj=shm_repo)
  assert test_help.exit_code == 0
  assert 'defaults to debug //...' in test_help.output
  gen_help = runner.invoke(cli, ['gen', '--help'], obj=shm_repo)
  assert gen_help.exit_code == 0
  assert 'ZERO_GEN_MODE' in gen_help.output
  assert '--debug' in gen_help.output
