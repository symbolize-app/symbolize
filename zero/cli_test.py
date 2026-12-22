from __future__ import annotations

import os
import sys
from collections.abc import Iterator, Sequence
from pathlib import Path

import click
import pytest
from click.testing import CliRunner

from zero.cli import (
  AliasedGroup,
  cli,
  do_check_all,
  do_check_fmt,
  do_check_lint,
  do_check_pytest,
  do_fix_all,
  do_fix_fmt,
  do_fix_lint,
  main,
  validate_nodeid,
)
from zero.lib import PYTEST_PARALLEL_THRESHOLD, ZeroError
from zero.tst import (
  init_git_repo,
  ram_tempdir,
  run_git,
  scrub_git_environ,
)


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
    run_git(
      ['add', 'README.md', 'a.nix', 'zero/__main__.py'],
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


def test_fix_aborts_on_first_failure(shm_repo: Path) -> None:
  calls: list[list[str]] = []

  def fail_ruff_fmt(cmd: Sequence[str], cwd: Path | None) -> int:
    assert cwd == shm_repo
    calls.append(list(cmd))
    return 1 if cmd[:2] == ['ruff', 'format'] else 0

  assert do_fix_fmt(shm_repo, runner=fail_ruff_fmt) is False
  assert calls == [['ruff', 'format']]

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
  assert calls == [['ruff', 'check', '--fix'], ['ruff', 'format']]

  calls.clear()
  assert do_fix_all(
    shm_repo, runner=lambda cmd, _cwd: calls.append(list(cmd)) or 0
  )
  assert calls == [
    ['ruff', 'check', '--fix'],
    ['ruff', 'format'],
    ['nixfmt', '--', 'a.nix'],
  ]


def test_check_non_short_circuit(shm_repo: Path) -> None:
  calls: list[list[str]] = []

  def fail_ruff(cmd: Sequence[str], _cwd: Path | None) -> int:
    calls.append(list(cmd))
    return 1 if cmd[0] == 'ruff' else 0

  assert do_check_fmt(shm_repo, runner=fail_ruff) is False
  assert calls == [
    ['ruff', 'format', '--check'],
    ['nixfmt', '--check', '--', 'a.nix'],
  ]

  calls.clear()
  assert do_check_lint(shm_repo, runner=fail_ruff) is False
  assert calls == [['ruff', 'check']]

  calls.clear()
  assert do_check_all(shm_repo, runner=fail_ruff) is False
  assert calls == [
    ['ruff', 'format', '--check'],
    ['nixfmt', '--check', '--', 'a.nix'],
    ['ruff', 'check'],
    ['ty', 'check', '--python', sys.prefix, '--error-on-warning'],
    ['pytest', 'zero'],
    ['pytest', 'proj'],
  ]

  calls.clear()
  assert (
    do_check_all(
      shm_repo, runner=lambda cmd, _cwd: calls.append(list(cmd)) or 0
    )
    is True
  )


def test_check_all_reports_inventory_error_without_aborting(
  capsys: pytest.CaptureFixture[str],
) -> None:
  with ram_tempdir(prefix='zero-non-git-') as root:
    calls: list[list[str]] = []
    ok = do_check_all(
      root, runner=lambda cmd, _cwd: calls.append(list(cmd)) or 0
    )
    assert ok is False
    captured = capsys.readouterr()
    assert 'Error: git ls-files failed:' in captured.err
    assert '[FAIL] nix-fmt (' in captured.out
    assert calls == [
      ['ruff', 'format', '--check'],
      ['ruff', 'check'],
      ['ty', 'check', '--python', sys.prefix, '--error-on-warning'],
      ['pytest', 'zero'],
      ['pytest', 'proj'],
    ]

  with ram_tempdir(prefix='zero-fix-non-git-') as root:
    fix_calls: list[list[str]] = []
    assert (
      do_fix_fmt(
        root, runner=lambda cmd, _cwd: fix_calls.append(list(cmd)) or 0
      )
      is False
    )
    captured = capsys.readouterr()
    assert fix_calls == [['ruff', 'format']]
    assert 'Error: git ls-files failed:' in captured.err
    assert '[FAIL] nix-fmt (' in captured.out
    assert '[FAIL] fix-fmt (' in captured.out


def test_check_pytest_zero_error_emits_fail_and_does_not_abort_all(
  shm_repo: Path,
  capsys: pytest.CaptureFixture[str],
) -> None:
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
