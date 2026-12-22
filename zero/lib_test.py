from __future__ import annotations

import os
import subprocess
import sys
from collections.abc import Iterator, Sequence
from pathlib import Path

import pytest

from zero.lib import (
  PYTEST_PARALLEL_THRESHOLD,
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
from zero.tst import (
  init_git_repo,
  ram_tempdir,
  run_git,
  scrub_git_environ,
)


@pytest.fixture
def shm_dir() -> Iterator[Path]:
  with ram_tempdir(prefix='zero-lib-test-') as root:
    yield root


def test_find_repo_root(shm_dir: Path) -> None:
  repo = shm_dir / 'repo'
  nested = repo / 'a' / 'b'
  nested.mkdir(parents=True)
  (repo / 'zero').mkdir()

  with pytest.raises(
    ZeroError,
    match=r'zero/__main__\.py not found in parent directories\.',
  ):
    find_repo_root(nested)

  (repo / 'zero' / '__main__.py').mkdir()
  with pytest.raises(ZeroError):
    find_repo_root(nested)

  (repo / 'zero' / '__main__.py').rmdir()
  (repo / 'zero' / '__main__.py').write_text('', encoding='utf-8')
  assert find_repo_root(nested) == repo.resolve()


def test_timed_step_and_runners(
  capsys: pytest.CaptureFixture[str], shm_dir: Path
) -> None:
  assert timed_step('ok', lambda: True) is True
  assert timed_step('bad', lambda: False) is False

  seen: list[tuple[tuple[str, ...], Path | None]] = []

  def fake_runner(cmd: Sequence[str], cwd: Path | None) -> int:
    seen.append((tuple(cmd), cwd))
    return 0 if list(cmd) == ['echo', 'hi'] else 2

  assert run_timed_cmd(
    'echo', ['echo', 'hi'], cwd=shm_dir, runner=fake_runner
  )
  assert (
    run_timed_cmd('fail', ['false'], cwd=None, runner=fake_runner) is False
  )
  assert seen == [(('echo', 'hi'), shm_dir), (('false',), None)]

  rc = run_cmd([sys.executable, '-c', 'raise SystemExit(3)'], cwd=shm_dir)
  assert rc == 3

  out_lines = capsys.readouterr().out.splitlines()
  assert len(out_lines) == 5
  assert out_lines[0].startswith('[PASS] ok (')
  assert out_lines[1].startswith('[FAIL] bad (')
  assert out_lines[2].startswith('[PASS] echo (')
  assert out_lines[3].startswith('[FAIL] fail (')
  assert out_lines[4].startswith('Running: ')


def test_git_ls_files_and_nix_files(
  shm_dir: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
  home = shm_dir / 'home'
  home.mkdir()
  repo = shm_dir / 'repo'
  env = scrub_git_environ(monkeypatch, home)
  init_git_repo(repo, env=env)
  (repo / '.gitignore').write_text('ignored.nix\n', encoding='utf-8')
  (repo / 'a.nix').write_text('{}\n', encoding='utf-8')
  (repo / 'deleted.nix').write_text('{}\n', encoding='utf-8')
  (repo / 'ignored.nix').write_text('{}\n', encoding='utf-8')
  (repo / 'sub').mkdir()
  (repo / 'sub' / 'b.nix').write_text('{}\n', encoding='utf-8')
  (repo / 'vendor' / 'pkg').mkdir(parents=True)
  (repo / 'vendor' / 'pkg' / 'flake.nix').write_text(
    '{}\n', encoding='utf-8'
  )
  (repo / 'dev-devenv' / 'node-packages').mkdir(parents=True)
  (repo / 'dev-devenv' / 'node-packages' / 'default.nix').write_text(
    '{}\n', encoding='utf-8'
  )
  (repo / 'link.nix').symlink_to('a.nix')
  (repo / 'readme.md').write_text('# Hi\n', encoding='utf-8')

  run_git(['add', 'a.nix', 'deleted.nix'], repo=repo, env=env)
  (repo / 'deleted.nix').unlink()

  inv = git_ls_files(repo)
  assert inv == [
    '.gitignore',
    'a.nix',
    'deleted.nix',
    'dev-devenv/node-packages/default.nix',
    'link.nix',
    'readme.md',
    'sub/b.nix',
    'vendor/pkg/flake.nix',
  ]
  assert nix_files(repo, inv) == ['a.nix', 'sub/b.nix']
  assert nix_files(repo) == ['a.nix', 'sub/b.nix']

  (repo / 'plain.txt').write_text('file', encoding='utf-8')
  assert nix_files(repo, ['plain.txt/missing.nix']) == []

  locked = repo / 'a.nix'
  real_lstat = Path.lstat

  def deny_lstat(self: Path) -> os.stat_result:
    if self == locked:
      raise PermissionError(13, 'denied')
    return real_lstat(self)

  monkeypatch.setattr(Path, 'lstat', deny_lstat)
  with pytest.raises(ZeroError, match=r'Failed to stat a\.nix: .*denied'):
    nix_files(repo, ['a.nix'])


def test_run_cmd_oserror_and_git_ls_files_error(
  capsys: pytest.CaptureFixture[str],
  shm_dir: Path,
  monkeypatch: pytest.MonkeyPatch,
) -> None:
  rc = run_cmd(['nonexistent-zero-binary-xyz'], cwd=shm_dir)
  assert rc == 127
  captured = capsys.readouterr()
  assert captured.err.startswith('Error: ')

  non_git = shm_dir / 'plain'
  non_git.mkdir()
  with pytest.raises(
    ZeroError, match=r'git ls-files failed: .*not a git repository'
  ):
    git_ls_files(non_git)

  def bad_utf8_run(
    cmd: Sequence[str], *, capture_output: bool, check: bool
  ) -> subprocess.CompletedProcess[bytes]:
    del capture_output, check
    return subprocess.CompletedProcess(
      args=list(cmd), returncode=0, stdout=b'\xff\xfe\x00', stderr=b''
    )

  monkeypatch.setattr('zero.lib.subprocess.run', bad_utf8_run)
  with pytest.raises(ZeroError, match='git ls-files failed'):
    git_ls_files(shm_dir)


def test_command_builders() -> None:
  assert py_fmt_cmd(check=False) == ('ruff', 'format')
  assert py_fmt_cmd(check=True) == ('ruff', 'format', '--check')
  assert nix_fmt_cmd(['a.nix'], check=False) == ('nixfmt', '--', 'a.nix')
  assert nix_fmt_cmd(['a.nix'], check=True) == (
    'nixfmt',
    '--check',
    '--',
    'a.nix',
  )
  assert py_lint_cmd() == ('ruff', 'check')
  assert py_lint_cmd(fix=True) == ('ruff', 'check', '--fix')
  assert ty_check_cmd('/py') == (
    'ty',
    'check',
    '--python',
    '/py',
    '--error-on-warning',
  )
  assert pytest_cmd('ztest') == ('pytest', '-n', 'auto', 'zero')
  assert pytest_cmd('ztest', test_count=PYTEST_PARALLEL_THRESHOLD - 1) == (
    'pytest',
    'zero',
  )
  assert pytest_cmd('ztest', test_count=PYTEST_PARALLEL_THRESHOLD) == (
    'pytest',
    '-n',
    'auto',
    'zero',
  )
  assert pytest_cmd('ztest', test_count=1, parallel=True) == (
    'pytest',
    '-n',
    'auto',
    'zero',
  )
  assert pytest_cmd(
    'ztest', test_count=PYTEST_PARALLEL_THRESHOLD, parallel=False
  ) == ('pytest', 'zero')
  assert pytest_cmd(
    'ptest',
    keyword='db',
    marker='fast',
    test_count=PYTEST_PARALLEL_THRESHOLD,
  ) == (
    'pytest',
    '-k',
    'db',
    '-m',
    'fast',
    'proj',
  )
  err = ZeroError('boom', exit_code=2)
  assert str(err) == 'boom'
  assert err.exit_code == 2


def test_count_pytest_tests(
  shm_dir: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
  assert count_pytest_tests(shm_dir, 'missing') == 0

  suite = shm_dir / 'zero'
  nested = suite / 'sub'
  nested.mkdir(parents=True)
  (suite / 'helper.py').write_text(
    'def test_ignored_non_test_file() -> None:\n  pass\n',
    encoding='utf-8',
  )
  (suite / 'a_test.py').write_text(
    'def helper() -> None:\n'
    '  def test_nested_not_top_level() -> None:\n'
    '    pass\n'
    'def test_one() -> None:\n'
    '  pass\n'
    'def test_two() -> None:\n'
    '  pass\n',
    encoding='utf-8',
  )
  (nested / 'b_test.py').write_text(
    'def test_three() -> None:\n  pass\n',
    encoding='utf-8',
  )
  assert count_pytest_tests(shm_dir, 'zero') == 3

  bad_file = nested / 'bad_test.py'
  bad_file.write_bytes(b'\xff\xfe')
  with pytest.raises(
    ZeroError, match=r'Failed to read zero/sub/bad_test\.py:'
  ):
    count_pytest_tests(shm_dir, 'zero')

  bad_file.unlink()
  target = suite / 'a_test.py'
  real_read_text = Path.read_text

  def deny_read(
    self: Path,
    encoding: str | None = None,
    errors: str | None = None,
    newline: str | None = None,
  ) -> str:
    if self == target:
      raise PermissionError(13, 'denied')
    return real_read_text(
      self, encoding=encoding, errors=errors, newline=newline
    )

  monkeypatch.setattr(Path, 'read_text', deny_read)
  with pytest.raises(
    ZeroError, match=r'Failed to read zero/a_test\.py: .*denied'
  ):
    count_pytest_tests(shm_dir, 'zero')
