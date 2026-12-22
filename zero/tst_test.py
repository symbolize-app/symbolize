from __future__ import annotations

import os
import tempfile
from pathlib import Path

import pytest

from zero.tst import (
  clean_git_env,
  init_git_repo,
  ram_temp_base,
  ram_tempdir,
  run_git,
  scrub_git_environ,
)


def test_ram_temp_base_falls_back_when_shm_unusable(
  monkeypatch: pytest.MonkeyPatch,
) -> None:
  expected_fallback = Path(tempfile.gettempdir())
  real_is_dir = Path.is_dir
  real_access = os.access

  def fake_not_dir(self: Path) -> bool:
    if self == Path('/dev/shm'):
      return False
    return real_is_dir(self)

  monkeypatch.setattr(Path, 'is_dir', fake_not_dir)
  assert ram_temp_base() == expected_fallback

  monkeypatch.setattr(Path, 'is_dir', real_is_dir)

  def fake_no_write(
    path: int | str | bytes | os.PathLike[str], mode: int
  ) -> bool:
    if path == Path('/dev/shm'):
      return False
    return real_access(path, mode)

  monkeypatch.setattr(os, 'access', fake_no_write)
  assert ram_temp_base() == expected_fallback


def test_ram_tempdir_creates_and_cleans_up() -> None:
  with ram_tempdir(prefix='zero-tst-check-') as root:
    assert root.is_dir()
    assert root.parent == ram_temp_base()
    (root / 'item.txt').write_text('ok', encoding='utf-8')
  assert not root.exists()


def test_git_env_scrubs_host_config_and_allows_commit(
  monkeypatch: pytest.MonkeyPatch,
) -> None:
  with ram_tempdir(prefix='zero-tst-git-') as root:
    hostile = root / 'hostile.gitconfig'
    hostile.write_text(
      '[commit]\n'
      '  gpgsign = true\n'
      '[gpg]\n'
      '  program = /nonexistent/gpg\n'
      '[core]\n'
      '  excludesFile = /nonexistent/excludes\n',
      encoding='utf-8',
    )
    monkeypatch.setenv('GIT_CONFIG_GLOBAL', str(hostile))
    monkeypatch.setenv('GIT_CONFIG_NOSYSTEM', '0')
    monkeypatch.setenv('GIT_CUSTOM_FLAG', 'leak')

    home = root / 'home'
    home.mkdir()
    env = clean_git_env(home)
    assert 'GIT_CUSTOM_FLAG' not in env
    assert env['HOME'] == str(home)
    assert env['XDG_CONFIG_HOME'] == str(home / '.config')
    assert env['GIT_CONFIG_GLOBAL'] == os.devnull
    assert env['GIT_CONFIG_NOSYSTEM'] == '1'
    assert env['GIT_AUTHOR_NAME'] == 'Test'
    assert env['GIT_AUTHOR_EMAIL'] == 'test@example.com'
    assert env['GIT_COMMITTER_NAME'] == 'Test'
    assert env['GIT_COMMITTER_EMAIL'] == 'test@example.com'

    scrub_git_environ(monkeypatch, home)
    assert 'GIT_CUSTOM_FLAG' not in os.environ
    assert os.environ['GIT_CONFIG_GLOBAL'] == os.devnull
    assert os.environ['GIT_CONFIG_NOSYSTEM'] == '1'

    repo = root / 'repo'
    init_git_repo(repo)
    run_git(['commit', '--allow-empty', '-q', '-m', 'feat: ok'], repo=repo)
    subject = run_git(
      ['log', '-1', '--format=%s'], repo=repo, capture_output=True
    ).stdout.strip()
    assert subject == 'feat: ok'
