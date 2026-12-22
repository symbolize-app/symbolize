from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
from collections.abc import Iterator, Mapping, Sequence
from contextlib import contextmanager
from pathlib import Path

import pytest

_SHM_DIR = Path('/dev/shm')
_GIT_TEST_NAME = 'Test'
_GIT_TEST_EMAIL = 'test@example.com'


def ram_temp_base() -> Path:
  if _SHM_DIR.is_dir() and os.access(_SHM_DIR, os.W_OK | os.X_OK):
    return _SHM_DIR
  return Path(tempfile.gettempdir())


@contextmanager
def ram_tempdir(prefix: str = 'zero-test-') -> Iterator[Path]:
  root = Path(tempfile.mkdtemp(prefix=prefix, dir=ram_temp_base()))
  try:
    yield root
  finally:
    if root.exists():
      shutil.rmtree(root)


def clean_git_env(home: Path | None = None) -> dict[str, str]:
  env = {
    key: value
    for key, value in os.environ.items()
    if not key.startswith('GIT_')
    and key not in {'HOME', 'XDG_CONFIG_HOME'}
  }
  if home is not None:
    env['HOME'] = str(home)
    env['XDG_CONFIG_HOME'] = str(home / '.config')
  env['GIT_CONFIG_GLOBAL'] = os.devnull
  env['GIT_CONFIG_NOSYSTEM'] = '1'
  env['GIT_AUTHOR_NAME'] = _GIT_TEST_NAME
  env['GIT_AUTHOR_EMAIL'] = _GIT_TEST_EMAIL
  env['GIT_COMMITTER_NAME'] = _GIT_TEST_NAME
  env['GIT_COMMITTER_EMAIL'] = _GIT_TEST_EMAIL
  return env


def scrub_git_environ(
  monkeypatch: pytest.MonkeyPatch, home: Path | None = None
) -> dict[str, str]:
  env = clean_git_env(home)
  for key in list(os.environ):
    if key.startswith('GIT_') or key in {'HOME', 'XDG_CONFIG_HOME'}:
      monkeypatch.delenv(key, raising=False)
  for key, value in env.items():
    if key.startswith('GIT_') or key in {'HOME', 'XDG_CONFIG_HOME'}:
      monkeypatch.setenv(key, value)
  return env


def run_git(
  args: Sequence[str],
  *,
  repo: Path | None = None,
  env: Mapping[str, str] | None = None,
  capture_output: bool = False,
) -> subprocess.CompletedProcess[str]:
  cmd = ['git', *(['-C', str(repo)] if repo is not None else []), *args]
  git_env = clean_git_env() if env is None else env
  return subprocess.run(
    cmd,
    env=git_env,
    capture_output=capture_output,
    text=True,
    check=True,
  )


def init_git_repo(
  repo: Path,
  *,
  env: Mapping[str, str] | None = None,
) -> None:
  repo.mkdir(parents=True, exist_ok=True)
  git_env = clean_git_env() if env is None else env
  run_git(['init', '-q', str(repo)], env=git_env)
  run_git(['config', 'user.name', _GIT_TEST_NAME], repo=repo, env=git_env)
  run_git(
    ['config', 'user.email', _GIT_TEST_EMAIL], repo=repo, env=git_env
  )
  run_git(['config', 'commit.gpgsign', 'false'], repo=repo, env=git_env)
