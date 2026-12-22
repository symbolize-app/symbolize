from __future__ import annotations

import re
import shlex
import stat
import subprocess
import sys
import time
from collections.abc import Callable, Mapping, Sequence
from pathlib import Path

Runner = Callable[[Sequence[str], Path | None], int]
PYTEST_SUITE_DIRS: Mapping[str, str] = {'ztest': 'zero', 'ptest': 'proj'}
PYTEST_PARALLEL_THRESHOLD = 32
_NIX_EXCLUDED_PREFIXES: tuple[str, ...] = (
  'vendor/',
  'dev-devenv/node-packages/',
)
_TEST_DEF_RE = re.compile(r'^def test_', re.MULTILINE)


class ZeroError(Exception):
  def __init__(self, message: str = '', exit_code: int = 1) -> None:
    super().__init__(message)
    self.exit_code = exit_code


def find_repo_root(start: Path | None = None) -> Path:
  base = (Path.cwd() if start is None else start).resolve()
  for candidate in (base, *base.parents):
    if (candidate / 'zero' / '__main__.py').is_file():
      return candidate
  raise ZeroError('zero/__main__.py not found in parent directories.')


def run_cmd(cmd: Sequence[str], cwd: Path | None = None) -> int:
  print(f'Running: {shlex.join(cmd)}', flush=True)
  try:
    return subprocess.run(cmd, cwd=cwd, check=False).returncode
  except OSError as err:
    print(f'Error: {err}', file=sys.stderr, flush=True)
    return 127


def timed_step(label: str, action: Callable[[], bool]) -> bool:
  start = time.perf_counter()
  ok = action()
  elapsed = time.perf_counter() - start
  status = 'PASS' if ok else 'FAIL'
  print(f'[{status}] {label} ({elapsed:.2f}s)', flush=True)
  return ok


def run_timed_cmd(
  label: str,
  cmd: Sequence[str],
  *,
  cwd: Path | None = None,
  runner: Runner = run_cmd,
) -> bool:
  return timed_step(label, lambda: runner(cmd, cwd) == 0)


def git_ls_files(repo: Path) -> list[str]:
  try:
    proc = subprocess.run(
      [
        'git',
        '-C',
        str(repo),
        'ls-files',
        '-z',
        '--cached',
        '--others',
        '--exclude-standard',
      ],
      capture_output=True,
      check=True,
    )
    return sorted(
      {
        entry.decode('utf-8')
        for entry in proc.stdout.split(b'\x00')
        if entry
      }
    )
  except subprocess.CalledProcessError as err:
    stderr = (
      err.stderr.decode('utf-8', errors='replace').strip()
      if isinstance(err.stderr, bytes)
      else (err.stderr or '').strip()
    )
    detail = f'{err}: {stderr}' if stderr else str(err)
    raise ZeroError(f'git ls-files failed: {detail}') from err
  except (OSError, UnicodeDecodeError) as err:
    raise ZeroError(f'git ls-files failed: {err}') from err


def nix_files(
  repo: Path, inventory: Sequence[str] | None = None
) -> list[str]:
  paths = git_ls_files(repo) if inventory is None else inventory
  kept: list[str] = []
  for rel in paths:
    if not rel.endswith('.nix') or rel.startswith(_NIX_EXCLUDED_PREFIXES):
      continue
    p = repo / rel
    try:
      lst = p.lstat()
      if stat.S_ISLNK(lst.st_mode):
        continue
      is_regular = stat.S_ISREG(lst.st_mode)
    except (FileNotFoundError, NotADirectoryError):
      continue
    except OSError as err:
      raise ZeroError(f'Failed to stat {rel}: {err}') from err
    if is_regular:
      kept.append(rel)
  return kept


def py_fmt_cmd(*, check: bool = True) -> tuple[str, ...]:
  return ('ruff', 'format', *(['--check'] if check else []))


def nix_fmt_cmd(
  nix_paths: Sequence[str], *, check: bool = True
) -> tuple[str, ...]:
  return ('nixfmt', *(['--check'] if check else []), '--', *nix_paths)


def py_lint_cmd(*, fix: bool = False) -> tuple[str, ...]:
  return ('ruff', 'check', *(['--fix'] if fix else []))


def ty_check_cmd(python_prefix: str | None = None) -> tuple[str, ...]:
  prefix = sys.prefix if python_prefix is None else python_prefix
  return ('ty', 'check', '--python', prefix, '--error-on-warning')


def count_pytest_tests(repo: Path, suite_dir: str) -> int:
  root = repo / suite_dir
  if not root.is_dir():
    return 0
  count = 0
  for path in sorted(root.rglob('*_test.py')):
    if not path.is_file():
      continue
    try:
      text = path.read_text(encoding='utf-8')
    except (OSError, UnicodeDecodeError) as err:
      rel = path.relative_to(repo).as_posix()
      raise ZeroError(f'Failed to read {rel}: {err}') from err
    count += len(_TEST_DEF_RE.findall(text))
  return count


def pytest_cmd(
  suite: str,
  *,
  keyword: str | None = None,
  marker: str | None = None,
  targets: Sequence[str] = (),
  parallel: bool | None = None,
  test_count: int | None = None,
) -> tuple[str, ...]:
  suite_dir = PYTEST_SUITE_DIRS[suite]
  filtered = bool(keyword or marker or targets)
  if parallel is not None:
    use_parallel = parallel
  elif filtered:
    use_parallel = False
  elif test_count is not None:
    use_parallel = test_count >= PYTEST_PARALLEL_THRESHOLD
  else:
    use_parallel = True
  return (
    'pytest',
    *(['-n', 'auto'] if use_parallel else []),
    *(['-k', keyword] if keyword else []),
    *(['-m', marker] if marker else []),
    *(targets or (suite_dir,)),
  )
