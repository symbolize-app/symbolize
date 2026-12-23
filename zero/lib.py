from __future__ import annotations

import os
import re
import shlex
import stat
import subprocess
import sys
import time
import tomllib
from collections.abc import Callable, Mapping, Sequence
from dataclasses import dataclass
from pathlib import Path, PurePosixPath


@dataclass(frozen=True, slots=True)
class Workspace:
  rust_members: tuple[str, ...]
  gleam_members: tuple[str, ...]
  haskell_members: tuple[str, ...]


@dataclass(frozen=True, slots=True)
class BrowserTestSpec:
  label: str
  build_dirs: tuple[str, ...]
  run_dir: str
  module: str
  needs_esbuild_manifest: bool


Runner = Callable[[Sequence[str], Path | None], int]
Prober = Callable[[Sequence[str], Path | None], bool]
PYTEST_SUITE_DIRS: Mapping[str, str] = {'ztest': 'zero', 'ptest': 'proj'}
PYTEST_PARALLEL_THRESHOLD = 32
_TEST_DEF_RE = re.compile(r'^def test_', re.MULTILINE)
_BROWSER_BUILD_DIR_RE = re.compile(
  r'browser\.resolve_path\("((?:[^"]*/)?build/dev/javascript)"\)'
)


class ZeroError(Exception):
  def __init__(self, message: str = '', exit_code: int = 1) -> None:
    super().__init__(message)
    self.exit_code = exit_code


def _subprocess_detail(err: subprocess.CalledProcessError) -> str:
  stderr = (
    err.stderr.decode('utf-8', errors='replace').strip()
    if isinstance(err.stderr, bytes)
    else (err.stderr or '').strip()
  )
  return f'{err}: {stderr}' if stderr else str(err)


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


def probe_cmd(cmd: Sequence[str], cwd: Path | None = None) -> bool:
  if not cmd:
    raise ZeroError('Command must not be empty.')
  try:
    return subprocess.run(cmd, cwd=cwd, check=False).returncode == 0
  except OSError as err:
    raise ZeroError(f'Failed to run {cmd[0]}: {err}') from err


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


def fd_files(
  repo: Path,
  *,
  extensions: Sequence[str] = (),
  excludes: Sequence[str] = (),
) -> list[str]:
  ext_args = [arg for ext in extensions for arg in ('--extension', ext)]
  excl_args = [arg for pat in excludes for arg in ('--exclude', pat)]
  cmd = [
    'fd',
    '--hidden',
    '--type',
    'f',
    '--print0',
    '--no-ignore-parent',
    '--no-require-git',
    '--strip-cwd-prefix',
    '--exclude',
    '.git',
    *ext_args,
    *excl_args,
    '.',
  ]
  try:
    proc = subprocess.run(
      cmd,
      cwd=repo,
      capture_output=True,
      check=True,
    )
    return sorted(
      {
        rel
        for entry in proc.stdout.split(b'\x00')
        if entry and (rel := entry.decode('utf-8').removeprefix('./'))
      }
    )
  except subprocess.CalledProcessError as err:
    raise ZeroError(f'fd failed: {_subprocess_detail(err)}') from err
  except (OSError, UnicodeDecodeError) as err:
    raise ZeroError(f'fd failed: {err}') from err


def nix_files(repo: Path) -> list[str]:
  return fd_files(
    repo,
    extensions=('nix',),
    excludes=('vendor', 'dev-devenv/node-packages'),
  )


def _workspace_members(
  data: Mapping[str, object], key: str
) -> tuple[str, ...]:
  if key not in data:
    return ()
  raw = data[key]
  if not isinstance(raw, list):
    raise ZeroError(
      f'Invalid workspace.bzl {key!r}: expected list of relative paths.'
    )
  members: list[str] = []
  for item in raw:
    if not isinstance(item, str) or not item.strip():
      raise ZeroError(
        f'Invalid workspace.bzl {key!r}: '
        'expected list of non-empty strings.'
      )
    rel = PurePosixPath(item)
    if rel.is_absolute() or '..' in rel.parts:
      raise ZeroError(
        f'Invalid workspace.bzl {key!r}: '
        f'path must be relative without "..": {item!r}.'
      )
    members.append(item)
  return tuple(members)


def read_workspace(repo: Path) -> Workspace:
  path = repo / 'workspace.bzl'
  try:
    data = tomllib.loads(path.read_text(encoding='utf-8'))
  except (OSError, UnicodeDecodeError, tomllib.TOMLDecodeError) as err:
    raise ZeroError(f'Failed to read workspace.bzl: {err}') from err
  return Workspace(
    rust_members=_workspace_members(data, 'rust_members'),
    gleam_members=_workspace_members(data, 'gleam_members'),
    haskell_members=_workspace_members(data, 'haskell_members'),
  )


def buck_uquery(repo: Path, expr: str) -> list[str]:
  try:
    proc = subprocess.run(
      ['buck2', 'uquery', expr],
      cwd=repo,
      capture_output=True,
      check=True,
    )
    return sorted(
      {
        stripped
        for line in proc.stdout.decode('utf-8').splitlines()
        if (stripped := line.strip())
      }
    )
  except subprocess.CalledProcessError as err:
    detail = _subprocess_detail(err)
    raise ZeroError(f'buck2 uquery failed: {detail}') from err
  except (OSError, UnicodeDecodeError) as err:
    raise ZeroError(f'buck2 uquery failed: {err}') from err


def esbuild_manifest_targets(
  repo: Path, *, release: bool = False
) -> list[str]:
  mode = 'production' if release else 'development'
  return buck_uquery(
    repo,
    f'attrfilter(mode, "{mode}", kind("^_esbuild_manifest$", //...))',
  )


def buck_build_targets(repo: Path, *, release: bool = False) -> list[str]:
  mode = 'production' if release else 'development'
  expr = (
    'kind("^(rust_binary|haskell_binary|haskell_test)$", //...) + '
    f'attrfilter(mode, "{mode}", kind("^_esbuild_manifest$", //...))'
  )
  targets = buck_uquery(repo, expr)
  if not targets:
    raise ZeroError('No Buck2 build targets discovered.')
  return targets


def discover_browser_tests(
  repo: Path, *, workspace: Workspace | None = None
) -> list[BrowserTestSpec]:
  ws = read_workspace(repo) if workspace is None else workspace
  repo_root = repo.resolve()
  specs: list[BrowserTestSpec] = []
  for pkg in dict.fromkeys(ws.gleam_members):
    src_dir = repo / pkg / 'src'
    if not src_dir.is_dir():
      continue
    default_stem = f'{pkg.replace("-", "_")}_browser_driver_main'
    for path in sorted(src_dir.glob('*_browser_driver_main.gleam')):
      try:
        lst = path.lstat()
        if not stat.S_ISREG(lst.st_mode):
          continue
      except (FileNotFoundError, NotADirectoryError):
        continue
      except OSError as err:
        rel = path.relative_to(repo).as_posix()
        raise ZeroError(f'Failed to stat {rel}: {err}') from err
      try:
        text = path.read_text(encoding='utf-8')
      except (OSError, UnicodeDecodeError) as err:
        rel = path.relative_to(repo).as_posix()
        raise ZeroError(f'Failed to read {rel}: {err}') from err
      dirs: set[str] = set()
      for match in _BROWSER_BUILD_DIR_RE.findall(text):
        prefix = (
          ''
          if match == 'build/dev/javascript'
          else match.removesuffix('/build/dev/javascript')
        )
        resolved = (repo / pkg / prefix).resolve()
        if resolved == repo_root or not resolved.is_relative_to(repo_root):
          rel = path.relative_to(repo).as_posix()
          reason = (
            'resolves to repo root'
            if resolved == repo_root
            else 'resolves outside repo root'
          )
          raise ZeroError(f'Browser driver {rel} {reason}: {match!r}')
        dirs.add(resolved.relative_to(repo_root).as_posix())
      stem = path.stem
      label = (
        pkg
        if stem == default_stem
        else f'{pkg}:{stem.removesuffix("_browser_driver_main")}'
      )
      specs.append(
        BrowserTestSpec(
          label=label,
          build_dirs=tuple(sorted(dirs)),
          run_dir=pkg,
          module=stem,
          needs_esbuild_manifest='manifest_path()' in text,
        )
      )
  return sorted(specs, key=lambda spec: (spec.run_dir, spec.module))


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


def gen_mode() -> str:
  return os.environ.get('ZERO_GEN_MODE') or 'release'


def dprint_cmd(*, check: bool = True) -> tuple[str, ...]:
  return ('dprint', 'check' if check else 'fmt')


def buck_fmt_check_cmd(*, release: bool = False) -> tuple[str, ...]:
  mode = 'release' if release else 'debug'
  return ('buck2', 'bxl', '-m', mode, 'dev_buck//format.bxl:check')


def buck_fmt_diff_cmd(*, release: bool = False) -> tuple[str, ...]:
  mode = 'release' if release else 'debug'
  return ('buck2', 'bxl', '-m', mode, 'dev_buck//format.bxl:diff')


def apply_buck_fmt_diffs(
  repo: Path,
  *,
  release: bool = False,
  runner: Runner = run_cmd,
) -> bool:
  try:
    proc = subprocess.run(
      list(buck_fmt_diff_cmd(release=release)),
      cwd=repo,
      capture_output=True,
      check=True,
    )
    raw_paths = [
      stripped
      for line in proc.stdout.decode('utf-8').splitlines()
      if (stripped := line.strip())
    ]
  except subprocess.CalledProcessError as err:
    detail = _subprocess_detail(err)
    raise ZeroError(f'buck-fmt diff failed: {detail}') from err
  except (OSError, UnicodeDecodeError) as err:
    raise ZeroError(f'buck-fmt diff failed: {err}') from err
  seen: set[Path] = set()
  applied = 0
  for diff_path in raw_paths:
    p = repo / diff_path
    try:
      resolved = p.resolve()
    except OSError as err:
      raise ZeroError(f'Failed to resolve {diff_path}: {err}') from err
    if resolved in seen:
      continue
    seen.add(resolved)
    try:
      if not p.is_file() or p.stat().st_size == 0:
        continue
    except OSError as err:
      raise ZeroError(f'Failed to stat {diff_path}: {err}') from err
    if runner(['git', 'apply', '--', diff_path], repo) != 0:
      return False
    applied += 1
  if applied > 0:
    print(f'Applied format diffs to {applied} package(s).', flush=True)
  return True


def buck_lint_cmd(*, release: bool = False) -> tuple[str, ...]:
  mode = 'release' if release else 'debug'
  return ('buck2', 'bxl', '-m', mode, 'dev_buck//clippy.bxl:check')


def js_lint_cmd(*, fix: bool = False) -> tuple[str, ...]:
  return (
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
    *(['--fix'] if fix else []),
  )


def sql_lint_cmd(*, fix: bool = False) -> tuple[str, ...]:
  if fix:
    return ('sqlfluff', 'fix', '--nocolor', '--force', '.')
  return ('sqlfluff', 'lint', '--nocolor', '.')


def dev_gen_cmd(*args: str, mode: str | None = None) -> tuple[str, ...]:
  resolved = gen_mode() if mode is None else mode
  return (
    'buck2',
    'run',
    '-m',
    resolved,
    '//dev-gen:symbolize-dev-gen-exe',
    *(['--', *args] if args else []),
  )


def buck_build_cmd(
  targets: Sequence[str], *, release: bool = False
) -> tuple[str, ...]:
  if not targets:
    raise ZeroError('Buck2 build targets must not be empty.')
  mode = 'release' if release else 'debug'
  return ('buck2', 'build', '-m', mode, *targets)


def buck_test_cmd(
  *, release: bool = False, targets: Sequence[str] = ('//...',)
) -> tuple[str, ...]:
  mode = 'release' if release else 'debug'
  return ('buck2', 'test', '-m', mode, *targets)


def normalize_buck_target(raw: str) -> str:
  target = raw.strip()
  if not target:
    raise ZeroError('Buck2 target must not be empty.')
  if target.startswith('-'):
    raise ZeroError(
      f'Invalid Buck2 target: {raw!r}. Pass -- before target flags.'
    )
  if target.startswith(('//', 'root//', '@')):
    return target
  return f'//{target}'


def buck_run_cmd(
  target: str, args: Sequence[str] = (), *, release: bool = False
) -> tuple[str, ...]:
  mode = 'release' if release else 'debug'
  return (
    'buck2',
    'run',
    '-m',
    mode,
    normalize_buck_target(target),
    *(['--', *args] if args else []),
  )


def procfile_watchman_processes(repo: Path) -> list[str]:
  path = repo / 'Procfile'
  try:
    text = path.read_text(encoding='utf-8')
  except (OSError, UnicodeDecodeError) as err:
    raise ZeroError(f'Failed to read Procfile: {err}') from err
  names: list[str] = []
  for line in text.splitlines():
    stripped = line.strip()
    if not stripped or stripped.startswith('#'):
      continue
    name, sep, command = stripped.partition(':')
    if not sep:
      continue
    proc_name = name.strip()
    if not proc_name:
      continue
    if 'watchman' in command:
      names.append(proc_name)
  return names


def overmind_start_cmd(
  auto_restart: Sequence[str] = (),
) -> tuple[str, ...]:
  cmd = ('overmind', 'start', '--no-port')
  if auto_restart:
    return (*cmd, f'--auto-restart={",".join(auto_restart)}')
  return cmd


def buck_clean_cmd() -> tuple[str, ...]:
  return ('buck2', 'clean')


def easyrsa_pki_dir(repo: Path) -> Path:
  raw = os.environ.get('EASYRSA_PKI', '').strip()
  if raw:
    pki = Path(raw)
    return pki if pki.is_absolute() else repo / pki
  return repo / '.pki'


def easyrsa_init_cmd() -> tuple[str, ...]:
  return ('easyrsa', 'init-pki')


def easyrsa_show_ca_cmd() -> tuple[str, ...]:
  return ('easyrsa', 'show-ca')


def easyrsa_build_ca_cmd() -> tuple[str, ...]:
  return ('easyrsa', 'build-ca')


def easyrsa_verify_cert_cmd() -> tuple[str, ...]:
  return ('easyrsa', 'verify-cert', 'symbolize-gateway')


def easyrsa_build_server_cmd() -> tuple[str, ...]:
  return (
    'easyrsa',
    '--san=IP:::1',
    'build-server-full',
    'symbolize-gateway',
  )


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
