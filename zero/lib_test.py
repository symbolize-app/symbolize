from __future__ import annotations

import subprocess
import sys
from collections.abc import Iterator, Sequence
from pathlib import Path

import pytest

from zero.lib import (
  PYTEST_PARALLEL_THRESHOLD,
  BrowserTestSpec,
  Workspace,
  ZeroError,
  apply_buck_fmt_diffs,
  buck_build_cmd,
  buck_build_targets,
  buck_clean_cmd,
  buck_fmt_check_cmd,
  buck_fmt_diff_cmd,
  buck_lint_cmd,
  buck_run_cmd,
  buck_test_cmd,
  buck_uquery,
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
  fd_files,
  find_repo_root,
  gen_mode,
  js_lint_cmd,
  nix_files,
  nix_fmt_cmd,
  normalize_buck_target,
  overmind_start_cmd,
  probe_cmd,
  procfile_watchman_processes,
  py_fmt_cmd,
  py_lint_cmd,
  pytest_cmd,
  read_workspace,
  run_cmd,
  run_timed_cmd,
  sql_lint_cmd,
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


def test_fd_files_and_nix_files(
  shm_dir: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
  home = shm_dir / 'home'
  home.mkdir()
  scrub_git_environ(monkeypatch, home)
  (shm_dir / '.gitignore').write_text('a.nix\n', encoding='utf-8')
  repo = shm_dir / 'plain-repo'
  repo.mkdir()
  (repo / '.git').mkdir()
  (repo / '.git' / 'config').write_text('[core]\n', encoding='utf-8')
  (repo / '.gitignore').write_text('ignored.nix\n', encoding='utf-8')
  (repo / '.env').write_text('A=1\n', encoding='utf-8')
  (repo / 'a.nix').write_text('{}\n', encoding='utf-8')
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

  assert fd_files(repo) == [
    '.env',
    '.gitignore',
    'a.nix',
    'dev-devenv/node-packages/default.nix',
    'readme.md',
    'sub/b.nix',
    'vendor/pkg/flake.nix',
  ]
  assert fd_files(
    repo,
    extensions=('nix',),
    excludes=('vendor',),
  ) == [
    'a.nix',
    'dev-devenv/node-packages/default.nix',
    'sub/b.nix',
  ]
  assert nix_files(repo) == ['a.nix', 'sub/b.nix']


def test_run_cmd_and_fd_files_errors(
  capsys: pytest.CaptureFixture[str],
  shm_dir: Path,
  monkeypatch: pytest.MonkeyPatch,
) -> None:
  rc = run_cmd(['nonexistent-zero-binary-xyz'], cwd=shm_dir)
  assert rc == 127
  assert capsys.readouterr().err.startswith('Error: ')

  with pytest.raises(ZeroError, match='fd failed:'):
    fd_files(shm_dir / 'missing-dir')

  def fail_proc(
    cmd: Sequence[str],
    *,
    cwd: Path | None,
    capture_output: bool,
    check: bool,
  ) -> subprocess.CompletedProcess[bytes]:
    del cwd, capture_output, check
    raise subprocess.CalledProcessError(
      2, list(cmd), stderr=b'bad pattern\n'
    )

  monkeypatch.setattr('zero.lib.subprocess.run', fail_proc)
  with pytest.raises(ZeroError, match=r'fd failed: .*bad pattern'):
    fd_files(shm_dir)

  def bad_utf8(
    cmd: Sequence[str],
    *,
    cwd: Path | None,
    capture_output: bool,
    check: bool,
  ) -> subprocess.CompletedProcess[bytes]:
    del cwd, capture_output, check
    return subprocess.CompletedProcess(
      args=list(cmd), returncode=0, stdout=b'\xff\xfe\x00', stderr=b''
    )

  monkeypatch.setattr('zero.lib.subprocess.run', bad_utf8)
  with pytest.raises(ZeroError, match='fd failed:'):
    fd_files(shm_dir)

  def raise_oserror(
    cmd: Sequence[str],
    *,
    cwd: Path | None,
    capture_output: bool,
    check: bool,
  ) -> subprocess.CompletedProcess[bytes]:
    del cmd, cwd, capture_output, check
    raise FileNotFoundError(2, 'fd not found')

  monkeypatch.setattr('zero.lib.subprocess.run', raise_oserror)
  with pytest.raises(ZeroError, match=r'fd failed: .*fd not found'):
    fd_files(shm_dir)


def test_probe_cmd(shm_dir: Path) -> None:
  with pytest.raises(ZeroError, match='Command must not be empty'):
    probe_cmd([], shm_dir)
  assert probe_cmd([sys.executable, '-c', 'raise SystemExit(0)'], shm_dir)
  assert (
    probe_cmd([sys.executable, '-c', 'raise SystemExit(1)'], shm_dir)
    is False
  )
  with pytest.raises(ZeroError, match='Failed to run'):
    probe_cmd(['nonexistent-zero-probe-xyz'], shm_dir)


def test_read_workspace(shm_dir: Path) -> None:
  ws_path = shm_dir / 'workspace.bzl'
  with pytest.raises(ZeroError, match=r'Failed to read workspace\.bzl:'):
    read_workspace(shm_dir)

  ws_path.write_text(
    'rust_members = ["dev-sim"]\n'
    'gleam_members = ["lib-error", "dev-esbuild"]\n'
    'haskell_members = ["dev-gen"]\n',
    encoding='utf-8',
  )
  assert read_workspace(shm_dir) == Workspace(
    rust_members=('dev-sim',),
    gleam_members=('lib-error', 'dev-esbuild'),
    haskell_members=('dev-gen',),
  )

  ws_path.write_text('gleam_members = ["lib-a"]\n', encoding='utf-8')
  assert read_workspace(shm_dir) == Workspace(
    rust_members=(),
    gleam_members=('lib-a',),
    haskell_members=(),
  )

  ws_path.write_text('not = [valid\n', encoding='utf-8')
  with pytest.raises(ZeroError, match=r'Failed to read workspace\.bzl:'):
    read_workspace(shm_dir)

  for bad in (
    'rust_members = "dev-sim"\n',
    'gleam_members = [""]\n',
    'gleam_members = ["   "]\n',
    'gleam_members = ["/abs"]\n',
    'gleam_members = ["../escape"]\n',
    'gleam_members = ["a/../b"]\n',
    'haskell_members = [1]\n',
  ):
    ws_path.write_text(bad, encoding='utf-8')
    with pytest.raises(ZeroError, match=r'Invalid workspace\.bzl'):
      read_workspace(shm_dir)


def test_buck_uquery_and_target_discovery(
  shm_dir: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
  seen: list[list[str]] = []

  def fake_run(
    cmd: Sequence[str],
    *,
    cwd: Path | None,
    capture_output: bool,
    check: bool,
  ) -> subprocess.CompletedProcess[bytes]:
    assert cwd == shm_dir
    assert capture_output is True
    assert check is True
    seen.append(list(cmd))
    return subprocess.CompletedProcess(
      args=list(cmd),
      returncode=0,
      stdout=b'root//b\n\nroot//a\nroot//b\n',
      stderr=b'',
    )

  monkeypatch.setattr('zero.lib.subprocess.run', fake_run)
  assert buck_uquery(shm_dir, '//...') == ['root//a', 'root//b']
  assert esbuild_manifest_targets(shm_dir, release=False) == [
    'root//a',
    'root//b',
  ]
  assert esbuild_manifest_targets(shm_dir, release=True) == [
    'root//a',
    'root//b',
  ]
  assert buck_build_targets(shm_dir, release=False) == [
    'root//a',
    'root//b',
  ]
  assert buck_build_targets(shm_dir, release=True) == [
    'root//a',
    'root//b',
  ]
  assert seen == [
    ['buck2', 'uquery', '//...'],
    [
      'buck2',
      'uquery',
      'attrfilter(mode, "development", '
      'kind("^_esbuild_manifest$", //...))',
    ],
    [
      'buck2',
      'uquery',
      'attrfilter(mode, "production", kind("^_esbuild_manifest$", //...))',
    ],
    [
      'buck2',
      'uquery',
      'kind("^(rust_binary|haskell_binary|haskell_test)$", //...) + '
      'attrfilter(mode, "development", '
      'kind("^_esbuild_manifest$", //...))',
    ],
    [
      'buck2',
      'uquery',
      'kind("^(rust_binary|haskell_binary|haskell_test)$", //...) + '
      'attrfilter(mode, "production", kind("^_esbuild_manifest$", //...))',
    ],
  ]

  def empty_run(
    cmd: Sequence[str],
    *,
    cwd: Path | None,
    capture_output: bool,
    check: bool,
  ) -> subprocess.CompletedProcess[bytes]:
    del cwd, capture_output, check
    return subprocess.CompletedProcess(
      args=list(cmd), returncode=0, stdout=b'\n', stderr=b''
    )

  monkeypatch.setattr('zero.lib.subprocess.run', empty_run)
  with pytest.raises(ZeroError, match='No Buck2 build targets discovered'):
    buck_build_targets(shm_dir)

  def fail_run(
    cmd: Sequence[str],
    *,
    cwd: Path | None,
    capture_output: bool,
    check: bool,
  ) -> subprocess.CompletedProcess[bytes]:
    del cwd, capture_output, check
    raise subprocess.CalledProcessError(
      1, list(cmd), stderr=b'query syntax error\n'
    )

  monkeypatch.setattr('zero.lib.subprocess.run', fail_run)
  with pytest.raises(
    ZeroError, match=r'buck2 uquery failed: .*query syntax error'
  ):
    buck_uquery(shm_dir, 'bad(')

  def raise_oserror(
    cmd: Sequence[str],
    *,
    cwd: Path | None,
    capture_output: bool,
    check: bool,
  ) -> subprocess.CompletedProcess[bytes]:
    del cmd, cwd, capture_output, check
    raise FileNotFoundError(2, 'buck2 not found')

  monkeypatch.setattr('zero.lib.subprocess.run', raise_oserror)
  with pytest.raises(
    ZeroError, match=r'buck2 uquery failed: .*buck2 not found'
  ):
    buck_uquery(shm_dir, '//...')

  def bad_utf8(
    cmd: Sequence[str],
    *,
    cwd: Path | None,
    capture_output: bool,
    check: bool,
  ) -> subprocess.CompletedProcess[bytes]:
    del cwd, capture_output, check
    return subprocess.CompletedProcess(
      args=list(cmd), returncode=0, stdout=b'\xff\xfe', stderr=b''
    )

  monkeypatch.setattr('zero.lib.subprocess.run', bad_utf8)
  with pytest.raises(ZeroError, match='buck2 uquery failed:'):
    buck_uquery(shm_dir, '//...')


def test_discover_browser_tests(shm_dir: Path) -> None:
  repo = shm_dir / 'repo'
  repo.mkdir()
  (repo / 'workspace.bzl').write_text(
    'gleam_members = [\n'
    '  "dev-browser-test",\n'
    '  "dev-esbuild",\n'
    '  "lib-error",\n'
    '  "lib-error",\n'
    '  "lib-empty",\n'
    ']\n',
    encoding='utf-8',
  )
  (repo / 'lib-error' / 'src').mkdir(parents=True)
  (
    repo / 'lib-error' / 'src' / 'lib_error_browser_driver_main.gleam'
  ).write_text(
    'let r = browser.resolve_path("build/dev/javascript")\n'
    'let s = browser.resolve_path("foo_build/dev/javascript")\n',
    encoding='utf-8',
  )
  (repo / 'dev-browser-test' / 'src').mkdir(parents=True)
  (
    repo
    / 'dev-browser-test'
    / 'src'
    / 'lib_random_browser_driver_main.gleam'
  ).write_text(
    'let a = browser.resolve_path("../lib-random/build/dev/javascript")\n'
    'let b = browser.resolve_path("../lib-random/build/dev/javascript")\n',
    encoding='utf-8',
  )
  (repo / 'dev-esbuild' / 'src').mkdir(parents=True)
  (
    repo
    / 'dev-esbuild'
    / 'src'
    / 'dev_esbuild_sw_browser_driver_main.gleam'
  ).write_text(
    'let db = db.open_readonly(node.manifest_path())\n',
    encoding='utf-8',
  )
  (
    repo
    / 'dev-esbuild'
    / 'src'
    / 'dev_esbuild_linked_browser_driver_main.gleam'
  ).symlink_to(
    repo
    / 'dev-esbuild'
    / 'src'
    / 'dev_esbuild_sw_browser_driver_main.gleam'
  )

  specs = discover_browser_tests(repo)
  assert specs == [
    BrowserTestSpec(
      label='dev-browser-test:lib_random',
      build_dirs=('lib-random',),
      run_dir='dev-browser-test',
      module='lib_random_browser_driver_main',
      needs_esbuild_manifest=False,
    ),
    BrowserTestSpec(
      label='dev-esbuild:dev_esbuild_sw',
      build_dirs=(),
      run_dir='dev-esbuild',
      module='dev_esbuild_sw_browser_driver_main',
      needs_esbuild_manifest=True,
    ),
    BrowserTestSpec(
      label='lib-error',
      build_dirs=('lib-error',),
      run_dir='lib-error',
      module='lib_error_browser_driver_main',
      needs_esbuild_manifest=False,
    ),
  ]

  bad = repo / 'lib-error' / 'src' / 'escape_browser_driver_main.gleam'
  bad.write_text(
    'let r = browser.resolve_path("../../outside/build/dev/javascript")\n',
    encoding='utf-8',
  )
  with pytest.raises(ZeroError, match='resolves outside repo root'):
    discover_browser_tests(repo)

  bad.write_text(
    'let r = browser.resolve_path("../build/dev/javascript")\n',
    encoding='utf-8',
  )
  with pytest.raises(ZeroError, match='resolves to repo root'):
    discover_browser_tests(repo)

  bad.write_bytes(b'\xff\xfe')
  with pytest.raises(
    ZeroError,
    match=(
      r'Failed to read '
      r'lib-error/src/escape_browser_driver_main\.gleam:'
    ),
  ):
    discover_browser_tests(repo)


def test_apply_buck_fmt_diffs(
  shm_dir: Path,
  monkeypatch: pytest.MonkeyPatch,
  capsys: pytest.CaptureFixture[str],
) -> None:
  home = shm_dir / 'home'
  home.mkdir()
  repo = shm_dir / 'repo'
  env = scrub_git_environ(monkeypatch, home)
  init_git_repo(repo, env=env)
  target = repo / 'hello.txt'
  target.write_text('hello\n', encoding='utf-8')
  run_git(['add', 'hello.txt'], repo=repo, env=env)
  run_git(['commit', '-q', '-m', 'init'], repo=repo, env=env)

  diff_rel = 'fix.diff'
  diff_abs = repo / diff_rel
  diff_abs.write_text(
    'diff --git a/hello.txt b/hello.txt\n'
    '--- a/hello.txt\n'
    '+++ b/hello.txt\n'
    '@@ -1 +1 @@\n'
    '-hello\n'
    '+world\n',
    encoding='utf-8',
  )
  empty_diff = repo / 'empty.diff'
  empty_diff.write_text('', encoding='utf-8')
  dir_diff = repo / 'dir.diff'
  dir_diff.mkdir()
  missing_diff = repo / 'missing.diff'

  real_run = subprocess.run
  stdout_lines = '\n'.join(
    [
      diff_rel,
      str(diff_abs),
      str(empty_diff),
      str(dir_diff),
      str(missing_diff),
    ]
  )

  diff_cmds: list[list[str]] = []

  def fake_run(
    cmd: Sequence[str],
    *,
    cwd: Path | None = None,
    capture_output: bool = False,
    check: bool = False,
  ) -> subprocess.CompletedProcess[bytes]:
    if list(cmd) in (
      list(buck_fmt_diff_cmd()),
      list(buck_fmt_diff_cmd(release=True)),
    ):
      diff_cmds.append(list(cmd))
      assert cwd == repo
      assert capture_output is True
      assert check is True
      return subprocess.CompletedProcess(
        args=list(cmd),
        returncode=0,
        stdout=stdout_lines.encode('utf-8'),
        stderr=b'',
      )
    return real_run(
      cmd, cwd=cwd, capture_output=capture_output, check=check
    )

  monkeypatch.setattr('zero.lib.subprocess.run', fake_run)
  assert apply_buck_fmt_diffs(repo) is True
  assert target.read_text(encoding='utf-8') == 'world\n'
  assert 'Applied format diffs to 1 package(s).' in capsys.readouterr().out

  seen_cmds: list[tuple[list[str], Path | None]] = []

  def rec_runner(cmd: Sequence[str], cwd: Path | None) -> int:
    seen_cmds.append((list(cmd), cwd))
    return 0

  assert apply_buck_fmt_diffs(repo, runner=rec_runner) is True
  assert (
    apply_buck_fmt_diffs(repo, release=True, runner=rec_runner) is True
  )
  assert seen_cmds == [
    (['git', 'apply', '--', diff_rel], repo),
    (['git', 'apply', '--', diff_rel], repo),
  ]
  assert diff_cmds == [
    list(buck_fmt_diff_cmd(release=False)),
    list(buck_fmt_diff_cmd(release=False)),
    list(buck_fmt_diff_cmd(release=True)),
  ]

  target.write_text('hello\n', encoding='utf-8')
  assert apply_buck_fmt_diffs(repo, runner=lambda _c, _w: 1) is False

  def fail_bxl(
    cmd: Sequence[str],
    *,
    cwd: Path | None = None,
    capture_output: bool = False,
    check: bool = False,
  ) -> subprocess.CompletedProcess[bytes]:
    del cwd, capture_output, check
    raise subprocess.CalledProcessError(
      1, list(cmd), stderr=b'bxl failed\n'
    )

  monkeypatch.setattr('zero.lib.subprocess.run', fail_bxl)
  with pytest.raises(ZeroError, match=r'buck-fmt diff failed: .*bxl fail'):
    apply_buck_fmt_diffs(repo)


def test_procfile_watchman_processes_and_easyrsa_pki_dir(
  shm_dir: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
  with pytest.raises(ZeroError, match='Failed to read Procfile:'):
    procfile_watchman_processes(shm_dir)

  (shm_dir / 'Procfile').write_text(
    '# comment: watchman\n'
    '\n'
    'malformed line without colon\n'
    'watchman__server: watchman --foreground\n'
    'docs: python3 -m http.server\n'
    'rust__build: buck2 run //dev-watchman-client -- --mode rust\n'
    'client__run: //dev-watchman-client --target //svc\n',
    encoding='utf-8',
  )
  assert procfile_watchman_processes(shm_dir) == [
    'watchman__server',
    'rust__build',
    'client__run',
  ]

  monkeypatch.delenv('EASYRSA_PKI', raising=False)
  assert easyrsa_pki_dir(shm_dir) == shm_dir / '.pki'
  monkeypatch.setenv('EASYRSA_PKI', '')
  assert easyrsa_pki_dir(shm_dir) == shm_dir / '.pki'
  monkeypatch.setenv('EASYRSA_PKI', '   ')
  assert easyrsa_pki_dir(shm_dir) == shm_dir / '.pki'
  monkeypatch.setenv('EASYRSA_PKI', 'custom/pki')
  assert easyrsa_pki_dir(shm_dir) == shm_dir / 'custom/pki'
  abs_pki = shm_dir / 'abs-pki'
  monkeypatch.setenv('EASYRSA_PKI', str(abs_pki))
  assert easyrsa_pki_dir(shm_dir) == abs_pki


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


def test_workflow_command_builders(
  monkeypatch: pytest.MonkeyPatch,
) -> None:
  monkeypatch.delenv('ZERO_GEN_MODE', raising=False)
  assert gen_mode() == 'release'
  monkeypatch.setenv('ZERO_GEN_MODE', '')
  assert gen_mode() == 'release'
  monkeypatch.setenv('ZERO_GEN_MODE', 'debug')
  assert gen_mode() == 'debug'

  assert dprint_cmd() == ('dprint', 'check')
  assert dprint_cmd(check=False) == ('dprint', 'fmt')
  assert buck_fmt_check_cmd() == (
    'buck2',
    'bxl',
    '-m',
    'debug',
    'dev_buck//format.bxl:check',
  )
  assert buck_fmt_check_cmd(release=True) == (
    'buck2',
    'bxl',
    '-m',
    'release',
    'dev_buck//format.bxl:check',
  )
  assert buck_fmt_diff_cmd() == (
    'buck2',
    'bxl',
    '-m',
    'debug',
    'dev_buck//format.bxl:diff',
  )
  assert buck_fmt_diff_cmd(release=True) == (
    'buck2',
    'bxl',
    '-m',
    'release',
    'dev_buck//format.bxl:diff',
  )
  assert buck_lint_cmd() == (
    'buck2',
    'bxl',
    '-m',
    'debug',
    'dev_buck//clippy.bxl:check',
  )
  assert buck_lint_cmd(release=True) == (
    'buck2',
    'bxl',
    '-m',
    'release',
    'dev_buck//clippy.bxl:check',
  )
  assert js_lint_cmd() == (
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
  )
  assert js_lint_cmd(fix=True) == (*js_lint_cmd(), '--fix')
  assert sql_lint_cmd() == ('sqlfluff', 'lint', '--nocolor', '.')
  assert sql_lint_cmd(fix=True) == (
    'sqlfluff',
    'fix',
    '--nocolor',
    '--force',
    '.',
  )

  assert dev_gen_cmd() == (
    'buck2',
    'run',
    '-m',
    'debug',
    '//dev-gen:symbolize-dev-gen-exe',
  )
  monkeypatch.delenv('ZERO_GEN_MODE', raising=False)
  assert dev_gen_cmd('--check') == (
    'buck2',
    'run',
    '-m',
    'release',
    '//dev-gen:symbolize-dev-gen-exe',
    '--',
    '--check',
  )
  assert dev_gen_cmd('--check-vendor', mode='debug') == (
    'buck2',
    'run',
    '-m',
    'debug',
    '//dev-gen:symbolize-dev-gen-exe',
    '--',
    '--check-vendor',
  )

  with pytest.raises(ZeroError, match='must not be empty'):
    buck_build_cmd(())
  assert buck_build_cmd(('root//dev-sim:sim',)) == (
    'buck2',
    'build',
    '-m',
    'debug',
    'root//dev-sim:sim',
  )
  assert buck_build_cmd(('root//dev-sim:sim',), release=True) == (
    'buck2',
    'build',
    '-m',
    'release',
    'root//dev-sim:sim',
  )
  assert buck_test_cmd() == ('buck2', 'test', '-m', 'debug', '//...')
  assert buck_test_cmd(release=True, targets=('//dev-gen:test',)) == (
    'buck2',
    'test',
    '-m',
    'release',
    '//dev-gen:test',
  )

  assert normalize_buck_target('dev-sim') == '//dev-sim'
  assert normalize_buck_target('  //dev-sim  ') == '//dev-sim'
  assert normalize_buck_target('root//dev-sim') == 'root//dev-sim'
  assert normalize_buck_target('@repo//pkg:tgt') == '@repo//pkg:tgt'
  for bad in ('', '   '):
    with pytest.raises(ZeroError, match='must not be empty'):
      normalize_buck_target(bad)
  for flag in ('--relase', ' -m', '--release'):
    with pytest.raises(
      ZeroError,
      match=r'Invalid Buck2 target: .*Pass -- before target flags\.',
    ):
      normalize_buck_target(flag)

  assert buck_run_cmd('dev-sim') == (
    'buck2',
    'run',
    '-m',
    'debug',
    '//dev-sim',
  )
  assert buck_run_cmd(
    'svc-gateway-host-run',
    ('--port', '8080'),
    release=True,
  ) == (
    'buck2',
    'run',
    '-m',
    'release',
    '//svc-gateway-host-run',
    '--',
    '--port',
    '8080',
  )
  assert overmind_start_cmd() == ('overmind', 'start', '--no-port')
  assert overmind_start_cmd(('watchman__server', 'rust__build')) == (
    'overmind',
    'start',
    '--no-port',
    '--auto-restart=watchman__server,rust__build',
  )
  assert buck_clean_cmd() == ('buck2', 'clean')
  assert easyrsa_init_cmd() == ('easyrsa', 'init-pki')
  assert easyrsa_show_ca_cmd() == ('easyrsa', 'show-ca')
  assert easyrsa_build_ca_cmd() == ('easyrsa', 'build-ca')
  assert easyrsa_verify_cert_cmd() == (
    'easyrsa',
    'verify-cert',
    'symbolize-gateway',
  )
  assert easyrsa_build_server_cmd() == (
    'easyrsa',
    '--san=IP:::1',
    'build-server-full',
    'symbolize-gateway',
  )
