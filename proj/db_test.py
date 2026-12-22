from __future__ import annotations

import shutil
import sqlite3
from collections.abc import Iterator
from pathlib import Path

import pytest

import proj.db as db_mod
from proj.db import (
  DEFAULT_TASK_KINDS,
  SCHEMA_VERSION,
  ArchiveResult,
  CreateProjectResult,
  ProjectError,
  archive_project_db,
  connect_memory,
  create_project_db,
  ensure_project_dirs,
  init_project,
  is_substantive,
  open_project,
  open_project_dbs,
  parse_project_name,
  require_substantive,
)
from proj.tst import ram_tempdir


@pytest.fixture
def shm_root() -> Iterator[Path]:
  with ram_tempdir(prefix='proj-db-test-') as root:
    yield root


def test_text_and_name_validation() -> None:
  assert is_substantive('  x  ') is True
  assert is_substantive(' \t\n ') is False
  assert require_substantive(' ok ', 'f') == ' ok '
  with pytest.raises(
    ProjectError, match=r'^Field must contain non-whitespace text$'
  ):
    require_substantive('   ', 'field')

  assert parse_project_name('alpha-1') == 'alpha-1'
  assert parse_project_name('my project') == 'my project'
  assert parse_project_name('x' * 200) == 'x' * 200

  for name in (
    '',
    'x' * 201,
    'bad\nname',
    'a/b',
    'a\\b',
    'a\x00b',
    '.',
    '..',
    'archive',
    'demo.sqlite3',
  ):
    with pytest.raises(ProjectError):
      parse_project_name(name)


def test_memory_db_schema_and_init() -> None:
  conn = connect_memory()
  try:
    assert (
      conn.execute('PRAGMA user_version').fetchone()[0] == SCHEMA_VERSION
    )
    assert conn.execute('PRAGMA foreign_keys').fetchone()[0] == 1
    init_project(conn, name='demo', objective='Build core', now=100)
    row = conn.execute('SELECT * FROM project WHERE id = 1').fetchone()
    assert dict(row) == {
      'id': 1,
      'name': 'demo',
      'objective': 'Build core',
      'scope': '',
      'non_goals': '',
      'constraints_text': '',
      'acceptance': '',
      'summary': '',
      'next_action': '',
      'created_at': 100,
      'updated_at': 100,
    }
    with pytest.raises(ProjectError):
      init_project(conn, name='bad', objective='   ', now=100)

    kinds = [
      (r['name'], r['summary'], r['requires_strategy'])
      for r in conn.execute(
        'SELECT name, summary, requires_strategy FROM task_kind '
        'ORDER BY name ASC'
      )
    ]
    assert kinds == sorted(DEFAULT_TASK_KINDS, key=lambda item: item[0])

    conn.execute(
      'INSERT INTO task (kind, title, status, created_at, updated_at) '
      "VALUES ('build', 'T1', 'pending', 100, 100)"
    )
    with pytest.raises(sqlite3.IntegrityError):
      conn.execute("DELETE FROM task_kind WHERE name = 'build'")
    with pytest.raises(sqlite3.IntegrityError):
      conn.execute(
        "UPDATE task_kind SET name = 'build2' WHERE name = 'build'"
      )
    with pytest.raises(sqlite3.IntegrityError):
      conn.execute(
        'INSERT INTO task_dependency (task_id, dependency_id) '
        'VALUES (1, 1)'
      )
    tables = {
      r[0]
      for r in conn.execute(
        "SELECT name FROM sqlite_master WHERE type = 'table'"
      )
    }
    assert tables == {
      'blocker',
      'decision',
      'evidence',
      'goal',
      'goal_stage',
      'project',
      'ref',
      'stage',
      'stage_dependency',
      'task',
      'task_dependency',
      'task_kind',
      'task_log',
      'task_tag',
    }
    conn.execute(
      'INSERT INTO stage '
      '(name, outcome, position, created_at, updated_at) '
      "VALUES ('s1', 'Done', 1, 100, 100)"
    )
    conn.execute(
      'INSERT INTO ref '
      '(path, scope, description, required_reading, position) '
      "VALUES ('sys.md', '', 'Core guide', 1, 1)"
    )
    conn.execute(
      'INSERT INTO ref (path, scope, position) '
      "VALUES ('sys.md', 'L1-5', 2)"
    )
    with pytest.raises(sqlite3.IntegrityError):
      conn.execute(
        'INSERT INTO ref (path, scope, position) '
        "VALUES ('sys.md', 'L1-5', 3)"
      )
    with pytest.raises(sqlite3.IntegrityError):
      conn.execute(
        'INSERT INTO ref (path, scope, required_reading, position) '
        "VALUES ('bad.md', '', 2, 3)"
      )
    with pytest.raises(sqlite3.IntegrityError):
      conn.execute(
        'INSERT INTO ref (stage_id, task_id, path, scope, position) '
        "VALUES (1, 1, 'a.md', '', 1)"
      )
    with pytest.raises(sqlite3.IntegrityError):
      conn.execute(
        'INSERT INTO stage '
        '(name, outcome, position, achievement_evidence_id, achieved_at, '
        'created_at, updated_at) '
        "VALUES ('bad-ev', 'Done', 2, 1, NULL, 100, 100)"
      )
    with pytest.raises(sqlite3.IntegrityError):
      conn.execute(
        'INSERT INTO stage '
        '(name, outcome, position, achievement_evidence_id, achieved_at, '
        'created_at, updated_at) '
        "VALUES ('bad-ts', 'Done', 3, NULL, 100, 100, 100)"
      )
  finally:
    conn.close()


def test_open_project_readonly_and_stage_dir_sync(shm_root: Path) -> None:
  res = create_project_db(
    shm_root, name='alpha', objective='Ship alpha', scope='Core', now=100
  )
  proj_dir = shm_root / '.tmp' / 'alpha'
  assert res == CreateProjectResult(
    path=shm_root / '.tmp' / 'alpha.sqlite3',
    archive_path=None,
    archive_dir=None,
  )
  assert res.path.is_file()
  assert proj_dir.is_dir() and not proj_dir.is_symlink()

  shutil.rmtree(proj_dir)
  with open_project(shm_root, 'alpha', readonly=True) as conn:
    row = conn.execute('SELECT name, objective FROM project').fetchone()
    assert (row['name'], row['objective']) == ('alpha', 'Ship alpha')
    assert not proj_dir.exists()
    with pytest.raises(sqlite3.OperationalError):
      conn.execute("UPDATE project SET summary = 'x'")

  with open_project(shm_root, 'alpha') as conn:
    assert proj_dir.is_dir()
    with conn:
      conn.execute(
        'INSERT INTO stage '
        '(name, outcome, position, created_at, updated_at) '
        "VALUES ('s1', 'Done', 1, 100, 100)"
      )
  stage_dir = proj_dir / 'stage-1'
  assert stage_dir.is_dir() and not stage_dir.is_symlink()

  with pytest.raises(RuntimeError, match='boom'):
    with open_project(shm_root, 'alpha') as conn:
      with conn:
        conn.execute(
          'INSERT INTO stage '
          '(name, outcome, position, created_at, updated_at) '
          "VALUES ('s2', 'Done', 2, 100, 100)"
        )
      raise RuntimeError('boom')
  assert not (proj_dir / 'stage-2').exists()


def test_create_project_refuses_overwrite_without_replace(
  shm_root: Path,
) -> None:
  create_project_db(
    shm_root, name='alpha', objective='Ship alpha', scope='Core', now=100
  )
  with open_project(shm_root, 'alpha') as conn:
    with conn:
      conn.execute(
        'INSERT INTO stage '
        '(name, outcome, position, created_at, updated_at) '
        "VALUES ('s1', 'Done', 1, 100, 100)"
      )
  notes = shm_root / '.tmp' / 'alpha' / 'stage-1' / 'notes.md'
  notes.write_text('keep\n', encoding='utf-8')

  with pytest.raises(ProjectError, match='--replace'):
    create_project_db(
      shm_root, name='alpha', objective='Should fail', now=199
    )
  assert notes.read_text(encoding='utf-8') == 'keep\n'
  with open_project(shm_root, 'alpha', readonly=True) as conn:
    assert (
      conn.execute('SELECT objective FROM project').fetchone()[0]
      == 'Ship alpha'
    )


def test_replace_and_archive_collision_handling(shm_root: Path) -> None:
  res1 = create_project_db(
    shm_root, name='alpha', objective='Ship alpha', scope='Core', now=100
  )
  db_path = res1.path
  proj_dir = shm_root / '.tmp' / 'alpha'
  with open_project(shm_root, 'alpha') as conn:
    with conn:
      conn.execute(
        'INSERT INTO stage '
        '(name, outcome, position, created_at, updated_at) '
        "VALUES ('s1', 'Done', 1, 100, 100)"
      )
  (proj_dir / 'stage-1' / 'notes.md').write_text(
    'keep\n', encoding='utf-8'
  )

  arch = shm_root / '.tmp' / 'archive'
  res2 = create_project_db(
    shm_root,
    name='alpha',
    objective='Ship alpha v2',
    replace=True,
    now=200,
  )
  assert res2 == CreateProjectResult(
    path=db_path,
    archive_path=arch / 'alpha-200.sqlite3',
    archive_dir=arch / 'alpha-200',
  )
  assert (arch / 'alpha-200.sqlite3').is_file()
  assert (arch / 'alpha-200' / 'stage-1' / 'notes.md').read_text(
    encoding='utf-8'
  ) == 'keep\n'
  assert proj_dir.is_dir() and not (proj_dir / 'stage-1').exists()
  with open_project(shm_root, 'alpha') as conn:
    assert (
      conn.execute('SELECT objective FROM project').fetchone()[0]
      == 'Ship alpha v2'
    )

  (arch / 'alpha-300').mkdir()
  assert archive_project_db(shm_root, 'alpha', now=300) == ArchiveResult(
    archive_path=arch / 'alpha-300-1.sqlite3',
    archive_dir=arch / 'alpha-300-1',
  )
  assert (arch / 'alpha-300-1').is_dir()
  assert not db_path.exists() and not proj_dir.exists()

  res3 = create_project_db(
    shm_root,
    name='alpha',
    objective='Ship alpha v3',
    replace=True,
    now=200,
  )
  assert res3 == CreateProjectResult(
    path=db_path, archive_path=None, archive_dir=None
  )
  assert archive_project_db(shm_root, 'alpha', now=200) == ArchiveResult(
    archive_path=arch / 'alpha-200-1.sqlite3',
    archive_dir=arch / 'alpha-200-1',
  )
  assert (arch / 'alpha-200-1').is_dir()


def test_replace_without_project_dir_and_missing_errors(
  shm_root: Path,
) -> None:
  db_path = create_project_db(
    shm_root, name='alpha', objective='No dir', now=250
  ).path
  proj_dir = shm_root / '.tmp' / 'alpha'
  arch = shm_root / '.tmp' / 'archive'
  shutil.rmtree(proj_dir)

  res = create_project_db(
    shm_root,
    name='alpha',
    objective='Replaced without dir',
    replace=True,
    now=260,
  )
  assert res == CreateProjectResult(
    path=db_path,
    archive_path=arch / 'alpha-260.sqlite3',
    archive_dir=None,
  )
  archive_project_db(shm_root, 'alpha', now=270)
  with pytest.raises(ProjectError):
    with open_project(shm_root, 'alpha'):
      pass
  with pytest.raises(ProjectError):
    archive_project_db(shm_root, 'alpha', now=200)


def test_create_project_rejects_non_dir_or_symlink_project_dir(
  shm_root: Path,
) -> None:
  tmp = shm_root / '.tmp'
  tmp.mkdir(parents=True)
  outside = shm_root / 'outside'
  outside.mkdir()

  (tmp / 'fileproj').write_text('not a dir', encoding='utf-8')
  with pytest.raises(ProjectError, match='not a regular directory'):
    create_project_db(shm_root, name='fileproj', objective='Fail', now=10)
  assert not (tmp / 'fileproj.sqlite3').exists()

  (tmp / 'symproj').symlink_to(outside)
  with pytest.raises(ProjectError, match='not a regular directory'):
    create_project_db(shm_root, name='symproj', objective='Fail', now=10)
  assert not (tmp / 'symproj.sqlite3').exists()


def test_open_and_archive_reject_invalid_project_and_stage_dirs(
  shm_root: Path,
) -> None:
  tmp = shm_root / '.tmp'
  create_project_db(shm_root, name='guard', objective='Obj', now=10)
  guard_dir = tmp / 'guard'
  shutil.rmtree(guard_dir)
  guard_dir.symlink_to(tmp / 'missing-target')

  with pytest.raises(ProjectError, match='not a regular directory'):
    with open_project(shm_root, 'guard'):
      pass
  with pytest.raises(ProjectError, match='not a regular directory'):
    archive_project_db(shm_root, 'guard', now=20)
  assert (tmp / 'guard.sqlite3').is_file()

  guard_dir.unlink()
  with open_project(shm_root, 'guard') as conn:
    with conn:
      conn.execute(
        'INSERT INTO stage '
        '(name, outcome, position, created_at, updated_at) '
        "VALUES ('s1', 'Done', 1, 10, 10)"
      )
  shutil.rmtree(guard_dir / 'stage-1')
  (guard_dir / 'stage-1').write_text('file', encoding='utf-8')
  with pytest.raises(ProjectError, match='not a regular directory'):
    with open_project(shm_root, 'guard'):
      pass

  create_project_db(shm_root, name='archguard', objective='Obj', now=10)
  (tmp / 'archive').write_text('not a dir', encoding='utf-8')
  with pytest.raises(ProjectError, match='not a regular directory'):
    archive_project_db(shm_root, 'archguard', now=20)
  assert (tmp / 'archguard.sqlite3').is_file()


def test_ensure_project_dirs_with_memory_connection(
  shm_root: Path,
) -> None:
  mem = connect_memory()
  try:
    init_project(mem, name='memproj', objective='Mem', now=10)
    mem.execute(
      'INSERT INTO stage '
      '(name, outcome, position, created_at, updated_at) '
      "VALUES ('s1', 'Done', 1, 10, 10)"
    )
    ensure_project_dirs(shm_root, 'memproj', mem)
    assert (shm_root / '.tmp' / 'memproj' / 'stage-1').is_dir()
  finally:
    mem.close()


def test_open_project_dbs_skips_non_project_and_opens_once(
  shm_root: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
  assert list(open_project_dbs(shm_root)) == []
  tmp = shm_root / '.tmp'
  tmp.mkdir(parents=True)

  scratch = tmp / 'scratch.sqlite3'
  sconn = sqlite3.connect(scratch)
  sconn.execute('CREATE TABLE kv (k TEXT, v TEXT)')
  sconn.commit()
  sconn.close()

  create_project_db(shm_root, name='beta', objective='Beta obj', now=10)

  opened_paths: list[Path] = []
  orig_connect = db_mod._connect_file

  def counting_connect(
    path: Path, *, readonly: bool = False
  ) -> sqlite3.Connection:
    opened_paths.append(path)
    return orig_connect(path, readonly=readonly)

  monkeypatch.setattr(db_mod, '_connect_file', counting_connect)
  listed = [
    (
      name,
      str(conn.execute('SELECT objective FROM project').fetchone()[0]),
    )
    for name, conn in open_project_dbs(shm_root)
  ]
  assert listed == [('beta', 'Beta obj')]
  assert opened_paths == [tmp / 'beta.sqlite3', scratch]
  monkeypatch.undo()

  with pytest.raises(ProjectError):
    create_project_db(
      shm_root, name='scratch', objective='Overwrite', now=20
    )
  with pytest.raises(ProjectError):
    archive_project_db(shm_root, 'scratch', now=20)
  with pytest.raises(ProjectError):
    with open_project(shm_root, 'scratch'):
      pass


def test_corrupt_and_unsupported_schema_dbs_fail(shm_root: Path) -> None:
  tmp = shm_root / '.tmp'
  tmp.mkdir(parents=True)

  bad_ver = tmp / 'old.sqlite3'
  vconn = sqlite3.connect(bad_ver)
  vconn.execute('CREATE TABLE project (id INTEGER PRIMARY KEY, name TEXT)')
  vconn.execute("INSERT INTO project VALUES (1, 'old')")
  vconn.execute('PRAGMA user_version = 99')
  vconn.commit()
  vconn.close()
  with pytest.raises(ProjectError):
    with open_project(shm_root, 'old'):
      pass
  with pytest.raises(ProjectError, match='Unsupported schema version 99'):
    list(open_project_dbs(shm_root))
  bad_ver.unlink()

  bad_col = tmp / 'badcol.sqlite3'
  bconn = sqlite3.connect(bad_col)
  bconn.execute('CREATE TABLE project (id INTEGER PRIMARY KEY)')
  bconn.execute('PRAGMA user_version = 1')
  bconn.commit()
  bconn.close()
  with pytest.raises(ProjectError):
    with open_project(shm_root, 'badcol'):
      pass
  with pytest.raises(ProjectError, match=r'badcol\.sqlite3'):
    list(open_project_dbs(shm_root))
  bad_col.unlink()

  corrupt = tmp / 'corrupt.sqlite3'
  corrupt.write_bytes(b'not sqlite')
  with pytest.raises(ProjectError, match=r'corrupt\.sqlite3'):
    list(open_project_dbs(shm_root))
  with pytest.raises(ProjectError):
    create_project_db(shm_root, name='corrupt', objective='Fail', now=30)


def test_archive_project_db_rollback_on_dir_move_error(
  shm_root: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
  db_path = create_project_db(
    shm_root, name='rb', objective='Rollback', now=10
  ).path
  proj_dir = shm_root / '.tmp' / 'rb'
  dest_path = shm_root / '.tmp' / 'archive' / 'rb-20.sqlite3'
  dir_dest = shm_root / '.tmp' / 'archive' / 'rb-20'
  orig_replace = Path.replace

  def fail_dir_move(self: Path, target: Path) -> Path:
    if self == proj_dir:
      raise PermissionError('dir move denied')
    return orig_replace(self, target)

  monkeypatch.setattr(Path, 'replace', fail_dir_move)
  with pytest.raises(ProjectError) as exc_info:
    archive_project_db(shm_root, 'rb', now=20)
  assert str(exc_info.value) == (
    f'Failed to archive project directory {proj_dir} to {dir_dest} '
    '(rolled back database move): dir move denied'
  )
  assert db_path.is_file()
  assert proj_dir.is_dir()
  assert not dest_path.exists()


def test_archive_project_db_reports_partial_state_on_rollback_error(
  shm_root: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
  db_path = create_project_db(
    shm_root, name='rb', objective='Rollback', now=10
  ).path
  proj_dir = shm_root / '.tmp' / 'rb'
  dest_path = shm_root / '.tmp' / 'archive' / 'rb-30.sqlite3'
  orig_replace = Path.replace

  def fail_dir_and_rollback(self: Path, target: Path) -> Path:
    if self == proj_dir:
      raise PermissionError('dir move denied')
    if self == dest_path and target == db_path:
      raise PermissionError('rollback denied')
    return orig_replace(self, target)

  monkeypatch.setattr(Path, 'replace', fail_dir_and_rollback)
  with pytest.raises(ProjectError) as exc_info:
    archive_project_db(shm_root, 'rb', now=30)
  assert str(exc_info.value) == (
    f'Partial archive state: moved database to {dest_path} but failed to '
    f'archive directory {proj_dir} (dir move denied) and failed to roll '
    f'back {dest_path} to {db_path} (rollback denied)'
  )
  assert dest_path.is_file()
  assert not db_path.exists()


def test_create_project_db_dir_before_replace(
  shm_root: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
  proj_dir = shm_root / '.tmp' / 'faildir'
  db_path = shm_root / '.tmp' / 'faildir.sqlite3'

  def fail_ensure_dir(path: Path) -> None:
    if path == proj_dir:
      raise ProjectError('cannot create project dir')
    path.mkdir(parents=True, exist_ok=True)

  monkeypatch.setattr(db_mod, '_ensure_real_dir', fail_ensure_dir)
  with pytest.raises(ProjectError) as exc_info:
    create_project_db(shm_root, name='faildir', objective='Fail', now=10)
  assert str(exc_info.value) == 'cannot create project dir'
  assert not db_path.exists()
  assert list((shm_root / '.tmp').glob('.faildir.*.tmp')) == []
  monkeypatch.undo()

  orig_replace = Path.replace

  def fail_db_replace(self: Path, target: Path) -> Path:
    if target == shm_root / '.tmp' / 'failrep.sqlite3':
      raise OSError('replace failed')
    return orig_replace(self, target)

  monkeypatch.setattr(Path, 'replace', fail_db_replace)
  with pytest.raises(
    ProjectError,
    match=r'Failed to install project database .*replace failed',
  ):
    create_project_db(shm_root, name='failrep', objective='Fail', now=10)
  assert not (shm_root / '.tmp' / 'failrep.sqlite3').exists()
  assert not (shm_root / '.tmp' / 'failrep').exists()
  assert list((shm_root / '.tmp').glob('.failrep.*.tmp')) == []


def test_create_project_rejects_dangling_symlink_db(
  shm_root: Path,
) -> None:
  tmp = shm_root / '.tmp'
  tmp.mkdir(parents=True)
  db_path = tmp / 'dang.sqlite3'
  db_path.symlink_to(tmp / 'missing-target.sqlite3')
  for replace in (False, True):
    with pytest.raises(ProjectError) as exc_info:
      create_project_db(
        shm_root, name='dang', objective='Fail', replace=replace, now=10
      )
    assert (
      str(exc_info.value)
      == f'Project path is not a regular file: {db_path}'
    )
  assert db_path.is_symlink()


def test_project_db_rejects_and_skips_valid_symlink_db(
  shm_root: Path,
) -> None:
  outside = shm_root / 'outside'
  create_project_db(outside, name='sym', objective='Real obj', now=10)
  real_db = outside / '.tmp' / 'sym.sqlite3'
  workspace = shm_root / 'workspace'
  tmp = workspace / '.tmp'
  tmp.mkdir(parents=True)
  link_db = tmp / 'sym.sqlite3'
  link_db.symlink_to(real_db)
  expected = f'Project path is not a regular file: {link_db}'

  for readonly in (False, True):
    with pytest.raises(ProjectError) as exc_info:
      with open_project(workspace, 'sym', readonly=readonly):
        pass
    assert str(exc_info.value) == expected

  with pytest.raises(ProjectError) as exc_info:
    archive_project_db(workspace, 'sym', now=20)
  assert str(exc_info.value) == expected

  for replace in (False, True):
    with pytest.raises(ProjectError) as exc_info:
      create_project_db(
        workspace, name='sym', objective='Fail', replace=replace, now=20
      )
    assert str(exc_info.value) == expected

  assert list(open_project_dbs(workspace)) == []
  assert link_db.is_symlink()
  assert real_db.is_file() and not real_db.is_symlink()

  dir_db = tmp / 'dirproj.sqlite3'
  dir_db.mkdir()
  expected_dir = f'Project path is not a regular file: {dir_db}'
  for readonly in (False, True):
    with pytest.raises(ProjectError) as exc_info:
      with open_project(workspace, 'dirproj', readonly=readonly):
        pass
    assert str(exc_info.value) == expected_dir
  with pytest.raises(ProjectError) as exc_info:
    archive_project_db(workspace, 'dirproj', now=20)
  assert str(exc_info.value) == expected_dir
  assert list(open_project_dbs(workspace)) == []


def test_create_project_replace_init_failure_precedes_archive(
  shm_root: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
  res1 = create_project_db(
    shm_root, name='rep', objective='Original', now=10
  )
  db_path = res1.path
  proj_dir = shm_root / '.tmp' / 'rep'
  note = proj_dir / 'keep.txt'
  note.write_text('kept\n', encoding='utf-8')
  arch = shm_root / '.tmp' / 'archive'

  def fail_init(conn: sqlite3.Connection) -> None:
    raise sqlite3.OperationalError('init boom')

  monkeypatch.setattr(db_mod, 'init_schema', fail_init)
  with pytest.raises(ProjectError) as exc_info:
    create_project_db(
      shm_root, name='rep', objective='V2', replace=True, now=20
    )
  assert str(exc_info.value) == (
    f'Failed to initialize project database {db_path}: init boom'
  )
  assert db_path.is_file()
  assert note.read_text(encoding='utf-8') == 'kept\n'
  assert not arch.exists()


def test_create_project_replace_install_failure_rolls_back_archive(
  shm_root: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
  res1 = create_project_db(
    shm_root, name='rep', objective='Original', now=10
  )
  db_path = res1.path
  proj_dir = shm_root / '.tmp' / 'rep'
  note = proj_dir / 'keep.txt'
  note.write_text('kept\n', encoding='utf-8')
  arch = shm_root / '.tmp' / 'archive'
  arch_db = arch / 'rep-20.sqlite3'
  arch_dir = arch / 'rep-20'

  orig_replace = Path.replace

  def fail_install(self: Path, target: Path) -> Path:
    if self.name.startswith('.rep.') and target == db_path:
      raise OSError('install denied')
    return orig_replace(self, target)

  monkeypatch.setattr(Path, 'replace', fail_install)
  with pytest.raises(ProjectError) as exc_info:
    create_project_db(
      shm_root, name='rep', objective='V2', replace=True, now=20
    )
  assert str(exc_info.value) == (
    f'Failed to install replacement project {db_path} '
    '(rolled back previous archive): install denied'
  )
  assert db_path.is_file()
  assert note.read_text(encoding='utf-8') == 'kept\n'
  assert not arch_db.exists()
  assert not arch_dir.exists()
  with open_project(shm_root, 'rep', readonly=True) as conn:
    assert (
      conn.execute('SELECT objective FROM project').fetchone()[0]
      == 'Original'
    )


def test_create_project_replace_failed_rollback_reports_archive_paths(
  shm_root: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
  res1 = create_project_db(
    shm_root, name='rep', objective='Original', now=10
  )
  db_path = res1.path
  proj_dir = shm_root / '.tmp' / 'rep'
  note = proj_dir / 'keep.txt'
  note.write_text('kept\n', encoding='utf-8')
  arch = shm_root / '.tmp' / 'archive'
  arch_db = arch / 'rep-20.sqlite3'
  arch_dir = arch / 'rep-20'

  orig_replace = Path.replace

  def fail_install_and_rollback(self: Path, target: Path) -> Path:
    if self.name.startswith('.rep.') and target == db_path:
      raise OSError('install denied')
    if self == arch_db and target == db_path:
      raise OSError('restore db denied')
    if self == arch_dir and target == proj_dir:
      raise OSError('restore dir denied')
    return orig_replace(self, target)

  monkeypatch.setattr(Path, 'replace', fail_install_and_rollback)
  with pytest.raises(ProjectError) as exc_info:
    create_project_db(
      shm_root, name='rep', objective='V2', replace=True, now=20
    )
  assert str(exc_info.value) == (
    f'Failed to install replacement project {db_path} (install denied); '
    f'partial archive state at {arch_db} and {arch_dir}: '
    f'failed to restore {arch_db} to {db_path} (restore db denied); '
    f'failed to restore {arch_dir} to {proj_dir} (restore dir denied)'
  )
  assert arch_db.is_file()
  assert (arch_dir / 'keep.txt').read_text(encoding='utf-8') == 'kept\n'
