from __future__ import annotations

import sqlite3
import tempfile
import time
from collections.abc import Iterator
from contextlib import contextmanager
from dataclasses import dataclass
from pathlib import Path
from urllib.parse import quote

SCHEMA_VERSION = 1

DEFAULT_TASK_KINDS: tuple[tuple[str, str, int], ...] = (
  (
    'explore',
    'Inspect existing state, constraints, or options to establish facts, '
    'decisions, and stage strategy without speculative implementation.',
    0,
  ),
  (
    'prototype',
    'Run a bounded experiment or throwaway spike in provisional storage '
    'to test feasibility or design trade-offs before committing '
    'interfaces.',
    0,
  ),
  (
    'remove',
    'Delete unused, superseded, or out-of-scope code, tests, '
    'configuration, or documentation and clean up references before '
    'further work.',
    1,
  ),
  (
    'move',
    'Relocate or rename files, directories, modules, or documents and '
    'update paths and imports while preserving behaviour and meaning.',
    1,
  ),
  (
    'refactor',
    'Reshape internal partitions, data structures, or functions for '
    'clarity or seams while preserving external behaviour.',
    1,
  ),
  (
    'build',
    'Implement or author a bounded capability, module, or documentation '
    'surface together with its local tests on prepared boundaries.',
    1,
  ),
  (
    'reconcile',
    'Align existing surfaces, configurations, or documentation so '
    'separate parts agree with implemented behaviour and contracts.',
    1,
  ),
  (
    'verify',
    'Establish cross-cutting assurance such as independent reviews, live '
    'or CI verification, benchmarks, or stage-exit evidence.',
    1,
  ),
)

SCHEMA_SQL = f"""
PRAGMA foreign_keys = ON;
PRAGMA user_version = {SCHEMA_VERSION};
CREATE TABLE project (
  id INTEGER PRIMARY KEY CHECK (id = 1), name TEXT NOT NULL,
  objective TEXT NOT NULL, scope TEXT NOT NULL DEFAULT '',
  non_goals TEXT NOT NULL DEFAULT '',
  constraints_text TEXT NOT NULL DEFAULT '',
  acceptance TEXT NOT NULL DEFAULT '', summary TEXT NOT NULL DEFAULT '',
  next_action TEXT NOT NULL DEFAULT '',
  created_at INTEGER NOT NULL, updated_at INTEGER NOT NULL
) STRICT;
CREATE TABLE stage (
  id INTEGER PRIMARY KEY, name TEXT NOT NULL UNIQUE, outcome TEXT NOT NULL,
  strategy TEXT NOT NULL DEFAULT '',
  purpose TEXT NOT NULL DEFAULT '',
  entry_conditions TEXT NOT NULL DEFAULT '',
  exit_evidence TEXT NOT NULL DEFAULT '', position INTEGER NOT NULL,
  achievement_evidence_id INTEGER REFERENCES evidence(id),
  achieved_at INTEGER, created_at INTEGER NOT NULL,
  updated_at INTEGER NOT NULL,
  CHECK ((achievement_evidence_id IS NULL) = (achieved_at IS NULL))
) STRICT;
CREATE TABLE stage_dependency (
  stage_id INTEGER NOT NULL REFERENCES stage(id),
  dependency_id INTEGER NOT NULL REFERENCES stage(id),
  PRIMARY KEY (stage_id, dependency_id), CHECK (stage_id != dependency_id)
) STRICT;
CREATE TABLE goal (
  id INTEGER PRIMARY KEY,
  text TEXT NOT NULL CHECK (
    length(text) <= 4000 AND instr(text, char(0)) = 0
  ),
  status TEXT NOT NULL CHECK (
    status IN ('active', 'pending', 'blocked', 'achieved', 'cancelled')
  ),
  status_reason TEXT NOT NULL DEFAULT '', created_at INTEGER NOT NULL,
  started_at INTEGER NOT NULL, achieved_at INTEGER,
  updated_at INTEGER NOT NULL
) STRICT;
CREATE UNIQUE INDEX idx_goal_active
  ON goal(status) WHERE status = 'active';
CREATE TABLE goal_stage (
  goal_id INTEGER NOT NULL REFERENCES goal(id),
  stage_id INTEGER NOT NULL REFERENCES stage(id),
  PRIMARY KEY (goal_id, stage_id)
) STRICT;
CREATE TABLE task_kind (
  name TEXT PRIMARY KEY,
  summary TEXT NOT NULL,
  requires_strategy INTEGER NOT NULL CHECK (requires_strategy IN (0, 1))
) STRICT;
CREATE TABLE task (
  id INTEGER PRIMARY KEY, goal_id INTEGER REFERENCES goal(id),
  stage_id INTEGER REFERENCES stage(id),
  kind TEXT REFERENCES task_kind(name)
    ON UPDATE RESTRICT ON DELETE RESTRICT,
  title TEXT NOT NULL,
  purpose TEXT NOT NULL DEFAULT '', scope TEXT NOT NULL DEFAULT '',
  exclusions TEXT NOT NULL DEFAULT '', result TEXT NOT NULL DEFAULT '',
  completion_evidence TEXT NOT NULL DEFAULT '',
  status TEXT NOT NULL CHECK (
    status IN ('pending', 'active', 'blocked', 'completed', 'cancelled')
  ),
  priority INTEGER NOT NULL DEFAULT 0, created_at INTEGER NOT NULL,
  started_at INTEGER, completed_at INTEGER, updated_at INTEGER NOT NULL
) STRICT;
CREATE UNIQUE INDEX idx_task_active
  ON task(status) WHERE status = 'active';
CREATE TABLE task_dependency (
  task_id INTEGER NOT NULL REFERENCES task(id),
  dependency_id INTEGER NOT NULL REFERENCES task(id),
  PRIMARY KEY (task_id, dependency_id),
  CHECK (task_id != dependency_id)
) STRICT;
CREATE TABLE task_tag (
  task_id INTEGER NOT NULL REFERENCES task(id), tag TEXT NOT NULL,
  PRIMARY KEY (task_id, tag)
) STRICT;
CREATE TABLE task_log (
  id INTEGER PRIMARY KEY, task_id INTEGER NOT NULL REFERENCES task(id),
  occurred_at INTEGER NOT NULL, kind TEXT NOT NULL, message TEXT NOT NULL
) STRICT;
CREATE TABLE blocker (
  id INTEGER PRIMARY KEY, goal_id INTEGER REFERENCES goal(id),
  stage_id INTEGER REFERENCES stage(id),
  task_id INTEGER REFERENCES task(id),
  description TEXT NOT NULL, impact TEXT NOT NULL DEFAULT '',
  attempts TEXT NOT NULL DEFAULT '', required TEXT NOT NULL,
  status TEXT NOT NULL CHECK (status IN ('open', 'resolved', 'withdrawn')),
  opened_at INTEGER NOT NULL, resolved_at INTEGER,
  resolution TEXT NOT NULL DEFAULT '',
  CHECK (task_id IS NOT NULL OR goal_id IS NOT NULL)
) STRICT;
CREATE TABLE decision (
  id INTEGER PRIMARY KEY, goal_id INTEGER REFERENCES goal(id),
  stage_id INTEGER REFERENCES stage(id),
  task_id INTEGER REFERENCES task(id),
  summary TEXT NOT NULL, rationale TEXT NOT NULL DEFAULT '',
  alternatives TEXT NOT NULL DEFAULT '',
  consequences TEXT NOT NULL DEFAULT '', decided_at INTEGER NOT NULL
) STRICT;
CREATE TABLE evidence (
  id INTEGER PRIMARY KEY, goal_id INTEGER REFERENCES goal(id),
  stage_id INTEGER REFERENCES stage(id),
  task_id INTEGER REFERENCES task(id),
  claim TEXT NOT NULL, source TEXT NOT NULL DEFAULT '',
  result TEXT NOT NULL DEFAULT '', captured_at INTEGER NOT NULL
) STRICT;
CREATE TABLE ref (
  id INTEGER PRIMARY KEY,
  stage_id INTEGER REFERENCES stage(id),
  task_id INTEGER REFERENCES task(id),
  path TEXT NOT NULL,
  scope TEXT NOT NULL DEFAULT '',
  description TEXT NOT NULL DEFAULT '',
  required_reading INTEGER NOT NULL DEFAULT 0
    CHECK (required_reading IN (0, 1)),
  position INTEGER NOT NULL,
  CHECK (stage_id IS NULL OR task_id IS NULL)
) STRICT;
CREATE UNIQUE INDEX idx_ref_project
  ON ref(path, scope) WHERE stage_id IS NULL AND task_id IS NULL;
CREATE UNIQUE INDEX idx_ref_stage
  ON ref(stage_id, path, scope) WHERE stage_id IS NOT NULL;
CREATE UNIQUE INDEX idx_ref_task
  ON ref(task_id, path, scope) WHERE task_id IS NOT NULL;
"""


class ProjectError(Exception):
  """Domain, validation, or storage error in the project workflow."""


@dataclass(frozen=True, slots=True)
class ArchiveResult:
  archive_path: Path
  archive_dir: Path | None


@dataclass(frozen=True, slots=True)
class CreateProjectResult:
  path: Path
  archive_path: Path | None
  archive_dir: Path | None


def is_substantive(text: str) -> bool:
  return bool(text.strip())


def require_substantive(text: str, label: str) -> str:
  if not is_substantive(text):
    raise ProjectError(
      f'{label[:1].upper()}{label[1:]} must contain non-whitespace text'
    )
  return text


def parse_project_name(raw: str) -> str:
  if not raw:
    raise ProjectError('Project name must not be empty')
  if len(raw) > 200:
    raise ProjectError('Project name must be at most 200 characters')
  if not raw.isprintable():
    raise ProjectError('Project name must contain only printable text')
  if '/' in raw or '\\' in raw:
    raise ProjectError('Project name must not contain path separators')
  if raw in ('.', '..', 'archive') or raw.endswith('.sqlite3'):
    raise ProjectError(f'Invalid project name: {raw!r}')
  return raw


def _configure(conn: sqlite3.Connection) -> sqlite3.Connection:
  conn.row_factory = sqlite3.Row
  conn.execute('PRAGMA foreign_keys = ON')
  return conn


def init_schema(conn: sqlite3.Connection) -> None:
  conn.executescript(SCHEMA_SQL)
  with conn:
    conn.executemany(
      'INSERT INTO task_kind (name, summary, requires_strategy) '
      'VALUES (?, ?, ?)',
      DEFAULT_TASK_KINDS,
    )


def connect_memory() -> sqlite3.Connection:
  conn = _configure(sqlite3.connect(':memory:'))
  init_schema(conn)
  return conn


def init_project(
  conn: sqlite3.Connection,
  *,
  name: str,
  objective: str,
  scope: str = '',
  non_goals: str = '',
  constraints_text: str = '',
  acceptance: str = '',
  summary: str = '',
  next_action: str = '',
  now: int | None = None,
) -> None:
  parse_project_name(name)
  require_substantive(objective, 'objective')
  ts = int(time.time()) if now is None else now
  with conn:
    conn.execute(
      'INSERT INTO project (id, name, objective, scope, non_goals, '
      'constraints_text, acceptance, summary, next_action, created_at, '
      'updated_at) VALUES (1, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)',
      (
        name,
        objective,
        scope,
        non_goals,
        constraints_text,
        acceptance,
        summary,
        next_action,
        ts,
        ts,
      ),
    )


def _connect_file(
  path: Path, *, readonly: bool = False
) -> sqlite3.Connection:
  if readonly:
    return sqlite3.connect(f'file:{quote(str(path))}?mode=ro', uri=True)
  return sqlite3.connect(path)


def _has_project_table(path: Path) -> bool:
  try:
    conn = _connect_file(path, readonly=True)
  except sqlite3.Error as exc:
    raise ProjectError(f'Cannot open SQLite file {path}: {exc}') from exc
  try:
    return (
      conn.execute(
        'SELECT 1 FROM sqlite_master '
        "WHERE type = 'table' AND name = 'project'"
      ).fetchone()
      is not None
    )
  except sqlite3.Error as exc:
    raise ProjectError(f'Cannot read SQLite file {path}: {exc}') from exc
  finally:
    conn.close()


def _project_path(root: Path, name: str) -> Path:
  return root / '.tmp' / f'{parse_project_name(name)}.sqlite3'


def _project_dir(root: Path, name: str) -> Path:
  return root / '.tmp' / parse_project_name(name)


def _validate_real_dir(path: Path) -> None:
  if path.is_symlink() or (path.exists() and not path.is_dir()):
    raise ProjectError(
      f'Project directory path is not a regular directory: {path}'
    )


def _ensure_real_dir(path: Path) -> None:
  _validate_real_dir(path)
  path.mkdir(parents=True, exist_ok=True)


def ensure_project_dirs(
  root: Path, name: str, conn: sqlite3.Connection
) -> None:
  proj_dir = _project_dir(root, name)
  _ensure_real_dir(proj_dir)
  for row in conn.execute(
    'SELECT id FROM stage ORDER BY id ASC'
  ).fetchall():
    _ensure_real_dir(proj_dir / f'stage-{int(row["id"])}')


def _path_taken(path: Path) -> bool:
  return path.exists() or path.is_symlink()


def _verify_project_conn(
  conn: sqlite3.Connection, path: Path, name: str
) -> None:
  ver = conn.execute('PRAGMA user_version').fetchone()[0]
  if ver != SCHEMA_VERSION:
    raise ProjectError(f'Unsupported schema version {ver} in {path}')
  row = conn.execute('SELECT name FROM project WHERE id = 1').fetchone()
  if row is None or row['name'] != name:
    raise ProjectError(f'Project name mismatch in {path}')


def _require_existing_project_file(path: Path) -> None:
  if not _path_taken(path):
    raise ProjectError(f'Project database does not exist: {path}')
  if path.is_symlink() or not path.is_file():
    raise ProjectError(f'Project path is not a regular file: {path}')


@contextmanager
def open_project(
  root: Path, name: str, *, readonly: bool = False
) -> Iterator[sqlite3.Connection]:
  path = _project_path(root, name)
  _require_existing_project_file(path)
  conn: sqlite3.Connection | None = None
  try:
    conn = _configure(_connect_file(path, readonly=readonly))
    has_proj = conn.execute(
      'SELECT 1 FROM sqlite_master '
      "WHERE type = 'table' AND name = 'project'"
    ).fetchone()
    if has_proj is None:
      raise ProjectError(f'Not a project database: {path}')
    _verify_project_conn(conn, path, name)
    if not readonly:
      ensure_project_dirs(root, name, conn)
  except sqlite3.Error as exc:
    if conn is not None:
      conn.close()
    raise ProjectError(f'Invalid project database {path}: {exc}') from exc
  except BaseException:
    if conn is not None:
      conn.close()
    raise
  try:
    yield conn
    if not readonly:
      ensure_project_dirs(root, name, conn)
  finally:
    conn.close()


def archive_project_db(
  root: Path, name: str, *, now: int | None = None
) -> ArchiveResult:
  path = _project_path(root, name)
  _require_existing_project_file(path)
  if not _has_project_table(path):
    raise ProjectError(
      f'Refusing to archive non-project SQLite database: {path}'
    )
  proj_dir = _project_dir(root, name)
  _validate_real_dir(proj_dir)
  ts = int(time.time()) if now is None else now
  arch = root / '.tmp' / 'archive'
  try:
    _ensure_real_dir(arch)
  except OSError as err:
    raise ProjectError(
      f'Failed to prepare archive directory {arch}: {err}'
    ) from err
  stem = f'{name}-{ts}'
  n = 1
  while _path_taken(arch / f'{stem}.sqlite3') or _path_taken(arch / stem):
    stem = f'{name}-{ts}-{n}'
    n += 1
  dest = arch / f'{stem}.sqlite3'
  dir_dest = arch / stem
  archived_dir: Path | None = None
  try:
    path.replace(dest)
  except OSError as err:
    raise ProjectError(
      f'Failed to archive project database {path} to {dest}: {err}'
    ) from err
  if proj_dir.exists():
    try:
      proj_dir.replace(dir_dest)
      archived_dir = dir_dest
    except OSError as move_err:
      try:
        dest.replace(path)
      except OSError as rb_err:
        raise ProjectError(
          f'Partial archive state: moved database to {dest} but failed to '
          f'archive directory {proj_dir} ({move_err}) and failed to roll '
          f'back {dest} to {path} ({rb_err})'
        ) from rb_err
      raise ProjectError(
        f'Failed to archive project directory {proj_dir} to {dir_dest} '
        f'(rolled back database move): {move_err}'
      ) from move_err
  return ArchiveResult(archive_path=dest, archive_dir=archived_dir)


def create_project_db(
  root: Path,
  *,
  name: str,
  objective: str,
  scope: str = '',
  non_goals: str = '',
  constraints_text: str = '',
  acceptance: str = '',
  summary: str = '',
  next_action: str = '',
  replace: bool = False,
  now: int | None = None,
) -> CreateProjectResult:
  path = _project_path(root, name)
  proj_dir = _project_dir(root, name)
  require_substantive(objective, 'objective')
  replacing = False
  if _path_taken(path):
    if path.is_symlink() or not path.is_file():
      raise ProjectError(f'Project path is not a regular file: {path}')
    if not _has_project_table(path):
      raise ProjectError(
        f'Refusing to overwrite non-project SQLite database: {path}'
      )
    if not replace:
      raise ProjectError(
        f'Project already exists: {path}. '
        'Pass --replace to archive and replace it.'
      )
    _validate_real_dir(proj_dir)
    replacing = True
  else:
    _validate_real_dir(proj_dir)
  tmp_path: Path | None = None
  archived: ArchiveResult | None = None
  try:
    try:
      path.parent.mkdir(parents=True, exist_ok=True)
      with tempfile.NamedTemporaryFile(
        dir=path.parent, prefix=f'.{name}.', suffix='.tmp', delete=False
      ) as tmp:
        tmp_path = Path(tmp.name)
      conn = _configure(_connect_file(tmp_path))
      try:
        init_schema(conn)
        init_project(
          conn,
          name=name,
          objective=objective,
          scope=scope,
          non_goals=non_goals,
          constraints_text=constraints_text,
          acceptance=acceptance,
          summary=summary,
          next_action=next_action,
          now=now,
        )
      finally:
        conn.close()
    except (OSError, sqlite3.Error) as exc:
      raise ProjectError(
        f'Failed to initialize project database {path}: {exc}'
      ) from exc
    if replacing:
      try:
        archived = archive_project_db(root, name, now=now)
      except (OSError, sqlite3.Error) as exc:
        raise ProjectError(
          f'Failed to archive existing project {name}: {exc}'
        ) from exc
    created_dir = False
    try:
      existed = _path_taken(proj_dir)
      _ensure_real_dir(proj_dir)
      created_dir = not existed
      tmp_path.replace(path)
    except BaseException as install_err:
      rmdir_err: OSError | None = None
      if created_dir:
        try:
          proj_dir.rmdir()
        except OSError as err:
          rmdir_err = err
      if archived is not None:
        rb_errors: list[str] = []
        if rmdir_err is not None:
          rb_errors.append(
            f'failed to remove created directory {proj_dir} ({rmdir_err})'
          )
        if _path_taken(path):
          rb_errors.append(
            f'cannot restore {archived.archive_path} because {path} exists'
          )
        else:
          try:
            archived.archive_path.replace(path)
          except OSError as rb_err:
            rb_errors.append(
              f'failed to restore {archived.archive_path} to '
              f'{path} ({rb_err})'
            )
        if archived.archive_dir is not None:
          if _path_taken(proj_dir):
            rb_errors.append(
              f'cannot restore {archived.archive_dir} because '
              f'{proj_dir} exists'
            )
          else:
            try:
              archived.archive_dir.replace(proj_dir)
            except OSError as rb_err:
              rb_errors.append(
                f'failed to restore {archived.archive_dir} to '
                f'{proj_dir} ({rb_err})'
              )
        if rb_errors:
          arch_desc = str(archived.archive_path)
          if archived.archive_dir is not None:
            arch_desc = f'{arch_desc} and {archived.archive_dir}'
          raise ProjectError(
            f'Failed to install replacement project {path} '
            f'({install_err}); partial archive state at {arch_desc}: '
            + '; '.join(rb_errors)
          ) from install_err
        if isinstance(install_err, (ProjectError, OSError, sqlite3.Error)):
          raise ProjectError(
            f'Failed to install replacement project {path} '
            f'(rolled back previous archive): {install_err}'
          ) from install_err
        raise
      if rmdir_err is not None and isinstance(
        install_err, (ProjectError, OSError, sqlite3.Error)
      ):
        raise ProjectError(
          f'Failed to install project database {path} ({install_err}); '
          f'failed to remove created directory {proj_dir} ({rmdir_err})'
        ) from install_err
      if isinstance(install_err, (OSError, sqlite3.Error)):
        raise ProjectError(
          f'Failed to install project database {path}: {install_err}'
        ) from install_err
      raise
  except BaseException:
    if tmp_path is not None:
      tmp_path.unlink(missing_ok=True)
    raise
  return CreateProjectResult(
    path=path,
    archive_path=archived.archive_path if archived is not None else None,
    archive_dir=archived.archive_dir if archived is not None else None,
  )


def open_project_dbs(
  root: Path,
) -> Iterator[tuple[str, sqlite3.Connection]]:
  tmp_dir = root / '.tmp'
  if not tmp_dir.is_dir():
    return
  for p in sorted(tmp_dir.iterdir(), key=lambda entry: entry.name):
    if p.is_symlink() or not (p.is_file() and p.name.endswith('.sqlite3')):
      continue
    conn: sqlite3.Connection | None = None
    try:
      conn = _configure(_connect_file(p, readonly=True))
    except sqlite3.Error as exc:
      raise ProjectError(f'Cannot open SQLite file {p}: {exc}') from exc
    try:
      has_proj = conn.execute(
        'SELECT 1 FROM sqlite_master '
        "WHERE type = 'table' AND name = 'project'"
      ).fetchone()
      if has_proj is None:
        conn.close()
        continue
      name = parse_project_name(p.stem)
      _verify_project_conn(conn, p, name)
    except sqlite3.Error as exc:
      conn.close()
      raise ProjectError(f'Cannot read SQLite file {p}: {exc}') from exc
    except BaseException:
      conn.close()
      raise
    try:
      yield name, conn
    finally:
      conn.close()
