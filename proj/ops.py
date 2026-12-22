from __future__ import annotations

import sqlite3
import time
from collections.abc import Mapping, Sequence
from pathlib import Path

from proj.db import ProjectError, is_substantive, require_substantive
from proj.model import (
  CHARTER_FIELD_LABELS,
  CHARTER_FIELDS,
  TASK_PROSE_FIELD_LABELS,
  TASK_PROSE_FIELDS,
  BlockedResult,
  BlockerRecord,
  BlockerResolution,
  DecisionRecord,
  EvidenceRecord,
  GoalActivation,
  GoalHandoff,
  GoalRef,
  GoalView,
  InvalidatedWrite,
  KindRecord,
  ProjectView,
  RefView,
  StageRef,
  StageView,
  TaskActivation,
  TaskLog,
  TaskView,
  check_ref_missing,
  parse_kind_name,
  parse_ref_description,
  parse_ref_path,
  parse_ref_scope,
)
from proj.read import (
  BLOCKER_COLS,
  DECISION_COLS,
  EVIDENCE_COLS,
  PROJECT_COLS,
  TASK_KIND_COLS,
  TASK_LOG_COLS,
  get_goal_view,
  get_stage_view,
  get_task_view,
  is_charter_complete,
  list_stages,
  map_blocker_record,
  map_decision_record,
  map_evidence_record,
  map_kind_record,
  map_task_log,
  read_project,
  ref_level,
  require_positive_id,
  require_row,
  resolve_goal,
  resolve_kind,
  resolve_ref_target,
  resolve_stage,
  resolve_task,
  row_exists,
  stage_dependency_maps,
  task_dependency_maps,
  task_unmet_gates,
  transitive_reach,
)


def _now(now: int | None) -> int:
  return int(time.time()) if now is None else now


def _require_lastrowid(cur: sqlite3.Cursor, label: str) -> int:
  row_id = cur.lastrowid
  if row_id is None:
    raise RuntimeError(
      f'SQLite returned no lastrowid after inserting {label}'
    )
  return row_id


def _update_cols(
  conn: sqlite3.Connection,
  table: str,
  row_id: int,
  updates: Mapping[str, object],
  ts: int,
) -> None:
  cols = ', '.join(f'{k} = ?' for k in updates)
  conn.execute(
    f'UPDATE {table} SET {cols}, updated_at = ? WHERE id = ?',
    (*updates.values(), ts, row_id),
  )


def _execution_begun(conn: sqlite3.Connection) -> bool:
  return row_exists(
    conn,
    'SELECT 1 FROM task WHERE started_at IS NOT NULL '
    "OR status IN ('active', 'completed') LIMIT 1",
  )


def _append_log(
  conn: sqlite3.Connection, task_id: int, kind: str, message: str, ts: int
) -> TaskLog:
  cur = conn.execute(
    'INSERT INTO task_log (task_id, occurred_at, kind, message) '
    'VALUES (?, ?, ?, ?)',
    (task_id, ts, kind, message),
  )
  log_id = _require_lastrowid(cur, 'task log')
  return map_task_log(
    require_row(
      conn,
      f'SELECT {TASK_LOG_COLS} FROM task_log WHERE id = ?',
      (log_id,),
      f'Task log not found: {log_id}',
    )
  )


def _invalidate_stage_achievement(
  conn: sqlite3.Connection,
  stage_id: int,
  ts: int,
  *,
  exclude_task_id: int | None = None,
) -> tuple[int, ...]:
  row = require_row(
    conn,
    'SELECT achievement_evidence_id, achieved_at FROM stage WHERE id = ?',
    (stage_id,),
    f'Stage not found: {stage_id}',
  )
  if row['achievement_evidence_id'] is None and row['achieved_at'] is None:
    return ()
  _, rev = stage_dependency_maps(conn)
  deps = transitive_reach(rev, stage_id)
  if deps:
    marks = ','.join('?' for _ in deps)
    excl = 'AND id != ? ' if exclude_task_id is not None else ''
    params: tuple[object, ...] = (
      (*deps, exclude_task_id)
      if exclude_task_id is not None
      else tuple(deps)
    )
    if row_exists(
      conn,
      f"SELECT 1 FROM task WHERE status = 'active' "
      f'AND stage_id IN ({marks}) {excl}LIMIT 1',
      params,
    ):
      raise ProjectError(
        'Cannot invalidate achieved stage with active dependent task'
      )
  target_ids = (stage_id, *deps)
  tmarks = ','.join('?' for _ in target_ids)
  invalidated = tuple(
    int(r['id'])
    for r in conn.execute(
      f'SELECT id FROM stage WHERE id IN ({tmarks}) '
      'AND (achievement_evidence_id IS NOT NULL '
      'OR achieved_at IS NOT NULL) ORDER BY id ASC',
      target_ids,
    ).fetchall()
  )
  if invalidated:
    imarks = ','.join('?' for _ in invalidated)
    conn.execute(
      'UPDATE stage SET achievement_evidence_id = NULL, '
      f'achieved_at = NULL, updated_at = ? WHERE id IN ({imarks})',
      (ts, *invalidated),
    )
  return invalidated


def _handoff_active_goal(
  conn: sqlite3.Connection, reason: str, ts: int
) -> GoalHandoff:
  old = conn.execute(
    "SELECT id FROM goal WHERE status = 'active'"
  ).fetchone()
  if old is None:
    return GoalHandoff()
  old_id = int(old['id'])
  deferred_task_id: int | None = None
  for trow in conn.execute(
    "SELECT id FROM task WHERE goal_id = ? AND status = 'active'",
    (old_id,),
  ).fetchall():
    tid = int(trow['id'])
    conn.execute(
      "UPDATE task SET status = 'pending', updated_at = ? WHERE id = ?",
      (ts, tid),
    )
    _append_log(conn, tid, 'handoff', reason, ts)
    deferred_task_id = tid
  conn.execute(
    "UPDATE goal SET status = 'pending', status_reason = ?, "
    'updated_at = ? WHERE id = ?',
    (reason, ts, old_id),
  )
  return GoalHandoff(
    deferred_goal_id=old_id, deferred_task_id=deferred_task_id
  )


def _set_goal_active(
  conn: sqlite3.Connection, gid: int, ts: int
) -> GoalHandoff:
  handoff = _handoff_active_goal(conn, f'Deferred for goal {gid}', ts)
  conn.execute(
    "UPDATE goal SET status = 'active', status_reason = '', "
    'updated_at = ? WHERE id = ?',
    (ts, gid),
  )
  return handoff


def _validate_stage_name(name: str) -> None:
  require_substantive(name, 'stage name')
  if name.isascii() and name.isdigit():
    raise ProjectError(
      'Stage name must not consist solely of ASCII digits'
    )


def _clean_tags(tags: Sequence[str]) -> list[str]:
  return list(
    dict.fromkeys(require_substantive(raw, 'tag').strip() for raw in tags)
  )


def _resolve_record_context(
  conn: sqlite3.Connection,
  task_id: int | None,
  stage: StageRef | None,
  goal: GoalRef | None,
) -> tuple[int | None, int | None, int | None]:
  if task_id is not None:
    trow = resolve_task(conn, task_id)
    if (
      stage is not None
      and int(resolve_stage(conn, stage)['id']) != trow['stage_id']
    ):
      raise ProjectError('Stage disagrees with task stage')
    if (
      goal is not None
      and int(resolve_goal(conn, goal)['id']) != trow['goal_id']
    ):
      raise ProjectError('Goal disagrees with task goal')
    gid = int(trow['goal_id']) if trow['goal_id'] is not None else None
    sid = int(trow['stage_id']) if trow['stage_id'] is not None else None
    return gid, sid, task_id
  gid = int(resolve_goal(conn, goal)['id']) if goal is not None else None
  sid = (
    int(resolve_stage(conn, stage)['id']) if stage is not None else None
  )
  return gid, sid, None


def update_project(
  conn: sqlite3.Connection,
  *,
  objective: str | None = None,
  scope: str | None = None,
  non_goals: str | None = None,
  constraints_text: str | None = None,
  acceptance: str | None = None,
  summary: str | None = None,
  next_action: str | None = None,
  re_charter: bool = False,
  now: int | None = None,
  root: Path | None = None,
) -> InvalidatedWrite[ProjectView]:
  ts = _now(now)
  if objective is not None:
    require_substantive(objective, 'objective')
  updates = {
    k: v
    for k, v in (
      ('objective', objective),
      ('scope', scope),
      ('non_goals', non_goals),
      ('constraints_text', constraints_text),
      ('acceptance', acceptance),
      ('summary', summary),
      ('next_action', next_action),
    )
    if v is not None
  }
  if not updates:
    return InvalidatedWrite(read_project(conn, root=root))
  invalidated: tuple[int, ...] = ()
  with conn:
    row = require_row(
      conn,
      f'SELECT {PROJECT_COLS} FROM project WHERE id = 1',
      (),
      'Project row missing',
    )
    begun = _execution_begun(conn)
    changed = False
    for col in CHARTER_FIELDS:
      if col in updates:
        if begun:
          require_substantive(updates[col], CHARTER_FIELD_LABELS[col])
        if updates[col] != row[col]:
          changed = True
    if begun and changed:
      if not re_charter:
        raise ProjectError(
          'Post-execution charter edits clear all stage achievements '
          'and require --re-charter'
        )
      if row_exists(
        conn, "SELECT 1 FROM task WHERE status = 'active' LIMIT 1"
      ):
        raise ProjectError('Cannot re-charter while a task is active')
      if row_exists(
        conn,
        'SELECT 1 FROM goal '
        "WHERE status IN ('active', 'pending', 'blocked') LIMIT 1",
      ):
        raise ProjectError('Cannot re-charter with open goals')
      invalidated = tuple(
        int(r['id'])
        for r in conn.execute(
          'SELECT id FROM stage '
          'WHERE achievement_evidence_id IS NOT NULL ORDER BY id ASC'
        ).fetchall()
      )
      if invalidated:
        conn.execute(
          'UPDATE stage SET achievement_evidence_id = NULL, '
          'achieved_at = NULL, updated_at = ? '
          'WHERE achievement_evidence_id IS NOT NULL',
          (ts,),
        )
    _update_cols(conn, 'project', 1, updates, ts)
  return InvalidatedWrite(read_project(conn, root=root), invalidated)


def create_kind(
  conn: sqlite3.Connection,
  *,
  name: str,
  summary: str,
  requires_strategy: bool = True,
) -> KindRecord:
  parse_kind_name(name)
  require_substantive(summary, 'kind summary')
  with conn:
    try:
      conn.execute(
        'INSERT INTO task_kind (name, summary, requires_strategy) '
        'VALUES (?, ?, ?)',
        (name, summary, int(requires_strategy)),
      )
    except sqlite3.IntegrityError as exc:
      raise ProjectError(f'Task kind already exists: {name!r}') from exc
    row = resolve_kind(conn, name)
  return map_kind_record(row)


def update_kind(
  conn: sqlite3.Connection,
  name: str,
  *,
  summary: str | None = None,
  requires_strategy: bool | None = None,
) -> KindRecord:
  if summary is not None:
    require_substantive(summary, 'kind summary')
  with conn:
    row = require_row(
      conn,
      f'SELECT {TASK_KIND_COLS} FROM task_kind WHERE name = ?',
      (name,),
      f'Task kind not found: {name!r}',
    )
    if summary is None and requires_strategy is None:
      return map_kind_record(row)
    if requires_strategy is True:
      active_stage = conn.execute(
        'SELECT s.strategy FROM task t '
        'JOIN stage s ON s.id = t.stage_id '
        "WHERE t.status = 'active' AND t.kind = ? LIMIT 1",
        (name,),
      ).fetchone()
      if active_stage is not None and not is_substantive(
        str(active_stage['strategy'])
      ):
        raise ProjectError(
          'Active task stage strategy must be substantive'
        )
    updates: list[tuple[str, object]] = []
    if summary is not None:
      updates.append(('summary', summary))
    if requires_strategy is not None:
      updates.append(('requires_strategy', int(requires_strategy)))
    cols = ', '.join(f'{k} = ?' for k, _ in updates)
    conn.execute(
      f'UPDATE task_kind SET {cols} WHERE name = ?',
      (*(v for _, v in updates), name),
    )
    row = resolve_kind(conn, name)
  return map_kind_record(row)


def create_stage(
  conn: sqlite3.Connection,
  *,
  name: str,
  outcome: str,
  strategy: str = '',
  purpose: str = '',
  entry_conditions: str = '',
  exit_evidence: str = '',
  position: int | None = None,
  dependencies: Sequence[StageRef] = (),
  now: int | None = None,
) -> StageView:
  _validate_stage_name(name)
  require_substantive(outcome, 'stage outcome')
  ts = _now(now)
  with conn:
    dep_ids = list(
      dict.fromkeys(
        int(resolve_stage(conn, r)['id']) for r in dependencies
      )
    )
    pos = (
      int(
        conn.execute(
          'SELECT COALESCE(MAX(position), 0) + 1 FROM stage'
        ).fetchone()[0]
      )
      if position is None
      else position
    )
    try:
      cur = conn.execute(
        'INSERT INTO stage (name, outcome, strategy, purpose, '
        'entry_conditions, exit_evidence, position, created_at, '
        'updated_at) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)',
        (
          name,
          outcome,
          strategy,
          purpose,
          entry_conditions,
          exit_evidence,
          pos,
          ts,
          ts,
        ),
      )
    except sqlite3.IntegrityError as exc:
      raise ProjectError(f'Stage already exists: {name!r}') from exc
    sid = _require_lastrowid(cur, 'stage')
    for did in dep_ids:
      conn.execute(
        'INSERT INTO stage_dependency (stage_id, dependency_id) '
        'VALUES (?, ?)',
        (sid, did),
      )
  return get_stage_view(conn, sid)


def update_stage(
  conn: sqlite3.Connection,
  stage_ref: StageRef,
  *,
  name: str | None = None,
  outcome: str | None = None,
  strategy: str | None = None,
  purpose: str | None = None,
  entry_conditions: str | None = None,
  exit_evidence: str | None = None,
  position: int | None = None,
  now: int | None = None,
) -> InvalidatedWrite[StageView]:
  ts = _now(now)
  if name is not None:
    _validate_stage_name(name)
  if outcome is not None:
    require_substantive(outcome, 'stage outcome')
  updates: dict[str, object] = {
    k: v
    for k, v in (
      ('name', name),
      ('outcome', outcome),
      ('strategy', strategy),
      ('purpose', purpose),
      ('entry_conditions', entry_conditions),
      ('exit_evidence', exit_evidence),
      ('position', position),
    )
    if v is not None
  }
  invalidated: tuple[int, ...] = ()
  with conn:
    row = resolve_stage(conn, stage_ref)
    sid = int(row['id'])
    if not updates:
      return InvalidatedWrite(get_stage_view(conn, sid))
    if strategy is not None and not is_substantive(strategy):
      if row_exists(
        conn,
        'SELECT 1 FROM task t '
        'JOIN task_kind k ON k.name = t.kind '
        "WHERE t.stage_id = ? AND t.status = 'active' "
        'AND k.requires_strategy = 1 LIMIT 1',
        (sid,),
      ):
        raise ProjectError(
          'Active task stage strategy must remain substantive'
        )
    if any(
      k in updates and updates[k] != row[k]
      for k in ('outcome', 'exit_evidence')
    ):
      invalidated = _invalidate_stage_achievement(conn, sid, ts)
    try:
      _update_cols(conn, 'stage', sid, updates, ts)
    except sqlite3.IntegrityError as exc:
      raise ProjectError(f'Stage name conflict: {name!r}') from exc
  return InvalidatedWrite(get_stage_view(conn, sid), invalidated)


def add_stage_dependency(
  conn: sqlite3.Connection,
  stage_ref: StageRef,
  dep_ref: StageRef,
  *,
  now: int | None = None,
) -> InvalidatedWrite[StageView]:
  ts = _now(now)
  invalidated: tuple[int, ...] = ()
  with conn:
    sid = int(resolve_stage(conn, stage_ref)['id'])
    did = int(resolve_stage(conn, dep_ref)['id'])
    if sid == did:
      raise ProjectError('Stage cannot depend on itself')
    deps, _ = stage_dependency_maps(conn)
    if did in deps.get(sid, ()):
      raise ProjectError('Stage dependency already exists')
    if sid in transitive_reach(deps, did):
      raise ProjectError('Stage dependency would create a cycle')
    if get_stage_view(conn, did).status != 'achieved':
      if row_exists(
        conn,
        'SELECT 1 FROM task '
        "WHERE stage_id = ? AND status = 'active' LIMIT 1",
        (sid,),
      ):
        raise ProjectError(
          'Cannot add unachieved dependency to a stage with an active task'
        )
      invalidated = _invalidate_stage_achievement(conn, sid, ts)
    conn.execute(
      'INSERT INTO stage_dependency (stage_id, dependency_id) '
      'VALUES (?, ?)',
      (sid, did),
    )
  return InvalidatedWrite(get_stage_view(conn, sid), invalidated)


def remove_stage_dependency(
  conn: sqlite3.Connection, stage_ref: StageRef, dep_ref: StageRef
) -> StageView:
  with conn:
    sid = int(resolve_stage(conn, stage_ref)['id'])
    did = int(resolve_stage(conn, dep_ref)['id'])
    if row_exists(
      conn,
      'SELECT 1 FROM task '
      "WHERE stage_id = ? AND status = 'active' LIMIT 1",
      (sid,),
    ):
      raise ProjectError('Cannot remove dependency while stage is active')
    cur = conn.execute(
      'DELETE FROM stage_dependency '
      'WHERE stage_id = ? AND dependency_id = ?',
      (sid, did),
    )
    if cur.rowcount == 0:
      raise ProjectError('Stage dependency does not exist')
  return get_stage_view(conn, sid)


def achieve_stage(
  conn: sqlite3.Connection,
  stage_ref: StageRef,
  evidence_id: int,
  *,
  now: int | None = None,
) -> StageView:
  require_positive_id(evidence_id, 'Evidence ID')
  ts = _now(now)
  with conn:
    proj = require_row(
      conn,
      f'SELECT {PROJECT_COLS} FROM project WHERE id = 1',
      (),
      'Project row missing',
    )
    if not is_charter_complete(proj):
      raise ProjectError('Charter must be complete to achieve stage')
    stage = resolve_stage(conn, stage_ref)
    sid = int(stage['id'])
    if stage['achievement_evidence_id'] is not None:
      raise ProjectError('Stage is already achieved')
    if not all(
      is_substantive(str(stage[c]))
      for c in ('name', 'outcome', 'exit_evidence')
    ):
      raise ProjectError(
        'Stage name, outcome, and exit evidence must be substantive'
      )
    stages = {s.id: s for s in list_stages(conn)}
    for dep_id in transitive_reach(
      {s.id: s.dependencies for s in stages.values()}, sid
    ):
      if stages[dep_id].status != 'achieved':
        raise ProjectError(f'Stage dependency {dep_id} is not achieved')
    tasks = conn.execute(
      'SELECT status, completed_at FROM task WHERE stage_id = ?', (sid,)
    ).fetchall()
    if any(t['status'] in ('pending', 'active', 'blocked') for t in tasks):
      raise ProjectError('Stage still has open tasks')
    completed = [t for t in tasks if t['status'] == 'completed']
    if not completed:
      raise ProjectError('Stage requires at least one completed task')
    if any(t['completed_at'] is None for t in completed):
      raise ProjectError('Completed task is missing completion timestamp')
    if any(int(t['completed_at']) > ts for t in completed):
      raise ProjectError('Achievement cannot precede completed task work')
    ev = require_row(
      conn,
      f'SELECT {EVIDENCE_COLS} FROM evidence WHERE id = ?',
      (evidence_id,),
      f'Evidence not found: {evidence_id}',
    )
    if ev['stage_id'] != sid:
      raise ProjectError('Evidence does not belong to this stage')
    if not is_substantive(str(ev['claim'])):
      raise ProjectError('Achievement evidence claim must be substantive')
    if int(ev['captured_at']) > ts:
      raise ProjectError(
        'Achievement time cannot precede evidence capture'
      )
    conn.execute(
      'UPDATE stage SET achievement_evidence_id = ?, achieved_at = ?, '
      'updated_at = ? WHERE id = ?',
      (evidence_id, ts, ts, sid),
    )
  return get_stage_view(conn, sid)


def create_goal(
  conn: sqlite3.Connection,
  *,
  text: str,
  stages: Sequence[StageRef],
  now: int | None = None,
) -> GoalActivation:
  require_substantive(text, 'goal text')
  if len(text) > 4000 or '\x00' in text:
    raise ProjectError('Goal text exceeds 4000 chars or contains NUL')
  if not stages:
    raise ProjectError('Goal must reference at least one stage')
  ts = _now(now)
  with conn:
    stage_ids = list(
      dict.fromkeys(int(resolve_stage(conn, r)['id']) for r in stages)
    )
    cur = conn.execute(
      'INSERT INTO goal (text, status, status_reason, created_at, '
      "started_at, updated_at) VALUES (?, 'pending', '', ?, ?, ?)",
      (text, ts, ts, ts),
    )
    gid = _require_lastrowid(cur, 'goal')
    handoff = _set_goal_active(conn, gid, ts)
    for sid in stage_ids:
      conn.execute(
        'INSERT INTO goal_stage (goal_id, stage_id) VALUES (?, ?)',
        (gid, sid),
      )
  return GoalActivation(
    goal=get_goal_view(conn, gid),
    deferred_goal_id=handoff.deferred_goal_id,
    deferred_task_id=handoff.deferred_task_id,
  )


def activate_goal(
  conn: sqlite3.Connection,
  goal_ref: GoalRef | str,
  *,
  now: int | None = None,
) -> GoalActivation:
  ts = _now(now)
  with conn:
    row = resolve_goal(conn, goal_ref)
    if row['status'] != 'pending':
      raise ProjectError('Only pending goals can be activated')
    gid = int(row['id'])
    handoff = _set_goal_active(conn, gid, ts)
  return GoalActivation(
    goal=get_goal_view(conn, gid),
    deferred_goal_id=handoff.deferred_goal_id,
    deferred_task_id=handoff.deferred_task_id,
  )


def achieve_goal(
  conn: sqlite3.Connection,
  goal_ref: GoalRef | str = 'active',
  *,
  now: int | None = None,
) -> GoalView:
  ts = _now(now)
  with conn:
    row = resolve_goal(conn, goal_ref)
    gid = int(row['id'])
    if row['status'] != 'active':
      raise ProjectError('Only an active goal can be achieved')
    if ts < int(row['started_at']):
      raise ProjectError('Goal achievement time cannot precede start time')
    if row_exists(
      conn, "SELECT 1 FROM task WHERE status = 'active' LIMIT 1"
    ):
      raise ProjectError('Cannot achieve goal while a task is active')
    if row_exists(
      conn,
      'SELECT 1 FROM blocker '
      "WHERE goal_id = ? AND task_id IS NULL AND status = 'open' LIMIT 1",
      (gid,),
    ):
      raise ProjectError('Cannot achieve goal with open goal blockers')
    evs = conn.execute(
      'SELECT claim, captured_at FROM evidence WHERE goal_id = ?', (gid,)
    ).fetchall()
    if not evs:
      raise ProjectError('Goal achievement requires goal-linked evidence')
    if any(not is_substantive(str(e['claim'])) for e in evs):
      raise ProjectError('Goal-linked evidence claims must be substantive')
    if any(int(e['captured_at']) > ts for e in evs):
      raise ProjectError('Goal achievement time cannot precede evidence')
    conn.execute(
      "UPDATE goal SET status = 'achieved', status_reason = '', "
      'achieved_at = ?, updated_at = ? WHERE id = ?',
      (ts, ts, gid),
    )
  return get_goal_view(conn, gid)


def block_goal(
  conn: sqlite3.Connection,
  goal_ref: GoalRef | str = 'active',
  *,
  description: str,
  required: str,
  impact: str = '',
  attempts: str = '',
  now: int | None = None,
) -> BlockedResult[GoalView]:
  gid = int(resolve_goal(conn, goal_ref)['id'])
  blocker = create_blocker(
    conn,
    description=description,
    required=required,
    goal=gid,
    impact=impact,
    attempts=attempts,
    now=now,
  )
  return BlockedResult(get_goal_view(conn, gid), blocker.id)


def cancel_goal(
  conn: sqlite3.Connection,
  goal_ref: GoalRef | str = 'active',
  *,
  reason: str = '',
  now: int | None = None,
) -> GoalView:
  ts = _now(now)
  with conn:
    row = resolve_goal(conn, goal_ref)
    if row['status'] in ('achieved', 'cancelled'):
      raise ProjectError('Terminal goal cannot be cancelled')
    gid = int(row['id'])
    if row_exists(
      conn,
      "SELECT 1 FROM task WHERE goal_id = ? AND status = 'active' LIMIT 1",
      (gid,),
    ):
      raise ProjectError(
        'Cannot cancel goal while a linked task is active'
      )
    conn.execute(
      "UPDATE blocker SET status = 'withdrawn', resolved_at = ?, "
      "resolution = 'Goal cancelled' "
      "WHERE goal_id = ? AND task_id IS NULL AND status = 'open'",
      (ts, gid),
    )
    conn.execute(
      "UPDATE goal SET status = 'cancelled', status_reason = ?, "
      'updated_at = ? WHERE id = ?',
      (reason, ts, gid),
    )
  return get_goal_view(conn, gid)


def create_task(
  conn: sqlite3.Connection,
  *,
  title: str,
  stage: StageRef | None = None,
  goal: GoalRef | None = None,
  kind: str | None = None,
  purpose: str = '',
  scope: str = '',
  exclusions: str = '',
  result: str = '',
  completion_evidence: str = '',
  priority: int = 0,
  dependencies: Sequence[int] = (),
  tags: Sequence[str] = (),
  now: int | None = None,
) -> InvalidatedWrite[TaskView]:
  require_substantive(title, 'task title')
  cleaned = _clean_tags(tags)
  ts = _now(now)
  invalidated: tuple[int, ...] = ()
  with conn:
    sid = (
      int(resolve_stage(conn, stage)['id']) if stage is not None else None
    )
    gid = int(resolve_goal(conn, goal)['id']) if goal is not None else None
    if kind is not None:
      resolve_kind(conn, kind)
    dep_ids = list(
      dict.fromkeys(int(resolve_task(conn, d)['id']) for d in dependencies)
    )
    if sid is not None:
      invalidated = _invalidate_stage_achievement(conn, sid, ts)
    cur = conn.execute(
      'INSERT INTO task (goal_id, stage_id, kind, title, purpose, scope, '
      'exclusions, result, completion_evidence, status, priority, '
      'created_at, updated_at) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, '
      "'pending', ?, ?, ?)",
      (
        gid,
        sid,
        kind,
        title,
        purpose,
        scope,
        exclusions,
        result,
        completion_evidence,
        priority,
        ts,
        ts,
      ),
    )
    tid = _require_lastrowid(cur, 'task')
    for did in dep_ids:
      conn.execute(
        'INSERT INTO task_dependency (task_id, dependency_id) '
        'VALUES (?, ?)',
        (tid, did),
      )
    for tag in cleaned:
      conn.execute(
        'INSERT INTO task_tag (task_id, tag) VALUES (?, ?)', (tid, tag)
      )
  return InvalidatedWrite(get_task_view(conn, tid), invalidated)


def update_task(
  conn: sqlite3.Connection,
  task_id: int,
  *,
  title: str | None = None,
  stage: StageRef | None = None,
  goal: GoalRef | None = None,
  clear_goal: bool = False,
  kind: str | None = None,
  purpose: str | None = None,
  scope: str | None = None,
  exclusions: str | None = None,
  result: str | None = None,
  completion_evidence: str | None = None,
  priority: int | None = None,
  now: int | None = None,
) -> InvalidatedWrite[TaskView]:
  if goal is not None and clear_goal:
    raise ProjectError('Cannot combine --goal and --no-goal')
  if title is not None:
    require_substantive(title, 'task title')
  ts = _now(now)
  invalidated: set[int] = set()
  with conn:
    row = resolve_task(conn, task_id)
    old_sid = int(row['stage_id']) if row['stage_id'] is not None else None
    old_gid = int(row['goal_id']) if row['goal_id'] is not None else None
    new_sid = (
      int(resolve_stage(conn, stage)['id'])
      if stage is not None
      else old_sid
    )
    new_gid = (
      None
      if clear_goal
      else (
        int(resolve_goal(conn, goal)['id'])
        if goal is not None
        else old_gid
      )
    )
    updates: dict[str, object] = {}
    if stage is not None:
      updates['stage_id'] = new_sid
    if goal is not None or clear_goal:
      updates['goal_id'] = new_gid
    if kind is not None:
      resolve_kind(conn, kind)
      updates['kind'] = kind
    for col, val in (
      ('title', title),
      ('purpose', purpose),
      ('scope', scope),
      ('exclusions', exclusions),
      ('result', result),
      ('completion_evidence', completion_evidence),
      ('priority', priority),
    ):
      if val is not None:
        updates[col] = val
    if not updates:
      return InvalidatedWrite(get_task_view(conn, task_id))
    for b in conn.execute(
      'SELECT stage_id, goal_id FROM blocker '
      "WHERE task_id = ? AND status = 'open'",
      (task_id,),
    ):
      if b['stage_id'] is not None and new_sid != b['stage_id']:
        raise ProjectError('Open blocker requires existing stage')
      if b['goal_id'] is not None and new_gid != b['goal_id']:
        raise ProjectError('Open blocker requires existing goal')
    if row['status'] == 'active':
      for col in TASK_PROSE_FIELDS:
        val = updates.get(col, row[col])
        if not isinstance(val, str) or not is_substantive(val):
          raise ProjectError(
            f'Active task {TASK_PROSE_FIELD_LABELS[col]} '
            'must remain substantive'
          )
      if new_sid is None:
        raise ProjectError('Active task must belong to a stage')
      stages = {s.id: s for s in list_stages(conn)}
      st = stages[new_sid]
      if not (is_substantive(st.name) and is_substantive(st.outcome)):
        raise ProjectError(
          'Active task stage must have substantive name and outcome'
        )
      for dep_id in transitive_reach(
        {s.id: s.dependencies for s in stages.values()}, new_sid
      ):
        if stages[dep_id].status != 'achieved':
          raise ProjectError(f'Stage dependency {dep_id} is not achieved')
      eff_kind = updates.get('kind', row['kind'])
      if eff_kind is None:
        raise ProjectError('Active task must have a kind')
      krow = resolve_kind(conn, str(eff_kind))
      if krow['requires_strategy'] == 1 and not is_substantive(
        st.strategy
      ):
        raise ProjectError(
          'Active task stage must have substantive strategy'
        )
      if new_gid is not None:
        g = require_row(
          conn,
          'SELECT status FROM goal WHERE id = ?',
          (new_gid,),
          f'Goal not found: {new_gid}',
        )
        if g['status'] != 'active':
          raise ProjectError('Active task goal must be active')
    if new_sid != old_sid:
      if new_sid is not None:
        stage_ach = require_row(
          conn,
          'SELECT achievement_evidence_id, achieved_at FROM stage '
          'WHERE id = ?',
          (new_sid,),
          f'Stage not found: {new_sid}',
        )
        ach_ev = stage_ach['achievement_evidence_id']
        ach = stage_ach['achieved_at']
        comp = row['completed_at']
        if row['status'] in ('pending', 'active', 'blocked') or (
          row['status'] == 'completed'
          and (ach_ev is not None or ach is not None)
          and (ach is None or comp is None or int(comp) > int(ach))
        ):
          invalidated.update(
            _invalidate_stage_achievement(
              conn, new_sid, ts, exclude_task_id=task_id
            )
          )
      if old_sid is not None and not row_exists(
        conn,
        'SELECT 1 FROM task WHERE stage_id = ? AND id != ? '
        "AND status = 'completed' LIMIT 1",
        (old_sid, task_id),
      ):
        invalidated.update(
          _invalidate_stage_achievement(
            conn, old_sid, ts, exclude_task_id=task_id
          )
        )
    _update_cols(conn, 'task', task_id, updates, ts)
  return InvalidatedWrite(
    get_task_view(conn, task_id), tuple(sorted(invalidated))
  )


def add_task_dependency(
  conn: sqlite3.Connection,
  task_id: int,
  dependency_id: int,
) -> TaskView:
  with conn:
    trow = resolve_task(conn, task_id)
    resolve_task(conn, dependency_id)
    if task_id == dependency_id:
      raise ProjectError('Task cannot depend on itself')
    deps, _ = task_dependency_maps(conn)
    if dependency_id in deps.get(task_id, ()):
      raise ProjectError('Task dependency already exists')
    if task_id in transitive_reach(deps, dependency_id):
      raise ProjectError('Task dependency cycle detected')
    if trow['status'] in ('active', 'completed'):
      prereqs = {dependency_id, *transitive_reach(deps, dependency_id)}
      marks = ','.join('?' for _ in prereqs)
      if row_exists(
        conn,
        f'SELECT 1 FROM task WHERE id IN ({marks}) '
        "AND status != 'completed' LIMIT 1",
        tuple(prereqs),
      ):
        raise ProjectError(
          'Cannot add incomplete dependency to active or completed task'
        )
    conn.execute(
      'INSERT INTO task_dependency (task_id, dependency_id) VALUES (?, ?)',
      (task_id, dependency_id),
    )
  return get_task_view(conn, task_id)


def remove_task_dependency(
  conn: sqlite3.Connection,
  task_id: int,
  dependency_id: int,
) -> TaskView:
  with conn:
    trow = resolve_task(conn, task_id)
    resolve_task(conn, dependency_id)
    if trow['status'] == 'active':
      raise ProjectError('Cannot remove dependency from active task')
    cur = conn.execute(
      'DELETE FROM task_dependency '
      'WHERE task_id = ? AND dependency_id = ?',
      (task_id, dependency_id),
    )
    if cur.rowcount == 0:
      raise ProjectError('Task dependency does not exist')
  return get_task_view(conn, task_id)


def activate_task(
  conn: sqlite3.Connection,
  task_id: int,
  *,
  kind: str | None = None,
  now: int | None = None,
) -> TaskActivation:
  ts = _now(now)
  deferred_task_id: int | None = None
  with conn:
    row = resolve_task(conn, task_id)
    unmet = task_unmet_gates(conn, row, kind_override=kind)
    if unmet:
      if len(unmet) == 1:
        raise ProjectError(unmet[0])
      details = '\n'.join(f'- {reason}' for reason in unmet)
      raise ProjectError(
        f'Task {task_id} is not ready for activation:\n{details}'
      )
    if kind is not None:
      conn.execute(
        'UPDATE task SET kind = ?, updated_at = ? WHERE id = ?',
        (kind, ts, task_id),
      )
    old = conn.execute(
      "SELECT id FROM task WHERE status = 'active' AND id != ?", (task_id,)
    ).fetchone()
    if old is not None:
      deferred_task_id = int(old['id'])
      conn.execute(
        "UPDATE task SET status = 'pending', updated_at = ? WHERE id = ?",
        (ts, deferred_task_id),
      )
      _append_log(
        conn,
        deferred_task_id,
        'handoff',
        f'Deferred for task {task_id}',
        ts,
      )
    conn.execute(
      "UPDATE task SET status = 'active', "
      'started_at = COALESCE(started_at, ?), updated_at = ? WHERE id = ?',
      (ts, ts, task_id),
    )
    _append_log(conn, task_id, 'started', 'Task activated', ts)
  return TaskActivation(
    task=get_task_view(conn, task_id), deferred_task_id=deferred_task_id
  )


def complete_task(
  conn: sqlite3.Connection, task_id: int, *, now: int | None = None
) -> TaskView:
  ts = _now(now)
  with conn:
    row = resolve_task(conn, task_id)
    if row['status'] != 'active':
      raise ProjectError('Only an active task can be completed')
    if row['started_at'] is None:
      raise ProjectError('Active task is missing start timestamp')
    if ts < int(row['started_at']):
      raise ProjectError('Completion time cannot precede task start time')
    conn.execute(
      "UPDATE task SET status = 'completed', completed_at = ?, "
      'updated_at = ? WHERE id = ?',
      (ts, ts, task_id),
    )
    _append_log(conn, task_id, 'completed', 'Task completed', ts)
  return get_task_view(conn, task_id)


def block_task(
  conn: sqlite3.Connection,
  task_id: int,
  *,
  description: str,
  required: str,
  impact: str = '',
  attempts: str = '',
  now: int | None = None,
) -> BlockedResult[TaskView]:
  blocker = create_blocker(
    conn,
    description=description,
    required=required,
    task_id=task_id,
    impact=impact,
    attempts=attempts,
    now=now,
  )
  return BlockedResult(get_task_view(conn, task_id), blocker.id)


def reopen_task(
  conn: sqlite3.Connection, task_id: int, *, now: int | None = None
) -> InvalidatedWrite[TaskView]:
  ts = _now(now)
  invalidated: tuple[int, ...] = ()
  with conn:
    row = resolve_task(conn, task_id)
    if row['status'] not in ('completed', 'cancelled'):
      raise ProjectError(
        'Only completed or cancelled tasks can be reopened'
      )
    if row['status'] == 'completed':
      _, rev = task_dependency_maps(conn)
      dependents = transitive_reach(rev, task_id)
      if dependents:
        marks = ','.join('?' for _ in dependents)
        if row_exists(
          conn,
          f"SELECT 1 FROM task WHERE status = 'active' "
          f'AND id IN ({marks}) LIMIT 1',
          tuple(dependents),
        ):
          raise ProjectError(
            'Cannot reopen task required by active dependent task'
          )
    if row['stage_id'] is not None:
      invalidated = _invalidate_stage_achievement(
        conn, int(row['stage_id']), ts
      )
    conn.execute(
      "UPDATE task SET status = 'pending', completed_at = NULL, "
      'updated_at = ? WHERE id = ?',
      (ts, task_id),
    )
    _append_log(conn, task_id, 'reopened', 'Task reopened', ts)
  return InvalidatedWrite(get_task_view(conn, task_id), invalidated)


def cancel_task(
  conn: sqlite3.Connection, task_id: int, *, now: int | None = None
) -> TaskView:
  ts = _now(now)
  with conn:
    row = resolve_task(conn, task_id)
    if row['status'] not in ('pending', 'active', 'blocked'):
      raise ProjectError('Terminal task cannot be cancelled')
    conn.execute(
      "UPDATE blocker SET status = 'withdrawn', resolved_at = ?, "
      "resolution = 'Task cancelled' "
      "WHERE task_id = ? AND status = 'open'",
      (ts, task_id),
    )
    conn.execute(
      "UPDATE task SET status = 'cancelled', updated_at = ? WHERE id = ?",
      (ts, task_id),
    )
    _append_log(conn, task_id, 'cancelled', 'Task cancelled', ts)
  return get_task_view(conn, task_id)


def add_task_tags(
  conn: sqlite3.Connection, task_id: int, tags: Sequence[str]
) -> TaskView:
  cleaned = _clean_tags(tags)
  with conn:
    resolve_task(conn, task_id)
    for tag in cleaned:
      conn.execute(
        'INSERT OR IGNORE INTO task_tag (task_id, tag) VALUES (?, ?)',
        (task_id, tag),
      )
  return get_task_view(conn, task_id)


def remove_task_tags(
  conn: sqlite3.Connection, task_id: int, tags: Sequence[str]
) -> TaskView:
  cleaned = [t.strip() for t in tags if t.strip()]
  with conn:
    resolve_task(conn, task_id)
    for tag in cleaned:
      conn.execute(
        'DELETE FROM task_tag WHERE task_id = ? AND tag = ?',
        (task_id, tag),
      )
  return get_task_view(conn, task_id)


def append_task_log(
  conn: sqlite3.Connection,
  task_id: int,
  message: str,
  *,
  kind: str = 'note',
  now: int | None = None,
) -> TaskLog:
  require_substantive(kind, 'task log kind')
  require_substantive(message, 'log message')
  ts = _now(now)
  with conn:
    resolve_task(conn, task_id)
    return _append_log(conn, task_id, kind, message, ts)


def create_blocker(
  conn: sqlite3.Connection,
  *,
  description: str,
  required: str,
  task_id: int | None = None,
  goal: GoalRef | None = None,
  stage: StageRef | None = None,
  impact: str = '',
  attempts: str = '',
  now: int | None = None,
) -> BlockerRecord:
  require_substantive(description, 'blocker description')
  require_substantive(required, 'blocker required decision or capability')
  ts = _now(now)
  with conn:
    if task_id is not None:
      trow = resolve_task(conn, task_id)
      if trow['status'] not in ('pending', 'active', 'blocked'):
        raise ProjectError('Cannot block a completed or cancelled task')
      gid, sid, _ = _resolve_record_context(conn, task_id, stage, goal)
      conn.execute(
        "UPDATE task SET status = 'blocked', updated_at = ? WHERE id = ?",
        (ts, task_id),
      )
      _append_log(conn, task_id, 'blocked', description, ts)
    elif goal is not None:
      grow = resolve_goal(conn, goal)
      if grow['status'] not in ('active', 'blocked'):
        raise ProjectError('Only an active or blocked goal can be blocked')
      gid = int(grow['id'])
      if grow['status'] == 'active' and row_exists(
        conn,
        'SELECT 1 FROM task WHERE goal_id = ? '
        "AND status = 'active' LIMIT 1",
        (gid,),
      ):
        raise ProjectError(
          'Cannot block goal while a linked task is active'
        )
      sid = (
        int(resolve_stage(conn, stage)['id'])
        if stage is not None
        else None
      )
      if sid is not None and not row_exists(
        conn,
        'SELECT 1 FROM goal_stage WHERE goal_id = ? AND stage_id = ?',
        (gid, sid),
      ):
        raise ProjectError('Blocker stage does not belong to target goal')
      conn.execute(
        "UPDATE goal SET status = 'blocked', status_reason = ?, "
        'updated_at = ? WHERE id = ?',
        (description, ts, gid),
      )
    else:
      raise ProjectError('Blocker must target a task or goal')
    cur = conn.execute(
      'INSERT INTO blocker (goal_id, stage_id, task_id, description, '
      'impact, attempts, required, status, opened_at) '
      "VALUES (?, ?, ?, ?, ?, ?, ?, 'open', ?)",
      (gid, sid, task_id, description, impact, attempts, required, ts),
    )
    bid = _require_lastrowid(cur, 'blocker')
    row = require_row(
      conn,
      f'SELECT {BLOCKER_COLS} FROM blocker WHERE id = ?',
      (bid,),
      f'Blocker not found: {bid}',
    )
  return map_blocker_record(row)


def resolve_blocker(
  conn: sqlite3.Connection,
  blocker_id: int,
  *,
  resolution: str,
  now: int | None = None,
) -> BlockerResolution:
  require_positive_id(blocker_id, 'Blocker ID')
  require_substantive(resolution, 'blocker resolution')
  ts = _now(now)
  unblocked_task_id: int | None = None
  reactivated_goal_id: int | None = None
  handoff = GoalHandoff()
  with conn:
    brow = require_row(
      conn,
      f'SELECT {BLOCKER_COLS} FROM blocker WHERE id = ?',
      (blocker_id,),
      f'Blocker not found: {blocker_id}',
    )
    if brow['status'] != 'open':
      raise ProjectError('Only an open blocker can be resolved')
    conn.execute(
      "UPDATE blocker SET status = 'resolved', resolved_at = ?, "
      'resolution = ? WHERE id = ?',
      (ts, resolution, blocker_id),
    )
    if brow['task_id'] is not None:
      tid = int(brow['task_id'])
      if (
        not row_exists(
          conn,
          'SELECT 1 FROM blocker '
          "WHERE task_id = ? AND status = 'open' LIMIT 1",
          (tid,),
        )
        and resolve_task(conn, tid)['status'] == 'blocked'
      ):
        conn.execute(
          "UPDATE task SET status = 'pending', updated_at = ? "
          'WHERE id = ?',
          (ts, tid),
        )
        _append_log(conn, tid, 'unblocked', resolution, ts)
        unblocked_task_id = tid
    elif brow['goal_id'] is not None:
      gid = int(brow['goal_id'])
      if (
        not row_exists(
          conn,
          'SELECT 1 FROM blocker WHERE goal_id = ? '
          "AND task_id IS NULL AND status = 'open' LIMIT 1",
          (gid,),
        )
        and resolve_goal(conn, gid)['status'] == 'blocked'
      ):
        handoff = _set_goal_active(conn, gid, ts)
        reactivated_goal_id = gid
    updated = require_row(
      conn,
      f'SELECT {BLOCKER_COLS} FROM blocker WHERE id = ?',
      (blocker_id,),
      f'Blocker not found: {blocker_id}',
    )
  return BlockerResolution(
    blocker=map_blocker_record(updated),
    unblocked_task_id=unblocked_task_id,
    reactivated_goal_id=reactivated_goal_id,
    deferred_goal_id=handoff.deferred_goal_id,
    deferred_task_id=handoff.deferred_task_id,
  )


def create_decision(
  conn: sqlite3.Connection,
  *,
  summary: str,
  rationale: str = '',
  alternatives: str = '',
  consequences: str = '',
  task_id: int | None = None,
  stage: StageRef | None = None,
  goal: GoalRef | None = None,
  now: int | None = None,
) -> DecisionRecord:
  require_substantive(summary, 'decision summary')
  ts = _now(now)
  with conn:
    gid, sid, tid = _resolve_record_context(conn, task_id, stage, goal)
    cur = conn.execute(
      'INSERT INTO decision (goal_id, stage_id, task_id, summary, '
      'rationale, alternatives, consequences, decided_at) '
      'VALUES (?, ?, ?, ?, ?, ?, ?, ?)',
      (gid, sid, tid, summary, rationale, alternatives, consequences, ts),
    )
    did = _require_lastrowid(cur, 'decision')
    row = require_row(
      conn,
      f'SELECT {DECISION_COLS} FROM decision WHERE id = ?',
      (did,),
      f'Decision not found: {did}',
    )
  return map_decision_record(row)


def create_evidence(
  conn: sqlite3.Connection,
  *,
  claim: str,
  source: str = '',
  result: str = '',
  task_id: int | None = None,
  stage: StageRef | None = None,
  goal: GoalRef | None = None,
  now: int | None = None,
) -> EvidenceRecord:
  require_substantive(claim, 'evidence claim')
  ts = _now(now)
  with conn:
    gid, sid, tid = _resolve_record_context(conn, task_id, stage, goal)
    cur = conn.execute(
      'INSERT INTO evidence (goal_id, stage_id, task_id, claim, source, '
      'result, captured_at) VALUES (?, ?, ?, ?, ?, ?, ?)',
      (gid, sid, tid, claim, source, result, ts),
    )
    eid = _require_lastrowid(cur, 'evidence')
    row = require_row(
      conn,
      f'SELECT {EVIDENCE_COLS} FROM evidence WHERE id = ?',
      (eid,),
      f'Evidence not found: {eid}',
    )
  return map_evidence_record(row)


def add_ref(
  conn: sqlite3.Connection,
  path: str,
  *,
  scope: str = '',
  description: str | None = None,
  required_reading: bool | None = None,
  stage: StageRef | None = None,
  task: int | None = None,
  root: Path | None = None,
) -> RefView:
  clean_path = parse_ref_path(path)
  clean_scope = parse_ref_scope(scope)
  clean_desc = (
    parse_ref_description(description) if description is not None else None
  )
  with conn:
    sid, t_row = resolve_ref_target(conn, stage=stage, task=task)
    tid = int(t_row['id']) if t_row is not None else None
    existing = conn.execute(
      'SELECT id, description, required_reading FROM ref '
      'WHERE stage_id IS ? AND task_id IS ? AND path = ? AND scope = ?',
      (sid, tid, clean_path, clean_scope),
    ).fetchone()
    if existing is not None:
      new_desc = (
        str(existing['description']) if clean_desc is None else clean_desc
      )
      new_req = (
        bool(existing['required_reading'])
        if required_reading is None
        else required_reading
      )
      conn.execute(
        'UPDATE ref SET description = ?, required_reading = ? '
        'WHERE id = ?',
        (new_desc, int(new_req), int(existing['id'])),
      )
    else:
      new_desc = '' if clean_desc is None else clean_desc
      new_req = False if required_reading is None else required_reading
      pos = int(
        conn.execute(
          'SELECT COALESCE(MAX(position), 0) + 1 FROM ref '
          'WHERE stage_id IS ? AND task_id IS ?',
          (sid, tid),
        ).fetchone()[0]
      )
      conn.execute(
        'INSERT INTO ref '
        '(stage_id, task_id, path, scope, description, required_reading, '
        'position) VALUES (?, ?, ?, ?, ?, ?, ?)',
        (sid, tid, clean_path, clean_scope, new_desc, int(new_req), pos),
      )
  return RefView(
    clean_path,
    clean_scope,
    new_desc,
    new_req,
    check_ref_missing(root, clean_path),
    (ref_level(sid, tid),),
  )


def remove_ref(
  conn: sqlite3.Connection,
  path: str,
  *,
  scope: str = '',
  stage: StageRef | None = None,
  task: int | None = None,
) -> tuple[str, str]:
  clean_path = parse_ref_path(path)
  clean_scope = parse_ref_scope(scope)
  with conn:
    sid, t_row = resolve_ref_target(conn, stage=stage, task=task)
    tid = int(t_row['id']) if t_row is not None else None
    cur = conn.execute(
      'DELETE FROM ref '
      'WHERE stage_id IS ? AND task_id IS ? AND path = ? AND scope = ?',
      (sid, tid, clean_path, clean_scope),
    )
    if cur.rowcount == 0:
      scope_part = f' [{clean_scope}]' if clean_scope else ''
      raise ProjectError(
        f'Ref entry not found: {clean_path!r}{scope_part}'
      )
  return clean_path, clean_scope
