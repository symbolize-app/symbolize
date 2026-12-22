from __future__ import annotations

import sqlite3
from collections.abc import Mapping, Sequence
from dataclasses import dataclass
from pathlib import Path

from proj.db import ProjectError, is_substantive
from proj.model import (
  CHARTER_FIELDS,
  TASK_PROSE_FIELD_LABELS,
  TASK_PROSE_FIELDS,
  BlockerFilter,
  BlockerRecord,
  DecisionRecord,
  EvidenceRecord,
  GoalDetails,
  GoalRef,
  GoalView,
  HandoffData,
  HandoffFocus,
  KindRecord,
  ProjectStatus,
  ProjectSummary,
  ProjectView,
  RefLevel,
  RefView,
  StageRef,
  StageStatus,
  StageView,
  TaskDetails,
  TaskLog,
  TaskStatus,
  TaskView,
  check_ref_missing,
  derive_project_status,
  derive_stage_status,
  parse_blocker_filter,
  parse_blocker_status,
  parse_goal_ref,
  parse_goal_status,
  parse_stage_ref,
  parse_task_status,
  resolve_ref_union,
)

HANDOFF_LIMIT = 5

PROJECT_COLS = (
  'name, objective, scope, non_goals, constraints_text, acceptance, '
  'summary, next_action, created_at, updated_at'
)
TASK_KIND_COLS = 'name, summary, requires_strategy'
STAGE_COLS = (
  'id, name, outcome, strategy, purpose, entry_conditions, '
  'exit_evidence, position, achievement_evidence_id, achieved_at, '
  'created_at, updated_at'
)
GOAL_COLS = (
  'id, text, status, status_reason, created_at, started_at, achieved_at, '
  'updated_at'
)
TASK_COLS = (
  'id, goal_id, stage_id, kind, title, purpose, scope, exclusions, '
  'result, completion_evidence, status, priority, created_at, started_at, '
  'completed_at, updated_at'
)
_TASK_ALIAS_COLS = ', '.join(f't.{c}' for c in TASK_COLS.split(', '))
TASK_LOG_COLS = 'id, task_id, occurred_at, kind, message'
BLOCKER_COLS = (
  'id, goal_id, stage_id, task_id, description, impact, attempts, '
  'required, status, opened_at, resolved_at, resolution'
)
DECISION_COLS = (
  'id, goal_id, stage_id, task_id, summary, rationale, alternatives, '
  'consequences, decided_at'
)
EVIDENCE_COLS = (
  'id, goal_id, stage_id, task_id, claim, source, result, captured_at'
)


def _opt_int(val: object) -> int | None:
  if val is None:
    return None
  if isinstance(val, int) and not isinstance(val, bool):
    return val
  raise ProjectError(f'Expected integer or NULL, got: {val!r}')


def _opt_str(val: object) -> str | None:
  if val is None:
    return None
  if isinstance(val, str):
    return val
  raise ProjectError(f'Expected string or NULL, got: {val!r}')


def row_exists(
  conn: sqlite3.Connection, sql: str, params: tuple[object, ...] = ()
) -> bool:
  return conn.execute(sql, params).fetchone() is not None


def require_row(
  conn: sqlite3.Connection,
  sql: str,
  params: tuple[object, ...],
  msg: str,
) -> sqlite3.Row:
  row = conn.execute(sql, params).fetchone()
  if row is None:
    raise ProjectError(msg)
  return row


def is_charter_complete(row: sqlite3.Row) -> bool:
  return all(is_substantive(str(row[col])) for col in CHARTER_FIELDS)


def transitive_reach(
  adj: Mapping[int, Sequence[int]], start: int
) -> set[int]:
  seen: set[int] = set()
  stack = list(adj.get(start, ()))
  while stack:
    node = stack.pop()
    if node not in seen:
      seen.add(node)
      stack.extend(adj.get(node, ()))
  return seen


def _dependency_maps(
  conn: sqlite3.Connection, table: str, id_col: str
) -> tuple[dict[int, tuple[int, ...]], dict[int, list[int]]]:
  deps: dict[int, list[int]] = {}
  rev: dict[int, list[int]] = {}
  for r in conn.execute(
    f'SELECT {id_col}, dependency_id FROM {table} '
    'ORDER BY dependency_id ASC'
  ):
    nid, did = int(r[id_col]), int(r['dependency_id'])
    deps.setdefault(nid, []).append(did)
    rev.setdefault(did, []).append(nid)
  return {k: tuple(v) for k, v in deps.items()}, rev


def stage_dependency_maps(
  conn: sqlite3.Connection,
) -> tuple[dict[int, tuple[int, ...]], dict[int, list[int]]]:
  return _dependency_maps(conn, 'stage_dependency', 'stage_id')


def task_dependency_maps(
  conn: sqlite3.Connection,
) -> tuple[dict[int, tuple[int, ...]], dict[int, list[int]]]:
  return _dependency_maps(conn, 'task_dependency', 'task_id')


def map_kind_record(r: sqlite3.Row) -> KindRecord:
  return KindRecord(
    name=str(r['name']),
    summary=str(r['summary']),
    requires_strategy=bool(r['requires_strategy']),
  )


def map_stage_view(
  r: sqlite3.Row, deps: tuple[int, ...], statuses: Sequence[TaskStatus]
) -> StageView:
  ach_id = _opt_int(r['achievement_evidence_id'])
  return StageView(
    id=int(r['id']),
    name=str(r['name']),
    outcome=str(r['outcome']),
    strategy=str(r['strategy']),
    purpose=str(r['purpose']),
    entry_conditions=str(r['entry_conditions']),
    exit_evidence=str(r['exit_evidence']),
    position=int(r['position']),
    status=derive_stage_status(statuses, ach_id is not None),
    dependencies=deps,
    achievement_evidence_id=ach_id,
    achieved_at=_opt_int(r['achieved_at']),
    created_at=int(r['created_at']),
    updated_at=int(r['updated_at']),
  )


def map_goal_view(r: sqlite3.Row, stages: tuple[int, ...]) -> GoalView:
  return GoalView(
    id=int(r['id']),
    text=str(r['text']),
    status=parse_goal_status(r['status']),
    status_reason=str(r['status_reason']),
    stages=stages,
    created_at=int(r['created_at']),
    started_at=int(r['started_at']),
    achieved_at=_opt_int(r['achieved_at']),
    updated_at=int(r['updated_at']),
  )


def map_task_view(
  r: sqlite3.Row, deps: tuple[int, ...], tags: tuple[str, ...]
) -> TaskView:
  return TaskView(
    id=int(r['id']),
    goal_id=_opt_int(r['goal_id']),
    stage_id=_opt_int(r['stage_id']),
    kind=_opt_str(r['kind']),
    title=str(r['title']),
    purpose=str(r['purpose']),
    scope=str(r['scope']),
    exclusions=str(r['exclusions']),
    result=str(r['result']),
    completion_evidence=str(r['completion_evidence']),
    status=parse_task_status(r['status']),
    priority=int(r['priority']),
    dependencies=deps,
    tags=tags,
    created_at=int(r['created_at']),
    started_at=_opt_int(r['started_at']),
    completed_at=_opt_int(r['completed_at']),
    updated_at=int(r['updated_at']),
  )


def map_task_log(r: sqlite3.Row) -> TaskLog:
  return TaskLog(
    id=int(r['id']),
    task_id=int(r['task_id']),
    occurred_at=int(r['occurred_at']),
    kind=str(r['kind']),
    message=str(r['message']),
  )


def map_blocker_record(r: sqlite3.Row) -> BlockerRecord:
  return BlockerRecord(
    id=int(r['id']),
    goal_id=_opt_int(r['goal_id']),
    stage_id=_opt_int(r['stage_id']),
    task_id=_opt_int(r['task_id']),
    description=str(r['description']),
    impact=str(r['impact']),
    attempts=str(r['attempts']),
    required=str(r['required']),
    status=parse_blocker_status(r['status']),
    opened_at=int(r['opened_at']),
    resolved_at=_opt_int(r['resolved_at']),
    resolution=str(r['resolution']),
  )


def map_decision_record(r: sqlite3.Row) -> DecisionRecord:
  return DecisionRecord(
    id=int(r['id']),
    goal_id=_opt_int(r['goal_id']),
    stage_id=_opt_int(r['stage_id']),
    task_id=_opt_int(r['task_id']),
    summary=str(r['summary']),
    rationale=str(r['rationale']),
    alternatives=str(r['alternatives']),
    consequences=str(r['consequences']),
    decided_at=int(r['decided_at']),
  )


def map_evidence_record(r: sqlite3.Row) -> EvidenceRecord:
  return EvidenceRecord(
    id=int(r['id']),
    goal_id=_opt_int(r['goal_id']),
    stage_id=_opt_int(r['stage_id']),
    task_id=_opt_int(r['task_id']),
    claim=str(r['claim']),
    source=str(r['source']),
    result=str(r['result']),
    captured_at=int(r['captured_at']),
  )


def _project_view_from_row(
  r: sqlite3.Row, status: ProjectStatus, refs: tuple[RefView, ...]
) -> ProjectView:
  return ProjectView(
    name=str(r['name']),
    status=status,
    objective=str(r['objective']),
    scope=str(r['scope']),
    non_goals=str(r['non_goals']),
    constraints_text=str(r['constraints_text']),
    acceptance=str(r['acceptance']),
    summary=str(r['summary']),
    next_action=str(r['next_action']),
    charter_complete=is_charter_complete(r),
    created_at=int(r['created_at']),
    updated_at=int(r['updated_at']),
    refs=refs,
  )


def resolve_kind(conn: sqlite3.Connection, name: str) -> sqlite3.Row:
  return require_row(
    conn,
    f'SELECT {TASK_KIND_COLS} FROM task_kind WHERE name = ?',
    (name,),
    f'Unknown task kind: {name!r}',
  )


def resolve_stage(conn: sqlite3.Connection, ref: StageRef) -> sqlite3.Row:
  parsed = parse_stage_ref(ref)
  col = 'id' if isinstance(parsed, int) else 'name'
  return require_row(
    conn,
    f'SELECT {STAGE_COLS} FROM stage WHERE {col} = ?',
    (parsed,),
    f'No stage: {ref!r}',
  )


def resolve_goal(
  conn: sqlite3.Connection, ref: GoalRef | str = 'active'
) -> sqlite3.Row:
  parsed = parse_goal_ref(ref)
  if parsed == 'active':
    return require_row(
      conn,
      f"SELECT {GOAL_COLS} FROM goal WHERE status = 'active'",
      (),
      'No active goal',
    )
  return require_row(
    conn,
    f'SELECT {GOAL_COLS} FROM goal WHERE id = ?',
    (parsed,),
    f'No goal: {parsed}',
  )


def require_positive_id(value: int, label: str) -> int:
  if isinstance(value, bool) or value <= 0:
    raise ProjectError(f'{label} must be a positive integer')
  return value


def resolve_task(conn: sqlite3.Connection, task_id: int) -> sqlite3.Row:
  require_positive_id(task_id, 'Task ID')
  return require_row(
    conn,
    f'SELECT {TASK_COLS} FROM task WHERE id = ?',
    (task_id,),
    f'No task: {task_id}',
  )


def resolve_ref_target(
  conn: sqlite3.Connection,
  *,
  stage: StageRef | None,
  task: int | None,
) -> tuple[int | None, sqlite3.Row | None]:
  if stage is not None and task is not None:
    raise ProjectError('Cannot combine stage and task ref scope')
  if stage is not None:
    return int(resolve_stage(conn, stage)['id']), None
  if task is not None:
    return None, resolve_task(conn, task)
  return None, None


def read_project_summary(conn: sqlite3.Connection) -> ProjectSummary:
  r = require_row(
    conn,
    f'SELECT {PROJECT_COLS} FROM project WHERE id = 1',
    (),
    'Project row missing',
  )
  statuses: list[StageStatus] = [s.status for s in list_stages(conn)]
  status = derive_project_status(statuses)
  return ProjectSummary(
    name=str(r['name']),
    status=status,
    objective=str(r['objective']),
    summary=str(r['summary']),
    next_action=str(r['next_action']),
    created_at=int(r['created_at']),
    updated_at=int(r['updated_at']),
  )


def read_project(
  conn: sqlite3.Connection, *, root: Path | None = None
) -> ProjectView:
  r = require_row(
    conn,
    f'SELECT {PROJECT_COLS} FROM project WHERE id = 1',
    (),
    'Project row missing',
  )
  statuses: list[StageStatus] = [s.status for s in list_stages(conn)]
  status = derive_project_status(statuses)
  return _project_view_from_row(
    r, status, tuple(list_refs(conn, root=root))
  )


def list_kinds(conn: sqlite3.Connection) -> list[KindRecord]:
  return [
    map_kind_record(r)
    for r in conn.execute(
      f'SELECT {TASK_KIND_COLS} FROM task_kind ORDER BY name ASC'
    )
  ]


def list_stages(conn: sqlite3.Connection) -> list[StageView]:
  deps, _ = stage_dependency_maps(conn)
  tasks_by_stage: dict[int, list[TaskStatus]] = {}
  for trow in conn.execute(
    'SELECT stage_id, status FROM task WHERE stage_id IS NOT NULL'
  ):
    tasks_by_stage.setdefault(int(trow['stage_id']), []).append(
      parse_task_status(trow['status'])
    )
  rows = conn.execute(
    f'SELECT {STAGE_COLS} FROM stage ORDER BY position ASC, id ASC'
  ).fetchall()
  return [
    map_stage_view(
      r, deps.get(int(r['id']), ()), tasks_by_stage.get(int(r['id']), ())
    )
    for r in rows
  ]


def get_stage_view(conn: sqlite3.Connection, stage_id: int) -> StageView:
  row = require_row(
    conn,
    f'SELECT {STAGE_COLS} FROM stage WHERE id = ?',
    (stage_id,),
    f'Stage not found: {stage_id}',
  )
  deps = tuple(
    int(r['dependency_id'])
    for r in conn.execute(
      'SELECT dependency_id FROM stage_dependency '
      'WHERE stage_id = ? ORDER BY dependency_id ASC',
      (stage_id,),
    )
  )
  statuses = tuple(
    parse_task_status(r['status'])
    for r in conn.execute(
      'SELECT status FROM task WHERE stage_id = ?', (stage_id,)
    )
  )
  return map_stage_view(row, deps, statuses)


def _goal_stages_map(
  conn: sqlite3.Connection,
) -> dict[int, tuple[int, ...]]:
  res: dict[int, list[int]] = {}
  for r in conn.execute(
    'SELECT goal_id, stage_id FROM goal_stage ORDER BY stage_id ASC'
  ):
    res.setdefault(int(r['goal_id']), []).append(int(r['stage_id']))
  return {k: tuple(v) for k, v in res.items()}


def list_goals(conn: sqlite3.Connection) -> list[GoalView]:
  stages = _goal_stages_map(conn)
  return [
    map_goal_view(r, stages.get(int(r['id']), ()))
    for r in conn.execute(f'SELECT {GOAL_COLS} FROM goal ORDER BY id ASC')
  ]


def get_goal_view(conn: sqlite3.Connection, goal_id: int) -> GoalView:
  row = require_row(
    conn,
    f'SELECT {GOAL_COLS} FROM goal WHERE id = ?',
    (goal_id,),
    f'Goal not found: {goal_id}',
  )
  srows = conn.execute(
    'SELECT stage_id FROM goal_stage WHERE goal_id = ? '
    'ORDER BY stage_id ASC',
    (goal_id,),
  ).fetchall()
  return map_goal_view(row, tuple(int(r['stage_id']) for r in srows))


def get_goal_text(
  conn: sqlite3.Connection, goal_ref: GoalRef | str = 'active'
) -> str:
  return str(resolve_goal(conn, goal_ref)['text'])


def _scope_records(
  conn: sqlite3.Connection, col: str, val: int
) -> tuple[
  tuple[BlockerRecord, ...],
  tuple[DecisionRecord, ...],
  tuple[EvidenceRecord, ...],
]:
  blockers = tuple(
    map_blocker_record(r)
    for r in conn.execute(
      f'SELECT {BLOCKER_COLS} FROM blocker WHERE {col} = ? '
      'ORDER BY opened_at DESC, id DESC',
      (val,),
    )
  )
  decisions = tuple(
    map_decision_record(r)
    for r in conn.execute(
      f'SELECT {DECISION_COLS} FROM decision WHERE {col} = ? '
      'ORDER BY decided_at DESC, id DESC',
      (val,),
    )
  )
  evidence = tuple(
    map_evidence_record(r)
    for r in conn.execute(
      f'SELECT {EVIDENCE_COLS} FROM evidence WHERE {col} = ? '
      'ORDER BY captured_at DESC, id DESC',
      (val,),
    )
  )
  return blockers, decisions, evidence


def show_goal(
  conn: sqlite3.Connection, goal_ref: GoalRef | str = 'active'
) -> GoalDetails:
  gid = int(resolve_goal(conn, goal_ref)['id'])
  blockers, decisions, evidence = _scope_records(conn, 'goal_id', gid)
  return GoalDetails(
    get_goal_view(conn, gid),
    tuple(list_tasks(conn, goal=gid)),
    blockers,
    decisions,
    evidence,
  )


def _task_tags_map(conn: sqlite3.Connection) -> dict[int, tuple[str, ...]]:
  res: dict[int, list[str]] = {}
  for r in conn.execute(
    'SELECT task_id, tag FROM task_tag ORDER BY tag ASC'
  ):
    res.setdefault(int(r['task_id']), []).append(str(r['tag']))
  return {k: tuple(v) for k, v in res.items()}


def get_task_view(conn: sqlite3.Connection, task_id: int) -> TaskView:
  row = resolve_task(conn, task_id)
  deps = tuple(
    int(r['dependency_id'])
    for r in conn.execute(
      'SELECT dependency_id FROM task_dependency '
      'WHERE task_id = ? ORDER BY dependency_id ASC',
      (task_id,),
    )
  )
  tags = tuple(
    str(r['tag'])
    for r in conn.execute(
      'SELECT tag FROM task_tag WHERE task_id = ? ORDER BY tag ASC',
      (task_id,),
    )
  )
  return map_task_view(row, deps, tags)


def list_tasks(
  conn: sqlite3.Connection,
  *,
  stage: StageRef | None = None,
  status: TaskStatus | None = None,
  goal: GoalRef | None = None,
  kind: str | None = None,
  tag: str | None = None,
) -> list[TaskView]:
  clauses: list[str] = []
  params: list[object] = []
  if stage is not None:
    clauses.append('t.stage_id = ?')
    params.append(int(resolve_stage(conn, stage)['id']))
  if status is not None:
    clauses.append('t.status = ?')
    params.append(parse_task_status(status))
  if goal is not None:
    clauses.append('t.goal_id = ?')
    params.append(int(resolve_goal(conn, goal)['id']))
  if kind is not None:
    stripped_kind = kind.strip()
    if not stripped_kind:
      return []
    resolve_kind(conn, stripped_kind)
    clauses.append('t.kind = ?')
    params.append(stripped_kind)
  join = ''
  if tag is not None:
    stripped = tag.strip()
    if not stripped:
      return []
    join = 'JOIN task_tag tt ON tt.task_id = t.id'
    clauses.append('tt.tag = ?')
    params.append(stripped)
  where = f'WHERE {" AND ".join(clauses)}' if clauses else ''
  rows = conn.execute(
    f'SELECT {_TASK_ALIAS_COLS} FROM task t {join} {where} '
    'ORDER BY t.priority DESC, t.id ASC',
    tuple(params),
  ).fetchall()
  tdeps, _ = task_dependency_maps(conn)
  tags_map = _task_tags_map(conn)
  return [
    map_task_view(
      r, tdeps.get(int(r['id']), ()), tags_map.get(int(r['id']), ())
    )
    for r in rows
  ]


@dataclass(frozen=True, slots=True)
class _ReadinessContext:
  charter_complete: bool
  stages: dict[int, StageView]
  stage_deps: dict[int, tuple[int, ...]]
  kind_requires_strategy: dict[str, bool]
  task_deps: dict[int, tuple[int, ...]]
  task_statuses: dict[int, TaskStatus]
  blocked_task_ids: set[int]
  active_goal_id: int | None


def _load_readiness_context(conn: sqlite3.Connection) -> _ReadinessContext:
  proj = require_row(
    conn,
    f'SELECT {PROJECT_COLS} FROM project WHERE id = 1',
    (),
    'Project row missing',
  )
  stages = {s.id: s for s in list_stages(conn)}
  stage_deps = {s.id: s.dependencies for s in stages.values()}
  kind_req = {
    str(r['name']): bool(r['requires_strategy'])
    for r in conn.execute('SELECT name, requires_strategy FROM task_kind')
  }
  tdeps, _ = task_dependency_maps(conn)
  task_statuses: dict[int, TaskStatus] = {
    int(r['id']): parse_task_status(r['status'])
    for r in conn.execute('SELECT id, status FROM task')
  }
  blocked_ids = {
    int(r['task_id'])
    for r in conn.execute(
      'SELECT DISTINCT task_id FROM blocker '
      "WHERE task_id IS NOT NULL AND status = 'open'"
    )
  }
  ag_row = conn.execute(
    "SELECT id FROM goal WHERE status = 'active'"
  ).fetchone()
  active_gid = int(ag_row['id']) if ag_row is not None else None
  return _ReadinessContext(
    charter_complete=is_charter_complete(proj),
    stages=stages,
    stage_deps=stage_deps,
    kind_requires_strategy=kind_req,
    task_deps=tdeps,
    task_statuses=task_statuses,
    blocked_task_ids=blocked_ids,
    active_goal_id=active_gid,
  )


def _unmet_gates_fields(
  *,
  task_id: int,
  status: TaskStatus,
  stage_id: int | None,
  goal_id: int | None,
  kind: str | None,
  prose: Sequence[tuple[str, str]],
  ctx: _ReadinessContext,
) -> tuple[str, ...]:
  reasons: list[str] = []
  if status != 'pending':
    reasons.append('Only pending tasks can be activated')
  if not ctx.charter_complete:
    reasons.append('Project charter must be complete')
  stage: StageView | None = None
  if stage_id is None:
    reasons.append('Task must belong to a stage')
  else:
    stage = ctx.stages.get(stage_id)
    if stage is None or not (
      is_substantive(stage.name) and is_substantive(stage.outcome)
    ):
      reasons.append('Task stage must have substantive name and outcome')
    if stage is not None:
      for dep_id in sorted(transitive_reach(ctx.stage_deps, stage_id)):
        if ctx.stages[dep_id].status != 'achieved':
          reasons.append(f'Stage dependency {dep_id} is not achieved')
  if kind is None:
    reasons.append('Task kind is required before activation')
  else:
    req_strat = ctx.kind_requires_strategy.get(kind)
    if req_strat is None:
      reasons.append(f'Unknown task kind: {kind!r}')
    elif (
      req_strat
      and stage is not None
      and not is_substantive(stage.strategy)
    ):
      reasons.append(
        f'Task kind {kind} requires substantive stage strategy'
      )
  for col, val in prose:
    if not is_substantive(val):
      reasons.append(
        f'Task {TASK_PROSE_FIELD_LABELS[col]} must be substantive'
      )
  if task_id in ctx.blocked_task_ids:
    reasons.append('Task has open blockers')
  for dep_id in sorted(transitive_reach(ctx.task_deps, task_id)):
    if ctx.task_statuses.get(dep_id) != 'completed':
      reasons.append(f'Task dependency {dep_id} is not completed')
  if goal_id is not None and goal_id != ctx.active_goal_id:
    reasons.append('Task linked goal must be active')
  return tuple(reasons)


def _unmet_gates(
  task: TaskView, ctx: _ReadinessContext
) -> tuple[str, ...]:
  return _unmet_gates_fields(
    task_id=task.id,
    status=task.status,
    stage_id=task.stage_id,
    goal_id=task.goal_id,
    kind=task.kind,
    prose=(
      ('title', task.title),
      ('purpose', task.purpose),
      ('scope', task.scope),
      ('exclusions', task.exclusions),
      ('result', task.result),
      ('completion_evidence', task.completion_evidence),
    ),
    ctx=ctx,
  )


def task_unmet_gates(
  conn: sqlite3.Connection,
  row: sqlite3.Row,
  *,
  kind_override: str | None = None,
) -> tuple[str, ...]:
  ctx = _load_readiness_context(conn)
  eff_kind = (
    kind_override if kind_override is not None else _opt_str(row['kind'])
  )
  return _unmet_gates_fields(
    task_id=int(row['id']),
    status=parse_task_status(row['status']),
    stage_id=_opt_int(row['stage_id']),
    goal_id=_opt_int(row['goal_id']),
    kind=eff_kind,
    prose=tuple((col, str(row[col])) for col in TASK_PROSE_FIELDS),
    ctx=ctx,
  )


def list_ready_tasks(
  conn: sqlite3.Connection,
  *,
  stage: StageRef | None = None,
  goal: GoalRef | None = None,
  kind: str | None = None,
  tag: str | None = None,
) -> list[TaskView]:
  candidates = list_tasks(
    conn, stage=stage, status='pending', goal=goal, kind=kind, tag=tag
  )
  if not candidates:
    return []
  ctx = _load_readiness_context(conn)
  if not ctx.charter_complete:
    return []
  return [t for t in candidates if not _unmet_gates(t, ctx)]


def show_task(
  conn: sqlite3.Connection, task_id: int, *, root: Path | None = None
) -> TaskDetails:
  task = get_task_view(conn, task_id)
  logs = tuple(
    map_task_log(r)
    for r in conn.execute(
      f'SELECT {TASK_LOG_COLS} FROM task_log WHERE task_id = ? '
      'ORDER BY occurred_at DESC, id DESC',
      (task_id,),
    )
  )
  blockers, decisions, evidence = _scope_records(conn, 'task_id', task_id)
  refs = tuple(list_refs(conn, task=task_id, root=root))
  return TaskDetails(task, logs, blockers, decisions, evidence, refs)


def list_task_logs(
  conn: sqlite3.Connection,
  task_id: int,
  *,
  limit: int = 20,
  since: int | None = None,
) -> tuple[list[TaskLog], bool]:
  if limit < 1:
    raise ProjectError('Limit must be positive')
  resolve_task(conn, task_id)
  sql = (
    f'SELECT {TASK_LOG_COLS} FROM task_log WHERE task_id = ? '
    + ('AND occurred_at >= ? ' if since is not None else '')
    + 'ORDER BY occurred_at DESC, id DESC LIMIT ?'
  )
  params: tuple[object, ...] = (
    (task_id, since, limit + 1)
    if since is not None
    else (task_id, limit + 1)
  )
  rows = conn.execute(sql, params).fetchall()
  return [map_task_log(r) for r in rows[:limit]], len(rows) > limit


def list_blockers(
  conn: sqlite3.Connection,
  *,
  status: BlockerFilter = 'open',
) -> list[BlockerRecord]:
  filt = parse_blocker_filter(status)
  sql = (
    f'SELECT {BLOCKER_COLS} FROM blocker '
    + ('' if filt == 'all' else 'WHERE status = ? ')
    + 'ORDER BY opened_at DESC, id DESC'
  )
  rows = conn.execute(sql, () if filt == 'all' else (filt,)).fetchall()
  return [map_blocker_record(r) for r in rows]


def _query_scoped(
  conn: sqlite3.Connection,
  table: str,
  cols: str,
  order_col: str,
  *,
  limit: int,
  stage: StageRef | None,
  task_id: int | None,
  goal: GoalRef | None,
  no_task: bool,
) -> tuple[list[sqlite3.Row], bool]:
  if limit < 1:
    raise ProjectError('Limit must be positive')
  if no_task and task_id is not None:
    raise ProjectError('Cannot combine --task and --no-task')
  clauses: list[str] = []
  params: list[object] = []
  if stage is not None:
    clauses.append('stage_id = ?')
    params.append(int(resolve_stage(conn, stage)['id']))
  if task_id is not None:
    resolve_task(conn, task_id)
    clauses.append('task_id = ?')
    params.append(task_id)
  if goal is not None:
    clauses.append('goal_id = ?')
    params.append(int(resolve_goal(conn, goal)['id']))
  if no_task:
    clauses.append('task_id IS NULL')
  where = f'WHERE {" AND ".join(clauses)}' if clauses else ''
  rows = conn.execute(
    f'SELECT {cols} FROM {table} {where} '
    f'ORDER BY {order_col} DESC, id DESC LIMIT ?',
    (*params, limit + 1),
  ).fetchall()
  return rows[:limit], len(rows) > limit


def list_decisions(
  conn: sqlite3.Connection,
  *,
  limit: int = 20,
  stage: StageRef | None = None,
  task_id: int | None = None,
  goal: GoalRef | None = None,
  no_task: bool = False,
) -> tuple[list[DecisionRecord], bool]:
  rows, more = _query_scoped(
    conn,
    'decision',
    DECISION_COLS,
    'decided_at',
    limit=limit,
    stage=stage,
    task_id=task_id,
    goal=goal,
    no_task=no_task,
  )
  return [map_decision_record(r) for r in rows], more


def list_evidence(
  conn: sqlite3.Connection,
  *,
  limit: int = 20,
  stage: StageRef | None = None,
  task_id: int | None = None,
  goal: GoalRef | None = None,
  no_task: bool = False,
) -> tuple[list[EvidenceRecord], bool]:
  rows, more = _query_scoped(
    conn,
    'evidence',
    EVIDENCE_COLS,
    'captured_at',
    limit=limit,
    stage=stage,
    task_id=task_id,
    goal=goal,
    no_task=no_task,
  )
  return [map_evidence_record(r) for r in rows], more


def ref_level(sid: int | None, tid: int | None) -> RefLevel:
  if tid is not None:
    return 'task'
  if sid is not None:
    return 'stage'
  return 'project'


def _direct_refs(
  conn: sqlite3.Connection, sid: int | None, tid: int | None
) -> list[tuple[str, str, str, bool, RefLevel]]:
  level = ref_level(sid, tid)
  rows = conn.execute(
    'SELECT path, scope, description, required_reading FROM ref '
    'WHERE stage_id IS ? AND task_id IS ? '
    'ORDER BY position ASC, id ASC',
    (sid, tid),
  ).fetchall()
  return [
    (
      str(r['path']),
      str(r['scope']),
      str(r['description']),
      bool(r['required_reading']),
      level,
    )
    for r in rows
  ]


def list_refs(
  conn: sqlite3.Connection,
  *,
  stage: StageRef | None = None,
  task: int | None = None,
  direct: bool = False,
  required_reading: bool | None = None,
  root: Path | None = None,
) -> list[RefView]:
  sid, t_row = resolve_ref_target(conn, stage=stage, task=task)
  tid = int(t_row['id']) if t_row is not None else None
  if direct:
    items = [
      RefView(p, s, d, req, check_ref_missing(root, p), (lvl,))
      for p, s, d, req, lvl in _direct_refs(conn, sid, tid)
    ]
  elif sid is not None:
    items = list(
      resolve_ref_union(
        [
          *_direct_refs(conn, None, None),
          *_direct_refs(conn, sid, None),
        ],
        root=root,
      )
    )
  elif t_row is not None:
    t_id = int(t_row['id'])
    t_sid = _opt_int(t_row['stage_id'])
    items = list(
      resolve_ref_union(
        [
          *_direct_refs(conn, None, None),
          *(_direct_refs(conn, t_sid, None) if t_sid is not None else ()),
          *_direct_refs(conn, None, t_id),
        ],
        root=root,
      )
    )
  else:
    items = list(
      resolve_ref_union(_direct_refs(conn, None, None), root=root)
    )
  if required_reading is not None:
    return [r for r in items if r.required_reading == required_reading]
  return items


def _handoff_slice(
  conn: sqlite3.Connection,
  table: str,
  cols: str,
  where: str,
  params: tuple[object, ...],
  order_col: str,
) -> tuple[list[sqlite3.Row], int]:
  rows = conn.execute(
    f'SELECT {cols} FROM {table} WHERE {where} '
    f'ORDER BY {order_col} DESC, id DESC LIMIT ?',
    (*params, HANDOFF_LIMIT),
  ).fetchall()
  total = int(
    conn.execute(
      f'SELECT COUNT(*) FROM {table} WHERE {where}', params
    ).fetchone()[0]
  )
  return rows, total


def read_handoff(
  conn: sqlite3.Connection, *, root: Path | None = None
) -> HandoffData:
  proj_row = require_row(
    conn,
    f'SELECT {PROJECT_COLS} FROM project WHERE id = 1',
    (),
    'Project row missing',
  )
  stages = list_stages(conn)
  stages_by_id = {s.id: s for s in stages}
  project_status = derive_project_status(tuple(s.status for s in stages))
  gstages = _goal_stages_map(conn)
  tdeps, _ = task_dependency_maps(conn)
  ttags = _task_tags_map(conn)
  ag_row = conn.execute(
    f"SELECT {GOAL_COLS} FROM goal WHERE status = 'active'"
  ).fetchone()
  active_goal = (
    map_goal_view(ag_row, gstages.get(int(ag_row['id']), ()))
    if ag_row is not None
    else None
  )
  at_row = conn.execute(
    f"SELECT {TASK_COLS} FROM task WHERE status = 'active'"
  ).fetchone()
  active_task = (
    map_task_view(
      at_row,
      tdeps.get(int(at_row['id']), ()),
      ttags.get(int(at_row['id']), ()),
    )
    if at_row is not None
    else None
  )
  active_stage = (
    stages_by_id.get(active_task.stage_id)
    if active_task is not None and active_task.stage_id is not None
    else None
  )
  open_blockers = tuple(list_blockers(conn, status='open'))
  blocked_tasks = tuple(
    map_task_view(
      r,
      tdeps.get(int(r['id']), ()),
      ttags.get(int(r['id']), ()),
    )
    for r in conn.execute(
      f"SELECT {TASK_COLS} FROM task WHERE status = 'blocked' "
      'ORDER BY updated_at DESC, id DESC'
    )
  )
  blocked_goals = tuple(
    map_goal_view(r, gstages.get(int(r['id']), ()))
    for r in conn.execute(
      f"SELECT {GOAL_COLS} FROM goal WHERE status = 'blocked' "
      'ORDER BY updated_at DESC, id DESC'
    )
  )
  focus: HandoffFocus | None = None
  if active_task is not None:
    focus = HandoffFocus('task', active_task.id)
  elif blocked_tasks:
    focus = HandoffFocus('task', blocked_tasks[0].id)
  elif active_goal is not None:
    focus = HandoffFocus('goal', active_goal.id)
  elif blocked_goals:
    focus = HandoffFocus('goal', blocked_goals[0].id)
  decisions: tuple[DecisionRecord, ...] = ()
  decisions_total = 0
  evidence: tuple[EvidenceRecord, ...] = ()
  evidence_total = 0
  task_logs: tuple[TaskLog, ...] = ()
  task_logs_total = 0
  if focus is not None:
    if focus.kind == 'task':
      where = 'task_id = ?'
      params: tuple[object, ...] = (focus.id,)
      lrows, task_logs_total = _handoff_slice(
        conn, 'task_log', TASK_LOG_COLS, where, params, 'occurred_at'
      )
      task_logs = tuple(map_task_log(r) for r in lrows)
    else:
      where = 'goal_id = ? AND task_id IS NULL'
      params = (focus.id,)
    drows, decisions_total = _handoff_slice(
      conn, 'decision', DECISION_COLS, where, params, 'decided_at'
    )
    erows, evidence_total = _handoff_slice(
      conn, 'evidence', EVIDENCE_COLS, where, params, 'captured_at'
    )
    decisions = tuple(map_decision_record(r) for r in drows)
    evidence = tuple(map_evidence_record(r) for r in erows)
  missing_cache: dict[str, bool | None] = {}
  project_raw = _direct_refs(conn, None, None)
  project_refs = resolve_ref_union(
    project_raw, root=root, missing_cache=missing_cache
  )
  if focus is not None and focus.kind == 'task':
    t_sid = (
      active_task.stage_id
      if active_task is not None and active_task.id == focus.id
      else blocked_tasks[0].stage_id
    )
    refs = resolve_ref_union(
      [
        *project_raw,
        *(_direct_refs(conn, t_sid, None) if t_sid is not None else ()),
        *_direct_refs(conn, None, focus.id),
      ],
      root=root,
      missing_cache=missing_cache,
    )
  else:
    refs = project_refs
  project = _project_view_from_row(proj_row, project_status, project_refs)
  return HandoffData(
    project=project,
    active_goal=active_goal,
    active_task=active_task,
    active_stage=active_stage,
    open_blockers=open_blockers,
    blocked_tasks=blocked_tasks,
    blocked_goals=blocked_goals,
    focus=focus,
    decisions=decisions,
    decisions_total=decisions_total,
    evidence=evidence,
    evidence_total=evidence_total,
    task_logs=task_logs,
    task_logs_total=task_logs_total,
    refs=refs,
  )
