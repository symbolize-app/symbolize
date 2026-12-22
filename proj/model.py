from __future__ import annotations

import re
from collections.abc import Sequence
from dataclasses import dataclass
from pathlib import Path
from typing import Literal

from proj.db import ProjectError

TaskStatus = Literal[
  'pending', 'active', 'blocked', 'completed', 'cancelled'
]
StageStatus = Literal[
  'pending', 'active', 'blocked', 'achieved', 'superseded'
]
ProjectStatus = Literal['active', 'blocked', 'complete']
GoalStatus = Literal[
  'active', 'pending', 'blocked', 'achieved', 'cancelled'
]
BlockerStatus = Literal['open', 'resolved', 'withdrawn']
BlockerFilter = BlockerStatus | Literal['all']
FocusKind = Literal['task', 'goal']
RefLevel = Literal['project', 'stage', 'task']
StageRef = int | str
GoalRef = int | Literal['active']

CHARTER_FIELD_LABELS: dict[str, str] = {
  'objective': 'objective',
  'scope': 'scope',
  'non_goals': 'non-goals',
  'constraints_text': 'constraints',
  'acceptance': 'acceptance',
}
CHARTER_FIELDS = tuple(CHARTER_FIELD_LABELS)
TASK_PROSE_FIELD_LABELS: dict[str, str] = {
  'title': 'title',
  'purpose': 'purpose',
  'scope': 'scope',
  'exclusions': 'exclusions',
  'result': 'result',
  'completion_evidence': 'completion evidence',
}
TASK_PROSE_FIELDS = tuple(TASK_PROSE_FIELD_LABELS)

_TASK_STATUSES: dict[str, TaskStatus] = {
  'pending': 'pending',
  'active': 'active',
  'blocked': 'blocked',
  'completed': 'completed',
  'cancelled': 'cancelled',
}
_GOAL_STATUSES: dict[str, GoalStatus] = {
  'active': 'active',
  'pending': 'pending',
  'blocked': 'blocked',
  'achieved': 'achieved',
  'cancelled': 'cancelled',
}
_BLOCKER_STATUSES: dict[str, BlockerStatus] = {
  'open': 'open',
  'resolved': 'resolved',
  'withdrawn': 'withdrawn',
}
_BLOCKER_FILTERS: dict[str, BlockerFilter] = {
  'open': 'open',
  'resolved': 'resolved',
  'withdrawn': 'withdrawn',
  'all': 'all',
}
_KIND_NAME_RE = re.compile(r'[a-z][a-z0-9-]*', re.ASCII)


@dataclass(frozen=True, slots=True)
class ProjectSummary:
  name: str
  status: ProjectStatus
  objective: str
  summary: str
  next_action: str
  created_at: int
  updated_at: int


@dataclass(frozen=True, slots=True)
class RefView:
  path: str
  scope: str
  description: str
  required_reading: bool
  missing: bool | None
  levels: tuple[RefLevel, ...]


@dataclass(frozen=True, slots=True)
class ProjectView:
  name: str
  status: ProjectStatus
  objective: str
  scope: str
  non_goals: str
  constraints_text: str
  acceptance: str
  summary: str
  next_action: str
  charter_complete: bool
  created_at: int
  updated_at: int
  refs: tuple[RefView, ...]


@dataclass(frozen=True, slots=True)
class KindRecord:
  name: str
  summary: str
  requires_strategy: bool


@dataclass(frozen=True, slots=True)
class StageView:
  id: int
  name: str
  outcome: str
  strategy: str
  purpose: str
  entry_conditions: str
  exit_evidence: str
  position: int
  status: StageStatus
  dependencies: tuple[int, ...]
  achievement_evidence_id: int | None
  achieved_at: int | None
  created_at: int
  updated_at: int


@dataclass(frozen=True, slots=True)
class GoalView:
  id: int
  text: str
  status: GoalStatus
  status_reason: str
  stages: tuple[int, ...]
  created_at: int
  started_at: int
  achieved_at: int | None
  updated_at: int


@dataclass(frozen=True, slots=True)
class TaskView:
  id: int
  goal_id: int | None
  stage_id: int | None
  kind: str | None
  title: str
  purpose: str
  scope: str
  exclusions: str
  result: str
  completion_evidence: str
  status: TaskStatus
  priority: int
  dependencies: tuple[int, ...]
  tags: tuple[str, ...]
  created_at: int
  started_at: int | None
  completed_at: int | None
  updated_at: int


@dataclass(frozen=True, slots=True)
class TaskLog:
  id: int
  task_id: int
  occurred_at: int
  kind: str
  message: str


@dataclass(frozen=True, slots=True)
class BlockerRecord:
  id: int
  goal_id: int | None
  stage_id: int | None
  task_id: int | None
  description: str
  impact: str
  attempts: str
  required: str
  status: BlockerStatus
  opened_at: int
  resolved_at: int | None
  resolution: str


@dataclass(frozen=True, slots=True)
class DecisionRecord:
  id: int
  goal_id: int | None
  stage_id: int | None
  task_id: int | None
  summary: str
  rationale: str
  alternatives: str
  consequences: str
  decided_at: int


@dataclass(frozen=True, slots=True)
class EvidenceRecord:
  id: int
  goal_id: int | None
  stage_id: int | None
  task_id: int | None
  claim: str
  source: str
  result: str
  captured_at: int


@dataclass(frozen=True, slots=True)
class GoalDetails:
  goal: GoalView
  tasks: tuple[TaskView, ...]
  blockers: tuple[BlockerRecord, ...]
  decisions: tuple[DecisionRecord, ...]
  evidence: tuple[EvidenceRecord, ...]


@dataclass(frozen=True, slots=True)
class TaskDetails:
  task: TaskView
  logs: tuple[TaskLog, ...]
  blockers: tuple[BlockerRecord, ...]
  decisions: tuple[DecisionRecord, ...]
  evidence: tuple[EvidenceRecord, ...]
  refs: tuple[RefView, ...]


@dataclass(frozen=True, slots=True)
class HandoffFocus:
  kind: FocusKind
  id: int


@dataclass(frozen=True, slots=True)
class HandoffData:
  project: ProjectView
  active_goal: GoalView | None
  active_task: TaskView | None
  active_stage: StageView | None
  open_blockers: tuple[BlockerRecord, ...]
  blocked_tasks: tuple[TaskView, ...]
  blocked_goals: tuple[GoalView, ...]
  focus: HandoffFocus | None
  decisions: tuple[DecisionRecord, ...]
  decisions_total: int
  evidence: tuple[EvidenceRecord, ...]
  evidence_total: int
  task_logs: tuple[TaskLog, ...]
  task_logs_total: int
  refs: tuple[RefView, ...]


@dataclass(frozen=True, slots=True)
class GoalHandoff:
  deferred_goal_id: int | None = None
  deferred_task_id: int | None = None


@dataclass(frozen=True, slots=True)
class InvalidatedWrite[T]:
  value: T
  invalidated_stages: tuple[int, ...] = ()


@dataclass(frozen=True, slots=True)
class TaskActivation:
  task: TaskView
  deferred_task_id: int | None = None


@dataclass(frozen=True, slots=True)
class GoalActivation:
  goal: GoalView
  deferred_goal_id: int | None = None
  deferred_task_id: int | None = None


@dataclass(frozen=True, slots=True)
class BlockedResult[T]:
  entity: T
  blocker_id: int


@dataclass(frozen=True, slots=True)
class BlockerResolution:
  blocker: BlockerRecord
  unblocked_task_id: int | None = None
  reactivated_goal_id: int | None = None
  deferred_goal_id: int | None = None
  deferred_task_id: int | None = None


def derive_stage_status(
  task_statuses: Sequence[TaskStatus], achieved: bool
) -> StageStatus:
  if 'active' in task_statuses:
    return 'active'
  if 'pending' in task_statuses:
    return 'pending'
  if 'blocked' in task_statuses:
    return 'blocked'
  if (
    achieved
    and 'completed' in task_statuses
    and all(s in ('completed', 'cancelled') for s in task_statuses)
  ):
    return 'achieved'
  if task_statuses and all(s == 'cancelled' for s in task_statuses):
    return 'superseded'
  return 'pending'


def derive_project_status(
  stage_statuses: Sequence[StageStatus],
) -> ProjectStatus:
  if 'achieved' in stage_statuses and all(
    s in ('achieved', 'superseded') for s in stage_statuses
  ):
    return 'complete'
  if any(s in ('active', 'pending') for s in stage_statuses):
    return 'active'
  if 'blocked' in stage_statuses:
    return 'blocked'
  return 'active'


def parse_task_status(raw: object) -> TaskStatus:
  if isinstance(raw, str) and raw in _TASK_STATUSES:
    return _TASK_STATUSES[raw]
  raise ProjectError(f'Invalid task status: {raw!r}')


def parse_goal_status(raw: object) -> GoalStatus:
  if isinstance(raw, str) and raw in _GOAL_STATUSES:
    return _GOAL_STATUSES[raw]
  raise ProjectError(f'Invalid goal status: {raw!r}')


def parse_blocker_status(raw: object) -> BlockerStatus:
  if isinstance(raw, str) and raw in _BLOCKER_STATUSES:
    return _BLOCKER_STATUSES[raw]
  raise ProjectError(f'Invalid blocker status: {raw!r}')


def parse_blocker_filter(raw: object) -> BlockerFilter:
  if isinstance(raw, str) and raw in _BLOCKER_FILTERS:
    return _BLOCKER_FILTERS[raw]
  raise ProjectError(f'Invalid blocker status filter: {raw!r}')


def parse_kind_name(raw: str) -> str:
  if not (1 <= len(raw) <= 64) or _KIND_NAME_RE.fullmatch(raw) is None:
    raise ProjectError(f'Invalid task kind name: {raw!r}')
  return raw


def parse_stage_ref(raw: StageRef) -> int | str:
  if isinstance(raw, bool):
    raise ProjectError('Stage reference must not be a boolean')
  if isinstance(raw, int):
    if raw <= 0:
      raise ProjectError('Stage ID must be positive')
    return raw
  if not raw:
    raise ProjectError('Stage reference must not be empty')
  if raw.isascii() and raw.isdigit():
    val = int(raw)
    if val <= 0:
      raise ProjectError('Stage ID must be positive')
    return val
  return raw


def parse_goal_ref(raw: GoalRef | str) -> int | Literal['active']:
  if isinstance(raw, bool):
    raise ProjectError('Goal reference must not be a boolean')
  if isinstance(raw, int):
    if raw <= 0:
      raise ProjectError('Goal ID must be positive')
    return raw
  if raw == 'active':
    return 'active'
  if raw.isascii() and raw.isdigit():
    val = int(raw)
    if val <= 0:
      raise ProjectError('Goal ID must be positive')
    return val
  raise ProjectError(f'Invalid goal reference: {raw!r}')


def parse_ref_path(raw: str) -> str:
  if (
    not raw
    or len(raw) > 500
    or not raw.isprintable()
    or '\\' in raw
    or any(seg in ('', '.', '..') for seg in raw.split('/'))
  ):
    raise ProjectError(f'Invalid ref path: {raw!r}')
  return raw


def _parse_ref_text(raw: str, label: str) -> str:
  s = raw.strip()
  if not s.isprintable():
    raise ProjectError(f'{label} must be single-line printable text')
  if len(s) > 500:
    raise ProjectError(f'{label} must be at most 500 characters')
  return s


def parse_ref_scope(raw: str) -> str:
  return _parse_ref_text(raw, 'Ref scope')


def parse_ref_description(raw: str) -> str:
  return _parse_ref_text(raw, 'Ref description')


def check_ref_missing(root: Path | None, path: str) -> bool | None:
  if root is None:
    return None
  try:
    root_res = root.resolve()
    target = root / path
    return not (
      target.is_file() and target.resolve().is_relative_to(root_res)
    )
  except OSError:
    return True


def resolve_ref_union(
  entries: Sequence[tuple[str, str, str, bool, RefLevel]],
  root: Path | None = None,
  *,
  missing_cache: dict[str, bool | None] | None = None,
) -> tuple[RefView, ...]:
  pass1: dict[tuple[str, str], tuple[list[str], bool, list[RefLevel]]] = {}
  for path, scope, desc, req, level in entries:
    key = (path, scope)
    if key not in pass1:
      descs_init: list[str] = [desc] if desc else []
      levels_init: list[RefLevel] = [level]
      pass1[key] = (descs_init, req, levels_init)
    else:
      descs, prev_req, lvls = pass1[key]
      if desc:
        descs.append(desc)
      if level not in lvls:
        lvls.append(level)
      pass1[key] = (descs, prev_req or req, lvls)

  pass1_rows: list[tuple[str, str, str, bool, tuple[RefLevel, ...]]] = [
    (path, scope, '; '.join(dict.fromkeys(descs)), req, tuple(lvls))
    for (path, scope), (descs, req, lvls) in pass1.items()
  ]

  collapse_paths = {
    path for path, scope, _, req, _ in pass1_rows if scope == '' and req
  }
  collapsed_parts: dict[str, list[str]] = {p: [] for p in collapse_paths}
  for path, scope, desc, _, _ in pass1_rows:
    if path in collapse_paths and desc:
      part = desc if scope == '' else f'[{scope}] {desc}'
      collapsed_parts[path].append(part)
  collapsed_levels: dict[str, list[RefLevel]] = {
    p: [] for p in collapse_paths
  }
  for path, _, _, _, level in entries:
    if path in collapse_paths and level not in collapsed_levels[path]:
      collapsed_levels[path].append(level)

  cache: dict[str, bool | None] = (
    missing_cache if missing_cache is not None else {}
  )

  def is_missing(path: str) -> bool | None:
    if path not in cache:
      cache[path] = check_ref_missing(root, path)
    return cache[path]

  out: list[RefView] = []
  emitted_collapsed: set[str] = set()
  for path, scope, desc, req, lvls in pass1_rows:
    if path in collapse_paths:
      if path not in emitted_collapsed:
        emitted_collapsed.add(path)
        merged_desc = '; '.join(dict.fromkeys(collapsed_parts[path]))
        out.append(
          RefView(
            path,
            '',
            merged_desc,
            True,
            is_missing(path),
            tuple(collapsed_levels[path]),
          )
        )
    else:
      out.append(RefView(path, scope, desc, req, is_missing(path), lvls))
  return tuple(out)
