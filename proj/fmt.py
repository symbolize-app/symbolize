from __future__ import annotations

import json
from collections.abc import Sequence
from dataclasses import fields, is_dataclass

from wcwidth import wcswidth

from proj.model import (
  BlockerRecord,
  DecisionRecord,
  EvidenceRecord,
  GoalDetails,
  GoalView,
  HandoffData,
  KindRecord,
  ProjectSummary,
  ProjectView,
  RefView,
  StageView,
  TaskDetails,
  TaskLog,
  TaskView,
)

HANDOFF_TEXT_LIMIT = 1000

type JsonValue = (
  bool | int | float | str | list[JsonValue] | dict[str, JsonValue] | None
)


def _handoff_to_dict(data: HandoffData) -> dict[str, JsonValue]:
  out: dict[str, JsonValue] = {}
  for f in fields(data):
    if f.name == 'focus':
      out['focus_kind'] = (
        data.focus.kind if data.focus is not None else None
      )
      out['focus_id'] = data.focus.id if data.focus is not None else None
    else:
      out[f.name] = _to_json(getattr(data, f.name))
  return out


def _to_json(val: object) -> JsonValue:
  if isinstance(val, HandoffData):
    return _handoff_to_dict(val)
  if is_dataclass(val) and not isinstance(val, type):
    return {f.name: _to_json(getattr(val, f.name)) for f in fields(val)}
  if isinstance(val, (list, tuple)):
    return [_to_json(x) for x in val]
  if isinstance(val, dict):
    return {str(k): _to_json(v) for k, v in val.items()}
  if isinstance(val, (bool, int, float, str)) or val is None:
    return val
  raise TypeError(f'Unsupported JSON value: {type(val).__name__}')


def dataclass_to_dict(obj: object) -> dict[str, JsonValue]:
  if isinstance(obj, HandoffData):
    return _handoff_to_dict(obj)
  if not (is_dataclass(obj) and not isinstance(obj, type)):
    raise TypeError('Expected a dataclass instance')
  return {f.name: _to_json(getattr(obj, f.name)) for f in fields(obj)}


def format_ref_status(missing: bool | None) -> str:
  if missing is None:
    return 'unchecked'
  return 'missing' if missing else 'ok'


def escape_cell(value: object) -> str:
  if value is None or value == '':
    return '-'
  if value == '-':
    return '"-"'
  if isinstance(value, (bool, int)):
    return str(value)
  if isinstance(value, (list, tuple)):
    return ', '.join(escape_cell(v) for v in value) if value else '-'
  text = value if isinstance(value, str) else str(value)
  return json.dumps(text, ensure_ascii=False)[1:-1]


def truncate_text(
  text: str, limit: int | None = HANDOFF_TEXT_LIMIT
) -> str:
  return (
    f'{text[:limit]}…' if limit is not None and len(text) > limit else text
  )


def _width(text: str) -> int:
  w = wcswidth(text)
  return w if w >= 0 else len(text)


def render_table(
  headers: Sequence[str], rows: Sequence[Sequence[object]]
) -> str:
  grid = [[escape_cell(c) for c in row] for row in rows]
  widths = [
    max([_width(h), *(_width(r[i]) for r in grid)])
    for i, h in enumerate(headers)
  ]
  last = len(headers) - 1

  def fmt_row(cells: Sequence[str]) -> str:
    parts = [
      c if i == last else f'{c}{" " * (widths[i] - _width(c))}'
      for i, c in enumerate(cells)
    ]
    return '  '.join(parts)

  sep = '  '.join('-' * w for w in widths)
  lines = [fmt_row(headers), sep, *(fmt_row(r) for r in grid)]
  return '\n'.join(lines)


def render_kv(pairs: Sequence[tuple[str, object]]) -> str:
  return '\n'.join(f'{k}: {escape_cell(v)}' for k, v in pairs)


def limit_notice(shown: int, has_more: bool, flag: str = '--limit') -> str:
  if not has_more:
    return ''
  return f'Showing {shown} rows; more exist. Pass {flag} for more.'


def _with_notice(body: str, shown: int, has_more: bool) -> str:
  note = limit_notice(shown, has_more)
  return f'{body}\n{note}' if note else body


def format_project_list(items: Sequence[ProjectSummary]) -> str:
  return render_table(
    ('Name', 'Status', 'Objective', 'Summary', 'Next action'),
    [
      (p.name, p.status, p.objective, p.summary, p.next_action)
      for p in items
    ],
  )


def _ref_table(
  items: Sequence[RefView], *, include_required: bool, limit: int | None
) -> str:
  headers = ['Path', 'Scope', 'Level']
  if include_required:
    headers.append('Required reading')
  headers.extend(('Description', 'Status'))
  rows = [
    (
      r.path,
      truncate_text(r.scope, limit),
      r.levels,
      *((r.required_reading,) if include_required else ()),
      truncate_text(r.description, limit),
      format_ref_status(r.missing),
    )
    for r in items
  ]
  return render_table(headers, rows)


def _ref_tier_sections(
  refs: Sequence[RefView],
  *,
  include_empty: bool,
  limit: int | None = None,
) -> list[str]:
  required = [r for r in refs if r.required_reading]
  references = [r for r in refs if not r.required_reading]
  sections: list[str] = []
  if required or include_empty:
    sections.append(
      f'Required reading ({len(required)}):\n'
      f'{_ref_table(required, include_required=False, limit=limit)}'
    )
  if references or include_empty:
    sections.append(
      f'References ({len(references)}):\n'
      f'{_ref_table(references, include_required=False, limit=limit)}'
    )
  return sections


def format_ref_list(
  items: Sequence[RefView], *, limit: int | None = None
) -> str:
  return _ref_table(items, include_required=True, limit=limit)


def format_project_show(p: ProjectView) -> str:
  kv = render_kv(
    (
      ('Name', p.name),
      ('Status', p.status),
      ('Charter complete', p.charter_complete),
      ('Objective', p.objective),
      ('Scope', p.scope),
      ('Non-goals', p.non_goals),
      ('Constraints', p.constraints_text),
      ('Acceptance', p.acceptance),
      ('Summary', p.summary),
      ('Next action', p.next_action),
      ('Created', p.created_at),
      ('Updated', p.updated_at),
    )
  )
  sections = [kv, *_ref_tier_sections(p.refs, include_empty=False)]
  return '\n\n'.join(sections)


def format_kind_list(kinds: Sequence[KindRecord]) -> str:
  return render_table(
    ('Kind', 'Requires strategy', 'Summary'),
    [(k.name, k.requires_strategy, k.summary) for k in kinds],
  )


def format_stage_list(stages: Sequence[StageView]) -> str:
  return render_table(
    (
      'ID',
      'Name',
      'Status',
      'Deps',
      'Outcome',
      'Strategy',
      'Exit evidence',
    ),
    [
      (
        s.id,
        s.name,
        s.status,
        s.dependencies,
        s.outcome,
        s.strategy,
        s.exit_evidence,
      )
      for s in stages
    ],
  )


def format_goal_list(goals: Sequence[GoalView]) -> str:
  return render_table(
    ('ID', 'Status', 'Stages', 'Reason', 'Text'),
    [(g.id, g.status, g.stages, g.status_reason, g.text) for g in goals],
  )


def format_task_list(tasks: Sequence[TaskView]) -> str:
  return render_table(
    (
      'ID',
      'Status',
      'Kind',
      'Priority',
      'Stage',
      'Goal',
      'Deps',
      'Tags',
      'Title',
    ),
    [
      (
        t.id,
        t.status,
        t.kind,
        t.priority,
        t.stage_id,
        t.goal_id,
        t.dependencies,
        t.tags,
        t.title,
      )
      for t in tasks
    ],
  )


def format_task_logs(logs: Sequence[TaskLog], has_more: bool) -> str:
  table = render_table(
    ('ID', 'Occurred', 'Kind', 'Message'),
    [(x.id, x.occurred_at, x.kind, x.message) for x in logs],
  )
  return _with_notice(table, len(logs), has_more)


def format_decision_list(
  decisions: Sequence[DecisionRecord], has_more: bool
) -> str:
  table = render_table(
    ('ID', 'Decided', 'Goal', 'Stage', 'Task', 'Summary'),
    [
      (d.id, d.decided_at, d.goal_id, d.stage_id, d.task_id, d.summary)
      for d in decisions
    ],
  )
  return _with_notice(table, len(decisions), has_more)


def _blocker_table(blockers: Sequence[BlockerRecord]) -> str:
  return render_table(
    (
      'ID',
      'Status',
      'Goal',
      'Stage',
      'Task',
      'Description',
      'Required',
      'Resolution',
    ),
    [
      (
        b.id,
        b.status,
        b.goal_id,
        b.stage_id,
        b.task_id,
        b.description,
        b.required,
        b.resolution,
      )
      for b in blockers
    ],
  )


def format_blocker_list(
  blockers: Sequence[BlockerRecord], status_filter: str
) -> str:
  return f'Blockers (status={status_filter}):\n{_blocker_table(blockers)}'


def format_evidence_list(
  evidence: Sequence[EvidenceRecord], has_more: bool
) -> str:
  table = render_table(
    (
      'ID',
      'Captured',
      'Goal',
      'Stage',
      'Task',
      'Claim',
      'Source',
      'Result',
    ),
    [
      (
        e.id,
        e.captured_at,
        e.goal_id,
        e.stage_id,
        e.task_id,
        e.claim,
        e.source,
        e.result,
      )
      for e in evidence
    ],
  )
  return _with_notice(table, len(evidence), has_more)


def format_goal_show(d: GoalDetails) -> str:
  g = d.goal
  sections = [
    render_kv(
      (
        ('ID', g.id),
        ('Status', g.status),
        ('Reason', g.status_reason),
        ('Stages', g.stages),
        ('Text', g.text),
        ('Started', g.started_at),
        ('Achieved', g.achieved_at),
      )
    ),
    f'Tasks ({len(d.tasks)}):\n{format_task_list(d.tasks)}',
    f'Blockers ({len(d.blockers)}):\n{_blocker_table(d.blockers)}',
    f'Decisions ({len(d.decisions)}):\n'
    f'{format_decision_list(d.decisions, False)}',
    f'Evidence ({len(d.evidence)}):\n'
    f'{format_evidence_list(d.evidence, False)}',
  ]
  return '\n\n'.join(sections)


def format_task_show(d: TaskDetails) -> str:
  t = d.task
  sections = [
    render_kv(
      (
        ('ID', t.id),
        ('Status', t.status),
        ('Kind', t.kind),
        ('Priority', t.priority),
        ('Stage', t.stage_id),
        ('Goal', t.goal_id),
        ('Deps', t.dependencies),
        ('Tags', t.tags),
        ('Title', t.title),
        ('Purpose', t.purpose),
        ('Scope', t.scope),
        ('Exclusions', t.exclusions),
        ('Result', t.result),
        ('Completion evidence', t.completion_evidence),
        ('Started', t.started_at),
        ('Completed', t.completed_at),
      )
    ),
    *_ref_tier_sections(d.refs, include_empty=True),
    f'Logs ({len(d.logs)}):\n{format_task_logs(d.logs, False)}',
    f'Blockers ({len(d.blockers)}):\n{_blocker_table(d.blockers)}',
    f'Decisions ({len(d.decisions)}):\n'
    f'{format_decision_list(d.decisions, False)}',
    f'Evidence ({len(d.evidence)}):\n'
    f'{format_evidence_list(d.evidence, False)}',
  ]
  return '\n\n'.join(sections)


def render_handoff(data: HandoffData) -> str:
  p = data.project
  focus = (
    f'{data.focus.kind} {data.focus.id}'
    if data.focus is not None
    else 'none'
  )
  parts = [
    render_kv(
      (
        ('Project', p.name),
        ('Status', p.status),
        ('Charter complete', p.charter_complete),
        ('Objective', truncate_text(p.objective)),
        ('Summary', truncate_text(p.summary)),
        ('Next action', truncate_text(p.next_action)),
        ('Focus', focus),
      )
    )
  ]
  if data.active_goal is not None:
    g = data.active_goal
    parts.append(
      'Active goal:\n'
      + render_kv(
        (
          ('ID', g.id),
          ('Stages', g.stages),
          ('Text', truncate_text(g.text)),
        )
      )
    )
  if data.active_task is not None:
    t = data.active_task
    st_label = (
      f'{data.active_stage.id} ({truncate_text(data.active_stage.name)})'
      if data.active_stage is not None
      else t.stage_id
    )
    active_pairs: list[tuple[str, object]] = [
      ('ID', t.id),
      ('Kind', t.kind),
      ('Stage', st_label),
    ]
    if data.active_stage is not None:
      active_pairs.append(
        ('Stage strategy', truncate_text(data.active_stage.strategy))
      )
    active_pairs.extend(
      (
        ('Goal', t.goal_id),
        ('Deps', t.dependencies),
        ('Title', truncate_text(t.title)),
        ('Purpose', truncate_text(t.purpose)),
        ('Scope', truncate_text(t.scope)),
        ('Exclusions', truncate_text(t.exclusions)),
        ('Result', truncate_text(t.result)),
        ('Completion evidence', truncate_text(t.completion_evidence)),
      )
    )
    parts.append('Active task:\n' + render_kv(active_pairs))
  parts.extend(
    _ref_tier_sections(
      data.refs, include_empty=False, limit=HANDOFF_TEXT_LIMIT
    )
  )
  if data.open_blockers:
    tbl = render_table(
      ('ID', 'Goal', 'Task', 'Description', 'Required'),
      [
        (
          b.id,
          b.goal_id,
          b.task_id,
          truncate_text(b.description),
          truncate_text(b.required),
        )
        for b in data.open_blockers
      ],
    )
    parts.append(f'Open blockers ({len(data.open_blockers)}):\n{tbl}')
  if data.blocked_tasks:
    tbl = render_table(
      ('ID', 'Kind', 'Stage', 'Goal', 'Title'),
      [
        (
          t.id,
          t.kind,
          t.stage_id,
          t.goal_id,
          truncate_text(t.title),
        )
        for t in data.blocked_tasks
      ],
    )
    parts.append(f'Blocked tasks ({len(data.blocked_tasks)}):\n{tbl}')
  if data.blocked_goals:
    tbl = render_table(
      ('ID', 'Reason', 'Text'),
      [
        (
          g.id,
          truncate_text(g.status_reason),
          truncate_text(g.text),
        )
        for g in data.blocked_goals
      ],
    )
    parts.append(f'Blocked goals ({len(data.blocked_goals)}):\n{tbl}')
  if data.decisions:
    tbl = render_table(
      ('ID', 'Decided', 'Summary'),
      [
        (d.id, d.decided_at, truncate_text(d.summary))
        for d in data.decisions
      ],
    )
    n, total = len(data.decisions), data.decisions_total
    parts.append(f'Decisions ({n} of {total}):\n{tbl}')
  if data.evidence:
    tbl = render_table(
      ('ID', 'Captured', 'Claim', 'Result'),
      [
        (
          e.id,
          e.captured_at,
          truncate_text(e.claim),
          truncate_text(e.result),
        )
        for e in data.evidence
      ],
    )
    parts.append(
      f'Evidence ({len(data.evidence)} of {data.evidence_total}):\n{tbl}'
    )
  if data.task_logs:
    tbl = render_table(
      ('ID', 'Occurred', 'Kind', 'Message'),
      [
        (
          x.id,
          x.occurred_at,
          truncate_text(x.kind),
          truncate_text(x.message),
        )
        for x in reversed(data.task_logs)
      ],
    )
    n, total = len(data.task_logs), data.task_logs_total
    parts.append(f'Task logs ({n} of {total}):\n{tbl}')
  return '\n\n'.join(parts)
