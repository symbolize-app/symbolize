from __future__ import annotations

import base64
import json
import shlex
import sqlite3
import sys
from collections.abc import Callable, Iterator
from contextlib import contextmanager
from pathlib import Path

import click

from proj.db import (
  ProjectError,
  archive_project_db,
  create_project_db,
  open_project,
  open_project_dbs,
)
from proj.fmt import (
  JsonValue,
  dataclass_to_dict,
  format_blocker_list,
  format_decision_list,
  format_evidence_list,
  format_goal_list,
  format_goal_show,
  format_kind_list,
  format_project_list,
  format_project_show,
  format_ref_list,
  format_ref_status,
  format_stage_list,
  format_task_list,
  format_task_logs,
  format_task_show,
  render_handoff,
)
from proj.model import (
  GoalRef,
  ProjectSummary,
  parse_blocker_filter,
  parse_goal_ref,
  parse_task_status,
)
from proj.ops import (
  achieve_goal,
  achieve_stage,
  activate_goal,
  activate_task,
  add_ref,
  add_stage_dependency,
  add_task_dependency,
  add_task_tags,
  append_task_log,
  block_goal,
  block_task,
  cancel_goal,
  cancel_task,
  complete_task,
  create_blocker,
  create_decision,
  create_evidence,
  create_goal,
  create_kind,
  create_stage,
  create_task,
  remove_ref,
  remove_stage_dependency,
  remove_task_dependency,
  remove_task_tags,
  reopen_task,
  resolve_blocker,
  update_kind,
  update_project,
  update_stage,
  update_task,
)
from proj.read import (
  get_goal_text,
  list_blockers,
  list_decisions,
  list_evidence,
  list_goals,
  list_kinds,
  list_ready_tasks,
  list_refs,
  list_stages,
  list_task_logs,
  list_tasks,
  read_handoff,
  read_project,
  read_project_summary,
  show_goal,
  show_task,
)


def _root(ctx: click.Context) -> Path:
  if isinstance(ctx.obj, Path):
    return ctx.obj
  return Path(__file__).resolve().parent.parent


@contextmanager
def _guard() -> Iterator[None]:
  try:
    yield
  except (ProjectError, OSError, sqlite3.Error) as err:
    raise click.ClickException(str(err)) from err


def _opt_goal(raw: str | None) -> GoalRef | None:
  return parse_goal_ref(raw) if raw is not None else None


def _emit(
  payload: Callable[[], object],
  text: Callable[[], str],
  as_json: bool,
) -> None:
  if as_json:
    click.echo(json.dumps(payload(), ensure_ascii=False))
  else:
    click.echo(text())


def _harness_sync_reminder(name: str) -> str:
  quoted = shlex.quote(name)
  return (
    'Project plane only; sync the harness goal with '
    f'0 proj goal text {quoted} or 0 proj goal copy {quoted}.'
  )


def _emit_with_effects(
  payload_fn: Callable[[], dict[str, JsonValue]],
  base_text: Callable[[], str],
  as_json: bool,
  *,
  invalidated_stages: tuple[int, ...] = (),
  deferred_goal_id: int | None = None,
  deferred_task_id: int | None = None,
  unblocked_task_id: int | None = None,
  reactivated_goal_id: int | None = None,
  blocker_id: int | None = None,
  harness_sync_project: str | None = None,
) -> None:
  def _build_json() -> dict[str, JsonValue]:
    data = payload_fn()
    if invalidated_stages:
      data['invalidated_stages'] = list(invalidated_stages)
    if deferred_goal_id is not None:
      data['deferred_goal_id'] = deferred_goal_id
    if deferred_task_id is not None:
      data['deferred_task_id'] = deferred_task_id
    if unblocked_task_id is not None:
      data['unblocked_task_id'] = unblocked_task_id
    if reactivated_goal_id is not None:
      data['reactivated_goal_id'] = reactivated_goal_id
    if blocker_id is not None:
      data['blocker_id'] = blocker_id
    return data

  def _build_text() -> str:
    lines = [base_text()]
    if invalidated_stages:
      ids = ', '.join(str(i) for i in invalidated_stages)
      lines.append(f'Invalidated stages: {ids}')
    if unblocked_task_id is not None:
      lines.append(f'Unblocked task: {unblocked_task_id}')
    if reactivated_goal_id is not None:
      lines.append(f'Reactivated goal: {reactivated_goal_id}')
    if deferred_goal_id is not None:
      lines.append(f'Deferred goal: {deferred_goal_id}')
    if deferred_task_id is not None:
      lines.append(f'Deferred task: {deferred_task_id}')
    if blocker_id is not None:
      lines.append(f'Created blocker: {blocker_id}')
    if harness_sync_project is not None:
      lines.append(_harness_sync_reminder(harness_sync_project))
    return '\n'.join(lines)

  _emit(_build_json, _build_text, as_json)


@click.group(name='proj')
@click.option(
  '--root',
  type=click.Path(path_type=Path, file_okay=False),
  default=None,
  help='Repository root directory.',
)
@click.pass_context
def project_group(ctx: click.Context, root: Path | None) -> None:
  """Manage Symbolize project workflow databases."""
  if root is not None:
    ctx.obj = root
  elif not isinstance(ctx.obj, Path):
    ctx.obj = Path(__file__).resolve().parent.parent


@project_group.command('create')
@click.argument('name')
@click.option(
  '--objective', required=True, help='Project terminal objective.'
)
@click.option('--scope', default='', help='Project scope.')
@click.option(
  '--non-goals', default='', help='Explicit project non-goals.'
)
@click.option(
  '--constraints',
  default='',
  help='Constraints and authority boundaries.',
)
@click.option(
  '--acceptance',
  default='',
  help='Acceptance evidence for completion.',
)
@click.option('--summary', default='', help='Current situation summary.')
@click.option('--next-action', default='', help='Next bounded action.')
@click.option(
  '--replace',
  is_flag=True,
  help='Archive and replace an existing project.',
)
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def project_create(
  ctx: click.Context,
  name: str,
  objective: str,
  scope: str,
  non_goals: str,
  constraints: str,
  acceptance: str,
  summary: str,
  next_action: str,
  replace: bool,
  as_json: bool,
) -> None:
  """Create a project database."""
  r = _root(ctx)
  with _guard():
    res = create_project_db(
      r,
      name=name,
      objective=objective,
      scope=scope,
      non_goals=non_goals,
      constraints_text=constraints,
      acceptance=acceptance,
      summary=summary,
      next_action=next_action,
      replace=replace,
    )
    if as_json:
      try:
        with open_project(r, name, readonly=True) as conn:
          pv = read_project(conn, root=r)
      except (ProjectError, OSError, sqlite3.Error) as err:
        if res.archive_path is not None:
          suffix = (
            f' and {res.archive_dir}'
            if res.archive_dir is not None
            else ''
          )
          raise ProjectError(
            f'Created {name} at {res.path} (archived previous project at '
            f'{res.archive_path}{suffix}), but failed to read it back: '
            f'{err}'
          ) from err
        raise
      data = dataclass_to_dict(pv)
      if res.archive_path is not None:
        data['archive_path'] = str(res.archive_path)
        data['archive_dir'] = (
          str(res.archive_dir) if res.archive_dir is not None else None
        )
      click.echo(json.dumps(data, ensure_ascii=False))
      return
  lines = [f'Created {name}: {res.path}']
  if res.archive_path is not None:
    suffix = (
      f' (+ {res.archive_dir})' if res.archive_dir is not None else ''
    )
    lines.append(f'Archived previous {name}: {res.archive_path}{suffix}')
  click.echo('\n'.join(lines))


@project_group.command('list')
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def project_list(ctx: click.Context, as_json: bool) -> None:
  """List unarchived projects."""
  items: list[ProjectSummary] = []
  with _guard():
    for _, conn in open_project_dbs(_root(ctx)):
      items.append(read_project_summary(conn))
  _emit(
    lambda: [dataclass_to_dict(i) for i in items],
    lambda: format_project_list(items),
    as_json,
  )


@project_group.command('show')
@click.argument('name')
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def project_show(ctx: click.Context, name: str, as_json: bool) -> None:
  """Show project charter, state, and references."""
  r = _root(ctx)
  with _guard(), open_project(r, name, readonly=True) as conn:
    pv = read_project(conn, root=r)
  _emit(
    lambda: dataclass_to_dict(pv),
    lambda: format_project_show(pv),
    as_json,
  )


@project_group.command('handoff')
@click.argument('name')
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def project_handoff(ctx: click.Context, name: str, as_json: bool) -> None:
  """Show compact session handoff state."""
  r = _root(ctx)
  with _guard(), open_project(r, name, readonly=True) as conn:
    data = read_handoff(conn, root=r)
  _emit(
    lambda: dataclass_to_dict(data),
    lambda: render_handoff(data),
    as_json,
  )


@project_group.command('update')
@click.argument('name')
@click.option(
  '--objective', default=None, help='Project terminal objective.'
)
@click.option('--scope', default=None, help='Project scope.')
@click.option(
  '--non-goals', default=None, help='Explicit project non-goals.'
)
@click.option(
  '--constraints',
  default=None,
  help='Constraints and authority boundaries.',
)
@click.option(
  '--acceptance',
  default=None,
  help='Acceptance evidence for completion.',
)
@click.option('--summary', default=None, help='Current situation summary.')
@click.option('--next-action', default=None, help='Next bounded action.')
@click.option(
  '--re-charter',
  is_flag=True,
  help='Confirm post-execution charter edits that clear achievements.',
)
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def project_update(
  ctx: click.Context,
  name: str,
  objective: str | None,
  scope: str | None,
  non_goals: str | None,
  constraints: str | None,
  acceptance: str | None,
  summary: str | None,
  next_action: str | None,
  re_charter: bool,
  as_json: bool,
) -> None:
  """Update project summary, next action, or charter."""
  r = _root(ctx)
  with _guard(), open_project(r, name) as conn:
    res = update_project(
      conn,
      objective=objective,
      scope=scope,
      non_goals=non_goals,
      constraints_text=constraints,
      acceptance=acceptance,
      summary=summary,
      next_action=next_action,
      re_charter=re_charter,
      root=r,
    )
  _emit_with_effects(
    lambda: dataclass_to_dict(res.value),
    lambda: format_project_show(res.value),
    as_json,
    invalidated_stages=res.invalidated_stages,
  )


@project_group.command('archive')
@click.argument('name')
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def project_archive(ctx: click.Context, name: str, as_json: bool) -> None:
  """Archive a project database and working directory."""
  with _guard():
    res = archive_project_db(_root(ctx), name)
  _emit(
    lambda: {
      'name': name,
      'archive_path': str(res.archive_path),
      'archive_dir': (
        str(res.archive_dir) if res.archive_dir is not None else None
      ),
    },
    lambda: (
      f'Archived {name}: {res.archive_path} (+ {res.archive_dir})'
      if res.archive_dir is not None
      else f'Archived {name}: {res.archive_path}'
    ),
    as_json,
  )


@project_group.group('goal')
def goal_group() -> None:
  """Manage project goals."""


@goal_group.command('list')
@click.argument('name')
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def goal_list(ctx: click.Context, name: str, as_json: bool) -> None:
  """List project goals."""
  with _guard(), open_project(_root(ctx), name, readonly=True) as conn:
    goals = list_goals(conn)
  _emit(
    lambda: [dataclass_to_dict(g) for g in goals],
    lambda: format_goal_list(goals),
    as_json,
  )


@goal_group.command('create')
@click.argument('name')
@click.option('--text', required=True, help='Exact canonical goal text.')
@click.option(
  '--stage',
  'stages',
  multiple=True,
  required=True,
  help='Stage ID or name governed by the goal.',
)
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def goal_create(
  ctx: click.Context,
  name: str,
  text: str,
  stages: tuple[str, ...],
  as_json: bool,
) -> None:
  """Create and activate a project goal."""
  with _guard(), open_project(_root(ctx), name) as conn:
    res = create_goal(conn, text=text, stages=stages)
  _emit_with_effects(
    lambda: dataclass_to_dict(res.goal),
    lambda: f'Goal {res.goal.id}: {res.goal.status}',
    as_json,
    deferred_goal_id=res.deferred_goal_id,
    deferred_task_id=res.deferred_task_id,
    harness_sync_project=name,
  )


@goal_group.command('activate')
@click.argument('name')
@click.argument('goal')
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def goal_activate(
  ctx: click.Context, name: str, goal: str, as_json: bool
) -> None:
  """Activate a pending goal."""
  with _guard(), open_project(_root(ctx), name) as conn:
    res = activate_goal(conn, goal)
  _emit_with_effects(
    lambda: dataclass_to_dict(res.goal),
    lambda: f'Goal {res.goal.id}: {res.goal.status}',
    as_json,
    deferred_goal_id=res.deferred_goal_id,
    deferred_task_id=res.deferred_task_id,
    harness_sync_project=name,
  )


@goal_group.command('show')
@click.argument('name')
@click.argument('goal', default='active')
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def goal_show(
  ctx: click.Context, name: str, goal: str, as_json: bool
) -> None:
  """Show a goal and its linked records."""
  with _guard(), open_project(_root(ctx), name, readonly=True) as conn:
    d = show_goal(conn, goal)
  _emit(
    lambda: dataclass_to_dict(d),
    lambda: format_goal_show(d),
    as_json,
  )


@goal_group.command('text')
@click.argument('name')
@click.argument('goal', default='active')
@click.pass_context
def goal_text(ctx: click.Context, name: str, goal: str) -> None:
  """Print exact canonical goal text."""
  with _guard(), open_project(_root(ctx), name, readonly=True) as conn:
    text = get_goal_text(conn, goal)
  click.echo(text)


@goal_group.command('copy')
@click.argument('name')
@click.argument('goal', default='active')
@click.pass_context
def goal_copy(ctx: click.Context, name: str, goal: str) -> None:
  """Write exact goal text to terminal clipboard via OSC 52."""
  with _guard():
    with open_project(_root(ctx), name, readonly=True) as conn:
      text = get_goal_text(conn, goal)
    b64 = base64.b64encode(text.encode('utf-8')).decode('ascii')
    sys.stdout.write(f'\x1b]52;c;{b64}\x07')
    sys.stdout.flush()


@goal_group.command('achieve')
@click.argument('name')
@click.argument('goal', default='active')
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def goal_achieve(
  ctx: click.Context, name: str, goal: str, as_json: bool
) -> None:
  """Mark an active goal as achieved."""
  with _guard(), open_project(_root(ctx), name) as conn:
    g = achieve_goal(conn, goal)
  _emit(
    lambda: dataclass_to_dict(g),
    lambda: f'Goal {g.id}: {g.status}',
    as_json,
  )


@goal_group.command('block')
@click.argument('name')
@click.argument('goal', default='active')
@click.option(
  '--description', required=True, help='Blocker condition description.'
)
@click.option(
  '--required',
  required=True,
  help='Exact decision or capability required.',
)
@click.option('--impact', default='', help='Impact on the blocked target.')
@click.option(
  '--attempts', default='', help='Resolution attempts made so far.'
)
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def goal_block(
  ctx: click.Context,
  name: str,
  goal: str,
  description: str,
  required: str,
  impact: str,
  attempts: str,
  as_json: bool,
) -> None:
  """Block a goal with an open blocker."""
  with _guard(), open_project(_root(ctx), name) as conn:
    res = block_goal(
      conn,
      goal,
      description=description,
      required=required,
      impact=impact,
      attempts=attempts,
    )
  _emit_with_effects(
    lambda: dataclass_to_dict(res.entity),
    lambda: f'Goal {res.entity.id}: {res.entity.status}',
    as_json,
    blocker_id=res.blocker_id,
  )


@goal_group.command('cancel')
@click.argument('name')
@click.argument('goal', default='active')
@click.option(
  '--reason', default='', help='Reason for cancelling the goal.'
)
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def goal_cancel(
  ctx: click.Context, name: str, goal: str, reason: str, as_json: bool
) -> None:
  """Cancel a goal without claiming achievement."""
  with _guard(), open_project(_root(ctx), name) as conn:
    g = cancel_goal(conn, goal, reason=reason)
  _emit(
    lambda: dataclass_to_dict(g),
    lambda: f'Goal {g.id}: {g.status}',
    as_json,
  )


@project_group.group('kind')
def kind_group() -> None:
  """Manage task kinds."""


@kind_group.command('list')
@click.argument('name')
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def kind_list(ctx: click.Context, name: str, as_json: bool) -> None:
  """List allowed task kinds."""
  with _guard(), open_project(_root(ctx), name, readonly=True) as conn:
    kinds = list_kinds(conn)
  _emit(
    lambda: [dataclass_to_dict(k) for k in kinds],
    lambda: format_kind_list(kinds),
    as_json,
  )


@kind_group.command('create')
@click.argument('name')
@click.argument('kind')
@click.option(
  '--summary', required=True, help='Concise summary of the task kind.'
)
@click.option(
  '--requires-strategy/--no-requires-strategy',
  default=True,
  help='Require substantive stage strategy before activation.',
)
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def kind_create(
  ctx: click.Context,
  name: str,
  kind: str,
  summary: str,
  requires_strategy: bool,
  as_json: bool,
) -> None:
  """Create a task kind."""
  with _guard(), open_project(_root(ctx), name) as conn:
    k = create_kind(
      conn,
      name=kind,
      summary=summary,
      requires_strategy=requires_strategy,
    )
  _emit(
    lambda: dataclass_to_dict(k),
    lambda: f'Kind {k.name}: requires_strategy={k.requires_strategy}',
    as_json,
  )


@kind_group.command('update')
@click.argument('name')
@click.argument('kind')
@click.option(
  '--summary', default=None, help='Concise summary of the task kind.'
)
@click.option(
  '--requires-strategy/--no-requires-strategy',
  default=None,
  help='Require substantive stage strategy before activation.',
)
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def kind_update(
  ctx: click.Context,
  name: str,
  kind: str,
  summary: str | None,
  requires_strategy: bool | None,
  as_json: bool,
) -> None:
  """Update a task kind summary or strategy requirement."""
  with _guard(), open_project(_root(ctx), name) as conn:
    k = update_kind(
      conn,
      kind,
      summary=summary,
      requires_strategy=requires_strategy,
    )
  _emit(
    lambda: dataclass_to_dict(k),
    lambda: f'Kind {k.name}: requires_strategy={k.requires_strategy}',
    as_json,
  )


@project_group.group('stage')
def stage_group() -> None:
  """Manage project stages."""


@stage_group.command('list')
@click.argument('name')
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def stage_list(ctx: click.Context, name: str, as_json: bool) -> None:
  """List project stages."""
  with _guard(), open_project(_root(ctx), name, readonly=True) as conn:
    stages = list_stages(conn)
  _emit(
    lambda: [dataclass_to_dict(s) for s in stages],
    lambda: format_stage_list(stages),
    as_json,
  )


@stage_group.command('create')
@click.argument('name')
@click.argument('stage_name')
@click.option(
  '--outcome', required=True, help='Intermediate stage outcome.'
)
@click.option(
  '--strategy', default='', help='Current stage method or strategy.'
)
@click.option('--purpose', default='', help='Stage purpose.')
@click.option(
  '--entry-conditions',
  default='',
  help='Conditions required to enter the stage.',
)
@click.option(
  '--exit-evidence',
  default='',
  help='Evidence required to achieve the stage.',
)
@click.option(
  '--position',
  type=int,
  default=None,
  help='Ordering position in stage lists.',
)
@click.option(
  '--depends-on',
  multiple=True,
  help='Prerequisite stage ID or name.',
)
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def stage_create(
  ctx: click.Context,
  name: str,
  stage_name: str,
  outcome: str,
  strategy: str,
  purpose: str,
  entry_conditions: str,
  exit_evidence: str,
  position: int | None,
  depends_on: tuple[str, ...],
  as_json: bool,
) -> None:
  """Create a project stage."""
  with _guard(), open_project(_root(ctx), name) as conn:
    s = create_stage(
      conn,
      name=stage_name,
      outcome=outcome,
      strategy=strategy,
      purpose=purpose,
      entry_conditions=entry_conditions,
      exit_evidence=exit_evidence,
      position=position,
      dependencies=depends_on,
    )
  _emit(
    lambda: dataclass_to_dict(s),
    lambda: f'Stage {s.id} ({s.name}): {s.status}',
    as_json,
  )


@stage_group.command('update')
@click.argument('name')
@click.argument('stage')
@click.option('--stage-name', default=None, help='New stage name.')
@click.option(
  '--outcome', default=None, help='Intermediate stage outcome.'
)
@click.option(
  '--strategy', default=None, help='Current stage method or strategy.'
)
@click.option('--purpose', default=None, help='Stage purpose.')
@click.option(
  '--entry-conditions',
  default=None,
  help='Conditions required to enter the stage.',
)
@click.option(
  '--exit-evidence',
  default=None,
  help='Evidence required to achieve the stage.',
)
@click.option(
  '--position',
  type=int,
  default=None,
  help='Ordering position in stage lists.',
)
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def stage_update(
  ctx: click.Context,
  name: str,
  stage: str,
  stage_name: str | None,
  outcome: str | None,
  strategy: str | None,
  purpose: str | None,
  entry_conditions: str | None,
  exit_evidence: str | None,
  position: int | None,
  as_json: bool,
) -> None:
  """Update a stage contract, strategy, or metadata."""
  with _guard(), open_project(_root(ctx), name) as conn:
    res = update_stage(
      conn,
      stage,
      name=stage_name,
      outcome=outcome,
      strategy=strategy,
      purpose=purpose,
      entry_conditions=entry_conditions,
      exit_evidence=exit_evidence,
      position=position,
    )
  _emit_with_effects(
    lambda: dataclass_to_dict(res.value),
    lambda: f'Stage {res.value.id} ({res.value.name}): {res.value.status}',
    as_json,
    invalidated_stages=res.invalidated_stages,
  )


@stage_group.command('achieve')
@click.argument('name')
@click.argument('stage')
@click.option(
  '--evidence',
  type=int,
  required=True,
  help='Stage-linked evidence ID proving achievement.',
)
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def stage_achieve(
  ctx: click.Context, name: str, stage: str, evidence: int, as_json: bool
) -> None:
  """Mark a stage as achieved with linked evidence."""
  with _guard(), open_project(_root(ctx), name) as conn:
    s = achieve_stage(conn, stage, evidence)
  _emit(
    lambda: dataclass_to_dict(s),
    lambda: f'Stage {s.id} ({s.name}): {s.status}',
    as_json,
  )


@stage_group.command('add-dependency')
@click.argument('name')
@click.argument('stage')
@click.argument('dependency')
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def stage_add_dependency(
  ctx: click.Context,
  name: str,
  stage: str,
  dependency: str,
  as_json: bool,
) -> None:
  """Add a prerequisite stage dependency."""
  with _guard(), open_project(_root(ctx), name) as conn:
    res = add_stage_dependency(conn, stage, dependency)
  _emit_with_effects(
    lambda: dataclass_to_dict(res.value),
    lambda: f'Stage {res.value.id} ({res.value.name}): {res.value.status}',
    as_json,
    invalidated_stages=res.invalidated_stages,
  )


@stage_group.command('remove-dependency')
@click.argument('name')
@click.argument('stage')
@click.argument('dependency')
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def stage_remove_dependency(
  ctx: click.Context,
  name: str,
  stage: str,
  dependency: str,
  as_json: bool,
) -> None:
  """Remove a prerequisite stage dependency."""
  with _guard(), open_project(_root(ctx), name) as conn:
    s = remove_stage_dependency(conn, stage, dependency)
  _emit(
    lambda: dataclass_to_dict(s),
    lambda: f'Stage {s.id} ({s.name}): {s.status}',
    as_json,
  )


@project_group.group('task')
def task_group() -> None:
  """Manage project tasks."""


@task_group.command('list')
@click.argument('name')
@click.option('--stage', default=None, help='Filter by stage ID or name.')
@click.option(
  '--status',
  type=click.Choice(
    ['pending', 'active', 'blocked', 'completed', 'cancelled']
  ),
  default=None,
  help='Filter by task status.',
)
@click.option('--goal', default=None, help='Filter by goal ID or active.')
@click.option('--kind', default=None, help='Filter by task kind name.')
@click.option('--tag', default=None, help='Filter by task tag.')
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def task_list(
  ctx: click.Context,
  name: str,
  stage: str | None,
  status: str | None,
  goal: str | None,
  kind: str | None,
  tag: str | None,
  as_json: bool,
) -> None:
  """List project tasks."""
  with _guard():
    typed_status = (
      parse_task_status(status) if status is not None else None
    )
    with open_project(_root(ctx), name, readonly=True) as conn:
      tasks = list_tasks(
        conn,
        stage=stage,
        status=typed_status,
        goal=_opt_goal(goal),
        kind=kind,
        tag=tag,
      )
  _emit(
    lambda: [dataclass_to_dict(t) for t in tasks],
    lambda: format_task_list(tasks),
    as_json,
  )


@task_group.command('ready')
@click.argument('name')
@click.option('--stage', default=None, help='Filter by stage ID or name.')
@click.option('--goal', default=None, help='Filter by goal ID or active.')
@click.option('--kind', default=None, help='Filter by task kind name.')
@click.option('--tag', default=None, help='Filter by task tag.')
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def task_ready(
  ctx: click.Context,
  name: str,
  stage: str | None,
  goal: str | None,
  kind: str | None,
  tag: str | None,
  as_json: bool,
) -> None:
  """List pending tasks ready for activation."""
  with _guard(), open_project(_root(ctx), name, readonly=True) as conn:
    tasks = list_ready_tasks(
      conn, stage=stage, goal=_opt_goal(goal), kind=kind, tag=tag
    )
  _emit(
    lambda: [dataclass_to_dict(t) for t in tasks],
    lambda: format_task_list(tasks),
    as_json,
  )


@task_group.command('create')
@click.argument('name')
@click.option('--title', required=True, help='Bounded task title.')
@click.option(
  '--stage', default=None, help='Stage ID or name owning the task.'
)
@click.option(
  '--goal', default=None, help='Goal ID or active governing the task.'
)
@click.option('--kind', default=None, help='Task kind name.')
@click.option('--purpose', default='', help='Why the task is needed.')
@click.option(
  '--scope', default='', help='Work authorized inside the task.'
)
@click.option(
  '--exclusions', default='', help='Work excluded from the task.'
)
@click.option('--result', default='', help='Required completion result.')
@click.option(
  '--completion-evidence',
  default='',
  help='Evidence criterion establishing completion.',
)
@click.option(
  '--priority',
  type=int,
  default=0,
  help='Ordering priority (higher runs first).',
)
@click.option(
  '--depends-on',
  multiple=True,
  type=int,
  help='Prerequisite task ID.',
)
@click.option(
  '--tag', 'tags', multiple=True, help='Tag attached to the task.'
)
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def task_create(
  ctx: click.Context,
  name: str,
  title: str,
  stage: str | None,
  goal: str | None,
  kind: str | None,
  purpose: str,
  scope: str,
  exclusions: str,
  result: str,
  completion_evidence: str,
  priority: int,
  depends_on: tuple[int, ...],
  tags: tuple[str, ...],
  as_json: bool,
) -> None:
  """Create a project task."""
  with _guard(), open_project(_root(ctx), name) as conn:
    res = create_task(
      conn,
      title=title,
      stage=stage,
      goal=_opt_goal(goal),
      kind=kind,
      purpose=purpose,
      scope=scope,
      exclusions=exclusions,
      result=result,
      completion_evidence=completion_evidence,
      priority=priority,
      dependencies=depends_on,
      tags=tags,
    )
  _emit_with_effects(
    lambda: dataclass_to_dict(res.value),
    lambda: f'Task {res.value.id}: {res.value.status}',
    as_json,
    invalidated_stages=res.invalidated_stages,
  )


@task_group.command('show')
@click.argument('name')
@click.argument('task_id', metavar='TASK', type=int)
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def task_show(
  ctx: click.Context, name: str, task_id: int, as_json: bool
) -> None:
  """Show a task, its references, and linked records."""
  r = _root(ctx)
  with _guard(), open_project(r, name, readonly=True) as conn:
    d = show_task(conn, task_id, root=r)
  _emit(
    lambda: dataclass_to_dict(d),
    lambda: format_task_show(d),
    as_json,
  )


@task_group.command('list-logs')
@click.argument('name')
@click.argument('task_id', metavar='TASK', type=int)
@click.option(
  '--limit', type=int, default=20, help='Maximum number of rows to show.'
)
@click.option(
  '--since',
  type=int,
  default=None,
  help='Include logs at or after this Unix timestamp.',
)
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def task_list_logs(
  ctx: click.Context,
  name: str,
  task_id: int,
  limit: int,
  since: int | None,
  as_json: bool,
) -> None:
  """List log entries for a task."""
  with _guard(), open_project(_root(ctx), name, readonly=True) as conn:
    rows, more = list_task_logs(conn, task_id, limit=limit, since=since)
  _emit(
    lambda: {
      'items': [dataclass_to_dict(r) for r in rows],
      'has_more': more,
    },
    lambda: format_task_logs(rows, more),
    as_json,
  )


@task_group.command('activate')
@click.argument('name')
@click.argument('task_id', metavar='TASK', type=int)
@click.option(
  '--kind',
  default=None,
  help='Bind task kind atomically before activation.',
)
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def task_activate(
  ctx: click.Context,
  name: str,
  task_id: int,
  kind: str | None,
  as_json: bool,
) -> None:
  """Activate a ready pending task."""
  with _guard(), open_project(_root(ctx), name) as conn:
    res = activate_task(conn, task_id, kind=kind)
  _emit_with_effects(
    lambda: dataclass_to_dict(res.task),
    lambda: f'Task {res.task.id}: {res.task.status}',
    as_json,
    deferred_task_id=res.deferred_task_id,
  )


@task_group.command('add-log')
@click.argument('name')
@click.argument('task_id', metavar='TASK', type=int)
@click.argument('message')
@click.option('--kind', default='note', help='Log entry category.')
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def task_add_log(
  ctx: click.Context,
  name: str,
  task_id: int,
  message: str,
  kind: str,
  as_json: bool,
) -> None:
  """Append a log entry to a task."""
  with _guard(), open_project(_root(ctx), name) as conn:
    entry = append_task_log(conn, task_id, message, kind=kind)
  _emit(
    lambda: dataclass_to_dict(entry),
    lambda: f'Log {entry.id}',
    as_json,
  )


@task_group.command('update')
@click.argument('name')
@click.argument('task_id', metavar='TASK', type=int)
@click.option('--title', default=None, help='Bounded task title.')
@click.option(
  '--stage', default=None, help='Stage ID or name owning the task.'
)
@click.option(
  '--goal', default=None, help='Goal ID or active governing the task.'
)
@click.option('--no-goal', is_flag=True, help='Clear the task goal link.')
@click.option('--kind', default=None, help='Task kind name.')
@click.option('--purpose', default=None, help='Why the task is needed.')
@click.option(
  '--scope', default=None, help='Work authorized inside the task.'
)
@click.option(
  '--exclusions', default=None, help='Work excluded from the task.'
)
@click.option('--result', default=None, help='Required completion result.')
@click.option(
  '--completion-evidence',
  default=None,
  help='Evidence criterion establishing completion.',
)
@click.option(
  '--priority',
  type=int,
  default=None,
  help='Ordering priority (higher runs first).',
)
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def task_update(
  ctx: click.Context,
  name: str,
  task_id: int,
  title: str | None,
  stage: str | None,
  goal: str | None,
  no_goal: bool,
  kind: str | None,
  purpose: str | None,
  scope: str | None,
  exclusions: str | None,
  result: str | None,
  completion_evidence: str | None,
  priority: int | None,
  as_json: bool,
) -> None:
  """Update task fields or relationships."""
  with _guard(), open_project(_root(ctx), name) as conn:
    res = update_task(
      conn,
      task_id,
      title=title,
      stage=stage,
      goal=_opt_goal(goal),
      clear_goal=no_goal,
      kind=kind,
      purpose=purpose,
      scope=scope,
      exclusions=exclusions,
      result=result,
      completion_evidence=completion_evidence,
      priority=priority,
    )
  _emit_with_effects(
    lambda: dataclass_to_dict(res.value),
    lambda: f'Task {res.value.id}: {res.value.status}',
    as_json,
    invalidated_stages=res.invalidated_stages,
  )


@task_group.command('complete')
@click.argument('name')
@click.argument('task_id', metavar='TASK', type=int)
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def task_complete(
  ctx: click.Context, name: str, task_id: int, as_json: bool
) -> None:
  """Mark an active task as completed."""
  with _guard(), open_project(_root(ctx), name) as conn:
    t = complete_task(conn, task_id)
  _emit(
    lambda: dataclass_to_dict(t),
    lambda: f'Task {t.id}: {t.status}',
    as_json,
  )


@task_group.command('block')
@click.argument('name')
@click.argument('task_id', metavar='TASK', type=int)
@click.option(
  '--description', required=True, help='Blocker condition description.'
)
@click.option(
  '--required',
  required=True,
  help='Exact decision or capability required.',
)
@click.option('--impact', default='', help='Impact on the blocked target.')
@click.option(
  '--attempts', default='', help='Resolution attempts made so far.'
)
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def task_block(
  ctx: click.Context,
  name: str,
  task_id: int,
  description: str,
  required: str,
  impact: str,
  attempts: str,
  as_json: bool,
) -> None:
  """Block a task with an open blocker."""
  with _guard(), open_project(_root(ctx), name) as conn:
    res = block_task(
      conn,
      task_id,
      description=description,
      required=required,
      impact=impact,
      attempts=attempts,
    )
  _emit_with_effects(
    lambda: dataclass_to_dict(res.entity),
    lambda: f'Task {res.entity.id}: {res.entity.status}',
    as_json,
    blocker_id=res.blocker_id,
  )


@task_group.command('reopen')
@click.argument('name')
@click.argument('task_id', metavar='TASK', type=int)
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def task_reopen(
  ctx: click.Context, name: str, task_id: int, as_json: bool
) -> None:
  """Reopen a completed or cancelled task."""
  with _guard(), open_project(_root(ctx), name) as conn:
    res = reopen_task(conn, task_id)
  _emit_with_effects(
    lambda: dataclass_to_dict(res.value),
    lambda: f'Task {res.value.id}: {res.value.status}',
    as_json,
    invalidated_stages=res.invalidated_stages,
  )


@task_group.command('cancel')
@click.argument('name')
@click.argument('task_id', metavar='TASK', type=int)
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def task_cancel(
  ctx: click.Context, name: str, task_id: int, as_json: bool
) -> None:
  """Cancel a task without claiming completion."""
  with _guard(), open_project(_root(ctx), name) as conn:
    t = cancel_task(conn, task_id)
  _emit(
    lambda: dataclass_to_dict(t),
    lambda: f'Task {t.id}: {t.status}',
    as_json,
  )


@task_group.command('add-tag')
@click.argument('name')
@click.argument('task_id', metavar='TASK', type=int)
@click.argument('tags', nargs=-1, required=True)
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def task_add_tag(
  ctx: click.Context,
  name: str,
  task_id: int,
  tags: tuple[str, ...],
  as_json: bool,
) -> None:
  """Add tags to a task."""
  with _guard(), open_project(_root(ctx), name) as conn:
    t = add_task_tags(conn, task_id, tags)
  _emit(
    lambda: dataclass_to_dict(t),
    lambda: f'Task {t.id}: {t.tags}',
    as_json,
  )


@task_group.command('remove-tag')
@click.argument('name')
@click.argument('task_id', metavar='TASK', type=int)
@click.argument('tags', nargs=-1, required=True)
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def task_remove_tag(
  ctx: click.Context,
  name: str,
  task_id: int,
  tags: tuple[str, ...],
  as_json: bool,
) -> None:
  """Remove tags from a task."""
  with _guard(), open_project(_root(ctx), name) as conn:
    t = remove_task_tags(conn, task_id, tags)
  _emit(
    lambda: dataclass_to_dict(t),
    lambda: f'Task {t.id}: {t.tags}',
    as_json,
  )


@task_group.command('add-dependency')
@click.argument('name')
@click.argument('task_id', metavar='TASK', type=int)
@click.argument('dependency_id', metavar='DEPENDENCY', type=int)
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def task_add_dependency(
  ctx: click.Context,
  name: str,
  task_id: int,
  dependency_id: int,
  as_json: bool,
) -> None:
  """Add a prerequisite task dependency."""
  with _guard(), open_project(_root(ctx), name) as conn:
    t = add_task_dependency(conn, task_id, dependency_id)
  _emit(
    lambda: dataclass_to_dict(t),
    lambda: f'Task {t.id}: {t.dependencies}',
    as_json,
  )


@task_group.command('remove-dependency')
@click.argument('name')
@click.argument('task_id', metavar='TASK', type=int)
@click.argument('dependency_id', metavar='DEPENDENCY', type=int)
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def task_remove_dependency(
  ctx: click.Context,
  name: str,
  task_id: int,
  dependency_id: int,
  as_json: bool,
) -> None:
  """Remove a prerequisite task dependency."""
  with _guard(), open_project(_root(ctx), name) as conn:
    t = remove_task_dependency(conn, task_id, dependency_id)
  _emit(
    lambda: dataclass_to_dict(t),
    lambda: f'Task {t.id}: {t.dependencies}',
    as_json,
  )


@project_group.group('decision')
def decision_group() -> None:
  """Record and inspect project decisions."""


@decision_group.command('create')
@click.argument('name')
@click.option('--summary', required=True, help='Decision summary.')
@click.option(
  '--rationale', default='', help='Rationale supporting the decision.'
)
@click.option(
  '--alternatives', default='', help='Alternatives considered.'
)
@click.option(
  '--consequences',
  default='',
  help='Expected consequences and trade-offs.',
)
@click.option(
  '--task', 'task_id', type=int, default=None, help='Linked task ID.'
)
@click.option('--stage', default=None, help='Linked stage ID or name.')
@click.option('--goal', default=None, help='Linked goal ID or active.')
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def decision_create(
  ctx: click.Context,
  name: str,
  summary: str,
  rationale: str,
  alternatives: str,
  consequences: str,
  task_id: int | None,
  stage: str | None,
  goal: str | None,
  as_json: bool,
) -> None:
  """Record a project decision."""
  with _guard(), open_project(_root(ctx), name) as conn:
    d = create_decision(
      conn,
      summary=summary,
      rationale=rationale,
      alternatives=alternatives,
      consequences=consequences,
      task_id=task_id,
      stage=stage,
      goal=_opt_goal(goal),
    )
  _emit(
    lambda: dataclass_to_dict(d),
    lambda: f'Decision {d.id}',
    as_json,
  )


@decision_group.command('list')
@click.argument('name')
@click.option(
  '--limit', type=int, default=20, help='Maximum number of rows to show.'
)
@click.option('--stage', default=None, help='Filter by stage ID or name.')
@click.option(
  '--task', 'task_id', type=int, default=None, help='Filter by task ID.'
)
@click.option('--goal', default=None, help='Filter by goal ID or active.')
@click.option(
  '--no-task',
  is_flag=True,
  help='Match only records without a linked task.',
)
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def decision_list(
  ctx: click.Context,
  name: str,
  limit: int,
  stage: str | None,
  task_id: int | None,
  goal: str | None,
  no_task: bool,
  as_json: bool,
) -> None:
  """List project decisions."""
  with _guard(), open_project(_root(ctx), name, readonly=True) as conn:
    rows, more = list_decisions(
      conn,
      limit=limit,
      stage=stage,
      task_id=task_id,
      goal=_opt_goal(goal),
      no_task=no_task,
    )
  _emit(
    lambda: {
      'items': [dataclass_to_dict(r) for r in rows],
      'has_more': more,
    },
    lambda: format_decision_list(rows, more),
    as_json,
  )


@project_group.group('blocker')
def blocker_group() -> None:
  """Record and resolve project blockers."""


@blocker_group.command('create')
@click.argument('name')
@click.option(
  '--description', required=True, help='Blocker condition description.'
)
@click.option(
  '--required',
  required=True,
  help='Exact decision or capability required.',
)
@click.option(
  '--task', 'task_id', type=int, default=None, help='Target task ID.'
)
@click.option('--goal', default=None, help='Target goal ID or active.')
@click.option('--stage', default=None, help='Context stage ID or name.')
@click.option('--impact', default='', help='Impact on the blocked target.')
@click.option(
  '--attempts', default='', help='Resolution attempts made so far.'
)
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def blocker_create(
  ctx: click.Context,
  name: str,
  description: str,
  required: str,
  task_id: int | None,
  goal: str | None,
  stage: str | None,
  impact: str,
  attempts: str,
  as_json: bool,
) -> None:
  """Create a blocker targeting a task or goal."""
  with _guard(), open_project(_root(ctx), name) as conn:
    b = create_blocker(
      conn,
      description=description,
      required=required,
      task_id=task_id,
      goal=_opt_goal(goal),
      stage=stage,
      impact=impact,
      attempts=attempts,
    )
  _emit(
    lambda: dataclass_to_dict(b),
    lambda: f'Blocker {b.id}: {b.status}',
    as_json,
  )


@blocker_group.command('list')
@click.argument('name')
@click.option(
  '--status',
  type=click.Choice(['open', 'resolved', 'withdrawn', 'all']),
  default='open',
  help='Filter by blocker status.',
)
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def blocker_list(
  ctx: click.Context, name: str, status: str, as_json: bool
) -> None:
  """List project blockers."""
  with _guard():
    typed_status = parse_blocker_filter(status)
    with open_project(_root(ctx), name, readonly=True) as conn:
      rows = list_blockers(conn, status=typed_status)
  _emit(
    lambda: [dataclass_to_dict(r) for r in rows],
    lambda: format_blocker_list(rows, typed_status),
    as_json,
  )


@blocker_group.command('resolve')
@click.argument('name')
@click.argument('blocker_id', metavar='BLOCKER', type=int)
@click.option('--resolution', required=True, help='Resolution summary.')
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def blocker_resolve(
  ctx: click.Context,
  name: str,
  blocker_id: int,
  resolution: str,
  as_json: bool,
) -> None:
  """Resolve an open blocker."""
  with _guard(), open_project(_root(ctx), name) as conn:
    res = resolve_blocker(conn, blocker_id, resolution=resolution)
  _emit_with_effects(
    lambda: dataclass_to_dict(res.blocker),
    lambda: f'Blocker {res.blocker.id}: {res.blocker.status}',
    as_json,
    unblocked_task_id=res.unblocked_task_id,
    reactivated_goal_id=res.reactivated_goal_id,
    deferred_goal_id=res.deferred_goal_id,
    deferred_task_id=res.deferred_task_id,
    harness_sync_project=(
      name if res.reactivated_goal_id is not None else None
    ),
  )


@project_group.group('evidence')
def evidence_group() -> None:
  """Record and inspect project evidence."""


@evidence_group.command('create')
@click.argument('name')
@click.option('--claim', required=True, help='Evidence claim established.')
@click.option(
  '--source', default='', help='Source command, file, or observation.'
)
@click.option('--result', default='', help='Observed result or outcome.')
@click.option(
  '--task', 'task_id', type=int, default=None, help='Linked task ID.'
)
@click.option('--stage', default=None, help='Linked stage ID or name.')
@click.option('--goal', default=None, help='Linked goal ID or active.')
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def evidence_create(
  ctx: click.Context,
  name: str,
  claim: str,
  source: str,
  result: str,
  task_id: int | None,
  stage: str | None,
  goal: str | None,
  as_json: bool,
) -> None:
  """Record project evidence."""
  with _guard(), open_project(_root(ctx), name) as conn:
    e = create_evidence(
      conn,
      claim=claim,
      source=source,
      result=result,
      task_id=task_id,
      stage=stage,
      goal=_opt_goal(goal),
    )
  _emit(
    lambda: dataclass_to_dict(e),
    lambda: f'Evidence {e.id}',
    as_json,
  )


@evidence_group.command('list')
@click.argument('name')
@click.option(
  '--limit', type=int, default=20, help='Maximum number of rows to show.'
)
@click.option('--stage', default=None, help='Filter by stage ID or name.')
@click.option(
  '--task', 'task_id', type=int, default=None, help='Filter by task ID.'
)
@click.option('--goal', default=None, help='Filter by goal ID or active.')
@click.option(
  '--no-task',
  is_flag=True,
  help='Match only records without a linked task.',
)
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def evidence_list(
  ctx: click.Context,
  name: str,
  limit: int,
  stage: str | None,
  task_id: int | None,
  goal: str | None,
  no_task: bool,
  as_json: bool,
) -> None:
  """List project evidence."""
  with _guard(), open_project(_root(ctx), name, readonly=True) as conn:
    rows, more = list_evidence(
      conn,
      limit=limit,
      stage=stage,
      task_id=task_id,
      goal=_opt_goal(goal),
      no_task=no_task,
    )
  _emit(
    lambda: {
      'items': [dataclass_to_dict(r) for r in rows],
      'has_more': more,
    },
    lambda: format_evidence_list(rows, more),
    as_json,
  )


@project_group.group('ref')
def ref_group() -> None:
  """Manage project, stage, and task file references."""


@ref_group.command('list')
@click.argument('name')
@click.option('--stage', default=None, help='Stage ID or name to inspect.')
@click.option(
  '--task', 'task_id', type=int, default=None, help='Task ID to inspect.'
)
@click.option(
  '--direct',
  is_flag=True,
  help='Show only direct entries without inheritance.',
)
@click.option(
  '--required-reading/--no-required-reading',
  default=None,
  help='Filter by required-reading status.',
)
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def ref_list(
  ctx: click.Context,
  name: str,
  stage: str | None,
  task_id: int | None,
  direct: bool,
  required_reading: bool | None,
  as_json: bool,
) -> None:
  """List project, stage, or task references."""
  r = _root(ctx)
  with _guard(), open_project(r, name, readonly=True) as conn:
    items = list_refs(
      conn,
      stage=stage,
      task=task_id,
      direct=direct,
      required_reading=required_reading,
      root=r,
    )
  _emit(
    lambda: [dataclass_to_dict(item) for item in items],
    lambda: format_ref_list(items),
    as_json,
  )


@ref_group.command('add')
@click.argument('name')
@click.argument('path')
@click.option(
  '--scope',
  default='',
  help='Optional section or line scope inside the file.',
)
@click.option(
  '--description',
  '--desc',
  'description',
  default=None,
  help=(
    'Describe the reference relationship to the project, stage, or task.'
  ),
)
@click.option(
  '--required-reading/--no-required-reading',
  default=None,
  help='Mark entry as upfront required reading.',
)
@click.option(
  '--stage',
  default=None,
  help='Attach reference to a stage ID or name.',
)
@click.option(
  '--task',
  'task_id',
  type=int,
  default=None,
  help='Attach reference to a task ID.',
)
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def ref_add(
  ctx: click.Context,
  name: str,
  path: str,
  scope: str,
  description: str | None,
  required_reading: bool | None,
  stage: str | None,
  task_id: int | None,
  as_json: bool,
) -> None:
  """Add or update a file reference."""
  r = _root(ctx)
  with _guard(), open_project(r, name) as conn:
    item = add_ref(
      conn,
      path,
      scope=scope,
      description=description,
      required_reading=required_reading,
      stage=stage,
      task=task_id,
      root=r,
    )

  def _fmt_ref_add() -> str:
    scope_part = f' [{item.scope}]' if item.scope else ''
    status = format_ref_status(item.missing)
    return (
      f'Ref {item.path}{scope_part} '
      f'(required_reading={item.required_reading}): {status}'
    )

  _emit(lambda: dataclass_to_dict(item), _fmt_ref_add, as_json)


@ref_group.command('remove')
@click.argument('name')
@click.argument('path')
@click.option(
  '--scope',
  default='',
  help='Optional section or line scope inside the file.',
)
@click.option(
  '--stage',
  default=None,
  help='Remove reference from a stage ID or name.',
)
@click.option(
  '--task',
  'task_id',
  type=int,
  default=None,
  help='Remove reference from a task ID.',
)
@click.option('--json', 'as_json', is_flag=True, help='Emit JSON output.')
@click.pass_context
def ref_remove(
  ctx: click.Context,
  name: str,
  path: str,
  scope: str,
  stage: str | None,
  task_id: int | None,
  as_json: bool,
) -> None:
  """Remove a file reference by path and scope."""
  with _guard(), open_project(_root(ctx), name) as conn:
    removed_path, removed_scope = remove_ref(
      conn, path, scope=scope, stage=stage, task=task_id
    )

  def _fmt_ref_remove() -> str:
    scope_part = f' [{removed_scope}]' if removed_scope else ''
    return f'Removed ref: {removed_path}{scope_part}'

  _emit(
    lambda: {'removed': removed_path, 'scope': removed_scope},
    _fmt_ref_remove,
    as_json,
  )
