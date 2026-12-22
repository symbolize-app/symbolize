from __future__ import annotations

import sqlite3
from collections.abc import Iterator
from pathlib import Path

import pytest

import proj.model as model_mod
import proj.ops as ops_mod
import proj.read as read_mod
from proj.db import ProjectError, connect_memory, init_project
from proj.fmt import dataclass_to_dict
from proj.model import (
  BlockedResult,
  BlockerRecord,
  BlockerResolution,
  DecisionRecord,
  EvidenceRecord,
  GoalActivation,
  GoalDetails,
  GoalView,
  HandoffData,
  HandoffFocus,
  InvalidatedWrite,
  KindRecord,
  ProjectSummary,
  ProjectView,
  RefLevel,
  RefView,
  StageView,
  TaskActivation,
  TaskDetails,
  TaskLog,
  TaskView,
  check_ref_missing,
  derive_project_status,
  derive_stage_status,
  parse_blocker_filter,
  parse_blocker_status,
  parse_goal_ref,
  parse_goal_status,
  parse_kind_name,
  parse_ref_description,
  parse_ref_path,
  parse_ref_scope,
  parse_stage_ref,
  parse_task_status,
  resolve_ref_union,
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
  get_stage_view,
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
from proj.tst import ram_tempdir


@pytest.fixture
def mem() -> Iterator[sqlite3.Connection]:
  conn = connect_memory()
  try:
    init_project(
      conn,
      name='demo',
      objective='Build proj',
      scope='Core ops',
      non_goals='UI',
      constraints_text='Strict',
      acceptance='Tests pass',
      now=100,
    )
    yield conn
  finally:
    conn.close()


def _make_ready_task(
  conn: sqlite3.Connection,
  *,
  stage: str | int = 's1',
  goal: int | None = None,
  kind: str | None = 'explore',
  title: str = 'Task 1',
  dependencies: tuple[int, ...] = (),
  now: int = 110,
) -> TaskView:
  return create_task(
    conn,
    title=title,
    stage=stage,
    goal=goal,
    kind=kind,
    purpose='Purpose',
    scope='Scope',
    exclusions='None',
    result='Done',
    completion_evidence='Verified',
    dependencies=dependencies,
    now=now,
  ).value


def test_pure_derivations_and_refs() -> None:
  assert derive_stage_status((), False) == 'pending'
  assert derive_stage_status(('active', 'blocked'), True) == 'active'
  assert derive_stage_status(('pending', 'blocked'), True) == 'pending'
  assert derive_stage_status(('blocked', 'completed'), True) == 'blocked'
  assert (
    derive_stage_status(('completed', 'cancelled'), True) == 'achieved'
  )
  assert (
    derive_stage_status(('completed', 'cancelled'), False) == 'pending'
  )
  assert (
    derive_stage_status(('cancelled', 'cancelled'), False) == 'superseded'
  )

  assert derive_project_status(()) == 'active'
  assert derive_project_status(('superseded',)) == 'active'
  assert derive_project_status(('achieved', 'superseded')) == 'complete'
  assert derive_project_status(('achieved', 'pending')) == 'active'
  assert derive_project_status(('achieved', 'blocked')) == 'blocked'

  assert parse_stage_ref(3) == 3
  assert parse_stage_ref('42') == 42
  assert parse_stage_ref('stage-1') == 'stage-1'
  for bad_stage in (0, -1, True, '', '0'):
    with pytest.raises(ProjectError):
      parse_stage_ref(bad_stage)

  assert parse_goal_ref('active') == 'active'
  assert parse_goal_ref('7') == 7
  assert parse_goal_ref(7) == 7
  for bad_goal in (0, -1, True, '', '0', 'other'):
    with pytest.raises(ProjectError):
      parse_goal_ref(bad_goal)


def test_project_reads_and_recharter() -> None:
  conn = connect_memory()
  try:
    init_project(conn, name='p', objective='Obj', now=10)
    assert read_project_summary(conn) == ProjectSummary(
      'p', 'active', 'Obj', '', '', 10, 10
    )
    assert read_project(conn).charter_complete is False

    pv_res = update_project(
      conn,
      scope='S',
      non_goals='N',
      constraints_text='C',
      acceptance='A',
      summary='Ready',
      next_action='Act',
      now=20,
    )
    pv = pv_res.value
    assert pv_res.invalidated_stages == ()
    assert pv == ProjectView(
      'p',
      'active',
      'Obj',
      'S',
      'N',
      'C',
      'A',
      'Ready',
      'Act',
      True,
      10,
      20,
      (),
    )
    assert dataclass_to_dict(pv)['charter_complete'] is True

    s = create_stage(
      conn, name='s1', outcome='Out', exit_evidence='Ev', now=25
    )
    s_unach = create_stage(
      conn, name='s2', outcome='Unachieved', exit_evidence='Ev', now=26
    )
    t = _make_ready_task(conn, stage=s.id, now=30)
    activate_task(conn, t.id, now=35)

    with pytest.raises(ProjectError):
      update_project(conn, scope='  ', now=40)
    with pytest.raises(ProjectError, match='--re-charter'):
      update_project(conn, scope='New', now=40)
    with pytest.raises(ProjectError, match='task is active'):
      update_project(conn, scope='New', re_charter=True, now=40)

    same = update_project(conn, scope='S', now=40)
    assert same.invalidated_stages == ()
    up = update_project(conn, summary='Still active', now=40)
    assert up.value.summary == 'Still active'
    assert up.invalidated_stages == ()

    complete_task(conn, t.id, now=45)
    ev = create_evidence(conn, claim='Proof', stage=s.id, now=45)
    achieve_stage(conn, s.id, ev.id, now=50)
    assert list_stages(conn)[0].updated_at == 50
    assert list_stages(conn)[1].updated_at == 26

    g = create_goal(conn, text='Goal', stages=[s.id], now=55).goal
    with pytest.raises(ProjectError, match='--re-charter'):
      update_project(conn, scope='Rechartered', now=60)
    with pytest.raises(ProjectError, match='open goals'):
      update_project(conn, scope='Rechartered', re_charter=True, now=60)
    cancel_goal(conn, g.id, now=61)

    pv2_res = update_project(
      conn, scope='Rechartered', re_charter=True, now=65
    )
    assert pv2_res.value.scope == 'Rechartered'
    assert pv2_res.value.status == 'active'
    assert pv2_res.invalidated_stages == (s.id,)
    stages_after = {st.id: st for st in list_stages(conn)}
    assert stages_after[s.id].achievement_evidence_id is None
    assert stages_after[s.id].achieved_at is None
    assert stages_after[s.id].updated_at == 65
    assert stages_after[s_unach.id].updated_at == 26
  finally:
    conn.close()


def test_stages_dependencies_and_invalidation(
  mem: sqlite3.Connection,
) -> None:
  with pytest.raises(ProjectError):
    create_stage(mem, name='123', outcome='Bad name', now=104)

  s1 = create_stage(
    mem, name='s1', outcome='Out 1', exit_evidence='Ex 1', now=105
  )
  with pytest.raises(ProjectError):
    update_stage(mem, s1.id, name='99', now=105)
  s2 = create_stage(
    mem,
    name='s2',
    outcome='Out 2',
    exit_evidence='Ex 2',
    dependencies=['s1'],
    now=106,
  )
  assert s2.dependencies == (s1.id,)

  with pytest.raises(ProjectError):
    add_stage_dependency(mem, s1.id, s1.id)
  with pytest.raises(ProjectError):
    add_stage_dependency(mem, s2.id, s1.id)
  with pytest.raises(ProjectError):
    add_stage_dependency(mem, s1.id, s2.id)

  t1 = _make_ready_task(mem, stage='s1', title='T1', now=110)
  t2 = _make_ready_task(mem, stage='s2', title='T2', now=110)
  assert [t.id for t in list_ready_tasks(mem)] == [t1.id]

  with pytest.raises(ProjectError):
    activate_task(mem, t2.id, now=112)

  activate_task(mem, t1.id, now=112)
  complete_task(mem, t1.id, now=115)
  ev = create_evidence(mem, claim='Stage 1 done', stage=s1.id, now=116)
  with pytest.raises(ProjectError):
    achieve_stage(mem, s1.id, ev.id, now=114)
  s1_ach = achieve_stage(mem, s1.id, ev.id, now=118)
  assert s1_ach == StageView(
    s1.id,
    's1',
    'Out 1',
    '',
    '',
    '',
    'Ex 1',
    1,
    'achieved',
    (),
    ev.id,
    118,
    105,
    118,
  )

  activate_task(mem, t2.id, now=120)
  with pytest.raises(ProjectError):
    remove_stage_dependency(mem, s2.id, s1.id)
  with pytest.raises(ProjectError):
    update_stage(mem, s1.id, outcome='Changed', now=121)
  with pytest.raises(ProjectError):
    reopen_task(mem, t1.id, now=121)

  complete_task(mem, t2.id, now=125)
  remove_stage_dependency(mem, s2.id, s1.id)
  add_stage_dependency(mem, s2.id, s1.id)

  t_later = _make_ready_task(mem, stage=s2.id, title='Later', now=126)
  activate_task(mem, t_later.id, now=127)
  complete_task(mem, t_later.id, now=130)
  ev2 = create_evidence(mem, claim='Stage 2 done', stage=s2.id, now=130)
  achieve_stage(mem, s2.id, ev2.id, now=131)

  t_active_move_res = create_task(
    mem,
    title='Back move',
    stage=s2.id,
    kind='explore',
    purpose='Purpose',
    scope='Scope',
    exclusions='None',
    result='Done',
    completion_evidence='Verified',
    now=131,
  )
  t_active_move = t_active_move_res.value
  assert t_active_move_res.invalidated_stages == (s2.id,)
  activate_task(mem, t_active_move.id, now=132)
  assert list_stages(mem)[1].achievement_evidence_id is None
  t_back_res = update_task(mem, t_active_move.id, stage=s1.id, now=134)
  assert t_back_res.value.stage_id == s1.id
  assert t_back_res.invalidated_stages == (s1.id,)
  assert list_stages(mem)[0].achievement_evidence_id is None
  complete_task(mem, t_active_move.id, now=135)
  ev1_b = create_evidence(
    mem, claim='Stage 1 re-done', stage=s1.id, now=135
  )
  achieve_stage(mem, s1.id, ev1_b.id, now=136)
  ev2_b = create_evidence(
    mem, claim='Stage 2 re-done', stage=s2.id, now=136
  )
  achieve_stage(mem, s2.id, ev2_b.id, now=137)

  t_moved_res = update_task(mem, t_later.id, stage=s1.id, now=138)
  assert t_moved_res.value.stage_id == s1.id
  assert t_moved_res.invalidated_stages == ()
  assert list_stages(mem)[0].achievement_evidence_id == ev1_b.id

  upd_s1 = update_stage(mem, s1.id, outcome='Out 1 v2', now=138)
  assert upd_s1.invalidated_stages == (s1.id, s2.id)
  stages_after = list_stages(mem)
  assert stages_after[0].achievement_evidence_id is None
  assert stages_after[1].achievement_evidence_id is None

  with pytest.raises(ProjectError):
    achieve_stage(mem, s2.id, ev2_b.id, now=139)

  s3 = create_stage(
    mem, name='s3', outcome='Out 3', exit_evidence='Ex 3', now=140
  )
  t3 = _make_ready_task(mem, stage=s3.id, title='T3', now=141)
  activate_task(mem, t3.id, now=142)
  complete_task(mem, t3.id, now=143)
  ev3 = create_evidence(mem, claim='Stage 3 done', stage=s3.id, now=143)
  achieve_stage(mem, s3.id, ev3.id, now=144)
  s3_dep_res = add_stage_dependency(mem, s3.id, s1.id, now=145)
  assert s3_dep_res.value.achievement_evidence_id is None
  assert s3_dep_res.invalidated_stages == (s3.id,)
  achieve_stage(mem, s1.id, ev1_b.id, now=146)
  achieve_stage(mem, s3.id, ev3.id, now=147)
  t3_re_res = reopen_task(mem, t3.id, now=148)
  assert t3_re_res.value.status == 'pending'
  assert t3_re_res.invalidated_stages == (s3.id,)


def test_goals_and_handoffs(mem: sqlite3.Connection) -> None:
  s1 = create_stage(
    mem, name='s1', outcome='Out 1', exit_evidence='Ex 1', now=105
  )
  with pytest.raises(ProjectError):
    update_stage(mem, s1.id, name='99', now=105)
  with pytest.raises(ProjectError):
    create_goal(mem, text='No stages', stages=(), now=106)
  with pytest.raises(ProjectError):
    create_goal(mem, text='a\x00b', stages=[s1.id], now=106)

  g1_res = create_goal(mem, text='First goal', stages=[s1.id], now=110)
  g1 = g1_res.goal
  assert g1_res == GoalActivation(goal=g1)
  t_g1 = _make_ready_task(
    mem, stage=s1.id, goal=g1.id, title='G1T', now=111
  )
  t_free = _make_ready_task(mem, stage=s1.id, title='FreeT', now=111)
  activate_task(mem, t_g1.id, now=112)

  g2_res = create_goal(mem, text='Second goal', stages=[s1.id], now=120)
  g2 = g2_res.goal
  assert g2_res == GoalActivation(
    goal=g2, deferred_goal_id=g1.id, deferred_task_id=t_g1.id
  )
  assert g2.status == 'active'
  assert get_goal_text(mem) == 'Second goal'
  goals = {g.id: g for g in list_goals(mem)}
  assert goals[g1.id].status == 'pending'
  assert goals[g1.id].status_reason == f'Deferred for goal {g2.id}'
  assert show_task(mem, t_g1.id).task.status == 'pending'

  activate_task(mem, t_free.id, now=125)
  g1_act = activate_goal(mem, g1.id, now=130)
  assert g1_act.deferred_goal_id == g2.id
  assert g1_act.deferred_task_id is None
  assert show_task(mem, t_free.id).task.status == 'active'
  assert get_goal_text(mem) == 'First goal'

  with pytest.raises(ProjectError):
    achieve_goal(mem, g1.id, now=131)
  complete_task(mem, t_free.id, now=132)
  with pytest.raises(ProjectError):
    achieve_goal(mem, g1.id, now=133)

  create_evidence(mem, claim='Goal proof', goal=g1.id, now=135)
  g1_ach = achieve_goal(mem, g1.id, now=140)
  assert g1_ach == GoalView(
    g1.id, 'First goal', 'achieved', '', (s1.id,), 110, 110, 140, 140
  )

  activate_goal(mem, g2.id, now=145)
  g2_blk = block_goal(
    mem, g2.id, description='Need decision', required='Pick X', now=150
  )
  assert isinstance(g2_blk, BlockedResult)
  assert g2_blk.entity.status == 'blocked'
  blk = list_blockers(mem)[0]
  assert g2_blk.blocker_id == blk.id
  res_blk = resolve_blocker(mem, blk.id, resolution='Picked X', now=155)
  assert res_blk == BlockerResolution(
    blocker=BlockerRecord(
      blk.id,
      g2.id,
      None,
      None,
      'Need decision',
      '',
      '',
      'Pick X',
      'resolved',
      150,
      155,
      'Picked X',
    ),
    reactivated_goal_id=g2.id,
  )
  assert get_goal_text(mem) == 'Second goal'
  assert show_goal(mem, g2.id) == GoalDetails(
    GoalView(
      g2.id, 'Second goal', 'active', '', (s1.id,), 120, 120, None, 155
    ),
    (),
    (res_blk.blocker,),
    (),
    (),
  )
  g2_can = cancel_goal(mem, g2.id, reason='Superseded', now=160)
  assert g2_can.status == 'cancelled'


def test_tasks_tags_logs_and_blockers(mem: sqlite3.Connection) -> None:
  s1 = create_stage(mem, name='s1', outcome='Out', now=105)
  g1 = create_goal(mem, text='Goal', stages=[s1.id], now=106).goal
  t1 = _make_ready_task(mem, stage=s1.id, goal=g1.id, title='T1', now=110)
  t2 = create_task(
    mem,
    title='T2',
    stage=s1.id,
    kind='explore',
    purpose='P',
    scope='S',
    exclusions='E',
    result='R',
    completion_evidence='CE',
    priority=5,
    tags=('core', 'mvp'),
    now=110,
  ).value
  assert [t.id for t in list_tasks(mem, tag='  ')] == []
  assert [t.id for t in list_tasks(mem, tag='core')] == [t2.id]
  t2 = remove_task_tags(mem, t2.id, ['mvp'])
  t2 = add_task_tags(mem, t2.id, ['fast'])
  assert t2.tags == ('core', 'fast')

  act1 = activate_task(mem, t1.id, now=115)
  assert act1.deferred_task_id is None
  act2 = activate_task(mem, t2.id, now=120)
  assert isinstance(act2, TaskActivation)
  assert act2.deferred_task_id == t1.id
  assert show_task(mem, t1.id).task.started_at == 115
  logs1, more1 = list_task_logs(mem, t1.id, limit=1)
  assert more1 is True
  assert logs1 == [
    TaskLog(2, t1.id, 120, 'handoff', f'Deferred for task {t2.id}')
  ]

  append_task_log(mem, t2.id, 'Checked edge', kind='note', now=122)
  logs_since, more_since = list_task_logs(mem, t2.id, since=121)
  assert more_since is False
  assert logs_since == [TaskLog(4, t2.id, 122, 'note', 'Checked edge')]

  t1_blk = block_task(
    mem, t1.id, description='Blocked', required='Fix dep', now=125
  )
  assert t1_blk.entity.status == 'blocked'
  with pytest.raises(ProjectError):
    update_task(mem, t1.id, clear_goal=True, now=126)

  blk = list_blockers(mem, status='open')[0]
  assert t1_blk.blocker_id == blk.id
  unblk = resolve_blocker(mem, blk.id, resolution='Dep fixed', now=130)
  assert unblk == BlockerResolution(
    blocker=BlockerRecord(
      blk.id,
      g1.id,
      s1.id,
      t1.id,
      'Blocked',
      '',
      '',
      'Fix dep',
      'resolved',
      125,
      130,
      'Dep fixed',
    ),
    unblocked_task_id=t1.id,
  )
  assert show_task(mem, t1.id).task.status == 'pending'

  t1_can = cancel_task(mem, t1.id, now=135)
  assert t1_can.status == 'cancelled'
  t1_re = reopen_task(mem, t1.id, now=140)
  assert isinstance(t1_re, InvalidatedWrite)
  assert t1_re.value.status == 'pending'
  assert t1_re.invalidated_stages == ()


def test_decisions_evidence_and_handoff(mem: sqlite3.Connection) -> None:
  s1 = create_stage(mem, name='s1', outcome='Out', now=105)
  create_stage(mem, name='s2', outcome='Out 2', now=105)
  g1 = create_goal(mem, text='Goal 1', stages=[s1.id], now=106).goal
  t1 = _make_ready_task(mem, stage=s1.id, goal=g1.id, title='T1', now=110)

  with pytest.raises(ProjectError):
    create_blocker(
      mem, description='Bad', required='Fix', stage=s1.id, now=111
    )
  with pytest.raises(ProjectError):
    create_decision(
      mem, summary='Conflict', task_id=t1.id, stage='s2', now=111
    )

  d_goal = create_decision(
    mem, summary='Goal dec', goal=g1.id, stage=s1.id, now=112
  )
  e_goal = create_evidence(
    mem, claim='Goal ev', goal=g1.id, stage=s1.id, now=113
  )
  assert d_goal == DecisionRecord(
    1, g1.id, s1.id, None, 'Goal dec', '', '', '', 112
  )
  assert e_goal == EvidenceRecord(
    1, g1.id, s1.id, None, 'Goal ev', '', '', 113
  )

  h_goal = read_handoff(mem)
  assert h_goal.focus == HandoffFocus('goal', g1.id)
  assert h_goal.decisions == (d_goal,)
  assert h_goal.evidence == (e_goal,)
  assert h_goal.task_logs == ()

  activate_task(mem, t1.id, now=115)
  created_decs = [
    create_decision(mem, summary=f'D{i}', task_id=t1.id, now=120 + i)
    for i in range(6)
  ]
  created_evs = [
    create_evidence(mem, claim=f'E{i}', task_id=t1.id, now=120 + i)
    for i in range(6)
  ]
  created_logs = [
    append_task_log(mem, t1.id, f'L{i}', now=120 + i) for i in range(6)
  ]

  decs, more_d = list_decisions(mem, task_id=t1.id, limit=4)
  assert more_d is True
  assert decs == list(reversed(created_decs[-4:]))
  evs, more_e = list_evidence(mem, goal=g1.id, no_task=True)
  assert more_e is False and evs == [e_goal]

  h_task = read_handoff(mem)
  assert h_task.focus == HandoffFocus('task', t1.id)
  assert h_task.decisions == tuple(reversed(created_decs[-5:]))
  assert h_task.decisions_total == 6
  assert h_task.evidence == tuple(reversed(created_evs[-5:]))
  assert h_task.evidence_total == 6
  assert h_task.task_logs == tuple(reversed(created_logs[-5:]))
  assert h_task.task_logs_total == 7

  block_task(mem, t1.id, description='Stuck', required='Help', now=130)
  h_blk = read_handoff(mem)
  assert h_blk.focus == HandoffFocus('task', t1.id)
  assert [t.id for t in h_blk.blocked_tasks] == [t1.id]
  assert isinstance(h_blk, HandoffData)

  d_task_details = show_task(mem, t1.id)
  assert isinstance(d_task_details, TaskDetails)
  assert d_task_details.decisions == tuple(reversed(created_decs))


def test_task_kinds_and_stage_strategy(mem: sqlite3.Connection) -> None:
  assert parse_kind_name('audit-1') == 'audit-1'
  for bad in ('', 'A', '1a', '-a', 'a_b', 'a\n', 'x' * 65):
    with pytest.raises(ProjectError):
      parse_kind_name(bad)

  kinds = list_kinds(mem)
  assert [k.name for k in kinds] == [
    'build',
    'explore',
    'move',
    'prototype',
    'reconcile',
    'refactor',
    'remove',
    'verify',
  ]
  assert {k.name: k.requires_strategy for k in kinds} == {
    'explore': False,
    'prototype': False,
    'remove': True,
    'move': True,
    'refactor': True,
    'build': True,
    'reconcile': True,
    'verify': True,
  }

  custom = create_kind(
    mem, name='audit', summary='Audit surface.', requires_strategy=False
  )
  assert custom == KindRecord('audit', 'Audit surface.', False)
  with pytest.raises(ProjectError):
    create_kind(mem, name='audit', summary='Dup')
  with pytest.raises(ProjectError):
    create_kind(mem, name='doc', summary='   ')
  with pytest.raises(ProjectError):
    update_kind(mem, 'missing', summary='Nope')

  s1 = create_stage(
    mem, name='s1', outcome='Out 1', exit_evidence='Ex 1', now=105
  )
  s_strat = create_stage(
    mem,
    name='s2',
    outcome='Out 2',
    strategy='Use SQLite schema',
    exit_evidence='Ex 2',
    now=106,
  )

  t_no_kind = _make_ready_task(mem, stage=s1.id, kind=None, title='NK')
  with pytest.raises(ProjectError, match='Task kind is required'):
    activate_task(mem, t_no_kind.id, now=110)

  t_build_no_strat = _make_ready_task(
    mem, stage=s1.id, kind='build', title='Build no strat'
  )
  with pytest.raises(
    ProjectError, match='requires substantive stage strategy'
  ):
    activate_task(mem, t_build_no_strat.id, now=110)

  with pytest.raises(
    ProjectError, match='requires substantive stage strategy'
  ):
    activate_task(mem, t_no_kind.id, kind='build', now=110)
  assert show_task(mem, t_no_kind.id).task.kind is None

  t_proto = _make_ready_task(
    mem, stage=s1.id, kind='prototype', title='Proto'
  )
  t_audit = _make_ready_task(mem, stage=s1.id, kind='audit', title='Audit')
  assert [t.id for t in list_ready_tasks(mem)] == [t_proto.id, t_audit.id]
  assert [t.id for t in list_ready_tasks(mem, kind='prototype')] == [
    t_proto.id
  ]
  assert list_tasks(mem, kind='  ') == []

  t_audit_active = activate_task(mem, t_audit.id, now=112).task
  assert t_audit_active.status == 'active'
  with pytest.raises(ProjectError, match='must be substantive'):
    update_kind(mem, 'audit', requires_strategy=True)

  update_stage(mem, s1.id, strategy='Strategy added', now=113)
  updated_audit = update_kind(
    mem, 'audit', summary='Strict audit.', requires_strategy=True
  )
  assert updated_audit == KindRecord('audit', 'Strict audit.', True)

  with pytest.raises(ProjectError, match='must remain substantive'):
    update_stage(mem, s1.id, strategy='   ', now=114)
  with pytest.raises(ProjectError, match='substantive strategy'):
    s_empty = create_stage(mem, name='s3', outcome='Out 3', now=114)
    update_task(mem, t_audit.id, stage=s_empty.id, now=114)

  t_exp = activate_task(mem, t_no_kind.id, kind='explore', now=115).task
  assert t_exp.kind == 'explore' and t_exp.status == 'active'
  s1_cleared = update_stage(mem, s1.id, strategy='', now=116).value
  assert s1_cleared.strategy == ''
  complete_task(mem, t_exp.id, now=117)
  for tid in (t_build_no_strat.id, t_proto.id, t_audit.id):
    cancel_task(mem, tid, now=117)

  ev = create_evidence(mem, claim='Done', stage=s1.id, now=118)
  s1_ach = achieve_stage(mem, s1.id, ev.id, now=119)
  assert s1_ach.achievement_evidence_id == ev.id
  s1_strat_res = update_stage(
    mem, s1.id, strategy='Documented strategy', now=120
  )
  assert s1_strat_res.invalidated_stages == ()
  assert s1_strat_res.value.achievement_evidence_id == ev.id
  assert s1_strat_res.value.achieved_at == 119

  t_ready_b = _make_ready_task(
    mem, stage=s_strat.id, kind='remove', title='Remove old'
  )
  assert [t.id for t in list_ready_tasks(mem, kind='remove')] == [
    t_ready_b.id
  ]


def test_task_dependencies_and_reopen_guard(
  mem: sqlite3.Connection,
) -> None:
  s1 = create_stage(
    mem,
    name='s1',
    outcome='Out',
    strategy='Real strategy',
    exit_evidence='Ex',
    now=105,
  )
  t1 = _make_ready_task(mem, stage=s1.id, kind='build', title='T1')
  t2 = _make_ready_task(
    mem,
    stage=s1.id,
    kind='build',
    title='T2',
    dependencies=(t1.id, t1.id),
  )
  t3 = _make_ready_task(
    mem, stage=s1.id, kind='build', title='T3', dependencies=(t2.id,)
  )
  assert t2.dependencies == (t1.id,)

  with pytest.raises(ProjectError):
    add_task_dependency(mem, t1.id, t1.id)
  with pytest.raises(ProjectError):
    add_task_dependency(mem, t2.id, t1.id)
  with pytest.raises(ProjectError, match='cycle'):
    add_task_dependency(mem, t1.id, t3.id)

  assert [t.id for t in list_ready_tasks(mem)] == [t1.id]
  with pytest.raises(ProjectError, match='Task dependency'):
    activate_task(mem, t3.id, now=110)

  activate_task(mem, t1.id, now=111)
  cancel_task(mem, t1.id, now=112)
  assert list_ready_tasks(mem) == []
  with pytest.raises(ProjectError, match='Task dependency'):
    activate_task(mem, t2.id, now=113)

  reopen_task(mem, t1.id, now=114)
  activate_task(mem, t1.id, now=115)
  complete_task(mem, t1.id, now=116)

  t_pending = _make_ready_task(mem, stage=s1.id, kind='build', title='TP')
  assert [t.id for t in list_ready_tasks(mem)] == [t2.id, t_pending.id]
  activate_task(mem, t2.id, now=117)
  with pytest.raises(
    ProjectError, match='required by active dependent task'
  ):
    reopen_task(mem, t1.id, now=118)
  with pytest.raises(
    ProjectError,
    match='Cannot add incomplete dependency to active or completed task',
  ):
    add_task_dependency(mem, t2.id, t_pending.id)
  with pytest.raises(ProjectError, match='active task'):
    remove_task_dependency(mem, t2.id, t1.id)

  complete_task(mem, t2.id, now=119)
  activate_task(mem, t3.id, now=120)
  with pytest.raises(
    ProjectError, match='required by active dependent task'
  ):
    reopen_task(mem, t1.id, now=121)

  complete_task(mem, t3.id, now=122)
  t1_re = reopen_task(mem, t1.id, now=123).value
  assert t1_re.status == 'pending'

  t_extra = _make_ready_task(mem, stage=s1.id, kind='build', title='T4')
  activate_task(mem, t_extra.id, now=124)
  complete_task(mem, t_extra.id, now=125)
  t5 = _make_ready_task(mem, stage=s1.id, kind='build', title='T5')
  activate_task(mem, t5.id, now=126)
  t5_dep = add_task_dependency(mem, t5.id, t_extra.id)
  assert t5_dep.dependencies == (t_extra.id,)

  t2_rem = remove_task_dependency(mem, t2.id, t1.id)
  assert t2_rem.dependencies == ()
  with pytest.raises(ProjectError):
    remove_task_dependency(mem, t2.id, t1.id)
  with pytest.raises(
    ProjectError,
    match='Cannot add incomplete dependency to active or completed task',
  ):
    add_task_dependency(mem, t_extra.id, t_pending.id)
  assert add_task_dependency(mem, t_extra.id, t2.id).dependencies == (
    t2.id,
  )


def test_ref_path_scope_and_description_parsing() -> None:
  assert parse_ref_path('sys.md') == 'sys.md'
  assert parse_ref_path('.tmp/notes.md') == '.tmp/notes.md'
  assert parse_ref_path('.buildkite/README.md') == '.buildkite/README.md'
  for bad_path in (
    '',
    'x' * 501,
    'a\nb',
    '/abs.md',
    'dir/',
    '.',
    '..',
    './cur.md',
    '../up.md',
    'a/../b.md',
    'a//b.md',
    'a\\b.md',
    'a\x00b.md',
  ):
    with pytest.raises(ProjectError):
      parse_ref_path(bad_path)

  for parser in (parse_ref_scope, parse_ref_description):
    assert parser('  L10-20  ') == 'L10-20'
    assert parser('   ') == ''
    assert parser('x' * 500) == 'x' * 500
    for bad_text in ('a\nb', 'a\rb', 'a\x00b', 'a\x07b', 'x' * 501):
      with pytest.raises(ProjectError):
        parser(bad_text)


def test_resolve_ref_union_merge_and_collapse() -> None:
  assert resolve_ref_union(
    (
      ('a.md', 'L1-10', 'first', False, 'project'),
      ('b.md', '', 'whole ref', False, 'project'),
      ('a.md', 'L1-10', 'first', True, 'stage'),
      ('a.md', 'L1-10', 'second', False, 'task'),
      ('c.md', 'L5-9', 'slice reason', False, 'project'),
      ('c.md', '', 'whole required', True, 'stage'),
      ('c.md', 'L12-15', '', False, 'task'),
      ('c.md', 'L5-9', 'task note', False, 'task'),
      ('b.md', 'L1-2', 'slice req', True, 'task'),
    )
  ) == (
    RefView(
      'a.md',
      'L1-10',
      'first; second',
      True,
      None,
      ('project', 'stage', 'task'),
    ),
    RefView('b.md', '', 'whole ref', False, None, ('project',)),
    RefView(
      'c.md',
      '',
      '[L5-9] slice reason; task note; whole required',
      True,
      None,
      ('project', 'stage', 'task'),
    ),
    RefView('b.md', 'L1-2', 'slice req', True, None, ('task',)),
  )


def test_ref_upsert_preserves_unspecified_fields_and_position(
  mem: sqlite3.Connection,
) -> None:
  assert add_ref(mem, 'sys.md', description='System rules') == RefView(
    'sys.md', '', 'System rules', False, None, ('project',)
  )
  assert add_ref(
    mem, 'README.md', description='Root guide', required_reading=False
  ) == RefView('README.md', '', 'Root guide', False, None, ('project',))
  assert add_ref(mem, 'sys.md', required_reading=True) == RefView(
    'sys.md', '', 'System rules', True, None, ('project',)
  )
  assert list_refs(mem) == [
    RefView('sys.md', '', 'System rules', True, None, ('project',)),
    RefView('README.md', '', 'Root guide', False, None, ('project',)),
  ]


def test_ref_stage_and_task_inheritance_and_handoff(
  mem: sqlite3.Connection,
) -> None:
  s1 = create_stage(
    mem, name='s1', outcome='Out', strategy='Strat', now=105
  )
  g1 = create_goal(mem, text='Goal', stages=[s1.id], now=106).goal
  t1 = _make_ready_task(mem, stage=s1.id, goal=g1.id, title='T1', now=110)

  add_ref(mem, 'sys.md', description='System rules', required_reading=True)
  add_ref(
    mem, 'README.md', description='Root guide', required_reading=False
  )
  add_ref(
    mem,
    'sys.md',
    scope='L1-5',
    description='Vocabulary',
    stage='s1',
  )
  add_ref(
    mem,
    'stage.md',
    scope='S1',
    description='Stage design',
    required_reading=False,
    stage='s1',
  )
  add_ref(
    mem,
    'README.md',
    scope='L10-20',
    description='Stage slice',
    required_reading=True,
    stage='s1',
  )
  assert list_refs(mem, stage='s1', direct=True) == [
    RefView('sys.md', 'L1-5', 'Vocabulary', False, None, ('stage',)),
    RefView('stage.md', 'S1', 'Stage design', False, None, ('stage',)),
    RefView('README.md', 'L10-20', 'Stage slice', True, None, ('stage',)),
  ]
  assert list_refs(mem, stage='s1') == [
    RefView(
      'sys.md',
      '',
      'System rules; [L1-5] Vocabulary',
      True,
      None,
      ('project', 'stage'),
    ),
    RefView('README.md', '', 'Root guide', False, None, ('project',)),
    RefView('stage.md', 'S1', 'Stage design', False, None, ('stage',)),
    RefView('README.md', 'L10-20', 'Stage slice', True, None, ('stage',)),
  ]
  assert list_refs(mem, stage='s1', required_reading=True) == [
    RefView(
      'sys.md',
      '',
      'System rules; [L1-5] Vocabulary',
      True,
      None,
      ('project', 'stage'),
    ),
    RefView('README.md', 'L10-20', 'Stage slice', True, None, ('stage',)),
  ]
  assert list_refs(mem, stage='s1', required_reading=False) == [
    RefView('README.md', '', 'Root guide', False, None, ('project',)),
    RefView('stage.md', 'S1', 'Stage design', False, None, ('stage',)),
  ]

  add_ref(
    mem,
    'stage.md',
    scope='T1',
    description='Task focus',
    required_reading=True,
    task=t1.id,
  )
  add_ref(
    mem,
    '.tmp/notes.md',
    scope='notes',
    description='Working notes',
    task=t1.id,
  )
  assert list_refs(mem, task=t1.id, direct=True) == [
    RefView('stage.md', 'T1', 'Task focus', True, None, ('task',)),
    RefView(
      '.tmp/notes.md', 'notes', 'Working notes', False, None, ('task',)
    ),
  ]
  expected_task_refs = (
    RefView(
      'sys.md',
      '',
      'System rules; [L1-5] Vocabulary',
      True,
      None,
      ('project', 'stage'),
    ),
    RefView('README.md', '', 'Root guide', False, None, ('project',)),
    RefView('stage.md', 'S1', 'Stage design', False, None, ('stage',)),
    RefView('README.md', 'L10-20', 'Stage slice', True, None, ('stage',)),
    RefView('stage.md', 'T1', 'Task focus', True, None, ('task',)),
    RefView(
      '.tmp/notes.md', 'notes', 'Working notes', False, None, ('task',)
    ),
  )
  assert tuple(list_refs(mem, task=t1.id)) == expected_task_refs
  assert read_project(mem).refs == (
    RefView('sys.md', '', 'System rules', True, None, ('project',)),
    RefView('README.md', '', 'Root guide', False, None, ('project',)),
  )
  assert show_task(mem, t1.id).refs == expected_task_refs

  h_goal = read_handoff(mem)
  assert h_goal.focus == HandoffFocus('goal', g1.id)
  assert h_goal.refs == (
    RefView('sys.md', '', 'System rules', True, None, ('project',)),
    RefView('README.md', '', 'Root guide', False, None, ('project',)),
  )

  activate_task(mem, t1.id, now=115)
  h_task = read_handoff(mem)
  assert h_task.focus == HandoffFocus('task', t1.id)
  assert h_task.project.refs == (
    RefView('sys.md', '', 'System rules', True, None, ('project',)),
    RefView('README.md', '', 'Root guide', False, None, ('project',)),
  )
  assert h_task.refs == expected_task_refs


def test_ref_scope_conflicts_and_removal(mem: sqlite3.Connection) -> None:
  s1 = create_stage(
    mem, name='s1', outcome='Out', strategy='Strat', now=105
  )
  t1 = _make_ready_task(mem, stage=s1.id, title='T1', now=110)
  add_ref(
    mem,
    'stage.md',
    scope='T1',
    description='Task focus',
    required_reading=True,
    task=t1.id,
  )
  add_ref(
    mem,
    '.tmp/notes.md',
    scope='notes',
    description='Working notes',
    task=t1.id,
  )

  with pytest.raises(ProjectError, match='combine stage and task'):
    add_ref(mem, 'x.md', stage='s1', task=t1.id)
  with pytest.raises(ProjectError, match='combine stage and task'):
    list_refs(mem, stage='s1', task=t1.id)
  with pytest.raises(ProjectError, match='combine stage and task'):
    remove_ref(mem, 'x.md', stage='s1', task=t1.id)
  with pytest.raises(ProjectError, match='not found'):
    remove_ref(mem, 'missing.md')
  with pytest.raises(ProjectError, match='not found'):
    remove_ref(mem, 'stage.md', scope='S1', task=t1.id)

  assert remove_ref(mem, 'stage.md', scope='T1', task=t1.id) == (
    'stage.md',
    'T1',
  )
  assert list_refs(mem, task=t1.id, direct=True) == [
    RefView(
      '.tmp/notes.md', 'notes', 'Working notes', False, None, ('task',)
    )
  ]


def test_ref_live_filesystem_status(mem: sqlite3.Connection) -> None:
  with ram_tempdir(prefix='proj-ref-test-') as tmp_base:
    repo = tmp_base / 'repo'
    outside = tmp_base / 'outside'
    repo.mkdir()
    outside.mkdir()
    (repo / 'sys.md').write_text('ok\n', encoding='utf-8')
    (repo / 'bare_dir').mkdir()
    (repo / '.tmp').mkdir()
    (repo / '.tmp' / 'spike.md').write_text('spike\n', encoding='utf-8')
    (outside / 'secret.md').write_text('secret\n', encoding='utf-8')
    (repo / 'escape.md').symlink_to(outside / 'secret.md')
    (repo / 'broken.md').symlink_to(repo / 'nonexistent.md')

    add_ref(mem, 'sys.md', required_reading=True)
    add_ref(mem, '.tmp/spike.md')
    add_ref(mem, 'bare_dir')
    add_ref(mem, 'absent.md')
    add_ref(mem, 'escape.md')
    add_ref(mem, 'broken.md')

    got = list_refs(mem, root=repo)
    assert got == [
      RefView('sys.md', '', '', True, False, ('project',)),
      RefView('.tmp/spike.md', '', '', False, False, ('project',)),
      RefView('bare_dir', '', '', False, True, ('project',)),
      RefView('absent.md', '', '', False, True, ('project',)),
      RefView('escape.md', '', '', False, True, ('project',)),
      RefView('broken.md', '', '', False, True, ('project',)),
    ]
    assert update_project(
      mem, summary='Live check', root=repo
    ).value.refs == tuple(got)
    assert list_refs(mem) == [
      RefView('sys.md', '', '', True, None, ('project',)),
      RefView('.tmp/spike.md', '', '', False, None, ('project',)),
      RefView('bare_dir', '', '', False, None, ('project',)),
      RefView('absent.md', '', '', False, None, ('project',)),
      RefView('escape.md', '', '', False, None, ('project',)),
      RefView('broken.md', '', '', False, None, ('project',)),
    ]
    assert check_ref_missing(None, 'sys.md') is None


def test_boundary_status_parsers_and_named_rows(
  mem: sqlite3.Connection,
) -> None:
  for ts in ('pending', 'active', 'blocked', 'completed', 'cancelled'):
    assert parse_task_status(ts) == ts
  for gs in ('active', 'pending', 'blocked', 'achieved', 'cancelled'):
    assert parse_goal_status(gs) == gs
  for bs in ('open', 'resolved', 'withdrawn'):
    assert parse_blocker_status(bs) == bs
    assert parse_blocker_filter(bs) == bs
  assert parse_blocker_filter('all') == 'all'

  for bad in ('', 'unknown', 1, None):
    with pytest.raises(ProjectError):
      parse_task_status(bad)
    with pytest.raises(ProjectError):
      parse_goal_status(bad)
    with pytest.raises(ProjectError):
      parse_blocker_status(bad)
    with pytest.raises(ProjectError):
      parse_blocker_filter(bad)

  mem.execute('PRAGMA ignore_check_constraints = ON')
  mem.execute(
    'INSERT INTO goal (text, status, created_at, started_at, updated_at) '
    "VALUES ('Bad goal', 'bogus', 1, 1, 1)"
  )
  with pytest.raises(ProjectError, match='Invalid goal status'):
    list_goals(mem)
  mem.execute("DELETE FROM goal WHERE status = 'bogus'")
  mem.execute('PRAGMA ignore_check_constraints = OFF')


def test_read_hot_paths_single_pass(
  mem: sqlite3.Connection, monkeypatch: pytest.MonkeyPatch
) -> None:
  s1 = create_stage(
    mem, name='s1', outcome='Out', strategy='Strat', now=105
  )
  g1 = create_goal(mem, text='Goal', stages=[s1.id], now=106).goal
  t1 = _make_ready_task(mem, stage=s1.id, goal=g1.id, title='T1', now=110)
  add_ref(mem, 'sys.md', required_reading=True)
  add_ref(mem, 'sys.md', scope='L1-5', description='Section', stage='s1')
  activate_task(mem, t1.id, now=115)

  orig_list_stages = read_mod.list_stages
  orig_direct_refs = read_mod._direct_refs
  orig_check_missing = model_mod.check_ref_missing
  stage_calls = 0
  direct_ref_calls = 0
  missing_calls: list[str] = []

  def counting_list_stages(conn: sqlite3.Connection) -> list[StageView]:
    nonlocal stage_calls
    stage_calls += 1
    return orig_list_stages(conn)

  def counting_direct_refs(
    conn: sqlite3.Connection, sid: int | None, tid: int | None
  ) -> list[tuple[str, str, str, bool, RefLevel]]:
    nonlocal direct_ref_calls
    direct_ref_calls += 1
    return orig_direct_refs(conn, sid, tid)

  def counting_check_missing(root: Path | None, path: str) -> bool | None:
    missing_calls.append(path)
    return orig_check_missing(root, path)

  monkeypatch.setattr(read_mod, 'list_stages', counting_list_stages)
  monkeypatch.setattr(read_mod, '_direct_refs', counting_direct_refs)
  monkeypatch.setattr(
    model_mod, 'check_ref_missing', counting_check_missing
  )

  assert get_stage_view(mem, s1.id).id == s1.id
  assert stage_calls == 0

  with ram_tempdir(prefix='proj-hot-test-') as root:
    (root / 'sys.md').write_text('ok\n', encoding='utf-8')
    h = read_handoff(mem, root=root)
  assert h.focus == HandoffFocus('task', t1.id)
  assert h.active_stage is not None and h.active_stage.id == s1.id
  assert stage_calls == 1
  assert direct_ref_calls == 3
  assert missing_calls == ['sys.md']
  assert h.project.refs == (
    RefView('sys.md', '', '', True, False, ('project',)),
  )
  assert h.refs == (
    RefView(
      'sys.md', '', '[L1-5] Section', True, False, ('project', 'stage')
    ),
  )


def test_reopen_goal_removed_and_reactivation_handoff_effects(
  mem: sqlite3.Connection,
) -> None:
  assert not hasattr(ops_mod, 'reopen_goal')
  s1 = create_stage(mem, name='s1', outcome='Out', now=105)
  g1 = create_goal(mem, text='G1', stages=[s1.id], now=110).goal
  b1 = block_goal(mem, g1.id, description='B1', required='R1', now=111)
  b2 = block_goal(mem, g1.id, description='B2', required='R2', now=112)
  assert resolve_blocker(
    mem, b1.blocker_id, resolution='Done 1', now=113
  ) == BlockerResolution(
    blocker=BlockerRecord(
      b1.blocker_id,
      g1.id,
      None,
      None,
      'B1',
      '',
      '',
      'R1',
      'resolved',
      111,
      113,
      'Done 1',
    )
  )
  g2 = create_goal(mem, text='G2', stages=[s1.id], now=114).goal
  t2 = _make_ready_task(mem, stage=s1.id, goal=g2.id, title='T2', now=115)
  activate_task(mem, t2.id, now=116)
  assert resolve_blocker(
    mem, b2.blocker_id, resolution='Done 2', now=120
  ) == BlockerResolution(
    blocker=BlockerRecord(
      b2.blocker_id,
      g1.id,
      None,
      None,
      'B2',
      '',
      '',
      'R2',
      'resolved',
      112,
      120,
      'Done 2',
    ),
    reactivated_goal_id=g1.id,
    deferred_goal_id=g2.id,
    deferred_task_id=t2.id,
  )


def test_multigate_activation_and_unknown_kind() -> None:
  conn = connect_memory()
  try:
    init_project(conn, name='gates', objective='Check gates', now=100)
    s1 = create_stage(conn, name='s1', outcome='Out 1', now=101)
    s2 = create_stage(
      conn, name='s2', outcome='Out 2', dependencies=['s1'], now=102
    )
    g1 = create_goal(conn, text='G1', stages=[s1.id], now=103).goal
    create_goal(conn, text='G2', stages=[s2.id], now=104)
    dep = _make_ready_task(conn, stage=s1.id, kind='explore', now=105)
    target = create_task(
      conn,
      title='Multi',
      stage=s2.id,
      goal=g1.id,
      kind='build',
      dependencies=(dep.id,),
      now=106,
    ).value
    block_task(
      conn,
      target.id,
      description='Wait',
      required='Unblock',
      now=107,
    )

    with pytest.raises(ProjectError) as exc_info:
      activate_task(conn, target.id, now=110)
    assert str(exc_info.value) == (
      f'Task {target.id} is not ready for activation:\n'
      '- Only pending tasks can be activated\n'
      '- Project charter must be complete\n'
      f'- Stage dependency {s1.id} is not achieved\n'
      '- Task kind build requires substantive stage strategy\n'
      '- Task purpose must be substantive\n'
      '- Task scope must be substantive\n'
      '- Task exclusions must be substantive\n'
      '- Task result must be substantive\n'
      '- Task completion evidence must be substantive\n'
      '- Task has open blockers\n'
      f'- Task dependency {dep.id} is not completed\n'
      '- Task linked goal must be active'
    )

    with pytest.raises(ProjectError) as exc_info:
      activate_task(conn, target.id, kind='explore', now=110)
    assert str(exc_info.value) == (
      f'Task {target.id} is not ready for activation:\n'
      '- Only pending tasks can be activated\n'
      '- Project charter must be complete\n'
      f'- Stage dependency {s1.id} is not achieved\n'
      '- Task purpose must be substantive\n'
      '- Task scope must be substantive\n'
      '- Task exclusions must be substantive\n'
      '- Task result must be substantive\n'
      '- Task completion evidence must be substantive\n'
      '- Task has open blockers\n'
      f'- Task dependency {dep.id} is not completed\n'
      '- Task linked goal must be active'
    )
    assert show_task(conn, target.id).task.kind == 'build'

    with pytest.raises(ProjectError) as exc_info:
      activate_task(conn, target.id, kind='unknown-kind', now=110)
    assert str(exc_info.value) == (
      f'Task {target.id} is not ready for activation:\n'
      '- Only pending tasks can be activated\n'
      '- Project charter must be complete\n'
      f'- Stage dependency {s1.id} is not achieved\n'
      "- Unknown task kind: 'unknown-kind'\n"
      '- Task purpose must be substantive\n'
      '- Task scope must be substantive\n'
      '- Task exclusions must be substantive\n'
      '- Task result must be substantive\n'
      '- Task completion evidence must be substantive\n'
      '- Task has open blockers\n'
      f'- Task dependency {dep.id} is not completed\n'
      '- Task linked goal must be active'
    )
    task_after = show_task(conn, target.id).task
    assert task_after.status == 'blocked'
    assert task_after.kind == 'build'

    assert list_tasks(conn, kind='  ') == []
    assert list_ready_tasks(conn, kind='  ') == []
    with pytest.raises(ProjectError, match='Unknown task kind'):
      list_tasks(conn, kind='nope')
    with pytest.raises(ProjectError, match='Unknown task kind'):
      list_ready_tasks(conn, kind='nope')
  finally:
    conn.close()


def test_nullable_timestamps_fail_closed(mem: sqlite3.Connection) -> None:
  s1 = create_stage(
    mem, name='s1', outcome='Out 1', exit_evidence='Ex 1', now=105
  )
  s2 = create_stage(
    mem, name='s2', outcome='Out 2', exit_evidence='Ex 2', now=106
  )
  t1 = _make_ready_task(mem, stage=s1.id, title='T1', now=110)
  activate_task(mem, t1.id, now=112)
  mem.execute('UPDATE task SET started_at = NULL WHERE id = ?', (t1.id,))
  with pytest.raises(ProjectError, match='missing start timestamp'):
    complete_task(mem, t1.id, now=115)

  mem.execute('UPDATE task SET started_at = 112 WHERE id = ?', (t1.id,))
  complete_task(mem, t1.id, now=115)
  ev1 = create_evidence(mem, claim='Ev 1', stage=s1.id, now=116)
  mem.execute('UPDATE task SET completed_at = NULL WHERE id = ?', (t1.id,))
  with pytest.raises(ProjectError, match='missing completion timestamp'):
    achieve_stage(mem, s1.id, ev1.id, now=120)

  mem.execute('UPDATE task SET completed_at = 115 WHERE id = ?', (t1.id,))
  t2 = _make_ready_task(mem, stage=s2.id, title='T2', now=121)
  activate_task(mem, t2.id, now=122)
  complete_task(mem, t2.id, now=125)
  ev2 = create_evidence(mem, claim='Ev 2', stage=s2.id, now=126)
  mem.execute('PRAGMA ignore_check_constraints = ON')
  try:
    mem.execute(
      'UPDATE stage SET achievement_evidence_id = ?, achieved_at = NULL '
      'WHERE id = ?',
      (ev2.id, s2.id),
    )
  finally:
    mem.execute('PRAGMA ignore_check_constraints = OFF')
  moved = update_task(mem, t1.id, stage=s2.id, now=130)
  assert moved.invalidated_stages == (s2.id,)
  s2_after = get_stage_view(mem, s2.id)
  assert s2_after.achievement_evidence_id is None
  assert s2_after.achieved_at is None


def test_positive_id_and_log_kind_validation(
  mem: sqlite3.Connection,
) -> None:
  s1 = create_stage(
    mem, name='s1', outcome='Out 1', exit_evidence='Ex 1', now=105
  )
  t1 = _make_ready_task(mem, stage=s1.id, title='T1', now=110)
  for bad_id in (False, True, 0, -1):
    with pytest.raises(
      ProjectError, match=r'^Evidence ID must be a positive integer$'
    ):
      achieve_stage(mem, s1.id, bad_id, now=120)
    with pytest.raises(
      ProjectError, match=r'^Blocker ID must be a positive integer$'
    ):
      resolve_blocker(mem, bad_id, resolution='Done', now=120)

  for bad_kind in ('', '   '):
    with pytest.raises(
      ProjectError,
      match=r'^Task log kind must contain non-whitespace text$',
    ):
      append_task_log(mem, t1.id, 'Note', kind=bad_kind, now=120)
