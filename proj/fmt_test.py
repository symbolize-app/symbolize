from __future__ import annotations

import pytest

from proj.fmt import (
  HANDOFF_TEXT_LIMIT,
  dataclass_to_dict,
  escape_cell,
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
  limit_notice,
  render_handoff,
  render_kv,
  render_table,
  truncate_text,
)
from proj.model import (
  BlockerRecord,
  DecisionRecord,
  EvidenceRecord,
  GoalDetails,
  GoalView,
  HandoffData,
  HandoffFocus,
  KindRecord,
  ProjectSummary,
  ProjectView,
  RefView,
  StageView,
  TaskDetails,
  TaskLog,
  TaskView,
)


def _sample_project(
  *,
  objective: str = 'Obj',
  refs: tuple[RefView, ...] = (),
) -> ProjectView:
  return ProjectView(
    'demo',
    'active',
    objective,
    'S',
    'N',
    'C',
    'A',
    'Sum',
    'Next',
    True,
    10,
    20,
    refs,
  )


def _sample_stage() -> StageView:
  return StageView(
    1,
    's1',
    'Out',
    'Strat',
    '',
    '',
    'Ex',
    1,
    'active',
    (),
    None,
    None,
    10,
    10,
  )


def _sample_goal() -> GoalView:
  return GoalView(1, 'Goal', 'active', '', (1,), 10, 10, None, 10)


def _sample_task() -> TaskView:
  return TaskView(
    2,
    1,
    1,
    'build',
    'T2',
    'P',
    'S',
    'E',
    'Res',
    'CE',
    'active',
    0,
    (1,),
    (),
    11,
    12,
    None,
    12,
  )


def _sample_blocker() -> BlockerRecord:
  return BlockerRecord(
    1, None, 1, 2, 'Stuck', '', '', 'Need key', 'open', 50, None, ''
  )


def _sample_logs() -> tuple[TaskLog, ...]:
  return (
    TaskLog(2, 2, 30, 'note', 'second'),
    TaskLog(1, 2, 20, 'started', 'first'),
  )


def _sample_decisions() -> tuple[DecisionRecord, ...]:
  return (DecisionRecord(1, 1, 1, 2, 'Use SQLite', '', '', '', 25),)


def _sample_evidence() -> tuple[EvidenceRecord, ...]:
  return (EvidenceRecord(1, 1, 1, 2, 'Passed', '', 'ok', 26),)


def _sample_refs() -> tuple[RefView, ...]:
  return (
    RefView('sys.md', '', 'Core agent rules', True, False, ('project',)),
    RefView(
      '.tmp/notes.md',
      'L1-20',
      'Scratch notes',
      False,
      True,
      ('stage', 'task'),
    ),
  )


def test_escape_truncate_and_kv() -> None:
  assert escape_cell(None) == '-'
  assert escape_cell('') == '-'
  assert escape_cell('-') == '"-"'
  assert escape_cell(True) == 'True'
  assert escape_cell(42) == '42'
  assert escape_cell(()) == '-'
  assert escape_cell(('a', 'b')) == 'a, b'
  assert escape_cell('line1\nline2') == r'line1\nline2'
  assert escape_cell('café') == 'café'

  exact = 'a' * HANDOFF_TEXT_LIMIT
  assert truncate_text('') == ''
  assert truncate_text('-') == '-'
  assert truncate_text(exact) == exact
  assert truncate_text(exact + 'b') == exact + '…'
  assert truncate_text(exact + 'b', None) == exact + 'b'
  with_nl = ('a' * (HANDOFF_TEXT_LIMIT - 1)) + '\nb'
  assert truncate_text(with_nl) == f'{("a" * (HANDOFF_TEXT_LIMIT - 1))}\n…'
  assert (
    escape_cell(truncate_text(with_nl))
    == f'{("a" * (HANDOFF_TEXT_LIMIT - 1))}\\n…'
  )

  assert render_kv((('A', ''), ('B', '-'))) == 'A: -\nB: "-"'
  assert limit_notice(5, False) == ''
  assert (
    limit_notice(5, True)
    == 'Showing 5 rows; more exist. Pass --limit for more.'
  )


def test_render_table_empty_and_wide_chars() -> None:
  assert render_table(('ID', 'Name'), ()) == 'ID  Name\n--  ----'

  out = render_table(('Name', 'Note'), (('界a', 'x   '), ('hi', 'y')))
  assert out == 'Name  Note\n----  ----\n界a   x   \nhi    y'


def test_format_blocker_list() -> None:
  assert format_blocker_list([_sample_blocker()], 'open') == (
    'Blockers (status=open):\n'
    'ID  Status  Goal  Stage  Task  Description  Required  Resolution\n'
    '--  ------  ----  -----  ----  -----------  --------  ----------\n'
    '1   open    -     1      2     Stuck        Need key  -'
  )


def test_format_project_show() -> None:
  assert format_project_show(_sample_project()) == (
    'Name: demo\nStatus: active\nCharter complete: True\nObjective: Obj\n'
    'Scope: S\nNon-goals: N\nConstraints: C\nAcceptance: A\nSummary: Sum\n'
    'Next action: Next\nCreated: 10\nUpdated: 20'
  )


def test_format_project_show_with_refs() -> None:
  refs = _sample_refs()
  assert format_project_show(_sample_project(refs=refs)) == (
    'Name: demo\nStatus: active\nCharter complete: True\nObjective: Obj\n'
    'Scope: S\nNon-goals: N\nConstraints: C\nAcceptance: A\nSummary: Sum\n'
    'Next action: Next\nCreated: 10\nUpdated: 20\n\n'
    'Required reading (1):\n'
    'Path    Scope  Level    Description       Status\n'
    '------  -----  -------  ----------------  ------\n'
    'sys.md  -      project  Core agent rules  ok\n\n'
    'References (1):\n'
    'Path           Scope  Level        Description    Status\n'
    '-------------  -----  -----------  -------------  -------\n'
    '.tmp/notes.md  L1-20  stage, task  Scratch notes  missing'
  )
  assert format_project_show(_sample_project(refs=(refs[0],))) == (
    'Name: demo\nStatus: active\nCharter complete: True\nObjective: Obj\n'
    'Scope: S\nNon-goals: N\nConstraints: C\nAcceptance: A\nSummary: Sum\n'
    'Next action: Next\nCreated: 10\nUpdated: 20\n\n'
    'Required reading (1):\n'
    'Path    Scope  Level    Description       Status\n'
    '------  -----  -------  ----------------  ------\n'
    'sys.md  -      project  Core agent rules  ok'
  )


def test_format_kind_stage_and_task_lists() -> None:
  assert format_kind_list(
    [KindRecord('build', 'Implement capability.', True)]
  ) == (
    'Kind   Requires strategy  Summary\n'
    '-----  -----------------  ---------------------\n'
    'build  True               Implement capability.'
  )
  assert format_stage_list([_sample_stage()]) == (
    'ID  Name  Status  Deps  Outcome  Strategy  Exit evidence\n'
    '--  ----  ------  ----  -------  --------  -------------\n'
    '1   s1    active  -     Out      Strat     Ex'
  )
  assert format_task_list([_sample_task()]) == (
    'ID  Status  Kind   Priority  Stage  Goal  Deps  Tags  Title\n'
    '--  ------  -----  --------  -----  ----  ----  ----  -----\n'
    '2   active  build  0         1      1     1     -     T2'
  )


def test_format_ref_list() -> None:
  assert format_ref_list(_sample_refs()) == (
    'Path           Scope  Level        Required reading  '
    'Description       Status\n'
    '-------------  -----  -----------  ----------------  '
    '----------------  -------\n'
    'sys.md         -      project      True              '
    'Core agent rules  ok\n'
    '.tmp/notes.md  L1-20  stage, task  False             '
    'Scratch notes     missing'
  )


def test_format_goal_show() -> None:
  details = GoalDetails(
    _sample_goal(),
    (_sample_task(),),
    (_sample_blocker(),),
    _sample_decisions(),
    _sample_evidence(),
  )
  assert format_goal_show(details) == (
    'ID: 1\n'
    'Status: active\n'
    'Reason: -\n'
    'Stages: 1\n'
    'Text: Goal\n'
    'Started: 10\n'
    'Achieved: -\n\n'
    'Tasks (1):\n'
    'ID  Status  Kind   Priority  Stage  Goal  Deps  Tags  Title\n'
    '--  ------  -----  --------  -----  ----  ----  ----  -----\n'
    '2   active  build  0         1      1     1     -     T2\n\n'
    'Blockers (1):\n'
    'ID  Status  Goal  Stage  Task  Description  Required  Resolution\n'
    '--  ------  ----  -----  ----  -----------  --------  ----------\n'
    '1   open    -     1      2     Stuck        Need key  -\n\n'
    'Decisions (1):\n'
    'ID  Decided  Goal  Stage  Task  Summary\n'
    '--  -------  ----  -----  ----  ----------\n'
    '1   25       1     1      2     Use SQLite\n\n'
    'Evidence (1):\n'
    'ID  Captured  Goal  Stage  Task  Claim   Source  Result\n'
    '--  --------  ----  -----  ----  ------  ------  ------\n'
    '1   26        1     1      2     Passed  -       ok'
  )


def test_format_task_show_empty_refs() -> None:
  details = TaskDetails(
    _sample_task(),
    _sample_logs(),
    (_sample_blocker(),),
    _sample_decisions(),
    _sample_evidence(),
    (),
  )
  assert format_task_show(details) == (
    'ID: 2\n'
    'Status: active\n'
    'Kind: build\n'
    'Priority: 0\n'
    'Stage: 1\n'
    'Goal: 1\n'
    'Deps: 1\n'
    'Tags: -\n'
    'Title: T2\n'
    'Purpose: P\n'
    'Scope: S\n'
    'Exclusions: E\n'
    'Result: Res\n'
    'Completion evidence: CE\n'
    'Started: 12\n'
    'Completed: -\n\n'
    'Required reading (0):\n'
    'Path  Scope  Level  Description  Status\n'
    '----  -----  -----  -----------  ------\n\n'
    'References (0):\n'
    'Path  Scope  Level  Description  Status\n'
    '----  -----  -----  -----------  ------\n\n'
    'Logs (2):\n'
    'ID  Occurred  Kind     Message\n'
    '--  --------  -------  -------\n'
    '2   30        note     second\n'
    '1   20        started  first\n\n'
    'Blockers (1):\n'
    'ID  Status  Goal  Stage  Task  Description  Required  Resolution\n'
    '--  ------  ----  -----  ----  -----------  --------  ----------\n'
    '1   open    -     1      2     Stuck        Need key  -\n\n'
    'Decisions (1):\n'
    'ID  Decided  Goal  Stage  Task  Summary\n'
    '--  -------  ----  -----  ----  ----------\n'
    '1   25       1     1      2     Use SQLite\n\n'
    'Evidence (1):\n'
    'ID  Captured  Goal  Stage  Task  Claim   Source  Result\n'
    '--  --------  ----  -----  ----  ------  ------  ------\n'
    '1   26        1     1      2     Passed  -       ok'
  )


def test_format_task_show_with_refs() -> None:
  details = TaskDetails(
    _sample_task(),
    _sample_logs(),
    (_sample_blocker(),),
    _sample_decisions(),
    _sample_evidence(),
    _sample_refs(),
  )
  assert format_task_show(details) == (
    'ID: 2\n'
    'Status: active\n'
    'Kind: build\n'
    'Priority: 0\n'
    'Stage: 1\n'
    'Goal: 1\n'
    'Deps: 1\n'
    'Tags: -\n'
    'Title: T2\n'
    'Purpose: P\n'
    'Scope: S\n'
    'Exclusions: E\n'
    'Result: Res\n'
    'Completion evidence: CE\n'
    'Started: 12\n'
    'Completed: -\n\n'
    'Required reading (1):\n'
    'Path    Scope  Level    Description       Status\n'
    '------  -----  -------  ----------------  ------\n'
    'sys.md  -      project  Core agent rules  ok\n\n'
    'References (1):\n'
    'Path           Scope  Level        Description    Status\n'
    '-------------  -----  -----------  -------------  -------\n'
    '.tmp/notes.md  L1-20  stage, task  Scratch notes  missing\n\n'
    'Logs (2):\n'
    'ID  Occurred  Kind     Message\n'
    '--  --------  -------  -------\n'
    '2   30        note     second\n'
    '1   20        started  first\n\n'
    'Blockers (1):\n'
    'ID  Status  Goal  Stage  Task  Description  Required  Resolution\n'
    '--  ------  ----  -----  ----  -----------  --------  ----------\n'
    '1   open    -     1      2     Stuck        Need key  -\n\n'
    'Decisions (1):\n'
    'ID  Decided  Goal  Stage  Task  Summary\n'
    '--  -------  ----  -----  ----  ----------\n'
    '1   25       1     1      2     Use SQLite\n\n'
    'Evidence (1):\n'
    'ID  Captured  Goal  Stage  Task  Claim   Source  Result\n'
    '--  --------  ----  -----  ----  ------  ------  ------\n'
    '1   26        1     1      2     Passed  -       ok'
  )


def test_render_handoff_blocked_task_and_truncated_objective() -> None:
  blocked_task = TaskView(
    3,
    1,
    1,
    'explore',
    'T3',
    'P',
    'S',
    'E',
    'R',
    'CE',
    'blocked',
    0,
    (),
    (),
    11,
    None,
    None,
    12,
  )
  data = HandoffData(
    _sample_project(objective='x' * (HANDOFF_TEXT_LIMIT + 5)),
    _sample_goal(),
    _sample_task(),
    _sample_stage(),
    (),
    (blocked_task,),
    (),
    HandoffFocus('task', 2),
    _sample_decisions(),
    3,
    _sample_evidence(),
    1,
    _sample_logs(),
    2,
    (),
  )
  assert render_handoff(data) == (
    f'Project: demo\n'
    f'Status: active\n'
    f'Charter complete: True\n'
    f'Objective: {"x" * HANDOFF_TEXT_LIMIT}…\n'
    f'Summary: Sum\n'
    f'Next action: Next\n'
    f'Focus: task 2\n'
    f'\n'
    f'Active goal:\n'
    f'ID: 1\n'
    f'Stages: 1\n'
    f'Text: Goal\n'
    f'\n'
    f'Active task:\n'
    f'ID: 2\n'
    f'Kind: build\n'
    f'Stage: 1 (s1)\n'
    f'Stage strategy: Strat\n'
    f'Goal: 1\n'
    f'Deps: 1\n'
    f'Title: T2\n'
    f'Purpose: P\n'
    f'Scope: S\n'
    f'Exclusions: E\n'
    f'Result: Res\n'
    f'Completion evidence: CE\n'
    f'\n'
    f'Blocked tasks (1):\n'
    f'ID  Kind     Stage  Goal  Title\n'
    f'--  -------  -----  ----  -----\n'
    f'3   explore  1      1     T3\n'
    f'\n'
    f'Decisions (1 of 3):\n'
    f'ID  Decided  Summary\n'
    f'--  -------  ----------\n'
    f'1   25       Use SQLite\n'
    f'\n'
    f'Evidence (1 of 1):\n'
    f'ID  Captured  Claim   Result\n'
    f'--  --------  ------  ------\n'
    f'1   26        Passed  ok\n'
    f'\n'
    f'Task logs (2 of 2):\n'
    f'ID  Occurred  Kind     Message\n'
    f'--  --------  -------  -------\n'
    f'1   20        started  first\n'
    f'2   30        note     second'
  )


def test_render_handoff_with_refs() -> None:
  refs = _sample_refs()
  data = HandoffData(
    _sample_project(refs=refs),
    _sample_goal(),
    _sample_task(),
    _sample_stage(),
    (),
    (),
    (),
    HandoffFocus('task', 2),
    _sample_decisions(),
    1,
    _sample_evidence(),
    1,
    _sample_logs(),
    2,
    refs,
  )
  assert render_handoff(data) == (
    'Project: demo\n'
    'Status: active\n'
    'Charter complete: True\n'
    'Objective: Obj\n'
    'Summary: Sum\n'
    'Next action: Next\n'
    'Focus: task 2\n\n'
    'Active goal:\n'
    'ID: 1\n'
    'Stages: 1\n'
    'Text: Goal\n\n'
    'Active task:\n'
    'ID: 2\n'
    'Kind: build\n'
    'Stage: 1 (s1)\n'
    'Stage strategy: Strat\n'
    'Goal: 1\n'
    'Deps: 1\n'
    'Title: T2\n'
    'Purpose: P\n'
    'Scope: S\n'
    'Exclusions: E\n'
    'Result: Res\n'
    'Completion evidence: CE\n\n'
    'Required reading (1):\n'
    'Path    Scope  Level    Description       Status\n'
    '------  -----  -------  ----------------  ------\n'
    'sys.md  -      project  Core agent rules  ok\n\n'
    'References (1):\n'
    'Path           Scope  Level        Description    Status\n'
    '-------------  -----  -----------  -------------  -------\n'
    '.tmp/notes.md  L1-20  stage, task  Scratch notes  missing\n\n'
    'Decisions (1 of 1):\n'
    'ID  Decided  Summary\n'
    '--  -------  ----------\n'
    '1   25       Use SQLite\n\n'
    'Evidence (1 of 1):\n'
    'ID  Captured  Claim   Result\n'
    '--  --------  ------  ------\n'
    '1   26        Passed  ok\n\n'
    'Task logs (2 of 2):\n'
    'ID  Occurred  Kind     Message\n'
    '--  --------  -------  -------\n'
    '1   20        started  first\n'
    '2   30        note     second'
  )


def test_render_handoff_truncates_long_refs() -> None:
  long_refs = (
    RefView(
      'long.md',
      's' * (HANDOFF_TEXT_LIMIT + 5),
      'd' * (HANDOFF_TEXT_LIMIT + 5),
      True,
      False,
      ('project',),
    ),
  )
  data = HandoffData(
    _sample_project(),
    None,
    None,
    None,
    (),
    (),
    (),
    None,
    (),
    0,
    (),
    0,
    (),
    0,
    long_refs,
  )
  assert render_handoff(data) == (
    'Project: demo\n'
    'Status: active\n'
    'Charter complete: True\n'
    'Objective: Obj\n'
    'Summary: Sum\n'
    'Next action: Next\n'
    'Focus: none\n\n'
    'Required reading (1):\n'
    f'Path     Scope{" " * (HANDOFF_TEXT_LIMIT - 4)}  Level    '
    f'Description{" " * (HANDOFF_TEXT_LIMIT - 10)}  Status\n'
    f'-------  {"-" * (HANDOFF_TEXT_LIMIT + 1)}  -------  '
    f'{"-" * (HANDOFF_TEXT_LIMIT + 1)}  ------\n'
    f'long.md  {"s" * HANDOFF_TEXT_LIMIT}…  project  '
    f'{"d" * HANDOFF_TEXT_LIMIT}…  ok'
  )


def test_render_handoff_escapes_table_cells_once() -> None:
  data = HandoffData(
    _sample_project(),
    None,
    None,
    None,
    (),
    (),
    (),
    None,
    (DecisionRecord(1, None, None, None, '-', '', '', '', 25),),
    1,
    (EvidenceRecord(1, None, None, None, 'Claim', '', '', 26),),
    1,
    (),
    0,
    (),
  )
  assert render_handoff(data) == (
    'Project: demo\n'
    'Status: active\n'
    'Charter complete: True\n'
    'Objective: Obj\n'
    'Summary: Sum\n'
    'Next action: Next\n'
    'Focus: none\n\n'
    'Decisions (1 of 1):\n'
    'ID  Decided  Summary\n'
    '--  -------  -------\n'
    '1   25       "-"\n\n'
    'Evidence (1 of 1):\n'
    'ID  Captured  Claim  Result\n'
    '--  --------  -----  ------\n'
    '1   26        Claim  -'
  )


def test_render_handoff_escapes_kv_once() -> None:
  pv = ProjectView(
    'demo',
    'active',
    'say "hi"',
    'S',
    'N',
    'C',
    'A',
    '',
    '-',
    True,
    10,
    20,
    (),
  )
  goal = GoalView(1, 'line1\nline2', 'active', '', (1,), 10, 10, None, 10)
  stage = StageView(
    1,
    'stage "1"\nnext',
    'Out',
    '',
    '',
    '',
    'Ex',
    1,
    'active',
    (),
    None,
    None,
    10,
    10,
  )
  task = TaskView(
    2,
    1,
    1,
    'build',
    r'path\to\file',
    'P',
    'S',
    'E',
    '-',
    '',
    'active',
    0,
    (),
    (),
    11,
    12,
    None,
    12,
  )
  assert render_handoff(
    HandoffData(
      pv,
      goal,
      task,
      stage,
      (),
      (),
      (),
      HandoffFocus('task', 2),
      (),
      0,
      (),
      0,
      (),
      0,
      (),
    )
  ) == (
    'Project: demo\n'
    'Status: active\n'
    'Charter complete: True\n'
    'Objective: say \\"hi\\"\n'
    'Summary: -\n'
    'Next action: "-"\n'
    'Focus: task 2\n'
    '\n'
    'Active goal:\n'
    'ID: 1\n'
    'Stages: 1\n'
    'Text: line1\\nline2\n'
    '\n'
    'Active task:\n'
    'ID: 2\n'
    'Kind: build\n'
    'Stage: 1 (stage \\"1\\"\\nnext)\n'
    'Stage strategy: -\n'
    'Goal: 1\n'
    'Deps: -\n'
    'Title: path\\\\to\\\\file\n'
    'Purpose: P\n'
    'Scope: S\n'
    'Exclusions: E\n'
    'Result: "-"\n'
    'Completion evidence: -'
  )


def test_render_handoff_truncates_and_escapes_kv_once() -> None:
  prefix = 'a' * (HANDOFF_TEXT_LIMIT - 1)
  pv_long = ProjectView(
    'demo',
    'active',
    f'{prefix}"x',
    'S',
    'N',
    'C',
    'A',
    f'{prefix}\nx',
    f'{prefix}\\x',
    True,
    10,
    20,
    (),
  )
  goal_dash = GoalView(1, '-', 'active', '', (1,), 10, 10, None, 10)
  stage_long = StageView(
    1,
    f'{prefix}"x',
    'Out',
    'say "go"\nnow',
    '',
    '',
    'Ex',
    1,
    'active',
    (),
    None,
    None,
    10,
    10,
  )
  task_long = TaskView(
    2,
    1,
    1,
    'build',
    '',
    f'{prefix}"p',
    f'{prefix}\ns',
    f'{prefix}\\e',
    'line1\n"line2"',
    f'{prefix}\nx',
    'active',
    0,
    (),
    (),
    11,
    12,
    None,
    12,
  )
  assert render_handoff(
    HandoffData(
      pv_long,
      goal_dash,
      task_long,
      stage_long,
      (),
      (),
      (),
      HandoffFocus('task', 2),
      (),
      0,
      (),
      0,
      (),
      0,
      (),
    )
  ) == (
    'Project: demo\n'
    'Status: active\n'
    'Charter complete: True\n'
    f'Objective: {prefix}\\"…\n'
    f'Summary: {prefix}\\n…\n'
    f'Next action: {prefix}\\\\…\n'
    'Focus: task 2\n'
    '\n'
    'Active goal:\n'
    'ID: 1\n'
    'Stages: 1\n'
    'Text: "-"\n'
    '\n'
    'Active task:\n'
    'ID: 2\n'
    'Kind: build\n'
    f'Stage: 1 ({prefix}\\"…)\n'
    'Stage strategy: say \\"go\\"\\nnow\n'
    'Goal: 1\n'
    'Deps: -\n'
    'Title: -\n'
    f'Purpose: {prefix}\\"…\n'
    f'Scope: {prefix}\\n…\n'
    f'Exclusions: {prefix}\\\\…\n'
    'Result: line1\\n\\"line2\\"\n'
    f'Completion evidence: {prefix}\\n…'
  )


def test_ref_unchecked_and_handoff_json_wire_contract() -> None:
  assert format_ref_status(None) == 'unchecked'
  assert format_ref_status(False) == 'ok'
  assert format_ref_status(True) == 'missing'

  unchecked_ref = RefView('sys.md', '', 'Rules', True, None, ('project',))
  assert format_ref_list((unchecked_ref,)) == (
    'Path    Scope  Level    Required reading  Description  Status\n'
    '------  -----  -------  ----------------  -----------  ---------\n'
    'sys.md  -      project  True              Rules        unchecked'
  )

  pv = ProjectView(
    'demo', 'active', 'Obj', 'S', 'N', 'C', 'A', '', '', True, 10, 20, ()
  )
  h_with_focus = HandoffData(
    pv,
    None,
    None,
    None,
    (),
    (),
    (),
    HandoffFocus('goal', 7),
    (),
    0,
    (),
    0,
    (),
    0,
    (unchecked_ref,),
  )
  assert dataclass_to_dict(h_with_focus) == {
    'project': {
      'name': 'demo',
      'status': 'active',
      'objective': 'Obj',
      'scope': 'S',
      'non_goals': 'N',
      'constraints_text': 'C',
      'acceptance': 'A',
      'summary': '',
      'next_action': '',
      'charter_complete': True,
      'created_at': 10,
      'updated_at': 20,
      'refs': [],
    },
    'active_goal': None,
    'active_task': None,
    'active_stage': None,
    'open_blockers': [],
    'blocked_goals': [],
    'blocked_tasks': [],
    'focus_kind': 'goal',
    'focus_id': 7,
    'decisions': [],
    'decisions_total': 0,
    'evidence': [],
    'evidence_total': 0,
    'task_logs': [],
    'task_logs_total': 0,
    'refs': [
      {
        'path': 'sys.md',
        'scope': '',
        'description': 'Rules',
        'required_reading': True,
        'missing': None,
        'levels': ['project'],
      }
    ],
  }

  h_no_focus = HandoffData(
    pv, None, None, None, (), (), (), None, (), 0, (), 0, (), 0, ()
  )
  d_none = dataclass_to_dict(h_no_focus)
  assert d_none['focus_kind'] is None
  assert d_none['focus_id'] is None
  assert 'focus' not in d_none


def test_dataclass_to_dict_rejects_non_dataclass() -> None:
  for bad in ({'a': 1}, 42, ProjectView):
    with pytest.raises(
      TypeError, match=r'^Expected a dataclass instance$'
    ):
      dataclass_to_dict(bad)


def test_format_project_goal_lists_and_pagination_notices() -> None:
  assert format_project_list(
    [ProjectSummary('alpha', 'active', 'Ship', 'WIP', 'Next', 10, 20)]
  ) == (
    'Name   Status  Objective  Summary  Next action\n'
    '-----  ------  ---------  -------  -----------\n'
    'alpha  active  Ship       WIP      Next'
  )
  assert format_goal_list([_sample_goal()]) == (
    'ID  Status  Stages  Reason  Text\n'
    '--  ------  ------  ------  ----\n'
    '1   active  1       -       Goal'
  )
  assert format_task_logs(_sample_logs(), True) == (
    'ID  Occurred  Kind     Message\n'
    '--  --------  -------  -------\n'
    '2   30        note     second\n'
    '1   20        started  first\n'
    'Showing 2 rows; more exist. Pass --limit for more.'
  )
  assert format_decision_list(_sample_decisions(), True) == (
    'ID  Decided  Goal  Stage  Task  Summary\n'
    '--  -------  ----  -----  ----  ----------\n'
    '1   25       1     1      2     Use SQLite\n'
    'Showing 1 rows; more exist. Pass --limit for more.'
  )
  assert format_evidence_list(_sample_evidence(), True) == (
    'ID  Captured  Goal  Stage  Task  Claim   Source  Result\n'
    '--  --------  ----  -----  ----  ------  ------  ------\n'
    '1   26        1     1      2     Passed  -       ok\n'
    'Showing 1 rows; more exist. Pass --limit for more.'
  )


def test_render_handoff_blockers_goals_and_truncated_log_kind() -> None:
  long_kind = 'k' * (HANDOFF_TEXT_LIMIT + 5)
  blocked_goal = GoalView(
    2,
    'Unblock release',
    'blocked',
    'Need sign-off',
    (1,),
    10,
    10,
    None,
    15,
  )
  data = HandoffData(
    _sample_project(),
    None,
    None,
    None,
    (_sample_blocker(),),
    (),
    (blocked_goal,),
    HandoffFocus('goal', 2),
    (),
    0,
    (),
    0,
    (TaskLog(9, 2, 40, long_kind, 'msg'),),
    1,
    (),
  )
  assert render_handoff(data) == (
    'Project: demo\n'
    'Status: active\n'
    'Charter complete: True\n'
    'Objective: Obj\n'
    'Summary: Sum\n'
    'Next action: Next\n'
    'Focus: goal 2\n\n'
    'Open blockers (1):\n'
    'ID  Goal  Task  Description  Required\n'
    '--  ----  ----  -----------  --------\n'
    '1   -     2     Stuck        Need key\n\n'
    'Blocked goals (1):\n'
    'ID  Reason         Text\n'
    '--  -------------  ---------------\n'
    '2   Need sign-off  Unblock release\n\n'
    'Task logs (1 of 1):\n'
    f'ID  Occurred  Kind{" " * (HANDOFF_TEXT_LIMIT - 3)}  Message\n'
    f'--  --------  {"-" * (HANDOFF_TEXT_LIMIT + 1)}  -------\n'
    f'9   40        {"k" * HANDOFF_TEXT_LIMIT}…  msg'
  )
