from __future__ import annotations

import base64
import json
import shutil
import time
from collections.abc import Iterator
from pathlib import Path

import click
import pytest
from click.testing import CliRunner

import proj.cli as cli_mod
import proj.db as db_mod
from proj.cli import project_group
from proj.tst import ram_tempdir

_FIXED_NOW = 1_700_000_000


@pytest.fixture(autouse=True)
def _fixed_clock(monkeypatch: pytest.MonkeyPatch) -> None:
  monkeypatch.setattr(time, 'time', lambda: float(_FIXED_NOW))


@pytest.fixture
def shm_root() -> Iterator[Path]:
  with ram_tempdir(prefix='proj-cli-test-') as root:
    yield root


def _invoke(
  runner: CliRunner, root: Path, args: list[str]
) -> tuple[int, str]:
  res = runner.invoke(project_group, ['--root', str(root), *args])
  return res.exit_code, res.output


def _create_chartered_project(
  runner: CliRunner,
  root: Path,
  name: str = 'alpha',
  *,
  objective: str = 'Build CLI',
  scope: str = 'Core',
  non_goals: str = 'GUI',
  constraints: str = 'Strict',
  acceptance: str = 'Tests pass',
) -> tuple[int, str]:
  return _invoke(
    runner,
    root,
    [
      'create',
      name,
      '--objective',
      objective,
      '--scope',
      scope,
      '--non-goals',
      non_goals,
      '--constraints',
      constraints,
      '--acceptance',
      acceptance,
      '--json',
    ],
  )


def _create_stage(
  runner: CliRunner,
  root: Path,
  project: str,
  name: str,
  *,
  outcome: str = 'Stage done',
  strategy: str | None = None,
  exit_evidence: str | None = None,
  depends_on: str | None = None,
) -> tuple[int, str]:
  args = ['stage', 'create', project, name, '--outcome', outcome]
  if strategy is not None:
    args.extend(('--strategy', strategy))
  if exit_evidence is not None:
    args.extend(('--exit-evidence', exit_evidence))
  if depends_on is not None:
    args.extend(('--depends-on', depends_on))
  args.append('--json')
  return _invoke(runner, root, args)


def _create_task(
  runner: CliRunner,
  root: Path,
  project: str,
  *,
  title: str = 'T1',
  stage: str = 's1',
  goal: str | None = None,
  kind: str | None = 'build',
  depends_on: str | None = None,
  tags: tuple[str, ...] = (),
) -> tuple[int, str]:
  args = [
    'task',
    'create',
    project,
    '--title',
    title,
    '--stage',
    stage,
    '--purpose',
    'P',
    '--scope',
    'S',
    '--exclusions',
    'E',
    '--result',
    'R',
    '--completion-evidence',
    'CE',
  ]
  if goal is not None:
    args.extend(('--goal', goal))
  if kind is not None:
    args.extend(('--kind', kind))
  if depends_on is not None:
    args.extend(('--depends-on', depends_on))
  for tag in tags:
    args.extend(('--tag', tag))
  args.append('--json')
  return _invoke(runner, root, args)


def _setup_ref_project(runner: CliRunner, root: Path) -> None:
  (root / 'sys.md').write_text('sys\n', encoding='utf-8')
  (root / '.tmp').mkdir(exist_ok=True)
  (root / '.tmp' / 'notes.md').write_text('notes\n', encoding='utf-8')
  assert (
    _create_chartered_project(
      runner,
      root,
      'readproj',
      objective='Test ref',
      scope='S',
      non_goals='N',
      constraints='C',
      acceptance='A',
    )[0]
    == 0
  )
  assert (
    _create_stage(
      runner, root, 'readproj', 's1', outcome='O', strategy='S'
    )[0]
    == 0
  )
  assert (
    _create_task(runner, root, 'readproj', title='T1', stage='s1')[0] == 0
  )
  assert (
    _invoke(runner, root, ['task', 'activate', 'readproj', '1'])[0] == 0
  )
  assert (
    _invoke(
      runner,
      root,
      [
        'ref',
        'add',
        'readproj',
        'sys.md',
        '--scope',
        'L1',
        '--description',
        'R1',
        '--required-reading',
      ],
    )[0]
    == 0
  )
  assert (
    _invoke(runner, root, ['ref', 'add', 'readproj', 'proj-missing.md'])[0]
    == 0
  )
  assert (
    _invoke(
      runner,
      root,
      [
        'ref',
        'add',
        'readproj',
        'sys.md',
        '--scope',
        '',
        '--desc',
        'G1',
        '--required-reading',
      ],
    )[0]
    == 0
  )
  assert (
    _invoke(
      runner,
      root,
      [
        'ref',
        'add',
        'readproj',
        'absent.md',
        '--stage',
        's1',
        '--scope',
        'L1-9',
        '--desc',
        'Stage ref',
      ],
    )[0]
    == 0
  )
  assert (
    _invoke(
      runner,
      root,
      [
        'ref',
        'add',
        'readproj',
        '.tmp/notes.md',
        '--task',
        '1',
        '--scope',
        'sec 2',
        '--desc',
        'Task notes',
        '--required-reading',
      ],
    )[0]
    == 0
  )


def _setup_guard_project(runner: CliRunner, root: Path) -> None:
  assert (
    _create_chartered_project(
      runner,
      root,
      'guard',
      objective='V3',
      scope='S3',
      non_goals='N3',
      constraints='C3',
      acceptance='A3',
    )[0]
    == 0
  )
  assert (
    _create_stage(
      runner,
      root,
      'guard',
      's1',
      outcome='O1',
      strategy='St1',
      exit_evidence='Ex1',
    )[0]
    == 0
  )
  assert (
    _create_stage(
      runner,
      root,
      'guard',
      's2',
      outcome='O2',
      strategy='St2',
      exit_evidence='Ex2',
      depends_on='s1',
    )[0]
    == 0
  )
  assert (
    _invoke(
      runner,
      root,
      ['goal', 'create', 'guard', '--text', 'G1', '--stage', 's1'],
    )[0]
    == 0
  )
  assert (
    _create_task(runner, root, 'guard', title='T1', stage='s1', goal='1')[
      0
    ]
    == 0
  )
  assert (
    _create_task(runner, root, 'guard', title='T2', stage='s1')[0] == 0
  )
  assert _invoke(runner, root, ['task', 'activate', 'guard', '1'])[0] == 0


def test_cli_project_create_update_and_list(shm_root: Path) -> None:
  runner = CliRunner()
  code, out = _create_chartered_project(runner, shm_root)
  assert code == 0
  assert json.loads(out) == {
    'name': 'alpha',
    'status': 'active',
    'objective': 'Build CLI',
    'scope': 'Core',
    'non_goals': 'GUI',
    'constraints_text': 'Strict',
    'acceptance': 'Tests pass',
    'summary': '',
    'next_action': '',
    'charter_complete': True,
    'created_at': _FIXED_NOW,
    'updated_at': _FIXED_NOW,
    'refs': [],
  }
  assert (shm_root / '.tmp' / 'alpha').is_dir()

  code, out = _invoke(
    runner, shm_root, ['update', 'alpha', '--summary', 'Started', '--json']
  )
  assert code == 0
  assert json.loads(out) == {
    'name': 'alpha',
    'status': 'active',
    'objective': 'Build CLI',
    'scope': 'Core',
    'non_goals': 'GUI',
    'constraints_text': 'Strict',
    'acceptance': 'Tests pass',
    'summary': 'Started',
    'next_action': '',
    'charter_complete': True,
    'created_at': _FIXED_NOW,
    'updated_at': _FIXED_NOW,
    'refs': [],
  }

  code, out = _invoke(runner, shm_root, ['list', '--json'])
  assert code == 0
  assert json.loads(out) == [
    {
      'name': 'alpha',
      'status': 'active',
      'objective': 'Build CLI',
      'summary': 'Started',
      'next_action': '',
      'created_at': _FIXED_NOW,
      'updated_at': _FIXED_NOW,
    }
  ]


def test_cli_stage_create_dependency_and_rename(shm_root: Path) -> None:
  runner = CliRunner()
  assert _create_chartered_project(runner, shm_root)[0] == 0

  code, out = _create_stage(
    runner,
    shm_root,
    'alpha',
    's1',
    outcome='Stage 1 done',
    strategy='Initial strategy',
    exit_evidence='Ev 1',
  )
  assert code == 0
  assert json.loads(out) == {
    'id': 1,
    'name': 's1',
    'outcome': 'Stage 1 done',
    'strategy': 'Initial strategy',
    'purpose': '',
    'entry_conditions': '',
    'exit_evidence': 'Ev 1',
    'position': 1,
    'status': 'pending',
    'dependencies': [],
    'achievement_evidence_id': None,
    'achieved_at': None,
    'created_at': _FIXED_NOW,
    'updated_at': _FIXED_NOW,
  }
  assert (shm_root / '.tmp' / 'alpha' / 'stage-1').is_dir()

  code, out = _create_stage(
    runner,
    shm_root,
    'alpha',
    's2',
    outcome='Stage 2 done',
    depends_on='s1',
  )
  assert code == 0
  assert json.loads(out) == {
    'id': 2,
    'name': 's2',
    'outcome': 'Stage 2 done',
    'strategy': '',
    'purpose': '',
    'entry_conditions': '',
    'exit_evidence': '',
    'position': 2,
    'status': 'pending',
    'dependencies': [1],
    'achievement_evidence_id': None,
    'achieved_at': None,
    'created_at': _FIXED_NOW,
    'updated_at': _FIXED_NOW,
  }

  code, out = _invoke(
    runner,
    shm_root,
    [
      'stage',
      'update',
      'alpha',
      's1',
      '--stage-name',
      'stage-one',
      '--json',
    ],
  )
  assert code == 0
  assert json.loads(out)['name'] == 'stage-one'


def test_cli_goal_create_text_and_copy(shm_root: Path) -> None:
  runner = CliRunner()
  assert _create_chartered_project(runner, shm_root)[0] == 0
  assert (
    _create_stage(
      runner,
      shm_root,
      'alpha',
      'stage-one',
      outcome='Stage 1 done',
      strategy='Initial strategy',
      exit_evidence='Ev 1',
    )[0]
    == 0
  )

  goal_txt = 'Deliver\nalpha!'
  code, out = _invoke(
    runner,
    shm_root,
    [
      'goal',
      'create',
      'alpha',
      '--text',
      goal_txt,
      '--stage',
      'stage-one',
    ],
  )
  assert code == 0 and out == (
    'Goal 1: active\n'
    'Project plane only; sync the harness goal with '
    '0 proj goal text alpha or 0 proj goal copy alpha.\n'
  )

  code, out = _invoke(runner, shm_root, ['goal', 'text', 'alpha'])
  assert code == 0 and out == f'{goal_txt}\n'

  code, out = _invoke(runner, shm_root, ['goal', 'copy', 'alpha'])
  b64 = base64.b64encode(goal_txt.encode('utf-8')).decode('ascii')
  assert code == 0 and out == f'\x1b]52;c;{b64}\x07'


def test_cli_task_workflow_logs_decision_evidence_and_handoff(
  shm_root: Path,
) -> None:
  runner = CliRunner()
  assert _create_chartered_project(runner, shm_root)[0] == 0
  assert (
    _create_stage(
      runner,
      shm_root,
      'alpha',
      'stage-one',
      outcome='Stage 1 done',
      strategy='Initial strategy',
      exit_evidence='Ev 1',
    )[0]
    == 0
  )
  assert (
    _invoke(
      runner,
      shm_root,
      [
        'goal',
        'create',
        'alpha',
        '--text',
        'Deliver alpha',
        '--stage',
        'stage-one',
      ],
    )[0]
    == 0
  )

  code, out = _create_task(
    runner,
    shm_root,
    'alpha',
    title='T1',
    stage='stage-one',
    goal='active',
    kind='build',
    tags=('core',),
  )
  assert code == 0
  assert json.loads(out) == {
    'id': 1,
    'stage_id': 1,
    'goal_id': 1,
    'kind': 'build',
    'title': 'T1',
    'purpose': 'P',
    'scope': 'S',
    'exclusions': 'E',
    'result': 'R',
    'completion_evidence': 'CE',
    'status': 'pending',
    'priority': 0,
    'dependencies': [],
    'tags': ['core'],
    'created_at': _FIXED_NOW,
    'started_at': None,
    'completed_at': None,
    'updated_at': _FIXED_NOW,
  }

  code, out = _invoke(
    runner,
    shm_root,
    ['task', 'ready', 'alpha', '--kind', 'build', '--json'],
  )
  assert code == 0 and [t['id'] for t in json.loads(out)] == [1]

  code, out = _invoke(
    runner, shm_root, ['task', 'activate', 'alpha', '1', '--kind', 'build']
  )
  assert code == 0 and out == 'Task 1: active\n'

  code, out = _invoke(
    runner, shm_root, ['task', 'add-log', 'alpha', '1', 'Progress']
  )
  assert code == 0 and out == 'Log 2\n'

  code, out = _invoke(
    runner,
    shm_root,
    ['decision', 'create', 'alpha', '--summary', 'Dec 1', '--task', '1'],
  )
  assert code == 0 and out == 'Decision 1\n'

  code, out = _invoke(
    runner,
    shm_root,
    [
      'evidence',
      'create',
      'alpha',
      '--claim',
      'Ev 1',
      '--task',
      '1',
      '--json',
    ],
  )
  assert code == 0
  assert json.loads(out) == {
    'id': 1,
    'goal_id': 1,
    'stage_id': 1,
    'task_id': 1,
    'claim': 'Ev 1',
    'source': '',
    'result': '',
    'captured_at': _FIXED_NOW,
  }

  code, out = _invoke(runner, shm_root, ['handoff', 'alpha', '--json'])
  assert code == 0
  hj = json.loads(out)
  assert hj['focus_kind'] == 'task'
  assert hj['focus_id'] == 1
  assert hj['task_logs'] == [
    {
      'id': 2,
      'task_id': 1,
      'occurred_at': _FIXED_NOW,
      'kind': 'note',
      'message': 'Progress',
    },
    {
      'id': 1,
      'task_id': 1,
      'occurred_at': _FIXED_NOW,
      'kind': 'started',
      'message': 'Task activated',
    },
  ]


def test_cli_blocker_stage_achieve_and_archive(shm_root: Path) -> None:
  runner = CliRunner()
  assert _create_chartered_project(runner, shm_root)[0] == 0
  assert (
    _create_stage(
      runner,
      shm_root,
      'alpha',
      'stage-one',
      outcome='Stage 1 done',
      strategy='Initial strategy',
      exit_evidence='Ev 1',
    )[0]
    == 0
  )
  assert (
    _invoke(
      runner,
      shm_root,
      [
        'goal',
        'create',
        'alpha',
        '--text',
        'Deliver alpha',
        '--stage',
        'stage-one',
      ],
    )[0]
    == 0
  )
  assert (
    _create_task(
      runner,
      shm_root,
      'alpha',
      title='T1',
      stage='stage-one',
      goal='active',
    )[0]
    == 0
  )
  assert (
    _invoke(runner, shm_root, ['task', 'activate', 'alpha', '1'])[0] == 0
  )
  assert (
    _invoke(
      runner,
      shm_root,
      ['evidence', 'create', 'alpha', '--claim', 'Ev 1', '--task', '1'],
    )[0]
    == 0
  )

  code, out = _invoke(
    runner,
    shm_root,
    [
      'blocker',
      'create',
      'alpha',
      '--description',
      'Wait',
      '--required',
      'Go',
      '--task',
      '1',
    ],
  )
  assert code == 0 and out == 'Blocker 1: open\n'

  code, out = _invoke(
    runner,
    shm_root,
    ['blocker', 'resolve', 'alpha', '1', '--resolution', 'Unblocked'],
  )
  assert code == 0 and out == 'Blocker 1: resolved\nUnblocked task: 1\n'

  code, out = _invoke(
    runner,
    shm_root,
    ['task', 'update', 'alpha', '1', '--no-goal', '--json'],
  )
  assert code == 0 and json.loads(out)['goal_id'] is None

  assert (
    _invoke(runner, shm_root, ['task', 'activate', 'alpha', '1'])[0] == 0
  )
  assert (
    _invoke(runner, shm_root, ['task', 'complete', 'alpha', '1'])[0] == 0
  )
  code, out = _invoke(
    runner,
    shm_root,
    [
      'stage',
      'achieve',
      'alpha',
      'stage-one',
      '--evidence',
      '1',
      '--json',
    ],
  )
  assert code == 0
  assert json.loads(out) == {
    'id': 1,
    'name': 'stage-one',
    'outcome': 'Stage 1 done',
    'strategy': 'Initial strategy',
    'purpose': '',
    'entry_conditions': '',
    'exit_evidence': 'Ev 1',
    'position': 1,
    'status': 'achieved',
    'dependencies': [],
    'achievement_evidence_id': 1,
    'achieved_at': _FIXED_NOW,
    'created_at': _FIXED_NOW,
    'updated_at': _FIXED_NOW,
  }

  code, out = _invoke(
    runner,
    shm_root,
    ['decision', 'list', 'alpha', '--no-task', '--json'],
  )
  assert code == 0 and json.loads(out) == {'items': [], 'has_more': False}

  code, out = _invoke(runner, shm_root, ['archive', 'alpha', '--json'])
  arch_dir = shm_root / '.tmp' / 'archive'
  assert code == 0
  assert json.loads(out) == {
    'name': 'alpha',
    'archive_path': str(arch_dir / f'alpha-{_FIXED_NOW}.sqlite3'),
    'archive_dir': str(arch_dir / f'alpha-{_FIXED_NOW}'),
  }
  assert (arch_dir / f'alpha-{_FIXED_NOW}.sqlite3').is_file()
  assert (arch_dir / f'alpha-{_FIXED_NOW}').is_dir()


def test_cli_error_cases(shm_root: Path) -> None:
  runner = CliRunner()
  assert (
    _invoke(runner, shm_root, ['create', 'beta', '--objective', 'Beta'])[0]
    == 0
  )
  assert (
    _invoke(
      runner, shm_root, ['stage', 'create', 'beta', 's1', '--outcome', 'O']
    )[0]
    == 0
  )
  assert (
    _invoke(
      runner,
      shm_root,
      ['task', 'create', 'beta', '--title', 'T1', '--stage', 's1'],
    )[0]
    == 0
  )

  for bad_args, expected_out in (
    (
      ['show', 'missing'],
      f'Error: Project database does not exist: '
      f'{shm_root / ".tmp" / "missing.sqlite3"}\n',
    ),
    (
      [
        'blocker',
        'create',
        'beta',
        '--description',
        'D',
        '--required',
        'R',
      ],
      'Error: Blocker must target a task or goal\n',
    ),
    (
      ['task', 'update', 'beta', '1', '--goal', '1', '--no-goal'],
      'Error: Cannot combine --goal and --no-goal\n',
    ),
    (
      ['task', 'activate', 'beta', '1'],
      'Error: Task 1 is not ready for activation:\n'
      '- Project charter must be complete\n'
      '- Task kind is required before activation\n'
      '- Task purpose must be substantive\n'
      '- Task scope must be substantive\n'
      '- Task exclusions must be substantive\n'
      '- Task result must be substantive\n'
      '- Task completion evidence must be substantive\n',
    ),
    (
      ['kind', 'create', 'beta', 'BAD', '--summary', 'Invalid'],
      "Error: Invalid task kind name: 'BAD'\n",
    ),
    (
      ['kind', 'update', 'beta', 'missing', '--summary', 'Missing'],
      "Error: Task kind not found: 'missing'\n",
    ),
  ):
    code, out = _invoke(runner, shm_root, bad_args)
    assert code != 0 and out == expected_out


def test_cli_kinds_list_create_and_update(shm_root: Path) -> None:
  runner = CliRunner()
  assert (
    _create_chartered_project(
      runner,
      shm_root,
      'gamma',
      objective='Test kinds',
      scope='S',
      non_goals='N',
      constraints='C',
      acceptance='A',
    )[0]
    == 0
  )

  code, out = _invoke(
    runner, shm_root, ['kind', 'list', 'gamma', '--json']
  )
  assert code == 0
  assert [item['name'] for item in json.loads(out)] == [
    'build',
    'explore',
    'move',
    'prototype',
    'reconcile',
    'refactor',
    'remove',
    'verify',
  ]

  code, out = _invoke(
    runner,
    shm_root,
    [
      'kind',
      'create',
      'gamma',
      'audit',
      '--summary',
      'Audit checks.',
      '--no-requires-strategy',
      '--json',
    ],
  )
  assert code == 0 and json.loads(out) == {
    'name': 'audit',
    'summary': 'Audit checks.',
    'requires_strategy': False,
  }

  code, out = _invoke(
    runner,
    shm_root,
    [
      'kind',
      'update',
      'gamma',
      'audit',
      '--requires-strategy',
      '--json',
    ],
  )
  assert code == 0 and json.loads(out) == {
    'name': 'audit',
    'summary': 'Audit checks.',
    'requires_strategy': True,
  }


def test_cli_task_dependencies_and_activation_kind(shm_root: Path) -> None:
  runner = CliRunner()
  assert (
    _create_chartered_project(
      runner,
      shm_root,
      'gamma',
      objective='Test kinds',
      scope='S',
      non_goals='N',
      constraints='C',
      acceptance='A',
    )[0]
    == 0
  )
  assert (
    _create_stage(runner, shm_root, 'gamma', 's1', outcome='Out')[0] == 0
  )
  assert (
    _invoke(
      runner,
      shm_root,
      [
        'stage',
        'update',
        'gamma',
        's1',
        '--strategy',
        'Step-by-step plan',
      ],
    )[0]
    == 0
  )
  assert (
    _create_task(
      runner, shm_root, 'gamma', title='T1', stage='s1', kind=None
    )[0]
    == 0
  )

  code, out = _create_task(
    runner,
    shm_root,
    'gamma',
    title='T2',
    stage='s1',
    kind='build',
    depends_on='1',
  )
  assert code == 0 and json.loads(out)['dependencies'] == [1]

  code, out = _invoke(
    runner,
    shm_root,
    ['task', 'list', 'gamma', '--kind', 'build', '--json'],
  )
  assert code == 0 and [t['id'] for t in json.loads(out)] == [2]

  code, out = _invoke(
    runner,
    shm_root,
    ['task', 'remove-dependency', 'gamma', '2', '1', '--json'],
  )
  assert code == 0 and json.loads(out)['dependencies'] == []

  code, out = _invoke(
    runner,
    shm_root,
    ['task', 'add-dependency', 'gamma', '2', '1', '--json'],
  )
  assert code == 0 and json.loads(out)['dependencies'] == [1]

  code, out = _invoke(
    runner,
    shm_root,
    ['task', 'update', 'gamma', '1', '--kind', 'explore', '--json'],
  )
  assert code == 0 and json.loads(out)['kind'] == 'explore'

  code, out = _invoke(
    runner, shm_root, ['task', 'activate', 'gamma', '1', '--json']
  )
  assert code == 0 and json.loads(out)['status'] == 'active'

  code, out = _create_task(
    runner, shm_root, 'gamma', title='T3', stage='s1', kind=None
  )
  assert code == 0 and json.loads(out)['kind'] is None

  code, out = _invoke(
    runner,
    shm_root,
    ['task', 'activate', 'gamma', '3', '--kind', 'build', '--json'],
  )
  activated = json.loads(out)
  assert code == 0
  assert activated['status'] == 'active'
  assert activated['kind'] == 'build'


def test_cli_ref_add_help_and_upsert(shm_root: Path) -> None:
  runner = CliRunner()
  (shm_root / 'sys.md').write_text('sys\n', encoding='utf-8')
  assert (
    _create_chartered_project(
      runner,
      shm_root,
      'readproj',
      objective='Test ref',
      scope='S',
      non_goals='N',
      constraints='C',
      acceptance='A',
    )[0]
    == 0
  )

  code, out = _invoke(runner, shm_root, ['ref', 'add', '--help'])
  assert code == 0 and 'reference relationship' in out

  code, out = _invoke(
    runner,
    shm_root,
    [
      'ref',
      'add',
      'readproj',
      'sys.md',
      '--scope',
      'L1',
      '--description',
      'R1',
      '--required-reading',
    ],
  )
  assert (
    code == 0 and out == 'Ref sys.md [L1] (required_reading=True): ok\n'
  )

  code, out = _invoke(
    runner,
    shm_root,
    ['ref', 'add', 'readproj', 'sys.md', '--scope', 'L1', '--json'],
  )
  assert code == 0 and json.loads(out) == {
    'path': 'sys.md',
    'scope': 'L1',
    'description': 'R1',
    'required_reading': True,
    'missing': False,
    'levels': ['project'],
  }

  code, out = _invoke(
    runner, shm_root, ['ref', 'add', 'readproj', 'proj-missing.md']
  )
  assert (
    code == 0
    and out == 'Ref proj-missing.md (required_reading=False): missing\n'
  )

  code, out = _invoke(
    runner,
    shm_root,
    [
      'ref',
      'add',
      'readproj',
      'sys.md',
      '--scope',
      '',
      '--desc',
      'G1',
      '--required-reading',
      '--json',
    ],
  )
  assert code == 0 and json.loads(out) == {
    'path': 'sys.md',
    'scope': '',
    'description': 'G1',
    'required_reading': True,
    'missing': False,
    'levels': ['project'],
  }


def test_cli_ref_stage_and_task_listing(shm_root: Path) -> None:
  runner = CliRunner()
  _setup_ref_project(runner, shm_root)

  code, out = _invoke(
    runner, shm_root, ['ref', 'list', 'readproj', '--stage', 's1']
  )
  assert code == 0 and out == (
    'Path             Scope  Level    Required reading  '
    'Description  Status\n'
    '---------------  -----  -------  ----------------  '
    '-----------  -------\n'
    'sys.md           -      project  True              '
    '[L1] R1; G1  ok\n'
    'proj-missing.md  -      project  False             '
    '-            missing\n'
    'absent.md        L1-9   stage    False             '
    'Stage ref    missing\n'
  )

  code, out = _invoke(
    runner,
    shm_root,
    [
      'ref',
      'list',
      'readproj',
      '--stage',
      's1',
      '--no-required-reading',
      '--json',
    ],
  )
  assert code == 0 and json.loads(out) == [
    {
      'path': 'proj-missing.md',
      'scope': '',
      'description': '',
      'required_reading': False,
      'missing': True,
      'levels': ['project'],
    },
    {
      'path': 'absent.md',
      'scope': 'L1-9',
      'description': 'Stage ref',
      'required_reading': False,
      'missing': True,
      'levels': ['stage'],
    },
  ]

  code, out = _invoke(
    runner,
    shm_root,
    ['ref', 'list', 'readproj', '--task', '1', '--json'],
  )
  assert code == 0 and json.loads(out) == [
    {
      'path': 'sys.md',
      'scope': '',
      'description': '[L1] R1; G1',
      'required_reading': True,
      'missing': False,
      'levels': ['project'],
    },
    {
      'path': 'proj-missing.md',
      'scope': '',
      'description': '',
      'required_reading': False,
      'missing': True,
      'levels': ['project'],
    },
    {
      'path': 'absent.md',
      'scope': 'L1-9',
      'description': 'Stage ref',
      'required_reading': False,
      'missing': True,
      'levels': ['stage'],
    },
    {
      'path': '.tmp/notes.md',
      'scope': 'sec 2',
      'description': 'Task notes',
      'required_reading': True,
      'missing': False,
      'levels': ['task'],
    },
  ]

  code, out = _invoke(
    runner,
    shm_root,
    ['ref', 'list', 'readproj', '--task', '1', '--direct', '--json'],
  )
  assert code == 0 and json.loads(out) == [
    {
      'path': '.tmp/notes.md',
      'scope': 'sec 2',
      'description': 'Task notes',
      'required_reading': True,
      'missing': False,
      'levels': ['task'],
    }
  ]


def test_cli_ref_show_and_update_views(shm_root: Path) -> None:
  runner = CliRunner()
  _setup_ref_project(runner, shm_root)

  expected_project_refs = [
    {
      'path': 'sys.md',
      'scope': '',
      'description': '[L1] R1; G1',
      'required_reading': True,
      'missing': False,
      'levels': ['project'],
    },
    {
      'path': 'proj-missing.md',
      'scope': '',
      'description': '',
      'required_reading': False,
      'missing': True,
      'levels': ['project'],
    },
  ]

  code, out = _invoke(runner, shm_root, ['show', 'readproj', '--json'])
  assert code == 0 and json.loads(out)['refs'] == expected_project_refs

  code, out = _invoke(runner, shm_root, ['show', 'readproj'])
  assert code == 0 and out == (
    'Name: readproj\n'
    'Status: active\n'
    'Charter complete: True\n'
    'Objective: Test ref\n'
    'Scope: S\n'
    'Non-goals: N\n'
    'Constraints: C\n'
    'Acceptance: A\n'
    'Summary: -\n'
    'Next action: -\n'
    f'Created: {_FIXED_NOW}\n'
    f'Updated: {_FIXED_NOW}\n\n'
    'Required reading (1):\n'
    'Path    Scope  Level    Description  Status\n'
    '------  -----  -------  -----------  ------\n'
    'sys.md  -      project  [L1] R1; G1  ok\n\n'
    'References (1):\n'
    'Path             Scope  Level    Description  Status\n'
    '---------------  -----  -------  -----------  -------\n'
    'proj-missing.md  -      project  -            missing\n'
  )

  code, out = _invoke(
    runner,
    shm_root,
    ['update', 'readproj', '--summary', 'Updated', '--json'],
  )
  assert code == 0
  upd_j = json.loads(out)
  assert upd_j['summary'] == 'Updated'
  assert upd_j['refs'] == expected_project_refs

  code, out = _invoke(
    runner,
    shm_root,
    ['update', 'readproj', '--next-action', 'Next step'],
  )
  assert code == 0 and out == (
    'Name: readproj\n'
    'Status: active\n'
    'Charter complete: True\n'
    'Objective: Test ref\n'
    'Scope: S\n'
    'Non-goals: N\n'
    'Constraints: C\n'
    'Acceptance: A\n'
    'Summary: Updated\n'
    'Next action: Next step\n'
    f'Created: {_FIXED_NOW}\n'
    f'Updated: {_FIXED_NOW}\n\n'
    'Required reading (1):\n'
    'Path    Scope  Level    Description  Status\n'
    '------  -----  -------  -----------  ------\n'
    'sys.md  -      project  [L1] R1; G1  ok\n\n'
    'References (1):\n'
    'Path             Scope  Level    Description  Status\n'
    '---------------  -----  -------  -----------  -------\n'
    'proj-missing.md  -      project  -            missing\n'
  )


def test_cli_ref_task_show_and_handoff_views(shm_root: Path) -> None:
  runner = CliRunner()
  _setup_ref_project(runner, shm_root)
  assert (
    _invoke(
      runner,
      shm_root,
      [
        'update',
        'readproj',
        '--summary',
        'Updated',
        '--next-action',
        'Next step',
      ],
    )[0]
    == 0
  )

  expected_refs = [
    {
      'path': 'sys.md',
      'scope': '',
      'description': '[L1] R1; G1',
      'required_reading': True,
      'missing': False,
      'levels': ['project'],
    },
    {
      'path': 'proj-missing.md',
      'scope': '',
      'description': '',
      'required_reading': False,
      'missing': True,
      'levels': ['project'],
    },
    {
      'path': 'absent.md',
      'scope': 'L1-9',
      'description': 'Stage ref',
      'required_reading': False,
      'missing': True,
      'levels': ['stage'],
    },
    {
      'path': '.tmp/notes.md',
      'scope': 'sec 2',
      'description': 'Task notes',
      'required_reading': True,
      'missing': False,
      'levels': ['task'],
    },
  ]

  code, out = _invoke(
    runner, shm_root, ['task', 'show', 'readproj', '1', '--json']
  )
  assert code == 0 and json.loads(out)['refs'] == expected_refs

  code, out = _invoke(runner, shm_root, ['task', 'show', 'readproj', '1'])
  assert code == 0 and out == (
    'ID: 1\n'
    'Status: active\n'
    'Kind: build\n'
    'Priority: 0\n'
    'Stage: 1\n'
    'Goal: -\n'
    'Deps: -\n'
    'Tags: -\n'
    'Title: T1\n'
    'Purpose: P\n'
    'Scope: S\n'
    'Exclusions: E\n'
    'Result: R\n'
    'Completion evidence: CE\n'
    f'Started: {_FIXED_NOW}\n'
    'Completed: -\n\n'
    'Required reading (2):\n'
    'Path           Scope  Level    Description  Status\n'
    '-------------  -----  -------  -----------  ------\n'
    'sys.md         -      project  [L1] R1; G1  ok\n'
    '.tmp/notes.md  sec 2  task     Task notes   ok\n\n'
    'References (2):\n'
    'Path             Scope  Level    Description  Status\n'
    '---------------  -----  -------  -----------  -------\n'
    'proj-missing.md  -      project  -            missing\n'
    'absent.md        L1-9   stage    Stage ref    missing\n\n'
    'Logs (1):\n'
    'ID  Occurred    Kind     Message\n'
    '--  ----------  -------  --------------\n'
    f'1   {_FIXED_NOW}  started  Task activated\n\n'
    'Blockers (0):\n'
    'ID  Status  Goal  Stage  Task  Description  Required  Resolution\n'
    '--  ------  ----  -----  ----  -----------  --------  ----------\n\n'
    'Decisions (0):\n'
    'ID  Decided  Goal  Stage  Task  Summary\n'
    '--  -------  ----  -----  ----  -------\n\n'
    'Evidence (0):\n'
    'ID  Captured  Goal  Stage  Task  Claim  Source  Result\n'
    '--  --------  ----  -----  ----  -----  ------  ------\n'
  )

  code, out = _invoke(runner, shm_root, ['handoff', 'readproj', '--json'])
  assert code == 0 and json.loads(out)['refs'] == expected_refs

  code, out = _invoke(runner, shm_root, ['handoff', 'readproj'])
  assert code == 0 and out == (
    'Project: readproj\n'
    'Status: active\n'
    'Charter complete: True\n'
    'Objective: Test ref\n'
    'Summary: Updated\n'
    'Next action: Next step\n'
    'Focus: task 1\n\n'
    'Active task:\n'
    'ID: 1\n'
    'Kind: build\n'
    'Stage: 1 (s1)\n'
    'Stage strategy: S\n'
    'Goal: -\n'
    'Deps: -\n'
    'Title: T1\n'
    'Purpose: P\n'
    'Scope: S\n'
    'Exclusions: E\n'
    'Result: R\n'
    'Completion evidence: CE\n\n'
    'Required reading (2):\n'
    'Path           Scope  Level    Description  Status\n'
    '-------------  -----  -------  -----------  ------\n'
    'sys.md         -      project  [L1] R1; G1  ok\n'
    '.tmp/notes.md  sec 2  task     Task notes   ok\n\n'
    'References (2):\n'
    'Path             Scope  Level    Description  Status\n'
    '---------------  -----  -------  -----------  -------\n'
    'proj-missing.md  -      project  -            missing\n'
    'absent.md        L1-9   stage    Stage ref    missing\n\n'
    'Task logs (1 of 1):\n'
    'ID  Occurred    Kind     Message\n'
    '--  ----------  -------  --------------\n'
    f'1   {_FIXED_NOW}  started  Task activated\n'
  )


def test_cli_ref_remove_conflict_and_archive_dir_omission(
  shm_root: Path,
) -> None:
  runner = CliRunner()
  _setup_ref_project(runner, shm_root)

  code, out = _invoke(
    runner,
    shm_root,
    [
      'ref',
      'remove',
      'readproj',
      'absent.md',
      '--scope',
      'L1-9',
      '--stage',
      's1',
      '--json',
    ],
  )
  assert code == 0 and json.loads(out) == {
    'removed': 'absent.md',
    'scope': 'L1-9',
  }

  code, out = _invoke(
    runner,
    shm_root,
    [
      'ref',
      'remove',
      'readproj',
      '.tmp/notes.md',
      '--scope',
      'sec 2',
      '--task',
      '1',
    ],
  )
  assert code == 0 and out == 'Removed ref: .tmp/notes.md [sec 2]\n'

  code, out = _invoke(
    runner,
    shm_root,
    ['ref', 'remove', 'readproj', 'proj-missing.md'],
  )
  assert code == 0 and out == 'Removed ref: proj-missing.md\n'

  code, out = _invoke(
    runner,
    shm_root,
    ['ref', 'add', 'readproj', 'x.md', '--stage', 's1', '--task', '1'],
  )
  assert (
    code != 0 and out == 'Error: Cannot combine stage and task ref scope\n'
  )

  arch_dir = shm_root / '.tmp' / 'archive'
  code, out = _invoke(runner, shm_root, ['archive', 'readproj'])
  assert code == 0 and out == (
    f'Archived readproj: {arch_dir / f"readproj-{_FIXED_NOW}.sqlite3"} '
    f'(+ {arch_dir / f"readproj-{_FIXED_NOW}"})\n'
  )

  assert (
    _invoke(
      runner, shm_root, ['create', 'nodir', '--objective', 'Legacy']
    )[0]
    == 0
  )
  shutil.rmtree(shm_root / '.tmp' / 'nodir')
  code, out = _invoke(runner, shm_root, ['archive', 'nodir'])
  assert code == 0 and out == (
    f'Archived nodir: {arch_dir / f"nodir-{_FIXED_NOW}.sqlite3"}\n'
  )


def test_cli_lazy_create_and_single_open_list(
  shm_root: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
  runner = CliRunner()
  read_project_calls = 0
  orig_read_project = cli_mod.read_project

  def counting_read_project(
    conn: object, *, root: Path | None = None
  ) -> object:
    nonlocal read_project_calls
    read_project_calls += 1
    raise AssertionError('unexpected read_project call in text mode')

  monkeypatch.setattr(cli_mod, 'read_project', counting_read_project)
  code, out = _invoke(
    runner, shm_root, ['create', 'lazy', '--objective', 'Skip read']
  )
  assert code == 0 and out == (
    f'Created lazy: {shm_root / ".tmp" / "lazy.sqlite3"}\n'
  )
  assert read_project_calls == 0

  monkeypatch.setattr(cli_mod, 'read_project', orig_read_project)
  opened_paths: list[Path] = []
  orig_connect = db_mod._connect_file

  def counting_connect(path: Path, *, readonly: bool = False) -> object:
    opened_paths.append(path)
    return orig_connect(path, readonly=readonly)

  monkeypatch.setattr(db_mod, '_connect_file', counting_connect)
  code, out = _invoke(runner, shm_root, ['list', '--json'])
  assert code == 0 and [x['name'] for x in json.loads(out)] == ['lazy']
  assert opened_paths == [shm_root / '.tmp' / 'lazy.sqlite3']


def test_cli_create_replace_guards_and_output(shm_root: Path) -> None:
  runner = CliRunner()
  assert (
    _create_chartered_project(
      runner,
      shm_root,
      'guard',
      objective='Original',
      scope='S1',
      non_goals='N1',
      constraints='C1',
      acceptance='A1',
    )[0]
    == 0
  )

  code, out = _invoke(
    runner, shm_root, ['create', 'guard', '--objective', 'Overwrite']
  )
  assert code != 0 and '--replace' in out
  code, out = _invoke(runner, shm_root, ['show', 'guard', '--json'])
  assert code == 0 and json.loads(out)['objective'] == 'Original'

  arch_dir = shm_root / '.tmp' / 'archive'
  code, out = _invoke(
    runner,
    shm_root,
    [
      'create',
      'guard',
      '--objective',
      'V2',
      '--scope',
      'S2',
      '--non-goals',
      'N2',
      '--constraints',
      'C2',
      '--acceptance',
      'A2',
      '--replace',
    ],
  )
  assert code == 0 and out == (
    f'Created guard: {shm_root / ".tmp" / "guard.sqlite3"}\n'
    f'Archived previous guard: {arch_dir / f"guard-{_FIXED_NOW}.sqlite3"} '
    f'(+ {arch_dir / f"guard-{_FIXED_NOW}"})\n'
  )

  shutil.rmtree(shm_root / '.tmp' / 'guard')
  code, out = _invoke(
    runner,
    shm_root,
    [
      'create',
      'guard',
      '--objective',
      'V3',
      '--scope',
      'S3',
      '--non-goals',
      'N3',
      '--constraints',
      'C3',
      '--acceptance',
      'A3',
      '--replace',
      '--json',
    ],
  )
  assert code == 0
  assert json.loads(out) == {
    'name': 'guard',
    'status': 'active',
    'objective': 'V3',
    'scope': 'S3',
    'non_goals': 'N3',
    'constraints_text': 'C3',
    'acceptance': 'A3',
    'summary': '',
    'next_action': '',
    'charter_complete': True,
    'created_at': _FIXED_NOW,
    'updated_at': _FIXED_NOW,
    'refs': [],
    'archive_path': str(arch_dir / f'guard-{_FIXED_NOW}-1.sqlite3'),
    'archive_dir': None,
  }
  assert (arch_dir / f'guard-{_FIXED_NOW}-1.sqlite3').is_file()


def test_cli_goal_reopen_removed_and_displacement_feedback(
  shm_root: Path,
) -> None:
  runner = CliRunner()
  _setup_guard_project(runner, shm_root)

  code, out = _invoke(runner, shm_root, ['goal', 'reopen', 'guard', '1'])
  assert code != 0 and "No such command 'reopen'" in out

  code, out = _invoke(runner, shm_root, ['task', 'activate', 'guard', '2'])
  assert code == 0 and out == 'Task 2: active\nDeferred task: 1\n'

  code, out = _invoke(
    runner, shm_root, ['task', 'activate', 'guard', '1', '--json']
  )
  assert code == 0 and json.loads(out)['deferred_task_id'] == 2

  code, out = _invoke(
    runner,
    shm_root,
    ['goal', 'create', 'guard', '--text', 'G2', '--stage', 's1'],
  )
  assert code == 0 and out == (
    'Goal 2: active\n'
    'Deferred goal: 1\n'
    'Deferred task: 1\n'
    'Project plane only; sync the harness goal with '
    '0 proj goal text guard or 0 proj goal copy guard.\n'
  )


def test_cli_blocker_create_and_resolve_feedback(shm_root: Path) -> None:
  runner = CliRunner()
  _setup_guard_project(runner, shm_root)
  assert (
    _invoke(
      runner,
      shm_root,
      ['goal', 'create', 'guard', '--text', 'G2', '--stage', 's1'],
    )[0]
    == 0
  )

  code, out = _invoke(
    runner,
    shm_root,
    [
      'goal',
      'block',
      'guard',
      '2',
      '--description',
      'Need sign-off',
      '--required',
      'Approve',
    ],
  )
  assert code == 0 and out == 'Goal 2: blocked\nCreated blocker: 1\n'

  code, out = _invoke(
    runner,
    shm_root,
    [
      'task',
      'block',
      'guard',
      '2',
      '--description',
      'Need fixture',
      '--required',
      'Supply data',
      '--json',
    ],
  )
  assert code == 0 and json.loads(out)['blocker_id'] == 2

  code, out = _invoke(
    runner, shm_root, ['goal', 'activate', 'guard', '1', '--json']
  )
  assert code == 0 and 'deferred_goal_id' not in json.loads(out)

  code, out = _invoke(
    runner,
    shm_root,
    ['blocker', 'resolve', 'guard', '1', '--resolution', 'Approved'],
  )
  assert code == 0 and out == (
    'Blocker 1: resolved\n'
    'Reactivated goal: 2\n'
    'Deferred goal: 1\n'
    'Project plane only; sync the harness goal with '
    '0 proj goal text guard or 0 proj goal copy guard.\n'
  )

  code, out = _invoke(
    runner,
    shm_root,
    [
      'blocker',
      'resolve',
      'guard',
      '2',
      '--resolution',
      'Supplied',
      '--json',
    ],
  )
  assert code == 0 and json.loads(out)['unblocked_task_id'] == 2


def test_cli_stage_invalidation_recharter_and_task_reopen_feedback(
  shm_root: Path,
) -> None:
  runner = CliRunner()
  _setup_guard_project(runner, shm_root)
  assert (
    _invoke(
      runner,
      shm_root,
      ['goal', 'create', 'guard', '--text', 'G2', '--stage', 's1'],
    )[0]
    == 0
  )
  code, out = _invoke(runner, shm_root, ['goal', 'activate', 'guard', '1'])
  assert code == 0 and out == (
    'Goal 1: active\n'
    'Deferred goal: 2\n'
    'Project plane only; sync the harness goal with '
    '0 proj goal text guard or 0 proj goal copy guard.\n'
  )

  for tid in ('1', '2'):
    assert (
      _invoke(runner, shm_root, ['task', 'activate', 'guard', tid])[0] == 0
    )
    assert (
      _invoke(runner, shm_root, ['task', 'complete', 'guard', tid])[0] == 0
    )
  assert (
    _invoke(
      runner,
      shm_root,
      ['evidence', 'create', 'guard', '--claim', 'S1 ok', '--stage', 's1'],
    )[0]
    == 0
  )
  assert (
    _invoke(
      runner,
      shm_root,
      ['stage', 'achieve', 'guard', 's1', '--evidence', '1'],
    )[0]
    == 0
  )
  assert (
    _create_task(runner, shm_root, 'guard', title='T3', stage='s2')[0] == 0
  )
  assert (
    _invoke(runner, shm_root, ['task', 'activate', 'guard', '3'])[0] == 0
  )
  assert (
    _invoke(runner, shm_root, ['task', 'complete', 'guard', '3'])[0] == 0
  )
  assert (
    _invoke(
      runner,
      shm_root,
      ['evidence', 'create', 'guard', '--claim', 'S2 ok', '--stage', 's2'],
    )[0]
    == 0
  )
  assert (
    _invoke(
      runner,
      shm_root,
      ['stage', 'achieve', 'guard', 's2', '--evidence', '2'],
    )[0]
    == 0
  )

  code, out = _invoke(
    runner,
    shm_root,
    ['stage', 'update', 'guard', 's1', '--outcome', 'O1 v2'],
  )
  assert code == 0 and out == (
    'Stage 1 (s1): pending\nInvalidated stages: 1, 2\n'
  )

  assert (
    _invoke(
      runner,
      shm_root,
      ['stage', 'achieve', 'guard', 's1', '--evidence', '1'],
    )[0]
    == 0
  )
  assert (
    _invoke(
      runner,
      shm_root,
      ['stage', 'achieve', 'guard', 's2', '--evidence', '2'],
    )[0]
    == 0
  )
  for gid in ('1', '2'):
    assert (
      _invoke(runner, shm_root, ['goal', 'cancel', 'guard', gid])[0] == 0
    )

  code, out = _invoke(
    runner, shm_root, ['update', 'guard', '--summary', 'Ready', '--json']
  )
  assert code == 0 and 'invalidated_stages' not in json.loads(out)

  code, out = _invoke(
    runner, shm_root, ['update', 'guard', '--scope', 'S4']
  )
  assert code != 0 and '--re-charter' in out

  code, out = _invoke(
    runner,
    shm_root,
    ['update', 'guard', '--scope', 'S4', '--re-charter', '--json'],
  )
  assert code == 0 and json.loads(out)['invalidated_stages'] == [1, 2]

  assert (
    _invoke(
      runner,
      shm_root,
      ['stage', 'achieve', 'guard', 's1', '--evidence', '1'],
    )[0]
    == 0
  )
  code, out = _invoke(runner, shm_root, ['task', 'reopen', 'guard', '1'])
  assert code == 0 and out == 'Task 1: pending\nInvalidated stages: 1\n'


def test_cli_help_coverage() -> None:
  runner = CliRunner()
  seen = 0

  allowed_caps = frozenset(
    {'DAG', 'ID', 'JSON', 'OSC', 'POSIX', 'SQLite', 'Symbolize', 'Unix'}
  )

  def _is_sentence_case(text: str) -> bool:
    if not text[0].isupper():
      return False
    words = [w.strip('.,:;()[]') for w in text.split()[1:]]
    alpha_words = [w for w in words if w and w[0].isalpha()]
    non_allowed = [w for w in alpha_words if w not in allowed_caps]
    return not (non_allowed and all(w[0].isupper() for w in non_allowed))

  def _walk(cmd: click.Command, path: tuple[str, ...]) -> None:
    nonlocal seen
    seen += 1
    assert cmd.help and cmd.help.strip(), f'Missing help for {path}'
    assert _is_sentence_case(cmd.help), (
      f'Not sentence case for {path}: {cmd.help}'
    )
    for param in cmd.params:
      if isinstance(param, click.Option) and param.name != 'help':
        assert param.help and param.help.strip(), (
          f'Missing option help for {path} {param.opts}'
        )
        assert _is_sentence_case(param.help), (
          f'Not sentence case for {path} {param.opts}: {param.help}'
        )
    res = runner.invoke(project_group, [*path, '--help'])
    assert res.exit_code == 0, f'--help failed for {path}: {res.output}'
    if isinstance(cmd, click.Group):
      for sub_name, sub_cmd in cmd.commands.items():
        _walk(sub_cmd, (*path, sub_name))

  _walk(project_group, ())
  assert seen >= 50


def test_cli_readiness_and_unknown_kind_errors(shm_root: Path) -> None:
  runner = CliRunner()
  assert (
    _invoke(runner, shm_root, ['create', 'chk', '--objective', 'O'])[0]
    == 0
  )
  assert (
    _invoke(
      runner,
      shm_root,
      ['stage', 'create', 'chk', 's1', '--outcome', 'Out'],
    )[0]
    == 0
  )
  assert (
    _invoke(
      runner,
      shm_root,
      ['task', 'create', 'chk', '--title', 'T1', '--stage', 's1'],
    )[0]
    == 0
  )

  code, out = _invoke(runner, shm_root, ['task', 'activate', 'chk', '1'])
  assert code != 0
  assert out == (
    'Error: Task 1 is not ready for activation:\n'
    '- Project charter must be complete\n'
    '- Task kind is required before activation\n'
    '- Task purpose must be substantive\n'
    '- Task scope must be substantive\n'
    '- Task exclusions must be substantive\n'
    '- Task result must be substantive\n'
    '- Task completion evidence must be substantive\n'
  )

  for sub in ('list', 'ready'):
    code, out = _invoke(
      runner, shm_root, ['task', sub, 'chk', '--kind', 'bogus']
    )
    assert code != 0 and out == "Error: Unknown task kind: 'bogus'\n"


def test_cli_create_replace_json_readback_error_reports_archive(
  shm_root: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
  runner = CliRunner()
  assert (
    _invoke(runner, shm_root, ['create', 'rep', '--objective', 'Old'])[0]
    == 0
  )

  def fail_read(conn: object, *, root: Path | None = None) -> object:
    raise OSError('readback failed')

  monkeypatch.setattr(cli_mod, 'read_project', fail_read)
  code, out = _invoke(
    runner,
    shm_root,
    ['create', 'rep', '--objective', 'New', '--replace', '--json'],
  )
  arch = shm_root / '.tmp' / 'archive'
  assert code != 0 and out == (
    f'Error: Created rep at {shm_root / ".tmp" / "rep.sqlite3"} '
    f'(archived previous project at {arch / f"rep-{_FIXED_NOW}.sqlite3"} '
    f'and {arch / f"rep-{_FIXED_NOW}"}), '
    'but failed to read it back: readback failed\n'
  )


def test_cli_goal_copy_guards_stdout_oserror(
  shm_root: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
  runner = CliRunner()
  assert (
    _create_chartered_project(runner, shm_root, 'cpy', objective='O')[0]
    == 0
  )
  assert (
    _create_stage(runner, shm_root, 'cpy', 's1', outcome='Out')[0] == 0
  )
  assert (
    _invoke(
      runner,
      shm_root,
      ['goal', 'create', 'cpy', '--text', 'Goal text', '--stage', 's1'],
    )[0]
    == 0
  )

  orig_write = cli_mod.sys.stdout.write

  def fail_write(data: str) -> int:
    if data.startswith('\x1b]52;'):
      raise BrokenPipeError('broken pipe')
    return orig_write(data)

  monkeypatch.setattr(cli_mod.sys.stdout, 'write', fail_write)
  with pytest.raises(click.ClickException, match=r'^broken pipe$'):
    project_group.main(
      ['--root', str(shm_root), 'goal', 'copy', 'cpy'],
      standalone_mode=False,
    )
