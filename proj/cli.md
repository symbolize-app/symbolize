# Command reference

This document specifies the `0 proj` CLI syntax, options, defaults, text and `--json` output contracts, side-effect reporting, and argument parsing rules. For the domain semantics behind these commands, see [workflow](workflow.md). For file reference curation and union resolution, see [project references](refs.md). For storage layout and error conversion internals, see [storage and architecture](storage.md).

## Command surface

Project-specific commands name their project. The `proj` group also accepts `--root PATH` (defaulting to Click `ctx.obj` when it is a `Path`, otherwise the repository root; when invoked through `0`, relative `--root` paths resolve against the repository root because `0` enters the repository root before argument parsing). Every command accepts `--json` except `goal text` and `goal copy`.

```text
0 proj [--root PATH] create NAME --objective TEXT [OPTIONS] [--replace]
0 proj [--root PATH] list
0 proj [--root PATH] show NAME
0 proj [--root PATH] handoff NAME
0 proj [--root PATH] update NAME [OPTIONS] [--re-charter]
0 proj [--root PATH] archive NAME

0 proj goal list NAME
0 proj goal create NAME --text TEXT --stage STAGE [--stage STAGE...]
0 proj goal activate NAME GOAL
0 proj goal show NAME [GOAL]
0 proj goal text NAME [GOAL]
0 proj goal copy NAME [GOAL]
0 proj goal achieve NAME [GOAL]
0 proj goal block NAME [GOAL] --description TEXT --required TEXT [--impact TEXT] [--attempts TEXT]
0 proj goal cancel NAME [GOAL] [--reason TEXT]

0 proj kind list NAME
0 proj kind create NAME KIND --summary TEXT [--requires-strategy/--no-requires-strategy]
0 proj kind update NAME KIND [--summary TEXT] [--requires-strategy/--no-requires-strategy]

0 proj stage list NAME
0 proj stage create NAME STAGE_NAME --outcome TEXT [OPTIONS]
0 proj stage update NAME STAGE [OPTIONS]
0 proj stage achieve NAME STAGE --evidence EVIDENCE
0 proj stage add-dependency NAME STAGE DEPENDENCY
0 proj stage remove-dependency NAME STAGE DEPENDENCY

0 proj task list NAME [--stage STAGE] [--status STATUS] [--goal GOAL] [--kind KIND] [--tag TAG]
0 proj task ready NAME [--stage STAGE] [--goal GOAL] [--kind KIND] [--tag TAG]
0 proj task create NAME --title TEXT [OPTIONS]
0 proj task show NAME TASK
0 proj task list-logs NAME TASK [--limit LIMIT] [--since UNIX_TIMESTAMP]
0 proj task activate NAME TASK [--kind KIND]
0 proj task add-log NAME TASK MESSAGE [--kind TEXT]
0 proj task update NAME TASK [OPTIONS]
0 proj task complete NAME TASK
0 proj task block NAME TASK --description TEXT --required TEXT [--impact TEXT] [--attempts TEXT]
0 proj task reopen NAME TASK
0 proj task cancel NAME TASK
0 proj task add-tag NAME TASK TAGS...
0 proj task remove-tag NAME TASK TAGS...
0 proj task add-dependency NAME TASK DEPENDENCY
0 proj task remove-dependency NAME TASK DEPENDENCY

0 proj decision create NAME --summary TEXT [OPTIONS]
0 proj decision list NAME [--limit LIMIT] [--stage STAGE] [--task TASK] [--goal GOAL] [--no-task]
0 proj blocker create NAME --description TEXT --required TEXT [OPTIONS]
0 proj blocker list NAME [--status open|resolved|withdrawn|all]
0 proj blocker resolve NAME BLOCKER --resolution TEXT
0 proj evidence create NAME --claim TEXT [OPTIONS]
0 proj evidence list NAME [--limit LIMIT] [--stage STAGE] [--task TASK] [--goal GOAL] [--no-task]
0 proj ref list NAME [--stage STAGE | --task TASK] [--direct] [--required-reading/--no-required-reading]
0 proj ref add NAME PATH [--scope TEXT] [--description TEXT] [--required-reading/--no-required-reading] [--stage STAGE | --task TASK]
0 proj ref remove NAME PATH [--scope TEXT] [--stage STAGE | --task TASK]
```

### Command options and defaults

The table below lists all optional flags, repeatable options, aliases, and non-empty defaults for commands with extended option sets:

| Command                                              | Options and defaults                                                                                                                                                                                                                                                                                          |
| ---------------------------------------------------- | ------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| `create`                                             | `--objective TEXT` (required), `--scope TEXT` (`''`), `--non-goals TEXT` (`''`), `--constraints TEXT` (`''`), `--acceptance TEXT` (`''`), `--summary TEXT` (`''`), `--next-action TEXT` (`''`), `--replace`                                                                                                   |
| `update`                                             | `--objective TEXT`, `--scope TEXT`, `--non-goals TEXT`, `--constraints TEXT`, `--acceptance TEXT`, `--summary TEXT`, `--next-action TEXT` (all unset by default), `--re-charter`                                                                                                                              |
| `goal show`/`text`/`copy`/`achieve`/`block`/`cancel` | Optional positional `GOAL` defaults to `active`.                                                                                                                                                                                                                                                              |
| `goal block`                                         | `--description TEXT` (required), `--required TEXT` (required), `--impact TEXT` (`''`), `--attempts TEXT` (`''`)                                                                                                                                                                                               |
| `goal cancel`                                        | `--reason TEXT` (`''`)                                                                                                                                                                                                                                                                                        |
| `kind create`                                        | `--summary TEXT` (required), `--requires-strategy/--no-requires-strategy` (default `True`)                                                                                                                                                                                                                    |
| `kind update`                                        | `--summary TEXT`, `--requires-strategy/--no-requires-strategy` (both unset by default)                                                                                                                                                                                                                        |
| `stage create`                                       | `--outcome TEXT` (required), `--strategy TEXT` (`''`), `--purpose TEXT` (`''`), `--entry-conditions TEXT` (`''`), `--exit-evidence TEXT` (`''`), `--position INT`, `--depends-on STAGE` (repeatable)                                                                                                          |
| `stage update`                                       | `--stage-name TEXT`, `--outcome TEXT`, `--strategy TEXT`, `--purpose TEXT`, `--entry-conditions TEXT`, `--exit-evidence TEXT`, `--position INT` (all unset by default)                                                                                                                                        |
| `stage achieve`                                      | `--evidence INT` (required stage-linked evidence ID)                                                                                                                                                                                                                                                          |
| `task list`                                          | `--stage STAGE`, `--status pending\|active\|blocked\|completed\|cancelled`, `--goal GOAL`, `--kind KIND`, `--tag TAG`                                                                                                                                                                                         |
| `task ready`                                         | `--stage STAGE`, `--goal GOAL`, `--kind KIND`, `--tag TAG`                                                                                                                                                                                                                                                    |
| `task create`                                        | `--title TEXT` (required), `--stage STAGE`, `--goal GOAL`, `--kind KIND`, `--purpose TEXT` (`''`), `--scope TEXT` (`''`), `--exclusions TEXT` (`''`), `--result TEXT` (`''`), `--completion-evidence TEXT` (`''`), `--priority INT` (default `0`), `--depends-on INT` (repeatable), `--tag TEXT` (repeatable) |
| `task update`                                        | `--title TEXT`, `--stage STAGE`, `--goal GOAL`, `--no-goal`, `--kind KIND`, `--purpose TEXT`, `--scope TEXT`, `--exclusions TEXT`, `--result TEXT`, `--completion-evidence TEXT`, `--priority INT` (all unset by default)                                                                                     |
| `task list-logs`                                     | `--limit INT` (default `20`), `--since INT` (Unix timestamp)                                                                                                                                                                                                                                                  |
| `task activate`                                      | `--kind KIND` (binds task kind atomically before activation)                                                                                                                                                                                                                                                  |
| `task add-log`                                       | `--kind TEXT` (default `'note'`)                                                                                                                                                                                                                                                                              |
| `task block`                                         | `--description TEXT` (required), `--required TEXT` (required), `--impact TEXT` (`''`), `--attempts TEXT` (`''`)                                                                                                                                                                                               |
| `decision create`                                    | `--summary TEXT` (required), `--rationale TEXT` (`''`), `--alternatives TEXT` (`''`), `--consequences TEXT` (`''`), `--task INT`, `--stage STAGE`, `--goal GOAL`                                                                                                                                              |
| `decision list`                                      | `--limit INT` (default `20`), `--stage STAGE`, `--task INT`, `--goal GOAL`, `--no-task`                                                                                                                                                                                                                       |
| `blocker create`                                     | `--description TEXT` (required), `--required TEXT` (required), `--task INT`, `--goal GOAL`, `--stage STAGE`, `--impact TEXT` (`''`), `--attempts TEXT` (`''`)                                                                                                                                                 |
| `blocker list`                                       | `--status open\|resolved\|withdrawn\|all` (default `open`)                                                                                                                                                                                                                                                    |
| `blocker resolve`                                    | `--resolution TEXT` (required)                                                                                                                                                                                                                                                                                |
| `evidence create`                                    | `--claim TEXT` (required), `--source TEXT` (`''`), `--result TEXT` (`''`), `--task INT`, `--stage STAGE`, `--goal GOAL`                                                                                                                                                                                       |
| `evidence list`                                      | `--limit INT` (default `20`), `--stage STAGE`, `--task INT`, `--goal GOAL`, `--no-task`                                                                                                                                                                                                                       |
| `ref list`                                           | `--stage STAGE` or `--task INT`, `--direct`, `--required-reading/--no-required-reading` (default unset)                                                                                                                                                                                                       |
| `ref add`                                            | `--scope TEXT` (`''`), `--description TEXT` (alias `--desc`, unset by default), `--required-reading/--no-required-reading` (unset by default), `--stage STAGE` or `--task INT`                                                                                                                                |
| `ref remove`                                         | `--scope TEXT` (`''`), `--stage STAGE` or `--task INT`                                                                                                                                                                                                                                                        |

## Read output and JSON

In text mode, collection commands (`list`, `goal list`, `kind list`, `stage list`, `task list`, `task ready`, `task list-logs`, `decision list`, `blocker list`, `evidence list`, and `ref list`) render tables aligned by terminal display width (`wcwidth.wcswidth`) without trailing padding on the final column. Tables always emit a header row and a `-` separator row.

Specific columns to expect:

- `stage list` includes `Deps` and `Strategy`.
- `task list` and `task ready` include `Kind` and `Deps`.
- `ref list` renders `Path`, `Scope`, `Level` (comma-joined owning levels: `project`, `stage`, `task`), `Required reading`, `Description`, and `Status` (`ok`, `missing`, or `unchecked`).

Cell formatting (`escape_cell` in `proj/fmt.py`) converts values deterministically:

- `None` and `''` render as `-`.
- The literal string `'-'` renders as `"-"`.
- Booleans and integers render with `str(value)`.
- Sequences (`list` and `tuple`) join formatted elements with `', '`, and an empty sequence renders as `-`.
- Other strings use JSON escaping (`ensure_ascii=False`) without outer quotation marks.

Detail and mutation commands format key-value pairs and reference tables consistently:

- `show` and `update` render labelled `key: value` fields and append non-empty `Required reading (n):` and `References (n):` tables without the `Required reading` column. In `--json`, both always emit `"refs"`.
- `goal show` renders labelled `key: value` fields alongside related `Tasks`, `Blockers`, `Decisions`, and `Evidence` tables.
- `task show` renders labelled `key: value` fields (including `Kind` and `Deps`) and always renders both `Required reading (n):` and `References (n):` tables with the task's resolved ref union, followed by `Logs`, `Blockers`, `Decisions`, and `Evidence`.
- `ref add` prints `Ref <path>[ [<scope>]] (required_reading=<bool>): ok|missing` in text mode, or a `RefView` object in `--json`.
- `ref remove` prints `Removed ref: <path>[ [<scope>]]` in text mode, or `{"removed": <path>, "scope": <scope>}` in `--json`.
- `archive` prints `Archived <name>: <dest>` (or `Archived <name>: <dest> (+ <dir_dest>)` when `.tmp/<name>/` existed). In `--json`, `archive` always emits `"name"`, `"archive_path"`, and `"archive_dir"` (with `null` when no working directory existed).

`goal text` writes exact goal text via `click.echo`. `goal copy` writes `\x1b]52;c;<base64>\x07` directly to `sys.stdout` without a trailing newline.

`task list-logs`, `decision list`, and `evidence list` default to `--limit 20` (`LIMIT >= 1`). In `--json`, they always emit `{"items": [...], "has_more": <bool>}`. When more rows exist (`has_more: true`), text mode appends a `--limit` notice. `blocker list` defaults to `open` and prints `Blockers (status=<filter>):`.

### Side-effect reporting

Write commands report cross-entity side effects in text lines and additive `--json` keys when those effects occur:

| Command(s)                                                                                    | Text line                                                                                      | Additive `--json` key(s)                                                                   |
| --------------------------------------------------------------------------------------------- | ---------------------------------------------------------------------------------------------- | ------------------------------------------------------------------------------------------ |
| `create --replace`                                                                            | `Archived previous <name>: <archive_path>[ (+ <archive_dir>)]`                                 | `"archive_path"`, `"archive_dir"` (`null` when absent)                                     |
| `update`, `stage update`, `stage add-dependency`, `task create`, `task update`, `task reopen` | `Invalidated stages: <ids>`                                                                    | `"invalidated_stages"`                                                                     |
| `task activate`                                                                               | `Deferred task: <id>`                                                                          | `"deferred_task_id"`                                                                       |
| `goal create`, `goal activate`                                                                | `Deferred goal: <id>`, `Deferred task: <id>`                                                   | `"deferred_goal_id"`, `"deferred_task_id"`                                                 |
| `blocker resolve`                                                                             | `Unblocked task: <id>`, `Reactivated goal: <id>`, `Deferred goal: <id>`, `Deferred task: <id>` | `"unblocked_task_id"`, `"reactivated_goal_id"`, `"deferred_goal_id"`, `"deferred_task_id"` |
| `task block`, `goal block`                                                                    | `Created blocker: <id>`                                                                        | `"blocker_id"`                                                                             |
| `goal create`, `goal activate`, `blocker resolve` (when a goal reactivates)                   | Project-plane-only reminder naming `0 proj goal text` and `0 proj goal copy`                   | None (text only)                                                                           |

### Handoff output

`handoff` prints a compact state summary derived from current project records:

- Top-level key-value block: `Project`, `Status`, `Charter complete`, `Objective`, `Summary`, `Next action`, and `Focus`.
- `Active goal:` (when present): `ID`, `Stages`, and `Text`.
- `Active task:` (when present): `ID`, `Kind`, `Stage`, `Stage strategy` (when the active stage is present), `Goal`, `Deps`, `Title`, `Purpose`, `Scope`, `Exclusions`, `Result`, and `Completion evidence`.
- `Required reading (n):` and `References (n):` tables (omitted when empty), including the `Level` column and omitting the `Required reading` column. When focus is a task, these tables show the task's resolved ref union; otherwise they show project refs. In text output, both `scope` and `description` are truncated at `HANDOFF_TEXT_LIMIT` (`1,000` characters).
- `Open blockers (n):`, `Blocked tasks (n):` (including `Kind`), and `Blocked goals (n):` tables (omitted when empty).
- Focus-scoped `Decisions (n of total):`, `Evidence (n of total):`, and `Task logs (n of total):` tables (omitted when empty).

Focus follows this precedence order: `active` task, then newest `blocked` task (`updated_at DESC, id DESC`), then `active` goal, then newest `blocked` goal (`updated_at DESC, id DESC`), then none. When focus is a goal, decisions and evidence are filtered to `goal_id = <focus.id> AND task_id IS NULL` and task logs are omitted.

In `--json`, `handoff` emits `"focus_kind"` and `"focus_id"` (each `null` when unfocused) and emits untruncated strings. Focus-scoped decisions, evidence, and task logs are capped at `5` rows (`HANDOFF_LIMIT`) in both text and `--json` output. In text mode, `task_logs` are reversed into chronological order, and prose strings exceeding `1,000` characters (`HANDOFF_TEXT_LIMIT`) are shortened with `…`.

## Argument parsing

CLI boundaries validate identifiers, references, and mutually exclusive options before mutating database rows (write commands open the project in write mode first, ensuring `.tmp/<name>/` directories exist per [storage and architecture](storage.md#working-directories-and-archive-lifecycle)). On error, `proj/cli.py`'s `_guard` converts `ProjectError`, `OSError`, and `sqlite3.Error` into `click.ClickException` (see [storage and architecture: Python module boundaries](storage.md#python-module-boundaries)).

- **Task kind names** (`parse_kind_name`) enforce the slug rules in [workflow: task kinds](workflow.md#task-kinds).
- **Stage references** (`parse_stage_ref`) parse non-empty all-ASCII-digit tokens into positive integer stage IDs (rejecting `0`) and any other non-empty text into stage names. Stage creation and update reject stage names consisting solely of ASCII digits.
- **Goal references** (`parse_goal_ref`) accept `active` or positive integer IDs.
- **Ref paths, scope, and description** (`parse_ref_path`, `parse_ref_scope`, `parse_ref_description`) enforce the validation rules in [project references: validation, two-pass union, and missing files](refs.md#validation-two-pass-union-and-missing-files).
- **Mutually exclusive flags:** `task update --no-goal` clears a task's goal and cannot be combined with `--goal`. `decision list` and `evidence list` reject combining `--no-task` with `--task`. `ref list`, `ref add`, and `ref remove` reject combining `--stage` with `--task`.
- **Empty and unknown filters:** `task list` and `task ready` return no rows when `--kind` or `--tag` is blank whitespace. Unknown non-empty `--kind` values raise `ProjectError`.
