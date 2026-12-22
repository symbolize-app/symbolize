# Storage and architecture

This document specifies the `.tmp/` filesystem lifecycle, SQLite schema version `1` and its 14 `STRICT` tables, and the Python module boundaries across `proj/`. For domain semantics, see [workflow](workflow.md). For file reference curation and union resolution, see [project references](refs.md). For CLI syntax and output formatting, see the [command reference](cli.md).

## Operational project plane

Each project owns a SQLite database and a paired working directory:

```text
.tmp/<project-name>.sqlite3
.tmp/<project-name>/
```

Project databases and working directories persist across sessions while remaining outside published history. A project name must be one printable path component of at most 200 characters. It cannot contain `/`, `\`, or NUL, cannot equal `.`, `..`, or `archive`, and cannot end with `.sqlite3`.

### Working directories and archive lifecycle

`create_project_db` ensures `.tmp/<name>/` exists as a real directory (`_ensure_real_dir`). Write-mode `open_project` runs `ensure_project_dirs` (both before and after `yield`) to ensure `.tmp/<name>/` and `.tmp/<name>/stage-<id>/` (keyed by numeric `stage.id`) exist as real directories. Both fail closed if any target path is a symlink or non-directory file. `readonly=True` opens perform no directory writes.

`0 proj create <name>` fails closed when `.tmp/<name>.sqlite3` already exists unless `--replace` is passed. With `--replace`, `create_project_db` builds the replacement database in a temporary file under `.tmp/` before touching the existing project. It then archives the previous project via `archive_project_db`, ensures `.tmp/<name>/` exists, and atomically installs the temporary database over `.tmp/<name>.sqlite3`. If directory archiving or installation fails, it rolls back the moved database (and archived directory, when applicable) and reports any partial state if rollback itself fails.

`archive_project_db` (called by `0 proj archive <name>` and `--replace`) rejects symlinked `.tmp/<name>.sqlite3` paths (matching `create_project_db` and `open_project`), requires `.tmp/<name>.sqlite3` to be a regular file, and—when `.tmp/<name>/` exists—verifies that path is a real directory before creating `.tmp/archive/` or moving any files. It then picks one collision-free `<name>-<ts>` stem in `.tmp/archive/` (appending `-1`, `-2`, ... while either `<stem>.sqlite3` or `<stem>` exists), moves `.tmp/<name>.sqlite3` to `.tmp/archive/<name>-<ts>.sqlite3`, and, when `.tmp/<name>/` exists, moves it to `.tmp/archive/<name>-<ts>/`.

### Database discovery and schema contract

The `.tmp/` directory also holds shared non-project artifacts, such as external Git clones or scratch files, outside `.tmp/<name>/`.

`open_project_dbs` iterates sorted regular non-symlink `.tmp/*.sqlite3` files in read-only mode (`?mode=ro`), skipping non-regular entries including symlinks, and checks `sqlite_master` for a `project` table:

- Readable SQLite files without a `project` table are skipped.
- Unreadable or non-SQLite `.sqlite3` files fail immediately, naming the path.
- Matching project files must pass `parse_project_name(p.stem)`, `user_version == 1`, and `project.name == p.stem`.

`create` and `archive` also probe `.tmp/<name>.sqlite3` read-only for a `project` table. Both refuse to overwrite or archive readable non-project SQLite files and fail on unreadable or non-SQLite files.

Substantive text is defined once by `is_substantive(text)`: `bool(text.strip())`.

The database uses SQLite schema version `1` (`PRAGMA user_version = 1`), `PRAGMA foreign_keys = ON`, `STRICT` tables, and five partial unique indexes: `idx_goal_active`, `idx_task_active`, `idx_ref_project`, `idx_ref_stage`, and `idx_ref_task`. It has zero migrations, zero triggers, and zero open-time DDL or integrity scans. Opening a named project verifies that `.tmp/<name>.sqlite3` exists, contains a `project` table, has `user_version == 1`, and has `project.name == name`.

## Database tables

The schema defines 14 `STRICT` tables:

| Table              | Purpose and key constraints                                                                                                                                                                                                                                                                                                                                                            |
| ------------------ | -------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| `project`          | Single row (`id = 1`) storing `name`, charter fields (`objective`, `scope`, `non_goals`, `constraints_text`, `acceptance`), `summary`, `next_action`, `created_at`, and `updated_at`.                                                                                                                                                                                                  |
| `stage`            | Stores stage contracts, strategy, and metadata (`name` with `UNIQUE`, `outcome`, `strategy`, `purpose`, `entry_conditions`, `exit_evidence`, `position`), achievement columns (`achievement_evidence_id`, `achieved_at`), `created_at`, and `updated_at`. Enforces paired nullness with `CHECK ((achievement_evidence_id IS NULL) = (achieved_at IS NULL))`.                           |
| `stage_dependency` | Stores the acyclic stage graph (`stage_id`, `dependency_id`) with `CHECK (stage_id != dependency_id)`.                                                                                                                                                                                                                                                                                 |
| `goal`             | Stores exact goal `text` (`CHECK (length(text) <= 4000 AND instr(text, char(0)) = 0)`), `status` (`active`, `pending`, `blocked`, `achieved`, `cancelled`), `status_reason`, and timestamps. Partial unique index `idx_goal_active` allows at most one `active` goal.                                                                                                                  |
| `goal_stage`       | Records the stages associated with each goal (`goal_id`, `stage_id`).                                                                                                                                                                                                                                                                                                                  |
| `task_kind`        | Stores allowed task kinds (`name`, `summary`, `requires_strategy` with `CHECK (requires_strategy IN (0, 1))`). Seeded with `DEFAULT_TASK_KINDS`.                                                                                                                                                                                                                                       |
| `task`             | Stores bounded work fields (`title`, `purpose`, `scope`, `exclusions`, `result`, `completion_evidence`), `goal_id`, `stage_id`, `kind` (`REFERENCES task_kind(name) ON UPDATE RESTRICT ON DELETE RESTRICT`), `status` (`pending`, `active`, `blocked`, `completed`, `cancelled`), `priority`, and timestamps. Partial unique index `idx_task_active` allows at most one `active` task. |
| `task_dependency`  | Stores the acyclic task graph (`task_id`, `dependency_id`) with `CHECK (task_id != dependency_id)`.                                                                                                                                                                                                                                                                                    |
| `task_tag`         | Stores `(task_id, tag)` pairs.                                                                                                                                                                                                                                                                                                                                                         |
| `task_log`         | Stores task history (`id`, `task_id`, `occurred_at`, `kind`, `message`).                                                                                                                                                                                                                                                                                                               |
| `blocker`          | Stores blockers (`goal_id`, `stage_id`, `task_id`, `description`, `impact`, `attempts`, `required`, `status`, `opened_at`, `resolved_at`, `resolution`). Enforces `CHECK (task_id IS NOT NULL OR goal_id IS NOT NULL)` and `status IN ('open', 'resolved', 'withdrawn')`.                                                                                                              |
| `decision`         | Stores decisions (`summary`, `rationale`, `alternatives`, `consequences`, `decided_at`) with optional `goal_id`, `stage_id`, and `task_id` links.                                                                                                                                                                                                                                      |
| `evidence`         | Stores observations (`claim`, `source`, `result`, `captured_at`) with optional `goal_id`, `stage_id`, and `task_id` links.                                                                                                                                                                                                                                                             |
| `ref`              | Stores repository-relative `path`, optional `scope`, relational `description`, `required_reading` (`CHECK (required_reading IN (0, 1))`), and insertion `position`. Enforces `CHECK (stage_id IS NULL OR task_id IS NULL)` and per-level `(path, scope)` uniqueness via `idx_ref_project`, `idx_ref_stage`, and `idx_ref_task`.                                                        |

## Python module boundaries

`proj/` is organized into six production modules with an acyclic dependency graph:

- `proj/db.py` depends only on the Python standard library. It owns `SCHEMA_VERSION`, `DEFAULT_TASK_KINDS`, `ProjectError`, `ArchiveResult`, `CreateProjectResult`, text and name validation (`is_substantive`, `require_substantive`, `parse_project_name`), schema creation (`init_schema`, `connect_memory`, `init_project`), and `.tmp/` filesystem helpers (`open_project`, `open_project_dbs`, `ensure_project_dirs`, `create_project_db`, `archive_project_db`).
- `proj/model.py` depends on `proj.db` and the standard library. It owns immutable `@dataclass(frozen=True, slots=True)` view, record, and write-result types (including `RefLevel`, `RefView`, `KindRecord`, `HandoffFocus`, `GoalHandoff`, `InvalidatedWrite`, `TaskActivation`, `GoalActivation`, `BlockedResult`, and `BlockerResolution`), status and reference derivations (`derive_stage_status`, `derive_project_status`, `check_ref_missing`, `resolve_ref_union`), and boundary parsers (`parse_kind_name`, `parse_stage_ref`, `parse_goal_ref`, `parse_ref_path`, `parse_ref_scope`, `parse_ref_description`, `parse_task_status`, `parse_goal_status`, `parse_blocker_status`, `parse_blocker_filter`).
- `proj/read.py` depends on `proj.db`, `proj.model`, and the standard library. It owns `HANDOFF_LIMIT`, named SQLite row mappers, entity and dependency resolvers, `ref_level`, unified task readiness checks (`task_unmet_gates`, `list_ready_tasks`), and read-only queries (`read_project_summary`, `read_project`, `read_handoff`, and list and show operations).
- `proj/fmt.py` depends on `proj.model`, `wcwidth`, and the standard library (no SQLite, `read`, `ops`, or Click imports). It owns `HANDOFF_TEXT_LIMIT`, `dataclass_to_dict`, `escape_cell`, `truncate_text`, `render_table`, `render_kv`, `limit_notice`, `format_ref_status`, collection and detail formatters (`format_ref_list`, `format_kind_list`, and peers), and `render_handoff`.
- `proj/ops.py` depends on `proj.db`, `proj.model`, `proj.read`, and the standard library. It owns atomic connection-level write operations and cross-entity lifecycle invariants across project, kind, stage, goal, task, ref, blocker, decision, and evidence entities.
- `proj/cli.py` depends on `click`, `proj.db`, `proj.model`, `proj.read`, `proj.ops`, `proj.fmt`, and the standard library (zero imports from `zero/`). It exports `project_group` and uses `_guard` to convert `(ProjectError, OSError, sqlite3.Error)` into `click.ClickException`.

Alongside those six production modules, `proj/tst.py` depends only on the Python standard library and provides the package's test-helper functions (`ram_temp_base` and `ram_tempdir`) for `proj/*_test.py`.
