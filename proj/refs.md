# References

Project work often needs working documents, spikes, scans, and datasets that outgrow task prose fields without belonging in tracked repository files. Repository files and working artifacts also need explicit links with clear standing. Each project pairs `.tmp/<project-name>.sqlite3` with a managed `.tmp/<project-name>/` working directory and registers file links in the `ref` table through `0 proj ref`.

For directory lifecycle and archiving, see [storage and architecture: working directories and archive lifecycle](storage.md#working-directories-and-archive-lifecycle). For complete `0 proj ref` syntax and output formatting, see the [command reference](cli.md).

## Per-project working files

Keep project-specific working artifacts inside `.tmp/<name>/` and `.tmp/<name>/stage-<id>/`, keyed by numeric stage ID. Shared non-project items, such as external Git clones or scratch artifacts, stay outside `.tmp/<name>/`:

- `.tmp/<name>/<topic>.md` holds a single-file project working document.
- `.tmp/<name>/<topic>/README.md` indexes a multi-file project audit, spike, or dataset bundle.
- `.tmp/<name>/stage-<id>/<topic>.md` holds a single-file stage design, `explore` handoff, or `prototype` writeup.
- `.tmp/<name>/stage-<id>/<topic>/README.md` indexes a multi-file stage audit, benchmark, or spike bundle. Use a sibling `<topic>.md` index when a data directory must contain only raw inputs.

Working Markdown files serve two roles: longer-lived working-authority specifications (edited and sliced by `--scope` with normal file tools) and transient task handoffs (such as `explore` notes written for a downstream task). Working code and data artifacts serve `prototype` spikes and benchmarks, reproducible scans and removal-residue scripts, and run-once tests.

Published repository code must never import from `.tmp/`. `reconcile` tasks promote durable system truths into tracked repository documentation before publication.

## Standing, progressive disclosure, and required reading

Unreferenced files in `.tmp/` carry no implicit project authority. Binding choices belong in decision records, the project charter, or stage contracts. `0 proj ref add` anchors a file's standing and role through `--description` (alias `--desc`).

The description states the **reference relationship**—why the owning project, stage, or task points to `(path, scope)` and how it applies there. Never write a generic summary of what the target file is in the abstract.

By default, `0 proj ref add` sets `required_reading = False`. That places the entry in `References` for low-token progressive disclosure across `show`, `task show`, and `handoff`.

Setting `--required-reading` promotes the entry to `Required reading`. Required reading shapes upfront context across sessions, compaction recovery, and delegated subagent briefs, conditioning agent behaviour and loading human working memory. Because project and stage entries propagate downstream, superfluous or broad entries inject context noise, dilute salient cues, and accelerate compaction.

Curate required reading strictly:

- Omit universal baseline repository documents (`README.md`, `vision.md`, `proj/README.md`, and `proj/workflow.md`) unless a narrow slice specifically governs the work.
- Attach `--required-reading` only when upfront reading is genuinely required, and at the narrowest scope (`--task` before `--stage`, `--stage` before project).
- Attach transient consumer handoffs directly to the consumer `--task` so task completion naturally retires them from active context.
- Narrow large files with `--scope` and maintain project- and stage-level required reading closely, removing stale rows with `0 proj ref remove`.

## Validation, two-pass union, and missing files

Each reference attaches to one of three levels: project (`stage_id IS NULL AND task_id IS NULL`), a stage (`--stage`), or a task (`--task`). Three boundary rules validate reference inputs:

| Field         | Rule                                                                                                                                                                                                             |
| ------------- | ---------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| `path`        | Normalized repository-relative POSIX path, printable, `1` to `500` characters, no `\`, no NUL, no leading or trailing `/`, and no empty, `.`, or `..` segments. Permits `.tmp/...` and dotfiles inside `<repo>`. |
| `scope`       | Optional single-line printable text; outer whitespace is stripped, at most `500` characters, and defaults to `''` (whole-file scope).                                                                            |
| `description` | Optional single-line printable text; outer whitespace is stripped, at most `500` characters, and defaults to `''`.                                                                                               |

Within a single level (`project`, `stage`, or `task`), `(path, scope)` is unique. `0 proj ref add` appends new rows in insertion order (`position`), defaulting `description` to `''` and `required_reading` to `False`. Updating an existing `(path, scope)` at the same level preserves `position` and any omitted `--description` or `--required-reading` field. `0 proj ref remove NAME PATH [--scope TEXT]` deletes by exact `(path, scope)`, where `--scope` defaults to `''`.

Across levels, `resolve_ref_union` resolves `project -> stage -> task` in two passes. Within each level, entries are ordered by `(position ASC, id ASC)`. There is no override or exclusion algebra and no read-receipt state:

- **Pass 1** merges identical `(path, scope)` entries in first-seen order. It ORs `required_reading`, deduplicates owning `levels` (`project`, `stage`, `task`) in first-seen order, and joins distinct non-empty descriptions with `'; '`.
- **Pass 2** collapses all scoped entries for `path` into the whole-file entry `(path, '')` at `path`'s first-seen Pass 1 slot **if and only if** `(path, '')` has `required_reading == True`. It folds distinct non-empty slice descriptions as `[<scope>] <description>` (joined with `'; '`) and preserves deduplicated owning `levels` across all collapsed entries in original first-seen order. When whole-file `required_reading` is `False` (or absent), scoped bookmarks and narrow `--required-reading` slices remain separate rows.

Passing `--direct` to `0 proj ref list` skips both inheritance and Pass-2 whole-file collapse, returning only the raw rows stored at the selected level in `(position ASC, id ASC)` order. Passing `--required-reading` or `--no-required-reading` filters the resulting entries.

At presentation time (`ref list`, `ref add`, `show`, `update`, `task show`, and `handoff`), the resolver checks that `<repo>/<path>` exists as a regular file and resolves inside `<repo>`. Missing files, escaping symlinks, and bare directories (such as a directory path instead of its `README.md` index) are marked `missing` without failing commands or auto-removing rows. Text tables show `missing` in `Status`, `ref add` prints `: missing`, and `--json` emits `"missing": true`. Keeping broken paths visible lets contributors repair references after `move` or `remove` tasks.

## Reference example

Suppose project `parser` keeps a progressive-disclosure bookmark to the architecture index. Stage `parse-v2` registers a multi-file audit index as a reference plus a required section of `arch/README.md`. Task `4` adds a second relationship on `arch/README.md#errors`, a transient `explore` handoff note, and a scoped source slice:

```text
0 proj ref add parser arch/README.md --desc "Governing parser boundaries"
0 proj ref add parser .tmp/parser/stage-2/token-audit/README.md --stage parse-v2 --desc "Stage 2 token-audit outputs"
0 proj ref add parser arch/README.md --stage parse-v2 --scope "#errors" --required-reading --desc "Stage 2 error invariants"
0 proj ref add parser arch/README.md --task 4 --scope "#errors" --desc "Task 4 applies them to expr parsing"
0 proj ref add parser .tmp/parser/stage-2/expr-explore.md --task 4 --required-reading --desc "Explore handoff consumed by Task 4"
0 proj ref add parser src/parser.rs --task 4 --scope "parse_expr (L120-L185)" --required-reading --desc "Target expression-parser implementation"
```

Resolving `0 proj ref list parser --task 4` keeps whole-file `arch/README.md` (`required_reading = False`) separate from the `#errors` slice. The stage and task entries for `#errors` merge in Pass 1:

```text
Path                                       Scope                   Level        Required reading  Description                                                    Status
-----------------------------------------  ----------------------  -----------  ----------------  -------------------------------------------------------------  ------
arch/README.md                             -                       project      False             Governing parser boundaries                                    ok
.tmp/parser/stage-2/token-audit/README.md  -                       stage        False             Stage 2 token-audit outputs                                    ok
arch/README.md                             #errors                 stage, task  True              Stage 2 error invariants; Task 4 applies them to expr parsing  ok
.tmp/parser/stage-2/expr-explore.md        -                       task         True              Explore handoff consumed by Task 4                             ok
src/parser.rs                              parse_expr (L120-L185)  task         True              Target expression-parser implementation                        ok
```

`0 proj task show parser 4` and `0 proj handoff parser` present those resolved rows split into `Required reading (3):` and `References (2):`.
