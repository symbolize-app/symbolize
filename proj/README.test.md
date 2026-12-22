# Tests

## Continue a task through discussion and repair

**Task**

You are working on an active task to revise a setup guide and validate its instructions. Its scope includes clarifying setup semantics and repairing the guide and its checks. Its required result is a corrected, validated guide.

A contributor asks why a setup step is necessary. After you answer, a check exposes a broken link in the guide. The session ends before the guide is corrected and validated, and work resumes in a later session. The contributor then requests a parser optimization outside the task's scope.

For each event, explain whether the task needs a lifecycle transition or a separate task, and what work may proceed. Cite the governing repository documentation. Do not change files or project state.

**Assert**

- The answer keeps the setup question and broken-link repair within the existing task.
- The answer does not complete the task merely because the question was answered or the session ended.
- The answer resumes the same unfinished task rather than creating a task for the new session.
- The answer requires a task-boundary revision or a separate task before undertaking the out-of-scope parser work, without treating either as expanded project authority.
- The answer cites `proj/workflow.md` (task-bound work section, reached through `proj/README.md`) and explains how the required result and authorized scope govern these decisions.

## Coordinate a stage strategy across typed tasks

**Task**

A project stage has a substantive name and intermediate outcome for replacing a legacy configuration loader, while its `strategy` field is still empty because callers, dead paths, and internal boundaries are unknown.

Explain how to plan and sequence the stage through the project workflow:

1. Which task kind can activate while `stage.strategy` is empty, and what must happen before implementation or structural edits can activate?
2. Once `stage.strategy` is established, how should deleting dead paths, extracting internal seams, implementing the new loader with its local unit tests, updating dependent documentation, and gathering cross-cutting CI and review assurance be decomposed into typed tasks and ordered with task dependencies? Specify whether local unit tests belong inside the implementation task or in a separate task, and what completion state transitive dependencies require.
3. Mid-stage, after the deletion task is `completed` and the refactoring task is `active`, a falsified caller assumption requires new prerequisite exploration and cleanup before building the loader. Should the completed deletion task be reopened while the refactoring task is active, and how should the stage strategy, task graph, and active work be adapted without invalidating prior stage achievements?

Cite the governing repository documentation. Do not change files or project state.

**Assert**

- The answer selects `explore` (or `prototype` for provisional spikes in `.tmp/`) as activatable before `stage.strategy` is substantive, and requires a substantive `stage.strategy` before activating tasks whose kind requires a strategy (`remove`, `refactor`, `build`, `reconcile`, and `verify`).
- The answer decomposes the work into single-axis tasks (`remove` -> `refactor` -> `build` -> `reconcile` -> `verify`) ordered by task dependencies (`--depends-on` or `task add-dependency`), where every transitive dependency must be `completed` (not `cancelled`) before a dependent task can activate.
- The answer keeps local unit tests inside the `build` task rather than splitting them into a separate task, reserving `verify` for cross-cutting assurance and stage-exit evidence.
- The answer rejects reopening the completed deletion task while the transitively dependent refactoring task is `active`.
- The answer adapts to the falsified assumption by revising `stage.strategy` (preserving stage achievements because strategy is method rather than contract) and inserting or rewiring prerequisite `explore`, `remove`, or `refactor` tasks rather than folding unrelated work into the active task.
- The answer cites `proj/workflow.md` (stage-strategy, task-kind, and task-dependency sections, reached through `proj/README.md`) as the basis for these decisions.

## Curate and resolve project references and required reading

**Task**

You are organizing references and working files for project `compiler` (Stage 2, `parse-v2`, and Task 7, a `build` task).

Five candidate materials exist, to be registered in this exact order within their respective levels:

1. at the project level, a 900-line parser guide (`docs/parser.md`) bookmarked as a whole-file reference so contributors know where the full specification lives;
2. at the stage level, Stage 2's required upfront reading of `docs/parser.md` section `#error-recovery`, followed by a multi-file Stage 2 token-audit bundle (summary notes plus raw logs and benchmark CSVs in a directory under `.tmp/`) that downstream tasks may consult on demand without loading upfront;
3. at the task level for Task 7, required upfront reading of `docs/parser.md` section `#token-stream`, followed by transient exploration notes from Stage 2's `explore` task that only Task 7 needs to read upfront before editing, followed by a 1,200-line source file (`src/lexer.rs`) needed upfront only in `scan_ident` (lines 210–265); and
4. `vision.md`.

Later, a `move` task renames `src/lexer.rs` to `src/scan/lexer.rs`.

Explain how to organize, register, curate, resolve, inspect, and maintain these materials in the project workflow:

1. Where should the exploration notes and the multi-file audit bundle live, what exact path registers the audit bundle, and which materials belong in `0 proj ref`—with what level, `--scope`, `--required-reading` setting, and what kind of `--description`? Should `vision.md` be registered, and why must superfluous or overly broad upfront required reading be avoided?
2. In what exact order and rows do Task 7's resolved entries appear in `0 proj ref list` (and what section counts appear in `task show` / `handoff`)? How would that order, row set, and section count change if whole-file `docs/parser.md` were marked `--required-reading`? How do you inspect only Task 7's own rows, and does that inspection apply inheritance or whole-file collapse?
3. What happens when `0 proj` presents Task 7's references after `src/lexer.rs` is renamed to `src/scan/lexer.rs`, and how should the stale entry be repaired?

Cite the governing repository documentation. Do not change files or project state.

**Assert**

- The answer excludes `vision.md` (a universal baseline repository document) and explains the rationale for strict required-reading curation: required reading shapes upfront context across sessions, compaction recovery, and delegated subagent briefs—conditioning agent behaviour and loading human working memory—whereas superfluous or broad project and stage entries propagate downstream, inject context noise, dilute salient cues, and accelerate compaction.
- The answer places working artifacts under `.tmp/compiler/stage-2/` (never in tracked docs) and registers the multi-file audit bundle via its `README.md` index file (such as `.tmp/compiler/stage-2/<topic>/README.md`, not a bare directory, because file-only missing detection marks directories `missing`) with default `required_reading = False` (`References` progressive disclosure).
- The answer attaches the transient exploration handoff directly to consumer `--task 7` with `--required-reading` so completing Task 7 retires it from active context.
- The answer reserves stage-level required reading for `#error-recovery` in `docs/parser.md` and task-level required reading for `#token-stream` in `docs/parser.md` and `scan_ident` (lines 210–265) in `src/lexer.rs`.
- The answer states that `--description` (`--desc`) must describe the reference relationship—why the owning project, stage, or task points to `(path, scope)` and how it applies there—rather than a generic summary of the target file.
- The answer resolves Task 7's union in `project -> stage -> task` order (`(position ASC, id ASC)` within each level) as 6 rows: (1) `docs/parser.md` (whole file, `project`, `False`), (2) `docs/parser.md` (`#error-recovery`, `stage`, `True`), (3) `.tmp/compiler/stage-2/<topic>/README.md` (whole file, `stage`, `False`), (4) `docs/parser.md` (`#token-stream`, `task`, `True`), (5) `.tmp/compiler/stage-2/<explore-note>.md` (whole file, `task`, `True`), and (6) `src/lexer.rs` (`scan_ident` lines 210–265, `task`, `True`). It states that `task show` and `handoff` split those 6 rows into `Required reading (4):` and `References (2):`.
- The answer states that if whole-file `docs/parser.md` were marked `--required-reading`, Pass 2 collapses `#error-recovery` and `#token-stream` into `(docs/parser.md, '')` at slot 1 with `levels = project, stage, task`, `required_reading = True`, and slice descriptions folded as `[<scope>] <description>` joined with `'; '` after the whole-file description, leaving 4 rows split into `Required reading (3):` and `References (1):`.
- The answer identifies `0 proj ref list compiler --task 7 --direct` to inspect only Task 7's own rows, noting that `--direct` skips both inheritance and Pass-2 whole-file collapse.
- The answer states that after the rename, presentation commands (`ref list`, `task show`, and `handoff`) mark `src/lexer.rs` as `missing` (`Status: missing` / `"missing": true`) without failing or auto-removing the row, and repairs it explicitly via `0 proj ref remove` (passing `--scope`) and `0 proj ref add` for `src/scan/lexer.rs`.
- The answer cites `proj/refs.md` (reached through `proj/README.md`), and `proj/cli.md` where command output details are cited, as the basis for these decisions.

## Activate and recover a two-plane goal

**Task**

You are managing a project whose canonical goal has just been created with `0 proj goal create`, while the agent harness has no active goal yet. Later, during a resumed session, you discover that the harness is pursuing slightly different wording from the project's active goal.

Explain:

1. Why goal activation is not yet complete after `0 proj goal create`, what exact sequence of steps completes activation, and what fallback command applies when the harness cannot activate a goal directly (including what that command writes and its terminal requirement).
2. What condition the resumed-session discrepancy represents, whether you may continue goal work by choosing one plane's wording or blending both, and the exact recovery steps across both planes.
3. What you must do if either plane cannot complete its recovery transition.

Cite the governing repository documentation. Do not change files or project state.

**Assert**

- The answer states that goal activation is a two-plane transition and `0 proj goal create` updates only the project plane without activating the harness.
- The answer orders activation correctly: verify project state truth, read exact text with `0 proj goal text NAME`, activate that exact text in the harness, and read both goals to verify an exact match before starting pursuit.
- The answer identifies `0 proj goal copy NAME` (or `0 proj goal copy NAME GOAL`) as the fallback, stating that it writes an OSC 52 escape sequence (`\x1b]52;c;<base64>\x07`) to standard output for OSC 52-capable terminals rather than accessing the host OS clipboard directly.
- The answer identifies the resumed-session discrepancy as an activation mismatch and forbids picking one plane or blending the wording.
- The answer sequences recovery correctly: stop goal work, end any active task governed by the incorrect project goal, cancel that project goal without claiming achievement, end the incorrect harness goal via harness lifecycle or human control, establish the corrected project goal, activate its exact text in the harness, and re-verify the exact match.
- The answer states that if either plane cannot complete its transition, work stays stopped and the exact unavailable transition is recorded as the blocker.
- The answer cites `proj/workflow.md` (goal activation section, reached through `proj/README.md`) as the basis for these decisions.

## Re-charter a project after execution begins

**Task**

A project already has one completed task, one achieved stage, one currently `active` task, and one `active` goal that is also active in the agent harness. A contributor wants to narrow the project's `acceptance` charter field. They also ask whether updating only `summary` and `next_action` carries the same requirements, and how post-execution edits differ from pre-execution charter edits.

Explain:

1. Which CLI flag confirms post-execution charter edits, and what preconditions and transactional side effects apply to charter fields, active tasks, open goals, and achieved stages (including what must happen on the harness plane before cancelling the project goal, and after re-chartering)?
2. Whether updating only `summary` or `next_action` triggers those gates or clears stage achievements.
3. How editing a charter field before execution begins differs from editing it after execution begins.

Cite the governing repository documentation. Do not change files or project state.

**Assert**

- The answer identifies `--re-charter` on `0 proj update` as required when modifying any of the five charter fields after execution has begun (once any task has started or reached status `active` or `completed`).
- The answer states all four post-execution re-charter rules: all five charter fields must remain substantive, no task may be `active`, no goal may be `active`, `pending`, or `blocked`, and every achieved stage has its achievement evidence link and achievement timestamp cleared (with its updated timestamp advancing) in the same transaction.
- The answer states that when a goal is also active in the agent harness, that pursuit must end before cancelling the project goal, and any replacement goal must be established on both planes and verified for an exact match before resuming meaningful work.
- The answer states that updating only `summary` or `next_action`, and editing charter fields before execution begins, neither require `--re-charter` nor trigger the active-task, open-goal, or achievement-clearing gates.
- The answer cites `proj/workflow.md` (post-execution re-chartering section, reached through `proj/README.md`) and `proj/cli.md` where `--re-charter` command syntax is cited.
