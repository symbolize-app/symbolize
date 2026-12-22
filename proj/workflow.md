# Workflow

This document defines the conceptual and normative semantics of Symbolize's project workflow. For file references and working artifacts, see [project references](refs.md). For command syntax and formatting, see the [command reference](cli.md). For storage layout, schema constraints, and Python module boundaries, see [storage and architecture](storage.md).

## Purpose

Meaningful Symbolize work belongs to a project. A project is the durable unit that carries an outcome across tasks, sessions, failures, and changes of plan.

The project is a control system, not ceremony around the work. It keeps work oriented towards an observable result and supplies the state and authority needed to reach that result.

A project's **charter** is its stable, project-wide contract. It states the problem or opportunity, terminal outcome, boundaries and authority, and evidence needed to establish completion. Its stored fields are objective, scope, non-goals, constraints, and acceptance evidence. The charter governs goals, stages, and tasks without prescribing the project's method.

All project text is documentation. The charter, goals, stages, tasks, decisions, logs, evidence, summaries, and handoffs must remain true, clear, and usable; storing project state in `.tmp/` does not relax that obligation.

## Control model

A project compares its desired state with observed state and chooses the next bounded action that most usefully closes the gap.

| Control concept | Project meaning                                                 |
| --------------- | --------------------------------------------------------------- |
| Desired state   | The terminal outcome and its acceptance criteria                |
| Observed state  | Completed work, evidence, decisions, risks, and blockers        |
| Control input   | The next bounded task or project decision                       |
| Feedback        | Tests, review, diagnostics, experiments, and observed behaviour |
| Disturbance     | Ambiguity, failure, dependency change, or new information       |
| Controller      | The project workflow that chooses or revises the next action    |

The project loop is:

```text
observe -> choose the next bounded action -> act -> inspect the result
  -> update project state -> re-align with the outcome
```

The method can adapt when evidence changes; the outcome remains the anchor.

## Project entities

- A **project** owns a terminal outcome and remains meaningful across sessions.
- A **goal** is an optional durable delegation of the project's present desired result and boundary. A project has at most one active goal.
- A **stage** owns an intermediate outcome that advances or de-risks the project, together with an optional strategy describing its current method.
- A **task** owns a bounded result, a kind defining the axis of work, optional task dependencies, and the work needed to establish that result. It must belong to a stage and have a kind before activation. A project has at most one active task.
- A **reference** (`ref`) attaches a repository-relative file path, optional scope, relational description, and required-reading flag to a project, stage, or task for low-token progressive disclosure or upfront required reading.
- A **session** is a temporary execution window. It may advance tasks but does not own project meaning or completion.

Entity relationships are structured project state. A task need not repeat its stage or goal relationship in prose, although mentioning a relationship can make the task easier to understand. Goals are optional: a project and its tasks can run without one.

## Task-bound work

All meaningful project work must be tracked by and performed within the scope of a properly documented active task. Meaningful work includes substantive investigation, design, implementation, testing, review, and reconciliation. A task is not merely a pointer to work recorded elsewhere; it establishes the boundary within which that work is authorized and evaluated.

Keep questions, exploration, decisions, and ordinary problem-solving within the current task when they advance its result and remain within its authorized scope. A new question, discovered defect, change of activity, or session boundary does not by itself require a new task. Answering a question or finishing a step does not complete the task unless its required result has been established.

Create a separate task when distinct scope, authority, or single-axis decomposition requires a separate execution boundary. If newly needed work falls outside the current task's scope, revise its boundary or create a separate task before proceeding. Neither choice expands the project's authority.

Before a task can become active, its record must identify:

- the bounded work, through its title;
- its purpose;
- its scope;
- its exclusions;
- the result required for completion; and
- the evidence needed to establish that result.

The task must also have a structured stage relationship, a task kind, and an optional goal relationship (omitted when the task is not bound to a goal). Each prose field must contain substantive text (non-whitespace text). Activation is rejected when any required prose field, the stage relationship, or the task kind is missing. Activation is also rejected when a required stage strategy or task dependency is unsatisfied, as detailed under [tasks](#tasks) and [stages](#stages).

After activation, updates keep every required field substantive. Updates also prevent the active task from losing its stage relationship or violating its stage-strategy requirement. Changing an active task's boundary must precede work under the changed boundary.

Task completeness does not replace the project charter. Activation also requires substantive project objective, scope, non-goals, constraints, and acceptance evidence, plus a substantive name and outcome for the task's stage. Use an explicit value such as `None` when a required charter category has no items; an empty field means that the charter is unfinished. A project can be created and documented incrementally, but no task is ready or active until this gate passes. Once execution has started, the charter cannot return to an unfinished state.

A narrow control-plane exception permits only the project-control work needed to establish or recover a properly documented active task. Depending on existing state, this can include creating and chartering the project, defining stages and dependencies, establishing an applicable goal, creating and documenting the task, recording blockers, and updating the handoff. This exception does not authorize substantive investigation, design, implementation, testing, or review outside an active task.

Every task must advance the project outcome or produce information that changes the next project decision. Activity is not a substitute for progress.

## Project charter

Before execution, a project establishes a charter containing:

- the problem or opportunity;
- the terminal outcome in observable terms;
- scope and explicit non-goals;
- constraints, invariants, and authority boundaries;
- evidence required for completion;
- initial stages and their dependencies; and
- known uncertainty, risks, and external dependencies.

The five stored charter fields (`--objective`, `--scope`, `--non-goals`, `--constraints`, and `--acceptance`) are the activation gate for this charter. Each must contain substantive text. Initial stages and dependencies remain structured records rather than duplicated prose.

The charter gives work a stable purpose without prescribing every implementation detail. The project owns its method and may change it when evidence shows that the present path is ineffective.

### Post-execution re-chartering

Execution begins once any task has started or reached status `active` or `completed`. Modifying any charter field after execution has begun is an explicit re-charter that requires `--re-charter`.

Re-chartering enforces four rules in one transaction:

1. All five charter fields must remain substantive.
2. No task may be `active`.
3. No goal may be `active`, `pending`, or `blocked`.
4. Every achieved stage has its achievement evidence link and achievement timestamp cleared, and its updated timestamp advances.

When a goal is also active in the agent harness, end that pursuit before cancelling the project goal. After replacing the charter, establish any replacement goal on both planes and verify their exact match before resuming meaningful work.

Updating only the situation summary or next action never requires `--re-charter` and never clears stage achievements. Pre-execution charter edits likewise bypass `--re-charter` and achievement clearing.

## Project authority

Unless an exceptional boundary applies, the project has authority to make the decisions and resolve the blockers needed to realize its charter. This includes choosing designs, decomposition, sequencing, trade-offs, verification methods, and responses to failed work.

Following a chosen method includes establishing the roles and isolated work contexts that the method requires. This is ordinary project work, not a separate authority boundary. Every participant and action remains constrained by the active task and applicable authority.

Ordinary uncertainty is not an escalation condition. The project first inspects further, chooses an alternative, revises its plan, or records a trade-off.

Exceptional boundaries are decisions that:

- materially change the terminal outcome or charter;
- cross a higher-priority instruction or safety boundary;
- require destructive, external, privileged, or irreversible authority the project does not possess; or
- depend on information or capability outside the project's control.

A method change is ordinary project work. An outcome or authority change requires an explicit re-charter rather than silent drift. Project authority ends when the project closes.

## Stage strategies and task coordination

Complex stage outcomes rarely succeed as one monolithic task. Combining discovery, dead-code removal, file moves, structural refactoring, capability implementation, documentation alignment, and cross-cutting verification in one change creates multiplicative interactions and makes failures difficult to isolate.

Decomposing a stage into single-axis tasks holds most axes invariant while varying one. That turns multiplicative complexity into an additive, locally verifiable chain. Each task selects a kind from the project's `task_kind` table and sequences prerequisite work through task dependencies.

### Task kinds

Each task kind defines a summary and whether activating a task of that kind requires a substantive stage strategy. That flag is stored as `0` or `1` in SQLite, shown as `False` or `True` in text output, and emitted as `false` or `true` in `--json`. New project databases seed eight default kinds:

| Kind        | Varies                                                                                      | Holds constant                                           | Requires strategy | Purpose                                                                                                                                                                                                             |
| ----------- | ------------------------------------------------------------------------------------------- | -------------------------------------------------------- | ----------------- | ------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| `explore`   | Understanding, decisions, and stage strategy                                                | Code, files, and repository behaviour                    | `False` (`0`)     | Inspect existing state, constraints, or options to establish facts, decisions, and stage strategy without speculative implementation.                                                                               |
| `prototype` | Provisional spikes and feasibility evidence in `.tmp/`                                      | Published repository code, interfaces, and documentation | `False` (`0`)     | Run a bounded experiment or throwaway spike in provisional storage to test feasibility or design trade-offs before committing repository interfaces.                                                                |
| `remove`    | Unused, superseded, or out-of-scope artifacts and their references                          | Active supported behaviour                               | `True` (`1`)      | Delete unused, superseded, or out-of-scope code, tests, configuration, or documentation and clean up references before further work.                                                                                |
| `move`      | File, directory, module, or document locations, names, paths, and imports                   | Behaviour and meaning                                    | `True` (`1`)      | Relocate or rename files, directories, modules, or documents and update paths and imports while preserving behaviour and meaning.                                                                                   |
| `refactor`  | Internal partitions, data structures, or functions                                          | External behaviour and contracts                         | `True` (`1`)      | Reshape internal partitions, data structures, or functions for clarity or seams while preserving external behaviour.                                                                                                |
| `build`     | Targeted capability, module, or documentation surface and its local unit or companion tests | Prepared boundaries and unrelated systems                | `True` (`1`)      | Implement or author a bounded capability, module, or documentation surface together with its local unit or companion tests on prepared boundaries; ordinary testing belongs inside `build`, not in a separate task. |
| `reconcile` | Documentation, configuration, or dependent surfaces                                         | Underlying implemented behaviour and contracts           | `True` (`1`)      | Align existing surfaces, configurations, or documentation so separate parts agree with implemented behaviour and contracts.                                                                                         |
| `verify`    | Cross-cutting assurance evidence                                                            | Verified code and documentation                          | `True` (`1`)      | Establish cross-cutting assurance beyond a single `build` task's local tests, such as independent reviews, live or CI verification, benchmarks, or stage-exit evidence.                                             |

Projects can extend or tailor task kinds with `0 proj kind list`, `0 proj kind create`, and `0 proj kind update` without editing repository code. Kind names must be lowercase ASCII slugs matching `^[a-z][a-z0-9-]*$` (1 to 64 characters) and carry a substantive summary.

Updating an existing kind to require a stage strategy is rejected if any `active` task of that kind belongs to a stage without a substantive strategy. Kinds referenced by tasks cannot be renamed or deleted.

### Stage strategies and rework

A stage separates its **contract** (outcome and exit evidence) from its **method** (strategy). Because strategy is method rather than contract, revising a stage's strategy when new evidence arrives never invalidates stage achievements.

When a stage's shape or constraints are still uncertain, kinds that do not require a strategy (`explore`, `prototype`, or custom equivalents) can activate once the stage's name and outcome are substantive. Contributors and agents can investigate or prototype inside a properly bound active task, record decisions, and populate the stage strategy before committing to downstream changes. Once the stage strategy is substantive, kinds that require a strategy unlock for readiness and activation.

Match disturbances to the control plane rather than forcing extra work into an active task:

- **Uncertain assumptions:** run an `explore` or `prototype` task before writing stage strategy or `build` code.
- **Missing external decision or capability:** record a blocker on the task or goal rather than guessing or crossing an authority boundary.
- **Falsified mid-stage assumption:** revise the stage strategy to reflect the updated method, and insert or rewire prerequisite `explore`, `remove`, or `refactor` tasks with `0 proj task add-dependency` instead of folding unrelated axes into the active task.

### Stage-strategy example

Consider replacing a legacy parser branch whose dead callers and internal seams are initially unknown:

```text
Stage: "Replace legacy parser" (outcome + exit_evidence set; strategy initially empty)

1. [explore]   Inspect callers and constraints to establish stage strategy
   -> update stage strategy once findings are recorded
2. [remove]    Delete dead legacy callers and obsolete fixtures      --depends-on 1
3. [refactor]  Extract clean parser interface seam                   --depends-on 2
4. [build]     Implement replacement parser and local unit tests     --depends-on 3
5. [reconcile] Align parser documentation and CLI help text          --depends-on 4
6. [verify]    Run independent review and full CI stage-exit checks  --depends-on 5
```

Task 1 can activate before the stage strategy is populated. Tasks 2 through 6 require a substantive stage strategy, and each downstream task becomes ready only when all of its transitive dependencies are `completed`.

## Goals

A goal is useful when an exact desired result and boundary must persist across sessions. Goal text is a literal delegation of contributor intent, not a subject summary or proposed plan. It preserves the requested result, scope, authority, and exclusions without strengthening, weakening, or filling gaps in the request.

A goal may name source documents, reports, diffs, research, or other references without granting them authority. It states whether a reference governs, supplies an input, records evidence, or provides context. When discussion has changed a proposal from a reference, the goal captures the resulting decision or delegates to project state that does; it does not silently turn the reference into requirements.

A good goal:

- names a bounded, inspectable result;
- identifies the project state that owns detailed requirements and execution;
- states consequential scope and exclusions;
- preserves the authority and role of consequential references;
- leaves decomposition, sequencing, alternatives, and ordinary recovery to the project control plane; and
- identifies conditions that may genuinely block progress.

Goal text is canonical project data. It must contain non-whitespace text, excludes NUL characters, is preserved exactly as submitted, and is limited to 4,000 characters.

### Goal activation

Goal activation is a two-plane transition. It is complete only when the project contains the active canonical goal and the agent harness is pursuing that exact text. `0 proj goal create` establishes the project plane; it does not activate the harness.

Activate a goal in this order:

1. Create or activate and inspect the canonical project goal. Confirm that the applicable tasks, stages, summary, next action, decisions, and relationships are truthful.
2. Read the exact text with `0 proj goal text NAME`.
3. Activate that exact text in the harness.
4. Read both goals and verify an exact match before beginning pursuit.

Do not begin goal work between these steps. If the harness cannot activate a goal, ask a human contributor to run `0 proj goal copy NAME` (or `0 proj goal copy NAME GOAL`) and activate the copied text. That command writes an OSC 52 clipboard escape sequence (`\x1b]52;c;<base64>\x07`) to standard output for OSC 52-capable terminals rather than accessing a host OS clipboard directly.

A missing or different goal on either plane is an activation mismatch. Stop goal work and recover both planes instead of choosing one or blending them:

1. End any active task governed by the incorrect project goal.
2. Cancel that project goal without claiming achievement.
3. End the incorrect harness goal through the harness's supported lifecycle or human control.
4. Establish the corrected project goal.
5. Activate its exact text in the harness and verify the match again.

If either plane cannot complete its transition, keep work stopped and record the exact unavailable transition as the blocker.

The project control plane owns planning, task sequencing, evidence, blockers, and lifecycle. Goal completion is not project completion: a goal can be achieved while later project work remains.

### Goal lifecycle

Goal statuses are `active`, `pending`, `blocked`, `achieved`, and `cancelled`. At most one goal is active at a time.

`pending` means a previously activated goal was deferred without being blocked, cancelled, or achieved. Its status reason identifies the goal that displaced it (`Deferred for goal <id>`), and reactivation clears that reason.

Goal creation records the goal and its associated stages and activates the goal in one transaction. Its stage set is fixed after creation. Cancellation is terminal. A `pending` goal can be activated explicitly with `0 proj goal activate`, and a `blocked` goal reactivates automatically when its final open blocker is resolved.

Activating a goal while another is active first returns any active task linked to the old goal to `pending`, records a `'handoff'` task log, and returns the old goal to `pending`. A goal-less active task remains active because it is compatible with either goal. Goal creation, goal activation, and final-blocker recovery share this atomic handoff. Because those commands update only project state, follow the two-plane activation procedure whenever a goal is also active in the agent harness.

An active goal may become `achieved` only with substantive goal-linked evidence, no active task, and no open goal blocker. Every goal-linked evidence entry must exist by the achievement time (`captured_at <= achieved_at`), and `achieved_at` cannot precede the goal's `started_at`. Blocking or cancelling a goal requires no active linked task.

## Derived lifecycle

Task status is the primary stored execution status. Goals and blockers also store their own statuses. Stage status and project status are derived from task statuses and stage achievement state. Active stage is derived from the active task. Handoff derives its active entities, blocked entities, and focus from current task, goal, and open-blocker records without separate active or current entity pointers.

### Tasks

Task statuses are:

- `pending`: available for further documentation or activation;
- `active`: the project's one execution boundary;
- `blocked`: unable to proceed while one or more task blockers remain open;
- `completed`: its required result has been established; and
- `cancelled`: intentionally ended without claiming completion.

A task's kind may be supplied at creation via `0 proj task create --kind`, or omitted during drafting and bound later via `0 proj task update --kind` or atomically at activation via `0 proj task activate NAME TASK --kind KIND`.

Only a `pending`, fully documented task with a kind can be activated. All of the following gates must pass:

- The task has no open blocker.
- Its stage has a substantive name and outcome, plus a substantive strategy when the task kind requires one.
- All transitive dependencies of its stage are `achieved`.
- All transitive task dependencies are `completed` (`cancelled` does not satisfy a dependency).
- If the task is linked to a goal, that goal is `active`. A goal-less task may run whether or not the project has an active goal.

`0 proj task ready` and `0 proj task activate` share the same readiness check. When activation fails, it reports every unmet gate in one deterministic error.

Task dependencies mirror stage dependencies as an acyclic graph configured with `task create --depends-on`, `task add-dependency`, and `task remove-dependency`. Repeated dependency IDs are deduplicated by `stage create --depends-on` and `task create --depends-on`, whereas `stage add-dependency` and `task add-dependency` reject duplicates; self-dependencies and cycles are always rejected. Adding an incomplete dependency (direct or transitive) to an `active` or `completed` task is rejected, as is removing a dependency from an `active` task. While a task is `active`, updates must preserve a kind and cannot switch to a kind or stage whose strategy gate fails.

Completing a task records the contributor's claim that its required result has been established against its completion-evidence criterion. That evidence can be an external observation or a project evidence record; the project plane does not evaluate it or require a linked evidence row. Record project evidence when later work must inspect the basis. Stage achievement has a separate named-evidence gate described under [stages](#stages).

Activating another eligible task while one is active returns the old task to `pending` and activates the requested task in one transaction. That handoff appends a `'handoff'` task-log entry and preserves the old task's first `started_at` timestamp so it can be resumed later. An unsuccessful activation leaves the current task unchanged. `0 proj task ready` lists eligible pending tasks even while another task is active.

Completing a task requires it to be `active` and `completed_at >= started_at`. Resolving the final task blocker returns a blocked task to `pending` with an `'unblocked'` log. Reopening a `completed` task is rejected while any transitively dependent task is `active`. Otherwise, reopening a `completed` or `cancelled` task returns it to `pending`, clears `completed_at`, and invalidates its stage achievement when needed. Cancelling a `pending`, `active`, or `blocked` task withdraws its remaining open blockers and appends a `'cancelled'` log.

### Stages

Stage status is calculated in this precedence order:

1. `active` when any task in the stage is `active`;
2. `pending` when no task is `active` and any task is `pending`;
3. `blocked` when no task is `active` or `pending` and any task is `blocked`;
4. `achieved` when at least one task is `completed`, every other task is `completed` or `cancelled`, and achievement evidence is recorded;
5. `superseded` when the stage has tasks and every task is `cancelled`; and
6. `pending` when the stage is empty or completed work lacks achievement evidence.

Because only one task can be active, at most one stage can be active.

Achieving a stage records its achievement evidence link and achievement timestamp. It requires all of the following conditions:

- a complete five-field project charter;
- a substantive stage name, outcome, and exit evidence;
- all transitive stage dependencies `achieved`;
- at least one `completed` task and zero `pending`, `active`, or `blocked` tasks in the stage;
- every `completed` task's `completed_at <= achieved_at`; and
- a stage-linked evidence record with a substantive claim and `captured_at <= achieved_at`.

A stage's outcome and exit evidence form its achievement contract, while its strategy records its method. `0 proj stage update` rejects clearing strategy to non-substantive while the stage has an `active` task whose kind requires a strategy. Changing strategy never invalidates stage achievement.

The following events clear achievement evidence and timestamps on the affected stage and every stage transitively depending on it in one transaction:

| Event                                                              | Effect on achieved stage                                      |
| ------------------------------------------------------------------ | ------------------------------------------------------------- |
| Changing stage outcome or exit evidence                            | Clears achievement on the stage and its transitive dependents |
| Adding an unachieved stage dependency                              | Clears achievement on the stage and its transitive dependents |
| Creating or reopening a task in the stage                          | Clears achievement on the stage and its transitive dependents |
| Moving a `pending`, `active`, or `blocked` task in                 | Clears achievement on the stage and its transitive dependents |
| Moving a `completed` task without `completed_at <= achieved_at` in | Clears achievement on the stage and its transitive dependents |
| Moving the last `completed` task out                               | Clears achievement on the stage and its transitive dependents |
| Moving a `cancelled` task in                                       | Preserves achievement                                         |
| Moving a `completed` task with `completed_at <= achieved_at` in    | Preserves achievement                                         |

Invalidation is rejected while any stage transitively depending on the affected stage has an `active` task. During a task move via `0 proj task update`, the moving task itself is excluded from that check.

A stage dependency is satisfied only when the dependency stage is `achieved`. Dependency cycles are rejected. A task cannot activate while any transitive dependency of its stage is unachieved. Adding an unachieved dependency to a stage with an `active` task is rejected, as is removing a dependency while the dependent stage has an `active` task.

### Projects

Project status is calculated from all stage statuses in this precedence order:

1. `complete` when at least one stage is `achieved` and every stage is `achieved` or `superseded`;
2. `active` when any stage is `active` or `pending`;
3. `blocked` when no stage is `active` or `pending` and any stage is `blocked`; and
4. `active` otherwise (when the project has no stages or every stage is `superseded`).

An all-superseded project remains `active` because cancellation alone does not establish its outcome. It must be re-chartered, given a stage that can establish the outcome, or archived without a completion claim.

## Blockers and evidence

A blocker is project state, not completion. Its description and the exact decision or capability required must contain non-whitespace text. It also records the condition's impact and attempted resolutions.

Every blocker has one lifecycle target. A blocker with a task relationship targets that task (`pending`, `active`, or `blocked`). Its stage and goal relationships are context and must agree with the task when supplied. A task cannot be reassigned while an open blocker's recorded context would disagree.

A blocker without a task relationship must target an `active` or `blocked` goal (with no active linked task when `active`). Any stage context supplied must belong to that goal. Stage-only and targetless blockers are rejected.

Creating an open blocker transitions its target to `blocked`. Resolving the target's last open blocker returns a blocked task to `pending` (recording an `'unblocked'` log) or reactivates a blocked goal using the standard goal handoff. Cancelling a task or goal withdraws its open blockers.

Evidence records substantive observations alongside optional sources and results. Stage achievement identifies one stage-linked evidence entry. Goal achievement requires at least one goal-linked evidence entry.

When a decision or evidence record is created with a linked task, the command snapshots the task's goal and stage onto the record and rejects conflicting explicit `--stage` or `--goal` values.

## Operating lifecycle

The project lifecycle is iterative:

1. **Charter:** establish the problem, outcome, boundaries, authority, and completion evidence.
2. **Orient:** inspect the current system, relevant documentation, state, and constraints within an active task.
3. **Frame:** state the semantic change, invariants, boundaries, and unchanged behaviour.
4. **Plan:** choose stages, dependencies, task boundaries, and evidence.
5. **Execute:** advance the active task within its authorized scope.
6. **Check:** inspect the result using evidence proportionate to its risk.
7. **Reconcile:** update documentation, decisions, evidence, summary, and next action to match reality.
8. **Close:** establish stage and project outcomes and record remaining uncertainty or follow-up work.

A failed check can return the project to framing or planning. New information can change the stage graph, and a blocker can require a decision rather than more execution.

## Persistent project state

Project state preserves information that changes future decisions:

- the terminal outcome and derived project status;
- the active goal and task, when present;
- the stage derived from the active task;
- the situation summary and next bounded action;
- file references and required reading attached to the project, its stages, and its tasks;
- achieved outcomes and their evidence;
- decisions and rationale;
- blockers, attempted resolutions, and escalation needs; and
- changed assumptions, risks, dependencies, and unresolved uncertainty.

The state is not a diary. Task logs and evidence preserve useful detail, while `handoff` remains a compact state estimate that lets a fresh contributor or agent continue without lossy conversation history.

## Invariants

The project workflow preserves these invariants:

- all meaningful work occurs within one properly documented active task;
- a project may operate without a goal, but never with competing active goals;
- active identity is derived rather than selected by a second pointer;
- stage and project statuses are deterministic aggregates;
- task activation requires its kind, local boundary, satisfied task dependencies, and the complete project and stage contracts (including a substantive stage strategy when its kind requires one);
- project re-chartering requires active work to end and no open goals (every goal must be `achieved` or `cancelled`), and it retires every current stage achievement;
- stage achievement depends on substantive, timely named evidence and is invalidated when a task or achievement-contract change removes its validity;
- open blocker context cannot drift from its target, and newly recorded decision and evidence context matches its linked task;
- per-project working directories (`.tmp/<name>/` and `stage-<id>/`) stay aligned with project creation, write opens, and archiving;
- project references remain explicit and repository-relative, resolving deterministically via the two-pass `project -> stage -> task` union while marking missing files without auto-removal and keeping required reading minimal;
- the terminal outcome remains visible while methods adapt;
- blockers and uncertainty remain actionable; and
- completion is claimed only against the outcomes and evidence that actually establish it.

Commands and storage are operational mechanisms for these semantics, not a second definition of them.
