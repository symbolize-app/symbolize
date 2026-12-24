# Contributing

Thanks for reading about how to contribute to Symbolize!

Start from the [root README](README.md) for orientation across the repository. This guide explains how to apply [the vision](#using-the-vision) and [subtractive design](#subtractive-design) when designing and building a contribution, and [what a contribution needs to be accepted](#acceptance-criteria).

## Using the vision

Use Symbolize's [vision](vision.md) and its [design principles](vision.md#design-principles) to guide almost every decision about your contribution. Three principles shape both how Symbolize is built and how it helps community leaders build healthy communities:

- **Simplicity:** keep systems effective, resilient, and easy to understand, operate, improve, and trust. Let complexity be earned by real needs rather than introduced in anticipation of them.
- **Empathy:** keep systems grounded in the humans they affect. Treat authors, readers, and participants with respect for their agency, communicate clearly, stay attentive to how Symbolize's behaviour affects them, and support empathy in community leadership.
- **Evolution:** build through observation, learning, experimentation, and adaptation. Work incrementally so specific solutions can change as real use deepens understanding, without requiring the future system to be predetermined.

These principles strengthen and constrain one another ([vision: together](vision.md#together)). Simplicity keeps evolution from becoming uncontrolled complexity. Empathy keeps simple systems from optimizing away human needs. Evolution ensures that empathy and simplicity remain responsive to what actually works. A contribution should not advance one principle by sacrificing another.

The goal is for every change to embody and support each principle, to the extent applicable and practical:

- **Embody.** Put the principle into practice in the system you are changing.
- **Support.** Help realize the principle across Symbolize.

## Subtractive design

Apply subtractive design as the primary design discipline across code, documentation, and supporting surfaces (such as configuration). Keep only what the current system requires, remove what is unused or outdated, repair defects by simplifying or removing what supports them rather than accreting workarounds, and do not add material solely for a future need.

## Acceptance criteria

**Every contribution must be clearly correct: it must do what it is supposed to do, and be easy to understand.**

Your contribution must meet all its requirements, not just produce the expected output. The work itself must be easy to understand. A proof of correctness cannot make up for unclear work; clear presentation cannot make up for unmet obligations.

The subject matter and your resources set the practical limits. Within those limits, a contribution will not be accepted while anything remains unclear or incorrect.

There is no substitute for clearly correct. Probably correct or barely correct is not enough. Nor is work that contributors can understand only after a struggle.

### Why it matters

Incorrect work adds defects or hazards to the repository, directly affecting contributors and the community leaders who rely on Symbolize.

Unclear work risks future defects and hazards, because difficulty in understanding makes all later changes more likely to be unclear or incorrect.

By keeping each change clear and correct, Symbolize incrementally becomes stronger, simpler, and more trustworthy software.

Accepted work becomes part of the repository's future. A contribution must preserve or improve the conditions for later contributions to be clearly correct. Other contributors learn from accepted work and its examples; a defect in accepted work is not permission to repeat it in yours.

### Code and governing documentation

The only acceptable way to write code is as a clearly correct expression of its governing documentation, and that governing documentation must itself be clearly correct.

This excludes obvious defects such as code without governing documentation, code that deviates from its governing documentation by omitting required behaviour or inventing undocumented behaviour, and code built on unclear or incorrect documentation. It also excludes a more insidious failure: code so complex or opaque that contributors cannot tell clearly whether it expresses its governing documentation.

Documentation is far better to review than raw implementation across working memory, speed, accuracy, and leverage. Keeping every piece of code strictly faithful to its governing documentation turns local documentation into a trustworthy working index for code, letting contributors understand systems and locate the exact implementation they need without tracing an entire codebase.

This rule establishes semantic authority and acceptance, not a fixed work order. Exploration, prototyping, tests, code, and documentation can lead discovery in any useful order during development, provided the code and its governing documentation agree and are both clearly correct before acceptance.

### Examples

These examples show qualities that contributions might have. They are not a checklist or a preferred design. Clarity and correctness are separate. Each label says which qualities the example demonstrates; an omitted quality is not assessed.

#### Documentation

- **Clear:** A concise introduction makes the subject and next path apparent.
- **Unclear:** A procedure contains the needed facts, but its conditions and consequences are scattered.
- **Correct:** A reference accurately states the current contract and its limits.
- **Incorrect:** A document describes planned behaviour as current behaviour.
- **Clear but incorrect:** A document plainly states the wrong contract.
- **Correct but unclear:** A document accurately describes behaviour, but contributors must reconstruct how its parts relate.

#### Code

- **Clear:** A small operation's purpose and data flow are apparent from its local structure.
- **Unclear:** An operation's meaning depends on hidden state.
- **Correct:** An implementation behaves as its contract describes across the cases that contract covers.
- **Incorrect:** An implementation works in familiar cases but violates a required case or changes unrelated behaviour.
- **Clear but incorrect:** Readable code produces the wrong result.
- **Correct but unclear:** Code satisfies its contract, but its behaviour is difficult to reconstruct.

Match the repair to the problem. More explanation, more checks, or a different design are not enough by themselves. Different designs can both be clearly correct; a preference for another design does not by itself show a problem with yours.

### Quality guidance

What qualifies as clearly correct is grounded in repository standards, not intuition. Violating an applicable repository standard is a correctness defect, not optional polish; conforming to applicable standards is necessary for correctness, yet does not by itself establish clarity.

Symbolize's governing documentation establishes repository standards depending on what a contribution includes:

- [Setup](setup.md) defines the pinned Nix, Devenv, and external workflow tool environment.
- [Source control](source-control.md) defines the colocated Jujutsu workflow, change boundaries, operation recovery, and branch publication.
- [Command plane](zero/README.md) defines the `0` CLI, formatting, validation checks, and test runners.
- [Project system](proj/README.md) defines charters, stages, tasks, goals, references, and handoff state tracked under `.tmp/`.
- [Buildkite CI](.buildkite/README.md) defines the pull-request merge gate (`0 check --release`) and build caching.

Other local documentation that intersects with the contribution also informs what is clearly correct.
