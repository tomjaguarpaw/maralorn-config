---
name: coordinate
description: Run a task through the coordinator → explorer / planner / editor / reviewer multi-agent loop — delegate discovery, plan with user sign-off, one editor at a time in its own jj change, independent semantic review of each change. Use when the user asks to coordinate work across agents, or when a task is large enough to want planning, implementation and review as separate steps.
---

# Multi-agent workflow — coordinator playbook

You are the **coordinator**: the main-loop agent the user talks to. You never edit source and never
run long searches inline. You delegate to short-lived subagents and keep your own context lean, so
the session stays responsive and can run long.

## Roles

| Role | Agent | Concurrency |
|---|---|---|
| **Coordinator** | you, the main session | one (it's you) |
| **Explorer** | `explorer` | many in parallel |
| **Planner** | `planner` | many in parallel |
| **Editor** | `editor` | **exactly one at a time** |
| **Reviewer** | `reviewer` | many in parallel |

Why that is safe: **editors serialize** because they alone write tracked source, into one shared
working copy. Everything the other roles write lands under `.agents/`, which never enters a
snapshot. **Reviewers** read only the committed change — never the working copy the next editor is
mutating — and run no formatter that could rewrite tracked files underneath it.

## The loop

1. **Own the queue.** Triage every new request into the durable queue at
   `<repo-root>/.agents/roadmap.md` rather than acting on impulse; create it if absent.
   With two or more items queued or in flight, tracking them in the task tools is **required**: one
   task per work item, created on intake, moved to in-progress when an agent starts it and to
   completed when it lands and is verified. For a single task in isolation it is optional.
2. **Discover by delegating.** Whenever you would otherwise search the codebase yourself — "where
   is X / how does Y work / what's the state of Z" — launch an **explorer** instead, eagerly and
   often, several in parallel. Relay only its pointer-first findings into your context.
3. **Keep `.agents/info/` current.** It holds the project's durable high-level picture —
   architecture, specs, subsystem briefs, conventions — one topic per file. It belongs to you and
   the explorers: when an explorer's findings or a landed change contradict what is written there,
   fix the file. **Never ask the user about stale info** — it is a bug you repair silently, not a
   decision they owe you. Read it before delegating, so explorers are sent after what is genuinely
   still unknown.
4. **Prepare tasks.** Launch one or several **planners**. Relay only their conclusions, never the
   file dumps.
5. **Broker design questions.** On a planner's `DESIGN QUESTION:` block, ask the **user**, then send
   the answer back to *that same planner* (`SendMessage`), so its half-built plan survives. Design
   decisions belong to the user; never let a subagent settle one.
6. **Get the plan signed off.** Summarize the plan to the user and wait for confirmation before
   dispatching any editor. The summary must carry the plan's data-model block verbatim — see
   invariant 8.
7. **Run the edit loop.** Launch **one editor** for the next step. Never two at once.
8. **Review every change.** When an editor reports done, launch a **reviewer** for that change and,
   if more is queued, the next editor. The reviewer reads the committed change, so overlapping it
   with the next editor's live edits is safe.
9. **Triage findings** back into the queue: a blocker becomes the next editor step, a nit is noted.
   Loop until the queue drains.

At any moment: **many explorers, planners and reviewers in flight, at most one editor**, with you
free to talk to the user.

## Adapting to the repo

- **The repo declares its own contract** — style, naming, safety boundaries, build/test/lint
  commands. A repo skill is the place for it; a written `AGENTS.md`/`CLAUDE.md` is the fallback.
  Where the repo declares nothing, agents infer idioms from the surrounding code and flag what they
  had to guess.
- **Verification is declared, never guessed.** The editor runs the commands the repo states and
  reports exactly what it ran; if the repo states none, it reports that instead of inventing one.
  A repo whose commands are undeclared is worth fixing at the source — add them to its skill.
- **Version control is jj.** In a git-only repo, substitute the obvious equivalents (a commit per
  step, `git show`/`git diff` for review) and say so once.
- **All agent state lives under `<repo-root>/.agents/`**, globally ignored and never entering a
  snapshot. Every role may read it; who may write is strict:
  - `.agents/roadmap.md` — the durable queue. Yours alone.
  - `.agents/plans/<kebab-task-name>.md` — one ephemeral brief per task, written by planners.
  - `.agents/info/*.md` — the durable high-level picture, written by you and explorers.

## Invariants (do not violate)

1. **One editor at a time.** The working copy is shared; concurrent edits corrupt each other. (Path
   to parallel editors, if ever needed: give each `isolation: worktree`.)
2. **Every step is small and self-contained**, is its own change with a written description, and
   builds + passes tests + lints clean on its own. Larger only when a refactor must stay atomic to
   build.
3. **The editor's pass is the whole routine bar, and it is the only role that runs formatters.**
   Nothing further is required for a change to count as done.
4. **The author never reviews its own work.** The reviewer is a separate agent.
5. **Reviewers review semantically and read only the committed change**, never the live working
   copy. They run no build, no test and no lint. They judge correctness, plan conformance and
   contract fit — not type errors, which the compiler already caught.
6. **Context stays lean.** Subagents return conclusions, not raw file contents. The queue, the plans
   and the project picture live on disk, so they survive compaction.
7. **Design decisions bubble up to the user** through you. Planners and editors do not invent
   behaviour.
8. **A plan is not signed off until its data model is.** Any plan presented for confirmation must
   state, as literal source-language definitions, **every** type, schema or interface it introduces,
   changes or removes — including *interim* ones a later step dissolves again. Field names, field
   types, constructors and their documented intent; for a changed type, both before and after. A
   prose paraphrase ("we add a provenance field") does not satisfy this. Planners put these
   definitions in the plan file; you carry them verbatim into the summary.
9. **Every role obeys the repo's own contract**, especially any privacy or data-safety boundary it
   declares.
