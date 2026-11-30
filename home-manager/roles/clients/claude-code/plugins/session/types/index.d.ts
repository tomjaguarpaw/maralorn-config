/** One agent the mod saw spawned for a task. */
export type AgentRun = {
  /** Upper-case task id parsed from the start of the Agent description, e.g. "TASK-299". */
  taskId: string
  /** subagentType, e.g. "planner", "editor". */
  type: string
  /** The Agent description without the leading task id and, if it repeats it, the type word: "TASK-7 editor step 2" gives "step 2". */
  label: string
  isRunning: boolean
}

/** Input of the mcp__session__set_question_context tool; give exactly one field. */
export type QuestionContextInput = {
  /** The task the question is about, e.g. "TASK-299"; its Implementation Notes become the question's page. */
  task?: string
  /** Context of a question tied to no task; "" clears the active question. */
  markdown?: string
}

/** The question being asked now, pinned in the band and at the top of the session page. */
export type ActiveQuestion =
  | { kind: 'task'; taskId: string; askedAt: number }
  | { kind: 'text'; markdown: string; askedAt: number }

/** Where this session's page is written, as the sandbox sees it, the URL that opens it in the host's Markdown viewer, and its heading. */
export type PagePaths = {
  /** `<repo>/.agents/session-pages`; holds the pages and their `.gitignore`. */
  dir: string
  /** `<dir>/<session id>.md`. */
  file: string
  /** `file://<home>/git/agent-state/<repo below ~/git>/session-pages/<session id>.md`. */
  url: string
  /** The page's heading, `<repo below ~/git> · session <session id>`, e.g. "config · session cf987278-…". */
  title: string
}

/** One task of `backlog task list --json`, reduced to what the band shows. */
export type TaskRow = {
  id: string
  title: string
  status: string
  /** False while a dependency is unfinished; only then are dependencies looked up. */
  isReady: boolean
  /** ISO time of the task's last edit; for a waiting task, how long it has waited. */
  updatedAt: string
}

/** What `backlog task view <id> --json` gives for one task, re-read when its updatedAt changes. */
export type TaskDetail = {
  /** The TaskRow.updatedAt this was read at. */
  updatedAt: string
  /** The task's title; names the pinned task even when the watch has not listed it. */
  title: string
  /** implementationNotes; null when the task has none. */
  notes: string | null
  /** readiness.blockingDependencies. */
  blockedOn: string[]
}

declare module 'claude-code' {
  interface PluginState {
    session: {
      /** The question being asked; null when none. */
      question: Shaped<ActiveQuestion | null>
      /** Agents keyed by agentId; kept after they finish so the row can say "planner done". */
      agents: Shaped<Record<string, AgentRun>>
      /** Latest list from the watch, in the CLI's order; null until the first list or when backlog is unavailable. */
      rows: Shaped<TaskRow[] | null>
      /** Details keyed by task id, for rows that wait on the user or are not ready, and for the pinned task. */
      details: Shaped<Record<string, TaskDetail>>
      /** Epoch ms, advanced once a minute, so the waiting times redraw. */
      now: Shaped<number>
      /** Whether the `backlog task list --watch` child is still feeding `rows`; 'ended' once it exits or fails to start. */
      watch: Shaped<'running' | 'ended'>
    }
  }
}

/** Everything the band and the session page are drawn from, read from the plugin's state at once. */
export type SessionView = {
  asked: ActiveQuestion | null
  /** Latest list from the watch; null until the first list. */
  list: TaskRow[] | null
  known: Record<string, TaskDetail>
  runs: Record<string, AgentRun>
  state: 'running' | 'ended'
  /** Epoch ms of the last minute tick. */
  at: number
}
