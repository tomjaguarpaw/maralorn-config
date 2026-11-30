import { atom, read, update } from 'claude-code'
import type { EngineInterface, Register, Timer } from 'claude-code'

import type {
  ActiveQuestion,
  AgentRun,
  PagePaths,
  QuestionContextInput,
  SessionView,
  TaskDetail,
  TaskRow,
} from '../types'

const PAGES = 'session-pages'

const question = atom(
  { plugin: 'session', key: 'question' } as const,
  null as ActiveQuestion | null,
  { shape: 'question-1' },
)
const agents = atom(
  { plugin: 'session', key: 'agents' } as const,
  {} as Record<string, AgentRun>,
  { shape: 'agents-1' },
)
const rows = atom(
  { plugin: 'session', key: 'rows' } as const,
  null as TaskRow[] | null,
  { shape: 'rows-2' },
)
const details = atom(
  { plugin: 'session', key: 'details' } as const,
  {} as Record<string, TaskDetail>,
  { shape: 'details-3' },
)
const now = atom({ plugin: 'session', key: 'now' } as const, 0, {
  shape: 'now-1',
})
const watch = atom(
  { plugin: 'session', key: 'watch' } as const,
  'running' as 'running' | 'ended',
  { shape: 'watch-1' },
)

export const splitJsonValues = (
  buffer: string,
): { values: unknown[]; rest: string } => {
  const values: unknown[] = []
  let depth = 0
  let isInString = false
  let isEscaped = false
  let start = 0
  for (let i = 0; i < buffer.length; i++) {
    const c = buffer[i]
    if (isInString) {
      if (isEscaped) isEscaped = false
      else if (c === '\\') isEscaped = true
      else if (c === '"') isInString = false
    } else if (c === '"') isInString = true
    else if (c === '{') {
      if (depth === 0) start = i
      depth++
    } else if (c === '}' && depth > 0) {
      depth--
      if (depth === 0) {
        values.push(JSON.parse(buffer.slice(start, i + 1)))
      }
    }
  }
  return { values, rest: depth > 0 ? buffer.slice(start) : '' }
}

export const waited = (fromMs: number, nowMs: number): string => {
  const minutes = Math.floor(Math.max(0, nowMs - fromMs) / 60_000)
  if (minutes < 1) return '<1m'
  if (minutes < 60) return `${minutes}m`
  const hours = Math.floor(minutes / 60)
  return hours < 24 ? `${hours}h` : `${Math.floor(hours / 24)}d`
}

export const short = (id: string): string => id.replace(/^TASK-/i, 'T')

export const agentLabel = (
  description: string,
  type: string,
): { taskId: string; label: string } | null => {
  const match = /^\s*(TASK-\d+)\b[:\s-]*(.*)$/i.exec(description)
  if (!match) return null
  const rest = (match[2] ?? '').trim()
  const [first = '', ...more] = rest.split(/\s+/)
  return {
    taskId: (match[1] ?? '').toUpperCase(),
    label: first.toLowerCase() === type.toLowerCase() ? more.join(' ') : rest,
  }
}

const clip = (text: string, columns: number): string =>
  text.length <= columns ? text : `${text.slice(0, Math.max(0, columns - 1))}…`

const statusWord = (status: string): string =>
  status === 'plan-signoff' ? 'sign-off' : status.replaceAll('-', ' ')

export const questionLines = (
  asked: ActiveQuestion,
  list: TaskRow[] | null,
  at: number,
): { head: string; task: string | null } => {
  const row =
    asked.kind === 'task'
      ? list?.find(one => one.id === asked.taskId)
      : undefined
  return {
    head: `Question · ${waited(asked.askedAt, at)}`,
    task:
      asked.kind !== 'task'
        ? null
        : row
          ? `${short(row.id)} ${row.title}, ${statusWord(row.status)}`
          : short(asked.taskId),
  }
}

const isWaiting = (row: TaskRow): boolean =>
  row.status === 'question' || row.status === 'plan-signoff'

const readView = async ($: EngineInterface): Promise<SessionView> => ({
  asked: await read($, question),
  list: await read($, rows),
  known: await read($, details),
  runs: await read($, agents),
  state: await read($, watch),
  at: await read($, now),
})

export const rowWords = (row: TaskRow, view: SessionView): string => {
  if (isWaiting(row))
    return `${statusWord(row.status)}, waiting ${waited(Date.parse(row.updatedAt), view.at)}`
  const blocked = view.known[row.id]?.blockedOn ?? []
  const mine = Object.values(view.runs).filter(run => run.taskId === row.id)
  const running = mine.filter(run => run.isRunning)
  const last = mine[mine.length - 1]
  const work =
    running.length > 0
      ? running
          .map(run => `, ${run.type}${run.label ? ` ${run.label}` : ''} running`)
          .join('')
      : last
        ? `, ${last.type} done`
        : ''
  return `${statusWord(row.status)}${
    blocked.length > 0 ? `, blocked on ${blocked.map(short).join(', ')}` : ''
  }${work}`
}

export const renderPage = (title: string, view: SessionView): string => {
  const { asked, list, known, state } = view
  const table = (rows: TaskRow[]): string =>
    rows.length === 0
      ? ''
      : `| Task | Title | State |\n|---|---|---|\n${rows
          .map(
            row =>
              `| ${short(row.id)} | ${row.title.replaceAll('|', '\\|')} | ${rowWords(row, view)} |\n`,
          )
          .join('')}`
  const waiting = (list ?? []).filter(isWaiting)
  const rest = (list ?? []).filter(row => !isWaiting(row))
  const sections = [`### ${title}\n`]
  if (asked?.kind === 'text')
    sections.push(`## Question\n\n${asked.markdown}\n`)
  if (asked?.kind === 'task') {
    const pinned = known[asked.taskId]
    sections.push(
      `## ${short(asked.taskId)}${pinned ? ` ${pinned.title}` : ''}\n\n${
        pinned?.notes ?? '*No Implementation Notes yet.*'
      }\n`,
    )
  }
  const lists: string[] = []
  if (waiting.length > 0)
    lists.push(`## Needs you\n\n${table(waiting)}`)
  if (rest.length > 0 || list?.length === 0 || state === 'ended')
    lists.push(
      `## Tasks\n\n${
        state === 'ended' ? '*Not updating: the backlog watch ended.*\n\n' : ''
      }${list?.length === 0 ? 'No tasks assigned to this session.\n' : table(rest)}`,
    )
  return [
    ...sections,
    ...(asked && lists.length > 0
      ? ['<!--raw-typst #pagebreak(weak: true) -->\n']
      : []),
    ...lists,
  ].join('\n')
}

export const taskSummary = (
  list: TaskRow[] | null,
  state: 'running' | 'ended',
): string => {
  const counts = new Map<string, number>()
  for (const row of list ?? [])
    counts.set(row.status, (counts.get(row.status) ?? 0) + 1)
  const total = list?.length ?? 0
  const words =
    list === null
      ? 'Tasks'
      : total === 0
        ? 'No tasks'
        : `${total} task${total === 1 ? '' : 's'} · ${[...counts]
            .map(([status, n]) => `${n} ${statusWord(status)}`)
            .join(', ')}`
  return state === 'ended' ? `${words} · not updating` : words
}

const readDetail = async (
  $: EngineInterface,
  id: string,
): Promise<TaskDetail | null> => {
  const run = await $.process.run(['backlog', 'task', 'view', id, '--json'])
  if (run.exitCode !== 0) return null
  const { task } = JSON.parse(run.stdout) as {
    task: {
      title: string
      updatedAt: string
      implementationNotes: string | null
      readiness?: { blockingDependencies?: string[] }
    }
  }
  return {
    updatedAt: task.updatedAt,
    title: task.title,
    notes: task.implementationNotes,
    blockedOn: task.readiness?.blockingDependencies ?? [],
  }
}

const neededIds = async ($: EngineInterface): Promise<Set<string>> => {
  const list = (await read($, rows)) ?? []
  const asked = await read($, question)
  return new Set([
    ...list.filter(row => isWaiting(row) || !row.isReady).map(row => row.id),
    ...(asked?.kind === 'task' ? [asked.taskId] : []),
  ])
}

export const mergeDetails = (
  held: Record<string, TaskDetail>,
  fresh: Record<string, TaskDetail>,
  needed: Set<string>,
): Record<string, TaskDetail> =>
  Object.fromEntries(
    [...needed].flatMap(id => {
      const old = held[id]
      const got = fresh[id]
      const kept =
        old && got && old.updatedAt > got.updatedAt ? old : (got ?? old)
      return kept ? [[id, kept]] : []
    }),
  )

const syncDetails = async (
  $: EngineInterface,
  fresh: Record<string, TaskDetail> = {},
): Promise<void> => {
  const list = (await read($, rows)) ?? []
  const known = await read($, details)
  for (const id of await neededIds($)) {
    if (fresh[id]) continue
    const row = list.find(one => one.id === id)
    const held = known[id]
    if (!held || (row && held.updatedAt !== row.updatedAt)) {
      const got = await readDetail($, id)
      if (got) fresh[id] = got
    }
  }
  const needed = await neededIds($)
  await update($, details, all => mergeDetails(all, fresh, needed))
}

export const pagePaths = (
  home: string,
  repo: string,
  sid: string,
): PagePaths | null => {
  const prefix = `${home}/git/`
  if (!repo.startsWith(prefix)) return null
  const dir = `${repo}/.agents/${PAGES}`
  return {
    dir,
    file: `${dir}/${sid}.md`,
    url: `file://${prefix}agent-state/${repo.slice(prefix.length)}/${PAGES}/${sid}.md`,
    repo: repo.slice(prefix.length),
  }
}

export const sessionName = (sid: string, lines: string): string => {
  let custom: string | undefined
  let ai: string | undefined
  for (const line of lines.split('\n')) {
    let entry: { type?: string; customTitle?: string; aiTitle?: string }
    try {
      entry = JSON.parse(line)
    } catch {
      continue
    }
    if (entry.type === 'custom-title' && entry.customTitle)
      custom = entry.customTitle
    if (entry.type === 'ai-title' && entry.aiTitle) ai = entry.aiTitle
  }
  return custom ?? ai ?? `session ${sid.slice(0, 8)}`
}

const readName = async ($: EngineInterface, sid: string): Promise<string> => {
  const { transcriptPath } = await $.session.info()
  if (transcriptPath === '') return sessionName(sid, '')
  const run = await $.process.run([
    'grep',
    '-E',
    '^\\{"type":"(custom-title|ai-title)"',
    transcriptPath,
  ])
  return sessionName(sid, run.stdout)
}

let page: PagePaths | null = null
let current: {
  sid: string
  stream: ReturnType<EngineInterface['process']['spawn']>
} | null = null
let tick: Timer | null = null

const toRow = (task: Record<string, unknown>): TaskRow => ({
  id: String(task.id),
  title: String(task.title),
  status: String(task.status),
  isReady: task.isReady !== false,
  updatedAt: String(task.updatedAt),
})

const startWatch = ($: EngineInterface, sid: string): void => {
  if (current?.sid === sid) return
  const old = current
  const stream = $.process.spawn({
    argv: [
      'backlog',
      'task',
      'list',
      '-a',
      `@${sid}`,
      '--exclude-status',
      'done,blocked',
      '--json',
      '--watch',
    ],
  })
  current = { sid, stream }
  stream.result.catch(() => undefined)
  void old?.stream.return({ code: null, signal: null }).catch(() => undefined)
  void (async () => {
    await update($, watch, () => 'running')
    try {
      let buffer = ''
      for await (const piece of stream) {
        if (!('text' in piece) || piece.stream !== 'stdout') continue
        const split = splitJsonValues(buffer + piece.text)
        buffer = split.rest
        for (const value of split.values) {
          const list = value as { kind?: string; tasks?: unknown[] }
          if (list.kind !== 'task-list') continue
          const next = (list.tasks ?? []).map(task =>
            toRow(task as Record<string, unknown>),
          )
          if (current?.stream !== stream) break
          await update($, rows, () => next)
          await syncDetails($)
          await syncPage($)
        }
      }
    } finally {
      if (current?.stream === stream) {
        await update($, watch, () => 'ended')
        await syncPage($)
      }
    }
  })()
}

let written: string | null = null
let name = ''

const syncPage = async ($: EngineInterface): Promise<void> => {
  if (page === null) return
  const text = renderPage(`${page.repo} · ${name}`, await readView($))
  if (text === written) return
  written = text
  await $.fs.write(`${page.dir}/.gitignore`, '*\n')
  await $.fs.write(page.file, text)
}

const setRunning = async (
  $: EngineInterface,
  agentId: string | undefined,
  isRunning: boolean,
) => {
  if (agentId === undefined) return
  await update($, agents, all => {
    const run = all[agentId]
    return run ? { ...all, [agentId]: { ...run, isRunning } } : all
  })
}

export const register: Register = on => {
  on('session.start', async ($, e, next) => {
    const started = await next(e)
    const sid = await $.session.id()
    const home = await $.env.get('HOME')
    const repo = await $.env.get('CLAUDE_SANDBOX')
    page = home && repo ? pagePaths(home, repo, sid) : null
    written = null
    name = await readName($, sid)
    await $.tool.register({
      name: 'set_question_context',
      description:
        "Pin the request you are making of the user in the session band above the prompt, with a link that opens it in the Markdown viewer. For a request about a task, first write its curated summary into the task's Implementation Notes (`backlog task edit <id> --notes`), then pass `task`. Otherwise pass `markdown`. A new pin replaces the current one. An answered AskUserQuestion clears it; after an answer in chat, clear it with `markdown: \"\"`.",
      inputSchema: {
        type: 'object',
        properties: { task: { type: 'string' }, markdown: { type: 'string' } },
      },
      isDeferred: false,
    })
    tick ??= $.clock.every(60_000, () => {
      void (async () => {
        const at = await $.clock.now()
        await update($, now, () => at)
        name = await readName($, await $.session.id())
        await syncPage($)
      })()
    })
    const at = await $.clock.now()
    await update($, now, () => at)
    startWatch($, sid)
    await syncPage($)
    return started
  })

  on('prompt.submit', async ($, e, next) => {
    startWatch($, await $.session.id())
    return next(e)
  })

  on(
    'tool.call',
    { tool: 'mcp__session__set_question_context' },
    async ($, e) => {
      const { task, markdown } = e as unknown as QuestionContextInput
      if ((task === undefined) === (markdown === undefined))
        return { deny: 'Give exactly one of task or markdown.' }
      const askedAt = await $.clock.now()
      if (markdown === '' || task === undefined) {
        await update($, question, () =>
          markdown === ''
            ? null
            : { kind: 'text', markdown: markdown ?? '', askedAt },
        )
        await syncPage($)
        return { result: markdown === '' ? 'Cleared.' : 'Pinned.' }
      }
      const taskId = task.toUpperCase()
      const got = await readDetail($, taskId)
      await update($, question, () => ({ kind: 'task', taskId, askedAt }))
      await syncDetails($, got ? { [taskId]: got } : {})
      await syncPage($)
      return {
        result:
          got === null || got.notes === null
            ? 'Pinned. The task has no Implementation Notes yet.'
            : 'Pinned.',
      }
    },
  )

  on('tool.call', { tool: 'AskUserQuestion' }, async ($, e, next) => {
    const r = await next(e)
    if (r.deny !== undefined || r.isError) return r
    const out = r.result
    const isAnswered =
      !out.afkTimeoutMs &&
      !out.followUp &&
      (Object.keys(out.answers).length > 0 || !!out.response)
    if (isAnswered) {
      await update($, question, () => null)
      await syncPage($)
    }
    return r
  })

  on('agent.spawn', async ($, e, next) => {
    const r = await next(e)
    const parsed = agentLabel(e.description, e.subagentType)
    if (r.agentId && parsed) {
      const agentId = r.agentId
      await update($, agents, all => ({
        ...all,
        [agentId]: { ...parsed, type: e.subagentType, isRunning: true },
      }))
      await syncPage($)
    }
    return r
  })

  on('turn.start', async ($, e, next) => {
    const id = e.agentId
    if (id !== undefined && !(await read($, agents))[id]) {
      const info = (await $.agent.list()).find(one => one.id === id)
      const parsed = info && agentLabel(info.description, info.type)
      if (info && parsed)
        await update($, agents, all => ({
          ...all,
          [id]: { ...parsed, type: info.type, isRunning: true },
        }))
    }
    await setRunning($, e.agentId, true)
    await syncPage($)
    return next(e)
  })

  on('turn.complete', async ($, e, next) => {
    const done = await next(e)
    await setRunning($, e.agentId, false)
    await syncPage($)
    return done
  })

  on('ui.render', { component: 'AbovePrompt' }, async ($, e, next) => {
    if (e.props.hasSurvey) return next(e)
    const { Box, Text, Link } = $.ui.resolve(e)
    const columns = e.props.bodyColumns
    const view = await readView($)
    const { asked, list, at, state } = view
    if (asked === null && list === null && state !== 'ended') return next(e)

    const lines = asked === null ? null : questionLines(asked, list, at)

    return (
      <Box flexDirection="column">
        {lines !== null && <Text bold>{lines.head}</Text>}
        {lines?.task != null && <Text>{clip(lines.task, columns)}</Text>}
        <Box flexDirection="row">
          <Text>{taskSummary(list, state)}</Text>
          <Text> · </Text>
          {page === null ? (
            <Text dimColor>no page</Text>
          ) : (
            <Link href={page.url} label="open page" />
          )}
        </Box>
      </Box>
    )
  })

  on('ui.render', { component: 'AskUserQuestion' }, async ($, e, next) => {
    const dialog = await next(e)
    const asked = await read($, question)
    if (asked === null) return dialog
    const { Box, Text, Link } = $.ui.resolve(e)
    const lines = questionLines(asked, await read($, rows), await read($, now))
    return (
      <Box flexDirection="column">
        <Text bold>
          {lines.head}
          {' · '}
          {page === null ? (
            <Text dimColor>no page</Text>
          ) : (
            <Link href={page.url} label="open page" />
          )}
        </Text>
        {lines.task !== null && <Text>{lines.task}</Text>}
        {dialog}
      </Box>
    )
  })
}
