import { atom, read, update } from 'claude-code'
import type { EngineInterface, Register, Timer } from 'claude-code'

import type {
  ActiveQuestion,
  AgentRun,
  PagePaths,
  QuestionContextInput,
  TaskDetail,
  TaskRow,
} from '../types'

const PAGES = 'session-pages'
const REFRESH = '<meta http-equiv="refresh" content="3">'
const PANE = 'session'
const NOT_ON_SCREEN =
  'The Session pane is not on screen. Until it is, post the context of each question in chat before asking, and report each subagent event and held question in one line, e.g. `T12 (eww bar): explorer done, planner started`.'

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
  { shape: 'details-2' },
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
    head: `Question · ${waited(asked.askedAt, at)} · `,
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

const paneOnScreen = async ($: EngineInterface): Promise<boolean> =>
  (await $.ui.panes()).some(pane => pane.id === PANE && pane.isPlaced)

const readDetail = async (
  $: EngineInterface,
  id: string,
): Promise<{ detail: TaskDetail; notes: string | null } | null> => {
  const run = await $.process.run(['backlog', 'task', 'view', id, '--json'])
  if (run.exitCode !== 0) return null
  const { task } = JSON.parse(run.stdout) as {
    task: {
      updatedAt: string
      implementationNotes: string | null
      readiness?: { blockingDependencies?: string[] }
    }
  }
  return {
    detail: {
      updatedAt: task.updatedAt,
      blockedOn: task.readiness?.blockingDependencies ?? [],
    },
    notes: task.implementationNotes,
  }
}

const neededIds = async ($: EngineInterface): Promise<Set<string>> => {
  const list = (await read($, rows)) ?? []
  return new Set(
    list.filter(row => isWaiting(row) || !row.isReady).map(row => row.id),
  )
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

const syncDetails = async ($: EngineInterface): Promise<void> => {
  const list = (await read($, rows)) ?? []
  const known = await read($, details)
  const fresh: Record<string, TaskDetail> = {}
  for (const id of await neededIds($)) {
    const row = list.find(one => one.id === id)
    const held = known[id]
    if (!held || (row && held.updatedAt !== row.updatedAt)) {
      const got = await readDetail($, id)
      if (got) fresh[id] = got.detail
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
    file: `${dir}/${sid}.html`,
    url: `file://${prefix}agent-state/${repo.slice(prefix.length)}/${PAGES}/${sid}.html`,
  }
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
        }
      }
    } finally {
      if (current?.stream === stream) await update($, watch, () => 'ended')
    }
  })()
}

const renderPage = async (
  $: EngineInterface,
  title: string,
  markdown: string,
): Promise<string | null> => {
  if (page === null) return 'not in a claude-sandbox session'
  const run = await $.process.run(
    [
      'pandoc',
      '--from=gfm',
      '--to=html',
      '--standalone',
      '-M',
      `title=${title}`,
      '-V',
      `header-includes=${REFRESH}`,
    ],
    { stdin: markdown },
  )
  if (run.exitCode !== 0) return run.stderr.trim()
  await $.fs.write(`${page.dir}/.gitignore`, '*\n')
  await $.fs.write(page.file, run.stdout)
  return null
}

const clearPage = ($: EngineInterface) => renderPage($, 'No open question', '')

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
    await $.tool.register({
      name: 'set_question_context',
      description:
        "Pin the question you are about to ask at the top of the Session pane. For a question about a task, first write its curated summary into the task's Implementation Notes (`backlog task edit <id> --notes`), then pass `task`. Otherwise pass `markdown`. It clears when the user answers; `markdown: \"\"` clears it earlier.",
      inputSchema: {
        type: 'object',
        properties: { task: { type: 'string' }, markdown: { type: 'string' } },
      },
      isDeferred: false,
    })
    await $.command.register({
      name: 'session-pane',
      description: 'Open the Session pane',
    })
    if (!(await $.ui.panes()).some(pane => pane.id === PANE))
      void $.ui.open({ id: PANE, title: 'Session' })
    tick ??= $.clock.every(60_000, () => {
      void (async () => {
        const at = await $.clock.now()
        await update($, now, () => at)
      })()
    })
    const at = await $.clock.now()
    await update($, now, () => at)
    startWatch($, sid)
    return started
  })

  on('command.run', { command: 'session-pane' }, async $ => {
    await $.ui.open({ id: PANE, title: 'Session' })
    return { text: 'Session pane opened.' }
  })

  on('prompt.submit', async ($, e, next) => {
    startWatch($, await $.session.id())
    if (await paneOnScreen($)) return next(e)
    return next({ ...e, context: [...(e.context ?? []), NOT_ON_SCREEN] })
  })

  on(
    'tool.call',
    { tool: 'mcp__session__set_question_context' },
    async ($, e) => {
      const { task, markdown } = e as unknown as QuestionContextInput
      if ((task === undefined) === (markdown === undefined))
        return { deny: 'Give exactly one of task or markdown.' }
      const askedAt = await $.clock.now()
      if (markdown === '') {
        await update($, question, () => null)
        const failed = await clearPage($)
        return {
          result: `Cleared.${failed === null ? '' : ` The page did not render: ${failed}`}`,
        }
      }
      const asked: ActiveQuestion =
        task === undefined
          ? { kind: 'text', markdown: markdown ?? '', askedAt }
          : { kind: 'task', taskId: task.toUpperCase(), askedAt }
      await update($, question, () => asked)
      let title = 'Question'
      let body = asked.kind === 'text' ? asked.markdown : ''
      let hasNotes = true
      if (asked.kind === 'task') {
        const got = await readDetail($, asked.taskId)
        const notes = got?.notes ?? null
        const askedRow = ((await read($, rows)) ?? []).find(
          one => one.id === asked.taskId,
        )
        title = askedRow
          ? `${short(asked.taskId)} ${askedRow.title}`
          : short(asked.taskId)
        hasNotes = notes !== null
        body = notes ?? '*No Implementation Notes yet.*'
      }
      const failed = await renderPage($, title, body)
      return {
        result: `${hasNotes ? 'Pinned.' : 'Pinned. The task has no Implementation Notes yet.'}${
          failed === null ? '' : ` The page did not render: ${failed}`
        }`,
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
      await clearPage($)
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
    return next(e)
  })

  on('turn.complete', async ($, e, next) => {
    const done = await next(e)
    await setRunning($, e.agentId, false)
    return done
  })

  on('ui.render', { component: 'Pane', requestId: PANE }, async ($, e) => {
    const { Box, Text, Markdown } = $.ui.resolve(e)
    const columns = e.props.bodyColumns
    const asked = await read($, question)
    const list = await read($, rows)
    const known = await read($, details)
    const runs = await read($, agents)
    const at = await read($, now)
    const state = await read($, watch)

    const waiting = (list ?? []).filter(isWaiting)
    const heldTask = asked?.kind === 'task' ? asked.taskId : null
    const others = waiting.filter(row => row.id !== heldTask)
    const askedRow = list?.find(row => row.id === heldTask)

    const work = (row: TaskRow): string => {
      const mine = Object.values(runs).filter(run => run.taskId === row.id)
      const running = mine.filter(run => run.isRunning)
      if (running.length > 0)
        return running
          .map(
            run => `, ${run.type}${run.label ? ` ${run.label}` : ''} running`,
          )
          .join('')
      const last = mine[mine.length - 1]
      return last ? `, ${last.type} done` : ''
    }
    const head = (row: TaskRow): string => `${short(row.id)} ${row.title}`
    const detail = (row: TaskRow): string => {
      const blocked = known[row.id]?.blockedOn ?? []
      return `  ${statusWord(row.status)}${
        blocked.length > 0
          ? `, blocked on ${blocked.map(short).join(', ')}`
          : ''
      }${work(row)}`
    }
    const rest = (list ?? []).filter(row => !waiting.includes(row))

    return (
      <Box flexDirection="column">
        {(asked || waiting.length > 0) && (
          <Box flexDirection="column">
            <Text bold>Needs you</Text>
            {asked && (
              <Text bold>
                {clip(`Question · ${waited(asked.askedAt, at)}`, columns)}
              </Text>
            )}
            {asked?.kind === 'text' && <Markdown text={asked.markdown} />}
            {asked?.kind === 'task' && (
              <Box flexDirection="column">
                <Text>
                  {clip(
                    askedRow ? head(askedRow) : short(asked.taskId),
                    columns,
                  )}
                </Text>
                {askedRow && (
                  <Text>
                    {clip(`  ${statusWord(askedRow.status)}`, columns)}
                  </Text>
                )}
              </Box>
            )}
            {others.map(row => (
              <Box flexDirection="column">
                <Text>{clip(head(row), columns)}</Text>
                <Text>
                  {clip(
                    `  ${statusWord(row.status)}, waiting ${waited(Date.parse(row.updatedAt), at)}`,
                    columns,
                  )}
                </Text>
              </Box>
            ))}
          </Box>
        )}
        {(list !== null || state === 'ended') && (
          <Box flexDirection="column">
            <Box flexDirection="row">
              <Text bold>Tasks</Text>
              {state === 'ended' && (
                <Text dimColor> · not updating (backlog watch ended)</Text>
              )}
            </Box>
            {list?.length === 0 && (
              <Text dimColor>No tasks assigned to this session</Text>
            )}
            {rest.map(row => (
              <Box flexDirection="column">
                <Text>{clip(head(row), columns)}</Text>
                <Text>{clip(detail(row), columns)}</Text>
              </Box>
            ))}
          </Box>
        )}
      </Box>
    )
  })

  on('ui.render', { component: 'AbovePrompt' }, async ($, e, next) => {
    const asked = await read($, question)
    if (e.props.hasSurvey || asked === null) return next(e)
    const { Box, Text, Link } = $.ui.resolve(e)
    const columns = e.props.bodyColumns
    const list = await read($, rows)
    const lines = questionLines(asked, list, await read($, now))

    return (
      <Box flexDirection="column">
        <Text bold>
          {lines.head}
          {page === null ? (
            <Text dimColor>no page</Text>
          ) : (
            <Link href={page.url} label="open in browser" />
          )}
        </Text>
        {lines.task !== null && <Text>{clip(lines.task, columns)}</Text>}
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
          {page === null ? (
            <Text dimColor>no page</Text>
          ) : (
            <Link href={page.url} label="open in browser" />
          )}
        </Text>
        {lines.task !== null && <Text>{lines.task}</Text>}
        {dialog}
      </Box>
    )
  })
}
