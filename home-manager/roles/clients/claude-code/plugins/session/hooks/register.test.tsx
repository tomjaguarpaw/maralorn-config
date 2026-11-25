import { expect, test } from 'claude-code/testing'

import {
  agentLabel,
  mergeDetails,
  pagePaths,
  questionLines,
  short,
  splitJsonValues,
  waited,
} from './register'

const PANE = {
  plugin: 'session',
  component: 'Pane',
  requestId: 'session',
  props: {
    title: 'Session',
    isFocused: false,
    bodyColumns: 80,
    placement: 'dock',
    scroll: { offset: 0, bodyRows: 20 },
    view: {},
  },
} as const

const BAND = {
  plugin: 'session',
  component: 'AbovePrompt',
  props: {
    hasSurvey: false,
    isWorking: false,
    maxRows: 10,
    bodyColumns: 80,
    scroll: { offset: 0, bodyRows: 10 },
    view: {},
  },
} as const

const DIALOG = {
  plugin: 'session',
  component: 'AskUserQuestion',
  props: { tool: 'AskUserQuestion', questions: [] as unknown[] },
} as const

const ENGINE = { type: 'engine', ref: 0 }

const row = (id: string, status: string, extra = {}) => ({
  id,
  title: `title ${id}`,
  status,
  isReady: true,
  updatedAt: '2026-01-01T00:00:00Z',
  ...extra,
})

const TAGS: Record<string, string> = {
  question: 'question-1',
  agents: 'agents-1',
  rows: 'rows-2',
  details: 'details-2',
  now: 'now-1',
  watch: 'watch-1',
}

const seeded =
  (values: Record<string, unknown>) => (_: unknown, e: { key: string }) =>
    e.key in values
      ? {
          value: {
            value: { shape: TAGS[e.key], value: values[e.key] },
            version: 1,
          },
        }
      : { value: { value: undefined, version: 0 } }

const storing = (seed: Record<string, unknown>) => {
  const store: Record<string, { value: unknown; version: number }> =
    Object.fromEntries(
      Object.entries(seed).map(([key, value]) => [
        key,
        { value: { shape: TAGS[key], value }, version: 1 },
      ]),
    )
  return {
    get: (_: unknown, e: { key: string }) => ({
      value: store[e.key] ?? { value: undefined, version: 0 },
    }),
    set: (_: unknown, e: { key: string; value: unknown }) => {
      const version = (store[e.key]?.version ?? 0) + 1
      store[e.key] = { value: e.value, version }
      return { value: { isSet: true, version } } as never
    },
  }
}

const texts = async (ui: {
  find: (query: { type: string; text: RegExp }) => Promise<unknown>
}) => {
  const found: string[] = []
  for (const text of [
    'Needs you',
    'Question',
    'waiting',
    'blocked on T12',
    'planner running',
    'not updating (backlog watch ended)',
  ]) {
    const pattern = new RegExp(text.replace(/[()]/g, '\\$&'))
    if (await ui.find({ type: 'Text', text: pattern })) found.push(text)
  }
  return found
}

test('splitJsonValues handles chunk boundaries, braces in strings and two values', () => {
  const whole = '{"a": "}{", "b": {"c": 1}}\n{"d": "\\"}"}'
  const first = splitJsonValues(whole.slice(0, 10))
  expect(first.values).toEqual([])
  const second = splitJsonValues(first.rest + whole.slice(10))
  expect(second.values).toEqual([{ a: '}{', b: { c: 1 } }, { d: '"}' }])
  expect(second.rest).toBe('')
  expect(splitJsonValues('{"a": 1}\n{"b"').rest).toBe('{"b"')
})

test('waited and short', () => {
  expect(waited(0, 59_999)).toBe('<1m')
  expect(waited(0, 60_000)).toBe('1m')
  expect(waited(0, 59 * 60_000)).toBe('59m')
  expect(waited(0, 60 * 60_000)).toBe('1h')
  expect(waited(0, 24 * 3_600_000)).toBe('1d')
  expect(short('TASK-300')).toBe('T300')
})

test('the pane draws a text question', async ($, on) => {
  on(
    'state.get',
    seeded({
      question: { kind: 'text', markdown: 'plan body', askedAt: 0 },
      now: 120_000,
    }),
  )
  const ui = await $.ui.mount({ ...PANE, surface: 'terminal' })
  expect(await texts(ui)).toEqual(['Needs you', 'Question'])
  expect((await ui.find({ type: 'Markdown' }))?.text).toBe('plan body')
  await ui.unmount()
})

test('the pane draws a task question with its head', async ($, on) => {
  const question = { kind: 'task', taskId: 'TASK-1', askedAt: 0 }
  on(
    'state.get',
    seeded({
      question,
      rows: [row('TASK-1', 'question')],
      details: {
        'TASK-1': {
          updatedAt: '2026-01-01T00:00:00Z',
          blockedOn: [],
        },
      },
    }),
  )
  const ui = await $.ui.mount({ ...PANE, surface: 'terminal' })
  expect(await ui.find({ type: 'Text', text: /^T1 /i })).toBeTruthy()
  expect(await ui.find({ type: 'Markdown' })).toBeFalsy()
  await ui.unmount()
})

test('the pane draws waiting rows, blockers, agents, a stale watch', async ($, on) => {
  on(
    'state.get',
    seeded({
      rows: [
        row('TASK-2', 'plan-signoff'),
        row('TASK-3', 'approved', { isReady: false }),
      ],
      details: {
        'TASK-3': {
          updatedAt: '2026-01-01T00:00:00Z',
          blockedOn: ['TASK-12'],
        },
      },
      agents: {
        a1: { taskId: 'TASK-3', type: 'planner', label: '', isRunning: true },
      },
      now: Date.parse('2026-01-01T02:00:00Z'),
      watch: 'ended',
    }),
  )
  const ui = await $.ui.mount({ ...PANE, surface: 'terminal' })
  expect(await texts(ui)).toEqual([
    'Needs you',
    'waiting',
    'blocked on T12',
    'planner running',
    'not updating (backlog watch ended)',
  ])
  expect((await ui.find({ type: 'Text', text: /waiting/ }))?.text).toBe(
    '  sign-off, waiting 2h',
  )
  expect((await ui.find({ type: 'Text', text: /^T2 / }))?.text).toBe(
    'T2 title TASK-2',
  )
  expect((await ui.find({ type: 'Text', text: /blocked on/ }))?.text).toBe(
    '  approved, blocked on T12, planner running',
  )
  expect((await ui.find({ type: 'Text', text: /^T3 / }))?.text).toBe(
    'T3 title TASK-3',
  )
  expect(await ui.find({ type: 'Text', text: /\(title/ })).toBeFalsy()
  await ui.unmount()
})

test('a running watch with no tasks says so', async ($, on) => {
  on('state.get', seeded({ rows: [], watch: 'running' }))
  const live = await $.ui.mount({ ...PANE, surface: 'terminal' })
  expect(await texts(live)).toEqual([])
  expect(
    await live.find({ type: 'Text', text: /No tasks assigned/ }),
  ).toBeTruthy()
  await live.unmount()
})

type ToolCaller = {
  tool: { call: (input: never) => Promise<{ deny?: string; result?: unknown }> }
}

const call = ($: ToolCaller) => (input: Record<string, unknown>) =>
  $.tool.call({
    tool: 'mcp__session__set_question_context',
    ...input,
  } as never)

test('the tool wants exactly one field, and an answered question clears the pin', async ($, on) => {
  on('clock.now', () => ({ value: 0 }))
  on(
    'tool.call',
    () => ({ result: { questions: [], answers: { q: 'a' } } }) as never,
  )
  const pin = call($ as never)

  expect((await pin({})).deny).toBe('Give exactly one of task or markdown.')
  expect((await pin({ task: 'TASK-1', markdown: 'x' })).deny).toBe(
    'Give exactly one of task or markdown.',
  )
  expect((await pin({ markdown: 'pinned text' })).deny).toBeUndefined()

  const pinned = await $.ui.mount({ ...PANE, surface: 'terminal' })
  expect((await pinned.find({ type: 'Markdown' }))?.text).toBe('pinned text')
  await pinned.unmount()

  await $.tool.call({ tool: 'AskUserQuestion', questions: [] } as never)
  const cleared = await $.ui.mount({ ...PANE, surface: 'terminal' })
  expect(await cleared.find({ type: 'Markdown' })).toBeFalsy()
  await cleared.unmount()
  expect((await pin({ markdown: '' })).result).toMatch(/^Cleared\./)
})

test('a dismissed question keeps the pin', async ($, on) => {
  on('clock.now', () => ({ value: 0 }))
  on('tool.call', () => ({ result: { questions: [], answers: {} } }) as never)
  await call($ as never)({ markdown: 'pinned text' })
  await $.tool.call({ tool: 'AskUserQuestion', questions: [] } as never)
  const ui = await $.ui.mount({ ...PANE, surface: 'terminal' })
  expect((await ui.find({ type: 'Markdown' }))?.text).toBe('pinned text')
  await ui.unmount()
})

test('an errored question keeps the pin', async ($, on) => {
  on('clock.now', () => ({ value: 0 }))
  on(
    'tool.call',
    () =>
      ({
        isError: true,
        result: { questions: [], answers: { q: 'a' } },
      }) as never,
  )
  await call($ as never)({ markdown: 'pinned text' })
  await $.tool.call({ tool: 'AskUserQuestion', questions: [] } as never)
  const ui = await $.ui.mount({ ...PANE, surface: 'terminal' })
  expect((await ui.find({ type: 'Markdown' }))?.text).toBe('pinned text')
  await ui.unmount()
})

test('agentLabel strips the repeated type word and needs a task id', () => {
  expect(agentLabel('TASK-7 editor step 2', 'editor')).toEqual({
    taskId: 'TASK-7',
    label: 'step 2',
  })
  expect(agentLabel('task-7 Planner', 'planner')).toEqual({
    taskId: 'TASK-7',
    label: '',
  })
  expect(agentLabel('TASK-7 step 2', 'editor')).toEqual({
    taskId: 'TASK-7',
    label: 'step 2',
  })
  expect(agentLabel('no id here', 'editor')).toBeNull()
})

test('a resumed agent the mod never saw shows as running', async ($, on) => {
  const s = storing({ rows: [row('TASK-3', 'approved', { isReady: false })] })
  on('state.get', s.get)
  on('state.set', s.set)
  on(
    'agent.list',
    () =>
      ({
        value: [
          {
            id: 'a9',
            description: 'TASK-3 planner',
            type: 'planner',
            status: 'running',
          },
        ],
      }) as never,
  )
  on('turn.start', (_, e) => ({ turnId: e.turnId }))
  await $.turn.start({ agentId: 'a9', turnId: 't1', text: '' })
  const ui = await $.ui.mount({ ...PANE, surface: 'terminal' })
  expect(await texts(ui)).toContain('planner running')
  await ui.unmount()
})

test('a prompt gains the not-on-screen note only while unplaced', async ($, on) => {
  let panes: unknown[] = []
  on('ui.panes', () => ({ value: panes }) as never)
  on('session.id', () => ({ value: 'sid' }))
  on('process.spawn', async function* () {
    return { value: { code: 0, signal: null } } as never
  })
  on('prompt.submit', (_, e) => ({ text: e.text, context: e.context }))
  const submit = () =>
    $.prompt.submit({ text: 'hi' } as never) as Promise<{
      context?: readonly string[]
    }>

  expect((await submit()).context?.join('')).toContain('not on screen')

  panes = [{ id: 'session', isPlaced: true, title: 'Session' }]
  expect((await submit()).context ?? []).toEqual([])
})

const detail = (updatedAt: string, blocker: string) => ({
  updatedAt,
  blockedOn: [blocker],
})

test('mergeDetails keeps the newer detail and prunes', () => {
  const early = '2026-01-01T00:00:00Z'
  const late = '2026-01-01T01:00:00Z'
  const needed = new Set(['A', 'B', 'C', 'D'])
  const merged = mergeDetails(
    {
      A: detail(late, 'held'),
      B: detail(early, 'held'),
      C: detail(early, 'held'),
      X: detail(early, 'held'),
    },
    {
      A: detail(early, 'fresh'),
      B: detail(late, 'fresh'),
      C: detail(early, 'fresh'),
    },
    needed,
  )
  expect(merged).toEqual({
    A: detail(late, 'held'),
    B: detail(late, 'fresh'),
    C: detail(early, 'fresh'),
  })
})

test('pagePaths maps the sandbox repo to the host store', () => {
  expect(pagePaths('/home/u', '/home/u/git/config', 's1')).toEqual({
    dir: '/home/u/git/config/.agents/session-pages',
    file: '/home/u/git/config/.agents/session-pages/s1.html',
    url: 'file:///home/u/git/agent-state/config/session-pages/s1.html',
  })
  expect(pagePaths('/home/u', '/srv/config', 's1')).toBeNull()
})

type Pandoc = { argv: readonly string[]; stdin: string | undefined }

const pinning = async (
  $: never,
  on: (name: string, handler: (...args: never[]) => unknown) => void,
  options: {
    notes?: string | null
    pandocExit?: number
    seed?: Record<string, unknown>
    answered?: boolean
  } = {},
) => {
  const pandoc: Pandoc[] = []
  const writes: { path: string; text: string }[] = []
  const s = storing({
    rows: [row('TASK-1', 'question')],
    now: 0,
    ...options.seed,
  })
  on('state.get', s.get as never)
  on('state.set', s.set as never)
  on('clock.now', (() => ({ value: 0 })) as never)
  on('session.id', (() => ({ value: 's1' })) as never)
  on('process.spawn', async function* () {
    return { value: { code: 0, signal: null } } as never
  } as never)
  on('env.get', ((_: unknown, e: { name: string }) => ({
    value: e.name === 'HOME' ? '/home/u' : '/home/u/git/config',
  })) as never)
  on('fs.write', ((_: unknown, e: { path: string; text: string }) => {
    writes.push(e)
    return { value: undefined }
  }) as never)
  on('process.run', ((
    _: unknown,
    e: { argv: readonly string[]; init?: { stdin?: string } },
  ) => {
    if (e.argv[0] === 'pandoc') {
      pandoc.push({ argv: e.argv, stdin: e.init?.stdin })
      return {
        value: {
          exitCode: options.pandocExit ?? 0,
          stdout: '<html>',
          stderr: 'boom',
        },
      }
    }
    return {
      value: {
        exitCode: 0,
        stdout: JSON.stringify({
          task: {
            updatedAt: '2026-01-01T00:00:00Z',
            implementationNotes:
              options.notes === undefined ? 'fresh' : options.notes,
          },
        }),
        stderr: '',
      },
    }
  }) as never)
  on('command.register', (() => ({ value: undefined })) as never)
  on('tool.register', (() => ({ value: undefined })) as never)
  on('tool.call', (() => ({
    result: { questions: [], answers: { q: 'a' } },
  })) as never)
  on('session.start', (() => ({ cwd: '/' })) as never)
  await (
    $ as { session: { start: (e: never) => Promise<unknown> } }
  ).session.start({ cwd: '/' } as never)
  return { pandoc, writes }
}

test('pinning a task renders its notes', async ($, on) => {
  const { pandoc, writes } = await pinning($ as never, on as never)
  expect((await call($ as never)({ task: 'TASK-1' })).result).toBe('Pinned.')
  expect(pandoc).toHaveLength(1)
  expect(pandoc[0]?.stdin).toBe('fresh')
  expect(pandoc[0]?.argv).toContain('title=T1 title TASK-1')
  expect(pandoc[0]?.argv).toContain(
    'header-includes=<meta http-equiv="refresh" content="3">',
  )
  expect(writes).toEqual([
    {
      path: '/home/u/git/config/.agents/session-pages/.gitignore',
      text: '*\n',
    },
    {
      path: '/home/u/git/config/.agents/session-pages/s1.html',
      text: '<html>',
    },
  ])
})

test('pinning text renders it under the title Question', async ($, on) => {
  const { pandoc } = await pinning($ as never, on as never)
  expect((await call($ as never)({ markdown: 'plan body' })).result).toBe(
    'Pinned.',
  )
  expect(pandoc[0]?.stdin).toBe('plan body')
  expect(pandoc[0]?.argv).toContain('title=Question')
})

test('pinning a task without notes renders a placeholder', async ($, on) => {
  const { pandoc } = await pinning($ as never, on as never, { notes: null })
  expect((await call($ as never)({ task: 'TASK-1' })).result).toBe(
    'Pinned. The task has no Implementation Notes yet.',
  )
  expect(pandoc[0]?.stdin).toBe('*No Implementation Notes yet.*')
})

test('a failed render is reported in the result', async ($, on) => {
  await pinning($ as never, on as never, { pandocExit: 1 })
  expect((await call($ as never)({ markdown: 'x' })).result).toBe(
    'Pinned. The page did not render: boom',
  )
})

test('clearing renders the empty page', async ($, on) => {
  const { pandoc, writes } = await pinning($ as never, on as never)
  await call($ as never)({ markdown: 'x' })
  expect((await call($ as never)({ markdown: '' })).result).toBe('Cleared.')
  await $.tool.call({ tool: 'AskUserQuestion', questions: [] } as never)
  const cleared = pandoc.slice(1)
  expect(cleared).toHaveLength(2)
  for (const run of cleared) {
    expect(run.stdin).toBe('')
    expect(run.argv).toContain('title=No open question')
  }
  expect(writes.filter(w => w.path.endsWith('.html'))).toHaveLength(3)
})

test('the band yields with nothing pinned and with a survey', async ($, on) => {
  on('ui.render', ($, e) => {
    const { Text } = $.ui.resolve(e)
    return <Text>engine</Text>
  })
  await pinning($ as never, on as never)
  const idle = await $.ui.mount({ ...BAND, surface: 'terminal' })
  expect(await idle.find({ type: 'Text', text: /engine/ })).toBeTruthy()
  await idle.unmount()

  await call($ as never)({ markdown: 'x' })
  const survey = await $.ui.mount({
    ...BAND,
    props: { ...BAND.props, hasSurvey: true },
    surface: 'terminal',
  })
  expect(await survey.find({ type: 'Text', text: /engine/ })).toBeTruthy()
  await survey.unmount()
})

test('the band links the page of a pinned question', async ($, on) => {
  await pinning($ as never, on as never)
  await call($ as never)({ task: 'TASK-1' })
  const ui = await $.ui.mount({ ...BAND, surface: 'terminal' })
  expect((await ui.find({ type: 'Link' }))?.props).toMatchObject({
    href: 'file:///home/u/git/agent-state/config/session-pages/s1.html',
  })
  expect(
    await ui.find({ type: 'Text', text: /T1 title TASK-1, question/ }),
  ).toBeTruthy()
  await ui.unmount()
})

test('the band says no page outside a claude-sandbox session', async ($, on) => {
  on(
    'state.get',
    seeded({ question: { kind: 'text', markdown: 'x', askedAt: 0 }, now: 0 }),
  )
  const ui = await $.ui.mount({ ...BAND, surface: 'terminal' })
  expect(await ui.find({ type: 'Text', text: /no page/ })).toBeTruthy()
  await ui.unmount()
})

test('questionLines words the pin for the band and the dialog', () => {
  expect(
    questionLines({ kind: 'text', markdown: 'x', askedAt: 0 }, null, 0),
  ).toMatchObject({ head: expect.stringMatching(/^Question · /), task: null })
  const asked = { kind: 'task', taskId: 'TASK-1', askedAt: 0 } as const
  expect(
    questionLines(asked, [row('TASK-1', 'question')] as never, 0).task,
  ).toBe('T1 title TASK-1, question')
  expect(questionLines(asked, [], 0).task).toBe('T1')
})

test('the dialog stays plain with nothing pinned', async ($, on) => {
  on('ui.render', () => ENGINE as never)
  await pinning($ as never, on as never)
  const ui = await $.ui.mount({ ...DIALOG, surface: 'terminal' })
  expect(await ui.find({ type: 'engine' })).toBeTruthy()
  expect(await ui.find({ type: 'Link' })).toBeFalsy()
  await ui.unmount()
})

test('the dialog is framed by the question line and its link', async ($, on) => {
  on('ui.render', () => ENGINE as never)
  await pinning($ as never, on as never)
  await call($ as never)({ task: 'TASK-1' })
  const ui = await $.ui.mount({ ...DIALOG, surface: 'terminal' })
  expect((await ui.find({ type: 'Link' }))?.props).toMatchObject({
    href: 'file:///home/u/git/agent-state/config/session-pages/s1.html',
  })
  expect(
    await ui.find({ type: 'Text', text: /T1 title TASK-1, question/ }),
  ).toBeTruthy()
  expect(await ui.find({ type: 'engine' })).toBeTruthy()
  await ui.unmount()
})
