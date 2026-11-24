import { expect, test } from 'claude-code/testing'

import {
  agentLabel,
  mergeDetails,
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
  details: 'details-1',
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
    'No notes yet',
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

test('the pane draws a task question with its notes', async ($, on) => {
  const question = { kind: 'task', taskId: 'TASK-1', askedAt: 0 }
  on(
    'state.get',
    seeded({
      question,
      rows: [row('TASK-1', 'question')],
      details: {
        'TASK-1': {
          updatedAt: '2026-01-01T00:00:00Z',
          notes: 'curated',
          blockedOn: [],
        },
      },
    }),
  )
  const ui = await $.ui.mount({ ...PANE, surface: 'terminal' })
  expect((await ui.find({ type: 'Markdown' }))?.text).toBe('curated')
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
          notes: null,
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

test('a task question without notes says so', async ($, on) => {
  on(
    'state.get',
    seeded({
      question: { kind: 'task', taskId: 'TASK-1', askedAt: 0 },
      rows: [row('TASK-1', 'question')],
      details: {
        'TASK-1': {
          updatedAt: '2026-01-01T00:00:00Z',
          notes: null,
          blockedOn: [],
        },
      },
    }),
  )
  const ui = await $.ui.mount({ ...PANE, surface: 'terminal' })
  expect(await texts(ui)).toContain('No notes yet')
  expect(await ui.find({ type: 'Markdown' })).toBeFalsy()
  await ui.unmount()
})

type ToolCaller = {
  tool: { call: (input: never) => Promise<{ deny?: string; result?: unknown }> }
}

const call =
  ($: ToolCaller) =>
  (input: Record<string, unknown>) =>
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
  expect((await pin({ markdown: '' })).result).toBe('Cleared.')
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

const detail = (updatedAt: string, notes: string) => ({
  updatedAt,
  notes,
  blockedOn: [],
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

test('pinning a task re-reads its notes even when updatedAt is unchanged', async ($, on) => {
  const s = storing({
    rows: [row('TASK-1', 'question')],
    details: {
      'TASK-1': {
        updatedAt: '2026-01-01T00:00:00Z',
        notes: 'stale',
        blockedOn: [],
      },
    },
  })
  on('state.get', s.get)
  on('state.set', s.set)
  on('clock.now', () => ({ value: 0 }))
  on(
    'process.run',
    () =>
      ({
        value: {
          exitCode: 0,
          stdout: JSON.stringify({
            task: {
              updatedAt: '2026-01-01T00:00:00Z',
              implementationNotes: 'fresh',
              readiness: { blockingDependencies: [] },
            },
          }),
          stderr: '',
        },
      }) as never,
  )
  expect((await call($ as never)({ task: 'TASK-1' })).result).toBe('Pinned.')
  const ui = await $.ui.mount({ ...PANE, surface: 'terminal' })
  expect((await ui.find({ type: 'Markdown' }))?.text).toBe('fresh')
  await ui.unmount()
})
