import { expect, test } from 'claude-code/testing'

import { short, splitJsonValues, waited } from './register'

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

const seeded = (values: Record<string, unknown>) => (_: unknown, e: { key: string }) =>
  e.key in values
    ? {
        value: {
          value: { shape: TAGS[e.key], value: values[e.key] },
          version: 1,
        },
      }
    : { value: { value: undefined, version: 0 } }

const texts = async (
  ui: { find: (query: { type: string; text: RegExp }) => Promise<unknown> },
) => {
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
    if (await ui.find({ type: 'Text', text: new RegExp(text.replace(/[()]/g, '\\$&')) })) found.push(text)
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

test('the pane draws a task question with its notes, or says there are none', async ($, on) => {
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

test('the pane draws waiting rows, blockers, running agents and a stale watch', async ($, on) => {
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
  expect((await ui.find({ type: 'Text', text: /waiting/ }))?.text).toContain(
    'T2 (title TASK-2): sign-off, waiting 2h',
  )
  await ui.unmount()
})

test('a running watch with no tasks says so', async ($, on) => {
  on('state.get', seeded({ rows: [], watch: 'running' }))
  const live = await $.ui.mount({ ...PANE, surface: 'terminal' })
  expect(await texts(live)).toEqual([])
  expect(await live.find({ type: 'Text', text: /No tasks assigned/ })).toBeTruthy()
  await live.unmount()
})

let asked: unknown = { questions: [], answers: { q: 'a' } }

test('the tool wants exactly one field, and an answered question clears the pin', async ($, on) => {
  on('tool.call', () => ({ result: asked }) as never)
  const call = (input: Record<string, unknown>) =>
    $.tool.call({ tool: 'mcp__session__set_question_context', ...input } as never)

  expect((await call({})).deny).toBe('Give exactly one of task or markdown.')
  expect((await call({ task: 'TASK-1', markdown: 'x' })).deny).toBe(
    'Give exactly one of task or markdown.',
  )
  expect((await call({ markdown: 'pinned text' })).deny).toBeUndefined()

  const pinned = await $.ui.mount({ ...PANE, surface: 'terminal' })
  expect((await pinned.find({ type: 'Markdown' }))?.text).toBe('pinned text')
  await pinned.unmount()

  await $.tool.call({ tool: 'AskUserQuestion', questions: [] } as never)
  const cleared = await $.ui.mount({ ...PANE, surface: 'terminal' })
  expect(await cleared.find({ type: 'Markdown' })).toBeFalsy()
  await cleared.unmount()
})

test('a dismissed question keeps the pin', async ($, on) => {
  on('tool.call', () => ({ result: asked }) as never)
  asked = { questions: [], answers: {} }
  await $.tool.call({
    tool: 'mcp__session__set_question_context',
    markdown: 'pinned text',
  } as never)
  await $.tool.call({ tool: 'AskUserQuestion', questions: [] } as never)
  const ui = await $.ui.mount({ ...PANE, surface: 'terminal' })
  expect((await ui.find({ type: 'Markdown' }))?.text).toBe('pinned text')
  await ui.unmount()
})

test('a prompt gains the not-on-screen note only while the pane is unplaced', async ($, on) => {
  let panes: unknown[] = []
  on('ui.panes', () => ({ value: panes }) as never)
  on('prompt.submit', (_, e) => ({ text: e.text, context: e.context }))
  const submit = () =>
    $.prompt.submit({ text: 'hi' } as never) as Promise<{
      context?: readonly string[]
    }>

  expect((await submit()).context?.join('')).toContain('not on screen')

  panes = [{ id: 'session', isPlaced: true, title: 'Session' }]
  expect((await submit()).context ?? []).toEqual([])
})
