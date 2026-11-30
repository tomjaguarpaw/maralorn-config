import { expect, test } from 'claude-code/testing'

import {
  agentLabel,
  mergeDetails,
  pagePaths,
  questionLines,
  renderPage,
  sessionName,
  short,
  splitJsonValues,
  taskSummary,
  waited,
} from './register'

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
  details: 'details-3',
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
    'not updating',
  ]) {
    const pattern = new RegExp(text)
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

test('the band draws a text question without a task line', async ($, on) => {
  on(
    'state.get',
    seeded({
      question: { kind: 'text', markdown: 'plan body', askedAt: 0 },
      now: 120_000,
    }),
  )
  const ui = await $.ui.mount({ ...BAND, surface: 'terminal' })
  expect(await texts(ui)).toEqual(['Question'])
  expect(await ui.find({ type: 'Markdown' })).toBeFalsy()
  await ui.unmount()
})

test('the band draws a task question with its head', async ($, on) => {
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
  const ui = await $.ui.mount({ ...BAND, surface: 'terminal' })
  expect(await ui.find({ type: 'Text', text: /^T1 /i })).toBeTruthy()
  await ui.unmount()
})

test('the band sums the tasks up by status', async ($, on) => {
  on(
    'state.get',
    seeded({
      rows: [
        row('TASK-2', 'plan-signoff'),
        row('TASK-3', 'approved', { isReady: false }),
      ],
      now: Date.parse('2026-01-01T02:00:00Z'),
      watch: 'ended',
    }),
  )
  const ui = await $.ui.mount({ ...BAND, surface: 'terminal' })
  expect(await texts(ui)).toEqual(['not updating'])
  expect((await ui.find({ type: 'Text', text: /tasks/ }))?.text).toBe(
    '2 tasks · 1 sign-off, 1 approved · not updating',
  )
  expect(await ui.find({ type: 'Text', text: /^T2 / })).toBeFalsy()
  await ui.unmount()
})

test('a running watch with no tasks says so', async ($, on) => {
  on('state.get', seeded({ rows: [], watch: 'running' }))
  const live = await $.ui.mount({ ...BAND, surface: 'terminal' })
  expect(await texts(live)).toEqual([])
  expect(await live.find({ type: 'Text', text: /^No tasks$/ })).toBeTruthy()
  await live.unmount()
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
  on('ui.render', ($, e) => {
    const { Text } = $.ui.resolve(e)
    return <Text>engine</Text>
  })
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

  const pinned = await $.ui.mount({ ...BAND, surface: 'terminal' })
  expect(await pinned.find({ type: 'Text', text: /Question/ })).toBeTruthy()
  await pinned.unmount()

  await $.tool.call({ tool: 'AskUserQuestion', questions: [] } as never)
  const cleared = await $.ui.mount({ ...BAND, surface: 'terminal' })
  expect(await cleared.find({ type: 'Text', text: /Question/ })).toBeFalsy()
  await cleared.unmount()
  expect((await pin({ markdown: '' })).result).toMatch(/^Cleared\./)
})

test('a dismissed question keeps the pin', async ($, on) => {
  on('clock.now', () => ({ value: 0 }))
  on('tool.call', () => ({ result: { questions: [], answers: {} } }) as never)
  await call($ as never)({ markdown: 'pinned text' })
  await $.tool.call({ tool: 'AskUserQuestion', questions: [] } as never)
  const ui = await $.ui.mount({ ...BAND, surface: 'terminal' })
  expect(await ui.find({ type: 'Text', text: /Question/ })).toBeTruthy()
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
  const ui = await $.ui.mount({ ...BAND, surface: 'terminal' })
  expect(await ui.find({ type: 'Text', text: /Question/ })).toBeTruthy()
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

const detail = (updatedAt: string, blocker: string) => ({
  updatedAt,
  title: 'title',
  notes: null,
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

test('sessionName prefers the last custom title, then the last AI title, then the short id', () => {
  const ai = (t: string) => `{"type":"ai-title","aiTitle":"${t}"}\n`
  const custom = (t: string) => `{"type":"custom-title","customTitle":"${t}"}\n`
  expect(sessionName('cf987278-c956', '')).toBe('session cf987278')
  expect(sessionName('s', ai('One') + ai('Two'))).toBe('Two')
  expect(sessionName('s', custom('Mine') + ai('Auto'))).toBe('Mine')
  expect(sessionName('s', custom('Old') + custom('New'))).toBe('New')
  expect(sessionName('s', ai('One') + '{"type":"ai-title","aiT')).toBe('One')
})

test('pagePaths maps the sandbox repo to the host store', () => {
  expect(pagePaths('/home/u', '/home/u/git/config', 's1')).toEqual({
    dir: '/home/u/git/config/.agents/session-pages',
    file: '/home/u/git/config/.agents/session-pages/s1.md',
    url: 'file:///home/u/git/agent-state/config/session-pages/s1.md',
    repo: 'config',
  })
  expect(pagePaths('/home/u', '/srv/config', 's1')).toBeNull()
})

const pinning = async (
  $: never,
  on: (name: string, handler: (...args: never[]) => unknown) => void,
  options: {
    notes?: string | null
    seed?: Record<string, unknown>
    answered?: boolean
    titles?: string
  } = {},
) => {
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
  on('session.info', (() => ({
    value: { transcriptPath: '/t/s1.jsonl' },
  })) as never)
  on('process.run', ((_: unknown, e: { argv: readonly string[] }) => {
    if (e.argv[0] === 'grep')
      return {
        value: {
          exitCode: options.titles === undefined ? 1 : 0,
          stdout: options.titles ?? '',
          stderr: '',
        },
      }
    return {
      value: {
        exitCode: 0,
        stdout: JSON.stringify({
          task: {
            title: 'title TASK-1',
            updatedAt: '2026-01-01T00:00:00Z',
            implementationNotes:
              options.notes === undefined ? 'fresh' : options.notes,
          },
        }),
        stderr: '',
      },
    }
  }) as never)
  on('tool.register', (() => ({ value: undefined })) as never)
  on('tool.call', (() => ({
    result: { questions: [], answers: { q: 'a' } },
  })) as never)
  on('session.start', (() => ({ cwd: '/' })) as never)
  await (
    $ as { session: { start: (e: never) => Promise<unknown> } }
  ).session.start({ cwd: '/' } as never)
  return { writes, store: s }
}

test('pinning a task writes its notes', async ($, on) => {
  const { writes, store } = await pinning($ as never, on as never)
  expect((await call($ as never)({ task: 'TASK-1' })).result).toBe('Pinned.')
  expect(writes).toContainEqual({
    path: '/home/u/git/config/.agents/session-pages/.gitignore',
    text: '*\n',
  })
  expect(writes.at(-1)?.path).toBe(
    '/home/u/git/config/.agents/session-pages/s1.md',
  )
  expect(writes.at(-1)?.text).toMatch(
    /^### config · session s1\n\n## T1 title TASK-1\n\nfresh\n\n<!--raw-typst #pagebreak\(weak: true\) -->\n\n## Needs you\n\n\| Task \| Title \| State \|\n\|---\|---\|---\|\n\| T1 \| title TASK-1 \| question, waiting <1m \|\n/,
  )
  const held = store.get(undefined, { key: 'details' }) as {
    value: { value: { value: Record<string, unknown> } }
  }
  expect(held.value.value.value['TASK-1']).toMatchObject({
    title: 'title TASK-1',
    notes: 'fresh',
  })
})

test("the page is headed by the session's title", async ($, on) => {
  const { writes } = await pinning($ as never, on as never, {
    titles: '{"type":"custom-title","customTitle":"Coordinator"}\n',
  })
  await call($ as never)({ markdown: 'x' })
  expect(writes.at(-1)?.text).toMatch(/^### config · Coordinator\n/)
})

test('pinning text writes it under the title Question', async ($, on) => {
  const { writes } = await pinning($ as never, on as never)
  expect((await call($ as never)({ markdown: 'plan body' })).result).toBe(
    'Pinned.',
  )
  expect(writes.at(-1)?.text).toMatch(
    /^### config · session s1\n\n## Question\n\nplan body\n/,
  )
})

test('pinning a task without notes writes a placeholder', async ($, on) => {
  const { writes } = await pinning($ as never, on as never, { notes: null })
  expect((await call($ as never)({ task: 'TASK-1' })).result).toBe(
    'Pinned. The task has no Implementation Notes yet.',
  )
  expect(writes.at(-1)?.text).toMatch(
    /^### config · session s1\n\n## T1 title TASK-1\n\n\*No Implementation Notes yet\.\*\n/,
  )
})

test('pinning a task the watch has not listed names it', async ($, on) => {
  const { writes } = await pinning($ as never, on as never, {
    seed: { rows: [] },
  })
  await call($ as never)({ task: 'TASK-1' })
  expect(writes.at(-1)?.text).toMatch(
    /^### config · session s1\n\n## T1 title TASK-1\n\nfresh\n/,
  )
})

test('clearing drops the question from the page', async ($, on) => {
  const { writes } = await pinning($ as never, on as never)
  await call($ as never)({ markdown: 'x' })
  expect(writes.at(-1)?.text).toContain('## Question\n\nx\n')
  expect((await call($ as never)({ markdown: '' })).result).toBe('Cleared.')
  expect(writes.at(-1)?.text).not.toContain('## Question')
})

test('an agent turn rewrites the page', async ($, on) => {
  on('agent.list', () => ({
    value: [
      { id: 'a9', description: 'TASK-3 planner', type: 'planner', status: 'running' },
    ],
  }) as never)
  on('turn.start', (_, e) => ({ turnId: e.turnId }))
  const { writes } = await pinning($ as never, on as never, {
    seed: { rows: [row('TASK-3', 'approved')] },
  })
  await $.turn.start({ agentId: 'a9', turnId: 't1', text: '' })
  expect(writes.at(-1)?.text).toContain(
    '| T3 | title TASK-3 | approved, planner running |\n',
  )
})

test('renderPage lists the heading, question, waiting tasks and the rest', () => {
  const view = {
    asked: { kind: 'text', markdown: 'plan body', askedAt: 0 },
    list: [
      row('TASK-2', 'plan-signoff'),
      row('TASK-3', 'approved', { isReady: false }),
    ],
    known: { 'TASK-3': detail('2026-01-01T00:00:00Z', 'TASK-12') },
    runs: {
      a1: { taskId: 'TASK-3', type: 'planner', label: '', isRunning: true },
    },
    state: 'ended',
    at: Date.parse('2026-01-01T02:00:00Z'),
  } as const
  expect(renderPage('r · session s', view as never)).toBe(
    '### r · session s\n\n## Question\n\nplan body\n\n' +
      '<!--raw-typst #pagebreak(weak: true) -->\n\n' +
      '## Needs you\n\n| Task | Title | State |\n|---|---|---|\n| T2 | title TASK-2 | sign-off, waiting 2h |\n\n' +
      '## Tasks\n\n*Not updating: the backlog watch ended.*\n\n' +
      '| Task | Title | State |\n|---|---|---|\n| T3 | title TASK-3 | approved, blocked on T12, planner running |\n',
  )
  const empty = { ...view, asked: null, known: {}, runs: {}, state: 'running' }
  expect(renderPage('t', { ...empty, list: null } as never)).toBe('### t\n')
  expect(renderPage('t', { ...empty, list: [] } as never)).toBe(
    '### t\n\n## Tasks\n\nNo tasks assigned to this session.\n',
  )
  expect(
    renderPage('t', { ...empty, list: [row('TASK-4', 'new', { title: 'a | b' })] } as never),
  ).toBe(
    '### t\n\n## Tasks\n\n| Task | Title | State |\n|---|---|---|\n| T4 | a \\| b | new |\n',
  )
  const task = { kind: 'task', taskId: 'TASK-1', askedAt: 0 }
  expect(renderPage('t', { ...empty, list: null, asked: task } as never)).toBe(
    '### t\n\n## T1\n\n*No Implementation Notes yet.*\n',
  )
  const edited = {
    ...detail('2026-01-01T00:00:00Z', 'x'),
    title: 'live',
    notes: 'edited',
  }
  expect(
    renderPage('t', {
      ...empty,
      list: null,
      asked: task,
      known: { 'TASK-1': edited },
    } as never),
  ).toBe('### t\n\n## T1 live\n\nedited\n')
})

test('the band yields with nothing to show', async ($, on) => {
  on('ui.render', ($, e) => {
    const { Text } = $.ui.resolve(e)
    return <Text>engine</Text>
  })
  on('state.get', seeded({ now: 0 }))
  const idle = await $.ui.mount({ ...BAND, surface: 'terminal' })
  expect(await idle.find({ type: 'Text', text: /engine/ })).toBeTruthy()
  await idle.unmount()
})

test('the band yields to a survey', async ($, on) => {
  on('ui.render', ($, e) => {
    const { Text } = $.ui.resolve(e)
    return <Text>engine</Text>
  })
  await pinning($ as never, on as never)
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
    href: 'file:///home/u/git/agent-state/config/session-pages/s1.md',
  })
  expect(
    await ui.find({ type: 'Text', text: /T1 title TASK-1, question/ }),
  ).toBeTruthy()
  await ui.unmount()
})

test('the band links the page of a pinned text question', async ($, on) => {
  await pinning($ as never, on as never)
  await call($ as never)({ markdown: 'plan body' })
  const ui = await $.ui.mount({ ...BAND, surface: 'terminal' })
  expect((await ui.find({ type: 'Link' }))?.props).toMatchObject({
    href: 'file:///home/u/git/agent-state/config/session-pages/s1.md',
  })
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
    href: 'file:///home/u/git/agent-state/config/session-pages/s1.md',
  })
  expect(
    await ui.find({ type: 'Text', text: /T1 title TASK-1, question/ }),
  ).toBeTruthy()
  expect((await ui.find({ type: 'Box' }))?.children.at(-1)).toMatchObject({
    type: 'engine',
  })
  await ui.unmount()
})

test('the band shows the question, then the task summary', async ($, on) => {
  await pinning($ as never, on as never, {
    seed: {
      rows: [
        row('TASK-1', 'question'),
        row('TASK-2', 'plan-signoff'),
        row('TASK-3', 'approved'),
      ],
    },
  })
  await call($ as never)({ task: 'TASK-1' })
  const ui = await $.ui.mount({ ...BAND, surface: 'terminal' })
  const shown = (await ui.findAll({ type: 'Text' })).map(one => one.text)
  expect(shown[0]).toMatch(/^Question · /)
  const line = shown.indexOf('T1 title TASK-1, question')
  expect(line).toBeGreaterThan(0)
  const summary = shown.findIndex(text =>
    text.startsWith('3 tasks · 1 question, 1 sign-off, 1 approved'),
  )
  expect(summary).toBeGreaterThan(line)
  expect(shown).not.toContain('Needs you')
  expect(shown).not.toContain('T3 title TASK-3')
  await ui.unmount()
})

test('the band links the page with nothing pinned', async ($, on) => {
  await pinning($ as never, on as never)
  const ui = await $.ui.mount({ ...BAND, surface: 'terminal' })
  expect((await ui.find({ type: 'Link' }))?.props).toMatchObject({
    href: 'file:///home/u/git/agent-state/config/session-pages/s1.md',
  })
  expect(await ui.find({ type: 'Text', text: /^Question/ })).toBeFalsy()
  await ui.unmount()
})

test('taskSummary counts the tasks by status', () => {
  expect(taskSummary(null, 'running')).toBe('Tasks')
  expect(taskSummary([], 'ended')).toBe('No tasks · not updating')
  expect(taskSummary([row('TASK-1', 'question')] as never, 'running')).toBe(
    '1 task · 1 question',
  )
})
