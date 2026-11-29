# bluefin-reflex

> [!WARNING]
> This guide was written by LLMs for LLMs.

## A guide to `Bluefin.Dialog`

### 1. A dialog is a value, not a running process

A `Dialog e t i o` is a free arrow built from just two instructions (`Bluefin.Dialog.Definition`):

- `Query`: ask the user something and return the answer.
- `Run`: run an effect that turns `i` into `o`.

Nothing runs while you build a dialog; you are writing a description of one. That has two
consequences:

- The whole program can be inspected before it runs. A monad's later steps only exist once earlier
  results are known. An arrow's structure exists up front, including every `case` branch. A test
  can, for example, count the instructions in an entire app and break them down by type, to catch
  accidental blow-up.
- Loops are a node in the program, not Haskell recursion. A loop is built with `unleft` (from the
  `Cochoice` class). That is why the instruction count is finite even for an app that loops
  forever.

**The arrow network of a dialog must be finite.** Never let a dialog call itself, directly or
through a helper, in any branch. The backends walk the whole network, including branches that
are not taken, so a self-referential dialog makes every step take ever longer and never finish.
Use an `unleft`-based loop (section 8) instead.

### 2. Describe what you're asking, not which widget shows it

One `App` runs on different backends:

- `runTermDialog` (terminal): renders the prompt with typst as an inline image, and uses fzf, haskeline and
  `$EDITOR`. `select` shows the message in pages that fit the window (Space/PgDn, PgUp) with its
  options as large typst-rendered buttons below, each showing its key.
- `runDomDialog` (browser): buttons, a filter field, `<input>` and `<textarea>`.
- `runHtmlDialog` (browser): the same widgets as plain HTML forms served by a small web server. All
  browsers share the one running dialog.

So you choose by meaning, and the backend picks the widget:

| Combinator | Use it for       | `opts` type              | Result       |
| ---------- | ---------------- | ------------------------ | ------------ |
| `select`   | a few choices    | `Seq (Text, a)`          | `a`          |
| `search`   | many choices     | `Seq (Text, a)`          | `a`          |
| `text`     | one line of text | `(initial, suggestions)` | `Maybe Text` |
| `editor`   | multi-line text  | `Text`                   | `Text`       |

`text` returns `Nothing` when the user cancels.

The `Input` type links each `opts` type to its result type, so a prompt can't be built with the
wrong options.

Options carry real values, not labels: domain constructors, possibly holding functions. Dispatch
is then an ordinary `case` on a domain type. Entries that only sometimes apply come from list
comprehensions, e.g. `[("Sign", Sign) | not (null unsigned)]`.

### 3. Prompt text is typst markup

`msg` is typst source, so headings, tables, QR codes and PDF page previews are all just markup. If
typst fails, both backends fall back to plain text rather than crash.

Escape anything the user typed (`typstEscape`, `typstLines`; `typstString` inside a typst string
literal). `Bluefin.Dialog` re-exports all three. Build layouts from small `Text` helpers of your
own.

### 4. Prompts can be live: the `*Dyn` variants

`selectDyn`, `searchDyn` and `textDyn` take a `Dynamic t (Prompt opts)`. While the question is on
screen, every update redraws it: the terminal backend cancels the open prompt and redraws, and the
DOM backend rebuilds the widget, and the HTML backend re-renders the page, which open browsers
fetch and swap in. The plain versions are simply `lmap constDyn` over these.
`editor` has no `Dyn` variant.

The usual pattern builds the prompt applicatively from the shared state:

```haskell
choice ← selectDyn ⤙ (mkPrompt <$> env.dataDyn <*> env.yearDyn)
```

A warning disappears from the list as soon as the edit that fixes it lands, with no extra code.
Prefer this to sampling once and building a static prompt.

### 5. Sampling a value vs. carrying it along

- `sampleDyn` reads a `Dynamic`'s current value at the moment that step runs.
  Use it when you need a snapshot to decide what to do next.
- After a write, carry the new value along yourself. A write reaches its `Dynamic` one reflex frame
  later, so sampling right afterwards returns the old value. A sub-dialog that writes should
  return its updated state through the arrow.

### 6. Effects: pick the narrowest combinator

- `effectEff`: a plain Bluefin `Eff` action. This covers almost everything.
- `effectIO io`: a plain `IO` action, given an `IOE` handle.
- `effectIOAsync io`: start a plain `IO` action in the background; its result arrives as a
  `Dynamic t (Maybe o)` for a `*Dyn` prompt (section 4).
- `effectIOLoader io`: build once a `Loader` whose `reload` starts the action in the background and
  returns a transaction that waits for its result, and whose `latest` Dynamic keeps the newest
  result, combining each result with the held one (`const` replaces it), for prompts that show the
  last known data while it reloads.
- `effect`: the general form, with access to the `Build` handle. Use it only when you have to build
  reflex machinery. Its function must work for any backend (the `∀ h` in its type). An app
  typically needs it in one place: the step that builds its reactive network. (`sampleDyn` also
  needs it and is provided by `Bluefin.Dialog`.)

Prefer passing narrow capability handles into sub-dialogs over a raw `IOE`.

### 7. Build the reactive state once, then dialog over it

The top-level shape is:

```haskell
app = load env >>> untilJust step
```

`load` is a single effect that builds the reflex network and returns a record. It holds two kinds
of thing:

- `Dynamic`s for the shared state.
- Trigger functions that change it.

Dialogs never change state directly. They call a trigger, the network updates the `Dynamic`s, and
every live prompt redraws. The data has one owner, and the dialogs only read it or send requests
to change it.

Writes that need approval follow a plan → confirm → submit dialog: plan the changes without
writing anything, show them for confirmation only if something needs approval, then submit all of
them or none.

### 8. Control flow: `proc` notation plus loop combinators

- Branching uses `if`/`case` inside `proc` (the `ArrowChoice` class).
- Loops come from `Control.Arrow.Loop`, which `Bluefin.Dialog` re-exports. They are built on
  `unleft` and need only `Arrow` and `Cochoice`:
  - `untilLeftState :: arr (i, s) (Either o s) → arr (i, s) o` is the core form. It keeps a fixed
    input `i` and a changing state `s`, and repeats until a step returns `Left`.
  - `untilLeft :: arr i (Either o i) → arr i o` feeds each `Right` back in as the next input.
  - `untilJust :: arr i (Maybe o) → arr i o` is the stateless form; inside it, `loopAgain` means
    "go round again" and `loopExit` means "stop".
  - A sub-dialog hands control back to the caller's loop with `loopAgain <<< subDialog ⤙ env`.
- Re-ask until valid: `validatedText ⤙ (question, validate, prefill)` loops until the input
  passes. It shows the error under the question, pre-fills the rejected input, and returns
  `Nothing` if the user cancels.

### 9. Composition: small typed sub-dialogs

Each screen is a `Dialog e t Input Outcome`, and the outcome is a domain type. The caller reads
the outcome instead of looking at shared state. Reusable pieces are ordinary arrows.

One `proc` restriction shapes these signatures. A name bound inside `proc` can't be used to the
left of `⤙`. Anything that comes from the dialog's own flow therefore has to arrive through the
arrow input, usually a tuple; only static values can go in the function arguments. That's why
`validatedText` takes its question, validator and prefill as one tuple.

### 10. Running it

```haskell
runTermDialog io (app ∷ ∀ t. Reflex t ⇒ App es t)
```

Keep the app polymorphic in the timeline `t`; the backend chooses it. In the terminal backend,
prompts run on a separate thread, so a blocking question never stalls the reflex runtime.
