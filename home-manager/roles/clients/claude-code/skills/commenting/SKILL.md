---
name: commenting
description: "TRIGGER: load BEFORE writing, editing or deleting any comment, docstring or Haddock, in any language. Do not skip it because the comment is only a one-liner or because you are mid-edit."
---

# Writing comments

You over-comment. Default to writing none, and in doubt write nothing.

A repository that declares its own comment conventions overrides the rules here, but still follow these rules here within the bounds of the repo conventions.

## The whitelist

Each case below is an instance of one test: it says something genuinely non-obvious that a reader
cannot derive from the context. Write a comment when it is one of these, and otherwise not at all.
Configuration languages meet the test even more rarely than code.

1. **A cause outside the file** — a workaround or an arbitrary-looking setting: name what is broken
   and link it.
2. **A decoded magic value** — a raw number, codepoint, id or opaque string, with its unit.
3. **An invariant, or a consequence that lands elsewhere** — what the code in front of you cannot
   show.
4. **The intended meaning of a type, field or constructor**, or a contract the type does not carry:
   a range, a unit, a must, the effect of leaving it empty.
5. **A function's purpose or its invariants**, where the name and the type do not already give them.
6. **A `TODO:`** carrying its reason or the shape wanted.
7. **A logical step of an embedded script** — one per step, never per command.

## Never reiterate the implementation

No comment, doc or Haddock restates what the code says. A comment gives a *why*, or names a
mechanism a reader could not infer; it never narrates a *what*. Nothing decorative either: no
section banners, no divider rules, no file or module headers.

## Where documentation belongs

Types first: case 4 is the most valuable documentation you can write and gets the easier bar — state
the meaning whenever it is worth stating. Function Haddocks are case 5 only, and say what the
function is for, not how it works. Inline comments are the last resort. Do not backfill
documentation into old code, and do not strip what is there.

## Deleting comments

Drop a worthless comment on a line you are already changing. Never hunt for comments to delete
elsewhere, and never widen a diff to do it.
