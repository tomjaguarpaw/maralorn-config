# Sandbox

Every agent here runs inside one bubblewrap sandbox shared by all sessions. Its only writable real
paths are the repos it holds below `~/git`, with their task workspaces inside them at
`<repo>/.workspaces/<name>`: the rest of `$HOME` is a tmpfs, so other repos, `~/.ssh` and most of
`~/.config` simply do not exist. Anything written outside those repos — `/tmp` and the scratchpad
included — is invisible to the user and gone when the sandbox ends, so a file meant for them
belongs in a repo. The nix daemon is reachable, so `nix build` and `nix develop` work; there is
no ssh agent, so commits are unsigned and the user signs them on the host.

**NEVER WRITE TO GITHUB.** `GH_TOKEN` is set so that `gh` can _read_ — issues, PRs, code, CI logs.
Never use it to post, comment, react, review, open, close, label, push, or change anything on
GitHub in any other way, unless the user has explicitly told you to make that exact write in this
session. A general "go ahead", a task description, or a plan step is not that instruction. When in
doubt, draft the text and hand it to the user.

In the sandbox `<repo>/.agents` is a bind mount of `~/git/agent-state/<key>/`, `<key>` being the
primary checkout's path relative to `~/git` (`~/git/config` → `config`); write any `.agents` path
meant for others in that host form. A timer commits and pushes the store every 15 minutes, so it
persists, but never in the repo's history.

`.agents/info/` holds the project's durable high-level picture, one topic per file;
`.agents/backlog/` holds its tasks, touched only through the `backlog` CLI.

# Tooling

Default to these; grep is the fallback.

- Symbols (definition/references/hover), main session: `LSP` — ToolSearch it first, it is deferred;
  in Nix, `nil` lacks both, so grep. The five coordinate agents lack this grant, so grep too.

# Code Mode

Keep a REPL script's result to around 10k characters: return small outputs and task texts whole,
and narrow large ones inside the same script.

# Version control

The user rewrites history by hand while agents work — squashing, reordering, splitting, abandoning
changes. Never fight it. A change of yours that has merged into another, moved, or vanished, or a
commit id that no longer resolves, is the user tidying up, not an error: re-read the current state
and carry on. Never restore a change you did not author, and never undo an operation you did not
perform. Stop only if the working tree has lost state you actually need to continue — then say what
is missing and ask.
