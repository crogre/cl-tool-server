# tool-server

A long-running SBCL image holding compiled tools and their caches. Shell
commands are thin symlinks to a small C client (`toolc`) that forwards argv,
cwd and environment over a unix socket and relays stdout, stderr and the exit
status. A call costs about 3 ms, with no Lisp startup, and caches stay warm
between calls.

## Install

```sh
git clone https://github.com/crogre/cl-tool-server && cd cl-tool-server
bin/install --service
```

`bin/install` needs sbcl, a C compiler and python3. It:

- builds the client;
- starts the server (`--service` runs it at login, with launchd on macOS or
  systemd on Linux);
- puts the command shims in `~/.local/bin` (`--bin DIR` picks another);
- merges the agents board's hooks and permissions into
  `~/.claude/settings.json`, after backing it up;
- registers the `agents` MCP server with Claude Code;
- binds `Alt a` in zellij to open `agents -i` in a floating pane.

Each step checks what is already there, so rerunning it is safe. Use
`--no-hooks`, `--no-mcp` or `--no-zellij` to skip a step, `--zellij-key KEY`
to choose another key, and `--restart` to replace a server that's already
running, for example after a protocol change.

The service restarts the server whenever it exits, so a change that breaks
loading leaves it retrying every 10 seconds until the source loads again; its
log is `~/Library/Logs/tool-server.log`. When a change needs a fresh image,
`bin/restart` rebuilds the client and restarts the server, through launchd or
systemd when it runs as a service. It cuts off connected clients, where
`toolc shutdown` waits for them, and under the service, nothing new starts
until they're done.

## Quick start

```sh
make                          # builds bin/toolc
bin/tool-server               # foreground server (or: bin/tool-server --repl)
nohup bin/tool-server --detach &   # or in the background, free of this terminal
bin/toolc help                # in another terminal
bin/toolc install-shims ~/bin # symlink each command into a dir on PATH
list-dir src                  # runs (list-dir "src") in the image
```

The socket is `$TOOL_SERVER_SOCKET`, or `$TMPDIR/tool-server.sock` by default,
created with mode 0600. Unix socket paths are limited to 103 bytes.

## Connecting from Emacs (SLY)

```sh
bin/tool-server --slynk          # or --slynk=PORT; default 4005
bin/toolc slynk [PORT]           # or start it in a server that is already running
```

Then run `M-x sly-connect RET localhost RET 4005`. slynk is loaded from your
SLY checkout so that its version matches Emacs. It looks for `slynk.asd` in
straight and elpa locations under `~/.config/emacs` and `~/.emacs.d`, or in
`$SLYNK_DIR`. It listens on localhost only, where any local user can connect.

## Tools

- `git-worktree-status [-r|--refresh] [REPOSITORY...]` shows each worktree's
  path, branch, PR and commit age, newest first, with 💩 marking dirty ones,
  and the Claude Code agent on it: its state, title and how many more there
  are. An agent shows on the worktree of the PR it works on, else of its
  branch, else on the one it runs in.
  It works like the Python and Emacs versions. A worktree is rescanned only
  when its index or HEAD ref changes. PRs come from one batched GraphQL call
  per host. Stale PR answers print at once and refresh in the background.
  `--refresh` waits for everything. Invoked as a shim on PATH, it also works
  as `git worktree-status`.

  `-i` browses the list on your terminal. Use j/k to move, ctrl-f/ctrl-b to
  page, space to mark, 1–5 to filter or sort by a column, / to filter, a to
  jump to the zellij pane of the worktree's agent (again for the next one), c
  to run trigger-ci on its branch (it asks first), d to delete worktrees along
  with their Bazel output bases, and ? for the rest.
  Deletes run in the background while you keep browsing; leaving waits for
  them, and a second q leaves them to finish in the server. Enter prints the
  chosen path, so a shell function can cd to it:

  ```sh
  wt() { local d; d=$(git-worktree-status -i) && cd "$d"; }    # bash/zsh
  function wt; set -l d (git-worktree-status -i); and cd $d; end  # fish
  ```
- `trigger-ci [--base <ref>] [--no-push] [-n|--dry-run]` drops CI-skip
  markers (`[skip ci]`, `[ci skip]`, `[no ci]`, `[skip actions]`,
  `***NO_CI***`, any case) from the messages of the commits since the merge-base
  with origin/main (or origin/master, or `--base`), then runs
  `git push --force-with-lease`. A marked HEAD alone is amended; otherwise a
  non-interactive `git rebase -i` rewords every commit, with this image as
  both rebase editors (the hidden `trigger-ci-edit` command). Git runs in the
  caller's cwd and environment, with
  `scripts-should-be-executable,no-mixed-line-ending,no-trailing-whitespace`
  added to `$SKIP` for pre-commit. It refuses to run with staged changes.
  git gets no stdin, so it cannot prompt: the push needs an ssh agent or a
  credential helper. It is a port of the bash script `trigger-ci`.
- `grit [PATH]` is a keyboard-driven, Magit-style Git client, a port of
  [grit](https://github.com/crogre/grit) to this image. It shows untracked,
  unstaged, staged and unmerged files with foldable diffs, and stages,
  unstages or discards whole files, hunks, single lines (`v`) or ranges of
  files (`V`).
  It also commits and amends (`c c`, `c a`), rebases (`r e`/`c`/`a`/`s`),
  manages branches (`b`), pushes, fetches and pulls (`p`, `f`, `F`), lists
  and creates worktrees (`w`), and has a commit graph (`l l`, `l b`) with
  commit, range and vs-HEAD diffs. Press `?` for every key. Outside a
  checkout it prints a hint and exits 2.

  Unlike the original, which links libgit2, it runs the `git` CLI, so the
  installed git's config and hooks apply. Commit messages open in the editor
  `git var GIT_EDITOR` names, run on the client's terminal with the client's
  environment. `r R` hands rebase conflicts to an AI command set in
  `~/.config/grit/config.toml` or `.grit/config.toml` (`[ai] command =
  "claude -p"`, optional `verify_command`), with the prompt in `resolve.md`
  next to it.
- `agents [-i|--inbox] [-t|--tree] [-v|--view NAME] [--print-hooks]` shows
  what every Claude Code agent on this machine is doing, and your GitHub work
  beside it. `agent-send NAME TEXT...` passes an agent a message. Both are
  described under [Agents board](#agents-board) below.
- `gh-status [prs|issues|reviews|workstreams|decisions]` is your GitHub
  work at a glance, in the agents board's frame with views of its own. Tab, Shift-Tab or a digit
  switch between them, and PR and issue numbers are links that Ghostty and
  other terminals open on a click.
  - **prs** groups your open PRs, and others' assigned to you (marked
    `@author`), by what each needs next: reply to
    reviewers, make requested changes, fix CI, resolve conflicts, merge, wait
    on reviewers, and drafts (folded). Each line shows how far the PR is
    with the approvals its branch's rules ask for (○ none, ◔ ◑ ◕ part of
    the way, ● all), the review (✔ approved by, ✎ changes requested, ?
    asked of whom, or the teams whose approval it still needs), the checks as counts
    (✗ failed, … pending, ✓ passed), 💬 threads waiting on your reply, ⚠
    conflicts, the age and the issue the PR closes.
  - **issues** puts your issues under the epics above them, with each one's
    type, state (● open, ✔ closed), sub-issues done and the PRs that close
    it. Closed epics are left out, and a closed issue shows only while the
    epic nearest above it is open. ⚑ marks an open issue whose PRs are all
    merged. `d` hides or shows done issues, `l` filters on a label (those
    that start with one of the config's `:priority-label-prefixes` first,
    then the most used) and `S` on a sprint, the current one first: the
    "Sprint" iteration field of the project boards the issues are on.
  - **reviews** lists the PRs that ask your review, yours before your
    teams', with their approvals, author, team, checks, size and your last
    review (`+commits` when commits came after it, `needed` when your
    approval would count for a team the PR still lacks), then others' PRs
    with threads that wait on your reply. Drafts that ask your review wait
    in a folded group of their own at the end.

  In every view a draft is marked ◌ and drawn dim.

  GitHub's API does not say how many approvals a PR still needs, so it is
  worked out from the base branch's rulesets: the approvals asked of anyone,
  and those asked of a team when the PR changes files that match the rule's
  patterns. One approval can count for both. The rules are fetched over REST
  hourly, the teams' members every six hours, and a PR's changed files when
  its head commit moves. A PR is ready to merge once it has them all.

  - **workstreams** and **decisions** come from a context file another
    program keeps (below): each workstream's root issue on top, then its
    issues and PRs in any repository, with state, approvals, checks and what
    each expects of you; and the items that wait on you, decisions and
    approvals first, newest first.

  **Context file.** The config's `:context-file` is a JSON file, replaced
  atomically by whatever keeps it, saying what each item expects of you:

  ```json
  {"version": 1, "generated": "2026-12-14T10:00:00Z",
   "items": {"owner/repo#14": {"next_me": "approve once CI is green",
                               "waiting_on": "me",
                               "workstream": "move", "ledger": "/abs/notes.org",
                               "updated": "2026-12-14T09:55:00Z"}},
   "workstreams": {"move": {"title": "Move the folder", "root": "owner/repo#9",
                            "ledger": "/abs/move.org"}}}
  ```

  `waiting_on` is `me`, `author`, `reviewer:LOGIN`, `ci`, `infra` or
  `merge-order:owner/repo#N`; a key may name its host, `host/owner/repo#N`.
  `next_me` leads the item's title in every view, bold when it waits on you
  and marked `stale` when GitHub saw activity after `updated`; the prs view
  puts what waits on you in a group on top. Items the file names that
  gh-status does not otherwise know are fetched by number. `L` opens an
  item's ledger, or its workstream's, with the config's `:ledger-command`
  (default `emacsclient -n`).

  The label and sprint filters hold in the prs view too: a PR passes by its
  own labels or those of the issues it is linked to (those it closes and
  those that name it), and by those issues' sprints. Both views share them,
  so picking Sprint 15 in one narrows the other.

  In the prs view, `c` runs trigger-ci on the PR's local worktree, `m` marks
  a draft ready for review and `M` turns a PR back into a draft; each asks
  first. In every view, `a` asks your main Claude session to start a
  background subagent on the item, with a prompt you type: it is typed into
  that session's pane as your request, once it is at its prompt, so the
  session starts the subagent itself and keeps track of it. The main session
  is the config's `:main-agent` (a name or its start), else the live agent
  on the repository's default branch that was active last.

  Enter jumps to an item's agent or opens it, `o` opens it, `s` starts an
  agent on it in a pane of its own, `/` filters, `R` fetches again and `?`
  lists the keys. Its
  hosts are the config's `:github-hosts`, else the repository it runs in,
  else the agents'. It reads the same caches as the agents board (see
  `tools/github.lisp`), so the two open at once cost no extra requests.
- `list-dir [DIRECTORY...]` and `show-args [ARGS...]` are small examples.

## Agents board

`agents` tracks every Claude Code session on this machine: its state, its
repository and branch, the issue or PR it works on, and what it's doing. A
scanner thread in the image fills the registry from three sources:

- **Claude Code's own files.** `~/.claude/sessions/<pid>.json` lists the live
  sessions as busy or idle. The tail of each session's transcript gives its
  title, prompts, tool calls and branch. This needs no setup.
- **Hooks.** These give exact states, including when an agent waits on a
  permission prompt or a question, and the agent's zellij pane. `agents
  --print-hooks` prints the settings.json fragment to merge into
  `~/.claude/settings.json`. It runs `agent-hook` on each event,
  asynchronously except for SessionStart, UserPromptSubmit and SubagentStart.
  The SessionStart and SubagentStart replies tell each new agent and subagent
  its name and how to report its work; the UserPromptSubmit reply can carry a
  budget alert (below). The fragment also allows `agent-status`, `agents` and
  the report and list MCP tools, so they don't prompt. Rerun `bin/install`
  after an update to merge a changed fragment.
- **The agents themselves.** An agent runs `agent-status [--sub LABEL
  [--title TEXT]] [--issue N] [--pr N]
  [--kind implement|review|waiting|investigate|done] [--waiting-on WHO]
  [SUMMARY...]` to say what it works on. It can also use the `report_status`
  and `list_agents` tools of the `agents-mcp` MCP server (`claude mcp add
  --scope user agents -- ~/.local/bin/agents-mcp`). The caller is found by
  walking up the process tree from the client to an agent's process.

Subagents that a session starts with the Agent tool run in the session's own
process, so only reports and hooks show them. A report with `--sub LABEL`
(`"sub"` in `report_status`) is the row of that subagent, under the session
that made it; it leaves the session's own status alone. The first summary
titles the row unless `--title` does. With the hooks installed, SubagentStart
makes the row, labelled with Claude Code's agent id and titled with the Agent
tool's description, and tells the subagent to report with `--sub` and that
id. The subagent's tool calls show as its events, not the session's.

A subagent that reports `--kind waiting --waiting-on user` (or `you`, or a
name starting with your login) shows under "needs you" with its question as
the summary. Its pane is its session's, so enter jumps there and `r` types
the reply there, starting with `[subagent LABEL]` for the session to pass on.
A subagent's row ends when it reports `--kind done`, at SubagentStop, when its
session ends, or after an hour without news unless it waits on you.

Issues and PRs need no branch naming. The PR is the first of these that
answers:

1. what the agent reported;
2. the one GitHub has for the branch, from the same batched lookup as
   git-worktree-status;
3. the PR in the agent's repository that Claude Code last linked the session
   to, as it does when the agent creates or pushes one, so an agent started on
   the default branch that works in other worktrees is still placed;
4. a PR URL, `PR N` or `pull request N` in the agent's first prompt.

The issue is taken from the first of these that answers:

1. what the agent reported, which is saved as `git config
   branch.<name>.issue`, so later agents on the branch inherit it;
2. the PR's closing issues ("Fixes #N");
3. GitHub's linked branches on your assigned issues, which is how `gh issue
   develop N` makes branches;
4. an issue URL, `#N` or `issue N` in the agent's first prompt.

An agent on someone else's PR counts as a review. An idle agent whose own PR
waits for reviewers is shown waiting for them. GitHub is only asked about hosts
`gh` is logged in to, always in the background.

`agents` prints a table, with what each agent has cost so far and how full
its context is. `agents -i` opens the board on its inbox, `agents -t` on its
work tree, and `agents --view NAME` on any view. The top line numbers the
views; Tab and Shift-Tab step through them and a digit picks one. The bottom
line offers the keys that apply to the selected row, and `?` lists the views
and every key of the one you are in.

1. **inbox** lists agents by what needs you: needs you, working, done,
   waiting and ended, with idle ones behind `A`. A subagent follows its
   session in its group, or names it, and `agents` prints each session's
   subagents under it. Beside the list are the
   selected agent's cost and context, who started it and the agents it
   started, its issue and PR (checks, reviews and review threads that wait
   on you), what it asks for, and its recent events; `p` shows its live
   screen instead. Through zellij, enter jumps to its pane across sessions,
   `r` types a reply, `a`/`n` answer a permission prompt with Enter or Esc,
   and `x` dismisses it until it changes. A working agent with nothing new
   for 10 minutes is marked quiet, with the tool it runs if any, and `N`
   nudges it with a line typed in for after its current step. `U` reopens an
   ended agent's session in a new pane, with `claude --resume`.
2. **tree** is your GitHub work: issues assigned to you, your PRs and review
   requests, grouped by repository, followed by whatever else agents work on.
   Each row shows the agents on it and flags work without one; `💬N` counts
   review threads that wait on your reply. `O` sorts by PR number, issue
   number, title or PR author.
3. **focus** groups your PRs by what they need from you next: reply to
   reviewers, make requested changes, fix CI, resolve conflicts, finish a
   draft, merge, or wait on reviewers. Under each PR in the first group are
   the review threads whose last word is someone else's. After yours come the
   PRs that ask your review, and the PRs of others that hold an open thread
   you wrote in.
4. **stacks** shows your PRs as chains, each above the PR whose branch it
   builds on, and marks a stack whose base branch has no open PR any more.
5. **issues** puts your issues under the epics and features above them, with
   how many of each one's sub-issues are done.
6. **sessions** lists the agents by what they cost at API list prices, with
   their context and model, then the sessions that ended before, which enter
   or `U` reopens.

In every list of work, enter jumps to the item's agent or opens the item, `o`
opens it on GitHub, `z` folds its group, and `s` starts a new agent on it in
its local worktree, in a new zellij pane, with a first prompt for its kind:
an issue, a PR, a review request, a review thread or an issue above yours.
`R` fetches everything from GitHub again, and `/` filters as you type,
keeping the rows above a match and those under it.

GitHub is asked once per search, in parallel: your issues, up to 100 of your PRs (the
newest and the oldest 50), others' PRs assigned to you, review requests, and others' PRs you commented
on or reviewed. Another request fetches your issues, open and the latest 100
closed, with four levels of issues above each and the PRs that close them. A
PR's review threads are fetched again only when it changed.
Your GitHub notifications, polled at the interval GitHub asks and free of
GraphQL points, bring a fetch sooner; the top bar shows the points left.

**Cost.** A thread of its own reads every transcript from the start, with the
subagents' transcripts, a few megabytes per pass. Prices are API list prices
by model, so on a subscription the figure is what the API would have charged.
Each threshold alerts once per session.

**Notifications.** A desktop notification comes when an agent comes to need
you, when a session passes a cost or context threshold, and when your PR is
approved, gets changes requested, fails CI, gets conflicts or gets review
comments from others. A server that starts takes note of what is already so,
and does not alert about it.

**Agents and their children.** An agent can start a child with the MCP tool
`start_agent`, in a new zellij pane beside it; the board shows who started
whom, and `list_agents` too. `agent-send NAME TEXT...` and the MCP tool
`send_message` pass an agent a message. It is typed into the agent's pane once
the agent is at its prompt, never into a permission prompt, and it says that
it comes from an agent and is not the user's approval. Agents the board or an
agent starts get `AGENTS_STARTED_BY` and `AGENTS_PARENT` in their
environment, which the hooks read.

Everything can be set in `~/.config/tool-server/agents.sexp`, one plist:

```lisp
(:repos ("~/work/api")                 ; repositories without agents, for worktrees
 :github-hosts ("github.example.com")  ; gh-status's hosts
 :priority-label-prefixes ("BW")       ; labels gh-status offers first
 :main-agent "main"                    ; the session gh-status asks for subagents
 :context-file "~/.cache/pm/status.json" ; what each item expects of you
 :ledger-command ("emacsclient" "-n")  ; how L opens a ledger
 :notify (:needs-you t :github t :budget t :stalled nil :sound "Submarine")
 :cost-alerts (5 15 30)                ; dollars
 :context-alerts (200000 400000 700000) ; tokens
 :inject-alerts nil                    ; also tell the agent on its next prompt
 :stall-after 600                      ; seconds a working agent may be quiet
 :nudge "Say where you are in one line, then go on."
 :bots ("github-actions")              ; logins whose comments wait on no one
 :prompts (:thread "Answer {url} on {place}: {body}"))
```

`:notify nil` turns notifications off. The `:prompts` keys are `:issue`,
`:pr`, `:review`, `:thread`, `:parent` and `:branch`, with `{url}`,
`{title}`, `{number}`, `{branch}`, `{pr-url}`, `{pr-title}`, `{place}`,
`{path}`, `{line}`, `{author}` and `{body}` filled in.

Agents started before the hooks were installed are matched to their zellij
pane by the title Claude Code gives it.

## Writing a tool

Put it in `tools/` (and add new files to `tool-server.asd`):

```lisp
(in-package #:tool-server-user)

(defcache *word-counts*)

(defcommand count-words (file)
  "Count the words in FILE."
  (let ((path (arg-pathname file)))   ; relative to the caller's cwd
    (unless (probe-file path) (fail "~A: no such file" file))
    (print (cached (*word-counts* (namestring path) :stamp (file-write-date path))
             (count-words-in path)))))
```

- Arguments arrive as strings. The lambda list may use required, `&optional`
  and `&rest` parameters. A wrong argument count prints the usage line and exits 2.
- Write to `*standard-output*` / `*error-output*`. Output is buffered and sent
  at the end or on `(finish-output)`.
- `(fail fmt args...)` prints `cmd: message` to stderr and exits 1, and
  `(exit-with n)` exits n silently. Any other error is reported the same way
  as `fail`. To get backtraces, set `*backtrace-on-error*` to true.
- `(defcommand (name :name "cli-name" :shim nil) ...)` sets the command's
  CLI name, or keeps it out of `install-shims`.
- Commands run in their own thread with `*default-pathname-defaults*` set to
  the client's cwd. Keep shared state thread-safe (caches already are).
- `*client-environment*` holds the caller's environment as `NAME=value`
  strings, and `(client-getenv "NAME")` reads one. `*client-pid*` is the
  client's process id.
- `*standard-input*` is the client's stdin. Nothing is sent until the command
  first reads it, so a command that never reads it does not wait on an open
  pipe. `write-json` and `to-json` write JSON for replies to hooks and other
  programs.
- Helpers: `(capture-output '("git" "status") :directory dir)` returns
  stdout, success and stderr. It uses posix_spawn, which takes about 2 ms,
  where SBCL's default fork takes 20–70 ms. The subprocess gets the server's
  environment unless you pass `:environment`, for example
  `*client-environment*`. `run-streaming` takes the same arguments, relays
  the merged stdout and stderr to the caller's stderr line by line, and
  returns the exit status. `(pmap fn list)` maps in parallel.
  `(make-command-thread fn)` starts a thread, and `(run-in-background name
  fn)` one for work that outlives the command. These and pmap's workers keep
  the caller's cwd and environment, which a plain `sb-thread:make-thread`
  does not.
  `parse-json`, `jget` and `json-string` read and write JSON. `cache-get` /
  `cache-put` are for entries that expire by TTL rather than by stamp.
- Interactive commands use `(with-terminal (term) ...)` to draw on the
  client's terminal, which is in raw mode on the alternate screen, and
  `read-key` to read keys. Stdout still goes back to the caller as usual.
  `fit-spans-to-width` renders a line of styled spans, and `run-on-terminal`
  hands the terminal to another program, such as an editor, meanwhile.
- Never call `sb-ext:exit`, because it exits the whole server.

Tests run with `sbcl --non-interactive --eval '(require :asdf)' --eval
'(asdf:load-asd (truename "tool-server.asd"))' --eval '(asdf:test-system
"tool-server")'`.

After editing, run `toolc reload`, which recompiles changed files into the
running image. Caches survive the reload. With `--repl` or SLY, you can
also redefine functions directly. Other built-ins are `eval`, `cache-stats`,
`cache-clear`, `slynk` and `shutdown`.

Define a tool's data with `defrecord`, not `defstruct`. It takes the same
syntax (a docstring, slots as `name` or `(name initform)`, `:conc-name` and
`:constructor`) and defines `make-`, `-p` and `copy-` the same way, but it
makes a class. The registry, caches and open views keep their instances
across a reload. When a class gains a slot, those instances get the slot with
its initform. A structure that changes shape breaks every live instance
instead. A slot that threads bump with `sb-ext:atomic-incf` holds a
`make-counter`, whose `counter-value` is a structure slot.

## Protocol

There is one request per connection. The client sends NUL-terminated UTF-8
fields: `"4"` (version), cwd, tty, the client's pid, argc, then argv
(argv[0] is the command name), then envc and the environment as
`NAME=value` entries. The tty field
is the path of the client's terminal, or empty. Interactive commands open
that path themselves, since the server runs as the same user. If the server
leaves the terminal changed, the client restores it on exit and on SIGINT,
SIGTERM or SIGHUP.
The server replies with frames, each a tag byte, a 4-byte big-endian length
and the payload: `O` for stdout, `E` for stderr, and finally `X` with the
decimal exit status. When the command first reads its standard input, the
server sends an empty `I` frame. The client then forwards its stdin in `D`
frames of the same shape, and ends with an empty `D` at end of file.

## Not yet supported

- A command that reads stdin and then uses `with-terminal` no longer notices
  the client leaving, since the socket then carries stdin.
- Interrupting the client does not interrupt the command. The command runs
  until it next writes output.
