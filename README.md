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
  path, branch, PR and commit age, newest first, with 💩 marking dirty ones.
  It works like the Python and Emacs versions. A worktree is rescanned only
  when its index or HEAD ref changes. PRs come from one batched GraphQL call
  per host. Stale PR answers print at once and refresh in the background.
  `--refresh` waits for everything. Invoked as a shim on PATH, it also works
  as `git worktree-status`.

  `-i` browses the list on your terminal. Use j/k to move, ctrl-f/ctrl-b to
  page, space to mark, 1–4 to filter or sort by a column, / to filter, d to
  delete worktrees along with their Bazel output bases, and ? for the rest.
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
- `agents [-i|--inbox] [-t|--tree] [--print-hooks]` shows what every Claude
  Code agent on this machine is doing. It's described under
  [Agents board](#agents-board) below.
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
  asynchronously except for SessionStart and SubagentStart. Their replies tell
  each new agent and subagent its name and how to report its work. The
  fragment also allows `agent-status` and the MCP tools, so they don't prompt.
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

`agents` prints a table, with each session's subagents under it, as does the
`list_agents` tool. `agents -i` is an inbox that lists agents by what
needs you: needs you, working, done, waiting, with idle and ended agents
behind tab. A subagent follows its session in its group, or names it. Beside the list are the selected agent's issue and PR (checks and
reviews), what it asks for, and its recent events. Press `p` to see its live
screen instead. These keys act on the selected agent through zellij:

- enter jumps to its pane, across sessions;
- `r` types a reply into the pane (a subagent's goes to its session's);
- `a`/`n` answer a permission prompt with Enter or Esc;
- `x` dismisses the agent until it changes.

`agents -t` is a tree of your GitHub work: issues assigned to you, your PRs
and review requests, grouped by repository, followed by whatever else agents
work on. Each row shows the agents on it, not their subagents, and work
without an agent is flagged. `O` sorts each repository by PR number, issue number, title or PR
author, and the filter matches authors too. `s` starts a new agent on an item
in its local worktree, in a new zellij pane. `t` switches between the two
views, and
`?` lists every key. Repositories without agents can be added to
`~/.config/tool-server/agents.sexp` as `(:repos ("~/work/api"))`, so their
worktrees are found too.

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
