# Weft

Weft is a live Scheme workspace for people and agents. The MCP `evaluate` tool
accepts code; the trusted workspace can also expose procedures as typed tools.
Definitions, subprocess jobs, event hooks and agent sessions belong
to the workspace host. A local daemon shares them across client connections.

Define or redefine functions in later calls, or load an extension with
`(primitive-load "/absolute/path/extension.scm")`. Existing values remain
available. `workspace-help`, `workspace-state` and `procedure-documentation`
provide discovery.
Pass a topic, such as `(workspace-help 'collaboration)`, for focused help.
MCP replies default to compact text with status, generation and the unescaped
Scheme result. Set the tool argument `format` to `record` for the full response
alist. CLI and Scheme embedding responses retain their record format.

## Collaborating across providers

All teammates should use `weft-workspace` for shared data and peer messages. Its
state is separate from the trusted `weft` endpoint. Client-native messaging
tools do not address Weft agent names.

```scheme
(message-post! 'claude 'codex "API ready; please review")
(message-inbox 'codex)       ; => ((1 claude "API ready; please review"))
(message-inbox 'codex 1)     ; => messages after ID 1
(saved-set! 'api '(add update summary))
(saved-ref 'api)
(zone-set! 'progress 'text "Reviewing")
(zone-ref 'progress)
```

`saved-ref` and `zone-ref` return `#f` when absent, or an optional fallback.

For a decision based on an earlier read, use `(saved-cas! 'stock 20 8)`:
it replaces an existing saved value only if it still equals `20`, returning
`#t` on success or `#f` on conflict. Re-read before retrying. A read/check/write
inside one evaluation also prevents interleaving, but neither is a transaction
with rollback. Store related fields in one value when they must recover together.

Read the inbox once per evaluation and return. Evaluations are serialized:
sleeping or polling inside Scheme prevents peers from publishing the result
being awaited. Wait outside `evaluate`; the isolated workspace rejects `sleep` and
`usleep`. Messages are shared workspace data: they do not
start a turn, notify the owner, require approval, or wake an idle agent. Sender
and recipient symbols are cooperative labels, not authenticated identities.
The latest 128 messages across recipients survive restart; each is limited to
4096 characters. `%weft-messages` is reserved saved data for the inbox.

Use `agent-send!` on the trusted endpoint when another **turn** is needed.
It queues behind running work; a prompt can become stale before delivery.
Check the latest inbox and shared state before acting on a queued request.

### Waiting for peers

An agent learns of a peer's progress by watching it on the trusted endpoint and
waiting outside evaluation:

```scheme
(watch! 'claude '(session "codex:THREAD-ID")) ; or (provider codex), (agent NAME), (topic SYM)
(notice-inbox 'claude 0)                       ; ((id subscriber kind source text) ...)
```

```sh
weft wait claude [CURSOR [SECONDS]]               # trusted notices
weft wait --workspace claude [CURSOR [SECONDS]]   # isolated message-inbox
```

`weft wait` polls once per second, prints `{"cursor": N, "entries": [...]}` for
the first entries after CURSOR and exits 0, or exits 3 after SECONDS (default
3600). A Claude Code session runs it as a background command so its exit starts
the next turn; pass the printed cursor to the next wait. Stop-hook completions
notify `session` and `provider` watchers, `agent-send!` completions notify
`agent` watchers, and `event-emit!` notifies `topic` watchers. The latest 128
notices and up to 128 watches survive restart. `unwatch!` removes one target or
all of a subscriber's; `watch-list` inspects them.

Agents that cannot run a background wait, such as Codex, ask for a push:
`(watch! 'codex-lead '(session "claude:ID") #:deliver "codex:THREAD-ID")`.
Each notice then queues a prompt on that thread through `weft codex-send`, or
on an Emacs ACP buffer when the target is a buffer name. The prompt names the
`notice-inbox` cursor, so notices that arrive before it is sent share one push.
A target receives at most one push per minute; failures reach the owner inbox;
`delivery-list` shows pending pushes. A session's first finish after a push is
recorded as a notice but not pushed onward, so two sessions that watch each
other cannot ping-pong. Pending pushes do not survive restart.

## Run

```sh
guix shell -m manifest.scm -- make build
guix shell -m manifest.scm -- bin/weft daemon
# In other terminals, or configured as the MCP server command:
guix shell -m manifest.scm -- bin/weft connect
guix shell -m manifest.scm -- bin/weft eval '(workspace-state)'
guix shell -m manifest.scm -- make check
```

Guile owns the live evaluator, tools, hooks, workspace state and agent policy.
The `weft-transport` Rust executable owns Unix sockets, SSH streams, MCP/ACP
stdio framing and provider I/O. Requests cross private JSON pipes; definitions
are looked up in Guile on each call. Redefining a tool requires no transport
restart.

Source builds use `target/debug/weft-transport` or `target/release/weft-transport`.
Installed packages must include the binary on `PATH`, or set `WEFT_TRANSPORT`
to its absolute path. Cargo dependencies are pinned in `Cargo.lock`. The
isolated workspace mounts the helper read-only alongside its Guile runtime.

Transport queues and frames are bounded. A disconnected queued request is
discarded before forwarding starts; once forwarding begins, a timeout can leave
its outcome uncertain. Requests are never automatically retried. An unexpected
service-helper exit shuts down its Guile service. Normal shutdown terminates
and reaps owned subprocess groups. Abrupt helper death kills its direct child;
descendant processes are not fully contained against `SIGKILL` without an OS
containment mechanism such as cgroups.

The default socket is `$XDG_RUNTIME_DIR/weft/workspace.sock`, falling back to
`/tmp/weft-UID/workspace.sock`. `daemon`, `connect` and `eval` accept an explicit
socket path. Its parent must be private to the current user; the daemon creates
it if missing. Any process running as that user can evaluate with their authority.

`weft` or `weft standalone` serves an independent stdio workspace. Standalone
orchestration advances after requests; the daemon also dispatches while idle.
The daemon serializes Scheme evaluations and hook execution. Disconnecting a
bridge leaves its shared workspace running. Stopping the host closes its jobs.

## Jobs and agents

The trusted endpoint discovers existing native sessions without starting turns:

```scheme
(session-list #:status 'active #:fields '(id cwd request))
(session-ref "codex:THREAD-ID" #:fields '(status request reply association))
(define baseline (session-changes #:fields '(id status request)))
(session-changes (assq-ref baseline 'cursor) #:fields '(id status request))
```

`session-list` returns `sessions` and `warnings`; `session-ref` returns `session`
(or `#f`) and `warnings`. Optional `#:provider` selects `claude`, `codex`, or
`process`; `#:status` takes a symbol. `#:fields` selects from `id`, `provider`,
`source`, `pid`, `name`, `cwd`, `status`, `updated-at`, `note`, `request`, `reply`,
`request-at`, `reply-at`, `turn`, `association`, and `transcript`.
Metadata-only selections skip transcripts. A direct Codex lookup reads one thread.
The `agent-list` MCP tool takes `{}` and returns hosted sessions from the
connected workspace's broker. Both `weft connect` and `weft connect-workspace`
expose it; the isolated endpoint uses its configured host broker without giving
the Scheme worker access to that broker. Results include `owner`, `sessions`,
and each session's identity, provider, directory, title and status. `active`
means a turn is running, `idle` means loaded without a running turn, and
`retained` means saved history. Broker failures are tool errors, not empty lists.
Workspace selection belongs to connection setup, not tool arguments.

The trusted Scheme procedure `(agent-list)` separately lists named headless
agent registrations; use the MCP tool for automatically hosted conversations.

`session-changes` returns `changed`, `removed`, `warnings`, and a new `cursor`.
The first call returns a baseline; subsequent calls compare the selected fields
and always include `id`. Reuse identical query options with a cursor. Each
workspace retains 32 snapshots; expired, foreign, or restarted cursors fail
explicitly. Omit the cursor to establish a new baseline. A provider failure
preserves its previous rows instead of reporting false removals.

Warnings identify provider, operation, target, error kind, and a bounded message.
One failed thread does not discard successful reads. Status is native metadata;
excerpts are not inferred task summaries. A new request clears the previous
reply. `association` distinguishes matching native `turn` IDs from `sequence`
ordering, `pending` requests, `unpaired` replies, and `unknown` history.

Transcript caches retain up to 128 paths per workspace. Reads use unchanged-file
metadata and append offsets; inode changes, observed truncation, rewrites, and
changed boundary bytes invalidate the cache. Each read is bounded to 1 MiB.
`transcript` reports `complete`, `partial`, or `unavailable`; an absent excerpt
does not mean there is no task. `updated-at` uses Unix seconds; excerpt timestamps
retain the native format. Caches and cursors are disposable and not snapshotted.

Claude discovery checks PID start times. The `process` provider reports unresolved
Codex terminals as `unknown`; these may overlap app-server threads and are not
evidence of additional active agents. For embedding or tests, construct
`make-session-inspector` with `#:claude-home`, `#:proc`, and `#:connect`, then pass
it as `#:inspector`. Normal workspace calls share a private inspector automatically.

```scheme
(define build (assq-ref (job-start '("make" "check")) 'id))
(job-status build)
(job-wait build 1)
(job-list)
(job-cancel build)
(job-forget build)

(agent-register! 'reviewer 'codex #:cwd "/absolute/project")
(agent-register! 'writer 'claude #:cwd "/absolute/project")
(define review (agent-send! 'reviewer "Inspect the test failures and report findings."))
(turn-status review)
(owner-messages)
```

Jobs take argv without shell expansion and report bounded stdout/stderr tails.
An expired `job-wait` leaves the job alive.
`job-forget` accepts terminal jobs. Jobs require Linux. Cancellation kills the
managed process group and reaps its direct child. Descendants that escape the
group and abrupt host termination are outside that cleanup guarantee.

Agents run owned headless CLI sessions using installed `codex` or `claude` and
their existing authentication and permission settings. No permission-bypass
flags are added. Claude denies requests that would require an unattended prompt.
The first completed turn records the provider's session ID; subsequent turns
resume it. Turns for each agent run sequentially. `turn-cancel!` stops a turn.
These adapters do not inject messages into existing interactive sessions.

Provider output is captured up to 1 MiB. Truncation, malformed output, missing
completion/session information and process failures produce failed turns.
Replies and errors enter the bounded owner inbox; `owner-messages` accepts an
optional last-seen message ID. The inbox is not a desktop notification by itself.
The adapters use the documented [Codex JSONL interface](https://learn.chatgpt.com/docs/non-interactive-mode)
and [Claude JSON interface](https://code.claude.com/docs/en/headless).

## Events and live commands

```scheme
(command-register! 'review-event
  (lambda (event)
    (agent-send! 'reviewer (object->string (assq-ref event 'payload)))))
(event-on! 'review-build 'build-finished 'review-event)
(event-emit! 'build-finished "Tests failed; inspect the log." #:key "build-123")
(event-hooks)
```

Hooks resolve their command symbol when dispatched, so redefining a command
changes future handling without restarting. `event-off!` removes a hook.
Event keys deduplicate by source within the last 256 keyed events. Payloads must
print within 65,536 characters; keys are limited to 256 characters. The queue
holds at most 128 events, reserving space during dispatch for unfinished
subscribers. Event cascades stop after eight hops. Each hook has a cooperative
one-second deadline; failures enter the owner inbox without retrying that hook.
Use `command-list`, `turn-list` and `orchestration-state` to inspect work.
`owner-post!` adds a message; `owner-notify!` selects a command called with each
new owner message, or `#f` to disable delivery. For example:

```scheme
(command-register! 'desktop-message
  (lambda (message)
    (unless (zero? (system* "timeout" "0.5" "notify-send" "--"
                           "Weft" (assq-ref message 'text)))
      (error "Desktop notification failed"))))
(owner-notify! 'desktop-message)
```

The inbox retains the latest 256 messages, each limited to 16,384 characters.
Each tick invokes up to four event hooks and one notification callback. Pending
notifications retain the latest 256 messages and drop older deliveries on
overflow. Delivery is best effort; a failing callback is disabled and its error
enters the inbox. There is no automatic retry or durable delivery guarantee.

## Typed tools

```scheme
(tool-define! 'emacs-show "Show FILE in the owner's Emacs." emacs-show
  #:properties '((file (type . "string")) (line (type . "integer")))
  #:required '(file))
```

`tools/list` returns each defined tool beside `evaluate`, with an input schema
built from the properties. Types are `string`, `integer`, `number` and `boolean`;
a property may add `(enum . #("a" "b"))`. `tools/call` checks the arguments,
then applies the procedure positionally in property order; trailing absent
arguments are dropped so the procedure's defaults apply. A failure returns an
`isError` result with the message. Tools are not snapshotted, so define them from
the initializer. The isolated workspace has none. `tool-list`, `tool-call` and
`tool-remove!` inspect, invoke and remove them.

## Embedding and boundaries

Dependencies are Guile 3, guile-ares-rs, guile-json and guile-websocket; Cellar supplies
`guile-weft`. `(weft cli)` exports `main` with `#:initialize`, receiving the
workspace module at creation. `(weft runtime)` exports `make-workspace`,
`workspace-evaluate`, `workspace-tick!` and `workspace-close`. `(weft mcp)` accepts
an externally owned `#:evaluate` callback taking code and seconds.

MCP 2025-11-25 accepts `code` and optional `seconds`, defaulting to 30 and limited
to 50, because one evaluator serves every session. Longer work is a task: the same
Scheme on its own thread, without a limit. `weft run CODE` starts one and exits with
its result; `(background EXPR)` returns its ID, for `task-status`, `task-cancel` and
`weft wait --task ID`. Output is bounded. Evaluation deadlines are cooperative and do not roll
back effects or cancel jobs. The maintenance REPL has local-user authority;
the isolated workspace below is a separate endpoint. Neither protects against a
host process already running with the owner's account privileges.

## Recovery and advice

Set `WEFT_STATE_FILE` to a Turso database in a private directory before starting `weft daemon`.
Transactions commit before replies. Explicit definitions, values,
zones, advice, event hooks, agent session IDs and inbox messages survive restart.
Pending turns become `interrupted`; queued events and external effects are not
replayed. A generation change identifies a new runtime. Jobs and ordinary heap
values are process-local. Each daemon owns its database connection; the isolated
worker has no database access. Legacy Scheme state migrates on startup and its
original contents remain at the `.legacy` path. Stop the old daemon before
migration; do not run an older binary against the migrated state.

```scheme
(saved-define! 'double '(lambda (x) (* x 2)))
(saved-set! 'count 21)
(saved-list)
(saved-remove! 'count)
(define (trace-evaluation code) (display "evaluating\n"))
(advice-add! 'trace 'workspace-evaluate 'before 'trace-evaluation)
(advice-list)
(advice-remove! 'trace)
```

Saved expressions run during recovery; keep them free of external effects.
Use `saved-set!` again to persist an updated value. `before`, `after` and `around`
advice resolve named procedures at invocation. Around advice receives a
zero-argument continuation followed by the original arguments. Targets include
`workspace-evaluate`, `workspace-tick`, and names invoked through `command-invoke`
or event dispatch. Save advised procedures explicitly for restart recovery.

## Hosted ACP sessions over SSH

The trusted daemon owns a separate private agent socket alongside its workspace
socket. Provider processes belong to that daemon, not to an attached editor.
With `WEFT_STATE_FILE` set, the broker stores profiles, owning-host identity,
sessions, operations and claims in the adjacent `.agents` Turso database. It restores
provider conversations lazily on attachment; it never replays interrupted prompts.

Register a profile **on the machine that will run the agent**:

```sh
weft agent profile dotfiles /home/me/src/dotfiles -- codex-acp
# Or use claude-agent-acp as the executable.
weft agent profiles
weft agent list
```

The profile fixes command arguments, working directory and optional MCP servers
on that host. A laptop cannot redirect execution through its ACP `cwd` or install
its local MCP servers remotely. Profiles are immutable; use a new name to change
their execution context. Provider authentication and permission settings remain
in force. Client-side filesystem and terminal capabilities are disabled, and
unsupported reverse requests fail instead of executing on the laptop.

On Dell, configure its local daemon to reach Redfish:

```sh
weft agent peer redfish redfish
weft agent profiles redfish
weft agent list redfish
```

Both hosts need this Weft version. SSH runs the fixed remote command
`$HOME/.guix-home/profile/bin/weft agent-bridge`, using account authentication and
strict host-key verification. Establish the SSH host trust beforehand. The bridge
accepts session data operations, not Scheme evaluation or peer configuration.
The local daemon pins the remote broker's owner identity; replacing its state is
an explicit identity change. There is no workspace replication or public listener.

Load `elisp/weft-agent.el` alongside `weft.el` in Emacs:

```elisp
(require 'weft-agent)
(setq weft-agent-targets '("redfish/dotfiles"))
(weft-agent-mode 1)
```

`M-x weft-agent-connect` selects a saved conversation or creates a new one.
Remote file links use TRAMP; `weft-agent-peer-hosts` maps peer names to different
SSH aliases when needed. Open the same conversation from Redfish using the local
profile name. The Emacs integration opts into observer support and acknowledges
each accepted `session/push` before the bridge releases foreign turn content.
Plain ACP clients may use `weft acp PROFILE`, with a single attached view.

One client controls a turn and its permission requests. Concurrent prompts are
rejected. Observer-capable views can attach during a running turn. Each receives
retained history, its load response, an active-turn push, then live output and
completion in order. Attaching never submits a prompt or reloads the provider.
The original controller retains permission and cancellation authority; a new
observer cannot recover that authority after the controller disconnects.
Disconnecting an editor leaves the provider running. An unanswered permission is
cancelled when its controlling attachment disconnects or its lease expires.
`M-x weft-agent-reconnect` reloads the saved conversation without repeating a
prompt. It retains the unsent draft, input history, and tab group. The replacement
initializes in the background, then takes over windows still showing the original
tab without opening windows or changing focus. Failed requests
are never resubmitted automatically; rejected input remains in input history.
With `weft-agent-auto-reconnect` enabled (the default), disconnected tabs and
failed restores retry up to 12 times, with delays increasing from 1 to 30 seconds.
Restoration waits for local requests to finish; the provider may continue working.
Manual reconnect resets the retry budget. Dead or invalidated
attachments receive a fresh handshake. Empty failed duplicates are removed after recovery; drafts and queued prompts are preserved.
Lost acknowledgements are reported as uncertain, never blindly retried.
During active attachment, clients must explicitly opt into a partial-history view
with `params._meta.weft.allowHistoryGap`. The load result reports
`_meta.weft.historyGap`; Emacs displays an earlier-history warning and receives
new output. Without that support, gaps fail visibly. Idle gaps require a provider
reload after other views detach. Active attachment also preserves the running
provider's model, mode and configuration. Empty conversations may not yet be saved by the provider and can fail
to resume; their references remain available rather than becoming new sessions.

`weft-agent-mode` saves hosted tab references, names, groups and order to
`$XDG_STATE_HOME/weft/emacs-agents.json`. Failed restores retain their references.
While enabled, normal local Claude/Codex starts, including panel `+` and provider
commands, use Weft automatically. `weft-agent-auto-host` selects the providers;
set it to nil to opt out. Each effective command, directory, process environment
and MCP configuration gets an immutable reusable profile. Provider model and
permission defaults remain in agent-shell; saved tabs retain their provider UI.
The resolved Emacs environment is stored in private broker state and passed as process
environment, never command-line arguments. Upgrade and restart the broker before
enabling automatic hosting with a newer Emacs integration.
Profile discovery lists only names and directories, not launch credentials.

The broker retains at most 128 conversations and 128 launch profiles. Close all
views of an old conversation, then use `weft agent forget SESSION_ID` to retire
its broker reference; the provider's own history is untouched. This also removes
its automatic profile when no other session or attachment uses it. Use
`weft agent forget-profile PROFILE` to remove an unused launch profile. Busy or
attached sessions and profiles still in use cannot be forgotten. No conversation
is silently evicted to make room.

Explicit native resumes/forks, TRAMP directories and command-prefix launches
retain their direct transport. Use `weft-agent-connect` for an explicit remote
profile. Automatic hosting does not opt a session into collaboration or send
prompts to peers; it makes the session available for later attachment and recovery.
Existing direct agent-shell sessions are not adopted: finish their active turn,
close the direct connection, then explicitly import their provider ID with
`weft agent import PROFILE PROVIDER_SESSION_ID` and select the returned session.

`WEFT_AGENT_SOCKET` selects an isolated agent endpoint for testing.
`make check` includes broker and transport tests; `make check-agent-emacs` runs
the tab/observer ERT tests through an existing Emacs daemon.

## Isolated workspace and owner console

```sh
weft workspace-daemon
weft connect-workspace
weft workspace-eval '(zone-set! (quote status) (quote text) "Ready")'
weft owner view
```

The workspace requires Linux user namespaces and Bubblewrap. Its long-lived worker
has restricted Scheme bindings, read-only runtime sources and `/gnu/store`, a
private temporary directory, and isolated process/network namespaces. It has no
home directory, owner token, session bus, or host workspace socket. Evaluation
has allocation and time limits; the worker has a 1 GiB address-space ceiling.
The host broker stores explicit definitions, values and zones under
`$XDG_STATE_HOME/weft/workspace.scm` (default `~/.local/state/weft/workspace.scm`).
Its socket is `isolated.sock`; the trusted endpoint uses `workspace.sock`.
On startup, `room.scm` is copied through Turso into the new database if absent.
The original database remains as a recovery backup. Migration refuses to run
while an older daemon holds `room.sock.lock`. Relaunch MCP clients after the
daemon upgrade so their bridges connect to `isolated.sock`.
Ordinary definitions survive connections but not worker restarts.

Load `elisp/weft.el` and run `M-x weft-console`. The Guix package installs it
on Emacs's site load path. The native console renders text, metrics, tables and
wiring, lets the owner reorder zones, and shows exact effect requests with
Approve/Reject controls. `g` refreshes, `e` evaluates Scheme, `m` moves a zone
first, and `s` lists existing sessions. Rendering never evaluates zone content.

```scheme
(zone-set! 'counts 'table '(("State" "Count") ("Ready" 3)))
(zone-set! 'flow 'wiring '(("build" "review") ("review" "owner")))
(effect-propose! 'notify "Build completed")
(effect-propose! 'write-file '("/absolute/new-file.txt" "Exact contents\n"))
(effect-propose! 'run '("/absolute/project" ("make" "check")))
(effect-propose! 'session-send '("codex:THREAD-ID" "Inspect the failed build"))
```

Proposals cannot execute from the isolated evaluator. Owner decisions use a
private 256-bit capability held outside the worker and must match the entire
immutable proposal. Each approval is single-use. The broker records `executing`
before calling a connector; interrupted effects require a fresh owner decision
on a new proposal. Creation of files is exclusive: existing files are never
overwritten. Commands use literal argv, run for at most 40 seconds and return
bounded output. Archive decided requests from the console to free history space.

The CLI alternative is `weft owner approve ID '(TYPE PAYLOAD)'` or `reject`.
`weft owner inspect` returns the snapshot; `weft owner view` returns JSON.
Owner credentials are local-user capabilities, not protection against other
programs running as that user. Do not give isolated clients the maintenance
endpoint or owner-token file.

Session rows can include `tty` and `pid` for the session's terminal and
`delivery` (`codex-send` or `watch-wait`). Codex terminals are linked to a
thread only when started as `codex resume ID`; process rows then report `thread`.

### Claiming paths

Agents are honest but uncoordinated, so Weft records who is working where and
the harnesses refuse edits that would collide:

```scheme
(claim! "codex:THREAD-ID" '("/home/me/doc/projects/hearth"))  ; at handoff
(claim-check "claude:SESSION" "/home/me/doc/projects/hearth/plan.org") ; => "codex:THREAD-ID"
(claim-release! "codex:THREAD-ID")
```

Hosted sessions register automatically. Holders must identify an active registered
session; claims reference its database row and current turn. Paths are canonicalised, so symlinks and
not-yet-created files resolve to the claimed location, and a directory claim
covers everything below it. The broker releases transient claims when their turn
finishes or is interrupted. `#:sticky #t` keeps ownership across turns until
explicit release, session retirement, or 15 minutes without a client attached
to the session, which covers reattaching after a broker restart. Unversioned
Stop hooks cannot release a
newer turn's claims. Every release emits
`(topic resource-released)`, so a blocked agent can `watch!` it and `weft wait`.
`weft claim`, `weft release` and `weft claim-check` do the same from a shell.
Legacy claims without verified ownership remain visible as quarantined records
and protect their paths while their holder has a client attached; migration
retries cannot resurrect released records.
Direct/native sessions remain discoverable but cannot acquire claims without
broker-owned execution. Pending wake-ups survive restart. Dispatch commits before
external execution; an interrupted send is reported with an uncertain outcome
and is not replayed.

Configure `weft claim-hook claude` as a Claude `PreToolUse` hook for
Edit/Write/MultiEdit/NotebookEdit and `weft claim-hook codex` as a Codex
`PreToolUse` hook. It reads the harness's own `session_id`, so an agent cannot
choose its identity, and exits 2 naming the holder when another session holds
the path. It fails open when Weft is down. Shell writes bypass these hooks.

Commits are covered by Git's own hooks instead. Register them in the global Git
configuration, where they run alongside each repository's hooks:

```ini
[hook "agent-claims"]
	event = pre-commit
	command = weft git-hook pre-commit
[hook "agent-attribution"]
	event = post-commit
	command = weft git-hook post-commit
[notes]
	rewriteRef = refs/notes/agents
```

The committing session comes from `CLAUDE_CODE_SESSION_ID` or `CODEX_THREAD_ID`,
which the harnesses set for their shell commands; a commit made by hand has
neither and is never refused or attributed. `pre-commit` refuses staged paths,
both sides of a rename included, that another session holds. `post-commit`
records the session as a note in `refs/notes/agents`, which `git push` leaves
local and `notes.rewriteRef` carries through amends and rebases. `weft
commit-owner REPO REV...` prints each commit's session, status and name, and
`(commit-owner REPO REV)` returns the same in the trusted workspace, so an
unpushed commit can be traced to the session that has to publish it.
`weft claim-check --self PATH...` checks paths for whichever session runs the
command, for tools that write files outside the harness hooks.

## Existing sessions and completion messages

`session-send` accepts an existing Emacs ACP buffer name or `codex:THREAD-ID`.
ACP delivery preserves unsent user input and queues behind busy turns. Native
Codex delivery uses its existing app-server control socket and task queue,
without replacing the model or permissions. It does not type into terminals.
`weft codex-list` lists native tasks; the console lists both adapter types.
Sending to a session is an approved effect; receipt means queued, not completed.

Configure a Claude or Codex `Stop` command hook as `weft notify-hook claude` or
`weft notify-hook codex`. The hook consumes JSON on stdin and posts a bounded
completion message to the maintenance workspace's owner inbox and notifies
watchers of the hook's `session_id`. Configure
`owner-notify!` there for desktop delivery. Merely connecting an MCP client
does not enable automatic completion messages.

GPL-3.0-or-later. See `LICENSE`.
