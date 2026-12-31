# Stage protocol (`weft-stage/1`)

The owner stage bridge lets a viewer (Hearth) display and control a workspace
over one authenticated channel. Weft owns state, leases and decisions; the
viewer renders and sends intents.

## Channels and authority

| Channel | Authority |
|---|---|
| `weft stage-bridge` (stdio) | Owner. The bridge process reads the host owner-token file and calls the workspace's `stage`, `stage-snapshot`, `stage-look`, `stage-image` and `stage-expect` owner operations. Whoever can start it as the host user is the owner, exactly as for `weft owner`. |
| `weft stage-connect HOST` | Same, from another machine: `weft-transport stage-ssh HOST` runs fixed-argv `ssh -T -o BatchMode=yes -o StrictHostKeyChecking=yes -- HOST 'exec $HOME/.guix-home/profile/bin/weft stage-bridge'`. No caller text reaches a shell. |
| Isolated MCP endpoint | Participant only. It cannot present the owner token and cannot start the bridge. |

The trusted local endpoint (`weft connect`) is full user authority and is not
sandboxed; the bridge adds no restriction there.

Authority is never taken from a request field. Params containing `token`,
`owner`, `authority`, `channel`, `connection` or `principal` fail with
`forged-authority` before reaching the domain.

## Framing

One JSON object per line, at most 1 MiB of UTF-8 per direction, strictly one
reply per request, no pipelining. Oversized requests are drained to the newline
and answered `frame-too-large`; oversized replies become a small error with
the same code. The bridge then continues serving. An oversized error ID is
replaced with null. The SSH relay times out an exchange after 10 s and never retries; an
outcome after a timeout or close is unknown and the client must take a fresh
snapshot. Open a second connection for `wait` so the first stays responsive.

Request `{"id":…, "method":…, "params":{…}}`. Reply
`{"id":…, "ok":true, "result":{…}}` or
`{"id":…, "ok":false, "error":{"code":…, "message":…}}`.

## Methods

| Method | Params | Domain op |
|---|---|---|
| `hello` | | none; returns `{protocol, connection, channel:"owner", methods, provenance}` |
| `snapshot` | `generation?`, `revision?` | `snapshot`; `{unchanged:true,…}` when both match |
| `wait` | `generation`, `revision`, `seconds ≤ 6` | repeated `snapshot` every 100 ms; returns the snapshot once it moves |
| `look` | `zone?` | `look [ZONE]` |
| `image` | `generation zone sha256` | owner `stage-image GENERATION ZONE SHA256`; returns `{zone, revision, sha256, mime:"image/png", base64}` |
| `act` | `generation zone revision port value` | `input` |
| `layout` | `generation epoch layout:[{zone,x,y,width,height}]` | `layout EPOCH ((zone x y w h)…)` |
| `route` | `generation epoch op:add\|remove route [from to]` | `connect` / `disconnect` |
| `control` | `generation op:take\|release\|lock\|unlock`, `epoch` (release only, required) | `take-control` / `release EPOCH` / `lock` / `unlock` |
| `answer` | `generation id answer` | `answer` |
| `remove` | `generation zone` | `remove` (any participant's zone) |
| `decide` | `generation id expected decision` | owner `decide-generation` (exact-content effect approval) |
| `renderer-report` | `generation zone revision state status summary errors inspection?` | `render-report VIEWER ZONE REV STATE STATUS SUMMARY ERRORS [ARTIFACT]` |

Mutating methods are `act layout route control answer decide remove renderer-report`.
Results: `snapshot`/`wait` return the snapshot object; others return
`{value, revision, epoch}`, where `revision` is the raw stage revision and
`epoch` the driver epoch after the operation. Domain refusals keep the domain's
code (`stale-generation`, `stale-revision`, `stale-epoch`, `driver-held`,
`locked`, `not-driver`, …).

Effect decisions return null for `revision` and `epoch`; refresh the snapshot
to observe their outcome.

Snapshots contain `{protocol, generation, revision, stageRevision, workspace,
zones, layout, routes, control:{locked,driver,connection,epoch}, participants,
decisions, effects}`. `revision` is the wait cursor and includes effect and presence
changes; `stageRevision` is the raw stage revision, comparable with a result's
`revision`. `workspace` fences effect decisions. `control.connection` is the
owner connection holding the driver lease, `"cli"` for owner requests without a
bridge, or null when an agent or nobody drives; compare it with `hello`'s
`connection` to tell this console from another.

The participant roster combines durable stage identities with all live sessions
from the configured broker, including sessions that have never evaluated workspace
code. It contains at most 256 records: 128 durable identities and 128 live-only
identities. Discovery does not enroll a session or grant authority; live-only
records have `verified:false`. Durable identities and retirement take precedence
when the same ID appears in both sources.

Agent participants carry `presence`: `working`, `idle`, `offline`, or `unknown`.
Those with a hosted session carry its `title`.
The host matches broker owner and participant identity. Active sessions take
precedence over idle sessions; retained or absent durable identities are offline.
Live-only identities disappear after a successful inventory marks them retained
or absent. Failed or malformed discovery retains their last observed membership
as unknown; a different broker owner also makes durable identities unknown.
Presence is observed on snapshots and is not persisted. `verified` describes
stage credential verification and `retired` describes admission; neither proves
liveness. Viewers show cached presence as unknown when disconnected. Durable
offline and retired records remain available for attribution and history.

## Conversations

When a broker client is configured, `hello.methods` also advertises private
conversation operations. These run in the owner bridge; they never enter the
shared workspace evaluator, snapshots, zones, or render reports. A participant's
`origin` identifies its broker owner, and `participant` must resolve in that
broker's inventory. Opening a view attaches an existing session. It does not
create another provider session.

| Method | Params |
|---|---|
| `conversation-open` | `participant origin session?` |
| `conversation-poll` | `handle` |
| `conversation-prompt` | `handle text` |
| `conversation-cancel` | `handle` |
| `conversation-permission` | `handle id option` (null declines) |
| `conversation-close` | `handle` |

Each returns a conversation snapshot: `handle`, `participant`, `session`, `title`,
`state`, `busy`, `controller`, `revision`, `notice`, `historyGap`, `truncated`,
`messages`, `permissions`, and `candidates`. States are `choosing`, `connecting`,
`ready`, `error`, and `closed`. If several sessions match, choose an explicit
`candidates[].session` with another open call. Handles belong to one bridge
connection and are fenced by broker owner, generation and attachment token.

Messages contain `id`, `role`, `type`, `text`, and `status`. Permissions contain
`id`, `title`, `text`, `options:[{id,label}]`, and `truncated`. A truncated
permission cannot be approved. Active turns can be observed from multiple views;
only the view that submitted a turn can cancel it or answer its permissions.
Opening and polling advance the handshake without waiting for a provider turn.
Transport failure requires explicit reopening; submitted work is never replayed.

Closing an idle or observing view detaches it. A frontend hiding its own running
turn must retain and poll that handle until completion, exposing pending
permissions to the owner. Disconnecting its bridge abandons the controller:
the broker declines its pending and future permission requests. It does not
send a cancellation to the provider.

The reusable `(weft conversation)` module accepts a broker request procedure;
it has no renderer or workspace dependency. A bridge holds at most four
attachments, each with at most 128 messages and 256 KiB of retained message JSON.
Snapshots are capped at 512 KiB. Missing or clipped history is explicit.
Frontends must keep conversation text out of shared render data, screenshots,
and semantic inspection, including captures in flight when a view opens.

## Documents

A `document` zone's data is `{format, source}`: `markdown` or `org` text of at
most 65536 bytes, with 262144 bytes for all documents on the stage. The viewer
typesets it and scrolls it inside the zone. Clicking a web or mail link opens it
for the owner; any other target is refused with a notice.

## Views

A `view` zone's data is `{root: node}`: a panel drawn by components that live in
the isolated worker. A node is `{type, key, options, children}`, or `text` in
place of `children`; `type` is `row`, `column`, `scroll`, `box` or `text`, and
options name theme colours rather than give them. The host checks the shape and
limits (600 nodes, 48 levels); the viewer checks what the options mean and
refuses anything Hearth's own components could not have drawn.

A node with `press: true` can be pressed: `act` with port `press` and the node's
key. The host answers when the input is accepted, then queues the press to the
worker, which runs the action as the zone's author and publishes the new tree,
so the result arrives as a later revision. The string an action is or returns
is emitted on port `action`. Actions never leave the worker, and none can be
more than its author could do. A press that fails appears in the evaluation log.

`view-show!` saves the definitions as `%view:ID`. After a worker restart the
first press or update draws the view again from them, with fresh state.

## Images

An `image` zone's snapshot data is metadata only: `{alt, width, height, bytes,
sha256}`. Snapshots, waits and agent `look` omit the source PNG, so it does
not cross SSH on every revision. Rendered inspection PNGs remain available through `look`. Fetch them with `image`, which is read-only:
it needs no baseline, never drives and never changes a lease. The host answers
`stale-generation`, `unknown-zone`, `not-image`, `stale-image` (the zone's
hash moved; re-snapshot and fetch the new hash) or `invalid-data`. The bridge refuses a malformed
request (`sha256` must be 64 lowercase hex) with `bad-args` and refuses a reply
whose `zone` or `sha256` differs from the request. Cache only the hashes the
current snapshot references, and refetch after reconnecting.

## Fencing

Every mutation (`act layout route control answer remove renderer-report`) runs on the
host as owner op `stage-expect GENERATION OP ARGS`: the host compares
GENERATION with the stage's current generation inside the same dispatch and
answers `stale-generation` on mismatch. A host restart after the viewer's
snapshot is therefore refused by the host, not by the bridge's cache. The bridge
adds two cheap local refusals: `baseline-required` until this connection has a
snapshot, and `stale-generation` when `params.generation` differs from that
snapshot. Any `stale-*` error clears the baseline, so a retry fails until the
viewer re-snapshots: stale actions are never replayed. The domain additionally
checks zone revisions and the driver epoch. `decide` uses the existing
`decide-generation` owner op with the snapshot's `workspace` generation.

## Evaluations

| Method | Params |
|---|---|
| `evaluate` | `code scope:workspace\|trusted` |
| `evaluations` | `cursor?` |

`evaluate` returns `{tag}` at once and runs the code on its own thread, for at most
50 seconds, so a slow evaluation never holds up the bridge. In the isolated
workspace it runs as the `owner` participant with owner stage authority; `trusted`
runs in the unsandboxed workspace. `evaluations` returns
`{cursor, entries}` oldest first, or `{unchanged:true, cursor}` when `cursor` still
matches. Entries are
`{id, at, who, code, tag, scope, status:queued|running|ok|error, value, output, ms, times}`.
The workspace's log keeps its last 100 evaluations in memory, by every participant, and
counts an identical repeat in `times`. Trusted evaluations by agents are not listed.

## Driving lease

Only `layout` and `route` drive. Each carries the observed `epoch`; the host
refuses `driver-held` when another owner connection holds the lease, then
`stale-epoch` unless the epoch is current. With an agent or nobody driving, an
accepted command takes the lease for this connection (epoch + 1) and applies
the change atomically; from the holder it renews the lease without changing
the epoch. Use the returned `epoch` for the next command. `control take` is
unconditional owner priority: it preempts any driver and returns the new epoch.
Refused commands are never replayed; drop the optimistic change, re-snapshot and
offer Take. `act`, `answer`, `decide` and `renderer-report` never drive and never
change the lease. `lock` fences agents only; neither `lock` nor `unlock` revokes
an owner lease. The owner lease expires 60 s after its last take or accepted
driving command; polling does not renew it. A restart revokes every lease.

`control release` releases only when this connection holds the lease at that
epoch. On EOF the bridge sends `stage-expect GEN release EPOCH` for the lease it
last obtained (from `take` or an accepted `layout`/`route`), so closing one
console never releases another's lease or a newer one; a refusal there is
harmless. A killed bridge leaves the lease to expiry.

The bridge never joins participants (the host auto-joins verified contexts, and
a re-join revokes the driver's lease); `provenance` on `snapshot` lists agent
participants with `verified:false` and the broker's reachability.

## Render reports and look

`state` is `presented`, `offscreen` or `unavailable` and is reported truthfully:
an offscreen image is labelled offscreen in `look`. `inspection` is
`{mime?:"image/png", base64, width, height, source?}` and nothing else; the bridge
accepts inline bytes only (PNG signature, ≤ 700 KB of base64) and refuses any path
or extra field, so a report can never make the host read a file. It becomes the
core artifact `{png, width, height, source}` (source defaults to `hearth-overlay`).
VIEWER is the bridge's own connection id, never a caller field (`connection` is
rejected as forged authority). Reports do not bump the stage revision.

Agents read them without owner authority: the isolated socket answers
`{operation:"look", zone?}` through `serve-workspace #:look`, and
`weft connect-workspace` lists two MCP tools beside `evaluate`:

- `look {zone?}` returns the JSON render data with image bytes stripped, the errors in the text, and one
  PNG image block per viewer (at most 4) labelled `zone / viewer (state)`.
- `wait {generation, revision, render_seq, seconds ≤ 20}` returns the same once the revision or
  `render_seq` moves, or at the deadline.

MCP accepts the host's look data as `zones[].render.viewers[]` or the core `zones[].renders[]`, with the artifact
bytes under `base64` or `png`. When the host sends no `render_seq`, MCP derives one from each viewer's
revision, state, status and artifact hash, so a render report alone wakes `wait`.

## Linked views

Routes are one hop. `act` (owner) and `stage-emit!` (agent) share one typed,
atomic delivery: the value is coerced for every active route leaving that
output port, each target input is updated in one transaction, and a target's
own outputs are never emitted, so links never cascade and cycles are harmless.
A value that fails on any active route refuses the whole emission and names the
route; nothing is partly delivered.

`stage-emit! ZONE PORT VALUE [EXPECTED-REVISION]` is the agent's emit. It is
queued like other sandbox stage writes and needs a verified participant who is
the zone's writer (the author, or anyone when the zone is `shared`); an
anonymous caller or a non-writer is refused. It does not need or change the
driving lease, which governs arrangement, not content. `EXPECTED-REVISION` is
the zone's revision from `look`; a mismatch is refused `stale-revision`. A
refused emit surfaces in the evaluation's `output` and makes its status
`error`; read the result on the next call.

A table's `selection` (index) output and a derived `row` output (a record keyed
by column name, available only when column names are unique) feed an
inspector's `value` input as `table.row -> inspector.value`. A republish keeps
the selection on the row with the same key and re-delivers the new `selection`
and `row` along their routes (target revisions bump, providers are kept). The key
is the optional `key` column of the object form
`{columns: [name], rows: [[cell]], key?: column}` (vectors), else the first
column when its values are unique in both the old and new data. When the key
column changed, keys are not unique, or the selected key is gone, the selection,
the derived row output and the delivered values clear, and the same index is never
reinterpreted as a fresh selection. A re-delivery that any route rejects falls
back to that clear; the publish itself never fails downstream. Publishing a zone
still clears its own routed inputs, so publish dependents before the source.

`patch-rows ZONE UPSERTS DELETES` (sandbox `stage-patch-rows! ID #:upserts
#:deletes`) changes a keyed table in place: each upsert is a full row replacing
the row with the same key or appending, each delete is a key value. It needs a
unique key column, keeps the 1000-row limit, and shares the publish path, so the
selection, routes and render reports behave as for a publish. Only the zone's
writer may patch.

A `graph` zone is semantic data; the viewer owns layout:
`{nodes: [{id, label?}], edges: [{from, to, label?}]}`. At most 64 nodes and 128
edges. A node `id` is 1..64 characters of letters, digits and `-_.:/`, unique in
the graph; a node `label` is 1..64 characters (default the id); an edge `label` is
0..64 characters (default empty). Edge ends must be node ids, at most four edges
may share an ordered pair (self-loops included), and any other key (groups,
coordinates, neighbors) is refused `invalid-data`. Omitted `nodes` or `edges` mean
empty; when supplied they must be arrays, so false, null and scalars are refused. Normalized data always carries `label` on every node and edge.

A graph's `selection` output is a node id and must name a current node; an index
or unknown id is refused `invalid-port` (a non-string says the selection must be a node id string). Its derived `node` output is the flat
record `{id, label, in_degree, out_degree}` (parallel edges and each self-loop
count), so `graph.node -> inspector.value` and compatible forms connect; `node`
is not directly emittable. Any change to graph content (labels, edges, node set
or order) clears `selection`, `node` and the downstream values those routes
supplied; an identical republish keeps them. Stable ids do not promise selection
retention across edits.

## Live panels and identity

`stage-follow! ID KIND SAVED-NAME #:access` (isolated workspace only) binds zone
`ID` to a saved value. The host publishes the saved value immediately and again
in the same evaluation whenever any later evaluation changes that saved value,
including an anonymous `weft workspace-eval '(saved-set! ...)'` run by a host
timer. Publishes run under the binder's stored participant id, so the binder's
credential is needed once, at bind time. At most 16 zones follow; bindings persist
in the workspace snapshot; `stage-unfollow! ID` (binder only) ends one; a binding
is dropped, with a reported error, when its binder is retired, its saved value is
removed or its zone is removed. A saved value the kind rejects reports
`follow ZONE invalid-data: ...` and leaves the zone unchanged. `(stage-follows)`
lists bindings. The sandbox has no clock-driven refresh; the host scheduler
supplies time.

`(whoami)` returns `verified`, `participant`, `session`, `credential-id`,
`provider` and `reason` for the calling MCP connection, never the credential, and
`(stage-credential)` returns its `verified` flag. A refused stage write or effect
proposal names the caller and the reason. The connection is credentialed only
when it is the `weft-workspace` server the broker injects into a hosted session; a
second plugin-supplied copy carries no credential.

A route whose field schemas stop matching after a content change stays in the
route list but is inactive with a reason, and reactivates once compatible.
Invalidating a route deletes only the inputs it provided.

Snapshot routes carry `state` (`active` or `inactive`) and `reason` (a string
when inactive, otherwise null). Each zone port carries `fields` (null, or a list
of `{name, type, required}` describing a record port), `available` (boolean)
and `reason` (a string when unavailable, otherwise null). The derived `row`
output on a table is not directly emittable: `stage-emit!` on it is refused.
Public `inputs` keep their current value shape.

Each target input (zone, port) has one current provider route: a later
delivery replaces it, and disconnect or invalidation clears only values that
route provided, so unrelated fan-in values stay. Publishing a zone clears its
routed inputs, so new content wins until the next delivery. Concurrent writers
are last-write-wins in host order. Clearing removes the input or output; it
never emits null.

## Participant channel

Participants are never the owner channel. `weft connect-workspace` sends
`WEFT_PARTICIPANT_CREDENTIAL` as the envelope field `credential`. The isolated
host verifies it with the broker (`participant` op; the broker owner must match)
through the `participant-verifier` parameter and calls the evaluator as
`(evaluator code seconds CONTEXT)`:

- verified: `(("verified" . #t) ("participant" . …) ("sessionId" . …) ("provider" . …) ("credentialId" . …) ("owner" . …))`;
- presented but refused or unverifiable: `(("verified" . #f) ("error" . TEXT))`, so the evaluator can refuse privileged
  stage work instead of treating the caller as a named agent; the reply carries `credential-error`;
- no credential: a two-argument call, anonymous and unverified.

`credentialId` changes when the broker rotates the credential; the evaluator
should fence a lease held under another id. `WEFT-OWNER` requests never take a context.

## Owner priority

`serve-workspace` takes `#:console-evaluator`; with a path from `#:console-path`
or the `console-socket-path` parameter it serves a second listener
(`isolated.sock.console` under `weft workspace-daemon`) on its own thread, so an owner
request is not queued behind a running agent evaluation. The console evaluator
must not sync the worker. Console effect approvals persist the atomic
pending-to-executing transition, then run the connector on a background thread.
An interrupted execution is never replayed. `weft stage-bridge` prefers that socket when present. Owner
envelopes carry a bridge-generated `connection` field next to the token. It scopes the
driver lease and names render-report viewers; it is never authority. Absent
means the legacy identity `"cli"`; a value other than 1–128 characters of
`[A-Za-z0-9._:-]` is refused with `Invalid owner connection identity`.

Trust limit: any process running as the host user can open the owner socket or
read the owner token file, exactly as with `weft owner`; the isolated agents cannot.

## Domain hooks

Owner operations in `isolated.scm`, token-gated like `decide`: `stage (OP . ARGS)`,
`stage-snapshot`, `stage-look [ZONE]`, `stage-image (GENERATION ZONE SHA256)`, `stage-expect (GENERATION OP . ARGS)`, and `#:console-evaluator` for the independent listener.
`value` is JSON text: the dispatch alist `{"ok":true,"value":…,"revision":n,"epoch":e}` or
`{"ok":false,"code":…,"message":…}`. A thrown `(error "code: message")` is mapped
to a code.

## Not implemented here

No browser transport and no multiplexing: a connection serves one request at a
time, so a viewer keeps `wait` on a second connection. Media kinds beyond what
the domain registry marks `supported` are not rendered; the bridge carries no
kind knowledge.
