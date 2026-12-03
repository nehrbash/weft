# Stage protocol (`weft-stage/1`)

The owner stage bridge lets a viewer (Hearth) display and control a workspace
over one authenticated channel. Weft owns state, leases and decisions; the
viewer renders and sends intents.

## Channels and authority

| Channel | Authority |
|---|---|
| `weft stage-bridge` (stdio) | Owner. The bridge process reads the host owner-token file and calls the workspace's `stage`, `stage-snapshot`, `stage-look` and `stage-expect` owner operations. Whoever can start it as the host user is the owner, exactly as for `weft owner`. |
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
| `act` | `generation zone revision port value` | `input` |
| `layout` | `generation epoch layout:[{zone,x,y,width,height}]` | `layout EPOCH ((zone x y w h)…)` |
| `route` | `generation epoch op:add\|remove route [from to]` | `connect` / `disconnect` |
| `control` | `generation op:take\|release\|lock\|unlock` | `take-control` `release` `lock` `unlock` |
| `answer` | `generation id answer` | `answer` |
| `decide` | `generation id expected decision` | owner `decide-generation` (exact-content effect approval) |
| `renderer-report` | `generation zone revision state status summary errors inspection?` | `render-report VIEWER ZONE REV STATE STATUS SUMMARY ERRORS [ARTIFACT]` |

Mutating methods are `act layout route control answer decide renderer-report`.
Results: `snapshot`/`wait` return the snapshot object; others return
`{value, revision}`. Domain refusals keep the domain's code (`stale-generation`,
`stale-revision`, `stale-epoch`, `locked`, `not-driver`, …).

Snapshots contain `{protocol, generation, revision, workspace, zones, layout,
routes, control:{locked,driver,epoch}, participants, decisions, effects}`.
The revision includes effect changes; `workspace` fences effect decisions.

## Fencing

Every mutation (`act layout route control answer renderer-report`) runs on the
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

On EOF the bridge releases an owner takeover it made (`stage-expect GEN release`);
a deliberate `lock` stays. A killed bridge leaves the takeover to the domain's
lease expiry. The bridge never joins participants (the host auto-joins verified contexts, and a re-join
revokes the driver's lease); `provenance` on `snapshot` lists agent participants with `verified:false`
and the broker's reachability.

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
envelopes carry a bridge-generated `connection` field next to the token; it is
host context on the authenticated channel, usable to attribute render reports.

Trust limit: any process running as the host user can open the owner socket or
read the owner token file, exactly as with `weft owner`; the isolated agents cannot.

## Domain hooks

Owner operations in `isolated.scm`, token-gated like `decide`: `stage (OP . ARGS)`,
`stage-snapshot`, `stage-look [ZONE]`, `stage-expect (GENERATION OP . ARGS)`, and `#:console-evaluator` for the independent listener.
`value` is JSON text: the dispatch alist `{"ok":true,"value":…,"revision":n}` or
`{"ok":false,"code":…,"message":…}`. A thrown `(error "code: message")` is mapped
to a code.

## Not implemented here

No browser transport and no multiplexing: a connection serves one request at a
time, so a viewer keeps `wait` on a second connection. Media kinds beyond what
the domain registry marks `supported` are not rendered; the bridge carries no
kind knowledge.
