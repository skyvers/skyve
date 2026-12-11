# Plan: Agent phase 2 - Full operation coverage

9 December 2026. Mike accepted every recommendation, P1 to P15, under
[Decisions confirmed by Mike](#decisions-confirmed-by-mike-9-december-2026); they are decisions 77 to 91 of
[plan_agent_mcp.md](plan_agent_mcp.md). Nothing in the plan is open. Research notes, read from `cockpit` b0cec0fb9a: `~/skyve-sail-work/agent-2/research/`,
cited below as R1 (grids and zoom), R2 (questions and content), R3 (the `agent` UX/UI and access), R4 (client-only
event actions, lookups, `ok`, the remaining refusals) and R5 (the browserless SAIL executor and parity), with their
section numbers (R1.6 is section 6 of R1).

## Summary

Phase 2 makes the conversation engine cover what a person can do on an edit view, so that an agent with a user's
`write` token can work through any view an application already has ([plan_agent_mcp.md](plan_agent_mcp.md),
implementation table row 2: "Full operation coverage: grids, zoom, lookups, content, questions; the `agent` UX/UI;
browserless SAIL executor"). It also builds the SAIL executor that runs scripts through the engine with no browser, and
the parity test that keeps the engine and the renderers from drifting.

Phase 2 is Large, so it is proposed as three sub-phases, each run as 1b was (streams, one combined review per stream,
an Opus correctness review, a phase gate, a report to Mike, stop) (P1):

| Sub-phase | Delivers | Size |
|---|---|---|
| **2a Rows and zoom** | The action policy that decides which actions need a person or are closed to agents (FOR-MIKE 5 of 1b), first; a zoom stack in the conversation; data grids and repeaters in the observation, with add, zoom, inline edit, remove and select; list grids, list repeaters and tree grids on a view; the `zoomIn` widget; a lookup's Edit and New; `ok` and `zoomOut`; a skeleton SAIL engine executor that drives the new operations | Large |
| **2b Questions, content, client events, the `agent` UX/UI** | Bizlet questions answered by the person (elicitation) or the agent (`answer`); content fields in the observation, clear, `attach` and `download`; emulation of SmartClient's client-only event actions (decision 53); the `agent` UX/UI in the admin router with access worked out per UX/UI (decision 19); membership widgets, geometry as WKT, read-only display widgets | Medium to Large |
| **2c The executor and parity** | The full engine executor in `skyve-sail`; parity layer 1 (the kitchen-sink and converters scripts' own assertions, run through the engine in H2, in the unit build); parity layer 2 (audit rows of a browser run and an engine run on one server, in the SAIL gate) | Medium to Large |

With no `<agentRoles>`, an application differs from 1b only by an annotation on some admin actions, a router entry
that serves no page, and the tools a `write` token lists.

## Scope

### In scope

**2a Rows and zoom**

1. **The action policy** (P2, P3). An annotation on an action class says that an agent may run it only after a person
   confirms (`human`), or never (`never`). The engine checks it wherever it runs an action: `action`, a widget's
   `server` handler during `set`, a grid's handlers during `select`, `add`, `remove` and `zoomOut`. `human` holds the
   operation for the person exactly as 1b holds `delete` (form elicitation where the client offers it, otherwise
   `humanConfirmationRequired`); `never` answers `notForAgents`. Admin's destructive and external-effect actions are
   tagged. It ships before, or with, grids: grid select is what makes Restore and Delete Backup reachable (R3.5).
2. **The zoom stack** (R1.6). A conversation holds a stack of frames: binding prefix, the child bean, its view, and
   (in 2b) its client override record. The top frame is the current bean: `observe`, `set`, `get`, `find`, `action`
   and the guard work against it. Only the root frame can `save`, `ok` or `delete`; `cancel` ends the whole
   conversation at any depth.
3. **Data grids and repeaters** (R1.1 to R1.5). The observation lists each grid on the current view with its
   columns, its first rows (typed values and bizId) and what it offers (add, zoom, remove, select, inline edit per
   column), worked out by the guard from the view and the bean. Rows are addressed by bizId (P4). Repeaters are
   read-only.
4. **List grids, list repeaters and tree grids on a view** (R1.3, R1.7). Rows come from the grid's list model with its
   parameters and filter parameters taken from the server bean; the engine builds its own criteria, and never takes
   them from the agent beyond `rows`' typed filter (P6). Zoom and add open the row in a new conversation, or as a frame
   when the grid continues the conversation. Select writes `selectedIdBinding` and runs the grid's selected handlers.
   A tree grid is a list grid with each row's parent id.
5. **Associations**: the `zoomIn` widget, and a lookup's Edit and New, as frames in the same conversation, as
   SmartClient does (R4.2). Leaving the frame fires the lookup's `edited` or `added` handlers (P5).
6. **`ok` and `zoomOut`** (R4.3). `ok` saves with `preExecute(OK)` and ends the conversation. `zoomOut` validates the
   child (as PrimeFaces' `ZoomOutAction` does), runs `preExecute(ZoomOut)`, pops the frame and runs the grid's or
   lookup's handlers. The observation lists `OK`, `Cancel` and `ZoomOut` where the view offers them, so an agent can
   see its exits.
7. **A component test** (R4.5). Fields inside a `component` work today by inheritance with no test; 2a adds one over
   an admin view that uses components.
8. **The engine executor skeleton** (R5.6). `SailEngineExecutor` in `skyve-sail`, with the steps that map to 1b's tools
   and an H2 runner that reports any other step as "not yet supported". Each 2a operation is accepted when the kitchen
   sink script that uses it runs through the engine.

**2b Questions, content, client events, the `agent` UX/UI**

9. **Bizlet questions** (decision 56; R2.1). The engine marks `set`, `action`, `save`, `ok`, `delete`, `add`, `remove`,
   `select` and `zoomOut` askable, and unmarks before the observation and `postRender`. A question rolls the call back
   and holds a pending question in the conversation (the tool, its arguments, the answers so far, bound to the
   principal, the conversation and the bean's lock, 5 minutes). Who answers is P7.
10. **Content** (R2.2; P8). The observation reports a content field's file name, type and size, never its bytes. `set`
    of `null` clears it. `download` returns a content field's file (an `image` block for images, an embedded resource
    for the rest), capped. `attach` stores a file given as base64 and sets the field through the `set` path, with the
    size, file-name and media-kind checks the browser upload makes, moved into a shared helper. A signature is refused
    (a person's act).
11. **Client-only event actions** (decision 53; R4.1). The engine emulates SmartClient's `setDisabled`, `setInvisible`,
    `toggleDisabled` and `toggleVisibility`, per frame, with conditions taken as of the last server answer (P9). The
    `clientOnlyHandler` refusal goes.
12. **The `agent` UX/UI** (decisions 19, 54; R3). A `<uxui name="agent">` entry in admin's `router.xml`, so every
    assembled application gets it. Access is then checked for `agent`, not any UX/UI, on the read and the write side
    (P10). Admin's menu names `agent` wherever it names `external`.
13. **The remaining widgets** (R4.5): `listMembership` and `checkMembership` set with a list of bizIds, checked against
    the candidates as a lookup's value is; geometry set and got as WKT; `progressBar`, `blurb`, `label` and `link` shown
    read-only in the observation.
14. **Refusals that say what they are** (R2.3, R2.4). Download, report, BizPort and upload actions, and background tasks,
    stay refused, with a message that names the kind and says nothing ran.

**2c The executor and parity**

15. **The full engine executor** (R5.2, R5.3): every SAIL step that has a meaning without a browser, display text turned
    into typed values with the attribute's converter (`BindUtil.fromString`), and typed values formatted back for
    `testValue`; the test strategy loop copied from `InterpretedWebDriverExecutor`, not extracted (R5.1.3); login as a
    principal built in-process; deletes confirmed through `AgentService.confirm` (P13).
16. **Parity layer 1** (R5.5.6; P14). The kitchen-sink and converters suites, and admin members 02, 03, 08 and 11,
    run through the engine executor in H2 in the unit build. Their assertions are the oracle. Known differences are a
    named table in the test, each with its reason.
17. **Parity layer 2** (R5.5; P14). One SAIL IT per chosen member, on a deployed server inside a backup bracket: the
    browser leg, then the engine leg over `/mcp`, each leg's audit rows normalised and compared operation by operation.
    In the SAIL gate Mike runs, not the unit build.
18. **Docs**: `docs/sail.md` ("Other executors" and the op-code checklist), `docs/architecture-design.md`'s agent
    section, `docs/skyve-12-changes.md`.

### Out of scope

- Download, report and print, BizExport, BizImport and upload actions (R2.3). A later phase, after the content transfer
  path is settled.
- Background tasks (R2.4). The refusal stays; a real version is Large and needs a status record that does not exist.
- A separate upload endpoint and MCP's draft file inputs (SEP-2356) (R2.2.4). P8 decides what 2b does instead.
- Questions with choices or text answers (the server-side questions spec lists them as later); a per-question "needs a
  person" flag (P7 d).
- Elicitation for clients on the 2025 revisions (it needs a stream `/mcp` does not have) and URL-mode elicitation.
- The `comparison` widget, chart and map data, `inject` and custom JavaScript (R4.5).
- SAIL steps with no meaning without a browser: `navigateTree`, `navigateMap`, `navigateCalendar`, `switchMode`, the
  four JavaScript steps, browser `call`s; `dataGridMove`, `dataGridLink` and `listMembershipMove` (reordering).
- Admin suite members that need the server: backup, restore, jobs, mail, the Control Panel (R5.4.4).
- Tasks (phase 3), OAuth, REST over the service.
- The browser-path list weaknesses (SmartClient and Vue request criteria, the implicit-parameter override): their own
  plan (`plan_list_access` on `skyve12`). The engine builds its own criteria, so it does not wait for them.
- Hiding admin views from agents (P3 explains why the policy is used instead).

### Locked assumptions (from the programme's decisions)

| Decision | What it fixes for phase 2 |
|---|---|
| 15, 16 | The view is the guard for everything an agent does for a person; grids, zoom and handlers included |
| 19, 54, 60, 67 | `agent` is the UX/UI name; with no agent view the generic view; access per UX/UI once the router names it (2b) |
| 20 | Exposure on by default for users with an agent role; an application can withhold through the `agent` UX/UI |
| 23 | Associations take an identity checked against what the widget would offer (rows of a grid, candidates of a membership) |
| 44 | Operation names are domain words, not SAIL step names; SAIL reaches the engine through an executor |
| 50 | Skyve's type names on the wire; decimals at the type's scale |
| 51 | The observation grows to grids, last in the order |
| 52, 69 | `confirmed: true` for a confirm text; a person confirms deletes and external effects, by elicitation or in the UI |
| 53 | Client-only event actions emulated per conversation, cleared at each server answer, conditions as of the last answer |
| 55, 72 | Affinity by the `Authorization` header; in-process locks |
| 56 | A bizlet question answers as a pending question |
| 64 | camelCase tools, `structuredContent` with an `outputSchema`, refusals as tool errors with a code |
| 66 to 76 | 1b's contracts: the nine tools, the store, the cache, the secret rule, scopes, the audit context, the rate key, `set` lists |
| Mike's conventions | Fail loudly; no repeated getters; no test seams in production code; plain imperative code; no Spotless; never bump `WEB_RESOURCE_FILE_VERSION`; servlets in web.xml with a Spring matcher |

### Decisions confirmed by Mike (9 December 2026)

Each kept its options and trade-offs for the record. Mike chose the recommendation for every one, and the plan is
written to those answers.

**P1. Split phase 2 into 2a, 2b and 2c.**

- (a) **Three sub-phases**, in the order above, each with its own streams, phase gate and report. 2a carries the risk
  (the zoom stack) and the safety fix (the action policy); 2b is four independent items; 2c needs 2a and 2b's
  operations.
- (b) Two: 2a as above plus questions; 2b the rest with the executor. Fewer gates, but the second half mixes the
  executor with four product items, and the parity run would find 2b's drift only at the end.
- (c) One phase. About 4,000 lines of product code and 6,000 of tests in one gate; too much for one review.
- *Decided, as recommended: (a).* Each sub-phase is about 1b's size, which ran in a day with all gates. 2b's items touch the engine
  in different places, so they can run as parallel streams.

**P2. How an action says that an agent needs a person, or may not run it** (FOR-MIKE 5 of 1b; R3.5).

- (a) **An annotation on the action class**, `@AgentPolicy(human)` or `@AgentPolicy(never)`, in
  `org.skyve.metadata.controller`. One place per action; it covers every view and customer override that declares the
  action; downstream code tags its own actions with no metadata change. Not visible in the view XML.
- (b) A property on the view's `<action>` (`ActionMetaData` already has `properties`). No XSD change, but per
  declaration: an action declared in the generic and desktop views must be tagged in both, and a forgotten one is open.
- (c) An attribute in `view.xsd`. Visible and proper, but costs the XSD copies, JAXB, the fluent builder and every
  reader of view metadata, and phase 3's task contract will define effect classes anyway.
- (d) Every action with a `confirm` text needs a person. Smallest code, but gates about 45 harmless actions ("Are you
  sure?" on a cache evict, Approve on the fixture), misses the dangerous ones with no confirm (`Backup`, `Create`,
  `Drop`, `Sync`, `DeleteTestData`), and ties security to UI wording.
- *Decided, as recommended: (a).* `never` exists because a form answer relayed by an MCP client is not strong enough for some
  actions (P3). Absent means today's rule (`confirmed: true` for a confirm text). Phase 3's task contract uses the same
  word, `human`, for its confirmation policy.
- *Changed after 2a (FOR-MIKE 7): a method instead of the annotation, `ServerSideAction.getAgentPolicy()` (a default
  returning `allow`), because app coders meet it on the interface they implement, and because a metadata-only action
  (behaviour XML) cannot carry an annotation: it declares `agentPolicy` on its `<action>`. Same reach as (a): one place
  per action, every view, customer override and handler; an override extending the action inherits it.*

**P3. Which admin actions are tagged, and no hiding of admin views.**

- `never`: `Truncate`, `TruncateAuditLog` (it can erase the audit rows of the agent's own calls), `Drop`, `Create`,
  `Sync` (schema DDL), `DeleteTestData`, `GenerateTestData`, `SwapCustomer`, `ExecuteQuery` (BizQL; whether it can
  update was not checked), `ExecuteSAIL`.
- `human`: `Restore`, `DeleteBackup`, `Backup`, `DropIndexing`, `Reindex`, `ReindexData`, `ReindexContent`,
  `RefreshDocumentTuples`, `SendNow`, `TestSend`, `CreateFiles`, `DeleteBatch`, `InviteUsers`, `CreateUsers`,
  `ResendActivation`, `SignOutEverywhere`, `CancelJob`, `RerunJob`, `DeleteCompletedJobs`, monitoring `Purge`, the cache
  stop, start and evict actions, and the Tag bulk actions (`Clear`, `TagAll`, `PerformCombination`,
  `BulkDocumentAction`).
- Views are not hidden. Data Maintenance and the Control Panel have no `<uxui>` list in admin's menu, so hiding them
  from agents would mean listing every other UX/UI by name, which would hide them from downstream applications' own
  UX/UIs (`supportCentre`, `kiosk` and the like, R3.4). The policy is the control; the DevOps role already limits who
  reaches them.
- *Decided, as recommended: as listed.* The stream checks each class before tagging and puts any it is unsure of in FOR-MIKE.

**P4. The tools for rows and zoom.**

- (a) **Seven tools**, row addressed by bizId:
  - `zoomIn {conversation, binding, row?}`: a data grid's row, or an association (the `zoomIn` widget, a lookup's Edit);
  - `add {conversation, binding}`: a new row of a data grid (zooms into it unless the grid is inline), or a new record
    for a lookup (New) or list grid;
  - `remove {conversation, binding?, row?}`: a data grid's row, or the zoomed-in row itself;
  - `select {conversation, binding, row}`: a grid row, for `selectedIdBinding` and the selected handlers;
  - `rows {conversation, binding, filter?, sort?, offset?, limit?}`: more rows of a grid than the observation shows;
  - `zoomOut {conversation}` and `ok {conversation, confirmed?}`.
  - Inline cells are set with `set`, whose items gain optional `grid` and `row` fields.
- (b) One `grid` tool with an `op` argument. Fewer tools to list, but each op has different arguments, so the schema
  becomes a union that clients handle badly (the Inspector already warns on 1b's typed `value` union).
- (c) Rows addressed by position, or by either. Positions move when a row is removed or the grid is sorted; the
  observation gives every row's bizId, and the SAIL executor turns a script's row number into a bizId itself.
- *Decided, as recommended: (a), bizId only.* A `write` token then lists 20 tools (13 in 1b), and 23 after 2b. New refusal codes:
  `zoomedIn` (save, ok or delete below the root), `notZoomedIn` (`zoomOut` at the root), `notForAgents` (P2).

**P5. Where SmartClient and PrimeFaces differ, which the engine follows** (R1.2, R4.2, R4.3).

| Behaviour | SmartClient | PrimeFaces | *Recommended for the engine* |
|---|---|---|---|
| Removing a grid row | In the browser; no `preExecute(Remove)` | `RemoveAction` on the server, `preExecute(Remove)` | **PrimeFaces**: the bizlet's rule runs |
| Leaving a zoom | ZoomOut applies the child | Validates the child (`validateBeanAgainstDocument`) first | **PrimeFaces**: an agent gets the child's errors before it leaves |
| Discarding a zoomed child's edits | No Cancel below the root | None | **Neither**: no discard; `remove` a new row instead |
| A lookup's Edit and New | Zoom into the association in the same conversation | Not offered | **SmartClient** (the only one) |
| A lookup's `edited`/`added` handlers | Not fired since #231 (by reading; not run) | Ignored | **Fire them**, as the metadata says, and fix SmartClient (P15) |
| `zoomIn` on an empty association | Refused ("cannot zoom empty reference") | Instantiates a bean | **SmartClient**: refuse; `add` makes a new one |
| A data grid's `onAdded` handlers | Never fired | Never fired | **Not fired**, and noted as dead metadata |
| `ok` | Save, then close | Save, then close; `preExecute(OK)` | Both agree |

*Decided: the engine follows the recommended column.*

**P6. List grids on a view.**

- (a) **In 2a.** Rows from the grid's list model with the bean's parameters and filter parameters; the agent's only
  input is `rows`' typed filter on the model's filterable columns, as 1a's `query` takes it. Zoom and add open a new
  conversation (returned in the answer) when the grid does not continue the conversation, and a frame when it does.
  Select is checked as a lookup value is (the row must be in the list with its parameters). A tree grid is a list
  grid with each row's parent id; expanding is not a concept.
- (b) Data grids only in 2a, list grids in 2b. Smaller 2a, but Restore's backups list is a list grid, so the action
  policy would ship ahead of what it guards, and half the kitchen-sink scripts' list steps wait.
- *Decided, as recommended: (a).*

**P7. Who answers a bizlet question, and what else may happen while one is pending** (R2.1.7).

- (a) **The person, through form elicitation, when the client offers it (2026-07-28 clients); otherwise the agent,
  through `answer {conversation, id, code}`.** The tool's description tells the agent to ask its user and not to
  guess. The answer is recorded with the call it replays.
- (b) Always the agent. Simple, but a model may answer yes to every "charge a fee?".
- (c) Always a person. Headless and older clients then cannot finish any operation that asks.
- (d) As (a), plus a flag on `Question` so the bizlet author marks questions that need a person. A Skyve API change;
  wait for a real case.
- While a question is pending, `set`, `action`, `save`, `ok`, `delete` and the row tools are refused
  `questionPending`; `observe`, `get`, `find`, `rows`, `answer` and `cancel` work. The browser's dialog is modal; the
  stored call must not run on state that has moved on.
- *Decided, as recommended: (a), with mutating calls refused while pending.*

**P8. Content: how the bytes travel** (R2.2.4). The `/mcp` body is capped at 64 KiB and read before the token is
checked.

- (a) Inline base64 only, within 64 KiB: files up to about 48 KiB. No transport change. Enough for a signature-sized
  image; not for a receipt photo, the prototype's motivating job.
- (b) **Check the token before reading the body, and allow a larger body only to an authenticated `write` token**, up to
  the content upload limit (`UPLOADS_CONTENT_MAXIMUM_SIZE_IN_MB`, default 10). `attach` then takes real receipts from a
  client program; a model still cannot write 13 MB of base64, but a host can. The reorder also stops an unauthenticated
  caller making the server read 64 KiB.
- (c) A separate token-authenticated upload endpoint returning an upload id that `attach` binds. Cleanest for large
  files, but a second protocol outside MCP that clients must learn; MCP's file-input proposal may land differently.
- Downloads: an `image` block or an embedded resource, capped at 1 MiB (a constant), with `ContentServlet`'s two checks
  and the view guard.
- *Decided, as recommended: (b), with the 1 MiB download cap.*

**P9. Client-only event actions** (R4.1).

- (a) **Emulate SmartClient** (the only client that applies them; PrimeFaces ignores them), with conditions snapshotted
  at each server answer, one override record per zoom frame, cleared at every operation that would give the browser a
  server answer. The observation adds `clientOverrides` when it is not empty.
- (b) As (a), with conditions evaluated live when the action runs. Simpler, and differs only when an earlier `set` had
  no handler; the parity run would need that case excluded.
- (c) Keep refusing `clientOnlyHandler`. 1b's behaviour; leaves `ConditionsFixture`'s 76 handlers unreachable.
- *Decided, as recommended: (a).* The toggles appear in no view, so the stream adds fixture handlers for them.

**P10. Access per UX/UI for agents** (R3.3).

- (a) **Per name, as for every other UX/UI** (decision 19). A menu item or role access with a `<uxui>` list reaches
  agents only if it names `agent`; one with no list reaches every UX/UI, agents included. Phases 1a and 1b are not
  released, so nothing an agent reaches today is taken from an installation. Admin's menu gains `<uxui name="agent"/>`
  wherever it names `external` (DataGroup, SecurityLog, the mail log, DocumentCreator, Reports, the audit list);
  desktop-only items (Tag, Snapshots, heap dumps, report designer) stay for people.
- (b) `agent` counts as `external` unless a list names `agent`. Keeps the most reach, but is unlike any other UX/UI and
  makes withholding awkward (a list must drop `external` to drop agents).
- (c) A negative form (`<uxui name="agent" exclude="true"/>`). An XSD and repository change for a need nobody has yet.
- *Decided, as recommended: (a).* The read tools (`describeSystem`, `describeDocument`, `query`) drop a module with no visible
  document or query.

**P11. Where the `agent` router entry lives.**

- (a) **Admin's `router.xml`**, which every application assembles, with one route whose criteria name module `admin`,
  so that an application's own `agent` UX/UI (none found, R3.4) is not masked by it.
- (b) skyve-war's global `router.xml`. Every downstream application owns a copy and would have to add it.
- *Decided, as recommended: (a).* `DefaultUxUiSelector` is unchanged: `/mcp` never selects a UX/UI, and `agent` is not offered as a
  mode to people.

**P12. What phase 2 leaves out** (R2.3, R2.4, R4.5). Download, report, print, BizExport, BizImport and upload actions;
background tasks; `comparison`; chart and map data. Their refusals name the kind and say that nothing ran.
*Decided: confirmed, as recommended.* The first four need the content path of P8 and a later phase of their own.

**P13. The SAIL engine executor** (R5).

- **Where it runs.** In-process on H2 (the engine already runs in H2 tests), not over `/mcp`, except in parity layer 2.
  A script's `login` builds an `AgentPrincipal` for the user, as the agent tests do; no token.
- **Deletes.** (a) **The executor confirms each delete through `AgentService.confirm`**, standing in for the person;
  no new bypass, and the confirm path is exercised. (b) A server setting that lets a test principal skip the person:
  a bypass in production code. (c) Refuse deletes in engine runs: 39 of the kitchen-sink script's steps fail.
- **Views.** (a) **The engine keeps the `agent` UX/UI** (the generic view), and a step that names a widget only a
  `desktop` or `tablet` view has is a listed difference. (b) The executor names the script's UX/UI, which needs a UX/UI
  carried on `AgentPrincipal` for tests only: a test seam in production code. 
- *Decided, as recommended: in-process, (a) for deletes, (a) for views.*
- *Corrected in 2a (FOR-MIKE 17): a script also reaches `human` actions (a kitchen-sink button, Data Maintenance's
  Restore), so the executor confirms any held operation through `AgentService.confirm`, as a person running the script
  would; a hold that comes back with a higher count is confirmed again, at most five times, then the step fails.
  After 2a, Mike decided how a step's `confirm` answers a hold: absent or `true` confirms it; `confirm="false"`
  declines it (the hold is left unconfirmed and the step checks the conversation did not change) and fails the step
  when nothing was held, as a browser step fails when no confirmation shows; the step's trace records each hold and
  its answer.*

**P14. Parity.**

- **Layer 1 in the unit build**, as 2c's gate: the kitchen-sink and converters suites and admin members 02, 03, 08 and 11
  through the engine in H2, every assertion that the browser suites pass held to, and a named table of known
  differences.
- **Layer 2 in the SAIL gate Mike runs**, on customer `demo` (it has the audit interceptor; `bizhub` has not):
  audit rows of the browser leg and the engine leg compared after normalising ids, versions, times, `{run}` tokens and
  the agent-only audit columns. `{run}` is normalised after capture, so `RunState` needs no new API.
- *Decided, as recommended: as written.* The converters suite's `dataEnter` and `testValue` pairs are, in effect, a test vector
  table for every converter, so they come first.

**P15. Bugs found on the way, outside the agent code.**

| Bug | Where | Since | *Recommended* |
|---|---|---|---|
| SmartClient `setDisabled` calls `_updateDisabledState`, which nothing defines, so a `setDisabled` handler throws and a rerender after it never runs (by reading; not run) | `editView.js:1633` | #231 (0e644f4974), on master, ee11, skyve12, cockpit | Fix on master (`this._setDisabled(...)`, as before #231), after a browser check on `AgentFixture`'s priority check box; it must be in before 2c's parity |
| SmartClient no longer fires a lookup's `edited` and `added` handlers after zooming out: the callbacks sit inside a grid-only branch (by reading; not run) | `editView.js:566-616` | #231 | Check in a browser with `ConditionsFixture`'s lookup; if confirmed, fix on master, or ask whoever owns #231 whether it was meant |
| A PrimeFaces handler made only of client-only actions builds `action('null')`, which would throw (by reading; not run) | `ComponentBuilder.java:1489-1493` | | Check with `ConditionsFixture` in PrimeFaces; fix on master if confirmed |
| Data Maintenance's generic view uses the confirm key `...trucate.confirm`, which no bundle has | `DataMaintenance/views/edit.xml:232` | On master | One-line fix on master |
| The programme plan says the list servlet does not check `canReadDocument`; it does (`SmartClientListServlet.java:305`) | `plan_agent_mcp.md` | | Corrected in this plan's commit |

*Decided, as recommended, except the branch: the browser checks first, then fixes on a branch off **`cockpit`**, not
master (Mike, 9 December 2026: master and ee11 are done; `skyve12` or `cockpit`, whichever makes more sense). `cockpit`
has `AgentFixture` and is 2a's base; the fixes reach `skyve12` when the cockpit is merged into it, which is before
`skyve12` ships (decision 35). The 2a orchestrator merges the branch into `agent-2`; Mike may merge it into `cockpit`
on its own (2a's stream S0).*

## Affected modules

| Module | 2a | 2b | 2c |
|---|---|---|---|
| `skyve-core` | `@AgentPolicy`; `ViewGuard` grid model, zoom prefix, lookup Edit/New, `zoomIn` widget; `ActionAvailability` grid operations | `ViewGuard` override record; display widgets | `ContextualExecutor` untouched; nothing else expected |
| `skyve-ext` | `AgentAnswer` codes; `AgentService` Javadoc | `DialogsProtocol` setter for answers; the shared upload checks (if they move here) | |
| `skyve-web` | Engine frames, grid and list operations, `ok`, `zoomOut`, the policy hold; tools and schemas; `McpServlet` hold texts | Questions, content tools, emulation, per-UX/UI access, read-tool changes; `McpServlet` body order and question elicitation | |
| `skyve-sail` | `SailEngineExecutor` skeleton and runner | Steps for 2b's operations | The full executor; layer 2 helpers |
| `skyve-war` | Admin action tags; fixture additions; H2 tests; the H2 SAIL runner base | Admin `router.xml`; admin menu `agent` names; toggle fixture handlers; H2 tests | Layer 1 test; layer 2 IT |
| docs | `skyve-12-changes.md`, architecture | the same | `sail.md` |

## Dependencies

- Phase 1b, merged into `cockpit` (b0cec0fb9a).
- P15's SmartClient `setDisabled` fix before 2c's parity run, and a browser check of the lookup handlers before 2a
  fires them in the engine (the engine follows the metadata either way; the check decides whether SmartClient is fixed).
- Nothing from Flows (F1 to F3) or the list access plan. F1 can run beside phase 2 once the cockpit is merged into
  `skyve12`.
- The server-side questions spec's implementation (in; R2.1.1).

## Backward compatibility

Phases 1a and 1b are not released, so the agent surface can still change. For applications:

- **New method.** `ServerSideAction.getAgentPolicy()` is a default method returning `allow` (changed after 2a from an
  annotation, FOR-MIKE 7); the behaviour XSD's `agentPolicy` attribute is optional. Untagged actions behave as in 1b.
- **Admin's router gains an `agent` UX/UI** with one admin route. Nothing selects it for a person. An application with a
  UX/UI already named `agent` must rename it (decision 54; none found among 593 routers, R3.4).
- **Access per UX/UI** (P10): a downstream menu item that lists UX/UIs reaches agents only if it names `agent`. The
  upgrade note says so, with an example.
- **New tools and observation keys** for `write` tokens. Existing keys keep their meaning; `actions` gains `OK`,
  `Cancel` and `ZoomOut` entries.
- **Content uploads by agents** go through the same checks as the browser's; P8 (b) changes `McpServlet` to read the
  token before the body, which no client can see.
- No schema change, no `skyve.json` change, no generated-code change beyond admin's regenerated domain if the menu edit
  needs it.

## Current state observed

Read at b0cec0fb9a; the research notes hold the cites.

- **The engine refuses every widget inside a grid or repeater** (`notOnView`, `ViewGuard.inDataWidget`), lists no
  grids, has no zoom, and answers `unsupported` for collections, inverses, content, image and geometry (R4.4 lists every
  refusal site).
- **Zoom in both renderers is a stack in one conversation**: SmartClient's in the client (each request carries `_b`),
  PrimeFaces' in `FacesView.zoomInBindings` (R1.2, R4.2.4). The child view is the child document's edit view; a
  zoomed view offers only ZoomOut, and Remove for a grid row (`editView.js:1176-1186`).
- **Grid operations are not in `ActionAvailability`** (Add, ZoomIn, Remove, Select) (R1.4).
- **Server-side questions are built** for SmartClient and PrimeFaces (`Dialogs`, `DefaultDialogs`, `DialogsProtocol`,
  `DialogsFixture`); the engine never marks a request askable, so a question answers 500 (R2.1).
- **Content is uploaded by a Faces page** that stores the bytes at once and lets the opener set the id; the size,
  name and media checks live in the page, not the shared helper; `ContentServlet` serves downloads to session users only
  (R2.2.2).
- **Client-only event actions** run only in SmartClient, and SmartClient's `setDisabled` appears broken (R4.1.2). They
  are used in two fixtures only (R4.1.8).
- **1b's human confirmation is wired for `delete` only** (`DefaultAgentService` line 263, the `run` switch, the hold
  text) (R3.5).
- **Access for agents is checked in any UX/UI** at five call sites (R3.3); a `views/agent/` view is found without a
  router entry, but is neither validated by `generateDomain` nor processed for accesses (R3.1).
- **SAIL has 65 step types**; about 51 map to an engine call, 22 of them needing phase 2. By tag count, about 77% of
  the kitchen-sink conformance steps, 94% of the converters steps and 78% of the admin steps use operations 1b already
  has (R5.2, R5.4.4). The scripts delete their own data, so a bean diff after a run finds nothing (R5.5.1).

## Implementation plan

### Contracts fixed here

These are settled before any stream starts, so that streams can code against them.

**The observation** gains, for the current frame:

```json
{
  "zoom": [{"binding": "lines", "row": "<bizId>", "document": "kitchensink.OrderedGridFixtureRow", "title": "..."}],
  "grids": [{
    "binding": "lines", "kind": "dataGrid", "label": "Lines", "inline": false,
    "canAdd": true, "canSelect": true,
    "columns": [{"binding": "amount", "label": "Amount", "type": "decimal2", "editable": false}],
    "rows": [{"bizId": "...", "values": {"amount": 20.00}, "canZoom": true, "canRemove": true}],
    "total": 3, "truncated": false
  }],
  "pendingQuestion": {"id": "...", "title": "...", "message": "...", "buttons": ["YES", "NO"]},
  "clientOverrides": [{"binding": "priorityTarget", "disabled": true}]
}
```

- `zoom` is the path from the root, outermost first; absent at the root.
- A list grid has `kind` `listGrid`, `listRepeater` or `treeGrid`, a `query` or `model` in place of `binding`, a
  `name` (the widget id when the view gives one, else the query or model name, with `#2` and so on when repeated), and
  rows with `module` and `document` for `open`. A tree grid's rows carry `parentId`.
- At most 50 rows per grid in the observation; `rows` pages up to 200.
- Values are typed as 1b's are (`AgentValues`); a `secret` column is never sent (decision 73).
- `actions` gains `OK`, `Cancel` (root) and `ZoomOut` (in a frame) when the view offers them.
- A content field's value is `{"fileName", "contentType", "size"}` or null (2b).

**The tools** (P4, P7, P8): `zoomIn`, `zoomOut`, `add`, `remove`, `select`, `rows`, `ok` (2a); `answer`, `attach`,
`download` (2b). Each answers the observation, except `download` (the file) and `ok` (`{"saved": true, "bizId"}`).

**Refusal codes** added: `zoomedIn`, `notZoomedIn`, `notForAgents`, `questionPending`, `tooLarge`.

**`@AgentPolicy`** (skyve-core, `org.skyve.metadata.controller`): retention runtime, target type, one value of
`AgentPolicy.Kind` (`human`, `never`). Javadoc says what each does and that absent means 1b's rule.
*Changed after 2a (FOR-MIKE 7): `AgentPolicy` is a plain enum (`allow`, `human`, `never`) and `ServerSideAction` has
`default AgentPolicy getAgentPolicy()` returning `allow` (1b's rule), which an action overrides with a constant; a
metadata action (behaviour XML) declares `agentPolicy="allow|human|never"` on its `<action>`, held as given (null when
absent) and returned by `ServerSideMetaDataAction` (`allow` when absent). The engine reads the policy from the action
the customer resolves.*

**The hold generalised.** 1b's `PendingConfirmation` gains the tool name and a digest of the arguments, so a person's
confirmation of one operation cannot run another; `AgentService.confirm`'s contract is unchanged in shape. 2b's pending
question is a sibling record using the same binding (principal, conversation, the bean's lock, 5 minutes).

### 2a: the guard

- **Grid model** (R1.4). `ViewGuard` records each data grid, data repeater, list grid, list repeater and tree grid on
  the view as applied to the bean: binding or query/model, kind, visible, enabled, `inline`, the show and disable
  conditions for add, zoom, edit and remove (after `ActionVisitor`'s default expansion), selected id binding, the
  handler lists (added, edited, removed, selected), and columns (bound columns with `editable`; container columns'
  buttons and links as action triggers). Per row the engine adds the document permissions (`canCreateDocument`,
  `canReadDocument`, `canUpdateDocument`, `canDeleteDocument` on the child). *Corrected in 2a (FOR-MIKE 12): as both
  browsers do, an inline cell needs update on the row's document and a remove needs delete on it; the parent's update
  is checked only when it is saved.*
- **Inline cells** go through the same field rules as `recordField`, with the prefix
  `<binding>ElementById(<bizId>).` (BindUtil's element form).
- **Associations**: a `Zoomable` record for the `zoomIn` widget (visible, enabled, non-empty value) and, on a lookup's
  `Field`, `editable`, `editAllowed` and `addAllowed` (R4.2.4).
- **Zoom prefix**: the guard runs against the top frame's bean and view; bindings it reports are relative to that bean,
  and the engine prefixes them when it writes.

### 2a: the engine

- **Frames** on `AgentWebContext` (serialised with it): binding from the root, the child's module and document, and
  (2b) the override record and pending question. The current bean is `BindUtil.get(root, binding)`. `observe`, `set`,
  `get`, `find` and `action` use the top frame's view and bean.
- **Operations** (P4, P5):

| Tool | Checks | Runs |
|---|---|---|
| `zoomIn` grid row | grid visible and enabled, zoom offered, row in the collection, read on the child | `preExecute(Edit, child, parent)`; push |
| `zoomIn` association | `zoomIn` widget or lookup Edit offered; value not null; update on the referenced document for a lookup Edit | `preExecute(Edit)`; push |
| `add` data grid | add offered; create on the child | `WebUtil.addNewElement`; `preExecute(Add)`; push unless inline |
| `add` lookup | New offered; create on the referenced document | new instance, `SmartClientEditServlet.applyNewParameters`, `preExecute(Add)`, `BindUtil.setAssociation`; push |
| `add` list grid | add offered; create; for a grid that continues the conversation, no unsaved changes (as SmartClient) | a new conversation (or a list-row frame if the grid continues the conversation) with the grid's new parameters |
| `zoomIn` list grid row | zoom offered; the row in the grid's list; for a grid that continues the conversation, no unsaved changes (as SmartClient) | a new conversation by bizId (or a list-row frame) |
| `remove` | remove offered for the row, or the current frame is a grid row whose grid offers remove; delete on the row's document (corrected in 2a, FOR-MIKE 12) | `preExecute(Remove)`; remove the element; the grid's removed handlers; pop if it was the frame |
| `select` | select offered; the row in the grid (collection or list) | set `selectedIdBinding`; the grid's selected handlers |
| `zoomOut` | a frame is open | apply; `preExecute(ZoomOut)`; `validateBeanAgainstDocument` and the bizlet's `validate` on the child (errors answer `invalid`, frame kept); pop; the grid's edited handlers or the lookup's edited/added handlers (order corrected in 2a, FOR-MIKE 11: both renderers run `preExecute(ZoomOut)` first) |
| `ok` | at the root; OK offered | as `save` with `preExecute(OK)`; end the conversation |
| `save`, `delete` | refused `zoomedIn` below the root | as 1b |

*Corrected in 2a (FOR-MIKE 16): a list-row frame (a record opened from a list grid that continues the conversation)
is a record of its own, as in SmartClient: it can `save`, `ok` and `delete` itself, and `ok`, `delete` and `cancel`
pop that one frame. Because it shares the persistence with the records below, it opens only while they have no
unsaved changes, and leaving it clears the session and reads the records below again; a cancel or delete that would
lose a change below that is not its own is refused.*

- **The policy** is checked before any action runs: in `action`, in `handle` for a `server` event action, and in
  every handler list a grid operation runs. `human` calls the generalised hold; `never` refuses `notForAgents`.
- **List grids**: the list model as `find` builds one for a lookup (1b's `lookupQuery` path): model, query, or default
  query; `setBean`; `addParameters` from the grid's parameters and filter parameters; the agent's filter only on
  filterable columns, as `AgentQuery` does; paging; a bizId tiebreak on sort.
- **Handlers**: one routine runs an event handler list for any source (field, grid, lookup), so that 2b's emulation
  plugs in once.

### 2a: the executor skeleton

`org.skyve.sail.engine.SailEngineExecutor extends ContextualExecutor` (new files only; the browser harness is not
edited). Steps that map to 1b's and 2a's tools; display text by the attribute's converter; others report "not yet
supported" as a failed step with the step's name, so the H2 runner shows what remains. A runner base in skyve-war's
test tree (`util.AbstractEngineSail`) runs a script file on H2.

### 2b

- **Questions**: `DialogsProtocol.markAskable`/`unmarkAskable` around the mutating operations; a public way for the
  engine to set the answers so far on the request (`DialogsProtocol` gains a setter; `_q` is not faked); the catch by
  cause chain in `DefaultAgentService.converse`; the pending question held as the delete's confirmation is (read the
  conversation again, set the record, put it); `answer` appends `{id, code}` and replays the stored call; `McpServlet`
  maps a pending question to `input_required` with a one-field enum form for clients that declare form elicitation,
  and a `decline` or `cancel` to `humanDeclined`. A question in `open`, `postRender` or after a commit still fails
  loudly (as in the browser).
- **Content**: the observation's content value; `set` null; `attach` (binding, fileName, contentType, base64) with the
  size, name and media checks shared with `ContentUploadView`, `canAccessContent`, a new `AttachmentContent` stored
  outside the transaction as the browser does, the id set through the `set` path so handlers run; `download` with
  `UserAccess.content` and `canAccessContent` and the guard; `McpServlet` reads the `Authorization` header and checks
  the token before reading the body, and accepts up to the content upload limit for a `write` token (P8 b).
- **Emulation**: the override record per frame; `ViewGuard.guard` takes it; four visitor overrides collect the
  condition names to snapshot; the handler routine applies `set*` and `toggle*` actions and clears the record at each
  server answer (R4.1.6 has the table).
- **The `agent` UX/UI**: `UxUi.AGENT_NAME`; the admin router entry; `canAccess(access, AGENT_NAME)` at the five call
  sites; `describeSystem` drops a module with nothing visible; admin menu `agent` names (P10); tests that a desktop-only
  item is refused and an unlisted one reached.
- **Widgets**: membership `set` with a bizId list checked against the candidates' list model; geometry as WKT through
  the attribute's converter; display widgets as read-only entries.

### 2c

The full executor (R5.2's table), the layer 1 H2 test over the chosen suites with its table of known differences, the
layer 2 IT (browser leg, audit read, restore, engine leg over `/mcp` with a `write` token issued and revoked by the
test, audit read, normalise, compare), and the docs.

### Streams

As 1b: each stream in its own worktree and rsync'd Maven mirror, merged into the sub-phase branch by the orchestrator
after its gate; product-code streams on Opus; one combined review per stream; one Opus correctness review before each
phase gate; streams touch only the files they own.

| Sub-phase | Stream | Builds | Owns |
|---|---|---|---|
| 2a | S0 `p15-fixes` | P15: the browser checks, then the fixes that are confirmed, on branch `cockpit-p15-fixes` off `cockpit`, merged into `agent-2` by the orchestrator | `editView.js`, `ComponentBuilder` (if confirmed), `DataMaintenance/views/edit.xml`; nothing on the agent branches |
| 2a | S1 `2a-guard` | The policy annotation, the guard's grid model, association records, `ActionAvailability` grid operations; admin tags (P3) and fixture additions; regenerated domain | skyve-core view and controller packages, `ViewGuardTest`; skyve-war admin action classes and kitchen-sink fixtures |
| 2a | S2 `2a-engine` | Frames, the operations table, the policy hold, list grids, tools and schemas, `McpServlet` hold texts, H2 tests | skyve-web agent package and `mcp`; skyve-ext `org.skyve.agent` |
| 2a | S3 `2a-sail` | The executor skeleton and runner; the kitchen-sink scripts' steps as acceptance for S2's operations | skyve-sail `engine` package; skyve-war `util.AbstractEngineSail` and its tests |
| 2b | S4 `2b-questions` | Questions and `answer`, `McpServlet` question elicitation | the dialog protocol setter; the engine's question path |
| 2b | S5 `2b-content` | Content observation, clear, `attach`, `download`, the shared checks, body order | content helpers, the content tools, `McpServlet` body handling |
| 2b | S6 `2b-client` | Emulation, the `agent` UX/UI, widgets | `ViewGuard` overrides, router, admin menu, access call sites |
| 2c | S7 `2c-executor` | The full executor and layer 1 | skyve-sail `engine`; skyve-war layer 1 test |
| 2c | S8 `2c-parity` | Layer 2 | skyve-war layer 2 IT and helpers |

2b's three streams all touch `ConversationEngine` and `DefaultAgentService`. The orchestrator sets the seams first
(the handler routine and the hold from 2a make most of them), and merges S4 before S5 and S6 rebase.

### Order

1. P15 (S0): the browser checks and the fixes on `cockpit-p15-fixes`, beside 2a; the orchestrator merges the branch
   into `agent-2` after its gate (Mike may merge it into `cockpit` on its own), so 2c's parity run has the fix.
2. 2a: S1 and S2 together (S2 codes against the contracts and merges S1 before its gate), S3 from S1's first merge.
   Phase gate; report; stop for Mike.
3. 2b: S4, then S5 and S6 together. Phase gate; report; stop.
4. 2c: S7, then S8. Phase gate with the SAIL gate; report; stop.

### Gate for each stream and sub-phase

| Gate | What |
|---|---|
| Stream | Its tests; the touched agent tests; every refusal in its scope shown red (the guard patched out, the test failing); changed lines covered; ECJ 0 new against the sub-phase base; Sonar 0 on changed lines |
| Sub-phase | The full unit and H2 suite; the acceptance checklist; every refusal red on the final tree; the Opus correctness review fixed; the three review-miner reviews; a real-client run with writes (Claude Code headless via `--mcp-config`, the TS SDK for elicitation); for 2c, the SAIL gate with layer 2 |

## Acceptance checklist

2a:

- [x] An agent adds a row to `OrderedGridFixture`'s grid, fills it in the zoomed view, zooms out, saves, and the row is
      in the database; the same through `InlineGrid` with an inline `set`. *H2 on the new `AgentGridFixture`
      (`AgentGridH2Test`); over MCP on `OrderedGridFixture` with three rows and three inline lines, the second of each
      removed (real-client run).*
- [x] `zoomOut` with a required child field empty answers `invalid` with the field's message, and the frame stays.
- [x] `remove` runs `preExecute(Remove)`; a grid whose remove condition is true refuses.
- [x] `save` and `delete` in a frame answer `zoomedIn`; `zoomOut` at the root `notZoomedIn`. *Except in a list-row
      frame, which is a record of its own (FOR-MIKE 16).*
- [x] A list grid on a view lists the rows its model gives with the bean's parameters, and `select` of a row the list
      does not give is refused.
- [x] A `human` action reached through a grid's selected handler asks a person (form elicitation), and is refused
      `humanConfirmationRequired` for a client without it; a `never` action answers `notForAgents`; a `server` handler
      that runs a `human` action holds the operation. On the deployed server of the real-client run, Restore on Data
      Maintenance asks a person and `Truncate` answers `notForAgents`. *Restore was declined, then accepted for a
      backup made in the same run; Truncate and Truncate Audit Log answered `notForAgents`.*
- [x] A person's confirmation of one operation cannot run another (a different tool or arguments answers
      `confirmationExpired`). *A confirmation also covers exactly the runs the question counted.*
- [x] A lookup's Edit and New, and the `zoomIn` widget, zoom in the same conversation; New on an association attaches
      the new record and it is saved with the parent.
- [x] `ok` runs `preExecute(OK)` and ends the conversation. *Audited as `Save`, as the browsers record it; in a
      list-row frame `ok` pops that frame.*
- [x] A field inside a `component` is set and got. *On a fixture view.*
- [x] The kitchen-sink scripts' grid, zoom and lookup steps run through the skeleton executor. *Every step that does
      not pass is named in `KitchenSinkEngineH2Test`'s tables (PF 469 passed of 838, SC 275 of 436).*

2b:

- [x] Each of `DialogsFixture`'s questions (once, twice, yes/no, on save, on delete, on rerender) is answered by the
      agent through `answer` and by a person through elicitation, with the outcome the browser gives; a pending question
      refuses `set` with `questionPending`. *Over MCP with the TS SDK both ways. "Ask Every Run" asks again after each
      answer, by design. A decline answers `humanDeclined` and nothing runs. Claude Code headless declines the form
      itself.*
- [x] A receipt image is attached, saved, observed with its name and size, and downloaded; a file over the cap is refused
      `tooLarge`; a blocked file name is refused; a signature field is refused. *Over MCP the downloaded bytes were
      identical. On a stock WildFly listener, `max-post-size` (10,485,760 bytes) refuses a body over it with an HTML 413
      before `/mcp`, so a file over about 7.8 MB never reaches Skyve's own `tooLarge`, which is pinned in H2 instead.*
- [x] Every `ConditionsFixture` handler's client-only effect matches SmartClient's, and is cleared at the next server
      answer. *As decision 53 was confirmed: an override stands in for the widget's condition, and a `<server>`
      handler on a widget only an override shows is refused `actionNotOffered`. That refusal is pinned in H2 only,
      because no deployed view has the case.*
- [x] With access per UX/UI, a desktop-only menu item is refused to an agent and an unlisted one is reached. *Five
      desktop-only admin documents were refused over MCP. A document that another route reaches in the `agent` UX/UI
      stays reachable (FOR-MIKE-2b 9).*
- [x] A list membership is set to bizIds the candidates give, and refused for one they do not.
2c:

- [x] The converters and kitchen-sink suites, and admin members 02, 03, 08 and 11, pass through the engine in H2,
      apart from the named differences, each with a reason. *Every step that does not pass is named in a
      `KnownDifferences` table with its reason. Passed / failed / not supported / not run / vacuous: kitchen sink
      PrimeFaces 672 / 16 / 16 / 118 / 16, SmartClient 307 / 13 / 23 / 91 / 2; admin 02 PrimeFaces 75 / 0 / 5 / 0 / 2,
      SmartClient 77 / 0 / 3 / 0 / 0; admin 03 PrimeFaces 43 / 7 / 0 / 65 / 0, SmartClient 45 / 8 / 0 / 81 / 0; admin 08
      PrimeFaces 44 / 7 / 0 / 200 / 0, SmartClient 43 / 8 / 0 / 259 / 0; admin 11 PrimeFaces 76 / 11 / 0 / 113 / 0,
      SmartClient 77 / 11 / 0 / 116 / 0. The converters scripts all pass, except PrimeFaces' numbers script (1330
      passed, 6 failed). After phase 2, the observation lists tabs with their state and `tabSelect` and `testWidget` of
      a tab are checked as the renderer would (decision 102, stream 2c-tabs): kitchen sink PrimeFaces 673 / 16 / 13 /
      118 / 18, SmartClient 310 / 13 / 20 / 91 / 2; admin 02 PrimeFaces 78 / 0 / 2 / 0 / 2, SmartClient
      80 / 0 / 0 / 0 / 0.*
- [x] Layer 2 compares the browser and engine legs' audit rows for the chosen members on a deployed server, with no
      unexpected difference. *Four members: converters dates, the kitchen-sink scenario, and admin 02 in PrimeFaces and
      in SmartClient. The accepted differences are the two-state check boxes that PrimeFaces saves false (FOR-MIKE-2c
      5), SmartClient's HTML editor wrapping `{body}` in `<p>`, and the generated contact's random values. None was
      unexpected.*
- [x] The programme item "The same SAIL script gives the same saved data through the browser and through the engine"
      is ticked, with the scope stated. *Ticked with the scope written next to it (FOR-MIKE-2c 12): the proof holds
      where the engine can act, and every step it cannot take is named. Admin 03, 08 and 11 pass only about a fifth to
      a third of their steps, so the audit comparison covers four members.*

## Better engineering notes

- **Three deciders of visible and enabled remain** (`ViewGuard`, `ViewJSONManipulator`, Faces). Layer 1 parity is the
  control; treat a difference as a defect in one of them, and decide which.
- **The engine's guard is live; the browser's is as of the last server answer** (R4.1.7). After a `set` with no
  handler, the engine may show a field the browser still hides, or the reverse. P9 snapshots only the client-only
  actions' conditions; the general case is left to the parity run to measure before anything is changed.
- **Content written outside the transaction** repeats on a question's replays and on a rolled-back `attach`; the
  content garbage collector clears it after 12 hours. Keep `attach` out of `set` lists.
- **Not run in phase 1**: a cluster, a database other than H2, an interactive client answering a form. 2b's questions
  add more forms; the sub-phase gate should include one interactive run.
- **Two executors for 65 steps.** `docs/sail.md`'s op-code checklist gains the engine executor.
- **The SmartClient regressions in P15** suggest #231 needs a wider check of event-handler paths; that is outside this
  plan.

## AI validation plan

- Build and test only in rsync'd mirrors, `mvn -o`, never `mvn install`; nothing in Mike's checkout or `skyve-cockpit`.
- Each stream: its H2 and unit tests through `AgentService.call` and `McpServlet`, following
  `docs/ai/test-patterns.md`; each refusal shown red with its check patched out; coverage of changed lines; ECJ against
  the sub-phase base; local Sonar on changed lines.
- Each sub-phase: the full suite, every refusal red again on the final tree, the Opus correctness review, the
  review-miner rubric, PR and code-slop reviews, and a real-client run against a deployed server (port offset agreed at
  kick-off), with every token revoked before the server stops and no token in any evidence.
- 2c: the SAIL gate on WildFly with layer 2.

## AI validation results

### 2a (9 and 10 December 2026, branch `agent-2`)

- **Streams.** S0 `p15-fixes` (on `cockpit-p15-fixes`, merged into `agent-2`), S1 `2a-guard`, S2 `2a-engine`, S3
  `2a-sail`, each with its own worktree, mirror and full gate, one combined review and one fix round; S1 and S2 merged
  before their reviews so the next stream could start (S1's early commit seam was used five times).
- **Reviews at the phase gate.** The Opus correctness review found two blockers (a list-row frame's record and the
  record below shared a session, so either's save stored the other's changes; a held action was titled from the
  stored record but ran on the changed one) and five should-fix items, each proved by a probe test. The rubric,
  PR and code-slop reviews found no blocker; their should-fix items were fixed or recorded (FOR-MIKE 16 to 20). Four
  fix rounds of the engine followed, each re-checked by the Opus reviewer with probes: round 1's delete eviction let a
  delete store another record's change, and round 2's deferred hold ran application code before the person agreed;
  both were fixed, and the re-check of round 3 closed with nits only. Round 4 added the tests the final reds asked for.
- **Refusals red on the final tree**, split across three Sonnet agents in their own mirrors: the guard and the SAIL
  executor 51 of 52 (one replaced by a mapping test); the engine's first round 39 of 40 (the create right on a
  persistent `add` is refused first by `WebUtil.addNewElement`; removing both is red); the engine's fix rounds all red
  after round 4, four replaced by later mechanisms and pinned by their own reds. Six mutations first survived because
  the tests pinned the outcome, not that nothing ran before consent; round 4's tests make each red.
- **Full gate on the final head.** 26,785 tests with no failure and no flake (one earlier run of the same suite had a flake in `SelfRegistrationActivationExpiryH2Test`, a test 2a did not touch: the data builder's random group names collided); 2,687 of 2,699 changed lines are covered (the other 12 are defensive or need a test seam: a null parent with no frame, a binding the view validation already requires to be a relation, SHA-256 missing from the platform, and eight in the SAIL executor's sign-in and failure paths); ECJ 0 new problems against the base; Sonar 0 issues on changed lines in Java and in JavaScript.
- **Real client** (WildFly 41.0.1 at offset 670, demo customer, H2, access control on, one `write` token): 20 tools;
  MCP Inspector 2.18.0 `--strict` 0 errors and 19 warnings (1b's 11 plus 8 of the same "type is an array" kind on the
  new tools' typed values); the TS SDK 2.5.0 (2026-07-28, form elicitation) made an `OrderedGridFixture` order with
  three rows and three inline lines and removed the second of each, used a lookup's New and a list grid's `select`,
  saw a continuing list grid refused while unsaved, and set a combo cell by its code; on Data Maintenance, Truncate and
  Truncate Audit Log answered `notForAgents`, Backup and Restore asked the person, Restore was declined and then
  accepted for a backup made in the same run; sdk 1.32.2 (2025-11-25) got `humanConfirmationRequired`; Claude Code
  2.1.340 headless made a three-line order in 9 turns and declined Restore's form itself. The token was revoked
  (then 401), the server stopped, and no evidence file holds a token.
- **SAIL engine executor on the kitchen-sink scripts:** PrimeFaces 469 passed of 838 (76 failed, 152 not supported,
  141 not run after the step that ended their interaction), SmartClient 275 of 436 (11, 72, 78); every non-passing
  step is named with its reason in `KitchenSinkEngineH2Test`. Some steps pass after a step that did nothing (PF 236, SC
  136), which 2c's parity must not count. After the phase gate, `confirm="false"` declines a hold and fails when nothing
  is held (FOR-MIKE 17): PrimeFaces 433 passed (77, 143, 185), SmartClient 269 (11, 72, 84), because a bizlet
  question's `confirm="false"` (a 2b question) and PrimeFaces' `remove confirm="false"` (the engine's remove asks
  nothing) now fail and end their interaction.
- **Not verified:** a cluster, a database other than H2, an interactive client answering a form by hand (the TS SDK
  answered for the person), Run Job Now through the engine (its bizlet schedules real jobs), and SmartClient's own
  behaviour after the P15 fixes beyond the kitchen-sink SAIL suites and S0's browser checks.

### 2b (10 December 2026, branch `agent-2`)

- **Streams.**
  - S4 `2b-questions` first. Its seam commit moved the policy and hold code into `PolicyGate` and the frame code into
    `FrameStack`, with no behaviour change. S5 `2b-content` and S6 `2b-client` started from that seam.
  - Each stream had its own worktree, mirror, full gate and one combined review, then fix rounds.
  - S5 and S6 merged `agent-2` before their gates, so every merge had only small conflicts.
- **Reviews at the phase gate.**
  - The Opus correctness review's blocker said a client-only override must only narrow the server's condition.
    Checked against SmartClient's server, that premise was wrong: `ViewJSONManipulator` takes those values on
    purpose. Mike confirmed decision 53 ("match SmartClient exactly"). What remained of the blocker was refusing a
    `<server>` handler on a widget only an override shows.
  - The rubric, PR and code-slop reviews found no blocker. Their should-fix items were all taken:
    - a typed `AgentQuestion`;
    - SAIL `<upload binding>` mapped to `attach`;
    - the max-post-size docs corrected (it caps browser uploads too);
    - plain code in place of callbacks.
  - Four fix rounds followed, each re-checked by the Opus reviewer with probes:
    - **Round 1** fixed the reviews' findings: content access in the `agent` UX/UI, membership read access, NUL in
      file names, and a save right before `attach` stores a file (dropped after the close, FOR-MIKE-2b 13: the
      browser's upload asks none).
    - **Round 2** applied decision 53 and refused the handler as each action runs.
    - **Round 3** added the refusal up front, so a person is never asked about a call that is then refused. It also
      decodes downloaded text in its declared charset.
    - **Round 4** narrowed the up-front check to widgets an override forces shown. Round 3's version refused a widget
      that an earlier value of the same call shows.
    The re-check of round 4 closed with no finding. One limit remains, recorded as FOR-MIKE-2b 14: a single call that
    reveals a widget by a client-only action and then uses its `human` handler is refused `invisible`, and two calls
    work.
- **Refusals red on the final tree**, split across three Sonnet agents in their own mirrors:
  - questions: 74 of 74;
  - content: 56 of 56;
  - client: 33 red and 3 replaced by later reds after decision 53 and round 4.
  - No mutation survived.
- **Full gate on the final head.**
  - 26,924 tests, with no failure and no flake.
  - 1,607 of 1,610 changed lines are covered. The other 3 cannot be reached: a frame stack read with no frame, whose
    four callers all need one, and a catch block for a replay's arguments, which `JSON.marshall` wrote so they always
    read back.
  - ECJ: 0 new problems against the base.
  - Sonar: 0 issues on changed lines in Java and JavaScript, apart from one INFO on a whole file, `java.time` in
    `SmartClientListServlet`, which predates 2b.
- **Kitchen-sink SAIL in the browsers** on the merged tree, with the desktop bundle rebuilt in the run mirror only:
  PrimeFaces 8 of 8, SmartClient 9 of 9, the suite 1 of 1 and the scenario 1 of 1.
- **Real client** (WildFly 41.0.1 at offset 670, demo customer, H2, access control on, one `write` token):
  - **Tools and Inspector:** 23 tools. MCP Inspector `--strict` shows 0 errors and 21 warnings, all of the "type is
    an array" kind.
  - **TS SDK 2.5.0** (2026-07-28, form elicitation):
    - answered every `DialogsFixture` question both through `answer` and through the form, and three declines ran
      nothing;
    - attached a 324,463-byte PNG to a contact, saved it, observed it and downloaded it with an identical SHA-256;
      a PDF came back as a resource blob and a text file as resource text;
    - an 8 MiB file was refused by WildFly's 413, and a 7 MiB file's download was refused `tooLarge` (the 1 MiB cap);
    - saw `ConditionsFixture`'s `clientOverrides` and the refusals that follow them;
    - saw five desktop-only admin documents refused `security`;
    - set a membership in order and saved it.
  - **sdk 1.32.2** (2025-11-25) got `questionPending`, then completed through `answer`.
  - **Claude Code 2.1.340 headless** attached, saved and downloaded the image, and declined a question's form itself.
  - The token was revoked (then 401), the server stopped, and no evidence file holds a token.
- **SAIL engine executor on the kitchen-sink scripts:** PrimeFaces 447 passed of 838 (80 failed, 136 not supported,
  175 not run); SmartClient 281 of 436 (10, 67, 78). The bizlet questions' steps now pass through `answer`, and the
  binding uploads through `attach`.
- **Not verified:**
  - the up-front handler refusal and Skyve's own `attach` `tooLarge` on a deployed server (H2 only, as above);
  - a module dropped from `describeSystem` on a deployed server (every demo module has items for agents);
  - a cluster, a database other than H2, an interactive person answering a form by hand.

### 2c (10 and 11 December 2026, branch `agent-2`)

- **Streams.** Mike asked for as much in parallel as possible, so 2c ran as five streams, each with its own worktree,
  mirror, full gate and one combined review, then fix rounds.
  - S7 `2c-executor` built the executor's steps and layer 1 for the kitchen sink and admin 02, 03, 08 and 11, with
    `KnownDifferences` and the VACUOUS outcome (a check that passes only because a filter hid its rows).
  - S7b `2c-converters` built the list grid steps through `query` and `rows`, display text both ways, and layer 1 for
    the converters. Its seam commit came first, so S7b and S8 started from it.
  - S8 `2c-parity` built `McpAgentEndpoint`, the audit reader, normaliser and comparison, the run tokens, the backup
    bracket and four layer 2 ITs.
  - S9 `2c-engine-gaps` closed the engine gaps Mike asked to fix: a day column's `notEquals`, `select` with no row, and
    `query` over a list model; and `describeSystem` listing edit items (FOR-MIKE-2c 6).
  - S10 `2c-actions-limit` listed disabled actions with `disabled: true` (FOR-MIKE-2c 7) and made the rate limit the
    `skyve.json` setting `agent.requestsPerMinute` (FOR-MIKE-2c 10).
- **Reviews and re-checks.**
  - Each stream had one combined review (Sonnet, high), with no blocker. The Opus correctness review, started early on
    S7, S7b and S8, passed with should-fix items, all in S7: `testWidget` of a binding not on the view, browser-only
    calls reported failed, and the VACUOUS mark cleared too soon.
  - Eight Opus re-checks with probes followed the fix rounds. All closed, with no finding at the last.
  - The phase-gate rubric, PR and code-slop reviews found no blocker. A fix round took their items: `AgentToolNames`
    (136 constants), `AgentDiscovery.canOpen` shared by `describeSystem` and `open`, no titles in the MCP log, and
    shared test helpers.
  - S10's review found that the listing showed actions the user has no privilege for. A fix round filters by
    `ViewActionPrivileges`, so a user without delete rights no longer sees Delete on an unsaved record, as in the
    browsers. A disabled ZoomOut is refused, and Cancel is never disabled (FOR-MIKE-2c 15).
  - The real-client recheck found a defect: `query` of `BatchesModel`, a model only a view's grid shows, answered a
    server error. `query` now reads only a model on the user's menu and answers `notFound` for any other
    (FOR-MIKE-2c 16). Re-check 8 closed it.
- **Phase gate.**
  - **Full gate** on the final tree, 138dff6956, against 2c's base 4a9a4c49b0: 27,061 tests, no failure and no flake
    (80 skipped); all 1,765 changed executable lines covered; 0 new ECJ problems (918 against the baseline); 0 Sonar
    issues on changed lines in Java and JavaScript. An earlier run had two load flakes in
    `DocumentNumberConcurrencyH2Test`, seen before 2c as well (a connection pool exhausted under load).
  - **Browser SAIL, all green** on 26b7d034bf: kitchen sink PrimeFaces 8 of 8, SmartClient 9 of 9, the suite 1 of 1 and
    the scenario 1 of 1, the admin suite 1 of 1 and the converters suite 1 of 1, with no skip and no rerun. Kitchen sink
    PrimeFaces and SmartClient were run again on the final head, after S10's `ViewActionPrivileges` change: 8 of 8 and
    9 of 9.
  - **Parity layer 2 rerun** (WildFly 41.0.1 at offset 690, `agent.requestsPerMinute` 100000): 4 of 4 green with none
    skipped. Converters dates 265 passed and 6 of 6 rows matched; the scenario 21 passed and 3 of 3 matched; admin 02
    PrimeFaces 75 / 0 / 5 / 0 / 2 with 27 accepted differences; admin 02 SmartClient 77 / 0 / 3 with 21. None
    unexpected, no 429. Each token was revoked and then answered 401, no token row or test contact was left, and a
    scan for token text found nothing.
  - **Real-client recheck** (WildFly 41.0.1 at offset 670, demo customer, H2, access control on): 23 tools, MCP
    Inspector `--strict` 0 errors and 21 warnings, and the `tools/list` difference from 2b only the intended
    descriptions. It covered `describeSystem` edit items, `query` of a list model, day filters (including a row with no
    value), `select` with no row, disabled actions and Cancel, `DialogsFixture`, and attach and download with an
    identical SHA-256. The SDK 1.x client and Claude Code (3 of 3) worked. The rate limit answered 429 at request 106
    with a `Retry-After` and a `rateLimited` body naming 120, and 200 after the wait. It found the `BatchesModel`
    defect above; after the fix every non-menu model answered `notFound`, with no error in the log. Both tokens were
    revoked and then answered 401, the server was stopped, and a scan found no token.
- **Not verified:**
  - an unprivileged action over MCP (the demo has no such role; H2 pins it);
  - an unreadable list model on a deployed server;
  - a disabled `ZoomOut` on a deployed view (no deployed view has one; H2 only);
  - admin 03, 08 and 11 mostly not run through the engine: most of their steps are browser-only, or not run after a
    desktop-only step, so layer 2 does not cover them;
  - layer 2 cannot see associations or content bytes, only the audit rows;
  - a cluster, a database other than H2.

## User validation suggestions

- After 2a: in Claude Code, ask for an order with three lines on the kitchen sink's ordered grid, then ask it to remove
  the second line; try Restore on Data Maintenance and see that it asks you.
- After 2b: run an action that asks a question in `DialogsFixture` from an elicitation client and answer it; attach a
  receipt photo to an expense claim on the Apps rig.
- After 2c: run the converters suite through the engine (seconds) and compare with the browser run (minutes).
