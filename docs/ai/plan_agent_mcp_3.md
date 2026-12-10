# Plan: Agent phase 3 - Tasks

11 December 2026. **Proposed; awaiting Mike's answers to P1 to P22.** Once answered, they become decisions 108 onwards
of [plan_agent_mcp.md](plan_agent_mcp.md) (102 to 107 are FOR-MIKE-2c 11 to 16). Research notes, read from `cockpit`
dbe2a428d5: `~/skyve-sail-work/agent-3/research/`, cited below as R1 (task metadata and `generateDomain`), R2 (the
runner on the conversation engine), R3 (database-stored tasks and runtime validation), R4 (the catalogue over MCP and
the contract) and R5 (saving a session as a task, and SAIL conversion), with their section numbers (R2.6.3 is section
6.3 of R2). Nothing was built; one fact was settled by running a three-line probe of the EL library (see
[Current state observed](#current-state-observed)).

## Summary

Phase 3 makes tasks real ([plan_agent_mcp.md](plan_agent_mcp.md), implementation table row 3: "Task metadata: XSD,
loading from files and the database, validation, runner, preview and commit, the task catalogue, saving a session as a
task; behaviour `forEach`"). A task is a contract with declared inputs and outputs and a body of typed statements that
runs on the conversation engine as whoever calls it, through the view guard. An agent finds it, reads its contract and
runs it in two or three calls, where doing the same job by hand takes twenty (the prototype's 3 against 21).

The row is still current. Two things are added from the programme's own design text: the SAIL-to-task converter
("Relationship to SAIL"), and the restricted expression language that a task stored in the database needs (R3 risks;
confirmed below).

Phase 3 is Large: about the size of phase 2. It is proposed as three sub-phases, each run as 2a to 2c were (parallel
streams, one combined review per stream, an Opus correctness review, a phase gate, a report to Mike, stop) (P1):

| Sub-phase | Delivers | Size |
|---|---|---|
| **3a The language and file tasks** | `task.xsd` and its JAXB model; task files in `modules/<m>/tasks/`, customer overrides; behaviour `forEach`; the restricted task expression language; the validator in `generateDomain` (tasks and behaviour actions); the runner for straight-through runs (every statement except the waits); `searchTasks`, `describeTask` and `runTask` over file tasks; Java task implementations; kitchen-sink fixture tasks and the expense claim | Large |
| **3b Waits, preview and saved tasks** | The run store: `ask`, a person's confirmation of a run, holds inside a run, preview and `endTask` (commit or discard), the engine's pending-changes read; `admin.StoredDefinition` for saved tasks with its namespace, sharing, the administrator override, the four validation points, the startup check, export and the Maven goal | Large |
| **3c Save as a task, SAIL conversion, surfaced tasks** | The session log and `draftTask`; the SAIL-to-task converter in `skyve-sail` with its report; chosen file tasks surfaced as MCP tools of their own; tool annotations | Medium |

Each sub-phase ends with something an agent can use: after 3a a file task runs end to end over MCP; after 3b a user
saves and shares a task and a person confirms a run; after 3c a session becomes a task.

With no `<agentRoles>`, an application differs from phase 2 only by: a new admin table (`ADM_StoredDefinition`), a
new shipped role, `generateDomain` validating behaviour action files it did not validate before, and the startup job,
which does nothing for a customer with no agent roles.

## Scope

### In scope

**3a The language and file tasks**

1. **The task file** (R1.3, R1.6; P2). `modules/<module>/tasks/<Name>.xml`, overridden or added per customer under
   `customers/<c>/modules/<module>/tasks/`. A new namespace `http://www.skyve.org/xml/task` and `task.xsd`, in both
   schema copies, generated from JAXB classes as the other schemas are. The repository loads, caches, reloads in dev
   mode and evicts tasks as it does metadata actions (about 12 files, all copies of the action path, R1.3's table).
2. **The statements** ([Statements](#statements); P3). The final names, within decision 44. `if`, `set` and `forEach`
   mean the same as in behaviours and share their semantics through a host interface; the task namespace has its own
   thin classes for them (R1.4.3 option B).
3. **Behaviour `forEach`** (R1.4.2; P4). Over a collection binding of the current bean; each element becomes the
   current bean of the body. In `behaviour.xsd` on the `cockpit`/`skyve12` line, with its fluent class.
4. **The task expression language** (R2.2, R3 risks; P5). Inputs and variables by name in `{el:...}`, `bean` as the
   fields the current view shows, and no method calls, static classes or Java imports, for every task in either
   store.
5. **The validator** (R1.5, R3.4; P6). One `TaskValidator` in skyve-core, returning every problem, used by
   `generateDomain` (which loads every task of every customer, referenced or not), by the stored-task editor, at
   startup and before a run. It interprets the steps to track the current document through `new`, `open`, `zoomIn`,
   `add`, `forEach` and `if`, checks bindings, actions, roles, expressions with their types, inputs, outputs, the
   effect and `call` cycles. The same walker validates behaviour action files.
6. **The runner** (R2.1, R2.3, R2.6; P8, P13, P14). `TaskRunner` in skyve-ext, `DefaultTaskRunner` in skyve-web's
   agent package. It runs in-process through `AgentService.call` as the caller, never `ConversationEngine` directly;
   it never confirms a hold or answers a question for a person; it has its own budget, because one `runTask` request is
   one count of the rate limit however many engine calls it makes. In 3a it runs every statement except `ask`, and a
   run that meets a hold or question stops with that refusal (3b adds resuming).
7. **Java implementations** (decision 22). A file task may name a class implementing
   `org.skyve.metadata.task.TaskImplementation`, which reaches the engine through the same caller as declared steps.
8. **The catalogue** (R4.1; P7, P9). Three fixed tools: `searchTasks` and `describeTask` (`read` scope), `runTask`
   (`write`). `describeSystem` gains a short `tasks` hint. Input and output schemas are generated from the bound
   attributes by one mapper (R4.2.2). A task is listed to a user only if they hold one of its roles (when it names
   any) and can open its first document (`AgentDiscovery.canOpen`, reused).
9. **Fixtures and the expense claim.** Kitchen-sink tasks covering every statement, a set of bad task files for the
   validator's tests, and the plan's expense claim as a fixture task over the phase 0 claim-shaped fixture.

**3b Waits, preview and saved tasks**

10. **The run store** (R2.6.3; P11). Node-local, per user and principal key, at most 5 runs per user, 5 minutes for a
    wait and 30 minutes idle for a preview, `taskEnded` when gone (as `conversationEnded`).
11. **Waits** (R2.4, R2.6.3; P10, P12). `ask` returns `questionPending` with buttons and resumes at the next statement
    on the answer, never replaying earlier steps. A hold of an inner call (a delete, a `human` action) suspends the
    run and is passed to the caller; the person's confirmation resumes it. A task with `confirm="human"` stops before
    its first committing statement and asks the person once, with the pending changes and every hold the rest of the
    run may meet; inside that scope the runner confirms the inner holds itself, and outside it a hold is passed on.
12. **Preview and commit** (R2.7; P11). `confirm="preview"` stops before the first committing statement and answers the
    pending changes and the open conversation; `endTask` commits (runs the rest) or discards (cancels the
    conversations). The engine gains a guard-filtered read of the pending changes (`observe` with `changes: true`).
13. **Saved tasks** (R3.1 to R3.3; P15, P16, P17, P18). One admin document `StoredDefinition` (`kind` task, process or
    behaviour; phase 3 writes `task` only), a `saved` namespace that cannot mask a system task, a `system` namespace for
    an administrator's override, sharing with one user, group, role or the whole customer, and a new role
    `admin.AgentAdministrator`. An agent saves a task through the ordinary conversation tools on this document.
14. **The four validation points** (R3.4; decision 12). On edit (the Bizlet), in the build (export plus a Maven goal),
    at startup (a framework job that marks rows invalid and tells the owner and the administrators), and before a run
    (`taskInvalid`).

**3c Save as a task, SAIL conversion, surfaced tasks**

15. **The session log** (R5.1; P19). Every call through `DefaultAgentService.gate` is kept in node memory per
    principal key, bounded and expiring with the agent conversations, never persisted or logged.
16. **`draftTask`** (R5.2; P19). A deterministic skeleton from the log (typed values to candidate inputs, lookups to
    `find`, repeated rows folded to `forEach`, the effect and confirmation derived, no literal bizIds) with a list of
    decisions for the agent and the person; the agent refines it and saves it as a stored task.
17. **The SAIL-to-task converter** (R5.4; P20). A static mapper in `skyve-sail` that writes a task draft and a
    step-by-step report: converted, carried nothing (with the reason), or cannot cross (written as an `<unresolved>`
    element the validator refuses in a runnable task).
18. **Surfaced tasks and annotations** (R4.1.5, R4.3.6; P7). A file task with `surface="tool"` appears as a tool of its
    own (`<module>_<Name>`, typed input and output schemas); every tool carries MCP annotations (`readOnlyHint`,
    `destructiveHint`, `openWorldHint`).

### Out of scope

- The generic UI that lets a person run a task (F3). Phase 3 fixes the contract it draws from: `describeTask`'s
  answer (P21).
- Processes, activities implemented by tasks and agents as actors (F2, F3). `StoredDefinition` is shaped so that F2
  reuses it (R3.1).
- A person or a process step running a task in-process without an agent role (R2.9 Q2): F3 decides, on a job thread,
  never on a browser request (`AgentService.java:95-98`).
- Replaying a preview into a browser conversation so that a person sees a filled-out view (decision 27 for tasks,
  R2.7.4): the cockpit's assistant (phase 6/C4) builds it from 3b's pending changes (P11).
- `ask` with typed or free-text answers (R2.9 Q7): buttons only, as the transports support today (P12).
- A `read` token running a task (P9).
- The SAIL converter's second mapper, which runs a script and records its calls (R5.4.1 mapper B).
- Content inputs over a size a model can write as base64: the server's upload limit stands, and `describeTask` says
  so (R4.2.3).
- Mining from audits and a database copy (phase 5); replaying a drafted task against the audit beyond 3c's preview
  check.
- Restricting `{el:}` in other runtime content (communication templates; see
  [Findings outside the agent code](#findings-outside-the-agent-code)).

### Locked assumptions (from the programme's decisions)

| Decision | What it fixes for phase 3 |
|---|---|
| 9, 29, 43 | A task lives in a file or the database; saved tasks have their own namespace and cannot mask a system task; an administrator overrides one deliberately, trust not inherited, staleness visible |
| 12 | One validator at four points: edit, build, startup, execution |
| 15, 16, 23, 73 | Every statement acts through the view guard as the caller; lookups never guess; `secret` attributes are never read or set |
| 21, 28 | Tasks are short and deterministic, not atomic: earlier saves stay when a later step fails |
| 22 | Declared steps or a Java class; no playbooks |
| 31 | People will run tasks through a generic UI drawn from the contract (F3) |
| 44 | Domain names only; `if`, `set`, `forEach` are the behaviour statements; `action`, `save`, `ok`, `cancel`, `delete`, `zoomOut` carry over; SAIL reaches a task through a one-way converter |
| 52, 69, 78, 83 | A view's confirm text needs `confirmed: true`; deletes and `human` actions need a person, by elicitation or refused `humanConfirmationRequired`; a bizlet question is answered by the person or the agent |
| 55, 72 | Node-local state with affinity by the `Authorization` header; a restart forgets runs as it forgets conversations |
| 62, 64, 74 | One log line per call, no values; camelCase tools with `outputSchema`; refusals as tool errors with a code; the audit context carries the action name and conversation id |
| 101 | `agent.requestsPerMinute` in `skyve.json`; a value below 1 fails startup |
| 102 to 107 | The observation lists tabs and disabled actions; `query` reads only a model on the user's menu |
| Mike's conventions | Fail loudly; no repeated getters; plain imperative code; no test seams in production code; no Spotless; never bump `WEB_RESOURCE_FILE_VERSION`; reuse the browser's checks (`AgentDiscovery.canOpen`, `ViewActionPrivileges`, `ActionAvailability`, `ViewGuard`), never copy them |

### Questions for Mike

Each has options and a recommendation. "Accept all recommendations" settles them all.

**P1. Split phase 3 into 3a, 3b and 3c.**

- (a) **Three sub-phases** as in the Summary, each with its own streams, phase gate and report. 3a carries the risk
  (the validator, the runner, the expression restriction); 3b's two halves (waits and saved tasks) touch different
  code and run in parallel; 3c needs both.
- (b) Two: 3a, and 3b with 3c folded in. Fewer gates, but 3c's draft builder needs the store and the validator to be
  settled, so its stream would wait half the sub-phase.
- (c) One phase: too much for one review, as phase 2 found.
- *Recommended: (a).*

**P2. Where a task file lives** (R1.3).

- (a) **`modules/<module>/tasks/<Name>.xml`**, overridden or added per customer under the customer's module folder.
  The location gives the module, so the plan's `module="cashbook"` attribute goes. A task spans documents, so no
  document owns it; the customer's module list and the module's roles apply; eviction by module prefix already works.
  `populateDocumentLocations` must reserve the `tasks` folder name before it treats a folder as a document.
- (b) Beside a document's actions: pins a multi-document task to one document and shares the action namespace.
- (c) Inside `module.xml`: a customer overrides that file whole, so it could not add or replace one task.
- *Recommended: (a).*

**P3. One statement namespace for behaviours and tasks, or two** (R1.4.3).

- (a) Shared classes: one `if`, `set` and `forEach`, whose child lists accept both behaviour and task statements.
  Literal "integration" (direction 6), but `IfStatement`'s JAXB annotations would name task classes, coupling the
  released `behaviour.xsd` (on master, Skyve 10) to classes that exist only on this line, and the schema would let
  `<open>` into an action file.
- (b) **The task namespace has its own thin `if`, `set` and `forEach`** (about 60 lines each), sharing semantics and
  one evaluation helper through a `StatementHost` interface: a behaviour's host assigns the bean (`BeanHost`), a
  task's host calls the engine through the view guard (decision 16). `StatementMetaData.execute(Bean)` stays, so
  existing actions and Skyve Flows are unchanged. Each schema gives exact feedback for its host.
- *Recommended: (b).* It shares the meaning and the code paths, not the JAXB classes.

**P4. Behaviour `forEach`: its meaning, and which line it ships on** (R1.4.2).

- Meaning (recommended): `<forEach binding="lines">` iterates a snapshot of the collection; each element becomes the
  current bean of the body (`set binding="amount"` sets the element's), as a zoom does; `var` names the element and
  `max` (default 1,000) fails loudly beyond it. Rejected: an expression source (nothing in the body could be
  validated); indexed bindings (positions move).
- Line: (a) **`cockpit`/`skyve12` only**, like the rest of phase 3; `behaviour.xsd` on master is the released
  language, and a file with `forEach` would not load there; (b) master too.
- Skyve Flows' behaviour editor cannot open an action with `forEach` until it learns the statement (R1.4.2). F1 brings
  the editor across as it is; the editor learns `forEach` in F2, and until then a `forEach` action is not editable
  there (it is refused with a message, as `plan_agent_mcp.md`'s Backward compatibility section asks).
- *Recommended: the meaning above, and (a).*

**P5. The expression language of a task** (R2.2, R3 risks, [Current state observed](#current-state-observed)).

Skyve's `{el:}` is Jakarta EL, which calls methods on any object and static methods of `java.lang` classes:
`{el:Runtime.getRuntime()...}` runs. In a file that is deployed code; in a saved task it would let any user with an
agent role run code on the server.

- (a) **One restricted language for every task, in either store.** `{el:...}` sees the task's inputs and variables
  by name, `bean` as a map of the fields the current view shows (decision 15: an agent cannot read a hidden field;
  dotted bindings walk through it), and the fixed Skyve functions (`newDateOnly`, `newDecimal2`, ...). Method calls,
  static classes, imports and `user`/`stash` are refused at validation and at run. `{USER}`, `{USERID}`, `{CONTACTID}`,
  `{DATAGROUPID}`, `{DATE}` and the other built-ins, `{i18n:}` and `{role:}` are allowed; `{stash:}`, `{disp:}`,
  `{desc:}` and `{rtel:}` are not. A task reaches Java through an action or a Java implementation, where permissions
  apply (as the programme already says of `invoke`). One validator works on both stores, and promoting a saved task to
  a file changes nothing.
- (b) Full EL in file tasks, restricted in saved tasks: two languages, and a task promoted from the database to a file
  or the reverse changes meaning.
- (c) A new prefix language (`{input:x}`, `{var:x}`, R1.4.4) beside EL: avoids the EL engine but needs its own
  parser and arithmetic, and still needs (a)'s rule for any `{el:}` left in a task.
- Behaviour action files keep full EL (they are deployed code). F1 brings Flows' behaviour editor, which stores
  behaviour XML in the database; F2 must apply this restriction to runtime behaviours before it ships.
- *Recommended: (a).* The plan's example keeps its form: `{el:receiptDate}` is the input.

**P6. Does `generateDomain` validate behaviour action files fully too?** (R1.2.3, R1.9)

Today a behaviour action is checked for shape only, and a file no view or privilege names is never loaded.

- (a) Tasks only.
- (b) **Tasks and behaviour actions, with one statement walker**: bindings, expressions and `forEach` sources, every
  action file of every module loaded. A downstream project with a broken action file starts failing its build, which
  is what "fail loudly" asks.
- *Recommended: (b).* Small once the walker exists.

**P7. How tasks reach an agent** (R4.1.5).

- (a) Each task as a tool of its own: typed schemas, one call, but the server is stateless (`listChanged` false,
  no channel to push a change), so a task saved during a session would not appear in a client's tool list; and the
  context cost grows with the catalogue.
- (b) Fixed `searchTasks`, `describeTask`, `runTask`: works for any number of tasks and for saved tasks at once; two
  or three calls, and `runTask`'s `inputs` is untyped until the agent has read `describeTask`.
- (c) **(b) in 3a, then a file task marked `surface="tool"` as a tool of its own in 3c**, named `<module>_<Name>`
  (the allowed characters to be checked against each MCP revision first). Saved tasks are never surfaced.
- *Recommended: (c).* A 3c stream measures the tool list's size in characters before and after, so the cost is
  known.

**P8. Which principal key a run's conversations use** (R2.3).

- (a) **The caller's own**, with the runner refusing `taskLimit` to start a run that would take the caller past 15 of
  their 20 conversations, and holding at most 10 open in one run. A previewed conversation is then one the caller
  can `observe`, `set` or `cancel` with the ordinary tools.
- (b) A key per run: the per-key index entries of abandoned runs stay in memory for good.
- (c) One task key per principal: the caller cannot reach a preview.
- *Recommended: (a).*

**P9. Can a `read` token run a task?** (R4.3.5, R2.9 Q3)

- (a) **No: `runTask` is `write`.** `searchTasks` and `describeTask` are `read`, so a read token can see the catalogue.
  One rule, no privilege boundary inside a run.
- (b) A task whose derived effect is `reads` runs for a read token, the runner holding the write scope for it.
- *Recommended: (a) in phase 3;* (b) can follow with a `query`-only task form that never opens a conversation.

**P10. Confirmation: once per run, or once per hold?** (R4.3.4, R2.4)

- (a) **Once per run.** A task with `confirm="human"` stops before its first committing statement and asks the person
  once: the pending changes so far, and every action with `human` policy and every document it may delete in the
  rest of the run (from a static scan of the steps). On "yes" it runs on, and the runner confirms an inner hold
  itself only when it is one the person was shown. A hold outside that list is passed to the person as a second
  question, never run unconfirmed. The validator requires `confirm="human"` when the steps can delete or reach a
  `human` action, so a task cannot declare a person away.
- (b) Once per hold: the person is asked mid-run, after earlier steps may have saved, once per iteration of a loop.
- *Recommended: (a).* The person confirms what they were shown; the scan errs on the side of listing.

**P11. Preview, commit, and decision 27** (R2.7).

- Commit (recommended): keep the run and its conversations open; `endTask {run, commit: true}` runs the rest from where
  it stopped, so what is committed is what was previewed, plus any change the caller made in between with the
  ordinary tools; `commit: false` cancels. Rejected: re-running with the same inputs (a `find` or a handler can give a
  different result).
- The preview boundary is the first committing **statement** (`save`, `ok`, `delete`, `action`, a `call` that
  contains one). A field's server handler can persist, as it can when a person types; the docs say so.
- Decision 27 ("an ad hoc request leaves a filled-out but unsaved view for the person"): an agent conversation lives
  in the agent cache, and a browser cannot adopt it (decisions 48, 49). (a) **Phase 3 delivers the pending changes and
  `endTask`; the cockpit's assistant replays the changes into a browser conversation** (phase 6/C4). (b) Phase 3 builds
  the replay too. (c) Drop the promise for tasks.
- *Recommended: commit by resuming, and (a).*

**P12. What an `ask` can take as an answer** (R2.9 Q7).

- (a) **A choice among buttons**, as the existing question form does. A `find` that finds several candidates asks with
  them as the buttons, or fails `taskNotFound` when there are none, or more than 20.
- (b) Typed and free-text answers: a contract change in `AgentQuestion`, `McpServlet` and the SAIL endpoints.
- *Recommended: (a).*

**P13. How the audit names a task run** (R2.3, R2.9 Q8).

- (a) **A suffix on `actedBy`** for the run: `agent token Claude (3f9c1a2b) via task cashbook.UploadExpenseClaim`. No
  schema change; `actedBy` is 254 characters.
- (b) A fourth `ADM_Audit` column for the task or a run id: one more upgrade note, and mining could group a run's rows.
- *Recommended: (a);* (b) only if phase 5 needs it.

**P14. The runner's budget** (R2.8).

- (a) **`skyve.json` settings** under `agent.task`: `maxSteps` 500 (engine calls), `maxIterations` 200 (per loop),
  `maxSeconds` 60, `maxDepth` 5 (nested `call`), `maxOpenConversations` 10; a value below 1 fails startup, as decision
  101 does.
- (b) Constants.
- *Recommended: (a).*

**P15. The stored document** (R3.1).

- (a) **One `admin.StoredDefinition` (`ADM_StoredDefinition`) with a `kind`** of `task`, `process` or `behaviour`;
  phase 3 writes `task` only and F2 reuses the table and its resolver for processes and behaviours (decision 37: as few
  tables as possible). A task row is edited in place with `version` bumped, the audit keeping its history; F2 decides
  per kind whether an edit makes a new row once a flow has started.
- (b) `StoredTask` now, F2 decides again: F2 would merge or add tables.
- (c) Single-table inheritance: one table, three generated classes, no admin precedent.
- *Recommended: (a).*

**P16. Sharing, and who may share how widely** (R3.3).

- Targets (recommended): one per row: a user, a group, a role or the whole customer. The task stays one definition,
  fixed once (copying, as `Snapshot` and `Tag` do, leaves forty copies to fix). Several targets per row would need a
  child table; add it only if people ask.
- Who: (a) **the owner shares with a user of their data group or a group they belong to; sharing with a role or the
  customer needs the new `admin.AgentAdministrator`**, because a shared task's description is text that other
  people's agents will read (record content is untrusted input); (b) anyone shares with anyone; (c) every share needs
  an administrator's approval.
- `AgentAdministrator` also writes `system` overrides, sees every stored task of the customer and is told of invalid
  ones. Security administrators keep their own role.
- *Recommended: one target per row, and (a).*

**P17. An invalid administrator override** (R3.4, decision 12, Mike's fail-loudly rule).

- (a) **Mark it invalid, refuse the task (`taskInvalid` with the problems), never fall back to the file, and keep the
  server up.** The override was made on purpose, often to restrict the file task; running the file would run what the
  administrator replaced. The save-time check (the Bizlet) is the guard; the startup job marks and tells; the build
  goal fails before a release ships.
- (b) Fail startup: Mike's rule to the letter, but one administrator row would take the site down, which decision 12
  rules out.
- (c) Fall back to the file with a warning: silent masking.
- *Recommended: (a).* The same applies to an invalid saved task: marked, listed, its owner told, every run refused.

**P18. What a saved task may not do that a file task may** (R3.2, R5.5, R2.9 Q4).

A task has no rights of its own, so "trust is not inherited" (decision 43) means:

- no Java implementation (a row would choose which class runs);
- no literal bizId in `open`, `set`, `select` or `zoomIn` (a shared task pins one customer's record into another
  user's run; the guard would refuse what the runner cannot see, but the task would only work for its author);
- no `confirmed="true"` (a shared task would answer another user's "are you sure?");
- no `surface="tool"`;
- a file task may not `call` a saved task.

- (a) **All five, enforced by the validator for rows.**
- (b) Only the Java class rule, relying on the guard for the rest.
- *Recommended: (a).*

**P19. The session log and the draft** (R5.1.5, R5.2.1).

- Where: (a) **node memory per principal key**, idle 30 minutes like the agent conversations, at most 500 entries,
  never persisted or logged, read only by the key that made it; (b) in the conversation's cache entry (lost at `ok`,
  before the user says "save that"); (c) the database.
- When: (a) **always**, in memory; (b) only after a `startSession` call (an agent that forgets loses the session).
- Who writes the draft: (a) **a deterministic skeleton from the server, refined by the agent, reviewed by the person**
  (decision 21: judgement stays with the agent); (b) the algorithm alone (over-specific tasks); (c) the agent from the
  raw log (free XML, leaked values).
- *Recommended: (a), (a), (a).*

**P20. The SAIL converter** (R5.4).

- (a) **In 3c: a static mapper in `skyve-sail`** (where `DisplayText` and the executor's menu and row logic are), with
  its report, and a test that its statements equal the calls the engine executor makes for every convertible step
  (the executor is the oracle). A Control Panel button can come later.
- (b) Later, after phase 3.
- *Recommended: (a).* It is how existing SAIL scripts become tasks, and it shares 3c's draft builder.

**P21. What F3's generic UI draws from** (R4.5).

- (a) **`describeTask`'s answer**: labels, help, order, groups, defaults, required, options, the file and collection
  inputs. A schema-driven form in Vue, using the same endpoint as an agent, so "the same result as an agent" holds by
  construction.
- (b) A transient document generated from the contract, drawn by the existing renderers: nothing in this tree builds
  a document at run time, a generated document is in no role so access checks refuse it, and the `params` view
  scaffold looks unreachable (`ViewGenerator.generate` throws for it). A 1-2 day spike in F3 can test it.
- *Recommended: (a);* phase 3 fixes the `describeTask` contract with that in mind.

**P22. The contract on an existing action** (R4.4, R1 Q8).

"The same contract can sit on an existing action, which makes a single-document job a task with no steps."

- (a) **A task file with two steps** (`open` or `new`, then `action`, and `save` if the action does not): no new
  element, validated like any task.
- (b) A `<run document action save/>` element as shorthand for the same steps.
- (c) A contract inside the behaviour action XML, or a Java method: Java actions get nothing, or a large contract on a
  method `generateDomain` would have to instantiate.
- *Recommended: (a).* (b) can be added as sugar if real tasks show the pattern often.

## Affected modules

| Module | What phase 3 changes |
|---|---|
| `skyve-core` | `task.xsd` model (`org.skyve.impl.metadata.repository.task`), `TaskImplementation` and `TaskContext` (`org.skyve.metadata.task`), the repository's task path, `StatementHost` and behaviour `forEach`, the restricted EL context, `TaskValidator` and its hook in `LocalDesignRepository`/`DomainGenerator`, `XMLMetaData` |
| `skyve-ext` | `TaskRunner`, `TaskMode` (`org.skyve.agent`), `EXT.getTaskRunner()`, `DefinitionValidator` for stored rows, the startup job, the `agent.task` settings |
| `skyve-web` | `DefaultTaskRunner` and its run store, expressions and values in the agent package; the catalogue tools; `observe` with `changes`; the session log and `draftTask`; surfaced tools and annotations; `McpServlet` unchanged except annotations |
| `skyve-war` | Both schema copies; `admin.StoredDefinition` with its Bizlet, views, roles and menu; kitchen-sink fixture tasks; H2 tests; `skyve.json` |
| `skyve-sail` | The SAIL-to-task converter (3c) |
| `skyve-maven-plugin` | `validateStoredDefinitions`; `newTask` scaffold (optional) |
| docs | `docs/architecture-design.md` (a Tasks section), a developer guide page for task files, `docs/sail.md` (the converter), `docs/skyve-12-changes.md`, this plan |

## Dependencies

- **Phase 2**, merged into `cockpit` at dbe2a428d5, and stream 2c-tabs (decision 102), which `cockpit` takes when it is
  gated. Phase 3 branches from `cockpit` after that merge, or merges `cockpit` in before 3a's gate.
- **The cockpit** (`Cockpit.notify`, `CockpitEligibility`'s membership queries, `Persistence.addAfterCommit`), for
  3b's notifications and sharing.
- **Nothing from F1.** F1 and phase 3 meet at `behaviour.xsd` (P4) and at the stored behaviour XML (P5's note for F2).

## Backward compatibility

- **Additive and off by default.** With no `<agentRoles>`, no task is listed or run, and the startup job is not
  scheduled.
- **One new table, `ADM_StoredDefinition`, in every application** (admin is assembled into each). `ddlSync` adds it;
  the upgrade note gives the DDL for sites without it. Enum columns are sized for every value planned (`behaviour`, 9
  characters), as `AgentToken.scope` had to be widened once.
- **One new role, `admin.AgentAdministrator`.** Additive.
- **`generateDomain` validates behaviour action files fully** (P6 b). A project with an action file that names a
  missing binding, or a broken expression, now fails its build. The release note says so.
- **`behaviour.xsd` gains `forEach`.** Existing files stay valid. A file using it does not load on Skyve 10 (P4).
- **Tool counts.** A `read` token lists 6 tools (4 + `searchTasks`, `describeTask`); a `write` token 28 (23 +
  `searchTasks`, `describeTask`, `runTask`, `endTask`, `draftTask`), plus any surfaced tasks in 3c. Not released, so no
  note is needed beyond the release text.
- **Tool annotations** (3c) may change how a client prompts: a tool marked read-only may be auto-approved.

## Current state observed

From the research, with the code cited there.

- **The EL is unrestricted.** `ELExpressionEvaluator.newSkyveEvaluationProcessor` builds a stock `ELProcessor`
  (`skyve-core/.../impl/bind/ELExpressionEvaluator.java:976-990`) with `bean`, `user` and `stash`. A probe of the same
  library from `~/.m2` (Jakarta EL 6.0.1, Expressly 6.0.0, as `pom.xml:38` pins) evaluated
  `Runtime.getRuntime().availableProcessors()`, `System.getProperty('java.version')` and `bean.getClass().getName()`.
  Skyve's added resolvers sit beside the standard ones and do not remove them (not run with Skyve's own resolvers; a
  red test in 3a pins it).
- **Inputs and variables are in no expression context**, so the plan's `{el:receiptDate}` does not resolve today
  (R1.4.4, R2.2.1).
- **`generateDomain` checks behaviour actions for shape only**, and never loads an action file nothing names (R1.2.3).
  Its errors are the first `MetaDataException`; there is no list (R1.2.4). The same validation also runs at every
  start in `ValidateMetaDataJob`, which cannot stop the server (R1.2.1, R3.4.c).
- **No database-backed repository exists**; the dynamic repositories are only ever a session delegate (R1.1.3). The
  database store is new, and it sits beside the repository chain, not in it (R1.3).
- **Two schema copies**, byte-identical, generated from JAXB by `XMLMetaData.main` (which throws on an unknown
  namespace) except `sail.xsd`, which is hand-written; nothing checks that the copies agree (R1.1.1).
- **Statements are bound to a bean**: `StatementMetaData.execute(Bean)`, `SetStatement` is `BindUtil.set` with
  coercion, the child lists are fixed in three annotations (R1.4.1).
- **An in-process `AgentService.call` is not rate-limited**: the limit counts in `authenticate` (R2.3). There is no
  per-call timeout and no frame cap in the engine (R2.8). `call` does not check `canUseAgents` (R2.3).
- **`ConversationEngine` is package-private**; the lock, transaction, hold and question handling live in
  `DefaultAgentService.conversation` (R2.3).
- **`c` changes whenever the current bean changes** (a zoom, a save of a new record) (R2.1).
- **The engine's question model replays the call** from the start with the answers so far (R2.6.3): unsafe for a
  task that has saved.
- **The observation has no list of pending changes** and no diff (R2.7.1, R5.1.4); `Bean.originalValues()` and
  `FrameStack.ChangedOutside`'s graph walk are the base for one.
- **The SAIL engine executor confirms every hold and answers every question** for the person
  (`SailEngineExecutor.java:4222-4260`): right for a test, wrong for a task (R2.5).
- **The tool registry is static**; `tools(principal)` filters by scope only; `AgentSchemaH2Test` hard-codes 4 and 23;
  `AgentSchemas` allows `type` as a list but no `default`, `minItems`, `format` or `pattern`; tools carry no
  annotations (R4.1).
- **Skyve scopes a document for all its rows**: sharing per row needs a predicate in the store's query, as the cockpit
  does (R3.3).
- **Nothing records a session**: the engine keeps state, not history; the audit holds saved beans of audited documents
  only; the call log holds no values (R5.1).

## Implementation plan

### Contracts fixed here

Settled before any stream starts, so that streams code against them. Names are proposed with the P answers they rest
on.

#### The task file

```xml
<task xmlns="http://www.skyve.org/xml/task" name="UploadExpenseClaim" effect="creates" confirm="preview">
  <documentation>For developers.</documentation>
  <description>Makes and submits an expense claim for the signed-in member of staff. ...</description>
  <examples><example>Claim $22 for the taxi to the airport on 3 December, receipt attached.</example></examples>
  <inputs>
    <input name="receiptDate" document="ExpenseClaim" attribute="receiptDate" />
    <input name="category" document="ExpenseClaim" attribute="category" />     <!-- an identity: a bizId -->
    <input name="amountIncTax" document="ExpenseClaim" attribute="amountIncTax" />
    <input name="comment" document="ExpenseClaim" attribute="comment" required="false" />
    <input name="receipt" type="content" required="false" />
  </inputs>
  <outputs>
    <output name="tax" document="ExpenseClaim" attribute="amountTax" />
  </outputs>
  <roles><role name="StaffMember" /></roles>
  <steps>
    <new document="ExpenseClaim" />
    <set binding="receiptDate" expression="{el:receiptDate}" />
    <set binding="category" expression="{el:category}" />
    <set binding="amountIncTax" expression="{el:amountIncTax}" />
    <set binding="comment" expression="{el:comment}" />
    <if condition="{el:not empty receipt}">
      <then><set binding="attachment" expression="{el:receipt}" /></then>
    </if>
    <get binding="amountTax" variable="tax" />
    <action name="Submit" />
  </steps>
  <onFailure>
    <cancel />
  </onFailure>
</task>
```

- **Root**: `name` (equals the file name), `effect` (`reads` < `creates` < `updates` < `deletes` < `external`; one
  value, at least the effect the steps derive), `confirm` (`none` default, `preview`, `human`), `surface` (`tool`; 3c;
  files only). Children in order: `documentation?`, `description`, `examples?`, `inputs?`, `outputs?`, `roles?`, then
  exactly one of `steps` or `java className`, then `onFailure?`, `properties?`.
- **An input** is bound (`document` and `attribute`, optional `module`; type, enum, domain values, label and help come
  from the attribute) or typed (`type`: `text`, `integer`, `longInteger`, `decimal2`, `decimal5`, `decimal10`, `bool`,
  `date`, `time`, `dateTime`, `content`: the wire type names of decision 50). Optional `required` (default: the
  attribute's), `default` (a literal), `group` (a title for F3), `label`, `help`. A bound collection attribute makes a
  collection input, whose nested `<input>` elements bind to the element document's attributes, with `max` (default 50,
  the `set` list limit). An input bound to an association is an identity (a bizId); a search text is a `text` input
  used by `find` (decision 23).
- **An output** has the same binding or type form and is assigned by a `get`, `find` or `call` whose `variable` has
  the output's name.
- **`roles`**: module roles that see the task in the catalogue. Visibility only; every step is still guarded. Empty
  means anyone who can open the first document.
- **`<java className>`**: files only (P18); a class implementing `TaskImplementation` (below).
- **`<onFailure>`**: statements run once when a step fails, with `failedStep`, `failureCode` and `failureMessage`
  defined. Not run for a wait (`questionPending`, `humanConfirmationRequired`), nor after `taskLimit` (only the
  runner's own `cancel`s then). A failure inside it answers `taskFailed` with both causes. After `onFailure`, the
  runner cancels any conversation still open.

<a id="statements"></a>
#### Statements

Within decision 44. A statement acts on the **current conversation** (the last opened, or the one a list grid's zoom
moved to) and its current frame.

| Statement | Attributes | Engine call | Note |
|---|---|---|---|
| `new` | `document`, `module?` | `open` with no bizId | |
| `open` | `document`, `module?`, `bizId` (an expression) | `open` | A literal bizId only in a file task (P18) |
| `zoomIn` | `binding`, `row?` | `zoomIn` | `row` for a grid row or a list grid row |
| `zoomOut`, `ok`, `cancel`, `save`, `delete` | `confirmed?` on `ok`, `save`, `delete` (files only) | the tool of the same name | |
| `add` | `binding`, `variable?` | `add` | `variable` takes the new row's bizId |
| `remove` | `binding`, `row?` | `remove` | |
| `select` | `binding`, `row?` | `select` | No `row` clears the selection (decision 94) |
| `set` | `binding`, `expression`; `grid` and `row` for an inline cell | `set` (one binding per call); `attach` for a content input | The value is typed by the target attribute and sent as wire JSON |
| `get` | `binding`, `variable` | `get` | |
| `find` | `binding`, `search`, `variable` (a lookup); or `document`/`query`, `variable` with `<where column op expression/>` children (a list) | `find`, or `query` | Exactly one row sets the variable to its bizId; none fails `taskNotFound`; 2 to 20 ask with the candidates as buttons; more fails `taskNotFound` with "narrow the search" (P12) |
| `action` | `name`, `confirmed?` (files only) | `action` | |
| `if` | `condition`; `then`, `else` | none | |
| `forEach` | one of `input`, `variable`, `binding`; `var`; `max?` | none, or `rows` to snapshot a grid's bizIds | Over a collection input: an item per iteration; over a grid: its rows by bizId, snapshot first |
| `ask` | `variable`, `title?`, `message`; `<option code label/>` children | none | Waits (3b) |
| `call` | `task`; `<with input expression/>` children; `variable?` per output by `<result output variable/>` | none | Same caller, new scope, depth `maxDepth` |
| `fail` | `message` (an expression) | none | New: ends the run with `taskFailed` and the message, running `onFailure`. Needed by the prototype's probes ("open the timesheet if it exists, else stop") |

Statements not taken: `navigateMenu`, `tabSelect`, `dataEnter` and every other SAIL step name (decision 44);
`invoke`, `invokeStatic`; a grid-cell or title read (R5 Q7: rows are found by `find` and read by `zoomIn` and `get`).

#### Expressions

- `{el:...}` is evaluated by a restricted EL context (P5): identifiers are the task's inputs, its variables, `bean`
  and the fixed Skyve functions; `bean` is the current frame's visible fields, by binding, walking dotted bindings;
  values are typed as the wire types decode them (`AgentValues.decode`), decimals as `BigDecimal`. A method call, a
  class name, an import, `user` or `stash` is refused: at validation with the expression's path, and at run with
  `taskExpression`. Names `bean`, `user` and `stash` are reserved for inputs and variables.
- `{binding}` and `{bean:binding}` read the current view's field, as `bean` does.
- `{USER}`, `{USERID}`, `{USERNAME}`, `{CONTACTID}`, `{DATAGROUPID}`, `{CUSTOMER}`, `{DATE}`, `{TIME}`, `{DATETIME}`,
  `{TIMESTAMP}`, `{i18n:...}`, `{role:...}`: as today. Any other prefix is refused.
- A literal without braces is a string, or the input's declared type for `default`.
- `set` encodes the value for the target attribute (`AgentValues.encode`), turns `Integer` into `Long`, and round-trips
  the arguments through JSON before the call, as the SAIL executor does (R2.2.4). A value that cannot be encoded is
  `taskExpression`.

#### Java contracts

```java
// skyve-core, org.skyve.metadata.task
public interface TaskImplementation {
	/** Runs the task. Returns the outputs by name. A refusal of a call throws TaskStepException. */
	@Nonnull Map<String, Object> run(@Nonnull TaskContext context, @Nonnull Map<String, Object> inputs);
}
public interface TaskContext {
	/** One engine call as the caller, through the view guard: a tool name of AgentToolNames and its arguments. */
	@Nonnull Map<String, Object> call(@Nonnull String tool, @Nonnull Map<String, Object> arguments);
	@Nonnull User getUser();
}
// A Java task runs to its end in one exchange. A hold inside it is in the scope of the task's confirm="human"
// (P10) or fails taskFailed; a bizlet question inside it fails taskFailed.

// skyve-core, org.skyve.impl.metadata.repository.task
public final class TaskValidator {
	public static @Nonnull List<TaskProblem> validate(@Nonnull Customer customer, @Nonnull Module module,
														@Nonnull TaskMetaData task, @Nonnull TaskStore store);
}
public record TaskProblem(@Nonnull String path, @Nonnull String code, @Nonnull String message) {}
public enum TaskStore { file, saved, system }   // the rules of P18 follow the store

// skyve-ext, org.skyve.agent
public interface TaskRunner {
	@Nonnull AgentAnswer run(@Nonnull AgentPrincipal principal, @Nonnull String task,
								@Nonnull Map<String, Object> inputs);
	@Nonnull AgentAnswer end(@Nonnull AgentPrincipal principal, @Nonnull String run, boolean commit);   // 3b
	@Nonnull AgentAnswer confirm(@Nonnull AgentPrincipal principal, @Nonnull String id,
									@Nonnull Map<String, Object> arguments);                                // 3b
	@Nonnull AgentAnswer answer(@Nonnull AgentPrincipal principal, @Nonnull String id, @Nullable String code,
									@Nonnull Map<String, Object> arguments);                                // 3b
}
```

`EXT.getTaskRunner()` beside `getAgentService()`. `DefaultAgentService.gate` sends `runTask` and `endTask` to the
runner, and its `confirm` and `answer` send ids the runner issued to the runner, so `McpServlet`'s elicitation and
retry paths are unchanged (R2.3). The runner's `AgentCaller` (`call`, `confirm`, `answer`) is in-process over
`AgentService` with `InProcessAgentEndpoint.inTransaction`'s pattern; it catches a `RuntimeException` from a call as a
step failure and restores the caller's persistence.

#### The tools

| Tool | Scope | Input | Result |
|---|---|---|---|
| `searchTasks` | read | `text?` (2-100), `module?`, `effect?`, `start?`, `limit?` (1-50) | `{tasks: [{task, title, summary, store, effect, confirm}], start, limit, totalTasks, more}` |
| `describeTask` | read | `task` | `{task, title, description, examples, store, effect, confirm, inputs: <JSON Schema>, outputs: <JSON Schema>, confirms: [text], holds: [{kind, name}], invalid?: [problem]}` |
| `runTask` | write | `task`, `inputs` (object) | `{run, status: "done", outputs, saved: [{module, document, bizId}]}` or `{run, status: "previewed", pending, stoppedBefore: {step, statement}, c}` (3b); waits and failures as refusals |
| `endTask` | write | `run`, `commit` | as `runTask` (3b) |
| `draftTask` | write | `c?` | `{xml, decisions: [...], unresolved: [...]}` (3c) |

- **Task keys**: `module.Name` for a file task and its `system` override; `saved.<owner user name>.<Name>` for a saved
  task (the catalogue also gives its bizId, which is accepted, since a user can be renamed). A key never searches
  across namespaces (decision 43).
- **Input schemas** are generated per customer and locale by one mapper (`AttributeSchemas`, R4.2.2): an object whose
  properties are in contract order, with `title` (label), `description` (help, and the domain's descriptions),
  `default`, and per wire type: `string` with `maxLength`; `integer` with its range; `number` for decimals (input also
  accepts a plain-decimal string, said in the description, not as a type array); `boolean`; dates and times as
  strings with their pattern in the description; `enum` for an enumeration and a constant domain (a variant or
  dynamic domain is checked when the step runs); an association as a bizId string; content as `{fileName,
  contentType, base64}`; a collection as an array of such objects with `maxItems`. `AgentSchemas` learns `title`,
  `default` and `minItems`.
- **New refusal codes**: `taskInvalid` (with `detail.problems`), `taskFailed` (with `detail.step`, `detail.statement`
  and the engine's code and message), `taskNotFound`, `taskExpression`, `taskLimit`, `taskEnded`. A refusal of a step
  keeps the engine's refusal inside `taskFailed`'s detail, never as the top code, so an agent tells "the task failed"
  from "the call was refused".
- `AgentTools.INSTRUCTIONS` gains a paragraph: look for a task before driving views; `describeTask` before
  `runTask`.
- `describeSystem` gains `tasks`: at most 20 `{task, summary}` the user can run, file tasks first.

#### `observe` with changes (3b)

`observe {c, changes: true}` adds `changes: [{document, bizId, created, values: [{binding, from, to}]}]` for every
changed bean of the conversation's graph, values encoded by `AgentValues.encode`, filtered by the view guard; a hidden
or `secret` change is counted (`hiddenChanges`), never listed. Built from `originalValues()` and
`FrameStack.ChangedOutside`'s walk.

#### `admin.StoredDefinition` (3b)

| Attribute | Type | Note |
|---|---|---|
| `kind` | enum `task`, `process`, `behaviour` | phase 3 writes `task` |
| `namespace` | enum `saved`, `system` | `system` only by `AgentAdministrator` |
| `module`, `name` | text 128, text 100 | `name` equals the XML's |
| `xml` | memo, not indexed | the definition, the same text a file holds |
| `version` | integer | bumped on each change of `xml` |
| `description`, `effect` | text 500, enum | derived on save, for the catalogue |
| `enabled` | boolean | |
| `sharing`, `sharedWith` | enum `private`, `user`, `group`, `role`, `customer`; text 100 | P16 |
| `state`, `errors`, `validatedTime`, `errorsDigest` | enum `valid`, `invalid`; memo; timestamp; text 64 | not audited; written by SQL by the startup job |
| `overridesDigest`, `fileChangedTime` | text 64; timestamp | `system` rows: SHA-256 of the file task it was made from |

Owner: `bizUserId`. `AgentUser` gets create, read and update of its own rows (`CRUDU`) and the `Share` action;
`AgentAdministrator` customer scope. The catalogue and runner read through a `StoredDefinitionStore` (skyve-ext) with
customer scope and one visibility predicate (R3.3), never the document's scope alone. Unique on `kind`, `namespace`,
`module`, `name`, owner; the Bizlet checks `system` rows, whose owner a null-tolerant constraint would not catch.

### 3a: the language and file tasks

- **Model and repository** (R1.3, R1.6). JAXB classes, `XMLMetaData` (contexts, unmarshal from file and string,
  marshal, `main`'s namespace branch, `JAXBFixingVisitor` cases), both schema copies plus a test that they are
  identical, the repository path, dev reload and eviction. A test fails when a fixture task is not seen, so a stale
  `target/classes` cannot pass for the wrong reason (R1.7).
- **`StatementHost` and `forEach`** (R1.4). Behaviour `forEach` with its fluent class and `convert` branch; a
  reflection test that every statement class is in all three element lists.
- **Expressions** (P5). The restricted context, for run and for validation (the validation form types each input and
  variable, and resolves `bean` against the document's attributes); a red test for each refused form, including the
  probe's three expressions. Return-type checks use attribute types from metadata, not the generated class, so a task
  added with a new document validates on the first generate (R1.5 hazard).
- **The validator** (R1.5). Every problem, then one `MetaDataException` per customer with all of them, in
  `validateModuleForGenerateDomain` over `getTaskNames` for every module; behaviour action files through the same
  walker (P6). One bad fixture per check, each asserting `generateDomain` fails, and one unreferenced bad file.
- **The runner** (R2.1, R2.3). The interpreter, scopes, the conversation stack following `c`, `forEach` snapshots,
  `find`, `call`, `onFailure`, `fail`, the budget, the codes, the `actedBy` suffix restored in `finally`. A run that
  meets a hold or a question in 3a stops with it and cancels its conversations; 3b makes it resumable.
- **The catalogue**: the three tools, the schema mapper, `describeSystem`'s `tasks`, `INSTRUCTIONS`, the counts in
  `AgentSchemaH2Test` (6 and 26 after 3a), and the listing filter (roles, `canOpen` on the first document).
- **Java tasks**: the interfaces, a kitchen-sink Java task, and the validator's class check.

### 3b: waits, preview and saved tasks

- **The run store and waits** (R2.6.3, R2.4; P10, P11, P12): `TaskRuns`, `ask`, inner holds passed on and resumed,
  the task-level confirmation with its scan and scope, preview, `endTask`, `observe` with `changes`, expiry, `taskEnded`.
- **Saved tasks** (R3; P15 to P18): the document, the Bizlet (validate, derived columns, sharing and namespace rules),
  the roles and menu (admin's menu names `agent` for it), the store and its predicate, resolution (an enabled `system`
  row, then the customer's file, then the module's), the startup job beside `scheduleCockpitJob` (gated on
  `JOB_SCHEDULER` and customers with agent roles; SQL status updates; one notice per customer per changed digest, to
  the owner and the administrators by cockpit notification and a security log entry with email), the run-time check,
  the export download action and the Maven goal `validateStoredDefinitions` (an exported tree or a backup zip's CSV).

### 3c: save as a task, SAIL conversion, surfaced tasks

- **The session log** (R5.1): `AgentSessionLog` fed from `gate`'s `finally`, entries as R5.1.4's table, bounds and
  expiry, read by the key that made it.
- **`draftTask`** (R5.2): the span (a conversation and those it opened), drops, the mapping to statements, value
  classification against the observed values, `find` for associations, list rows as `find` with `<where>`, `forEach`
  folding of same-shaped groups, effect and confirm, `{USERID}`-style replacement of the saver's own identity, never a
  literal bizId or a `personal` value as a constant; `decisions` and `unresolved`; a preview replay check where the
  task saves once at the end. The agent saves the refined XML as a `StoredDefinition` through the conversation tools.
- **The SAIL converter** (R5.4): the static mapper with R5.4.2's table, `DisplayText` reused inside `skyve-sail`, the
  report, `<unresolved>` (accepted by the XSD only in a draft), and the oracle test against the executor's calls on
  the kitchen-sink and converters scripts.
- **Surfaced tasks and annotations** (R4.1.5, R4.3.6): `surface="tool"`, per-principal `tools()` and `tool(name)`,
  typed schemas, the tool list's size measured; annotations on all tools.

### Streams

As phase 2: each stream in its own worktree and rsync'd Maven mirror, merged into the sub-phase branch by the
orchestrator after its gate; product-code streams on Opus; one combined review per stream; one Opus correctness review
before each phase gate; streams touch only the files they own. **Contracts first**: each sub-phase starts with a seam
commit by the orchestrator or the first stream (interfaces, empty classes, the XSD, the tool schemas), recorded as
`seam.sha`, so that the other streams merge it at once and code against it, as 2c's executor seam did.

| Sub-phase | Stream | Builds | Owns |
|---|---|---|---|
| 3a | S1 `3a-model` | Seam: `task.xsd`, JAXB model, `XMLMetaData`, repository path, `StatementHost`, behaviour `forEach`, Java interfaces; fixture task files | skyve-core `repository/task`, `repository/behaviour`, `metadata/behaviour`, `metadata/task`, `XMLMetaData`, the repository classes; both schema copies; kitchen-sink `tasks/` |
| 3a | S2 `3a-expressions` | The restricted EL context (run and validation), its red tests | skyve-core `impl/bind` additions; skyve-web `TaskExpressions`, `TaskValues` |
| 3a | S3 `3a-validator` | `TaskValidator`, the `generateDomain` hook, behaviour action validation, bad fixtures | skyve-core `TaskValidator`, `LocalDesignRepository`, `DomainGenerator`; skyve-war bad-fixture module or test resources |
| 3a | S4 `3a-runner` | `TaskRunner`, `DefaultTaskRunner` (straight-through), the three tools, the schema mapper, `describeSystem`'s `tasks`, Java tasks, H2 and MCP tests, the expense claim | skyve-ext `org.skyve.agent`; skyve-web agent package (new files, `gate`, `AgentTools`, `AgentToolNames`) |
| 3b | S5 `3b-runs` | The run store, waits, the task-level confirmation, preview, `endTask`, `observe` with `changes` | skyve-web agent package: runner and run store, `ConversationEngine` (`changes` only), `DefaultAgentService` (`confirm`/`answer` routing) |
| 3b | S6 `3b-store` | `StoredDefinition`, Bizlet, roles, menu, store, resolver, startup job, notices, run-time check, export, Maven goal | skyve-war admin `StoredDefinition` and `admin.xml`; skyve-ext store and job; `QuartzJobScheduler`; skyve-maven-plugin |
| 3c | S7 `3c-session` | Session log, `draftTask`, the shared draft builder | skyve-web agent package (log, draft); the builder package |
| 3c | S8 `3c-sail` | The converter, its report, the oracle test | skyve-sail `org.skyve.sail.task`; skyve-war converter tests |
| 3c | S9 `3c-surface` | Surfaced tasks, annotations, the tool-size measurement | `AgentTool`, `AgentTools`, `McpServlet.toolsList`, `DefaultAgentService.tools` |

Overlaps and their seams: S2, S3 and S4 code against S1's seam (the model classes) and S2's expression interface;
S3's walker and S4's runner both walk the statement tree, so S1 also commits the visitor interface. S5 and S6 meet only
at the runner's task lookup (S6 commits the store interface first). S7 and S8 share the draft builder: S7 commits its
interface (log entries in, draft model out) first and S8 feeds it from SAIL steps. S9 touches `AgentTools` and
`DefaultAgentService.tools`, which S5 does not.

### Order

1. **3a**: S1's seam first (a day's part); then S1, S2, S3 and S4 together. Phase gate; report; stop for Mike.
2. **3b**: S5 and S6 together, S6's store interface first. Phase gate; report; stop.
3. **3c**: S7's builder interface first; then S7, S8 and S9 together. Phase gate; report; stop.

If Mike asks for it, 3b's S6 can start during 3a, coding against S1's seam and S3's validator interface: it touches
none of 3a's files.

### Gate for each stream and sub-phase

As phase 2, with the lighter-gates rules:

| Gate | What |
|---|---|
| Stream | Its tests; the touched agent tests; every refusal in its scope shown red (the check patched out, the test failing); changed lines covered; ECJ 0 new against the sub-phase base; Sonar 0 on changed lines; one combined review |
| Sub-phase | The full unit and H2 suite; the acceptance checklist; every refusal red again on the final tree; the Opus correctness review fixed; the review-miner rubric, PR and code-slop reviews; a real-client run with writes against a deployed server (ports agreed at kick-off); for 3a and 3c, the browser SAIL kitchen-sink suites (schema and repository changes touch every view's loading) |

## Acceptance checklist

3a:

- [ ] A kitchen-sink task file that names a missing document, a missing binding, a missing action, an unknown role, an
      undeclared input or variable, a refused expression form, an understated effect, both or neither of `steps` and
      `java`, or a `call` cycle fails `generateDomain` with every problem listed; so does an unreferenced one.
- [ ] A behaviour action file with a missing binding or a broken expression fails `generateDomain` (P6 b).
- [ ] Each of the probe's three expressions, and `user` and `stash`, is refused at validation and, in an expression
      built at run, `taskExpression`; each refusal shown red.
- [ ] A customer's task file overrides the module's for that customer only.
- [ ] Behaviour `forEach` over a collection sets each element, and `max` fails loudly.
- [ ] The expense claim task runs through `runTask` on the claim fixture: 22.00 at 10 percent gives 20.00 and 2.00,
      `tax` is 2.00, the claim is saved and submitted. Its audit rows equal those of the same steps made by hand
      through the tools, apart from `actedBy`'s suffix.
- [ ] Every statement runs in a kitchen-sink task: `new`, `open`, `zoomIn`, `zoomOut`, `add`, `remove`, `select`,
      `set` (field, inline cell, content), `get`, both forms of `find`, `action`, `save`, `ok`, `cancel`, `delete` (held
      in 3a), `if`, `forEach` over an input and over a grid, `call`, `fail`, `onFailure`.
- [ ] A step the caller may not take is refused inside the run, with no later step run, and `onFailure` cancels: a
      hidden field (`notOnView`), a disabled one, an action not offered, a lookup value not offered, a document the
      caller cannot create.
- [ ] Each budget limit answers `taskLimit`; a run never takes the caller past 15 conversations.
- [ ] `searchTasks` lists only tasks whose role the caller holds and whose first document they can open; `describeTask`
      of any other answers `notFound`. A `read` token lists `searchTasks` and `describeTask` and is refused `runTask`.
- [ ] A Java task runs through `TaskContext.call` with the guard applied.
- [ ] Over MCP, Claude Code headless with only the tools makes an expense claim through the task in at most three tool
      calls (`searchTasks` or `describeSystem`, `describeTask`, `runTask`).
- [ ] The programme item "Task, process and ontology files that reference a missing document, binding or action fail
      `generateDomain`" is ticked for tasks, with the scope stated.

3b:

- [ ] An `ask` is answered by the agent through `answer` and by a person through elicitation; the run resumes at the
      next statement, and no earlier step runs twice (a save before the `ask` is saved once).
- [ ] A `find` with several candidates asks; with none it fails `taskNotFound`.
- [ ] A task with `confirm="human"` stops before its first committing statement, shows the pending changes and the
      holds it may meet, and on "yes" runs them without asking again; a hold outside that list is asked again; a
      client without elicitation is refused `humanConfirmationRequired` and nothing is committed.
- [ ] A task with `confirm="preview"` answers its pending changes (including the GST split computed by the server) and
      the conversation; `endTask` with `commit` saves what was previewed plus the caller's own edits made in between;
      without `commit` nothing is saved; after expiry `taskEnded`.
- [ ] A saved task cannot have a Java implementation, a literal bizId, `confirmed="true"`, or `surface`; each is
      refused at save with the problem.
- [ ] A saved task with the same name as a system task does not mask it; an `AgentAdministrator`'s `system` override
      does, for that customer only; an invalid override refuses the task and never runs the file.
- [ ] **A task that user A saved and shared runs for user B with B's permissions and no more** (the programme item):
      B without create on the document is refused at `new` with no row written; a field B cannot see is refused
      `notOnView`; A losing a role changes nothing for B. Each shown red.
- [ ] Sharing follows P16: an owner cannot share with a role or the customer without `AgentAdministrator`; a user
      outside the share does not see the task.
- [ ] A deployment that removes a field a saved task sets marks the row invalid at startup, tells the owner and the
      administrators once, and every run answers `taskInvalid` with the problem.
- [ ] `validateStoredDefinitions` fails a build on an exported task that names a removed binding, and passes a valid
      export (the programme item "A site's exported runtime definitions are validated in the build, and a removed
      binding fails it", for tasks).

3c:

- [ ] After an agent makes an expense claim by hand, `draftTask` gives a task with the claim's fields as inputs, the
      category as an input found through `find`, `tax` as a candidate output, no bizId, and `confirm="preview"`; saved
      and run by another user, it makes the same claim.
- [ ] A session that adds three grid lines of the same shape drafts a `forEach` over a collection input.
- [ ] The prototype's three tasks (`UploadExpenseClaim`, `FillTimesheet`, `InvoiceUninvoicedTime`), where their
      documents exist in a fixture, are compared with the drafts of the sessions that made them; every difference is
      named.
- [ ] The kitchen-sink and converters SAIL scripts convert with every step reported; the converted statements equal
      the engine executor's calls for every convertible step; a step that cannot cross is an `<unresolved>` element
      that the validator refuses in a runnable task.
- [ ] A file task with `surface="tool"` is listed as `<module>_<Name>` with typed schemas and runs in one call; the tool
      list's size is reported before and after.
- [ ] Every tool carries annotations; a real client's behaviour with them is recorded.

## Better engineering notes

- **Two walkers of one tree.** The validator and the runner both interpret the statements; S1's visitor keeps them on
  one model, and a test runs every fixture task through both.
- **Name every difference.** A task run and the same steps by hand (3a), a draft and the hand-written task (3c), the
  converter and the executor (3c): each compared by a script, each difference in a named table with its reason, as
  2c's `KnownDifferences` did. One copy of each expectation.
- **A red for every refusal**, including the validator's and the expression restriction's.
- **The rate limit does not bound a run**; the budget does. Keep its defaults in one place.
- **Know what the browsers do.** Where a task's step meets a renderer difference, the engine already matches
  SmartClient (decision 53); the runner adds none of its own.
- **Answer fast**: no fixed waits anywhere in the runner or its tests; a wait is a refusal or a question.

## Findings outside the agent code

- **Communication templates evaluate `{el:}`** through `Binder.formatMessage` (`CommunicationUtil.java:171`, `:878`),
  so whoever may edit a communication template can write an expression with the reach the probe showed. Read, not run
  end to end. Not changed by phase 3; worth its own look, with the same restricted context as an option.
- **Flows' stored behaviour XML** (F1) runs full EL from a database row until F2 applies P5's restriction.
- **`AgentService.call` does not check `canUseAgents`** (R2.3). In-process callers (the SAIL executor, the runner)
  build their own principal; F3 decides who may run a task without an agent role.

## AI validation plan

- Build and test only in rsync'd mirrors, `mvn -o`, never `mvn install`; nothing in Mike's checkout or
  `skyve-cockpit`; rsync metadata into `target/classes` before any generate (R1.7).
- Each stream: unit and H2 tests through `AgentService.call` and `McpServlet` following `docs/ai/test-patterns.md`;
  each refusal red with its check patched out; changed lines covered; ECJ against the sub-phase base; Sonar on changed
  lines.
- `generateDomain` timed with `DomainGenerator.validate` on the skyve-war customers before and after the validator,
  and reported (R1.2.5).
- Each sub-phase: the full suite, every refusal red on the final tree, the Opus correctness review, the review-miner
  reviews, and a real-client run against a deployed server (WildFly, H2, access control on): Claude Code headless
  (`--mcp-config`), the TypeScript SDK 2.x for elicitation (3b's confirmation and `ask`), the 1.x SDK, and the MCP
  Inspector `--strict`; every token revoked before the server stops, no token in any evidence.
- 3a and 3c: the browser SAIL kitchen-sink suites stay green.

## User validation suggestions

- Read the statement table against two Apps jobs the prototype did not try, and say what is missing.
- After 3a, open the expense claim task file and change it: break a binding and watch `generateDomain` fail; run it
  from Claude Code.
- After 3b, save a task as one user, share it, and run it as a user with fewer rights.
- After 3c, make a claim by hand, ask for a draft, and read its decisions list.
