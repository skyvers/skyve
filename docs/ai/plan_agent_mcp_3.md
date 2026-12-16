# Plan: Agent phase 3 - Tasks

11 December 2026. **Mike answered P1 to P23 on 11 December.** They are decisions 108 to 130 of
[plan_agent_mcp.md](plan_agent_mcp.md) (P1 is 108, P23 is 130), after FOR-MIKE-2c 11 to 16, which are decisions 102
to 107; this plan still cites them by their P and FOR-MIKE-2c numbers. Research notes, read from `cockpit`
dbe2a428d5: `~/skyve-sail-work/agent-3/research/`, cited below as R1 (task metadata and `generateDomain`), R2 (the
runner on the conversation engine), R3 (database-stored tasks and runtime validation), R4 (the catalogue over MCP and
the contract) and R5 (saving a session as a task, and SAIL conversion), with their section numbers (R2.6.3 is section
6.3 of R2). An Opus review of the first draft against the code (`~/skyve-sail-work/agent-3/plan-review.md`, cited as
"review B1", "review M4" and so on) found 3 blockers, 12 majors and 22 minors; all are folded in. A second review of the
plan after Mike's answers (`~/skyve-sail-work/agent-3/plan-review-delta.md`, cited as "delta M1" and so on) found 4
majors and 12 minors; all are folded in too. Nothing was built; one fact was settled by running a three-line probe of
the EL library (see [Current state observed](#current-state-observed)).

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
| **3a The language and file tasks** | `task.xsd` and its JAXB model; task files in `modules/<m>/tasks/`, customer overrides; behaviour `forEach`; the restricted task expression language; the validator in `generateDomain` (tasks and behaviour actions); the runner for straight-through runs (every statement except the waits); `searchTasks`, `describeTask` and `runTask` over file tasks; Java task implementations; kitchen-sink fixture tasks and a claim task over `kitchensink.AgentFixture` | Large |
| **3b Waits, preview and saved tasks** | The run store: `ask` with labelled choices, a person's confirmation of a run, holds inside a run, preview and `endTask` (commit or discard), the engine's pending-changes read; `admin.StoredDefinition` (a mapped base) and `admin.Task` for saved tasks with their namespace, sharing, the administrator override, the four validation points, the startup check, export and the Maven goal | Large |
| **3c Save as a task, SAIL conversion, surfaced tasks** | The session log and `draftTask`; the SAIL-to-task converter in `skyve-sail` with its report; chosen file tasks surfaced as MCP tools of their own; tool annotations | Medium |

Each sub-phase ends with something an agent can use: after 3a a file task runs end to end over MCP; after 3b a user
saves and shares a task and a person confirms a run; after 3c a session becomes a task.

With no `<agentRoles>`, an application differs from phase 2 only by: a new admin table (`ADM_Task`), a new
`ADM_Audit` column (`taskRun`), a new shipped role, `generateDomain` validating behaviour action files it did not
validate before, and the startup job, which does nothing for a customer with no agent roles.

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
   fields the current view shows, checked by the EL gate in its task mode before anything runs: the methods and
   functions the gate allows, no static classes or Java imports but the `Decimal` types, and none of the methods an
   application allows on its beans, for every task in either store (*as built:* see [Expressions](#expressions)).
5. **The validator** (R1.5, R3.4; P6). One `TaskValidator` in skyve-core, returning every problem, used by
   `generateDomain` (which loads every task of every customer, referenced or not), by the stored-task editor, at
   startup and before a run. It interprets the steps to track the current document through `new`, `open`, `zoomIn`,
   `add`, `forEach` and `if`, checks bindings, actions, roles, expressions with their types, inputs, outputs, the
   effect and `call` cycles. The same walker validates behaviour action files.
6. **The runner** (R2.1, R2.3, R2.6; P8, P13, P14). `TaskRunner` in skyve-ext, `DefaultTaskRunner` in skyve-web's
   agent package. It runs in-process through `AgentService.call` as the caller, never `ConversationEngine` directly;
   it never answers a question for a person, and confirms a hold only within what a person confirmed for the run
   (P10, 3b); it has its own budget, because one `runTask` request is one count of the rate limit however many engine
   calls it makes. In 3a it runs every statement except `ask`, runs only tasks with `confirm="none"` (any other answers
   `unsupported`, "needs 3b"), and a run that meets a hold or a bizlet question fails `taskFailed` with the inner
   refusal in its detail and no confirmation or question attached, so no transport asks a person for an id that is
   already gone (review M5).
7. **Java implementations** (decision 22). A file task may name a class implementing
   `org.skyve.metadata.task.TaskImplementation`, which reaches the engine through the same caller as declared steps.
8. **The catalogue** (R4.1; P7, P9). Three fixed tools: `searchTasks` and `describeTask` (`read` scope), `runTask`
   (`write`). `describeSystem` gains a short `tasks` hint. Input and output schemas are generated from the bound
   attributes by one mapper (R4.2.2). A task is listed to a user only if they hold one of its roles (when it names
   any) and can open the document of its first `new` or `open` (`AgentDiscovery.canOpen`, reused). Tasks are found
   through a `TaskCatalogue` interface in skyve-ext with a file-only implementation in 3a, so that 3b adds the database
   half without touching the tools (review M9).
9. **Fixtures and the claim.** Kitchen-sink tasks covering every statement, a set of bad task files for the
   validator's tests, and a claim task with `confirm="none"` over phase 0's claim-shaped fixture
   `kitchensink.AgentFixture` (`category`, `amount`, `amountExTax`, `amountTax`; action `Approve`) (review B2). The
   plan's `UploadExpenseClaim` (below) is the Apps-shaped example of the contract, not a fixture: no `ExpenseClaim`
   document is in this tree. Content inputs are tested on an existing kitchen-sink content fixture.

**3b Waits, preview and saved tasks**

10. **The run store** (R2.6.3; P8, P11). Node-local, per user and principal key, a lock per run (`endTask`, an answer
    and expiry can race), 5 minutes for a wait and 30 minutes idle for a preview, `taskEnded` when gone (as
    `conversationEnded`), including when a run finds one of its conversations evicted.
11. **Waits** (R2.4, R2.6.3; P10, P12). The runner issues its own ids for every wait and never passes an inner id to
    the caller (review M5). `ask` returns `questionPending` with labelled choices and resumes at the next statement on
    the answer, never replaying earlier steps. `AgentQuestion` gains labels, `McpServlet` shows them as titled choices,
    and the `answer` tool takes a run's id without `c` and a free code (review B1). A hold of an inner call suspends the
    run and is passed to the caller under the runner's id; the person's confirmation resumes it. A task with
    `confirm="human"` stops before its first committing statement and asks the person once, as P10 sets out.
12. **Preview and commit** (R2.7; P11). `confirm="preview"` stops before the first committing statement and answers the
    pending changes and the open conversation; `endTask` commits (runs the rest) or discards (cancels the
    conversations). The engine gains a guard-filtered read of the pending changes (`observe` with `changes: true`): a
    new collector of every changed bean and of collection membership changes, not `FrameStack.ChangedOutside`, which
    stops at the first change (review M7).
13. **Saved tasks** (R3.1 to R3.3; P15, P16, P17, P18). An abstract admin document `StoredDefinition` (`persistent
    strategy="mapped"`, no table) holding what every stored definition shares, and `admin.Task` (`ADM_Task`) extending
    it (P15); F2 adds its own documents extending the same base. A `saved` namespace that cannot mask a system task, a `system` namespace for
    an administrator's override, sharing with one user, group, role or the whole customer, and a new role
    `admin.AgentAdministrator`. An agent saves a private task through the ordinary conversation tools on this document;
    sharing and writing a `system` override are actions with `human` policy, so a person confirms them (review M11).
14. **The four validation points** (R3.4; decision 12). On edit (`TaskBizlet`), in the build (export plus a Maven goal),
    at startup (a framework job that marks rows invalid and tells the owner and the administrators), and before a run
    (`taskInvalid`).

**3c Save as a task, SAIL conversion, surfaced tasks**

15. **The session log** (R5.1; P19). Every call through `DefaultAgentService.gate` is kept in node memory per
    principal key, bounded and expiring with the agent conversations, never persisted or logged. An `attach` keeps the
    file's name, type, size and hash, never the bytes; calls a run made are marked as the run's, so a draft does not
    repeat them beside the `runTask` that made them.
16. **`draftTask`** (R5.2; P19). A deterministic skeleton from the log (typed values to candidate inputs, lookups to
    `find`, repeated rows folded to `forEach`, the effect and confirmation derived, no literal bizIds) with a list of
    decisions for the agent and the person; the agent refines it and saves it as a stored task.
17. **The SAIL-to-task converter** (R5.4; P20). A static mapper in `skyve-sail`'s `org.skyve.sail.engine` package
    (where the package-private `DisplayText` and `Observations` are) that writes a task draft and a step-by-step report:
    converted, carried nothing (with the reason), or cannot cross (written as an `<unresolved>` element, which the
    schema accepts anywhere a statement goes and the validator refuses in every runnable task).
18. **Surfaced tasks and annotations** (R4.1.5, R4.3.6; P7). A file task with `surface="tool"` appears as a tool of its
    own (`<module>_<Name>`, typed input and output schemas); every tool carries MCP annotations (`readOnlyHint`,
    `destructiveHint`, `openWorldHint`).

### Out of scope

- The generic UI that lets a person run a task (F3): a document generated from the contract, drawn by the existing
  renderers (P21 b). Phase 3 fixes what it draws from: `describeTask`'s inputs with their Skyve shape.
- Processes, activities implemented by tasks and agents as actors (F2, F3). F2 adds a document per kind
  (`admin.Process`, ...) extending `admin.StoredDefinition`, with its own table, keys and permissions (P15).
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
- Restricting `{el:}` in other runtime content (communication templates and the like): done by `safe-el` (P23), not by
  phase 3; see [Findings outside the agent code](#findings-outside-the-agent-code).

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
| 98, 101 | Disabled actions are listed with `disabled: true`; `agent.requestsPerMinute` in `skyve.json`, a value below 1 fails startup |
| 95; FOR-MIKE-2c 11, 16 | The observation lists tabs (stream 2c-tabs, being built); `query` reads only a model on the user's menu, so `find`'s list form works only for such a model (review M12) |
| Mike's conventions | Fail loudly; no repeated getters; plain imperative code; no test seams in production code; no Spotless; never bump `WEB_RESOURCE_FILE_VERSION`; reuse the browser's checks (`AgentDiscovery.canOpen`, `ViewActionPrivileges`, `ActionAvailability`, `ViewGuard`), never copy them |

### Questions for Mike

Each has options and a recommendation. "Accept all recommendations" settles them all.

**P1. Split phase 3 into 3a, 3b and 3c.** **Answered by Mike on 11 December: (a).**

- (a) **Three sub-phases** as in the Summary, each with its own streams, phase gate and report. 3a carries the risk
  (the validator, the runner, the expression restriction); 3b's two halves (waits and saved tasks) touch different
  code and run in parallel; 3c needs both.
- (b) Two: 3a, and 3b with 3c folded in. Fewer gates, but 3c's draft builder needs the store and the validator to be
  settled, so its stream would wait half the sub-phase.
- (c) One phase: too much for one review, as phase 2 found.
- *Recommended: (a).*

**P2. Where a task file lives** (R1.3). **Answered by Mike on 11 December: (a).**

- (a) **`modules/<module>/tasks/<Name>.xml`**, overridden or added per customer under the customer's module folder.
  The location gives the module, so the plan's `module="cashbook"` attribute goes. A task spans documents, so no
  document owns it; the customer's module list and the module's roles apply; eviction by module prefix already works.
  `populateDocumentLocations` must reserve the `tasks` folder name before it treats a folder as a document.
- (b) Beside a document's actions: pins a multi-document task to one document and shares the action namespace.
- (c) Inside `module.xml`: a customer overrides that file whole, so it could not add or replace one task.
- *Recommended: (a).*

**P3. One statement namespace for behaviours and tasks, or two** (R1.4.3). **Answered by Mike on 11 December: (b).**
`task.xsd` defines its own `if`, `set` and `forEach` in the task namespace and does not import `behaviour.xsd`; the
two share meaning and code through `StatementHost`, not JAXB classes; each schema admits only its own statements, so
`<open>`, `<find>` and `<ask>` cannot appear in an action file and `invoke`/`invokeStatic` cannot appear in a task;
the released `behaviour.xsd` changes on this line only by `forEach` (P4).

- (a) Shared classes: one `if`, `set` and `forEach`, whose child lists accept both behaviour and task statements.
  Literal "integration" (direction 6), but `IfStatement`'s JAXB annotations would name task classes, coupling the
  released `behaviour.xsd` (on master, Skyve 10) to classes that exist only on this line, and the schema would let
  `<open>` into an action file.
- (b) **The task namespace has its own thin `if`, `set` and `forEach`** (about 60 lines each), sharing semantics and
  one evaluation helper through a `StatementHost` interface: a behaviour's host assigns the bean (`BeanHost`), a
  task's host calls the engine through the view guard (decision 16). `StatementMetaData.execute(Bean)` stays, so
  existing actions and Skyve Flows are unchanged. Each schema gives exact feedback for its host.
- *Recommended: (b).* It shares the meaning and the code paths, not the JAXB classes.

**P4. Behaviour `forEach`: its meaning, and which line it ships on** (R1.4.2). **Answered by Mike on 11 December: the meaning above, and (a).**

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

**P5. The expression language of a task** (R2.2, R3 risks, [Current state observed](#current-state-observed)). **Answered by Mike on 11 December: (a).**

Skyve's `{el:}` is Jakarta EL, which calls methods on any object and static methods of `java.lang` classes:
`{el:Runtime.getRuntime()...}` runs. In a file that is deployed code; in a saved task it would let any user with an
agent role run code on the server.

- (a) **One restricted language for every task, in either store.** `{el:...}` sees the task's inputs and variables by
  name, `bean` as a map of the fields the current view shows (decision 15: an agent cannot read a hidden field; dotted
  bindings walk through it), and the fixed Skyve functions (`newDateOnly`, `newDecimal2`, ...). Method calls, static
  classes, constructors, imports, assignment, `;`, lambdas and `user`/`stash` are refused at validation and at run (the
  exact list, with the `Decimal` types' constructors as its one exception, is in [Expressions](#expressions)). `{USER}`,
  `{USERID}`, `{CONTACTID}`, `{DATAGROUPID}`, `{DATE}` and the other built-ins, `{i18n:}` and `{role:}` are allowed;
  `{binding}` and `{bean:binding}` are the runner's guarded read of the view (never Skyve's
  `BindingExpressionEvaluator`, which reads the bean directly, past the guard and `secret`); `{stash:}`, `{disp:}`,
  `{desc:}` and `{rtel:}` are refused. A task reaches Java through an action or a Java implementation, where permissions
  apply (as the programme already says of `invoke`). One validator works on both stores, and promoting a saved task to a
  file changes nothing.
- How (review M1, delta M2 and M3, aligned with P23): the task mode is skyve-core's restricted
  data mode (P23, built on `cockpit` by stream `safe-el` before 3a, commit 42e5bbf089 at the time of writing) with the
  task rules added on top; it is one expression engine, not a second. The data mode's public API cannot carry the rules
  as it stands: `DataELResolver` is package-private with a fixed call policy, the data context is a private nested
  class, and the processors are hard-wired with `BINDING_RESOLVER`, `bean`, `user` and `stash`. So S2 adds the seam in
  skyve-core: a rules parameter (or a task variant) of the data context and resolver, a task processor factory beside
  `newSkyveEvaluationProcessor`, and a public skyve-core entry point that skyve-web's `TaskExpressions` and skyve-core's
  `TaskValidator` both call. The data mode's behaviour stays unchanged, pinned by `safe-el`'s own tests. The rules in
  which the task mode differs from the data mode are listed once, in [Expressions](#expressions). Validation uses the
  same restricted context with typed placeholders, so it does evaluate, but only inside the restriction, which makes it
  safe; it **never** uses the full-EL `ExpressionEvaluator.validate`, which evaluates the expression with the full
  language (`ELExpressionEvaluator.java:309-310`): a stored task validated that way would run the attacker's code at
  save. A value an expression produced is never used as the message text of `Binder.formatMessage`, whose full EL would
  evaluate it. Expressly evaluates `;` and a lambda call inside the syntax tree, where no resolver sees them, so the
  task rules refuse `->` and `;` outside quoted string literals by a lexical check before parsing (delta M3). If a rule
  truly cannot be enforced, the stream reports it to Mike; there is no fall back to (c) for this.
- (b) Full EL in file tasks, restricted in saved tasks: two languages, and a task promoted from the database to a file
  or the reverse changes meaning.
- (c) A new prefix language (`{input:x}`, `{var:x}`, R1.4.4) beside EL: avoids the EL engine but needs its own
  parser and arithmetic, and still needs (a)'s rule for any `{el:}` left in a task.
- Behaviour action files keep full EL (they are deployed code). F1 brings Flows' behaviour editor, which stores
  behaviour XML in the database; F2 must apply this restriction to runtime behaviours before it ships.
- *Recommended: (a).* The plan's example keeps its form: `{el:receiptDate}` is the input.

**P6. Does `generateDomain` validate behaviour action files fully too?** (R1.2.3, R1.9) **Answered by Mike on 11 December: (b).**

Today a behaviour action is checked for shape only, and a file no view or privilege names is never loaded.

- (a) Tasks only.
- (b) **Tasks and behaviour actions, with one statement walker**: bindings, expressions and `forEach` sources, every
  action file of every module loaded. A downstream project with a broken action file starts failing its build, which
  is what "fail loudly" asks.
- *Recommended: (b).* Small once the walker exists.

**P7. How tasks reach an agent** (R4.1.5). **Answered by Mike on 11 December: (c).**

- (a) Each task as a tool of its own: typed schemas, one call, but the server is stateless (`listChanged` false,
  no channel to push a change), so a task saved during a session would not appear in a client's tool list; and the
  context cost grows with the catalogue.
- (b) Fixed `searchTasks`, `describeTask`, `runTask`: works for any number of tasks and for saved tasks at once; two
  or three calls, and `runTask`'s `inputs` is untyped until the agent has read `describeTask`.
- (c) **(b) in 3a, then a file task marked `surface="tool"` as a tool of its own in 3c**, named `<module>_<Name>`
  (the allowed characters to be checked against each MCP revision first). Saved tasks are never surfaced.
- *Recommended: (c).* A 3c stream measures the tool list's size in characters before and after, so the cost is
  known.

**P8. Which principal key a run's conversations use** (R2.3). **Answered by Mike on 11 December: (a).**

- (a) **The caller's own.** A previewed conversation is then one the caller can `observe`, `set` or `cancel` with
  the ordinary tools. The cap of 20 evicts the first-inserted conversation silently, not refuses
  (`AgentConversations.java:127-141`), so (review M6): `AgentConversations` gains `count(principalKey)`; a key has at
  most 2 runs holding conversations and 10 run conversations in all; a run that would pass 15 of the key's 20 is
  refused `taskLimit` before it starts; and a run that finds one of its conversations gone answers `taskEnded`. The
  docs say that a preview can end early if the caller opens many conversations while it waits.
- (b) A key per run: the per-key index entries of abandoned runs stay in memory for good.
- (c) One task key per principal: the caller cannot reach a preview.
- *Recommended: (a).*

**P9. Can a `read` token run a task?** (R4.3.5, R2.9 Q3) **Answered by Mike on 11 December: (a).**

- (a) **No: `runTask` is `write`.** `searchTasks` and `describeTask` are `read`, so a read token can see the catalogue.
  One rule, no privilege boundary inside a run.
- (b) A task whose derived effect is `reads` runs for a read token, the runner holding the write scope for it.
- *Recommended: (a) in phase 3;* (b) can follow with a `query`-only task form that never opens a conversation.

**P10. Confirmation: once per run, or once per hold?** (R4.3.4, R2.4; review B3, M2, M4) **Answered by Mike on 11 December: (a).**

This changes how decisions 69 and 78's holds are met inside a task, so it needs Mike's word.

- (a) **Once per run for actions, once per record for deletes.** A task with `confirm="human"` stops before its first
  committing statement and asks the person once, showing: the pending changes so far; the view confirm texts the run
  will meet; and each `human`-policy action the rest of the run may reach, with its count where the inputs fix it (a
  `forEach` over an input). The list comes from a scan that walks the statements and, for each `set`, `add`, `zoomIn`
  and `select`, the server handlers of the `agent` view's widget. On "yes" the runner runs on, passes `confirmed`
  only for a confirm text the person was shown, and confirms an inner `human`-action hold itself only when the hold's
  operations (by `<module>.<document>.<class>` and count, never by message text) are within what was shown. To read
  them, `AgentConfirmation` gains `operations` (a public addition in skyve-ext, with its test). A hold outside the
  list, or past the count, is passed to the person as a second question, never run unconfirmed. **A delete keeps
  decision 69's binding to its record**: each delete is confirmed by the person as it is met, with the record's
  title. The run's confirmation is bound to a digest of every open conversation of the run (its `c` and lock), so an
  edit made while it waits answers `confirmationExpired`.
- (b) Once per hold, actions and deletes alike: decision 69 and 78 unchanged, but a task with three `human` actions
  asks three times, mid-run, after earlier steps may have saved.
- (c) (a) with deletes in the scope too (the person approves deleting the records a `forEach` will reach, by
  document): one question, but it changes decision 69.
- Validator rules that go with it: `confirm="human"` is required when the steps can delete, reach a `human` action of
  a metadata action, or meet a view confirm text in a saved task. `generateDomain` checks metadata actions only: a Java
  action's policy is an instance method and the class may not compile yet (review M3); startup, the run-time check and
  `describeTask`'s `holds` check Java actions too.
- *Recommended: (a).*

**P11. Preview, commit, and decision 27** (R2.7). **Answered by Mike on 11 December: commit by resuming, and (a).**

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

**P12. What an `ask` can take as an answer** (R2.9 Q7). **Answered by Mike on 11 December: (a).**

- (a) **A choice among labelled options.** The existing form cannot carry them as it is (review B1): the `answer` tool
  needs `c` and takes only Skyve's `Button` codes (`AgentTools.java:587-599`), and the person's form lists codes with no
  labels (`McpServlet.java:905-910`). So 3b changes the contract: `AgentQuestion` gains `options` (`code`, `label`);
  `McpServlet` shows titled choices (`oneOf` with `const` and `title`, as the 2025-11-25 revision allows; checked
  against each revision the server serves); `answer` takes `c` only for a bizlet question and a free `code` for a run's
  question; `gate` routes an id in the run store to the runner; `AgentSchemaH2Test` and the SAIL endpoints follow. A
  `find` that finds 2 to 20 candidates asks with their descriptions as labels; none fails `noMatch` and more than 20
  fails `tooMany` (both inside `taskFailed`).
- (b) Typed and free-text answers as well: a larger change to the same classes.
- *Recommended: (a).*

**P13. How the audit names a task run** (R2.3, R2.9 Q8). **Answered by Mike on 11 December: (b).** `admin.Audit` gains
a text attribute `taskRun` (`ADM_Audit.taskRun`), set through the audit context beside `actionName` and `conversationId`
(`AbstractPersistence.setAuditContext`, decision 74): the outermost task's key and the run's id, so mining can group a
run's rows. `actedBy` is unchanged. The exact form of the value is fixed by S4 with the runner, within the length below.

How it reaches the rows (delta M1). The audit context is a field of one conversation's persistence, which the engine
sets by `ConversationEngine.audit(String)` at the start of each operation and `DefaultAgentService.end` clears after
every call. A `taskRun` set on the runner's own persistence is never read, and one set on a conversation's persistence
is overwritten by the next `audit(...)`. So the carrier is the principal: `AgentPrincipal` (skyve-ext) gains a nullable
`taskRun`; the runner passes a derived principal to every `AgentService.call`, `confirm` and `answer` of the run (the run
id comes from the run store, not the runner thread, so an `answer`-resumed request and a `commit` carry it too);
`DefaultAgentService` hands it to the engine, and `ConversationEngine.audit` passes it as the third argument of
`AbstractPersistence.setAuditContext(actionName, conversationId, taskRun)`. Every audit row a run writes carries it,
whatever conversation or request wrote it. The two-argument form is replaced, with its callers
(`ConversationEngine.java:2833`, `DefaultAgentService.java:615`, `AuditActionContextH2Test`,
`AgentConversationStoreH2Test`); `end` clears all three; the third parameter is part of the 3a seam, so that no two
streams edit the signature. Length: the column is 254 characters; the value is the run id first, then the outermost task's
key (a saved task's key can reach about 300), the key cut to fit, and the run id never truncated.

- (a) **A suffix on `actedBy`** for the run: `agent token Claude (3f9c1a2b) via task cashbook.UploadExpenseClaim`, or
  `via saved task 4c1e9a07` (the row's bizId prefix) for a saved task, cut to the column's 254 characters. No schema
  change. It is set on each request of the run (each resumed request authenticates a new `User`), through `UserImpl`,
  and restored in `finally`; a nested `call` names the outermost task.
- (b) A fourth `ADM_Audit` column for the task or a run id: one more upgrade note, and mining could group a run's rows.
- *Recommended: (a); Mike chose (b).* ((b) was to be taken only if phase 5 needed it.)

**P14. The runner's budget** (R2.8). **Answered by Mike on 11 December: (a).**

- (a) **`skyve.json` settings** under `agent.task`: `maxSteps` 500 (engine calls), `maxIterations` 200 (per task
  loop; a behaviour `forEach` keeps its own `max`, default 1,000, because it runs Bizlet-side with no engine call per
  element), `maxSeconds` 45, `maxDepth` 5 (nested `call`), `maxOpenConversations` 10 per key across runs (P8), and
  `stepsPerMinute` 3,000 per user, counted on the rate limit's `FixedWindowCounter`, because one counted `runTask`
  request can make 500 engine calls (review minor 22); a value below 1 fails startup, as decision 101 does. The
  defaults are checked against a real client's request timeout in 3a (facts to settle).
  *As built in 3a:* `maxSeconds` is 45, not 60, so that a run is answered before an MCP client's 60-second `tools/call`
  timeout. A seventh setting, `maxStatements` (10,000), bounds the statements one run executes, its callees and every
  `forEach` iteration included, so that a loop that makes no engine call still ends (FOR-MIKE-3a 6).
  `maxOpenConversations` is at most 20 (a token keeps at most 20 open) and is checked before each `new`, `open`,
  `add` and `zoomIn`; the per-key caps across runs are 3b's (P8).
- (b) Constants.
- *Recommended: (a).*

**P15. The stored document** (R3.1). **Answered by Mike on 11 December: (d), a mapped base with `admin.Task`.** He
first chose (a); weighing the trade-offs, (d) keeps one shared design while Skyve's per-document unique constraints and
permissions do what (a) would leave to `kind` checks in the Bizlet. (The first wording said "the database's
constraints"; that was wrong, because Skyve's unique constraints are checked by Skyve, by query and a transient
`ADM_Uniqueness` row, and the generator emits none. Per-kind tables still give per-kind uniqueness, so the conclusion
stands.)

- (a) **One `admin.StoredDefinition` (`ADM_StoredDefinition`) with a `kind`** of `task`, `process` or `behaviour`;
  phase 3 writes `task` only and F2 reuses the table and its resolver for processes and behaviours (decision 37: as few
  tables as possible). A task row is edited in place with `version` bumped, the audit keeping its history. F2's own
  work, not ready in phase 3's shape (review minor 21): a row per version for processes (the unique key gains
  `version` then), and a home for a runtime process's role grants (decision 11).
- (b) `StoredTask` now, F2 decides again: F2 would merge or add tables.
- (c) Single-table inheritance: one table, three generated classes, no admin precedent.
- (d) **A mapped base**: an abstract `admin.StoredDefinition` with `<persistent strategy="mapped"/>` declaring the
  shared attributes once, and `admin.Task` (`ADM_Task`) extending it; F2 adds `admin.Process` and others the same way,
  each with its own table, unique key (a process's includes `version`), extra columns (role grants) and permissions
  in `admin.xml`, so no code checks a `kind`. The sharing, override and validation logic is a plain helper over the
  base, but Skyve resolves Bizlets, actions and views by document name, so each kind still carries its own `TaskBizlet`,
  `Share` and `Override` actions, views, menu and grants (see [`admin.StoredDefinition` and
  `admin.Task`](#stored-definition)). A mapped base cannot be queried across kinds, which nothing needs. The `test`
  module covers mapped inheritance (`MappedBase`, `AnyBase`, `MappedExtension*`); admin has used only the named-mapped
  form (`admin.User extends admin.UserProxy`), never the nameless one, so 3b checks it first (see
  [Facts to settle by running](#facts-to-settle-by-running)).
- *Recommended at first: (a).* Mike chose (d).

**P16. Sharing, and who may share how widely** (R3.3). **Answered by Mike on 11 December: one target per row, and (a).**

- Targets (recommended): one per row: a user, a group, a role or the whole customer. The task stays one definition,
  fixed once (copying, as `Snapshot` and `Tag` do, leaves forty copies to fix). Several targets per row would need a
  child table; add it only if people ask.
- Who: (a) **the owner shares with a user of their data group or a group they belong to; sharing with a role or the
  customer needs the new `admin.AgentAdministrator`**, because a shared task's description is text that other
  people's agents will read (record content is untrusted input); (b) anyone shares with anyone; (c) every share needs
  an administrator's approval.
- `AgentAdministrator` also writes `system` overrides, sees every stored task of the customer and is told of invalid
  ones. Security administrators keep their own role. Sharing and writing a `system` row are the actions `Share` and
  `Override` with `human` policy (decision 78), and `TaskBizlet` refuses a change of `sharing` or `namespace` by a plain
  save, so an administrator's agent cannot rewrite what every user's agent runs without a person (review M11).
- *Recommended: one target per row, and (a).*

**P17. An invalid administrator override** (R3.4, decision 12, Mike's fail-loudly rule). **Answered by Mike on 11
December: (a).**

- (a) **Mark it invalid, refuse the task (`taskInvalid` with the problems), never fall back to the file, and keep the
  server up.** The override was made on purpose, often to restrict the file task; running the file would run what the
  administrator replaced. The save-time check (`TaskBizlet`) is the guard; the startup job marks and tells; the build
  goal fails before a release ships.
- (b) Fail startup: Mike's rule to the letter, but one administrator row would take the site down, which decision 12
  rules out.
- (c) Fall back to the file with a warning: silent masking.
- *Recommended: (a).* The same applies to an invalid saved task: marked, listed, its owner told, every run refused.

**P18. What a saved task may not do that a file task may** (R3.2, R5.5, R2.9 Q4). **Answered by Mike on 11 December:
(a).**

A task has no rights of its own, so "trust is not inherited" (decision 43) means:

- no Java implementation (a row would choose which class runs);
- no literal bizId in `open`, `set`, `select` or `zoomIn`, and no UUID-shaped literal anywhere else (a shared task
  pins one customer's record into another user's run). This is a quality rule, not a security boundary: the guard
  refuses what the runner cannot see anyway, and a bizId can hide in a string;
- no `confirmed="true"`: a shared task would answer another user's "are you sure?". The person's run confirmation
  (P10) stands in for a confirm text instead, so a saved task that meets one must have `confirm="human"`. Without
  this, a saved task could never delete, because every delete has a confirm text (`ConversationEngine.java:3114-3119`)
  (review M4);
- no `surface="tool"`;
- a file task may not `call` a saved task. A saved task may `call` a file task, whose own `confirmed="true"` then
  answers a confirm text for the caller: that is file trust, by design (review M11). A `call` resolves its callee with
  the caller's visibility, never the author's.

- (a) **All five, enforced by the validator for rows.**
- (b) Only the Java class rule, relying on the guard for the rest.
- *Recommended: (a).*

**P19. The session log and the draft** (R5.1.5, R5.2.1). **Answered by Mike on 11 December: (a), (a), (a).**

- Where: (a) **node memory per principal key**, idle 30 minutes like the agent conversations, at most 500 entries,
  never persisted or logged, read only by the key that made it; (b) in the conversation's cache entry (lost at `ok`,
  before the user says "save that"); (c) the database.
- When: (a) **always**, in memory; (b) only after a `startSession` call (an agent that forgets loses the session).
- Who writes the draft: (a) **a deterministic skeleton from the server, refined by the agent, reviewed by the person**
  (decision 21: judgement stays with the agent); (b) the algorithm alone (over-specific tasks); (c) the agent from the
  raw log (free XML, leaked values).
- *Recommended: (a), (a), (a).*

**P20. The SAIL converter** (R5.4). **Answered by Mike on 11 December: (a).**

- (a) **In 3c: a static mapper in `skyve-sail`** (where `DisplayText` and the executor's menu and row logic are), with
  its report, and a test that its statements equal the calls the engine executor makes for every convertible step
  (the executor is the oracle). A Control Panel button can come later.
- (b) Later, after phase 3.
- *Recommended: (a).* It is how existing SAIL scripts become tasks, and it shares 3c's draft builder.

**P21. What F3's generic UI draws from** (R4.5). **Answered by Mike on 11 December: (b)**, with three conditions:
(1) phase 3 makes `describeTask` carry each input's Skyve shape (attribute type, domain values for a constant domain or
an enumeration and the domain type for a variant or dynamic one, for a reference the document and its display
binding, content or image, and a collection's element shape), from which F3 generates the document; (2) the
generated form submits through `TaskRunner`, never a path of its own, so a person's run is the same code as an
agent's; (3) F3 starts with the spike below (generating the document, giving it access through the task's roles,
reaching the `params` view). A developer-written parameters document for a file task can sit on top of (b) later.
(a) was recommended for its parity by construction and no unknowns in phase 3; it would rebuild Skyve's widgets in
Vue and give SmartClient and PrimeFaces users a foreign form, and (b) keeps parity through condition (2).

- (a) **`describeTask`'s answer**: labels, help, order, groups, defaults, required, options, the file and collection
  inputs. A schema-driven form in Vue, using the same endpoint as an agent, so "the same result as an agent" holds by
  construction.
- (b) A transient document generated from the contract, drawn by the existing renderers: nothing in this tree builds
  a document at run time, a generated document is in no role so access checks refuse it, and the `params` view
  scaffold looks unreachable (`ViewGenerator.generate` throws for it). A 1-2 day spike in F3 can test it.
- *Recommended: (a); Mike chose (b).* Phase 3 fixes the `describeTask` contract with that in mind.

**P22. The contract on an existing action** (R4.4, R1 Q8). **Answered by Mike on 11 December: (a).**

"The same contract can sit on an existing action, which makes a single-document job a task with no steps."

- (a) **A task file with two steps** (`open` or `new`, then `action`, and `save` if the action does not): no new
  element, validated like any task.
- (b) A `<run document action save/>` element as shorthand for the same steps.
- (c) A contract inside the behaviour action XML, or a Java method: Java actions get nothing, or a large contract on a
  method `generateDomain` would have to instantiate.
- *Recommended: (a).* (b) can be added as sugar if real tasks show the pattern often.

**P23. A restricted expression mode for all of Skyve, not just tasks.** **Answered by Mike on 11 December: (b).**

Expressions in metadata files are written by developers, who can write Java anyway; ordinary UI templating is not
injectable, because `BindUtil.formatMessage` resumes scanning after each substituted value (`BindUtil.java:166`), so
`{el:...}` typed into a field is shown, never evaluated. The exposure is template text stored as data and edited by
users of the application: `Communication` (`ContactManager`, `SecurityAdministrator`), the `Configuration` email
templates (`SecurityAdministrator`), `ReportTemplate` (`DevOps`; `<@format expression>` in `FormatDirective`), Flows'
stored behaviour, and saved tasks. Each runs the full EL the probe showed.

- (a) Build the restricted mode in skyve-core for tasks in 3a only; switch stored templates over later as their own
  work item.
- (b) **Build the restricted mode in skyve-core now, on `cockpit`, and switch every expression that comes from data
  or user entry to it**, as its own work item ahead of 3a. The mode refuses method calls on objects (`getClass()`
  included), static classes, constructors and assignment, except an allow-list (the `ELFunctions` functions, the
  imported `Decimal` types, and harmless methods on value types such as `String` and numbers); `bean`, `user` and
  `stash` stay, because templates use them. Metadata files keep today's full EL; the shipped modules call methods in
  six files (`{el:(bean.neverCount + 1).intValue()}`, `newGeometry(...)`). Existing customer templates that call
  methods stop working, so the work item ships with a scan and a release note.
- (c) Leave templates as they are.
- *Answer: (b).* 3a's task context is then that mode with the task rules added on top (no `user` or `stash`, `bean`
  as the fields the view shows, P5); 3a builds no expression mode of its own. `safe-el` also refuses `->` in the data
  mode, by the same lexical check outside quoted literals as the task rules (P5), because a self-applying lambda in a
  stored template is unbounded recursion on the server thread; a fix round on `safe-el` adds that check.

## Affected modules

| Module | What phase 3 changes |
|---|---|
| `skyve-core` | `task.xsd` model (`org.skyve.impl.metadata.repository.task`), `TaskImplementation` and `TaskContext` (`org.skyve.metadata.task`), the repository's task path, `StatementHost` and behaviour `forEach`, the seam in `impl/bind` on P23's restricted data mode (a rules parameter or task variant of `DataELResolver` and the data context, a task processor factory, a public entry point) and the task rules, `TaskValidator` and its hook in `LocalDesignRepository`/`DomainGenerator`, `XMLMetaData`, the third parameter of `AbstractPersistence.setAuditContext` (P13) |
| `skyve-ext` | `TaskRunner`, `TaskCatalogue` (`org.skyve.agent`), `EXT.getTaskRunner()`; `AgentPrincipal.taskRun` (P13); `AgentQuestion` gains `options` and `AgentConfirmation` gains `operations` (3b); the stored-task store (the document name a parameter) and the startup job; the `agent.task` settings |
| `skyve-web` | `DefaultTaskRunner` and its run store, `TaskExpressions` and `TaskValues` (the view's map and typed values only) in the agent package; `ConversationEngine.audit` and `DefaultAgentService` handing the principal's `taskRun` on (P13); the catalogue tools; `observe` with `changes`; `AgentConversations.count`; the `answer` tool's schema (3b); the session log and `draftTask`; surfaced tools and annotations; `McpServlet`: titled choices in the question form (3b) and annotations (3c) |
| `skyve-war` | Both schema copies; `admin.StoredDefinition` (abstract mapped base, listed in `admin.xml`) and `admin.Task` with its `TaskBizlet`, actions, views, roles and menu; `admin.Audit.taskRun` (the attribute, both edit views, `AuditDocumentConverter`, the five i18n bundles), `RDBMSAuditInterceptor` and the audit tests, SAIL parity's `AuditReader` and `AuditNormaliser` (P13); kitchen-sink fixture tasks; H2 tests; `skyve.json` |
| `skyve-sail` | The SAIL-to-task converter (3c) |
| `skyve-maven-plugin` | `validateStoredDefinitions`; `newTask` scaffold (optional) |
| docs | `docs/architecture-design.md` (a Tasks section), a developer guide page for task files, `docs/sail.md` (the converter), `docs/skyve-12-changes.md` (the `ADM_Audit` upgrade note, with `taskRun` folded in), this plan |

## Dependencies

- **Phase 2**, merged into `cockpit` at dbe2a428d5, and stream 2c-tabs (decision 102), which `cockpit` takes when it is
  gated. Phase 3 branches from `cockpit` after that merge, or merges `cockpit` in before 3a's gate.
- **The cockpit** (`Cockpit.notify`, `Persistence.addAfterCommit`), for 3b's notifications. `CockpitEligibility`'s
  membership query is package-private and specific to cockpit roles, so the share predicate is written anew on its
  pattern (review minor 16).
- **The restricted data mode (P23)**, stream `safe-el` on `cockpit`, merged before 3a starts; 3a's task mode is
  built on it. S2 starts from the merged tree, not from the brief: its decisions D4 (untyped validation) and D10 (calls on
  `Object.class` placeholders allowed) are exactly where the task rules differ, and `safe-el`'s commit also changes
  `CommunicationBizlet`, tag conditions and `ImportExportColumnBizlet`.
- **Nothing from F1.** F1 and phase 3 meet at `behaviour.xsd` (P4) and at the stored behaviour XML (P5's note for F2).

## Backward compatibility

- **Additive and off by default.** With no `<agentRoles>`, no task is listed or run, and the startup job is not
  scheduled.
- **One new table, `ADM_Task`, in every application** (admin is assembled into each; the mapped base
  `admin.StoredDefinition` has no table). `ddlSync` adds it; the upgrade note gives the DDL for sites without it. Enum
  columns are sized for every value planned, as `AgentToken.scope` had to be widened once.
- **One new role, `admin.AgentAdministrator`.** Additive.
- **One new column, `ADM_Audit.taskRun`** (P13, 254 characters). Every application gains it: "off by default" is true
  of behaviour, not of the schema step for a site with `ddlSync` off, where every audited save fails without the column
  and MySQL 5.7 rebuilds `ADM_Audit`. `ddlSync` adds it; the upgrade note gives the DDL by folding `taskRun` into the
  existing `ADM_Audit` item of `docs/skyve-12-changes.md` (a fourth column and a fourth `alter table`, one rebuild) if
  skyve12's note has not shipped, and as a second note if it has. Null for every row not written by a task run.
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
  namespace); nothing checks that the copies agree (R1.1.1). `sail.xsd` is merged by hand, and `main` emits it too, so
  regenerating for `task.xsd` overwrites it unless it is restored (review minor 2).
- **A `tasks` folder under a module would be ignored, not misread**: `populateDocumentLocations` looks only for
  `<dir>/<dir>.xml` in each sub-folder (`FileSystemRepository.java:264`, `:425-430`). Reserving the name is still
  right (review minor 4).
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
- **The SAIL engine executor confirms holds and answers questions** for the person, as a step's `confirm` says
  (`SailEngineExecutor.java:4222-4260`; with `confirming` false a hold returns `Declined.NOTHING_RAN`): right for a
  test, wrong for a task (R2.5, review minor 1).
- **A hold reaches an `AgentService` caller as `AgentConfirmation(id, message, title)` only**; which operations it
  holds, and how many runs, stay in `PolicyGate.Hold` and the cached `PendingConfirmation` (review B3).
- **The question form carries codes only**: `AgentQuestion` has no labels, the `answer` tool takes Skyve's `Button`
  codes and needs `c`, and the person's form is an enum of codes (review B1).
- **Every delete has a confirm text** (the view's, or a default), and is refused `confirmationRequired` without
  `confirmed` (`ConversationEngine.java:3044-3056`, `:3114-3119`) (review M4).
- **`ExpressionEvaluator.validate` evaluates `{el:}` expressions** to check their type
  (`ELExpressionEvaluator.java:309-310`) (review M1).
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
  files only). The derivation (review M10): `new` then `save` or `ok`, `creates`; `open` then `save` or `ok`,
  `updates`; `action`, at least `updates`, and `external` when its policy is `human`; `delete`, `deletes`; `call`, the
  callee's. `deletes` and `external` require `confirm="human"` (the programme's Security section), as P10 sets out.
  The example below is Apps-shaped (no `ExpenseClaim` is in this tree); with `confirm="preview"` it runs from 3b. Children in order: `documentation?`, `description`, `examples?`, `inputs?`, `outputs?`, `roles?`, then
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
| `find` | `binding`, `search`, `variable` (a lookup); or `document`/`query`, `variable` with `<where column op expression/>` children (a list); a `where`'s value is its `expression` or one `<value expression/>` or `<value>plain text</value>` child, and `in` takes one or more `<value>` children (the EL gate run's FOR-MIKE 8 (b)) | `find`, or `query` (only a model or query the user's menu offers, decisions 95 and FOR-MIKE-2c 16) | Exactly one row sets the variable to its bizId; none fails `noMatch`; 2 to 20 ask with the candidates' descriptions as labels (3b; in 3a, `ambiguous`); more fails `tooMany` (P12), each inside `taskFailed`. *As built:* the validator counts each `where`'s values (`null` and `notNull` none, `in` at least one, the others one; the attribute and `<value>` children not both) and types each value in the task mode against the column, refusing one the column cannot take at its position (`where[i].value[j]`); a plain-text value is a literal, never evaluated, and a list literal is refused as ever. The query tool keeps its limit of 100 `in` values at run time |
| `action` | `name`, `confirmed?` (files only) | `action` | |
| `if` | `condition`; `then`, `else` | none | |
| `forEach` | one of `input`, `variable`, `binding`; `var`; `max?` | none, or `rows` to snapshot a grid's bizIds | Over a collection input: an item per iteration; over a grid: its rows by bizId, snapshot first. *As built:* over a grid, `var` is the row's bizId and nothing is made current; the body zooms itself (`zoomIn row="{el:var}"`) |
| `ask` | `variable`, `title?`, `message`; `<option code label/>` children | none | Waits (3b) |
| `call` | `task`; `<with input expression/>` children; `variable?` per output by `<result output variable/>` | none | Same caller, new scope, depth `maxDepth` |
| `fail` | `message` (an expression) | none | New: ends the run with `taskFailed` and the message, running `onFailure`. Needed by the prototype's probes ("open the timesheet if it exists, else stop") |

Statements not taken: `navigateMenu`, `tabSelect`, `dataEnter` and every other SAIL step name (decision 44);
`invoke`, `invokeStatic`; a grid-cell or title read (R5 Q7: rows are found by `find` and read by `zoomIn` and `get`).

<a id="expressions"></a>
#### Expressions

- `{el:...}` is checked by the EL gate in its task mode, then evaluated in skyve-core's restricted data mode with the
  task rules (P5, P23). Identifiers are the task's inputs, its variables, `bean` and the gate's functions; `bean` is a
  map of the current frame's visible fields, by binding, typed as the wire types decode them (`AgentValues.decode`),
  and a decimal input or variable stays its Skyve `Decimal` type. Stock EL does not walk dots in a flat map, so each
  chain the gate reads as one binding, such as `bean.a.b` or `(bean).a.b`, is rewritten to `bean['a.b']`
  (`(bean)['a.b']`) from the gate's own reading before it runs; `(bean.a).b` reads the group first, as EL does, so it
  is refused unless the view shows `a` as a map. A refused form fails at validation with the
  expression's path, and at run with `taskExpression`. Names `bean`, `user` and `stash` are reserved for inputs and
  variables, as are the names of the conversion functions (those starting `new`); the gate's other functions
  (`count`, `today` and the rest) may share a name with an input or variable.
- **Where the task rules differ from the data mode** (the one list; P5 and facts item 1 refer to it):
  1. `bean` is a map of the view's visible fields, never the bean (the binding resolver would read the real bean past
     the guard, which decision 15 forbids), so the task processor does not add `BINDING_RESOLVER`.
  2. `user` and `stash` are not defined.
  3. Methods are those the gate's allow-list permits on the value's type (text, the `Decimal` methods, dates and
     times, and a list's size through the `size` function), never one an application allows on its beans through
     `AllowedMethods`, as a task has no beans. The second layer refuses at run time what can exhaust memory or time:
     text's `repeat`, `indent`, `formatted` and the regular-expression methods, a `replace` that would grow text past
     a million characters, a number's `pow`, a constructive spatial operation on more than 10,000 points, a decimal
     beyond 64 digits, and a whole number beyond the range of the `int`, `short`, `byte` or `char` parameter EL would
     narrow it to.
  4. No class name, import, static member or constructor, except the `Decimal` types' constructors and fields exactly
     as the data mode allows them (`Decimal2('1.5')`, `Decimal2.ZERO`). A bare class name (`{el:Integer}`) is refused.
  5. Lambdas, statements (`;`) and assignments are refused by the gate's parser, which reads the text as Expressly 6
     does, so `'a;b'` stays legal and the self-applying lambda `(f -> f(f))(f -> f(f))` is refused before it can
     recurse; the parser bounds the text's length, nesting and height, so no accepted expression can overflow the
     stack.
  6. Validation types each expression with the gate against the declared types of the inputs, variables and view
     fields, and never calls the full-EL `ExpressionEvaluator.validate`.
- `{binding}` and `{bean:binding}` read the current view's field, as `bean` does: the runner's guarded read of the
  last observation, never Skyve's `BindingExpressionEvaluator`.
- Decimals stay Skyve `Decimal` types and are computed by their methods (`add`, `subtract`, `multiply`, `divide`,
  `compareTo`, `lessThan` and the rest), each at its own scale. EL's arithmetic and comparison operators on a decimal,
  decimal literals (which EL reads as binary doubles) and the division of whole numbers are refused by the gate, which
  names the method or function that gives the right answer (`Decimal2('0.5')`, `newDecimal2FromString`).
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
	/**
	 * One engine call as the caller, through the view guard: a conversation or read tool of AgentToolNames and its
	 * arguments. runTask, endTask, draftTask, answer and the catalogue tools are refused, so a Java task cannot re-enter
	 * the runner or answer for a person.
	 */
	@Nonnull Map<String, Object> call(@Nonnull String tool, @Nonnull Map<String, Object> arguments);
	@Nonnull User getUser();
}
/** A refusal of one step: the engine's code, message and detail. Unchecked. */
public class TaskStepException extends DomainException { ... }
// A Java task runs to its end in one exchange. Any hold or bizlet question inside it fails taskFailed: no scan can
// show the person what a Java task will reach, so the runner never confirms one (review minor 11).

// skyve-core, org.skyve.impl.metadata.repository.task
public final class TaskValidator {
	public static @Nonnull List<TaskProblem> validate(@Nonnull Customer customer, @Nonnull Module module,
														@Nonnull TaskMetaData task, @Nonnull TaskStore store);
}
public record TaskProblem(@Nonnull String path, @Nonnull String code, @Nonnull String message) {}
public enum TaskStore { file, saved, system }   // the rules of P18 follow the store

/** What a task's steps can reach: the derived effect, the view confirm texts, the holds (3a seam; S3 fills it). */
public record TaskScan(@Nonnull TaskEffect effect, @Nonnull List<String> confirms, @Nonnull List<TaskHold> holds) {}

// skyve-ext, org.skyve.agent
/** Finds tasks for a user: file tasks in 3a; 3b adds saved tasks and overrides behind the same interface. */
public interface TaskCatalogue {
	@Nonnull List<TaskEntry> search(@Nonnull User user, @Nullable String text, @Nullable String module, ...);
	@Nullable TaskEntry find(@Nonnull User user, @Nonnull String key);   // null for unknown or not the user's to see
}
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
runner, and its `confirm` and `answer` send ids the runner issued to the runner, so `McpServlet`'s retry paths, which
route by tool name, are unchanged (R2.3; review "claims checked"); only the question form changes (P12). The runner's
`AgentCaller` (`call`, `confirm`, `answer`) is in-process over `AgentService` with
`InProcessAgentEndpoint.inTransaction`'s pattern; it catches a `RuntimeException` from a call as a step failure and
restores the caller's persistence. It reads a hold's operations from `AgentConfirmation.operations` (P10), so it
needs nothing package-private beyond `AgentConversations.count` (P8).

#### The tools

| Tool | Scope | Input | Result |
|---|---|---|---|
| `searchTasks` | read | `text?` (2-100), `module?`, `effect?`, `start?`, `limit?` (1-50) | `{tasks: [{task, title, summary, store, effect, confirm}], start, limit, totalTasks, more}` |
| `describeTask` | read | `task` | `{task, title, description, examples, store, effect, confirm, inputs: <JSON Schema, each input with an `x-skyve` object: attribute type, domain type (and values for a constant domain or an enumeration only), reference document and display binding, content or image, collection element shape (P21)>, outputs: <JSON Schema>, confirms: [text], holds: [{kind, name}], invalid?: [problem]}` |
| `runTask` | write | `task`, `inputs` (object) | `{run, status: "done", outputs, saved: [{module, document, bizId}]}` or `{run, status: "previewed", pending, stoppedBefore: {step, statement}, c}` (3b); waits and failures as refusals |
| `endTask` | write | `run`, `commit` | as `runTask` (3b) |
| `draftTask` | write | `c?` | `{xml, decisions: [...], unresolved: [...]}` (3c) |

- **Task keys**: `module.Name` for a file task and its `system` override; `saved:<module>.<Name>@<owner bizId>` for a
  saved task, which a user's rename does not change and a dotted user name cannot confuse (review M8). The catalogue
  gives the key with the owner's name and the task's title for display. A key never searches across namespaces
  (decision 43).
- **Input schemas** are generated per customer and locale by one mapper (`AttributeSchemas`, R4.2.2): an object whose
  properties are in contract order, with `title` (label), `description` (help, and the domain's descriptions),
  `default`, and per wire type: `string` with `maxLength`; `integer` with its range; `number` for decimals (input also
  accepts a plain-decimal string, said in the description, not as a type array); `boolean`; dates and times as strings
  with their pattern in the description; `enum` for an enumeration and a constant domain (a variant or dynamic domain is
  checked when the step runs, so its `x-skyve` carries the domain type and no values, and F3 asks `observe` at run time
  or draws a plain text input); an association as a bizId string; content as `{fileName, contentType, base64}`; a
  collection as an array of such objects with `maxItems`. The mapper also emits the `x-skyve` object per input (P21 b).
  `AgentSchemas`, the closed list the tests use, learns `title`, `default`, `minItems` and `x-skyve` (with an object
  check on its members), so the mapper's test passes it. A surfaced 3c tool's `inputSchema` strips `x-skyve`: it is for
  F3, not for a client's validator, and it would count against P7's tool-list size measurement. Whether a client that
  compiles `tools/list` schemas strictly accepts it is a fact to settle (item 10).
- **New refusal codes**: `taskInvalid` (with `detail.problems`), `taskFailed` (with `detail.step`, `detail.statement`
  and the inner code and message: the engine's, or the runner's own `noMatch`, `tooMany`, `ambiguous`), `taskExpression`,
  `taskLimit`, `taskEnded`. An unknown task, or one the caller may not see, answers `notFound` as everything else does.
  A refusal of a step stays inside `taskFailed`'s detail, never as the top code, so an agent tells "the task failed"
  from "the call was refused". The run's own waits in 3b are top-level `questionPending` and
  `humanConfirmationRequired`, with the runner's ids, never an inner call's (review M5).
- `AgentTools.INSTRUCTIONS` gains a paragraph: look for a task before driving views; `describeTask` before
  `runTask`.
- `describeSystem` gains `tasks`: at most 20 `{task, summary}` the user can run, file tasks first.

#### `observe` with changes (3b)

`observe {c, changes: true}` adds `changes: [{document, bizId, created, values: [{binding, from, to}], added: [bizId],
removed: [bizId]}]` for every changed bean of the conversation's graph, values encoded by `AgentValues.encode`,
filtered by the view guard; a hidden or `secret` change, or a changed bean no frame shows, is counted
(`hiddenChanges`), never listed. A new collector (review M7): `ChangedOutside` stops at the first change, and
`originalValues()` holds only properties set through generated setters, so collection membership is diffed against
the loaded snapshot and `created` comes from `isPersisted()`. Medium, not small.

<a id="stored-definition"></a>
#### `admin.StoredDefinition` and `admin.Task` (3b)

`admin.StoredDefinition` is abstract (`<abstract>true</abstract>`, so that the generator makes the class abstract) with
`<persistent strategy="mapped"/>`: no table, the attributes below except `effect`. It is listed in `admin.xml` with
`<document ref="StoredDefinition"/>`, as the `test` module lists its mapped bases. `admin.Task` extends it, adds
`effect`, and is the only persistent document, `ADM_Task` (P15).

What is shared and what is not (delta M4). Skyve finds a Bizlet, a server-side action and a view by the document's own
name and never walks `extends` (`FileSystemRepository.java:1096-1115` and `:1332-1357`; `DocumentImpl.getBizlet`; the
`test` module's `MappedBaseBizlet` is never called for an extension), and privileges and menu items are named per
document. So the shared code is a plain helper or abstract class over the generated abstract `admin.StoredDefinition`
class (for example a static `StoredDefinitions` helper and an abstract base for the actions); `TaskBizlet`, the `Share`
and `Override` actions (classes under `admin/Task/actions`), the views, the menu and the grants exist once per kind, and
F2's `Process` repeats them. A Bizlet on the base would be dead code. Every unique constraint stays on `Task`, never on
the base, which has no entity to query (`AbstractHibernatePersistence.java:2559-2570`); F2's documents keep the same
rule. An inherited attribute is found by `getPolymorphicAttribute` or `getAllAttributes`, not `getAttribute`
(`ModelImpl.java:101-135`), so `TaskValidator` and the input-schema mapper use one of those (red test: a task input on
an attribute inherited by `test.MappedExtension*`).

| Attribute | Type | Note |
|---|---|---|
| `namespace` | enum `saved`, `system` | `system` only by `AgentAdministrator` |
| `module`, `name` | text 128, text 100 | `name` equals the XML's |
| `xml` | memo, not indexed, sensitivity `none` | the definition, the same text a file holds; the backup must not redact it, and the Maven goal refuses a redacted export |
| `version` | integer | bumped on each change of `xml` |
| `description` | text 500 | derived on save, for the catalogue |
| `effect` (`Task` only) | enum | derived on save, for the catalogue |
| `enabled` | boolean | |
| `sharing`, `sharedWith` | enum `private`, `user`, `group`, `role`, `customer`; text 100 | P16 |
| `state`, `errors`, `validatedTime`, `errorsDigest` | enum `valid`, `invalid`; memo; timestamp; text 64 | not audited; written by SQL by the startup job, per table: the table name comes from each document's `Persistent.getPersistentIdentifier()` |
| `overridesDigest`, `fileChangedTime` | text 64; timestamp | `system` rows: SHA-256 of the file task it was made from |

Owner: `bizUserId`. `AgentUser` gets create, read and update of its own rows (`CRUDU`) and the `Share` action;
`AgentAdministrator` customer scope; both are granted on `admin.Task`. The catalogue and runner read through a
`StoredDefinitionStore` (skyve-ext), which reads beans by the generated abstract class and queries by document name (a
parameter of every method, because a mapped base cannot be queried), so that F2 reuses it for its own documents, with
customer scope and one visibility predicate (R3.3), never the document's scope alone. `admin.Task` is unique on
`namespace`, `module`, `name`, owner. A user-scope unique constraint appends `bizUserId`, so two administrators could
each own a `system` row of one name: `TaskBizlet` checks `system` rows per customer, whoever owns them (review minor
17). The startup job's status update is one statement per kind's table, conditional (`where errorsDigest <> ?`), and
notifies only for rows it changed, so two nodes with the scheduler on do not both notify (review minor 18).

### 3a: the language and file tasks

- **Model and repository** (R1.3, R1.6). JAXB classes, `XMLMetaData` (contexts, unmarshal from file and string,
  marshal, `main`'s namespace branch, `JAXBFixingVisitor` cases), both schema copies plus a test that they are
  identical, the repository path, dev reload and eviction. Regenerating the schemas overwrites the hand-merged
  `sail.xsd`, which is restored before commit. A test fails when a fixture task is not seen, so a stale
  `target/classes` cannot pass for the wrong reason (R1.7).
- **`StatementHost` and `forEach`** (R1.4). Behaviour `forEach` with its fluent class and `convert` branch; a
  reflection test that every statement class is in all three element lists.
- **Expressions** (P5). On the restricted data mode `safe-el` delivers (P23), from the merged tree: first check its
  probe tests cover what the task rules rely on (facts to settle, 1). Then the seam in skyve-core and the task rules
  (the list in [Expressions](#expressions)), for run and for validation (the validation form types each input and
  variable and resolves `bean` against the document's attributes, evaluating against typed placeholders inside the
  restricted context); a red test for each refused form, in skyve-core or skyve-war (skyve-web has no EL implementation
  on its test classpath): the probe's three expressions, a constructor call (`Integer(1)`), a static field, `.stream()`,
  an assignment, a bare class name, any lambda, any `;` (with `'a;b'` staying legal and `(f -> f(f))(f -> f(f))` refused
  before parsing), `user`, `stash`. `0.1 + 0.2` on decimal inputs gives `0.3`. Return-type checks use attribute types
  from metadata, not the generated class, so a task added with a new document validates on the first generate (R1.5
  hazard).
- **The validator** (R1.5). Every problem, then one `MetaDataException` per customer with all of them, in
  `validateModuleForGenerateDomain` over `getTaskNames` for every module; behaviour action files through the same
  walker (P6). The scan (`TaskScan`: derived effect, confirm texts, holds, walking the `agent` view's widget handlers)
  is the validator's, and `describeTask` uses it. In `generateDomain` it reads the policy of metadata actions only;
  Java actions are read at startup, before a run and in `describeTask` (P10). One bad fixture per check, each asserting
  `generateDomain` fails, and one unreferenced bad file.
- **The runner** (R2.1, R2.3). The interpreter, scopes, the conversation stack following `c`, `forEach` snapshots,
  `find`, `call`, `onFailure`, `fail`, the budget, the codes, the `taskRun` (P13) carried on the principal of every call
  of the run. A run that meets a hold or a question in 3a fails `taskFailed` with the inner refusal in its detail and
  cancels its conversations; a task with `confirm` other than `none` answers `unsupported`. 3b makes both resumable.
- **The catalogue**: `TaskCatalogue` with its file-only implementation, the three tools, the schema mapper,
  `describeSystem`'s `tasks`, `INSTRUCTIONS`, the counts in `AgentSchemaH2Test` (6 and 26 after 3a), and the listing
  filter (roles, `canOpen` on the document of the first `new` or `open`).
- **Java tasks**: the interfaces, a kitchen-sink Java task, and the validator's class check.

### 3b: waits, preview and saved tasks

- **The run store and waits** (R2.6.3, R2.4; P8, P10, P11, P12): `TaskRuns` with a lock per run, the runner's own
  ids, `ask` with labelled options (`AgentQuestion.options`, the titled form in `McpServlet`, the `answer` tool's
  schema, routing in `gate`), inner holds passed on under the runner's ids and resumed, the task-level confirmation
  with its scope read from `AgentConfirmation.operations` and its digest of the run's conversations, deletes confirmed
  per record, preview, `endTask`, `observe` with `changes`, `AgentConversations.count` and the caps across runs,
  expiry, `taskEnded`.
- **Saved tasks** (R3; P15 to P18): the document, `TaskBizlet` (validate with the task validator, never
  `ExpressionEvaluator.validate`; derived columns; sharing and namespace changed only by the `human`-policy `Share` and
  `Override` actions), the roles and menu (admin's menu names `agent` for it), `TaskCatalogue`'s database half with its
  predicate, resolution (an enabled `system` row, then the customer's file, then the module's), the startup job beside
  `scheduleCockpitJob` (gated on `JOB_SCHEDULER` and customers with agent roles; SQL status updates per table; one
  notice per customer per changed digest, to the owner and the administrators by cockpit notification and a security log
  entry with email), the run-time check, the export download action and the Maven goal `validateStoredDefinitions` (an
  exported tree or a backup zip's CSV; a backup holds one CSV per kind (`ADM_Task`, later `ADM_Process`) and no `kind`
  column, so the goal finds them from metadata, the persistent identifiers of the base's derived documents, and F2 adds
  none by hand).

### 3c: save as a task, SAIL conversion, surfaced tasks

- **The session log** (R5.1): `AgentSessionLog` fed from `gate`'s `finally`, entries as R5.1.4's table, bounds and
  expiry, read by the key that made it.
- **`draftTask`** (R5.2): the span (a conversation and those it opened), drops, the mapping to statements, value
  classification against the observed values, `find` for associations, list rows as `find` with `<where>`, `forEach`
  folding of same-shaped groups, effect and confirm, `{USERID}`-style replacement of the saver's own identity, never a
  literal bizId or a `personal` value as a constant; `decisions` and `unresolved`; a preview replay check where the
  task saves once at the end. The agent saves the refined XML as an `admin.Task` through the conversation tools.
- **The SAIL converter** (R5.4): the static mapper with R5.4.2's table in `org.skyve.sail.engine`, `DisplayText`
  reused there, the report, `<unresolved>` (accepted by the schema, refused by the validator in a runnable task), and
  the oracle test against the executor's calls on the kitchen-sink and converters scripts.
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
| 3a | S1 `3a-model` | The seam (below), then: `task.xsd`, JAXB model, `XMLMetaData`, the repository path, `StatementHost`, behaviour `forEach`; fixture task files | skyve-core `repository/task`, `repository/behaviour`, `metadata/behaviour`, `metadata/task`, `XMLMetaData`; `ProvidedRepository`, `OnDemandRepository`, `MutableRepository`, `FileSystemRepository`, `MutableCachedRepository`, the delegating, no-op and dynamic repositories; both schema copies; kitchen-sink `tasks/` |
| 3a | S2 `3a-expressions` | The seam in skyve-core on `safe-el`'s data mode (a rules parameter or task variant of `DataELResolver` and the data context in `ELExpressionEvaluator`, a task processor factory beside `newSkyveEvaluationProcessor`, a public entry point), then the task rules (run and validation) and the lexical check; their red tests, in skyve-core or skyve-war | skyve-core: the `impl/bind` files it must change (`DataELResolver`, `ELExpressionEvaluator`, the public entry class) and its new task classes; skyve-web `TaskExpressions`, `TaskValues` (they only build the view's map and the typed values) |
| 3a | S3 `3a-validator` | `TaskValidator` and `TaskScan`, the `generateDomain` hook, behaviour action validation, bad fixtures | skyve-core `TaskValidator`, `TaskScan`, `LocalDesignRepository`, `DomainGenerator`; skyve-war bad-fixture test resources |
| 3a | S4 `3a-runner` | `TaskRunner`, `TaskCatalogue` (file half), `DefaultTaskRunner` (straight-through), the three tools, the schema mapper, `describeSystem`'s `tasks`, Java tasks, the audit's `taskRun` (P13), H2 and MCP tests, the claim task | skyve-core `AbstractPersistence`'s audit context (the third parameter, in the seam); skyve-war `admin.Audit` (attribute, both edit views, the five i18n bundles), `AuditDocumentConverter`, `RDBMSAuditInterceptor`, the audit tests (`AuditActedByH2Test`, `AuditActionContextH2Test`, `AgentConversationAgentFixtureH2Test`, `AgentConversationStoreH2Test`) and SAIL parity's `AuditReader` and `AuditNormaliser`; skyve-ext `org.skyve.agent` and `AgentPrincipal`; skyve-web agent package (new files, `gate`, `AgentTools`, `AgentToolNames`, `AgentDiscovery`'s `tasks`, `DefaultAgentService`'s hand-over and `end`, and `ConversationEngine.audit(String)` with its call sites); `docs/skyve-12-changes.md`'s `ADM_Audit` note |
| 3b | S5 `3b-runs` | The run store, waits, the labelled question form, the task-level confirmation, preview, `endTask`, `observe` with `changes`, the conversation caps | skyve-web agent package: runner and run store, `ConversationEngine` (`changes` only; S4 owns `audit(String)`), `AgentConversations`, `DefaultAgentService` (`confirm`/`answer` routing; S4 owns `end` and the hand-over of `taskRun`), `AgentTools` (`answer`, `endTask`), `McpServlet` (question form); skyve-ext `AgentQuestion`, `AgentConfirmation`; skyve-sail endpoints for the new question shape |
| 3b | S6 `3b-store` | `StoredDefinition` (abstract mapped base and its plain helper), `Task`, `TaskBizlet`, `Share` and `Override`, roles, menu, `TaskCatalogue`'s database half, resolver, startup job, notices, run-time check, export, Maven goal | skyve-war admin `StoredDefinition` and `Task`, and `admin.xml` (including `<document ref="StoredDefinition"/>`); skyve-ext store, catalogue implementation and job; `QuartzJobScheduler`; skyve-maven-plugin |
| 3c | S7 `3c-session` | Session log, `draftTask`, the shared draft builder | skyve-web agent package (log, draft); the builder package |
| 3c | S8 `3c-sail` | The converter, its report, the oracle test | skyve-sail `org.skyve.sail.engine` (new files); skyve-war converter tests |
| 3c | S9 `3c-surface` | Surfaced tasks, annotations, the tool-size measurement | `AgentTool`, `McpServlet.toolsList`, `DefaultAgentService.tools`, the per-principal lookup in `AgentTools` |

**The seams** (review M9):

- **3a**, committed by S1 before the others start: the JAXB model and a statement visitor interface; the
  `getTaskNames`/`getTask` repository signatures (S1 implements them in the file repositories, S3 calls them from
  `LocalDesignRepository`); S2's public skyve-core expression interface (evaluate and `typeOf` over the task context),
  which skyve-core's `TaskValidator` (S3) and skyve-web's `TaskExpressions` both code against, with a stub;
  `TaskValidator` and `TaskScan` with stubs (S4's `describeTask` calls the scan); `TaskRunner`, `TaskCatalogue` and the
  Java contracts; the third parameter of `AbstractPersistence.setAuditContext` and `AgentPrincipal.taskRun` (P13), so
  S1/S3 and S4 do not both edit the signature.
- **3b**, committed first: `TaskCatalogue`'s database half as an interface S6 implements; the run store's interface;
  the new `AgentQuestion` and `AgentConfirmation` shapes.
- **3c**, committed by the orchestrator first: the session log's listener hook in `gate`, `draftTask` registered in
  `AgentTools` and `AgentToolNames`, and the per-principal tool lookup in `gate`, so that S7 and S9 never edit the
  same method; the draft builder's interface (log entries in, draft model out), which S8 feeds from SAIL steps.

### Order

1. **3a**: the seam first (part of a day); then S1, S2, S3 and S4 together. Phase gate; report; stop for Mike.
2. **3b**: the seam; S5 and S6 together. Phase gate; report; stop.
3. **3c**: the seam; S7, S8 and S9 together. Phase gate; report; stop.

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

*Evidence for each item: "3a AI validation results" below and `checklist-evidence.md` in the phase gate's folder.*

- [x] A kitchen-sink task file that names a missing document, a missing binding, a missing action, an unknown role, an
      undeclared input or variable, a refused expression form, an understated effect, both or neither of `steps` and
      `java`, or a `call` cycle fails `generateDomain` with every problem listed; so does an unreferenced one.
      *`TaskValidationTreeH2Test`, one fixture per problem, through `DomainGenerator.validate`.*
- [x] A behaviour action file with a missing binding or a broken expression fails `generateDomain` (P6 b).
- [x] Each refused expression form (the probe's three expressions, a constructor, a static field, `.stream()`, an
      assignment, a bare class name, any lambda, any `;` outside a string literal, `user`, `stash`) is refused at
      validation and at run with `taskExpression`; each refusal shown red, `'a;b'` still legal, and the self-applying
      lambda refused before parsing. *The stored task's save, which this item also named, is 3b's: see 3b's list.*
- [x] A customer's task file overrides the module's for that customer only.
- [x] Behaviour `forEach` over a collection sets each element, and `max` fails loudly.
- [x] A claim task with `confirm="none"` runs through `runTask` on `kitchensink.AgentFixture`: 22.00 at 10 percent
      gives 20.00 and 2.00, its `tax` output is 2.00, the record is saved and `Approve` runs. Its audit rows equal those
      of the same steps made by hand through the tools, apart from `taskRun`, which names the task and the run.
      *`AgentTaskRunnerH2Test.theClaimTasksAuditIsThatOfTheSameStepsByHandApartFromItsRun`, and on a deployed server.*
- [x] A task with `confirm="preview"` or `"human"` answers `unsupported` in 3a; a hold or question met inside a run
      fails `taskFailed` with no confirmation or question attached, and no transport asks a person.
- [x] Every statement runs in a kitchen-sink task: `new`, `open`, `zoomIn`, `zoomOut`, `add`, `remove`, `select`,
      `set` (field, inline cell, content), `get`, both forms of `find`, `action`, `save`, `ok`, `cancel`, `delete` (held
      in 3a), `if`, `forEach` over an input and over a grid, `call`, `fail`, `onFailure`. *`fail` and `onFailure` run
      in tasks the tests build; the shipped fixtures hold every other statement.*
- [x] A step the caller may not take is refused inside the run, with no later step run, and `onFailure` cancels: a
      hidden field, a disabled one, an action not offered, a lookup value not offered, a document the caller cannot
      create. *As built (D-C): a field a condition hides is refused `invisible` at run; a binding on no widget of the
      agent view is a validation problem, so `notOnView` reaches a run only from a Java task.*
- [x] Each budget limit answers `taskLimit`, `stepsPerMinute` included. *`maxStatements` too; `maxSeconds` is shown
      with a deadline already past, as the harness has no fixed waits.*
- [x] `searchTasks` lists only tasks whose role the caller holds and whose first document they can open; `describeTask`
      of any other answers `notFound`. A `read` token lists `searchTasks` and `describeTask` and is refused `runTask`
      (`notFound`, as the tool is outside its scope).
- [x] A Java task runs through `TaskContext.call` with the guard applied.
- [x] Over MCP, Claude Code headless with only the tools runs the claim task in at most three tool calls (`searchTasks`
      or `describeSystem`, `describeTask`, `runTask`). *One run, from a plain-words prompt: the claim was done at the
      third call; the model then read it back with two more of its own.*
- [x] A task with a `find` that matches nothing, or several, fails `taskFailed` with `noMatch` or `ambiguous` inside.
- [x] The programme item "Task, process and ontology files that reference a missing document, binding or action fail
      `generateDomain`" is ticked for tasks, with the scope stated.

3b:

- [x] A stored task's save evaluates its expressions only inside the restricted context and never with the full-EL
      `ExpressionEvaluator.validate` (moved from 3a, which has no stored save).
- [x] An `ask` is answered by the agent through `answer` (the run's id, no `c`) and by a person through elicitation,
      who sees the options' labels; the run resumes at the next statement, and no earlier step runs twice (a save before
      the `ask` is saved once). An inner call's id never reaches the caller.
      *The person sees the labels as titled choices (`oneOf` with `const` and `title`, offered on protocol 2026-07-28);
      a person's decline fails the run with what it saved (FOR-MIKE-3b 2, 9).*
- [x] A `find` with several candidates asks with their descriptions; with none it fails `noMatch`.
- [x] A task with `confirm="human"` stops before its first committing statement, shows the pending changes, the confirm
      texts and the `human` actions it may meet (one reached only through a `set`'s handler included), and on "yes"
      runs them without asking again; a hold outside that list, or past its count, is asked again; each delete is asked
      with its record; an edit to one of the run's conversations while the question waits answers
      `confirmationExpired`; a client without elicitation is refused `humanConfirmationRequired` and nothing is
      committed.
      *As built (S5 D42): the person is shown every `human` action the run can reach, those reached through a handler
      or a callee without a count, so a hold outside the list cannot occur in a validated run; the scope check that
      would ask it again is tested and red, and a hold past its count is asked again in a run, red.*
- [x] A task with `confirm="preview"` answers its pending changes (including the tax split computed by the server, and
      a grid row added) and the conversation; `endTask` with `commit` saves what was previewed plus the caller's own
      edits made in between; without `commit` nothing is saved; after expiry, or once a conversation of the run is
      evicted, `taskEnded`. Over MCP this is four calls (`searchTasks`, `describeTask`, `runTask`, `endTask`).
      *`endTask` without `commit` also ends a run waiting on a person or an answer (FOR-MIKE-3b 1). Claude Code
      headless made the preview's claim in five calls (it read `describeSystem` first).*
- [x] A third run, or an eleventh run conversation, under one key is refused `taskLimit`.
- [x] A saved task cannot have a Java implementation, a literal bizId, `confirmed="true"`, or `surface`; each is
      refused at save with the problem. A saved task that deletes, with `confirm="human"`, runs and the person confirms
      the delete.
- [x] Sharing a task and writing a `system` override are held for a person when an agent does them.
- [x] A saved task with the same name as a system task does not mask it; an `AgentAdministrator`'s `system` override
      does, for that customer only; an invalid override refuses the task and never runs the file.
- [x] **A task that user A saved and shared runs for user B with B's permissions and no more** (the programme item):
      B without create on the document is refused at `new` with no row written; a field B cannot see is refused
      `notOnView`; A losing a role changes nothing for B. Each shown red.
      *As built (FOR-MIKE-3b 3): B is refused at the save (`security`) with no row written, the engine opening an
      unsaved record for anyone who can open the document; the field a condition hides is refused `invisible`. Each
      sub-point has its own failing test under its red.*
- [x] Sharing follows P16: an owner cannot share with a role or the customer without `AgentAdministrator`; a user
      outside the share does not see the task.
      *And (FOR-MIKE-3b 5, 7, 8): an administrator's agent sees saved tasks by the same predicate as anyone; an agent
      may not change a shared task's definition, re-enable it, or withdraw an override by a plain save; the share is
      what grants a shared task.*
- [x] A deployment that removes a field a saved task sets marks the row invalid at startup, tells the owner and the
      administrators once, and every run answers `taskInvalid` with the problem.
- [x] `validateStoredDefinitions` fails a build on an exported task that names a removed binding, and passes a valid
      export (the programme item "A site's exported runtime definitions are validated in the build, and a removed
      binding fails it", for tasks).

3c:

*Evidence for each item: "3c AI validation results" below and `checklist-evidence.md` in the phase gate's folder.*

- [x] After an agent makes a claim on `kitchensink.AgentFixture` by hand, `draftTask` gives a task with its fields as
      inputs, the category as an input found through `find`, `amountTax` as a candidate output, no bizId, and
      `confirm="preview"`; saved and run by another user, it makes the same claim.
- [x] A session that adds three grid lines of the same shape drafts a `forEach` over a collection input.
- [x] The prototype's three tasks (`UploadExpenseClaim`, `FillTimesheet`, `InvoiceUninvoicedTime`), where their
      documents exist in a fixture, are compared with the drafts of the sessions that made them; every difference is
      named.
- [x] The kitchen-sink and converters SAIL scripts convert with every step reported; the converted statements equal
      the engine executor's calls for every convertible step; a step that cannot cross is an `<unresolved>` element
      that the validator refuses in a runnable task.
- [x] A file task with `surface="tool"` is listed as `<module>_<Name>` with typed schemas and runs in one call; the tool
      list's size is reported before and after.
- [x] Every tool carries annotations; a real client's behaviour with them is recorded.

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

- **Templates stored as data evaluate `{el:}`** with the reach the probe showed: communications through
  `Binder.formatMessage` (`CommunicationUtil.java:171`, `:878`), the `Configuration` emails, and report templates'
  `<@format expression>`. Mike chose to switch them to a restricted mode on `cockpit` ahead of 3a (P23).
- **Flows' stored behaviour XML** (F1) runs full EL from a database row until F2 applies the restricted mode (P23).
- **`AgentService.call` does not check `canUseAgents`** (R2.3). In-process callers (the SAIL executor, the runner)
  build their own principal; F3 decides who may run a task without an agent role.
- **Found at 3a's phase gate, not caused by 3a** (12 December):
  - The PrimeFaces converters SAIL script once checked a data table's rows before its column filter had applied
    (`pf-converters-numbers` step 179, on a machine with a load average near 48). It passed when rerun. The filter
    step does not wait for the filter to apply. *Cause and fix in [plan_el_gate.md](plan_el_gate.md), "The
    PrimeFaces filter race", stream G5 of the EL gate run.*
  - `StateUtilConcurrencyTest` flaked twice under the same load.
  - The deployed server logs `BindUtil` "obtaining bean property contact ... deproxy" errors from Quartz workers
    during the SAIL suites (24 lines).

## Facts to settle by running

The research and the review read code only. Each of these is settled by the stream named, first, and the plan is
corrected if the answer differs.

1. **Expressly and the restricted context**: `safe-el`'s probe tests (P23) show the data mode refuses
   `Runtime.getRuntime()`, `Integer(1)`, `x.getClass()`, `[1].stream()` and `x = 1`. S2 first shows that `1; 2` and
   `(a -> a + 1)(2)` evaluate under a resolver rule alone (so the lexical check is needed), that a map-backed `bean`
   gives `bean.a.b` its dotted walk and `empty bean.lines` works, and what a self-applying lambda does without the check
   (`StackOverflowError` or `ELException`). Then it shows the task rules refuse each form in the list in
   [Expressions](#expressions). If a rule cannot be enforced, the stream reports it to Mike; P5 does not fall back to
   (c) for it.
2. **EL decimal arithmetic** (S2): `BigDecimal` operands keep their precision and scale (`0.1 + 0.2`).
3. **`generateDomain`'s cost** (S3): `DomainGenerator.validate` on the skyve-war customers before and after tasks
   and behaviour actions are validated; and that a task added with a new document validates on the first generate.
4. **A 500-step run in one request** (S4): how long it takes, and whether Claude Code and the two SDKs time out on a
   60-second `tools/call`. This sets P14's defaults.
5. **Titled choices and tool names in real clients** (S5, S9): whether the TypeScript SDK, Claude Code and the
   Inspector render a `oneOf`-titled elicitation enum, accept `<module>_<Name>` tool names, and auto-approve a tool
   marked `readOnlyHint`.
6. **Preview against handlers** (S5): a previewed run plus the caller's edits in between gives the same audit rows as
   the same steps made by hand.
7. **An XML memo through a backup** (S6): newlines and quotes survive `BackupJob`'s CSV and `RestoreJob`.
8. **Two nodes** (S6, by test, not a cluster): the startup job's conditional update notifies once.
9. **A mapped base in admin** (S6, first): admin's precedent is the named-mapped `admin.User extends admin.UserProxy`
   (`<persistent name="ADM_SecurityUser" strategy="mapped">`); the nameless mapped base is new to admin (only the `test`
   module has it). With `admin.Task` extending the abstract `admin.StoredDefinition`, check that: the generated
   `StoredDefinition` is abstract and `Task` compiles against it; `ADM_Task` has the base's columns once and no
   `ADM_StoredDefinition` table appears (`ddlSync` on a database that has none of it); the generated domain, the views,
   the default query and the list for `Task` show inherited columns; export, backup and restore work, including a
   restore of a backup taken before `ADM_Task` (a table absent from the old backup's `tables.txt` is left empty, not a
   failure); `getPolymorphicAttribute` or `getAllAttributes` resolves an inherited attribute in `TaskValidator` and the
   schema mapper; a unique constraint on `Task` that names an inherited field is checked, with none on the base;
   `generateDomain`'s validation behaves as for a plain document; and a customer with its own copy of `admin.xml` or
   `module.xsd` that does not list `StoredDefinition` or `Task` is handled.
10. **Clients and `x-skyve`** (S4 for the test helper, S9): whether MCP Inspector `--strict`, the official SDK clients and
    Claude Code accept an extension keyword in a `tools/list` input schema (3c's surfaced tasks, which strip it if a
    client needs that); `describeTask` carries it in result data only.
11. **The audit end to end** (S4): a two-conversation run whose second conversation saves, an `answer`-resumed request
    and a `commit` after a preview each write rows with the same `taskRun`, and a plain conversation call afterwards
    writes null; `ddlSync` adds `ADM_Audit.taskRun` on H2 and the production dialects; an archived audit line without
    the column reads back as null.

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

## 3a AI validation results

Sub-phase 3a ("The language and file tasks") was built on branch `agent-3` on 11 and 12 December 2026, from the 3a base
984fe919cf, in four streams: S1 the task model and repository path (with `StatementHost` and behaviour `forEach`), S2
the restricted task expressions, S3 the validator in `generateDomain`, S4 the runner, the catalogue and the three tools
(with the audit carrier, built as S4b). The final code is 6a02b35be9; the closing commit adds only these documents. The evidence is in
`~/skyve-sail-work/agent-3/gates/final-3a/` (outside the repository); the item-by-item table is `checklist-evidence.md`.

- **Reviews.** The phase gate ran the Opus correctness review (with probes) and the review-miner rubric, pr-review and
  code-slop reviews. Three fix rounds followed, each re-checked by Opus until it closed: round 1 (decisions D-A to D-G
  below, every stream), round 2 (a called task's `onFailure` acted on its caller's record; decimal typing placeholders
  had no scale), round 3 (Sonar on changed lines). Seven nits are left, each documented.
- **Full suite** on d13526d08a: 27,402 tests, no failure except two timing tests that a load average near 48 pushed past
  their limits (`hugeDecimalsAreRefusedPromptly` at 1.04 s of 1 s; `aGridIsPagedToItsEnd` past `maxSeconds` 45 once).
  Both were made robust to load (S4 D67) and pass. Two other flakes, in `StateUtilConcurrencyTest`, are in code 3a did
  not touch.
- **ECJ** 0 new problems against the base; **Sonar** no issue on changed lines except three INFO notes asking for
  `java.time` in the EL resolvers, which use Skyve's own date types.
- **Coverage**: 4,345 of 4,390 changed executable lines; the 45 uncovered are defensive branches and waits justified in
  the streams' decisions (S4 D22 and D55, S1 D41).
- **Reds on the final tree** (each refusal's check patched out, its test seen to fail; model, expressions and audit
  on aa28dac1b9, before the refactor-only round 3, the others on the final code): model 25/25, expressions 58/58,
  validator 82/82, runner 67/67 (and S4's two timing reds, R68 and R69), audit 7/7.
- **Browser SAIL** on a deployed server: kitchen sink PrimeFaces 8/8 and SmartClient 9/9, the kitchen-sink suite, the
  scenario and the admin suite green; the converters suite 11 of 12 members, the twelfth (`pf-converters-numbers` step
  179, a PrimeFaces filter checked before it had applied) passed when rerun. No task-file warning in the server log.
- **Real clients** (WildFly 41, H2, access control on, writes): 26 tools (2c's 23 plus the three task tools); MCP
  Inspector `--strict` 0 errors and the same 21 warnings as 2c; the TypeScript SDK 2.x ran MakeClaim (22.00 gives tax
  2.00, saved and approved, read back), JavaClaim, the refusals (`badRequest`, `typeMismatch` naming the input) and three
  `taskFailed` shapes; sdk 1.x listed, searched and ran NewAgentFixture; **Claude Code headless made a claim from a
  plain-words prompt in three calls** (`searchTasks`, `describeTask`, `runTask`), then read it back unprompted (5 calls
  in all). The task's audit rows and those of the same steps by hand differ only in `taskRun`. Every token was
  revoked and answered 401, and a scan found none in any evidence.

Facts settled by running:

1. **Expressly and the restricted context.** `1; 2` and `(a -> a + 1)(2)` evaluate under a resolver rule alone, so the
   lexical check is needed; the self-applying lambda overflows the stack. Stock EL does **not** walk dots in a flat map,
   so the task mode rewrites `bean.a.b` to `bean['a.b']`; `empty bean.lines` works. Every refused form is refused when
   typed and when run, each red.
2. **Decimals.** `BigDecimal` operands keep scale (`0.1 + 0.2` is `0.3`), but EL computes any other `Number` as a `Long`
   (`Decimal2` 0.5 + 0.5 is 0), so task decimals reach EL as `BigDecimal`. Decimal literals and `Double` results are
   refused; a binary fraction part way through an expression is caught by a scale check, with the gaps documented and
   pinned (FOR-MIKE-3a 7 (c): the parse-tree check is decided before 3b lets agents write tasks).
3. **`generateDomain`'s cost.** `DomainGenerator.validate` over the four skyve-war customers, three cold JVMs each with
   the task validation off and on, alternated, on the final tree under load: medians 2.07 s off and 2.56 s on (about
   half a second). A task added with a new document validates on the first generate.
4. **A 500-step run** takes 0.5 to 0.8 s over the TypeScript SDK and one call in Claude Code; no client came near its
   60-second `tools/call` timeout. `maxSeconds` is 45 by reasoning (answered before that timeout), not by a run that
   reached it.
10. **`x-skyve`.** In 3a it is only in `describeTask`'s answer data, and the Inspector `--strict`, both SDKs and Claude
    Code accept it. A client compiling the schema with a bare strict Ajv refuses the keyword; the tool description and
    the architecture document say to register it or compile non-strict (FOR-MIKE-3a 8 (a)). 3c's surfaced tasks put
    schemas in `tools/list`, where the question is asked again.
11. **The audit.** Every write of a task run's call carries `ADM_Audit.taskRun` (`<run id> <module>.<Task>`), a later
    plain call writes null, `ddlSync` adds the column on H2, and an archived line without it reads back null. The
    `answer`-resumed request and the commit after a preview are 3b's; the PostgreSQL, SQL Server and MySQL DDL is
    generated and checked as text, not run.

Decisions made at the phase gate (the orchestrator's, from Mike's earlier ones; listed for Mike to overrule):
- D-A: when a called task returns, the conversations it left open are cancelled, so the caller's record is current again;
  a called task, its `onFailure` included, never sees its caller's records.
- D-B: a `cancel` in `onFailure` with no record of the task's own open does nothing.
- D-C: a binding on no widget of the agent view is a validation problem (a field a condition hides stays a run refusal,
  `invisible`).
- D-D: a plain literal that converts is accepted; the validator and the runner share one reader (`TaskLiterals`).
- D-E: an unreadable task file makes that task, and any task that calls it, invalid; the module's other tasks still
  work.
- D-F: the agent log line names the task run.
- D-G: a binary fraction part way through an expression is refused by the scale check (FOR-MIKE-3a 7).

## 3b AI validation results

Sub-phase 3b ("Waits, preview and saved tasks") was built on branch `agent-3` on 15 and 16 December 2026, from the 3b
base fef7011053, through a seam commit (09b82c70a4: labelled options, a confirmation's operations, the runner's `end`,
`confirm` and `answer`, a task's owner, the stored catalogue's interface) and two streams: S5 the runs (run store,
`ask`, waits under the runner's ids, the person's confirmation of a run, preview and `endTask`, `observe` with
`changes`, the caps) and S6 the store (`admin.StoredDefinition` and `admin.Task`, sharing, overrides, the database half
of the catalogue, the startup check, export and the `validateStoredDefinitions` goal). The final code is 7cd7bf6da9;
the closing commit adds only these documents. The evidence is in `~/skyve-sail-work/agent-3/gates/final-3b/`
(outside the repository); the item-by-item table is `checklist-evidence.md`.

- **Reviews.** Each stream had one combined review (7 should-fixes each, all fixed). The phase gate's Opus correctness
  review, with probes, found four bugs the stream reviews missed: a client's retry of an elicitation that answered
  nothing ran the task again; an owner's agent could rewrite a task already shared with others; `Override` left the
  user owning the override, who could then delete it; Java actions' policies were checked only at run time, not at a
  save or at startup. Its first re-check found what the fixes opened (an agent moving a shared task to another module;
  an administrator's agent withdrawing an override by a plain save) and its second and third passed. The rubric, PR
  and code-slop reviews' items (a test seam, repeated getters, a stale Javadoc) were fixed or, for the Maven goal's
  repository seam, kept with its reason (S6 D45).
- **Full suite** on ab24b7c227 (the final code but for a refactor of one method and one test): 27,899 tests, no
  failure. An earlier gate run under load lost two `DocumentNumberConcurrencyH2Test` cases to a pool running out, as
  before. **ECJ** 0 new problems against the base; **Sonar** on 7cd7bf6da9 no issue on changed lines beyond one INFO
  note asking for `java.time` in `QuartzJobScheduler`.
- **Coverage**: 2,444 of 2,462 changed executable lines on ab24b7c227, and the one line the last round added a test
  for; the 17 left are defensive branches (SHA-256 always present, a byte-array stream, the startup check's per-row
  catch, a warning the test logging does not enable, paths a validated task cannot reach) named in the streams'
  decisions (S5 D39, D41; S6 D48).
- **Reds on the final tree** (each refusal's check patched out and its test seen to fail): S5's 66 of 66 and S6's 72 of 72 on
  ab24b7c227 (S6's 12 reds on the one file the last round changed also on 7cd7bf6da9), none failing to apply. Ten S5
  patches were re-aimed to code that had moved. One red, S5 R15, stayed green for its own test, which a validation rule
  added later keeps from reaching the guarded branch; the same patch fails two other tests, which are now its pin.
- **Browser SAIL** on a deployed server (21f8b94360): the admin suite 29 of 29 (PrimeFaces 13, SmartClient 12, set-ups
  4); the new Tasks list and edit view work in both, a valid task saves and a broken binding is refused on the view.
- **Real clients** (WildFly 41, H2, access control on, writes; 21f8b94360, then the changes after it on ab24b7c227):
  27 tools (3a's 26 plus `endTask`); MCP Inspector `--strict` 0 errors and 56 warnings (all "type is an array", most on
  the new `changes`). The TypeScript SDK 2.x answered an `ask` as the person (the claim saved before it saved once) and
  as the agent through `answer`; gave and refused a run's confirmation (`humanDeclined` naming the run, then `endTask`
  without `commit`); was refused `humanConfirmationRequired` without elicitation; committed a preview with its own edit
  in between and discarded another; met `taskLimit` at a third run; and retried an elicitation without an answer to get
  the same wait again. A task saved by user A through the agent, shared with B (the person confirming a question that
  names B), ran for B with B's permissions; A's agent re-saving, moving or re-enabling it was refused; an
  administrator's override masked the file task until the administrator withdrew it in the browser. sdk 1.x listed,
  searched, ran and answered. Claude Code headless made the preview's claim in five calls and committed it. Every
  token was revoked and answered 401, and a scan found none in any evidence.

Facts settled by running:

5. **Titled choices.** The TypeScript SDK 2.x and `mcpdo` (the Inspector package's shell client, `--era modern
   --elicit form`) receive and answer the `oneOf` of `const` and `title`. Claude Code `-p` declares elicitation and
   declines every form, so a task that asks fails there (FOR-MIKE-3b 9); the Inspector CLI declares no elicitation, so
   the question goes to the agent; its web UI's form code knows the titled shape (read, not run). Tool names
   `<module>_<Name>` and the auto-approval of `readOnlyHint` tools are 3c's.
6. **Preview against handlers.** A committed preview, with the caller's edit in between, writes the same audit rows in
   kind as the same steps by hand (`taskRun` set on the run's rows, null on the hand-made ones), on a deployed server.
7. **An XML memo through a backup.** Newlines and quotes in `ADM_Task.xml` survive `BackupJob` and `RestoreJob`; a
   backup taken before `ADM_Task` restores with the table left empty. No change to either job was needed.
8. **Two nodes.** The startup check's conditional update lets one node mark a row and notify once (tested with two
   checks over one database).
9. **The mapped base in admin.** `admin.StoredDefinition` is abstract, `ADM_Task` has its columns once and no
   `ADM_StoredDefinition` table appears; the views, query, list, export, backup and restore, the validator's and schema
   mapper's attribute lookups and the unique constraint all work; a customer's own `admin.xml` without `Task` gets file
   tasks and a warning (FOR-MIKE-3b 4). A customer's own copy of `module.xsd` was not tried.

The orchestrator carried on with the recommendation of each FOR-MIKE-3b item, for Mike to confirm or overrule
(`~/skyve-sail-work/agent-3/FOR-MIKE-3b.md`): 1 `endTask` without `commit` ends a run waiting on a person; 2 a person's
decline is not passed on, but every refusal text is true; 3 checklist item 10's wording corrected to what is built;
4 a customer `admin.xml` without `Task` gets file tasks and a warning; 5 an administrator's agent sees saved tasks by
the share predicate; 6 a saved task may not call a saved task; 7 an agent's plain save of a shared task's definition is
refused, naming `Share` (the engine holds no plain save); 8 the share grants a shared task to a user without the
`Task` privilege; 9 a decline from a client with no person is a decline; 10 a held action's question for the person
can name what it does (`agentConfirm`, filled only from described bindings), so `Share` names whom it shares with.

Not verified: the startup check marking a row invalid after a real redeployment (tested on H2; on the deployed server
it ran over an empty table), an eleventh run conversation from a real client (tested on H2), a customer's own copy of
`module.xsd`, the Inspector web UI rendering a form, and `ADM_Task`'s DDL on PostgreSQL, SQL Server and MySQL.

Follow-ups noted, not built: the share-with list is uncapped (S6 D1); the parse cache does not see a write past Skyve
that keeps `bizVersion` (S6 D25); an owner who cannot use the cockpit is not told their stored task became invalid
(S6 D34); refused saves are logged at ERROR by `AbstractHibernatePersistence` (older than 3b).

## 3c AI validation results

Sub-phase 3c ("Save as a task, SAIL conversion, surfaced tasks") was built on branch `agent-3` on 16 and 17 December
2026, from the 3c base 8a02e08ad9. It was built as:
- a follow-ups stream for decision 176: the share-with cap, telling an owner who cannot use the cockpit, the
  parse-cache key, and refusals logged below ERROR;
- a seam commit (e0314a4135);
- three streams:
  - S7, the session log and `draftTask`;
  - S8, the SAIL-to-task converter and its oracle;
  - S9, surfaced tasks and MCP annotations.

The final code is 06a15bd40f. The closing commit adds only these documents. The evidence is in
`~/skyve-sail-work/agent-3/gates/final-3c/`, outside the repository; the item-by-item table is `checklist-evidence.md`.

- **Reviews.** Each stream had one combined review, and its findings were fixed. The phase gate's reviews were these:
  - **The Opus correctness review, with probes.** It found four should-fixes the stream reviews missed:
    - a task run's own calls and `draftTask`'s own replays filled the session log and pushed out the session being
      drafted;
    - a surfaced `reads` task was marked read-only, although its `set` could run a view's server action;
    - the preview replay ran a view's server actions again, which could commit;
    - the SAIL oracle accepted `answerOf(n)` for a value found anywhere in call n's answer.
  - **The rubric, PR and code-slop reviews.** They found a stale release-note figure, repeated literals, `catch`
    blocks that turned a refusal into a skip, and similar items. These were fixed, or kept with the stream decision
    that gives their reason (S8 D19).
  - **The Opus re-checks.** They passed the follow-ups stream, S8 and S9 in one or two rounds.
- **S7's draft replay.** A real-client run then found that the replay of three folded rows reported false
  differences. S7 re-ran seven re-check rounds:
  - the replay now compares each record the session showed with its own replayed record;
  - it reports records the replay would save that the session never showed, and records the session wrote and kept
    that it would not save;
  - a write the session cancelled, removed or set back is not counted;
  - a row visited twice is one record (S7 D45 to D50).
- **Full suite** on 06a15bd40f: 28,115; two `DocumentNumberConcurrencyH2Test` cases lost to an H2 pool running out under load, as before, and passed alone tests, no failure. **ECJ** found 0 new problems against the base (915).
  **Sonar** found no issue on changed lines beyond one older INFO note asking for `java.time` in
  `AbstractHibernatePersistence`.
- **Coverage:** every changed executable line (3,510 of 3,510).
- **Reds on the final tree.** Each refusal's check was patched out and its test seen to fail:
  - follow-ups 39, S7 63, S8 42 and S9 40, all RED;
  - patches whose code had moved were re-aimed at it, and three S7 reds were retired, their lines
    rewritten and pinned by newer reds;
  - S7's later rounds added R67 to R86, each RED on its stream tree.
- **Browser SAIL** on a deployed server (569f1f2766): PrimeFaces kitchen sink 8 of 8, SmartClient kitchen sink 9 of 9,
  and the kitchen-sink suite, scenario, admin and converters suites all green.
  - Expected refusals now log one INFO line ("Refused with ..."), not an ERROR.
  - An override of the surfaced fixture task saves valid without `surface`.
  - The run also found that the admin Task view never showed Shared With: the Sharing combo did not rerender. That
    view was 3b's. It is fixed, and Shared With is cleared when Sharing changes.
- **Real clients** (WildFly 41, H2, access control on, writes). The run was on 569f1f2766, then on 6840b9c7e4 for the
  changes after it.
  - Tool counts: 6 for a read token, and 29 for a write token that can run the surfaced fixture (3b's 27, plus
    `draftTask` and `kitchensink_SurfacedClaim`). The only change to 3b's 27 tools is their annotations.
  - The write list is 117,039 characters, against 3b's 109,777.
  - MCP Inspector `--strict` gave 0 errors and 59 warnings.
  - The TypeScript SDK 2.x, sdk 1.x and `mcpdo` each listed the surfaced tool and ran it in one call.
  - A claim made by hand drafted a task with its fields as inputs, the category found through `find`, `amountTax` as
    a candidate output, no bizId and `confirm="preview"`. A's agent saved it as a private task. A person shared it
    with B, and it ran for B with B's permissions. A's later change to the shared row was refused, naming `Share`.
  - Three grid rows drafted a `forEach` over a collection input. The saved draft, run with three new items, added
    three rows. The replay of the folded rows reads "would save the same 9 values".
  - Claude Code headless called the surfaced tool in one call, and called `draftTask` unprompted to turn a hand-made
    claim into a task. In a second process, it removed the earlier call that the `takenBefore` decision named.
  - Shared With was chosen and shared in both browsers.
  - Every token was revoked and answered 401, and a scan found none in any evidence.

Facts settled by running:

5. **Tool names and annotations.** Claude Code 2.1.341 accepts `<module>_<Name>` tool names. It does not auto-approve
   `readOnlyHint` tools in `-p`'s default permission mode: every MCP tool needs `--allowedTools`, read-only or not.
   The release note says so.
10. **`x-skyve` in a surfaced tool's schema.** A surfaced tool's input and output schemas carry no `x-skyve`. Every
    client tried accepted them: the TypeScript SDK 2.x, sdk 1.x, the Inspector CLI `--strict`, `mcpdo` and Claude
    Code.

FOR-MIKE-3c. The orchestrator carried on with the recommendation of each item, for Mike to confirm or overrule
(`~/skyve-sail-work/agent-3/FOR-MIKE-3c.md`):
1. A share target past the cap of 100 cannot be chosen through the view. This is (a) for now; (b), a never-stored
   search beside Shared With, is recommended.
2. Override drops `surface` when it starts from the file.
3. A tool call looks up only the surfaced task it names (built instead of accepting a lookup of all of them).
4. Surfaced tool names stay narrower than the MCP spec.
5. The converter has no command line.
6. The converter's `rows` path, for a record the task did not make, waits for a later SAIL member.
7. A person reviews a draft through the agent's instructions; the saved task is private, and only a person shares it.
8. The session log has a 4 Mi character budget per key.
9. A list row picked by its text, with no filter, drafts as `<unresolved>`.
10. The prototype's three tasks are compared on kitchen-sink stand-ins, and on Apps' documents at the Apps upgrade.
11. A draft's span keeps taking earlier conversation-less calls, named in a `takenBefore` decision.
12. A refused PrimeFaces action's WARN with its trace is left as it is.

Not verified:
- the comparison of the prototype's three tasks on Apps' own documents (stand-ins only, FOR-MIKE-3c 10);
- the receipt upload of `UploadExpenseClaim` (no persistent kitchen-sink document has a file field);
- a converted SAIL part's draft run end to end (they are validated, and the oracle compares their calls);
- the session log's budget under many busy keys at once (tested per key).

Follow-ups noted, not built:
- a search beside Shared With for targets past the cap (FOR-MIKE-3c 1 (b));
- a SAIL member for the converter's `rows` path (FOR-MIKE-3c 6 (a));
- `FacesAction` logging a refusal at WARN with its trace (FOR-MIKE-3c 12);
- the desktop SmartClient bundle in the tree is older than its sources (the SAIL run's rebuilt `skyve-min.js`
  differs).

## User validation suggestions

- Read the statement table against two Apps jobs the prototype did not try, and say what is missing.
- After 3a, open the claim task file and change it: break a binding and watch `generateDomain` fail; run it
  from Claude Code.
- After 3b, save a task as one user, share it, and run it as a user with fewer rights.
- After 3c, make a claim by hand, ask for a draft, and read its decisions list.
