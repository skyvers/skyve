# Plan: Skyve driven by agents over MCP and API

## Summary

This plan makes a Skyve application drivable by AI agents: Skyve's own cockpit hooked to an agentic service, and
third-party agents. It also brings Skyve Flows (long-running, human workflow) and behaviours into Skyve as first-class
metadata, because agents, flows and behaviours turn out to share one statement language and one identity model.

There are five parts.

1. **A conversation engine with no browser.** An agent opens a view, reads it, sets values, runs actions and saves,
   through the same conversation, view rules and security as a person. Every existing Skyve application becomes
   agent-drivable with no new metadata.
2. **Tasks.** XML that declares a short business task with its inputs up front ("fill in my timesheet from these
   entries", "invoice the uninvoiced time for this agreement"), so an agent does it in one call. A task lives in the
   system definition or in the database, where a user can save one from what they just did and share it.
3. **Processes.** The Skyve Flows model (a process of activities across people and time) as Skyve metadata, loadable
   from files and from the database, with an agent able to be the actor of an activity.
4. **An ontology.** XML that tells an agent what the metadata cannot: business meaning, rules that live in Java, and
   how records map to other systems.
5. **Mining.** Tooling that drafts tasks, processes and ontology from the metadata, a copy of the database and its
   audits.

The three executable things are layers that share one language:

| Layer | What it is | Lifetime | Who runs it |
|---|---|---|---|
| **Process** | A tree of activities on a subject document, triggered by data | Days, persisted | Several people, agents and automatic steps |
| **Task** | A unit of work with declared inputs and outputs | Short-lived | One agent, one person, or the system |
| **Behaviour statements** | `if`, `set`, `forEach` and the rest | Within a step | Whatever hosts them |

One service layer in Skyve serves agents, with MCP as its first thin transport and REST added when it is needed
(decision 18).

The plan is a programme, not one milestone. Phase 0 is specified closely enough to execute. Each later phase gets its
own `docs/ai/plan_m{n}.md` when it is scheduled.

A throwaway prototype was built on 25 November 2026 and run against Biz Hub Apps. It drove the real application through
the SAIL browser harness and interpreted a small task language. Its results are the evidence for much of the design
below; see [What the prototype showed](#what-the-prototype-showed).

## Scope

### Direction from Mike (discussion, 23 to 26 November 2026)

1. **Two strata.** One drives the existing views through conversations. The other is a definition that exposes all of
   its data up front and may reuse existing actions.
2. **An ontology** would help agents with structure and data, including use across system boundaries and the APIs
   available to a system.
3. **These definitions are XML**, like the rest of Skyve's metadata.
4. **AI should be able to draft them** from the existing metadata and a copy of the database with its audits.
5. **The cockpit drives itself through MCP**, hooked to an agentic service, and third-party agents use the same
   surface.
6. **Reuse the behaviour statements.** Behaviours already have an `<if/>`; integrate the two ideas.
7. **Typed, domain-centric operations.** Execution should use strongly typed operations such as the behaviour `<set/>`,
   to remove type coercion ambiguity, and still run off the views.
8. **Behaviour and workflow become Skyve metadata** as well as being first-class at runtime. Skyve Flows
   (`../skyve-flows`) has user-defined workflows today, and there is overlap to resolve.

### Decisions confirmed by Mike (26 November 2026)

9. **One model, two stores.** A process is XML metadata too. A process defined at runtime in the database is a second
   source of the same model, not a different thing. The same holds for behaviours.
10. **An agent can be the actor of an activity** in a process, as a person is.
11. **An automatic step runs as the process**, not as the user whose save triggered it and not as a super user.
    - A runtime-defined process is granted roles, the way a user or group is, by someone who may assign roles. It
      starts with none. Document and action permissions are checked against those roles.
    - A process defined in metadata files is trusted like Bizlet code and runs without that restriction: a file is
      deployed code, a database row is user content.
    - The audit records "process X, triggered by user U".
12. **Runtime definitions are revalidated**, at four points with one validator: when edited, in the build before a
    deployment, at startup, and when executed. See [Validation of runtime definitions](#validation-of-runtime-definitions).
13. **An invalid process either holds or skips**, as the process says. The default is to hold for a process that
    contains an approval or an acknowledgement, and to skip otherwise.

### Decisions proposed in this plan, confirmed by Mike (7 December 2026)

Mike accepted 14 to 25 on 7 December 2026: 14 to 16, 21, 23 and 24 as first proposed; 17, 18, 19, 20, 22 and 25
with the changes written into them below.

14. **"Task" is the name for stratum 2 definitions.** Skyve Flows already uses Process, Flow and Activity, and SAIL
    used Workflow for several scripts run as one test run (now renamed `scenario`, decision 42). A flow inbox item stays
    an "activity" in the cockpit and in Flows, so that users do not call two different things a task.
15. **The view is the guard, not the surface.** Each operation by a person or an agent is checked against the view as
    applied to the current bean, then applied to the bean as a typed value. See [The view guard](#the-view-guard).
16. **The guard belongs to the host, not the statement.** A `set` in a task acts for a user and goes through the view.
    A `set` in an automatic step of a process is automation and is checked by permissions on the bean.
17. **Engine first, with a read-only track beside it.** The conversation engine comes before any new XML, because it
    serves every existing application, carries the risk, and is what tasks are made of. Its spike (phase 0) runs side
    by side with the read-only half of phase 1 (phase 1a): the service layer, the MCP transport, token authentication,
    the agent role (decision 20) and the discover and query tools. The two touch different code; the read-only track
    gives agents something usable early, and the engine's write tools then plug into a layer that already exists.
18. **One service layer, MCP first.** Protocol-neutral Java, with MCP over it in phase 1. REST with an OpenAPI
    description is added over the same layer when someone needs it, not carried through phases 1 and 2. Not built on
    `RestService`, whose insert, update and delete routes check no document permissions.
19. **An `agent` UX/UI** in the router, so a view can be specialised or withheld for agents with the existing `<uxui>`
    mechanism. With no `agent` view of its own, an agent gets the generic view, so an application needs no agent views
    to be driven. Accesses are worked out per UX/UI as they are for the others.
20. **Exposure is on by default for users who hold an agent role**, once the feature is enabled for an application:
    only such a user can be issued a token, as only users with a cockpit role get the cockpit (`<cockpitRoles>`). The
    security model is still the user's own; the role is there because an agent reads at machine speed, so an
    administrator chooses who gets that. Rate limits and human confirmation of deletes and external effects stay. An
    application can withhold a view through the `agent` UX/UI.
21. **Tasks are short and deterministic.** Judgement (reading a receipt, parsing a note) stays with the calling agent.
    Anything that waits for a person, or runs for days, is a process.
22. **Two kinds of task implementation**: declared steps or a Java class. Playbooks (prose guidance an agent follows
    with the stratum 1 tools) are deferred: one is not deterministic (decision 21) and only an agent can run it, not
    the generic UI or a process step. They may come later as guidance documents, not tasks.
23. **Lookups never guess.** Finding a record is a read that returns candidates. Setting an association takes an
    identity, checked against the lookup's query.
24. **The ontology is an overlay** on documents, generated where possible and validated by `generateDomain`. Not OWL or
    RDF. Lifecycles come from process definitions where they exist.
25. **Audits record more**: who acted for whom (the agent or token that stood in for the user, beside the user whose
    permissions were used), the action name and the conversation id, so that mining and accountability both work.
    They are three nullable columns on `ADM_Audit`, added in one schema change in the release that ships phase 1, so
    there is one upgrade note. Phase 1 fills "acted for"; the action name and conversation id are filled once the code
    that knows them exists (the action name has to travel from the web request to where the audit is written). Saves
    from jobs, BizPort and REST leave them null. Not a side table: it would mean two rows per agent save, a join for
    mining and a second thing for the archive export to carry. See [Backward compatibility](#backward-compatibility).

### Further direction from Mike (note to colleagues, "AI in Skyve", 26 November 2026)

26. **The cockpit has several components**: AI chat; in-app contextual messaging for teams; notifications and
    reminders; and the flow inbox.
27. **An ad hoc request through the cockpit chat leaves the Skyve UI in a filled-out but unsaved view.** AI may also
    guide a user through the system.
28. **Tasks are short-lived.** They are not promised to be atomic or transactional (Mike dropped both words).
29. **Tasks live in the system definition or in the database**, and are shareable between users.
30. **Mining can happen on the fly**: save what was just done as a task, share it with others, and connect it to
    system-defined or database processes.
31. **People run tasks too**, in a generic UI driven by the task's contract. A human step of a process may be
    implemented by a task, which asks for all its inputs up front in a dynamic UI. An agent's step may be implemented
    by a task as well.
32. **The ontology is a data mesh layer above the domain model**, needed mainly for integrated systems. It exposes
    codified behaviour and state machines, defines interface boundaries and capabilities, adds nouns and verbs for
    subsystems and collaborations, and adds synonyms and business context for interpreting a prompt.

### Decisions confirmed by Mike (1 December 2026)

33. **Flows comes into Skyve now; Forms is integrated later.** Flows is the only one of the two that this work needs
    (outcome of the meeting on 26 November).
34. **Flows lands first, as it is, and is reshaped later.** F1 brings it across unchanged and gives the cockpit's inbox
    a Flows provider. F2 reshapes it (metadata in two stores, role grants, hold or skip, parking, versions) after the
    task language has settled in phase 3. F3 is where agents and tasks meet processes. See
    [Implementation plan](#implementation-plan).
35. **The cockpit is finished and merged back to `skyve12` first.** F1 then branches off `skyve12`.
36. **Flows goes into the `admin` module, and so does behaviour.** They do not ship as modules of their own.
37. **Both are condensed to as few tables as possible**, in a later phase (F2).
38. **The behaviour editor's `Behaviour` document becomes `BehaviourEditor`** in F1. Both source modules have a
    document called `Behaviour`, so one had to change. No other Flows document name clashes with `admin`.
39. **F1 keeps the `FLOW_` table names.** F2 names the tables once, when it condenses them.
40. **F1 keeps the vague document names** (`Action`, `Statement`, `Process`, `Settings`). F2 names them properly, when
    the documents change anyway.
41. **F2 is a condition of any release that advertises Flows.** F1 keeps two behaviours that decisions 11 and 13
    change: automatic steps run as the saving user with no permission check, and an invalid process is silently
    disabled. F1 is switched off by default and is for Skyve's own use until F2.

### Decisions confirmed by Mike (7 December 2026)

42. **SAIL's `<workflow>` is renamed `<scenario>`**, because "workflow" is a loaded term next to Flows' processes and
    this plan's tasks. A suite holds scenarios and scripts, a scenario holds automations, an automation holds
    interactions, as in Gherkin a feature holds scenarios. `<suite>` keeps its name: it is a run plan (requirements,
    selection, strategy locks, a summary), not a description of one feature, and "feature" already names the cockpit's
    feature roles. Neither element is in a release yet (both arrived in November 2026), so no compatibility shim is
    needed; the rename covers both XSD copies, `Workflow`, `SailWorkflow`, `AbstractInterpretedSailWorkflow`,
    `sailWorkflow(...)`, the suites, tests, recorder and `docs/sail.md`, on its own branch with a full SAIL pass, before
    phase 0 compares SAIL runs.

### Decisions confirmed by Mike (8 December 2026)

43. **A runtime process of the same name overrides the file process**, for that customer, recorded as a customisation
    of a known version. Callers refer to a process by name (Call Process, tasks, steps), so an override keeps them
    working where a clone under a new name would not. Two guards:
    - *Trust is not inherited.* The override is a runtime definition: it starts with no role grants, whatever the
      file process could do (decision 11).
    - *Staleness is visible.* The override records the version of the file process it was made from. At startup, if
      the file has changed since, the flow administrators are told, so that a fix shipped in the file is not silently
      masked.

    Saved tasks get the opposite default. Any user can save and share a task, so a saved task lives in its own
    namespace and cannot mask a system task. Overriding a system task is a deliberate administrator act, with the
    same two guards.
44. **Task steps use domain names only.** SAIL step names are not accepted as aliases: they describe what a hand does
    on a screen (`navigateMenu`, `tabSelect`, `dataEnter` with display text), which is the coupling and coercion
    that typed operations remove. Two groups carry over unchanged: the behaviour statements (`if`, `set`), which are
    the same statements, and the words that already mean the same in both (`action`, `save`, `ok`, `cancel`,
    `delete`, `zoomOut`). Recorded SAIL reaches a task through a converter, SAIL itself runs on the browserless
    executor, and "save as a task" records typed engine operations. See [Statements](#statements).
45. **The model provider is chosen when the assistant is built; only its shape is fixed now.** The assistant waits on
    phases 0 to 2, and third-party agents over MCP need no provider. The shape: a small provider interface in Skyve,
    configured in the JSON with the model name as a setting; Skyve hosts the loop and runs the tools in-process as the
    user, so it needs a model API with tool calls, wherever that model is hosted (Azure, AWS Bedrock and the like
    qualify), not a hosted agent service that runs the tools itself; and a rule per customer for what leaves the
    server, with redaction by `sensitivity`. See [Cockpit](#cockpit).
46. **The `<scenario>` rename (decision 42) is made on master, and only after the SAIL jar change has merged there.**
    `<workflow>` is on master, the Skyve 10 line, so renaming it only on `skyve12` or `cockpit` would let Skyve 10
    ship with `<workflow>` and make the element released. The rename then flows down the same route as the jar change:
    master, `ee11`, `skyve12`, `cockpit`.
47. **Phase 0 has the go, on its own.** Phase 1a is not started and not yet planned. Phase 0 does not wait for the SAIL
    jar change (see [Sequencing against the SAIL jar change](#sequencing-against-the-sail-jar-change)). Its kick-off
    prompt is [plan_agent_mcp_phase0_prompt.md](plan_agent_mcp_phase0_prompt.md).

### Decisions confirmed by Mike (8 December 2026, after phase 0)

Phase 0 raised these questions for the later phases. Mike answered them before its results were recorded.

48. **An agent's conversations live in their own Ehcache**, not in the HTTP session's `conversations` cache, keyed by
    the principal, so a token client (phase 1a) has a home for them.
49. **That cache is separate from the browser's**, so agents opening conversations at speed cannot push browser users'
    conversations out. Rate limits stay as well.
50. **Decimals on the wire are JSON number literals at the type's scale** (`20.00` for a decimal2, not `20.0`).
    Skyve's own type names (`bool`, `longInteger`, ...) are the wire types. Input accepts a number or a plain-decimal
    string, as now. Strings are reconsidered only if the phase 2 parity runs show float drift (a Decimal10 or values
    beyond 2^53 read as binary floating point by a client).
51. **The observation contract grows in the order the plan gives**: labels, help, enum and domain options, `find`
    for lookup candidates, group titles, grids.
52. **Confirmation, two kinds.** A view action's `confirm`: the observation lists each action's confirm text, and
    `action` without `confirmed: true` is refused `confirmationRequired` with that text (phase 1b). Human
    confirmation as policy (deletes and external effects): by default the agent leaves such a change filled in but
    unsaved for the person (direction 27); where the client supports MCP elicitation, the server asks the person
    through it. Parking an operation for approval in the cockpit inbox waits for Flows (F3).
53. **Browser-only event actions are emulated in phase 2** with an imperative map of disabled and invisible
    overrides per conversation. `setDisabled`/`setInvisible` record their condition's result, `toggleDisabled`/
    `toggleVisibility` flip the widget's effective state, and the guard lets an override beat the server condition.
    The map is cleared whenever the browser would get a server answer (a rerender, a server handler, an action, a
    save), not on a `set` with no server handler. Conditions are evaluated against the values as of the last such
    answer, as the browser does. PrimeFaces' handling is compared in the phase 2 parity test, which pins the
    behaviour. Until then the engine refuses them (decision 2 of the phase 0 run). *Confirmed in 2b (Mike, 10 December
    2026): match SmartClient exactly. The map is per frame. An override stands in for the widget's own condition for
    an agent's reads and writes, as SmartClient's server takes and sends those values (`ViewJSONManipulator`). A
    `<server>` handler on a widget that only an override shows is refused `actionNotOffered`, up front and as each
    action runs, as SmartClient's server refuses it (`ActionAvailability`).*
54. **The UX/UI name is `agent`.** Downstream projects with a UX/UI of that name rename theirs.
55. **The engine requires sticky sessions** in a cluster; the per-conversation lock stays in-process.
    *Phase 1b: a token request carries no session cookie, so for token clients the affinity is the `Authorization`
    header: a cluster must route `/mcp` by it, and a conversation that is not on the node answers
    `conversationEnded` (decision 72). Not tested in a cluster.*
56. **A bizlet question answers as a pending question** once the server-side confirmation spec is in (phase 2), as the
    plan's dependencies say.

### Decisions confirmed by Mike (9 December 2026, phase 1a)

Phase 1a's plan ([plan_agent_mcp_1a.md](plan_agent_mcp_1a.md)) proposed these; Mike accepted them as recommended.
The detail is in that plan, under the same P numbers.

57. **(P1) Tokens are opaque bearer tokens that Skyve issues**, stored only as a SHA-256 hash. No OAuth 2.1 server in
    phase 1a (the MCP specification makes authorisation optional); OAuth can be added later as a second way in. So
    clients that need OAuth (claude.ai connectors) cannot use 1a's tokens.
58. **(P2) Users issue their own tokens**; the user or a security administrator revokes one (the row is deleted). A
    lifetime is chosen at issue (default 30 days, at most 90); scope `read` only in 1a (`write` comes with 1b); at
    most 10 tokens per user; the token is shown once, in a message, never stored on the bean.
59. **(P3) The switch is `<agentRoles>` in the customer file**, as `<cockpitRoles>` is, with a shipped
    `admin.AgentUser` role whose only privileges are over the user's own tokens. No `skyve.json` setting. Phase 1b
    retires phase 0's `conversation.engine` setting and `admin.ConversationEngine` role.
60. **(P4) Until the `agent` UX/UI exists (phase 2), access is checked against any UX/UI the user can reach.**
61. **(P5) Rate limit: 120 calls a minute per token**, counted in memory on each node; a refusal answers 429 with
    `Retry-After`.
    *Phase 1a counted every authenticated request, not only calls. Phase 1b keys it per user, shared by all of the
    user's tokens, and adds a throttle of failed token lookups per remote address (decision 75).*
62. **(P6) Reads are not written to `ADM_Audit`.** One log line per call; issuing and revoking a token go to the
    security log.
63. **(P7) The audit columns are `actedBy`, `actionName` and `conversationId`** (decision 25).
64. **(P8) Tools have camelCase names** (`describeSystem`, `describeDocument`, `searchMetadata`, `query`); results in
    `structuredContent` with a text copy and an `outputSchema`; refusals are tool errors carrying a code.
65. **(P9) The endpoint is `/mcp`.** Phase 0's `/conversation` stays as it is in 1a; 1b decides its future.
    *Phase 1b removed `/conversation`, `conversation.engine`, `admin.ConversationEngine` and `ConversationRefusal`
    (decision 70).*

### Decisions confirmed by Mike (9 December 2026, phase 1b)

Phase 1b's plan ([plan_agent_mcp_1b.md](plan_agent_mcp_1b.md)) proposed these. Mike accepted them as recommended,
except P6, where he made the configuration section required. The detail is in that plan, under the same P numbers.

66. **(P1) 1b stops at grids.** The tools are `open`, `observe`, `set`, `get`, `action`, `find`, `save`, `cancel` and
    `delete`. The observation gains labels, help, enum and domain options, lookup descriptions, group titles and
    action confirm texts. Grids, repeaters, zoom, lookup edit and add, content, questions and background tasks stay
    refused until phase 2.
67. **(P2) Until the `agent` UX/UI exists, an agent's views are selected with the UX/UI name `agent`**, which falls
    back to the generic view, and access is checked in any UX/UI (decision 60). No router change in 1b.
68. **(P3) A token is issued `read` or `write`**, `read` by default; `write` includes `read`. Anyone who may issue a
    token may issue either.
69. **(P4) Human confirmation in 1b covers `delete` only.** A client that offers MCP form elicitation is asked
    through it, with a single-use pending confirmation held on the server for 5 minutes and bound to the principal,
    the conversation and the record. Every other client is refused `humanConfirmationRequired`, and the person
    deletes in the UI. The upgrade note says that a form answer guards against the model's mistakes and prompt
    injection, not against a client that lies.
70. **(P5) Phase 0's `/conversation` is removed**, with `conversation.engine`, `admin.ConversationEngine` and
    `ConversationRefusal`. Its tests are ported to the service and `/mcp`.
71. **(P6) The agent conversation cache has a required `state.agentConversations` section** in skyve.json, with the
    keys of `state.conversations`. Start-up fails, naming the section, when it is missing. Skyve ships it with 1,000
    entries on heap, no disk, and 30 minutes idle. A token has at most 20 open conversations, and the oldest is
    forgotten when a 21st opens.
72. **(P7) In a cluster, `/mcp` is routed by the `Authorization` header** (header-hash affinity). A conversation that
    is not on the node answers `conversationEnded`.
73. **(P8) Agents never observe, set or get a `secret` attribute** (answered `notOnView`) and never open
    `admin.AgentToken` (`notFound`). Everything else follows the user's permissions.
74. **(P9) The action name and conversation id reach the audit through a transient audit context on the
    persistence.** `qAudits` and the archived-audit grid show `actedBy`; `actionName` and `conversationId` stay in the
    edit views.
75. **(P10) The 120-a-minute limit is per user**, shared by all of their tokens. Failed token lookups are throttled
    per remote address: after 20 in a minute, 429 before the database is read.
76. **(P11) `set` takes an ordered list of up to 50 values**, applied all or nothing, and still accepts a single
    binding.

### Decisions confirmed by Mike (9 December 2026, phase 2)

Phase 2's plan ([plan_agent_mcp_2.md](plan_agent_mcp_2.md)) proposed these; Mike accepted them as recommended. The
detail is in that plan, under the same P numbers.

77. **(P1) Phase 2 is three sub-phases**, each with its own streams, phase gate and report: 2a rows and zoom (with the
    action policy), 2b questions, content, client-only event actions and the `agent` UX/UI, 2c the browserless SAIL
    executor and parity.
78. **(P2) An action class says whether an agent may run it** with `@AgentPolicy(human)` (a person confirms, as for
    `delete`) or `@AgentPolicy(never)` (`notForAgents`). Absent, 1b's rule applies. The engine checks it wherever it runs
    an action, event handlers included. *Changed after 2a (FOR-MIKE 7 of 2a): the policy is the method
    `ServerSideAction.getAgentPolicy()` (`allow`, `human`, `never`; default `allow`), and a metadata action declares
    `agentPolicy` on its behaviour `<action>`.*
79. **(P3) Admin's destructive and external-effect actions are tagged** (`never` for Truncate, Truncate Audit Log, the
    schema DDL, the test-data tools, Swap Customer, Execute Query and Execute SAIL; `human` for Restore, Delete Backup,
    Backup, the reindexes, the mail sends, user invites, job actions and the like). No admin view is hidden from agents.
80. **(P4) Seven tools for rows and zoom**: `zoomIn`, `zoomOut`, `add`, `remove`, `select`, `rows`, `ok`; inline cells by
    `set` with `grid` and `row`; rows addressed by bizId only.
81. **(P5) Where the renderers differ**, the engine runs `preExecute(Remove)` and validates a child before zooming out
    (PrimeFaces), zooms into a lookup's Edit and New and refuses zooming into an empty association (SmartClient), fires
    a lookup's `edited` and `added` handlers (the metadata), offers no discard below the root, and does not fire a data
    grid's `onAdded`.
82. **(P6) List grids, list repeaters and tree grids on a view are in 2a**, with rows from the grid's own list model and
    the bean's parameters, criteria built by the engine, and zoom or add opening a new conversation unless the grid
    continues the conversation.
83. **(P7) A bizlet question is answered by the person** through form elicitation when the client offers it, otherwise
    by the agent through `answer`. While one is pending, calls that change data are refused `questionPending`.
84. **(P8) Content**: the token is checked before the body is read, and a `write` token may send a body up to the content
    upload limit for `attach`; downloads are capped at 1 MiB; a signature is refused.
85. **(P9) SmartClient's client-only event actions are emulated** per zoom frame, with their conditions as of the last
    server answer.
86. **(P10) Access for agents is per UX/UI name**, as for every other UX/UI (decision 19). Admin's menu names `agent`
    wherever it names `external`.
87. **(P11) The `agent` router entry is in admin's `router.xml`**, with a route whose criteria name module `admin`.
88. **(P12) Phase 2 leaves out** download, report, print, BizExport, BizImport and upload actions, background tasks,
    `comparison`, and chart and map data; their refusals say what they are.
89. **(P13) The SAIL engine executor runs in-process on H2**, signs in as a principal built for the user, confirms
    deletes through `AgentService.confirm`, and uses the `agent` UX/UI, listing the steps that differ because a desktop
    or tablet view differs. *Amended in and after 2a (FOR-MIKE 17 of 2a): it confirms any hold, a `human` action's too;
    a step's `confirm="false"` declines it, and fails when nothing was held; the trace records each hold.*
90. **(P14) Parity has two layers**: the scripts' own assertions through the engine in H2, in the unit build (2c's gate);
    audit rows of a browser and an engine leg on customer `demo`, in the SAIL gate.
91. **(P15) The bugs found outside the agent code** (SmartClient `setDisabled`, SmartClient lookup `edited`/`added`
    handlers, a PrimeFaces handler of client-only actions, the `trucate` confirm key) are checked in a browser and fixed
    on a branch off `cockpit` (master and `ee11` are done, so they are not fixed there); they reach `skyve12` with the
    cockpit.

### Decisions confirmed by Mike (10 and 11 December 2026, phase 2c)

These answer the questions of FOR-MIKE-2c (`~/skyve-sail-work/agent-2/FOR-MIKE-2c.md`), which numbers them 1 to 16.

92. **(FOR-MIKE-2c 1) The agent's `notEquals` filter lists rows with no value as well**, as SmartClient's list does:
    "no value, or not equal". One meaning of "not equal" for the browser and the agent. It changes 1b's `query` and
    `rows`, which are not released; a release note says to add `notNull` for the old answer.
93. **(FOR-MIKE-2c 2) The engine filters a day column by the whole day**, so `notEquals` on a date-time column shown as
    a date means "outside that day, or no value", as in SmartClient. Mike asked why it was left named, so it was fixed.
94. **(FOR-MIKE-2c 3) `select` with no row clears the selection**, as the browsers' deselect does (after the same list
    read check).
95. **(FOR-MIKE-2c 4) `query` reads a list model**, with the access checks the browser's menu path makes. *Narrowed
    after the real-client recheck (FOR-MIKE-2c 16): only a model on the user's menu; any other answers `notFound`.*
96. **(FOR-MIKE-2c 5) The check box difference stays.** A two-state check box nobody touched is saved null by
    SmartClient and the engine and false by PrimeFaces; the engine matches SmartClient (decision 53), and layer 2 names
    it a renderer difference. Whether the renderers should agree is outside 2c.
97. **(FOR-MIKE-2c 6) `describeSystem` lists menu edit items** (`edits`: `title`, `path`, `document`), with `open`'s
    access checks, so an agent knows every menu entry it can open.
98. **(FOR-MIKE-2c 7) The observation lists disabled actions with `disabled: true`.** Hidden actions stay out. Running
    a disabled action is refused `disabled`, and SAIL `testWidget action` checks the flag. *Changed after discussion on
    11 December from "leave it".*
99. **(FOR-MIKE-2c 8) An engine sign-in writes no Sign In History row.** Web authentications only are recorded; an
    agent's token requests should not each be a sign-in.
100. **(FOR-MIKE-2c 9) The SAIL step `switchMode` passes and changes nothing** (R5.2's "Skip").
101. **(FOR-MIKE-2c 10) The agent rate limit is a `skyve.json` setting**, `agent.requestsPerMinute` (default 120; below
     1 fails startup). The parity server sets a high one. There is no wait on `Retry-After`.
102. **(FOR-MIKE-2c 11) The observation lists tabs with their state**, and SAIL `tabSelect` and `testWidget` of a tab
     are checked as the renderer would: `tabs`, present when the view shows a tab, lists the visible tabs in view order,
     each with its title, group and `disabled: true` when it, its tab pane or an enclosing tab or tab pane is disabled
     (SmartClient's rule; a box passes enabled through); a tab hidden by itself, its tab pane or an enclosing tab, tab
     pane or box is left out. SmartClient fails `tabSelect` of a hidden or disabled tab, PrimeFaces fails a hidden one
     and selects a disabled one, each with the browser executor's failure. Client-only event actions target a binding,
     never a tab. *Changed after discussion on 11 December from "leave it".*
103. **(FOR-MIKE-2c 12) The programme tick is given with its scope written beside it.**
104. **(FOR-MIKE-2c 13) A SAIL Remove with `confirm="false"` makes no call**, as both browsers always ask before a
     Remove.
105. **(FOR-MIKE-2c 14) `describeSystem` builds each list model on the user's menu and fails loudly if one throws.**
106. **(FOR-MIKE-2c 15) Cancel is never listed disabled and always runs; ZoomOut is refused like any action.**
107. **(FOR-MIKE-2c 16) `query` reads only a list model on the user's menu.**

### Decisions confirmed by Mike (11 December 2026, phase 3)

Phase 3's plan ([plan_agent_mcp_3.md](plan_agent_mcp_3.md)) asked P1 to P23; Mike answered them all on 11 December.
The detail is in that plan, under the same P numbers.

108. **(P1) Phase 3 is three sub-phases**: 3a the language and file tasks, 3b waits, preview and saved tasks, 3c save as
     a task, SAIL conversion and surfaced tasks; each with its own streams, phase gate and report.
109. **(P2) A task file is `modules/<module>/tasks/<Name>.xml`**, overridden or added per customer under the customer's
     module folder; the repository reserves the `tasks` folder name.
110. **(P3) The task namespace has its own `if`, `set` and `forEach`**, sharing meaning and code with the behaviour
     statements through `StatementHost`, not JAXB classes; `task.xsd` does not import `behaviour.xsd`.
111. **(P4) Behaviour `forEach`** iterates a snapshot of a collection binding, each element the current bean of the
     body, `var` naming it and `max` (default 1,000) failing loudly; it ships on the `cockpit`/`skyve12` line only.
112. **(P5) One restricted expression language for every task**, in either store: inputs and variables by name, `bean`
     as the fields the view shows, no method calls, static classes, imports, `;`, lambdas, `user` or `stash`; built on
     the restricted data mode of decision 130, with validation against typed placeholders inside it.
113. **(P6) `generateDomain` validates tasks and behaviour action files fully**, with one statement walker, every action
     file of every module loaded.
114. **(P7) Tasks reach an agent through `searchTasks`, `describeTask` and `runTask` in 3a**; a file task marked
     `surface="tool"` becomes a tool of its own in 3c. Saved tasks are never surfaced.
115. **(P8) A run's conversations use the caller's principal key**, with caps per key (2 runs holding conversations, 10
     run conversations, refused `taskLimit` past 15 of the key's 20) and `taskEnded` when one is evicted.
116. **(P9) A `read` token cannot run a task**: `runTask` is `write`; `searchTasks` and `describeTask` are `read`.
117. **(P10) A person confirms a run once for actions, once per record for deletes**, from a scan of what the run can
     reach; a hold outside what was shown is asked again; the confirmation is bound to the run's conversations.
118. **(P11) A preview is committed by resuming the run**; the preview boundary is the first committing statement; the
     cockpit's assistant, not phase 3, replays pending changes into a browser conversation.
119. **(P12) An `ask` takes a choice among labelled options**; `AgentQuestion` gains options and the `answer` tool takes a
     run's id and a free code.
120. **(P13) The audit names a task run in a new `ADM_Audit.taskRun` column**, carried on `AgentPrincipal.taskRun` to
     the third parameter of `AbstractPersistence.setAuditContext`.
121. **(P14) The runner's budget is `skyve.json` settings under `agent.task`** (`maxSteps`, `maxIterations`,
     `maxSeconds`, `maxDepth`, `maxOpenConversations`, `stepsPerMinute`); a value below 1 fails startup.
122. **(P15) Saved tasks are `admin.Task` (`ADM_Task`) extending an abstract mapped `admin.StoredDefinition`**; F2 adds
     its own documents on the same base.
123. **(P16) One share target per row**: the owner shares with a user of their data group or a group they belong to;
     sharing with a role or the customer needs `admin.AgentAdministrator`.
124. **(P17) An invalid administrator override is marked invalid and refuses the task**, never falls back to the file,
     and the server stays up.
125. **(P18) A saved task may not have a Java implementation, a literal bizId, `confirmed="true"`, `surface`, or be
     called by a file task**; the validator enforces all five for rows.
126. **(P19) The session log is in node memory per principal key, always on**, and `draftTask` gives a deterministic
     skeleton that the agent refines and the person reviews.
127. **(P20) The SAIL-to-task converter is a static mapper in `skyve-sail`, in 3c**, with its report and the engine
     executor as its oracle.
128. **(P21) F3's generic UI is a transient document generated from the task's contract**, drawn by the existing
     renderers and submitting through `TaskRunner`; `describeTask` carries each input's Skyve shape (`x-skyve`).
129. **(P22) The contract on an existing action is a task file with two steps** (`open` or `new`, then `action`); no
     new element.
130. **(P23) A restricted expression mode for all expressions from data or user entry**, built on `cockpit` ahead of 3a
     (stream `safe-el`); metadata files keep full EL.

### Decisions confirmed by Mike (12 December 2026, phase 3a)

Sub-phase 3a's questions (FOR-MIKE-3a 1 to 7), answered by Mike during its phase gate:

131. **A decimal literal in a task expression is refused** (`0.1` is a binary double in EL); the reason points to
     `Decimal2('0.1')` or whole-number arithmetic.
132. **`newDecimal2/5/10` stay refused in task expressions**; `Decimal2(...)` covers the need.
133. **`==` and `!=` on decimals compare scale**, as EL's `equals` does; documented and pinned, to be revisited before
     3b lets agent users write tasks.
134. **A task expression whose result is a `Double` is refused**, at validation and at run.
135. **Every failed run lists what it already saved** (`saved`, in commit order), so that an agent does not repeat it.
136. **`agent.task.maxStatements`** (10,000) bounds the statements one run executes, so that a loop with no engine call
     still ends.
137. **A binary fraction part way through an expression is caught by a scale check for 3a** (a `Double`, a `Float`, or a
     `BigDecimal` with more than 10 places); the complete check comes from the gated EL run below.

The gated EL run (Mike, 12 December, from the discussion of 137; it runs after 3a and before 3b):

138. **A gate in front of EL, not a new language**: Skyve's own tokenizer, parser and metadata-driven typer accept a
     strict subset of EL and hand what they accept to EL, which still evaluates it, so an accepted expression means
     what it means in EL everywhere. Rejected: changing EL's meaning, JavaScript, and a compile dependency on one EL
     implementation's parser.
139. **Refuse, don't redefine**: where EL would give a wrong answer the gate refuses with a message saying how to write
     it; new behaviour comes only as functions that exist in full EL too.
140. **Scope**: agent task expressions and every user-entered `{el:}` and `{rtel:}` (`{rtel:}` typed as `{el:}` there);
     metadata keeps full EL, and **the typer runs over metadata expressions in `generateDomain` as warnings in the
     first build**.
141. **Skyve decimals stay `Decimal2/5/10` in EL** (revised by Mike on 12 December; the first wording was "reach EL
     as `BigDecimal` everywhere"). The gate refuses EL's operators with a decimal side, and steers to the `Decimal`
     methods, as in Java. `Decimal.compareTo` and its `lessThan` family accept whole numbers exactly. Metadata keeps
     its run-time behaviour; its operators on decimals become warnings.
142. **The temporal and spatial methods are exposed** through the gate's allow-list: `toLocalDate`, before and after and
     the like on temporal values, and the spatial relations (touches and the rest) on geometry.

The EL gate plan's questions ([plan_el_gate.md](plan_el_gate.md)), all accepted as recommended by Mike on 12 December:

143. **E1** Follows from 141 as revised: metadata keeps its decimal behaviour, and each operator on a decimal there is
     a warning with its method replacement.
144. **E2** Metadata warnings apply the wrong-answer rules only, not the not-allowed ones.
145. **E3** The gate is on from the release. A scan job lists refused stored rows once after the upgrade, and on demand.
146. **E4** Time between dates comes from functions (`daysBetween` and the rest), not `until` with `ChronoUnit`.
147. **E5** Geometry measures are allowed in comparisons and through `newDecimal2/5/10(x)`, and refused in arithmetic.
148. **E6** Constructive spatial operations are allowed, with at most 10,000 input points (extended by 151).
149. **E7** `size`, `sum`, `min`, `max` and `count(list, 'condition')` over collections (extended by 151).
150. **E8** A short expression guide in `describeSystem`, the full lists as the MCP resource `skyve://expressions`, and
     also from `describeSystem` behind a flag (extended by 151).
151. **Nothing in the EL gate plan is deferred** (Mike, 12 December). This brings in E6's limited operations, E7's
     `count`, E8's flag, and FreeMarker member access in stored report templates (safe-el's follow-up).
152. **`Decimal.compareTo` and its `lessThan` family also accept doubles and floats** (Mike, 12 December): a `Double` through
     `BigDecimal.valueOf`, a `Float` through `Float.toString`, so 0.10 equals 0.1; NaN and the infinities still throw.

The EL gate run's questions (`~/skyve-sail-work/el-gate/FOR-MIKE.md`), answered by Mike on 12 December:

153. **An application allows extra methods by registering them** (FOR-MIKE 1 (c)): the default stays strict, and a
     developer names each method; Apps registers the two its stored report templates call.
154. **Registration lives in `Customisations.registerAllowedMethods()`** (FOR-MIKE 2 (a)), developer code only.
155. **One registry for the EL gate and stored report templates** (FOR-MIKE 3 (a)):
     `org.skyve.metadata.controller.AllowedMethods.allow(Class, String)`, result types by reflection.
156. **Project templates reach only project templates** (FOR-MIKE 4 (a)); a stored row still replaces a project
     template looked up by name as a report.
157. **A startup self-test of the server's EL** (FOR-MIKE 5 (a)): behavioural probes, under 50 ms cold; on a
     disagreement one error is logged and data- and task-mode text is refused, metadata EL unaffected.
158. **DevOps runs the expression scan**; totals and the first refusals go to the application log, details to the job
     log, and no role is widened (FOR-MIKE 6 (a)).
159. **A stored Communication is typed against the document it names** (FOR-MIKE 7 (a)).
160. **A task's `<where op="in">` stays as built** (EL gate FOR-MIKE 8 (b)): several `<value>` children, each typed
     against the column and fixed when the task is written; no list literal and no list-typed input.
161. **A Decimal2 result keeps two places, rounded half up** (EL gate FOR-MIKE 9 (a) + (c)): the gate's fix for a 10%
     tax gives cents, and the expression guide says so and shows decimal5 for more places.
162. **A called task's input is held to its type's places as written** (EL gate FOR-MIKE 10 (a)): a decimal2 input
     refuses a `Decimal5` even with only zero places to drop; nothing is ever rounded.
163. **A refusal names each problem's rule** (EL gate rework, 13 December): data, task and agent surfaces show
     `[rule] message`, as metadata warnings do, so each problem's `Write` fix stays its last words.
164. **`x-skyve` stays inside a task's input and output schemas** (FOR-MIKE-3a 8 (a), 13 December): it sits on each
     property, nested collection inputs included, so a form or a model reads a field and its Skyve facts together;
     `describeTask` and the architecture document tell a client compiling the schemas with Ajv's strict mode to
     register the keyword or compile them non-strict.
165. **`endTask {run, commit: false}` ends any waiting run of its key** (FOR-MIKE-3b 1 (b), 16 December), whether it
     waits at a preview, for an answer or for a person; `commit: true` needs a preview.
166. **A person's decline is not passed on as such** (FOR-MIKE-3b 2 (a)): the agent gets `humanDeclined` naming the run,
     or for a declined `ask` the run's own failure with what it saved; every refusal text is true.
167. **A user without create is refused at the save, with no row written** (FOR-MIKE-3b 3 (a)); a field a condition
     hides is refused `invisible`. The 3b checklist's wording says so.
168. **A customer's own `admin.xml` without `Task` gets file tasks and a warning** (FOR-MIKE-3b 4 (a)), with a release
     note telling such customers to add `StoredDefinition` and `Task`.
169. **An administrator's agent sees saved tasks by the share rule, as anyone's does** (FOR-MIKE-3b 5 (a)); every row
     of the customer stays in the Tasks list, the export and the startup notices.
170. **A saved task may not call a saved task** (FOR-MIKE-3b 6 (a)); it may call a task file.
171. **An agent's plain save may not change a shared task's definition, re-enable it, or withdraw an override**
     (FOR-MIKE-3b 7 (a), built as a refusal naming `Share` since the engine holds no plain save); a person's own save
     goes through.
172. **The share is the grant** (FOR-MIKE-3b 8 (a)): a user reached by a share uses the task, with their own
     permissions, whatever else they hold.
173. **A declined form is a person's decline** (FOR-MIKE-3b 9 (a)), from any client; a headless client should not
     declare elicitation (Claude Code `-p` does, so tasks that ask fail there).
174. **A held action's question for the person can name what it does** (FOR-MIKE-3b 10 (a)): a view action's
     `agentConfirm`, filled only from bindings an agent may see, so `Share` names whom it shares with; `Share` has a
     fixed browser confirm and an agent sends `confirmed: true` for it.
175. **The `validateStoredDefinitions` goal keeps its `newRepository` test hook** (16 December), as
     `SystemDocumentationMojo` and `GenerateDomainMojo` do.
176. **3b's four follow-ups are built before 3c's seam** (16 December): cap the share-with choices; tell an owner who
     cannot use the cockpit that their stored task became invalid; key the stored-task parse cache so a write past
     Skyve that keeps `bizVersion` is seen; log expected validation refusals in `AbstractHibernatePersistence` below
     ERROR.

### Decisions confirmed by Mike (18 December 2026, phase 3c)

177. **Shared With gets a search** (FOR-MIKE-3c 1 (b)): a never-stored text beside Shared With narrows the targets
     `shareTargets` lists by name (users, groups and roles alike), so a person or an agent can reach one past the cap
     of 100. Built in the 3c answers round.
178. **Override drops `surface` when it starts from the file** (FOR-MIKE-3c 2 (a)); a stored task is never surfaced.
179. **A tool call looks up only the surfaced task it names** (FOR-MIKE-3c 3 (b), as built).
180. **Surfaced tool names are `<module>_<Task>`** (FOR-MIKE-3c 4 (a)): letters, digits and `_` only, and no `_` in
     the task's name.
181. **The SAIL-to-task converter gets a headless main and a Maven goal** (FOR-MIKE-3c 5 (b)), each booting a
     repository to convert a project's SAIL scripts outside a running server. Built in the 3c answers round.
182. **A SAIL member meets the converter's `rows` path now** (FOR-MIKE-3c 6 (a), brought forward): a kitchen-sink member
     that zooms into a grid row of a record the task did not make, so the oracle compares it. Built in the 3c answers
     round.
183. **A person reviews a draft through the agent** (FOR-MIKE-3c 7 (a)): the instructions tell the agent to settle the
     draft's decisions with its person before saving; the saved task is private and only a person shares it.
184. **The session log has a budget of 4 Mi characters per key** (FOR-MIKE-3c 8 (b)), oldest first, a draft saying when
     its span was cut; no global cap.
185. **A list row picked by its text, with no filter, drafts as a `find` on the document's business key** (FOR-MIKE-3c
     9 (b)), with the shown text, in place of `<unresolved>`; it can pick a record other than the one the list showed
     first, so the draft says so in a decision. Built in the 3c answers round.
186. **The prototype's three tasks are compared on kitchen-sink stand-ins** (FOR-MIKE-3c 10 (a)), and on Apps'
     documents at the Apps upgrade.
187. **A draft's span takes conversation-less calls just before it, named in a `takenBefore` decision**
     (FOR-MIKE-3c 11 (a)).
188. **A refused PrimeFaces action keeps `FacesAction`'s WARN with its trace** (FOR-MIKE-3c 12 (a)).

### Decisions from the 3c answers round (18 and 19 December 2026)

189. **The Maven plugin depends on skyve-sail for `convertSail`** (FOR-MIKE-3c 13 (a), Mike, 18 December), leaving out
     skyve-web's Faces, PrimeFaces, OmniFaces, Jasper servlet and Spring Security libraries, so CDI by discovery still
     starts for the plugin's other goals.
190. **The `convertSail` goal's success path is tested through `ConvertSail`'s main** (FOR-MIKE-3c 14 (a), Mike,
     18 December), in skyve-war, and not in the plugin's own tests, which would need a project's repository.
191. **`ConvertSail` keeps `run`, `read`, `write`, `Script` and `Refusal` package-private** (FOR-MIKE-3c 15 (a),
     provisional): they are test seams, and the public entry points are `main` and `convert`.

### Open decisions

Decision 191 is provisional, for Mike to confirm.

The statement table's exact names are settled in the phase 3 plan, within decision 44. That plan,
[plan_agent_mcp_3.md](plan_agent_mcp_3.md), proposes them with P1 to P23, all answered by Mike on 11 December and
recorded above as decisions 108 to 130.

### Out of scope

- Skyve Forms. It is integrated later, under its own plan (decision 33).
- The Vue rewrite of the Flows designer (cockpit plan, decision 34). F1 ports the existing Faces designer so that it
  works, and no more.
- A language model inside Skyve.
- OWL or RDF authoring.
- Replacing SAIL's browser executors. They remain the way to test what a user sees.
- New process features beyond what this plan needs. Skyve Flows' own backlog (expiry, looping, delegation) stays its
  own.

## Affected modules

| Module | Why |
|---|---|
| `skyve-core` | Engine contracts; task, process and ontology metadata and XSDs; the view guard beside `ActionAvailability`; behaviour `forEach`; process and agent principals; fluent API |
| `skyve-ext` | Task runner, process engine (from Skyve Flows), the two-store repository for processes and behaviours, mining tools, audit additions |
| `skyve-web` | The engine's web delivery (conversation handling beside `SmartClientEditServlet`), the agent service layer, MCP and REST transports, token authentication |
| `skyve-war` | XSD copies, the `agent` UX/UI in the router, kitchen-sink fixtures, H2 tests, admin metadata for the audit additions and for role grants to processes and agents |
| `skyve-maven-plugin` | Validation of task, process and ontology files in `generateDomain`; validation of exported runtime definitions; the mining goal |
| `skyve-flows` (separate repository) | The source for F1: its two modules, Faces pages and tests come into Skyve on the `skyve12` line. The repository is retired once they have |
| `skyve-forms` (separate repository) | Out of scope (decision 33); not read. It may later be where the generic UI for a task's inputs comes from |
| docs | A developer guide chapter, `docs/architecture-design.md`, this plan |

## Dependencies

- **Skyve Flows** (`../skyve-flows`): on a Skyve 9 snapshot, last changed in June 2024. F1 brings it up to the
  `skyve12` line.
- **The cockpit** ([plan_cockpit.md](plan_cockpit.md)), built to C3 on the `cockpit` branch. F1 needs its
  `InboxProvider`, and the after-commit hook and `EXT.runAsync` that came with it. F1 starts once the cockpit is merged
  into `skyve12` (decision 35). The cockpit's assistant (its phase C4) waits on phases 0 to 2 here.
- **Server-side questions** ([skyve-server-side-confirmation-spec.md](../skyve-server-side-confirmation-spec.md)).
  A question raised by `EXT.getDialogs().ask(...)` becomes a "question pending" result that the agent or the human
  answers. Phase 2 needs it; phases 0 and 1 do not.
- **M1 action availability** ([server-side-action-availability.md](../server-side-action-availability.md)), already
  in. The engine relies on it for actions and applies the same rule to values.
- **SAIL** ([sail.md](../sail.md)). The step vocabulary, the recorder and the browser executors are reused, not
  changed.

## Backward compatibility

Everything is additive and off by default.

- New metadata types are optional. An application with none behaves as today.
- The engine's endpoint and the transports are disabled unless configured, as `/rest` is today.
- **The audit additions (decision 25)** add three nullable columns to `ADM_Audit` in the release that ships phase 1.
  - `ddlSync` adds them at startup. Adding a nullable column with no default only changes the table's definition on
    PostgreSQL, SQL Server, MySQL 8 and H2, so it takes seconds on a large table. **MySQL 5.7 rebuilds the whole
    table** (online, but it copies all of `ADM_Audit` and needs twice its disk); the upgrade note warns those sites and
    gives the DDL for installations without `ddlSync`. No index: mining runs on a copy.
  - Existing rows stay null and cannot be backfilled; mining treats null as unknown, as it must today.
  - Archived audit lines keep their shape and read back with nulls. `AuditDocumentConverter` indexes the new fields
    for new lines only; nothing is rebuilt.
  - `RestoreJob` builds its inserts from the CSV header, so a backup from before the upgrade restores into the new
    schema. A backup from after it does not restore into an older Skyve, as with any schema change.
  - The generated `Audit.java` gains three properties; nothing in an application extends it. A customer that
    overrides the admin Audit views shows the new fields only after adding them.
- Adding `forEach` to behaviours extends `behaviour.xsd`. Existing action files stay valid. The Skyve Flows behaviour
  editor edits `if` and `set` only; it must still load an action that has other statements, or refuse it clearly.
- A new `agent` UX/UI name must not collide with an application's own UX/UI names. Check the router of assembled
  applications before fixing the name.
- **F1 adds nine tables to every application.** `admin` is assembled into every Skyve application, so each one gets
  the Flows tables on its next schema update, whether or not it switches Flows on. F2 brings that down (decision 37).
  An application that already has modules named `skyveFlows` or `behaviour` copied in must remove them when it takes
  this version.
- **Skyve Flows and Skyve Forms installations are not a compatibility concern** (Mike, 26 November 2026): there are
  very few. The model, the `FLOW_*` tables and the modules can change freely as they move into Skyve, and no migration
  path is planned. Two behaviours change, which those few sites should be told: an automatic step no longer runs as
  the saving user (decision 11), so a runtime process needs roles granted before its automatic steps work; and an
  invalid approval process holds saves where today it is silently disabled (decision 13).

## Current state observed

### Skyve

- **Conversations.** Each browser tab is a `WebContext` held server side; changes sit in the conversation until Save.
  This gives preview and human approval almost for free.
- **Values through the view.** `ViewJSONManipulator` (skyve-web) walks the view with each widget's visible and enabled
  state, records which bindings are mutable, and applies posted JSON by binding (`applyJSON`). It is tied to
  SmartClient's request shape. PrimeFaces does the equivalent through JSF.
- **Actions through the view.** `ActionAvailability` refuses an action that the view, as applied to the bean, does not
  offer.
- **Access.** `UserAccess` vectors from menus, roles, routes and views stop forced browsing (`EXT.checkAccess`).
- **REST.** `RestService` (`/rest/api/...`) offers document CRUD and queries. It is forbidden by default, and its
  write routes check no document permissions.
- **SAIL.** About 60 step types (navigation, data entry, actions, grids, lookups, captures, assertions). The executors
  drive a browser. There is no loop or branch. The recorder writes SAIL from a user's session.
- **Behaviours.** Metadata actions in a document's `actions` package: `if` (with `then` and `else`), `set`, `invoke`,
  `invokeStatic`, run against one bean with Skyve's expression evaluator. Lightly used: six action files in this
  repository. `bizlet.xml` already carries documentation for the Bizlet class.
- **Run-as precedents.** A job schedule has a required `runAs` user. `SuperUser` is used for system work.
- **Audit.** `admin.Audit` records module, document, bizId, bizKey, operation, timestamp, user and a detail memo. It
  does not record the action or view, and reads are not audited.
- **Sensitivity.** Attributes can declare a `sensitivity` (for example `personal`), which mining can use to redact.
- **Push.** skyve-web has a server-sent events package (`service/sse`), which the cockpit can use to rerender.
- **MCP.** The current specification revision (2026-07-28) is stateless and has no `initialize` handshake. Clients on
  the 2025 revisions still send one. The prototype serves both.
- **Weaknesses phase 1a found, outside the agent code.** `SmartClientListServlet` and `DocumentQueryListModel`
  accept a filter or sort on any binding of the document; `RestService.query` does not call `EXT.checkAccess`. (The
  list servlet does check `canReadDocument`, at `SmartClientListServlet.java:305`; an earlier version of this line said
  it did not.) Not fixed. Two more were fixed in 1a: customer scope had no
  `CR_DC` document permission, so roles merging to it failed sign-in; and the HTTP trace (`trace.http`) logged
  `Authorization` and `Cookie` headers.

### Skyve Flows

Read on 26 November 2026 at `bb327aa`.

- **Two modules, copied into an application.** `skyveFlows` (the workflow) and `behaviour` (an editor).
- **Definitions are rows.** A `Process` is a template tied to a subject document, with a default role and a tree of
  `ProcessActivity`. Activity types: Container (sequential or parallel, all or any), Acknowledgement, Approval (with
  approve and reject branches), Automatic Action, Behaviour, Call Process, Go To Activity, Notification, Template and
  Wait For Exit. Activities have entry and exit conditions, as a condition name or an expression.
- **Instances are rows.** A `Flow` and its `FlowActivity` rows carry status, owner, response, comments and an
  attachment. There is an inbox.
- **It is driven by saves.** `FlowInterceptor.beforeSave` on a registered subject document starts a flow when the entry
  condition holds, or re-evaluates the open flows. Notifications go after the save.
- **The `behaviour` module is a runtime editor for Skyve's behaviour XML.** It builds `if` and `set` statements,
  validates them with `ExpressionEvaluator` against the subject document, stores the XML on the activity
  (`behaviourXml`) and runs it against the subject bean.
- **Automatic steps run as the saving user**, with document scope widened to the customer, and with no check that the
  user may run the action (`action.execute(bean, null)`). A commented-out `actionUser` asks who they should run as.
- **Startup validation exists and fails open.** `ProcessService.reloadCache` validates every process, follows Call
  Process links, and sets `enabled` to false on any that fail, with a log warning.
- **Open flows are not covered.** A stale condition on an open flow throws inside `beforeSave`.
- **Clone** copies a process and its activities, which is most of versioning.
- **Nine tables.** Six documents (`FLOW_Process`, `FLOW_ProcessActivity`, `FLOW_Flow`, `FLOW_FlowActivity`,
  `FLOW_DocumentTemplate`, `FLOW_Settings`) and three collection join tables (an activity's container activities and
  roles to email; a flow activity's sub-flows). The `behaviour` module's documents are not persistent.
- **The definition is rows, not XML.** A process and its activities are four of those tables. Only the behaviour
  inside a Behaviour activity is XML, in the `behaviourXml` memo.
- **Its own to-do list**: expiry, looping, delegation, non-scalar `set`, and re-triggering ("if I unauthorise a
  timesheet, I've just resubmitted it").

## What the prototype showed

The prototype is not product code. It lives in `~/skyve-sail-work/agent-mcp` (`README.md`, `LANGUAGE.md`,
`EVALUATION.md`, `DECISIONS.md`, `workflows/`). It wraps the SAIL SmartClient executor in a long-lived JVM with an MCP
endpoint, and interprets task files made of SAIL steps plus `forEach` and the behaviour-style `if`. It needed no
change to the SAIL harness. It ran against a restore of Apps with its financial data anonymised. Its files call a task
a workflow.

An evaluation agent that had only the tools (no source, no existing SAIL scripts) did this:

| Job | Outcome | Tool calls |
|---|---|---|
| Fill in a week's timesheet step by step, from a text note | Done and checked on screen | 21 |
| The same through a `FillTimesheet` task | Done first time, from the input schema alone | 3 |
| Write an invoicing task from exploring the screens | Done: validated, dry-run, one real run | 24 |
| Six probes of the language's limits | 3 expressible with workarounds, 3 not | 12 |

An `UploadExpenseClaim` task written afterwards also ran first time, with the receipt attached and the server's GST
split read back.

What worked:

- **Tasks pay off**: 3 calls against 21 for the same result.
- **An agent can write a task from the views alone**, which supports the mining idea.
- **The behaviour `if` and a `forEach` over inputs**, with Skyve's expression evaluator, were enough for these jobs.

What did not, and what this plan does about it:

| Gap found | Addressed by |
|---|---|
| `if` cannot see the record: "open the timesheet if it exists, else create it" needed a page-text scrape | The engine evaluates conditions against the conversation's bean |
| Captured values are display text: a numeric compare broke on `19,075.81` | Typed `get` |
| Type coercion on entry: dates, decimals and times typed as display text | Typed `set` |
| No loop over rows on screen | `forEach` over a collection on the bean |
| Lookups picked the first match: a three-letter search chose the wrong customer | `find` returns candidates; `set` takes an identity |
| No clean-up when a step fails; no way to ask the caller; no task calling another | `onFailure`, `ask`, `call` |
| A file input has nowhere to go: the upload step takes a file on the server's classpath | Content inputs in the service layer |
| The observation lacked lookup options, and at first group titles and grid check box values | The observation contract below |
| Failures took up to 120 seconds to surface | No browser waits in the engine |
| Views reopen on the last-used tab; a zoom-only grid needs a select first | Renderer details that the engine does not have |

## Design

### Layers of the agent service

1. **Transports.** MCP over HTTP first; REST with an OpenAPI description when it is needed (decision 18). Both are
   thin.
2. **Tool registry.** A small fixed set of stratum 1 tools, the task catalogue (search, describe, run) and the flow
   inbox. With tasks saved and shared in the database there can be many, so an agent looks a task up and calls it: two
   calls. A site may also surface chosen tasks as tools of their own. Filtered by customer and role.
3. **Policy gate.** Effect class, confirmation policy, rate limits, and the audit of who acted for whom.
4. **Agent service layer.** Discovery, query, the conversation engine and the task runner.
5. **Skyve as it is.** Repository, persistence, conversations, access control, and the process engine.

### Identity

Every execution has a principal, and the audit records three things: whose permissions it used, who or what triggered
it, and through what it ran.

| Case | Runs as | Guard |
|---|---|---|
| A person acts | Themselves | The view |
| An agent acts for a person | That person, or narrower | The view |
| An agent is the actor of an activity in its own right | Roles granted to that agent | The view |
| An automatic step of a runtime-defined process | Roles granted to that process | Document and action permissions on the bean |
| An automatic step of a file-defined process | Trusted, like Bizlet code | None beyond validation on save |

The rule: the view guards whenever something stands in for a person, and plain permission checks apply to
automation, because nobody is looking at a view.

Roles are granted to a process or an agent by someone who may assign roles to users. A process or agent starts with
none.

### The view guard

This is the rule that lets typed operations run off the views.

- **`set`**: find the input widget bound to the binding, in the view as applied to the current bean, for the `agent`
  UX/UI and the principal. Refuse if there is none, or it is invisible or disabled. Otherwise assign the typed value,
  then fire the widget's declared handlers as if the user changed the field and left it: change handlers first, then
  blur handlers. A rerender runs `preRerender` with the binding as its source.
- **`get`**: allowed only for a binding the view shows. An agent cannot read a hidden field.
- **`action`**: `ActionAvailability`, unchanged.
- **Associations**: the bean set must be one the widget's lookup query (with its filter parameters) would offer.
- **Open and navigate**: `EXT.checkAccess`, unchanged.

What the guard cannot reproduce is behaviour that exists only in a client: custom JavaScript, and client-side event
actions that change a widget's state without a server call. Phase 0 must list these for the views it tries.

### Stratum 1 tools

| Group | Operations |
|---|---|
| Discover | describe the system (a short map), describe a document, search metadata |
| Read | query a list (a metadata query or a document's default, with filter, sort and page) |
| Conversation | open (new, or edit by id), observe, set, get, action, zoom in and out, grid row add and remove, find (lookup candidates), save, ok, cancel, delete, answer (a pending question) |
| Flows | my inbox; an activity is then opened and actioned as a conversation like any other view |
| Other | upload and download content, job status |

Every conversation operation returns the observation: title; fields with binding, type, typed value, required and
disabled; lookup and domain options, or how to search them; grids with typed rows, capped; group titles; the available
actions, implicit ones included; messages and errors; any pending question; and, when zoomed in, which row of which
grid is being edited. A compact form leaves out unchanged parts.

### Tasks

A task is a contract with a pluggable implementation.

**Short-lived.** A task finishes within one exchange. It is not promised to be atomic: it may save more than once, and
a failure part-way leaves what was already saved (see `onFailure`).

**Two stores.** A task lives in a metadata file, written by a developer and validated by `generateDomain`, or in the
database, saved by a user and shareable with others. A database task is a runtime definition and is validated like
one (see [Validation of runtime definitions](#validation-of-runtime-definitions)). Sharing is safe because a task has
no rights of its own: whoever runs it, it runs as them, through the view guard. Saved tasks have a namespace of their
own, so one cannot mask a system task of the same name; an administrator can override a system task deliberately
(decision 43).

**Who runs it.** An agent, through the task catalogue. A person, through a generic UI generated from the contract,
which asks for every input up front. The system, as the implementation of an activity in a process.

**The contract** declares: a description and examples written for an agent; typed inputs and outputs, bound to document
attributes so that the schema, enums and domain values are generated; collections of inputs; content (file) inputs;
roles; an effect class (`reads`, `creates`, `updates`, `deletes`, `external`); and a confirmation policy (`none`,
`preview`, `human`). The same contract can sit on an existing action, Java or behaviour, which makes a single-document
job a task with no steps.

**Preview** uses the conversation: the runner returns the pending changes and the caller commits or discards. A task
that saves part-way cannot preview past that point, and must say so.

<a id="statements"></a>
**Statements.** Domain names only (decision 44); the exact names below are settled in the phase 3 plan:

| Statement | Meaning | From |
|---|---|---|
| `open`, `new`, `zoomIn`, `zoomOut`, `save`, `ok`, `cancel`, `delete` | Conversation navigation and lifecycle | SAIL steps |
| `set binding expression` | Typed assignment | Behaviour `set` |
| `get binding variable` | Typed read | SAIL capture |
| `action name` | A view action | SAIL `action`; a process's Automatic Action |
| `find binding search variable` | Lookup candidates; fails or asks when not exactly one | New |
| `if condition` with `then`, `else` | Evaluated against the bean, inputs and variables | Behaviour `if` |
| `forEach` | Over a collection input, or a collection on the bean | New, shared with behaviours |
| `ask` | Return a question to the caller, continue with the answer | Server-side questions |
| `onFailure` | Clean-up steps | New |
| `call` | Run another task | New; a process's Call Process |

`if`, `set` and `forEach` are the behaviour statements. They mean the same in an action file, in a Behaviour activity
of a process and in a task; only the guard differs with the host (decision 16). Behaviour `invoke` and `invokeStatic`
stay out of task steps: a task reaches Java through an action or a class implementation, where permissions apply.

A task does not wait for a person for longer than one exchange. `ask` returns a question to the caller of this
request. Waiting for an approval is an activity in a process.

The expense claim from the prototype, in this form:

```xml
<task name="UploadExpenseClaim" module="cashbook" effect="creates" confirm="preview">
  <description>Makes and submits an expense claim for the signed-in member of staff. ...</description>
  <inputs>
    <input name="receiptDate" document="ExpenseClaim" attribute="receiptDate" />
    <input name="category" document="ExpenseClaim" attribute="category" />   <!-- an identity, from find -->
    <input name="amountIncTax" document="ExpenseClaim" attribute="amountIncTax" />
    <input name="comment" document="ExpenseClaim" attribute="comment" />
    <input name="receipt" type="content" />
  </inputs>
  <steps>
    <new document="ExpenseClaim" />
    <set binding="receiptDate" expression="{el:receiptDate}" />
    <set binding="category" expression="{el:category}" />
    <set binding="amountIncTax" expression="{el:amountIncTax}" />   <!-- fires the blur rerender: the server splits the GST -->
    <set binding="comment" expression="{el:comment}" />
    <if condition="{el:not empty receipt}">
      <then><set binding="attachment" expression="{el:receipt}" /></then>
    </if>
    <get binding="amountTax" variable="tax" />
    <action name="Submit" />
  </steps>
</task>
```

**Relationship to SAIL.** A SAIL `dataEnter` is a `set` whose display text is converted by the attribute's converter.
A browserless SAIL executor can therefore be built on the engine, which gives fast functional tests, and a recorded
SAIL script can be converted to a task draft mechanically. The conversion is one way: a task does not accept SAIL
step names (decision 44), and the converter flags what it cannot carry across, such as a row found by its text.

**Validation.** `generateDomain` validates task files like other metadata: documents, bindings, actions, input types,
and references between tasks.

### Processes

The Skyve Flows model becomes Skyve metadata: a process, its tree of activities, and their conditions, with the same
activity types. What this plan adds or changes:

- **Two stores** (decision 9). A process loads from a metadata file or from the database. The runtime editor reads and
  writes the same model. The same applies to the behaviour inside a Behaviour activity.
- **Resolution by name, database first** (decision 43). A customer's runtime process overrides the file process of the
  same name, as a customer override does for other metadata. It keeps the version of the file it was made from, runs
  with its own role grants and none of the file's trust, and is reported at startup when the file has since changed.
  Flows already started on the file version finish on it.
- **As few tables as possible** (decision 37; the steps below are proposed, for F2). Nine tables can become three: a
  process definition, a flow and a flow activity.
  - *The database store holds the XML.* A runtime process is one row per version holding the same XML a file would,
    as `behaviourXml` does for a behaviour today. The editor's documents become non-persistent, as the behaviour
    editor's already are. The definition goes from four tables (two documents and two join tables) to one.
  - *Sub-flows by parent.* A flow activity already has a parent association, so the sub-flows join table can go, with
    an ordinal for the order.
  - *Settings into `Configuration`.* The settings document is two switches.
  - *Templates into an existing `admin` template document*, if `CommunicationTemplate` or `ReportTemplate` fits a
    Template activity. This one needs reading before it is promised.
  - A flow activity stays a row of its own because the inbox queries it by owner and status.
- **An agent as actor** (decision 10). An activity can be assigned to an agent as it is to a person. The agent sees it
  in its inbox and actions it through the view.
- **An activity implemented by a task** (direction 31). The activity names a task. An agent actor runs it. A human
  actor is shown the task's generic UI, which asks for all the inputs up front, and the task does the rest.
- **Identity of automatic steps** (decision 11), as in [Identity](#identity). Today these run as the saving user with
  no action permission check.
- **Behaviour statements shared with tasks.** A Behaviour activity gains whatever the shared statements gain.

Automatic steps keep running inside the triggering save, as now. A step that calls an outside service should not: it
belongs in a job or an agent-run activity, so that a slow or failing service does not fail the user's save.

<a id="validation-of-runtime-definitions"></a>
### Validation of runtime definitions

A runtime definition (a process, a behaviour or a task saved in the database) names documents, bindings, conditions,
actions and roles, and a deployment can remove any of them. One validator runs at four points (decision 12):

1. **When edited**, as Skyve Flows does now.
2. **In the build, before deploying.** A site's runtime definitions are exported as XML and validated against the new
   metadata. This is what one model in two stores buys: the same validator works on both.
3. **At startup.** The server always starts. An invalid definition is marked invalid with its errors, and the flow
   administrators are told.
4. **When executed.** An open flow that hits an error is parked with the reason. It does not throw into the user's
   save.

**When a process is invalid** (decision 13), it either skips (no flow starts, as today) or holds (a save that would
start or advance it is refused with a clear message). Each process says which. The default is to hold when the process
contains an approval or an acknowledgement, and to skip otherwise: a missed notification is a nuisance, a missed
approval is a control failure.

**Versions.** Once a flow has started from a definition, an edit makes a new version, and open flows finish on theirs.

Validation is against each customer's metadata, since definitions and overrides are both per customer.

### Ontology

An overlay on documents. Generated from metadata: documents, relations, enums, constraints, descriptions, and
lifecycles from process definitions. Hand-authored only for what metadata cannot say:

- **Business meaning**: synonyms ("job" means `Project`), units, what a term means in this business.
- **Lifecycles** that no process describes: status transitions and what triggers them.
- **Rules that live in Java**, recorded in `bizlet.xml` documentation, which already exists for this.
- **Cross-system identity**: this record is that one in another system, reachable through that API or MCP server.
- **Boundaries and capabilities**: where one subsystem ends and another begins, and the nouns and verbs each offers
  to the others.

Mike's note places the ontology mainly with integrated systems (direction 32). Synonyms and state machines can also
help an agent on a single system; the phase 5 measurement decides how far to take it there.

It is served as a short map plus detail on demand, never loaded whole. Three cautions shape it: context is not free; a
stale description is worse than none, so generate and validate it; and a description is not enforcement, so the server
still enforces every rule.

### Mining

Inputs: metadata, a database copy, audits, and recorded SAIL where it exists. Output: draft task, process and ontology
XML for a person to review.

- **Minable**: lifecycles, fields that change together, document sequences such as timesheet then invoice, and who
  approves what.
- **Inferred today**: which action caused a change. Decision 25 fixes this for new data.
- **Evaluation**: replay a drafted task on the database copy and compare with what the audits say happened.
- **Privacy**: redact by `sensitivity` before a model sees a copy. The prototype's rig has a repeatable step that
  anonymises financial data in a restore; it is a model for an application-level tool.
- **Caution**: audits show what people did, workarounds included, not what is allowed.

**On the fly** (direction 30). After an ad hoc request, the user can save what was just done as a task. The engine has
the typed operations of the session; the values that would vary become inputs; the user reviews the result, saves it to
the database and can share it or attach it to an activity of a process. A developer can later promote it to a metadata
file. The prototype did this by hand: `UploadExpenseClaim` was written from the log of a claim made step by step.

### Cockpit

The cockpit's components (direction 26) are AI chat, in-app contextual messaging for teams, notifications and
reminders, and the flow inbox. Since this was first written they have their own plan, [plan_cockpit.md](plan_cockpit.md):
the panel, notifications and reminders, messages and the inbox are built (its phases C0 to C3), and the assistant
(C4) waits on phases 0 to 2 here. What follows is what the assistant needs from this plan.

- **Chat on the user's own conversation.** The agent fills the form the user is looking at, and the user presses Save:
  an ad hoc request ends in a filled-out but unsaved view (direction 27). The server pushes a rerender to the client
  over SSE.
- **Guidance.** The same channel lets an agent walk a user through the system instead of doing the work for them.
- **Save as a task**, as in Mining above.
- **Inbox.** Activities waiting for the user, and for agents they are responsible for.

Skyve is the MCP server; the model is an external service. Which provider comes first is decided when the assistant
is built (decision 45). What is fixed now:

- **A provider interface in Skyve**, selected and configured in the JSON configuration, with the model name as a
  setting. No provider is built into the engine or the agent service.
- **Skyve hosts the loop.** The assistant's endpoint sends the conversation and the tool definitions to the model, runs
  each tool call in-process as the user, and streams the reply. It needs a model API with tool calls and streaming,
  which the model's own vendor or a cloud host such as Azure or AWS Bedrock can provide. A hosted agent service that
  runs the tools itself does not fit, because the tool calls would leave the user's session; such an agent can still
  use Skyve as an MCP client.
- **Several models, user choice, budgets and spend** are set out in
  [plan_assistant_models.md](plan_assistant_models.md), accepted by Mike on 16 December 2026.
- **A rule per customer for what leaves the server.** An observation carries record data, so the rule decides which
  documents and attributes may be sent, with redaction by `sensitivity`.

### Security

- An agent acting for a user has that user's permissions or fewer, never more.
- A runtime-defined process, or an agent in its own right, has only the roles granted to it.
- Record content is untrusted input to an agent. Deletes and external effects need human confirmation whatever the
  agent decides.
- Tokens are scoped, short-lived and revocable. Every write records who acted for whom.
- The transports are off by default and bound to configuration, as `/rest` is.

## Implementation plan

Two tracks. The agent track is phases 0 to 3. The Flows track is F1 to F3. F1 needs nothing from the agent track and
the agent track's phases 0 to 2 need nothing from Flows, so they run side by side. The tracks meet at F2 and F3
(decision 34).

| Order | Phase | Deliverable | Needs | Size |
|---|---|---|---|---|
| First | F1 | Flows in Skyve's `admin` module, working as it does now, to be condensed in F2: the documents of its `skyveFlows` module and of the `behaviour` module that one depends on (the statement editor; not Forms), its Faces pages and tests, on the `skyve12` line; an inbox provider; off by default | The cockpit merged into `skyve12` | Medium |
| Alongside F1 | 0 | Spike: typed, view-guarded operations on one conversation, no browser | Nothing | Small; carries the risk |
| Beside 0 | 1a | Read-only track (decision 17): service layer, MCP transport, token authentication for an agent acting for a user, the agent role, discover and query tools, the audit columns (decision 25) with "acted for" filled | Nothing | Medium |
| | 1b | Engine contracts and the conversation tools over the 1a layer, from the spike's answers | 0, 1a | Medium |
| | 2 | Full operation coverage: grids, zoom, lookups, content, questions; the `agent` UX/UI; browserless SAIL executor | 1b | Large |
| | 3 | Task metadata: XSD, loading from files and the database, validation, runner, preview and commit, the task catalogue, saving a session as a task; behaviour `forEach` | 2 | Medium to large; three sub-phases (decision 108): 3a done, see Phase 3a results |
| Between 3a and 3b | EL gate (done 13 December) | A checking tokenizer, parser and metadata-driven typer in front of EL for agent task expressions and user-entered `{el:}`/`{rtel:}`, warnings over metadata expressions in `generateDomain`, Skyve decimals kept as `Decimal2/5/10` with the gate steering to their methods, `Decimal.compareTo` taking whole numbers and doubles, FreeMarker member access in stored report templates, the PrimeFaces filter race in SAIL, an allow-list of pure temporal, spatial, string and decimal methods (decisions 138 to 152). Its own plan: plan_el_gate.md | 3a | Medium to Large (about 1,100 to 1,400 main lines) |
| After 3 | F2 | Flows condensed and reshaped: the process and behaviour model as Skyve metadata with two stores; process identity and role grants; the four-point validator; hold or skip; parking; versions | F1, 3 | Large |
| | F3 | An agent as the actor of an activity; the inbox as a tool; an activity implemented by a task; the generic UI that lets a person run a task | F2, 1, 3 | Medium to large |
| Later | 4 | Ontology: generated baseline, overlay XML, exposure as resources | 3 | Medium |
| | 5 | Mining tool, the action name and conversation id in audits where phase 1 could not fill them, replay evaluation | 3 | Medium |
| | 6 | The cockpit's assistant (phase C4 of [plan_cockpit.md](plan_cockpit.md)): chat on the user's conversation, guidance, save as a task | 2 | Medium |

**Why F1 first.** The cockpit's inbox is built and has only a kitchen-sink stand-in behind it. Flows gives it real
content and lets Skyve's own team use Flows on real work before it is redesigned.

**Why F2 waits for phase 3.** Phase 3 changes the behaviour language (typed `set`, `forEach`) that a Behaviour
activity uses, and settles how a runtime definition is stored and validated. Reshaping Flows before that would mean
doing it twice.

### Sequencing against the SAIL jar change

The SAIL harness is moving from `skyve-war`'s test tree into a `skyve-sail` jar (`docs/ai/plan_sail_jar.md`, branch
`sail-jar`). The change flows master, then `ee11`, then `skyve12`, then `cockpit`. Read against master on 8 December
2026, it changes the new module, the SAIL tests under `skyve-war`, six poms, some docs, and six product files:
`SailCall`, `Suite` and `Workflow` in skyve-core, `MavenSkyveProject`, `DownloadSAIL` and the recorder's source map.

| Work | Wait for the jar change? | Why |
|---|---|---|
| Phase 0 | No | It works in the view and servlet code of skyve-web and skyve-core, a kitchen-sink fixture and H2 tests, none of which the jar change touches. Its browser comparison uses the prototype's recorded figures, not a SAIL run |
| Phase 1a | No | None of it is SAIL |
| The `<workflow>` to `<scenario>` rename (decision 42) | Yes | It edits `Workflow` and `Suite`, which the jar change also edits, and the harness classes the jar change moves |
| Phase 2's browserless SAIL executor and parity test | Yes | They build on the harness |
| F1 | Not directly | It waits on the cockpit merging into `skyve12` (decision 35), by which time the jar change has arrived |

Phases 0 and 1a branch off `cockpit`, and merge `cockpit` in once the jar change reaches it. The only likely overlap
is `skyve-web/pom.xml` or `skyve-war/pom.xml`, if either phase adds a dependency. A SAIL script written as a
cross-check for phase 0 is written after that merge, against the new package names.

The jar change and the `<scenario>` rename (decisions 42 and 46) reached `cockpit` on 8 December 2026 at
90e4e07813. Phase 0 merged it before its final gate, with no overlap; so the rename is done, and phase 2's
browserless SAIL executor no longer waits on it.

Phase 0 is specified below and can be executed as it stands. Phase 1a has only its row in the table and decision 17:
it needs its own plan, in the format of `docs/ai/plan.md`, before it is built.

### Phase 0: the spike

**Goal.** Show that `open`, `observe`, `set`, `get`, `action`, `save` and `delete` can run against a conversation with
no browser, with the view guard, and give the same result as the browser.

**Where.** A gated endpoint in skyve-web, off by default behind a setting and a role, as the SAIL recorder is. Reuse
`ViewJSONManipulator`'s view walk and apply path where it can be driven without SmartClient's request shape; note
where it cannot.

**Views.** A kitchen-sink fixture with a field whose blur handler rerenders, a conditionally disabled field, a
conditionally invisible field, a lookup and a conditional action. Then Apps' expense claim on the rig, compared with
the prototype's browser run (22.00 entered; 20.00 and 2.00 computed).

The Apps step has a cost the rest does not. Apps is assembled on the Skyve 10 line and runs on WildFly 35; this branch
is Skyve 12 on Jakarta EE 11. Running the claim through the engine needs Apps assembled on this branch's Skyve. So
the fixture also carries a claim-shaped case (an amount whose blur rerender splits the tax by the category's rate,
checked with the same figures), and the Apps step comes last. If assembling Apps on this line turns out to cost more
than the rest of the spike, stop and ask Mike before doing it.

**Questions it must answer.**

1. Can the SmartClient apply path be reused, or must a renderer-neutral core be extracted first?
2. What exactly does a rerender do on the server, and what do client-side event actions do that the engine must
   reproduce or refuse?
3. How does the engine hold and lock a conversation (cache, CSRF token, concurrent requests)?
4. How is an association checked against its lookup query and filter parameters?
5. What does `ActionAvailability` need from "the view as last rendered" when there is no renderer?

**Exit.** The expense claim runs end to end with no browser and matches the browser's result. Each refusal is shown:
a disabled field, an invisible field, a binding not on the view, an action not offered, a record the lookup would not
offer.

### Phase 0 results

Run on 8 December 2026, on branch `agent-phase0` off `cockpit` b6fb1f5b82. The working notes, review reports and gate
output are in `~/skyve-sail-work/agent-phase0/` (outside the repository): `DESIGN.md` (the orchestrator's design,
D1 to D12), `answers-read.md` (questions 1, 3 and 5 with cites), `decisions-engine.md` (the engine's decisions,
questions 2 and 4, and the red evidence), `apps/` (the Apps run). New code is cited by class and method, because its
line numbers move; existing code is cited as it stood at b6fb1f5b82.

**What was built.** It is off by default: a `conversation.engine` setting (false) and an `admin.ConversationEngine`
role with no document privileges, checked before anything else runs. With the setting off, an application differs
only by the role, the servlet mapping and the Spring Security matcher.

- `ViewGuard` (skyve-core, beside `ActionAvailability`). A `NoOpViewVisitor` that finds the input widget for a
  binding in the view as applied to the current bean. It records whether the widget is visible and enabled, its
  focus, change and blur handlers (a lookup's picked and cleared handlers instead), and a lookup's pick and clear
  conditions.
- `ConversationServlet` at `/conversation` (skyve-web), declared in `web.xml` with a Spring Security matcher.
  - Every request is a POST that must carry the session CSRF token.
  - Each conversation has a lock: a second request on a conversation already in use is refused `busy`.
  - It drives only the conversations it opened, at most 100 per session, and checks access again on every
    operation.
- `ConversationEngine` and `ConversationValues`. The operations `open`, `observe`, `set`, `get`, `action`, `save`
  and `delete`, with values typed by attribute type and never coerced from display text.
- `ActionAvailability.isDirectlyReachable`, a new method that counts only toolbar, button and link triggers. The
  existing `check` and `checkRow` methods, and their logging, are unchanged.
- The kitchen-sink fixture `AgentFixture` and `AgentFixtureCategory`, with the claim-shaped case.

`ViewJSONManipulator`, `SmartClientEditServlet`, `StateUtil`, the Faces code and the renderers are not changed, so
SmartClient's and PrimeFaces' requests and responses are unchanged.

**The refusals.** Each refusal is a typed answer `{error: {code, message}}`, never a silent skip:

| Code | When |
|---|---|
| `notOnView` | There is no input widget for the binding (also returned for widgets in grids and repeaters) |
| `invisible` | The widget, or a container around it, is invisible |
| `disabled` | The widget is disabled, or a lookup's pick or clear condition is true |
| `actionNotOffered` | The action has no visible, enabled toolbar, button or link trigger |
| `notOffered` | The lookup query with its filter parameters, a combo's or radio's domain, or a dynamic domain with no owner does not offer the value |
| `outOfRange` | The value is outside a spinner's or slider's minimum or maximum |
| `clientOnlyHandler` | The widget has an event action that runs only in the browser (Mike, 8 December) |
| `typeMismatch` | The value has the wrong JSON type or format, or a decimal has too many places (never rounded) |
| `unsupported` | Content, collections and inverses; an association set other than through a lookup |
| `busy`, `conversationEnded`, `badRequest`, `invalid`, `security` | Concurrency, an unknown or foreign conversation, a malformed request, validation at save, permissions |

**The answers.**

1. **Can the SmartClient apply path be reused, or must a renderer-neutral core be extracted first?** Its value
   assignment can be reused; its guard cannot; nothing needs extracting.
   - `ViewJSONManipulator.applyJSON` assigns through `BindUtil.populateProperty(user, bean, binding, value, true)`.
     That method takes typed Java values as they are, so the engine calls it directly.
   - Its idea of "mutable" is looser than "the user can type here now":
     - Event-action targets are recorded as mutable unconditionally, with true overriding false
       (`ViewJSONManipulator` `visitSetDisabledEventAction` and its siblings).
     - Unmutable keys are skipped silently.
     - It assigns any posted bizId without checking a lookup (`WebUtil.findReferencedBean`).
   - `toJSON` produces SmartClient-shaped output with no types, required flags or disabled state.
   - So the guard is a new visitor of about 500 lines (mostly Javadoc and the `ViewVisitor` overrides), not an
     extraction from `ViewJSONManipulator`'s 2,909 lines.
2. **What does a rerender do on the server, and what do client-side event actions do?**
   - **In the browser.** The browser posts every form value with `_source`. If `clientValidation` is true it sends
     nothing while a field is invalid.
   - **On the server, in the edit servlet** (`SmartClientEditServlet.apply`, at b6fb1f5b82):
     - It resolves the create or edit view for the bean.
     - It applies the posted values.
     - It runs `interceptBeforePreRerender`, then `Bizlet.preRerender(source, bean, webContext)`, then
       `interceptAfterPreRerender` (lines 1366 to 1377).
     - It re-renders all the values, runs `postRender`, and commits and caches the conversation.
   - **The engine** runs the same sequence for each of a widget's handlers, for the one binding it set:
     - focus handlers, then the value is assigned, then change and blur handlers;
     - for a lookup, picked or cleared handlers;
     - a `server` handler runs its action, which is how an action reachable only from an event can run.
   - **Client-only event actions.** `setDisabled`, `setInvisible`, `toggleDisabled` and `toggleVisibility` change a
     widget in the browser until the next server answer, and the server never learns of them. The engine refuses a
     `set` on a widget that has one.
   - **Not reproduced:**
     - client validation before a rerender;
     - the browser skipping a blur rerender while a request is pending (the engine always runs both);
     - the click a blur swallowed and replays.
3. **How does the engine hold and lock a conversation?** As the edit servlet does:
   - `StateUtil.getCachedConversation` and `commitAndCacheConversation` use the shared `conversations` cache.
   - Each request gets a deserialised copy of the conversation, bound to the HTTP session id.
   - An error rolls back and does not re-cache, so the cached conversation stays at its last good state.

   The cache itself has no lock: the last put wins. So the servlet keeps a per-conversation lock and refuses a
   concurrent request with `busy` rather than waiting. The lock is single-node.

   CSRF is the session token: every request is a POST, compared in constant time. It is read from the body as
   `_csrf`, as SmartClient sends it; the cockpit uses the `X-CSRF-TOKEN` header. `SmartClientListServlet`'s check is
   package-private, so the two lines are repeated.

   A token-only client (phase 1a) has no HTTP session, so it cannot use these conversations as they stand.
4. **How is an association checked against its lookup query and filter parameters?** Only a `lookupDescription` can
   set an association. The engine:
   - builds the lookup's list model: its model, its query, the reference's query, or the default query, as
     `ViewRenderer.preProcessLookupWidget` chooses;
   - calls `setBean` with the conversation's bean;
   - calls `addParameters(filterParameters, parameters)`, as `SkyveLazyDataModel` does;
   - filters `bizId = candidate` and accepts only if that row comes back.

   The browser path checks none of this: SmartClient substitutes `{binding}` from form values and the list servlet
   trusts the client's criteria. So the engine is stricter than SmartClient.

   Limits:
   - Parameters are read from the server bean.
   - An `{el:...}` parameter value is not supported (500).
   - A model lookup with no filterable document is refused `unsupported`.
   - The lookup's drop-down columns and paging are not considered.

   Combos and radio groups get the same rule against their domain values, which the browser path does not check
   either.
5. **What does `ActionAvailability` need when there is no renderer?** Nothing recorded at render time.
   - `check(user, document, view, uxui, bean, action)` recomputes from the view, the bean's conditions and the UX/UI,
     so the engine calls it with the same view and bean as the guard.
   - It counts an event handler on a visible widget as a trigger, which is right for the renderers but would let an
     agent run an event-only action directly. Hence the new `isDirectlyReachable`.
   - It does not cover ZoomOut, Cancel, Remove, Add, New, Edit, Navigate, Report, Print or rerenders.
   - `check` logs a warning per refusal, so the observation uses the non-logging method.

**Client-side behaviour the engine cannot reproduce**, for the views it drove:

| View | What the engine cannot reproduce |
|---|---|
| AgentFixture | `priority`'s `setDisabled` handler (refused) |
| ConditionsFixture | Most widgets carry client-only handlers (refused); `refreshTimeInSeconds` polling; SmartClient's default slider range, a spinner's step, and a slider's discrete values |
| RerenderFixture | Both the change and the blur rerender run, where a browser may skip the blur |
| Any view | Action `confirm` dialogs are not shown; required fields are checked only at `save`; a bizlet question fails the request (500, rolled back) |
| Apps expense claim | Nothing client-side: no client-only handlers and no custom JavaScript. The receipt upload (`attachment`) is refused `unsupported`, as phase 0 has no content; `customerAgreement` is refused `unsupported` because it is not set through a lookup |

**Apps.** Apps (bizhub f9794c9d5) was assembled on this branch's Skyve in a copy outside both repositories, and run
on WildFly 42 against an anonymised copy of the rig's database. The engine drove the expense claim end to end as the
staff persona:

1. `open` a new claim.
2. `set` the taxi category, then `set` `amountIncTax` to 22.00.
3. The observation showed 20.00 and 2.00, computed by `ExpenseClaimBizlet.preRerender`.
4. `save`, then reopen: 22.00, 20.00 and 2.00, status Draft, the same in the database row.

With the non-GST category, 22.00 gave 22.00 and 0.00.

This matches the prototype's browser run (`~/skyve-sail-work/agent-mcp/logs/mcp.log`, the UploadExpenseClaim run:
22.00 entered; 20.00, 2.00 and Draft read back). That run also uploaded a receipt and submitted, which phase 0
does not do.

Assembling Apps on this line needed one fix to its rewrite recipes and a CDI extension for Swagger on WildFly 42.
They are recorded in the run's FOR-MIKE notes, not in either repository.

**Gates.** On the final merged tree (66a56e11fa, with `cockpit` 90e4e07813 merged in):
- 26,288 unit tests with 0 failures and 0 flakes;
- 0 new Eclipse problems against the base;
- 778 of 782 changed executable lines covered (the other 4 are fail-loudly refusals no fixture can reach, each
  explained in the run's notes);
- one SonarQube issue on changed lines, `java:S6539` on `ViewGuard`, whose dependency count `ViewVisitor` forces.

The run had one combined review per stream and one Opus correctness review of the engine. Those reviews found two
ways around the guard, both fixed and shown red:
- event-only actions run directly through `action`;
- unchecked lookup pick and clear conditions.

They also found unchecked domain values and a decimal-exponent denial of service, both fixed. The three review-miner
reviews then ran on the final diff, and their findings were fixed.

Twelve refusal and behaviour checks, the five of the exit criteria among them, were shown failing with their check
removed on the final tree.

**Recommendation: build phase 1b as planned. Do not extract a renderer-neutral core first.** The engine needed no
change to any renderer, and the guard is small and separate. Phase 1b should start from these points:

- **The observation is not yet fit for a model.** It lacks widget labels, help text, enum and domain options, a
  `find` for lookup candidates, group titles and grids. These are 1b's first items (decision 51). Decimals come back
  as `20.0`; 1b writes them at the type's scale, with Skyve's type names on the wire (decision 50). Phase 1a did
  this already: `AgentValues` writes every decimal at its type's scale (a decimal10 zero as `0.0000000000`, not
  `0E-10`), and an agent principal's key is `token:<bizId>`.
- **Identity and the cache.** Conversations are bound to an HTTP session and its CSRF token, and they share the
  browser's `conversations` cache, where an agent opening at speed can push browser users' conversations out. The
  100-conversation cap bounds only the session's list. Decisions 48 and 49 move agent conversations to an Ehcache of
  their own, keyed by the principal.
- **Three deciders of visible and enabled.** `ViewGuard`, `ViewJSONManipulator` and Faces each decide visible and
  enabled. Phase 2's parity test is what keeps them in step.
- **Unsupported operations to add:**
  - questions (a bizlet `ask` answers 500 today; decision 56);
  - action confirmations (decision 52);
  - zoom, grids and content;
  - browser-only event actions, emulated in phase 2 (decision 53);
  - the `agent` UX/UI (decision 54; today the UX/UI comes from the session, as in the browser).
- **Clusters** need sticky sessions (decision 55); the per-conversation lock is in-process.
- `delete` answers `{"deleted": true}`, not an observation.
- Messages, growls and exception texts are returned as plain text (`OWASP.messageText`); the engine's own refusal
  texts are plain already.

### Phase 1a results

Phase 1a was built on branch `agent-1a` on 9 December 2026, to [plan_agent_mcp_1a.md](plan_agent_mcp_1a.md), whose
"AI validation results" give the evidence. Every item of its acceptance checklist is met. Two are met differently:
user scope is proven on a list other than `admin.Contact`, and the rollback with a substitute service.

What exists now:
- `<agentRoles>` in the customer file and the shipped `admin.AgentUser` role. Off by default.
- `admin.AgentToken`: a user issues their own opaque bearer tokens (`skyve_` plus 43 characters, SHA-256 stored,
  1 to 90 days, at most 10 live). The user or a security administrator revokes them. A token is never changed after
  issue, and deleting a user, or changing or resetting their password, revokes theirs.
- The protocol-neutral `org.skyve.agent.AgentService`, reached through `EXT.getAgentService()`, with
  `DefaultAgentService`:
  - `authenticate` with an in-memory limit of 120 requests a minute per token and node;
  - a gate that runs each tool as the token's user;
  - the read tools `describeSystem`, `describeDocument`, `searchMetadata` and `query`, which see what the user can
    see and nothing more, checked row for row against `SmartClientListServlet`.
- `McpServlet` at `/mcp`: MCP's Streamable HTTP for the 2026-07-28 revision and the 2025 ones. It runs on its own
  stateless Spring chain, with no session, and every request is rolled back.
- `ADM_Audit.actedBy`, `actionName` and `conversationId`. They stay empty in 1a, because nothing an agent does is
  saved.

It works with the official MCP SDK clients, the MCP Inspector and Claude Code against a deployed server. A tool call
costs about 9 ms beyond the tool itself, which is mostly loading the user.

For phase 1b, beyond the points above under Phase 0 results:
- the engine needs a web context with no HTTP session for token clients;
- decision 55's sticky sessions do not reach a client with no cookie;
- `SuperUser(User)` drops `actedBy`;
- a `write` scope needs the token's scope column widened;
- the audit grids should show `actedBy` once agents write.

Phase 1b's plan is [plan_agent_mcp_1b.md](plan_agent_mcp_1b.md) (decisions 66 to 76).

### Phase 1b results

Phase 1b was built on branch `agent-1b` on 9 December 2026, to [plan_agent_mcp_1b.md](plan_agent_mcp_1b.md), whose "AI
validation results" give the evidence. Every item of its acceptance checklist is met. Four are met differently: no test
asserts that a conversation tool over `/mcp` makes no session (the web context has none, and 1a's test covers a tool
call); a record changed by someone else is refused `invalid` before the person is asked, and `confirmationExpired` if it
changes after, not with the optimistic lock's text; Approve writes no audit row of its own, so a claim approved then
saved is recorded as `Save`; the audit list's `actedBy` was read through `query`, with no browser test. The final tree
passed 26,563 tests with no failure or flake, 1,221 of 1,224 changed lines are covered (the other 3 fail loudly on what
the metadata cannot produce), ECJ has 0 new problems and Sonar 0 on changed lines. All 98 refusal checks were shown
red; 3 of the shared counter's checks first stayed green, and a last round added their tests.

What exists now:
- **The write scope.** A token is issued `read` or `write` (default `read`; `write` includes `read`), the scope fixed
  once the token is saved. The column is `varchar(5)`. A `read` token lists the four read tools; a `write` token lists
  13.
- **Nine conversation tools** over the agent service, behind phase 0's engine moved into
  `org.skyve.impl.web.service.agent`: `open`, `observe`, `set` (one binding, or an ordered list of up to 50 applied
  all or nothing), `get`, `action`, `find`, `save`, `cancel`, `delete`. The observation carries labels, help, group
  titles, enum and domain options, a lookup's description and each action's confirm text. `find` lists what a lookup
  offers, with its filter parameters, as the browser's lookup does.
- **The agent cache and store.** A required `state.agentConversations` section in skyve.json (Skyve ships 1,000
  entries on heap, 30 minutes idle), a store that owns each conversation by the token, forgets the oldest of 20 per
  token, locks per conversation (`busy`) and answers an unknown, expired or other token's conversation
  `conversationEnded`. `AgentWebContext` has no HTTP session and puts the conversation in the agent cache, never the
  browser's, even after a bizlet calls `cacheConversationAndCycleTransaction`. A conversation runs on its own
  persistence and a call holds one connection. The existing `evictCron` job evicts the cache.
- **No more than the user.** `secret` attributes are never observed, set or got (`notOnView`), and `admin.AgentToken`
  cannot be opened. An agent's views are selected with the UX/UI name `agent` (falling back to the generic view), and
  access is checked in any UX/UI.
- **Confirmation.** A view action's `confirm` (and Save's) needs `confirmed: true`. `delete` also needs a person:
  a client that offers MCP form elicitation (modern era) is asked through `input_required`, with a single-use state
  held 5 minutes and bound to the token, the conversation and the stored record; any other client is refused
  `humanConfirmationRequired` with no id, and the person deletes in the UI. A decline answers `humanDeclined`.
- **The throttle and the rate key.** The 120-a-minute limit is per user. After 20 failed token lookups in a minute from
  one address, `/mcp` answers 429 before the database is read, counting at most 50,000 addresses. Both use one
  `FixedWindowCounter`, in memory per node.
- **The audit.** `actionName` (the action's class name, `Save` or `Delete`) and `conversationId` are filled on agent
  writes through a transient audit context on the persistence; `actedBy` survives `SuperUser`; `qAudits` and the
  archived-audit grid show `actedBy`.
- **`/conversation` is retired**, with `conversation.engine`, `admin.ConversationEngine` and `ConversationRefusal`;
  its tests run through `AgentService.call` and `McpServlet`.

It works with the official MCP SDK clients (2.5.0 for 2026-07-28 with form elicitation, 1.32.2 for 2025-11-25), the
MCP Inspector 2.18.0 and Claude Code 2.1.339 against a deployed server (WildFly 41.0.1, H2): Claude Code made an
expense claim, approved it and saved it in 11 turns for US$0.11, and declined the delete's form itself when run
headless. A `set` over HTTP costs P50 9.8 ms and P95 15.9 ms with the machine busy; 240 calls to 8
conversations, in waves of 8 at once, with a pool of 4 connections all succeeded.

What phase 2 inherits:
- grids, repeaters, zoom, lookup edit and add, content, questions and background tasks, all still refused
  (`unsupported` or `notOnView`);
- the `agent` UX/UI router entry and per-UX/UI access, so that a site can withhold views (decision 67 used the name
  only);
- the Opus review's note (FOR-MIKE 5): only `delete` waits for a person, and a custom action needs only `confirmed`.
  Truncate and Truncate Audit Log (desktop view only) and Restore and Delete Backup (they need a grid selection) are out
  of an agent's reach in 1b by accident. Once grids and the `agent` UX/UI land, they become reachable with
  `confirmed: true` alone, so phase 2 decides before grids ship: withhold those views from the `agent` UX/UI, or mark
  actions with an effect class that needs a person (decision 52);
- the Control Panel's cache list does not show the agent cache, and the principal-key index of a token that is no
  longer used stays in memory (at most 20 entries per key);
- a form answer guards against the model's mistakes and prompt injection, not a client that lies; URL-mode
  elicitation or confirmation in the person's own browser (phase 6) is the stronger path;
- not run: a cluster, a database other than H2, an interactive client answering a form.

Phase 2's plan is [plan_agent_mcp_2.md](plan_agent_mcp_2.md) (decisions 77 to 91).

### Phase 2a results

Phase 2a ("Rows and zoom") was built on branch `agent-2` on 9 and 10 December 2026, to
[plan_agent_mcp_2.md](plan_agent_mcp_2.md), whose "AI validation results" give the evidence. Every item of its 2a
acceptance checklist is met; the notes there say where one is met differently. The final tree passed 26,785 tests with no failure or flake; 2,687 of 2,699 changed lines are covered (the other 12 are defensive or need a test seam), ECJ has 0 new problems and Sonar 0 on changed lines (Java and JavaScript). Every refusal check was shown red on the final tree, apart from one the shared `WebUtil.addNewElement` refuses first; four engine fix rounds after the phase-gate reviews closed two blockers of the Opus review and two that its re-checks found in the fixes.

What exists now:
- **An agent policy on every server action** (skyve-core): `ServerSideAction.getAgentPolicy()` returns `allow`, `human`
  or `never` (default `allow`; it replaced the `@AgentPolicy` annotation after the phase gate, FOR-MIKE 7), and a
  metadata action declares `agentPolicy` on its behaviour `<action>`. `never` answers `notForAgents`
  wherever an agent reaches the action, before anything runs; `human` holds the call for a person. 35 admin actions are
  `human` (among them Restore, Backup, Run Job Now and the password and activation actions) and 15 `never` (among them
  Truncate, Truncate Audit Log, Test Query and Bulk Document Action); a test fails when an admin server-side action is
  neither tagged nor listed as reviewed. An untagged action needs only the 1b rules. Each `actions` entry in an
  observation carries its `policy`.
- **The guard's grids and zoom.** `ViewGuard` records each data grid, data repeater, list grid, list repeater and tree
  grid with what it offers (add, zoom, edit, remove, select) as the browsers decide it, its columns and inline cell
  rules, the lookups' Edit and New, and the zoomIn widgets; `ActionAvailability` gains the frame actions (OK, Cancel,
  ZoomOut, Remove).
- **Seven conversation tools** (`zoomIn`, `zoomOut`, `add`, `remove`, `select`, `rows`, `ok`; a write token lists 20)
  over frames on `AgentWebContext`: a grid row, an association, a lookup's Edit or New, and a list grid's row. Each
  check runs before anything changes; grid rights follow the browsers (a cell needs update on the row's document, a
  remove delete on it, the parent's update only at save). Inline grid columns list their `options`. `rows` pages a
  collection or a list grid's model, built only by the engine from the grid's model or query and the bean's
  parameters. New refusal codes: `zoomedIn`, `notZoomedIn`, `notForAgents`.
- **The generalised hold.** 1b's delete hold now covers any operation that reaches a `human` action: it is raised
  before any handler or action of the call runs, titled from the record as the call's own values leave it, counts the
  runs it will make, and is bound to the tool, a SHA-256 digest of the canonical arguments, the record and its lock,
  the conversation and 5 minutes, single use. A client with form elicitation asks the person; any other is refused
  `humanConfirmationRequired`.
- **A list grid that continues the conversation** opens its record as a record of its own, as SmartClient does, only
  while the conversation has no unsaved changes; leaving it clears the session and reads the records below again.
- **The SAIL engine executor** (`org.skyve.sail.engine.SailEngineExecutor`) runs SAIL scripts in-process on H2
  through the agent service; skyve-war's `util.AbstractEngineSail` runs a script file. On the kitchen-sink scripts
  PrimeFaces passes 469 of 838 steps and SmartClient 275 of 436; every other step is named with its reason. (After
  the phase gate a step's `confirm="false"` fails when nothing is held, as in a browser: 433 and 269.)
- **SmartClient fixes (P15)** on branch `cockpit-p15-fixes` (merged into `agent-2`): four `editView.js` regressions of
  #231 in event handlers and the lookup's New and Edit. After the phase gate (FOR-MIKE 1, 2, 3, 15 of 2a): a data
  grid row's Zoom Out sends the grid as the rerender source again; a lookup's handlers run only when that lookup's
  own Edit or New opened the view (a zoomIn runs none); admin views' i18n keys are all in the English bundle, with a
  test.

It works with the official MCP SDK clients (2.5.0 for 2026-07-28 with form elicitation, 1.32.2 for 2025-11-25), the
MCP Inspector 2.18.0 (`--strict`: 0 errors, 19 warnings, all of 1b's "type is an array" kind) and Claude Code 2.1.340
headless against a deployed server (WildFly 41.0.1, H2, access control on): Claude Code made a three-line order in 9
turns, and declined Restore's form itself; through the TS SDK a person declined Restore, then accepted it for a backup
made in the same run.

What 2b inherits:
- the handler routine, the hold and the frames as they are now (see 2b's kick-off for the seams);
- `ConversationEngine` is about 4,000 lines; 2b adds three streams' work to it, so splitting the policy and hold code
  out first is cheap;
- the known limits: a value refusal that only a handler's effect would cause is found on the confirmed call; leaving
  a list-row frame loses values the records below held only in memory; an agent that edits the record below through a
  list-row frame can leave it only by `ok`; an action reached only on a bean an earlier action in the same list put in
  place is checked for the user's right when it runs, after the person was asked;
- FOR-MIKE items 1 to 20 of the 2a run (among them the SmartClient grid zoom-out that no longer sends `_s`, and a
  read-only document changed through a zoomIn and the parent's save in both browsers and the engine).

### Phase 2b results

Phase 2b ("Questions, content, client events, the `agent` UX/UI") was built on branch `agent-2` on 10 December 2026,
to [plan_agent_mcp_2.md](plan_agent_mcp_2.md), whose "AI validation results" give the evidence. Every item of its 2b
acceptance checklist is met; the notes there say where one is met only in H2.

The final tree:
- passed 26,924 tests with no failure or flake;
- covers 1,607 of 1,610 changed lines (the other 3 cannot be reached);
- has 0 new ECJ problems, and 0 Sonar issues on changed lines in Java and JavaScript (apart from one INFO on a whole
  file that predates 2b);
- shows every refusal check red when it is removed.

Four engine fix rounds after the phase-gate reviews were each re-checked by the Opus reviewer with probes. The last
re-check closed with no finding.

What exists now:
- **Bizlet questions** for agents (decision 56).
  - The engine marks its mutating operations askable. A question rolls the call back and is held on the cached
    conversation as the hold is: bound to the principal, the conversation, the record's lock and 5 minutes. A call
    that asks answers `questionPending` with a typed `org.skyve.agent.AgentQuestion` (`AgentAnswer.question()`).
  - The agent answers through the new `answer` tool, which replays the stored call with the answers so far.
  - Over MCP, a client with form elicitation shows the person a one-field form; a decline answers `humanDeclined` and
    nothing runs.
  - A question in `open`, in `postRender` or after the conversation's commit still fails loudly, as does a `human`
    hold reached after the commit.
  - The SAIL engine executor answers a question from a step's `confirm`, as the browsers do.
- **Content fields** (P8).
  - The observation shows `{fileName, contentType, size}`, never the bytes, and `set` null clears the field.
  - `attach` stores a base64 file through the checks the browser upload makes, now shared in
    `org.skyve.impl.web.content.UploadChecks`: size, file name, media kind and content access. Like the browser's
    upload, it needs no right to save the record (FOR-MIKE-2b 13), and it refuses signatures.
  - `download` sends an image block only for bytes that carry the format's signature, text decoded in its declared
    charset as resource text, and anything else as a blob, capped at 1 MiB.
  - `/mcp` checks the token before it reads the body, and a `write` token may send up to the upload limit. On a stock
    WildFly, `max-post-size` caps a file at about 7.8 MB; the docs say how to raise it.
  - Download, report, BizPort and upload actions and background tasks stay refused, with a message that names the
    kind.
- **Client-only event actions** emulated per frame (decision 53, confirmed: match SmartClient exactly).
  - `setDisabled`, `setInvisible`, `toggleDisabled` and `toggleVisibility` act on a record of overrides, with
    conditions as of the last server answer, and the record is cleared at each server answer.
  - The observation lists the record as `clientOverrides`.
  - An override stands in for the widget's own condition. A `<server>` handler on a widget that only an override
    shows is refused `actionNotOffered`.
- **The `agent` UX/UI** (decisions 19 and 54).
  - Admin's router has an `agent` entry, and access is checked for `agent` on the read and write sides, content
    included.
  - `describeSystem` drops a module with nothing for agents.
  - Admin's menu names `agent` wherever it names `external`, so desktop-only items are refused to agents.
- **The remaining widgets.**
  - `listMembership` and `checkMembership` are set with bizIds checked against the candidates, at most 500 of them,
    and the user must be able to read them.
  - Geometry is set and read as WKT.
  - Progress bars, blurbs, labels and links appear read-only in the observation as `display`.
- **23 tools** for a `write` token: 2b added `answer`, `attach` and `download`.
- **The SAIL engine executor** maps `<upload binding file>` to `attach`. On the kitchen-sink scripts PrimeFaces passes
  447 of 838 steps and SmartClient 281 of 436; every other step is named with its reason.

It works with the official MCP SDK clients (2.5.0 with form elicitation, 1.32.2), the MCP Inspector (`--strict`: 0
errors, 21 warnings, all "type is an array") and Claude Code 2.1.340 headless against a deployed server (WildFly
41.0.1, H2, access control on):
- a person and the agent each answered every `DialogsFixture` question;
- a receipt image went in and came back byte for byte;
- Claude Code attached and downloaded the image, and declined a question's form itself.

What 2c inherits (`/Users/mike/skyve-sail-work/agent-2/KICKOFF-2c.md` has the detail):
- the executor's question, hold and upload mappings, and the kitchen-sink tables as the start of layer 1;
- these known limits:
  - a question during `attach` keeps the file's base64 in the replay until it is answered;
  - SmartClient checks a handler before it applies the values, and the engine after its trial pass;
  - one call that reveals a widget by a client-only action and then uses its `human` handler is refused (two calls
    work);
  - `get` of an `inverseOne` answers `unsupported`;
- leads: list grids and `find` check only `canReadDocument`, not a query's aggregate access; `DefaultAgentService`'s
  question state machine could become a class of its own;
- FOR-MIKE items 1 to 14 of the 2b run, all answered: after the close, Mike dropped `attach`'s save right (13), and
  left the single-call limit as it is (14); 11 and 12 are SmartClient follow-ups for the cockpit.

### Phase 2c results

Phase 2c ("The executor and parity") was built on branch `agent-2` on 10 and 11 December 2026, to
[plan_agent_mcp_2.md](plan_agent_mcp_2.md), whose "AI validation results" give the evidence. Every item of its 2c
acceptance checklist is met; the programme tick is given with its scope (FOR-MIKE-2c 12). **Phase 2 is closed.**

What exists now:
- **The SAIL engine executor** in `skyve-sail` runs the SAIL steps that have a meaning without a browser, through the
  conversation engine in H2: display text turned into typed values and back, list grid steps through `query` and
  `rows`, questions and holds answered as the browsers do, and `switchMode` passing as a step that changes nothing.
  Browser-only calls and steps are reported not supported, with the reason.
- **Layer 1 parity** in the unit build. The kitchen-sink and converters suites and admin members 02, 03, 08 and 11 run
  through the engine, each against a `KnownDifferences` table that names every step that does not pass, with its reason.
  The converters scripts pass except PrimeFaces' numbers script (6 failed steps). Admin 03, 08 and 11 pass only a
  fifth to a third of their steps, because most are browser-only or follow a desktop-only step.
- **Layer 2 parity** in the SAIL gate: `McpAgentEndpoint` drives the engine leg over `/mcp` on a deployed server inside
  a backup bracket, and the audit rows of the browser and engine legs are normalised and compared for four members
  (converters dates, the kitchen-sink scenario, admin 02 in PrimeFaces and in SmartClient). The accepted differences are
  the check box renderer difference, SmartClient's HTML editor wrap and the generated contact. It cannot see
  associations or content bytes.
- **The engine gaps** Mike asked to fix: day columns filter by the whole day, `select` with no row deselects, and
  `query` reads a list model on the user's menu.
- **Disabled actions** are listed with `disabled: true` and refused `disabled`; the listing is filtered by
  `ViewActionPrivileges`; Cancel always runs.
- **The rate-limit setting** `agent.requestsPerMinute` in `skyve.json`.
- **`describeSystem`** lists menu edit items and list models; **`AgentToolNames`** holds the tool and argument names the
  executor and endpoint share. Still 23 tools for a `write` token.

Gate: the final tree (138dff6956) passed 27,061 tests with no failure or flake, covers all 1,765 changed executable
lines, and has 0 new ECJ problems and 0 Sonar issues on changed lines in Java and JavaScript. The browser SAIL suites (kitchen sink PrimeFaces and SmartClient, both suites, the scenario, the
admin suite and the converters suite) are all green, the kitchen sink again on the final head; the four layer 2 ITs are
green; and the real-client recheck (SDK 2.x and 1.x, Inspector, Claude Code) found one defect, `query` of a model only a
view shows, which is fixed.

Not verified: an unprivileged action over MCP, an unreadable model, and a disabled `ZoomOut` on a deployed view; admin
03, 08 and 11 are mostly not run through the engine.

FOR-MIKE-2c 11 to 16 are decisions 102 to 107 (see the decisions above); 102 was built after the phase 2 merge
(stream 2c-tabs). Phase 3 (task metadata) is next, with its own plan:
[plan_agent_mcp_3.md](plan_agent_mcp_3.md) (P1 to P23 answered).

### Phase 3a results

Sub-phase 3a ("The language and file tasks") was built on branch `agent-3` on 11 and 12 December 2026, to
[plan_agent_mcp_3.md](plan_agent_mcp_3.md), whose "3a AI validation results" give the evidence. Every item of its 3a
acceptance checklist is met, two with their wording corrected to what was decided (the stored save moved to 3b; a
hidden field refused `invisible`, a binding on no widget a validation problem), and the programme item on
`generateDomain` is ticked for task and behaviour action files.

What exists now:
- **Task files** in `modules/<module>/tasks/<Name>.xml` (and customer overrides), `task.xsd` in both schema copies, the
  JAXB model, the repository path through every repository with default task methods, and `StatementHost` shared by
  task and behaviour statements; **behaviour `forEach`** with its `max`.
- **The restricted task expressions**: inputs, variables and the view's fields as `bean`, no methods, classes,
  lambdas, `;`, `user` or `stash`; decimal literals and `Double` results refused; a binary fraction part way through an
  expression caught by a scale check (decision 137).
- **The validator in `generateDomain`**: every task and behaviour action file of every module, with every problem
  listed; a task is held to the agent view and to the runner's own reading of literals.
- **The runner** for straight-through runs (every statement but the waits), `call`, `fail`, `onFailure`, Java tasks
  through `TaskContext.call`, the budget settings under `agent.task` (seven, `maxStatements` included), and `saved` on
  every answer. A called task never sees its caller's records.
- **`searchTasks`, `describeTask` and `runTask`** (26 tools for a `write` token), `describeSystem`'s `tasks`, and
  `x-skyve` in `describeTask`'s schemas.
- **`ADM_Audit.taskRun`** on every write of a task run.
- Kitchen-sink fixture tasks and the claim task on `kitchensink.AgentFixture`.

Gate: the final code (6a02b35be9) passed the whole suite (27,402 tests; two timing tests made robust to load), 0 new
ECJ problems, no Sonar issue on changed lines beyond three INFO notes, 4,345 of 4,390 changed lines covered with the
rest justified; every refusal red on the final tree; the browser SAIL suites green; and a real-client run with writes
in which Claude Code made a claim from a plain-words prompt in three calls. Three fix rounds after the phase-gate
reviews, each closed by an Opus re-check, fixed among others a called task's cleanup acting on its caller's record.

Not verified: a run that really reaches `maxSeconds` (shown with a past deadline), `x-skyve` in a `tools/list` schema
(3c), the audit of an `answer`-resumed request or a commit after a preview (3b), and the `taskRun` column's DDL on
PostgreSQL, SQL Server and MySQL (generated, run on H2 only).

FOR-MIKE-3a 1 to 7 are decisions 131 to 137; FOR-MIKE-3a 8 is decision 164. **Next: the EL gate run**
(decisions 138 to 152), with its own plan (plan_el_gate.md), then 3b.

### EL gate results

The EL gate run (decisions 138 to 159) was built on branch `el-gate` on 12 and 13 December 2026 and merged into
`agent-3`; [plan_el_gate.md](plan_el_gate.md) gives the evidence in "EL gate AI validation results". Every item of its
checklist is met.

What exists now:
- **The gate** (`org.skyve.impl.bind.gate`): Skyve's own tokenizer, parser and metadata-driven typer for a strict
  subset of EL 6, in front of EL for agent task expressions and every user-entered `{el:}` and `{rtel:}`. It refuses
  with the line, column, rule and, where it can, a re-checked fix. Metadata keeps full EL; `generateDomain` and the
  startup validation print its wrong-answer warnings (none today in skyve-war or Apps).
- **Decimals** stay `Decimal2/5/10` in EL and in tasks; the gate refuses operators on them and steers to their methods
  (`bean.amount.multiply(newDecimal2FromString('0.1'))`); `Decimal.compareTo` and `lessThan` and the rest take whole
  numbers, doubles and floats.
- **Functions**: `today`, `now`, `format`, six time-between functions, `size`, `sum`, `min`, `max`,
  `count(list, 'condition')` and the decimal and temporal conversions, in every mode; an allow-list of pure text,
  temporal, spatial and decimal methods, plus methods an application registers (`AllowedMethods`).
- **The guide**: `describeSystem`'s `expressions` (with `expressionLists` for the full lists) and the resource
  `skyve://expressions`.
- **The scan job**: refused stored rows listed once after an upgrade and on demand from the Control Panel.
- **FreeMarker member access** in stored report templates: getters and the gate's values only.
- **The startup self-test** of the server's EL, and the PrimeFaces filter race fixed in SAIL.

Gate: the final code (1f8bc2692e) passed the whole suite (27,739 tests; one concurrency test fails under heavy load
only), 0 new ECJ problems, no Sonar issue on changed lines beyond five INFO notes, 5,000 of 5,001 changed lines covered;
every refusal red on the final tree; the admin and converters SAIL suites green; real clients with writes, including
Claude Code writing a right decimal expression first time from plain words. In the benchmark, right answers rose from
16 to 44 of 80 runs (52 counting cents as right), and runs that saved an expression which then failed at export fell
from 12 to 2.

FOR-MIKE 1 to 7 are decisions 153 to 159; 8 to 10 are decisions 160 to 162. Mike's rework on 13 December (refusals
name their rule, decision 163; truer division-by-zero wording; the stored-template scan's edge forms; the guide's
Decimal2 sentence) is merged and gated; its code ends at df33b6acaf. **Next: 3b**, from
`~/skyve-sail-work/agent-3/KICKOFF-3b.md`.

### Phase 3b results

Sub-phase 3b ("Waits, preview and saved tasks") was built on branch `agent-3` on 15 and 16 December 2026, to
[plan_agent_mcp_3.md](plan_agent_mcp_3.md), whose "3b AI validation results" give the evidence. Every item of its 3b
acceptance checklist is met, one with its wording corrected to what is built (a user without create is refused at the
save with no row written; a hidden field is refused `invisible`). The programme item on a site's exported definitions
failing the build on a removed binding is ticked for tasks; the one on a task saved from a session running for another
user with that user's permissions is shown for a saved and shared task, its saving from a session being 3c's.

What exists now:
- **Waits.** A run can stop for an `ask` (labelled options; the agent answers through `answer` with the run's id, or a
  person through an MCP form with titled choices), for a `find` with several candidates, for a person's confirmation
  of the whole run (`confirm="human"`: the pending changes, confirm texts and `human` actions it may meet, scoped by
  operation and count, each delete asked with its record, bound to the run's conversations), and for a preview
  (`confirm="preview"`) that `endTask {commit}` saves with the caller's edits or discards. Inner waits carry the
  runner's ids only. A key holds at most 2 runs and 10 run conversations.
- **`observe {changes: true}`** and `changes`/`hiddenChanges` on the conversation tools' answers; `endTask` (27 tools for
  a `write` token).
- **Saved tasks**: `admin.StoredDefinition` (an abstract mapped base) and `admin.Task` (`ADM_Task`), validated through
  the EL gate's task mode at save, at startup (a job that marks rows invalid and notifies once per change), at run and
  in the build (`validateStoredDefinitions` over an export); private, shared with users, groups, roles or the customer
  (P16, `Share` held for a person when an agent does it, and the person told whom it shares with); `system` overrides
  by an `AgentAdministrator` (`Override`, held likewise), which an invalid one never falls back from; an agent may not
  change a shared task's definition, re-enable it, or withdraw an override by a plain save.
- **A view action's `agentConfirm`**: the question a person reads when an agent's held action is confirmed, filled only
  from bindings an agent may see.

Gate: the final code (7cd7bf6da9) passed the whole suite (27,899 tests on the code before its last refactor), 0 new
ECJ problems, no Sonar issue on changed lines beyond one INFO note, 2,445 of 2,462 changed lines covered with the rest
justified; every refusal red on the final tree (S5 66, S6 72); the admin SAIL suite green in both clients; and
real-client runs with writes covering every wait, the caps, a retry, and a task saved, shared, overridden and
withdrawn. The Opus correctness review with probes found four bugs after the stream reviews; three re-checks closed
them and what their fixes opened.

Not verified: the startup check marking a row invalid after a real redeployment (H2 only), an eleventh run
conversation from a real client (H2 only), a customer's own `module.xsd`, and `ADM_Task`'s DDL on PostgreSQL, SQL
Server and MySQL.

FOR-MIKE-3b 1 to 10 are decisions 165 to 174 (Mike kept each as built, 16 December); the goal's test hook is 175 and
the four follow-ups, to build before 3c's seam, are 176. **Next: 3c**, from `~/skyve-sail-work/agent-3/KICKOFF-3c.md`,
when Mike says.

### Phase 3c results

Sub-phase 3c ("Save as a task, SAIL conversion, surfaced tasks") was built on branch `agent-3` on 16 and 17 December
2026, to [plan_agent_mcp_3.md](plan_agent_mcp_3.md). Its "3c AI validation results" give the evidence. Every item of
the 3c acceptance checklist is met:
- the prototype's comparison is on kitchen-sink stand-ins, as the item's wording allows (decision 186);
- the programme item "a task that one user saved from a session runs for another user with that user's permissions and
  no more" is ticked: a claim made by hand, drafted, saved and shared, ran for another user with that user's
  permissions on a deployed server.

What exists now:
- **`draftTask`** (28 tools for a `write` token). It drafts task XML from the agent's own recent calls and saves
  nothing. What the session typed becomes inputs, records are found again by their text, and rows of the same shape
  fold into a `forEach`. Another task's run becomes a `<call>`. A step it cannot draft is an `<unresolved>` statement
  that every store refuses. Decisions are listed for the agent and its person to settle.
  - A preview replay of the draft is compared record by record with what the session showed.
  - It is skipped when a view's handler would run a server action or a Java task is called.
- **The agent session log.** It is kept in memory per key: at most 500 calls and 4 Mi characters, forgotten when idle,
  never written anywhere. Personal values are named, never kept. A task's run and a replay take no place in it.
- **The SAIL-to-task converter** (`SailTaskConverter`). A SAIL automation becomes the calls the engine executor makes,
  and its draft. An oracle shows the converted calls equal the executor's over the kitchen-sink and converters suites,
  with every difference and refusal named.
- **Surfaced tasks.** A task file with `surface="tool"` is its own MCP tool, `<module>_<Task>`, with typed input and
  output schemas (no `x-skyve`). It runs in one call, as `runTask` would. Only write tokens of users the catalogue
  shows it to see it, and an administrator's override runs in its place.
- **MCP annotations** on every tool: eleven read-only, the rest additive, destructive or open-world. A surfaced task's
  annotations follow its declared effect, and a `reads` task whose steps run a server action is marked as updating.
- **3b's follow-ups** (decision 176):
  - the share-with list is capped at 100 (and the view's Shared With, which never showed, now does);
  - an owner who cannot use the cockpit is mailed when their task becomes invalid, and named when the mail could not
    be sent;
  - the parse cache sees a write past Skyve;
  - expected refusals log one INFO line.

Gate: the final code (06a15bd40f) passed:
- the whole suite (28,115; two `DocumentNumberConcurrencyH2Test` cases lost to an H2 pool running out under load, as before, and passed alone tests);
- 0 new ECJ problems, and no Sonar issue on changed lines beyond one older INFO note;
- every changed line covered;
- every refusal red on the final tree (follow-ups 39, S7 63, S8 42, S9 40, and S7's later R67 to R86 on its tree);
- browser SAIL green in both clients;
- real-client runs with writes for every deployed checklist point.

The Opus correctness review with probes found four bugs after the stream reviews, and the re-checks closed them. A
false alarm in the draft replay, found by the real-client run, took S7 seven re-check rounds to make exact.

Not verified: the prototype comparison on Apps' own documents, the receipt upload, a converted SAIL part's draft run
end to end, and the session log's budget under many busy keys.

FOR-MIKE-3c 1 to 12 are decisions 177 to 188, confirmed by Mike on 18 December; 177, 181, 182 and 185 ask for work
after the close (a search beside Shared With, a headless converter and Maven goal, a SAIL member for the `rows`
path, and a business-key `find` for a list row picked by its text).

### Phase 3 results

Phase 3 (task metadata) is complete: 3a (task files, the validator and the runner), the EL gate, 3b (waits, preview and
saved tasks) and 3c (drafting, SAIL conversion and surfaced tasks). It was merged into `cockpit` on 17 December 2026.
Every 3a, 3b and 3c acceptance checklist item is met, and the programme checklist's task items are ticked.

Left for later phases:
- the Apps comparison and the Apps upgrade notes (`~/skyve-sail-work/APPS-UPGRADE-TODO.md`);
- the follow-ups listed in each sub-phase's results;
- decisions 177, 181, 182 and 185, built in the 3c answers round (below).

Flows (F1 to F3), processes and the ontology follow under their own plans.

### 3c answers round results

Decisions 177, 181, 182 and 185, which Mike asked on 18 December to be built, were built on 18 and 19 December 2026 in
two streams from `agent-3` b240a81297. Each stream was reviewed, fixed, re-checked and merged into `agent-3` (stream B
at e6c1fce178, stream A at 7a207721ba).
- **A search beside Shared With (177).** A never-stored `Search Names` beside Shared With narrows what `shareTargets`
  lists by name: users and groups in the query, before the cap of 100, and roles in memory. The task's own target
  stays listed. `Share` checks the target as before and ignores the search. A change of Sharing clears both, and an
  agent's `set` of Shared With is checked against the narrowed list.
- **`ConvertSail` and the `convertSail` goal (181).**
  - `org.skyve.sail.engine.ConvertSail <customer> <output> <suite|script|folder>...` boots the repository with CDI and
    an in-memory H2. It reads every script first, writes each part's draft (`NN-<Task>.xml`) and one `report.txt` per
    script, and validates every draft with no unresolved step.
  - It exits 0 when converted, 1 when refused, 2 for usage and 3 when it fails.
  - It refuses a path outside the output folder, a thread with a persistence bound, and a JVM with a session factory
    already built.
  - It closes the persistence, session factory and CDI it built, so a second conversion, or a later goal in the same
    Maven run, works. For that, skyve-ext gains `AbstractHibernatePersistence.Factory` (`isBuilt`, `build`, `close`),
    which changes no existing path.
  - The `convertSail` goal runs it in a project (decision 189), and its success path is tested through the main
    (decision 190).
- **The grid-rows member (182).** `scenario/kitchensink-grid-rows.xml`, in PrimeFaces and in SmartClient, zooms into
  the 55th row of a saved Ordered Grid Fixture (filled by its new `FillRows` action), past the 50 rows an observation
  shows. The oracle compares the converter's `rows` call with the executor's (held to a floor of 4 rows chosen).
- **A business-key find (185).** A list row picked by its text with no filter drafts as a `find` on the document's
  business key, an input, with a `keyFinder` decision: `contains` for a script's row, `equals` for a session's. The
  find is personal when the key is. A key that is not one text attribute stays `<unresolved>`, with the reason. The
  oracle's `LIST_ROW_BY_TEXT` gap is gone, and 66 key finders are held as a floor.

Gate: - **The full gate** on f39e079374 passed:
  - the whole suite (28,168 tests, no failures or flakes);
  - 360 of 367 changed lines covered (the 7 left are `main`'s `System.exit` and the goal's success path and catch,
    decision 190);
  - 0 new ECJ problems;
  - no Sonar issue on changed lines beyond an older file-level INFO note.
- **The browser SAIL suites** are green in both clients: PrimeFaces kitchen sink 8/8, SmartClient 9/9, the kitchen-sink
  suite 6/6 (the grid-rows member included), the scenario, the admin suite (29) and the converters suite (12).
- **Shared With search by hand** in SmartClient and PrimeFaces: the search narrows and widens the list, Share names a
  narrowed target, and a change of Sharing clears both fields.
- **Reviews:** each stream had a combined review, fixes and an Opus re-check. Stream A took four rounds, ending with
  the converter closing the session factory it builds while a later goal can still build one.

Not built (follow-ups):
- The `keyFinder` decision does not name a run's refusal of more than 20 matches.
- The key find could take enum, date and time keys.
- A secret `dataEnter` drafts a `set` whose draft does not validate.
- A suite member whose name differs only in case, on a case-insensitive file system.
- The committed desktop `skyve-min.js` is stale (never rebuilt by a stream; Mike's to rebuild at release).

### Later phases

Each gets its own plan. Notes for them:

- **Phase 2 parity** (done in 2c; see Phase 2c results). Run the same SAIL script through the browser executor and the engine and compare the saved
  beans. This is the regression test that keeps the two paths from drifting.
- **F1 scope.** A move into `admin` (decision 36), with nothing from Forms and no change to how Flows works. Flows is
  two source modules: `skyveFlows` (processes, flows, the inbox, templates and settings: all nine tables) and
  `behaviour` (a non-persistent editor for the `if` and `set` statements of a Behaviour activity, which `skyveFlows`
  references). Read Skyve Flows against the `skyve12` line and list what breaks; move the documents of both, their
  roles and menu items into `admin`, with the one rename (decision 38) and the `FLOW_` table names kept (decision 39); bring the Faces pages and the
  tests across; register the interceptor and the observer; add an
  `InboxProvider` over the flow inbox and call `inboxChanged` when a user's activities change; put it behind a switch
  that is off by default. One change is worth making on the way: send its notifications from the after-commit hook,
  in place of the map the interceptor keeps until `afterPostSave`. Leave the user guide pages and the template
  customisations behind unless they are needed to run it.
- **F2 freedom.** With no installations to protect, F2 can reshape the Skyve Flows model where the metadata form
  wants it different, and need not keep the runtime tables as they are. Its target is as few tables as possible
  (decision 37): see [Processes](#processes).
- **Phase 5 measurement.** One fixed set of jobs on one application, run three ways (stratum 1 only, plus tasks, plus
  ontology), comparing success rate, calls and tokens. Decide how far to take the ontology on that evidence.

## Acceptance checklist

Phase 0:

- [x] The kitchen-sink fixture view is driven end to end through the endpoint by an H2 test, with no browser.
      `ConversationAgentFixtureH2Test`, through the real `ConversationServlet` on H2: open, set, action, save,
      reopen, delete.
- [x] A `set` on a field with a blur rerender runs `preRerender` and the observation shows the computed values.
      22.00 at 10 percent gives 20.00 and 2.00; a category that is not taxable gives 22.00 and 0.00.
- [x] Each of the five refusals in the exit criteria has a test that fails without the guard. All five were shown
      red, with the check patched out, on the final tree (b1f2d09741).
- [x] The Apps expense claim matches the browser run on the rig. Driven through `/conversation` with no browser,
      on WildFly 42 against an anonymised copy: 22.00, 20.00 and 2.00, Draft, saved and reopened, as in the
      prototype's browser run. The receipt and Submit were not part of it (see Phase 0 results).
- [x] The five questions are answered in writing, with the code read cited. See Phase 0 results.
- [x] A recommendation: build phase 1b as planned, or extract a renderer-neutral core first. Build phase 1b as
      planned.

F1:

- [ ] Flows' and behaviour's documents are in `admin`; it generates and compiles, and their tests pass, on the
      `skyve12` line.
- [ ] An application assembled from this Skyve generates and compiles with no Flows module of its own.
- [ ] With the switch off, an application has no Flows menu, interceptor work or tables in use.
- [ ] An approval process on a kitchen-sink document starts on save, and its activity shows in the approver's cockpit
      inbox with the right count.
- [ ] Approving or rejecting it in its view removes it from the inbox and advances the flow.
- [ ] A notification is not sent when the triggering save rolls back.

Programme (each phase's plan refines these):

- [ ] An agent with a user's token can do nothing that user cannot do in the UI.
- [ ] Every write records whose permissions were used, who or what triggered it, and through what it ran.
- [x] Task, process and ontology files that reference a missing document, binding or action fail `generateDomain`.
  *Scope (3a): task files and behaviour action files, in every module and customer override, on every
  `generateDomain` (`DomainGenerator.validate`), with every problem listed. Process files arrive with F2 and ontology
  files with phase 4; each must add its own validation to keep this tick true.*
- [x] The same SAIL script gives the same saved data through the browser and through the engine.
  *Scope (FOR-MIKE-2c 12): layer 1 runs the whole kitchen-sink suite, the converters scripts and admin members 02, 03, 08
  and 11 through the engine, each against a named table of known differences; the converters and kitchen-sink scripts pass
  almost entirely, while admin 03, 08 and 11 pass only a fifth to a third of their steps (the rest are browser-only or not
  run after a desktop-only step). Layer 2 compares the saved audit rows of four members on a deployed server (converters
  dates, the kitchen-sink scenario, admin 02 in PrimeFaces and SmartClient); it cannot see associations or content bytes.*
- [ ] A runtime-defined process with no roles granted cannot run an automatic action or change a record.
- [x] A site's exported runtime definitions are validated in the build, and a removed binding fails it.
  *Scope (3b): stored tasks, through `validateStoredDefinitions` over an `admin.Task` export or a backup; processes and
  ontology definitions when they exist.*
- [ ] An invalid process that contains an approval holds the saves that would start it, with a clear message.
- [ ] An open flow that hits a stale definition is parked with the reason, and the user's save succeeds.
- [ ] An agent completes an activity assigned to it, and the audit shows the agent.
- [x] A task that one user saved from a session runs for another user with that user's permissions and no more.
  *3b showed a saved and shared task running for another user with that user's permissions and no more, each part
  red; saving from a session (`draftTask`) is 3c's, which ticks this item.*
- [ ] A person runs a task through the generic UI, giving every input up front, with the same result as an agent.
- [ ] With the feature not configured, an application behaves exactly as before.

## Better engineering notes

- **Two execution paths.** The engine and the renderers can drift. The parity test in phase 2 is the control; treat a
  parity failure as a defect in one of them.
- **Tool and context size.** Keep stratum 1 to a fixed set of tools. Do not generate a tool per document.
- **MCP is moving.** The 2026-07-28 revision changed the handshake. Keep the transport thin so that a revision costs
  little.
- **Skyve Flows' re-triggering problem** ("if I unauthorise a timesheet, I've just resubmitted it") is a process
  design issue that mining and agents will both run into. It is not solved here.
- **Other runtime content names metadata too**: communication templates, report templates, import definitions,
  snapshots. The four-point validator could later cover them.
- **Prototype findings about SAIL**, separate from this plan: step outcomes are not structured; a `testSuccess` after
  a `login` in another call behaves differently; SmartClient `dataGridZoom` on a non-inline grid needs a select first.
- **Mined definitions are drafts.** They need review, and a replay result, before anyone relies on them.

## AI validation plan

- Phase 0: H2 tests through the real servlets for the fixture view, following `docs/ai/test-patterns.md`; the refusal
  tests shown failing without the guard; the Apps run on the rig compared with the prototype's recorded result.
- Build and test in a mirror of the checkout, not in the shared checkout.
- From phase 1: contract tests for the service layer; the transports tested against a real MCP client and with plain
  HTTP.
- From phase 2: the SAIL parity run on the kitchen-sink and admin suites.
- F1: Skyve Flows' own tests carried across and passing; one process (an approval on a kitchen-sink document) run end
  to end in a deployed server, with the activity appearing in the cockpit's inbox and leaving it when actioned.
- F2: the tests rewritten where the model changes; new tests for role grants, hold and skip, parking and versions,
  each shown failing first.

## User validation suggestions

- Try the prototype: `~/skyve-sail-work/agent-mcp/README.md`. Run `FillTimesheet` and `UploadExpenseClaim`, and edit
  a task file to feel the language.
- After phase 0: watch one claim made with no browser, then try to set a disabled field and a hidden one.
- Read the statement table against two real jobs from Apps that the prototype did not try, and see what is missing.
- Take one real Skyve Flows process, such as a timesheet approval, and walk it through the identity table: who does
  each step run as, and what roles would the process need.
