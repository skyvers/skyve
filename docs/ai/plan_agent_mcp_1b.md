# Plan: Agent phase 1b - Conversation tools over the agent service

9 December 2026. Mike answered P1 to P11 under [Decisions confirmed by Mike](#decisions-confirmed-by-mike-9-december-2026):
every recommendation, except that the `state.agentConversations` section of P6 is required, not optional. They are
decisions 66 to 76 of [plan_agent_mcp.md](plan_agent_mcp.md). Cited notes: `~/skyve-sail-work/agent-1a/1b/research.md`
(R§n below).

## Summary

Phase 1b puts phase 0's conversation engine behind phase 1a's agent service, so that an agent holding a user's token
can open a view, read it, fill it in, run its actions, save and delete over MCP, through the view guard and with that
user's permissions or fewer ([plan_agent_mcp.md](plan_agent_mcp.md), implementation table row 1b: "Engine contracts
and the conversation tools over the 1a layer, from the spike's answers").

| Deliverable | Where |
|---|---|
| A `write` token scope, chosen at issue; conversation tools need it (P3) | skyve-ext contract, admin `AgentToken`, `AgentTokens` |
| The agent's conversations in their own Ehcache, owned by the principal, capped per token, locked per conversation (decisions 48, 49; P6) | skyve-ext caching, skyve-web agent package |
| `AgentWebContext`: a web context with no HTTP session, which keeps itself in the agent cache | skyve-web |
| The engine moved into the agent package and refitted: generic views and any-UX/UI access until phase 2 (P2), no `secret` attribute in or out, `admin.AgentToken` refused (P8), the audit's action name and conversation id | skyve-web, skyve-core `ViewGuard` |
| The observation grown in decision 51's order: labels, help, enum and domain options, `find`, group titles; and each action's confirm text (decision 52) | skyve-core `ViewGuard`, skyve-web |
| Nine conversation tools: `open`, `observe`, `set`, `get`, `action`, `find`, `save`, `cancel`, `delete` (P1; names per decision 64) | skyve-web `AgentTools`, `DefaultAgentService` |
| Confirmation: `confirmed: true` for a view action's `confirm` (decision 52, settled); human confirmation for `delete`, with MCP form elicitation where the client offers it (P4) | skyve-ext contract, skyve-web, `McpServlet` |
| Audit: `actionName` and `conversationId` filled on agent writes; `actedBy` kept through `SuperUser`; `actedBy` in the audit grids (P9) | skyve-core, skyve-war admin |
| Abuse controls: the rate limit per user, failed token lookups throttled per address (P10) | skyve-web |
| Phase 0's `/conversation` retired with its setting and role (decision 59; P5) | skyve-web, skyve-war, docs |
| H2 tests through the service and through `McpServlet`, phase 0's tests ported, a real MCP client run with writes | skyve-war, skyve-web, rig |

With no `<agentRoles>`, an application differs from 1a only by one more Ehcache (empty), a token scope value it never
issues, and the absence of phase 0's off-by-default endpoint.

Size: Medium, close to Large. Three streams in two waves (identity and engine together, then MCP), then the
orchestrator's phase gate, as 1a was run.

## Scope

### In scope

1. **The write scope** (P3). `AgentScope` gains `write`. A token is issued `read` or `write`; a `write` token's
   principal holds both scopes. Every conversation tool needs `write`, because every operation, `open` and `observe`
   included, can run bizlet code whose work the conversation's commit keeps (CE `keep`, R§2). Existing tokens stay
   `read`.
2. **The agent conversation store** (decisions 48, 49; P6). A separate Ehcache, `agentConversations`, holds serialised
   agent conversations. Each conversation records the principal key that opened it, and only that key may resume it.
   A token holds at most 20 open conversations; opening another forgets the oldest. One request at a time per
   conversation (`busy`), in-process, as phase 0. A token client has no HTTP session, so the browser's cache, its
   session binding and its CSRF token play no part.
3. **`AgentWebContext`.** Phase 0 made a `SmartClientWebContext`, which throws without an HTTP session
   (`ViewWebContext.java:37-44`, R§3). The agent's web context extends `AbstractWebContext` directly: no session id;
   growls and messages kept as `SmartClientWebContext` keeps them; `cacheConversationAndCycleTransaction()` commits and
   puts the conversation in the agent cache; `background(...)` and `backgroundWithoutCachingConversation(...)` refuse
   `unsupported` (a background task reads its conversation from the browser's cache, `ViewBackgroundTask.java:65`).
4. **The engine refit.** `ConversationEngine` moves from `org.skyve.impl.web.service.conversation` to
   `org.skyve.impl.web.service.agent`, package-private, and:
   - selects views for the UX/UI name `agent`, which no router names yet, so the generic view is used unless an
     application has a `views/agent/` view; checks access in any UX/UI (decision 60; P2);
   - never observes, sets or gets a binding whose attribute is `secret` (answered `notOnView`), and refuses to open
     `admin.AgentToken` (P8);
   - throws `AgentRefusal` in place of `ConversationRefusal` (which carried an HTTP status the service does not use);
   - sets the audit context (action name, conversation id) around each operation (P9).
5. **The observation, decision 51's order.** Each field gains `label`, `help` (when there is one) and `group` (the
   titles of the tabs, forms and boxes around it, outermost first); a combo or radio group gains `options`
   (`{code, description}`, at most 200, with `optionsTruncated` past that); a lookup gains `description` (what the
   lookup shows for the current value) and is searched with `find`. Actions become objects `{name, label, confirm?}`.
   Grids are not in 1b (P1).
6. **`find`.** Lookup candidates for a lookup on the view: the lookup's own list model with its filter parameters and
   parameters, filtered by search text the way PrimeFaces' lookup filters it (R§9), paged, typed. `set` of an
   association still takes a bizId and still checks it against the same list (decision 23).
7. **The conversation tools** (P1): `open`, `observe`, `set` (one binding or an ordered list, P11), `get`, `action`
   (with `confirmed`), `find`, `save`, `cancel` (end the conversation, discarding unsaved changes), `delete` (with
   `confirmed`, and human confirmation, P4). camelCase names (decision 64), `structuredContent` with an
   `outputSchema` checked against real answers, refusals as tool errors with a code.
8. **Confirmation** (decision 52).
   - A view action's `confirm` text, and the renderers' default confirmation for Delete (`ViewRenderer.java:1007-1010`,
     R§8), is listed in the observation; `action` or `delete` without `confirmed: true` is refused
     `confirmationRequired` with the text.
   - Human confirmation as policy (P4): `delete` is refused `humanConfirmationRequired` and the conversation is left
     as it was. An MCP client on the 2026-07-28 era that declares form elicitation is asked instead
     (`input_required` with an `elicitation/create` form and a `requestState`); an `accept` on the retry runs the
     delete. The pending confirmation lives in the conversation, single use, for 5 minutes.
9. **The gate** (`DefaultAgentService.call`): `write` scope; refusals for the new codes; a `MessageException` answers
   `invalid` with its messages as text; a `ConversationEndedException` answers `conversationEnded`; the rate limit
   keyed per user (P10).
10. **The audit** (decision 25; P9). Agent writes record `actionName` (the action's class name, or `Save` or `Delete`)
    and `conversationId` (the conversation's key). `SuperUser(User)` copies `actedBy`, so a bizlet that elevates keeps
    the actor. `actedBy` shows in the audit grid and the archived-audit grid.
11. **Failed token lookups** are throttled per remote address in `McpServlet`, before the lookup (P10).
12. **Retire phase 0's endpoint** (decision 59; P5): `ConversationServlet`, `ConversationRefusal`, the web.xml entry,
    the Spring matcher and its access-test row, `conversation.engine` in skyve.json, `UtilImpl.CONVERSATION_ENGINE`,
    `SkyveContextListener.configureConversationSettings`, `admin.ConversationEngine` and its i18n key, and the upgrade
    note's section. Its tests are ported to the service, so nothing it proved is lost.
13. **Upgrade notes** in `docs/skyve-12-changes.md`: the write scope, the `state.agentConversations` section (required: the lines to add, and the start-up failure without it),
    affinity for `/mcp` in a cluster (P7), the retired endpoint, `actionName` and `conversationId` now filled for agent
    writes.

### Out of scope

- Phase 2's operation coverage: grids (read or write), zoom in and out, grid row add and remove, a lookup's edit and
  add buttons (`edited` and `added` handlers), content upload and download, bizlet questions (decision 56: a question
  still fails the operation and rolls it back), the `answer` tool, `ok`, background tasks, downloads and reports from
  actions, client-only event actions (decision 53: still refused `clientOnlyHandler`).
- The `agent` UX/UI in the router and `UxUiSelector` (decisions 19, 54): phase 2. 1b only uses the name for view
  selection (P2).
- The browserless SAIL executor and the parity test (phase 2).
- A compact observation that leaves out unchanged parts (programme "Stratum 1 tools").
- MCP elicitation for legacy-era clients (it needs SSE answers, which 1a does not send), URL-mode elicitation (P4 b).
- Parking an operation for approval in the cockpit inbox (decision 52: F3).
- OAuth (decision 57), REST over the service (decision 18).
- The cockpit's in-process assistant (phase 6) and handing an agent's conversation to the person's browser.
- The two browser-path gaps 1a found (list filter and sort on any binding, `RestService.query` without
  `checkAccess`; 1a FOR-MIKE 1 and 5): their own small stream.
- Changes to the renderers, `ViewJSONManipulator`, `SmartClientEditServlet`, `StateUtil`'s browser paths or Faces.

### Locked assumptions (from the programme's decisions)

| Decision | What it fixes for 1b |
|---|---|
| 15, 16 | The view is the guard for everything an agent does for a person |
| 18 | One protocol-neutral service; MCP is a thin transport over it |
| 19, 54, 60 | `agent` is the UX/UI name; with no agent view the generic view; access in any UX/UI until phase 2 |
| 20 | The user's own security model; only users with an agent role have tokens; rate limits and human confirmation of deletes stay |
| 23 | `find` returns candidates; `set` of an association takes an identity checked against the lookup's query |
| 25, 63 | `actedBy`, `actionName`, `conversationId` exist (1a); 1b fills the last two for agent writes |
| 44 | Operation names are domain words (`open`, `set`, `save`, `cancel`, `delete`, ...), not SAIL step names |
| 48, 49 | Agent conversations in an Ehcache of their own, keyed by the principal, apart from the browser's |
| 50 | Skyve's type names on the wire; decimals as JSON numbers at the type's scale (`AgentValues`, done in 1a) |
| 51 | The observation grows: labels, help, enum and domain options, `find`, group titles, grids (grids are phase 2's, P1) |
| 52 | `confirmed: true` for a view action's confirm; human confirmation for deletes and external effects, by leaving the change for the person or by MCP elicitation; inbox parking with F3 |
| 53 | Client-only event actions stay refused until phase 2 |
| 55 | The engine needs affinity in a cluster; the per-conversation lock stays in-process (P7 says how that applies to tokens) |
| 56 | Bizlet questions are phase 2's |
| 57 to 65 | 1a's: opaque Skyve tokens, user-issued, `<agentRoles>`, any UX/UI, 120 calls a minute (P10 changes only the key), reads not audited, the column names, camelCase tools with `structuredContent`, `/mcp` |
| Phase 0 results | Build 1b as planned; no renderer-neutral core; the observation, identity and cache points it lists are 1b's |
| Mike's conventions | Servlet in web.xml, not JAX-RS; service through an interface, a static singleton and `EXT`; plain imperative code; every new path has a Spring matcher; fail loudly; no repeated getters; no Spotless; no test seams in production code |

### Decisions confirmed by Mike (9 December 2026)

Each kept its options and trade-offs for the record. Mike chose the recommendation for every one, except P6, where he
chose (a) with the section required. The plan is written to these answers.

**P1. Where 1b stops and phase 2 starts.**

- (a) **Tools** `open`, `observe`, `set`, `get`, `action`, `find`, `save`, `cancel`, `delete`. **Observation**:
  labels, help, enum and domain options, lookup descriptions, group titles, action confirm texts. **Refused**
  (`unsupported` or `notOnView`, as today): widgets in grids and repeaters, zoom, lookup edit and add, content,
  questions, background tasks. Phase 2 starts at grids.
- (b) (a) plus read-only grid rows in the observation (decision 51's last item), capped, typed, with no row
  operations. Lets an agent see the lines of an invoice in 1b; adds a renderer-like walk of data grids and a row
  cap to design now, which phase 2 then extends for zoom and row edits.
- (c) (a) without `find`, which phase 2 takes with the rest of lookups. Smaller, but an agent then cannot pick a
  lookup value it does not already know the bizId of (it can still use `query` on the related document, which is
  wider than the lookup's own filter).
- *Decided: (a), as recommended.* It is decision 51's order up to grids, it makes the expense claim (category by `find`) a whole job,
  and grids belong with zoom and row edits, which share their design. `ok` is left out: at the top level it is `save`
  then `cancel`.

**P2. Which views an agent sees until the `agent` UX/UI exists.** Phase 0 used the session's UX/UI (CS:214); a token
has none, and `DefaultUxUiSelector` answers `external` without a principal (R§7).

- (a) **Select views with the name `agent`**, which no router names: `getView` falls back to the customer's then the
  vanilla generic view (`MutableCachedRepository.java:635-686`). Check access in any UX/UI (`canAccess(access)`,
  decision 60). An application that already has `views/agent/` gets those (decision 54 tells such projects to
  rename). Phase 2 adds the router entry and per-UX/UI access, with no change to which view an agent sees.
- (b) A UX/UI named in configuration (say `desktop`), used both for views and for access. An agent then sees what a
  desktop user sees, including `views/desktop/` variants (admin's Audit has one), but the choice is per installation,
  not per application.
- (c) Bring phase 2's router `agent` entry, selector change and ACL forward into 1b. Right in the end, but it touches
  every application's router and the access processor now.
- *Decided: (a), as recommended.* It is decision 19's rule (generic view when there is no agent view) without the router work, and
  decision 60's access rule unchanged. Risk: a view variant that exists only for one UX/UI (no generic view) is not
  found; the engine then fails with the repository's `MetaDataException`, which the gate answers as an error. The
  stream lists any such views in the kitchen sink and admin.

**P3. The write scope.**

- (a) **A token is issued `read` or `write`** (a combo on the new-token view, default `read`); `write` includes
  `read`. Any user who can issue a token can issue either.
- (b) `write` needs a second role, `admin.AgentWriter`, that an administrator grants. Lets a site give read-only agents
  to many and write agents to few; one more role to explain, and `<agentRoles>` already gates who has agents at all.
- (c) As (a), with a shorter cap for write tokens (30 days against 90).
- *Decided: (a), as recommended.* The token acts with the user's own permissions; the administrator already chose who may have
  agents (decision 20). (c) can be added later as one constant if a site asks.

**P4. Human confirmation as policy** (decision 52's second kind). Today nothing in metadata marks an action as having
an external effect.

- (a) **`delete` only, in 1b.** Refused `humanConfirmationRequired`, the conversation left as it was, so the person
  can delete in the UI. A 2026-07-28 client that declares form elicitation gets `resultType: "input_required"` with an
  `elicitation/create` form (one boolean, the record's title and the document's name), and a `requestState` that is
  an opaque id of a pending confirmation stored in the conversation: single use, 5 minutes, bound to the principal,
  the conversation, the bean's bizId and optimistic lock. A tampered id can only fail (the MRTR rule that lets
  integrity protection be omitted, R§12). `accept` with `true` runs the delete; `decline` or `cancel` answers
  `humanDeclined`. External effects wait for the effect class of task contracts (phase 3).
- (b) As (a), but URL-mode elicitation: the client opens a Skyve page where the person, signed in to Skyve in the
  browser as the same user, confirms. The only form the server can tie to the person (a form-mode `accept` is relayed
  by the MCP client, which could answer it by itself). Needs a page and a sign-in path; more than 1b's size.
- (c) No elicitation in 1b: refuse, and the person deletes in the UI.
- (d) As (a), and every custom action is also treated as a possible external effect. Safe, but most actions (Approve,
  Submit) are ordinary work, and the agent would rarely finish a job.
- *Decided: (a), as recommended.* It meets decision 52 for deletes with the cheapest server-side state and no key management. Its
  limit is stated in the upgrade note: form elicitation guards against the model's mistakes and prompt injection, not
  against a client that lies. Legacy-era clients get (c)'s refusal.

**P5. Phase 0's `/conversation`.**

- (a) **Remove it**, with `conversation.engine`, `admin.ConversationEngine` (decision 59) and `ConversationRefusal`;
  port its H2 tests to drive the service (`AgentService.call`) and `McpServlet`. Nothing else calls it: phase 6's
  assistant runs tools in-process as the user (decision 45), not over HTTP.
- (b) Keep it as a second transport over the service for signed-in browser users (session and CSRF), gated by
  `<agentRoles>` in place of the setting and role. Useful only if something in the browser wants to drive a separate
  conversation over HTTP; nothing planned does, and it is a second path to keep secure.
- (c) Keep it, undeployed, as a test seam. Against the test-restraint rule (no production test seams).
- *Decided: (a), as recommended.* It is unreleased and off by default, so removing it needs no compatibility work beyond deleting
  its upgrade-note section.

**P6. The agent conversation cache: configuration and the cap per token.**

- (a) **A `state.agentConversations` section** in skyve.json with the same keys as `state.conversations`; Skyve's
  own skyve.json files ship it with 1,000 entries on heap, no off-heap, no disk, 30 minutes idle. At most 20 open conversations per
  token, the oldest forgotten (and removed) when a 21st opens. Expired entries go with the existing `evictCron` job.
- (b) Constants only, no JSON (as 1a's limits are). Simplest, but a site cannot size the cache.
- (c) As (a), but defaults copied from the browser's (64 MB off-heap, 10 GB disk, 60 minutes). Survives memory
  pressure; holds agent data on disk for longer.
- *Decided: (a), with the section **required**, as `state.conversations` is (`SkyveContextListener.java:771-775`):
  start-up fails, naming the section, when it is missing. Every downstream skyve.json adds it (an upgrade step).*
  (The recommendation was an optional section with defaults, so that downstream files needed no change.) Heap only
  and 30 minutes suit short agent jobs. 20 per token:
  phase 0 allowed 100 per session, but an agent should `cancel` what it no longer needs, and a forgotten conversation
  answers `conversationEnded`, which a client must handle anyway.

**P7. Affinity for token clients in a cluster.** Decision 55 needs sticky sessions, but a token request carries no
session cookie (R§13).

- (a) **Document that a cluster must route `/mcp` by the `Authorization` header** (header-hash affinity, which common
  load balancers offer), and make a conversation unknown on a node answer `conversationEnded`. No code beyond that.
- (b) Document agent writes as single-node in 1b. Honest, but blocks clustered sites.
- (c) Share the agent cache across nodes (a clustered Ehcache) with a distributed lock. Large, and a new runtime
  dependency.
- *Decided: (a), as recommended.* It is decision 55 applied to tokens; the failure mode is loud and safe.

**P8. What agents may not drive.** Today the engine has no sensitivity rule: an agent could observe a `secret`
attribute, set a user's `newPassword` and, with `write`, open `admin.AgentToken`, run `Issue` and read a new 90-day
token from the observation's messages (R§2).

- (a) **`secret` attributes are never observed, set or got** (answered `notOnView`, as for a binding the view does not
  show, so their names do not leak), and **`admin.AgentToken` cannot be opened** by an agent (`notFound`). Everything
  else follows the user's permissions (decision 20).
- (b) (a), and also admin's security documents (`User`, `Group`, `DataGroup`, `Configuration`, ...) until phase 2's
  `agent` UX/UI lets a site withhold views. Narrower for security administrators' agents; a fixed list in code that
  phase 2 must remove.
- (c) (a), plus a customer-level list of documents agents may not open (a new element beside `<agentRoles>`). Flexible;
  a metadata format change for something the `agent` UX/UI will do.
- *Decided: (a), as recommended.* It closes the two concrete holes (passwords, tokens) with the rule 1a's read tools already apply,
  and leaves withholding views to the `agent` UX/UI as decided.

**P9. How the action name and conversation id reach the audit; what the grids show.**

- Carrying them:
  - (a) **A transient audit context on the persistence** (`AbstractPersistence`), set by the engine around each
    operation and cleared after; `RDBMSAuditInterceptor` reads it from `CORE.getPersistence()`. Survives a bizlet
    that elevates with `new SuperUser(user)` (same persistence), and the browser path can set it in phase 5.
  - (b) Two more `User` default methods beside `getActedBy()`. Simple for tokens (a fresh user per request), but the
    browser's session user is shared by its tabs, so phase 5 could not use it; and `SuperUser` would have to copy
    them too.
  - (c) A thread-local holder class. Works, but a new class and a lifecycle to document.
- Values: `actionName` is the action's class name for `action` and for a `set` whose server event action ran, `Save`
  for `save`, `Delete` for `delete`, null for a `set` with only rerenders; `conversationId` is the conversation's
  key (36 characters, the column's length).
- Grids: `qAudits` shows `actedBy` (no longer hidden); the archived-audit grid projects it too. `actionName` and
  `conversationId` stay in the edit views only.
- *Decided: (a) and these grids, as recommended.*

**P10. Rate key and failed authentication** (1a FOR-MIKE 6).

- (a) **The 120-a-minute limit keyed per user** (all of a user's tokens share it), and **failed token lookups
  throttled per remote address**: after 20 failures in a minute from one address, 429 with `Retry-After` before the
  database is read, counted in memory per node as the rate limit is.
- (b) Both per-token and per-user limits (120 and 240). Fairer to a user with two busy agents; two counters to explain.
- (c) Leave both as in 1a.
- *Decided: (a), as recommended.* Behind a proxy the container's remote address is the proxy's unless the container is set to trust
  forwarding headers; the upgrade note says so. Per-user keys also bound the agent conversation cap's real total
  (20 per token, 10 tokens).

**P11. `set`: one binding or several.**

- (a) One binding per call, as phase 0.
- (b) **An ordered list** `values: [{binding, value}]` (at most 50), each applied as its own `set` with its handlers,
  all or nothing: the first refusal answers it, naming the binding, and nothing of the call is kept. One observation
  for the call.
- *Decided: (b), as recommended.* The prototype's lesson was calls (21 against 3); all-or-nothing comes for free, as a refused
  request's conversation is not cached. A single binding stays accepted (`binding`, `value`).

## Affected modules

| Module | Why |
|---|---|
| `skyve-core` | `ViewGuard` records labels, help and group titles; `SuperUser(User)` copies `actedBy`; `AbstractPersistence` audit context; `UtilImpl.AGENT_CONVERSATION_CACHE` (and `CONVERSATION_ENGINE` removed); `org.skyve.cache.AgentConversationCacheConfig` |
| `skyve-ext` | `org.skyve.agent`: `AgentScope.write`, `AgentAnswer.detail` and `confirmation`, `AgentConfirmation`, `AgentService.confirm`; `DefaultCaching` creates the agent cache; `AgentTokens.issue` takes a scope |
| `skyve-web` | `org.skyve.impl.web.service.agent`: the engine (moved), `AgentWebContext`, `AgentConversations`, the conversation tools in `AgentTools` and `DefaultAgentService`; `McpServlet` (elicitation, detail, failed-auth throttle); `SkyveContextListener` (agent cache settings, conversation settings removed); the `conversation` package removed |
| `skyve-war` | admin: `AgentToken` scope and view, `Issue`, `ConversationEngine` role removed, `qAudits`, `ArchivedAuditListModel`, `RDBMSAuditInterceptor`, i18n; kitchen-sink `AgentFixture` view (confirm, help, label, a tab); web.xml and `SpringSecurityConfig` (the `/conversation` lines removed) and the access test; skyve.json; generated domain; H2 tests |
| docs | `docs/skyve-12-changes.md`, the "Agent service" section of `docs/architecture-design.md`, plan_agent_mcp.md (1b's results and decisions) |

Dependency direction holds: contracts in skyve-ext, the engine and transports in skyve-web, metadata and assembly in
skyve-war; `RDBMSAuditInterceptor` (skyve-war) reads the audit context from skyve-core's `AbstractPersistence`.

## Dependencies

- **Phase 1a complete and gated**, including S3's `McpServlet` (still building in `~/skyve-agent-1a-mcp` when this was
  written) and 1a's phase gate. Branch `agent-1b` off `agent-1a` at that gate's commit.
- **Phase 0's code** on `agent-1a` (merged into `cockpit` e51e8317d2): `ConversationEngine`, `ViewGuard`,
  `ActionAvailability.isDirectlyReachable`, `AgentFixture`.
- **Mike's answers to P1 to P11** before streams start.
- **Not** the SAIL jar, Flows or the cockpit assistant. Phase 2 builds on 1b.

## Backward compatibility

Additive and off by default, except for phase 0's endpoint, which is removed.

- **Phase 0's `/conversation`, `conversation.engine` and `admin.ConversationEngine` are removed** (P5). They are
  unreleased and off by default. An application that copied the web.xml, Spring and skyve.json lines from the
  phase 0 upgrade note removes them; a leftover web.xml entry would fail deployment (missing class), so the note says
  so. A customer that assigned `admin.ConversationEngine` loses an empty role: Skyve's handling of a stored role name
  that no longer exists in metadata is not checked here, and the stream checks it (`UserImpl.addRole` path) before
  removing the role.
- **Tokens.** `ADM_AgentToken.scope` gains the value `write`. The column is `varchar(4)` in 1a (sized to `read`), so
  it is widened (the enum's length in `AgentToken.xml`); the upgrade note gives the `alter table` per database, as
  1a's notes do for the audit columns. Read tokens are unchanged.
- **Audit.** No schema change (the columns came with 1a). `actionName` and `conversationId` are set only for agent
  writes; every other save leaves them null, as 1a did. `qAudits` shows a column it hid: a customer that overrides
  `qAudits` is unaffected.
- **Configuration.** `state.agentConversations` is **required** (P6): an application's skyve.json must add it, or
  start-up fails naming the section. Skyve's own files (`skyve-war/config/skyve.json`, the test
  `skyve-core/src/test/resources/json/skyve.json`, and any project template or archetype that carries a skyve.json;
  S1 lists them) gain it. No change to `state.conversations`.
- **Public API.** `org.skyve.agent` is unreleased (1a), so `AgentAnswer` gaining components and `AgentService` gaining
  a method break nothing released. `SuperUser(User)` now copies `actedBy`, which is null for every non-agent user, so
  only agent requests see a difference.
- **No change** to the renderers, `SmartClientEditServlet`, `ViewJSONManipulator`, Faces, the browser's
  `conversations` cache, sessions or CSRF.
- **Clusters** (P7): `/mcp` needs `Authorization`-header affinity for agent conversations.

## Current state observed

Full notes with cites: `research.md`. The facts the design rests on:

- **The engine cannot run for a token as it is.** `ViewWebContext` throws `SessionEndedException` without a session
  (`ViewWebContext.java:37-44`); phase 0's conversations live in the browser's cache, bound to the session id, and in
  a session attribute (CS:105-109, 258-340; `StateUtil.java:94-131`). The engine class itself reads no request
  (CE:127-136): it needs a user, a UX/UI name, a web context and a begun persistence.
- **`getCachedConversation(webId, null)` skips the session check** (`StateUtil.java:108-121`), so the serialised form
  of a web context can be reused in another cache.
- **No sensitivity rule in the engine**; 1a's read tools have one (`AgentDiscovery.java:182-184`). `Issue` shows the
  token in a message (`Issue.java:56-62`), which the observation returns (CE:929-932).
- **UX/UI.** The engine uses one name for views and access (CE:388, 1003-1005). An unknown name gives the generic view
  (`MutableCachedRepository.java:635-686`) but fails `canAccess(access, uxui)` (`UserImpl.java:1032-1034`).
- **Observation.** No labels, help, options, group titles or confirm texts; `actions` is a list of names
  (CE:886-934, 969-984). The visitor reaches form items, forms, tabs and boxes (`ViewVisitor.java:214, 236, 304, 348`),
  and `FormItem` has localised label and help (`FormItem.java:231, 318`).
- **Delete always confirms in the browser**: the renderers default its confirmation (`ViewRenderer.java:1007-1010`).
- **The service's transaction contract** is "the caller ends the transaction; a read should be rolled back"
  (`AgentService.java:56-58`), and `McpServlet` always rolls back (MS:189-191). A token carries one scope
  (`DefaultAgentService.java:143`); the rate limit is per token key (173); only `AgentRefusal` and `SecurityException`
  are mapped (184-188).
- **Tokens** have one scope value, `read`, by default; `issue` takes none (`AgentToken.xml:44-51`,
  `AgentTokens.java:157-213`).
- **Audit.** The interceptor sets `userName` and `actedBy` only (`RDBMSAuditInterceptor.java:118-120`);
  `SuperUser(User)` drops `actedBy` (`SuperUser.java:46-61`); `actedBy` is hidden in `qAudits` (`admin.xml:954`) and
  absent from the archived grid (`ArchivedAuditListModel.java:40-47`).
- **MCP elicitation, 2026-07-28**: multi round-trip only (`input_required`, `inputRequests`, `requestState`, a retry
  with `inputResponses`); `requestState` is attacker-controlled; client capabilities come in each request's `_meta`
  (R§12).
- **Lookups.** PrimeFaces searches a lookup by `contains` on its filterable drop-down columns, else its description
  binding (`TabularComponentBuilder.java:5749-5766`, `FacesView.java:1246-1251`, `SkyveLazyDataModel.java:308-350`).

## Implementation plan

### Layers

| Layer | 1b |
|---|---|
| 1. Transports | `McpServlet`: tool answers with `detail`; `input_required` for a pending human confirmation; the failed-auth throttle |
| 2. Tool registry | `AgentTools`: 4 read tools (`read`) and 9 conversation tools (`write`) |
| 3. Policy gate | `DefaultAgentService.call` and `confirm`: scope, per-user rate limit, refusal mapping, confirmations, the log line |
| 4. Agent service layer | `AgentDiscovery`, `AgentQuery` (1a); `ConversationEngine`, `AgentConversations`, `AgentWebContext` (1b) |
| 5. Skyve as it is | Views, `ViewGuard`, `ActionAvailability`, bizlets, persistence, the audit interceptor |

### Contracts fixed here

So the streams need not wait for each other. Names are final unless the orchestrator changes them for every stream.

skyve-ext, `org.skyve.agent` (S2):

```java
public enum AgentScope { read, write }   // a write token's principal holds both

/** A change the person must confirm. id is opaque and single use; message is plain text for the person. */
public record AgentConfirmation(@Nonnull String id, @Nonnull String message, @Nonnull String title) {}

/** Exactly one of result and code is set. detail carries a refusal's structured extra (see the codes below).
 *  confirmation is set only with code humanConfirmationRequired, and a transport never shows its id to the agent. */
public record AgentAnswer(@Nullable Map<String, Object> result, @Nullable String code, @Nullable String message,
							@Nullable Map<String, Object> detail, @Nullable AgentConfirmation confirmation,
							int retryAfterSeconds) {}

public interface AgentService {
	// authenticate, tools, call, instructions: as 1a, with call's Javadoc changed:
	//   a write tool commits and closes the conversation's own transaction and restores the thread's persistence;
	//   the caller's transaction is still rolled back by the caller.
	/** Runs the operation a person confirmed, once: the id must be the principal's, pending, unexpired, and for this
	 *  tool and these arguments' conversation; else confirmationExpired. */
	@Nonnull AgentAnswer confirm(@Nonnull AgentPrincipal principal, @Nonnull String id, @Nonnull String tool,
									@Nonnull Map<String, Object> arguments);
}
```

skyve-core (S1):

```java
// AbstractPersistence: transient, thread-confined like the persistence itself
public void setAuditContext(@Nullable String actionName, @Nullable String conversationId);
public @Nullable String getAuditActionName();
public @Nullable String getAuditConversationId();
// UtilImpl
public static @Nullable AgentConversationCacheConfig AGENT_CONVERSATION_CACHE;   // set by SkyveContextListener
// org.skyve.cache.AgentConversationCacheConfig extends EHCacheConfig<String, byte[]>, cache name "agentConversations",
// time to idle, constructors as ConversationCacheConfig
```

skyve-ext, `AgentTokens.issue(@Nonnull User user, @Nonnull String name, int days, @Nonnull String scope)` (S1);
`scope` is `read` or `write`, else `ValidationException`. The admin `Issue` passes the bean's `scope`.

Tool names (S2): `open`, `observe`, `set`, `get`, `action`, `find`, `save`, `cancel`, `delete`.

Refusal codes, 1a's plus: `notOnView`, `invisible`, `disabled`, `clientOnlyHandler`, `notOffered`, `outOfRange`,
`actionNotOffered`, `invalid` (detail `{messages: [text]}`), `busy`, `conversationEnded`, `confirmationRequired`
(detail `{action, confirm}`), `humanConfirmationRequired`, `confirmationExpired`, `humanDeclined` (transport only).

The wire, for the H2 tests and S3:

- `open {module, document, bizId?}`; `observe {c}`; `set {c, binding, value}` or `set {c, values: [{binding, value}]}`
  (P11); `get {c, binding}`; `action {c, name, confirmed?}`; `find {c, binding, text?, start?, limit?}`;
  `save {c}`; `cancel {c}`; `delete {c, confirmed?}`. `c` is the conversation's web id (key and bizId), as phase 0.
- The observation: `{c, title, module, document, bizId, created, persisted, fields: [{binding, label, help?, group?,
  type, value?, required, disabled, options?, optionsTruncated?, lookup?, description?}], actions: [{name, label,
  confirm?}], messages: [{severity, summary}]}`. `get` adds `value`. `delete` answers `{deleted: true}`; `cancel`
  answers `{cancelled: true}`.
- `find` answers `{binding, columns: [{name, title, type}], rows: [{bizId, description, values: {...}}], start, limit,
  totalRows, more}`.

### The agent conversation store

`AgentConversations` (skyve-web agent package, package-private, static methods, as `AgentTokens` is):

- **Keys.** The cache key is the conversation's key (a UUID). The `AgentWebContext` holds the principal key that opened
  it (serialised). Resume checks it equals the request's principal key, else `conversationEnded` (the same answer as an
  unknown key, so another agent's keys are not confirmed).
- **Index and cap** (P6). A `ConcurrentHashMap<principalKey, LinkedHashSet<conversationKey>>` under one lock, as
  phase 0's opened set (CS:286-340): at most 20 per key, the oldest forgotten and removed from the cache; an entry is
  dropped when its set empties. An index entry whose conversation has expired from the cache stays until it is
  forgotten, as in phase 0 (bounded by 20 per key). Single node (P7).
- **Lock.** A concurrent key set; a second request on a conversation is refused `busy` (phase 0's `BUSY`, CS:112,
  174-185), released in `finally`.
- **Get and put.** Get: `getEHCache(UtilImpl.AGENT_CONVERSATION_CACHE.getName(), String.class, byte[].class)`, then
  `SerializationHelper.deserialize`, `setKey`, `setCurrentBean(getBean(bizId))`, as `StateUtil.getCachedConversation`
  does (`StateUtil.java:94-131`) with no session check. Put: commit the conversation's persistence without closing and
  put the serialised context, as `commitAndCacheConversation` (81-91). `cancel` and `delete` remove the entry and the
  index key.

`AgentWebContext extends AbstractWebContext` (skyve-web agent package): constructor `(key, principalKey)`;
`sessionId` stays null; `growl` and `message` store sanitised markup as `SmartClientWebContext` does
(`SmartClientWebContext.java:49-75`); `getGrowls`, `getMessages`; `cacheConversationAndCycleTransaction()` puts through
`AgentConversations` and begins again (as `ViewWebContext.java:71-78`); `background` and
`backgroundWithoutCachingConversation` throw `AgentRefusal(unsupported, "background tasks are not available to
agents")`; a pending confirmation (id, tool, bizId, bizLock, expiry) as a serialised field.

### The engine refit

`ConversationEngine` moves to `org.skyve.impl.web.service.agent` (git move), stays package-private and final:

1. **Constructor** `(User user, AbstractWebContext webContext, AbstractPersistence persistence)`; the UX/UI is the
   constant `AGENT_UX_UI = "agent"` for views (P2), and `checkAccess` uses `user.canAccess(UserAccess.singular(...))`
   (any UX/UI) then `canAccessDocument`, throwing `SecurityException` as `EXT.checkAccess` does (CE:385-392).
   `ViewGuard.guard` and `ActionAvailability.isDirectlyReachable` get `agent` too (they use it only to resolve
   component fragments; R§2).
2. **Refusals** are `AgentRefusal` with the codes above; `ConversationRefusal` is deleted.
3. **Secret rule** (P8). A field is left out of the observation, and `set` and `get` answer `notOnView`, when the
   binding's attribute (the last step's, through `BindUtil.getMetaDataForBinding`) is `secret`. Not `isDescribed`:
   view-only attributes must stay settable (`AgentToken.days`, R§2).
4. **Deny** (P8). `open` refuses `admin.AgentToken` with `notFound` ("There is no document AgentToken in module
   admin"), the same text as a missing document.
5. **Audit context** (P9). Each operation sets `persistence.setAuditContext(actionName, webContext.getKey())` before
   it runs application code and clears it in `finally`.
6. **Confirm** (decision 52). `action` and `delete` look up the view action's localised confirmation text (Delete's
   default when the view gives none, as `ViewRenderer.java:1007-1010`, with the singular alias) and refuse
   `confirmationRequired` unless `confirmed` is true. The text is plain (`OWASP.messageText`).
7. **Human confirmation** (P4). After `confirmed`, `delete` stores a pending confirmation on the web context and
   refuses `humanConfirmationRequired` with an `AgentConfirmation`; the request is otherwise rolled back, but the
   conversation is cached with its pending confirmation (the one write a refused delete keeps). `confirm` (through the
   service) checks the pending entry, clears it, and runs `delete` as before, including `retrieveForDelete`'s
   optimistic lock check.

### The observation

`ViewGuard` (skyve-core, S2) records, per field, beside what it records now:

- `label`: the form item's localised label when set, else what the renderers fall back to (the attribute's localised
  display name, inferred; S2 reads `SmartClientViewRenderer` and `FacesViewRenderer` and follows their rule with
  cites);
- `help`: the form item's localised help when set, else the renderers' fallback (same check);
- `group`: the titles of the enclosing tabs (`Tab.getTitle`), forms and boxes with a border title, outermost first,
  localised; absent when there are none.

The engine adds `options` for a combo or radio group (the domain values it already computes for the check,
CE:556-587; a dynamic domain with no owner gives none), and for a lookup `description` (the description binding's
value of the current related bean) and `lookup` (its query or model name, as now). Actions: `{name, label, confirm?}`,
custom actions by class, then `Save` and `Delete` when offered, each with its label (display name, localised) and its
confirm text. All text is plain (`OWASP.messageText`). The renderers are not changed.

### `find`

`find {c, binding, text?, start?, limit?}`: the binding must be a visible, enabled lookup on the view, pick enabled
(else `notOnView`, `invisible`, `disabled`, as `set`). The engine builds the lookup's list model exactly as for
`set` (CE:654-661: model, `setBean`, `addParameters`), then, when `text` (2 to 100 characters) is given, ANDs an OR of
`contains` over the filter fields, chosen as PrimeFaces chooses them (`TabularComponentBuilder.java:5749-5766`,
`FacesView.java:1246-1251`, `SkyveLazyDataModel.java:308-350`), with a variant domain field matched by its codes'
descriptions as there. `start` ≥ 0, `limit` 1 to 50 (default 20). Each row: `bizId`, `description` (the lookup's
description binding), and the drop-down columns' values through `AgentValues.encode`; a `secret` column is left out.
A model with no driving document or filter is refused `unsupported` (as `set` is, CE:658-660). `find` changes nothing
and does not cache the conversation.

### The tools and the gate

`AgentTools` adds the nine tools with JSON Schema 2020-12 input and output schemas (`additionalProperties: false` on
inputs; the observation schema shared), scope `write`, and extends `INSTRUCTIONS`: conversations, `c`, `find` before
setting a lookup, `confirmed`, `cancel` when done, that `notOnView` also means "not yours to see", and that a delete
needs the person.

`DefaultAgentService`:

1. `authenticate`: a `write` token's principal gets `{read, write}`.
2. `call`: as 1a, then for a conversation tool:
   - `open`: a new `AgentWebContext`, its persistence `AbstractPersistence.get()` after `evictAllCached` (as CS:261-266).
     Other tools: `AgentConversations` lock and get.
   - Swap the thread's persistence to the conversation's (`setForThread`), `begin`, `setUser(principal.user())`, run
     the engine, build the answer, put (commit and cache) when it changed, else roll back; `commit(true)` the
     conversation's persistence in `finally`, release the lock, then `setForThread` the caller's persistence again.
     A refused or failed operation is rolled back and not cached, so the conversation stays as it was (phase 0's
     rule); the one exception is a pending human confirmation (above).
   - Map exceptions: `AgentRefusal` as 1a; `SecurityException` `security`; `ConversationEndedException`
     `conversationEnded`; `MessageException` (validation) `invalid` with `detail.messages` as plain text; anything else
     propagates to the transport (its logged reference).
3. Rate limit keyed `user:<customer>/<userId>` (P10), same window and count.
4. `confirm`: same gate (scope `write`, rate limit), then the conversation's pending confirmation as above.
5. One log line per call as 1a (tool, module, document, conversation key, outcome, milliseconds; never a value).

### MCP (S3)

- A refusal with `detail` adds it to the tool error's JSON: `{"error": {code, message, ...detail}}`.
- `humanConfirmationRequired`: when the request is 2026-07-28 era and its
  `_meta["io.modelcontextprotocol/clientCapabilities"].elicitation` offers `form` (an empty object counts as form),
  answer `{"resultType": "input_required", "inputRequests": {"confirm": {"method": "elicitation/create", "params":
  {"mode": "form", "message": <message>, "requestedSchema": {"type": "object", "properties": {"confirm": {"type":
  "boolean", "title": <title>}}, "required": ["confirm"]}}}}, "requestState": <id>}`. Otherwise a tool error with
  the code and message, never the id.
- A `tools/call` carrying `requestState`: read `inputResponses.confirm`; `accept` with `content.confirm` true calls
  `service.confirm(principal, requestState, name, arguments)`; anything else answers the tool error `humanDeclined`
  (the pending entry expires). A malformed `inputResponses` is -32602.
- Failed-auth throttle (P10): a per-address fixed window (20 failures a minute) checked before `authenticate`; over
  it, 429 with `Retry-After` and `data.code` `rateLimited`. Counted when `authenticate` returns null or the scheme is
  missing; a 403 (good token, no agent role) also counts.
- `tools/list` unchanged except the tools now vary with `write`.

### Retiring `/conversation` (P5; S2)

Delete `ConversationServlet`, `ConversationRefusal` and the `conversation` package; the web.xml entry
(`web.xml:568-578`); the Spring matcher (`SpringSecurityConfig.java:153-154`) and its row in
`SpringSecurityConfigAccessTest` (150). S1 removes `conversation.engine`, `UtilImpl.CONVERSATION_ENGINE`,
`configureConversationSettings` and its test, and `admin.ConversationEngine` with its i18n key (regenerating
`AdminRole`). S3 replaces the upgrade note's section (`docs/skyve-12-changes.md:1615-1642`).

Port the tests: `ConversationClient` becomes `AgentConversationClient`, calling `AgentService.call` as a token principal
(H2, through `DefaultAgentService`) with the same helper methods, so that `ConversationAgentFixtureH2Test` and
`ConversationServletH2Test` keep their cases (renamed `AgentConversation*H2Test`). Cases about the session, CSRF and
the session's opened set are replaced by their 1b equivalents (another principal's conversation, the cap per token,
`busy`). `ConversationEngineTest` moves with the engine. No case is dropped without a line in the stream's decisions
saying why.

### The audit (S1)

- `SuperUser(User)` copies `actedBy` when the source is a `UserImpl` (`SuperUser.java:46-61`).
- `AbstractPersistence`'s transient audit context (contract above).
- `RDBMSAuditInterceptor.audit` sets `actionName` and `conversationId` from it, through one local for the persistence
  (no repeated getter).
- `admin.xml` `qAudits`: `actedBy` not hidden; `ArchivedAuditListModel` adds `actedBy` to its bindings and bean.

### Tokens (S1)

`AgentToken.xml`: `scope` gains `<value code="write" name="write" description="admin.agentToken.scope.write.description" />`;
the enum's length grows to fit `write` (the column was `varchar(4)`; regenerate); the edit view's scope combo is
`disabled="persisted"` (chosen on a new token); `Issue` passes it; `AgentTokens.issue`
takes it (contract above) and logs it in the security log entry. Five i18n bundles (de is Latin-1: `grep -a`).

### Configuration (S1)

`AgentConversationCacheConfig`, `UtilImpl.AGENT_CONVERSATION_CACHE`, `SkyveContextListener` reads the required
`state.agentConversations` (start-up fails naming it when absent, as for `state.conversations`), `DefaultCaching` creates it beside the conversations cache
(`DefaultCaching.java:142-146`), and `EvictStateJob`'s eviction covers it (`StateUtil.evictExpiredConversations` or a
sibling; S1 reads which). Every skyve.json in the repository gains the section after `state.conversations`.

### Streams

Built as 1a was: sub-agents in streams, each in its own worktree and rsync'd Maven mirror, merged into `agent-1b` by
the orchestrator after its gate. Product-code streams on Opus; one combined review per stream; one Opus correctness
review of the store, the engine refit, the gate and the confirmation path before the phase gate. Streams touch only
the files they own.

| Stream | Builds | Owns | Waits for |
|---|---|---|---|
| S1 `1b-identity` | Steps 1 to 5 | skyve-core `SuperUser`, `AbstractPersistence`, `UtilImpl`, `AgentConversationCacheConfig`; skyve-ext `AgentTokens`, `DefaultCaching` (and the eviction it needs); skyve-web `SkyveContextListener` and its test; every admin and kitchen-sink metadata change (`AgentToken/**`, `admin.xml`, `Audit/**` incl. `ArchivedAuditListModel`, `RDBMSAuditInterceptor`, `AgentFixture` view), the five i18n bundles, all generated domain, skyve.json; tests `AgentTokenH2Test` (extended), `AuditActionContextH2Test`, `SuperUserTest` case, the cache's settings test | Nothing |
| S2 `1b-engine` | Steps 6 to 12 | skyve-core `ViewGuard` and `ViewGuardTest`; skyve-ext `org.skyve.agent`; skyve-web `org.skyve.impl.web.service.agent` (except `mcp`), the `conversation` package (removed); web.xml and `SpringSecurityConfig` `/conversation` lines and the access test row; tests `AgentConversation*H2Test`, `AgentFindH2Test`, `AgentConfirmH2Test`, the moved `ConversationEngineTest`, `AgentGateTest` additions, `AgentSchemaH2Test` additions | The contracts above; S1 merged before its final gate (audit context, cache config, write scope, the fixture view) |
| S3 `1b-mcp` | Steps 13 to 15 | `org.skyve.impl.web.service.agent.mcp`; its tests and `McpClient`; the real-client script under `~/skyve-sail-work/agent-1b/`; `docs/skyve-12-changes.md`; the "Agent service" section of `docs/architecture-design.md` | S1 and S2 merged |

S1 owns all metadata and generated code, as in 1a, so that only one stream regenerates the admin domain.

### Order

1. **Wave 1**: S1 and S2 together. S2 codes against the contracts, using `AgentFixture` as it stands until S1's view
   additions land, and merges S1 before its final gate.
2. **Wave 2**: S3 when S1 and S2 are merged.
3. **Phase gate** (orchestrator): the AI validation plan in full, the acceptance checklist, the real-client run, and
   the edits to plan_agent_mcp.md listed in Better engineering notes.

### Steps

1. **Audit carriage** (S1). `SuperUser` copies `actedBy`; `AbstractPersistence` audit context; interceptor fills
   `actionName` and `conversationId`; `qAudits` and the archived grid show `actedBy`. Tests: a save with the context
   set records both; without, null; a save under `new SuperUser(user)` keeps `actedBy`; the archived grid lists it.
2. **Write scope** (S1). Metadata, view, `Issue`, `issue(..., scope)`, i18n, regenerate. Tests: issue each scope; a bad
   scope refused; a saved token's scope cannot change (1a's immutability rule still red-tested).
3. **Retire the setting and role** (S1). skyve.json section, `UtilImpl`, listener and its test, `admin.ConversationEngine`
   and its key, regenerate `AdminRole`; check what happens to a stored role name that no longer exists before
   removing it, and record it.
4. **Agent cache settings** (S1). Config class, `UtilImpl`, listener (required section), `DefaultCaching`, eviction,
   every skyve.json in the repository. Tests: a missing section fails start-up naming it; the section is read; the
   cache exists after start-up.
5. **Fixture** (S1). `AgentFixture` view: `Approve` gets `confirm="..."`; `amount` gets `help`; one item gets an
   explicit `label`; a second group (a tab, or a form with a border title) holds `notes` and `priority`. Update the
   fixture's view-metadata test and any phase 0 test that pins the layout.
6. **Contracts** (S2). `AgentScope.write`, `AgentAnswer` components, `AgentConfirmation`, `AgentService.confirm` and
   the Javadoc of `call`.
7. **Store and web context** (S2). `AgentConversations`, `AgentWebContext`. Tests: owner check; cap of 20 with the
   oldest forgotten; `busy`; `cancel` removes; a bizlet calling `cacheConversationAndCycleTransaction` keeps the
   conversation in the agent cache and never the browser's; `background` refused.
8. **Engine refit** (S2). Move; `agent` views; any-UX/UI access; secret rule; `AgentToken` deny; `AgentRefusal`;
   audit context. Tests per refusal.
9. **Observation** (S2). `ViewGuard` labels, help, groups; options; lookup description; actions with confirm.
10. **`find`** (S2). Tests on `AgentFixture`'s category (filter parameter on `kind`, inactive categories never
    offered, text search) and on a model lookup.
11. **Tools and gate** (S2). Schemas, instructions, dispatch, scope, exception mapping, per-user rate key,
    `confirmationRequired`, `humanConfirmationRequired`, `confirm`.
12. **Retire `/conversation`** (S2). Delete the package and the wiring; port the tests.
13. **`McpServlet`** (S3). Detail, elicitation, retry, failed-auth throttle.
14. **Servlet tests and real client** (S3). `McpConversationH2Test` through the real servlet; the real-client run.
15. **Docs** (S3). Upgrade notes and the architecture section.
16. **Phase gate** (orchestrator).

### Gate for each stream

| Stream | Gate |
|---|---|
| S1 | Its tests; 1a's token and audit tests unchanged and passing; `generateDomain` clean; every changed line covered; Sonar 0 on changed lines; ECJ 0 new |
| S2 | Its tests, the ported phase 0 cases, 1a's agent tests; the refusals in its scope shown red; coverage; Sonar 0; ECJ 0 new |
| S3 | Its tests; 1a's MCP tests; `SpringSecurityConfigAccessTest`; the real-client run recorded; coverage; Sonar 0; ECJ 0 new |
| Phase gate | Everything merged and rerun: the full unit and H2 suite, the acceptance checklist, every refusal red on the final tree, the Opus correctness review with its findings fixed |

## Acceptance checklist

Scope and store:

- [ ] A `read` token lists only the four read tools; calling a conversation tool answers -32602 (unknown tool), as
      1a answers a tool the principal cannot call.
- [ ] A `write` token lists 13 tools and can call the read tools.
- [ ] A conversation opened with one token cannot be resumed with another token of the same user, or of another
      user: `conversationEnded`, the same as an unknown key.
- [ ] The 21st `open` on one token forgets the oldest, which then answers `conversationEnded`.
- [ ] Two concurrent requests on one conversation: one answers `busy`.
- [ ] No agent conversation is ever in the browser's `conversations` cache, including after a bizlet calls
      `cacheConversationAndCycleTransaction`; no HTTP session is created.
- [ ] `cancel` ends a conversation, and its unsaved changes are not in the database.

No more than the user:

- [ ] Every phase 0 refusal holds through the service: `notOnView`, `invisible`, `disabled`, `clientOnlyHandler`,
      `notOffered`, `outOfRange`, `actionNotOffered`, `typeMismatch`, `unsupported`, `security`.
- [ ] A user without singular access to a document cannot `open` it (`security`); with access control on, as phase 0's
      access test.
- [ ] A `secret` field is never in an observation; `set` and `get` of it answer `notOnView` (admin `User.newPassword`,
      `passwordExpired`; `ChangePassword.newPassword`).
- [ ] `admin.AgentToken` cannot be opened by an agent (`notFound`).
- [ ] `find` never returns a record the lookup would not list (filter parameters, the lookup's query), and `set` of a
      record `find` did not offer is still refused `notOffered`.
- [ ] An action that only an event fires is neither listed nor runnable as `action`.

The expense claim (claim-shaped `AgentFixture`), through MCP:

- [ ] `open` new, `find` the taxable category, `set` category and amount 22.00 in one `set` call, observe 20.00 and
      2.00, `action Approve` refused `confirmationRequired` with its text, then run with `confirmed: true`, `save`,
      reopen by bizId: 22.00, 20.00, 2.00.
- [ ] The observation carries labels, the `amount` help, the second group's title, the `kind` options, the category's
      description, and each action's label and confirm text.

Confirmation:

- [ ] `delete` without `confirmed` answers `confirmationRequired` with the default delete text.
- [ ] `delete` with `confirmed` and no elicitation answers `humanConfirmationRequired`; the record is still there; the
      answer carries no confirmation id.
- [ ] With a client that declares form elicitation: `input_required` with one boolean field; a retry with `accept`
      and `true` deletes; `decline` answers `humanDeclined` and the record stays; the same `requestState` a second time
      answers `confirmationExpired`; another token's retry with that state answers `confirmationExpired`; a state older
      than 5 minutes answers `confirmationExpired`; a record changed by someone else since answers the optimistic lock
      refusal.

Audit:

- [ ] An agent `save` writes an audit row with `userName` the user, `actedBy` the token, `actionName` `Save`,
      `conversationId` the conversation key; an `action` that saves records its class name; a `delete` records
      `Delete`.
- [ ] A save under `new SuperUser(user)` in a bizlet during an agent request keeps `actedBy`.
- [ ] A browser save leaves all three null.
- [ ] `qAudits` and the archived-audit grid show `actedBy`.

Abuse and transport:

- [ ] The 121st call in a minute across two tokens of one user answers 429; another user's token is not affected.
- [ ] The 21st failed token in a minute from one address answers 429 before any database read; a good token from
      another address is not affected.
- [ ] A refusal's detail reaches the tool error's JSON; `structuredContent` of every conversation tool validates
      against its `outputSchema` (1a's schema check extended).

Retired:

- [ ] `/conversation` is gone from web.xml and Spring; `conversation.engine` and `admin.ConversationEngine` are gone;
      every phase 0 case is ported or its removal explained.
- [ ] With no `<agentRoles>`, nothing answers, as in 1a.

Refusals shown red: each check named in the AI validation plan's red list fails its test with the check patched out,
on the final tree.

## Better engineering notes

- **Two engines' worth of conversation code is now one.** With `/conversation` gone, the engine has one caller; the
  browser's path is untouched. Phase 2's parity test remains the control on drift (programme note).
- **Form elicitation is not proof of a person** (P4). A client could accept by itself. URL mode with a signed-in
  Skyve page is the stronger path, and the cockpit (phase 6) can confirm in the person's own browser. Record both for
  phase 2 or 6.
- **A refused delete keeps one write**: the pending confirmation is cached with the conversation. It is the only
  exception to "a refused request leaves the conversation as it was"; say so in `call`'s Javadoc.
- **The index of open conversations is in memory per node** (P6, P7): a restart forgets it, and the cache entries then
  expire unreachable. Acceptable for 30-minute heap entries.
- **External effects** (decision 52) have no marker until task contracts declare an effect class (phase 3). Until
  then only `delete` is held for a person.
- **Labels and help fallbacks** must follow the renderers; S2 records which (R§10 says not checked). A third decider
  of visible and enabled already exists (phase 0 results); this adds a third reader of labels. Phase 2's parity test
  could compare labels too.
- **Cost per request** (1a note): each token request rebuilds the user. 1b's writes add deserialising the conversation.
  Measure P50 and P95 for `set` in the real-client run.
- **Not fixed here**: 1a FOR-MIKE 1 and 5 (browser list filters; `RestService.query`), the token count race (FOR-MIKE 3).
- **Edits to plan_agent_mcp.md** at the phase gate: record 1b's results under the implementation table; add the
  accepted P1 to P11 as decisions 66 onward; note under decision 55 how affinity applies to tokens (P7); note in the
  phase 2 row what 1b left (grids, zoom, lookup edit and add, content, questions, background tasks, the router entry).

## AI validation plan

Build and test in an rsync'd mirror of the worktree, never in the shared checkout; regenerate the domain in the mirror
with `DomainGenerator`. Run the batch Eclipse analysis and local Sonar on changed lines before each merge.

**Unit tests (no database).**

- skyve-core: `ViewGuardTest` (labels, help, group titles, a secret field's binding still recorded by the guard and
  left to the engine), `SuperUser` copies `actedBy`, the persistence's audit context.
- skyve-web: `ConversationEngineTest` (moved), `AgentGateTest` (write scope expands, per-user key, exception mapping,
  `confirm` refusals), `AgentConversations` (cap, owner, lock) where it needs no cache.

**H2 tests through the real code** (skyve-war; `*H2Test`; `@Test` with `assertAll` for tables of cases, never
`@TestFactory`).

- S1: `AgentTokenH2Test` (scopes), `AuditActionContextH2Test`, the cache settings.
- S2: `AgentConversationAgentFixtureH2Test` and `AgentConversationH2Test` (the ported phase 0 cases, through
  `AgentService.call` as a principal made by `authenticate` from an issued token), `AgentFindH2Test`,
  `AgentConfirmH2Test`, `AgentSchemaH2Test` (every conversation tool's real answers against its schema).
- S3: `McpConversationH2Test` through the real `McpServlet`: a read token's tool list; the claim; delete with and
  without elicitation, decline, replay, another token's state; the failed-auth throttle; detail in tool errors.

**Refusals shown red.** On the final tree, patch out each check in turn, run its test, see it fail, restore. Record
each in AI validation results:

1. the conversation's owner check;
2. the cap per token;
3. the busy lock;
4. the agent cache (a conversation put in the browser's cache instead);
5. the any-UX/UI access check (`canAccess`);
6. the secret rule on observe; 7. on set; 8. on get;
9. the `AgentToken` deny;
10. `write` scope on conversation tools;
11. `confirmationRequired` for an action's confirm; 12. for delete;
13. `humanConfirmationRequired` for delete;
14. the confirmation's single use; 15. its principal binding; 16. its expiry;
17. `find`'s lookup filter parameters (an other-kind category returned);
18. the per-user rate key;
19. the failed-auth throttle;
20. the audit context (`actionName` null);
21. `SuperUser` copying `actedBy`;
22. the rollback of a refused `set` list (P11: the first values kept).

Phase 0's twelve red checks are rerun on the ported tests.

**A real MCP client.** Deploy the branch on WildFly with the run-skyve skill (its own port offset), demo customer, a
user with `admin.AgentUser`, a `write` token issued through the UI.

1. The script under `~/skyve-sail-work/agent-1b/` with the official MCP SDK (as 1a's): list tools; the claim through
   `open`, `find`, `set`, `action`, `save`; a delete with elicitation accepted and one declined (if the SDK supports
   MRTR elicitation; record its version and what it does if not).
2. Claude Code with the `write` token: "make an agent fixture claim for 22.00 in the taxi category and approve it";
   keep the transcript; check the audit rows in the UI.
3. Measure `set` (P50, P95 over 100 calls).

**Coverage.** Every changed executable line covered by unit or H2 tests, or explained.

## AI validation results

(Filled in during execution.)

## User validation suggestions

1. Read P1 to P11 and answer them; the plan is written to the recommendations.
2. In `demo`, issue a `write` token and a `read` token. Add both to Claude Code. Ask the read one to make a record: it
   has no tools to. Ask the write one to fill in an agent fixture claim from a sentence, approve it and save it.
3. Open the record in the browser, then its audit: "Acted by" names the token; "Action" says `Save` or `Approve`;
   "Conversation" is set. Check the audit list shows "Acted by".
4. Ask the agent to delete the record. With Claude Code (no elicitation, unless it has gained MRTR), it should tell
   you it needs you; the record is still there.
5. Ask the agent to change your password, or to issue itself a token: both are refused.
6. Ask it to set a field the view shows disabled, and one it hides: refused, each with its reason.
7. Revoke the write token in the middle of a job: the next call answers 401.
