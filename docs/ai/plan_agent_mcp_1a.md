# Plan: Agent phase 1a - Read-only agent service over MCP

## Summary

Phase 1a is the read-only track of the agent programme ([plan_agent_mcp.md](plan_agent_mcp.md), decision 17). It
lets an AI agent, holding a token that a user issued, find out what the user can see in a Skyve application and read
lists from it, over MCP, with that user's permissions or fewer. It writes nothing.

| Deliverable | Where |
|---|---|
| `<agentRoles>` in customer XML and `User.canUseAgents()`, as `<cockpitRoles>` and `canUseCockpit()` | skyve-core, skyve-ext, both `customer.xsd` copies |
| `admin.AgentUser`, a role whose only privileges are over the user's own `AgentToken` rows, for customers to list in `<agentRoles>` (P3) | skyve-war admin |
| `admin.AgentToken`: tokens a user issues for agents, hashed at rest, shown once, with expiry and revocation (P1, P2) | skyve-war admin, skyve-ext |
| The agent service layer: one protocol-neutral entry point (`AgentService`), reached through `EXT.getAgentService()` | skyve-ext (contract), skyve-web (implementation) |
| Its policy gate: scope, rate limit, refusals, one log line per call | skyve-web |
| Four read tools: `describeSystem`, `describeDocument`, `searchMetadata`, `query` (P8) | skyve-web |
| The MCP transport, `McpServlet` at `/mcp`: Streamable HTTP, both the 2026-07-28 and the 2025-11-25 eras, bearer tokens | skyve-web, web.xml, Spring Security |
| The three `ADM_Audit` columns of decision 25 in one schema change, with "acted by" filled | skyve-war admin, skyve-core |
| H2 tests through the real servlet, parity tests against the SmartClient list servlet, a run with a real MCP client | skyve-war, rig |

It is off unless a customer lists roles in `<agentRoles>`, a user holds one, and that user issues a token. With no
`<agentRoles>`, an application differs only by a table, a role, three nullable audit columns, a servlet mapping and a
Spring Security matcher.

It is designed so that phase 1b's conversation tools and decisions 48 and 49's agent conversation cache plug in without
rework: one service entry point and gate for every tool, and a principal with a stable key per agent.

Size: Medium. Three streams in two waves, then the orchestrator's gate. Mike accepted the nine decisions
(P1 to P9 in [Decisions](#decisions-confirmed-by-mike-9-december-2026)) as recommended on 9 December 2026; they are
decisions 57 to 65 of plan_agent_mcp.md.

## Scope

### In scope

1. **The switch.** `<agentRoles>` in the customer XML lists feature roles, as `<cockpitRoles>` does
   (decision 20). `User.canUseAgents()` is true when the user holds one. A customer that lists none has no agent
   access, and every token request for its users is refused. Skyve ships `admin.AgentUser`, a role whose only privileges
   are over the user's own tokens, to list there (P3).
2. **Tokens.** A user who can use agents issues a token for an agent from a new admin list, "Agent Tokens": a name, a
   lifetime, the scope `read`. The token is shown once and stored only as its SHA-256 hash. The user lists and revokes
   their own; a security administrator lists and revokes any in the customer. A token stops working when it expires,
   is revoked, or its user is inactive, loses every agent role or becomes the public user (P1, P2).
3. **Identity.** A token request runs as a fresh copy of the token's user (`retrieveUser`), with the user's roles,
   menus and data scope, never more. The user carries who is acting for it (`User.getActedBy()`), which the audit
   records. The agent's principal has a stable key per token, for 1b's conversations (decision 48).
4. **The service layer** (decision 18). `AgentService` in skyve-ext, set in `SkyveContextListener` as a static
   singleton and reached through `EXT.getAgentService()`, as the cockpit is (cockpit decision 32). Its implementation
   in skyve-web holds the tool registry, the policy gate and the read tools. One entry point,
   `call(principal, tool, arguments)`, so every transport and every later tool goes through the same gate.
5. **The read tools** (stratum 1, "Discover" and "Read"):
   - `describeSystem`: a short map of what the user can reach: modules, their lists (queries and documents) and the
     documents the user can read.
   - `describeDocument`: one document the user can read: its attributes with Skyve's type names (decision 50), enum
     values, associations, and the queries over it that the user can reach.
   - `searchMetadata`: text search over the names, titles and descriptions of what `describeSystem` and
     `describeDocument` would show.
   - `query`: rows of a metadata query or of a document's default query that the user can reach, with filters, sorts
     and a page, as the user's list would show them.
6. **The MCP transport.** `McpServlet` at `/mcp`, declared in web.xml (commentable) with a Spring Security matcher
   (cockpit decision 31). Streamable HTTP with JSON answers; both protocol eras on one endpoint; bearer tokens; the
   transport's MUSTs (Origin, request metadata headers, 405 for GET and DELETE, 202 for notifications).
7. **The audit columns** (decision 25). `actedBy`, `actionName` and `conversationId` on `admin.Audit`, nullable, in one
   schema change. `RDBMSAuditInterceptor` fills `actedBy` from `User.getActedBy()`. The other two stay null until 1b
   and phase 5 (P7).
8. **Values on the wire** (decision 50). Phase 0's `ConversationValues` moves to the agent package as `AgentValues`,
   shared by the read tools and the conversation endpoint, and writes decimals at their type's scale.
9. **Upgrade notes** in `docs/skyve-12-changes.md`: the audit columns (MySQL 5.7 rebuild, DDL without `ddlSync`), the
   new table, the web.xml and Spring Security lines an application adds to offer `/mcp`, and `<agentRoles>`.

### Out of scope

- Conversation tools (open, observe, set, get, action, save, delete, ...), the agent conversation cache (decisions 48
  and 49), action confirmations (decision 52) and the observation contract (decision 51): phase 1b.
- Writes of any kind through a token. A read request ends in a rollback (see [The request](#the-request)).
- The `agent` UX/UI (decisions 19 and 54): phase 2. 1a checks access in any UX/UI (P4).
- An OAuth 2.1 authorisation server, Protected Resource Metadata and dynamic client registration (P1).
- REST over the service layer (decision 18: when someone needs it).
- Model list models (`modelAggregate`), aggregate queries, queries that need parameters, text search over data,
  content download, reports and charts.
- Changes to `SmartClientListServlet`, `RestService` or the renderers. Two weaknesses found in them are recorded in
  [Better engineering notes](#better-engineering-notes), not fixed here.
- Retiring phase 0's `conversation.engine` setting and `admin.ConversationEngine` role: 1b, when it moves the engine
  onto this layer.

### Locked assumptions (from the programme's decisions)

| Decision | What it fixes for 1a |
|---|---|
| 17 | 1a is the service layer, the MCP transport, token authentication, the agent role and the discover and query tools, with the audit columns; it touches different code from phase 0 |
| 18 | One protocol-neutral service layer, MCP first; not built on `RestService` |
| 20 | Exposure is on for users who hold an agent role once the feature is enabled; only such a user can be issued a token; the user's own security model; rate limits stay |
| 25 | Three nullable `ADM_Audit` columns in one schema change; "acted for" filled in phase 1; jobs, BizPort and REST leave them null; not a side table |
| 45 | No model provider here; third-party agents over MCP need none |
| 48, 49 | 1b's agent conversations live in their own Ehcache keyed by the principal: 1a's principal must have a key |
| 50 | Skyve's type names on the wire; decimals as JSON numbers at the type's scale; input as a number or plain-decimal string |
| 52 | Confirmation is 1b's; 1a has nothing to confirm |
| 54 | The UX/UI name `agent` is reserved; 1a does not add it |
| 55 | Sticky sessions are for the engine's conversations; 1a's reads are stateless and need none |
| Cockpit 31, 32 | A servlet in web.xml, not JAX-RS; a service through an interface, a static singleton and `EXT`, not injection |
| Mike's conventions | Plain imperative code, no callbacks; every new path has a Spring Security matcher; per-customer feature roles; fail loudly; no repeated getters; no Spotless |

### Decisions confirmed by Mike (9 December 2026)

Mike accepted every recommendation below on 9 December 2026, with `actedBy` as the column name (P7). They are
decisions 57 to 65 (P1 to P9) of plan_agent_mcp.md.

**P1. The token model.**

- (a) **Skyve-issued opaque bearer tokens** (personal access tokens). The user issues one in Skyve and pastes it into
  the agent's configuration (`Authorization: Bearer ...`). Works with Claude Code (`claude mcp add --transport http
  ... --header`), the MCP SDKs, the Inspector and any custom agent. MCP authorisation is optional (2026-07-28
  Authorization, "Protocol Requirements"), so this is allowed, but it is not the spec's OAuth flow: there is no
  authorisation server, so no Protected Resource Metadata can be served (it MUST name one). Clients that insist on OAuth
  discovery cannot connect (inferred: claude.ai's custom connectors).
- (b) **An OAuth 2.1 authorisation server in Skyve** (authorisation code with PKCE, Client ID Metadata Documents,
  consent page, audience-bound tokens, refresh, Protected Resource Metadata). Conforming, and lets a user connect from
  any MCP client by signing in. Large: a new dependency (Spring Authorization Server, separate from Spring Security
  6.5.11 here), new endpoints, consent UI, client registration storage.
- (c) **An external authorisation server** (the customer's IdP) issues JWTs; Skyve is only the resource server,
  checks the audience and maps a claim to a Skyve user. Needs `spring-security-oauth2-resource-server` and per-site IdP
  set-up.

*Recommendation: (a) in 1a.* It is the smallest safe thing and covers developers and custom agents now. The service
layer takes an `AgentPrincipal`, not a token, so (b) or (c) is added later as another way to make a principal, with no
change to the tools. Answer 401 with `WWW-Authenticate: Bearer realm="Skyve"` (RFC 6750) and no `resource_metadata`.

**P2. Token lifecycle.**

- Who issues: (a) the user, for themselves; (b) an administrator for any user; (c) both. *Recommend (a).* An
  administrator issuing a token for someone else is impersonation.
- Who revokes: the user (their own) and a security administrator (any in the customer). Revoking deletes the row; the
  audit keeps the token's name and id in `actedBy`, so nothing dangles.
- Lifetime: (a) chosen at issue, default 30 days, at most 90, none that never expire; (b) short-lived (an hour) with
  refresh, which needs OAuth (P1 b). *Recommend (a)*: "short-lived" in the programme's Security section, read as
  bounded and revocable.
- Scope: a `scope` enumeration on the token with one value, `read`, in 1a; 1b adds `write`. Checked per tool by the
  gate. Narrowing by module is left out. *Recommend this*: the column exists before 1b, so 1b needs no schema change.
- Storage: a new `admin.AgentToken` document (`ADM_AgentToken`): user, name, SHA-256 hash of the token (`secret`,
  not audited), scope, issued, expires, last used. At most 10 live tokens per user. The token is `skyve_` followed by
  43 base64url characters (32 random bytes); a hash of that much randomness needs no slow hash, and the prefix lets
  secret scanners find leaked ones.

**P3. The switch and the role.**

- (a) **`<agentRoles>`, and Skyve ships `admin.AgentUser`** (its only privileges are over the user's own `AgentToken` rows;
  phase 0's `admin.ConversationEngine` has none) for customers to list there. An administrator then chooses who may use agents by
  assigning that one role.
- (b) `<agentRoles>` naming existing roles only (the demo lists `admin.BasicUser`, as it does for the cockpit). Then
  everyone with that role can use agents, which decision 20's "an administrator chooses who gets that" argues against.
- (c) An admin role and a skyve.json setting, as phase 0 does. Installation-wide, not per customer.

*Recommend (a)*, with no skyve.json switch: `<agentRoles>` is the only switch, as `<cockpitRoles>` is
(`skyve.json:178`), and commenting the servlet out of web.xml removes `/mcp` from the whole installation. The demo
customer lists `admin.AgentUser`, so the kitchen sink can be tried after assigning the role; `test` and `test2` list
nothing. 1b retires `conversation.engine` and `admin.ConversationEngine` in favour of this.

**P4. The UX/UI that access is checked against, until the `agent` UX/UI exists (phase 2).** A token request has no
container principal, so the application's selector would pick `external` (`DefaultUxUiSelector.java:75-76`) whatever
the user uses.

- (a) **Any UX/UI**: `User.canAccess(access)` without a UX/UI, as the cockpit's "elsewhere" links do. An agent reaches
  what the user can reach in some UX/UI.
- (b) A UX/UI named in configuration (say `desktop`).
- (c) Bring the `agent` UX/UI forward into 1a (router entry, selector, every application's router).

*Recommend (a).* It is never more than the user can reach, needs no configuration, and phase 2 narrows it to `agent`
with the generic-view fallback of decision 19. Phase 2's plan must say what changes for an agent then.

**P5. Rate limits.** The MCP spec says servers MUST rate limit tool invocations (2026-07-28 Tools, "Security
Considerations").

- Where: (a) **in the service gate, per principal key (per token), in memory on each node**; (b) in the servlet.
  *Recommend (a)*: the in-process assistant (phase 6) and REST get the same limit.
- Defaults: (a) **constants**, as the cockpit's `MessageLimits`: 120 calls a minute per token (fixed window), at most
  100 rows a page, 10 live tokens a user; (b) settings in a skyve.json `agent` section. *Recommend (a)*; a setting can
  come when a site asks.
- Refusal: HTTP 429 with `Retry-After` and a JSON-RPC error (`code` -32000, `data.code` `rateLimited`). In a
  cluster each node counts on its own, so the effective limit is the node count times this; stated in the Javadoc.

**P6. Are reads audited?** `ADM_Audit` records changes (operation I, U, D) and reads are not audited today.

- (a) **No audit rows for reads; one log line per tool call** (token id, user, tool, module, document or query, rows
  returned, milliseconds; never values or filter values) on the class logger at INFO, and refusals at WARN.
  Issuing and revoking a token is a `SecurityLog` entry (`SecurityUtil.log`).
- (b) An `R` operation in `ADM_Audit` for each query: floods the table, changes what archive export and mining read.
- (c) A new admin document for agent calls.

*Recommend (a)*. Mining wants changes; a site that must keep reads can ship the log.

**P7. The audit columns.**

- Names: `actedBy` (text 254, "Acted by"), `actionName` (text 128, "Action"), `conversationId` (text 36,
  "Conversation"). `userName` stays whose permissions were used.
- What `actedBy` holds for a token: `agent token <name> (<first 8 characters of the token's bizId>)`, e.g.
  `agent token Claude Desktop (3f9c1a2b)`. Plain text, readable in the audit view and in an archive line, with no join.
- *Recommend these.* The programme calls the first column "acted for" ("who acted for whom"); `actedBy` names the
  actor, which is what the column holds. Say if you want it named `actedFor`.

**P8. Tool names and the wire shape.**

- Names: (a) **camelCase, matching phase 0's operations and Skyve's JSON**: `describeSystem`, `describeDocument`,
  `searchMetadata`, `query`; (b) snake_case (`describe_system`, ...), common in MCP servers. Both are valid MCP names.
  *Recommend (a)*; 1b's conversation tools then read `open`, `observe`, `set`, ...
- Results: `structuredContent` with the JSON in a text block too (the spec's SHOULD), and an `outputSchema` for each
  tool. A refusal is a tool result with `isError: true` and `{"error": {"code", "message"}}`, with phase 0's codes plus
  `notFound` (see [The tools](#the-tools)). *Recommend this.*

**P9. The endpoint.** `/mcp` (the spec's own example, and what clients expect to be told) versus `/agent/mcp`.
`/conversation` (phase 0) is left as it is in 1a; 1b moves its operations to tools on `/mcp` and removes it or keeps it
for the cockpit, in its own plan. *Recommend `/mcp`.*

## Affected modules

| Module | Why |
|---|---|
| `skyve-core` | `<agentRoles>` in `CustomerMetaData`, `CustomerImpl`, `XMLMetaData`, `LocalDesignRepository` validation, `FluentCustomer`; `User.canUseAgents()` and `User.getActedBy()` (default methods), `UserImpl`, `SuperUser`; the test copy of `customer.xsd` |
| `skyve-ext` | `org.skyve.agent` (public): `AgentService`, `AgentPrincipal`, `AgentScope`, `AgentTool`, `AgentAnswer`; `AgentServiceStaticSingleton`; `EXT.getAgentService()`; `UserInjectable` delegates; `org.skyve.impl.agent.AgentTokens` (issue, authenticate, revoke) |
| `skyve-web` | `org.skyve.impl.web.service.agent`: `DefaultAgentService`, the tools, the gate, `AgentValues` (moved from phase 0's `ConversationValues`); `org.skyve.impl.web.service.agent.mcp.McpServlet`; `SkyveContextListener` sets the singleton; phase 0's conversation package uses `AgentValues` |
| `skyve-war` | admin: `AgentUser` role, `AgentToken` document, views, actions, bizlet, menu item, i18n; `Audit` three attributes, its views, `RDBMSAuditInterceptor`, `AuditDocumentConverter`; generated domain; `customer.xsd`; `demo.xml`; web.xml; `SpringSecurityConfig` and its access test; `InternalBaseH2Test`; the H2 tests |
| docs | `docs/skyve-12-changes.md` (upgrade notes), `docs/architecture-design.md` (a short "Agent service" section), this plan, plan_agent_mcp.md (1a's results and the accepted decisions) |

Dependency direction holds: the contract and the token store are in skyve-ext, the implementation and transport in
skyve-web, assembly and admin metadata in skyve-war. `EXT` reaches the implementation only through the singleton.

## Dependencies

- **None blocking.** Branch `agent-1a` off `cockpit` e51e8317d2, which has phase 0 merged (its conversation package
  and `ViewGuard`) and the SAIL jar and `<scenario>` changes.
- **Phase 0's code** is touched in one place: `ConversationValues` moves to `AgentValues` and the conversation engine
  imports it. With decision 50 applied there, phase 0's observations write `20.00` where they wrote `20.0`; any test
  that pins the old text is updated in the same stream.
- **Phase 1b** consumes this layer: it adds the conversation tools to the registry, `write` to `AgentScope`, the agent
  conversation cache keyed by `AgentPrincipal.key()`, and fills `conversationId` and (where it knows it) `actionName`.
- **The cockpit** must not change `<cockpitRoles>`' shape meanwhile; `<agentRoles>` follows it.

## Backward compatibility

Additive, and off by default.

- **Schema.** `ADM_AgentToken` is a new table. `ADM_Audit` gains three nullable columns with no default and no index
  (decision 25): `ddlSync` adds them; PostgreSQL, SQL Server, MySQL 8 and H2 change only the definition; MySQL 5.7
  rebuilds the table (twice its disk). The upgrade note gives the DDL for sites without `ddlSync`. Existing audit rows
  stay null. Archived audit lines read back with nulls; `AuditDocumentConverter` indexes the new fields only when set.
  `RestoreJob` builds inserts from the CSV header (`RestoreJob.java:461-520`), so an older backup restores into the new
  schema.
- **Generated code.** `Audit.java` gains three properties; `AgentToken.java` is new. Nothing extends them.
- **Public API.** `User` gains two default methods (`canUseAgents()` false, `getActedBy()` null), so other `User`
  implementations compile unchanged; `UserInjectable` delegates both. `org.skyve.agent` is a new package. `EXT` gains
  one static method.
- **Metadata format.** `customer.xsd` gains an optional `<agentRoles>` after `<cockpitRoles>`; existing customer files
  stay valid. A new admin role and document: an application that already has an `admin.AgentUser` role or
  `AgentToken` document of its own (unlikely) renames it.
- **Downstream applications** carry their own `web.xml` and `SpringSecurityConfig`. Until they add the servlet and
  the matcher, `/mcp` does not exist for them, which is safe. The upgrade note gives both blocks.
- **Audit views.** A customer that overrides `admin.Audit`'s views sees the new fields only after adding them.
- **No change** to `SmartClientListServlet`, `RestService`, the renderers, sessions, CSRF or the browser's caches.
- **Phase 0's endpoint** writes decimals at scale (decision 50). It is off by default and unreleased.

## Current state observed

Full notes with every cite: `~/skyve-sail-work/agent-1a/research.md`. The facts the design rests on:

### Authentication

- Spring Security has no bearer or API-key support. `/rest/**` is `permitAll` because "these will have Servlet Filters
  to secure" (`SpringSecurityConfig.java:108`); `GET /**` is `permitAll` (166), `POST /**` `authenticated` (168),
  anything else `denyAll` (170); CSRF and HTTP Basic are off (190-191). `/conversation` is `authenticated` (154).
- `/rest/*` is mapped to `ForbiddenFilter` with a warning that RestService's writes check no permissions
  (`web.xml:311-327`). `RestService.query` checks `canReadDocument` only (`RestService.java:456`), not
  `EXT.checkAccess`, so any module query is reachable through it when enabled.
- The REST Basic filter shows the sessionless way to a user: `retrieveUser(name)` then `persistence.setUser(user)`
  (`BasicAuthFilter.java:97-104`). `LocalDataStoreRepository.retrieveUser` builds a fresh `UserImpl` with roles and
  menus and throws `SecurityException` for an inactive user or one with no roles (`LocalDataStoreRepository.java:100-129,
  231`). `persistence.setUser` applies the data-scope filters (`AbstractHibernatePersistence.java:1061, 1200-1236`).
- The session way, `WebUtil.processUserPrincipalForRequest`, creates a session, records a login and notifies the
  customer (`WebUtil.java:104-158`): not for token requests.
- The cockpit refuses the public user from the principal's name first (`CockpitServlet.java:444-448`).
- Remember-me tokens (`admin.UserToken`, SQL in `SkyveRememberMeTokenRepository`) are Spring's shape and not reusable.

### Phase 0

- `ConversationServlet` gates on a setting then a role (139-143), takes the session's CSRF token (151-156), caps the
  body at 64 KiB (92), locks a conversation (`busy`, 174-185), and answers `{error:{code,message}}`. Its users come from
  the session; its conversations are bound to the HTTP session (`StateUtil.getCachedConversation`, 94-...).
- `ConversationValues` is package-private and writes decimals as `BigDecimal` (`encode`, 194-208), hence `20.0`.

### The feature-role switch

- `<cockpitRoles>` (commit 9a59d0caab): `CustomerMetaData` (52-55, 331-335, 591-594), `CustomerImpl.getCockpitRoles`
  (1629), `LocalDesignRepository.validateFeatureRoles` (382), `XMLMetaData` (1429), `User.canUseCockpit()` default
  false (`User.java:389-398`), `UserImpl` (924-926), `SuperUser` false (198), `UserInjectable` (388), `FluentCustomer`
  (440-500), both `customer.xsd` copies, `demo.xml:23-25`. `<agentRoles>` copies each of these.
- The service pattern: `Cockpit`, `CockpitStaticSingleton`, `EXT.getCockpit()` (`EXT.java:215-217`), set in
  `SkyveContextListener.configureServiceFactories` (1265); tests set it in `InternalBaseH2Test`.

### Discovery and access

- `User.getAccessibleModuleNames()`, `getModuleMenu`, `canReadDocument`, `canAccess(access)` in any UX/UI and
  `canAccess(access, uxui)` (`UserImpl.java:600-637, 885, 994-1005`).
- The ACL is built from the user's menus, each reachable document's views for every router UX/UI, and role
  `<accesses>` (`AccessProcessor.java:161-244`).
- Attributes carry `sensitivity`; `secret` marks admin.User's password fields (`User.xml:19-66`).

### Queries

- `SmartClientListServlet` checks `EXT.checkAccess` (query, document or model aggregate, 222-241) and
  `canReadDocument` (305). It accepts a filter on any binding of the document (841, 1175) and any sort binding (318),
  which `DocumentQueryListModel` turns into an ordering on any binding (232-234). Rows are sanitised by
  `OWASP.sanitiseAndEscapeListModelRows(beans, columns, false)` (713).
- `DocumentQueryListModel.fetch` pages, counts with a summary query, and refuses nothing (200-247).

### Audit

- `RDBMSAuditInterceptor.audit` is the only writer of `ADM_Audit` (86-120); it sets `userName` from `p.getUser()`
  (115). It runs for customers that list it (`demo.xml:27`, `test.xml:26`, `test2.xml:17`).

### Caches

- `state.conversations` and `state.sessions` in skyve.json (235-266), created by `DefaultCaching` (142-158). 1a adds no
  cache; 1b adds the agent one (decisions 48, 49).

### The MCP specification (live, revision 2026-07-28, read 9 December 2026)

- **Authorization**: optional; when supported over HTTP, SHOULD conform. A conforming server MUST serve Protected
  Resource Metadata naming at least one authorisation server, MUST validate the token's audience, MUST answer 401 for
  a missing, invalid or expired token, 403 for insufficient scope or permissions, MUST NOT accept a token in the query
  string, and MUST NOT accept or pass on other tokens.
- **Streamable HTTP**: one POST endpoint; servers MUST validate `Origin` (present and invalid → 403); a notification
  gets 202; a request gets `application/json` or an SSE stream; `MCP-Protocol-Version` MUST match the body's
  `_meta` version, else 400 `HeaderMismatch` (-32020); an unsupported version gets 400 with
  `UnsupportedProtocolVersionError` (-32022, `data.supported`); an unknown method gets **404** with -32601;
  `Mcp-Method` (every request) and `Mcp-Name` (`tools/call`) are required and checked against the body (base64 form
  `=?base64?...?=` decoded first). GET and DELETE SHOULD get 405; `Mcp-Session-Id` is ignored and never minted.
- **Versioning**: per-request version, no handshake; servers MUST implement `server/discover`; a dual-era server MAY
  answer `initialize` and serve legacy clients on the same endpoint.
- **Tools**: `structuredContent` SHOULD be mirrored as text; an `outputSchema` binds the result; execution errors are
  `isError: true`; `tools/list` MAY vary by the authorisation presented; servers MUST rate limit tool invocations and
  implement access controls.
- The prototype (`~/skyve-sail-work/agent-mcp/.../McpServer.java:140-280`) served both eras, checked Origin, answered
  405 and 202 and -32022, and did not check the request metadata headers. 1a does.

## Implementation plan

### Layers

As the programme's "Layers of the agent service", for 1a:

| Layer | 1a |
|---|---|
| 1. Transports | `McpServlet` (`/mcp`). REST later, over the same `call` |
| 2. Tool registry | `AgentTools`: four fixed tools, filtered by the principal's scopes |
| 3. Policy gate | In `DefaultAgentService.call`: scope, rate limit, refusal mapping, the call's log line |
| 4. Agent service layer | `AgentDiscovery` (three discover tools), `AgentQuery` (the read tool), `AgentValues` |
| 5. Skyve as it is | Repository, `User` ACL and permissions, `DocumentQueryListModel`, persistence and its data scope |

### Contracts fixed here

So the streams need not wait for each other. Names are final unless the orchestrator changes them for every stream.

skyve-core, `org.skyve.metadata.user.User`:

```java
/** True when the user's customer lists one of the user's roles in its <agentRoles>. Default false. */
default boolean canUseAgents() { return false; }
/** The agent acting for this user in this request, as the audit records it, or null when the user acts. */
default @Nullable String getActedBy() { return null; }
```

`UserImpl` adds `canUseAgents()` (roles intersect `CustomerImpl.getAgentRoles()`), a field `actedBy` with
`getActedBy()` and `setActedBy(@Nullable String)`. `SuperUser.canUseAgents()` is false.

skyve-ext, `org.skyve.agent` (public):

```java
public enum AgentScope { read }   // 1b adds write

/** Who is acting: an agent for a user. key is stable per agent (per token) and is 1b's conversation cache key. */
public record AgentPrincipal(@Nonnull User user, @Nonnull String key, @Nonnull String actedBy,
								@Nonnull Set<AgentScope> scopes) {}

public record AgentTool(@Nonnull String name, @Nonnull String title, @Nonnull String description,
						@Nonnull Map<String, Object> inputSchema, @Nonnull Map<String, Object> outputSchema,
						@Nonnull AgentScope scope) {}

/** Either a result (refusal null) or a refusal (code and message); retryAfterSeconds only for rateLimited. */
public record AgentAnswer(@Nullable Map<String, Object> result, @Nullable String code, @Nullable String message,
							int retryAfterSeconds) {}

public interface AgentService {
	/** The principal for a bearer token, its user set as the thread's persistence user; null if refused. */
	@Nullable AgentPrincipal authenticate(@Nonnull String token);
	/** The tools the principal may call, in a fixed order. */
	@Nonnull List<AgentTool> tools(@Nonnull AgentPrincipal principal);
	/** Runs one tool through the gate, on the thread's persistence, whose user must be the principal's. */
	@Nonnull AgentAnswer call(@Nonnull AgentPrincipal principal, @Nonnull String tool, @Nonnull Map<String, Object> arguments);
}
```

`authenticate` distinguishes nothing to its caller beyond null; the reason is logged. The servlet needs one more
fact, 401 against 403, so `authenticate` throws `SecurityException` when the token is good but its user may not use
agents (no agent role, public user), and returns null for a missing, unknown, expired or revoked token or an
inactive user. Documented on the method.

`org.skyve.impl.agent.AgentServiceStaticSingleton` (`get` throws if unset, `set`), and
`EXT.getAgentService()`. `SkyveContextListener.configureServiceFactories` sets `new DefaultAgentService()`;
`InternalBaseH2Test` sets it for tests.

skyve-ext, `org.skyve.impl.agent.AgentTokens` (static, used by `DefaultAgentService` and the admin action):

```java
static @Nonnull String issue(@Nonnull User user, @Nonnull String name, int days)   // plaintext, once
static @Nullable TokenRow find(@Nonnull String token)   // by SHA-256 hash, any customer; null when unknown
record TokenRow(String bizId, String customerName, String userName, String name, AgentScope scope,
				Timestamp expires, Timestamp lastUsed) {}
static void touch(@Nonnull TokenRow row)   // lastUsed, at most every 5 minutes, own transaction, plain SQL
```

`ADM_AgentToken` columns (S1 generates them; S2 and S3 code against them): `bizId`, `bizCustomer`, `bizUserId`,
`user_id`, `name`, `tokenHash`, `scope`, `issued`, `expires`, `lastUsed`.

`admin.Audit` attribute names: `actedBy`, `actionName`, `conversationId` (P7).

Tool names: `describeSystem`, `describeDocument`, `searchMetadata`, `query` (P8). Refusal codes: `notFound`,
`security`, `badRequest`, `typeMismatch`, `unsupported`, `rateLimited`.

### The switch: `<agentRoles>`

Copy `<cockpitRoles>` through every file of commit 9a59d0caab that is not the cockpit's own: `CustomerMetaData`
(propOrder after `cockpitRoles`, wrapper element, population), `CustomerImpl.getAgentRoles()`,
`LocalDesignRepository` validation, `XMLMetaData` empty-element removal, `FluentCustomer` (add, remove, clear, find),
both `customer.xsd` copies, `User`, `UserImpl`, `SuperUser`, `UserInjectable`. The tests of that commit are the
template for the new ones.

In admin.xml, the role `AgentUser`: documentation ("Lets agents act for the user, with the user's own permissions,
through tokens the user issues, when the customer lists this role in `<agentRoles>`"), the description key, and
privileges `AgentToken` `CR_DU` (create, read, delete, own rows only) plus a menu item "Agent Tokens" (list of
`AgentToken`). `SecurityAdministrator` gains `AgentToken` `_R_DC` and the same menu item. `demo.xml` lists
`admin.AgentUser` in `<agentRoles>`.

### Tokens: `admin.AgentToken`

- **Document**: `ADM_AgentToken`, `<audited>true</audited>` (issue and revoke show in the audit), bizKey `{name}`.
  Attributes: `user` (association to `User`, required, set by the bizlet to the issuing user, never changed), `name`
  (text 100, required: what the user calls the agent), `days` (integer, not persistent, `usage="view"`, 1 to 90,
  default 30), `tokenHash` (text 64, `sensitivity="secret"`, `audited="false"`, `<index>database</index>`), `scope`
  (enum, one value `read`, required), `issued`, `expires` (timestamps, required), `lastUsed` (timestamp).
- **Issue**: the user opens "Agent Tokens", New, names it and picks the days, and presses the `Issue` action, which
  refuses (fail loudly, a validation message) unless the user can use agents, is not the public user, and holds fewer
  than 10 unexpired tokens. It calls `AgentTokens.issue` (32 bytes from `SecureRandom`, `skyve_` + base64url,
  SHA-256 hex stored), saves, and shows the plaintext once **in the response's message, not in a bean attribute**: the
  conversation cache can be disk-backed (`state.conversations.diskSizeGB`), and a bean attribute would be serialised
  into it. A test checks that the cached conversation holds no plaintext. `SecurityUtil.log("Agent Token Issued",
  ...)` with the token's name and id, never the token.
- **Revoke**: Delete in the list or the view; `SecurityUtil.log("Agent Token Revoked", ...)`. A security
  administrator sees every token of the customer (customer scope) and can delete any; a user sees only their own
  (user scope).
- **Authenticate** (`DefaultAgentService.authenticate`): strip `Bearer ` (case-insensitive scheme, RFC 6750), refuse
  a token that does not start `skyve_` or is not 49 characters before touching the database, hash it, `AgentTokens.find`.
  Null when unknown or expired. Then `retrieveUser(customer + "/" + userName)` (a `SecurityException` from an inactive
  or role-less user becomes null); `isPublicUser` → `SecurityException`; `! user.canUseAgents()` →
  `SecurityException`. Set `actedBy` on the user (P7), `AgentTokens.touch`, and return the principal with key
  `token:<bizId>` and the token's scopes.

### The request

`McpServlet.doPost`, in order. Each refusal is answered at once, nothing after it runs.

1. `noCache` (as phase 0). Never `request.getSession(true)`; a session cookie the request carries is ignored, and no
   session is created (tested).
2. **Origin**: absent, or equal to the origin of `Util.getServerUrl()`; otherwise 403 with a JSON-RPC error with no
   `id`.
3. **Body**: at most 64 KiB, one JSON object (a batch, an array, gets 400 -32600; unparseable 400 -32700).
4. **Token**: an `Authorization: Bearer` header, else 401 `WWW-Authenticate: Bearer realm="Skyve"`. A token in the
   query string is never read. `authenticate` in its own short transaction: null → 401 with
   `error="invalid_token"`; `SecurityException` → 403.
5. **Request metadata**: for a request whose `params._meta` names a modern version, `MCP-Protocol-Version` must equal
   it and `Mcp-Method` must equal `method`; for `tools/call`, `Mcp-Name` (decoded from `=?base64?...?=`) must equal
   `params.name`. Missing or mismatched → 400 -32020. A version Skyve does not speak → 400 -32022 with
   `data.supported` (`2026-07-28`, `2025-11-25`, `2025-06-18`, `2025-03-26`). A legacy request (no `_meta` version)
   is not held to the modern headers.
6. **Notifications** (no `id`) → 202, no body.
7. **Dispatch**: `initialize` (legacy: protocol version, `tools` capability, server info, instructions; no session id
   minted), `ping`, `server/discover` (supported versions, capabilities, server info, instructions), `tools/list`
   (`service.tools(principal)`), `tools/call`. Anything else → 404 -32601. A modern result carries
   `"resultType": "complete"`.
8. **`tools/call`**: `AbstractPersistence.get()`, `evictAllCached`, `begin`, `setUser(principal.user())`, then
   `service.call(...)`, then **always `rollback()`**, then `commit(true)` to close, as phase 0's finally does. A read
   request therefore cannot change data even if code it reaches tries to. An unknown tool name → -32602 (a protocol
   error, per the spec). `rateLimited` → 429 with `Retry-After` and a JSON-RPC error. Any other refusal → a tool
   result with `isError: true`. An exception → -32603 with a logged reference (`WebErrorUtil`), never its message.
9. Answer `application/json`. No SSE in 1a (allowed: the server chooses per request).

GET and DELETE → 405 with `Allow: POST`. Spring Security: `.requestMatchers("/mcp").permitAll()` beside `/rest/**`,
with the comment that the servlet authenticates the bearer token itself, so that DELETE reaches the servlet's 405 and
POST is not sent to the login page. web.xml declares `McpServlet` at `/mcp` with the comment "comment both out to
remove the endpoint from the whole installation", as phase 0 and the cockpit do.

### The gate

`DefaultAgentService.call(principal, tool, arguments)`:

1. The thread's persistence user is the principal's user (`==`), else `IllegalStateException`: fail loudly.
2. The tool exists and the principal has its scope, else `notFound` (an unknown tool never reaches here from MCP).
3. Rate limit: a fixed one-minute window per `principal.key()` in a `ConcurrentHashMap` of small counters; windows
   older than two minutes are removed as the map is used, so it holds at most the tokens used in the last two minutes.
   Over 120 → `rateLimited` with the seconds to the window's end.
4. Run the tool. A `SecurityException` from Skyve → `security`; the tool's own refusals as thrown; anything else
   propagates to the transport.
5. One log line (P6): key, user, tool, module, document or query, rows, milliseconds; never a value.

### The tools

Access in every tool is the user's ACL in any UX/UI (P4) plus document permissions. Anything the user cannot see
answers `notFound`, the same as something that does not exist, so names do not leak. An attribute with
`sensitivity="secret"` is never sent, by name or value: an agent gets the user's permissions or fewer.

**What the user can see** (one helper, used by all four):

- a module: in `getAccessibleModuleNames()`;
- a document: `canReadDocument` and (`canAccess(singular)` or `canAccess(documentAggregate)`), in a visible module;
- a query: `canAccess(queryAggregate(module, query))` and `canReadDocument` of its driving document; a document's
  default query: `canAccess(documentAggregate)` and `canReadDocument`.

**`describeSystem`** `{}` → `{application, customer, user: {name, contactName}, modules: [{name, title, lists: [{query
| document, title, document, module}], documents: [{module, name, singularAlias, pluralAlias, description}]}],
instructions}`. Modules in the user's menu order; lists from the user's menu items that list something (query,
document, in groups flattened with their group titles as a `path`); documents the user can see.

**`describeDocument`** `{module, document}` → `{module, document, singularAlias, pluralAlias, description, bizKey:
"what the bizKey shows", attributes: [{name, displayName, description, type, required, length, scale, values:
[{code, description}], document, module}], queries: [{module, name, description, columns}]}`. `type` is Skyve's
attribute type name (`text`, `decimal2`, `bool`, `association`, ...; decision 50); `values` for enumerations and
constant domains; `document` and `module` for associations and collections. `usage="view"` attributes and `secret`
ones are left out. `queries`: the document's default query and the module queries over it that the user can reach,
each with its columns `{name, binding, title, type, sortable, filterable}`.

**`searchMetadata`** `{text, limit?}` → `{hits: [{kind: module | document | attribute | query, module, document?, name,
title}]}`. Case-insensitive substring of `text` (2 to 100 characters) in names, titles, aliases, display names and
descriptions of what the user can see; at most `limit` (default 20, at most 50), modules, then documents, then queries,
then attributes, each in name order.

**`query`** `{module, query? | document?, filter?: [{binding, op, value}], sort?: [{binding, direction}], start?,
limit?}` → `{module, query, document, columns: [...], rows: [{bizId, bizKey, values: {<column>: typed}}], start, limit,
totalRows, more}`.

- Exactly one of `query` and `document` (a document means its default query, as the list servlet does).
- Refused `unsupported`: an aggregate query; a query whose `from` or `filter` clause names a parameter (`:name`).
- `filter`: AND of terms. `binding` must be the binding of a column of this query that is filterable (and not an
  expression column, PR #371); `op` one of `equals`, `notEquals`, `greaterThan`, `greaterThanOrEqualTo`, `lessThan`,
  `lessThanOrEqualTo`, `contains`, `startsWith`, `endsWith`, `null`, `notNull`, `in`; `value` decoded by
  `AgentValues.decode` against the column's attribute (strict, never from display text; `in` takes an array of at
  most 100). Anything else `badRequest` or `typeMismatch`. **Stricter than the SmartClient list servlet**, which takes
  any binding of the document.
- `sort`: bindings of sortable columns of this query only; `direction` `ascending` or `descending`.
- `start` ≥ 0 (default 0); `limit` 1 to 100 (default 25).
- Built with `EXT.newListModel(query)`, `setStartRow`, `setEndRow`, `getFilter()` terms, `setSortParameters`,
  `fetch()`.
- Each row: `bizId`, `bizKey`, and each projected column's value through `AgentValues.encode` (Skyve types,
  decimals at scale). Columns bound to a `secret` attribute, and the flag comment, are left out. Strings go through the
  column's sanitisation as the list servlet's `sanitiseAndEscapeListModelRows(beans, columns, false)` does, with no
  HTML escaping (an agent reads JSON, and the JSON writer escapes for JSON).
- `more` is `start + rows < totalRows`.

Each tool's `inputSchema` and `outputSchema` are JSON Schema 2020-12 objects in `AgentTools`, with
`additionalProperties: false` on inputs. The `instructions` text (in `initialize` and `server/discover`) says: what
Skyve is, that everything runs as the token's user, to start with `describeSystem`, how to page, and that `notFound`
also means "not yours to see".

### `AgentValues`

Move `ConversationValues` to `org.skyve.impl.web.service.agent.AgentValues` (public class, package-level methods made
public only as the two packages need), update the conversation engine's imports, and change `encode` for decimals to
a `BigDecimal` at the type's scale (`setScale(2|5|10)` of the value, never rounding a stored value: a stored value has
that scale already). Check that Skyve's `JSON.marshall` writes a `BigDecimal` as its plain text (`20.00`), and if it
does not, write the answer with a writer that does; a test pins `20.00` in both a query row and a phase 0 observation.

### The audit columns

- `Audit.xml`: `actedBy` (text 254, `sensitivity="personal"`), `actionName` (text 128), `conversationId` (text 36);
  display names in the five i18n bundles (de is Latin-1: `grep -a`).
- `RDBMSAuditInterceptor.audit`: `a.setActedBy(u.getActedBy())`, with `u` already a local (no repeated getter).
- `Audit/views/edit.xml` and `views/desktop/edit.xml`: the three as read-only rows under "User". `qAudits` gains
  `actedBy` as a hidden column.
- `AuditDocumentConverter`: index each of the three only when not null.
- Regenerate the domain (`DomainGenerator` in the mirror, as recorded in memory).

### Streams

Built as the cockpit phases were: sub-agents in streams, each in its own worktree and rsync'd Maven mirror, merged
into `agent-1a` by the orchestrator after its gate. Product-code streams on Opus; one combined review per stream; one
Opus correctness review of the token path and the gate before the phase gate. Streams touch only the files they own.

| Stream | Builds | Owns | Waits for |
|---|---|---|---|
| S1 `1a-identity` | Steps 1 to 4 | skyve-core switch files and their tests; `User`, `UserImpl`, `SuperUser`; `UserInjectable`; `org.skyve.impl.agent.AgentTokens`; every admin metadata change (`admin.xml`, `AgentToken/**`, `Audit.xml`, Audit views, `RDBMSAuditInterceptor`, `AuditDocumentConverter`), all generated domain, both `customer.xsd`, `demo.xml`, the five i18n bundles; tests `AgentTokenH2Test`, `AuditActedByH2Test`, the switch's core tests | Nothing |
| S2 `1a-service` | Steps 5 to 7 | `org.skyve.agent` (skyve-ext), `AgentServiceStaticSingleton`, `EXT.getAgentService()`; skyve-web `org.skyve.impl.web.service.agent` (`DefaultAgentService`, `AgentTools`, `AgentDiscovery`, `AgentQuery`, `AgentValues`); the conversation package's imports and its value tests; `SkyveContextListener`; `InternalBaseH2Test`; tests `AgentDiscoveryH2Test`, `AgentQueryH2Test`, `AgentParityH2Test`, `AgentGateTest`, `AgentValuesTest` | The contracts above; S1 merged before its final gate (it needs `canUseAgents`, `actedBy` and the generated `AgentToken`) |
| S3 `1a-mcp` | Steps 8 to 10 | `org.skyve.impl.web.service.agent.mcp` (`McpServlet`, its JSON-RPC and header helpers); `web.xml`; `SpringSecurityConfig` and `SpringSecurityConfigAccessTest`; tests `McpServletH2Test`, `McpProtocolH2Test`, `McpClient` (test helper); the real-client script in `~/skyve-sail-work/agent-1a/`; `docs/skyve-12-changes.md`; the "Agent service" section of `docs/architecture-design.md` | S1 and S2 merged |

S1 owns all metadata and generated code, because two streams regenerating the admin domain would conflict in
`admin_orm.hbm.xml` and `AdminDocument`.

### Order

1. **Wave 1**: S1 and S2 start together. S2 builds against the contracts, with test principals made from test users
   directly (`new AgentPrincipal(user, "test:" + id, "agent test", Set.of(AgentScope.read))`), and merges S1 before
   its final gate to add the `authenticate` tests.
2. **Wave 2**: S3 starts when S1 and S2 are merged.
3. **Phase gate** (orchestrator): the AI validation plan in full, the acceptance checklist, the real-client run, and the
   edits to plan_agent_mcp.md listed under [Better engineering notes](#better-engineering-notes).

### Steps

1. **`<agentRoles>`** (S1). The core files and tests as listed in [The switch](#the-switch-agentroles); `User`
   default methods; `UserImpl` and `SuperUser`; `UserInjectable` delegates both; both XSDs.
2. **Admin metadata** (S1). `AgentUser` role, `SecurityAdministrator` additions, the menu items, `AgentToken`
   (document, list and edit views, `Issue` action, bizlet setting `user` on new and refusing changes to it), `Audit`
   attributes and views, `qAudits`, the i18n rows, `demo.xml`. Regenerate the domain. `generateDomain` validation
   passes.
3. **`AgentTokens`** (S1). `issue`, `find`, `touch`, hashing, format; the `Issue` action and its message; the
   `SecurityLog` entries. `AgentTokenH2Test`: plaintext shown once and never stored (database and cached conversation
   checked); hash stored; 10-token cap; expiry; a user cannot see or delete another's token; a security administrator
   can; a user without an agent role, and the public user, are refused `Issue`.
4. **The audit columns** (S1). Interceptor and converter. `AuditActedByH2Test`: a save by a user with `actedBy` set
   writes it; without, null; `actionName` and `conversationId` null; an archived line without the fields reads back.
5. **The contract and singleton** (S2). `org.skyve.agent`, the singleton, `EXT.getAgentService()`, the listener and
   test base.
6. **`AgentValues`** (S2). The move, decision 50's scale, the conversation engine's imports; `AgentValuesTest` (the
   old `ConversationValuesTest` moved) plus scale cases; phase 0's H2 tests pass with any `20.0` expectation changed to
   `20.00`.
7. **The gate and the tools** (S2). `DefaultAgentService`, `AgentTools` (schemas, instructions), `AgentDiscovery`,
   `AgentQuery`, `authenticate`. Tests in [AI validation plan](#ai-validation-plan).
8. **`McpServlet`** (S3). [The request](#the-request) in full; web.xml; the Spring matcher and its access test row.
9. **Servlet tests** (S3). `McpServletH2Test` and `McpProtocolH2Test` through the real servlet, as phase 0's
   `ConversationServletH2Test` does with Spring's mock request, signed in by token only.
10. **Real client and notes** (S3). The script and its run on a deployed server (see the validation plan); the upgrade
    notes; the architecture section.
11. **Phase gate** (orchestrator).

### Gate for each stream

| Stream | Gate |
|---|---|
| S1 | Its tests; the cockpit's switch tests unchanged and passing; `generateDomain` clean; every changed line covered; Sonar 0 on changed lines; ECJ 0 new |
| S2 | Its tests, phase 0's conversation tests, and the refusals in its scope shown red; coverage; Sonar 0; ECJ 0 new |
| S3 | Its tests; `SpringSecurityConfigAccessTest`; `ConversationServletH2Test` and the cockpit servlet tests unchanged and passing; the real-client run recorded; coverage; Sonar 0; ECJ 0 new |
| Phase gate | Everything merged and rerun together: the full unit and H2 suite, the acceptance checklist, every refusal red, one Opus correctness review of `authenticate`, the gate and `McpServlet` with its findings fixed |

## Acceptance checklist

The switch and tokens:

- [x] A customer with no `<agentRoles>` (`test`, `test2`) refuses every `/mcp` request of its users with 403, even with
      a valid token row (made directly in the test). Off by default.
- [x] In `demo`, a user without `admin.AgentUser` cannot issue a token; with it, can; the token works; with the role
      removed, the same token answers 403 on the next request.
- [x] A token is shown once and stored only as its hash; the cached conversation holds no plaintext.
- [x] An expired token, a revoked (deleted) token, an unknown token, a token in the query string and no token each
      answer 401 with `WWW-Authenticate: Bearer`; an inactive user's token answers 401.
- [x] The public user cannot be issued a token, and a public user's token row (made directly) answers 403.
- [x] A user sees and deletes only their own tokens; a security administrator sees and deletes all of the customer's.
- [x] Issuing and revoking each write a `SecurityLog` entry with no token text.

No more than the user (the read path):

- [x] For each of an `AppUser`, a `BasicUser` and a security administrator in `demo`, the modules, lists and documents
      that `describeSystem` and `searchMetadata` show are exactly those the user's ACL and permissions allow (computed
      independently in the test from `canAccess` and `canReadDocument`).
- [x] For each of those users and every query and document list they can reach, `query` returns the same rows (bizIds,
      order) and `totalRows` as `SmartClientListServlet` gives that user for the same list, page and sort.
- [x] An `AppUser`'s agent sees only their own `admin.Contact` rows (user scope); a data-group user only their group's.
      Different: the H2 customer gives `AppUser` no Contact list, so user scope is proven on `BasicUser`'s Tag list
      and data-group scope on `kitchensink.ListAttributes` for a user in a group.
- [x] A query, document or module the user cannot reach answers `notFound`, as one that does not exist does.
- [x] A filter or sort on a binding that is not a filterable or sortable column of the query is refused, including a
      binding of the document that the list does not show.
- [x] No `secret` attribute is sent by `describeDocument`, `searchMetadata` or `query`.
- [x] An aggregate query and a query with parameters are refused `unsupported`.
- [x] A tool call ends in a rollback: a test list model that saves a bean during `fetch` leaves no row.
      Different: shown with a substitute service that saves during the call, through the real servlet.

The transport:

- [x] A 2026-07-28 client works with no `initialize`: `server/discover`, `tools/list`, `tools/call`, each result with
      `resultType`.
- [x] A 2025-11-25 client works: `initialize`, `notifications/initialized` (202), `tools/list`, `tools/call`; no
      `Mcp-Session-Id` minted.
- [x] Missing or mismatched `MCP-Protocol-Version`, `Mcp-Method` or `Mcp-Name` on a modern request → 400 -32020; a
      base64 `Mcp-Name` is decoded; an unknown version → 400 -32022 with `supported`; an unknown method → 404 -32601;
      an unknown tool → -32602.
- [x] A foreign `Origin` → 403; GET and DELETE → 405; a batch → 400; a body over 64 KiB → 400.
- [x] The 121st call in a minute on one token → 429 with `Retry-After`; another token is not affected.
      Changed at the phase gate: every authenticated request counts, not only tool calls (FOR-MIKE 8).
- [x] No HTTP session is created by any `/mcp` request, and a session cookie on the request is ignored.
- [x] A real MCP client (the official SDK or Inspector, and Claude Code) lists the tools and runs each against a
      deployed server, for the modern era and, where the client allows, the legacy one.

Values and audit:

- [x] Decimals come back at scale (`20.00`) in `query` rows and in phase 0's observations; dates, times, enums and
      associations as `AgentValues` says.
- [x] `ADM_Audit` has the three nullable columns after `ddlSync` on H2; an audited save by a user with `actedBy`
      records it; any other save leaves the three null; the Audit view shows them.

Refusals shown red: each check named in the AI validation plan's "red" list fails its test with the check patched
out, on the final tree.

## Better engineering notes

- **Cost per request.** Each token request runs `retrieveUser` (two SQL queries and the menus) and, on first
  `canAccess`, the ACL over every reachable view for every UX/UI. Measure in the real-client run (P50 and P95 of
  `tools/call`). If it matters, cache the built `UserImpl` per token for a short time (a small Ehcache, cleared on
  revoke and role change), likely beside 1b's agent conversation cache. Not in 1a.
- **Found, not fixed (browser path).** `SmartClientListServlet` accepts a filter on any binding of the document and a
  sort on any binding (`SmartClientListServlet.java:318, 841, 1175`; `DocumentQueryListModel.java:232-234`), so a user
  can probe fields their list does not show. 1a's `query` is stricter. Worth its own fix, with care for lookups and
  grids that filter on hidden bindings legitimately.
- **Found, not fixed (REST).** `RestService.query` does not call `EXT.checkAccess` (`RestService.java:413-480`), so any
  module query is reachable when REST is enabled. Recorded beside the existing web.xml warning.
- **OAuth later** (P1 b or c): a new way to make an `AgentPrincipal`, plus Protected Resource Metadata at
  `/.well-known/oauth-protected-resource/mcp`. No tool changes.
- **Rate limits per node** (P5): a cluster multiplies them. A shared counter is a later concern.
- **`actedBy` on the user** is right for token requests, which always build a fresh `UserImpl`. Phase 6's in-process
  assistant acts for the session's user, whose `UserImpl` is shared across the user's tabs: it must act on a copy, or
  every browser save would be recorded as the assistant's. Note for phase 6's plan.
- **The `secret` rule** withholds more than the user's own list may show (an admin query that projects a `secret`
  attribute). That is "or fewer", on purpose.
- **SSE answers** are not needed for 1a's short reads. 1b may want progress for long operations.
- **Edits to plan_agent_mcp.md** at the phase gate: record 1a's results under the implementation table; add the
  accepted P1 to P9 as decisions 57 onward; in "Current state observed", note the two weaknesses above; under Phase 0
  results' 1b points, note that `AgentValues` already writes decimals at scale and that the principal key is
  `token:<bizId>`.

## AI validation plan

Build and test in an rsync'd mirror of the worktree, never in the shared checkout; regenerate the domain in the mirror
with `DomainGenerator`. Run the batch Eclipse analysis and local Sonar on changed lines before each merge.

**Unit tests (no database).**

- skyve-core: `<agentRoles>` in `CustomerMetaData` (load, validation of a bad role), `CustomerImpl`, `XMLMetaData`,
  `FluentCustomer`, `UserImpl.canUseAgents` (with and without the role, a customer with none), `SuperUser`, `User`
  defaults.
- skyve-web: `AgentValuesTest` (every type both ways, decimals at scale, no rounding on input, `typeMismatch`);
  `AgentGateTest` (scope, rate limit window and reset, persistence-user mismatch throws); the header and base64
  helpers of `McpServlet`.

**H2 tests through the real code** (skyve-war, following test-patterns.md; `*H2Test`; `@Test` with `assertAll` for
tables of cases, never `@TestFactory`).

- `AgentTokenH2Test`, `AuditActedByH2Test` (S1).
- `AgentDiscoveryH2Test`, `AgentQueryH2Test` (S2): every tool argument rule above, every refusal code, typed values.
- `AgentParityH2Test` (S2): for `AppUser`, `BasicUser` and a security administrator in `demo` with data in
  `admin.Contact`, `admin.User` and kitchen-sink documents, two things.
  - Visibility: the tools' sets match the sets computed from `canAccess` and `canReadDocument`.
  - Rows: for every reachable list, the rows from `query` match those from `SmartClientListServlet` driven with a
    mock request for the same user (same page and sort).
- `McpServletH2Test` and `McpProtocolH2Test` (S3), through the real `McpServlet` with a token issued by
  `AgentTokens.issue`: every line of the transport part of the acceptance checklist, and the switch part.

**Refusals shown red.** On the final tree, patch out each check in turn, run its test, see it fail, restore. Record
each in AI validation results:

1. the token lookup (any string accepted);
2. the expiry check;
3. `canUseAgents` in `authenticate`;
4. the public-user refusal;
5. the per-customer switch (a customer with no `<agentRoles>`);
6. `canAccess` in the visibility helper;
7. `canReadDocument` in the visibility helper;
8. the column-only filter rule;
9. the column-only sort rule;
10. the `secret` rule;
11. the rollback after a tool call;
12. Origin;
13. the `Mcp-Name` check;
14. the rate limit;
15. no session created.

**A real MCP client.** Deploy the branch on WildFly with the run-skyve skill (its own port offset), demo customer, a
user with `admin.AgentUser`, a token issued through the UI.

1. A script in `~/skyve-sail-work/agent-1a/` drives `/mcp` with the official MCP SDK client (TypeScript through
   `npx`, or Python), recording the SDK version and the protocol version it speaks: discover or initialize, list,
   call each tool, a refused call. If the SDK can be pinned to a legacy version, run that era too.
2. The MCP Inspector CLI against the same server, with the bearer header.
3. Claude Code: `claude mcp add --transport http skyve-1a <url>/mcp --header "Authorization: Bearer <token>"`, then a
   prompt that needs `describeSystem` and a filtered `query`; keep the transcript.
4. Measure `tools/call` time (P50, P95 over 100 calls) for the cost note.

Record versions, outputs and timings in AI validation results.

**Coverage.** Every changed executable line covered by unit or H2 tests (the JaCoCo route in testing-and-coverage.md),
or explained.

## AI validation results

Built on branch `agent-1a` from `8afb5aaaae` (this plan) in three streams and a phase gate, 9 December 2026. Every
stream worked in its own worktree and rsync'd Maven mirror; the orchestrator merged them. Logs, decisions, review
reports and red evidence are in `~/skyve-sail-work/agent-1a/` (`ORCHESTRATION.md`, `decisions-*.md`, `gates/`).

**Commits.**

| Stream | Commits |
|---|---|
| S1 identity (steps 1 to 4) | `c98aff0f9f` the switch, tokens, audit columns; `a3832bf80c` review fixes; `ad29cbbd32` the token view used `created` (always true), so Issue never showed; `592a5f785a` phase-gate fixes; `fe9dec0621` list title |
| S2 service (steps 5 to 7) | `be6cb904d6` the contract, the gate, `authenticate` and the four tools; `099da76501` review fixes; `ba27f04b5c` phase-gate fixes |
| S3 MCP (steps 8 to 10) | `a5aba7d56e` `AgentService.instructions()`; `5ab7a6cc09` `McpServlet`, tests, docs; `647ff18aff` phase-gate fixes; `18b7bcc11e` the rate limit at authentication; `0c14ab0d7f` a test of what the trace writes |

**Final gate** (on `fe9dec0621`; `gates/final/r2`):

- Whole unit and H2 suite: 26,479 tests, 0 failures, 0 errors, 0 flakes (77 skipped, as on the base).
- Changed executable lines: 1,546 of 1,559 covered. Uncovered: 12 fail-loudly lines no test can reach (the wrap of
  `Document.newInstance`'s checked exception, no admin module, a non-persistent admin document, SHA-256 missing, the
  `default` of the decimal scale and precision switches, the wrap of a list model's checked exception, two phase 0
  refusals in `ConversationEngine`); and `AgentQuery.java:329`, the list model for a dynamic document, which no H2
  test lists.
- Eclipse (ECJ 3.41, every problem kind): 0 new against the base's 919.
- SonarQube: 0 issues on changed lines.

**Refusals shown red on the final tree** (`gates/final/reds/SUMMARY.txt`). Every one of the 15 in the plan's list,
and six added at the phase gate (revoke on password change, the token's user-id check, the stateless `/mcp` security
chain, trace redaction, token immutability, the bizKey rule), fails its test with the check patched out. Two variants
stayed green and were dealt with:
- removing `STATELESS` alone from the `/mcp` chain changes nothing, because nothing in that chain asks for a session;
  each way a session could be made is pinned by its own red;
- `log()` not calling the trace's masking helpers was not caught; a test now captures the trace output.

The streams showed their own refusals red as they built (S1 29, S2 60, S3 33 mutations; `gates/<stream>/red/`).

**Real clients** (`~/skyve-sail-work/agent-1a/real-client/RESULTS.md`). Deployed on WildFly 41.0.1 (offset 640), demo
customer, access control on, a token issued through the Agent Tokens view.

| Client | Protocol | Result |
|---|---|---|
| `@modelcontextprotocol/client` 2.5.0 | 2026-07-28 (`server/discover`, pinned and negotiated) | list, the four tools with output schema validation, a refused call (`isError`), an unknown tool (-32602) |
| `@modelcontextprotocol/sdk` 1.32.2 | 2025-11-25 (`initialize`, no session id) | the same |
| MCP Inspector CLI 2.18.0 | legacy and `--protocol-era modern` | list, calls, refused call |
| Claude Code 2.1.337, headless, `--mcp-config` (no change to the user's configuration) | | Sonnet called `describeSystem`, then a filtered, sorted `query` on `admin.Contact`, and answered correctly (3 turns) |

The 2026-07-28 client refused `tools/list` without the caching hints the revision requires (`ttlMs`, `cacheScope`),
so both discover and tools/list send them. The first run found `searchMetadata`'s output schema malformed; after the
fix every client validates all four. A SmartClient user sees the issued token in a modal note that stays until OK and
can be copied whole. A browser's session cookie sent to `/mcp` makes no session.

Latency with `trace.http` off (100 calls, warm): `query` P50 13.6 ms, P95 17.0 ms; `describeSystem` P50 44.0 ms, P95
53.8 ms; `ping` P50 8.5 ms. The tools themselves take 2 to 4 ms (`query`) and 33 to 37 ms (`describeSystem`); the
rest is `authenticate` on every request (token lookup, `retrieveUser`) and the transport. The per-token user cache in
Better engineering notes is the lever if this matters.

**Reviews.** One combined review per stream (Sonnet), then at the phase gate one Opus correctness review of the token
path, the gate and `McpServlet`, and the review-miner rubric, PR and code-slop reviews. No blocker in any. The
findings fixed include:
- `touch` leaked a connection on a failed write;
- a token could be rewritten through a generic save;
- `describeDocument` named documents the user cannot see;
- filters and sorts were uncapped;
- an exception during authentication fell through to the HTML error page;
- `/mcp` ran on the main Spring chain, where a browser's remember-me cookie made a session;
- the HTTP trace logged bearer tokens and cookies;
- a token outlived a password change.

**Found on the way, beyond the plan.**
- Customer scope lacked the `CR_DC` document permission, so a user holding `AgentUser` and `SecurityAdministrator`
  could not sign in (fixed in skyve-core).
- `Decimal2`, `Decimal5` and `Decimal10` gained a public `PRECISION`.
- A parity test left rows in another customer, which made an older test flaky (fixed).

**Changed from the plan.**
- Every authenticated request counts against the 120-a-minute limit, not only tool calls (decision 61 said calls).
- `authenticate` takes the bare token; the transport strips `Bearer`.
- A password change or reset revokes the user's tokens.
- A token's scope column is `varchar(4)`, which 1b's `write` will not fit.

These, and the open items, are in `FOR-MIKE.md` for Mike to confirm.

## User validation suggestions

1. In `demo`, give your user `admin.AgentUser`, open Admin, "Agent Tokens", issue one called "Claude Code" for 7 days,
   and copy it. Check that reopening the token shows no plaintext.
2. `claude mcp add --transport http skyve http://localhost:8080/skyve/mcp --header "Authorization: Bearer <token>"`,
   then ask Claude what it can see, and for contacts whose name starts with a letter, sorted by name.
3. Issue a token for an `AppUser` and ask for all contacts: only that user's own come back. Ask for the users list:
   it is not there.
4. Ask the agent to filter contacts on a field the contacts list does not show: it is refused.
5. Remove `admin.AgentUser` from the user: the next call fails with 403. Delete the token: 401.
6. Open `/mcp` in a browser: 405. `curl` it with `-H 'Origin: https://example.com'`: 403.
7. Save a record in the browser and open its audit: "Acted by" is empty. (1a's agents cannot save; 1b fills it from
   agent saves.)
8. Read P1 to P9 and answer them; the plan is written to the recommendations.
