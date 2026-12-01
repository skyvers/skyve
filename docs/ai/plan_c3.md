# Plan: C3 - Inbox

## Summary

C3 fills the cockpit's Inbox tab. The inbox holds the things that wait for the user to act on, such as flow activities
or timesheets to approve. Skyve does not know what those are. An application, and later Skyve Flows, supplies them
through an `InboxProvider`, which it registers for a customer from an `Observer`.

The cockpit asks the signed-in user's customer's providers for a count (the badge) and for items (the tab). It shows the
items grouped by provider and opens an item's link in the page: a record's edit view, or a list. The action is taken in
that view, as for any other view (the "Inbox (C3)" section of plan_cockpit.md). When a user's items change, the
application calls `EXT.getCockpit().inboxChanged(user)`. The cockpit forgets the cached count, pushes `inbox`, and the
panel fetches again.

C3 adds no table, no job, no servlet and no host change. It is a public API, an in-memory registry and count cache, two
read-only `GET` calls, the tab, and a stand-in provider in the kitchen sink that is registered by an observer in the
`demo` customer, as an application's would be.

This plan is the detailed design of "Inbox (C3)", "Push" and "Security" in [plan_cockpit.md](plan_cockpit.md), with
decisions 52 and 53 applied as written. It also applies decisions 12, 14, 15, 25, 32, 43 to 46, 56, 57, 60, 63, 65, 67
and the lessons of C2. Mike settled its open questions on 28 November 2026 (see [Open questions](#open-questions)).
Where the decisions leave something else open, this plan chooses and marks the choice **Proposed**.

| Deliverable | Where |
|---|---|
| `InboxProvider`, `InboxItem`, `InboxLink`, `InboxPage` and the registration and change calls on `Cockpit` | skyve-ext |
| The registry, the per-user count cache and the guarded provider call | skyve-ext |
| `GET /cockpit/inbox`, `GET /cockpit/inbox/items` and the real `counts.inbox` | skyve-ext, skyve-web |
| Validated links to a record or a list, built as Skyve router URLs | skyve-web |
| The `inbox` push from `inboxChanged` | skyve-ext |
| The Inbox tab, its strings, the new badge wording and the stand-in server's inbox | skyve-vue, skyve-web, skyve-war |
| The kitchen-sink stand-in provider, its observer in `demo` and three actions that drive it | skyve-war |
| H2 tests through the real servlet as real role users; a SAIL suite in both renderers | skyve-war |
| The C3 upgrade notes | docs |

Size: Small. Four streams in two waves, then the orchestrator's gate.

## Scope

### In scope

1. **The public API** (decision 52): `InboxProvider` (`name()`, `count(user)`, `items(user, page)`), the item, link and
   page types, `Cockpit.addInboxProvider(customer, provider)`, `Cockpit.removeInboxProvider(customer, name)`,
   `Cockpit.inboxChanged(user)` and `Cockpit.inboxChanged(userIds)`. `CockpitInjectable` delegates them (decision 53).
2. **The registry**: per customer, in memory, replacing a provider registered again under the same name.
3. **The guarded provider call**: each call wrapped, so that one that throws shows "could not load" in its group and is
   logged. A call over 2 seconds is logged.
4. **The per-user count cache**, kept until `inboxChanged` or 60 seconds, and bypassed and replaced whenever the Inbox
   tab is opened.
5. **The calls**: `GET /cockpit/inbox`, `GET /cockpit/inbox/items`, and the real `counts.inbox`.
6. **Links**: a record's edit view or a list, validated by the server against the customer's metadata and built into a
   Skyve router URL. Never an arbitrary URL.
7. **The push**: `inboxChanged` pushes `inbox` to the user, with no content (decision 14).
8. **The Inbox tab** and its stand-in server, and the badge's new wording, "need your attention".
9. **The kitchen-sink stand-in provider**, an observer for it in `demo`, and three view actions that change what it
   holds.
10. **Tests**: H2 tests through the real servlet as real `admin.BasicUser` users, Vitest tests, and a SAIL suite in both
    renderers.
11. **Upgrade notes** in `docs/skyve-12-changes.md` and `docs/sail.md`.

### Out of scope

- The Skyve Flows provider. It needs Flows on Skyve 10 (agent plan, phase P1). C3 fixes the contract it will meet, and
  the kitchen-sink stand-in is its executable example.
- Actioning an item inside the panel (approve, reject, snooze). The action is taken in the item's view.
- Read or unread state for inbox items. An item is waiting or it is gone.
- Any table, job or configuration setting.
- A timeout, a permit or a back-off for providers (see [Calling a provider](#calling-a-provider)).
- Push across several servers (decision 4), an inbox digest email, and presence.
- `Notification.Kind.inbox` stays as C1 left it, unused. Decision 25: the Inbox holds only provider items.

### Locked assumptions (from the decisions)

- Providers are registered per customer from an `Observer`, not found through CDI, and the cockpit asks only the
  signed-in user's customer's providers (decision 52).
- The service is reached through `EXT.getCockpit()` and `CockpitStaticSingleton`, and is not injected. A
  `CockpitInjectable` proxy exists for CDI beans (decisions 32 and 53).
- Methods only the servlet uses are on `InternalCockpit`, not on the public `Cockpit` (decision 67).
- The cockpit is off unless the customer lists `<cockpitRoles>` and the user holds one. The public user gets nothing
  (decision 12 and the servlet's `cockpitUser`).
- Push carries no content. A dropped push costs freshness, never correctness (decision 14).
- Error texts the panel shows as they are are i18n keys in the five bundles (decision 57).
- The panel is plain Vue with its own stylesheet, on SmartClient and the editorial template only (decisions 43 to 45).

### Decisions applied

| Decision | Where this plan applies it |
|---|---|
| 12, 45 | [Security](#security): `<cockpitRoles>` is the only switch; ecuador, diamond and ultima have no panel |
| 14 | [Push](#push): `inbox` carries no content |
| 15 | [Push](#push): the cache is cleared before the push; the contract for callers is in [The public API](#the-public-api) |
| 25 | [Scope](#out-of-scope): the Inbox holds only provider items |
| 32, 53 | [The public API](#the-public-api): `EXT.getCockpit()` and `CockpitInjectable` |
| 43, 44 | [The Inbox tab](#the-inbox-tab): plain Vue, the cockpit's own look |
| 46 | [The calls](#the-cockpit-calls): C3 has only `GET`s, so no new CSRF code; a `POST` is still refused |
| 52 | The whole plan |
| 56 | [Steps](#steps): Vitest for the tab's logic and the stand-in |
| 57 | [The calls](#the-cockpit-calls): one new servlet text, `cockpit.server.noSuchInbox`, an i18n key with no user data |
| 60 | [Upgrade notes](#upgrade-notes): the vue output changes, and Mike bumps the version at release |
| 63 | [The calls](#the-cockpit-calls): the inbox pages by offset; the reason is given there |
| 65 | [Security](#security): the public-user lookup fails closed, as in C1 and C2 |
| 67 | [The public API](#the-public-api): the registration and change calls are public, the reading calls internal |

Item text is plain text for the reason C2 gives (the panel builds text nodes). Decision 66 is about error messages,
which are markup, and does not apply to it.

## Affected modules

| Module | Changes |
|---|---|
| `skyve-ext` | In `org.skyve.cockpit`: `InboxProvider`, `InboxItem`, `InboxLink`, `InboxPage`, `Cockpit` (four methods), the package Javadoc. `CockpitInjectable` (delegates them). In `org.skyve.impl.cockpit`: `InboxRegistry` and `DefaultCockpitInbox` (package-private); `InternalCockpit` (three reading methods, `INBOX_CHANGED`, two nested records); `DefaultCockpit` (holds the registry, delegates); the package Javadoc |
| `skyve-web` | `CockpitServlet`: two `GET` routes, link validation and URL building, `counts.inbox`, `cockpit.server.noSuchInbox`; `HarnessView.COCKPIT_STRING_KEYS` and `HarnessViewTest` |
| `skyve-vue` | The Inbox tab in `src/cockpit/` (`InboxTab.vue`, `inbox.js`), `Cockpit.vue`, `cockpit.js`, `panel.js` (the button's tooltip), `strings.js`, `cockpit.css`, the stand-in (`standin.js`) and the dev page, and their Vitest tests |
| `skyve-war` | `customers/demo/demo.xml` (the observer); in `modules/kitchensink`: the provider, the observer and three actions, with their privileges and view entries; the `cockpit.inbox.*`, `cockpit.tab.attention` and `cockpit.server.noSuchInbox` rows and the changed `cockpit.button.unread` text in the five `i18n*.properties` bundles; H2 tests; the SAIL suite and the label changes in existing SAIL scripts |
| docs | `docs/skyve-12-changes.md`, `docs/sail.md`, and the edits to `plan_cockpit.md` listed at the end of this plan |

No change to `skyve-core`, `skyve-content`, `skyve-maven-plugin` or `skyve-tools`. No new servlet, so `web.xml`,
`SpringSecurityConfig` and the tests that list servlets are untouched (C1 added `/cockpit/*`). No change to the host
scripts (`header.js`, `harness.js`, `home.xhtml`, `desktop/util.js`, `prime/pf.js`) or the editorial template, so
neither `skyve-min.js` bundle is rebuilt. No new document, so no generated domain.

## Dependencies

- **C1 and C2 merged into `cockpit`, and the `c2-fixes` and `commit-warning` streams merged too.** C3's streams branch
  from the cockpit head after c2-fixes and commit-warning merge, and each stream merges that head again before its final
  gate. Those streams touch files C3 owns or imports: c2-fixes changes `cockpit.js`, `cockpit.css`, `standin.js`,
  `state.js`, `server.js`, `activity.js` and the vue tests (and removes plan citations from product comments);
  commit-warning changes `AbstractHibernatePersistence` and `docs/skyve-12-changes.md`. No commit is pinned.
- C3 uses `EXT.getCockpit()`, `CockpitStaticSingleton`, `InternalCockpit`, `DefaultCockpit`, `CockpitInjectable`,
  `CockpitServlet`, the push item and both push handlers, the panel and its `SKYVE.cockpit` contract, the stand-in
  server, `HarnessView.COCKPIT_STRING_KEYS` and C2's test base `util/AbstractCockpitServletH2Test`.
- **Nothing from the agent plan.** Flows is a later consumer of the contract.
- The `demo` customer's cockpit role (`admin.BasicUser`) and the kitchen sink's `dev` role, for the SAIL suite.

## Backward compatibility

- **Off by default.** A customer with no `<cockpitRoles>` has no panel and its users are refused by `/cockpit`, so it
  sees no change. A customer with the cockpit and no provider sees one change: the Inbox tab says "Nothing is waiting
  for you." where it said "Coming in a later release."
- **`Cockpit` gains four abstract methods.** Skyve's implementation and `CockpitInjectable` are the only
  implementations. An application that implements `Cockpit` itself (not expected) must add them. Skyve 12 is unreleased,
  so no released API changes.
- **The badge may rise, and its wording changes.** It already sums `activity + messages + inbox`, and `inbox` was always
  0. It now holds the items waiting. The button's accessible label and tooltip say "need your attention" instead of
  "unread" (a text change in all five bundles; the existing SAIL scripts that assert the old label change with it).
- No table, no setting, no `web.xml` or Spring Security change. A customer that registers no provider is unchanged on
  the server: `counts` makes no provider call and no transaction change, and a test with a spy proves it.
- **A bad registration stops startup.** `addInboxProvider` throws `IllegalArgumentException` for a blank name. An
  observer's `startup` runs with no catch around it, so the web application fails to start (fail fast, with the cause).
- The new push item (`what` of `inbox`) is not new on the wire: C1's panel and both push handlers already pass it on.

## Current state observed

Read on 28 November 2026 on branch `cockpit` at `2c6f27d3da`, and checked again against the review of the first draft.
File and line references are in [Names checked against the code](#names-checked-against-the-code).

### What C1 and C2 left for C3

- **The inbox is a hole at four points.** `CockpitServlet.counts(...)` puts `Integer.valueOf(0)` under `inbox`
  (`CockpitServlet.java:1185-1189`). `Cockpit.vue` lists the `inbox` tab in `TABS` and shows `cockpit.coming` for it
  (`Cockpit.vue:14,198`). `cockpit.js` comments that an `inbox` push "fetches the counts only" (`cockpit.js:19`).
  `standin.js` answers `inbox: server.inbox`, a number that is always 0 (`standin.js:345-349`).
- **The badge already adds the inbox.** `panel.js:67` sums `activity + messages + inbox`, and shows `99+` above 99. Its
  label comes from `cockpit.button.unread` (`panel.js:72`), set as `aria-label` only (`panel.js:99`). The hosts' tooltip
  is the static `cockpit.button` (`editorial/template.xhtml:75`, `header.js:113`).
- **The push item is ready.** `PushMessage.cockpit(String)` takes any `what`, and its Javadoc already lists `inbox`
  (`PushMessage.java:237-251`). `EXT.push` refuses a cockpit push that names no users (`EXT.java:489-491`).
- **The observer hook exists and runs at the right time.** `CockpitStaticSingleton.setDefault()` runs in
  `populateUtilImpl` (`SkyveContextListener.java:1194`), before `notifyAllCustomersObservers(... notifyStartup())`
  (`SkyveContextListener.java:178`). So an observer's `startup(customer)` can call `EXT.getCockpit()`. Shutdown calls
  observers in reverse order (`CustomerImpl.java:824-828`), with the singleton still set.
- **`Observer` has nine methods and no adapter class** (`Observer.java:23-103`). The only observer classes in the tree
  are test ones. No customer XML declares `<observers>` yet. The element sits after `<interceptors>` in the schema
  (`CustomerMetaData.java:40-60`).
- **`demo` has the cockpit and no observer.** `demo.xml` lists `<cockpitRoles>` and an `<interceptors>` block, and the
  kitchen sink has C1's `NotifyMe` action as the model for a view action that drives the cockpit (`demo.xml:23-28`,
  `NotifyMe.java`).
- **The servlet's transaction.** `CockpitServlet.process` begins a transaction, establishes the user, answers, then
  commits and pushes (`CockpitServlet.java:271-334`). Its `isRollbackOnly` check turns a poisoned transaction into a 500
  for the whole request (`CockpitServlet.java:336-340`).
- **`begin()` ends a rollback-only transaction.** It joins a healthy one and rolls a rollback-only one back before it
  starts a new one (`AbstractHibernatePersistence.java:875-880`). A failed provider query, which Hibernate marks
  rollback-only, would turn `counts` into a 500 unless the cockpit begins again. See [Calling a
  provider](#calling-a-provider).
- **The request's transaction can hold a write.** `WebUtil.processUserPrincipalForRequest` saves a login record with "NO
  COMMIT" when it has to establish the user from the principal (`WebUtil.java:142`, `WebStatsUtil.java:70`). The
  servlet's final commit writes it. If a provider leaves the transaction rollback-only, `begin()` discards it.
- **The commit warning is in `commit` only.** The commit-warning stream adds a "Commit discarded" warning when a
  rollback-only transaction is committed. `begin()` rolls back silently, and because the inbox begins again straight
  after a failed call, the servlet's final commit finds a healthy transaction and logs nothing. The inbox's own warning
  names the failed provider, so a failure is always logged.
- **`withDocumentPermissionScopes` does not nest.** Leaving it resets the user's own scopes
  (`AbstractHibernatePersistence.java:957-965`). C2 met this three times. C3 reads no cockpit document, so it needs no
  elevated scope at all.
- **Links already have two routers.** A record opens through the cancellable `skyve-cockpit-open-record` event, which
  SmartClient's `harness.js` handles in place (`harness.js:78-82,94-113`), or through `?a=e&m=&d=&i=`. A list opens
  through `?a=l&m=<module>&q=<query or document name>`, the form the menu builds (`MenuView.java:257-265`), which the
  router accepts when the module has that query or that document (`HarnessView.java:398-427`). `home.jsp` reads `a`,
  `m`, `d`, `q` and `i` (`home.jsp:49-56`).
- **The servlet already has the id rule and the page limits.** `ID` is `[0-9A-Za-z_-]{1,36}` and `isId` is private to
  the servlet (`CockpitServlet.java:123,905`). `DEFAULT_LIMIT` is 20 and `MAX_LIMIT` is 100
  (`CockpitServlet.java:129-131`), and `page()` clamps an over-large `limit` and refuses a non-number or one below 1
  (`CockpitServlet.java:778-799`). `DefaultCockpit.shorten` is package-private in skyve-ext (`DefaultCockpit.java:683`).
- **The i18n lookup returns the key for a missing key**, and formats only when given values (`Util.java:161-207`). So a
  provider's `name()` can be an i18n key or plain text.
- **`User.getCustomerName()` is `@Nullable`; `getCustomer()` is not** (`User.java:142,144`).
- **`admin.BasicUser` has `Tag` at user scope** (`CRUDU`, `admin.xml:201`). That makes `Tag` the right document for a
  test provider that must see only the signed-in user's rows.
- **C2's test base** `AbstractCockpitServletH2Test` turns the cockpit on for the harness customer, persists real users
  with the `admin.BasicUser` role (`persist`, `user`), sends mocked servlet requests with the session's CSRF token, and
  records pushes with a `Receiver` that reads the database on its own connection.
- **A suite can end with a step that runs after failures.** The `<restore>` element of a suite runs last, whatever
  failed (`sail.xsd:998`, `messages.suite.xml:61`).

### Lessons from C2 that this plan designs around

| Lesson (source) | What C3 does |
|---|---|
| Never nest `withDocumentPermissionScopes` (decisions-c2-messages 2; S13) | C3 reads no cockpit document and elevates nothing. A provider is called outside any cockpit scope block, so a provider that elevates itself works, and a test proves the user's scopes are back afterwards |
| Eligibility goes through `CockpitEligibility` (decision 65; plan_c2 "Eligible recipients") | C3 never chooses, notifies or mails a person: it answers the signed-in user, whom the servlet has already let in. `inboxChanged` takes ids from the application and pushes a content-free item to open streams, so it does not ask `CockpitEligibility`. See [Security](#security) |
| The public user gets nothing | Both calls and `counts` refuse the public user before any provider is called. The tests count provider calls and expect none |
| Strings need `COCKPIT_STRING_KEYS` and five bundles (S12) | S17 owns `strings.js`, the key list, `HarnessViewTest` and the five bundles. `CockpitStringsTest` ties them |
| Error texts carry no user data (decisions 57 and 66) | The one servlet text names no provider. A failed group says "could not load" from a panel string. The exception goes to the log, never to the user |
| Tests act as real role users (S10, S14) | Every H2 test drives the real servlet as persisted `admin.BasicUser` users, and the provider test reads `Tag`, which only the owner's scope shows |
| Push only after commit (decision 15) | `inboxChanged` has no commit of its own. It clears the cache, then pushes. The contract for callers, and what happens when a caller cannot commit first, is in [The public API](#the-public-api) |
| Each stream owns its files (STREAM-RULES) | [Streams](#streams) |
| A constant named like a method trips Sonar S1845 (decisions-c2-api 19) | The push constant is `INBOX_CHANGED`; the methods are `countInbox`, `inboxGroups` and `inboxItems` |
| A stand-in drifts from the server (C1 stand-in rounds, C2 S12 round 5) | S17 builds it from the shapes fixed here, and the gate rechecks it against S16's final servlet |
| A duplicated helper is a review finding (C2 rubric) | The servlet reuses its own `isId`, `iso` and limit rules, and the service reuses `DefaultCockpit.shorten`. No new cleaning rules |
| Plan citations in product text are a review finding (C2 rubric; c2-fixes strips them) | The contract text that becomes Javadoc carries no decision or question numbers |
| A caught persistence exception loses the transaction (commit-warning) | The inbox begins again after every provider call, so a failed provider cannot poison the request |

## Implementation plan

### Running it: parallel streams

C3 is built as C2 was: sub-agents in streams, each in its own worktree and rsync'd Maven mirror, merged into `cockpit`
by the orchestrator after its gate. The rules of plan_cockpit.md "Running it: parallel streams" apply, with the changes
Mike made on 27 November (lighter gates):

- Branches `cockpit-<stream>` off the cockpit head after c2-fixes and commit-warning merge, worktrees
  `~/skyve-cockpit-<stream>`. The plan changes only on `cockpit`, by the orchestrator.
- Maven runs in the stream's own mirror; SAIL and WildFly on the stream's own port offset.
- Streams touch only the files they own. A stream that needs a change elsewhere asks the orchestrator.
- Built artefacts (both `skyve-min.js` bundles, skyve-vue's output in skyve-web) are rebuilt by the orchestrator once,
  at the end of the phase, and no stream commits them. `WEB_RESOURCE_FILE_VERSION` is not changed: Mike bumps it at
  release (decision 60). C3 changes only skyve-vue's output, so the desktop and prime bundles are expected to be
  unchanged.
- A stream that adds i18n keys appends its own block, with its own prefix, to the end of each of the five bundles
  (`skyve-war/src/main/java/resources/i18n.properties`, `i18n_de`, `i18n_fa`, `i18n_hi`, `i18n_vi`), translated into de,
  fa, hi and vi. `i18n_de` is Latin-1: use `grep -a`. Two streams append here (S16 one key, S17 the panel's), so the
  orchestrator merges them with `scripts/keep-both-bundles.py`, as for C2's S13.
- Product-code streams on Opus; one combined review per stream (Sonnet at high effort); one Opus correctness review for
  the phase. A fix round runs the tests it touches and ECJ. The whole gate runs once before the merge (Mike, 27 November
  2026).

#### Contracts fixed here

**Contract change from S15 (28 November 2026):** the record link's factory is `InboxLink.edit(module, document, bizId)`,
not `record(...)`, because `record` is a restricted identifier (Sonar java:S6213); it names the view it opens (`?a=e`).

So that streams need not wait for each other. All names are final unless the orchestrator changes them for every stream
at once. Names marked **Proposed** are this plan's.

**Packages and visibility.**

- Public API, for applications, in `org.skyve.cockpit` beside `Cockpit`: `InboxProvider`, `InboxItem`, `InboxLink`,
  `InboxPage`.
- In `org.skyve.impl.cockpit`: package-private `InboxRegistry` and `DefaultCockpitInbox`. The servlet reaches the inbox
  only through `InternalCockpit` (decision 67). There is no separate public `CockpitInbox` and no public limits class.

**Public or internal:**

| Item | Where | Who uses it |
|---|---|---|
| `InboxProvider`, `InboxItem`, `InboxLink`, `InboxPage` | `org.skyve.cockpit`, public | Applications implement and return them |
| `addInboxProvider`, `removeInboxProvider`, `inboxChanged` (both) | `Cockpit`, public; delegated by `CockpitInjectable` | Applications, from an `Observer`, a job or an action |
| `countInbox`, `inboxGroups`, `inboxItems`, `INBOX_CHANGED`, the records `InboxGroup` and `InboxItems` | `InternalCockpit` | The servlet, and tests |
| `InboxRegistry`, `DefaultCockpitInbox` | `org.skyve.impl.cockpit`, package-private | `DefaultCockpit` |

**The public API** (**Proposed** names, except the `Cockpit` calls, which are decision 52's and Mike's):

```java
// org.skyve.cockpit
public interface InboxProvider {
	@Nonnull String name();
	long count(@Nonnull User user);
	@Nonnull List<InboxItem> items(@Nonnull User user, @Nonnull InboxPage page);
}

public record InboxPage(int offset, int limit) { }

public record InboxItem(@Nonnull String id, @Nonnull String title, @Nullable String subtitle, @Nullable Timestamp due,
						@Nonnull InboxLink link) { }

public record InboxLink(@Nonnull String module, @Nullable String document, @Nullable String query, @Nullable String bizId) {
	public static @Nonnull InboxLink edit(@Nonnull String module, @Nonnull String document, @Nonnull String bizId)
	public static @Nonnull InboxLink list(@Nonnull String module, @Nonnull String document)
	public static @Nonnull InboxLink query(@Nonnull String module, @Nonnull String query)
}

// added to org.skyve.cockpit.Cockpit, and delegated by org.skyve.impl.cdi.CockpitInjectable
void addInboxProvider(@Nonnull Customer customer, @Nonnull InboxProvider provider);
void removeInboxProvider(@Nonnull Customer customer, @Nonnull String name);
void inboxChanged(@Nonnull User user);
void inboxChanged(@Nonnull Collection<String> userIds);
```

**The internal API** (**Proposed**):

```java
// org.skyve.impl.cockpit.InternalCockpit
public static final String INBOX_CHANGED = "inbox";
record InboxGroup(@Nonnull String provider, @Nonnull String title, long count, boolean failed) { }
record InboxItems(@Nonnull List<InboxItem> items, boolean more, boolean failed) { }

long countInbox(@Nonnull User user);                  // the badge: cached
@Nonnull List<InboxGroup> inboxGroups(@Nonnull User user);   // the tab: always fresh, replaces the cache
@Nullable InboxItems inboxItems(@Nonnull User user, @Nonnull String provider, int offset, int limit);  // null: no such provider
```

The service returns typed values and the servlet shapes the JSON, as C1's notifications are
(`CockpitServlet.java:1201`). A refusal that is not a failure (an unknown provider) is the `null`; the servlet answers
404. Because the methods are on `InternalCockpit`, a test's `mock(InternalCockpit.class)` answers 0 and empty for them.
`counts` still evaluates `countInbox` last, so that a mock whose earlier stub throws behaves as it does today.

**Constants.** Private to the class that uses them, and few:

| Constant | Value | Where | Why |
|---|---|---|---|
| `COUNT_LIFETIME_SECONDS` | 60 | `InboxRegistry` | The cache's expiry |
| `MAX_CACHED_USERS` | 10,000 | `InboxRegistry` | Bounds memory; the map is cleared when full |
| `MAX_COUNT` | 1,000,000 | `DefaultCockpitInbox` | A provider's count is clamped to it, so a sum cannot overflow or lose precision in the panel |
| `SLOW_CALL_MILLIS` | 2,000 | `DefaultCockpitInbox` | A call this slow is logged as a warning |
| `MAX_USERS_PER_CHANGE` | 1,000 | `DefaultCockpit` | One `inboxChanged(Collection)` |
| `MAX_OFFSET` | 1,000 | `CockpitServlet` | A client chooses the offset |

The page size is the servlet's existing `DEFAULT_LIMIT` (20) and `MAX_LIMIT` (100).

**The `/cockpit` calls and JSON**: [The `/cockpit` calls](#the-cockpit-calls). S16 builds the servlet side and S17 the
client side against that section, with a stand-in server on the dev page.

**The push item**: `new PushMessage().cockpit(InternalCockpit.INBOX_CHANGED).user(id)`, on the wire `{"type": "c",
"what": "inbox"}`. No `thread`, no content.

**The panel contract**: `SKYVE.cockpit` is unchanged. `changed(item)` with `what` of `inbox`, or with no item (the
stream has just opened), now also fetches the Inbox tab when it is on screen. See [The Inbox tab](#the-inbox-tab).

**i18n keys.** Each stream translates its keys into de, fa, hi and vi, in the five bundles, and no key is in two blocks:

- S16: `cockpit.server.noSuchInbox` (404): "That list was not found."
- S17: the panel's keys, in `src/cockpit/strings.js` (English only for the dev page), in
  `HarnessView.COCKPIT_STRING_KEYS` (same order) and in the bundles. `CockpitStringsTest` reads `strings.js` by a
  regular expression, so each line stays one `'key': 'text',`. No text starts or ends with a space; a `{0}` must match
  in every bundle.

| Key | English text |
|---|---|
| `cockpit.inbox.none` | Nothing is waiting for you. |
| `cockpit.inbox.group` | Items waiting for you in {0} |
| `cockpit.inbox.count` | {0} waiting |
| `cockpit.inbox.failed` | This list could not be loaded. |
| `cockpit.inbox.retry` | Try again |
| `cockpit.inbox.more` | Show more |
| `cockpit.inbox.due` | Due {0} |
| `cockpit.inbox.overdue` | Overdue, due {0} |
| `cockpit.inbox.truncated` | Showing the first {0} of {1}. Open the list to see the rest. |
| `cockpit.tab.attention` | Needs your attention: {0} |
| `cockpit.button.unread` (changed, not new) | Cockpit needs your attention: {0} |

`cockpit.tab.inbox` and `cockpit.loading` exist already (`strings.js`, C1). The heading of a group is the provider's own
text and is not a key. `cockpit.tab.unread` is unchanged: the Messages tab still uses it for a thread's unread count.

**Files and owners**: the [Streams](#streams) table.

### The public API

**The Javadoc text.** This is the contract that goes into the Javadoc of `InboxProvider` and the `Cockpit` methods. It
is written once here so that the Javadoc, the upgrade notes and the tests say the same, and it carries no plan
references. The rest of this section is for the plan.

> An `InboxProvider` tells the cockpit what waits for a user to act on. The cockpit shows its items in the Inbox tab,
> grouped under the provider's name, and counts them in the badge.
>
> **Where it runs.** On a request thread of the signed-in user, in that request's persistence and transaction, with the
> user's own document permission scopes. The cockpit does not elevate: a query written with
> `CORE.getPersistence().newDocumentQuery(...)` sees what that user's roles let them see, as a list view does. Many
> threads call a provider at once, so it must be thread-safe, and it must not keep the `User` or any persistence object
> after the call.
>
> **What it must not do.** A provider must not write. The cockpit's `GET` calls reach it, and a request from another
> site can too, so a provider that changes data on a read is a fault. A provider must not catch a persistence exception
> and carry on: let it propagate. The cockpit catches it, shows the group as not loaded, logs it with the provider's
> name, and then begins its transaction again so that the request can go on. If the failed statement had left the
> transaction rollback-only, what the request had written before it is lost.
>
> **Be quick.** Use an indexed query and make no remote call. A call that takes more than 2 seconds is logged. The
> cockpit has no timeout: a slow provider holds a request thread until it returns.
>
> **`name()`.** Stable, and unique among a customer's providers. It must not be blank. It is the registry key, it is
> sent to the panel, and it is the group's heading after an i18n lookup, `Util.nullSafeI18n(name, user.getLocale())`, so
> it may be plain text or a key in the application's `resources/i18n.properties`. The heading is cut to 100 characters.
>
> **`count(user)`.** How many items wait for this user. Never negative: a negative count is a failure. A count above
> 1,000,000 is treated as 1,000,000. This is the group's count and the badge's part.
>
> **`items(user, page)`.** The items from `page.offset()`, at most `page.limit()` of them, in the order the user should
> see them. The cockpit asks for one more than it shows, to learn whether there are more, so honour `limit` exactly.
> Extra items are dropped.
>
> **An item.** `id` identifies the item (an item with a blank id or title is dropped and logged). `title` and `subtitle`
> are plain text: the panel never reads them as markup, so a title with `<b>` shows the characters. They are cut with an
> ellipsis at 200 and 300 characters. `due` is optional.
>
> **A link** says where the item is actioned, and is required. It is one of: `InboxLink.edit(module, document,
> bizId)`, the edit view of a record; `InboxLink.list(module, document)`, the document's list; or
> `InboxLink.query(module, query)`, a metadata query's list. The cockpit checks the link against the customer's metadata
> and builds the URL itself. A link that does not check out is not sent: the item is shown without a link, and a warning
> names the provider and the item. The cockpit does not check that the user may open the target: the view applies
> Skyve's security, and a user who may not sees the normal refusal.
>
> **Registering.** `EXT.getCockpit().addInboxProvider(customer, provider)` from an `Observer`'s `startup`, which runs
> once for each customer, before metadata validation and with no persistence, so registering touches no database. A
> provider registered again under the same name for the same customer replaces the earlier one and keeps its place. A
> blank name throws `IllegalArgumentException`, which stops the application starting. `removeInboxProvider(customer,
> name)` belongs in `shutdown`; an unknown name does nothing. Register once for each customer: a provider is never shown
> to another customer's users.
>
> **Telling the cockpit that items changed.** `inboxChanged(user)` forgets that user's cached count on this server and
> pushes `inbox` to the user, so the panel fetches again. `inboxChanged(Collection<String> userIds)` does it for each id
> (a user's `getId()`), at most 1,000 at a time, and nothing for an empty collection. Call it when a user's items
> change. Skyve commits after an action or a Bizlet returns, so a call made from one runs before the commit, and the
> badge is right once the change commits: inside a transaction `inboxChanged` forgets the counts at once and pushes after
> the commit. Call it in the transaction that makes the change; opening the Inbox tab always reads fresh.

**Why the contract says to call `inboxChanged` before the commit** (superseded by open question 15: inside a transaction `inboxChanged` pushes after the commit, so the badge is right once the change commits). The callers an application has (an action, a Bizlet)
cannot call it after Skyve's commit, and decision 15 rejected a post-commit hook. So the plan accepts a badge that can
lag by up to 60 seconds, and makes the tab exact. The kitchen-sink provider's state is in memory and so is visible
before the call; its Javadoc says that is why it needs no commit first.

**Observer boilerplate.** `Observer` has nine methods and no adapter, so an author writes seven empty ones (Open
questions 14).

**Thread safety.** `Cockpit`'s Javadoc ("Thread-safe: implementations hold no mutable state", `Cockpit.java:34`) and
`DefaultCockpit`'s (`DefaultCockpit.java:61`) change to say that the cockpit holds the registry and the count cache,
both safe for concurrent use.

### The registry

`InboxRegistry`, a package-private class in `org.skyve.impl.cockpit`, one instance held by `DefaultCockpit` for the life
of the node. Because `CockpitStaticSingleton.setDefault()` makes a new `DefaultCockpit`, a test's `setDefault()` gives
it a clean registry.

- **Providers.** A volatile, immutable `Map<String, List<InboxProvider>>` from customer name to its providers in
  registration order. Writes (`add`, `remove`) are rare, run under a lock and publish a new snapshot, and reads take no
  lock. **Proposed**: copy-on-write, because registration happens at startup and every request reads.
- **Add.** A blank name throws. A same-named provider is replaced in place, so the order is unchanged. There is no limit
  on the number of providers.
- **Customer key.** `customer.getName()` on registration, and `user.getCustomer().getName()` on a call
  (`getCustomerName()` is nullable). The registry never holds a `Customer`.
- **Cache.** See [The count cache](#the-count-cache). `add` and `remove` clear it, so a replaced or removed provider's
  counts are not served.

### Calling a provider

`DefaultCockpitInbox` makes every provider call the same way. For one provider and one user:

1. **Take the customer's providers** from the registry, by the user's customer. None: answer at once. A customer with no
   provider makes no call and does nothing to the transaction.
2. **Call it and time it.** `count(user)` or `items(user, page)`. A call over 2 seconds is logged as a warning with the
   provider's name and the time.
3. **Check the answer.** A count below 0 is a failure; a count above 1,000,000 is clamped to it. A `null` list is a
   failure. More items than `limit` are trimmed and logged once. Text is cut with `DefaultCockpit.shorten`. An item with
   a blank id or title is dropped and logged.
4. **A failure** (any `RuntimeException`) is logged at warn with the provider's name, through `OWASP.sanitiseLog`, and
   with its stack, and makes the group `failed`. An `Error` is not caught.
5. **Always, in a `finally`, after the call:** `CORE.getPersistence().begin()` (after the C3 gate: a rollback-only transaction is logged with the provider's name first, and a failure that came from the database is rolled back before the `begin()`). It joins a healthy transaction and
   replaces a rollback-only one (`AbstractHibernatePersistence.java:875-880`), so a query that failed in the database
   cannot turn the request into the servlet's 500.

That is all. There are no permits, no back-off and no failure marks. A provider that fails is called again by the next
request, and "Try again" in the panel calls it again.

**The trade-off.** A provider that leaves the transaction rollback-only loses what the request wrote before it. In a
cockpit `GET` that is at most the login record that `processUserPrincipalForRequest` saves when it has to establish the
user from the principal (a session that has expired and is re-established). That is rare. The commit-warning stream's
"Commit discarded" warning does not log it, because `begin()` ends the rollback-only transaction before the servlet's
commit, but the inbox's own warning has already logged the failed provider, and that is the cause. Writes a provider
makes by mistake are not rolled back: the servlet commits them. The contract tells authors not to write.

**Scopes.** The call is not inside `withDocumentPermissionScopes`. C3 elevates nothing, so the user's own scopes are the
provider's, and a provider that elevates itself finishes before the next call starts. The inbox code never calls
`withDocumentPermissionScopes`, so it can never nest it.

**What stays out.** No hard timeout. A timeout needs a worker thread with a persistence of its own, which would run the
provider under a user and a transaction the cockpit built, and a cancelled worker would still hold its connection. A
slow provider holds a request thread until it returns, and the log line says which provider it was. See Open questions
8.

**Where it lives.** `DefaultCockpitInbox` owns steps 1 to 5 and the shaping of groups and pages. `InboxRegistry` owns
the providers and the cache. `DefaultCockpit` delegates the three reading methods to it.

### The count cache

- **Shape.** A `ConcurrentHashMap<String, Cached>` from user id to `Cached`, a small immutable record of the user's
  inbox total and the time it was made, by `System.nanoTime()`. **Proposed.**
- **Who reads it.** `countInbox` (the badge, by `GET counts`): a fresh entry (younger than 60 seconds) is used with no
  provider call.
- **Who writes it.** `countInbox`, when it had to compute, and `inboxGroups` (the Inbox tab), which **never reads the
  cache**: opening the tab always calls every provider and replaces the user's entry with the new total. A total is
  stored only when no provider failed, so a recovered provider is counted at the next call.
- **Items are never cached.** `inboxItems` always asks the provider and does not touch the cache.
- **Clearing.** `inboxChanged` removes the user's entry. `add` and `remove` clear the whole map.
- **Freshness.** The record has `isFresh(long nowNanos)`, which takes the time as an argument, as the public user
  cache's record does (`LocalDataStoreRepository.java:76-85`), so tests exercise expiry with no clock seam.
- **Bound.** At most 10,000 users. When the map is full, it is cleared before the next store.
- **An accepted race.** A count that began before an `inboxChanged` and ends after it can store the old total. It stays
  for at most 60 seconds, and the next push or tab open replaces it. A lock and a change counter to prevent it would
  cost more than the race does.
- **Scope of a node.** The cache is per node. `inboxChanged` clears this node only. Another node's cache expires in 60
  seconds (decision 4 leaves several servers for later; push is per node too).
- **Thread safety, in one place.** The registry's providers are a volatile immutable snapshot, replaced under a lock by
  the rare writers. The cache is a `ConcurrentHashMap` of immutable records. `DefaultCockpitInbox` keeps no state. A
  provider is called by many threads at once, which is why its contract says it must be thread-safe.

### The `/cockpit` calls

C3 adds two `GET`s. The rules of C1 and C2 apply: `GET` and `POST` only; every call refuses a public user and a user
without `canUseCockpit()` before anything else; the JSON is written with Skyve's `JSON` utility; nothing is
cached (but `GET strings` at the hash of its strings, in C1's table); an `error` answer is the text of an i18n key in the
user's language and carries no user data. C3 has no `POST`. A `POST` to `/cockpit/inbox` or `/cockpit/inbox/items` is
checked for the CSRF token first, as every `POST` is, and then answers 404 like any unknown call.

| Call | Does |
|---|---|
| `GET /cockpit/inbox` | The user's groups, one for each provider of the user's customer, in registration order. Each has the provider's name, its heading, its count and whether it failed. Calls every provider and replaces the cached total. Never fails because a provider did |
| `GET /cockpit/inbox/items?provider=&offset=&limit=` | One page of a provider's items for the user. `provider` is the registered name. A provider that failed answers 200 with `"failed": true` and no items |
| `GET /cockpit/counts` (C1) | `inbox` is now `countInbox`: the cached total, or a fresh one when there is none. A failed provider adds nothing. The inbox is evaluated last, after the notifications and messages |

`offset` defaults to 0, and a value that is not a whole number, is negative or is above 1,000 answers 400 `badPage`.
`limit` follows C1's rule: it defaults to 20, is cut to 100, and a value that is not a whole number or is below 1
answers 400 `badPage`.

The JSON shapes:

```
counts:      {"activity": 2, "messages": 0, "inbox": 25}                      (the shape is unchanged)
inboxGroup:  {"provider": "Timesheets to approve", "title": "Timesheets to approve", "count": 25, "failed": false}
inbox:       {"groups": [inboxGroup...]}
inboxLink:   {"module", "document": string | null, "query": string | null, "bizId": string | null,
              "defaultQuery": string | null, "href": "?a=e&m=...", "access": "here" | "elsewhere" | "nowhere"}
             module: the one the link opens by: for a record, the module that owns the document, or the link's module when
             only an access declared there opens it, or opens it in the UX/UI in use
             access: where the user can open it (plan_access_refusals.md, decision 6)
             defaultQuery: only on a document's list, the name of the document's default query in the link's module
             (Mike, 29 November 2026, FOR-MIKE 19 (a)); null otherwise
inboxItem:   {"id", "title", "subtitle": string | null, "due": ISO timestamp | null, "link": inboxLink | null}
inboxItems:  {"items": [inboxItem...], "more": true | false, "failed": true | false}
```

Notes on the shapes:

- `provider` is the registered name, verbatim. The panel sends it back in `provider=`, URL-encoded. `title` is the
  heading after the i18n lookup in the user's language, cut to 100 characters.
- A group has a `count` of 0 when it failed.
- `more` is found by asking the provider for `limit + 1` and dropping the extra item, and is true only when the provider
  had another item and `offset + limit` does not pass 1,000. So the panel never asks for an offset above 1,000, and the
  most a group shows is a little over 1,000 items.
- Times are ISO 8601 in UTC, as C1's and C2's.
- Every map is a `LinkedHashMap` holding every key, with `null` for an absent value, as C2's are.

**Links.** The servlet validates each item's link and builds the URL. It checks every part against the customer's
metadata, as the router does for a URL (`HarnessView.java:398-427`), and the bizId with the servlet's own `isId`
(`CockpitServlet.java:905`):

| Link | Valid when | `href` |
|---|---|---|
| Record, `module`, `document`, `bizId` | The module exists in the user's customer, it has the document (its own or referenced), and `isId(bizId)` | `?a=e&m=<module it opens by>&d=<document>&i=<bizId>` |
| List of a document, `module`, `document` | The module exists and has the document, and the document has a default query (it is persistent; a transient document's list is not sent, as the router could not open it) | `?a=l&m=<module>&q=<default query>`, or `q=<document>` when only that opens, or opens in the UX/UI in use |
| List of a query, `module`, `query` | The module exists and `getMetaDataQuery(query)` is not null | `?a=l&m=<module>&q=<query>` |

- A link must have exactly one of those shapes (a record link has no query, a query link no document or bizId, and so
  on). Any other mix is invalid.
- Each name is URL-encoded as it is put in the `href`. The `href` is relative to the context root, and the panel puts
  the context root in front, as it does for a record link today.
- Metadata lookups throw for a name that does not exist (`Customer.getModule` throws `NoResultsException`,
  `Module.getDocument` throws `MetaDataException`). The servlet catches them and treats the link as invalid. No other
  exception from a provider's item reaches the user.
- **An invalid link is not sent: the item is shown without a link, and a warning names the provider and the item id.**
  The choice was between dropping the item and showing it without a link. Dropping would hide work that waits for the
  user and leave the group's count disagreeing with its list. Showing it makes the fault visible to the provider's
  author at once, in the panel and in the log, and the count stays true. The panel shows such a row as plain text.
- A link to a target the user may not open is sent, and its `access` says where the user can open it (Mike, 1 December
  2026, plan_access_refusals.md): the panel keeps a link that another UX/UI opens, with a note, and shows one that no
  UX/UI opens as text. The router and the view apply Skyve's security, as for any URL.
- `HarnessView` resolves `q=<name>` as a query first and a document second. A module that has a query and a document of
  the same name opens the query.

**Why a failed provider is a 200.** A failure of one provider is data about one group, not a failed request.
`CockpitResult` allows only 200 or 4xx. A non-2xx answer is thrown by the panel's `call()` as a `ServerError` and shown
in the panel's banner (`server.js:87-92`). The panel shows the failure in the group instead.

**Status codes.** 400 `badPage` for a bad `offset` or `limit`, or a `provider` that is missing or blank. 404
`noSuchInbox` for a provider that is not registered for the user's customer, which is also the answer for another
customer's provider, so a name cannot be probed. 403 and the rest as C1 (a refused user, a failed CSRF check). 200
otherwise.

**Why offset and not `(time, id)`.** Decision 63 pages notifications by `(created, id)` because they share timestamps
and the cursor must never stall. An inbox is ordered by the provider, not by time, so there is no key the cockpit can
hold. An offset never stalls. Its weakness is drift: an item removed between two fetches shifts the next page by one.
The panel handles it as it does for notifications: a refresh fetches again from the start, as many items as are shown
(at least 20, at most 100), and replaces the group's list, and a push causes a refresh (Open questions 10).

**Route code.** `answerGet` gains a `path.length == 1` case `inbox` and a `path.length == 2` case `inbox/items`
(`CockpitServlet.java:413-447`). `counts(...)` takes a third argument (`CockpitServlet.java:1185`). The class Javadoc
(`CockpitServlet.java:60-92`) gains the two calls, and its last sentence, "Declared in `web.xml`: commenting it out
there removes the endpoint" (line 88), is corrected: `<cockpitRoles>` is the only switch. The `counts` method's Javadoc
(lines 1178-1183, "The inbox comes in a later phase") is updated.

### Push

- `inboxChanged(user)` and `inboxChanged(userIds)` clear the cache first and push second. A receiver that fetches the
  counts the instant it is told then sees a recomputed count, not the old one. A test proves the order with a receiver
  that calls `countInbox` when the push arrives.
- The push names its users, always (`EXT.push` refuses an empty list). `inboxChanged` of an empty collection does
  nothing. The item is `{"type": "c", "what": "inbox"}` with no thread and no content (decision 14).
- No commit is involved, so decision 15's "push after commit" is the caller's. See the Javadoc text above for what a
  caller that cannot commit first gets: (superseded by open question 15: inside a transaction `inboxChanged` pushes after the commit, so the badge is right once the change commits).
- The panel, on `inbox`: fetches the Inbox tab if it is on screen, and the counts otherwise. See [The Inbox
  tab](#the-inbox-tab).
- `GET`s push nothing. Opening the tab changes only the cache.

### Security

- **Signed-in users only; the public user gets nothing.** `CockpitServlet` refuses a request with no principal, the
  customer's public user (checked from the principal's name before the user is established, so a refused public user
  gets no session user and no login record) and a user without `canUseCockpit()`
  (`CockpitServlet.java:271-283,360-371`). The inbox calls sit behind that gate. No provider is called for a refused
  request, and a test counts the calls.
- **Only the user's own customer's providers.** The registry is keyed by customer name, taken from the signed-in user's
  customer (`user.getCustomer().getName()`), never from the request. An unknown or foreign provider name is the same
  404.
- **Only the signed-in user's items.** A provider receives the signed-in user and nothing else. The client chooses a
  provider name, an offset and a limit, all validated. It cannot choose a user, a customer or a query.
- **What a provider may return.** Text and one link, as above. Text is never markup. The panel builds its rows from text
  nodes and never sets `innerHTML`. A link is one of three shapes whose names the server has checked against the
  customer's metadata and whose bizId passes `isId`. The server builds the `href`, encoding each name. The panel goes
  only to an `href` that starts `?a=e&` or `?a=l&`, and shows anything else as plain text. So no `javascript:` or other
  URL can come out of a provider.
- **What the cockpit does not check.** It checks where the user can open the target (the access map and the document's
  permission, in memory; plan_access_refusals.md, 1 December 2026), and never that the user can read the linked record,
  which would cost a query for each item. The target opens through the router and the view, which apply Skyve's security,
  and a user who may not sees the refusal. A provider's text is its own responsibility: it should not put a record's text in a title that the user may
  not see.
- **Eligibility.** C2's rule is that a call that picks, notifies or mails a person uses `CockpitEligibility`. C3 does
  none of these. `inboxChanged` pushes a content-free item to open streams, and a stream exists only for a signed-in
  user, so an id that is not eligible receives nothing, or something it ignores. Looking each id up would cost a query
  for no protection. A later phase that mailed inbox items, such as an inbox digest, would have to use
  `CockpitEligibility`.
- **Errors.** `noSuchInbox` names nothing. A failed group says "could not load" from a panel string. A provider's
  exception goes to the log with the provider's name through `OWASP.sanitiseLog`, and never to the user.
- **Logging.** Item content is not logged. A link warning names the provider and the item id, which the provider chose.
- **Providers must not write.** The contract says so. The cockpit does not stop a provider writing: the servlet commits
  the request's transaction, and a provider can write through a persistence of its own. A `GET` reaches providers
  without a CSRF token (decision 46 checks `POST`s only), so a provider that writes on a read is a fault in the
  application. The cockpit's own code changes nothing on these calls but the count cache. Every user's `counts` now
  calls application code on a cache miss.
- **Trust.** A provider is the application's own code, loaded from the web application's classpath through its customer
  XML. The cockpit protects itself from a provider's failures, not from malice or slowness. It gives a provider no
  elevated scope, and no role has privileges on the cockpit's own tables, so a provider written in the ordinary way does
  not see them.
- **Denial of service.** The client's inputs are bounded (offset, limit). A provider that is slow holds request threads
  (Open questions 8), which is the application's code and the application's server.

### The Inbox tab

Plain Vue in `skyve-vue/src/cockpit/`, the cockpit's own stylesheet, no PrimeVue (decisions 43 and 44). S17 owns it all.

**Files.** `InboxTab.vue` (new), `inbox.js` (new: the tab's data and fetches, using `attemptByUser`,
`attemptInBackground`, `items`, `serial` and `refresh` from `activity.js`), and edits to `Cockpit.vue`, `cockpit.js`,
`panel.js`, `strings.js`, `cockpit.css`, `standin.js`, `dev.html` and `dev.js`.

**What the tab shows.**

- **Groups.** One section for each group with a count above 0, or that failed, in the server's order. Each has a heading
  (the group's `title`, an `h3`) and its count. A group with a count of 0 that did not fail is left out. The tab itself
  shows the count (`state.counts.inbox`), read to a screen reader as `cockpit.tab.attention`.
- **Items.** A list of rows. A row with a link is an anchor to the link's `href` (so a new tab or a copied link works),
  with the `title`, a second line of `subtitle` and the due time. A row with no link is plain text. A due time in the
  past is marked overdue (`cockpit.inbox.overdue`) and shown in the warning colour (`--skyve-cockpit-warning`),
  refreshed every minute as the Reminders list is. Overdue is judged on the browser's clock.
- **Opening an item.** A plain click opens the link in the page, closing a sheet first, as `openRecord` does
  (`activity.js:302`):
  - a record link (it has a `bizId`) goes through `openRecord`, which asks the host through the cancellable
    `skyve-cockpit-open-record` event and otherwise goes to the router URL. SmartClient opens the record in the desktop;
    PrimeFaces loads the page;
  - a list link goes through a new cancellable `skyve-cockpit-open-list` event, the list counterpart of
    `skyve-cockpit-open-record` (settled by the orchestrator, 28 November 2026: a page load would reload the whole
    SmartClient desktop). SmartClient's harness (`skyve-web/src/js/desktop/harness.js`, beside its open-record
    listener at about line 78) opens the list in the desktop, as the menu opens a list, after the same plain-name checks
    as `openCockpitRecord`, and cancels the event. It opens only the data source of the exact list: a query's list by
    the query's name, a document's list by the link's `defaultQuery` (Mike, 29 November 2026, FOR-MIKE 19 (a); this
    replaces matching the document against the menu's grids, which could open a filtered query of the document). When
    the desktop has no data source of that name, it leaves the link to the panel; otherwise (PrimeFaces, or a list SmartClient cannot place) the panel
    goes to the `href` with `window.location.assign`, a page load, and the panel stays open across it on a wide window
    (decision 55). S17 owns the harness listener and its test; the desktop `skyve-min.js` is rebuilt by the orchestrator
    at the merge.
  - The panel opens only an `href` that starts `?a=e&` or `?a=l&`. A click with a modifier is left to the browser
    (`browserClick`). Opening marks nothing, because an inbox item has no read state.
- **Show more.** Each group has its own button while its server answer has `more`. It fetches the next page at `offset`
  equal to the items held, appends them, and moves focus to the first new row. It is a user action (`attemptByUser`).
- **Empty.** If no group is shown: "Nothing is waiting for you." (`cockpit.inbox.none`). This is also what a customer
  with no provider sees.
- **Loading.** `cockpit.loading` until the first answer.
- **A failed group.** The heading, "This list could not be loaded." (`cockpit.inbox.failed`) and a "Try again" button.
  This covers a group the server marked `failed` (its count is not shown), and a group whose items fetch failed or
  answered 404 (a provider removed while the panel was open). "Try again" fetches the groups again (every provider is
  called again) for the first, and that group's items again for the second. The message sits in the group and not in the
  panel's banner, because it is about one group.
- **A failed groups fetch.** A network or server failure of `GET inbox` itself is a background fetch under the panel's
  error rule (`state.js:72-79`): the banner, cleared by the next good background fetch.
- **Truncated.** A group that has more than the 1,000 items the server will page to says so (`cockpit.inbox.truncated`).
- **The badge needs no change but its wording.** The button's badge sums the three counts already (`panel.js:67`), so
  the inbox items join it as soon as the server's `counts.inbox` is real. The label becomes "Cockpit, {0} need your
  attention" (`cockpit.button.unread`), and `updateButton` also sets the button's `title` to the same label, so the
  tooltip carries the count too (both hosts' tooltip is the static "Cockpit" today). With nothing to attend to the label
  is `cockpit.button`, as now.

**How it fetches.**

- **Opening the tab always reads fresh.** `GET inbox` calls every provider and replaces the cached total (the server
  rule above), and the panel sets `state.counts.inbox` from the sum of the groups' counts. Then, for each group with a
  count above 0 and not failed, in parallel, `GET inbox/items?provider=...&offset=0&limit=20`, with the name through
  `encodeURIComponent`. One slow provider therefore delays only its own group.
- On `changed({what: 'inbox'})` when the tab is on screen: the same, except that a group that already has items fetches
  as many as it holds (at least 20, at most 100) from offset 0 and replaces its list. This keeps the pages "Show more"
  loaded, and keeps focus on the row the user is on, as C1's `refreshActivity` does (`activity.js:151`). The fetches run
  on queues, one at a time for each group, with the "queue once more" rule of `refresh` (`activity.js:120`). The counts
  call is **not** made for this push: the groups' sum sets the inbox count, so the providers are called once, not twice.
- On `changed()` with no item (the stream opened), when the tab is on screen: the counts fetch and the tab's refresh
  both run. They can both call the providers once, and the tab's replaces the cache.
- When the tab is not on screen, `inbox` fetches the counts only, as now.
- Items of a group are replaced by id, so a repeated id is shown once.
- **Each group catches its own failure inside the function `inbox.js` hands to the fetch helpers.** The helpers
  (`attemptInBackground`, `attemptByUser`) put any throw into the panel's banner, and `ServerError` carries no status
  (`server.js:25`), so a group must catch in its own function and set its own `failed` state. Otherwise a removed
  provider would show both a banner and the group. Any failure of a group's items fetch fails that group, whatever its
  status.

**Accessibility.** Each group is a `section` labelled by its heading. The list is a `ul`. Arrow keys, Home and End move
between rows, as the Activity tab's `keyList` does (`ActivityTab.vue:173`). A live region is not used: the tab's refresh
is not an announcement. The count has screen-reader text (`cockpit.inbox.count`).

**`Cockpit.vue`.** Imports `InboxTab`, renders it for `state.tab === 'inbox'`, and the body's `tabindex` rule
(`Cockpit.vue:194`) no longer gives the Inbox tab a tab stop of its own. Assistant keeps `cockpit.coming`.

**The stand-in server** (`standin.js`), built to the shapes above so that the panel meets the server's answers:

- Three providers: "Timesheets to approve" (25 items, the first three overdue, one with markup in its title, links of
  all three kinds, one with no link), "Purchase orders" (3 items) and "Flow tasks", which fails.
- `GET inbox` and `GET inbox/items` with the server's checks: 400 `badPage` for a bad `offset`, `limit` or `provider`
  (offset above 1,000 included), 404 `noSuchInbox` with the server's English text, `failed: true` for a failing
  provider, `more` by asking for one extra and the cap at 1,000.
- `counts.inbox` is the sum of the providers that do not fail, and `GET inbox` replaces it.
- Any `POST` to the inbox paths is 404 `noSuchCall`, after the token check.
- The dev page gets controls: "A provider's items change (inbox push)", "Fail a provider", "Make a provider disappear",
  "Add 30 items".

### The kitchen-sink stand-in provider

It stands in for Flows, is registered by an observer in `demo` as an application's would be, and is the executable
example that a provider author reads. It lives in `modules.kitchensink` of skyve-war, owned by S18.

- **`KitchenSinkInbox implements InboxProvider`.** `name()` is `Kitchen sink inbox`. It keeps, for each user id, a
  copy-on-write list of items and a `broken` flag, in a `ConcurrentHashMap`. `count` is the list's size. `items` slices
  the list. When `broken`, both throw `IllegalStateException`. It holds no data for a user until an action gives it
  some, so **it adds nothing to anyone's badge by default** and the C1 and C2 SAIL suites are unaffected. Its Javadoc
  says that its state is in memory, which is why its actions need no commit before `inboxChanged`; a provider with a
  table reads its own data, and its callers follow the contract above.
- **`KitchenSinkInboxObserver implements Observer`.** `startup(customer)` calls
  `EXT.getCockpit().addInboxProvider(customer, KitchenSinkInbox.INSTANCE)`, and `shutdown(customer)` removes it by name.
  The other seven methods do nothing. `demo.xml` gains `<observers><observer
  className="modules.kitchensink.KitchenSinkInboxObserver"/></observers>` after `<interceptors>`. Only `demo` has it, so
  the harness customers have no kitchen-sink provider.
- **Three view actions** on the kitchen sink's edit view, with `dev` role privileges (`kitchensink.xml`) and view
  entries (`edit.xml`), in the style of `NotifyMe`:
  - `FillInbox`: gives the signed-in user 25 items "Kitchen sink task 1" to 25, subtitle "Waiting in the kitchen sink",
    task n due (n - 4.5) hours from now (so tasks 1 to 4 are overdue). Task 1 links to the user's contact record, task 3
    to the Contacts list (`InboxLink.list("admin", "Contact")`), task 4 to the Tags query list, and the rest to the
    contact record again. Task 2's title holds `<img src=x onerror="window.sailInboxXss = 1"> **bold**`, the fixture
    that proves item text is inert. Task 5 carries a deliberately bad link (a module that does not exist), so the
    panel's "no link" row is seen. If the user has no contact it throws a `ValidationException`.
  - `ClearInbox`: empties the user's items and clears `broken`.
  - `BreakInbox`: sets `broken`, so the user's group shows "could not load".
  - Each then calls `EXT.getCockpit().inboxChanged(user)` as its last statement.
  - As `NotifyMe`, the view's required Text is typed first in SAIL, because the server validates the bean before an
    action.
- **Why it can be switched.** A failing provider is needed to see "could not load" in a browser. A permanently failing
  provider would break every demo user's inbox, so the failure is a state the user sets.

### Upgrade notes

For `docs/skyve-12-changes.md`, written by S18. It follows the form of the Messages entry. The headline, the Java API
list and a section:

- **Headline.** "**The cockpit's Inbox.** Application code supplies the things that wait for a user, as an
  `InboxProvider` registered for a customer. The panel's Inbox tab shows them grouped by provider, and the badge counts
  them. See [The inbox](#the-inbox)."
- **Java API.** Added: `org.skyve.cockpit.InboxProvider`, `InboxItem`, `InboxLink`, `InboxPage`;
  `Cockpit.addInboxProvider(Customer, InboxProvider)`, `removeInboxProvider(Customer, String)`, `inboxChanged(User)` and
  `inboxChanged(Collection<String>)`. `Cockpit` has four more abstract methods, so an implementation of your own must
  add them. What the panel reads is Skyve's own (`InternalCockpit`), not for applications.
- **The inbox section.** What a provider is. How to write one and register it from an `Observer` declared in the
  customer XML (the snippet in the contract), once for each customer; a blank name stops the application starting. The
  rules, from the Javadoc text: thread-safe; quick; must not write and must not catch a persistence exception and carry
  on; runs as the signed-in user with the user's own permissions; items are plain text and one link, to a record or a
  list, which the cockpit checks against the customer's metadata (a bad link is shown without a link and logged). What
  the cockpit does when a provider fails: the group says it could not be loaded and the error is logged. A slow provider
  has no timeout and holds a request thread; calls over 2 seconds are logged. **The count:** the badge's count is cached
  per user for 60 seconds on each node, cleared by `inboxChanged` on that node. **When to call `inboxChanged`:** when a
  user's items change. A call inside a transaction pushes after its commit, so the badge is right once the change commits (open
  question 15); call it in the transaction that makes the change. Opening the Inbox tab always reads fresh and replaces the
  cached count, so the tab is always right. `inboxChanged` pushes on this node only, as all push does. The kitchen
  sink's provider is an example.
- **What changed for users.** The badge may include inbox items. Its accessible label and tooltip now say "Cockpit needs
  your attention: {0}", where they said "unread"; the wording reads right for any count without plural forms. The Inbox tab no
  longer says "coming".
- **What does not change.** No table, no setting, no `web.xml` change. A customer with no provider is unchanged. Skyve's
  vue output changes, so the browser fetches new files only after Mike bumps `WEB_RESOURCE_FILE_VERSION` at release
  (said once in the notes already).

## Steps and streams

### Streams

Numbering continues from C2 (S8 to S14). Branches `cockpit-<stream>` off the cockpit head after c2-fixes and
commit-warning merge. The server work is split in two, as C2's S10a and S10 were, so that the interfaces merge first and
the panel and the demo do not wait for the service.

| Stream | Builds | Owns | Waits for |
|---|---|---|---|
| S15 `c3-api` | Step 1 | In skyve-ext: `InboxProvider`, `InboxItem`, `InboxLink`, `InboxPage`, `Cockpit`, the `org.skyve.cockpit` `package-info`, `CockpitInjectable`, `InboxRegistry`, and in `InternalCockpit` and `DefaultCockpit` the three reading methods, the records and `INBOX_CHANGED` (the methods are stubs that throw `UnsupportedOperationException`; S16 owns them from the merge), `inboxChanged` and registration in `DefaultCockpit`; tests `InboxRegistryTest`, `CockpitInboxChangedH2Test`, `InjectablesDelegateTest`, `CockpitStaticSingletonTest`. Merged as soon as it compiles and passes | Nothing |
| S16 `c3-server` | Steps 2 and 3 | `DefaultCockpitInbox` and the three reading methods in `DefaultCockpit`; the `org.skyve.impl.cockpit` `package-info`; `CockpitServlet` (routes, links, `counts`, Javadoc); `util/AbstractCockpitServletH2Test` (an `everyInboxCall` helper and its use in the shared refusal loops); `CockpitInboxH2Test`, `CockpitInboxServletH2Test`; the `cockpit.server.noSuchInbox` rows in the five bundles | S15 |
| S17 `c3-panel` | Steps 4 to 6 | SmartClient's `skyve-cockpit-open-list` listener in `skyve-web/src/js/desktop/harness.js`; `skyve-vue/src/cockpit/`: `InboxTab.vue`, `inbox.js`, `Cockpit.vue`, `panel.js`, `strings.js`, `cockpit.css`, `standin.js`, `dev.html`, `dev.js`; `skyve-vue/src/cockpit.js`; their Vitest tests (`test/cockpit-inbox*.test.js`, `cockpit-standin-inbox.test.js`, and the existing tests whose expectations change, `cockpit-replay.test.js`, `cockpit-strings.test.js` and the button-label ones); `HarnessView.COCKPIT_STRING_KEYS` and `HarnessViewTest`; the panel's rows and the changed `cockpit.button.unread` in the five bundles | Nothing (the JSON shapes are fixed above) |
| S18 `c3-demo` | Steps 7 to 10 | `customers/demo/demo.xml`; in `modules/kitchensink`: `KitchenSinkInbox`, `KitchenSinkInboxObserver`, the three actions, `kitchensink.xml`, `KitchenSink/views/edit.xml`, and their tests; `skyve-war/src/test/java/sail/` (`kitchenSink/inbox.suite.xml`, `InboxSuiteSailIT`, `pf/pf-inbox.xml`, `sc/sc-inbox.xml`, and the label text in the existing scripts that assert the button's label); `docs/sail.md`; the C3 entry in `docs/skyve-12-changes.md` | S15 merged for steps 7 and 8; S16 and S17 merged for step 9 |

The `cockpit-<stream>` plan files and generated domain are not touched: C3 has no document.

### Order

1. **Wave 1**: S15 and S17 start together. S15 is short and merges first. S17 builds against the shapes above, and its
   stand-in is the server for the panel until S16 is merged.
2. **Wave 2**: S16 and S18 start when S15 is merged. S18's steps 7 and 8 need only registration and `inboxChanged`. S18
   runs step 9, the SAIL suite, when S16 and S17 are merged too.
3. **C3 gate** once all four are merged: the orchestrator rebuilds the vue output once and runs step 11.

### Steps

1. **API, registry and `inboxChanged`** (S15). `InboxProvider`, `InboxItem`, `InboxLink`, `InboxPage`, the four
   `Cockpit` methods, `CockpitInjectable`'s delegation, the `InternalCockpit` methods, records and `INBOX_CHANGED`,
   `InboxRegistry` (add, replace in place, remove, order, two customers kept apart, the cache's map with `isFresh`,
   cleared by add, remove and `inboxChanged`), `inboxChanged` (cache clear, then push; the collection overload, its cap
   and the empty case), `DefaultCockpit` holding the registry, and the Javadoc (the text in [The public
   API](#the-public-api), with no plan references): `Cockpit`, `InboxProvider`, `InboxItem`, `InboxLink` and the package
   file. Unit tests in skyve-ext, with no database; the push test is an H2 test with a `Receiver`.
2. **The guarded call, the cache and the checks** (S16). `DefaultCockpitInbox`: `countInbox`, `inboxGroups`,
   `inboxItems`, the five steps of [Calling a provider](#calling-a-provider), the cache rules (`inboxGroups` never reads
   it, always writes it, and `countInbox` writes a total only when no provider failed), the clamps,
   `DefaultCockpit.shorten`, the slow-call log, and the package Javadoc. H2 tests through a real persistence as real
   users (see the table).
3. **The servlet** (S16). The two routes, the typed-to-JSON shaping, the link validation and `href` building, the
   `offset` and `limit` checks, `counts.inbox` with the inbox evaluated last, `cockpit.server.noSuchInbox` with its
   translations, the class and `counts` Javadoc, `everyInboxCall` in the test base. Servlet H2 tests.
4. **The Inbox tab** (S17). `inbox.js`, `InboxTab.vue`, `Cockpit.vue`, `cockpit.js` (including its header comment at
   `cockpit.js:15-19`), `cockpit.css`. Vitest tests (decision 56): the fetches and the replace-by-id merge, the refresh
   that keeps what "Show more" loaded, opening the tab reading fresh, the failed group's states with each group catching
   inside its own function (no banner for a group), the 404 for a removed provider, overdue marking, the three link
   kinds and the row with no link, the refusal of an `href` that does not start `?a=e&` or `?a=l&`, the `changed`
   routing for `inbox` (no counts call when the tab is shown) and for no item, `browserClick`, keyboard navigation, and
   that no `innerHTML` is used.
5. **The stand-in and dev page** (S17). `standin.js` built to the contract, `dev.html` and `dev.js` controls, and a
   Vitest file for the stand-in as C2's `cockpit-standin-messages.test.js` is.
6. **Strings and the badge wording** (S17). `strings.js`, `COCKPIT_STRING_KEYS` in the same order, `HarnessViewTest`,
   the five bundles; the new `cockpit.button.unread` text and `cockpit.tab.attention`; `updateButton` setting `title` as
   well as `aria-label`. Update the C1 and C2 tests whose expectations change: `cockpit-replay.test.js:44`, the
   button-label tests, and any test that expects the Inbox tab to say `cockpit.coming`.
7. **The provider and observer** (S18). `KitchenSinkInbox`, `KitchenSinkInboxObserver`, the `demo.xml` entry. Tests: the
   provider's state, the observer's `startup` and `shutdown` through the real `CustomerImpl` of `demo` (`notifyStartup`,
   `notifyShutdown`), a repeated `startup` leaving one provider.
8. **The three actions** (S18). `FillInbox`, `ClearInbox`, `BreakInbox`, with `kitchensink.xml` and `edit.xml`. Tests as
   `NotifyMeH2Test` does (`modules/kitchensink/KitchenSink/NotifyMeH2Test.java`): the user's items and the push to them.
9. **The SAIL suite** (S18), and the label text in the existing scripts. See the [AI validation
   plan](#ai-validation-plan).
10. **Notes** (S18). The C3 entry in `docs/skyve-12-changes.md` (the text above) and a "Kitchen sink: inbox" section and
    a table row in `docs/sail.md`, in the form of "Kitchen sink: cockpit" (`docs/sail.md:3128`), saying that a run
    killed before its last step leaves items in the server's memory until a Clear or a restart.
11. **Gate** (orchestrator). Rebuild skyve-vue's output once for the phase, and check that neither `skyve-min.js` bundle
    changes. Recheck the stand-in against S16's final servlet, answer for answer. Run the whole AI validation plan and
    the acceptance checklist. Apply the edits to `plan_cockpit.md` listed at the end of this plan.

### Gate for each stream

| Stream | Gate |
|---|---|
| S15 | `InboxRegistryTest`, `CockpitInboxChangedH2Test`, `InjectablesDelegateTest`, `SkyveCDIProducerTest`, `CockpitStaticSingletonTest`; C1's and C2's cockpit tests unchanged and passing; coverage of every changed line; Sonar 0 on changed lines; ECJ 0 new |
| S16 | `CockpitInboxH2Test`, `CockpitInboxServletH2Test`, `CockpitStringsTest`, C1's and C2's cockpit tests unchanged and passing (their `counts` tests keep passing with `inbox` 0); coverage; Sonar 0; ECJ 0 new |
| S17 | The dev page shows every state against the stand-in (empty, three groups, a failed group, a removed provider, long lists, the three link kinds, overdue, markup in a title, narrow window); `npm test` and the ant build that runs it succeed; `CockpitStringsTest` and `HarnessViewTest` pass; no `innerHTML` in the tab's source; Sonar JS 0 on changed lines |
| S18 | The provider, observer and action tests; `NotifyMeH2Test` unchanged; `KitchenSinkSuiteSailIT`, C1's `CockpitSuiteSailIT` and the new `InboxSuiteSailIT` pass in both renderers with no fixed sleeps; `git status` shows only S18's files |
| C3 gate | All merged and rerun together, the inbox suite last; `MessagesSuiteSailIT` (destructive, on a disposable server) and `ConvertersSuiteSailIT` still pass, as the panel's shared files and the button's label changed; the checklist |

## Acceptance checklist

**C3 complete (28 November 2026), at `29ca967f94`.** Every item met: 45 by the phase gate's checks (evidence per item in
`~/skyve-sail-work/cockpit/gates/c3-phase/RESULTS.md`, on `05cfe32998`), and the two reworded items (the slow-call path,
the desktop bundle) as stated. The gate's fix round then made `inboxChanged` push after the commit (open question 15) and
was reviewed and re-run: 25,000 unit tests, 0 failures; ECJ 0 new; SAIL Inbox, Cockpit and Messages pass in both
renderers.

Public API and registry:

- [x] `EXT.getCockpit().addInboxProvider(customer, provider)` registers for that customer only. A user of another
      customer never sees it, never reaches it by name, and no call is made to it for them.
- [x] A provider registered again under the same `name()` replaces the earlier one and keeps its place in the order.
- [x] `removeInboxProvider` removes it; an unknown name is a no-op; a blank name is refused.
- [x] `CockpitInjectable` delegates all four calls, and `@Inject Cockpit` gives them.
- [x] After `CockpitStaticSingleton.setDefault()` the registry is empty.

The calls and the count:

- [x] `GET /cockpit/inbox` lists the user's customer's providers in registration order with count, heading and `failed`.
- [x] `GET /cockpit/inbox/items` returns a page by `offset` and `limit`, with `more` correct, and pages without gaps or
      repeats when nothing changes. An offset above 1,000, a negative one and a non-number answer 400; a `limit` above
      100 is cut to 100 and one below 1 answers 400.
- [x] `counts.inbox` is the sum of the groups' counts, with a failing provider adding nothing, and `counts` still
      answers 200 when a provider throws.
- [x] Each provider's count is clamped to 1,000,000, and a negative count fails that provider.
- [x] Items are cleaned: a blank id or title drops the item; long text is shortened with an ellipsis; more items than
      `limit` are trimmed.
- [x] A heading is the provider's name through the i18n lookup, in the user's language.
- [x] A `POST` to an inbox path is refused without a token (403) and with one answers 404. No method other than `GET` or
      `POST` is answered.
- [x] For a customer with no provider, `counts` and `GET inbox` call no provider, and a spy shows it.

Links:

- [x] A valid record link, list-of-document link and list-of-query link each come back with the `href` shown in the
      table, with names URL-encoded.
- [x] A link with a module the customer does not have, an unknown document, an unknown query, a bizId that fails `isId`
      or a mix of shapes is not sent: the item is shown with `link: null`, and the answer is still 200.
- [x] The panel opens a record link through the open-record event and a list link through the open-list event (SmartClient opens it in the desktop), falling back to its `href`, and shows
      a row with no link, or with an `href` that does not start `?a=e&` or `?a=l&`, as plain text.

Failure and the transaction:

- [x] A provider that throws shows `failed` in its group, is logged with its name, and does not stop another provider's
      group or the request.
- [x] A provider whose query fails in the database leaves the request answering 200 and later cockpit calls in the same
      request working, because the inbox begins again.
- [x] A call over 2 seconds takes the slow-call path, which logs a warning naming the provider (the test runs the path; the
      tests have no logging backend, so the line itself is read in the code and a deployed server's log).
- [x] "Try again" calls the provider again.
- [x] A provider that uses `withDocumentPermissionScopes` itself works, and the next provider sees the user's own
      scopes.
- [x] A provider sees the signed-in user's own scope: two users with different `Tag` rows get different counts.

The cache and the push:

- [x] A second `countInbox` that finds a fresh entry makes no provider call. An entry past 60 seconds is not used (by
      test, through `isFresh`).
- [x] `GET inbox` calls every provider even when a fresh entry exists, and replaces the entry, so a later `counts` shows
      the new total with no provider call.
- [x] A total is not cached when a provider failed.
- [x] `inboxChanged(user)` makes the next `counts` call the providers and pushes `{"type": "c", "what": "inbox"}` to
      that user only.
- [x] The cache is cleared before the push: a receiver that fetches the count on being pushed sees the new count.
- [x] `inboxChanged(Collection)` pushes to each user, does nothing for an empty collection, and refuses over 1,000.
- [x] Adding or removing a provider clears the cache.
- [x] No `GET` pushes. The cockpit's own code changes nothing on these calls but the count cache.

Security:

- [x] A public user (with a cockpit role), an anonymous request and a user without a cockpit role are refused by every
      inbox call and counts, and no provider is called.
- [x] An unknown provider and another customer's provider both answer 404 `noSuchInbox`.
- [x] No error text holds a provider's name, an item's text or an exception message.
- [x] Item text never becomes markup in the panel, in either renderer.

The panel:

- [x] The Inbox tab shows groups with headings and counts, rows with title, subtitle and due time, and overdue ones
      marked.
- [x] A click opens the item's link in the page (SmartClient opens a record in the desktop and a list by a page load;
      PrimeFaces loads the page; the panel stays open on a wide window), and a modified click is left to the browser.
- [x] "Show more" appends the next page of its group and moves focus to the first new row.
- [x] A failed group says so with "Try again" and shows no banner. A removed provider's group fails the same way and the
      others carry on.
- [x] "Nothing is waiting for you." shows for no groups, including for a customer with no provider.
- [x] Opening the Inbox tab reads fresh items and refreshes the badge's inbox count.
- [x] A push of `inbox` updates the badge, and the Inbox tab when it is showing, without a page load, keeping loaded
      pages, and without a separate counts call when the tab is showing.
- [x] The button's accessible label and tooltip say "Cockpit needs your attention: {0}" in all five bundles, and the
      Messages tab still says "unread" for a thread.
- [x] The panel's strings are in `strings.js`, `COCKPIT_STRING_KEYS` and five bundles, and `CockpitStringsTest` passes.
- [x] Ecuador, diamond and ultima are unchanged; the PrimeFaces `skyve-min.js` is unchanged, and the desktop one changes
      only for SmartClient's open-list listener in `harness.js` (rebuilt by the orchestrator).

The kitchen sink:

- [x] The kitchen-sink provider is registered by `demo`'s observer through `<observers>`, adds nothing to anyone's badge
      by default, and is absent from the harness customers.
- [x] Fill, Clear and Break change the signed-in user's inbox and push to them, in both renderers.
- [x] A failed inbox run is cleaned by the suite's last step, and C1's and C2's SAIL suites still pass.

## Better engineering notes

- **Providers run on request threads.** A slow provider costs a servlet thread until it returns. The cache and the
  2-second log are all the protection. A hard timeout needs a worker thread with its own persistence and is left for
  when a real provider (Flows) shows that it is needed.
- **The caches are per node.** With several servers a change made on one node clears only that node, and push is per
  node too (decision 4). The 60-second expiry is what makes the other nodes right.
- **The count is not a snapshot of the list.** The badge's count (cached up to a minute) and a group's items (always
  fresh) can disagree by an item or two. Opening the tab brings the badge into line.
- **A call from an action or a Bizlet runs before Skyve commits.** Settled by open question 15: `inboxChanged` defers
  its push with `addAfterCommitWithoutTransaction` (Mike's after-commit work), so the badge is right once the change
  commits.
- **Offsets drift.** An item removed between two fetches shifts a page by one. A refresh replaces the list and a push
  causes a refresh.
- **Providers are per customer, so a multi-customer application registers once for each customer.** This is natural from
  an `Observer`, which is called for each customer.
- **How Flows plugs in later.** Flows is an add-on, not part of Skyve. Its provider is a class that implements
  `InboxProvider`, and the add-on ships an `Observer` that registers it. The application declares that observer in its
  customer XML, one line for each customer, and no new hook is added. Its item maps naturally: `id` the activity's
  bizId, `title` the activity, `subtitle` the flow and step, `due` the due date, and the link the activity's record. The
  cockpit has no knowledge of Flows.
- **The badge says "need your attention".** The badge counts unread notifications and messages and the items waiting, so
  its label no longer says "unread". It reads "Cockpit needs your attention: {0}", which needs no plural forms (the
  panel's string mechanism has none).
- **`Notification.Kind.inbox` is unused** and stays, as C1 left it, for a later phase that wants a notification about an
  inbox item.
- **The stand-in can drift.** It is the server for the panel's tests and the dev page. The gate's recheck against the
  real servlet is what keeps it honest.
- **SAIL state lives in the server's JVM.** The kitchen-sink provider's items sit in memory until a Clear or a restart.
  The inbox suite clears first and last, so a failed run cannot break C1's exact label assertions (now "need your
  attention") or C2's suites.

## AI validation plan

Build and test in an rsync'd mirror, not in the shared checkout. Run no tests in this planning step.

**Order.** Compile first, then tests with the narrowest command that proves the change: `mvn -o -pl <module> -am
-Dtest=<TestClass> -Dsurefire.failIfNoSpecifiedTests=false test -DskipIntegrationTests=true -DskipUnitTests=false` (as
in plan_c2). There is no document, so no domain generation.

**No clock seam and no test seam in production code** (docs/ai/project-agent-guide.md, Test Restraint). Expiry is tested
through the cache record's `isFresh(long nowNanos)`, which takes the time as an argument, as the public user cache's
does. The 60-second rule is proved by that arithmetic, and the "no provider call on a fresh entry" rule is proved with a
provider that counts its calls. No test waits 60 seconds.

**The test harness.** `AbstractCockpitServletH2Test` turns the cockpit on for the harness customer and removes it after.
`user(...)` and `persist(...)` make real security users with the `admin.BasicUser` role, which the servlet establishes
from their principal, so every test acts as a real role user and never as the super user, whose scope sees everything. A
test registers its providers with `CockpitStaticSingleton.get().addInboxProvider(customer, ...)` and the base class's
`setDefault()` after each test gives the next test an empty registry. `test2` is the second customer.

| Test | Proves |
|---|---|
| `InboxRegistryTest` (S15, skyve-ext, no database) | Add, replace in place (same position), remove, order, a blank name refused, two customers kept apart, concurrent add, remove and read from several threads ending consistent, the cache's `isFresh` at the boundary, the map cleared when full, and the cache cleared by add and remove |
| `CockpitInboxChangedH2Test` (S15) | `inboxChanged(user)` pushes `{"type": "c", "what": "inbox"}` to that user's receivers and nobody else's, with no content; the collection overload pushes to each, does nothing when empty and refuses more than 1,000; no push for a user who has no receiver |
| `InjectablesDelegateTest`, `SkyveCDIProducerTest` (S15) | `CockpitInjectable` delegates `addInboxProvider`, `removeInboxProvider` and both `inboxChanged` |
| `CockpitStaticSingletonTest` (S15) | `setDefault()` gives a registry with no providers |
| `CockpitInboxH2Test` (S16) | The service as real users: the sum of counts and the order of groups; each provider sees the signed-in user and only their `Tag` rows (two users, two counts); a provider that throws is `failed` and the others still count; a provider whose BizQL fails in the database leaves the transaction usable for the next statement in the same request; counts clamped and a negative count failed; a failed provider's group count is 0 and the total is not cached; `countInbox` calls no provider on a fresh entry and calls them after `inboxChanged`; `inboxGroups` calls every provider with a fresh entry present and replaces it; a receiver that calls `countInbox` when pushed finds the cache cleared; a provider that elevates with `withDocumentPermissionScopes` is followed by one that sees the user's own scope; a customer with no provider makes no call and leaves the transaction alone (a spy); item cleaning (blank id or title dropped, long text shortened, extras trimmed); the offset, limit and `more` |
| `CockpitInboxServletH2Test` (S16) | The two calls through the real servlet as real users: shapes and every key present; statuses (400 `badPage` for offset and limit cases, 404 `noSuchInbox` for unknown and for another customer's, 403 for a public user with a cockpit role, for a user without one and for no principal); a provider spy counts zero calls for each refusal; links (each valid shape gives its `href`, names encoded; an unknown module, document or query, a bad bizId and a mixed shape give `link: null` with the item still listed); `POST` without a token 403, with a token 404; `PUT` 405; no `GET` pushes; `counts.inbox` and a throwing provider still 200, with `countInbox` evaluated after the other counts; the text of every error is a key in the user's language with no name or item text |
| `CockpitStringsTest`, `HarnessViewTest` (S16 and S17) | The new panel keys and `cockpit.server.noSuchInbox` are in all five bundles, with matching `{0}`, in `COCKPIT_STRING_KEYS` and `strings.js`; the changed label text is in all five |
| `KitchenSinkInboxTest`, `KitchenSinkInboxObserverH2Test`, the action tests (S18) | The provider's per-user state; `startup` registers and a second `startup` leaves one; `shutdown` removes; each action changes the signed-in user's items and pushes to that user |

**Vitest** (decision 56), in `skyve-vue/test/`: `cockpit-inbox.test.js` (the data module: fetch order and parallel
groups, replace by id, opening the tab reading fresh, the refresh that keeps loaded pages, `more`, failed and removed
groups caught per group, errors under the panel's rule, the counts call skipped for an `inbox` push while the tab is
shown), `cockpit-inbox-tab.test.js` (rendering, rows as links of each kind, the row with no link, the `href` guard,
overdue, keyboard, focus after Show more, that no title becomes markup, the empty and loading states),
`cockpit-standin-inbox.test.js` (the stand-in answers as the server does, check for check), and the changes to
`cockpit-replay.test.js`, the cockpit entry's `changed` tests and the button's label and tooltip tests. Each new test
has a negative control, as C1 and C2's did.

**SAIL**, in both renderers, as a suite `inbox.suite.xml` in `sail/kitchenSink/` beside `cockpit.suite.xml`, run by
`InboxSuiteSailIT` (tag `sail`; not `destructive`, because the provider is in memory and the suite writes no row). One
script for each renderer, separate copies as Mike chose for C2: `pf/pf-inbox.xml` (the editorial template, tablet) and
`sc/sc-inbox.xml` (SmartClient). Each signs in as `admin` on `demo`, which has the cockpit role, and is independent. The
suite's `<restore file="99-clear.xml">` member runs last, whatever failed, and clears the inbox (see below). **Condition
waits only, each justified, and no fixed sleeps** (docs/sail.md; the project's SAIL rule). The scripts assert on the
Inbox tab's own count and the group's count, not on the whole badge, so unread messages left by another suite cannot
break them. Proposed interactions:

1. **Start clean.** Sign in, mark the user's notifications read through `/cockpit` as C1's suite does, run Clear my
   inbox (typing the required Text first), close the panel.
2. **Empty.** Open the panel on the Inbox tab: "Nothing is waiting for you."
3. **A push fills it.** Run Fill my inbox. The wait is on the Inbox tab's count becoming 25, on the page that ran the
   action (a mark that a page load would clear). The Inbox tab shows a "Kitchen sink inbox" group of 25 and 20 rows.
4. **Show more.** The button appends 5 rows and goes, and focus is on the first new one.
5. **Inert text.** Task 2's title shows as its characters: no `img` in the panel, `window.sailInboxXss` unset, the bold
   markers shown.
6. **Overdue.** The first rows are marked overdue and the later ones are not.
7. **Links.** Task 5's row, with the bad link, is plain text. A click on task 1 opens the user's contact. PrimeFaces:
   the address has `a=e`, `m=admin`, `d=Contact` and the panel is still open. SmartClient: the contact opens in the
   desktop (the host cancels the open-record event) and the panel is still open. A click on task 3 goes to the Contacts
   list: the address has `a=l`, `m=admin` and `q=Contact`, and the list shows.
8. **A live change with the panel open.** With the panel docked on the Inbox tab in the first tab, run Clear my inbox in
   a second tab (`util.sail.call.SwitchTab`): the first tab's list empties on the push, with no page load.
9. **A failing provider.** Run Break my inbox. The group says "This list could not be loaded." with "Try again" and no
   banner. Run Clear my inbox and press "Try again": the empty text returns.
10. **Leave it clean.** Clear, close the panel.

The `99-clear.xml` member (the suite's `<restore>`, which runs last and after failures) signs in as `admin`, types the
required Text and runs Clear my inbox, so a run that stopped part way cannot leave 25 items for C1's label assertion or
for C2's suites. The gate runs the inbox suite last. `docs/sail.md` says a run killed before its last step needs a Clear
or a restart.

The wait in each is on the tab's count, the group appearing or the rows, which is what the push or the fetch produces,
and each is named in a comment. The harness's own `<call>` classes run in the test JVM and cannot reach the server's
memory, so the stand-in's state is driven by its actions, which is why they exist.

**The gate's other runs.** The C3 gate also runs C1's `CockpitSuiteSailIT`, `KitchenSinkSuiteSailIT` (the kitchen sink's
edit view gains three actions), `ConvertersSuiteSailIT`, and C2's `MessagesSuiteSailIT` on a disposable server, because
`Cockpit.vue` and `cockpit.js` are shared and the button's label changed. S18 updates the label text in every SAIL
script that asserts it (`pf-cockpit.xml`, `sc-cockpit.xml`, the Messages suite's `01-conversations.xml` and
`02-live-push.xml` in both renderers, and any other a search for the old label finds).

**Coverage** of changed lines as in [testing-and-coverage.md](testing-and-coverage.md); the executor records the figures
in "AI validation results".

## AI validation results

To be filled in during execution.

## User validation suggestions

- Turn on the kitchen sink in `demo`, sign in as admin, and open the panel's Inbox tab. Run Fill my inbox from the
  kitchen sink view and watch the badge, the tab and the group fill with no page load, in SmartClient and in the
  editorial template.
- Click an item and see the contact open in the page. Click the list item and see the list. Resize to a phone width,
  where the panel is a sheet, and open an item.
- Run Break my inbox and look at "could not load", then Clear and Try again.
- Look at task 2's title, which carries markup, at the row with no link, and at the overdue rows.
- Hover over the button, and listen to it with a screen reader: it says how many "need your attention".
- Write a small provider of your own that counts a document the user can see, register it from an observer, and watch
  the count follow the user's scope: sign in as two users who see different rows.
- Drop the network for a minute and bring it back with the tab open.

## Open questions



Mike settled these on 28 November 2026, except where the line says otherwise. The plan is written on each answer.

1. **Settled (Mike, 28 November 2026): an item's link is a record or a Skyve router action.** Either the edit view of a
   record, `{module, document, bizId}`, or a list, `{module, document}` or `{module, query}`. The server validates each
   part (the bizId as `CockpitServlet.isId` does, the module, document and query against the customer's metadata) and
   builds the Skyve URL. The panel opens records through the cancellable open-record event and lists by the router
   navigation the host uses. Never an arbitrary URL. The shapes, the validation, the table of `href`s and the tests are
   in [The `/cockpit` calls](#the-cockpit-calls). **A bad link is not sent and the item is shown without one** (the
   orchestrator's choice within Mike's answer): dropping the item would hide work that waits for the user and make the
   count disagree with the list, and a row with no link shows the provider's author the fault at once.
2. **Settled by the governing plan: no actions in the panel.** The action is taken in the item's view. A later phase may
   add provider-defined actions, which would need `POST` calls, a provider method and a security design of their own.
3. **Settled (Mike, 28 November 2026): the count cache is kept until `inboxChanged` or 60 seconds, per node, and opening
   the Inbox tab always reads fresh items and refreshes the inbox count, bypassing and replacing the cache.** The expiry
   is a departure from decision 52's words, which Mike has accepted. This also settles the race between a push and a
   caller's commit: a caller in an action or a Bizlet cannot call after the commit, so the badge may lag up to 60
   seconds and the tab is always right (the orchestrator's settlement of the review's M1 and M3, documented in the
   Javadoc and the notes).
4. **Settled (Mike, 28 November 2026): order.** Groups in registration order, items in the provider's own order, empty
   groups hidden, failed groups still shown.
5. **Settled (orchestrator, with the review): limits are few constants.** The page size is the servlet's existing 20 and
   100, the offset is at most 1,000, a count is clamped to 1,000,000, one `inboxChanged` takes at most 1,000 ids, the
   cache holds at most 10,000 users, and a call over 2 seconds is logged. There is no limit on providers and no limits
   class.
6. **Settled (Mike, 28 November 2026): `inboxChanged(Collection<String> userIds)` is added**, capped at 1,000, beside
   `inboxChanged(User)`.
7. **Settled (orchestrator): `inboxChanged` pushes at once**, after clearing the cache, with the contract that a caller
   from an action or a Bizlet calls it before Skyve commits and the badge may lag by up to 60 seconds (question 3).
   There is no post-commit hook, which decision 15 rejected, and no delayed second push.
8. **Settled (Mike, 28 November 2026): slow or failing providers.** Each call is wrapped so that a failing one shows
   "could not load", with the cache and the log of a call over 2 seconds. No permits, no back-off and no failure marks.
   "Try again" calls the provider again. There is no hard timeout, because Skyve's persistence is bound to the request
   thread: a worker would run the provider as a user and in a transaction the cockpit built, and a timeout would abandon
   a thread that still holds a connection. Revisit with Flows, whose provider is the one that might be slow.
9. **Settled (Mike, 28 November 2026): how Flows registers.** The add-on ships an `Observer`, and the application
   declares it in its customer XML, one line for each customer. No new hook.
10. **Settled (orchestrator, 28 November 2026): paging by `offset` and `limit`**, with `more` found by asking for one
    extra. The alternatives are an opaque cursor that each provider issues, and `(time, id)` as for notifications. The
    recommendation: it is the least a provider author must write, the inbox is ordered by the provider and so has no key
    for `(time, id)`, and the cap of 1,000 protects a provider. Drift is handled by refreshing from the start. An opaque
    cursor is better for a provider that wants keyset paging and costs one more type; take it if a real provider asks.
11. **Settled (Mike, 28 November 2026): the heading.** `name()` is also an i18n key, falling back to the name itself.
12. **Settled (orchestrator, 28 November 2026): the stand-in's data is in memory**, empty until a view action fills it,
    so it adds nothing to any badge. The alternative is a persistent kitchen-sink document seeded for each user, which
    would change every demo user's badge and add a document, generated domain and i18n. The stand-in is an example and a
    test fixture; its observer, registration, calls and `inboxChanged` are the real thing, and a query is the part an
    application writes for itself, which the H2 tests show with `Tag`.
13. **Settled (Mike, 28 November 2026): the badge's wording is "need your attention"**, in the button's accessible label
    and tooltip, in all five bundles. S17 owns it, through `strings.js` and `COCKPIT_STRING_KEYS`. The tooltip is the
    same text as the label: `updateButton` sets `title` as well as `aria-label` (the hosts' tooltip is the static
    "Cockpit" today). The Messages tab keeps "unread" for a thread. The label reads "Cockpit needs your attention: {0}"
    (orchestrator's wording of Mike's phrase, so that one item reads right without plural forms).
14. **Deferred (orchestrator, 28 November 2026): the `Observer` boilerplate.** `Observer` has nine methods and no adapter, so each provider
    author writes seven empty ones. Defaulting the seven callbacks in `Observer` (a `skyve-core` change, outside C3's
    scope) would remove it. The recommendation: leave it for C3, and raise it with the next change to `Observer`.

**What this plan adds, for the change-restraint rule** (docs/ai/project-agent-guide.md): `InboxItem`, `InboxLink` and
`InboxPage`, which decision 52's "item shape" and "paging" need; `InboxRegistry`, the per-customer registry that
decision 52 describes, with the count cache Mike kept; `DefaultCockpitInbox`, the guarded call, which keeps
`DefaultCockpit` from growing by another 200 lines; `inboxChanged(Collection)`, which Mike approved; and three
kitchen-sink actions, because a SAIL run cannot reach the server's memory.

## Names checked against the code

Each name this plan cites, with where it was read on `cockpit` at `2c6f27d3da`, 28 November 2026.

| Name | Where |
|---|---|
| `Cockpit` interface, `ACTIVITY`, `MAX_UNFIRED_REMINDERS`, `notify`, `remind`, "Thread-safe: implementations hold no mutable state" | `skyve-ext/src/main/java/org/skyve/cockpit/Cockpit.java:36,41,47,58,69,34` |
| `InternalCockpit extends Cockpit`, `MESSAGES_CHANGED`, `messages()`, `countUnreadNotifications` | `skyve-ext/.../impl/cockpit/InternalCockpit.java:31,37,44,53` |
| `CockpitStaticSingleton.get`, `set`, `setDefault` | `skyve-ext/.../impl/cockpit/CockpitStaticSingleton.java:33,45,52` |
| `DefaultCockpit implements InternalCockpit`, "holds no state", `messages()`, `shorten`, the elevated helper | `skyve-ext/.../impl/cockpit/DefaultCockpit.java:63,61,159,683,521` |
| `CockpitResult` and its invariant | `skyve-ext/.../impl/cockpit/CockpitResult.java:30-47` |
| `CockpitEligibility`, `recipient` | `skyve-ext/.../impl/cockpit/CockpitEligibility.java:46,99` |
| `CockpitInjectable` and its two delegations | `skyve-ext/.../impl/cdi/CockpitInjectable.java:19,26,34` |
| `SkyveCDIProducer.getCockpit` | `skyve-ext/.../impl/cdi/SkyveCDIProducer.java:166` |
| `EXT.getCockpit`, `EXT.push` and its refusal of a cockpit push with no users | `skyve-ext/src/main/java/org/skyve/EXT.java:211,483,489-491` |
| `PushMessage.cockpit(String)`, `cockpit(String, String)`, `hasCockpitItem`, `user(User)` | `skyve-ext/.../util/PushMessage.java:246,265,276,157` |
| The public user cache's `isFresh(nowNanos)` record | `skyve-ext/.../impl/metadata/repository/LocalDataStoreRepository.java:76-85` |
| Test of expiry through `isFresh(nowNanos)` | `skyve-war/src/test/java/org/skyve/impl/metadata/repository/LocalDataStoreRepositoryH2Test.java:260-263` |
| `AbstractHibernatePersistence.begin` (joins a healthy transaction, ends a rollback-only one), `withDocumentPermissionScopes` (resets on exit), `rollback`, `commit` | `skyve-ext/.../impl/persistence/hibernate/AbstractHibernatePersistence.java:875-880,957,1143,1184` |
| The commit-warning stream's "Commit discarded" warning, in `commit` only | `/Users/mike/skyve-cockpit-commit-warning`, `AbstractHibernatePersistence.java` near line 1213 (uncommitted) |
| `Persistence.begin`, `rollback`, `commit(boolean)` | `skyve-core/src/main/java/org/skyve/persistence/Persistence.java:53,61,83` |
| `WebUtil.processUserPrincipalForRequest`, the login record it saves | `skyve-web/src/main/java/org/skyve/impl/web/WebUtil.java:103-157,142` |
| `WebStatsUtil.recordLogin`, "NO COMMIT" | `skyve-ext/src/main/java/org/skyve/impl/util/WebStatsUtil.java:47,70` |
| `Observer` (nine methods), `startup`, `shutdown` | `skyve-core/src/main/java/org/skyve/metadata/controller/Observer.java:23,34,53` |
| `ObserverMetaDataImpl.getObserver` | `skyve-core/.../impl/metadata/repository/customer/ObserverMetaDataImpl.java:65` |
| `CustomerImpl.notifyStartup`, `notifyShutdown` (reverse order) | `skyve-core/.../impl/metadata/customer/CustomerImpl.java:804,824` |
| `ProvidedRepository.notifyAllCustomersObservers` | `skyve-core/.../metadata/repository/ProvidedRepository.java:535` |
| Startup order: observers notified, then singleton set earlier | `skyve-web/.../impl/web/SkyveContextListener.java:178,1194,1479` |
| `observers` element order in the customer schema and metadata | `skyve-core/.../customer/CustomerMetaData.java:40-60`; `skyve-war/src/main/java/schemas/customer.xsd:56` |
| `demo.xml`: `<cockpitRoles>`, `<interceptors>` | `skyve-war/src/main/java/customers/demo/demo.xml:23-28` |
| `User.getCustomer` (non-null), `getCustomerName` (nullable) | `skyve-core/src/main/java/org/skyve/metadata/user/User.java:142,144` |
| `Customer.getModule` (throws `NoResultsException`), `Module.getDocument` (throws `MetaDataException`), `Module.getMetaDataQuery` (nullable) | `skyve-core/src/main/java/org/skyve/metadata/customer/Customer.java:95`; `.../metadata/module/Module.java:243,269` |
| The router's own check of `m`, `d` and `q` | `skyve-web/.../faces/views/HarnessView.java:398-427` |
| The menu's list URL, `?a=l&m=&q=` | `skyve-web/.../faces/views/MenuView.java:257-265` |
| `home.jsp` parameters `a m d q i` | `skyve-war/src/main/webapp/home.jsp:49-56` |
| SmartClient's handler of the open-record event | `skyve-web/src/js/desktop/harness.js:78-82,94-113` |
| `CockpitServlet`: `Answer`, `service`, `process`, `cockpitUser`, `answer`, `answerGet`, `counts` case, unknown path 404 | `skyve-web/.../impl/web/service/CockpitServlet.java:160,227,271,360,381,413,420,446` |
| `CockpitServlet`: the class Javadoc and its `web.xml` sentence, `ID`, `DEFAULT_LIMIT`, `MAX_LIMIT`, `isRollbackOnly`, `Page`, `page`, `isId`, `iso`, `counts(...)` and its Javadoc, `notification(...)`, `sessionText`, `unexpected` | `CockpitServlet.java:60-92,88,123,129-131,336,766,778-799,905,1174,1178-1189,1201,1273,1316` |
| `HarnessView.COCKPIT_STRING_KEYS`, `getCockpitMount` | `skyve-web/.../faces/views/HarnessView.java:51,609` |
| `CockpitStringsTest` `SERVER_SOURCES`, `SERVLET_KEY` | `skyve-war/src/test/java/org/skyve/impl/web/faces/views/CockpitStringsTest.java:50,53` |
| `Util.nullSafeI18n` (key for a missing key, formats only with values) | `skyve-core/src/main/java/org/skyve/util/Util.java:161-207` |
| `Notification.Kind.inbox` | `skyve-core/.../domain/app/admin/Notification.java:46-48` |
| `BasicUser`'s `Tag` at user scope | `skyve-war/src/main/java/modules/admin/admin.xml:201` |
| `NotifyMe`, its privilege and view entry | `skyve-war/.../modules/kitchensink/KitchenSink/actions/NotifyMe.java`; `kitchensink.xml:43`; `KitchenSink/views/edit.xml:236` |
| `NotifyMeH2Test` | `skyve-war/src/test/java/modules/kitchensink/KitchenSink/NotifyMeH2Test.java` |
| `AbstractCockpitServletH2Test`: class, `everyCall`, `everyMessageCall`, `makePublicUser`, `persist`, `user`, `receiver`, `Receiver` | `skyve-war/src/test/java/util/AbstractCockpitServletH2Test.java:67,111,127,213,228,254,271,290` |
| Panel: `TABS`, tab body, the `cockpit.coming` fallback, the screen-reader count text | `skyve-vue/src/cockpit/Cockpit.vue:14,194-198,181` |
| Panel: the badge sum, the label, `updateButton` and its `aria-label` | `skyve-vue/src/cockpit/panel.js:67,72,95,99` |
| The hosts' static tooltip | `skyve-war/src/main/webapp/WEB-INF/pages/templates/editorial/template.xhtml:75`; `skyve-web/src/js/desktop/header.js:113` |
| Entry: `changed`, its header comment on `inbox` | `skyve-vue/src/cockpit.js:103-111,15-19` |
| State: `counts`, the error rule | `skyve-vue/src/cockpit/state.js:54,72-79` |
| `attemptByUser`, `attemptInBackground`, `items`, `serial`, `refresh`, `refreshCounts`, `refreshActivity`, `browserClick`, `openRecord` | `skyve-vue/src/cockpit/activity.js:54,73,96,107,120,135,151,293,302` |
| `recordUrl`, `call`, `ServerError` | `skyve-vue/src/cockpit/server.js:16,54,25` |
| `keyList` in the Activity tab | `skyve-vue/src/cockpit/ActivityTab.vue:173` |
| Stand-in `counts`, `ROUTES` | `skyve-vue/src/cockpit/standin.js:345-349,531` |
| Strings: `cockpit.button.unread`, `cockpit.tab.inbox`, `cockpit.tab.unread` | `skyve-vue/src/cockpit/strings.js:15,20,23` |
| `cockpit.server.*` keys in the English bundle | `skyve-war/src/main/java/resources/i18n.properties:1064-1079,1477-1488` |
| A suite's `<restore>` member, which runs last | `skyve-war/src/main/java/schemas/sail.xsd:998`; `skyve-war/src/test/java/sail/cockpit/messages.suite.xml:61` |
| The Messages SAIL layout and the cockpit's SAIL docs | `docs/sail.md:3128,3332`; `skyve-war/src/test/java/sail/kitchenSink/cockpit.suite.xml` |
| The C1 and C2 notes' form | `docs/skyve-12-changes.md:164,341,422` |
| Decisions 52 and 53; "Inbox (C3)"; "C3: inbox" | `docs/ai/plan_cockpit.md:381-394,942-950,1179-1181` |

## Edits to plan_cockpit.md when this plan is accepted

For the orchestrator, who alone changes plan_cockpit.md:

- **"Inbox (C3)"** (lines 942 to 950): replace the section with a pointer to `plan_c3.md` and a short summary of the
  contract: registration (decision 52), the three methods, the item and its link (a record, or a list by document or
  query, checked against the customer's metadata), the offset paging, the count cache (60 seconds, `inboxChanged`,
  always fresh when the tab opens), the two `GET` calls, the guarded call, and "Flows ships an observer the application
  declares".
- **The phase table**: C3 "Depends on" C1 (and C2 only for the shared panel files); size Small.
- **Decision list**: add Mike's answers of 28 November (links, the cache and the tab, no permits or back-off, the
  collection overload, the heading, the order, Flows, the badge wording) as 69 and following, and note that decision
  52's "until `inboxChanged`" becomes "until `inboxChanged` or 60 seconds".
- **"Server endpoints"**: add the two calls and the shapes, and the new `counts.inbox`. **"Push"**: `inbox` is sent by
  `inboxChanged`, after the cache is cleared. **"Security"**: the inbox paragraph.
- **"Affected modules"**: skyve-ext, skyve-web, skyve-vue and skyve-war cells.
- **"C3: inbox"** (line 1179): replace "Small. It can follow C1 directly" with a pointer to this plan.
- **The C3 acceptance checklist**: add the list above, refined.

15. **Settled (Mike, 28 November 2026), from the C3 phase gate's correctness review (M1):** with the after-commit work
    on `cockpit` (`Persistence.addAfterCommit`, merge `3d33654614`), `inboxChanged` called inside an active
    transaction forgets the counts at once and sends its push through `addAfterCommit`, so the push reaches the panel
    after the change is visible; outside a transaction it pushes at once. Callers change nothing. This replaces the
    "badge can lag up to 60 seconds" guidance and plan text saying callers cannot act after the commit. The C3 fix round
    also audits every cockpit push site (C1 and C2 included) for one that can run before its caller's commit, and
    defers any such push the same way.

