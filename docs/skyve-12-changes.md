# Skyve 12 Changes

What is new in Skyve 12, and what an application has to do to take it.

**Upgrading?** Read [Upgrading: what breaks](#upgrading-what-breaks) first.

## Headlines

- **One CSRF token per session, for PrimeFaces and SmartClient.** The rotating tokens are
  gone. SmartClient changes (saves, deletes, actions, snapshots and tags) are now checked,
  which they were not before, and PrimeFaces postbacks are checked before any value is applied
  or action run. See [CSRF token](#csrf-token).
- **Gzip.** Skyve compresses its script, style and SVG files for browsers that accept gzip,
  on WildFly. See [Gzip](#gzip).
- **The Vue list grid loads as ES modules, and downloads less.** A PrimeFaces view loads a
  small entry module, `skyve/vue/listgrid.js`, which imports the rest of the list grid from
  hashed chunks. The date and time filter calendars load when a filter first opens. It
  replaces `skyve/vue/skyve.js` and `skyve/vue/skyve.css`, which are gone. See
  [The Vue list grid's tags](#the-vue-list-grids-tags).
  - A default grid's first render downloads 618 KB of script (159 KB gzipped) and 225 KB of
    style (27 KB gzipped), against 744 KB (188 KB) and 563 KB (63 KB) for `skyve.js` and
    `skyve.css` before these changes (Skyve 10.0). Opening a date or time filter adds 18 KB
    gzipped.
  - Pages with the Vue list grid no longer load PrimeFlex 3, the primeicons stylesheet
    (PrimeFaces loads its own) or luxon. See item 7 below.
- **The cockpit, off until you switch it on.** A panel beside every signed-in page, in
  SmartClient and the editorial PrimeFaces template, with a button and badge by the avatar.
  Its Activity tab holds the user's notifications and reminders, and push keeps the badge
  current. Application code sends them with `EXT.getCockpit()`. A customer has it only when its
  customer XML lists `<cockpitRoles>`. See [The cockpit](#the-cockpit).
- **Messages in the cockpit.** The panel's Messages tab has direct messages, private channels and
  discussions about a record, with mentions, unread counts on the badge, and an email digest of
  unread messages. Administrators list channels but read no message; a new role,
  `MessageAuditor`, which nobody has until a customer grants it, searches and reads messages, and
  every read it makes is logged. Messages can be archived as audits and mail logs are. See
  [Messages](#messages).
- **The cockpit's Inbox.** Application code supplies the things that wait for a user, as an
  `InboxProvider` registered for a customer. The panel's Inbox tab shows them grouped by provider,
  and the badge counts them. See [The inbox](#the-inbox).
- **Error messages are markup, the same in PrimeFaces, SmartClient and the Vue list grid.**
  Validation, field, required-field and action errors, list and snapshot errors, growls and
  messages, pushed ones included, and server-side questions show their bold, lists, line breaks
  and links, where some
  showed them as text before. Skyve sanitises this text on the server as it is sent, so
  scripts and event handlers never reach the page. Escape what a user typed when you put it
  in a message. See
  [Error messages are markup](#error-messages-are-markup).
- **Security: `OWASP.sanitise` no longer turns escaped text back into markup.** It decoded the
  sanitiser's output, so a stored value such as `&lt;img src=x onerror=...&gt;` ran as script in
  a list column with `escape="false"` (SmartClient and the Vue grid), an unescaped label, a rich
  text or HTML widget, an HTML formatter or a dashboard tile, and a crafted reset-password link
  ran script on `resetPassword.jsp`. See [Sanitised values](#sanitised-values).
- **Security: users are kept to the rows that their document permission scopes allow.** Earlier versions
  did not always do so. Every installation should upgrade, and some applications must act. See
  [Modules that cannot be read](#modules-that-cannot-be-read),
  [Documents that a customer's module changes](#documents-that-a-customers-module-changes) and
  [Scopes after a save or a delete](#scopes-after-a-save-or-a-delete).
- **Security: a push stream ends with its session.** In earlier versions it went on after the user signed
  out or the session expired. See [Push streams and sessions](#push-streams-and-sessions).
- **The Vue list grid's snapshot picker shows its failures.** A failed list, create, update or
  delete is shown in the grid's error dialog, in English like the rest of the grid's text. A
  failed create keeps the name you typed, and while the list reloads the old one is shown
  disabled.
- **List filters that aren't supported.** The desktop's advanced filter no longer offers
  comparisons with another field, which the server never applied. A list filter with one, or with
  a pattern (SmartClient's `...Field` and `...Pattern` operators), filters nothing on any column,
  as it did on text; on a date, number or other column that couldn't read its value it refused the
  whole request, on a variant domain column it was taken for a description to match, and on an
  unknown field it failed. Tagging or untagging all in a list, exporting it and charting it refuse
  such a filter, a regular expression, or a geometry filter under Match None, with a message naming
  the field, as without it they would take in rows the user had filtered out. The list chart now
  shows an advanced filter's validation message, where it was an empty chart, and the export any
  validation message, where it gave a reference number. The Vue list grid says when a desktop
  snapshot is only partly applied, or not at all.
- **Work after the commit, and off the request thread.** `Persistence.addAfterCommit(action)`
  runs an action only once the transaction commits, so a Bizlet or action can send a mail or
  call another system only for work that was saved. `EXT.runAsync` and `EXT.callAsync` run
  short work off the thread now. Mail gains `sendMailAsync` and `sendMailAfterCommit`, and
  Skyve's password reset, two-factor code and security log mails no longer wait for the mail
  server. See [After-commit actions, async work and async mail](#after-commit-actions-async-work-and-async-mail).
- **A refused page says so, and offers the way to open it.** A link to a list or record that access
  control refuses shows a page that says it cannot be opened here, in place of the generic error page
  with a reference. Where the user has the access in another UX/UI that the application can switch to,
  it offers to switch and open it. PrimeFaces and SmartClient lists are refused before they render. See
  [Refused links](#refused-links).
- **Agents, off until you switch them on.** An AI agent (an MCP client such as Claude Code) can find and read what
  a user can see, as that user, through `POST /mcp` and a token the user issues in the new "Agent Tokens" list. With
  a read token it describes the user's modules, documents and lists, searches them, and queries the user's lists;
  with a read and write token it also opens records in their views, fills them in (grids, zoomed-in rows and lookups'
  records included), runs their actions and saves them, through the view as the user would, and deletes, or runs an
  action whose agent policy is `human`, only with the person's confirmation; an action whose agent policy is `never`
  is never run by an agent. A customer has it only when its customer XML lists `<agentRoles>`. See
  [The agent service](#the-agent-service).
- **Expressions that people and agents type are checked before they run.** The expression gate reads the `{el:...}` and
  `{rtel:...}` parts of text users save, and an agent task's expressions, as a strict subset of EL typed from the
  metadata, and refuses what would run code or give a wrong answer: an operator on a Skyve decimal (use its methods,
  `bean.total.multiply(newDecimal2FromString('0.1'))`), a decimal literal, a division of whole numbers, an enumeration
  compared with a string that is not one of its constants, a decimal passed where a whole number is taken, and a
  `Decimal2('...')` constructor beside a function call, which always fails. A refusal says where, what it found, what it
  expected and how to write it instead. Metadata keeps full EL and gets warnings in `generateDomain`. A scan job lists
  the stored rows the gate refuses, once after the upgrade, and stored report templates call no Java method but bean
  getters and what the application allows. See [The expression gate](#the-expression-gate).

## Upgrading: what breaks

Work through this list. Each item links to the detail.

1. **Your own PrimeFaces pages need the token.** A page of yours that uses a Skyve template
   and posts back from a plain `<h:form>` must use `<s:csrfForm managedBean="...">` instead,
   or add the hidden input to the form. Otherwise its postbacks go to the expired page. See
   [CSRF token](#csrf-token).
2. **Your own SmartClient or HTTP clients must POST their changes with `_csrf`** to
   `smartedit`, `smartlist`, `smartsnap` or `smarttag`; a change sent any other way is refused.
   Skyve's own clients (the SmartClient widgets, the Vue list grid and the Flutter client)
   already do.
3. **Java that used the old token API no longer compiles.** `CSRFTokenCacheConfig`,
   `UtilImpl.CSRF_TOKEN_CACHE` and the `StateUtil` token-set methods are gone, and
   `StateUtil.createToken()` returns a `String`. See [Java API](#java-api).
4. **Tidy `skyve.json`** (optional). The `state.csrfTokens` block is ignored and can be
   deleted. So can the old `tokens` disk store in the cache directory. A new optional `agent`
   block sets the agent service's rate limit (`requestsPerMinute`, 120 by default; see
   "Limits" under [The agent service](#the-agent-service)) and, in `agent.task`, the limits of
   a task run (see [Tasks for agents](#tasks-for-agents)).
5. **Update (re-copy) the PrimeFaces templates.** Your project's copies of the templates'
   `view.xhtml` load `vue/skyve.js` and `vue/skyve.css`, so the Vue list grid does not load
   until they are updated. See [The Vue list grid's tags](#the-vue-list-grids-tags).
6. **Take the new `undertow-handlers.conf`** to get gzip. See [Gzip](#gzip).
7. **PrimeFlex 3 classes no longer come with the Vue list grid.** Its stylesheet keeps only
   the classes the grid uses (`flex`, `flex-row`, `flex-column`, `gap-2`, `gap-3`, `gap-5`,
   `justify-content-center` and `field`). A view of yours with the Vue list grid that relied
   on another PrimeFlex 3 class (`grid`, `col-6`, `align-items-center`, ...) loses it.
8. **If you rebuild skyve-vue yourself, bump `WEB_RESOURCE_FILE_VERSION`.** See
   [Caching the Vue list grid](#caching-the-vue-list-grid-and-bumping-the-version).
9. **A user's push streams over the cap now take turns while the user is active** (every installation). See
   [Push streams over the cap](#push-streams-over-the-cap). **A page of yours that uses
   `sse:connect` must load Skyve's current `skyve-min.js`**, and a client of yours that reads the
   push stream sees an empty push first. See
   [Push streams that end](#push-streams-that-end).
10. **Two new tables, `ADM_Notification` and `ADM_Reminder`.** With `ddlSync` on they are made
    at startup; otherwise create them before you start. See [The cockpit](#the-cockpit).
11. **To switch the cockpit on, re-copy its files first, then add `<cockpitRoles>`.** Without
    `<cockpitRoles>` nothing changes. See [Switching it on](#switching-it-on).
12. **Building skyve-vue needs Node ^22.22.2, ^24.15.0 or 26 and later** (it was ^20.19.0 or
    22.12.0 and later), for its tests (Vitest), which its build runs first.
13. **A change of public user can take up to 30 minutes to be seen, and a failed lookup no
    longer passes the public user off as an ordinary user.** Skyve keeps each customer's public
    user for 30 minutes on each server. See [The public user is cached](#the-public-user-is-cached).
14. **Escape user-entered values in your messages.** A message's markup is now applied
    everywhere, so a value a user typed that you put into an error, growl or message is shown
    as markup unless you escape it: `{name|EscapedHTML}` in a document's `<message>`, or
    `OWASP.escapeHtml(value)` in Java. See [Error messages are markup](#error-messages-are-markup).
15. **`OWASP.sanitise` returns HTML, not text.** Code of yours that sanitises a value to store it,
    compare it, put it in a URL or script, or show it escaped gets `Tom &amp; Jerry` where it got
    `Tom & Jerry`: call `OWASP.sanitiseToText(policy, value)` instead, which returns the text.
    Output that writes it as HTML needs no change. Re-copy `pages/expired.jsp`, `loggedOut.jsp`, `login.jsp`, `resetPassword.jsp` and
    `htmlEdit/browseImages.jsp` if your project has its own copies. See
    [Sanitised values](#sanitised-values).
16. **Five new tables for messages, and new columns.** `ADM_MessageThread`,
    `ADM_MessageThreadMember`, `ADM_Message`, `ADM_MessageDeletion` and `ADM_MessageAuditLog`; two
    nullable columns on `ADM_Notification` (`linkMessageId`, `digestedTime`) and one on
    `ADM_SecurityUser` (`cockpit_digest`). With `ddlSync` on they are made at startup; otherwise
    create them before you start, with their indexes. A database that already has `ADM_Message`, from
    a pre-release of Skyve 12, needs its new index on `archiveTimestamp` (see
    [Archiving messages](#archiving-messages)). See [Messages](#messages).
17. **A customer override of `admin.User` must add the `cockpit` association.** See
    [Overriding admin.User](#overriding-adminuser).
18. **With `smtp.logBodyExcerpt` on, the start of each message digest is kept in the mail log**,
    which administrators can read. See [The email digest](#the-email-digest).
19. **H2 index names now include their table**, so an H2 database gets its indexes again under the
    new names at its next DDL update; the old ones stay until you drop them. See
    [Messages](#messages).
20. **A class of yours that implements `Persistence` directly, or extends `AbstractPersistence`,
    must add `addAfterCommit`.** One that extends `AbstractHibernatePersistence` needs nothing. A
    custom `MailService` still compiles (its new methods have defaults), but see item 21.
21. **Password reset, two-factor code and security log mails are sent off the request thread.**
    A failure to send one is in the mail log and the server log, not on the page. The password
    reset mail is sent once the reset token is committed, so a failed send no longer rolls the
    token back: the user asks again. **A custom `MailService` is now called on the `skyve-async-n`
    threads for these mails**, possibly two at once, with no HTTP request (`EXT.getHttpServletRequest()`
    throws there) and no CDI request scope: it must be thread-safe and must not need either. It
    also runs with the user's persistence bound but no transaction, so it must not write to the
    database through that persistence. See
    [After-commit actions, async work and async mail](#after-commit-actions-async-work-and-async-mail).
22. **A class of yours that implements `User` directly must add `canAccess(UserAccess)`.** One that
    extends `UserImpl` or `SuperUser` needs nothing, and nor does a mock. See
    [Refused links](#refused-links). Its `getCustomer()` must also be a `CustomerImpl`, as loading and
    saving a bean needed already: setting such a user, or a mocked one, on a Hibernate persistence now does too.
23. **To get the refusal page, take `pages/refused.jsp`, `web.xml` and the i18n keys, and let your
    `UxUiSelector` say what it can switch to.** Until then a refused record goes to the error page, as it
    did, and so does a refused list, which rendered without its rows. See
    [Refused links](#refused-links).
24. **Texts no longer follow the JVM's default locale.** A language with no `i18n` bundle, English
    included, now gets the root bundle's English. It got the bundle of the JVM's default locale where
    there is one, so a JVM in German showed English users German. If you relied on that, add a bundle
    for the users' language. If your own English is in a country's bundle, such as `i18n_en_AU`, put it
    in `i18n.properties` or `i18n_en.properties`: plain English no longer finds it through the JVM's
    default locale.
25. **Security: a push stream ends with its session** (every installation). It went on after the user signed out or
    the session expired, and still got their pushes. A page whose user is signed in again by Remember me
    or container SSO gets none until another request of theirs has signed them in and they come back to it,
    or it is reloaded. See
    [Push streams and sessions](#push-streams-and-sessions).
26. **Security: Skyve now refuses to start, and refuses to evict its metadata, if it cannot read every
    module and every customer's version of one.** It also refuses to evict it if one has been removed.
    Check that the operating system user that Skyve runs as can read everything in the deployed `modules` and
    `customers` directories, and restart to remove a module or a customer's version of one. See
    [Modules that cannot be read](#modules-that-cannot-be-read).
27. **Security: document permission scopes now cover every document of a customer's version of a module.**
    If a customer of yours overrides a module, or has one of its own, code of yours can read fewer rows of
    a document that its version adds, leaves out, or makes persistent, transient or dynamic. See
    [Documents that a customer's module changes](#documents-that-a-customers-module-changes).
28. **Security: saving a bean of a document that extends another no longer changes the scope of the document
    at the top of the hierarchy**, so code of yours that reads that document after the save can read other
    rows than it did. See
    [Scopes after a save or a delete](#scopes-after-a-save-or-a-delete).
29. **Security: with documents of one name in two modules, accesses, privileges and lists can change.** Where a view
    has a relation inherited from another module's document, or is another module's component, or a query
    is imported, Skyve now uses the document that the relation or the query names. Where a name is of the
    one document in every module that uses it, only the accesses of components' lookups can change, and the
    JSON data source of a lookup that has a query. See
    [Documents of one name in two modules](#documents-of-one-name-in-two-modules).
30. **Domain generation now refuses a customer's override that makes a document that other persistent or
    mapped documents extend mapped, persistent or transient when the vanilla document is not, or changes its
    strategy or table, or gives a mapped one a table or takes its table away, or makes persistent a document
    that extends another and is transient in the vanilla module**, such as an override of a mapped base with
    `<persistent name="..."/>`. The documents that extend it are mapped by the vanilla document's persistence,
    in tables that every customer shares, so the customer's mapping could not follow. A mapped base made
    persistent gave a customer `orm.hbm.xml` that did not load when a document extended it with the joined
    strategy, and its attributes were not saved for that customer when the extending document had no strategy.
    A joined base made single failed other customers' saves of the documents that extend it, a single base made
    joined gave a mapping that did not load, a base's table renamed failed the customer's saves of them, a
    mapped base without a table given one stopped generation with a `NullPointerException`, and a transient
    document made persistent could not be saved. A document that extends nothing may leave out
    `strategy="joined"`, or add it, as it maps the same. Generation now stops, naming the customer, the document and the documents that extend it.
    Keep the vanilla document's persistence, strategy and table in the override (keep a mapped base mapped),
    or change the vanilla document, and generate again. See
    [Overrides in an inheritance hierarchy](typed-metadata-references.md#overrides-in-an-inheritance-hierarchy).
31. **Security: a Corrupt Archive Error whose file name is not a plain `.archive` name in its document's archive
    directory now fails** instead of being acted on, and DevOps can no longer create or change one in its views,
    only read and delete it. See [Recovering a corrupt archive](#recovering-a-corrupt-archive).
32. **`ADM_Audit`, `ADM_MailLog` and `ADM_MessageAuditLog` have a new index on `archiveTimestamp`**, as
    `ADM_Message` has, through which the archive job finds the rows to export (`archiveTimestamp` is null) and the
    ones to delete (before the retention) rather than by reading the table. They are named
    `IDX_ADM_Audit_archiveTimestamp`, `IDX_ADM_MailLog_archiveTimestamp` and
    `IDX_ADM_MessageAuditLog_archiveTimestamp` (`IDX_archiveTimestamp` on MySQL). A DDL update (`ddlSync`) makes them
    at startup. On a large `ADM_Audit` that takes a while, and audited saves wait until it is done (except on
    MySQL, which builds it while they go on), so you may rather make it before you upgrade (on PostgreSQL without
    holding saves: `create index concurrently IDX_ADM_Audit_archiveTimestamp on ADM_Audit (archiveTimestamp);`).
    Without `ddlSync`, make the first two by hand. `ADM_MessageAuditLog` is new (item 16), so only a database made
    by a pre-release of Skyve 12 lacks its index.
33. **A new table, `ADM_AgentToken`, and four nullable columns on `ADM_Audit`** (`actedBy`, `actionName`,
    `conversationId`, `taskRun`). With `ddlSync` on they are made at startup; on MySQL 5.7 adding the columns rebuilds
    `ADM_Audit`, which needs about twice its disk space for a while, and `ddlSync` adds each column with its own
    statement, so it rebuilds the table once for each: on a large `ADM_Audit`, run the single MySQL statement there
    before you start. Otherwise create them before you start, with the DDL in
    [The agent service](#the-agent-service): without the columns every audited save fails, not only an
    agent's, and without the table no token can be issued or used. A database made by a development build of
    Skyve 12 has `ADM_AgentToken.scope` as `varchar(4)`, too short for the new write scope: widen it to `varchar(5)`
    with the DDL in the same section. Its tokens keep the read scope.
34. **A customer override of `admin.Audit`'s views shows the new "Acted By" field only once you add it**, and a
    project that keeps its own copy of the schemas needs the new `customer.xsd` (`<agentRoles>`) and `module.xsd`
    (the `CR_DC` permission). See [The agent service](#the-agent-service).
35. **To switch agents on, take the `/mcp` servlet and its Spring Security chain, then add `<agentRoles>`.**
    Without `<agentRoles>` nothing changes, and without the servlet `/mcp` does not exist. Only a delete and an
    action whose agent policy is `human` wait for a person, and an action whose policy is `never` is refused to
    agents: every other view action, your application's own included, runs on the agent's `confirmed: true`, so give
    your own destructive or externally visible actions a policy (`getAgentPolicy()` on a Java action, `agentPolicy`
    on a metadata action) before your agent users reach them. See
    [Switching agents on](#switching-agents-on), [Tagging actions for agents](#tagging-actions-for-agents) and
    [The agent service](#the-agent-service).
36. **The conversation engine's values class moved**, from `org.skyve.impl.web.service.conversation.ConversationValues`
    to `org.skyve.impl.web.service.agent.AgentValues`, and writes every decimal in plain notation: a `Decimal10` zero
    is `0.0000000000` where it was `0E-10`, and a tiny value such as `1.000E-7` is now `0.0000001000`. Other decimals
    were already written at their type's scale (`20.00`). Only code of yours that used the class is affected. See
    [The agent service](#the-agent-service).
37. **Every `skyve.json` must add a `state.agentConversations` section**, or startup fails with "Property
    state.agentConversations does not exist in the JSON configuration.", whether or not the application uses agents.
    See [The agent conversations cache](#the-agent-conversations-cache-required) for the lines to add.
38. **The `/conversation` endpoint of development builds is gone**, with the `conversation.engine` setting and the
    `admin.ConversationEngine` role. A `web.xml` that still maps `ConversationServlet` fails to deploy, and a customer
    XML that names the role fails to load. See
    [The conversation engine's endpoint is gone](#the-conversation-engines-endpoint-is-gone).
39. **In a cluster, route `/mcp` by the `Authorization` header** when agents have write tokens: an agent's
    conversations are held on the node that opened them. See [Switching agents on](#switching-agents-on).
40. **A menu item (or role access) whose `<uxui>` list does not name `agent` is not an agent's.** Agents work in the
    new `agent` UX/UI, so an item that lists, say, only `desktop` and `external` is refused to them, though their users
    keep it; an item with no `<uxui>` list reaches every UX/UI, agents included. Add `<uxui name="agent"/>` to the
    items your users' agents should reach, and a project with its own copy of admin's `router.xml` takes the new
    `agent` entry. A `views/agent/` folder is now the agent's view, validated by `generateDomain`: rename one that
    means something else. See [The agent UX/UI](#the-agent-uxui).
41. **Expressions in templates stored as data call only the methods on the gate's list, and may not name classes, call
    static methods, use lambdas or assign.** A communication, the password reset email, an export column's expression or
    a tag's condition that does is refused when it is saved, and when it is sent or run. A `<@format expression="...">`
    in a report template stored in `admin.ReportTemplate` is refused when the report runs. Metadata, and the report
    template files in your project, are unchanged. Run the SQL in [Expressions in stored
    templates](#expressions-in-stored-templates) to find the rows to check before you upgrade.
42. **A project that keeps its own copy of `schemas/` must add `task.xsd`, and take the new `behaviour.xsd`.**
    Without `task.xsd` no metadata loads: startup fails with "Could not initialize one of the metadata JAXB
    contexts". A module folder called `tasks` is now the module's agent tasks, never a document's, so a document
    named `tasks` must be renamed. Java of yours that implements `ProvidedRepository`, `OnDemandRepository` or
    `MutableRepository` itself (not by extending Skyve's repositories) compiles unchanged: their task methods are
    default methods, so such a repository serves no tasks, and a task put into it fails with
    `UnsupportedOperationException`. Override them to hold tasks. See
    [Task files and behaviour forEach](#task-files-and-behaviour-foreach).
43. **Expressions in text stored as data, and in agent tasks, pass the expression gate** (every installation). Beyond
    item 41, a stored `{el:...}` or `{rtel:...}` that uses an operator on a decimal, a decimal literal, a division of
    whole numbers, a method off the gate's list, or an enumeration compared with a string that is not one of its
    constants is refused when it is saved, sent or run. The first startup of each Skyve release (each
    `UtilImpl.SKYVE_VERSION`) runs the expression scan job (on an instance with `environment.jobScheduler` on), which
    lists every such row. Its totals and first refusals are
    in the server log, at WARN when a row is refused; every refusal is in its job log in Admin, Jobs, which the
    JobMaintainer role reads. Fix the rows, then run the scan again with Scan Expressions on the Control Panel's Design
    tab (DevOps role). A project that keeps its own admin module or Control Panel view needs the `jExpressionScan` job,
    the `ScanExpressions` action under DevOps and its button for that. See [The scan job](#the-scan-job).
44. **Stored report templates call no Java method but bean getters** (every installation). A template stored in
    `admin.ReportTemplate` that calls another method fails when the report runs. Allow a method that only reads with
    `AllowedMethods.allow(Class, String)` in `Customisations.registerAllowedMethods()`. See
    [Java members in stored report templates](#java-members-in-stored-report-templates).
45. **`Decimal.compareTo`, `lessThan`, `greaterThan`, `lessThanOrEqual` and `greaterThanOrEqual` accept whole
    numbers, doubles and floats.** Java that passed one got an `IllegalArgumentException`, and now gets an answer.
    `equals` and `hashCode` do not change. See [Decimal comparisons](#decimal-comparisons).
46. **`generateDomain` and the startup metadata validation warn about metadata expressions that give a wrong
    answer.** They are warnings: the build and startup go on, and the expressions run as before. An expression that
    always fails, a `Decimal2('...')` constructor beside a function call, already failed the validation, which runs
    it; its error now carries the gate's message and fix. See
    [Warnings for metadata expressions](#warnings-for-metadata-expressions).
47. **An agent task's decimals are Skyve decimals, and its operators on them are refused.** A task file that
    computes with `+`, `*` or `lt` on a decimal does not validate: write `bean.amount.add(tax)`,
    `bean.amount.lessThan(0)`. See [Expressions in agent tasks](#expressions-in-agent-tasks).
48. **A new table, `ADM_Task`, a new role, `admin.AgentAdministrator`, and a startup check of stored agent tasks.**
    With `ddlSync` on the table is made at startup; otherwise create it before you start, with the DDL in
    [Stored tasks](#stored-tasks). Metadata that has `admin.Task` but a database without its table is a broken
    deployment, and fails loudly: the admin menu's "Agent Tasks" fails, and so does every agent's `searchTasks`,
    `describeTask` and `describeSystem`, until the table is made. There is no
    `ADM_StoredDefinition` table: `admin.StoredDefinition` is a mapped base. A project that keeps its own copy of the
    admin module (`admin.xml`) has no stored tasks until it takes the new documents, role, menu group and `qTasks`
    query: its agents see task files only, and the startup check logs each customer whose admin module does not list
    `Task` at WARN. An application
    with an `admin.AgentAdministrator` role, or a document named `StoredDefinition` or `Task` in admin, renames its
    own. A backup taken before the upgrade restores with `ADM_Task` empty. See [Stored tasks](#stored-tasks).

`skyve:assemble` does items 5 and 6 and most of 11, but it does not merge: it deletes and
replaces the Skyve files in your project, among them everything under `WEB-INF/pages` (your own
template families included), `desktop/`, `undertow-handlers.conf`, `web.xml`,
`faces-config.xml`, the i18n bundles under `resources/`, `schemas/` and the admin module. If you changed
any of them, keep them in version control, assemble, and then put your changes back on top of
Skyve's new files: for a template, Skyve's new tags below; for `undertow-handlers.conf`,
Skyve's gzip rule.

---

## Details

### CSRF token

Each HTTP session has one CSRF token: 128 random bits, kept in the session and never
rotated, so requests in flight together all carry a valid token. Signing in replaces it. A
missing or wrong token is refused and logged, and does not sign the user out. The design,
its scope and why Spring Security's own CSRF filter is not used are in
[Architecture: CSRF token](architecture-design.md#csrf-token).

**PrimeFaces.** `<s:csrfForm>` renders the token in a hidden `csrfToken` input, and the
templates' UX/UI form in `uxuicsrf`. Each render is masked afresh, so the value differs on
every page while the token stays the same. A view that has rendered the token must send it with
every postback; one that does not is sent to the expired page. For a plain `<h:form>` on a
page of your own, add:

```xml
<input type="hidden" name="csrfToken" value="#{bean.csrfToken}" />
```

where `bean` is the page's Skyve view bean (any `FacesView`, or any other bean that extends
`LocalisableView`).

**Templates.** The templates' `uxuicsrf` input and `<s:csrfForm>` no longer auto-update
after each AJAX request: any mask of the session's token stays valid. The templates' `uxuicsrf`
is now a plain `<input type="hidden">`. Copies of the old templates keep working and are masked
too; re-copying them only drops the old `h:inputHidden` binding and its auto-update.

**SmartClient.** Every response carries the token in its `X-CSRF-TOKEN` header. Send it
back as the `_csrf` parameter with every change, as a POST. Fetches and listings are not
checked. A refused change is answered with SmartClient's login-required marker, on which a
SmartClient page goes to the home page with the session's current token, as after a session
timeout. A page left open while the user signed in again in another tab recovers this way;
unsaved changes on it are lost. Other clients see a failed request.

### Java API

- Removed: `org.skyve.cache.CSRFTokenCacheConfig`, `UtilImpl.CSRF_TOKEN_CACHE`, and
  `StateUtil.checkToken`, `replaceToken`, `removeToken`, `clearTokens` and
  `evictExpiredSessionTokens`. The Control Panel no longer lists a "CSRF Tokens" cache.
- Added: `StateUtil.getSessionToken(HttpSession)`, `checkSessionToken(HttpSession, String)`
  (it accepts the token or a mask of it), `maskToken(String)`, `removeSessionToken(HttpSession)`
  and `isSameToken(String, String)`;
  `FacesUtil.getCsrfToken()`; `LocalisableView.getCsrfToken()`.
- Added for the cockpit: `EXT.getCockpit()`, which returns an `org.skyve.cockpit.Cockpit`
  (`notify(user)...send()`, `remind(user)...save()`, also injectable as `@Inject Cockpit`; what the
  panel reads and changes is Skyve's own, `org.skyve.impl.cockpit.InternalCockpit`, not for applications);
  `PushMessage.cockpit(String)`; `User.canUseCockpit()`, a default method answering `false`, so
  a `User` implementation of your own still compiles and its users get no cockpit until it says
  otherwise.
- Added: `ProvidedRepository.resetPublicUserName(String)` and
  `primePublicUserName(String, String)`, default methods that do nothing, so a repository of your
  own still compiles. A repository of yours that delegates to others should pass them on, as
  Skyve's delegating repositories do. See [The public user is cached](#the-public-user-is-cached).
- Changed: `ProvidedRepository.retrievePublicUserName(String)` throws when it cannot find out the
  public user, rather than answering `null` (Skyve's repository throws a `DomainException`), and
  so does `ProvidedRepositoryFactory.isPublicUser`.
- Changed: `EXT.push` throws an `IllegalArgumentException` for a message with a cockpit item
  that names no users, rather than broadcast it.
- Changed: `JSON.unmarshall` refuses JSON whose objects and arrays nest more than 128 deep as
  malformed, instead of overflowing the stack.
- Added: `OWASP.sanitiseMessage(String)`, which sanitises a message for the user as the markup
  the clients show, and `OWASP.messageText(String)`, a message's plain text. See
  [Error messages are markup](#error-messages-are-markup).
- Changed: `PushMessage.growl` and `PushMessage.message` keep the message sanitised, as
  `OWASP.sanitiseMessage` does, and so do the PrimeFaces and SmartClient web contexts'
  `growl` and `message`. A `WebContext` of your own does not.
- Added: `OWASP.sanitiseToText(Sanitisation, String)`, a sanitised value as plain text, for code
  that used `OWASP.sanitise` to get text. See [Sanitised values](#sanitised-values).
- Changed: `OWASP.sanitise` returns the sanitiser's HTML, and `OWASP.unescapeHtmlChars` decodes in
  one pass (`&amp;lt;` becomes `&lt;`, not `<`) and also decodes the sanitiser's references to
  characters outside the Basic Multilingual Plane (`&#x1f600;`). See [Sanitised values](#sanitised-values).
- Changed: `OWASP.sanitiseLog` also replaces the C1 controls (U+0080–U+009F, NEL among them), the
  line and paragraph separators U+2028 and U+2029, and the bidirectional controls U+202A–U+202E and
  U+2066–U+2069 with `_`, as it did the ASCII control characters, so a value logged cannot start a
  line or reorder one in a log viewer.
- Changed signatures (code that extends SmartClient's view processing): `ViewBindings.putBinding`,
  the `ViewBinding` constructor and `ViewBinding.merge` take a last `boolean markup` (the client shows
  the value as markup, not text), and the protected `ViewJSONManipulator.addNamedFormat` takes one
  too.
- Changed: `StateUtil.createToken()` returns a 32-digit hex `String`, not an `Integer`.
  `FacesView.setCsrfToken(String)` keeps nothing: the token is checked when the view is
  restored.
- Added: `DocumentConverter.restrictExport(DocumentFilter, Timestamp)`, a default method that adds
  nothing, which a converter overrides to keep rows out of the archive job's export until they are
  ready (the message converter keeps a message until it is 20 minutes old). It is called for each
  batch, before the rows are read, and may only add conditions. A converter of your own needs no
  change. Also `ArchiveRetriever.retrieveAll(ArchiveDocConfig, LuceneFilter, Sort, int)`, a sorted
  search; the existing overload is unchanged.
- Added: `Persistence.addAfterCommit(ThrowingRunnable)`, `EXT.runAsync(ThrowingRunnable)` and
  `EXT.callAsync(Callable)`, the functional interface `org.skyve.util.ThrowingRunnable` (a
  `Runnable` whose `run()` may throw), and the `MailService` default methods `sendMailAsync`,
  `sendBulkMailAsync`, `sendMailAfterCommit` and `sendBulkMailAfterCommit`. See
  [After-commit actions, async work and async mail](#after-commit-actions-async-work-and-async-mail).
- Added for messages: the interfaces `org.skyve.domain.app.admin.MessageThread`,
  `MessageThreadMember`, `Message`, `MessageDeletion` and `MessageAuditLog`, and their document
  names in `AppConstants`. The generated admin domain gains `modules.admin.domain.Message`, so a
  file of yours that imports both it and `org.skyve.domain.messages.Message` must name one in
  full. The messaging service is Skyve's own (`InternalCockpit.messages()`), not for
  applications: nothing is added to `Cockpit` for messages.
- Added for the inbox: `org.skyve.cockpit.InboxProvider`, `InboxItem`, `InboxLink` and
  `InboxPage`; `Cockpit.addInboxProvider(Customer, InboxProvider)`,
  `removeInboxProvider(Customer, String)`, `inboxChanged(User)`, `inboxChanged(Collection<String>)`
  and `canOpen(User, InboxLink)`. `Cockpit` has five more abstract methods, so an implementation of
  your own must add them. What the panel reads is Skyve's own (`InternalCockpit`), not for
  applications. See [The inbox](#the-inbox).
- Fixed: `FluentInverseOne.referenceName(String)` and `FluentInverseMany.referenceName(String)` set the
  inverse's reference name. They set its document name instead, so an inverse built with them named
  the reference as its document and had no reference, and so did one copied with `from(...)`. Code of
  yours that worked round it with `get().setReferenceName(...)` still works.

### Sanitised values

`OWASP.sanitise(policy, value)` returns what the OWASP sanitiser writes: the allowed markup, with
the text's `&`, `<`, `>`, quotes, `=`, `+`, `@` and backquote as character references. It used to
decode them, so text that was escaped in the value came back as live markup, and a quote could end
the attribute the value was written into. Now the result is safe to write as HTML content. The
`text` policy's result, which has no tags, is also safe in a quoted attribute value; the other
policies keep the quoted attributes of their own tags (`<a href="...">`), so to put one in an
attribute, decode it and encode it for the attribute. It is not encoded for a URL, JavaScript or
JSON: decode it and encode it for that context.

- **Who is affected:** code that uses the result as text. To store it, compare it, put it in a URL,
  JavaScript or JSON, or hand it to something that escapes it again, use
  `OWASP.sanitiseToText(policy, value)`, which sanitises and then decodes once
  (`OWASP.unescapeHtmlChars(OWASP.sanitise(policy, value))`). Its result is text: never write it
  out as HTML.
  Otherwise a value such as `Tom & Jerry` shows as `Tom &amp; Jerry`. Code that writes the result
  as HTML needs no change, and is now safe. A value that is only letters, digits, `-`, `_`, `.`
  or `/` (an id, a module or binding name) is the same either way.
- **What Skyve does with it:** a value the browser shows as markup gets the HTML (a list or data
  grid column with `escape="false"`, an unescaped label or blurb, a rich text or HTML widget, the
  HTML formatters, PrimeFaces output); a value shown as text gets the decoded text (an escaped
  column, which SmartClient and the Vue grid escape themselves, lookups and other form values,
  snapshot and tag names, report parameters, titles). `OWASP.sanitiseAndEscapeHtml` decodes once
  before it escapes, so each character shows once.
- `OWASP.unescapeHtmlChars` reads its input once: `&amp;lt;` becomes `&lt;`, not `<`. It also
  decodes the `&#x1f600;` form the sanitiser writes for an emoji and other characters outside the
  Basic Multilingual Plane, so `sanitiseToText(text, value)` gives the value's text back.
- A list flag comment is stored as the sanitiser's HTML (the basic policy), as the grid shows it as
  markup; an escaped tag in it stays text.
- A SmartClient blurb or label that is not escaped and has no `sanitise` attribute is now sanitised
  with the relaxed policy, as bindings were and as PrimeFaces already did, rather than shown raw.
- PrimeFaces links no longer HTML-sanitise the values substituted into their `href`, which is a
  URL: a value with `=`, `+` or `@` came out as a character reference. The values are not
  URL-encoded, so a link should substitute only ids.
- `WebUtil.getRefererHeader` no longer sanitises the referer. It returns the URL as sent when it
  is an http or https URL in the application (its context URL, host, port and scheme, no user
  information), and `null` otherwise, also when it is not a valid URI (an unencoded `|` or `{`, for
  example), so the page offers the home link. `expired.jsp` and `loggedOut.jsp` encode it for the
  link's `href`; a page of yours that writes it out must encode it too. `login.jsp` and
  `resetPassword.jsp` encode their hidden values for the attribute as well.

### The Vue list grid's tags

The Vue list grid is now an ES module (`listgrid.js`) that imports its chunks by relative
URL. Each template's `view.xhtml` loads it with plain tags, not `h:outputScript` and
`h:outputStylesheet`, in its `<c:if test="#{vue}">` block:

```xml
<c:if test="#{vue}">
	<script type="module" src="skyve/vue/listgrid.js?v=#{bean.webResourceFileVersion}"></script>
	<link type="text/css" rel="stylesheet" href="skyve/vue/listgrid.css?v=#{bean.webResourceFileVersion}" />
</c:if>
```

- The URLs are relative to the template's `<base href="#{bean.baseHref}" />`, so they work
  from any page path.
- **Do not load the entry as a Faces resource** (`h:outputScript library="skyve"`). A Faces
  resource URL (`jakarta.faces.resource/vue/listgrid.js.xhtml?ln=skyve`) breaks the entry's
  relative imports: each chunk would be asked for at `jakarta.faces.resource/vue/<chunk>.js`,
  which is not found.
- **Editorial's stylesheet order matters.** Editorial also loads its colour bridge for the
  grid, `editorial/assets/css/vue.css`, as a plain `<link>` after `listgrid.css`, using
  `#{resource['skyve:editorial/assets/css/vue.css']}`. Keep this order:
  - `main-min.css` (from `head-resources.xhtml`) before `listgrid.css`: editorial's
    `@layer main` overrides of PrimeVue's Lara theme (`@layer primevue`) win only in that
    order;
  - `vue.css` after `listgrid.css`. Faces moves an `h:outputStylesheet` above the view's
    plain tags, which is why the bridge is a plain `<link>`.

### Caching the Vue list grid, and bumping the version

The entry modules (`listgrid.js`, and `cockpit.js`
where the cockpit is on) keep fixed names and are loaded under
`?v=#{bean.webResourceFileVersion}`, as Skyve's other bundles are, and cached for a year. So are
their stylesheets, which are loaded under the same `?v=`. The hashed chunks the entries import, or
load when they are first needed (the cockpit's panel, when it is first opened), are cached for a
year too: a chunk's name changes whenever its content does. So **every release that changes
skyve-vue's output must bump `WEB_RESOURCE_FILE_VERSION`**. The build deletes the old chunks, and a
browser still holding an old entry asks for chunks that are gone, so the grid does not mount, and
the cockpit's panel shows "The cockpit could not be loaded. Try again, or reload the page." when it
is first opened (a reload may not help until the version is bumped). An application that rebuilds
skyve-vue itself and serves the result must bump the version too (it is
`UtilImpl.WEB_RESOURCE_FILE_VERSION`, so in its own build of Skyve).

### Gzip

Skyve compresses script, style, SVG, JSON and source map files, static or served as Faces
resources, with gzip, for browsers that ask for it. The rule is in
`WEB-INF/undertow-handlers.conf`, ahead of the two `samesite-cookie` rules:

```
path-suffix('.js', '.css', '.svg', '.json', '.map') or (path-prefix('/jakarta.faces.resource/') and path-suffix('.js.xhtml', '.css.xhtml', '.svg.xhtml', '.json.xhtml', '.map.xhtml')) -> { header(header=Vary, value=Accept-Encoding); compress }
```

- **Where it applies:** Undertow reads `undertow-handlers.conf`, so this works on WildFly with
  no server change. Other servlet containers ignore the file; there, compress at the
  container or the proxy.
- **What is compressed:** the first suffixes cover Skyve's and SmartClient's (`isomorphic130/`)
  static files and the Vue list grid's chunks. Under `jakarta.faces.resource/` a file's URL
  ends in `.xhtml`, so the same five types are named again with it; they cover PrimeFaces'
  script, style and SVG.
- **What is not:** pages, Faces partial responses, servlet responses such as `smartlist`,
  and the push stream `/sse/stream`. Pages and servlet responses hold session data, and they
  also carry the session's CSRF token: a page in its body, the SmartClient servlets in the
  `X-CSRF-TOKEN` header. Session data compressed in responses that carry a secret is the case
  the BREACH attack on compressed HTTPS needs, so they stay uncompressed. The push stream must
  not be buffered.
- **Images, fonts and downloads:** raster images, fonts and zip downloads match no rule,
  static or Faces resources. Raster images, WOFF2 fonts and zips are already compressed; the
  other font formats (TTF, OTF, EOT) are not, but browsers fetch them only when they cannot
  use WOFF2.
- **Caching:** each matching response says `Vary: Accept-Encoding`, so a shared cache keeps
  the compressed and uncompressed copies apart. Skyve's other caching headers are unchanged.
- **Sizes:** for example SmartClient's `ISC_Core.js` goes from 1.6 MB to 415 KB, and
  PrimeFaces' `components.js` from 501 KB to 104 KB.
- **Turning it off:** put `#` at the start of the rule's line. Responses are then sent
  uncompressed, with no other change.
- **Behind a proxy:** a proxy that compresses too should pass through a response that already
  has a `Content-Encoding`, as nginx and Apache do by default. If yours compresses everything
  itself, you can turn Skyve's gzip off.

### The cockpit

The cockpit is a panel of the things that come to a user. In Skyve 12 it has the Activity tab:
notifications, which application code sends, and reminders, which users set in the panel and
code can set too. It is on SmartClient's desktop and on pages that use the editorial template;
ecuador, diamond and ultima do not show it. The super user and the customer's public user never
get it.

```java
EXT.getCockpit().notify(user).title("Timesheet approved").text("Week ending 22 November").link(timesheet).send();
EXT.getCockpit().remind(user).at(due).text("Chase the invoice").about(invoice).save();
```

`send()` and `save()` write and commit in a transaction of their own and then push to the user,
so a notification is not undone if the caller's transaction later rolls back. Each call takes
database connections of its own, so do not call them in a long loop. For a user who cannot use the cockpit
they do nothing. A reminder must be due in the future: `save()` throws a `ValidationException` for one
that is not, so send something due now as a notification. A user's unfired reminders and the reminder
notifications they got in the last 24 hours may come to at most 200; `save()` throws a
`ValidationException` beyond that. A reminder that has fired cannot be updated.

**Tables.** `admin.Notification` and `admin.Reminder` are new documents in the admin module, with
the tables `ADM_Notification` and `ADM_Reminder`. Generate the domain after assembling. With
`ddlSync` on, the tables are made at startup; otherwise create them (and their indexes) before you
start. No role has privileges on them: users reach them only through the panel.

**Settings.** `skyve.json` can have a `cockpit` block (it is in Skyve's sample, commented out):
`notificationRetentionDays` (default 30), how long a read notification, and a reminder after it
fired, is kept; and `unreadNotificationRetentionDays` (default 365), how long an unread
notification is kept. The second must be at least the first, or startup fails.

**Tests.** `EXT.getCockpit()` throws until a cockpit is installed. Skyve's H2 test base
(`InternalBaseH2Test`, which `skyve:assemble` copies) installs the default one; a test base of your
own that does not build on it must call `CockpitStaticSingleton.setDefault()` before code under test
sends a notification or a reminder. A replacement installed with `CockpitStaticSingleton.set(...)`
must be an `org.skyve.impl.cockpit.InternalCockpit`.

#### Switching it on

1. Take the cockpit's files (`skyve:assemble` replaces all but your security configuration):
   - `web.xml`: the `CockpitServlet` mapped to `/cockpit/*`. `<cockpitRoles>` is the only switch:
     commenting the servlet out does not turn the cockpit off, as its button and panel stay and
     their calls get 404s.
   - Your project's `SpringSecurityConfig`: these two lines with the other servlets, before the
     rule that permits every `GET`:

     ```java
     .requestMatchers(HttpMethod.GET, "/cockpit/**").authenticated()
     .requestMatchers(HttpMethod.POST, "/cockpit/**").authenticated()
     ```
   - `desktop/home.xhtml`, for SmartClient. With an older copy SmartClient shows no cockpit.
   - The editorial template's `template.xhtml` and `head-resources.xhtml`, together. An older
     copy shows no cockpit.
   - The i18n bundles (`resources/i18n*.properties`): the panel's `cockpit.*` keys
     (`cockpit.error.load` is what the panel says when it could not be loaded; without the key it
     says the key itself) and the `admin.notification.*` and `admin.reminder.*` keys.
   - `customer.xsd`, if your project keeps a copy of the schemas: `<cockpitRoles>` is new and
     optional, so existing customer files stay valid.
2. List the roles whose users get the cockpit in the customer XML, after `<switchModeRoles>`:

   ```xml
   <cockpitRoles>
   	<role module="admin" name="BasicUser" />
   </cockpitRoles>
   ```
3. Restart. Reminders fire from a job that runs every minute, on the server whose `jobScheduler`
   is on. It works out at startup which customers have cockpit roles, so every customer that gets its
   first cockpit roles needs a restart before its reminders fire. A customer that loses all its roles
   is still worked until the restart: its notifications are purged, and its due reminders are marked
   fired without a notification, as its users can no longer use the cockpit.

**The panel loads when it is first opened.** A page carries only the nine texts that are needed
before the panel has loaded: the button's, the panel's title and Close, and the loading and failure
messages. The panel's code and all its texts (`GET /cockpit/strings?v=<hash>`, in the user's
language) are fetched the first time the user opens it. The browser keeps the texts for a year at
that URL, and the hash is of the texts, so a change to a text, one of your own bundles included,
reaches users without a bump of `WEB_RESOURCE_FILE_VERSION`. The call is a `GET` under `/cockpit/**`,
so your `SpringSecurityConfig` needs nothing more than the two lines above. A script of your own that
reads texts from `HarnessView.getCockpitMount()` finds only the nine.

#### Changes to the cockpit with messages

- **Message notifications are counted once, in Messages.** A direct message, or a mention or a
  "notify me of every message" message in a channel, is a notification in the Activity tab and a
  rise in the conversation's unread count. `GET /cockpit/counts` counts it in `messages` only:
  `activity` leaves out the kinds `message` and `mention`, and Activity's "Mark all read" leaves
  them unread. They still show in the Activity list, and clicking one opens the conversation.
- **A cockpit call left rollback-only answers 500.** When something on the way caught a failure and
  left the transaction rollback-only, a call answered 200 for a commit that never happened. It now
  answers 500 and pushes nothing.

### Messages

The cockpit's Messages tab comes with the cockpit: a customer with `<cockpitRoles>` has it, and
nothing else turns it on. People talk in three kinds of conversation:

- **Direct messages**, between two people. Each message notifies the other.
- **Channels**, private: anyone who can use the cockpit creates one and owns it, adds and removes
  members (at most 500) and can hand it to another member; a member can leave, and the owner only
  after handing it on. A channel message notifies the people it mentions and the members who chose
  "Notify me of every message".
- **Discussions about a record**, started from "This record" with an edit view open, readable by
  anyone who can read the record. One is kept when its record is deleted, and its members (but no
  longer other readers) can still read it.

A message is plain text with a little markdown (emphasis, code, lists and `http`, `https` and
record links), at most 8,000 characters, shown as typed: the panel never reads it as HTML. `@` in
the composer offers the people who may be mentioned there, from the user directory: people of the
same customer and data group who are active, can use the cockpit and are not the public user. Its
author can edit a message for 15 minutes, and delete it at any time; deleted after those 15
minutes, it is hidden as "Message deleted" and kept for auditors. Messages are kept forever. A
muted conversation notifies nobody and is left out of the badge.

A message, its unread counts and its notifications are written in one transaction, and pushed to
the people concerned after it commits, so their badges and open conversations update without a
reload. Push is on one server: on several servers, a person signed in to another one sees a new
message at their next page or fetch.

**Tables.** `admin.MessageThread`, `admin.MessageThreadMember`, `admin.Message`,
`admin.MessageDeletion` and `admin.MessageAuditLog` are new documents in the admin module (and the
embedded `admin.CockpitPreferences`, a column of `ADM_SecurityUser`). Generate the domain after
assembling. No role has privileges on the first four: users reach them only through the panel.
`admin.Notification` gains `linkMessageId` and `digestedTime`. `skyve:assemble` takes the bundles'
new keys: `admin.message*`, `admin.cockpitPreferences.*`, `admin.notification.linkMessageId.*`,
`admin.notification.digestedTime.*`, `admin.user.association.cockpit.*`, `cockpit.messages.*`,
`cockpit.digest.*` and the servlet's new `cockpit.server.*` texts.

**H2 index names.** H2 keeps index names per schema, so Skyve now names an H2 index after its table
and column (`IDX_ADM_Message_createdTime`), as it does for PostgreSQL and SQL Server; before, it used
the column alone (`IDX_createdTime`), and a second table indexing a column of the same name lost its
index. Unique keys are named the same way, `UK_<table>_<column>` in place of `UK_<column>` (a composed
association's, for example). Generate the domain with the `H2` or `H2_NO_INDEXES` dialect and an
existing H2 database gets every index and unique key under its new name at its next DDL update
(`ddlSync`). The old `IDX_<column>` indexes stay beside the new ones; drop them by hand if you want the
space back. Other databases are unchanged.

#### Overriding admin.User

`admin.User` gains an embedded association to `admin.CockpitPreferences`, which holds a user's
choice of the email digest in the column `ADM_SecurityUser.cockpit_digest` (null means on). A
customer of yours that overrides `admin.User` must add it to its override:

```xml
<association name="cockpit" type="embedded" embeddedColumnsPrefix="cockpit">
	<displayName>admin.user.association.cockpit.displayName</displayName>
	<description>admin.user.association.cockpit.description</description>
	<documentName>CockpitPreferences</documentName>
</association>
```

Without it the column may not be made for that customer, and that customer gets no email digest at
all: the digest's query names the association, so each digest run for the customer fails and logs an
error. Turning the digest off fails for its users, and `GET /cockpit/preferences`, which reads the
column, answers 500 when the column was not made, so the Messages tab shows an error each time it
opens. Add the association and generate the domain. The cockpit reads and writes the column by SQL, never by saving the user; the write bumps
the user's `bizVersion`, so an administrator who has the user open when they change it gets an
optimistic lock failure on Save rather than writing the old choice back.

#### The email digest

A person who has unread messages that notified them, and has no push stream open on the server that
sends the digest, gets an email digest: the conversations, most recently active first, each with
how many of its messages notified the person and are still unread, their newest three such messages,
cut at 300 characters, and a link
that opens the conversation after sign-in (`?t=<conversation id>`, or the record's edit view with
its discussion). Every value a user typed is encoded, so it shows as typed. The email is HTML only,
in the person's language, and its footer says how to turn it off: the "Email me a digest of unread
messages" switch at the foot of the panel's conversation list. It goes through the mail service,
which logs it in `MailLog`.

It runs from the cockpit's reminder job (every minute, on the server whose `jobScheduler` is on),
for each customer with cockpit roles, at most every `digestIntervalMinutes`, and tries at most 100
emails per customer a run; the rest wait for the next run. Nobody is mailed who is online, has read
the messages in the app, has turned the digest off, has no email address, is inactive, no longer
holds a cockpit role, or is the customer's public user. "Online" means a push stream open on the
server whose job sends the digest: with several servers, a person signed in only to another one is
mailed. A conversation the person has muted, or can no longer reach (they left it, or can no longer
read its record), is never in a digest, not even for messages from before the mute; its
notifications are marked as digested without being mailed, so they are not looked at again. A
notification is in one digest only, marked once the email is sent; a failed send leaves it for the
next run.

**Settings**, in the `cockpit` block of `skyve.json` (in Skyve's sample, commented out):

- `digestIntervalMinutes` (default 15, at least 1): the minutes between two runs of a customer's
  digest;
- `digestDelayMinutes` (default 30, at least 15, the minutes a message can be edited): how long a
  notification stays unread before a digest includes it, so a digest never shows a message that can
  still be edited or deleted;
- `digestIncludesText` (default true): `false` leaves the messages' text and authors out, and the
  digest lists only the conversations and their counts.

A value out of range fails startup, naming the setting.

**The digest in the mail log.** With `smtp.logBodyExcerpt` off (the default), `MailLog` keeps
`[REDACTED]` for a body. With it on, it keeps up to 500 characters of the body as plain text, which
for a digest is its summary and the start of its first conversation: the author, time and text of
its newest messages. Administrators who can read the mail log, and the mail log's archive, then
hold those characters, so "administrators read no message" no longer holds for them. Leave it off,
or set `digestIncludesText` to `false`, where that matters.

#### Auditing messages

`admin.MessageAuditor` is a new role, given to no role or group: a customer grants it on purpose
(a security administrator can, through a group, as for any role). An auditor's menu has Messages:

- **Message Audit**: search the customer's messages, across data groups and over the database and
  the archive, by author, member, conversation, date range and text, and open any conversation.
  A message shows exactly as it was typed: text that looks like markup shows as text, never as
  markup. Deleted messages show their text, marked deleted, with who deleted them and when. A search shows
  at most 1,000 messages, with a notice when there may be more. Nothing can be posted, changed or
  deleted from it.
- **Message Audit Log**: every read an auditor makes, written before any message is returned (a
  read that cannot be logged does not happen). Each page of results is a read of its own, so
  scrolling a long result writes a row per page. The log cannot be changed or deleted through the
  UI.

**Administrators.** A `SecurityAdministrator` without `MessageAuditor` gets **Channels**, the
customer's channels with their owner, members and when each was made, and the **Message Audit
Log**, which shows each search's criteria exactly as searched for. Both of these are by design:

- A `SecurityAdministrator` can grant `MessageAuditor`, through a group, as for any role, so
  whoever manages security decides who audits. Grant it to few people, and review the groups that
  hold it.
- Administrators read the audit log, including the text an auditor searched for, which can quote
  words of a message, so that the people who grant the role can see how it is used.

No admin view shows an administrator a message. Two routes still reach message text outside the
audit view:

- **The mail log**, with `smtp.logBodyExcerpt` on (see [The email digest](#the-email-digest)).
- **Backups.** DevOps and `AuditManager` hold `DataMaintenance`, and so can take a backup, which
  holds every message, with its author and record names: message text, author names and record
  bizKeys are `personal` data, which a backup redacts only when its data sensitivity asks for it.
  Choose a data sensitivity that redacts `personal` data where that matters, and keep backups as you
  keep the database.

#### Archiving messages

Messages stay in the database unless the archive is configured for them; every read works either
way. To archive them, add `admin.Message` to `archive.documents` in `skyve.json` (Skyve's sample has
it, commented out):

```json
{"module": "admin", "document": "Message", "directory": "message-archive", "retainDeletedDocumentsDays": 30}
```

The archive job exports a message once it is 20 minutes old, after its edit window, and a
conversation then reads across the database and the archive, in order. A row stays in the database for
`retainDeletedDocumentsDays` after its export; 30 keeps most reading out of the archive, as a full page
of messages inside that time is read from the database alone. The cost is rows in `ADM_Message`: with
200 people posting 100 messages a day, 30 days hold about 600,000 (about 600 MB, at about 1 KB a
message), where 7 days would hold about 140,000. The archive of the same 200 people grows by about
7 GB a year.

**Back up the archive yourself.** Skyve's backup (Data Maintenance's backup and its job) holds the
tables and, when asked, the content files, but not the archive (`<content.directory>/archive/`, its
files and their index). A message is deleted from the database `retainDeletedDocumentsDays` after its
export, so from then on the archive holds the only copy of it: without a backup of that directory, a
lost disk loses every message older than that. Back the directory up with the rest of the content
directory.

The job finds the messages to export (`archiveTimestamp` is null) and the ones to delete (`archiveTimestamp`
before the retention) through an index on `ADM_Message.archiveTimestamp`, so neither reads the whole table.
It is named `IDX_ADM_Message_archiveTimestamp` (`IDX_archiveTimestamp` on MySQL). A DDL update (`ddlSync`)
makes it in a database whose `ADM_Message` was made before it; without one, make it by hand under the name
Skyve uses, so that a later DDL update does not add a second one. On H2, PostgreSQL and SQL Server, which keep
index names per schema:

```sql
create index IDX_ADM_Message_archiveTimestamp on ADM_Message (archiveTimestamp);
```

On MySQL, which keeps them per table:

```sql
create index IDX_archiveTimestamp on ADM_Message (archiveTimestamp);
```

A page that the database fills with messages younger than `retainDeletedDocumentsDays` less one day
is not looked for in the archive. So after you restore the database from an earlier backup, or raise
`retainDeletedDocumentsDays`, a message inside that time that the archive holds and the database no
longer does is missing from a full page until it is older than that, and so is one that a second
`archive.documents` entry for `admin.Message` with a shorter retention has deleted. The message audit
always reads both.

#### The archive and customers

Skyve does not start with an archive configured on a multi-tenant installation (no `customer` in
`skyve.json`), as before, so there is nothing to do for this. An installation with a `customer` in
`skyve.json` exports and reads as it did, and its archive indexes need no rebuild.

A `DocumentConverter` of yours needs no change: the index job adds the customer to each row itself.

#### Recovering a corrupt archive

This fixes a security fault in every earlier version. A DevOps user could create a Corrupt Archive Error
(`admin.CorruptArchiveError`), and the archive job's recovery then renamed the file that the error named, cleared
the archive marks of the rows archived under that name and deleted its index entries. The name was not checked, so
one such as `../../x` or an absolute path had any file that the server could write renamed.

Recovery now acts only on a plain file name ending in `.archive` that the archive directory of the error's document
lists exactly, which must be a document in `archive.documents`, as before. For any other name, one with a directory,
of another kind of file, or differing in case or Unicode form from the file's (which Windows and macOS would find),
the error is marked failed, and no file, row or index entry is touched. The job's log says why. The recovery job's
log now shows any control characters, line separators and bidirectional controls in what it logs, such as an error's
file name, module and document, as `_`. The errors that the archive job records itself always have such a name.

DevOps now reads and deletes Corrupt Archive Errors, and no longer creates or changes them in their views (`_R_DC`),
so a failed error can no longer be set back to unresolved by hand. DevOps can still put rows into
`ADM_CorruptArchiveError`, as into any admin table, through Import/Export and Data Maintenance's import and restore,
which do not check document privileges; the checks above apply to those rows too. A role of yours that grants create
or update on `admin.CorruptArchiveError` gives its users what DevOps had: name the file exactly as the archive
directory lists it.

A symbolic link in the archive directory is renamed itself, and the file that it points to is left as it is.

When `archive.documents` has more than one entry for the error's document, each with a directory of its own, recovery
acts on the file in whichever of their directories lists it, where it used to look in the first entry's only. A name
that more than one of their directories lists fails the error, as it does not say which file is corrupt.

### The inbox

The cockpit's Inbox tab holds the things that wait for a user to act on, such as flow activities or
timesheets to approve. Skyve does not know what those are: application code tells it, through an
`InboxProvider`. The tab shows each provider's items in a group under its name, and the badge
counts them. An item is actioned in the view it links to, as any other record or list; the panel
has no buttons of its own for it. A customer with the cockpit and no provider sees "Nothing is
waiting for you." in the tab.

```java
public class TimesheetsToApprove implements InboxProvider {
	@Override
	public String name() {
		return "Timesheets to approve"; // or an i18n key
	}

	@Override
	public long count(User user) {
		DocumentQuery q = waiting(user);
		q.addAggregateProjection(AggregateFunction.Count, Bean.DOCUMENT_ID, "count");
		Number result = q.scalarResult(Number.class);
		return (result == null) ? 0 : result.longValue();
	}

	@Override
	public List<InboxItem> items(User user, InboxPage page) {
		DocumentQuery q = waiting(user);
		q.addBoundOrdering(Timesheet.weekEndingPropertyName);
		q.addBoundOrdering(Bean.DOCUMENT_ID); // a stable order, so that pages neither repeat nor skip
		q.setFirstResult(page.offset()).setMaxResults(page.limit());
		List<InboxItem> result = new ArrayList<>();
		for (Timesheet timesheet : q.<Timesheet>beanResults()) {
			result.add(new InboxItem(timesheet.getBizId(),
										"Timesheet for " + timesheet.getEmployeeName(),
										"Week ending " + timesheet.getWeekEnding(),
										null,
										InboxLink.edit(Timesheet.MODULE_NAME, Timesheet.DOCUMENT_NAME, timesheet.getBizId())));
		}
		return result;
	}

	private static DocumentQuery waiting(User user) {
		DocumentQuery q = CORE.getPersistence().newDocumentQuery(Timesheet.MODULE_NAME, Timesheet.DOCUMENT_NAME);
		q.getFilter().addEquals(Timesheet.approverIdPropertyName, user.getId());
		q.getFilter().addNull(Timesheet.approvedPropertyName);
		return q;
	}
}
```

**Registering.** Register a provider from an `Observer`, declared in the customer XML after
`<interceptors>`:

```xml
<observers>
	<observer className="modules.timesheets.TimesheetsObserver" />
</observers>
```

```java
@Override
public void startup(Customer customer) {
	EXT.getCockpit().addInboxProvider(customer, new TimesheetsToApprove());
}

@Override
public void shutdown(Customer customer) {
	EXT.getCockpit().removeInboxProvider(customer, "Timesheets to approve");
}
```

`startup` runs once for each customer that declares the observer, before metadata validation and
with no persistence, so registering touches no database. Register for each customer: a provider is
never shown to another customer's users. Groups are shown in the order their providers were
registered. A provider registered again under the same `name()` replaces the earlier one and keeps
its place. A blank name throws an `IllegalArgumentException`, which stops the application starting.
`Observer` has nine methods and no adapter, so an observer of your own leaves the other seven empty.

**The rules a provider follows** (the `InboxProvider` Javadoc has them in full):

- **It runs as the signed-in user**, on a request thread, in that request's persistence and
  transaction, with the user's own permissions: a document query sees what the user's roles let them
  see, as a list does. The cockpit elevates nothing.
- **It is thread-safe**: many requests call it at once. It keeps no `User` or persistence object
  after a call.
- **It is quick**: an indexed query and no remote call. There is no timeout, so a slow provider
  holds a request thread until it returns; a call over 2 seconds is logged as a warning.
- **It does not write**, as the cockpit's `GET` calls reach it, and **it does not catch a
  persistence exception and carry on**: let it propagate.
- **`count(user)` is never negative** (a negative count is a failure); a count above 1,000,000
  counts as 1,000,000. **`items(user, page)`** returns at most `page.limit()` items from
  `page.offset()`, in the order the user should see them.
- **An item is plain text and one link.** The panel never reads a title or subtitle as markup, so
  `<b>` shows as typed. A title is cut to 200 characters and a subtitle to 300; an item with a blank
  id or title, or an id longer than 36 characters (a bizId's length), is dropped and logged. The link is `InboxLink.edit(module, document, bizId)`, a
  record's edit view, `InboxLink.list(module, document)`, a document's list, or
  `InboxLink.query(module, query)`, a query's list. A record opens by the module that owns
  its document, unless only an access declared for the module the link names opens it, or opens it in
  the UX/UI in use. A document's list opens by the document's default
  query when the module declares one, as a menu item of the document does (see
  `InboxLink`). SmartClient opens the default query in place when the desktop has its list, and
  otherwise loads the page. The
  cockpit checks it against the customer's metadata and builds the URL itself; a link that does not check out is not sent, the item is shown
  without one, and a warning names the provider and the item.
- **It leaves out what the user can open in no UX/UI.** The user's roles decide whose work an item
  is, and the UX/UI in use never does. `EXT.getCockpit().canOpen(user, link)` says whether the link
  is valid and the user can open its target in some UX/UI. Ask it once for each distinct target (a
  document or a query), never for each row, and put the answer in the SQL of both `count` and
  `items`, or the badge and the list disagree. It checks the user's accesses and the permission on
  the target's document, and never the record: rows and data scope are the query's job.

**Where the user can open a link.** The cockpit checks every link it sends to a record or a list,
those of notifications, reminders and messages as well as inbox items, by the same accesses and
document permission that the target's page checks, and reads no record to do so. A link that the
UX/UI in use opens is a link. One that only another UX/UI opens is still a link, with the note "May
not be available in this view". One that no UX/UI opens is plain text with "You don't have access to
this"; for an inbox item that is the provider's fault, and a warning names the provider and the item.

**When a provider fails.** A provider that throws (or whose class fails to load) shows "This list
could not be loaded." in its group, with Try again, and the other groups carry on; the error is
logged with the provider's name and never shown to the user. The cockpit then begins its
transaction again, so the request goes on. When the failure came from the database (its cause chain
holds a `SQLException`, a `PersistenceException` or a Hibernate `JDBCException`), it rolls the
transaction back first, as PostgreSQL aborts a transaction after a query timeout; what the request
wrote before the call is then lost. A provider that catches a persistence exception and returns
leaves the transaction rollback-only: the cockpit logs that with the provider's name and begins
again, losing the same.

**The count.** The badge's inbox count is cached for each user for 60 seconds, on each server,
or until `inboxChanged`. Opening the Inbox tab always asks every provider and replaces the cached
count.

**When to call `inboxChanged`.** When a user's items change, call
`EXT.getCockpit().inboxChanged(user)`, or `inboxChanged(userIds)` for up to 1,000 users, from an
action, a Bizlet, a job or anywhere else. It checks the ids and forgets their cached counts on this
server at once. Inside a transaction it pushes `inbox` to them once the transaction commits
(through `Persistence.addAfterCommit`, see
[After-commit actions](#after-commit-actions-async-work-and-async-mail)), so their panels fetch
after the change is visible and the badge is right once the change commits; a rollback pushes
nothing. Outside a transaction it pushes at once. Call it in the transaction that makes the
change: a call after your own commit waits for your next commit. A count that was being computed
when the change committed is not cached. Like all push, it reaches only this server's streams, and
another server's cached count expires within 60 seconds.

**An example.** The kitchen sink's `modules.kitchensink.KitchenSinkInbox`, registered for the
`demo` customer by `KitchenSinkInboxObserver`, holds its items in memory; the Kitchen Sink's Fill
My Inbox, Clear My Inbox and Break My Inbox actions change them for the signed-in user.

**What changed for users.** The badge counts the items waiting as well as unread notifications and
messages. Its accessible label and tooltip now say "Cockpit needs your attention: {0}", where they
said "Cockpit, {0} unread"; the wording reads right for any count without plural forms. A test
script of yours that checks the old label needs the new one. The Inbox tab no longer says it is
coming in a later release.

**A custom SmartClient host.** An Inbox item that links to a list fires a new event, the list
sibling of `skyve-cockpit-open-record`. The panel dispatches `skyve-cockpit-open-list` on `window`
as a cancellable `CustomEvent` with `detail {module, document, query, defaultQuery}`: `document`
for a document's list, `query` for a query's list, the other `null`; `defaultQuery`, for a
document's list, is the name of the document's default query in the module, and otherwise `null`.
A sheet closes first. A host that shows lists in
place cancels it with `preventDefault()` and opens the list itself; when no listener cancels it, the
page goes to the list's router URL (`?a=l&m=<module>&q=<query or document>`). Skyve's desktop
(`harness.js`) cancels it when it can place the list: the data source of the query's name or of the
document's default query, when the desktop has it. A host of your own that has no listener keeps working, by a page
load.

**What does not change.** No table, no setting and no `web.xml` change. A customer with no
provider is unchanged on the server. `skyve:assemble` takes the bundles' new keys
(`cockpit.inbox.*`, `cockpit.link.*`, `cockpit.tab.attention` and
`cockpit.server.noSuchInbox`) and the changed
`cockpit.button.unread`. Skyve's vue output and the desktop `skyve-min.js` (for the open-list event
above) change, so browsers fetch the new files once `WEB_RESOURCE_FILE_VERSION` is bumped (see
[Caching the Vue list grid](#caching-the-vue-list-grid-and-bumping-the-version)). The PrimeFaces
`skyve-min.js` does not change.

### Push streams over the cap

A user can have `push.maxReceiversPerUser` push streams open (5 by default in `skyve.json`).
Before, a stream over the cap silently stopped receiving pushes. Now the oldest stream is closed,
and its tab connects again after 10 to 30 seconds (see
[Push streams that end](#push-streams-that-end)), which closes the next oldest. So a user with a
sixth tab open has the tabs take turns: each is without pushes for that long in each round. Raise
the cap if your users keep more tabs open. The last event of a closed stream is an empty array,
`[]`: an `onPushMessage` handler of your own must ignore it.

The tabs take turns only while the user is active. Once nobody has used any of the application's pages
in the browser for 5 minutes, the tab whose stream was closed waits until the user is back (see
[An idle page](#an-idle-page)): with the default cap, one tab of six is then without pushes, and the
session times out as it would with five. Where one account is used on more screens than the cap, as on wallboards, raise the
cap: after 5 minutes without input the screens over it get no pushes until someone uses them.

### Push streams that end

**Reopening.** A browser reopens a push stream that is dropped, but gives up for good on one that is
answered with an error, so a page that met a proxy's 502 or 503 had no pushes until it was reloaded.
Now, while the user is active (see [An idle page](#an-idle-page)):

| The stream's request is answered with | The page |
|---|---|
| 502, 503, 504 or 404, or nothing | asks the server whether it may open the stream, after 5 to 15 seconds and then at growing waits of up to 3 minutes, and opens it when it may |
| A redirect to sign in (signed out, session expired or lost in a restart), or a session with no Skyve user | asks once, and leaves it closed |
| Nothing to stream, because `push.maxReceiversTotal` is reached | asks four times, and then leaves it closed |

A page whose stream is left closed, for whatever reason, asks once each time the user comes back to
it (the page becomes visible, or its window is focused after another was), and opens it when it may.
Its questions for returns are at least 10 seconds apart: a return sooner than that is asked for when the 10 seconds are
over, and one while a question is out when that leaves the stream closed; in both cases only if the page is still
visible. So a page
gets its pushes back, without being reloaded, when its user has signed in again in another tab,
or has used another page since Remember me or container SSO signed them in again. As any request
does, a question signs in a user whose Remember me cookie is still valid, but it does not give such a
session its Skyve user.

The page asks with `OPTIONS /sse/stream`, which Skyve answers 200 or 403. If your project's
`SpringSecurityConfig` differs from Skyve's, `/sse/**` must let a signed-in user's `OPTIONS`
through; if it does not, streams that end for good stay closed, as before. A proxy or firewall in
front of Skyve must pass `OPTIONS` to `/sse/*` too; if it refuses it, they stay closed all the same.

The stream is closed when the page is left (`pagehide`), not when leaving is first asked for
(`beforeunload`). Before, following a `mailto:` link, downloading a file by setting `location`, or
answering a leave prompt with Stay ended the page's pushes until it was reloaded. Now the page keeps
its stream, and opens it again 30 to 90 seconds later if it is still there, as Firefox and Safari
themselves end the stream when a download starts. A push sent to the page in between is then lost,
as it is whenever a stream is down; the cockpit fetches what it missed when the stream opens.

**Pages with `sse:connect`.** The composite now calls `SKYVE.connectPush(onMessage, onOpen)`, which
is in both renderers' `skyve-min.js`. Its attributes are unchanged. A page of your own that uses
`sse:connect` must load the current `skyve-min.js` (either one) before the window's load event; one
that does not gets no pushes. Browsers fetch it once `WEB_RESOURCE_FILE_VERSION` is bumped (see
[Caching the Vue list grid](#caching-the-vue-list-grid-and-bumping-the-version)).

**Clients of your own that read the stream.**

- The first event of a stream is an empty push, `[]`, as the last event of a closed one is: ignore
  it. Do not read the first item of a push without checking that there is one.
- A cockpit item (`"type": "c"`) also has `spread`: the milliseconds within which, at a time picked
  at random, the client should fetch the cockpit's counts. It is 10 milliseconds for each user the
  push names, at most 10,000; a push that names none has none, and a client should then use a window
  of its own.
- The reconnection delay (`retry`) is sent with the first event, and is picked at random for each
  stream, from half to one and a half times `push.keepAliveTimeInSeconds` (10 to 30 seconds by
  default), so that the streams a restart ends do not all come back at once. It was the keep-alive
  time itself, sent with the first push.

#### An idle page

No stream is reopened and nothing asked for while the user is idle: when nobody has opened, pressed a
key, a pointer or the wheel in, or come back to any of the application's pages in the browser for 5
minutes (4½ to 5 minutes after the last input, as the time is written down at most every 30 seconds). Each
request, a stream's or a question's, restarts the session's timeout, so a page that reopened its stream
by itself for ever would keep its user signed in for ever. So a stream that ends while the user is idle,
however it ends, is closed and left so. The page asks for it at once when the user next uses it or comes
back to it, and after 5 to 15 seconds when they use another of the application's pages. A page that nobody
uses therefore misses pushes after a dropped connection or a restart until someone uses it, and the
cockpit then fetches what it missed. When the user last did something is kept in the browser's
`localStorage`, under `skyve.push.used` followed by the stream's path (`/skyve/sse/stream`), so that
each application on a host has its own.

### Push streams and sessions

A push stream (`/sse/stream`) ends with the HTTP session it was opened in, and the user's streams in
their other sessions go on. Sign-out, expiry and any other invalidation end it at once. When the
session is only unregistered, as by signing out everywhere or on the other devices, it ends within the
keep-alive interval (`push.keepAliveTimeInSeconds`), and nothing pushed meanwhile is sent. A push that is
being written as the session ends is the last one, and pushes still queued are dropped.

The page asks for the stream again, is refused, and stops asking until the user comes back to it. If the
user has been idle for 5 minutes by then, as when the session times out, the page asks nothing until they
use it, come back to it or use another of the application's pages (see [An idle page](#an-idle-page)). It is
refused then, unless they have signed in again meanwhile, when it opens the stream.

- **After a session expires, a page of a user who is still signed in by Remember me or container SSO gets
  no pushes until another request of theirs has signed them in and they come back to the page or use
  another of the application's pages, or it is reloaded.** A stream does not sign its user in to a new session, as an idle page
  would then stay signed in for ever.
- **A page left open when someone else signs in to the same browser** loses the first user's stream. It
  reconnects as the second user, so it gets their pushes until it is reloaded.
- **A session can last up to about 5½ minutes longer than its timeout** (with the default
  `push.keepAliveTimeInSeconds`) when the user's pages have been
  reopening their streams: more tabs than `push.maxReceiversPerUser`, which take turns
  ([Push streams over the cap](#push-streams-over-the-cap)), or a proxy that cuts long responses. Each
  reconnection restarts the timeout, and the pages stop reconnecting once the user has been idle for 5
  minutes, plus at most one reconnection delay ([An idle page](#an-idle-page)).
- **A push whose handling sends a request restarts the timeout, however many tabs are open**: the cockpit's
  counts fetch after a cockpit push, a rerender, or a function of yours. So does a map with a refresh time.
  A user whose cockpit is pushed to more often than the session timeout does not time out.
- **A client of yours that reads `/sse/stream` with an `EventSource` of its own**, or a page still running
  an older `skyve-min.js`, reopens its stream as before, and keeps the session alive as before.
- **An open stream keeps its user registered in the session cache** (`state.sessions`), so a user with a
  page open is no longer signed out by that cache's `expiryTimeMinutes`, only by the session's own timeout.

A `PushMessageReceiver` of your own is not affected: it has to end with its session itself.

### Documents of one name in two modules

The name in a relation is a name in the module of the document that declares the relation, and the name in
a query is one in the module of the query. In some places Skyve looked it up in the module of the view, or
of the first document of a hierarchy, or of the menu. When that module does not know the name, the lookup
failed; a view over such a relation now renders. When it has another document of the name, that document
was used. This is who is affected: an application in which two modules each have a document of one name,
and one of them has an inherited relation to, a component over, or an imported query of, the other's. If the
module refers to the other's document (`<document ref="..." moduleRef="...">`), nothing changes, but for
the accesses of components' lookups. The JSON data source of a lookup that has a query changes in every application
(see [JSON metadata of list model menu items](#json-metadata-of-list-model-menu-items)).

- **An imported query (`<queryImport>`)** is of the document in the module it is imported from. To list,
  export, chart, map, report and tag its rows, and to create, change and delete them, a user needs the
  privileges on that document, and not on the importing module's document of the name. A menu item with the
  query, or of a document whose default query it is, opens that document, and so gives access to it. Give
  the roles that use the list the privileges on the query's document.
- **A view with a relation inherited from another module's document** lists, opens and, in a grid, creates
  and deletes the document that the relation is to, by the privileges on that document. The accesses that
  Skyve works out for the view follow. A lookup that names no query or model lists the one in the module
  that declares the relation, if the view's module has none or has one of another document of the name.
- **A component of another module** gives the view that it is in the access to what its lookups list there.
  It gave the access to the list in the component's module, or to the view's module's list of the document
  where a default query was listed. What it zooms in to is the document that the relation is to.
- **A view that declares its own accesses (`<accesses generate="false">`)** still has only those. They name
  the lists of the view's own module, so if a lookup of the view now lists another module's, a
  `<documentAggregateAccess>` or a `<queryAggregateAccess>` in a role of that other module gives it. Or let
  Skyve generate the view's accesses (`generate="true"`).
- **Rows tagged from the list of an imported query** are tagged as of the query's document. A tag on
  such a row from before has the importing module's name, so untagging the row does not remove it. Clear the
  tag and tag the rows again.
- **A bean with a relation inherited from another module's document** is filled in, read and written as of
  the document that the relation is to. Where the module of the bean's document did not know that name, these
  failed; where it had another document of the name, they used that one:
  - an element added to an inherited collection of a dynamic document, or read into one, gets the bean as its
    parent, if it is a child of the bean's document or of one that it extends. It threw where the bean's module
    did not know the name, and was left without its parent where the module had another document of it.
  - an inherited embedded association with a value is kept on load, and nulled when the document that it is to
    has no value in it. A load threw, or the association could be nulled by the other document's attributes.
  - a row written by `Persistence.upsertBeanTuple` (an application's own calls, and Refresh Document Tuples and
    a tag's upsert action over its documents; Skyve's own documents have no such relation) has the type column
    of an association inherited from a single or mapped document when the document that the association is to
    is mapped polymorphically, and not otherwise. The column was left out, or named when the table had none.
  - the type of a dynamic bean's inherited relation that is null (`Binder.getPropertyType`, which values set by
    `Binder.convertAndSet` are converted to) is the bean class of the document that the relation is to. It
    threw, or was the class of the other document.
- **An export, an import, a view or a tool over a relation inherited from another module's document** works
  with the document that the relation is to. Where the module of the bean's or the view's document did not know
  that name, these failed; where it had another document of the name, they used that one:
  - a BizPort export (`EXT.standardBizExport`, `StandardGenerator`) has the columns and the values of an
    inherited embedded association, and the column of an inherited association refers to the sheet of the
    document that it is to. The embedded values were left out, or, for a document with a generated domain
    class, the export failed.
  - a BizPort import (`EXT.standardBizImport`, `StandardLoader`) links an inherited association, and the
    elements of an inherited collection, to the rows of the sheet of the document that it is to. They were
    left unlinked with a warning that the sheet is missing, or an error that the row does not exist.
  - a SmartClient comparison editor (`<comparison>`) applies the values of a node of an inherited relation, or
    of a relation of another module's document, as of the document that the relation is to. The optimistic
    lock of a node was not applied when the other document was not persistent, and an apply failed when its
    attributes differed.
  - a view that Skyve generates, for a document that has none or with `skyve:generateEditView`, has an editable
    column in a grid for an association to a persistent document, where the association is inherited or the
    grid is of another module's document. The column was the business key, not editable, when the other
    document was not persistent. The editable column is a lookup, so a view generated at run time (for a
    document with no edit view) now gives the user the list of the document that the association is to; where
    that document is not persistent and the other was, it no longer gives the other document's list.
  - the admin module's audit comparison shows the node of an inherited relation as of the document that it
    is to, with the labels of its attributes. It showed the names as audited, or the other document's labels.
  - `RouteCriteria.canonicalise` with a binding to an inherited relation, or to a relation of another module's
    document, sets the module and the document that the relation is to.
  - `DataBuilder` and `Util.constructRandomInstance` (and so the generated domain tests, `SkyveDocumentExecuter`
    and the Control Panel's test data) build beans of the document that an inherited association or collection
    is to. They threw a `NullPointerException`, or built beans of the other document.
  - domain generation validates a grid's or a repeater's message expressions and its links to actions, and a
    lookup's model, against the document that an inherited relation, or a relation of another module's
    document, is to. It failed, or validated them against the other document.
  - the completion of an expression (`ExpressionEvaluator.completeExpression`, which a Bizlet's `complete` can
    offer) through an inherited relation offers the attributes of the document that the relation is to. It
    offered malformed bindings, or the other document's attributes.
  - domain generation decides whether a sortable, filterable or editable query column through an inherited
    relation is persistent by the document that the relation is to. It failed, or decided by the other document.
  - the Flutter and React generators generate a grid of an inherited relation, or of a relation of another
    module's document. They failed. A `ComponentRenderer` of your own is given the alias of the document that
    the relation is to for the grid's action column, not the other document's.
  - SAIL generates a grid's New by the privileges on the document that an inherited relation is to,
    SmartClient SAIL execution addresses an inline grid's cells by that document's attributes, and PrimeFaces
    SAIL execution zooms in to, and makes a grid's new row as, that document, also for a relation of another
    module's document. They failed, or went by the other document.

If an application depended on the document of the same name, name the one that it wants: declare the
relation's document, the query or the menu item in the module that has it.

### Printing a document of another module

The Print action of a view of a document that its module refers to (`<document ref="..." moduleRef="...">`)
now prints. Its generated report typed the record as a class of the view's module
(`modules.<viewModule>.domain.<Document>`), which does not exist, so the report failed to compile. It is now
the document's own class, in the module that declares it. Nothing is needed to take this.

### The public user is cached

Skyve asks for a customer's public user (the user its configuration names for public pages) for
public pages, the cockpit and concurrent-session warnings. Before, each ask was a query on a
database connection of its own. Now each server keeps each customer's answer, a user or none, for
30 minutes, so most asks take no connection.

- **Seen at once, on the server that saved it:** saving the configuration with another public
  user, or none, saving a new configuration with its first public user, and renaming a user
  account. A configuration save tells the server the new name before it commits (for a new
  configuration, which has no earlier value to compare, whatever its public user is); a rename makes
  it forget the name it kept, so it loads the new one once the rename commits.
- **Seen within 30 minutes, or at a restart:**
  - on other servers;
  - after a database restore, or a change made directly in the database;
  - after a configuration save that then rolls back: the server keeps the name it was told;
  - after a rename of the public user's account, when the server looked the public user up
    between the save and its commit (for example another user's request), as that lookup read the
    old name.
- **A failed lookup** throws a `DomainException`, and nothing is kept, so the next ask tries
  again. Before, Skyve logged it and carried on as if the customer had no public user, so the
  public user was taken for an ordinary user. Now:
  - a public page fails with an error, instead of going to the "no public user" page;
  - a page with the cockpit shows no cockpit button (and logs a warning);
  - a cockpit call answers 500;
  - `notify(user)...send()` and `remind(user)...save()` throw and write nothing;
  - the reminder job leaves the reminder unfired for its next run, counting it as a failure;
  - a sign-in goes on without its concurrent-session warning, and the failure is logged.
- **A repository of your own** that keeps public user names should forget a customer's in
  `resetPublicUserName(String)` and take the new one in `primePublicUserName(String, String)`.
  One that is not a `DefaultRepository`, and does not pass these on, keeps its answers for as
  long as it keeps them.

### A discarded commit is logged

A transaction becomes rollback-only when a statement fails in the database, for example a
constraint violation or bad SQL. Normally the exception carries on to the web layer or the job
runner, which rolls back and reports it. But code that catches the exception and carries on
("try to save, catch, continue") leaves a rollback-only transaction, and the `commit()` at the
end of the request rolls it back and returns as if it had succeeded. All of the transaction's
work is lost, including work that ran fine before the failure, and the user sees success.

Nothing behaves differently: `commit()` still rolls back and returns normally. But Skyve now
logs a warning, `Commit discarded: the transaction was rollback-only, so all of its work was
rolled back...`, with the user and customer. To find the code that swallowed the exception,
enable DEBUG for the logger `org.skyve.impl.persistence.hibernate.AbstractHibernatePersistence`:
each warning is then followed by the stack of the `commit()` call. The fix is in the code that
caught the exception: rethrow it, or roll back and begin again, rather than carrying on in the
same transaction.

### Logged exception messages are sanitised

Skyve's loggers (`SkyveLoggerFactory`) already replaced CR, LF and other control characters
with `_` in log messages and `String` arguments, so user input cannot forge a log line. An
exception reached the log untouched, so an exception whose message carried user input with a
line break could still forge one. Exceptions are now covered too, however they are passed:
as the throwable of `error("...", e)`, as the last argument, or as a `{}` argument.

Nearly every exception is logged exactly as before: it is passed on as it is. Only when the
message or `toString()` of the exception, or of one of its causes or suppressed exceptions,
contains a control character is it replaced with a copy whose text is sanitised. The stack
traces are the same, and a cause or suppressed exception with nothing to sanitise in or below
it is passed on as it is. On WildFly's default log format the copy looks like the original,
with `_` for the control characters. Formats that print the exception's class name rather
than its `toString()` (WildFly's JSON formatter, logback) show
`org.skyve.util.logging.SkyveLoggerFactory$SanitisedThrowable` for each copy, with the original
class name at the start of the message:
`...$SanitisedThrowable: java.lang.IllegalStateException: bad_input`.

If the exception's own `toString()`, `getMessage()`, `getCause()` or `getStackTrace()` throws a
`RuntimeException`, the original is logged unsanitised, as before, rather than the logging call
failing. An `Error` thrown there is not caught. The original is also logged unsanitised when it
and its causes and suppressed exceptions number more than 1,000. A call at a level that is not
logged, such as `debug("...", e)` with DEBUG off, now returns before it looks at its arguments
or the exception.

### Refused saves are logged at INFO

A save or delete that Skyve refuses as a user's mistake used to be logged at ERROR, with its
stack trace, by `org.skyve.impl.persistence.hibernate.AbstractHibernatePersistence`, so a busy
server's log filled with ERROR lines that were not failures. These refusals are now logged at
INFO, as `Refused with ValidationException: <message>`, without a stack trace; the stack trace
is logged at DEBUG. They are a `ValidationException` (a Bizlet's, an interceptor's or an
action's refusal, or a required or invalid value), a `UniqueConstraintViolationException`
(Skyve's check of a unique constraint) and a `ReferentialConstraintViolationException` (a delete
that a reference blocks). Anything else that fails a save or delete, such as an error in the
database, an optimistic lock failure or a security exception, is logged at ERROR with its stack
trace, as before. What is thrown is unchanged. A log monitor that counted these ERROR lines
should count the INFO lines instead.

### Expressions in stored templates

Skyve expressions (`{binding}`, `{el:...}`, `{rtel:...}`, `{bean:...}` and the others) in text that a user saves in a
database row are now evaluated in a restricted mode, as such text can be written by people who should not run code on
the server. Text in metadata (documents, views, the module and customer XML, the Java code, and the report template
files in your project) keeps the full expression language: nothing changes there.

**Which templates, and when they are checked.** The texts that are now data:

- a communication's sender, recipients (and their overrides), CC, subject, body, and calendar title and description
  (`admin.Communication`): checked when saved, and refused when sent;
- the password reset email's subject and body (`admin.Configuration`): checked when saved, and refused when sent;
- an export column's expression (`admin.ImportExportColumn`): checked when saved, and refused when the spreadsheet is
  exported, as are the other bindings of a spreadsheet export;
- a tag's condition (`admin.Tag`): checked when saved, in every form the tag action evaluates, and refused when the
  action runs, which then fails that item with the reason. A condition name, its `not` form, a boolean attribute,
  `true`, `false` and an inline expression that uses none of the refused forms all keep working;
- the `expression` of a `<@format>` directive in a FreeMarker report template stored in `admin.ReportTemplate`:
  refused only when the report runs, as a report template is not checked when it is saved. Only a template file in
  your project keeps the full expression language, and only when the report's main template is one too. Any other
  template, such as a stored one, one that a stored template includes or that includes a stored one, or text that a
  template interprets, is data. One limit: a macro in a project template that passes its parameter to
  `<@format expression=...>` formats it with full expressions when a stored template, included by a project template,
  calls it. A project macro must not pass a parameter to `expression`.

Communications that your code sends with a default text, such as `CommunicationUtil.sendFailSafeSystemCommunication`
or `sendSimpleBeanCommunication`, are formatted as data too, because the text that is sent may be the saved row. A
default text with a bean method call such as `{el:bean.getName()}` is now refused when sent: use the property
(`{el:bean.name}`), or put the value in a bean attribute.

**What is refused** in an `{el:...}` or `{rtel:...}` expression of these texts. The expression gate checks each one
first and accepts only its subset (see [The expression gate](#the-expression-gate) for what it accepts); behind it,
evaluation refuses these as well:

- a method that is not on the gate's list for its receiver's type (text, Skyve decimals, Skyve dates and times, four
  `java.time` types and geometry) and that the application does not allow. Numbers, booleans, collections, maps,
  `bean`, `user`, `stash`, other beans and enumeration values have no methods: `{el:bean.name.toUpperCase()}` works,
  and a list's size is `{el:size(bean.roles)}`;
- `getClass`, `getDeclaringClass`, `wait`, `notify`, `notifyAll` and any method whose name starts with `set`, on
  anything; `repeat`, `indent`, `formatted`, `matches`, `replaceAll`, `replaceFirst` and `split` on a `String`, and
  `pow` on a number;
- a `replace` whose result would be more than 1,000,000 characters;
- a static method, however it is called (`Math.max(1, 2)`, and also through a value, such as `true.getBoolean('x')`),
  a static field or a constructor, except the constructors and constants of `Decimal2`, `Decimal5` and `Decimal10` and
  the constants of an enumeration;
- a lambda expression: any `->` outside a quoted string (`'a->b'` is fine);
- text that would end the expression, outside a quoted string: a `}` that closes more braces than it opened, or a
  nested `${` or `#{`;
- the property `class` (or `declaringClass`) of anything, and any property of a class, class loader or reflection
  type;
- a property of `user` other than `id`, `name`, `contactId`, `contactName`, `customerName`, `dataGroupId`,
  `homeModuleName`, `languageTag` and `attributes`;
- assignment.

Skyve's functions (`newDateOnly()`, `newDecimal2(...)` and the others), properties, operators, `bean`, `user`, `stash`
and the enumerations stay. In a plain binding and in `{bean:...}`, `{disp:...}` and `{desc:...}`, a binding segment
named `class` is refused. Prefixes that your application registers keep working as before.

**What existing templates are likely to hit**, and the way out:

- `list.get(0)`, `map.get('k')` and `list.size()`: write `list[0]`, `map['k']` and `size(list)`;
- getters written as calls, such as `bean.getName()` or `user.getContactName()`: write `bean.name` and
  `user.contactName`;
- methods on an enumeration value, such as `bean.status.name()` or `toString()`: compare the value instead
  (`bean.status == 'active'`), or use `{bean.status}` for its display text;
- `BigDecimal.setScale(...)` (it starts with `set`), `repeat` and `pow`: compute the value in a bean attribute;
- lambdas, such as `bean.items.stream().map(x -> x.name)`: compute the value in a bean attribute;
- `user.passwordHash`, `user.sessionId` and the other properties of `user` outside the list above.

A refusal by the gate names the expression, then each problem's rule in brackets, as the metadata warnings do, where it
is and what to write instead, for example ``Expression bean.getClass().getName() is refused in text from data:
[beanMethod] At line 1, column 6: an expression calls no method on a admin.User: read its attributes. [unknownMethod] At
line 1, column 17: `getName` is on no type's list of methods; did you mean `getTime`?``. Saving such a text fails
validation with that message, and sending or running it fails with it. A refusal when the text runs, by the check behind
the gate, has no rule: it says what the expression uses. A refusal is not logged as an error. A communication's
templates are checked when it is saved for refusals and syntax only, as the beans it is sent with are known only when it
is sent. Values that users type into fields are still shown as they are, never evaluated.

A stored template can read the current user's attributes (`{user:key}` and `user.attributes`), so do not keep secrets
in user attributes.

A stored report template is also FreeMarker, and its own `${...}` member access is restricted too: see
[Java members in stored report templates](#java-members-in-stored-report-templates). The expression gate checks these
texts beyond the refusals above: see [The expression gate](#the-expression-gate).

**Finding the affected rows.** Run this before upgrading and check what it finds. It lists every row with an `{el:`
or `{rtel:` expression or a `class` binding, so many of the rows it lists are harmless:

```sql
select 'ADM_Communication' as tableName, bizId from ADM_Communication
where concat_ws(' ', sendFrom, sendTo, ccTo, subject, body, calendarTitleExpression, calendarDescriptionExpression) like '%{%el:%'
   or concat_ws(' ', sendFrom, sendTo, ccTo, subject, body, calendarTitleExpression, calendarDescriptionExpression) like '%class%'
union all
select 'ADM_Configuration', bizId from ADM_Configuration
where concat_ws(' ', passwordResetEmailSubject, passwordResetEmailBody) like '%{%el:%'
   or concat_ws(' ', passwordResetEmailSubject, passwordResetEmailBody) like '%class%'
union all
select 'ADM_ReportTemplate', bizId from ADM_ReportTemplate
where template like '%{%el:%' or template like '%class%'
union all
select 'ADM_ImportExportColumn', bizId from ADM_ImportExportColumn
where bindingExpression like '%{%el:%' or bindingExpression like '%class%'
union all
select 'ADM_Tag', bizId from ADM_Tag
where documentCondition like '%{%' or documentCondition like '%class%';
```

`'%{%el:%'` matches both `{el:` and `{rtel:`. On SQL Server before 2017 replace `concat_ws(' ', a, b)` with
`concat(a, ' ', b)`. Once upgraded, the expression scan job lists exactly the rows that are refused: see
[The scan job](#the-scan-job).

**New API.** Code that formats or evaluates text from data must say so at the call site:

- `Binder.formatMessageData(message, beans...)` instead of `Binder.formatMessage(...)`, and
  `Binder.validateMessageData(message, documents...)` (or with a `ModuleDocument`) to validate it on save; with no
  documents it checks only the syntax and the refusals;
- `ExpressionEvaluator.formatData(...)`, `evaluateData(...)` and `validateData(...)` instead of `format`, `evaluate`
  and `validate`;
- `BindUtil.formatMessageData(...)`, `BindUtil.validateMessageExpressionsData(...)` and
  `BindUtil.evaluateConditionData(...)` underneath.

Do not validate text that users save with the old `ExpressionEvaluator.validate` or `Binder.validateMessage`:
validation evaluates the expression against placeholders, and in the metadata mode a static call in it runs, so
validating such text runs it. Use the `validate...Data` methods.

An `ExpressionEvaluator` subclass may override `formatDataWithoutPrefixOrSuffix`, `evaluateDataWithoutPrefixOrSuffix`
and `validateDataWithoutPrefixOrSuffix`; by default they do what the metadata methods do. If your code formats text
that users save (your own templates, say), switch it to these methods.

### The expression gate

Skyve 12 checks the expressions that people and agents type before EL runs them: the `{el:...}` and `{rtel:...}`
parts of the texts in [Expressions in stored templates](#expressions-in-stored-templates), and an agent task's
expressions. The gate is a parser and typer for a strict subset of EL, typed from the metadata: every binding gets its
Skyve type from its document. What it accepts is handed to EL unchanged, so it means exactly what it means in EL. What
it refuses throws `RefusedExpressionException`, whose message names the expression and gives each problem: its rule in
brackets, as the metadata warnings do, where it is (line and column), what was found, what was expected, and how to
write it instead, for example

```
Expression bean.total * 0.1 is refused in text from data: [decimalOperator] At line 1, column 12: ...
```

Saving a refused text fails validation with that message, and sending or running it fails with it. Metadata keeps full
EL: see [Warnings for metadata expressions](#warnings-for-metadata-expressions). The developer's page is
[The Expression Gate](expression-gate.md).

**What the gate accepts:**

- literals: `'text'` or `"text"`, whole numbers, `true`, `false` and `null`. Decimal literals are refused: write
  `newDecimal2FromString('0.1')` (or `newDecimal5FromString`, `newDecimal10FromString`). `Decimal2('0.1')` works
  only in an expression that calls no function (see "Decimal constructors beside a function" below);
- names: `bean`, a task's inputs and variables, an enumeration's constants as `Type.constant`, and the
  `Decimal2.ZERO` family. In stored text `user` and `stash` are untyped: compare them with `null`, test them with
  `empty`, or join them as text; convert one first to compute with it (`newDecimal2FromString(stash.rate)`);
- access: `a.b`, `a['b']`, and `list[0]` with a whole number;
- operators: `+ - * / div % mod`, `== != < > <= >=` (`eq ne lt gt le ge`), `&& || !` (`and or not`), `empty`,
  `? :`, `+=` to join text, and parentheses, each only on the types it gives the right answer for;
- calls: Skyve's functions, and the methods on the gate's list for their receiver's type (text, decimals, dates and
  times, `java.time` values, geometry), plus the methods the application allows (see
  [Allowing an application's methods](#allowing-an-applications-methods)).

It refuses `;`, `=`, `->`, set, list and map literals, class names, static members other than the `Decimal` ones, any
other method, a nested `${` or `#{`, more than 4096 characters, more than 64 levels of nesting, and a tree more than
128 nodes high, which a chain of about as many operators reaches (`a + a + ... + a`). The guide for agents reads
these limits from the gate (`GateLimits`). It also refuses a literal `0` on the right of `/`, `div`, `%` or `mod`, a
negative literal index or `substring` position, and decimal text with more significant digits than its type keeps
(20 for `Decimal2`, 23 for `Decimal5`, 28 for `Decimal10`), as in `newDecimal2FromString('...')`, which would be
rounded. When it runs, in stored text and agent tasks, a `replace` whose result would be more than 1,000,000
characters is refused.

**The EL self-test.** At startup Skyve runs a fixed set of probes through the server's EL implementation, as the gate
reads text as Expressly 6 parses and runs it. If the implementation disagrees with a probe, one error is logged and
every expression from data or a task is refused when it runs, with that reason; metadata EL is not affected and the
application starts. When startup did not run the self-test, as in a unit test or a tool, it runs once before the first
gated expression, so a self-test that never ran is never read as passed.

**Decimals.** A `decimal2`, `decimal5` or `decimal10` value stays a `Decimal2`, `Decimal5` or `Decimal10` in EL, in
stored text, in agent tasks and in metadata. EL's operators truncate them, so in gated text every operator with a
decimal side is refused, comparisons and `==` included, with the method to use in its place, as Java code writes it:

| Instead of | Write |
|---|---|
| `bean.total * 0.1` | `bean.total.multiply(newDecimal2FromString('0.1'))` |
| `bean.amount + bean.tax` | `bean.amount.add(bean.tax)` (and `subtract`, `divide`, `negate`, `abs`, `min`, `max`) |
| `bean.amount > 0` | `bean.amount.greaterThan(0)` (and `lessThan`, `greaterThanOrEqual`, `lessThanOrEqual`) |
| `bean.amount == bean.paid` | `bean.amount.compareTo(bean.paid) == 0` |
| `bean.quantity / 3` | `newDecimal2(bean.quantity).divide(newDecimal2(3))` |

The receiver decides the result's type and scale, rounding half up, and an argument with more places than its receiver
is refused, as it would be rounded silently: narrow it first, `bean.total.add(newDecimal2FromDecimal(bean.rate))`. A
`Decimal2` result keeps two places, rounded half up: `bean.amount.multiply(newDecimal2FromString('0.1'))` is 5.00
when the amount is 49.95. To keep more, work in `Decimal5`:
`newDecimal5FromDecimal(bean.amount).multiply(newDecimal5FromString('0.1'))` is 4.99500. `/`
and `div` of two whole numbers are refused, as EL gives a binary fraction; `mod` of whole numbers is exact. Whole
numbers wrap silently past 9223372036854775807; a decimal does not. A decimal passed where a whole number is taken
(`bean.name.substring(bean.total)`) loses its places, and a literal beyond an `int`'s range wraps, so both are refused.
A decimal's methods give null when the decimal they are called on is null, and throw when an argument is null; EL's own
arithmetic takes null as 0 and its comparisons give false, and a condition reads null as false. So guard an argument:
`empty bean.tax ? bean.amount : bean.amount.add(bean.tax)`.

**Decimal constructors beside a function.** `Decimal2('0.5')` (and `Decimal5`, `Decimal10`) throws a
`NullPointerException` in an expression that also calls a function, in every mode, metadata included: Expressly (the
EL implementation) captures the functions an expression calls when it parses it, and then looks the constructor up
among them only. In stored text and agent tasks the gate refuses the constructor in such an expression before it
runs (rule `constructorWithFunction`), with `newDecimal2FromString('0.5')` as the fix, which works everywhere. In
metadata the validation runs the expression, so the build fails with EL's `NullPointerException`; the error now ends
with ` (EL gate [constructorWithFunction] on {el:...}: message)`, the message ending with the same fix. A constructor
in an expression with no function call works.

**Enumerations.** An enumeration compared with a string that is not one of its constants' names is refused, with
the names it has ("did you mean"): `bean.contactType == 'Person'` throws in EL, as the constant is `person`.

**Functions.** New static functions on `ELFunctions`, which work in full EL too:

- `today()`, `now()` and `format(value, pattern)`, whose pattern is at most 100 characters and is checked against the
  value's type (a number pattern for a number, which may carry text such as `'#,##0.00 kg'`; a date pattern for a
  date, which must also suit the years 1 and 10000);
- `daysBetween`, `weeksBetween`, `monthsBetween`, `yearsBetween`, `hoursBetween` and `minutesBetween`, each of two
  values of one temporal type, giving a whole number;
- `size(list)`, `sum(list, 'attribute')`, `min(list, 'attribute')`, `max(list, 'attribute')` and
  `count(list, 'condition')`, with the attribute or condition a string literal checked against the list's document.
  `sum`, `min` and `max` give the attribute's own type and skip nulls; on an empty list they give null. `count`
  evaluates its condition as stored text, even in metadata.

`newDecimal2/5/10(number)`, their `FromString` and `FromDecimal` forms, and the `newDateOnly`-style constructors from
`java.time` values are allowed as before. A geometry's measures (`getArea`, `getLength`, `distance`) are allowed in
comparisons and as the argument of `newDecimal2/5/10`, and its constructive operations (`buffer`, `union`,
`intersection`, `difference`, `symDifference`, `convexHull`) on at most 10,000 points between receiver and argument.

#### Decimal comparisons

`Decimal.compareTo(Number)`, and `lessThan`, `greaterThan`, `lessThanOrEqual` and `greaterThanOrEqual` with it, accept
a `Decimal`, a `BigDecimal`, an `Integer`, `Long`, `Short`, `Byte`, `BigInteger`, `Double` or `Float`. Any other
`Number` throws `IllegalArgumentException`, naming its class, as anything but a `Decimal` did before.

- An `Integer`, `Long`, `Short`, `Byte` or `BigInteger` compares exactly.
- A `Double` compares as `BigDecimal.valueOf(double)`, the decimal `Double.toString` writes for it, so `0.1` is 0.1: the
  shortest decimal on JDK 19 and later, where JDK 17 writes a longer one for a few doubles beyond about 1e22, such as
  `1.0E23`. A `Float` compares as `Float.toString`, so `0.1f` is 0.1. A double from a calculation compares as itself:
  `0.1 + 0.2` is 0.30000000000000004.
- NaN and the infinities throw `IllegalArgumentException`, naming the value.
- `compareTo(null)` throws `NullPointerException`, as `Comparable` says. Before, it threw `IllegalArgumentException`.

`equals` and `hashCode` do not change. This is what makes `bean.amount.greaterThan(0)` work in an expression, and Java
code that relied on the exception must change.

#### Warnings for metadata expressions

Metadata keeps full EL and runs as before. `generateDomain` and the startup metadata validation run the gate over
metadata `{el:...}` and `{rtel:...}` expressions and warn about the forms that give a wrong answer: an operator on a
decimal, a decimal literal, a division of whole numbers, an enumeration compared with a string that is not one of its
names, a decimal argument with more places than its receiver, and an argument converted with a loss (a decimal where a
whole number is taken, a literal beyond an `int`). Each warning gives the replacement, and the last line is a count
per rule. Anything else outside the subset is not reported in metadata. A form that always fails, a `Decimal2('...')`
constructor beside a function call, fails the validation instead, as the validation runs the expression (see
"Decimal constructors beside a function" in [The expression gate](#the-expression-gate)). A validation error for a
metadata expression the gate has a problem with now ends with ` (EL gate [rule] on {el:...}: message)` for each
problem, the message ending with the gate's "Write ..." fix where it has one.

`generateDomain` prints the warnings on standard output, as it always printed its validation. At startup, and when
dev mode reloads metadata, they go to the server log, each at WARN and the count line at INFO.

**What an upgrade can expect.** Before the gate was written, every `{el:...}` and `{rtel:...}` part in Skyve's own
metadata (skyve-war, its four customers) and in Apps was counted for the four forms that give a wrong answer:

| Form | skyve-war (492 parts) | Apps (5 parts) |
|---|---|---|
| An operator with a decimal side | 1 | 0 |
| A decimal literal | 0 | 0 |
| A division of two whole numbers | 0 | 0 |
| An enumeration compared with a string | 0 | 0 |

The one hit, `{el:tax lt 0}` in the kitchen-sink task `NewAgentFixture.xml`, compared a `Decimal2` with `0` by
operator. It was in a task file, which agent tasks check (where it is refused), not the metadata validation; it is
now `{el:tax.lessThan(0)}`. So `generateDomain` over the four customers (697 places in views, documents and actions)
gives no warning, and nor does Apps (4 places). A project's own metadata is likely to be the same: these forms are
rare, and where one shows up, the warning names the place and the method to write instead. A warning changes
nothing at run time, as metadata keeps full EL; fix it when convenient.

#### The scan job

The new job `jExpressionScan` ("Scan stored expressions", `org.skyve.impl.job.ExpressionScanJob`) lists the stored
rows whose expressions the gate refuses, in its log, which Admin, Jobs shows to the JobMaintainer role: for each
refused `{...}` part the document, bizId, field and the part, then for each problem where it is in the expression
(the line and column count from the expression's first character, not the field's), the rule, the gate's message and
the replacement. A row with nothing refused writes nothing, and the log ends with the rows scanned of each document and
the number refused. Nothing is changed. For example, where `<version>` is the running release's
`UtilImpl.SKYVE_VERSION`:

```
Expression scan for Skyve <version>
admin.Communication 01J... subject: {el:bean.total * 0.1}
  at line 1, column 12 of the expression (decimalOperator): ... Replace "..." with "...".
admin.Tag 01J... documentCondition: {el:bean.status == 'Active'}
  at line 1, column 13 of the expression (enumString): ...
Scanned 12 communication(s), 1 configuration(s), 3 report template(s), 40 import/export column(s) and 5 tag(s)
2 row(s) refused
```

The log shows stored text, so it is bounded: a part is shown once, cut to 200 characters around its first problem;
control and line characters in it are written as `<U+XXXX>`; and after 1,000 refusals the rest are counted in one
"and N more refusal(s), not listed" line. The totals and the log's first 20 lines also go to the server log, at WARN
when a row is refused and at INFO when none is, for the people who upgrade and do not hold JobMaintainer. When the EL
implementation failed Skyve's expression self-test at startup, both logs end by saying that every expression from data
is refused when it runs, whatever the scan found, at WARN. A row whose module or document name is empty names no
document, as the evaluator reads such a bean, and is checked untyped.

- It covers a communication's sender, recipients, CC, subject, body and calendar title and description (typed against
  the document the communication names), the password reset email's subject and body (typed against `admin.User`), each
  `<@format expression="...">` of a stored report template (untyped, as a template's beans are known only when it runs,
  and read as FreeMarker's parser reads the template, so not in a comment or `#noparse`, but in the literal text a
  `?interpret` runs) and the template's Java member accesses (see below), an export column's expression (typed against
  its import's document), and a tag's condition (typed as a condition against the tag action's document). A text with
  an opening brace and no closing one, and a row that names a document the customer does not have, are listed too.
- It reads every row of the customer, whoever runs it.
- It runs once at startup after an upgrade: each run's display name ends with `(Skyve <version>)`, and at startup
  every customer with no complete run of the running version in its job history is scanned, as a super user named
  `expressionScan`. So the first startup of a new release, or of a new installation, scans, and later startups do
  not; deleting the job history makes the next startup scan again. Only an instance that schedules jobs
  (`environment.jobScheduler` in `skyve.json`) does this; another logs at INFO that it did not. A failure to start it
  for a customer fails that startup job, which names each customer it could not start; the server still starts.
- It runs on demand from the Control Panel's Design tab ("Scan Expressions", which the DevOps role may run), and as
  any admin job can, from a job schedule.

#### Java members in stored report templates

Report templates stored in `admin.ReportTemplate` rows are edited by application users, so they now reach much less of
Java. Report templates supplied by the project (files under `/modules` and `/templates`, and templates added with
`Reporting.addTemplate`) are not affected and render as before.

**What changes for stored templates.**
- A stored template may read the properties of Skyve beans (`${bean.name}`, `${bean.contact.name}`, or
  `${bean.getName()}`), the columns of SQL and class dataset rows (`${row.total}`), and every value FreeMarker reads
  with built-ins: text, numbers and Skyve decimals, dates and times, booleans, enums, lists and maps.
- It may not call any other Java method: no setters, no `getClass()`, no `bean.save()`, nothing on objects that are
  not beans. `?new` stays blocked and `?api` is off.
- This holds wherever its text runs: as the report's main template, in project templates and macro libraries it
  includes or imports, and through `?interpret`, `?eval`, `.data_model`, `.vars` and `.globals`. A stored template
  cannot change this with `<#setting>` or its `#ftl` header.
- A project template can no longer include or import a stored template. A stored row still replaces a project template
  of the same name when that name is looked up as a report, and is then rendered as a stored template.
- A row's key is read one name at a time: `row['total']` and `row.get('total')` work, and a key holding `.`, `[` or
  `(`, such as `row['text.bytes']`, `row.get('text.bytes')` or `row['lines[0]']`, is refused with a message naming the
  key (the scan reports a literal one in either form).

**What a template author sees.** A refused member fails the report with FreeMarker's message, which names it and its
position, followed by advice:

```
The following has evaluated to null or missing:
==> agreement.timesheetLineInRange  [in template "Support Period Report.ftlh" at line 12, column 7]
...
A report template stored in admin.ReportTemplate reads only the properties of Skyve beans. If
agreement.timesheetLineInRange names a method, it is refused unless the application allows it with
AllowedMethods.allow() in Customisations.registerAllowedMethods().
```

**Checking stored templates.** The expression scan job lists every stored report template that does not parse, or
calls a method that cannot be allowed (`x.name(...)` or `(x.name)(...)` that is not a getter or an allowed name, or a
method called through `x[key](...)`), or reads a row's key holding `.`, `[` or `(` written as plain text
(`row['a.b']`, `row.get('a.b')`, `(row.get)('a.b')`, or `g('a.b')` after `<#assign g = row.get>`), or uses `?new` or
`?api`, with the template, line and column. It checks the text `?interpret` runs in the same way, parsed with the
output format in effect there and knowing the template's imports and get variables, and lists its `<@format>`
expressions, when that text is a string literal without interpolations; a problem there names the template
and says where the `?interpret` is (`<name> (the text ?interpret runs at line L, column C) at line ...`), and a text
that does not parse is listed too. Calling a function of a library the template imports
(`<#import "lib.ftlh" as f>${f.money(1)}`, or `${f.get('a.b')}`) is fine and not reported. It does not render the
templates, so it cannot tell the type of a value: a getter-named call on an object that is not a bean, a property read
on such an object, a method taken as a value without a call, a getter-named method called with arguments, a key made
by an expression (`row.get("${a.b}")`), and text made when the report runs for `?interpret`, or run with `?eval`, are
found only when the report runs, with the message above. Run the job after upgrading, then run each stored report
once. Allow a method a template needs as [Allowing an application's methods](#allowing-an-applications-methods) says.

#### Allowing an application's methods

Stored report templates, and the expressions the gate checks, may read the properties of Skyve beans and call nothing
else that is not on the gate's list. If one must call a method of the application's that only reads, allow it by its
declaring class and name in your `Customisations`, which Skyve calls once at startup, after
`registerCustomExpressions()`:

```java
@Override
public void registerAllowedMethods() {
	AllowedMethods.allow(CustomerAgreementExtension.class, "timesheetLineInRange");
}
```

- `Customisations.registerAllowedMethods()` is a new default method that allows nothing, and
  `org.skyve.metadata.controller.AllowedMethods` is one list for both stored report templates and the expressions
  that people and agents type (`{el:...}` in data, and agent task expressions).
- An allowed method can be called on beans of that class and its subclasses, with any arguments the text can make, so
  **allow only methods that read**.
- Nothing stored adds to the list: it is code, read at startup. `allow` fails at startup for a name the class has no
  public, non-static method of.

#### The expression guide for agents

`describeSystem` answers `expressions`, the guide's core: the subset in short, decimals by their methods with two of
the gate's own messages, enumerations (a code in a task, a constant's name in stored text), the functions, nulls, the
limits, and where the full lists are. With the new argument `expressionLists: true` it also answers `expressionLists`:
each function with its signatures, the methods allowed on each type, the methods the application allows, and the
refused forms, each saying whether it is checked in a task or in stored text, with the gate's messages and
replacements. The
`/mcp` server now declares the `resources` capability and serves the same guide as the Markdown resource
`skyve://expressions` (`resources/list`, `resources/read`, and an empty `resources/templates/list`), to a request with
a good token only. A modern `resources/read` must send the `Mcp-Name` header with the resource's URI; an unknown
resource is answered with -32602 to a modern request and -32002 to a legacy one. Every list is generated from the
gate, `ELFunctions` and `AllowedMethods`, and the core's limits from `GateLimits`. Each refused form is checked with
the gate whenever the guide is built, and one the gate accepts fails the guide loudly. The refused forms show the
metadata warnings' rules and the refusals an agent meets most: a list literal, a method off the list and arithmetic
on an untyped `stash` value.

#### Expressions in agent tasks

An agent task's expressions (`TaskExpressionEvaluator.evaluate`, and `typeOf` when the task is validated) pass the
gate in its task mode, with the task's inputs and variables typed by their declarations, and with these rules of the
task mode:

- `bean` is a map of the fields the current view shows, by binding (`bean.contact.name` reads the `contact.name`
  field). A hidden or `secret` field is not in it, and the gate refuses reading one through `bean` before it runs, as it
  refuses a name the task does not have (`expressionRefused` when the task is validated); `{binding}` of such a field
  fails when it runs. List literals are refused, so a task does not build a list in EL: a `<where op="in">` takes one
  `<value expression="..."/>` child (or a `<value>` of plain text) per value. Decimals are `Decimal2`, `Decimal5` or
  `Decimal10` at the field's type, as are decimal inputs and outputs, dates are Skyve's date types, an enumeration is
  its code, an association its bizId, and a data grid a list of rows.
- `user` and `stash` are not defined, and no input or variable may be called `bean`, `user` or `stash`. The names of
  the gate's functions (`count`, say) are not reserved: an input `count` and `count(...)` work in one task.
- Methods are those on the gate's list and the application's allowed methods, as in stored text: compute with
  decimals by their methods (`bean.amount.add(tax)`, `bean.amount.lessThan(0)`). `empty` works, and `+=` joins
  values as text.
- `newDecimal2FromString('1.5')` (and the 5 and 10 forms) gives that decimal, and `newDecimal2(count)` makes a
  whole number one. `Decimal2('1.5')` with a string literal works too, but only in an expression that calls no
  function. The functions above are allowed.
- A decimal literal, an operator on a decimal and a division of whole numbers are refused when the task is
  validated, with their replacements, so a value cannot become a binary fraction.
- Prefixes: `{el:...}`, `{binding}` and `{bean:binding}` (read from the same map), `{USER}`, `{USERID}`,
  `{USERNAME}`, `{CONTACTID}`, `{DATAGROUPID}`, `{CUSTOMER}`, `{DATE}`, `{TIME}`, `{DATETIME}`, `{TIMESTAMP}`,
  `{i18n:key}` and `{role:module.role}`, with no format suffix. Any other prefix, including `{rtel:}`, `{stash:}`,
  `{disp:}` and `{desc:}`, is refused.
- An expression that is one `{...}` part gives that part's value. Text that mixes literal text and parts gives a
  string of the text and each part's display text; a part's value is never read as an expression again. `\{` and `\}`
  are literal braces.

A refused form throws `RefusedExpressionException`, whose message says the expression is refused in a task expression;
anything else that fails (a `{binding}` the view does not show, no record open, a constructor of text that is not a
number) throws a `DomainException` that names the expression. Validation types the expression from metadata (the
document's attribute types and the declared types of the inputs and variables), so it needs no generated class and never
runs `ExpressionEvaluator.validate`.

### Error messages are markup

An error message's markup is applied, not escaped, in PrimeFaces, SmartClient and the Vue
list grid. Skyve sanitises the message on the server as it is sent, with
`OWASP.sanitiseMessage`, on these paths: validation, field, required-field and action errors
(SmartClient and PrimeFaces), SmartClient's list, snapshot, tag and view-generation errors,
growls and messages (the PrimeFaces and SmartClient web contexts, and pushed ones), the
messages of server-side questions (`EXT.getDialogs().ask(...)`; their titles and buttons stay
text), the upload and import pages' refusals, and the download and export refusal pages. A message
stays as it was written where it is logged or emailed.

- **What is kept:** inline formatting (`<b>`, `<i>`, `<u>`, `<code>`, `<em>`, `<strong>`...),
  `<br>`, paragraphs, headings, lists and block quotes (the `simple` sanitisation), and now
  links too: `http`, `https`, `mailto` or relative, given `rel="nofollow"`. A line break in
  the text becomes `<br />`.
- **What is removed:** scripts, event handlers, styles, `<span>` and other elements outside
  the list above (their text stays), images, and links with any other scheme, such as
  `javascript:`. Text that looks like a tag, such as `Use <name> here`, is dropped as one.
- **Escape what the user typed.** A value a user typed, or that came from their data, is
  markup too unless the message escapes it. In metadata, use the `EscapedHTML` formatter,
  as Skyve's own modules now do in their uniqueness messages:
  `<message>The group {name|EscapedHTML} already exists.</message>`. In Java, use
  `OWASP.escapeHtml(value)`. An escaped value stays text after sanitising. An unescaped one
  can now show as a working link.
- **Skyve's own messages** escape the values a user typed: format errors, an invalid request
  value, a referential constraint's business key, the other user's name in an optimistic
  lock, upload file names, and the admin module's messages, including those that show an
  administrator's own values (report, template, parameter, backup, heap dump, job and cache
  names, binding expressions, import column titles, SAIL builder classes and mail errors).
  Escape what a user typed in a question's message too.
- **Plain-text consumers.** Because escaped values are character references in the message
  text, code that shows a message as plain text sees `&lt;`, `&amp;` and so on. Use
  `OWASP.messageText(text)`, which removes the markup and decodes the references once. Skyve
  does so for the cockpit panel's errors, a job's log, an upload's problems and the
  password pages' alerts. A client of your own that shows `Message` text as plain text, such
  as one reading the REST API, should do the same.

What changed in each client:

| Where | Before | Now |
|---|---|---|
| SmartClient action errors | Markup, unsanitised; an apostrophe made the response invalid JSON | Sanitised markup, valid JSON |
| SmartClient field errors | Shown as text | Sanitised markup |
| SmartClient unavailable action (-51) | Shown as text | Sanitised markup |
| SmartClient snapshot, tag and view-generation errors | Markup, unsanitised | Sanitised markup |
| SmartClient growls, messages and pushed ones | Markup, unsanitised | Sanitised markup |
| PrimeFaces global messages and growls, pushed ones too | Markup, unsanitised | Sanitised markup |
| PrimeFaces field messages | Their text in the icon's tooltip | The same (a tooltip cannot show markup) |
| PrimeFaces required-field messages | Markup, unsanitised | Sanitised markup |
| Server-side questions (SmartClient and PrimeFaces) | Shown as text | Sanitised markup (title and buttons stay text) |
| Upload and import pages | Refusals shown as text, file names unescaped | Refusals as sanitised markup, file names escaped; problems as plain text |
| Download and export refusal pages | Shown as text | Sanitised markup |
| Change and reset password pages | Alert text unescaped (a quote broke the page) | Plain text, escaped for the script |
| Vue list grid, list error | Not shown when the message had an apostrophe | Sanitised markup |
| Vue list grid, snapshot error | Shown as plain text | Sanitised markup |

The SmartClient servlets now write each message JSON-escaped in their JSON responses
(`smartedit`, `smartlist`, `smartcomplete`), and JavaScript-escaped in their `isc.warn(...)`
scripts (`smartsnap`, `smarttag`, `smartgen`). A client of your own that read the old
escaping (`\'` inside a JSON string) should parse the response as JSON.

### After-commit actions, async work and async mail

Code that does not own its transaction, such as a Bizlet, an action or a job step, could not do
anything "after the commit": the commit happens later, in whatever servlet, filter or job started
the transaction. So a mail went out at once, on the request thread, before the commit. A slow mail
server held up the request, and a mail could go out for work that was then rolled back.

**`Persistence.addAfterCommit(action)`** adds an action to run once the current transaction has
committed. Call it once per action:

```java
String id = order.getBizId();
CORE.getPersistence().addAfterCommit(() -> slack.post("Order " + id + " confirmed"));
```

- It runs only if the transaction commits. A rollback, a commit that finds the transaction
  rollback-only, a `begin()` that rolls back a rollback-only transaction and closing the
  persistence without a commit all drop it.
- It runs after `commit()` returns, off the thread, on a small shared pool, as the user who added
  it, in a persistence and transaction of its own. So `CORE.getPersistence()`, saves, `EXT.push`
  and a nested `addAfterCommit` work in it as usual. Its transaction commits when it returns and
  is rolled back when it throws.
- Pass ids and values into it, not beans: a bean is detached by the time it runs. Reload by id.
  It runs as the same `User` object the caller had, so do not change that user for its sake. On
  the pool `EXT.getHttpServletRequest()` throws `IllegalStateException`, so take what it needs
  from the request first, as values.
- The actions of one commit run in the order added; a slow one delays the ones after it. Those
  of different commits may run at the same time.
- A failure is logged at ERROR, with the action's class and user, its own work is rolled back,
  and the next action still runs. It is not reported to the caller, whose data is committed, and
  it is not retried.
- An action's transaction ends as `commit()` ends it: if the action leaves it rollback-only (with
  `setRollbackOnly()`, or by catching a failed statement and carrying on), its work is discarded
  with the "Commit discarded" warning, and a `runAsync` or `callAsync` future still completes
  normally.
- Not durable: an action still waiting is lost if the server stops (the number lost is logged).
  Work that must happen should be a row written in the transaction and picked up by a job.
- Give network calls in an action a timeout. An action blocked on a socket is not stopped by the
  shutdown interrupt, so it keeps running after the shutdown wait, and on an undeploy its thread
  keeps the old deployment loaded.
- Code that owns its commit (a job that calls `commit()` itself, for example) can simply do the
  work after `commit()` returns.

**`EXT.runAsync(action)` and `EXT.callAsync(callable)`** run work now, off the thread, on the
same pool and in the same way, without waiting for a commit. They return a `CompletableFuture`
that completes with the result (`null` for `runAsync`), or exceptionally with the failure, once
the work's transaction has ended. Use them for short work, seconds at most. Long work belongs in
a job (`JobScheduler.runOneShotJob`, which administrators see in Jobs with its progress and log)
or a background task tied to a view: long work here holds the threads that mail and after-commit
actions also use. Use the future only to wait for or check the result: a stage chained on it
(`thenApply`, `thenRun`) may run on a pool thread with no persistence, so put follow-on Skyve
work in the action itself. Both throw `IllegalStateException` on a thread whose persistence has
no user.

- Do not wait on a future (`get`, `join`) from inside async or after-commit work: the work waited
  for needs a thread of the same pool, so the pool can end up waiting on itself. Do the work
  directly there (`sendMail`, not `sendMailAsync(mail).join()`).
- On the pool `EXT.getHttpServletRequest()` throws `IllegalStateException`, so take what the
  work needs from the request first, as values. (When the work runs on the calling thread the
  request is still visible, but do not rely on it.)
- When the work runs on the calling thread (the pool not started, or its queue full), it is a
  second transaction while the caller's is still open, so it waits on the caller's own row locks.
  Do not have it touch rows the caller has changed and not committed; use `addAfterCommit` for
  those.

**Mail.** `MailService` gains `sendMailAsync(mail)` and `sendBulkMailAsync(mails)`, which send now,
off the thread, and return a `CompletableFuture<MailDispatchOutcome>`, and
`sendMailAfterCommit(mail)` and `sendBulkMailAfterCommit(mails)`, which send once the transaction
commits and return nothing (a rollback means the mail is never sent). The mail is copied when you
call them, so changing it afterwards does not change what is sent; the attachments' bytes are
shared, so do not change those. A send's outcome is in the mail log as before. `sendMail` stays
synchronous, for code that handles its failure. An async or after-commit mail with a user runs with
that user's persistence bound but no transaction, so no database connection is held during the
send.

A custom `MailService` (configured with `factories.mailServiceClass`) is called for `dispatchMail`
and `dispatchBulkMail` on the pool threads, possibly concurrently, with no HTTP request and no CDI
request scope. Overriding `sendMailAsync` and the other new methods on it has no effect through
`EXT.getMailService()`: Skyve's wrappers use the defaults, which call the configured service's
`dispatchMail` on the pool. On that path (`sendMailAsync`, `sendBulkMailAsync`,
`sendMailAfterCommit`, `sendBulkMailAfterCommit`) the user's
persistence is bound but no transaction is begun, so a custom service that writes to the database
there has no transaction. Skyve's own services do not write there; the mail log saves in a
persistence of its own. Skyve now sends these mails asynchronously:

| Mail | Was | Now |
|---|---|---|
| Password reset | Sent before the reset token was committed | `sendMailAfterCommit`: sent once the token is committed |
| Two-factor code | Sent during sign-in | `sendMailAsync` |
| Security log notification | Sent during the request that logged the event | `sendMailAsync` |

Communications, the Configuration "send test mail" action, the backup job and the cockpit's email
digest still send synchronously.

**When the pool is not running** (unit tests and tools that do not start the web application) and
when its queue is full, the work runs on the thread that handed it over, before `commit()`,
`runAsync` or `sendMailAsync` returns, so a test sees it done (and `CaptureMailService` records
the mail) by then. A full queue is logged at WARN.

**Settings.** A new optional `async` section of the application JSON, beside `push`; leave it out
for the defaults:

```json
"async": {
	"threads": 2,
	"queueSize": 1000,
	"shutdownTimeInSeconds": 10
}
```

`threads` and `queueSize` must be at least 1, and `shutdownTimeInSeconds` at least 0, or startup
fails naming the key. `shutdownTimeInSeconds` is the longest an undeploy or server stop waits for
queued and running work to finish; it does not wait once the work is done, so an idle pool adds
nothing. After the wait, running work is interrupted and the rest is dropped, and the number lost
is logged at WARN. 0 does not wait.

### JSON metadata of list model menu items

A menu item of a list model made `MetaDataServlet`'s response invalid JSON, as the
model's data source was written as SmartClient script. It is now JSON, as a query's is, named
`<menu module>_<document>__<model>`.

The data source of a lookup whose widget or relation names a query is now that query, `<module>_<query>`, as
its access is. It was the query's document.

### Refused links

With access control on, a user can be refused a list or record for one of two reasons: they have the
access in no UX/UI, or they have it, but not in the UX/UI in use. `User.canAccess(UserAccess)`, which is
new, tells them apart: it is whether the user has the access in at least one UX/UI. **`User` gained an
abstract method**, so a class that implements `User` directly must add it.

**The refusal page**, `pages/refused.jsp`, answers a request that an `AccessException` refused, with
status 403 and at the address that was refused. It says that this cannot be opened here and offers Go
home. Where the user has the access in another UX/UI it offers to switch and open it: one button, or one
for each UX/UI by name when there are several. A UX/UI is offered only when

- the application's `UxUiSelector.switchable(UserAgentType, HttpServletRequest)` names it,
- it is not the one in use,
- the user has the access there, and
- the user may switch modes (`User.canSwitchMode()`, `<switchModeRoles>` in the customer XML).

So the page says nothing of what exists or who may open it. The switch is a POST with the session's CSRF
token, checked again on the server, and it sets the same session preference as Switch mode.

**`UxUiSelector.switchable` is new** and by default returns none, so an application's own selector offers
no switch until it overrides it. Return the names of the UX/UIs your `select` chooses when they are the
session's preference; leave out one that `select` can still override (as the startup page does), and
return none for a request with no principal. Skyve's `DefaultUxUiSelector` returns `desktop` and
`external`, and none on a phone, where its templates do not show Switch mode.

**What is refused when.** A PrimeFaces list (`a=l`) is refused before it renders, as records were, when
the user does not have access to its query, document or model in the UX/UI in use. SmartClient's page is
refused before it renders when the record or list its URL opens is; before, SmartClient loaded and then
showed an error. Permission to read a list's document is checked by the fetch of its rows, as before, so
such a list still renders.

**A document's list by its name.** A menu item of a document that has a default query now also gives
access to the list by the document's name (`a=l&m=<module>&q=<document>`), in the menu item's UX/UIs.
It lists the same query. Before, PrimeFaces refused it, with only the query's name (`q=<query>`)
allowed. A menu item of a query gives the query only, as before. A menu item (list, tree, map or
calendar) of a model now gives access to the model when its document has a default query as well; before, it gave the query's access and not
the model's, so the list was refused.

**Requests that are refused after the page has opened** (a list's rows, a SmartClient view or record) get
"You don't have access to this, or it isn't available in this view." in place of the unexpected error and
its reference. The refusal is logged as a warning, not an error.

**The security log** has a row for every refusal, as before. The email
(`ACCESS_EXCEPTION_NOTIFICATIONS`) is not sent when the user has the access in another UX/UI.

**To take it**, `skyve:assemble` replaces these, unless you keep your own:

- `pages/refused.jsp`, a new file.
- `web.xml`: the `refused` init parameter of `SkyveFacesFilter`, and an `error-page` for
  `org.skyve.domain.messages.AccessException`, both `/pages/refused.jsp`:

```xml
<init-param>
	<param-name>refused</param-name>
	<param-value>/pages/refused.jsp</param-value>
</init-param>
```

```xml
<error-page>
	<exception-type>org.skyve.domain.messages.AccessException</exception-type>
	<location>/pages/refused.jsp</location>
</error-page>
```

- The bundles' `page.refused.*` keys.
- `router/DefaultUxUiSelector.java`, which is yours: copy its `switchable` method, if you use it.

Without the init parameter a refused page goes to the error page with a reference. Without the keys the
message of a refused request is in English.

### Modules that cannot be read

This fixes a data security fault in every earlier version: in some conditions on the server, users were
not kept to the rows that their document permission scopes allow. Upgrade.

**What changed.** Skyve lists the deployed modules, and the customers' versions of them, when it starts and when
its metadata is evicted, rather than for every user, so a running server no longer depends on the `modules`
directory for document permission scopes. A module, or a customer's version of one,
that is there but cannot be read is now an error, and so is one that has gone since.

**At startup**, Skyve does not deploy when it cannot read `modules`, a customer's `modules`, the directory of a module
or of a customer's version of one, the module's XML file, or a directory in it, down to three levels below the
module's (such as `<document>/views/<UX/UI>`). That includes a link that cannot be followed because it leads to
itself. Anything whose name starts with a dot is left alone, and so is a link to something that is not there. The
exception names what it could not read. Let the operating system user that Skyve runs as read it, or remove it if it
is not a module's (the `lost+found` of a mounted disk, or a `node_modules`, for example). Maven goals and tools that
read the modules, domain generation included, fail in the same way.

**When you evict the metadata** (the Control Panel), the modules and the customers' versions of them are listed
first. If one cannot be read, or one that Skyve has is no longer there, the eviction is refused with a message that
names it, and the application's metadata is as it was. (If your application keeps dynamic metadata for each session,
yours has been evicted all the same.) They are listed again, with everything in them, as the metadata is read
back. If that fails, the evicted metadata is gone, requests that need it fail, and Skyve must be restarted.

**To add or remove a module, or a customer's version of one, restart or redeploy.** One removed from a running server
stays until then, and no metadata can be evicted. A module added to it is not there until then; do not evict the
metadata before the restart, as the eviction fails and so do requests after it. A document, unlike a module, can be
removed from a running server: see
[Documents that a customer's module changes](#documents-that-a-customers-module-changes) for what becomes of its rows.

**If you have your own repository** that extends `FileSystemRepository` and overrides `populateKeys()`, it must
call `super.populateKeys()`. Otherwise the repository names no modules and Skyve does not start.

### Documents that a customer's module changes

This fixes another data security fault in every earlier version. It affects you only if a customer of
yours overrides a module (`customers/<customer>/modules/<module>/<module>.xml`), or one of its documents, and
its version declares a document that the module does not, makes one persistent, transient or dynamic, or
leaves one out, if a customer of yours has a module of its own, or if you change such a version while Skyve runs.

**What changed.** Document permission scopes are now set, for every user, for every document of the customer's
version of each module that the customer has, and for the module's own version of a document that the
customer's version leaves out, or makes transient or dynamic. That includes a module that only the customer has.
Any other entity that is mapped has no rows in BizQL and document queries, for super users too and whatever the
elevation: one that no document names any more, or another customer's. SQL is not affected.

**Who must act.** Anyone with such a customer whose own code reads one of these documents without elevating. It does
not matter who the user is: an ordinary user, the public user, a REST user, someone who is registering themselves,
or the super user that a job runs as. The code now gets the rows in the scope of the privilege that the user has on
the document, and none without one. A super user gets the customer's. A query that joins to the document by
its name is affected too.

**What to do.** Look for code and queries that read these documents, in a Bizlet, an action or a list model for
example. Where the user should see the rows, give a role of theirs the privilege, in the scope that they should
have. Where the code should see them whoever the user is, elevate on purpose, for that read alone, with
`withDocumentPermissionScopes` (see its Javadoc in
[`Persistence`](../skyve-core/src/main/java/org/skyve/persistence/Persistence.java)).

**In development mode**, every request of a customer's users now fails while Skyve cannot load a module that you have
changed, the customer's version of it, or a document with no table that the module or that version declares as persistent.

**A document removed from a module, or from a customer's version of one, while Skyve runs** has no rows in
BizQL and document queries from the next eviction, or in development mode from its next reload, until Skyve is
restarted. A whole module, or a customer's version of one, cannot be removed like this: see
[Modules that cannot be read](#modules-that-cannot-be-read).

**Do not remove a customer's override of a document from a running server.** A customer whose own version of a
document (`customers/<customer>/modules/<module>/<document>/`) has gone gets the module's own document, with its
Bizlet and its views, at the next metadata reload, and its rows keep the scope that the module's document has. A
missing or unreadable customer's version of a module is refused, but Skyve cannot tell a single document's
override that has gone from one that you removed on purpose, so it does not refuse it. To remove one, restart Skyve.

### Tasks and behaviour action files are validated by generateDomain

**A broken behaviour action file now fails the build.** `generateDomain` (and the startup check that
`ValidateMetaDataJob` runs) reads every behaviour action file of every document that a module owns, and each
customer's, whether or not a view or a privilege names it. Before, only an action file that something named was
read, and its statements were not checked. Now every file is validated in full: it must be readable against
`behaviour.xsd`; each `set` binding must resolve on the document (through its references, inherited attributes and
index forms such as `rows[0].name` included); and each expression (an `if` condition, which must be a boolean, a
`set` expression, and an `invoke` or `invokeStatic` argument) must validate with the full expression language, as
document conditions do. A `forEach` binding must be a collection (or inverse many) of the document, and its body is
checked against the collection's element document, with its `var` (and an enclosing `forEach`'s) usable in `{el:...}`
expressions. An action file that is not used anywhere and has rotted fails the build. Fix it or delete it.

**Tasks are validated the same way.** Every task of every module of every customer (`modules/<module>/tasks/`, and
the customer's overrides and additions), called or not, is validated with its statements: the documents, bindings,
actions and roles they name, the inputs and outputs, the variables, the expressions and their types, the declared
`effect` against what the steps can do, `confirm="human"` where the effect is `deletes` or `external`, and `call`
cycles and depth (at most 5 calls deep). A task whose name is not its file name cannot be read. A Java task's class
must implement `TaskImplementation`; when it does not compile yet, its source must be in the metadata tree. The steps
are held to what the agent engine runs: a `zoomIn` into a grid or a list grid names its `row` and one into an
association does not; a `remove` names its `row` and is of a data grid, not a list grid; a widget handler that runs a
download, upload, BizPort, report, print or built-in action cannot be fired by a task; and a view that cannot be read
is a problem. A record a `new` or `add` made counts as `creates` when it is saved, however often; a `save`, `ok` or
`delete` in `onFailure` counts too, so a task whose `onFailure` deletes declares `deletes` with `confirm="human"`.
These checks run last, after the modules, documents and views have validated.

**A task is held to the agent view, too.** The engine refuses a binding that is on no widget of the agent view
(`notOnView`) on every run, so validation reports it first: a `set` needs an input widget for the field (one that only
a label or progress bar shows is read-only), or a bound column of the grid for a cell; a `get` needs an input widget,
or a label or progress bar; a lookup `find` needs an input widget; an association's `zoomIn` needs a lookup or a
`zoomIn` widget, and its `add` a lookup; a collection's `zoomIn`, `add`, `remove`, `select` and `forEach` need a data
grid or repeater of it. Whether a condition hides or disables the widget is still decided at run time. In a file task
with `confirm="none"`, an `action`, `save` or `ok` that meets a view's confirmation text needs `confirmed="true"`, as
no person answers it. A plain literal (no `{el:...}`) for a decimal, date, time, date-time, timestamp or geometry field
is accepted when the runner reads it (`22.50`, `2026-12-31`, `13:45:00`, `2026-12-31T13:45:00`, `POINT (1 2)`), and
an input's default is read by the same rules, so a decimal default with more places than its type keeps is now a
problem. An input or output bound to a `secret` attribute, or to one whose usage is `view`, is a problem (`hidden`).
No input, output or variable may be named `bean`, `user` or `stash`, or like an expression function such as
`newDateOnly`; the name is reported once, where it is declared.

**What you see.** Every problem of a customer is listed in one exception, one problem a line, rather than the first
only:

```
Customer demo has 2 problem(s) in its tasks and behaviour action files:
Task kitchensink.Approve steps[1].set@binding [binding] amount: kitchensink.Claim has no attribute amount
Action kitchensink.Claim.Recalculate statements[0].set@expression [expression] {el:bean.} is not valid: ...
```

Each line names the file, the path of the statement and attribute in it, the problem's code in brackets, and what is
wrong. At startup, `ValidateMetaDataJob` now validates every customer before it fails, and names each customer whose
metadata is not valid.

### Scopes after a save or a delete

This fixes a data security fault in every earlier version. It affects you if a document extends another with
the joined or single strategy, and a role has different scopes on the two.

**What changed.** The unique constraint and referential integrity checks of a save or a delete read every row
that they must, and then put back the document permission scope. For a document that extends another they now
put back the scope of the document at the top of the hierarchy, whose rows they are, as it is when the user is
set. They do so whether the check passes, fails or throws.

**Who must act.** An application whose code saves a bean of such a document, or deletes one that such a document
refers to, and then reads the document at the top in the same request or job. It now gets the rows in the scope
of the privilege on the document at the top. Where it should get others, give the privilege in the scope that it
needs, or elevate for that read with `withDocumentPermissionScopes` (see its Javadoc in
[`Persistence`](../skyve-core/src/main/java/org/skyve/persistence/Persistence.java)).

**A save inside an elevation puts the user's own scope back for the document of each bean saved**, whether or not it
extends another, until the elevation is over. A delete puts it back for the documents that refer to the one deleted. It always
did, and the document at the top of the hierarchy is now the one put back. So elevate for a read after the save, and not
around both.

### The conversation engine's endpoint is gone

Development builds of Skyve 12 had a `POST /conversation` endpoint, switched on by `conversation.engine` in
`skyve.json` and the `admin.ConversationEngine` role. It is gone: agents now drive views through the agent service's
conversation tools (below), and the endpoint, the setting and the role are removed. Nothing released had them. If
your project took them from a development build:

- remove the `ConversationServlet` entry from `web.xml` (a leftover entry fails deployment, as the class is gone), the
  `.requestMatchers("/conversation").authenticated()` line from your `SpringSecurityConfig`, the `conversation`
  block from `skyve.json` (it is ignored), and the `admin.adminRoles.conversationEngine.description` key from your
  i18n bundles;
- remove `admin.ConversationEngine` from any role list in a customer XML: a customer that names a role that no longer
  exists fails to load.

A user or group that was given the role keeps a row naming it. Sign-in skips a role name that no longer exists, so
the row is harmless (the role had no privileges), and an administrator can remove it in the user's or group's roles.
To remove every such row at once:

```sql
delete from ADM_SecurityUserRole where roleName = 'admin.ConversationEngine';
delete from ADM_SecurityGroupRole where roleName = 'admin.ConversationEngine';
```

### Task files and behaviour forEach

**Task files.** A module's agent tasks are XML files in `modules/<module>/tasks/<Name>.xml`, in the namespace
`http://www.skyve.org/xml/task` with the schema `schemas/task.xsd`. A customer overrides a module's task, or adds one,
in `customers/<customer>/modules/<module>/tasks/`; the override or addition is that customer's alone. The task's
`name` must be its file's name, or the task fails to load with "Task is defined with file name of ... but the name
attribute is ...". A required attribute cannot be blank (`binding=""` or `binding=" "` fails as a missing one does), a
`remove` needs both `binding` and `row`, and a task file that is not valid against the schema fails to load with every
problem listed by line and column. The repository loads, caches, reloads (in dev mode) and evicts tasks as it does
metadata actions, with the module. The new repository methods are `ProvidedRepository.getTaskNames` and `getTask`,
`OnDemandRepository.loadTask` and `taskLastModifiedMillis`, and `MutableRepository.putTask`. Each is a default method
that does the least it safely can: `getTaskNames` names no task, `getTask` and `loadTask` have none,
`taskLastModifiedMillis` is `Long.MIN_VALUE` so that dev mode never reloads one, and `putTask` throws
`UnsupportedOperationException` rather than lose the task. A repository that holds tasks overrides them, as Skyve's
own do. The kitchen-sink module's `tasks/` folder holds examples that between them use every statement.

**A `find`'s `<where>` values.** A `<where>` gives its column's value in its `expression` attribute, or as `<value>`
children: `<value expression="{el:...}"/>` for an expression, and `<value>text</value>` for a literal, which is never
evaluated; a `<where>` uses one or the other, not both. `null` and `notNull` take no value, `in` takes one or more (one
`<value>` per value, as an expression cannot build a list: the gate refuses list literals), and every other operator
exactly one. Each value is typed in the task mode and checked against the column's type, as a `set` is: a plain value
for a decimal, date or geometry column must read as one, and a plain `true` for a boolean column is refused as text. The
query tool still refuses more than 100 values for `in` when the task runs.

```xml
<find document="AgentFixtureCategory" variable="category">
	<where column="name" op="in">
		<value expression="{el:categoryName}"/>
		<value>Travel</value>
	</where>
</find>
```

**Behaviour `forEach`.** A metadata action (`behaviour.xsd`) can loop over a collection of the current bean:

```xml
<forEach binding="lines" var="line" max="100">
	<set binding="amount" expression="{el:line.price.multiply(newDecimal2(line.quantity))}"/>
</forEach>
```

- The body runs once for each element of a snapshot of the collection, so a body that adds or removes an element
  neither skips one nor runs one twice. Each element is the body's current bean, as a zoom makes it: the `set` above
  sets the line's `amount`.
- `var` (optional) names the element in the body's `{el:...}` expressions, beside `bean`, `user` and `stash`, which it
  cannot be. Nested loops see the names of the loops around them; the name is not defined after the loop, and a
  nested loop that reuses it hides the outer element only inside its own body.
- `max` defaults to 1,000. A collection with more elements fails the action with a `DomainException` before the body
  runs. A binding whose value is `null` (through an empty association) runs nothing; one that is not a collection, or
  holds something other than beans, fails with a `MetaDataException`, also before the body runs.
- `forEach` can go wherever the other statements can: in the action and in an `if`'s `then` and `else`. The fluent
  class is `FluentForEachStatement`.
- An action that uses `forEach` does not load on Skyve 10, and Skyve Flows' behaviour editor cannot edit it yet.

`StatementMetaData` gains `execute(StatementHost)`, which the shared statements (`if`, `set`, `forEach`) implement and
`execute(Bean)` runs against a `BeanHost`. A statement class of your own keeps working unchanged: the new method's
default runs its `execute(Bean)`.

### The agent service

An AI agent can act for a user, with the user's own permissions, through a token the user issues, over the Model Context
Protocol (MCP) at `POST /mcp`. With a `read` token it finds what the user can reach and reads the rows the user's lists
would show; with a `write` token it also works on records through their views, as the user would in a browser: it opens
a record, reads and fills in its view, runs the view's actions, saves and deletes. It is **off by default**; nothing
changes until a customer lists `<agentRoles>`. The `/mcp` servlet is deployed in every Skyve 12 application on purpose,
so a customer switches agents on with its own XML alone; until then it refuses every token.

**What an agent can do.** Every tool runs as the token's user, with the user's roles, menus and data scope, never
more. Four tools read, with any token:

- `describeSystem`: the modules the user can reach, each with the lists its menu offers (queries, document lists
  and list models), the edit items it offers (`edits`: each document a menu item opens, listed when `open` would
  open it, as `open` checks, whether or not the user can read the document), and the documents the user can read.
  Agents are told to start here.
- `describeDocument`: one document the user can read: its attributes with Skyve's type names, enum values,
  associations, and the queries over it that the user can reach.
- `searchMetadata`: text search over the names, titles and descriptions of what the first two show.
- `query`: a page of rows of a list the user can reach, with filters and sorts, as the user's list shows them: a
  query, a document's default list, or a document's list model named as a menu names it (`document` and `model`),
  which the user reaches as a browser's menu list does (a list item of the module's menu, the model's access in the
  agent UX/UI, and read on the model's document). A model that only a view's list grid shows is read with `rows` in
  a conversation of that view. Values are written as the conversation engine writes them (`AgentValues`): a decimal at its
  type's scale (`20.00`), a date as `2026-12-09`, an enumeration as its code and an association as the related
  record's id. A date filter value on a date-time or timestamp column compares with that whole day, as both
  browsers' list grids filter a date-time shown as a date (`notEquals` is outside the day, or no value). A
  `notEquals` term lists the rows with no value too, as a negated filter does in both browsers' list grids; add a
  `notNull` term for the rows with a value alone. The `query` and `rows` descriptions, and their filter's operator,
  tell the agent so.

A document or list the user cannot see is answered as one that does not exist. A read changes no data: its
request ends in a rollback.

Nineteen more tools work on records, with a `write` token only (a `read` token does not list them, and calling one
answers "Unknown tool"). Each works through the record's view, which is the guard: an agent sees and changes only
what the view shows the user and lets the user change, and runs only the actions the view offers.

- `open`: a record of a document, new or by its id, in its edit view. It starts a conversation, whose id `c` the
  agent passes to every call on it, and answers an observation: the view's title, its fields (each with its label,
  help, the titles of the tabs and bordered forms around it, its value, whether it is required or disabled, a combo's
  or radio group's options, a lookup's description of its value), its visible tabs (each with its title, the tabs
  and titled boxes around it and `disabled: true` when it, its tab pane or a tab around it is disabled; a hidden tab
  is left out) and
  the view's actions, each with its label and the view's confirmation text. An action the view shows but disables (a toolbar action, or a button in a form or tab,
  that is disabled) is listed with `disabled: true`, as a disabled field is, and running it (or `zoomOut` of a disabled
  ZoomOut) is refused `disabled`; an action the view hides, or one the user's role may not run (as the browsers show
  no button for it), is not listed, and running the latter is refused `security`. Cancel is never listed disabled, as
  `cancel` always runs: it is the agent's way out of a conversation.
- `observe`, `get`: the observation again; one field's value.
- `set`: one field, or several in order in one call (up to 50), each as the user would set it, with its change
  handlers and rerenders. A value the widget would not offer (a combo's or lookup's), a field the view hides or
  disables, or a number outside a spinner's range is refused; if one value of a call is refused, none of the call is
  kept. A cell of an inline data grid is set with the grid's binding and the row's id (`grid` and `row`) beside the
  column's binding, by a user who may update the row's document, as SmartClient's grid requires.
- `find`: the records a lookup would offer for a search text, a page at a time, as the lookup's own list (its filter
  parameters included) shows them. The text is matched as PrimeFaces' lookup matches it, so case matters where the
  database compares text with case (H2 and PostgreSQL). `set` of a lookup takes one of their ids.
- `action`: a view action, as its button would run it. `action`, `save`, `ok` and `delete` refuse an action the view
  does not offer (`actionNotOffered`) or shows disabled (`disabled`) before anything runs.
- `save`, which also needs `confirmed: true` when the view gives Save a confirm text; `ok`, which saves as the view's
  OK does (its bizlet's `preExecute(OK)`) and ends the conversation, answering the saved record's id; `cancel`, which
  ends the conversation and discards what was not saved; `delete`.
- Grids: the observation lists the view's data grids, data repeaters, list grids, list repeaters and tree grids
  (`grids`), each with its columns (a combo's or radio group's column with a constant or variant domain lists its
  options, as a field does), at most 50 of its rows (each row's id, typed values, and whether it may be zoomed into or
  removed) and what it offers. `rows` reads more of a grid's rows (up to 200 a call), and a list grid's rows filtered
  and sorted on its filterable and sortable columns; the list's own parameters come from the record, never from the
  agent. A list whose model has no filter (admin's backups) cannot be filtered (`badRequest`), and a row of it is
  looked for in its first 10,000 rows only. `add` adds a row to a data grid (with the row bizlet's `preExecute(Add)`; a grid's added handlers
  are not run, as no browser runs them) and zooms into it unless the grid is inline; `remove` removes a row, for a user
  who may delete the row's document, as both browsers require, or the data grid row zoomed into when it is not yet
  saved or the user may delete it (as SmartClient's zoomed-in view offers Remove), running the
  bizlet's `preExecute(Remove)` and the grid's removed handlers; an association zoomed into is cleared by setting its
  field to null, never removed; `select` selects a row,
  setting the grid's selected id binding and running its selected handlers, and with no row deselects, as the
  grids' Deselect (or a click on the selected row) does: the binding is cleared and the selected handlers run again
  (a grid whose binding is already empty has nothing selected, so nothing runs). A list grid's zoom and add open its
  record in a new conversation, whose observation names the one it came from (`openedFrom`), or in the same
  conversation when the grid continues it, once the record's changes are saved: with unsaved changes they are
  refused `disabled`, as SmartClient refuses, since saving the opened record would save them too. Cancelling or
  deleting a record opened that way discards its changes and everything it reached, which a later save of the record
  below does not write: the record below is read again from the database (a cancel or delete that would lose a change
  below that the record did not make is refused `unsupported`; a record below deleted meanwhile, or that the user may
  no longer read, ends the conversation). The record below keeps only what the database holds: a value it held only in
  memory (a non-persistent or untracked attribute, or one its bizlet's `preExecute(Edit)` set) is gone, where
  SmartClient keeps it. Any delete clears the conversation's persistence first, as both browsers do, so it never writes another
  record's unsaved change. A zoom or add whose
  zoom out would run a `never` action is refused `notForAgents` up front, as the agent could not leave it.
- Zoom: `zoomIn` zooms into a data grid's row (with `preExecute(Edit)`), a lookup's record with its Edit (for a user
  who may update it), or a `zoomIn` widget's record; `add` of a lookup makes a new record with its New, attached to
  the lookup. The observation then shows the zoomed-in record's view, with the path from the record (`zoom`), and the
  other tools work there. `zoomOut` runs the bizlet's `preExecute(ZoomOut)`, validates the zoomed-in record (refused
  `invalid` with its messages, still zoomed in), and runs the grid's edited handlers, or the lookup's edited or added
  handlers. Below the record, `save`, `ok` and `delete` are refused `zoomedIn`; at the record `zoomOut` is refused
  `notZoomedIn`. An empty association cannot be zoomed into.
- Files: the observation shows a content or image field's file as its name, media type and size (never its bytes), or
  null when it has none; a file the user may not access (`canAccessContent`) is shown without a value, and `get` refuses
  it `security`. `attach` puts a file (its name, media type and the bytes in base64) into a content field the view shows
  enabled. First the user's access to the field's content and `canAccessContent`, as the browser's upload checks them
  (no right to save the record is needed, as the browser's upload needs none: a file may be put against a record the
  user cannot save and then set on one that is saved); then the same checks as the browser's upload: the size limit,
  the file-name whitelist and, for an image or video field, the media kind, of the category the browser's upload page
  would open with for the widget (`UPLOADS_IMAGE_*` for an image field, say). Too
  large is refused `tooLarge`, a name or media type not allowed (or holding a control character) `badRequest`, an image
  field given a file that is not an image `typeMismatch`; nothing is stored then. The file is stored and the field set
  as a `set` sets it, with its handlers. A call refused after the file is stored (a handler's validation, a question for
  the person) leaves a file no record points to, which Skyve's content clean-up removes later, as it does for a browser
  upload that is never saved. `set` of a content field takes only null, to clear it. `download` answers a content
  field's file, up to 1 MiB: a PNG, JPEG, GIF or WebP image whose bytes are that image as an image, a text, JSON, XML or
  CSV file in UTF-8 as text, and any other file as bytes; for a user with access to the field's content and the file
  (`UserAccess.content` in the `agent` UX/UI,
  and `canAccessContent`; unlike the content servlet, a user who may search content is not let
  through without access to the field). A signature (`contentSignature`) is refused `notForAgents`, to attach and to
  clear: only a person signs. A content field marked `editable="false"` is now disabled for agents, as both browsers
  render it.

Values are written as `query` writes them. A conversation keeps the record's unsaved changes between calls, as a
browser's does; work that application code does during a call (a bizlet that saves another record, say) is committed
with the call, as it is for a browser. A refused call changes nothing in the conversation, with two exceptions: a delete
held for the person keeps its question (below), and what application code had already kept with
`cacheConversationAndCycleTransaction()` stays kept, as in a browser. Saves and deletes run the document's bizlet and
validation as in the browser; Skyve's validation messages come back as the refusal `invalid`.

An agent works in the `agent` UX/UI, which admin's router declares and no person is ever put in: it sees the generic
view (or an application's own `views/agent/` view), and reaches a menu item only when its `<uxui>` list names `agent`
or it has no list; see [The agent UX/UI](#the-agent-uxui). An agent never sees or sets an attribute marked `secret`
(such as a password), which is answered as a field the view does not show, nor a grid column bound to one, and cannot
open `admin.AgentToken`. The view's client-only event actions run as SmartClient runs them; see
[Client-only event actions for agents](#client-only-event-actions-for-agents). Background tasks, download, upload,
BizPort export and import, report and print actions and a list grid's remove are not available to agents yet: they are
refused, by name and also when a field's or grid's handler would run one, and the agent is told what it is (as
"Download1 is a download action, which agents cannot run yet: nothing ran").

**Confirmations.** An action or a save whose view asks the user to confirm it (`confirm="..."`, which the observation
shows with the action) is refused `confirmationRequired`, with the text, until the agent calls it again with `confirmed:
true`, having asked its user or read the text itself; a delete likewise, with the browser's text ("Do you want to delete
this ...?") unless the view gives its own. **Only a delete and an action whose agent policy is `human` wait for a
person**, and an action whose policy is `never` is refused `notForAgents` wherever the agent reaches it (a button,
a field's or grid's server handler); see [Tagging actions for agents](#tagging-actions-for-agents). Every other action
runs on the agent's `confirmed: true` alone. A delete, or a call that reaches a `human` action (its button, or a `set`,
`select`, `remove` or `zoomOut` whose handlers run it), needs the person, not the agent: it is refused
`humanConfirmationRequired` and nothing of the call is kept, so that the person does it in Skyve, unless the agent's MCP
client can ask the person. The person is asked "Run <action>?" with the action's question: by default its `confirm`
text; a view action can give the person's question its own text, which may name what the action will do to the record,
in an `agentConfirm` property (`<properties><c:property key="agentConfirm">i18n key or text</c:property></properties>`),
formatted against the record when every `{binding}` in it is one an agent may see (not `secret`, not view-only), else
the `confirm` text is asked. The browsers never show `agentConfirm`, and show `confirm` as it is, without formatting a
`{binding}`, so keep `confirm` free of them. A record changed or deleted elsewhere since the conversation read it is refused `invalid` at
the agent's delete, before anyone is asked. A client of MCP revision 2026-07-28 that declares form elicitation is asked
instead (`input_required`, with a form whose message names the operation, such as "Run Send Now?", and one yes-or-no
question naming the record), and the call runs again when the person accepts with yes; if the record has changed since
they were asked, it is refused `invalid` then. The answer is for that call only: the same tool with the same arguments,
on the conversation as the person saw it (any change the agent makes to the conversation in between withdraws the
question). The client's retry must carry the refused call's arguments, `confirmed: true` included, as MCP clients do.
The question is for the token that asked, for 5 minutes, and is used up by the first accepted answer, whatever the call
then answers (a retry of a delete without `confirmed: true` uses it up and deletes nothing). A decline answers
`humanDeclined` and changes nothing, but does not withdraw the question: it can still be accepted for the rest of its 5
minutes. **Form elicitation is not proof of a person**: the MCP client relays the answer, and a client could answer by
itself. It guards against a model's mistake or a prompt injection, not against a client that lies; a token is only as
trustworthy as the client its user gives it to.

**Questions.** A bizlet or action that asks with `EXT.getDialogs().ask(...)` or `confirm(...)` (as the kitchen sink's
Dialogs Fixture does) asks the agent as it asks a browser's user. `set`, `action`, `save`, `ok`, `delete`, `add`,
`remove`, `select` and `zoomOut` can ask, as SmartClient's requests can; `open`, `zoomIn` and reads cannot (a form load
cannot ask in either browser). The call that asks stops at the question and is rolled back: no later handler runs,
what the code did in the database before it asked is not kept, and its `addAfterCommit` work is dropped and runs once,
after the answer. Work it started outside the transaction before it asked (`EXT.runAsync`, mail sent asynchronously,
calls to other systems, content stored) is not undone and runs again when the answer replays the call, as it does when
a browser resends its request. The call is refused `questionPending` with the question (`pendingQuestion`: its id,
the record's title, the question's title and message as text, its buttons, and which of them end the call), which
`observe` also shows while it waits. Until it is answered or the conversation cancelled, every call that would change
the conversation is refused `questionPending`; `observe`, `get`, `find`, `rows` and `download` work. The agent answers
with `answer` (the conversation, the question's id and a button's code), having asked its user: the call that asked runs
again with every answer so far, from the conversation as it was, as a browser resends its request; a call that asks
again (Ask Twice) is refused with its next question. A button that ends the call (Cancel, when the question says so)
runs nothing. A client of MCP revision 2026-07-28 that declares form elicitation asks the person instead
(`input_required`, a form with the question as its message and one choice of the buttons that go on, titled with the
record); the person's choice runs the call again, and a decline or cancel answers `humanDeclined` and runs nothing. An
answer is for that conversation's question only, from the token that asked, on the record as it was asked, for 5
minutes, once; otherwise it is refused `confirmationExpired` and the agent calls again to be asked again. A delete or
`human` action that also asks is confirmed by the person first, and then asks; the person is not asked to confirm it
again. A question where a browser could not ask (in `newInstance`, `postRender`, an option list, or after
`cacheConversationAndCycleTransaction()`) fails the call, as it does in a browser; what the application committed
itself by then stays committed. Likewise an action tagged `human` that the call reaches only after
`cacheConversationAndCycleTransaction()` fails the call rather than being held for the person. A waiting question
keeps the arguments of the call that asked, to run it again: an `attach` whose field's handler asked would keep its
file in the conversation's cache until the question is answered, cancelled or expires (content widgets take no
handlers in today's metadata, so none can ask yet). As for confirmations, form elicitation is not proof that a person answered: the agent
can answer any waiting question with `answer`, so a question is the application's way to ask, not a guard against the
agent (tag an action `human` for that).

**Conversations.** An agent's conversations are kept in the `agentConversations` cache (below), each owned by the token
that opened it: another token, even of the same user, is told the conversation has ended. A token keeps at most 20 open
conversations; opening another forgets the oldest, which then answers `conversationEnded`, as a conversation idle for
longer than the cache keeps it does. An agent should `cancel` what it no longer needs. A conversation answers one
request at a time; a second at the same moment is refused `busy`. No agent conversation is ever in the browser's
conversations cache, and no HTTP session is made. Which conversations each token has open is kept in the node's memory,
and a restart forgets it; with Skyve's settings the cache is on the heap, so a restart ends every agent conversation,
and an agent opens the record again. Every agent request holds one database connection while its tool runs: a
conversation tool ends the request's own transaction first and runs on the conversation's. Authenticating a token writes
its last use, at most every 5 minutes, briefly on a second connection. Size the connection pool for the agent requests
you expect at once, on top of the browser's.

**Limits.** By default a user's agents may make 120 requests a minute, all of the user's tokens together, of any kind (a tool call,
a tool list, a ping), on each server; more are refused with status 429 and `Retry-After`, the seconds until the minute
is over (a JSON-RPC error with the code `rateLimited` and `retryAfterSeconds`). Set the number in `skyve.json`'s
optional `agent` block (Skyve's sample has it):

```json
"agent": {
	"requestsPerMinute": 120
},
```

It must be at least 1, or startup fails; a missing block or setting keeps 120. A remote address that fails
authentication 20 times in a minute (no bearer token, a token that is unknown, expired or revoked, or a user who may not
use agents or must change their password) is refused with status 429 and `Retry-After` until the minute is over, before
its token is looked up, whatever token it sends. It keeps at most 50,000 addresses at once (while it is full, a new
address is not counted until older addresses' minutes end), and it cannot stop an attacker with many addresses: the
token's randomness is what stops guessing, and the count spares the database. Both counts are kept in memory per node,
so in a cluster each node counts apart. Behind a proxy or load balancer the remote address is the proxy's, unless the
servlet container is set to trust forwarding headers (for WildFly, `proxy-address-forwarding="true"` on the HTTP
listener, set only when every request comes through a proxy you trust): otherwise one client's failures throttle every
client behind that proxy. Each call is logged at `INFO` (tool, token, user, document or list, conversation, rows and
time), never with its values. An agent's request is not a sign in, so it writes no Sign In History row (admin's
`UserLoginRecord`, which `SecurityListener` writes for a Spring Security sign in, as a browser's); the token's last use is
written on the token instead.

The token is checked before the request's body is read, so a request without a good token is answered without its
body being read; such refusals (401, 403, 429) carry no JSON-RPC id. A request with a `read` token may be at most
64 KiB, and one with a `write` token as large as a file at `UPLOADS_CONTENT_MAXIMUM_SIZE_IN_MB` in base64, plus
64 KiB (14,920,365 bytes with the default 10 MB); a larger request is answered status 400 "The request is larger than
N bytes", unread when its `Content-Length` says so. A file larger than the content limit, such as a video within a
larger `UPLOADS_VIDEO_MAXIMUM_SIZE_IN_MB`, cannot be attached by an agent. A malformed request with a good token counts
toward its user's rate limit.

The application server's own limit on a request comes first. WildFly's HTTP listener refuses a body over its
`max-post-size`, 10,485,760 bytes by default, with an HTML status 413 before Skyve reads it, so with the defaults an
agent can attach a file of at most about 7.8 MB (base64 adds a third). To let agents attach files up to
`UPLOADS_CONTENT_MAXIMUM_SIZE_IN_MB`, raise it to at least the write limit above, for the default 10 MB with the
WildFly CLI:

```
/subsystem=undertow/server=default-server/http-listener=default:write-attribute(name=max-post-size,value=15000000)
reload
```

and the same for `https-listener=https` if agents connect over it. The setting is the listener's, not `/mcp`'s: it
raises the limit for every request on that listener. It already limits browser uploads: an upload page posts a
multipart request to the Faces servlet, whose `@MultipartConfig` sets no request size, so Undertow keeps the
listener's `max-post-size` for it, and with the default an upload larger than about 10 MB is refused with a 413 whatever
the `UPLOADS_*_MAXIMUM_SIZE_IN_MB` limits allow. A proxy in front of WildFly has a limit of its own (nginx's
`client_max_body_size`, say), and can hold the paths other than `/mcp` to a smaller one.

**Tokens.** A user needs two things to use an agent: a role that the customer lists in `<agentRoles>`, and the privilege
to issue tokens, which in Skyve's metadata is `admin.AgentUser` (any role with create and the Issue action on
`admin.AgentToken` would do). Skyve's `demo` customer lists `admin.AgentUser`, so there one role gives both. A user who
has only a listed role sees no "Agent Tokens" menu item and cannot issue. The user opens "Agent Tokens" in the admin
menu, adds one, names it for the agent, chooses its lifetime (1 to 90 days, 30 by default) and its scope ("Read", the
default, or "Read and write", which a saved token cannot change), and presses Issue. The token (`skyve_` and 43 more
characters) is shown once, in the message; only its SHA-256 hash is stored. A user holds at most 10 unexpired tokens,
lists only their own and revokes one by deleting it. A security administrator lists and deletes every token of the
customer. Issuing and revoking are audited and written to the security log, and the list shows when each token was last
used (recorded at most every 5 minutes). A token stops working when it expires or is deleted, or when its user is
deleted, made inactive, is the public user, or holds no role in `<agentRoles>` any more: the next request is refused.
Changing or resetting a user's password revokes all of that user's tokens. A user who must change their password is
refused (403) until they have changed it in Skyve.

**Backups.** A backup carries `ADM_AgentToken` with the rest of the data, so restoring a production backup to a test
or development server brings live tokens with it. After such a restore, delete every `ADM_AgentToken` row.

**The role.** `admin.AgentUser` is new. Its only privileges are over the user's own tokens (`CR_DU` on
`admin.AgentToken`, with the Issue action), and it is what Skyve's `demo` customer lists. What an agent can read
comes from the user's other roles. `SecurityAdministrator` gains `_R_DC` on `admin.AgentToken` and the "Agent
Tokens" menu item. A user with both holds `CR_DC`, a new `DocumentPermission` (create, read and delete in the
customer), so a project that keeps a copy of `module.xsd` needs the new one.

**Who acted, in the audit.** `admin.Audit` has four new nullable attributes: `actedBy`, who acted for the user named in
`userName` (such as `agent token Claude Desktop (3f9c1a2b)`); `actionName`, what the agent ran (the action's class name,
`Save` for a save or an OK, or `Delete`); `conversationId`, the agent's conversation; and `taskRun`, the agent task run
that made the change (the run's id, then the key of its outermost task), so that a run's rows can be found together. An
agent's change fills `actedBy` and `conversationId`, and `actionName` unless application code changed the data while
opening a record or during a `set` whose change handlers run no action (only rerenders), which leaves it null; a bizlet
that elevates with `new SuperUser(user)` keeps `actedBy`. `taskRun` is filled on the rows written by an operation of an
agent's call that a task run made (the operations that fill `conversationId`), whichever of the agent's conversations
the call is on, and is null on every other row. The audit list and the archived audit list show "Acted By"; the default
audit view shows it under the user, and the desktop view, which has no user row, after the description; both views show
the action, the conversation and the task run after it. Existing audit rows, and every change a user makes in a browser,
leave them null; archived audit lines read back with nulls, and older backups restore into the new columns. A project
that overrides `qAudits` keeps its own columns. With `ddlSync` on they are added at startup. Without it, add them before
you start; without them every audited save fails. Check the type of `ADM_Audit.userName` in your database and use the
same one (for example `nvarchar` on SQL Server):

```sql
alter table ADM_Audit add actedBy varchar(254);
alter table ADM_Audit add actionName varchar(128);
alter table ADM_Audit add conversationId varchar(36);
alter table ADM_Audit add taskRun varchar(254);
```

PostgreSQL, SQL Server, H2 and MySQL 8.0.12 or later change only the table's definition. MySQL 5.7 (and 8.0 before
8.0.12) rebuilds `ADM_Audit` for each `alter table`, which takes a while on a large table and needs about twice its
disk space until it is done. There, add the four in one statement, so that it rebuilds the table once:

```sql
alter table ADM_Audit add actedBy varchar(254), add actionName varchar(128), add conversationId varchar(36),
	add taskRun varchar(254);
```

With `ddlSync` on, Hibernate adds each column with its own `alter table`, so MySQL 5.7 rebuilds the table four times:
on a large `ADM_Audit`, run the single statement above before you start.

**The table.** `admin.AgentToken` is a new document with the table `ADM_AgentToken`. Generate the domain after
assembling. With `ddlSync` on it is made at startup. Otherwise create it before you start, as the generated
`admin_orm.hbm.xml` describes it; without it no token can be issued or used, and the admin menu's "Agent Tokens"
fails. In PostgreSQL (other databases use their own types for the same lengths):

```sql
create table ADM_AgentToken (
	bizId varchar(36) not null primary key,
	bizVersion integer not null,
	bizLock varchar(271) not null,
	bizKey varchar(1024) not null,
	bizCustomer varchar(50) not null,
	bizFlagComment varchar(1024),
	bizDataGroupId varchar(36),
	bizUserId varchar(36) not null,
	user_id varchar(36),
	name varchar(100),
	tokenHash varchar(64),
	scope varchar(5),
	issued timestamp,
	expires timestamp,
	lastUsed timestamp
);
alter table ADM_AgentToken add constraint FK_ADM_AgentToken_user foreign key (user_id) references ADM_SecurityUser;
create index IDX_ADM_AgentToken_tokenHash on ADM_AgentToken (tokenHash);
```

On MySQL the index is named `IDX_tokenHash`. An application with an `admin.AgentUser` role or `AgentToken` document
of its own renames its own. A database made by a development build of Skyve 12 has `scope varchar(4)`, too short for
`write`; with `ddlSync` on it is widened at startup, otherwise widen it before you start:

```sql
-- PostgreSQL
alter table ADM_AgentToken alter column scope type varchar(5);
-- MySQL
alter table ADM_AgentToken modify column scope varchar(5);
-- SQL Server (nvarchar(5) if the column is nvarchar, so that its type is kept)
alter table ADM_AgentToken alter column scope varchar(5);
-- H2
alter table ADM_AgentToken alter column scope varchar(5);
```

#### Tagging actions for agents

`org.skyve.metadata.controller.AgentPolicy` (new) is what an agent may do with a server-side action: `allow` (the
default), `human` or `never`. A Java action returns it from `ServerSideAction.getAgentPolicy()` (new, a default method
returning `allow`); return a constant, as the agent service asks before a person confirms a call and again when the
action runs:

```java
public class SendNow implements ServerSideAction<Communication> {
	...
	@Override
	public @Nonnull AgentPolicy getAgentPolicy() {
		return AgentPolicy.human; // an agent may run it only once a person confirms it
	}
}
```

A metadata action (a behaviour `<action>` in the document's `actions` folder) declares it in the new optional
`agentPolicy` attribute of its root, `allow`, `human` or `never`; absent means `allow`. Its `invoke` and
`invokeStatic` statements can call any Java, so give one that does more than change its own record a policy:

```xml
<action name="PurgeOldRows" agentPolicy="never"
		xmlns="http://www.skyve.org/xml/behaviour" ...>
	<invokeStatic className="..." method="purge" />
</action>
```

An `allow` action runs as any other: when the view offers it to the user, on the agent's `confirmed: true` if the
view asks for a confirmation. The policy is checked wherever an agent can reach the action: its button or link
(`action`), a field's `server` event action during `set`, and a grid's or lookup's handlers during `select`,
`remove` and `zoomOut`. A `never` action is refused `notForAgents` before any handler or action of the call runs (an action the
view declares is refused so even where the view does not offer it), checked across every handler the call reaches
before any `human` action is asked about; so too a handler's action the user may not run, refused `security`, so that
the person is never asked about it. A `human` action holds the whole call for the person's confirmation (see
Confirmations above) before any of the call's handlers or actions runs, and the person is asked about the record the action runs
on, as the agent has changed it (for a `set`, with the call's own values set, none of their handlers run, so that a
value the call would refuse refuses it first; for a `zoomOut` or a zoomed-in `remove`, the record below the row or
record zoomed into), with how many times the call runs it when more than once ("Run Human Action (3 times)?"); once confirmed, the same call runs again with that action
allowed that many times, and another `human` action it then reaches, or a further run, is asked about in turn. An observation
lists each action the view offers with its `policy` (`"human"` or `"never"`; absent when `allow`), so the agent can
tell its user that a person will be asked, or that the button is there for the user alone. The engine reads the policy
from the action the customer resolves, so it covers every view and handler that reaches the action; a customer
override that extends the module's action class inherits its policy unless it overrides `getAgentPolicy()`, and an
override that does not extend it must declare its own.

Give your application's destructive or externally visible actions a policy (bulk deletes, sending mail or SMS,
payments, schema or configuration changes): `never` for what an agent must not do even with a person's confirmation,
`human` for what needs one. Skyve's admin module declares these (its one metadata action, Communication
BatchSelected, is `allow`):

- `never`: DataMaintenance Truncate, TruncateAuditLog, Drop, Create and Sync; ControlPanel DeleteTestData,
  GenerateTestData, SwapCustomer, ExecuteQuery and ExecuteSAIL; Startup SaveChanges; ReportDataset TestQuery;
  DocumentCreator Submit; AgentToken Issue; Tag BulkDocumentAction. They change the schema, wipe data, swap the
  customer, run raw queries or scripts, rewrite the server's configuration or metadata, mint agent tokens, or run
  any document's action in bulk without that action's own policy.
- `human`: DataMaintenance Restore, DeleteBackup, Backup, DropIndexing, Reindex, ReindexData, ReindexContent,
  RefreshDocumentTuples and CollectContentGarbage; Communication SendNow, TestSend, CreateFiles and DeleteBatch;
  UserList InviteUsers and CreateUsers; User ResendActivation, SignOutEverywhere and GeneratePassword;
  SelfRegistration ResendActivation and Register; ChangePassword MakePasswordChange; Job CancelJob and RerunJob; Jobs
  DeleteCompletedJobs; MonitoringDashboard Purge; ControlPanel EvictFromCache, EvictSelectedCache and
  StopOrStartSelectedCache; Tag Clear, TagAll and PerformCombination; Configuration SendMail; JobSchedule RunJobNow;
  UserAccount SignOutOtherSessions; ImportExport RunImport. They delete or rebuild data or indexes, send mail, end
  sessions, create users, change passwords, or act in bulk.

What an agent sees of a view, grids included, follows the view as the user is shown it: every condition is evaluated
against the record the view is shown for (a zoomed-in row's own record when zoomed in), and a grid's conditions
against the record that owns the grid, never the row, as both renderers do. A data grid offers add, zoom and remove
unless it is `editable="false"`, the operation's `show...` is false or its disable condition is true; its cells can be
set only in an `inline` grid, through a column that is not `editable="false"` and whose widget is not disabled. A
disabled grid offers nothing, zoom included (SmartClient alone lets a user zoom into a disabled grid's row), and data
and list repeaters are read-only. A lookup's Edit and New are offered when the lookup is visible, enabled, not
`editable="false"` and the button is not disabled; a `zoomIn` when it is visible, enabled and has a record. List
widgets are named by their query (or model), with `#2` for a second one on the same query in a view; data widgets by
their binding.

#### The agent UX/UI

Agents have a UX/UI of their own, `agent` (`UxUi.AGENT_NAME`). Admin's `router.xml` declares it, with one route to the
external home page for the admin module, so that `generateDomain` validates `views/agent/` views and the access
processor works out each menu item's and view's accesses for it; no selector ever chooses it for a person
(`DefaultUxUiSelector` neither selects, emulates nor offers it, and the router's direct paths never name it). Every
access check of the agent service is made in it (`User.canAccess(access, UxUi.AGENT_NAME)`): opening a record,
describing a document, and listing a query or a document's default list. A menu item, or a role's access, with a
`<uxui>` list reaches agents only when the list names `agent`; one with no list reaches every UX/UI. A module in which
an agent can neither open nor list anything is left out of `describeSystem` and `searchMetadata`.

Admin's menu names `agent` wherever it names `external`: Data Groups, Security Log, Mail Log, Document Creator,
Reports, Audits and System Dashboard. Its desktop-only items stay the person's: Tags, Snapshots, Report Manager,
Report Designer, Report Schedules, User Hits and Heap Dumps. A list that a reached document's view shows (the
Snapshots view's `qSnapshots`, say) is processed for every UX/UI, as for `external`, so an agent can still list it.

An item of your own that lists its UX/UIs needs `agent` added for agents to reach it. For example, a "Staff
Locations" map item and an "Offices" list item:

```xml
<map name="Staff Locations" document="Staff" geometryBinding="location">
	<uxui name="desktop" />
	<role name="StaffMember" />
</map>
<list name="Offices" document="Office">
	<uxui name="desktop" />
	<uxui name="external" />
	<uxui name="agent" />
	<role name="StaffMember" />
</list>
```

The map stays the person's (agents have no map); the agent lists, reads and opens offices.

#### Client-only event actions for agents

A view's `setDisabled`, `setInvisible`, `toggleDisabled` and `toggleVisibility` event actions run in SmartClient only,
changing what the page shows until the server next answers the view. The agent service runs them as SmartClient does,
where it refused them before (`clientOnlyHandler` is gone):

- a handler's client-only actions change the view the agent observes: a field they hide leaves the observation (and
  is refused to `set` or `get` as `invisible`), one they disable is refused as `disabled`, and one they show or enable
  can be read and set whatever its own condition, as SmartClient's server sends and takes every client-only action's
  target; the observation lists what they changed under `clientOverrides`
  (`[{"binding": "...", "disabled": true, "invisible": false}]`, each state only when an action set it), and leaves
  the key out when nothing is changed;
- a `<server>` handler on a widget that only such an action shows is refused `actionNotOffered`, as SmartClient's
  server refuses it (the view offers no trigger for it);
- a condition they read is taken as it was at the view's last server answer, not as the record is now, as in the
  browser (a value set since, with no rerender, does not count yet);
- a toggle flips what the widget shows now, whatever set it;
- the next server answer to the view forgets what they did: a rerender or server event action, an action, a save,
  an inline grid's add, a zoom in from the view or a zoom out back to it (and so an answered question, which runs its
  call again), as SmartClient applies the server's answer to the whole page; a call that asks a question keeps
  nothing, this included, until it is answered. A row's Remove from its zoom, a grid's remove, a select or set whose handlers are client-only,
  and a list grid's record opened in the conversation (and its OK, Cancel or delete) leave it;
- each zoomed-in view keeps its own, and a list whose handlers end in a rerender or server action skips them, as the
  answer would undo them at once; that server action's agent policy is checked as before.

SmartClient never runs a data grid's added handlers, and runs a lookup's edited and added handlers only for the zoom
out's answer to undo; the agent service does the same.

#### Memberships, geometry and display widgets for agents

- A `listMembership` or `checkMembership` is set with `members`, a list of bizIds, in place of `value`
  (`{"binding": "roles", "members": ["...", "..."]}`, at most 500): each must already be a member or be one of the
  widget's candidates (the collection's domain values, as the browser lists them), else the call is refused
  `notOffered`; an empty list removes every member. A new member needs read access to the members' document, as a
  lookup's value does (`security`). An ordered collection takes the order given; an unordered one keeps its members
  where they are and adds the new ones. The observation's field lists the `members` and the candidates as `options`
  (none when the user cannot read them); `get` of a collection is refused, pointing at the observation.
- A geometry is set and read as WKT (`"POINT (1 2)"`), through the attribute's converter; malformed WKT is refused
  `typeMismatch`.
- The observation's `display` lists the view's visible blurbs, labels, links and progress bars, in view order, as
  plain text: `{"kind": "blurb", "text": "...", "group": ["..."]}`, with `binding` for a bound label or progress bar,
  whose text is its value as the browser shows it. They are read-only: `set` of a progress bar's binding is refused
  `disabled`. A label for a field, and a display widget in a data grid's column, are not listed.

#### The agent conversations cache (required)

Every application's `skyve.json` must add a `state.agentConversations` section, whether or not it uses agents:
without it, startup fails with "Property state.agentConversations does not exist in the JSON configuration." Add it
after `state.conversations`, with the same keys; Skyve's own files hold agents' conversations on the heap only, for
30 minutes idle, as suits an agent's short jobs:

```json
		// Agent conversation cache settings: the conversations agents drive through the agent service (required)
		"agentConversations": {
			// Max agent conversations allowed in heap memory before being moved off-heap or to disk
			"heapSizeEntries": 1000,
			// Max off-heap memory size - 0 indicates no usage
			"offHeapSizeMB": 0,
			// Max disk size - 0 indicates no usage
			"diskSizeGB": 0,
			// Number of minutes to wait until expiring an agent conversation from the cache
			"expiryTimeMinutes": 30
		},
```

The job that evicts expired conversations evicts expired agent conversations too. The 1,000 entries above are full
when five users each hold 10 tokens with 20 open conversations; past that the cache evicts other conversations, which
then answer `conversationEnded`. Size `heapSizeEntries` (or the off-heap and disk tiers) for the agents you expect.

#### Lists and typed values in SAIL scripts run by the agent engine

- **SAIL list steps through the engine.** `SailEngineExecutor` runs `listGridFilter`, `listGridClearFilter`,
  `listGridSort`, `listGridTool` and `captureCell` of a list, through `query` for a list view and `rows` for a list
  grid on an edit view, and keeps each list's filter and sort for its later reads, as a browser's list keeps them
  (see "Filtering lists" in `docs/sail.md`), including `notEquals` on a date time shown as a date, a list grid's
  Deselect on an edit view (`listGridTool clearSelection`, through `select` with no row) and a menu's list of a list
  model (through `query` with its document and model).
- **Typed values.** A number typed into a field is stored as the field shows it (2.345 in a two decimal places
  field is 2.35), as both browsers store it once the form is saved again; a list filter compares the number as
  typed.

#### Switching agents on

1. Take the agent service's files, if your project keeps its own copies (`skyve:assemble` replaces all but your
   security configuration):
   - `web.xml`: the `McpServlet` mapped to `/mcp`. Without it the endpoint does not exist, which is safe.
   - Your project's `SpringSecurityConfig`: the `mcpFilterChain` bean, a security filter chain of its own for
     `/mcp`, ordered before the main chain. The servlet checks the bearer token itself, so this chain permits the
     path, keeps no session (it neither reads nor creates one), takes no remember-me cookie, saves no request and
     needs no CSRF token. Without it a `POST` goes to the login page, and a remember-me cookie sent to `/mcp` would
     sign its user in. Take the bean from Skyve's `SpringSecurityConfig`, with its imports.
   - `customer.xsd` and `module.xsd`, if your project keeps a copy of the schemas: `<agentRoles>` is new and
     optional, so existing customer files stay valid.
   - The i18n bundles (`resources/i18n*.properties`): the `admin.agentToken.*` and `admin.audit.*` keys, the
     menu item (`admin.adminMenu.agentTokens.list.displayName`) and the role's description
     (`admin.adminRoles.agentUser.description`). Without the menu key the menu shows the key itself.
2. List the roles whose users may issue tokens in the customer XML, after `<cockpitRoles>` (or where it would be):

   ```xml
   <agentRoles>
   	<role module="admin" name="AgentUser" />
   </agentRoles>
   ```
3. Give the users who may use agents both a listed role and `admin.AgentUser` (with the `demo` listing above, one
   role), and restart.
4. In a cluster, route `/mcp` to a node by the `Authorization` header (the header-hash affinity that common load
   balancers offer), so that a token's requests reach the node that holds its conversations: a token request carries
   no session cookie, so cookie-based sticky sessions do not apply. On another node a conversation answers
   `conversationEnded`, and the agent has to open the record again. Read tokens need no affinity.

A user then issues a token and gives it to their agent as a bearer token. For Claude Code, for example, an MCP
configuration file such as this one (keep it out of version control):

```json
{"mcpServers": {"skyve": {"type": "http", "url": "https://example.com/skyve/mcp",
	"headers": {"Authorization": "Bearer skyve_..."}}}}
```

**The endpoint.** `/mcp` speaks MCP's Streamable HTTP transport with JSON answers, both revision 2026-07-28 (a
client that starts with `server/discover`, or with no handshake) and the earlier revisions 2025-03-26 to 2025-11-25
(a client that starts with `initialize`), on the one endpoint, with no session. It answers `initialize`, `ping`,
`server/discover`, `tools/list`, `tools/call`, and `resources/list`, `resources/templates/list` and `resources/read`
for the expression guide (see [The expression guide for agents](#the-expression-guide-for-agents)). It refuses a request from a browser page of another site (an
`Origin` that is not the server's, status 403), one without a bearer token or with one it does not accept (401),
one whose user may not use agents or must change their password (403), too many requests or failed authentications
(429, above), and `GET` and `DELETE` (405). It never reads
a token from the URL. It needs no CSRF token, as it uses no cookie. Its answers carry
`Cache-Control: private,no-cache,no-store`, so no browser or proxy keeps one; the `ttlMs` in a `server/discover`, `tools/list` or `resources/list` answer is MCP's own hint, for how
long a client may reuse the list before asking again.

**The HTTP trace.** With `trace.http` on, `RequestLoggingAndStatisticsFilter` now writes the `Authorization`,
`Proxy-Authorization` and `Cookie` headers as `***`, and masks a parameter whose name contains `token` or
`password` or whose value starts with `skyve_`, in the parameter list and the query string alike. It neither reads
the session nor counts a hit for `/mcp`.

**Tests.** Only a test that drives `/mcp` or calls `EXT.getAgentService()` needs a service installed. Skyve's H2 test
base (`InternalBaseH2Test`) installs it and configures the agent conversations cache
(`UtilImpl.AGENT_CONVERSATION_CACHE`); elsewhere call `AgentServiceStaticSingleton.set(new DefaultAgentService())`,
and set `UtilImpl.AGENT_CONVERSATION_CACHE` before the caches start if the test uses the conversation tools.

#### Parity layer 2: a script in the browser and over `/mcp`, compared

A SAIL script can now run through the agent engine against a deployed server: `org.skyve.sail.engine.McpAgentEndpoint`
(in the `skyve-sail` jar) is the SAIL engine executor's endpoint over `/mcp`, with a token per user that the test
registers. A request over the user's rate limit (429) fails at once with the server's reason; the endpoint never
waits to send it again, so a server that a long script runs against needs a higher `agent.requestsPerMinute`. Skyve's parity ITs (`sail.parity.*ParitySailIT`, tagged `sail`) use it to run a script in a
browser and then through the engine, from the same backed-up data, and compare what each run saved, as the audit rows
show it, after normalising what legitimately differs (ids, each leg's run token, times of the run, the agent's audit
columns). The audit leaves out associations and audits content as its id, so neither an association's target nor an
upload's bytes is compared. The engine run must also meet the script's layer 1 table of known differences, the one its
in-process run meets. They issue the token through the UI and revoke it whether or not the run failed. See
"Parity layer 2" in `docs/sail.md`.
Nothing changes for an application: the ITs and their helpers are in Skyve's own test tree.

#### Running SAIL scripts through the agent engine

skyve-sail's `SailEngineExecutor` runs a SAIL script with no browser, through the agent tools, as an MCP client does;
see [The agent engine executor](sail.md#the-agent-engine-executor). What changed in 12:

- It reaches the engine through `org.skyve.sail.engine.AgentEndpoint` (sign in, sign out, call, confirm, answer).
  `InProcessAgentEndpoint` is the in-process one; `McpAgentEndpoint` (above) is the one over `/mcp`.
- It maps `switchMode` (nothing to do), `tabSelect`, `testWidget`, `testMessage`, `testMenu` and every
  `navigateMenu` item kind (through `describeSystem`, so the agent's menu), `captureTitle`, `captureCell` of a data
  grid, `call` of a call that needs no browser, and `testDataEnter`. The steps that need a browser fail as "not yet
  supported".
- A new outcome, VACUOUS (`EngineStepResult.Outcome`): a check that held after a step that did nothing, with no
  navigate, login or logout step since (into an interaction's `<after>` and the next interaction too), which is not
  a pass (a list filter that did nothing stops counting once a later filter of its column, or a clear, puts the list
  back). Code that counts outcomes by position gets one more.
- Where the engine cannot tell what a browser would show, the step is not supported rather than passed: a tab a
  condition may disable or hide (`tabSelect`), and a secret attribute's widget (`testWidget`). A `testWidget` of a
  binding no widget of the view binds fails, as in the browsers. A `<call/>` of an `AbstractSailCall` is not supported; a call's
  `TestAbortedException` skips the test, as in the browser. `<remove confirm="false"/>` passes without a call, as
  both browsers always ask before a Remove.
- The kitchen-sink and admin suite members run through it on H2 in `KitchenSinkEngineH2Test` and
  `AdminSuiteEngineH2Test`, against tables of the differences from a browser run; `AbstractEngineSail.engineMember`
  runs a suite member under its suite strategy.

#### Tasks for agents

A module can now declare tasks: named jobs, each a `tasks/<Name>.xml` file of steps (or a Java class implementing
`TaskImplementation`) with typed inputs and outputs, that an agent runs in one call instead of driving the views step
by step. A run takes the same tool calls an agent would, as the same user through the same checks, so a task can do
nothing its caller could not. Three tools are new:

- `searchTasks` (any token): the tasks the user may run, by text, module or effect (at most `reads`, `creates`,
  `updates`, `deletes` or `external`), a page at a time. A task is listed only to a user who holds one of its roles
  (when it names any), can open the document its first step opens, and can open every document an input or output
  is bound to (whose labels and values its contract shows). A task file that cannot be read (in development, a file
  being edited) does not hide the module's other tasks: it is listed with `invalid: true` to a user who can reach its
  module, logged at WARN with the reason, and `describeTask` gives a `load` problem saying only that its file cannot
  be read.
- `describeTask` (any token): a task's contract, its inputs and outputs as JSON Schema, each with an `x-skyve` object
  (the attribute's type, domain and values, document and group) for drawing a form, the confirmations and holds its
  steps reach (with `scanned`, false for a Java task, whose steps cannot be read), and, for a task that does not
  validate, its problems under `invalid` (an input or output that cannot be drawn is an empty schema). An input or
  output bound to a `secret` attribute, or one for views only, is an empty schema too, and a related document the user
  cannot open is not named. A typed input that does not say `required` is optional; a bound one that does not say
  follows its attribute; one with a `default` is never required. The policies of Java actions are read here and before
  every run and `call`: a task whose step reaches a Java action with a `human` policy has the effect `external`, so a
  task that declares less, or is not `confirm="human"`, is invalid, and a run refuses it before any step (so is a task
  that calls one). A grid's `onSelected` handlers count only for a `select`, as only a `select` runs them.
- `runTask` (`write` tokens): runs a task with its inputs and answers `{run, status: "done", outputs, saved}`. A step
  that is refused ends the run `taskFailed`, with the step, the statement and the step's own refusal under `cause`; a
  bad expression is `taskExpression`, a limit `taskLimit`. The task's `onFailure` steps run after a failure (not after
  a limit); there, a `cancel` with no record open does nothing, so cleanup is safe from any point of failure. What it
  saved before the failure stays saved, and every record it left open is closed. A `call`ed task starts with no record
  of its own, and neither its steps nor its `onFailure` see or act on its caller's records; when it returns (or fails),
  every record it left open is closed, so its caller's record is current again (what it saved stays saved). A `get`, `find` or `add` into a name that `onFailure` or a `forEach` defines assigns that
  name. Every failure after the run starts carries the run's id and `saved` (the records saved so far, a Java task's
  included, `{module, document, bizId}` each, in the order saved, empty for none; a record saved and then deleted stays
  listed) in its detail, so that an agent can tell what to check before it runs the task again. An unexpected server error during a run is `taskFailed` with the cause `exception` (its details are only in
  the server's log, under the run's id), not an HTTP 500. A task that would
  need a person (a confirmation or a question) fails rather than asking, and a task whose `confirm` is not `none` is
  refused `unsupported`, for now.

**Ending and declining a waiting run.** `endTask` with `{run, commit: false}` ends any waiting run of the agent's
own, whether previewed or waiting for an answer or its user's confirmation, and answers `discarded` with what the run
had saved; `commit: true` needs a preview. Over MCP, when the person declines a run's confirmation the answer names
the run, which waits until it expires or `endTask` ends it; a declined question of a run answers the run's failure.
A task whose `onFailure` reaches an `ask`, directly or through a `call`, is refused at validation.

`describeSystem` also lists up to 20 of the user's tasks (`tasks`), and the instructions tell agents to look for a task
before driving views. A read token now lists six tools and a write token 28 (with `draftTask`; see
[Drafting a task from what an agent did](#drafting-a-task-from-what-an-agent-did)), and a write token also lists the
surfaced tasks its user may run (see [Surfaced tasks](#surfaced-tasks)). Each step's call is logged as before,
with the run's id and task (`taskRun`) after the user: `... as <user> in task run <id> <module>.<Task> ...`.

A run is bounded by `skyve.json`'s optional `agent.task` block (Skyve's sample has it); each setting must be at least 1,
or startup fails, and a missing one keeps its default:

```json
"agent": {
	"requestsPerMinute": 120,
	"task": {
		"maxSteps": 500,
		"maxIterations": 200,
		"maxSeconds": 45,
		"maxDepth": 5,
		"maxOpenConversations": 10,
		"stepsPerMinute": 3000,
		"maxStatements": 10000
	}
},
```

`maxSteps` counts a run's tool calls, `maxIterations` a `forEach`'s rounds (a `forEach`'s own `max` can only lower
it), `maxSeconds` the run's time, checked before every statement (45 by default, below the 60 second tool call timeout
of the common MCP clients; startup warns at 60 or more), `maxDepth` the depth of tasks that `call` tasks (at least 5,
as deep as a valid task's calls can nest, or startup fails), and `maxOpenConversations` the records a run has open at
once (at most 20, the records a token keeps open; a run that would make its token forget one of the agent's own is
refused `taskLimit` instead); `stepsPerMinute` counts a user's task steps across all their runs on a server, in fixed
minutes (so up to twice it across a minute's boundary), and `maxStatements` the statements a run executes, its calls'
and loops' included, so that a loop that never calls the engine still ends. Each must be at least 1. A limit a Java
task's call reaches ends the run even if the task catches it, whatever it throws after. A `forEach` over a grid reads
it a page at a time to its end (or one row past the loop's `max`). A run counts
once against `requestsPerMinute`. Skyve's H2 test bases install the task runner; another test that runs tasks
through `EXT.getTaskRunner()` needs `TaskRunnerStaticSingleton.set(new DefaultTaskRunner())`.

#### Stored tasks

A task can now be kept as data, in admin's new "Agent Tasks" list (`admin.Task`), as well as in a module's
`tasks/` folder. A stored task's definition is the same XML as a task file's.

- **Saved tasks.** A user with `admin.AgentUser` keeps their own tasks (namespace `saved`). Each is listed to agents
  under its own key, `saved:<module>.<Name>@<owner bizId>`, after the task files, so it never takes a task file's
  place, and with its owner's name. It is private until its owner shares it with the `Share` action: with a user of
  their data group or a group they belong to. An agent administrator also shares with a role or the whole customer.
  "Shared With" offers at most 100 users, groups or roles (users and groups by name, roles in the modules' order), and
  the task's own target when it is past them. "Search Names" beside it (`shareSearch`, never stored) narrows the list
  to the users, groups or roles whose names contain its text, case ignored (`%`, `_` and `!` match only themselves),
  so a person, or an agent by `set`ting `shareSearch` first, reaches one past the first 100; the task's own target
  stays listed. Changing "Sharing" clears the search as well as "Shared With"; `Share` checks the target against every
  choice, whatever the search. A
  plain save never changes the sharing or the namespace. An agent cannot change the module, name or definition of a
  task its user has shared, nor enable it again once disabled: the save is refused, naming `Share`, which a person
  confirms; the owner makes the change in "Agent Tasks". A shared task runs as the user who runs it, with their
  permissions; its owner's roles do not count. Unticking "Enabled" and saving withdraws a task without validating it,
  so an invalid task or an override can be withdrawn. An agent cannot withdraw an override: the administrator does it
  in "Agent Tasks", or has the agent delete it, which a person confirms.
- **Overrides.** A user with the new `admin.AgentAdministrator` role sees every stored task of the customer in the
  "Agent Tasks" list and its Export, and with the `Override` action replaces a module's task file for their customer only (namespace `system`, one per
  module and name). The override starts as the file's text, without its `surface` attribute (a stored task is never surfaced; the
  task file keeps its tool, which runs the override), and its key is the file's. When the file changes after
  the override was made, the startup check marks the override (`fileChangedTime`, the "File Changed" column);
  `Override` on the override again clears the mark and records the file's current text as the one it was made from,
  keeping the override's definition (or taking the file's, when the definition was cleared first). `Override` on a
  user's saved task makes a new override from its definition, owned by the administrator, and leaves the user's task
  as it was. Only an agent administrator deletes an override. An override
  that no longer validates refuses the task (`taskInvalid`); the file never runs in its place.
- **What agents see.** An agent sees the stored tasks shared with its user, an agent administrator's agent included:
  an administrator's agent does not list or run another user's private task, which the administrator still sees in
  "Agent Tasks". A stored task that a deployment broke stays listed to those it is shared with, so that every run
  refuses it `taskInvalid` naming the problem: one whose first document is gone, or whose definition cannot be read,
  or one of two enabled overrides of one task. One whose module is gone is listed only to its owner and the agent
  administrators. `searchTasks` counts every task it can list and reads the definitions of its page only; a task its
  roles hide from the user is counted but not shown, so a page can hold fewer tasks than asked while `more` is true.
- **Agents ask a person.** `Share` and `Override` have the agent policy `human`: an agent's call waits for its user's
  confirmation. Both ask in the browser first ("Share this task as Sharing and Shared With say?"), which an agent
  confirms with `confirmed: true`. The person is told whom a share is for ("This shares Kitchen Sink.SavedClaim with the
  user bob.", "... with everyone in the customer.") and that an override replaces the task file for every user of the
  customer. `admin.Task` has a new extension class, `TaskExtension`, and a never-stored attribute, `shareTarget`.
- **The rules of a stored task.** Its save validates it as a task file is validated, and more: no Java
  implementation, no literal `bizId`, no `confirmed="true"` (use `confirm="human"`), no `surface`, a name of a letter
  then letters, digits and underscores that is the XML's own, and every expression through the expression gate (see
  [Expressions in agent tasks](#expressions-in-agent-tasks)). Java actions' agent policies are read as a run reads
  them, so a task whose steps reach a `human` Java action must declare the effect and `confirm="human"`; the startup
  check applies the same rule (the build goal cannot load the project's actions, so it does not). Its XML is at most 65,536 characters and has no
  `<!DOCTYPE`. A save never evaluates the task's expressions. Each
  problem is a message on the definition, as `<path> (<code>): <message>`.
- **Every run checks it again**, against the metadata as it is now, so a task that a deployment broke is refused
  `taskInvalid` with the problems, and one a later deployment fixed runs again. A definition changed in the database
  directly (by SQL, leaving `bizVersion` alone) is seen at the next search, describe or run. `describeTask` shows
  them under `invalid`.
- **The startup check.** On an instance that schedules jobs (`environment.jobScheduler`), once at startup, for each
  customer with `<agentRoles>`, Skyve validates every stored task against the metadata and writes its state, errors
  and validated time (the list's "State" column, and the task's "Errors"). It tells the owner of each task it finds newly invalid and
  every agent administrator by cockpit notifications, and writes one security log entry, emailed as other security
  log entries are: to the security notifications address (else the support address). An owner who cannot use the
  cockpit is emailed instead, at their contact's email address, with the module and name of each task now invalid and
  a pointer to "Agent Tasks" for the problems (never the definition or the problems themselves); one who is not
  emailed (no email address, no mail service configured: the no-op mail service, or SMTP with no server or with
  `localhost`, the shipped `skyve.json`'s marker of email not configured, or a send that failed at once) is named in
  the security log entry as not told, with the reason. A send that fails later is logged by the mail service, and that
  owner counts as told. A failure while telling one owner is logged at ERROR, and the others are still told. It tells
  only of what changed, so a restart or a second server tells no one again. A row the check cannot check (one a write
  past Skyve left without a module, say) is marked invalid with that as its problem, and the check goes on to the
  others. A customer without `<agentRoles>` is not read.
- **The build.** "Export" on an agent task (agent administrators) downloads `<customer>-tasks.zip`, every stored
  task of the customer as task files: `<customer>/system/modules/<module>/tasks/<Name>.xml` and
  `<customer>/saved/<owner bizId>/modules/<module>/tasks/<Name>.xml`. The new goal validates such an export, its
  folder unzipped, or a backup zip, against the project's metadata, and fails the build naming each file and
  problem:

  ```
  mvn skyve:validateStoredDefinitions -DstoredDefinitions=../bizhub-tasks.zip -Dcustomer=bizhub
  ```

  Run it after changing metadata that stored tasks use (a removed field fails it). A backup taken with a data
  sensitivity above `none` keeps the definitions (they are not sensitive). An export holds one customer's tasks, and
  one exported from another customer than `-Dcustomer` is refused; a backup holds every customer's, and each row is
  validated against its own customer (`-Dcustomer` names the one whose metadata finds the backup's tables), a row of a
  customer the project does not have refused.
- **Backups** carry `ADM_Task` with the rest of the data, and its definitions survive the backup's CSV exactly (new
  lines, quotes, commas and other scripts). A backup taken before the upgrade has no `ADM_Task`; its restore leaves
  the table empty, as for any table newer than a backup.

**The table.** `admin.Task` is a new document with the table `ADM_Task` (its base, `admin.StoredDefinition`, has
none). Generate the domain after assembling. With `ddlSync` on it is made at startup. Otherwise create it before you
start, as the generated `admin_orm.hbm.xml` describes it. In PostgreSQL (other databases use their own types for the
same lengths):

```sql
create table ADM_Task (
	bizId varchar(36) not null primary key,
	bizVersion integer not null,
	bizLock varchar(271) not null,
	bizKey varchar(1024) not null,
	bizCustomer varchar(50) not null,
	bizFlagComment varchar(1024),
	bizDataGroupId varchar(36),
	bizUserId varchar(36) not null,
	namespace varchar(6),
	module varchar(128),
	name varchar(100),
	xml text,
	version integer,
	description varchar(500),
	enabled boolean,
	sharing varchar(8),
	sharedWith varchar(100),
	state varchar(7),
	errors text,
	validatedTime timestamp,
	errorsDigest varchar(64),
	overridesDigest varchar(64),
	fileChangedTime timestamp,
	effect varchar(8)
);
```

**The role.** `admin.AgentAdministrator` is new: give it to the people who look after a customer's agent tasks. It
works for agents only when the customer's `<agentRoles>` lists one of the user's roles, as `admin.AgentUser` does.
`admin.AgentUser` now also keeps its own stored tasks and shares them. Admin's menu has a new "Agent" group with
"Agent Tasks", for both roles.

#### Drafting a task from what an agent did

An agent can now turn what it did by hand into a task. The new `draftTask` tool (`write` tokens) drafts task XML from
the agent's own recent calls, and saves nothing. It answers the XML, a list of decisions for the agent and its person
to settle, and the steps it could not draft:

- every value the session typed becomes an input (one the metadata marks personal, including a list column, a lookup's
  text or a called task's input, is named, never written), records are found again
  by their text with `find`, the saver's own identity becomes an expression, a literal `bizId` never appears, and rows
  added to a grid in the same shape fold into a `forEach` over a collection input;
- a record opened from a list's rows that no filter or shown column singles out (a SAIL script's row found by its text
  is one) is found by its document's business key: a `find` whose key equals the text the row showed (or contains it,
  for a script's row), an input, with a `keyFinder` decision naming the document and the text, as the find can pick
  another record (a run asks which when several match, and fails when none does). A key made by code, one that is not
  one text attribute, or one the list has in no filterable column stays `<unresolved>`, saying why;
- another task's run (by `runTask` or a surfaced tool) becomes a `<call>` of that task;
- a step it cannot draft becomes an `<unresolved step="..." reason="..."/>` statement, which every store refuses and the
  validator reports as `unresolved` until a person writes the statement it stands for;
- for a draft confirmed `preview`, it replays the draft with the session's values, as a preview that saves nothing, and
  compares the result with what the session showed; it does not replay a draft whose steps make a view's handlers run
  a server action (which may save through application code) or that calls a Java task, and its decisions say so. A
  replay's calls count against the user's steps per minute. The comparison takes each record the session showed on its
  own, rows of a grid included: a replayed record matches a shown record of its document with the same values first,
  else the one that differs from it least. The decision names the values saved differently, the records the replay
  would save that the session never showed ("more"), and the records the session wrote and kept that the replay would
  not save ("fewer"). A record whose writes the session discarded (cancelled, its row removed) or left unchanged is not
  one of the fewer. A row filled through inline grid cells is compared as part of its parent;
- steps that named no conversation (a `runTask`, a surfaced task's call) are taken in when they come just before the
  conversation's first call or among its calls, as running a task before opening the record it changes is a real
  pattern. A `takenBefore` decision names those that came before the first call, by sequence and tool, so the person
  removes any that were earlier, separate work.

The agent saves a draft through the ordinary conversation tools as a private `admin.Task`, with no new save path: only
a person shares it (see [Stored tasks](#stored-tasks)). The agent's instructions tell it to show its person the draft's
decisions and settle them together before saving.

**The session log.** For drafting, Skyve keeps a short log of each agent key's calls in the server's memory: at most 500
calls and 4,194,304 characters of text a key, the oldest dropped first (a draft says when calls it would have used were
dropped), each call at most 65,536 characters, forgotten when idle as an agent conversation is. It is never written to
disk, the database or the log. A file is kept only as its size and SHA-256, and a refused call keeps none of its
values. A task's run (by `runTask` or a surfaced tool) and `draftTask`'s own replays take no place in the log. Revoking
a token does not clear its log; the log expires.

#### Surfaced tasks

A task file can now offer itself as an MCP tool of its own with `surface="tool"`. It is listed as `<module>_<Name>` to
`write` tokens of users the task catalogue shows it to (others get "Unknown tool", as for any name that does not exist).
Its input schema is typed from the task's inputs and its output schema from its outputs, without `x-skyve`. A call
runs the task exactly as `runTask` would, in one call, with the same confirmations, previews, questions and audit; a
customer's override of the task is what runs. A Java task cannot call a surfaced tool.

`generateDomain` refuses a surfaced task whose tool name is not a valid MCP tool name for Skyve: at most 128 ASCII
letters, digits and underscores, with no underscore in the task's own name (problem `surfaceName`). At runtime, a
surfaced task file whose tool name is not valid fails `tools/list` loudly; a call of any other tool still works, as a
call looks up only the name it calls. `tools/list` now depends on the user's roles and the customer's task overrides as
well as the token's scope; a client may keep it for up to 5 minutes, so it can lag a role change, but every call is
checked as it is made. A stored task is never surfaced.

**Tool annotations.** Every agent tool now carries MCP annotations (`readOnlyHint`, `destructiveHint`,
`idempotentHint`, `openWorldHint`) in `tools/list`. They are hints for clients, never enforced. Eleven tools are
read-only: the six read tools (`describeSystem`, `describeDocument`, `searchMetadata`, `query`, `searchTasks`,
`describeTask`) and five conversation tools (`observe`, `get`, `find`, `rows`, `download`), of which `find` and
`rows` run queries as the user. `open`, `zoomIn`, `add` and `draftTask` add without destroying; `set`, `select`,
`zoomOut`, `save`, `cancel`, `delete`, `remove`, `ok` and `attach` may destroy (they run the view's handlers);
`action`, `answer`, `runTask` and `endTask` are open world. No tool is marked idempotent. Clients such as Claude Code
may run a read-only tool without asking, so a deployer who allows only read-only tools to run unasked still allows
those five conversation tools.

A surfaced task's hints follow the effect declared by the task that runs, which is the customer's override when
there is one: `reads` is read-only, `creates` adds, `updates` and `deletes` may destroy, and `external` is open
world. A task declared `reads` whose steps, or a task they call, make a view's handlers run a server action (by a
`set`, including an inline grid's cell, a `select`, `remove`, `zoomIn` or `add`, or such a statement in `onFailure`)
is marked as `updates` would be, since the action may save through application code. For a Java task Skyve cannot
read the steps, so a deployer who declares `effect="reads"` vouches that it only reads. Each surfaced task adds its
schemas to every write token's `tools/list` (about 3 KB for a small task), with no cap: surface the tasks agents
should call directly, not every task.

For implementers of `org.skyve.agent.AgentService`: `AgentTool` has a seventh component, `annotations`
(`AgentToolAnnotations`, nullable), and its six-argument constructor is gone; `AgentService` has a new default method
`tool(principal, name)`.

#### Converting SAIL scripts to task drafts

SAIL scripts can be converted to task drafts without running them. `SailTaskConverter.convert(customer, automation)`
(skyve-sail, `org.skyve.sail.engine`) gives, for each part of an automation, the calls the engine executor would make
and the task draft the draft builder makes of them. A step that cannot cross becomes an `<unresolved>` step saying
why, which the validator refuses until it is written; a literal `bizId` becomes an input. A report line per step says
what converted, what carried nothing and why, and what becomes an input or an output candidate.

The conversion also runs from a shell, against a project's metadata, with no server: the new goal
`mvn skyve:convertSail -DsailScripts=<suite, script or folder>[,...] [-Dcustomer=<customer>] [-DtaskDrafts=<folder>]`
(default folder `target/task-drafts`), or the main `org.skyve.sail.engine.ConvertSail <customer> <output folder> <suite,
script or folder>...` on a classpath that holds the project's metadata, its generated domain and skyve-sail. Each
script's drafts go to a folder of their own (`NN-<TaskName>.xml`) beside a `report.txt` of every step, which also says
whether each draft with no unresolved step validates as a saved task; a draft that does not is reported, not failed.
A missing or unparsable script fails the run with its file and line before anything is written; a draft or report
that cannot be written fails it then (the main exits 1 when it refused what it was given, 2 on a usage error and 3 on
any other failure). Both refuse a thread that already has a Skyve persistence bound, or a JVM where a Skyve session
factory is already built, as an earlier goal of the same build can leave, rather than convert against its database; a
conversion closes the session factory it built, so nothing of it is left in the JVM. For a JVM that goes on after
using Skyve's persistence, `AbstractHibernatePersistence.Factory` (skyve-ext) adds `isBuilt()`, which never builds the
factory, `build()` and `close()`, which closes it without building it again (as `disposeAllPersistenceInstances()`
does). The plugin now depends on skyve-sail, without its browser driver, test libraries or the web libraries
(Faces, PrimeFaces, OmniFaces, Jasper's servlets, Spring Security's configuration and OAuth2 client) that skyve-web
brings, so a goal that starts CDI by discovery, as `flutterInit` does, still starts.

An oracle test holds the converter to the engine executor over the kitchen-sink and converters suites, and every draft
to the validator, so a new SAIL step must also be taught to `SailStepMapper` (see `docs/sail.md`, "Adding an
Op-code"). `DataEnter.getValue()` is now `@Nullable`: a `value=""` in a script reads as null. The kitchen-sink suite
now zooms into a grid row, found by its text past an observation's first 50 rows, of a record the part did not make (a
new `FillRows` action of `OrderedGridFixture` adds 55 rows), so the oracle also holds the `rows` read that finds such a
row to the executor's.
