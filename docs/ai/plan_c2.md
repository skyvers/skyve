# Plan: C2 - Messages

## Summary

C2 adds messages to the cockpit: direct messages, private channels and record threads (the discussion about one
record), with mentions, unread tracking, an email catch-up digest, and message auditing. It fills the cockpit's Messages
tab, which C1 left as "coming".

Messages are written to the database by one transaction (message, thread, unread counters, notifications). The existing
archive pipeline then moves them into flat files indexed by Lucene, so the volume can grow without limit on one server.
A thread reads across both stores. The unread badge reads only the counters.

This plan is the detailed design of "Messages (C2)", "Auditing messages", "Email digest" and "Security" in
[plan_cockpit.md](plan_cockpit.md), with decisions 46 to 51 and the earlier decisions that touch messages (2 to 10, 13,
14, 16, 17, 23, 26 to 30, 54 and 55) applied as written. Where the decisions leave something open, this plan chooses and
marks the choice **Proposed**, so that Mike can confirm it. Where the code contradicts the governing plan, the plan
says so in [Current state observed](#current-state-observed) and in [Open questions](#open-questions).

| Deliverable | Where |
|---|---|
| The export rule as a query filter on `DocumentConverter`, and export for every customer | skyve-ext |
| Five admin documents, an embedded preference on `admin.User`, two fields on C1's `Notification`, the `MessageAuditor` role | skyve-core, skyve-war |
| The messaging service behind `EXT.getCockpit()`, and its `/cockpit` calls | skyve-ext, skyve-web |
| The merged read across the database and the archive | skyve-ext |
| The email digest, run from the C1 reminder job | skyve-ext, skyve-war |
| The Messages tab | skyve-vue |
| Admin views for channels, auditing and the audit log | skyve-war |
| H2 tests through the real job and endpoints; a SAIL suite in both renderers | skyve-war |

Size: Large. Seven streams in three stages, then the orchestrator's gate.

## Scope

### In scope

1. **The export rule** (decisions 16 and 51): a default method on `DocumentConverter` that adds to the export job's
   query. The message converter adds `createdTime < now - 20 minutes`. Audit and mail log export are unchanged.
2. **Export for every customer.** The code shows that the export job reaches only the archive schedule's customer (see
   [Current state observed](#current-state-observed)); decision 51 says to fix the job if so. C2 fixes it.
3. **The documents**: `MessageThread`, `MessageThreadMember`, `Message`, `MessageDeletion`, `MessageAuditLog`; the
   embedded `cockpit` preference on `admin.User`; `linkMessageId` and `digestedTime` on C1's `Notification`; the
   `MessageAuditor` role.
4. **Posting** in one transaction, with push after the commit (decision 15), mentions, notifications and unread counters.
5. **The merged read**: a thread pages newest first across the database and the archive, with no gaps and no duplicates.
6. **Editing and deleting** inside a 15-minute window, and the "message deleted" tombstone after it (decisions 6 and 8).
7. **Channels**: anyone who can use the cockpit creates one and owns it; the owner adds and removes members and can hand
   ownership on; a member can leave (decisions 26 and 47).
8. **Record threads**, readable by anyone who can read the record, kept when the record is deleted (decisions 3, 10 and
   28).
9. **The user directory and mentions** (decisions 23 and 48).
10. **The digest email** (decisions 17, 30 and 49).
11. **Auditing**: `MessageAuditor`, its views, and `MessageAuditLog` (decision 29); administrators list channels and
    members but read no message.
12. **The Messages tab** (decision 50), and the `?t=` link that opens it on a thread (decision 49).
13. **Tests**: the H2 tests of decision 51 and more, and a SAIL suite in both renderers.

### Locked assumptions (from the decisions)

- Messages are plain text with a small markdown subset; the server stores what was typed; at most 8,000 characters
  (decision 27).
- A message can be edited or deleted for 15 minutes; after that it is fixed; a delete after the window hides it and keeps
  the content (decisions 6 and 8). Messages are kept forever (decision 7).
- Push carries no content (decision 14). Pushes are sent by the code that commits, on the statement after the commit,
  with no callback (decision 15).
- The cockpit is off unless the customer lists `<cockpitRoles>` (decision 12); one CSRF token per session for every
  `POST` (decision 46).
- The documents are in the admin module, with interfaces in `org.skyve.domain.app.admin` in skyve-core (decision 20),
  named `MessageThread` and `MessageThreadMember` (decision 13).
- Channels are private; there are no `@group` mentions; multi-node push, erasure, presence, typing indicators,
  reactions, replies within a thread, attachments and archive-file backup are not in C2 (decisions 2, 4, 9, 19, 26).

### Decisions applied

| Decision | Where this plan applies it |
|---|---|
| 3, 10, 28 | [Record threads](#record-threads-and-deleted-records) |
| 5, 6, 7, 8 | [Posting](#posting), [Editing and deleting](#editing-and-deleting), [The archive pipeline](#the-archive-pipeline) |
| 14, 15 | [Posting](#posting) (push after commit, no content) |
| 16, 51 | [The archive pipeline](#the-archive-pipeline), [AI validation plan](#ai-validation-plan) |
| 17, 30, 49 | [The digest](#the-digest) |
| 23, 48 | [The user directory and mentions](#the-user-directory-and-mentions) |
| 26, 47 | [Channels](#channels) |
| 27 | [Posting](#posting), [The Messages tab](#the-messages-tab) |
| 29 | [Auditing](#auditing) |
| 46 | [Dependencies](#dependencies), [The `/cockpit` calls](#the-cockpit-calls) |
| 50 | [The Messages tab](#the-messages-tab) |
| 54, 55 | The panel's behaviours are C1's (Remind me again, Control+. and the sheet); the Messages tab inherits them, and Escape closes only the full-screen sheet, not the docked panel (see [The Messages tab](#the-messages-tab)) |

## Affected modules

| Module | Changes |
|---|---|
| `skyve-core` | Interfaces for the five documents in `org.skyve.domain.app.admin` (getters, setters, `newInstance` as `MailLog` has); their document-name constants in `AppConstants`; the digest settings in `UtilImpl` |
| `skyve-ext` | `DocumentConverter.restrictExport` and its use in `ExportDocumentsToArchiveJob`; export for every customer; a sorted search on `ArchiveRetriever`; the messaging service (`CockpitMessages`, reached from `InternalCockpit`), the merged read, the digest, the audit facade; the digest call in the C1 reminder job |
| `skyve-web` | `CockpitServlet`'s message routes and the user directory; the Messages tab's strings in the bundles |
| `skyve-vue` | The Messages tab in `src/cockpit/` |
| `skyve-war` | The documents' metadata, the generated domain, `admin.xml` (documents, role, privileges, menu, queries), `MessageDocumentConverter`, the admin views and list models, i18n keys, the sample `skyve.json`, H2 and SAIL tests |

No change to `skyve-maven-plugin`, `skyve-content` or `skyve-tools`. No new servlet, so `web.xml`,
`SpringSecurityConfig` and the tests that list servlets are untouched (C1 added `/cockpit/*`).

## Dependencies

- **C1 merged into `cockpit`.** C2 uses C1's documents `Notification` and `Reminder`, the `Cockpit` interface and
  `CockpitStaticSingleton`, `EXT.getCockpit()`, `CockpitInjectable`, `CockpitServlet`, the push item and its two push
  handlers, the reminder job, the switch (`<cockpitRoles>`, `User.canUseCockpit()`), the panel and the `SKYVE.cockpit`
  contract. [Contracts from C1 that C2 extends](#c1-pieces-that-c2-extends) lists what C2 changes.
- **The per-session CSRF work of decision 46 merged into `cockpit`.** Posting needs it (Q&A track, plan_cockpit.md).
  C2 uses C1's check and does not add one. If it has not landed when C2 starts, C2's `POST`s go unchecked in development
  only, as C1's do, and the test that a wrong or missing token gets 403 is written against the shared check once it
  lands.
- **Archive configuration.** A customer's messages are archived only where the installation's JSON configuration names
  `admin.Message` in `archive.documents`. Without it messages stay in the database and every read still works.
- Nothing from the agent plan; C3 and C4 do not block or wait on C2, except that C4's `assistant` thread kind reuses these
  documents.

## Backward compatibility

- **Off by default.** A customer with no `<cockpitRoles>` has no messaging: `/cockpit` refuses its users, and no row is
  written to the new tables. The new tables are created by the normal schema update.
- **`DocumentConverter.restrictExport`** is a default method that does nothing, so Skyve's own and applications' own
  converters behave as before. The message converter is the only one that overrides it.
- **Export for every customer changes the archive job's behaviour in a multi-customer installation.** Today only the
  schedule's customer is exported. After C2 every customer is. The first run after upgrading exports the other
  customers' audit and mail log backlog, up to `exportRuntimeSec`, and later runs carry on. A single-customer
  installation (`UtilImpl.CUSTOMER` set) is unchanged. The note goes in `docs/skyve-12-changes.md`.
- **Archive configuration for `admin.Message`** is new and optional. The sample `skyve.json` gets a commented example
  (`"directory": "message-archive"`, `retainDeletedDocumentsDays`: 7). `ArchiveableBean`, `DocumentConverter` and the
  job's validation need nothing else.
- **`Notification` gains two nullable columns** (`linkMessageId`, `digestedTime`). Existing rows keep null in both.
- **`admin.User` gains an embedded `cockpit` association** (one nullable boolean column, `cockpit_digest`). A null value
  means the digest is on. An application that overrides `admin.User` in a customer must add the association to its
  override; without it the column may not be mapped for that customer, and turning the digest off would fail for its
  users. The note goes in `docs/skyve-12-changes.md`.
- **No new API for applications.** `CockpitMessages` is reached from `InternalCockpit`, which only the servlet uses
  (Q9, decision 67 of plan_cockpit.md).
- The generated domain gains classes; the new document names (`Message`, `MessageThread`, ...) can shadow an
  application's own class of the same name only where one file imports both. See [Open questions](#open-questions) 6.

## Current state observed

Read on 26 November 2026 on branch `cockpit` at `2d561cdc28`. The branch holds no C1 code yet: there is no
`Notification`, `Reminder`, `Cockpit`, `CockpitServlet` or `SKYVE.cockpit` in the tree. C1's contracts are taken from
plan_cockpit.md, "Notifications and reminders (C1)", "Server endpoints" and "Contracts fixed here".

### The archive pipeline today

- `ExportDocumentsToArchiveJob` (`skyve-ext/src/main/java/org/skyve/impl/archive/job/`):
  - `getDocumentsToExport(howMany)` runs `persistence.newDocumentQuery(document).setMaxResults(howMany)` with the one
    filter `archiveTimestamp is null`. It has no ordering and no other restriction. This is where the export rule goes.
  - `writeBatch` calls `converter.prepareForArchive`, marshals each row to one JSON line in
    `content/archive/<directory>/<document lower case>-<yyyy-MM-dd>.archive` (the date is the export date, not the
    creation date), and marks each row with `archiveTimestamp` and `archiveFilename` by SQL. `deleteExportedDocuments`
    hard-deletes rows archived more than `retainDeletedDocumentsDays` ago, a batch at a time, in no stated order.
  - `getDocument(module, document)` resolves the document in `CORE.getUser().getCustomer()`, the job user's customer.
  - `DocumentConverterLookup.find` returns the first CDI converter that `handles` the document. When none is found it logs
    a warning and returns empty, and the export goes on without a converter. A converter that is missing would therefore
    export young rows at once.
- **The job reaches one customer.** `QuartzJobScheduler.scheduleArchiveJob` builds the job user from
  `ArchiveSchedule(cron, customerName, userName).getUser()`, a `SuperUser` of the configured customer.
  `SuperUser.getScope` turns scope `none` into `customer`, and `AbstractHibernatePersistence.setFilters` enables the
  `<Entity>CustomerFilter` when `UtilImpl.CUSTOMER == null` (multi-tenant mode). So the export's queries return only that
  customer's rows, and the rows of the other customers of the installation are never exported or deleted. This answers
  the check that plan_cockpit.md "Better engineering notes" left for C2: **export does not cover every customer**.
- `ArchiveJob` runs export, then `IndexArchivesJob`, then `RecoverArchiveJob`, every 20 minutes by default.
- `IndexArchivesJob` indexes every `.archive` file of a configured document into one Lucene index per document type
  (shared by all customers). Its analyzer is a keyword tokenizer with lower casing, so a `TextField` is one lower-cased
  term. It stores `_filename`, `_offset` and `_length` on each Lucene document and updates by `bizId`, so a row exported
  twice is indexed once.
- `DocumentConverter` (`skyve-ext/.../archive/support/`) has `convert`, `handles` and the default `prepareForArchive`,
  which is the precedent for a default method. Its Javadoc requires the bean id to be indexed as a `TextField`.
- `ArchiveRetriever`: `retrieveByBizId` and `retrieveAll(docConfig, filter, maxResults)`. `retrieveAll` runs
  `search(query, maxResults)` with **no sort** (top results by relevance) and no offset, then reads each hit's JSON line
  by offset, through an ehcache, and unmarshals with `CORE.getUser()`. It cannot page a thread in time order.
- `ArchivedDocumentListModel` does no customer or data scope filtering and pages by fetching `endRow` hits. Messages never
  use it.
- `AuditService` (`skyve-war/.../Audit/AuditService.java`) merges Lucene and database audits: at most 100 database rows and
  500 archived rows, deduplicated by bizId with the archived row preferred, sorted in memory. It has no paging, so it is
  a pattern for the dedupe only.
- **No H2 test runs the real export job.** The existing tests for it (`ExportDocumentsToArchiveJobTest`,
  `ArchiveJobTest`, `IndexArchivesJobTest`, `ArchiveRetrieverTest` in skyve-ext) use mocks. `AuditServiceH2Test`,
  `AuditDocumentConverterTest` and `MailLogDocumentConverterTest` in skyve-war cover the converters and the service.

### How `MailLog` and audits are converted

- `AuditDocumentConverter` and `MailLogDocumentConverter` (`skyve-war/src/main/java/modules/admin/{Audit,MailLog}/job/support/`)
  are plain classes found by CDI. Each builds a Lucene document of `TextField`s (with a `SortedDocValuesField` under
  `DocumentConverter.toSortBinding(binding)` for sorting), indexes `Bean.DOCUMENT_ID` and `Bean.USER_ID`, encodes dates
  with `DocumentConverter.dateToString`, and `handles` its own module and document.
  **Neither indexes the customer.** The archive list is admin-only, so that was acceptable; messages need a `bizCustomer`
  term on every query.
- `MailLogDocumentConverter.prepareForArchive` clears the attachments content id on the projected `DynamicBean`; it is
  the only user of that hook.
- `Audit.xml` and `MailLog.xml` declare `archiveTimestamp` and `archiveFilename` (500) and
  `<interface>org.skyve.archive.support.ArchiveableBean</interface>`; `Audit.xml` is `<audited>false</audited>`.

### Mail, for the digest

- `EXT.sendMail(Mail)` is **deprecated** since 10.0.0; the call is `EXT.getMailService().sendMail(mail)`
  (`MailServiceStaticSingleton.getEffective()`, which applies the default sender and the test recipient).
- `LoggingMailService.sendMail` calls the delegate's `dispatchMail`, then `MailLogUtil.logMail`; when the delegate throws
  a `RuntimeException`, it logs a failure entry and rethrows. `MailLogUtil.persist` writes the `MailLog` in **its own
  isolated transaction** (`AbstractPersistence.newInstance()`, a `SuperUser`, `begin`, `commit(false)`, `close`) and only
  logs its own failures. The caller's transaction and the `MailLog` cannot be one transaction.
- `Mail` (`skyve-ext/.../util/Mail.java`) has **one body and one content type**, `html` by default, `textPlain()` or
  `html()`. `SMTPMailService.buildMessage` makes a `MimeMultipart()` (mixed) with one body part plus attachments. There
  is no multipart/alternative.
- `CaptureMailService` records mail for tests (`install()`/`uninstall()`), used by `WebUtilH2Test` and others in
  skyve-war. `UtilImpl.SMTP_TEST_BOGUS_SEND` logs and skips the send; `sendMail` then returns normally.

### "Is the user online"

`PushMessage.RECEIVERS` is a `ConcurrentLinkedQueue<PushMessageReceiver>`; each receiver has `forUserId()` and
`isStale()`. `SseClientHandler` (skyve-web) registers one per open `/sse/stream` and the reaper removes stale ones.
"Online" for the digest is: some receiver with `forUserId()` equal to the user's id and `!isStale()`.
`EXTTest` shows how tests add stub receivers. An idle tab that keeps its stream open counts as online (see
[Better engineering notes](#better-engineering-notes)).

### `admin.User` and the embedded preference

- `User.xml` extends `UserProxy` (`ADM_SecurityUser`, `strategy="mapped"`, `<cache>reference</cache>`), which holds
  `userName`, `contact`, `inactive`. `User` adds `roles` (child `UserRole`, `roleName` text 60, stored as
  `module.Role`), `groups` and `dataGroup`.
- The generator supports `type="embedded"` associations (`OverridableDomainGenerator`, a Hibernate `<component>` whose
  columns are named `<embeddedColumnsPrefix>_<attribute>` in the enclosing table). The embedded document must be
  `<persistent />` and have no relations; `AllAttributesEmbedded` is the example.
- **`upsertBeanTuple` excludes embedded associations** (`AbstractHibernatePersistence`), so it cannot write the column.
  The precedent for updating chosen columns without a full save is a hand-written `newSQL("update ... where bizId = :id")`,
  as `ExportDocumentsToArchiveJob.softDeleteDocument` does. `upsertBeanTuple` bumps `bizVersion`; a plain SQL update does
  not unless it says so.
- `LocalDataStoreRepository.populateUser` shows how Skyve reads a user's roles in SQL: the user's `ADM_SecurityUserRole`
  rows union the roles of the user's groups (`ADM_SecurityUser_groups`, `ADM_SecurityGroup`, `ADM_SecurityGroupRole`), with
  `u.inactive`, `u.dataGroup_id` and, in multi-tenant mode, `u.bizCustomer = ?`.
- `UserImpl.canTextSearch()` is `!Collections.disjoint(customer.getTextSearchRoles(), roleNames)`; `canUseCockpit()` (C1)
  has the same shape with `<cockpitRoles>`.

### Record access

`WebUtil` (the code that opens an edit view) retrieves the bean with `persistence.retrieve(document, bizId)` and then asks
`user.canReadBean(bizId, bizModule, bizDocument, bizCustomer, bizDataGroupId, bizUserId)`, taking all five from the
retrieved bean. `retrieve` alone checks no document privilege (it applies only the scope filters of the persistence's
user), so a read check for a record thread must call `canReadBean` as well. `canReadBean` is on the public `User`
interface, so it also works for another user obtained from `ProvidedRepository.retrieveUser(principal)`.

### The router, for the `?t=` link

- `WebAction` already has `c`, meaning **calendar** (`l` list, `c` calendar, `t` tree, `m` map, `e` edit).
  `skyve-war/src/main/webapp/home.jsp` does `WebAction.valueOf(a)`, so an unknown `a` throws, and `a=c` selects the
  calendar route.
- `home.jsp` reads the parameters `a m d q i c b`, selects a route by `RouteCriteria` and forwards the request with its
  query string to the outcome page (`desktop/home.xhtml` for SmartClient; the PrimeFaces pages for the others, whose
  `f:viewParam`s are `a m d q i`). Unknown parameters are ignored and kept. `loggedIn.jsp` and
  `WebUtil.appendRequestParameters` carry every parameter except `c` through sign-in.
- `t` is not a parameter of any page. So `?t=<thread id>` survives sign-in and reaches the page, where the cockpit entry
  (which runs on every signed-in page) can read it from `location.search`. See [Open questions](#open-questions) 1.

### Tests available to C2

`CaptureMailService`; `PushMessage.RECEIVERS` stubs (`EXTTest`); `AbstractH2Test`, `AbstractH2TestTruncate`,
`AbstractSkyveTest` in `skyve-war/src/test/java/{util,modules/test}`; the `test2` customer
(`CustomerOverrideH2Test`) for a second customer; the SAIL harness with `<viewRoles>` users, the `Tabs` browser control
and custom `<call>` classes (docs/sail.md). `UtilImpl.inject(job)` is how `AbstractSkyveJob.execute(context)` injects a
job's CDI fields, and tests can do the same.

## Implementation plan

### Running it: parallel streams

C2 is built as C0 and C1 are: sub-agents in parallel streams, each in its own worktree and rsync'd Maven mirror, merged
into `cockpit` by the orchestrator after its gate. The rules of plan_cockpit.md "Running it: parallel streams" apply:

- Branches `cockpit-<stream>` off `cockpit`, worktrees `~/skyve-cockpit-<stream>`. The plan changes only on `cockpit`, by
  the orchestrator.
- Maven runs in the stream's own mirror; SAIL and WildFly on the stream's own port offset.
- Streams touch only the files they own. A stream that needs a change elsewhere asks the orchestrator.
- Built artefacts (both `skyve-min.js` bundles, skyve-vue's output in skyve-web) are rebuilt by the orchestrator once, at
  the end of the phase. `WEB_RESOURCE_FILE_VERSION` is not changed. The generated domain is the exception: S9 owns it and
  commits it.
- The orchestrator merges one stream at a time. Streams that add i18n keys append their own block, with a prefix of
  their own, to the end of `skyve-war/src/main/java/resources/i18n.properties`; the orchestrator keeps both blocks when
  two merges touch the end of the file.
- Product-code streams on Opus; reviews on Sonnet at high effort, with one Opus correctness review for the phase.
- Each stream's gate: its tests and the tests named in its steps, in its mirror; a review; the fixes; the gate run again
  after the fixes.

#### Contracts fixed here

So that streams need not wait for each other. All names below are final unless the orchestrator changes them for all
streams at once.

**Constants** (one public final class in skyve-ext's cockpit package, `MessageLimits`, created by S10; S8 and S9 do not
use it):

| Constant | Value | Source |
|---|---|---|
| Edit and delete window | 15 minutes | decision 6 |
| Export delay | 20 minutes | decision 51 |
| Maximum text length | 8,000 characters | decision 27 |
| Mentions per message | 20 distinct users | decision 48 |
| Mention list size | 8 | decision 48 |
| Excerpt in a notification and in the digest | 300 characters | decision 49 |
| Page size of a thread | default 30, at most 100 | **Proposed** |
| Channel members | at most 500 | **Proposed**; see Open questions 5 |

**Documents and attributes**: the tables in [The documents](#the-documents). S9 writes the metadata exactly as listed; S10,
S11 and S13 code against the generated classes.

**Settings** (installation-wide, in the `cockpit` object of `skyve.json`, read into `UtilImpl` by S9 as C1 reads
`notificationRetentionDays`): `cockpit.digestIntervalMinutes` (default 15), `cockpit.digestDelayMinutes` (default 30),
`cockpit.digestIncludesText` (default true).

**The `/cockpit` calls and their JSON**: [The `/cockpit` calls](#the-cockpit-calls). S10 builds the servlet side and S12
the client side against that section, with a stand-in server on the dev page.

**The Java contract between S10, S11 and S13** (**Proposed** names):

- `InternalCockpit` (C1, decision 67 of plan_cockpit.md) gains `CockpitMessages messages()`. Nothing is added to the
  public `Cockpit` or to `CockpitInjectable` in C2 (Q9).
- `CockpitMessages` has one method per call below, named as the call (`threads`, `recordThread`, `createThread`,
  `messages`, `markRead`, `post`, `edit`, `delete`, `settings`, `join`, `leave`, `members`, `changeMembers`, `handOver`,
  `users`), each taking the signed-in `User` first; and `MessageAudit audit(User auditor)`.
- `MessageStore` (S10, package-private to the messaging package except where S13 needs it) is the merged read, with no
  access check; callers check access first. `page(customerName, threadId, before, beforeId, limit)` returns the newest `limit`
  messages of a thread strictly older than `(before, beforeId)` by `(createdTime, bizId)` (decision 63 of
  plan_cockpit.md), merged and ordered, with the deletion overlay not applied.
  `search(customerName, criteria, before, beforeId, limit)` does the same across threads for auditors. Both return `MessageRow`
  values holding the fields of `Message` plus an `archived` flag.
- `MessageAudit` (interface, S10 creates it with a stub implementation `MessageAuditImpl` that throws
  `UnsupportedOperationException`; **S13 owns the file from then on**): `search(criteria, before, beforeId, limit)` and
  `openThread(threadId, before, beforeId, limit)`, each writing its `MessageAuditLog` row as described in
  [Auditing](#auditing).
- The digest (S11) is called by the C1 reminder job as `CockpitDigest.run(customer, now)`; S11 owns the class and the
  one call in the job.

**The push items** are C1's: `PushMessage.cockpit("messages", threadId)` and `PushMessage.cockpit("activity")`. A cockpit
push always names its users.

**Router parameter**: `t=<thread id>`, a plain query parameter read by the cockpit entry (S12). No `WebAction` change.

**i18n key prefixes**: documents `admin.message*` (S9); admin views `admin.messageAudit*` and `admin.messageChannel*`
(S13); digest `cockpit.digest.*` (S11); panel strings `cockpit.messages.*` (S12, in `src/cockpit/strings.js`; S14 copies
them into the skyve-web bundles).

#### C1 pieces that C2 extends

| C1 piece | C2 change | Stream |
|---|---|---|
| `Notification` document and interface | Add `linkMessageId` and `digestedTime` | S9 |
| The code that creates a notification (`notify(...).send()`) | Factor out a method that fills a `Notification` row for a given persistence without committing or pushing, so that posting creates its notifications inside its own transaction. `send()` calls it. | S10 |
| `InternalCockpit`, `DefaultCockpit`, `CockpitStaticSingleton` | `messages()` accessor (Q9) | S10 |
| `CockpitServlet` routing | New paths under `/cockpit/threads`, `/cockpit/messages`, `/cockpit/users`; counts' `messages` filled | S10 |
| The reminder job | One call to `CockpitDigest.run` per customer, on the digest cadence | S11 |
| `UtilImpl` cockpit settings, sample `skyve.json` | Three digest settings; an `admin.Message` archive example | S9 |
| `AppConstants` | Five document names | S9 |
| The panel (`src/cockpit/`), `strings.js` | The Messages tab replaces "coming" | S12 |
| `SKYVE.cockpit.context`, `changed(item)` | Used as C1 defined them; no change | none |
| Admin module metadata (`admin.xml`) | Documents, the `MessageAuditor` role, privileges, menu, queries | S9 |

### The documents

All are in the admin module, persistent, `<audited>false</audited>` (they are not business data, and an audit row per
message would double the volume), with no role privileges: users reach `MessageThread`, `MessageThreadMember`,
`Message` and `MessageDeletion` only through `/cockpit`. Persistence `save` checks no document privilege, and the
messaging service reads and writes with its own elevated persistence (`AbstractPersistence.newInstance()` with a
`SuperUser` of the signed-in user's customer, as C1 does), restricting every query and every by-id read to the user's
customer and membership. The exceptions are the grants decision 29 names, in [Auditing](#auditing).

Attributes that refer to other rows are plain `id` attributes, not associations. **Proposed**, for the same reasons as
C1's `Notification`: no foreign key can block the archive job's hard delete of an exported `Message`, an archived JSON
line stays flat, and the Lucene converter reads plain values. Queries join by id in BizQL or SQL.

`personal` sensitivity is on message text and on anything that quotes it, as C1 did for notification text. `<index>` in
Skyve metadata is per attribute; there is no composite index.

**`MessageThread`** (`ADM_MessageThread`)

| Attribute | Type | Notes |
|---|---|---|
| `kind` | enum `direct`, `channel`, `record` | C4 adds `assistant` |
| `title` | text 100 | Channel name; null otherwise |
| `ownerUserId` | id, index `database` | Channel owner; null for the other kinds |
| `directKey` | text 73, index `database` | `direct` only: the two user ids, sorted and joined with `:`; finds an existing direct thread |
| `aboutModuleName` | text 128 | `record` only: the retrieved bean's own `bizModule` |
| `aboutDocumentName` | text 128 | `record` only: the bean's own `bizDocument` |
| `aboutBizId` | id, index `database` | `record` only |
| `aboutBizKey` | text 1024, `personal` | The record's bizKey when last seen |
| `aboutDeleted` | boolean, default false | Set when a read finds the record gone (decision 28); cleared if it is found again |
| `lastMessageTime` | timestamp, index `database` | Orders the thread list |

`bizKey` expression: the title, or the kind and the id for the others (not the record's bizKey, which is personal).

**`MessageThreadMember`** (`ADM_MessageThreadMember`)

| Attribute | Type | Notes |
|---|---|---|
| `threadId` | id, required, index `database` | |
| `userId` | id, required, index `database` | |
| `lastReadTime` | timestamp | Messages created after it are unread |
| `unreadCount` | integer, default 0 | The badge sums it; the counter always increments, muted or not |
| `muted` | boolean, default false | Muted threads notify nobody (decision 30) and are left out of the badge (**Proposed**) |
| `notifyAll` | boolean, default false | "Notify me of every message" (decision 30) |

The service keeps `(threadId, userId)` unique; a document-level unique constraint is checked by query on save, not by the
database, so concurrent adds are serialised by the service (below).

**`Message`** (`ADM_Message`), `ArchiveableBean`

| Attribute | Type | Notes |
|---|---|---|
| `threadId` | id, required, index `database` | |
| `authorUserId` | id, required, index `database` | |
| `authorName` | text 200, `personal` | The author's contact name at posting time, so the message reads after the user is deleted (**Proposed**; `Audit` stores `userName` for the same reason) |
| `text` | memo, required, `personal`, index `none` | At most 8,000 characters, checked by the service. A `memo` rather than `text` 8000 because some databases cap `varchar` below that |
| `mentionedUserIds` | text 800 | Comma-separated user ids, at most 20 (20 x 36 + 19 = 739). **Proposed**: a child document per mention would add up to 20 rows to every message, and the list is only read with its message |
| `aboutModuleName`, `aboutDocumentName`, `aboutBizId` | text 128, text 128, id | An optional record link (decision text "Messages (C2)"; set by `@this`) |
| `aboutBizKey` | text 1024, `personal` | The record's bizKey at posting time |
| `createdTime` | timestamp, required, index `database` | Set by the server. The export rule and thread paging use it |
| `editedTime` | timestamp | Set by an edit |
| `archiveTimestamp` | timestamp | As `MailLog` |
| `archiveFilename` | text 500 | As `MailLog` |

`bizKey` expression: `{authorName} at {createdTime}` with `sensitivity="personal"`, as `Audit` does. Implements
`org.skyve.domain.app.admin.Message` and `org.skyve.archive.support.ArchiveableBean`.

**`MessageDeletion`** (`ADM_MessageDeletion`), kept forever in the database, not archived

| Attribute | Type | Notes |
|---|---|---|
| `messageId` | id, required, index `database` | |
| `threadId` | id, required | |
| `deletedByUserId` | id, required | |
| `deletedByName` | text 200, `personal` | |
| `deletedTime` | timestamp, required | |

**`MessageAuditLog`** (`ADM_MessageAuditLog`), immutable, `ArchiveableBean`

| Attribute | Type | Notes |
|---|---|---|
| `auditorUserId` | id, required, index `database` | |
| `auditorName` | text 200, `personal` | |
| `timestamp` | timestamp, required, index `database` | |
| `action` | enum `search`, `openThread` | |
| `criteria` | memo, `personal` | The search criteria or the thread id, as JSON, with the page asked for |
| `threadId` | id | For `openThread` |
| `resultCount` | integer | Messages returned |
| `archiveTimestamp`, `archiveFilename` | as `Message` | **Proposed**: the attributes and the interface now, so that archiving the log later is a configuration change; no converter or configuration entry in C2 |

Roles get `_R__C` only (see Auditing); no create, update or delete privilege, and no view with a Save.

**Embedded preference on `admin.User`**

- A document `CockpitPreferences` (`<persistent />`, no relations) with one attribute, `digest` (boolean, no default).
  **Proposed** name.
- `User.xml` gains `<association name="cockpit" type="embedded" embeddedColumnsPrefix="cockpit">` to it. The column is
  `ADM_SecurityUser.cockpit_digest`. A null value counts as on, so users that exist before C2 get the digest
  (decision 17). The edit view of `admin.User` is not changed.
- The panel changes it through `/cockpit`, by a hand-written SQL update of the one column:
  `update ADM_SecurityUser set cockpit_digest = :v, bizVersion = bizVersion + 1 where bizId = :id` (and the customer, in
  multi-tenant mode). **Proposed**: `bizVersion` is bumped, as `upsertBeanTuple` does, so that an administrator who has
  the user open gets an optimistic lock failure on Save rather than silently writing back the old preference. This is a
  user's own, rare action; plan_cockpit.md's objection to bumping `bizVersion` is to *scheduled* writes, and nothing
  scheduled writes here.
- Reads (the digest, `GET /cockpit/preferences`) are by SQL too, never through the cached `admin.User` entity.
  `UserProxy` is in the `reference` second-level cache; step 5's H2 test checks that the update is visible to a later
  persistence read of the user, and if it is not, the plan's rule that all cockpit reads of this column are by SQL
  stands.
- The panel needs this value and a way to set it; see `GET`/`POST /cockpit/preferences` below.

**Changes to C1's `Notification`**: `linkMessageId` (id, index `database`) and `digestedTime` (timestamp). Both nullable.
Message notifications use C1's kinds `message` and `mention`, `linkThreadId` set, `title` = the thread's name (a
direct thread: the author's name), `text` = the first 300 characters of the message with "..." appended if cut,
`fromUserId`/`fromName` = the author. No stored English sentence: the panel and the digest choose the wording from the
kind. `linkMessageId` is what lets an edit refresh the excerpt and a delete remove it (see
[Editing and deleting](#editing-and-deleting)). The `Notification` document's own sensitivity (`personal` on `text`) is
C1's.

**Transient documents** for the admin views (no table): `MessageAudit` (the auditor's search criteria and result grids)
and `MessageChannelList` (the administrators' list of channels), as `AuditList` is. S9 writes their metadata; S13 writes
their views and list models.

**The `MessageAuditor` role** in `admin.xml`, given to no existing role or group (decision 29). Privileges:
`MessageAuditLog _R__C`, `UserProxy _R__C` (the criteria pickers), `MessageAudit _____` and `MessageChannelList _____`
with `modelAggregateAccess` to their list models (as `AuditManager` does for `ArchivedAuditListModel`), and menu items
"Message audit", "Channels" and "Message audit log". `SecurityAdministrator` gets `MessageAuditLog _R__C`,
`MessageChannelList _____` with its model access, and the "Channels" and "Message audit log" menu items, and nothing on
`MessageAudit`. **Proposed**: "administrators" in decision 29 means `SecurityAdministrator`.

### The `/cockpit` calls

C2 adds these to C1's servlet. The same rules apply: `GET` and `POST` only; every call refuses a public user and a user
without `canUseCockpit()`; every `POST` is CSRF-checked with the per-session token; the JSON is written with Skyve's
`JSON` utility; an `error` answer is a string that never carries internals; a `POST` body is JSON.

| Call | Does |
|---|---|
| `GET /cockpit/threads?q=&before=&beforeId=&limit=` | The user's threads, most recent message first. `before` and `beforeId` are the `last` time and id of the oldest thread shown; the answer holds those strictly older by `(last, id)`, as C1's notification paging does (decision 63). `q` matches thread names, case-insensitively, applied in memory after names are resolved (**Proposed**: a user has hundreds of threads at most). Threads with no message are left out, except channels (**Proposed**) |
| `GET /cockpit/threads/record?module=&document=&bizId=` | The thread of a record, after the read check, or `{"thread": null}`. Used for "This record" |
| `POST /cockpit/threads` | Create a thread. `{"kind":"direct","user":id}` answers the existing direct thread if there is one. `{"kind":"channel","title","members":[id...]}` makes a channel, owned by the caller. Record threads are made by the first post, not here |
| `GET /cockpit/threads/{id}/messages?before=&beforeId=&limit=` | A page of messages, newest first. `before` and `beforeId` are the `created` time and id of the oldest message shown; the answer holds those strictly older by `(created, id)` (decision 63). Pure: it marks nothing read |
| `POST /cockpit/threads/{id}/read` | Marks the thread read for the caller (see [Reading](#reading)). **Proposed**: separate from the `GET` so that no `GET` changes state, since decision 46 checks `POST`s only |
| `POST /cockpit/messages` | Post a message |
| `POST /cockpit/messages/{id}/edit` | Edit text (within the window) |
| `POST /cockpit/messages/{id}/delete` | Delete |
| `POST /cockpit/threads/{id}/settings` | `{"muted"?, "notifyAll"?}` |
| `POST /cockpit/threads/{id}/join` | Follow a record thread (**Proposed**: needed for "chose to follow it", which the record threads section of plan_cockpit.md describes) |
| `POST /cockpit/threads/{id}/leave` | Leave a thread; refused for the owner of a channel |
| `GET /cockpit/threads/{id}/members` | The members |
| `POST /cockpit/threads/{id}/members` | `{"add":[id...],"remove":[id...]}`; the owner of a channel only |
| `POST /cockpit/threads/{id}/owner` | `{"user":id}`: hand a channel to another member; the owner only |
| `GET /cockpit/users?q=&thread=` or `...&module=&document=&bizId=` | The user directory for `@` mentions and for choosing people (decision 48) |
| `GET /cockpit/preferences`, `POST /cockpit/preferences` | `{"digest": true|false}`; **Proposed**, the call decision 17 and "A user can turn the digest off for themselves in the panel" need |

`GET /cockpit/counts` (C1) now returns the real `messages`: the sum of `unreadCount` over the user's memberships that are
not muted.

The JSON shapes:

```
thread:    {"id", "kind": "direct" | "channel" | "record", "name",
            "members": 3, "member": true | false, "owner": true | false,
            "unread": 2, "muted": false, "notifyAll": false, "last": ISO timestamp | null,
            "about": {"module", "document", "bizId", "bizKey", "deleted": true | false} | null}
threads:   {"items": [thread...], "more": true | false}
member:    {"id", "name", "owner": true | false}
members:   {"items": [member...]}
message:   {"id", "thread", "author": {"id", "name"}, "text": string | null,
            "mentions": [{"id", "name"}...],
            "about": {"module", "document", "bizId", "bizKey"} | null,
            "created": ISO timestamp, "edited": ISO timestamp | null,
            "deleted": true | false, "editableUntil": ISO timestamp | null}
messages:  {"items": [message...], "more": true | false, "readUpTo": ISO timestamp | null}
user:      {"id", "name", "canMention": true | false,
            "reason": null | "not_member" | "cannot_read"}
users:     {"items": [user...]}
posted:    {"message": message, "thread": thread,
            "dropped": [{"id", "name", "reason": "not_member" | "cannot_read" | "direct" | "limit" | "ineligible"}...]}
preferences: {"digest": true | false}

POST bodies: threads as above; messages {"thread": id | null, "about": {"module","document","bizId"} | null,
"text", "mentions": [id...], "link": {"module","document","bizId"} | null}, exactly one of "thread" and "about"; edit
{"text"}; settings, members, owner, preferences as above; read, delete, join and leave {}.
```

Notes on the shapes:

- `thread.name` is the title (channel), the other person's name (direct) or the record's bizKey (record, prefixed by the
  panel's "deleted record" wording when `about.deleted`).
- `thread.member` is false only for a reader of a record thread who has not joined: no unread count (`unread` is 0) and
  `read` does nothing for them.
- `message.text` is null when `deleted` is true. **A member never receives the text of a deleted message**, whatever the
  stores hold; an auditor's answer adds `"deletion": {"by": {"id","name"}, "at": ISO}`.
- `message.editableUntil` is non-null only for the author's own message while the window is open and the message is not
  archived. The client hides the buttons when its clock passes it; the server enforces the window whatever the client
  does.
- `users.items[].name` and `id` are all a directory entry carries that is about the person (no email, user name or
  roles, decision 48). **Proposed**: `canMention` and `reason` are added, because decision 48 says the list shows
  non-members greyed out and a record-thread poster is warned before posting; neither reveals more than the caller can
  already know about their own thread or record. `thread` or `module`/`document`/`bizId` in the query says which
  context to judge.
- `posted.dropped` is how the server's "drops, with a warning" (decision 48) reaches the user. The server also logs a
  warning for each.
- Status codes: 400 for a bad body (blank or over-long text, more than one of `thread` and `about`), 403 for no access
  or a failed CSRF check, 404 for an unknown or inaccessible thread (the same answer for both, so ids cannot be probed),
  409 for an edit or delete outside the window, 200 otherwise.

### Posting

`CockpitMessages.post(user, ...)` runs one transaction on an elevated persistence, as C1's `send()` does, and pushes on
the statement after the commit (decision 15), so a failed commit pushes nothing:

```java
AbstractHibernatePersistence p = null;
try {
    p = (AbstractHibernatePersistence) AbstractPersistence.newInstance(); // not bound to the thread
    p.setUser(new SuperUser(user));
    p.begin();
    // 1 to 8 below
    p.commit(false);
    EXT.push(...); // the statement after the commit
}
catch (Exception e) { rollbackQuietly(p); throw e; }
finally { closeQuietly(p); }
```

Steps inside the transaction:

1. **Find the thread.** With `thread`: the caller must be a member, or the thread is a record thread the caller can read
   (see [Record threads](#record-threads-and-deleted-records)). With `about`: resolve the record, check the caller can
   read it, and find or create its record thread (a lock on the record's identity serialises two first posts). A
   missing thread, or one the caller may not use, is the same 404.
2. **Validate the text**: not blank after trimming, at most 8,000 characters, no NUL characters. The server stores the
   text as typed.
3. **Judge each mention** (see [Mentions](#the-user-directory-and-mentions)); the survivors are the message's
   `mentionedUserIds`. Dropped ones are reported in `posted.dropped`.
4. **Insert the `Message`**: `createdTime` is the server's clock, `authorName` the caller's contact name, `link` filled
   from the retrieved record (module, document, bizId, bizKey) after the same read check.
5. **Update the thread** `lastMessageTime`. In a record thread, make the author, and each surviving mention, a member
   (a joined reader becomes a member by posting).
6. **Add 1 to the unread counter of every other member** in one statement:
   `update ADM_MessageThreadMember set unreadCount = unreadCount + 1 where threadId = :t and userId <> :author`
   (customer-restricted by the thread). The counter rises for muted members too.
7. **Create the notifications** (decision 30), by the factored method of C1 on this persistence, with `linkThreadId`,
   `linkMessageId`, the excerpt, and the *recipient's* `bizUserId` and `bizDataGroupId`:
   - a direct thread: the other member;
   - a channel or record thread: each mentioned member, as `mention`; and each member with `notifyAll`, as `message`,
     unless already mentioned (one notification per person per message);
   - never the author, and **never a member who muted the thread**. Decision 30 says muted threads notify nobody, so a
     mention does not override a mute (see [Open questions](#open-questions) 4).
8. The author's own last-read time is set to the message's time and their counter stays 0.

After the commit, push `messages` with the thread id to every member (the author included, so the author's other tabs
update), and `activity` to each notified user. A push can carry a user list of hundreds; the cockpit's push helper refuses
an empty one (C1).

**Concurrency.** The counter update is atomic in the database. Adding members and creating a direct thread or a record
thread are serialised in the JVM by a lock keyed by the thread's identity (`directKey`, or the record's module, document
and bizId), which is enough because push is single-server (decision 4). The second caller finds the first's row.

**Failure.** Anything that throws rolls the whole transaction back: no message, no counter change, no notification, no
push. The panel keeps the user's draft (C1's rule for failed user actions).

### Reading

`CockpitMessages.messages(user, threadId, before, beforeId, limit)`:

1. Check access (membership, or the record-thread rule) on every call. Never touch the archive before it passes.
2. `MessageStore.page(...)` returns the merged page (next section).
3. One query over `MessageDeletion` with the page's message ids marks each deleted message; its `text` is dropped.
4. Author and mention names are resolved in one query over `admin.UserProxy` and the contact names for the ids on the
   page; an id that no longer resolves shows the stored `authorName`.
5. The answer's `readUpTo` is the member's `lastReadTime` as it stands (so the panel can draw the "new messages" line).

`POST /cockpit/threads/{id}/read` (members only) sets `lastReadTime` to now, `unreadCount` to 0, marks the caller's
notifications with that `linkThreadId` read, and pushes `messages` (with the thread id) and `activity` to the caller, so
their other tabs update. The panel calls it when it opens a thread, and again only when a fetch brought messages it had not
shown, while the panel is open and the thread is on screen, so the push it causes does not loop.

**The merged read.** This is where the code contradicts the sketch in plan_cockpit.md ("when it runs past the oldest row
there it carries on from Lucene"). Export batches have no ordering and the retention delete goes batch by batch, so the
database is not a contiguous suffix of a thread: it can lack rows in the middle that the archive has. A read that
switches to Lucene only after the oldest database row would skip them. **Proposed**: on every page, ask both stores for
the newest `limit` rows strictly older than `(before, beforeId)` and take the newest `limit` of the union (Skyve's
`Timestamp` has whole seconds, so equal times are common: decision 63):

1. Database: `Message` rows of the thread with `createdTime < before or (createdTime = before and bizId < beforeId)`,
   ordered by `createdTime` then `bizId`
   descending, `limit` rows, through the elevated persistence (customer-restricted).
2. Archive (only when `Util.getArchiveConfig().findArchiveDocConfig(AdminDocument.MESSAGE)` is present): a Lucene
   search, **sorted by `createdTime_sort` descending**, of `threadId = :t` and `bizCustomer = :c` and
   `createdTime < :before or (createdTime = :before and bizId < :beforeId)` and not any of the ids the database page
   returned, `limit` hits, sorted by `createdTime_sort` then `bizId` descending. This needs a new
   `ArchiveRetriever.retrieveAll(docConfig, filter, sort, maxResults)` (S8). The Lucene filter always carries the thread
   and customer terms: the index is shared by every customer and by every thread.
3. Union, remove duplicates by bizId (the database row is preferred: an exported message is no longer editable, so both
   copies are the same), sort by `createdTime` then `bizId` descending, keep `limit`. `more` is true when either store
   had more than it returned.

Only the archive hits that survive the cut are read from the files. A missing index or archive directory
(`IndexNotFoundException` is already handled by the retriever) means the page comes from the database alone. The ehcache in
`ArchiveRetriever` keys on file and offset, so a cached message may be shown after it was deleted; the deletion overlay is
applied after the merge, not before, so that cannot leak text.

### Editing and deleting

Both are `POST`s and run one elevated transaction, pushing `messages` after the commit.

- **Rule.** Only the author may edit or delete, and only while `now < createdTime + 15 minutes` **and**
  `archiveTimestamp` is null (**Proposed**: the second test is a belt and braces for a mis-configured archive, where
  the converter is missing and rows export at once; see [Current state observed](#current-state-observed)). Otherwise 409.
- **Edit.** Replace `text` (same validation), set `editedTime`. The mentions and the notified people do not change: **Proposed**,
  an edit sends no new notification, and an `@name` typed in an edit is ordinary text. Update the `text` excerpt of every
  `Notification` with this `linkMessageId`, so the digest and the Activity tab never show the pre-edit text.
- **Delete inside the window**: remove the row. A message that was never exported never reaches the archive. Remove every
  `Notification` with this `linkMessageId`. Take 1 off `unreadCount` of the members whose `lastReadTime` is before the
  message's time (and whose count is above 0), so the badge does not count a message that is gone.
- **Delete after the window** (decision 8): write a `MessageDeletion` and leave the row. Remove the notifications and
  adjust the counters as above. The message reads as "message deleted" in both stores from then on, because the overlay is
  applied to every page. If the row was already exported, the archive line keeps the content, which is what the auditor
  sees.
- A thread whose newest message is deleted keeps its `lastMessageTime`.

### Channels

- **Anyone who can use the cockpit creates a channel** and owns it (decision 47). The title is required, 1 to 100
  characters after trimming. Titles need not be unique (channels are private). The creator is a member.
- **Members** are chosen from the user directory (the same query as mentions, so the same customer, data group, active
  and cockpit-role rules, checked on the server again). The owner adds and removes. A person added gets a member row with
  `lastReadTime` now and counter 0, and can read the thread's earlier messages (**Proposed**, see
  [Open questions](#open-questions) 3). A person removed loses access at once; their notifications with that
  `linkThreadId` are deleted.
- **Hand over.** The owner names another member; `ownerUserId` changes. A member can leave; the owner can leave only after
  handing the channel on, so a channel always has an owner who is a member. Nothing deletes a channel (messages are kept
  forever).
- **Administrators** list channels and members through `MessageChannelList` and cannot add themselves (decision 47).
- A channel is limited to 500 members (**Proposed**); a fuller channel refuses further adds with a message.

### Record threads and deleted records

- **Identity.** A record thread is keyed by the retrieved bean's own `bizModule`, `bizDocument` and `bizId`, not by the
  names the client sent (docs/ai/learnings.md: judge a check against what will run, not against identifiers the client
  chose). Only persistent documents have threads. A document viewed through a referencing module, or a derived document
  reached by its base, therefore finds one thread.
- **The read check, on every read, post and `users` call**: retrieve the bean by `persistence.retrieve(document, bizId)`
  on the elevated persistence (customer-filtered), then `user.canReadBean(bizId, bean.getBizModule(),
  bean.getBizDocument(), bean.getBizCustomer(), bean.getBizDataGroupId(), bean.getBizUserId())`, as `WebUtil` does when it
  opens a view. For another user (a mention), the same call on `ProvidedRepository.retrieveUser(principal)`.
- **Readers and members.** Anyone who passes the check may read the thread (decision 3). A reader who is not a member sees
  no unread tracking (`member: false`). A member is made by posting, by a mention, or by `join`. **Proposed**: a member
  who has lost read access to a record that still exists gets 403 on that thread until they can read it again.
- **Created by the first post** on a record (the `about` form of `POST /cockpit/messages`). With an edit view open, "This
  record" shows its thread or "Start a discussion" (a record that has no bizId yet offers nothing; `@this` on an unsaved
  record warns and inserts nothing, in the client).
- **Deleted records** (decision 28). When a read finds the record absent, the thread is shown as belonging to a deleted
  record: `about.deleted` is true, readable by its **members** and by message auditors, and not by a non-member reader
  (who can no longer prove they could read the record). `aboutDeleted` is saved so that the thread list can show it
  without retrieving every record, and is re-evaluated at every open. `aboutBizKey` is refreshed when the record is found
  and its bizKey has changed. No interceptor on delete is added.
- A mention in a record thread whose target cannot read the record is dropped with reason `cannot_read` and reported
  before posting through `users` (`canMention: false`, `reason: "cannot_read"`).

### The user directory and mentions

`GET /cockpit/users?q=&thread=` (or with the record's `module`, `document` and `bizId` when it has no thread yet)
answers up to 8 `{id, name, canMention, reason}`. The rules (decisions 23 and 48):

- **Who**: users of the caller's customer; if the caller has a data group, only users with that `dataGroup`; active
  (`inactive` is not true); the caller excluded; and able to use the cockpit. **Proposed** query: one SQL statement on the
  elevated persistence, built from the pattern of `LocalDataStoreRepository.populateUser`, selecting distinct `u.bizId` and
  `c.name` from `ADM_SecurityUser u` joined to `ADM_Contact c`, `where` the customer (multi-tenant), `u.inactive` is not
  true, the data group matches when the caller has one, `lower(c.name) like :q or lower(u.userName) like :q` (a `q`
  of one character already matches, "from the first character typed", with `%`, `_` and `\` escaped), **and** the user has a
  cockpit role, either `exists` a `ADM_SecurityUserRole` row with `roleName in (:cockpitRoles)` or a group whose
  `ADM_SecurityGroupRole` row has one, ordered by `c.name`, `limit 8`. The role test is inside the query, not applied
  after the limit, so the first 8 by name are the first 8 who qualify. `:cockpitRoles` are the customer's `<cockpitRoles>`
  as `module.Role` strings.
- **Judged against the context** (the thread, or the record), setting `canMention` and `reason` on each entry: in a channel
  only members can be mentioned (`not_member`); in a record thread or a record without a thread, a person who cannot read
  the record (`cannot_read`, by `canReadBean` as that user); in a direct thread a mention adds no one, and the panel does
  not offer the list.
- **On every post**, the server judges each mention again, whatever the client sent, with the same rules plus: the user
  exists in the customer and the data group, is active and has a cockpit role (`ineligible` otherwise). A message
  mentions at most 20 distinct people; a person mentioned twice is notified once; beyond 20 the rest are dropped
  (`limit`). In a direct thread every mention is dropped (`direct`). The message still posts with its text as typed.
- In a channel, mentioning a non-member **drops** the mention and the message posts (**Proposed**: decision 48's "drops,
  with a warning" and the older line in plan_cockpit.md, "refused with a message saying so", differ; this plan follows
  the decision and the panel says in words that the person is not a member and was not notified). See
  [Open questions](#open-questions) 7.
- A mentioned person in a record thread becomes a member; in a channel, a mentioned member is notified (`mention`).
- `@this` is the client's: it puts the open record's bizKey in the text and sends `link` so the message carries the record
  link; the server fills `aboutBizKey` from the record after the read check, and ignores a `link` the caller cannot read
  (the message posts without it, and `posted` says nothing more).

### The archive pipeline

**1. The export rule** (decisions 16 and 51), in `DocumentConverter`:

```java
default void restrictExport(@Nonnull DocumentFilter filter, @Nonnull Timestamp now) {
    // nothing to restrict by default
}
```

`ExportDocumentsToArchiveJob.getDocumentsToExport` calls `converter.ifPresent(c -> c.restrictExport(query.getFilter(),
now))` after `addNull(archiveTimestamp)`. `now` is one `Timestamp` taken once per batch. It is a filter on the query, not a
per-row check, so every row a batch returns is exportable and young messages never fill a batch. `deleteExportedDocuments`
is untouched. The Javadoc says what the method may do (add conditions only), when it is called (each batch, before the
rows are read) and that the default adds none.

`MessageDocumentConverter.restrictExport` adds `filter.addLessThan(Message.createdTimePropertyName, new
Timestamp(now.getTime() - MessageLimits.EXPORT_DELAY_MILLIS))`.

**2. Export for every customer.** `ExportDocumentsToArchiveJob.execute` loops over the customers when
`UtilImpl.CUSTOMER == null`: for each name in `ProvidedRepository.getAllCustomerNames()`, a `SuperUser` of that customer
is set on the job's persistence (`new SuperUser()` with `setCustomerName`, as `ArchiveSchedule.getUser` builds one), the
document is resolved in that customer, and the existing per-document steps run. The job's own user is restored in a
`finally`, because `AbstractSkyveJob` records the finished `Job` row with the persistence's user. A customer that lacks
the module or document is skipped with a log line. With `UtilImpl.CUSTOMER` set there is one pass, as now. **Proposed**
shape: C1's reminder job already loops customers as their super user; if C1 factored a helper for that, this uses it.
The time budget (`exportRuntimeSec`) is shared by all passes. Archive files are shared by customers (one per document per
day), which is fine because every line carries `bizCustomer`.

**3. The sorted archive search**: `ArchiveRetriever.retrieveAll(ArchiveDocConfig, LuceneFilter, Sort, int)`, the existing
method plus a `Sort`; the existing overload stays as it is.

**4. `MessageDocumentConverter`** (skyve-war, `modules/admin/Message/job/support/`), in the style of
`AuditDocumentConverter`:

- `handles(admin, Message)`.
- Indexes, all `TextField` with `Store.YES`: `bizId` (`Bean.DOCUMENT_ID`, with a `bizId_sort` doc values field),
  `bizCustomer` (`Bean.CUSTOMER_NAME`), `threadId`, `authorUserId`, `authorName`, `createdTime` (through
  `DocumentConverter.dateToString`, with `createdTime_sort`) and `text` (the whole message, for auditors' "contains").
  Not indexed: mentions, the record link, `editedTime`.
- `restrictExport` as above. `prepareForArchive` is the default.
- A message's text of up to 8,000 characters is one Lucene term under the keyword analyzer; Lucene's term limit is
  32,766 bytes, so the limit has a safe margin (8,000 characters are at most 24,000 bytes in UTF-8).

**5. Configuration.** An installation archives messages by adding `{"module": "admin", "document": "Message",
"directory": "message-archive", "retainDeletedDocumentsDays": 7}` to `archive.documents`. At about 1 KB a message, 200
users posting 100 messages a day make about 7 GB a year in one file per day.

### Auditing

Decision 29. The aim is "what did X say to Y" in a complaint or dispute, without ordinary administrators reading direct
messages.

- **The role** `MessageAuditor`, given to nobody by default. Its privileges are in [The documents](#the-documents).
- **What it reads.** Across the whole customer (data groups do not limit auditing), over the database and the archive,
  through `CockpitMessages.audit(user)`:
  - **Search** by author, by member, by thread, by date range and by text. Author and member are `UserProxy` pickers (an
    auditor needs former and inactive users, so the picker is the customer's whole user list, not the directory); thread
    is an id; text is "contains". The database side filters `Message` directly. The archive side is a Lucene filter with
    `bizCustomer`, `authorUserId`, `threadId` in (the member's threads), `createdTime` between, and `text` contains. A
    member filter resolves to the member's thread ids first; **Proposed**: more than 500 threads asks the auditor to
    narrow the search, because a Lucene `OR` is limited in clauses.
  - **Open a thread**: any thread of the customer, through `MessageStore.page` with the deletion overlay replaced by an
    auditor's: deleted messages show their text, marked deleted, with who deleted them and when.
- **Read only.** Auditors cannot post, edit or delete. No view has a Save, and the roles hold no create, update or delete
  privilege on any of the five documents.
- **The log, written before the read, in the same transaction.** One elevated transaction per request: insert the
  `MessageAuditLog` row (`resultCount` null), run the read, set `resultCount`, commit, and only then return the rows. If
  the insert or the commit fails the request fails and no row is returned, so **a read that is not logged does not
  happen**. **Proposed**: one log row per request, so scrolling a result list writes a row per page, and `criteria` holds
  the page asked for.
- **Views** (S13, **Proposed** shape): `MessageAudit` is a transient document with the criteria fields and a Search
  action over a `ListModel` that calls `audit(user).search`; opening a result shows the thread read-only in a second
  list model over `openThread`. `MessageChannelList` is a list model over a channels-only query (`kind = channel`, title,
  owner, member count, created, members' names cut at 200 characters), read only. The list of `MessageAuditLog` is a
  normal metadata query (`qMessageAuditLogs`) on the persistent document, newest first, read only.
- **Administrators without `MessageAuditor`** can list channels and their members, and the log if they are
  `SecurityAdministrator`, but have no route to a message: no privilege on `Message`, `MessageThread` content or
  `MessageDeletion`, no `/cockpit` access to threads they are not in, and the channel list shows no text.
- **Not included** (decision 29): a required reason for each read, and grants limited to one person or thread.

### The digest

Decisions 17, 30 and 49. Built in code, sent through the mail service, its wording in i18n keys.

**When.** The C1 reminder job runs every minute across the customers that have cockpit roles. It calls
`CockpitDigest.run(customer, now)` when `cockpit.digestIntervalMinutes` (default 15) have passed since the last run,
tracked in memory (a static timestamp; the first run after start-up is due). **Proposed**: in memory rather than by minute
of the clock, so that a missed minute does not skip a digest; because a digest is idempotent (it marks what it sends), an
extra run is harmless.

**Who and what, per customer, as its super user.** Select the `Notification` rows with `kind in (message, mention)`,
`readTime` null, `digestedTime` null and `createdTime <= now - cockpit.digestDelayMinutes` (default 30), grouped by
recipient (`recipientUserId`). For each recipient, skip when:

- the user has a **stream open**: some non-stale receiver in `PushMessage.RECEIVERS` with their id. The notifications are
  left as they are and are included on a later run if the user goes away and still has them unread;
- the user has **no email address** (their contact's `email1`), is inactive, or **no longer holds a cockpit role**
  (**Proposed**: checked by `ProvidedRepository.retrieveUser(...).canUseCockpit()`);
- the user has **turned the digest off** (`cockpit_digest` false, read by SQL; null is on).

Muted threads create no notifications, so they never appear. Reading a thread in the app marks its notifications read
first (see Reading), so a user is never mailed about what they have seen. A message that was deleted or edited has had its
notification removed or its excerpt replaced (see Editing and deleting), so a deleted message never appears.

**The email.** Subject (an i18n key with a count and the application name): "7 unread messages in <application name>"
(and a singular form). **Proposed**: the application name is `customer.getHomeModule().getLocalisedTitle()`, the title the
header shows; see [Open questions](#open-questions) 2. The count is the number of notifications included, that is the
messages that notify this user (decision 30), not every unread message in a busy channel.
The body is built in code with `OWASP.escapeHtml` on every value from a message:

- a line "You have N unread messages in M conversations" (an i18n key);
- for each thread, most recently active first: its name (a record thread by the record's bizKey), how many unread, and
  the latest three messages, each with author, time and text, the text cut at 300 characters, shown as typed (markdown
  is not rendered; line breaks become `<br>`), and a link;
- a deleted message never appears;
- the footer says how to turn the digest off in the panel, with no unauthenticated unsubscribe link.
- A thread's link is `Util.getHomeUrl()` with `?t=<thread id>`; a record thread's link opens the record with the panel on
  its thread: `?a=e&m=<module>&d=<document>&i=<bizId>&t=<thread id>`. Both go through normal sign-in and security (the
  parameters survive `loggedIn.jsp`).
- With `cockpit.digestIncludesText` false, the email lists only threads and counts: no message text, no author's words.

**HTML only. The decision says "HTML with a plain-text alternative", but `Mail` has one body and one content type.**
**Proposed**: send HTML only, written to read acceptably as plain text, and ask Mike whether to add a plain-text part to
`Mail` and each mail provider; see [Open questions](#open-questions) 1.

**Sending and bookkeeping.** `EXT.getMailService().sendMail(mail)` (not the deprecated `EXT.sendMail`). The `MailLog` is
written by the mail service in its own transaction, so it cannot be one transaction with the digest's bookkeeping (the
governing plan's "in the same transaction as the `MailLog`" cannot be done). **Proposed**: send first, and when
`sendMail` returns without throwing, set `digestedTime` on exactly the notifications that were included (by id) and
commit. A failed send leaves them for the next run. The only failure that repeats an email is a crash between the send and
the commit. With `SMTP_TEST_BOGUS_SEND` on, `sendMail` returns normally, so the notifications are marked as sent, as a
real send would.

**Failure of one user does not stop the others**: each user's digest is its own transaction, with errors logged.

### The Messages tab

Decision 50, in `skyve-vue/src/cockpit/` (plain Vue, the cockpit's own stylesheet, no PrimeVue). The strings are
`cockpit.messages.*` in `strings.js`. The C1 panel's error rule (plan_cockpit.md, "Contracts fixed here", Errors) holds: a failed user action
(post, edit, delete, create, member change, leave, mute) shows its message until dismissed or the next action; a
background fetch's error clears on a later successful one.

**One column**, the thread list and an open thread taking turns, at any panel width.

- **The list.**
  - "This record" pinned at the top when an edit view is open and has a `bizId`: its thread (name, unread) or "Start a
    discussion". It is fetched with `GET /cockpit/threads/record` when the Messages tab opens and when `context()`
    changes while the panel is open.
  - Every other thread most recent first, not grouped by kind; unread ones bold with the count; an icon for direct,
    channel or record; a record thread marked when its record is deleted.
  - A search box (thread names, sent as `q`) and a "New" button: a direct message (choose a person from the directory) or a
    channel (title and members from the directory).
  - Paging with `before`, `beforeId` and `more` (decision 63).
- **An open thread.**
  - Header: back, name, member count, and a menu: mute, notify me of every message, members (the owner of a channel
    adds, removes and hands over), leave; "follow" for a record thread the user has not joined.
  - Messages newest at the bottom, older ones loading on scroll up (`GET .../messages?before=&beforeId=`) with the scroll position
    kept, a day separator when the local date changes, one author's messages within 5 minutes grouped, edit and delete
    shown only while `editableUntil` is in the future, "message deleted" in place of removed text, and a "new messages"
    line at `readUpTo`.
  - Opening a thread: fetch the newest page, then `POST .../read`. On a `messages` push for the open thread, while the
    panel is open: fetch the newest page and **merge by id** (replace what changed, add what is new, drop any held message
    inside the fetched time range that is no longer returned, which is how an edit or a delete in the window reaches
    another user's screen). If the fetched page does not overlap what is held, replace the list with it. `POST .../read` only
    when the fetch brought a message not yet shown. When the panel is closed or another tab is showing, a `messages`
    push only refreshes the counts (C1).
  - The composer: Enter sends, Shift+Enter is a new line; `@` opens the mention list (arrow keys, Enter or Tab to choose,
    Escape to close; from the first character; the latest response wins, so a slow earlier one never replaces it); names
    greyed out with their `reason` where `canMention` is false; `@this` puts the record's bizKey in the text and sets
    `link`, or warns and inserts nothing on an unsaved record; a count appears near the 8,000 limit (from 7,000); the
    button is disabled while a post is in flight; and a **draft per thread** is kept in `sessionStorage` (key
    `skyve-cockpit-draft:<thread id>` or `...:record:<module>.<document>.<bizId>`), cleared on a successful post, kept on
    failure. Storage access is wrapped in try/catch.
  - A post's `dropped` list is shown as a notice under the message ("X is not a member of this channel and was not
    notified").
- **Rendering** (decision 27). The server stores what was typed; the client never sets `innerHTML`. **Proposed**: a small
  renderer for emphasis (`*` and `_`), code (backticks), lists and links builds Vue nodes from a tokenised string, so text
  is escaped by construction and no sanitiser library is needed. Link destinations are allowed only as `http:`, `https:`
  and a Skyve record link, the relative router URL `?a=e&m=..&d=..&i=..`; anything else renders as plain text. Record
  links raise C1's cancellable `skyve-cockpit-open-record` event. Message authors' and thread names are text nodes too.
- **Opening on a thread** (decision 49). On load the cockpit entry reads `t` from `location.search`; if present and the
  user may use the cockpit it opens the panel on the Messages tab with that thread (a record link with `a=e` opens the
  record, and the panel shows its thread), and then removes `t` from the address with `history.replaceState` so a reload
  does not reopen it. An unknown or inaccessible thread shows the thread list with a message.
- **Accessibility.** The message list has `role="log"`; the composer has a label; the mention list is a listbox with
  `aria-activedescendant`; focus returns to the composer after a send and to the thread list item after "back".
- **Counts.** `GET /cockpit/counts` supplies the tab's badge (`messages`); a thread's `unread` supplies the list.

## Steps and streams

### Streams

Numbering continues from C1 (S1 to S7). Branches `cockpit-<stream>` off `cockpit`.

| Stream | Builds | Owns | Waits for |
|---|---|---|---|
| S8 `c2-archive` | Steps 1 to 3 | `DocumentConverter`, `ExportDocumentsToArchiveJob`, `ArchiveRetriever` and their tests in skyve-ext; the new H2 tests `ExportDocumentsToArchiveJobH2Test` in skyve-war | Nothing |
| S9 `c2-docs` | Steps 4 to 6 | The five documents, `CockpitPreferences`, the two transient documents (metadata only, no views or Java), `Notification.xml` and its interface, `User.xml`, `admin.xml`, the interfaces in skyve-core, `AppConstants`, the digest settings in `UtilImpl` and their read in `SkyveContextListener`, the sample `skyve.json`, `i18n.properties` block `admin.message*`, generated domain (committed) | C1 merged |
| S10 `c2-messages` | Steps 7 to 10 | skyve-ext's messaging package (`CockpitMessages`, `MessageStore`, `MessageLimits`, the stub `MessageAuditImpl`), `InternalCockpit.messages()` (Q9), C1's notification-creation method (factored), `CockpitServlet`'s message and directory routes and `counts`, `MessageDocumentConverter` and its test, H2 tests | S8, S9 |
| S11 `c2-digest` | Step 11 | `CockpitDigest` and the mail builder in skyve-ext, the one call in the reminder job, `i18n.properties` block `cockpit.digest.*`, tests | S9; the reminder job from C1 |
| S12 `c2-panel` | Step 12 | `skyve-vue/src/cockpit/` Messages tab files and `strings.js` additions; the dev page's stand-in server for the calls | Nothing (the JSON shapes are fixed); merged after S10 or before, as it only reads the contract |
| S13 `c2-admin` | Steps 13 and 14 | `MessageAuditImpl` and the audit code in skyve-ext, the views and Java under `modules/admin/MessageAudit/` and `modules/admin/MessageChannelList/`, `i18n.properties` blocks `admin.messageAudit*` and `admin.messageChannel*`, the list of the log, their tests | S9; S10 for `MessageStore` |
| S14 `c2-sail` | Steps 15 and 16 | `skyve-war/src/test/java/sail/cockpit/` (suite, scripts, calls), the panel's `cockpit.messages.*` keys in skyve-web's bundles, the C2 entry in `docs/skyve-12-changes.md` | S10, S11, S12, S13 merged; C1's S7 wiring |

### Order

1. **Wave 1**: S8, S9 and S12 start together.
2. S10 starts when S8 and S9 are merged. S11 starts when S9 is merged. S13 starts when S9 is merged and builds against
   `MessageStore`'s fixed contract, merging after S10.
3. **C2 gate** once S10, S11, S12 and S13 are merged: step 17 (S14 runs its SAIL work then).

### Steps

1. **The export rule** (S8). Add `DocumentConverter.restrictExport(DocumentFilter, Timestamp)`; call it from
   `getDocumentsToExport`. Mockito tests (`ExportDocumentsToArchiveJobTest`, `DocumentConverterTest`) that the default does
   nothing and an override's condition reaches the query. H2: `ExportDocumentsToArchiveJobH2Test` runs the real job (built
   as the scheduler does, injected with `UtilImpl.inject(job)`, configured through `UtilImpl.ARCHIVE_CONFIG`) over
   `Audit` and `MailLog` rows and checks that export, the file lines, the marks and the retention delete are exactly as
   before.
2. **Export for every customer** (S8). The loop of [The archive pipeline](#the-archive-pipeline) 2. H2: rows of a
   `MailLog` (or `Audit`) in two customers (the harness customer and `test2`; the executor confirms which pair the H2
   base can switch between) are both exported by one run, and a single-customer run (`UtilImpl.CUSTOMER` set) is
   unchanged. The test is written first, to show the present job exports only one customer, then the job is fixed.
3. **The sorted search** (S8). `ArchiveRetriever.retrieveAll` with a `Sort`; a test over a temporary index (as
   `ArchiveRetrieverTest` does) that results come back in `createdTime_sort` order, honour the limit and a `NOT` clause.
4. **Settings** (S9). The three digest settings in `UtilImpl`, read in `SkyveContextListener` as C1 reads its setting,
   documented in the sample `skyve.json`, with the commented `admin.Message` archive entry.
5. **Documents** (S9). Write the metadata of [The documents](#the-documents); register them in `admin.xml` with the
   `MessageAuditor` role, privileges, menu items and queries; interfaces in skyve-core with `newInstance`; constants in
   `AppConstants`. Following docs/ai/learnings.md: add the document XML, register the documents in `admin.xml` (`<document ref>` only), run
   `DomainGenerator` directly in the mirror, and only then add the role, privileges, menu items and queries that refer to
   them. Commit `src/generated` and `src/generatedTest`. H2 tests: each document's generated `*DomainTest` passes; the
   `cockpit_digest` column exists; a SQL update of it is visible to a later read of the user through the persistence (the
   cache check of [The documents](#the-documents)); `Notification`'s two new columns are null on existing rows.
6. **i18n keys** (S9) for the documents' display names and descriptions, in the `admin.message*` block.
7. **Service core** (S10). `CockpitMessages`, `MessageLimits`, thread and member operations (create direct and channel,
   list, settings, join, leave, members, hand over), the user directory and its role query, the elevated-persistence
   helper, the JVM locks, the notification-creation method factored out of C1's `send()`. Tests: each operation's rules,
   including a user whose only cockpit role comes through a group, one with none (never in the first 8 even when they
   sort first), a data-grouped caller, and the 500-member refusal.
8. **Posting, editing, deleting** (S10). The transaction and push of [Posting](#posting) and the rules of
   [Editing and deleting](#editing-and-deleting).
9. **Reading and the merged read** (S10). `MessageStore`, the overlay, names, `read`, record-thread access
   and deleted-record detection.
10. **Servlet routes and the converter** (S10). The routes and shapes of [The `/cockpit` calls](#the-cockpit-calls),
    the filled `counts`, `MessageDocumentConverter` with its test, the CSRF check on every `POST` through C1's shared
    check.
11. **The digest** (S11). [The digest](#the-digest), the one call in the reminder job, the i18n keys.
12. **The Messages tab** (S12). [The Messages tab](#the-messages-tab) against the JSON shapes, with a stand-in server on the
    dev page; the renderer's fixtures (links, scripts, nested emphasis) on the dev page.
13. **Auditing** (S13). `MessageAuditImpl`: the criteria, the log-then-read transaction, the overlay for auditors.
14. **Admin views** (S13). `MessageAudit`, `MessageChannelList` and the log's list as described under Auditing, with
    their menu items (already registered by S9).
15. **The SAIL suite** (S14). [AI validation plan](#ai-validation-plan).
16. **Strings and notes** (S14). The panel's keys into skyve-web's bundles (i18n_de is Latin-1: use `grep -a`); the C2
    entry in `docs/skyve-12-changes.md` (archive configuration for `admin.Message`; export for every customer; overriding
    `admin.User`).
17. **Gate** (orchestrator). Rebuild both `skyve-min.js` bundles and skyve-vue's output once for the phase (not
    `WEB_RESOURCE_FILE_VERSION`); run the whole AI validation plan and the acceptance checklist.

### Gate for each stream

| Stream | Gate |
|---|---|
| S8 | `ExportDocumentsToArchiveJobTest`, `ArchiveRetrieverTest`, `DocumentConverterTest` (skyve-ext); `ExportDocumentsToArchiveJobH2Test` (skyve-war); the other archive tests unchanged and passing; the two-customer test failing before step 2 and passing after |
| S9 | The domain generates and compiles; every generated `*DomainTest` for the five documents passes; the metadata validation test for the admin module passes; the `admin.User` and `Notification` column checks; `UtilImplTest` for the new settings; `git status` shows only the files S9 owns plus `src/generated`, `src/generatedTest` |
| S10 | `CockpitMessagesH2Test`, `MessageStoreH2Test`, `MessageArchiveH2Test`, `CockpitMessagesServletH2Test`, `MessageDocumentConverterTest`, plus C1's cockpit tests unchanged and passing |
| S11 | `CockpitDigestH2Test`, the reminder job's tests unchanged and passing |
| S12 | The dev page shows every state against the stand-in server (empty, list, thread, long thread, errors, `dropped`, deleted record, narrow window); `npm run build` succeeds; no `innerHTML` in the Messages tab's source; the renderer fixtures render as text |
| S13 | `MessageAuditH2Test`, view and model tests, `SecurityAdministrator` and `MessageAuditor` privilege tests |
| S14 | The SAIL suite passes in PrimeFaces (editorial) and SmartClient, with no fixed sleeps; the bundle key test passes |
| C2 gate | All of the above merged and rerun together; both `kitchensink` suites and C1's suites still pass; the acceptance checklist |

## Acceptance checklist

Refines the C2 list in plan_cockpit.md.

Archive and export:

- [ ] `DocumentConverter.restrictExport` is a default method that does nothing, and `ExportDocumentsToArchiveJob` applies
      it to the batch query, not to rows after they are read.
- [ ] Audit and mail log export is unchanged: the same rows, the same file lines, the same marks, the same retention delete.
- [ ] A message created 19 minutes ago is not exported and one created 21 minutes ago is, by the real job.
- [ ] A batch fills with exportable rows when young messages outnumber the batch size.
- [ ] An edit inside the window is exported with its final text; a delete inside the window never reaches the archive; a
      delete after export hides the message from both stores.
- [ ] Export covers every customer of a two-customer installation, and a single-customer installation is unchanged.
- [ ] Message archive files and index are written for configured `admin.Message`, and with no configuration messages
      stay in the database and every read still works.

Reading and posting:

- [ ] A thread with archived and unarchived messages reads in order across pages, with no gaps and no duplicates,
      including when the database lacks rows in the middle (exported and already hard deleted) that the archive has.
- [ ] A user who is not a member, or who cannot read the record, gets nothing from a thread, from the database or from the
      archive; the answer for "no such thread" and "not yours" is the same.
- [ ] Every archive query carries the thread and the customer; a thread id from another customer returns nothing.
- [ ] A message is rolled back whole (message, counters, notifications) when anything in the post fails, and nothing is
      pushed.
- [ ] The push is sent after the commit: a receiver that reads the database when it is called sees the message.
- [ ] A message cannot be edited or deleted by someone other than its author, or after 15 minutes, or once archived.
- [ ] A message deleted after archiving never appears again, from either store, in any member's answer (no `text`).
- [ ] The unread counter is right after posting, reading, a delete, two concurrent posts, and a member's removal.
- [ ] A muted thread notifies nobody and is left out of the badge; `notifyAll` notifies for every message; a direct
      message notifies the other member; a channel message notifies only the mentioned and `notifyAll` members.
- [ ] A mention outside the rules (not a member, cannot read the record, inactive, no cockpit role, over 20, in a direct
      thread) is dropped, reported in `dropped`, and notifies nobody.
- [ ] The user directory returns at most 8 entries of `{id, name, canMention, reason}`, matches from one character on
      name and user name, excludes the caller, inactive users and users without a cockpit role (also when the role comes
      through a group), and follows the caller's data group.

Channels and record threads:

- [ ] Any cockpit user creates a channel and owns it; only the owner adds, removes and hands over; the owner cannot leave
      before handing over; a removed member loses access at once.
- [ ] A direct thread between two users is one thread, also when both create it at once.
- [ ] A record thread is created by the first post, found by the record's own module and document, readable by anyone
      who can read the record (document permission and data scope), and a reader who is not a member has no unread count.
- [ ] A record thread survives the record's deletion, shows as belonging to a deleted record, and is readable only by its
      members and message auditors.

Auditing:

- [ ] An administrator without `MessageAuditor` can list channels and members but cannot read a message by any route.
- [ ] `MessageAuditor` can search by author, member, thread, date range and text over both stores, and open any thread of
      the customer, with deleted messages shown as deleted with who and when.
- [ ] Every auditor search and thread opened writes one `MessageAuditLog` row before any message is returned, and a
      failure to write it fails the read; the log cannot be edited or deleted through the UI.

Digest:

- [ ] A digest goes to a user who has no open stream and has unread `message` or `mention` notifications at least 30
      minutes old, includes each notification once only, and goes to nobody who is online, has read them in the app, has
      the digest off, has no email address or no longer holds a cockpit role.
- [ ] The subject, counts, per-thread lines and links are right; message text is cut at 300 characters and escaped; a
      deleted message never appears; a thread link opens the thread; `cockpit.digestIncludesText` false leaves the text out.
- [ ] A failed send leaves the notifications for the next run; a successful one marks them.

Panel:

- [ ] The Messages tab shows "This record" first with an edit view open, then threads most recent first with unread ones
      bold; its composer, grouping, day separators, "new messages" line, paging, edit and delete window, deleted
      placeholder, mute, notify-all, members and leave behave as decision 50 describes, in both renderers.
- [ ] A message renders its markdown subset as text and never as HTML; `<script>`, `javascript:` links and a bare HTML tag
      in a message show as text.
- [ ] A post made in one tab updates the author's other tab, and another user's open thread and badge, without a reload.
- [ ] `?t=<thread id>` opens the panel on that thread after sign-in, and is removed from the address.
- [ ] A customer with no `<cockpitRoles>` is unchanged and its users are refused by every new call.

General:

- [ ] Every `POST` is refused without the session's CSRF token, and every call refuses an anonymous or public user.
- [ ] Changed lines are covered as `testing-and-coverage.md` asks, and the existing tests of C0 and C1 still pass.

## Better engineering notes

- **Text search at scale.** The index's analyzer is a keyword tokenizer (`IndexArchivesJob.newAnalyzer`), so an auditor's
  "contains" is a leading-wildcard scan over whole-message terms. That is fine for tens of thousands of archived messages
  and slow for millions. If it matters, give the message index a per-field analyzer (a change to `IndexArchivesJob`).
- **"Online" is "has a stream open".** A tab left open keeps the stream alive, so that user gets no digest while it is open.
  This follows from "no presence" in the out-of-scope list; revisit if it bites.
- **Several servers.** Push and the digest's online check are single-server (decision 4). On two nodes a user online on
  the other node would be mailed. The in-memory digest timestamp is per node, too.
- **Hot counters.** Each post updates every other member's row (decision's own note). The 500-member cap is the guard.
- **No composite index.** Thread paging uses `threadId` and `createdTime` separately; a hand-made composite index on
  `ADM_Message (threadId, createdTime)` would help a very busy thread inside the retention window.
- **Unread notifications are purged after a year** (C1, decision 59), so a user who never signs in keeps up to a year
  of them. The digest marks them digested but does not read them.
- **Archive files are not backed up** (decision 19), which matters more now that messages are "kept forever". Taking this
  up should cover audits, mail logs and messages together.
- **Document names.** `Message` shares a short name with `org.skyve.domain.messages.Message` (see Open questions 6).
- **`MessageAuditLog` archiving** is prepared (attributes and interface) but not wired.
- **skyve-vue has no JavaScript tests.** The markdown renderer is security-relevant; see Open questions 8.
- **Channel rename, deletion and archiving**, open channels, presence, reactions, replies, attachments and erasure
  are not in C2 (decisions and the deferred list).

## AI validation plan

Build and test in an rsync'd mirror, not in the shared checkout. Run no tests in this planning step.

**Order.** Compile first, then generate (docs/ai/learnings.md): `mvn -B -DskipTests compile`, then the domain generator
(`DomainGenerator` run directly in the mirror), then tests with the narrowest command that proves the change:
`mvn -pl <module> -Dtest=<TestClass> test -DskipIntegrationTests=true -DskipUnitTests=false`.

**H2 tests through the real job and endpoints** (decision 51 and more), in `skyve-war`, `*H2Test` extending the base
that follows [test-patterns.md](test-patterns.md) (`AbstractSkyveTest` or `AbstractH2TestTruncate` for multi-commit
tests; `public` classes with `@Inject` where CDI is used; `DataBuilder` and `newInstance()`, never `new` on a document).
**No clock seam is added to production code** (docs/ai/project-agent-guide.md, Test Restraint). Decision 51's "fixed
clock" is met by the test writing `createdTime` into the row, relative to the real time with a margin of minutes (a
message "at 19 minutes" is created 19 minutes ago, one "at 21 minutes" 21), and for the 15-minute window by setting
`createdTime` of the row by SQL.

| Test | Proves |
|---|---|
| `ExportDocumentsToArchiveJobH2Test` (S8) | The real `ExportDocumentsToArchiveJob` (built as the scheduler builds it, with `UtilImpl.inject`, configured through `UtilImpl.ARCHIVE_CONFIG`) exports `Audit` and `MailLog` exactly as before; exports every customer of two (or shows it does not, then the job is fixed); one customer when `UtilImpl.CUSTOMER` is set; the job's user is restored |
| `MessageArchiveH2Test` (S10) | The real job with the message converter: 19 minutes stays, 21 minutes goes; a batch fills with exportable rows when young ones outnumber the batch size; an edit in the window is exported with its final text; a delete in the window never reaches the archive; a delete after export hides the message from the database and the archive reads; a thread reads across both stores in order, with no gaps and no duplicates, including a database without the middle rows (delete some exported rows by SQL); the index is built by the real `IndexArchivesJob` |
| `CockpitMessagesH2Test` (S10) | Posting's transaction (counters, notifications, mentions, thread time), the rollback of a failed post, the push after commit (a stub receiver in `PushMessage.RECEIVERS` reads the database from a second persistence when called, and none is called when the commit fails), concurrent posts, direct thread uniqueness, edit and delete rules and their notification and counter effects, channels' member rules, record-thread access with and without `canReadBean`, a deleted record, every mention rule |
| `CockpitMessagesServletH2Test` (S10) | The endpoints through the real servlet over H2, as C1's servlet tests drive it: another user's thread, a non-member, a user who cannot read the record, a public user, an anonymous request, a `POST` with a missing or wrong CSRF token, a bad body, `GET` of every call with no state change, a method other than `GET` or `POST`, JSON shapes, the `messages` count, a deleted message's text absent from every answer |
| `MessageDocumentConverterTest` (S10) | The converter's fields, `handles`, and `restrictExport`'s filter (plain JUnit, as `AuditDocumentConverterTest`) |
| `CockpitUserDirectoryH2Test` (S10) | The directory's rules, including role through a group and the limit applied after the role test |
| `CockpitPreferencesH2Test` (S9 or S10) | The SQL update of `cockpit_digest`, the optimistic lock effect, null meaning on |
| `CockpitDigestH2Test` (S11) | With `CaptureMailService`: a digest to an offline user with old unread notifications; none to one online (a stub receiver), reading, digest off, no email, no cockpit role, young notifications; each notification once; text cut at 300 and escaped; a deleted or edited message; `digestIncludesText` false; links; a failed send leaves the notifications; marks are set after a send |
| `MessageAuditH2Test` (S13) | Search by author, member, thread, date and text over both stores; the log row exists before rows are returned and a failure to write it fails the read; an administrator without the role has no route to a message |

**Unit tests** in skyve-ext (Mockito): the default `restrictExport`; the mention and window rules where they can be tested
without a database; `ArchiveRetriever`'s sorted search over a temporary index.

**SAIL**, in both renderers (PrimeFaces on the editorial template, SmartClient), a suite
`sail/cockpit/messages.suite.xml` in the style of `sail/kitchenSink/kitchensink.suite.xml`, on the `demo` customer
(which C1 gave a cockpit role). **Condition waits only, each justified, and no fixed sleeps** (docs/sail.md; the
project's SAIL rule). Proposed members:

1. A set-up that makes two users with `admin.BasicUser` through the user-list flow the admin suite's
   `03-security-admin.xml` uses (`<viewRoles>` for each), so that the suite needs no existing data.
2. As user A: open the panel, create a channel with B, post in it with a mention of B, post a direct message to B, and
   post a message containing `<script>`, `**bold**` and a `javascript:` link, asserting it renders as text and as
   emphasis only.
3. As user B (a new sign-in): the badge shows the count; the thread list shows unread threads bold; opening one shows the
   "new messages" line; B replies; B edits inside the window and the edit is shown.
4. Live push without a second concurrent user: user A, with a second tab (the `Tabs` browser control), posts in tab 1 and
   the badge and open thread in tab 2 update. The wait is on the badge text or the message appearing in the list, a
   condition the push produces; it is the only way to see a push in a browser and is justified in the script.
5. A record thread: open a record's edit view, "Start a discussion", post, reload the page and find it again; open the
   `?t=` link and find the panel on the thread.
6. As an administrator without the role: the channel list shows the channel and its members, and there is no route to a
   message text.
7. As a user with `MessageAuditor`: search, open a thread, and the audit log lists both reads.

The harness's custom `<call>` support runs anything that needs the server's help (for example making the `MessageAuditor`
user's role). The suite makes and removes its own data, so it can run against any disposable server again and again.

**Coverage** of changed lines as in [testing-and-coverage.md](testing-and-coverage.md); the executor records the figures
in "AI validation results".

## AI validation results

To be filled in during execution.

## User validation suggestions

- Turn the cockpit on in the kitchen sink, with the archive configured to run every few minutes and `admin.Message` in
  `archive.documents` with `retainDeletedDocumentsDays` 1. Post 20 messages in a channel, wait for an export (about 20
  minutes after the first), scroll the thread back, then delete one that has been archived and see the placeholder in
  both users' screens. This is the rig test the governing plan asks for.
- With two browsers signed in as two users, send a direct message and a mention in a channel; watch the badge, the Activity
  tab and the thread list in SmartClient and in the editorial template. Drop the network for a minute and bring it back.
- Mute the channel, post again, and confirm the badge and Activity tab do not change. Turn on "notify me of every
  message" and confirm they do.
- Let a message sit unread for more than 30 minutes with the second user signed out, and look at the digest in the mail
  log or the capture mail; read the subject, the three-message limit, the links and that the footer explains how to turn it
  off. Follow a thread link and a record thread link after signing in.
- Open a record, start a discussion, delete the record, and check that members still read the thread and a non-member
  cannot.
- As an administrator, list channels and see no message text; grant `MessageAuditor` to one user and read a direct
  message as them; look at the audit log.
- Try the panel on a phone-width window, with a long thread, an `@` mention list, and a draft left in one thread while
  you open another.

## Open questions

Only where the plan and the decisions leave something unsaid, or where the code contradicts a decision. Each has a
recommendation, and this plan is written on the recommendation.

1. **Settled (Mike, 27 November 2026):** the digest is HTML only, written to read acceptably as text (`Mail` has one
   body); a thread's link is a plain `t` parameter (`?t=<thread id>`, or `?a=e&m=&d=&i=&t=` for a record thread) read by
   the cockpit entry, with no new router action.
2. **Settled (Mike, 27 November 2026):** the digest subject names the application by the home module's localised
   title, as the header shows it.
3. **Settled (Mike, 27 November 2026, as recommended):** a person added to a channel reads the whole thread, option (a). Originally: **Does a person added to a channel read the earlier messages?** The decisions are silent. Options: (a) the whole
   thread, as a record thread reader sees it; (b) only messages from the time they joined, which needs a `joinedTime` and
   an extra condition in the merged read. **Recommend (a)**: it is the simpler rule, and the owner chose to add them.
4. **Settled (Mike, 27 November 2026, as recommended):** a mention does not override a mute (decision 30). Originally: **Does a mention override a mute?** Decision 30 says "muted threads notify nobody", so no. Slack does the opposite.
   **Recommend following decision 30 as written**; revisit if users miss mentions.
5. **Settled (Mike, 27 November 2026, as recommended):** 500 members per channel, a constant. Originally: **A cap on channel members.** The governing plan notes the counter update is fine for hundreds of members. A cap of 500
   (refused with a message) protects it. **Recommend 500**, a constant, not a setting.
6. **Settled (Mike, 27 November 2026, as recommended):** keep `Message`. Originally: **The document name `Message`.** Decision 13 renamed `Thread` and `Conversation` to avoid shadowing. `Message` collides
   with `org.skyve.domain.messages.Message`, which several hand-written admin classes import (for example `ModulesUtil`
   and the `ControlPanel` actions), though only a file importing both would break, and no admin file uses a wildcard
   import of `modules.admin.domain`. **Recommend keeping `Message`**, as the governing plan, decision 51 and the archive
   configuration all say `admin.Message`; S9 compiles the whole of skyve-war and, if anything clashes, the stream raises
   it rather than renaming.
7. **Settled (Mike, 27 November 2026, as recommended):** post the message, drop the mention and say so in the panel (decision 48). Originally: **A mention of a non-member in a channel: refuse or drop.** plan_cockpit.md "Mentions" says "refused with a message
   saying so"; decision 48 says the server "drops, with a warning, any that fail". **Recommend the decision**: post the
   message, drop the mention, and say so in the panel.
8. **Settled (Mike, 27 November 2026, decision 56 of plan_cockpit.md):** skyve-vue has Vitest; the markdown renderer is
   tested with it. Originally: skyve-vue had no test runner. The renderer is the one place where an error
   becomes cross-site scripting. Options: (a) add Vitest as a dev dependency for the renderer and the date formatter's
   comparison; (b) test it only on the dev page and in SAIL. **Recommend (a)** as a small separate change inside S12,
   with Mike's approval of the new dependency (docs/ai/project-agent-guide.md asks for it).

9. **Settled (Mike, 27 November 2026, as recommended):** option (a), `messages()` on `InternalCockpit`; nothing new for applications in C2. Originally: **Where `CockpitMessages` is reached** (raised 27 November 2026 by decision 67 of plan_cockpit.md, which moved the
   methods only the servlet uses off the public `Cockpit` onto `InternalCockpit`). This plan puts `messages()` on
   `Cockpit`, but its calls (threads, mark read, membership changes) are the servlet's. Options: (a) `messages()` on
   `InternalCockpit`, nothing new for applications in C2; (b) as written, public with a "not for applications" Javadoc;
   (c) (a) plus one public `post(...)` builder on `Cockpit` for applications that want to write to a thread.
   **Recommend (a)**, keeping decision 67's split; (c) when an application asks for it.