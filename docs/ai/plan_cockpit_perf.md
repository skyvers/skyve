# Cockpit performance plan

Branch `cockpit-perf`, off `cockpit` at `9e4071fdeb` (1 December 2026). Four changes Mike approved. The governing design is
`plan_cockpit.md` (decisions 1 to 68), `plan_c2.md`, `plan_c3.md` and `plan_access_refusals.md`; nothing here changes what
the cockpit does, only when and how it loads and fetches.

| # | Change | Stream |
|---|---|---|
| A | The panel is loaded with `import()` the first time it is opened | `cockpit-perf-client` |
| B | The panel's strings leave the page: a cacheable resource fetched with the panel | `cockpit-perf-strings` (server), `cockpit-perf-client` |
| C | A push's badge fetch is delayed at random, so that a push to many tabs is not answered by all of them at once | `cockpit-perf-client` |
| D | A thread's page is not looked for in the archive when nothing archived can belong on it | `cockpit-perf-archive` |

Already done and not part of this: one counts fetch per page load (`146f36773a`). Not possible: a composite index on
`admin.Message` (Skyve metadata cannot declare one). Not part of this: EHCache, keeping the Lucene reader open (P14),
deferring the fetches of hidden tabs.

## Decisions

- **P1. What stays in the entry.** The button, badge, shortcut, call queue, counts, layout (the body class, the width
  variable and the `skyve-cockpit-layout` event), remembered open state, and the push handling. The tabs, composer,
  markdown, and everything only they use go into lazy chunks. `cockpit.css` stays the entry's stylesheet, linked by the
  page (the CSS rule in `vite.config.js`); a lazy part imports no CSS.
- **P2. When it loads.** On the first open, whatever opens it: the button, the shortcut, `open()`, a panel restored open
  from the last page, or a linked thread (`t=`). Never before: no preload and no prefetch. Opening reserves the docked
  column at once, so the page does not move a second time when the panel appears. The panel shows its loading text until
  it has loaded.
- **P3. When loading fails** (the network, or a chunk that a redeploy has replaced), the panel's place shows
  `cockpit.error.load` as an alert with a way to close it. Opening again tries again; a browser that remembers the failed
  import fails again, which is why the text says to reload the page. Nothing else on the page is affected, and the badge goes on.
- **P4. State survives the wait.** What is asked for while the panel loads (open, close, the tab, a linked thread, a
  context, a second mount) is what the panel shows when it has loaded; closing while it loads leaves it closed. Focus
  follows today's rules once the panel is there, and does not move if the user has closed it or moved focus elsewhere.
- **P5. The strings contract.** `HarnessView.getCockpitMount()` answers
  `{strings: {<inline keys>}, stringsUrl: 'cockpit/strings?v=<hash>', user: {id, name}}`. The inline keys are those needed
  before or without the panel: `cockpit.title`, `cockpit.close`, `cockpit.button`, `cockpit.button.unread`,
  `cockpit.loading`, `cockpit.error.load` (new), `cockpit.error.network`, `cockpit.error.server`,
  `cockpit.error.unexpected`. Every other key of `skyve-vue/src/cockpit/strings.js` is in the resource, which also repeats
  the inline ones, so that it is the whole map.
- **P6. The strings resource.** `GET /cockpit/strings?v=<hash>` answers the whole map in the session user's language, as
  `{"strings": {key: text}}`. `<hash>` is of the map's content, so it changes with the language and with any change to a
  bundle (an application's included), which `WEB_RESOURCE_FILE_VERSION` would not catch.
  - The same access checks as every other `/cockpit` call: principal, not the public user, `canUseCockpit()`.
  - When `v` is the current hash: `Cache-Control: private, max-age=31536000, immutable`, and **no `X-CSRF-TOKEN` header**:
    the panel keeps the token of the last answer that has one, so a cached answer must never carry one.
  - When `v` is missing or is not the current hash (a page from before a redeploy): the current map, with the existing
    no-store headers and no token either. Refusals are as now.
  - No database work beyond what the access check does. The map and its hash are worked out once per language and kept for
    the life of the JVM, as `Util`'s bundles are.
- **P7. The client fetches the strings with the panel**, once per page, side by side with the `import()`; the panel is shown
  when both have arrived, and either failing is P3's failure. The URL is relative to the context root, as every cockpit
  call is. A second mount with the same `stringsUrl` does not fetch again; with another, it does.
- **P8. The random delay.** Only the **counts** fetch that a push asks for, or that the stream's *re*opening asks for, is
  delayed: by a random time, up to the push's `spread` (P8a) or, for the stream reopening, of 0 to 2,000 ms. Pushes that
  arrive while one waits share it (no second timer, and the time is not extended; P8a says when it is shortened). What is on
  screen (the Activity, Inbox or Messages tab, or the open thread) is fetched at once as now, and so is the page's first
  fetch. A counts fetch the user's own action asks for is not delayed, and cancels a waiting one. The Inbox tab's refresh
  does not wait for a delayed counts fetch. Its sum beats a counts answer only when that counts request was sent before the
  sum was set; one sent later is newer, and its inbox count stands (from the review: a joined wait kept a sum older than the
  push). Two named constants: `COUNTS_DELAY` (2,000 ms) and, for P8a, `MAX_SPREAD` (10,000 ms).
- **P8a. The window scales with the audience** (Mike, 1 December 2026; amends P8's 2,000 ms, which is left for the stream
  reopening and for a push with no `spread`). A cockpit push item carries `spread`, whole milliseconds: 10 for each user the
  push names, at most 10,000; a push that names none has none. `SseClientHandler` adds it as it writes the event, from
  `PushMessage.getUserIds().size()`, so no caller and no public API changes. A counts fetch that a push asks for is delayed
  by a random time of 0 to `spread` (the client counts at most 10,000 of it); with no `spread` it is 0 to 2,000 ms.
  A push that shares a waiting fetch never makes it later, and makes it earlier when its own random time is sooner, so that
  a direct message is not held behind a large channel's wait. Mike accepted that a push now says roughly how many users it went to.
  What is on screen is still fetched at once.
- **P9. Skipping the archive.** `DefaultMessageStore.page` does not search the archive when the database filled the page
  (`limit` rows) and the last of those rows was created after `now - retainDeletedDocumentsDays`, less a margin of one day
  for clocks. **Why it is safe:** a row leaves the database only when `archiveTimestamp <= now - retainDeletedDocumentsDays`
  (`ExportDocumentsToArchiveJob.getDeletableBeans`), and a row is exported after it is created, so any row created after
  that cutoff is still in the database, whatever order rows are exported or deleted in. A row in the archive alone is
  therefore older than the cutoff, and so older than every row of the page. A retention of 1 day or less never skips.
  `search` (the message audit) and `find` are unchanged: an audit always reads both.
- **P10. Accepted limits of P9**, documented in the Javadoc: after a restore of an older database backup, or after the
  retention is raised, archived rows inside the window that the database lost are not shown on a page that the database
  fills, until they are older than the window. Nor is one that `archive.documents` deletes sooner through a second entry for
  `admin.Message` with a shorter retention, which is a misconfiguration that loses messages already.
- **P11. Keeping Vue out of the closed state (E) is dropped** (Mike, 1 December 2026, on the base measurements: Vue costs 4 to
  10 ms at a 4x slowdown on a page with no grid, and the PrimeFaces home, list and edit pages load it anyway).
- **P12. Reconnects are random** (Mike, 1 December 2026). Each stream picks its reconnection delay once, at random, from
  0.5 to 1.5 times the keep-alive interval (10 to 30 seconds by default), keeps it for its life, and sends it as it opens,
  with an empty push (`[]`), as the JAX-RS writers write a delay only on an event with data. Every event that carries
  a delay carries the same one.
- **P13. A stream that ends for good** (Mike, 1 December 2026). By the HTML standard an `EventSource` stops for good on an
  HTTP error or an answer that is not an event stream. First shown, in a browser against a deployed server, for a 502 or
  503 from a proxy in front, a restart that loses sessions, and a sign-in redirect. Only if it is real: `sse:connect`
  notices the closed state and reopens after a random, growing, capped delay, so that neither a down server nor a
  signed-out tab is asked often, and P12 covers only what the browser itself retries. It must not make requests that
  keep a session alive that would have expired, nor change where a user lands after signing in.
  **As built** (it was real; the rulings of 1 and 2 December 2026):
  - `SKYVE.connectPush` in `skyve-web/src/js/common/util.js`, which is in both `skyve-min.js` bundles and which
    `sse:connect` calls; its tests are `skyve-vue/test/util-push.test.js`. There is never more than one stream of a page.
  - The stream is closed at `pagehide`, not `beforeunload` (Mike): a `mailto:` link, a download and a leave prompt
    answered with Stay fire `beforeunload` on a page that stays. After a `beforeunload` nothing is asked for 30 to 90
    seconds; if the page is still there, it then asks, and opens the stream in place of the one it had. A page that the
    browser restores from its back-forward cache opens its stream as at first.
  - When the browser has ended the stream for good, the page asks `OPTIONS /sse/stream` whether it may be opened, with the
    stream's `Accept` header (or Spring Security saves the request as the one to go to after signing in). Its first wait is
    5 to 15 seconds, then twice that and so on up to 60 to 180 seconds, and it waits 30 seconds for an answer.
    `SseClientHandler.streamAllowed` answers 200 for a validated session user and 403 otherwise, and opens nothing.
  - 404, 502, 503, 504 or no answer is a server that is down: it is asked again, for as long as that is so. 2xx opens the
    stream. Any other answer leaves it closed: 403, the redirect to sign in (which is not followed), 405 and the rest.
  - When an allowed stream ends without opening (`push.maxReceiversTotal`, say), the server is asked 3 more times (so four
    questions in all), and the stream is then left closed. The count starts again only when the stream opens (and for a
    restored page).
  - A page whose stream is left closed asks once each time its user comes back to it (Mike): it becomes visible, or its
    window is focused after another was. Such questions are at least 10 seconds apart: a sooner return is asked for when
    the 10 seconds are over, and one while a question is out when that leaves the stream closed, as the user may have
    signed in again since it was asked; in both cases only if the page is still visible. Events within a second of the question for a return
    are the same return. 2xx opens the stream, and anything else, a server that is down included, leaves it closed; a
    return resets no count.
  - A question signs in a user whose Remember me cookie is still valid, as any request does, and establishes no Skyve user.
- **P14. Archive reading, for after the timings** (Mike, 1 December 2026: "go with your plan"). The sample keeps exported
  messages in the database for 30 days. The rig then splits an archive read into opening the reader, searching, and
  loading the rows, before either of these is chosen: keeping one reader open, and a cache for archived messages of their
  own (memory only: no disk or off-heap). Mike decided on 1 December 2026, on the split, to build neither. The split (base,
  provisional, at a 1-minute load average of 21 to 51): an archive read is 3.4 ms with the archive's cache warm and 5.4 to
  6.0 ms without, of a 15 to 22 ms request; a kept reader would save about 1.8 ms and a cache of rows 1.9 to 2.6 ms.
  (`~/skyve-sail-work/cockpit/perf-rig/results/base/split-run1`, `split-run2` and `jfr`; the split itself is in
  `ORCHESTRATION.md` there, 1 December.)

## Measuring

Done 2 December 2026: `~/skyve-sail-work/cockpit/perf-rig/REPORT-final.md`.

Two builds, on one machine, interleaved, nothing else building: **base** (`9e4071fdeb`) and **A–D**. Two pages: a
PrimeFaces edit page with no Vue grid, and a PrimeFaces list page with one; and the SmartClient desktop page. Each cold
(empty cache) and warm (a second navigation), panel closed and panel open. At least 15 navigations of each, medians and
the 25th to 75th percentile.

- Exact: requests, transferred and decoded bytes by type, the page's own HTML size, `/cockpit` calls and their count.
- Timed, with a 4x CPU slowdown as well as none: script evaluation time of the cockpit's files, total blocking time,
  first contentful paint, `DOMContentLoaded`, and time from opening the panel to its content being shown.
- D: the time of `GET /cockpit/threads/{id}/messages` on a thread of recent messages with an archive of 100,000 messages, base
  against A–D, and the same for a page that does read the archive (it must not change).
- The report states what a difference means against the spread, and says when there is none.

## Streams

Rules: `~/skyve-sail-work/cockpit/STREAM-RULES.md` and its changes. ECJ baseline `ecj-baseline-9e4071fdeb.txt`.

- **cockpit-perf-archive** (D): `DefaultMessageStore`, `MessageStore`'s Javadoc if the contract's cost changes, their tests.
- **cockpit-perf-strings** (B, server): `CockpitServlet`, `HarnessView`, a class of its own for the map and hash if it needs
  one, `strings.js` and the i18n bundles for the one new key, their tests, `CockpitStringsTest`. `header.js` reads
  `cockpitMount.strings["cockpit.button"]`, which stays inline.
- **cockpit-perf-client** (A, B's client, C): `skyve-vue/src/cockpit.js`, `skyve-vue/src/cockpit/**` but
  `strings.js`, `skyve-vue/test/cockpit-*`, `vite.config.js`, the dev page and its stand-in.
- **cockpit-perf-push** (P8a's server half, P12, P13): `SseClientHandler`, `sse/connect.xhtml`,
  `skyve-web/src/js/common/util.js` (`SKYVE.connectPush`), `skyve-vue/test/util-push.test.js`, the `/sse/**` comment in
  `SpringSecurityConfig`, their tests, and its sections of `docs/skyve-12-changes.md`. P8a's client
  half goes to cockpit-perf-client once it has reported.
- **Measuring**: its own rig, outside the repository.

Merge order: archive, strings, client (A–C), then the SAIL suites on the merged tree (Cockpit, Messages and Inbox, each
PrimeFaces and SmartClient half by itself), and the measurements.

## Acceptance

Evidence: `~/skyve-sail-work/cockpit/gates/perf-sail/`. `r1/accept/ev` is the browser acceptance on a deployed server, in
PrimeFaces and SmartClient (each `*-checks.json` lists its checks), and `r2/accept/ev` is a4 run again.

- [x] A closed panel loads no panel chunk and no strings; the first open loads each once. (r1 a1)
- [x] Each way of opening loads it (button, shortcut, `open()`, restored, linked thread), and asking for things while it
      loads ends in the state asked for. (r1 a1, a2)
- [x] A failed chunk and a failed strings fetch each show the alert, leave the badge working, and can be closed. (r1 a2)
- [x] The strings answer is served from the browser's cache on the next page, carries no CSRF token, and changes URL with
      the language. (r1 a3)
- [x] A cached strings answer followed by a POST works (the token is the current one). (r1 a3)
- [x] Pushes that arrive while a counts fetch waits share it, and a fetch is made within the `spread` of a push that asked for
      it (a push after the fetch has gone starts another wait); what is on screen is fetched at once. (r2 a4, at spreads of
      50 ms and 4 seconds; `cockpit-counts.test.js`)
- [x] A stream sends its own random reconnection delay as it opens; what P13 shows, and its fix if it is real. (r1 a6; a5so,
      a5rs and a5rs9, a real restart; a7; `SseClientHandlerTest`, `util-push.test.js`)
- [x] A recent full page makes no archive search; a page that is short, or reaches past the cutoff, does, and no message is
      missing or repeated whatever order rows were exported and deleted in. (`MessageArchiveH2Test` only)
- [x] Vitest, the unit suite, changed-line coverage, Sonar, Eclipse analysis and the six SAIL halves pass (gates/perf-sail/r5, r6;
      the last client fix 7411fa686b by Vitest and Sonar JS only).
