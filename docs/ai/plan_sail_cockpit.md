# Plan: SAIL steps for the cockpit

## Summary

Two SAIL op-codes that let a script test what application code puts in front of a user in the cockpit, and open it:

- `testCockpit` asserts which notifications, reminders or inbox items the signed-in user has.
- `navigateCockpit` opens the record that one of them links to.

They cover what application code can cause through `org.skyve.cockpit.Cockpit` (`notify`, `remind`, inbox providers) and
nothing else. The cockpit's own behaviour (push, docking, messages, auditing) stays tested by Skyve's script-based
suites. An application's script needs no CSS selectors, no English labels and no cockpit test code of its own.

| Deliverable | Where |
|---|---|
| Stable `data-` attributes on the panel, and `SKYVE.cockpit.refresh(item)` | skyve-vue, skyve-web bundle output |
| The two steps, `Executor`, `ContextualExecutor`, `sail.xsd` | skyve-core, skyve-war |
| "Not supported by this generator" comments | skyve-ext |
| The interpreted executors' implementation | skyve-war tests (`util.sail`, which assemble ships to apps) |
| Conformance scripts, with two kitchen sink fixtures | skyve-war |
| Recording a click on a panel row (second stream, separable) | skyve-web |
| `docs/sail.md`, `docs/skyve-12-changes.md` | docs |

Size: Small. One stream, then the recorder.

## Scope

### Decisions

| # | Decision | Status |
|---|---|---|
| 1 | Op-codes only for what the public `Cockpit` interface lets an application cause | Mike, 1 December 2026 |
| 2 | One assertion op-code for all the lists, not one for each | Mike, 1 December 2026 |
| 3 | No step for the badge's count | Mike, 1 December 2026 |
| 4 | Skyve's existing cockpit, inbox and messages suites stay as scripts | Mike, 1 December 2026 |
| 5 | The list is named by `item="notification\|reminder\|inbox"`, not by `tab` | **Proposed**, see below |
| 6 | The second step is `navigateCockpit`, not `cockpitZoom` | **Proposed**, see below |
| 7 | A step reads at most 100 rows of a list | **Proposed** |

**Why 5.** The Activity tab holds two lists, reminders and notifications, so `tab="activity"` would not say which. Naming
the item also makes `remind` testable at once: a saved reminder is listed before it fires, so the test needs neither the
job scheduler nor the wait for it to fire.

**Why 6.** Opening a row replaces the page's view. PrimeFaces loads the record's router URL, and SmartClient puts the
record's view in place of the current one, as a menu item does (`harness.js`, `openCockpitRecord`). There is no parent to
zoom out to, and the step pushes its context as `navigateEdit` and `navigateMenu` do.

### In scope

The two steps, their panel hooks, conformance in both renderers, documentation, and the recorder stream.

### Out of scope

- Steps for messages, channels, record discussions and auditing. Applications have no API that posts a message.
- The badge's count, which sums notifications, messages and inbox items, so in an application it depends on everything
  else that has happened.
- Proof that a push arrived. `testCockpit` refetches, on purpose: it says whether the user was notified, not how the
  panel came to know. The kitchen sink's `waitFor` scripts prove the push.
- Creating, editing or deleting a reminder in the panel, marking read, and "Remind me again".
- Opening a list or a message thread from a row (`navigateCockpit` fails with the reason).
- Rewriting the existing suites on the new steps.
- The Assistant tab: decided with C4.

### The steps

```xml
<testCockpit item="notification" rowContaining="Timesheet {run}" unread="true" timeoutMillis="20000"/>
<testCockpit item="reminder" rowContaining="Chase invoice {run}"/>
<testCockpit item="inbox" provider="timesheets" rowContaining="{run}" minRows="1" maxRows="1"/>
<testCockpit item="notification" rowContaining="Timesheet {run}" maxRows="0"/>

<navigateCockpit item="inbox" rowContaining="{run}" module="time" document="Timesheet"/>
```

**`testCockpit`**

| Attribute | Meaning |
|---|---|
| `item`\* | `notification`, `reminder` or `inbox` |
| `rowContaining` | Counts only rows whose displayed text contains this, case-sensitively; `{run}` and `{var:name}` substituted |
| `provider` | `inbox` only: the `InboxProvider.name()`, which is not translated, unlike the group's title. Absent: every provider |
| `unread` | `notification` only: counts only unread (`true`) or read (`false`) ones |
| `minRows`, `maxRows` | As `testGridRows`: with neither, at least one row; `maxRows="0"` asserts absence |
| `timeoutMillis` | As `testGridRows`: refetch and recount every second until the bounds hold or time runs out |

- It follows the test strategy as `testGridRows` does. Under None it is skipped, except that a timed one still waits.
- It always refetches before its first count, so a panel already open never gives a stale answer.
- If it opened the panel, it closes it again: an open panel narrows the page and is remembered for the next one. If the
  script had it open, it is left open, on the tab tested.
- It marks nothing read. Opening the Activity or Inbox tab does not.
- `maxRows="0"` is sound for a notification sent in the action's request, because `send()` commits before the action
  answers. For one sent by a job, the script first waits for the job.

**`navigateCockpit`**

| Attribute | Meaning |
|---|---|
| `item`\* | As above |
| `rowContaining`\* | The first row, in displayed order, whose text contains this |
| `provider` | `inbox` only |
| `module`\*, `document`\* | What the row must link to. The edit context is pushed for these |

- It checks the row's link names the module and document **before** clicking, so a wrong link fails as a wrong link and
  not as a missing widget three steps later.
- Opening a notification marks it read, as it does for a user.
- If it opened the panel, it closes it after the record's view is ready.

**How they fail.** Each is an error with its reason, never an assertion that could pass:

| Case | Message says |
|---|---|
| The page has no cockpit (no cockpit role, or a template without it: ecuador, diamond, ultima) | That the page has no cockpit, and the two likely causes |
| The panel's fetch failed | What the panel shows |
| `inbox`: a matching provider's group failed | The group, and that its items could not be loaded; absence is not proved |
| `inbox` with `maxRows`: the first 100 rows of a group fit the bounds and there are more | That the count is not known |
| `navigateCockpit`: no matching row | The rows shown |
| `navigateCockpit`: no link, or a link to a list, a thread or another document | What it links to |
| Attributes that do not go together (`provider` without `inbox`, `unread` without `notification`, negative or crossed bounds) | `MetaDataException` from the step's `execute`, as `TestGridRows` |

## Affected modules

| Module | Change |
|---|---|
| skyve-vue | `data-` attributes in `ActivityTab.vue`, `InboxTab.vue`, `Cockpit.vue` and `panel.js`; `refresh` in `cockpit.js`; tests |
| skyve-core | `language/step/TestCockpit.java`, `language/step/interaction/navigation/NavigateCockpit.java`, `Procedure`, `Interaction`, `Executor`, `ContextualExecutor`, the test copy of `sail.xsd` |
| skyve-ext | `WebDriverExecutor` |
| skyve-war | `sail.xsd`; `util.sail` harness; kitchen sink fixtures and scripts |
| skyve-web | Built skyve-vue output; in the recorder stream, `recorder-*.js`, `SailRecordingBuilder`, `SailRecordingChecks` |

## Dependencies

- Cockpit C1 and C3, both on `cockpit`.
- Start after Mike accepts the cockpit, on a branch of its own off `cockpit` (or `skyve12`, once merged), so that it does
  not change what Mike is testing.
- Land before Skyve 12 is released: the new `Executor` methods break outside executors.
- It does not wait for C4 or for the agent plan. The browserless executor in
  [plan_agent_mcp.md](plan_agent_mcp.md) can later answer both steps from the cockpit service, which it could not do for
  scripts full of selectors.

## Backward compatibility

- **Breaking for Java:** `Executor` gains `executeTestCockpit` and `executeNavigateCockpit`. Executors that extend
  skyve-ext's `WebDriverExecutor` inherit comment-emitting ones. Record both in "Upgrading" in `docs/sail.md` and in
  `docs/skyve-12-changes.md`.
- Additive for script authors. A script that uses a step needs this version's `sail.xsd`.
- The panel's `data-` attributes and `SKYVE.cockpit.refresh` are new. No existing id, class or label changes, so the
  existing suites keep working.
- The harness reaches applications by assemble, as all of `util` does.

## Current state observed

Read at `f5aacf98a0`.

- Three suites test the cockpit: `sail/kitchenSink/cockpit.suite.xml`, `sail/kitchenSink/inbox.suite.xml` and
  `sail/cockpit/messages.suite.xml`. Their 14 renderer scripts hold about 415 `execute`, `executeAsync`, `waitFor` and
  `testScript` steps and 78 `call`s. No step is specific to the cockpit.
- They match on Skyve's selectors (`#cockpitButton` in editorial, `.skyveCockpitButton` in SmartClient) and on English
  labels (`Cockpit needs your attention: 1`). `sail.cockpit.TypeText` is outside `util`, so applications do not get it.
- The panel is one Vue application in both renderers. `attachButton` (`skyve-vue/src/cockpit/panel.js`) already marks both
  hosts' buttons alike with `aria-keyshortcuts` and `aria-pressed`.
- Both hosts load the panel with `<script type="module" src="skyve/vue/cockpit.js...">`, only for a user who may use it:
  `desktop/home.xhtml`, and editorial's `head-resources.xhtml` under `showCockpit`. `SKYVE.cockpit` itself is a stub on
  every page (`common/util.js`), so its presence says nothing; its `queue` key goes when the module has run.
- `data-skyve-cockpit-row` marks the focusable element of a row, the edit button of a reminder included. It does not say
  what the row is.
- The tabs fetch when they are mounted and keep their last data in memory. In SmartClient, which does not reload the
  page, a tab can show old rows until the fetch ends. `SKYVE.cockpit.changed` starts a fetch but gives no promise.
- `refreshActivity` and `refreshInbox` are serial queues that fetch once more when called during a fetch, so a call always
  ends with data at least as new as the call. They do not say whether they failed, and `refreshInbox` ends before its
  groups' items arrive.
- A notification's row is an `a` with a router URL when it links to a record, and a `button` when not. A reminder's record
  is `a.skyve-cockpit-record`. An inbox row is an `a`, or a `span` with no link. Record URLs are `?a=e&m=&d=&i=`.
- Notifications come newest first, 20 to a page. Inbox items come in their provider's order, 20 to a page for each group.
  "Show more" loads the next page.
- The kitchen sink's `NotifyMe` sends a fixed title and text, so no row holds `{run}`. No action makes a reminder.
- The recorder does not know the panel. From its source, a click on a row's link in SmartClient becomes an unmapped
  comment. In PrimeFaces the page load that follows is probably recorded as an ordinary navigation. Neither has been run.

## Implementation plan

Follow "Adding an Op-code" in [sail.md](../sail.md#adding-an-op-code). This section says only what is particular to these
steps.

### 1. Panel hooks (skyve-vue)

| Where | Attribute |
|---|---|
| Each host button (`attachButton`) | `data-skyve-cockpit-button` |
| The panel's close button | `data-skyve-cockpit-close` |
| Each tab button | `data-skyve-cockpit-tab="activity\|messages\|inbox\|assistant"` |
| A notification's, reminder's or inbox item's `li` | `data-skyve-cockpit-item="notification\|reminder\|inbox"` |
| An unread notification's `li` | `data-skyve-cockpit-unread` |
| An inbox group's `section` | `data-skyve-cockpit-provider="<name>"`; `data-skyve-cockpit-failed` when its count or items failed |
| Each "Show more" | `data-skyve-cockpit-more` |

None depends on a label or a style class. Do not reuse `data-skyve-cockpit-row`, which the arrow keys use.

`SKYVE.cockpit.refresh(item)` fetches what the item's tab shows and returns a promise. It resolves once the rows are
rendered (for `inbox`, once every shown group's items have come or failed) and rejects with the panel's message when the
tab's own fetch failed. To support it, `refreshActivity` and `refreshInbox` return whether they succeeded and
`loadGroups` waits for its groups' items on this path only: the badge and the headings must not wait for a slow provider.
It is not a stub method in `common/util.js`, because a queued call could return no promise.

Rebuild and commit the skyve-vue output. Do not bump `WEB_RESOURCE_FILE_VERSION`: Mike bumps it at release.

### 2. Language (skyve-core) and generators (skyve-ext)

- `TestCockpit` follows `TestGridRows` for its bounds, its timeout and `getEffectiveMinRows`. `item` is an enum, as
  `TestMessage.MessageType` is.
- `NavigateCockpit` follows `NavigateEdit`. `ContextualExecutor.executeNavigateCockpit` sets the edit view type, module
  and document, as `executeNavigateEdit` does.
- `WebDriverExecutor` emits the "not supported by this generator" comment for both, and `executeNavigateCockpit` still
  moves the context.
- Both copies of `sail.xsd`, identical.

### 3. Harness (skyve-war tests)

Nearly all of it is shared, in `InterpretedWebDriverExecutor`, because the panel is the same in both renderers:

1. **Find the cockpit.** With no cockpit module script on the page, fail at once: there is nothing to wait for. With
   one, wait for the stub's `queue` key to go and for a displayed `[data-skyve-cockpit-button]`.
2. **Open it** if `#skyve-cockpit` is absent: a real click on the button. Remember that the step opened it.
3. **Choose the tab**: a real click, unless it is selected.
4. **Refresh**: `SKYVE.cockpit.refresh(item)` through an async script. This is the panel's counterpart of the grid reload
   that `testGridRows timeoutMillis` makes; add it to the table of script calls that are not gestures.
5. **Read the rows**, pressing "Show more" with real clicks, to 100 rows, only while more rows could change the result.
   Notifications are newest first, so 100 is enough to prove a new one absent. An inbox group is in its provider's
   order, so there a larger group is an error when `maxRows` is given.
6. **Close it** if the step opened it, in a `finally`, without hiding the first failure.

| Hook for the renderers | PF | SC |
|---|---|---|
| Before the click | Settle, as before any gesture | As `navigateMenu`: fail if windows are open over the desktop |
| After a record's row is clicked | Wait for the page load, as for a link | Wait for the new view to be drawn and for RPCs to end |

All waits go through `Selenide.waitFor`. The timed count polls once a second, as `testGridRows` does; add it to rule 2 of
the [Synchronisation Rules](../sail.md#synchronisation-rules). There are no sleeps. After `navigateCockpit`, call
`failIfSignedOut`, as `executeNavigateEdit` does.

On a window under 960 pixels the panel is a sheet over the page. A row's click closes it before the record opens, so
closing the panel must accept that it has gone.

### 4. Conformance (skyve-war)

Fixtures, in the kitchen sink:

- `NotifyMe` puts the view's required Text (which the scripts already fill with `{run}`) in the notification's text. Its
  title is unchanged, as the existing suite expects.
- A `RemindMe` action saves a reminder due tomorrow, holding the Text and about the user's contact.

Two members, `pf/pf-cockpit-steps.xml` and `sc/sc-cockpit-steps.xml`, join `inbox.suite.xml`, whose restore member already
clears the inbox. Each covers:

- a notification: present, unread, absent for another `{run}`; opened; the contact's view answers a `testValue`; the
  notification is then read;
- a reminder: present before it fires; opened; then deleted through `/cockpit`, because a user may have at most 200
  unfired;
- the inbox: by provider, with a `maxRows` that needs "Show more" (Fill My Inbox gives 25); opened; empty after Clear My
  Inbox;
- `timeoutMillis` on a notification;
- the panel left closed when the step opened it, and left open when the script did;
- steps after `navigateCockpit` that depend on its context: data entry and a save.

Inline failure tests under Verify, as `@Test` with `assertAll`, for each row of [How they fail](#the-steps) that the
kitchen sink can cause: Break My Inbox, task 3's list link, task 5's missing link, the wrong document, no matching row.
The "no cockpit" probe is unit-tested in `InterpretedWebDriverExecutorTest`.

### 5. Recorder (second stream)

A click on a row in the panel records `navigateCockpit` with the row's title as `rowContaining` and the link's module and
document. The panel's button, tabs, close and "Show more" record nothing. Other clicks in the panel stay unmapped
comments. The PrimeFaces page load that follows must not also be recorded as a navigation. First run the present
recorder against the panel and write down what it does, as it is known only from source. Recorded text is literal, so
the usual advice to replace it with `{run}` applies.

### 6. Documentation

`docs/sail.md`: op-code rows, the `{run}` attribute list, renderer hooks, the synchronisation changes, other executors,
known limitations, upgrading, the suite's section, and the recorder's table. Add a short worked example for applications:
A submits, B signs in, finds the item in the inbox, opens it and approves it. `docs/skyve-12-changes.md`: the breaking
`Executor` methods and a line in "The cockpit".

## Acceptance checklist

- [ ] Both steps pass in both renderers from one script body, differing only in sign-in, UX/UI and fixture navigation.
- [ ] No selector, label or wait in the steps' implementation depends on a translated string or a style class.
- [ ] `testCockpit` finds a notification sent by the step before it, in SmartClient with the panel already open.
- [ ] `testCockpit` leaves the badge count, read state and panel's open state as they were.
- [ ] `testCockpit item="reminder"` passes with the job scheduler off.
- [ ] `maxRows="0"` fails, and does not pass, when the fetch or the provider failed.
- [ ] `navigateCockpit` fails before clicking when the link is not the named document's.
- [ ] Steps after `navigateCockpit` use its context, saving included, in both renderers.
- [ ] A page with no cockpit fails at once, without waiting out the timeout.
- [ ] Under 960 pixels both steps work on the sheet.
- [ ] A slow provider does not delay the badge or other groups.
- [ ] `SailLanguageCoverageTest`, `SailScriptsUnmarshalTest`, `SailLanguageXmlTest` and `SuiteXmlTest` pass; the two
      copies of `sail.xsd` are identical.
- [ ] The existing cockpit, inbox and messages suites pass unchanged.
- [ ] A harness file an application needs is under `util`.
- [ ] Recorder: a recorded row click replays unedited in both renderers.

## Better engineering notes

- **Risk: the sheet.** Phone coverage is the least known part. Check early that editorial shows the cockpit's button at
  phone width.
- **Risk: the panel under a modal.** In SmartClient an open window covers the desktop. The real click then fails with the
  harness's "covered by" diagnosis, which is right, but the message should say to close the windows first.
- **Follow-up:** the PF and SC messages scripts are near copies (`01-conversations.xml` differs in 19 diff lines of about
  360), mostly by the button's selector. `data-skyve-cockpit-button` makes that selector common. SAIL cannot share
  steps between files, so the copies stay.
- **Follow-up:** promote `sail.cockpit.TypeText` to `org.skyve.sail.call` if an application needs to type outside Skyve's
  widgets.
- **Follow-up:** open lists from inbox rows (`navigateCockpit` with a list context), if an application's provider links to
  lists.

## AI validation plan

Maven runs in an rsync'd mirror. SAIL runs against a disposable server on the stream's own port offset.

1. `npm test` in skyve-vue: the attributes; `refresh` resolving with rendered rows, joining a running fetch, rejecting on
   failure, and not holding up the badge.
2. Unit tests in skyve-core, skyve-ext and skyve-war, with the mirror's full Eclipse analysis and a local Sonar scan on
   the changed lines.
3. `InboxSuiteSailIT`, `CockpitSuiteSailIT`, `KitchenSinkSuiteSailIT`, headless then headed.
4. `MessagesSuiteSailIT` on a fresh database, as the panel's markup changed.
5. Once by hand: a template without the cockpit, and a user without the role; check the message.
6. One combined review of the stream. The full gate runs once, before the merge.

## AI validation results

To be filled in during execution.

## User validation suggestions

- In an application with `<cockpitRoles>` and the editorial template, write one script: A submits, B is notified and opens
  the record. Run it in both renderers.
- Take the notification out of the application's action and check that the script fails with a message that says what was
  found instead.
- Run the same script with B's cockpit role removed.
