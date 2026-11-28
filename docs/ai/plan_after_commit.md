# Plan: after-commit actions, async actions and asynchronous mail

## Summary

Code that does not own its transaction, such as a Bizlet, an action or a job step, cannot send a mail, post to Slack
or call an API "after the commit": the commit happens later, in the `finally` block of whatever servlet, filter or job
started the transaction. So today mail is sent at once, on the request thread, before the commit. A slow SMTP server
holds up the request, and a mail goes out for work that is then rolled back.

This plan adds three things:

1. **`Persistence.addAfterCommit(ThrowingRunnable)`**: add an action that runs only once the current transaction has
   committed. Rolling back drops it. Actions run off the request thread, on one shared executor, each in a persistence
   and transaction of its own as the user who queued it, so an action is ordinary Skyve code.
2. **`EXT.runAsync(ThrowingRunnable)` and `EXT.callAsync(Callable)`**: run an action off the thread now, on the same
   executor and in the same way, without waiting for a commit. For short work (seconds); jobs stay the answer for long
   work.
3. **Asynchronous mail on the same executor**, built on `callAsync`: `sendMailAsync`, `sendBulkMailAsync` (now, off the thread) and
   `sendMailAfterCommit`, `sendBulkMailAfterCommit` (after the commit, off the thread). `sendMail` stays synchronous.

Actions are held in memory, not in the database: an action still waiting is lost on a crash or redeploy. Work that must
happen is written as a row in the transaction and picked up by a job (a durable outbox, out of scope here).

It amends decision 15 of [plan_cockpit.md](plan_cockpit.md): code that owns its commit keeps the imperative "push after
`p.commit()`" style, and the cockpit's own pushes are not changed. `addAfterCommit` is for code that does not own its
commit.

| Deliverable | Where |
|---|---|
| `ThrowingRunnable` | skyve-core `org.skyve.util` |
| `Persistence.addAfterCommit` | skyve-core `org.skyve.persistence` |
| `EXT.runAsync`, `EXT.callAsync` | skyve-ext `org.skyve.EXT` |
| Queue, run and discard in the transaction lifecycle | skyve-ext `AbstractHibernatePersistence` |
| The shared executor | skyve-ext `org.skyve.impl.util.AsyncExecutor` (new) |
| Async and after-commit mail | skyve-ext `MailService`, `PreProcessingMailService`, `MailLogUtil`, `MailServiceInjectable`, `CaptureMailService`, `NoOpMailService` |
| Start, stop and settings | skyve-web `SkyveContextListener`, `UtilImpl` |
| Skyve's own callers moved over | `WebUtil`, `TwoFactorAuthPushEmailFilter`, `SecurityUtil` |
| Upgrade notes | `docs/skyve-12-changes.md` |

## Decisions (Mike, 28 November 2026)

Mike accepted every recommendation in the design conversation.

| # | Decision |
|---|---|
| A1 | A general after-commit hook, not a typed list of mails and pushes: it will serve more than mail and push (Slack, API calls). |
| A2 | Our own functional interface `ThrowingRunnable { void run() throws Exception; }`, annotated `@FunctionalInterface` because it is public API. Not `Runnable` (no checked exceptions) or `Function` (nothing receives a result). |
| A3 | Every action runs off the committing thread, on one shared executor. |
| A4 | Each action runs in a thread-bound persistence of its own, as the user who queued it, in its own transaction, so `CORE.getPersistence()`, saves, `EXT.push` and a nested `addAfterCommit` work normally inside it. |
| A5 | An action's failure is caught and logged, its own database work is rolled back, and the other actions still run. No retry. |
| A6 | Actions run in the order they were queued within one commit. Batches from different commits may run in parallel. |
| A7 | Not durable: still-queued actions are lost on a crash or redeploy, and the unsent count is logged at shutdown. A durable outbox is out of scope. |
| A8 | Pending actions are dropped by `rollback()`, by a `commit()` that finds the transaction rollback-only, by `begin()` when it rolls back a rollback-only transaction, and by `close()` (with a warning if any were left). |
| A9 | When the executor's queue is full, the batch runs on the committing thread (nothing is lost, that request slows down). |
| A10 | Skyve's own pushes stay as they are: `CockpitServlet` and `DefaultCockpit.saveOnItsOwn` already push after their own commit. |
| A11 | Mail: new methods; `sendMail` stays synchronous so callers that catch its failure keep working. The async ones return `CompletableFuture<MailDispatchOutcome>`. `AsyncMailService` is not needed: async mail uses the same executor (`AsyncExecutor`). |
| A12 | Callers moved: the 2FA code (`TwoFactorAuthPushEmailFilter`) and the security log mail (`SecurityUtil`) to `sendMailAsync`; the password reset mail (`WebUtil`) to `sendMailAfterCommit`. `CommunicationUtil`, the admin Configuration `SendMail` test action, `BackupJob` and `CockpitDigest` stay synchronous. |
| A13 | Settings: thread count 2, queue size 1,000, shutdown wait 10 seconds. |
| A14 | Built as a side stream off `cockpit`, alongside C3, so it reaches skyve12 in Mike's single merge. |
| A15 | The method is `addAfterCommit(ThrowingRunnable)`, not `afterCommit`: it is called once per action and adds to a list, like `Mail.addTo`. |
| A16 | The executor and its settings are named for what they are, not for one use: class `org.skyve.impl.util.AsyncExecutor`, JSON section `async` (`threads`, `queueSize`, `shutdownTimeInSeconds`). It runs both `addAfterCommit` batches and `sendMailAsync`. |
| A17 | App code can run anything async with `EXT.runAsync(ThrowingRunnable)` (`CompletableFuture<Void>`) and `EXT.callAsync(Callable<T>)` (`CompletableFuture<T>`), on the same executor and with the same rules as an after-commit action, without waiting for a commit. `sendMailAsync` is built on `callAsync`. The interface is renamed `ThrowingRunnable` (was `AfterCommit`): it is a `Runnable` that may throw, nothing async about it, so it is generic and reusable (named like JUnit 4's, and leaves room for other `Throwing*` types); it lives in `org.skyve.util`. The future is for waiting on or checking the result only: Skyve work chained on it may run on a pool thread with no persistence. |
| A18 | Mike, 28 November 2026: a rollback-only action follows `commit()`: its work is discarded with `commit()`'s warning and its future completes normally; no executor check. If `commit()` later throws, async follows. |
| A19 | Async and after-commit mail (`sendMailAsync`, `sendBulkMailAsync`, `sendMailAfterCommit`, `sendBulkMailAfterCommit`) bind the user's persistence without a transaction, so no JDBC connection is held during the send (found in review r3). |

**Proposed** (this plan's choices where the decisions leave something open; the stream may adjust with a note):

- The settings go in a new optional `async` section of the application JSON (`threads`, `queueSize`,
  `shutdownTimeInSeconds`), not under `smtp` as first proposed, because the executor is no longer only for mail. All
  three are optional, so existing JSON files need no change.
- When the executor is not running (unit tests, `DomainGenerator` and other tools that never start
  `SkyveContextListener`), a batch runs on the committing thread as in A9. Tests therefore see actions and mail happen
  by the time `commit()` returns, and `CaptureMailService` keeps working unchanged.
- `sendMailAfterCommit` and `sendBulkMailAfterCommit` return `void`: the mail may never be sent (rollback), so a future
  would never complete.

## Current state observed

On `cockpit` at 6e99d41b33:

- `AbstractHibernatePersistence.commit(boolean, boolean)` (skyve-ext, line ~1197) rolls back a rollback-only
  transaction, removes the unique hashes, calls `et.commit()`, then in `finally` commits or rolls back
  `dynamicPersistence`, closes content, clears the unique-hash sets, and on `close` calls `close()` and removes the
  thread-local. It catches `RollbackException` from `et.commit()` and logs "Commit discarded" (commit-warning,
  34695f4841); Mike is handling whether that should throw. **The after-commit flag is set only after `et.commit()`
  returns, so actions never run for a transaction that was rolled back, whatever Mike decides there.**
- `rollback()` (line ~1143) leaves a rollback-only transaction active (for Faces); `begin()` (line ~875) rolls back a
  rollback-only transaction before beginning (#369).
- About 20 servlets, filters and jobs call `commit(true)` in a `finally`, e.g. `SmartClientEditServlet:538`,
  `SkyveFacesPhaseListener:376`, `SkyveFacesFilter:188`, `AbstractSkyveJob:301`. Jobs also commit part-way:
  `AbstractSkyveJob:256`, `IteratingJob:138`, `DataTierStartupJob:74`.
- `Persistence` is in skyve-core; it is implemented by `AbstractPersistence` (skyve-core), `AbstractHibernatePersistence`
  and `PersistenceInjectable` (skyve-ext). `AbstractPersistence.setForThread()` binds an instance to the thread, so a
  binding can be saved and restored.
- `MailServiceStaticSingleton.set` wraps the configured service as
  `PreProcessingMailService(LoggingMailService(configured))`. `PreProcessingMailService.normaliseMail` returns the same
  `Mail` when nothing needs changing, so it is not a copy. Providers are `SMTPMailService`, `Postmark` and
  `AzureCommunication` (the last two take `Mail` fields through an API, not MIME).
- `MailLogUtil.persist` saves the MailLog row in its own non-thread-bound persistence, as a `SuperUser` made from
  `resolveCurrentUser()`, which calls `CORE.getPersistence().getUser()`. On a pool thread that would create a
  thread-bound persistence with no user and never close it.
- `TwoFactorAuthPushEmailFilter.pushNotification` runs in the Spring Security chain, reads `ADM_Configuration` over raw
  JDBC and is not in a Skyve transaction. `WebUtil` (~line 600 to 641) saves the password reset token and sends the mail
  in the same transaction, before `p.commit(true)`: a mail can carry a token whose save then fails.
- `PushMessage` starts and stops a single-thread reaper from `SkyveContextListener` (lines 185 and 1482): the pattern
  for the new executor's lifecycle.
- The build is Java 17, so no virtual threads.

## Design

### The public API (skyve-core)

In `org.skyve.util`:

```java
@FunctionalInterface
public interface ThrowingRunnable {
	void run() throws Exception;
}
```

On `Persistence`:

```java
/**
 * Adds an action to run once the current transaction has committed. Call it once per action;
 * actions run in the order added, off this thread, ...
 */
void addAfterCommit(@Nonnull ThrowingRunnable action);
```

`AbstractPersistence` declares it abstract; `PersistenceInjectable` delegates. The Javadoc of both says:

- The action runs only if the transaction commits; a rollback drops it. It runs after `commit()` returns, on another
  thread, as the user of this persistence when it was queued, in a persistence and transaction of its own.
- Pass ids and values into the action, not beans: a bean from this persistence is detached by the time the action runs.
  Reload what is needed by id.
- Not durable: an action still waiting is lost if the server stops. Work that must happen should be a row written in the
  transaction and picked up by a job.
- Actions from one commit run in the order queued; a slow action delays the ones after it in the same commit.
- A failure is logged and is not reported to the caller, whose data is already committed.
- Give network calls in an action a timeout: an action blocked on a socket is not stopped by the shutdown interrupt,
  so it keeps running after the shutdown wait, and on an undeploy its thread keeps the old deployment loaded.

### Running async now (EXT, A17)

```java
public static @Nonnull CompletableFuture<Void> runAsync(@Nonnull ThrowingRunnable action);
public static @Nonnull <T> CompletableFuture<T> callAsync(@Nonnull Callable<T> callable);
```

- Each runs the action or callable on `AsyncExecutor` as the calling thread's persistence user, in a persistence and
  transaction of its own, exactly as one after-commit action runs (A4, A5): the transaction commits when it returns and
  is rolled back when it throws. `IllegalStateException` when the calling thread has no persistence user, with the same
  wording as `addAfterCommit`.
- The future completes with the result (`null` for `runAsync`), or exceptionally with the failure, which is also logged
  at ERROR. It is completed after the worker has committed, closed its persistence and restored the thread's binding.
- Full queue, executor not started, or stopped: run on the calling thread with its binding saved and restored (A9), so
  the future is already complete when the method returns.
- Javadoc, in addition to the `addAfterCommit` list (ids not beans, timeouts, not durable):
  - For short work, seconds at most. Long work belongs in a job (`JobScheduler.runOneShotJob`, which admins see in
    Jobs with progress and a log) or a background task tied to a view; long work here holds the threads that mail and
    after-commit actions also use (raise `async.threads` if the application needs more).
  - Use the future to wait for or check the result only. A stage chained on it (`thenApply`, `thenRun` and so on) may
    run on a pool thread after the action's persistence is closed, where `CORE.getPersistence()` would make a
    persistence with no user that is never closed. Put follow-on Skyve work in the action, or in another `runAsync`.
  - A bean returned by `callAsync` is detached from a closed persistence: return ids or values.
  - The work does not wait for the caller's transaction. To run only once it commits, use `addAfterCommit`.

### The transaction lifecycle (AbstractHibernatePersistence)

- A field `List<PendingAction>` where `PendingAction` is a record of the `ThrowingRunnable` and the `User` captured by
  `addAfterCommit` (from `getUser()`; an `IllegalStateException` if there is none, with the same wording as
  `DefaultCockpit.saveOnItsOwn`).
- `commit(close, removeUniqueHashes)`: a local `committed` set to true straight after `et.commit()` returns (and stays
  false on the rollback-only branch, the unique-hash failure branch and the `RollbackException` catch). After
  `dynamicPersistence.commit()` returns, and before `closeContent()`, take the list (copy, then clear the field) if
  `committed`, otherwise clear it. Hand a non-empty batch to `AsyncExecutor.submit(batch)` at the end of the
  `finally`, after the unique-hash sets are cleared and before `close()`, wrapped so that nothing it throws masks the
  commit's own exception.
- `rollback()`, the rollback-only path in `begin()` (`rollbackRollbackOnly`) and `close()` clear the list; `close()`
  logs a warning with the count when it was not empty.
- A transaction with no commit or rollback (a persistence left open) keeps its actions until it ends; that is what
  `close()`'s warning is for.

### The executor (skyve-ext `AsyncExecutor`, new)

- Static, like `PushMessage`'s reaper: `start(threads, queueSize)` called from `SkyveContextListener` next to
  `PushMessage.startReaper`, and `stop(shutdownTimeInSeconds)` called first in `contextDestroyed`, in the outermost
  `try` before observers are told of the shutdown, so queued actions still have the observers, job scheduler,
  caches, content manager and add-ins they may use. A job that commits after the stop runs its batch on its own
  thread (below), so nothing is lost there.
- A `ThreadPoolExecutor` with `threads` core and maximum threads, an `ArrayBlockingQueue(queueSize)`, named daemon
  threads (`skyve-async-n`), and a rejection handler that runs the batch on the calling thread (A9).
- `submit(batch)`: when not started or stopped, run the batch on the calling thread. `call(user, callable)` for
  `runAsync`, `callAsync` and async mail does the same for one callable and returns its future; `user` may be `null`
  only for Skyve's own mail path (no persistence is bound then), never from `EXT`.
- Running an action (one code path for batches and single calls, pool and calling thread): save the thread's current
  binding (if any); for each action, make a new persistence, `setForThread()`, `setUser(action.user)`, `begin()`, run, `commit(false)`; on an
  exception log it at ERROR with the action's class and the user, roll back (`setRollbackOnly()` then `commit(false)`,
  as `DefaultCockpit.rollbackQuietly` does), then carry on; in `finally` close it and restore the saved binding (or
  remove the thread-local when there was none). Actions an action queues run when its own commit succeeds, as a new
  batch.
- `stop`: `shutdown()`, `awaitTermination(shutdownTimeInSeconds)`, then `shutdownNow()` and log at WARN how many
  batches (and actions) were not run. After `stop`, `submit` runs on the calling thread.
  `shutdownTimeInSeconds` is the longest the undeploy or server stop waits, not a fixed pause: `awaitTermination`
  returns as soon as the queue is empty and running actions end, so an idle executor adds nothing. 0 means do not
  wait; drop and log. Documented with the setting.

### Mail

- `MailService` gains default methods `sendMailAsync(Mail)`, `sendBulkMailAsync(List<Mail>)` returning
  `CompletableFuture<MailDispatchOutcome>`, and `sendMailAfterCommit(Mail)`, `sendBulkMailAfterCommit(List<Mail>)`
  returning `void`. Default methods keep custom `MailService` implementations compiling.
- The async ones copy the mail on the calling thread (a new `Mail` with new recipient sets, header map and attachment
  list; attachment bytes are shared, documented), capture the user if a persistence is bound and has one, and hand
  `() -> dispatchMail(copy)` (or the bulk form) to `AsyncExecutor.call(user, ...)`, the method under `EXT.callAsync`,
  so the future completes with the outcome or exceptionally with the failure. Unlike `EXT.callAsync`, a missing user is
  allowed (the 2FA filter runs before sign-in): no persistence is bound then.
- The after-commit ones copy on the calling thread and call `CORE.getPersistence().addAfterCommit(() ->
  getMailService().dispatchMail(copy))` (or the bulk form), so they share A4 to A8.
- `MailLogUtil.resolveCurrentUser()` uses `AbstractPersistence.isPresent()` before `get()`, so it never creates a
  persistence on a thread that has none. A mail sent with no user is logged exactly as it is today for the same caller
  (the stream checks what the 2FA path logs now and keeps it).
- `MailServiceInjectable` delegates the four methods. `CaptureMailService` records async and after-commit sends like
  `sendMail` (they reach it through the executor, which runs inline in tests). `NoOpMailService` completes futures with
  a skipped outcome.

### Callers (A12)

- `WebUtil` password reset: `sendMailAfterCommit`. The mail now goes out only once the token is saved; a mail failure
  no longer rolls back the token (the user asks again).
- `TwoFactorAuthPushEmailFilter`: `sendMailAsync`. No Skyve transaction there, so not after-commit.
- `SecurityUtil` security log mail: `sendMailAsync`.

### Settings

A new optional JSON section, parsed in `SkyveContextListener` with `applyOptionalInt` like `push`:

```json
"async": {
	"threads": 2,
	"queueSize": 1000,
	"shutdownTimeInSeconds": 10
}
```

`threads` and `queueSize` must be greater than 0, `shutdownTimeInSeconds` greater than or equal to 0, each with an
`IllegalStateException` naming the key, as the push settings do. Defaults in `UtilImpl`. The section is documented
wherever the `push` section is.

## Backward compatibility

- `Persistence` gains an abstract method: an application class implementing `Persistence` directly (rare; Skyve's own
  are updated) no longer compiles. Noted in `docs/skyve-12-changes.md`.
- `MailService` gains default methods only: custom implementations keep compiling.
- Password reset: the mail is sent after the commit, off the thread; a send failure is in MailLog and the log, not shown
  on the page. 2FA and security mails: the same, without the commit.
- No JSON change needed.

## Implementation plan

One stream, `after-commit`, off `cockpit` (Opus: product code), in two commits:

1. `ThrowingRunnable`, `Persistence.addAfterCommit`, the lifecycle in `AbstractHibernatePersistence`, `AsyncExecutor`,
   `EXT.runAsync` and `EXT.callAsync`, settings, start and stop, Javadoc, H2 tests.
2. The mail methods, `MailLogUtil`, the wrappers, the three callers, tests, `skyve-12-changes.md`.

Lighter gates, as for the cockpit streams: one combined review of the stream (one Opus correctness review), fix rounds run the
touched tests and ECJ, the full gate (unit, ECJ, local Sonar on changed lines, review-miner) once before merge into
`cockpit`. SAIL: the Apps run is not needed for this; the stream runs the admin SAIL suite (password reset) and the 2FA
member (`TwoFactorRememberSailIT` set-up from the ee11 gate memory) on the merged tree.

### Tests (H2 unless noted)

- An action runs after a successful commit, as the queuing user, with its own persistence bound, and the caller's
  thread-local binding is the same after `commit(false)` and gone after `commit(true)`.
- Not run after `rollback()`, a rollback-only `commit()`, a `RollbackException` from `et.commit()`, `begin()` on a
  rollback-only transaction, or `close()` without commit (warning logged).
- Order kept within a commit; a failing action is logged, its saves are rolled back, the next action runs.
- An action that queues another: the second runs after the first's commit.
- A job-style commit part-way (`commit(false)`, `begin()`) runs the first batch only.
- Executor: pool thread used when started; full queue and not started both run on the calling thread with the binding
  restored; `stop` waits, then logs the unsent count. Unit test with a latch, not sleeps.
- `runAsync` / `callAsync`: run as the calling user in their own committed transaction; a throw rolls back, logs and
  completes the future exceptionally; the result reaches the future; no user throws `IllegalStateException`; the
  future completes only after the worker's persistence is closed and the pool thread has no binding left; full queue
  and not started run inline and return a completed future.
- Mail: changing the `Mail` after `sendMailAsync` does not change what is sent; the future completes with the outcome
  and exceptionally on failure; MailLog written with the captured user on the worker and no persistence left bound on
  the pool thread; after-commit mail not sent on rollback; `CaptureMailService` sees all four.
- Shutdown: `stop` on an idle executor returns at once (no wait); with a latched action it waits at most the setting,
  then interrupts and logs the count; 0 does not wait.
- Callers: password reset mail sent only once the token is committed; 2FA and security mail go through
  `sendMailAsync` (`CaptureMailService` or a recording service).
- Settings: defaults, each key's validation message.

## Out of scope

- A durable outbox (a `PendingMail` document or a general one) and retries.
- `Bizlet.postCommit` or any listener: actions are queued explicitly at the call site.
- Moving the cockpit's own pushes (A10), `CommunicationUtil`, or other synchronous mail callers.
- Running actions on another node.

## Acceptance checklist

- [ ] `ThrowingRunnable` and `Persistence.addAfterCommit` with the Javadoc above; `PersistenceInjectable` delegates.
- [ ] Actions run only after a successful `et.commit()`, off the thread, in order, each in its own persistence and
      transaction as the queuing user.
- [ ] Every rollback path and `close()` drops pending actions; `close()` warns.
- [ ] A failing action is logged, rolled back, and does not stop the rest or reach the caller.
- [ ] `EXT.runAsync` and `EXT.callAsync` with the Javadoc above; `sendMailAsync` built on the same call.
- [ ] Full queue and stopped or unstarted executor run on the calling thread, binding restored.
- [ ] Shutdown waits `shutdownTimeInSeconds` then logs what was not run.
- [ ] `async` JSON section, optional, validated, documented.
- [ ] Four mail methods; copy on submit; futures; MailLog never creates a persistence on a pool thread.
- [ ] Password reset after commit; 2FA and security mail async.
- [ ] `skyve-12-changes.md`: `Persistence.addAfterCommit`, `EXT.runAsync` / `callAsync` (and when to use a job instead), the mail methods, the JSON section, the behaviour changes.
- [ ] Every changed line covered; ECJ 0 new; Sonar 0 on changed lines; review findings closed.
