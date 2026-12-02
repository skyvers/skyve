# Plan: an idle page does not reopen its push stream

## The problem

Every request to `/sse/stream` restarts the HTTP session's timeout. With more tabs open than `push.maxReceiversPerUser`
(5), each evicted tab reconnects, evicts the next oldest, and so on for ever. With six tabs and a 60 second timeout the
session was never idle for more than 4 seconds. The random reconnection delay (cockpit-perf P12) changes how often, not
whether.

Any other cause of reconnections has the same effect with one tab, such as a proxy that limits how long a response lasts.

## The fix

**A page reopens its stream by itself only while the user is active in that browser. Once there has been no input in any
of its tabs for 5 minutes, a stream that ends stays closed until the next input, and is then reopened.**

- While the user is active nothing changes: tabs over the cap take turns, and the session is being kept alive anyway.
- Once they stop, the turn-taking stops. Five tabs keep their open streams and get pushes; only the tab whose turn it
  was not (one, of six) has none. The session then times out as if there were five tabs.
- On the next input in any tab, that tab asks for its stream again. As now, the cockpit fetches what it missed when the stream opens.

It is all in `SKYVE.connectPush`. The server's behaviour does not change.

The session ends at most 5 minutes, one reconnection delay (30 seconds) and the timeout after the last input.

### Why not the two options first considered

- **Evicted tabs stop reconnecting by themselves.** Streams are evicted with only two or three tabs open: a PrimeFaces
  page opens a stream per navigation, and the server finds that the last page's has gone only when a write to it
  fails (from code reading, not measured). A few quick clicks in one tab would silence another for good.
- **Skyve keeps its own record of activity on the server.** Ignoring only `/sse/stream` is not enough. Each
  reconnection calls `onOpen`, and the cockpit then fetches its counts, an ordinary request. Skyve, and every
  application, would have to mark each request that the user did not make. The browser already knows when the user did something.

### What was checked (1 December 2026)

A throwaway server with a cap of 5, an 8 second session timeout and an 0.8 second reconnection delay, with a 3 second
idle limit in the page. Chromium, Firefox and WebKit gave the same results. Not yet run on Skyve itself.

| Case | Without the rule | With it |
|---|---|---|
| 5 tabs | expired at 8.0 to 8.1 s | expired at 8.0 to 8.1 s |
| 6 tabs | alive after 25 s, never idle over 0.82 s, 37 stream requests and 37 counts fetches | expired at 11.3 s, 10 and 10 |
| 6 tabs, idle | | 1 tab paused, no stream requests |
| then a key pressed in another tab | | the paused tab reopened, through the `storage` event |
| all streams cut while idle | | none reopened |

Script and output: `~/skyve-sail-work/cockpit/push-idle-work/`.

## Decisions (Mike, 2 December 2026)

| | Decision | Recommended | Mike |
|---|---|---|---|
| D1 | The browser-side rule above, rather than either option first considered | yes | yes |
| D2 | The idle limit: a constant, 5 minutes. Shorter ends the session sooner; longer costs a user who is waiting without touching anything, whose dropped stream stays closed | 5 minutes | yes |
| D3 | The rule covers every reopening (evictions, drops, restarts), not just evictions. Cost: an unattended screen, such as a wallboard, whose stream drops gets no pushes until it is touched | every reopening | every reopening |
| D4 | Fetches that a push causes (see Limits, 1): left for later, or part of this | later | no: documented as a limit only |
| D5 | Built once `cockpit-perf-push` has reached `cockpit` (see Order of work) | yes | moot: `cockpit` had `cockpit-perf-push` already |

## Order of work

`SKYVE.connectPush` is not on `cockpit` yet: there the script is still inline in `sse/connect.xhtml`. It is on
`cockpit-perf-push`, whose owner is also adding "ask for the stream when the tab is visible or focused" (Mike,
1 December). That change and this one need the same listeners and the same "ask again", so building both at once, or
building this on the old inline script, means writing it twice.

Done: `cockpit-perf-push` reached `cockpit` (3d8b523ae5) before this started. Branch `cockpit-push-idle` off it, worktree
`~/skyve-cockpit-push-idle`, server and mirror `~/skyve-sail-work/cockpit/run-push-idle` (port offset 460), work files
`~/skyve-sail-work/cockpit/push-idle-work`. Steps below, gates, then fast-forward `cockpit`. Nothing is pushed.

## Steps

### 1. `SKYVE.connectPush` (`skyve-web/src/js/common/util.js`)

- `IDLE_LIMIT = 300000`. When the user last did something is kept in `localStorage` (one key, a time in milliseconds), so that tabs share it.
  If `localStorage` throws, a variable of the page's own is used instead.
- `idle()`: the recorded time is not within the last `IDLE_LIMIT`. A time in the future (the clock went back) or one that is not a
  number is not believed: the page goes by its own time, or by none.
- `used()`: records the time, at most once every 30 seconds; with input (`input`), a paused page is resumed. Called by:
  - the call of `connectPush` itself (a page was loaded), and `pageshow` with `persisted`;
  - `pointerdown`, `keydown` and `wheel` on `window`, in the capture phase and passive;
  - `focus` on `window`, **not** in the capture phase, so that a script focusing a field is not taken for the user;
  - `visibilitychange` when the document becomes visible.

  These are the events, not the state: a page that stays visible and focused on an unattended screen is idle.
- `source.onerror`: if the stream has been refused for good (`allowed > UNOPENED_LIMIT`) leave it closed, as now. Otherwise, if `idle()`, pause.
  Otherwise as now. Closing in `onerror` cancels the browser's own retry.
- `ask()`: if `idle()`, pause instead of asking, as `OPTIONS` restarts the timeout too.
- `pause()`: close the stream, stop asking, set `paused`.
- Resume (only when `paused`): clear it, start the waits again (`wait`, `allowed`), and **ask before opening**, so that a tab whose
  session has ended gets 302 or 403 once and is left closed:
  - input in this tab: ask at once;
  - input in another tab (a `storage` event for the key): ask after the usual random first wait, so that tabs do not all ask together.
- A restored page clears `paused` (a page that has been left asks nothing, by `pageLeft`); `beforeunload` keeps its wait as now.
- The "visible or focused" change is folded into this: one set of listeners, one way to ask again. What that change does for a
  stream left closed for good stays as it is built.

Comment to be updated: the header says when the page reopens, what counts as activity, and why asking is what would keep a session alive.

### 2. Bundles

Rebuild both renderers' `skyve-min.js`. Do not bump `WEB_RESOURCE_FILE_VERSION`.

### 3. Server text only

`SseClientHandler`'s Javadoc on the per-user cap: tabs take turns while the user is active.

### 4. Tests

`skyve-vue/test/util-push.test.js`, extended, with the existing mutants script over the new lines (none may survive):

- [x] active: a drop is left to the browser, and a stream ended for good is asked for, as now;
- [x] idle: `onerror` when CONNECTING and when CLOSED closes and asks nothing; a question that falls due while idle is not sent;
- [x] one case for each event that counts, and that a captured `focus` from a field and a change to hidden do not;
- [x] input in this tab asks at once, and once only; a `storage` event asks after a wait; another key's does not;
- [x] a paused page answered 302 or 403 stays closed on later input; one answered 200 opens, with `onOpen` called once;
- [x] a refused-for-good stream is not paused and not resumed;
- [x] `localStorage` that throws, holds rubbish, or holds a future time; writes at most once in 30 seconds;
- [x] `pagehide`, a restored page and `beforeunload` while paused: never more than one stream.

### 5. In the browser, on WildFly 42, with the `perf-push-work` rig

Red first on the base, then green. PrimeFaces and SmartClient in Chromium, PrimeFaces in Firefox and WebKit. The session timeout is 60 seconds
and the idle limit is shortened in the page.

- [x] six tabs, cockpit on: the session expires, and the longest idle time is the timeout (base: never over 4 seconds);
- [x] the same with the cockpit off, and with five tabs (the control);
- [x] one tab behind a proxy that cuts the stream every 20 seconds: expires (base: never);
- [x] six tabs with input in one: the session stays, the tabs take turns and each gets pushes;
- [x] idle, then input before the session ends: the paused tab reopens and gets the next push;
- [x] idle until the session ends, then input: one `OPTIONS`, no session made, sign-in lands on `/skyve/`; with Remember me, one 403;
- [ ] the server restarted while idle (not run; see As built): no requests until input.

### 6. Upgrade notes (`docs/skyve-12-changes.md`)

- Push streams over the cap: take turns while the user is active; nothing to do but raise the cap where one account is
  used on many screens.
- Push streams and sessions: the "does not time out" item is replaced by the rule and by Limits 1 to 4.
- Push streams that end: the reopening table applies while the user is active.

### 7. Gates

Unit, Vitest, ECJ, local Sonar on changed lines, one combined review, then the full gate once before the fast-forward. No Spotless.

## Limits

1. **A push whose handling makes a request still restarts the timeout, with any number of tabs**: the cockpit's counts fetch, a rerender, an
   application's own function. So does a map with a refresh time. A user whose cockpit is pushed to more often than the timeout does not
   time out. The cockpit's part is new in Skyve 12. It could use the same rule (hold the fetch until the next input), at the
   cost of a stale badge on a screen nobody has touched for 5 minutes (D4).
2. A client that opens `/sse/stream` with an `EventSource` of its own, and a page still running the old script, reconnect as before.
3. Skyve does not enforce this: a page decides. A client that wants to keep its session alive always can.
4. One account used on more screens than the cap: after 5 minutes without input the screens over it get no pushes until they are touched.
   Raise the cap.
5. Typing in an iframe, such as a rich text editor's, is not seen. The cost is only that a stream that drops meanwhile waits for the next
   input outside it.

## Not in this plan

One stream shared by a browser's tabs (Web Locks and `BroadcastChannel`) would stop the turn-taking itself. It needs a secure context and does not help
one user on several devices, so this rule would still be needed.

## As built (2 December 2026)

- Steps 1 to 4, 6 and 7 done. Vitest 198 in `util-push.test.js` (953 in all); the 47 mutants of the new lines in
  `push-idle-work/mutants.py` all fail a test. Sonar JS: 0 issues on changed lines. Eclipse analysis: 0 new problems.
  One combined Opus review: no blocker or major; its minors fixed (using or coming back to a page that waits after
  another page's use asks at once; a time in the future, stored or the page's own, is not believed; the key is the
  application's own, `skyve.push.used <stream path>`; notes corrected).
- Step 5, on WildFly 42 with a 30 second session timeout and the clocks moved on 400 seconds to make the user idle
  (`push-idle-work/idle.mjs`, `results-r1.out`, `results-r2*.out`, `results.out`):

| Case | Base | Built |
|---|---|---|
| 6 tabs, idle (cockpit on) | alive after 200 s (Chromium PF and SC) | ended after 38 to 55 s (Chromium PF and SC, Firefox, WebKit) |
| 1 tab, stream cut every 15 s, idle | alive after 150 s (Chromium PF) | ended after 30 s (all four) |
| 5 tabs, idle | | ended after 31 s (Chromium PF) |
| 6 tabs, a key in one every 15 s | | alive after 150 s, every tab got pushes, never more than 5 streams (all four) |
| idle, a key in another tab, then in the paused tab | | reopened after 9 to 15 s and got the next push; then one question and open at once (all four) |
| idle until the session ended, then a key | | one OPTIONS per tab, each a redirect; no session made; nothing more (all four) |

  Not run: a real server restart while idle (a cut stream while idle stands for it). The browser check found one fault
  of its own script: a clock skew put back to 0 is a clock that goes back, after which a write less than 30 seconds
  old is not repeated.
