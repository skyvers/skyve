import { state } from './state.js';
import { call } from './server.js';
import { attemptInBackground, refresh, serial } from './attempt.js';

/**
 * The longest that the counts fetch of the stream reopening waits, in milliseconds (a push says its own, its spread):
 * each tab waits a random time up to it, so that the streams of many tabs reopening when the server restarts, or a push
 * to many, is not answered by all of them at once.
 */
const COUNTS_DELAY = 2000;
/** The most that a push's spread counts for, in milliseconds. */
const MAX_SPREAD = 10000;

/** The timer of the counts fetch that waits, or null when none does. */
let waiting = null;
/** When the fetch that waits is due (by performance.now()), meaningful only while one does. */
let due = 0;

/**
 * Whether the Inbox tab has set the inbox count since the counts were last asked for: its groups' sum then stands when
 * they arrive, so that the badge says what the tab's headings do.
 */
let inboxSummed = false;

/**
 * Sets the inbox count from the Inbox tab's groups.
 */
export function setInboxCount(sum) {
	state.counts.inbox = sum;
	inboxSummed = true;
}

/**
 * Fetches the unread counts for the badge and the tabs, on a queue of its own with the same once-more rule as the
 * Activity tab's refresh.
 */
const fetchCounts = refresh(serial(), () => attemptInBackground(async () => {
	const counts = await call('counts');
	if (!counts) {
		throw new TypeError('GET cockpit/counts: no body');
	}
	const inbox = inboxSummed ? state.counts.inbox : (counts.inbox ?? 0);
	state.counts = { activity: counts.activity ?? 0, messages: counts.messages ?? 0, inbox };
}));

/**
 * Fetches the counts at once, in place of a fetch that waits (see refreshCountsSoon).
 */
export function refreshCounts() {
	if (waiting === null) {
		inboxSummed = false;
	}
	else {
		clearTimeout(waiting);
		waiting = null;
	}
	return fetchCounts();
}

/**
 * Fetches the counts after a random time up to a push item's spread, in milliseconds (it grows with how many users the
 * push went to), or up to COUNTS_DELAY when there is none, or what is given is not a finite number of 0 or more. Calls
 * made while a fetch waits share it: it is never made later, and is made earlier when a call's own time is sooner, so
 * that a push to a few users is not held behind one to many.
 */
export function refreshCountsSoon(spread) {
	const longest = (Number.isFinite(spread) && (spread >= 0)) ? Math.min(spread, MAX_SPREAD) : COUNTS_DELAY;
	const delay = Math.random() * longest; // NOSONAR javascript:S2245 it only spreads the tabs' fetches out: nothing secret rests on it
	const at = performance.now() + delay;
	if (waiting === null) {
		inboxSummed = false;
	}
	else if (at < due) {
		clearTimeout(waiting);
	}
	else {
		return;
	}
	due = at;
	waiting = setTimeout(() => {
		waiting = null;
		fetchCounts();
	}, delay);
}
