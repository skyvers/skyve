import { state } from './state.js';
import { call } from './server.js';
import { attemptInBackground, refresh, serial } from './attempt.js';

/**
 * The longest that a push's counts fetch waits, in milliseconds: each tab waits a random time up to it, so that a push
 * to many tabs (or their streams reopening when the server restarts) is not answered by all of them at once.
 */
const COUNTS_DELAY = 2000;

/** The timer of the counts fetch that waits, or null when none does. */
let waiting = null;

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
 * Fetches the counts after a random time up to COUNTS_DELAY. Calls made while a fetch waits share it: the time is not
 * extended.
 */
export function refreshCountsSoon() {
	if (waiting === null) {
		inboxSummed = false;
		waiting = setTimeout(() => {
			waiting = null;
			fetchCounts();
		}, Math.random() * COUNTS_DELAY); // NOSONAR javascript:S2245 it only spreads the tabs' fetches out: nothing secret rests on it
	}
}
