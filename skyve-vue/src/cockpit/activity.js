import { reactive } from 'vue';
import { state, t, wide } from './state.js';
import { call, recordUrl, ServerError } from './server.js';
import { closePanel } from './visibility.js';

/** How many notifications a page holds. */
const PAGE = 20;

/**
 * The Activity tab's data: notifications newest first, paged, and the user's reminders, due first.
 */
export const activity = reactive({
	/** The notifications loaded so far, newest first. */
	notifications: [],
	/** Whether the server has older notifications than those loaded. */
	more: false,
	/** Whether the first page has arrived. */
	loaded: false,
	/** Whether the first page is being fetched (false again if that failed, so "Loading" does not stay). */
	loading: false,
	/** Whether an older page is being fetched. */
	loadingMore: false,
	/** The user's reminders, due first, fired ones included. */
	reminders: []
});

/** Counts the operations started and failed, so that a success clears only an error that came before it began. */
let sequence = 0;
/** The sequence number when the error shown was set. */
let failedAt = 0;
/** Whether the error shown came from the user's own action (kept until they dismiss it or act again). */
let userError = false;

/**
 * The message for a failure: a ServerError's own; for anything else (the panel's own failure, such as an answer of the
 * wrong shape) a general message, with the detail in the console.
 */
function messageOf(error) {
	if (error instanceof ServerError) {
		return error.message;
	}
	console.error('SKYVE.cockpit', error);
	return t('cockpit.error.unexpected');
}

/**
 * Runs one operation against the server and shows its failure. Resolves true on success.
 * - An action of the user's (byUser: mark read, mark all read, Show more, save or delete a reminder) clears the message
 *   shown as it starts, and its own failure stays until the user dismisses it or acts again: no background fetch
 *   clears it.
 * - A background fetch (counts and lists, driven by mount, opening and pushes) that succeeds clears a background
 *   failure from before it began (a stale one, such as from a moment the network was down), but not one from an
 *   operation that failed while it ran (counts and lists are fetched together, and one may fail alone).
 */
async function attempt(operation, byUser = false) {
	if (byUser) {
		state.error = null;
	}
	const started = ++sequence;
	try {
		await operation();
		if (!byUser && !userError && (failedAt < started)) {
			state.error = null;
		}
		return true;
	}
	catch (error) {
		failedAt = ++sequence;
		userError = byUser;
		state.error = messageOf(error);
		return false;
	}
}

/**
 * The items of a list answer ({items: [...]}); a TypeError (the panel's, shown as unexpected) when the answer has none.
 */
function items(path, answer) {
	if (!Array.isArray(answer?.items)) {
		throw new TypeError(`GET cockpit/${path}: no items array`);
	}
	return answer.items;
}

/**
 * A queue that runs its tasks one at a time, in the order given, whether or not earlier ones failed.
 * Returns the function that adds a task and resolves with its result.
 */
function serial() {
	let tail = Promise.resolve();
	return (task) => {
		const run = tail.then(task);
		tail = run.catch(() => undefined);
		return run;
	};
}

/**
 * A refresh on a serial queue that is queued at most once: calls made before it starts share it, and calls made while
 * it runs queue it once more, so the last state the server reports is the one shown.
 */
function refresh(enqueue, task) {
	let queued = null;
	return () => {
		queued ??= enqueue(() => {
			queued = null;
			return task();
		});
		return queued;
	};
}

/**
 * Fetches the unread counts for the badge and the tabs, on a queue of its own with the same once-more rule as the
 * Activity tab's refresh.
 */
export const refreshCounts = refresh(serial(), () => attempt(async () => {
	const counts = await call('counts');
	if (!counts) {
		throw new TypeError('GET cockpit/counts: no body');
	}
	state.counts = { activity: counts.activity ?? 0, messages: counts.messages ?? 0, inbox: counts.inbox ?? 0 };
}));

/** The Activity tab's fetches, one at a time, so that a refresh and a "Show more" cannot interleave. */
const activityQueue = serial();

/**
 * Fetches the first page of notifications again (dropping older pages loaded, so that new ones appear at the top and
 * read states are current), and the reminders.
 */
export const refreshActivity = refresh(activityQueue, async () => {
	activity.loading = !activity.loaded;
	await attempt(async () => {
		const [page, reminders] = await Promise.all([call(`notifications?limit=${PAGE}`), call('reminders')]);
		activity.notifications = items('notifications', page);
		activity.more = Boolean(page.more);
		activity.reminders = items('reminders', reminders);
		activity.loaded = true;
	});
	activity.loading = false;
});

/**
 * Fetches the page of notifications older than those shown. before is the created time of the oldest shown; the
 * server answers those created at or before it, newest first, so notifications that share that time are not skipped,
 * and the ones already shown are dropped here by id.
 */
export function loadMore() {
	if (activity.loadingMore) {
		return Promise.resolve();
	}
	activity.loadingMore = true;
	return activityQueue(async () => {
		const oldest = activity.notifications.at(-1);
		if (oldest) {
			await attempt(async () => {
				const page = await call(`notifications?before=${encodeURIComponent(oldest.created)}&limit=${PAGE}`);
				const shown = new Set(activity.notifications.map((n) => n.id));
				activity.notifications.push(...items('notifications', page).filter((n) => !shown.has(n.id)));
				activity.more = Boolean(page.more);
			}, true);
		}
		activity.loadingMore = false;
	});
}

/**
 * Marks one notification read: tells the server (with keepalive, as opening its record may leave the page at once),
 * marks the row read here, and fetches the counts. Resolves true when the server did.
 */
export async function markRead(notification) {
	const done = await attempt(() => call(`notifications/${encodeURIComponent(notification.id)}/read`, {}, true), true);
	if (done) {
		notification.read ??= new Date().toISOString();
		refreshCounts();
	}
	return done;
}

/**
 * Marks all the user's notifications read, here and on the server, and fetches the counts.
 */
export async function markAllRead() {
	if (await attempt(() => call('notifications/read', {}), true)) {
		const now = new Date().toISOString();
		for (const notification of activity.notifications) {
			notification.read ??= now;
		}
		refreshCounts();
	}
}

/**
 * Creates a reminder, or updates one when it has an id, then fetches the reminders. Resolves true when it was saved,
 * even if the list could not be fetched afterwards: the message then says it was saved (saving again would make a
 * second reminder), and the list is fetched again on the next open or changed().
 */
export async function saveReminder(reminder) {
	const saved = await attempt(() => call('reminders', reminder), true);
	if (saved) {
		await attempt(async () => {
			try {
				activity.reminders = items('reminders', await call('reminders'));
			}
			catch (error) {
				throw new ServerError(t('cockpit.reminders.savedUnlisted', messageOf(error)));
			}
		}, true);
	}
	return saved;
}

/**
 * Deletes a reminder. Resolves true when the server did.
 */
export async function deleteReminder(reminder) {
	const deleted = await attempt(() => call(`reminders/${encodeURIComponent(reminder.id)}/delete`, {}), true);
	if (deleted) {
		activity.reminders = activity.reminders.filter((r) => r.id !== reminder.id);
	}
	return deleted;
}

/**
 * Opens a record: a host that shows records in place (SmartClient) cancels the skyve-cockpit-open-record event and
 * opens it itself; otherwise the page goes to the record's router URL. A sheet closes first, as it would cover the
 * record (and, closed, it stays closed on the next page).
 */
export function openRecord({ module, document, bizId }) {
	if (!wide.value) {
		closePanel();
	}
	const event = new CustomEvent('skyve-cockpit-open-record', { cancelable: true, detail: { module, document, bizId } });
	if (window.dispatchEvent(event)) {
		window.location.assign(recordUrl({ module, document, bizId }));
	}
}
