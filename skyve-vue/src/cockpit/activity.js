import { reactive } from 'vue';
import { t, wide } from './state.js';
import { call, recordUrl, ServerError } from './server.js';
import { attemptByUser, attemptInBackground, messageOf, refresh, serial } from './attempt.js';
import { refreshCounts } from './counts.js';
import { closePanel } from './visibility.js';

/** How many notifications a page holds, and how many inbox items. */
export const PAGE = 20;
/** The most notifications or inbox items the server answers at once (CockpitServlet's cap on limit). */
export const MAX_LIMIT = 100;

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
	/** Whether the first page is being fetched or waited for (false if that failed, so "Loading" does not stay). */
	loading: true,
	/** Whether an older page is being fetched. */
	loadingMore: false,
	/** The user's reminders that have not fired, due first (a fired one is a notification). */
	reminders: []
});

/**
 * The items of a list answer ({items: [...]}); a TypeError (the panel's, shown as unexpected) when the answer has none.
 */
export function items(path, answer) {
	if (!Array.isArray(answer?.items)) {
		throw new TypeError(`GET cockpit/${path}: no items array`);
	}
	return answer.items;
}

/** The Activity tab's fetches, one at a time, so that a refresh and a "Show more" cannot interleave. */
const activityQueue = serial();

/**
 * Fetches the newest notifications again, as many as are shown (at least a page, at most the server's cap), so that
 * new ones appear at the top and read states are current without dropping the pages "Show more" loaded: the row the
 * user just acted on stays, and so does focus on it. Also fetches the reminders.
 */
export const refreshActivity = refresh(activityQueue, async () => {
	activity.loading = !activity.loaded;
	const limit = Math.min(MAX_LIMIT, Math.max(PAGE, activity.notifications.length));
	await attemptInBackground(async () => {
		const [page, reminders] = await Promise.all([call(`notifications?limit=${limit}`), call('reminders')]);
		activity.notifications = items('notifications', page);
		activity.more = Boolean(page.more);
		activity.reminders = items('reminders', reminders);
		activity.loaded = true;
	});
	activity.loading = false;
});

/**
 * Fetches the page of notifications after those shown. before and beforeId are the created time and id of the last
 * one shown; the server answers those after it in its order (created, then id, both descending), so notifications
 * that share a time are neither skipped nor repeated.
 */
export function loadMore() {
	if (activity.loadingMore) {
		return Promise.resolve();
	}
	activity.loadingMore = true;
	return activityQueue(async () => {
		const oldest = activity.notifications.at(-1);
		if (oldest) {
			await attemptByUser(async () => {
				const page = await call(`notifications?before=${encodeURIComponent(oldest.created)}&beforeId=${encodeURIComponent(oldest.id)}&limit=${PAGE}`);
				activity.notifications.push(...items('notifications', page));
				activity.more = Boolean(page.more);
			});
		}
		activity.loadingMore = false;
	});
}

/**
 * Marks one notification read: tells the server (with keepalive, as opening its record may leave the page at once),
 * marks the row read here, and fetches the counts. Resolves true when the server did.
 */
export async function markRead(notification) {
	const done = await attemptByUser(() => call(`notifications/${encodeURIComponent(notification.id)}/read`, {}, { keepalive: true }));
	if (done) {
		notification.read ??= new Date().toISOString();
		refreshCounts();
	}
	return done;
}

/**
 * The notification kinds that "Mark all read" leaves: a message or a mention is read by reading its thread, and counts
 * in messages, not activity, so that they are counted once.
 */
const MESSAGE_KINDS = new Set(['message', 'mention']);

/**
 * Marks all the user's notifications read but message and mention ones, here and on the server, and fetches the
 * counts.
 */
export async function markAllRead() {
	if (await attemptByUser(() => call('notifications/read', {}))) {
		const now = new Date().toISOString();
		for (const notification of activity.notifications) {
			if (!MESSAGE_KINDS.has(notification.kind)) {
				notification.read ??= now;
			}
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
	const saved = await attemptByUser(() => call('reminders', reminder));
	if (saved) {
		await refetchReminders();
	}
	return saved;
}

/**
 * Fetches the reminders after a user action made one, as part of that action: a failure says the reminder was made
 * (doing it again would make a second), and the list is fetched again on the next open or changed().
 */
async function refetchReminders() {
	await attemptByUser(async () => {
		try {
			activity.reminders = items('reminders', await call('reminders'));
		}
		catch (error) {
			throw new ServerError(t('cockpit.reminders.savedUnlisted', messageOf(error)));
		}
	});
}

/**
 * "Remind me again" from a fired reminder's notification: the server makes a new reminder from it,
 * due at due (an ISO timestamp), marks the notification read and answers the new reminder. A user action under the
 * rule at state.error.
 * On success it changes, here: the notification given (its read time is set, or kept if it was read already), the
 * counts (fetched again) and the Reminders list (the answered reminder joins it in due order). A 2xx answer without
 * the reminder still counts as done, as the server has acted: the list is fetched instead, and if that fails the
 * message says the reminder was made (cockpit.reminders.savedUnlisted). On failure of the call itself nothing changes
 * but the message shown. Resolves true when the call succeeded, whatever became of the list.
 */
export async function remindAgain(notification, due) {
	let answered = null;
	const done = await attemptByUser(async () => {
		answered = await call(`notifications/${encodeURIComponent(notification.id)}/remind`, { due });
	});
	if (done) {
		notification.read ??= new Date().toISOString();
		refreshCounts();
		if (answered?.id && answered.due) {
			activity.reminders = [...activity.reminders.filter((r) => r.id !== answered.id), answered]
				.sort((a, b) => new Date(a.due) - new Date(b.due));
		}
		else {
			await refetchReminders();
		}
	}
	return done;
}

/**
 * Deletes a reminder. Resolves true when the server did.
 */
export async function deleteReminder(reminder) {
	const deleted = await attemptByUser(() => call(`reminders/${encodeURIComponent(reminder.id)}/delete`, {}));
	if (deleted) {
		activity.reminders = activity.reminders.filter((r) => r.id !== reminder.id);
	}
	return deleted;
}

/**
 * Whether a click on a link should be left to the browser: a new tab or window, or a download.
 */
export function browserClick(event) {
	return event.button !== 0 || event.ctrlKey || event.metaKey || event.shiftKey || event.altKey;
}

/**
 * Opens a link in the page. A sheet closes first, as it would cover what opens (and, closed, it stays closed on the
 * next page); then a host that shows it in place (SmartClient) cancels the event, of the type and detail given, and
 * opens it itself; otherwise the page goes to url.
 */
export function openInPage(type, detail, url) {
	if (!wide.value) {
		closePanel();
	}
	if (window.dispatchEvent(new CustomEvent(type, { cancelable: true, detail }))) {
		window.location.assign(url);
	}
}

/**
 * Opens a record, through the cancellable skyve-cockpit-open-record event, with detail {module, document, bizId}, or
 * the record's router URL (see openInPage).
 */
export function openRecord({ module, document, bizId }) {
	openInPage('skyve-cockpit-open-record', { module, document, bizId }, recordUrl({ module, document, bizId }));
}
