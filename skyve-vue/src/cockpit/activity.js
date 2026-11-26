import { reactive } from 'vue';
import { state } from './state.js';
import { call, recordUrl } from './server.js';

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
	/** Whether an older page is being fetched. */
	loadingMore: false,
	/** The user's reminders, due first, fired ones included. */
	reminders: []
});

/**
 * Shows a failed call's message in the panel.
 */
function fail(error) {
	state.error = error.message;
}

/**
 * Wraps a refresh so that calls made while one is running do not run alongside it: they run it once more after it
 * ends, so the last state the server reports is the one shown and answers never arrive out of order.
 */
function coalesced(refresh) {
	let running = null;
	let again = false;
	const once = async () => {
		again = false;
		await refresh();
		if (again) {
			await once();
		}
	};
	return () => {
		if (running) {
			again = true;
		}
		else {
			running = once().finally(() => {
				running = null;
			});
		}
		return running;
	};
}

/**
 * Fetches the unread counts for the badge and the tabs.
 */
export const refreshCounts = coalesced(async () => {
	try {
		const counts = await call('counts');
		state.counts = { activity: counts.activity ?? 0, messages: counts.messages ?? 0, inbox: counts.inbox ?? 0 };
	}
	catch (error) {
		fail(error);
	}
});

/**
 * Fetches the newest notifications again, as many as are shown (at least a page), so that new ones appear at the
 * top and read states are current without losing the pages already loaded.
 */
async function refreshNotifications() {
	const limit = Math.max(PAGE, activity.notifications.length);
	const page = await call(`notifications?limit=${limit}`);
	activity.notifications = page.items;
	activity.more = page.more;
	activity.loaded = true;
}

/**
 * Fetches the user's reminders.
 */
async function refreshReminders() {
	const reminders = await call('reminders');
	activity.reminders = reminders.items;
}

/**
 * Fetches the Activity tab's notifications and reminders.
 */
export const refreshActivity = coalesced(async () => {
	try {
		await Promise.all([refreshNotifications(), refreshReminders()]);
	}
	catch (error) {
		fail(error);
	}
});

/**
 * Fetches the page of notifications older than the oldest shown.
 */
export async function loadMore() {
	const oldest = activity.notifications.at(-1);
	if (activity.loadingMore || !oldest) {
		return;
	}
	activity.loadingMore = true;
	try {
		const page = await call(`notifications?before=${encodeURIComponent(oldest.created)}&limit=${PAGE}`);
		const shown = new Set(activity.notifications.map((n) => n.id));
		activity.notifications.push(...page.items.filter((n) => !shown.has(n.id)));
		activity.more = page.more;
	}
	catch (error) {
		fail(error);
	}
	finally {
		activity.loadingMore = false;
	}
}

/**
 * Marks one notification read. Resolves true when the server did.
 */
export async function markRead(notification) {
	try {
		await call(`notifications/${encodeURIComponent(notification.id)}/read`, {});
		notification.read ??= new Date().toISOString();
		refreshCounts();
		return true;
	}
	catch (error) {
		fail(error);
		return false;
	}
}

/**
 * Marks all the user's notifications read.
 */
export async function markAllRead() {
	try {
		await call('notifications/read', {});
		const now = new Date().toISOString();
		for (const notification of activity.notifications) {
			notification.read ??= now;
		}
		refreshCounts();
	}
	catch (error) {
		fail(error);
	}
}

/**
 * Creates a reminder, or updates one when it has an id. Resolves true when the server saved it.
 */
export async function saveReminder(reminder) {
	try {
		await call('reminders', reminder);
		await refreshReminders();
		return true;
	}
	catch (error) {
		fail(error);
		return false;
	}
}

/**
 * Deletes a reminder. Resolves true when the server did.
 */
export async function deleteReminder(reminder) {
	try {
		await call(`reminders/${encodeURIComponent(reminder.id)}/delete`, {});
		activity.reminders = activity.reminders.filter((r) => r.id !== reminder.id);
		return true;
	}
	catch (error) {
		fail(error);
		return false;
	}
}

/**
 * Opens a record: a host that shows records in place (SmartClient) cancels the skyve-cockpit-open-record event and
 * opens it itself; otherwise the page goes to the record's router URL.
 */
export function openRecord({ module, document, bizId }) {
	const event = new CustomEvent('skyve-cockpit-open-record', { cancelable: true, detail: { module, document, bizId } });
	if (window.dispatchEvent(event)) {
		window.location.assign(recordUrl({ module, document, bizId }));
	}
}
