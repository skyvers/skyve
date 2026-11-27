<script setup>
/**
 * The Activity tab: the user's reminders (those not fired yet), due first, and their notifications, newest first and
 * paged. A notification opens its record, or a message's its thread in the Messages tab (and is marked read on the
 * way); a fired reminder's notification can set it again (RemindAgain); reminders are created, edited and deleted here.
 */
import { nextTick, onMounted, onBeforeUnmount, ref } from 'vue';
import { state, t } from './state.js';
import { activity, refreshActivity, loadMore, markRead, markAllRead, deleteReminder, openRecord, browserClick } from './activity.js';
import { recordUrl } from './server.js';
import { ago, dateTime } from './format.js';
import ReminderEditor from './ReminderEditor.vue';
import RemindAgain from './RemindAgain.vue';

/** Marks the elements that arrow keys move between in a list, one per row. */
const ROW = '[data-skyve-cockpit-row]';
/** How often relative times are brought up to date, in milliseconds. */
const MINUTE = 60000;

/** Now, updated every minute, so that relative times and overdue reminders stay current. */
const now = ref(Date.now());
/** The reminder being edited: null for none, or {reminder} with null for a new one. */
const editing = ref(null);
/** The element focused when the editor opened, to return to when it closes. */
let editorOpener = null;
/** The interval that updates now while the tab is shown. */
let ticker = null;

onMounted(() => {
	refreshActivity();
	ticker = setInterval(() => {
		now.value = Date.now();
	}, MINUTE);
});
onBeforeUnmount(() => clearInterval(ticker));

/**
 * A reminder's due time, as a line under its text.
 */
function reminderWhen(reminder) {
	const key = overdue(reminder) ? 'cockpit.reminders.overdue' : 'cockpit.reminders.due';
	return t(key, dateTime(reminder.due));
}

/**
 * Whether a reminder's time has passed. The server lists only reminders that have not fired, and fires them every
 * minute, so an overdue one shows only until then.
 */
function overdue(reminder) {
	return new Date(reminder.due) < now.value;
}

/**
 * The separator between parts of a line, with its spaces (strings hold none, as .properties loading would drop them).
 */
function separator() {
	return ` ${t('cockpit.separator')} `;
}

/**
 * A notification's second line: its text, and who it is from.
 */
function detail(notification) {
	return [notification.text, notification.from?.name].filter(Boolean).join(separator());
}

/**
 * The record a notification links to, or null.
 */
function recordLink(notification) {
	return notification.link?.bizId ? notification.link : null;
}

/**
 * A notification row's element's attributes: a link for a record, otherwise a button.
 */
function rowAttributes(notification) {
	const link = recordLink(notification);
	return link ? { href: recordUrl(link) } : { type: 'button' };
}

/**
 * Opens a notification: marks it read, and opens its record when it links to one, or its thread in the Messages tab
 * when it is a message's (link.thread).
 */
function openNotification(event, notification) {
	const link = recordLink(notification);
	if (link && browserClick(event)) {
		return;
	}
	event.preventDefault();
	if (!notification.read) {
		markRead(notification);
	}
	if (link) {
		openRecord(link);
	}
	else if (notification.link?.thread) {
		state.thread = { id: notification.link.thread };
		state.tab = 'messages';
	}
}

/**
 * Opens the record a reminder is about.
 */
function openAbout(event, about) {
	if (!browserClick(event)) {
		event.preventDefault();
		openRecord(about);
	}
}

/**
 * Marks one notification read, keeping focus on its row as the button goes.
 */
async function markOneRead(event, notification) {
	const row = event.currentTarget.closest('li');
	if (await markRead(notification)) {
		await nextTick();
		row.querySelector(ROW)?.focus();
	}
}

/**
 * Fetches older notifications. When there are no more, the button goes and focus moves to the first new row.
 */
async function showMore(event) {
	const list = event.currentTarget.parentElement.querySelector('ul');
	const shown = activity.notifications.length;
	await loadMore();
	if (!activity.more) {
		await nextTick();
		list?.querySelectorAll(ROW)[shown]?.focus();
	}
}

/**
 * Opens the reminder editor, for a new reminder or the one given.
 */
function edit(event, reminder) {
	editorOpener = event.currentTarget;
	editing.value = { reminder };
}

/**
 * Closes the reminder editor and puts focus back where it was opened from.
 */
async function closeEditor() {
	editing.value = null;
	await nextTick();
	(editorOpener?.isConnected ? editorOpener : document.getElementById('skyve-cockpit-new-reminder'))?.focus();
	editorOpener = null;
}

/**
 * Deletes a reminder, moving focus to the next row (or the one before, or New reminder).
 */
async function remove(event, reminder) {
	const row = event.currentTarget.closest('li');
	const near = row.nextElementSibling ?? row.previousElementSibling;
	if (await deleteReminder(reminder)) {
		await nextTick();
		(near?.querySelector(ROW) ?? document.getElementById('skyve-cockpit-new-reminder'))?.focus();
	}
}

/**
 * Arrow keys move between a list's rows; Home and End go to the first and the last. Not from inside a form in the
 * list (the chosen-time form below a row), whose inputs use those keys themselves; a form around the whole panel (a
 * host's JSF form) does not count.
 */
function keyList(event) {
	const form = event.target.closest('form');
	if (form && event.currentTarget.contains(form)) {
		return;
	}
	const rows = [...event.currentTarget.querySelectorAll(ROW)];
	const i = rows.findIndex((row) => row.closest('li').contains(document.activeElement));
	const to = { ArrowDown: i + 1, ArrowUp: i - 1, Home: 0, End: rows.length - 1 }[event.key];
	if ((to !== undefined) && rows[to]) {
		event.preventDefault();
		rows[to].focus();
	}
}
</script>

<template>
	<div class="skyve-cockpit-activity">
		<div class="skyve-cockpit-toolbar">
			<button
				id="skyve-cockpit-new-reminder"
				type="button"
				class="skyve-cockpit-button"
				:aria-expanded="String(editing !== null)"
				@click="edit($event, null)"
			>
				<svg width="16" height="16" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" aria-hidden="true"><circle cx="12" cy="12" r="9" /><path d="M12 7v5l3 2" /></svg>
				<span>{{ t('cockpit.reminders.new') }}</span>
			</button>
			<button type="button" class="skyve-cockpit-text-button" @click="markAllRead()">
				{{ t('cockpit.notifications.markAllRead') }}
			</button>
		</div>

		<ReminderEditor v-if="editing" :key="editing.reminder?.id ?? 'new'" :reminder="editing.reminder" @done="closeEditor" />

		<section v-if="activity.reminders.length" class="skyve-cockpit-section" aria-labelledby="skyve-cockpit-reminders">
			<h3 id="skyve-cockpit-reminders" class="skyve-cockpit-heading">{{ t('cockpit.reminders') }}</h3>
			<ul class="skyve-cockpit-list" @keydown="keyList">
				<li
					v-for="reminder in activity.reminders"
					:key="reminder.id"
					class="skyve-cockpit-row skyve-cockpit-reminder"
					:class="{ 'skyve-cockpit-overdue': overdue(reminder) }"
				>
					<span class="skyve-cockpit-mark" aria-hidden="true">
						<svg width="16" height="16" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round"><circle cx="12" cy="12" r="9" /><path d="M12 7v5l3 2" /></svg>
					</span>
					<span class="skyve-cockpit-row-text">
						<span class="skyve-cockpit-row-title">{{ reminder.text }}</span>
						<span class="skyve-cockpit-row-detail">
							<time :datetime="reminder.due">{{ reminderWhen(reminder) }}</time>
							<template v-if="reminder.about">
								{{ separator() }}<a class="skyve-cockpit-record" :href="recordUrl(reminder.about)" @click="openAbout($event, reminder.about)">{{ reminder.about.bizKey || t('cockpit.record') }}</a>
							</template>
						</span>
					</span>
					<button
						type="button"
						class="skyve-cockpit-icon-button"
						data-skyve-cockpit-row
						:aria-label="t('cockpit.reminders.edit')"
						:title="t('cockpit.reminders.edit')"
						@click="edit($event, reminder)"
					>
						<svg width="16" height="16" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M4 20h4L19 9l-4-4L4 16z" /><path d="M13 7l4 4" /></svg>
					</button>
					<button
						type="button"
						class="skyve-cockpit-icon-button"
						:aria-label="t('cockpit.reminders.delete')"
						:title="t('cockpit.reminders.delete')"
						@click="remove($event, reminder)"
					>
						<svg width="16" height="16" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M4 7h16M10 11v6M14 11v6M6 7l1 13h10l1-13M9 7V4h6v3" /></svg>
					</button>
				</li>
			</ul>
		</section>

		<section class="skyve-cockpit-section" aria-labelledby="skyve-cockpit-notifications">
			<h3 id="skyve-cockpit-notifications" class="skyve-cockpit-heading">{{ t('cockpit.notifications') }}</h3>
			<output v-if="activity.loading" class="skyve-cockpit-empty">{{ t('cockpit.loading') }}</output>
			<p v-else-if="activity.loaded && !activity.notifications.length" class="skyve-cockpit-empty">{{ t('cockpit.notifications.none') }}</p>
			<ul v-else-if="activity.notifications.length" class="skyve-cockpit-list" @keydown="keyList">
				<li
					v-for="notification in activity.notifications"
					:key="notification.id"
					class="skyve-cockpit-row skyve-cockpit-notification"
					:class="{ 'skyve-cockpit-unread': !notification.read }"
				>
					<component
						:is="recordLink(notification) ? 'a' : 'button'"
						v-bind="rowAttributes(notification)"
						class="skyve-cockpit-row-main"
						data-skyve-cockpit-row
						@click="openNotification($event, notification)"
					>
						<span class="skyve-cockpit-dot" aria-hidden="true"></span>
						<span class="skyve-cockpit-row-text">
							<span class="skyve-cockpit-row-title">
								{{ notification.title }}<span v-if="!notification.read" class="skyve-cockpit-sr">{{ t('cockpit.notifications.unread') }}</span>
							</span>
							<span v-if="detail(notification)" class="skyve-cockpit-row-detail">{{ detail(notification) }}</span>
						</span>
						<time class="skyve-cockpit-time" :datetime="notification.created" :title="dateTime(notification.created)">
							{{ ago(notification.created, now) }}
						</time>
					</component>
					<button
						v-if="!notification.read"
						type="button"
						class="skyve-cockpit-icon-button"
						:aria-label="t('cockpit.notifications.markRead')"
						:title="t('cockpit.notifications.markRead')"
						@click="markOneRead($event, notification)"
					>
						<svg width="16" height="16" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M5 12l5 5 9-10" /></svg>
					</button>
					<!-- after Mark read, so that its chosen-time form, on a line of its own below, is also last in Tab order -->
					<RemindAgain v-if="notification.kind === 'reminder'" :notification="notification" />
				</li>
			</ul>
			<button
				v-if="activity.more"
				type="button"
				class="skyve-cockpit-button skyve-cockpit-more"
				:aria-disabled="String(activity.loadingMore)"
				@click="showMore"
			>
				{{ t('cockpit.notifications.more') }}
			</button>
		</section>
	</div>
</template>
