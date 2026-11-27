<script setup>
/**
 * An open thread (plan decision 50): a header with back, the name, the member count and a menu (mute, notify me of
 * every message, members, leave; follow for a record thread the user has not joined); the messages, newest at the
 * bottom, older ones fetched on scrolling up with the scroll position kept, a separator when the local day changes,
 * one author's messages within 5 minutes grouped, edit only while the message's window is open and delete on the user's
 * own messages at any time (decision 8), "Message deleted" in place of removed text, and a "new messages" line where the user had read up to; then the composer.
 * The members view lists the members, and lets a channel's owner add, remove and hand over. Escape in the menu and in
 * an edit box closes only that.
 */
import { computed, nextTick, onBeforeUnmount, onMounted, ref, watch } from 'vue';
import { state, t } from './state.js';
import { messages, loadThread, loadOlder, editMessage, deleteMessage, changeSettings, join, leave, loadMembers, changeMembers, handOver } from './messages.js';
import { openRecord, browserClick } from './activity.js';
import { PANEL_ID } from './visibility.js';
import { recordUrl } from './server.js';
import { dateTime, day, time } from './format.js';
import MessageText from './MessageText.js';
import Composer from './Composer.vue';
import PeoplePicker from './PeoplePicker.vue';

/** One author's messages this close together are grouped under one name, in milliseconds. */
const GROUP = 5 * 60000;
/** How often the edit and delete buttons are checked against their window, in milliseconds. */
const TICK = 10000;
/** How near the top of the messages a scroll fetches older ones, in pixels. */
const NEAR_TOP = 48;

const emit = defineEmits(['back']);

const log = ref(null);
const composer = ref(null);
const menuButton = ref(null);
const menu = ref(null);
const expanded = ref(false);
/** Whether the members view shows in place of the messages. */
const showingMembers = ref(false);
/** The message being edited: {id, text}, or null. */
const editing = ref(null);
const now = ref(Date.now());
let ticker = null;
/** Set while older messages are added above, so that the scroll position is kept rather than moved to the bottom. */
let keepingPosition = false;

const open = computed(() => messages.open);
const thread = computed(() => messages.open.thread);

/**
 * A thread shown is opened (a record's discussion gaining its thread on its first post is the same one, so it is not),
 * with focus moving to the composer unless it is somewhere on the page outside the panel: it is in the panel when the
 * user opened the thread there, and on the body when what they clicked has gone (an Activity notification) or a ?t=
 * link opened it.
 */
watch(() => state.thread, (target, before) => {
	if (target !== before) {
		expanded.value = false;
		showingMembers.value = false;
		editing.value = null;
		loadThread().then(() => nextTick(() => {
			const focused = document.activeElement;
			if (!focused || (focused === document.body) || document.getElementById(PANEL_ID)?.contains(focused)) {
				composer.value?.focus();
			}
		}));
	}
}, { immediate: true });

onMounted(() => {
	ticker = setInterval(() => {
		now.value = Date.now();
	}, TICK);
});
onBeforeUnmount(() => clearInterval(ticker));

/** The thread's name: a deleted record's is said to be one; a discussion not started is named by its record. */
const name = computed(() => {
	const shown = thread.value;
	if (!shown) {
		return state.thread?.about?.bizKey || t('cockpit.record');
	}
	return shown.about?.deleted ? t('cockpit.messages.deletedRecord', shown.name) : shown.name;
});

/**
 * The messages as rows: a day separator when the local day changes, the "new messages" line before the first message
 * newer than where the user had read up to, and each message with whether it starts a group (a new author, a new day,
 * a line before it, or more than 5 minutes after the one before).
 */
const rows = computed(() => {
	const result = [];
	const since = open.value.newSince ? Date.parse(open.value.newSince) : null;
	let lineShown = false;
	let previous = null;
	for (const message of open.value.items) {
		const at = Date.parse(message.created);
		const newDay = !previous || (new Date(previous.created).toDateString() !== new Date(at).toDateString());
		if (newDay) {
			result.push({ key: `day-${message.id}`, day: day(message.created) });
		}
		const line = (since !== null) && !lineShown && (at > since);
		if (line) {
			lineShown = true;
			result.push({ key: 'new', line: true });
		}
		const grouped = !newDay && !line && (previous.author?.id === message.author?.id) && ((at - Date.parse(previous.created)) <= GROUP);
		result.push({ key: message.id, message, grouped });
		previous = message;
	}
	return result;
});

/** Whether a message can still be edited: its window (editableUntil) is open. */
function editable(message) {
	return Boolean(message.editableUntil) && (Date.parse(message.editableUntil) > now.value);
}

/** Whether a message can be deleted: the user's own, not deleted already, at any time (decision 8). */
function deletable(message) {
	return !message.deleted && Boolean(state.user?.id) && (message.author?.id === state.user.id);
}

/** The lines that say which mentions of a post were dropped, and why: {key, text}, keyed by the person dropped. */
function dropped(message) {
	const keys = { not_member: 'notMember', cannot_read: 'cannotRead', direct: 'direct', limit: 'limit', ineligible: 'ineligible' };
	return (open.value.notices[message.id] ?? []).map((drop) => ({
		key: drop.id,
		// the server names only people the user may choose
		text: t(`cockpit.messages.dropped.${keys[drop.reason] ?? 'ineligible'}`, drop.name ?? t('cockpit.messages.someone'))
	}));
}

/** Whether the log is scrolled to its bottom (or nearly). */
function atBottom() {
	const element = log.value;
	return !element || ((element.scrollHeight - element.scrollTop - element.clientHeight) < 40);
}

/**
 * New messages at the bottom keep the log at its bottom when it was there; older ones added above keep the place. A
 * page that does not fill the log fetches older ones, as there is nothing to scroll.
 */
watch(() => open.value.items, () => {
	if (keepingPosition) {
		return;
	}
	const follow = atBottom() || (open.value.items.length <= 1);
	nextTick(() => {
		if (follow && log.value) {
			log.value.scrollTop = log.value.scrollHeight;
		}
		fillIfShort();
	});
}, { flush: 'pre' });

/**
 * Fetches older messages, keeping what is on screen where it was, then again while they still do not fill the log.
 */
async function loadOlderKeepingPlace() {
	const element = log.value;
	if (!element || !open.value.more || open.value.loadingOlder) {
		return;
	}
	const fromBottom = element.scrollHeight - element.scrollTop;
	keepingPosition = true;
	const fetched = await loadOlder();
	await nextTick();
	element.scrollTop = element.scrollHeight - fromBottom;
	keepingPosition = false;
	if (fetched) {
		fillIfShort();
	}
}

/**
 * Fetches older messages when those shown do not fill the log (a tall panel, short messages), so that there is
 * something to scroll. Not for a log with no height (not laid out, or hidden).
 */
function fillIfShort() {
	const element = log.value;
	if (element && open.value.loaded && (element.clientHeight > 0) && (element.scrollHeight <= element.clientHeight)) {
		loadOlderKeepingPlace();
	}
}

/** Scrolling near the top fetches older messages. */
function scrolled() {
	if (log.value && (log.value.scrollTop <= NEAR_TOP)) {
		loadOlderKeepingPlace();
	}
}

/** Back to the thread list, with focus on this thread's row there. */
function back() {
	emit('back', state.thread?.id ?? null);
}

/** Opens a record that a message links to (@this), as the Activity tab does. */
function openAbout(event, about) {
	if (!browserClick(event)) {
		event.preventDefault();
		openRecord(about);
	}
}

/** Starts editing a message. */
function edit(message) {
	editing.value = { id: message.id, text: message.text };
	nextTick(() => document.getElementById(`skyve-cockpit-edit-${message.id}`)?.focus());
}

/** Stops editing, with focus back on the message's Edit button (or the composer, when the message has gone). */
function stopEditing(message) {
	editing.value = null;
	nextTick(() => (document.getElementById(`skyve-cockpit-edit-button-${message.id}`) ?? composer.value)?.focus());
}

/** Saves an edit: something in it and within the limit (the server checks again). */
async function saveEdit(message) {
	const text = editing.value?.text ?? '';
	if (text.trim() && (await editMessage(message, text))) {
		stopEditing(message);
	}
}

/** In an edit box Enter saves, Shift+Enter makes a new line, and Escape cancels the edit and goes no further. */
function keyEdit(event, message) {
	if (event.key === 'Escape') {
		event.preventDefault();
		event.stopPropagation();
		stopEditing(message);
	}
	else if ((event.key === 'Enter') && !event.shiftKey && !event.isComposing) {
		event.preventDefault();
		saveEdit(message);
	}
}

/** Deletes a message (no confirmation: it is the author's own, inside its window), with focus to the composer. */
async function remove(message) {
	if (await deleteMessage(message)) {
		composer.value?.focus();
	}
}

/** The menu's items. */
function menuItems() {
	return [...(menu.value?.querySelectorAll('[role^="menuitem"]') ?? [])];
}

/** Opens or closes the thread's menu; opened, focus goes to its first item. */
async function toggleMenu() {
	expanded.value = !expanded.value;
	if (expanded.value) {
		await nextTick();
		menuItems()[0]?.focus();
	}
}

/** Closes the menu, putting focus back on its button when asked. */
function closeMenu(refocus) {
	expanded.value = false;
	if (refocus) {
		menuButton.value?.focus();
	}
}

/** In the menu the arrow keys move (and wrap), Home and End go to the ends, and Escape closes it and goes no further. */
function keyMenu(event) {
	const all = menuItems();
	const i = all.indexOf(document.activeElement);
	const to = { ArrowDown: i + 1, ArrowUp: i - 1, Home: 0, End: all.length - 1 }[event.key];
	if (to !== undefined) {
		event.preventDefault();
		all[(to + all.length) % all.length].focus();
	}
	else if (event.key === 'Escape') {
		event.preventDefault();
		event.stopPropagation();
		closeMenu(true);
	}
	else if (event.key === 'Tab') {
		closeMenu(true);
	}
}

/** Focus leaving the button and the menu closes the menu. */
function menuFocusOut(event) {
	if (!event.currentTarget.contains(event.relatedTarget)) {
		closeMenu(false);
	}
}

/** Runs a menu choice, with the menu closed and focus back on its button. */
async function choose(action) {
	closeMenu(true);
	await action();
}

/** Shows the members view. */
async function members() {
	closeMenu(false);
	if (await loadMembers()) {
		showingMembers.value = true;
		await nextTick();
		document.getElementById('skyve-cockpit-members')?.focus();
	}
}

/** Closes the members view. */
function closeMembers() {
	showingMembers.value = false;
	nextTick(() => menuButton.value?.focus());
}

/** Whether the user owns the open channel, so may change its members. */
const owner = computed(() => (thread.value?.kind === 'channel') && thread.value.owner);
</script>

<template>
	<div class="skyve-cockpit-thread">
		<div class="skyve-cockpit-thread-header">
			<button
				type="button"
				class="skyve-cockpit-icon-button"
				:aria-label="t('cockpit.messages.back')"
				:title="t('cockpit.messages.back')"
				@click="back"
			>
				<svg width="18" height="18" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M15 6l-6 6 6 6" /></svg>
			</button>
			<div class="skyve-cockpit-row-text">
				<h3 class="skyve-cockpit-thread-name">{{ name }}</h3>
				<span v-if="thread" class="skyve-cockpit-row-detail">{{ t('cockpit.messages.memberCount', thread.members) }}</span>
			</div>
			<div v-if="thread" class="skyve-cockpit-remind" @focusout="menuFocusOut">
				<button
					ref="menuButton"
					type="button"
					class="skyve-cockpit-icon-button"
					aria-haspopup="menu"
					:aria-expanded="String(expanded)"
					:aria-label="t('cockpit.messages.menu')"
					:title="t('cockpit.messages.menu')"
					@click="toggleMenu"
				>
					<svg width="18" height="18" viewBox="0 0 24 24" fill="currentColor" aria-hidden="true"><circle cx="12" cy="5" r="1.8" /><circle cx="12" cy="12" r="1.8" /><circle cx="12" cy="19" r="1.8" /></svg>
				</button>
				<div v-if="expanded" ref="menu" class="skyve-cockpit-menu" role="menu" :aria-label="t('cockpit.messages.menu')" @keydown="keyMenu">
					<template v-if="thread.member">
						<button type="button" class="skyve-cockpit-menu-item" role="menuitemcheckbox" :aria-checked="String(thread.muted)" @click="choose(() => changeSettings({ muted: !thread.muted }))">
							{{ t('cockpit.messages.mute') }}
						</button>
						<button v-if="thread.kind !== 'direct'" type="button" class="skyve-cockpit-menu-item" role="menuitemcheckbox" :aria-checked="String(thread.notifyAll)" @click="choose(() => changeSettings({ notifyAll: !thread.notifyAll }))">
							{{ t('cockpit.messages.notifyAll') }}
						</button>
					</template>
					<button v-else-if="thread.kind === 'record'" type="button" class="skyve-cockpit-menu-item" role="menuitem" @click="choose(join)">
						{{ t('cockpit.messages.follow') }}
					</button>
					<button type="button" class="skyve-cockpit-menu-item" role="menuitem" @click="members">{{ t('cockpit.messages.members') }}</button>
					<button v-if="thread.member && !owner && (thread.kind !== 'direct')" type="button" class="skyve-cockpit-menu-item" role="menuitem" @click="choose(leave)">
						{{ t('cockpit.messages.leave') }}
					</button>
				</div>
			</div>
		</div>
		<p v-if="thread?.about?.deleted" class="skyve-cockpit-thread-notice">{{ t('cockpit.messages.recordDeleted') }}</p>

		<section v-if="showingMembers" id="skyve-cockpit-members" class="skyve-cockpit-section skyve-cockpit-members" tabindex="-1" aria-labelledby="skyve-cockpit-members-heading">
			<h3 id="skyve-cockpit-members-heading" class="skyve-cockpit-heading">{{ t('cockpit.messages.members') }}</h3>
			<ul class="skyve-cockpit-list">
				<li v-for="member in messages.members" :key="member.id" class="skyve-cockpit-row skyve-cockpit-member">
					<span class="skyve-cockpit-row-text">
						<span class="skyve-cockpit-row-title">{{ member.name }}</span>
						<span v-if="member.owner" class="skyve-cockpit-row-detail">{{ t('cockpit.messages.owner') }}</span>
					</span>
					<template v-if="owner && !member.owner">
						<button type="button" class="skyve-cockpit-text-button" @click="handOver(member.id)">{{ t('cockpit.messages.members.handOver', member.name) }}</button>
						<button
							type="button"
							class="skyve-cockpit-icon-button"
							:aria-label="t('cockpit.messages.people.remove', member.name)"
							:title="t('cockpit.messages.people.remove', member.name)"
							@click="changeMembers({ remove: [member.id] })"
						>
							<svg width="16" height="16" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" aria-hidden="true"><path d="M6 6l12 12M18 6L6 18" /></svg>
						</button>
					</template>
				</li>
			</ul>
			<div v-if="owner" class="skyve-cockpit-editor">
				<PeoplePicker
					:label="t('cockpit.messages.members.add')"
					:exclude="(messages.members ?? []).map((member) => member.id)"
					@pick="(user) => changeMembers({ add: [user.id] })"
				/>
			</div>
			<button type="button" class="skyve-cockpit-button skyve-cockpit-more" @click="closeMembers">{{ t('cockpit.messages.members.done') }}</button>
		</section>

		<template v-else>
			<div ref="log" class="skyve-cockpit-log" role="log" :aria-label="t('cockpit.tab.messages')" @scroll="scrolled">
				<output v-if="!open.loaded || open.loadingOlder" class="skyve-cockpit-empty">{{ t('cockpit.loading') }}</output>
				<p v-if="open.loaded && !open.items.length" class="skyve-cockpit-empty">{{ t('cockpit.messages.empty') }}</p>
				<template v-for="row in rows" :key="row.key">
					<p v-if="row.day" class="skyve-cockpit-day">{{ row.day }}</p>
					<p v-else-if="row.line" class="skyve-cockpit-new-line">{{ t('cockpit.messages.newLine') }}</p>
					<article v-else class="skyve-cockpit-message" :class="{ 'skyve-cockpit-grouped': row.grouped }">
						<header v-if="!row.grouped" class="skyve-cockpit-message-header">
							<span class="skyve-cockpit-author">{{ row.message.author?.name }}</span>
							<time class="skyve-cockpit-time" :datetime="row.message.created" :title="dateTime(row.message.created)">{{ time(row.message.created) }}</time>
						</header>
						<template v-if="editing?.id === row.message.id">
							<label class="skyve-cockpit-sr" :for="`skyve-cockpit-edit-${row.message.id}`">{{ t('cockpit.messages.edit') }}</label>
							<textarea
								:id="`skyve-cockpit-edit-${row.message.id}`"
								v-model="editing.text"
								class="skyve-cockpit-input"
								rows="2"
								@keydown="keyEdit($event, row.message)"
							></textarea>
							<div class="skyve-cockpit-editor-actions">
								<button type="button" class="skyve-cockpit-button skyve-cockpit-primary" @click="saveEdit(row.message)">{{ t('cockpit.messages.save') }}</button>
								<button type="button" class="skyve-cockpit-button" @click="stopEditing(row.message)">{{ t('cockpit.messages.cancel') }}</button>
							</div>
						</template>
						<p v-else-if="row.message.deleted" class="skyve-cockpit-deleted">{{ t('cockpit.messages.deleted') }}</p>
						<template v-else>
							<MessageText :text="row.message.text ?? ''" />
							<a v-if="row.message.about" class="skyve-cockpit-record skyve-cockpit-about" :href="recordUrl(row.message.about)" @click="openAbout($event, row.message.about)">{{ row.message.about.bizKey || t('cockpit.record') }}</a>
							<span v-if="row.message.edited" class="skyve-cockpit-row-detail">{{ t('cockpit.messages.edited') }}</span>
						</template>
						<div v-if="(editable(row.message) || deletable(row.message)) && (editing?.id !== row.message.id)" class="skyve-cockpit-message-actions">
							<button
								v-if="editable(row.message)"
								:id="`skyve-cockpit-edit-button-${row.message.id}`"
								type="button"
								class="skyve-cockpit-icon-button"
								:aria-label="t('cockpit.messages.edit')"
								:title="t('cockpit.messages.edit')"
								@click="edit(row.message)"
							>
								<svg width="14" height="14" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M4 20h4L19 9l-4-4L4 16z" /><path d="M13 7l4 4" /></svg>
							</button>
							<button
								v-if="deletable(row.message)"
								type="button"
								class="skyve-cockpit-icon-button"
								:aria-label="t('cockpit.messages.delete')"
								:title="t('cockpit.messages.delete')"
								@click="remove(row.message)"
							>
								<svg width="14" height="14" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M4 7h16M10 11v6M14 11v6M6 7l1 13h10l1-13M9 7V4h6v3" /></svg>
							</button>
						</div>
						<output v-for="notice in dropped(row.message)" :key="notice.key" class="skyve-cockpit-dropped">{{ notice.text }}</output>
					</article>
				</template>
			</div>
			<Composer ref="composer" />
		</template>
	</div>
</template>
