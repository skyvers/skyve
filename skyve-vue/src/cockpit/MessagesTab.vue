<script setup>
/**
 * The Messages tab (plan decision 50): one column, the thread list and an open thread (ThreadView) taking turns.
 * The list: "This record" pinned first while an edit view with a bizId is open (its thread, or "Start a discussion"),
 * fetched as the tab opens and whenever the open record changes; then every thread, most recent message first, unread
 * ones bold with their count, an icon for direct, channel or record, a deleted record's thread said to be one; a
 * search box (sent as q), a "New" form, paging, and the email digest switch for the user.
 */
import { computed, nextTick, onBeforeUnmount, onMounted, ref, watch } from 'vue';
import { state, t } from './state.js';
import { messages, refreshThreads, loadMoreThreads, refreshRecordThread, recordKey, saved, loadPreferences, setDigest } from './messages.js';
import { ago } from './format.js';
import NewThread from './NewThread.vue';
import ThreadView from './ThreadView.vue';

/** How often relative times are brought up to date, in milliseconds. */
const MINUTE = 60000;

const now = ref(Date.now());
const creating = ref(false);
let ticker = null;

onMounted(() => {
	if (!state.thread) {
		refreshThreads();
	}
	loadPreferences();
	ticker = setInterval(() => {
		now.value = Date.now();
	}, MINUTE);
});
onBeforeUnmount(() => clearInterval(ticker));

/**
 * "This record" follows the open record while the tab is shown (context() runs on every render: only a change counts),
 * saving it included: a new record keeps its bizId when it is saved, and only then offers a discussion.
 */
watch(() => `${recordKey(state.context)}:${saved(state.context)}`, refreshRecordThread, { immediate: true });

/**
 * The New form closes when a thread opens, the one it made included: making it unmounts the form, whose own "done" is
 * then dropped (an unmounted component's emit does nothing), so Back would find the form still open.
 */
watch(() => state.thread, (thread) => {
	if (thread) {
		creating.value = false;
	}
});

/** The pinned record's entry, when a record with a bizId is open and its thread has been fetched. */
const record = computed(() => (messages.record && (recordKey(messages.record.about) === recordKey(state.context))) ? messages.record : null);

/** The threads listed below "This record" (its thread is pinned, not repeated). */
const listed = computed(() => messages.threads.filter((thread) => thread.id !== record.value?.thread?.id));

/** A thread's name in the list: a deleted record's is said to be one. */
function nameOf(thread) {
	return thread.about?.deleted ? t('cockpit.messages.deletedRecord', thread.name) : thread.name;
}

/** Shows a thread. */
function show(thread) {
	state.thread = { id: thread.id };
}

/** Shows the pinned record's discussion: its thread, or a discussion not started (its first post makes the thread). */
function showRecord() {
	state.thread = record.value.thread ? { id: record.value.thread.id } : { about: { ...record.value.about } };
}

/** Focuses a thread's row, or the search box when it is not listed. */
function focusRow(id) {
	const row = [...document.querySelectorAll('#skyve-cockpit [data-skyve-cockpit-thread]')].find((button) => button.dataset.skyveCockpitThread === id);
	(row ?? document.getElementById('skyve-cockpit-thread-search'))?.focus();
}

/**
 * Back from a thread to the list, which is fetched again, with focus on that thread's row (or the search box). The
 * row shown may leave with the fetch (a thread just made with no message is not listed), taking focus with it, so
 * focus is put back once the list has arrived when it has gone.
 */
async function back(id) {
	state.thread = null;
	const fetched = refreshThreads();
	await nextTick();
	focusRow(id);
	await fetched;
	await nextTick();
	if (!document.activeElement || (document.activeElement === document.body)) {
		focusRow(id);
	}
}

/** Closes the New form, with focus back on its button. */
async function created() {
	creating.value = false;
	await nextTick();
	document.getElementById('skyve-cockpit-new-thread')?.focus();
}

/** The digest switch changed: tell the server, and show the switch as the server has it when that fails. */
async function digestChanged(event) {
	const box = event.target;
	if (!await setDigest(box.checked)) {
		box.checked = messages.digest;
	}
}

</script>

<template>
	<ThreadView v-if="state.thread" @back="back" />
	<div v-else class="skyve-cockpit-messages">
		<div class="skyve-cockpit-toolbar">
			<label class="skyve-cockpit-sr" for="skyve-cockpit-thread-search">{{ t('cockpit.messages.search') }}</label>
			<input
				id="skyve-cockpit-thread-search"
				v-model="messages.q"
				class="skyve-cockpit-input"
				type="search"
				autocomplete="off"
				:placeholder="t('cockpit.messages.search')"
				@input="refreshThreads()"
			/>
			<button
				id="skyve-cockpit-new-thread"
				type="button"
				class="skyve-cockpit-button"
				:aria-expanded="String(creating)"
				@click="creating = !creating"
			>
				{{ t('cockpit.messages.new') }}
			</button>
		</div>

		<NewThread v-if="creating" @done="created" />

		<section v-if="record" class="skyve-cockpit-section" aria-labelledby="skyve-cockpit-this-record">
			<h3 id="skyve-cockpit-this-record" class="skyve-cockpit-heading">{{ t('cockpit.messages.thisRecord') }}</h3>
			<ul class="skyve-cockpit-list">
				<li class="skyve-cockpit-row" :class="{ 'skyve-cockpit-unread': record.thread?.unread }">
					<button type="button" class="skyve-cockpit-row-main" :data-skyve-cockpit-thread="record.thread?.id" @click="showRecord">
						<span class="skyve-cockpit-mark" aria-hidden="true">
							<svg width="16" height="16" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linejoin="round"><path d="M6 3h9l4 4v14H6z" /><path d="M15 3v4h4" /></svg>
						</span>
						<span class="skyve-cockpit-row-text">
							<span class="skyve-cockpit-row-title">{{ record.thread ? nameOf(record.thread) : t('cockpit.messages.startDiscussion') }}</span>
							<span v-if="!record.thread" class="skyve-cockpit-row-detail">{{ record.about.bizKey || t('cockpit.record') }}</span>
						</span>
						<span v-if="record.thread?.unread" class="skyve-cockpit-count">
							<span aria-hidden="true">{{ record.thread.unread }}</span>
							<span class="skyve-cockpit-sr">{{ t('cockpit.tab.unread', record.thread.unread) }}</span>
						</span>
					</button>
				</li>
			</ul>
		</section>

		<section class="skyve-cockpit-section" aria-labelledby="skyve-cockpit-threads">
			<h3 id="skyve-cockpit-threads" class="skyve-cockpit-heading">{{ t('cockpit.messages.threads') }}</h3>
			<output v-if="messages.loading" class="skyve-cockpit-empty">{{ t('cockpit.loading') }}</output>
			<p v-else-if="messages.loaded && !listed.length" class="skyve-cockpit-empty">
				{{ messages.q.trim() ? t('cockpit.messages.noMatch') : t('cockpit.messages.none') }}
			</p>
			<ul v-else-if="listed.length" class="skyve-cockpit-list">
				<li v-for="thread in listed" :key="thread.id" class="skyve-cockpit-row" :class="{ 'skyve-cockpit-unread': thread.unread }">
					<button type="button" class="skyve-cockpit-row-main" :data-skyve-cockpit-thread="thread.id" @click="show(thread)">
						<span class="skyve-cockpit-mark" :title="t(`cockpit.messages.kind.${thread.kind}`)">
							<svg v-if="thread.kind === 'direct'" width="16" height="16" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" aria-hidden="true"><circle cx="12" cy="8" r="4" /><path d="M4 21a8 8 0 0 1 16 0" /></svg>
							<svg v-else-if="thread.kind === 'channel'" width="16" height="16" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" aria-hidden="true"><path d="M9 4L7 20M17 4l-2 16M4 9h16M3 15h16" /></svg>
							<svg v-else width="16" height="16" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linejoin="round" aria-hidden="true"><path d="M6 3h9l4 4v14H6z" /><path d="M15 3v4h4" /></svg>
							<span class="skyve-cockpit-sr">{{ t(`cockpit.messages.kind.${thread.kind}`) }}</span>
						</span>
						<span class="skyve-cockpit-row-text">
							<span class="skyve-cockpit-row-title">{{ nameOf(thread) }}</span>
							<span v-if="thread.muted" class="skyve-cockpit-row-detail">{{ t('cockpit.messages.muted') }}</span>
						</span>
						<time class="skyve-cockpit-time" :datetime="thread.last">{{ ago(thread.last, now) }}</time>
						<span v-if="thread.unread" class="skyve-cockpit-count">
							<span aria-hidden="true">{{ thread.unread }}</span>
							<span class="skyve-cockpit-sr">{{ t('cockpit.tab.unread', thread.unread) }}</span>
						</span>
					</button>
				</li>
			</ul>
			<button
				v-if="messages.more"
				type="button"
				class="skyve-cockpit-button skyve-cockpit-more"
				:aria-disabled="String(messages.loadingMore)"
				@click="loadMoreThreads"
			>
				{{ t('cockpit.messages.more') }}
			</button>
		</section>

		<label v-if="messages.digest !== null" class="skyve-cockpit-digest">
			<input type="checkbox" :checked="messages.digest" @change="digestChanged" />
			{{ t('cockpit.messages.digest') }}
		</label>
	</div>
</template>
