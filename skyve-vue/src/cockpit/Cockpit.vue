<script setup>
/**
 * The cockpit panel: a header, the four tabs and the selected tab's content. Docked beside the page on a wide window,
 * with a drag handle on its left edge to change its width; a full-screen sheet (a modal dialog) on a narrow one.
 * The handle is a button (dragged, or moved with the arrow keys) whose label says the width.
 */
import { nextTick, watch } from 'vue';
import { state, t, wide, width, maxWidth, clampWidth, saveWidth, MIN_WIDTH } from './state.js';
import { closePanel, focusPanel, PANEL_ID } from './visibility.js';
import ActivityTab from './ActivityTab.vue';
import MessagesTab from './MessagesTab.vue';
import InboxTab from './InboxTab.vue';

/** The tabs, in order. Assistant comes in a later phase. */
const TABS = ['assistant', 'messages', 'inbox', 'activity'];
/** How far an arrow key moves the drag handle, in pixels. */
const KEY_STEP = 16;
/** The elements Tab reaches in a sheet (not a menu's items, which are reached with the arrow keys). */
const FOCUSABLE = ':is(a[href], button:not([disabled]), input:not([disabled]), textarea:not([disabled]), [tabindex]):not([tabindex="-1"])';

/**
 * A sheet is modal, so it takes focus whenever it appears: opened by the host's open(), restored by a replayed queue,
 * or a docked panel's window narrowed. (Not a <dialog> with showModal(): the panel is one element whether docked or a
 * sheet, so a window resized across 960 pixels keeps what is in it, such as a reminder being typed.)
 */
watch(() => state.open && !wide.value, (sheet) => {
	if (sheet) {
		nextTick(() => {
			if (!document.getElementById(PANEL_ID)?.contains(document.activeElement)) {
				focusPanel();
			}
		});
	}
}, { immediate: true });

/**
 * A tab's count, unread or (Inbox) waiting: Assistant has none.
 */
function count(tab) {
	return state.counts[tab] ?? 0;
}

/**
 * Selects a tab and focuses it.
 */
function selectTab(tab) {
	state.tab = tab;
	nextTick(() => document.getElementById(`skyve-cockpit-tab-${tab}`)?.focus());
}

/**
 * Arrow keys, Home and End move between the tabs, selecting as they go.
 */
function keyTabs(event) {
	const i = TABS.indexOf(state.tab);
	const to = { ArrowLeft: i - 1, ArrowRight: i + 1, Home: 0, End: TABS.length - 1 }[event.key];
	if (to !== undefined) {
		event.preventDefault();
		selectTab(TABS[(to + TABS.length) % TABS.length]);
	}
}

/**
 * Keeps Tab inside the sheet, and closes the sheet on Escape.
 */
function keyPanel(event) {
	if (wide.value) {
		return;
	}
	if (event.key === 'Escape') {
		event.preventDefault();
		closePanel();
	}
	else if (event.key === 'Tab') {
		const focusable = [...event.currentTarget.querySelectorAll(FOCUSABLE)];
		const first = focusable[0];
		const last = focusable.at(-1);
		if (event.shiftKey && (document.activeElement === first)) {
			event.preventDefault();
			last.focus();
		}
		else if (!event.shiftKey && (document.activeElement === last)) {
			event.preventDefault();
			first.focus();
		}
	}
}

/**
 * Drags the panel's left edge: the panel widens as the pointer moves left, within its minimum and maximum.
 */
function drag(event) {
	if (event.button !== 0) {
		return;
	}
	event.preventDefault();
	const handle = event.currentTarget;
	const startX = event.clientX;
	const startWidth = width.value;
	const move = (e) => {
		state.chosenWidth = clampWidth(startWidth + startX - e.clientX);
	};
	const end = () => {
		handle.removeEventListener('pointermove', move);
		handle.removeEventListener('pointerup', end);
		handle.removeEventListener('pointercancel', end);
		saveWidth();
	};
	handle.setPointerCapture(event.pointerId);
	handle.addEventListener('pointermove', move);
	handle.addEventListener('pointerup', end);
	handle.addEventListener('pointercancel', end);
}

/**
 * Arrow keys widen and narrow the panel from the drag handle; Home and End take it to its minimum and maximum.
 */
function keyResize(event) {
	const to = {
		ArrowLeft: width.value + KEY_STEP,
		ArrowRight: width.value - KEY_STEP,
		Home: MIN_WIDTH,
		End: maxWidth.value
	}[event.key];
	if (to !== undefined) {
		event.preventDefault();
		state.chosenWidth = clampWidth(to);
		saveWidth();
	}
}
</script>

<template>
	<aside
		v-if="state.open"
		:id="PANEL_ID"
		class="skyve-cockpit"
		:class="{ 'skyve-cockpit-sheet': !wide }"
		:style="wide ? { width: `${width}px` } : null"
		:role="wide ? null : 'dialog'"
		:aria-modal="wide ? null : 'true'"
		aria-labelledby="skyve-cockpit-title"
		@keydown="keyPanel"
	>
		<button
			v-if="wide"
			type="button"
			class="skyve-cockpit-resize"
			:aria-label="t('cockpit.resize', width)"
			:title="t('cockpit.resize', width)"
			@pointerdown="drag"
			@keydown="keyResize"
		></button>
		<header class="skyve-cockpit-header">
			<h2 id="skyve-cockpit-title" class="skyve-cockpit-title">{{ t('cockpit.title') }}</h2>
			<button
				type="button"
				class="skyve-cockpit-icon-button"
				:aria-label="t('cockpit.close')"
				:title="t('cockpit.close')"
				@click="closePanel()"
			>
				<svg width="18" height="18" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" aria-hidden="true"><path d="M6 6l12 12M18 6L6 18" /></svg>
			</button>
		</header>
		<div class="skyve-cockpit-tabs" role="tablist" :aria-label="t('cockpit.tabs')" @keydown="keyTabs">
			<button
				v-for="tab in TABS"
				:id="`skyve-cockpit-tab-${tab}`"
				:key="tab"
				type="button"
				role="tab"
				class="skyve-cockpit-tab"
				aria-controls="skyve-cockpit-tabpanel"
				:aria-selected="String(state.tab === tab)"
				:tabindex="(state.tab === tab) ? 0 : -1"
				@click="selectTab(tab)"
			>
				<span>{{ t(`cockpit.tab.${tab}`) }}</span>
				<span v-if="count(tab)" class="skyve-cockpit-count">
					<span aria-hidden="true">{{ count(tab) }}</span>
					<span class="skyve-cockpit-sr">{{ t((tab === 'inbox') ? 'cockpit.tab.attention' : 'cockpit.tab.unread', count(tab)) }}</span>
				</span>
			</button>
		</div>
		<div v-if="state.error" class="skyve-cockpit-error" role="alert">
			<span class="skyve-cockpit-error-text">{{ state.error }}</span>
			<button type="button" class="skyve-cockpit-text-button" @click="state.error = null">{{ t('cockpit.error.dismiss') }}</button>
		</div>
		<div
			id="skyve-cockpit-tabpanel"
			class="skyve-cockpit-body"
			role="tabpanel"
			:aria-labelledby="`skyve-cockpit-tab-${state.tab}`"
			:tabindex="(state.tab === 'assistant') ? 0 : null"
		>
			<ActivityTab v-if="state.tab === 'activity'" />
			<MessagesTab v-else-if="state.tab === 'messages'" />
			<InboxTab v-else-if="state.tab === 'inbox'" />
			<p v-else class="skyve-cockpit-coming">{{ t('cockpit.coming') }}</p>
		</div>
	</aside>
</template>
