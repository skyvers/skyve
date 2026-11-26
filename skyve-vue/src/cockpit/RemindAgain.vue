<script setup>
/**
 * "Remind me again" on a fired reminder's notification (plan decision 54): a menu button whose menu sets the
 * reminder again in an hour, tomorrow at 9:00, at this time next week, or at a time chosen in a small form below the
 * row. Keyboard use follows the menu button pattern: Enter, Space or the arrow keys open the menu; the arrow keys,
 * Home and End move in it; Escape in the menu closes the menu, and Escape in the form closes the form, each putting
 * focus back on the button; Tab from the menu closes it and moves on from the button. One choice at a time: while
 * one is being sent, the others are ignored.
 */
import { nextTick, ref } from 'vue';
import { t } from './state.js';
import { remindAgain } from './activity.js';
import { toLocalInput, fromLocalInput, nextHour } from './format.js';

const props = defineProps({
	/** The notification of a fired reminder (kind "reminder"). */
	notification: { type: Object, required: true }
});

/** A time on the minute (no seconds), so the reminder fires on it. */
function onTheMinute(date) {
	date.setSeconds(0, 0);
	return date;
}

/**
 * The choices that set the reminder at once: [i18n key, the time]. Tomorrow and next week move the calendar day, not
 * a number of hours, so the local time holds across a daylight saving change.
 */
const NOW_CHOICES = [
	['cockpit.remindAgain.hour', () => onTheMinute(new Date(Date.now() + 3600000))],
	['cockpit.remindAgain.tomorrow', () => {
		const due = new Date();
		due.setDate(due.getDate() + 1);
		due.setHours(9, 0, 0, 0);
		return due;
	}],
	['cockpit.remindAgain.nextWeek', () => {
		const due = new Date();
		due.setDate(due.getDate() + 7);
		return onTheMinute(due);
	}]
];

const menuId = `skyve-cockpit-remind-${props.notification.id}`;
const expanded = ref(false);
const choosing = ref(false);
const due = ref('');
/** The form's message key, when what was entered cannot be sent (nothing, or a time in the past), or null. */
const invalid = ref(null);
const saving = ref(false);
const button = ref(null);
const menu = ref(null);
const input = ref(null);

/** The menu's items. */
function items() {
	return [...(menu.value?.querySelectorAll('[role="menuitem"]') ?? [])];
}

/** Opens the menu and focuses its first item, or its last. */
async function openMenu(last) {
	expanded.value = true;
	await nextTick();
	items().at(last ? -1 : 0)?.focus();
}

/** Closes the menu, putting focus back on the button when asked. */
function closeMenu(refocus) {
	expanded.value = false;
	if (refocus) {
		button.value.focus();
	}
}

/** A click on the button toggles the menu (Enter and Space click it too). */
function toggle() {
	if (expanded.value) {
		closeMenu(true);
	}
	else {
		openMenu(false);
	}
}

/**
 * The arrow keys on the button open the menu at its first or last item. Keys handled here and in the menu go no
 * further, so the list around does not also move between rows.
 */
function keyButton(event) {
	if ((event.key === 'ArrowDown') || (event.key === 'ArrowUp')) {
		event.preventDefault();
		event.stopPropagation();
		openMenu(event.key === 'ArrowUp');
	}
}

/**
 * Inside the menu: the arrow keys move (and wrap), Home and End go to the ends, Escape closes it. Tab closes it and
 * puts focus on the button first, so that Tab moves on from there (and a sheet's Tab trap, which knows the button and
 * not the items, keeps it inside).
 */
function keyMenu(event) {
	const all = items();
	const i = all.indexOf(document.activeElement);
	const to = { ArrowDown: i + 1, ArrowUp: i - 1, Home: 0, End: all.length - 1 }[event.key];
	if (to !== undefined) {
		event.preventDefault();
		event.stopPropagation();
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

/** Focus leaving the button and the menu (a click elsewhere, or Tab) closes the menu. */
function focusOut(event) {
	if (!event.currentTarget.contains(event.relatedTarget)) {
		closeMenu(false);
	}
}

/**
 * Sends the reminder's time (an ISO timestamp). On success the form, if open, closes and focus goes to the button.
 * On failure the message shows by the rule at state.error and focus stays where it is: on the button for a menu
 * choice (the menu put it there), in the form for a chosen time (the form stays open). The panel may have closed
 * while the call ran, taking the button with it.
 */
async function set(when) {
	saving.value = true;
	const done = await remindAgain(props.notification, when);
	saving.value = false;
	if (done) {
		choosing.value = false;
		button.value?.focus();
	}
}

/** One of the menu's immediate choices (ignored while a choice is being sent). Focus goes back to the button. */
function chooseNow(time) {
	closeMenu(true);
	if (!saving.value) {
		set(time().toISOString());
	}
}

/**
 * "Choose a time": opens the form below the row, at the next whole hour, and focuses its input (ignored while a
 * choice is being sent, with focus back on the button).
 */
async function chooseTime() {
	closeMenu(true);
	if (saving.value) {
		return;
	}
	due.value = toLocalInput(nextHour());
	invalid.value = null;
	choosing.value = true;
	await nextTick();
	input.value.focus();
}

/** The form's Save: sends the time entered, unless it is empty or in the past (then it says so and sends nothing). */
function save() {
	const when = fromLocalInput(due.value);
	if (!when) {
		invalid.value = 'cockpit.remindAgain.required';
	}
	else if (new Date(when) <= new Date()) {
		invalid.value = 'cockpit.remindAgain.past';
	}
	else {
		invalid.value = null;
		if (!saving.value) {
			set(when);
		}
	}
}

/** The form's Cancel, or Escape in it. */
function cancel() {
	choosing.value = false;
	button.value.focus();
}
</script>

<template>
	<!-- a press anywhere in here moves no focus, so a click is not lost where a click does not focus a button -->
	<div class="skyve-cockpit-remind" @focusout="focusOut" @mousedown.prevent>
		<button
			ref="button"
			type="button"
			class="skyve-cockpit-icon-button"
			aria-haspopup="menu"
			:aria-expanded="String(expanded)"
			:aria-controls="menuId"
			:aria-label="t('cockpit.remindAgain')"
			:aria-disabled="String(saving)"
			:title="t('cockpit.remindAgain')"
			@click="toggle"
			@keydown="keyButton"
		>
			<svg width="16" height="16" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M4 12a8 8 0 1 0 2.3-5.6" /><path d="M4 4v4h4" /><path d="M12 8v4l3 2" /></svg>
		</button>
		<div
			v-show="expanded"
			:id="menuId"
			ref="menu"
			class="skyve-cockpit-menu"
			role="menu"
			:aria-label="t('cockpit.remindAgain')"
			@keydown="keyMenu"
		>
			<button
				v-for="[key, time] in NOW_CHOICES"
				:key="key"
				type="button"
				class="skyve-cockpit-menu-item"
				role="menuitem"
				tabindex="-1"
				@click="chooseNow(time)"
			>
				{{ t(key) }}
			</button>
			<button type="button" class="skyve-cockpit-menu-item" role="menuitem" tabindex="-1" @click="chooseTime">
				{{ t('cockpit.remindAgain.choose') }}
			</button>
		</div>
	</div>
	<form
		v-if="choosing"
		class="skyve-cockpit-remind-form"
		novalidate
		:aria-label="t('cockpit.remindAgain')"
		@submit.prevent="save"
		@keydown.esc.stop.prevent="cancel"
	>
		<label class="skyve-cockpit-label" :for="`${menuId}-due`">{{ t('cockpit.remindAgain.when') }}</label>
		<input
			:id="`${menuId}-due`"
			ref="input"
			v-model="due"
			class="skyve-cockpit-input"
			type="datetime-local"
			required
			:aria-invalid="String(invalid !== null)"
			@input="invalid = null"
		>
		<button type="submit" class="skyve-cockpit-button skyve-cockpit-primary" :aria-disabled="String(saving)">
			{{ t('cockpit.reminders.save') }}
		</button>
		<button type="button" class="skyve-cockpit-button" @click="cancel">{{ t('cockpit.reminders.cancel') }}</button>
		<p v-if="invalid" class="skyve-cockpit-field-error" role="alert">{{ t(invalid) }}</p>
	</form>
</template>
