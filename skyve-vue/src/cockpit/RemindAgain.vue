<script setup>
/**
 * "Remind me again" on a fired reminder's notification (plan decision 54): a menu button whose menu sets the
 * reminder again in an hour, tomorrow at 9:00, at this time next week, or at a time chosen in a small form below the
 * row. Keyboard use follows the menu button pattern: Enter, Space or the arrow keys open the menu; the arrow keys,
 * Home and End move in it; Escape closes it (and the form) and puts focus back on the button.
 */
import { nextTick, ref } from 'vue';
import { t } from './state.js';
import { remindAgain } from './activity.js';
import { toLocalInput, fromLocalInput } from './format.js';

const props = defineProps({
	/** The notification of a fired reminder (kind "reminder"). */
	notification: { type: Object, required: true }
});

/** A time on the minute (no seconds), so the reminder fires on it. */
function onTheMinute(date) {
	date.setSeconds(0, 0);
	return date;
}

/** The choices that set the reminder at once: [i18n key, the time]. Days are local, so 9:00 is 9:00 where the user is. */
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
const missing = ref(false);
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

/** Inside the menu: the arrow keys move (and wrap), Home and End go to the ends, Escape closes. */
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
}

/** Focus leaving the button and the menu (a click elsewhere, or Tab) closes the menu. */
function focusOut(event) {
	if (!event.currentTarget.contains(event.relatedTarget)) {
		closeMenu(false);
	}
}

/** Sets the reminder again at the time given; focus goes back to the button once it is done. */
async function set(when) {
	saving.value = true;
	const done = await remindAgain(props.notification, when.toISOString());
	saving.value = false;
	if (done) {
		choosing.value = false;
	}
	await nextTick();
	if (done) {
		button.value.focus();
	}
}

/** One of the menu's immediate choices. */
function chooseNow(time) {
	closeMenu(true);
	set(time());
}

/** "Choose a time": opens the form below the row, an hour from now on the hour. */
async function chooseTime() {
	closeMenu(false);
	const next = new Date();
	next.setHours(next.getHours() + 1, 0, 0, 0);
	due.value = toLocalInput(next.toISOString());
	missing.value = false;
	choosing.value = true;
	await nextTick();
	input.value.focus();
}

/** The form's Save. */
function save() {
	const when = fromLocalInput(due.value);
	missing.value = !when;
	if (when && !saving.value) {
		set(new Date(when));
	}
}

/** The form's Cancel, or Escape in it. */
function cancel() {
	choosing.value = false;
	button.value.focus();
}
</script>

<template>
	<div class="skyve-cockpit-remind" @focusout="focusOut">
		<button
			ref="button"
			type="button"
			class="skyve-cockpit-icon-button"
			aria-haspopup="menu"
			:aria-expanded="String(expanded)"
			:aria-controls="menuId"
			:aria-label="t('cockpit.remindAgain')"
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
			:aria-invalid="String(missing)"
		>
		<button type="submit" class="skyve-cockpit-button skyve-cockpit-primary" :aria-disabled="String(saving)">
			{{ t('cockpit.reminders.save') }}
		</button>
		<button type="button" class="skyve-cockpit-button" @click="cancel">{{ t('cockpit.reminders.cancel') }}</button>
		<p v-if="missing" class="skyve-cockpit-field-error" role="alert">{{ t('cockpit.remindAgain.required') }}</p>
	</form>
</template>
