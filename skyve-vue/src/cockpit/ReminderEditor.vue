<script setup>
/**
 * The form that creates a reminder, or edits one: when (a date and time) and what. Emits done with true when the
 * reminder was saved, or false when the user cancelled.
 */
import { onMounted, ref } from 'vue';
import { t } from './state.js';
import { saveReminder } from './activity.js';
import { toLocalInput, fromLocalInput } from './format.js';

const props = defineProps({
	/** The reminder to edit, or null for a new one. */
	reminder: { type: Object, default: null }
});
const emit = defineEmits(['done']);

/** A new reminder is due an hour from now, on the hour. */
function nextHour() {
	const due = new Date();
	due.setHours(due.getHours() + 1, 0, 0, 0);
	return due.toISOString();
}

const due = ref(toLocalInput(props.reminder?.due ?? nextHour()));
const text = ref(props.reminder?.text ?? '');
const missing = ref(false);
const saving = ref(false);
const first = ref(null);

onMounted(() => first.value.focus());

/**
 * Saves the reminder, keeping the record an edited one is about.
 */
async function save() {
	const when = fromLocalInput(due.value);
	const what = text.value.trim();
	missing.value = !when || !what;
	if (missing.value || saving.value) {
		return;
	}
	saving.value = true;
	const reminder = { due: when, text: what, about: props.reminder?.about ?? null };
	if (props.reminder) {
		reminder.id = props.reminder.id;
	}
	const saved = await saveReminder(reminder);
	saving.value = false;
	if (saved) {
		emit('done', true);
	}
}

/**
 * Leaves the form without saving.
 */
function cancel() {
	emit('done', false);
}
</script>

<template>
	<form
		class="skyve-cockpit-editor"
		novalidate
		aria-labelledby="skyve-cockpit-editor-title"
		@submit.prevent="save"
		@keydown.esc.stop.prevent="cancel"
	>
		<h3 id="skyve-cockpit-editor-title" class="skyve-cockpit-heading">
			{{ t(reminder ? 'cockpit.reminders.edit' : 'cockpit.reminders.new') }}
		</h3>
		<label class="skyve-cockpit-label" for="skyve-cockpit-reminder-due">{{ t('cockpit.reminders.when') }}</label>
		<input
			id="skyve-cockpit-reminder-due"
			ref="first"
			v-model="due"
			class="skyve-cockpit-input"
			type="datetime-local"
			required
			:aria-invalid="String(missing && !fromLocalInput(due))"
		>
		<label class="skyve-cockpit-label" for="skyve-cockpit-reminder-text">{{ t('cockpit.reminders.text') }}</label>
		<textarea
			id="skyve-cockpit-reminder-text"
			v-model="text"
			class="skyve-cockpit-input"
			rows="2"
			required
			:aria-invalid="String(missing && !text.trim())"
		></textarea>
		<p v-if="missing" class="skyve-cockpit-field-error" role="alert">{{ t('cockpit.reminders.required') }}</p>
		<div class="skyve-cockpit-editor-actions">
			<button type="submit" class="skyve-cockpit-button skyve-cockpit-primary" :aria-disabled="String(saving)">
				{{ t('cockpit.reminders.save') }}
			</button>
			<button type="button" class="skyve-cockpit-button" @click="cancel">{{ t('cockpit.reminders.cancel') }}</button>
		</div>
	</form>
</template>
