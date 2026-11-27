<script setup>
/**
 * The Messages tab's "New" form: a direct message (choose the person; the server answers the existing thread if there
 * is one) or a channel (a name of 1 to 100 characters and members from the directory; the creator owns it, plan
 * decision 47). On success the new thread is shown; on failure the form stays, with the message.
 */
import { nextTick, onMounted, ref } from 'vue';
import { t } from './state.js';
import { createThread } from './messages.js';
import PeoplePicker from './PeoplePicker.vue';

/** The longest channel name, in characters (the thread's title). */
const MAX_TITLE = 100;

const emit = defineEmits(['done']);

const kind = ref('direct');
const title = ref('');
const members = ref([]);
const invalid = ref(false);
const saving = ref(false);
const form = ref(null);

onMounted(() => nextTick(() => form.value?.querySelector('input')?.focus()));

/** Starts (or finds) the direct thread with a person. */
async function direct(user) {
	if (!saving.value) {
		saving.value = true;
		const done = await createThread({ kind: 'direct', user: user.id });
		saving.value = false;
		if (done) {
			emit('done');
		}
	}
}

/** Adds a person to the new channel's members. */
function add(user) {
	members.value = [...members.value, user];
}

/** Takes a person off the new channel's members. */
function remove(user) {
	members.value = members.value.filter((member) => member.id !== user.id);
}

/** Makes the channel, when it has a name (Enter in a direct message's search box submits nothing). */
async function channel() {
	if (kind.value !== 'channel') {
		return;
	}
	const name = title.value.trim();
	invalid.value = !name;
	if (invalid.value || saving.value) {
		return;
	}
	saving.value = true;
	const done = await createThread({ kind: 'channel', title: name, members: members.value.map((member) => member.id) });
	saving.value = false;
	if (done) {
		emit('done');
	}
}

/** Escape cancels the form, and goes no further (a sheet would close on it). */
function keyForm(event) {
	if (event.key === 'Escape') {
		event.preventDefault();
		event.stopPropagation();
		emit('done');
	}
}
</script>

<template>
	<form ref="form" class="skyve-cockpit-editor" novalidate @submit.prevent="channel" @keydown="keyForm">
		<fieldset class="skyve-cockpit-choice">
			<legend class="skyve-cockpit-sr">{{ t('cockpit.messages.new') }}</legend>
			<label><input v-model="kind" type="radio" value="direct" /> {{ t('cockpit.messages.new.direct') }}</label>
			<label><input v-model="kind" type="radio" value="channel" /> {{ t('cockpit.messages.new.channel') }}</label>
		</fieldset>
		<PeoplePicker v-if="kind === 'direct'" :label="t('cockpit.messages.new.person')" @pick="direct" />
		<template v-else>
			<label class="skyve-cockpit-label" for="skyve-cockpit-channel-name">{{ t('cockpit.messages.new.name') }}</label>
			<input
				id="skyve-cockpit-channel-name"
				v-model="title"
				class="skyve-cockpit-input"
				:maxlength="MAX_TITLE"
				:aria-invalid="String(invalid)"
				:aria-describedby="invalid ? 'skyve-cockpit-channel-name-error' : null"
			/>
			<p v-if="invalid" id="skyve-cockpit-channel-name-error" class="skyve-cockpit-field-error" role="alert">{{ t('cockpit.messages.new.nameRequired') }}</p>
			<PeoplePicker :label="t('cockpit.messages.new.members')" :exclude="members.map((member) => member.id)" @pick="add" />
			<ul v-if="members.length" class="skyve-cockpit-chips">
				<li v-for="member in members" :key="member.id" class="skyve-cockpit-chip">
					{{ member.name }}
					<button
						type="button"
						class="skyve-cockpit-icon-button"
						:aria-label="t('cockpit.messages.people.remove', member.name)"
						:title="t('cockpit.messages.people.remove', member.name)"
						@click="remove(member)"
					>
						<svg width="14" height="14" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" aria-hidden="true"><path d="M6 6l12 12M18 6L6 18" /></svg>
					</button>
				</li>
			</ul>
		</template>
		<div class="skyve-cockpit-editor-actions">
			<button v-if="kind === 'channel'" type="submit" class="skyve-cockpit-button skyve-cockpit-primary" :aria-disabled="String(saving)">
				{{ t('cockpit.messages.new.create') }}
			</button>
			<button type="button" class="skyve-cockpit-button" @click="emit('done')">{{ t('cockpit.messages.cancel') }}</button>
		</div>
	</form>
</template>
