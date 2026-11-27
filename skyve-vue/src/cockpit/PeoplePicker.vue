<script setup>
/**
 * Chooses a person from the user directory (GET /cockpit/users, plan decision 48): a search box, from the first
 * character typed, and the people found as buttons. People the context rules out (canMention false) are shown greyed
 * out with the reason and cannot be chosen. The latest search wins, so a slow earlier answer never replaces it.
 */
import { ref, useId } from 'vue';
import { t } from './state.js';
import { directory } from './messages.js';

const props = defineProps({
	/** The label of the search box. */
	label: { type: String, required: true },
	/** The context the directory judges people against: {thread} or {about}, or null for none. */
	context: { type: Object, default: null },
	/** The ids of people not to offer (those chosen already, or members already). */
	exclude: { type: Array, default: () => [] }
});
const emit = defineEmits(['pick']);

const id = `skyve-cockpit-people-${useId()}`;
const text = ref('');
/** The people found for the text, or null before a search has answered. */
const found = ref(null);
const search = directory();

/** Searches the directory for the text typed (nothing for an empty box). */
async function find() {
	const typed = text.value.trim();
	if (!typed) {
		found.value = null;
		return;
	}
	const answer = await search(typed, props.context);
	if ((answer !== null) && (typed === text.value.trim())) {
		found.value = answer;
	}
}

/** The people found that may be offered. */
function offered() {
	return (found.value ?? []).filter((user) => !props.exclude.includes(user.id));
}

/** Why a person cannot be chosen, as text. */
function reasonOf(user) {
	return (user.reason === 'not_member') ? t('cockpit.messages.reason.notMember') : t('cockpit.messages.reason.cannotRead');
}

/** Chooses a person (not one the context rules out), and empties the search box. */
function pick(user) {
	if (user.canMention === false) {
		return;
	}
	emit('pick', user);
	text.value = '';
	found.value = null;
	document.getElementById(id)?.focus();
}
</script>

<template>
	<div class="skyve-cockpit-people">
		<label class="skyve-cockpit-label" :for="id">{{ label }}</label>
		<input :id="id" v-model="text" class="skyve-cockpit-input" type="search" autocomplete="off" @input="find" />
		<p v-if="found && !offered().length" class="skyve-cockpit-people-none">{{ t('cockpit.messages.people.none') }}</p>
		<ul v-else-if="found" class="skyve-cockpit-people-found">
			<li v-for="user in offered()" :key="user.id">
				<button
					type="button"
					class="skyve-cockpit-menu-item"
					:aria-disabled="String(user.canMention === false)"
					@click="pick(user)"
				>
					{{ user.name }}<span v-if="user.canMention === false" class="skyve-cockpit-reason">{{ reasonOf(user) }}</span>
				</button>
			</li>
		</ul>
	</div>
</template>
