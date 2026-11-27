<script setup>
/**
 * The composer of the thread shown (plan decision 50): Enter sends and Shift+Enter is a new line; "@" opens the mention
 * list (the user directory, judged against the thread or the record; not in a direct thread, where a mention adds no
 * one), chosen with the arrow keys and Enter or Tab, closed by Escape, which goes no further; "@this" puts the open
 * record's bizKey in the text and links the message to the record, or on an unsaved record warns and inserts nothing.
 * Near the 8,000-character limit it shows how many are left. The draft is kept per thread in sessionStorage, cleared
 * when the post succeeds and kept when it fails; the button is disabled while a post is in flight, and focus comes
 * back here after a send.
 */
import { computed, nextTick, ref, useId, watch } from 'vue';
import { state, t } from './state.js';
import { messages, post, directory, draftKey, loadDraft, saveDraft, MAX_TEXT, COUNT_FROM } from './messages.js';

/** The "@" being typed before the caret: at the start or after a space, then up to 30 characters with no space. */
const MENTION = /(?:^|\s)@([^\s@]{0,30})$/;

const id = `skyve-cockpit-composer-${useId()}`;
const box = ref(null);
const text = ref('');
const sending = ref(false);
/** The people chosen from the mention list: {id, name}; sent while "@name" is still in the text. */
let chosen = [];
/** The record @this linked, with the text it put in: {link, text}, or null; sent while that text is still there. */
let linked = null;
/** The mention list: {start, query, options, active}, where start is the "@"'s index; or null when it is closed. */
const mention = ref(null);
/** A warning for the composer (@this on an unsaved record), or null. */
const warning = ref(null);
const search = directory();

/** The draft's key for the thread shown. */
const key = computed(() => draftKey(state.thread));

watch(key, (now) => {
	text.value = loadDraft(now);
	chosen = [];
	linked = null;
	mention.value = null;
}, { immediate: true });

/** What the directory judges mentions against: the thread, or the record for a discussion not started. */
function context() {
	return state.thread.id ? { thread: state.thread.id } : { about: state.thread.about };
}

/** Whether mentions are offered: not in a direct thread. */
function mentionsOffered() {
	return messages.open.thread?.kind !== 'direct';
}

/** The record @this can link to: the open view's, or the record of a discussion not started; null for none. */
function thisRecord() {
	return state.thread.about ?? state.context ?? null;
}

const length = computed(() => text.value.length);

/** Whether the text can be sent: something in it, within the limit, and no post in flight. */
const sendable = computed(() => (text.value.trim() !== '') && (length.value <= MAX_TEXT) && !sending.value);

/**
 * Keeps the draft and opens, updates or closes the mention list for the "@" being typed before the caret (MENTION).
 */
function typed() {
	saveDraft(key.value, text.value);
	warning.value = null;
	const caret = box.value.selectionStart;
	const before = text.value.substring(0, caret);
	const match = MENTION.exec(before);
	if (!match || !mentionsOffered()) {
		mention.value = null;
		return;
	}
	const query = match[1];
	const start = caret - query.length - 1;
	const record = thisRecord();
	const thisOption = (record && 'this'.startsWith(query.toLowerCase())) ? [{ id: '@this', name: t('cockpit.messages.thisMention', record.bizKey ?? t('cockpit.record')) }] : [];
	mention.value = { start, query, options: thisOption, active: 0 };
	if (query) {
		find(start, query, thisOption);
	}
}

/** Fills the mention list with the people the directory finds, unless the list has moved on since. */
async function find(start, query, thisOption) {
	const found = await search(query, context());
	if (found && (mention.value?.start === start) && (mention.value.query === query)) {
		mention.value = { start, query, options: [...thisOption, ...found], active: 0 };
	}
}

/** Replaces the "@query" being typed with text, and puts the caret after it. */
function replaceQuery(replacement) {
	const { start, query } = mention.value;
	const end = start + 1 + query.length;
	text.value = `${text.value.substring(0, start)}${replacement}${text.value.substring(end)}`;
	mention.value = null;
	saveDraft(key.value, text.value);
	const caret = start + replacement.length;
	nextTick(() => {
		box.value?.focus();
		box.value?.setSelectionRange(caret, caret);
	});
}

/** An option's text: the person's name, and why they cannot be mentioned when they cannot (option text is text only). */
function optionText(option) {
	if (option.canMention !== false) {
		return option.name;
	}
	const reason = t((option.reason === 'not_member') ? 'cockpit.messages.reason.notMember' : 'cockpit.messages.reason.cannotRead');
	return `${option.name} ${t('cockpit.separator')} ${reason}`;
}

/** Chooses an option of the mention list: a person (not one ruled out), or @this. */
function choose(option) {
	if (option.id === '@this') {
		const record = thisRecord();
		if (!record?.bizId) {
			warning.value = t('cockpit.messages.thisUnsaved');
			mention.value = null;
			return;
		}
		const inserted = record.bizKey ?? t('cockpit.record');
		linked = { link: { module: record.module, document: record.document, bizId: record.bizId }, text: inserted };
		replaceQuery(`${inserted} `);
	}
	else if (option.canMention !== false) {
		chosen = [...chosen.filter((person) => person.id !== option.id), { id: option.id, name: option.name }];
		replaceQuery(`@${option.name} `);
	}
}

/**
 * The composer's keys: in the mention list, the arrow keys move, Enter and Tab choose, and Escape closes it and goes
 * no further; otherwise Enter (not while composing characters) sends, and Shift+Enter makes a new line.
 */
function keyBox(event) {
	const list = mention.value;
	if (list?.options.length) {
		const moves = { ArrowDown: 1, ArrowUp: -1 };
		if (moves[event.key]) {
			event.preventDefault();
			list.active = (list.active + moves[event.key] + list.options.length) % list.options.length;
			return;
		}
		if ((event.key === 'Enter') || (event.key === 'Tab')) {
			event.preventDefault();
			choose(list.options[list.active]);
			return;
		}
	}
	if (list && (event.key === 'Escape')) {
		event.preventDefault();
		event.stopPropagation();
		mention.value = null;
		return;
	}
	if ((event.key === 'Enter') && !event.shiftKey && !event.isComposing) {
		event.preventDefault();
		send();
	}
}

/** Sends the text, with the mentions and the record link still in it. */
async function send() {
	if (!sendable.value) {
		return;
	}
	const sent = text.value;
	const mentions = [...new Set(chosen.filter((person) => sent.includes(`@${person.name}`)).map((person) => person.id))];
	const link = (linked && sent.includes(linked.text)) ? linked.link : null;
	sending.value = true;
	const posted = await post(sent, mentions, link);
	sending.value = false;
	if (posted) {
		saveDraft(key.value, '');
		text.value = '';
		chosen = [];
		linked = null;
	}
	box.value?.focus();
}

defineExpose({ focus: () => box.value?.focus() });
</script>

<template>
	<form class="skyve-cockpit-composer" novalidate @submit.prevent="send">
		<label class="skyve-cockpit-sr" :for="id">{{ t('cockpit.messages.composer') }}</label>
		<!-- a datalist (a listbox) shown by the stylesheet; the text box has no list attribute, so no browser popup opens -->
		<datalist
			v-if="mention?.options.length"
			:id="`${id}-mentions`"
			class="skyve-cockpit-menu skyve-cockpit-mentions"
			:aria-label="t('cockpit.messages.mentions')"
		>
			<option
				v-for="(option, i) in mention.options"
				:id="`${id}-mention-${i}`"
				:key="option.id"
				class="skyve-cockpit-menu-item"
				:class="{ 'skyve-cockpit-active': i === mention.active }"
				:aria-selected="String(i === mention.active)"
				:aria-disabled="String(option.canMention === false)"
				@mousedown.prevent="choose(option)"
			>
				{{ optionText(option) }}
			</option>
		</datalist>
		<p v-if="warning" class="skyve-cockpit-field-error" role="alert">{{ warning }}</p>
		<div class="skyve-cockpit-composer-row">
			<textarea
				:id="id"
				ref="box"
				v-model="text"
				class="skyve-cockpit-input"
				rows="2"
				aria-autocomplete="list"
				:aria-controls="mention?.options.length ? `${id}-mentions` : null"
				:aria-activedescendant="mention?.options.length ? `${id}-mention-${mention.active}` : null"
				@input="typed"
				@keydown="keyBox"
				@blur="mention = null"
			></textarea>
			<button
				type="submit"
				class="skyve-cockpit-icon-button skyve-cockpit-send"
				:disabled="!sendable"
				:aria-label="t('cockpit.messages.send')"
				:title="t('cockpit.messages.send')"
			>
				<svg width="18" height="18" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M4 12l16-8-6 16-2-7z" /><path d="M12 13l8-9" /></svg>
			</button>
		</div>
		<output v-if="length >= COUNT_FROM" class="skyve-cockpit-left" :class="{ 'skyve-cockpit-over': length > MAX_TEXT }">
			{{ (length > MAX_TEXT) ? t('cockpit.messages.over', length - MAX_TEXT) : t('cockpit.messages.left', MAX_TEXT - length) }}
		</output>
	</form>
</template>
