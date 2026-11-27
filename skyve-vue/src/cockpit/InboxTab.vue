<script setup>
/**
 * The Inbox tab: what waits for the user to act on, one group for each provider that has items for them (or that could
 * not count them), in the server's order, fetched afresh each time the tab opens. A group has its heading and count,
 * its items (title, subtitle and due time, overdue ones marked) with "Show more", or says that it could not be loaded
 * with "Try again". An item with a link opens its record or list in the page; one without is plain text. Item text is
 * the provider's plain text, shown as text, never as markup.
 */
import { computed, nextTick, onBeforeUnmount, onMounted, ref } from 'vue';
import { t } from './state.js';
import { inbox, refreshInbox, retryItems, loadMoreItems, linkOf, openItem, shown, MAX_OFFSET } from './inbox.js';
import { browserClick } from './activity.js';
import { dateTime } from './format.js';

/** Marks the elements that arrow keys move between in a list, one per row. */
const ROW = '[data-skyve-cockpit-row]';
/** How often overdue marks are brought up to date, in milliseconds. */
const MINUTE = 60000;

/** Now, updated every minute, so that an item becomes overdue while the tab is shown. */
const now = ref(Date.now());
/** The interval that updates now while the tab is shown. */
let ticker = null;

onMounted(() => {
	refreshInbox();
	ticker = setInterval(() => {
		now.value = Date.now();
	}, MINUTE);
});
onBeforeUnmount(() => clearInterval(ticker));

/** The groups shown: those with items waiting, or that could not be counted. */
const groups = computed(() => inbox.groups.filter(shown));

/**
 * Whether an item's due time has passed, by the browser's clock.
 */
function overdue(item) {
	return Boolean(item.due) && (new Date(item.due) < now.value);
}

/**
 * An item's due time, as a line under its text.
 */
function when(item) {
	return t(overdue(item) ? 'cockpit.inbox.overdue' : 'cockpit.inbox.due', dateTime(item.due));
}

/**
 * Whether a group's pages have gone as far as the server pages to and it has more than it holds: the rest are in the
 * list itself.
 */
function truncated(group) {
	return !group.more && (group.next > MAX_OFFSET) && (group.count > group.items.length);
}

/**
 * A row's element's attributes: a link to the router URL, or, for an item with no link it may follow, plain text that
 * the arrow keys can still reach.
 */
function rowAttributes(item) {
	const link = linkOf(item);
	return link ? { href: link.url } : { tabindex: '-1' };
}

/**
 * Opens an item's link in the page, unless the click is the browser's (a new tab or window).
 */
function open(event, item) {
	if (linkOf(item) && !browserClick(event)) {
		event.preventDefault();
		openItem(item);
	}
}

/**
 * Puts focus back in a group after an action whose button may have gone with what it replaced: on its row numbered
 * row when there is one, otherwise on its "Try again" when it could not be loaded, otherwise on its heading; on the
 * Inbox tab when the group itself has gone (it has nothing waiting any more).
 */
async function refocus(section, row) {
	await nextTick();
	if (!section.isConnected) {
		document.getElementById('skyve-cockpit-tab-inbox')?.focus();
		return;
	}
	const target = section.querySelectorAll(ROW)[row] ?? section.querySelector('.skyve-cockpit-inbox-failed button') ?? section.querySelector('h3 [tabindex]');
	target?.focus();
}

/**
 * "Try again": the groups again when the server could not count this one, otherwise this group's items again. Focus
 * then goes to the group's first row (or stays on "Try again" if it failed again).
 */
async function retry(event, group) {
	const section = event.currentTarget.closest('section');
	await (group.failed ? refreshInbox() : retryItems(group));
	await refocus(section, 0);
}

/**
 * Fetches the next page of a group, then moves focus to the first new row (or to "Try again" if the page failed).
 */
async function showMore(event, group) {
	const section = event.currentTarget.closest('section');
	const held = group.items.length;
	await loadMoreItems(group);
	await refocus(section, held);
}

/**
 * Arrow keys move between a list's rows; Home and End go to the first and the last.
 */
function keyList(event) {
	const rows = [...event.currentTarget.querySelectorAll(ROW)];
	const i = rows.indexOf(document.activeElement);
	const to = { ArrowDown: i + 1, ArrowUp: i - 1, Home: 0, End: rows.length - 1 }[event.key];
	if ((to !== undefined) && rows[to]) {
		event.preventDefault();
		rows[to].focus();
	}
}
</script>

<template>
	<div class="skyve-cockpit-inbox">
		<output v-if="inbox.loading" class="skyve-cockpit-empty">{{ t('cockpit.loading') }}</output>
		<p v-else-if="inbox.loaded && !groups.length" class="skyve-cockpit-empty">{{ t('cockpit.inbox.none') }}</p>
		<section
			v-for="(group, g) in groups"
			:key="group.provider"
			class="skyve-cockpit-section skyve-cockpit-inbox-group"
			:aria-labelledby="`skyve-cockpit-inbox-${g}`"
		>
			<h3 class="skyve-cockpit-heading skyve-cockpit-inbox-heading">
				<span :id="`skyve-cockpit-inbox-${g}`" tabindex="-1">{{ group.title }}</span>
				<span v-if="!group.failed" class="skyve-cockpit-inbox-count">
					<span aria-hidden="true">{{ group.count }}</span>
					<span class="skyve-cockpit-sr">{{ t('cockpit.inbox.count', group.count) }}</span>
				</span>
			</h3>
			<div v-if="group.failed || group.itemsFailed" class="skyve-cockpit-inbox-failed">
				<span>{{ t('cockpit.inbox.failed') }}</span>
				<button type="button" class="skyve-cockpit-text-button" @click="retry($event, group)">{{ t('cockpit.inbox.retry') }}</button>
			</div>
			<template v-else>
				<output v-if="!group.loaded" class="skyve-cockpit-empty">{{ t('cockpit.loading') }}</output>
				<ul v-else class="skyve-cockpit-list" :aria-label="t('cockpit.inbox.group', group.title)" @keydown="keyList">
					<li
						v-for="item in group.items"
						:key="item.id"
						class="skyve-cockpit-row skyve-cockpit-inbox-item"
						:class="{ 'skyve-cockpit-overdue': overdue(item) }"
					>
						<component
							:is="linkOf(item) ? 'a' : 'span'"
							v-bind="rowAttributes(item)"
							class="skyve-cockpit-row-main"
							data-skyve-cockpit-row
							@click="open($event, item)"
						>
							<span class="skyve-cockpit-row-text">
								<span class="skyve-cockpit-row-title">{{ item.title }}</span>
								<span v-if="item.subtitle" class="skyve-cockpit-row-detail">{{ item.subtitle }}</span>
								<time v-if="item.due" class="skyve-cockpit-row-detail skyve-cockpit-inbox-due" :datetime="item.due">{{ when(item) }}</time>
							</span>
						</component>
					</li>
				</ul>
				<p v-if="truncated(group)" class="skyve-cockpit-inbox-note">{{ t('cockpit.inbox.truncated', group.items.length, group.count) }}</p>
				<button
					v-if="group.more"
					type="button"
					class="skyve-cockpit-button skyve-cockpit-more"
					:aria-disabled="String(group.loadingMore)"
					@click="showMore($event, group)"
				>
					{{ t('cockpit.inbox.more') }}
				</button>
			</template>
		</section>
	</div>
</template>
