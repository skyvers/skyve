import { onBeforeUnmount, onMounted, ref } from 'vue';

/** Marks the elements that arrow keys move between in a tab's list, one per row. */
export const ROW = '[data-skyve-cockpit-row]';

/** How often a tab's relative times and overdue marks are brought up to date, in milliseconds. */
const MINUTE = 60000;

/**
 * Now, as a ref that is brought up to date every minute while the component that calls this (from its setup) is
 * mounted, so that relative times and overdue marks stay current.
 */
export function useNow() {
	const now = ref(Date.now());
	let ticker = null;
	onMounted(() => {
		ticker = setInterval(() => {
			now.value = Date.now();
		}, MINUTE);
	});
	onBeforeUnmount(() => clearInterval(ticker));
	return now;
}

/**
 * A list's keydown handler: arrow keys move between its rows; Home and End go to the first and the last. Not from
 * inside a form in the list (the Activity tab's chosen-time form below a row), whose inputs use those keys themselves;
 * a form around the whole panel (a host's JSF form) does not count.
 */
export function keyList(event) {
	const form = event.target.closest('form');
	if (form && event.currentTarget.contains(form)) {
		return;
	}
	const rows = [...event.currentTarget.querySelectorAll(ROW)];
	const i = rows.findIndex((row) => row.closest('li').contains(document.activeElement));
	const to = { ArrowDown: i + 1, ArrowUp: i - 1, Home: 0, End: rows.length - 1 }[event.key];
	if ((to !== undefined) && rows[to]) {
		event.preventDefault();
		rows[to].focus();
	}
}
