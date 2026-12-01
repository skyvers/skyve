import { nextTick } from 'vue';
import { state, setOpen, userErrorShown, wide } from './state.js';
import { loadPanel } from './load.js';

/** The panel's root element's id. */
export const PANEL_ID = 'skyve-cockpit';

/**
 * The host buttons that toggle the panel and carry the badge (see attachButton in panel.js). Held here rather than in
 * panel.js so that closePanel can return focus to one without the two importing each other.
 */
export const buttons = new Set();

/** The elements Tab reaches in a sheet (not a menu's items, which are reached with the arrow keys). */
const FOCUSABLE = ':is(a[href], button:not([disabled]), input:not([disabled]), textarea:not([disabled]), [tabindex]):not([tabindex="-1"])';

/** The element that had focus when the user opened the panel, to return to on close. */
let opener = null;

/**
 * Moves focus to the panel's selected tab.
 */
export function focusPanel() {
	document.getElementById(PANEL_ID)?.querySelector('[role="tab"][aria-selected="true"]')?.focus();
}

/**
 * Whether focus goes into the panel now that it has loaded: focus is in its place already, or it is owed to the user who
 * opened it, who has not moved it since (the element that had it may have left the page, and focus with it).
 */
export function focusFollows() {
	const focused = document.activeElement;
	return Boolean(document.getElementById(PANEL_ID)?.contains(focused)) ||
			(state.focusOwed && (opener?.isConnected ? (focused === opener) : (focused === document.body)));
}

/**
 * Opens the panel, and loads it when it has not loaded. When focus is true (the user opened it from the button or the
 * shortcut), focus moves into the panel (once it has loaded, see focusFollows) and the element that had it is
 * remembered for closePanel. A sheet takes focus whatever opened it (see Cockpit.vue, and shell.js while it loads).
 */
export function openPanel(focus) {
	if (!state.open) {
		opener = focus ? document.activeElement : null;
		state.focusOwed = focus && !state.loaded;
		// a background fetch's message is stale by now (the next fetch reports anything still wrong); a user action's
		// stays (the rule at state.error)
		if (!userErrorShown()) {
			state.error = null;
		}
		// what is opened is fetched at once, not with the page's first fetch
		state.firstFetchDue = false;
		setOpen(true);
	}
	loadPanel();
	if (focus) {
		nextTick(focusPanel);
	}
}

/**
 * Closes the panel and remembers it. When focus was inside it, focus goes back to where the panel was opened from, or
 * to the button.
 */
export function closePanel() {
	const panel = document.getElementById(PANEL_ID);
	const hadFocus = panel?.contains(document.activeElement);
	// set even when already closed: a close() before mount() must win over the open state stored by the last page
	setOpen(false);
	if (hadFocus) {
		const back = (opener?.isConnected && !panel.contains(opener)) ? opener : [...buttons].find((b) => b.isConnected);
		back?.focus();
	}
	opener = null;
	state.focusOwed = false;
}

/**
 * Opens the panel when it is closed (as the user does, so focus moves into it) and closes it when it is open.
 * Used directly as the host buttons' click listener; it ignores the event.
 */
export function togglePanel() {
	if (state.open) {
		closePanel();
	}
	else {
		openPanel(true);
	}
}

/**
 * A sheet's keydown handler: keeps Tab inside the sheet, and closes the sheet on Escape.
 */
export function keySheet(event) {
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
