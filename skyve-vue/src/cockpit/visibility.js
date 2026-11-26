import { nextTick } from 'vue';
import { state, setOpen, userErrorShown } from './state.js';

/** The panel's root element's id. */
export const PANEL_ID = 'skyve-cockpit';

/**
 * The host buttons that toggle the panel and carry the badge (see attachButton in panel.js). Held here rather than in
 * panel.js so that closePanel can return focus to one without panel.js and the components importing each other.
 */
export const buttons = new Set();

/** The element that had focus when the user opened the panel, to return to on close. */
let opener = null;

/**
 * Moves focus to the panel's selected tab.
 */
export function focusPanel() {
	document.getElementById(PANEL_ID)?.querySelector('[role="tab"][aria-selected="true"]')?.focus();
}

/**
 * Opens the panel. When focus is true (the user opened it from the button or the shortcut), focus moves into the panel
 * and the element that had it is remembered for closePanel. A sheet takes focus whatever opened it (see Cockpit.vue).
 */
export function openPanel(focus) {
	if (!state.open) {
		opener = focus ? document.activeElement : null;
		// a background fetch's message is stale by now (the next fetch reports anything still wrong); a user action's
		// stays (the rule at state.error)
		if (!userErrorShown()) {
			state.error = null;
		}
		setOpen(true);
	}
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
