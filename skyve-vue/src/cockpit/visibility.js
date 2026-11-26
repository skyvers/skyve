import { nextTick } from 'vue';
import { state, setOpen } from './state.js';

/** The panel's root element's id. */
export const PANEL_ID = 'skyve-cockpit';

/** The host buttons that toggle the panel and carry the badge (see attachButton in panel.js). */
export const buttons = new Set();

/** The element that had focus when the user opened the panel, to return to on close. */
let opener = null;

/**
 * Moves focus to the panel's selected tab.
 */
function focusPanel() {
	document.getElementById(PANEL_ID)?.querySelector('[role="tab"][aria-selected="true"]')?.focus();
}

/**
 * Opens the panel. With focus, as when the user opens it, focus moves into the panel and goes back on close.
 */
export function openPanel(focus) {
	if (!state.open) {
		opener = focus ? document.activeElement : null;
		setOpen(true);
	}
	if (focus) {
		nextTick(focusPanel);
	}
}

/**
 * Closes the panel. When focus was inside it, focus goes back to where the panel was opened from, or to the button.
 */
export function closePanel() {
	if (!state.open) {
		return;
	}
	const panel = document.getElementById(PANEL_ID);
	const hadFocus = panel?.contains(document.activeElement);
	setOpen(false);
	if (hadFocus) {
		const back = (opener?.isConnected && !panel.contains(opener)) ? opener : [...buttons].find((b) => b.isConnected);
		back?.focus();
	}
	opener = null;
}

/**
 * Opens the panel when it is closed and closes it when it is open.
 */
export function togglePanel(focus) {
	if (state.open) {
		closePanel();
	}
	else {
		openPanel(focus);
	}
}
