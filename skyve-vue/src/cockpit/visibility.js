import { nextTick, ref } from 'vue';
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

/**
 * A menu button's menu, as the panel's menus (the thread's menu, "Remind me again") share it: the menu button pattern.
 * Opened, focus goes to its first or last item. In the menu the arrow keys move (and wrap), Home and End go to the
 * ends, and Escape closes it, putting focus back on the button; keys handled there go no further, so a list around the
 * menu does not also move between its rows. Tab closes it and puts focus on the button first, so that Tab moves on
 * from there (and a sheet's Tab trap, which knows the button and not the items, keeps it inside). Focus leaving the
 * button and the menu (a click elsewhere, or Tab) closes it.
 *
 * button and menu are the template refs of the button and of the element with role "menu"; its items are the elements
 * whose role starts with "menuitem". Returns { expanded, items, open(last), close(refocus), toggle, keyMenu, focusOut }:
 * bind keyMenu to the menu's keydown and focusOut to the focusout of an element that holds both.
 */
export function useMenu(button, menu) {
	const expanded = ref(false);

	function items() {
		return [...(menu.value?.querySelectorAll('[role^="menuitem"]') ?? [])];
	}

	async function open(last) {
		expanded.value = true;
		await nextTick();
		items().at(last ? -1 : 0)?.focus();
	}

	function close(refocus) {
		expanded.value = false;
		if (refocus) {
			button.value?.focus();
		}
	}

	function toggle() {
		if (expanded.value) {
			close(true);
		}
		else {
			open(false);
		}
	}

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
			close(true);
		}
		else if (event.key === 'Tab') {
			close(true);
		}
	}

	function focusOut(event) {
		if (!event.currentTarget.contains(event.relatedTarget)) {
			close(false);
		}
	}

	return { expanded, items, open, close, toggle, keyMenu, focusOut };
}
