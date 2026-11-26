import { createApp, watchEffect } from 'vue';
import Cockpit from './Cockpit.vue';
import { state, t, restoreOpen } from './state.js';
import { refreshCounts } from './activity.js';
import { buttons, togglePanel } from './visibility.js';

/** The mounted Vue app, or null before mount(). */
let app = null;

/**
 * Whether a key press is the cockpit's shortcut, Control and full stop (Control on macOS too, not Command).
 */
function isShortcut(event) {
	return event.ctrlKey && !event.metaKey && !event.altKey && !event.shiftKey &&
			((event.key === '.') || (event.code === 'Period'));
}

/**
 * Toggles the panel on the shortcut. Listens in the capture phase, so that SmartClient's and PrimeFaces' own key
 * handling cannot stop it first.
 */
function onShortcut(event) {
	if (isShortcut(event) && !event.repeat && !event.isComposing) {
		event.preventDefault();
		togglePanel();
	}
}

/**
 * Toggles the panel on a click of a host button. One function for every button, so that attaching a button again
 * (after it was forgotten for leaving the document) does not add a second listener.
 */
function onButtonClick() {
	togglePanel();
}

/**
 * Mounts the panel into the element the host placed for it, and fetches the counts. On the first mount it also
 * restores the open state from the last page (see restoreOpen) and starts listening for the shortcut and for the
 * window's width. A second mount unmounts the panel and mounts it again, into the element given, with the new strings.
 * @param {HTMLElement} element where the panel goes.
 * @param {{strings: Object<string, string>, user: {id: string, name: string}, renderer: string}} options
 *        strings is the i18n key to text map (keys in strings.js). user and renderer ("sc" or "pf") are accepted for
 *        the contract but not used until C2 and C4.
 */
export function mountPanel(element, { strings = {} } = {}) {
	if (!element) {
		console.error('SKYVE.cockpit.mount: no element to mount into');
		return;
	}
	state.strings = strings;
	if (app) {
		app.unmount();
	}
	else {
		window.addEventListener('keydown', onShortcut, true);
		window.addEventListener('resize', () => {
			state.windowWidth = window.innerWidth;
		});
		state.windowWidth = window.innerWidth;
		restoreOpen();
	}
	app = createApp(Cockpit);
	app.mount(element);
	state.mounted = true;
	refreshCounts();
}

/**
 * The host buttons' look: the unread total for the badge, the label that says it, and whether the panel is open.
 * Reads all of its state up front, so that an effect using it follows the state even while no button is attached.
 */
function buttonState() {
	const total = state.counts.activity + state.counts.messages + state.counts.inbox;
	return {
		// a number format rather than text, so not from strings (the label carries the exact total)
		badge: (total > 99) ? '99+' : String(total),
		hidden: (total === 0),
		label: total ? t('cockpit.button.unread', total) : t('cockpit.button'),
		pressed: String(state.mounted && state.open)
	};
}

/**
 * The badge inside a host button, made again if the host has replaced the button's content.
 */
function badgeOf(button) {
	let badge = button.querySelector(':scope > .skyve-cockpit-badge');
	if (!badge) {
		badge = document.createElement('span');
		badge.className = 'skyve-cockpit-badge';
		badge.setAttribute('aria-hidden', 'true');
		button.append(badge);
	}
	return badge;
}

/**
 * Brings a host button up to date: its badge shows the unread total, its label says it, and it shows as pressed
 * while the panel is open.
 */
function updateButton(button, { badge, hidden, label, pressed }) {
	const element = badgeOf(button);
	element.textContent = badge;
	element.hidden = hidden;
	button.setAttribute('aria-label', label);
	button.setAttribute('aria-pressed', pressed);
}

watchEffect(() => {
	const look = buttonState();
	for (const button of buttons) {
		if (button.isConnected) {
			updateButton(button, look);
		}
		else {
			// the host redrew its header: forget the old button (it attaches the new one)
			buttons.delete(button);
		}
	}
});

/**
 * Makes a host button the cockpit's: a click toggles the panel, and the cockpit keeps the badge inside it current.
 * The button must already be in the document (one that leaves it is forgotten) and must take child elements: the
 * cockpit appends a span.skyve-cockpit-badge, positioned on its top right corner, so the host gives the button
 * position: relative. The cockpit sets the button's aria-label (with the unread total), aria-pressed (while the panel
 * is open) and aria-keyshortcuts; the pressed look is the host's ([aria-pressed="true"]). Attaching it again does
 * nothing.
 */
export function attachButton(button) {
	if (!button || buttons.has(button)) {
		return;
	}
	button.setAttribute('aria-keyshortcuts', 'Control+.');
	button.addEventListener('click', onButtonClick);
	buttons.add(button);
	updateButton(button, buttonState());
}
