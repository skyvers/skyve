import { watchEffect } from 'vue';
import { state, t, restoreOpen } from './state.js';
import { refreshCounts } from './counts.js';
import { placePanel } from './load.js';
import { buttons, togglePanel } from './visibility.js';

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
 * Mounts the panel into the element the host placed for it: the panel itself is loaded the first time it is open (see
 * load.js). On the first mount it also restores the open state from the last page (see restoreOpen) and starts
 * listening for the shortcut and for the window's width. A second mount moves the panel to the element given, or mounts
 * it again there if it has loaded, with the strings given (loading them, when the panel is open, if their URL has
 * changed), and fetches the counts (the entry's mount makes the first mount's fetch).
 * @param {HTMLElement} element where the panel goes.
 * @param {{strings: Object<string, string>, stringsUrl: string, user: {id: string, name: string}, renderer: string}} options
 *        strings holds the i18n texts (key to text, keys in strings.js) that are needed before the panel has loaded or
 *        without it, and stringsUrl is where all of them are, relative to the context root. user is the user signed in
 *        (the Messages tab keys drafts by its id). renderer ("sc" or "pf") is accepted for the contract but not used
 *        until C4.
 */
export function mountPanel(element, { strings = {}, stringsUrl, user = null } = {}) {
	if (!element) {
		console.error('SKYVE.cockpit.mount: no element to mount into');
		return;
	}
	state.user = user;
	if (state.mounted) {
		refreshCounts();
	}
	else {
		window.addEventListener('keydown', onShortcut, true);
		window.addEventListener('resize', () => {
			state.windowWidth = window.innerWidth;
		});
		state.windowWidth = window.innerWidth;
		restoreOpen();
	}
	state.mounted = true;
	placePanel(element, strings, stringsUrl);
}

/**
 * The host buttons' look: the total that needs the user's attention (unread activity and messages, and inbox items
 * waiting) for the badge, the label that says it, and whether the panel is open.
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
 * Brings a host button up to date: its badge shows the total, its label and its tooltip (title) say it, and it shows as
 * pressed while the panel is open.
 */
function updateButton(button, { badge, hidden, label, pressed }) {
	const element = badgeOf(button);
	element.textContent = badge;
	element.hidden = hidden;
	button.setAttribute('aria-label', label);
	button.setAttribute('title', label);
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
 * position: relative. The cockpit sets the button's aria-label and title (with the total that needs the user's
 * attention), aria-pressed (while the panel is open) and aria-keyshortcuts; the pressed look is the host's
 * ([aria-pressed="true"]). Attaching it again does nothing.
 */
export function attachButton(button) {
	if (!button || buttons.has(button)) {
		return;
	}
	button.setAttribute('aria-keyshortcuts', 'Control+.');
	// one function for every button, so attaching a button again does not add a second listener
	button.addEventListener('click', togglePanel);
	buttons.add(button);
	updateButton(button, buttonState());
}
