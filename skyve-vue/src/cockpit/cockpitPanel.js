/**
 * The cockpit's lazy part: the panel itself, its tabs and everything that only they use. load.js imports it the first
 * time the panel is opened, and nothing else does. It and what it imports must import no CSS (see the CSS rule in
 * vite.config.js): the panel's styles are in cockpit.css, which the page links.
 */
import { createApp } from 'vue';
import Cockpit from './Cockpit.vue';
import { state } from './state.js';
import { focusFollows, focusPanel } from './visibility.js';
import { refreshActivity } from './activity.js';
import { refreshMessages } from './messages.js';
import { refreshInbox } from './inbox.js';

/**
 * Mounts the panel into the element the host placed for it, and answers its Vue app.
 */
export function mountApp(element) {
	const app = createApp(Cockpit);
	app.mount(element);
	return app;
}

/**
 * Mounts the panel as it has loaded, in place of its loading text, and answers its Vue app. Focus follows into it when
 * it should (see focusFollows).
 */
export function showPanel(element) {
	// before the mount, which replaces the loading text and any focus in it
	const focus = focusFollows();
	const app = mountApp(element);
	if (focus) {
		focusPanel();
	}
	return app;
}

/** What each tab with something to fetch again shows, given the thread a push item is about (if any). */
const REFRESHES = {
	activity: refreshActivity,
	messages: refreshMessages,
	inbox: refreshInbox
};

/**
 * Fetches what the tab on screen shows again, when a push item says it changed (its what is the tab), or with no item
 * (the push stream opened).
 */
export function refreshShown(item) {
	if (!item || (item.what === state.tab)) {
		REFRESHES[state.tab]?.(item?.thread);
	}
}
