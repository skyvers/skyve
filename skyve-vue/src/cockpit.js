/**
 * The cockpit's entry module: the panel and window.SKYVE.cockpit.
 *
 * Pages load this as a module, so it runs after their inline scripts. Calls they make before then go to the stub that
 * skyve-web's common/util.js defines, which queues them as [methodName, argumentsArray] in SKYVE.cockpit.queue; this
 * module replaces the stub with the real API and replays the queue in order. It works with no stub too.
 */
import './cockpit/cockpit.css';
import { state } from './cockpit/state.js';
import { setContextRoot } from './cockpit/server.js';
import { mountPanel, attachButton } from './cockpit/panel.js';
import { openPanel, closePanel } from './cockpit/visibility.js';
import { refreshCounts, refreshActivity } from './cockpit/activity.js';

// This module is served at <context root>/skyve/vue/cockpit.js, so the context root is its path up to skyve/vue/.
// (Not new URL('../../', import.meta.url): Vite would take that for an asset to bundle.) The dev page serves it
// from /src/, which has no skyve/vue/, so the root is then /.
const entryPath = new URL(import.meta.url).pathname;
const skyveVue = entryPath.lastIndexOf('/skyve/vue/');
setContextRoot((skyveVue < 0) ? '/' : entryPath.substring(0, skyveVue + 1));

/**
 * Whether the Activity tab is on screen, so that a change to it is shown at once.
 */
function activityShown() {
	return state.mounted && state.open && (state.tab === 'activity');
}

/** window.SKYVE.cockpit */
const cockpit = {
	/**
	 * Mounts the panel into the element the host placed for it.
	 * @param {HTMLElement} element where the panel goes: a fixed column in editorial, a canvas in SmartClient.
	 * @param {{strings: Object<string, string>, user: {id: string, name: string}, renderer: string}} options
	 *        the i18n key to text map (keys in cockpit/strings.js), the signed-in user, and "sc" or "pf".
	 */
	mount(element, options) {
		mountPanel(element, options);
	},

	/**
	 * Makes a host button the cockpit's: a click toggles the panel, and its badge shows the unread total.
	 * @param {HTMLElement} element the button.
	 */
	attachButton(element) {
		attachButton(element);
	},

	/**
	 * Records the view that is open, or null on a list or the home page.
	 * @param {{module: string, document: string, bizId: string, bizKey: string, webId: string}|null} context
	 */
	context(context) {
		state.context = context ?? null;
	},

	/**
	 * Something the cockpit shows has changed. With a push item {type: "c", what, thread}, what changed; with no item,
	 * the push stream has just opened, so pushes may have been missed. Either way the counts are fetched again, and
	 * the Activity tab's lists when they are on screen (C2 adds fetching an open thread's new messages).
	 * @param {{type: string, what: string, thread: string}} [item]
	 */
	changed(item) {
		refreshCounts();
		if ((!item || (item.what === 'activity')) && activityShown()) {
			refreshActivity();
		}
	},

	/** Opens the panel. */
	open() {
		openPanel(false);
	},

	/** Closes the panel. */
	close() {
		closePanel();
	}
};

window.SKYVE ??= {};
const queued = window.SKYVE.cockpit?.queue ?? [];
window.SKYVE.cockpit = cockpit;
for (const [name, args] of queued) {
	try {
		cockpit[name](...args);
	}
	catch (error) {
		console.error(`SKYVE.cockpit.${name}: a queued call failed`, error);
	}
}
