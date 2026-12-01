/**
 * The cockpit's entry module: window.SKYVE.cockpit, and what a page with a closed panel needs (the button and badge, the
 * shortcut, the counts, the pushes and the room the panel takes). The panel itself is loaded, with its strings, the
 * first time it is opened, whatever opens it (see cockpit/load.js). Until it has loaded its place says so, or that it
 * could not be loaded (see cockpit/shell.js); what is asked for while it loads is what it then shows.
 *
 * Pages load this as a module, so it runs after their inline scripts. Calls they make before then go to the stub that
 * skyve-web's common/util.js defines, which queues them as [methodName, argumentsArray] in SKYVE.cockpit.queue; this
 * module replaces the stub with the real API and replays the queue in order. It works with no stub too.
 * Its styles go into cockpit.css (see the CSS rule and STYLED_ENTRIES in vite.config.js).
 *
 * SKYVE.cockpit:
 * - mount(element, {strings, stringsUrl, user, renderer}): puts the panel in the element (see mountPanel in
 *   cockpit/panel.js). strings holds the texts needed before the panel has loaded, and stringsUrl is where all of them
 *   are. The first mount fetches the counts when the push stream opens (changed() with no item), or after STREAM_WAIT when
 *   it has not; at once when it has opened already. A panel restored open has its Activity tab's lists fetched then too,
 *   or as the panel arrives when it is still loading then.
 * - attachButton(element): makes a host button the cockpit's toggle and badge (see attachButton in cockpit/panel.js).
 * - context({module, document, bizId, bizKey, webId, persisted} | null): records the open view (the Messages tab's "This
 *   record" and @this use it). persisted is false for a record not saved yet, which has its bizId already and offers no
 *   discussion; a context without it counts as saved.
 * - changed(item): a push item {type: "c", what, thread, spread} changed something, or with no item the push stream has
 *   just (re)opened. Fetches the counts, except for "inbox" while the Inbox tab is on screen: after a random time, up to
 *   the item's spread in milliseconds (see refreshCountsSoon in cockpit/counts.js), or at once when the stream first
 *   opens. With no item or what "activity", also fetches the Activity tab's lists when they are on screen. With no item
 *   or what "messages", also fetches what the Messages tab shows when it is on screen: the open thread's newest messages
 *   when the item is about that thread (or there is no item), or the thread list when no thread is open. With no item or
 *   what "inbox", also fetches the Inbox tab's groups and items when they are on screen; for "inbox" their sum is then
 *   the inbox count, so the providers are asked once, not twice. What is on screen is fetched at once. With no item
 *   before mount(), it fetches nothing: the mount does.
 * - open(), close(): open or close the panel, remembered in localStorage. The open state the last page stored is
 *   restored on mount on a wide window only (a sheet over every page as it loads would hide it). Before mount() they
 *   set the state that the mounted panel shows, whatever order a replayed queue holds them in.
 *
 * A page whose address has t=<thread id> (the digest's links) opens the panel on the Messages tab
 * with that thread when the panel is first mounted (only a user who may use the cockpit gets one), on a narrow window
 * too, and then takes t out of the address with history.replaceState, so a reload does not open it again. A thread
 * the user cannot have shows the thread list with the server's message.
 *
 * What hosts observe:
 * - While the panel is open and docked (a window 960 pixels wide or more): the class skyve-cockpit-docked on body and
 *   --skyve-cockpit-width (pixels) on the root element, to make room for it.
 * - skyve-cockpit-layout on window, with detail {open, docked, width}, whenever one of those changes.
 * - skyve-cockpit-open-record on window, cancellable, with detail {module, document, bizId}, when the user opens a
 *   record from the panel. A host that cancels it opens the record itself; otherwise the page goes to its router URL.
 * - skyve-cockpit-open-list on window, cancellable, with detail {module, document, query, defaultQuery} (one of
 *   document and query, the other null; defaultQuery is the name of the document's default query for a document's list,
 *   null otherwise), when the user opens a list from the Inbox tab. A host that cancels it opens the list itself;
 *   otherwise the page goes to the list's router URL.
 *
 * What a host provides:
 * - A mount element it places (a fixed column in editorial, a canvas in SmartClient) with a height when docked. Below
 *   960 pixels the panel is a fixed full-screen sheet inside it, so the element must not be display: none when narrow
 *   (a zero width is fine), and no ancestor of it may create a containing block for fixed elements (a transform,
 *   filter, perspective, will-change: transform or contain: paint), which would clip the sheet to that ancestor.
 * - A button for attachButton that takes child elements and has position: relative (the badge sits on its top right
 *   corner). The cockpit sets its aria-label, its title (the tooltip, the same text) and aria-pressed; the pressed look
 *   is the host's ([aria-pressed="true"]).
 */
import './cockpit/cockpit.css';
import './cockpit/shell.js';
import { state } from './cockpit/state.js';
import { setContextRoot } from './cockpit/server.js';
import { mountPanel, attachButton } from './cockpit/panel.js';
import { openPanel, closePanel } from './cockpit/visibility.js';
import { refreshShown } from './cockpit/load.js';
import { refreshCounts, refreshCountsSoon } from './cockpit/counts.js';

// This module is served at <context root>/skyve/vue/cockpit.js, so the context root is its path up to skyve/vue/.
// (Not new URL('../../', import.meta.url): Vite would take that for an asset to bundle.) The dev page serves it
// from /src/, which has no skyve/vue/, so the root is then /.
const entryPath = new URL(import.meta.url).pathname;
const skyveVue = entryPath.lastIndexOf('/skyve/vue/');
setContextRoot((skyveVue < 0) ? '/' : entryPath.substring(0, skyveVue + 1));

/**
 * Whether the Inbox tab is on screen: its refresh then sets the inbox count.
 */
function inboxShown() {
	return state.loaded && state.open && (state.tab === 'inbox');
}

/** The thread that the page's address names (t=<thread id>), until the panel has been mounted and opened on it. */
let linkedThread = new URLSearchParams(window.location.search).get('t');

/**
 * Opens the panel on the thread that the page's address names, once, and takes t out of the address.
 */
function openLinkedThread() {
	if (linkedThread) {
		state.tab = 'messages';
		state.thread = { id: linkedThread };
		linkedThread = null;
		openPanel(false);
		const address = new URL(window.location.href);
		address.searchParams.delete('t');
		window.history.replaceState(window.history.state, '', address);
	}
}

/**
 * How long the first mount's fetch waits for the push stream to open, in milliseconds. The stream opens 20 to 200 ms
 * after the mount, so a page's first fetch is the one its opening makes, which cannot miss a change. Ten times that
 * leaves room for a loaded server, and is short enough for the badge of a page whose stream is refused or late.
 */
const STREAM_WAIT = 2000;

/** Whether the push stream has opened. */
let streamOpened = false;
/** The timer of the first mount's wait for the push stream. */
let streamWait = null;

/**
 * Fetches the counts, and what the panel shows, at once: the page's first fetch, made when the push stream first opens
 * (or, when it had not opened in time, after STREAM_WAIT, and then again as it opens).
 */
function fetchFirst() {
	state.firstFetchDue = false;
	refreshCounts();
	refreshShown();
}

/** window.SKYVE.cockpit (see the header) */
const cockpit = {
	mount(element, options) {
		const first = !state.mounted;
		mountPanel(element, options);
		if (element) {
			openLinkedThread();
		}
		if (first && state.mounted) {
			if (streamOpened) {
				fetchFirst();
			}
			else {
				state.firstFetchDue = true;
				streamWait = setTimeout(fetchFirst, STREAM_WAIT);
			}
		}
	},
	attachButton,
	context(context) {
		state.context = context ?? null;
	},
	changed(item) {
		const reopened = streamOpened;
		if (!item) {
			streamOpened = true;
			clearTimeout(streamWait);
			if (!state.mounted) {
				return;
			}
			if (!reopened) {
				fetchFirst();
				return;
			}
		}
		// an inbox item changes no other count, and the Inbox tab's refresh sets that one
		if ((item?.what !== 'inbox') || !inboxShown()) {
			refreshCountsSoon(item?.spread);
		}
		refreshShown(item);
	},
	open() {
		openPanel(false);
	},
	close: closePanel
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
