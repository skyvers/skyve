import { reactive, computed, watch } from 'vue';

/** The narrowest the docked panel can be dragged, in pixels. */
export const MIN_WIDTH = 320;
/** The widest the docked panel can be dragged, in pixels (and never more than half the window). */
const MAX_WIDTH = 640;
/** The docked panel's width before the user drags it. */
const DEFAULT_WIDTH = 380;
/** Below this window width the panel is a full-screen sheet instead of docking. */
const DOCK_MIN_WINDOW = 960;

const OPEN_KEY = 'skyve.cockpit.open';
const WIDTH_KEY = 'skyve.cockpit.width';

/**
 * Reads a value from localStorage, or null when storage is unavailable (a private window or blocked site data).
 */
function load(key) {
	try {
		return window.localStorage.getItem(key);
	}
	catch {
		return null;
	}
}

/**
 * Writes a value to localStorage, ignoring storage that is unavailable or full.
 */
function store(key, value) {
	try {
		window.localStorage.setItem(key, String(value));
	}
	catch {
		// storage is only a convenience: the panel works without it
	}
}

/**
 * The cockpit's state, shared by the API (cockpit.js) and the components.
 */
export const state = reactive({
	/** Whether mount() has put the panel on the page. */
	mounted: false,
	/** The element of the last mount(), where the panel goes, or null before it. */
	element: null,
	/** Whether the panel is on the page: its code and strings have loaded (see load.js), whether it is open or not. */
	loaded: false,
	/** Whether the panel could not be loaded the last time it was asked for; opening it again tries again. */
	loadFailed: false,
	/**
	 * Whether the page's first fetch (see mount in cockpit.js) is still to come and will fetch what the panel shows, as it
	 * was open when it was mounted: the tab that the panel first shows then does not fetch as well.
	 */
	firstFetchDue: false,
	/**
	 * Whether the user opened the panel before it had loaded and focus is to go into it when it has (see focusFollows in
	 * visibility.js): not once it has loaded, nor once that has failed or the user has closed it, when the user goes on
	 * with something else.
	 */
	focusOwed: false,
	/** Whether the panel is open (kept in localStorage, and restored by restoreOpen() when mounted). */
	open: false,
	/** The width the user chose, in pixels (kept in localStorage); see width below for the width shown. */
	chosenWidth: Number.parseInt(load(WIDTH_KEY), 10) || DEFAULT_WIDTH,
	/** The window's width, kept current by mount(). */
	windowWidth: window.innerWidth,
	/** The tab shown: assistant, messages, inbox or activity. */
	tab: 'activity',
	/** Unread counts per tab, from GET /cockpit/counts. */
	counts: { activity: 0, messages: 0, inbox: 0 },
	/**
	 * The open view, from context(): {module, document, bizId, bizKey, webId, persisted} or null (persisted false for a
	 * record not saved yet). The Messages tab's "This record" and @this use it (C4's Assistant will too).
	 */
	context: null,
	/**
	 * The thread the Messages tab shows: null for the thread list, {id} for a thread, or {about} for a record's
	 * discussion not started yet (about is {module, document, bizId, bizKey}), which gains the id when its first post
	 * makes the thread. See messages.js.
	 */
	thread: null,
	/** i18n key to text: those mount() gave, then all of them once the panel has loaded. */
	strings: {},
	/** The user signed in, {id, name}, from mount(); the Messages tab keys drafts by the id. */
	user: null,
	/**
	 * The message of the last failed call, or null. The rule, kept by attemptByUser and
	 * attemptInBackground in attempt.js and by openPanel:
	 * - A failed user action's message (mark read, mark all read, save, delete, Show more, Remind me again) stays until
	 *   the user dismisses it or takes their next action. Nothing in the background clears or replaces it: not a
	 *   background fetch's success or failure, nor opening the panel.
	 * - A failed background fetch's message (counts and lists, from mount, opening and pushes) clears on a later
	 *   background success that began after the failure, or when the panel opens.
	 */
	error: null,
	/** Whether error came from a user action (see error); meaningful only while error is set. */
	errorByUser: false
});

/** Whether the message shown is a user action's, which nothing in the background may clear or replace. */
export function userErrorShown() {
	return (state.error !== null) && state.errorByUser;
}

/** Whether the panel docks beside the page (a wide window) rather than covering it as a sheet. */
export const wide = computed(() => state.windowWidth >= DOCK_MIN_WINDOW);

/** The widest the panel can be in this window. */
export const maxWidth = computed(() => Math.max(MIN_WIDTH, Math.min(MAX_WIDTH, Math.floor(state.windowWidth / 2))));

/** The docked panel's width: the chosen width within the minimum and the maximum for this window. */
export const width = computed(() => clampWidth(state.chosenWidth));

/** Whether the panel is on the page, open and docked. */
const docked = computed(() => state.mounted && state.open && wide.value);

/**
 * Keeps a width within the minimum and the maximum for this window.
 */
export function clampWidth(value) {
	return Math.min(maxWidth.value, Math.max(MIN_WIDTH, Math.round(value)));
}

/** Whether open() or close() has been called, so that restoreOpen() leaves their choice alone. */
let openChosen = false;

/**
 * Opens or closes the panel and remembers it.
 */
export function setOpen(open) {
	openChosen = true;
	state.open = open;
	store(OPEN_KEY, open);
}

/**
 * Reopens the panel when it was open on the last page, as the panel is mounted. Only on a wide window: a sheet that
 * covered every page as it loaded would hide the page the user went to. Calls to open() or close() made before
 * mount() (a replayed queue) win over what was stored.
 */
export function restoreOpen() {
	if (!openChosen) {
		state.open = (load(OPEN_KEY) === 'true') && wide.value;
	}
}

/**
 * Remembers the width the user dragged or keyed the panel to.
 */
export function saveWidth() {
	state.chosenWidth = width.value;
	store(WIDTH_KEY, state.chosenWidth);
}

/**
 * The text for an i18n key, with {0}, {1}... replaced by the arguments. A key with no text shows as the key itself,
 * and a placeholder with no argument is left as it is.
 */
export function t(key, ...args) {
	const text = state.strings[key] ?? key;
	// not replaceAll: SmartClient patches String.prototype.replaceAll to split and join, which takes a function (and a
	// pattern's $1) literally; replace with a global pattern replaces every match all the same
	return args.length ? text.replace(/\{(\d+)\}/g, (match, i) => (Number(i) < args.length ? String(args[i]) : match)) : text;
}

/**
 * Tells the host page how much room the panel takes: the class skyve-cockpit-docked on body and
 * --skyve-cockpit-width on the root element while docked, and a skyve-cockpit-layout event on window
 * whenever open, docked or width changes.
 */
watch(
	() => ({ open: state.mounted && state.open, docked: docked.value, width: width.value }),
	(layout, before) => {
		if ((layout.open === before.open) && (layout.docked === before.docked) && (layout.width === before.width)) {
			return;
		}
		document.body.classList.toggle('skyve-cockpit-docked', layout.docked);
		if (layout.docked) {
			document.documentElement.style.setProperty('--skyve-cockpit-width', `${layout.width}px`);
		}
		else {
			document.documentElement.style.removeProperty('--skyve-cockpit-width');
		}
		window.dispatchEvent(new CustomEvent('skyve-cockpit-layout', { detail: layout }));
	}
);
