import { state } from './state.js';
import { fetchStrings } from './server.js';

/** The panel's lazy part (cockpitPanel.js), once it has been shown. */
let part = null;
/** The panel's Vue app while the panel is on the page, or null. */
let app = null;
/** Where the last mount() said the panel's strings are (see fetchStrings). */
let stringsUrl = null;
/** Counts the loads, so that one overtaken by a later one, or by a mount with other strings, is dropped. */
let latest = 0;
/** The strings last asked for, {url, promise}, fetched or being fetched; null before any and when they failed. */
let strings = null;

/**
 * The strings at a URL, as a promise: fetched once while the URL is the last mount's, unless that failed.
 */
function stringsAt(url) {
	if ((strings === null) || (strings.url !== url)) {
		const promise = fetchStrings(url);
		strings = { url, promise };
		promise.catch(() => {
			// a newer URL's strings, asked for since, stay
			if (strings?.promise === promise) {
				strings = null;
			}
		});
	}
	return strings.promise;
}

/**
 * Puts the panel's place in an element, with the strings the mount gave (those needed before the panel's own) and where
 * the panel's own are. A panel that has loaded with the same strings is mounted again there; otherwise it is loaded if
 * it is open, or when it opens.
 */
export function placePanel(element, inlineStrings, url) {
	const same = state.loaded && (url === stringsUrl);
	app?.unmount();
	app = null;
	// changed even when it is the same element, as the host may have replaced its content: shell.js then puts its own back
	state.element = null;
	state.element = element;
	if (same) {
		app = part.mountApp(element);
	}
	else {
		latest++;
		stringsUrl = url;
		state.strings = inlineStrings;
		state.loaded = false;
		loadPanel();
	}
}

/**
 * Loads the panel when it is open and has not loaded: its code and its strings, side by side, and shows it when both
 * have arrived, in the element of the last mount. Called each time the panel is opened, which tries again after a
 * failure, while the code and the strings being fetched are shared. A load overtaken by a later one, or by a mount with
 * other strings, is dropped.
 * Closing the panel does not stop a load: it then loads closed.
 */
export async function loadPanel() {
	if (!state.element || !state.open || state.loaded) {
		return;
	}
	const mine = ++latest;
	state.loadFailed = false;
	try {
		const [module, texts] = await Promise.all([import('./cockpitPanel.js'), stringsAt(stringsUrl)]);
		if (mine === latest) {
			part = module;
			state.strings = texts;
			// before the mount, which brings effects up to date: shell.js then leaves the element to the panel
			state.loaded = true;
			app = part.showPanel(state.element);
			state.firstFetchDue = false;
			state.focusOwed = false;
		}
	}
	catch (error) {
		if (mine === latest) {
			console.error('SKYVE.cockpit: the panel could not be loaded', error);
			state.loaded = false;
			state.loadFailed = true;
			state.focusOwed = false;
		}
	}
}

/**
 * Fetches what the panel shows again, for a push item or (with none) the push stream's opening, when it has loaded and
 * is open (see refreshShown in cockpitPanel.js).
 */
export function refreshShown(item) {
	if (state.loaded && state.open) {
		part.refreshShown(item);
	}
}
