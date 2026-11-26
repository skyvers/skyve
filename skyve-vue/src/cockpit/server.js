import { t } from './state.js';

/** The context root, ending in "/": the cockpit's calls go to <context root>cockpit/... (set by the entry). */
let contextRoot = '/';

/**
 * Sets the context root that the calls and record links are made against.
 */
export function setContextRoot(root) {
	contextRoot = root;
}

/**
 * The router URL that opens a record's edit view.
 */
export function recordUrl({ module, document, bizId }) {
	const q = encodeURIComponent;
	return `${contextRoot}?a=e&m=${q(module)}&d=${q(document)}&i=${q(bizId)}`;
}

/**
 * A failed call, with a message for the user. Errors of any other kind are the panel's own and are not shown as they
 * are (see fail() in activity.js).
 */
export class ServerError extends Error {}

/**
 * The error for an answer the panel cannot use (a missing body, or a shape other than the plan's).
 */
export function unexpected() {
	return new ServerError(t('cockpit.error.unexpected'));
}

/**
 * Calls the cockpit server: a GET when there is no body, otherwise a POST of the body as JSON. Same origin, so the
 * session cookie goes with it. POSTs carry no CSRF token yet (the plan's open decision); this is where it will go.
 * keepalive lets a POST finish when the page unloads straight after it (a mark read as its record opens); only those
 * calls ask for it, as browsers limit keepalive bodies to 64 KB.
 * Resolves with the JSON answered (null for an empty answer). Rejects with a ServerError whose message is for the
 * user: the server's {"error"} message, or a general one when the server could not be reached, answered something
 * other than JSON (such as a sign-in page after the session ended) or a non-text error.
 */
export async function call(path, body, keepalive = false) {
	const init = { headers: { Accept: 'application/json' } };
	if (body !== undefined) {
		init.method = 'POST';
		init.headers['Content-Type'] = 'application/json';
		init.body = JSON.stringify(body);
		init.keepalive = keepalive;
	}
	let response;
	try {
		response = await fetch(`${contextRoot}cockpit/${path}`, init);
	}
	catch {
		throw new ServerError(t('cockpit.error.network'));
	}
	const text = await response.text();
	let json = null;
	try {
		json = text ? JSON.parse(text) : null;
	}
	catch {
		throw new ServerError(t('cockpit.error.server', response.status));
	}
	if (json?.error) {
		throw (typeof json.error === 'string') ? new ServerError(json.error) : unexpected();
	}
	if (!response.ok) {
		throw new ServerError(t('cockpit.error.server', response.status));
	}
	return json;
}
