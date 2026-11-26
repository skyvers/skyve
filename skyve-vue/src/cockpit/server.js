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
 * Calls the cockpit server: a GET when there is no body, otherwise a POST of the body as JSON.
 * Resolves with the JSON answered (null for an empty answer). Rejects with an Error whose message is for the user:
 * the server's {"error"} message, or a general one when the server could not be reached or answered something else
 * (such as a sign-in page after the session ended).
 */
export async function call(path, body) {
	const init = { headers: { Accept: 'application/json' } };
	if (body !== undefined) {
		init.method = 'POST';
		init.headers['Content-Type'] = 'application/json';
		init.body = JSON.stringify(body);
		// let a mark read finish when opening its record leaves the page
		init.keepalive = true;
	}
	let response;
	try {
		response = await fetch(`${contextRoot}cockpit/${path}`, init);
	}
	catch {
		throw new Error(t('cockpit.error.network'));
	}
	const text = await response.text();
	let json = null;
	try {
		json = text ? JSON.parse(text) : null;
	}
	catch {
		throw new Error(t('cockpit.error.server', response.status));
	}
	if (json?.error) {
		throw new Error(json.error);
	}
	if (!response.ok) {
		throw new Error(t('cockpit.error.server', response.status));
	}
	return json;
}
