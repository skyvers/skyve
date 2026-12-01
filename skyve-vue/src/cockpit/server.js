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
 * The router URL for an href the server built relative to the context root (an inbox item's link), or null when the
 * href does not open a record's edit view (?a=e&) or a list (?a=l&): the panel follows no other href.
 */
export function routerUrl(href) {
	return ((typeof href === 'string') && (href.startsWith('?a=e&') || href.startsWith('?a=l&'))) ? `${contextRoot}${href}` : null;
}

/**
 * A failed call, with a message for the user, and the answer's HTTP status (0 when there was no answer, or the failure
 * was not the answer's). Errors of any other kind are the panel's own and are not shown as they are (see messageOf() in
 * attempt.js).
 */
export class ServerError extends Error {
	constructor(message, status = 0) {
		super(message);
		this.status = status;
	}
}

/** The header that carries Skyve's per-session CSRF token both ways. */
const CSRF_HEADER = 'X-CSRF-TOKEN';
/** The CSRF token from the last answer that carried one, or null before any has. */
let csrfToken = null;
/** Whether a request has been made, whose answer brings the token. */
let asked = false;
/**
 * Lets POSTs made before the first answer go once it has arrived (with the token, from the first counts answer), or
 * once the first call has failed with no answer at all.
 */
let firstAnswered;
const firstAnswer = new Promise((resolve) => {
	firstAnswered = resolve;
});

/**
 * Calls the cockpit server: a GET when there is no body, otherwise a POST of the body as JSON. Same origin, so the
 * session cookie goes with it. Every request the panel makes but the one for its strings (fetchStrings) goes through
 * here, and so does Skyve's per-session CSRF token: it is kept from the X-CSRF-TOKEN header of every answer
 * that has one (the last wins, error answers included) and sent in that header on every POST. A POST made before any
 * answer has arrived waits for the first, asking for the counts itself when nothing has been asked yet (the first
 * mount's fetch waits for the push stream, a POST does not); if that brought no token, or the first call
 * got no answer at all (no network), the POST goes without one, and the server's refusal (403 with {"error"}) is
 * shown like any failure: no retry, no sign out.
 * keepalive lets a POST finish when the page unloads straight after it (a mark read as its record opens); only those
 * calls ask for it, as browsers limit keepalive bodies to 64 KB.
 * Resolves with the JSON answered (null for an empty answer). Rejects with a ServerError whose message is for the
 * user: the server's {"error"} message, or a general one when the server could not be reached, answered something
 * other than JSON (such as a sign-in page after the session ended) or a non-text error.
 */
export async function call(path, body, { keepalive = false } = {}) {
	const init = { headers: { Accept: 'application/json' } };
	if (body !== undefined) {
		if (csrfToken === null) {
			if (!asked) {
				// for its token only: a failure is the POST's to show
				call('counts').catch(() => undefined);
			}
			await firstAnswer;
		}
		init.method = 'POST';
		init.headers['Content-Type'] = 'application/json';
		if (csrfToken !== null) {
			init.headers[CSRF_HEADER] = csrfToken;
		}
		init.body = JSON.stringify(body);
		init.keepalive = keepalive;
	}
	asked = true;
	let response;
	try {
		response = await fetch(`${contextRoot}cockpit/${path}`, init);
	}
	catch {
		// no answer at all: POSTs waiting for the first one go now, without a token, as after an answer with none
		firstAnswered();
		throw new ServerError(t('cockpit.error.network'));
	}
	csrfToken = response.headers.get(CSRF_HEADER) ?? csrfToken;
	firstAnswered();
	return jsonOf(response);
}

/**
 * The JSON an answer holds (null for an empty answer), or a ServerError whose message is for the user (see call).
 */
async function jsonOf(response) {
	const text = await response.text();
	let json = null;
	try {
		json = text ? JSON.parse(text) : null;
	}
	catch {
		throw new ServerError(t('cockpit.error.server', response.status), response.status);
	}
	if (json?.error) {
		throw new ServerError((typeof json.error === 'string') ? json.error : t('cockpit.error.unexpected'), response.status);
	}
	if (!response.ok) {
		throw new ServerError(t('cockpit.error.server', response.status), response.status);
	}
	return json;
}

/**
 * GETs the panel's strings, i18n key to text, from where mount() said they are (stringsUrl, relative to the context
 * root). The browser may keep the answer for as long as its URL stands, so unlike call() this takes no CSRF token from
 * it, as a kept one would be an old one, and it is not the first answer that POSTs wait for.
 * Rejects when the strings could not be fetched or the answer has none.
 */
export async function fetchStrings(url) {
	if (!url) {
		throw new TypeError('SKYVE.cockpit.mount: no stringsUrl');
	}
	const answer = await jsonOf(await fetch(`${contextRoot}${url}`, { headers: { Accept: 'application/json' } }));
	if (!answer?.strings) {
		throw new TypeError(`GET ${url}: no strings`);
	}
	return answer.strings;
}
