const SNAP_PATH = 'smartsnap';
const FORM_URL_ENCODED = 'application/x-www-form-urlencoded;charset=UTF-8';
const DEFAULT_TYPE = 'vue';

const params = {
    action: "a",
    document: "d",
    name: "n",
    csrf: "_csrf",
    snapshot: "s",
    id: "i",
    type: "t"
};

const actions = {
    list: "L",
    delete: "D",
    update: "U",
    create: "N"
};

/**
 * SmartClientSnapServlet answers a failure with a status of 200 and a SmartClient script in place of the data:
 * isc.warn('<message>'); where the message is a JavaScript string literal (OWASP.escapeJsString) holding the
 * server's sanitised markup (<br/>, <ul><li>, <b>, <a href>...).
 */
const SERVER_WARNING = /^\s*isc\.warn\('((?:[^'\\]|\\.)*)'\);?\s*$/s;

/** The actions that change a snapshot, which the server refuses without the session's CSRF token. */
const MUTATING = new Set([actions.create, actions.update, actions.delete]);

/**
 * The session's CSRF token, from the X-CSRF-TOKEN header of the last response (every snapshot response has it, a
 * failure's too; the picker lists the snapshots before any change). Sent as _csrf with each change; without it the
 * server refuses the change, which then fails as any refusal does (see call()).
 */
let csrfToken = null;

/** The single-character escapes of a JavaScript string literal; any other escaped character stands for itself. */
const CHARACTER_ESCAPES = { b: '\b', f: '\f', n: '\n', r: '\r', t: '\t', v: '\v', 0: '\0' };

/**
 * A snapshot call that did not succeed. Its message is plain text; html, when the server gave the message, is the
 * server's markup for the user, already sanitised by the server, and is shown as markup as SmartClient shows it.
 */
export class SnapshotError extends Error {
    /**
     * @param {String} message the failure as plain text
     * @param {Object} [options] cause: the error that caused it; html: the server's markup for the user
     */
    constructor(message, options = {}) {
        super(message, options);
        this.html = options.html ?? null;
    }
}

/**
 * The plain text of the HTML in a server warning: line breaks and list items become lines, and the rest is the
 * text the HTML shows (entities decoded). DOMParser's document is inert: it runs no script and loads nothing.
 *
 * @param {String} html the warning's HTML
 * @returns {String} the text, one line per line or list item
 */
function htmlToText(html) {
    const lines = html.replace(/<br\s*\/?>/gi, '\n').replace(/<\/?(?:p|div|ul|ol|li)\b[^>]*>/gi, '\n');
    const text = new DOMParser().parseFromString(lines, 'text/html').body.textContent;
    return text.split('\n').map((line) => line.trim()).filter((line) => line !== '').join('\n');
}

/**
 * The value of a JavaScript string literal's content: each escape (\xHH, \uHHHH, \n and the other single
 * characters, or a backslash before any other character, which stands for itself) is replaced by its character,
 * taken in order from the start so that an escaped backslash is never read as the start of another escape.
 *
 * @param {String} literal the literal's content, between its quotes
 * @returns {String} the string's value
 */
function decodeLiteral(literal) {
    return literal.replace(/\\(x[0-9a-fA-F]{2}|u[0-9a-fA-F]{4}|.)/gs, (_escape, code) => {
        if (code.length > 1) {
            return String.fromCodePoint(Number.parseInt(code.slice(1), 16));
        }
        return CHARACTER_ESCAPES[code] ?? code;
    });
}

/**
 * The server's markup when the body is its failure script (isc.warn('...');). The literal is written by
 * OWASP.escapeJsString (\', \", \/, \xHH, \uHHHH...), or by OWASP.escapeJsStringWithHtmlFormatting
 * (\' and \\ only) for the generic message; both decode as JavaScript does.
 *
 * @param {String} body the response body
 * @returns {String|null} the markup ('' when the script is not a single string literal), or null when the body is
 *          not a failure script
 */
function serverWarning(body) {
    if (!body.trimStart().startsWith('isc.warn(')) {
        return null;
    }
    const literal = SERVER_WARNING.exec(body)?.[1];
    return (literal === undefined) ? '' : decodeLiteral(literal);
}

/**
 * What a successful call returns: a 2xx status and the body the action returns.
 *
 * @param {Response} response the response
 * @param {String} body its body
 * @param {Function|null} parse as for call()
 * @returns {*} the result (true for an empty body), or undefined when the call did not succeed
 */
function result(response, body, parse) {
    if (!response.ok) {
        return undefined;
    }
    if (parse === null) {
        return (body.trim() === '') ? true : undefined;
    }
    try {
        return parse(JSON.parse(body));
    }
    catch {
        // not JSON: not what the action returns
        return undefined;
    }
}

/**
 * Make one snapshot call and decide its outcome, for every action. Every snapshot request goes through here: it keeps
 * the CSRF token from each response and sends it with each change (see csrfToken).
 * Success is a 2xx status and the body the action returns: empty (parse is null), or JSON that parse accepts.
 * A failure script from the server (see SERVER_WARNING) fails with the server's message. Anything else fails with
 * the given message: another status, a body that is not what the action returns (eg the sign in page after the
 * session has ended), or a network error.
 *
 * @param {Object} values the request's parameters
 * @param {Function|null} parse given the parsed JSON body, returns the result, or undefined if it is not one;
 *          null when the action returns an empty body
 * @param {String} failure the message when the server gives none
 * @returns {Promise<*>} the result (true for an empty body)
 * @throws {SnapshotError} when the call did not succeed
 */
async function call(values, parse, failure) {
    const form = new URLSearchParams(values);
    if (MUTATING.has(values[params.action]) && csrfToken) {
        form.append(params.csrf, csrfToken);
    }
    let response;
    let body;
    try {
        response = await fetch(SNAP_PATH, {
            method: 'POST',
            body: form,
            headers: {
                'Content-Type': FORM_URL_ENCODED
            }
        });
        csrfToken = response.headers.get('X-CSRF-TOKEN') ?? csrfToken;
        body = await response.text();
    }
    catch (err) {
        throw new SnapshotError(failure, { cause: err });
    }

    const warning = serverWarning(body);
    if (warning !== null) {
        const text = htmlToText(warning);
        throw text ? new SnapshotError(text, { html: warning }) : new SnapshotError(failure);
    }
    const value = result(response, body, parse);
    if (value !== undefined) {
        return value;
    }
    throw new SnapshotError(failure);
}

/**
 * The Vue list grid's snapshot calls to SmartClientSnapServlet (smartsnap). Each returns a promise that rejects with a
 * SnapshotError, whose message is plain text and whose html is the server's markup, if it gave one, when the call does
 * not succeed (see call()).
 */
export const SnapshotService = {

    /**
     * @param {Object} options documentQuery: the grid's data source (module_query, or module_document), type: the client
     * @returns {Promise<Object[]>} the snapshots ({bizId, name, snapshot})
     */
    getSnapshots({ documentQuery, type = DEFAULT_TYPE }) {
        return call({ [params.action]: actions.list, [params.document]: documentQuery, [params.type]: type },
                    (json) => (Array.isArray(json) ? json : undefined),
                    'The snapshots could not be loaded.');
    },
    /**
     * @param {Object} options documentQuery: the grid's data source, name: the snapshot's name, snapshot: the grid's
     *          state, type: the client
     * @returns {Promise<Object>} the new snapshot's { bizId }
     */
    createSnapshot({ documentQuery, name, snapshot, type = DEFAULT_TYPE }) {
        return call({
                        [params.action]: actions.create,
                        [params.name]: name,
                        [params.document]: documentQuery,
                        [params.snapshot]: JSON.stringify(snapshot),
                        [params.type]: type
                    },
                    (json) => ((typeof json?.bizId === 'string') ? json : undefined),
                    'The snapshot could not be saved.');
    },
    /**
     * @param {Object} options id: the snapshot's bizId
     * @returns {Promise<Boolean>} true
     */
    deleteSnapshot({ id }) {
        return call({ [params.action]: actions.delete, [params.id]: id }, null, 'The snapshot could not be deleted.');
    },
    /**
     * @param {Object} options id: the snapshot's bizId, snapshot: the grid's state, type: the client
     * @returns {Promise<Boolean>} true
     */
    updateSnapshot({ snapshot, id, type = DEFAULT_TYPE }) {
        return call({
                        [params.action]: actions.update,
                        [params.snapshot]: JSON.stringify(snapshot),
                        [params.id]: id,
                        [params.type]: type
                    },
                    null,
                    'The snapshot could not be updated.');
    }
}
