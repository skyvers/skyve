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
 * isc.warn('<message>'); where the message is a JavaScript string literal holding HTML (<br/>, <ul><li>...).
 */
const SERVER_WARNING = /^\s*isc\.warn\('((?:[^'\\]|\\.)*)'\);?\s*$/s;
const JS_ESCAPES = { b: '\b', f: '\f', n: '\n', r: '\r', t: '\t', v: '\v', 0: '\0' };

/**
 * A snapshot call that did not succeed. Its message is plain text for the user (never HTML).
 */
export class SnapshotError extends Error {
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
    const text = new DOMParser().parseFromString(lines, 'text/html').body.textContent ?? '';
    return text.split('\n').map((line) => line.trim()).filter((line) => line !== '').join('\n');
}

/**
 * The server's message when the body is its failure script (isc.warn('...');), as plain text.
 *
 * @param {String} body the response body
 * @returns {String|null} the message ('' when the script is not a single string literal), or null when the body is
 *          not a failure script
 */
function serverWarning(body) {
    if (!body.trimStart().startsWith('isc.warn(')) {
        return null;
    }
    const literal = SERVER_WARNING.exec(body)?.[1];
    if (literal === undefined) {
        return '';
    }
    const html = literal.replace(/\\(u[0-9a-fA-F]{4}|x[0-9a-fA-F]{2}|.)/gs, (_match, code) => {
        if ((code.length > 1) && ((code[0] === 'u') || (code[0] === 'x'))) {
            return String.fromCodePoint(Number.parseInt(code.substring(1), 16));
        }
        return JS_ESCAPES[code] ?? code;
    });
    return htmlToText(html);
}

/**
 * Make one snapshot call and decide its outcome, for every action.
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
    let response;
    let body;
    try {
        response = await fetch(SNAP_PATH, {
            method: 'POST',
            body: new URLSearchParams(values),
            headers: {
                'Content-Type': FORM_URL_ENCODED
            }
        });
        body = await response.text();
    }
    catch (err) {
        throw new SnapshotError(failure, { cause: err });
    }

    const warning = serverWarning(body);
    if (warning !== null) {
        throw new SnapshotError(warning || failure);
    }
    if (response.ok) {
        if (parse === null) {
            if (body.trim() === '') {
                return true;
            }
        }
        else {
            let result;
            try {
                result = parse(JSON.parse(body));
            }
            catch {
                // not JSON: a failure, as below
            }
            if (result !== undefined) {
                return result;
            }
        }
    }
    throw new SnapshotError(failure);
}

export const SnapshotService = {

    getSnapshots({ documentQuery, type = DEFAULT_TYPE }) {
        return call({ [params.action]: actions.list, [params.document]: documentQuery, [params.type]: type },
                    (json) => (Array.isArray(json) ? json : undefined),
                    'The snapshots could not be loaded.');
    },
    // Resolves to { bizId: "xyz-abc" }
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
    deleteSnapshot({ id }) {
        return call({ [params.action]: actions.delete, [params.id]: id }, null, 'The snapshot could not be deleted.');
    },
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
