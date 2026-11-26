// @vitest-environment jsdom
// call() in src/cockpit/server.js is the one place the panel talks to CockpitServlet: GETs and JSON POSTs under the
// context root, the outcome of every answer, and Skyve's per-session CSRF token (kept from the X-CSRF-TOKEN header of
// every answer that has one, sent on every POST, and waited for by a POST made before any answer). fetch is stubbed:
// each test says what the server answers.
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import { ENGLISH } from '../src/cockpit/strings.js';

let server;
let requests;

/** An answer: a status, a body (an object is sent as JSON, a string as it is) and the CSRF token, if any. */
function answer(status, body, token = null) {
    const headers = new Headers({ 'Content-Type': 'application/json' });
    if (token) {
        headers.set('X-CSRF-TOKEN', token);
    }
    const text = (typeof body === 'string') ? body : JSON.stringify(body);
    return new Response((body === undefined) ? null : text, { status, headers });
}

/** An answer held until release() is called. */
function held(response) {
    let release;
    const promise = new Promise((resolve) => {
        release = () => resolve(response);
    });
    return { promise, release };
}

/** The server answers each call in turn with the next of these: a Response, a held answer, or an Error (no network). */
function respond(...answers) {
    vi.stubGlobal('fetch', vi.fn(async (url, init = {}) => {
        requests.push({ url, method: init.method ?? 'GET', headers: { ...init.headers }, body: init.body, keepalive: init.keepalive });
        const next = answers.shift();
        if (next instanceof Error) {
            throw next;
        }
        return next.promise ?? next;
    }));
}

/** The call's rejection, or a failure of the test if it resolved. */
async function failure(promise) {
    try {
        await promise;
    }
    catch (e) {
        return e;
    }
    throw new Error('the call succeeded');
}

beforeEach(async () => {
    // fresh modules, so no token is kept from another test
    vi.resetModules();
    const state = await import('../src/cockpit/state.js');
    state.state.strings = ENGLISH;
    server = await import('../src/cockpit/server.js');
    requests = [];
});

afterEach(() => {
    vi.unstubAllGlobals();
});

describe('where calls go', () => {
    it('GETs <context root>cockpit/<path>, asking for JSON, with no body', async () => {
        server.setContextRoot('/skyve/');
        respond(answer(200, { activity: 2 }));
        await expect(server.call('notifications?limit=20')).resolves.toEqual({ activity: 2 });
        expect(requests).toEqual([{ url: '/skyve/cockpit/notifications?limit=20', method: 'GET', headers: { Accept: 'application/json' }, body: undefined, keepalive: undefined }]);
    });

    it('POSTs the body as JSON, with keepalive only when asked', async () => {
        respond(answer(200, {}, 't1'), answer(200, {}, 't1'), answer(204));
        await server.call('counts');
        await server.call('reminders', { due: '2027-01-01T00:00:00.000Z', text: 'x', about: null });
        await server.call('notifications/n1/read', {}, { keepalive: true });
        expect(requests.slice(1).map((r) => [r.url, r.method, r.headers['Content-Type'], r.body, r.keepalive])).toEqual([
            ['/cockpit/reminders', 'POST', 'application/json', '{"due":"2027-01-01T00:00:00.000Z","text":"x","about":null}', false],
            ['/cockpit/notifications/n1/read', 'POST', 'application/json', '{}', true]
        ]);
    });

    it('builds a record\'s router URL under the context root, its fields encoded', () => {
        server.setContextRoot('/skyve/');
        expect(server.recordUrl({ module: 'time', document: 'Time sheet', bizId: 'a&b=c' })).toBe('/skyve/?a=e&m=time&d=Time%20sheet&i=a%26b%3Dc');
    });
});

describe('the outcome of an answer', () => {
    it('resolves a 2xx with its JSON, and an empty 2xx with null', async () => {
        respond(answer(200, { items: [] }), answer(204), answer(200, ''));
        await expect(server.call('reminders')).resolves.toEqual({ items: [] });
        await expect(server.call('notifications/read', {})).resolves.toBeNull();
        await expect(server.call('reminders/r1/delete', {})).resolves.toBeNull();
    });

    it.each([
        ['an {"error"} with a 4xx', answer(400, { error: 'A reminder must be due in the future.' }), 'A reminder must be due in the future.'],
        ['an {"error"} even with a 2xx', answer(200, { error: 'Refused.' }), 'Refused.'],
        ['a 403 from the CSRF check', answer(403, { error: 'The security token did not match.' }), 'The security token did not match.'],
        ['an {"error"} that is not text', answer(400, { error: { code: 7 } }), 'The server answered something the cockpit did not expect.'],
        ['a 5xx with no body', answer(500), 'The server could not do that (status 500).'],
        ['a 2xx that is not JSON (a sign-in page)', answer(200, '<html>Sign in</html>'), 'The server could not do that (status 200).'],
        ['no network', new TypeError('Failed to fetch'), 'The cockpit could not reach the server.']
    ])('rejects %s with a ServerError for the user', async (label, given, message) => {
        respond(given);
        const error = await failure(server.call('counts'));
        expect(error).toBeInstanceOf(server.ServerError);
        expect(error.message).toBe(message);
    });
});

describe('the CSRF token', () => {
    it('is sent on every POST, from the last answer that had one, error answers included; GETs send none', async () => {
        respond(
            answer(200, {}, 'first'),
            answer(204),
            answer(403, { error: 'No.' }, 'second'),
            answer(200, {}),
            answer(204)
        );
        await server.call('counts');
        await server.call('notifications/read', {});
        await failure(server.call('reminders/r1/delete', {}));
        // an answer without the header keeps the token
        await server.call('counts');
        await server.call('notifications/read', {});
        expect(requests.map((r) => [r.method, r.headers['X-CSRF-TOKEN']])).toEqual([
            ['GET', undefined],
            ['POST', 'first'],
            ['POST', 'first'],
            ['GET', undefined],
            ['POST', 'second']
        ]);
    });

    it('is waited for: a POST made before any answer goes once the first (the counts) has arrived, with its token', async () => {
        const counts = held(answer(200, { activity: 1 }, 'from-counts'));
        respond(counts, answer(204));
        const gotCounts = server.call('counts');
        const marked = server.call('notifications/read', {});
        // let the POST get as far as it can
        await new Promise((resolve) => setTimeout(resolve, 0));
        expect(requests.map((r) => r.url)).toEqual(['/cockpit/counts']);
        counts.release();
        await gotCounts;
        await expect(marked).resolves.toBeNull();
        expect(requests.map((r) => [r.url, r.headers['X-CSRF-TOKEN']])).toEqual([
            ['/cockpit/counts', undefined],
            ['/cockpit/notifications/read', 'from-counts']
        ]);
    });

    it('is not waited for again: when the first answer had none, a POST goes without one and its refusal shows', async () => {
        respond(answer(200, {}), answer(403, { error: 'The security token did not match.' }));
        await server.call('counts');
        const error = await failure(server.call('notifications/read', {}));
        expect(error.message).toBe('The security token did not match.');
        expect(requests[1].headers).not.toHaveProperty('X-CSRF-TOKEN');
    });

    it('is taken from a refusal too, so the next POST carries the new one (no retry of the refused one)', async () => {
        respond(answer(200, {}, 'old'), answer(403, { error: 'No.' }, 'new'), answer(204));
        await server.call('counts');
        await failure(server.call('notifications/read', {}));
        await server.call('notifications/read', {});
        expect(requests.map((r) => r.headers['X-CSRF-TOKEN'])).toEqual([undefined, 'old', 'new']);
    });
});
