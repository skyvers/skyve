// @vitest-environment jsdom
// call() in src/cockpit/server.js is the one place the panel talks to CockpitServlet: GETs and JSON POSTs under the
// context root, the outcome of every answer, and Skyve's per-session CSRF token (kept from the X-CSRF-TOKEN header of
// every answer that has one, sent on every POST, and waited for by a POST made before any answer). fetch is stubbed:
// each test says what the server answers.
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import { ENGLISH } from '../src/cockpit/strings.js';
import { answer, held } from './support/server.js';

let server;
let requests;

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

    it('puts the context root in front of an href that opens a record\'s edit view or a list', () => {
        server.setContextRoot('/skyve/');
        expect(server.routerUrl('?a=e&m=admin&d=Contact&i=c1')).toBe('/skyve/?a=e&m=admin&d=Contact&i=c1');
        expect(server.routerUrl('?a=l&m=admin&q=qTags')).toBe('/skyve/?a=l&m=admin&q=qTags');
    });

    it.each([
        ['a script URL', 'javascript:alert(1)'],
        ['another site', 'https://example.com/?a=e&m=admin'],
        ['a protocol-relative URL', '//example.com/?a=l&m=admin'],
        ['another router action', '?a=p&m=admin&q=Contact'],
        ['an action without its separator', '?a=edit&m=admin'],
        ['the action later in the query', '?m=admin&a=l&q=Contact'],
        ['an href with a space before it', ' ?a=l&m=admin&q=Contact'],
        ['an empty href', ''],
        ['no href', null],
        ['an href that is not text', { toString: () => '?a=l&m=admin&q=Contact' }]
    ])('gives no URL for %s', (what, href) => {
        expect(server.routerUrl(href)).toBeNull();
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
        const call = server.call('counts');
        await expect(call).rejects.toBeInstanceOf(server.ServerError);
        await expect(call).rejects.toThrow(message);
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
        await expect(server.call('reminders/r1/delete', {})).rejects.toThrow('No.');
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

    it('is asked for by a POST made before any call (the first fetch waits for the push stream), once, and waited for', async () => {
        respond(answer(200, {}, 'asked-for'), answer(204), answer(204));
        await Promise.all([server.call('notifications/read', {}), server.call('reminders/r1/delete', {})]);
        expect(requests.map((r) => [r.method, r.url, r.headers['X-CSRF-TOKEN']])).toEqual([
            ['GET', '/cockpit/counts', undefined],
            ['POST', '/cockpit/notifications/read', 'asked-for'],
            ['POST', '/cockpit/reminders/r1/delete', 'asked-for']
        ]);
    });

    it('is not waited for again: when the first answer had none, a POST goes without one and its refusal shows', async () => {
        respond(answer(200, {}), answer(403, { error: 'The security token did not match.' }));
        await server.call('counts');
        await expect(server.call('notifications/read', {})).rejects.toThrow('The security token did not match.');
        expect(requests[1].headers).not.toHaveProperty('X-CSRF-TOKEN');
    });

    it('is not waited for after the first call got no answer at all: a POST waiting goes without one, and shows the refusal', async () => {
        const offline = Promise.withResolvers();
        respond({ promise: offline.promise }, answer(403, { error: 'The security token did not match.' }));
        const counts = server.call('counts');
        const marked = server.call('notifications/read', {});
        offline.reject(new TypeError('Failed to fetch'));
        await expect(counts).rejects.toThrow('The cockpit could not reach the server.');
        await expect(marked).rejects.toThrow('The security token did not match.');
        expect(requests.map((r) => [r.url, r.headers['X-CSRF-TOKEN']])).toEqual([
            ['/cockpit/counts', undefined],
            ['/cockpit/notifications/read', undefined]
        ]);
    });

    it('is taken from a refusal too, so the next POST carries the new one (no retry of the refused one)', async () => {
        respond(answer(200, {}, 'old'), answer(403, { error: 'No.' }, 'new'), answer(204));
        await server.call('counts');
        await expect(server.call('notifications/read', {})).rejects.toThrow('No.');
        await server.call('notifications/read', {});
        expect(requests.map((r) => r.headers['X-CSRF-TOKEN'])).toEqual([undefined, 'old', 'new']);
    });
});

describe('the strings', () => {
    it('are GOT from the URL the mount gave, under the context root, as the map they hold', async () => {
        server.setContextRoot('/skyve/');
        respond(answer(200, { strings: { a: 'A' } }));
        await expect(server.fetchStrings('cockpit/strings?v=1')).resolves.toEqual({ a: 'A' });
        expect(requests).toEqual([{ url: '/skyve/cockpit/strings?v=1', method: 'GET', headers: { Accept: 'application/json' }, body: undefined, keepalive: undefined }]);
    });

    it('never give the panel a CSRF token, whatever their answer carries (a kept one would be an old one)', async () => {
        respond(answer(200, {}, 'current'), answer(200, { strings: {} }, 'stale'), answer(204));
        await server.call('counts');
        await server.fetchStrings('cockpit/strings?v=1');
        await server.call('notifications/read', {});
        expect(requests[2].headers['X-CSRF-TOKEN']).toBe('current');
    });

    it('are not the first answer a POST waits for: it asks for the counts, and goes with their token', async () => {
        respond(answer(200, { strings: {} }, 'stale'), answer(200, {}, 'current'), answer(204));
        await server.fetchStrings('cockpit/strings?v=1');
        await server.call('notifications/read', {});
        expect(requests.map((r) => [r.url, r.headers['X-CSRF-TOKEN']])).toEqual([
            ['/cockpit/strings?v=1', undefined],
            ['/cockpit/counts', undefined],
            ['/cockpit/notifications/read', 'current']
        ]);
    });

    it('do not let a POST go that waits for the first answer, arrived or failed', async () => {
        const counts = held(answer(200, {}, 'current'));
        respond(counts, answer(200, { strings: {} }), new TypeError('Failed to fetch'), answer(204));
        const gotCounts = server.call('counts');
        const marked = server.call('notifications/read', {});
        await server.fetchStrings('cockpit/strings?v=1');
        await expect(server.fetchStrings('cockpit/strings?v=1')).rejects.toThrow('Failed to fetch');
        await new Promise((resolve) => {
            setTimeout(resolve, 0);
        });
        expect(requests).toHaveLength(3);
        counts.release();
        await gotCounts;
        await marked;
        expect(requests[3].headers['X-CSRF-TOKEN']).toBe('current');
    });

    it.each([
        ['a refusal', () => answer(403, { error: 'No.' })],
        ['a page that is not JSON', () => answer(200, '<html>')],
        ['an empty answer', () => answer(204)],
        ['no map', () => answer(200, { items: [] })]
    ])('reject on %s', async (what, given) => {
        respond(given());
        await expect(server.fetchStrings('cockpit/strings?v=1')).rejects.toThrow();
    });
});
