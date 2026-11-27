// @vitest-environment jsdom
// SnapshotService makes the list grid's snapshot calls to SmartClientSnapServlet (smartsnap) and decides each call's
// outcome. The servlet answers every failure with a 200 and isc.warn('<message>'); in place of the data, so that rule
// is as important as the status. fetch is stubbed: each test says what the server answers.
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';

let SnapshotService;
let SnapshotError;
let requests;

/** A response from the stub server: a status, a body and the headers (X-CSRF-TOKEN; names in any case, as in HTTP). */
function answer(status, body, headers = {}) {
    return { ok: (status >= 200) && (status < 300), status, headers: new Headers(headers), text: async () => body };
}

/** The server answers each call in turn with the next of these (a response, or an Error for a network failure). */
function server(...answers) {
    vi.stubGlobal('fetch', vi.fn(async (url, init) => {
        requests.push({ url, form: Object.fromEntries(new URLSearchParams(init.body.toString())) });
        const next = answers.shift();
        if (next instanceof Error) {
            throw next;
        }
        return next;
    }));
}

/** The call's rejection (a SnapshotError) or a failure of the test if it resolved. */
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
    // a fresh module, so no CSRF token is kept from another test
    vi.resetModules();
    ({ SnapshotService, SnapshotError } = await import('../src/service/SnapshotService'));
    requests = [];
});

afterEach(() => {
    vi.unstubAllGlobals();
});

const LIST = { documentQuery: 'kitchensink_ListAttributes' };
const CREATE = { documentQuery: 'kitchensink_ListAttributes', name: 'Mine', snapshot: { filters: {} } };
const UPDATE = { id: 'snap-1', snapshot: { filters: {} } };
const DELETE = { id: 'snap-1' };

describe('a call succeeds with a 2xx and the body its action returns', () => {
    it('lists the snapshots from a JSON array, posting the action, data source and type', async () => {
        server(answer(200, '[{"bizId":"snap-1","name":"Mine","snapshot":{}}]'));
        await expect(SnapshotService.getSnapshots(LIST)).resolves.toEqual([{ bizId: 'snap-1', name: 'Mine', snapshot: {} }]);
        expect(requests).toEqual([{ url: 'smartsnap', form: { a: 'L', d: 'kitchensink_ListAttributes', t: 'vue' } }]);
    });

    it('creates a snapshot, answering its bizId', async () => {
        server(answer(200, '{"bizId":"snap-2"}'));
        await expect(SnapshotService.createSnapshot(CREATE)).resolves.toEqual({ bizId: 'snap-2' });
        expect(requests[0].form).toEqual({ a: 'N', n: 'Mine', d: 'kitchensink_ListAttributes', s: '{"filters":{}}', t: 'vue' });
    });

    it('updates and deletes with an empty body', async () => {
        server(answer(200, ''), answer(204, '  '));
        await expect(SnapshotService.updateSnapshot(UPDATE)).resolves.toBe(true);
        await expect(SnapshotService.deleteSnapshot(DELETE)).resolves.toBe(true);
        expect(requests.map((r) => r.form)).toEqual([{ a: 'U', s: '{"filters":{}}', i: 'snap-1', t: 'vue' }, { a: 'D', i: 'snap-1' }]);
    });
});

describe("a failure script from the server fails with the server's markup, and its text as the message", () => {
    it('decodes the literal as JavaScript does (OWASP.escapeJsString), keeping the markup for the user', async () => {
        // what the servlet writes for "It's \"quoted\"" and a list, a link and an ampersand, already sanitised
        server(answer(200, "isc.warn('The Snapshot operation was unsuccessful<br\\/><ul><li>It&#39;s &#34;quoted&#34;" +
                            "<br \\/><b>bold<\\/b> \\x26amp; <a href=\\\"https:\\/\\/example.com\\\" rel=\\\"nofollow\\\">link<\\/a>" +
                            " \\'\\\\ \\u2028<\\/li><\\/ul>');"));
        const e = await failure(SnapshotService.updateSnapshot(UPDATE));
        expect(e).toBeInstanceOf(SnapshotError);
        expect(e.html).toBe('The Snapshot operation was unsuccessful<br/><ul><li>It&#39;s &#34;quoted&#34;<br /><b>bold</b> ' +
                            '&amp; <a href="https://example.com" rel="nofollow">link</a> \'\\ \u2028</li></ul>');
        expect(e.message).toBe('The Snapshot operation was unsuccessful\nIt\'s "quoted"\nbold & link \'\\');
    });

    it('decodes the generic message written by OWASP.escapeJsStringWithHtmlFormatting', async () => {
        server(answer(200, "isc.warn('The Snapshot operation was unsuccessful. isn\\'t \\\\ here');"));
        const e = await failure(SnapshotService.updateSnapshot(UPDATE));
        expect(e.html).toBe("The Snapshot operation was unsuccessful. isn't \\ here");
        expect(e.message).toBe("The Snapshot operation was unsuccessful. isn't \\ here");
    });

    it('fails with it whatever the status', async () => {
        server(answer(500, "isc.warn('Refused');"));
        const e = await failure(SnapshotService.deleteSnapshot(DELETE));
        expect(e.message).toBe('Refused');
        expect(e.html).toBe('Refused');
    });

    it.each([
        ['a script that is not a single string literal', "isc.warn('a' + 'b');"],
        ['a double-quoted string', 'isc.warn("Refused");'],
        ['an empty message', "isc.warn('');"],
        ['a message with no text', "isc.warn('<ul><\\/ul>');"],
    ])('gives the generic message, and no markup, for %s', async (_why, body) => {
        server(answer(200, body));
        const e = await failure(SnapshotService.updateSnapshot(UPDATE));
        expect(e.message).toBe('The snapshot could not be updated.');
        expect(e.html).toBeNull();
    });
});

describe('anything else fails with a generic message for the action', () => {
    it.each([
        ['a 403', answer(403, '<html>Forbidden</html>')],
        ['a 500 with an empty body', answer(500, '')],
        ['the sign in page, with a 200, after the session has ended', answer(200, '<html><form action="login"></form></html>')],
        ['a network failure', new TypeError('Failed to fetch')],
    ])('%s', async (_why, response) => {
        server(response, response, response, response, response);
        expect((await failure(SnapshotService.getSnapshots(LIST))).message).toBe('The snapshots could not be loaded.');
        expect((await failure(SnapshotService.createSnapshot(CREATE))).message).toBe('The snapshot could not be saved.');
        expect((await failure(SnapshotService.updateSnapshot(UPDATE))).message).toBe('The snapshot could not be updated.');
        expect((await failure(SnapshotService.deleteSnapshot(DELETE))).message).toBe('The snapshot could not be deleted.');
        expect((await failure(SnapshotService.deleteSnapshot(DELETE))).html).toBeNull();
    });

    it('a list that is not a JSON array, and a create answer with no bizId', async () => {
        server(answer(200, '{"items":[]}'), answer(200, '{"id":"snap-2"}'));
        expect((await failure(SnapshotService.getSnapshots(LIST))).message).toBe('The snapshots could not be loaded.');
        expect((await failure(SnapshotService.createSnapshot(CREATE))).message).toBe('The snapshot could not be saved.');
    });

    it('an update or delete answered with a body', async () => {
        server(answer(200, '[]'));
        expect((await failure(SnapshotService.updateSnapshot(UPDATE))).message).toBe('The snapshot could not be updated.');
    });

    it('keeps a network failure as the cause', async () => {
        const down = new TypeError('Failed to fetch');
        server(down);
        expect((await failure(SnapshotService.getSnapshots(LIST))).cause).toBe(down);
    });
});

describe("the session's CSRF token", () => {
    it('is kept from a response and sent as _csrf with a create, an update and a delete, never with a list', async () => {
        server(answer(200, '[]', { 'X-CSRF-TOKEN': 'token-1' }), answer(200, '{"bizId":"snap-2"}'), answer(200, ''),
                answer(200, ''), answer(200, '[]'));
        await SnapshotService.getSnapshots(LIST);
        await SnapshotService.createSnapshot(CREATE);
        await SnapshotService.updateSnapshot(UPDATE);
        await SnapshotService.deleteSnapshot(DELETE);
        await SnapshotService.getSnapshots(LIST);
        expect(requests.map((r) => r.form._csrf)).toEqual([undefined, 'token-1', 'token-1', 'token-1', undefined]);
    });

    it("is taken from a failure's response too, and kept when a response has none", async () => {
        server(answer(200, '[]', { 'X-CSRF-TOKEN': 'token-1' }), answer(200, "isc.warn('Refused');", { 'x-csrf-token': 'token-2' }),
                answer(403, ''), answer(200, ''));
        await SnapshotService.getSnapshots(LIST);
        await failure(SnapshotService.updateSnapshot(UPDATE));
        await failure(SnapshotService.updateSnapshot(UPDATE));
        await SnapshotService.deleteSnapshot(DELETE);
        expect(requests.map((r) => r.form._csrf)).toEqual([undefined, 'token-1', 'token-2', 'token-2']);
    });

    it('is not sent before any response has given one: the server then refuses the change, which fails as any refusal does', async () => {
        server(answer(200, "isc.warn('The Snapshot operation was unsuccessful. Reference: abc');"));
        const e = await failure(SnapshotService.createSnapshot(CREATE));
        expect(requests[0].form).not.toHaveProperty('_csrf');
        expect(e.message).toBe('The Snapshot operation was unsuccessful. Reference: abc');
    });
});
