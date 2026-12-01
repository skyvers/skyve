// @vitest-environment jsdom
// The dev page's stand-in (src/cockpit/standin.js) answers as CockpitServlet and DefaultCockpit do, whose H2 test
// (CockpitServletH2Test) these tests follow: the same calls, statuses, bodies and order of checks. The stand-in is
// loaded fresh for each test, so it starts with its own seed.
import { beforeEach, describe, expect, it, vi } from 'vitest';

const HOUR = 3600000;
const BAD_PAGE = 'The page asked for is not valid.';
let standIn;
let changed;

/** An ISO time the given milliseconds from now. */
const at = (ms) => new Date(Date.now() + ms).toISOString();

/** Calls the stand-in as the panel would: JSON POSTs with the session's token, unless told otherwise. */
async function call(method, path, body, { token = standIn.server.token, contentType = 'application/json' } = {}) {
    const headers = {};
    if (body !== undefined) {
        headers['Content-Type'] = contentType;
        headers['X-CSRF-TOKEN'] = token;
    }
    const response = await fetch(`/skyve/cockpit/${path}`, { method, headers, body: (typeof body === 'string') ? body : JSON.stringify(body) });
    const text = await response.text();
    return { status: response.status, headers: response.headers, text, json: text ? JSON.parse(text) : undefined };
}

const get = (path) => call('GET', path);
const post = (path, body) => call('POST', path, body);

/** Expects a refusal: the status and the server's message. */
function expectError(result, status, message) {
    expect(result.status).toBe(status);
    expect(result.json).toEqual({ error: message });
}

beforeEach(async () => {
    vi.resetModules();
    changed = vi.fn();
    window.SKYVE = { cockpit: { changed } };
    await import('../src/cockpit/standin.js');
    standIn = window.cockpitStandIn;
});

describe('every call', () => {
    it('answers only GET and POST: any other method is 405 with Allow, an unknown call 404', async () => {
        const put = await call('PUT', 'counts');
        expectError(put, 405, 'There is no such cockpit call.');
        expect(put.headers.get('Allow')).toBe('GET, POST');
        expectError(await get('nothing'), 404, 'There is no such cockpit call.');
        expectError(await post('notifications/n1/nothing', {}), 404, 'There is no such cockpit call.');
        expectError(await get('notifications/read'), 404, 'There is no such cockpit call.');
        expectError(await post('counts', {}), 404, 'There is no such cockpit call.');
    });

    it('carries the session token and Cache-control on every answer but the strings, errors included', async () => {
        const answers = [await get('counts'), await get('nothing'), await call('PUT', 'counts'), await post('reminders', {}),
            await call('POST', 'notifications/read', {}, { token: 'wrong' })];
        for (const result of answers) {
            expect(result.headers.get('X-CSRF-TOKEN')).toBe('csrf-1');
            expect(result.headers.get('Cache-control')).toBe('private,no-cache,no-store');
        }
    });

    it('answers strings with no token, to be kept when v is the current hash and not otherwise', async () => {
        const kept = await get('strings?v=dev');
        expect(kept.status).toBe(200);
        expect(kept.json.strings['cockpit.title']).toBe('Cockpit');
        expect(kept.headers.get('Cache-Control')).toBe('private, max-age=31536000, immutable');
        for (const path of ['strings', 'strings?v=old']) {
            const current = await get(path);
            expect(current.json).toEqual(kept.json);
            expect(current.headers.get('Cache-Control')).toBe('private,no-cache,no-store');
            expect(current.headers.has('X-CSRF-TOKEN')).toBe(false);
        }
        expect(kept.headers.has('X-CSRF-TOKEN')).toBe(false);
    });

    it('refuses a POST without the session token first, whatever else is wrong with it', async () => {
        for (const token of [null, 'wrong', '']) {
            expectError(await call('POST', 'notifications/nothing', '{}', { token, contentType: 'text/plain' }), 403,
                'The page is out of date. Reload it and try again.');
        }
        expect((await get('counts')).json.activity).toBe(3);
        expect(changed).not.toHaveBeenCalled();
    });

    it('refuses a POST that is not JSON (415), or is over 64 KB (413), once the token is right', async () => {
        expectError(await call('POST', 'notifications/read', '{}', { contentType: 'text/plain' }), 415, 'The cockpit takes JSON.');
        expectError(await call('POST', 'nothing', '{}', { contentType: '' }), 415, 'The cockpit takes JSON.');
        expect((await call('POST', 'notifications/read', '{}', { contentType: 'Application/JSON; charset=UTF-8' })).status).toBe(200);
        const large = JSON.stringify({ due: at(HOUR), text: 'x'.repeat(70000) });
        expectError(await post('reminders', large), 413, 'The request is too large.');
    });

    it('answers the counts with all three numbers: messages from the seeded threads\' counters, the muted one left out', async () => {
        // the direct thread's 2, the channel's 1 and the long thread's 4; not the muted channel's 3; the inbox's 25
        // timesheets and 3 purchase orders (Flow tasks fails, so adds nothing)
        expect((await get('counts')).json).toEqual({ activity: 3, messages: 7, inbox: 28 });
    });
});

describe('notifications', () => {
    it('answers 20 by default, at most 100, and an empty parameter as none', async () => {
        const byDefault = (await get('notifications')).json;
        expect(byDefault.items).toHaveLength(20);
        expect(byDefault.more).toBe(true);
        expect((await get('notifications?limit=')).json.items).toHaveLength(20);
        expect((await get('notifications?limit=1000')).json.items).toHaveLength(45);
        expect((await get('notifications?limit=+5')).json.items).toHaveLength(5);
    });

    it('refuses a limit that is not a whole number or is under 1', async () => {
        for (const limit of ['many', '0', '-1', '1.5', '10abc', '99999999999']) {
            expectError(await get(`notifications?limit=${limit}`), 400, BAD_PAGE);
        }
    });

    it('refuses a before that is not a time in range, a before or beforeId without the other, and a long beforeId', async () => {
        const tooFar = new Date(Date.now() + (11 * 365 * 24 * HOUR)).toISOString();
        for (const before of ['yesterday', '2026-11-27', '2026-11-27T09:00:00', '2026-02-30T09:00:00Z', '2026-11-27T24:00:00Z',
            '1969-12-31T23:59:59Z', '9999-12-31T23:59:59Z', '+999999999-12-31T23:59:59Z', '12026-01-01T00:00:00Z',
            '2026-11-27T09:00:00+0100', tooFar]) {
            expectError(await get(`notifications?before=${encodeURIComponent(before)}&beforeId=n1`), 400, BAD_PAGE);
        }
        const created = encodeURIComponent(at(-HOUR));
        expectError(await get(`notifications?before=${created}`), 400, BAD_PAGE);
        expectError(await get('notifications?beforeId=n1'), 400, BAD_PAGE);
        expectError(await get(`notifications?before=${created}&beforeId=`), 400, BAD_PAGE);
        expectError(await get('notifications?before=&beforeId=n1'), 400, BAD_PAGE);
        expectError(await get(`notifications?before=${created}&beforeId=${'x'.repeat(37)}`), 400, BAD_PAGE);
        expect((await get(`notifications?before=${created}&beforeId=${'x'.repeat(36)}`)).status).toBe(200);
        expect((await get('notifications?before=&beforeId=')).status).toBe(200);
    });

    it('answers those after the last shown, with any offset, newest first', async () => {
        const second = (await get('notifications?limit=2')).json.items[1];
        // the same instant, written with an offset
        const offset = `${new Date(Date.parse(second.created) + (10 * HOUR)).toISOString().slice(0, 23)}+10:00`;
        const page = (await get(`notifications?before=${encodeURIComponent(offset)}&beforeId=${second.id}&limit=100`)).json.items;
        expect(page).toHaveLength(43);
        expect(page.map((n) => n.id)).not.toContain(second.id);
        expect(page.map((n) => n.created)).toEqual([...page.map((n) => n.created)].sort().reverse());
        expect(page[0].created < second.created).toBe(true);
    });

    it('orders equal created times by id, descending, and pages across them without a skip or a repeat', async () => {
        const created = at(-HOUR);
        for (const id of ['n900', 'n901', 'n902', 'n903', 'n904']) {
            standIn.server.notifications.push({ id, kind: 'system', title: id, text: null, link: null, from: null, created, read: null });
        }
        const shown = [];
        let last = null;
        let more = true;
        while (more) {
            const query = last ? `before=${encodeURIComponent(last.created)}&beforeId=${last.id}&limit=2` : 'limit=2';
            const page = (await get(`notifications?${query}`)).json;
            shown.push(...page.items.map((n) => n.id));
            last = page.items.at(-1);
            more = page.more;
        }
        expect(shown).toHaveLength(50);
        expect(new Set(shown).size).toBe(50);
        const tied = shown.filter((id) => id >= 'n900');
        expect(tied).toEqual(['n904', 'n903', 'n902', 'n901', 'n900']);
        // a page that ends inside the tie goes on with the lower ids only
        const rest = (await get(`notifications?before=${encodeURIComponent(created)}&beforeId=n902&limit=3`)).json.items;
        expect(rest.slice(0, 2).map((n) => n.id)).toEqual(['n901', 'n900']);
    });

    it('marks all read with 200 {} and pushes, even when none is unread', async () => {
        const first = await post('notifications/read', {});
        expect(first.status).toBe(200);
        expect(first.json).toEqual({});
        expect((await get('counts')).json.activity).toBe(0);
        await post('notifications/read', {});
        await vi.waitFor(() => expect(changed).toHaveBeenCalledTimes(2));
        expect(changed).toHaveBeenCalledWith({ type: 'c', what: 'activity', spread: 10 });
    });

    it('marks one read with 200 {}, again with the same answer, and an unknown one is 404', async () => {
        const unread = standIn.server.notifications.find((n) => !n.read);
        expect((await post(`notifications/${unread.id}/read`, {})).json).toEqual({});
        expect((await post(`notifications/${unread.id}/read`, {})).status).toBe(200);
        expect((await get('counts')).json.activity).toBe(2);
        changed.mockClear();
        expectError(await post('notifications/nope/read', {}), 404, 'That notification no longer exists.');
        await new Promise((resolve) => setTimeout(resolve, 5));
        expect(changed).not.toHaveBeenCalled();
    });
});

describe('reminders', () => {
    it('lists the unfired, due first', async () => {
        const { items } = (await get('reminders')).json;
        expect(items.map((r) => r.text)).toEqual(['Call the bank', 'Chase the invoice']);
        expect(Object.keys(items[0]).sort()).toEqual(['about', 'due', 'fired', 'id', 'text']);
    });

    it('creates one, trimming its text and answering its due in UTC', async () => {
        const result = await post('reminders', { due: '2030-01-01T10:00:00+10:00', text: '  Chase it  ', about: { module: ' admin ', document: 'Contact', bizId: 'c1' } });
        expect(result.status).toBe(200);
        expect(result.json).toMatchObject({ due: '2030-01-01T00:00:00Z', text: 'Chase it', about: { module: 'admin', document: 'Contact', bizId: 'c1', bizKey: null }, fired: null });
        expect((await get('reminders')).json.items).toHaveLength(3);
        await vi.waitFor(() => expect(changed).toHaveBeenCalled());
    });

    it('refuses a due time that is not in the future (decision 64), allows one nine years ahead, but not eleven', async () => {
        expectError(await post('reminders', { due: at(-HOUR), text: 'Late' }), 400, 'A reminder must be due in the future.');
        expectError(await post('reminders', { due: '1970-01-01T00:00:00Z', text: 'Epoch' }), 400, 'A reminder must be due in the future.');
        expect((await post('reminders', { due: at(9 * 365 * 24 * HOUR), text: 'Far' })).status).toBe(200);
        expectError(await post('reminders', { due: at(11 * 365 * 24 * HOUR), text: 'Too far' }), 400, 'A reminder can be due at most 10 years ahead.');
        expectError(await post('reminders', { due: '+999999999-12-31T23:59:59Z', text: 'Too far' }), 400, 'A reminder can be due at most 10 years ahead.');
    });

    it('checks in the server\'s order and changes nothing when it refuses', async () => {
        const due = at(HOUR);
        expectError(await post('reminders', { text: 'No due' }), 400, 'A reminder needs a due time.');
        expectError(await post('reminders', { due: 'tomorrow', text: 'Bad due' }), 400, 'A reminder needs a due time.');
        expectError(await post('reminders', { due: '1969-12-31T23:59:59Z', text: 'Old' }), 400, 'A reminder needs a due time.');
        expectError(await post('reminders', { due, text: '  ' }), 400, 'A reminder needs text.');
        expectError(await post('reminders', { due, text: 3 }), 400, 'A reminder needs text.');
        for (const body of ['[1,2]', 'not json', 'null', '']) {
            expectError(await post('reminders', body), 400, 'The request is not valid.');
        }
        const invalid = 'The request is not valid.';
        expectError(await post('reminders', { id: 3, due, text: 'Bad id' }), 400, invalid);
        expectError(await post('reminders', { id: 'x'.repeat(37), due, text: 'Long id' }), 400, invalid);
        expectError(await post('reminders', { due, text: 'About', about: 'admin.Contact' }), 400, invalid);
        expectError(await post('reminders', { due, text: 'About', about: { module: 'admin' } }), 400, invalid);
        expectError(await post('reminders', { due, text: 'About', about: { module: 'admin', document: 'Contact', bizId: 'x'.repeat(37) } }), 400, invalid);
        expectError(await post('reminders', { due, text: 'About', about: [] }), 400, invalid);
        // unknown ids are 404, but only after everything else is valid
        expectError(await post('reminders', { id: 'nope', due, text: 'Unknown' }), 404, 'That reminder no longer exists.');
        expectError(await post('reminders', { id: 'nope', due: 'bad', text: 'Unknown' }), 400, 'A reminder needs a due time.');
        expect((await get('reminders')).json.items).toHaveLength(2);
    });

    it('cuts text, module, document and bizKey to the document\'s lengths, ending in an ellipsis', async () => {
        const { json } = await post('reminders', { due: at(HOUR), text: 'x'.repeat(600), about: { module: 'm'.repeat(200), document: 'd'.repeat(200), bizId: 'c1', bizKey: 'k'.repeat(2000) } });
        expect(json.text).toBe(`${'x'.repeat(499)}…`);
        expect(json.about.module).toBe(`${'m'.repeat(127)}…`);
        expect(json.about.document).toBe(`${'d'.repeat(127)}…`);
        expect(json.about.bizKey).toBe(`${'k'.repeat(1023)}…`);
        expect((await post('reminders', { due: at(HOUR), text: 'x'.repeat(500) })).json.text).toBe('x'.repeat(500));
    });

    it('updates an unfired one, replacing about; a fired one is 404 like an unknown one; a past due is refused', async () => {
        const inTheFuture = 'A reminder must be due in the future.';
        const unfired = standIn.server.reminders.find((r) => !r.fired);
        const fired = standIn.server.reminders.find((r) => r.fired);
        expectError(await post('reminders', { id: unfired.id, due: at(-HOUR), text: 'Moved back' }), 400, inTheFuture);
        // decision 64: a fired reminder has left the list and cannot be updated (or re-armed)
        expectError(await post('reminders', { id: fired.id, due: at(HOUR), text: 'Again' }), 404, 'That reminder no longer exists.');
        expect(fired.fired).not.toBeNull();
        const updated = await post('reminders', { id: unfired.id, due: at(HOUR), text: 'Again', about: null });
        expect(updated.json).toMatchObject({ id: unfired.id, text: 'Again', about: null, fired: null });
        expect((await get('reminders')).json.items).toHaveLength(2);
    });

    it('lets the unfired reminders plus the reminder notifications of the last 24 hours come to 200 and no more', async () => {
        const tooMany = 'You have 200 reminders, counting those that fired in the last 24 hours. Delete one, or wait, before adding another.';
        const first = standIn.server.reminders.find((r) => !r.fired);
        const fired = standIn.server.reminders.find((r) => r.fired);
        // the seed's reminder notification was created two hours ago, inside the window, so it counts
        const since = () => Date.now() - (24 * HOUR);
        const counted = () => standIn.server.reminders.filter((r) => !r.fired).length +
            standIn.server.notifications.filter((n) => (n.kind === 'reminder') && (Date.parse(n.created) >= since())).length;
        expect(counted()).toBe(3);
        while (counted() < 200) {
            standIn.server.reminders.push({ id: `rx${standIn.server.reminders.length}`, due: at(HOUR), text: 'Filler', about: null, fired: null });
        }
        expectError(await post('reminders', { due: at(HOUR), text: '201st' }), 400, tooMany);
        const reminderNotification = standIn.server.notifications.find((n) => n.kind === 'reminder');
        expectError(await post(`notifications/${reminderNotification.id}/remind`, { due: at(HOUR) }), 400, tooMany);
        // an update does not count the reminder itself
        expect((await post('reminders', { id: first.id, due: at(HOUR), text: 'Updated' })).status).toBe(200);
        // deleting the fired reminder frees no place: its notification still counts
        expect((await post(`reminders/${fired.id}/delete`, {})).status).toBe(200);
        expectError(await post('reminders', { due: at(HOUR), text: 'Still full' }), 400, tooMany);
        // a reminder notification a minute older than 24 hours no longer counts: there is room for one more
        reminderNotification.created = new Date(Date.now() - (24 * HOUR) - 60000).toISOString();
        expect((await post('reminders', { due: at(HOUR), text: 'Room again' })).status).toBe(200);
        expectError(await post('reminders', { due: at(HOUR), text: 'Full again' }), 400, tooMany);
    });

    it('deletes one, fired or not, with 200 {} and a push; an unknown one is 404', async () => {
        const fired = standIn.server.reminders.find((r) => r.fired);
        const deleted = await post(`reminders/${fired.id}/delete`, {});
        expect(deleted.status).toBe(200);
        expect(deleted.json).toEqual({});
        expect(standIn.server.reminders.some((r) => r.id === fired.id)).toBe(false);
        await vi.waitFor(() => expect(changed).toHaveBeenCalledTimes(1));
        expectError(await post(`reminders/${fired.id}/delete`, {}), 404, 'That reminder no longer exists.');
        expectError(await post('reminders/nope/delete', {}), 404, 'That reminder no longer exists.');
        expect((await get('reminders')).json.items).toHaveLength(2);
    });
});

describe('remind me again', () => {
    const remind = (id, body) => post(`notifications/${id}/remind`, body);
    const reminderNotification = () => standIn.server.notifications.find((n) => n.kind === 'reminder');

    it('makes a reminder from the notification, marks it read, and may do it again', async () => {
        const notification = reminderNotification();
        const due = at(HOUR);
        const first = await remind(notification.id, { due });
        expect(first.status).toBe(200);
        expect(first.json).toMatchObject({ due, text: notification.title, fired: null,
            about: { ...notification.link, bizKey: notification.text } });
        expect(notification.read).not.toBeNull();
        expect((await remind(notification.id, { due })).status).toBe(200);
        expect((await get('reminders')).json.items.filter((r) => r.text === notification.title)).toHaveLength(2);
        await vi.waitFor(() => expect(changed).toHaveBeenCalledTimes(2));
    });

    it('is about nothing for a notification with no record link', async () => {
        const notification = reminderNotification();
        notification.link = null;
        const result = await remind(notification.id, { due: at(HOUR) });
        expect(result.json.about).toBeNull();
        notification.link = { thread: 't1' };
        expect((await remind(notification.id, { due: at(HOUR) })).json.about).toBeNull();
    });

    it('checks the due time first, then the notification, its kind and the future, and changes nothing', async () => {
        const notification = reminderNotification();
        const other = standIn.server.notifications.find((n) => n.kind === 'system');
        expectError(await remind(notification.id, {}), 400, 'A reminder needs a due time.');
        expectError(await remind(notification.id, { due: 'soon' }), 400, 'A reminder needs a due time.');
        expectError(await remind(notification.id, 'null'), 400, 'A reminder needs a due time.');
        expectError(await remind('nope', {}), 400, 'A reminder needs a due time.');
        expectError(await remind(notification.id, { due: at(11 * 365 * 24 * HOUR) }), 400, 'A reminder can be due at most 10 years ahead.');
        expectError(await remind('nope', { due: at(HOUR) }), 404, 'That notification no longer exists.');
        expectError(await remind(other.id, { due: at(HOUR) }), 400, 'Only a reminder can remind you again.');
        expectError(await remind(notification.id, { due: at(-1000) }), 400, 'A reminder must be due in the future.');
        expect(notification.read).toBeNull();
        expect((await get('reminders')).json.items).toHaveLength(2);
        expect((await get('counts')).json.activity).toBe(3);
    });
});
