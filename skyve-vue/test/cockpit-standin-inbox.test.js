// @vitest-environment jsdom
// The dev page's stand-in (src/cockpit/standin.js) answers the inbox calls as CockpitServlet does (plan_c3 "The
// /cockpit calls"): GET inbox and GET inbox/items in the server's shapes, the same checks in the same order and the
// same statuses, a failing provider as failed, more found by asking for one extra and capped at offset 1,000, counts'
// inbox cached until inboxChanged or a GET inbox, and no inbox POST. Loaded fresh for each test, with its own seed.
import { beforeEach, describe, expect, it, vi } from 'vitest';

const BAD_PAGE = 'The page asked for is not valid.';
const NO_SUCH_INBOX = 'That list was not found.';
let standIn;
let changed;

/** Calls the stand-in as the panel would. */
async function call(method, path, body, token = standIn.server.token) {
    const headers = (body === undefined) ? {} : { 'Content-Type': 'application/json', 'X-CSRF-TOKEN': token };
    const response = await fetch(`/skyve/cockpit/${path}`, { method, headers, body: (body === undefined) ? undefined : JSON.stringify(body) });
    const text = await response.text();
    return { status: response.status, json: text ? JSON.parse(text) : undefined };
}

const get = (path) => call('GET', path);
const items = (provider, query = '') => get(`inbox/items?provider=${encodeURIComponent(provider)}${query}`);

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

describe('GET inbox', () => {
    it('answers a group for each provider, in registration order, a failing one failed with a count of 0', async () => {
        expect(await get('inbox')).toEqual({ status: 200, json: { groups: [
            { provider: 'Timesheets to approve', title: 'Timesheets to approve', count: 25, failed: false },
            { provider: 'Purchase orders', title: 'Purchase orders', count: 3, failed: false },
            { provider: 'Flow tasks', title: 'Flow tasks', count: 0, failed: true }
        ] } });
    });

    it('answers no groups once every provider has gone', async () => {
        for (const name of ['Timesheets to approve', 'Purchase orders', 'Flow tasks']) {
            standIn.removeProvider(name);
        }
        expect((await get('inbox')).json).toEqual({ groups: [] });
        expect((await get('counts')).json.inbox).toBe(0);
    });
});

describe('the counts\' inbox', () => {
    it('is the sum of the providers that do not fail, and is not cached while one fails', async () => {
        expect((await get('counts')).json.inbox).toBe(28);
        standIn.server.providers[1].items.pop();
        expect((await get('counts')).json.inbox).toBe(27);
        await get('inbox');
        expect(standIn.server.inboxCount).toBeNull();
        standIn.server.providers[1].items.pop();
        expect((await get('counts')).json.inbox).toBe(26);
    });

    it('is cached, when no provider fails, until GET inbox or inboxChanged', async () => {
        standIn.server.providers[2].fails = false;
        standIn.server.inboxCount = null;
        standIn.server.providers[2].items = [];
        expect((await get('counts')).json.inbox).toBe(28);
        // a change with no inboxChanged: the cached count stays, as the server's does
        standIn.server.providers[1].items.pop();
        expect((await get('counts')).json.inbox).toBe(28);
        // opening the tab asks every provider and replaces the cache
        await get('inbox');
        expect((await get('counts')).json.inbox).toBe(27);
        standIn.addInboxItems(2);
        expect((await get('counts')).json.inbox).toBe(29);
    });

    it('pushes inbox, with no content, from inboxChanged', async () => {
        standIn.inboxArrives();
        await vi.waitFor(() => expect(changed).toHaveBeenCalledWith({ type: 'c', what: 'inbox', spread: 10 }));
        expect((await items('Purchase orders')).json.items[0].title).toMatch(/^Purchase order PO-/);
    });
});

describe('GET inbox/items', () => {
    it('answers a page from offset, at most limit, with more when the provider has another', async () => {
        const first = await items('Timesheets to approve');
        expect(first.status).toBe(200);
        expect(first.json.items).toHaveLength(20);
        expect(first.json).toMatchObject({ more: true, failed: false });
        const rest = await items('Timesheets to approve', '&offset=20&limit=20');
        expect(rest.json.items).toHaveLength(5);
        expect(rest.json.more).toBe(false);
        // pages without gaps or repeats
        const all = [...first.json.items, ...rest.json.items].map((i) => i.id);
        expect(new Set(all).size).toBe(25);
        expect((await items('Timesheets to approve', '&offset=0&limit=25')).json.more).toBe(false);
        expect((await items('Timesheets to approve', '&offset=0&limit=24')).json.more).toBe(true);
    });

    it('answers items in the server\'s shape: every key present, null for what is absent, links of the three kinds', async () => {
        const all = (await items('Timesheets to approve', '&limit=100')).json.items;
        for (const item of all) {
            expect(Object.keys(item)).toEqual(['id', 'title', 'subtitle', 'due', 'link']);
            if (item.link) {
                expect(Object.keys(item.link)).toEqual(['module', 'document', 'query', 'bizId', 'defaultQuery', 'href', 'access']);
            }
            if (item.due) {
                expect(item.due).toMatch(/^\d{4}-\d{2}-\d{2}T\d{2}:\d{2}:\d{2}(\.\d{3})?Z$/);
            }
        }
        const byId = Object.fromEntries(all.map((i) => [i.id, i]));
        expect(byId['ts-overdue-1'].link).toEqual({ module: 'time', document: 'Timesheet', query: null, bizId: 'ts1', defaultQuery: null, href: '?a=e&m=time&d=Timesheet&i=ts1', access: 'here' });
        expect(byId['ts-markup'].link).toEqual({ module: 'admin', document: 'Contact', query: null, bizId: null, defaultQuery: 'qContacts', href: '?a=l&m=admin&q=qContacts', access: 'here' });
        expect(byId['ts-overdue-3'].link).toEqual({ module: 'admin', document: null, query: 'qTags', bizId: null, defaultQuery: null, href: '?a=l&m=admin&q=qTags', access: 'elsewhere' });
        expect(byId['ts-nowhere'].link).toMatchObject({ module: 'payroll', document: 'Payroll', access: 'nowhere' });
        expect(byId['ts-no-link'].link).toBeNull();
        expect(byId['ts-no-due']).toMatchObject({ subtitle: null, due: null });
        expect(byId['ts-markup'].title).toContain('<img');
        // the first three are overdue, the rest not
        const overdue = all.map((i) => Boolean(i.due) && (Date.parse(i.due) < Date.now()));
        expect(overdue.slice(0, 4)).toEqual([true, true, true, false]);
        expect(overdue.slice(3).some(Boolean)).toBe(false);
    });

    it('drops an item with a blank id or title from its page, which can then be short and still have more', async () => {
        standIn.blankItems();
        await vi.waitFor(() => expect(changed).toHaveBeenCalledWith({ type: 'c', what: 'inbox', spread: 10 }));
        const first = (await items('Timesheets to approve')).json;
        expect(first.items).toHaveLength(18);
        expect(first.more).toBe(true);
        expect(first.items.every((i) => i.title.trim())).toBe(true);
        // the next page starts at 20, the last offset plus its limit
        const next = (await items('Timesheets to approve', '&offset=20&limit=20')).json;
        expect(next.items.map((i) => i.title)).toEqual(['Timesheet 21 to approve', 'Timesheet 22 to approve', 'Timesheet 23 to approve',
            'Timesheet 24 to approve', 'Timesheet 25 to approve']);
        expect(next.more).toBe(false);
        // the count is the provider's, blank items included, as the server's is
        expect((await get('inbox')).json.groups[0].count).toBe(25);
    });

    it('drops an item whose id is longer than a bizId (36 characters)', async () => {
        const orders = standIn.server.providers[1].items;
        orders[0].id = 'x'.repeat(37);
        orders[1].id = 'y'.repeat(36);
        expect((await items('Purchase orders')).json.items.map((i) => i.id)).toEqual(['y'.repeat(36), 'po3']);
    });

    it('answers a failing provider as failed, with no items, and still 200', async () => {
        expect(await items('Flow tasks')).toEqual({ status: 200, json: { items: [], more: false, failed: true } });
        standIn.failProvider('Purchase orders');
        expect((await items('Purchase orders')).json).toEqual({ items: [], more: false, failed: true });
        expect((await get('inbox')).json.groups[1]).toEqual({ provider: 'Purchase orders', title: 'Purchase orders', count: 0, failed: true });
    });

    it('answers 404 for a provider that is not registered, or has gone', async () => {
        expectError(await items('Nobody'), 404, NO_SUCH_INBOX);
        standIn.removeProvider('Purchase orders');
        expectError(await items('Purchase orders'), 404, NO_SUCH_INBOX);
    });

    it.each([
        ['no provider', 'inbox/items'],
        ['a blank provider', 'inbox/items?provider=%20'],
        ['an offset that is not a number', 'inbox/items?provider=Purchase%20orders&offset=x'],
        ['a negative offset', 'inbox/items?provider=Purchase%20orders&offset=-1'],
        ['an offset past 1,000', 'inbox/items?provider=Purchase%20orders&offset=1001'],
        ['a fractional offset', 'inbox/items?provider=Purchase%20orders&offset=1.5'],
        ['a limit below 1', 'inbox/items?provider=Purchase%20orders&limit=0'],
        ['a limit that is not a number', 'inbox/items?provider=Purchase%20orders&limit=ten'],
        // the page is checked before the provider is looked up
        ['a bad offset for an unknown provider', 'inbox/items?provider=Nobody&offset=-1']
    ])('answers 400 for %s', async (what, path) => {
        expectError(await get(path), 400, BAD_PAGE);
    });

    it('takes an offset of 1,000, and cuts a limit to 100', async () => {
        standIn.addInboxItems(1100);
        const last = await items('Timesheets to approve', '&offset=1000&limit=20');
        expect(last.status).toBe(200);
        expect(last.json.items).toHaveLength(20);
        // the provider has more, but no offset past 1,000 can be asked for
        expect(last.json.more).toBe(false);
        expect((await items('Timesheets to approve', '&offset=980&limit=20')).json.more).toBe(true);
        expect((await items('Timesheets to approve', '&limit=500')).json.items).toHaveLength(100);
    });
});

describe('the inbox calls', () => {
    it('take no POST: one is refused without the token, and is no such call with it', async () => {
        expect((await call('POST', 'inbox', {}, 'wrong')).status).toBe(403);
        expectError(await call('POST', 'inbox', {}), 404, 'There is no such cockpit call.');
        expectError(await call('POST', 'inbox/items?provider=Flow%20tasks', {}), 404, 'There is no such cockpit call.');
        expect(changed).not.toHaveBeenCalled();
    });

    it('change the inbox from the dev page\'s controls: empty, and seeded again', async () => {
        standIn.emptyInbox();
        expect((await get('inbox')).json.groups.map((g) => [g.count, g.failed])).toEqual([[0, false], [0, false], [0, false]]);
        standIn.reseedInbox();
        expect((await get('counts')).json.inbox).toBe(28);
        await vi.waitFor(() => expect(changed).toHaveBeenCalledTimes(2));
    });
});
