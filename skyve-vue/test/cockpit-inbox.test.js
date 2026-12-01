// @vitest-environment jsdom
// The Inbox tab's data, src/cockpit/inbox.js, and its push routing in the entry (src/cockpit.js): the groups fetched
// fresh, the inbox count from their sum, each shown group's items fetched in parallel on a queue of its own, the
// refresh that keeps the pages "Show more" loaded, items once each by id, a failed or removed provider caught in its
// own group (no banner), the panel's error rule for the groups fetch itself, links followed only through the two
// events or a checked href, and changed() asking for the counts only when the Inbox tab is not what shows them.
// fetch is stubbed with a small server of providers, as CockpitServlet answers GET inbox and GET inbox/items.
import { afterEach, beforeAll, beforeEach, describe, expect, it, vi } from 'vitest';
import { ENGLISH } from '../src/cockpit/strings.js';
import { answer, held } from './support/server.js';
import { OPTIONS, panelCode, stringsAnswer, warmPanel } from './support/mount.js';

let state;
let inbox;
let requests;
/** The providers: name to {items, fails}, in registration order. */
let providers;
/**
 * Answers given in place of the server's, by "path?query", each used once (a list taken in turn): a Response, a held
 * answer or an Error.
 */
let overrides;
/** The inbox count that the server's counts answer. */
let inboxCount;

/** An item as the server sends it, linking to a timesheet record. */
function item(id, extra = {}) {
    return { id, title: `Title ${id}`, subtitle: null, due: null,
        link: { module: 'time', document: 'Timesheet', query: null, bizId: id, href: `?a=e&m=time&d=Timesheet&i=${id}` }, ...extra };
}

/** n items, i1 to in (prefixed). */
const many = (prefix, n) => Array.from({ length: n }, (_, i) => item(`${prefix}${i + 1}`));

/** What the server answers for a GET: the inbox calls from the providers, and the counts. */
function serverAnswer(path, query) {
    if (path === 'inbox') {
        return answer(200, { groups: [...providers].map(([name, p]) => ({ provider: name, title: `Title of ${name}`, count: p.fails ? 0 : p.items.length, failed: Boolean(p.fails) })) });
    }
    if (path === 'inbox/items') {
        const provider = providers.get(query.get('provider'));
        if (!provider) {
            return answer(404, { error: 'That list was not found.' });
        }
        if (provider.fails) {
            return answer(200, { items: [], more: false, failed: true });
        }
        const offset = Number(query.get('offset'));
        const limit = Number(query.get('limit'));
        const asked = provider.items.slice(offset, offset + limit + 1);
        return answer(200, { items: asked.slice(0, limit), more: (asked.length > limit) && (offset + limit <= 1000), failed: false });
    }
    if (path === 'counts') {
        return answer(200, { activity: 0, messages: 0, inbox: inboxCount });
    }
    return answer(404, { error: 'There is no such cockpit call.' });
}

beforeAll(warmPanel);

beforeEach(async () => {
    vi.resetModules();
    delete window.SKYVE;
    window.innerWidth = 1280;
    ({ state } = await import('../src/cockpit/state.js'));
    state.strings = ENGLISH;
    inbox = await import('../src/cockpit/inbox.js');
    requests = [];
    overrides = {};
    inboxCount = 99;
    providers = new Map([['Timesheets', { items: many('t', 25) }], ['Orders', { items: many('o', 3) }], ['Empty', { items: [] }]]);
    vi.stubGlobal('fetch', vi.fn(async (url) => {
        const { pathname, searchParams, search } = new URL(url, 'http://localhost');
        const path = pathname.substring('/cockpit/'.length);
        if (path === 'strings') {
            return stringsAnswer();
        }
        requests.push(`${path}${search}`);
        const given = overrides[`${path}${search}`];
        const next = Array.isArray(given) ? given.shift() : given;
        if (!Array.isArray(given)) {
            delete overrides[`${path}${search}`];
        }
        if (next instanceof Error) {
            throw next;
        }
        if (next) {
            return next.promise ?? next;
        }
        return serverAnswer(path, searchParams);
    }));
    vi.spyOn(console, 'error').mockImplementation(() => {});
});

afterEach(() => {
    vi.unstubAllGlobals();
    vi.restoreAllMocks();
});

const group = (name) => inbox.inbox.groups.find((g) => g.provider === name);
const ids = (name) => group(name).items.map((i) => i.id);
/** The requests for the Timesheets group's items. */
const timesheets = () => requests.filter((r) => r.includes('provider=Timesheets'));

/** Refreshes the inbox and waits for every shown group's first page. */
async function loaded() {
    await inbox.refreshInbox();
    await vi.waitFor(() => expect(inbox.inbox.groups.filter((g) => (g.count > 0) && !g.failed).every((g) => g.loaded || g.itemsFailed)).toBe(true));
}

describe('the groups', () => {
    it('are fetched in the server\'s order, the inbox count is their sum, and each shown group\'s first page follows', async () => {
        await loaded();
        expect(inbox.inbox.groups.map((g) => [g.provider, g.title, g.count, g.failed])).toEqual([
            ['Timesheets', 'Title of Timesheets', 25, false], ['Orders', 'Title of Orders', 3, false], ['Empty', 'Title of Empty', 0, false]
        ]);
        expect(state.counts.inbox).toBe(28);
        expect(requests[0]).toBe('inbox');
        expect(requests.slice(1).sort()).toEqual(['inbox/items?provider=Orders&offset=0&limit=20', 'inbox/items?provider=Timesheets&offset=0&limit=20']);
        expect(ids('Timesheets')).toEqual(many('t', 20).map((i) => i.id));
        expect(group('Timesheets').more).toBe(true);
        expect(group('Orders').more).toBe(false);
        // a group with nothing waiting is not shown, and its items are not asked for
        expect(inbox.shown(group('Empty'))).toBe(false);
        expect(group('Empty').loaded).toBe(false);
    });

    it('send the provider\'s name encoded, as it was registered', async () => {
        providers = new Map([['Time & money/approvals?', { items: many('x', 1) }]]);
        await loaded();
        expect(requests).toContain('inbox/items?provider=Time%20%26%20money%2Fapprovals%3F&offset=0&limit=20');
        expect(ids('Time & money/approvals?')).toEqual(['x1']);
    });

    it('fetch each group\'s items in parallel, so a slow provider delays only its own group', async () => {
        const slow = held(answer(200, { items: many('t', 20), more: true, failed: false }));
        overrides['inbox/items?provider=Timesheets&offset=0&limit=20'] = slow;
        await inbox.refreshInbox();
        await vi.waitFor(() => expect(group('Orders').loaded).toBe(true));
        expect(group('Timesheets').loaded).toBe(false);
        slow.release();
        await vi.waitFor(() => expect(group('Timesheets').loaded).toBe(true));
    });

    it('count a group the server could not count as nothing, show it, and do not ask for its items', async () => {
        providers.get('Orders').fails = true;
        await loaded();
        expect(group('Orders')).toMatchObject({ failed: true, count: 0, loaded: false });
        expect(inbox.shown(group('Orders'))).toBe(true);
        expect(state.counts.inbox).toBe(25);
        expect(requests.some((r) => r.includes('provider=Orders'))).toBe(false);
        expect(state.error).toBeNull();
    });

    it('show a failed groups fetch in the banner, by the background rule, and keep what was shown', async () => {
        await loaded();
        overrides.inbox = answer(500, { error: 'The server could not do that.' });
        await inbox.refreshInbox();
        expect(state.error).toBe('The server could not do that.');
        expect(state.errorByUser).toBe(false);
        expect(ids('Orders')).toEqual(['o1', 'o2', 'o3']);
        // the next good background fetch clears it
        await inbox.refreshInbox();
        expect(state.error).toBeNull();
    });

    it('take an answer with no groups for the panel\'s own fault: a general message, the detail logged', async () => {
        overrides.inbox = answer(200, {});
        await inbox.refreshInbox();
        expect(state.error).toBe('The server answered something the cockpit did not expect.');
        expect(console.error).toHaveBeenCalledWith('SKYVE.cockpit', new TypeError('GET cockpit/inbox: no groups array'));
        expect(inbox.inbox.loaded).toBe(false);
        expect(inbox.inbox.loading).toBe(false);
    });

    it('are fetched one at a time: refreshes while one runs share one more, which shows the last answer', async () => {
        const first = held(answer(200, { groups: [{ provider: 'Orders', title: 'Old', count: 3, failed: false }] }));
        overrides.inbox = [first];
        const one = inbox.refreshInbox();
        await vi.waitFor(() => expect(requests).toEqual(['inbox']));
        const two = inbox.refreshInbox();
        expect(inbox.refreshInbox()).toBe(two);
        first.release();
        await one;
        await two;
        expect(requests.filter((r) => r === 'inbox')).toHaveLength(2);
        expect(group('Orders').title).toBe('Title of Orders');
    });

    it('drop a provider that has gone from the answer, and start a provider that comes back with nothing held', async () => {
        await loaded();
        const orders = providers.get('Orders');
        providers.delete('Orders');
        await loaded();
        expect(group('Orders')).toBeUndefined();
        providers.set('Orders', orders);
        overrides['inbox/items?provider=Orders&offset=0&limit=20'] = held(answer(200, { items: [], more: false, failed: false }));
        await inbox.refreshInbox();
        expect(group('Orders')).toMatchObject({ items: [], loaded: false });
    });
});

describe('a refresh', () => {
    it('fetches from the start as far as the pages went and replaces the list, keeping the pages "Show more" loaded', async () => {
        providers.get('Timesheets').items = many('t', 45);
        await loaded();
        await inbox.loadMoreItems(group('Timesheets'));
        expect(ids('Timesheets')).toHaveLength(40);
        // t3 is done, and two new items come first
        providers.get('Timesheets').items = [item('n1'), item('n2'), ...many('t', 45).filter((i) => i.id !== 't3')];
        await inbox.refreshInbox();
        await vi.waitFor(() => expect(ids('Timesheets')[0]).toBe('n1'));
        expect(requests).toContain('inbox/items?provider=Timesheets&offset=0&limit=40');
        expect(ids('Timesheets')).toHaveLength(40);
        expect(ids('Timesheets')).not.toContain('t3');
        expect(group('Timesheets').more).toBe(true);
        // and "Show more" goes on from there
        await inbox.loadMoreItems(group('Timesheets'));
        expect(requests.at(-1)).toBe('inbox/items?provider=Timesheets&offset=40&limit=20');
        expect(ids('Timesheets')).toHaveLength(46);
    });

    it('keeps a group\'s object, so that what the tab holds of it (focus included) stays', async () => {
        await loaded();
        const before = group('Timesheets');
        await loaded();
        expect(group('Timesheets')).toBe(before);
    });

    it('fetches pages of at most the server\'s cap as far as the pages went, so that rows past the first 100 stay', async () => {
        providers.get('Timesheets').items = many('t', 130);
        await loaded();
        for (let i = 0; i < 6; i++) {
            await inbox.loadMoreItems(group('Timesheets'));
        }
        expect(ids('Timesheets')).toHaveLength(130);
        requests = [];
        await inbox.refreshInbox();
        await vi.waitFor(() => expect(timesheets()).toEqual(['inbox/items?provider=Timesheets&offset=0&limit=100',
            'inbox/items?provider=Timesheets&offset=100&limit=40']));
        await vi.waitFor(() => expect(ids('Timesheets')).toEqual(many('t', 130).map((i) => i.id)));
        expect(group('Timesheets')).toMatchObject({ next: 140, more: false });
    });

    it('stops at a page that says there are no more', async () => {
        providers.get('Timesheets').items = many('t', 130);
        await loaded();
        for (let i = 0; i < 6; i++) {
            await inbox.loadMoreItems(group('Timesheets'));
        }
        providers.get('Timesheets').items = many('t', 90);
        requests = [];
        await inbox.refreshInbox();
        await vi.waitFor(() => expect(ids('Timesheets')).toHaveLength(90));
        expect(timesheets()).toEqual(['inbox/items?provider=Timesheets&offset=0&limit=100']);
        expect(group('Timesheets')).toMatchObject({ next: 100, more: false });
    });

    it('empties a group that no longer has anything waiting', async () => {
        await loaded();
        providers.get('Orders').items = [];
        await inbox.refreshInbox();
        expect(group('Orders')).toMatchObject({ items: [], loaded: false, count: 0 });
        expect(inbox.shown(group('Orders'))).toBe(false);
    });
});

describe('"Show more"', () => {
    it('fetches the page after the items held and appends it, until the server has no more', async () => {
        await loaded();
        await inbox.loadMoreItems(group('Timesheets'));
        expect(requests.at(-1)).toBe('inbox/items?provider=Timesheets&offset=20&limit=20');
        expect(ids('Timesheets')).toEqual(many('t', 25).map((i) => i.id));
        expect(group('Timesheets').more).toBe(false);
        expect(group('Timesheets').loadingMore).toBe(false);
    });

    it('goes on from the last page\'s offset plus its limit when the server dropped items from a page', async () => {
        // the server drops an item it cannot show (a blank title, say) from its window, and still says there are more
        overrides['inbox/items?provider=Timesheets&offset=0&limit=20'] = answer(200,
            { items: many('t', 20).filter((i) => !['t5', 't9'].includes(i.id)), more: true, failed: false });
        await loaded();
        expect(ids('Timesheets')).toHaveLength(18);
        await inbox.loadMoreItems(group('Timesheets'));
        expect(requests.at(-1)).toBe('inbox/items?provider=Timesheets&offset=20&limit=20');
        expect(ids('Timesheets')).toEqual([...many('t', 25).map((i) => i.id)].filter((id) => !['t5', 't9'].includes(id)));
        // a refresh asks for the same window again
        await inbox.refreshInbox();
        await vi.waitFor(() => expect(timesheets().at(-1)).toBe('inbox/items?provider=Timesheets&offset=0&limit=40'));
    });

    it('shows each item once: one the page holds again replaces the one held, in its place', async () => {
        await loaded();
        overrides['inbox/items?provider=Timesheets&offset=20&limit=20'] = answer(200,
            { items: [item('t20', { title: 'Changed' }), item('t21'), item('t21'), item('t22')], more: false, failed: false });
        await inbox.loadMoreItems(group('Timesheets'));
        expect(ids('Timesheets')).toEqual([...many('t', 22).map((i) => i.id)]);
        expect(group('Timesheets').items[19].title).toBe('Changed');
    });

    it('is one fetch at a time: a second press while one runs does nothing', async () => {
        await loaded();
        const page = held(answer(200, { items: [item('t21')], more: false, failed: false }));
        overrides['inbox/items?provider=Timesheets&offset=20&limit=20'] = page;
        const one = inbox.loadMoreItems(group('Timesheets'));
        await inbox.loadMoreItems(group('Timesheets'));
        page.release();
        await one;
        expect(requests.filter((r) => r.includes('offset=20'))).toHaveLength(1);
    });

    it('waits for a refresh of its group that is running, so the two cannot interleave', async () => {
        await loaded();
        const refreshing = held(answer(200, { items: many('t', 20), more: true, failed: false }));
        overrides['inbox/items?provider=Timesheets&offset=0&limit=20'] = refreshing;
        await inbox.refreshInbox();
        await vi.waitFor(() => expect(timesheets()).toHaveLength(2));
        const more = inbox.loadMoreItems(group('Timesheets'));
        await Promise.resolve();
        expect(timesheets().at(-1)).toBe('inbox/items?provider=Timesheets&offset=0&limit=20');
        refreshing.release();
        await more;
        expect(timesheets().at(-1)).toBe('inbox/items?provider=Timesheets&offset=20&limit=20');
    });

    it('asks for no offset past the server\'s 1,000', async () => {
        await loaded();
        group('Timesheets').next = 1020;
        await inbox.loadMoreItems(group('Timesheets'));
        expect(requests.some((r) => r.includes('offset=1020'))).toBe(false);
        group('Timesheets').next = 1000;
        await inbox.loadMoreItems(group('Timesheets'));
        expect(requests.at(-1)).toBe('inbox/items?provider=Timesheets&offset=1000&limit=20');
    });
});

describe('a group\'s failure', () => {
    it('is a first page that holds nothing and has no more, when the group has items waiting (the server dropped them)', async () => {
        overrides['inbox/items?provider=Orders&offset=0&limit=20'] = answer(200, { items: [], more: false, failed: false });
        await loaded();
        expect(group('Orders')).toMatchObject({ itemsFailed: true, count: 3 });
        expect(state.error).toBeNull();
    });

    it('is not a first page that holds nothing but has more: "Show more" goes on', async () => {
        overrides['inbox/items?provider=Timesheets&offset=0&limit=20'] = answer(200, { items: [], more: true, failed: false });
        await loaded();
        expect(group('Timesheets')).toMatchObject({ itemsFailed: false, loaded: true, more: true, items: [] });
        await inbox.loadMoreItems(group('Timesheets'));
        expect(ids('Timesheets')).toEqual(['t21', 't22', 't23', 't24', 't25']);
    });


    it.each([
        ['the provider failed', answer(200, { items: [], more: false, failed: true })],
        ['the provider has gone (404)', answer(404, { error: 'That list was not found.' })],
        ['a server error', answer(500, { error: 'Boom' })],
        ['no network', new TypeError('Failed to fetch')],
        ['an answer with no items', answer(200, { more: false })]
    ])('fails only that group when %s, with no banner, and the others carry on', async (what, failure) => {
        overrides['inbox/items?provider=Orders&offset=0&limit=20'] = failure;
        await loaded();
        expect(group('Orders').itemsFailed).toBe(true);
        expect(group('Timesheets')).toMatchObject({ loaded: true, itemsFailed: false });
        expect(state.error).toBeNull();
    });

    it('logs only the panel\'s own fault, not the server\'s answer', async () => {
        overrides['inbox/items?provider=Orders&offset=0&limit=20'] = answer(200, { more: false });
        overrides['inbox/items?provider=Timesheets&offset=0&limit=20'] = answer(404, { error: 'That list was not found.' });
        await loaded();
        expect(console.error).toHaveBeenCalledTimes(1);
        expect(console.error).toHaveBeenCalledWith('SKYVE.cockpit', new TypeError('GET cockpit/inbox/items: no items array'));
    });

    it('during "Show more" fails the group, as a user action that leaves no message of its own, and clears the last one', async () => {
        await loaded();
        state.error = 'An earlier message';
        state.errorByUser = true;
        providers.delete('Timesheets');
        await inbox.loadMoreItems(group('Timesheets'));
        expect(group('Timesheets').itemsFailed).toBe(true);
        expect(state.error).toBeNull();
    });

    it('"Try again" fetches that group\'s items again, as far as its pages went, and shows them', async () => {
        await loaded();
        await inbox.loadMoreItems(group('Timesheets'));
        overrides['inbox/items?provider=Timesheets&offset=0&limit=40'] = answer(500, { error: 'Boom' });
        await inbox.refreshInbox();
        await vi.waitFor(() => expect(group('Timesheets').itemsFailed).toBe(true));
        await inbox.retryItems(group('Timesheets'));
        expect(requests.at(-1)).toBe('inbox/items?provider=Timesheets&offset=0&limit=40');
        expect(group('Timesheets')).toMatchObject({ itemsFailed: false, loaded: true });
        expect(ids('Timesheets')).toHaveLength(25);
    });

    it('"Try again" for a provider that has gone (404) asks for the groups again, which drop it', async () => {
        overrides['inbox/items?provider=Orders&offset=0&limit=20'] = answer(404, { error: 'That list was not found.' });
        await loaded();
        expect(group('Orders').itemsFailed).toBe(true);
        providers.delete('Orders');
        requests = [];
        await inbox.retryItems(group('Orders'));
        expect(requests[0]).toBe('inbox');
        expect(requests.filter((r) => r.includes('provider=Orders'))).toEqual([]);
        expect(group('Orders')).toBeUndefined();
    });

    it('"Try again" for a provider that has gone is a user action: a failure of its groups fetch is the user\'s error', async () => {
        overrides['inbox/items?provider=Orders&offset=0&limit=20'] = answer(404, { error: 'That list was not found.' });
        await loaded();
        overrides.inbox = answer(500, { error: 'Boom' });
        await inbox.retryItems(group('Orders'));
        expect(state.error).toBe('Boom');
        expect(state.errorByUser).toBe(true);
    });

    it('"Try again" for a provider that has gone and come back fetches its items as the groups list it again', async () => {
        overrides['inbox/items?provider=Orders&offset=0&limit=20'] = answer(404, { error: 'That list was not found.' });
        await loaded();
        requests = [];
        await inbox.retryItems(group('Orders'));
        expect(requests[0]).toBe('inbox');
        await vi.waitFor(() => expect(ids('Orders')).toEqual(['o1', 'o2', 'o3']));
        expect(group('Orders').itemsFailed).toBe(false);
    });

    it('is cleared by the next refresh that loads the group', async () => {
        overrides['inbox/items?provider=Orders&offset=0&limit=20'] = answer(500, { error: 'Boom' });
        await loaded();
        expect(group('Orders').itemsFailed).toBe(true);
        await inbox.refreshInbox();
        await vi.waitFor(() => expect(group('Orders').itemsFailed).toBe(false));
        expect(ids('Orders')).toEqual(['o1', 'o2', 'o3']);
    });
});

describe('links', () => {
    const list = { module: 'admin', document: 'Contact', query: null, bizId: null, defaultQuery: 'qContacts', href: '?a=l&m=admin&q=Contact' };
    const query = { module: 'admin', document: null, query: 'qTags', bizId: null, defaultQuery: null, href: '?a=l&m=admin&q=qTags' };
    const record = { module: 'admin', document: 'Contact', query: null, bizId: 'c1', defaultQuery: null, href: '?a=e&m=admin&d=Contact&i=c1' };
    let assign;

    beforeEach(async () => {
        (await import('../src/cockpit/server.js')).setContextRoot('/skyve/');
        assign = vi.fn();
        vi.spyOn(window, 'location', 'get').mockReturnValue({ ...window.location, assign });
    });

    it('go to the router URL the server\'s href makes, telling records from lists', () => {
        expect(inbox.linkOf({ link: record })).toEqual({ url: '/skyve/?a=e&m=admin&d=Contact&i=c1', record: true });
        expect(inbox.linkOf({ link: list })).toEqual({ url: '/skyve/?a=l&m=admin&q=Contact', record: false });
        expect(inbox.linkOf({ link: query })).toEqual({ url: '/skyve/?a=l&m=admin&q=qTags', record: false });
    });

    it('take a document\'s list that the href opens by its default query, and no other query', () => {
        const byQuery = { ...list, href: '?a=l&m=admin&q=qContacts' };
        expect(inbox.linkOf({ link: byQuery })).toEqual({ url: '/skyve/?a=l&m=admin&q=qContacts', record: false });
        expect(inbox.linkOf({ link: { ...byQuery, defaultQuery: 'qOther' } })).toBeNull();
        // a query's list is the list of that query alone
        expect(inbox.linkOf({ link: { ...byQuery, document: null, query: 'qOther' } })).toBeNull();
    });

    it('are followed when the user can open them here or elsewhere, or when the server does not say', () => {
        for (const access of ['here', 'elsewhere', undefined]) {
            expect(inbox.linkOf({ link: { ...record, access } })).toEqual({ url: '/skyve/?a=e&m=admin&d=Contact&i=c1', record: true });
        }
    });

    it('take fields that say what an href encodes says', () => {
        const encoded = { module: 'time', document: 'Timesheet', query: null, bizId: 'a&b=c', href: '?a=e&m=time&d=Timesheet&i=a%26b%3Dc' };
        expect(inbox.linkOf({ link: encoded })).toEqual({ url: '/skyve/?a=e&m=time&d=Timesheet&i=a%26b%3Dc', record: true });
    });

    it.each([
        ['no link', null],
        ['a script href', { ...list, href: 'javascript:alert(1)' }],
        ['another site', { ...list, href: 'https://example.com/?a=l&m=admin' }],
        ['another router action', { ...list, href: '?a=p&m=admin&q=Contact' }],
        ['no href', { ...list, href: null }],
        ['a record href with no bizId', { ...record, bizId: null }],
        ['a record whose bizId is not the href\'s', { ...record, bizId: 'c2' }],
        ['a record whose document is not the href\'s', { ...record, document: 'User' }],
        ['a record that also names a query', { ...record, query: 'qContacts' }],
        ['a module that is not the href\'s', { ...list, module: 'time' }],
        ['a query that is not the href\'s', { ...query, query: 'qContacts' }],
        ['a document list that is not the href\'s', { ...list, document: 'User' }],
        ['a list with both a document and a query', { ...query, document: 'Contact' }],
        ['a list with neither a document nor a query', { ...list, document: null }],
        ['a list that also names a bizId', { ...list, bizId: 'c1' }],
        ['a record the user can open nowhere', { ...record, access: 'nowhere' }],
        ['a list the user can open nowhere', { ...list, access: 'nowhere' }],
        ['a list href of a record', { ...record, href: '?a=l&m=admin&q=Contact' }]
    ])('are not followed for %s: the item is plain text and opening it does nothing', (what, link) => {
        const events = vi.fn();
        window.addEventListener('skyve-cockpit-open-list', events);
        window.addEventListener('skyve-cockpit-open-record', events);
        expect(inbox.linkOf({ link })).toBeNull();
        inbox.openItem({ link });
        expect(events).not.toHaveBeenCalled();
        expect(assign).not.toHaveBeenCalled();
        window.removeEventListener('skyve-cockpit-open-list', events);
        window.removeEventListener('skyve-cockpit-open-record', events);
    });

    it('open a record through the cancellable open-record event, and its router URL when no host takes it', () => {
        const seen = [];
        const listener = (event) => seen.push([event.cancelable, event.detail]);
        window.addEventListener('skyve-cockpit-open-record', listener);
        inbox.openItem({ link: record });
        window.removeEventListener('skyve-cockpit-open-record', listener);
        expect(seen).toEqual([[true, { module: 'admin', document: 'Contact', bizId: 'c1' }]]);
        expect(assign).toHaveBeenCalledWith('/skyve/?a=e&m=admin&d=Contact&i=c1');
    });

    it.each([
        ['a document\'s list', list, { module: 'admin', document: 'Contact', query: null, defaultQuery: 'qContacts' }, '/skyve/?a=l&m=admin&q=Contact'],
        ['a query\'s list', query, { module: 'admin', document: null, query: 'qTags', defaultQuery: null }, '/skyve/?a=l&m=admin&q=qTags'],
        ['a document\'s list whose default query is not text, with none',
            { ...list, defaultQuery: { name: 'qContacts' } }, { module: 'admin', document: 'Contact', query: null, defaultQuery: null }, '/skyve/?a=l&m=admin&q=Contact'],
        ['a document\'s list with no default query, with none',
            { ...list, defaultQuery: undefined }, { module: 'admin', document: 'Contact', query: null, defaultQuery: null }, '/skyve/?a=l&m=admin&q=Contact'],
        ['a query\'s list that also names a default query, with none',
            { ...query, defaultQuery: 'qContacts' }, { module: 'admin', document: null, query: 'qTags', defaultQuery: null }, '/skyve/?a=l&m=admin&q=qTags']
    ])('open %s through the cancellable open-list event, and its href when no host takes it', (what, link, detail, url) => {
        const seen = [];
        const listener = (event) => seen.push([event.cancelable, event.detail]);
        window.addEventListener('skyve-cockpit-open-list', listener);
        inbox.openItem({ link });
        window.removeEventListener('skyve-cockpit-open-list', listener);
        expect(seen).toEqual([[true, detail]]);
        expect(assign).toHaveBeenCalledWith(url);
    });

    it('leave a list to a host that cancels the open-list event: no page load', () => {
        const take = (event) => event.preventDefault();
        window.addEventListener('skyve-cockpit-open-list', take);
        inbox.openItem({ link: list });
        window.removeEventListener('skyve-cockpit-open-list', take);
        expect(assign).not.toHaveBeenCalled();
    });

    it('close a sheet before a list opens, and leave the docked panel open', async () => {
        const { setOpen } = await import('../src/cockpit/state.js');
        setOpen(true);
        inbox.openItem({ link: list });
        expect(state.open).toBe(true);
        state.windowWidth = 800;
        inbox.openItem({ link: list });
        expect(state.open).toBe(false);
    });
});

describe('changed() in the entry', () => {
    beforeEach(() => {
        // the counts' delay passes only when a test says
        vi.useFakeTimers({ toFake: ['setTimeout', 'clearTimeout'] });
        vi.spyOn(Math, 'random').mockReturnValue(0.5);
        localStorage.clear();
        document.body.innerHTML = '<div id="mount"></div>';
    });

    afterEach(() => {
        document.getElementById('mount').__vue_app__?.unmount();
        vi.useRealTimers();
    });

    /** Lets the panel load, and every fetch asked for and what its answer starts run: setImmediate is not faked. */
    async function settle() {
        await panelCode();
        for (let i = 0; i < 10; i++) {
            await new Promise((resolve) => {
                setImmediate(resolve);
            });
        }
    }

    /** Passes the counts' delay, and lets the fetch run. */
    async function passDelay() {
        vi.advanceTimersByTime(2000);
        await settle();
    }

    /** Runs the entry and opens the panel on a tab (or leaves it closed), its first fetches made unless the stream has not opened. */
    async function entry(tab, { open = true, streamOpen = true } = {}) {
        await import('../src/cockpit.js');
        state.tab = tab;
        window.SKYVE.cockpit.mount(document.getElementById('mount'), OPTIONS);
        if (streamOpen) {
            window.SKYVE.cockpit.changed();
        }
        if (open) {
            window.SKYVE.cockpit.open();
        }
        await settle();
        expect(state.loaded).toBe(open);
        requests = [];
    }

    it('fetches the inbox and not the counts for an inbox push while the Inbox tab shows: the providers are asked once', async () => {
        await entry('inbox');
        state.counts.inbox = 0;
        window.SKYVE.cockpit.changed({ type: 'c', what: 'inbox' });
        await settle();
        expect(requests.filter((r) => r === 'inbox')).toEqual(['inbox']);
        expect(state.counts.inbox).toBe(28);
        await passDelay();
        expect(requests).not.toContain('counts');
    });

    it.each([
        ['another tab', 'activity', true],
        ['the closed panel', 'inbox', false]
    ])('fetches only the counts, after their delay, for an inbox push while %s shows', async (what, tab, open) => {
        await entry(tab, { open });
        window.SKYVE.cockpit.changed({ type: 'c', what: 'inbox' });
        await settle();
        expect(requests).toEqual([]);
        await passDelay();
        expect(requests).toEqual(['counts']);
    });

    it('fetches the counts and the inbox at once when the stream first opens with the Inbox tab shown, and the sum stands', async () => {
        await entry('inbox', { streamOpen: false });
        const counts = held(answer(200, { activity: 4, messages: 0, inbox: 99 }));
        overrides.counts = counts;
        window.SKYVE.cockpit.changed();
        await settle();
        expect(requests).toEqual(expect.arrayContaining(['counts', 'inbox']));
        counts.release();
        await settle();
        expect(state.counts).toEqual({ activity: 4, messages: 0, inbox: 28 });
    });

    it('fetches the inbox at once and the counts after their delay when the stream reopens with the Inbox tab shown, whose count is newer', async () => {
        await entry('inbox');
        window.SKYVE.cockpit.changed();
        await settle();
        expect(requests).toContain('inbox');
        expect(requests).not.toContain('counts');
        expect(state.counts.inbox).toBe(28);
        // more arrive before the counts are sent
        overrides.counts = answer(200, { activity: 4, messages: 0, inbox: 31 });
        await passDelay();
        expect(requests.filter((r) => r === 'counts')).toEqual(['counts']);
        expect(state.counts).toEqual({ activity: 4, messages: 0, inbox: 31 });
    });

    it.each([
        ['an inbox push', { type: 'c', what: 'inbox', spread: 10 }],
        ['the stream reopening, which may have missed one', undefined]
    ])('takes the server\'s count after %s while the Inbox tab is not shown, in a wait that began before its sum', async (what, item) => {
        await entry('activity');
        window.SKYVE.cockpit.changed({ type: 'c', what: 'messages', thread: 'big', spread: 10000 });
        document.getElementById('skyve-cockpit-tab-inbox').click();
        await settle();
        expect(state.counts.inbox).toBe(28);
        window.SKYVE.cockpit.close();
        inboxCount = 40;
        window.SKYVE.cockpit.changed(item);
        vi.advanceTimersByTime(10000);
        await settle();
        expect(requests.filter((r) => r === 'counts')).toEqual(['counts']);
        expect(state.counts.inbox).toBe(40);
        vi.advanceTimersByTime(60000);
        await settle();
        expect(state.counts.inbox).toBe(40);
    });

    it('takes the server\'s count after an inbox push, over a sum fetched before it and answered while the counts wait', async () => {
        await entry('activity');
        const groups = held(answer(200, { groups: [{ provider: 'Timesheets', title: 'T', count: 25, failed: false }] }));
        overrides.inbox = groups;
        document.getElementById('skyve-cockpit-tab-inbox').click();
        await settle();
        expect(requests).toContain('inbox');
        window.SKYVE.cockpit.close();
        inboxCount = 40;
        window.SKYVE.cockpit.changed({ type: 'c', what: 'inbox', spread: 2000 });
        groups.release();
        await settle();
        expect(state.counts.inbox).toBe(25);
        await passDelay();
        expect(state.counts.inbox).toBe(40);
    });

    it('leaves the counts\' inbox when the stream reopens and the groups cannot be fetched', async () => {
        await entry('inbox');
        overrides.inbox = answer(500, { error: 'No groups.' });
        window.SKYVE.cockpit.changed();
        await settle();
        await passDelay();
        expect(state.counts.inbox).toBe(99);
    });

    it('does not fetch the inbox for another push while the Inbox tab shows', async () => {
        await entry('inbox');
        window.SKYVE.cockpit.changed({ type: 'c', what: 'activity' });
        await passDelay();
        expect(requests).toEqual(['counts']);
    });
});
