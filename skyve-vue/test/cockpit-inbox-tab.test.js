// @vitest-environment jsdom
// The Inbox tab in the mounted panel, src/cockpit/InboxTab.vue with inbox.js: groups with their headings and counts,
// rows of each link kind and with none, the href guard, overdue marks, item text shown as text and never as markup,
// "Show more" and the focus after it, a failed or removed provider with "Try again" and no banner, the empty and
// loading states, the keyboard, opening the tab reading fresh, and the button's label and tooltip.
// fetch is stubbed with a server of providers, as CockpitServlet answers GET inbox and GET inbox/items.
import { readFileSync } from 'node:fs';
import { afterEach, beforeAll, beforeEach, describe, expect, it, vi } from 'vitest';
import { answer, held } from './support/server.js';
import { OPTIONS, panelCode, stringsAnswer, warmPanel } from './support/mount.js';

const HOUR = 3600000;
const MARKUP = '<img src=x onerror="window.inboxXss = 1"> **bold** <b>tag</b>';

let requests;
/** The providers: name to {items, fails}, in registration order. */
let providers;
/** Answers given in place of the server's, by "path?query", each used once. */
let overrides;

/** A link of each kind, as the server answers them. */
const LINKS = {
    record: (bizId) => ({ module: 'time', document: 'Timesheet', query: null, bizId, defaultQuery: null, href: `?a=e&m=time&d=Timesheet&i=${bizId}` }),
    list: { module: 'admin', document: 'Contact', query: null, bizId: null, defaultQuery: 'qContacts', href: '?a=l&m=admin&q=Contact' },
    query: { module: 'admin', document: null, query: 'qTags', bizId: null, defaultQuery: null, href: '?a=l&m=admin&q=qTags' }
};

/** An item as the server sends it, due hours from now. */
function item(id, hours, extra = {}) {
    return { id, title: `Title ${id}`, subtitle: `Subtitle ${id}`, due: new Date(Date.now() + (hours * HOUR)).toISOString(), link: LINKS.record(id), ...extra };
}

/** The Timesheets provider's 25 items: t1 overdue with markup, t2 a document's list, t3 a query's, t4 none, t5 a bad href. */
function timesheets() {
    const all = Array.from({ length: 25 }, (_, i) => item(`t${i + 1}`, i + 1));
    all[0] = item('t1', -2, { title: MARKUP });
    all[1] = item('t2', 3, { link: LINKS.list, subtitle: null });
    all[2] = item('t3', 4, { link: LINKS.query, due: null });
    all[3] = item('t4', 5, { link: null });
    all[4] = item('t5', 6, { link: { ...LINKS.list, href: 'javascript:window.inboxXss=1' } });
    return all;
}

beforeAll(warmPanel);

beforeEach(() => {
    vi.resetModules();
    delete window.SKYVE;
    delete window.inboxXss;
    localStorage.clear();
    // wide, so the panel docks rather than becoming a sheet
    window.innerWidth = 1280;
    document.body.innerHTML = '<button id="cockpit-button" type="button">C</button><div id="mount"></div>';
    // a push's counts fetch waits no time (the delay has its own tests, in cockpit-counts.test.js)
    vi.spyOn(Math, 'random').mockReturnValue(0);
    requests = [];
    overrides = {};
    providers = new Map([['Timesheets', { items: timesheets() }], ['Orders', { items: [item('o1', 48), item('o2', 72)] }], ['Flow', { items: [item('f1', 1)], fails: true }]]);
    vi.stubGlobal('fetch', vi.fn(async (url) => {
        const { pathname, searchParams, search } = new URL(url, 'http://localhost');
        const path = pathname.substring(pathname.indexOf('/cockpit/') + '/cockpit/'.length);
        if (path === 'strings') {
            return stringsAnswer();
        }
        requests.push(`${path}${search}`);
        const given = overrides[`${path}${search}`];
        delete overrides[`${path}${search}`];
        if (given) {
            return given.promise ?? given;
        }
        if (path === 'inbox') {
            return answer(200, { groups: [...providers].map(([name, p]) => ({ provider: name, title: `${name} to do`, count: p.fails ? 0 : p.items.length, failed: Boolean(p.fails) })) }, 'token');
        }
        if (path === 'inbox/items') {
            const provider = providers.get(searchParams.get('provider'));
            if (!provider) {
                return answer(404, { error: 'That list was not found.' }, 'token');
            }
            const offset = Number(searchParams.get('offset'));
            const limit = Number(searchParams.get('limit'));
            const asked = provider.items.slice(offset, offset + limit + 1);
            return answer(200, { items: asked.slice(0, limit), more: asked.length > limit, failed: false }, 'token');
        }
        if (path === 'counts') {
            return answer(200, { activity: 1, messages: 2, inbox: 27 }, 'token');
        }
        return answer(200, { items: [], more: false }, 'token');
    }));
    vi.spyOn(console, 'error').mockImplementation(() => {});
});

afterEach(() => {
    // the panel's own app (and the tab's minute ticker with it)
    element()?.__vue_app__?.unmount();
    vi.useRealTimers();
    vi.unstubAllGlobals();
    vi.restoreAllMocks();
});

const element = () => document.getElementById('mount');
const $ = (selector) => element().querySelector(selector);
const $$ = (selector) => [...element().querySelectorAll(selector)];
const sections = () => $$('.skyve-cockpit-inbox-group');
const section = (title) => sections().find((s) => s.querySelector('h3').textContent.includes(title));
const rows = (title) => [...section(title).querySelectorAll('.skyve-cockpit-inbox-item')];
const row = (title, i) => rows(title)[i].querySelector('[data-skyve-cockpit-row]');

/** Mounts the panel on the Inbox tab and waits for the Timesheets group's first page. */
async function openInbox() {
    await import('../src/cockpit.js');
    const { state } = await import('../src/cockpit/state.js');
    (await import('../src/cockpit/server.js')).setContextRoot('/skyve/');
    state.tab = 'inbox';
    window.SKYVE.cockpit.changed(); // the push stream is open, so the mount's fetch does not wait for it
    window.SKYVE.cockpit.mount(element(), OPTIONS);
    window.SKYVE.cockpit.attachButton(document.getElementById('cockpit-button'));
    window.SKYVE.cockpit.open();
    await panelCode();
    await vi.waitFor(() => expect(section('Timesheets')?.querySelectorAll('.skyve-cockpit-inbox-item')).toHaveLength(20));
    return state;
}

describe('the groups', () => {
    it('show a heading and count for each provider with items or that failed, in the server\'s order', async () => {
        providers.set('Empty', { items: [] });
        await openInbox();
        await vi.waitFor(() => expect(rows('Orders')).toHaveLength(2));
        expect(sections().map((s) => s.querySelector('h3 span').textContent)).toEqual(['Timesheets to do', 'Orders to do', 'Flow to do']);
        const heading = section('Timesheets').querySelector('h3');
        expect(heading.querySelector('[aria-hidden="true"]').textContent).toBe('25');
        expect(heading.querySelector('.skyve-cockpit-sr').textContent).toBe('25 waiting');
        // the section is labelled by the provider's heading alone, the list says what it holds
        expect(document.getElementById(section('Orders').getAttribute('aria-labelledby')).textContent).toBe('Orders to do');
        expect(section('Orders').querySelector('ul').getAttribute('aria-label')).toBe('Items waiting for you in Orders to do');
        // a failed group shows no count
        expect(section('Flow').querySelector('.skyve-cockpit-inbox-count')).toBeNull();
    });

    it('show the tab\'s count from the groups\' sum, read as needing attention, and the badge and its label with it', async () => {
        const state = await openInbox();
        await vi.waitFor(() => expect(state.counts.inbox).toBe(27));
        const count = document.getElementById('skyve-cockpit-tab-inbox').querySelector('.skyve-cockpit-count');
        expect(count.querySelector('[aria-hidden="true"]').textContent).toBe('27');
        expect(count.querySelector('.skyve-cockpit-sr').textContent).toBe('Needs your attention: 27');
        // the Messages tab still says unread
        expect(document.getElementById('skyve-cockpit-tab-messages').querySelector('.skyve-cockpit-sr').textContent).toBe('2 unread');
        const button = document.getElementById('cockpit-button');
        await vi.waitFor(() => expect(button.querySelector('.skyve-cockpit-badge').textContent).toBe('30'));
        expect(button.getAttribute('aria-label')).toBe('Cockpit needs your attention: 30');
        expect(button.getAttribute('title')).toBe('Cockpit needs your attention: 30');
    });

    it('say "Nothing is waiting for you." when no group has anything, and the badge says only Cockpit', async () => {
        providers = new Map([['Empty', { items: [] }]]);
        await import('../src/cockpit.js');
        const { state } = await import('../src/cockpit/state.js');
        state.tab = 'inbox';
        overrides.counts = answer(200, { activity: 0, messages: 0, inbox: 0 }, 'token');
        window.SKYVE.cockpit.changed(); // the push stream is open, so the mount's fetch does not wait for it
        window.SKYVE.cockpit.mount(element(), OPTIONS);
        window.SKYVE.cockpit.attachButton(document.getElementById('cockpit-button'));
        window.SKYVE.cockpit.open();
        await panelCode();
        await vi.waitFor(() => expect($('.skyve-cockpit-inbox .skyve-cockpit-empty')?.textContent).toBe('Nothing is waiting for you.'));
        expect(sections()).toHaveLength(0);
        const button = document.getElementById('cockpit-button');
        await vi.waitFor(() => expect(button.getAttribute('title')).toBe('Cockpit'));
        expect(button.getAttribute('aria-label')).toBe('Cockpit');
    });

    it('say "Nothing is waiting for you." for a customer with no provider, and not "coming"', async () => {
        providers = new Map();
        await import('../src/cockpit.js');
        const { state } = await import('../src/cockpit/state.js');
        state.tab = 'inbox';
        window.SKYVE.cockpit.changed(); // the push stream is open, so the mount's fetch does not wait for it
        window.SKYVE.cockpit.mount(element(), OPTIONS);
        window.SKYVE.cockpit.open();
        await panelCode();
        await vi.waitFor(() => expect($('.skyve-cockpit-inbox .skyve-cockpit-empty')?.textContent).toBe('Nothing is waiting for you.'));
        expect($('.skyve-cockpit-coming')).toBeNull();
        // the tab's content is reached with Tab itself, so the tab panel is no tab stop
        expect($('#skyve-cockpit-tabpanel').hasAttribute('tabindex')).toBe(false);
    });

    it('say "Loading" until the groups arrive, and then in a group until its items do', async () => {
        const groups = held(answer(200, { groups: [{ provider: 'Orders', title: 'Orders to do', count: 2, failed: false }] }, 'token'));
        const items = held(answer(200, { items: [item('o1', 48)], more: false, failed: false }, 'token'));
        overrides.inbox = groups;
        overrides['inbox/items?provider=Orders&offset=0&limit=20'] = items;
        await import('../src/cockpit.js');
        const { state } = await import('../src/cockpit/state.js');
        state.tab = 'inbox';
        window.SKYVE.cockpit.changed(); // the push stream is open, so the mount's fetch does not wait for it
        window.SKYVE.cockpit.mount(element(), OPTIONS);
        window.SKYVE.cockpit.open();
        await panelCode();
        await vi.waitFor(() => expect($('.skyve-cockpit-inbox > output')?.textContent).toBe('Loading'));
        expect($('.skyve-cockpit-inbox .skyve-cockpit-empty:not(output)')).toBeNull();
        groups.release();
        await vi.waitFor(() => expect(section('Orders')?.querySelector('output')?.textContent).toBe('Loading'));
        items.release();
        await vi.waitFor(() => expect(rows('Orders')).toHaveLength(1));
        expect(section('Orders').querySelector('output')).toBeNull();
    });

    it('read fresh each time the tab is opened', async () => {
        await openInbox();
        requests = [];
        document.getElementById('skyve-cockpit-tab-activity').click();
        await vi.waitFor(() => expect($('.skyve-cockpit-inbox')).toBeNull());
        expect(requests).not.toContain('inbox');
        document.getElementById('skyve-cockpit-tab-inbox').click();
        await vi.waitFor(() => expect(requests).toContain('inbox'));
        await vi.waitFor(() => expect(requests).toContain('inbox/items?provider=Timesheets&offset=0&limit=20'));
    });
});

describe('the rows', () => {
    it('show the title, the subtitle and the due time of each item', async () => {
        await openInbox();
        const sixth = rows('Timesheets')[5];
        expect(sixth.querySelector('.skyve-cockpit-row-title').textContent).toBe('Title t6');
        expect(sixth.querySelector('.skyve-cockpit-row-detail').textContent).toBe('Subtitle t6');
        expect(sixth.querySelector('time').textContent).toMatch(/^Due /);
        // no subtitle, and no due time
        expect(rows('Timesheets')[1].querySelectorAll('.skyve-cockpit-row-detail')).toHaveLength(1);
        expect(rows('Timesheets')[2].querySelector('time')).toBeNull();
    });

    it('link a record, a document\'s list and a query\'s list to their router URLs, and leave the rest as text', async () => {
        await openInbox();
        const [record, list, query, none, bad] = [0, 1, 2, 3, 4].map((i) => row('Timesheets', i));
        expect([record.tagName, record.getAttribute('href')]).toEqual(['A', '/skyve/?a=e&m=time&d=Timesheet&i=t1']);
        expect([list.tagName, list.getAttribute('href')]).toEqual(['A', '/skyve/?a=l&m=admin&q=Contact']);
        expect([query.tagName, query.getAttribute('href')]).toEqual(['A', '/skyve/?a=l&m=admin&q=qTags']);
        for (const text of [none, bad]) {
            expect(text.tagName).toBe('SPAN');
            expect(text.hasAttribute('href')).toBe(false);
            expect(text.getAttribute('tabindex')).toBe('-1');
        }
        expect(element().innerHTML).not.toContain('javascript:');
    });

    it('stay links, with a note, where only another UX/UI opens them, and are text, with why, where none does', async () => {
        providers.get('Orders').items = [
            item('o1', 1, { link: { ...LINKS.record('o1'), access: 'here' } }),
            item('o2', 2, { link: { ...LINKS.query, access: 'elsewhere' } }),
            item('o3', 3, { link: { ...LINKS.record('o3'), access: 'nowhere' } }),
            // not a link for another reason, so it says nothing of where it opens
            item('o4', 4, { link: { ...LINKS.record('o4'), bizId: 'other', access: 'elsewhere' } })
        ];
        await openInbox();
        await vi.waitFor(() => expect(rows('Orders')).toHaveLength(4));
        const [here, elsewhere, nowhere, bad] = [0, 1, 2, 3].map((i) => row('Orders', i));
        expect([here.tagName, here.textContent.includes('May not'), here.textContent.includes('access')]).toEqual(['A', false, false]);
        expect([elsewhere.tagName, elsewhere.getAttribute('href')]).toEqual(['A', '/skyve/?a=l&m=admin&q=qTags']);
        // in the row's own element, so a screen reader reads it with the row
        expect(elsewhere.querySelector('.skyve-cockpit-row-text').lastElementChild.textContent).toBe('May not be available in this view');
        expect([nowhere.tagName, nowhere.hasAttribute('href'), nowhere.getAttribute('tabindex')]).toEqual(['SPAN', false, '-1']);
        expect(nowhere.querySelector('.skyve-cockpit-row-text').lastElementChild.textContent).toBe('You don\'t have access to this');
        expect([bad.tagName, bad.textContent.includes('May not')]).toEqual(['SPAN', false]);
    });

    it('show item text as it is typed, never as markup', async () => {
        await openInbox();
        expect(rows('Timesheets')[0].querySelector('.skyve-cockpit-row-title').textContent).toBe(MARKUP);
        expect($('.skyve-cockpit-inbox img')).toBeNull();
        expect($('.skyve-cockpit-inbox b')).toBeNull();
        expect(window.inboxXss).toBeUndefined();
    });

    it('use no innerHTML or v-html in the tab\'s source', () => {
        for (const file of ['../src/cockpit/InboxTab.vue', '../src/cockpit/inbox.js']) {
            const source = readFileSync(new URL(file, import.meta.url), 'utf8');
            expect(source).not.toMatch(/innerHTML|outerHTML|insertAdjacentHTML|v-html|document\.write/);
        }
    });

    it('mark an item whose due time has passed as overdue, and one more when its time passes', async () => {
        vi.useFakeTimers({ toFake: ['Date', 'setInterval', 'clearInterval'] });
        providers.get('Orders').items = [item('o1', -1), item('o2', 0.5 / 60)];
        await openInbox();
        await vi.waitFor(() => expect(rows('Orders')).toHaveLength(2));
        const [past, soon] = rows('Orders');
        expect(past.classList.contains('skyve-cockpit-overdue')).toBe(true);
        expect(past.querySelector('time').textContent).toMatch(/^Overdue, due /);
        expect(soon.classList.contains('skyve-cockpit-overdue')).toBe(false);
        expect(soon.querySelector('time').textContent).toMatch(/^Due /);
        vi.advanceTimersByTime(60000);
        await vi.waitFor(() => expect(soon.classList.contains('skyve-cockpit-overdue')).toBe(true));
        expect(soon.querySelector('time').textContent).toMatch(/^Overdue, due /);
    });
});

describe('opening an item', () => {
    let assign;

    beforeEach(() => {
        assign = vi.fn();
        vi.spyOn(window, 'location', 'get').mockReturnValue({ ...window.location, search: '', href: 'http://localhost/skyve/', assign });
    });

    it('opens a record through the open-record event and a list through the open-list event, in the page', async () => {
        await openInbox();
        const seen = [];
        const take = (event) => {
            seen.push([event.type, event.detail]);
            event.preventDefault();
        };
        window.addEventListener('skyve-cockpit-open-record', take);
        window.addEventListener('skyve-cockpit-open-list', take);
        const clicks = [0, 1, 2].map((i) => new MouseEvent('click', { bubbles: true, cancelable: true }));
        clicks.forEach((click, i) => row('Timesheets', i).dispatchEvent(click));
        window.removeEventListener('skyve-cockpit-open-record', take);
        window.removeEventListener('skyve-cockpit-open-list', take);
        expect(seen).toEqual([
            ['skyve-cockpit-open-record', { module: 'time', document: 'Timesheet', bizId: 't1' }],
            ['skyve-cockpit-open-list', { module: 'admin', document: 'Contact', query: null, defaultQuery: 'qContacts' }],
            ['skyve-cockpit-open-list', { module: 'admin', document: null, query: 'qTags', defaultQuery: null }]
        ]);
        expect(clicks.every((click) => click.defaultPrevented)).toBe(true);
        expect(assign).not.toHaveBeenCalled();
    });

    it('goes to the list\'s router URL when no host takes the open-list event', async () => {
        await openInbox();
        row('Timesheets', 1).click();
        expect(assign).toHaveBeenCalledWith('/skyve/?a=l&m=admin&q=Contact');
    });

    it('leaves a click with a modifier to the browser, and a plain-text row does nothing', async () => {
        await openInbox();
        const events = vi.fn();
        window.addEventListener('skyve-cockpit-open-list', events);
        window.addEventListener('skyve-cockpit-open-record', events);
        const modified = new MouseEvent('click', { bubbles: true, cancelable: true, ctrlKey: true });
        row('Timesheets', 1).dispatchEvent(modified);
        const plain = new MouseEvent('click', { bubbles: true, cancelable: true });
        row('Timesheets', 4).dispatchEvent(plain);
        row('Timesheets', 3).click();
        window.removeEventListener('skyve-cockpit-open-list', events);
        window.removeEventListener('skyve-cockpit-open-record', events);
        expect(modified.defaultPrevented).toBe(false);
        expect(events).not.toHaveBeenCalled();
        expect(assign).not.toHaveBeenCalled();
        expect(window.inboxXss).toBeUndefined();
    });
});

describe('"Show more"', () => {
    it('appends the next page and moves focus to its first row; the button goes when there is no more', async () => {
        await openInbox();
        const button = section('Timesheets').querySelector('.skyve-cockpit-more');
        expect(button.textContent.trim()).toBe('Show more');
        expect(section('Orders').querySelector('.skyve-cockpit-more')).toBeNull();
        button.click();
        await vi.waitFor(() => expect(rows('Timesheets')).toHaveLength(25));
        expect(document.activeElement).toBe(row('Timesheets', 20));
        expect(section('Timesheets').querySelector('.skyve-cockpit-more')).toBeNull();
        expect(requests).toContain('inbox/items?provider=Timesheets&offset=20&limit=20');
    });

    it('keeps the pages it loaded and the focus on a row through an inbox push', async () => {
        await openInbox();
        section('Timesheets').querySelector('.skyve-cockpit-more').click();
        await vi.waitFor(() => expect(rows('Timesheets')).toHaveLength(25));
        const focused = row('Timesheets', 22);
        focused.focus();
        providers.get('Timesheets').items.splice(1, 1);
        requests = [];
        window.SKYVE.cockpit.changed({ type: 'c', what: 'inbox' });
        await vi.waitFor(() => expect(rows('Timesheets')).toHaveLength(24));
        expect(requests).toContain('inbox/items?provider=Timesheets&offset=0&limit=40');
        expect(requests).not.toContain('counts');
        expect(document.activeElement).toBe(focused);
    });

    it('says when a group has more than the server pages to', async () => {
        providers.get('Orders').items = Array.from({ length: 1500 }, (_, i) => item(`o${i}`, 1));
        await openInbox();
        const { inbox } = await import('../src/cockpit/inbox.js');
        const orders = inbox.groups.find((g) => g.provider === 'Orders');
        await vi.waitFor(() => expect(orders.loaded).toBe(true));
        expect(section('Orders').querySelector('.skyve-cockpit-inbox-note')).toBeNull();
        orders.items = providers.get('Orders').items.slice(0, 1020);
        orders.next = 1020;
        orders.more = false;
        await vi.waitFor(() => expect(section('Orders').querySelector('.skyve-cockpit-inbox-note')?.textContent)
            .toBe('Showing the first 1020 of 1500. Open the list to see the rest.'));
        // each negative case starts from the note shown, so that the wait sees the note go, not a page not yet redrawn
        const note = () => section('Orders').querySelector('.skyve-cockpit-inbox-note');
        for (const [field, without, back] of [['more', true, false], ['count', 1020, 1500], ['next', 1000, 1020]]) {
            // not while the server has more to give, nor when the group holds all it has, nor before the pages reach the
            // server's last offset
            orders[field] = without;
            await vi.waitFor(() => expect(note(), field).toBeNull());
            orders[field] = back;
            await vi.waitFor(() => expect(note(), field).not.toBeNull());
        }
    });
});

describe('a failed group', () => {
    it('says it could not be loaded, with "Try again" that asks for the groups again, and no banner', async () => {
        await openInbox();
        const flow = section('Flow');
        expect(flow.querySelector('.skyve-cockpit-inbox-failed span').textContent).toBe('This list could not be loaded.');
        expect(flow.querySelector('ul')).toBeNull();
        expect($('.skyve-cockpit-error')).toBeNull();
        providers.get('Flow').fails = false;
        requests = [];
        flow.querySelector('.skyve-cockpit-inbox-failed button').click();
        await vi.waitFor(() => expect(rows('Flow')).toHaveLength(1));
        expect(requests[0]).toBe('inbox');
    });

    it('fails alone when its provider has gone, and "Try again" asks for the groups again, which drop it', async () => {
        await openInbox();
        providers.delete('Timesheets');
        section('Timesheets').querySelector('.skyve-cockpit-more').click();
        await vi.waitFor(() => expect(section('Timesheets').querySelector('.skyve-cockpit-inbox-failed')).not.toBeNull());
        expect(section('Timesheets').querySelector('ul')).toBeNull();
        expect(rows('Orders')).toHaveLength(2);
        expect($('.skyve-cockpit-error')).toBeNull();
        requests = [];
        section('Timesheets').querySelector('.skyve-cockpit-inbox-failed button').click();
        await vi.waitFor(() => expect(section('Timesheets')).toBeUndefined());
        expect(requests[0]).toBe('inbox');
        expect(requests.filter((r) => r.includes('provider=Timesheets'))).toEqual([]);
        await vi.waitFor(() => expect(document.activeElement?.id).toBe('skyve-cockpit-tab-inbox'));
    });
});

describe('focus after an action whose button goes', () => {
    it('goes to "Try again" when "Show more" fails, and to the first row when "Try again" brings the items back', async () => {
        await openInbox();
        const timesheets = providers.get('Timesheets');
        providers.delete('Timesheets');
        const more = section('Timesheets').querySelector('.skyve-cockpit-more');
        more.focus();
        more.click();
        await vi.waitFor(() => expect(document.activeElement).toBe(section('Timesheets').querySelector('.skyve-cockpit-inbox-failed button')));
        providers.set('Timesheets', timesheets);
        document.activeElement.click();
        await vi.waitFor(() => expect(document.activeElement).toBe(row('Timesheets', 0)));
    });

    it('goes to the heading when "Try again" brings a group back whose items are still coming', async () => {
        await openInbox();
        providers.get('Flow').fails = false;
        overrides['inbox/items?provider=Flow&offset=0&limit=20'] = held(answer(200, { items: [item('f1', 1)], more: false, failed: false }, 'token'));
        const retry = section('Flow').querySelector('.skyve-cockpit-inbox-failed button');
        retry.focus();
        retry.click();
        const heading = section('Flow').querySelector('h3 [tabindex="-1"]');
        await vi.waitFor(() => expect(document.activeElement).toBe(heading));
        expect(heading.textContent).toBe('Flow to do');
    });

    it('stays on "Try again" when the group fails again', async () => {
        await openInbox();
        const retry = section('Flow').querySelector('.skyve-cockpit-inbox-failed button');
        retry.focus();
        requests = [];
        retry.click();
        await vi.waitFor(() => expect(requests).toContain('inbox'));
        await vi.waitFor(() => expect(document.activeElement).toBe(section('Flow').querySelector('.skyve-cockpit-inbox-failed button')));
    });

    it('goes to the Inbox tab when "Try again" finds the group has nothing waiting any more', async () => {
        await openInbox();
        providers.set('Flow', { items: [] });
        const retry = section('Flow').querySelector('.skyve-cockpit-inbox-failed button');
        retry.focus();
        retry.click();
        await vi.waitFor(() => expect(section('Flow')).toBeUndefined());
        await vi.waitFor(() => expect(document.activeElement).toBe(document.getElementById('skyve-cockpit-tab-inbox')));
    });
});

describe('the keyboard', () => {
    it('moves between a list\'s rows with the arrow keys, Home and End, plain-text rows included', async () => {
        await openInbox();
        const list = section('Timesheets').querySelector('ul');
        const key = (name) => list.dispatchEvent(new KeyboardEvent('keydown', { key: name, bubbles: true, cancelable: true }));
        row('Timesheets', 2).focus();
        key('ArrowDown');
        expect(document.activeElement).toBe(row('Timesheets', 3));
        key('ArrowDown');
        expect(document.activeElement).toBe(row('Timesheets', 4));
        key('ArrowUp');
        expect(document.activeElement).toBe(row('Timesheets', 3));
        key('End');
        expect(document.activeElement).toBe(row('Timesheets', 19));
        key('ArrowDown');
        expect(document.activeElement).toBe(row('Timesheets', 19));
        key('Home');
        expect(document.activeElement).toBe(row('Timesheets', 0));
        key('ArrowUp');
        expect(document.activeElement).toBe(row('Timesheets', 0));
        const other = new KeyboardEvent('keydown', { key: 'a', bubbles: true, cancelable: true });
        list.dispatchEvent(other);
        expect(other.defaultPrevented).toBe(false);
    });
});
