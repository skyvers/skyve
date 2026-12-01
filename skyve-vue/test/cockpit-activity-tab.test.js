// @vitest-environment jsdom
// The Activity tab in the mounted panel, src/cockpit/ActivityTab.vue with activity.js: the push that the user's own
// action brings back to their tab (every change pushes activity to all the user's tabs) keeps the pages that "Show
// more" loaded, the row acted on and the focus on it. fetch is stubbed with a server of 70 notifications.
import { afterEach, beforeAll, beforeEach, describe, expect, it, vi } from 'vitest';
import { answer } from './support/server.js';
import { OPTIONS, panelCode, stringsAnswer, warmPanel } from './support/mount.js';

let requests;
/** The reminders the server lists. */
let reminders;

/** 70 notifications, n1 (newest) to n70, a minute apart; the server marks them read when asked. */
const all = Array.from({ length: 70 }, (_, i) => ({ id: `n${i + 1}`, kind: 'system', title: `Title n${i + 1}`, text: null,
    link: null, from: null, created: new Date(Date.parse('2026-11-26T05:00:00Z') - (i * 60000)).toISOString(), read: null }));

/** The server's notifications page: newest first, after before and beforeId when given (CockpitServlet's rule). */
function page(query) {
    const before = query.get('before');
    const beforeId = all.findIndex((n) => n.id === query.get('beforeId'));
    const after = before ? all.slice(beforeId + 1) : all;
    const limit = Number(query.get('limit'));
    return { items: after.slice(0, limit).map((n) => ({ ...n })), more: after.length > limit };
}

const element = () => document.getElementById('mount');
const rows = () => [...element().querySelectorAll('.skyve-cockpit-notification')];

beforeAll(warmPanel);

beforeEach(() => {
    delete window.SKYVE;
    localStorage.clear();
    // wide, so the panel docks rather than becoming a sheet
    window.innerWidth = 1280;
    document.body.innerHTML = '<div id="mount"></div>';
    // a push's counts fetch waits no time (the delay has its own tests, in cockpit-counts.test.js)
    vi.spyOn(Math, 'random').mockReturnValue(0);
    requests = [];
    reminders = [];
    for (const n of all) {
        n.read = null;
        n.link = null;
    }
    vi.stubGlobal('fetch', vi.fn(async (url, init = {}) => {
        const { pathname, searchParams } = new URL(url, 'http://localhost');
        const path = pathname.substring('/cockpit/'.length);
        if (path === 'strings') {
            return stringsAnswer();
        }
        requests.push(`${init.method ?? 'GET'} ${path}${url.includes('?') ? url.substring(url.indexOf('?')) : ''}`);
        const read = /^notifications\/([^/]+)\/read$/.exec(path);
        if (read) {
            all.find((n) => n.id === read[1]).read = '2026-11-26T05:01:00.000Z';
            return answer(200, {}, 'token');
        }
        if (path === 'notifications') {
            return answer(200, page(searchParams), 'token');
        }
        if (path === 'reminders') {
            return answer(200, { items: reminders }, 'token');
        }
        return answer(200, { activity: all.filter((n) => !n.read).length, messages: 0, inbox: 0 }, 'token');
    }));
});

afterEach(() => {
    // the panel's own app (and the Activity tab's minute ticker with it)
    element()?.__vue_app__?.unmount();
    vi.unstubAllGlobals();
    vi.restoreAllMocks();
});

describe('the Activity tab', () => {
    it('keeps 60 loaded rows, the row marked read and the focus on it through the push of its own change', async () => {
        vi.resetModules();
        await import('../src/cockpit.js');
        window.SKYVE.cockpit.changed(); // the push stream is open, so the mount's fetch does not wait for it
        window.SKYVE.cockpit.mount(element(), OPTIONS);
        window.SKYVE.cockpit.open();
        await panelCode();
        await vi.waitFor(() => expect(rows()).toHaveLength(20));
        for (const shown of [40, 60]) {
            element().querySelector('.skyve-cockpit-more').click();
            await vi.waitFor(() => expect(rows()).toHaveLength(shown));
        }

        const row = rows()[44];
        const main = row.querySelector('[data-skyve-cockpit-row]');
        row.querySelector('button[aria-label="Mark read"]').click();
        await vi.waitFor(() => expect(document.activeElement).toBe(main));
        // the server pushes activity to every tab of the user, this one included
        requests = [];
        window.SKYVE.cockpit.changed({ type: 'c', what: 'activity' });
        await vi.waitFor(() => expect(requests).toContain('GET notifications?limit=60'));
        await vi.waitFor(() => expect(rows()[44].querySelector('button[aria-label="Mark read"]')).toBeNull());

        expect(rows()).toHaveLength(60);
        expect(rows()[44]).toBe(row);
        expect(row.classList.contains('skyve-cockpit-unread')).toBe(false);
        expect(document.activeElement).toBe(main);
        expect(element().querySelector('.skyve-cockpit-more')).not.toBeNull();
    });

    it('links a notification and a reminder to their record, saying where it may not be available or cannot be opened', async () => {
        const link = (access) => ({ module: 'time', document: 'Timesheet', bizId: access, access });
        ['here', 'elsewhere', 'nowhere'].forEach((access, i) => {
            all[i].link = link(access);
            reminders.push({ id: `r${i}`, due: '2030-01-01T00:00:00Z', text: `Reminder ${i}`, about: { ...link(access), bizKey: `Week ${i}` }, fired: null });
        });
        vi.resetModules();
        await import('../src/cockpit.js');
        window.SKYVE.cockpit.mount(element(), OPTIONS);
        window.SKYVE.cockpit.open();
        await panelCode();
        await vi.waitFor(() => expect(rows()).toHaveLength(20));
        const mains = rows().slice(0, 3).map((row) => row.querySelector('[data-skyve-cockpit-row]'));
        const reminderRows = [...element().querySelectorAll('.skyve-cockpit-reminder')];
        // a notification's note is in the row's own element, so a screen reader reads it with the row
        expect(mains.map((main) => [main.tagName, /\?a=e&m=time&d=Timesheet&i=(here|elsewhere)$/.test(main.getAttribute('href')),
            main.querySelector('.skyve-cockpit-row-text').lastElementChild.textContent.trim()])).toEqual([
            ['A', true, 'Title n1, unread'],
            ['A', true, 'May not be available in this view'],
            ['BUTTON', false, 'You don\'t have access to this']
        ]);
        expect(reminderRows.map((row) => [row.querySelector('a.skyve-cockpit-record')?.textContent ?? null, row.textContent.includes('Week'),
            row.querySelector('.skyve-cockpit-row-text').lastElementChild.textContent])).toEqual([
            ['Week 0', true, expect.stringMatching(/Due .*Week 0/)],
            ['Week 1', true, 'May not be available in this view'],
            [null, true, 'You don\'t have access to this']
        ]);

        // a notification whose record opens nowhere is read by a click, and opens nothing
        const opened = vi.fn((event) => event.preventDefault());
        window.addEventListener('skyve-cockpit-open-record', opened);
        mains[2].click();
        await vi.waitFor(() => expect(requests).toContain('POST notifications/n3/read'));
        expect(opened).not.toHaveBeenCalled();
        // one that only another UX/UI opens is still opened: the page decides
        mains[1].click();
        expect(opened).toHaveBeenCalledTimes(1);
        window.removeEventListener('skyve-cockpit-open-record', opened);
    });

    it('refuses a reminder time that is not in the future in the editor, and sends nothing (plan decision 64)', async () => {
        vi.resetModules();
        await import('../src/cockpit.js');
        window.SKYVE.cockpit.changed(); // the push stream is open, so the mount's fetch does not wait for it
        window.SKYVE.cockpit.mount(element(), OPTIONS);
        window.SKYVE.cockpit.open();
        await panelCode();
        await vi.waitFor(() => expect(rows()).toHaveLength(20));
        element().querySelector('#skyve-cockpit-new-reminder').click();
        await vi.waitFor(() => expect(element().querySelector('#skyve-cockpit-reminder-due')).not.toBeNull());
        const due = element().querySelector('#skyve-cockpit-reminder-due');
        const text = element().querySelector('#skyve-cockpit-reminder-text');
        const anHourAgo = new Date(Date.now() - 3600000);
        const local = new Date(anHourAgo.getTime() - (anHourAgo.getTimezoneOffset() * 60000)).toISOString().substring(0, 16);
        due.value = local;
        due.dispatchEvent(new Event('input'));
        text.value = 'Too late';
        text.dispatchEvent(new Event('input'));
        requests = [];

        element().querySelector('.skyve-cockpit-editor button[type="submit"]').click();

        await vi.waitFor(() => expect(element().querySelector('.skyve-cockpit-editor [role="alert"]')?.textContent).toBe('Choose a time in the future.'));
        expect(due.getAttribute('aria-invalid')).toBe('true');
        expect(requests.filter((r) => r.startsWith('POST'))).toEqual([]);
    });
});
