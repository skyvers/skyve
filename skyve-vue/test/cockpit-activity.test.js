// @vitest-environment jsdom
// The cockpit's data and its rules, src/cockpit/attempt.js, counts.js and activity.js: the counts and the Activity tab's
// lists, fetched one at a time per queue with the "once more" rule; paging after the last shown, by its created time and id, and a refresh
// that fetches as many as are shown; the
// Errors rule (a user action's message stays until the user dismisses it or acts again, a background fetch's clears
// on a later background success that began after it, or on opening); and the outcomes of "Remind me again". fetch is
// stubbed with a small server: each test says what it answers.
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import { ENGLISH } from '../src/cockpit/strings.js';
import { answer, held } from './support/server.js';

let state;
let activity;
let counts;
let visibility;
let requests;
let routes;

/**
 * The server: routes maps "METHOD path" (the path with its query, or without it) to what it answers, a Response (the
 * same each time), a held answer, an Error (no network), or a list of those taken in turn.
 */
function serve(given) {
    routes = given;
    vi.stubGlobal('fetch', vi.fn(async (url, init = {}) => {
        const path = url.substring('/cockpit/'.length);
        const method = init.method ?? 'GET';
        requests.push({ method, path, body: init.body ? JSON.parse(init.body) : undefined });
        let next = routes[`${method} ${path}`] ?? routes[`${method} ${path.split('?')[0]}`];
        if (Array.isArray(next)) {
            next = next.shift();
        }
        if (next === undefined) {
            throw new Error(`no route for ${method} ${path}`);
        }
        if (next instanceof Error) {
            throw next;
        }
        // a Response can be read once: a route that answers again answers with a copy
        return next.promise ?? next.clone();
    }));
}

const paths = () => requests.map((r) => `${r.method} ${r.path}`);

/** A notification as the server sends it, created minutes before 26 Nov 2026 05:00 UTC. */
function notification(id, minutes, extra = {}) {
    return { id, kind: 'mention', title: `Title ${id}`, text: null, link: null, from: null,
        created: new Date(Date.parse('2026-11-26T05:00:00Z') - (minutes * 60000)).toISOString(), read: null, ...extra };
}

/** The first page: n1 (newest) to n20, a minute apart. */
const PAGE = Array.from({ length: 20 }, (_, i) => notification(`n${i + 1}`, i));

beforeEach(async () => {
    vi.resetModules();
    ({ state } = await import('../src/cockpit/state.js'));
    state.strings = ENGLISH;
    activity = await import('../src/cockpit/activity.js');
    counts = await import('../src/cockpit/counts.js');
    visibility = await import('../src/cockpit/visibility.js');
    requests = [];
    vi.spyOn(console, 'error').mockImplementation(() => {});
});

afterEach(() => {
    vi.unstubAllGlobals();
    vi.restoreAllMocks();
});

/** Fetches the counts once, as mount does, so that the POSTs need not wait for a first answer. */
async function signedIn() {
    routes['GET counts'] = answer(200, { activity: 0, messages: 0, inbox: 0 });
    await counts.refreshCounts();
    requests = [];
}

describe('the counts', () => {
    it('are fetched into the state, a missing tab as 0', async () => {
        serve({ 'GET counts': answer(200, { activity: 2, messages: 1 }) });
        await counts.refreshCounts();
        expect(state.counts).toEqual({ activity: 2, messages: 1, inbox: 0 });
    });

    it('are fetched one at a time: calls while one runs share one more fetch, which ends with the last answer', async () => {
        const first = held(answer(200, { activity: 1, messages: 0, inbox: 0 }));
        serve({ 'GET counts': [first, answer(200, { activity: 5, messages: 0, inbox: 0 })] });
        const one = counts.refreshCounts();
        await vi.waitFor(() => expect(requests).toHaveLength(1));
        const two = counts.refreshCounts();
        const three = counts.refreshCounts();
        expect(three).toBe(two);
        expect(two).not.toBe(one);
        first.release();
        await three;
        expect(paths()).toEqual(['GET counts', 'GET counts']);
        expect(state.counts.activity).toBe(5);
    });

    it('show a general message, and log the detail, when the answer has no body', async () => {
        serve({ 'GET counts': answer(200) });
        await counts.refreshCounts();
        expect(state.error).toBe('The server answered something the cockpit did not expect.');
        expect(console.error).toHaveBeenCalledWith('SKYVE.cockpit', new TypeError('GET cockpit/counts: no body'));
    });
});

describe('the Activity tab\'s lists', () => {
    it('fetch the first page and the reminders, and a refresh fetches as many as are shown and shows what it answers', async () => {
        serve({
            'GET notifications?limit=20': answer(200, { items: PAGE, more: true }),
            'GET notifications?limit=21': answer(200, { items: PAGE.slice(0, 3), more: false }),
            'GET notifications?before=2026-11-26T04%3A41%3A00.000Z&beforeId=n20&limit=20': answer(200, { items: [notification('n21', 20)], more: false }),
            'GET reminders': answer(200, { items: [] })
        });
        await activity.refreshActivity();
        await activity.loadMore();
        expect(activity.activity.notifications).toHaveLength(21);
        await activity.refreshActivity();
        expect(activity.activity.notifications.map((n) => n.id)).toEqual(['n1', 'n2', 'n3']);
        expect(activity.activity.more).toBe(false);
    });

    it('page after the last shown, by its created time and id (plan decision 63), adding what the server answers', async () => {
        const tie = notification('n20b', 19);
        serve({
            'GET notifications?limit=20': answer(200, { items: PAGE, more: true }),
            'GET reminders': answer(200, { items: [] }),
            // the server answers those after n20 at 04:41, newest first: one that shares its time, and an older one
            'GET notifications?before=2026-11-26T04%3A41%3A00.000Z&beforeId=n20&limit=20': answer(200, { items: [tie, notification('n21', 20)], more: false })
        });
        await activity.refreshActivity();
        expect(activity.activity.more).toBe(true);
        await activity.loadMore();
        expect(paths()).toContain('GET notifications?before=2026-11-26T04%3A41%3A00.000Z&beforeId=n20&limit=20');
        expect(activity.activity.notifications.map((n) => n.id).slice(18)).toEqual(['n19', 'n20', 'n20b', 'n21']);
        expect(activity.activity.more).toBe(false);
        expect(activity.activity.loadingMore).toBe(false);
    });

    it('page through 30 reminders that fired at 09:00 and an older one, each once, in the server\'s order', async () => {
        // the server's rule (CockpitServlet): newest first by created then id, after before and beforeId when given
        const nine = '2026-11-26T09:00:00.000Z';
        const all = [
            ...Array.from({ length: 30 }, (_, i) => notification(`r${String(i).padStart(2, '0')}`, 0, { kind: 'reminder', created: nine })),
            notification('older', 0, { created: '2026-11-26T08:59:59.000Z' })
        ].sort((a, b) => (b.created.localeCompare(a.created) || b.id.localeCompare(a.id)));
        vi.stubGlobal('fetch', vi.fn(async (url) => {
            const query = new URL(url, 'http://localhost').searchParams;
            requests.push(url);
            if (url.endsWith('/reminders')) {
                return answer(200, { items: [] });
            }
            const before = query.get('before');
            const beforeId = query.get('beforeId');
            const limit = Number(query.get('limit'));
            const after = before ? all.filter((n) => (n.created < before) || ((n.created === before) && (n.id < beforeId))) : all;
            return answer(200, { items: after.slice(0, limit), more: after.length > limit });
        }));
        await activity.refreshActivity();
        let pages = 1;
        while (activity.activity.more) {
            await activity.loadMore();
            expect(++pages).toBeLessThan(5);
        }
        expect(pages).toBe(2);
        expect(activity.activity.notifications.map((n) => n.id)).toEqual(all.map((n) => n.id));
        expect(requests.at(-1)).toBe(`/cockpit/notifications?before=${encodeURIComponent(nine)}&beforeId=r10&limit=20`);
    });

    it('refresh as many as are shown, at most the server\'s 100', async () => {
        const many = Array.from({ length: 120 }, (_, i) => notification(`m${i}`, i));
        serve({
            'GET notifications?limit=100': answer(200, { items: many.slice(0, 100), more: true }),
            'GET reminders': answer(200, { items: [] })
        });
        activity.activity.notifications = many;
        await activity.refreshActivity();
        expect(paths()).toContain('GET notifications?limit=100');
        expect(activity.activity.notifications).toHaveLength(100);
        expect(activity.activity.more).toBe(true);
    });

    it('page once for a double click: a second "Show more" while one is out sends nothing', async () => {
        const older = held(answer(200, { items: [notification('n21', 20)], more: false }));
        serve({
            'GET notifications?limit=20': answer(200, { items: PAGE, more: true }),
            'GET reminders': answer(200, { items: [] }),
            'GET notifications?before=2026-11-26T04%3A41%3A00.000Z&beforeId=n20&limit=20': older
        });
        await activity.refreshActivity();
        const first = activity.loadMore();
        const second = activity.loadMore();
        older.release();
        await Promise.all([first, second]);
        expect(paths().filter((p) => p.includes('before='))).toHaveLength(1);
        expect(activity.activity.notifications.map((n) => n.id).slice(19)).toEqual(['n20', 'n21']);
    });

    it('keep what is shown when "Show more" fails, and can page again', async () => {
        serve({
            'GET notifications?limit=20': answer(200, { items: PAGE, more: true }),
            'GET reminders': answer(200, { items: [] }),
            'GET notifications?before=2026-11-26T04%3A41%3A00.000Z&beforeId=n20&limit=20': [answer(500), answer(200, { items: [notification('n21', 20)], more: false })]
        });
        await activity.refreshActivity();
        await activity.loadMore();
        expect(state.error).toBe('The server could not do that (status 500).');
        expect(activity.activity.notifications).toHaveLength(20);
        expect(activity.activity.more).toBe(true);
        expect(activity.activity.loadingMore).toBe(false);
        await activity.loadMore();
        expect(activity.activity.notifications).toHaveLength(21);
    });

    it('do not page when nothing is shown', async () => {
        serve({});
        await activity.loadMore();
        expect(requests).toEqual([]);
    });

    it('run one at a time: a "Show more" asked for during a refresh waits for it, and pages from what it brought', async () => {
        const firstPage = held(answer(200, { items: PAGE, more: true }));
        serve({
            'GET notifications?limit=20': firstPage,
            'GET reminders': answer(200, { items: [] }),
            'GET notifications?before=2026-11-26T04%3A41%3A00.000Z&beforeId=n20&limit=20': answer(200, { items: [], more: false })
        });
        const refreshed = activity.refreshActivity();
        await vi.waitFor(() => expect(paths()).toContain('GET notifications?limit=20'));
        const more = activity.loadMore();
        // the refresh is still out: after a turn of the event loop, "Show more" has still not been sent
        await new Promise((resolve) => setTimeout(resolve, 0));
        expect(paths().filter((p) => p.includes('before='))).toEqual([]);
        firstPage.release();
        await refreshed;
        await more;
        expect(paths().at(-1)).toBe('GET notifications?before=2026-11-26T04%3A41%3A00.000Z&beforeId=n20&limit=20');
    });

    it('show the error, not "Loading", when the first fetch fails', async () => {
        serve({ 'GET notifications?limit=20': answer(500), 'GET reminders': answer(200, { items: [] }) });
        await activity.refreshActivity();
        expect(activity.activity.loading).toBe(false);
        expect(activity.activity.loaded).toBe(false);
        expect(state.error).toBe('The server could not do that (status 500).');
    });
});

describe('the Errors rule', () => {
    it('a background failure shows, and a later background success clears it', async () => {
        serve({ 'GET counts': [answer(500), answer(200, { activity: 0, messages: 0, inbox: 0 })] });
        await counts.refreshCounts();
        expect(state.error).toBe('The server could not do that (status 500).');
        expect(state.errorByUser).toBe(false);
        await counts.refreshCounts();
        expect(state.error).toBeNull();
    });

    it('a background success that began before a failure (counts and lists fetched together) leaves it', async () => {
        const lists = held(answer(200, { items: [], more: false }));
        serve({
            'GET notifications?limit=20': lists,
            'GET reminders': answer(200, { items: [] }),
            'GET counts': [answer(500), answer(200, { activity: 0, messages: 0, inbox: 0 })]
        });
        const refreshed = activity.refreshActivity();
        await vi.waitFor(() => expect(paths()).toContain('GET notifications?limit=20'));
        await counts.refreshCounts();
        lists.release();
        await refreshed;
        expect(state.error).toBe('The server could not do that (status 500).');
        await counts.refreshCounts();
        expect(state.error).toBeNull();
    });

    it('a user action\'s failure stays through background successes and failures, and through opening the panel', async () => {
        serve({});
        await signedIn();
        routes['POST notifications/read'] = answer(403, { error: 'The security token did not match.' });
        routes['GET counts'] = [answer(200, { activity: 0, messages: 0, inbox: 0 }), answer(500)];
        await activity.markAllRead();
        expect(state.error).toBe('The security token did not match.');
        expect(state.errorByUser).toBe(true);
        await counts.refreshCounts();
        await counts.refreshCounts();
        expect(state.error).toBe('The security token did not match.');
        visibility.openPanel(false);
        expect(state.error).toBe('The security token did not match.');
    });

    it.each([
        ['mark read', 'POST notifications/n1/read', () => activity.markRead(notification('n1', 0))],
        ['mark all read', 'POST notifications/read', () => activity.markAllRead()],
        ['save', 'POST reminders', () => activity.saveReminder({ due: '2027-01-01T00:00:00.000Z', text: 'x', about: null })],
        ['delete', 'POST reminders/r1/delete', () => activity.deleteReminder({ id: 'r1' })],
        ['show more', 'GET notifications?before=2026-11-26T04%3A41%3A00.000Z&beforeId=n20&limit=20', () => activity.loadMore()],
        ['remind me again', 'POST notifications/n1/remind', () => activity.remindAgain(notification('n1', 0, { kind: 'reminder' }), '2027-01-01T00:00:00.000Z')]
    ])('a failed %s stays through the background fetches\' successes: counts and lists', async (label, route, act) => {
        serve({});
        await signedIn();
        routes['GET notifications?limit=20'] = answer(200, { items: PAGE, more: true });
        routes['GET reminders'] = answer(200, { items: [] });
        activity.activity.notifications = [...PAGE];
        routes[route] = answer(400, { error: `The ${label} failed.` });
        await act();
        expect(state.error).toBe(`The ${label} failed.`);
        await counts.refreshCounts();
        await activity.refreshActivity();
        expect(paths().slice(-3)).toEqual(['GET counts', 'GET notifications?limit=20', 'GET reminders']);
        expect(state.error).toBe(`The ${label} failed.`);
        expect(state.errorByUser).toBe(true);
    });

    it('the user\'s next action clears the message as it starts', async () => {
        serve({});
        await signedIn();
        routes['POST notifications/read'] = [answer(500), answer(204)];
        routes['GET counts'] = answer(200, { activity: 0, messages: 0, inbox: 0 });
        await activity.markAllRead();
        expect(state.error).toBe('The server could not do that (status 500).');
        await activity.markAllRead();
        expect(state.error).toBeNull();
    });

    it('opening the panel clears a background fetch\'s message', async () => {
        serve({ 'GET counts': answer(500) });
        await counts.refreshCounts();
        expect(state.error).not.toBeNull();
        visibility.openPanel(false);
        expect(state.error).toBeNull();
    });
});

describe('marking read', () => {
    it('marks all read here but message and mention notifications, which reading their thread marks (Q10 a)', async () => {
        serve({});
        await signedIn();
        routes['POST notifications/read'] = answer(200, {});
        const rows = [notification('n1', 0, { kind: 'system' }), notification('n2', 1, { kind: 'message', link: { thread: 't1' } }),
            notification('n3', 2, { kind: 'mention', link: { thread: 't2' } }), notification('n4', 3, { kind: 'reminder' })];
        activity.activity.notifications = rows;
        await activity.markAllRead();
        expect(activity.activity.notifications.map((n) => Boolean(n.read))).toEqual([true, false, false, true]);
        await vi.waitFor(() => expect(paths()).toEqual(['POST notifications/read', 'GET counts']));
    });

    it('marks the row read here and fetches the counts once the server has', async () => {
        serve({});
        await signedIn();
        routes['POST notifications/n%2F1/read'] = answer(200, {});
        routes['GET counts'] = answer(200, { activity: 0, messages: 0, inbox: 0 });
        const row = notification('n/1', 0);
        await expect(activity.markRead(row)).resolves.toBe(true);
        expect(row.read).not.toBeNull();
        await vi.waitFor(() => expect(paths()).toEqual(['POST notifications/n%2F1/read', 'GET counts']));
    });

    it('changes nothing but the message when the server refuses', async () => {
        serve({});
        await signedIn();
        routes['POST notifications/n1/read'] = answer(404, { error: 'That notification no longer exists.' });
        const row = notification('n1', 0);
        await expect(activity.markRead(row)).resolves.toBe(false);
        expect(row.read).toBeNull();
        expect(paths()).toEqual(['POST notifications/n1/read']);
        expect(state.error).toBe('That notification no longer exists.');
    });
});

describe('Remind me again', () => {
    const DUE = '2026-11-26T06:00:00.000Z';
    const existing = [{ id: 'r1', due: '2026-11-26T05:30:00.000Z', text: 'A' }, { id: 'r2', due: '2026-11-27T00:00:00.000Z', text: 'B' }];

    beforeEach(async () => {
        serve({});
        await signedIn();
        routes['GET counts'] = answer(200, { activity: 0, messages: 0, inbox: 0 });
        activity.activity.reminders = [...existing];
    });

    it('posts {due}, marks the notification read, fetches the counts and lists the answered reminder in due order', async () => {
        routes['POST notifications/n1/remind'] = answer(200, { id: 'r9', due: DUE, text: 'Title n1', about: null, fired: null });
        const row = notification('n1', 0, { kind: 'reminder' });
        await expect(activity.remindAgain(row, DUE)).resolves.toBe(true);
        expect(requests[0].body).toEqual({ due: DUE });
        expect(row.read).not.toBeNull();
        expect(activity.activity.reminders.map((r) => r.id)).toEqual(['r1', 'r9', 'r2']);
        await vi.waitFor(() => expect(paths()).toEqual(['POST notifications/n1/remind', 'GET counts']));
        expect(state.error).toBeNull();
    });

    it('keeps the read time of a notification already read', async () => {
        routes['POST notifications/n1/remind'] = answer(200, { id: 'r9', due: DUE, text: 'Title n1', about: null, fired: null });
        const row = notification('n1', 0, { kind: 'reminder', read: '2026-11-20T00:00:00.000Z' });
        await activity.remindAgain(row, DUE);
        expect(row.read).toBe('2026-11-20T00:00:00.000Z');
    });

    it('takes a 2xx without the reminder as done: the server has acted, so the reminders are fetched instead', async () => {
        routes['POST notifications/n1/remind'] = answer(200, {});
        routes['GET reminders'] = answer(200, { items: [...existing, { id: 'r9', due: DUE, text: 'Title n1' }] });
        const row = notification('n1', 0, { kind: 'reminder' });
        await expect(activity.remindAgain(row, DUE)).resolves.toBe(true);
        expect(row.read).not.toBeNull();
        expect(activity.activity.reminders.map((r) => r.id)).toEqual(['r1', 'r2', 'r9']);
        expect(paths()).toContain('GET reminders');
        expect(state.error).toBeNull();
    });

    it('still counts as done when that fetch fails, and says the reminder was made', async () => {
        routes['POST notifications/n1/remind'] = answer(204);
        routes['GET reminders'] = answer(500);
        const row = notification('n1', 0, { kind: 'reminder' });
        await expect(activity.remindAgain(row, DUE)).resolves.toBe(true);
        expect(row.read).not.toBeNull();
        expect(state.error).toBe('The reminder was saved, but the reminders could not be shown again: The server could not do that (status 500).');
        expect(state.errorByUser).toBe(true);
    });

    it('changes nothing but the message when refused', async () => {
        routes['POST notifications/n1/remind'] = answer(400, { error: 'Only a reminder can remind you again.' });
        const row = notification('n1', 0, { kind: 'reminder' });
        await expect(activity.remindAgain(row, DUE)).resolves.toBe(false);
        expect(row.read).toBeNull();
        expect(activity.activity.reminders).toEqual(existing);
        expect(paths()).toEqual(['POST notifications/n1/remind']);
        expect(state.error).toBe('Only a reminder can remind you again.');
        expect(state.errorByUser).toBe(true);
    });
});

describe('saving a reminder', () => {
    it('counts as saved when the list cannot be fetched afterwards, and says so', async () => {
        serve({});
        await signedIn();
        routes['POST reminders'] = answer(200, { id: 'r1' });
        routes['GET reminders'] = new TypeError('Failed to fetch');
        await expect(activity.saveReminder({ due: '2027-01-01T00:00:00.000Z', text: 'x', about: null })).resolves.toBe(true);
        expect(state.error).toBe('The reminder was saved, but the reminders could not be shown again: The cockpit could not reach the server.');
    });
});
