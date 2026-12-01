// @vitest-environment jsdom
// The Messages tab's data and rules, src/cockpit/messages.js: the merge by id of a thread's newest page into what is
// held (plan_c2 "The Messages tab"), the draft keys, the directory's latest-wins search, opening a thread (and marking
// it read), a background refresh that marks read only when it brought something new, paging older messages, posting
// (the first post about a record makes its thread), and the thread actions. fetch is stubbed with a small server:
// each test says what it answers.
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import { ENGLISH } from '../src/cockpit/strings.js';
import { answer, held } from './support/server.js';

let state;
let messages;
let requests;
let routes;

/**
 * The server: routes maps "METHOD path" (with its query, or without it) to a Response, a held answer, or a list taken
 * in turn.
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
        return next.promise ?? next.clone();
    }));
}

const paths = () => requests.map((r) => `${r.method} ${r.path}`);
const ok = (body) => answer(200, body, 'token');

/** A message as the server sends it, created minutes before 27 Nov 2026 05:00 UTC. */
function message(id, minutes, extra = {}) {
    return { id, thread: 't1', author: { id: 'u2', name: 'Priya' }, text: `Text ${id}`, mentions: [], about: null,
        created: new Date(Date.parse('2026-11-27T05:00:00Z') - (minutes * 60000)).toISOString(), edited: null, deleted: false,
        editableUntil: null, ...extra };
}

/** A thread as the server sends it. */
function thread(id, extra = {}) {
    return { id, kind: 'channel', name: `Thread ${id}`, members: 3, member: true, owner: false, unread: 2, muted: false, notifyAll: false,
        last: '2026-11-27T05:00:00Z', about: null, ...extra };
}

/** A page of messages, newest first. */
const page = (items, more = false, readUpTo = null) => ({ items, more, readUpTo });
/** Message ids, as held (oldest first). */
const ids = () => messages.messages.open.items.map((m) => m.id);

beforeEach(async () => {
    vi.resetModules();
    ({ state } = await import('../src/cockpit/state.js'));
    state.strings = ENGLISH;
    messages = await import('../src/cockpit/messages.js');
    // the first answer brings the session's CSRF token, which every POST waits for (server.js)
    requests = [];
    serve({ 'GET counts': ok({ activity: 0, messages: 0, inbox: 0 }) });
    await (await import('../src/cockpit/server.js')).call('counts');
    requests = [];
    sessionStorage.clear();
});

afterEach(() => {
    vi.unstubAllGlobals();
    vi.restoreAllMocks();
});

describe('merging the newest page by id', () => {
    const held = [message('m1', 50), message('m2', 40), message('m3', 30), message('m4', 20), message('m5', 10)];

    it('replaces what changed, adds what is new, drops what has gone inside the page, and keeps the older ones', () => {
        const edited = { ...held[3], text: 'Edited', edited: '2026-11-27T04:45:00Z' };
        const merged = messages.merge(held, { items: [message('m6', 5), edited, held[1]], more: true });
        expect(merged.items.map((m) => m.id)).toEqual(['m1', 'm2', 'm4', 'm6']);
        expect(merged.items[2].text).toBe('Edited');
        expect(merged.replaced).toBe(false);
        expect(merged.added).toBe(true);
    });

    it('says nothing was added when the page holds only messages held already', () => {
        const merged = messages.merge(held, { items: [held[4], held[3]], more: true });
        expect(merged.items.map((m) => m.id)).toEqual(['m1', 'm2', 'm3', 'm4', 'm5']);
        expect(merged.added).toBe(false);
    });

    it('replaces the list with a page that is the whole thread, or that does not overlap what is held', () => {
        const whole = messages.merge(held, { items: [held[4], held[2]], more: false });
        expect(whole.items.map((m) => m.id)).toEqual(['m3', 'm5']);
        expect(whole.replaced).toBe(true);
        const gap = messages.merge(held, { items: [message('m9', 1), message('m8', 2)], more: true });
        expect(gap.items.map((m) => m.id)).toEqual(['m8', 'm9']);
        expect(gap.replaced).toBe(true);
        expect(messages.merge([], { items: [held[0]], more: true }).items.map((m) => m.id)).toEqual(['m1']);
        expect(messages.merge(held, { items: [], more: false }).items).toEqual([]);
    });

    it('orders messages of one second by id, as the server pages them (plan decision 63)', () => {
        const tied = [message('ma', 10), message('mb', 10), message('mc', 10)];
        const merged = messages.merge(tied, { items: [message('md', 10), tied[2], tied[1]], more: true });
        expect(merged.items.map((m) => m.id)).toEqual(['ma', 'mb', 'mc', 'md']);
    });
});

describe('drafts', () => {
    it('are kept per user and thread, or per user and record before its discussion has a thread', () => {
        expect(messages.draftKey('u1', { id: 't1' })).toBe('skyve-cockpit-draft:u1:t1');
        expect(messages.draftKey('u2', { id: 't1' })).toBe('skyve-cockpit-draft:u2:t1');
        expect(messages.draftKey('u1', { about: { module: 'time', document: 'Timesheet', bizId: 'ts1', bizKey: 'Week' } }))
            .toBe('skyve-cockpit-draft:u1:record:time.Timesheet.ts1');
        expect(messages.draftKey('u1', { about: { module: 'time', document: 'Timesheet', bizId: 'ts1' }, id: 't9' })).toBe('skyve-cockpit-draft:u1:t9');
    });

    it('are kept in sessionStorage with the people chosen and the record linked, and an empty one is forgotten', () => {
        const draft = { text: 'Half a thought for @Tom', chosen: [{ id: 'u3', name: 'Tom' }], linked: { link: { module: 'm', document: 'd', bizId: 'b' }, text: 'B' } };
        messages.saveDraft('skyve-cockpit-draft:u1:t1', draft);
        expect(JSON.parse(sessionStorage.getItem('skyve-cockpit-draft:u1:t1'))).toEqual(draft);
        expect(messages.loadDraft('skyve-cockpit-draft:u1:t1')).toEqual(draft);
        expect(messages.loadDraft('skyve-cockpit-draft:u2:t1')).toEqual({ text: '', chosen: [], linked: null });
        messages.saveDraft('skyve-cockpit-draft:u1:t1', { text: '' });
        expect(sessionStorage.getItem('skyve-cockpit-draft:u1:t1')).toBeNull();
        sessionStorage.setItem('skyve-cockpit-draft:u1:t2', 'not a draft');
        expect(messages.loadDraft('skyve-cockpit-draft:u1:t2')).toEqual({ text: '', chosen: [], linked: null });
    });

    it('do without storage that throws (a private window, blocked site data)', () => {
        vi.spyOn(Storage.prototype, 'getItem').mockImplementation(() => {
            throw new DOMException('blocked', 'SecurityError');
        });
        vi.spyOn(Storage.prototype, 'setItem').mockImplementation(() => {
            throw new DOMException('full', 'QuotaExceededError');
        });
        expect(messages.loadDraft('skyve-cockpit-draft:u1:t1').text).toBe('');
        expect(() => messages.saveDraft('skyve-cockpit-draft:u1:t1', { text: 'x', chosen: [], linked: null })).not.toThrow();
    });
});

describe('why a person cannot be mentioned or chosen', () => {
    it('says "not a member" for not_member and "cannot read this record" for any other reason', () => {
        expect(messages.reasonText('not_member')).toBe('not a member');
        expect(messages.reasonText('cannot_read')).toBe('cannot read this record');
    });
});

describe('the directory', () => {
    it('sends the context, and the latest search wins over a slow earlier one', async () => {
        const slow = held(ok({ items: [{ id: 'u2', name: 'Priya', canMention: true, reason: null }] }));
        serve({
            'GET users?q=p&thread=t1': slow,
            'GET users?q=pr&thread=t1': ok({ items: [{ id: 'u3', name: 'Pradeep', canMention: false, reason: 'not_member' }] }),
            'GET users?q=a&module=time&document=Timesheet&bizId=ts1': ok({ items: [] }),
            'GET users?q=a': ok({ items: [] })
        });
        const search = messages.directory();
        const first = search('p', { thread: 't1' });
        const second = await search('pr', { thread: 't1' });
        slow.release();
        expect(await first).toBeNull();
        expect(second.map((u) => u.name)).toEqual(['Pradeep']);
        expect(await search('a', { about: { module: 'time', document: 'Timesheet', bizId: 'ts1' } })).toEqual([]);
        expect(await messages.directory()('a', null)).toEqual([]);
    });
});

describe('opening a thread', () => {
    it('fetches the thread and its newest page, holds them oldest first, keeps readUpTo, and marks it read', async () => {
        serve({
            'GET threads/t1': ok(thread('t1')),
            'GET threads/t1/messages?limit=30': ok(page([message('m2', 5), message('m1', 10)], true, '2026-11-27T04:52:00Z')),
            'POST threads/t1/read': ok({}),
            'GET counts': ok({ activity: 0, messages: 0, inbox: 0 })
        });
        messages.messages.threads = [thread('t1')];
        state.thread = { id: 't1' };
        await messages.loadThread();
        expect(ids()).toEqual(['m1', 'm2']);
        expect(messages.messages.open.more).toBe(true);
        expect(messages.messages.open.newSince).toBe('2026-11-27T04:52:00Z');
        expect(paths()).toContain('POST threads/t1/read');
        expect(messages.messages.open.thread.unread).toBe(0);
        expect(messages.messages.threads[0].unread).toBe(0);
        await vi.waitFor(() => expect(paths()).toContain('GET counts'));
    });

    it('marks nothing read for a reader of a record thread who has not joined', async () => {
        serve({
            'GET threads/t1': ok(thread('t1', { kind: 'record', member: false, unread: 0 })),
            'GET threads/t1/messages?limit=30': ok(page([message('m1', 10)]))
        });
        state.thread = { id: 't1' };
        await messages.loadThread();
        expect(ids()).toEqual(['m1']);
        expect(paths()).not.toContain('POST threads/t1/read');
    });

    it('shows the list again with the server\'s message, which stays, when the thread cannot be had', async () => {
        serve({
            'GET threads/nope': answer(404, { error: 'That conversation was not found.' }, 'token'),
            'GET threads/nope/messages?limit=30': answer(404, { error: 'That conversation was not found.' }, 'token')
        });
        state.thread = { id: 'nope' };
        await messages.loadThread();
        expect(state.thread).toBeNull();
        expect(state.error).toBe('That conversation was not found.');
        expect(state.errorByUser).toBe(true);
    });

    it('drops the answers for a thread opened before another', async () => {
        const slow = held(ok(thread('t1')));
        serve({
            'GET threads/t1': slow,
            'GET threads/t1/messages?limit=30': ok(page([message('m1', 10)])),
            'GET threads/t2': ok(thread('t2', { member: false })),
            'GET threads/t2/messages?limit=30': ok(page([message('m9', 1)]))
        });
        state.thread = { id: 't1' };
        const first = messages.loadThread();
        state.thread = { id: 't2' };
        const second = messages.loadThread();
        slow.release();
        await Promise.all([first, second]);
        expect(messages.messages.open.thread.id).toBe('t2');
        expect(ids()).toEqual(['m9']);
    });

    it('has nothing to fetch for a record\'s discussion not started', async () => {
        serve({});
        state.thread = { about: { module: 'time', document: 'Timesheet', bizId: 'ts1', bizKey: 'Week' } };
        await messages.loadThread();
        expect(messages.messages.open.loaded).toBe(true);
        expect(requests).toEqual([]);
    });
});

describe('a background refresh of the open thread', () => {
    /** Opens t1, held with m1 and m2, on screen. */
    async function opened(more = false) {
        serve({
            'GET threads/t1': ok(thread('t1', { unread: 0 })),
            'GET threads/t1/messages?limit=30': ok(page([message('m2', 5), message('m1', 10)], more)),
            'POST threads/t1/read': ok({}),
            'GET counts': ok({ activity: 0, messages: 0, inbox: 0 })
        });
        Object.assign(state, { mounted: true, loaded: true, open: true, tab: 'messages', thread: { id: 't1' } });
        await messages.loadThread();
        requests = [];
    }

    it('merges the newest page and marks the thread read when it brought a message not shown', async () => {
        await opened();
        routes['GET threads/t1/messages?limit=30'] = ok(page([message('m3', 1), message('m2', 5), message('m1', 10)]));
        await messages.refreshThread();
        expect(ids()).toEqual(['m1', 'm2', 'm3']);
        expect(paths().slice(0, 3)).toEqual(['GET threads/t1', 'GET threads/t1/messages?limit=30', 'POST threads/t1/read']);
    });

    it('does not mark it read when the page brought nothing new (the push its own read causes)', async () => {
        await opened();
        await messages.refreshThread();
        expect(paths()).toEqual(['GET threads/t1', 'GET threads/t1/messages?limit=30']);
    });

    it.each([
        ['the panel is closed', { open: false }],
        ['another tab shows', { tab: 'activity' }],
        ['the panel is being loaded again, with other strings', { loaded: false }]
    ])('does not mark it read when the thread is not on screen, as %s', async (what, change) => {
        await opened();
        Object.assign(state, change);
        routes['GET threads/t1/messages?limit=30'] = ok(page([message('m3', 1), message('m2', 5), message('m1', 10)]));
        await messages.refreshThread();
        expect(ids()).toEqual(['m1', 'm2', 'm3']);
        expect(paths()).not.toContain('POST threads/t1/read');
    });

    it('keeps what is shown, and shows the message, when the fetch fails, and clears it on a later success', async () => {
        await opened();
        routes['GET threads/t1'] = [answer(500, { error: 'Down' }, 'token'), ok(thread('t1', { unread: 0 }))];
        await messages.refreshThread();
        expect(ids()).toEqual(['m1', 'm2']);
        expect(state.error).toBe('Down');
        await messages.refreshThread();
        expect(state.error).toBeNull();
    });
});

describe('older messages', () => {
    it('are fetched before the oldest held, by its created time and id, added above, and repeats dropped', async () => {
        serve({
            'GET threads/t1': ok(thread('t1', { unread: 0 })),
            'GET threads/t1/messages?limit=30': ok(page([message('m2', 5), message('m1', 10)], true)),
            'POST threads/t1/read': ok({}),
            'GET counts': ok({ activity: 0, messages: 0, inbox: 0 })
        });
        state.thread = { id: 't1' };
        await messages.loadThread();
        const oldest = message('m1', 10);
        routes[`GET threads/t1/messages?before=${encodeURIComponent(oldest.created)}&beforeId=m1&limit=30`] =
            ok(page([oldest, message('m0', 20), message('mz', 30)], false));
        expect(await messages.loadOlder()).toBe(true);
        expect(ids()).toEqual(['mz', 'm0', 'm1', 'm2']);
        expect(messages.messages.open.more).toBe(false);
        expect(await messages.loadOlder()).toBe(false);
    });
});

describe('posting', () => {
    const posted = (extra = {}) => ({ message: message('m9', 0, { author: { id: 'u1', name: 'Me' }, editableUntil: '2026-11-27T05:15:00Z' }),
        thread: thread('t1', { unread: 0, last: '2026-11-27T05:00:00Z' }), dropped: [], ...extra });

    it('sends the thread, the text, the mentions and the link, adds the message and puts the thread first', async () => {
        serve({ 'POST messages': ok(posted({ dropped: [{ id: 'u5', name: 'Sam', reason: 'not_member' }] })) });
        state.thread = { id: 't1' };
        messages.messages.open.items = [message('m1', 10)];
        messages.messages.threads = [thread('t0'), thread('t1')];
        const answered = await messages.post('Hi @Sam', ['u5'], { module: 'time', document: 'Timesheet', bizId: 'ts1' });
        expect(requests[0].body).toEqual({ thread: 't1', about: null, text: 'Hi @Sam', mentions: ['u5'], link: { module: 'time', document: 'Timesheet', bizId: 'ts1' } });
        expect(answered.message.id).toBe('m9');
        expect(ids()).toEqual(['m1', 'm9']);
        expect(messages.messages.threads.map((t) => t.id)).toEqual(['t1', 't0']);
        expect(messages.messages.open.notices.m9).toEqual([{ id: 'u5', name: 'Sam', reason: 'not_member' }]);
    });

    it('makes a record\'s thread with its first post: the same discussion gains the id, and is not opened again', async () => {
        serve({ 'POST messages': ok(posted({ thread: thread('t7', { kind: 'record', unread: 0 }) })) });
        const about = { module: 'time', document: 'Timesheet', bizId: 'ts1', bizKey: 'Week' };
        const target = { about };
        state.thread = target;
        messages.messages.record = { about, thread: null };
        await messages.post('First', [], null);
        expect(requests[0].body).toEqual({ thread: null, about: { module: 'time', document: 'Timesheet', bizId: 'ts1' }, text: 'First', mentions: [], link: null });
        expect(state.thread.id).toBe('t7');
        expect(state.thread.about).toEqual(about);
        expect(messages.messages.record.thread.id).toBe('t7');
        expect(messages.messages.open.thread.id).toBe('t7');
        expect(ids()).toEqual(['m9']);
        expect(paths()).toEqual(['POST messages']);
    });

    it('changes nothing but the message shown when it fails, and answers null', async () => {
        serve({ 'POST messages': answer(400, { error: 'Write something before you send.' }, 'token') });
        state.thread = { id: 't1' };
        messages.messages.open.items = [message('m1', 10)];
        expect(await messages.post(' ', [], null)).toBeNull();
        expect(ids()).toEqual(['m1']);
        expect(state.error).toBe('Write something before you send.');
    });

    it('takes an answer without the message or the thread as the panel\'s own failure', async () => {
        vi.spyOn(console, 'error').mockImplementation(() => {});
        serve({ 'POST messages': ok({ message: null }) });
        state.thread = { id: 't1' };
        expect(await messages.post('Hi', [], null)).toBeNull();
        expect(state.error).toBe(ENGLISH['cockpit.error.unexpected']);
    });
});

describe('editing and deleting', () => {
    it('changes the text here once the server has, and fetches the thread again', async () => {
        serve({
            'POST messages/m1/edit': ok({}),
            'GET threads/t1': ok(thread('t1')),
            'GET threads/t1/messages?limit=30': ok(page([message('m1', 10, { text: 'Fixed', edited: '2026-11-27T05:00:00Z' })]))
        });
        state.thread = { id: 't1' };
        const held = message('m1', 10);
        messages.messages.open = { ...messages.messages.open, items: [held], loaded: true };
        expect(await messages.editMessage(messages.messages.open.items[0], 'Fixed')).toBe(true);
        expect(requests[0]).toEqual({ method: 'POST', path: 'messages/m1/edit', body: { text: 'Fixed' } });
        expect(messages.messages.open.items[0].text).toBe('Fixed');
        await vi.waitFor(() => expect(paths()).toContain('GET threads/t1/messages?limit=30'));
    });

    it('takes a message deleted inside its window away here once the server has, and keeps it when the server refuses', async () => {
        serve({
            'POST messages/m1/delete': [answer(404, { error: 'That message was not found.' }, 'token'), ok({})],
            'GET threads/t1': ok(thread('t1')),
            'GET threads/t1/messages?limit=30': ok(page([]))
        });
        state.thread = { id: 't1' };
        const inWindow = message('m1', 1, { editableUntil: new Date(Date.now() + 600000).toISOString() });
        messages.messages.open = { ...messages.messages.open, items: [inWindow], loaded: true };
        expect(await messages.deleteMessage(messages.messages.open.items[0])).toBe(false);
        expect(ids()).toEqual(['m1']);
        expect(state.error).toBe('That message was not found.');
        expect(await messages.deleteMessage(messages.messages.open.items[0])).toBe(true);
        expect(ids()).toEqual([]);
    });

    it('shows a message deleted after its window as deleted here, without its text (decision 8)', async () => {
        serve({
            'POST messages/m1/delete': ok({}),
            'GET threads/t1': ok(thread('t1')),
            'GET threads/t1/messages?limit=30': ok(page([message('m1', 60, { deleted: true, text: null })]))
        });
        state.thread = { id: 't1' };
        messages.messages.open = { ...messages.messages.open, items: [message('m1', 60)], loaded: true };
        expect(await messages.deleteMessage(messages.messages.open.items[0])).toBe(true);
        expect(ids()).toEqual(['m1']);
        expect(messages.messages.open.items[0]).toMatchObject({ deleted: true, text: null, editableUntil: null });
    });
});

describe('the thread\'s actions', () => {
    beforeEach(() => {
        state.thread = { id: 't1' };
        messages.messages.threads = [thread('t1'), thread('t2')];
    });

    it('mute: sends the setting, takes the thread as the server has it, and fetches the counts', async () => {
        serve({
            'POST threads/t1/settings': ok({}),
            'GET threads/t1': ok(thread('t1', { muted: true })),
            'GET counts': ok({ activity: 0, messages: 1, inbox: 0 })
        });
        expect(await messages.changeSettings({ muted: true })).toBe(true);
        expect(requests[0].body).toEqual({ muted: true });
        expect(messages.messages.open.thread.muted).toBe(true);
        expect(messages.messages.threads[0].muted).toBe(true);
        await vi.waitFor(() => expect(state.counts.messages).toBe(1));
    });

    it('leave: the thread leaves the list and the list shows again; a refusal changes nothing', async () => {
        serve({
            'POST threads/t1/leave': [answer(409, { error: 'Hand the channel to someone else before you leave it.' }, 'token'), ok({})],
            'GET counts': ok({ activity: 0, messages: 0, inbox: 0 })
        });
        expect(await messages.leave()).toBe(false);
        expect(state.thread).toEqual({ id: 't1' });
        expect(await messages.leave()).toBe(true);
        expect(state.thread).toBeNull();
        expect(messages.messages.threads.map((t) => t.id)).toEqual(['t2']);
    });

    it('members: lists them, and a change or a hand-over sends its body and fetches the thread and the members again', async () => {
        serve({
            'GET threads/t1/members': ok({ items: [{ id: 'u1', name: 'Me', owner: true }] }),
            'POST threads/t1/members': ok({}),
            'POST threads/t1/owner': ok({}),
            'GET threads/t1': ok(thread('t1', { members: 4 }))
        });
        expect(await messages.loadMembers()).toBe(true);
        expect(messages.messages.members).toEqual([{ id: 'u1', name: 'Me', owner: true }]);
        expect(await messages.changeMembers({ add: ['u4'] })).toBe(true);
        expect(requests.find((r) => r.path === 'threads/t1/members' && r.method === 'POST').body).toEqual({ add: ['u4'], remove: [] });
        expect(messages.messages.open.thread.members).toBe(4);
        expect(await messages.handOver('u4')).toBe(true);
        expect(requests.find((r) => r.path === 'threads/t1/owner').body).toEqual({ user: 'u4' });
        expect(paths().filter((p) => p === 'GET threads/t1/members')).toHaveLength(3);
    });

    it('new: shows the thread the server answers, listed first when it is new', async () => {
        serve({ 'POST threads': [ok(thread('t9')), ok(thread('t2'))] });
        state.thread = null;
        expect(await messages.createThread({ kind: 'channel', title: 'Ops', members: ['u3'] })).toBe(true);
        expect(requests[0].body).toEqual({ kind: 'channel', title: 'Ops', members: ['u3'] });
        expect(state.thread).toEqual({ id: 't9' });
        expect(messages.messages.threads.map((t) => t.id)).toEqual(['t9', 't1', 't2']);
        expect(await messages.createThread({ kind: 'direct', user: 'u2' })).toBe(true);
        expect(messages.messages.threads.map((t) => t.id)).toEqual(['t9', 't1', 't2']);
    });
});

describe('the thread list', () => {
    it('searches with q from one page, drops an answer for a search the box no longer holds, and pages after the last', async () => {
        const slow = held(ok({ items: [thread('t5')], more: false }));
        serve({
            'GET threads?limit=20': ok({ items: [thread('t1'), thread('t2', { last: '2026-11-27T04:00:00Z' })], more: true }),
            'GET threads?q=ops&limit=20': slow,
            'GET threads?q=opsx&limit=20': ok({ items: [], more: false }),
            [`GET threads?before=${encodeURIComponent('2026-11-27T04:00:00Z')}&beforeId=t2&limit=20`]: ok({ items: [thread('t2'), thread('t3')], more: false })
        });
        await messages.refreshThreads();
        await messages.loadMoreThreads();
        expect(messages.messages.threads.map((t) => t.id)).toEqual(['t1', 't2', 't3']);
        messages.messages.q = 'ops';
        const first = messages.refreshThreads();
        messages.messages.q = 'opsx';
        const second = messages.refreshThreads();
        slow.release();
        await Promise.all([first, second]);
        expect(messages.messages.threads).toEqual([]);
        expect(paths()).toContain('GET threads?q=opsx&limit=20');
    });

    it('fetches "This record" for the open record only, and clears it when the record changes', async () => {
        serve({
            'GET threads/record?module=time&document=Timesheet&bizId=ts1': ok({ thread: thread('t1', { kind: 'record' }) }),
            'GET threads/record?module=admin&document=Contact&bizId=c9': answer(500, { error: 'Down' }, 'token')
        });
        state.context = { module: 'time', document: 'Timesheet', bizId: 'ts1', bizKey: 'Week' };
        await messages.refreshRecordThread();
        expect(messages.messages.record.thread.id).toBe('t1');
        expect(messages.messages.record.about.bizKey).toBe('Week');
        state.context = { module: 'admin', document: 'Contact', bizId: 'c9', bizKey: 'Ada' };
        await messages.refreshRecordThread();
        expect(messages.messages.record).toBeNull();
        state.context = { module: 'admin', document: 'Contact', bizId: null, bizKey: null };
        await messages.refreshRecordThread();
        expect(messages.messages.record).toBeNull();
        // the hosts send a new record's bizId, with persisted false: it offers no discussion, and nothing is asked
        state.context = { module: 'admin', document: 'Contact', bizId: 'new1', bizKey: null, persisted: false };
        await messages.refreshRecordThread();
        expect(messages.messages.record).toBeNull();
        expect(requests).toHaveLength(2);
    });
});
