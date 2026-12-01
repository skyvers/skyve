// @vitest-environment jsdom
// The dev page's stand-in (src/cockpit/standin.js) answers the messaging calls in plan_c2's shapes, statuses and texts
// ("The /cockpit calls"), so that the panel meets on the dev page what CockpitServlet will answer. The server side is
// S10's; until it is merged these follow the plan, and its H2 servlet test is the one to follow after. The stand-in is
// loaded fresh for each test, so it starts with its own seed.
import { beforeEach, describe, expect, it, vi } from 'vitest';

const MINUTE = 60000;
let standIn;
let changed;

/** Calls the stand-in as the panel would: JSON POSTs with the session's token. */
async function call(method, path, body) {
    const headers = {};
    if (body !== undefined) {
        headers['Content-Type'] = 'application/json';
        headers['X-CSRF-TOKEN'] = standIn.server.token;
    }
    const response = await fetch(`/skyve/cockpit/${path}`, { method, headers, body: (body === undefined) ? undefined : JSON.stringify(body) });
    const text = await response.text();
    return { status: response.status, json: text ? JSON.parse(text) : undefined };
}

const get = (path) => call('GET', path);
const post = (path, body = {}) => call('POST', path, body);

/** Expects a refusal: the status and the server's message. */
function expectError(result, status, message) {
    expect(result.status).toBe(status);
    expect(result.json).toEqual({ error: message });
}

const titled = (title) => standIn.server.threads.find((t) => t.title === title);
const record = (bizId) => standIn.server.threads.find((t) => t.about?.bizId === bizId);
const direct = () => standIn.server.threads.find((t) => t.kind === 'direct');
/** The user's own membership of a thread. */
const mine = (thread) => standIn.server.members.find((m) => (m.threadId === thread.id) && (m.userId === 'u1'));
/** A message the user wrote in a thread minutes ago, as the stand-in holds them. */
function written(thread, minutes, author = 'u1') {
    const created = Math.floor((Date.now() - (minutes * MINUTE)) / 1000) * 1000;
    const message = { id: `mx${minutes}${author}`, threadId: thread.id, author: { id: author, name: author }, text: 'Mine', mentions: [], about: null,
        created, edited: null, deleted: false };
    standIn.server.messages.push(message);
    return message;
}

beforeEach(async () => {
    vi.resetModules();
    changed = vi.fn();
    window.SKYVE = { cockpit: { changed } };
    await import('../src/cockpit/standin.js');
    standIn = window.cockpitStandIn;
});

describe('threads', () => {
    it('lists the user\'s threads in the thread shape, most recent first, leaving out empty threads but channels', async () => {
        const { json } = await get('threads?limit=100');
        expect(Object.keys(json.items[0]).sort()).toEqual(['about', 'id', 'kind', 'last', 'member', 'members', 'muted', 'name', 'notifyAll', 'owner', 'unread']);
        expect(json.items[0]).toMatchObject({ name: 'Release planning', kind: 'channel', members: 3, member: true, owner: true, unread: 1, about: null });
        expect(json.items.map((t) => t.last)).toEqual([...json.items.map((t) => t.last)].sort().reverse());
        expect(json.items.find((t) => t.kind === 'direct').name).toBe('Priya Shah');
        expect(json.items.find((t) => t.name === 'Week ending 15 Nov').about).toEqual({ module: 'time', document: 'Timesheet', bizId: 'ts0',
            bizKey: 'Week ending 15 Nov', deleted: true, access: 'here' });
        expect(json.items.map((t) => t.name)).toContain('Empty channel');
        standIn.server.threads.push({ id: 'tq', kind: 'direct', title: null, ownerUserId: null, about: null, created: 0, last: 0 });
        standIn.server.members.push({ threadId: 'tq', userId: 'u1', lastRead: null, unread: 0, muted: false, notifyAll: false });
        expect((await get('threads?limit=100')).json.items.map((t) => t.id)).not.toContain('tq');
    });

    it('names a direct thread whose other person no longer exists "Direct message", as the server does', async () => {
        const thread = direct();
        expect((await get(`threads/${thread.id}`)).json.name).toBe('Priya Shah');
        standIn.server.users = standIn.server.users.filter((u) => u.id !== 'u2');
        expect((await get(`threads/${thread.id}`)).json.name).toBe('Direct message');
    });

    it('pages by (last, id) without a skip or a repeat across equal times, and matches q in the name', async () => {
        for (const t of standIn.server.threads.filter((thread) => thread.title?.startsWith('Team'))) {
            t.last = 1700000000000;
        }
        const shown = [];
        let last = null;
        let more = true;
        while (more) {
            const query = last ? `before=${encodeURIComponent(last.last)}&beforeId=${last.id}&limit=3` : 'limit=3';
            const page = (await get(`threads?${query}`)).json;
            shown.push(...page.items.map((t) => t.id));
            last = page.items.at(-1);
            more = page.more;
        }
        expect(shown).toHaveLength(23);
        expect(new Set(shown).size).toBe(23);
        expect((await get('threads?q=TEAM%201&limit=100')).json.items).toHaveLength(8);
        expectError(await get('threads?before=yesterday&beforeId=t1'), 400, 'The page asked for is not valid.');
        expectError(await get('threads?beforeId=t1'), 400, 'The page asked for is not valid.');
    });

    it('answers a record\'s thread, none, or 404 for a record the user cannot read; and a thread by id or 404', async () => {
        expect((await get('threads/record?module=time&document=Timesheet&bizId=ts1')).json.thread.id).toBe(record('ts1').id);
        expect((await get('threads/record?module=admin&document=Contact&bizId=c9')).json).toEqual({ thread: null });
        expectError(await get('threads/record?module=admin&document=Contact&bizId=secret'), 404, 'That conversation was not found.');
        expectError(await get('threads/record?module=admin'), 400, 'The request is not valid.');
        expect((await get(`threads/${titled('Long thread').id}`)).json.name).toBe('Long thread');
        expectError(await get('threads/nope'), 404, 'That conversation was not found.');
    });

    it('lets a reader read a record thread they have not joined, but a deleted record\'s only its members, and a channel only its members', async () => {
        const readable = record('ts1');
        standIn.server.members = standIn.server.members.filter((m) => !((m.threadId === readable.id) && (m.userId === 'u1')));
        expect((await get(`threads/${readable.id}`)).json).toMatchObject({ member: false, unread: 0 });
        expect((await get(`threads/${readable.id}/messages`)).json.readUpTo).toBeNull();
        expect((await post(`threads/${readable.id}/read`)).status).toBe(200);
        const gone = record('ts0');
        expect((await get(`threads/${gone.id}`)).status).toBe(200);
        standIn.server.members = standIn.server.members.filter((m) => m.threadId !== gone.id);
        expectError(await get(`threads/${gone.id}`), 404, 'That conversation was not found.');
        const channel = titled('Muted channel');
        standIn.server.members = standIn.server.members.filter((m) => !((m.threadId === channel.id) && (m.userId === 'u1')));
        expectError(await get(`threads/${channel.id}/messages`), 404, 'That conversation was not found.');
        expectError(await get(`threads/${channel.id}/members`), 404, 'That conversation was not found.');
    });

    it('makes a direct thread once, a channel owned by its maker, and refuses a bad title, a bad person or a full channel', async () => {
        const first = await post('threads', { kind: 'direct', user: 'u2' });
        expect(first.json.id).toBe(direct().id);
        const made = await post('threads', { kind: 'direct', user: 'u7' });
        expect(made.json).toMatchObject({ kind: 'direct', name: 'Grace Hopper', members: 2 });
        expect((await post('threads', { kind: 'direct', user: 'u7' })).json.id).toBe(made.json.id);
        const channel = await post('threads', { kind: 'channel', title: '  Ops  ', members: ['u3', 'u4'] });
        expect(channel.json).toMatchObject({ kind: 'channel', name: 'Ops', owner: true, members: 3 });
        expectError(await post('threads', { kind: 'channel', title: ' ', members: [] }), 400, 'A channel needs a name of 1 to 100 characters.');
        expectError(await post('threads', { kind: 'channel', title: 'x'.repeat(101), members: [] }), 400, 'A channel needs a name of 1 to 100 characters.');
        expectError(await post('threads', { kind: 'channel', title: 'Ops', members: ['u1x'] }), 400, 'That person cannot be added.');
        expectError(await post('threads', { kind: 'direct', user: 'u1' }), 400, 'That person cannot be added.');
        expectError(await post('threads', { kind: 'record' }), 400, 'The request is not valid.');
        const crowd = Array.from({ length: 500 }, (_, i) => `p${i}`);
        standIn.server.users.push(...crowd.map((id) => ({ id, name: id, userName: id, readsRecords: true })));
        expectError(await post('threads', { kind: 'channel', title: 'Crowd', members: crowd }), 409, 'A channel can have at most 500 members.');
    });
});

describe('messages', () => {
    it('pages a thread newest first in the message shape, by (created, id) across equal times, with readUpTo', async () => {
        const long = titled('Long thread');
        const first = (await get(`threads/${long.id}/messages`)).json;
        expect(Object.keys(first.items[0]).sort()).toEqual(['about', 'author', 'created', 'deleted', 'editableUntil', 'edited', 'id', 'links', 'mentions', 'text', 'thread']);
        expect(first.items).toHaveLength(30);
        expect(first.more).toBe(true);
        expect(first.readUpTo).toBe(new Date(mine(long).lastRead).toISOString().replace('.000Z', 'Z'));
        const shown = [...first.items];
        let page = first;
        while (page.more) {
            const oldest = page.items.at(-1);
            page = (await get(`threads/${long.id}/messages?before=${encodeURIComponent(oldest.created)}&beforeId=${oldest.id}`)).json;
            shown.push(...page.items);
        }
        expect(shown).toHaveLength(75);
        expect(new Set(shown.map((m) => m.id)).size).toBe(75);
        // created, then id, both descending: the five seeded at one second (the 29th to the 33rd newest) straddle the first page
        const order = (a, b) => (Date.parse(b.created) - Date.parse(a.created)) || ((b.id < a.id) ? -1 : 1);
        expect(shown).toEqual([...shown].sort(order));
        expect(new Set(first.items.slice(28).map((m) => m.created)).size).toBe(1);
        expect(shown[30].created).toBe(shown[29].created);
    });

    it('never gives a deleted message\'s text, and gives editableUntil only for the user\'s own inside the window', async () => {
        const channel = titled('Release planning');
        const items = (await get(`threads/${channel.id}/messages?limit=100`)).json.items;
        const deleted = items.find((m) => m.deleted);
        expect(deleted.text).toBeNull();
        expect(deleted.editableUntil).toBeNull();
        const editable = items.filter((m) => m.editableUntil);
        expect(editable.map((m) => m.text)).toEqual(['I will look this afternoon.']);
        expect(Date.parse(editable[0].editableUntil) - Date.parse(editable[0].created)).toBe(15 * MINUTE);
    });

    it('marks a thread read: the counter and the thread\'s notifications, and pushes messages and activity', async () => {
        const channel = titled('Release planning');
        const notification = standIn.notifyMessage(channel.id, 'message');
        changed.mockClear();
        expect((await get('counts')).json).toEqual({ activity: 3, messages: 7, inbox: 28 });
        expect((await post(`threads/${channel.id}/read`)).json).toEqual({});
        expect((await get('counts')).json.messages).toBe(6);
        expect(notification.read).not.toBeNull();
        await vi.waitFor(() => expect(changed).toHaveBeenCalledWith({ type: 'c', what: 'messages', thread: channel.id, spread: 10 }));
        expect(changed).toHaveBeenCalledWith({ type: 'c', what: 'activity', spread: 10 });
    });

    it('posts to a thread: the others\' counters rise, the author\'s read time is the message\'s, and the thread is pushed', async () => {
        const channel = titled('Release planning');
        const before = standIn.server.members.filter((m) => m.threadId === channel.id).map((m) => m.unread);
        const result = await post('messages', { thread: channel.id, about: null, text: '  Hello  ', mentions: [], link: null });
        expect(Object.keys(result.json).sort()).toEqual(['dropped', 'message', 'thread']);
        expect(result.json.message).toMatchObject({ text: '  Hello  ', author: { id: 'u1', name: 'Mike Sands' }, deleted: false, edited: null });
        expect(result.json.message.editableUntil).not.toBeNull();
        expect(result.json.thread).toMatchObject({ id: channel.id, unread: 0 });
        const after = standIn.server.members.filter((m) => m.threadId === channel.id).map((m) => m.unread);
        expect(after).toEqual(before.map((n, i) => ((standIn.server.members.filter((m) => m.threadId === channel.id)[i].userId === 'u1') ? 0 : n + 1)));
        await vi.waitFor(() => expect(changed).toHaveBeenCalledWith({ type: 'c', what: 'messages', thread: channel.id, spread: 10 }));
    });

    it('makes a record\'s thread with its first post, the author a member, and the link\'s bizKey from the record', async () => {
        const result = await post('messages', { thread: null, about: { module: 'admin', document: 'Contact', bizId: 'c9' }, text: 'First',
            mentions: [], link: { module: 'time', document: 'Timesheet', bizId: 'ts1' } });
        expect(result.json.thread).toMatchObject({ kind: 'record', name: 'Ada Lovelace', member: true, members: 1 });
        expect(result.json.message.about).toEqual({ module: 'time', document: 'Timesheet', bizId: 'ts1', bizKey: 'Week ending 22 Nov', access: 'here' });
        expect((await post('messages', { about: { module: 'admin', document: 'Contact', bizId: 'c9' }, text: 'Again' })).json.thread.id).toBe(result.json.thread.id);
        const unreadable = await post('messages', { thread: null, about: { module: 'admin', document: 'Contact', bizId: 'secret' }, text: 'Hi' });
        expectError(unreadable, 404, 'That conversation was not found.');
        expect((await post('messages', { thread: titled('Long thread').id, text: 'x', link: { module: 'admin', document: 'Contact', bizId: 'secret' } })).json.message.about).toBeNull();
    });

    it('judges each mention again, dropping and saying why: not a member, cannot read, a direct thread, beyond 20, ineligible', async () => {
        const channel = titled('Release planning');
        // a mention of the author is ignored: neither kept nor dropped
        const inChannel = (await post('messages', { thread: channel.id, text: 'Hi', mentions: ['u3', 'u3', 'u1', 'u6', 'nobody'] })).json;
        expect(inChannel.message.mentions).toEqual([{ id: 'u3', name: 'Tom Chen' }]);
        expect(inChannel.dropped).toEqual([{ id: 'u6', name: 'Sam Taylor', reason: 'not_member' }, { id: 'nobody', name: null, reason: 'ineligible' }]);
        const inRecord = (await post('messages', { thread: record('ts1').id, text: 'Hi', mentions: ['u6', 'u7'] })).json;
        expect(inRecord.dropped.map((d) => d.reason)).toEqual(['cannot_read']);
        expect(mine(record('ts1'))).toBeDefined();
        // a person mentioned into a record thread becomes a member who has read nothing: the message is unread for them
        expect(standIn.server.members.find((m) => (m.threadId === record('ts1').id) && (m.userId === 'u7'))).toMatchObject({ lastRead: null, unread: 1 });
        expect((await post('messages', { thread: direct().id, text: 'Hi', mentions: ['u2'] })).json.dropped.map((d) => d.reason)).toEqual(['direct']);
        const crowd = Array.from({ length: 21 }, (_, i) => `c${i}`);
        standIn.server.users.push(...crowd.map((id) => ({ id, name: id, userName: id, readsRecords: true })));
        const many = (await post('messages', { thread: record('ts1').id, text: 'All of you', mentions: crowd })).json;
        expect(many.message.mentions).toHaveLength(20);
        expect(many.dropped).toEqual([{ id: 'c20', name: 'c20', reason: 'limit' }]);
    });

    it('refuses a post with both or neither target, blank or over 8,000 characters, or to a thread not the user\'s', async () => {
        const id = titled('Long thread').id;
        expectError(await post('messages', { thread: id, about: { module: 'admin', document: 'Contact', bizId: 'c9' }, text: 'Hi' }), 400,
            'A message goes to one conversation or to one record.');
        expectError(await post('messages', { text: 'Hi' }), 400, 'A message goes to one conversation or to one record.');
        expectError(await post('messages', { thread: id, text: ' \n ' }), 400, 'Write something before you send.');
        expectError(await post('messages', { thread: id, text: 'x'.repeat(8001) }), 400, 'A message can have at most 8000 characters.');
        expect((await post('messages', { thread: id, text: 'x'.repeat(8000) })).status).toBe(200);
        expectError(await post('messages', { thread: 'nope', text: 'Hi' }), 404, 'That conversation was not found.');
    });

    it('edits only the author\'s own inside the window, and deletes it at any time; a delete takes it off the counters of those who had not read it', async () => {
        const channel = titled('Release planning');
        const own = standIn.server.messages.find((m) => m.text === 'I will look this afternoon.');
        const result = await post(`messages/${own.id}/edit`, { text: 'Tomorrow, then.' });
        expect(result.json).toMatchObject({ id: own.id, text: 'Tomorrow, then.' });
        expect(result.json.edited).not.toBeNull();
        expectError(await post(`messages/${own.id}/edit`, { text: '' }), 400, 'Write something before you send.');
        const others = standIn.server.messages.find((m) => m.author.id === 'u2');
        expectError(await post(`messages/${others.id}/edit`, { text: 'Mine now' }), 403, 'Only the author can change a message.');
        const old = written(channel, 16);
        expectError(await post(`messages/${old.id}/edit`, { text: 'Too late' }), 409, 'A message can be changed for 15 minutes only.');
        expectError(await post(`messages/${others.id}/delete`), 403, 'Only the author can change a message.');
        // after the window a delete is not refused (decision 8): the message stays, and reads as deleted
        expect((await post(`messages/${old.id}/delete`)).json).toEqual({});
        const shown = (await get(`threads/${channel.id}/messages?limit=100`)).json.items.find((m) => m.id === old.id);
        expect(shown).toMatchObject({ deleted: true, text: null, mentions: [], about: null, editableUntil: null });
        // a message hidden already: a delete changes nothing more ({} and no push), an edit finds no message
        changed.mockClear();
        expect(await post(`messages/${old.id}/delete`)).toEqual({ status: 200, json: {} });
        expectError(await post(`messages/${old.id}/edit`, { text: 'Back again' }), 404, 'That message was not found.');
        await new Promise((resolve) => setTimeout(resolve, 5));
        expect(changed).not.toHaveBeenCalled();
        expectError(await post('messages/nope/delete'), 404, 'That message was not found.');
        const tom = standIn.server.members.find((m) => (m.threadId === channel.id) && (m.userId === 'u3'));
        // read in the message's own second (times are whole seconds): it was unread for him, so it comes off
        Object.assign(tom, { unread: 2, lastRead: own.created });
        expect((await post(`messages/${own.id}/delete`)).json).toEqual({});
        expect(standIn.server.messages).not.toContain(own);
        expect(tom.unread).toBe(1);
    });
});

describe('a thread\'s settings and members', () => {
    it('mutes, which leaves the thread out of the counts; neither value changes nothing; a value that is not a boolean is refused', async () => {
        const long = titled('Long thread');
        expect((await post(`threads/${long.id}/settings`, { muted: true })).status).toBe(200);
        expect(mine(long).muted).toBe(true);
        expect((await get('counts')).json.messages).toBe(3);
        expect((await post(`threads/${long.id}/settings`, { notifyAll: true })).status).toBe(200);
        expect(mine(long).notifyAll).toBe(true);
        expectError(await post(`threads/${long.id}/settings`, { muted: 'yes' }), 400, 'The request is not valid.');
        expectError(await post(`threads/${long.id}/settings`, { notifyAll: null }), 400, 'The request is not valid.');
        expectError(await post(`threads/${long.id}/settings`, [true]), 400, 'The request is not valid.');
        changed.mockClear();
        expect(await post(`threads/${long.id}/settings`, {})).toEqual({ status: 200, json: {} });
        expect(await post(`threads/${long.id}/settings`, { owner: true })).toEqual({ status: 200, json: {} });
        await new Promise((resolve) => setTimeout(resolve, 5));
        expect(changed).not.toHaveBeenCalled();
        expect(mine(long)).toMatchObject({ muted: true, notifyAll: true });
        expectError(await post('threads/nope/settings', { muted: true }), 404, 'That conversation was not found.');
    });

    it('lets a reader follow a record thread, and only a record thread', async () => {
        const readable = record('ts1');
        standIn.server.members = standIn.server.members.filter((m) => !((m.threadId === readable.id) && (m.userId === 'u1')));
        expect((await post(`threads/${readable.id}/join`)).status).toBe(200);
        expect(mine(readable)).toMatchObject({ unread: 0 });
        expectError(await post(`threads/${titled('Long thread').id}/join`), 400, 'The request is not valid.');
    });

    it('lets a member leave, but not a channel\'s owner, and no one a direct thread', async () => {
        expectError(await post(`threads/${titled('Release planning').id}/leave`), 409, 'Hand the channel to someone else before you leave it.');
        expectError(await post(`threads/${direct().id}/leave`), 400, 'The request is not valid.');
        expect(mine(direct())).toBeDefined();
        const long = titled('Long thread');
        expect((await post(`threads/${long.id}/leave`)).status).toBe(200);
        expect(mine(long)).toBeUndefined();
        expectError(await get(`threads/${long.id}`), 404, 'That conversation was not found.');
    });

    it('lists the members by name, and lets only the owner add, remove and hand over', async () => {
        const channel = titled('Release planning');
        expect((await get(`threads/${channel.id}/members`)).json.items).toEqual([{ id: 'u1', name: 'Mike Sands', owner: true },
            { id: 'u2', name: 'Priya Shah', owner: false }, { id: 'u3', name: 'Tom Chen', owner: false }]);
        expect((await post(`threads/${channel.id}/members`, { add: ['u4'], remove: ['u3'] })).status).toBe(200);
        expect((await get(`threads/${channel.id}/members`)).json.items.map((m) => m.id)).toEqual(['u4', 'u1', 'u2']);
        expectError(await post(`threads/${channel.id}/members`, { add: ['nobody'] }), 400, 'That person cannot be added.');
        expectError(await post(`threads/${channel.id}/members`, { remove: ['u1'] }), 409, 'Hand the channel to someone else before you leave it.');
        expectError(await post(`threads/${channel.id}/owner`, { user: 'u3' }), 400, 'That person cannot be added.');
        expect((await post(`threads/${channel.id}/owner`, { user: 'u2' })).status).toBe(200);
        expectError(await post(`threads/${channel.id}/members`, { add: ['u5'] }), 403, 'Only the owner of a channel can do that.');
        expectError(await post(`threads/${titled('Long thread').id}/owner`, { user: 'u1' }), 403, 'Only the owner of a channel can do that.');
    });
});

describe('the directory and the preferences', () => {
    it('answers at most 8 people by name, never the user, judged against a channel\'s members or a record', async () => {
        const all = (await get('users?q=a')).json.items;
        expect(all).toHaveLength(8);
        expect(all.map((u) => u.name)).toEqual([...all.map((u) => u.name)].sort((a, b) => a.localeCompare(b)));
        expect(Object.keys(all[0]).sort()).toEqual(['canMention', 'id', 'name', 'reason']);
        expect((await get('users?q=mike')).json.items).toEqual([]);
        // a blank q answers no one
        expect((await get('users?q=')).json.items).toEqual([]);
        expect((await get('users?q=%20%20')).json.items).toEqual([]);
        expect((await get('users')).json.items).toEqual([]);
        expect((await get('users?q=tom.')).json.items.map((u) => u.name)).toEqual(['Tom Chen']);
        const inChannel = (await get(`users?q=s&thread=${titled('Release planning').id}`)).json.items;
        expect(inChannel.find((u) => u.name === 'Priya Shah')).toEqual({ id: 'u2', name: 'Priya Shah', canMention: true, reason: null });
        expect(inChannel.find((u) => u.name === 'Sam Taylor')).toEqual({ id: 'u6', name: 'Sam Taylor', canMention: false, reason: 'not_member' });
        expect((await get('users?q=sam&module=admin&document=Contact&bizId=c9')).json.items[0]).toMatchObject({ canMention: false, reason: 'cannot_read' });
        // in a direct thread a mention adds no one
        expect((await get(`users?q=priya&thread=${direct().id}`)).json.items).toEqual([{ id: 'u2', name: 'Priya Shah', canMention: false, reason: null }]);
        expectError(await get('users?q=a&thread=nope'), 404, 'That conversation was not found.');
    });

    it('answers and changes the digest preference, refusing a body that is not a boolean', async () => {
        expect((await get('preferences')).json).toEqual({ digest: true });
        expect((await post('preferences', { digest: false })).json).toEqual({ digest: false });
        expect((await get('preferences')).json).toEqual({ digest: false });
        expectError(await post('preferences', { digest: 'no' }), 400, 'The request is not valid.');
    });
});

describe('the counts (plan_c2 Open questions 10, option a)', () => {
    it('count message and mention notifications once, in messages: activity leaves them out, and Mark all read leaves them', async () => {
        const mention = standIn.notifyMessage(titled('Long thread').id, 'mention');
        const message = standIn.notifyMessage(titled('Release planning').id, 'message');
        expect((await get('counts')).json.activity).toBe(3);
        await post('notifications/read');
        expect((await get('counts')).json).toEqual({ activity: 0, messages: 7, inbox: 28 });
        expect(mention.read).toBeNull();
        expect(message.read).toBeNull();
        expect((await get('notifications?limit=1')).json.items[0].link).toEqual({ thread: titled('Release planning').id });
    });
});
