// @vitest-environment jsdom
// The Messages tab in the mounted panel (src/cockpit/MessagesTab.vue, ThreadView.vue, Composer.vue and the entry),
// against the dev page's stand-in server (src/cockpit/standin.js), which answers in the plan's shapes and pushes as the
// server does: the list and "This record", a thread and its rendering, the composer (Enter, drafts, mentions, @this,
// dropped mentions), a push for the open thread, Escape in the mention list, the menu and an edit box (plan_c2 "The
// Messages tab"), the Activity tab's route to a thread, and the ?t= link (plan decision 49).
import fs from 'node:fs';
import path from 'node:path';
import { afterEach, beforeAll, beforeEach, describe, expect, it, vi } from 'vitest';
import { OPTIONS, panelCode, warmPanel } from './support/mount.js';

const realFetch = window.fetch;
let standIn;
let state;

const element = () => document.getElementById('mount');
const panel = () => element().querySelector('#skyve-cockpit');
const $ = (selector) => element().querySelector(selector);
const $$ = (selector) => [...element().querySelectorAll(selector)];
/** The stand-in's thread with a title. */
const threadTitled = (title) => standIn.server.threads.find((thread) => thread.title === title);
/** The calls the panel made, as "METHOD path". */
const calls = () => standIn.server.requests.map((r) => `${r.method} ${r.path}`);

/** Presses a key on an element. */
function key(target, name, extra = {}) {
    const event = new KeyboardEvent('keydown', { key: name, bubbles: true, cancelable: true, ...extra });
    target.dispatchEvent(event);
    return event;
}

/** Types text into a text box, as the browser does: the value, then an input event, the caret at its end. */
function type(box, text) {
    box.value = text;
    box.dispatchEvent(new Event('input', { bubbles: true }));
}

/**
 * Loads the stand-in and the entry fresh, at an address (query) and window width, mounts the panel as the dev page does
 * and records a view of the stand-in's record, as a host would.
 */
async function start({ width = 1280, query = '', context = { module: 'time', document: 'Timesheet', bizId: 'ts1', bizKey: 'Week ending 22 Nov', webId: 'w1', persisted: true }, before } = {}) {
    window.innerWidth = width;
    await import('../src/cockpit/standin.js');
    standIn = window.cockpitStandIn;
    window.history.replaceState(null, '', `/${(typeof query === 'function') ? query() : query}`);
    before?.();
    await import('../src/cockpit.js');
    window.SKYVE.cockpit.changed(); // the push stream is open, so the mount's fetch does not wait for it
    window.SKYVE.cockpit.mount(element(), { ...OPTIONS, user: { id: 'u1', name: 'Mike Sands' } });
    window.SKYVE.cockpit.context(context);
    state = (await import('../src/cockpit/state.js')).state;
    await panelCode();
}

/** Opens the panel on the Messages tab, with the list loaded. */
async function messagesTab() {
    window.SKYVE.cockpit.open();
    await panelCode();
    await vi.waitFor(() => expect($('#skyve-cockpit-tab-messages')).not.toBeNull());
    $('#skyve-cockpit-tab-messages').click();
    await vi.waitFor(() => expect($$('.skyve-cockpit-messages [data-skyve-cockpit-thread]').length).toBeGreaterThan(5));
}

/** Opens a thread from the list by its title, and waits for its messages. */
async function open(title) {
    $$('[data-skyve-cockpit-thread]').find((row) => row.textContent.includes(title)).click();
    await vi.waitFor(() => expect($('.skyve-cockpit-thread-name')?.textContent).toBe(title));
    await vi.waitFor(() => expect($$('.skyve-cockpit-message').length).toBeGreaterThan(0));
    // opening ends with focus in the composer, once the thread is marked read: a menu opened before then would lose it
    await vi.waitFor(() => expect(document.activeElement).toBe(composer()));
}

/** The composer's text box. */
const composer = () => $('.skyve-cockpit-composer textarea');
/** The draft's text kept in sessionStorage under a key's end (after skyve-cockpit-draft:u1:), or null for none. */
const draftText = (end) => JSON.parse(sessionStorage.getItem(`skyve-cockpit-draft:u1:${end}`))?.text ?? null;

/**
 * Holds the panel's next POST to cockpit/messages until the returned function is called (the stand-in's answer then
 * goes back as it was), or fails it with a 500 when fail is true.
 */
function interceptNextPost({ fail = false } = {}) {
    const standInFetch = window.fetch;
    const { promise, resolve } = Promise.withResolvers();
    window.fetch = async (url, init) => {
        if ((init?.method === 'POST') && url.endsWith('/cockpit/messages') && (window.fetch !== standInFetch)) {
            window.fetch = standInFetch;
            if (fail) {
                return new Response(JSON.stringify({ error: 'Simulated failure.' }), { status: 500, headers: { 'Content-Type': 'application/json' } });
            }
            await promise;
        }
        return standInFetch(url, init);
    };
    return resolve;
}

beforeAll(warmPanel);

beforeEach(() => {
    vi.resetModules();
    delete window.SKYVE;
    delete window.cockpitStandIn;
    localStorage.clear();
    // a push's counts fetch waits no time (the delay has its own tests, in cockpit-counts.test.js)
    vi.spyOn(Math, 'random').mockReturnValue(0);
    sessionStorage.clear();
    document.body.innerHTML = '<div id="mount"></div>';
});

afterEach(async () => {
    // no push of this test reaches the next one's panel: none more are made, and those made already run now
    standIn.server.pushOnChange = false;
    await new Promise((resolve) => {
        setTimeout(resolve);
    });
    element()?.__vue_app__?.unmount();
    window.fetch = realFetch;
    window.history.replaceState(null, '', '/');
    vi.restoreAllMocks();
});

describe('the thread list', () => {
    it('closes the New form once it has made a conversation, so Back shows the list with New collapsed', async () => {
        await start();
        await messagesTab();
        const newButton = () => $('#skyve-cockpit-new-thread');
        newButton().click();
        await vi.waitFor(() => expect($('.skyve-cockpit-messages .skyve-cockpit-people input')).not.toBeNull());
        expect(newButton().getAttribute('aria-expanded')).toBe('true');
        type($('.skyve-cockpit-messages .skyve-cockpit-people input'), 'grace');
        await vi.waitFor(() => expect($$('.skyve-cockpit-people-found button').map((b) => b.textContent.trim())).toEqual(['Grace Hopper']));
        // making the conversation opens it, which unmounts the form (so the form's own "done" goes nowhere)
        $('.skyve-cockpit-people-found button').click();
        await vi.waitFor(() => expect($('.skyve-cockpit-thread-name')?.textContent).toBe('Grace Hopper'));
        $('[aria-label="Back to the conversations"]').click();
        await vi.waitFor(() => expect($('.skyve-cockpit-messages')).not.toBeNull());
        expect($('.skyve-cockpit-messages .skyve-cockpit-editor')).toBeNull();
        expect(newButton().getAttribute('aria-expanded')).toBe('false');
        // Back's focus rule: the thread's row, or the search box when it is not listed (a direct thread with no message
        // is left out of the list)
        await vi.waitFor(() => expect(document.activeElement).toBe($('#skyve-cockpit-thread-search')));
    });

    it('pins "This record", then lists the threads most recent first, unread ones marked with their count', async () => {
        await start();
        await messagesTab();
        const pinned = $('[aria-labelledby="skyve-cockpit-this-record"]');
        expect(pinned.textContent).toContain('Week ending 22 Nov');
        const rows = $$('.skyve-cockpit-messages section:last-of-type li');
        expect(rows[0].textContent).toContain('Release planning');
        expect(rows[0].classList.contains('skyve-cockpit-unread')).toBe(true);
        expect(rows[0].querySelector('.skyve-cockpit-count').textContent).toContain('1 unread');
        expect(rows.map((row) => row.textContent)).not.toContain(expect.stringContaining('Week ending 22 Nov'));
        const deleted = rows.find((row) => row.textContent.includes('Week ending 15 Nov'));
        expect(deleted.textContent).toContain('Deleted record: Week ending 15 Nov');
        expect(rows.find((row) => row.textContent.includes('Muted channel')).textContent).toContain('Muted');
        // the first page's 20 threads, less the one pinned as "This record"
        expect(rows).toHaveLength(19);
        $('.skyve-cockpit-messages .skyve-cockpit-more').click();
        await vi.waitFor(() => expect($$('.skyve-cockpit-messages section:last-of-type li')).toHaveLength(22));
        const last = new Date(threadTitled('Team 14').last).toISOString().replace('.000Z', 'Z');
        expect(calls()).toContain(`GET threads?before=${encodeURIComponent(last)}&beforeId=${threadTitled('Team 14').id}&limit=20`);
    });

    it('fetches the list again on a push while it is shown, the thread with the new message first', async () => {
        await start();
        await messagesTab();
        standIn.say(threadTitled('Team 3').id, 'Team news');
        await vi.waitFor(() => expect($$('.skyve-cockpit-messages section:last-of-type li')[0].textContent).toContain('Team 3'));
        expect($$('.skyve-cockpit-messages section:last-of-type li')[0].querySelector('.skyve-cockpit-count').textContent).toContain('1 unread');
        await vi.waitFor(() => expect(state.counts.messages).toBe(8));
    });

    it('brings the pinned record\'s thread up to date on a push while the list is shown', async () => {
        await start();
        await messagesTab();
        const pinned = () => $('[aria-labelledby="skyve-cockpit-this-record"] li');
        expect(pinned().classList.contains('skyve-cockpit-unread')).toBe(false);
        standIn.say(standIn.server.threads.find((t) => t.about?.bizId === 'ts1').id, 'About the hours');
        await vi.waitFor(() => expect(pinned().querySelector('.skyve-cockpit-count')?.textContent).toContain('1 unread'));
        expect(pinned().classList.contains('skyve-cockpit-unread')).toBe(true);
    });

    it('offers no discussion of a record that is not saved yet (the hosts send its bizId, with persisted false)', async () => {
        await start({ context: { module: 'admin', document: 'Contact', bizId: 'new1', bizKey: null, webId: 'w3', persisted: false } });
        await messagesTab();
        expect($('[aria-labelledby="skyve-cockpit-this-record"]')).toBeNull();
        expect(calls().filter((c) => c.startsWith('GET threads/record'))).toEqual([]);
    });

    it('brings "This record" in when the record is saved, which keeps its bizId', async () => {
        await start({ context: { module: 'admin', document: 'Contact', bizId: 'c9', bizKey: null, webId: 'w3', persisted: false } });
        await messagesTab();
        expect($('[aria-labelledby="skyve-cockpit-this-record"]')).toBeNull();
        window.SKYVE.cockpit.context({ module: 'admin', document: 'Contact', bizId: 'c9', bizKey: 'Ada Lovelace', webId: 'w3', persisted: true });
        await vi.waitFor(() => expect($('[aria-labelledby="skyve-cockpit-this-record"]')?.textContent).toContain('Start a discussion'));
        expect(calls().filter((c) => c.startsWith('GET threads/record'))).toEqual(['GET threads/record?module=admin&document=Contact&bizId=c9']);
    });

    it('searches as the user types, and says when nothing matches', async () => {
        await start();
        await messagesTab();
        const search = $('#skyve-cockpit-thread-search');
        type(search, 'team 1');
        await vi.waitFor(() => expect($$('.skyve-cockpit-messages section:last-of-type li').length).toBe(8));
        type(search, 'nothing like it');
        await vi.waitFor(() => expect($('.skyve-cockpit-messages .skyve-cockpit-empty')?.textContent.trim()).toBe('No conversations match'));
    });

    it('offers "Start a discussion" for a record with no thread, whose first post makes it', async () => {
        await start({ context: { module: 'admin', document: 'Contact', bizId: 'c9', bizKey: 'Ada Lovelace', webId: 'w2', persisted: true } });
        await messagesTab();
        await vi.waitFor(() => expect($('[aria-labelledby="skyve-cockpit-this-record"]')?.textContent).toContain('Start a discussion'));
        $('[aria-labelledby="skyve-cockpit-this-record"] button').click();
        await vi.waitFor(() => expect($('.skyve-cockpit-thread-name')?.textContent).toBe('Ada Lovelace'));
        type(composer(), 'Who owns this contact?');
        expect(draftText('record:admin.Contact.c9')).toBe('Who owns this contact?');
        key(composer(), 'Enter');
        await vi.waitFor(() => expect($$('.skyve-cockpit-message')).toHaveLength(1));
        // the draft kept under the record (taken before the post gave the discussion its thread) is gone, and none other
        await vi.waitFor(() => expect(sessionStorage.length).toBe(0));
        const sent = standIn.server.requests.find((r) => r.path === 'messages');
        expect(sent.body).toEqual({ thread: null, about: { module: 'admin', document: 'Contact', bizId: 'c9' }, text: 'Who owns this contact?', mentions: [], link: null });
        expect(state.thread.id).toBe(standIn.server.threads.find((t) => t.about?.bizId === 'c9').id);
        $('[aria-label="Back to the conversations"]').click();
        await vi.waitFor(() => expect($('[aria-labelledby="skyve-cockpit-this-record"]')?.textContent).toContain('Ada Lovelace'));
        expect(document.activeElement).toBe($('[aria-labelledby="skyve-cockpit-this-record"] button'));
    });
});

describe('an open thread', () => {
    it('shows its messages as text, with the markdown subset only, the "new messages" line, and marks it read', async () => {
        await start();
        await messagesTab();
        await open('Release planning');
        expect($('[role="log"]')).not.toBeNull();
        expect($('.skyve-cockpit-thread .skyve-cockpit-row-detail').textContent).toBe('Members: 3');
        const log = $('[role="log"]');
        expect(log.querySelector('script, img, b, i')).toBeNull();
        expect(log.textContent).toContain('<script>alert("not run")</script> and a bare <b>tag</b> show as typed.');
        expect(log.textContent).toContain('[click me](javascript:alert(1))');
        expect([...log.querySelectorAll('a')].map((a) => a.getAttribute('href'))).toEqual(['https://skyve.org', 'https://example.com/a?b=c',
            '/?a=e&m=time&d=Timesheet&i=ts1', '/?a=e&m=admin&d=Tag&i=t1', '/?a=e&m=admin&d=Tag&i=t1']);
        expect(log.querySelector('strong em')?.textContent).toBe('italic');
        expect(log.querySelector('.skyve-cockpit-new-line').nextElementSibling.textContent).toContain('Friday works for me');
        expect(log.querySelector('.skyve-cockpit-deleted').textContent).toBe('Message deleted');
        await vi.waitFor(() => expect(calls()).toContain(`POST threads/${threadTitled('Release planning').id}/read`));
        await vi.waitFor(() => expect(state.counts.messages).toBe(6));
    });

    it('offers Edit on the user\'s own messages still in their window, and Delete on their own at any time', async () => {
        await start();
        await messagesTab();
        await open('Release planning');
        const withButton = (label) => $$('.skyve-cockpit-message').filter((m) => m.querySelector(`[aria-label="${label}"]`))
            .map((m) => m.querySelector('.skyve-cockpit-message-text')?.textContent);
        expect(withButton('Edit message')).toEqual(['I will look this afternoon.']);
        expect(withButton('Delete message')).toEqual(['Shall we ship on Friday?', 'I will look this afternoon.']);
    });

    it('deletes the user\'s own message after its window, which then reads "Message deleted" (decision 8)', async () => {
        await start();
        await messagesTab();
        await open('Release planning');
        const old = $$('.skyve-cockpit-message').find((m) => m.textContent.includes('Shall we ship on Friday?'));
        old.querySelector('[aria-label="Delete message"]').click();
        await vi.waitFor(() => expect($('[role="log"]').textContent).not.toContain('Shall we ship on Friday?'));
        expect($$('.skyve-cockpit-deleted')).toHaveLength(2);
        expect(standIn.server.messages.find((m) => m.text === 'Shall we ship on Friday?').deleted).toBe(true);
        expect(state.error).toBeNull();
    });

    it('shows a message pushed for it, and marks it read, while it is on screen', async () => {
        await start();
        await messagesTab();
        await open('Release planning');
        const id = threadTitled('Release planning').id;
        await vi.waitFor(() => expect(calls().filter((c) => c === `POST threads/${id}/read`)).toHaveLength(1));
        standIn.say(id, 'Pushed in from elsewhere');
        await vi.waitFor(() => expect($('[role="log"]').textContent).toContain('Pushed in from elsewhere'));
        await vi.waitFor(() => expect(calls().filter((c) => c === `POST threads/${id}/read`)).toHaveLength(2));
    });

    it('fetches nothing of its own for a push about another thread (the counts only)', async () => {
        await start();
        await messagesTab();
        await open('Release planning');
        const shown = threadTitled('Release planning').id;
        // opening it, and the push its own read brings back, each fetched its newest page
        await vi.waitFor(() => expect(calls().filter((c) => c.startsWith(`GET threads/${shown}/messages`))).toHaveLength(2));
        const before = standIn.server.requests.length;
        standIn.say(threadTitled('Long thread').id, 'Elsewhere');
        await vi.waitFor(() => expect(calls().slice(before)).toContain('GET counts'));
        expect(calls().slice(before).filter((c) => c.startsWith('GET threads'))).toEqual([]);
    });

    it('fetches older messages when the first page does not fill the panel, as there is nothing to scroll', async () => {
        // a log taller than its messages (jsdom lays nothing out: every element is given these heights)
        vi.spyOn(HTMLElement.prototype, 'clientHeight', 'get').mockReturnValue(600);
        vi.spyOn(HTMLElement.prototype, 'scrollHeight', 'get').mockReturnValue(500);
        await start();
        await messagesTab();
        await open('Long thread');
        await vi.waitFor(() => expect($$('.skyve-cockpit-message')).toHaveLength(75));
        expect(calls().filter((c) => c.includes('/messages?before='))).toHaveLength(2);
    });

    it('shows the server\'s name for a direct thread whose other person is gone, "Direct message", in the list and the thread', async () => {
        await start({ before: () => {
            standIn.server.users = standIn.server.users.filter((u) => u.id !== 'u2');
        } });
        await messagesTab();
        const id = standIn.server.threads.find((t) => t.kind === 'direct').id;
        const row = $(`.skyve-cockpit-messages section:last-of-type [data-skyve-cockpit-thread="${id}"]`);
        expect(row.querySelector('.skyve-cockpit-row-title').textContent).toBe('Direct message');
        row.click();
        await vi.waitFor(() => expect($('.skyve-cockpit-thread-name')?.textContent).toBe('Direct message'));
    });

    it('goes back to the list with focus on the thread\'s row', async () => {
        await start();
        await messagesTab();
        await open('Long thread');
        $('[aria-label="Back to the conversations"]').click();
        await vi.waitFor(() => expect(document.activeElement?.textContent).toContain('Long thread'));
    });
});

describe('grouping and day separators', () => {
    /**
     * Seeds the stand-in's empty channel with one author's messages at local times, read up to now (so no "new
     * messages" line breaks a group): a day starts at noon, the second message is exactly 5 minutes after the first,
     * the third 5 minutes and 1 second after the second, and the fourth is the next day.
     */
    function seedTimes() {
        const thread = standIn.server.threads.find((t) => t.title === 'Empty channel');
        const noon = new Date(2026, 10, 20, 12, 0, 0).getTime();
        const times = [noon, noon + (5 * 60000), noon + (10 * 60000) + 1000, new Date(2026, 10, 21, 12, 0, 0).getTime()];
        times.forEach((created, i) => {
            standIn.server.messages.push({ id: `mg${i}`, threadId: thread.id, author: { id: 'u5', name: 'Lee Wong' }, text: `Grouped ${i}`,
                mentions: [], about: null, created, edited: null, deleted: false });
        });
        thread.last = times.at(-1);
        return thread.id;
    }

    it('groups one author\'s messages up to 5 minutes apart, not 5 minutes and 1 second, and starts a day when the day changes', async () => {
        // opened by its link: its days are in the past, so it is not on the list's first page
        await start({ query: () => `?t=${seedTimes()}` });
        await vi.waitFor(() => expect($('.skyve-cockpit-thread-name')?.textContent).toBe('Empty channel'));
        await vi.waitFor(() => expect($$('.skyve-cockpit-message')).toHaveLength(4));

        // the log's rows in order: d for a day separator, g for a grouped message, s for one that starts a group
        const rows = $$('.skyve-cockpit-log > .skyve-cockpit-day, .skyve-cockpit-log > .skyve-cockpit-message')
            .map((row) => {
                if (row.classList.contains('skyve-cockpit-day')) {
                    return 'd';
                }
                return row.classList.contains('skyve-cockpit-grouped') ? 'g' : 's';
            });
        // 12:00 starts, 12:05:00 (exactly 5 minutes) is grouped, 12:10:01 (5:01 later) starts, the next day separates and starts
        expect(rows).toEqual(['d', 's', 'g', 's', 'd', 's']);
        const days = $$('.skyve-cockpit-day').map((day) => day.textContent);
        expect(days).toHaveLength(2);
        expect(days[0]).not.toBe(days[1]);
        // a grouped message shows no author line of its own
        expect($$('.skyve-cockpit-message')[1].querySelector('.skyve-cockpit-message-header')).toBeNull();
        expect($$('.skyve-cockpit-message')[2].querySelector('.skyve-cockpit-author').textContent).toBe('Lee Wong');
    });
});

describe('a link in a message', () => {
    /** The message whose text holds this. */
    const article = (text) => $$('.skyve-cockpit-message').find((a) => a.textContent.includes(text));

    beforeEach(async () => {
        await start();
        await messagesTab();
        await open('Release planning');
    });

    it('in its text stays a link, with a note after it, when only another UX/UI opens it, and is text, with why, when none does', () => {
        const shown = article('Records:');
        expect(shown.querySelector('.skyve-cockpit-message-text').textContent)
            .toBe('Records: the release tag (May not be available in this view) and the payroll (You don\'t have access to this).');
        expect([...shown.querySelectorAll('a')].map((a) => [a.textContent, a.getAttribute('href')])).toEqual([['the release tag', '/?a=e&m=admin&d=Tag&i=t1']]);
        // one that opens here has no note
        expect(article('Links:').textContent).not.toContain('May not');
        expect([...article('Links:').querySelectorAll('a')].map((a) => a.textContent)).toContain('the timesheet');
    });

    it('in its text goes by the module that the server says it opens by', async () => {
        const message = standIn.server.messages.find((m) => m.text?.startsWith('Records:'));
        message.text = '[a contact](?a=e&m=sales&d=Contact&i=c1) and [another](?a=e&m=other&d=Contact&i=c2)';
        const standInFetch = window.fetch;
        window.fetch = async (url, init) => {
            const answer = await standInFetch(url, init);
            if (!url.includes('/messages?')) {
                return answer;
            }
            const json = await answer.json();
            json.items.find((m) => m.id === message.id).links = { 'sales.Contact': { module: 'admin', document: 'Contact', access: 'here' } };
            return new Response(JSON.stringify(json), { status: 200, headers: answer.headers });
        };
        $('.skyve-cockpit-thread-header button').click();
        await vi.waitFor(() => expect($('.skyve-cockpit-thread')).toBeNull());
        await open('Release planning');
        await vi.waitFor(() => expect(article('a contact')).toBeDefined());
        // the second is not in the server's links, so it goes as typed
        expect([...article('a contact').querySelectorAll('a')].map((a) => a.getAttribute('href')))
            .toEqual(['/?a=e&m=admin&d=Contact&i=c1', '/?a=e&m=other&d=Contact&i=c2']);
        const take = vi.fn((event) => event.preventDefault());
        window.addEventListener('skyve-cockpit-open-record', take);
        article('a contact').querySelector('a').click();
        window.removeEventListener('skyve-cockpit-open-record', take);
        expect(take.mock.calls[0][0].detail).toEqual({ module: 'admin', document: 'Contact', bizId: 'c1' });
    });

    it('to its record shows the same way, after the text', () => {
        const elsewhere = article('Shall we ship');
        expect([...elsewhere.querySelectorAll('a')].map((a) => [a.textContent, a.getAttribute('href')])).toEqual([['Release 12', '/?a=e&m=admin&d=Tag&i=t1']]);
        expect(elsewhere.querySelector('.skyve-cockpit-about + .skyve-cockpit-row-detail').textContent).toBe('May not be available in this view');
        const nowhere = article('I will look');
        expect(nowhere.querySelector('a')).toBeNull();
        expect(nowhere.querySelector('span.skyve-cockpit-about').textContent).toBe('November payroll');
        expect(nowhere.querySelector('.skyve-cockpit-about + .skyve-cockpit-row-detail').textContent).toBe('You don\'t have access to this');
    });

    it('that only another UX/UI opens is still opened, as the page decides', () => {
        const seen = [];
        const take = (event) => {
            seen.push(event.detail);
            event.preventDefault();
        };
        window.addEventListener('skyve-cockpit-open-record', take);
        article('Records:').querySelector('a').click();
        article('Shall we ship').querySelector('a').click();
        article('I will look').querySelector('span.skyve-cockpit-about').click();
        window.removeEventListener('skyve-cockpit-open-record', take);
        expect(seen).toEqual([{ module: 'admin', document: 'Tag', bizId: 't1' }, { module: 'admin', document: 'Tag', bizId: 't1' }]);
    });
});

describe('the composer', () => {
    it('sends on Enter, keeps Shift+Enter for a new line, keeps the draft per thread, and clears it once sent', async () => {
        await start();
        await messagesTab();
        await open('Release planning');
        const id = threadTitled('Release planning').id;
        type(composer(), 'Line one');
        expect(key(composer(), 'Enter', { shiftKey: true }).defaultPrevented).toBe(false);
        expect(draftText(id)).toBe('Line one');
        // the next post fails (only the post: pushes may still be fetching)
        interceptNextPost({ fail: true });
        key(composer(), 'Enter');
        await vi.waitFor(() => expect(state.error).toBe('Simulated failure.'));
        expect(composer().value).toBe('Line one');
        expect(draftText(id)).toBe('Line one');
        key(composer(), 'Enter');
        await vi.waitFor(() => expect($('[role="log"]').textContent).toContain('Line one'));
        expect(composer().value).toBe('');
        expect(draftText(id)).toBeNull();
        expect(document.activeElement).toBe(composer());
    });

    it('keeps text typed while a post is in flight, as the draft, and empties only what was sent', async () => {
        await start();
        await messagesTab();
        await open('Release planning');
        const id = threadTitled('Release planning').id;
        type(composer(), 'First');
        const release = interceptNextPost();
        key(composer(), 'Enter');
        await vi.waitFor(() => expect($('.skyve-cockpit-send').disabled).toBe(true));
        type(composer(), 'First, and then more');
        release();
        await vi.waitFor(() => expect($('.skyve-cockpit-send').disabled).toBe(false));
        expect(composer().value).toBe('First, and then more');
        expect(draftText(id)).toBe('First, and then more');
        expect(standIn.server.requests.find((r) => r.path === 'messages').body.text).toBe('First');
    });

    it('never shows one user\'s draft to the next user signed in in the same tab', async () => {
        await start();
        await messagesTab();
        await open('Release planning');
        type(composer(), 'Not for anyone else');
        // another user signs in in this tab: the host mounts the panel again with them
        window.SKYVE.cockpit.mount(element(), { ...OPTIONS, user: { id: 'u9', name: 'Someone Else' } });
        await vi.waitFor(() => expect($('.skyve-cockpit-thread-name')?.textContent).toBe('Release planning'));
        expect(composer().value).toBe('');
        expect(draftText(threadTitled('Release planning').id)).toBe('Not for anyone else');
        type(composer(), 'Mine');
        expect(JSON.parse(sessionStorage.getItem(`skyve-cockpit-draft:u9:${threadTitled('Release planning').id}`)).text).toBe('Mine');
    });

    it('keeps the people chosen with the draft, so a mention in a draft brought back is still sent', async () => {
        await start();
        await messagesTab();
        await open('Release planning');
        type(composer(), 'Ask @to');
        await vi.waitFor(() => expect($$('datalist option').map((o) => o.textContent)).toEqual(['Tom Chen']));
        key(composer(), 'Enter');
        await vi.waitFor(() => expect(composer().value).toBe('Ask @Tom Chen '));
        $('[aria-label="Back to the conversations"]').click();
        await vi.waitFor(() => expect($('.skyve-cockpit-messages')).not.toBeNull());
        await open('Release planning');
        expect(composer().value).toBe('Ask @Tom Chen ');
        key(composer(), 'Enter');
        await vi.waitFor(() => expect(standIn.server.requests.find((r) => r.path === 'messages')).toBeDefined());
        expect(standIn.server.requests.find((r) => r.path === 'messages').body.mentions).toEqual(['u3']);
    });

    it('brings back a thread\'s draft when the thread opens again', async () => {
        await start();
        await messagesTab();
        await open('Long thread');
        type(composer(), 'Not finished');
        $('[aria-label="Back to the conversations"]').click();
        await vi.waitFor(() => expect($('.skyve-cockpit-messages')).not.toBeNull());
        await open('Long thread');
        expect(composer().value).toBe('Not finished');
    });

    it('opens the mention list on @, greys out people who cannot be mentioned, and inserts the one chosen', async () => {
        await start();
        await messagesTab();
        await open('Release planning');
        type(composer(), 'Ask @t');
        // @this first (the open record), then the directory's people by name, those not in the channel greyed out
        await vi.waitFor(() => expect($$('datalist option').map((o) => o.textContent)).toEqual(['This record: Week ending 22 Nov',
            'Alan Turing · not a member', 'Sam Taylor · not a member', 'Tom Chen']));
        const listbox = $('datalist');
        expect(composer().getAttribute('aria-controls')).toBe(listbox.id);
        expect(composer().getAttribute('aria-activedescendant')).toBe($$('datalist option')[0].id);
        expect($$('datalist option')[1].getAttribute('aria-disabled')).toBe('true');
        key(composer(), 'ArrowDown');
        await vi.waitFor(() => expect(composer().getAttribute('aria-activedescendant')).toBe($$('datalist option')[1].id));
        // a person greyed out cannot be chosen, and the composer says why
        key(composer(), 'Enter');
        expect(composer().value).toBe('Ask @t');
        await vi.waitFor(() => expect($('.skyve-cockpit-composer [role="alert"]')?.textContent).toBe('Alan Turing cannot be mentioned here (not a member).'));
        key(composer(), 'ArrowUp');
        await vi.waitFor(() => expect(composer().getAttribute('aria-activedescendant')).toBe($$('datalist option')[0].id));
        key(composer(), 'ArrowUp');
        await vi.waitFor(() => expect(composer().getAttribute('aria-activedescendant')).toBe($$('datalist option')[3].id));
        key(composer(), 'Tab');
        await vi.waitFor(() => expect(composer().value).toBe('Ask @Tom Chen '));
        expect($('datalist')).toBeNull();
        type(composer(), 'Ask @Tom Chen please');
        key(composer(), 'Enter');
        await vi.waitFor(() => expect(standIn.server.requests.find((r) => r.path === 'messages')).toBeDefined());
        expect(standIn.server.requests.find((r) => r.path === 'messages').body.mentions).toEqual(['u3']);
    });

    it('leaves keys to an IME while it composes characters, even with the mention list open', async () => {
        await start();
        await messagesTab();
        await open('Release planning');
        type(composer(), '@to');
        await vi.waitFor(() => expect($$('datalist option').map((o) => o.textContent)).toEqual(['Tom Chen']));
        for (const name of ['Enter', 'Tab', 'ArrowDown', 'Escape']) {
            expect(key(composer(), name, { isComposing: true }).defaultPrevented, name).toBe(false);
        }
        expect(composer().value).toBe('@to');
        expect($('datalist')).not.toBeNull();
    });

    it('lets Escape through when no list shows (an "@" with nothing to offer yet), so a sheet closes on it', async () => {
        await start({ width: 800, context: null });
        await messagesTab();
        await open('Release planning');
        type(composer(), 'Hi @');
        expect($('datalist')).toBeNull();
        expect(key(composer(), 'Escape').defaultPrevented).toBe(true);
        expect(state.open).toBe(false);
    });

    it('says which mentions the server dropped, under the message', async () => {
        await start();
        await messagesTab();
        await open('Release planning');
        type(composer(), '@to');
        await vi.waitFor(() => expect($$('datalist option').map((o) => o.textContent)).toEqual(['Tom Chen']));
        key(composer(), 'Enter');
        await vi.waitFor(() => expect(composer().value).toBe('@Tom Chen '));
        // Tom leaves the channel before the post arrives
        const id = threadTitled('Release planning').id;
        standIn.server.members = standIn.server.members.filter((m) => !((m.threadId === id) && (m.userId === 'u3')));
        key(composer(), 'Enter');
        await vi.waitFor(() => expect($('.skyve-cockpit-dropped')?.textContent).toBe('Tom Chen is not a member of this channel and was not notified.'));
    });

    it('says "Someone" for a dropped mention the server does not name (a person the user may no longer choose)', async () => {
        await start();
        await messagesTab();
        await open('Release planning');
        type(composer(), '@to');
        await vi.waitFor(() => expect($$('datalist option').map((o) => o.textContent)).toEqual(['Tom Chen']));
        key(composer(), 'Enter');
        await vi.waitFor(() => expect(composer().value).toBe('@Tom Chen '));
        // Tom leaves the directory (made inactive, say) before the post arrives
        standIn.server.users = standIn.server.users.filter((u) => u.id !== 'u3');
        key(composer(), 'Enter');
        await vi.waitFor(() => expect($('.skyve-cockpit-dropped')?.textContent).toBe('Someone cannot be notified.'));
    });

    it('@this puts the record\'s bizKey in and links the post to it, and on an unsaved record warns and inserts nothing', async () => {
        await start();
        await messagesTab();
        await open('Release planning');
        type(composer(), 'See @th');
        await vi.waitFor(() => expect($$('datalist option')[0]?.textContent).toBe('This record: Week ending 22 Nov'));
        key(composer(), 'Enter');
        await vi.waitFor(() => expect(composer().value).toBe('See Week ending 22 Nov '));
        key(composer(), 'Enter');
        await vi.waitFor(() => expect(standIn.server.requests.find((r) => r.path === 'messages')).toBeDefined());
        expect(standIn.server.requests.find((r) => r.path === 'messages').body.link).toEqual({ module: 'time', document: 'Timesheet', bizId: 'ts1' });
        await vi.waitFor(() => expect($$('.skyve-cockpit-about').map((a) => a.textContent)).toContain('Week ending 22 Nov'));

        // as the hosts send a new record: its bizId, and persisted false
        window.SKYVE.cockpit.context({ module: 'admin', document: 'Contact', bizId: 'new1', bizKey: null, webId: 'w3', persisted: false });
        type(composer(), 'See @this');
        await vi.waitFor(() => expect($$('datalist option')[0]?.textContent).toBe('This record: The record'));
        key(composer(), 'Enter');
        await vi.waitFor(() => expect($('.skyve-cockpit-composer [role="alert"]')?.textContent).toBe('Save the record before you link to it.'));
        expect(composer().value).toBe('See @this');
    });

    it('counts the characters left from 7,000, and will not send more than 8,000', async () => {
        await start();
        await messagesTab();
        await open('Release planning');
        type(composer(), 'x'.repeat(6999));
        expect($('.skyve-cockpit-left')).toBeNull();
        type(composer(), 'x'.repeat(7000));
        await vi.waitFor(() => expect($('.skyve-cockpit-left')?.textContent.trim()).toBe('1000 characters left'));
        type(composer(), 'x'.repeat(8001));
        await vi.waitFor(() => expect($('.skyve-cockpit-left')?.textContent.trim()).toBe('1 characters over the limit'));
        expect($('.skyve-cockpit-send').disabled).toBe(true);
        key(composer(), 'Enter');
        expect(standIn.server.requests.find((r) => r.path === 'messages')).toBeUndefined();
    });
});

describe('Escape', () => {
    /** A narrow window, so that the panel is the full-screen sheet that Escape closes, on an open thread. */
    async function sheetOnThread() {
        await start({ width: 800 });
        await messagesTab();
        await open('Release planning');
        expect(panel().classList.contains('skyve-cockpit-sheet')).toBe(true);
    }

    it('in the mention list closes only the list; the next Escape closes the sheet', async () => {
        await sheetOnThread();
        type(composer(), '@t');
        await vi.waitFor(() => expect($('datalist')).not.toBeNull());
        expect(key(composer(), 'Escape').defaultPrevented).toBe(true);
        await vi.waitFor(() => expect($('datalist')).toBeNull());
        expect(state.open).toBe(true);
        key(composer(), 'Escape');
        expect(state.open).toBe(false);
    });

    it('in the thread\'s menu closes only the menu, with focus back on its button', async () => {
        await sheetOnThread();
        const button = $('[aria-label="Conversation options"]');
        button.click();
        await vi.waitFor(() => expect(document.activeElement?.getAttribute('role')).toBe('menuitemcheckbox'));
        key(document.activeElement, 'ArrowDown');
        key(document.activeElement, 'Escape');
        await vi.waitFor(() => expect($('[role="menu"]')).toBeNull());
        expect(state.open).toBe(true);
        expect(document.activeElement).toBe(button);
    });

    it('in an edit box cancels only the edit, with focus back on its Edit button', async () => {
        await sheetOnThread();
        $('[aria-label="Edit message"]').click();
        await vi.waitFor(() => expect(document.activeElement?.id).toMatch(/^skyve-cockpit-edit-m/));
        type(document.activeElement, 'Changed my mind');
        key(document.activeElement, 'Escape');
        await vi.waitFor(() => expect(document.activeElement?.getAttribute('aria-label')).toBe('Edit message'));
        expect(state.open).toBe(true);
        expect($('[role="log"]').textContent).toContain('I will look this afternoon.');
        expect(standIn.server.requests.find((r) => r.path.endsWith('/edit'))).toBeUndefined();
    });
});

describe('the thread\'s menu', () => {
    it('mutes the thread, and a channel\'s owner sees its members and can hand it over, but not leave it', async () => {
        await start();
        await messagesTab();
        await open('Release planning');
        $('[aria-label="Conversation options"]').click();
        await vi.waitFor(() => expect($$('[role="menu"] button').map((b) => b.textContent.trim())).toEqual(['Mute', 'Notify me of every message', 'Members']));
        $$('[role="menu"] button')[0].click();
        await vi.waitFor(() => expect(standIn.server.members.find((m) => (m.threadId === threadTitled('Release planning').id) && (m.userId === 'u1')).muted).toBe(true));
        $('[aria-label="Conversation options"]').click();
        await vi.waitFor(() => expect($('[role="menu"] button').getAttribute('aria-checked')).toBe('true'));
        $$('[role="menu"] button')[2].click();
        await vi.waitFor(() => expect($$('.skyve-cockpit-member').map((m) => m.querySelector('.skyve-cockpit-row-title').textContent)).toEqual(['Mike Sands', 'Priya Shah', 'Tom Chen']));
        $$('.skyve-cockpit-member')[1].querySelector('.skyve-cockpit-text-button').click();
        await vi.waitFor(() => expect(threadTitled('Release planning').ownerUserId).toBe('u2'));
        await vi.waitFor(() => expect($$('.skyve-cockpit-member .skyve-cockpit-text-button')).toHaveLength(0));
    });

    it('moves with the arrow keys (wrapping), Home and End, which go no further, and closes on Tab with focus on its button', async () => {
        await start();
        await messagesTab();
        await open('Release planning');
        const button = $('[aria-label="Conversation options"]');
        button.click();
        await vi.waitFor(() => expect(document.activeElement?.textContent.trim()).toBe('Mute'));
        const heard = [];
        panel().addEventListener('keydown', (event) => heard.push(event.key));
        const focused = () => document.activeElement.textContent.trim();
        key(document.activeElement, 'ArrowUp');
        expect(focused()).toBe('Members');
        key(document.activeElement, 'ArrowDown');
        expect(focused()).toBe('Mute');
        key(document.activeElement, 'ArrowDown');
        expect(focused()).toBe('Notify me of every message');
        key(document.activeElement, 'End');
        expect(focused()).toBe('Members');
        key(document.activeElement, 'Home');
        expect(focused()).toBe('Mute');
        expect(heard).toEqual([]);
        key(document.activeElement, 'Tab');
        await vi.waitFor(() => expect($('[role="menu"]')).toBeNull());
        expect(document.activeElement).toBe(button);
        expect(heard).toEqual(['Tab']);
    });

    it('offers no Leave on a direct thread', async () => {
        await start();
        await messagesTab();
        await open('Priya Shah');
        $('[aria-label="Conversation options"]').click();
        await vi.waitFor(() => expect($$('[role="menu"] button').map((b) => b.textContent.trim())).toEqual(['Mute', 'Members']));
    });

    it('lets a channel\'s owner add someone who is not a member yet, from the directory', async () => {
        await start();
        await messagesTab();
        await open('Release planning');
        $('[aria-label="Conversation options"]').click();
        await vi.waitFor(() => expect($('[role="menu"]')).not.toBeNull());
        $$('[role="menu"] button').find((b) => b.textContent.trim() === 'Members').click();
        await vi.waitFor(() => expect($$('.skyve-cockpit-member')).toHaveLength(3));
        type($('.skyve-cockpit-members .skyve-cockpit-people input'), 'grace');
        await vi.waitFor(() => expect($$('.skyve-cockpit-people-found button').map((b) => b.textContent.trim())).toEqual(['Grace Hopper']));
        const grace = $('.skyve-cockpit-people-found button');
        expect(grace.getAttribute('aria-disabled')).toBe('false');
        grace.click();
        await vi.waitFor(() => expect($$('.skyve-cockpit-member .skyve-cockpit-row-title').map((m) => m.textContent)).toContain('Grace Hopper'));
        const added = standIn.server.requests.find((r) => (r.method === 'POST') && r.path.endsWith('/members'));
        expect(added.body).toEqual({ add: ['u7'], remove: [] });
        expect($('.skyve-cockpit-thread .skyve-cockpit-row-detail').textContent).toBe('Members: 4');
    });

    it('offers Follow on a record thread the user has not joined', async () => {
        await start();
        // the record's thread, which the user can read (they can read the record) but has left
        const thread = standIn.server.threads.find((t) => t.about?.bizId === 'ts1');
        standIn.server.members = standIn.server.members.filter((m) => !((m.threadId === thread.id) && (m.userId === 'u1')));
        await messagesTab();
        await vi.waitFor(() => expect($('[aria-labelledby="skyve-cockpit-this-record"] button')?.textContent).toContain('Week ending 22 Nov'));
        $('[aria-labelledby="skyve-cockpit-this-record"] button').click();
        await vi.waitFor(() => expect($$('.skyve-cockpit-message').length).toBe(2));
        $('[aria-label="Conversation options"]').click();
        await vi.waitFor(() => expect($$('[role="menu"] button').map((b) => b.textContent.trim())).toEqual(['Follow', 'Members']));
        $$('[role="menu"] button')[0].click();
        await vi.waitFor(() => expect(standIn.server.members.some((m) => (m.threadId === thread.id) && (m.userId === 'u1'))).toBe(true));
    });
});

describe('the Activity tab', () => {
    it('opens a message notification\'s thread in the Messages tab, and marks the notification read', async () => {
        await start();
        window.SKYVE.cockpit.open();
        await panelCode();
        await vi.waitFor(() => expect($$('.skyve-cockpit-notification').length).toBeGreaterThan(0));
        const notification = standIn.notifyMessage(threadTitled('Release planning').id);
        await vi.waitFor(() => expect($$('.skyve-cockpit-notification')[0].textContent).toContain('Release planning'));
        const row = $$('.skyve-cockpit-notification')[0].querySelector('[data-skyve-cockpit-row]');
        expect(row.tagName).toBe('BUTTON');
        row.click();
        await vi.waitFor(() => expect($('.skyve-cockpit-thread-name')?.textContent).toBe('Release planning'));
        expect(state.tab).toBe('messages');
        await vi.waitFor(() => expect(notification.read).not.toBeNull());
        // the row clicked has gone: focus goes to the composer rather than staying lost
        await vi.waitFor(() => expect(document.activeElement).toBe(composer()));
    });
});

describe('the ?t= link', () => {
    it('opens the panel on the thread, on a narrow window too, and takes t out of the address', async () => {
        await start({ width: 800, query: () => `?a=e&m=time&d=Timesheet&i=ts1&t=${threadTitled('Long thread').id}` });
        await vi.waitFor(() => expect($('.skyve-cockpit-thread-name')?.textContent).toBe('Long thread'));
        expect(state.open).toBe(true);
        expect(state.tab).toBe('messages');
        expect(window.location.search).toBe('?a=e&m=time&d=Timesheet&i=ts1');
        await vi.waitFor(() => expect($$('.skyve-cockpit-message')).toHaveLength(30));
        expect($('.skyve-cockpit-day')).not.toBeNull();
    });

    it('shows the thread list with the server\'s message for a thread the user cannot have', async () => {
        await start({ query: '?t=nope' });
        await vi.waitFor(() => expect(state.error).toBe('That conversation was not found.'));
        await vi.waitFor(() => expect($('.skyve-cockpit-messages')).not.toBeNull());
        expect(window.location.search).toBe('');
    });
});

describe('the Messages tab\'s source', () => {
    it('never sets HTML: no innerHTML, outerHTML, insertAdjacentHTML or v-html', () => {
        const dir = path.resolve(__dirname, '../src/cockpit');
        for (const file of ['MessagesTab.vue', 'ThreadView.vue', 'Composer.vue', 'NewThread.vue', 'PeoplePicker.vue', 'MessageText.js', 'markdown.js', 'messages.js']) {
            const source = fs.readFileSync(path.join(dir, file), 'utf8');
            expect(source, file).not.toMatch(/innerHTML|outerHTML|insertAdjacentHTML|v-html/);
        }
    });
});
