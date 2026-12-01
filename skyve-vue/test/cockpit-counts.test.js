// @vitest-environment jsdom
// The counts (src/cockpit/counts.js): a fetch at once, and the one a push asks for, which waits a random time up to 2
// seconds that pushes share and that a fetch at once takes the place of; and whose inbox count stands, the counts' or
// the Inbox tab's sum. The entry's pushes use them (cockpit-replay.test.js and cockpit-inbox.test.js have the page's
// first fetch and the Inbox tab). fetch is stubbed with a server that answers the counts; setTimeout is faked.
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import { answer, held } from './support/server.js';
import { OPTIONS } from './support/mount.js';

let state;
let counts;
let requests;
/** What the server answers next for the counts, or null for the usual. */
let next;

/** Lets every fetch asked for, and what its answer starts, run: setImmediate is not faked. */
async function settle() {
    for (let i = 0; i < 5; i++) {
        await new Promise((resolve) => {
            setImmediate(resolve);
        });
    }
}

/** Passes time, and lets what it starts run. */
async function pass(milliseconds) {
    vi.advanceTimersByTime(milliseconds);
    await settle();
}

/** How many times the counts have been fetched. */
const fetched = () => requests.filter((url) => url === '/cockpit/counts').length;

beforeEach(async () => {
    vi.useFakeTimers({ toFake: ['setTimeout', 'clearTimeout'] });
    vi.resetModules();
    delete window.SKYVE;
    localStorage.clear();
    window.innerWidth = 1280;
    document.body.innerHTML = '<div id="mount"></div>';
    ({ state } = await import('../src/cockpit/state.js'));
    counts = await import('../src/cockpit/counts.js');
    requests = [];
    next = null;
    vi.stubGlobal('fetch', vi.fn(async (url) => {
        requests.push(url);
        const given = next;
        next = null;
        return given?.promise ?? given ?? answer(200, { activity: 2, messages: 1, inbox: 5 }, 'token');
    }));
});

afterEach(() => {
    vi.useRealTimers();
    vi.unstubAllGlobals();
    vi.restoreAllMocks();
});

describe('a counts fetch that a push asks for', () => {
    it.each([[0, 0], [0.25, 500], [0.999, 1998]])('waits a random part of 2 seconds: %d of it', async (random, delay) => {
        vi.spyOn(Math, 'random').mockReturnValue(random);
        counts.refreshCountsSoon();
        await settle();
        expect(fetched()).toBe(0);
        if (delay) {
            await pass(delay - 1);
            expect(fetched()).toBe(0);
        }
        await pass(1);
        expect(fetched()).toBe(1);
        expect(state.counts).toEqual({ activity: 2, messages: 1, inbox: 5 });
    });

    it('is shared by the pushes that arrive while it waits, whose time is not extended', async () => {
        const random = vi.spyOn(Math, 'random').mockReturnValueOnce(0.5).mockReturnValue(0.9);
        counts.refreshCountsSoon();
        await pass(400);
        counts.refreshCountsSoon();
        await pass(599);
        counts.refreshCountsSoon();
        expect(fetched()).toBe(0);
        await pass(1);
        expect(fetched()).toBe(1);
        await pass(10000);
        expect(fetched()).toBe(1);
        expect(random).toHaveBeenCalledTimes(1);
    });

    it('is followed by another for a push that arrives after it was sent, whether or not it has been answered', async () => {
        vi.spyOn(Math, 'random').mockReturnValue(0.5);
        next = held(answer(200, { activity: 1, messages: 0, inbox: 0 }));
        const first = next;
        counts.refreshCountsSoon();
        await pass(1000);
        expect(fetched()).toBe(1);
        counts.refreshCountsSoon();
        await pass(1000);
        // the second waits for the first's answer, as counts are fetched one at a time
        expect(fetched()).toBe(1);
        first.release();
        await settle();
        expect(fetched()).toBe(2);
        expect(state.counts.activity).toBe(2);
    });

    it('is replaced by a fetch at once', async () => {
        vi.spyOn(Math, 'random').mockReturnValue(0.5);
        counts.refreshCountsSoon();
        await counts.refreshCounts();
        expect(fetched()).toBe(1);
        await pass(10000);
        expect(fetched()).toBe(1);
        // and the next push waits anew
        counts.refreshCountsSoon();
        await pass(1000);
        expect(fetched()).toBe(2);
    });
});

describe('the inbox count', () => {
    beforeEach(() => {
        vi.spyOn(Math, 'random').mockReturnValue(0.5);
    });

    it('is the counts\' when the Inbox tab has set none since they were asked for', async () => {
        counts.setInboxCount(28);
        expect(state.counts.inbox).toBe(28);
        counts.refreshCountsSoon();
        await pass(1000);
        expect(state.counts.inbox).toBe(5);
        counts.setInboxCount(28);
        await counts.refreshCounts();
        expect(state.counts.inbox).toBe(5);
    });

    it('is the Inbox tab\'s sum when it arrives while the counts wait to be fetched', async () => {
        counts.refreshCountsSoon();
        await pass(500);
        counts.setInboxCount(28);
        // a push that shares the wait leaves it so
        counts.refreshCountsSoon();
        await pass(500);
        expect(fetched()).toBe(1);
        expect(state.counts).toEqual({ activity: 2, messages: 1, inbox: 28 });
    });

    it('is the Inbox tab\'s sum when it arrives while the counts are being fetched', async () => {
        next = held(answer(200, { activity: 2, messages: 1, inbox: 5 }));
        const { release } = next;
        const done = counts.refreshCounts();
        await settle();
        counts.setInboxCount(28);
        release();
        await done;
        expect(state.counts.inbox).toBe(28);
    });

    it('is still the sum when a fetch at once takes the place of the one that waited for it', async () => {
        counts.refreshCountsSoon();
        counts.setInboxCount(28);
        await counts.refreshCounts();
        expect(state.counts.inbox).toBe(28);
    });
});

describe('the entry', () => {
    /** Runs the entry and mounts the panel, closed, with its first fetch made. */
    async function page() {
        await import('../src/cockpit.js');
        window.SKYVE.cockpit.mount(document.getElementById('mount'), OPTIONS);
        window.SKYVE.cockpit.changed();
        await settle();
        expect(fetched()).toBe(1);
        requests = [];
        vi.spyOn(Math, 'random').mockReturnValue(0.5);
    }

    it('answers a burst of pushes of every kind, and the stream reopening, with one counts fetch', async () => {
        await page();
        for (const what of ['activity', 'messages', 'inbox', 'activity']) {
            window.SKYVE.cockpit.changed({ type: 'c', what, thread: 't1' });
            await pass(100);
        }
        window.SKYVE.cockpit.changed();
        expect(requests).toEqual([]);
        await pass(600);
        expect(requests).toEqual(['/cockpit/counts']);
        await pass(10000);
        expect(requests).toEqual(['/cockpit/counts']);
    });

    it('fetches the counts at once for the user\'s own action, in place of the push\'s fetch that waits', async () => {
        await page();
        const { markRead } = await import('../src/cockpit/activity.js');
        window.SKYVE.cockpit.changed({ type: 'c', what: 'activity' });
        await markRead({ id: 'n1', read: null });
        await settle();
        expect(requests).toEqual(['/cockpit/notifications/n1/read', '/cockpit/counts']);
        await pass(10000);
        expect(fetched()).toBe(1);
    });

    it('fetches the counts at once for a second mount, in place of the push\'s fetch that waits', async () => {
        await page();
        window.SKYVE.cockpit.changed({ type: 'c', what: 'activity' });
        window.SKYVE.cockpit.mount(document.getElementById('mount'), OPTIONS);
        await settle();
        expect(requests).toEqual(['/cockpit/counts']);
        await pass(10000);
        expect(fetched()).toBe(1);
    });

    it('fetches the counts at once when the stream first opens, in place of the push\'s fetch that waits', async () => {
        vi.spyOn(Math, 'random').mockReturnValue(0.5);
        await import('../src/cockpit.js');
        window.SKYVE.cockpit.mount(document.getElementById('mount'), OPTIONS);
        window.SKYVE.cockpit.changed({ type: 'c', what: 'activity' });
        window.SKYVE.cockpit.changed();
        await settle();
        expect(fetched()).toBe(1);
        await pass(10000);
        expect(fetched()).toBe(1);
    });
});
