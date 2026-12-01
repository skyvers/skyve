// @vitest-environment jsdom
// The counts (src/cockpit/counts.js): a fetch at once, and the one a push asks for, which waits a random time up to the
// push's spread (2 seconds with none) that pushes share, and may shorten, and that a fetch at once takes the place of; and whose inbox count stands, the counts' or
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
    vi.useFakeTimers({ toFake: ['setTimeout', 'clearTimeout', 'performance'] });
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
        vi.spyOn(Math, 'random').mockReturnValueOnce(0.5).mockReturnValue(0.9);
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
    });

    it.each([
        ['as long as the push says', 10, 5],
        ['longer than 2 seconds when the push says', 5000, 2500],
        ['at most 10 seconds', 10000, 5000],
        ['at most 10 seconds, whatever the push says', 1e9, 5000],
        ['no time when the push says none', 0, 0],
        ['up to 2 seconds when the push does not say', undefined, 1000],
        ['up to 2 seconds for a null', null, 1000],
        ['up to 2 seconds for a negative number', -1, 1000],
        ['up to 2 seconds for what is not finite', Number.POSITIVE_INFINITY, 1000],
        ['up to 2 seconds for what is not a number', Number.NaN, 1000],
        ['up to 2 seconds for text', '10', 1000]
    ])('waits %s (spread %s)', async (what, spread, delay) => {
        vi.spyOn(Math, 'random').mockReturnValue(0.5);
        counts.refreshCountsSoon(spread);
        if (delay) {
            await pass(delay - 1);
        }
        await settle();
        expect(fetched()).toBe(0);
        await pass(1);
        expect(fetched()).toBe(1);
        await pass(20000);
        expect(fetched()).toBe(1);
    });

    it('is moved to the earlier time of a push that shares it, once', async () => {
        vi.spyOn(Math, 'random').mockReturnValue(0.5);
        counts.refreshCountsSoon(10000);
        await pass(1000);
        counts.refreshCountsSoon(20);
        await pass(9);
        expect(fetched()).toBe(0);
        await pass(1);
        expect(fetched()).toBe(1);
        await pass(20000);
        expect(fetched()).toBe(1);
        // and the next waits for its own time
        counts.refreshCountsSoon(20);
        await pass(10);
        expect(fetched()).toBe(2);
    });

    it('is never moved later, nor for a push that is due as it is, measured from when each arrives', async () => {
        vi.spyOn(Math, 'random').mockReturnValue(0.5);
        counts.refreshCountsSoon(2000);
        await pass(600);
        // due 500 ms from now, 100 ms after the one that waits
        counts.refreshCountsSoon(1000);
        // due with it
        counts.refreshCountsSoon(800);
        counts.refreshCountsSoon(10000);
        await pass(399);
        expect(fetched()).toBe(0);
        await pass(1);
        expect(fetched()).toBe(1);
        await pass(20000);
        expect(fetched()).toBe(1);
    });

    it('is moved to now by a push that spreads over no time, and not fetched twice', async () => {
        vi.spyOn(Math, 'random').mockReturnValue(0.5);
        counts.refreshCountsSoon(10000);
        counts.refreshCountsSoon(0);
        await pass(0);
        expect(fetched()).toBe(1);
        await pass(20000);
        expect(fetched()).toBe(1);
    });

    it('is replaced by a fetch at once after it has been moved', async () => {
        vi.spyOn(Math, 'random').mockReturnValue(0.5);
        counts.refreshCountsSoon(10000);
        counts.refreshCountsSoon(1000);
        await counts.refreshCounts();
        await pass(20000);
        expect(fetched()).toBe(1);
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

    it('is the counts\', sent after the Inbox tab\'s sum was set, at once or after the delay', async () => {
        counts.setInboxCount(28);
        expect(state.counts.inbox).toBe(28);
        counts.refreshCountsSoon();
        await pass(1000);
        expect(state.counts.inbox).toBe(5);
        counts.setInboxCount(28);
        await counts.refreshCounts();
        expect(state.counts.inbox).toBe(5);
    });

    it('is the counts\' when the sum was set while they waited: they were sent after it, and the server has a newer count', async () => {
        counts.refreshCountsSoon();
        await pass(500);
        counts.setInboxCount(28);
        next = answer(200, { activity: 2, messages: 1, inbox: 31 });
        // a push that shares the wait
        counts.refreshCountsSoon();
        await pass(500);
        expect(fetched()).toBe(1);
        expect(state.counts).toEqual({ activity: 2, messages: 1, inbox: 31 });
    });

    it('is the counts\' when a push moved the fetch that waited as the sum was set earlier', async () => {
        counts.refreshCountsSoon(10000);
        counts.setInboxCount(28);
        next = answer(200, { activity: 2, messages: 1, inbox: 31 });
        counts.refreshCountsSoon(10);
        await pass(5);
        expect(fetched()).toBe(1);
        expect(state.counts.inbox).toBe(31);
    });

    it('is the counts\' when a user action\'s fetch took the place of the one that waited as the sum was set', async () => {
        counts.refreshCountsSoon(10000);
        counts.setInboxCount(28);
        next = answer(200, { activity: 2, messages: 1, inbox: 31 });
        counts.refreshCountsSoon(10000);
        await counts.refreshCounts();
        expect(state.counts.inbox).toBe(31);
    });

    it('is the Inbox tab\'s sum when it is set while the counts are being fetched', async () => {
        next = held(answer(200, { activity: 2, messages: 1, inbox: 5 }));
        const { release } = next;
        const done = counts.refreshCounts();
        await settle();
        counts.setInboxCount(28);
        release();
        await done;
        expect(state.counts).toEqual({ activity: 2, messages: 1, inbox: 28 });
    });

    it('is the second fetch\'s when that was sent after the sum that stood against the first', async () => {
        next = held(answer(200, { activity: 2, messages: 1, inbox: 5 }));
        const { release } = next;
        counts.refreshCounts();
        await settle();
        counts.setInboxCount(28);
        // asked for while the first is in flight, it is sent when that has been answered
        const second = counts.refreshCounts();
        release();
        await settle();
        await second;
        expect(fetched()).toBe(2);
        expect(state.counts.inbox).toBe(5);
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

    it('spreads a push\'s fetch over the time the push says, and the stream reopening\'s over 2 seconds', async () => {
        await page();
        window.SKYVE.cockpit.changed({ type: 'c', what: 'activity', spread: 10000 });
        await pass(4999);
        expect(requests).toEqual([]);
        await pass(1);
        expect(fetched()).toBe(1);
        window.SKYVE.cockpit.changed();
        await pass(999);
        expect(fetched()).toBe(1);
        await pass(1);
        expect(fetched()).toBe(2);
    });

    it('does not hold a direct message behind a large channel\'s push', async () => {
        await page();
        window.SKYVE.cockpit.changed({ type: 'c', what: 'messages', thread: 'large', spread: 10000 });
        await pass(100);
        window.SKYVE.cockpit.changed({ type: 'c', what: 'messages', thread: 'direct', spread: 20 });
        await pass(10);
        expect(requests).toEqual(['/cockpit/counts']);
        await pass(20000);
        expect(requests).toEqual(['/cockpit/counts']);
    });

    it('fetches the counts once for a push that spreads over no time', async () => {
        await page();
        window.SKYVE.cockpit.changed({ type: 'c', what: 'activity', spread: 0 });
        expect(requests).toEqual([]);
        await pass(0);
        expect(requests).toEqual(['/cockpit/counts']);
        await pass(20000);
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
