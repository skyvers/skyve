// @vitest-environment jsdom
// cockpit.js, the cockpit's entry module, replaces the SKYVE.cockpit stub (common/util.js) and replays the calls the
// page made before it ran, in call order, whatever that order: a page's calls to open() or close() before mount()
// win over the open state the last page stored. The first mount's fetch waits for the push stream to open (changed()
// with no item), or 2 seconds. fetch is stubbed with a server that answers the counts and lists.
import { afterEach, beforeAll, beforeEach, describe, expect, it, vi } from 'vitest';
import { answer } from './support/server.js';
import { OPTIONS, STRINGS_URL, panelCode, stringsAnswer, warmPanel } from './support/mount.js';

let requests;

/** The stub as common/util.js defines it, holding the calls the page made, each [methodName, argumentsArray]. */
function stub(...calls) {
    const queue = [];
    const cockpit = { queue };
    for (const name of ['mount', 'attachButton', 'context', 'changed', 'open', 'close']) {
        cockpit[name] = (...args) => queue.push([name, args]);
    }
    for (const [name, ...args] of calls) {
        cockpit[name](...args);
    }
    return cockpit;
}

/** Runs the entry module, fresh, and returns the cockpit's state module (the same instance the entry uses). */
async function runEntry() {
    vi.resetModules();
    await import('../src/cockpit.js');
    return (await import('../src/cockpit/state.js')).state;
}

const element = () => document.getElementById('mount');
const button = () => document.getElementById('cockpit-button');
const options = OPTIONS;

beforeAll(warmPanel);

beforeEach(() => {
    // the first mount's wait for the push stream ends only when a test says, and never in another test
    vi.useFakeTimers({ toFake: ['setTimeout', 'clearTimeout'] });
    delete window.SKYVE;
    localStorage.clear();
    // wide, so the panel docks rather than becoming a sheet
    window.innerWidth = 1280;
    document.body.innerHTML = '<button id="cockpit-button" type="button">C</button><div id="mount"></div>';
    requests = [];
    vi.stubGlobal('fetch', vi.fn(async (url) => {
        if (url === `/${STRINGS_URL}`) {
            return stringsAnswer();
        }
        requests.push(url);
        return answer(200, url.endsWith('/counts') ? { activity: 2, messages: 0, inbox: 1 } : { items: [], more: false }, 'token');
    }));
});

afterEach(() => {
    // the panel's own app (and the Activity tab's minute ticker with it)
    element()?.__vue_app__?.unmount();
    vi.useRealTimers();
    window.history.replaceState(null, '', '/');
    vi.unstubAllGlobals();
    vi.restoreAllMocks();
});

describe('the cockpit entry', () => {
    it('replaces the stub and replays its calls in order: mount, the button, the view, the stream opening', async () => {
        const context = { module: 'time', document: 'Timesheet', bizId: 't1', bizKey: 'Week 1', webId: 'w1' };
        window.SKYVE = { Util: 'kept', cockpit: stub(['mount', element(), options], ['attachButton', button()], ['context', context], ['changed']) };
        const state = await runEntry();
        expect(window.SKYVE.cockpit).not.toHaveProperty('queue');
        expect(Object.keys(window.SKYVE.cockpit).sort()).toEqual(['attachButton', 'changed', 'close', 'context', 'mount', 'open']);
        expect(window.SKYVE.Util).toBe('kept');
        expect(state.mounted).toBe(true);
        expect(state.context).toEqual(context);
        // the stream opened as the panel was mounted: the counts are fetched at once, once
        await vi.waitFor(() => expect(button().querySelector('.skyve-cockpit-badge').textContent).toBe('3'));
        expect(requests).toEqual(['/cockpit/counts']);
        expect(button().getAttribute('aria-label')).toBe('Cockpit needs your attention: 3');
        expect(button().getAttribute('title')).toBe('Cockpit needs your attention: 3');
        expect(button().getAttribute('aria-pressed')).toBe('false');
    });

    it('opens the panel for an open() made before mount(), over a closed state stored by the last page', async () => {
        localStorage.setItem('skyve.cockpit.open', 'false');
        window.SKYVE = { cockpit: stub(['open'], ['mount', element(), options], ['attachButton', button()]) };
        const state = await runEntry();
        expect(state.open).toBe(true);
        await panelCode();
        await vi.waitFor(() => expect(document.getElementById('skyve-cockpit-tab-activity')).not.toBeNull());
        expect(button().getAttribute('aria-pressed')).toBe('true');
        expect(document.body.classList.contains('skyve-cockpit-docked')).toBe(true);
    });

    it('keeps the panel closed for a close() made before mount(), over an open state stored by the last page', async () => {
        localStorage.setItem('skyve.cockpit.open', 'true');
        window.SKYVE = { cockpit: stub(['close'], ['mount', element(), options]) };
        const state = await runEntry();
        expect(state.open).toBe(false);
        expect(element().querySelector('#skyve-cockpit')).toBeNull();
        expect(localStorage.getItem('skyve.cockpit.open')).toBe('false');
    });

    it('restores the open state stored by the last page when the page made no open() or close()', async () => {
        localStorage.setItem('skyve.cockpit.open', 'true');
        window.SKYVE = { cockpit: stub(['mount', element(), options]) };
        const state = await runEntry();
        expect(state.open).toBe(true);
    });

    it('opens the panel for an open() made before mount() on a narrow window, where nothing stored is restored', async () => {
        window.innerWidth = 800;
        window.SKYVE = { cockpit: stub(['open'], ['mount', element(), options]) };
        const state = await runEntry();
        expect(state.open).toBe(true);
        await panelCode();
        await vi.waitFor(() => expect(element().querySelector('#skyve-cockpit.skyve-cockpit-sheet [role="tab"]')).not.toBeNull());
    });

    it('does not restore it on a narrow window, where the panel would be a sheet over the page', async () => {
        window.innerWidth = 800;
        localStorage.setItem('skyve.cockpit.open', 'true');
        window.SKYVE = { cockpit: stub(['mount', element(), options]) };
        const state = await runEntry();
        expect(state.open).toBe(false);
        expect(localStorage.getItem('skyve.cockpit.open')).toBe('true');
    });

    it('carries on past a queued call that throws, logging it', async () => {
        const errors = vi.spyOn(console, 'error').mockImplementation(() => {});
        const queued = stub(['context', { module: 'a' }]);
        queued.queue.push(['nothing', []]);
        queued.context({ module: 'b' });
        window.SKYVE = { cockpit: queued };
        const state = await runEntry();
        expect(state.context).toEqual({ module: 'b' });
        expect(errors).toHaveBeenCalledTimes(1);
        expect(errors.mock.calls[0][0]).toBe('SKYVE.cockpit.nothing: a queued call failed');
    });

    it('works with no stub and no SKYVE (the dev page), and takes calls made after it ran', async () => {
        const state = await runEntry();
        window.SKYVE.cockpit.context({ module: 'c' });
        window.SKYVE.cockpit.context(null);
        expect(state.context).toBeNull();
        window.SKYVE.cockpit.context();
        expect(state.context).toBeNull();
    });
});

describe('the first mount\'s fetch', () => {
    const COUNTS = '/cockpit/counts';
    const ACTIVITY = ['/cockpit/notifications?limit=20', '/cockpit/reminders'];
    /** What has been fetched, in an order of its own, as the order of the calls is not the point. */
    const fetched = () => requests.toSorted();
    const once = [COUNTS, ...ACTIVITY];

    /** Lets the panel load, and every fetch asked for and what its answer starts run: setImmediate is not faked. */
    async function settle() {
        await panelCode();
        for (let i = 0; i < 5; i++) {
            await new Promise((resolve) => {
                setImmediate(resolve);
            });
        }
    }

    /** Runs the entry on a page whose stream has not opened, the panel restored open or closed, and lets it settle. */
    async function page(open) {
        localStorage.setItem('skyve.cockpit.open', String(open));
        window.SKYVE = { cockpit: stub(['attachButton', button()], ['mount', element(), options], ['context', null]) };
        const state = await runEntry();
        await settle();
        return state;
    }

    it('waits for the stream to open, then is made once: the counts, the panel closed', async () => {
        await page(false);
        expect(requests).toEqual([]);
        window.SKYVE.cockpit.changed();
        await settle();
        expect(requests).toEqual([COUNTS]);
        expect(button().querySelector('.skyve-cockpit-badge').textContent).toBe('3');
        vi.advanceTimersByTime(60000);
        await settle();
        expect(requests).toEqual([COUNTS]);
    });

    it('waits for the stream to open, then is made once: the counts and the tab, the panel restored open', async () => {
        await page(true);
        expect(requests).toEqual([]);
        window.SKYVE.cockpit.changed();
        await settle();
        expect(fetched()).toEqual(once);
        expect(element().querySelector('output')).toBeNull();
        expect(element().querySelector('.skyve-cockpit-empty').textContent).toBe('No notifications');
        vi.advanceTimersByTime(60000);
        await settle();
        expect(fetched()).toEqual(once);
    });

    it('is shown as loading while it waits, with the tab\'s buttons, and never as nothing here', async () => {
        await page(true);
        expect(element().querySelector('output').textContent).toBe('Loading');
        expect(element().textContent).not.toContain('No notifications');
        expect(document.getElementById('skyve-cockpit-new-reminder')).not.toBeNull();
    });

    it('is made after 2 seconds when no stream has opened, and again when one opens later', async () => {
        await page(true);
        vi.advanceTimersByTime(1999);
        await settle();
        expect(requests).toEqual([]);
        vi.advanceTimersByTime(1);
        await settle();
        expect(fetched()).toEqual(once);
        window.SKYVE.cockpit.changed();
        await settle();
        expect(fetched()).toEqual([...once, ...once].toSorted());
    });

    it('is made again whenever the stream reopens (plan decision 22)', async () => {
        await page(true);
        window.SKYVE.cockpit.changed();
        await settle();
        window.SKYVE.cockpit.changed();
        await settle();
        // what is on screen at once, the counts after their delay
        expect(fetched()).toEqual([...once, ...ACTIVITY].toSorted());
        vi.advanceTimersByTime(2000);
        await settle();
        expect(fetched()).toEqual([...once, ...once].toSorted());
    });

    it.each([
        ['in the queue', async () => {
            window.SKYVE = { cockpit: stub(['changed'], ['attachButton', button()], ['mount', element(), options]) };
            await runEntry();
        }],
        ['before the host drew the panel', async () => {
            await runEntry();
            window.SKYVE.cockpit.changed();
            await settle();
            window.SKYVE.cockpit.mount(element(), options);
        }]
    ])('is made at once, once, when the stream opened before the mount, %s', async (when, run) => {
        localStorage.setItem('skyve.cockpit.open', 'true');
        await run();
        await settle();
        expect(fetched()).toEqual(once);
        vi.advanceTimersByTime(60000);
        await settle();
        expect(fetched()).toEqual(once);
    });

    it('does not hold a push\'s fetch while it waits (but for its delay), and is still made when the stream opens', async () => {
        vi.spyOn(Math, 'random').mockReturnValue(0.5);
        await page(false);
        window.SKYVE.cockpit.changed({ type: 'c', what: 'activity' });
        vi.advanceTimersByTime(1000);
        await settle();
        expect(requests).toEqual([COUNTS]);
        window.SKYVE.cockpit.changed();
        await settle();
        expect(requests).toEqual([COUNTS, COUNTS]);
    });

    it('does not hold what the user opens while it waits: the tab is fetched at once', async () => {
        await page(false);
        button().click();
        await settle();
        expect(fetched()).toEqual(ACTIVITY);
        document.getElementById('skyve-cockpit-tab-messages').click();
        await settle();
        expect(fetched()).toEqual([...ACTIVITY, '/cockpit/preferences', '/cockpit/threads?limit=20'].toSorted());
    });

    it('does not hold a POST the user makes while it waits: the token is asked for at once', async () => {
        await page(true);
        [...element().querySelectorAll('button')].find((b) => b.textContent.includes('Mark all read')).click();
        await settle();
        // the GET that brings the token, the POST, and the counts as after every mark read
        expect(requests).toEqual([COUNTS, '/cockpit/notifications/read', COUNTS]);
    });

    it('is the page\'s first only: a second mount fetches at once', async () => {
        await page(true);
        window.SKYVE.cockpit.changed();
        await settle();
        requests.length = 0;
        window.SKYVE.cockpit.mount(element(), options);
        await settle();
        expect(fetched()).toEqual(once);
    });

    it('is the page\'s first only, while it waits too: the second mount\'s is made at once, and the stream\'s once', async () => {
        await page(true);
        window.SKYVE.cockpit.mount(element(), options);
        await settle();
        expect(fetched()).toEqual(once);
        window.SKYVE.cockpit.changed();
        await settle();
        vi.advanceTimersByTime(60000);
        await settle();
        expect(fetched()).toEqual([...once, ...once].toSorted());
    });

    it('does not hold the thread a ?t= link opens, and never fetches the Activity tab it replaces', async () => {
        window.history.replaceState(null, '', '/?t=t1');
        await page(true);
        expect(requests).toContain('/cockpit/threads/t1');
        expect(requests.filter((url) => ACTIVITY.includes(url) || (url === COUNTS))).toEqual([]);
        window.SKYVE.cockpit.changed();
        await settle();
        expect(requests.filter((url) => url === COUNTS)).toEqual([COUNTS]);
    });
});
