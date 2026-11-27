// @vitest-environment jsdom
// cockpit.js, the cockpit's entry module, replaces the SKYVE.cockpit stub (common/util.js) and replays the calls the
// page made before it ran, in call order, whatever that order: a page's calls to open() or close() before mount()
// win over the open state the last page stored. fetch is stubbed with a server that answers the counts and lists.
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import { ENGLISH } from '../src/cockpit/strings.js';
import { answer } from './support/server.js';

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
const options = { strings: ENGLISH, user: { id: 'u1', name: 'U' }, renderer: 'pf' };

beforeEach(() => {
    delete window.SKYVE;
    localStorage.clear();
    // wide, so the panel docks rather than becoming a sheet
    window.innerWidth = 1280;
    document.body.innerHTML = '<button id="cockpit-button" type="button">C</button><div id="mount"></div>';
    requests = [];
    vi.stubGlobal('fetch', vi.fn(async (url) => {
        requests.push(url);
        return answer(200, url.endsWith('/counts') ? { activity: 2, messages: 0, inbox: 1 } : { items: [], more: false }, 'token');
    }));
});

afterEach(() => {
    // the panel's own app (and the Activity tab's minute ticker with it)
    element()?.__vue_app__?.unmount();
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
        // mount and changed() both ask for the counts: one fetch, the second sharing it or following it
        await vi.waitFor(() => expect(button().querySelector('.skyve-cockpit-badge').textContent).toBe('3'));
        expect(requests.every((url) => url === '/cockpit/counts')).toBe(true);
        expect(button().getAttribute('aria-label')).toBe('Cockpit needs your attention: 3');
        expect(button().getAttribute('title')).toBe('Cockpit needs your attention: 3');
        expect(button().getAttribute('aria-pressed')).toBe('false');
    });

    it('opens the panel for an open() made before mount(), over a closed state stored by the last page', async () => {
        localStorage.setItem('skyve.cockpit.open', 'false');
        window.SKYVE = { cockpit: stub(['open'], ['mount', element(), options], ['attachButton', button()]) };
        const state = await runEntry();
        expect(state.open).toBe(true);
        await vi.waitFor(() => expect(element().querySelector('#skyve-cockpit')).not.toBeNull());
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
        await vi.waitFor(() => expect(element().querySelector('#skyve-cockpit.skyve-cockpit-sheet')).not.toBeNull());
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
