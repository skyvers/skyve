// The stubs in skyve-web's common/util.js queue the calls made to skyve-vue's entries (SKYVE.listgrid, SKYVE.cockpit)
// before the entry has run. util.js is the first file of both skyve-min.js bundles, a classic script in the page's head;
// here it runs in a jsdom window as it does there.
import { readFileSync } from 'node:fs';
import { JSDOM, VirtualConsole } from 'jsdom';
import { describe, expect, it } from 'vitest';

const UTIL = readFileSync(new URL('../../skyve-web/src/js/common/util.js', import.meta.url), 'utf8');

/**
 * A page whose head runs util.js. before(window) runs first, as a script earlier in the page would.
 * Returns the window and the warnings it logged.
 */
function page(before) {
    const warnings = [];
    const virtualConsole = new VirtualConsole();
    virtualConsole.on('warn', (message) => warnings.push(message));
    const { window } = new JSDOM('<!doctype html><html><head></head><body></body></html>',
                                    { url: 'http://localhost/skyve/', runScripts: 'outside-only', virtualConsole });
    before?.(window);
    window.eval(UTIL);
    return { window, warnings };
}

/** The window's load event, after the page (and any module script in it) has run. */
function load(window) {
    window.dispatchEvent(new window.Event('load'));
}

describe('the stubs', () => {
    it('queue each SKYVE.listgrid call\'s arguments, in call order', () => {
        const { window } = page();
        window.SKYVE.listgrid({ containerId: 'a' });
        window.SKYVE.listgrid({ containerId: 'b' }, 'more');
        expect(window.SKYVE.listgrid.queue).toEqual([[{ containerId: 'a' }], [{ containerId: 'b' }, 'more']]);
    });

    it('give SKYVE.cockpit the six methods of the contract, each queueing [method, arguments] in call order', () => {
        const { window } = page();
        const cockpit = window.SKYVE.cockpit;
        expect(Object.keys(cockpit).sort()).toEqual(['attachButton', 'changed', 'close', 'context', 'mount', 'open', 'queue']);
        cockpit.mount('element', { renderer: 'pf' });
        cockpit.attachButton('button');
        cockpit.context({ module: 'admin' });
        cockpit.context(null);
        cockpit.open();
        cockpit.close();
        expect(cockpit.queue).toEqual([['mount', ['element', { renderer: 'pf' }]], ['attachButton', ['button']],
                                        ['context', [{ module: 'admin' }]], ['context', [null]], ['open', []], ['close', []]]);
    });

    it('queue a changed() call equal to one already queued only once, as pushes keep coming if the entry never loads', () => {
        const { window } = page();
        const cockpit = window.SKYVE.cockpit;
        cockpit.changed({ type: 'c', what: 'activity' });
        cockpit.changed({ type: 'c', what: 'messages', thread: 't1' });
        cockpit.changed({ type: 'c', what: 'activity' });
        cockpit.changed({ type: 'c', what: 'messages', thread: 't2' });
        cockpit.changed();
        cockpit.changed();
        expect(cockpit.queue).toEqual([['changed', [{ type: 'c', what: 'activity' }]],
                                        ['changed', [{ type: 'c', what: 'messages', thread: 't1' }]],
                                        ['changed', [{ type: 'c', what: 'messages', thread: 't2' }]],
                                        ['changed', []]]);
    });

    it('are defined only where the function is not already there', () => {
        const listgrid = () => 'the entry';
        const cockpit = { context: () => 'the entry' };
        const { window } = page((w) => {
            w.SKYVE = { listgrid, cockpit };
        });
        expect(window.SKYVE.listgrid).toBe(listgrid);
        expect(window.SKYVE.cockpit).toBe(cockpit);
    });

    it('leave other SKYVE names as they are', () => {
        const { window } = page((w) => {
            w.SKYVE = { Mine: 1 };
        });
        expect(window.SKYVE.Mine).toBe(1);
        expect(typeof window.SKYVE.listgrid).toBe('function');
    });
});

describe('the warning at load, when the list grid entry never ran', () => {
    it('is given once when the list grid stub is still in place and holds calls, naming it and its entry', () => {
        const { window, warnings } = page();
        window.SKYVE.listgrid({ containerId: 'a' });
        load(window);
        expect(warnings).toHaveLength(1);
        expect(warnings[0]).toMatch(/^SKYVE\.listgrid was called but skyve\/vue\/listgrid\.js has not run/);
        expect(warnings[0]).toContain('docs/skyve-12-changes.md');
    });

    it('is not given when the entry replaced the stub before load', () => {
        const { window, warnings } = page();
        window.SKYVE.listgrid({ containerId: 'a' });
        window.SKYVE.listgrid = () => {};
        load(window);
        expect(warnings).toEqual([]);
    });

    it('is not given when nothing called the list grid', () => {
        const { window, warnings } = page();
        load(window);
        expect(warnings).toEqual([]);
    });

    it('is not given for the cockpit: a page for a user who cannot use it has no cockpit entry, and its calls may wait', () => {
        const { window, warnings } = page();
        window.SKYVE.cockpit.context({ module: 'admin' });
        window.SKYVE.cockpit.changed({ type: 'c', what: 'activity' });
        load(window);
        expect(warnings).toEqual([]);
    });
});
