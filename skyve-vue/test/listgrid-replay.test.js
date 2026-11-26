// @vitest-environment jsdom
// listgrid.js, the list grid's entry module, replaces the SKYVE.listgrid stub (common/util.js) and replays the calls the
// page made before it ran: the page's inline SKYVE.listgrid(...) calls run first, as a module runs once the page is
// parsed. ListGrid.vue stands in here as a component that records which grids mount, in what order.
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';

vi.mock('../src/ListGrid.vue', () => ({
    default: {
        props: ['containerId'],
        mounted() {
            globalThis.mountedGrids.push(this.containerId);
        },
        render: () => null
    }
}));

/** The stub as common/util.js defines it, holding the calls the page made. */
function stub(...calls) {
    const queue = [];
    const listgrid = (...args) => queue.push(args);
    listgrid.queue = queue;
    for (const args of calls) {
        listgrid(...args);
    }
    return listgrid;
}

/** Runs the entry module, fresh, then the timer each call sets to mount its grid once the container has rendered. */
async function runEntry() {
    vi.resetModules();
    await import('../src/listgrid.js');
    vi.runAllTimers();
}

beforeEach(() => {
    globalThis.mountedGrids = [];
    document.body.innerHTML = '<div id="a"></div><div id="b"></div><div id="c"></div>';
    delete window.SKYVE;
    vi.useFakeTimers();
});

afterEach(() => {
    vi.useRealTimers();
    vi.restoreAllMocks();
    for (const id of ['a', 'b', 'c']) {
        window[id]?.unmount?.();
        delete window[id];
    }
});

describe('the list grid entry', () => {
    it('replaces the stub and replays its calls in call order', async () => {
        window.SKYVE = { listgrid: stub([{ containerId: 'b' }], [{ containerId: 'a' }], [{ containerId: 'c' }]) };
        await runEntry();
        expect(globalThis.mountedGrids).toEqual(['b', 'a', 'c']);
        expect(window.SKYVE.listgrid).not.toHaveProperty('queue');
    });

    it('carries on past a call that throws, logging it, as separate inline scripts would', async () => {
        const errors = vi.spyOn(console, 'error').mockImplementation(() => {});
        window.SKYVE = { listgrid: stub([{ containerId: 'a' }], [null], [{ containerId: 'b' }]) };
        await runEntry();
        expect(globalThis.mountedGrids).toEqual(['a', 'b']);
        expect(errors).toHaveBeenCalledTimes(1);
        expect(errors.mock.calls[0][0]).toBe('SKYVE.listgrid failed for a call made before listgrid.js ran');
        expect(errors.mock.calls[0][1]).toEqual([null]);
    });

    it('works with no stub and no SKYVE (the dev page), and takes calls made after it ran', async () => {
        await runEntry();
        expect(typeof window.SKYVE.listgrid).toBe('function');
        window.SKYVE.listgrid({ containerId: 'c' });
        vi.runAllTimers();
        expect(globalThis.mountedGrids).toEqual(['c']);
    });

    it('keeps the other SKYVE names', async () => {
        window.SKYVE = { Util: 'kept', listgrid: stub() };
        await runEntry();
        expect(window.SKYVE.Util).toBe('kept');
    });
});
