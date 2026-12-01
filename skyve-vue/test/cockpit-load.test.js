// @vitest-environment jsdom
// The panel is loaded the first time it is opened (src/cockpit/load.js): its code (cockpitPanel.js) and its strings, once,
// whatever opens it, and never before. Until then its place (src/cockpit/shell.js) is a panel with its title, Close and
// "Loading", or the alert that it could not be loaded. What is asked for while it loads is what it then shows. The code
// and the strings are held back, or fail, when a test says; fetch is stubbed with a server of empty lists.
import { afterEach, beforeAll, beforeEach, describe, expect, it, vi } from 'vitest';
import { ENGLISH } from '../src/cockpit/strings.js';
import { answer, held } from './support/server.js';
import { INLINE, OPTIONS, STRINGS_URL, panelCode, stringsAnswer, warmPanel } from './support/mount.js';

const CODE = '../src/cockpit/cockpitPanel.js';

let state;
let layouts;
/** The calls to the server but the strings' ones, and the strings' ones. */
let requests;
let stringsRequests;
/** What the server answers for the strings, taken in turn: an answer, a held one or an Error; the usual when none is left. */
let stringsAnswers;
/** How many times the code has been imported, and what each import does, taken in turn: it waits, or it throws. */
let codeImports;
let codeGates;

const $ = (selector) => document.querySelector(selector);
const element = () => document.getElementById('mount');
const button = () => document.getElementById('cockpit-button');
const panel = () => document.getElementById('skyve-cockpit');
const closeButton = () => panel().querySelector('.skyve-cockpit-header button');
const tab = (name) => document.getElementById(`skyve-cockpit-tab-${name}`);
const alertText = () => panel()?.querySelector('[role="alert"]')?.textContent;
const loadingText = () => panel()?.querySelector('output.skyve-cockpit-empty')?.textContent;

/** Lets everything asked for, and what it starts, run, without waiting for a held answer: setImmediate is not faked. */
async function settle() {
    for (let i = 0; i < 10; i++) {
        await new Promise((resolve) => {
            setImmediate(resolve);
        });
    }
}

/** Lets the panel load as far as it can: the first evaluation of its code, when it is not held back, takes a while. */
async function load() {
    await settle();
    await panelCode();
    await settle();
}

/** Holds back the next answer for the strings, or the next import of the code: answers the function that lets it go. */
function holdStrings(response = stringsAnswer()) {
    const one = held(response);
    stringsAnswers.push(one);
    return one.release;
}

/** Fails the next import of the code, as a chunk that a redeploy has replaced does. */
function failCode() {
    codeGates.push(Promise.reject(new TypeError('Failed to fetch dynamically imported module')));
    codeGates.at(-1).catch(() => undefined);
}

/** Runs the entry, and mounts the panel with its button, the stream open and the first fetch made. */
async function page({ options = OPTIONS } = {}) {
    await import('../src/cockpit.js');
    ({ state } = await import('../src/cockpit/state.js'));
    window.SKYVE.cockpit.mount(element(), options);
    window.SKYVE.cockpit.attachButton(button());
    window.SKYVE.cockpit.changed();
    await settle();
    requests = [];
    layouts = [];
}

/** Presses a key on an element (the one that has focus, unless given). */
function key(name, extra = {}, target = document.activeElement) {
    const event = new KeyboardEvent('keydown', { key: name, bubbles: true, cancelable: true, ...extra });
    target.dispatchEvent(event);
    return event;
}

const onLayout = (event) => layouts.push(event.detail);
/** The listeners that a test's entry put on window, which are taken off again for the next test's. */
let listeners;

beforeAll(warmPanel);

beforeEach(() => {
    vi.useFakeTimers({ toFake: ['setTimeout', 'clearTimeout'] });
    vi.resetModules();
    delete window.SKYVE;
    localStorage.clear();
    sessionStorage.clear();
    window.history.replaceState(null, '', '/');
    window.innerWidth = 1280;
    document.body.className = '';
    document.body.innerHTML = '<button id="cockpit-button" type="button">C</button><input id="page-input"><div id="mount"></div><div id="mount2"></div>';
    layouts = [];
    requests = [];
    stringsRequests = [];
    stringsAnswers = [];
    codeImports = 0;
    codeGates = [];
    listeners = [];
    const addEventListener = window.addEventListener.bind(window);
    vi.spyOn(window, 'addEventListener').mockImplementation((...args) => {
        listeners.push(args);
        addEventListener(...args);
    });
    window.addEventListener('skyve-cockpit-layout', onLayout);
    vi.doMock(CODE, async () => {
        codeImports++;
        await codeGates.shift();
        return vi.importActual(CODE);
    });
    vi.stubGlobal('fetch', vi.fn(async (url) => {
        if (url.startsWith('/cockpit/strings')) {
            stringsRequests.push(url);
            const given = stringsAnswers.shift() ?? stringsAnswer();
            if (given instanceof Error) {
                throw given;
            }
            return given.promise ?? given;
        }
        requests.push(url);
        if (url.endsWith('/counts')) {
            return answer(200, { activity: 2, messages: 0, inbox: 1 }, 'token');
        }
        return answer(200, url.includes('threads/record') ? { thread: null } : { items: [], more: false }, 'token');
    }));
    vi.spyOn(console, 'error').mockImplementation(() => {});
});

afterEach(() => {
    element()?.__vue_app__?.unmount();
    document.getElementById('mount2')?.__vue_app__?.unmount();
    for (const args of listeners) {
        window.removeEventListener(...args);
    }
    vi.doUnmock(CODE);
    vi.useRealTimers();
    vi.unstubAllGlobals();
    vi.restoreAllMocks();
});

describe('a closed panel', () => {
    it('loads nothing of the panel, whatever a page does with it', async () => {
        await page();
        window.SKYVE.cockpit.context({ module: 'admin', document: 'Contact', bizId: 'c1', persisted: true });
        window.SKYVE.cockpit.changed({ type: 'c', what: 'messages', thread: 't1' });
        window.SKYVE.cockpit.changed();
        window.SKYVE.cockpit.close();
        window.SKYVE.cockpit.mount(element(), OPTIONS);
        vi.advanceTimersByTime(2000);
        await load();
        expect(codeImports).toBe(0);
        expect(stringsRequests).toEqual([]);
        expect(element().childElementCount).toBe(0);
        expect(button().querySelector('.skyve-cockpit-badge').textContent).toBe('3');
        expect(button().getAttribute('title')).toBe('Cockpit needs your attention: 3');
    });
});

describe('before there is an element', () => {
    it('open() loads nothing, and the mount then loads the panel', async () => {
        await import('../src/cockpit.js');
        window.SKYVE.cockpit.open();
        await load();
        expect([codeImports, stringsRequests.length]).toEqual([0, 0]);
        expect(console.error).not.toHaveBeenCalled();
        window.SKYVE.cockpit.mount(element(), OPTIONS);
        await load();
        expect(tab('activity')).not.toBeNull();
    });

    it('a mount with none is not the page\'s first: it fetches nothing, and the next one waits for the stream', async () => {
        await import('../src/cockpit.js');
        window.SKYVE.cockpit.mount(null, OPTIONS);
        expect(console.error).toHaveBeenCalledWith('SKYVE.cockpit.mount: no element to mount into');
        vi.advanceTimersByTime(2000);
        await settle();
        expect(requests).toEqual([]);
        window.SKYVE.cockpit.mount(element(), OPTIONS);
        vi.advanceTimersByTime(1999);
        await settle();
        expect(requests).toEqual([]);
        vi.advanceTimersByTime(1);
        await settle();
        expect(requests).toEqual(['/cockpit/counts']);
    });
});

describe('the panel loads, once,', () => {
    /** The panel is there with its own strings, its code and its strings each asked for once. */
    async function expectLoadedOnce(selected = 'activity') {
        await load();
        expect(tab(selected).getAttribute('aria-selected')).toBe('true');
        expect(tab('messages').textContent).toBe(ENGLISH['cockpit.tab.messages']);
        expect(document.querySelectorAll('#skyve-cockpit')).toHaveLength(1);
        window.SKYVE.cockpit.close();
        await load();
        expect(panel()).toBeNull();
        button().click();
        await load();
        expect(tab(selected)).not.toBeNull();
        expect(codeImports).toBe(1);
        expect(stringsRequests).toEqual([`/${STRINGS_URL}`]);
    }

    it.each([
        ['the button', () => button().click()],
        ['the shortcut', () => key('.', { ctrlKey: true }, document.body)],
        ['open()', () => window.SKYVE.cockpit.open()]
    ])('when %s opens it', async (what, open) => {
        await page();
        open();
        await expectLoadedOnce();
    });

    it('when the last page left it open', async () => {
        localStorage.setItem('skyve.cockpit.open', 'true');
        await page();
        await expectLoadedOnce();
    });

    it('when the page opened it before the entry ran', async () => {
        window.SKYVE = { cockpit: { queue: [['open', []]] } };
        await page();
        await expectLoadedOnce();
    });

    it('when a ?t= link opens it, on the thread', async () => {
        window.history.replaceState(null, '', '/?t=t1');
        const release = holdStrings();
        await page();
        expect(window.location.search).toBe('');
        expect(state.thread).toEqual({ id: 't1' });
        expect(requests).toEqual([]);
        release();
        await load();
        expect(requests).toContain('/cockpit/threads/t1');
        await expectLoadedOnce('messages');
    });

    it('with every text it needs in the strings fetched: none are taken from the mount', async () => {
        await page({ options: { ...OPTIONS, strings: {} } });
        stringsAnswers.push(stringsAnswer({ ...ENGLISH, 'cockpit.title': 'The title' }));
        button().click();
        await load();
        expect($('#skyve-cockpit-title').textContent).toBe('The title');
        expect(tab('assistant').textContent).toBe('Assistant');
    });
});

describe('while it loads', () => {
    it('the docked column is reserved at once, and neither it nor the layout event changes when it has loaded', async () => {
        await page();
        const release = holdStrings();
        button().click();
        await settle();
        const layout = { open: true, docked: true, width: 380 };
        expect(layouts).toEqual([layout]);
        expect(document.body.classList.contains('skyve-cockpit-docked')).toBe(true);
        expect(document.documentElement.style.getPropertyValue('--skyve-cockpit-width')).toBe('380px');
        expect(panel().style.width).toBe('380px');
        expect(button().getAttribute('aria-pressed')).toBe('true');
        release();
        await load();
        expect(tab('activity')).not.toBeNull();
        expect(layouts).toEqual([layout]);
        expect(panel().style.width).toBe('380px');
        button().click();
        await settle();
        expect(layouts).toEqual([layout, { ...layout, open: false, docked: false }]);
        expect(document.body.classList.contains('skyve-cockpit-docked')).toBe(false);
    });

    it('shows its title, Close and the loading text, and Close closes it', async () => {
        await page();
        holdStrings();
        button().focus();
        button().click();
        await settle();
        expect(panel().parentNode).toBe(element());
        expect(panel().className).toBe('skyve-cockpit');
        expect(panel().hasAttribute('role')).toBe(false);
        expect(document.getElementById(panel().getAttribute('aria-labelledby')).textContent).toBe('Cockpit');
        expect(closeButton().getAttribute('aria-label')).toBe('Close the cockpit');
        expect(closeButton().getAttribute('title')).toBe('Close the cockpit');
        expect(loadingText()).toBe('Loading');
        expect(alertText()).toBeUndefined();
        closeButton().focus();
        closeButton().click();
        await settle();
        expect(panel()).toBeNull();
        expect(document.activeElement).toBe(button());
        expect(localStorage.getItem('skyve.cockpit.open')).toBe('false');
    });

    it('waits for both the code and the strings, whichever is first', async () => {
        await page();
        const code = Promise.withResolvers();
        codeGates.push(code.promise);
        button().click();
        await settle();
        expect(stringsRequests).toHaveLength(1);
        expect(codeImports).toBe(1);
        expect(loadingText()).toBe('Loading');
        code.resolve();
        await load();
        expect(tab('activity')).not.toBeNull();
    });

    it('follows the window: a panel narrowed as it loads is a sheet, and one widened is docked again', async () => {
        await page();
        holdStrings();
        button().click();
        await settle();
        window.innerWidth = 800;
        window.dispatchEvent(new Event('resize'));
        await settle();
        expect(panel().className).toBe('skyve-cockpit skyve-cockpit-sheet');
        expect(panel().getAttribute('role')).toBe('dialog');
        expect(panel().getAttribute('aria-modal')).toBe('true');
        expect(panel().style.width).toBe('');
        expect(document.activeElement).toBe(closeButton());
        window.innerWidth = 1280;
        window.dispatchEvent(new Event('resize'));
        await settle();
        expect(panel().className).toBe('skyve-cockpit');
        expect(panel().hasAttribute('role')).toBe(false);
        expect(panel().hasAttribute('aria-modal')).toBe(false);
        expect(panel().style.width).toBe('380px');
        // docked, Escape is the page's
        expect(key('Escape', {}, closeButton()).defaultPrevented).toBe(false);
        expect(state.open).toBe(true);
    });

    it('closing it leaves it closed when it has loaded, and opening it then shows it at once', async () => {
        await page();
        const release = holdStrings();
        button().click();
        await settle();
        window.SKYVE.cockpit.close();
        release();
        await load();
        expect(state.loaded).toBe(true);
        expect(panel()).toBeNull();
        expect(document.body.classList.contains('skyve-cockpit-docked')).toBe(false);
        expect(requests).toEqual([]);
        button().click();
        await settle();
        expect(tab('activity')).not.toBeNull();
        expect(requests.toSorted()).toEqual(['/cockpit/notifications?limit=20', '/cockpit/reminders']);
        expect([codeImports, stringsRequests.length]).toEqual([1, 1]);
    });

    it('closing and opening it, and opening it twice, load it once', async () => {
        await page();
        const release = holdStrings();
        button().click();
        await settle();
        button().click();
        await settle();
        expect(panel()).toBeNull();
        button().click();
        window.SKYVE.cockpit.open();
        window.SKYVE.cockpit.open();
        await settle();
        expect(loadingText()).toBe('Loading');
        release();
        await load();
        expect(tab('activity')).not.toBeNull();
        expect([codeImports, stringsRequests.length]).toEqual([1, 1]);
        // open, closed, open: one event each
        expect(layouts.map((layout) => layout.open)).toEqual([true, false, true]);
    });

    it('a second mount moves it: it loads once, into the new element', async () => {
        await page();
        const release = holdStrings();
        button().click();
        await settle();
        const second = document.getElementById('mount2');
        window.SKYVE.cockpit.mount(second, OPTIONS);
        await settle();
        expect(panel().parentNode).toBe(second);
        expect(element().childElementCount).toBe(0);
        // a second mount fetches the counts
        expect(requests).toEqual(['/cockpit/counts']);
        release();
        await load();
        expect(second.contains(tab('activity'))).toBe(true);
        expect(element().childElementCount).toBe(0);
        expect([codeImports, stringsRequests.length]).toEqual([1, 1]);
        expect(layouts).toHaveLength(1);
    });

    it('a second mount into its own element, whose content the host has replaced, puts its place back', async () => {
        await page();
        const release = holdStrings();
        button().click();
        await settle();
        element().innerHTML = '';
        window.SKYVE.cockpit.mount(element(), OPTIONS);
        await settle();
        expect(loadingText()).toBe('Loading');
        release();
        await load();
        expect(element().contains(tab('activity'))).toBe(true);
        expect(document.querySelectorAll('#skyve-cockpit')).toHaveLength(1);
    });

    it('the context set is the one it shows, and a push fetches the counts only, and what it shows once it is there', async () => {
        vi.spyOn(Math, 'random').mockReturnValue(0);
        await page();
        const release = holdStrings();
        button().click();
        await settle();
        state.tab = 'messages';
        window.SKYVE.cockpit.context({ module: 'admin', document: 'Contact', bizId: 'c1', bizKey: 'Ada', persisted: true });
        window.SKYVE.cockpit.changed({ type: 'c', what: 'messages', thread: 't1' });
        window.SKYVE.cockpit.changed();
        vi.advanceTimersByTime(0);
        await settle();
        expect(requests).toEqual(['/cockpit/counts']);
        release();
        await load();
        expect(requests.filter((url) => url.startsWith('/cockpit/threads?'))).toHaveLength(1);
        expect(requests).toContain('/cockpit/threads/record?module=admin&document=Contact&bizId=c1');
        expect($('[aria-labelledby="skyve-cockpit-this-record"]').textContent).toContain('Ada');
        expect(requests.filter((url) => url.endsWith('/counts'))).toHaveLength(1);
    });

    it('the stream opening fetches the counts, and what it shows is fetched once it is there, once', async () => {
        localStorage.setItem('skyve.cockpit.open', 'true');
        const release = holdStrings();
        await import('../src/cockpit.js');
        window.SKYVE.cockpit.mount(element(), OPTIONS);
        await settle();
        expect(requests).toEqual([]);
        window.SKYVE.cockpit.changed();
        await settle();
        expect(requests).toEqual(['/cockpit/counts']);
        release();
        await load();
        expect(requests.toSorted()).toEqual(['/cockpit/counts', '/cockpit/notifications?limit=20', '/cockpit/reminders']);
    });

    it('what the user closes and opens is fetched as it loads, not with the first fetch, though the last page left it open', async () => {
        localStorage.setItem('skyve.cockpit.open', 'true');
        await import('../src/cockpit.js');
        window.SKYVE.cockpit.mount(element(), OPTIONS);
        window.SKYVE.cockpit.close();
        window.SKYVE.cockpit.open();
        await load();
        expect(requests.toSorted()).toEqual(['/cockpit/notifications?limit=20', '/cockpit/reminders']);
    });

    it('closed as it loads, it fetches what is opened at once, though the last page left it open and the stream has not opened', async () => {
        localStorage.setItem('skyve.cockpit.open', 'true');
        await import('../src/cockpit.js');
        window.SKYVE.cockpit.mount(element(), OPTIONS);
        window.SKYVE.cockpit.close();
        await load();
        expect(requests).toEqual([]);
        window.SKYVE.cockpit.open();
        await load();
        expect(requests.toSorted()).toEqual(['/cockpit/notifications?limit=20', '/cockpit/reminders']);
    });
});

describe('once it has loaded', () => {
    it('a tab the user comes back to is fetched at once, though the stream has not opened on the restored panel', async () => {
        localStorage.setItem('skyve.cockpit.open', 'true');
        await import('../src/cockpit.js');
        window.SKYVE.cockpit.mount(element(), OPTIONS);
        await load();
        expect(requests).toEqual([]);
        tab('messages').click();
        await settle();
        tab('activity').click();
        await settle();
        expect(requests).toContain('/cockpit/notifications?limit=20');
    });

    it('and closed, a push and the stream reopening fetch nothing of it', async () => {
        vi.spyOn(Math, 'random').mockReturnValue(0);
        await page();
        button().click();
        await load();
        button().click();
        requests = [];
        window.SKYVE.cockpit.changed({ type: 'c', what: 'activity' });
        window.SKYVE.cockpit.changed();
        vi.advanceTimersByTime(0);
        await settle();
        expect(requests).toEqual(['/cockpit/counts']);
    });
});

describe('a mount with other strings', () => {
    const OTHER = { ...OPTIONS, stringsUrl: 'cockpit/strings?v=2' };
    const FRENCH = { ...ENGLISH, 'cockpit.tab.messages': 'Autres messages' };

    it('while it loads drops the load that it overtakes, whose strings are never shown', async () => {
        await page();
        const first = holdStrings();
        const second = holdStrings(stringsAnswer(FRENCH));
        button().click();
        await settle();
        window.SKYVE.cockpit.mount(element(), OTHER);
        await settle();
        first();
        await load();
        expect(loadingText()).toBe('Loading');
        second();
        await load();
        expect(tab('messages').textContent).toBe('Autres messages');
        expect(stringsRequests).toEqual([`/${STRINGS_URL}`, '/cockpit/strings?v=2']);
        expect(document.querySelectorAll('#skyve-cockpit')).toHaveLength(1);
    });

    it('while it loads is not failed by the load that it overtakes', async () => {
        await page();
        const first = Promise.withResolvers();
        stringsAnswers.push(first);
        const second = holdStrings(stringsAnswer(FRENCH));
        button().click();
        await settle();
        window.SKYVE.cockpit.mount(element(), OTHER);
        first.reject(new TypeError('Failed to fetch'));
        await load();
        expect(alertText()).toBeUndefined();
        expect(loadingText()).toBe('Loading');
        second();
        await load();
        expect(tab('messages').textContent).toBe('Autres messages');
    });

    it('and back again while it loads shows the panel once', async () => {
        await page();
        const first = holdStrings();
        const second = holdStrings(stringsAnswer(FRENCH));
        button().click();
        await settle();
        window.SKYVE.cockpit.mount(element(), OTHER);
        await settle();
        // its strings were being fetched for the first mount, but are not kept when others are asked for
        window.SKYVE.cockpit.mount(element(), OPTIONS);
        first();
        second();
        await load();
        expect(tab('messages').textContent).toBe('Messages');
        expect(document.querySelectorAll('#skyve-cockpit')).toHaveLength(1);
        expect(requests.filter((url) => url === '/cockpit/reminders')).toHaveLength(1);
    });

    it('and back again while it loads is not failed by the first load, which it did not share', async () => {
        await page();
        const first = Promise.withResolvers();
        stringsAnswers.push(first);
        holdStrings(stringsAnswer(FRENCH));
        const third = holdStrings();
        button().click();
        await settle();
        window.SKYVE.cockpit.mount(element(), OTHER);
        await settle();
        window.SKYVE.cockpit.mount(element(), OPTIONS);
        await settle();
        first.reject(new TypeError('Failed to fetch'));
        await load();
        expect(alertText()).toBeUndefined();
        expect(loadingText()).toBe('Loading');
        third();
        await load();
        expect(tab('messages').textContent).toBe('Messages');
    });

    it('and back again while it loads asks for nothing more when the loads they overtook fail, and the panel is opened again', async () => {
        await page();
        const first = Promise.withResolvers();
        const second = Promise.withResolvers();
        stringsAnswers.push(first, second);
        const third = holdStrings();
        button().click();
        await settle();
        window.SKYVE.cockpit.mount(element(), OTHER);
        await settle();
        window.SKYVE.cockpit.mount(element(), OPTIONS);
        await settle();
        first.reject(new TypeError('Failed to fetch'));
        second.reject(new TypeError('Failed to fetch'));
        await settle();
        button().click();
        button().click();
        await settle();
        expect(stringsRequests).toEqual([`/${STRINGS_URL}`, '/cockpit/strings?v=2', `/${STRINGS_URL}`]);
        third();
        await load();
        expect(tab('messages').textContent).toBe('Messages');
        expect(stringsRequests).toHaveLength(3);
    });

    it('and closed as it loads does not show the panel with the strings it had, when they arrive', async () => {
        await page();
        const first = holdStrings();
        button().click();
        await settle();
        button().click();
        window.SKYVE.cockpit.mount(element(), OTHER);
        first();
        await load();
        expect(state.loaded).toBe(false);
        stringsAnswers.push(stringsAnswer(FRENCH));
        button().click();
        await load();
        expect(tab('messages').textContent).toBe('Autres messages');
    });

    it('once it has loaded loads them, in place of the panel, when it is open', async () => {
        await page();
        button().click();
        await load();
        const second = holdStrings(stringsAnswer(FRENCH));
        window.SKYVE.cockpit.mount(element(), OTHER);
        await settle();
        expect(tab('messages')).toBeNull();
        expect(loadingText()).toBe('Loading');
        second();
        await load();
        expect(tab('messages').textContent).toBe('Autres messages');
        expect(stringsRequests).toEqual([`/${STRINGS_URL}`, '/cockpit/strings?v=2']);
        expect(layouts).toHaveLength(1);
    });

    it('while they load an inbox push fetches the counts, though the Inbox tab is the one it will show', async () => {
        vi.spyOn(Math, 'random').mockReturnValue(0);
        await page();
        button().click();
        await load();
        tab('inbox').click();
        await settle();
        holdStrings();
        window.SKYVE.cockpit.mount(element(), OTHER);
        await settle();
        requests = [];
        window.SKYVE.cockpit.changed({ type: 'c', what: 'inbox' });
        vi.advanceTimersByTime(0);
        await settle();
        expect(requests).toEqual(['/cockpit/counts']);
    });

    it('once it has loaded loads them when it is next opened, when it is closed', async () => {
        await page();
        button().click();
        await load();
        button().click();
        window.SKYVE.cockpit.mount(element(), OTHER);
        await load();
        expect(stringsRequests).toHaveLength(1);
        button().click();
        await load();
        expect(stringsRequests).toEqual([`/${STRINGS_URL}`, '/cockpit/strings?v=2']);
    });

    it('not other ones, once it has loaded, mounts it again at once, with the strings it has', async () => {
        await page();
        button().click();
        await load();
        window.SKYVE.cockpit.mount(document.getElementById('mount2'), OPTIONS);
        expect(document.getElementById('mount2').contains(tab('messages'))).toBe(true);
        expect(tab('messages').textContent).toBe('Messages');
        await load();
        expect(element().childElementCount).toBe(0);
        expect([codeImports, stringsRequests.length]).toEqual([1, 1]);
    });
});

describe('focus', () => {
    it('stays where the user opened it while it loads, then goes to the selected tab, and back on close', async () => {
        await page();
        const release = holdStrings();
        button().focus();
        button().click();
        await settle();
        expect(document.activeElement).toBe(button());
        release();
        await load();
        expect(document.activeElement).toBe(tab('activity'));
        key('.', { ctrlKey: true });
        expect(document.activeElement).toBe(button());
    });

    it('goes to the selected tab when the shortcut opened it with focus on nothing', async () => {
        await page();
        key('.', { ctrlKey: true }, document.body);
        await load();
        expect(document.activeElement).toBe(tab('activity'));
    });

    it('goes to the selected tab from the place of the panel, and when what had it has left the page', async () => {
        await page();
        let release = holdStrings();
        window.SKYVE.cockpit.open();
        await settle();
        closeButton().focus();
        release();
        await load();
        expect(document.activeElement).toBe(tab('activity'));

        // the host redraws its header while other strings load
        window.SKYVE.cockpit.close();
        window.SKYVE.cockpit.mount(element(), { ...OPTIONS, stringsUrl: 'cockpit/strings?v=2' });
        release = holdStrings();
        button().focus();
        button().click();
        await settle();
        button().remove();
        expect(document.activeElement).toBe(document.body);
        release();
        await load();
        expect(document.activeElement).toBe(tab('activity'));
    });

    it.each([
        ['the user has moved it elsewhere', () => button().click(), () => $('#page-input').focus(), '#page-input'],
        ['the host opened it', () => window.SKYVE.cockpit.open(), () => undefined, '#cockpit-button'],
        ['the user has closed it', () => button().click(), () => button().click(), '#cockpit-button'],
        ['the user has closed it and the host opened it', () => button().click(), () => {
            button().click();
            window.SKYVE.cockpit.open();
        }, '#cockpit-button']
    ])('does not move when %s', async (what, open, meanwhile, selector) => {
        await page();
        const release = holdStrings();
        button().focus();
        open();
        await settle();
        meanwhile();
        release();
        await load();
        expect(state.loaded).toBe(true);
        expect(document.activeElement).toBe($(selector));
    });

    it.each([
        ['a second mount', () => window.SKYVE.cockpit.mount(element(), OPTIONS)],
        ['the host\'s open()', () => window.SKYVE.cockpit.open()]
    ])('does not move when %s loads the panel that failed as the user opened it, and goes back there on close', async (what, again) => {
        await page();
        failCode();
        $('#page-input').focus();
        key('.', { ctrlKey: true });
        await load();
        expect(alertText()).not.toBeUndefined();
        // the user goes on typing
        again();
        await load();
        expect(tab('activity')).not.toBeNull();
        expect(document.activeElement).toBe($('#page-input'));
        tab('activity').focus();
        closeButton().click();
        expect(document.activeElement).toBe($('#page-input'));
    });

    it('does not move when other strings load, once it has gone into the panel', async () => {
        await page();
        button().focus();
        button().click();
        await load();
        expect(document.activeElement).toBe(tab('activity'));
        button().focus();
        window.SKYVE.cockpit.mount(element(), { ...OPTIONS, stringsUrl: 'cockpit/strings?v=2' });
        await load();
        expect(tab('activity')).not.toBeNull();
        expect(document.activeElement).toBe(button());
    });

    it('does not move when other strings load, after the user opened the loaded panel and went back to the button', async () => {
        await page();
        window.SKYVE.cockpit.open();
        await load();
        window.SKYVE.cockpit.close();
        button().focus();
        button().click();
        await settle();
        expect(document.activeElement).toBe(tab('activity'));
        button().focus();
        window.SKYVE.cockpit.mount(element(), { ...OPTIONS, stringsUrl: 'cockpit/strings?v=2' });
        await load();
        expect(tab('activity')).not.toBeNull();
        expect(document.activeElement).toBe(button());
    });

    it('is no longer owed to the panel once the user has closed it as it loads', async () => {
        await page();
        const release = holdStrings();
        key('.', { ctrlKey: true }, document.body);
        await settle();
        expect(state.focusOwed).toBe(true);
        key('.', { ctrlKey: true }, document.body);
        expect(state.focusOwed).toBe(false);
        release();
        await load();
        expect(state.loaded).toBe(true);
        expect(document.activeElement).toBe(document.body);
    });

    it('stays on Close when a second mount moves the docked place', async () => {
        await page();
        holdStrings();
        button().click();
        await settle();
        closeButton().focus();
        window.SKYVE.cockpit.mount(document.getElementById('mount2'), OPTIONS);
        await settle();
        expect(document.getElementById('mount2').contains(panel())).toBe(true);
        expect(document.activeElement).toBe(closeButton());
    });

    it('does not move when the host opened it with focus on nothing', async () => {
        await page();
        window.SKYVE.cockpit.open();
        await load();
        expect(tab('activity')).not.toBeNull();
        expect(document.activeElement).toBe(document.body);
    });

    it('does not move when a mount puts the loaded panel in its element again', async () => {
        await page();
        button().focus();
        button().click();
        await load();
        button().focus();
        window.SKYVE.cockpit.mount(element(), OPTIONS);
        await load();
        expect(document.activeElement).toBe(button());
    });
});

describe('a sheet', () => {
    beforeEach(() => {
        window.innerWidth = 800;
    });

    /** The sheet is a modal dialog that holds Tab, and Escape closes it, putting focus back on the button. */
    async function expectModal() {
        expect(panel().className).toBe('skyve-cockpit skyve-cockpit-sheet');
        expect(panel().getAttribute('role')).toBe('dialog');
        expect(panel().getAttribute('aria-modal')).toBe('true');
        expect(document.activeElement).toBe(closeButton());
        for (const shiftKey of [false, true]) {
            expect(key('Tab', { shiftKey }).defaultPrevented).toBe(true);
            expect(document.activeElement).toBe(closeButton());
        }
        expect(key('Escape').defaultPrevented).toBe(true);
        await settle();
        expect(panel()).toBeNull();
        expect(state.open).toBe(false);
        expect(document.activeElement).toBe(button());
    }

    it('is modal while only the loading text is there', async () => {
        await page();
        holdStrings();
        button().focus();
        button().click();
        await settle();
        expect(loadingText()).toBe('Loading');
        await expectModal();
    });

    it('is modal while only the alert is there', async () => {
        await page();
        stringsAnswers.push(answer(404, { error: 'No.' }));
        button().focus();
        button().click();
        await load();
        expect(alertText()).toBe('The cockpit could not be loaded. Try again, or reload the page.');
        await expectModal();
    });

    it('opened by the host takes focus at once, and focus goes to the selected tab when it has loaded', async () => {
        await page();
        const release = holdStrings();
        $('#page-input').focus();
        window.SKYVE.cockpit.open();
        await settle();
        expect(document.activeElement).toBe(closeButton());
        expect(layouts).toEqual([{ open: true, docked: false, width: 380 }]);
        release();
        await load();
        expect(panel().className).toBe('skyve-cockpit skyve-cockpit-sheet');
        expect(document.activeElement).toBe(tab('activity'));
        expect(layouts).toHaveLength(1);
        expect(document.body.classList.contains('skyve-cockpit-docked')).toBe(false);
    });
});

describe('when it cannot be loaded', () => {
    const FAILED = 'The cockpit could not be loaded. Try again, or reload the page.';

    it.each([
        ['the code', failCode],
        ['the strings (no network)', () => stringsAnswers.push(new TypeError('Failed to fetch'))],
        ['the strings (refused)', () => stringsAnswers.push(answer(403, { error: 'No.' }))],
        ['the strings (a sign-in page)', () => stringsAnswers.push(answer(200, '<html>'))]
    ])('for %s, it says so, can be closed, and opening it again tries again', async (what, fail) => {
        await page();
        fail();
        button().focus();
        button().click();
        await load();
        expect(alertText()).toBe(FAILED);
        expect(loadingText()).toBeUndefined();
        expect(console.error).toHaveBeenCalledWith('SKYVE.cockpit: the panel could not be loaded', expect.any(Error));
        // the column stays reserved and focus where it was
        expect(document.body.classList.contains('skyve-cockpit-docked')).toBe(true);
        expect(document.activeElement).toBe(button());
        expect(layouts).toHaveLength(1);

        closeButton().click();
        await settle();
        expect(panel()).toBeNull();
        expect(document.body.classList.contains('skyve-cockpit-docked')).toBe(false);
        const release = holdStringsIfAsked();
        button().click();
        await settle();
        expect(alertText()).toBeUndefined();
        release();
        await load();
        expect(tab('activity')).not.toBeNull();
        expect(alertText()).toBeUndefined();
        expect(document.activeElement).toBe(tab('activity'));
    });

    /** Holds back the strings when they will be asked for again, which is when it was they that failed. */
    function holdStringsIfAsked() {
        return (codeImports && stringsRequests.length) ? holdStrings() : () => undefined;
    }

    it('fetches only what failed again: not the strings when the code failed', async () => {
        await page();
        failCode();
        button().click();
        await load();
        button().click();
        button().click();
        await load();
        expect(tab('activity')).not.toBeNull();
        expect(stringsRequests).toHaveLength(1);
        expect(codeImports).toBe(2);
    });

    it('fetches the strings again when they failed after the code had', async () => {
        await page();
        failCode();
        const strings = Promise.withResolvers();
        stringsAnswers.push(strings);
        button().click();
        await load();
        expect(alertText()).toBe(FAILED);
        strings.reject(new TypeError('Failed to fetch'));
        await settle();
        button().click();
        button().click();
        await load();
        expect(tab('activity')).not.toBeNull();
        expect(stringsRequests).toHaveLength(2);
    });

    it('says so in the page\'s own text, with no strings but the mount\'s', async () => {
        await page();
        stringsAnswers.push(answer(404, { error: 'No.' }));
        button().click();
        await load();
        expect(state.strings).toEqual(INLINE);
        expect(alertText()).toBe(FAILED);
        expect($('#skyve-cockpit-title').textContent).toBe('Cockpit');
        expect(closeButton().getAttribute('aria-label')).toBe('Close the cockpit');
    });

    it('leaves the badge, the button and the pushes working', async () => {
        vi.spyOn(Math, 'random').mockReturnValue(0);
        await page();
        failCode();
        button().click();
        await load();
        fetch.mockImplementation(async () => answer(200, { activity: 40, messages: 2, inbox: 0 }, 'token'));
        window.SKYVE.cockpit.changed({ type: 'c', what: 'activity' });
        vi.advanceTimersByTime(0);
        await settle();
        expect(button().querySelector('.skyve-cockpit-badge').textContent).toBe('42');
        expect(alertText()).toBe(FAILED);
        button().click();
        await settle();
        expect(panel()).toBeNull();
        expect(button().getAttribute('aria-pressed')).toBe('false');
    });

    it('does not try again by itself, on a push, a resize or a context', async () => {
        await page();
        failCode();
        button().click();
        await load();
        const alert = panel().querySelector('[role="alert"]');
        window.SKYVE.cockpit.changed({ type: 'c', what: 'activity' });
        window.SKYVE.cockpit.context(null);
        window.innerWidth = 700;
        window.dispatchEvent(new Event('resize'));
        await load();
        window.innerWidth = 1280;
        window.dispatchEvent(new Event('resize'));
        await load();
        expect(codeImports).toBe(1);
        expect(alertText()).toBe(FAILED);
        // the same alert, which a screen reader does not say again
        expect(panel().style.width).toBe('380px');
        expect(panel().querySelector('[role="alert"]')).toBe(alert);
    });

    it.each([
        ['open() while it is open', () => window.SKYVE.cockpit.open()],
        ['close() and open() at once', () => {
            window.SKYVE.cockpit.close();
            window.SKYVE.cockpit.open();
        }],
        ['a second mount', () => window.SKYVE.cockpit.mount(element(), OPTIONS)]
    ])('tries again on %s', async (what, again) => {
        await page();
        failCode();
        window.SKYVE.cockpit.open();
        await load();
        expect(alertText()).toBe(FAILED);
        again();
        await load();
        expect(tab('activity')).not.toBeNull();
        expect(codeImports).toBe(2);
    });

    it('says so when the panel closed as it loaded is opened and fails again, and nothing while it is closed', async () => {
        await page();
        const first = Promise.withResolvers();
        stringsAnswers.push(first);
        button().click();
        await settle();
        button().click();
        first.reject(new TypeError('Failed to fetch'));
        await load();
        expect(panel()).toBeNull();
        stringsAnswers.push(new TypeError('Failed to fetch'));
        button().click();
        await load();
        expect(alertText()).toBe(FAILED);
    });

    it('moves with a second mount, and keeps focus on Close from the loading text to the alert', async () => {
        await page();
        const first = Promise.withResolvers();
        stringsAnswers.push(first);
        button().click();
        await settle();
        closeButton().focus();
        first.reject(new TypeError('Failed to fetch'));
        await load();
        expect(alertText()).toBe(FAILED);
        expect(document.activeElement).toBe(closeButton());
    });

    it('says so when the mount gave no stringsUrl, asks for nothing, and logs why', async () => {
        await page({ options: { ...OPTIONS, stringsUrl: undefined } });
        button().click();
        await load();
        expect(alertText()).toBe(FAILED);
        expect(stringsRequests).toEqual([]);
        expect(requests).toEqual([]);
        expect(console.error.mock.calls.at(-1)[1].message).toBe('SKYVE.cockpit.mount: no stringsUrl');
    });

    it('logs it once for a load that several opens share', async () => {
        await page();
        failCode();
        button().click();
        window.SKYVE.cockpit.open();
        window.SKYVE.cockpit.open();
        await load();
        expect(alertText()).toBe(FAILED);
        expect(console.error).toHaveBeenCalledTimes(1);
    });

    it('says so when the panel itself cannot start', async () => {
        vi.doMock(CODE, () => ({
            showPanel() {
                throw new Error('broken');
            }
        }));
        await page();
        button().click();
        await load();
        expect(alertText()).toBe(FAILED);
        expect(state.loaded).toBe(false);
    });
});
