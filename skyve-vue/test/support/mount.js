// What a host gives the cockpit's mount() in the tests, and what the server answers for the strings the mount points
// at. Not a test file itself (Vitest collects *.test.js only).
import { vi } from 'vitest';
import { ENGLISH } from '../../src/cockpit/strings.js';
import { answer } from './server.js';

/** The texts a page gives the panel itself: those needed before the panel has loaded, or without it. */
export const INLINE = Object.freeze({
    ...Object.fromEntries(['cockpit.title', 'cockpit.close', 'cockpit.button', 'cockpit.button.unread', 'cockpit.loading',
        'cockpit.error.network', 'cockpit.error.server', 'cockpit.error.unexpected'].map((key) => [key, ENGLISH[key]])),
    'cockpit.error.load': 'The cockpit could not be loaded. Try again, or reload the page.'
});

/** Where the panel's strings are, relative to the context root. */
export const STRINGS_URL = 'cockpit/strings?v=1';

/** The mount options, as a PrimeFaces page has them. */
export const OPTIONS = Object.freeze({ strings: INLINE, stringsUrl: STRINGS_URL, user: { id: 'u1', name: 'U' }, renderer: 'pf' });

/** The server's answer for the strings (which carries no CSRF token), the whole map or the one given. */
export function stringsAnswer(strings = { ...ENGLISH, ...INLINE }) {
    return answer(200, { strings });
}

/**
 * Loads the panel's code before a file's tests (beforeAll), whose first load transforms it, which takes a while on a cold
 * or busy machine: in a hook, it takes none of a test's time.
 */
export async function warmPanel() {
    await import('../../src/cockpit/cockpitPanel.js');
}

/** Waits for the code of a panel that has been opened, however long that takes, so that a test's own waits start then. */
export async function panelCode() {
    await vi.dynamicImportSettled();
}
