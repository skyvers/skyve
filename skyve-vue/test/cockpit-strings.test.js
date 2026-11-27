// @vitest-environment jsdom
// The cockpit's i18n lookup, t() in src/cockpit/state.js: the text for a key from the strings the host passed to
// mount(), with {0}, {1}... replaced by the arguments. SmartClient's pages patch String.prototype.replaceAll to split
// and join, which would take the replacing function literally, so t() must not rest on it.
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';

let state;
let t;

beforeEach(async () => {
    vi.resetModules();
    ({ state, t } = await import('../src/cockpit/state.js'));
    state.strings = {
        'cockpit.button.unread': 'Cockpit needs your attention: {0}',
        two: '{1} before {0}, then {0} again',
        dollars: 'Pay {0}',
        many: '{1}{10}{0}',
        plain: 'No places {0} here'
    };
});

const replaceAll = String.prototype.replaceAll;

afterEach(() => {
    String.prototype.replaceAll = replaceAll;
});

describe('t()', () => {
    it('puts the arguments in their places, each as often as it appears', () => {
        expect(t('cockpit.button.unread', 3)).toBe('Cockpit needs your attention: 3');
        expect(t('two', 'a', 'b')).toBe('b before a, then a again');
    });

    it('takes {10} as the eleventh argument, not as {1} and a 0', () => {
        expect(t('many', 'x', 'y')).toBe('y{10}x');
        expect(t('many', 'v0', 'v1', '2', '3', '4', '5', '6', '7', '8', '9', 'v10')).toBe('v1v10v0');
    });

    it('does not fill in a place that an argument brings with it', () => {
        expect(t('two', '{1}', 'b')).toBe('b before {1}, then {1} again');
    });

    it('leaves a place with no argument as it is', () => {
        expect(t('two', 'a')).toBe('{1} before a, then a again');
    });

    it('leaves the text alone when there are no arguments, places and all', () => {
        expect(t('plain')).toBe('No places {0} here');
    });

    it('shows a key with no text as the key itself, with or without arguments', () => {
        expect(t('cockpit.missing')).toBe('cockpit.missing');
        expect(t('cockpit.missing', 1)).toBe('cockpit.missing');
    });

    it('takes an argument as it is, "$1" and "$&" included', () => {
        expect(t('dollars', '$1 and $&')).toBe('Pay $1 and $&');
    });

    it('works on a page where SmartClient has replaced String.prototype.replaceAll with split and join', () => {
        String.prototype.replaceAll = function (find, replacement) {
            return this.split(find).join(replacement);
        };
        expect(t('two', 'a', 'b')).toBe('b before a, then a again');
        expect(t('cockpit.button.unread', 12)).toBe('Cockpit needs your attention: 12');
    });
});
