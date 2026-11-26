// @vitest-environment jsdom
// The cockpit's date and time formatting (src/cockpit/format.js): times in the page's language (the lang attribute
// on html, which Skyve's templates write as a BCP 47 tag) or the browser's when there is none or Intl rejects it;
// "now", "5 minutes ago", "yesterday" and then the date; the datetime-local values of the reminder forms, across
// daylight saving changes; and the next whole hour that a new reminder starts at. Expectations are written out.
import { afterEach, beforeAll, beforeEach, describe, expect, it, vi } from 'vitest';

let format;

/** Each suite's time zone: Node takes a change to process.env.TZ at once. */
function inZone(zone) {
    beforeAll(() => {
        process.env.TZ = zone;
    });
}

/** The module, fresh, with the page's lang set (or none): it makes its formatters once, on first use. */
async function withLang(lang) {
    if (lang === null) {
        document.documentElement.removeAttribute('lang');
    }
    else {
        document.documentElement.lang = lang;
    }
    vi.resetModules();
    format = await import('../src/cockpit/format.js');
}

const SECOND = 1000;
const MINUTE = 60 * SECOND;
const HOUR = 60 * MINUTE;
const DAY = 24 * HOUR;
/** Thu 26 Nov 2026 15:37:00 in Adelaide (ACDT, +10:30). */
const NOW = Date.parse('2026-11-26T05:07:00Z');
/** A time that long before NOW, as the server writes it. */
const before = (ms) => new Date(NOW - ms).toISOString();

afterEach(() => {
    vi.useRealTimers();
});

describe('ago: a past time relative to now, in the page\'s language (en-AU)', () => {
    inZone('Australia/Adelaide');
    beforeEach(async () => {
        await withLang('en-AU');
        vi.useFakeTimers();
        vi.setSystemTime(NOW);
    });

    it.each([
        ['just now', 0, 'now'],
        ['59 seconds', 59 * SECOND, 'now'],
        ['60 seconds', 60 * SECOND, '1 minute ago'],
        ['59 minutes 59 seconds', HOUR - SECOND, '59 minutes ago'],
        ['an hour', HOUR, '1 hour ago'],
        ['23 hours 59 minutes', DAY - MINUTE, '23 hours ago'],
        ['a day', DAY, 'yesterday'],
        ['two days', 2 * DAY, '2 days ago'],
        ['6 days 23 hours', (7 * DAY) - HOUR, '6 days ago'],
        ['7 days', 7 * DAY, '19 Nov 2026']
    ])('%s ago is "%s"', (label, ms, text) => {
        expect(format.ago(before(ms), Date.now())).toBe(text);
    });

    it('follows the now it is given (the panel\'s ticking clock), not the time it is called', () => {
        const created = before(30 * SECOND);
        expect(format.ago(created, Date.now())).toBe('now');
        vi.advanceTimersByTime(MINUTE);
        expect(format.ago(created, NOW)).toBe('now');
        expect(format.ago(created, Date.now())).toBe('1 minute ago');
    });

    it('writes a date and time as the language does', () => {
        expect(format.dateTime('2026-11-26T05:07:00Z')).toBe('26 Nov 2026, 3:37 pm');
    });
});

describe('the page\'s language', () => {
    inZone('Australia/Adelaide');

    it('is used when it is a tag Intl knows: de-DE', async () => {
        await withLang('de-DE');
        expect(format.ago(before(42 * MINUTE), NOW)).toBe('vor 42 Minuten');
        expect(format.dateTime('2026-11-26T05:07:00Z')).toBe('26.11.2026, 15:37');
    });

    it('is used with a script part: sr-Latn-RS', async () => {
        await withLang('sr-Latn-RS');
        expect(format.ago(before(42 * MINUTE), NOW)).toBe('pre 42 minuta');
    });

    it.each([
        ['missing', null],
        ['empty', ''],
        ['not a language tag', 'x-!!']
    ])('falls back to the browser\'s own when %s', async (label, lang) => {
        await withLang(lang);
        // the browser's own: what Intl gives with no locale
        const own = new Intl.DateTimeFormat(undefined, { dateStyle: 'medium', timeStyle: 'short' });
        expect(format.dateTime('2026-11-26T05:07:00Z')).toBe(own.format(new Date('2026-11-26T05:07:00Z')));
    });
});

describe('the datetime-local values of the reminder forms, in Adelaide', () => {
    inZone('Australia/Adelaide');
    beforeEach(async () => {
        await withLang('en-AU');
    });

    it.each([
        ['summer (ACDT, +10:30)', '2026-11-26T05:07:00.000Z', '2026-11-26T15:37'],
        ['the evening before daylight saving ends', '2027-04-03T12:00:00.000Z', '2027-04-03T22:30'],
        ['the morning after it ends (ACST, +9:30)', '2027-04-03T23:30:00.000Z', '2027-04-04T09:00'],
        ['the morning after it starts again', '2027-10-02T22:30:00.000Z', '2027-10-03T09:00']
    ])('%s: %s is %s, both ways', (label, iso, local) => {
        expect(format.toLocalInput(iso)).toBe(local);
        expect(format.fromLocalInput(local)).toBe(iso);
    });

    it.each([
        ['nothing', ''],
        ['not a date', 'tomorrow'],
        ['undefined', undefined]
    ])('reads %s as no time (null)', (label, value) => {
        expect(format.fromLocalInput(value)).toBeNull();
    });

    it('starts a new reminder at the next whole hour: 15:37:42 gives 16:00', () => {
        vi.useFakeTimers();
        vi.setSystemTime(Date.parse('2026-11-26T05:07:42Z'));
        expect(format.nextHour()).toBe('2026-11-26T05:30:00.000Z');
    });

    it('starts it at the next whole hour the evening before daylight saving starts: 23:30 ACST gives 00:00 ACST', () => {
        vi.useFakeTimers();
        vi.setSystemTime(Date.parse('2027-10-02T14:00:00Z'));
        expect(format.nextHour()).toBe('2027-10-02T14:30:00.000Z');
    });

    it('starts it at 03:00 ACDT from 01:30 ACST the night daylight saving starts, as 02:00 does not exist', () => {
        vi.useFakeTimers();
        vi.setSystemTime(Date.parse('2027-10-02T16:00:00Z'));
        expect(format.nextHour()).toBe('2027-10-02T16:30:00.000Z');
        expect(format.toLocalInput(format.nextHour())).toBe('2027-10-03T03:00');
    });

    it('reads a time that does not exist (02:30 as daylight saving starts) as if the clocks had not moved: 03:30 ACDT', () => {
        expect(format.fromLocalInput('2027-10-03T02:30')).toBe('2027-10-02T17:00:00.000Z');
        expect(format.toLocalInput('2027-10-02T17:00:00.000Z')).toBe('2027-10-03T03:30');
    });

    it('reads a time that exists twice (02:30 as daylight saving ends) as the first, and writes both the same', () => {
        // 02:30 ACDT (+10:30), then an hour later 02:30 ACST (+9:30)
        expect(format.fromLocalInput('2027-04-04T02:30')).toBe('2027-04-03T16:00:00.000Z');
        expect(format.toLocalInput('2027-04-03T16:00:00.000Z')).toBe('2027-04-04T02:30');
        expect(format.toLocalInput('2027-04-03T17:00:00.000Z')).toBe('2027-04-04T02:30');
    });
});

describe('the datetime-local values in London', () => {
    inZone('Europe/London');
    beforeEach(async () => {
        await withLang('en-GB');
    });

    it.each([
        ['winter (GMT)', '2027-03-27T10:15:00.000Z', '2027-03-27T10:15'],
        ['the morning after BST starts', '2027-03-28T08:00:00.000Z', '2027-03-28T09:00'],
        ['the morning after it ends', '2027-10-31T09:00:00.000Z', '2027-10-31T09:00']
    ])('%s: %s is %s, both ways', (label, iso, local) => {
        expect(format.toLocalInput(iso)).toBe(local);
        expect(format.fromLocalInput(local)).toBe(iso);
    });
});
