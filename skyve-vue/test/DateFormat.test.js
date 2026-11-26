// DateFormat.js shows the server's dates and times as the Java converters do. The expectations are written out by hand
// (or, for the sweeps across a daylight saving change, come from Intl), not from the formatter's own arithmetic. One
// pins a choice of the formatter's instead: a date before standard time zones moves by whole minutes (as Luxon did),
// where Java would show the seconds of the local mean time offset too (see 'before standard time zones').
import { readFileSync } from 'node:fs';
import { afterEach, beforeAll, describe, expect, it, vi } from 'vitest';
import { formatServerDate } from '../src/support/DateFormat';
import { applyConverters } from '../src/support/Converters';

/** Each test zone is set for its suite: Node takes a change to process.env.TZ at once. */
function inZone(zone) {
    beforeAll(() => {
        process.env.TZ = zone;
    });
}

/** The value as the column's converter shows it in a grid cell (Converters.js picks the converter's pattern). */
function converted(converter, value) {
    const row = { value };
    applyConverters(row, new Map([['value', { converter }]]));
    return row.value;
}

afterEach(() => {
    vi.useRealTimers();
});

describe('every date and time converter (Brisbane: UTC+10, no daylight saving)', () => {
    inZone('Australia/Brisbane');

    const DATE = '2024-05-20';
    const DATE_TIME = '2024-05-20T14:47:00.000+10:00';
    const TIMESTAMP = '2024-05-20T16:07:25.000+10:00';
    // the same instant written in UTC, so the table does not rest on the offset matching the zone
    const TIMESTAMP_UTC = '2024-05-20T06:07:25.000Z';
    const TIME = '23:59:12';
    // converter: [value from the server, as the Java converter shows it]
    const EXPECTED = {
        DD_MM_YYYY: [DATE, '20/05/2024'],
        DD_MMM_YYYY: [DATE, '20-May-2024'],
        MM_DD_YYYY: [DATE, '05/20/2024'],
        MMM_DD_YYYY: [DATE, 'May-20-2024'],
        YYYY_MM_DD: [DATE, '2024/05/20'],
        DD_MM_YYYY_HH_MI: [DATE_TIME, '20/05/2024 02:47 PM'],
        DD_MM_YYYY_HH24_MI: [DATE_TIME, '20/05/2024 14:47'],
        DD_MM_YYYY_DateTime: [DATE_TIME, '20/05/2024'],
        DD_MMM_YYYY_HH_MI: [DATE_TIME, '20-May-2024 02:47 PM'],
        DD_MMM_YYYY_HH24_MI: [DATE_TIME, '20-May-2024 14:47'],
        DD_MMM_YYYY_DateTime: [DATE_TIME, '20-May-2024'],
        MM_DD_YYYY_HH_MI: [DATE_TIME, '05/20/2024 02:47 PM'],
        MM_DD_YYYY_HH24_MI: [DATE_TIME, '05/20/2024 14:47'],
        MM_DD_YYYY_DateTime: [DATE_TIME, '05/20/2024'],
        MMM_DD_YYYY_HH_MI: ['2024-05-19T23:17:00.000-05:30', 'May-20-2024 02:47 PM'],
        MMM_DD_YYYY_HH24_MI: [DATE_TIME, 'May-20-2024 14:47'],
        MMM_DD_YYYY_DateTime: [DATE_TIME, 'May-20-2024'],
        YYYY_MM_DD_HH_MI: [DATE_TIME, '2024/05/20 02:47 PM'],
        YYYY_MM_DD_HH24_MI: [DATE_TIME, '2024/05/20 14:47'],
        YYYY_MM_DD_DateTime: [DATE_TIME, '2024/05/20'],
        DD_MM_YYYY_HH_MI_SS: [TIMESTAMP, '20/05/2024 04:07:25 PM'],
        DD_MM_YYYY_HH24_MI_SS: [TIMESTAMP_UTC, '20/05/2024 16:07:25'],
        DD_MM_YYYY_Timestamp: [TIMESTAMP, '20/05/2024'],
        DD_MMM_YYYY_HH_MI_SS: [TIMESTAMP, '20-May-2024 04:07:25 PM'],
        DD_MMM_YYYY_HH24_MI_SS: [TIMESTAMP, '20-May-2024 16:07:25'],
        DD_MMM_YYYY_Timestamp: [TIMESTAMP, '20-May-2024'],
        MM_DD_YYYY_HH_MI_SS: [TIMESTAMP, '05/20/2024 04:07:25 PM'],
        MM_DD_YYYY_HH24_MI_SS: [TIMESTAMP, '05/20/2024 16:07:25'],
        MM_DD_YYYY_Timestamp: [TIMESTAMP, '05/20/2024'],
        MMM_DD_YYYY_HH_MI_SS: [TIMESTAMP, 'May-20-2024 04:07:25 PM'],
        MMM_DD_YYYY_HH24_MI_SS: [TIMESTAMP, 'May-20-2024 16:07:25'],
        MMM_DD_YYYY_Timestamp: [TIMESTAMP, 'May-20-2024'],
        YYYY_MM_DD_HH_MI_SS: [TIMESTAMP, '2024/05/20 04:07:25 PM'],
        YYYY_MM_DD_HH24_MI_SS: [TIMESTAMP, '2024/05/20 16:07:25'],
        YYYY_MM_DD_Timestamp: [TIMESTAMP, '2024/05/20'],
        HH_MI: [TIME, '11:59 PM'],
        HH24_MI: [TIME, '23:59'],
        HH_MI_SS: [TIME, '11:59:12 PM'],
        HH24_MI_SS: [TIME, '23:59:12'],
    };

    it('has an expectation here for every date and time converter in Converters.js', () => {
        const source = readFileSync(new URL('../src/support/Converters.js', import.meta.url), 'utf8');
        const names = [...source.matchAll(/^\s+(\w+): _createDateFormatter\(/gm)].map((m) => m[1]);
        expect(names.sort()).toEqual(Object.keys(EXPECTED).sort());
    });

    it.each(Object.entries(EXPECTED))('%s shows %j as the Java converter does', (converter, [value, shown]) => {
        expect(converted(converter, value)).toBe(shown);
    });
});

describe("the server's values (Brisbane)", () => {
    inZone('Australia/Brisbane');
    const PATTERN = 'dd/MM/yyyy HH:mm:ss';

    it('shows a date (yyyy-MM-dd) as that day, at midnight', () => {
        expect(formatServerDate('2024-05-20', PATTERN)).toBe('20/05/2024 00:00:00');
    });

    it('shows a time (HH:mm:ss) on its own as that time today', () => {
        vi.useFakeTimers();
        vi.setSystemTime(new Date('2024-05-20T02:00:00Z')); // 20 May, 12:00 in Brisbane
        expect(formatServerDate('16:07:25', PATTERN)).toBe('20/05/2024 16:07:25');
        expect(formatServerDate('16:07', PATTERN)).toBe('20/05/2024 16:07:00');
    });

    it('moves a date time or timestamp with an offset into the browser\'s zone, whichever form the offset takes', () => {
        for (const value of ['2024-05-20T06:07:25.000Z', '2024-05-20T06:07:25.000+00:00', '2024-05-20T16:07:25+10',
                                '2024-05-20T16:07:25+1000', '2024-05-20T16:07:25.000+10:00', '2024-05-20T00:37:25.000-05:30']) {
            expect(formatServerDate(value, PATTERN), value).toBe('20/05/2024 16:07:25');
        }
    });

    it('shows a date time with no offset as given', () => {
        expect(formatServerDate('2024-05-20T16:07:25', PATTERN)).toBe('20/05/2024 16:07:25');
        expect(formatServerDate('2024-05-20T16:07', PATTERN)).toBe('20/05/2024 16:07:00');
    });

    it('ignores a fraction of a second, of up to 9 digits, after a full stop or comma', () => {
        expect(formatServerDate('2024-05-20T16:07:25.999', PATTERN)).toBe('20/05/2024 16:07:25');
        expect(formatServerDate('2024-05-20T16:07:25,123456789+10:00', PATTERN)).toBe('20/05/2024 16:07:25');
    });

    it('drops a fraction of a second rather than rounding it, so .999999999 does not reach the next second', () => {
        expect(formatServerDate('2024-05-20T16:07:25.999999999+10:00', PATTERN)).toBe('20/05/2024 16:07:25');
        expect(formatServerDate('2024-05-20T23:59:59.9999', PATTERN)).toBe('20/05/2024 23:59:59');
    });

    it('moves a date before standard time zones by whole minutes only (a choice kept from Luxon, not Java parity)', () => {
        // Brisbane's local mean time is +10:12:08: the browser's offset in whole minutes is +10:12, so the minutes move
        // and the seconds stay; Java (and Intl) would show 22:12:08
        expect(formatServerDate('1850-06-01T12:00:00.000+00:00', PATTERN)).toBe('01/06/1850 22:12:00');
    });

    it('writes the year with four digits', () => {
        expect(formatServerDate('0099-03-04', 'yyyy/MM/dd')).toBe('0099/03/04');
    });

    it.each([
        ['an impossible date', '2024-02-30'], ['29 February out of a leap year', '2023-02-29'], ['month 13', '2024-13-01'],
        ['month 0', '2024-00-10'], ['day 0', '2024-01-00'], ['hour 25', '2024-01-01T25:00:00'], ['minute 60', '2024-01-01T23:60:00'],
        ['second 60', '2024-01-01T12:00:60'], ['24:00 not on the hour', '2024-01-01T24:00:01'],
        ['a fraction with no seconds', '2024-01-01T12:00.5'], ['ten fraction digits', '2024-01-01T12:00:00.1234567890'],
        ['a one-digit offset', '2024-01-01T12:00:00+1'], ['an offset with one minute digit', '2024-01-01T12:00:00+10:0'],
        ['nothing after the T', '2024-01-01T'], ['single-digit month and day', '2024-1-1'], ['a space for the T', '2024-01-01 12:00:00'],
        ['a single-digit hour', '1:00:00'], ['an empty value', ''], ['text', 'not a date'],
    ])('says Invalid DateTime for %s', (_why, value) => {
        expect(formatServerDate(value, PATTERN)).toBe('Invalid DateTime');
    });
});

describe('24:00 and the 12-hour clock (Brisbane)', () => {
    inZone('Australia/Brisbane');

    it('shows 24:00 as the start of the next day, across a month and a year', () => {
        expect(formatServerDate('2024-01-31T24:00:00', 'dd/MM/yyyy HH:mm')).toBe('01/02/2024 00:00');
        expect(formatServerDate('2024-12-31T24:00', 'dd/MM/yyyy HH:mm')).toBe('01/01/2025 00:00');
    });

    it.each([
        ['00:00:00', '12:00 AM'], ['00:30:00', '12:30 AM'], ['01:05:00', '01:05 AM'], ['11:59:59', '11:59 AM'],
        ['12:00:00', '12:00 PM'], ['12:30:00', '12:30 PM'], ['13:00:00', '01:00 PM'], ['23:59:00', '11:59 PM'],
    ])('shows %s as %s', (value, shown) => {
        expect(formatServerDate(value, 'hh:mm a')).toBe(shown);
    });
});

/**
 * The fields Intl shows for an instant in a zone, as dd/MM/yyyy HH:mm:ss.
 */
function intlFields(instant, zone) {
    const parts = new Intl.DateTimeFormat('en-GB', { timeZone: zone, hourCycle: 'h23', year: 'numeric', month: '2-digit',
                                                    day: '2-digit', hour: '2-digit', minute: '2-digit', second: '2-digit' })
                    .formatToParts(instant);
    const part = (type) => parts.find((p) => p.type === type).value;
    return `${part('day')}/${part('month')}/${part('year')} ${part('hour')}:${part('minute')}:${part('second')}`;
}

/**
 * Each instant every 15 minutes from each start, for the hours given, written with +00:00, shows in the zone as Intl
 * shows it.
 */
function agreesWithIntl(zone, starts, hours) {
    for (const start of starts) {
        for (let t = Date.parse(start); t < Date.parse(start) + hours * 3600000; t += 15 * 60000) {
            const value = new Date(t).toISOString().replace('Z', '+00:00');
            expect(formatServerDate(value, 'dd/MM/yyyy HH:mm:ss'), value).toBe(intlFields(new Date(t), zone));
        }
    }
}

describe('Sydney daylight saving: the gap on 6 October 2024 (02:00 to 03:00) and the overlap on 7 April 2024', () => {
    inZone('Australia/Sydney');
    const PATTERN = 'dd/MM/yyyy HH:mm:ss';

    it('shows a time in the gap as given, as the Java converters do, not an hour later', () => {
        vi.useFakeTimers();
        vi.setSystemTime(new Date('2024-10-06T02:00:00Z')); // 6 October, 13:00 in Sydney
        expect(formatServerDate('02:00:00', 'HH:mm:ss')).toBe('02:00:00');
        expect(formatServerDate('02:30:00', 'hh:mm a')).toBe('02:30 AM');
        expect(formatServerDate('02:59:59', 'HH:mm:ss')).toBe('02:59:59');
        expect(formatServerDate('03:00:00', 'HH:mm:ss')).toBe('03:00:00');
        expect(formatServerDate('2024-10-06T02:30:00', PATTERN)).toBe('06/10/2024 02:30:00');
    });

    it('shows the instants either side of the gap in standard and then daylight time', () => {
        expect(formatServerDate('2024-10-05T15:59:59.000Z', PATTERN)).toBe('06/10/2024 01:59:59');
        expect(formatServerDate('2024-10-05T16:00:00.000Z', PATTERN)).toBe('06/10/2024 03:00:00');
    });

    it('shows both instants of the repeated hour as 02:30, and a 02:30 with no offset as given', () => {
        expect(formatServerDate('2024-04-06T15:30:00.000Z', PATTERN)).toBe('07/04/2024 02:30:00'); // +11:00
        expect(formatServerDate('2024-04-06T16:30:00.000Z', PATTERN)).toBe('07/04/2024 02:30:00'); // +10:00
        expect(formatServerDate('2024-04-07T02:30:00', PATTERN)).toBe('07/04/2024 02:30:00');
    });

    it('agrees with Intl every 15 minutes across both changes, for instants with an offset', () => {
        agreesWithIntl('Australia/Sydney', ['2024-10-05T12:00:00Z', '2024-04-06T12:00:00Z'], 12);
    });
});

describe('New York daylight saving: the gap on 10 March 2024 (02:00 to 03:00) and the overlap on 3 November 2024', () => {
    inZone('America/New_York');
    const PATTERN = 'MM/dd/yyyy hh:mm:ss a';

    it('shows a time in the gap as given', () => {
        vi.useFakeTimers();
        vi.setSystemTime(new Date('2024-03-10T17:00:00Z')); // 10 March, 13:00 in New York
        expect(formatServerDate('02:30:00', 'hh:mm a')).toBe('02:30 AM');
        expect(formatServerDate('2024-03-10T02:30:00', PATTERN)).toBe('03/10/2024 02:30:00 AM');
    });

    it('shows the instants either side of the gap in standard and then daylight time', () => {
        expect(formatServerDate('2024-03-10T06:59:59.000Z', PATTERN)).toBe('03/10/2024 01:59:59 AM');
        expect(formatServerDate('2024-03-10T07:00:00.000Z', PATTERN)).toBe('03/10/2024 03:00:00 AM');
    });

    it('shows both instants of the repeated hour as 01:30 AM', () => {
        expect(formatServerDate('2024-11-03T05:30:00.000Z', PATTERN)).toBe('11/03/2024 01:30:00 AM'); // -04:00
        expect(formatServerDate('2024-11-03T06:30:00.000Z', PATTERN)).toBe('11/03/2024 01:30:00 AM'); // -05:00
        expect(formatServerDate('2024-11-03T01:30:00', PATTERN)).toBe('11/03/2024 01:30:00 AM');
    });

    it('agrees with Intl every 15 minutes across both changes, for instants with an offset', () => {
        agreesWithIntl('America/New_York', ['2024-03-10T04:00:00Z', '2024-11-03T03:00:00Z'], 6);
    });
});
