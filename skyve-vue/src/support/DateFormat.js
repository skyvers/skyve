/**
 * Formats the date and time values the server sends as the Java converters show them, without a date library.
 *
 * The server serialises a date as yyyy-MM-dd, a time as HH:mm:ss, and a date time or timestamp as
 * yyyy-MM-dd'T'HH:mm:ss.SSS with a UTC offset (see TimeUtil.formatISODate). A value with an offset is shown in the
 * browser's time zone; one without is shown as given, and a time on its own as that time today.
 *
 * Patterns use the SimpleDateFormat letters the converters need: dd, MM, MMM, yyyy, HH, hh, mm, ss and a,
 * in English whatever the browser's language (the Java converters format in Locale.ENGLISH).
 * An unparseable value comes out as "Invalid DateTime", as it did with Luxon.
 */

const MONTHS = ['Jan', 'Feb', 'Mar', 'Apr', 'May', 'Jun', 'Jul', 'Aug', 'Sep', 'Oct', 'Nov', 'Dec'];

const INVALID = 'Invalid DateTime';

// yyyy-MM-dd, optionally followed by T and a time (TIME_RE)
const DATE_RE = /^(\d{4})-(\d{2})-(\d{2})(?:T(.+))?$/;

// hh:mm[:ss][.fraction], then an offset (OFFSET_RE); a fraction needs the seconds (see parseTime())
const TIME_RE = /^(\d{2}):(\d{2})(?::(\d{2}))?(?:[.,](\d{1,9}))?(.*)$/;

// Z, +hh, +hhmm or +hh:mm, or none
const OFFSET_RE = /^(?:Z|[+-]\d{2}(?::?\d{2})?)?$/;

// The pattern letters, longest first so MMM is matched before MM; anything else is copied as is
const TOKEN_RE = /yyyy|MMM|MM|dd|HH|hh|mm|ss|a/g;

function pad2(n) {
    return (n < 10) ? `0${n}` : String(n);
}

/**
 * The offset in minutes east of UTC, or undefined if none was given.
 */
function offsetMinutes(offset) {
    if (! offset) {
        return undefined;
    }
    if (offset === 'Z') {
        return 0;
    }
    const sign = (offset[0] === '-') ? -1 : 1;
    const digits = offset.slice(1).replace(':', '');
    const hours = Number(digits.slice(0, 2));
    const minutes = (digits.length > 2) ? Number(digits.slice(2)) : 0;
    return sign * ((hours * 60) + minutes);
}

function milliseconds(fraction) {
    return fraction ? Math.floor(Number(`0.${fraction}`) * 1000) : 0;
}

/**
 * Parses hh:mm[:ss[.fraction]][offset] into { hour, minute, second, millis, offset }, or returns null.
 */
function parseTime(text) {
    const m = TIME_RE.exec(text);
    if ((! m) || ((m[4] !== undefined) && (m[3] === undefined)) || (! OFFSET_RE.test(m[5]))) {
        return null;
    }
    return { hour: Number(m[1]), minute: Number(m[2]), second: Number(m[3] ?? 0), millis: milliseconds(m[4]), offset: m[5] };
}

/**
 * Builds the value from a date ({ year, month, day }) and a time (see parseTime()), or returns null if they are not
 * a real date and time. The result is { date, local }. With no offset the value is local, and date holds the fields
 * as given, in UTC: a local Date would move a time in a daylight saving gap (that does not exist where the browser
 * is) an hour forward, where the Java converters show it as given. With an offset, date is the instant.
 */
function toDate({ year, month, day }, { hour, minute, second, millis, offset }) {
    if ((month < 1) || (month > 12) || (day < 1) || (hour > 24) || (minute > 59) || (second > 59)) {
        return null;
    }
    // 24:00 is allowed only on the hour, and means the start of the next day
    if ((hour === 24) && ((minute !== 0) || (second !== 0) || (millis !== 0))) {
        return null;
    }
    // The calendar date must exist (Date rolls 31 April over to 1 May)
    const fields = new Date(Date.UTC(2000, 0, 1));
    fields.setUTCFullYear(year, month - 1, day);
    if ((fields.getUTCMonth() !== (month - 1)) || (fields.getUTCDate() !== day)) {
        return null;
    }
    fields.setUTCHours(hour, minute, second, millis);

    const minutesEast = offsetMinutes(offset);
    const result = (minutesEast === undefined) ? fields : new Date(fields.getTime() - (minutesEast * 60000));
    return Number.isNaN(result.getTime()) ? null : { date: result, local: (minutesEast === undefined) };
}

/**
 * Parses a value from the server into { date, local } (see toDate), or returns null if it cannot be parsed.
 */
export function parseServerDate(value) {
    const m = DATE_RE.exec(value);
    if (m) {
        const time = (m[4] === undefined) ? parseTime('00:00') : parseTime(m[4]);
        return time && toDate({ year: Number(m[1]), month: Number(m[2]), day: Number(m[3]) }, time);
    }

    const time = parseTime(value.startsWith('T') ? value.substring(1) : value);
    if (time) {
        const today = new Date();
        return toDate({ year: today.getFullYear(), month: today.getMonth() + 1, day: today.getDate() }, time);
    }

    return null;
}

/**
 * Formats the date and time fields with a pattern.
 */
function format(year, month, day, hour, minute, second, pattern) {
    return pattern.replace(TOKEN_RE, (token) => {
        switch (token) {
            case 'yyyy': return String(year).padStart(4, '0');
            case 'MMM': return MONTHS[month];
            case 'MM': return pad2(month + 1);
            case 'dd': return pad2(day);
            case 'HH': return pad2(hour);
            case 'hh': return pad2((hour % 12) || 12);
            case 'mm': return pad2(minute);
            case 'ss': return pad2(second);
            case 'a': return (hour < 12) ? 'AM' : 'PM';
            default: return token;
        }
    });
}

/**
 * Formats a parsed value with a pattern, in the browser's time zone.
 * A local value shows the fields it was given. A value with an offset is moved into the browser's time zone by the
 * browser's offset at that instant, in whole minutes: for a date before standard time zones, whose local mean time
 * offset has seconds, the seconds of the offset are dropped, so the value keeps its own seconds.
 */
export function formatDate(parsed, pattern) {
    const date = parsed.date;
    const shown = parsed.local ? date : new Date(date.getTime() - (date.getTimezoneOffset() * 60000));
    return format(shown.getUTCFullYear(), shown.getUTCMonth(), shown.getUTCDate(),
                    shown.getUTCHours(), shown.getUTCMinutes(), shown.getUTCSeconds(),
                    pattern);
}

/**
 * Parses a value from the server and formats it with the pattern.
 */
export function formatServerDate(value, pattern) {
    const parsed = parseServerDate(value);
    return parsed ? formatDate(parsed, pattern) : INVALID;
}

/**
 * Writes a Date as a local ISO 8601 date and time (yyyy-MM-ddTHH:mm:ss, no offset), as the server writes a local value
 * and parseServerDate (and the date converters) read it.
 *
 * @param {Date} date the date
 * @returns {String} the local ISO 8601 value
 */
export function localIso(date) {
    return `${date.getFullYear()}-${pad2(date.getMonth() + 1)}-${pad2(date.getDate())}T${pad2(date.getHours())}:${pad2(date.getMinutes())}:${pad2(date.getSeconds())}`;
}
