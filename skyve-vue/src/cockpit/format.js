/**
 * Date and time formatting for the panel, in the page's language (the lang attribute on html, as Skyve sets it), or
 * the browser's when the page has none that the browser knows.
 */

/** The formatters, made once: the page's language does not change while the page is open. */
let formatters = null;

/**
 * The page's language (Skyve's templates write the user's locale as a BCP 47 tag, such as en-AU), or undefined for the
 * browser's own when the page has none or one Intl does not accept.
 */
function language() {
	const lang = document.documentElement.lang;
	try {
		return lang ? Intl.getCanonicalLocales(lang)[0] : undefined;
	}
	catch {
		return undefined;
	}
}

/**
 * The formatters for the page's language.
 */
function format() {
	if (!formatters) {
		const locale = language();
		formatters = {
			dateTime: new Intl.DateTimeFormat(locale, { dateStyle: 'medium', timeStyle: 'short' }),
			date: new Intl.DateTimeFormat(locale, { dateStyle: 'medium' }),
			day: new Intl.DateTimeFormat(locale, { weekday: 'long', day: 'numeric', month: 'long', year: 'numeric' }),
			time: new Intl.DateTimeFormat(locale, { timeStyle: 'short' }),
			relative: new Intl.RelativeTimeFormat(locale, { numeric: 'auto' })
		};
	}
	return formatters;
}

/**
 * A timestamp as a date and time, such as "26 Nov 2026, 3:05 pm".
 */
export function dateTime(iso) {
	return format().dateTime.format(new Date(iso));
}

/**
 * A timestamp's local time of day, such as "3:05 pm".
 */
export function time(iso) {
	return format().time.format(new Date(iso));
}

/**
 * A timestamp's local day, such as "Thursday 26 November 2026": a thread's day separator.
 */
export function day(iso) {
	return format().day.format(new Date(iso));
}

/**
 * A past timestamp relative to now, such as "now", "5 minutes ago" or "yesterday", or its date after a week.
 * now is the time to measure from, in milliseconds (Date.now()): the caller's ticking clock, so that the text follows
 * it as it changes.
 */
export function ago(iso, now) {
	const seconds = (now - new Date(iso)) / 1000;
	const { relative, date } = format();
	if (seconds < 60) {
		return relative.format(0, 'second');
	}
	if (seconds < 3600) {
		return relative.format(-Math.floor(seconds / 60), 'minute');
	}
	if (seconds < 86400) {
		return relative.format(-Math.floor(seconds / 3600), 'hour');
	}
	if (seconds < 7 * 86400) {
		return relative.format(-Math.floor(seconds / 86400), 'day');
	}
	return date.format(new Date(iso));
}

/**
 * A timestamp as the local "yyyy-MM-ddTHH:mm" value of a datetime-local input.
 */
export function toLocalInput(iso) {
	const d = new Date(iso);
	const two = (n) => String(n).padStart(2, '0');
	return `${d.getFullYear()}-${two(d.getMonth() + 1)}-${two(d.getDate())}T${two(d.getHours())}:${two(d.getMinutes())}`;
}

/**
 * A datetime-local input's value (local time) as an ISO timestamp, or null when it is empty or not a date.
 */
export function fromLocalInput(value) {
	const d = value ? new Date(value) : null;
	return d && !Number.isNaN(d.getTime()) ? d.toISOString() : null;
}

/**
 * The next whole hour (at 10:30, 11:00), as an ISO timestamp: when a new reminder's form starts.
 */
export function nextHour() {
	const due = new Date();
	due.setHours(due.getHours() + 1, 0, 0, 0);
	return due.toISOString();
}
