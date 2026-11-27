/**
 * A stand-in for Skyve's /cockpit server, for the dev page only (dev.html): it answers the panel's calls from memory,
 * in the plan's JSON shapes, by replacing window.fetch for paths under /cockpit/. Never imported by the entry.
 *
 * window.cockpitStandIn exposes its data and switches to the dev page and the browser checks. With ?ties in the page's
 * URL, the 19th to 22nd newest notifications share one created time (across the first page's end); with ?hold, GETs
 * are not answered until cockpitStandIn.release(); with ?notoken, no answer carries a CSRF token.
 *
 * What it does, as the real server does (CockpitServlet and DefaultCockpit, merged), so the panel meets the same answers:
 * - Only GET and POST are answered; any other method is 405 {"error"} with an Allow: GET, POST header. An unknown call
 *   (GET or POST) is 404 {"error"}. Every answer, errors included, has Cache-control: private,no-cache,no-store and
 *   carries the session's CSRF token in an X-CSRF-TOKEN header (plan "CSRF: how the cockpit uses Skyve's token").
 * - A POST whose X-CSRF-TOKEN header is missing or not the session's token is refused with 403 {"error"}, before
 *   anything else (an unknown call, a body that is not JSON), and the user stays signed in.
 * - Then a POST whose Content-Type is not application/json is 415, and one whose body is over 65,536 bytes is 413,
 *   both before the call is routed. A body that is not a JSON object is read as no body (see each call).
 * - Every failure is {"error": "a message for the user"} with a 4xx or 5xx status; the message is shown as it is, and
 *   the texts are the server's English ones (cockpit.server.* in i18n.properties). A refused call changes nothing and
 *   pushes nothing.
 * - GET counts answers 200 {activity, messages, inbox}, all numbers, never an empty body.
 * - GET notifications?before=&beforeId=&limit= answers 200 {items, more}: newest first, then by id descending for equal
 *   created times (so one order from call to call), at most limit, more a boolean. before and beforeId are the created
 *   time and id of the last notification the panel shows (plan decision 63): only those after it in that order are
 *   answered, created before before, or created at before with an id below beforeId, so equal created times across a
 *   page's end are neither skipped nor repeated. Either alone is 400, and so is a beforeId of more than 36 characters.
 *   before is an ISO 8601 time with an offset, from 1970 to ten years ahead, else 400. limit defaults to 20 and is
 *   capped at 100; one that is not a whole number or is under 1 is 400. An empty before, beforeId or limit is as if
 *   absent. Without before and beforeId, the first page is answered.
 * - GET reminders answers 200 {items}: the reminders not fired yet, due first, then by id (plan decision 54).
 * - A notification's link, from and read, and a reminder's about and fired, are null when absent (not missing); an
 *   about's bizKey may be null. Times are ISO timestamps in UTC (ending Z, with no fraction when it is .000), whatever
 *   offset the panel sent them in.
 * - POST notifications/{id}/read answers 200 {}; an unknown notification is 404. It may be done again, and pushes.
 * - POST notifications/read answers 200 {} and pushes, whether or not any were unread.
 * - POST reminders with {due, text, about}, and id to update, answers 200 with the saved reminder {id, due, text, about,
 *   fired}, and pushes. Checked in this order, each refusal 400 unless said: due must be an ISO time with an offset from
 *   1970 to ten years ahead; text must be text with something in it; id, if given, must be text of at most 36
 *   characters; about, if given, must be null or an object with text module, document and bizId (bizId at most 36
 *   characters) and an optional bizKey; the id must be one of the user's reminders that has not fired (404, as for an
 *   unknown one: a fired reminder has left the list, and "Remind me again" makes a new one); due must be in the future;
 *   and the user's other unfired reminders plus the reminder notifications they got in the last 24 hours may not come to
 *   200 already (plan decision 64: counting notifications, deleting a fired reminder frees no place). Text values are
 *   trimmed and a text, module, document or bizKey over 500, 128, 128 or 1024 characters is cut to that length, ending
 *   in an ellipsis. An update replaces due, text and about.
 * - POST reminders/{id}/delete answers 200 {} and pushes; an unknown reminder is 404 (a fired one is deleted).
 * - POST notifications/{id}/remind with {due} (an ISO time) answers 200 with the new reminder {id, due, text, about,
 *   fired} (plan decision 54): made from the notification, its title as the text and its link plus its text (as bizKey)
 *   as the about, or null for a notification with no record link; the notification is marked read, and activity is
 *   pushed. It may be done again from the same notification, read or not. Checked in this order, each 400 unless said:
 *   due as for a reminder (so a missing or bad due is 400 even for an unknown notification); an unknown notification or
 *   another user's (404, the same answer, so it does not reveal that one exists); a notification of another kind than
 *   "reminder"; a due that is not in the future (though the panel refuses one first); the 201st reminder, as above. The
 *   panel prefers the answered reminder, but takes any 2xx as done (the server has acted) and then fetches the reminders.
 * - The stand-in does not model the refusals the panel cannot provoke (403 for a user with no cockpit role, a body in
 *   another charset), and its one user is always signed in.
 * - The panel takes any 2xx answer to a POST as success, with an empty body or any JSON with no error.
 */
const MINUTE = 60000;

/** The user-facing texts the server answers (cockpit.server.* in i18n.properties). */
const TEXT = {
	noSuchCall: 'There is no such cockpit call.',
	notJson: 'The cockpit takes JSON.',
	tooLarge: 'The request is too large.',
	csrf: 'The page is out of date. Reload it and try again.',
	noSuchNotification: 'That notification no longer exists.',
	noSuchReminder: 'That reminder no longer exists.',
	badPage: 'The page asked for is not valid.',
	badRequest: 'The request is not valid.',
	noDue: 'A reminder needs a due time.',
	tooFarAhead: 'A reminder can be due at most 10 years ahead.',
	noText: 'A reminder needs text.',
	notAReminder: 'Only a reminder can remind you again.',
	dueInFuture: 'A reminder must be due in the future.',
	tooManyReminders: 'You have 200 reminders, counting those that fired in the last 24 hours. Delete one, or wait, before adding another.'
};
/** The page size when GET notifications has no limit, and its cap. */
const DEFAULT_LIMIT = 20;
const MAX_LIMIT = 100;
/**
 * The most a user's unfired reminders and the reminder notifications they got in the last 24 hours can come to
 * (Cockpit.MAX_UNFIRED_REMINDERS), and the longest body taken, in bytes.
 */
const MAX_UNFIRED_REMINDERS = 200;
/** How long a reminder notification counts towards MAX_UNFIRED_REMINDERS, in milliseconds (plan decision 64). */
const CAP_WINDOW = 24 * 60 * MINUTE;
const MAX_BODY_LENGTH = 65536;
/** How many years ahead a time can be. */
const MAX_YEARS_AHEAD = 10;
/** The length of a bizId, the longest id a body can carry. */
const BIZ_ID_LENGTH = 36;
/** The lengths the Reminder document declares for its text attributes. */
const TEXT_LENGTH = 500;
const NAME_LENGTH = 128;
const BIZ_KEY_LENGTH = 1024;
/** An ISO 8601 time with an offset, as OffsetDateTime.parse reads it (instant checks the year's sign). */
const ISO_TIME = /^([+-]?\d{4,10})-(\d{2})-(\d{2})T(\d{2}):(\d{2})(?::(\d{2})(?:\.(\d{1,9}))?)?(Z|[+-][\d:]*)$/i;
/** An offset that is not Z: +HH:mm, or +HH:mm:ss. */
const OFFSET = /^([+-])(\d{2}):(\d{2})(?::(\d{2}))?$/;
/** The latest offset Java takes, in seconds. */
const MAX_OFFSET = 18 * 3600;
/** The years beyond which JavaScript has no date. */
const MAX_YEAR = 275000;

/** The stand-in's data and switches. */
const server = {
	/** Notifications, any order (answers are sorted newest first). */
	notifications: [],
	/** Reminders, any order (answers are sorted due first). */
	reminders: [],
	/** When true, the next call made fails with a 500 and an {"error"} answer. */
	failNext: false,
	/** The session's CSRF token: sent on every answer (unless ?notoken), and required on every POST. */
	token: 'csrf-1',
	/** Whether answers carry the token (?notoken turns it off). */
	sendToken: !new URLSearchParams(window.location.search).has('notoken'),
	/** Resolves held GETs (?hold). */
	release: null,
	/** When true, a change made through the panel pushes {type: "c", what: "activity"}, as CockpitServlet does. */
	pushOnChange: true,
	/** The unread counts of the tabs that come in later phases, for GET /cockpit/counts. */
	messages: 0,
	inbox: 0,
	/** Every call made: {method, path, body, keepalive, csrf} (csrf: the X-CSRF-TOKEN sent, or null; body: the JSON, or the text when it is not JSON). */
	requests: [],
	/** The next id. */
	nextId: 1
};

/**
 * The kind of the seeded notification numbered i: Notification 43 is a fired reminder's, every seventh a system notice,
 * the rest mentions.
 */
function kindOf(i) {
	if (i === 43) {
		return 'reminder';
	}
	return (i % 7 === 0) ? 'system' : 'mention';
}

/**
 * A new notification. Every fifth links to nothing; system notices and reminders have no sender.
 */
function notification(i, minutesAgo, read) {
	const created = iso(Date.now() - (minutesAgo * MINUTE));
	return {
		id: `n${server.nextId++}`,
		kind: kindOf(i),
		title: `Notification ${i}`,
		text: `Timesheet for week ${i}`,
		link: (i % 5 === 0) ? null : { module: 'time', document: 'Timesheet', bizId: `ts${i}` },
		from: (kindOf(i) === 'mention') ? { id: 'u2', name: 'Priya Shah' } : null,
		created,
		read: read ? created : null
	};
}

/**
 * Seeds 45 notifications (the newest 3 unread, one of them a fired reminder's) and three reminders: one due, one
 * overdue and one fired (which GET reminders leaves out).
 */
function seed() {
	const ties = new URLSearchParams(window.location.search).has('ties');
	for (let i = 1; i <= 45; i++) {
		const tied = ties && (i >= 19) && (i <= 22);
		server.notifications.push(notification(46 - i, ((tied ? 19 : i) * 37) + 5, i > 3));
	}
	const at = (minutes) => iso(Date.now() + (minutes * MINUTE));
	server.reminders.push(
		{ id: `r${server.nextId++}`, due: at(90), text: 'Chase the invoice', about: { module: 'admin', document: 'Contact', bizId: 'c1', bizKey: 'INV-2291' }, fired: null },
		{ id: `r${server.nextId++}`, due: at(-3), text: 'Call the bank', about: null, fired: null },
		{ id: `r${server.nextId++}`, due: at(-120), text: 'Submit the timesheet', about: null, fired: at(-119) }
	);
}

/**
 * A time as the server writes it, as Instant.toString does: ISO in UTC, with no fraction when it is .000.
 */
function iso(ms) {
	return new Date(ms).toISOString().replace('.000Z', 'Z');
}

/**
 * A JSON answer, with the headers every answer has (and any more given).
 */
function answer(status, body, more) {
	const headers = { 'Content-Type': 'application/json', 'Cache-Control': 'private,no-cache,no-store', ...more };
	if (server.sendToken) {
		headers['X-CSRF-TOKEN'] = server.token;
	}
	return new Response((body === undefined) ? null : JSON.stringify(body), { status, headers });
}

/**
 * A failure answer.
 */
function refuse(status, message, more) {
	return answer(status, { error: message }, more);
}

/**
 * A request body as a JSON object, or null when it is not one.
 */
function parse(body) {
	try {
		const value = JSON.parse(body);
		return (value && (typeof value === 'object') && !Array.isArray(value)) ? value : null;
	}
	catch {
		return null;
	}
}

/**
 * A body value as text, as the server's string() reads it: trimmed, or null when it is not text or is blank.
 */
function text(value) {
	return ((typeof value === 'string') && (value.trim() !== '')) ? value.trim() : null;
}

/**
 * Text cut to a length, ending in an ellipsis when it is cut, as DefaultCockpit.shorten does.
 */
function shorten(value, length) {
	return ((value === null) || (value === undefined) || (value.length <= length)) ? value : `${value.slice(0, length - 1)}\u2026`;
}

/**
 * Tells whether a body value can be a bizId: text no longer than a bizId.
 */
function isBizId(value) {
	return (typeof value === 'string') && (value.length <= BIZ_ID_LENGTH);
}

/**
 * An offset (Z, +HH:mm or +HH:mm:ss) in seconds, or null when it is not one, is more than 18 hours, or has minutes or
 * seconds over 59.
 */
function offsetSeconds(offset) {
	if (offset.toUpperCase() === 'Z') {
		return 0;
	}
	const match = OFFSET.exec(offset);
	if (!match) {
		return null;
	}
	const [hours, minutes, seconds] = match.slice(2).map((part) => Number(part ?? 0));
	const total = (((hours * 60) + minutes) * 60) + seconds;
	if ((minutes > 59) || (seconds > 59) || (total > MAX_OFFSET)) {
		return null;
	}
	return (match[1] === '-') ? -total : total;
}

/**
 * Parses an ISO 8601 time with an offset into epoch milliseconds, as the server's instant() does: null when it is not
 * such a time (a date that does not exist included); infinite when the year is beyond JavaScript's dates.
 */
function instant(value) {
	const match = (typeof value === 'string') ? ISO_TIME.exec(value) : null;
	// a year of more than 4 digits needs a sign
	if (!match || ((match[1].length > 4) && !/^[+-]/.test(match[1]))) {
		return null;
	}
	const [year, month, day, hour, minute, second] = match.slice(1, 7).map((part) => Number(part ?? 0));
	const offset = offsetSeconds(match[8]);
	if ((month < 1) || (month > 12) || (hour > 23) || (minute > 59) || (second > 59) || (offset === null)) {
		return null;
	}
	if (Math.abs(year) > MAX_YEAR) {
		return (year < 0) ? -Infinity : Infinity;
	}
	const date = new Date(0);
	date.setUTCFullYear(year, month - 1, day);
	if ((date.getUTCMonth() !== (month - 1)) || (date.getUTCDate() !== day)) {
		return null;
	}
	date.setUTCHours(hour, minute, second, Number((match[7] ?? '').slice(0, 3).padEnd(3, '0')));
	return date.getTime() - (offset * 1000);
}

/**
 * The latest time that is not too far ahead: ten years from now.
 */
function latest() {
	const date = new Date();
	date.setUTCFullYear(date.getUTCFullYear() + MAX_YEARS_AHEAD);
	return date.getTime();
}

/**
 * The message for a due time that is not a time from 1970 to ten years ahead, or null when it is one.
 */
function dueRefusal(ms) {
	if ((ms === null) || (ms < 0)) {
		return TEXT.noDue;
	}
	return (ms > latest()) ? TEXT.tooFarAhead : null;
}

/** The counts, as GET /cockpit/counts answers. */
function counts() {
	return { activity: server.notifications.filter((n) => !n.read).length, messages: server.messages, inbox: server.inbox };
}

/**
 * Tells the panel that activity changed, as the server's push would after its commit.
 */
function push() {
	if (server.pushOnChange) {
		setTimeout(() => window.SKYVE.cockpit.changed({ type: 'c', what: 'activity' }), 0);
	}
}

/**
 * The limit of a page: the parameter, a whole number, cut to 100; the default when there is none; 0 when it is not one
 * Integer.parseInt reads.
 */
function limitOf(parameter) {
	const value = parameter?.trim();
	if (!value) {
		return DEFAULT_LIMIT;
	}
	const number = /^[+-]?\d+$/.test(value) ? Number(value) : Number.NaN;
	return ((number >= -(2 ** 31)) && (number < (2 ** 31))) ? Math.min(number, MAX_LIMIT) : 0;
}

/**
 * GET /cockpit/notifications?before=&beforeId=&limit=: newest first (then by id descending), after the notification
 * created at before with the id beforeId, at most limit.
 */
function notifications(params) {
	const beforeParameter = params.get('before')?.trim();
	const beforeId = params.get('beforeId')?.trim();
	const before = beforeParameter ? instant(beforeParameter) : null;
	const limit = limitOf(params.get('limit'));
	if ((beforeParameter && ((before === null) || (before < 0) || (before > latest()))) || (Boolean(beforeParameter) !== Boolean(beforeId))
		|| (beforeId && !isBizId(beforeId)) || (limit < 1)) {
		return refuse(400, TEXT.badPage);
	}
	const time = (n) => Date.parse(n.created);
	const older = server.notifications
		.filter((n) => !beforeParameter || (time(n) < before) || ((time(n) === before) && (n.id.localeCompare(beforeId) < 0)))
		.sort((a, b) => (time(b) - time(a)) || b.id.localeCompare(a.id));
	return answer(200, { items: older.slice(0, limit), more: older.length > limit });
}

/**
 * The record a reminder is about, from a body's about, as the server reads it: text module, document and bizId (the
 * bizId at most 36 characters) and an optional bizKey, cut to the lengths the document declares; null when it is not
 * such an object.
 */
function aboutOf(value) {
	if (!value || (typeof value !== 'object') || Array.isArray(value)) {
		return null;
	}
	const [moduleName, documentName, bizId, bizKey] = [value.module, value.document, value.bizId, value.bizKey].map(text);
	if (!moduleName || !documentName || !bizId || !isBizId(bizId)) {
		return null;
	}
	return { module: shorten(moduleName, NAME_LENGTH), document: shorten(documentName, NAME_LENGTH), bizId, bizKey: shorten(bizKey, BIZ_KEY_LENGTH) };
}

/**
 * Tells whether a user's unfired reminders apart from the one given (by id), plus the reminder notifications they got
 * in the last 24 hours, already come to the most allowed (plan decision 64).
 */
function tooManyReminders(exceptId) {
	const since = Date.now() - CAP_WINDOW;
	const unfired = server.reminders.filter((r) => !r.fired && (r.id !== exceptId)).length;
	const notified = server.notifications.filter((n) => (n.kind === 'reminder') && (Date.parse(n.created) >= since)).length;
	return (unfired + notified) >= MAX_UNFIRED_REMINDERS;
}

/**
 * POST /cockpit/reminders: creates a reminder, or updates the one with the id given (and re-arms it). Everything is
 * checked, in the server's order, before anything changes.
 */
function saveReminder(body) {
	if (!body) {
		return refuse(400, TEXT.badRequest);
	}
	const due = instant(body.due);
	const dueProblem = dueRefusal(due);
	if (dueProblem) {
		return refuse(400, dueProblem);
	}
	const reminderText = text(body.text);
	if (!reminderText) {
		return refuse(400, TEXT.noText);
	}
	const hasId = (body.id !== undefined) && (body.id !== null);
	const hasAbout = (body.about !== undefined) && (body.about !== null);
	const about = aboutOf(body.about);
	if ((hasId && !isBizId(body.id)) || (hasAbout && !about)) {
		return refuse(400, TEXT.badRequest);
	}
	const reminder = hasId ? server.reminders.find((r) => r.id === body.id) : { id: `r${server.nextId}`, fired: null };
	if (!reminder || reminder.fired) {
		return refuse(404, TEXT.noSuchReminder);
	}
	if (due <= Date.now()) {
		return refuse(400, TEXT.dueInFuture);
	}
	if (tooManyReminders(reminder.id)) {
		return refuse(400, TEXT.tooManyReminders);
	}
	if (!hasId) {
		server.nextId++;
		server.reminders.push(reminder);
	}
	Object.assign(reminder, { due: iso(due), text: shorten(reminderText, TEXT_LENGTH), about, fired: null });
	push();
	return answer(200, reminder);
}

/**
 * Marks every notification read.
 */
function readAll() {
	const now = iso(Date.now());
	server.notifications.forEach((n) => {
		n.read ??= now;
	});
}

/**
 * POST /cockpit/notifications/{id}/read
 */
function readOne(id) {
	const found = server.notifications.find((n) => n.id === id);
	if (!found) {
		return refuse(404, TEXT.noSuchNotification);
	}
	found.read ??= iso(Date.now());
	push();
	return answer(200, {});
}

/**
 * POST /cockpit/notifications/{id}/remind: a new reminder from a fired reminder's notification, which becomes read.
 * Checked in the server's order: the due time first, so a bad one is 400 even for an unknown notification.
 */
function remindAgain(id, body) {
	const due = instant(parse(body)?.due);
	const dueProblem = dueRefusal(due);
	if (dueProblem) {
		return refuse(400, dueProblem);
	}
	const found = server.notifications.find((n) => n.id === id);
	if (!found) {
		return refuse(404, TEXT.noSuchNotification);
	}
	if (found.kind !== 'reminder') {
		return refuse(400, TEXT.notAReminder);
	}
	if (due <= Date.now()) {
		return refuse(400, TEXT.dueInFuture);
	}
	if (tooManyReminders(null)) {
		return refuse(400, TEXT.tooManyReminders);
	}
	const about = found.link?.module ?
		{ ...found.link, module: shorten(found.link.module, NAME_LENGTH), document: shorten(found.link.document, NAME_LENGTH), bizKey: shorten(found.text, BIZ_KEY_LENGTH) } :
		null;
	const reminder = { id: `r${server.nextId++}`, due: iso(due), text: shorten(found.title, TEXT_LENGTH), about, fired: null };
	server.reminders.push(reminder);
	found.read ??= iso(Date.now());
	push();
	return answer(200, reminder);
}

/**
 * The reminders not fired yet, due first, then by id.
 */
function unfiredReminders() {
	return server.reminders.filter((r) => !r.fired).sort((a, b) => (Date.parse(a.due) - Date.parse(b.due)) || a.id.localeCompare(b.id));
}

/**
 * The calls, as [method, path pattern, handler(match, params, body text)].
 */
const ROUTES = [
	['GET', /^counts$/, () => answer(200, counts())],
	['GET', /^notifications$/, (match, params) => notifications(params)],
	['POST', /^notifications\/read$/, () => {
		readAll();
		push();
		return answer(200, {});
	}],
	['POST', /^notifications\/([^/]+)\/read$/, (match) => readOne(decodeURIComponent(match[1]))],
	['GET', /^reminders$/, () => answer(200, { items: unfiredReminders() })],
	['POST', /^notifications\/([^/]+)\/remind$/, (match, params, body) => remindAgain(decodeURIComponent(match[1]), body)],
	['POST', /^reminders$/, (match, params, body) => saveReminder(parse(body))],
	['POST', /^reminders\/([^/]+)\/delete$/, (match) => {
		const id = decodeURIComponent(match[1]);
		if (!server.reminders.some((r) => r.id === id)) {
			return refuse(404, TEXT.noSuchReminder);
		}
		server.reminders = server.reminders.filter((r) => r.id !== id);
		push();
		return answer(200, {});
	}]
];

/**
 * Refuses a call as the server does before routing it: any method but GET or POST (405), and a POST whose content
 * type is not JSON (415) or whose body is too large (413). Null when the call goes on.
 */
function refusal(method, contentType, body) {
	if (method === 'GET') {
		return null;
	}
	if (method !== 'POST') {
		return refuse(405, TEXT.noSuchCall, { Allow: 'GET, POST' });
	}
	if (contentType.split(';')[0].trim().toLowerCase() !== 'application/json') {
		return refuse(415, TEXT.notJson);
	}
	return (new TextEncoder().encode(body).length > MAX_BODY_LENGTH) ? refuse(413, TEXT.tooLarge) : null;
}

/**
 * Answers one call to /cockpit/<path>, after the CSRF check.
 */
function route(method, path, params, contentType, body) {
	const refused = refusal(method, contentType, body);
	if (refused) {
		return refused;
	}
	for (const [routeMethod, pattern, handle] of ROUTES) {
		const match = (method === routeMethod) ? pattern.exec(path) : null;
		if (match) {
			return handle(match, params, body);
		}
	}
	return refuse(404, TEXT.noSuchCall);
}

const realFetch = window.fetch.bind(window);

/** With ?hold, the GETs wait on this until cockpitStandIn.release() (server.release). */
let held = null;
if (new URLSearchParams(window.location.search).has('hold')) {
	held = new Promise((resolve) => {
		server.release = resolve;
	});
}

window.fetch = async (input, init = {}) => {
	const url = new URL((typeof input === 'string') ? input : input.url, window.location.href);
	const at = url.pathname.indexOf('/cockpit/');
	if (at < 0) {
		return realFetch(input, init);
	}
	const method = init.method ?? 'GET';
	const path = url.pathname.substring(at + '/cockpit/'.length);
	const body = init.body ?? '';
	const csrf = init.headers?.['X-CSRF-TOKEN'] ?? null;
	server.requests.push({ method, path: path + url.search, body: body ? (parse(body) ?? body) : undefined, keepalive: Boolean(init.keepalive), csrf });
	// the next call made fails, whatever calls are still being answered
	const fail = server.failNext;
	server.failNext = false;
	// answer on a later task, as a server would
	await new Promise((resolve) => setTimeout(resolve, 0));
	if ((method === 'GET') && held) {
		await held;
	}
	if ((method === 'POST') && (csrf !== server.token)) {
		return refuse(403, TEXT.csrf);
	}
	if (fail) {
		return refuse(500, 'Simulated failure from the stand-in server.');
	}
	return route(method, path, url.searchParams, init.headers?.['Content-Type'] ?? '', body);
};

seed();

window.cockpitStandIn = {
	/** Lets held GETs (?hold) be answered. */
	release() {
		server.release?.();
	},
	/** Gives the session a new CSRF token, as a sign in does: answers from now on carry it, POSTs need it. */
	newToken() {
		server.token = `csrf-${Number(server.token.split('-')[1]) + 1}`;
		return server.token;
	},
	server,
	counts,
	/** Adds an unread notification, as the server would on EXT.getCockpit().notify(...).send(), without a push. */
	add() {
		const n = notification(0, 0, false);
		Object.assign(n, { title: 'New notification', text: 'Just sent', link: { module: 'time', document: 'Timesheet', bizId: 'tsNew' } });
		server.notifications.push(n);
		return n;
	},
	/** Marks everything read, as another tab of the same user would. */
	readElsewhere: readAll
};
