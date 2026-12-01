/**
 * A stand-in for Skyve's /cockpit server, for the dev page only (dev.html): it answers the panel's calls from memory,
 * in the server's JSON shapes, by replacing window.fetch for paths under /cockpit/. Never imported by the entry.
 *
 * window.cockpitStandIn exposes its data and switches to the dev page and the browser checks. With ?ties in the page's
 * URL, the 19th to 22nd newest notifications share one created time (across the first page's end); with ?hold, GETs
 * but strings are not answered until cockpitStandIn.release(); with ?notoken, no answer carries a CSRF token.
 *
 * What it does, as the real server does (CockpitServlet and DefaultCockpit, merged), so the panel meets the same answers:
 * - Only GET and POST are answered; any other method is 405 {"error"} with an Allow: GET, POST header. An unknown call
 *   (GET or POST) is 404 {"error"}. Every answer but strings, errors included, has Cache-control: private,no-cache,no-store and
 *   carries the session's CSRF token in an X-CSRF-TOKEN header.
 * - A POST whose X-CSRF-TOKEN header is missing or not the session's token is refused with 403 {"error"}, before
 *   anything else (an unknown call, a body that is not JSON), and the user stays signed in.
 * - Then a POST whose Content-Type is not application/json is 415, and one whose body is over 65,536 bytes is 413,
 *   both before the call is routed. A body that is not a JSON object is read as no body (see each call).
 * - Every failure is {"error": "a message for the user"} with a 4xx or 5xx status; the message is shown as it is, and
 *   the texts are the server's English ones (cockpit.server.* in i18n.properties). A refused call changes nothing and
 *   pushes nothing.
 * - GET strings?v=<hash> answers 200 {strings}, the panel's texts (key to text). It alone carries no CSRF token (nor the
 *   no-store headers when v is the current hash, "dev" here: it is then private,max-age=31536000,immutable).
 * - GET counts answers 200 {activity, messages, inbox}, all numbers, never an empty body.
 * - GET notifications?before=&beforeId=&limit= answers 200 {items, more}: newest first, then by id descending for equal
 *   created times (so one order from call to call), at most limit, more a boolean. before and beforeId are the created
 *   time and id of the last notification the panel shows: only those after it in that order are
 *   answered, created before before, or created at before with an id below beforeId, so equal created times across a
 *   page's end are neither skipped nor repeated. Either alone is 400, and so is a beforeId of more than 36 characters.
 *   before is an ISO 8601 time with an offset, from 1970 to ten years ahead, else 400. limit defaults to 20 and is
 *   capped at 100; one that is not a whole number or is under 1 is 400. An empty before, beforeId or limit is as if
 *   absent. Without before and beforeId, the first page is answered.
 * - GET reminders answers 200 {items}: the reminders not fired yet, due first, then by id.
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
 *   200 already (counting notifications: deleting a fired reminder frees no place). Text values are
 *   trimmed and a text, module, document or bizKey over 500, 128, 128 or 1024 characters is cut to that length, ending
 *   in an ellipsis. An update replaces due, text and about.
 * - POST reminders/{id}/delete answers 200 {} and pushes; an unknown reminder is 404 (a fired one is deleted).
 * - POST notifications/{id}/remind with {due} (an ISO time) answers 200 with the new reminder {id, due, text, about,
 *   fired}: made from the notification, its title as the text and its link plus its text (as bizKey)
 *   as the about, or null for a notification with no record link; the notification is marked read, and activity is
 *   pushed. It may be done again from the same notification, read or not. Checked in this order, each 400 unless said:
 *   due as for a reminder (so a missing or bad due is 400 even for an unknown notification); an unknown notification or
 *   another user's (404, the same answer, so it does not reveal that one exists); a notification of another kind than
 *   "reminder"; a due that is not in the future (though the panel refuses one first); the 201st reminder, as above. The
 *   panel prefers the answered reminder, but takes any 2xx as done (the server has acted) and then fetches the reminders.
 * - The stand-in does not model the refusals the panel cannot provoke (403 for a user with no cockpit role, a body in
 *   another charset), and its one user is always signed in.
 * - The panel takes any 2xx answer to a POST as success, with an empty body or any JSON with no error.
 *
 * Messages (for the one user signed in; seeded by seedMessages below):
 * - GET threads, threads/record, threads/{id}, threads/{id}/messages, threads/{id}/members, users and preferences;
 *   POST threads, threads/{id}/read, settings, join, leave, members and owner, messages, messages/{id}/edit and delete,
 *   and preferences, in the server's JSON shapes, statuses and cockpit.server.* texts. GET threads/{id} (the thread
 *   shape) opens a thread by its id (a ?t= link, an Activity notification); POST threads answers the thread shape.
 * - A thread the user is not a member of, and a record thread whose record they cannot read (or that has been
 *   deleted, for a non-member), is 404 "That conversation was not found.", as for an unknown one.
 * - Paging is by (time, id) after before and beforeId, as for notifications, and times are whole
 *   seconds. The counts' messages is the sum of the user's counters of threads not muted; activity leaves out message
 *   and mention notifications, and "Mark all read" leaves them unread, so that they are counted once.
 * - A change pushes {type: "c", what: "messages", thread, spread} (reading also pushes activity).
 *
 * Inbox (seeded by seedInbox below; the providers registered for the user's customer, in registration order):
 * - GET inbox answers 200 {groups}: one {provider, title, count, failed} for each provider, in order; a provider that
 *   fails has failed true and count 0. It asks every provider and replaces the cached inbox count with their sum, or
 *   forgets it when a provider failed.
 * - GET counts' inbox is that cached sum (the providers that do not fail), worked out again when there is none (after
 *   inboxChanged(), as the server's cache is cleared by EXT.getCockpit().inboxChanged(user)), and cached only when no
 *   provider failed.
 * - GET inbox/items?provider=&offset=&limit= answers 200 {items, more, failed}: the provider's items from offset, at
 *   most limit, more when it has another item and offset + limit is not past 1,000. An item with a blank id or title,
 *   or an id over 36 characters, is dropped from its page, which then holds fewer than limit though more may be
 *   true. A provider that fails answers failed true and no items. Checked in this order: a missing or blank provider,
 *   then an offset that is not a whole number, is negative or is over 1,000 (it defaults to 0), then a limit as for
 *   notifications, each 400; then a provider not registered, 404 "That list was not found.".
 * - An item is {id, title, subtitle, due, link}, subtitle, due and link null when absent; a link is {module, document,
 *   query, bizId, defaultQuery, href, access}, the parts it does not have null, defaultQuery only on a document's list
 *   (the name of the document's default query in the module), href the router URL relative to the context root with each
 *   name encoded: ?a=e&m=&d=&i= for a record, ?a=l&m=&q= for a list, a document's by its default query.
 * - access, on an inbox item's link and on every other record an answer links to or is about (a notification's link, a
 *   reminder's, a thread's and a message's about), is where the user can open it: "here", "elsewhere" (only in another
 *   UX/UI) or "nowhere". A message's links are {module, document, access} for the documents that the record links in its
 *   text name, by "<module>.<document>", at most 20. A record's module is the one that owns its document. Here the tags
 *   open elsewhere and the payrolls nowhere (see ACCESS).
 * - There is no inbox POST: one is 404 "There is no such cockpit call.", after the CSRF check.
 */
import { ENGLISH } from './strings.js';

const MINUTE = 60000;
/** The user signed in (the dev page mounts the panel as this user). */
const ME = { id: 'u1', name: 'Mike Sands' };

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
	tooManyReminders: 'You have 200 reminders, counting those that fired in the last 24 hours. Delete one, or wait, before adding another.',
	noSuchThread: 'That conversation was not found.',
	noSuchMessage: 'That message was not found.',
	messageBlank: 'Write something before you send.',
	messageTooLong: 'A message can have at most 8000 characters.',
	oneTarget: 'A message goes to one conversation or to one record.',
	channelTitle: 'A channel needs a name of 1 to 100 characters.',
	cannotAdd: 'That person cannot be added.',
	notAuthor: 'Only the author can change a message.',
	notOwner: 'Only the owner of a channel can do that.',
	windowClosed: 'A message can be changed for 15 minutes only.',
	channelFull: 'A channel can have at most 500 members.',
	ownerCannotLeave: 'Hand the channel to someone else before you leave it.',
	noSuchInbox: 'That list was not found.'
};
/**
 * A direct thread's name when its other person no longer exists: the English of cockpit.messages.kind.direct, as the
 * server answers it.
 */
const DIRECT_FALLBACK_NAME = 'Direct message';
/** A push item's spread: the server's for a push to one user (it is 10 for each, at most 10,000). */
const SPREAD = 10;
/** The page size when GET notifications has no limit, and its cap. */
const DEFAULT_LIMIT = 20;
const MAX_LIMIT = 100;
/**
 * The most a user's unfired reminders and the reminder notifications they got in the last 24 hours can come to
 * (Cockpit.MAX_UNFIRED_REMINDERS), and the longest body taken, in bytes.
 */
const MAX_UNFIRED_REMINDERS = 200;
/** How long a reminder notification counts towards MAX_UNFIRED_REMINDERS, in milliseconds. */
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
	/** When true, a change made through the panel pushes {type: "c", what: "activity", spread}, as CockpitServlet does. */
	pushOnChange: true,
	/**
	 * The inbox providers, in registration order: {name, title, items, fails} (items as GET inbox/items answers them;
	 * fails makes every call to it fail).
	 */
	providers: [],
	/** The cached inbox count for GET counts, or null when it is worked out again (see inboxChanged). */
	inboxCount: null,
	/** The directory: every user but the one signed in ({id, name, userName, readsRecords}). */
	users: [],
	/** Threads: {id, kind, title, ownerUserId, about: {module, document, bizId, bizKey} or null, created, last} (times in ms). */
	threads: [],
	/** Memberships: {threadId, userId, lastRead (ms or null), unread, muted, notifyAll}. */
	members: [],
	/** Messages: {id, threadId, author: {id, name}, text, mentions, about, created, edited (ms or null), deleted}. */
	messages: [],
	/** The records that exist and the user can read: module.document.bizId to bizKey (a record thread's record not here is deleted). */
	records: new Map([['time.Timesheet.ts1', 'Week ending 22 Nov'], ['admin.Contact.c9', 'Ada Lovelace'], ['time.Timesheet.ts7', 'Week ending 29 Nov']]),
	/** Whether the user gets the email digest (GET and POST /cockpit/preferences). */
	digest: true,
	/** Every call made: {method, path, body, keepalive, csrf} (csrf: the X-CSRF-TOKEN sent, or null; body: the JSON, or the text when it is not JSON). */
	requests: [],
	/** The next id. */
	nextId: 1
};

/**
 * The kind of the seeded notification numbered i: Notification 43 is a fired reminder's, the rest an application's
 * (system). Message and mention notifications link to a thread, not a record, and are not counted in activity, so
 * the seed has none: notifyMessage() adds one.
 */
function kindOf(i) {
	return (i === 43) ? 'reminder' : 'system';
}

/**
 * The record the notification numbered i links to: none for every fifth, a tag (which opens elsewhere) for 44, a payroll
 * (which opens nowhere) for 42, and otherwise a timesheet.
 */
function linkOf(i) {
	if (i % 5 === 0) {
		return null;
	}
	const bizId = `ts${i}`;
	return { 44: { module: 'admin', document: 'Tag', bizId }, 42: { module: 'payroll', document: 'Payroll', bizId } }[i] ??
		{ module: 'time', document: 'Timesheet', bizId };
}

/**
 * A new notification. Every seventh and the reminder have no sender.
 */
function notification(i, minutesAgo, read) {
	const created = iso(Date.now() - (minutesAgo * MINUTE));
	return {
		id: `n${server.nextId++}`,
		kind: kindOf(i),
		title: `Notification ${i}`,
		text: `Timesheet for week ${i}`,
		link: linkOf(i),
		// from someone, except every seventh and the fired reminder's
		from: ((i % 7 !== 0) && (i !== 43)) ? { id: 'u2', name: 'Priya Shah' } : null,
		created,
		read: read ? created : null
	};
}

/**
 * Seeds 45 notifications (the newest 3 unread, one of them a fired reminder's) and three reminders: one due, one
 * overdue (about a payroll, which opens nowhere) and one fired (which GET reminders leaves out).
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
		{ id: `r${server.nextId++}`, due: at(-3), text: 'Call the bank', about: { module: 'payroll', document: 'Payroll', bizId: 'p1', bizKey: 'November payroll' }, fired: null },
		{ id: `r${server.nextId++}`, due: at(-120), text: 'Submit the timesheet', about: null, fired: at(-119) }
	);
}

/**
 * A time as the server writes it, as Instant.toString does: ISO in UTC, with no fraction when it is .000.
 */
function iso(ms) {
	return new Date(ms).toISOString().replace('.000Z', 'Z');
}

/** Where the user can open a module's document or query, when not here (see accessOf). */
const ACCESS = { 'admin.Tag': 'elsewhere', 'admin.qTags': 'elsewhere', 'payroll.Payroll': 'nowhere' };

/** Where the user can open a module's document (its records) or query. */
function accessOf(module, name) {
	return ACCESS[`${module}.${name}`] ?? 'here';
}

/** Adds its access to a record that an answer links to or is about, as the server does (an inbox link has its own). */
function withAccess(key, value) {
	return (((key === 'link') || (key === 'about')) && value?.module && !value.access) ?
		{ ...value, access: accessOf(value.module, value.document) } :
		value;
}

/**
 * A JSON answer, with the headers every answer has (and any more given).
 */
function answer(status, body, more) {
	const headers = { 'Content-Type': 'application/json', 'Cache-Control': 'private,no-cache,no-store', ...more };
	if (server.sendToken) {
		headers['X-CSRF-TOKEN'] = server.token;
	}
	return new Response((body === undefined) ? null : JSON.stringify(body, withAccess), { status, headers });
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

/** The notification kinds counted in messages, not activity, so that each is counted once. */
const MESSAGE_KINDS = new Set(['message', 'mention']);

/**
 * The counts, as GET /cockpit/counts answers: activity leaves out message and mention notifications, messages is
 * the unread counters of the user's threads that are not muted, and inbox is the cached inbox count (worked out again
 * when there is none).
 */
function counts() {
	return {
		activity: server.notifications.filter((n) => !n.read && !MESSAGE_KINDS.has(n.kind)).length,
		messages: server.members.filter((m) => (m.userId === ME.id) && !m.muted).reduce((sum, m) => sum + m.unread, 0),
		inbox: server.inboxCount ?? cacheInboxCount()
	};
}

/**
 * Tells the panel that activity changed, as the server's push would after its commit.
 */
function push() {
	if (server.pushOnChange) {
		setTimeout(() => window.SKYVE.cockpit.changed({ type: 'c', what: 'activity', spread: SPREAD }), 0);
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
 * in the last 24 hours, already come to the most allowed.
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
 * Marks every notification read but message and mention notifications, which reading their thread marks.
 */
function readAll() {
	const now = iso(Date.now());
	server.notifications.filter((n) => !MESSAGE_KINDS.has(n.kind)).forEach((n) => {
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

/*
 * Messages, for the one user signed in (ME). Threads the user is a member of, and record
 * threads whose record they can read, are theirs; any other thread id is 404, the same answer as for none, as the
 * server answers. Times are whole seconds, as Skyve's Timestamp keeps them.
 */
/** How long a message can be changed, the longest message, the most mentions, the directory's size and the channel cap. */
const EDIT_WINDOW = 15 * MINUTE;
const MAX_TEXT = 8000;
const MAX_MENTIONS = 20;
const DIRECTORY_SIZE = 8;
const MAX_CHANNEL_MEMBERS = 500;
const MAX_TITLE = 100;
/** A page of messages by default, and at most. */
const MESSAGE_PAGE = 30;

/** A time on the whole second, as Skyve's Timestamp keeps it. */
function second(ms) {
	return Math.floor(ms / 1000) * 1000;
}

/** A record's identity, module.document.bizId. */
function recordKeyOf(about) {
	return `${about.module}.${about.document}.${about.bizId}`;
}

/** The membership of a user in a thread, or undefined. */
function membership(threadId, userId = ME.id) {
	return server.members.find((m) => (m.threadId === threadId) && (m.userId === userId));
}

/** A user's name: the signed-in user's, a directory entry's, or the id itself for one unknown. */
function nameOf(userId) {
	return (userId === ME.id) ? ME.name : (server.users.find((u) => u.id === userId)?.name ?? userId);
}

/** Whether a record thread's record is gone (it is not among the records that exist). */
function recordDeleted(thread) {
	return Boolean(thread.about) && !server.records.has(recordKeyOf(thread.about));
}

/**
 * The thread with the id, when the user may read it: as a member (a deleted record's thread to its members only), or
 * as a reader of a record thread whose record they can read; otherwise null.
 */
function readable(id) {
	const thread = server.threads.find((t) => t.id === id);
	if (!thread) {
		return null;
	}
	if (membership(id)) {
		return thread;
	}
	return ((thread.kind === 'record') && !recordDeleted(thread)) ? thread : null;
}

/** A thread in the answer's shape. */
function threadJson(thread) {
	const mine = membership(thread.id);
	let name = thread.title;
	if (thread.kind === 'direct') {
		const otherId = server.members.find((m) => (m.threadId === thread.id) && (m.userId !== ME.id))?.userId;
		name = server.users.some((u) => u.id === otherId) ? nameOf(otherId) : DIRECT_FALLBACK_NAME;
	}
	else if (thread.kind === 'record') {
		name = thread.about.bizKey;
	}
	return {
		id: thread.id,
		kind: thread.kind,
		name,
		members: server.members.filter((m) => m.threadId === thread.id).length,
		member: Boolean(mine),
		owner: thread.ownerUserId === ME.id,
		unread: mine?.unread ?? 0,
		muted: mine?.muted ?? false,
		notifyAll: mine?.notifyAll ?? false,
		last: iso(thread.last),
		about: thread.about ? { ...thread.about, deleted: recordDeleted(thread) } : null
	};
}

/**
 * A message in the answer's shape: a deleted one has no text, mentions or link; the user's own has editableUntil while it
 * may change.
 */
function messageJson(message) {
	const until = message.created + EDIT_WINDOW;
	return {
		id: message.id,
		thread: message.threadId,
		author: message.author,
		text: message.deleted ? null : message.text,
		mentions: message.deleted ? [] : message.mentions,
		about: message.deleted ? null : message.about,
		created: iso(message.created),
		edited: (message.edited === null) ? null : iso(message.edited),
		deleted: message.deleted,
		editableUntil: ((message.author.id === ME.id) && !message.deleted && (Date.now() < until)) ? iso(until) : null,
		links: textLinks(message.deleted ? '' : message.text)
	};
}

/** Where the user can open each document that a record link in a text names, by "<module>.<document>" (at most 20). */
function textLinks(messageText) {
	const result = {};
	for (const [, module, document] of messageText.matchAll(/\(\?a=e&m=(\w+)&d=(\w+)&i=[\w-]{1,36}\)/g)) {
		if (Object.keys(result).length < 20) {
			result[`${module}.${document}`] = { module, document, access: accessOf(module, document) };
		}
	}
	return result;
}

/** Tells the panel that a thread changed, as the server's push would after its commit. */
function pushThread(threadId) {
	if (server.pushOnChange) {
		setTimeout(() => window.SKYVE.cockpit.changed({ type: 'c', what: 'messages', thread: threadId, spread: SPREAD }), 0);
	}
}

/**
 * A page's keyset (before, beforeId) and limit from the query, as GET notifications reads them, or null when they are
 * not valid (400).
 */
function pageOf(params, defaultLimit) {
	const beforeParameter = params.get('before')?.trim();
	const beforeId = params.get('beforeId')?.trim();
	const before = beforeParameter ? instant(beforeParameter) : null;
	const limitParameter = params.get('limit')?.trim();
	const limit = limitParameter ? limitOf(limitParameter) : defaultLimit;
	if ((beforeParameter && ((before === null) || (before < 0) || (before > latest()))) || (Boolean(beforeParameter) !== Boolean(beforeId))
		|| (beforeId && !isBizId(beforeId)) || (limit < 1)) {
		return null;
	}
	return { before: beforeParameter ? before : null, beforeId, limit };
}

/** The rows after (before, beforeId) in (time, id) descending order, at most limit, and whether there are more. */
function keyset(rows, time, page) {
	const older = rows
		.filter((row) => (page.before === null) || (time(row) < page.before) || ((time(row) === page.before) && (row.id < page.beforeId)))
		.sort((a, b) => (time(b) - time(a)) || ((b.id < a.id) ? -1 : Number(b.id > a.id)));
	return { items: older.slice(0, page.limit), more: older.length > page.limit };
}

/**
 * GET threads?q=&before=&beforeId=&limit=: the user's threads, most recent message first; threads with no message are
 * left out, except channels; q matches the name, case-insensitively.
 */
function threads(params) {
	const page = pageOf(params, DEFAULT_LIMIT);
	if (!page) {
		return refuse(400, TEXT.badPage);
	}
	const search = params.get('q')?.trim().toLowerCase() ?? '';
	const mine = server.threads
		.filter((t) => membership(t.id) && ((t.kind === 'channel') || server.messages.some((m) => m.threadId === t.id)))
		.map((t) => ({ thread: t, json: threadJson(t) }))
		.filter(({ json }) => !search || json.name.toLowerCase().includes(search));
	const answer = keyset(mine.map(({ thread, json }) => ({ id: thread.id, last: thread.last, json })), (row) => row.last, page);
	return answer200({ items: answer.items.map((row) => row.json), more: answer.more });
}

/** A 200 answer. */
function answer200(body) {
	return answer(200, body);
}

/** GET threads/record?module=&document=&bizId=: the record's thread, or {thread: null}; 404 for a record not readable. */
function recordThread(params) {
	const about = aboutOf({ module: params.get('module'), document: params.get('document'), bizId: params.get('bizId') });
	if (!about) {
		return refuse(400, TEXT.badRequest);
	}
	if (!server.records.has(recordKeyOf(about))) {
		return refuse(404, TEXT.noSuchThread);
	}
	const thread = server.threads.find((t) => t.about && (recordKeyOf(t.about) === recordKeyOf(about)));
	return answer200({ thread: thread ? threadJson(thread) : null });
}

/** GET threads/{id}/messages?before=&beforeId=&limit=: a page of messages, newest first. Pure: it marks nothing read. */
function threadMessages(id, params) {
	const thread = readable(id);
	if (!thread) {
		return refuse(404, TEXT.noSuchThread);
	}
	const page = pageOf(params, MESSAGE_PAGE);
	if (!page) {
		return refuse(400, TEXT.badPage);
	}
	const answer = keyset(server.messages.filter((m) => m.threadId === id), (m) => m.created, page);
	const lastRead = membership(id)?.lastRead;
	return answer200({ items: answer.items.map(messageJson), more: answer.more, readUpTo: lastRead ? iso(lastRead) : null });
}

/** POST threads/{id}/read: the member's last read time is now, the counter 0, and the thread's notifications read. */
function readThread(id) {
	if (!readable(id)) {
		return refuse(404, TEXT.noSuchThread);
	}
	const mine = membership(id);
	if (mine) {
		mine.lastRead = second(Date.now());
		mine.unread = 0;
		server.notifications.filter((n) => n.link?.thread === id).forEach((n) => {
			n.read ??= iso(Date.now());
		});
		pushThread(id);
		push();
	}
	return answer200({});
}

/** Whether a user is in the directory (an eligible recipient). */
function eligible(userId) {
	return server.users.some((u) => u.id === userId);
}

/** Adds a member to a thread, as read up to now, or as having read nothing when lastRead is null. */
function addMember(threadId, userId, lastRead = second(Date.now())) {
	if (!membership(threadId, userId)) {
		server.members.push({ threadId, userId, lastRead, unread: 0, muted: false, notifyAll: false });
	}
}

/** Makes a thread. */
function newThread(fields) {
	const now = second(Date.now());
	const thread = { id: `t${server.nextId++}`, title: null, ownerUserId: null, about: null, created: now, last: now, ...fields };
	server.threads.push(thread);
	return thread;
}

/**
 * POST threads: {kind: "direct", user} answers the direct thread with the user (made if there is none);
 * {kind: "channel", title, members} makes a channel the user owns. Answers the thread.
 */
function createThread(body) {
	if (body?.kind === 'direct') {
		if (!eligible(body.user)) {
			return refuse(400, TEXT.cannotAdd);
		}
		let thread = server.threads.find((t) => (t.kind === 'direct') && membership(t.id) && membership(t.id, body.user));
		if (!thread) {
			thread = newThread({ kind: 'direct' });
			addMember(thread.id, ME.id);
			addMember(thread.id, body.user);
		}
		return answer200(threadJson(thread));
	}
	if (body?.kind === 'channel') {
		const title = text(body.title);
		const ids = Array.isArray(body.members) ? [...new Set(body.members)] : null;
		if (!title || (title.length > MAX_TITLE)) {
			return refuse(400, TEXT.channelTitle);
		}
		if (!ids?.every(eligible)) {
			return refuse(400, TEXT.cannotAdd);
		}
		if ((ids.length + 1) > MAX_CHANNEL_MEMBERS) {
			return refuse(409, TEXT.channelFull);
		}
		const thread = newThread({ kind: 'channel', title, ownerUserId: ME.id });
		[ME.id, ...ids].forEach((userId) => addMember(thread.id, userId));
		return answer200(threadJson(thread));
	}
	return refuse(400, TEXT.badRequest);
}

/** Why a mention of a user in a thread (or of a record) is dropped, or null when it stands. */
function mentionRefusal(userId, thread) {
	const user = server.users.find((u) => u.id === userId);
	if (!user) {
		return 'ineligible';
	}
	if (thread.kind === 'direct') {
		return 'direct';
	}
	if ((thread.kind === 'channel') && !membership(thread.id, userId)) {
		return 'not_member';
	}
	return ((thread.kind === 'record') && !user.readsRecords) ? 'cannot_read' : null;
}

/**
 * POST messages: {thread} or {about} (exactly one), text, mentions and link. Answers {message, thread, dropped}.
 * The first post about a record makes its thread. The author's last read is the message's time; every other member's
 * counter goes up by one.
 */
function postMessage(body) {
	const hasThread = Boolean(body?.thread);
	const about = body?.about ? aboutOf(body.about) : null;
	if (!body || (hasThread === Boolean(body.about)) || (body.about && !about)) {
		return refuse(400, TEXT.oneTarget);
	}
	const messageText = (typeof body.text === 'string') ? body.text : '';
	if (!messageText.trim()) {
		return refuse(400, TEXT.messageBlank);
	}
	if (messageText.length > MAX_TEXT) {
		return refuse(400, TEXT.messageTooLong);
	}
	let thread;
	if (hasThread) {
		thread = readable(body.thread);
	}
	else if (server.records.has(recordKeyOf(about))) {
		const bizKey = server.records.get(recordKeyOf(about));
		thread = server.threads.find((t) => t.about && (recordKeyOf(t.about) === recordKeyOf(about)))
			?? newThread({ kind: 'record', about: { module: about.module, document: about.document, bizId: about.bizId, bizKey } });
	}
	if (!thread) {
		return refuse(404, TEXT.noSuchThread);
	}
	return answer200(addMessage(thread, ME, messageText, Array.isArray(body.mentions) ? body.mentions : [], body.link ? aboutOf(body.link) : null));
}

/**
 * Adds a message by an author to a thread, judging its mentions, and answers {message, thread, dropped}.
 */
function addMessage(thread, author, messageText, mentionIds, link) {
	const dropped = [];
	const mentions = [];
	// a mention of the author is ignored: neither kept nor dropped
	for (const userId of new Set(mentionIds.filter((userId) => userId !== author.id))) {
		const reason = (mentions.length >= MAX_MENTIONS) ? 'limit' : mentionRefusal(userId, thread);
		if (reason) {
			// the name only of a person the user may choose (one in the directory)
			dropped.push({ id: userId, name: eligible(userId) ? nameOf(userId) : null, reason });
		}
		else {
			mentions.push({ id: userId, name: nameOf(userId) });
		}
	}
	const created = second(Date.now());
	const message = {
		id: `m${server.nextId++}`, threadId: thread.id, author: { id: author.id, name: author.name }, text: messageText, mentions,
		about: (link && server.records.has(recordKeyOf(link))) ? { module: link.module, document: link.document, bizId: link.bizId, bizKey: server.records.get(recordKeyOf(link)) } : null,
		created, edited: null, deleted: false
	};
	server.messages.push(message);
	thread.last = created;
	if (thread.kind === 'record') {
		// the author has read up to the message; a person mentioned in has read nothing (it is unread for them)
		addMember(thread.id, author.id);
		mentions.forEach((m) => addMember(thread.id, m.id, null));
	}
	server.members.filter((m) => (m.threadId === thread.id) && (m.userId !== author.id)).forEach((m) => {
		m.unread++;
	});
	const own = membership(thread.id, author.id);
	if (own) {
		own.lastRead = created;
		own.unread = 0;
	}
	pushThread(thread.id);
	return { message: messageJson(message), thread: threadJson(thread), dropped };
}

/**
 * The user's own message with the id, or the refusal: 404 for none they can read, 403 for another's.
 */
function ownMessage(id) {
	const message = server.messages.find((m) => m.id === id);
	if (!message || !readable(message.threadId)) {
		return { refused: refuse(404, TEXT.noSuchMessage) };
	}
	return (message.author.id === ME.id) ? { message } : { refused: refuse(403, TEXT.notAuthor) };
}

/** Whether a message's window, inside which it can be edited and a delete removes it, is still open. */
function inWindow(message) {
	return Date.now() < (message.created + EDIT_WINDOW);
}

/**
 * POST messages/{id}/edit {text}: replaces the text, inside the window only (409 after it); a hidden message is 404.
 * Answers the message.
 */
function editMessage(id, body) {
	const { message, refused } = ownMessage(id);
	if (refused) {
		return refused;
	}
	if (message.deleted) {
		return refuse(404, TEXT.noSuchMessage);
	}
	if (!inWindow(message)) {
		return refuse(409, TEXT.windowClosed);
	}
	const messageText = (typeof body?.text === 'string') ? body.text : '';
	if (!messageText.trim()) {
		return refuse(400, TEXT.messageBlank);
	}
	if (messageText.length > MAX_TEXT) {
		return refuse(400, TEXT.messageTooLong);
	}
	message.text = messageText;
	message.edited = second(Date.now());
	pushThread(message.threadId);
	return answer200(messageJson(message));
}

/**
 * POST messages/{id}/delete, never refused for the window: inside it the message is removed, after it it is
 * kept and reads as deleted. Either way it leaves the counters of those who had not read it (read at or before its
 * time: times are whole seconds). A message hidden already changes nothing more: {} and no push.
 */
function deleteMessage(id) {
	const { message, refused } = ownMessage(id);
	if (refused) {
		return refused;
	}
	if (message.deleted) {
		return answer200({});
	}
	if (inWindow(message)) {
		server.messages = server.messages.filter((m) => m.id !== id);
	}
	else {
		message.deleted = true;
	}
	server.members.filter((m) => (m.threadId === message.threadId) && (m.userId !== ME.id) && (m.unread > 0) && ((m.lastRead ?? 0) <= message.created)).forEach((m) => {
		m.unread--;
	});
	pushThread(message.threadId);
	return answer200({});
}

/** The user's membership of a thread they can read, or the refusal (404). */
function memberOf(id) {
	const mine = readable(id) ? membership(id) : null;
	return mine ? { mine } : { refused: refuse(404, TEXT.noSuchThread) };
}

/**
 * POST threads/{id}/settings {muted?, notifyAll?}: a body that is not an object, or a muted or notifyAll that is not a
 * boolean, is 400; other keys are ignored; neither value changes nothing ({} and no push).
 */
function settings(id, body) {
	const { mine, refused } = memberOf(id);
	if (refused) {
		return refused;
	}
	const given = body ? ['muted', 'notifyAll'].filter((key) => body[key] !== undefined) : [];
	if (!body || given.some((key) => typeof body[key] !== 'boolean')) {
		return refuse(400, TEXT.badRequest);
	}
	if (!given.length) {
		return answer200({});
	}
	given.forEach((key) => {
		mine[key] = body[key];
	});
	pushThread(id);
	return answer200({});
}

/** POST threads/{id}/join: follows a record thread the user can read. */
function joinThread(id) {
	const thread = readable(id);
	if (!thread) {
		return refuse(404, TEXT.noSuchThread);
	}
	if (thread.kind !== 'record') {
		return refuse(400, TEXT.badRequest);
	}
	addMember(id, ME.id);
	pushThread(id);
	return answer200({});
}

/** POST threads/{id}/leave: refused for a direct thread (400) and for a channel's owner (409). */
function leaveThread(id) {
	const { refused } = memberOf(id);
	if (refused) {
		return refused;
	}
	const thread = server.threads.find((t) => t.id === id);
	if (thread.kind === 'direct') {
		return refuse(400, TEXT.badRequest);
	}
	if (thread.ownerUserId === ME.id) {
		return refuse(409, TEXT.ownerCannotLeave);
	}
	server.members = server.members.filter((m) => !((m.threadId === id) && (m.userId === ME.id)));
	server.notifications = server.notifications.filter((n) => n.link?.thread !== id);
	pushThread(id);
	return answer200({});
}

/** GET threads/{id}/members: by name. */
function members(id) {
	const thread = readable(id);
	if (!thread) {
		return refuse(404, TEXT.noSuchThread);
	}
	const items = server.members.filter((m) => m.threadId === id)
		.map((m) => ({ id: m.userId, name: nameOf(m.userId), owner: m.userId === thread.ownerUserId }))
		.sort((a, b) => a.name.localeCompare(b.name));
	return answer200({ items });
}

/** The channel the user owns with the id, or the refusal: 404 for no access, 403 for a member who is not its owner. */
function owned(id) {
	const { refused } = memberOf(id);
	if (refused) {
		return { refused };
	}
	const thread = server.threads.find((t) => t.id === id);
	return ((thread.kind === 'channel') && (thread.ownerUserId === ME.id)) ? { thread } : { refused: refuse(403, TEXT.notOwner) };
}

/** POST threads/{id}/members {add, remove}: the owner of a channel only; the owner cannot remove themselves. */
function changeMembers(id, body) {
	const { refused } = owned(id);
	if (refused) {
		return refused;
	}
	const add = Array.isArray(body?.add) ? body.add : [];
	const remove = Array.isArray(body?.remove) ? body.remove : [];
	if (!add.every(eligible)) {
		return refuse(400, TEXT.cannotAdd);
	}
	if (remove.includes(ME.id)) {
		return refuse(409, TEXT.ownerCannotLeave);
	}
	const count = new Set([...server.members.filter((m) => m.threadId === id).map((m) => m.userId), ...add].filter((u) => !remove.includes(u))).size;
	if (count > MAX_CHANNEL_MEMBERS) {
		return refuse(409, TEXT.channelFull);
	}
	add.forEach((userId) => addMember(id, userId));
	server.members = server.members.filter((m) => !((m.threadId === id) && remove.includes(m.userId)));
	pushThread(id);
	return answer200({});
}

/** POST threads/{id}/owner {user}: hands the channel to another member; the owner only. */
function handOver(id, body) {
	const { thread, refused } = owned(id);
	if (refused) {
		return refused;
	}
	if (!body?.user || !membership(id, body.user)) {
		return refuse(400, TEXT.cannotAdd);
	}
	thread.ownerUserId = body.user;
	pushThread(id);
	return answer200({});
}

/**
 * GET users?q=&thread= (or &module=&document=&bizId=): the first 8 of the directory by name whose name or user name
 * holds q, judged against the context: in a channel a non-member cannot be mentioned (not_member), in a record's
 * thread, or a record with none, a person who cannot read records (cannot_read), and in a direct thread no one (a
 * mention adds no one there: canMention false, reason null).
 */
function users(params) {
	const search = params.get('q')?.trim().toLowerCase();
	let kind = null;
	let threadId = null;
	if (params.get('thread')) {
		const thread = readable(params.get('thread'));
		if (!thread) {
			return refuse(404, TEXT.noSuchThread);
		}
		kind = thread.kind;
		threadId = thread.id;
	}
	else if (params.get('module')) {
		kind = 'record';
	}
	const found = search ? server.users.filter((u) => u.name.toLowerCase().includes(search) || u.userName.includes(search)) : [];
	const items = found.toSorted((a, b) => a.name.localeCompare(b.name)).slice(0, DIRECTORY_SIZE).map((u) => {
		let reason = null;
		if (kind === 'direct') {
			return { id: u.id, name: u.name, canMention: false, reason: null };
		}
		if ((kind === 'channel') && !membership(threadId, u.id)) {
			reason = 'not_member';
		}
		else if ((kind === 'record') && !u.readsRecords) {
			reason = 'cannot_read';
		}
		return { id: u.id, name: u.name, canMention: reason === null, reason };
	});
	return answer200({ items });
}

/** POST preferences {digest}: a boolean. */
function setPreferences(body) {
	if (typeof body?.digest !== 'boolean') {
		return refuse(400, TEXT.badRequest);
	}
	server.digest = body.digest;
	return answer200({ digest: server.digest });
}

/** The messages calls, as [method, path pattern, handler(match, params, body text)]. */
const MESSAGE_ROUTES = [
	['GET', /^threads$/, (match, params) => threads(params)],
	['GET', /^threads\/record$/, (match, params) => recordThread(params)],
	['POST', /^threads$/, (match, params, body) => createThread(parse(body))],
	['GET', /^threads\/([^/]+)$/, (match) => {
		const thread = readable(decodeURIComponent(match[1]));
		return thread ? answer200(threadJson(thread)) : refuse(404, TEXT.noSuchThread);
	}],
	['GET', /^threads\/([^/]+)\/messages$/, (match, params) => threadMessages(decodeURIComponent(match[1]), params)],
	['POST', /^threads\/([^/]+)\/read$/, (match) => readThread(decodeURIComponent(match[1]))],
	['POST', /^threads\/([^/]+)\/settings$/, (match, params, body) => settings(decodeURIComponent(match[1]), parse(body))],
	['POST', /^threads\/([^/]+)\/join$/, (match) => joinThread(decodeURIComponent(match[1]))],
	['POST', /^threads\/([^/]+)\/leave$/, (match) => leaveThread(decodeURIComponent(match[1]))],
	['GET', /^threads\/([^/]+)\/members$/, (match) => members(decodeURIComponent(match[1]))],
	['POST', /^threads\/([^/]+)\/members$/, (match, params, body) => changeMembers(decodeURIComponent(match[1]), parse(body))],
	['POST', /^threads\/([^/]+)\/owner$/, (match, params, body) => handOver(decodeURIComponent(match[1]), parse(body))],
	['POST', /^messages$/, (match, params, body) => postMessage(parse(body))],
	['POST', /^messages\/([^/]+)\/edit$/, (match, params, body) => editMessage(decodeURIComponent(match[1]), parse(body))],
	['POST', /^messages\/([^/]+)\/delete$/, (match) => deleteMessage(decodeURIComponent(match[1]))],
	['GET', /^users$/, (match, params) => users(params)],
	['GET', /^preferences$/, () => answer200({ digest: server.digest })],
	['POST', /^preferences$/, (match, params, body) => setPreferences(parse(body))]
];
ROUTES.push(...MESSAGE_ROUTES);

/** The renderer's fixtures: each must show as text, with only the subset's emphasis, code and links. */
const FIXTURES = [
	'**Bold**, *italic*, _also italic_, and **bold with *italic* inside**; snake_case_names stay as they are.',
	'<script>alert("not run")</script> and a bare <b>tag</b> show as typed.',
	'Links: [the docs](https://skyve.org), https://example.com/a?b=c, and [the timesheet](?a=e&m=time&d=Timesheet&i=ts1).',
	'Records: [the release tag](?a=e&m=admin&d=Tag&i=t1) and [the payroll](?a=e&m=payroll&d=Payroll&i=p1).',
	'Refused: [click me](javascript:alert(1)), [data](data:text/html,<b>x</b>) and [vbscript](vbscript:msgbox) stay as text.',
	'A list:\n- one with `code`\n- two with **bold**\n\n1. first\n2. second',
	'&lt;b&gt; and &amp; show as typed, not as markup.'
];

/**
 * Seeds the directory and the threads: a direct thread with two unread, a channel the user owns holding the
 * renderer's fixtures, messages that link to a tag (which opens elsewhere) and to a payroll (which opens nowhere), and an
 * editable message of theirs, the dev page's record thread, a deleted record's thread, a
 * long channel over three days (for paging, with ties across a page's end), a muted channel, an empty channel, and
 * enough other channels to page the list.
 */
function seedMessages() {
	const people = [['u2', 'Priya Shah', true], ['u3', 'Tom Chen', true], ['u4', 'Ana Silva', true], ['u5', 'Lee Wong', true],
		['u6', 'Sam Taylor', false], ['u7', 'Grace Hopper', true], ['u8', 'Alan Turing', true], ['u9', 'Ada Byron', true],
		['u10', 'Linus Park', true], ['u11', 'Maria Gomez', true]];
	server.users = people.map(([id, name, readsRecords]) => ({ id, name, userName: name.toLowerCase().replace(' ', '.'), readsRecords }));
	// one clock for the whole seed, so that messages seeded at one time share it to the second
	const base = Date.now();
	const at = (minutesAgo) => second(base - (minutesAgo * MINUTE));
	const say = (thread, author, minutesAgo, messageText, extra = {}) => {
		const created = at(minutesAgo);
		server.messages.push({ id: `m${server.nextId++}`, threadId: thread.id, author: { id: author, name: nameOf(author) }, text: messageText,
			mentions: [], about: null, created, edited: null, deleted: false, ...extra });
		thread.last = Math.max(thread.last, created);
	};
	const thread = (fields, memberIds, readMinutesAgo = 0) => {
		const made = newThread({ created: at(10000), last: at(10000), ...fields });
		memberIds.forEach((userId) => server.members.push({ threadId: made.id, userId, lastRead: at(readMinutesAgo), unread: 0, muted: false, notifyAll: false }));
		return made;
	};
	const unread = (made, count) => {
		membership(made.id).unread = count;
	};

	const direct = thread({ kind: 'direct' }, [ME.id, 'u2'], 30);
	say(direct, 'u2', 50, 'Morning! Did the timesheets go through?');
	say(direct, ME.id, 45, 'Yes, all but one.');
	say(direct, 'u2', 20, 'Thanks. Which one is missing?');
	say(direct, 'u2', 19, 'Never mind, found it.');
	unread(direct, 2);

	const channel = thread({ kind: 'channel', title: 'Release planning', ownerUserId: ME.id }, [ME.id, 'u2', 'u3'], 8);
	FIXTURES.forEach((fixture, i) => say(channel, (i % 2) ? 'u3' : 'u2', 60 - (i * 2), fixture));
	say(channel, ME.id, 20, 'Shall we ship on Friday?', { edited: at(19), about: { module: 'admin', document: 'Tag', bizId: 't1', bizKey: 'Release 12' } });
	say(channel, 'u2', 6, 'Friday works for me. @Mike Sands can you check the notes?', { mentions: [{ id: ME.id, name: ME.name }] });
	say(channel, ME.id, 3, 'I will look this afternoon.', { about: { module: 'payroll', document: 'Payroll', bizId: 'p1', bizKey: 'November payroll' } });
	say(channel, 'u3', 2, 'This one was deleted.', { deleted: true });
	unread(channel, 1);

	const record = thread({ kind: 'record', about: { module: 'time', document: 'Timesheet', bizId: 'ts1', bizKey: 'Week ending 22 Nov' } }, [ME.id, 'u3'], 120);
	say(record, 'u3', 200, 'The Tuesday hours look high.', { about: { module: 'time', document: 'Timesheet', bizId: 'ts1', bizKey: 'Week ending 22 Nov' } });
	say(record, ME.id, 190, 'Overtime for the release; approved.');

	const gone = thread({ kind: 'record', about: { module: 'time', document: 'Timesheet', bizId: 'ts0', bizKey: 'Week ending 15 Nov' } }, [ME.id], 4000);
	say(gone, ME.id, 4100, 'Archived after the audit.');

	const long = thread({ kind: 'channel', title: 'Long thread', ownerUserId: 'u3' }, [ME.id, 'u3', 'u4'], 2000);
	for (let i = 0; i < 75; i++) {
		// three days back, and five messages at one second across the first page's end (the 29th to the 33rd newest)
		const minutesAgo = ((i >= 28) && (i <= 32)) ? 28 * 40 : (i * 40) + 5;
		say(long, ['u3', 'u4', ME.id][i % 3], minutesAgo, `Message ${75 - i} of the long thread`);
	}
	unread(long, 4);

	const muted = thread({ kind: 'channel', title: 'Muted channel', ownerUserId: 'u4' }, [ME.id, 'u4'], 300);
	say(muted, 'u4', 100, 'Lunch orders, anyone?');
	unread(muted, 3);
	membership(muted.id).muted = true;

	thread({ kind: 'channel', title: 'Empty channel', ownerUserId: ME.id }, [ME.id, 'u5']);

	for (let i = 1; i <= 16; i++) {
		const team = thread({ kind: 'channel', title: `Team ${i}`, ownerUserId: 'u5' }, [ME.id, 'u5'], 9000);
		say(team, 'u5', 6000 + (i * 60), `Weekly notes for team ${i}`);
	}
}

/*
 * Inbox, for the one user signed in (ME): the providers' items, as CockpitServlet answers GET inbox and GET
 * inbox/items.
 */
/** The furthest offset a client may ask for. */
const MAX_INBOX_OFFSET = 1000;

/** The sum of the counts of the providers that do not fail. */
function inboxTotal() {
	return server.providers.filter((p) => !p.fails).reduce((sum, p) => sum + p.items.length, 0);
}

/**
 * Works out the inbox count, and caches it only when no provider failed (so a recovered provider is counted at the
 * next call), as the server does: answers the count.
 */
function cacheInboxCount() {
	const total = inboxTotal();
	server.inboxCount = server.providers.some((p) => p.fails) ? null : total;
	return total;
}

/**
 * A link as the server answers it, with its href and access from the parts given: a record's edit view (document and
 * bizId), a document's list, by its default query (document, and defaultQuery when the module names one for the
 * document, as admin does qContacts for Contact; else the document's own name, as for the query the server makes) or a
 * query's list (query).
 */
function inboxLink(module, { document = null, query = null, bizId = null, defaultQuery = null }) {
	const q = encodeURIComponent;
	const listQuery = (document && !bizId) ? (defaultQuery ?? document) : null;
	const href = bizId ? `?a=e&m=${q(module)}&d=${q(document)}&i=${q(bizId)}` : `?a=l&m=${q(module)}&q=${q(query ?? listQuery)}`;
	return { module, document, query, bizId, defaultQuery: listQuery, href, access: accessOf(module, query ?? document) };
}

/**
 * An item as the server answers it, due minutes from now (null for none).
 */
function inboxItem(id, title, subtitle, dueMinutes, link) {
	return { id, title, subtitle, due: (dueMinutes === null) ? null : iso(Date.now() + (dueMinutes * MINUTE)), link };
}

/**
 * Adds n items to the end of a provider's list (by name), each linking to a timesheet.
 */
function addInboxItems(name, n) {
	const provider = server.providers.find((p) => p.name === name);
	const from = provider.items.length + 1;
	for (let i = from; i < from + n; i++) {
		provider.items.push(inboxItem(`ts-item-${server.nextId++}`, `Timesheet ${i} to approve`, `Week ${i}`, (i * 60) + 30,
			inboxLink('time', { document: 'Timesheet', bizId: `ts${i}` })));
	}
}

/**
 * Seeds three providers: "Timesheets to approve" with 25 items (the first three overdue, the second's title holding
 * markup, a record link, a document's list, a query's list, which opens elsewhere, one with no link and one whose link
 * opens nowhere among them), "Purchase orders" with 3 and "Flow tasks", which fails.
 */
function seedInbox() {
	server.providers = [
		{ name: 'Timesheets to approve', title: 'Timesheets to approve', items: [], fails: false },
		{ name: 'Purchase orders', title: 'Purchase orders', items: [], fails: false },
		{ name: 'Flow tasks', title: 'Flow tasks', items: [], fails: true }
	];
	addInboxItems('Timesheets to approve', 25);
	const timesheets = server.providers[0].items;
	timesheets[0] = inboxItem('ts-overdue-1', 'Timesheet for Priya Shah', 'Week ending 15 Nov', -3 * 24 * 60,
		inboxLink('time', { document: 'Timesheet', bizId: 'ts1' }));
	timesheets[1] = inboxItem('ts-markup', '<img src=x onerror="window.devInboxXss = 1"> **bold** <b>tag</b>', 'Shown as typed', -90,
		inboxLink('admin', { document: 'Contact', defaultQuery: 'qContacts' }));
	timesheets[2] = inboxItem('ts-overdue-3', 'All the timesheets waiting', 'The Tags query', -5,
		inboxLink('admin', { query: 'qTags' }));
	timesheets[3] = inboxItem('ts-no-link', 'A timesheet with no link', 'Its link did not check out', 45, null);
	timesheets[4] = inboxItem('ts-no-due', 'A timesheet with no due time', null, null, inboxLink('time', { document: 'Timesheet', bizId: 'ts5' }));
	timesheets[6] = inboxItem('ts-nowhere', 'A payroll to check', 'November', 50, inboxLink('payroll', { document: 'Payroll', bizId: 'p1' }));
	server.providers[1].items = [1, 2, 3].map((i) => inboxItem(`po${i}`, `Purchase order PO-10${i}`, 'Waiting for approval', (i * 24 * 60),
		inboxLink('admin', { document: 'Contact', bizId: `c${i}` })));
}

/**
 * The offset of a page: the parameter, a whole number from 0 to 1,000; 0 when there is none; -1 when it is not one.
 */
function offsetOf(parameter) {
	const value = parameter?.trim();
	if (!value) {
		return 0;
	}
	const number = /^[+-]?\d+$/.test(value) ? Number(value) : Number.NaN;
	return ((number >= 0) && (number <= MAX_INBOX_OFFSET)) ? number : -1;
}

/**
 * GET /cockpit/inbox/items?provider=&offset=&limit=: one page of a provider's items, asking it for one more than limit
 * to know whether there are more.
 */
function inboxItems(params) {
	const name = params.get('provider');
	const offset = offsetOf(params.get('offset'));
	const limit = limitOf(params.get('limit'));
	if (!name?.trim() || (offset < 0) || (limit < 1)) {
		return refuse(400, TEXT.badPage);
	}
	const provider = server.providers.find((p) => p.name === name);
	if (!provider) {
		return refuse(404, TEXT.noSuchInbox);
	}
	if (provider.fails) {
		return answer(200, { items: [], more: false, failed: true });
	}
	const asked = provider.items.slice(offset, offset + limit + 1);
	const shown = asked.slice(0, limit).filter((item) => item.id.trim() && (item.id.length <= BIZ_ID_LENGTH) && item.title.trim());
	return answer(200, { items: shown, more: (asked.length > limit) && (offset + limit <= MAX_INBOX_OFFSET), failed: false });
}

/** The inbox calls, as [method, path pattern, handler(match, params, body text)]. */
const INBOX_ROUTES = [
	['GET', /^inbox$/, () => {
		cacheInboxCount();
		return answer(200, { groups: server.providers.map((p) => ({ provider: p.name, title: p.title, count: p.fails ? 0 : p.items.length, failed: p.fails })) });
	}],
	['GET', /^inbox\/items$/, (match, params) => inboxItems(params)]
];
ROUTES.push(...INBOX_ROUTES);

/** The hash of the panel's texts, as the dev page's stringsUrl has it. */
const STRINGS_HASH = 'dev';

/**
 * GET /cockpit/strings?v=: the panel's texts, which a browser may keep when v is their hash, and never a CSRF token (a
 * kept one would be an old one).
 */
function strings(params) {
	const kept = (params.get('v') === STRINGS_HASH) ? 'private, max-age=31536000, immutable' : 'private,no-cache,no-store';
	return new Response(JSON.stringify({ strings: ENGLISH }), { headers: { 'Content-Type': 'application/json', 'Cache-Control': kept } });
}
ROUTES.push(['GET', /^strings$/, (match, params) => strings(params)]);

/**
 * Forgets the cached inbox count and pushes inbox, as EXT.getCockpit().inboxChanged(user) does.
 */
function inboxChanged() {
	server.inboxCount = null;
	setTimeout(() => window.SKYVE.cockpit.changed({ type: 'c', what: 'inbox', spread: SPREAD }), 0);
}

/** A user of the directory, by id. */
function user(id) {
	return server.users.find((u) => u.id === id);
}

/** The last message a user wrote in a thread. */
function lastBy(threadId, userId) {
	return server.messages.filter((m) => (m.threadId === threadId) && (m.author.id === userId)).sort((a, b) => a.created - b.created).at(-1);
}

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
	if ((method === 'GET') && (path !== 'strings')) {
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
seedMessages();
seedInbox();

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
	readElsewhere: readAll,
	/** Priya Shah posts text in a thread (by id), as another user would, and the thread is pushed. Answers the message. */
	say(threadId, messageText) {
		return addMessage(server.threads.find((t) => t.id === threadId), user('u2'), messageText, [], null).message;
	},
	/** Priya Shah edits her last message in a thread, and the thread is pushed. */
	editLast(threadId, messageText) {
		const message = lastBy(threadId, 'u2');
		Object.assign(message, { text: messageText, edited: second(Date.now()) });
		pushThread(threadId);
	},
	/** Priya Shah deletes her last message in a thread (inside its window), and the thread is pushed. */
	deleteLast(threadId) {
		const message = lastBy(threadId, 'u2');
		server.messages = server.messages.filter((m) => m !== message);
		pushThread(threadId);
	},
	/**
	 * Adds an unread message or mention notification (kind) for a thread, from Priya Shah, as posting does for the
	 * people it notifies, and pushes activity. Counted in messages, not activity.
	 */
	notifyMessage(threadId, kind = 'mention') {
		const thread = server.threads.find((t) => t.id === threadId);
		const n = notification(0, 0, false);
		Object.assign(n, { kind, title: threadJson(thread).name, text: server.messages.findLast((m) => m.threadId === threadId)?.text?.slice(0, 300) ?? null,
			link: { thread: threadId }, from: { id: 'u2', name: 'Priya Shah' } });
		server.notifications.push(n);
		push();
		return n;
	},
	/** A new purchase order arrives at the top of its provider's list, and inboxChanged pushes inbox. */
	inboxArrives() {
		const order = inboxItem(`po${server.nextId++}`, `Purchase order PO-${server.nextId}`, 'Just arrived', 24 * 60,
			inboxLink('admin', { document: 'Contact', bizId: 'c9' }));
		server.providers.find((p) => p.name === 'Purchase orders')?.items.unshift(order);
		inboxChanged();
		return order;
	},
	/** Makes a provider (by name) fail from now on, with no push, as a provider whose database has gone would. */
	failProvider(name) {
		server.providers.find((p) => p.name === name).fails = true;
	},
	/** Removes a provider (by name) from the registry, with no push, as removeInboxProvider does. */
	removeProvider(name) {
		server.providers = server.providers.filter((p) => p.name !== name);
		server.inboxCount = null;
	},
	/** Adds n items (30 unless given) to "Timesheets to approve", and inboxChanged pushes inbox. */
	addInboxItems(n = 30) {
		addInboxItems('Timesheets to approve', n);
		inboxChanged();
	},
	/**
	 * Blanks the titles of the 6th and 9th of "Timesheets to approve", which the server then drops from their page (a
	 * short first page that still has more), and inboxChanged pushes inbox.
	 */
	blankItems() {
		const items = server.providers.find((p) => p.name === 'Timesheets to approve').items;
		items[5].title = ' ';
		items[8].title = '';
		inboxChanged();
	},
	/** Empties every provider (and makes none fail), and inboxChanged pushes inbox. */
	emptyInbox() {
		for (const provider of server.providers) {
			Object.assign(provider, { items: [], fails: false });
		}
		inboxChanged();
	},
	/** Seeds the providers again, and inboxChanged pushes inbox. */
	reseedInbox() {
		seedInbox();
		inboxChanged();
	}
};
