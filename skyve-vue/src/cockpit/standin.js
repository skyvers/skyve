/**
 * A stand-in for Skyve's /cockpit server, for the dev page only (dev.html): it answers the panel's calls from memory,
 * in the plan's JSON shapes, by replacing window.fetch for paths under /cockpit/. Never imported by the entry.
 *
 * window.cockpitStandIn exposes its data and switches to the dev page and the browser checks. With ?ties in the page's
 * URL, the 19th to 22nd newest notifications share one created time (across the first page's end); with ?hold, GETs
 * are not answered until cockpitStandIn.release(); with ?notoken, no answer carries a CSRF token.
 *
 * What it assumes of the real server, which CockpitServlet (S6) must match:
 * - Every answer, errors included, carries the session's CSRF token in an X-CSRF-TOKEN header (plan "CSRF: how the
 *   cockpit uses Skyve's token"). A POST whose X-CSRF-TOKEN header is missing or not the session's token is refused
 *   with 403 {"error"}, before anything else, and the user stays signed in.
 * - GET counts answers {activity, messages, inbox}, all numbers, never an empty body.
 * - GET notifications?limit=n answers {items, more}: newest first, at most n, more a boolean. With before=<ISO time>,
 *   only those created at or before it (inclusive), so equal created times across a page's end are not skipped.
 *   Assumed, not a plan rule: equal times keep one order from call to call (here by id).
 * - GET reminders answers {items}: the reminders not fired yet, due first (plan decision 54).
 * - A notification's link, from and read, and a reminder's about and fired, are null when absent (not missing);
 *   an about's bizKey may be null. Times are ISO timestamps in UTC (ending Z).
 * - POST bodies: {} to notifications/{id}/read, notifications/read and reminders/{id}/delete; {due, text, about} to
 *   reminders, plus id to update, about being null or the {module, document, bizId, bizKey} the reminder came with.
 * - POST notifications/{id}/remind with {due} (an ISO time) answers the new reminder {id, due, text, about, fired}
 *   (plan decision 54): made from the notification, its title as the text and its link plus its text (as bizKey) as
 *   the about, or null for a notification with no link; the notification is marked read, and activity is pushed to
 *   the user after the commit. It may be done again from the same notification, read or not. Refused with a 4xx
 *   {"error"}: a missing or unparsable due (400), a due in the past (400, though the panel refuses one first), a
 *   notification of another kind than "reminder" (400), and an unknown notification or another user's (404, the
 *   same answer, so it does not reveal that one exists). The panel prefers the answered reminder, but takes any 2xx
 *   as done (the server has acted) and then fetches the reminders.
 * - Any 2xx answer to a POST is success, with an empty body (as here for notifications/read) or any JSON with no error.
 * - A failure answers {"error": "a message for the user"} with a 4xx or 5xx status; the message is shown as it is.
 */
const MINUTE = 60000;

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
	/** Every call made: {method, path, body, keepalive, csrf} (csrf: the X-CSRF-TOKEN sent, or null). */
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
	const created = new Date(Date.now() - (minutesAgo * MINUTE)).toISOString();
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
	const at = (minutes) => new Date(Date.now() + (minutes * MINUTE)).toISOString();
	server.reminders.push(
		{ id: `r${server.nextId++}`, due: at(90), text: 'Chase the invoice', about: { module: 'admin', document: 'Contact', bizId: 'c1', bizKey: 'INV-2291' }, fired: null },
		{ id: `r${server.nextId++}`, due: at(-3), text: 'Call the bank', about: null, fired: null },
		{ id: `r${server.nextId++}`, due: at(-120), text: 'Submit the timesheet', about: null, fired: at(-119) }
	);
}

/**
 * A JSON answer.
 */
function answer(status, body) {
	const headers = { 'Content-Type': 'application/json' };
	if (server.sendToken) {
		headers['X-CSRF-TOKEN'] = server.token;
	}
	return new Response((body === undefined) ? null : JSON.stringify(body), { status, headers });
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
 * GET /cockpit/notifications?before=&limit=: newest first, created at or before before, at most limit.
 */
function notifications(params) {
	const before = params.get('before');
	const limit = Math.min(Number.parseInt(params.get('limit'), 10) || 20, 100);
	const older = server.notifications
		.filter((n) => !before || (n.created <= before))
		.sort((a, b) => b.created.localeCompare(a.created) || a.id.localeCompare(b.id));
	return { items: older.slice(0, limit), more: older.length > limit };
}

/**
 * POST /cockpit/reminders: creates a reminder, or updates the one with the id given.
 */
function saveReminder(body) {
	if (!body?.due || !body.text) {
		return answer(400, { error: 'A reminder needs a due time and text.' });
	}
	let reminder = body.id ? server.reminders.find((r) => r.id === body.id) : null;
	if (body.id && !reminder) {
		return answer(404, { error: 'That reminder no longer exists.' });
	}
	if (!reminder) {
		reminder = { id: `r${server.nextId++}`, fired: null };
		server.reminders.push(reminder);
	}
	Object.assign(reminder, { due: body.due, text: body.text, about: body.about ?? null });
	if (reminder.fired && (reminder.due > new Date().toISOString())) {
		reminder.fired = null;
	}
	push();
	return answer(200, reminder);
}

/**
 * Marks every notification read.
 */
function readAll() {
	const now = new Date().toISOString();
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
		return answer(404, { error: 'That notification no longer exists.' });
	}
	found.read ??= new Date().toISOString();
	push();
	return answer(200, {});
}

/**
 * POST /cockpit/notifications/{id}/remind: a new reminder from a fired reminder's notification, which becomes read.
 */
function remindAgain(id, body) {
	const found = server.notifications.find((n) => n.id === id);
	if (!found) {
		return answer(404, { error: 'That notification no longer exists.' });
	}
	if (found.kind !== 'reminder') {
		return answer(400, { error: 'Only a reminder can remind you again.' });
	}
	if (!body?.due || Number.isNaN(new Date(body.due).getTime())) {
		return answer(400, { error: 'A reminder needs a due time.' });
	}
	if (new Date(body.due) <= new Date()) {
		return answer(400, { error: 'A reminder must be due in the future.' });
	}
	const reminder = { id: `r${server.nextId++}`, due: body.due, text: found.title,
		about: found.link ? { ...found.link, bizKey: found.text } : null, fired: null };
	server.reminders.push(reminder);
	found.read ??= new Date().toISOString();
	push();
	return answer(200, reminder);
}

/**
 * The calls, as [method, path pattern, handler(match, params, body)].
 */
const ROUTES = [
	['GET', /^counts$/, () => answer(200, counts())],
	['GET', /^notifications$/, (match, params) => answer(200, notifications(params))],
	['POST', /^notifications\/read$/, () => {
		readAll();
		push();
		return answer(204);
	}],
	['POST', /^notifications\/([^/]+)\/read$/, (match) => readOne(decodeURIComponent(match[1]))],
	['GET', /^reminders$/, () => answer(200, { items: server.reminders.filter((r) => !r.fired).sort((a, b) => a.due.localeCompare(b.due)) })],
	['POST', /^notifications\/([^/]+)\/remind$/, (match, params, body) => remindAgain(decodeURIComponent(match[1]), body)],
	['POST', /^reminders$/, (match, params, body) => saveReminder(body)],
	['POST', /^reminders\/([^/]+)\/delete$/, (match) => {
		const id = decodeURIComponent(match[1]);
		server.reminders = server.reminders.filter((r) => r.id !== id);
		push();
		return answer(200, {});
	}]
];

/**
 * Answers one call to /cockpit/<path>.
 */
function route(method, path, params, body) {
	for (const [routeMethod, pattern, handle] of ROUTES) {
		const match = (method === routeMethod) ? pattern.exec(path) : null;
		if (match) {
			return handle(match, params, body);
		}
	}
	return answer(404, { error: `No such call: ${method} ${path}` });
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
	const body = init.body ? JSON.parse(init.body) : undefined;
	const csrf = init.headers?.['X-CSRF-TOKEN'] ?? null;
	server.requests.push({ method, path: path + url.search, body, keepalive: Boolean(init.keepalive), csrf });
	// the next call made fails, whatever calls are still being answered
	const fail = server.failNext;
	server.failNext = false;
	// answer on a later task, as a server would
	await new Promise((resolve) => setTimeout(resolve, 0));
	if ((method === 'GET') && held) {
		await held;
	}
	if ((method === 'POST') && (csrf !== server.token)) {
		return answer(403, { error: 'The security token did not match. Reload the page.' });
	}
	if (fail) {
		return answer(500, { error: 'Simulated failure from the stand-in server.' });
	}
	return route(method, path, url.searchParams, body);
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
