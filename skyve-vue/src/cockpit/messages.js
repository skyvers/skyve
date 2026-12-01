import { reactive } from 'vue';
import { state, t } from './state.js';
import { call } from './server.js';
import { attemptByUser, attemptInBackground, refresh, serial } from './attempt.js';
import { refreshCounts } from './counts.js';
import { items } from './activity.js';

/**
 * Why a person cannot be mentioned or chosen, as text: the directory's reason, "not_member" (not a member of the
 * channel) or any other (they cannot read the record).
 */
export function reasonText(reason) {
	return t((reason === 'not_member') ? 'cockpit.messages.reason.notMember' : 'cockpit.messages.reason.cannotRead');
}

/** How many threads a page of the list holds. */
const THREAD_PAGE = 20;
/** How many messages a page of a thread holds (the server's default). */
const MESSAGE_PAGE = 30;
/** The most the server answers at once (its cap on limit). */
const MAX_LIMIT = 100;
/** The longest message the server takes, in characters. */
export const MAX_TEXT = 8000;
/** From this length the composer shows how many characters are left. */
export const COUNT_FROM = 7000;
/** The start of a draft's sessionStorage key. */
const DRAFT_PREFIX = 'skyve-cockpit-draft:';

const q = encodeURIComponent;

/**
 * An open thread's data, as it is before anything has been fetched.
 */
function closedThread() {
	return {
		/** The thread (the server's thread shape), or null before it arrives and for a record's discussion not started. */
		thread: null,
		/** The messages fetched, oldest first. */
		items: [],
		/** Whether the server has older messages than those held. */
		more: false,
		/** Whether the first page has arrived (or, for a discussion not started, that there is none to fetch). */
		loaded: false,
		/** Whether an older page is being fetched. */
		loadingOlder: false,
		/**
		 * Where the user had read up to when the thread opened (the first page's readUpTo), for the "new messages" line;
		 * kept while the thread stays open, so reading it does not move the line.
		 */
		newSince: null,
		/** The mentions a post dropped (posted.dropped), by the id of the message posted. */
		notices: {}
	};
}

/**
 * The Messages tab's data. The thread shown is state.thread: null for the list, {id} for a thread, or {about} (the
 * record, {module, document, bizId, bizKey}) for a record's discussion not started yet, which becomes {about, id}
 * when its first post makes the thread.
 */
export const messages = reactive({
	/** The user's threads, most recent message first, as far as they are loaded. */
	threads: [],
	/** Whether the server has more threads than those loaded. */
	more: false,
	/** Whether the first page of threads has arrived. */
	loaded: false,
	/** Whether the first page is being fetched. */
	loading: false,
	/** Whether a further page of threads is being fetched. */
	loadingMore: false,
	/** The search box's text, sent as q. */
	q: '',
	/**
	 * "This record": {about, thread} for the record of the open edit view (thread null when it has none yet), or null
	 * when no record with a bizId is open or its thread has not been fetched.
	 */
	record: null,
	/** The open thread (see closedThread). */
	open: closedThread(),
	/** The open thread's members ({id, name, owner}), or null when they are not shown. */
	members: null,
	/** Whether the user gets the email digest (GET /cockpit/preferences), or null before it is known. */
	digest: null
});

/**
 * Orders two messages (or threads, by last) as the server pages them: by their time, then by id.
 */
function compare(a, b) {
	return (Date.parse(a.created) - Date.parse(b.created)) || ((a.id < b.id) ? -1 : Number(a.id > b.id));
}

/**
 * Merges the newest page of a thread (newest first, as the server answers it) into the messages held (oldest first),
 * by id: a message the page holds replaces the held one, one it adds joins, and a held one inside the page's time
 * range that the page no longer holds goes (an edit or a delete in the window, by someone else or in another tab).
 * Held messages older than the page stay. When the page does not overlap what is held, or is the whole thread (no
 * more), it replaces the list. Answers {items, replaced, added}: the new list, whether it was replaced (so the held
 * "more" no longer applies), and whether the page brought a message not held before.
 */
export function merge(held, page) {
	const fetched = [...page.items].reverse();
	const known = new Set(held.map((message) => message.id));
	const added = fetched.some((message) => !known.has(message.id));
	const oldest = fetched[0];
	const newestHeld = held.at(-1);
	if (!page.more || !oldest || !newestHeld || (compare(newestHeld, oldest) < 0)) {
		return { items: fetched, replaced: true, added };
	}
	return { items: [...held.filter((message) => compare(message, oldest) < 0), ...fetched], replaced: false, added };
}

/**
 * The sessionStorage key of a user's draft for a thread shown (state.thread): skyve-cockpit-draft:<user id>:<thread
 * id>, or skyve-cockpit-draft:<user id>:record:<module>.<document>.<bizId> for a record's discussion not started yet.
 * The user is in the key because sessionStorage lasts as long as the browser tab, not the sign-in: the next user
 * signed in in the same tab never sees another's draft.
 */
export function draftKey(userId, target) {
	if (target.id) {
		return `${DRAFT_PREFIX}${userId}:${target.id}`;
	}
	const { module, document, bizId } = target.about;
	return `${DRAFT_PREFIX}${userId}:record:${module}.${document}.${bizId}`;
}

/** A draft with nothing in it. */
const NO_DRAFT = Object.freeze({ text: '', chosen: [], linked: null });

/**
 * The draft kept under a key, {text, chosen, linked} (the text, the people chosen from the mention list and the record
 * @this linked; see Composer.vue), or an empty one when there is none, storage is unavailable or what is kept is not a
 * draft.
 */
export function loadDraft(key) {
	try {
		const draft = JSON.parse(window.sessionStorage.getItem(key));
		if ((typeof draft?.text === 'string') && Array.isArray(draft.chosen)) {
			return { text: draft.text, chosen: draft.chosen, linked: draft.linked ?? null };
		}
	}
	catch {
		// unavailable storage, or not a draft: none
	}
	return { ...NO_DRAFT, chosen: [] };
}

/**
 * Keeps a draft ({text, chosen, linked}) under a key, or forgets it when its text is empty; storage that is
 * unavailable or full is ignored.
 */
export function saveDraft(key, draft) {
	try {
		if (draft.text) {
			window.sessionStorage.setItem(key, JSON.stringify(draft));
		}
		else {
			window.sessionStorage.removeItem(key);
		}
	}
	catch {
		// a draft is only a convenience: the composer works without storage
	}
}

/**
 * Whether a record is one a discussion can be about: it has a bizId and is saved (the hosts send a new record's bizId
 * with persisted false).
 */
export function saved(record) {
	return Boolean(record?.bizId) && (record.persisted !== false);
}

/**
 * A thread answered (the thread shape); a TypeError (the panel's, shown as unexpected) when the answer is not one.
 */
function threadOf(path, answer) {
	if (!answer?.id) {
		throw new TypeError(`cockpit/${path}: no thread`);
	}
	return answer;
}

/**
 * The messages held (oldest first) with one more in its place by time and id, or in place of the held one with its id.
 */
function insert(held, message) {
	const others = held.filter((m) => m.id !== message.id);
	const at = others.findIndex((m) => compare(m, message) > 0);
	return (at < 0) ? [...others, message] : [...others.slice(0, at), message, ...others.slice(at)];
}

/**
 * Puts a thread's latest state into the list: in place of the one with its id, or first when toTop (it has a new
 * message), or not at all when it is not listed and not toTop.
 */
function list(thread, toTop) {
	const others = messages.threads.filter((listed) => listed.id !== thread.id);
	if (toTop) {
		messages.threads = [thread, ...others];
	}
	else if (others.length < messages.threads.length) {
		messages.threads = messages.threads.map((listed) => ((listed.id === thread.id) ? thread : listed));
	}
}

/**
 * Takes the open thread's latest state, for its header and in the list.
 */
function showOpen(thread) {
	messages.open.thread = thread;
	list(thread, false);
	if (messages.record?.thread?.id === thread.id) {
		messages.record.thread = thread;
	}
}

/** Whether the thread with this id is on screen: the panel open on the Messages tab, showing it. */
function onScreen(id) {
	return state.mounted && state.open && (state.tab === 'messages') && (state.thread?.id === id);
}

/** The start of a GET threads query for a search: q, when there is one. */
function searchFor(search) {
	return search ? `q=${q(search)}&` : '';
}

/** The thread list's fetches, one at a time. */
const listQueue = serial();
/** The search the list shows, so that a new search starts from one page. */
let listedQ = '';

/**
 * Fetches the threads again, as many as are shown (at least a page, at most the server's cap; one page for a new
 * search), with the search box's text. An answer for a search the box no longer holds is dropped: the box's input
 * has queued the next fetch.
 */
export const refreshThreads = refresh(listQueue, async () => {
	messages.loading = !messages.loaded;
	const search = messages.q.trim();
	const limit = (search === listedQ) ? Math.min(MAX_LIMIT, Math.max(THREAD_PAGE, messages.threads.length)) : THREAD_PAGE;
	await attemptInBackground(async () => {
		const page = await call(`threads?${searchFor(search)}limit=${limit}`);
		const threads = items('threads', page);
		if (search === messages.q.trim()) {
			messages.threads = threads;
			messages.more = Boolean(page.more);
			messages.loaded = true;
			listedQ = search;
		}
	});
	messages.loading = false;
});

/**
 * Fetches the page of threads after those shown: before and beforeId are the last time and id of the last one shown,
 * so threads that share a time are neither skipped nor repeated.
 */
export function loadMoreThreads() {
	if (messages.loadingMore) {
		return Promise.resolve();
	}
	messages.loadingMore = true;
	return listQueue(async () => {
		const last = messages.threads.at(-1);
		const search = messages.q.trim();
		if (last && (search === listedQ)) {
			await attemptByUser(async () => {
				const page = await call(`threads?${searchFor(search)}before=${q(last.last)}&beforeId=${q(last.id)}&limit=${THREAD_PAGE}`);
				const shown = new Set(messages.threads.map((thread) => thread.id));
				messages.threads.push(...items('threads', page).filter((thread) => !shown.has(thread.id)));
				messages.more = Boolean(page.more);
			});
		}
		messages.loadingMore = false;
	});
}

/** Counts the fetches of "This record", so that only the answer for the record open last is shown. */
let recordAsked = 0;

/**
 * Fetches "This record": the thread of the open edit view's record (state.context), or nothing when no saved record
 * is open (a record not saved yet offers no discussion). The record shown is cleared at once when the open record
 * changes, so a failure never leaves another record's thread pinned.
 */
export async function refreshRecordThread() {
	const context = state.context;
	const mine = ++recordAsked;
	if (!context?.module || !context.document || !saved(context)) {
		messages.record = null;
		return;
	}
	const about = { module: context.module, document: context.document, bizId: context.bizId, bizKey: context.bizKey ?? null };
	if (messages.record && (recordKey(messages.record.about) !== recordKey(about))) {
		messages.record = null;
	}
	await attemptInBackground(async () => {
		const path = `threads/record?module=${q(about.module)}&document=${q(about.document)}&bizId=${q(about.bizId)}`;
		const answer = await call(path);
		if (!answer || !('thread' in answer)) {
			throw new TypeError(`GET cockpit/${path}: no thread`);
		}
		if (mine === recordAsked) {
			messages.record = { about, thread: answer.thread };
		}
	});
}

/**
 * A record's identity, module.document.bizId, or '' for none.
 */
export function recordKey(record) {
	return record?.bizId ? `${record.module}.${record.document}.${record.bizId}` : '';
}

/** The open thread's fetches, one at a time, so that a refresh and an older page cannot interleave. */
const threadQueue = serial();
/** Counts the threads opened, so that the answers for one opened before are dropped. */
let opened = 0;

/**
 * Fetches a thread and the newest page of its messages.
 */
async function fetchThread(id, gen) {
	const [one, page] = await Promise.all([call(`threads/${q(id)}`), call(`threads/${q(id)}/messages?limit=${MESSAGE_PAGE}`)]);
	const thread = threadOf(`threads/${id}`, one);
	return { thread, page: { items: items(`threads/${id}/messages`, page), more: Boolean(page.more), readUpTo: page.readUpTo ?? null }, current: gen === opened };
}

/**
 * Marks the open thread read on the server and here, and fetches the counts. Only for a member: a
 * reader of a record thread who has not joined has nothing to mark.
 */
async function markThreadRead(id) {
	if (!messages.open.thread?.member) {
		return;
	}
	if (await attemptInBackground(() => call(`threads/${q(id)}/read`, {}))) {
		const thread = messages.open.thread;
		if (thread?.id === id) {
			showOpen({ ...thread, unread: 0 });
		}
		refreshCounts();
	}
}

/**
 * Opens the thread shown (state.thread), as the user asked: fetches it and its newest messages, then marks it read.
 * When it cannot be fetched (unknown, or no longer the user's), the list shows again with the server's message, which
 * stays as a user action's does. A record's discussion not started yet has nothing to fetch.
 */
export function loadThread() {
	const target = state.thread;
	const gen = ++opened;
	messages.open = closedThread();
	messages.members = null;
	if (!target?.id) {
		messages.open.loaded = true;
		return Promise.resolve();
	}
	return threadQueue(async () => {
		if (gen !== opened) {
			return;
		}
		let fetched = null;
		const done = await attemptByUser(async () => {
			fetched = await fetchThread(target.id, gen);
		});
		if (gen !== opened) {
			return;
		}
		if (!done) {
			state.thread = null;
			return;
		}
		showOpen(fetched.thread);
		Object.assign(messages.open, { items: [...fetched.page.items].reverse(), more: fetched.page.more, newSince: fetched.page.readUpTo, loaded: true });
		await markThreadRead(target.id);
	});
}

/**
 * Fetches the open thread and its newest page again, in the background (a push, or the stream reopening), and merges
 * the page in by id (see merge). Marks the thread read when the page brought a message not shown before and the
 * thread is on screen, so that the push which reading causes does not loop.
 */
export const refreshThread = refresh(threadQueue, async () => {
	const id = state.thread?.id;
	const gen = opened;
	if (!id || !messages.open.loaded) {
		return;
	}
	let added = false;
	await attemptInBackground(async () => {
		const fetched = await fetchThread(id, gen);
		if (fetched.current) {
			showOpen(fetched.thread);
			const merged = merge(messages.open.items, fetched.page);
			messages.open.items = merged.items;
			if (merged.replaced) {
				messages.open.more = fetched.page.more;
			}
			added = merged.added;
		}
	});
	if (added && onScreen(id)) {
		await markThreadRead(id);
	}
});

/**
 * Fetches the messages older than those held (scrolling up). Resolves true when it fetched some.
 */
export function loadOlder() {
	const open = messages.open;
	if (open.loadingOlder || !open.more) {
		return Promise.resolve(false);
	}
	open.loadingOlder = true;
	const gen = opened;
	const id = state.thread?.id;
	return threadQueue(async () => {
		const oldest = open.items[0];
		let done = false;
		if (oldest && (gen === opened)) {
			done = await attemptByUser(async () => {
				const page = await call(`threads/${q(id)}/messages?before=${q(oldest.created)}&beforeId=${q(oldest.id)}&limit=${MESSAGE_PAGE}`);
				const older = items(`threads/${id}/messages`, page);
				if (gen === opened) {
					const held = new Set(open.items.map((message) => message.id));
					open.items = [...older.filter((message) => !held.has(message.id)).reverse(), ...open.items];
					open.more = Boolean(page.more);
				}
			});
		}
		open.loadingOlder = false;
		return done;
	});
}

/**
 * The messages to show for a thread change pushed (a push item's thread id, or none when the stream reopened), while
 * the Messages tab is on screen: the open thread's newest messages when it is that thread, or, when no thread is open,
 * the thread list and "This record" (pinned, so not in the list: its unread count, or a discussion someone has just
 * started).
 */
export function refreshMessages(threadId) {
	if (state.thread) {
		if (!threadId || (threadId === state.thread.id)) {
			refreshThread();
		}
	}
	else {
		refreshThreads();
		refreshRecordThread();
	}
}

/**
 * Posts a message to the thread shown, or to its record when the discussion has not started (the first post makes the
 * thread). mentions are the ids of the people mentioned; link is {module, document, bizId} for @this, or null.
 * On success the message joins the thread, the thread goes to the top of the list, the mentions the server dropped
 * are kept to show under the message, and the answer (posted) is resolved; on failure null, with the message shown.
 */
export async function post(text, mentions, link) {
	const target = state.thread;
	const about = target.id ? null : { module: target.about.module, document: target.about.document, bizId: target.about.bizId };
	let posted = null;
	const done = await attemptByUser(async () => {
		posted = await call('messages', { thread: target.id ?? null, about, text, mentions, link });
		if (!posted?.message?.id || !posted.thread?.id) {
			throw new TypeError('POST cockpit/messages: no message or thread');
		}
	});
	if (!done) {
		return null;
	}
	list(posted.thread, true);
	if (state.thread === target) {
		// the record's discussion now has its thread: the same target, so the thread shown is not opened again
		target.id ??= posted.thread.id;
		messages.open.thread = posted.thread;
		messages.open.items = insert(messages.open.items, posted.message);
		if (posted.dropped?.length) {
			messages.open.notices[posted.message.id] = posted.dropped;
		}
	}
	if (about && (recordKey(messages.record?.about) === recordKey(about))) {
		messages.record.thread = posted.thread;
	}
	return posted;
}

/**
 * Changes a message's text (inside its window). Resolves true when the server did; the thread is then fetched again.
 */
export async function editMessage(message, text) {
	const done = await attemptByUser(() => call(`messages/${q(message.id)}/edit`, { text }));
	if (done) {
		message.text = text;
		message.edited = new Date().toISOString();
		refreshThread();
	}
	return done;
}

/**
 * Deletes one of the user's own messages, at any time: inside its window it goes, after it it stays and
 * reads as deleted. Resolves true when the server did; the thread is then fetched again.
 */
export async function deleteMessage(message) {
	const inWindow = Boolean(message.editableUntil) && (Date.parse(message.editableUntil) > Date.now());
	const done = await attemptByUser(() => call(`messages/${q(message.id)}/delete`, {}));
	if (done) {
		if (inWindow) {
			messages.open.items = messages.open.items.filter((held) => held.id !== message.id);
		}
		else {
			Object.assign(message, { deleted: true, text: null, editableUntil: null });
		}
		refreshThread();
	}
	return done;
}

/**
 * Runs a user action on the open thread, then fetches the thread again as part of it (its answer's shape is the
 * server's own business: any 2xx is done). Resolves true when the action was done.
 */
async function actOnThread(path, body) {
	const id = state.thread.id;
	return attemptByUser(async () => {
		await call(`threads/${q(id)}/${path}`, body);
		const thread = threadOf(`threads/${id}`, await call(`threads/${q(id)}`));
		if (state.thread?.id === id) {
			showOpen(thread);
		}
	});
}

/**
 * Mutes or unmutes the open thread, or turns "notify me of every message" on or off: settings is {muted} or
 * {notifyAll}. The counts are fetched again, as a muted thread leaves the badge.
 */
export async function changeSettings(settings) {
	const done = await actOnThread('settings', settings);
	if (done) {
		refreshCounts();
	}
	return done;
}

/**
 * Follows the open record thread: the user becomes a member.
 */
export function join() {
	return actOnThread('join', {});
}

/**
 * Leaves the open thread: it leaves the list, the list shows again, and the counts are fetched again.
 */
export async function leave() {
	const id = state.thread.id;
	const done = await attemptByUser(() => call(`threads/${q(id)}/leave`, {}));
	if (done) {
		messages.threads = messages.threads.filter((thread) => thread.id !== id);
		state.thread = null;
		refreshCounts();
	}
	return done;
}

/**
 * Fetches the open thread's members, as part of a user action.
 */
async function fetchMembers(id) {
	const members = items(`threads/${id}/members`, await call(`threads/${q(id)}/members`));
	if (state.thread?.id === id) {
		messages.members = members;
	}
}

/**
 * Shows the open thread's members. Resolves true when they were fetched.
 */
export function loadMembers() {
	const id = state.thread.id;
	return attemptByUser(() => fetchMembers(id));
}

/**
 * Adds and removes members of the open channel (its owner only): change is {add: [id...], remove: [id...]}. The
 * members and the thread are fetched again.
 */
export async function changeMembers(change) {
	const id = state.thread.id;
	if (!await actOnThread('members', { add: change.add ?? [], remove: change.remove ?? [] })) {
		return false;
	}
	return attemptByUser(() => fetchMembers(id));
}

/**
 * Hands the open channel to another member (its owner only). The members and the thread are fetched again.
 */
export async function handOver(userId) {
	const id = state.thread.id;
	if (!await actOnThread('owner', { user: userId })) {
		return false;
	}
	return attemptByUser(() => fetchMembers(id));
}

/**
 * Makes a thread: {kind: "direct", user} (the server answers the existing one if there is one) or {kind: "channel",
 * title, members}. On success the thread is listed and shown. Resolves true when it was made.
 */
export async function createThread(body) {
	let thread = null;
	const done = await attemptByUser(async () => {
		thread = threadOf('threads', await call('threads', body));
	});
	if (done) {
		list(thread, !messages.threads.some((listed) => listed.id === thread.id));
		state.thread = { id: thread.id };
	}
	return done;
}

/**
 * A search of the user directory (GET /cockpit/users), for one search box: the function it answers takes the text
 * typed and the context to judge against ({thread} or {about}, or none) and resolves the users found, or null when a
 * later search has been started (the latest wins, so a slow earlier answer never replaces it) or it failed.
 */
export function directory() {
	let latest = 0;
	return async (text, context) => {
		const mine = ++latest;
		let where = '';
		if (context?.thread) {
			where = `&thread=${q(context.thread)}`;
		}
		else if (context?.about) {
			where = `&module=${q(context.about.module)}&document=${q(context.about.document)}&bizId=${q(context.about.bizId)}`;
		}
		let found = null;
		await attemptInBackground(async () => {
			found = items('users', await call(`users?q=${q(text)}${where}`));
		});
		return (mine === latest) ? found : null;
	};
}

/**
 * Fetches whether the user gets the email digest.
 */
export async function loadPreferences() {
	await attemptInBackground(async () => {
		const answer = await call('preferences');
		if (typeof answer?.digest !== 'boolean') {
			throw new TypeError('GET cockpit/preferences: no digest');
		}
		messages.digest = answer.digest;
	});
}

/**
 * Turns the email digest on or off for the user. Resolves true when the server did.
 */
export async function setDigest(digest) {
	const done = await attemptByUser(() => call('preferences', { digest }));
	if (done) {
		messages.digest = digest;
	}
	return done;
}
