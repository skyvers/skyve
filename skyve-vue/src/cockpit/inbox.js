import { reactive } from 'vue';
import { call, routerUrl, ServerError } from './server.js';
import { isNowhere } from './access.js';
import { attemptByUser, attemptInBackground, refresh, serial } from './attempt.js';
import { setInboxCount } from './counts.js';
import { items, openInPage, openRecord, PAGE, MAX_LIMIT } from './activity.js';

/** HTTP's not found, which an items fetch answers when the group's provider has gone. */
const NOT_FOUND = 404;

/** The furthest offset the server pages to: a group that has more says it shows only the first ones. */
export const MAX_OFFSET = 1000;

/**
 * The Inbox tab's data: one group for each of the customer's providers, in the server's order (GET inbox), each
 * holding the items fetched so far (GET inbox/items).
 */
export const inbox = reactive({
	/**
	 * The groups: {provider, title, count, failed} as the server answers them, and the panel's own items (the items
	 * held, server order, by id once each), next (the offset after the pages fetched: the last page's offset plus its
	 * limit, not the items held, as the server drops an item it cannot show from a page and still says there are more),
	 * more (the server has items from next on), loaded (the first page has arrived), itemsFailed (the last items fetch
	 * failed, or the provider has gone), gone (that failure was the provider's having gone: not found) and loadingMore
	 * ("Show more" is fetching). A group keeps its object, and so its items, across refreshes while its provider is
	 * listed.
	 */
	groups: [],
	/** Whether the first groups answer has arrived. */
	loaded: false,
	/** Whether the first groups answer is being fetched (false again if that failed, so "Loading" does not stay). */
	loading: false
});

/** Each group's fetches, by provider name: a serial queue and the refresh on it. */
const queues = new Map();

/**
 * Whether a group is shown: it has items waiting, or the server could not count them.
 */
export function shown(group) {
	return group.failed || (group.count > 0);
}

/**
 * A group's queue, made on first use, so that its refresh and its "Show more" cannot interleave.
 */
function queueOf(group) {
	let queue = queues.get(group.provider);
	if (!queue) {
		const enqueue = serial();
		queue = { enqueue, refresh: refresh(enqueue, () => attemptInBackground(() => reload(group))) };
		queues.set(group.provider, queue);
	}
	return queue;
}

/**
 * Items in the order given, each id once (the first wins), as the server may answer an item twice when its list moved
 * between two pages.
 */
function distinct(list) {
	const seen = new Set();
	return list.filter((item) => {
		const first = !seen.has(item.id);
		seen.add(item.id);
		return first;
	});
}

/**
 * GETs a page of a group's items: from offset, at most limit. Throws a ServerError for a provider that failed, as for
 * any other failure, so that the group catches them all alike.
 */
async function page(group, offset, limit) {
	const answer = await call(`inbox/items?provider=${encodeURIComponent(group.provider)}&offset=${offset}&limit=${limit}`);
	const list = items('inbox/items', answer);
	if (answer.failed) {
		throw new ServerError('provider failed');
	}
	return { list, more: Boolean(answer.more) };
}

/**
 * Marks a group's items as not loaded, after any failure of its items fetch, whatever its status, and whether its
 * provider has gone (not found): the group says so itself, so the failure goes to no banner. Only the panel's own
 * faults (an answer of the wrong shape) are logged.
 */
function failed(group, error) {
	if (!(error instanceof ServerError)) {
		console.error('SKYVE.cockpit', error);
	}
	group.itemsFailed = true;
	group.gone = (error instanceof ServerError) && (error.status === NOT_FOUND);
}

/**
 * Fetches a group's items again from the start, as far as its pages went (at least a page), in pages of at most the
 * server's cap, and replaces its list, so that the pages "Show more" loaded stay and drift between pages is corrected.
 * Stops at a page that says there are no more. Catches its own failure (see failed), so it is handed to
 * attemptInBackground or attemptByUser as an operation that succeeds.
 */
async function reload(group) {
	try {
		const end = Math.max(PAGE, group.next);
		const list = [];
		let offset = 0;
		let more = true;
		while (more && (offset < end)) {
			const limit = Math.min(MAX_LIMIT, end - offset);
			const fetched = await page(group, offset, limit);
			list.push(...fetched.list);
			more = fetched.more;
			offset += limit;
		}
		// a group is fetched only when it has items waiting: when the server dropped every one it could send (they did not
		// check out) and has no more, the group could not be loaded, rather than showing a count over an empty list
		const held = distinct(list);
		Object.assign(group, { items: held, next: offset, more, loaded: true, itemsFailed: !held.length && !more,
			gone: false });
	}
	catch (error) {
		failed(group, error);
	}
}

/** The queue of the groups fetches: the refreshes and a gone group's "Try again". */
const groupsQueue = serial();

/**
 * Fetches the groups again (every provider is asked, and the server replaces its cached count), sets the inbox count
 * from their sum, and then fetches each shown group's items in parallel, on the group's own queue, so that one slow
 * provider delays only its own group. The attempt (attemptInBackground or attemptByUser) says how the groups fetch's
 * own failure is shown.
 */
async function loadGroups(attempt) {
	inbox.loading = !inbox.loaded;
	await attempt(async () => {
		const answer = await call('inbox');
		if (!Array.isArray(answer?.groups)) {
			throw new TypeError('GET cockpit/inbox: no groups array');
		}
		const held = new Map(inbox.groups.map((group) => [group.provider, group]));
		inbox.groups = answer.groups.map((given) => {
			const group = held.get(given.provider) ??
				{ items: [], next: 0, more: false, loaded: false, itemsFailed: false, gone: false, loadingMore: false };
			return Object.assign(group, { provider: given.provider, title: given.title, count: given.count, failed: Boolean(given.failed) });
		});
		for (const provider of queues.keys()) {
			if (!inbox.groups.some((group) => group.provider === provider)) {
				queues.delete(provider);
			}
		}
		inbox.loaded = true;
		setInboxCount(inbox.groups.reduce((sum, group) => sum + (group.failed ? 0 : group.count), 0));
		for (const group of inbox.groups) {
			if ((group.count > 0) && !group.failed) {
				queueOf(group).refresh();
			}
			else {
				Object.assign(group, { items: [], next: 0, more: false, loaded: false, itemsFailed: false, gone: false });
			}
		}
	});
	inbox.loading = false;
}

/** Refreshes the groups (see loadGroups): a failure of the groups fetch itself is a background failure (the banner). */
export const refreshInbox = refresh(groupsQueue, () => loadGroups(attemptInBackground));

/**
 * "Try again" after a group's items could not be loaded, a user action: its items again; or, when its provider had
 * gone, the groups again, which drop the group, or fetch its items if the provider is back (resolving once they have
 * come, so that focus can go to them).
 */
export async function retryItems(group) {
	if (!group.gone) {
		return queueOf(group).enqueue(() => attemptByUser(() => reload(group)));
	}
	await groupsQueue(() => loadGroups(attemptByUser));
	// the groups' refresh queued the group's items on its queue, if it is still listed: wait for them
	return queues.get(group.provider)?.enqueue(() => undefined);
}

/**
 * Fetches the next page of a group's items ("Show more", a user action), from where the last page ended (not from the
 * number of items held, which can be fewer), and appends it: an item it holds again replaces the one held, in place.
 */
export function loadMoreItems(group) {
	if (group.loadingMore || (group.next > MAX_OFFSET)) {
		return Promise.resolve();
	}
	group.loadingMore = true;
	return queueOf(group).enqueue(async () => {
		await attemptByUser(async () => {
			try {
				const offset = group.next;
				const { list, more } = await page(group, offset, PAGE);
				const fetched = new Map(distinct(list).map((item) => [item.id, item]));
				const kept = group.items.map((item) => fetched.get(item.id) ?? item);
				const known = new Set(kept.map((item) => item.id));
				group.items = [...kept, ...[...fetched.values()].filter((item) => !known.has(item.id))];
				group.next = offset + PAGE;
				group.more = more;
			}
			catch (error) {
				failed(group, error);
			}
		});
		group.loadingMore = false;
	});
}

/**
 * Where an item's link goes: {url, record}, the router URL the server's href makes and whether it opens a record's
 * edit view (which has a bizId); or null when the item has no link, one the user can open nowhere, an href the panel
 * does not follow, or fields that do not say what the href says. Such an item shows as plain text.
 */
export function linkOf(item) {
	const url = routerUrl(item.link?.href);
	return (url && !isNowhere(item.link) && agrees(item.link)) ? { url, record: item.link.href.startsWith('?a=e&') } : null;
}

/**
 * Whether a link's fields say what its href says, so that a click (which opens by the fields) and the browser (which
 * follows the href) go to the same place: a record's a=e, m, d and i, or a list's a=l, m and q (its query, or else its
 * document or that document's default query), with no other kind's field.
 */
function agrees({ href, module, document, query, bizId, defaultQuery }) {
	const params = new URLSearchParams(href.substring(1));
	if (params.get('m') !== module) {
		return false;
	}
	if (params.get('a') === 'e') {
		return Boolean(bizId) && !query && (params.get('d') === document) && (params.get('i') === bizId);
	}
	const q = params.get('q');
	return !bizId && (Boolean(document) !== Boolean(query)) && ((q === (query ?? document)) || (Boolean(document) && (q === defaultQuery)));
}

/**
 * Opens an item's link in the page. A record goes through openRecord (the cancellable skyve-cockpit-open-record event,
 * or its router URL). A list goes through the cancellable skyve-cockpit-open-list event, with detail {module,
 * document, query, defaultQuery} (document for a document's list, query for a metadata query's, the other null;
 * defaultQuery, for a document's list, the name of the document's default query in the module, the query its menu
 * item lists, and otherwise null): a host that shows lists in place (SmartClient) cancels it and opens the list itself;
 * otherwise the page goes to the list's router URL (see openInPage). The href need not say defaultQuery, so it is
 * passed only as text, for a document's list, and the host checks it as it checks the other names.
 */
export function openItem(item) {
	const link = linkOf(item);
	if (!link) {
		return;
	}
	// the fields, which linkOf has checked against the href
	const { module, document, query, bizId, defaultQuery } = item.link;
	if (link.record) {
		openRecord({ module, document, bizId });
	}
	else {
		const listQuery = (document && (typeof defaultQuery === 'string')) ? defaultQuery : null;
		openInPage('skyve-cockpit-open-list', { module, document, query, defaultQuery: listQuery }, link.url);
	}
}
