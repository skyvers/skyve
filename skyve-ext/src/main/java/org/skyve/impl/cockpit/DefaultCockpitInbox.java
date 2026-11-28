package org.skyve.impl.cockpit;

import java.sql.SQLException;
import java.util.ArrayList;
import java.util.List;
import java.util.Locale;
import java.util.concurrent.TimeUnit;

import org.apache.commons.lang3.StringUtils;
import org.apache.commons.lang3.exception.ExceptionUtils;
import org.hibernate.JDBCException;
import org.skyve.cockpit.InboxItem;
import org.skyve.cockpit.InboxPage;
import org.skyve.cockpit.InboxProvider;
import org.skyve.impl.cockpit.InboxRegistry.Cached;
import org.skyve.impl.cockpit.InboxRegistry.Registered;
import org.skyve.impl.cockpit.InternalCockpit.InboxGroup;
import org.skyve.impl.cockpit.InternalCockpit.InboxItems;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.user.User;
import org.skyve.util.Util;
import org.skyve.util.logging.SkyveLoggerFactory;
import org.slf4j.Logger;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.persistence.PersistenceException;

/**
 * The inbox's reading methods for {@link DefaultCockpit}: calls the signed-in user's customer's
 * {@link InboxProvider}s, guards each call, checks what it answers, and keeps the per-user count cache of an
 * {@link InboxRegistry}.
 *
 * <p>Every provider call is made the same way: in the calling thread's persistence and transaction, with the user's own
 * document permission scopes (nothing here elevates them), and timed. A call that throws a {@link RuntimeException} or
 * a {@link LinkageError} (a provider class that failed to load or initialise), or answers a negative count or no list,
 * is a failure: it is logged with the provider's name and its group is shown as not loaded; any other {@link Error} is
 * not caught. A call over {@value #SLOW_CALL_MILLIS} ms is logged.
 *
 * <p>After every call the transaction is begun again ({@link org.skyve.persistence.Persistence#begin()}), so the
 * request can go on. That joins a healthy transaction and replaces one that a statement left rollback-only. After a
 * call that failed in the database (an exception whose cause chain holds a {@code SQLException}, a
 * {@code PersistenceException} or a Hibernate {@code JDBCException}), the transaction is rolled back first, as the
 * database may have aborted it without Hibernate marking it rollback-only (PostgreSQL does after a query timeout). In
 * both of those cases what the request had written before the call, such as its login record, is lost, and a warning
 * names the provider. Any other failure leaves the transaction as it was. There is no timeout, permit or back-off: a
 * failed provider is called again by the next request.
 *
 * <p>The log names the provider; the Skyve logger strips control characters from it, as {@code OWASP.sanitiseLog}
 * does, so a name cannot forge a log line. No item's text is logged.
 *
 * <p>A customer with no provider makes no call and leaves the transaction alone. Only the count cache is written; no
 * persistence write and no push is made here.
 *
 * <p>Thread-safe: holds only the registry, which is safe for concurrent use, and no state of its own. Many threads call
 * one provider at once, which is why a provider must be thread-safe.
 */
final class DefaultCockpitInbox {
	private static final Logger LOGGER = SkyveLoggerFactory.getLogger(DefaultCockpitInbox.class);

	/** The largest count taken from a provider; a larger one is clamped to it, so a sum stays exact in the panel. */
	private static final long MAX_COUNT = 1_000_000L;

	/** A provider call that takes longer than this, in milliseconds, is logged. */
	private static final long SLOW_CALL_MILLIS = 2_000L;

	/** What {@link #count(Registered, User)} answers for a provider that failed. */
	private static final long FAILED = -1L;

	/** The longest group heading, in characters. */
	private static final int HEADING_LENGTH = 100;

	/** The longest item id, in characters: a bizId's length. */
	private static final int ID_LENGTH = 36;

	/** The longest item title, in characters. */
	private static final int TITLE_LENGTH = 200;

	/** The longest item subtitle, in characters. */
	private static final int SUBTITLE_LENGTH = 300;

	/** The page of a provider that failed. */
	private static final InboxItems FAILED_ITEMS = new InboxItems(List.of(), false, true);

	/** The providers and the count cache, which {@link DefaultCockpit} holds. */
	private final InboxRegistry registry;

	/**
	 * Creates the inbox's reading methods over a registry.
	 *
	 * @param registry	The providers and count cache of the {@link DefaultCockpit} that makes this.
	 */
	DefaultCockpitInbox(@Nonnull InboxRegistry registry) {
		this.registry = registry;
	}

	/**
	 * Counts the items waiting in the user's inbox (see {@link InternalCockpit#countInbox(User)}).
	 *
	 * <p>A fresh cached count is answered with no provider call. Otherwise every provider is counted, and the total is
	 * cached when none failed and the user's count was not forgotten while they counted.
	 *
	 * <p>Complexity: O(1) from the cache, otherwise one count call for each of the customer's providers.
	 *
	 * @param user	The signed-in user.
	 * @return	The sum of the providers' counts, a provider that failed adding nothing.
	 */
	long countInbox(@Nonnull User user) {
		List<Registered> providers = registry.providers(user.getCustomer().getName());
		if (providers.isEmpty()) {
			return 0L;
		}
		String userId = user.getId();
		long now = System.nanoTime();
		// read before the providers count, so that a count forgotten meanwhile is not stored
		long generation = registry.generation(userId);
		Cached cached = registry.cachedCount(userId);
		if ((cached != null) && cached.isFresh(now)) {
			return cached.total();
		}
		long total = 0L;
		boolean failed = false;
		for (Registered provider : providers) {
			long count = count(provider, user);
			if (count == FAILED) {
				failed = true;
			}
			else {
				total += count;
			}
		}
		if (! failed) {
			registry.cacheCount(userId, new Cached(total, now), generation);
		}
		return total;
	}

	/**
	 * Returns the groups of the user's Inbox tab (see {@link InternalCockpit#inboxGroups(User)}): calls every
	 * provider whatever the cache holds, then caches the total when no provider failed (and the count was not forgotten
	 * meanwhile), and forgets the user's cached count when one did.
	 *
	 * <p>Complexity: one count call and one i18n lookup for each of the customer's providers.
	 *
	 * @param user	The signed-in user.
	 * @return	A new list of the groups, in registration order; empty for a customer with no provider.
	 */
	@Nonnull List<InboxGroup> inboxGroups(@Nonnull User user) {
		List<Registered> providers = registry.providers(user.getCustomer().getName());
		List<InboxGroup> result = new ArrayList<>(providers.size());
		if (providers.isEmpty()) {
			return result;
		}
		String userId = user.getId();
		long now = System.nanoTime();
		long generation = registry.generation(userId);
		Locale locale = user.getLocale();
		long total = 0L;
		boolean anyFailed = false;
		for (Registered provider : providers) {
			long count = count(provider, user);
			boolean failed = (count == FAILED);
			String name = provider.name();
			@SuppressWarnings("null") // shorten answers null only for null
			@Nonnull String heading = DefaultCockpit.shorten(Util.nullSafeI18n(name, locale), HEADING_LENGTH);
			result.add(new InboxGroup(name, heading, failed ? 0L : count, failed));
			if (failed) {
				anyFailed = true;
			}
			else {
				total += count;
			}
		}
		if (anyFailed) {
			registry.forgetCount(userId);
		}
		else {
			registry.cacheCount(userId, new Cached(total, now), generation);
		}
		return result;
	}

	/**
	 * Returns one page of a provider's items for the user (see {@link InternalCockpit#inboxItems(User, String, int,
	 * int)}). Asks for {@code limit + 1} items, keeps at most {@code limit}, drops an item with a blank id or title or an
	 * id longer than {@value #ID_LENGTH} characters, and shortens each title and subtitle. Never reads or changes the
	 * count cache.
	 *
	 * <p>Complexity: one items call, then O(limit).
	 *
	 * @param user	The signed-in user.
	 * @param name	The provider's registered name.
	 * @param offset	The index of the first item, from 0.
	 * @param limit	The most items to return, at least 1.
	 * @return	The page, or {@code null} when the user's customer has no provider of that name.
	 */
	@Nullable InboxItems inboxItems(@Nonnull User user, @Nonnull String name, int offset, int limit) {
		InboxProvider provider = registry.provider(user.getCustomer().getName(), name);
		if (provider == null) {
			return null;
		}
		List<InboxItem> answered;
		long start = System.nanoTime();
		Throwable failure = null;
		try {
			answered = provider.items(user, new InboxPage(offset, limit + 1));
		}
		catch (RuntimeException | LinkageError e) {
			failure = e;
			LOGGER.warn("Inbox provider {} failed to list its items, so its group is shown as not loaded", name, e);
			return FAILED_ITEMS;
		}
		finally {
			called(name, "list its items", start, failure);
		}
		return checked(name, answered, limit);
	}

	/**
	 * Checks the items a provider answered: keeps at most {@code limit} of them, in order, drops one with a blank id or
	 * title or an id longer than {@value #ID_LENGTH} characters, shortens each title and subtitle, and logs once for the
	 * items dropped and once for more than were asked for.
	 *
	 * @param name	The provider's name.
	 * @param answered	What the provider answered, which may be {@code null} whatever its contract says, as it is
	 * 					application code.
	 * @param limit	The most items to keep; the provider was asked for one more.
	 * @return	The page, failed when the provider answered no list.
	 */
	private static @Nonnull InboxItems checked(@Nonnull String name, @Nullable List<InboxItem> answered, int limit) {
		if (answered == null) {
			LOGGER.warn("Inbox provider {} answered no list of items, so its group is shown as not loaded", name);
			return FAILED_ITEMS;
		}
		int size = answered.size();
		if (size > (limit + 1)) {
			LOGGER.warn("Inbox provider {} answered {} items when asked for at most {}; the rest were dropped",
							name, Integer.valueOf(size), Integer.valueOf(limit + 1));
		}
		int kept = Math.min(size, limit);
		List<InboxItem> items = new ArrayList<>(kept);
		int dropped = 0;
		for (int i = 0; i < kept; i++) {
			InboxItem item = answered.get(i);
			if ((item == null) || StringUtils.isBlank(item.id()) || (item.id().length() > ID_LENGTH) ||
					StringUtils.isBlank(item.title())) {
				dropped++;
			}
			else {
				@SuppressWarnings("null") // shorten answers null only for null
				@Nonnull String title = DefaultCockpit.shorten(item.title(), TITLE_LENGTH);
				items.add(new InboxItem(item.id(),
										title,
										DefaultCockpit.shorten(item.subtitle(), SUBTITLE_LENGTH),
										item.due(),
										item.link()));
			}
		}
		if (dropped > 0) {
			LOGGER.warn("Inbox provider {} answered {} items with a blank id or title, or an id longer than {} characters; " +
							"they were dropped",
							name, Integer.valueOf(dropped), Integer.valueOf(ID_LENGTH));
		}
		return new InboxItems(items, size > limit, false);
	}

	/**
	 * Calls a provider's count, guarded and timed.
	 *
	 * @param provider	The provider, with its name.
	 * @param user	The signed-in user.
	 * @return	The count, at most {@value #MAX_COUNT}, or {@value #FAILED} when the call threw or answered a negative
	 * 			count.
	 */
	private static long count(@Nonnull Registered provider, @Nonnull User user) {
		String name = provider.name();
		long start = System.nanoTime();
		Throwable failure = null;
		try {
			long count = provider.provider().count(user);
			if (count < 0L) {
				LOGGER.warn("Inbox provider {} answered a negative count, so its group is shown as not loaded", name);
				return FAILED;
			}
			return Math.min(count, MAX_COUNT);
		}
		catch (RuntimeException | LinkageError e) {
			failure = e;
			LOGGER.warn("Inbox provider {} failed to count, so its group is shown as not loaded", name, e);
			return FAILED;
		}
		finally {
			called(name, "count", start, failure);
		}
	}

	/**
	 * Ends a provider call, however it ended: logs it when it was slow, warns when it left the transaction rollback-only,
	 * rolls the transaction back when the call failed in the database, and begins it again, which joins a healthy
	 * transaction and replaces one that was rolled back or left rollback-only.
	 *
	 * @param name	The provider's name.
	 * @param call	What was called, for the log.
	 * @param startNanos	When the call started, by {@link System#nanoTime()}.
	 * @param failure	What the call threw, or {@code null} when it returned. One from the database may leave the
	 * 					database's transaction aborted even when Hibernate's is not rollback-only.
	 */
	private static void called(@Nonnull String name, @Nonnull String call, long startNanos, @Nullable Throwable failure) {
		long millis = TimeUnit.NANOSECONDS.toMillis(System.nanoTime() - startNanos);
		if (millis > SLOW_CALL_MILLIS) {
			LOGGER.warn("Inbox provider {} took {} ms to {}", name, Long.valueOf(millis), call);
		}
		AbstractPersistence persistence = AbstractPersistence.get();
		boolean database = (failure != null) && fromTheDatabase(failure);
		if (DefaultCockpit.isRollbackOnly(persistence)) {
			LOGGER.warn("Inbox provider {} left the transaction rollback-only, so it is begun again; what the request wrote " +
							"before it is lost", name);
		}
		else if (database) {
			LOGGER.warn("Inbox provider {} failed in the database, so the transaction is rolled back and begun again; " +
							"what the request wrote before it is lost", name);
		}
		if (database) {
			persistence.rollback();
		}
		persistence.begin();
	}

	/**
	 * Tells whether a provider's failure came from the database: its cause chain holds a {@link SQLException}, a
	 * {@link PersistenceException} or a Hibernate {@link JDBCException}. Only such a failure can have left the
	 * database's transaction aborted.
	 *
	 * @param failure	What the provider threw.
	 * @return	{@code true} when it came from the database.
	 */
	private static boolean fromTheDatabase(@Nonnull Throwable failure) {
		// getThrowableList stops at a cause that repeats, so a cyclic chain ends
		for (Throwable t : ExceptionUtils.getThrowableList(failure)) {
			if ((t instanceof SQLException) || (t instanceof PersistenceException) || (t instanceof JDBCException)) {
				return true;
			}
		}
		return false;
	}
}
