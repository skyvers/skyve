package org.skyve.impl.cockpit;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;
import static org.skyve.impl.cockpit.InstalledInboxRegistry.inboxRegistry;

import java.sql.Connection;
import java.sql.SQLException;
import java.sql.Statement;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Objects;
import java.util.concurrent.TimeUnit;
import java.util.function.Function;
import java.util.function.Supplier;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.cockpit.InboxItem;
import org.skyve.cockpit.InboxLink;
import org.skyve.cockpit.InboxPage;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.cockpit.InboxRegistry.Cached;
import org.skyve.impl.cockpit.InternalCockpit.InboxGroup;
import org.skyve.impl.cockpit.InternalCockpit.InboxItems;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.persistence.hibernate.AbstractHibernatePersistence;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.user.DocumentPermissionScope;
import org.skyve.metadata.user.User;
import org.skyve.persistence.Persistence;
import org.skyve.util.DataBuilder;
import org.skyve.util.PushMessage;
import org.skyve.util.PushMessage.PushMessageReceiver;
import org.skyve.util.test.SkyveFixture.FixtureType;

import jakarta.persistence.EntityManager;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.Tag;
import util.AbstractCockpitServletH2Test;

/**
 * Tests the inbox's reading methods of {@link DefaultCockpit} through the real service and a real persistence, as real
 * {@code admin.BasicUser} users set on it: the groups and the count, what each provider sees, failures and the
 * transaction, the count cache, and the cleaning of items and pages.
 */
@SuppressWarnings({"java:S5960", "java:S1192"}) // assertions and repeated texts are test-only
class CockpitInboxH2Test extends AbstractCockpitServletH2Test {
	private static final long SIXTY_SECONDS = TimeUnit.SECONDS.toNanos(60);

	private UserImpl alice;
	private UserImpl bob;
	private Customer customer;
	private InternalCockpit cockpit;
	private InboxRegistry registry;

	@BeforeEach
	void makeUsersAndAnEmptyInbox() throws Exception {
		alice = user("alice", null, true);
		bob = user("bob", null, true);
		customer = superUser.getCustomer();
		CockpitStaticSingleton.setDefault();
		cockpit = CockpitStaticSingleton.get();
		registry = inboxRegistry();
	}

	// ======== the groups and the count ========

	@Test
	void theGroupsAreTheCustomersProvidersInRegistrationOrderAndTheCountIsTheirSum() {
		register(provider("Timesheets", u -> 3));
		register(provider("Purchase orders", u -> 0));
		register(provider("Flow tasks", u -> 4));

		List<InboxGroup> groups = as(alice, () -> cockpit.inboxGroups(alice));
		long count = as(alice, () -> Long.valueOf(cockpit.countInbox(alice))).longValue();

		assertEquals(List.of(new InboxGroup("Timesheets", "Timesheets", 3, false),
								new InboxGroup("Purchase orders", "Purchase orders", 0, false),
								new InboxGroup("Flow tasks", "Flow tasks", 4, false)),
						groups);
		assertEquals(7, count);
	}

	@Test
	void eachProviderSeesTheSignedInUserAndOnlyTheirOwnRows() {
		tag(alice);
		tag(alice);
		tag(bob);
		List<User> seen = new ArrayList<>();
		register(provider("My tags", u -> {
			seen.add(u);
			return tags();
		}));

		long alices = as(alice, () -> Long.valueOf(cockpit.countInbox(alice))).longValue();
		long bobs = as(bob, () -> Long.valueOf(cockpit.countInbox(bob))).longValue();

		assertEquals(2, alices);
		assertEquals(1, bobs);
		assertEquals(List.of(alice, bob), seen);
	}

	@Test
	void aProviderThatElevatesItselfIsFollowedByOneWithTheUsersOwnScope() {
		tag(alice);
		tag(bob);
		register(provider("Everyone's tags", u -> elevatedTags()));
		register(provider("My tags", u -> tags()));

		List<InboxGroup> groups = as(alice, () -> cockpit.inboxGroups(alice));

		assertEquals(2, groups.get(0).count(), "the elevated provider saw both users' tags");
		assertEquals(1, groups.get(1).count(), "the next provider saw only Alice's");
	}

	@Test
	void aHeadingIsTheNameThroughTheI18nLookupInTheUsersLanguageCutToAHundred() {
		String key = "admin.tag.actionDocumentName.displayName";
		String longName = "N".repeat(150);
		register(provider(key, u -> 1));
		register(provider(longName, u -> 1));
		UserImpl german = user("hans", null, true);
		german.setLanguageTag("de");

		List<InboxGroup> english = as(alice, () -> cockpit.inboxGroups(alice));
		List<InboxGroup> inGerman = as(german, () -> cockpit.inboxGroups(german));

		assertEquals(key, english.get(0).provider(), "the provider is the name, verbatim");
		assertEquals("Document", english.get(0).title());
		assertEquals("Dokument", inGerman.get(0).title());
		assertEquals(longName, english.get(1).provider());
		assertEquals("N".repeat(99) + "…", english.get(1).title());
	}

	@Test
	void anotherCustomersProviderIsNeverCalledNorFound() {
		Counting foreign = provider("Timesheets", u -> 5);
		cockpit.addInboxProvider(otherCustomer(), foreign);

		List<InboxGroup> groups = as(alice, () -> cockpit.inboxGroups(alice));
		long count = as(alice, () -> Long.valueOf(cockpit.countInbox(alice))).longValue();
		InboxItems items = as(alice, () -> cockpit.inboxItems(alice, "Timesheets", 0, 20));

		assertEquals(List.of(), groups);
		assertEquals(0, count);
		assertNull(items);
		assertEquals(0, foreign.counts + foreign.lists);
	}

	@Test
	void aCustomerWithNoProviderMakesNoCallAndLeavesTheTransactionAlone() {
		Counting foreign = provider("Timesheets", u -> 5);
		cockpit.addInboxProvider(otherCustomer(), foreign);
		AbstractPersistence persistence = AbstractPersistence.get();
		persistence.setRollbackOnly();

		long count = cockpit.countInbox(alice);
		List<InboxGroup> groups = cockpit.inboxGroups(alice);

		assertEquals(0, count);
		assertEquals(List.of(), groups);
		assertTrue(DefaultCockpit.isRollbackOnly(persistence), "the transaction was not begun again");
		assertNull(registry.cachedCount(alice.getId()), "nothing was cached");
		assertEquals(0, foreign.counts);
	}

	// ======== failures and the transaction ========

	@Test
	void aProviderThatThrowsIsAFailedGroupAndTheOthersStillCount() {
		register(provider("Broken", u -> {
			throw new IllegalStateException("secret internals");
		}));
		register(provider("Timesheets", u -> 3));

		List<InboxGroup> groups = as(alice, () -> cockpit.inboxGroups(alice));
		long count = as(alice, () -> Long.valueOf(cockpit.countInbox(alice))).longValue();

		assertEquals(List.of(new InboxGroup("Broken", "Broken", 0, true), new InboxGroup("Timesheets", "Timesheets", 3, false)), groups);
		assertEquals(3, count, "a failed provider adds nothing");
	}

	@Test
	void aProviderWhoseClassFailedToLoadIsAFailedGroupAndTheOthersStillCount() {
		register(provider("Not loaded", u -> {
			throw new NoClassDefFoundError("pretend");
		}));
		register(provider("Not initialised", u -> {
			throw new ExceptionInInitializerError("pretend");
		}));
		register(provider("Timesheets", u -> 3));

		List<InboxGroup> groups = as(alice, () -> cockpit.inboxGroups(alice));
		long count = as(alice, () -> Long.valueOf(cockpit.countInbox(alice))).longValue();

		assertEquals(List.of(new InboxGroup("Not loaded", "Not loaded", 0, true),
								new InboxGroup("Not initialised", "Not initialised", 0, true),
								new InboxGroup("Timesheets", "Timesheets", 3, false)),
						groups);
		assertEquals(3, count, "a provider that failed to load adds nothing");
	}

	@Test
	void anItemsCallWhoseClassFailedToLoadIsAFailedPage() {
		register(provider("Not loaded", u -> 1, (u, page) -> {
			throw new NoClassDefFoundError("pretend");
		}));

		InboxItems page = as(alice, () -> cockpit.inboxItems(alice, "Not loaded", 0, 20));

		assertEquals(new InboxItems(List.of(), false, true), page);
	}

	@Test
	void anErrorIsNotCaught() {
		register(provider("Out of memory", u -> {
			throw new OutOfMemoryError("pretend");
		}));

		assertThrows(OutOfMemoryError.class, () -> cockpit.countInbox(alice));
	}

	@Test
	void countsAreClampedToAMillionAndANegativeCountIsAFailure() {
		register(provider("Huge", u -> 5_000_000_000L));
		register(provider("Negative", u -> -1));

		List<InboxGroup> groups = as(alice, () -> cockpit.inboxGroups(alice));

		assertEquals(new InboxGroup("Huge", "Huge", 1_000_000, false), groups.get(0));
		assertEquals(new InboxGroup("Negative", "Negative", 0, true), groups.get(1));
	}

	@Test
	void aProviderWhoseStatementFailsInTheDatabaseLeavesTheTransactionUsable() {
		tag(alice);
		boolean[] rollbackOnlyWhenItFailed = {false};
		register(provider("Bad SQL", u -> {
			try {
				return Objects.requireNonNull(CORE.getPersistence().newSQL("select count(*) from ADM_NoSuchTable").scalarResult(Number.class)).longValue();
			}
			finally {
				rollbackOnlyWhenItFailed[0] = DefaultCockpit.isRollbackOnly(AbstractPersistence.get());
			}
		}));
		register(provider("My tags", u -> tags()));

		List<InboxGroup> groups = as(alice, () -> cockpit.inboxGroups(alice));

		assertTrue(rollbackOnlyWhenItFailed[0], "the failed statement left the transaction rollback-only");
		assertTrue(groups.get(0).failed());
		assertEquals(1, groups.get(1).count(), "the next provider's statement ran");
		assertFalse(DefaultCockpit.isRollbackOnly(AbstractPersistence.get()), "the transaction was begun again");
		assertEquals(1, tags(), "and the request's next statement runs too");
	}

	@Test
	void aProviderThatThrowsAfterAFailedQueryHasTheTransactionRolledBackAndBegunAgain() {
		String written = writeATag();
		boolean[] rollbackOnlyWhenItThrew = {true};
		register(provider("Timed out", u -> {
			SQLException timedOut = failOnTheConnection();
			rollbackOnlyWhenItThrew[0] = DefaultCockpit.isRollbackOnly(AbstractPersistence.get());
			throw new IllegalStateException("the query timed out", timedOut);
		}));
		register(provider("Timesheets", u -> 3));

		long count = as(alice, () -> Long.valueOf(cockpit.countInbox(alice))).longValue();

		assertEquals(3, count, "the next provider still counted");
		assertFalse(rollbackOnlyWhenItThrew[0], "Hibernate never saw the failure, as after a timeout");
		assertEquals(0, rows(written), "the transaction was rolled back, though not rollback-only, as the database may have aborted it");
		@SuppressWarnings("resource") // the persistence owns its entity manager
		EntityManager em = AbstractPersistence.get().getEntityManager();
		assertTrue(em.getTransaction().isActive(), "and begun again");
		assertFalse(DefaultCockpit.isRollbackOnly(AbstractPersistence.get()));
	}

	@Test
	void aProviderThatFailsOutsideTheDatabaseLeavesTheTransactionAsItWas() {
		String written = writeATag();
		register(provider("Null", u -> {
			throw new NullPointerException("a fault of the provider's own");
		}));
		register(provider("My tags", u -> tags()));

		List<InboxGroup> groups = as(alice, () -> cockpit.inboxGroups(alice));

		assertEquals(List.of(new InboxGroup("Null", "Null", 0, true), new InboxGroup("My tags", "My tags", 0, false)), groups);
		assertEquals(1, rows(written), "the request's earlier writes are kept, as the database was not involved");
	}

	@Test
	void aProviderThatReturnsFineLeavesTheTransactionAsItWas() {
		String written = writeATag();
		register(provider("Timesheets", u -> 3));

		as(alice, () -> cockpit.inboxGroups(alice));

		assertEquals(1, rows(written), "a healthy transaction is joined, not rolled back");
	}

	@Test
	void aProviderThatCatchesAFailedStatementAndReturnsHasTheTransactionReplaced() {
		String written = writeATag();
		register(provider("Swallows", u -> {
			try {
				CORE.getPersistence().newSQL("select count(*) from ADM_NoSuchTable").scalarResult(Number.class);
			}
			catch (@SuppressWarnings("unused") RuntimeException e) {
				// the fault the cockpit logs: a provider that catches a persistence exception and carries on
			}
			return 2;
		}));
		register(provider("My tags", u -> tags()));

		List<InboxGroup> groups = as(alice, () -> cockpit.inboxGroups(alice));

		assertEquals(new InboxGroup("Swallows", "Swallows", 2, false), groups.get(0), "its count is still taken");
		assertEquals(new InboxGroup("My tags", "My tags", 0, false), groups.get(1), "the next provider's statement ran");
		assertFalse(DefaultCockpit.isRollbackOnly(AbstractPersistence.get()), "the rollback-only transaction was replaced");
		assertEquals(0, rows(written), "what the request wrote before the call is lost");
	}

	/**
	 * Runs the slow-call log's branch, which a call over 2 seconds takes, and shows the call is still answered. It
	 * cannot assert the warning itself: the test classpath has no SLF4J binding to capture it, and the cockpit has no
	 * logger seam.
	 */
	@Test
	void aSlowProviderIsStillAnswered() {
		register(provider("Slow", u -> {
			sleepPastTheSlowCallLog();
			return 2;
		}));

		assertEquals(2, as(alice, () -> Long.valueOf(cockpit.countInbox(alice))).longValue());
	}

	// ======== the count cache ========

	@Test
	void aFreshCountIsAnsweredWithNoProviderCall() {
		Counting timesheets = register(provider("Timesheets", u -> 3));

		long first = as(alice, () -> Long.valueOf(cockpit.countInbox(alice))).longValue();
		long second = as(alice, () -> Long.valueOf(cockpit.countInbox(alice))).longValue();

		assertEquals(3, first);
		assertEquals(3, second);
		assertEquals(1, timesheets.counts, "the second count came from the cache");
		assertEquals(3, Objects.requireNonNull(registry.cachedCount(alice.getId())).total());
	}

	@Test
	void anExpiredCountIsNotUsed() {
		Counting timesheets = register(provider("Timesheets", u -> 3));
		registry.cacheCount(alice.getId(), new Cached(9, System.nanoTime() - SIXTY_SECONDS), registry.generation(alice.getId()));

		long count = as(alice, () -> Long.valueOf(cockpit.countInbox(alice))).longValue();

		assertEquals(3, count);
		assertEquals(1, timesheets.counts);
	}

	@Test
	void inboxChangedMakesTheNextCountCallTheProviders() {
		long[] waiting = {3};
		Counting timesheets = register(provider("Timesheets", u -> waiting[0]));
		as(alice, () -> Long.valueOf(cockpit.countInbox(alice)));

		waiting[0] = 5;
		long cached = as(alice, () -> Long.valueOf(cockpit.countInbox(alice))).longValue();
		cockpit.inboxChanged(alice);
		long changed = as(alice, () -> Long.valueOf(cockpit.countInbox(alice))).longValue();

		assertEquals(3, cached);
		assertEquals(5, changed);
		assertEquals(2, timesheets.counts);
	}

	@Test
	void aReceiverThatCountsWhenPushedFindsTheCountAlreadyForgotten() {
		long[] waiting = {3};
		Counting timesheets = register(provider("Timesheets", u -> waiting[0]));
		as(alice, () -> Long.valueOf(cockpit.countInbox(alice)));
		List<Long> countedWhenPushed = new ArrayList<>();
		PushMessage.RECEIVERS.add(new PushMessageReceiver() {
			@Override
			public String forUserId() {
				return alice.getId();
			}

			@Override
			public void sendMessage(PushMessage message) {
				countedWhenPushed.add(Long.valueOf(cockpit.countInbox(alice)));
			}
		});

		waiting[0] = 5;
		cockpit.inboxChanged(alice);
		assertEquals(List.of(), countedWhenPushed, "the push waits for the commit");
		AbstractPersistence persistence = AbstractPersistence.get();
		persistence.commit(false);
		persistence.begin();

		assertEquals(List.of(Long.valueOf(5)), countedWhenPushed);
		assertEquals(2, timesheets.counts);
	}

	@Test
	void theGroupsCallEveryProviderWhateverTheCacheHoldsAndReplaceTheCount() {
		long[] waiting = {3};
		Counting timesheets = register(provider("Timesheets", u -> waiting[0]));
		as(alice, () -> Long.valueOf(cockpit.countInbox(alice)));

		waiting[0] = 5;
		List<InboxGroup> groups = as(alice, () -> cockpit.inboxGroups(alice));
		long count = as(alice, () -> Long.valueOf(cockpit.countInbox(alice))).longValue();

		assertEquals(5, groups.get(0).count(), "the groups read fresh");
		assertEquals(5, count, "and replaced the cached count");
		assertEquals(2, timesheets.counts, "the count after the groups came from the cache");
	}

	@Test
	void aCountForgottenWhileTheProvidersCountIsNotCached() {
		// the forget of a change that commits while the providers count, as inboxChanged's after-commit action makes
		register(provider("Timesheets", u -> {
			registry.forgetCount(alice.getId());
			return 3;
		}));

		long counted = as(alice, () -> Long.valueOf(cockpit.countInbox(alice))).longValue();
		List<InboxGroup> groups = as(alice, () -> cockpit.inboxGroups(alice));

		assertEquals(3, counted, "the count is still answered");
		assertEquals(3, groups.get(0).count());
		assertNull(registry.cachedCount(alice.getId()), "but stored by neither, as it may have read the rows from before the change");
	}

	@Test
	void aTotalIsNotCachedWhenAProviderFailedAndTheGroupsForgetTheCount() {
		boolean[] broken = {false};
		Counting flaky = register(provider("Flaky", u -> {
			if (broken[0]) {
				throw new IllegalStateException("down");
			}
			return 4;
		}));
		register(provider("Timesheets", u -> 3));
		as(alice, () -> Long.valueOf(cockpit.countInbox(alice)));
		assertEquals(7, Objects.requireNonNull(registry.cachedCount(alice.getId())).total());

		broken[0] = true;
		as(alice, () -> cockpit.inboxGroups(alice));
		assertNull(registry.cachedCount(alice.getId()), "the groups forgot the count when a provider failed");

		long failedCount = as(alice, () -> Long.valueOf(cockpit.countInbox(alice))).longValue();
		assertEquals(3, failedCount);
		assertNull(registry.cachedCount(alice.getId()), "a count with a failure is not cached");

		broken[0] = false;
		long recovered = as(alice, () -> Long.valueOf(cockpit.countInbox(alice))).longValue();
		assertEquals(7, recovered, "the recovered provider is counted at the next call");
		assertEquals(4, flaky.counts);
	}

	@Test
	void theItemsNeverReadNorChangeTheCache() {
		register(provider("Timesheets", u -> 3, (u, page) -> items(0, 3)));
		Cached planted = new Cached(9, System.nanoTime());
		registry.cacheCount(alice.getId(), planted, registry.generation(alice.getId()));

		as(alice, () -> cockpit.inboxItems(alice, "Timesheets", 0, 20));

		assertSame(planted, registry.cachedCount(alice.getId()));
	}

	// ======== items and pages ========

	@Test
	void aPageAsksForOneMoreAndTellsWhetherThereAreMore() {
		List<InboxItem> all = items(0, 25);
		Counting timesheets = register(provider("Timesheets", u -> 25, (u, page) -> slice(all, page)));

		InboxItems first = as(alice, () -> cockpit.inboxItems(alice, "Timesheets", 0, 20));
		InboxPage firstAsked = timesheets.lastPage;
		InboxItems second = as(alice, () -> cockpit.inboxItems(alice, "Timesheets", 20, 20));
		InboxItems exact = as(alice, () -> cockpit.inboxItems(alice, "Timesheets", 20, 5));

		assertEquals(new InboxPage(0, 21), firstAsked);
		assertEquals(all.subList(0, 20), first.items());
		assertTrue(first.more());
		assertFalse(first.failed());
		assertEquals(all.subList(20, 25), second.items(), "no gap and no repeat");
		assertFalse(second.more());
		assertEquals(5, exact.items().size());
		assertFalse(exact.more(), "the last page has no more");
		assertSame(alice, timesheets.lastUser);
	}

	@Test
	void moreItemsThanAskedForAreTrimmed() {
		register(provider("Greedy", u -> 30, (u, page) -> items(0, 30)));

		InboxItems page = as(alice, () -> cockpit.inboxItems(alice, "Greedy", 0, 5));

		assertEquals(items(0, 5), page.items());
		assertTrue(page.more());
	}

	@Test
	@SuppressWarnings("null") // a provider is application code: an item can break its contract with a null id, title or link
	void anItemWithABlankOrOverlongIdOrABlankTitleIsDroppedAndLongTextIsShortened() {
		InboxLink link = InboxLink.edit("admin", "Contact", "abc");
		Timestamp due = new Timestamp();
		List<InboxItem> answered = Arrays.asList(new InboxItem("1", "T".repeat(250), "S".repeat(400), due, link),
													new InboxItem(" ", "No id", null, null, link),
													new InboxItem(null, "Null id", null, null, link),
													new InboxItem("4", "  ", null, null, link),
													new InboxItem("5", null, null, null, link),
													null,
													new InboxItem("7", "Kept", null, null, null),
													new InboxItem("a".repeat(37), "Id too long", null, null, link),
													new InboxItem("b".repeat(36), "Id as long as a bizId", null, null, link));
		register(provider("Messy", u -> 7, (u, page) -> answered));

		InboxItems page = as(alice, () -> cockpit.inboxItems(alice, "Messy", 0, 20));

		assertEquals(List.of(new InboxItem("1", "T".repeat(199) + "…", "S".repeat(299) + "…", due, link),
								new InboxItem("7", "Kept", null, null, null),
								new InboxItem("b".repeat(36), "Id as long as a bizId", null, null, link)),
						page.items(), "the links are left for the servlet to check");
		assertFalse(page.more());
	}

	@Test
	void aProviderThatThrowsOrAnswersNoListIsAFailedPage() {
		register(provider("Broken", u -> 1, (u, page) -> {
			throw new IllegalStateException("secret internals");
		}));
		register(provider("Null", u -> 1, (u, page) -> null));

		InboxItems broken = as(alice, () -> cockpit.inboxItems(alice, "Broken", 0, 20));
		InboxItems none = as(alice, () -> cockpit.inboxItems(alice, "Null", 0, 20));

		for (InboxItems page : List.of(broken, none)) {
			assertEquals(List.of(), page.items());
			assertFalse(page.more());
			assertTrue(page.failed());
		}
	}

	@Test
	void anItemsCallThatFailsInTheDatabaseLeavesTheTransactionUsable() {
		register(provider("Bad SQL", u -> 1, (u, page) -> {
			CORE.getPersistence().newSQL("select * from ADM_NoSuchTable").scalarResult(Number.class);
			return List.of();
		}));

		InboxItems page = as(alice, () -> cockpit.inboxItems(alice, "Bad SQL", 0, 20));

		assertTrue(page.failed());
		assertFalse(DefaultCockpit.isRollbackOnly(AbstractPersistence.get()));
	}

	@Test
	void anUnknownProviderHasNoPage() {
		register(provider("Timesheets", u -> 1));

		assertNull(as(alice, () -> cockpit.inboxItems(alice, "Purchase orders", 0, 20)));
	}

	/**
	 * Makes the second customer, by its name, which is all the registry keeps.
	 */
	private static Customer otherCustomer() {
		Customer result = mock(Customer.class);
		when(result.getName()).thenReturn("test2");
		return result;
	}

	/**
	 * Registers a provider for the harness customer.
	 */
	private Counting register(Counting provider) {
		cockpit.addInboxProvider(customer, provider);
		return provider;
	}

	/**
	 * Runs a call with the user set on the thread's persistence, as the servlet runs the inbox's calls, and puts the
	 * super user back.
	 */
	private <T> T as(User user, Supplier<T> call) {
		AbstractPersistence persistence = AbstractPersistence.get();
		persistence.setUser(user);
		try {
			return call.get();
		}
		finally {
			persistence.setUser(superUser);
		}
	}

	/**
	 * Saves a tag in the thread's transaction, flushed and not committed, as a request writes before the inbox is
	 * called.
	 *
	 * @return	The tag's bizId.
	 */
	private static String writeATag() {
		Tag tag = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.TAG);
		tag.setName("Tag " + System.nanoTime());
		String result = CORE.getPersistence().save(tag).getBizId();
		assertEquals(1, rows(result));
		return result;
	}

	/**
	 * Counts the rows of a tag in the database, as the thread's transaction sees them.
	 */
	private static long rows(String tagId) {
		Number result = CORE.getPersistence().newSQL("select count(*) from ADM_Tag where bizId = :id")
										.putParameter("id", tagId, false)
										.scalarResult(Number.class);
		return (result == null) ? 0L : result.longValue();
	}

	/**
	 * Runs a statement that fails in the database on the transaction's own connection, out of Hibernate's sight, as a
	 * query timeout on PostgreSQL leaves the transaction aborted without Hibernate marking it rollback-only.
	 *
	 * @return	The database's failure, which the provider then throws as its cause.
	 */
	private static SQLException failOnTheConnection() {
		@SuppressWarnings("resource") // the session owns the connection
		Connection connection = ((AbstractHibernatePersistence) AbstractPersistence.get()).getConnection();
		try (Statement statement = connection.createStatement()) {
			statement.execute("select * from ADM_NoSuchTable");
		}
		catch (SQLException e) {
			return e;
		}
		throw new IllegalStateException("the statement should have failed");
	}

	/**
	 * Counts the tags of every user of the customer, with customer-wide document permission scopes.
	 */
	private static long elevatedTags() {
		Function<Persistence, Long> count = p -> Long.valueOf(tags());
		return CORE.getPersistence().withDocumentPermissionScopes(DocumentPermissionScope.customer, count).longValue();
	}

	/**
	 * Answers a page of a list as a provider that honours the page does.
	 */
	private static List<InboxItem> slice(List<InboxItem> all, InboxPage page) {
		int from = Math.min(page.offset(), all.size());
		return all.subList(from, Math.min(from + page.limit(), all.size()));
	}

	/**
	 * Makes a provider call take longer than the 2 seconds that are logged as slow.
	 */
	@SuppressWarnings("java:S2925") // the call must take that long for the slow-call log to run
	private static void sleepPastTheSlowCallLog() {
		try {
			Thread.sleep(2_001L);
		}
		catch (InterruptedException e) {
			Thread.currentThread().interrupt();
			throw new IllegalStateException(e);
		}
	}
}
