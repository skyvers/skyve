package org.skyve.impl.cockpit;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.UUID;
import java.util.function.Function;
import java.util.function.Supplier;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.domain.app.admin.MessageAuditLog.Action;
import org.skyve.domain.messages.SecurityException;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.user.RoleImpl;
import org.skyve.impl.metadata.user.SuperUser;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.persistence.hibernate.HibernateContentPersistence;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.DocumentPermissionScope;
import org.skyve.metadata.user.User;
import org.skyve.persistence.DynamicPersistence;
import org.skyve.persistence.Persistence;
import org.skyve.util.DataBuilder;
import org.skyve.util.JSON;
import org.skyve.util.test.SkyveFixture.FixtureType;

import modules.admin.domain.AdminDocument;
import modules.admin.domain.MessageAuditLog;
import modules.admin.domain.MessageDeletion;
import util.AbstractH2TestTruncate;

/**
 * Tests {@link MessageAuditServiceImpl} over H2 with a recording {@link MessageStore} in place of the merged read:
 * who may read (only {@code admin.MessageAuditor}, refused before anything is read or logged), the log row written
 * before the read and committed before the rows are returned, a log row that cannot be written or a read that fails
 * returning nothing and leaving no row, the page cap, and the auditor's deletion overlay restricted to the auditor's
 * customer. {@code MessageAuditH2Test} reads through the real store.
 */
@SuppressWarnings({"java:S5960", "static-method"}) // assertions are test-only; tests are instance methods
class MessageAuditServiceImplH2Test extends AbstractH2TestTruncate {
	private static final String OTHER_CUSTOMER = "test2";
	private static final String THREAD_ID = UUID.randomUUID().toString();

	/**
	 * Removes the other customer's deletions, which the harness's truncate (scoped to its own customer) leaves.
	 */
	@AfterEach
	void removeTheOtherCustomersDeletions() {
		Persistence p = CORE.getPersistence();
		p.newSQL("delete from ADM_MessageDeletion where bizCustomer = '" + OTHER_CUSTOMER + "'").execute();
		p.commit(false);
		p.evictAllCached();
		p.begin();
	}

	@Test
	void aSecurityAdministratorIsRefusedBeforeAnythingIsReadOrLogged() {
		RecordingStore store = new RecordingStore();
		MessageAuditService audit = service(user("SecurityAdministrator"), store);
		MessageAuditService.Criteria everything = new MessageAuditService.Criteria(null, null, null, null, null, null);

		assertThrows(SecurityException.class, () -> audit.search(everything, null, null, 30));
		assertThrows(SecurityException.class, () -> audit.openThread(THREAD_ID, null, null, 30));

		assertEquals(List.of(), store.calls, "nothing is read");
		assertEquals(List.of(), logRows(), "nothing is logged");
	}

	@Test
	void aUserWithNoAdminRoleIsRefusedToo() {
		RecordingStore store = new RecordingStore();
		MessageAuditService audit = service(user("BasicUser"), store);

		assertThrows(SecurityException.class, () -> audit.openThread(THREAD_ID, null, null, 30));

		assertEquals(List.of(), store.calls);
		assertEquals(List.of(), logRows());
	}

	@Test
	void aSearchIsLoggedBeforeTheReadAndCommittedBeforeItsRowsAreReturned() {
		RecordingStore store = new RecordingStore();
		store.answer = List.of(row("m1", null), row("m2", null));
		UserImpl auditor = user("MessageAuditor");
		Timestamp from = new Timestamp(1_700_000_000_000L);
		MessageAuditService.Criteria criteria = new MessageAuditService.Criteria("u1", "u2", THREAD_ID, from, null, "<img src=x>");

		List<MessageRow> rows = service(auditor, store).search(criteria, null, null, 31);

		assertEquals(List.of("m1", "m2"), rows.stream().map(MessageRow::bizId).toList());
		assertEquals(List.of("search " + CUSTOMER + " 31"), store.calls);
		assertSame(criteria, store.criteria, "the criteria are passed on as they are");
		assertEquals(Integer.valueOf(0), store.committedLogRowsDuringTheRead, "the row is committed after the read");
		MessageAuditLog log = onlyLogRow();
		assertEquals(Action.search, log.getAction());
		assertEquals(auditor.getId(), log.getAuditorUserId());
		assertEquals("Ada Auditor", log.getAuditorName());
		assertNotNull(log.getTimestamp());
		assertNull(log.getThreadId());
		assertEquals(Integer.valueOf(2), log.getResultCount());
		assertEquals(CUSTOMER, log.getBizCustomer());
		Map<String, Object> logged = criteria(log);
		assertEquals("u1", logged.get("author"));
		assertEquals("u2", logged.get("member"));
		assertEquals(THREAD_ID, logged.get("thread"));
		assertEquals("2023-11-14T22:13:20Z", logged.get("from"));
		assertNull(logged.get("to"));
		assertEquals("<img src=x>", logged.get("containing"));
		assertNull(logged.get("before"));
		assertNull(logged.get("beforeId"));
		assertEquals(31, ((Number) logged.get("limit")).intValue());
	}

	@Test
	void openingAThreadIsLoggedWithTheThreadAndThePageAskedFor() {
		RecordingStore store = new RecordingStore();
		store.answer = List.of(row("m1", null));
		Timestamp before = new Timestamp(1_700_000_000_000L);

		List<MessageRow> rows = service(user("MessageAuditor"), store).openThread(THREAD_ID, before, "m9", 30);

		assertEquals(1, rows.size());
		assertEquals(List.of("search " + CUSTOMER + " 30"), store.calls, "a search, which always reads both stores");
		assertEquals(new MessageAuditService.Criteria(null, null, THREAD_ID, null, null, null), store.criteria, "of the thread only");
		assertEquals(before, store.searchedBefore);
		assertEquals("m9", store.searchedBeforeId);
		MessageAuditLog log = onlyLogRow();
		assertEquals(Action.openThread, log.getAction());
		assertEquals(THREAD_ID, log.getThreadId());
		assertEquals(Integer.valueOf(1), log.getResultCount());
		Map<String, Object> logged = criteria(log);
		assertEquals(THREAD_ID, logged.get("thread"));
		assertEquals("2023-11-14T22:13:20Z", logged.get("before"));
		assertEquals("m9", logged.get("beforeId"));
		assertEquals(30, ((Number) logged.get("limit")).intValue());
		assertEquals(4, logged.size(), "no criteria of the search it reads by");
	}

	@Test
	void anEmptyReadIsLoggedToo() {
		RecordingStore store = new RecordingStore();

		assertEquals(List.of(), service(user("MessageAuditor"), store).openThread(THREAD_ID, null, null, 30));

		assertEquals(Integer.valueOf(0), onlyLogRow().getResultCount());
	}

	@Test
	void aLogRowThatCannotBeWrittenFailsTheReadBeforeAnythingIsRead() {
		RecordingStore store = new RecordingStore();
		String tooLongForAnId = "x".repeat(40);
		MessageAuditService audit = service(user("MessageAuditor"), store);

		assertThrows(RuntimeException.class, () -> audit.openThread(tooLongForAnId, null, null, 30));

		assertEquals(List.of(), store.calls, "a read that is not logged does not happen");
		assertEquals(List.of(), logRows());
	}

	/**
	 * A failure to end the failed log transaction, or to close its persistence, is logged and not thrown over the
	 * insert's failure, and the close is still made. Uses the failing persistences of {@link DefaultCockpitH2Test}.
	 */
	@Test
	void aFailureToEndOrCloseAfterAFailedLogRowDoesNotHideTheFailure() {
		RecordingStore store = new RecordingStore();
		MessageAuditService audit = service(user("MessageAuditor"), store);
		DefaultCockpitH2Test.RecordingPersistence.reset();
		DefaultCockpitH2Test.RecordingPersistence.failClose = true;
		DefaultCockpitH2Test.FailingRollbackDynamicPersistence.rollbacks.set(0);
		Class<? extends AbstractPersistence> originalClass = AbstractPersistence.IMPLEMENTATION_CLASS;
		Class<? extends DynamicPersistence> originalDynamicClass = AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS;
		AbstractPersistence.IMPLEMENTATION_CLASS = DefaultCockpitH2Test.RecordingPersistence.class;
		AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS = DefaultCockpitH2Test.FailingRollbackDynamicPersistence.class;
		String tooLongForAnId = "x".repeat(40);
		RuntimeException thrown;
		try {
			thrown = assertThrows(RuntimeException.class, () -> audit.openThread(tooLongForAnId, null, null, 30));
		}
		finally {
			AbstractPersistence.IMPLEMENTATION_CLASS = originalClass;
			AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS = originalDynamicClass;
			DefaultCockpitH2Test.RecordingPersistence.failClose = false;
		}

		assertFalse(String.valueOf(thrown.getMessage()).startsWith("test:"), "the insert's failure is thrown: " + thrown);
		assertEquals(1, DefaultCockpitH2Test.FailingRollbackDynamicPersistence.rollbacks.get(), "ending the transaction failed");
		List<Boolean> activeAtClose = DefaultCockpitH2Test.RecordingPersistence.ACTIVE_AT_CLOSE;
		assertEquals(List.of(Boolean.FALSE), activeAtClose, "the close was still made, and failed");
		assertEquals(List.of(), store.calls);
		assertEquals(List.of(), logRows());
	}

	/**
	 * A log transaction left rollback-only on the way (a failure that something caught) is not taken for a commit: the
	 * read returns nothing and throws, and leaves no row, as a read that is not logged does not happen.
	 */
	@Test
	void aLogTransactionLeftRollbackOnlyReturnsNothingAndLeavesNoLogRow() {
		RecordingStore store = new RecordingStore();
		store.answer = List.of(row("m1", null));
		// during the read, something leaves the log's transaction rollback-only without throwing
		store.duringTheRead = () -> SelfRecordingPersistence.last.setRollbackOnly();
		MessageAuditService audit = service(user("MessageAuditor"), store);
		Class<? extends AbstractPersistence> originalClass = AbstractPersistence.IMPLEMENTATION_CLASS;
		AbstractPersistence.IMPLEMENTATION_CLASS = SelfRecordingPersistence.class;
		try {
			assertThrows(IllegalStateException.class, () -> audit.openThread(THREAD_ID, null, null, 30));
		}
		finally {
			AbstractPersistence.IMPLEMENTATION_CLASS = originalClass;
			SelfRecordingPersistence.last = null;
		}

		assertEquals(List.of("search " + CUSTOMER + " 30"), store.calls);
		assertEquals(List.of(), logRows());
	}

	@Test
	void aReadThatFailsReturnsNothingAndLeavesNoLogRow() {
		RecordingStore store = new RecordingStore();
		store.failure = new IllegalStateException("The archive could not be read");

		MessageAuditService audit = service(user("MessageAuditor"), store);

		IllegalStateException thrown = assertThrows(IllegalStateException.class, () -> audit.openThread(THREAD_ID, null, null, 30));

		assertSame(store.failure, thrown);
		assertEquals(List.of(), logRows());
	}

	@Test
	void aPageLargerThanTheAuditPageSizeIsReduced() {
		RecordingStore store = new RecordingStore();

		service(user("MessageAuditor"), store).search(new MessageAuditService.Criteria(null, null, null, null, null, "x"), null, null, 5_000);

		assertEquals(List.of("search " + CUSTOMER + " " + MessageLimits.MAX_AUDIT_PAGE_SIZE), store.calls);
		assertEquals(MessageLimits.MAX_AUDIT_PAGE_SIZE, ((Number) criteria(onlyLogRow()).get("limit")).intValue());
	}

	@Test
	void searchTextOfTheCriterionsLengthIsReadAndLoggedWhole() {
		RecordingStore store = new RecordingStore();
		String longest = "x".repeat(MessageAuditServiceImpl.MAX_CONTAINING_LENGTH);

		service(user("MessageAuditor"), store).search(new MessageAuditService.Criteria(null, null, null, null, null, longest), null, null, 30);

		assertEquals(1, store.calls.size());
		assertEquals(longest, criteria(onlyLogRow()).get("containing"));
	}

	@Test
	void searchTextLongerThanTheCriterionIsRefusedAndNothingIsReadOrLogged() {
		RecordingStore store = new RecordingStore();
		MessageAuditService audit = service(user("MessageAuditor"), store);
		MessageAuditService.Criteria tooLong = new MessageAuditService.Criteria(null, null, null, null, null,
																					"x".repeat(MessageAuditServiceImpl.MAX_CONTAINING_LENGTH + 1));

		assertThrows(IllegalArgumentException.class, () -> audit.search(tooLong, null, null, 30));

		assertEquals(List.of(), store.calls);
		assertEquals(List.of(), logRows());
	}

	/**
	 * An {@link Error} during the read rolls the log row back too, and the log's transaction is ended before its
	 * persistence is closed. Uses the recording persistence of {@link DefaultCockpitH2Test}.
	 */
	@Test
	void anErrorDuringTheReadLeavesNoLogRowAndNoOpenTransaction() {
		RecordingStore store = new RecordingStore();
		store.error = new StackOverflowError("test: the read overflows");
		MessageAuditService audit = service(user("MessageAuditor"), store);
		DefaultCockpitH2Test.RecordingPersistence.reset();
		Class<? extends AbstractPersistence> originalClass = AbstractPersistence.IMPLEMENTATION_CLASS;
		AbstractPersistence.IMPLEMENTATION_CLASS = DefaultCockpitH2Test.RecordingPersistence.class;
		StackOverflowError thrown;
		try {
			thrown = assertThrows(StackOverflowError.class, () -> audit.openThread(THREAD_ID, null, null, 30));
		}
		finally {
			AbstractPersistence.IMPLEMENTATION_CLASS = originalClass;
		}

		assertSame(store.error, thrown);
		List<Boolean> activeAtClose = DefaultCockpitH2Test.RecordingPersistence.ACTIVE_AT_CLOSE;
		assertEquals(List.of(Boolean.FALSE), activeAtClose, "the transaction was ended before the close");
		assertEquals(List.of(), logRows());
	}

	@Test
	void aBadPageIsRefusedAndNothingIsReadOrLogged() {
		RecordingStore store = new RecordingStore();
		MessageAuditService audit = service(user("MessageAuditor"), store);
		Timestamp now = new Timestamp();

		assertThrows(IllegalArgumentException.class, () -> audit.openThread(THREAD_ID, now, null, 30));
		assertThrows(IllegalArgumentException.class, () -> audit.openThread(THREAD_ID, null, "m1", 30));
		assertThrows(IllegalArgumentException.class, () -> audit.openThread(THREAD_ID, null, null, 0));

		assertEquals(List.of(), store.calls);
		assertEquals(List.of(), logRows());
	}

	/**
	 * The overlay takes the auditor's customer's deletion only: another customer's deletion of the same message id,
	 * though earlier, and of another message, are not shown. Within one customer a message now has at most one
	 * deletion ({@code UniqueMessageDeletion}), so "the earliest deletion is shown" matters only for rows written before
	 * that constraint; one such row is written here by SQL, past the constraint.
	 */
	@Test
	void aDeletedMessageKeepsItsTextAndShowsItsFirstDeletionInTheAuditorsCustomerOnly() {
		// ids of this test's own: the other customer's deletions leave uniqueness entries that its truncate does not
		String deletedHere = UUID.randomUUID().toString();
		String deletedThere = UUID.randomUUID().toString();
		Timestamp first = new Timestamp(1_700_000_000_000L);
		deletion(deletedHere, "Dee Leter", first, CUSTOMER);
		deletionWrittenBeforeTheConstraint(deletedHere, "Later Deleter", new Timestamp(1_700_000_600_000L));
		deletion(deletedHere, "Other Customer", new Timestamp(1_600_000_000_000L), OTHER_CUSTOMER);
		deletion(deletedThere, "Other Customer", first, OTHER_CUSTOMER);
		RecordingStore store = new RecordingStore();
		Timestamp edited = new Timestamp(1_699_000_000_000L);
		store.answer = List.of(row(deletedHere, edited), row(deletedThere, null), row("m3", null));

		List<MessageRow> rows = service(user("MessageAuditor"), store).openThread(THREAD_ID, null, null, 30);

		assertEquals(3, rows.size());
		MessageRow deleted = rows.get(0);
		assertEquals(deletedHere, deleted.bizId());
		assertEquals("text of " + deletedHere, deleted.text(), "an auditor sees a deleted message's text");
		assertEquals(edited, deleted.editedTime());
		assertEquals("deleter", deleted.deletedByUserId());
		assertEquals("Dee Leter", deleted.deletedByName(), "this customer's earliest deletion, not the other customer's");
		assertEquals(first, deleted.deletedTime());
		assertNull(rows.get(1).deletedTime(), "a deletion of another customer is not this customer's");
		assertNull(rows.get(2).deletedTime());
		assertEquals("m3", rows.get(2).bizId());
	}

	/**
	 * Does some work as another user of the thread's persistence, then goes back to the persistence's user.
	 */
	private static <T> T asUser(User user, Supplier<T> work) {
		AbstractPersistence persistence = AbstractPersistence.get();
		User original = persistence.getUser();
		persistence.setUser(user);
		try {
			return work.get();
		}
		finally {
			persistence.setUser(original);
		}
	}

	/**
	 * The audit service for a user, reading through a store in place of the default one, each call made as in a
	 * request: with the user as the thread's user, who has no privilege on the message documents.
	 */
	private static MessageAuditService service(UserImpl auditor, MessageStore store) {
		MessageAuditServiceImpl result = new MessageAuditServiceImpl(auditor, store);
		return new MessageAuditService() {
			@Override
			public List<MessageRow> search(Criteria criteria, Timestamp before, String beforeId, int limit) {
				return asUser(auditor, () -> result.search(criteria, before, beforeId, limit));
			}

			@Override
			public List<MessageRow> openThread(String threadId, Timestamp before, String beforeId, int limit) {
				return asUser(auditor, () -> result.openThread(threadId, before, beforeId, limit));
			}
		};
	}

	/**
	 * A user of the test customer with one admin role and a contact name.
	 */
	private static UserImpl user(String roleName) {
		Module admin = CORE.getCustomer().getModule("admin");
		UserImpl result = new UserImpl();
		result.setCustomerName(CUSTOMER);
		result.setName("role-" + roleName);
		result.setId(UUID.randomUUID().toString());
		result.setContactName("Ada Auditor");
		result.addRole((RoleImpl) Objects.requireNonNull(admin.getRole(roleName)));
		Objects.requireNonNull(ProvidedRepositoryFactory.get()).resetMenus(result);
		return result;
	}

	private static MessageRow row(String bizId, Timestamp editedTime) {
		return new MessageRow(bizId, THREAD_ID, "author", "Author Name", "text of " + bizId, null, null, null, null, null,
								new Timestamp(1_690_000_000_000L), editedTime, false, null, null, null);
	}

	/**
	 * Commits a deletion of a message, saved as a super user of the customer given.
	 */
	private static void deletion(String messageId, String deletedByName, Timestamp deletedTime, String customerName) {
		SuperUser user = new SuperUser();
		user.setCustomerName(customerName);
		user.setName(USER);
		user.setId(USER);
		asUser(user, () -> {
			MessageDeletion deletion = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.MESSAGE_DELETION);
			deletion.setMessageId(messageId);
			deletion.setThreadId(THREAD_ID);
			deletion.setDeletedByUserId("deleter");
			deletion.setDeletedByName(deletedByName);
			deletion.setDeletedTime(deletedTime);
			return CORE.getPersistence().save(deletion);
		});
		commit();
	}

	/**
	 * Commits a second deletion of a message in the test's customer by SQL, as one written before
	 * {@code UniqueMessageDeletion} could be, copying the first deletion's other columns.
	 */
	private static void deletionWrittenBeforeTheConstraint(String messageId, String deletedByName, Timestamp deletedTime) {
		CORE.getPersistence().newSQL("insert into ADM_MessageDeletion (bizId, bizVersion, bizLock, bizKey, bizCustomer, " +
											"bizDataGroupId, bizUserId, messageId, threadId, deletedByUserId, deletedByName, deletedTime) " +
										"select :id, bizVersion, bizLock, bizKey, bizCustomer, bizDataGroupId, bizUserId, messageId, " +
											"threadId, deletedByUserId, :name, :time " +
										"from ADM_MessageDeletion where messageId = :messageId and bizCustomer = :customer")
							.putParameter("id", UUID.randomUUID().toString(), false)
							.putParameter("name", deletedByName, false)
							.putParameter("time", deletedTime)
							.putParameter("messageId", messageId, false)
							.putParameter("customer", CUSTOMER, false)
							.execute();
		commit();
	}

	private static void commit() {
		Persistence p = CORE.getPersistence();
		p.commit(false);
		p.evictAllCached();
		p.begin();
	}

	/**
	 * The committed log rows of every customer, as a later request sees them.
	 */
	private static List<MessageAuditLog> logRows() {
		Persistence p = CORE.getPersistence();
		p.evictAllCached();
		return p.newSQL(AdminDocument.MESSAGE_AUDIT_LOG.moduleName(),
							AdminDocument.MESSAGE_AUDIT_LOG.documentName(),
							"select * from ADM_MessageAuditLog")
					.beanResults();
	}

	private static MessageAuditLog onlyLogRow() {
		List<MessageAuditLog> rows = logRows();
		assertEquals(1, rows.size(), "one log row");
		return rows.get(0);
	}

	@SuppressWarnings("unchecked")
	private static Map<String, Object> criteria(MessageAuditLog log) {
		try {
			return (Map<String, Object>) JSON.unmarshall(Objects.requireNonNull(log.getCriteria()));
		}
		catch (Exception e) {
			throw new IllegalStateException(e);
		}
	}

	/**
	 * Stands for the merged read: records each call and answers rows given in advance, or throws.
	 */
	private static final class RecordingStore implements MessageStore {
		private final List<String> calls = new ArrayList<>();
		private List<MessageRow> answer = List.of();
		private RuntimeException failure;
		private Error error;
		private MessageAuditService.Criteria criteria;
		private Timestamp searchedBefore;
		private String searchedBeforeId;
		private Integer committedLogRowsDuringTheRead;
		/** Runs inside the read, before it answers, when set. */
		private Runnable duringTheRead;

		@Override
		public List<MessageRow> page(String customerName, String threadId, Timestamp before, String beforeId, int limit) {
			calls.add("page " + customerName + " " + threadId + " " + limit);
			return answer();
		}

		@Override
		public List<MessageRow> search(String customerName,
										MessageAuditService.Criteria searchCriteria,
										Timestamp before,
										String beforeId,
										int limit) {
			calls.add("search " + customerName + " " + limit);
			criteria = searchCriteria;
			searchedBefore = before;
			searchedBeforeId = beforeId;
			return answer();
		}

		/**
		 * Answers as the real store does: in customer-wide scopes of its own, which are reset when it returns.
		 */
		private List<MessageRow> answer() {
			Function<Persistence, List<MessageRow>> read = p -> {
				committedLogRowsDuringTheRead = Integer.valueOf(logRows().size());
				if (duringTheRead != null) {
					duringTheRead.run();
				}
				if (failure != null) {
					throw failure;
				}
				if (error != null) {
					throw error;
				}
				return new ArrayList<>(answer);
			};
			return CORE.getPersistence().withDocumentPermissionScopes(DocumentPermissionScope.customer, read);
		}
	}

	/**
	 * Skyve's persistence, keeping the last one given a user, so that a test can reach the audit log's own
	 * persistence, which is not bound to the thread.
	 */
	public static class SelfRecordingPersistence extends HibernateContentPersistence {
		private static final long serialVersionUID = 1L;

		/** The last persistence given a user. */
		static SelfRecordingPersistence last;

		@Override
		public void setUser(User user) {
			super.setUser(user);
			last = this;
		}
	}
}
