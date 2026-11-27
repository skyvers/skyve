package modules.admin.MessageAudit;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.File;
import java.io.Serializable;
import java.nio.file.Path;
import java.util.List;
import java.util.Objects;
import java.util.UUID;
import java.util.function.Supplier;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.cache.ArchivedDocumentCacheConfig;
import org.skyve.domain.Bean;
import org.skyve.domain.messages.SecurityException;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.archive.job.ExportDocumentsToArchiveJob;
import org.skyve.impl.archive.job.IndexArchivesJob;
import org.skyve.impl.archive.support.ArchiveLuceneIndexerSingleton;
import org.skyve.impl.cockpit.CockpitStaticSingleton;
import org.skyve.impl.cockpit.MessageAuditService;
import org.skyve.impl.cockpit.MessageRow;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.user.RoleImpl;
import org.skyve.impl.metadata.user.SuperUser;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.UtilImpl.ArchiveConfig;
import org.skyve.impl.util.UtilImpl.ArchiveConfig.ArchiveDocConfig;
import org.skyve.impl.util.UtilImpl.ArchiveConfig.ArchiveSchedule;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.User;
import org.skyve.metadata.view.model.list.ListModel;
import org.skyve.metadata.view.model.list.Page;
import org.skyve.persistence.Persistence;
import org.skyve.util.Binder;
import org.skyve.util.DataBuilder;
import org.skyve.util.FileUtil;
import org.skyve.util.test.SkyveFixture.FixtureType;

import modules.admin.domain.AdminDocument;
import modules.admin.domain.Message;
import modules.admin.domain.MessageAudit;
import modules.admin.domain.MessageDeletion;
import modules.admin.domain.MessageThreadMember;
import util.AbstractH2TestTruncate;

/**
 * Message auditing end to end over H2, through the real messaging service and its merged read: an auditor searches by
 * author, member, thread, date range and text, over the database and the archive (written and indexed by the real
 * archive jobs), and opens a thread across both stores, with a deleted message shown with its text and who deleted it;
 * every read writes one {@code MessageAuditLog} row; another customer's thread gives nothing, from the database or the
 * archive; and a security
 * administrator reaches no message through the auditor's grid.
 */
@SuppressWarnings({"java:S5960", "static-method"}) // assertions are test-only; tests are instance methods
class MessageAuditH2Test extends AbstractH2TestTruncate {
	private static final String OTHER_CUSTOMER = "test2";
	private static final ArchiveDocConfig MESSAGE_CONFIG = new ArchiveDocConfig(AdminDocument.MESSAGE, "message-archive", 7);
	private static final String ALICE = "alice-id";
	private static final String BOB = "bob-id";
	private static final String CAROL = "carol-id";

	private ArchiveConfig originalConfig;

	@BeforeEach
	void configureTheMessageArchive() {
		originalConfig = UtilImpl.ARCHIVE_CONFIG;
		UtilImpl.ARCHIVE_CONFIG = new ArchiveConfig(120, 100, List.of(MESSAGE_CONFIG), ArchivedDocumentCacheConfig.DEFAULT,
														new ArchiveSchedule("", CUSTOMER, "archiveJob"));
		// as at startup when an archive is configured, so that a read before any index finds none
		ArchiveLuceneIndexerSingleton.getInstance().startup();
	}

	@AfterEach
	void removeTheMessageArchive() throws Exception {
		ArchiveLuceneIndexerSingleton.getInstance().shutdown();
		// the cache keys on file and offset, which the next test's files reuse
		if (EXT.getCaching().isEHCache(ArchivedDocumentCacheConfig.CACHE_NAME)) {
			EXT.getCaching().getEHCache(ArchivedDocumentCacheConfig.CACHE_NAME, Serializable.class, Bean.class).clear();
		}
		UtilImpl.ARCHIVE_CONFIG = originalConfig;
		File archive = Path.of(UtilImpl.CONTENT_DIRECTORY, "archive").toFile();
		if (archive.exists()) {
			FileUtil.delete(archive);
		}
		// the truncate is scoped to the harness customer
		CORE.getPersistence().newSQL("delete from ADM_Message where bizCustomer = '" + OTHER_CUSTOMER + "'").execute();
		CORE.getPersistence().newSQL("delete from ADM_MessageAuditLog where bizCustomer = '" + OTHER_CUSTOMER + "'").execute();
		commit();
	}

	@Test
	void anAuditorSearchesByEachCriterionAndEachSearchIsLogged() {
		String teamThread = id();
		String otherThread = id();
		member(teamThread, ALICE);
		member(teamThread, CAROL);
		member(otherThread, BOB);
		String early = message(teamThread, ALICE, "The INVOICE is late", minutesAgo(300)).getBizId();
		String middle = message(teamThread, CAROL, "Lunch at noon?", minutesAgo(200)).getBizId();
		String late = message(otherThread, BOB, "Invoice paid", minutesAgo(100)).getBizId();
		commit();
		MessageAuditService audit = audit(user("MessageAuditor"));

		assertAll(() -> assertEquals(List.of(late, middle, early), ids(audit.search(criteria(null, null, null, null, null, "n"), null, null, 10))),
					() -> assertEquals(List.of(early), ids(audit.search(criteria(ALICE, null, null, null, null, null), null, null, 10))),
					() -> assertEquals(List.of(middle, early), ids(audit.search(criteria(null, CAROL, null, null, null, null), null, null, 10))),
					() -> assertEquals(List.of(late), ids(audit.search(criteria(null, null, otherThread, null, null, null), null, null, 10))),
					() -> assertEquals(List.of(middle), ids(audit.search(criteria(null, null, null, minutesAgo(250), minutesAgo(150), null), null, null, 10))),
					() -> assertEquals(List.of(late, early), ids(audit.search(criteria(null, null, null, null, null, "invoice"), null, null, 10)),
										"text ignores case"),
					() -> assertEquals(List.of(early), ids(audit.search(criteria(null, CAROL, null, null, null, "invoice"), null, null, 10)),
										"criteria narrow together"));
		assertEquals(7, logCount(), "one log row per search");
	}

	@Test
	void anAuditorSearchesAndOpensAThreadAcrossTheDatabaseAndTheArchive() throws Exception {
		String threadId = id();
		member(threadId, ALICE);
		String archivedOnly = message(threadId, ALICE, "Old invoice", minutesAgo(60)).getBizId();
		String archivedAndKept = message(threadId, BOB, "Old reply about the invoice", minutesAgo(50)).getBizId();
		commit();
		runExport();
		sql("delete from ADM_Message where bizId = '" + archivedOnly + "'");
		index();
		String recent = message(threadId, ALICE, "New invoice", minutesAgo(1)).getBizId();
		deletion(archivedAndKept, minutesAgo(40));
		commit();
		MessageAuditService audit = audit(user("MessageAuditor"));

		List<MessageRow> found = audit.search(criteria(null, null, null, null, null, "invoice"), null, null, 10);
		List<MessageRow> thread = audit.openThread(threadId, null, null, 10);

		assertAll(() -> assertEquals(List.of(recent, archivedAndKept, archivedOnly), ids(found)),
					() -> assertEquals(List.of(recent, archivedAndKept, archivedOnly), ids(thread)),
					() -> assertTrue(thread.get(2).archived(), "read from the archive"),
					() -> assertEquals("Old invoice", thread.get(2).text()),
					() -> assertEquals("Old reply about the invoice", thread.get(1).text(), "a deleted message keeps its text for an auditor"),
					() -> assertEquals("Dee Leter", thread.get(1).deletedByName()),
					() -> assertEquals(BOB, thread.get(1).deletedByUserId()),
					() -> assertNull(thread.get(0).deletedTime()),
					() -> assertEquals(List.of(recent, archivedAndKept, archivedOnly),
										ids(audit.search(criteria(null, ALICE, null, null, null, null), null, null, 10)),
										"a member's threads, over both stores"),
					() -> assertEquals(List.of(recent, archivedOnly), ids(audit.search(criteria(ALICE, null, null, null, null, null), null, null, 10)),
										"an author's messages, over both stores"));
		assertEquals(4, logCount());
	}

	@Test
	void anotherCustomersThreadGivesNothingButIsLogged() {
		String threadId = id();
		runAs(OTHER_CUSTOMER, () -> message(threadId, ALICE, "Their invoice", minutesAgo(10)));
		commit();
		MessageAuditService audit = audit(user("MessageAuditor"));

		assertAll(() -> assertEquals(List.of(), audit.openThread(threadId, null, null, 10)),
					() -> assertEquals(List.of(), audit.search(criteria(null, null, threadId, null, null, null), null, null, 10)),
					() -> assertEquals(List.of(), audit.search(criteria(null, null, null, null, null, "their"), null, null, 10)));
		assertEquals(3, logCount());
	}

	/**
	 * Another customer's archived message of a thread id shares the archive file and the index, and no auditor's read
	 * gives it.
	 */
	@Test
	void anotherCustomersArchivedMessageIsNeverReadByAnAuditor() throws Exception {
		String threadId = id();
		String theirs = runAs(OTHER_CUSTOMER, () -> message(threadId, ALICE, "Their invoice", minutesAgo(40)).getBizId());
		commit();
		runExport();
		assertNotNull(CORE.getPersistence().newSQL("select archiveTimestamp from ADM_Message where bizId = '" + theirs + "'")
											.scalarResult(Object.class),
						"their message was exported");
		sql("delete from ADM_Message where bizId = '" + theirs + "'");
		index();
		assertEquals(List.of(theirs), ids(audit(user("MessageAuditor", OTHER_CUSTOMER)).openThread(threadId, null, null, 10)),
						"their auditor reads it from the archive, so it was indexed");
		MessageAuditService audit = audit(user("MessageAuditor"));

		assertAll(() -> assertEquals(List.of(), audit.openThread(threadId, null, null, 10)),
					() -> assertEquals(List.of(), audit.search(criteria(null, null, null, null, null, "invoice"), null, null, 10)));
	}

	@Test
	void anAuditorReadsThroughTheSearchGrid() {
		String threadId = id();
		String messageId = message(threadId, ALICE, "<img src=x onerror=alert(1)>", minutesAgo(5)).getBizId();
		commit();
		MessageAudit criteria = MessageAudit.newInstance();
		criteria.setContaining("onerror");

		Page page = asUser(user("MessageAuditor"), () -> fetch(criteria));

		assertEquals(List.of(messageId), rows(page).stream().map(Bean::getBizId).toList());
		assertEquals("<img src=x onerror=alert(1)>", Binder.get(rows(page).get(0), MessageAudit.textPropertyName),
						"the model gives the text as stored; the servlets escape it on the way out (MessageAuditModelH2Test)");
		assertEquals(1, logCount());
	}

	@Test
	void aSecurityAdministratorReachesNoMessageThroughTheSearchGrid() {
		message(id(), ALICE, "Private", minutesAgo(5));
		commit();
		MessageAudit criteria = MessageAudit.newInstance();
		criteria.setContaining("private");

		UserImpl administrator = user("SecurityAdministrator");
		MessageAuditService audit = audit(administrator);
		String threadId = id();

		assertThrows(SecurityException.class, () -> asUser(administrator, () -> fetch(criteria)));
		assertThrows(SecurityException.class, () -> audit.openThread(threadId, null, null, 10));
		assertEquals(0, logCount(), "a refused read is not a read");
	}

	private static Page fetch(MessageAudit criteria) {
		@SuppressWarnings("unchecked")
		ListModel<MessageAudit> model = (ListModel<MessageAudit>) (ListModel<?>) AdminDocument.MESSAGE_AUDIT.toDocument()
																						.getListModel(CORE.getCustomer(), "MessageAuditSearchModel", true);
		model.setBean(criteria);
		model.setStartRow(0);
		model.setEndRow(75);
		try {
			return model.fetch();
		}
		catch (RuntimeException e) {
			throw e;
		}
		catch (Exception e) {
			throw new IllegalStateException(e);
		}
	}

	private static List<Bean> rows(Page page) {
		return Objects.requireNonNull(page.getRows());
	}

	/**
	 * The messaging service's audit service for a user, each call made as in a request: with the user as the thread's
	 * user, who has no privilege on the message documents.
	 */
	private static MessageAuditService audit(User auditor) {
		MessageAuditService result = CockpitStaticSingleton.get().messages().audit(auditor);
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

	private static MessageAuditService.Criteria criteria(String author, String member, String threadId, Timestamp from, Timestamp to, String containing) {
		return new MessageAuditService.Criteria(author, member, threadId, from, to, containing);
	}

	private static List<String> ids(List<MessageRow> rows) {
		return rows.stream().map(MessageRow::bizId).toList();
	}

	private static UserImpl user(String roleName) {
		return user(roleName, CUSTOMER);
	}

	private static UserImpl user(String roleName, String customerName) {
		Module admin = CORE.getCustomer().getModule("admin");
		UserImpl result = new UserImpl();
		result.setCustomerName(customerName);
		result.setName("role-" + roleName);
		result.setId(UUID.randomUUID().toString());
		result.setContactName("Ada " + roleName);
		result.addRole((RoleImpl) Objects.requireNonNull(admin.getRole(roleName)));
		Objects.requireNonNull(ProvidedRepositoryFactory.get()).resetMenus(result);
		return result;
	}

	private static Message message(String threadId, String authorUserId, String text, Timestamp created) {
		Message result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.MESSAGE);
		result.setThreadId(threadId);
		result.setAuthorUserId(authorUserId);
		result.setText(text);
		result.setCreatedTime(created);
		result.setEditedTime(null);
		result.setArchiveTimestamp(null);
		result.setArchiveFilename(null);
		return CORE.getPersistence().save(result);
	}

	private static MessageThreadMember member(String threadId, String userId) {
		MessageThreadMember result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.MESSAGE_THREAD_MEMBER);
		result.setThreadId(threadId);
		result.setUserId(userId);
		return CORE.getPersistence().save(result);
	}

	private static MessageDeletion deletion(String messageId, Timestamp deletedTime) {
		MessageDeletion result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.MESSAGE_DELETION);
		result.setMessageId(messageId);
		result.setThreadId(id());
		result.setDeletedByUserId(BOB);
		result.setDeletedByName("Dee Leter");
		result.setDeletedTime(deletedTime);
		return CORE.getPersistence().save(result);
	}

	private static int logCount() {
		Persistence p = CORE.getPersistence();
		p.evictAllCached();
		return Objects.requireNonNull(p.newSQL("select count(*) from ADM_MessageAuditLog").scalarResult(Number.class)).intValue();
	}

	/**
	 * Runs the export job as the archive schedule's user, as the scheduler does, then goes back to the test's user.
	 */
	private static void runExport() throws Exception {
		AbstractPersistence persistence = AbstractPersistence.get();
		User user = persistence.getUser();
		persistence.setUser(UtilImpl.ARCHIVE_CONFIG.schedule().getUser());
		try {
			ExportDocumentsToArchiveJob job = new ExportDocumentsToArchiveJob();
			UtilImpl.inject(job);
			job.execute();
		}
		finally {
			persistence.setUser(user);
		}
		commit();
	}

	/**
	 * Runs the real index job over the archive files.
	 */
	private static void index() throws Exception {
		IndexArchivesJob job = new IndexArchivesJob();
		UtilImpl.inject(job);
		job.execute();
	}

	/**
	 * Does some work as a super user of another customer, then goes back to the persistence's user.
	 */
	private static <T> T runAs(String customerName, Supplier<T> work) {
		SuperUser other = new SuperUser();
		other.setCustomerName(customerName);
		other.setName(USER);
		other.setId(USER);
		return asUser(other, work);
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

	private static void sql(String statement) {
		CORE.getPersistence().newSQL(statement).execute();
		commit();
	}

	private static void commit() {
		Persistence p = CORE.getPersistence();
		p.commit(false);
		p.evictAllCached();
		p.begin();
	}

	private static String id() {
		return UUID.randomUUID().toString();
	}

	private static Timestamp minutesAgo(long minutes) {
		return new Timestamp(System.currentTimeMillis() - (minutes * 60_000L));
	}
}
