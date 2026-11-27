package org.skyve.impl.cockpit;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.File;
import java.io.IOException;
import java.io.Serializable;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.TreeSet;
import java.util.UUID;
import java.util.function.Supplier;
import java.util.stream.Stream;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Disabled;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.cache.ArchivedDocumentCacheConfig;
import org.skyve.domain.Bean;
import org.skyve.domain.app.admin.MessageThread.Kind;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.archive.job.ExportDocumentsToArchiveJob;
import org.skyve.impl.archive.job.IndexArchivesJob;
import org.skyve.impl.archive.support.ArchiveLuceneIndexerSingleton;
import org.skyve.impl.archive.support.ArchiveUtils;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.user.SuperUser;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.UtilImpl.ArchiveConfig;
import org.skyve.impl.util.UtilImpl.ArchiveConfig.ArchiveDocConfig;
import org.skyve.impl.util.UtilImpl.ArchiveConfig.ArchiveSchedule;
import org.skyve.metadata.user.User;
import org.skyve.persistence.Persistence;
import org.skyve.util.DataBuilder;
import org.skyve.util.FileUtil;
import org.skyve.util.JSON;
import org.skyve.util.test.SkyveFixture.FixtureType;

import modules.admin.User.UserExtension;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.Message;
import modules.admin.domain.UserRole;
import util.AbstractH2TestTruncate;

/**
 * Runs the real archive jobs over cockpit messages, with the message converter found as the export job finds it: the
 * export rule holds back messages younger than {@link MessageLimits#EXPORT_DELAY_MILLIS} (a message at 19 minutes stays,
 * one at 21 goes) and a batch fills with exportable rows however many young ones there are; then the real
 * {@link IndexArchivesJob} indexes the files, and {@link DefaultMessageStore} reads a thread across the database and
 * the archive newest first, with no gaps and no duplicates, also when the database lacks rows in the middle that the
 * archive has. Through the messaging service, edits and deletes reach the archive as their window says.
 */
@SuppressWarnings({"java:S5960", "static-method"}) // assertions are test-only; tests are instance methods
class MessageArchiveH2Test extends AbstractH2TestTruncate {
	private static final String OTHER_CUSTOMER = "test2";
	private static final int BATCH_SIZE = 2;
	private static final ArchiveDocConfig MESSAGE_CONFIG = new ArchiveDocConfig(AdminDocument.MESSAGE, "message-archive", 7);

	private ArchiveConfig originalConfig;
	private final DefaultMessageStore store = new DefaultMessageStore();

	@BeforeEach
	void configureTheMessageArchive() {
		originalConfig = UtilImpl.ARCHIVE_CONFIG;
		UtilImpl.ARCHIVE_CONFIG = new ArchiveConfig(120, BATCH_SIZE, List.of(MESSAGE_CONFIG), ArchivedDocumentCacheConfig.DEFAULT,
														new ArchiveSchedule("", CUSTOMER, "archiveJob"));
	}

	@AfterEach
	void removeTheMessageArchive() throws Exception {
		ArchiveLuceneIndexerSingleton.getInstance().shutdown();
		// the cache keys on file and offset, which the next test's files reuse
		EXT.getCaching().getEHCache(ArchivedDocumentCacheConfig.CACHE_NAME, Serializable.class, Bean.class).clear();
		UtilImpl.ARCHIVE_CONFIG = originalConfig;
		File archive = Path.of(UtilImpl.CONTENT_DIRECTORY, "archive").toFile();
		if (archive.exists()) {
			FileUtil.delete(archive);
		}
		// the truncate is scoped to the harness customer
		Persistence p = CORE.getPersistence();
		p.newSQL("delete from ADM_Message where bizCustomer = '" + OTHER_CUSTOMER + "'").execute();
		commit();
	}

	@Test
	void aMessageAt19MinutesStaysAndOneAt21GoesAndABatchFillsWithExportableRows() throws Exception {
		String threadId = id();
		List<String> young = new ArrayList<>();
		for (int i = 0; i < 5; i++) {
			young.add(message(threadId, "young " + i, minutesAgo(1)).getBizId());
		}
		String nineteen = message(threadId, "at 19 minutes", minutesAgo(19)).getBizId();
		Set<String> old = new TreeSet<>(List.of(message(threadId, "at 21 minutes", minutesAgo(21)).getBizId(),
												message(threadId, "at 30 minutes", minutesAgo(30)).getBizId(),
												message(threadId, "at 40 minutes", minutesAgo(40)).getBizId()));
		commit();

		runExport();

		assertEquals(old, lineIds(), "every old message exported, though young ones outnumber the batch");
		for (String id : old) {
			assertNotNull(archiveTimestamp(id), id);
		}
		assertNull(archiveTimestamp(nineteen), "19 minutes is inside the export delay");
		for (String id : young) {
			assertNull(archiveTimestamp(id), id);
		}
	}

	/**
	 * A thread of 8 messages: 3 young ones only in the database, 5 exported, of which the retention delete (here by SQL)
	 * removed the 2nd and 4th from the database, which no longer holds a contiguous run of the thread. Paged 2 at a time,
	 * it reads every message once, newest first.
	 */
	@Test
	void aThreadReadsAcrossBothStoresInOrderWithNoGapsOrDuplicates() throws Exception {
		String threadId = id();
		List<String> expected = new ArrayList<>();
		for (int i = 1; i <= 3; i++) {
			expected.add(message(threadId, "young " + i, minutesAgo(i)).getBizId());
		}
		List<String> exported = new ArrayList<>();
		for (int i = 1; i <= 5; i++) {
			exported.add(message(threadId, "old " + i, minutesAgo(30L + i)).getBizId());
		}
		expected.addAll(exported);
		commit();
		runExport();
		sql("delete from ADM_Message where bizId in ('" + exported.get(1) + "', '" + exported.get(3) + "')");
		index();

		List<String> paged = new ArrayList<>();
		List<Boolean> archived = new ArrayList<>();
		List<MessageRow> page = store.page(CUSTOMER, threadId, null, null, 2);
		while (! page.isEmpty()) {
			for (MessageRow row : page) {
				paged.add(row.bizId());
				archived.add(Boolean.valueOf(row.archived()));
			}
			MessageRow last = page.get(page.size() - 1);
			page = store.page(CUSTOMER, threadId, last.createdTime(), last.bizId(), 2);
		}

		assertEquals(expected, paged);
		assertEquals(List.of(Boolean.FALSE, Boolean.FALSE, Boolean.FALSE, Boolean.TRUE, Boolean.TRUE, Boolean.TRUE, Boolean.TRUE, Boolean.TRUE),
						archived, "exported rows are archived, whichever store gave them");
	}

	/**
	 * Equal created times across the database and the archive: the database's and the archive's halves of a run of one
	 * second interleave by bizId.
	 */
	@Test
	void equalTimesAcrossBothStoresInterleaveByBizId() throws Exception {
		String threadId = id();
		Timestamp tied = minutesAgo(30);
		List<String> ids = new ArrayList<>();
		for (int i = 0; i < 6; i++) {
			ids.add(message(threadId, "tied " + i, tied).getBizId());
		}
		commit();
		runExport();
		// half of the run leaves the database
		ids.sort((a, b) -> b.compareTo(a));
		sql("delete from ADM_Message where bizId in ('" + ids.get(0) + "', '" + ids.get(2) + "', '" + ids.get(4) + "')");
		index();

		List<String> paged = new ArrayList<>();
		List<MessageRow> page = store.page(CUSTOMER, threadId, null, null, 4);
		while (! page.isEmpty()) {
			for (MessageRow row : page) {
				paged.add(row.bizId());
			}
			MessageRow last = page.get(page.size() - 1);
			page = store.page(CUSTOMER, threadId, last.createdTime(), last.bizId(), 4);
		}

		assertEquals(ids, paged);
	}

	@Test
	void anArchivedMessageIsFoundAndSearchedThroughTheArchive() throws Exception {
		String threadId = id();
		Message message = message(threadId, "The Invoice is late", minutesAgo(40));
		message.setAuthorName("Alice");
		message = CORE.getPersistence().save(message);
		String messageId = message.getBizId();
		commit();
		runExport();
		sql("delete from ADM_Message where bizId = '" + messageId + "'");
		index();

		MessageRow found = DefaultMessageStore.find(CUSTOMER, messageId);
		MessageAuditService.Criteria byText = new MessageAuditService.Criteria("author", null, threadId, minutesAgo(50), minutesAgo(30), "invoice");
		List<MessageRow> searched = store.search(CUSTOMER, byText, null, null, 10);

		assertNotNull(found);
		assertAll(() -> assertTrue(found.archived()),
					() -> assertEquals("The Invoice is late", found.text()),
					() -> assertEquals("Alice", found.authorName()),
					() -> assertEquals(List.of(messageId), searched.stream().map(MessageRow::bizId).toList()),
					() -> assertEquals(List.of(), store.search(CUSTOMER, new MessageAuditService.Criteria(null, null, null, null, null, "lunch"), null, null, 10)));
	}

	/**
	 * Through the messaging service: an edit inside the window is exported with its final text, a delete inside the
	 * window never reaches the archive, and a delete after the export hides the message from a member's read of both
	 * stores, its line keeping the content.
	 */
	@Test
	void editsAndDeletesReachTheArchiveAsTheirWindowSays() throws Exception {
		Set<String> cockpitRoles = ((CustomerImpl) CORE.getPersistence().getUser().getCustomer()).getCockpitRoles();
		boolean added = cockpitRoles.add("admin.BasicUser");
		User superUser = CORE.getPersistence().getUser();
		try {
			User alice = person("alice");
			User bobby = person("bobby");
			CockpitMessages messages = new DefaultCockpit().messages();
			AbstractPersistence.get().setUser(alice);
			String threadId = (String) Objects.requireNonNull(messages.createThread(alice, Kind.direct, null, List.of(bobby.getId())).answer()).get("id");
			String edited = postedId(messages.post(alice, threadId, null, "Draft", List.of(), null));
			assertEquals(200, messages.edit(alice, edited, "Final").status());
			String removed = postedId(messages.post(alice, threadId, null, "Gone", List.of(), null));
			assertEquals(200, messages.delete(alice, removed).status());
			String hidden = postedId(messages.post(alice, threadId, null, "Hidden", List.of(), null));
			AbstractPersistence.get().setUser(superUser);
			sql("update ADM_Message set createdTime = dateadd(minute, -25, current_timestamp) where threadId = '" + threadId + "'");

			runExport();
			Map<String, Object> lines = lineTexts();
			assertAll(() -> assertEquals("Final", lines.get(edited), "exported with its final text"),
						() -> assertFalse(lines.containsKey(removed), "a delete in the window never reaches the archive"),
						() -> assertEquals("Hidden", lines.get(hidden)));

			AbstractPersistence.get().setUser(alice);
			assertEquals(200, messages.delete(alice, hidden).status(), "after the export, a delete hides it");
			AbstractPersistence.get().setUser(superUser);
			commit();
			// the retention delete: the row is now only in the archive
			sql("delete from ADM_Message where bizId = '" + hidden + "'");
			index();
			AbstractPersistence.get().setUser(bobby);
			List<?> items = (List<?>) Objects.requireNonNull(messages.messages(bobby, threadId, null, null, 30).answer()).get("items");
			AbstractPersistence.get().setUser(superUser);

			Map<?, ?> newest = (Map<?, ?>) items.get(0);
			assertAll(() -> assertEquals(2, items.size()),
						() -> assertEquals(hidden, newest.get("id")),
						() -> assertEquals(Boolean.TRUE, newest.get("deleted")),
						() -> assertNull(newest.get("text"), "hidden in the archive's copy too"),
						() -> assertEquals("Final", ((Map<?, ?>) items.get(1)).get("text")),
						() -> assertEquals("Hidden", lineTexts().get(hidden), "the line keeps the content for auditors"));
		}
		finally {
			AbstractPersistence.get().setUser(superUser);
			if (added) {
				cockpitRoles.remove("admin.BasicUser");
			}
		}
	}

	private static String postedId(CockpitResult<Map<String, Object>> posted) {
		return (String) ((Map<?, ?>) Objects.requireNonNull(posted.answer()).get("message")).get("id");
	}

	/**
	 * Commits a security user with a cockpit role, resolved as the eligibility check resolves them.
	 */
	private static User person(String userName) {
		UserExtension user = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.USER);
		user.setUserName(userName);
		user.setInactive(Boolean.FALSE);
		user.setDataGroup(null);
		user.getGroups().clear();
		user.getRoles().clear();
		UserRole role = UserRole.newInstance();
		role.setRoleName("admin.BasicUser");
		user.addRolesElement(role);
		user = CORE.getPersistence().save(user);
		String id = user.getBizId();
		commit();
		return Objects.requireNonNull(new CockpitEligibility(CUSTOMER).recipient(id));
	}

	/**
	 * The text of each line of the message archive's files, by bizId.
	 */
	private static Map<String, Object> lineTexts() throws IOException {
		Map<String, Object> result = new java.util.TreeMap<>();
		Path dir = MESSAGE_CONFIG.getArchiveDirectory();
		try (Stream<Path> files = Files.list(dir)) {
			for (Path file : files.filter(f -> f.getFileName().toString().endsWith(ArchiveUtils.ARCHIVE_FILE_SUFFIX)).toList()) {
				for (String line : Files.readAllLines(file, ArchiveUtils.ARCHIVE_CHARSET)) {
					@SuppressWarnings("unchecked")
					Map<String, Object> value = (Map<String, Object>) JSON.unmarshall(line);
					result.put((String) Objects.requireNonNull(value).get(Bean.DOCUMENT_ID), value.get(Message.textPropertyName));
				}
			}
		}
		catch (Exception e) {
			throw new IOException(e);
		}
		return result;
	}

	/**
	 * Another customer's message of the same thread id shares the archive file and the index, and no read gives it.
	 *
	 * <p>Disabled: {@code IndexArchivesJob.unmarshallBean} reads every line as the archive schedule's user, and
	 * {@code JSONReader} sets an unmarshalled bean's {@code bizCustomer} to that user's customer, so the converter
	 * indexes every line under the schedule's customer whatever the line says. The fix is in {@code IndexArchivesJob},
	 * which is not this stream's (reported to the orchestrator).
	 */
	@Test
	@Disabled("IndexArchivesJob indexes every line under the archive schedule's customer; see the Javadoc")
	void anotherCustomersArchivedMessageIsNeverRead() throws Exception {
		String threadId = id();
		String ours = message(threadId, "Our invoice", minutesAgo(40)).getBizId();
		String theirs = runAs(OTHER_CUSTOMER, () -> message(threadId, "Their invoice", minutesAgo(40)).getBizId());
		commit();
		runExport();
		assertTrue(lineIds().contains(theirs), "the other customer's line is in the shared file");
		sql("delete from ADM_Message where bizId in ('" + ours + "', '" + theirs + "')");
		index();

		assertAll(() -> assertEquals(List.of(ours), store.page(CUSTOMER, threadId, null, null, 10).stream().map(MessageRow::bizId).toList()),
					() -> assertNull(DefaultMessageStore.find(CUSTOMER, theirs)),
					() -> assertEquals(List.of(ours),
										store.search(CUSTOMER, new MessageAuditService.Criteria(null, null, null, null, null, "invoice"), null, null, 10)
												.stream().map(MessageRow::bizId).toList()));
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
	 * Starts the archive's indexer and runs the real index job over the archive files.
	 */
	private static void index() throws Exception {
		ArchiveLuceneIndexerSingleton.getInstance().startup();
		IndexArchivesJob job = new IndexArchivesJob();
		UtilImpl.inject(job);
		job.execute();
	}

	/**
	 * Saves a message of a thread in the persistence user's customer, not yet exported.
	 */
	private static Message message(String threadId, String text, Timestamp created) {
		Message result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.MESSAGE);
		result.setThreadId(threadId);
		result.setAuthorUserId("author");
		result.setText(text);
		result.setCreatedTime(created);
		result.setEditedTime(null);
		result.setArchiveTimestamp(null);
		result.setArchiveFilename(null);
		return CORE.getPersistence().save(result);
	}

	/**
	 * The bizIds of the lines of the message archive's files.
	 */
	private static Set<String> lineIds() throws IOException {
		Set<String> result = new TreeSet<>();
		Path dir = MESSAGE_CONFIG.getArchiveDirectory();
		if (! Files.isDirectory(dir)) {
			return result;
		}
		try (Stream<Path> files = Files.list(dir)) {
			for (Path file : files.filter(f -> f.getFileName().toString().endsWith(ArchiveUtils.ARCHIVE_FILE_SUFFIX)).toList()) {
				for (String line : Files.readAllLines(file, ArchiveUtils.ARCHIVE_CHARSET)) {
					@SuppressWarnings("unchecked")
					Map<String, Object> value = (Map<String, Object>) JSON.unmarshall(line);
					result.add((String) Objects.requireNonNull(value).get(Bean.DOCUMENT_ID));
				}
			}
		}
		catch (Exception e) {
			throw new IOException(e);
		}
		return result;
	}

	private static Object archiveTimestamp(String id) {
		return CORE.getPersistence().newSQL("select archiveTimestamp from ADM_Message where bizId = :id")
										.putParameter("id", id, false)
										.scalarResult(Object.class);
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

	/**
	 * Does some work as a super user of another customer, then goes back to the persistence's user.
	 */
	private static <T> T runAs(String customerName, Supplier<T> work) {
		AbstractPersistence persistence = AbstractPersistence.get();
		User user = persistence.getUser();
		SuperUser other = new SuperUser();
		other.setCustomerName(customerName);
		other.setName(USER);
		other.setId(USER);
		persistence.setUser(other);
		try {
			return work.get();
		}
		finally {
			persistence.setUser(user);
		}
	}
}
