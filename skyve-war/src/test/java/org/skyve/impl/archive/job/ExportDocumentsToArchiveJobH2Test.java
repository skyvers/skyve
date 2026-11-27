package org.skyve.impl.archive.job;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.File;
import java.io.IOException;
import java.io.Serializable;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.time.Instant;
import java.util.ArrayList;
import java.util.Date;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;
import java.util.TreeSet;
import java.util.concurrent.Callable;
import java.util.stream.Stream;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.apache.lucene.index.DirectoryReader;
import org.apache.lucene.index.Term;
import org.apache.lucene.search.IndexSearcher;
import org.apache.lucene.search.ScoreDoc;
import org.apache.lucene.search.Sort;
import org.apache.lucene.search.SortField;
import org.apache.lucene.search.TermQuery;
import org.apache.lucene.store.Directory;
import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.archive.support.DocumentConverter;
import org.skyve.cache.ArchivedDocumentCacheConfig;
import org.skyve.domain.Bean;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.archive.list.ArchivedDocumentListModel;
import org.skyve.impl.archive.list.LuceneFilter;
import org.skyve.impl.archive.support.ArchiveLuceneIndexerSingleton;
import org.skyve.impl.archive.support.ArchiveRetriever;
import org.skyve.impl.archive.support.ArchiveUtils;
import org.skyve.impl.backup.Truncate;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.user.SuperUser;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.UtilImpl.ArchiveConfig;
import org.skyve.impl.util.UtilImpl.ArchiveConfig.ArchiveDocConfig;
import org.skyve.impl.util.UtilImpl.ArchiveConfig.ArchiveSchedule;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.user.User;
import org.skyve.persistence.Persistence;
import org.skyve.util.DataBuilder;
import org.skyve.util.FileUtil;
import org.skyve.util.JSON;
import org.skyve.util.test.SkyveFixture.FixtureType;

import modules.admin.Audit.AuditService;
import modules.admin.Audit.models.ArchivedAuditListModel;
import modules.admin.MailLog.MailLogService;
import modules.admin.MailLog.models.ArchivedMailLogListModel;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.Audit;
import modules.admin.domain.MailLog;
import util.AbstractH2TestTruncate;

/**
 * Runs the real {@link ExportDocumentsToArchiveJob} over H2, built as the archive schedule builds it: configured through
 * {@link UtilImpl#ARCHIVE_CONFIG}, run as the schedule's user and injected with {@link UtilImpl#inject(Object)}, as
 * {@code ArchiveJob} injects it. It shows that audits and mail logs export as they always have (one line per row in the
 * day's file, the marks on the row, the retention delete), that every customer of the installation is exported, and that
 * a single-customer installation is exported in one pass.
 */
@SuppressWarnings("static-method")
class ExportDocumentsToArchiveJobH2Test extends AbstractH2TestTruncate {
	private static final String SECOND_CUSTOMER = "test2";
	private static final String JOB_USER_NAME = "archiveJob";
	private static final int RETAIN_DAYS = 7;
	private static final int BATCH_SIZE = 2;
	private static final ArchiveDocConfig AUDIT_CONFIG = new ArchiveDocConfig(AdminDocument.AUDIT, "audit-archive", RETAIN_DAYS);
	private static final ArchiveDocConfig MAIL_LOG_CONFIG = new ArchiveDocConfig(AdminDocument.MAIL_LOG, "maillog-archive", RETAIN_DAYS);
	private static final String ARCHIVED_PREFIX = "Archived ";
	private static final String SCHEMA = "PUBLIC";

	private ArchiveConfig originalConfig;
	private String originalCustomer;

	/**
	 * Configures the archive of audits and mail logs, scheduled as the harness customer's job user.
	 */
	@BeforeEach
	void configureArchive() {
		originalConfig = UtilImpl.ARCHIVE_CONFIG;
		originalCustomer = UtilImpl.CUSTOMER;
		UtilImpl.ARCHIVE_CONFIG = archiveConfig(AUDIT_CONFIG, MAIL_LOG_CONFIG);
	}

	/**
	 * Restores the archive configuration and the customer mode, removes the archive files written, and deletes the
	 * other customers' rows, which the base class's truncate leaves as it is scoped to the harness customer.
	 */
	@AfterEach
	void restoreArchive() throws Exception {
		UtilImpl.ARCHIVE_CONFIG = originalConfig;
		UtilImpl.CUSTOMER = originalCustomer;
		File archive = Path.of(UtilImpl.CONTENT_DIRECTORY, "archive").toFile();
		if (archive.exists()) {
			FileUtil.delete(archive);
		}

		AbstractPersistence persistence = AbstractPersistence.get();
		persistence.rollback();
		for (String customerName : ProvidedRepositoryFactory.getNullSafe().getAllCustomerNames()) {
			if (! CUSTOMER.equals(customerName)) {
				runAs(customerName, () -> {
					persistence.begin();
					try {
						Truncate.truncate(SCHEMA, true, false);
					}
					catch (Exception e) {
						throw new IllegalStateException("Could not delete the " + customerName + " rows", e);
					}
					persistence.commit(false);
					return null;
				});
			}
		}
	}

	@Test
	void auditsAndMailLogsAreExportedOnceEachAsALineOfTheDaysFileAndMarked() throws Exception {
		List<String> auditIds = List.of(audit().getBizId(), audit().getBizId(), audit().getBizId());
		List<String> mailLogIds = List.of(mailLog(null).getBizId(), mailLog(null).getBizId(), mailLog(null).getBizId());
		commit();

		ExportDocumentsToArchiveJob job = runJob();

		Path auditFile = onlyArchiveFile(AUDIT_CONFIG, "audit");
		Path mailLogFile = onlyArchiveFile(MAIL_LOG_CONFIG, "maillog");
		assertAll(() -> assertEquals(new TreeSet<>(auditIds), lineIds(auditFile)),
					() -> assertEquals(auditIds.size(), lines(auditFile).size()),
					() -> assertEquals(new TreeSet<>(mailLogIds), lineIds(mailLogFile)),
					() -> assertEquals(mailLogIds.size(), lines(mailLogFile).size()),
					() -> assertMarked(AUDIT_CONFIG, auditIds, auditFile),
					() -> assertMarked(MAIL_LOG_CONFIG, mailLogIds, mailLogFile),
					() -> assertTrue(job.getLog().contains("Archived 3 Audit documents"), job.getLog().toString()),
					() -> assertTrue(job.getLog().contains("Archived 3 MailLog documents"), job.getLog().toString()));
	}

	@Test
	void anExportedRowIsNotExportedAgainAndIsDeletedOnlyAfterTheRetentionDays() throws Exception {
		Timestamp longAgo = new Timestamp(Date.from(Instant.now().minus(Duration.ofDays(RETAIN_DAYS + 1L))));
		Timestamp yesterday = new Timestamp(Date.from(Instant.now().minus(Duration.ofDays(1))));
		String expiredId = mailLog(longAgo).getBizId();
		String retainedId = mailLog(yesterday).getBizId();
		commit();

		ExportDocumentsToArchiveJob job = runJob();

		assertAll(() -> assertEquals(0L, count(MAIL_LOG_CONFIG, expiredId)),
					() -> assertEquals(1L, count(MAIL_LOG_CONFIG, retainedId)),
					() -> assertEquals("before.archive", archiveFilename(MAIL_LOG_CONFIG, retainedId)),
					() -> assertEquals(List.of(), archiveFiles(MAIL_LOG_CONFIG)),
					() -> assertTrue(job.getLog().contains("Deleted 1 MailLog documents"), job.getLog().toString()),
					() -> assertTrue(job.getLog().contains("Archived 0 MailLog documents"), job.getLog().toString()));
	}

	@Test
	void everyCustomerOfTheInstallationIsExported() throws Exception {
		Timestamp longAgo = new Timestamp(Date.from(Instant.now().minus(Duration.ofDays(RETAIN_DAYS + 1L))));
		Timestamp yesterday = new Timestamp(Date.from(Instant.now().minus(Duration.ofDays(1))));
		String harnessId = mailLog(null).getBizId();
		String secondId = runAs(SECOND_CUSTOMER, () -> mailLog(null).getBizId());
		String secondExpiredId = runAs(SECOND_CUSTOMER, () -> mailLog(longAgo).getBizId());
		String secondRetainedId = runAs(SECOND_CUSTOMER, () -> mailLog(yesterday).getBizId());
		commit();

		ExportDocumentsToArchiveJob job = runJob();

		Path mailLogFile = onlyArchiveFile(MAIL_LOG_CONFIG, "maillog");
		int customerCount = ProvidedRepositoryFactory.getNullSafe().getAllCustomerNames().size();
		assertAll(() -> assertEquals(Map.of(harnessId, CUSTOMER, secondId, SECOND_CUSTOMER), lineCustomers(mailLogFile)),
					() -> assertEquals(2, lines(mailLogFile).size()),
					() -> assertMarked(MAIL_LOG_CONFIG, List.of(harnessId, secondId), mailLogFile),
					// the second customer's pass deletes its own expired row and keeps the retained one
					() -> assertEquals(0L, count(MAIL_LOG_CONFIG, secondExpiredId)),
					() -> assertEquals("before.archive", archiveFilename(MAIL_LOG_CONFIG, secondRetainedId)),
					// one pass for each customer, each archiving both documents
					() -> assertEquals(customerCount * 2, archivedLines(job).size(), job.getLog().toString()));
	}

	@Test
	void theTimeLimitPassingInOneCustomersPassStopsTheJobBeforeTheNextCustomer() throws Exception {
		UtilImpl.ARCHIVE_CONFIG = archiveConfig(MAIL_LOG_CONFIG);
		List<String> customerNames = ProvidedRepositoryFactory.getNullSafe().getAllCustomerNames();
		String firstId = runAs(customerNames.get(0), () -> mailLog(null).getBizId());
		String lastId = runAs(customerNames.get(customerNames.size() - 1), () -> mailLog(null).getBizId());
		commit();
		AbstractPersistence.get().setUser(UtilImpl.ARCHIVE_CONFIG.schedule().getUser());
		ExportDocumentsToArchiveJob job = new OutOfTimeAfterAPassJob();
		UtilImpl.inject(job);

		job.execute();

		assertAll(() -> assertEquals(1, lines(onlyArchiveFile(MAIL_LOG_CONFIG, "maillog")).size()),
					() -> assertEquals(Set.of(firstId), lineIds(onlyArchiveFile(MAIL_LOG_CONFIG, "maillog"))),
					() -> assertNull(archiveFilename(MAIL_LOG_CONFIG, lastId)),
					() -> assertEquals(List.of("Archived 1 MailLog documents"), archivedLines(job)),
					() -> assertTrue(job.getLog().contains("Time's up"), job.getLog().toString()));
	}

	@Test
	void theJobsUserIsRestoredAfterExportingEveryCustomer() throws Exception {
		mailLog(null);
		commit();
		User scheduleUser = UtilImpl.ARCHIVE_CONFIG.schedule().getUser();
		AbstractPersistence.get().setUser(scheduleUser);

		runJobAsTheCurrentUser();

		assertSame(scheduleUser, AbstractPersistence.get().getUser());
	}

	@Test
	void theJobsUserIsRestoredWhenACustomersPassFails() {
		// a contact is not archiveable, so the first customer's pass throws
		UtilImpl.ARCHIVE_CONFIG = archiveConfig(new ArchiveDocConfig(AdminDocument.CONTACT, "contact-archive", RETAIN_DAYS));
		User scheduleUser = UtilImpl.ARCHIVE_CONFIG.schedule().getUser();
		AbstractPersistence.get().setUser(scheduleUser);

		assertAll(() -> assertThrows(IllegalArgumentException.class, ExportDocumentsToArchiveJobH2Test::runJobAsTheCurrentUser),
					() -> assertSame(scheduleUser, AbstractPersistence.get().getUser()));
	}

	@Test
	void aSingleCustomerInstallationIsExportedInOnePass() throws Exception {
		UtilImpl.CUSTOMER = CUSTOMER;
		String id = mailLog(null).getBizId();
		commit();

		ExportDocumentsToArchiveJob job = runJob();

		Path mailLogFile = onlyArchiveFile(MAIL_LOG_CONFIG, "maillog");
		assertAll(() -> assertEquals(Set.of(id), lineIds(mailLogFile)),
					() -> assertMarked(MAIL_LOG_CONFIG, List.of(id), mailLogFile),
					() -> assertEquals(List.of("Archived 0 Audit documents", "Archived 1 MailLog documents"), archivedLines(job)));
	}

	@Test
	void aCustomerWithoutAConfiguredDocumentSkipsItAndExportsTheRest() throws Exception {
		UtilImpl.ARCHIVE_CONFIG = archiveConfig(new ArchiveDocConfig("noSuchModule", "NoSuchDocument", "nothing", RETAIN_DAYS),
													new ArchiveDocConfig(AdminDocument.MAIL_LOG.moduleName(), "NoSuchDocument", "nothing", RETAIN_DAYS),
													MAIL_LOG_CONFIG);
		String id = mailLog(null).getBizId();
		commit();

		ExportDocumentsToArchiveJob job = runJob();

		assertAll(() -> assertEquals(Set.of(id), lineIds(onlyArchiveFile(MAIL_LOG_CONFIG, "maillog"))),
					() -> assertTrue(job.getLog().contains("Skipped noSuchModule.NoSuchDocument, which the customer does not have"),
										job.getLog().toString()),
					() -> assertTrue(job.getLog().contains("Skipped admin.NoSuchDocument, which the customer does not have"),
										job.getLog().toString()));
	}

	@Test
	void aSingleCustomerInstallationWithoutAConfiguredDocumentFailsAsBefore() {
		UtilImpl.CUSTOMER = CUSTOMER;
		UtilImpl.ARCHIVE_CONFIG = archiveConfig(new ArchiveDocConfig("noSuchModule", "NoSuchDocument", "nothing", RETAIN_DAYS),
													MAIL_LOG_CONFIG);
		String id = mailLog(null).getBizId();
		commit();

		assertAll(() -> assertThrows(MetaDataException.class, ExportDocumentsToArchiveJobH2Test::runJob),
					() -> assertNull(archiveFilename(MAIL_LOG_CONFIG, id)));
	}

	@Test
	void aCancelledJobExportsNoCustomer() throws Exception {
		String id = mailLog(null).getBizId();
		commit();
		AbstractPersistence.get().setUser(UtilImpl.ARCHIVE_CONFIG.schedule().getUser());
		ExportDocumentsToArchiveJob job = new ExportDocumentsToArchiveJob();
		UtilImpl.inject(job);
		job.cancel();

		job.execute();

		assertAll(() -> assertNull(archiveFilename(MAIL_LOG_CONFIG, id)),
					() -> assertEquals(List.of(), archivedLines(job)),
					() -> assertTrue(job.getLog().contains("Export process cancelled"), job.getLog().toString()));
	}

	@Test
	void aJobOutOfTimeExportsNoCustomer() throws Exception {
		// a runtime limit in the past, so the job is out of time from the start
		UtilImpl.ARCHIVE_CONFIG = new ArchiveConfig(-1, BATCH_SIZE, List.of(MAIL_LOG_CONFIG), ArchivedDocumentCacheConfig.DEFAULT,
														new ArchiveSchedule("", CUSTOMER, JOB_USER_NAME));
		String id = mailLog(null).getBizId();
		commit();

		ExportDocumentsToArchiveJob job = runJob();

		assertAll(() -> assertNull(archiveFilename(MAIL_LOG_CONFIG, id)),
					() -> assertEquals(List.of(), archivedLines(job)),
					() -> assertTrue(job.getLog().contains("Time's up"), job.getLog().toString()));
	}

	@Test
	void exportedRowsAreReadBackFromTheIndexedArchiveInTheOrderAskedUpToTheLimit() throws Exception {
		UtilImpl.ARCHIVE_CONFIG = archiveConfig(MAIL_LOG_CONFIG);
		Instant start = Instant.now().minus(Duration.ofDays(1));
		String oldestId = mailLogAt(start).getBizId();
		String newestId = mailLogAt(start.plus(Duration.ofHours(2))).getBizId();
		String middleId = mailLogAt(start.plus(Duration.ofHours(1))).getBizId();
		commit();
		runJob();
		ArchiveLuceneIndexerSingleton indexer = ArchiveLuceneIndexerSingleton.getInstance();
		indexer.startup();
		try {
			IndexArchivesJob index = new IndexArchivesJob();
			UtilImpl.inject(index);
			index.execute();
			LuceneFilter filter = new LuceneFilter();
			filter.addIn(Bean.DOCUMENT_ID, oldestId, middleId, newestId);
			Sort newestFirst = new Sort(new SortField(DocumentConverter.toSortBinding(MailLog.timestampPropertyName), SortField.Type.STRING, true));

			List<MailLog> result = ArchiveRetriever.getInstance().retrieveAll(MAIL_LOG_CONFIG, filter, newestFirst, 2);

			assertEquals(List.of(newestId, middleId), result.stream().map(Bean::getBizId).toList());
		}
		finally {
			indexer.shutdown();
			// the cache keys on file and offset, which the next test's files reuse
			EXT.getCaching().getEHCache(ArchivedDocumentCacheConfig.CACHE_NAME, Serializable.class, Bean.class).clear();
		}
	}

	@Test
	void eachCustomersArchivedRowsAreIndexedUnderTheirOwnCustomer() throws Exception {
		String harnessMailLogId = mailLog(null).getBizId();
		String secondMailLogId = runAs(SECOND_CUSTOMER, () -> mailLog(null).getBizId());
		String secondAuditId = runAs(SECOND_CUSTOMER, () -> audit().getBizId());
		commit();
		runJob();
		ArchiveLuceneIndexerSingleton indexer = ArchiveLuceneIndexerSingleton.getInstance();
		indexer.startup();
		try {
			// as the archive schedule's user, of the harness customer, as ArchiveJob runs it
			IndexArchivesJob index = new IndexArchivesJob();
			UtilImpl.inject(index);
			index.execute();

			assertAll(() -> assertEquals(Map.of(harnessMailLogId, CUSTOMER, secondMailLogId, SECOND_CUSTOMER),
											indexedCustomers(MAIL_LOG_CONFIG, harnessMailLogId, secondMailLogId)),
						() -> assertEquals(Map.of(secondAuditId, SECOND_CUSTOMER), indexedCustomers(AUDIT_CONFIG, secondAuditId)));
		}
		finally {
			indexer.shutdown();
		}
	}

	@Test
	void eachCustomerReadsOnlyItsOwnArchivedRows() throws Exception {
		String harnessAuditId = audit().getBizId();
		String harnessMailLogId = mailLog(null).getBizId();
		String secondAuditId = runAs(SECOND_CUSTOMER, () -> audit().getBizId());
		String secondMailLogId = runAs(SECOND_CUSTOMER, () -> mailLog(null).getBizId());
		commit();
		runJob();
		ArchiveLuceneIndexerSingleton indexer = ArchiveLuceneIndexerSingleton.getInstance();
		indexer.startup();
		try {
			index();

			assertAll(() -> assertEquals(Set.of(harnessAuditId), listed(CUSTOMER, new ArchivedAuditListModel<>())),
						() -> assertEquals(Set.of(harnessMailLogId), listed(CUSTOMER, new ArchivedMailLogListModel<>())),
						() -> assertTrue(listed(SECOND_CUSTOMER, new ArchivedAuditListModel<>()).contains(secondAuditId)),
						() -> assertFalse(listed(SECOND_CUSTOMER, new ArchivedAuditListModel<>()).contains(harnessAuditId)),
						() -> assertEquals(Set.of(secondMailLogId), listed(SECOND_CUSTOMER, new ArchivedMailLogListModel<>())),
						() -> assertNotNull(runAs(CUSTOMER, () -> new AuditService().retrieveFromArchives(harnessAuditId))),
						() -> assertNull(runAs(CUSTOMER, () -> new AuditService().retrieveFromArchives(secondAuditId))),
						() -> assertNull(runAs(SECOND_CUSTOMER, () -> new AuditService().retrieveFromArchives(harnessAuditId))),
						() -> assertNull(runAs(CUSTOMER, () -> new MailLogService().retrieveFromArchives(secondMailLogId))),
						() -> assertEquals(SECOND_CUSTOMER,
											runAs(SECOND_CUSTOMER, () -> new MailLogService().retrieveFromArchives(secondMailLogId)).getBizCustomer()));
		}
		finally {
			closeIndex(indexer);
		}
	}

	@Test
	void aSingleCustomerInstallationsReadsAreNotRestrictedAndKeepEachLinesCustomer() throws Exception {
		String harnessMailLogId = mailLog(null).getBizId();
		String secondMailLogId = runAs(SECOND_CUSTOMER, () -> mailLog(null).getBizId());
		commit();
		runJob();
		ArchiveLuceneIndexerSingleton indexer = ArchiveLuceneIndexerSingleton.getInstance();
		indexer.startup();
		try {
			index();
			UtilImpl.CUSTOMER = CUSTOMER;
			AbstractPersistence.get().setUser(UtilImpl.ARCHIVE_CONFIG.schedule().getUser());

			MailLog second = new MailLogService().retrieveFromArchives(secondMailLogId);

			assertAll(() -> assertEquals(Set.of(harnessMailLogId, secondMailLogId), listed(CUSTOMER, new ArchivedMailLogListModel<>())),
						() -> assertNotNull(second),
						() -> assertEquals(SECOND_CUSTOMER, second.getBizCustomer()));
		}
		finally {
			closeIndex(indexer);
		}
	}

	@Test
	void aLineThatIsNotABeanIsRefused() {
		assertThrows(IllegalArgumentException.class, () -> ArchiveRetriever.unmarshallLine("{\"bizCustomer\":\"" + CUSTOMER + "\"}"));
	}

	/**
	 * Indexes the archive files with the real job, as the persistence's user.
	 */
	private static void index() throws Exception {
		IndexArchivesJob index = new IndexArchivesJob();
		UtilImpl.inject(index);
		index.execute();
	}

	/**
	 * Closes the index, and empties the archived bean cache, which keys on file and offset, which the next test's
	 * files reuse.
	 */
	private static void closeIndex(ArchiveLuceneIndexerSingleton indexer) {
		indexer.shutdown();
		EXT.getCaching().getEHCache(ArchivedDocumentCacheConfig.CACHE_NAME, Serializable.class, Bean.class).clear();
	}

	/**
	 * The bizIds that an archived list model lists for a super user of the given customer.
	 */
	private static Set<String> listed(String customerName, ArchivedDocumentListModel<Bean> model) throws Exception {
		return runAs(customerName, () -> {
			model.postConstruct(CORE.getCustomer(), true);
			model.setStartRow(0);
			model.setEndRow(100);
			List<Bean> rows = model.fetch().getRows();
			assertNotNull(rows);
			Set<String> result = new TreeSet<>();
			for (Bean row : rows) {
				result.add(row.getBizId());
			}
			return result;
		});
	}

	/**
	 * Shows the shared time limit passing while a customer's pass runs: it is out of time once a pass has
	 * reported the rows it archived.
	 */
	public static class OutOfTimeAfterAPassJob extends ExportDocumentsToArchiveJob {
		@Override
		public boolean timesUp() {
			return getLog().stream().anyMatch(l -> l.startsWith(ARCHIVED_PREFIX));
		}
	}

	/**
	 * Builds an archive configuration of the given documents, with a small batch so that a few rows take several
	 * batches, scheduled as the harness customer's job user.
	 */
	private static ArchiveConfig archiveConfig(ArchiveDocConfig... docConfigs) {
		return new ArchiveConfig(120, BATCH_SIZE, List.of(docConfigs), ArchivedDocumentCacheConfig.DEFAULT,
									new ArchiveSchedule("", CUSTOMER, JOB_USER_NAME));
	}

	/**
	 * Runs the export job as the archive schedule's user, as the scheduler does.
	 */
	private static ExportDocumentsToArchiveJob runJob() throws Exception {
		AbstractPersistence.get().setUser(UtilImpl.ARCHIVE_CONFIG.schedule().getUser());
		return runJobAsTheCurrentUser();
	}

	/**
	 * Builds the export job, injects it as {@code ArchiveJob} does and runs it as the persistence's user.
	 */
	private static ExportDocumentsToArchiveJob runJobAsTheCurrentUser() throws Exception {
		ExportDocumentsToArchiveJob job = new ExportDocumentsToArchiveJob();
		UtilImpl.inject(job);
		job.execute();
		return job;
	}

	/**
	 * Saves an audit of a made-up row, not yet exported, in the persistence user's customer.
	 */
	private static Audit audit() {
		Audit result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.AUDIT);
		result.setArchiveTimestamp(null);
		result.setArchiveFilename(null);
		return CORE.getPersistence().save(result);
	}

	/**
	 * Saves a mail log in the persistence user's customer.
	 *
	 * @param archived	When it was exported, or null for a row not yet exported.
	 */
	private static MailLog mailLog(Timestamp archived) {
		MailLog result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.MAIL_LOG);
		result.setAttachments(null);
		result.setArchiveTimestamp(archived);
		result.setArchiveFilename((archived == null) ? null : "before.archive");
		return CORE.getPersistence().save(result);
	}

	/**
	 * Saves a mail log sent at the given time, not yet exported, in the persistence user's customer.
	 */
	private static MailLog mailLogAt(Instant sent) {
		MailLog result = mailLog(null);
		result.setTimestamp(new Timestamp(Date.from(sent)));
		return CORE.getPersistence().save(result);
	}

	/**
	 * Commits the fixtures, so that the job finds them as it would find another transaction's rows.
	 */
	private static void commit() {
		Persistence persistence = CORE.getPersistence();
		persistence.commit(false);
		persistence.begin();
	}

	/**
	 * Does some work as a super user of another customer, then goes back to the persistence's user.
	 */
	private static <T> T runAs(String customerName, Callable<T> work) throws Exception {
		AbstractPersistence persistence = AbstractPersistence.get();
		User user = persistence.getUser();
		SuperUser other = new SuperUser();
		other.setCustomerName(customerName);
		other.setName(USER);
		other.setId(USER);
		persistence.setUser(other);
		try {
			return work.call();
		}
		finally {
			persistence.setUser(user);
		}
	}

	/**
	 * The customer that each row's Lucene document in the index of the given document type is indexed under.
	 */
	@SuppressWarnings("resource") // the indexer owns the directory and closes it at shutdown
	private static Map<String, String> indexedCustomers(ArchiveDocConfig config, String... ids) throws IOException {
		Map<String, String> result = new TreeMap<>();
		Directory directory = ArchiveLuceneIndexerSingleton.getInstance()
															.getLuceneConfigs()
															.get(config)
															.indexDirectory();
		try (DirectoryReader reader = DirectoryReader.open(directory)) {
			IndexSearcher searcher = new IndexSearcher(reader);
			for (String id : ids) {
				ScoreDoc[] hits = searcher.search(new TermQuery(new Term(Bean.DOCUMENT_ID, id)), 2).scoreDocs;
				assertEquals(1, hits.length, id);
				result.put(id, reader.storedFields().document(hits[0].doc).get(IndexArchivesJob.CUSTOMER_FIELD));
			}
		}
		return result;
	}

	/**
	 * The archive files of a document, by name.
	 */
	private static List<Path> archiveFiles(ArchiveDocConfig config) throws IOException {
		Path dir = config.getArchiveDirectory();
		if (! Files.isDirectory(dir)) {
			return List.of();
		}
		try (Stream<Path> files = Files.list(dir)) {
			return files.filter(f -> f.getFileName().toString().endsWith(ArchiveUtils.ARCHIVE_FILE_SUFFIX)).sorted().toList();
		}
	}

	/**
	 * The one archive file of a document, which is named after the document and the day.
	 */
	private static Path onlyArchiveFile(ArchiveDocConfig config, String prefix) throws IOException {
		List<Path> files = archiveFiles(config);
		assertEquals(1, files.size(), files.toString());
		Path result = files.get(0);
		String name = result.getFileName().toString();
		assertTrue(name.matches(prefix + "-\\d{4}-\\d{2}-\\d{2}\\.archive"), name);
		return result;
	}

	private static List<String> lines(Path file) throws IOException {
		return Files.readAllLines(file, ArchiveUtils.ARCHIVE_CHARSET);
	}

	/**
	 * Reads each line of an archive file as plain JSON, without metadata, so that only what the line holds is seen.
	 */
	private static List<Map<String, Object>> values(Path file) throws Exception {
		List<Map<String, Object>> result = new ArrayList<>();
		for (String line : lines(file)) {
			@SuppressWarnings("unchecked")
			Map<String, Object> value = (Map<String, Object>) JSON.unmarshall(line);
			assertNotNull(value, line);
			result.add(value);
		}
		return result;
	}

	private static Set<String> lineIds(Path file) throws Exception {
		Set<String> result = new TreeSet<>();
		for (Map<String, Object> value : values(file)) {
			result.add((String) value.get(Bean.DOCUMENT_ID));
		}
		return result;
	}

	/**
	 * The customer named on each line, by the line's bizId.
	 */
	private static Map<String, Object> lineCustomers(Path file) throws Exception {
		Map<String, Object> result = new TreeMap<>();
		for (Map<String, Object> value : values(file)) {
			result.put((String) value.get(Bean.DOCUMENT_ID), value.get(Bean.CUSTOMER_NAME));
		}
		return result;
	}

	/**
	 * Asserts that each row is marked as exported now to the given file, read by SQL, which sees every customer.
	 */
	private static void assertMarked(ArchiveDocConfig config, List<String> ids, Path file) {
		Instant start = Instant.now().minus(Duration.ofMinutes(1));
		for (String id : ids) {
			assertEquals(file.getFileName().toString(), archiveFilename(config, id), id);
			Date archived = CORE.getPersistence()
									.newSQL("select archiveTimestamp from " + table(config) + " where bizId = :id")
									.putParameter("id", id, false)
									.scalarResult(Date.class);
			assertNotNull(archived, id);
			assertTrue(archived.toInstant().isAfter(start), id);
		}
	}

	private static String archiveFilename(ArchiveDocConfig config, String id) {
		return CORE.getPersistence()
					.newSQL("select archiveFilename from " + table(config) + " where bizId = :id")
					.putParameter("id", id, false)
					.scalarResult(String.class);
	}

	private static long count(ArchiveDocConfig config, String id) {
		Number result = CORE.getPersistence()
								.newSQL("select count(*) from " + table(config) + " where bizId = :id")
								.putParameter("id", id, false)
								.scalarResult(Number.class);
		assertNotNull(result);
		return result.longValue();
	}

	private static String table(ArchiveDocConfig config) {
		return (config == AUDIT_CONFIG) ? "ADM_Audit" : "ADM_MailLog";
	}

	/**
	 * The job's log lines that report how many rows of a document were archived, one for each document in each pass.
	 */
	private static List<String> archivedLines(ExportDocumentsToArchiveJob job) {
		return job.getLog().stream().filter(l -> l.startsWith(ARCHIVED_PREFIX)).toList();
	}
}
