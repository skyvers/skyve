package org.skyve.impl.archive.job;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.File;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Date;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.stream.Stream;

import org.apache.lucene.document.Document;
import org.apache.lucene.document.Field.Store;
import org.apache.lucene.document.StringField;
import org.apache.lucene.index.DirectoryReader;
import org.apache.lucene.index.IndexWriter;
import org.apache.lucene.index.IndexWriterConfig;
import org.apache.lucene.index.Term;
import org.apache.lucene.search.IndexSearcher;
import org.apache.lucene.search.TermQuery;
import org.apache.lucene.store.ByteBuffersDirectory;
import org.apache.lucene.store.Directory;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.junit.jupiter.api.io.TempDir;
import org.skyve.CORE;
import org.skyve.archive.support.CorruptArchiveError.Resolution;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.archive.support.ArchiveLuceneIndexerSingleton;
import org.skyve.impl.archive.support.ArchiveLuceneIndexerSingleton.LuceneConfig;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.UtilImpl.ArchiveConfig;
import org.skyve.impl.util.UtilImpl.ArchiveConfig.ArchiveDocConfig;
import org.skyve.persistence.Persistence;
import org.skyve.util.DataBuilder;
import org.skyve.util.FileUtil;
import org.skyve.util.test.SkyveFixture.FixtureType;

import modules.admin.domain.AdminDocument;
import modules.admin.domain.Audit;
import modules.admin.domain.CorruptArchiveError;
import util.AbstractH2TestTruncate;

/**
 * Runs the real {@link RecoverArchiveJob} over H2, as the harness user and injected as {@code ArchiveJob} injects it.
 * A Corrupt Archive Error's file name is data that a user with create or update on the document can enter (DevOps
 * could before Skyve 12), so the job acts only on a plain {@code .archive} file name in the document's archive
 * directory. Any other name fails the error, and no file, archive mark or index entry is touched.
 */
@SuppressWarnings("static-method")
class RecoverArchiveJobH2Test extends AbstractH2TestTruncate {
	private static final ArchiveDocConfig AUDIT_CONFIG = new ArchiveDocConfig(AdminDocument.AUDIT, "audit-archive", 7);
	private static final String LINES = "archived lines";
	private static final String OTHER_FILE = "audit-2026-01-02.archive";

	@TempDir
	Path outside;

	private ArchiveConfig originalConfig;

	/**
	 * Configures the archive of audits, makes its directory, and gives it an index in memory.
	 */
	@BeforeEach
	@SuppressWarnings("resource") // the indexer owns the writer and its directory, and restoreArchive has it close them
	void configureArchive() throws IOException {
		originalConfig = UtilImpl.ARCHIVE_CONFIG;
		UtilImpl.ARCHIVE_CONFIG = new ArchiveConfig(120, 100, List.of(AUDIT_CONFIG), ArchiveConfig.DISABLED.cacheConfig(),
														ArchiveConfig.DISABLED.schedule());
		Files.createDirectories(AUDIT_CONFIG.getArchiveDirectory());
		Directory directory = new ByteBuffersDirectory();
		ArchiveLuceneIndexerSingleton.getInstance().addIndexWriter(AUDIT_CONFIG, new IndexWriter(directory, new IndexWriterConfig()), directory);
	}

	/**
	 * Restores the archive configuration, closes the index and removes the archive files.
	 */
	@AfterEach
	void restoreArchive() throws IOException {
		UtilImpl.ARCHIVE_CONFIG = originalConfig;
		ArchiveLuceneIndexerSingleton.getInstance().removeIndexWriter(AUDIT_CONFIG);
		File archive = Path.of(UtilImpl.CONTENT_DIRECTORY, "archive").toFile();
		if (archive.exists()) {
			FileUtil.delete(archive);
		}
	}

	/**
	 * Each name below reaches a file that is not directly in the document's archive directory, or is not an archive
	 * file. Each file stays where it is, its rows stay marked as archived in it, its index entries stay, and the error
	 * is failed.
	 */
	@Test
	void recoveryTouchesNoFileOutsideTheArchiveDirectory() throws Exception {
		Path directory = AUDIT_CONFIG.getArchiveDirectory().toRealPath();
		Path relative = file(outside.toRealPath().resolve("relative.archive"));
		Path absolute = file(outside.toRealPath().resolve("absolute.archive"));
		Map<String, Path> files = new LinkedHashMap<>();
		files.put(directory.relativize(relative).toString(), relative);
		files.put(absolute.toString(), absolute);
		files.put("sub/decoy.archive", file(directory.resolve("sub").resolve("decoy.archive")));
		files.put("decoy.txt", file(directory.resolve("decoy.txt")));
		Map<String, String> auditIds = new LinkedHashMap<>();
		Map<String, String> errorIds = new LinkedHashMap<>();
		for (String name : files.keySet()) {
			auditIds.put(name, archivedAudit(name));
			errorIds.put(name, error(name));
		}
		commit();

		RecoverArchiveJob job = runJob();

		List<Executable> assertions = new ArrayList<>();
		for (Map.Entry<String, Path> entry : files.entrySet()) {
			String name = entry.getKey();
			Path file = entry.getValue();
			assertions.add(() -> assertEquals(LINES, Files.readString(file), name));
			assertions.add(() -> assertFalse(Files.exists(file.resolveSibling(file.getFileName() + ".0.corrupt")), name));
			assertions.add(() -> assertEquals(name, archiveFilename(auditIds.get(name)), name));
			assertions.add(() -> assertNotNull(archiveTimestamp(auditIds.get(name)), name));
			assertions.add(() -> assertEquals(1, indexEntries(IndexArchivesJob.FILENAME_FIELD, name), name));
			assertions.add(() -> assertEquals(1, indexEntries(IndexArchivesJob.PROGRESS_FILENAME_FIELD, name), name));
			assertions.add(() -> assertEquals(Resolution.failed.toCode(), resolution(errorIds.get(name)), name));
			assertions.add(() -> assertTrue(job.getLog().stream().anyMatch(l -> l.contains("'" + name + "' is not an archive file name")),
												job.getLog().toString()));
		}
		assertAll(assertions);
	}

	/**
	 * A plain archive file name in the document's archive directory is recovered as it always has been: the file is
	 * renamed, its rows' marks are cleared, its index entries are deleted, and the error is resolved. Another file's
	 * rows and entries stay.
	 */
	@Test
	void aPlainArchiveNameInTheDocumentsArchiveDirectoryIsRecovered() throws Exception {
		String name = "audit-2026-01-01.archive";
		Path directory = AUDIT_CONFIG.getArchiveDirectory();
		Path file = file(directory.resolve(name));
		String auditId = archivedAudit(name);
		String otherAuditId = archivedAudit(OTHER_FILE);
		String errorId = error(name);
		commit();

		RecoverArchiveJob job = runJob();

		assertAll(() -> assertFalse(Files.exists(file)),
					() -> assertEquals(LINES, Files.readString(directory.resolve(name + ".0.corrupt"))),
					() -> assertNull(archiveFilename(auditId)),
					() -> assertNull(archiveTimestamp(auditId)),
					() -> assertEquals(OTHER_FILE, archiveFilename(otherAuditId)),
					() -> assertEquals(0, indexEntries(IndexArchivesJob.FILENAME_FIELD, name)),
					() -> assertEquals(0, indexEntries(IndexArchivesJob.PROGRESS_FILENAME_FIELD, name)),
					() -> assertEquals(1, indexEntries(IndexArchivesJob.FILENAME_FIELD, OTHER_FILE)),
					() -> assertEquals(Resolution.resolved.toCode(), resolution(errorId)),
					() -> assertTrue(job.getLog().contains("Revert soft-delete modified 1 rows"), job.getLog().toString()));
	}

	/**
	 * A file system that ignores case, or Unicode normalisation (macOS's, by default), finds a file by a variant of its
	 * name, which its rows' archive marks and index entries do not have. Such a variant fails its error, and the file,
	 * its marks and its entries stay. On a file system that minds both, the variants name no file and fail as well.
	 */
	@Test
	void aVariantOfARealFilesNameFailsAndTouchesNothing() throws Exception {
		String name = "audit-2026-01-01.archive";
		String composed = "audit-caf\u00e9-2026-01-01.archive";
		Path directory = AUDIT_CONFIG.getArchiveDirectory();
		Path file = file(directory.resolve(name));
		Path composedFile = file(directory.resolve(composed));
		String auditId = archivedAudit(name);
		String composedAuditId = archivedAudit(composed);
		String upperId = error("AUDIT-2026-01-01.archive");
		String decomposedId = error("audit-cafe\u0301-2026-01-01.archive");
		commit();

		runJob();

		assertAll(() -> assertEquals(LINES, Files.readString(file)),
					() -> assertEquals(LINES, Files.readString(composedFile)),
					() -> assertEquals(List.of(name, composed), fileNames(directory)),
					() -> assertEquals(name, archiveFilename(auditId)),
					() -> assertEquals(composed, archiveFilename(composedAuditId)),
					() -> assertEquals(1, indexEntries(IndexArchivesJob.FILENAME_FIELD, name)),
					() -> assertEquals(1, indexEntries(IndexArchivesJob.PROGRESS_FILENAME_FIELD, name)),
					() -> assertEquals(1, indexEntries(IndexArchivesJob.FILENAME_FIELD, composed)),
					() -> assertEquals(1, indexEntries(IndexArchivesJob.PROGRESS_FILENAME_FIELD, composed)),
					() -> assertEquals(Resolution.failed.toCode(), resolution(upperId)),
					() -> assertEquals(Resolution.failed.toCode(), resolution(decomposedId)));
	}

	/**
	 * A name that is no path at all, one that is an archive file name not in the directory, and a module and document
	 * that are not configured each fail their error, and the job's log shows them without their control characters, so
	 * that they cannot forge a line of it.
	 */
	@Test
	void aNameWithControlCharactersFailsAndIsLoggedWithoutThem() throws Exception {
		String noPath = "no\u0000path.archive";
		String forged = "missing\nRecovery done.archive";
		String noPathId = error(noPath);
		String forgedId = error(forged);
		String forgedDocumentId = error("admin\nRecovery done", "Audit\r", "audit-2026-01-01.archive");
		commit();

		RecoverArchiveJob job = runJob();

		assertAll(() -> assertEquals(Resolution.failed.toCode(), resolution(noPathId)),
					() -> assertEquals(Resolution.failed.toCode(), resolution(forgedId)),
					() -> assertEquals(Resolution.failed.toCode(), resolution(forgedDocumentId)),
					() -> assertTrue(job.getLog().stream().anyMatch(l -> l.contains("admin_Recovery done.Audit_")),
										job.getLog().toString()),
					() -> assertTrue(job.getLog().stream().anyMatch(l -> l.contains("'no_path.archive' is not an archive file name")),
										job.getLog().toString()),
					() -> assertTrue(job.getLog().stream().anyMatch(l -> l.contains("missing_Recovery done.archive")),
										job.getLog().toString()),
					() -> assertTrue(job.getLog().stream().noneMatch(l -> l.matches("(?s).*\\p{Cntrl}.*")), job.getLog().toString()));
	}

	/**
	 * A real archive file whose name has a control character is recovered, and the job's log shows its name without it.
	 */
	@Test
	void aRecoveredNameIsLoggedWithoutItsControlCharacters() throws Exception {
		String name = "audit\n2026-01-01.archive";
		Path directory = AUDIT_CONFIG.getArchiveDirectory();
		Path file = file(directory.resolve(name));
		String errorId = error(name);
		commit();

		RecoverArchiveJob job = runJob();

		assertAll(() -> assertFalse(Files.exists(file)),
					() -> assertEquals(LINES, Files.readString(directory.resolve(name + ".0.corrupt"))),
					() -> assertEquals(Resolution.resolved.toCode(), resolution(errorId)),
					() -> assertTrue(job.getLog().contains("Starting recovery on audit_2026-01-01.archive"), job.getLog().toString()),
					() -> assertTrue(job.getLog().stream().noneMatch(l -> l.matches("(?s).*\\p{Cntrl}.*")), job.getLog().toString()));
	}

	/**
	 * With a second {@code archive.documents} entry for audits, in a directory of its own, an error of a file that is
	 * only in the second entry's directory is recovered there, rather than looked for in the first entry's only.
	 */
	@Test
	@SuppressWarnings("resource") // the indexer owns the writer and its directory, and the test has it close them
	void aFileInTheDirectoryOfASecondEntryForTheDocumentIsRecoveredThere() throws Exception {
		String name = "audit-2026-01-01.archive";
		ArchiveDocConfig second = new ArchiveDocConfig(AdminDocument.AUDIT, "audit-archive-2", 1);
		UtilImpl.ARCHIVE_CONFIG = new ArchiveConfig(120, 100, List.of(AUDIT_CONFIG, second), ArchiveConfig.DISABLED.cacheConfig(),
														ArchiveConfig.DISABLED.schedule());
		Directory index = new ByteBuffersDirectory();
		ArchiveLuceneIndexerSingleton.getInstance().addIndexWriter(second, new IndexWriter(index, new IndexWriterConfig()), index);
		try {
			Path file = file(second.getArchiveDirectory().resolve(name));
			Files.createDirectories(AUDIT_CONFIG.getArchiveDirectory());
			String auditId = archivedAudit(name);
			String errorId = error(name);
			commit();

			runJob();

			assertAll(() -> assertFalse(Files.exists(file)),
						() -> assertEquals(LINES, Files.readString(second.getArchiveDirectory().resolve(name + ".0.corrupt"))),
						() -> assertNull(archiveFilename(auditId)),
						() -> assertEquals(Resolution.resolved.toCode(), resolution(errorId)));
		}
		finally {
			ArchiveLuceneIndexerSingleton.getInstance().removeIndexWriter(second);
		}
	}

	/**
	 * A file name that is in the directories of two {@code archive.documents} entries for audits does not say which
	 * file is corrupt, so its error fails, and both files, the rows archived under the name and its index entries stay.
	 */
	@Test
	@SuppressWarnings("resource") // the indexer owns the writer and its directory, and the test has it close them
	void aNameInTheDirectoriesOfTwoEntriesForTheDocumentFailsAndTouchesNothing() throws Exception {
		String name = "audit-2026-01-01.archive";
		ArchiveDocConfig second = new ArchiveDocConfig(AdminDocument.AUDIT, "audit-archive-2", 1);
		UtilImpl.ARCHIVE_CONFIG = new ArchiveConfig(120, 100, List.of(AUDIT_CONFIG, second), ArchiveConfig.DISABLED.cacheConfig(),
														ArchiveConfig.DISABLED.schedule());
		Directory index = new ByteBuffersDirectory();
		ArchiveLuceneIndexerSingleton.getInstance().addIndexWriter(second, new IndexWriter(index, new IndexWriterConfig()), index);
		try {
			Path first = file(AUDIT_CONFIG.getArchiveDirectory().resolve(name));
			Path other = file(second.getArchiveDirectory().resolve(name));
			String auditId = archivedAudit(name);
			String errorId = error(name);
			commit();

			RecoverArchiveJob job = runJob();

			assertAll(() -> assertTrue(Files.exists(first)),
						() -> assertTrue(Files.exists(other)),
						() -> assertEquals(name, archiveFilename(auditId)),
						() -> assertEquals(1, indexEntries(IndexArchivesJob.FILENAME_FIELD, name)),
						() -> assertEquals(Resolution.failed.toCode(), resolution(errorId)),
						() -> assertTrue(job.getLog().stream().anyMatch(l -> l.contains("is in the archive directories of 2 entries")),
											job.getLog().toString()));
		}
		finally {
			ArchiveLuceneIndexerSingleton.getInstance().removeIndexWriter(second);
		}
	}

	/**
	 * The names of the files in a directory, in order.
	 */
	private static List<String> fileNames(Path directory) throws IOException {
		try (Stream<Path> files = Files.list(directory)) {
			return files.filter(Files::isRegularFile).map(f -> f.getFileName().toString()).sorted().toList();
		}
	}

	/**
	 * Runs the recovery job as the persistence's user, injected as {@code ArchiveJob} injects it.
	 */
	private static RecoverArchiveJob runJob() throws Exception {
		RecoverArchiveJob job = new RecoverArchiveJob();
		UtilImpl.inject(job);
		job.execute();
		return job;
	}

	/**
	 * Writes some lines to a file, making its directory.
	 */
	private static Path file(Path file) throws IOException {
		Files.createDirectories(file.getParent());
		Files.writeString(file, LINES);
		return file;
	}

	/**
	 * Saves an audit marked as archived in the given file, and indexes it and the file's progress under that name.
	 *
	 * @return	The audit's bizId.
	 */
	@SuppressWarnings("resource") // the indexer owns the writer
	private static String archivedAudit(String filename) throws IOException {
		Audit audit = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.AUDIT);
		audit.setArchiveFilename(filename);
		audit.setArchiveTimestamp(new Timestamp());
		String result = CORE.getPersistence().save(audit).getBizId();
		IndexWriter writer = index().indexWriter();
		writer.addDocument(indexEntry(IndexArchivesJob.FILENAME_FIELD, filename));
		writer.addDocument(indexEntry(IndexArchivesJob.PROGRESS_FILENAME_FIELD, filename));
		writer.commit();
		return result;
	}

	/**
	 * The audit index that the test gave the indexer.
	 */
	private static LuceneConfig index() {
		LuceneConfig result = ArchiveLuceneIndexerSingleton.getInstance().getLuceneConfigs().get(AUDIT_CONFIG);
		assertNotNull(result);
		return result;
	}

	private static Document indexEntry(String field, String filename) {
		Document result = new Document();
		result.add(new StringField(field, filename, Store.YES));
		return result;
	}

	/**
	 * Saves an unresolved Corrupt Archive Error of an audit archive file, as a user with create on the document can.
	 *
	 * @return	The error's bizId.
	 */
	private static String error(String filename) {
		return error(AdminDocument.AUDIT.moduleName(), AdminDocument.AUDIT.documentName(), filename);
	}

	/**
	 * Saves an unresolved Corrupt Archive Error of the given document's archive file, as a user with create on the document can.
	 *
	 * @return	The error's bizId.
	 */
	private static String error(String module, String document, String filename) {
		CorruptArchiveError error = CorruptArchiveError.newInstance();
		error.setArchiveTypeModule(module);
		error.setArchiveTypeDocument(document);
		error.setFilename(filename);
		error.setTimestamp(new Timestamp(new Date()));
		error.setResolution(Resolution.unresolved);
		return CORE.getPersistence().save(error).getBizId();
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
	 * How many entries the audit index has with the given file name in the given field.
	 */
	private static int indexEntries(String field, String filename) throws IOException {
		try (DirectoryReader reader = DirectoryReader.open(index().indexDirectory())) {
			return new IndexSearcher(reader).count(new TermQuery(new Term(field, filename)));
		}
	}

	private static String archiveFilename(String auditId) {
		return CORE.getPersistence()
					.newSQL("select archiveFilename from ADM_Audit where bizId = :id")
					.putParameter("id", auditId, false)
					.scalarResult(String.class);
	}

	private static Date archiveTimestamp(String auditId) {
		return CORE.getPersistence()
					.newSQL("select archiveTimestamp from ADM_Audit where bizId = :id")
					.putParameter("id", auditId, false)
					.scalarResult(Date.class);
	}

	private static String resolution(String errorId) {
		return CORE.getPersistence()
					.newSQL("select resolution from ADM_CorruptArchiveError where bizId = :id")
					.putParameter("id", errorId, false)
					.scalarResult(String.class);
	}
}
