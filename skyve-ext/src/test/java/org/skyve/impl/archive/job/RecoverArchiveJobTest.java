package org.skyve.impl.archive.job;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import java.io.IOException;
import java.lang.reflect.Constructor;
import java.lang.reflect.Field;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.nio.file.Files;
import java.nio.file.LinkOption;
import java.nio.file.Path;
import java.nio.file.attribute.PosixFilePermissions;
import java.util.Collection;
import java.util.List;
import java.util.concurrent.atomic.AtomicBoolean;

import org.apache.lucene.analysis.core.KeywordAnalyzer;
import org.apache.lucene.document.Document;
import org.apache.lucene.document.Field.Store;
import org.apache.lucene.document.StringField;
import org.apache.lucene.index.DirectoryReader;
import org.apache.lucene.index.IndexWriter;
import org.apache.lucene.index.IndexWriterConfig;
import org.apache.lucene.index.Term;
import org.apache.lucene.search.IndexSearcher;
import org.apache.lucene.search.Query;
import org.apache.lucene.search.TermQuery;
import org.apache.lucene.store.ByteBuffersDirectory;
import org.apache.lucene.store.Directory;
import org.apache.lucene.store.FilterDirectory;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.skyve.archive.support.CorruptArchiveError;
import org.skyve.archive.support.CorruptArchiveError.Resolution;
import org.skyve.impl.archive.support.ArchiveLuceneIndexerSingleton;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.UtilImpl.ArchiveConfig;
import org.skyve.impl.util.UtilImpl.ArchiveConfig.ArchiveDocConfig;
import org.skyve.persistence.DocumentFilter;
import org.skyve.persistence.DocumentQuery;
import org.skyve.persistence.Persistence;

@SuppressWarnings("static-method")
class RecoverArchiveJobTest {
	private final ArchiveConfig originalArchiveConfig = UtilImpl.ARCHIVE_CONFIG;
	private final String originalContentDirectory = UtilImpl.CONTENT_DIRECTORY;

	@TempDir
	Path tempDir;

	@AfterEach
	void afterEach() {
		UtilImpl.ARCHIVE_CONFIG = originalArchiveConfig;
		UtilImpl.CONTENT_DIRECTORY = originalContentDirectory;
	}

	@Test
	void undoSoftDeleteSQLFormatsArchiveColumns() throws Exception {
		RecoverArchiveJob job = new RecoverArchiveJob();

		assertEquals("""
				update ADM_Audit
				  set  archiveTimestamp = null
				      ,archiveFilename = null
				where archiveFilename = :filename
				""", invokeUndoSoftDeleteSQL(job, "ADM_Audit"));
	}

	@Test
	void chooseDestinationPathUsesFirstAvailableCorruptSuffix() throws Exception {
		RecoverArchiveJob job = new RecoverArchiveJob();
		Path archive = tempDir.resolve("audit.archive");
		Files.createFile(archive);
		Files.createFile(tempDir.resolve("audit.archive.0.corrupt"));

		Path destination = invokeChooseDestinationPath(job, archive);

		assertEquals(tempDir.resolve("audit.archive.1.corrupt"), destination);
	}

	@Test
	void chooseDestinationPathThrowsWhenAllSuffixesExist() throws Exception {
		RecoverArchiveJob job = new RecoverArchiveJob();
		Path archive = tempDir.resolve("audit.archive");
		Files.createFile(archive);
		for (int i = 0; i < 100; i++) {
			Files.createFile(tempDir.resolve("audit.archive." + i + ".corrupt"));
		}

		InvocationTargetException thrown = assertThrows(InvocationTargetException.class,
				() -> chooseDestinationPathMethod().invoke(job, archive));

		assertEquals("Unable to find destination path for corrupt archive: " + archive, thrown.getCause().getMessage());
	}

	@Test
	void renameArchiveMovesFileToChosenDestination() throws Exception {
		RecoverArchiveJob job = new RecoverArchiveJob();
		Path archive = tempDir.resolve("audit.archive");
		Files.writeString(archive, "corrupt");

		invokeRenameArchive(job, archive);

		assertFalse(Files.exists(archive));
		assertEquals("corrupt", Files.readString(tempDir.resolve("audit.archive.0.corrupt")));
		assertTrue(job.getLog().get(0).contains("Renaming corrupted archive file"));
	}

	/**
	 * A symbolic link in the archive directory is renamed itself, so the file it points to, which may be outside the
	 * directory, is left as it is.
	 */
	@Test
	void renameArchiveRenamesALinkAndLeavesTheFileItPointsTo() throws Exception {
		RecoverArchiveJob job = new RecoverArchiveJob();
		Path target = Files.writeString(tempDir.resolve("outside.txt"), "outside");
		Path directory = Files.createDirectory(tempDir.resolve("archive"));
		Path link = Files.createSymbolicLink(directory.resolve("audit.archive"), target);

		invokeRenameArchive(job, link);

		assertAll(() -> assertEquals("outside", Files.readString(target)),
					() -> assertFalse(Files.exists(link, LinkOption.NOFOLLOW_LINKS)),
					() -> assertEquals(target, Files.readSymbolicLink(directory.resolve("audit.archive.0.corrupt"))));
	}

	@Test
	void isArchiveFileTakesARegularFileAndNotAMissingOne() throws Exception {
		Path archive = Files.createFile(tempDir.resolve("audit.archive"));

		assertAll(() -> assertTrue(invokeIsArchiveFile(archive)),
					() -> assertFalse(invokeIsArchiveFile(tempDir.resolve("missing.archive"))));
	}

	/**
	 * A file found in a directory that cannot be listed cannot be shown to have exactly its name there, so it fails.
	 */
	@Test
	void isArchiveFileRejectsAFileWhoseDirectoryCannotBeListed() throws Exception {
		Path directory = Files.createDirectory(tempDir.resolve("archive"));
		Path archive = Files.createFile(directory.resolve("audit.archive"));
		// search but not read, so the file is found but its directory is not listed
		Files.setPosixFilePermissions(directory, PosixFilePermissions.fromString("-wx------"));
		try {
			InvocationTargetException thrown = assertThrows(InvocationTargetException.class,
					() -> isArchiveFileMethod().invoke(null, archive));

			assertAll(() -> assertTrue(Files.isRegularFile(archive)),
						() -> assertEquals("Unable to list the directory of " + archive, thrown.getCause().getMessage()),
						() -> assertTrue(thrown.getCause().getCause() instanceof IOException));
		}
		finally {
			Files.setPosixFilePermissions(directory, PosixFilePermissions.fromString("rwx------"));
		}
	}

	/**
	 * Entries for a document that share a directory find the same file, which is that of the first of them.
	 */
	@Test
	void findArchiveFileTakesAFileInADirectoryThatTwoEntriesShareAsTheFirstsFile() throws Exception {
		RecoverArchiveJob job = new RecoverArchiveJob();
		UtilImpl.CONTENT_DIRECTORY = tempDir.toString();
		ArchiveDocConfig first = new ArchiveDocConfig("admin", "Audit", "audit", 30);
		ArchiveDocConfig second = new ArchiveDocConfig("admin", "Audit", "audit", 7);
		UtilImpl.ARCHIVE_CONFIG = new ArchiveConfig(10, 100, List.of(first, second), ArchiveConfig.DISABLED.cacheConfig(),
				ArchiveConfig.DISABLED.schedule());
		Path archive = Files.createDirectories(first.getArchiveDirectory()).resolve("audit-2026-01-01.archive");
		Files.createFile(archive);
		CorruptArchiveError error = mock(CorruptArchiveError.class);
		when(error.getArchiveTypeModule()).thenReturn("admin");
		when(error.getArchiveTypeDocument()).thenReturn("Audit");

		Object found = findArchiveFileMethod().invoke(job, error, "audit-2026-01-01.archive");

		assertAll(() -> assertEquals(first, recordComponent(found, "config")),
					() -> assertEquals(archive.normalize(), recordComponent(found, "path")));
	}

	@Test
	void recoveryExceptionConstructorsPreserveMessageAndCause() throws Exception {
		Throwable cause = new IllegalStateException("root");
		RuntimeException messageOnly = newRecoveryException("message");
		RuntimeException withCause = newRecoveryException("message", cause);

		assertEquals("message", messageOnly.getMessage());
		assertEquals("message", withCause.getMessage());
		assertSame(cause, withCause.getCause());
	}

	@Test
	void listUnresolvedErrorsBuildsResolutionFilter() throws Exception {
		RecoverArchiveJob job = new RecoverArchiveJob();
		Persistence persistence = mock(Persistence.class);
		DocumentQuery query = mock(DocumentQuery.class);
		DocumentFilter filter = mock(DocumentFilter.class);
		CorruptArchiveError error = mock(CorruptArchiveError.class);
		when(persistence.newDocumentQuery(CorruptArchiveError.MODULE_NAME, CorruptArchiveError.DOCUMENT_NAME)).thenReturn(query);
		when(query.getFilter()).thenReturn(filter);
		when(filter.addEquals(CorruptArchiveError.resolutionPropertyName, Resolution.unresolved)).thenReturn(filter);
		when(query.beanResults()).thenReturn(List.of(error));
		setPersistence(job, persistence);

		assertEquals(List.of(error), invokeListUnresolvedErrors(job));
		verify(filter).addEquals(CorruptArchiveError.resolutionPropertyName, Resolution.unresolved);
	}

	@Test
	void findConfigsReturnsEveryEntryForTheDocumentInOrder() throws Exception {
		ArchiveDocConfig audit = new ArchiveDocConfig("admin", "Audit", "audit", 30);
		ArchiveDocConfig mailLog = new ArchiveDocConfig("admin", "MailLog", "mail", 30);
		ArchiveDocConfig shortAudit = new ArchiveDocConfig("admin", "Audit", "audit-short", 7);
		UtilImpl.ARCHIVE_CONFIG = new ArchiveConfig(10, 100, List.of(audit, mailLog, shortAudit), ArchiveConfig.DISABLED.cacheConfig(),
				ArchiveConfig.DISABLED.schedule());
		CorruptArchiveError error = mock(CorruptArchiveError.class);
		when(error.getArchiveTypeModule()).thenReturn("admin");
		when(error.getArchiveTypeDocument()).thenReturn("Audit");

		assertEquals(List.of(audit, shortAudit), invokeFindConfigs(error));
	}

	@Test
	void findConfigsThrowsWhenNoEntryIsForTheDocument() {
		CorruptArchiveError error = mock(CorruptArchiveError.class);
		when(error.getArchiveTypeModule()).thenReturn("admin");
		when(error.getArchiveTypeDocument()).thenReturn("Audit");

		for (ArchiveConfig config : new ArchiveConfig[] {ArchiveConfig.DISABLED,
															new ArchiveConfig(10, 100, null, ArchiveConfig.DISABLED.cacheConfig(),
																				ArchiveConfig.DISABLED.schedule())}) {
			UtilImpl.ARCHIVE_CONFIG = config;
			InvocationTargetException thrown = assertThrows(InvocationTargetException.class,
					() -> findConfigsMethod().invoke(null, error));

			assertEquals("Unable to find archive config for admin.Audit", thrown.getCause().getMessage());
		}
	}

	@Test
	void attemptRecoveryRejectsMissingConfiguredArchiveFileBeforeLocking() {
		RecoverArchiveJob job = new RecoverArchiveJob();
		UtilImpl.CONTENT_DIRECTORY = tempDir.toString();
		ArchiveDocConfig docConfig = new ArchiveDocConfig("admin", "Audit", "audit", 30);
		UtilImpl.ARCHIVE_CONFIG = new ArchiveConfig(10, 100, List.of(docConfig), ArchiveConfig.DISABLED.cacheConfig(),
				ArchiveConfig.DISABLED.schedule());
		CorruptArchiveError error = mock(CorruptArchiveError.class);
		when(error.getBizKey()).thenReturn("audit-1");
		when(error.getArchiveTypeModule()).thenReturn("admin");
		when(error.getArchiveTypeDocument()).thenReturn("Audit");
		when(error.getFilename()).thenReturn("missing.archive");

		InvocationTargetException thrown = assertThrows(InvocationTargetException.class,
				() -> attemptRecoveryMethod().invoke(job, error));

		assertTrue(thrown.getCause().getMessage().contains("Corrupt archive path"));
		assertEquals(thrown.getCause().getMessage(), job.getLog().get(0));
	}

	@Test
	void executeMarksErrorFailedWhenRecoveryThrows() throws Exception {
		RecoverArchiveJob job = new RecoverArchiveJob();
		UtilImpl.CONTENT_DIRECTORY = tempDir.toString();
		ArchiveDocConfig docConfig = new ArchiveDocConfig("admin", "Audit", "audit", 30);
		UtilImpl.ARCHIVE_CONFIG = new ArchiveConfig(10, 100, List.of(docConfig), ArchiveConfig.DISABLED.cacheConfig(),
				ArchiveConfig.DISABLED.schedule());
		Persistence persistence = mock(Persistence.class);
		DocumentQuery query = mock(DocumentQuery.class);
		DocumentFilter filter = mock(DocumentFilter.class);
		CorruptArchiveError error = mock(CorruptArchiveError.class);
		when(persistence.newDocumentQuery(CorruptArchiveError.MODULE_NAME, CorruptArchiveError.DOCUMENT_NAME)).thenReturn(query);
		when(query.getFilter()).thenReturn(filter);
		when(filter.addEquals(CorruptArchiveError.resolutionPropertyName, Resolution.unresolved)).thenReturn(filter);
		when(query.beanResults()).thenReturn(List.of(error));
		when(error.getBizKey()).thenReturn("audit-1");
		when(error.getArchiveTypeModule()).thenReturn("admin");
		when(error.getArchiveTypeDocument()).thenReturn("Audit");
		when(error.getFilename()).thenReturn("missing.archive");
		setPersistence(job, persistence);

		job.execute();

		assertEquals("1 errors to resolve", job.getLog().get(0));
		assertTrue(job.getLog().stream()
						.anyMatch(message -> message.startsWith("Recovery encountered an error")));
		assertEquals("Recovery done", job.getLog().get(job.getLog().size() - 1));
		verify(error).setResolution(Resolution.failed);
		verify(persistence).begin();
		verify(persistence).save(error);
		verify(persistence).commit(false);
	}

	/**
	 * A search reads the index's last commit, so the corrupt file's entries must be gone from it before the file is
	 * renamed: one still found would be loaded from a file that is not there. Entries of other files stay.
	 */
	@Test
	void deleteIndexReferencesIsSeenByTheNextSearch() throws Exception {
		RecoverArchiveJob job = new RecoverArchiveJob();
		ArchiveDocConfig config = new ArchiveDocConfig("admin", "Audit", "audit", 30);
		try (Directory directory = new ByteBuffersDirectory();
				KeywordAnalyzer analyzer = new KeywordAnalyzer();
				IndexWriter writer = new IndexWriter(directory, new IndexWriterConfig(analyzer))) {
			for (String filename : List.of("corrupt.archive", "good.archive")) {
				writer.addDocument(indexEntry(IndexArchivesJob.FILENAME_FIELD, filename));
				writer.addDocument(indexEntry(IndexArchivesJob.PROGRESS_FILENAME_FIELD, filename));
			}
			writer.commit();
			ArchiveLuceneIndexerSingleton.getInstance()
											.addIndexWriter(config, writer, directory);
			try {
				invokeDeleteIndexReferences(job, config, "corrupt.archive");

				try (DirectoryReader reader = DirectoryReader.open(directory)) {
					IndexSearcher searcher = new IndexSearcher(reader);
					assertEquals(0, countEntries(searcher, IndexArchivesJob.FILENAME_FIELD, "corrupt.archive"));
					assertEquals(0, countEntries(searcher, IndexArchivesJob.PROGRESS_FILENAME_FIELD, "corrupt.archive"));
					assertEquals(1, countEntries(searcher, IndexArchivesJob.FILENAME_FIELD, "good.archive"));
					assertEquals(1, countEntries(searcher, IndexArchivesJob.PROGRESS_FILENAME_FIELD, "good.archive"));
				}
			}
			finally {
				ArchiveLuceneIndexerSingleton.getInstance()
												.getLuceneConfigs()
												.remove(config);
			}
		}
	}

	@Test
	void deleteIndexReferencesWrapsACommitsIOException() throws Exception {
		RecoverArchiveJob job = new RecoverArchiveJob();
		ArchiveDocConfig config = new ArchiveDocConfig("admin", "Audit", "audit", 30);
		AtomicBoolean diskFull = new AtomicBoolean();
		try (Directory memory = new ByteBuffersDirectory();
				Directory directory = new FilterDirectory(memory) {
					@Override
					public void sync(Collection<String> names) throws IOException {
						if (diskFull.get()) {
							throw new IOException("disk full");
						}
						super.sync(names);
					}
				};
				KeywordAnalyzer analyzer = new KeywordAnalyzer();
				IndexWriter writer = new IndexWriter(directory, new IndexWriterConfig(analyzer))) {
			writer.addDocument(indexEntry(IndexArchivesJob.FILENAME_FIELD, "audit.archive"));
			writer.addDocument(indexEntry(IndexArchivesJob.FILENAME_FIELD, "good.archive"));
			writer.commit();
			ArchiveLuceneIndexerSingleton.getInstance()
											.addIndexWriter(config, writer, directory);
			diskFull.set(true);
			try {
				InvocationTargetException thrown = assertThrows(InvocationTargetException.class,
						() -> deleteIndexReferencesMethod().invoke(job, config, "audit.archive"));

				assertSame(recoveryExceptionClass(), thrown.getCause().getClass());
				assertEquals("Encountered an error interacting with index", thrown.getCause().getMessage());
				assertEquals("disk full", thrown.getCause()
												.getCause()
												.getMessage());
			}
			finally {
				// so that closing the writer, which commits, works
				diskFull.set(false);
				ArchiveLuceneIndexerSingleton.getInstance()
												.getLuceneConfigs()
												.remove(config);
			}
		}
	}

	@Test
	@SuppressWarnings("resource")
	void deleteIndexReferencesWrapsIndexWriterIOException() throws Exception {
		RecoverArchiveJob job = new RecoverArchiveJob();
		ArchiveDocConfig config = new ArchiveDocConfig("admin", "Audit", "audit", 30);
		IndexWriter writer = mock(IndexWriter.class);
		Directory directory = mock(Directory.class);
		doThrow(new IOException("index locked")).when(writer)
												.deleteDocuments(any(Query.class), any(Query.class));
		ArchiveLuceneIndexerSingleton.getInstance()
										.addIndexWriter(config, writer, directory);
		try {
			InvocationTargetException thrown = assertThrows(InvocationTargetException.class,
					() -> deleteIndexReferencesMethod().invoke(job, config, "audit.archive"));

			assertEquals("Encountered an error interacting with index", thrown.getCause().getMessage());
			assertEquals("index locked", thrown.getCause()
												.getCause()
												.getMessage());
		}
		finally {
			ArchiveLuceneIndexerSingleton.getInstance()
											.getLuceneConfigs()
											.remove(config);
		}
	}

	private static Document indexEntry(String field, String filename) {
		Document result = new Document();
		result.add(new StringField(field, filename, Store.YES));
		return result;
	}

	private static int countEntries(IndexSearcher searcher, String field, String filename) throws IOException {
		return searcher.count(new TermQuery(new Term(field, filename)));
	}

	private static String invokeUndoSoftDeleteSQL(RecoverArchiveJob job, String tableName) throws Exception {
		Method method = RecoverArchiveJob.class.getDeclaredMethod("undoSoftDeleteSQL", String.class);
		method.setAccessible(true);
		return (String) method.invoke(job, tableName);
	}

	private static Path invokeChooseDestinationPath(RecoverArchiveJob job, Path archive) throws Exception {
		return (Path) chooseDestinationPathMethod().invoke(job, archive);
	}

	private static Method chooseDestinationPathMethod() throws Exception {
		Method method = RecoverArchiveJob.class.getDeclaredMethod("chooseDestinationPath", Path.class);
		method.setAccessible(true);
		return method;
	}

	private static void invokeRenameArchive(RecoverArchiveJob job, Path archive) throws Exception {
		Method method = RecoverArchiveJob.class.getDeclaredMethod("renameArchive", Path.class);
		method.setAccessible(true);
		method.invoke(job, archive);
	}

	private static boolean invokeIsArchiveFile(Path path) throws Exception {
		return ((Boolean) isArchiveFileMethod().invoke(null, path)).booleanValue();
	}

	private static Method isArchiveFileMethod() throws Exception {
		Method method = RecoverArchiveJob.class.getDeclaredMethod("isArchiveFile", Path.class);
		method.setAccessible(true);
		return method;
	}

	private static Method findArchiveFileMethod() throws Exception {
		Method method = RecoverArchiveJob.class.getDeclaredMethod("findArchiveFile", CorruptArchiveError.class, String.class);
		method.setAccessible(true);
		return method;
	}

	/**
	 * Reads a component of a private record.
	 */
	private static Object recordComponent(Object record, String name) throws Exception {
		Method accessor = record.getClass().getDeclaredMethod(name);
		accessor.setAccessible(true);
		return accessor.invoke(record);
	}

	private static RuntimeException newRecoveryException(String message) throws Exception {
		Class<?> exceptionClass = recoveryExceptionClass();
		Constructor<?> constructor = exceptionClass.getDeclaredConstructor(String.class);
		constructor.setAccessible(true);
		return (RuntimeException) constructor.newInstance(message);
	}

	private static RuntimeException newRecoveryException(String message, Throwable cause) throws Exception {
		Class<?> exceptionClass = recoveryExceptionClass();
		Constructor<?> constructor = exceptionClass.getDeclaredConstructor(String.class, Throwable.class);
		constructor.setAccessible(true);
		return (RuntimeException) constructor.newInstance(message, cause);
	}

	private static Class<?> recoveryExceptionClass() throws Exception {
		return Class.forName("org.skyve.impl.archive.job.RecoverArchiveJob$RecoveryException");
	}

	@SuppressWarnings("unchecked")
	private static List<CorruptArchiveError> invokeListUnresolvedErrors(RecoverArchiveJob job) throws Exception {
		Method method = RecoverArchiveJob.class.getDeclaredMethod("listUnresolvedErrors");
		method.setAccessible(true);
		return (List<CorruptArchiveError>) method.invoke(job);
	}

	private static void setPersistence(RecoverArchiveJob job, Persistence persistence) throws Exception {
		Field field = RecoverArchiveJob.class.getDeclaredField("persistence");
		field.setAccessible(true);
		field.set(job, persistence);
	}

	@SuppressWarnings("unchecked")
	private static List<ArchiveDocConfig> invokeFindConfigs(CorruptArchiveError error) throws Exception {
		return (List<ArchiveDocConfig>) findConfigsMethod().invoke(null, error);
	}

	private static Method findConfigsMethod() throws Exception {
		Method method = RecoverArchiveJob.class.getDeclaredMethod("findConfigs", CorruptArchiveError.class);
		method.setAccessible(true);
		return method;
	}

	private static Method attemptRecoveryMethod() throws Exception {
		Method method = RecoverArchiveJob.class.getDeclaredMethod("attemptRecovery", CorruptArchiveError.class);
		method.setAccessible(true);
		return method;
	}

	private static void invokeDeleteIndexReferences(RecoverArchiveJob job, ArchiveDocConfig config, String filename) throws Exception {
		deleteIndexReferencesMethod().invoke(job, config, filename);
	}

	private static Method deleteIndexReferencesMethod() throws Exception {
		Method method = RecoverArchiveJob.class.getDeclaredMethod("deleteIndexReferences", ArchiveDocConfig.class, String.class);
		method.setAccessible(true);
		return method;
	}
}
