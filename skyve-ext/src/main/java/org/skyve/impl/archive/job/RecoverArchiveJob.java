package org.skyve.impl.archive.job;

import static org.skyve.archive.support.ArchiveableBean.archiveFilenamePropertyName;
import static org.skyve.archive.support.ArchiveableBean.archiveTimestampPropertyName;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.InvalidPathException;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.locks.ReentrantReadWriteLock.WriteLock;
import java.util.stream.Stream;

import org.apache.lucene.index.IndexWriter;
import org.apache.lucene.index.Term;
import org.apache.lucene.search.Query;
import org.apache.lucene.search.TermQuery;
import org.skyve.CORE;
import org.skyve.archive.support.CorruptArchiveError;
import org.skyve.archive.support.CorruptArchiveError.Resolution;
import org.skyve.impl.archive.support.ArchiveLuceneIndexerSingleton;
import org.skyve.impl.archive.support.ArchiveUtils;
import org.skyve.impl.archive.support.FileLockRepo;
import org.skyve.impl.util.UtilImpl.ArchiveConfig.ArchiveDocConfig;
import org.skyve.job.CancellableJob;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.persistence.DocumentQuery;
import org.skyve.persistence.Persistence;
import org.skyve.persistence.SQL;
import org.skyve.util.OWASP;
import org.skyve.util.Util;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.inject.Inject;

/**
 * Attempts to recover from corrupt archive files by rolling back archive side effects.
 */
public class RecoverArchiveJob extends CancellableJob {
    private static final String CORRUPT_FILE_SUFFIX = ".corrupt";

    private static final ArchiveLuceneIndexerSingleton archiveLuceneIndexerSingleton = ArchiveLuceneIndexerSingleton.getInstance();

    @Inject
    @SuppressWarnings("java:S6813") // allow member injection
    private Persistence persistence;

    private FileLockRepo repo = FileLockRepo.getInstance();

    /**
     * Processes unresolved corrupt-archive errors and attempts recovery for each entry.
     *
     * <p>Each recovery attempt reverts soft-delete markers, removes related Lucene index
     * entries, and renames the corrupt archive file after persistence updates commit.</p>
     *
     * @throws Exception If recovery fails outside per-error handling.
     */
    @Override
    public void execute() throws Exception {
        List<CorruptArchiveError> unresolved = listUnresolvedErrors();
        getLog().add(String.format("%,d errors to resolve", unresolved.size()));

        for (CorruptArchiveError error : unresolved) {
            try {
                attemptRecovery(error);
            } catch (RecoveryException e) {
                persistence.begin();

                String msg = "Recovery encountered an error";
                LOGGER.atWarn()
                      .setCause(e)
                      .log(msg);
                getLog().add(OWASP.sanitiseLog(msg + " " + e));

                error.setResolution(Resolution.failed);
                persistence.save(error);
                persistence.commit(false);
            }

            if (isCancelled()) {
                getLog().add("Recovery process cancelled");
                break;
            }
        }

        getLog().add("Recovery done");
    }

    private void attemptRecovery(@Nonnull CorruptArchiveError error) throws IOException, InterruptedException {
        LOGGER.debug("Attempting recovery of: {}", error.getBizKey());

        // safety check on age of error?
        // hard to do in a headless job...

        String filename = error.getFilename();
        ArchiveFile archive = findArchiveFile(error, filename);
        ArchiveDocConfig config = archive.config();
        Path archivePath = archive.path();

        WriteLock lock = repo.getLockFor(archivePath.toFile())
                             .writeLock();
        for (int i = 10; i > 0; --i) {
            LOGGER.trace("Waiting for write lock on {}", archivePath);
            if (lock.tryLock(1, TimeUnit.MINUTES)) {
                try {
                    getLog().add("Starting recovery on " + OWASP.sanitiseLog(filename));
                    LOGGER.trace("Got write lock on {}", archivePath);
                    doRecovery(error, archivePath, config);
                    return;
                } finally {
                    lock.unlock();
                }
            }
        }

        log("Unable to acquire write lock on " + archivePath);
        return;
    }

    /**
     * Add a line to the job's log, without its control characters, and log it on the server.
     * 
     * @param msg The line, which may hold a file name.
     */
    private void log(@Nonnull String msg) {
        getLog().add(OWASP.sanitiseLog(msg));
        LOGGER.debug(msg);
    }

    /**
     * Now we've got the write lock on the corrupt file, try to do the recorvery process.
     * 
     * @param error
     * @param archivePath
     * @param config
     */
    private void doRecovery(@Nonnull CorruptArchiveError error, @Nonnull Path archivePath, @Nonnull ArchiveDocConfig config) {
        persistence.begin();

        // Update error resolution
        error.setResolution(Resolution.inProgress);
        persistence.save(error);

        // Revert soft-deletes (RDBMS)
        log("Reverting soft-deletes");
        int revertCount = revertSoftDeletes(error);
        log("Revert soft-delete modified " + revertCount + " rows");

        // Delete index entries (lucene)
        log("Deleting lucene index entries");
        deleteIndexReferences(config, error.getFilename());

        // Mark the error resolved
        error.setResolution(Resolution.resolved);
        persistence.save(error);

        // Commit before moving the file; if the file rename fails
        // it will be indexed again, and a new unresolved error created
        persistence.commit(false);

        // Rename the corrupted file
        renameArchive(archivePath);
    }

    /**
     * Try to move the corrupt archive to a new path.
     */
    private void renameArchive(final @Nonnull Path archivePath) {
        Path destination = chooseDestinationPath(archivePath);
        log("Renaming corrupted archive file from " + archivePath + " to " + destination);

        try {
            Files.move(archivePath, destination);
        } catch (IOException e) {
            throw new RecoveryException("Unable to rename " + archivePath + " to " + destination, e);
        }
    }

    /**
     * Given the corrupt archive's path, find a destination to move it to. We'll try
     * appending ".0.corrupt" to the filename; continuing to ".1.corrupt", ".2.corrupt"
     * and so on until ".99.corrupt". At that point blowing up with a RecoveryException.
     * 
     * @param archivePath
     * @return
     */
    private @Nonnull Path chooseDestinationPath(final @Nonnull Path archivePath) {
        for (int i = 0; i < 100; ++i) {
            Path destination = archivePath.resolveSibling(archivePath.getFileName() + "." + i + CORRUPT_FILE_SUFFIX);
            if (Files.notExists(destination)) {
                return destination;
            }
        }

        throw new RecoveryException("Unable to find destination path for corrupt archive: " + archivePath);
    }

    /**
     * Clear the soft delete attributes (ie: archiveFilename & archiveTimestamp)
     * from the relevant table (eg admin.Audit).
     * 
     * @param error
     * @return
     */
    private int revertSoftDeletes(@Nonnull CorruptArchiveError error) {
        Document doc = getDocument(error.getArchiveTypeModule(), error.getArchiveTypeDocument());
        @SuppressWarnings("null")
		String tableName = doc.getPersistent()
                              .getPersistentIdentifier();

        String sql = undoSoftDeleteSQL(tableName);
        LOGGER.trace("Using update statement: {}", sql);

        SQL undoDelete = persistence.newSQL(sql);
        undoDelete.putParameter("filename", error.getFilename(), false);
        return undoDelete.execute();
    }

    private @Nonnull String undoSoftDeleteSQL(@Nonnull String tableName) {
        final String undoSoftDeleteSQL = """
                update %s
                  set  %s = null
                      ,%s = null
                where %s = :filename
                """;

        return String.format(undoSoftDeleteSQL, tableName,
                archiveTimestampPropertyName, archiveFilenamePropertyName, archiveFilenamePropertyName);
    }

    private @Nonnull Document getDocument(@Nonnull String module, @Nonnull String document) {
        Customer customer = CORE.getUser()
                                .getCustomer();

        return customer.getModule(module)
                       .getDocument(customer, document);
    }

    /**
     * Delete references in the lucene index, and commit. Both the progress entry, and
     * any document references which refer to the given filename.
     * 
     * Searches read the index's last commit, so without one they would go on finding
     * the entries after the file they refer to has been renamed.
     * 
     * @param config The archived document type whose index to change.
     * @param filename The corrupt archive's file name.
     * @throws RecoveryException If the index cannot be changed or committed.
     */
    private void deleteIndexReferences(@Nonnull ArchiveDocConfig config, @Nonnull String filename) {
        Query archiveContents = new TermQuery(new Term(IndexArchivesJob.FILENAME_FIELD, filename));
        Query progressContents = new TermQuery(new Term(IndexArchivesJob.PROGRESS_FILENAME_FIELD, filename));

        LOGGER.trace("Deleting index entries with: {}", archiveContents);
        LOGGER.trace("Deleting progress entries with: {}", progressContents);

        try {
        	@SuppressWarnings("resource")
			IndexWriter writer = archiveLuceneIndexerSingleton.getIndexWriter(config);
            writer.deleteDocuments(archiveContents, progressContents);
            writer.commit();
        } catch (

        IOException e) {
            throw new RecoveryException("Encountered an error interacting with index", e);
        }
    }

    /**
     * An archive file, and the <em>archive.documents</em> entry whose directory it is in.
     *
     * @param config The entry.
     * @param path The file's normalised path.
     */
    private record ArchiveFile(@Nonnull ArchiveDocConfig config, @Nonnull Path path) {
    }

    /**
     * Find the error's archive file in the directory of the <em>archive.documents</em> entry for its document that
     * lists it. A document may have more than one entry, each with a directory of its own, and an archive file's
     * name does not say which it is in, so the file must be in exactly one of their directories: otherwise the rows
     * and index entries of another file of the name could be changed.
     *
     * @param error The error.
     * @param filename The error's file name.
     * @return The archive file.
     * @throws RecoveryException If the name is not a plain archive file name, if no entry's directory lists it
     * 		exactly, or if more than one entry's does, as the log says.
     */
    private @Nonnull ArchiveFile findArchiveFile(@Nonnull CorruptArchiveError error, @Nullable String filename) {
        List<ArchiveDocConfig> configs = findConfigs(error);
        List<ArchiveFile> found = new ArrayList<>(1);
        for (ArchiveDocConfig config : configs) {
            Path path = resolveArchivePath(config, filename);
            // entries that share a directory find the same file
            if (isArchiveFile(path) && found.stream().noneMatch(file -> file.path().equals(path))) {
                found.add(new ArchiveFile(config, path));
            }
        }
        if (found.size() == 1) {
            return found.get(0);
        }

        String msg;
        if (found.isEmpty()) {
            ArchiveDocConfig config = configs.get(0);
            msg = String.format("Corrupt archive path '%s' is invalid, unable to continue; doc config: %s",
                    OWASP.sanitiseLog(resolveArchivePath(config, filename).toString()), config);
        } else {
            msg = String.format("Corrupt archive file name '%s' is in the archive directories of %d entries for its document, unable to continue",
                    OWASP.sanitiseLog(filename), Integer.valueOf(found.size()));
        }
        getLog().add(msg);
        LOGGER.warn(msg);
        throw new RecoveryException(msg);
    }

    /**
     * Whether a path is a regular file that its directory lists under exactly its name. A file system that ignores
     * case or Unicode normalisation finds a file by a variant of its name, which its rows' archive marks and index
     * entries do not have.
     *
     * @param path The path.
     * @return true if it is such a file.
     */
    private static boolean isArchiveFile(@Nonnull Path path) {
        return Files.isRegularFile(path) && isListedByItsName(path);
    }

    /**
     * Whether the archive file's directory lists it under exactly its name.
     * 
     * @param archivePath The path of a regular file.
     * @return true if an entry of its directory has exactly its file name.
     * @throws RecoveryException If the directory cannot be listed.
     */
    private static boolean isListedByItsName(@Nonnull Path archivePath) {
        String name = String.valueOf(archivePath.getFileName());
        try (Stream<Path> files = Files.list(archivePath.toAbsolutePath()
                                                        .getParent())) {
            return files.anyMatch(file -> name.equals(String.valueOf(file.getFileName())));
        } catch (IOException e) {
            throw new RecoveryException("Unable to list the directory of " + archivePath, e);
        }
    }

    /**
     * Resolve the error's file name in the document's archive directory. Anyone who may create a
     * corrupt archive error chooses this name, so it must be a plain <em>.archive</em> file name directly
     * in that directory: no other file is renamed, and no other file's rows or index entries are changed.
     * 
     * @param config The archived document type whose directory to resolve in.
     * @param filename The error's file name.
     * @return The archive file's normalised path.
     * @throws RecoveryException If the name is not a plain archive file name, as the log says.
     */
    private @Nonnull Path resolveArchivePath(@Nonnull ArchiveDocConfig config, @Nullable String filename) {
        Path directory = config.getArchiveDirectory()
                               .normalize();
        InvalidPathException invalid = null;
        if ((filename != null) && filename.endsWith(ArchiveUtils.ARCHIVE_FILE_SUFFIX)) {
            try {
                Path result = directory.resolve(filename)
                                       .normalize();
                if (directory.equals(result.getParent()) && filename.equals(String.valueOf(result.getFileName()))) {
                    return result;
                }
            } catch (InvalidPathException e) {
                invalid = e;
            }
        }

        String msg = String.format("Corrupt archive file name '%s' is not an archive file name in %s, unable to continue",
                OWASP.sanitiseLog(filename), directory);
        getLog().add(msg);
        LOGGER.warn(msg);
        throw new RecoveryException(msg, invalid);
    }

    /**
     * The <em>archive.documents</em> entries for the error's document, in the order of the configuration.
     *
     * @param error The error.
     * @return The entries; never empty.
     * @throws RecoveryException If there is none.
     */
    private static @Nonnull List<ArchiveDocConfig> findConfigs(@Nonnull CorruptArchiveError error) {
        String module = error.getArchiveTypeModule();
        String document = error.getArchiveTypeDocument();
        List<ArchiveDocConfig> docConfigs = Util.getArchiveConfig()
                                                .docConfigs();
        List<ArchiveDocConfig> result = (docConfigs == null) ?
                                            List.of() :
                                            docConfigs.stream()
                                                      .filter(c -> c.module().equals(module) && c.document().equals(document))
                                                      .toList();
        if (result.isEmpty()) {
            throw new RecoveryException("Unable to find archive config for " + module + "." + document);
        }
        return result;
    }

    private @Nonnull List<CorruptArchiveError> listUnresolvedErrors() {
        DocumentQuery errorQuery = persistence.newDocumentQuery(CorruptArchiveError.MODULE_NAME, CorruptArchiveError.DOCUMENT_NAME);
        errorQuery.getFilter()
                  .addEquals(CorruptArchiveError.resolutionPropertyName, Resolution.unresolved);

        return errorQuery.beanResults();
    }

    /**
     * Signals a failure during archive recovery processing.
     */
    private static class RecoveryException extends RuntimeException {
        /**
         * Creates a recovery exception with a message.
         *
         * @param msg Failure description.
         */
        public RecoveryException(@Nullable String msg) {
            super(msg);
        }

        /**
         * Creates a recovery exception with a message and cause.
         *
         * @param msg Failure description.
         * @param cause Underlying cause.
         */

        public RecoveryException(@Nullable String msg, @Nullable Throwable cause) {
            super(msg, cause);
        }
    }
}
