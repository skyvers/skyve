package org.skyve.impl.archive.job;

import static java.time.Instant.now;
import static org.apache.commons.lang3.StringUtils.toRootLowerCase;
import static org.skyve.impl.archive.support.ArchiveUtils.ARCHIVE_CHARSET;
import static org.skyve.impl.archive.support.ArchiveUtils.ARCHIVE_FILE_SUFFIX;

import java.io.BufferedWriter;
import java.io.File;
import java.io.FileWriter;
import java.io.IOException;
import java.nio.file.Path;
import java.time.Duration;
import java.time.Instant;
import java.time.ZoneId;
import java.time.format.DateTimeFormatter;
import java.util.Date;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.StringJoiner;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.locks.Lock;

import org.apache.commons.lang3.StringUtils;
import org.apache.logging.log4j.LogManager;
import org.apache.logging.log4j.Logger;
import org.skyve.CORE;
import org.skyve.archive.support.ArchiveableBean;
import org.skyve.archive.support.DocumentConverter;
import org.skyve.domain.Bean;
import org.skyve.domain.DynamicBean;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.archive.support.FileLockRepo;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.user.SuperUser;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.UtilImpl.ArchiveConfig.ArchiveDocConfig;
import org.skyve.job.CancellableJob;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.document.Interface;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.User;
import org.skyve.persistence.DocumentQuery;
import org.skyve.persistence.Persistence;
import org.skyve.util.JSON;
import org.skyve.util.Util;

import com.google.common.base.MoreObjects;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.enterprise.inject.Any;
import jakarta.enterprise.inject.Instance;
import jakarta.inject.Inject;

/**
 * Exports eligible document rows to archive files and marks exported rows as soft deleted.
 */
public class ExportDocumentsToArchiveJob extends CancellableJob {
    private static final char LF = '\n';
    private static final int LOCK_FAILURE = -999;
    private static final String REQD_BEAN_INTERFACE = ArchiveableBean.class.getName();

    @Inject
    @SuppressWarnings("java:S6813") // allow member injection
    private transient Persistence persistence;

    @Inject
    @Any
    @SuppressWarnings("java:S6813") // allow member injection
    private transient Instance<DocumentConverter> documentConverters;

    private transient FileLockRepo repo = FileLockRepo.getInstance();

    /**
     * The converter of each configured document type, looked up once for the run, so that each customer's
     * pass uses it without looking it up (and warning of a missing one) again.
     */
    private final transient Map<ArchiveDocConfig, Optional<DocumentConverter>> converters = new HashMap<>();

    private final Logger logger = LogManager.getLogger();
    private final Instant targetEndTime;
    private final int batchSize;

	/**
	 * Creates an export job configured with current archive runtime and batch settings.
	 */
    public ExportDocumentsToArchiveJob() {
        targetEndTime = now().plus(Duration.ofSeconds(Util.getArchiveConfig()
                                                          .exportRuntimeSec()));
        batchSize = Util.getArchiveConfig()
                        .exportBatchSize();
    }

    /**
     * Runs one export cycle across configured archive document types until cancellation,
     * runtime limit, or completion.
     *
     * <p>For each configured type this cycle deletes expired soft-deleted rows first,
     * then archives eligible rows in batches and marks them soft deleted.</p>
     *
     * <p>In a multi-tenant installation ({@link UtilImpl#CUSTOMER} not set) the persistence shows a user only
     * their own customer's rows, so each customer is exported in turn, as a super user of that customer, and
     * the job's own user is restored at the end. A single-customer installation is exported in one pass, as
     * the job's user. All the passes share the job's runtime limit.</p>
     *
     * @throws Exception If document validation, query execution, or archive file IO fails.
     */
    @Override
    public void execute() throws Exception {
        logger.debug("Starting {} with config {}", this, Util.getArchiveConfig());

        if (batchSize <= 0) {
            getLog().add("Invalid batch size configured, job ending");
            return;
        }

        String targetTimeStr = DateTimeFormatter.ISO_LOCAL_TIME.withZone(ZoneId.systemDefault())
                                                               .format(targetEndTime);
        getLog().add("Export process started; target end time: " + targetTimeStr);
        getLog().add("Using batch size: " + batchSize);

        int recordsArchived = (UtilImpl.CUSTOMER == null) ? exportEveryCustomer() : exportCustomer();

        if (isCancelled()) {
            getLog().add("Export process cancelled");
        } else if (timesUp()) {
            getLog().add("Time's up");
        }

        getLog().add("Done; archived " + recordsArchived + " documents");
    }

    /**
     * Exports each customer of the installation in turn, as a super user of that customer with the name and id
     * of the job's user, until cancellation or the runtime limit. The job's user is set back on the persistence
     * afterwards, even when a pass fails, because the finished job is recorded with it.
     *
     * @return Number of rows exported, over all the customers.
     * @throws IOException If archive file writing fails.
     * @throws InterruptedException If lock acquisition is interrupted.
     */
    private int exportEveryCustomer() throws IOException, InterruptedException {
        AbstractPersistence jobPersistence = AbstractPersistence.get();
        User jobUser = jobPersistence.getUser();
        int recordsArchived = 0;

        try {
            for (String customerName : ProvidedRepositoryFactory.getNullSafe().getAllCustomerNames()) {
                if (isCancelled() || timesUp()) {
                    break;
                }

                SuperUser customerUser = new SuperUser();
                customerUser.setCustomerName(customerName);
                customerUser.setName(jobUser.getName());
                customerUser.setId(jobUser.getId());
                jobPersistence.setUser(customerUser);

                logger.debug("Exporting customer {}", customerName);
                recordsArchived += exportCustomer();
            }
        } finally {
            jobPersistence.setUser(jobUser);
        }

        return recordsArchived;
    }

    /**
     * Exports the configured document types of the persistence user's customer, until cancellation or the
     * runtime limit. In a multi-tenant installation the document types that the customer does not have are
     * skipped; a single customer that lacks one fails with a {@link org.skyve.metadata.MetaDataException}, as
     * it always has.
     *
     * @return Number of rows exported.
     * @throws IOException If archive file writing fails.
     * @throws InterruptedException If lock acquisition is interrupted.
     */
    private int exportCustomer() throws IOException, InterruptedException {
        int recordsArchived = 0;

        List<ArchiveDocConfig> docConfigs = Util.getArchiveConfig()
                                                .docConfigs();
        for (ArchiveDocConfig archiveDocConfig : docConfigs) {
            if (isCancelled()) {
                break;
            }

            if (timesUp()) {
                break;
            }

            // a single customer that lacks a configured document is misconfigured, and fails as it always has
            Document doc = (UtilImpl.CUSTOMER == null) ?
                                findDocument(archiveDocConfig.module(), archiveDocConfig.document()) :
                                getDocument(archiveDocConfig.module(), archiveDocConfig.document());
            if (doc == null) {
                logger.warn("Customer {} has no document {}.{}, so it is not exported", CORE.getUser().getCustomerName(),
                            archiveDocConfig.module(), archiveDocConfig.document());
                getLog().add(String.format("Skipped %s.%s, which the customer does not have",
                                            archiveDocConfig.module(), archiveDocConfig.document()));
                continue;
            }
            validateExportedType(doc);
            JobSubstance js = new JobSubstance(doc, archiveDocConfig);

            logger.debug("Running {}", js);

            // Delete any expired soft-deleted records
            int deleteCount = js.deleteExportedDocuments();
            logger.debug("{} deleted {} documents", js, deleteCount);
            getLog().add(String.format("Deleted %,d %s documents", deleteCount, doc.getName()));

            if (isCancelled() || timesUp()) {
                break;
            }

            // Archive as much as possible
            int archiveCount = js.execute();
            logger.debug("{} archived {} documents", js, archiveCount);
            getLog().add(String.format("Archived %,d %s documents", archiveCount, doc.getName()));

            recordsArchived += archiveCount;
        }

        return recordsArchived;
    }

    /**
     * The bean about to be exported must implement the ArchiveableBean
     * interface, so it can be marked soft deleted.
     * 
     * @param doc
     */
    protected void validateExportedType(@Nonnull Document doc) {
        boolean hasInterface = doc.getInterfaces()
                                  .stream()
                                  .map(Interface::getInterfaceName)
                                  .anyMatch(name -> name.equals(REQD_BEAN_INTERFACE));

        if (!hasInterface) {

            String msg = new StringJoiner("").add("Document type ")
                                             .add(String.valueOf(doc))
                                             .add(" does not implement interface ")
                                             .add(REQD_BEAN_INTERFACE)
                                             .add(" and cannot be archived")
                                             .toString();

            logger.warn(msg);
            getLog().add(msg);
            throw new IllegalArgumentException(msg);
        }
    }

    /**
     * Has this job run out of time (i.e. have we pass targetEndTime)?
     * 
     * @return
     */
    public boolean timesUp() {
        return now().isAfter(targetEndTime);
    }

    /**
     * Gets a configured document type in the persistence user's customer.
     *
     * @param module The configured module name.
     * @param document The configured document name.
     * @return The document.
     * @throws org.skyve.metadata.MetaDataException When the customer does not have the module or the module
     *         does not have the document.
     */
    private static @Nonnull Document getDocument(@Nonnull String module, @Nonnull String document) {
        Customer customer = CORE.getUser()
                                .getCustomer();

        return customer.getModule(module)
                       .getDocument(customer, document);
    }

    /**
     * Finds a configured document type in the persistence user's customer.
     *
     * @param module The configured module name.
     * @param document The configured document name.
     * @return The document, or null when the customer does not have the module or the module does not have
     *         the document.
     */
    private static @Nullable Document findDocument(@Nonnull String module, @Nonnull String document) {
        Customer customer = CORE.getUser()
                                .getCustomer();

        for (Module customerModule : customer.getModules()) {
            if (module.equals(customerModule.getName())) {
                return customerModule.getDocumentRefs().containsKey(document) ?
                        customerModule.getDocument(customer, document) :
                        null;
            }
        }
        return null;
    }

    private class JobSubstance {
        private final Document document;
        private final ArchiveDocConfig config;
        private final String updateStatement;
        private final Optional<DocumentConverter> converter;

        /**
         * Creates the export worker for a specific document configuration.
         *
         * @param doc The document type being archived.
         * @param config Archive configuration for the document type.
         */
        public JobSubstance(@Nonnull Document doc, @Nonnull ArchiveDocConfig config) {
            this.document = doc;
            this.config = config;
            this.updateStatement = createUpdateStatement();
            this.converter = converters.computeIfAbsent(config,
                                                         c -> DocumentConverterLookup.find(documentConverters, c.module(), c.document()));
        }

        /**
         * Lets the document's converter (if any) clear values that should not be archived.
         *
         * @param bean The exported row about to be written to the archive.
         */
        private void prepareForArchive(@Nonnull DynamicBean bean) {
            converter.ifPresent(c -> c.prepareForArchive(bean));
        }

        /**
         * Hard deletes previously archived rows once retention threshold is exceeded.
         *
         * @return Number of rows deleted.
         */
        public int deleteExportedDocuments() {
            int totalDeleteCount = 0;

            // Loop until there's no records delete or we run out of time
            while (true) {

                List<String> idsToDelete = getDeletableBeans();
                if (idsToDelete.isEmpty()) {
                    logger.debug("No more docs to delete");
                    break;
                }

                @SuppressWarnings("null")
                String table = document.getPersistent()
                                       .getPersistentIdentifier();

                String deleteSql = new StringJoiner(" ").add("delete from " + table)
                                                        .add("where bizId in :ids")
                                                        .toString();

                persistence.begin();
                int batchDeleteCount = persistence.newSQL(deleteSql)
                                                  .putParameter("ids", idsToDelete, AttributeType.collection)
                                                  .execute();
                persistence.commit(false);

                logger.debug("Deleted {} {} documents", batchDeleteCount, document);

                totalDeleteCount += batchDeleteCount;

                if (timesUp()) {
                    logger.debug("Time's up while deleting soft-deleted documents");
                    break;
                }

            }

            return totalDeleteCount;
        }

        /**
         * Get a list of bizIds of soft-deleted beans that can now be hard deleted. Returns a
         * maximum of <em>batchSize</em> results (eg, 100/300/etc) so that the delete can
         * be issued in a reasonable amount of time.
         * 
         * @return a List of bizIds
         */
        private @Nonnull List<String> getDeletableBeans() {
            Instant cutoff = now().minus(Duration.ofDays(config.retainDeletedDocumentsDays()));
            logger.debug("Deleting {} documents archived prior to {}", document, cutoff);
            Timestamp t = new Timestamp(Date.from(cutoff));

            DocumentQuery query = persistence.newDocumentQuery(document)
                                             .setMaxResults(batchSize)
                                             .addBoundProjection(Bean.DOCUMENT_ID);

            query.getFilter()
                 .addLessThanOrEqualTo(ArchiveableBean.archiveTimestampPropertyName, t);

            List<String> idsToDelete = query.scalarResults(String.class);
            logger.debug("Got {} bean ids to hard-delete", idsToDelete.size());
            return idsToDelete;
        }

        /**
         * Executes archive batch processing for this document type until cancelled, out of time,
         * or no further rows are available.
         *
         * @return Number of rows exported.
         * @throws IOException If archive file writing fails.
         * @throws InterruptedException If lock acquisition is interrupted.
         */
        public int execute() throws IOException, InterruptedException {
            int exportCount = 0;

            // Loop until time is up, or
            // zero records are exported, or
            // the job is cancelled
            for (int batchNum = 0; true; ++batchNum) {
                if (isCancelled()) {
                    break;
                }

                if (timesUp()) {
                    break;
                }

                logger.debug("Exporting batch #{}", batchNum);

                int num = executeOneBatch();

                if (num == LOCK_FAILURE) {
                    // Couldn't get write lock, try again
                } else if (num <= 0) {
                    // No rows written, we're done
                    logger.debug("0 rows archived");
                    break;
                } else {
                    logger.debug("{} rows archived", num);
                    exportCount += num;
                }
            }

            return exportCount;
        }

        /**
         * Avoid logging the same message repeatedly to the Job log. Only
         * add the message if it's not the same as the last message in the
         * log.
         * 
         * @param msg
         */
        private void logOnce(@Nonnull String msg) {
            List<String> log = getLog();
            if (log.isEmpty()) {
                log.add(msg);
                return;
            }

            String lastMsg = log.get(log.size() - 1);
            if (lastMsg == null || !StringUtils.equals(msg, lastMsg)) {
                log.add(msg);
            }
        }

        /**
         * Execute one batch of writing records to file and deleting from the RDBMS
         * 
         * @param batchSize
         * @return the number of records written/delete
         * @throws InterruptedException
         * @throws Exception
         */
        private int executeOneBatch() throws IOException, InterruptedException {
            File file = getArchiveFile();
            logOnce("Exporting documents to " + file.getName());
            logger.trace("Exporting documents to {}", file);

            Lock lock = repo.getLockFor(file)
                            .writeLock();

            if (lock.tryLock(10, TimeUnit.SECONDS)) {
                // Acquire a write lock and write the batch out
                try {
                    return writeBatch(file);
                } finally {
                    lock.unlock();
                }
            }

            // Couldn't get a lock
            logger.warn("Unable to acquire write lock on {}", file);
            return LOCK_FAILURE;
        }

        private int writeBatch(@Nonnull File file) throws IOException {
            List<DynamicBean> documents = getDocumentsToExport(batchSize);
            if (documents.isEmpty()) {
                return 0;
            }

            final String fileName = file.getName();
            final Timestamp batchDeleteTime = new Timestamp();

            Customer c = CORE.getCustomer();
            persistence.begin();

            try (BufferedWriter writer = new BufferedWriter(new FileWriter(file, ARCHIVE_CHARSET, true))) {

                for (DynamicBean currDoc : documents) {

                    logger.trace("Archiving {}", currDoc.getBizId());

                    prepareForArchive(currDoc);
                    String entry = JSON.marshall(c, currDoc);

                    writer.write(entry);
                    writer.write(LF);

                    softDeleteDocument(currDoc, batchDeleteTime, fileName);
                }
            } catch (IOException e) {
                logger.atFatal()
                      .withThrowable(e)
                      .log("Writing to archive '{}' failed", file);
                throw e;
            }

            persistence.commit(false);
            persistence.evictAllCached();

            return documents.size();
        }

        /**
         * Marks an exported row as archived in the source table.
         *
         * @param currDocument The exported row.
         * @param archiveTimestamp The timestamp the row was archived.
         * @param archiveFilename The archive file name containing the row.
         */
        public void softDeleteDocument(@Nonnull DynamicBean currDocument, @Nonnull Timestamp archiveTimestamp, @Nonnull String archiveFilename) {
            persistence.newSQL(updateStatement)
                       .putParameter("time", archiveTimestamp)
                       .putParameter("file", archiveFilename, false)
                       .putParameter("id", currDocument.getBizId(), false)
                       .execute();
        }

        /**
         * Builds the SQL update statement used to mark rows as archived.
         *
         * @return The SQL update statement.
         */
        public @Nonnull String createUpdateStatement() {
            @SuppressWarnings("null")
            String table = document.getPersistent()
                                   .getPersistentIdentifier();

            String sql = new StringJoiner("\n").add("update " + table)
                                               .add("  set  archiveTimestamp = :time")
                                               .add("      ,archiveFilename  = :file")
                                               .add("where bizId = :id")
                                               .toString();

            logger.trace("Using update statement {}", sql);
            return sql;
        }

        private @Nonnull File getArchiveFile() {
            Path dir = config.getArchiveDirectory();
            dir.toFile()
               .mkdirs();

            DateTimeFormatter dtf = DateTimeFormatter.ofPattern("yyyy-MM-dd")
                                                     .withZone(ZoneId.systemDefault());
            String datePart = dtf.format(now());
            String fileName = archiveFileNamePrefix() + "-" + datePart + ARCHIVE_FILE_SUFFIX;

            return dir.resolve(fileName)
                      .toFile();
        }

        private @Nullable String archiveFileNamePrefix() {
            return toRootLowerCase(document.getName());
        }

        /**
         * Reads the next batch of rows to export: rows not yet exported, with the conditions that the
         * document's converter (if any) adds, so that every row read may be exported.
         *
         * @param howMany The most rows to read.
         * @return The rows to export, projected.
         */
        private @Nonnull List<DynamicBean> getDocumentsToExport(int howMany) {
            DocumentQuery query = persistence.newDocumentQuery(document)
                                             .setMaxResults(howMany);

            query.getFilter()
                 .addNull(ArchiveableBean.archiveTimestampPropertyName);
            Timestamp now = new Timestamp();
            converter.ifPresent(c -> c.restrictExport(query.getFilter(), now));

            return query.projectedResults();
        }

        @Override
        public @Nonnull String toString() {
            return MoreObjects.toStringHelper(this)
                              .add("document", document)
                              .add("config", config)
                              .toString();
        }
    }
}
