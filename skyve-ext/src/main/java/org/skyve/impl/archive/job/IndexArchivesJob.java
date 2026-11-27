package org.skyve.impl.archive.job;

import static java.util.stream.Collectors.toList;
import static org.skyve.impl.archive.support.ArchiveUtils.ARCHIVE_FILE_SUFFIX;
import static org.skyve.impl.archive.support.ArchiveUtils.excerptLine;

import java.io.File;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.locks.ReentrantReadWriteLock.ReadLock;
import java.util.stream.Stream;

import org.apache.logging.log4j.LogManager;
import org.apache.logging.log4j.Logger;
import org.apache.lucene.analysis.Analyzer;
import org.apache.lucene.analysis.core.KeywordTokenizerFactory;
import org.apache.lucene.analysis.core.LowerCaseFilterFactory;
import org.apache.lucene.analysis.custom.CustomAnalyzer;
import org.apache.lucene.document.Document;
import org.apache.lucene.document.Field.Store;
import org.apache.lucene.document.LongField;
import org.apache.lucene.document.StoredField;
import org.apache.lucene.document.StringField;
import org.apache.lucene.document.TextField;
import org.apache.lucene.index.DirectoryReader;
import org.apache.lucene.index.IndexNotFoundException;
import org.apache.lucene.index.IndexWriter;
import org.apache.lucene.index.IndexableField;
import org.apache.lucene.index.Term;
import org.apache.lucene.queryparser.classic.ParseException;
import org.apache.lucene.search.IndexSearcher;
import org.apache.lucene.search.Query;
import org.apache.lucene.search.TermQuery;
import org.apache.lucene.search.TopDocs;
import org.apache.lucene.store.Directory;
import org.apache.lucene.store.FSDirectory;
import org.skyve.CORE;
import org.skyve.archive.support.CorruptArchiveError;
import org.skyve.archive.support.CorruptArchiveError.Resolution;
import org.skyve.archive.support.DocumentConverter;
import org.skyve.domain.Bean;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.archive.support.ArchiveLuceneIndexerSingleton;
import org.skyve.impl.archive.support.BufferedLineReader;
import org.skyve.impl.archive.support.BufferedLineReader.Line;
import org.skyve.impl.archive.support.FileLockRepo;
import org.skyve.impl.metadata.user.SuperUser;
import org.skyve.impl.util.UtilImpl.ArchiveConfig;
import org.skyve.impl.util.UtilImpl.ArchiveConfig.ArchiveDocConfig;
import org.skyve.job.CancellableJob;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.user.User;
import org.skyve.persistence.Persistence;
import org.skyve.util.JSON;
import org.skyve.util.Util;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.enterprise.inject.Any;
import jakarta.enterprise.inject.Instance;
import jakarta.inject.Inject;

/**
 * Indexes archive files into Lucene and tracks per-file indexing progress.
 */
public class IndexArchivesJob extends CancellableJob {
    private static final Logger logger = LogManager.getLogger();
    
    private static final ArchiveLuceneIndexerSingleton archiveLuceneIndexerSingleton = ArchiveLuceneIndexerSingleton.getInstance();

    // Fields added to each archived document index entry
    public static String FILENAME_FIELD = "_filename";
    public static String OFFSET_FIELD = "_offset";
    public static String LENGTH_FIELD = "_length";
    public static String DOC_TYPE_FIELD = "_doctype";

    // Fields used to record indexing progress of each file
    protected static String PROGRESS_FILENAME_FIELD = "_progress_filename";
    protected static String PROGRESS_OFFSET_FIELD = "_progress_offset";

    private FileLockRepo repo = FileLockRepo.getInstance();

    @Inject
    @Any
    @SuppressWarnings("java:S6813") // allow member injection
    private Instance<DocumentConverter> documentConverters;

    @Inject
    @SuppressWarnings("java:S6813") // allow member injection
    private Persistence persistence;

    /**
     * Runs one indexing cycle across all configured archive document types.
     *
     * <p>For each configured type this method resolves a matching {@link DocumentConverter},
     * indexes pending archive file content into the configured Lucene index, and records
     * corrupt archive errors when line-level indexing fails.</p>
     *
     * @throws Exception If indexing setup, IO, or error recording fails.
     */
    @Override
    public void execute() throws Exception {
        ArchiveConfig config = Util.getArchiveConfig();
        logger.trace("Starting {} with config {}", this, config);

        if (config.exportBatchSize() <= 0) {
            getLog().add("Invalid batch size configured, job ending");
            return;
        }

        for (ArchiveDocConfig docConfig : config.docConfigs()) {
            if (isCancelled()) {
                break;
            }

            getLog().add("Indexing " + docConfig);

            Path archiveDir = docConfig.getArchiveDirectory();
            Path indexDir = docConfig.getIndexDirectory();

            // Lookup the converter to use
            Optional<DocumentConverter> converter = lookupConverter(docConfig.module(), docConfig.document());
            if (converter.isEmpty()) {
                getLog().add("No suitable document converter available for " + docConfig + "; skipping");
                continue;
            }

            IndexDocumentsProcess process = new IndexDocumentsProcess(archiveDir, indexDir, converter.get(), docConfig);
            try {
                process.execute();
            } catch (IndexingException ie) {
                logger.atWarn()
                      .withThrowable(ie)
                      .log("Indexing processing terminating due to exception");
                getLog().add("Stopping indexing process due to error.");
                recordIndexingError(ie);
            }
        }

        if (isCancelled()) {
            getLog().add("Index process cancelled");
        } else {
            getLog().add("Index process done");
        }
    }

    private void recordIndexingError(@Nonnull IndexingException ie) throws Exception {
        persistence.begin();

        Customer customer = CORE.getUser()
                                .getCustomer();
        CorruptArchiveError error = customer.getModule(CorruptArchiveError.MODULE_NAME)
                                            .getDocument(customer, CorruptArchiveError.DOCUMENT_NAME)
                                            .newInstance(CORE.getUser());

        ArchiveDocConfig documentConfig = ie.getDocumentType();

        error.setFilename(ie.getFilename());
        error.setArchiveTypeModule(documentConfig.module());
        error.setArchiveTypeDocument(documentConfig.document());
        error.setTimestamp(new Timestamp());
        error.setResolution(Resolution.unresolved);

        persistence.save(error);
        persistence.commit(false);
    }

    /**
     * Find (via CDI) a DocumentConverter instance that can handle the requested module+document (as determined
     * by calling <em>DocumentConverter.handles(String, String)</em> on available instances.
     * <p>
     * If more than one DocumentConverter instance can handle the document type the particular instance
     * which is returned is undefined.
     * 
     * @return An optional containing a suitable DocumentConverter, or an empty option if no suitable converter is found.
     */
    public @Nonnull Optional<DocumentConverter> lookupConverter(@Nonnull String module, @Nonnull String document) {
        return DocumentConverterLookup.find(documentConverters, module, document);
    }

    private class IndexDocumentsProcess {
        /**
         * Directory containing the .archive files
         */
        private final Path archiveDir;

        /**
         * Directory containing the lucene index
         */
        private final Path indexDir;

        /**
         * Document type this instance will be indexing
         */
        private final DocumentConverter converter;

        private final ArchiveDocConfig docConfig;

        /**
         * The super user of each customer whose lines have been read, by customer name
         */
        private final Map<String, User> customerUsers = new HashMap<>();

        /**
         * Creates a document indexing process for a configured archive type.
         *
         * @param archiveDir Directory containing archive files.
         * @param indexDir Directory containing Lucene index data.
         * @param converter Converter used to map archived beans to Lucene documents.
         * @param docConfig Archive document configuration.
         */
        public IndexDocumentsProcess(@Nonnull Path archiveDir, @Nonnull Path indexDir, @Nonnull DocumentConverter converter, @Nonnull ArchiveDocConfig docConfig) {
            this.archiveDir = archiveDir;
            this.indexDir = indexDir;
            this.converter = converter;
            this.docConfig = docConfig;
        }

        /**
         * Executes indexing for all files that contain unindexed changes.
         *
         * @throws IOException If archive or index IO fails.
         * @throws ParseException If query parsing fails while reading index progress.
         * @throws InterruptedException If lock acquisition is interrupted.
         * @throws IndexingException If line-level indexing fails for a file.
         */
        public void execute() throws IOException, ParseException, InterruptedException, IndexingException {
            logger.debug("Indexing files in {}", archiveDir);
            logger.debug("Using lucene index {}", indexDir);

            // Identify which files have unindexed changes
            List<IndexableFile> unindexed = identifyUnindexed();

            getLog().add(unindexed.size() + " files to index");
            unindexed.forEach(un -> getLog().add(un.file.getName() + " [" + un.startOffset + "]"));

            // Index (parts) of those files one at a time
            for (IndexableFile indexableFile : unindexed) {
                if (isCancelled()) {
                    break;
                }

                ReadLock lock = repo.getLockFor(indexableFile.file())
                                    .readLock();
                logger.debug("Locking {} for reading", indexableFile.file());
                if (lock.tryLock(1, TimeUnit.MINUTES)) {
                    try {
                    	@SuppressWarnings("resource")
						IndexWriter indexWriter = archiveLuceneIndexerSingleton.getIndexWriter(docConfig);
                        processFile(indexableFile, indexWriter);
                        indexWriter.commit();
                    } finally {
                        logger.debug("Releasing lock on {}", indexableFile.file());
                        lock.unlock();
                    }
                } else {
                    logger.warn("Could not acquire read lock on {}", indexableFile.file());
                }
            }
        }

		private void processFile(@Nonnull IndexableFile indexableFile, @Nonnull IndexWriter indexWriter) throws IOException, IndexingException {
			File file = indexableFile.file();
			long startOffset = indexableFile.startOffset();
            String msg = String.format("Indexing %s starting at %d", file.getName(), startOffset);
			logger.debug(msg);
			getLog().add(msg);

			// Read every line out starting from the given offset
			// or until the job is cancelled
			try (BufferedLineReader blr = new BufferedLineReader(file.toPath(), startOffset)) {
				for (Line line = blr.readLine(); line != null && !isCancelled(); line = blr.readLine()) {
					try {
						indexLine(file.getName(), line, indexWriter);
					} catch (Exception e) {
						String errMsg = String.format("Error indexing record at byte offset %d in %s; line excerpt: '%s'",
                                        line.offset(), file.getName(), excerptLine(line.line()));
						logger.atFatal()
								.withThrowable(e)
								.log(errMsg);
						getLog().add(errMsg);

						throw new IndexingException(errMsg, e, file.getName(), docConfig);
					}
				}
			}
		}

        /**
         * Create a custom analyzer. Uses the KeywordTokenizer and a LowercaseFilter.
         * 
         * @return
         */
        private @Nonnull Analyzer newAnalyzer() {
            try {
                return CustomAnalyzer.builder()
                                     .addTokenFilter(LowerCaseFilterFactory.NAME)
                                     .withTokenizer(KeywordTokenizerFactory.NAME)
                                     .build();
            } catch (IOException e) {
                throw new RuntimeException(e);
            }
        }

        private void indexLine(@Nonnull String fileName, @Nonnull Line lineRecord, @Nonnull IndexWriter iwriter) throws IOException {
            long offset = lineRecord.offset();

            logger.trace("Indexing line in {} at {}-{}", fileName, offset, lineRecord.end());
            String line = lineRecord.line()
                                    .trim();

            Bean entryBean = unmarshallBean(line);

            // Convert the document and add to index
            Document doc = converter.convert(entryBean);

            // Every customer's rows share the index, so each is indexed with its customer, as
            // a converter that indexes the customer itself does
            if (doc.getField(Bean.CUSTOMER_NAME) == null) {
                doc.add(new TextField(Bean.CUSTOMER_NAME, entryBean.getBizCustomer(), Store.YES));
            }

            // Standard entry metadata for all documents
            doc.add(new StringField(FILENAME_FIELD, fileName, Store.YES));
            doc.add(new StoredField(OFFSET_FIELD, offset));
            doc.add(new StoredField(LENGTH_FIELD, lineRecord.length()));

            // Using 'Update' in case this doc/bizId has been exported twice
            iwriter.updateDocument(bizIdTerm(entryBean), doc);

            // Record progress through the file
            updateProgress(fileName, lineRecord.end(), iwriter);
        }

        private @Nonnull Term bizIdTerm(@Nonnull Bean bean) {
            return new Term(Bean.DOCUMENT_ID, bean.getBizId());
        }

        /**
         * Unmarshall a bean from the provided line of an archive file, as a super user of the customer that
         * the line names, so that the bean belongs to that customer (its bizCustomer, and the customer's
         * overrides of its document), whichever customer's user runs the job. Every customer's rows share
         * the archive files.
         * 
         * @param line The line: one bean's JSON.
         * @return The bean.
         * @throws RuntimeException If the line is not a bean's JSON or names no customer.
         */
        public @Nonnull Bean unmarshallBean(@Nonnull String line) {
            try {
                Bean bean = (Bean) JSON.unmarshall(lineUser(line), line);
                logger.trace("Unmarshalled {}", bean);
                return bean;
            } catch (Exception e) {
                logger.atFatal()
                      .withThrowable(e)
                      .log("Could not unmarshall archive entry: {}", line);
                throw new RuntimeException("Could not unmarshall record", e);
            }
        }

        /**
         * The super user, of the customer that a line of an archive file names, to unmarshall the line as.
         * One is made for each customer, with the name and id of the job's user.
         *
         * @param line The line: one bean's JSON.
         * @return The customer's super user.
         * @throws Exception If the line is not JSON.
         * @throws IllegalArgumentException If the line names no customer.
         */
        private @Nonnull User lineUser(@Nonnull String line) throws Exception {
            // read without metadata, so the line's own values are seen
            Object values = JSON.unmarshall(line);
            Object customerName = (values instanceof Map<?, ?> map) ? map.get(Bean.CUSTOMER_NAME) : null;
            if ((! (customerName instanceof String name)) || name.isBlank()) {
                throw new IllegalArgumentException("The archive entry names no customer");
            }

            return customerUsers.computeIfAbsent(name, n -> {
                User jobUser = CORE.getUser();
                SuperUser result = new SuperUser();
                result.setCustomerName(n);
                result.setName(jobUser.getName());
                result.setId(jobUser.getId());
                return result;
            });
        }

        private void updateProgress(@Nonnull String fileName, @Nonnull Long offset, @Nonnull IndexWriter iwriter) throws IOException {
            Document progressDoc = new Document();
            progressDoc.add(new StringField(PROGRESS_FILENAME_FIELD, fileName, Store.YES));
            progressDoc.add(new LongField(PROGRESS_OFFSET_FIELD, offset, Store.YES));

            iwriter.updateDocument(new Term(PROGRESS_FILENAME_FIELD, fileName), progressDoc);
            logger.trace("Marking file progress; file={}, offset={}", fileName, offset);
        }

        /**
         * Search the archive directory for files (no-recursion); if the file is longer tha
         * 
         * @return
         * @throws IOException
         * @throws ParseException
         */
        private @Nonnull List<IndexableFile> identifyUnindexed() throws IOException {
            List<File> archives = listArchiveFiles(archiveDir);
            logger.debug("{} archive files found in {}", archives.size(), archiveDir);

            List<IndexableFile> unindexed = new ArrayList<>();
            
            Directory directory = archiveLuceneIndexerSingleton
    				.getLuceneConfigs()
    				.get(docConfig).indexDirectory();
            try (DirectoryReader ireader = DirectoryReader.open(directory);
                    Analyzer analyzer = newAnalyzer()) {
                IndexSearcher isearcher = new IndexSearcher(ireader);

                for (File file : archives) {

                    logger.trace("Looking for unindexed changes to {}", file);

                    // Query the index
                    // We're going to use just the file name (rather than path)
                    // to identify files, so the archive & index can be moved
                    // if needed
                    Query query = new TermQuery(new Term(PROGRESS_FILENAME_FIELD, file.getName()));
                    TopDocs td = isearcher.search(query, 1);

                    if (td.scoreDocs.length == 0) {
                        logger.trace("No index entry for {}", file);
                        unindexed.add(new IndexableFile(file, 0));
                        continue;
                    }

                    Document doc = ireader.storedFields()
                                          .document(td.scoreDocs[0].doc);
                    // compare size to expected size
                    final long actualSize = file.length();
                    IndexableField offsetField = doc.getField(PROGRESS_OFFSET_FIELD);
                    Number offsetValue = offsetField.numericValue();
                    if (offsetValue.longValue() == actualSize) {
                        // No changes since last time
                        logger.trace("No changes to index for {} [{}]", file, actualSize);
                        continue;
                    }

                    logger.trace("Unindexed changes in {}, indexed offset: {}; actual size: {}",
                            file, offsetValue, actualSize);

                    // add changes to unindexed
                    unindexed.add(new IndexableFile(file, offsetValue.longValue()));
                }
            } catch (@SuppressWarnings("unused") IndexNotFoundException infe) {
                // If the index doesn't exist we'll need to index every file starting
                // from byte zero.
                logger.info("No index found at {}", indexDir);
                return archives.stream()
                               .map(f -> new IndexableFile(f, 0))
                               .collect(toList());
            }

            return unindexed;
        }
    }

    /**
     * List the .archive files in the given archive directory.
     * 
     * @return
     * @throws IOException
     */
    private static @Nonnull List<File> listArchiveFiles(@Nonnull Path dir) throws IOException {
        try (Stream<Path> s = Files.list(dir)) {
            return s.map(Path::toFile)
                    .filter(File::isFile)
                    .filter(f -> f.getName()
                                  .endsWith(ARCHIVE_FILE_SUFFIX))
                    .collect(toList());
        }
    }

    /**
     * Tuple record for tracking where to start indexing .archive files
     */
    private static record IndexableFile(@Nonnull File file, long startOffset) {
    }

    /**
     * Captures indexing failures with associated file and archive document context.
     */
    private static class IndexingException extends Exception {

		private static final long serialVersionUID = -8254103685541152687L;
		private final String filename;
        private final ArchiveDocConfig documentType;

        /**
         * Creates an indexing exception.
         *
         * @param message Failure message.
         * @param cause Underlying cause.
         * @param filename Archive file name being processed.
         * @param documentType Archive document configuration.
         */
        public IndexingException(@Nullable String message, @Nullable Throwable cause, @Nonnull String filename, @Nonnull ArchiveDocConfig documentType) {
            super(message, cause);
            this.filename = filename;
            this.documentType = documentType;
        }

        public @Nonnull String getFilename() {
            return filename;
        }

        public @Nonnull ArchiveDocConfig getDocumentType() {
            return documentType;
        }
    }
}
