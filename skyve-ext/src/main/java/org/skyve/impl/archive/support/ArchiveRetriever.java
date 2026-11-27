package org.skyve.impl.archive.support;

import static java.util.Collections.emptyList;
import static org.apache.commons.lang3.StringUtils.toRootLowerCase;
import static java.util.stream.Collectors.joining;
import static org.skyve.impl.archive.support.ArchiveUtils.ARCHIVE_CHARSET;

import java.io.IOException;
import java.io.RandomAccessFile;
import java.io.Serializable;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.stream.Stream;

import org.apache.logging.log4j.LogManager;
import org.apache.logging.log4j.Logger;
import org.apache.lucene.document.Document;
import org.apache.lucene.index.DirectoryReader;
import org.apache.lucene.index.IndexNotFoundException;
import org.apache.lucene.index.Term;
import org.apache.lucene.search.BooleanClause.Occur;
import org.apache.lucene.search.BooleanQuery;
import org.apache.lucene.search.IndexSearcher;
import org.apache.lucene.search.Query;
import org.apache.lucene.search.ScoreDoc;
import org.apache.lucene.search.Sort;
import org.apache.lucene.search.TermQuery;
import org.apache.lucene.search.TopDocs;
import org.apache.lucene.store.Directory;
import org.ehcache.Cache;
import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.cache.ArchivedDocumentCacheConfig;
import org.skyve.cache.Caching;
import org.skyve.domain.Bean;
import org.skyve.impl.archive.job.IndexArchivesJob;
import org.skyve.impl.archive.list.LuceneFilter;
import org.skyve.impl.metadata.user.SuperUser;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.UtilImpl.ArchiveConfig.ArchiveDocConfig;
import org.skyve.metadata.user.User;
import org.skyve.util.JSON;
import org.skyve.util.Util;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Utility class for retrieving Beans archived to file.
 */
/**
 * Reads archived document records from the flat-file archive store.
 *
 * <p>Uses a Lucene index hit (doc id and byte offset) returned by
 * {@link ArchivedDocumentListModel} to locate and deserialise the corresponding
 * record in the archive file via random-access file I/O.
 */
@SuppressWarnings({"boxing", "static-method"})
public class ArchiveRetriever {

    private final Logger logger = LogManager.getLogger();

    private static final String READ_ONLY = "r";
    
    private static final ArchiveLuceneIndexerSingleton archiveLuceneIndexerSingleton = ArchiveLuceneIndexerSingleton.getInstance();

    private static final class SingletonHolder {
        private static final ArchiveRetriever INSTANCE = new ArchiveRetriever();
    }

    private ArchiveRetriever() {

    }

    public static @Nonnull ArchiveRetriever getInstance() {
        return SingletonHolder.INSTANCE;
    }

    /**
     * Restricts an archive search to the reading user's customer, in a multi-tenant installation
     * ({@link UtilImpl#CUSTOMER} not set), where every customer's archived beans share one index; each is
     * indexed with its customer under {@link Bean#CUSTOMER_NAME}. A single-customer installation's
     * searches are not changed.
     *
     * @param query The search.
     * @return The search, restricted to the customer of the thread persistence's user when the installation
     *         is multi-tenant.
     */
    public static @Nonnull Query forTheReadersCustomer(@Nonnull Query query) {
        if (UtilImpl.CUSTOMER != null) {
            return query;
        }

        Term customer = new Term(Bean.CUSTOMER_NAME, toRootLowerCase(CORE.getUser().getCustomerName()));
        return new BooleanQuery.Builder().add(query, Occur.MUST)
                                         .add(new TermQuery(customer), Occur.FILTER)
                                         .build();
    }

    /**
     * Unmarshalls a line of an archive file as a super user of the customer that the line names, so that the
     * bean belongs to that customer (its bizCustomer, and the customer's overrides of its document), whoever
     * reads it. Every customer's rows share the archive files. The super user has the name and id of the
     * thread persistence's user.
     *
     * @param line The line: one bean's JSON.
     * @return The bean.
     * @throws IllegalArgumentException If the line names no customer, or is not a bean.
     * @throws Exception If the line is not a bean's JSON.
     */
    public static @Nonnull Bean unmarshallLine(@Nonnull String line) throws Exception {
        // read without metadata, so the line's own values are seen
        Object values = JSON.unmarshall(line);
        Object customerName = (values instanceof Map<?, ?> map) ? map.get(Bean.CUSTOMER_NAME) : null;
        if ((! (customerName instanceof String name)) || name.isBlank()) {
            throw new IllegalArgumentException("The archive entry names no customer");
        }

        User reader = CORE.getUser();
        SuperUser lineUser = new SuperUser();
        lineUser.setCustomerName(name);
        lineUser.setName(reader.getName());
        lineUser.setId(reader.getId());
        if (! (JSON.unmarshall(lineUser, line) instanceof Bean bean)) {
            throw new IllegalArgumentException("The archive entry is not a bean");
        }
        return bean;
    }

    /**
     * Retrieve 0 or 1 archived beans via that <em>Bean</em>'s bizId. If the bean has
     * been archived more than once which instance is returned is not defined (though
     * they should be identical). Requires the Bean's bizId to have been stored in a
     * field called "bizId".
     * 
     * @param bizId bizId of the archived bean to retrieve
     * @return an Optional containing the requested Bean, or an empty optional
     *         if it could not be found.
     */
    public @Nonnull <T extends Bean> Optional<T> retrieveByBizId(@Nonnull ArchiveDocConfig docConfig, @Nonnull String bizId) {

        try {
            LuceneFilter filter = new LuceneFilter();
            filter.addEquals(Bean.DOCUMENT_ID, bizId);

            List<ArchiveEntry> entries = searchIndex(docConfig, filter, null, 1);
            if (entries.isEmpty()) {
                return Optional.empty();
            }

            ArchiveEntry entry = entries.get(0);
            return Optional.ofNullable(retrieveBean(entry));
        } catch (IndexNotFoundException e) {
            logger.warn("No index available: {}", docConfig, e);
            return Optional.empty();
        } catch (IOException e) {
            throw new RuntimeException(e);
        }
    }

    /**
     * Retrive all archived beans that match the supplied <em>LuceneFilter</em>, best matches first.
     * 
     * @param docConfig The archived document type
     * @param filter Filter to use to search the index
     * @param maxResults The most results to return
     * @return a list of results (empty if none are found)
     */
    public @Nonnull <T extends Bean> List<T> retrieveAll(@Nonnull ArchiveDocConfig docConfig, @Nonnull LuceneFilter filter, int maxResults) {
        return retrieveAll(docConfig, filter, null, maxResults);
    }

    /**
     * Retrieve the first archived beans, in the given order, that match the supplied <em>LuceneFilter</em>.
     * Only the beans returned are read from the archive files.
     * 
     * @param docConfig The archived document type
     * @param filter Filter to use to search the index
     * @param sort The order of the results, on fields the document's converter indexed with doc values (see
     *            {@link org.skyve.archive.support.DocumentConverter#toSortBinding(String)}), or null for the
     *            best matches first
     * @param maxResults The most results to return
     * @return a list of results (empty if none are found)
     */
    public @Nonnull <T extends Bean> List<T> retrieveAll(@Nonnull ArchiveDocConfig docConfig,
                                                            @Nonnull LuceneFilter filter,
                                                            @Nullable Sort sort,
                                                            int maxResults) {

        try {
            List<ArchiveEntry> entries = searchIndex(docConfig, filter, sort, maxResults);

            List<T> beans = new ArrayList<>(entries.size());
            for (ArchiveEntry entry : entries) {
                T a = retrieveBean(entry);
                beans.add(a);
            }

            return beans;
        } catch (IndexNotFoundException e) {
            logger.warn("No index available: {}", docConfig, e);
            return emptyList();
        } catch (IOException e) {
            throw new RuntimeException(e);
        }

    }

    /**
     * Search the archive index using the provided filter, returning the file
     * and offset where each result record can be found, in the given order; or an empty list
     * if nothing is found.
     * 
     * @param docConfig The archived document type
     * @param filter Filter to use to search the index
     * @param sort The order of the results, or null for the best matches first
     * @param maxResults The most results to return
     * @return The location of each result, in order
     * @throws IOException If the index cannot be read
     */
    private @Nonnull List<ArchiveEntry> searchIndex(@Nonnull ArchiveDocConfig docConfig,
                                                    @Nonnull LuceneFilter filter,
                                                    @Nullable Sort sort,
                                                    int maxResults) throws IOException {

        Path indexPath = docConfig.getIndexDirectory();
        logger.debug("Searching for {}; using index at {}", filter, indexPath);

        Directory directory = archiveLuceneIndexerSingleton
				.getLuceneConfigs()
				.get(docConfig).indexDirectory();
        try (DirectoryReader ireader = DirectoryReader.open(directory)) {

            IndexSearcher isearcher = new IndexSearcher(ireader);
            Query query = forTheReadersCustomer(filter.toQuery());
            TopDocs td = (sort == null) ?
                            isearcher.search(query, maxResults) :
                            isearcher.search(query, maxResults, sort);

            if (td.scoreDocs.length < 1) {
                logger.debug("No index entries found for {}", filter);
                return emptyList();
            }

            List<ArchiveEntry> entries = new ArrayList<>();

            for (ScoreDoc sd : td.scoreDocs) {

                int docID = sd.doc;
                Document doc = ireader.storedFields()
                                      .document(docID);

                long offset = doc.getField(IndexArchivesJob.OFFSET_FIELD)
                                 .numericValue()
                                 .longValue();
                long length = doc.getField(IndexArchivesJob.LENGTH_FIELD)
                                 .numericValue()
                                 .longValue();
                String fileName = doc.get(IndexArchivesJob.FILENAME_FIELD);

                ArchiveEntry entry = new ArchiveEntry(docConfig, fileName, offset, length);
                entries.add(entry);
            }

            logger.debug("Found {} results for {}", entries.size(), filter);
            return entries;
        }
    }

    @SuppressWarnings("unchecked")
    private @Nonnull <T extends Bean> T retrieveBean(@Nonnull ArchiveEntry entry) {

        Cache<Serializable, Bean> cache = getCache();

        Bean cachedBean = cache.get(entry.cacheKey());
        if (cachedBean != null) {
            logger.trace("Returning cached bean {} for {}", cachedBean, entry.cacheKey());
            return (T) cachedBean;
        }

        Bean bean = loadBeanFromFile(entry);
        cache.put(entry.cacheKey(), bean);

        return (T) bean;
    }

    private synchronized @Nonnull Cache<Serializable, Bean> getCache() {
        Caching caching = EXT.getCaching();
        if (caching.isEHCache(ArchivedDocumentCacheConfig.CACHE_NAME)) {
            return caching.getEHCache(ArchivedDocumentCacheConfig.CACHE_NAME, Serializable.class, Bean.class);
        }

        Cache<Serializable, Bean> cache = caching.createEHCache(Util.getArchiveConfig()
                                                                   .cacheConfig());
        logger.debug("Created cache {}", cache);
        return cache;
    }

    @SuppressWarnings("unchecked")
    private @Nonnull <T extends Bean> T loadBeanFromFile(@Nonnull ArchiveEntry entry) {
        try {
            Path archiveFilePath = getArchiveFilePath(entry);
            String line = readLine(archiveFilePath, entry.offset(), entry.length());
            T bean = (T) unmarshallLine(line);
            bean.originalValues()
                .clear();
            return bean;
        } catch (Exception e) {
            logger.atFatal()
                  .withThrowable(e)
                  .log("Unable to retrieve archived entry {}", entry);
            throw new RuntimeException(e);
        }
    }

    /**
     * Read from the given file, starting at the provided offset, reading in the given
     * number of bytes. Converting the results to a String (utf8) for returning.
     */
    private @Nonnull String readLine(@Nonnull Path filePath, long offset, long length) throws IOException {

        logger.trace("Retrieving {} bytes from {} at {}", length, filePath, offset);

        // If this throws an ArithmeticException this record is longer than Integer.MAX_VALUE (2GB)
        // and can't be handled with a plain old byte array. The data on disk and in the index is
        // fine, but this method isn't written to handle that much data and will need to be updated
        // This is unlikely to ever be an issue, as a string is capped at Integer.MAX_VALUE bytes
        // anyway
        int lengthAsInt = Math.toIntExact(length);

        try (RandomAccessFile raf = new RandomAccessFile(filePath.toFile(), READ_ONLY)) {

            raf.seek(offset);
            byte[] bytes = new byte[lengthAsInt];
            raf.readFully(bytes);

            return new String(bytes, ARCHIVE_CHARSET);
        }
    }

    private @Nonnull Path getArchiveFilePath(@Nonnull ArchiveEntry entry) {

        Path p = entry.docConfig()
                      .getArchiveDirectory()
                      .resolve(entry.fileName());

        if (Files.isRegularFile(p)) {
            return p;
        }

        throw new IllegalArgumentException("Archive file path '" + p + "' is not valid");
    }

    private record ArchiveEntry(@Nonnull ArchiveDocConfig docConfig, @Nonnull String fileName, long offset, long length) {

        public @Nonnull String cacheKey() {

            return Stream.of(docConfig.module(), docConfig.document(), fileName, offset, length)
                         .map(String::valueOf)
                         .collect(joining("-"));
        }
    }
}
