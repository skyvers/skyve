package org.skyve.archive.support;

import java.text.ParseException;
import java.util.Date;

import org.apache.lucene.document.DateTools;
import org.apache.lucene.document.DateTools.Resolution;
import org.apache.lucene.document.Document;
import org.skyve.domain.Bean;
import org.skyve.domain.types.Timestamp;
import org.skyve.metadata.model.document.ModuleDocument;
import org.skyve.persistence.DocumentFilter;

import jakarta.annotation.Nonnull;

/**
 * SPI for converting domain beans to Apache Lucene {@link org.apache.lucene.document.Document}
 * instances for content-store indexing.
 *
 * <p>Implementations are registered with the content search subsystem and called during
 * archive indexing to transform an {@link org.skyve.domain.Bean} into a Lucene document
 * with searchable fields.
 *
 * <p>Each implementation handles a specific module/document type (as reported by
 * {@link #handles}) and must produce a consistent set of Lucene fields so that
 * search queries can be constructed against known field names.
 *
 * <p>The document must index the bean's id in a field named {@link Bean#DOCUMENT_ID} with norms or doc values, for
 * example as a {@link org.apache.lucene.document.TextField}, as Skyve's Audit and MailLog converters do; a
 * {@link org.apache.lucene.document.StringField} omits norms. An archived list that is unfiltered, or whose filter has
 * only negations, finds every archived bean with a {@link org.apache.lucene.search.FieldExistsQuery} on that field,
 * which in Lucene 9.7 throws an {@link IllegalStateException} for a field indexed with neither.
 *
 * <p>Utility methods {@link #dateToString}/{@link #stringToDate} and
 * {@link #toSortBinding} are provided to standardise field naming and date encoding
 * across implementations.
 *
 * @see ArchiveableBean
 */
public interface DocumentConverter {

    /**
     * Convert the provided bean into a lucene document to be added to the index.
     * 
     * @param bean
     * @return
     */
    public @Nonnull Document convert(@Nonnull Bean bean);

    /**
     * Does this converter handle the given module/document?
     * 
     * @param module
     * @param document
     * @return
     */
    public boolean handles(@Nonnull String module, @Nonnull String document);

    /**
     * Does this converter handle the given document? A typed shortcut for
     * {@link #handles(String, String)}. Pass the constant of the document's owning module, such as
     * {@code AdminDocument.AUDIT}: converters match the names as given.
     *
     * @param document The compile-time document reference
     * @return true if this converter handles the referenced document
     */
    public default boolean handles(@Nonnull ModuleDocument document) {
        return handles(document.moduleName(), document.documentName());
    }

    /**
     * Prepare an exported bean before it is written to an archive file.
     * <p>
     * Called once per bean by the archive export job, before the bean is marshalled to the archive.
     * Implementations can clear values that should not be archived - for example content IDs, whose
     * content is not archived and is garbage collected once the archived row is hard deleted.
     * The default implementation does nothing.
     *
     * @param bean	The bean being archived (usually a projected {@link org.skyve.domain.DynamicBean}).
     */
    public default void prepareForArchive(@Nonnull Bean bean) {
        // nothing to prepare by default
    }

    /**
     * Restrict which rows the archive export job may export.
     * <p>
     * Called by the archive export job for each batch, before the batch's rows are read, with the filter of the
     * batch's query, which already selects the rows not yet exported. Implementations may only add conditions to the
     * filter, so that every row the batch reads is one that may be exported - for example, only rows created before
     * a delay, while they can still change. The default implementation adds none, so every row not yet exported is
     * exported.
     *
     * @param filter	The filter of the batch's query, to add conditions to.
     * @param now	The time the batch started, taken once for the batch.
     */
    public default void restrictExport(@Nonnull DocumentFilter filter, @Nonnull Timestamp now) {
        // nothing to restrict by default
    }

    public static @Nonnull String dateToString(@Nonnull Date date) {
        return DateTools.dateToString(date, Resolution.MILLISECOND);
    }

    public static @Nonnull Date stringToDate(@Nonnull String dateStr) {
        try {
            return DateTools.stringToDate(dateStr);
        } catch (ParseException e) {
            throw new RuntimeException("Unable to parse date string: " + dateStr, e);
        }
    }
    
    /**
     * If we use the same field name for the SortedDocValuesField as we do for
     * the stored field we run into this error:
     * 
     * <pre>
     * Term [4f 66 66 69 63 65] exists in doc values but not in the terms index
     * </pre>
     * 
     * I believe this is because the terms in the stored field have gone through the
     * analyzer's filter (lowercase, most likely). Storing the sort field under
     * a different name sidesteps the issues.
     * 
     * @see https://github.com/apache/lucene/issues/12067
     * 
     * @param binding
     * @return
     */
    public static @Nonnull String toSortBinding(@Nonnull String binding) {
        return binding + "_sort";
    }
}
