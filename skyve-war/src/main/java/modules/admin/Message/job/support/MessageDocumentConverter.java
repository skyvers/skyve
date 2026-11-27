package modules.admin.Message.job.support;

import org.apache.lucene.document.Document;
import org.apache.lucene.document.Field.Store;
import org.apache.lucene.document.SortedDocValuesField;
import org.apache.lucene.document.TextField;
import org.apache.lucene.util.BytesRef;
import org.skyve.archive.support.DocumentConverter;
import org.skyve.domain.Bean;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.cockpit.MessageLimits;
import org.skyve.persistence.DocumentFilter;

import jakarta.annotation.Nonnull;
import modules.admin.domain.Message;

/**
 * Converts archived cockpit messages into Lucene documents, and holds back young messages from export.
 *
 * <p>The fields are those that the cockpit's merged read and the message auditors' search use, each a
 * {@link TextField} that the archive's keyword analyzer keeps as one lower-cased term: the message's {@code bizId}
 * and {@code bizCustomer} (every archive query names the customer, as the index is shared by every customer), its
 * {@code threadId}, {@code authorUserId}, {@code authorName}, {@code createdTime} and its whole {@code text}, for
 * "contains". {@code bizId} and {@code createdTime} also have sort fields, as a thread pages newest first by them.
 * The mentions, the record link and the edited time are not indexed. A text of
 * {@value MessageLimits#MAX_TEXT_LENGTH} characters is at most 24,000 bytes of UTF-8, inside Lucene's limit of 32,766
 * bytes for a term.
 */
public class MessageDocumentConverter implements DocumentConverter {
	/**
	 * Converts a message into a Lucene document.
	 *
	 * @param bean	The message.
	 * @return	The document.
	 */
	@Override
	@SuppressWarnings("null") // the document makes the thread, the author, the text and the created time required
	public @Nonnull Document convert(@Nonnull Bean bean) {
		Message message = (Message) bean;
		Document result = new Document();

		String bizId = message.getBizId();
		result.add(new TextField(Bean.DOCUMENT_ID, bizId, Store.YES));
		result.add(sortField(Bean.DOCUMENT_ID, bizId));
		result.add(new TextField(Bean.CUSTOMER_NAME, message.getBizCustomer(), Store.YES));
		result.add(new TextField(Message.threadIdPropertyName, message.getThreadId(), Store.YES));
		result.add(new TextField(Message.authorUserIdPropertyName, message.getAuthorUserId(), Store.YES));
		String authorName = message.getAuthorName();
		if (authorName != null) {
			result.add(new TextField(Message.authorNamePropertyName, authorName, Store.YES));
		}
		String createdTime = DocumentConverter.dateToString(message.getCreatedTime());
		result.add(new TextField(Message.createdTimePropertyName, createdTime, Store.YES));
		result.add(sortField(Message.createdTimePropertyName, createdTime));
		result.add(new TextField(Message.textPropertyName, message.getText(), Store.YES));
		return result;
	}

	/**
	 * Tells whether this converter is the one for a document.
	 *
	 * @param module	The module's name.
	 * @param document	The document's name.
	 * @return	{@code true} for {@code admin.Message}.
	 */
	@Override
	public boolean handles(@Nonnull String module, @Nonnull String document) {
		return Message.MODULE_NAME.equals(module) && Message.DOCUMENT_NAME.equals(document);
	}

	/**
	 * Exports only messages created more than {@link MessageLimits#EXPORT_DELAY_MILLIS} before the batch started
	 * (plan decision 51): longer than the edit window, so a message is exported once it can no longer change, and a
	 * message deleted inside its window never reaches the archive.
	 *
	 * @param filter	The filter of the batch's query.
	 * @param now	The time the batch started.
	 */
	@Override
	public void restrictExport(@Nonnull DocumentFilter filter, @Nonnull Timestamp now) {
		filter.addLessThan(Message.createdTimePropertyName, new Timestamp(now.getTime() - MessageLimits.EXPORT_DELAY_MILLIS));
	}

	/**
	 * Makes the sort field of an indexed value.
	 *
	 * @param binding	The field's name.
	 * @param value	The value.
	 * @return	The doc values field, named by {@link DocumentConverter#toSortBinding(String)}.
	 */
	private static @Nonnull SortedDocValuesField sortField(@Nonnull String binding, @Nonnull String value) {
		return new SortedDocValuesField(DocumentConverter.toSortBinding(binding), new BytesRef(value));
	}
}
