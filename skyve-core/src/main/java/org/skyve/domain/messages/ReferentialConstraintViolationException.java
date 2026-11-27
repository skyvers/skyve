package org.skyve.domain.messages;

import java.util.Collections;
import java.util.List;

import org.skyve.util.OWASP;
import org.skyve.util.Util;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Thrown when a delete is blocked by a referential integrity constraint.
 *
 * <p>Raised by the persistence layer when an attempt to delete a
 * {@link org.skyve.domain.PersistentBean} is blocked because other records reference it
 * (i.e. a foreign-key constraint would be violated). The message is localised and
 * includes the document alias, the bean's biz key, and the alias of the document that
 * references it.
 *
 * @param documentAlias            the human-readable name of the document being deleted
 * @param bizKey                   the biz key of the bean being deleted
 * @param referencingDocumentAlias the human-readable name of the referencing document
 */
@SuppressWarnings("java:S110") // This inheritance-depth warning is ridiculous for intentional framework hierarchies.
public class ReferentialConstraintViolationException extends DomainException implements MessageException {
	private static final long serialVersionUID = 4458169944531617791L;

	private static final String MESSAGE_KEY = "exception.referentialConstraintViolation";

	private List<Message> messages = null;
	
	/**
	 * Creates a new ReferentialConstraintViolationException instance. Its message for the user has the biz key
	 * HTML-escaped, as the user's data shown in markup; the exception's own message, which is logged, has it as it is.
	 * @param documentAlias the documentAlias
	 * @param bizKey the bizKey
	 * @param referencingDocumentAlias the referencingDocumentAlias
	 */
	public ReferentialConstraintViolationException(@Nullable String documentAlias, @Nullable String bizKey, @Nullable String referencingDocumentAlias) {
		super(MESSAGE_KEY, documentAlias, bizKey, referencingDocumentAlias);
		// the business key is made from the user's data, and messages are shown as markup (the logged message keeps it)
		messages = Collections.singletonList(new Message(Util.nullSafeI18n(MESSAGE_KEY,
																			documentAlias,
																			OWASP.escapeHtml(bizKey),
																			referencingDocumentAlias)));
	}

	/**
	 * Returns the messages.
	 * @return the result
	 */
	@Override
	public @Nonnull List<Message> getMessages() {
		return messages;
	}
}
