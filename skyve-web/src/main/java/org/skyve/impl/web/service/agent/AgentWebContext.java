package org.skyve.impl.web.service.agent;

import java.io.Serializable;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;

import org.skyve.domain.Bean;
import org.skyve.domain.messages.MessageSeverity;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.web.AbstractWebContext;
import org.skyve.util.OWASP;
import org.skyve.util.Util;
import org.skyve.web.BackgroundTask;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The web context of an agent's conversation: a conversation with no HTTP session, which the agent service keeps in
 * the agent conversation cache ({@link AgentConversations}), never in the browser's.
 *
 * <p>It records the key of the principal that opened it, which alone may resume it, and the delete awaiting the
 * person's confirmation, if there is one. Growls and messages are kept as sanitised markup, as the SmartClient web
 * context keeps them, for the observation to answer as text; they are not serialised, so each request answers its own.
 * A background task reads its conversation from the browser's cache, so {@link #background(Class)} and
 * {@link #backgroundWithoutCachingConversation(Class)} are refused.
 *
 * <p>Threading: thread-confined, as every web context; one request at a time works on a conversation (see
 * {@link AgentConversations#lock(String)}).
 */
final class AgentWebContext extends AbstractWebContext {
	/** The serialisation version of this class. */
	private static final long serialVersionUID = -2385614426771053517L;

	/**
	 * A delete awaiting the person's confirmation, as the conversation keeps it until it is used or expires.
	 *
	 * <p>Threading: immutable.
	 *
	 * @param id the confirmation's id: random, opaque and single use; never {@code null}
	 * @param bizId the bizId of the bean to delete; never {@code null}
	 * @param bizLock the bean's optimistic lock when the confirmation was asked for, or {@code null} for a bean never
	 * 			saved
	 * @param expires when the confirmation stops working, in milliseconds since the epoch
	 * @param message what the person is asked, in plain text; never {@code null}
	 * @param title a short plain-text title of what is deleted; never {@code null}
	 */
	record PendingConfirmation(@Nonnull String id,
								@Nonnull String bizId,
								@Nullable String bizLock,
								long expires,
								@Nonnull String message,
								@Nonnull String title) implements Serializable {
		/**
		 * Returns the pending confirmation as text without its id, so that logging or printing it never shows the id.
		 *
		 * @return the bean, expiry, message and title; never {@code null}
		 */
		@Override
		public @Nonnull String toString() {
			return "PendingConfirmation[bizId=" + bizId + ", expires=" + expires + ", title=" + title + ']';
		}
	}

	/** The key of the principal that opened the conversation, which alone may resume it. */
	private final @Nonnull String principalKey;
	/** The delete awaiting the person's confirmation, or {@code null} for none. */
	private @Nullable PendingConfirmation pendingConfirmation;

	/** The growls of this request, as sanitised markup, or {@code null} until the first. */
	private transient @Nullable List<Map<String, String>> growls;
	/** The messages of this request, as sanitised markup, or {@code null} until the first. */
	private transient @Nullable List<Map<String, String>> messages;

	/**
	 * Creates the web context of a new conversation, with no HTTP session.
	 *
	 * @param key the conversation's key, a UUID; never {@code null}
	 * @param principalKey the key of the principal that opens the conversation; never {@code null}
	 */
	AgentWebContext(@Nonnull String key, @Nonnull String principalKey) {
		super(key);
		this.principalKey = principalKey;
	}

	/**
	 * Returns the key of the principal that opened the conversation.
	 *
	 * @return the key; never {@code null}
	 */
	@Nonnull String getPrincipalKey() {
		return principalKey;
	}

	/**
	 * Returns the delete awaiting the person's confirmation.
	 *
	 * @return the pending confirmation, or {@code null} for none
	 */
	@Nullable PendingConfirmation getPendingConfirmation() {
		return pendingConfirmation;
	}

	/**
	 * Sets, or clears, the delete awaiting the person's confirmation.
	 *
	 * @param pendingConfirmation the pending confirmation, or {@code null} to clear it
	 */
	void setPendingConfirmation(@Nullable PendingConfirmation pendingConfirmation) {
		this.pendingConfirmation = pendingConfirmation;
	}

	/**
	 * Adds a growl, as its sanitised markup (see {@link OWASP#sanitiseMessage(String)}), as the SmartClient web context
	 * does.
	 */
	@Override
	public void growl(@Nonnull MessageSeverity severity, @Nonnull String message) {
		growls = added(growls, severity, message);
	}

	/**
	 * Adds a message, as its sanitised markup (see {@link OWASP#sanitiseMessage(String)}), as the SmartClient web
	 * context does.
	 */
	@Override
	public void message(@Nonnull MessageSeverity severity, @Nonnull String message) {
		messages = added(messages, severity, message);
	}

	/**
	 * Adds a growl or message entry to a list, made if there is none yet.
	 *
	 * @param list the growls or messages so far, or {@code null} for none
	 * @param severity the severity; never {@code null}
	 * @param message the text or i18n key; never {@code null}
	 * @return the list with the entry added; never {@code null}
	 */
	private static @Nonnull List<Map<String, String>> added(@Nullable List<Map<String, String>> list,
																@Nonnull MessageSeverity severity,
																@Nonnull String message) {
		List<Map<String, String>> result = (list == null) ? new ArrayList<>() : list;
		result.add(item(severity, message));
		return result;
	}

	/**
	 * Builds a growl or message entry.
	 *
	 * @param severity the severity; never {@code null}
	 * @param message the text or i18n key; never {@code null}
	 * @return the entry, with its {@code severity} and its sanitised {@code summary}; never {@code null}
	 */
	private static @Nonnull Map<String, String> item(@Nonnull MessageSeverity severity, @Nonnull String message) {
		Map<String, String> result = new TreeMap<>();
		result.put("severity", severity.toString());
		result.put("summary", OWASP.sanitiseMessage(Util.nullSafeI18n(message)));
		return result;
	}

	/**
	 * {@inheritDoc}
	 *
	 * @return the growls of this request, or {@code null} for none
	 */
	@Override
	public @Nullable List<Map<String, String>> getGrowls() {
		return growls;
	}

	/**
	 * {@inheritDoc}
	 *
	 * @return the messages of this request, or {@code null} for none
	 */
	@Override
	public @Nullable List<Map<String, String>> getMessages() {
		return messages;
	}

	/**
	 * Commits the conversation's transaction and keeps the conversation in the agent conversation cache
	 * ({@link AgentConversations#put(AgentWebContext)} does both), then begins a new transaction for the code that
	 * carries on, as {@code ViewWebContext} does.
	 */
	@Override
	public void cacheConversationAndCycleTransaction() {
		AgentConversations.put(this);
		AbstractPersistence persistence = getConversation();
		if (persistence != null) {
			persistence.begin();
		}
	}

	/**
	 * Refuses: a background task reads its conversation from the browser's cache, which an agent's conversation is
	 * never in.
	 *
	 * @throws AgentRefusal {@value AgentRefusal#UNSUPPORTED}, always
	 */
	@Override
	public <T extends Bean> void background(@Nonnull Class<? extends BackgroundTask<T>> taskClass) {
		throw backgroundRefusal();
	}

	/**
	 * Refuses: a background task reads its conversation from the browser's cache, which an agent's conversation is
	 * never in.
	 *
	 * @throws AgentRefusal {@value AgentRefusal#UNSUPPORTED}, always
	 */
	@Override
	public <T extends Bean> void backgroundWithoutCachingConversation(@Nonnull Class<? extends BackgroundTask<T>> taskClass) {
		throw backgroundRefusal();
	}

	/**
	 * Builds the refusal of a background task.
	 *
	 * @return the refusal; never {@code null}
	 */
	private static @Nonnull AgentRefusal backgroundRefusal() {
		return new AgentRefusal(AgentRefusal.UNSUPPORTED, "Background tasks are not available to agents");
	}
}
