package org.skyve.impl.web.service.agent;

import java.io.Serializable;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.TreeMap;

import org.skyve.domain.Bean;
import org.skyve.domain.messages.MessageSeverity;
import org.skyve.impl.dialog.DialogsProtocol;
import org.skyve.impl.dialog.DialogsProtocol.Answer;
import org.skyve.impl.metadata.view.ViewGuard.ClientOverrides;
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
 * <p>It records the key of the principal that opened it, which alone may resume it, the operation awaiting the
 * person's confirmation, if there is one, the question awaiting its answer, if there is one (kept here, not on a frame,
 * as it waits for the whole conversation: no call but a read, an answer or a cancel runs on it meanwhile), and the
 * zoom stack: the frames the agent zoomed into below the record (its
 * current bean), outermost first, each serialised with it. The record and each frame keep what SmartClient's client-only
 * event actions changed on their view since its last server answer ({@link ClientOverrides}). Growls and messages are kept as sanitised markup, as the SmartClient web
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
	 * A call to run in place of the call that carries a confirmation or an answer: the call that asked a question,
	 * with the answers given to its questions so far, which the replay sets on the request
	 * ({@link DialogsProtocol#setAnswers(List)}).
	 *
	 * <p>Threading: immutable.
	 *
	 * @param tool the tool of the call that asked; never {@code null}
	 * @param arguments the arguments of the call that asked, as JSON text; never {@code null}
	 * @param answers the answers so far, in the order given; never {@code null}
	 */
	record Replay(@Nonnull String tool, @Nonnull String arguments, @Nonnull List<Answer> answers) implements Serializable {
		/**
		 * Returns the replay as text without its arguments and answers, which may hold what the agent may not log.
		 *
		 * @return the tool and how many answers; never {@code null}
		 */
		@Override
		public @Nonnull String toString() {
			return "Replay[tool=" + tool + ", answers=" + answers.size() + ']';
		}
	}

	/**
	 * An operation awaiting the person's confirmation, as the conversation keeps it until it is used, expires, or the
	 * conversation changes: the tool call that was held, which the confirmation replays.
	 *
	 * <p>Threading: immutable.
	 *
	 * @param id the confirmation's id: random, opaque and single use; never {@code null}
	 * @param tool the held call's tool; never {@code null}
	 * @param digest the digest of the held call's arguments ({@link DefaultAgentService#digest(Map)}); never
	 * 			{@code null}
	 * @param operations what the person confirms by it: how many times the call runs each action tagged
	 * 			{@code human} that it reached, by {@code <module>.<document>.<class>}, or {@code Delete}
	 * 			once, with those confirmed by an earlier confirmation of the same call; never {@code null} or empty
	 * @param bizId the bizId of the conversation's record (the root bean) when the person was asked; never {@code null}
	 * @param bizLock the record's optimistic lock when the person was asked, or {@code null} for a record never saved
	 * @param expires when the confirmation stops working, in milliseconds since the epoch
	 * @param message what the person is asked, in plain text; never {@code null}
	 * @param title a short plain-text title of the record the operation is on; never {@code null}
	 * @param replay what the confirmation runs when the held call answered a question (the call that asked, with the
	 * 			answers so far), or {@code null} to run the held call itself
	 */
	record PendingConfirmation(@Nonnull String id,
								@Nonnull String tool,
								@Nonnull String digest,
								@Nonnull Map<String, Integer> operations,
								@Nonnull String bizId,
								@Nullable String bizLock,
								long expires,
								@Nonnull String message,
								@Nonnull String title,
								@Nullable Replay replay) implements Serializable {
		/**
		 * Creates a pending confirmation that runs the held call itself.
		 *
		 * @param id the confirmation's id; never {@code null}
		 * @param tool the held call's tool; never {@code null}
		 * @param digest the digest of the held call's arguments; never {@code null}
		 * @param operations what the person confirms by it; never {@code null} or empty
		 * @param bizId the bizId of the conversation's record when the person was asked; never {@code null}
		 * @param bizLock the record's optimistic lock when the person was asked, or {@code null}
		 * @param expires when the confirmation stops working, in milliseconds since the epoch
		 * @param message what the person is asked, in plain text; never {@code null}
		 * @param title a short plain-text title of the record the operation is on; never {@code null}
		 */
		PendingConfirmation(@Nonnull String id,
							@Nonnull String tool,
							@Nonnull String digest,
							@Nonnull Map<String, Integer> operations,
							@Nonnull String bizId,
							@Nullable String bizLock,
							long expires,
							@Nonnull String message,
							@Nonnull String title) {
			this(id, tool, digest, operations, bizId, bizLock, expires, message, title, null);
		}

		/**
		 * Returns the pending confirmation as text without its id, so that logging or printing it never shows the id.
		 *
		 * @return the tool, operations, bean, expiry and title; never {@code null}
		 */
		@Override
		public @Nonnull String toString() {
			return "PendingConfirmation[tool=" + tool + ", operations=" + operations + ", bizId=" + bizId +
					", expires=" + expires + ", title=" + title + ", replay=" + replay + ']';
		}
	}

	/**
	 * What a question asks, as the observation shows it ({@value AgentRefusal#PENDING_QUESTION_KEY}).
	 *
	 * <p>Threading: immutable.
	 *
	 * @param questionId the question's own id ({@link org.skyve.dialog.QuestionException#getId()}), which the answer is
	 * 			given to on the request; never {@code null}
	 * @param title a short plain-text title of the record the call was on; never {@code null}
	 * @param message the question's title and message, in plain text; never {@code null}
	 * @param buttons the codes of the question's buttons, in order; never {@code null} or empty
	 * @param aborts the codes of those buttons that end the call with nothing run; never {@code null}
	 */
	record Asked(@Nonnull String questionId,
					@Nonnull String title,
					@Nonnull String message,
					@Nonnull List<String> buttons,
					@Nonnull List<String> aborts) implements Serializable {
		// nothing to see here
	}

	/**
	 * A question a call asked, awaiting its answer, as the conversation keeps it until it is answered, expires, or the
	 * call is cancelled: bound as a {@link PendingConfirmation} is, to the principal and the conversation (by where it
	 * is kept), the call that asked (its tool and the digest of its arguments), and the record and its optimistic lock
	 * as the call found them; single use.
	 *
	 * <p>Threading: immutable.
	 *
	 * @param id the pending question's id: random, opaque and single use; never {@code null}
	 * @param tool the tool of the call the agent made that asked; never {@code null}
	 * @param digest the digest of that call's arguments ({@link DefaultAgentService#digest(Map)}); never {@code null}
	 * @param bizId the bizId of the conversation's record (the root bean) when the question was asked; never
	 * 			{@code null}
	 * @param bizLock the record's optimistic lock when the question was asked, or {@code null} for a record never saved
	 * @param expires when the question stops waiting, in milliseconds since the epoch
	 * @param replay the call the answer runs again, with the answers before this one; never {@code null}
	 * @param operations what the person confirmed for the call before it asked, which its replay keeps (see
	 * 			{@link PendingConfirmation#operations()}); never {@code null}
	 * @param asked what the question asks; never {@code null}
	 */
	record PendingQuestion(@Nonnull String id,
							@Nonnull String tool,
							@Nonnull String digest,
							@Nonnull String bizId,
							@Nullable String bizLock,
							long expires,
							@Nonnull Replay replay,
							@Nonnull Map<String, Integer> operations,
							@Nonnull Asked asked) implements Serializable {
		/**
		 * Returns whether the question is still waiting.
		 *
		 * @param now the time, in milliseconds since the epoch
		 * @return {@code true} if the question has not expired
		 */
		boolean isWaiting(long now) {
			return now < expires;
		}

		/**
		 * Returns the pending question as text without its id, so that logging or printing it never shows the id.
		 *
		 * @return the tool, bean, expiry, replay and question's title; never {@code null}
		 */
		@Override
		public @Nonnull String toString() {
			return "PendingQuestion[tool=" + tool + ", bizId=" + bizId + ", expires=" + expires + ", replay=" + replay +
					", title=" + asked.title() + ']';
		}
	}

	/**
	 * How a frame of the zoom stack was opened, which says where its bean is and what leaving it runs.
	 */
	enum FrameKind {
		/** A data grid's row: the bean is the row's element of the parent's collection at the binding. */
		ROW,
		/** The {@code zoomIn} widget: the bean is the parent's association at the binding. */
		ASSOCIATION,
		/** A lookup's Edit: the bean is the parent's association at the binding, as it was. */
		LOOKUP_EDIT,
		/** A lookup's New: the bean is a new record the parent's association at the binding was set to. */
		LOOKUP_NEW,
		/** A list grid's row or new record, in a grid that continues the conversation: the frame holds the bean. */
		LIST_ROW
	}

	/**
	 * One frame of the zoom stack: a bean the agent zoomed into from the frame below (the root bean below the first).
	 *
	 * <p>Threading: immutable; its bean, if it holds one, is the conversation's.
	 *
	 * @param kind how the frame was opened; never {@code null}
	 * @param binding the grid's, lookup's or widget's binding relative to the frame below's bean, or a list grid's
	 * 			name; never {@code null}
	 * @param grid the name of the data grid a {@link FrameKind#ROW} was opened from (its binding, or {@code #2} after
	 * 			it for a second grid of the collection), whose handlers leaving the frame runs; else {@code null}
	 * @param row the row's bizId for a {@link FrameKind#ROW} or {@link FrameKind#LIST_ROW}, else {@code null}
	 * @param bean the frame's bean for a {@link FrameKind#LIST_ROW}, which no binding reaches, else {@code null}
	 * @param overrides what the client-only event actions changed on the frame's view since its last server answer, which
	 * 			the engine changes in place; never {@code null}
	 */
	record Frame(@Nonnull FrameKind kind,
					@Nonnull String binding,
					@Nullable String grid,
					@Nullable String row,
					@Nullable Bean bean,
					@Nonnull ClientOverrides overrides) implements Serializable {
		/**
		 * Creates a frame just zoomed into, whose view has had no client-only event action yet.
		 *
		 * @param kind how the frame was opened; must not be {@code null}
		 * @param binding the grid's, lookup's or widget's binding, or a list grid's name; must not be {@code null}
		 * @param grid the data grid a {@link FrameKind#ROW} was opened from, else {@code null}
		 * @param row the row's bizId for a {@link FrameKind#ROW} or {@link FrameKind#LIST_ROW}, else {@code null}
		 * @param bean the frame's bean for a {@link FrameKind#LIST_ROW}, else {@code null}
		 */
		Frame(@Nonnull FrameKind kind, @Nonnull String binding, @Nullable String grid, @Nullable String row, @Nullable Bean bean) {
			this(kind, binding, grid, row, bean, new ClientOverrides());
		}

		/**
		 * Returns the frame with another bean in it: for a {@link FrameKind#LIST_ROW} the bean itself, else only its
		 * bizId as the row, when the frame is a row's; the client-only event actions' record stays the frame's.
		 *
		 * @param replacement the bean that replaced the frame's; never {@code null}
		 * @return the frame; never {@code null}
		 */
		@Nonnull Frame with(@Nonnull Bean replacement) {
			return new Frame(kind,
								binding,
								grid,
								(row == null) ? null : replacement.getBizId(),
								(kind == FrameKind.LIST_ROW) ? replacement : null,
								overrides);
		}
	}

	/** The key of the principal that opened the conversation, which alone may resume it. */
	private final @Nonnull String principalKey;
	/** The operation awaiting the person's confirmation, or {@code null} for none. */
	private @Nullable PendingConfirmation pendingConfirmation;
	/** The question awaiting its answer, or {@code null} for none. */
	private @Nullable PendingQuestion pendingQuestion;
	/** The zoom stack, outermost first; empty at the record itself. */
	private final @Nonnull ArrayList<Frame> frames = new ArrayList<>();
	/** What the client-only event actions changed on the record's view since its last server answer. */
	private final @Nonnull ClientOverrides overrides = new ClientOverrides();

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
	 * Returns the operation awaiting the person's confirmation.
	 *
	 * @return the pending confirmation, or {@code null} for none
	 */
	@Nullable PendingConfirmation getPendingConfirmation() {
		return pendingConfirmation;
	}

	/**
	 * Sets, or clears, the operation awaiting the person's confirmation.
	 *
	 * @param pendingConfirmation the pending confirmation, or {@code null} to clear it
	 */
	void setPendingConfirmation(@Nullable PendingConfirmation pendingConfirmation) {
		this.pendingConfirmation = pendingConfirmation;
	}

	/**
	 * Returns the question awaiting its answer, expired or not.
	 *
	 * @return the pending question, or {@code null} for none
	 */
	@Nullable PendingQuestion getPendingQuestion() {
		return pendingQuestion;
	}

	/**
	 * Returns the question awaiting its answer, if it has not expired.
	 *
	 * @return the pending question, or {@code null} for none or an expired one
	 */
	@Nullable PendingQuestion getWaitingQuestion() {
		PendingQuestion result = pendingQuestion;
		return ((result != null) && result.isWaiting(System.currentTimeMillis())) ? result : null;
	}

	/**
	 * Sets, or clears, the question awaiting its answer.
	 *
	 * @param pendingQuestion the pending question, or {@code null} to clear it
	 */
	void setPendingQuestion(@Nullable PendingQuestion pendingQuestion) {
		this.pendingQuestion = pendingQuestion;
	}

	/**
	 * Returns the zoom stack, outermost first, for the engine to push, pop and replace frames on.
	 *
	 * @return the frames, empty at the record itself; never {@code null}
	 */
	@Nonnull List<Frame> getFrames() {
		return frames;
	}

	/**
	 * Returns what the client-only event actions changed on the record's view (the root, below every frame) since its
	 * last server answer, which the engine changes in place.
	 *
	 * @return the record; never {@code null}
	 */
	@Nonnull ClientOverrides getClientOverrides() {
		return overrides;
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
		result.put(AgentTools.SEVERITY_KEY, severity.toString());
		result.put(AgentTools.SUMMARY_KEY, OWASP.sanitiseMessage(Util.nullSafeI18n(message)));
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
	 * carries on, as {@code ViewWebContext} does. The call can no longer ask a question from here on
	 * ({@link DialogsProtocol#unmarkAskable()}): what it committed would not be rolled back for the question, so a
	 * question after it fails loudly.
	 */
	@Override
	public void cacheConversationAndCycleTransaction() {
		DialogsProtocol.unmarkAskable();
		AgentConversations.put(this);
		Objects.requireNonNull(getConversation(), "The conversation's persistence").begin();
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
