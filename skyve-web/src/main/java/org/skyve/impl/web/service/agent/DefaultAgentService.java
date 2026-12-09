package org.skyve.impl.web.service.agent;

import java.nio.charset.StandardCharsets;
import java.security.MessageDigest;
import java.util.AbstractMap.SimpleImmutableEntry;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.Iterator;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.UUID;

import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentConfirmation;
import org.skyve.agent.AgentPrincipal;
import org.skyve.agent.AgentRateLimitException;
import org.skyve.agent.AgentScope;
import org.skyve.agent.AgentService;
import org.skyve.agent.AgentTool;
import org.skyve.domain.Bean;
import org.skyve.domain.PersistentBean;
import org.skyve.domain.messages.ConversationEndedException;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.MessageException;
import org.skyve.domain.messages.SecurityException;
import org.skyve.domain.types.OptimisticLock;
import org.skyve.impl.agent.AgentTokens;
import org.skyve.impl.agent.AgentTokens.TokenRow;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.web.service.agent.AgentWebContext.PendingConfirmation;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.user.User;
import org.skyve.util.OWASP;
import org.skyve.util.logging.SkyveLoggerFactory;
import org.slf4j.Logger;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Skyve's agent service: the tool registry ({@link AgentTools}), the policy gate, the read tools
 * ({@link AgentDiscovery} and {@link AgentQuery}) and the conversation tools ({@link ConversationEngine} on the
 * conversations of {@link AgentConversations}). {@code SkyveContextListener} installs it at startup.
 *
 * <p>The gate, for every call: the thread's persistence user must be the principal's user (fail loudly); the tool must
 * exist and the principal must have its scope ({@value AgentRefusal#NOT_FOUND} otherwise); a {@link SecurityException}
 * from Skyve answers {@value AgentRefusal#SECURITY}, a {@link ConversationEndedException}
 * {@value AgentRefusal#CONVERSATION_ENDED}, and any other {@link MessageException} (validation)
 * {@value AgentRefusal#INVALID} with its messages as plain text. Each call is logged in one line at INFO (a refusal
 * at WARN): the principal's key, the user, the tool, the module and the document or query it named, the conversation's
 * key, the rows read and the milliseconds taken; never a value sent or read.
 *
 * <p>A conversation tool runs on its conversation's own persistence, made the thread's for the call: it begins a
 * transaction, runs the engine as the principal's user, keeps the conversation (committing its transaction) when the
 * operation changed it, else rolls back, then closes that persistence and makes the caller's the thread's again. A
 * refused or failed operation is rolled back and the conversation is not kept, so it stays as it was; the one
 * exception is a delete held for the person's confirmation, whose pending confirmation is kept.
 *
 * <p>The rate limit is {@value #REQUESTS_PER_MINUTE} requests a minute for each user, all of the user's tokens
 * together, counted when a request is authenticated, whatever it then does (a tool call, a tool list, a ping), so that
 * a call counts once. It is a fixed window that starts with the user's first request, in memory on each node: in a
 * cluster the effective limit is the number of nodes times this.
 *
 * <p>Thread-safe: the rate limit's windows are guarded by {@link #windows}; the conversations' index and locks are
 * {@link AgentConversations}'; there is no other state.
 */
public class DefaultAgentService implements AgentService {
	/** The requests a principal key may make in a window. */
	static final int REQUESTS_PER_MINUTE = 120;
	/** The length of a window. */
	private static final long WINDOW_MILLIS = 60_000L;
	/** How long a window is kept after it starts, before it is forgotten. */
	private static final long KEEP_MILLIS = 2 * WINDOW_MILLIS;

	/** What a token's principal key starts with, before the token's bizId. */
	private static final String TOKEN_KEY_PREFIX = "token:";
	/** What a user's rate limit key starts with, before the user's customer, a slash and the user's bizId. */
	private static final String USER_KEY_PREFIX = "user:";
	/** The most characters of a name an agent sent (a tool, module, document or query) that a log line holds. */
	static final int MAX_LOGGED_NAME = 100;

	/** The log of tokens refused and of tool calls; never a token, or a value sent or read. */
	private static final Logger LOGGER = SkyveLoggerFactory.getLogger(DefaultAgentService.class);

	/**
	 * A rate limit key's current window: when it started and the requests made in it.
	 * Guarded by {@link DefaultAgentService#windows}.
	 */
	static final class Window {
		/** When the window started, in milliseconds since the epoch. */
		private long start;
		/** The requests made in the window. */
		private int requests;
	}

	/**
	 * Each rate limit key's window, for the keys used in the last two windows' time; guarded by itself.
	 * Package-private so that a test can see which keys are kept.
	 */
	final Map<String, Window> windows = new HashMap<>();
	/** When windows were last forgotten, in milliseconds since the epoch; guarded by {@link #windows}. */
	private long lastForgotten = 0L;

	/**
	 * {@inheritDoc}
	 *
	 * @implNote The token is hashed and looked up with {@link AgentTokens#find(String)} in the thread's transaction,
	 * 			which is then committed; a scope this node does not know (a later version's) is dropped, and a token
	 * 			left with none is refused with a WARN; a {@code write} token's principal holds {@code read} too; the
	 * 			request is counted against its user's rate limit, keyed {@code user:<customer>/<userId>}; its user is
	 * 			resolved with {@code retrieveUser}, as a sign-in resolves it, and {@link AgentTokens#touch(TokenRow)}
	 * 			records its use last. A failure to record the use is logged at WARN
	 * 			with the token's bizId and does not refuse the request: when the token was last used is not part of
	 * 			deciding who the caller is. A refusal is logged with the token's bizId at most, never the token.
	 */
	@Override
	public @Nullable AgentPrincipal authenticate(@Nonnull String token) {
		if ((token.length() != AgentTokens.TOKEN_LENGTH) || (! token.startsWith(AgentTokens.TOKEN_PREFIX))) {
			LOGGER.warn("Agent token refused: it is not a Skyve token");
			return null;
		}
		AbstractPersistence persistence = AbstractPersistence.get();
		TokenRow row = AgentTokens.find(token);
		// end the request's transaction, so that nothing below waits on its connection: the user is read, and the
		// token's use recorded, on connections of their own
		persistence.commit(false);
		if (row == null) {
			LOGGER.warn("Agent token refused: unknown or revoked");
			return null;
		}
		String bizId = row.bizId();
		if (row.expires().getTime() <= System.currentTimeMillis()) {
			LOGGER.warn("Agent token {} refused: expired", bizId);
			return null;
		}
		String scopeCode = row.scope();
		AgentScope scope = scope(scopeCode);
		if (scope == null) {
			String unknown = loggable(scopeCode);
			LOGGER.warn("Agent token {} refused: its scope {} is not one this node knows", bizId, unknown);
			return null;
		}
		String key = TOKEN_KEY_PREFIX + bizId;
		String customerName = row.customerName();
		String userId = row.userId();
		int retryAfterSeconds = refuseOverLimit(USER_KEY_PREFIX + customerName + '/' + userId, System.currentTimeMillis());
		if (retryAfterSeconds > 0) {
			LOGGER.warn("Agent token {} refused: its user is over the rate limit", bizId);
			throw new AgentRateLimitException("More than " + REQUESTS_PER_MINUTE + " requests a minute; try again in " +
												retryAfterSeconds + " seconds",
												retryAfterSeconds);
		}
		String userName = row.userName();
		ProvidedRepository repository = ProvidedRepositoryFactory.getNullSafe();
		UserImpl user = null;
		try {
			user = repository.retrieveUser(customerName + '/' + userName);
		}
		catch (SecurityException e) {
			// an inactive user, or one with no roles, is refused as one that does not exist
			LOGGER.debug("Agent token {}: {}", bizId, OWASP.sanitiseLog(e.getMessage()));
		}
		if ((user == null) || (! user.getId().equals(userId))) {
			LOGGER.warn("Agent token {} refused: its user does not exist, is inactive, has no roles or was renamed", bizId);
			return null;
		}
		// the public user, or a user with no agent role (agents off for the customer, or not for this user)
		if (ProvidedRepositoryFactory.isPublicUser(user, repository) || (! user.canUseAgents())) {
			LOGGER.warn("Agent token {} refused: its user may not use agents", bizId);
			throw new SecurityException("agents", userName);
		}
		// a sign-in would make the user change it first, before anything else
		if (user.isPasswordChangeRequired()) {
			LOGGER.warn("Agent token {} refused: its user must change their password", bizId);
			throw new SecurityException("agents: change your password in Skyve first", userName);
		}
		String actedBy = "agent token " + row.name() + " (" + bizId.substring(0, 8) + ')';
		user.setActedBy(actedBy);
		try {
			AgentTokens.touch(row);
		}
		catch (RuntimeException e) {
			// what failed, in one line: the update holds the token's bizId and the time, never the token
			LOGGER.warn("Agent token {}: its use could not be recorded: {}", bizId, OWASP.sanitiseLog(e.toString()));
		}
		persistence.setUser(user);
		return new AgentPrincipal(user, key, actedBy, (scope == AgentScope.write) ? Set.of(AgentScope.read, AgentScope.write) : Set.of(scope));
	}

	/**
	 * Returns the scope a token stores, if this node knows it.
	 *
	 * @param code the scope's code, as the token stores it; never {@code null}
	 * @return the scope, or {@code null} if this node knows no scope of that code (a later version's)
	 */
	private static @Nullable AgentScope scope(@Nonnull String code) {
		for (AgentScope scope : AgentScope.values()) {
			if (scope.name().equals(code)) {
				return scope;
			}
		}
		return null;
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull List<AgentTool> tools(@Nonnull AgentPrincipal principal) {
		return AgentTools.tools(principal);
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull String instructions() {
		return AgentTools.INSTRUCTIONS;
	}

	/**
	 * {@inheritDoc}
	 *
	 * @implNote A refusal by a tool is an {@link AgentRefusal}; Skyve's security, ended conversation and validation
	 * 			exceptions are answered as refusals too; any other exception propagates to the transport. The call is
	 * 			not counted against the rate limit: its request was, when it was authenticated.
	 */
	@Override
	public @Nonnull AgentAnswer call(@Nonnull AgentPrincipal principal,
										@Nonnull String tool,
										@Nonnull Map<String, Object> arguments) {
		return answer(principal, tool, arguments, null);
	}

	/**
	 * {@inheritDoc}
	 *
	 * @implNote The confirmation is checked in the conversation, held by this request: its id (compared in constant
	 * 			time), its expiry, and the bean and optimistic lock it was asked for. It is then cleared and the
	 * 			conversation kept, before the delete runs, so that it is used up whatever the delete answers.
	 */
	@Override
	public @Nonnull AgentAnswer confirm(@Nonnull AgentPrincipal principal,
										@Nonnull String id,
										@Nonnull String tool,
										@Nonnull Map<String, Object> arguments) {
		return answer(principal, tool, arguments, id);
	}

	/**
	 * Runs one tool through the gate, as {@link #call} or {@link #confirm}.
	 *
	 * @param principal the agent; never {@code null}
	 * @param tool the tool's name; never {@code null}
	 * @param arguments the tool's arguments; never {@code null}
	 * @param confirmationId the id of the confirmation the person gave, or {@code null} for a call
	 * @return the result, or a refusal; never {@code null}
	 * @throws IllegalStateException if the thread's persistence user is not the principal's user
	 */
	private static @Nonnull AgentAnswer answer(@Nonnull AgentPrincipal principal,
												@Nonnull String tool,
												@Nonnull Map<String, Object> arguments,
												@Nullable String confirmationId) {
		if (AbstractPersistence.get().getUser() != principal.user()) {
			throw new IllegalStateException("The thread's persistence user is not the agent's user");
		}
		long started = System.currentTimeMillis();
		AgentAnswer result = null;
		try {
			AgentTool agentTool = AgentTools.tool(tool);
			AgentScope scope = (agentTool == null) ? null : agentTool.scope();
			if ((scope == null) || (! principal.scopes().contains(scope))) {
				throw new AgentRefusal(AgentRefusal.NOT_FOUND, "There is no tool " + tool);
			}
			if ((confirmationId != null) && (! AgentTools.DELETE.equals(tool))) {
				throw expired();
			}
			Map<String, Object> answer = (scope == AgentScope.write) ?
											converse(principal, tool, arguments, confirmationId) :
											run(principal, tool, arguments);
			result = new AgentAnswer(answer, null, null);
		}
		catch (RuntimeException e) {
			result = refusal(e, confirmationId);
		}
		finally {
			log(principal, tool, arguments, result, System.currentTimeMillis() - started);
		}
		return result;
	}

	/**
	 * Answers an exception of a tool as its refusal: an {@link AgentRefusal} as it is (a
	 * {@value AgentRefusal#CONVERSATION_ENDED} during a confirmation as {@value AgentRefusal#CONFIRMATION_EXPIRED}, as
	 * the confirmation has expired with its conversation); a {@link SecurityException} as
	 * {@value AgentRefusal#SECURITY}; a {@link ConversationEndedException} that application code threw as any ended
	 * conversation answers; and Skyve's other messages as {@link #invalid(MessageException)}; each as plain text.
	 *
	 * @param e the exception; never {@code null}
	 * @param confirmationId the id of the confirmation the person gave, or {@code null} for a call
	 * @return the refusal; never {@code null}
	 * @throws RuntimeException the exception itself, if it is none of these
	 */
	static @Nonnull AgentAnswer refusal(@Nonnull RuntimeException e, @Nullable String confirmationId) {
		if (e instanceof AgentRefusal agentRefusal) {
			AgentRefusal refusal = ((confirmationId != null) && AgentRefusal.CONVERSATION_ENDED.equals(agentRefusal.getCode())) ? expired() : agentRefusal;
			return new AgentAnswer(null, refusal.getCode(), refusal.getMessage(), refusal.getDetail(), refusal.getConfirmation());
		}
		if (e instanceof SecurityException) {
			return new AgentAnswer(null, AgentRefusal.SECURITY, e.getMessage());
		}
		if (e instanceof ConversationEndedException) {
			return refusal(AgentConversations.ended(), confirmationId);
		}
		if (e instanceof MessageException messages) {
			return invalid(messages);
		}
		throw e;
	}

	/**
	 * Answers Skyve's messages, such as a validation failure, as {@value AgentRefusal#INVALID}: the first message as
	 * the refusal's message and every message under {@value AgentRefusal#MESSAGES_KEY}, each as plain text, as Skyve's
	 * messages are markup and an agent reads text.
	 *
	 * @param exception the exception; never {@code null}
	 * @return the refusal; never {@code null}
	 */
	static @Nonnull AgentAnswer invalid(@Nonnull MessageException exception) {
		List<Message> messages = exception.getMessages();
		List<String> texts = new ArrayList<>(messages.size());
		for (Message message : messages) {
			texts.add(OWASP.messageText(message.getText()));
		}
		Map<String, Object> detail = new LinkedHashMap<>(2);
		detail.put(AgentRefusal.MESSAGES_KEY, texts);
		String message = texts.isEmpty() ? "The request is not valid" : texts.get(0);
		return new AgentAnswer(null, AgentRefusal.INVALID, message, detail, null);
	}

	/**
	 * Runs a conversation tool on its conversation: rolls back the caller's transaction, which has nothing left to do,
	 * so that the call holds one database connection; opens a conversation, or holds and resumes the principal's; runs
	 * the operation in the conversation's own transaction, as the principal's user; keeps the conversation when the
	 * operation changed it (or ends it for {@value AgentTools#DELETE} and {@value AgentTools#CANCEL}), else rolls back;
	 * then closes the conversation's persistence, releases the conversation, and makes the caller's persistence the
	 * thread's again, whatever failed before.
	 *
	 * <p>A refusal or failure rolls back and leaves the conversation as it was, except a delete held for the person's
	 * confirmation, whose pending confirmation is kept and answered as an {@link AgentConfirmation}.
	 *
	 * @param principal the agent; never {@code null}
	 * @param tool the conversation tool; never {@code null}
	 * @param arguments the tool's arguments; never {@code null}
	 * @param confirmationId the id of the confirmation the person gave, or {@code null} for a call
	 * @return the tool's result; never {@code null}
	 * @throws AgentRefusal for the tool's refusals; {@value AgentRefusal#CONFIRMATION_EXPIRED} for a confirmation that
	 * 			is not the conversation's pending one (and the caller answers one for a conversation that cannot be
	 * 			resumed so too)
	 * @throws IllegalStateException wrapping a checked exception of application code
	 */
	private static @Nonnull Map<String, Object> converse(@Nonnull AgentPrincipal principal,
															@Nonnull String tool,
															@Nonnull Map<String, Object> arguments,
															@Nullable String confirmationId) {
		String principalKey = principal.key();
		boolean opening = AgentTools.OPEN.equals(tool);
		String webId = opening ? null : AgentTools.requiredString(arguments, AgentTools.CONVERSATION_KEY);
		String key = (webId == null) ? UUID.randomUUID().toString() : AgentConversations.key(webId);
		AbstractPersistence caller = AbstractPersistence.get();
		// the caller's work is done once the agent is authenticated: end its transaction, and with it its connection,
		// so that the call holds one connection, the conversation's
		caller.rollback();
		AbstractPersistence conversation = null;
		boolean kept = false;
		AgentConversations.lock(key);
		try {
			AgentWebContext context;
			if (webId == null) {
				context = new AgentWebContext(key, principalKey);
				context.setConversation(AbstractPersistence.newInstance());
			}
			else {
				context = AgentConversations.get(principalKey, webId);
			}
			conversation = Objects.requireNonNull(context.getConversation(), "The conversation's persistence");
			conversation.setForThread();
			conversation.begin();
			User user = principal.user();
			conversation.setUser(user);
			if (confirmationId != null) {
				useConfirmation(context, confirmationId);
			}
			ConversationEngine engine = new ConversationEngine(user, context, conversation);
			Map<String, Object> result;
			try {
				result = run(engine, tool, arguments, confirmationId != null);
			}
			catch (AgentRefusal e) {
				if (AgentRefusal.HUMAN_CONFIRMATION_REQUIRED.equals(e.getCode())) {
					kept = true;
					throw hold(context, conversation, e);
				}
				throw e;
			}
			kept = keep(tool, engine, context, conversation);
			return result;
		}
		finally {
			// nested, so that the conversation is released and the caller's persistence restored even if ending the
			// conversation's transaction fails
			try {
				if (conversation != null) {
					end(conversation, kept);
				}
			}
			finally {
				try {
					AgentConversations.unlock(key);
				}
				finally {
					caller.setForThread();
				}
			}
		}
	}

	/**
	 * Ends a call's transaction on its conversation, and closes the conversation's persistence: rolls back what the
	 * call did unless the conversation was kept or ended (which committed it), clears the audit context, and closes,
	 * even if the rollback fails.
	 *
	 * @param conversation the conversation's persistence; never {@code null}
	 * @param kept {@code true} if the conversation was kept, ended or held for the person's confirmation
	 */
	private static void end(@Nonnull AbstractPersistence conversation, boolean kept) {
		try {
			if (! kept) {
				conversation.rollback();
			}
		}
		finally {
			conversation.setAuditContext(null, null);
			conversation.commit(true);
		}
	}

	/**
	 * Keeps the one write of a delete held for the person's confirmation, its pending confirmation, with nothing else
	 * of the request: rolls the request back and keeps the conversation.
	 *
	 * @param context the conversation; never {@code null}
	 * @param conversation the conversation's persistence; never {@code null}
	 * @param refusal the engine's {@value AgentRefusal#HUMAN_CONFIRMATION_REQUIRED} refusal; never {@code null}
	 * @return the refusal to answer, with the person's confirmation; never {@code null}
	 */
	private static @Nonnull AgentRefusal hold(@Nonnull AgentWebContext context,
												@Nonnull AbstractPersistence conversation,
												@Nonnull AgentRefusal refusal) {
		conversation.rollback();
		AgentConversations.put(context);
		PendingConfirmation pending = Objects.requireNonNull(context.getPendingConfirmation(), "The held delete's confirmation");
		return new AgentRefusal(Objects.requireNonNull(refusal.getMessage()),
								new AgentConfirmation(pending.id(), pending.message(), pending.title()));
	}

	/**
	 * Ends or keeps a conversation after its tool answered: a delete commits and a cancel rolls back, and either
	 * forgets the conversation; any other tool keeps it if it changed.
	 *
	 * @param tool the conversation tool; never {@code null}
	 * @param engine the conversation's engine; never {@code null}
	 * @param context the conversation; never {@code null}
	 * @param conversation the conversation's persistence; never {@code null}
	 * @return {@code true} if the request's work is kept (committed, or the conversation put), {@code false} if it is
	 * 			to be rolled back
	 */
	private static boolean keep(@Nonnull String tool,
								@Nonnull ConversationEngine engine,
								@Nonnull AgentWebContext context,
								@Nonnull AbstractPersistence conversation) {
		boolean cancel = AgentTools.CANCEL.equals(tool);
		if (cancel || AgentTools.DELETE.equals(tool)) {
			if (cancel) {
				conversation.rollback();
			}
			conversation.commit(false);
			AgentConversations.remove(context.getPrincipalKey(), context.getKey());
			return true;
		}
		if (engine.isChanged()) {
			AgentConversations.put(context);
			return true;
		}
		return false;
	}

	/**
	 * Uses up the person's confirmation of a held delete: the conversation's pending confirmation must have the id, be
	 * unexpired, and be for the conversation's bean as it was when the confirmation was asked for. It is then cleared
	 * and the conversation kept, so that it cannot be used again whatever the delete answers, and a new transaction is
	 * begun for the delete.
	 *
	 * @param context the conversation, its persistence begun; never {@code null}
	 * @param id the confirmation's id, as the person's answer carried it back; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#CONFIRMATION_EXPIRED} if the conversation has no such pending
	 * 			confirmation
	 */
	private static void useConfirmation(@Nonnull AgentWebContext context, @Nonnull String id) {
		PendingConfirmation pending = context.getPendingConfirmation();
		Bean bean = context.getCurrentBean();
		OptimisticLock lock = (bean instanceof PersistentBean persistent) ? persistent.getBizLock() : null;
		if ((pending == null) ||
				(! MessageDigest.isEqual(pending.id().getBytes(StandardCharsets.UTF_8), id.getBytes(StandardCharsets.UTF_8))) ||
				(System.currentTimeMillis() >= pending.expires()) ||
				(! pending.bizId().equals(bean.getBizId())) ||
				(! Objects.equals(pending.bizLock(), (lock == null) ? null : lock.toString()))) {
			throw expired();
		}
		context.setPendingConfirmation(null);
		AgentConversations.put(context);
		Objects.requireNonNull(context.getConversation(), "The conversation's persistence").begin();
	}

	/**
	 * Builds the refusal of a confirmation that is unknown, used, expired, or not the principal's or the call's.
	 *
	 * @return the refusal; never {@code null}
	 */
	private static @Nonnull AgentRefusal expired() {
		return new AgentRefusal(AgentRefusal.CONFIRMATION_EXPIRED, "The confirmation has expired or was used: ask again");
	}

	/**
	 * Runs a conversation tool's operation on the engine.
	 *
	 * @param engine the engine on the conversation; never {@code null}
	 * @param tool the conversation tool; never {@code null}
	 * @param arguments the tool's arguments; never {@code null}
	 * @param humanConfirmed whether the person confirmed this call (a delete)
	 * @return the tool's result; never {@code null}
	 * @throws AgentRefusal for the tool's refusals
	 * @throws IllegalStateException wrapping a checked exception of application code
	 */
	private static @Nonnull Map<String, Object> run(@Nonnull ConversationEngine engine,
													@Nonnull String tool,
													@Nonnull Map<String, Object> arguments,
													boolean humanConfirmed) {
		try {
			return switch (tool) {
				case AgentTools.OPEN -> {
					AgentTools.refuseOtherArguments(arguments, AgentTools.MODULE_KEY, AgentTools.DOCUMENT_KEY, Bean.DOCUMENT_ID);
					yield engine.open(AgentTools.requiredString(arguments, AgentTools.MODULE_KEY),
										AgentTools.requiredString(arguments, AgentTools.DOCUMENT_KEY),
										AgentTools.optionalString(arguments, Bean.DOCUMENT_ID));
				}
				case AgentTools.SET -> engine.set(values(arguments));
				case AgentTools.GET -> {
					AgentTools.refuseOtherArguments(arguments, AgentTools.CONVERSATION_KEY, AgentTools.BINDING_KEY);
					yield engine.get(AgentTools.requiredString(arguments, AgentTools.BINDING_KEY));
				}
				case AgentTools.ACTION -> {
					AgentTools.refuseOtherArguments(arguments, AgentTools.CONVERSATION_KEY, AgentTools.NAME_KEY, AgentTools.CONFIRMED_KEY);
					yield engine.action(AgentTools.requiredString(arguments, AgentTools.NAME_KEY),
										AgentTools.optionalBoolean(arguments, AgentTools.CONFIRMED_KEY));
				}
				case AgentTools.FIND -> find(engine, arguments);
				case AgentTools.SAVE -> {
					AgentTools.refuseOtherArguments(arguments, AgentTools.CONVERSATION_KEY, AgentTools.CONFIRMED_KEY);
					yield engine.save(AgentTools.optionalBoolean(arguments, AgentTools.CONFIRMED_KEY));
				}
				case AgentTools.CANCEL -> {
					AgentTools.refuseOtherArguments(arguments, AgentTools.CONVERSATION_KEY);
					yield Map.of(AgentTools.CANCELLED_KEY, Boolean.TRUE);
				}
				case AgentTools.DELETE -> {
					AgentTools.refuseOtherArguments(arguments, AgentTools.CONVERSATION_KEY, AgentTools.CONFIRMED_KEY);
					engine.delete(AgentTools.optionalBoolean(arguments, AgentTools.CONFIRMED_KEY), humanConfirmed);
					yield Map.of(AgentTools.DELETED_KEY, Boolean.TRUE);
				}
				default -> {
					AgentTools.refuseOtherArguments(arguments, AgentTools.CONVERSATION_KEY);
					yield engine.observe();
				}
			};
		}
		catch (RuntimeException e) {
			// refusals, Skyve's exceptions and programming errors as they are
			throw e;
		}
		catch (Exception e) {
			// application code's checked exception
			throw new IllegalStateException("The tool " + tool + " failed", e);
		}
	}

	/**
	 * Reads the bindings and values of a {@value AgentTools#SET}: one {@code binding} with its {@code value}, or an
	 * ordered list of them under {@code values}, at most {@value AgentTools#MAX_SET_VALUES}.
	 *
	 * @param arguments the tool's arguments; never {@code null}
	 * @return the bindings each with its value, in order; never {@code null} or empty
	 * @throws AgentRefusal {@value AgentRefusal#BAD_REQUEST} for arguments that are neither a binding and a value nor
	 * 			a list of them
	 */
	static @Nonnull List<Map.Entry<String, Object>> values(@Nonnull Map<String, Object> arguments) {
		Object values = arguments.get(AgentTools.VALUES_KEY);
		if (values == null) {
			AgentTools.refuseOtherArguments(arguments, AgentTools.CONVERSATION_KEY, AgentTools.BINDING_KEY, AgentTools.VALUE_KEY);
			return List.of(value(arguments));
		}
		AgentTools.refuseOtherArguments(arguments, AgentTools.CONVERSATION_KEY, AgentTools.VALUES_KEY);
		if ((! (values instanceof List<?> list)) || list.isEmpty() || (list.size() > AgentTools.MAX_SET_VALUES)) {
			throw new AgentRefusal(AgentRefusal.BAD_REQUEST,
									"The argument values must be a list of 1 to " + AgentTools.MAX_SET_VALUES + " bindings and values");
		}
		List<Map.Entry<String, Object>> result = new ArrayList<>(list.size());
		for (Object item : list) {
			if (! (item instanceof Map<?, ?> map)) {
				throw new AgentRefusal(AgentRefusal.BAD_REQUEST, "Each of values must be an object with a binding and a value");
			}
			Map<String, Object> pair = new LinkedHashMap<>(4);
			for (Map.Entry<?, ?> entry : map.entrySet()) {
				pair.put(String.valueOf(entry.getKey()), entry.getValue());
			}
			AgentTools.refuseOtherArguments(pair, AgentTools.BINDING_KEY, AgentTools.VALUE_KEY);
			result.add(value(pair));
		}
		return result;
	}

	/**
	 * Reads one binding and its value, which must be given, {@code null} to clear.
	 *
	 * @param arguments the arguments or one item of {@code values}; never {@code null}
	 * @return the binding with its value; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#BAD_REQUEST} if the binding or the value is not given
	 */
	private static @Nonnull Map.Entry<String, Object> value(@Nonnull Map<String, Object> arguments) {
		String binding = AgentTools.requiredString(arguments, AgentTools.BINDING_KEY);
		if (! arguments.containsKey(AgentTools.VALUE_KEY)) {
			throw new AgentRefusal(AgentRefusal.BAD_REQUEST, "The argument value is required, null to clear");
		}
		return new SimpleImmutableEntry<>(binding, arguments.get(AgentTools.VALUE_KEY));
	}

	/**
	 * Runs a {@value AgentTools#FIND}.
	 *
	 * @param engine the engine on the conversation; never {@code null}
	 * @param arguments the tool's arguments; never {@code null}
	 * @return the page; never {@code null}
	 * @throws Exception if the lookup's list fails
	 */
	private static @Nonnull Map<String, Object> find(@Nonnull ConversationEngine engine, @Nonnull Map<String, Object> arguments)
	throws Exception {
		AgentTools.refuseOtherArguments(arguments, AgentTools.CONVERSATION_KEY, AgentTools.BINDING_KEY, AgentTools.TEXT_KEY,
											AgentTools.START_KEY, AgentTools.LIMIT_KEY);
		String text = AgentTools.optionalString(arguments, AgentTools.TEXT_KEY);
		if ((text != null) && ((text.length() < AgentTools.MIN_SEARCH_TEXT) || (text.length() > AgentTools.MAX_SEARCH_TEXT))) {
			throw new AgentRefusal(AgentRefusal.BAD_REQUEST,
									"The argument text must be " + AgentTools.MIN_SEARCH_TEXT + " to " + AgentTools.MAX_SEARCH_TEXT + " characters");
		}
		return engine.find(AgentTools.requiredString(arguments, AgentTools.BINDING_KEY),
							text,
							AgentTools.integer(arguments, AgentTools.START_KEY, 0, 0, Integer.MAX_VALUE),
							AgentTools.integer(arguments, AgentTools.LIMIT_KEY, AgentTools.DEFAULT_FIND_LIMIT, 1, AgentTools.MAX_FIND_LIMIT));
	}

	/**
	 * Runs a tool.
	 *
	 * @param principal the agent; never {@code null}
	 * @param tool the tool, which exists and whose scope the principal has; never {@code null}
	 * @param arguments the tool's arguments; never {@code null}
	 * @return the tool's result; never {@code null}
	 * @throws AgentRefusal for the tool's refusals
	 * @throws IllegalStateException wrapping a checked exception from reading a list
	 */
	private static @Nonnull Map<String, Object> run(@Nonnull AgentPrincipal principal,
														@Nonnull String tool,
														@Nonnull Map<String, Object> arguments) {
		AgentDiscovery discovery = new AgentDiscovery(principal.user());
		try {
			return switch (tool) {
				case AgentTools.DESCRIBE_SYSTEM -> discovery.describeSystem(arguments);
				case AgentTools.DESCRIBE_DOCUMENT -> discovery.describeDocument(arguments);
				case AgentTools.SEARCH_METADATA -> discovery.searchMetadata(arguments);
				default -> new AgentQuery(discovery).query(arguments);
			};
		}
		catch (RuntimeException e) {
			// refusals, security and programming errors as they are
			throw e;
		}
		catch (Exception e) {
			// a list model's checked exception
			throw new IllegalStateException("The tool " + tool + " failed", e);
		}
	}

	/**
	 * Counts a request against a principal key's rate limit.
	 *
	 * <p>Side effects: starts a new window for the key when it has none or its window has ended, and counts the
	 * request if it is within the limit; at most once a window, forgets the windows that started more than two windows
	 * ago.
	 *
	 * <p>Complexity: O(1) time, and O(k) once a window, where k is the number of keys used in the last two windows.
	 *
	 * @param key the principal's key; never {@code null}
	 * @param now the time of the request, in milliseconds since the epoch
	 * @return 0 if the request is within the limit, else the seconds (at least 1) until the key's window ends
	 */
	int refuseOverLimit(@Nonnull String key, long now) {
		synchronized (windows) {
			if (now - lastForgotten >= WINDOW_MILLIS) {
				Iterator<Window> i = windows.values().iterator();
				while (i.hasNext()) {
					if (now - i.next().start >= KEEP_MILLIS) {
						i.remove();
					}
				}
				lastForgotten = now;
			}
			Window window = windows.get(key);
			if ((window == null) || (now - window.start >= WINDOW_MILLIS)) {
				window = new Window();
				window.start = now;
				windows.put(key, window);
			}
			if (window.requests >= REQUESTS_PER_MINUTE) {
				long remaining = window.start + WINDOW_MILLIS - now;
				return (int) Math.max(1L, (remaining + 999L) / 1000L);
			}
			window.requests++;
			return 0;
		}
	}

	/**
	 * Logs a call in one line: at INFO for a result, at WARN for a refusal or an exception.
	 *
	 * @param principal the agent; never {@code null}
	 * @param tool the tool's name as called; never {@code null}
	 * @param arguments the call's arguments, of which only the module, document and query names are logged; never
	 * 			{@code null}
	 * @param answer the answer, or {@code null} if the call threw
	 * @param millis the milliseconds the call took
	 */
	private static void log(@Nonnull AgentPrincipal principal,
								@Nonnull String tool,
								@Nonnull Map<String, Object> arguments,
								@Nullable AgentAnswer answer,
								long millis) {
		Map<String, Object> result = (answer == null) ? null : answer.result();
		String list = name(arguments, AgentTools.MODULE_KEY) + '.' + name(arguments, AgentTools.QUERY_KEY) + '/' + name(arguments, AgentTools.DOCUMENT_KEY) +
						" in " + conversationKey(arguments, result);
		String key = OWASP.sanitiseLog(principal.key());
		String user = OWASP.sanitiseLog(principal.user().getName());
		String toolName = loggable(tool);
		if (answer == null) {
			LOGGER.warn("Agent call {} by {} as {} on {} failed in {} ms", toolName, key, user, list, Long.valueOf(millis));
			return;
		}
		String code = answer.code();
		if (code != null) {
			LOGGER.warn("Agent call {} by {} as {} on {} refused {} in {} ms", toolName, key, user, list, code, Long.valueOf(millis));
			return;
		}
		Object rows = (result == null) ? null : result.get(AgentTools.ROWS_KEY);
		int count = (rows instanceof List<?> rowList) ? rowList.size() : 0;
		LOGGER.info("Agent call {} by {} as {} on {} answered {} rows in {} ms", toolName, key, user, list, Integer.valueOf(count), Long.valueOf(millis));
	}

	/**
	 * Returns the key of the conversation a call worked on, as it can be logged: the conversation it named, else the
	 * one its result names (an {@value AgentTools#OPEN}), never the bizId that follows the key in a web id.
	 *
	 * @param arguments the call's arguments; never {@code null}
	 * @param result the call's result, or {@code null} for none
	 * @return the key, or {@code -} for none; never {@code null}
	 */
	static @Nonnull String conversationKey(@Nonnull Map<String, Object> arguments, @Nullable Map<String, Object> result) {
		Object webId = arguments.get(AgentTools.CONVERSATION_KEY);
		if ((! (webId instanceof String)) && (result != null)) {
			webId = result.get(AgentTools.CONVERSATION_KEY);
		}
		if (webId instanceof String string) {
			return loggable((string.length() > AgentConversations.KEY_LENGTH) ? string.substring(0, AgentConversations.KEY_LENGTH) : string);
		}
		return "-";
	}

	/**
	 * Returns a name argument as it can be logged.
	 *
	 * @param arguments the call's arguments; never {@code null}
	 * @param name the argument's name; never {@code null}
	 * @return the argument as {@link #loggable(String)} makes it, or {@code -} if it is not a string; never
	 * 			{@code null}
	 */
	static @Nonnull String name(@Nonnull Map<String, Object> arguments, @Nonnull String name) {
		Object value = arguments.get(name);
		return (value instanceof String string) ? loggable(string) : "-";
	}

	/**
	 * Returns a name an agent sent as it can be logged: at most {@value #MAX_LOGGED_NAME} characters, then
	 * {@code ...}, with control characters replaced, so that a call cannot flood or forge the log.
	 *
	 * @param name the name; never {@code null}
	 * @return the loggable name; never {@code null}
	 */
	private static @Nonnull String loggable(@Nonnull String name) {
		String bounded = (name.length() > MAX_LOGGED_NAME) ? name.substring(0, MAX_LOGGED_NAME) + "..." : name;
		String result = OWASP.sanitiseLog(bounded);
		return (result == null) ? "-" : result;
	}
}
