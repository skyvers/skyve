package org.skyve.impl.web.service.agent;

import java.util.HashMap;
import java.util.Iterator;
import java.util.List;
import java.util.Map;
import java.util.Set;

import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentPrincipal;
import org.skyve.agent.AgentRateLimitException;
import org.skyve.agent.AgentScope;
import org.skyve.agent.AgentService;
import org.skyve.agent.AgentTool;
import org.skyve.domain.messages.SecurityException;
import org.skyve.impl.agent.AgentTokens;
import org.skyve.impl.agent.AgentTokens.TokenRow;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.util.OWASP;
import org.skyve.util.logging.SkyveLoggerFactory;
import org.slf4j.Logger;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Skyve's agent service: the tool registry ({@link AgentTools}), the policy gate, and the read tools
 * ({@link AgentDiscovery} and {@link AgentQuery}). {@code SkyveContextListener} installs it at startup.
 *
 * <p>The gate, for every call: the thread's persistence user must be the principal's user (fail loudly); the tool must
 * exist and the principal must have its scope ({@value AgentRefusal#NOT_FOUND} otherwise); a {@link SecurityException}
 * from Skyve answers {@value AgentRefusal#SECURITY}. Each call is logged in one line at INFO (a refusal at WARN): the
 * principal's key, the user, the tool, the module and the document or query it named, the rows read and the
 * milliseconds taken; never a value sent or read.
 *
 * <p>The rate limit is {@value #REQUESTS_PER_MINUTE} requests a minute for each principal key, counted when a request
 * is authenticated, whatever it then does (a tool call, a tool list, a ping), so that a call counts once. It is a fixed
 * window that starts with the key's first request, in memory on each node: in a cluster the effective limit is the
 * number of nodes times this.
 *
 * <p>Thread-safe: the rate limit's windows are guarded by {@link #windows}; there is no other state.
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
	/** The most characters of a name an agent sent (a tool, module, document or query) that a log line holds. */
	static final int MAX_LOGGED_NAME = 100;

	/** The log of tokens refused and of tool calls; never a token, or a value sent or read. */
	private static final Logger LOGGER = SkyveLoggerFactory.getLogger(DefaultAgentService.class);

	/**
	 * A principal key's current window: when it started and the requests made in it.
	 * Guarded by {@link DefaultAgentService#windows}.
	 */
	static final class Window {
		/** When the window started, in milliseconds since the epoch. */
		private long start;
		/** The requests made in the window. */
		private int requests;
	}

	/**
	 * Each principal key's window, for the keys used in the last two windows' time; guarded by itself. Package-private
	 * so that a test can see which keys are kept.
	 */
	final Map<String, Window> windows = new HashMap<>();
	/** When windows were last forgotten, in milliseconds since the epoch; guarded by {@link #windows}. */
	private long lastForgotten = 0L;

	/**
	 * {@inheritDoc}
	 *
	 * @implNote The token is hashed and looked up with {@link AgentTokens#find(String)} in the thread's transaction,
	 * 			which is then committed; a scope this node does not know (a later version's) is dropped, and a token
	 * 			left with none is refused with a WARN; the request is counted against the rate limit; its user is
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
		int retryAfterSeconds = refuseOverLimit(key, System.currentTimeMillis());
		if (retryAfterSeconds > 0) {
			LOGGER.warn("Agent token {} refused: over its rate limit", bizId);
			throw new AgentRateLimitException("More than " + REQUESTS_PER_MINUTE + " requests a minute; try again in " +
												retryAfterSeconds + " seconds",
												retryAfterSeconds);
		}
		String userName = row.userName();
		ProvidedRepository repository = ProvidedRepositoryFactory.getNullSafe();
		UserImpl user = null;
		try {
			user = repository.retrieveUser(row.customerName() + '/' + userName);
		}
		catch (SecurityException e) {
			// an inactive user, or one with no roles, is refused as one that does not exist
			LOGGER.debug("Agent token {}: {}", bizId, OWASP.sanitiseLog(e.getMessage()));
		}
		if ((user == null) || (! user.getId().equals(row.userId()))) {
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
		return new AgentPrincipal(user, key, actedBy, Set.of(scope));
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
	 * @implNote A refusal by a tool is an {@link AgentRefusal}; any other exception propagates to the transport. The
	 * 			call is not counted against the rate limit: its request was, when it was authenticated.
	 */
	@Override
	public @Nonnull AgentAnswer call(@Nonnull AgentPrincipal principal,
										@Nonnull String tool,
										@Nonnull Map<String, Object> arguments) {
		if (AbstractPersistence.get().getUser() != principal.user()) {
			throw new IllegalStateException("The thread's persistence user is not the agent's user");
		}
		long started = System.currentTimeMillis();
		AgentAnswer result = null;
		try {
			AgentTool agentTool = AgentTools.tool(tool);
			if ((agentTool == null) || (! principal.scopes().contains(agentTool.scope()))) {
				throw new AgentRefusal(AgentRefusal.NOT_FOUND, "There is no tool " + tool);
			}
			result = new AgentAnswer(run(principal, tool, arguments), null, null, 0);
		}
		catch (AgentRefusal e) {
			result = new AgentAnswer(null, e.getCode(), e.getMessage(), 0);
		}
		catch (SecurityException e) {
			result = new AgentAnswer(null, AgentRefusal.SECURITY, e.getMessage(), 0);
		}
		finally {
			log(principal, tool, arguments, result, System.currentTimeMillis() - started);
		}
		return result;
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
		String list = name(arguments, AgentTools.MODULE_KEY) + '.' + name(arguments, AgentTools.QUERY_KEY) + '/' + name(arguments, AgentTools.DOCUMENT_KEY);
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
		Map<String, Object> result = answer.result();
		Object rows = (result == null) ? null : result.get(AgentTools.ROWS_KEY);
		int count = (rows instanceof List<?> rowList) ? rowList.size() : 0;
		LOGGER.info("Agent call {} by {} as {} on {} answered {} rows in {} ms", toolName, key, user, list, Integer.valueOf(count), Long.valueOf(millis));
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
