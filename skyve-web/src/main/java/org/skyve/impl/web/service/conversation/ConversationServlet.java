package org.skyve.impl.web.service.conversation;

import java.io.IOException;
import java.io.InputStream;
import java.io.PrintWriter;
import java.nio.charset.StandardCharsets;
import java.security.Principal;
import java.util.ArrayList;
import java.util.Collections;
import java.util.Iterator;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.UUID;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.locks.ReentrantLock;

import org.skyve.content.MimeType;
import org.skyve.domain.messages.ConversationEndedException;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.MessageException;
import org.skyve.domain.messages.SecurityException;
import org.skyve.domain.messages.SessionEndedException;
import org.skyve.impl.cache.StateUtil;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.AbstractWebContext;
import org.skyve.impl.web.UserAgent;
import org.skyve.impl.web.WebErrorUtil;
import org.skyve.impl.web.WebUtil;
import org.skyve.impl.web.service.smartclient.SmartClientWebContext;
import org.skyve.metadata.user.User;
import org.skyve.util.JSON;
import org.skyve.util.OWASP;
import org.skyve.util.logging.SkyveLoggerFactory;
import org.slf4j.Logger;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.servlet.http.HttpServlet;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpServletResponse;
import jakarta.servlet.http.HttpSession;

/**
 * Drives a conversation with typed operations and no browser, through the views the user would be shown: the
 * endpoint of {@link ConversationEngine}.
 *
 * <p>The endpoint is off unless the configuration turns it on ({@code conversation.engine},
 * {@link UtilImpl#CONVERSATION_ENGINE}) and the user has the {@code admin.ConversationEngine} role, which grants no
 * document privileges: the user's own permissions govern every operation. Otherwise every {@code POST} is answered with
 * status 403; with the setting off, before the user is even looked up.
 *
 * <p>A request is a {@code POST} of a JSON object with the session's CSRF token under {@code _csrf} and an
 * {@code op}: {@code open} with {@code module}, {@code document} and an optional {@code bizId}; or, on the
 * conversation {@code c} that an earlier answer gave, {@code observe}, {@code set} with {@code binding} and
 * {@code value}, {@code get} with {@code binding}, {@code action} with the action's class {@code name}, {@code save}
 * and {@code delete}. Every success answers with the observation (see {@link ConversationEngine}), whose {@code c}
 * names the conversation for the next request; {@code get} adds the {@code value}, and {@code delete} answers
 * {@code {"deleted":true}}. A refusal answers {@code {"error":{"code":code,"message":message}}} with status 403, 409 or
 * 422, and an exception with status 500; either way, and for an error the container answers, the request is rolled back
 * and the conversation stays as it was.
 *
 * <p>The conversation is kept and resumed exactly as the SmartClient edit servlet keeps it (in the conversations
 * cache, bound to the HTTP session), and only conversations this endpoint opened in the session can be resumed: any
 * other answers {@code conversationEnded}, as does one this endpoint deleted, or the oldest once a session has opened
 * more than {@value #MAXIMUM_OPENED} (the session remembers the keys of its open conversations, and so would otherwise
 * grow with every {@code open}). A conversation that leaves the cache answers {@code conversationEnded} too, but its
 * key stays remembered until it is deleted or forgotten, or the session ends. Every response carries the session's
 * CSRF token in its {@code X-CSRF-TOKEN} header, once the gate has passed. {@code GET} is not supported
 * ({@link HttpServlet}'s 405).
 *
 * <p>Threading: thread-safe. A request on a conversation that another request is working on is refused
 * ({@code busy}, status 409) rather than queued, as two requests on one conversation would otherwise each work on a
 * copy and the later would overwrite the earlier. The set of busy conversations is a concurrent set held in this
 * server's memory, so it serialises the requests of one server only.
 */
public class ConversationServlet extends HttpServlet {
	private static final long serialVersionUID = -4186206536418410431L;

	private static final Logger LOGGER = SkyveLoggerFactory.getLogger(ConversationServlet.class);

	/** The module of the role that may use the endpoint. */
	public static final String ROLE_MODULE_NAME = "admin";
	/** The role that may use the endpoint, in {@link #ROLE_MODULE_NAME}. */
	public static final String ROLE_NAME = "ConversationEngine";
	/** The most a request's body may hold. */
	static final int MAXIMUM_BODY_BYTES = 64 * 1024;
	/** The reason code of a malformed request. */
	static final String BAD_REQUEST = "badRequest";
	/** The key of a refusal's object in an answer, and the reason code of an unexpected failure. */
	private static final String ERROR = "error";
	/** The name of the conversation's web id, in a request and in an observation. */
	static final String CONVERSATION_NAME = "c";
	/** The length of a conversation's key, which starts its {@code c}. */
	private static final int CONVERSATION_KEY_LENGTH = 36;
	/**
	 * The session attribute that holds the keys of the conversations this endpoint opened in the session and has not
	 * seen deleted, oldest first: an unmodifiable set, replaced on every change.
	 */
	static final String OPENED_ATTRIBUTE_NAME = ConversationServlet.class.getName() + ".opened";
	/** The most conversations a session keeps open through the endpoint; opening another forgets the oldest. */
	static final int MAXIMUM_OPENED = 100;
	/** Serialises the changes to the sessions' opened conversations, in this server. */
	private static final ReentrantLock OPENED_LOCK = new ReentrantLock();

	/** The keys of the conversations a request is working on, in this server. */
	private static final Set<String> BUSY = ConcurrentHashMap.newKeySet();

	/**
	 * Runs one operation on a conversation, or opens one (see {@link #post}). A request that cannot be read, or an
	 * answer that cannot be written, as when the client has gone, is logged without the request's body.
	 */
	@Override
	protected void doPost(HttpServletRequest request, HttpServletResponse response) {
		try {
			post(request, response);
		}
		catch (IOException e) {
			LOGGER.warn("Could not read a conversation request or write its answer", e);
		}
	}

	/**
	 * Runs one operation on a conversation, or opens one: the gate, the CSRF check, the request's checks and the
	 * per-conversation lock, then the operation.
	 *
	 * @param request the request; must not be {@code null}
	 * @param response the response; must not be {@code null}
	 * @throws IOException if the request cannot be read or the answer written
	 */
	private static void post(@Nonnull HttpServletRequest request, @Nonnull HttpServletResponse response) throws IOException {
		noCache(response);
		// the setting first, so that with the endpoint off nothing else runs
		User user = UtilImpl.CONVERSATION_ENGINE ? user(request) : null;
		if ((user == null) || (! user.isInRole(ROLE_MODULE_NAME, ROLE_NAME))) {
			write(response, HttpServletResponse.SC_FORBIDDEN, error("forbidden", "The conversation engine is not available"));
			return;
		}
		StateUtil.setCsrfTokenHeader(request, response);

		Map<?, ?> body = body(request);
		if (body == null) {
			write(response, HttpServletResponse.SC_UNPROCESSABLE_CONTENT, error(BAD_REQUEST, "The request is not a JSON object"));
			return;
		}
		HttpSession session = request.getSession(false);
		if ((session == null) || (! StateUtil.checkSessionToken(session, string(body, AbstractWebContext.CSRF_TOKEN_NAME)))) {
			LOGGER.warn("Conversation request refused: no valid CSRF token");
			write(response, HttpServletResponse.SC_FORBIDDEN, error("csrf", "The request has no valid CSRF token"));
			return;
		}
		Op op = Op.of(string(body, "op"));
		if (op == null) {
			write(response, HttpServletResponse.SC_UNPROCESSABLE_CONTENT, error(BAD_REQUEST, "op must be one of " + Op.names()));
			return;
		}

		if (op == Op.OPEN) {
			Reply reply = process(request, session, user, body, op, null);
			write(response, reply.status(), reply.body());
			return;
		}
		String webId = string(body, CONVERSATION_NAME);
		if ((webId == null) || (webId.length() < CONVERSATION_KEY_LENGTH)) {
			write(response, HttpServletResponse.SC_UNPROCESSABLE_CONTENT, error(BAD_REQUEST, op.wireName() + " needs the conversation c"));
			return;
		}
		String key = webId.substring(0, CONVERSATION_KEY_LENGTH);
		if (! BUSY.add(key)) {
			write(response, HttpServletResponse.SC_CONFLICT, error("busy", "Another request is working on this conversation"));
			return;
		}
		try {
			// written while the conversation is held, so that the client has the answer before another request can run
			Reply reply = process(request, session, user, body, op, webId);
			write(response, reply.status(), reply.body());
		}
		finally {
			BUSY.remove(key);
		}
	}

	/**
	 * Gets or starts the conversation, runs the operation in its transaction and answers, as the SmartClient edit
	 * servlet does: the answer is built before the conversation is committed and cached, and anything short of that
	 * (a refusal, an exception or an error) is rolled back and the conversation is not cached again. A failure after the
	 * commit, in caching the conversation, answers status 500 for work that was committed, as the edit servlet does.
	 * An {@code open} that answers is remembered in the session, and a {@code delete} that answers is forgotten.
	 *
	 * @param request the request; must not be {@code null}
	 * @param session the request's session, whose CSRF token the request carried; must not be {@code null}
	 * @param user the signed-in user the gate let through; must not be {@code null}
	 * @param body the request's JSON object; must not be {@code null}
	 * @param op the operation; must not be {@code null}
	 * @param webId the conversation's web id, or {@code null} to start one
	 * @return the status and body to answer with; never {@code null}
	 */
	private static @Nonnull Reply process(@Nonnull HttpServletRequest request,
											@Nonnull HttpSession session,
											@Nonnull User user,
											@Nonnull Map<?, ?> body,
											@Nonnull Op op,
											@Nullable String webId) {
		AbstractPersistence persistence = null;
		boolean answered = false;
		try {
			AbstractWebContext webContext = conversation(request, session, webId);
			persistence = Objects.requireNonNull(webContext.getConversation(), "The conversation's persistence");
			String uxui = UserAgent.getSelection(request).getUxUi().getName();
			persistence.begin();
			persistence.setUser(user);

			ConversationEngine engine = new ConversationEngine(user, uxui, webContext, persistence);
			String answer = JSON.marshall(run(engine, body, op));
			engine.keep();
			String key = webContext.getKey();
			if (webId == null) {
				remember(session, key);
			}
			else if (op == Op.DELETE) {
				forget(session, key);
			}
			answered = true;
			return new Reply(HttpServletResponse.SC_OK, answer);
		}
		catch (ConversationRefusal e) {
			return new Reply(e.getStatus(), error(e.getCode(), e.getMessage()));
		}
		catch (Exception e) {
			return failure(op, e);
		}
		finally {
			if (persistence != null) {
				// also rolls back an error, which the container answers
				if (! answered) {
					persistence.rollback();
				}
				persistence.commit(true);
			}
		}
	}

	/**
	 * Starts a conversation, or resumes one this endpoint opened in the session, as the SmartClient edit servlet does.
	 *
	 * @param request the request; must not be {@code null}
	 * @param session the request's session; must not be {@code null}
	 * @param webId the conversation's web id, or {@code null} to start one
	 * @return the conversation, with its persistence set for the thread; never {@code null}
	 * @throws ConversationEndedException if the conversation was not opened by this endpoint in the session, has left
	 * 			the cache, or has no bean with the web id's bizId
	 */
	private static @Nonnull AbstractWebContext conversation(@Nonnull HttpServletRequest request,
																@Nonnull HttpSession session,
																@Nullable String webId) {
		if (webId == null) {
			AbstractWebContext result = new SmartClientWebContext(UUID.randomUUID().toString(), request);
			AbstractPersistence persistence = AbstractPersistence.get();
			persistence.evictAllCached();
			result.setConversation(persistence);
			return result;
		}
		String key = webId.substring(0, CONVERSATION_KEY_LENGTH);
		// a conversation the user has open in a browser, or any other, is not the endpoint's to drive
		AbstractWebContext result = opened(session).contains(key) ? StateUtil.getCachedConversation(webId, request) : null;
		if ((result == null) || (result.getNullableCurrentBean() == null)) {
			throw new ConversationEndedException(request.getLocale());
		}
		Objects.requireNonNull(result.getConversation(), "The cached conversation's persistence").setForThread();
		return result;
	}

	/**
	 * Returns the keys of the conversations this endpoint opened in a session and has not forgotten, oldest first.
	 *
	 * <p>Complexity: O({@value #MAXIMUM_OPENED}) time and space, as the set is copied.
	 *
	 * @param session the session; must not be {@code null}
	 * @return a new mutable set of the keys; never {@code null}
	 */
	private static @Nonnull Set<String> opened(@Nonnull HttpSession session) {
		Set<String> result = new LinkedHashSet<>();
		if (session.getAttribute(OPENED_ATTRIBUTE_NAME) instanceof Set<?> keys) {
			for (Object key : keys) {
				result.add((String) key);
			}
		}
		return result;
	}

	/**
	 * Remembers that this endpoint opened a conversation in a session, forgetting the oldest beyond
	 * {@link #MAXIMUM_OPENED}.
	 *
	 * <p>Complexity: O({@value #MAXIMUM_OPENED}) time and space, as the set is copied.
	 *
	 * @param session the session; must not be {@code null}
	 * @param key the conversation's key; must not be {@code null}
	 */
	private static void remember(@Nonnull HttpSession session, @Nonnull String key) {
		OPENED_LOCK.lock();
		try {
			Set<String> keys = opened(session);
			keys.add(key);
			Iterator<String> oldest = keys.iterator();
			while (keys.size() > MAXIMUM_OPENED) {
				oldest.next();
				oldest.remove();
			}
			session.setAttribute(OPENED_ATTRIBUTE_NAME, Collections.unmodifiableSet(keys));
		}
		finally {
			OPENED_LOCK.unlock();
		}
	}

	/**
	 * Forgets a conversation this endpoint opened in a session, so that it can no longer be resumed.
	 *
	 * <p>Complexity: O({@value #MAXIMUM_OPENED}) time and space, as the set is copied.
	 *
	 * @param session the session; must not be {@code null}
	 * @param key the conversation's key; must not be {@code null}
	 */
	private static void forget(@Nonnull HttpSession session, @Nonnull String key) {
		OPENED_LOCK.lock();
		try {
			Set<String> keys = opened(session);
			keys.remove(key);
			session.setAttribute(OPENED_ATTRIBUTE_NAME, Collections.unmodifiableSet(keys));
		}
		finally {
			OPENED_LOCK.unlock();
		}
	}

	/**
	 * Runs the request's operation.
	 *
	 * @param engine the engine for the conversation; must not be {@code null}
	 * @param body the request's JSON object; must not be {@code null}
	 * @param op the operation; must not be {@code null}
	 * @return the answer; never {@code null}
	 * @throws Exception if the operation fails
	 */
	private static @Nonnull Map<String, Object> run(@Nonnull ConversationEngine engine, @Nonnull Map<?, ?> body, @Nonnull Op op)
	throws Exception {
		return switch (op) {
			case OPEN -> engine.open(required(body, "module"), required(body, "document"), optional(body, "bizId"));
			case SET -> {
				if (! body.containsKey("value")) {
					throw ConversationRefusal.unprocessable(BAD_REQUEST, "set needs a value, null to clear");
				}
				yield engine.set(required(body, "binding"), body.get("value"));
			}
			case GET -> engine.get(required(body, "binding"));
			case ACTION -> engine.action(required(body, "name"));
			case SAVE -> engine.save();
			case DELETE -> {
				engine.delete();
				Map<String, Object> deleted = new LinkedHashMap<>();
				deleted.put("deleted", Boolean.TRUE);
				yield deleted;
			}
			case OBSERVE -> engine.observe();
		};
	}

	/**
	 * Answers a failure: a security refusal with status 403, an ended conversation or session with 409, messages
	 * (such as validation) with 422 and the messages, and anything else with 500, logged, with a reference. Skyve's
	 * messages are markup, so each goes out as its plain text. A refusal's message is the engine's own plain text
	 * and is answered as it is.
	 *
	 * @param op the operation, for the log; must not be {@code null}
	 * @param e the failure; must not be {@code null}
	 * @return the status and body to answer with; never {@code null}
	 */
	private static @Nonnull Reply failure(@Nonnull Op op, @Nonnull Exception e) {
		String message = text(e.getMessage());
		if (e instanceof SecurityException) {
			return new Reply(HttpServletResponse.SC_FORBIDDEN, error("security", message));
		}
		if ((e instanceof ConversationEndedException) || (e instanceof SessionEndedException)) {
			return new Reply(HttpServletResponse.SC_CONFLICT, error("conversationEnded", message));
		}
		if (e instanceof MessageException messageException) {
			List<Message> messages = messageException.getMessages();
			List<String> texts = new ArrayList<>(messages.size());
			for (Message each : messages) {
				texts.add(text(each.getText()));
			}
			Map<String, Object> error = new LinkedHashMap<>();
			error.put("code", "invalid");
			error.put("message", message);
			error.put("messages", texts);
			return new Reply(HttpServletResponse.SC_UNPROCESSABLE_CONTENT, JSON.marshall(Map.of(ERROR, error)));
		}
		String reference = WebErrorUtil.logFailureAndGetReference(LOGGER, "Conversation request failed for op " + op.wireName(), e);
		return new Reply(HttpServletResponse.SC_INTERNAL_SERVER_ERROR, error(ERROR, "The request failed. Reference: " + reference));
	}

	/**
	 * Returns a Skyve message as plain text: messages are markup (see {@link OWASP#messageText(String)}), and an agent
	 * reads text.
	 *
	 * @param markup the message, or {@code null}
	 * @return the text, or {@code null} for no message
	 */
	private static @Nullable String text(@Nullable String markup) {
		return (markup == null) ? null : OWASP.messageText(markup);
	}

	/**
	 * Returns the signed-in user for the gate, as Skyve's other servlets find it, in a transaction of its own.
	 *
	 * @param request the request; must not be {@code null}
	 * @return the user, or {@code null} if nobody is signed in or the session has ended
	 */
	private static @Nullable User user(@Nonnull HttpServletRequest request) {
		Principal principal = request.getUserPrincipal();
		AbstractPersistence persistence = AbstractPersistence.get();
		try {
			persistence.begin();
			return WebUtil.processUserPrincipalForRequest(request, (principal == null) ? null : principal.getName());
		}
		catch (Exception e) {
			LOGGER.warn("The conversation engine could not read the signed in user", e);
			persistence.rollback();
			return null;
		}
		finally {
			persistence.commit(true);
		}
	}

	/**
	 * Reads the request's body as a JSON object, without making Java objects or documents from it.
	 *
	 * @param request the request; must not be {@code null}
	 * @return the object, or {@code null} if the body is too long or not a JSON object
	 * @throws IOException if the body cannot be read
	 */
	private static @Nullable Map<?, ?> body(@Nonnull HttpServletRequest request) throws IOException {
		byte[] bytes;
		try (InputStream in = request.getInputStream()) {
			bytes = in.readNBytes(MAXIMUM_BODY_BYTES + 1);
		}
		if (bytes.length > MAXIMUM_BODY_BYTES) {
			return null;
		}
		try {
			return JSON.unmarshall(new String(bytes, StandardCharsets.UTF_8), Map.class);
		}
		catch (@SuppressWarnings("unused") Exception e) {
			// the body is the caller's text, so only its length is logged
			LOGGER.warn("Conversation request of {} bytes is not a JSON object", Integer.valueOf(bytes.length));
			return null;
		}
	}

	/**
	 * Returns a string member of the request.
	 *
	 * @param body the request's JSON object; must not be {@code null}
	 * @param name the member; must not be {@code null}
	 * @return the string, or {@code null} if the member is missing or not a string
	 */
	private static @Nullable String string(@Nonnull Map<?, ?> body, @Nonnull String name) {
		return (body.get(name) instanceof String result) ? result : null;
	}

	/**
	 * Returns an optional string member of the request.
	 *
	 * @param body the request's JSON object; must not be {@code null}
	 * @param name the member; must not be {@code null}
	 * @return the string, or {@code null} if the member is missing or null
	 * @throws ConversationRefusal {@code badRequest} if the member is present and not a string
	 */
	private static @Nullable String optional(@Nonnull Map<?, ?> body, @Nonnull String name) {
		Object value = body.get(name);
		if ((value == null) || (value instanceof String)) {
			return (String) value;
		}
		throw ConversationRefusal.unprocessable(BAD_REQUEST, name + " must be a string");
	}

	/**
	 * Returns a string member the operation needs.
	 *
	 * @param body the request's JSON object; must not be {@code null}
	 * @param name the member; must not be {@code null}
	 * @return the string; never {@code null}
	 * @throws ConversationRefusal {@code badRequest} if the member is missing or not a string
	 */
	private static @Nonnull String required(@Nonnull Map<?, ?> body, @Nonnull String name) {
		String result = string(body, name);
		if (result == null) {
			throw ConversationRefusal.unprocessable(BAD_REQUEST, "The request needs the string " + name);
		}
		return result;
	}

	/**
	 * Builds a refusal's body.
	 *
	 * @param code the reason code; must not be {@code null}
	 * @param message the message; may be {@code null}
	 * @return the JSON text; never {@code null}
	 */
	private static @Nonnull String error(@Nonnull String code, @Nullable String message) {
		Map<String, Object> error = new LinkedHashMap<>();
		error.put("code", code);
		error.put("message", message);
		return JSON.marshall(Map.of(ERROR, error));
	}

	/**
	 * Writes a JSON answer.
	 *
	 * @param response the response; must not be {@code null}
	 * @param status the HTTP status
	 * @param body the JSON text; must not be {@code null}
	 * @throws IOException if the answer cannot be written
	 */
	private static void write(@Nonnull HttpServletResponse response, int status, @Nonnull String body) throws IOException {
		response.setStatus(status);
		response.setContentType(MimeType.json.toString());
		response.setCharacterEncoding(StandardCharsets.UTF_8.name());
		try (PrintWriter pw = response.getWriter()) {
			pw.print(body);
		}
	}

	/**
	 * Stops the answer being cached.
	 *
	 * @param response the response; must not be {@code null}
	 */
	private static void noCache(@Nonnull HttpServletResponse response) {
		response.addHeader("Cache-control", "private,no-cache,no-store"); // never
		response.addDateHeader("Expires", 0); // never
	}

	/**
	 * A status and JSON body to answer with.
	 *
	 * @param status the HTTP status
	 * @param body the JSON text
	 */
	private record Reply(int status, @Nonnull String body) {}

	/**
	 * The operations a request can name, each under its lower-case name ({@code open}, {@code observe}, ...).
	 */
	enum Op {
		/** Opens a conversation on a new or existing record. */
		OPEN,
		/** Observes the conversation's bean through its view. */
		OBSERVE,
		/** Sets a binding. */
		SET,
		/** Reads a binding. */
		GET,
		/** Runs a custom action. */
		ACTION,
		/** Saves the bean. */
		SAVE,
		/** Deletes the bean. */
		DELETE;

		/**
		 * Returns the name a request uses for the operation.
		 *
		 * @return the lower-case name; never {@code null}
		 */
		@Nonnull String wireName() {
			return name().toLowerCase(Locale.ROOT);
		}

		/**
		 * Finds the operation a request names.
		 *
		 * @param wireName the name in the request, or {@code null}
		 * @return the operation, or {@code null} if the name is none of them
		 */
		static @Nullable Op of(@Nullable String wireName) {
			for (Op op : values()) {
				if (op.wireName().equals(wireName)) {
					return op;
				}
			}
			return null;
		}

		/**
		 * Lists the names a request can use.
		 *
		 * @return the lower-case names, in declaration order; never {@code null}
		 */
		static @Nonnull List<String> names() {
			Op[] ops = values();
			List<String> result = new ArrayList<>(ops.length);
			for (Op op : ops) {
				result.add(op.wireName());
			}
			return result;
		}
	}
}
