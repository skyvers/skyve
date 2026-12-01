package org.skyve.impl.web.service;

import java.io.IOException;
import java.io.PrintWriter;
import java.nio.charset.StandardCharsets;
import java.security.Principal;
import java.time.Instant;
import java.time.OffsetDateTime;
import java.time.ZoneOffset;
import java.time.DateTimeException;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import org.skyve.EXT;
import org.skyve.cockpit.Cockpit;
import org.skyve.cockpit.InboxItem;
import org.skyve.cockpit.InboxLink;
import org.skyve.domain.app.admin.MessageThread;
import org.skyve.domain.app.admin.Notification;
import org.skyve.domain.app.admin.Reminder;
import org.skyve.domain.messages.DomainException;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.OptimisticLockException;
import org.skyve.domain.messages.SessionEndedException;
import org.skyve.domain.messages.UniqueConstraintViolationException;
import org.skyve.domain.messages.ValidationException;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.cache.StateUtil;
import org.skyve.impl.cockpit.CockpitLinks;
import org.skyve.impl.cockpit.CockpitLinks.Access;
import org.skyve.impl.cockpit.CockpitLinks.Checked;
import org.skyve.impl.cockpit.CockpitMessages;
import org.skyve.impl.cockpit.CockpitMessages.RecordReference;
import org.skyve.impl.cockpit.CockpitResult;
import org.skyve.impl.cockpit.CockpitStaticSingleton;
import org.skyve.impl.cockpit.DefaultCockpit;
import org.skyve.impl.cockpit.InternalCockpit;
import org.skyve.impl.cockpit.InternalCockpit.InboxGroup;
import org.skyve.impl.cockpit.InternalCockpit.InboxItems;
import org.skyve.impl.cockpit.MessageLimits;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.web.CockpitStrings;
import org.skyve.impl.web.UserAgent;
import org.skyve.impl.web.WebErrorUtil;
import org.skyve.impl.web.WebUtil;
import org.skyve.metadata.user.User;
import org.skyve.util.JSON;
import org.skyve.util.OWASP;
import org.skyve.util.PushMessage;
import org.skyve.util.Util;
import org.skyve.util.logging.SkyveLoggerFactory;
import org.skyve.web.WebContext;
import org.slf4j.Logger;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.servlet.http.HttpServlet;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpServletResponse;
import jakarta.servlet.http.HttpSession;

/**
 * The cockpit panel's server: counts, notifications, reminders and messages as JSON, at {@code /cockpit/*}.
 *
 * <p>Calls, chosen by the method and the path after {@code /cockpit/}:
 * {@code GET counts}, {@code GET notifications?before=&beforeId=&limit=}, {@code GET reminders},
 * {@code GET inbox}, {@code GET inbox/items?provider=&offset=&limit=}, {@code GET strings?v=},
 * {@code POST notifications/read},
 * {@code POST notifications/{id}/read}, {@code POST notifications/{id}/remind}, {@code POST reminders} and
 * {@code POST reminders/{id}/delete}; and the messages' calls, which
 * {@link org.skyve.impl.cockpit.CockpitMessages} answers: {@code GET threads?q=&before=&beforeId=&limit=},
 * {@code GET threads/record?module=&document=&bizId=}, {@code GET threads/{id}},
 * {@code GET threads/{id}/messages?before=&beforeId=&limit=}, {@code GET threads/{id}/members},
 * {@code GET users?q=&thread=} (or {@code &module=&document=&bizId=}), {@code GET preferences}, {@code POST threads},
 * {@code POST threads/{id}/read}, {@code POST threads/{id}/settings}, {@code POST threads/{id}/join},
 * {@code POST threads/{id}/leave}, {@code POST threads/{id}/members}, {@code POST threads/{id}/owner},
 * {@code POST messages}, {@code POST messages/{id}/edit}, {@code POST messages/{id}/delete} and
 * {@code POST preferences}. Every answer is JSON; a failure is
 * {@code {"error": "..."}} with a 4xx or 5xx status, and its text is for the user, never an exception's message.
 * Only {@code GET} and {@code POST} are answered, and a {@code POST} must send the session's CSRF token in its
 * {@code X-CSRF-TOKEN} header and {@code application/json}.
 *
 * <p>Each request is refused (403) unless it has a principal, its user can use the cockpit and is not the customer's
 * public user ({@link ProvidedRepositoryFactory#isPublicUser}). Without a principal, the user would be the session's, which is the public
 * user after any public page.
 * The {@link InternalCockpit} restricts every read and write to the signed-in user's id and customer, so another user's
 * notification or reminder answers 404, as an unknown one does.
 *
 * <p>Each request begins and commits its own transaction, and sends its answer's pushes after the commit returns: a
 * notification or reminder call that changed something pushes {@link Cockpit#ACTIVITY} to the user, so that the user's
 * other tabs refresh, and a message call pushes what its {@link org.skyve.impl.cockpit.CockpitResult} lists. A
 * request that fails or is refused is rolled back and pushes nothing. The inbox's calls push nothing: they call the
 * user's customer's {@link org.skyve.cockpit.InboxProvider}s with the user's own permissions, and a provider that
 * fails is answered as a group that did not load, never as a failed request. A customer's {@code <cockpitRoles>} is
 * the only switch: a customer that lists none has no cockpit, and its users are refused.
 *
 * <p>{@code GET strings} answers the panel's strings in the user's language ({@link CockpitStrings}), and is the only
 * answer that a browser may keep: for good, when {@code v} is their hash.
 *
 * <p>Every link to a record or a list in an answer says where the user can open it: {@code "access"} is
 * {@code "here"}, in the request's UX/UI, {@code "elsewhere"}, only in some other, or {@code "nowhere"}, in none (see
 * {@link CockpitLinks}, which reads no record). So does each record link in a message's text, by its document. Only a
 * request whose answer has such a link asks for the request's UX/UI selection.
 */
public class CockpitServlet extends HttpServlet {
	private static final long serialVersionUID = 4373090052396101571L;

	private static final Logger LOGGER = SkyveLoggerFactory.getLogger(CockpitServlet.class);

	private static final String GET = "GET";
	private static final String POST = "POST";
	private static final String JSON_CONTENT_TYPE = "application/json";
	/**
	 * The header that carries the session's CSRF token: in every response but a {@code GET strings} that succeeds, and back
	 * in every {@code POST}.
	 */
	private static final String CSRF_TOKEN_HEADER = "X-CSRF-TOKEN";
	private static final String NOTIFICATIONS = "notifications";
	private static final String REMINDERS = "reminders";
	private static final String THREADS = "threads";
	private static final String MESSAGES = "messages";
	private static final String MEMBERS = "members";
	private static final String READ = "read";
	private static final String DELETE = "delete";
	private static final String PREFERENCES = "preferences";
	private static final String OWNER = "owner";
	private static final String USER = "user";
	private static final String TEXT = "text";
	private static final String SETTINGS = "settings";
	private static final String THREAD = "thread";
	private static final String ABOUT = "about";
	private static final String LINK = "link";
	private static final String LINKS = "links";
	private static final String ACCESS = "access";
	private static final String MENTIONS = "mentions";
	/** A record link in a message's text, as the panel's markdown.js takes one: its module and document. */
	private static final Pattern RECORD_LINK = Pattern.compile("\\(\\?a=e&m=(\\w+)&d=(\\w+)&i=[\\w-]{1,36}\\)");
	/** The most documents that the record links in one message's text are checked for. */
	private static final int MAX_TEXT_LINKS = 20;
	private static final String DUE = "due";
	/** The longest {@code POST} body taken, in bytes. */
	private static final int MAX_BODY_LENGTH = 65536;
	/** How many years ahead a time can be. */
	private static final int MAX_YEARS_AHEAD = 10;
	/** The length of a bizId, a UUID, the longest id a body can carry. */
	private static final int BIZ_ID_LENGTH = 36;
	private static final String MODULE = "module";
	private static final String DOCUMENT = "document";
	private static final String BIZ_ID = "bizId";
	private static final String INBOX = "inbox";
	private static final String PROVIDER = "provider";
	private static final String TITLE = "title";
	private static final String FAILED = "failed";
	private static final String STRINGS = "strings";
	/** The parameter of {@code GET strings} that holds the hash of the strings the page asks for. */
	private static final String VERSION = "v";
	private static final String ITEMS = "items";

	/** The page size when a {@code GET notifications} gives no limit. */
	private static final int DEFAULT_LIMIT = 20;
	/** The largest page a {@code GET notifications} or {@code GET inbox/items} can ask for. */
	private static final int MAX_LIMIT = 100;
	/** The largest offset a {@code GET inbox/items} can ask for, which bounds how far a provider is paged. */
	private static final int MAX_OFFSET = 1_000;

	private static final String ERROR = "error";
	// The i18n keys of the messages answered as {"error"}, which the panel shows as they are: in the user's language,
	// from the bundles that hold the panel's own strings. Util.nullSafeI18n takes the language from the persistence's
	// user, the signed-in user once established; a refusal before or instead of that uses sessionText.
	private static final String REFUSED = "cockpit.server.refused";
	private static final String NO_SUCH_CALL = "cockpit.server.noSuchCall";
	private static final String NOT_JSON = "cockpit.server.notJson";
	private static final String TOO_LARGE = "cockpit.server.tooLarge";
	private static final String CSRF_REFUSED = "cockpit.server.csrf";
	private static final String NO_SUCH_NOTIFICATION = "cockpit.server.noSuchNotification";
	private static final String NO_SUCH_REMINDER = "cockpit.server.noSuchReminder";
	private static final String BAD_PAGE = "cockpit.server.badPage";
	private static final String BAD_REQUEST = "cockpit.server.badRequest";
	private static final String NO_DUE = "cockpit.server.noDue";
	private static final String TOO_FAR_AHEAD = "cockpit.server.tooFarAhead";
	private static final String NO_TEXT = "cockpit.server.noText";
	private static final String CHANGED = "cockpit.server.changed";
	private static final String NO_SUCH_INBOX = "cockpit.server.noSuchInbox";

	/**
	 * Whether a response carries the session's CSRF token and whether the user's browser may keep it: never both.
	 */
	private enum Caching {
		/** Carries the token, so is never kept. */
		TOKEN,
		/** Carries no token and is not kept. */
		NO_STORE,
		/** Carries no token and is kept for a year without asking again, as its URL changes with its content. */
		IMMUTABLE("private, max-age=31536000, immutable");

		/** The response's {@code Cache-Control} header. */
		private final String cacheControl;

		/**
		 * Creates a caching whose response is not kept.
		 */
		Caching() {
			this("private,no-cache,no-store");
		}

		/**
		 * Creates a caching.
		 *
		 * @param cacheControl	The response's {@code Cache-Control} header.
		 */
		Caching(@Nonnull String cacheControl) {
			this.cacheControl = cacheControl;
		}
	}

	/**
	 * An answer to a request.
	 *
	 * @param status	The HTTP status.
	 * @param body	The JSON body, as maps, lists and values.
	 * @param pushes	The pushes to send after the request's commit, in order; none for a failure.
	 * @param caching	Whether it carries the session's CSRF token, may be kept, or neither.
	 */
	private record Answer(int status, @Nonnull Object body, @Nonnull List<PushMessage> pushes, @Nonnull Caching caching) {
		/**
		 * Creates an answer that carries the session's CSRF token and is not cached.
		 *
		 * @param status	The HTTP status.
		 * @param body	The JSON body.
		 * @param pushes	The pushes to send after the request's commit.
		 */
		Answer(int status, @Nonnull Object body, @Nonnull List<PushMessage> pushes) {
			this(status, body, pushes, Caching.TOKEN);
		}

		/**
		 * Creates a 200 answer that pushes nothing.
		 *
		 * @param body	The JSON body.
		 * @return	The answer.
		 */
		static @Nonnull Answer ok(@Nonnull Object body) {
			return new Answer(HttpServletResponse.SC_OK, body, List.of());
		}

		/**
		 * Creates a 200 answer to a request that changed the user's notifications or reminders, which pushes
		 * {@link Cockpit#ACTIVITY} to the user.
		 *
		 * @param body	The JSON body.
		 * @param user	The signed-in user.
		 * @return	The answer.
		 */
		static @Nonnull Answer changed(@Nonnull Object body, @Nonnull User user) {
			return new Answer(HttpServletResponse.SC_OK, body, List.of(new PushMessage().cockpit(Cockpit.ACTIVITY).user(user)));
		}

		/**
		 * Creates the answer of a message call: its answer and pushes, or its refusal.
		 *
		 * @param result	The call's result.
		 * @return	The answer.
		 */
		static @Nonnull Answer of(@Nonnull CockpitResult<?> result) {
			Object answer = result.answer();
			String refusal = result.error();
			if ((answer != null) && (refusal == null)) {
				return new Answer(result.status(), answer, result.pushes());
			}
			// a refusal always has its text (CockpitResult's invariant)
			return error(result.status(), Objects.requireNonNullElse(refusal, ""));
		}

		/**
		 * Creates a failure.
		 *
		 * @param status	The 4xx or 5xx status.
		 * @param message	The message for the user.
		 * @return	The answer.
		 */
		static @Nonnull Answer error(int status, @Nonnull String message) {
			Map<String, Object> body = new LinkedHashMap<>(2);
			body.put(ERROR, message);
			return new Answer(status, body, List.of());
		}
	}

	/**
	 * Answers a {@code GET} or {@code POST}; any other method answers 405.
	 *
	 * <p>A {@code POST} is refused (403) before anything else unless its {@code X-CSRF-TOKEN} header is the session's
	 * per-session CSRF token ({@link StateUtil#checkSessionToken(HttpSession, String)}); the user is not signed out.
	 * Every response to a request with a session, but a {@code GET strings} that succeeds, carries that token in its
	 * {@code X-CSRF-TOKEN} header, issuing it the first time, for the panel to send back, and may not be cached. A
	 * {@code GET strings} that succeeds carries none, as the panel keeps the token of the last answer that has one, so an
	 * answer from the browser's cache must never carry one. It may be cached only when its {@code v} is the current hash
	 * and the browser already had its session: the response that starts a session sets its cookie.
	 *
	 * @param request	The request.
	 * @param response	The response.
	 * @throws IOException	when the answer cannot be written.
	 */
	@Override
	@SuppressWarnings("java:S1989") // there exists JavaEE error pages
	protected void service(@SuppressWarnings("null") @Nonnull HttpServletRequest request,
							@SuppressWarnings("null") @Nonnull HttpServletResponse response)
	throws IOException {
		String method = request.getMethod();
		boolean post = POST.equals(method);
		// before the request, as signing in from the principal can make the session; the filters before it can too
		HttpSession session = request.getSession(false);
		boolean sessionStarts = (session == null) || session.isNew();
		Answer answer;
		if (post && (! StateUtil.checkSessionToken(session, request.getHeader(CSRF_TOKEN_HEADER)))) {
			// before anything else; the user stays signed in, and no session id is logged
			LOGGER.warn("Cockpit POST refused: its CSRF token was missing or not its session's");
			answer = Answer.error(HttpServletResponse.SC_FORBIDDEN, sessionText(request, CSRF_REFUSED));
		}
		else if (post || GET.equals(method)) {
			answer = process(request, post);
		}
		else {
			response.setHeader("Allow", GET + ", " + POST);
			answer = Answer.error(HttpServletResponse.SC_METHOD_NOT_ALLOWED, sessionText(request, NO_SUCH_CALL));
		}
		// the response that starts a session sets its cookie, so it is not kept
		Caching caching = (sessionStarts && (answer.caching() == Caching.IMMUTABLE)) ? Caching.NO_STORE : answer.caching();
		if (caching == Caching.TOKEN) {
			// after the request, as signing in from the principal can make the session
			StateUtil.setCsrfTokenHeader(request, response);
		}
		response.addHeader("Cache-control", caching.cacheControl);
		write(response, answer);
	}

	/**
	 * Answers a request in a transaction of its own, sending the answer's pushes on the line after the commit, each
	 * that names users (as {@link EXT#push(PushMessage)} refuses a cockpit push that names none). A refused or failed
	 * request is rolled back and pushes nothing.
	 *
	 * <p>A {@link ValidationException} answers 400 with its messages; an {@link OptimisticLockException}, when the
	 * reminder job fired or purged what the request changed, answers 409; so does a
	 * {@link UniqueConstraintViolationException}, when another request made the same direct thread, record thread or
	 * membership at the same moment, so that trying again finds it; anything else 500 with a support reference.
	 * A throwable that none of those catch (an {@link Error}) rolls back too, before it propagates.
	 *
	 * <p>A request without a principal, or whose principal has no name, is refused before the transaction begins.
	 * When the customer's public user cannot be found out, the request fails (500) rather than take its user for an
	 * ordinary one.
	 *
	 * @param request	The request.
	 * @param post	Whether it is a {@code POST}.
	 * @return	The answer.
	 */
	private static @Nonnull Answer process(@Nonnull HttpServletRequest request, boolean post) {
		Principal principal = request.getUserPrincipal();
		String principalName = (principal == null) ? null : principal.getName();
		if (principalName == null) {
			return Answer.error(HttpServletResponse.SC_FORBIDDEN, sessionText(request, REFUSED));
		}
		AbstractPersistence persistence = AbstractPersistence.get();
		User user = null;
		Answer result;
		boolean completed = false;
		try {
			persistence.begin();
			user = cockpitUser(request, principalName);
			if (user == null) {
				result = Answer.error(HttpServletResponse.SC_FORBIDDEN, sessionText(request, REFUSED));
			}
			else {
				result = answer(request, user, post);
				putAccess(result.body(), request, user);
			}
			if (result.status() >= HttpServletResponse.SC_BAD_REQUEST) {
				// a refused call changes nothing, even a reminder retrieved before the refusal
				persistence.rollback();
			}
			else if (DefaultCockpit.isRollbackOnly(persistence)) {
				// Skyve's commit would roll it back and return as if it had committed: answer the failure, push nothing
				result = unexpected(new IllegalStateException("The cockpit request's transaction is rollback-only"));
			}
			completed = true;
		}
		catch (ValidationException e) {
			persistence.rollback();
			result = Answer.error(HttpServletResponse.SC_BAD_REQUEST, messageText(e));
		}
		catch (SessionEndedException e) {
			persistence.rollback();
			LOGGER.debug("Cockpit request refused as the session ended", e);
			result = Answer.error(HttpServletResponse.SC_FORBIDDEN, sessionText(request, REFUSED));
		}
		catch (OptimisticLockException | UniqueConstraintViolationException e) {
			persistence.rollback();
			result = changedMeanwhile(e);
		}
		catch (Exception e) {
			persistence.rollback();
			result = unexpected(e);
		}
		finally {
			if (! completed) {
				// a failure, or something no catch takes (an Error) propagating: nothing it did may commit
				persistence.setRollbackOnly();
			}
			persistence.commit(true);
		}
		for (PushMessage push : result.pushes()) {
			if (! push.getUserIds().isEmpty()) {
				EXT.push(push);
			}
		}
		return result;
	}

	/**
	 * Returns the signed-in user, if they are not the customer's public user (whom anyone can sign in as with its
	 * credentials, {@link ProvidedRepositoryFactory#isPublicUser}) and may use the cockpit.
	 *
	 * <p>The public user is refused from the principal's name alone, before the request's user is established, so a
	 * refused public user gets no session user and no login is recorded. On a miss in the repository's cache, that
	 * check takes a second connection while the request's transaction is open (see
	 * {@link org.skyve.metadata.repository.ProvidedRepository#retrievePublicUserName(String)}).
	 *
	 * <p>The principal is required (checked by the caller): without one, {@link WebUtil#processUserPrincipalForRequest}
	 * answers the session's user, which is the public user after any public page, and the security configuration lets
	 * any {@code GET} through.
	 *
	 * @param request	The request.
	 * @param principalName	The name of the request's principal.
	 * @return	The user, set on the thread's persistence, or {@code null} when the request is refused.
	 * @throws org.skyve.domain.messages.DomainException	when the customer's public user cannot be found out.
	 */
	private static @Nullable User cockpitUser(@Nonnull HttpServletRequest request, @Nonnull String principalName) {
		UserImpl named = ProvidedRepositoryFactory.setCustomerAndUserFromPrincipal(principalName);
		if ((named == null) || ProvidedRepositoryFactory.isPublicUser(named, ProvidedRepositoryFactory.getNullSafe())) {
			return null;
		}
		User user = WebUtil.processUserPrincipalForRequest(request, principalName);
		if ((user == null) || (! user.canUseCockpit())) {
			return null;
		}
		return user;
	}

	/**
	 * Routes a request from a user who may use the cockpit.
	 *
	 * @param request	The request.
	 * @param user	The signed-in user.
	 * @param post	Whether it is a {@code POST}.
	 * @return	The answer.
	 * @throws IOException	when a {@code POST} body cannot be read.
	 */
	private static @Nonnull Answer answer(@Nonnull HttpServletRequest request, @Nonnull User user, boolean post)
	throws IOException {
		String pathInfo = request.getPathInfo();
		String[] path = (pathInfo == null) ? new String[0] : pathInfo.substring(1).split("/", -1);
		InternalCockpit cockpit = CockpitStaticSingleton.get();
		if (! post) {
			return answerGet(request, cockpit, user, path);
		}
		if (! isJson(request)) {
			return Answer.error(HttpServletResponse.SC_UNSUPPORTED_MEDIA_TYPE, Util.nullSafeI18n(NOT_JSON));
		}
		// JSON is UTF-8 (RFC 8259), so a body that says it is in another charset would be misread
		String charset = request.getCharacterEncoding();
		if ((charset != null) && (! StandardCharsets.UTF_8.name().equalsIgnoreCase(charset))) {
			return Answer.error(HttpServletResponse.SC_BAD_REQUEST, Util.nullSafeI18n(BAD_REQUEST));
		}
		String body = read(request);
		if (body == null) {
			return Answer.error(HttpServletResponse.SC_REQUEST_ENTITY_TOO_LARGE, Util.nullSafeI18n(TOO_LARGE));
		}
		return answerPost(body, cockpit, user, path);
	}

	/**
	 * Answers a {@code GET}.
	 *
	 * @param request	The request.
	 * @param cockpit	The cockpit service.
	 * @param user	The signed-in user.
	 * @param path	The path after {@code /cockpit/}, split at each {@code /}.
	 * @return	The answer.
	 */
	private static @Nonnull Answer answerGet(@Nonnull HttpServletRequest request,
												@Nonnull InternalCockpit cockpit,
												@Nonnull User user,
												@Nonnull String[] path) {
		CockpitMessages messages = cockpit.messages();
		if (path.length == 1) {
			switch (path[0]) {
				case "counts":
					// the inbox last, as it calls the applications' providers
					return Answer.ok(counts(cockpit.countUnreadNotifications(user), messages.countUnreadMessages(user), cockpit.countInbox(user)));
				case INBOX:
					return inbox(cockpit, user);
				case NOTIFICATIONS:
					return notifications(request, cockpit, user);
				case REMINDERS:
					return reminders(cockpit, user);
				case THREADS:
					return threads(request, messages, user);
				case "users":
					return users(request, messages, user);
				case PREFERENCES:
					return Answer.of(messages.preferences(user));
				case STRINGS:
					return strings(request, user);
				default:
					break;
			}
		}
		else if ((path.length == 2) && INBOX.equals(path[0]) && ITEMS.equals(path[1])) {
			return inboxItems(request, cockpit, user);
		}
		else if ((path.length == 2) && THREADS.equals(path[0])) {
			if ("record".equals(path[1])) {
				RecordReference about = reference(request);
				return (about == null) ? badRequest() : Answer.of(messages.recordThread(user, about));
			}
			return isId(path[1]) ? Answer.of(messages.thread(user, path[1])) : noSuchThread();
		}
		else if ((path.length == 3) && THREADS.equals(path[0])) {
			return answerGetThread(request, messages, user, path[1], path[2]);
		}
		return Answer.error(HttpServletResponse.SC_NOT_FOUND, Util.nullSafeI18n(NO_SUCH_CALL));
	}

	/**
	 * Answers {@code GET strings}: every string of the panel in the user's language. A page gives the panel the URL with
	 * the hash that its strings had then ({@link org.skyve.impl.web.faces.views.HarnessView#getCockpitMount()}). The
	 * answer is for the browser to keep when that is still their hash, and not when the bundles have changed since (or
	 * the URL has no hash), as it is then not what the URL names.
	 *
	 * @param request	The request.
	 * @param user	The signed-in user.
	 * @return	{@code {"strings": {key: text}}}, with no CSRF token.
	 */
	private static @Nonnull Answer strings(@Nonnull HttpServletRequest request, @Nonnull User user) {
		CockpitStrings cockpitStrings = CockpitStrings.get(user.getLocale());
		return new Answer(HttpServletResponse.SC_OK,
							Map.of(STRINGS, cockpitStrings.getStrings()),
							List.of(),
							cockpitStrings.getHash().equals(request.getParameter(VERSION)) ? Caching.IMMUTABLE : Caching.NO_STORE);
	}

	/**
	 * Answers a {@code GET} of one thread's messages or members, {@code threads/{id}/messages} or
	 * {@code threads/{id}/members}.
	 *
	 * @param request	The request.
	 * @param messages	The messaging service.
	 * @param user	The signed-in user.
	 * @param threadId	The thread's id, from the path.
	 * @param call	The last part of the path.
	 * @return	The answer.
	 */
	private static @Nonnull Answer answerGetThread(@Nonnull HttpServletRequest request,
													@Nonnull CockpitMessages messages,
													@Nonnull User user,
													@Nonnull String threadId,
													@Nonnull String call) {
		if (MESSAGES.equals(call)) {
			if (! isId(threadId)) {
				return noSuchThread();
			}
			Page page = page(request, MessageLimits.DEFAULT_PAGE_SIZE);
			return (page == null) ?
					Answer.error(HttpServletResponse.SC_BAD_REQUEST, Util.nullSafeI18n(BAD_PAGE)) :
					Answer.of(messages.messages(user, threadId, page.before(), page.beforeId(), page.limit()));
		}
		if (MEMBERS.equals(call)) {
			return isId(threadId) ? Answer.of(messages.members(user, threadId)) : noSuchThread();
		}
		return Answer.error(HttpServletResponse.SC_NOT_FOUND, Util.nullSafeI18n(NO_SUCH_CALL));
	}

	/**
	 * Answers a {@code POST}, whose JSON content type has been checked.
	 *
	 * @param body	The request's body, at most {@value #MAX_BODY_LENGTH} bytes of UTF-8.
	 * @param cockpit	The cockpit service.
	 * @param user	The signed-in user.
	 * @param path	The path after {@code /cockpit/}, split at each {@code /}.
	 * @return	The answer.
	 */
	private static @Nonnull Answer answerPost(@Nonnull String body,
												@Nonnull InternalCockpit cockpit,
												@Nonnull User user,
												@Nonnull String[] path) {
		if ((path.length == 2) && NOTIFICATIONS.equals(path[0]) && READ.equals(path[1])) {
			cockpit.markAllNotificationsRead(user);
			return Answer.changed(Map.of(), user);
		}
		if ((path.length == 3) && NOTIFICATIONS.equals(path[0]) && READ.equals(path[2])) {
			return cockpit.markNotificationRead(user, path[1]) ?
					Answer.changed(Map.of(), user) :
					Answer.error(HttpServletResponse.SC_NOT_FOUND, Util.nullSafeI18n(NO_SUCH_NOTIFICATION));
		}
		if ((path.length == 3) && NOTIFICATIONS.equals(path[0]) && "remind".equals(path[2])) {
			return remindAgain(body, cockpit, user, path[1]);
		}
		if ((path.length == 1) && REMINDERS.equals(path[0])) {
			return saveReminder(body, cockpit, user);
		}
		if ((path.length == 3) && REMINDERS.equals(path[0]) && DELETE.equals(path[2])) {
			return cockpit.deleteReminder(user, path[1]) ?
					Answer.changed(Map.of(), user) :
					Answer.error(HttpServletResponse.SC_NOT_FOUND, Util.nullSafeI18n(NO_SUCH_REMINDER));
		}
		return answerPostMessages(body, cockpit.messages(), user, path);
	}

	/**
	 * Answers a {@code POST} of the messages' calls.
	 *
	 * @param body	The request's body.
	 * @param messages	The messaging service.
	 * @param user	The signed-in user.
	 * @param path	The path after {@code /cockpit/}, split at each {@code /}.
	 * @return	The answer.
	 */
	private static @Nonnull Answer answerPostMessages(@Nonnull String body,
														@Nonnull CockpitMessages messages,
														@Nonnull User user,
														@Nonnull String[] path) {
		if (path.length == 1) {
			switch (path[0]) {
				case THREADS:
					return createThread(parse(body), messages, user);
				case MESSAGES:
					return post(parse(body), messages, user);
				case PREFERENCES:
					Object digest = value(parse(body), "digest");
					return (digest instanceof Boolean on) ? Answer.of(messages.changePreferences(user, on.booleanValue())) : badRequest();
				default:
					break;
			}
		}
		else if ((path.length == 3) && THREADS.equals(path[0])) {
			return isId(path[1]) ? answerPostThread(parse(body), messages, user, path[1], path[2]) : noSuchThread();
		}
		else if ((path.length == 3) && MESSAGES.equals(path[0])) {
			return answerPostMessage(body, messages, user, path[1], path[2]);
		}
		return Answer.error(HttpServletResponse.SC_NOT_FOUND, Util.nullSafeI18n(NO_SUCH_CALL));
	}

	/**
	 * Answers a {@code POST} to one message, {@code messages/{id}/edit} or {@code messages/{id}/delete}.
	 *
	 * @param body	The request's body.
	 * @param messages	The messaging service.
	 * @param user	The signed-in user.
	 * @param messageId	The message's id, from the path.
	 * @param call	The last part of the path.
	 * @return	The answer.
	 */
	private static @Nonnull Answer answerPostMessage(@Nonnull String body,
														@Nonnull CockpitMessages messages,
														@Nonnull User user,
														@Nonnull String messageId,
														@Nonnull String call) {
		if (! isId(messageId)) {
			return Answer.error(HttpServletResponse.SC_NOT_FOUND, Util.nullSafeI18n(CockpitMessages.NO_SUCH_MESSAGE));
		}
		if ("edit".equals(call)) {
			return Answer.of(messages.edit(user, messageId, text(value(parse(body), TEXT))));
		}
		if (DELETE.equals(call)) {
			return Answer.of(messages.delete(user, messageId));
		}
		return Answer.error(HttpServletResponse.SC_NOT_FOUND, Util.nullSafeI18n(NO_SUCH_CALL));
	}

	/**
	 * Returns a property of a body.
	 *
	 * @param json	The body as an object, or {@code null} when it is not one.
	 * @param name	The property's name.
	 * @return	The property's value, or {@code null} when it has none or there is no object.
	 */
	private static @Nullable Object value(@Nullable Map<String, Object> json, @Nonnull String name) {
		return (json == null) ? null : json.get(name);
	}

	/**
	 * Answers a {@code POST} to one thread, {@code threads/{id}/...}.
	 *
	 * @param json	The request's body as an object, or {@code null} when it is not one.
	 * @param messages	The messaging service.
	 * @param user	The signed-in user.
	 * @param threadId	The thread's id, from the path.
	 * @param call	The last part of the path.
	 * @return	The answer.
	 */
	private static @Nonnull Answer answerPostThread(@Nullable Map<String, Object> json,
													@Nonnull CockpitMessages messages,
													@Nonnull User user,
													@Nonnull String threadId,
													@Nonnull String call) {
		switch (call) {
			case READ:
				return Answer.of(messages.markRead(user, threadId));
			case "join":
				return Answer.of(messages.join(user, threadId));
			case "leave":
				return Answer.of(messages.leave(user, threadId));
			case SETTINGS, MEMBERS, OWNER:
				return (json == null) ? badRequest() : changeThread(json, messages, user, threadId, call);
			default:
				return Answer.error(HttpServletResponse.SC_NOT_FOUND, Util.nullSafeI18n(NO_SUCH_CALL));
		}
	}

	/**
	 * Answers a {@code POST} that changes a thread's settings, members or owner, from its body.
	 *
	 * @param json	The request's body as an object.
	 * @param messages	The messaging service.
	 * @param user	The signed-in user.
	 * @param threadId	The thread's id, from the path.
	 * @param call	{@code settings}, {@code members} or {@code owner}.
	 * @return	The answer, or 400 for a body that is not of the call's shape.
	 */
	private static @Nonnull Answer changeThread(@Nonnull Map<String, Object> json,
												@Nonnull CockpitMessages messages,
												@Nonnull User user,
												@Nonnull String threadId,
												@Nonnull String call) {
		if (SETTINGS.equals(call)) {
			Object muted = json.get("muted");
			Object notifyAll = json.get("notifyAll");
			if (((muted != null) && (! (muted instanceof Boolean))) || ((notifyAll != null) && (! (notifyAll instanceof Boolean)))) {
				return badRequest();
			}
			return Answer.of(messages.settings(user, threadId, (Boolean) muted, (Boolean) notifyAll));
		}
		if (MEMBERS.equals(call)) {
			List<String> add = ids(json.get("add"));
			List<String> remove = ids(json.get("remove"));
			return ((add == null) || (remove == null)) ? badRequest() : Answer.of(messages.changeMembers(user, threadId, add, remove));
		}
		Object owner = json.get(USER);
		return ((owner instanceof String ownerId) && isId(ownerId)) ? Answer.of(messages.handOver(user, threadId, ownerId)) : badRequest();
	}

	/**
	 * Answers {@code POST threads} from {@code {"kind": "direct", "user"}} or
	 * {@code {"kind": "channel", "title", "members": [id...]}}.
	 *
	 * @param json	The request's body as an object, or {@code null} when it is not one.
	 * @param messages	The messaging service.
	 * @param user	The signed-in user.
	 * @return	The answer, or 400 for a body that is not such an object.
	 */
	private static @Nonnull Answer createThread(@Nullable Map<String, Object> json, @Nonnull CockpitMessages messages, @Nonnull User user) {
		Object kindValue = (json == null) ? null : json.get("kind");
		MessageThread.Kind kind = (kindValue instanceof String code) ? MessageThread.Kind.fromCode(code) : null;
		if ((json == null) || (kind == null)) {
			return badRequest();
		}
		List<String> userIds;
		if (kind == MessageThread.Kind.direct) {
			Object other = json.get(USER);
			userIds = isId(other) ? List.of((String) other) : List.of();
		}
		else {
			userIds = ids(json.get(MEMBERS));
			if (userIds == null) {
				return badRequest();
			}
		}
		Object title = json.get(TITLE);
		return Answer.of(messages.createThread(user, kind, (title instanceof String string) ? string : null, userIds));
	}

	/**
	 * Answers {@code POST messages} from {@code {"thread": id | null, "about": {"module", "document", "bizId"} | null,
	 * "text", "mentions": [id...], "link": {"module", "document", "bizId"} | null}}. The text is taken as typed.
	 *
	 * @param json	The request's body as an object, or {@code null} when it is not one.
	 * @param messages	The messaging service.
	 * @param user	The signed-in user.
	 * @return	The answer, or 400 for a body that is not such an object.
	 */
	private static @Nonnull Answer post(@Nullable Map<String, Object> json, @Nonnull CockpitMessages messages, @Nonnull User user) {
		if (json == null) {
			return badRequest();
		}
		Object thread = json.get(THREAD);
		Object aboutValue = json.get(ABOUT);
		Object linkValue = json.get(LINK);
		RecordReference about = reference(aboutValue);
		RecordReference link = reference(linkValue);
		List<String> mentions = ids(json.get(MENTIONS));
		if (((thread != null) && (! isId(thread))) || ((aboutValue != null) && (about == null)) ||
				((linkValue != null) && (link == null)) || (mentions == null)) {
			return badRequest();
		}
		return Answer.of(messages.post(user, (String) thread, about, text(json.get(TEXT)), mentions, link));
	}

	/**
	 * Answers {@code POST notifications/{id}/remind} ("Remind me again") from {@code {"due"}}.
	 *
	 * @param body	The request's body.
	 * @param cockpit	The cockpit service.
	 * @param user	The signed-in user.
	 * @param notificationId	The notification's bizId, from the path.
	 * @return	The new reminder, or 400 without a due time, or 404 when the user has no such notification.
	 */
	private static @Nonnull Answer remindAgain(@Nonnull String body,
												@Nonnull InternalCockpit cockpit,
												@Nonnull User user,
												@Nonnull String notificationId) {
		Map<String, Object> json = parse(body);
		Timestamp due = due((json == null) ? null : json.get(DUE));
		Reminder reminder = cockpit.remindAgain(user, notificationId, due);
		return (reminder == null) ?
				Answer.error(HttpServletResponse.SC_NOT_FOUND, Util.nullSafeI18n(NO_SUCH_NOTIFICATION)) :
				Answer.changed(reminder(reminder), user);
	}

	/**
	 * Answers {@code GET notifications?before=&beforeId=&limit=}: a page newest first (by created time, then bizId),
	 * after the notification created at {@code before} with the bizId {@code beforeId} (the last one the panel
	 * shows), and whether there are more.
	 *
	 * @param request	The request.
	 * @param cockpit	The cockpit service.
	 * @param user	The signed-in user.
	 * @return	The answer, or 400 when {@code before}, {@code beforeId} or {@code limit} is not valid, or only one of
	 * 			{@code before} and {@code beforeId} is given.
	 */
	private static @Nonnull Answer notifications(@Nonnull HttpServletRequest request, @Nonnull InternalCockpit cockpit, @Nonnull User user) {
		Page page = page(request, DEFAULT_LIMIT);
		if (page == null) {
			return Answer.error(HttpServletResponse.SC_BAD_REQUEST, Util.nullSafeI18n(BAD_PAGE));
		}
		int limit = page.limit();

		// one more than the page tells whether there are more
		List<Notification> notifications = cockpit.getNotifications(user, page.before(), page.beforeId(), limit + 1);
		int size = Math.min(notifications.size(), limit);
		List<Object> items = new ArrayList<>(size);
		for (int i = 0; i < size; i++) {
			items.add(notification(notifications.get(i)));
		}
		Map<String, Object> result = new LinkedHashMap<>(4);
		result.put(ITEMS, items);
		result.put("more", Boolean.valueOf(notifications.size() > limit));
		return Answer.ok(result);
	}

	/**
	 * A page asked for: after the item at {@code before} with the id {@code beforeId} (the last one the panel shows),
	 * or the first page when both are {@code null}.
	 *
	 * @param before	The time of the last item shown, or {@code null}.
	 * @param beforeId	The id of the last item shown, or {@code null}.
	 * @param limit	The most items to answer, 1 to {@value CockpitServlet#MAX_LIMIT}.
	 */
	private record Page(@Nullable Timestamp before, @Nullable String beforeId, int limit) {
		// the values only
	}

	/**
	 * Reads the page a {@code GET} asks for from its {@code before}, {@code beforeId} and {@code limit} parameters.
	 *
	 * @param request	The request.
	 * @param defaultLimit	The limit when the request gives none.
	 * @return	The page, its limit at most {@value #MAX_LIMIT}, or {@code null} when {@code before}, {@code beforeId} or
	 * 			{@code limit} is not valid, or only one of {@code before} and {@code beforeId} is given.
	 */
	private static @Nullable Page page(@Nonnull HttpServletRequest request, int defaultLimit) {
		String beforeParameter = Util.processStringValue(request.getParameter("before"));
		Timestamp before = (beforeParameter == null) ? null : time(beforeParameter);
		String beforeId = Util.processStringValue(request.getParameter("beforeId"));
		int limit = limit(request, defaultLimit);
		if (((beforeParameter != null) && (before == null)) ||
				((beforeParameter == null) != (beforeId == null)) ||
				((beforeId != null) && (! isBizId(beforeId))) ||
				(limit < 1)) {
			return null;
		}
		return new Page(before, beforeId, limit);
	}

	/**
	 * Reads the {@code limit} parameter of a {@code GET} that answers a page.
	 *
	 * @param request	The request.
	 * @param defaultLimit	The limit when the request gives none.
	 * @return	The limit, cut to {@value #MAX_LIMIT}; below 1 when it is not a whole number or is below 1.
	 */
	private static int limit(@Nonnull HttpServletRequest request, int defaultLimit) {
		String limitParameter = Util.processStringValue(request.getParameter("limit"));
		if (limitParameter == null) {
			return defaultLimit;
		}
		try {
			return Math.min(Integer.parseInt(limitParameter), MAX_LIMIT);
		}
		catch (@SuppressWarnings("unused") NumberFormatException e) {
			return 0;
		}
	}

	/**
	 * Reads the {@code offset} parameter of a {@code GET inbox/items}.
	 *
	 * @param request	The request.
	 * @return	The offset, 0 when the request gives none; below 0 when it is not a whole number from 0 to
	 * 			{@value #MAX_OFFSET}.
	 */
	private static int offset(@Nonnull HttpServletRequest request) {
		String offsetParameter = Util.processStringValue(request.getParameter("offset"));
		if (offsetParameter == null) {
			return 0;
		}
		try {
			int offset = Integer.parseInt(offsetParameter);
			return (offset > MAX_OFFSET) ? -1 : offset;
		}
		catch (@SuppressWarnings("unused") NumberFormatException e) {
			return -1;
		}
	}

	/**
	 * Answers {@code GET inbox}: the user's Inbox groups, one for each provider of the user's customer, in registration
	 * order. Every provider is counted, and the user's cached inbox count replaced; a provider that fails is a group
	 * that failed, never a failed request.
	 *
	 * @param cockpit	The cockpit service.
	 * @param user	The signed-in user.
	 * @return	{@code {"groups": [{"provider", "title", "count", "failed"}...]}}.
	 */
	private static @Nonnull Answer inbox(@Nonnull InternalCockpit cockpit, @Nonnull User user) {
		List<InboxGroup> groups = cockpit.inboxGroups(user);
		List<Object> answer = new ArrayList<>(groups.size());
		for (InboxGroup group : groups) {
			Map<String, Object> shape = new LinkedHashMap<>(8);
			shape.put(PROVIDER, group.provider());
			shape.put(TITLE, group.title());
			shape.put("count", Long.valueOf(group.count()));
			shape.put(FAILED, Boolean.valueOf(group.failed()));
			answer.add(shape);
		}
		Map<String, Object> result = new LinkedHashMap<>(2);
		result.put("groups", answer);
		return Answer.ok(result);
	}

	/**
	 * Answers {@code GET inbox/items?provider=&offset=&limit=}: one page of a provider's items for the user, each link
	 * checked against the user's customer's metadata and the user's access (see
	 * {@link #inboxLink(String, InboxItem, CockpitLinks)}).
	 *
	 * <p>{@code more} is true when the provider had another item and the next page would start no later than
	 * {@value #MAX_OFFSET}, so the panel never asks for an offset this refuses.
	 *
	 * @param request	The request.
	 * @param cockpit	The cockpit service.
	 * @param user	The signed-in user.
	 * @return	{@code {"items": [...], "more", "failed"}}, failed when the provider failed; or 400 when the provider is
	 * 			missing or blank or the offset or limit is not valid, or 404 when the user's customer has no provider of
	 * 			that name.
	 */
	private static @Nonnull Answer inboxItems(@Nonnull HttpServletRequest request, @Nonnull InternalCockpit cockpit, @Nonnull User user) {
		// the registered name, verbatim
		String provider = request.getParameter(PROVIDER);
		int offset = offset(request);
		int limit = limit(request, DEFAULT_LIMIT);
		if ((provider == null) || provider.isBlank() || (offset < 0) || (limit < 1)) {
			return Answer.error(HttpServletResponse.SC_BAD_REQUEST, Util.nullSafeI18n(BAD_PAGE));
		}
		InboxItems page = cockpit.inboxItems(user, provider, offset, limit);
		if (page == null) {
			// the same for another customer's provider, so a name cannot be probed
			return Answer.error(HttpServletResponse.SC_NOT_FOUND, Util.nullSafeI18n(NO_SUCH_INBOX));
		}
		List<InboxItem> items = page.items();
		List<Object> answer = new ArrayList<>(items.size());
		if (! items.isEmpty()) {
			CockpitLinks links = links(request, user);
			for (InboxItem item : items) {
				answer.add(inboxItem(provider, item, links));
			}
		}
		Map<String, Object> result = new LinkedHashMap<>(4);
		result.put(ITEMS, answer);
		result.put("more", Boolean.valueOf(page.more() && ((offset + limit) <= MAX_OFFSET)));
		result.put(FAILED, Boolean.valueOf(page.failed()));
		return Answer.ok(result);
	}

	/**
	 * Builds the {@code inboxItem} shape.
	 *
	 * @param provider	The provider's name.
	 * @param item	The item, as the cockpit service checked it.
	 * @param links	Checks the request's links.
	 * @return	{@code {"id", "title", "subtitle", "due", "link"}}, where link is the {@code inboxLink} shape or
	 * 			{@code null}.
	 */
	private static @Nonnull Map<String, Object> inboxItem(@Nonnull String provider, @Nonnull InboxItem item, @Nonnull CockpitLinks links) {
		Map<String, Object> result = new LinkedHashMap<>(8);
		result.put("id", item.id());
		result.put(TITLE, item.title());
		result.put("subtitle", item.subtitle());
		result.put(DUE, CockpitResult.iso(item.due()));
		result.put(LINK, inboxLink(provider, item, links));
		return result;
	}

	/**
	 * Builds the {@code inboxLink} shape of an item's link, if it checks out against the user's customer's metadata
	 * (see {@link CockpitLinks#check(InboxLink)}). A link that does not is not sent, and a warning names the provider
	 * and the item; so it does, with the link sent, for one that the user can open in no UX/UI. Each is logged each
	 * time the item is fetched. A document's list also carries the name of the document's default query, the query a
	 * menu item of the document lists, so that SmartClient can open that query's data source in place.
	 *
	 * @param provider	The provider's name.
	 * @param item	The item.
	 * @param links	Checks the request's links.
	 * @return	{@code {"module", "document", "query", "bizId", "defaultQuery", "href", "access"}}, defaultQuery
	 * 			{@code null} but for a document's list, module the one the link opens by, whichever the item names, and access {@code "here"}, {@code "elsewhere"} or
	 * 			{@code "nowhere"}; or {@code null} when the link is not valid.
	 */
	private static @Nullable Map<String, Object> inboxLink(@Nonnull String provider, @Nonnull InboxItem item, @Nonnull CockpitLinks links) {
		InboxLink link = item.link();
		Checked checked = links.check(link);
		// the logger strips control characters from both, so neither can forge a log line
		if (checked == null) {
			LOGGER.warn("Inbox provider {} gave item {} a link that is not to a record or a list of the user's customer; it is sent without one",
							provider, item.id());
			return null;
		}
		if (checked.access() == Access.NOWHERE) {
			LOGGER.warn("Inbox provider {} gave item {} a link that the user can open in no UX/UI; the provider should leave the item out",
							provider, item.id());
		}
		Map<String, Object> result = new LinkedHashMap<>(16);
		result.put(MODULE, checked.module());
		result.put(DOCUMENT, link.document());
		result.put("query", link.query());
		result.put(BIZ_ID, link.bizId());
		result.put("defaultQuery", checked.defaultQuery());
		result.put("href", checked.href());
		result.put(ACCESS, checked.access().toCode());
		return result;
	}

	/**
	 * Returns a checker of a request's links, for the user and the request's UX/UI.
	 *
	 * @param request	The request.
	 * @param user	The signed-in user.
	 * @return	A new checker.
	 */
	private static @Nonnull CockpitLinks links(@Nonnull HttpServletRequest request, @Nonnull User user) {
		return new CockpitLinks(user, UserAgent.getSelection(request).getUxUi().getName());
	}

	/**
	 * Adds to an answer where the user can open the records it links to (see {@link CockpitLinks#records(String, String)}):
	 * to each record that it links to or is about, a map under {@code link} or {@code about} that has a module, its
	 * {@code access}, {@code "here"}, {@code "elsewhere"} or {@code "nowhere"}, and for its {@code module} the one that it
	 * opens by, whichever was stored (an inbox item's link has both already; nowhere leaves the stored one); and
	 * to each message its {@code links}, {@code {"module", "document", "access"}}, the same, for each document that a
	 * record link in its text names, by {@code "<module>.<document>"} as the text names it, at most
	 * {@value #MAX_TEXT_LINKS} of them. The request's UX/UI is asked for only when there is such a record.
	 *
	 * @param body	The answer's body, whose record and message maps are changed.
	 * @param request	The request.
	 * @param user	The signed-in user.
	 */
	private static void putAccess(@Nonnull Object body, @Nonnull HttpServletRequest request, @Nonnull User user) {
		List<Map<String, Object>> records = new ArrayList<>();
		putLinksAndCollectRecords(body, records);
		if (records.isEmpty()) {
			return;
		}
		CockpitLinks links = links(request, user);
		for (Map<String, Object> linked : records) {
			Checked checked = links.records((String) linked.get(MODULE), (String) linked.get(DOCUMENT));
			Access access = (checked == null) ? Access.NOWHERE : checked.access();
			if ((checked != null) && (access != Access.NOWHERE)) { // nothing of a record's that the user can open nowhere
				linked.put(MODULE, checked.module());
			}
			linked.put(ACCESS, access.toCode());
		}
	}

	/**
	 * Collects the records that an answer links to (see {@link #putAccess}), adding to each message its {@code links}.
	 *
	 * @param value	The answer's body, or a value in it.
	 * @param records	The list to add the records' maps to.
	 */
	@SuppressWarnings("unchecked") // the answers' maps are Map<String, Object>
	private static void putLinksAndCollectRecords(@Nullable Object value, @Nonnull List<Map<String, Object>> records) {
		if (value instanceof List<?> list) {
			for (Object element : list) {
				putLinksAndCollectRecords(element, records);
			}
		}
		else if (value instanceof Map<?, ?> map) {
			for (Map.Entry<?, ?> entry : map.entrySet()) {
				Object entryValue = entry.getValue();
				if (isRecord(entry.getKey(), entryValue)) {
					records.add((Map<String, Object>) entryValue);
				}
				else {
					putLinksAndCollectRecords(entryValue, records);
				}
			}
			if (map.containsKey(MENTIONS)) { // a message
				Map<String, Map<String, Object>> links = textLinks((String) map.get(TEXT));
				((Map<String, Object>) map).put(LINKS, links);
				records.addAll(links.values());
			}
		}
	}

	/**
	 * Tells whether an entry of an answer is a record that it links to or is about, with no access yet.
	 *
	 * @param key	The entry's key.
	 * @param value	The entry's value.
	 * @return	{@code true} for a map under {@code link} or {@code about} with a module and no access.
	 */
	private static boolean isRecord(@Nullable Object key, @Nullable Object value) {
		return (LINK.equals(key) || ABOUT.equals(key)) &&
				(value instanceof Map<?, ?> map) && map.containsKey(MODULE) && (! map.containsKey(ACCESS));
	}

	/**
	 * Finds the documents that the record links in a message's text name, as the panel reads them (markdown.js).
	 *
	 * @param text	The text, or {@code null} for a deleted message.
	 * @return	A new map, in the text's order, of each {@code "<module>.<document>"} to a new
	 * 			{@code {"module", "document"}}; at most {@value #MAX_TEXT_LINKS}, as the text is any member's and each
	 * 			distinct name costs a check.
	 */
	private static @Nonnull Map<String, Map<String, Object>> textLinks(@Nullable String text) {
		Map<String, Map<String, Object>> result = new LinkedHashMap<>();
		if (text != null) {
			Matcher matcher = RECORD_LINK.matcher(text);
			while ((result.size() < MAX_TEXT_LINKS) && matcher.find()) {
				Map<String, Object> linked = new LinkedHashMap<>(4);
				linked.put(MODULE, matcher.group(1));
				linked.put(DOCUMENT, matcher.group(2));
				result.put(matcher.group(1) + '.' + matcher.group(2), linked);
			}
		}
		return result;
	}

	/**
	 * Answers {@code GET threads?q=&before=&beforeId=&limit=}: a page of the user's threads, most recent message first.
	 *
	 * @param request	The request.
	 * @param messages	The messaging service.
	 * @param user	The signed-in user.
	 * @return	The answer, or 400 when the page is not valid.
	 */
	private static @Nonnull Answer threads(@Nonnull HttpServletRequest request, @Nonnull CockpitMessages messages, @Nonnull User user) {
		Page page = page(request, MessageLimits.DEFAULT_PAGE_SIZE);
		if (page == null) {
			return Answer.error(HttpServletResponse.SC_BAD_REQUEST, Util.nullSafeI18n(BAD_PAGE));
		}
		// the service takes the text as typed: blank is no search
		return Answer.of(messages.threads(user, request.getParameter("q"), page.before(), page.beforeId(), page.limit()));
	}

	/**
	 * Answers {@code GET users?q=&thread=} or {@code GET users?q=&module=&document=&bizId=}: the user directory, judged
	 * against the thread or the record.
	 *
	 * @param request	The request.
	 * @param messages	The messaging service.
	 * @param user	The signed-in user.
	 * @return	The answer, or 400 for a record that is not named whole.
	 */
	private static @Nonnull Answer users(@Nonnull HttpServletRequest request, @Nonnull CockpitMessages messages, @Nonnull User user) {
		String threadId = Util.processStringValue(request.getParameter(THREAD));
		if ((threadId != null) && (! isId(threadId))) {
			return noSuchThread();
		}
		RecordReference about = null;
		if ((request.getParameter(MODULE) != null) || (request.getParameter(DOCUMENT) != null) || (request.getParameter(BIZ_ID) != null)) {
			about = reference(request);
			if (about == null) {
				return badRequest();
			}
		}
		return Answer.of(messages.users(user, request.getParameter("q"), threadId, about));
	}

	/**
	 * Reads the record a {@code GET} names in its {@code module}, {@code document} and {@code bizId} parameters.
	 *
	 * @param request	The request.
	 * @return	The record, or {@code null} when any of the three is missing or the bizId is longer than a bizId.
	 */
	private static @Nullable RecordReference reference(@Nonnull HttpServletRequest request) {
		Map<String, Object> parameters = new LinkedHashMap<>(4);
		parameters.put(MODULE, request.getParameter(MODULE));
		parameters.put(DOCUMENT, request.getParameter(DOCUMENT));
		parameters.put(BIZ_ID, request.getParameter(BIZ_ID));
		return reference(parameters);
	}

	/**
	 * Reads a record named in a body as {@code {"module", "document", "bizId"}}.
	 *
	 * @param value	The value, or {@code null}.
	 * @return	The record, or {@code null} when the value is {@code null} or is not such an object (a bizId longer than
	 * 			a bizId is refused).
	 */
	private static @Nullable RecordReference reference(@Nullable Object value) {
		if (value instanceof Map<?, ?> about) {
			String moduleName = string(about.get(MODULE));
			String documentName = string(about.get(DOCUMENT));
			String bizId = string(about.get(BIZ_ID));
			if ((moduleName != null) && (documentName != null) && (bizId != null) && isId(bizId)) {
				return new RecordReference(moduleName, documentName, bizId);
			}
		}
		return null;
	}

	/**
	 * Reads a list of ids from a body.
	 *
	 * @param value	The value, or {@code null} for none.
	 * @return	The ids, in order; empty for {@code null}; or {@code null} when the value is not a list of ids.
	 */
	private static @Nullable List<String> ids(@Nullable Object value) {
		if (value == null) {
			return List.of();
		}
		if (! (value instanceof List<?> list)) {
			return null;
		}
		List<String> result = new ArrayList<>(list.size());
		for (Object id : list) {
			if (! isId(id)) {
				return null;
			}
			result.add((String) id);
		}
		return result;
	}

	/**
	 * Tells whether a value can be the id of a thread, a message, a user or a record: 1 to {@value #BIZ_ID_LENGTH}
	 * letters, digits, {@code _} or {@code -}, so that an id is never more than a bizId and cannot forge a log line.
	 * Record bizIds follow the same rule on purpose: Skyve's bizIds are generated ids of 36 such characters.
	 *
	 * @param value	The value.
	 * @return	{@code true} when it can.
	 */
	private static boolean isId(@Nullable Object value) {
		return (value instanceof String string) && CockpitLinks.ID.matcher(string).matches();
	}

	/**
	 * Reads a message's text from a body, as typed: not trimmed, as the server stores what was typed.
	 *
	 * @param value	The value.
	 * @return	The text, or nothing when the value is not text (which the messaging service refuses as blank).
	 */
	private static @Nonnull String text(@Nullable Object value) {
		return (value instanceof String string) ? string : "";
	}

	/**
	 * Makes the answer to a request that is not valid.
	 *
	 * @return	400 {@code badRequest}.
	 */
	private static @Nonnull Answer badRequest() {
		return Answer.error(HttpServletResponse.SC_BAD_REQUEST, Util.nullSafeI18n(BAD_REQUEST));
	}

	/**
	 * Makes the answer for a thread id that cannot be one, the same as for a thread the user cannot reach.
	 *
	 * @return	404 {@code noSuchThread}.
	 */
	private static @Nonnull Answer noSuchThread() {
		return Answer.error(HttpServletResponse.SC_NOT_FOUND, Util.nullSafeI18n(CockpitMessages.NO_SUCH_THREAD));
	}

	/**
	 * Answers {@code GET reminders}: the user's reminders that have not fired, due first.
	 *
	 * @param cockpit	The cockpit service.
	 * @param user	The signed-in user.
	 * @return	The answer.
	 */
	private static @Nonnull Answer reminders(@Nonnull InternalCockpit cockpit, @Nonnull User user) {
		List<Reminder> reminders = cockpit.getUnfiredReminders(user);
		List<Object> items = new ArrayList<>(reminders.size());
		for (Reminder reminder : reminders) {
			items.add(reminder(reminder));
		}
		Map<String, Object> result = new LinkedHashMap<>(2);
		result.put(ITEMS, items);
		return Answer.ok(result);
	}

	/**
	 * Answers {@code POST reminders}: creates a reminder, or updates the user's reminder with the {@code id} given,
	 * from {@code {"id"?, "due", "text", "about": {"module", "document", "bizId", "bizKey"} | null}}. A reminder that
	 * has fired has left the list and cannot be updated, so it answers 404 as an unknown one does; "Remind me again"
	 * makes a new reminder from its notification.
	 *
	 * @param body	The request's body.
	 * @param cockpit	The cockpit service.
	 * @param user	The signed-in user.
	 * @return	The saved reminder, or 400 when the body is not valid or the user has too many reminders, or 404 when the
	 * 			user has no such reminder or it has fired.
	 */
	private static @Nonnull Answer saveReminder(@Nonnull String body, @Nonnull InternalCockpit cockpit, @Nonnull User user) {
		Map<String, Object> json = parse(body);
		if (json == null) {
			return Answer.error(HttpServletResponse.SC_BAD_REQUEST, Util.nullSafeI18n(BAD_REQUEST));
		}
		Timestamp due = due(json.get(DUE));
		String text = string(json.get("text"));
		if (text == null) {
			return Answer.error(HttpServletResponse.SC_BAD_REQUEST, Util.nullSafeI18n(NO_TEXT));
		}
		Object id = json.get("id");
		Object aboutValue = json.get(ABOUT);
		About about = about(aboutValue);
		if (((id != null) && (! isBizId(id))) ||
				((aboutValue != null) && (about == null))) {
			return Answer.error(HttpServletResponse.SC_BAD_REQUEST, Util.nullSafeI18n(BAD_REQUEST));
		}

		// everything is checked before the reminder changes, as a retrieved reminder is saved by the commit
		Reminder reminder = (id instanceof String string) ? cockpit.getReminder(user, string) : cockpit.newReminder(user);
		if ((reminder == null) || (reminder.getFiredTime() != null)) {
			return Answer.error(HttpServletResponse.SC_NOT_FOUND, Util.nullSafeI18n(NO_SUCH_REMINDER));
		}
		reminder.setDueTime(due);
		reminder.setText(text);
		if (about == null) {
			reminder.setAboutModuleName(null);
			reminder.setAboutDocumentName(null);
			reminder.setAboutBizId(null);
			reminder.setAboutBizKey(null);
		}
		else {
			reminder.setAboutModuleName(about.moduleName());
			reminder.setAboutDocumentName(about.documentName());
			reminder.setAboutBizId(about.bizId());
			reminder.setAboutBizKey(about.bizKey());
		}
		return Answer.changed(reminder(cockpit.saveReminder(user, reminder)), user);
	}

	/**
	 * The record a reminder is about, from a {@code POST reminders} body.
	 *
	 * @param moduleName	The record's module.
	 * @param documentName	The record's document.
	 * @param bizId	The record's bizId.
	 * @param bizKey	The record's bizKey as the panel had it, or {@code null}.
	 */
	private record About(@Nonnull String moduleName, @Nonnull String documentName, @Nonnull String bizId, @Nullable String bizKey) {
	}

	/**
	 * Reads the {@code about} of a {@code POST reminders} body.
	 *
	 * @param value	The value: {@code {"module", "document", "bizId", "bizKey"?}} or {@code null}.
	 * @return	The record, or {@code null} when the value is {@code null} or is not such an object (a bizId longer than
	 * 			a bizId is refused).
	 */
	private static @Nullable About about(@Nullable Object value) {
		if (value instanceof Map<?, ?> about) {
			String moduleName = string(about.get(MODULE));
			String documentName = string(about.get(DOCUMENT));
			String bizId = string(about.get(BIZ_ID));
			if ((moduleName != null) && (documentName != null) && (bizId != null) && isBizId(bizId)) {
				return new About(moduleName, documentName, bizId, string(about.get("bizKey")));
			}
		}
		return null;
	}

	/**
	 * Tells whether a request's body is JSON, by its content type (with or without parameters such as the charset).
	 *
	 * @param request	The request.
	 * @return	{@code true} for {@code application/json}.
	 */
	private static boolean isJson(@Nonnull HttpServletRequest request) {
		String contentType = request.getContentType();
		if (contentType == null) {
			return false;
		}
		int semicolon = contentType.indexOf(';');
		String mediaType = ((semicolon < 0) ? contentType : contentType.substring(0, semicolon)).trim();
		return JSON_CONTENT_TYPE.equalsIgnoreCase(mediaType);
	}

	/**
	 * Reads a {@code POST} body as UTF-8, refusing one longer than {@value #MAX_BODY_LENGTH} bytes (a cockpit body is
	 * under 3 KB). The declared length is checked first; as it can be absent or wrong, no more than one byte over the
	 * limit is read either way.
	 *
	 * @param request	The request.
	 * @return	The body, or {@code null} when it is too long.
	 * @throws IOException	when the body cannot be read.
	 */
	@SuppressWarnings("resource") // the container owns the request's input stream
	private static @Nullable String read(@Nonnull HttpServletRequest request) throws IOException {
		if (request.getContentLengthLong() > MAX_BODY_LENGTH) {
			return null;
		}
		byte[] bytes = request.getInputStream().readNBytes(MAX_BODY_LENGTH + 1);
		return (bytes.length > MAX_BODY_LENGTH) ? null : new String(bytes, StandardCharsets.UTF_8);
	}

	/**
	 * Parses a {@code POST} body as a JSON object. Class names in it are not honoured. The parser refuses a body nested
	 * deeper than {@link org.skyve.impl.util.json.JSONReader#MAX_DEPTH} as malformed, and the body's size is already
	 * bounded, which bounds the work.
	 *
	 * @param body	The body.
	 * @return	The object's properties, or {@code null} when the body is not a JSON object or is nested too deep to parse.
	 */
	private static @Nullable Map<String, Object> parse(@Nonnull String body) {
		try {
			// Typed reading ignores any "class" property, at any depth, so a body cannot name a class to load
			return JSON.unmarshall(body, Map.class);
		}
		catch (Exception e) {
			LOGGER.debug("Cockpit request body is not a JSON object", e);
			return null;
		}
	}

	/**
	 * Parses an ISO 8601 time with an offset, such as {@code 2026-11-27T09:00:00.000Z}.
	 *
	 * @param value	The value, from a body or a parameter.
	 * @return	The instant, or {@code null} when the value is not such a time.
	 */
	private static @Nullable Instant instant(@Nullable Object value) {
		if (value instanceof String string) {
			try {
				return OffsetDateTime.parse(string).toInstant();
			}
			catch (@SuppressWarnings("unused") DateTimeException e) {
				return null;
			}
		}
		return null;
	}

	/**
	 * Tells whether an instant is more than {@value #MAX_YEARS_AHEAD} years from now. The bound is relative so that no
	 * database's year limit is met in any time zone the server binds times in.
	 *
	 * @param instant	The instant.
	 * @return	{@code true} when it is too far ahead.
	 */
	private static boolean isTooFarAhead(@Nonnull Instant instant) {
		return instant.isAfter(OffsetDateTime.now(ZoneOffset.UTC).plusYears(MAX_YEARS_AHEAD).toInstant());
	}

	/**
	 * Parses the {@code before} of a page: a time from 1970 to {@value #MAX_YEARS_AHEAD} years from now.
	 *
	 * @param value	The parameter.
	 * @return	The time, or {@code null} when it is not such a time.
	 */
	private static @Nullable Timestamp time(@Nonnull String value) {
		Instant instant = instant(value);
		return ((instant == null) || instant.isBefore(Instant.EPOCH) || isTooFarAhead(instant)) ? null : new Timestamp(instant.toEpochMilli());
	}

	/**
	 * Parses a reminder's {@code due}: a time from 1970 to {@value #MAX_YEARS_AHEAD} years from now.
	 *
	 * @param value	The body's {@code due}, or {@code null} when the body has none.
	 * @return	The time.
	 * @throws ValidationException	when it is not such a time, answered 400 with its message.
	 */
	private static @Nonnull Timestamp due(@Nullable Object value) {
		Instant instant = instant(value);
		if ((instant == null) || instant.isBefore(Instant.EPOCH)) {
			throw new ValidationException(new Message(Util.nullSafeI18n(NO_DUE)));
		}
		if (isTooFarAhead(instant)) {
			throw new ValidationException(new Message(Util.nullSafeI18n(TOO_FAR_AHEAD, String.valueOf(MAX_YEARS_AHEAD))));
		}
		return new Timestamp(instant.toEpochMilli());
	}

	/**
	 * Tells whether a body value can be a bizId: text no longer than a bizId.
	 *
	 * @param value	The value.
	 * @return	{@code true} for text of at most {@value #BIZ_ID_LENGTH} characters.
	 */
	private static boolean isBizId(@Nullable Object value) {
		return (value instanceof String string) && (string.length() <= BIZ_ID_LENGTH);
	}

	/**
	 * Returns a body value as text.
	 *
	 * @param value	The value.
	 * @return	The trimmed text, or {@code null} when the value is not text or is blank.
	 */
	private static @Nullable String string(@Nullable Object value) {
		return (value instanceof String string) ? Util.processStringValue(string) : null;
	}

	/**
	 * Builds the {@code counts} shape.
	 *
	 * @param activity	The number of unread notifications that are not about messages.
	 * @param messages	The number of unread messages in the threads the user has not muted.
	 * @param inbox	The number of items waiting in the user's inbox, cached for up to a minute
	 * 				({@link InternalCockpit#countInbox(User)}).
	 * @return	{@code {"activity", "messages", "inbox"}}.
	 */
	private static @Nonnull Map<String, Object> counts(long activity, long messages, long inbox) {
		Map<String, Object> result = new LinkedHashMap<>(4);
		result.put("activity", Long.valueOf(activity));
		result.put(MESSAGES, Long.valueOf(messages));
		result.put(INBOX, Long.valueOf(inbox));
		return result;
	}

	/**
	 * Builds the {@code notification} shape.
	 *
	 * @param notification	The notification.
	 * @return	{@code {"id", "kind", "title", "text", "link", "from", "created", "read"}}, where link is a record's
	 * 			{@code {"module", "document", "bizId"}} (to which {@link #putAccess} adds its access), a thread's
	 * 			{@code {"thread"}} or {@code null}, and from is {@code {"id", "name"}} or {@code null}.
	 */
	private static @Nonnull Map<String, Object> notification(@Nonnull Notification notification) {
		Map<String, Object> link = null;
		String threadId = notification.getLinkThreadId();
		String moduleName = notification.getLinkModuleName();
		if (threadId != null) {
			link = new LinkedHashMap<>(2);
			link.put(THREAD, threadId);
		}
		else if (moduleName != null) {
			link = new LinkedHashMap<>(4);
			link.put(MODULE, moduleName);
			link.put(DOCUMENT, notification.getLinkDocumentName());
			link.put(BIZ_ID, notification.getLinkBizId());
		}
		Map<String, Object> from = null;
		String fromUserId = notification.getFromUserId();
		String fromName = notification.getFromName();
		if ((fromUserId != null) || (fromName != null)) {
			from = new LinkedHashMap<>(4);
			from.put("id", fromUserId);
			from.put("name", fromName);
		}
		Notification.Kind kind = notification.getKind();

		Map<String, Object> result = new LinkedHashMap<>(16);
		result.put("id", notification.getBizId());
		result.put("kind", (kind == null) ? null : kind.toCode());
		result.put(TITLE, notification.getTitle());
		result.put("text", notification.getText());
		result.put(LINK, link);
		result.put("from", from);
		result.put("created", CockpitResult.iso(notification.getCreatedTime()));
		result.put("read", CockpitResult.iso(notification.getReadTime()));
		return result;
	}

	/**
	 * Builds the {@code reminder} shape.
	 *
	 * @param reminder	The reminder.
	 * @return	{@code {"id", "due", "text", "about", "fired"}}, where about is
	 * 			{@code {"module", "document", "bizId", "bizKey"}} (to which {@link #putAccess} adds its access) or
	 * 			{@code null}.
	 */
	private static @Nonnull Map<String, Object> reminder(@Nonnull Reminder reminder) {
		Map<String, Object> about = null;
		String moduleName = reminder.getAboutModuleName();
		if (moduleName != null) {
			about = new LinkedHashMap<>(8);
			about.put(MODULE, moduleName);
			about.put(DOCUMENT, reminder.getAboutDocumentName());
			about.put(BIZ_ID, reminder.getAboutBizId());
			about.put("bizKey", reminder.getAboutBizKey());
		}

		Map<String, Object> result = new LinkedHashMap<>(8);
		result.put("id", reminder.getBizId());
		result.put("due", CockpitResult.iso(reminder.getDueTime()));
		result.put("text", reminder.getText());
		result.put(ABOUT, about);
		result.put("fired", CockpitResult.iso(reminder.getFiredTime()));
		return result;
	}

	/**
	 * Returns a message in the session user's language, for an answer given before, or instead of, establishing the
	 * request's user (as {@link Util#nullSafeI18n(String, java.util.Locale, String...)} gives it: in English with no session user, or
	 * one with no locale).
	 *
	 * @param request	The request.
	 * @param key	The message's i18n key.
	 * @return	The message.
	 */
	private static @Nonnull String sessionText(@Nonnull HttpServletRequest request, @Nonnull String key) {
		HttpSession session = request.getSession(false);
		Object user = (session == null) ? null : session.getAttribute(WebContext.USER_SESSION_ATTRIBUTE_NAME);
		return Util.nullSafeI18n(key, (user instanceof User u) ? u.getLocale() : null);
	}

	/**
	 * Joins a validation failure's messages, which are written for the user, as plain text: the panel shows the error
	 * as text, and a message is markup (see {@link OWASP#messageText(String)}).
	 *
	 * @param e	The failure.
	 * @return	The messages' text.
	 */
	private static @Nonnull String messageText(@Nonnull ValidationException e) {
		StringBuilder result = new StringBuilder(128);
		for (Message message : e.getMessages()) {
			if (! result.isEmpty()) {
				result.append(' ');
			}
			result.append(OWASP.messageText(message.getText()));
		}
		return result.toString();
	}

	/**
	 * Answers 409 for an optimistic lock failure or a unique constraint violation: what the request changed was changed
	 * meanwhile, by the reminder job (which fires and purges), another tab, or another user's request that made the
	 * same thread or membership. The answer is the cockpit's own message, as the panel shows it as it is.
	 *
	 * @param e	The failure.
	 * @return	The answer.
	 */
	private static @Nonnull Answer changedMeanwhile(@Nonnull DomainException e) {
		LOGGER.debug("Cockpit request refused as what it changed was changed meanwhile", e);
		return Answer.error(HttpServletResponse.SC_CONFLICT, Util.nullSafeI18n(CHANGED));
	}

	/**
	 * Logs an unexpected failure and answers 500 with a support reference only.
	 *
	 * @param t	The failure.
	 * @return	The answer.
	 */
	private static @Nonnull Answer unexpected(@Nonnull Throwable t) {
		String reference = WebErrorUtil.logUnexpectedAndGetReference(LOGGER, "Cockpit request failed", t);
		return Answer.error(HttpServletResponse.SC_INTERNAL_SERVER_ERROR, WebErrorUtil.genericMessage(reference));
	}

	/**
	 * Writes an answer as JSON.
	 *
	 * @param response	The response.
	 * @param answer	The answer.
	 * @throws IOException	when it cannot be written.
	 */
	private static void write(@Nonnull HttpServletResponse response, @Nonnull Answer answer) throws IOException {
		response.setStatus(answer.status());
		response.setContentType(JSON_CONTENT_TYPE);
		response.setCharacterEncoding(StandardCharsets.UTF_8.name());
		try (PrintWriter writer = response.getWriter()) {
			writer.write(JSON.marshall(answer.body()));
			writer.flush();
		}
	}
}
