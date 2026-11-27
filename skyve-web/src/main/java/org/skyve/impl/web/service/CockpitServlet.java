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

import org.skyve.EXT;
import org.skyve.cockpit.Cockpit;
import org.skyve.domain.app.admin.Notification;
import org.skyve.domain.app.admin.Reminder;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.OptimisticLockException;
import org.skyve.domain.messages.SessionEndedException;
import org.skyve.domain.messages.ValidationException;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.cache.StateUtil;
import org.skyve.impl.cockpit.CockpitStaticSingleton;
import org.skyve.impl.cockpit.InternalCockpit;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.persistence.AbstractPersistence;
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
 * The cockpit panel's server: counts, notifications and reminders as JSON, at {@code /cockpit/*}.
 *
 * <p>Calls, chosen by the method and the path after {@code /cockpit/}:
 * {@code GET counts}, {@code GET notifications?before=&beforeId=&limit=}, {@code GET reminders},
 * {@code POST notifications/read}, {@code POST notifications/{id}/read}, {@code POST notifications/{id}/remind},
 * {@code POST reminders} and {@code POST reminders/{id}/delete}. Every answer is JSON; a failure is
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
 * <p>Each request begins and commits its own transaction, and a request that changed something pushes
 * {@link Cockpit#ACTIVITY} to the user after the commit returns, so that the user's other tabs refresh; a request
 * that fails or is refused is rolled back and pushes nothing. Declared in {@code web.xml}: commenting it out there
 * removes the endpoint.
 */
public class CockpitServlet extends HttpServlet {
	private static final long serialVersionUID = 4373090052396101571L;

	private static final Logger LOGGER = SkyveLoggerFactory.getLogger(CockpitServlet.class);

	private static final String GET = "GET";
	private static final String POST = "POST";
	private static final String JSON_CONTENT_TYPE = "application/json";
	/** The header that carries the session's CSRF token, in every response and back in every {@code POST}. */
	private static final String CSRF_TOKEN_HEADER = "X-CSRF-TOKEN";
	private static final String NOTIFICATIONS = "notifications";
	private static final String REMINDERS = "reminders";
	private static final String READ = "read";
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

	/** The page size when a {@code GET notifications} gives no limit. */
	private static final int DEFAULT_LIMIT = 20;
	/** The largest page a {@code GET notifications} can ask for. */
	private static final int MAX_LIMIT = 100;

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

	/**
	 * An answer to a request.
	 *
	 * @param status	The HTTP status.
	 * @param body	The JSON body, as maps, lists and values.
	 * @param push	Whether the request changed something, so {@link Cockpit#ACTIVITY} is pushed after its commit.
	 */
	private record Answer(int status, @Nonnull Object body, boolean push) {
		/**
		 * Creates a 200 answer that pushes nothing.
		 *
		 * @param body	The JSON body.
		 * @return	The answer.
		 */
		static @Nonnull Answer ok(@Nonnull Object body) {
			return new Answer(HttpServletResponse.SC_OK, body, false);
		}

		/**
		 * Creates a 200 answer to a request that changed something.
		 *
		 * @param body	The JSON body.
		 * @return	The answer.
		 */
		static @Nonnull Answer changed(@Nonnull Object body) {
			return new Answer(HttpServletResponse.SC_OK, body, true);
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
			return new Answer(status, body, false);
		}
	}

	/**
	 * Answers a {@code GET} or {@code POST}; any other method answers 405.
	 *
	 * <p>A {@code POST} is refused (403) before anything else unless its {@code X-CSRF-TOKEN} header is the session's
	 * per-session CSRF token ({@link StateUtil#checkSessionToken(HttpSession, String)}); the user is not signed out.
	 * Every response to a request with a session carries that token in its {@code X-CSRF-TOKEN} header, issuing it
	 * the first time, for the panel to send back. No response may be cached.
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
		Answer answer;
		if (post && (! StateUtil.checkSessionToken(request.getSession(false), request.getHeader(CSRF_TOKEN_HEADER)))) {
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
		// after the request, as signing in from the principal can make the session
		StateUtil.setCsrfTokenHeader(request, response);
		// never cached: per-user data and the session's token
		response.addHeader("Cache-control", "private,no-cache,no-store");
		write(response, answer);
	}

	/**
	 * Answers a request in a transaction of its own, pushing {@link Cockpit#ACTIVITY} to the user on the line after
	 * the commit when the request changed something. A refused or failed request is rolled back and pushes nothing.
	 *
	 * <p>A {@link ValidationException} answers 400 with its messages; an {@link OptimisticLockException}, when the
	 * reminder job fired or purged what the request changed, answers 409; anything else 500 with a support reference.
	 * A throwable that none of those catch (an {@link Error}) rolls back too, before it propagates.
	 *
	 * <p>A request without a principal, or from the customer's public user, is refused before the transaction
	 * begins: the public-user check queries on a connection of its own, and the transaction holds one, so asking
	 * inside it would hold one connection while waiting for another, for every request. A session user who is the
	 * principal's and cannot use the cockpit is refused before that query, so it runs only for a request that could
	 * reach the cockpit (or whose user is not yet in the session).
	 *
	 * @param request	The request.
	 * @param post	Whether it is a {@code POST}.
	 * @return	The answer.
	 */
	private static @Nonnull Answer process(@Nonnull HttpServletRequest request, boolean post) {
		Principal principal = request.getUserPrincipal();
		if ((principal == null) || mayNotUseCockpit(request, principal)) {
			return Answer.error(HttpServletResponse.SC_FORBIDDEN, sessionText(request, REFUSED));
		}
		AbstractPersistence persistence = AbstractPersistence.get();
		User user = null;
		Answer result;
		boolean completed = false;
		try {
			persistence.begin();
			user = cockpitUser(request, principal);
			result = (user == null) ? Answer.error(HttpServletResponse.SC_FORBIDDEN, sessionText(request, REFUSED)) : answer(request, user, post);
			if (result.status() >= HttpServletResponse.SC_BAD_REQUEST) {
				// a refused call changes nothing, even a reminder retrieved before the refusal
				persistence.rollback();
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
		catch (OptimisticLockException e) {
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
		if (result.push() && (user != null)) {
			EXT.push(new PushMessage().cockpit(Cockpit.ACTIVITY).user(user));
		}
		return result;
	}

	/**
	 * Returns the signed-in user, if they may use the cockpit.
	 *
	 * <p>The principal is required (checked by the caller): without one, {@link WebUtil#processUserPrincipalForRequest}
	 * answers the session's user, which is the public user after any public page, and the security configuration lets
	 * any {@code GET} through.
	 *
	 * @param request	The request.
	 * @param principal	The request's principal.
	 * @return	The user, set on the thread's persistence, or {@code null} when the request is refused.
	 */
	private static @Nullable User cockpitUser(@Nonnull HttpServletRequest request, @Nonnull Principal principal) {
		User user = WebUtil.processUserPrincipalForRequest(request, principal.getName());
		if ((user == null) || (! user.canUseCockpit())) {
			return null;
		}
		return user;
	}

	/**
	 * Tells, before the request's transaction begins, whether a principal's user may not use the cockpit: the session
	 * already holds that user and they cannot, or the principal names its customer's public user (whom anyone can sign
	 * in as with its credentials). The principal's customer and user names are those
	 * {@link WebUtil#processUserPrincipalForRequest} establishes the request's user by.
	 *
	 * <p>Cost: the public-user check is a query on a connection of its own, made only when the session's user does not
	 * already settle it.
	 *
	 * @param request	The request.
	 * @param principal	The request's principal.
	 * @return	{@code true} when the request is to be refused.
	 */
	private static boolean mayNotUseCockpit(@Nonnull HttpServletRequest request, @Nonnull Principal principal) {
		UserImpl named = ProvidedRepositoryFactory.setCustomerAndUserFromPrincipal(principal.getName());
		if (named == null) {
			return true;
		}
		HttpSession session = request.getSession(false);
		Object sessionUser = (session == null) ? null : session.getAttribute(WebContext.USER_SESSION_ATTRIBUTE_NAME);
		if ((sessionUser instanceof User known) &&
				Objects.equals(known.getCustomerName(), named.getCustomerName()) &&
				Objects.equals(known.getName(), named.getName()) &&
				(! known.canUseCockpit())) {
			return true;
		}
		return ProvidedRepositoryFactory.isPublicUser(named, ProvidedRepositoryFactory.getNullSafe());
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
		if (path.length == 1) {
			switch (path[0]) {
				case "counts":
					return Answer.ok(counts(cockpit.countUnreadNotifications(user)));
				case NOTIFICATIONS:
					return notifications(request, cockpit, user);
				case REMINDERS:
					return reminders(cockpit, user);
				default:
					break;
			}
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
			return Answer.changed(Map.of());
		}
		if ((path.length == 3) && NOTIFICATIONS.equals(path[0]) && READ.equals(path[2])) {
			return cockpit.markNotificationRead(user, path[1]) ?
					Answer.changed(Map.of()) :
					Answer.error(HttpServletResponse.SC_NOT_FOUND, Util.nullSafeI18n(NO_SUCH_NOTIFICATION));
		}
		if ((path.length == 3) && NOTIFICATIONS.equals(path[0]) && "remind".equals(path[2])) {
			return remindAgain(body, cockpit, user, path[1]);
		}
		if ((path.length == 1) && REMINDERS.equals(path[0])) {
			return saveReminder(body, cockpit, user);
		}
		if ((path.length == 3) && REMINDERS.equals(path[0]) && "delete".equals(path[2])) {
			return cockpit.deleteReminder(user, path[1]) ?
					Answer.changed(Map.of()) :
					Answer.error(HttpServletResponse.SC_NOT_FOUND, Util.nullSafeI18n(NO_SUCH_REMINDER));
		}
		return Answer.error(HttpServletResponse.SC_NOT_FOUND, Util.nullSafeI18n(NO_SUCH_CALL));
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
				Answer.changed(reminder(reminder));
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
		String beforeParameter = Util.processStringValue(request.getParameter("before"));
		Timestamp before = (beforeParameter == null) ? null : time(beforeParameter);
		String beforeId = Util.processStringValue(request.getParameter("beforeId"));
		String limitParameter = Util.processStringValue(request.getParameter("limit"));
		int limit = DEFAULT_LIMIT;
		if (limitParameter != null) {
			try {
				limit = Math.min(Integer.parseInt(limitParameter), MAX_LIMIT);
			}
			catch (@SuppressWarnings("unused") NumberFormatException e) {
				limit = 0;
			}
		}
		if (((beforeParameter != null) && (before == null)) ||
				((beforeParameter == null) != (beforeId == null)) ||
				((beforeId != null) && (! isBizId(beforeId))) ||
				(limit < 1)) {
			return Answer.error(HttpServletResponse.SC_BAD_REQUEST, Util.nullSafeI18n(BAD_PAGE));
		}

		// one more than the page tells whether there are more
		List<Notification> notifications = cockpit.getNotifications(user, before, beforeId, limit + 1);
		int size = Math.min(notifications.size(), limit);
		List<Object> items = new ArrayList<>(size);
		for (int i = 0; i < size; i++) {
			items.add(notification(notifications.get(i)));
		}
		Map<String, Object> result = new LinkedHashMap<>(4);
		result.put("items", items);
		result.put("more", Boolean.valueOf(notifications.size() > limit));
		return Answer.ok(result);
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
		result.put("items", items);
		return Answer.ok(result);
	}

	/**
	 * Answers {@code POST reminders}: creates a reminder, or updates the user's reminder with the {@code id} given,
	 * from {@code {"id"?, "due", "text", "about": {"module", "document", "bizId", "bizKey"} | null}}. A reminder that
	 * has fired has left the list and cannot be updated, so it answers 404 as an unknown one does; "Remind me again"
	 * makes a new reminder from its notification (plan decision 64).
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
		Object aboutValue = json.get("about");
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
		return Answer.changed(reminder(cockpit.saveReminder(user, reminder)));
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
	 * Formats a time as ISO 8601 in UTC, as {@link Instant#toString()} does.
	 *
	 * @param time	The time.
	 * @return	The formatted time, or {@code null} for {@code null}.
	 */
	private static @Nullable String iso(@Nullable Timestamp time) {
		return (time == null) ? null : time.toInstant().toString();
	}

	/**
	 * Builds the {@code counts} shape. Messages and inbox come in later phases, so they are 0.
	 *
	 * @param activity	The number of unread notifications.
	 * @return	{@code {"activity", "messages", "inbox"}}.
	 */
	private static @Nonnull Map<String, Object> counts(long activity) {
		Map<String, Object> result = new LinkedHashMap<>(4);
		result.put("activity", Long.valueOf(activity));
		result.put("messages", Integer.valueOf(0));
		result.put("inbox", Integer.valueOf(0));
		return result;
	}

	/**
	 * Builds the {@code notification} shape.
	 *
	 * @param notification	The notification.
	 * @return	{@code {"id", "kind", "title", "text", "link", "from", "created", "read"}}, where link is a record's
	 * 			{@code {"module", "document", "bizId"}}, a thread's {@code {"thread"}} or {@code null}, and from is
	 * 			{@code {"id", "name"}} or {@code null}.
	 */
	private static @Nonnull Map<String, Object> notification(@Nonnull Notification notification) {
		Map<String, Object> link = null;
		String threadId = notification.getLinkThreadId();
		String moduleName = notification.getLinkModuleName();
		if (threadId != null) {
			link = new LinkedHashMap<>(2);
			link.put("thread", threadId);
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
		result.put("title", notification.getTitle());
		result.put("text", notification.getText());
		result.put("link", link);
		result.put("from", from);
		result.put("created", iso(notification.getCreatedTime()));
		result.put("read", iso(notification.getReadTime()));
		return result;
	}

	/**
	 * Builds the {@code reminder} shape.
	 *
	 * @param reminder	The reminder.
	 * @return	{@code {"id", "due", "text", "about", "fired"}}, where about is
	 * 			{@code {"module", "document", "bizId", "bizKey"}} or {@code null}.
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
		result.put("due", iso(reminder.getDueTime()));
		result.put("text", reminder.getText());
		result.put("about", about);
		result.put("fired", iso(reminder.getFiredTime()));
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
	 * Answers 409 for an optimistic lock failure: what the request changed was changed meanwhile, by the reminder job
	 * (which fires and purges) or another tab. The answer is the cockpit's own message, as the panel shows it as it is.
	 *
	 * @param e	The failure.
	 * @return	The answer.
	 */
	private static @Nonnull Answer changedMeanwhile(@Nonnull OptimisticLockException e) {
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
