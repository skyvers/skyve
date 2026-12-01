package util;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.mockito.ArgumentMatchers.anyInt;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.io.IOException;
import java.io.PrintWriter;
import java.io.StringWriter;
import java.net.URLEncoder;
import java.nio.charset.StandardCharsets;
import java.security.Principal;
import java.time.Instant;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.UUID;
import java.util.concurrent.TimeUnit;
import java.util.function.BiFunction;
import java.util.function.ToLongFunction;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.cockpit.InboxItem;
import org.skyve.cockpit.InboxLink;
import org.skyve.cockpit.InboxPage;
import org.skyve.cockpit.InboxProvider;
import org.skyve.dataaccess.sql.SQLDataAccess;
import org.skyve.domain.Bean;
import org.skyve.domain.PersistentBean;
import org.skyve.domain.app.AppConstants;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.cache.StateUtil;
import org.skyve.impl.cockpit.CockpitStaticSingleton;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.user.RoleImpl;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.AbstractWebContext;
import org.skyve.impl.web.service.CockpitServlet;
import org.skyve.metadata.module.Module.DocumentRef;
import org.skyve.metadata.user.User;
import org.skyve.persistence.DocumentQuery;
import org.skyve.persistence.DocumentQuery.AggregateFunction;
import org.skyve.persistence.Persistence;
import org.skyve.util.DataBuilder;
import org.skyve.util.JSON;
import org.skyve.util.PushMessage;
import org.skyve.util.PushMessage.PushMessageReceiver;
import org.skyve.util.test.SkyveFixture.FixtureType;
import org.skyve.web.WebContext;

import jakarta.servlet.ServletException;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpServletResponse;
import jakarta.servlet.http.HttpSession;
import modules.admin.Configuration.ConfigurationExtension;
import modules.admin.Startup.StartupBizlet;
import modules.admin.User.UserExtension;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.Tag;
import modules.admin.domain.UserRole;

/**
 * The base of the tests that drive Skyve's real {@link CockpitServlet} over H2, as the cockpit's panel does: it turns
 * the cockpit on for the harness customer for each test (the H2 customers list no {@code <cockpitRoles>}), and sends
 * requests from mocked servlet requests whose session holds the user and the session's CSRF token, recording what the
 * servlet answers and what it pushes. Commits, so each test ends by truncating.
 *
 * <p>{@link #everyCall(String, String)} lists the notification and reminder calls, {@link #everyMessageCall(String,
 * String)} the messages' calls, each with a body for a {@code POST}, and {@link #everyInboxCall(String)} the calls that
 * reach the inbox's providers. {@link Counting} is the inbox tests' provider.
 */
@SuppressWarnings({"java:S5960", "java:S1192"}) // assertions and repeated JSON keys are test-only
public abstract class AbstractCockpitServletH2Test extends AbstractH2TestTruncate {
	/** The feature role the harness lists in {@code <cockpitRoles>}. */
	protected static final String COCKPIT_ROLE = "admin.BasicUser";
	/** The content type of a JSON body. */
	protected static final String JSON_TYPE = "application/json";

	/** The harness's super user, the thread persistence's user between requests. */
	protected User superUser;
	/** The harness customer's cockpit roles, which the test may change. */
	protected Set<String> cockpitRoles;
	private boolean addedCockpitRole;
	private boolean accessControl;

	/**
	 * Turns the cockpit on for the harness customer and forgets every push receiver.
	 */
	@BeforeEach
	void switchTheCockpitOnForTheHarness() {
		superUser = CORE.getPersistence().getUser();
		cockpitRoles = ((CustomerImpl) superUser.getCustomer()).getCockpitRoles();
		addedCockpitRole = cockpitRoles.add(COCKPIT_ROLE);
		PushMessage.RECEIVERS.clear();
		accessControl = UtilImpl.ACCESS_CONTROL;
	}

	/**
	 * Turns the cockpit off again, restores access control, the cockpit service and the thread's persistence.
	 */
	@AfterEach
	void switchTheCockpitOffForTheHarness() {
		if (addedCockpitRole) {
			cockpitRoles.remove(COCKPIT_ROLE);
		}
		UtilImpl.ACCESS_CONTROL = accessControl;
		CockpitStaticSingleton.setDefault();
		PushMessage.RECEIVERS.clear();
		reopen();
	}

	/** A call, with the body a POST sends. */
	protected record Call(String method, String path, String body) {
		// a value
	}

	/**
	 * Every notification and reminder call the servlet answers, with ids in the paths.
	 */
	protected static List<Call> everyCall(String notificationId, String reminderId) {
		String due = "{\"due\":\"" + iso(minutesAgo(-60)) + "\",\"text\":\"t\",\"about\":null}";
		return List.of(new Call("GET", "/counts", null),
						new Call("GET", "/notifications", null),
						new Call("GET", "/reminders", null),
						new Call("POST", "/notifications/read", "{}"),
						new Call("POST", "/notifications/" + notificationId + "/read", "{}"),
						new Call("POST", "/notifications/" + notificationId + "/remind", due),
						new Call("POST", "/reminders", due),
						new Call("POST", "/reminders/" + reminderId + "/delete", "{}"));
	}

	/**
	 * Every messages call the servlet answers, with a thread's and a message's ids in the paths and bodies, and a
	 * valid body for each {@code POST}.
	 */
	protected static List<Call> everyMessageCall(String threadId, String messageId) {
		String other = UUID.randomUUID().toString();
		return List.of(new Call("GET", "/threads", null),
						new Call("GET", "/threads/record?module=admin&document=Contact&bizId=" + other, null),
						new Call("GET", "/threads/" + threadId, null),
						new Call("GET", "/threads/" + threadId + "/messages", null),
						new Call("GET", "/threads/" + threadId + "/members", null),
						new Call("GET", "/users?q=a&thread=" + threadId, null),
						new Call("GET", "/preferences", null),
						new Call("POST", "/threads", "{\"kind\":\"channel\",\"title\":\"Team\",\"members\":[]}"),
						new Call("POST", "/threads/" + threadId + "/read", "{}"),
						new Call("POST", "/threads/" + threadId + "/settings", "{\"muted\":true}"),
						new Call("POST", "/threads/" + threadId + "/join", "{}"),
						new Call("POST", "/threads/" + threadId + "/leave", "{}"),
						new Call("POST", "/threads/" + threadId + "/members", "{\"add\":[],\"remove\":[]}"),
						new Call("POST", "/threads/" + threadId + "/owner", "{\"user\":\"" + other + "\"}"),
						new Call("POST", "/messages", "{\"thread\":\"" + threadId + "\",\"about\":null,\"text\":\"Hi\",\"mentions\":[],\"link\":null}"),
						new Call("POST", "/messages/" + messageId + "/edit", "{\"text\":\"Again\"}"),
						new Call("POST", "/messages/" + messageId + "/delete", "{}"),
						new Call("POST", "/preferences", "{\"digest\":false}"));
	}

	/**
	 * Every call that reaches the inbox's providers: the counts, the groups and a provider's items.
	 */
	protected static List<Call> everyInboxCall(String provider) {
		return List.of(new Call("GET", "/counts", null),
						new Call("GET", "/inbox", null),
						new Call("GET", "/inbox/items?provider=" + URLEncoder.encode(provider, StandardCharsets.UTF_8), null));
	}

	/**
	 * Asserts the servlet's refusal of a user who cannot use the cockpit.
	 */
	protected static void assertRefused(Answer answer, String message) {
		assertEquals(403, answer.status, message);
		assertEquals("{\"error\":\"You cannot use the cockpit.\"}", answer.body, message);
	}

	/**
	 * Reads an answer's body as a JSON object.
	 */
	protected static Map<String, Object> json(Answer answer) throws Exception {
		return JSON.unmarshall(answer.body, Map.class);
	}

	/**
	 * Reads the {@code items} of a 200 answer.
	 */
	@SuppressWarnings("unchecked")
	protected static List<Map<String, Object>> items(Answer answer) throws Exception {
		assertEquals(200, answer.status, answer.body);
		return (List<Map<String, Object>>) json(answer).get("items");
	}

	/**
	 * Returns the {@code id} of each item.
	 */
	protected static List<Object> ids(List<Map<String, Object>> items) {
		List<Object> result = new ArrayList<>(items.size());
		for (Map<String, Object> item : items) {
			result.add(item.get("id"));
		}
		return result;
	}

	/**
	 * Formats a time as the servlet does.
	 */
	protected static String iso(Timestamp time) {
		return Instant.ofEpochMilli(time.getTime()).toString();
	}

	/**
	 * Returns the time some minutes ago, or ahead for a negative number.
	 */
	protected static Timestamp minutesAgo(long minutes) {
		return new Timestamp(System.currentTimeMillis() - TimeUnit.MINUTES.toMillis(minutes));
	}

	/**
	 * Saves and commits a bean in the thread's persistence, so that the servlet's requests see it as committed.
	 */
	protected static <T extends PersistentBean> T commit(T bean) {
		Persistence p = CORE.getPersistence();
		T result = p.save(bean);
		p.commit(false);
		p.evictAllCached();
		p.begin();
		return result;
	}

	/**
	 * Makes a user of this name the customer's public user, committed so that the repository's own connection sees it.
	 */
	protected static void makePublicUser(String userName) {
		UserExtension publicUser = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.USER);
		publicUser.setUserName(userName);
		publicUser = CORE.getPersistence().save(publicUser);
		ConfigurationExtension configuration = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.CONFIGURATION);
		configuration.getStartup().setMapLayer(StartupBizlet.MAP_LAYER_GMAP);
		configuration.getStartup().setMailPort(Integer.valueOf(25));
		configuration.setPublicUser(publicUser);
		commit(configuration);
	}

	/**
	 * Saves and commits a security user with the user's id and name and a cockpit role, so that the servlet can
	 * establish them from their principal.
	 */
	protected static void persist(UserImpl user) {
		UserExtension result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.USER);
		result.setBizId(user.getId());
		result.setUserName(user.getName());
		result.setInactive(Boolean.FALSE);
		result.setDataGroup(null);
		result.getGroups().clear();
		result.getRoles().clear();
		UserRole role = UserRole.newInstance();
		role.setRoleName(COCKPIT_ROLE);
		result.addRolesElement(role);
		commit(result);
	}

	/**
	 * Re-establishes the thread's persistence as the super user, after a request committed and removed it.
	 */
	protected void reopen() {
		AbstractPersistence persistence = AbstractPersistence.get();
		persistence.setUser(superUser);
		persistence.begin();
	}

	/**
	 * Makes a user of the harness customer, in memory only, with a contact name of their name and " Contact".
	 */
	protected UserImpl user(String name, String dataGroupId, boolean cockpitRole) {
		UserImpl result = new UserImpl();
		result.setCustomerName(CUSTOMER);
		result.setName(name);
		result.setId(UUID.randomUUID().toString());
		result.setContactName(name + " Contact");
		result.setDataGroupId(dataGroupId);
		if (cockpitRole) {
			result.addRole((RoleImpl) Objects.requireNonNull(superUser.getCustomer().getModule(AppConstants.ADMIN_MODULE_NAME).getRole("BasicUser")));
		}
		return result;
	}

	/**
	 * Gives a user of the harness customer an admin role and the menus of their roles, which their accesses come from.
	 */
	protected void give(UserImpl user, String adminRoleName) {
		user.addRole((RoleImpl) Objects.requireNonNull(superUser.getCustomer().getModule(AppConstants.ADMIN_MODULE_NAME).getRole(adminRoleName)));
		Objects.requireNonNull(ProvidedRepositoryFactory.get()).resetMenus(user);
	}

	/** Something a test does, which may throw. */
	@FunctionalInterface
	protected interface Doing {
		/** Does it. */
		void run() throws Exception;
	}

	/**
	 * Does something while the kitchen sink references a document of admin's, as whosin references admin's Contact: no
	 * harness module references another's document.
	 */
	protected void reference(String adminDocument, Doing doing) throws Exception {
		Map<String, DocumentRef> refs = superUser.getCustomer().getModule("kitchensink").getDocumentRefs();
		assertNull(refs.get(adminDocument), "the kitchen sink has none of its own");
		DocumentRef ref = new DocumentRef();
		ref.setOwningModuleName(AppConstants.ADMIN_MODULE_NAME);
		ref.setReferencedModuleName(AppConstants.ADMIN_MODULE_NAME);
		refs.put(adminDocument, ref);
		try {
			doing.run();
		}
		finally {
			refs.remove(adminDocument);
		}
	}

	/**
	 * Makes an inbox provider that counts as told and has no items.
	 */
	protected static Counting provider(String name, ToLongFunction<User> count) {
		return provider(name, count, (u, page) -> List.of());
	}

	/**
	 * Makes an inbox provider that counts and lists as told.
	 */
	protected static Counting provider(String name, ToLongFunction<User> count, BiFunction<User, InboxPage, List<InboxItem>> items) {
		return new Counting(name, count, items);
	}

	/**
	 * Makes inbox items numbered from one index to before another, each linking to a contact.
	 */
	protected static List<InboxItem> items(int from, int to) {
		List<InboxItem> result = new ArrayList<>(to - from);
		for (int i = from; i < to; i++) {
			result.add(new InboxItem("item" + i, "Item " + i, null, null, InboxLink.edit("admin", "Contact", "contact" + i)));
		}
		return result;
	}

	/**
	 * Commits a tag of the user's, which only its owner reads (BasicUser has Tag in user scope).
	 */
	protected static Tag tag(UserImpl owner) {
		Tag result = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.TAG);
		result.setName("Tag " + UUID.randomUUID());
		result.setBizUserId(owner.getId());
		return commit(result);
	}

	/**
	 * Counts the tags the thread persistence's user can see, as an inbox provider with a document query would.
	 */
	protected static long tags() {
		DocumentQuery query = CORE.getPersistence().newDocumentQuery(AdminDocument.TAG);
		query.addAggregateProjection(AggregateFunction.Count, Bean.DOCUMENT_ID, "tags");
		Number result = query.scalarResult(Number.class);
		return (result == null) ? 0L : result.longValue();
	}

	/**
	 * An inbox provider of the tests, which counts and lists as it is told and counts its calls.
	 */
	@SuppressWarnings("java:S1104") // the tests read what it recorded
	protected static final class Counting implements InboxProvider {
		private final String name;
		private final ToLongFunction<User> count;
		private final BiFunction<User, InboxPage, List<InboxItem>> items;
		/** How many times it was counted. */
		public int counts;
		/** How many times it was asked for items. */
		public int lists;
		/** The user it was last asked for items for. */
		public User lastUser;
		/** The page it was last asked for. */
		public InboxPage lastPage;

		private Counting(String name, ToLongFunction<User> count, BiFunction<User, InboxPage, List<InboxItem>> items) {
			this.name = name;
			this.count = count;
			this.items = items;
		}

		@Override
		public String name() {
			return name;
		}

		@Override
		public long count(User user) {
			counts++;
			return count.applyAsLong(user);
		}

		@Override
		public List<InboxItem> items(User user, InboxPage page) {
			lists++;
			lastUser = user;
			lastPage = page;
			return items.apply(user, page);
		}
	}

	/**
	 * Adds a push receiver for a user, which counts the user's unread notifications as another transaction sees them
	 * when a push arrives.
	 */
	protected static Receiver receiver(User user) {
		return receiver(user, "select count(*) from ADM_Notification where recipientUserId = :userId and readTime is null");
	}

	/**
	 * Adds a push receiver for a user, which runs a count, whose only parameter is {@code :userId}, on a connection of
	 * its own when a push arrives.
	 */
	protected static Receiver receiver(User user, String countSql) {
		Receiver result = new Receiver(user.getId(), countSql);
		PushMessage.RECEIVERS.add(result);
		return result;
	}

	/**
	 * A push receiver that records each message and, when it arrives, a count as another transaction sees it, which
	 * shows whether the push came after the commit.
	 */
	@SuppressWarnings("java:S1104") // the test reads what it recorded
	protected static final class Receiver implements PushMessageReceiver {
		private final String userId;
		private final String countSql;
		/** The messages received. */
		public final List<PushMessage> messages = new ArrayList<>();
		/** The count, by another transaction, when each message arrived. */
		public final List<Long> seenByAnotherTransaction = new ArrayList<>();

		private Receiver(String userId, String countSql) {
			this.userId = userId;
			this.countSql = countSql;
		}

		@Override
		public String forUserId() {
			return userId;
		}

		@Override
		public void sendMessage(PushMessage message) {
			messages.add(message);
			// a connection of its own sees only what was committed
			try (SQLDataAccess sql = EXT.newSQLDataAccess()) {
				Number count = sql.newSQL(countSql).putParameter("userId", userId, false).scalarResult(Number.class);
				seenByAnotherTransaction.add(Long.valueOf((count == null) ? 0L : count.longValue()));
			}
			catch (Exception e) {
				throw new IllegalStateException(e);
			}
		}
	}

	/** A request body, as the container would give it: the bytes of its text in UTF-8. */
	private static final class Body extends jakarta.servlet.ServletInputStream {
		private final java.io.ByteArrayInputStream bytes;

		private Body(String text) {
			bytes = new java.io.ByteArrayInputStream(text.getBytes(java.nio.charset.StandardCharsets.UTF_8));
		}

		@Override
		public int read() {
			return bytes.read();
		}

		@Override
		public int read(byte[] buffer, int offset, int length) {
			return bytes.read(buffer, offset, length);
		}

		@Override
		public boolean isFinished() {
			return bytes.available() == 0;
		}

		@Override
		public boolean isReady() {
			return true;
		}

		@Override
		public void setReadListener(jakarta.servlet.ReadListener listener) {
			// reads never block
		}
	}

	/** What the servlet answered. */
	@SuppressWarnings("java:S1104") // the test reads what the servlet answered
	protected static final class Answer {
		/** The status. */
		public int status = 200;
		/** The content type. */
		public String contentType;
		/** The headers set. */
		public final Map<String, String> headers = new HashMap<>();
		/** The body. */
		public String body;
		/** The session's CSRF token, which the response should carry; null when the request had no session. */
		public String sessionToken;
		/** The mocked request, to verify what the servlet asked of it. */
		public HttpServletRequest request;
	}

	/**
	 * A request to the real servlet, from a mocked request whose session holds the user.
	 */
	protected final class Request {
		private final String method;
		private final String path;
		private final Map<String, String> parameters = new HashMap<>();
		private User user;
		private boolean principal;
		/** Whether the principal has no name. */
		private boolean principalWithoutName;
		/** Whether the session holds otherUser rather than the request's user. */
		private boolean otherSessionUser;
		private User otherUser;
		private boolean registered = true;
		private boolean hasSession = true;
		private boolean newSession;
		private String uxui;
		private long contentLength = -1L;
		private String charset;
		/** The X-CSRF-TOKEN header to send: the session's token unless told otherwise. */
		private boolean sessionsToken = true;
		private String token;
		private String contentType;
		private String body;

		/**
		 * Starts a request; a query string in the path is read as its parameters.
		 */
		public Request(String method, String path) {
			this.method = method;
			int query = (path == null) ? -1 : path.indexOf('?');
			if ((path == null) || (query < 0)) {
				this.path = path;
			}
			else {
				this.path = path.substring(0, query);
				for (String parameter : path.substring(query + 1).split("&")) {
					int equals = parameter.indexOf('=');
					parameters.put(parameter.substring(0, equals), java.net.URLDecoder.decode(parameter.substring(equals + 1), java.nio.charset.StandardCharsets.UTF_8));
				}
			}
		}

		/** Signs the request in as the user, with a principal. */
		public Request as(User signedIn) {
			user = signedIn;
			principal = true;
			return this;
		}

		/** Signs the request in with a principal that has no name, the user in the session. */
		public Request asNoName(User sessionUser) {
			user = sessionUser;
			principal = true;
			principalWithoutName = true;
			return this;
		}

		/** Puts this user in the session, or none, whatever the principal is. */
		public Request sessionUser(User inSession) {
			otherSessionUser = true;
			otherUser = inSession;
			return this;
		}

		/** Puts the user in the session but sends no principal, as after a public page. */
		public Request session(User sessionUser) {
			user = sessionUser;
			principal = false;
			return this;
		}

		/** Leaves the session unregistered for the user, as after the user's password changed. */
		public Request unregistered() {
			registered = false;
			return this;
		}

		/** Sends the request with no session at all. */
		public Request noSession() {
			hasSession = false;
			return this;
		}

		/** Makes the session new, as when a filter before the servlet made it for this request. */
		public Request newSession() {
			newSession = true;
			return this;
		}

		/** Chooses this UX/UI in the session, as switching modes does; without it, a request's is external. */
		public Request uxui(String name) {
			uxui = name;
			return this;
		}

		/** Names this charset in the Content-Type. */
		public Request charset(String name) {
			charset = name;
			return this;
		}

		/** Sends this Content-Length header. */
		public Request contentLength(long length) {
			contentLength = length;
			return this;
		}

		/** Sends this X-CSRF-TOKEN header (null for none) instead of the session's token. */
		public Request token(String header) {
			sessionsToken = false;
			token = header;
			return this;
		}

		/** Sends a query parameter. */
		public Request parameter(String name, String value) {
			parameters.put(name, value);
			return this;
		}

		/** Sends a JSON body. */
		public Request json(String json) {
			contentType = JSON_TYPE;
			body = json;
			return this;
		}

		/** Sends a body, as JSON unless a content type was given. */
		public Request body(String content) {
			body = content;
			if ((content != null) && (contentType == null)) {
				contentType = JSON_TYPE;
			}
			return this;
		}

		/** Sends this content type. */
		public Request contentType(String type) {
			contentType = type;
			return this;
		}

		/**
		 * Sends the request to a new servlet and re-establishes the thread's persistence afterwards.
		 */
		@SuppressWarnings("resource") // the mocked request and response own their reader and writer
		public Answer send() throws IOException {
			HttpSession session = mock(HttpSession.class);
			when(session.getId()).thenReturn("cockpit-session-" + UUID.randomUUID());
			when(Boolean.valueOf(session.isNew())).thenReturn(Boolean.valueOf(newSession));
			Map<String, Object> attributes = new HashMap<>();
			User inSession = otherSessionUser ? otherUser : user;
			if (inSession != null) {
				attributes.put(WebContext.USER_SESSION_ATTRIBUTE_NAME, inSession);
			}
			if (uxui != null) {
				attributes.put(AbstractWebContext.UXUI_SESSION_ATTRIBUTE_NAME, uxui);
			}
			when(session.getAttribute(org.mockito.ArgumentMatchers.anyString())).thenAnswer(invocation -> attributes.get(invocation.getArgument(0)));
			doAnswer(invocation -> attributes.put(invocation.getArgument(0), invocation.getArgument(1)))
					.when(session).setAttribute(org.mockito.ArgumentMatchers.anyString(), org.mockito.ArgumentMatchers.any());
			// the panel has the token from an earlier response
			String sessionToken = hasSession ? StateUtil.getSessionToken(session) : null;
			if (registered && (inSession != null)) {
				StateUtil.addSession(inSession.getId(), session);
			}

			HttpServletRequest request = mock(HttpServletRequest.class);
			when(request.getMethod()).thenReturn(method);
			when(request.getPathInfo()).thenReturn(path);
			when(request.getSession()).thenReturn(hasSession ? session : null);
			when(request.getSession(false)).thenReturn(hasSession ? session : null);
			// a request with none gets one when the servlet establishes the user from the principal
			when(request.getSession(true)).thenReturn(session);
			when(Long.valueOf(request.getContentLengthLong())).thenReturn(Long.valueOf(contentLength));
			when(request.getLocale()).thenReturn(java.util.Locale.ENGLISH);
			String principalName = (principal && (user != null)) ? user.getCustomerName() + '/' + user.getName() : null;
			when(request.getUserPrincipal()).thenReturn((principalName == null) ? null : (Principal) () -> (principalWithoutName ? null : principalName));
			when(request.getContentType()).thenReturn((charset == null) ? contentType : (contentType + "; charset=" + charset));
			when(request.getCharacterEncoding()).thenReturn(charset);
			when(request.getHeader("X-CSRF-TOKEN")).thenReturn(sessionsToken ? sessionToken : token);
			when(request.getInputStream()).thenReturn(new Body((body == null) ? "" : body));
			for (Map.Entry<String, String> parameter : parameters.entrySet()) {
				when(request.getParameter(parameter.getKey())).thenReturn(parameter.getValue());
			}

			Answer result = new Answer();
			result.sessionToken = sessionToken;
			result.request = request;
			StringWriter sink = new StringWriter();
			HttpServletResponse response = mock(HttpServletResponse.class);
			when(response.getWriter()).thenReturn(new PrintWriter(sink, true));
			doAnswer(invocation -> {
				result.status = invocation.<Integer>getArgument(0).intValue();
				return null;
			}).when(response).setStatus(anyInt());
			doAnswer(invocation -> {
				result.contentType = invocation.getArgument(0);
				return null;
			}).when(response).setContentType(org.mockito.ArgumentMatchers.anyString());
			doAnswer(invocation -> {
				result.headers.put(invocation.getArgument(0), invocation.getArgument(1));
				return null;
			}).when(response).setHeader(org.mockito.ArgumentMatchers.anyString(), org.mockito.ArgumentMatchers.anyString());
			doAnswer(invocation -> {
				result.headers.put(invocation.getArgument(0), invocation.getArgument(1));
				return null;
			}).when(response).addHeader(org.mockito.ArgumentMatchers.anyString(), org.mockito.ArgumentMatchers.anyString());

			try {
				// the public service(ServletRequest, ServletResponse), as the protected one is not visible here, which hands an
				// HTTP request to the servlet's own
				new CockpitServlet().service(request, response);
			}
			catch (ServletException e) {
				throw new IOException(e);
			}
			finally {
				reopen();
			}
			result.body = sink.toString();
			return result;
		}
	}
}
