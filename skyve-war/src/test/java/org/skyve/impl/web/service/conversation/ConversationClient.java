package org.skyve.impl.web.service.conversation;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;

import java.io.IOException;
import java.io.UncheckedIOException;
import java.io.UnsupportedEncodingException;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import org.skyve.domain.Bean;
import org.skyve.impl.cache.StateUtil;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.web.AbstractWebContext;
import org.skyve.metadata.user.User;
import org.skyve.util.JSON;
import org.skyve.web.WebContext;
import org.springframework.mock.web.MockHttpServletRequest;
import org.springframework.mock.web.MockHttpServletResponse;
import org.springframework.mock.web.MockHttpSession;

import jakarta.servlet.http.HttpServletResponse;

/**
 * Talks to a real {@link ConversationServlet} as an agent would, over one HTTP session: builds the JSON requests with
 * the session's CSRF token, posts them, and reads the answers.
 *
 * <p>Each request commits and closes the thread's persistence, so the client gives the thread a persistence for the
 * test user again after each one.
 */
final class ConversationClient {
	/** A desktop browser's user agent, for which the router selects the desktop (SmartClient) UX/UI. */
	private static final String DESKTOP_USER_AGENT = "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/141.0.0.0 Safari/537.36";
	/** The kitchen sink module, which holds every fixture the tests drive. */
	static final String KITCHEN_SINK = "kitchensink";

	/** The session the requests belong to. */
	private final MockHttpSession session = new MockHttpSession();
	/** The test's own user, whom the thread's persistence is given back after each request. */
	private final User testUser;
	/** The signed-in user, whose principal the requests carry. */
	private User signedIn;

	/**
	 * Creates a client signed in as a user.
	 *
	 * @param testUser the user to sign in and to give the thread's persistence after each request
	 */
	ConversationClient(User testUser) {
		this.testUser = testUser;
		signIn(testUser);
	}

	/**
	 * Signs a user in to the session, as the login does.
	 *
	 * @param user the user
	 */
	void signIn(User user) {
		signedIn = user;
		session.setAttribute(WebContext.USER_SESSION_ATTRIBUTE_NAME, user);
		// the UX/UI a desktop browser's session uses, which renders with SmartClient
		session.setAttribute(AbstractWebContext.UXUI_SESSION_ATTRIBUTE_NAME, "desktop");
		StateUtil.addSession(user.getId(), session);
	}

	/** Returns the session the requests belong to. */
	MockHttpSession session() {
		return session;
	}

	/** Opens a new kitchen sink document and returns its conversation. */
	String conversation(String documentName) throws Exception {
		return c(ok(post(open(documentName))));
	}

	/** Builds an open request for a new kitchen sink document. */
	static Map<String, Object> open(String documentName) {
		return open(KITCHEN_SINK, documentName, null);
	}

	/** Builds an open request. */
	static Map<String, Object> open(String moduleName, String documentName, String bizId) {
		Map<String, Object> result = new LinkedHashMap<>();
		result.put("op", "open");
		result.put("module", moduleName);
		result.put("document", documentName);
		if (bizId != null) {
			result.put("bizId", bizId);
		}
		return result;
	}

	/** Builds a request for an operation on a conversation, with name and value pairs. */
	static Map<String, Object> op(String c, String op, Object... nameValues) {
		Map<String, Object> result = new LinkedHashMap<>();
		result.put("op", op);
		result.put("c", c);
		for (int i = 0; i < nameValues.length; i += 2) {
			result.put((String) nameValues[i], nameValues[i + 1]);
		}
		return result;
	}

	/** Sets a binding. */
	MockHttpServletResponse set(String c, String binding, Object value) {
		return post(op(c, "set", "binding", binding, "value", value));
	}

	/** Reads a binding. */
	MockHttpServletResponse get(String c, String binding) {
		return post(op(c, "get", "binding", binding));
	}

	/** Sets a binding, which must succeed, and returns the next conversation. */
	String setOk(String c, String binding, Object value) throws Exception {
		return c(ok(set(c, binding, value)));
	}

	/** Posts a request, adding the session's CSRF token unless the body names one. */
	MockHttpServletResponse post(Map<String, Object> body) {
		return postText(json(body));
	}

	/** Writes a request as JSON, adding the session's CSRF token unless the body names one. */
	String json(Map<String, Object> body) {
		Map<String, Object> withToken = new LinkedHashMap<>(body);
		if (! withToken.containsKey("_csrf")) {
			withToken.put("_csrf", StateUtil.getSessionToken(session));
		}
		return JSON.marshall(withToken);
	}

	/** Posts a body as it is. */
	MockHttpServletResponse postText(String body) {
		return post(request(body));
	}

	/** Posts a request. */
	MockHttpServletResponse post(MockHttpServletRequest request) {
		MockHttpServletResponse result = new MockHttpServletResponse();
		try {
			new ConversationServlet().doPost(request, result);
		}
		catch (IOException e) {
			throw new UncheckedIOException(e);
		}
		finally {
			AbstractPersistence.get().setUser(testUser);
		}
		return result;
	}

	/** Builds a POST in the session with a body. */
	MockHttpServletRequest request(String body) {
		MockHttpServletRequest result = new MockHttpServletRequest("POST", "/conversation");
		result.setSession(session);
		result.setUserPrincipal(() -> signedIn.getCustomerName() + '/' + signedIn.getName());
		result.addHeader("User-Agent", DESKTOP_USER_AGENT);
		result.setContentType("application/json");
		result.setContent(body.getBytes(StandardCharsets.UTF_8));
		return result;
	}

	/** Returns an answer's body. */
	static String body(MockHttpServletResponse response) throws UnsupportedEncodingException {
		return response.getContentAsString();
	}

	/** Asserts the answer is 200 and returns its JSON object. */
	static Map<String, Object> ok(MockHttpServletResponse response) throws Exception {
		String body = body(response);
		assertEquals(HttpServletResponse.SC_OK, response.getStatus(), body);
		return map(body);
	}

	/** Asserts the answer is a refusal with a status and code, and returns its error object. */
	@SuppressWarnings("unchecked")
	static Map<String, Object> assertRefused(MockHttpServletResponse response, int status, String code) throws Exception {
		String body = body(response);
		assertEquals(status, response.getStatus(), body);
		Map<String, Object> error = (Map<String, Object>) map(body).get("error");
		assertNotNull(error, body);
		assertEquals(code, error.get("code"), body);
		return error;
	}

	/** Reads a JSON object. */
	@SuppressWarnings("unchecked")
	private static Map<String, Object> map(String json) throws Exception {
		Map<?, ?> result = Objects.requireNonNull(JSON.unmarshall(json, Map.class), json);
		return (Map<String, Object>) result;
	}

	/** Returns an observation's conversation. */
	static String c(Map<String, Object> observation) {
		return (String) Objects.requireNonNull(observation.get("c"), observation.toString());
	}

	/** Returns an observation's bizId. */
	static String bizId(Map<String, Object> observation) {
		return (String) Objects.requireNonNull(observation.get(Bean.DOCUMENT_ID), observation.toString());
	}

	/** Returns the observed field with a binding, or null if the observation does not show it. */
	@SuppressWarnings("unchecked")
	static Map<String, Object> field(Map<String, Object> observation, String binding) {
		for (Object field : (List<Object>) observation.get("fields")) {
			Map<String, Object> map = (Map<String, Object>) field;
			if (binding.equals(map.get("binding"))) {
				return map;
			}
		}
		return null;
	}

	/** Returns an observed field's value; the field must be shown. */
	static Object value(Map<String, Object> observation, String binding) {
		Map<String, Object> field = field(observation, binding);
		assertNotNull(field, binding + " in " + observation);
		return field.get("value");
	}

	/** Returns the actions an observation offers. */
	@SuppressWarnings("unchecked")
	static List<String> actions(Map<String, Object> observation) {
		return new ArrayList<>((List<String>) observation.get("actions"));
	}
}
