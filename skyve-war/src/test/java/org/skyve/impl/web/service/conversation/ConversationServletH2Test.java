package org.skyve.impl.web.service.conversation;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.PrintWriter;
import java.io.UnsupportedEncodingException;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.TimeUnit;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.impl.cache.StateUtil;
import org.skyve.impl.dialog.DialogsStaticSingleton;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.user.User;
import org.skyve.util.DataBuilder;
import org.skyve.util.JSON;
import org.skyve.util.test.SkyveFixture.FixtureType;
import org.skyve.web.WebContext;
import org.springframework.mock.web.MockHttpServletRequest;
import org.springframework.mock.web.MockHttpServletResponse;
import org.springframework.mock.web.MockHttpSession;

import jakarta.servlet.http.HttpServletResponse;
import modules.admin.domain.AdminDocument;
import modules.kitchensink.RerenderFixture.RerenderFixtureBizlet;
import modules.kitchensink.domain.KitchensinkDocument;
import modules.kitchensink.domain.LookupDescription;
import modules.test.AbstractSkyveTest;
import util.TestDialogs;

/**
 * Drives conversations through the real {@link ConversationServlet}, as an agent would with no browser: the gate,
 * CSRF, the view guard's refusals, typed values, event handlers, actions, the lookup check, the per-conversation lock
 * and rollback on error.
 */
@SuppressWarnings({ "java:S1192", "java:S5960" }) // test literals and assertions
class ConversationServletH2Test extends AbstractSkyveTest {
	private static final String KITCHEN_SINK = "kitchensink";
	private static final String ACTIONS_FIXTURE = "ActionsFixture";

	private boolean originalEngine;
	private boolean originalAccessControl;
	private MockHttpSession session;

	/**
	 * Switches the engine on, and access control off as the test user has no menus to grant access to the fixtures'
	 * views, and signs the test user in to a session.
	 */
	@BeforeEach
	void engineSession() {
		originalEngine = UtilImpl.CONVERSATION_ENGINE;
		UtilImpl.CONVERSATION_ENGINE = true;
		originalAccessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = false;
		session = new MockHttpSession();
		session.setAttribute(WebContext.USER_SESSION_ATTRIBUTE_NAME, u);
		StateUtil.addSession(u.getId(), session);
	}

	@AfterEach
	void restore() {
		UtilImpl.CONVERSATION_ENGINE = originalEngine;
		UtilImpl.ACCESS_CONTROL = originalAccessControl;
		AbstractPersistence.get().setUser(u);
	}

	@Test
	void theGateRefusesEveryRequestWhenTheEngineIsOff() throws Exception {
		UtilImpl.CONVERSATION_ENGINE = false;
		MockHttpServletResponse post = post(open(ACTIONS_FIXTURE));
		MockHttpServletResponse get = get();
		assertAll(() -> assertRefused(post, HttpServletResponse.SC_FORBIDDEN, "forbidden"),
					() -> assertRefused(get, HttpServletResponse.SC_FORBIDDEN, "forbidden"),
					() -> assertNull(post.getHeader("X-CSRF-TOKEN"), "nothing else runs"));
	}

	@Test
	void theGateRefusesAUserWithoutTheRole() throws Exception {
		session.setAttribute(WebContext.USER_SESSION_ATTRIBUTE_NAME, userWithoutTheRole());
		assertRefused(post(open(ACTIONS_FIXTURE)), HttpServletResponse.SC_FORBIDDEN, "forbidden");
	}

	@Test
	void aGetIsRefused() throws Exception {
		assertRefused(get(), HttpServletResponse.SC_METHOD_NOT_ALLOWED, "methodNotAllowed");
	}

	@Test
	void aMissingOrWrongCsrfTokenIsRefused() throws Exception {
		Map<String, Object> missing = open(ACTIONS_FIXTURE);
		missing.put("_csrf", null);
		Map<String, Object> wrong = open(ACTIONS_FIXTURE);
		wrong.put("_csrf", StateUtil.createToken());
		MockHttpServletResponse right = post(open(ACTIONS_FIXTURE));
		assertAll(() -> assertRefused(post(missing), HttpServletResponse.SC_FORBIDDEN, "csrf"),
					() -> assertRefused(post(wrong), HttpServletResponse.SC_FORBIDDEN, "csrf"),
					() -> assertEquals(HttpServletResponse.SC_OK, right.getStatus(), right.getContentAsString()),
					() -> assertNotNull(right.getHeader("X-CSRF-TOKEN")));
	}

	@Test
	void aDisabledFieldIsRefused() throws Exception {
		String c = conversation(ACTIONS_FIXTURE);
		MockHttpServletResponse set = set(c, "outcome", "typed");
		Map<String, Object> got = ok(post(op(c, "get", "binding", "outcome")));
		assertAll(() -> assertRefused(set, HttpServletResponse.SC_FORBIDDEN, "disabled"),
					() -> assertNull(got.get("value"), "a disabled field can be read, and was not set"),
					() -> assertEquals(Boolean.TRUE, field(got, "outcome").get("disabled")));
	}

	@Test
	void anInvisibleFieldIsRefused() throws Exception {
		String c = conversation(ACTIONS_FIXTURE);
		c = (String) ok(set(c, "hideEventText", Boolean.TRUE)).get("c");
		MockHttpServletResponse set = set(c, "eventText", "typed");
		MockHttpServletResponse get = post(op(c, "get", "binding", "eventText"));
		Map<String, Object> observed = ok(post(op(c, "observe")));
		assertAll(() -> assertRefused(set, HttpServletResponse.SC_FORBIDDEN, "invisible"),
					() -> assertRefused(get, HttpServletResponse.SC_FORBIDDEN, "invisible"),
					() -> assertNull(field(observed, "eventText"), "an invisible field is not observed"));
	}

	@Test
	void aBindingNotOnTheViewIsRefused() throws Exception {
		String c = conversation(ACTIONS_FIXTURE);
		// the rows are in a data grid, which the guard does not offer, and bizKey has no widget
		assertAll(() -> assertRefused(set(c, "rows", null), HttpServletResponse.SC_FORBIDDEN, "notOnView"),
					() -> assertRefused(post(op(c, "get", "binding", "bizKey")), HttpServletResponse.SC_FORBIDDEN, "notOnView"));
	}

	@Test
	void anActionNotOfferedIsRefusedAndAnOfferedOneRuns() throws Exception {
		String c = conversation(ACTIONS_FIXTURE);
		Map<String, Object> offered = ok(post(op(c, "observe")));
		c = (String) ok(set(c, "disableToolbarAction", Boolean.TRUE)).get("c");
		Map<String, Object> notOffered = ok(post(op(c, "observe")));
		MockHttpServletResponse refused = post(op(c, "action", "name", "RunFromToolbar"));
		c = (String) ok(set(c, "disableToolbarAction", Boolean.FALSE)).get("c");
		Map<String, Object> ran = ok(post(op(c, "action", "name", "RunFromToolbar")));
		assertAll(() -> assertTrue(actions(offered).contains("RunFromToolbar"), offered.toString()),
					() -> assertFalse(actions(notOffered).contains("RunFromToolbar"), notOffered.toString()),
					() -> assertRefused(refused, HttpServletResponse.SC_FORBIDDEN, "actionNotOffered"),
					() -> assertEquals("Run From Toolbar ran", field(ran, "outcome").get("value")));
	}

	@Test
	void aServerChangeHandlerRunsItsAction() throws Exception {
		String c = conversation(ACTIONS_FIXTURE);
		Map<String, Object> set = ok(set(c, "eventText", "typed"));
		assertAll(() -> assertEquals("typed", field(set, "eventText").get("value")),
					() -> assertEquals("Run From Event ran", field(set, "outcome").get("value")));
	}

	@Test
	void aChangeAndABlurRerenderEachRunPreRerender() throws Exception {
		Map<String, Object> opened = ok(post(open("RerenderFixture")));
		String bizId = (String) opened.get("bizId");
		Map<String, Object> set = ok(set((String) opened.get("c"), "weekEndingDate", "2026-12-13"));
		assertAll(() -> assertEquals("2026-12-13", field(set, "weekEndingDate").get("value")),
					() -> assertEquals(2, RerenderFixtureBizlet.rerenders(Objects.requireNonNull(bizId))));
	}

	@Test
	void aClientOnlyHandlerIsRefusedBeforeAssigning() throws Exception {
		String c = conversation("ConditionsFixture");
		c = (String) ok(set(c, "show", Boolean.TRUE)).get("c");
		c = (String) ok(set(c, "allow", Boolean.TRUE)).get("c");
		MockHttpServletResponse refused = set(c, "textField1", "typed");
		Map<String, Object> got = ok(post(op(c, "get", "binding", "textField1")));
		assertAll(() -> assertRefused(refused, HttpServletResponse.SC_FORBIDDEN, "clientOnlyHandler"),
					() -> assertTrue(body(refused).contains("SetDisabledEventAction"), body(refused)),
					() -> assertNull(got.get("value")));
	}

	@Test
	void aValueOfTheWrongTypeIsRefused() throws Exception {
		String c = conversation(ACTIONS_FIXTURE);
		assertAll(() -> assertRefused(set(c, "disableToolbarAction", "true"), ConversationServlet.SC_UNPROCESSABLE_CONTENT, "typeMismatch"),
					() -> assertRefused(set(c, "eventText", Long.valueOf(5)), ConversationServlet.SC_UNPROCESSABLE_CONTENT, "typeMismatch"),
					() -> assertRefused(set(c, "rerenderCount", "x"), HttpServletResponse.SC_FORBIDDEN, "notOnView"));
	}

	@Test
	void aRecordTheLookupWouldNotOfferIsRefused() throws Exception {
		LookupDescription offered = saveLookupDescription();
		String c = conversation("KitchenSink");
		MockHttpServletResponse missing = set(c, "lookupDescription", StateUtil.createToken());
		Map<String, Object> picked = ok(set(c, "lookupDescription", offered.getBizId()));
		Map<String, Object> cleared = ok(set((String) picked.get("c"), "lookupDescription", null));
		assertAll(() -> assertRefused(missing, HttpServletResponse.SC_FORBIDDEN, "notOffered"),
					() -> assertEquals(offered.getBizId(), field(picked, "lookupDescription").get("value")),
					() -> assertNull(field(cleared, "lookupDescription").get("value")));
	}

	@Test
	void aConcurrentRequestOnOneConversationIsRefusedAsBusy() throws Exception {
		String c = conversation(ACTIONS_FIXTURE);
		CountDownLatch writing = new CountDownLatch(1);
		CountDownLatch release = new CountDownLatch(1);
		// the first request holds the conversation while it writes its answer
		MockHttpServletResponse held = new MockHttpServletResponse() {
			@Override
			public PrintWriter getWriter() throws UnsupportedEncodingException {
				writing.countDown();
				try {
					assertTrue(release.await(30, TimeUnit.SECONDS), "released");
				}
				catch (InterruptedException e) {
					Thread.currentThread().interrupt();
					throw new IllegalStateException(e);
				}
				return super.getWriter();
			}
		};
		MockHttpServletRequest first = request(json(op(c, "observe")));
		ExecutorService executor = Executors.newSingleThreadExecutor();
		try {
			Future<?> running = executor.submit(() -> {
				try {
					new ConversationServlet().doPost(first, held);
				}
				catch (Exception e) {
					throw new IllegalStateException(e);
				}
			});
			assertTrue(writing.await(30, TimeUnit.SECONDS), "the first request is holding the conversation");
			MockHttpServletResponse second = post(op(c, "observe"));
			release.countDown();
			running.get(30, TimeUnit.SECONDS);
			MockHttpServletResponse third = post(op(c, "observe"));
			assertAll(() -> assertRefused(second, HttpServletResponse.SC_CONFLICT, "busy"),
						() -> assertEquals(HttpServletResponse.SC_OK, held.getStatus(), held.getContentAsString()),
						() -> assertEquals(HttpServletResponse.SC_OK, third.getStatus(), "free once the first has answered"));
		}
		finally {
			release.countDown();
			executor.shutdownNow();
		}
	}

	@Test
	void anErrorRollsBackAndLeavesTheConversationAsItWas() throws Exception {
		String c = conversation("DialogsFixture");
		// the text's rerender asks a question, which the engine cannot ask
		DialogsStaticSingleton.setDefault();
		MockHttpServletResponse failed;
		try {
			failed = set(c, "text", "typed");
		}
		finally {
			DialogsStaticSingleton.set(new TestDialogs());
		}
		Map<String, Object> observed = ok(post(op(c, "observe")));
		assertAll(() -> assertRefused(failed, HttpServletResponse.SC_INTERNAL_SERVER_ERROR, "error"),
					() -> assertNull(field(observed, "text").get("value"), "the conversation keeps its last good state"));
	}

	@Test
	void anActionsFixtureIsSavedReopenedAndDeleted() throws Exception {
		String c = conversation(ACTIONS_FIXTURE);
		c = (String) ok(set(c, "eventText", "saved text")).get("c");
		Map<String, Object> saved = ok(post(op(c, "save")));
		String bizId = (String) saved.get("bizId");
		Map<String, Object> reopened = ok(post(open(KITCHEN_SINK, ACTIONS_FIXTURE, bizId)));
		Map<String, Object> deleted = ok(post(op((String) reopened.get("c"), "delete")));
		MockHttpServletResponse gone = post(open(KITCHEN_SINK, ACTIONS_FIXTURE, bizId));
		assertAll(() -> assertEquals(Boolean.TRUE, saved.get("created")),
					() -> assertEquals("saved text", field(reopened, "eventText").get("value")),
					() -> assertEquals("Run From Event ran", field(reopened, "outcome").get("value")),
					() -> assertEquals(Boolean.TRUE, deleted.get("deleted")),
					() -> assertFalse(HttpServletResponse.SC_OK == gone.getStatus(), body(gone)));
	}

	// harness

	/** Opens a new kitchen sink fixture and returns its conversation. */
	private String conversation(String documentName) throws Exception {
		return (String) Objects.requireNonNull(ok(post(open(documentName))).get("c"));
	}

	private static Map<String, Object> open(String documentName) {
		return open(KITCHEN_SINK, documentName, null);
	}

	private static Map<String, Object> open(String moduleName, String documentName, String bizId) {
		Map<String, Object> result = new LinkedHashMap<>();
		result.put("op", "open");
		result.put("module", moduleName);
		result.put("document", documentName);
		if (bizId != null) {
			result.put("bizId", bizId);
		}
		return result;
	}

	private static Map<String, Object> op(String c, String op, Object... nameValues) {
		Map<String, Object> result = new LinkedHashMap<>();
		result.put("op", op);
		result.put("c", c);
		for (int i = 0; i < nameValues.length; i += 2) {
			result.put((String) nameValues[i], nameValues[i + 1]);
		}
		return result;
	}

	private MockHttpServletResponse set(String c, String binding, Object value) throws Exception {
		return post(op(c, "set", "binding", binding, "value", value));
	}

	private MockHttpServletResponse post(Map<String, Object> body) throws Exception {
		MockHttpServletResponse result = new MockHttpServletResponse();
		new ConversationServlet().doPost(request(json(body)), result);
		AbstractPersistence.get().setUser(u);
		return result;
	}

	private MockHttpServletResponse get() throws Exception {
		MockHttpServletRequest request = request("");
		request.setMethod("GET");
		MockHttpServletResponse result = new MockHttpServletResponse();
		new ConversationServlet().doGet(request, result);
		AbstractPersistence.get().setUser(u);
		return result;
	}

	/** Adds the session's CSRF token, unless the body says what to send. */
	private String json(Map<String, Object> body) {
		Map<String, Object> result = new LinkedHashMap<>(body);
		if (! result.containsKey("_csrf")) {
			result.put("_csrf", StateUtil.getSessionToken(session));
		}
		return JSON.marshall(result);
	}

	private MockHttpServletRequest request(String body) {
		MockHttpServletRequest result = new MockHttpServletRequest("POST", "/conversation");
		result.setSession(session);
		result.addHeader("User-Agent", "Mozilla/5.0");
		result.setContentType("application/json");
		result.setContent(body.getBytes(StandardCharsets.UTF_8));
		return result;
	}

	private static String body(MockHttpServletResponse response) throws UnsupportedEncodingException {
		return response.getContentAsString();
	}

	@SuppressWarnings("unchecked")
	private static Map<String, Object> ok(MockHttpServletResponse response) throws Exception {
		String body = body(response);
		assertEquals(HttpServletResponse.SC_OK, response.getStatus(), body);
		return (Map<String, Object>) Objects.requireNonNull(JSON.unmarshall(body, Map.class), body);
	}

	@SuppressWarnings("unchecked")
	private static void assertRefused(MockHttpServletResponse response, int status, String code) throws Exception {
		String body = body(response);
		assertEquals(status, response.getStatus(), body);
		Map<String, Object> answer = (Map<String, Object>) Objects.requireNonNull(JSON.unmarshall(body, Map.class), body);
		Map<String, Object> error = (Map<String, Object>) answer.get("error");
		assertNotNull(error, body);
		assertEquals(code, error.get("code"), body);
	}

	/** Returns the observed field with a binding, or null if the observation does not show it. */
	@SuppressWarnings("unchecked")
	private static Map<String, Object> field(Map<String, Object> observation, String binding) {
		for (Object field : (List<Object>) observation.get("fields")) {
			Map<String, Object> map = (Map<String, Object>) field;
			if (binding.equals(map.get("binding"))) {
				return map;
			}
		}
		return null;
	}

	@SuppressWarnings("unchecked")
	private static List<String> actions(Map<String, Object> observation) {
		return new ArrayList<>((List<String>) observation.get("actions"));
	}

	private LookupDescription saveLookupDescription() {
		LookupDescription result = new DataBuilder().fixture(FixtureType.crud).build(KitchensinkDocument.LOOKUP_DESCRIPTION);
		return p.save(result);
	}

	/**
	 * A user with the role admin.BasicUser only.
	 */
	private static User userWithoutTheRole() {
		AbstractPersistence persistence = AbstractPersistence.get();
		modules.admin.User.UserExtension user = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.USER);
		user.setUserName("conversation." + System.nanoTime());
		user.getGroups().clear();
		user.getRoles().clear();
		modules.admin.domain.UserRole role = modules.admin.domain.UserRole.newInstance();
		role.setRoleName("admin.BasicUser");
		user.addRolesElement(role);
		user = persistence.save(user);
		return Objects.requireNonNull(user.toMetaDataUser());
	}
}
