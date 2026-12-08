package org.skyve.impl.web.service.conversation;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.skyve.impl.web.service.conversation.ConversationClient.assertRefused;
import static org.skyve.impl.web.service.conversation.ConversationClient.bizId;
import static org.skyve.impl.web.service.conversation.ConversationClient.c;
import static org.skyve.impl.web.service.conversation.ConversationClient.field;
import static org.skyve.impl.web.service.conversation.ConversationClient.ok;
import static org.skyve.impl.web.service.conversation.ConversationClient.op;
import static org.skyve.impl.web.service.conversation.ConversationClient.open;
import static org.skyve.impl.web.service.conversation.ConversationClient.value;

import java.io.PrintWriter;
import java.io.UnsupportedEncodingException;
import java.util.Map;
import java.util.Objects;
import java.util.UUID;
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
import org.skyve.util.test.SkyveFixture.FixtureType;
import org.skyve.web.WebContext;
import org.springframework.mock.web.MockHttpServletRequest;
import org.springframework.mock.web.MockHttpServletResponse;
import org.springframework.mock.web.MockHttpSession;

import jakarta.servlet.http.HttpServletResponse;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.UserRole;
import modules.kitchensink.RerenderFixture.RerenderFixtureBizlet;
import modules.kitchensink.domain.KitchensinkDocument;
import modules.kitchensink.domain.LookupDescription;
import modules.test.AbstractSkyveTest;
import util.TestDialogs;

/**
 * Drives the real {@link ConversationServlet} for what does not depend on the agent fixture: the gate, CSRF,
 * malformed requests, the per-conversation lock, rollback on error, rerenders, lookups by model and by the related
 * document's default query, unsupported attribute types and growls.
 */
@SuppressWarnings({ "java:S1192", "java:S5960" }) // test literals and assertions
class ConversationServletH2Test extends AbstractSkyveTest {
	private static final String ACTIONS_FIXTURE = "ActionsFixture";
	private static final String KITCHEN_SINK_DOCUMENT = "KitchenSink";

	private boolean originalEngine;
	private boolean originalAccessControl;
	private ConversationClient client;

	/**
	 * Switches the engine on, and access control off as the test user has no menus to grant access to the fixtures'
	 * views, and signs the test user in.
	 */
	@BeforeEach
	void engineSession() {
		originalEngine = UtilImpl.CONVERSATION_ENGINE;
		UtilImpl.CONVERSATION_ENGINE = true;
		originalAccessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = false;
		client = new ConversationClient(u);
	}

	@AfterEach
	void restore() {
		UtilImpl.CONVERSATION_ENGINE = originalEngine;
		UtilImpl.ACCESS_CONTROL = originalAccessControl;
		AbstractPersistence.get().setUser(u);
	}

	@Test
	void theGateRefusesEveryRequestWhenTheEngineIsOff() {
		UtilImpl.CONVERSATION_ENGINE = false;
		MockHttpServletResponse post = client.post(open(ACTIONS_FIXTURE));
		MockHttpServletResponse get = client.get();
		assertAll(() -> assertRefused(post, HttpServletResponse.SC_FORBIDDEN, "forbidden"),
					() -> assertRefused(get, HttpServletResponse.SC_FORBIDDEN, "forbidden"),
					() -> assertNull(post.getHeader("X-CSRF-TOKEN"), "nothing else runs"));
	}

	@Test
	void theGateRefusesAUserWithoutTheRole() throws Exception {
		client.signIn(basicUser());
		assertRefused(client.post(open(ACTIONS_FIXTURE)), HttpServletResponse.SC_FORBIDDEN, "forbidden");
	}

	@Test
	void theGateRefusesARequestWithNoSignedInUser() throws Exception {
		MockHttpServletRequest request = client.request("{}");
		request.setSession(null);
		request.setUserPrincipal(null);
		MockHttpServletResponse response = new MockHttpServletResponse();
		new ConversationServlet().doPost(request, response);
		AbstractPersistence.get().setUser(u);
		assertRefused(response, HttpServletResponse.SC_FORBIDDEN, "forbidden");
	}

	@Test
	void theGateRefusesASessionTheUserDoesNotKnow() {
		// the login registers each session with its user; this one was never registered
		MockHttpSession unknown = new MockHttpSession();
		unknown.setAttribute(WebContext.USER_SESSION_ATTRIBUTE_NAME, u);
		MockHttpServletRequest request = client.request("{}");
		request.setSession(unknown);
		MockHttpServletResponse response = new MockHttpServletResponse();
		new ConversationServlet().doPost(request, response);
		AbstractPersistence.get().setUser(u);
		assertAll(() -> assertRefused(response, HttpServletResponse.SC_FORBIDDEN, "forbidden"),
					() -> assertTrue(unknown.isInvalid(), "the unknown session is ended"));
	}

	@Test
	void anAnswerThatCannotBeWrittenIsLoggedNotThrown() {
		MockHttpServletResponse get = unwritable();
		MockHttpServletResponse post = unwritable();
		new ConversationServlet().doGet(client.request(""), get);
		new ConversationServlet().doPost(client.request(client.json(open(ACTIONS_FIXTURE))), post);
		AbstractPersistence.get().setUser(u);
		assertAll(() -> assertEquals(HttpServletResponse.SC_METHOD_NOT_ALLOWED, get.getStatus()),
					() -> assertEquals(HttpServletResponse.SC_OK, post.getStatus(), "the open ran; only its answer was lost"));
	}

	@Test
	void aGetIsRefused() throws Exception {
		assertRefused(client.get(), HttpServletResponse.SC_METHOD_NOT_ALLOWED, "methodNotAllowed");
	}

	@Test
	void aMissingOrWrongCsrfTokenIsRefused() {
		Map<String, Object> missing = open(ACTIONS_FIXTURE);
		missing.put("_csrf", null);
		Map<String, Object> wrong = open(ACTIONS_FIXTURE);
		wrong.put("_csrf", StateUtil.createToken());
		MockHttpServletResponse right = client.post(open(ACTIONS_FIXTURE));
		assertAll(() -> assertRefused(client.post(missing), HttpServletResponse.SC_FORBIDDEN, "csrf"),
					() -> assertRefused(client.post(wrong), HttpServletResponse.SC_FORBIDDEN, "csrf"),
					() -> assertEquals(HttpServletResponse.SC_OK, right.getStatus(), right.getContentAsString()),
					() -> assertNotNull(right.getHeader("X-CSRF-TOKEN")));
	}

	@Test
	void malformedRequestsAreRefused() throws Exception {
		String conversation = client.conversation(ACTIONS_FIXTURE);
		Map<String, Object> noModule = open(ACTIONS_FIXTURE);
		noModule.remove("module");
		Map<String, Object> noValue = op(conversation, "set", "binding", "eventText");
		assertAll(() -> assertRefused(client.postText("not json"), ConversationServlet.SC_UNPROCESSABLE_CONTENT, "badRequest"),
					() -> assertRefused(client.postText("[1]"), ConversationServlet.SC_UNPROCESSABLE_CONTENT, "badRequest"),
					() -> assertRefused(client.postText("{\"op\":\"" + "x".repeat(ConversationServlet.MAXIMUM_BODY_BYTES) + "\"}"),
											ConversationServlet.SC_UNPROCESSABLE_CONTENT,
											"badRequest"),
					() -> assertRefused(client.post(op(conversation, "fly")), ConversationServlet.SC_UNPROCESSABLE_CONTENT, "badRequest"),
					() -> assertRefused(client.post(Map.of("op", "observe")), ConversationServlet.SC_UNPROCESSABLE_CONTENT, "badRequest"),
					() -> assertRefused(client.post(noModule), ConversationServlet.SC_UNPROCESSABLE_CONTENT, "badRequest"),
					() -> assertRefused(client.post(noValue), ConversationServlet.SC_UNPROCESSABLE_CONTENT, "badRequest"));
	}

	@Test
	void anUnknownConversationHasEnded() {
		// a key alone names no current bean; a key and a bizId names a conversation that is not in the cache
		String key = UUID.randomUUID().toString();
		assertAll(() -> assertRefused(client.post(op(key, "observe")), HttpServletResponse.SC_CONFLICT, "conversationEnded"),
					() -> assertRefused(client.post(op(key + "x", "observe")), HttpServletResponse.SC_CONFLICT, "conversationEnded"));
	}

	@Test
	void aChangeAndABlurRerenderEachRunPreRerender() throws Exception {
		Map<String, Object> opened = ok(client.post(open("RerenderFixture")));
		Map<String, Object> set = ok(client.set(c(opened), "weekEndingDate", "2026-12-13"));
		assertAll(() -> assertEquals("2026-12-13", value(set, "weekEndingDate")),
					() -> assertEquals(2, RerenderFixtureBizlet.rerenders(bizId(opened))));
	}

	@Test
	void aLookupWithNoQueryOffersWhatTheDefaultQueryLists() throws Exception {
		LookupDescription offered = saveLookupDescription();
		String conversation = client.conversation(KITCHEN_SINK_DOCUMENT);
		MockHttpServletResponse missing = client.set(conversation, "lookupDescription", StateUtil.createToken());
		Map<String, Object> picked = ok(client.set(conversation, "lookupDescription", offered.getBizId()));
		Map<String, Object> cleared = ok(client.set(c(picked), "lookupDescription", null));
		assertAll(() -> assertRefused(missing, HttpServletResponse.SC_FORBIDDEN, "notOffered"),
					() -> assertEquals(offered.getBizId(), value(picked, "lookupDescription")),
					() -> assertNull(value(cleared, "lookupDescription")));
	}

	@Test
	void aModelLookupOffersWhatItsModelLists() throws Exception {
		LookupDescription offered = saveLookupDescription();
		String conversation = client.conversation("ModelLookupFixture");
		MockHttpServletResponse missing = client.set(conversation, "selection", StateUtil.createToken());
		Map<String, Object> picked = ok(client.set(conversation, "selection", offered.getBizId()));
		// the single selection's picked handler rerenders
		Map<String, Object> rerendered = ok(client.set(c(picked), "singleSelection", offered.getBizId()));
		assertAll(() -> assertRefused(missing, HttpServletResponse.SC_FORBIDDEN, "notOffered"),
					() -> assertEquals(offered.getBizId(), value(picked, "selection")),
					() -> assertEquals("LookupValuesModel", field(picked, "selection").get("lookup")),
					() -> assertEquals(offered.getBizId(), value(rerendered, "singleSelection")));
	}

	@Test
	void unsupportedTypesAndTransientSavesAreRefused() throws Exception {
		String conversation = client.conversation(KITCHEN_SINK_DOCUMENT);
		Map<String, Object> observed = ok(client.post(op(conversation, "observe")));
		assertAll(() -> assertRefused(client.get(conversation, "contentImage"), ConversationServlet.SC_UNPROCESSABLE_CONTENT, "unsupported"),
					() -> assertRefused(client.set(conversation, "contentImage", null), ConversationServlet.SC_UNPROCESSABLE_CONTENT, "unsupported"),
					() -> assertTrue(field(observed, "contentImage").containsKey("type"), "shown without a value"),
					() -> assertFalse(field(observed, "contentImage").containsKey("value"), "shown without a value"),
					() -> assertRefused(client.post(op(conversation, "save")), ConversationServlet.SC_UNPROCESSABLE_CONTENT, "unsupported"));
	}

	@Test
	void anActionThatIsNotServerSideIsRefused() throws Exception {
		String conversation = client.conversation(ACTIONS_FIXTURE);
		// a download action is offered on the toolbar, but it is prepared and fetched, not run
		assertRefused(client.post(op(conversation, "action", "name", "DownloadOnce")), ConversationServlet.SC_UNPROCESSABLE_CONTENT, "unsupported");
	}

	@Test
	void theGrowlsOfAnActionAreObserved() throws Exception {
		String conversation = c(ok(client.post(open("admin", "ControlPanel", null))));
		conversation = client.setOk(conversation, "selectedCache", UtilImpl.CONVERSATION_CACHE.getName());
		Map<String, Object> evicted = ok(client.post(op(conversation, "action", "name", "EvictSelectedCache")));
		assertTrue(String.valueOf(evicted.get("messages")).contains(UtilImpl.CONVERSATION_CACHE.getName()), evicted.toString());
	}

	@Test
	void aConcurrentRequestOnOneConversationIsRefusedAsBusy() throws Exception {
		String conversation = client.conversation(ACTIONS_FIXTURE);
		CountDownLatch writing = new CountDownLatch(1);
		CountDownLatch release = new CountDownLatch(1);
		// the first request holds the conversation while it writes its answer
		MockHttpServletResponse held = new MockHttpServletResponse() {
			@Override
			@SuppressWarnings("resource") // the response owns its writer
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
		MockHttpServletRequest first = client.request(client.json(op(conversation, "observe")));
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
			MockHttpServletResponse second = client.post(op(conversation, "observe"));
			release.countDown();
			running.get(30, TimeUnit.SECONDS);
			MockHttpServletResponse third = client.post(op(conversation, "observe"));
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
		String conversation = client.conversation("DialogsFixture");
		// the text's rerender asks a question, which the engine cannot ask
		DialogsStaticSingleton.setDefault();
		MockHttpServletResponse failed;
		try {
			failed = client.set(conversation, "text", "typed");
		}
		finally {
			DialogsStaticSingleton.set(new TestDialogs());
		}
		Map<String, Object> observed = ok(client.post(op(conversation, "observe")));
		assertAll(() -> assertRefused(failed, HttpServletResponse.SC_INTERNAL_SERVER_ERROR, "error"),
					() -> assertNull(value(observed, "text"), "the conversation keeps its last good state"));
	}

	// harness

	/** A response whose body cannot be written, as when the client has gone. */
	private static MockHttpServletResponse unwritable() {
		return new MockHttpServletResponse() {
			@Override
			public PrintWriter getWriter() throws UnsupportedEncodingException {
				throw new UnsupportedEncodingException("The client has gone");
			}
		};
	}

	private LookupDescription saveLookupDescription() {
		LookupDescription result = new DataBuilder().fixture(FixtureType.crud).build(KitchensinkDocument.LOOKUP_DESCRIPTION);
		return p.save(result);
	}

	/**
	 * A user with the role admin.BasicUser only.
	 */
	private static User basicUser() {
		AbstractPersistence persistence = AbstractPersistence.get();
		modules.admin.User.UserExtension user = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.USER);
		user.setUserName("conversation." + System.nanoTime());
		user.getGroups().clear();
		user.getRoles().clear();
		UserRole role = UserRole.newInstance();
		role.setRoleName("admin.BasicUser");
		user.addRolesElement(role);
		user = persistence.save(user);
		return Objects.requireNonNull(user.toMetaDataUser());
	}
}
