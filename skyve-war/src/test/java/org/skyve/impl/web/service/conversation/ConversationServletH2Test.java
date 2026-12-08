package org.skyve.impl.web.service.conversation;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.argThat;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.spy;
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
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.UUID;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.TimeUnit;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.dialog.Question;
import org.skyve.domain.Bean;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.ValidationException;
import org.skyve.impl.cache.StateUtil;
import org.skyve.impl.dialog.DialogsStaticSingleton;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.view.ViewImpl;
import org.skyve.impl.metadata.view.container.form.Form;
import org.skyve.impl.metadata.view.container.form.FormItem;
import org.skyve.impl.metadata.view.container.form.FormRow;
import org.skyve.impl.metadata.view.event.RerenderEventAction;
import org.skyve.impl.metadata.view.widget.bound.input.TextField;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.service.smartclient.SmartClientWebContext;
import org.skyve.metadata.MetaData;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.user.User;
import org.skyve.metadata.view.View.ViewType;
import org.skyve.persistence.DocumentQuery;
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
import modules.kitchensink.domain.ActionsFixture;
import modules.kitchensink.domain.KitchensinkDocument;
import modules.kitchensink.domain.LookupDescription;
import modules.test.AbstractSkyveTest;
import util.TestDialogs;

/**
 * Drives the real {@link ConversationServlet} for what does not depend on the agent fixture: the gate, CSRF,
 * malformed requests, conversations the engine did not open, the per-conversation lock, rollback on an exception or an
 * error, rerenders, lookups by model and by the related document's default query, domain values and ranges,
 * unsupported attribute types and growls.
 */
class ConversationServletH2Test extends AbstractSkyveTest {
	private static final String ACTIONS_FIXTURE = "ActionsFixture";
	private static final String KITCHEN_SINK_DOCUMENT = "KitchenSink";
	private static final String FORBIDDEN = "forbidden";
	private static final String OBSERVE = "observe";
	private static final String UNSUPPORTED = "unsupported";
	private static final String CONVERSATION_ENDED = "conversationEnded";
	private static final String NOT_OFFERED = "notOffered";
	private static final String ACTION_NOT_OFFERED = "actionNotOffered";
	/** The length of a conversation's key, a UUID, which starts its web id. */
	private static final int KEY_LENGTH = 36;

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

	/**
	 * With the engine off, the gate refuses before it even looks the user up: a session the user does not know is not
	 * ended, as looking the user up would end it.
	 */
	@Test
	void theGateRefusesEveryRequestWhenTheEngineIsOff() {
		UtilImpl.CONVERSATION_ENGINE = false;
		MockHttpServletResponse post = client.post(open(ACTIONS_FIXTURE));
		MockHttpSession unknown = unknownSession();
		MockHttpServletRequest request = client.request("{}");
		request.setSession(unknown);
		MockHttpServletResponse unlooked = client.post(request);
		assertAll(() -> assertRefused(post, HttpServletResponse.SC_FORBIDDEN, FORBIDDEN),
					() -> assertNull(post.getHeader("X-CSRF-TOKEN"), "nothing else runs"),
					() -> assertRefused(unlooked, HttpServletResponse.SC_FORBIDDEN, FORBIDDEN),
					() -> assertFalse(unknown.isInvalid(), "the user was not looked up"));
	}

	@Test
	void theGateRefusesAUserWithoutTheRole() throws Exception {
		client.signIn(basicUser());
		assertRefused(client.post(open(ACTIONS_FIXTURE)), HttpServletResponse.SC_FORBIDDEN, FORBIDDEN);
	}

	@Test
	void theGateRefusesARequestWithNoSignedInUser() throws Exception {
		MockHttpServletRequest request = client.request("{}");
		request.setSession(null);
		request.setUserPrincipal(null);
		assertRefused(client.post(request), HttpServletResponse.SC_FORBIDDEN, FORBIDDEN);
	}

	@Test
	void theGateRefusesASessionTheUserDoesNotKnow() {
		MockHttpSession unknown = unknownSession();
		MockHttpServletRequest request = client.request("{}");
		request.setSession(unknown);
		MockHttpServletResponse response = client.post(request);
		assertAll(() -> assertRefused(response, HttpServletResponse.SC_FORBIDDEN, FORBIDDEN),
					() -> assertTrue(unknown.isInvalid(), "the unknown session is ended"));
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
		Map<String, Object> numericBizId = open(ACTIONS_FIXTURE);
		numericBizId.put(Bean.DOCUMENT_ID, Long.valueOf(123));
		assertAll(() -> assertRefused(client.post(numericBizId), HttpServletResponse.SC_UNPROCESSABLE_CONTENT, ConversationServlet.BAD_REQUEST),
					() -> assertRefused(client.post(open(ConversationClient.KITCHEN_SINK, "Nonexistent", null)), HttpServletResponse.SC_UNPROCESSABLE_CONTENT, ConversationServlet.BAD_REQUEST),
					() -> assertRefused(client.post(open("nonexistent", ACTIONS_FIXTURE, null)), HttpServletResponse.SC_UNPROCESSABLE_CONTENT, ConversationServlet.BAD_REQUEST),
					() -> assertRefused(client.postText("not json"), HttpServletResponse.SC_UNPROCESSABLE_CONTENT, ConversationServlet.BAD_REQUEST),
					() -> assertRefused(client.postText("[1]"), HttpServletResponse.SC_UNPROCESSABLE_CONTENT, ConversationServlet.BAD_REQUEST),
					() -> assertRefused(client.postText("{\"op\":\"" + "x".repeat(ConversationServlet.MAXIMUM_BODY_BYTES) + "\"}"),
											HttpServletResponse.SC_UNPROCESSABLE_CONTENT,
											ConversationServlet.BAD_REQUEST),
					() -> assertRefused(client.post(op(conversation, "fly")), HttpServletResponse.SC_UNPROCESSABLE_CONTENT, ConversationServlet.BAD_REQUEST),
					() -> assertRefused(client.post(Map.of("op", OBSERVE)), HttpServletResponse.SC_UNPROCESSABLE_CONTENT, ConversationServlet.BAD_REQUEST),
					() -> assertRefused(client.post(noModule), HttpServletResponse.SC_UNPROCESSABLE_CONTENT, ConversationServlet.BAD_REQUEST),
					() -> assertRefused(client.post(noValue), HttpServletResponse.SC_UNPROCESSABLE_CONTENT, ConversationServlet.BAD_REQUEST));
	}

	@Test
	void anUnknownConversationHasEnded() throws Exception {
		// a key alone names no current bean; a key and a bizId names a conversation that is not in the cache
		String key = UUID.randomUUID().toString();
		// the engine's own conversation, with a bizId that names none of its beans
		String opened = client.conversation(ACTIONS_FIXTURE).substring(0, key.length());
		assertAll(() -> assertRefused(client.post(op(key, OBSERVE)), HttpServletResponse.SC_CONFLICT, CONVERSATION_ENDED),
					() -> assertRefused(client.post(op(key + "x", OBSERVE)), HttpServletResponse.SC_CONFLICT, CONVERSATION_ENDED),
					() -> assertRefused(client.post(op(opened + "x", OBSERVE)), HttpServletResponse.SC_CONFLICT, CONVERSATION_ENDED));
	}

	/**
	 * A conversation the user has open in a browser, in the same session, is not the engine's to drive.
	 */
	@Test
	void aConversationTheEngineDidNotOpenHasEnded() throws Exception {
		SmartClientWebContext browser = new SmartClientWebContext(UUID.randomUUID().toString(), client.request(""));
		browser.setConversation(AbstractPersistence.get());
		browser.setCurrentBean(ActionsFixture.newInstance());
		StateUtil.commitAndCacheConversation(browser);
		AbstractPersistence.get().setUser(u);
		assertRefused(client.post(op(browser.getWebId(), OBSERVE)), HttpServletResponse.SC_CONFLICT, CONVERSATION_ENDED);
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
		String offered = saveLookupDescription().getBizId();
		String conversation = client.conversation(KITCHEN_SINK_DOCUMENT);
		MockHttpServletResponse missing = client.set(conversation, "lookupDescription", StateUtil.createToken());
		Map<String, Object> picked = ok(client.set(conversation, "lookupDescription", offered));
		Map<String, Object> cleared = ok(client.set(c(picked), "lookupDescription", null));
		assertAll(() -> assertRefused(missing, HttpServletResponse.SC_FORBIDDEN, NOT_OFFERED),
					() -> assertEquals(offered, value(picked, "lookupDescription")),
					() -> assertNull(value(cleared, "lookupDescription")));
	}

	@Test
	void aModelLookupOffersWhatItsModelLists() throws Exception {
		String offered = saveLookupDescription().getBizId();
		String conversation = client.conversation("ModelLookupFixture");
		MockHttpServletResponse missing = client.set(conversation, "selection", StateUtil.createToken());
		Map<String, Object> picked = ok(client.set(conversation, "selection", offered));
		// the single selection's picked handler rerenders
		Map<String, Object> rerendered = ok(client.set(c(picked), "singleSelection", offered));
		assertAll(() -> assertRefused(missing, HttpServletResponse.SC_FORBIDDEN, NOT_OFFERED),
					() -> assertEquals(offered, value(picked, "selection")),
					() -> assertEquals("LookupValuesModel", field(picked, "selection").get("lookup")),
					() -> assertEquals(offered, value(rerendered, "singleSelection")));
	}

	@Test
	void unsupportedTypesAndTransientSavesAreRefused() throws Exception {
		String conversation = client.conversation(KITCHEN_SINK_DOCUMENT);
		Map<String, Object> observed = ok(client.post(op(conversation, OBSERVE)));
		MockHttpServletResponse get = client.get(conversation, "contentImage");
		MockHttpServletResponse set = client.set(conversation, "contentImage", null);
		MockHttpServletResponse save = client.post(op(conversation, "save"));
		Map<String, Object> after = ok(client.post(op(conversation, OBSERVE)));
		Map<String, Object> image = field(observed, "contentImage");
		assertAll(() -> assertRefused(get, HttpServletResponse.SC_UNPROCESSABLE_CONTENT, UNSUPPORTED),
					() -> assertRefused(set, HttpServletResponse.SC_UNPROCESSABLE_CONTENT, UNSUPPORTED),
					() -> assertTrue(image.containsKey("type"), "shown without a value"),
					() -> assertFalse(image.containsKey("value"), "shown without a value"),
					() -> assertRefused(save, HttpServletResponse.SC_UNPROCESSABLE_CONTENT, UNSUPPORTED),
					() -> assertEquals(observed.get("fields"), after.get("fields"), "the refusals changed nothing"),
					() -> assertEquals(Boolean.FALSE, after.get("persisted"), "nothing was saved"));
	}

	@Test
	void anActionThatIsNotServerSideIsRefused() throws Exception {
		String conversation = client.conversation(ACTIONS_FIXTURE);
		// a download action is offered on the toolbar, but it is prepared and fetched, not run
		assertRefused(client.post(op(conversation, "action", "name", "DownloadOnce")), HttpServletResponse.SC_UNPROCESSABLE_CONTENT, UNSUPPORTED);
	}

	@Test
	void theGrowlsOfAnActionAreObserved() throws Exception {
		String cacheName = UtilImpl.CONVERSATION_CACHE.getName();
		String conversation = c(ok(client.post(open("admin", "ControlPanel", null))));
		conversation = client.setOk(conversation, "selectedCache", cacheName);
		Map<String, Object> evicted = ok(client.post(op(conversation, "action", "name", "EvictSelectedCache")));
		assertTrue(String.valueOf(evicted.get("messages")).contains(cacheName), evicted.toString());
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
		MockHttpServletRequest first = client.request(client.json(op(conversation, OBSERVE)));
		ExecutorService executor = Executors.newSingleThreadExecutor();
		try {
			Future<?> running = executor.submit(() -> new ConversationServlet().doPost(first, held));
			assertTrue(writing.await(30, TimeUnit.SECONDS), "the first request is holding the conversation");
			MockHttpServletResponse second = client.post(op(conversation, OBSERVE));
			release.countDown();
			running.get(30, TimeUnit.SECONDS);
			MockHttpServletResponse third = client.post(op(conversation, OBSERVE));
			assertAll(() -> assertRefused(second, HttpServletResponse.SC_CONFLICT, "busy"),
						() -> assertEquals(HttpServletResponse.SC_OK, held.getStatus(), held.getContentAsString()),
						() -> assertEquals(HttpServletResponse.SC_OK, third.getStatus(), "free once the first has answered"));
		}
		finally {
			release.countDown();
			executor.shutdownNow();
		}
	}

	/**
	 * An answer that cannot be written, as when the client has gone, is logged rather than thrown to the container; the
	 * operation itself ran.
	 */
	@Test
	void anAnswerThatCannotBeWrittenIsLoggedNotThrown() {
		MockHttpServletResponse post = unwritable();
		new ConversationServlet().doPost(client.request(client.json(open(ACTIONS_FIXTURE))), post);
		AbstractPersistence.get().setUser(u);
		assertEquals(HttpServletResponse.SC_OK, post.getStatus(), "the open ran; only its answer was lost");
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
		Map<String, Object> observed = ok(client.post(op(conversation, OBSERVE)));
		assertAll(() -> assertRefused(failed, HttpServletResponse.SC_INTERNAL_SERVER_ERROR, "error"),
					() -> assertNull(value(observed, "text"), "the conversation keeps its last good state"));
	}

	/**
	 * An error, rather than an exception, reaches the container, but the request is still rolled back, undoing what it
	 * wrote to the database, and the conversation is freed and kept as it was.
	 */
	@Test
	void anErrorAlsoRollsBackAndLeavesTheConversationAsItWas() throws Exception {
		String conversation = client.conversation("DialogsFixture");
		String written = UUID.randomUUID().toString();
		// the text's rerender asks a question, which these dialogs answer by writing a record, then with an error
		DialogsStaticSingleton.set(new TestDialogs() {
			@Override
			public String ask(Question question) {
				LookupDescription description = new DataBuilder().fixture(FixtureType.crud).build(KitchensinkDocument.LOOKUP_DESCRIPTION);
				description.setDescription(written);
				CORE.getPersistence().save(description);
				throw new AssertionError("Not an exception");
			}
		});
		AssertionError error;
		try {
			error = assertThrows(AssertionError.class, () -> client.set(conversation, "text", "typed"));
		}
		finally {
			DialogsStaticSingleton.set(new TestDialogs());
		}
		Map<String, Object> observed = ok(client.post(op(conversation, OBSERVE)));
		long kept = lookupDescriptionsDescribedAs(written);
		assertAll(() -> assertEquals("Not an exception", error.getMessage()),
					() -> assertEquals(0, kept, "the record written before the error is rolled back"),
					() -> assertNull(value(observed, "text"), "the conversation keeps its last good state"));
	}

	/**
	 * A session remembers at most {@value ConversationServlet#MAXIMUM_OPENED} conversations the engine opened: opening
	 * another forgets the oldest, which can then no longer be resumed. The remembered keys are read from the session,
	 * as the tests' conversations cache holds only ten conversations, so a resume cannot tell forgetting from eviction.
	 */
	@Test
	void aSessionForgetsItsOldestConversationBeyondTheMaximum() throws Exception {
		String oldest = key(client.conversation(ACTIONS_FIXTURE));
		String second = key(client.conversation(ACTIONS_FIXTURE));
		for (int i = 2; i < ConversationServlet.MAXIMUM_OPENED; i++) {
			client.conversation(ACTIONS_FIXTURE);
		}
		Set<?> atTheMaximum = opened();
		String newest = key(client.conversation(ACTIONS_FIXTURE));
		Set<?> beyond = opened();
		assertAll(() -> assertEquals(ConversationServlet.MAXIMUM_OPENED, atTheMaximum.size()),
					() -> assertTrue(atTheMaximum.contains(oldest), "kept at the maximum"),
					() -> assertEquals(ConversationServlet.MAXIMUM_OPENED, beyond.size()),
					() -> assertFalse(beyond.contains(oldest), "the oldest is forgotten"),
					() -> assertTrue(beyond.contains(second), "the next oldest is kept"),
					() -> assertTrue(beyond.contains(newest), "the newest is kept"));
	}

	/**
	 * A visible input bound to an implicit attribute (bizKey, on a view built in code for a saved lookup description)
	 * is observed as read-only text, as the browser shows it, so the view can be opened and driven; a set or get of it
	 * is refused. The view offers no actions, so a save or delete is refused too.
	 */
	@Test
	void anImplicitBindingIsObservedAsReadOnlyText() throws Exception {
		LookupDescription saved = saveLookupDescription();
		ViewImpl view = new ViewImpl();
		view.setName(ViewType.edit.toString());
		view.setTitle("Implicit");
		Form form = new Form();
		addToForm(form, textField(Bean.BIZ_KEY));
		addToForm(form, textField(LookupDescription.descriptionPropertyName));
		view.getContained().add(form);
		ProvidedRepository original = substituteView(LookupDescription.DOCUMENT_NAME, view);
		try {
			Map<String, Object> opened = ok(client.post(open(LookupDescription.MODULE_NAME, LookupDescription.DOCUMENT_NAME, saved.getBizId())));
			String conversation = c(opened);
			Map<String, Object> bizKey = field(opened, Bean.BIZ_KEY);
			MockHttpServletResponse get = client.get(conversation, Bean.BIZ_KEY);
			MockHttpServletResponse set = client.set(conversation, Bean.BIZ_KEY, "typed");
			Map<String, Object> described = ok(client.set(conversation, LookupDescription.descriptionPropertyName, "Described"));
			String describedConversation = c(described);
			MockHttpServletResponse save = client.post(op(describedConversation, "save"));
			MockHttpServletResponse delete = client.post(op(describedConversation, "delete"));
			assertAll(() -> assertEquals(ConversationEngine.IMPLICIT, bizKey.get("type")),
						() -> assertEquals(saved.getBizKey(), bizKey.get("value")),
						() -> assertEquals(Boolean.TRUE, bizKey.get("disabled")),
						() -> assertEquals(Boolean.FALSE, bizKey.get("required")),
						() -> assertRefused(get, HttpServletResponse.SC_UNPROCESSABLE_CONTENT, UNSUPPORTED),
						() -> assertRefused(set, HttpServletResponse.SC_UNPROCESSABLE_CONTENT, UNSUPPORTED),
						() -> assertEquals("Described", value(described, LookupDescription.descriptionPropertyName)),
						() -> assertRefused(save, HttpServletResponse.SC_FORBIDDEN, ACTION_NOT_OFFERED),
						() -> assertRefused(delete, HttpServletResponse.SC_FORBIDDEN, ACTION_NOT_OFFERED));
		}
		finally {
			ProvidedRepositoryFactory.set(original);
		}
	}

	/**
	 * A set first runs the input's focus handlers, as the browser focuses an input before typing in it: on a view built
	 * in code, as no fixture view has a server focus handler, Week Ending Date rerenders only when focused, so a set
	 * rerenders once.
	 */
	@Test
	void aFocusRerenderRunsBeforeTheValueIsSet() throws Exception {
		TextField weekEndingDate = textField("weekEndingDate");
		weekEndingDate.getFocusActions().add(new RerenderEventAction());
		ViewImpl view = new ViewImpl();
		view.setName(ViewType.edit.toString());
		view.setTitle("Focus");
		Form form = new Form();
		addToForm(form, weekEndingDate);
		view.getContained().add(form);
		ProvidedRepository original = substituteView("RerenderFixture", view);
		try {
			Map<String, Object> opened = ok(client.post(open("RerenderFixture")));
			Map<String, Object> set = ok(client.set(c(opened), "weekEndingDate", "2026-12-13"));
			assertAll(() -> assertEquals("2026-12-13", value(set, "weekEndingDate")),
						() -> assertEquals(1, RerenderFixtureBizlet.rerenders(bizId(opened))));
		}
		finally {
			ProvidedRepositoryFactory.set(original);
		}
	}

	/**
	 * Skyve's messages are markup; an agent gets their plain text: a question's validation failure with an ampersand,
	 * an element and an escaped angle bracket answers with the text the browser would show.
	 */
	@Test
	void messagesAreAnsweredAsPlainText() throws Exception {
		String conversation = client.conversation("DialogsFixture");
		// the text's rerender asks a question, which these dialogs answer with a validation failure
		DialogsStaticSingleton.set(new TestDialogs() {
			@Override
			public String ask(Question question) {
				throw new ValidationException(new Message("Tom & Jerry <b>said</b> a &lt; b"));
			}
		});
		MockHttpServletResponse invalid;
		try {
			invalid = client.set(conversation, "text", "typed");
		}
		finally {
			DialogsStaticSingleton.set(new TestDialogs());
		}
		Map<String, Object> error = assertRefused(invalid, HttpServletResponse.SC_UNPROCESSABLE_CONTENT, "invalid");
		assertEquals(List.of("Tom & Jerry said a < b"), error.get("messages"));
	}

	/**
	 * A combo or radio group takes only one of its domain values, whether the domain is constant, variant or dynamic,
	 * and can be cleared.
	 */
	@Test
	void aComboTakesOnlyItsDomainValues() throws Exception {
		String conversation = client.conversation("ListAttributes");
		MockHttpServletResponse constant = client.set(conversation, "constantDomain", "four");
		MockHttpServletResponse variant = client.set(conversation, "variantDomain", "four");
		MockHttpServletResponse dynamic = client.set(conversation, "dynamicDomain", "four");
		Map<String, Object> refused = ok(client.post(op(conversation, OBSERVE)));
		conversation = client.setOk(conversation, "constantDomain", "one");
		conversation = client.setOk(conversation, "variantDomain", "two");
		Map<String, Object> offered = ok(client.set(conversation, "dynamicDomain", "three"));
		Map<String, Object> cleared = ok(client.set(c(offered), "constantDomain", null));
		assertAll(() -> assertRefused(constant, HttpServletResponse.SC_FORBIDDEN, NOT_OFFERED),
					() -> assertRefused(variant, HttpServletResponse.SC_FORBIDDEN, NOT_OFFERED),
					() -> assertRefused(dynamic, HttpServletResponse.SC_FORBIDDEN, NOT_OFFERED),
					() -> assertNull(value(refused, "constantDomain"), "refused before assigning"),
					() -> assertNull(value(refused, "variantDomain"), "refused before assigning"),
					() -> assertNull(value(refused, "dynamicDomain"), "refused before assigning"),
					() -> assertEquals("one", value(offered, "constantDomain")),
					() -> assertEquals("two", value(offered, "variantDomain")),
					() -> assertEquals("three", value(offered, "dynamicDomain")),
					() -> assertNull(value(cleared, "constantDomain"), "cleared"),
					() -> assertEquals("two", value(cleared, "variantDomain")));
	}

	/**
	 * A slider takes only a number from its minimum to its maximum.
	 */
	@Test
	void aSliderTakesOnlyNumbersInItsRange() throws Exception {
		String conversation = client.conversation("ConditionsFixture");
		conversation = client.setOk(conversation, "show", Boolean.TRUE);
		conversation = client.setOk(conversation, "allow", Boolean.TRUE);
		MockHttpServletResponse above = client.set(conversation, "slider1", Long.valueOf(11));
		MockHttpServletResponse below = client.set(conversation, "slider1", Long.valueOf(-1));
		Map<String, Object> refused = ok(client.post(op(conversation, OBSERVE)));
		Map<String, Object> top = ok(client.set(conversation, "slider1", Long.valueOf(10)));
		assertAll(() -> assertRefused(above, HttpServletResponse.SC_FORBIDDEN, "outOfRange"),
					() -> assertRefused(below, HttpServletResponse.SC_FORBIDDEN, "outOfRange"),
					() -> assertNull(value(refused, "slider1"), "refused before assigning"),
					() -> assertEquals(Long.valueOf(10), value(top, "slider1")));
	}

	// harness

	/** A session with the test user in it that the login never registered, as for a session the user does not know. */
	private MockHttpSession unknownSession() {
		MockHttpSession result = new MockHttpSession();
		result.setAttribute(WebContext.USER_SESSION_ATTRIBUTE_NAME, u);
		return result;
	}

	/**
	 * Makes the repository answer a view built in code for a document's views; the caller restores the original.
	 *
	 * @param documentName the document whose views are substituted
	 * @param view the view built in code
	 * @return the original repository
	 */
	private static ProvidedRepository substituteView(String documentName, ViewImpl view) {
		ProvidedRepository result = ProvidedRepositoryFactory.get();
		ProvidedRepository repository = spy(result);
		doReturn(view).when(repository).getView(anyString(),
												any(),
												argThat(document -> documentName.equals(document.getName())),
												anyString());
		ProvidedRepositoryFactory.set(repository);
		return result;
	}

	/** A response whose writer cannot be had, as when the client has gone. */
	private static MockHttpServletResponse unwritable() {
		return new MockHttpServletResponse() {
			@Override
			public PrintWriter getWriter() throws UnsupportedEncodingException {
				throw new UnsupportedEncodingException("The client has gone");
			}
		};
	}

	/** Builds a text field for a binding. */
	private static TextField textField(String binding) {
		TextField result = new TextField();
		result.setBinding(binding);
		return result;
	}

	/** Adds a widget to a form, in a row of its own. */
	private static void addToForm(Form form, MetaData widget) {
		FormItem item = new FormItem();
		item.setWidget(widget);
		FormRow row = new FormRow();
		row.getItems().add(item);
		form.getRows().add(row);
	}

	/** Returns the key that starts a conversation's web id. */
	private static String key(String conversation) {
		return conversation.substring(0, KEY_LENGTH);
	}

	/** Returns the keys of the conversations the engine opened in the client's session. */
	private Set<?> opened() {
		return (Set<?>) client.session().getAttribute(ConversationServlet.OPENED_ATTRIBUTE_NAME);
	}

	/** Counts, in a transaction of its own, the lookup descriptions with a description. */
	private long lookupDescriptionsDescribedAs(String description) {
		AbstractPersistence persistence = AbstractPersistence.get();
		persistence.setUser(u);
		persistence.begin();
		persistence.evictAllCached();
		DocumentQuery query = persistence.newDocumentQuery(LookupDescription.MODULE_NAME, LookupDescription.DOCUMENT_NAME);
		query.getFilter().addEquals(LookupDescription.descriptionPropertyName, description);
		long result = query.beanResults().size();
		persistence.commit(true);
		// the commit closed that persistence; the thread's next one is the test's
		AbstractPersistence.get().setUser(u);
		return result;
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
