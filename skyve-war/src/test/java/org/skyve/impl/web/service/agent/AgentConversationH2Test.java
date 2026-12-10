package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyBoolean;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.argThat;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.spy;
import static org.skyve.impl.web.service.agent.AgentConversationClient.AGENT_USER;
import static org.skyve.impl.web.service.agent.AgentConversationClient.KITCHEN_SINK;
import static org.skyve.impl.web.service.agent.AgentConversationClient.args;
import static org.skyve.impl.web.service.agent.AgentConversationClient.assertRefused;
import static org.skyve.impl.web.service.agent.AgentConversationClient.bizId;
import static org.skyve.impl.web.service.agent.AgentConversationClient.c;
import static org.skyve.impl.web.service.agent.AgentConversationClient.field;
import static org.skyve.impl.web.service.agent.AgentConversationClient.ok;
import static org.skyve.impl.web.service.agent.AgentConversationClient.open;
import static org.skyve.impl.web.service.agent.AgentConversationClient.value;
import static org.skyve.impl.web.service.agent.AgentFixtures.DEV;

import java.io.IOException;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.UUID;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicReference;

import org.hibernate.engine.spi.SessionImplementor;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentConfirmation;
import org.skyve.agent.AgentPrincipal;
import org.skyve.dialog.Question;
import org.skyve.domain.Bean;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.ValidationException;
import org.skyve.impl.cache.StateUtil;
import org.skyve.impl.dialog.DialogsStaticSingleton;
import org.skyve.impl.metadata.model.AbstractAttribute;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.view.ActionImpl;
import org.skyve.impl.metadata.view.ViewImpl;
import org.skyve.impl.metadata.view.container.form.Form;
import org.skyve.impl.metadata.view.container.form.FormItem;
import org.skyve.impl.metadata.view.container.form.FormRow;
import org.skyve.impl.metadata.view.event.RerenderEventAction;
import org.skyve.impl.metadata.view.event.ServerSideActionEventAction;
import org.skyve.impl.metadata.view.widget.bound.input.TextField;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.persistence.hibernate.AbstractHibernatePersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.service.smartclient.SmartClientWebContext;
import org.skyve.metadata.MetaData;
import org.skyve.metadata.controller.ImplicitActionName;
import org.skyve.metadata.model.Attribute.Sensitivity;
import org.skyve.metadata.model.document.Bizlet;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.view.View.ViewType;
import org.skyve.persistence.DocumentQuery;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;
import org.skyve.web.WebContext;
import org.springframework.mock.web.MockHttpServletRequest;
import org.springframework.mock.web.MockHttpSession;

import modules.admin.User.UserExtension;
import modules.admin.domain.AgentToken;
import modules.kitchensink.RerenderFixture.RerenderFixtureBizlet;
import modules.kitchensink.domain.ActionsFixture;
import modules.kitchensink.domain.KitchensinkDocument;
import modules.kitchensink.domain.LookupDescription;
import modules.test.AbstractSkyveTest;
import util.TestDialogs;

/**
 * Drives the agent service's conversation tools for what does not depend on the agent fixture: the tools' arguments,
 * conversations that cannot be resumed, the per-conversation lock, rollback on an exception or an error, rerenders,
 * lookups by model and by the related document's default query, domain values and ranges, unsupported attribute types,
 * growls, and the most conversations an agent keeps.
 */
class AgentConversationH2Test extends AbstractSkyveTest {
	private static final String ACTIONS_FIXTURE = "ActionsFixture";
	private static final String KITCHEN_SINK_DOCUMENT = "KitchenSink";
	private static final String DIALOGS_FIXTURE = "DialogsFixture";
	private static final String TEXT = "text";
	private static final String TYPED = "typed";
	private static final String UNSUPPORTED = AgentRefusal.UNSUPPORTED;
	private static final String CONVERSATION_ENDED = AgentRefusal.CONVERSATION_ENDED;
	private static final String NOT_OFFERED = AgentRefusal.NOT_OFFERED;
	private static final String BAD_REQUEST = AgentRefusal.BAD_REQUEST;

	private boolean originalAccessControl;
	private boolean addedAgentRole;
	private AgentConversationClient client;

	/**
	 * Lets the customer's users use agents, switches access control off as the agent's user has no menu items that
	 * reach the fixtures' views, and makes a client for an agent of a user with the kitchen sink's role and DevOps.
	 */
	@BeforeEach
	void agentSession() {
		originalAccessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = false;
		addedAgentRole = AgentConversationClient.allowAgents(c);
		client = new AgentConversationClient(u, AgentFixtures.commit(AgentFixtures.user("agent" + System.nanoTime(), AGENT_USER, DEV, "admin.DevOps")));
	}

	/**
	 * Restores access control, the customer's agent roles and the test user on the persistence.
	 */
	@AfterEach
	void restore() {
		UtilImpl.ACCESS_CONTROL = originalAccessControl;
		AgentConversationClient.disallowAgents(c, addedAgentRole);
		AbstractPersistence.get().setUser(u);
	}

	/**
	 * Arguments the tools do not take, or of the wrong type, are refused as a bad request; a module, document or tool
	 * that does not exist is not found.
	 */
	@Test
	void malformedArgumentsAreRefused() {
		String conversation = client.conversation(ACTIONS_FIXTURE);
		Map<String, Object> noModule = open(ACTIONS_FIXTURE);
		noModule.remove(AgentToolNames.MODULE_KEY);
		Map<String, Object> numericBizId = open(ACTIONS_FIXTURE);
		numericBizId.put(Bean.DOCUMENT_ID, Long.valueOf(123));
		Map<String, Object> extra = open(ACTIONS_FIXTURE);
		extra.put("query", "qAll");
		assertAll(() -> assertRefused(client.open(numericBizId), BAD_REQUEST),
					() -> assertRefused(client.open(open(KITCHEN_SINK, "Nonexistent", null)), AgentRefusal.NOT_FOUND),
					() -> assertRefused(client.open(open("nonexistent", ACTIONS_FIXTURE, null)), AgentRefusal.NOT_FOUND),
					() -> assertRefused(client.open(noModule), BAD_REQUEST),
					() -> assertRefused(client.open(extra), BAD_REQUEST),
					() -> assertRefused(client.call("fly", args(conversation)), AgentRefusal.NOT_FOUND),
					() -> assertRefused(client.call(AgentToolNames.OBSERVE, Map.of()), BAD_REQUEST),
					() -> assertRefused(client.call(AgentToolNames.SET, args(conversation, AgentToolNames.BINDING_KEY, "eventText")), BAD_REQUEST),
					() -> assertRefused(client.call(AgentToolNames.SET, args(conversation)), BAD_REQUEST),
					() -> assertRefused(client.call(AgentToolNames.GET, args(conversation)), BAD_REQUEST),
					() -> assertRefused(client.call(AgentToolNames.ACTION, args(conversation)), BAD_REQUEST));
	}

	/**
	 * A secret attribute is never observed, set, read or found, even where the view shows it: it is refused as not on
	 * the view, so that its name is not confirmed.
	 */
	@Test
	void aSecretAttributeIsNotOnTheView() {
		AgentConversationClient changer = new AgentConversationClient(u, AgentFixtures.agentUser(AGENT_USER, AgentFixtures.BASIC_USER));
		Map<String, Object> opened = ok(changer.open(open("admin", "ChangePassword", null)));
		String conversation = c(opened);
		AgentAnswer set = changer.set(conversation, "newPassword", "Secret-Pa55word");
		AgentAnswer get = changer.get(conversation, "oldPassword");
		AgentAnswer find = changer.call(AgentToolNames.FIND, args(conversation, AgentToolNames.BINDING_KEY, "confirmPassword"));
		AgentAnswer absent = changer.get(conversation, "noSuchBinding");
		assertAll(() -> assertNull(field(opened, "oldPassword"), "not observed"),
					() -> assertNull(field(opened, "newPassword"), "not observed"),
					() -> assertNull(field(opened, "confirmPassword"), "not observed"),
					() -> assertRefused(set, "notOnView"),
					() -> assertRefused(get, "notOnView"),
					() -> assertRefused(find, "notOnView"),
					() -> assertEquals(absent.message().replace("noSuchBinding", "oldPassword"), get.message(), "as any binding not on the view"));
	}

	/**
	 * A user's password fields are secret: an administrator's agent that opens a user, whose view shows them to the
	 * administrator, neither observes, sets nor reads them.
	 */
	@Test
	void aUsersPasswordFieldsAreNotOnTheView() {
		UserExtension administrator = AgentFixtures.agentUser(AGENT_USER, "admin.SecurityAdministrator");
		AgentConversationClient admin = new AgentConversationClient(u, administrator);
		Map<String, Object> opened = ok(admin.open(open("admin", "User", administrator.getBizId())));
		String conversation = c(opened);
		AgentAnswer set = admin.set(conversation, "newPassword", "Secret-Pa55word");
		AgentAnswer expired = admin.set(conversation, "passwordExpired", Boolean.TRUE);
		AgentAnswer get = admin.get(conversation, "confirmPassword");
		assertAll(() -> assertEquals(administrator.getUserName(), value(opened, "userName"), "the user is open"),
					() -> assertNull(field(opened, "newPassword"), "not observed"),
					() -> assertNull(field(opened, "confirmPassword"), "not observed"),
					() -> assertNull(field(opened, "passwordExpired"), "not observed"),
					() -> assertNull(field(opened, "generatedPassword"), "not observed"),
					() -> assertRefused(set, "notOnView"),
					() -> assertRefused(expired, "notOnView"),
					() -> assertRefused(get, "notOnView"));
	}

	/**
	 * A bean application code puts in place of the conversation's is checked as the user's in the same call: a
	 * {@code preExecute} that answers an agent token, which no agent may open, is refused as not found when the
	 * conversation is opened, not on the next call.
	 */
	@Test
	void aBeanApplicationCodeSwapsInIsCheckedInTheSameCall() {
		Bizlet<Bean> swapper = new Bizlet<>() {
			@Override
			public Bean preExecute(ImplicitActionName actionName, Bean bean, Bean parentBean, WebContext webContext) {
				return AgentToken.newInstance();
			}
		};
		ProvidedRepository original = substituteBizlet(LookupDescription.DOCUMENT_NAME, swapper);
		AgentAnswer opened;
		try {
			opened = client.open(open(LookupDescription.MODULE_NAME, LookupDescription.DOCUMENT_NAME, null));
		}
		finally {
			ProvidedRepositoryFactory.set(original);
		}
		assertAll(() -> assertRefused(opened, AgentRefusal.NOT_FOUND),
					() -> assertEquals("There is no document AgentToken in module admin", opened.message()));
	}

	/**
	 * A view's title, and a field bound to bizKey, that read an attribute an agent may not see are not observed: on a
	 * view built in code titled by the bizKey, the title is the document's singular alias and the field has no value
	 * once the description the bizKey reads is secret; before that, both show the bizKey.
	 */
	@Test
	void aTitleOrBizKeyThatReadsASecretIsNotObserved() {
		LookupDescription saved = saveLookupDescription();
		ViewImpl view = new ViewImpl();
		view.setName(ViewType.edit.toString());
		view.setTitle("Lookup {bizKey}");
		Form form = new Form();
		addToForm(form, textField(Bean.BIZ_KEY));
		view.getContained().add(form);
		Document document = c.getModule(LookupDescription.MODULE_NAME).getDocument(c, LookupDescription.DOCUMENT_NAME);
		AbstractAttribute description = (AbstractAttribute) Objects.requireNonNull(document.getAttribute(LookupDescription.descriptionPropertyName));
		Sensitivity sensitivity = description.getSensitivity();
		ProvidedRepository original = substituteView(LookupDescription.DOCUMENT_NAME, view);
		Map<String, Object> described;
		Map<String, Object> secret;
		try {
			described = ok(client.open(open(LookupDescription.MODULE_NAME, LookupDescription.DOCUMENT_NAME, saved.getBizId())));
			description.setSensitivity(Sensitivity.secret);
			secret = ok(client.open(open(LookupDescription.MODULE_NAME, LookupDescription.DOCUMENT_NAME, saved.getBizId())));
		}
		finally {
			description.setSensitivity(sensitivity);
			ProvidedRepositoryFactory.set(original);
		}
		String bizKey = saved.getBizKey();
		Map<String, Object> secretBizKey = field(secret, Bean.BIZ_KEY);
		assertAll(() -> assertEquals("Lookup " + bizKey, described.get(AgentToolNames.TITLE_KEY)),
					() -> assertEquals(bizKey, value(described, Bean.BIZ_KEY)),
					() -> assertEquals("LookupDescription", secret.get(AgentToolNames.TITLE_KEY), "the singular alias"),
					() -> assertNotNull(secretBizKey, "the field is still observed"),
					() -> assertFalse(secretBizKey.containsKey(AgentToolNames.VALUE_KEY), "with no value: " + secretBizKey));
	}

	/**
	 * A change handler whose server event action names a built-in action (Save, on a view built in code), which the
	 * browser runs by name and the engine does not, is refused before anything is set.
	 */
	@Test
	void aServerEventActionThatRunsABuiltInActionIsRefused() {
		LookupDescription saved = saveLookupDescription();
		TextField describing = textField(LookupDescription.descriptionPropertyName);
		ServerSideActionEventAction save = new ServerSideActionEventAction();
		save.setActionName(ImplicitActionName.Save.name());
		describing.getChangedActions().add(save);
		ActionImpl saveAction = new ActionImpl();
		saveAction.setImplicitName(ImplicitActionName.Save);
		ViewImpl view = new ViewImpl();
		view.setName(ViewType.edit.toString());
		view.setTitle("Built-in");
		view.putAction(saveAction);
		Form form = new Form();
		addToForm(form, describing);
		view.getContained().add(form);
		ProvidedRepository original = substituteView(LookupDescription.DOCUMENT_NAME, view);
		AgentAnswer set;
		Map<String, Object> observed;
		try {
			String conversation = c(ok(client.open(open(LookupDescription.MODULE_NAME, LookupDescription.DOCUMENT_NAME, saved.getBizId()))));
			set = client.set(conversation, LookupDescription.descriptionPropertyName, TYPED);
			observed = ok(client.observe(conversation));
		}
		finally {
			ProvidedRepositoryFactory.set(original);
		}
		assertAll(() -> assertRefused(set, UNSUPPORTED),
					() -> assertEquals("description has event actions that run built-in actions: [Save]", set.message()),
					() -> assertEquals(saved.getDescription(), value(observed, LookupDescription.descriptionPropertyName), "nothing set"));
	}

	/**
	 * The agent's own tokens cannot be opened in a conversation, even by a user whose role may issue them: the
	 * document answers as one that does not exist.
	 */
	@Test
	void agentTokensCannotBeOpened() {
		AgentAnswer token = client.open(open("admin", "AgentToken", null));
		AgentAnswer missing = client.open(open("admin", "NoSuchDocument", null));
		assertAll(() -> assertRefused(token, AgentRefusal.NOT_FOUND),
					() -> assertEquals(missing.message().replace("NoSuchDocument", "AgentToken"), token.message()));
	}

	/**
	 * A key alone, an unknown key, a bizId that is none of the conversation's beans, or a web id too short to hold a key
	 * names a conversation that has ended.
	 */
	@Test
	void anUnknownConversationHasEnded() {
		// a key alone names no current bean; a key and a bizId names a conversation that is not in the cache
		String key = UUID.randomUUID().toString();
		// the agent's own conversation, with a bizId that names none of its beans
		String opened = AgentConversationClient.key(client.conversation(ACTIONS_FIXTURE));
		assertAll(() -> assertRefused(client.observe(key), CONVERSATION_ENDED),
					() -> assertRefused(client.observe(key + "x"), CONVERSATION_ENDED),
					() -> assertRefused(client.observe(opened + "x"), CONVERSATION_ENDED),
					() -> assertRefused(client.observe("short"), CONVERSATION_ENDED));
	}

	/**
	 * A conversation a user has open in a browser is in the browser's cache, not the agents', so it is not an agent's
	 * to drive.
	 */
	@Test
	void aBrowserConversationHasEnded() {
		MockHttpSession session = new MockHttpSession();
		session.setAttribute(WebContext.USER_SESSION_ATTRIBUTE_NAME, u);
		MockHttpServletRequest request = new MockHttpServletRequest("POST", "/smartedit");
		request.setSession(session);
		SmartClientWebContext browser = new SmartClientWebContext(UUID.randomUUID().toString(), request);
		browser.setConversation(AbstractPersistence.get());
		browser.setCurrentBean(ActionsFixture.newInstance());
		StateUtil.commitAndCacheConversation(browser);
		AbstractPersistence.get().setUser(u);
		assertRefused(client.observe(browser.getWebId()), CONVERSATION_ENDED);
	}

	/**
	 * A field with a change and a blur rerender runs preRerender for each, as the browser does.
	 */
	@Test
	void aChangeAndABlurRerenderEachRunPreRerender() {
		Map<String, Object> opened = ok(client.open(open("RerenderFixture")));
		Map<String, Object> set = ok(client.set(c(opened), "weekEndingDate", "2026-12-13"));
		assertAll(() -> assertEquals("2026-12-13", value(set, "weekEndingDate")),
					() -> assertEquals(2, RerenderFixtureBizlet.rerenders(bizId(opened))));
	}

	/**
	 * A lookup with no query offers what its document's default query lists, and can be cleared.
	 */
	@Test
	void aLookupWithNoQueryOffersWhatTheDefaultQueryLists() {
		String offered = saveLookupDescription().getBizId();
		String conversation = client.conversation(KITCHEN_SINK_DOCUMENT);
		AgentAnswer missing = client.set(conversation, "lookupDescription", StateUtil.createToken());
		Map<String, Object> picked = ok(client.set(conversation, "lookupDescription", offered));
		Map<String, Object> cleared = ok(client.set(c(picked), "lookupDescription", null));
		assertAll(() -> assertRefused(missing, NOT_OFFERED),
					() -> assertEquals(offered, value(picked, "lookupDescription")),
					() -> assertNull(value(cleared, "lookupDescription")));
	}

	/**
	 * A model lookup offers what its model lists, and its picked handler rerenders.
	 */
	@Test
	void aModelLookupOffersWhatItsModelLists() {
		String offered = saveLookupDescription().getBizId();
		String conversation = client.conversation("ModelLookupFixture");
		AgentAnswer missing = client.set(conversation, "selection", StateUtil.createToken());
		Map<String, Object> picked = ok(client.set(conversation, "selection", offered));
		// the single selection's picked handler rerenders
		Map<String, Object> rerendered = ok(client.set(c(picked), "singleSelection", offered));
		assertAll(() -> assertRefused(missing, NOT_OFFERED),
					() -> assertEquals(offered, value(picked, "selection")),
					() -> assertEquals("LookupValuesModel", field(picked, "selection").get("lookup")),
					() -> assertEquals(offered, value(rerendered, "singleSelection")));
	}

	/**
	 * A content attribute with no file reads as null and clears with null (phase 2b; before, it was refused), and
	 * saving the kitchen sink is refused {@code security}, changing nothing: its role may not create or update it, so the
	 * browsers show no Save (a transient document's own refusal, {@code unsupported}, is checked in
	 * {@code AgentConfirmH2Test}).
	 */
	@Test
	void anEmptyContentFieldReadsNullAndTransientSavesAreRefused() {
		String conversation = client.conversation(KITCHEN_SINK_DOCUMENT);
		Map<String, Object> observed = ok(client.observe(conversation));
		Map<String, Object> got = ok(client.get(conversation, "contentImage"));
		Map<String, Object> cleared = ok(client.set(conversation, "contentImage", null));
		AgentAnswer text = client.set(conversation, "contentImage", "a content id");
		AgentAnswer save = client.call(AgentToolNames.SAVE, args(conversation));
		Map<String, Object> after = ok(client.observe(conversation));
		Map<String, Object> image = field(observed, "contentImage");
		assertAll(() -> assertTrue(got.containsKey(AgentToolNames.VALUE_KEY), "got null"),
					() -> assertNull(got.get(AgentToolNames.VALUE_KEY), "got null"),
					() -> assertNull(field(cleared, "contentImage").get(AgentToolNames.VALUE_KEY), "cleared"),
					() -> assertRefused(text, UNSUPPORTED),
					() -> assertTrue(image.containsKey(AgentToolNames.VALUE_KEY), "shown as null"),
					() -> assertNull(image.get(AgentToolNames.VALUE_KEY), "shown as null"),
					() -> assertRefused(save, AgentRefusal.SECURITY),
					() -> assertEquals(observed.get(AgentConversationClient.FIELDS), after.get(AgentConversationClient.FIELDS), "the refusals changed nothing"),
					() -> assertEquals(Boolean.FALSE, after.get("persisted"), "nothing was saved"));
	}

	/**
	 * A download action, offered but prepared and fetched rather than run, is refused {@value AgentRefusal#UNSUPPORTED}.
	 */
	@Test
	void anActionThatIsNotServerSideIsRefused() {
		String conversation = client.conversation(ACTIONS_FIXTURE);
		// a download action is offered on the toolbar, but it is prepared and fetched, not run
		assertRefused(client.action(conversation, "DownloadOnce"), UNSUPPORTED);
	}

	/**
	 * The growls of an action are in the observation's messages; the action, which Skyve tags
	 * {@code human}, runs once the person confirms it.
	 */
	@Test
	void theGrowlsOfAnActionAreObserved() {
		String cacheName = UtilImpl.CONVERSATION_CACHE.getName();
		String conversation = c(ok(client.open(open("admin", "ControlPanel", null))));
		conversation = client.setOk(conversation, "selectedCache", cacheName);
		Map<String, Object> arguments = args(conversation, AgentToolNames.NAME_KEY, "EvictSelectedCache", AgentToolNames.CONFIRMED_KEY, Boolean.TRUE);
		AgentAnswer held = client.call(AgentToolNames.ACTION, arguments);
		assertRefused(held, AgentRefusal.HUMAN_CONFIRMATION_REQUIRED);
		AgentConfirmation asked = Objects.requireNonNull(held.confirmation(), "the person is asked");
		Map<String, Object> evicted = ok(client.confirm(asked.id(), AgentToolNames.ACTION, arguments));
		assertTrue(String.valueOf(evicted.get("messages")).contains(cacheName), evicted.toString());
	}

	/**
	 * A call on a conversation another call holds is refused as busy, rather than waiting; the conversation is free
	 * once the first call has answered.
	 */
	@Test
	void aConcurrentCallOnOneConversationIsRefusedAsBusy() throws Exception {
		String conversation = client.conversation(DIALOGS_FIXTURE);
		CountDownLatch asking = new CountDownLatch(1);
		CountDownLatch release = new CountDownLatch(1);
		// the first call holds the conversation while its rerender asks a question
		DialogsStaticSingleton.set(new TestDialogs() {
			@Override
			public String ask(Question question) {
				asking.countDown();
				try {
					assertTrue(release.await(30, TimeUnit.SECONDS), "released");
				}
				catch (InterruptedException e) {
					Thread.currentThread().interrupt();
					throw new IllegalStateException(e);
				}
				return super.ask(question);
			}
		});
		AgentPrincipal principal = client.principal();
		ExecutorService executor = Executors.newSingleThreadExecutor();
		try {
			Future<AgentAnswer> running = executor.submit(() -> {
				AbstractPersistence persistence = AbstractPersistence.get();
				persistence.setUser(principal.user());
				try {
					return EXT.getAgentService().call(principal, AgentToolNames.SET, args(conversation, AgentToolNames.BINDING_KEY, TEXT, AgentToolNames.VALUE_KEY, TYPED));
				}
				finally {
					persistence.commit(true);
				}
			});
			assertTrue(asking.await(30, TimeUnit.SECONDS), "the first call is holding the conversation");
			AgentAnswer second = client.observe(conversation);
			release.countDown();
			AgentAnswer first = running.get(30, TimeUnit.SECONDS);
			AgentAnswer third = client.observe(c(ok(first)));
			assertAll(() -> assertRefused(second, AgentRefusal.BUSY),
						() -> assertEquals(TYPED, value(ok(third), TEXT), "free once the first has answered"));
		}
		finally {
			release.countDown();
			executor.shutdownNow();
			DialogsStaticSingleton.set(new TestDialogs());
		}
	}

	/**
	 * A call whose conversation's transaction cannot be ended (its entity manager closed under it) still frees the
	 * conversation and gives the thread back the caller's persistence: the failure reaches the transport, and the next
	 * call on the conversation is answered, not refused as busy, with the conversation as it was.
	 */
	@Test
	void aCallWhoseTransactionCannotEndStillFreesTheConversation() {
		String conversation = client.conversation(DIALOGS_FIXTURE);
		AbstractPersistence caller = AbstractPersistence.get();
		// the text's rerender asks a question, in the conversation's persistence
		DialogsStaticSingleton.set(new TestDialogs() {
			@Override
			public String ask(Question question) {
				((AbstractHibernatePersistence) AbstractPersistence.get()).getEntityManager().close();
				return super.ask(question);
			}
		});
		try {
			assertThrows(RuntimeException.class, () -> client.set(conversation, TEXT, TYPED));
		}
		finally {
			DialogsStaticSingleton.set(new TestDialogs());
		}
		AbstractPersistence after = AbstractPersistence.get();
		AgentAnswer next = client.observe(conversation);
		assertAll(() -> assertSame(caller, after, "the caller's persistence is the thread's again"),
					() -> assertNull(value(ok(next), TEXT), "free, and as it was"));
	}

	/**
	 * A conversation call ends the caller's transaction, which has nothing left to do, before the conversation's
	 * begins, so that the call holds one database connection, not two.
	 */
	@Test
	void aConversationCallHoldsOneConnection() {
		String conversation = client.conversation(DIALOGS_FIXTURE);
		AbstractPersistence caller = AbstractPersistence.get();
		caller.begin();
		boolean connectedBefore = connected(caller);
		AtomicReference<Boolean> connectedDuring = new AtomicReference<>();
		// the text's rerender asks a question while the conversation's transaction runs
		DialogsStaticSingleton.set(new TestDialogs() {
			@Override
			public String ask(Question question) {
				connectedDuring.set(Boolean.valueOf(connected(caller)));
				return super.ask(question);
			}
		});
		try {
			ok(client.set(conversation, TEXT, TYPED));
		}
		finally {
			DialogsStaticSingleton.set(new TestDialogs());
		}
		assertAll(() -> assertTrue(connectedBefore, "a begun transaction holds a connection"),
					() -> assertEquals(Boolean.FALSE, connectedDuring.get(), "the caller's is released while the conversation runs"));
	}

	/**
	 * An exception that is not a refusal or Skyve's message reaches the transport, but the call is rolled back and
	 * the conversation kept as it was.
	 */
	@Test
	void anExceptionRollsBackAndLeavesTheConversationAsItWas() {
		String conversation = client.conversation(DIALOGS_FIXTURE);
		// the text's rerender asks a question, which the engine cannot ask
		DialogsStaticSingleton.setDefault();
		RuntimeException failed;
		try {
			failed = assertThrows(RuntimeException.class, () -> client.set(conversation, TEXT, TYPED));
		}
		finally {
			DialogsStaticSingleton.set(new TestDialogs());
		}
		Map<String, Object> observed = ok(client.observe(conversation));
		assertAll(() -> assertFalse(failed instanceof AgentRefusal, failed.toString()),
					() -> assertNull(value(observed, TEXT), "the conversation keeps its last good state"));
	}

	/**
	 * An error, rather than an exception, reaches the transport, but the call is still rolled back, undoing what it
	 * wrote to the database, and the conversation is freed and kept as it was.
	 */
	@Test
	void anErrorAlsoRollsBackAndLeavesTheConversationAsItWas() {
		String conversation = client.conversation(DIALOGS_FIXTURE);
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
			error = assertThrows(AssertionError.class, () -> client.set(conversation, TEXT, TYPED));
		}
		finally {
			DialogsStaticSingleton.set(new TestDialogs());
		}
		Map<String, Object> observed = ok(client.observe(conversation));
		long kept = lookupDescriptionsDescribedAs(written);
		assertAll(() -> assertEquals("Not an exception", error.getMessage()),
					() -> assertEquals(0, kept, "the record written before the error is rolled back"),
					() -> assertNull(value(observed, TEXT), "the conversation keeps its last good state"));
	}

	/**
	 * A checked exception of application code (a bizlet's methods may throw any exception) reaches the transport
	 * wrapped, naming the tool, and the call is rolled back, leaving the conversation as it was.
	 */
	@Test
	void aCheckedExceptionOfApplicationCodeReachesTheTransportWrapped() {
		String conversation = client.conversation(DIALOGS_FIXTURE);
		IOException checked = new IOException("The disk is full");
		// the text's rerender asks a question, which these dialogs answer with a checked exception
		DialogsStaticSingleton.set(new TestDialogs() {
			@Override
			public String ask(Question question) {
				return AgentConversationH2Test.<RuntimeException> sneakyThrow(checked);
			}
		});
		IllegalStateException wrapped;
		try {
			wrapped = assertThrows(IllegalStateException.class, () -> client.set(conversation, TEXT, TYPED));
		}
		finally {
			DialogsStaticSingleton.set(new TestDialogs());
		}
		Map<String, Object> observed = ok(client.observe(conversation));
		assertAll(() -> assertSame(checked, wrapped.getCause()),
					() -> assertEquals("The tool " + AgentToolNames.SET + " failed", wrapped.getMessage()),
					() -> assertNull(value(observed, TEXT), "the conversation keeps its last good state"));
	}

	/**
	 * An agent keeps at most {@value AgentConversations#MAX_PER_PRINCIPAL} conversations: opening another forgets the
	 * oldest, which then answers {@value AgentRefusal#CONVERSATION_ENDED}, while the next oldest carries on.
	 */
	@Test
	void anAgentForgetsItsOldestConversationBeyondTheMaximum() {
		String oldest = client.conversation(ACTIONS_FIXTURE);
		String second = client.conversation(ACTIONS_FIXTURE);
		for (int i = 2; i < AgentConversations.MAX_PER_PRINCIPAL; i++) {
			client.conversation(ACTIONS_FIXTURE);
		}
		Map<String, Object> atTheMaximum = ok(client.observe(oldest));
		client.conversation(ACTIONS_FIXTURE);
		AgentAnswer beyond = client.observe(oldest);
		AgentAnswer nextOldest = client.observe(second);
		assertAll(() -> assertEquals(oldest, c(atTheMaximum), "kept at the maximum"),
					() -> assertRefused(beyond, CONVERSATION_ENDED),
					() -> assertEquals(second, c(ok(nextOldest)), "the next oldest is kept"));
	}

	/**
	 * A visible input bound to an implicit attribute (bizKey, on a view built in code for a saved lookup description)
	 * is observed as read-only text, as the browser shows it, so the view can be opened and driven; a set or get of it
	 * is refused. The view offers no actions, so a save or delete is refused too.
	 */
	@Test
	void anImplicitBindingIsObservedAsReadOnlyText() {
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
			Map<String, Object> opened = ok(client.open(open(LookupDescription.MODULE_NAME, LookupDescription.DOCUMENT_NAME, saved.getBizId())));
			String conversation = c(opened);
			Map<String, Object> bizKey = field(opened, Bean.BIZ_KEY);
			AgentAnswer get = client.get(conversation, Bean.BIZ_KEY);
			AgentAnswer set = client.set(conversation, Bean.BIZ_KEY, TYPED);
			Map<String, Object> described = ok(client.set(conversation, LookupDescription.descriptionPropertyName, "Described"));
			String describedConversation = c(described);
			AgentAnswer save = client.call(AgentToolNames.SAVE, args(describedConversation));
			AgentAnswer delete = client.call(AgentToolNames.DELETE, args(describedConversation, AgentToolNames.CONFIRMED_KEY, Boolean.TRUE));
			assertAll(() -> assertEquals(ConversationEngine.IMPLICIT, bizKey.get(AgentToolNames.TYPE_KEY)),
						() -> assertEquals(saved.getBizKey(), bizKey.get(AgentToolNames.VALUE_KEY)),
						() -> assertEquals(Boolean.TRUE, bizKey.get("disabled")),
						() -> assertEquals(Boolean.FALSE, bizKey.get(AgentToolNames.REQUIRED_KEY)),
						() -> assertRefused(get, UNSUPPORTED),
						() -> assertRefused(set, UNSUPPORTED),
						() -> assertEquals("Described", value(described, LookupDescription.descriptionPropertyName)),
						() -> assertRefused(save, AgentRefusal.ACTION_NOT_OFFERED),
						() -> assertRefused(delete, AgentRefusal.ACTION_NOT_OFFERED));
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
	void aFocusRerenderRunsBeforeTheValueIsSet() {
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
			Map<String, Object> opened = ok(client.open(open("RerenderFixture")));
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
	void messagesAreAnsweredAsPlainText() {
		String conversation = client.conversation(DIALOGS_FIXTURE);
		// the text's rerender asks a question, which these dialogs answer with a validation failure
		DialogsStaticSingleton.set(new TestDialogs() {
			@Override
			public String ask(Question question) {
				throw new ValidationException(new Message("Tom & Jerry <b>said</b> a &lt; b"));
			}
		});
		AgentAnswer invalid;
		try {
			invalid = client.set(conversation, TEXT, TYPED);
		}
		finally {
			DialogsStaticSingleton.set(new TestDialogs());
		}
		Map<String, Object> detail = assertRefused(invalid, AgentRefusal.INVALID);
		assertAll(() -> assertEquals(List.of("Tom & Jerry said a < b"), detail.get(AgentRefusal.MESSAGES_KEY)),
					() -> assertEquals("Tom & Jerry said a < b", invalid.message()));
	}

	/**
	 * A combo or radio group takes only one of its domain values, whether the domain is constant, variant or dynamic,
	 * and can be cleared.
	 */
	@Test
	void aComboTakesOnlyItsDomainValues() {
		String conversation = client.conversation("ListAttributes");
		AgentAnswer constant = client.set(conversation, "constantDomain", "four");
		AgentAnswer variant = client.set(conversation, "variantDomain", "four");
		AgentAnswer dynamic = client.set(conversation, "dynamicDomain", "four");
		Map<String, Object> refused = ok(client.observe(conversation));
		conversation = client.setOk(conversation, "constantDomain", "one");
		conversation = client.setOk(conversation, "variantDomain", "two");
		Map<String, Object> offered = ok(client.set(conversation, "dynamicDomain", "three"));
		Map<String, Object> cleared = ok(client.set(c(offered), "constantDomain", null));
		assertAll(() -> assertRefused(constant, NOT_OFFERED),
					() -> assertRefused(variant, NOT_OFFERED),
					() -> assertRefused(dynamic, NOT_OFFERED),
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
	void aSliderTakesOnlyNumbersInItsRange() {
		String conversation = client.conversation("ConditionsFixture");
		conversation = client.setOk(conversation, "show", Boolean.TRUE);
		conversation = client.setOk(conversation, "allow", Boolean.TRUE);
		AgentAnswer above = client.set(conversation, "slider1", Long.valueOf(11));
		AgentAnswer below = client.set(conversation, "slider1", Long.valueOf(-1));
		Map<String, Object> refused = ok(client.observe(conversation));
		Map<String, Object> top = ok(client.set(conversation, "slider1", Long.valueOf(10)));
		assertAll(() -> assertRefused(above, AgentRefusal.OUT_OF_RANGE),
					() -> assertRefused(below, AgentRefusal.OUT_OF_RANGE),
					() -> assertNull(value(refused, "slider1"), "refused before assigning"),
					() -> assertEquals(Integer.valueOf(10), value(top, "slider1")));
	}

	// harness

	/** Throws a checked exception from code that declares none, as application code compiled elsewhere may. */
	@SuppressWarnings("unchecked")
	private static <E extends Throwable> String sneakyThrow(Throwable throwable) throws E {
		throw (E) throwable;
	}

	/**
	 * Makes the repository answer a bizlet built in code for a document; the caller restores the original.
	 *
	 * @param documentName the document whose bizlet is substituted
	 * @param bizlet the bizlet built in code
	 * @return the original repository
	 */
	private static ProvidedRepository substituteBizlet(String documentName, Bizlet<?> bizlet) {
		ProvidedRepository result = ProvidedRepositoryFactory.get();
		ProvidedRepository repository = spy(result);
		doReturn(bizlet).when(repository).getBizlet(any(),
													argThat(document -> documentName.equals(document.getName())),
													anyBoolean());
		ProvidedRepositoryFactory.set(repository);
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

	/** Saves and commits a lookup description, for the conversation's own persistence to read. */
	private static LookupDescription saveLookupDescription() {
		LookupDescription result = new DataBuilder().fixture(FixtureType.crud).build(KitchensinkDocument.LOOKUP_DESCRIPTION);
		return AgentFixtures.commit(result);
	}

	/**
	 * Indicates whether a persistence holds a database connection.
	 */
	@SuppressWarnings("resource") // the persistence's own session, which the persistence closes
	private static boolean connected(AbstractPersistence persistence) {
		SessionImplementor session = (SessionImplementor) ((AbstractHibernatePersistence) persistence).getSession();
		return session.getJdbcCoordinator().getLogicalConnection().isPhysicallyConnected();
	}
}
