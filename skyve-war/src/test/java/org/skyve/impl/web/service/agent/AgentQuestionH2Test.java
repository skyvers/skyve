package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.skyve.impl.web.service.agent.AgentConversationClient.AGENT_USER;
import static org.skyve.impl.web.service.agent.AgentConversationClient.KITCHEN_SINK;
import static org.skyve.impl.web.service.agent.AgentConversationClient.args;
import static org.skyve.impl.web.service.agent.AgentConversationClient.assertRefused;
import static org.skyve.impl.web.service.agent.AgentConversationClient.bizId;
import static org.skyve.impl.web.service.agent.AgentConversationClient.c;
import static org.skyve.impl.web.service.agent.AgentConversationClient.ok;
import static org.skyve.impl.web.service.agent.AgentConversationClient.open;
import static org.skyve.impl.web.service.agent.AgentConversationClient.value;
import static org.skyve.impl.web.service.agent.AgentFixtures.DEV;
import static org.skyve.impl.web.service.agent.AgentFixtures.agentUser;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.function.UnaryOperator;

import org.apache.commons.lang3.exception.ExceptionUtils;
import org.ehcache.Cache;
import org.hibernate.internal.util.SerializationHelper;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentConfirmation;
import org.skyve.agent.AgentQuestion;
import org.skyve.dialog.Question;
import org.skyve.domain.Bean;
import org.skyve.domain.PersistentBean;
import org.skyve.impl.dialog.DialogsStaticSingleton;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.WebContainer;
import org.skyve.impl.web.service.agent.AgentWebContext.PendingQuestion;
import org.skyve.metadata.controller.AgentPolicy;
import org.skyve.metadata.controller.ImplicitActionName;
import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.metadata.model.document.Bizlet;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.view.View.ViewType;
import org.skyve.persistence.Persistence;
import org.skyve.web.WebContext;
import org.springframework.mock.web.MockHttpServletRequest;
import org.springframework.mock.web.MockHttpServletResponse;

import modules.admin.User.UserExtension;
import modules.kitchensink.domain.AgentFixtureCategory;
import modules.kitchensink.domain.AgentGridFixture;
import modules.kitchensink.domain.DialogsFixture;
import modules.kitchensink.domain.DialogsFixtureRow;
import modules.kitchensink.domain.InlineGrid;
import modules.test.AbstractSkyveTest;
import util.TestDialogs;

/**
 * Drives the kitchen sink's dialogs fixture through the agent service with the request-based dialogs, as the agent
 * service runs over MCP: each of its server-side questions (once, twice, yes or no, on save, on delete, on a rerender,
 * from a change handler, from a grid's remove and a zoom out) is refused {@value AgentRefusal#QUESTION_PENDING} with
 * the question, keeps nothing of the call's transaction, and is answered by the agent ({@value AgentToolNames#ANSWER}) or the person
 * ({@link org.skyve.agent.AgentService#answer}), which runs the call again with the outcome the browser gives; while it
 * waits, the conversation refuses every call that would change it; an answer for another question, conversation or
 * call, an expired, used or cancelled question, or a code that is not one of its buttons is refused, and a request's
 * own answers parameter answers nothing; an answer's replay that reaches a {@code human} action is held for the person;
 * work the asking code started outside its transaction is not undone; and a question
 * where the browsers cannot ask (open, a list grid's record opening, while the result is observed, postRender,
 * after a commit) fails loudly.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class AgentQuestionH2Test extends AbstractSkyveTest {
	private static final String DIALOGS_FIXTURE = DialogsFixture.DOCUMENT_NAME;
	private static final String ROW_DOCUMENT = DialogsFixtureRow.DOCUMENT_NAME;
	private static final String GRID_FIXTURE = AgentGridFixture.DOCUMENT_NAME;
	private static final String TEXT = DialogsFixture.textPropertyName;
	private static final String ACTION_TEXT = DialogsFixture.actionTextPropertyName;
	private static final String ASK_ON_SAVE = DialogsFixture.askOnSavePropertyName;
	private static final String OUTCOME = DialogsFixture.outcomePropertyName;
	private static final String ROWS = DialogsFixture.rowsPropertyName;
	private static final String NAME = DialogsFixtureRow.namePropertyName;
	private static final String ASK_ONCE = "AskOnce";
	private static final String PENDING = AgentRefusal.QUESTION_PENDING;
	private static final String EXPIRED = AgentRefusal.CONFIRMATION_EXPIRED;
	private static final String OK = "OK";
	private static final String CANCEL = "CANCEL";
	/** The agent grid fixture's list grid of categories that opens its records in the conversation. */
	private static final String LISTED_CATEGORIES = "qAgentFixtureCategories#3";

	/**
	 * The fixture's view with Text's change handlers rerendering (where the bizlet asks) and then running the follower,
	 * the kitchen sink's Ask Every Run, which the tests replace, as the role grants it.
	 */
	private static final String FOLLOWER_VIEW = """
			<form>
				<column />
				<row>
					<item>
						<textField binding="text">
							<onChangedHandlers>
								<rerender clientValidation="false" />
								<server action="AskEveryRun" />
							</onChangedHandlers>
						</textField>
					</item>
				</row>
				<row>
					<item>
						<textField binding="outcome" enabled="false" />
					</item>
				</row>
			</form>
			<actions>
				<defaults />
				<action className="AskEveryRun" displayName="Follower" />
			</actions>""";

	/**
	 * The agent grid fixture's edit view, whose Lock Rows runs Lookup Edited, which the test replaces with an action
	 * that asks and then puts a fixture that is not yet created in place.
	 */
	private static final String GRID_EDIT_VIEW = """
			<form>
				<column />
				<row>
					<item>
						<checkBox binding="lockRows" triState="false">
							<onChangedHandlers>
								<server action="LookupEdited" />
							</onChangedHandlers>
						</checkBox>
					</item>
				</row>
				<row>
					<item>
						<textField binding="name" />
					</item>
				</row>
			</form>
			<actions>
				<defaults />
				<action className="HumanAction" displayName="Human Action" inActionPanel="false" />
				<action className="LookupEdited" displayName="Lookup Edited" inActionPanel="false" />
			</actions>""";

	/**
	 * The agent grid fixture's create view, whose Name runs Human Action (tagged {@code human}): reached only at run
	 * time, once the fixture in place is not yet created.
	 */
	private static final String GRID_CREATE_VIEW = """
			<form>
				<column />
				<row>
					<item>
						<checkBox binding="lockRows" triState="false" />
					</item>
				</row>
				<row>
					<item>
						<textField binding="name">
							<onChangedHandlers>
								<server action="HumanAction" />
							</onChangedHandlers>
						</textField>
					</item>
				</row>
				<row>
					<item>
						<textField binding="humanCount" enabled="false" />
					</item>
				</row>
			</form>
			<actions>
				<defaults />
				<action className="HumanAction" displayName="Human Action" inActionPanel="false" />
			</actions>""";

	/**
	 * The fixture's view with its rows grid's selected handler running Ask Once.
	 */
	private static final String SELECT_VIEW = """
			<form>
				<column />
				<row>
					<item>
						<textField binding="outcome" enabled="false" />
					</item>
				</row>
			</form>
			<dataGrid binding="rows" title="Rows">
				<boundColumn binding="name" />
				<onSelectedHandlers>
					<server action="AskOnce" />
				</onSelectedHandlers>
			</dataGrid>
			<actions>
				<defaults />
				<action className="AskOnce" displayName="Ask Once" />
			</actions>""";

	private boolean originalAccessControl;
	private boolean addedAgentRole;
	private UserExtension agentUser;
	private AgentConversationClient client;
	private ProvidedRepository repository;

	/**
	 * Lets the customer's users use agents, switches access control off as the agent's user has no menu item that
	 * reaches every view, makes a client for an agent of a user with the kitchen sink's role, puts a spy of the
	 * repository in place, and asks questions as the agent service asks them over MCP: on a request, with the
	 * request-based dialogs.
	 */
	@BeforeEach
	void agentSession() {
		originalAccessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = false;
		addedAgentRole = AgentConversationClient.allowAgents(c);
		agentUser = agentUser(AGENT_USER, DEV);
		client = new AgentConversationClient(u, agentUser);
		repository = AgentFixtures.spyRepository();
		DialogsStaticSingleton.setDefault();
		WebContainer.setHttpServletRequestResponse(new MockHttpServletRequest("POST", "/mcp"), new MockHttpServletResponse());
	}

	/**
	 * Puts back the tests' dialogs, the request, the repository, access control, the customer's agent roles and the
	 * test user on the persistence.
	 */
	@AfterEach
	void endAgentSession() {
		WebContainer.clear();
		DialogsStaticSingleton.set(new TestDialogs());
		ProvidedRepositoryFactory.set(repository);
		UtilImpl.ACCESS_CONTROL = originalAccessControl;
		AgentConversationClient.disallowAgents(c, addedAgentRole);
		AbstractPersistence.get().setUser(u);
	}

	/**
	 * Ask Once is refused with its question, titled with the record and naming its buttons, and changes nothing; the
	 * answer carries the question typed as in its detail, and a second call, refused because it waits, does not; the
	 * observation shows it waiting; the agent's OK runs the action again, which answers as the browser's does, and the
	 * saved record holds the outcome.
	 */
	@Test
	void askOnceWaitsForTheAgentsOKAndThenRuns() {
		String conversation = client.conversation(DIALOGS_FIXTURE);
		AgentAnswer asked = client.action(conversation, ASK_ONCE);
		Map<String, Object> question = question(asked, true);
		AgentQuestion typed = Objects.requireNonNull(asked.question(), "the call that asked carries the question");
		AgentAnswer again = client.action(conversation, ASK_ONCE);
		Map<String, Object> waiting = ok(client.observe(conversation));
		Map<String, Object> answered = ok(answer(conversation, question, OK));
		assertAnswerSchema(answered);

		assertAll(() -> assertEquals(List.of(question.get(AgentToolNames.ID_KEY), question.get(AgentToolNames.TITLE_KEY), question.get(AgentToolNames.MESSAGE_KEY),
												question.get(AgentToolNames.BUTTONS_KEY), question.get(AgentToolNames.ABORTS_KEY), List.of(OK)),
										List.of(typed.id(), typed.title(), typed.message(), typed.buttons(), typed.aborts(), typed.goingOn())),
					() -> assertEquals(question, question(again, false)),
					() -> assertNull(again.question(), "a call refused because a question waits did not ask it"),
					() -> assertEquals(List.of(OK, CANCEL), question.get(AgentToolNames.BUTTONS_KEY)),
					() -> assertEquals(List.of(CANCEL), question.get(AgentToolNames.ABORTS_KEY)),
					() -> assertEquals("Ask once: Carry on with Ask once?", question.get(AgentToolNames.MESSAGE_KEY)),
					() -> assertTrue(((String) question.get(AgentToolNames.TITLE_KEY)).startsWith("Dialogs Fixture"), question.toString()),
					() -> assertFalse(((String) question.get(AgentToolNames.ID_KEY)).isBlank()),
					() -> assertEquals(question, waiting.get(AgentRefusal.PENDING_QUESTION_KEY)),
					() -> assertNull(value(waiting, OUTCOME), "nothing of the call is kept"),
					() -> assertEquals("Ask once answered OK", value(answered, OUTCOME)),
					() -> assertNull(answered.get(AgentRefusal.PENDING_QUESTION_KEY), "the question was answered"),
					() -> assertEquals("Ask once answered OK", savedOutcome(answered)));
	}

	/**
	 * Ask Twice, confirmed by the agent, asks Yes or No, then, run again with the No, asks a second question naming
	 * it; the OK runs it with both answers.
	 */
	@Test
	void askTwiceAsksAgainOnItsReplayWithEveryAnswerSoFar() {
		String conversation = client.conversation(DIALOGS_FIXTURE);
		AgentAnswer asked = client.call(AgentToolNames.ACTION, args(conversation, AgentToolNames.NAME_KEY, "AskTwice", AgentToolNames.CONFIRMED_KEY, Boolean.TRUE));
		Map<String, Object> first = question(asked, true);
		Map<String, Object> second = question(answer(conversation, first, "NO"), true);
		Map<String, Object> answered = ok(answer(conversation, second, OK));

		assertAll(() -> assertEquals(List.of("YES", "NO"), first.get(AgentToolNames.BUTTONS_KEY)),
					() -> assertNull(first.get(AgentToolNames.ABORTS_KEY), "neither button ends the call"),
					() -> assertEquals("Ask twice: You answered NO to the first question. Carry on?", second.get(AgentToolNames.MESSAGE_KEY)),
					() -> assertNotEquals(first.get(AgentToolNames.ID_KEY), second.get(AgentToolNames.ID_KEY)),
					() -> assertEquals("Ask twice answered NO then OK", value(answered, OUTCOME)),
					() -> assertEquals("Ask twice answered NO then OK", savedOutcome(answered)));
	}

	/**
	 * A question the {@value AgentToolNames#ANSWER} tool's replay asks (Ask Twice's second) is answered by the person, the
	 * transport retrying that {@value AgentToolNames#ANSWER} call: the question is bound to the {@value AgentToolNames#ANSWER}
	 * call and its arguments, which is the call the client made.
	 */
	@Test
	void thePersonAnswersAQuestionTheAnswerToolsReplayAsked() {
		String conversation = client.conversation(DIALOGS_FIXTURE);
		AgentAnswer asked = client.call(AgentToolNames.ACTION, args(conversation, AgentToolNames.NAME_KEY, "AskTwice", AgentToolNames.CONFIRMED_KEY, Boolean.TRUE));
		String firstId = (String) question(asked, true).get(AgentToolNames.ID_KEY);
		Map<String, Object> answerArguments = args(conversation, AgentToolNames.ID_KEY, firstId, AgentToolNames.CODE_KEY, "NO");
		String secondId = (String) question(client.call(AgentToolNames.ANSWER, answerArguments), true).get(AgentToolNames.ID_KEY);
		AgentAnswer asTheAsker = client.personAnswers(secondId, OK, AgentToolNames.ACTION,
														args(conversation, AgentToolNames.NAME_KEY, "AskTwice", AgentToolNames.CONFIRMED_KEY, Boolean.TRUE));
		Map<String, Object> answered = ok(client.personAnswers(secondId, OK, AgentToolNames.ANSWER, answerArguments));

		assertAll(() -> assertRefused(asTheAsker, EXPIRED),
					() -> assertEquals("Ask twice answered NO then OK", value(answered, OUTCOME)));
	}

	/**
	 * A call that asks, answered by the agent, whose replay then reaches an action tagged {@code human} only at run
	 * time (D1): the answer is held for the person, bound to the {@value AgentToolNames#ANSWER} call; the agent cannot
	 * repeat the used-up answer; the person's confirmation runs the replay with the answer, which is not asked again.
	 * The asking handler runs three times: to ask, on the answer's replay up to the hold, and on the confirmed replay.
	 */
	@Test
	void aHoldRaisedInAnAnswersReplayIsConfirmedByThePersonWithoutAskingAgain() {
		AgentFixtures.substituteView(c, KITCHEN_SINK, GRID_FIXTURE, ViewType.edit.toString(), GRID_EDIT_VIEW);
		AgentFixtures.substituteView(c, KITCHEN_SINK, GRID_FIXTURE, ViewType.create.toString(), GRID_CREATE_VIEW);
		AtomicInteger asking = new AtomicInteger();
		AgentFixtures.substituteAction(GRID_FIXTURE, "LookupEdited", (ServerSideAction<Bean>) (bean, webContext) -> {
			asking.incrementAndGet();
			EXT.getDialogs().ask(Question.okCancel("AgentQuestionH2Test.replayHeld", "Carry on", "Carry on?").cancelAborts());
			return new ServerSideActionResult<>(notCreated((AgentGridFixture) bean));
		});
		String conversation = client.conversation(GRID_FIXTURE);
		String questionId = (String) question(client.call(AgentToolNames.SET, lockAndName(conversation)), true).get(AgentToolNames.ID_KEY);
		AgentAnswer held = client.answer(conversation, questionId, OK);
		AgentConfirmation confirmation = Objects.requireNonNull(held.confirmation(), () -> "held: " + held.code() + ' ' + held.message());
		AgentAnswer repeated = client.answer(conversation, questionId, OK);
		Map<String, Object> answerArguments = args(conversation, AgentToolNames.ID_KEY, questionId, AgentToolNames.CODE_KEY, OK);
		Map<String, Object> confirmed = ok(client.confirm(confirmation.id(), AgentToolNames.ANSWER, answerArguments));

		assertAll(() -> assertRefused(held, AgentRefusal.HUMAN_CONFIRMATION_REQUIRED),
					() -> assertRefused(repeated, EXPIRED),
					() -> assertEquals("Recreated", value(confirmed, AgentGridFixture.namePropertyName)),
					() -> assertEquals(Integer.valueOf(1), value(confirmed, AgentGridFixture.humanCountPropertyName)),
					() -> assertNull(confirmed.get(AgentRefusal.PENDING_QUESTION_KEY), "not asked again"),
					() -> assertEquals(3, asking.get()));
	}

	/**
	 * A call that reaches an action tagged {@code human} only at run time, after application code committed the
	 * conversation ({@code cacheConversationAndCycleTransaction}), fails loudly, as a question there does: what was
	 * committed cannot be rolled back, so the person cannot be asked about the call as it was.
	 */
	@Test
	void aHoldAfterApplicationCodeCommittedFailsLoudly() {
		AgentFixtures.substituteView(c, KITCHEN_SINK, GRID_FIXTURE, ViewType.edit.toString(), GRID_EDIT_VIEW);
		AgentFixtures.substituteView(c, KITCHEN_SINK, GRID_FIXTURE, ViewType.create.toString(), GRID_CREATE_VIEW);
		AgentFixtures.substituteAction(GRID_FIXTURE, "LookupEdited", (ServerSideAction<Bean>) (bean, webContext) -> {
			Objects.requireNonNull(webContext).cacheConversationAndCycleTransaction();
			return new ServerSideActionResult<>(notCreated((AgentGridFixture) bean));
		});
		String conversation = client.conversation(GRID_FIXTURE);
		String failure = loud(() -> client.call(AgentToolNames.SET, lockAndName(conversation)));
		assertTrue(failure.contains("cacheConversationAndCycleTransaction"), failure);
	}

	/**
	 * Ask Yes or No's No is an answer that goes on, as in the browser.
	 */
	@Test
	void askYesNoGoesOnWithNo() {
		String conversation = client.conversation(DIALOGS_FIXTURE);
		Map<String, Object> question = question(client.action(conversation, "AskYesNo"), true);
		Map<String, Object> answered = ok(answer(conversation, question, "NO"));
		assertEquals("Yes or No answered No", value(answered, OUTCOME));
	}

	/**
	 * A save whose bizlet asks in preSave saves nothing until the OK, then saves with the outcome; an ok whose preSave
	 * asks answers {@code saved} and ends the conversation once answered.
	 */
	@Test
	void aSaveOrOkWhosePreSaveAsksSavesOnceAnswered() {
		String saving = client.setOk(client.conversation(DIALOGS_FIXTURE), ASK_ON_SAVE, Boolean.TRUE);
		Map<String, Object> question = question(client.call(AgentToolNames.SAVE, args(saving)), true);
		Map<String, Object> notSaved = ok(client.observe(saving));
		Map<String, Object> saved = ok(answer(saving, question, OK));

		String okaying = client.setOk(client.conversation(DIALOGS_FIXTURE), ASK_ON_SAVE, Boolean.TRUE);
		Map<String, Object> okQuestion = question(client.call(AgentToolNames.OK, args(okaying)), true);
		Map<String, Object> okayed = ok(answer(okaying, okQuestion, OK));
		AgentAnswer ended = client.observe(okaying);
		assertAnswerSchema(okayed);

		assertAll(() -> assertEquals("Save: Save this dialogs fixture?", question.get(AgentToolNames.MESSAGE_KEY)),
					() -> assertEquals(Boolean.FALSE, notSaved.get(AgentToolNames.PERSISTED_KEY)),
					() -> assertEquals(Boolean.TRUE, saved.get(AgentToolNames.PERSISTED_KEY)),
					() -> assertEquals("preSave answered OK", stored(bizId(saved)).getOutcome()),
					() -> assertEquals(Boolean.TRUE, okayed.get(AgentToolNames.SAVED_KEY)),
					() -> assertEquals("preSave answered OK", stored((String) okayed.get(Bean.DOCUMENT_ID)).getOutcome()),
					() -> assertRefused(ended, AgentRefusal.CONVERSATION_ENDED));
	}

	/**
	 * A question wrapped in another exception by the action is caught as a question; an action that saves and then
	 * asks keeps nothing of its save until the answer, which saves.
	 */
	@Test
	void aWrappedQuestionIsCaughtAndASaveBeforeAQuestionIsNotKept() {
		String wrapping = client.conversation(DIALOGS_FIXTURE);
		Map<String, Object> wrapped = question(client.action(wrapping, "AskWrapped"), true);
		Map<String, Object> unwrapped = ok(answer(wrapping, wrapped, OK));

		Map<String, Object> opened = ok(client.open(open(DIALOGS_FIXTURE)));
		String bizId = bizId(opened);
		String saving = c(opened);
		Map<String, Object> saveQuestion = question(client.action(saving, "SaveThenAsk"), true);
		boolean storedWhileAsked = exists(bizId);
		Map<String, Object> saved = ok(answer(saving, saveQuestion, OK));

		assertAll(() -> assertEquals("Ask wrapped: Carry on with Ask wrapped?", wrapped.get(AgentToolNames.MESSAGE_KEY)),
					() -> assertEquals("Ask wrapped answered OK", value(unwrapped, OUTCOME)),
					() -> assertFalse(storedWhileAsked, "the save before the question was rolled back"),
					() -> assertEquals(Boolean.TRUE, saved.get(AgentToolNames.PERSISTED_KEY)),
					() -> assertTrue(exists(bizId), "saved once answered"));
	}

	/**
	 * A delete is held for the person before any application code runs (D1); the person's confirmation runs it, and
	 * then preDelete asks; the answer runs the delete again without the person's confirmation being asked again, and
	 * the record is gone.
	 */
	@Test
	void aDeleteIsHeldFirstThenItsPreDeleteAsks() {
		String bizId = savedFixture(true).getBizId();
		String conversation = c(ok(client.open(open(KITCHEN_SINK, DIALOGS_FIXTURE, bizId))));
		Map<String, Object> arguments = args(conversation, AgentToolNames.CONFIRMED_KEY, Boolean.TRUE);
		AgentAnswer held = client.call(AgentToolNames.DELETE, arguments);
		AgentConfirmation confirmation = Objects.requireNonNull(held.confirmation(), "the person is asked first");
		Map<String, Object> question = question(client.confirm(confirmation.id(), arguments), true);
		boolean storedWhileAsked = exists(bizId);
		Map<String, Object> deleted = ok(answer(conversation, question, OK));
		assertAnswerSchema(deleted);

		assertAll(() -> assertEquals("Delete: Delete this dialogs fixture?", question.get(AgentToolNames.MESSAGE_KEY)),
					() -> assertTrue(storedWhileAsked, "nothing is deleted while the question waits"),
					() -> assertEquals(Boolean.TRUE, deleted.get(AgentToolNames.DELETED_KEY)),
					() -> assertFalse(exists(bizId)));
	}

	/**
	 * An action tagged {@code human} that asks is held for the person before it runs (D1); the person's confirmation
	 * runs it, and then it asks; the answer runs it again without the person being asked again.
	 */
	@Test
	void aHumanActionIsHeldFirstThenItsQuestionIsAsked() {
		AgentFixtures.substituteAction(DIALOGS_FIXTURE, ASK_ONCE, new ServerSideAction<DialogsFixture>() {
			@Override
			public ServerSideActionResult<DialogsFixture> execute(DialogsFixture bean, WebContext webContext) throws Exception {
				EXT.getDialogs().ask(Question.okCancel("AgentQuestionH2Test.human", "Human", "Carry on?").cancelAborts());
				bean.setOutcome("human answered OK");
				return new ServerSideActionResult<>(bean);
			}

			@Override
			public AgentPolicy getAgentPolicy() {
				return AgentPolicy.human;
			}
		});
		String conversation = client.conversation(DIALOGS_FIXTURE);
		Map<String, Object> arguments = args(conversation, AgentToolNames.NAME_KEY, ASK_ONCE);
		AgentConfirmation confirmation = Objects.requireNonNull(client.action(conversation, ASK_ONCE).confirmation(), "the person is asked first");
		Map<String, Object> question = question(client.confirm(confirmation.id(), AgentToolNames.ACTION, arguments), true);
		Map<String, Object> answered = ok(answer(conversation, question, OK));

		assertAll(() -> assertEquals("Human: Carry on?", question.get(AgentToolNames.MESSAGE_KEY)),
					() -> assertEquals("human answered OK", value(answered, OUTCOME)));
	}

	/**
	 * The person's answer, given by retrying the delete that asked, runs it; a retry with other arguments is not the
	 * call that asked.
	 */
	@Test
	void thePersonAnswersByRetryingTheCallThatAsked() {
		String bizId = savedFixture(true).getBizId();
		String conversation = c(ok(client.open(open(KITCHEN_SINK, DIALOGS_FIXTURE, bizId))));
		Map<String, Object> arguments = args(conversation, AgentToolNames.CONFIRMED_KEY, Boolean.TRUE);
		AgentConfirmation confirmation = Objects.requireNonNull(client.call(AgentToolNames.DELETE, arguments).confirmation());
		Map<String, Object> question = question(client.confirm(confirmation.id(), arguments), true);
		String questionId = (String) question.get(AgentToolNames.ID_KEY);
		AgentAnswer otherArguments = client.personAnswers(questionId, OK, AgentToolNames.DELETE, args(conversation));
		AgentAnswer otherTool = client.personAnswers(questionId, OK, AgentToolNames.SAVE, arguments);
		AgentAnswer endingButton = client.personAnswers(questionId, CANCEL, AgentToolNames.DELETE, arguments);
		Map<String, Object> deleted = ok(client.personAnswers(questionId, OK, AgentToolNames.DELETE, arguments));

		assertAll(() -> assertRefused(otherArguments, EXPIRED),
					() -> assertRefused(otherTool, EXPIRED),
					() -> assertRefused(endingButton, AgentRefusal.BAD_REQUEST),
					() -> assertEquals(Boolean.TRUE, deleted.get(AgentToolNames.DELETED_KEY)),
					() -> assertFalse(exists(bizId)));
	}

	/**
	 * The person's decline uses the question up and runs nothing: the conversation is as it was before the call.
	 */
	@Test
	void thePersonsDeclineRunsNothing() {
		String conversation = client.conversation(DIALOGS_FIXTURE);
		Map<String, Object> arguments = args(conversation, AgentToolNames.NAME_KEY, ASK_ONCE);
		Map<String, Object> question = question(client.call(AgentToolNames.ACTION, arguments), true);
		String questionId = (String) question.get(AgentToolNames.ID_KEY);
		Map<String, Object> declined = ok(client.personAnswers(questionId, null, AgentToolNames.ACTION, arguments));
		AgentAnswer again = client.personAnswers(questionId, OK, AgentToolNames.ACTION, arguments);
		Map<String, Object> carriesOn = ok(client.set(conversation, ASK_ON_SAVE, Boolean.FALSE));

		assertAll(() -> assertNull(value(declined, OUTCOME)),
					() -> assertNull(declined.get(AgentRefusal.PENDING_QUESTION_KEY)),
					() -> assertRefused(again, EXPIRED),
					() -> assertNull(value(carriesOn, OUTCOME)));
	}

	/**
	 * A rerender's question, from a set, and a change handler's action's question, keep the value set only once
	 * answered.
	 */
	@Test
	void aSetsHandlersAskAndTheValueIsKeptOnceAnswered() {
		String conversation = client.conversation(DIALOGS_FIXTURE);
		Map<String, Object> rerender = question(client.set(conversation, TEXT, "Hello"), true);
		Map<String, Object> notSet = ok(client.get(conversation, TEXT));
		Map<String, Object> set = ok(answer(conversation, rerender, OK));
		Map<String, Object> handler = question(client.set(conversation, ACTION_TEXT, "Go"), true);
		Map<String, Object> handled = ok(answer(conversation, handler, OK));

		assertAll(() -> assertEquals("Text changed: You changed the text to Hello. Carry on?", rerender.get(AgentToolNames.MESSAGE_KEY)),
					() -> assertNull(notSet.get(AgentToolNames.VALUE_KEY)),
					() -> assertEquals("Hello", value(set, TEXT)),
					() -> assertEquals("Text change to Hello answered OK", value(set, OUTCOME)),
					() -> assertEquals("Ask once: Carry on with Ask once?", handler.get(AgentToolNames.MESSAGE_KEY)),
					() -> assertEquals("Go", value(handled, ACTION_TEXT)),
					() -> assertEquals("Ask once answered OK", value(handled, OUTCOME)));
	}

	/**
	 * A button that ends the call (Cancel) runs nothing and answers the observation; the question is gone, and the
	 * conversation goes on.
	 */
	@Test
	void anAnswerThatEndsTheCallRunsNothing() {
		String conversation = client.conversation(DIALOGS_FIXTURE);
		Map<String, Object> question = question(client.action(conversation, ASK_ONCE), true);
		Map<String, Object> cancelled = ok(answer(conversation, question, CANCEL));
		Map<String, Object> askedAgain = question(client.action(conversation, ASK_ONCE), true);

		assertAll(() -> assertNull(value(cancelled, OUTCOME)),
					() -> assertNull(cancelled.get(AgentRefusal.PENDING_QUESTION_KEY)),
					() -> assertNotEquals(question.get(AgentToolNames.ID_KEY), askedAgain.get(AgentToolNames.ID_KEY)));
	}

	/**
	 * While a question waits, every call that would change the conversation is refused, naming the waiting question,
	 * which it did not ask; observe, get and rows work, and find answers as it would; then the answer still runs the
	 * call that asked.
	 */
	@Test
	void aWaitingQuestionRefusesEveryCallThatWouldChangeTheConversation() {
		DialogsFixture fixture = savedFixture(false);
		String row = fixture.getRows().get(0).getBizId();
		String conversation = c(ok(client.open(open(KITCHEN_SINK, DIALOGS_FIXTURE, fixture.getBizId()))));
		Map<String, Object> question = question(client.action(conversation, ASK_ONCE), true);
		List<AgentAnswer> refused = new ArrayList<>();
		refused.add(client.set(conversation, TEXT, "Changed"));
		refused.add(client.action(conversation, "AskYesNo"));
		refused.add(client.call(AgentToolNames.SAVE, args(conversation)));
		refused.add(client.call(AgentToolNames.OK, args(conversation)));
		refused.add(client.call(AgentToolNames.DELETE, args(conversation, AgentToolNames.CONFIRMED_KEY, Boolean.TRUE)));
		refused.add(client.call(AgentToolNames.ZOOM_IN, args(conversation, AgentToolNames.BINDING_KEY, ROWS, AgentToolNames.ROW_KEY, row)));
		refused.add(client.call(AgentToolNames.ZOOM_OUT, args(conversation)));
		refused.add(client.call(AgentToolNames.ADD, args(conversation, AgentToolNames.BINDING_KEY, ROWS)));
		refused.add(client.call(AgentToolNames.REMOVE, args(conversation, AgentToolNames.BINDING_KEY, ROWS, AgentToolNames.ROW_KEY, row)));
		refused.add(client.call(AgentToolNames.SELECT, args(conversation, AgentToolNames.BINDING_KEY, ROWS, AgentToolNames.ROW_KEY, row)));
		Map<String, Object> observed = ok(client.observe(conversation));
		AgentAnswer got = client.get(conversation, TEXT);
		AgentAnswer rows = client.call(AgentToolNames.ROWS, args(conversation, AgentToolNames.BINDING_KEY, ROWS));
		AgentAnswer found = client.call(AgentToolNames.FIND, args(conversation, AgentToolNames.BINDING_KEY, TEXT));
		Map<String, Object> answered = ok(answer(conversation, question, OK));

		List<Executable> checks = new ArrayList<>();
		for (AgentAnswer answer : refused) {
			checks.add(() -> assertEquals(question, question(answer, false)));
		}
		checks.add(() -> assertEquals(question, observed.get(AgentRefusal.PENDING_QUESTION_KEY)));
		checks.add(() -> assertNull(got.code(), got.message()));
		checks.add(() -> assertNull(rows.code(), rows.message()));
		checks.add(() -> assertNotEquals(PENDING, found.code(), found.message()));
		checks.add(() -> assertEquals(Boolean.TRUE, observed.get(AgentToolNames.PERSISTED_KEY), "nothing was deleted"));
		checks.add(() -> assertNull(value(answered, TEXT), "nothing was set"));
		checks.add(() -> assertEquals("Ask once answered OK", value(answered, OUTCOME)));
		assertAll(checks);
	}

	/**
	 * An answer is refused unless it is for the conversation's waiting question: another id, another conversation's
	 * question, an expired question, one answered already, one whose record changed, one whose conversation was
	 * cancelled, and a code that is not one of its buttons, which leaves it waiting.
	 */
	@Test
	void anAnswerMustBeForTheWaitingQuestion() {
		String conversation = client.conversation(DIALOGS_FIXTURE);
		Map<String, Object> question = question(client.action(conversation, ASK_ONCE), true);
		String questionId = (String) question.get(AgentToolNames.ID_KEY);
		String other = client.conversation(DIALOGS_FIXTURE);
		Map<String, Object> otherQuestion = question(client.action(other, ASK_ONCE), true);
		AgentAnswer wrongId = client.answer(conversation, "not-the-id", OK);
		AgentAnswer otherConversations = client.answer(conversation, (String) otherQuestion.get(AgentToolNames.ID_KEY), OK);
		AgentAnswer notAButton = client.answer(conversation, questionId, "YES");
		Map<String, Object> stillWaiting = ok(client.observe(conversation));
		ok(client.answer(conversation, questionId, OK));
		AgentAnswer twice = client.answer(conversation, questionId, OK);

		String expiring = client.conversation(DIALOGS_FIXTURE);
		String expiringId = (String) question(client.action(expiring, ASK_ONCE), true).get(AgentToolNames.ID_KEY);
		rewrite(expiring, pending -> new PendingQuestion(pending.id(), pending.tool(), pending.digest(), pending.bizId(), pending.bizLock(),
															System.currentTimeMillis() - 1L, pending.replay(), pending.operations(), pending.asked()));
		AgentAnswer expired = client.answer(expiring, expiringId, OK);
		Map<String, Object> expiredObserved = ok(client.observe(expiring));
		Map<String, Object> runsAgain = ok(client.set(expiring, ASK_ON_SAVE, Boolean.FALSE));

		String locked = client.conversation(DIALOGS_FIXTURE);
		String lockedId = (String) question(client.action(locked, ASK_ONCE), true).get(AgentToolNames.ID_KEY);
		rewrite(locked, pending -> new PendingQuestion(pending.id(), pending.tool(), pending.digest(), "another record", pending.bizLock(),
														pending.expires(), pending.replay(), pending.operations(), pending.asked()));
		AgentAnswer anotherRecord = client.answer(locked, lockedId, OK);
		String relocked = client.conversation(DIALOGS_FIXTURE);
		String relockedId = (String) question(client.action(relocked, ASK_ONCE), true).get(AgentToolNames.ID_KEY);
		rewrite(relocked, pending -> new PendingQuestion(pending.id(), pending.tool(), pending.digest(), pending.bizId(), "another lock",
															pending.expires(), pending.replay(), pending.operations(), pending.asked()));
		AgentAnswer anotherLock = client.answer(relocked, relockedId, OK);

		String cancelled = client.conversation(DIALOGS_FIXTURE);
		String cancelledId = (String) question(client.action(cancelled, ASK_ONCE), true).get(AgentToolNames.ID_KEY);
		ok(client.call(AgentToolNames.CANCEL, args(cancelled)));
		AgentAnswer afterCancel = client.answer(cancelled, cancelledId, OK);

		assertAll(() -> assertRefused(wrongId, EXPIRED),
					() -> assertRefused(otherConversations, EXPIRED),
					() -> assertRefused(notAButton, AgentRefusal.BAD_REQUEST),
					() -> assertEquals(question, stillWaiting.get(AgentRefusal.PENDING_QUESTION_KEY)),
					() -> assertRefused(twice, EXPIRED),
					() -> assertRefused(expired, EXPIRED),
					() -> assertTrue(Objects.requireNonNull(expired.message()).contains("question"), expired.message()),
					() -> assertNull(expiredObserved.get(AgentRefusal.PENDING_QUESTION_KEY), "an expired question no longer waits"),
					() -> assertEquals(Boolean.FALSE, value(runsAgain, ASK_ON_SAVE)),
					() -> assertRefused(anotherRecord, EXPIRED),
					() -> assertRefused(anotherLock, EXPIRED),
					() -> assertRefused(afterCancel, EXPIRED));
	}

	/**
	 * A question is its agent's: another agent of the same user, answering it by the tool or by retrying the call that
	 * asked, finds it expired, and it still waits for its own agent.
	 */
	@Test
	void aQuestionIsBoundToItsAgent() {
		AgentConversationClient sameUser = new AgentConversationClient(u, agentUser);
		String conversation = client.conversation(DIALOGS_FIXTURE);
		Map<String, Object> arguments = args(conversation, AgentToolNames.NAME_KEY, ASK_ONCE);
		Map<String, Object> question = question(client.call(AgentToolNames.ACTION, arguments), true);
		String questionId = (String) question.get(AgentToolNames.ID_KEY);
		AgentAnswer byTool = sameUser.answer(conversation, questionId, OK);
		AgentAnswer byRetry = sameUser.personAnswers(questionId, OK, AgentToolNames.ACTION, arguments);
		Map<String, Object> own = ok(answer(conversation, question, OK));

		assertAll(() -> assertRefused(byTool, EXPIRED),
					() -> assertRefused(byRetry, EXPIRED),
					() -> assertEquals("Ask once answered OK", value(own, OUTCOME)));
	}

	/**
	 * The asking call stops at its question and is rolled back: the handler after the one that asks has not run before
	 * the answer, and the after-commit work the asking code added is dropped, so each runs once, after the answer. Work
	 * the asking code started outside the transaction before it asked is not undone, as in the browsers, whose resent
	 * request runs it again too: its {@code EXT.runAsync} ran once before the answer and runs again on the replay. (The
	 * tests have no async pool, so {@code runAsync} runs its work before it returns.)
	 */
	@Test
	void theAskingCallStopsAtItsQuestionAndOnlyWorkOutsideItsTransactionRunsBeforeTheAnswer() {
		AtomicInteger followed = new AtomicInteger();
		AtomicInteger async = new AtomicInteger();
		AtomicInteger afterCommit = new AtomicInteger();
		AgentFixtures.substituteView(c, KITCHEN_SINK, DIALOGS_FIXTURE, FOLLOWER_VIEW);
		AgentFixtures.substituteBizlet(DIALOGS_FIXTURE, new Bizlet<DialogsFixture>() {
			@Override
			public void preRerender(String source, DialogsFixture bean, WebContext webContext) throws Exception {
				CORE.getPersistence().addAfterCommit(afterCommit::incrementAndGet);
				EXT.runAsync(async::incrementAndGet);
				EXT.getDialogs().ask(Question.okCancel("AgentQuestionH2Test.preRerender", "Rerender", "Carry on?").cancelAborts());
				bean.setOutcome("rerendered");
			}
		});
		AgentFixtures.substituteAction(DIALOGS_FIXTURE, "AskEveryRun", (ServerSideAction<DialogsFixture>) (bean, webContext) -> {
			followed.incrementAndGet();
			return new ServerSideActionResult<>(bean);
		});
		String conversation = client.conversation(DIALOGS_FIXTURE);
		Map<String, Object> question = question(client.set(conversation, TEXT, "Hello"), true);
		List<Integer> beforeTheAnswer = List.of(Integer.valueOf(followed.get()), Integer.valueOf(afterCommit.get()), Integer.valueOf(async.get()));
		Map<String, Object> answered = ok(answer(conversation, question, OK));

		assertAll(() -> assertEquals(List.of(Integer.valueOf(0), Integer.valueOf(0), Integer.valueOf(1)), beforeTheAnswer,
										"followed, after-commit, runAsync before the answer"),
					() -> assertEquals(1, followed.get()),
					() -> assertEquals(1, afterCommit.get()),
					() -> assertEquals(2, async.get(), "runAsync is not undone: once before the answer and once on the replay"),
					() -> assertEquals("rerendered", value(answered, OUTCOME)));
	}

	/**
	 * A request's own answers parameter ({@code _q}, as the browsers send it) never answers an agent's question: only
	 * the answers the service kept for the question are set on the request.
	 */
	@Test
	void aRequestsOwnAnswersParameterDoesNotAnswerAQuestion() {
		String first = client.conversation(DIALOGS_FIXTURE);
		question(client.action(first, ASK_ONCE), true);
		String questionId = waiting(first).asked().questionId();
		String second = client.conversation(DIALOGS_FIXTURE);
		// a fresh request, as every MCP call is, carrying the browsers' answers parameter with the question's id
		MockHttpServletRequest request = new MockHttpServletRequest("POST", "/mcp");
		request.setParameter("_q", "[{\"id\":\"" + questionId + "\",\"code\":\"OK\"}]");
		WebContainer.setHttpServletRequestResponse(request, new MockHttpServletResponse());
		AgentAnswer smuggled = client.action(second, ASK_ONCE);
		Map<String, Object> waiting = ok(client.observe(second));

		assertAll(() -> question(smuggled, true),
					() -> assertNull(value(waiting, OUTCOME), "Ask Once did not run"));
	}

	/**
	 * A grid's remove, whose row's bizlet asks, keeps the row until the answer; a zoom out, whose row's bizlet asks,
	 * keeps the agent zoomed into the row, titled with the row; a grid's selected handler, whose action asks, and an
	 * add, whose new row's bizlet asks, ask too.
	 */
	@Test
	void gridOperationsAndZoomOutAsk() {
		DialogsFixture fixture = savedFixture(false);
		String row = fixture.getRows().get(0).getBizId();
		String conversation = c(ok(client.open(open(KITCHEN_SINK, DIALOGS_FIXTURE, fixture.getBizId()))));
		Map<String, Object> removeQuestion = question(client.call(AgentToolNames.REMOVE, args(conversation, AgentToolNames.BINDING_KEY, ROWS, AgentToolNames.ROW_KEY, row)), true);
		int rowsWhileAsked = rows(ok(client.observe(conversation)));
		Map<String, Object> removed = ok(answer(conversation, removeQuestion, OK));

		String zoomed = client.setOk(c(ok(client.call(AgentToolNames.ADD, args(c(removed), AgentToolNames.BINDING_KEY, ROWS)))), NAME, "Added");
		Map<String, Object> zoomOutQuestion = question(client.call(AgentToolNames.ZOOM_OUT, args(zoomed)), true);
		Map<String, Object> stillZoomed = ok(client.observe(zoomed));
		Map<String, Object> zoomedOut = ok(answer(zoomed, zoomOutQuestion, OK));

		AgentFixtures.substituteView(c, KITCHEN_SINK, DIALOGS_FIXTURE, SELECT_VIEW);
		String root = c(zoomedOut);
		String added = bizId(rowOf(zoomedOut));
		Map<String, Object> selectQuestion = question(client.call(AgentToolNames.SELECT, args(root, AgentToolNames.BINDING_KEY, ROWS, AgentToolNames.ROW_KEY, added)), true);
		Map<String, Object> selected = ok(answer(root, selectQuestion, OK));

		AgentFixtures.substituteBizlet(ROW_DOCUMENT, new Bizlet<DialogsFixtureRow>() {
			@Override
			public DialogsFixtureRow preExecute(ImplicitActionName actionName, DialogsFixtureRow bean, Bean parentBean, WebContext webContext)
			throws Exception {
				if (ImplicitActionName.Add.equals(actionName)) {
					EXT.getDialogs().ask(Question.okCancel("AgentQuestionH2Test.Add", "Add", "Add a row?").cancelAborts());
				}
				return bean;
			}
		});
		Map<String, Object> addQuestion = question(client.call(AgentToolNames.ADD, args(c(selected), AgentToolNames.BINDING_KEY, ROWS)), true);
		Map<String, Object> addedAgain = ok(answer(c(selected), addQuestion, OK));

		assertAll(() -> assertEquals("Remove: Remove this row?", removeQuestion.get(AgentToolNames.MESSAGE_KEY)),
					() -> assertEquals(1, rowsWhileAsked, "the row is kept while the question waits"),
					() -> assertEquals(0, rows(removed)),
					() -> assertEquals("ZoomOut: ZoomOut this row?", zoomOutQuestion.get(AgentToolNames.MESSAGE_KEY)),
					() -> assertTrue(((String) zoomOutQuestion.get(AgentToolNames.TITLE_KEY)).startsWith("Dialogs Fixture Row"), zoomOutQuestion.toString()),
					() -> assertNotNull(stillZoomed.get(AgentToolNames.ZOOM_KEY), "still zoomed into the row"),
					() -> assertEquals("Added", value(stillZoomed, NAME)),
					() -> assertNull(zoomedOut.get(AgentToolNames.ZOOM_KEY), "zoomed out once answered"),
					() -> assertEquals(1, rows(zoomedOut)),
					() -> assertEquals("Ask once: Carry on with Ask once?", selectQuestion.get(AgentToolNames.MESSAGE_KEY)),
					() -> assertEquals("Ask once answered OK", value(selected, OUTCOME)),
					() -> assertEquals("Add: Add a row?", addQuestion.get(AgentToolNames.MESSAGE_KEY)),
					() -> assertNotNull(addedAgain.get(AgentToolNames.ZOOM_KEY), "zoomed into the new row once answered"));
	}

	/**
	 * A question where the browsers cannot ask fails loudly rather than waiting: in open (form load), in postRender
	 * after a set and after an ok, and after application code committed the conversation.
	 */
	@Test
	void aQuestionWhereNoBrowserCanAskFailsLoudly() {
		AgentFixtures.substituteBizlet(DIALOGS_FIXTURE, new Bizlet<DialogsFixture>() {
			@Override
			public DialogsFixture newInstance(DialogsFixture bean) throws Exception {
				if (Boolean.TRUE.equals(bean.getAskOnDelete())) {
					EXT.getDialogs().ask(Question.okCancel("AgentQuestionH2Test.newInstance", "New", "New?"));
				}
				return bean;
			}

			@Override
			public void postRender(DialogsFixture bean, WebContext webContext) {
				if (Boolean.TRUE.equals(bean.getAskOnSave())) {
					EXT.getDialogs().ask(Question.okCancel("AgentQuestionH2Test.postRender", "Rendered", "Rendered?"));
				}
			}
		});
		AgentFixtures.substituteAction(DIALOGS_FIXTURE, ASK_ONCE, (ServerSideAction<DialogsFixture>) (bean, webContext) -> {
			Objects.requireNonNull(webContext).cacheConversationAndCycleTransaction();
			EXT.getDialogs().ask(Question.okCancel("AgentQuestionH2Test.committed", "Committed", "Committed?"));
			return new ServerSideActionResult<>(bean);
		});
		String committing = client.conversation(DIALOGS_FIXTURE);
		String afterCommit = loud(() -> client.action(committing, ASK_ONCE));
		String setting = client.conversation(DIALOGS_FIXTURE);
		String postRenderOfSet = loud(() -> client.set(setting, ASK_ON_SAVE, Boolean.TRUE));
		String okaying = client.conversation(DIALOGS_FIXTURE);
		AgentFixtures.substituteBizlet(DIALOGS_FIXTURE, new Bizlet<DialogsFixture>() {
			@Override
			public void postRender(DialogsFixture bean, WebContext webContext) {
				if (bean.isPersisted()) {
					EXT.getDialogs().ask(Question.okCancel("AgentQuestionH2Test.postRender", "Rendered", "Rendered?"));
				}
			}
		});
		String postRenderOfOk = loud(() -> client.call(AgentToolNames.OK, args(okaying)));
		AgentFixtures.substituteBizlet(DIALOGS_FIXTURE, new Bizlet<DialogsFixture>() {
			@Override
			public DialogsFixture newInstance(DialogsFixture bean) throws Exception {
				EXT.getDialogs().ask(Question.okCancel("AgentQuestionH2Test.newInstance", "New", "New?"));
				return bean;
			}
		});
		String inOpen = loud(() -> client.open(open(DIALOGS_FIXTURE)));

		assertAll(() -> assertTrue(afterCommit.contains("AgentQuestionH2Test.committed"), afterCommit),
					() -> assertTrue(postRenderOfSet.contains("AgentQuestionH2Test.postRender"), postRenderOfSet),
					() -> assertTrue(postRenderOfOk.contains("AgentQuestionH2Test.postRender"), postRenderOfOk),
					() -> assertTrue(inOpen.contains("AgentQuestionH2Test.newInstance"), inOpen));
	}

	/**
	 * A question asked while the call's result is observed, once its work is done, fails loudly: here a combo column's
	 * options, read for the observation after an add.
	 */
	@Test
	void aQuestionWhileTheCallIsObservedFailsLoudly() {
		String conversation = client.conversation("KitchenSink");
		AgentFixtures.substituteBizlet(InlineGrid.DOCUMENT_NAME, new Bizlet<InlineGrid>() {
			@Override
			public List<DomainValue> getVariantDomainValues(String attributeName) throws Exception {
				EXT.getDialogs().ask(Question.okCancel("AgentQuestionH2Test.observed", "Observed", "Observed?"));
				return List.of();
			}
		});
		String observed = loud(() -> client.call(AgentToolNames.ADD, args(conversation, AgentToolNames.BINDING_KEY, "inlineGrid")));
		assertTrue(observed.contains("AgentQuestionH2Test.observed"), observed);
	}

	/**
	 * A question asked as a list grid opens a new record in the conversation fails loudly, even from an add, which may
	 * otherwise ask, as opening a record is a form load, which neither browser can ask in: here the category's
	 * newInstance.
	 */
	@Test
	void aQuestionAsAListGridOpensANewRecordFailsLoudly() {
		String saved = c(ok(client.call(AgentToolNames.SAVE,
										args(client.setOk(client.conversation(GRID_FIXTURE),
															AgentGridFixture.namePropertyName,
															"Lists categories")))));
		AgentFixtures.substituteBizlet(AgentFixtureCategory.DOCUMENT_NAME, new Bizlet<AgentFixtureCategory>() {
			@Override
			public AgentFixtureCategory newInstance(AgentFixtureCategory bean) throws Exception {
				EXT.getDialogs().ask(Question.okCancel("AgentQuestionH2Test.opened", "Opened", "Opened?"));
				return bean;
			}
		});
		String opened = loud(() -> client.call(AgentToolNames.ADD, args(saved, AgentToolNames.BINDING_KEY, LISTED_CATEGORIES)));
		assertTrue(opened.contains("AgentQuestionH2Test.opened"), opened);
	}

	/**
	 * Asserts a call fails with an {@link IllegalStateException}, maybe wrapped, and returns its message.
	 */
	private static String loud(Executable call) {
		RuntimeException e = assertThrows(RuntimeException.class, call);
		IllegalStateException cause = ExceptionUtils.throwableOfType(e, IllegalStateException.class);
		assertNotNull(cause, () -> "Not an IllegalStateException: " + e);
		return String.valueOf(cause.getMessage());
	}

	/**
	 * Returns a set's arguments that tick the grid fixture's Lock Rows (running Lookup Edited) and then set its Name.
	 */
	private static Map<String, Object> lockAndName(String conversation) {
		return args(conversation,
					AgentToolNames.VALUES_KEY,
					List.of(Map.of(AgentToolNames.BINDING_KEY, AgentGridFixture.lockRowsPropertyName, AgentToolNames.VALUE_KEY, Boolean.TRUE),
							Map.of(AgentToolNames.BINDING_KEY, AgentGridFixture.namePropertyName, AgentToolNames.VALUE_KEY, "Recreated")));
	}

	/**
	 * Returns a copy of a grid fixture that is not yet created, so that its create view applies.
	 */
	private static AgentGridFixture notCreated(AgentGridFixture fixture) {
		AgentGridFixture result = new AgentGridFixture() {
			private static final long serialVersionUID = 1L;

			@Override
			public boolean isCreated() {
				return false;
			}
		};
		result.setLockRows(fixture.getLockRows());
		result.setHumanCount(fixture.getHumanCount());
		return result;
	}

	/**
	 * Asserts a result the {@value AgentToolNames#ANSWER} tool returned is valid by its own output schema: an observation,
	 * or a replayed ok's or delete's result.
	 */
	private static void assertAnswerSchema(Map<String, Object> result) {
		AgentSchemas.assertValid(result, Objects.requireNonNull(AgentTools.tool(AgentToolNames.ANSWER)).outputSchema(), AgentToolNames.ANSWER);
	}

	/**
	 * Answers a question as the agent.
	 */
	private AgentAnswer answer(String conversation, Map<String, Object> question, String code) {
		return client.answer(conversation, (String) question.get(AgentToolNames.ID_KEY), code);
	}

	/**
	 * Asserts an answer is the refusal of a waiting question, asked by the call or not, and returns the question.
	 */
	@SuppressWarnings("unchecked")
	private static Map<String, Object> question(AgentAnswer answer, boolean asked) {
		Map<String, Object> detail = assertRefused(answer, PENDING);
		assertEquals(Boolean.valueOf(asked), detail.get(AgentRefusal.ASKED_KEY), detail.toString());
		return (Map<String, Object>) Objects.requireNonNull(detail.get(AgentRefusal.PENDING_QUESTION_KEY), detail.toString());
	}

	/**
	 * Saves the conversation of an observation through the agent and returns the stored outcome.
	 */
	private String savedOutcome(Map<String, Object> observation) {
		return stored(bizId(ok(client.call(AgentToolNames.SAVE, args(c(observation)))))).getOutcome();
	}

	/**
	 * Reads a fixture as stored.
	 */
	private static DialogsFixture stored(String bizId) {
		Persistence p = CORE.getPersistence();
		p.evictAllCached();
		return Objects.requireNonNull(p.retrieve(KITCHEN_SINK, DIALOGS_FIXTURE, bizId), bizId);
	}

	/**
	 * Returns whether a fixture is stored.
	 */
	private static boolean exists(String bizId) {
		Persistence p = CORE.getPersistence();
		p.evictAllCached();
		PersistentBean bean = p.retrieve(KITCHEN_SINK, DIALOGS_FIXTURE, bizId);
		return (bean != null);
	}

	/**
	 * Makes and commits a fixture with one row, asking on delete or not.
	 */
	private static DialogsFixture savedFixture(boolean askOnDelete) {
		DialogsFixture fixture = DialogsFixture.newInstance();
		fixture.setAskOnDelete(Boolean.valueOf(askOnDelete));
		DialogsFixtureRow row = DialogsFixtureRow.newInstance();
		row.setName("First");
		fixture.addRowsElement(row);
		Persistence p = CORE.getPersistence();
		DialogsFixture result = p.save(fixture);
		p.commit(false);
		p.begin();
		return result;
	}

	/**
	 * Returns how many rows an observation's rows grid shows.
	 */
	private static int rows(Map<String, Object> observation) {
		return AgentFixtures.list(grid(observation), AgentToolNames.ROWS_KEY).size();
	}

	/**
	 * Returns the first row of an observation's rows grid.
	 */
	private static Map<String, Object> rowOf(Map<String, Object> observation) {
		return AgentFixtures.list(grid(observation), AgentToolNames.ROWS_KEY).get(0);
	}

	/**
	 * Returns an observation's rows grid.
	 */
	private static Map<String, Object> grid(Map<String, Object> observation) {
		for (Map<String, Object> grid : AgentFixtures.list(observation, AgentToolNames.GRIDS_KEY)) {
			if (ROWS.equals(grid.get(AgentToolNames.BINDING_KEY))) {
				return grid;
			}
		}
		throw new AssertionError("No rows grid in " + observation);
	}

	/**
	 * Changes a conversation's waiting question in the agent conversation cache.
	 */
	private static void rewrite(String conversation, UnaryOperator<PendingQuestion> change) {
		Cache<String, byte[]> cache = conversations();
		String key = AgentConversationClient.key(conversation);
		AgentWebContext context = (AgentWebContext) SerializationHelper.deserialize(cache.get(key));
		context.setPendingQuestion(change.apply(Objects.requireNonNull(context.getWaitingQuestion())));
		cache.put(key, SerializationHelper.serialize(context));
	}

	/**
	 * Returns a conversation's waiting question as the agent conversation cache holds it.
	 */
	private static PendingQuestion waiting(String conversation) {
		AgentWebContext context = (AgentWebContext) SerializationHelper.deserialize(conversations().get(AgentConversationClient.key(conversation)));
		return Objects.requireNonNull(context.getWaitingQuestion(), "a waiting question");
	}

	/**
	 * Returns the agent conversation cache.
	 */
	private static Cache<String, byte[]> conversations() {
		return EXT.getCaching().getEHCache(Objects.requireNonNull(UtilImpl.AGENT_CONVERSATION_CACHE).getName(), String.class, byte[].class);
	}
}
