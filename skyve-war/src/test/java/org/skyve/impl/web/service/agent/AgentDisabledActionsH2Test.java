package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.skyve.impl.web.service.agent.AgentConversationClient.AGENT_USER;
import static org.skyve.impl.web.service.agent.AgentConversationClient.action;
import static org.skyve.impl.web.service.agent.AgentConversationClient.actions;
import static org.skyve.impl.web.service.agent.AgentConversationClient.args;
import static org.skyve.impl.web.service.agent.AgentConversationClient.assertRefused;
import static org.skyve.impl.web.service.agent.AgentConversationClient.ok;
import static org.skyve.impl.web.service.agent.AgentFixtures.DEV;

import java.util.List;
import java.util.Map;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.agent.AgentAnswer;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.view.ViewGuard.Refusal;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.user.DocumentPermission;
import org.skyve.metadata.user.User;

import modules.kitchensink.ActionsFixture.actions.RunFromToolbar;
import modules.kitchensink.domain.ActionsFixture;
import modules.kitchensink.domain.ActionsFixtureRow;
import modules.kitchensink.domain.AgentFrameFixture;
import modules.kitchensink.domain.AgentFrameFixtureRow;
import modules.kitchensink.domain.AgentGridFixture;
import modules.test.AbstractSkyveTest;

/**
 * Drives the kitchen sink's actions fixture through {@link org.skyve.agent.AgentService#call}: an action the view shows
 * but disables (a toolbar action by its condition, a button in a disabled form or tab, a class whose every trigger is
 * disabled, Save, OK and Delete) is listed with {@code disabled: true} and refused {@code disabled} before anything
 * runs, as a disabled field is; an enabled action has no {@code disabled} key; an action the view hides, or offers only
 * through an event, stays out and is refused {@code actionNotOffered}. Every observation is checked against the
 * output schema by the client.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class AgentDisabledActionsH2Test extends AbstractSkyveTest {
	private static final String ACTIONS_FIXTURE = ActionsFixture.DOCUMENT_NAME;
	private static final String RUN_FROM_TOOLBAR = "RunFromToolbar";
	private static final String RUN_FROM_FORM_BUTTON = "RunFromFormButton";
	private static final String RUN_FROM_TAB_BUTTON = "RunFromTabButton";
	private static final String RUN_SHARED = "RunShared";
	private static final String DISABLED = Refusal.DISABLED.getCode();
	private static final String DISABLED_KEY = AgentToolNames.DISABLED_KEY;

	private static final String NEVER_ACTION = "NeverAction";
	/** A frame fixture row's view whose ZoomOut is disabled. */
	private static final String FRAME_ROW_VIEW = """
			<form>
				<column />
				<row>
					<item>
						<textField binding="name" />
					</item>
				</row>
			</form>
			<actions>
				<zoomOut disabled="true" />
				<remove />
			</actions>
			""";
	/** An actions fixture view whose Cancel is disabled. */
	private static final String CANCEL_DISABLED_VIEW = """
			<form>
				<column />
				<row>
					<item>
						<textField binding="outcome" />
					</item>
				</row>
			</form>
			<actions>
				<ok />
				<cancel disabled="true" />
			</actions>
			""";
	/** An agent grid fixture view whose Never Action, tagged never, is disabled. */
	private static final String NEVER_DISABLED_VIEW = """
			<form>
				<column />
				<row>
					<item>
						<textField binding="name" />
					</item>
				</row>
			</form>
			<actions>
				<action className="NeverAction" displayName="Never Action" disabled="true" />
			</actions>
			""";

	private boolean originalAccessControl;
	private boolean addedAgentRole;
	private AgentConversationClient client;

	/**
	 * Lets the customer's users use agents, switches access control off as the agent's user has no menu items that
	 * reach the fixture's view, and makes a client for an agent of a user with the kitchen sink's role.
	 */
	@BeforeEach
	void agentSession() {
		originalAccessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = false;
		addedAgentRole = AgentConversationClient.allowAgents(c);
		client = new AgentConversationClient(u, AgentFixtures.commit(AgentFixtures.user("agent" + System.nanoTime(), AGENT_USER, DEV)));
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
	 * Run From Toolbar is listed as an enabled action has always been listed (no {@code disabled} key) until Disable
	 * Toolbar Action disables it: then it is listed with {@code disabled: true} and the same name and label, and running
	 * it is refused {@code disabled} without running the action; enabled again, it runs.
	 */
	@Test
	void aDisabledToolbarActionIsListedDisabledAndRefusedBeforeItRuns() {
		ProvidedRepository repository = AgentFixtures.spyRepository();
		try {
			// a spy of the real action, so that its runs are counted
			RunFromToolbar runFromToolbar = spy(new RunFromToolbar());
			AgentFixtures.substituteAction(ACTIONS_FIXTURE, RUN_FROM_TOOLBAR, runFromToolbar);
			String conversation = client.conversation(ACTIONS_FIXTURE);
			Map<String, Object> enabled = ok(client.observe(conversation));
			Map<String, Object> disabled = ok(client.set(conversation, ActionsFixture.disableToolbarActionPropertyName, Boolean.TRUE));
			AgentAnswer refused = client.action(conversation, RUN_FROM_TOOLBAR);
			verify(runFromToolbar, never()).execute(any(), any());
			ok(client.set(conversation, ActionsFixture.disableToolbarActionPropertyName, Boolean.FALSE));
			AgentAnswer ran = client.action(conversation, RUN_FROM_TOOLBAR);

			Map<String, Object> enabledEntry = action(enabled, RUN_FROM_TOOLBAR);
			Map<String, Object> disabledEntry = action(disabled, RUN_FROM_TOOLBAR);
			assertNotNull(enabledEntry, enabled.toString());
			assertNotNull(disabledEntry, disabled.toString());
			assertAll(() -> assertEquals(Map.of(AgentToolNames.NAME_KEY, RUN_FROM_TOOLBAR, AgentToolNames.LABEL_KEY, "Run From Toolbar"), enabledEntry),
						() -> assertEquals(Map.of(AgentToolNames.NAME_KEY, RUN_FROM_TOOLBAR, AgentToolNames.LABEL_KEY, "Run From Toolbar", DISABLED_KEY, Boolean.TRUE),
											disabledEntry),
						() -> assertRefused(refused, DISABLED),
						() -> assertEquals("RunFromToolbar is disabled", refused.message()),
						() -> ok(ran),
						() -> verify(runFromToolbar, times(1)).execute(any(), any()));
		}
		finally {
			ProvidedRepositoryFactory.set(repository);
		}
	}

	/**
	 * A button in a form or tab that Disable Form or Disable Tab disables is listed disabled and refused; a class two
	 * toolbar actions share stays enabled while either is enabled, and is listed disabled once both are.
	 */
	@Test
	void aButtonInADisabledContainerAndAClassWithEveryTriggerDisabledAreListedDisabled() {
		String conversation = client.conversation(ACTIONS_FIXTURE);
		Map<String, Object> opened = ok(client.observe(conversation));
		client.setOk(conversation, ActionsFixture.disableFormPropertyName, Boolean.TRUE);
		client.setOk(conversation, ActionsFixture.disableTabPropertyName, Boolean.TRUE);
		Map<String, Object> oneShared = ok(client.set(conversation, ActionsFixture.disableSharedFirstPropertyName, Boolean.TRUE));
		AgentAnswer formButton = client.action(conversation, RUN_FROM_FORM_BUTTON);
		AgentAnswer tabButton = client.action(conversation, RUN_FROM_TAB_BUTTON);
		Map<String, Object> bothShared = ok(client.set(conversation, ActionsFixture.disableSharedSecondPropertyName, Boolean.TRUE));
		AgentAnswer shared = client.action(conversation, RUN_SHARED);

		assertAll(() -> assertNull(entry(opened, RUN_FROM_FORM_BUTTON).get(DISABLED_KEY)),
					() -> assertNull(entry(opened, RUN_FROM_TAB_BUTTON).get(DISABLED_KEY)),
					() -> assertNull(entry(opened, RUN_SHARED).get(DISABLED_KEY)),
					() -> assertEquals(Boolean.TRUE, entry(oneShared, RUN_FROM_FORM_BUTTON).get(DISABLED_KEY)),
					() -> assertEquals(Boolean.TRUE, entry(oneShared, RUN_FROM_TAB_BUTTON).get(DISABLED_KEY)),
					() -> assertNull(entry(oneShared, RUN_SHARED).get(DISABLED_KEY), "the second shared action is enabled"),
					() -> assertEquals(Boolean.TRUE, entry(bothShared, RUN_SHARED).get(DISABLED_KEY)),
					() -> assertRefused(formButton, DISABLED),
					() -> assertRefused(tabButton, DISABLED),
					() -> assertRefused(shared, DISABLED),
					() -> assertNull(AgentConversationClient.value(bothShared, ActionsFixture.outcomePropertyName), "nothing ran"));
	}

	/**
	 * Disable Save disables Save and OK, and Disable Delete disables Delete: each is listed disabled and its tool is
	 * refused {@code disabled}, so nothing is saved or deleted; Cancel, which has no condition, stays enabled.
	 */
	@Test
	void aDisabledSaveOkOrDeleteIsListedDisabledAndRefused() {
		String conversation = client.conversation(ACTIONS_FIXTURE);
		Map<String, Object> opened = ok(client.observe(conversation));
		client.setOk(conversation, ActionsFixture.disableSavePropertyName, Boolean.TRUE);
		Map<String, Object> disabled = ok(client.set(conversation, ActionsFixture.disableDeletePropertyName, Boolean.TRUE));
		AgentAnswer save = client.call(AgentToolNames.SAVE, args(conversation));
		AgentAnswer okTool = client.call(AgentToolNames.OK, args(conversation));
		AgentAnswer delete = client.call(AgentToolNames.DELETE, args(conversation, AgentToolNames.CONFIRMED_KEY, Boolean.TRUE));
		Map<String, Object> after = ok(client.observe(conversation));

		assertAll(() -> assertEquals(List.of(), disabledNames(opened)),
					() -> assertEquals(List.of("Save", "Delete", "OK"), disabledNames(disabled)),
					() -> assertNull(entry(disabled, "Cancel").get(DISABLED_KEY)),
					() -> assertRefused(save, DISABLED),
					() -> assertRefused(okTool, DISABLED),
					() -> assertRefused(delete, DISABLED),
					() -> assertEquals(Boolean.FALSE, after.get(AgentToolNames.PERSISTED_KEY), "not saved"));
	}

	/**
	 * Run Without Trigger, which the view hides, and Run From Event, which only an event fires, are not listed, whatever
	 * else is disabled, and are refused {@code actionNotOffered}, not {@code disabled}.
	 */
	@Test
	void hiddenAndEventOnlyActionsStayOut() {
		String conversation = client.conversation(ACTIONS_FIXTURE);
		Map<String, Object> opened = ok(client.observe(conversation));
		Map<String, Object> disabled = ok(client.set(conversation, ActionsFixture.disableFormPropertyName, Boolean.TRUE));
		AgentAnswer hidden = client.action(conversation, "RunWithoutTrigger");
		AgentAnswer evented = client.action(conversation, "RunFromEvent");

		assertAll(() -> assertFalse(actions(opened).contains("RunWithoutTrigger"), actions(opened).toString()),
					() -> assertFalse(actions(disabled).contains("RunWithoutTrigger"), actions(disabled).toString()),
					() -> assertFalse(actions(disabled).contains("RunFromEvent"), actions(disabled).toString()),
					() -> assertRefused(hidden, AgentRefusal.ACTION_NOT_OFFERED),
					() -> assertRefused(evented, AgentRefusal.ACTION_NOT_OFFERED));
	}

	/**
	 * As the browsers show no trigger for an action the user's role may not run, the observation leaves it out, enabled
	 * or disabled: a user who may create and read the fixture but not update or delete it, or run its actions, is
	 * offered Save, OK and Cancel only. Running a custom action or Delete is refused {@code security}, not
	 * {@code disabled}, even while the view disables it, as no condition would ever let the user run it.
	 */
	@Test
	void anActionTheUserMayNotRunIsNotListedAndIsRefusedForSecurity() {
		AgentConversationClient limited = new AgentConversationClient(u, AgentFixtures.agentUser(AGENT_USER));
		User user = limited.principal().user();
		AgentFixtures.permit(user, ACTIONS_FIXTURE, DocumentPermission.CR__D);
		AgentFixtures.permit(user, ActionsFixtureRow.DOCUMENT_NAME, DocumentPermission.CR__D);
		String conversation = limited.conversation(ACTIONS_FIXTURE);
		Map<String, Object> opened = ok(limited.observe(conversation));
		limited.setOk(conversation, ActionsFixture.disableToolbarActionPropertyName, Boolean.TRUE);
		Map<String, Object> disabled = ok(limited.set(conversation, ActionsFixture.disableDeletePropertyName, Boolean.TRUE));
		AgentAnswer toolbar = limited.action(conversation, RUN_FROM_TOOLBAR);
		AgentAnswer delete = limited.call(AgentToolNames.DELETE, args(conversation, AgentToolNames.CONFIRMED_KEY, Boolean.TRUE));

		assertAll(() -> assertEquals(List.of("Save", "OK", "Cancel"), actions(opened)),
					() -> assertEquals(List.of("Save", "OK", "Cancel"), actions(disabled)),
					() -> assertRefused(toolbar, AgentRefusal.SECURITY),
					() -> assertRefused(delete, AgentRefusal.SECURITY));
	}

	/**
	 * A ZoomOut the zoomed-in view disables is listed disabled and refused {@code disabled}, before the person is asked
	 * about the row's edited handler, and the row stays zoomed into. Cancel is never listed disabled, as it always runs:
	 * a view whose Cancel is disabled still lists it enabled, and cancelling ends the conversation.
	 */
	@Test
	void aDisabledZoomOutIsRefusedAndCancelIsNeverListedDisabled() {
		ProvidedRepository repository = AgentFixtures.spyRepository();
		try {
			AgentFixtures.substituteView(c, AgentConversationClient.KITCHEN_SINK, AgentFrameFixtureRow.DOCUMENT_NAME, FRAME_ROW_VIEW);
			AgentFixtures.substituteView(c, AgentConversationClient.KITCHEN_SINK, ACTIONS_FIXTURE, CANCEL_DISABLED_VIEW);
			String fixture = client.conversation(AgentFrameFixture.DOCUMENT_NAME);
			String zoomed = AgentConversationClient.c(ok(client.call(AgentToolNames.ADD, args(fixture, AgentToolNames.BINDING_KEY, AgentFrameFixture.rowsPropertyName))));
			Map<String, Object> inRow = ok(client.observe(zoomed));
			AgentAnswer zoomOut = client.call(AgentToolNames.ZOOM_OUT, args(zoomed));
			Map<String, Object> stillInRow = ok(client.observe(zoomed));
			String actionsFixture = client.conversation(ACTIONS_FIXTURE);
			Map<String, Object> cancelShown = ok(client.observe(actionsFixture));
			Map<String, Object> cancelled = ok(client.call(AgentToolNames.CANCEL, args(actionsFixture)));

			assertAll(() -> assertEquals(Boolean.TRUE, entry(inRow, "ZoomOut").get(DISABLED_KEY)),
						() -> assertRefused(zoomOut, DISABLED),
						() -> assertEquals("ZoomOut is disabled", zoomOut.message()),
						() -> assertNull(zoomOut.confirmation(), "the person is not asked"),
						() -> assertNotNull(action(stillInRow, "ZoomOut"), "still zoomed in: " + actions(stillInRow)),
						() -> assertNull(entry(cancelShown, "Cancel").get(DISABLED_KEY)),
						() -> assertEquals(Boolean.TRUE, cancelled.get(AgentToolNames.CANCELLED_KEY)));
		}
		finally {
			ProvidedRepositoryFactory.set(repository);
		}
	}

	/**
	 * A {@code never} action the view also disables is listed with both, and refused {@code notForAgents}, which comes
	 * before {@code disabled}.
	 */
	@Test
	void aNeverActionThatIsAlsoDisabledIsRefusedAsNeverFirst() {
		ProvidedRepository repository = AgentFixtures.spyRepository();
		try {
			AgentFixtures.substituteView(c, AgentConversationClient.KITCHEN_SINK, AgentGridFixture.DOCUMENT_NAME, NEVER_DISABLED_VIEW);
			String conversation = client.conversation(AgentGridFixture.DOCUMENT_NAME);
			Map<String, Object> opened = ok(client.observe(conversation));
			AgentAnswer refused = client.action(conversation, NEVER_ACTION);

			assertAll(() -> assertEquals(Map.of(AgentToolNames.NAME_KEY, NEVER_ACTION, AgentToolNames.LABEL_KEY, "Never Action",
												AgentToolNames.POLICY_KEY, "never", DISABLED_KEY, Boolean.TRUE),
												entry(opened, NEVER_ACTION)),
						() -> assertRefused(refused, AgentRefusal.NOT_FOR_AGENTS));
		}
		finally {
			ProvidedRepositoryFactory.set(repository);
		}
	}

	/**
	 * Returns the action an observation lists by name, failing when it does not list it.
	 */
	private static Map<String, Object> entry(Map<String, Object> observation, String name) {
		Map<String, Object> result = action(observation, name);
		assertNotNull(result, name + " in " + actions(observation));
		return result;
	}

	/**
	 * Returns the names of the actions an observation lists disabled, in its order.
	 */
	private static List<String> disabledNames(Map<String, Object> observation) {
		return AgentFixtures.list(observation, AgentConversationClient.ACTIONS).stream()
								.filter(entry -> Boolean.TRUE.equals(entry.get(DISABLED_KEY)))
								.map(entry -> (String) entry.get(AgentToolNames.NAME_KEY))
								.toList();
	}
}
