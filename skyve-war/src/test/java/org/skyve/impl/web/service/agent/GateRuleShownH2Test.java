package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.skyve.impl.web.service.agent.AgentConversationClient.AGENT_USER;
import static org.skyve.impl.web.service.agent.AgentConversationClient.args;
import static org.skyve.impl.web.service.agent.AgentConversationClient.assertRefused;
import static org.skyve.impl.web.service.agent.AgentConversationClient.c;
import static org.skyve.impl.web.service.agent.AgentConversationClient.ok;
import static org.skyve.impl.web.service.agent.AgentConversationClient.open;
import static org.skyve.impl.web.service.agent.AgentFixtures.DEV;
import static org.skyve.impl.web.service.agent.AgentFixtures.agentUser;
import static org.skyve.impl.web.service.agent.TaskFixtures.task;

import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.agent.AgentAnswer;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.metadata.repository.task.TaskProblem;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.repository.ProvidedRepository;

import modules.admin.domain.Tag;
import modules.test.AbstractSkyveTest;

/**
 * An agent reads the rule of each problem the EL gate refuses an expression for, in brackets before the problem's
 * message: in the {@code invalid} refusal of an {@code ok} whose record holds text from data the gate refuses, and in
 * a task's {@code expressionRefused} problems, both where {@code runTask} refuses it {@code taskInvalid} and where
 * {@code describeTask} lists them.
 */
class GateRuleShownH2Test extends AbstractSkyveTest {
	private static final String KITCHEN_SINK = TaskFixtures.KITCHEN_SINK;

	private final Map<String, TaskMetaData> tasks = new LinkedHashMap<>();
	private ProvidedRepository repository;
	private boolean addedAgentRole;
	private boolean originalAccessControl;

	/**
	 * Lets the customer's users use agents, switches access control off, so that an agent opens a tag as its roles'
	 * permissions allow, and installs a repository that answers the test's tasks.
	 */
	@BeforeEach
	void agents() {
		originalAccessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = false;
		addedAgentRole = AgentConversationClient.allowAgents(c);
		repository = TaskFixtures.stubTasks(tasks);
	}

	/**
	 * Restores the repository, access control, the customer's agent roles and the test user.
	 */
	@AfterEach
	void restore() {
		ProvidedRepositoryFactory.set(repository);
		UtilImpl.ACCESS_CONTROL = originalAccessControl;
		AgentConversationClient.disallowAgents(c, addedAgentRole);
		AbstractPersistence.get().setUser(u);
	}

	/**
	 * A tag whose condition calls a method on the bean, with no action document to read it against, is refused
	 * {@code invalid} when the agent OKs it, and the refusal names the rule, {@code unknownMethod}, before the gate's
	 * message.
	 */
	@Test
	void anInvalidOkNamesTheRule() {
		AgentConversationClient client = new AgentConversationClient(u, agentUser(AGENT_USER, "admin.BasicUser"));
		String conversation = c(ok(client.open(open(Tag.MODULE_NAME, Tag.DOCUMENT_NAME, null))));
		conversation = client.setOk(conversation, Tag.namePropertyName, "Rule shown " + System.nanoTime());
		conversation = client.setOk(conversation, Tag.documentConditionPropertyName, "{el:bean.isPersisted()}");

		AgentAnswer refused = client.call(AgentToolNames.OK, args(conversation));
		Map<String, Object> detail = assertRefused(refused, AgentRefusal.INVALID);
		String message = refused.message();

		assertAll(() -> assertTrue(message.contains("is refused in text from data: [unknownMethod] At line 1, column 6: "), message),
					() -> assertEquals(List.of(message), detail.get(AgentRefusal.MESSAGES_KEY), detail.toString()));
	}

	/**
	 * A task whose expression multiplies a decimal input is refused {@code taskInvalid} by {@code runTask}, and listed
	 * invalid by {@code describeTask}, with an {@code expressionRefused} problem whose message names the rule,
	 * {@code decimalOperator}, before the gate's message and its fix.
	 */
	@Test
	void aTasksRefusedExpressionNamesTheRule() {
		tasks.put("Doubles", task("Doubles", "creates", null, """
				<description>Doubles an amount with an operator.</description>
				<inputs><input name="amount" type="decimal2" required="true" /></inputs>
				<steps>
					<new document="AgentFixture" />
					<set binding="amount" expression="{el:amount * 2}" />
				</steps>
				"""));
		AgentConversationClient client = new AgentConversationClient(u, agentUser(AGENT_USER, DEV));
		Map<String, Object> inputs = Map.of("amount", "1.25");

		Map<String, Object> invalid = assertRefused(client.call(AgentToolNames.RUN_TASK,
																Map.of(AgentToolNames.TASK_KEY, KITCHEN_SINK + ".Doubles", AgentToolNames.INPUTS_KEY, inputs)),
													DefaultTaskRunner.TASK_INVALID);
		Map<String, Object> described = Objects.requireNonNull(client.call(AgentToolNames.DESCRIBE_TASK,
																			Map.of(AgentToolNames.TASK_KEY, KITCHEN_SINK + ".Doubles")).result());
		Map<String, Object> run = only(invalid, DefaultTaskRunner.PROBLEMS_KEY);
		Map<String, Object> listed = only(described, AgentToolNames.INVALID_KEY);
		String shown = "is refused: Expression amount * 2 is refused in a task expression: [decimalOperator] At line 1, column 8: ";

		assertAll(() -> assertEquals(TaskProblem.EXPRESSION_REFUSED, run.get(AgentToolNames.CODE_KEY), run.toString()),
					() -> assertTrue(String.valueOf(run.get(AgentToolNames.MESSAGE_KEY)).contains(shown), run.toString()),
					() -> assertTrue(String.valueOf(run.get(AgentToolNames.MESSAGE_KEY)).endsWith("Write `amount.multiply(newDecimal2(2))`."), run.toString()),
					() -> assertEquals(run, listed, "describeTask lists the problem runTask refuses"));
	}

	/**
	 * Returns the one problem a list in a map holds.
	 *
	 * @param map the result or refusal detail
	 * @param key the list's key
	 * @return the problem
	 */
	@SuppressWarnings("unchecked")
	private static Map<String, Object> only(Map<String, Object> map, String key) {
		List<Map<String, Object>> problems = (List<Map<String, Object>>) Objects.requireNonNull(map.get(key), () -> key + " in " + map);
		assertEquals(1, problems.size(), problems.toString());
		return problems.get(0);
	}
}
