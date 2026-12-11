package org.skyve.impl.web.service.agent.mcp;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.skyve.impl.web.service.agent.mcp.McpClient.AGENT_USER;
import static org.skyve.impl.web.service.agent.mcp.McpClient.issue;
import static org.skyve.impl.web.service.agent.mcp.McpClient.list;
import static org.skyve.impl.web.service.agent.mcp.McpClient.result;
import static org.skyve.impl.web.service.agent.mcp.McpClient.user;

import java.math.BigDecimal;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.domain.types.Decimal5;
import org.skyve.impl.agent.AgentTokens;
import org.skyve.impl.agent.TaskRunnerStaticSingleton;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.service.agent.AgentSchemas;
import org.skyve.impl.web.service.agent.DefaultTaskRunner;
import org.skyve.impl.web.service.agent.TaskFixtures;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.user.User;
import org.skyve.util.JSON;

import modules.admin.User.UserExtension;
import modules.kitchensink.domain.AgentFixtureCategory;
import util.AbstractH2TestTruncate;

/**
 * Lists, describes and runs the kitchen sink's Make Claim task through the real {@link McpServlet}: a read token lists
 * the two catalogue tools and not {@code runTask}; each answer's structured content holds to the tool's output schema
 * as {@code tools/list} gave it; and a run that fails is a tool error {@code taskFailed} whose step and inner refusal
 * are in the error, with the inner code and message under {@code cause}, so that the transport's flattening of a
 * refusal's detail beside its code and message cannot hide them.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class McpTaskH2Test extends AbstractH2TestTruncate {
	private static final String KITCHEN_SINK = "kitchensink";
	private static final String DEV = "kitchensink.dev";
	private static final String MAKE_CLAIM = "MakeClaim";
	private static final String TASK = "task";
	private static final String SEARCH_TASKS = "searchTasks";
	private static final String DESCRIBE_TASK = "describeTask";
	private static final String RUN_TASK = "runTask";

	private User superUser;
	private boolean addedAgentRole;
	private String serverUrl;
	private boolean accessControl;
	private ProvidedRepository repository;
	private McpClient writer;
	private McpClient reader;
	/** Each tool's output schema, as the write token's {@code tools/list} answered it. */
	private Map<String, Map<String, Object>> outputSchemas;

	/**
	 * Lets the customer's users use agents, switches access control off as the agent's user has no menu item that
	 * reaches the claim's view, installs the task runner and a repository that holds Make Claim, adds the Fares
	 * category, and makes a client with a {@code write} token and one with a {@code read} token of a user with the
	 * kitchen sink's role.
	 */
	@BeforeEach
	void tokens() throws Exception {
		superUser = CORE.getPersistence().getUser();
		addedAgentRole = ((CustomerImpl) superUser.getCustomer()).getAgentRoles().add(AGENT_USER);
		serverUrl = UtilImpl.SERVER_URL;
		UtilImpl.SERVER_URL = McpClient.SERVER_URL;
		accessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = false;
		TaskRunnerStaticSingleton.set(new DefaultTaskRunner());
		Map<String, TaskMetaData> tasks = new HashMap<>();
		tasks.put(MAKE_CLAIM, TaskFixtures.file(MAKE_CLAIM));
		repository = TaskFixtures.stubTasks(tasks);

		AgentFixtureCategory fares = AgentFixtureCategory.newInstance();
		fares.setName("Fares");
		fares.setKind(AgentFixtureCategory.Kind.travel);
		fares.setTaxRate(new Decimal5("0.10000"));
		fares.setTaxable(Boolean.TRUE);
		fares.setActive(Boolean.TRUE);
		McpClient.commit(fares);

		UserExtension agentUser = user("taskAgent", AGENT_USER, DEV);
		writer = new McpClient(superUser).token(issue(agentUser, AgentTokens.WRITE_SCOPE));
		reader = new McpClient(superUser).token(issue(agentUser, AgentTokens.READ_SCOPE));
		outputSchemas = new LinkedHashMap<>();
		for (Map<String, Object> tool : tools(writer)) {
			@SuppressWarnings("unchecked")
			Map<String, Object> schema = (Map<String, Object>) tool.get("outputSchema");
			outputSchemas.put((String) tool.get("name"), schema);
		}
	}

	/**
	 * Restores the repository, the customer's agent roles, the server's URL, access control and the test's user.
	 */
	@AfterEach
	void restore() {
		ProvidedRepositoryFactory.set(repository);
		AbstractPersistence.get().setUser(superUser);
		if (addedAgentRole) {
			((CustomerImpl) superUser.getCustomer()).getAgentRoles().remove(AGENT_USER);
		}
		UtilImpl.SERVER_URL = serverUrl;
		UtilImpl.ACCESS_CONTROL = accessControl;
	}

	/**
	 * A read token lists {@code searchTasks} and {@code describeTask} but not {@code runTask}; a write token lists all
	 * three, {@code runTask} last.
	 */
	@Test
	void theTaskToolsAreListedByScope() throws Exception {
		List<String> read = names(tools(reader));
		List<String> write = names(tools(writer));

		assertAll(() -> assertTrue(read.containsAll(List.of(SEARCH_TASKS, DESCRIBE_TASK)), read.toString()),
					() -> assertFalse(read.contains(RUN_TASK), read.toString()),
					() -> assertTrue(write.containsAll(List.of(SEARCH_TASKS, DESCRIBE_TASK)), write.toString()),
					() -> assertEquals(RUN_TASK, write.get(write.size() - 1), write.toString()));
	}

	/**
	 * Make Claim is found by text, described with its inputs as JSON Schema, and run: the claim is saved, and the
	 * output is its tax; each answer holds to its tool's output schema.
	 */
	@Test
	void makeClaimIsFoundDescribedAndRun() throws Exception {
		Map<String, Object> found = ok(writer, SEARCH_TASKS, Map.of("text", "claim"));
		Map<String, Object> described = ok(writer, DESCRIBE_TASK, Map.of(TASK, KITCHEN_SINK + '.' + MAKE_CLAIM));
		Map<String, Object> ran = ok(writer, RUN_TASK, Map.of(TASK, KITCHEN_SINK + '.' + MAKE_CLAIM,
																"inputs", Map.of("kind", "Travel", "category", "Fares", "amount", "22.00")));

		Map<?, ?> inputs = (Map<?, ?>) described.get("inputs");
		Map<?, ?> outputs = (Map<?, ?>) ran.get("outputs");
		assertAll(() -> assertEquals(List.of(KITCHEN_SINK + '.' + MAKE_CLAIM), list(found, "tasks").stream().map(task -> task.get(TASK)).toList()),
					() -> assertEquals(List.of("category", "amount"), inputs.get("required"), inputs.toString()),
					() -> assertEquals("done", ran.get("status")),
					() -> assertEquals(0, new BigDecimal("2.00").compareTo(new BigDecimal(String.valueOf(outputs.get("tax")))), ran.toString()),
					() -> assertEquals(1, list(ran, "saved").size(), ran.toString()));
	}

	/**
	 * A run whose category matches nothing is a tool error {@code taskFailed}: the step, the statement and the run are
	 * beside the code, and the inner {@code noMatch} with its message is under {@code cause}.
	 */
	@Test
	void aFailedRunIsAToolErrorWithItsCause() throws Exception {
		Map<String, Object> refused = result(writer.post(writer.call(RUN_TASK, Map.of(TASK, KITCHEN_SINK + '.' + MAKE_CLAIM,
																						"inputs", Map.of("kind", "Travel", "category", "Nothing like it", "amount", "22.00")))));
		@SuppressWarnings("unchecked")
		Map<String, Object> error = (Map<String, Object>) Objects.requireNonNull(JSON.unmarshall(text(refused), Map.class)).get("error");
		Map<?, ?> cause = (Map<?, ?>) error.get("cause");

		assertAll(() -> assertEquals(Boolean.TRUE, refused.get("isError")),
					() -> assertEquals("taskFailed", error.get("code"), error.toString()),
					() -> assertEquals("steps[2]", error.get("step"), error.toString()),
					() -> assertEquals("find", error.get("statement"), error.toString()),
					() -> assertTrue(error.get("run") instanceof String, error.toString()),
					() -> assertEquals("noMatch", cause.get("code"), error.toString()),
					() -> assertTrue(cause.get("message") instanceof String, error.toString()));
	}

	/**
	 * Lists a client's tools.
	 */
	private static List<Map<String, Object>> tools(McpClient client) throws Exception {
		return list(result(client.post(client.modern("tools/list", Map.of()))), "tools");
	}

	/**
	 * Returns the tools' names, in order.
	 */
	private static List<String> names(List<Map<String, Object>> tools) {
		return tools.stream().map(tool -> (String) tool.get("name")).toList();
	}

	/**
	 * Calls a tool, asserts its result is not an error, checks its structured content against the tool's output schema
	 * and that its text block holds the same JSON, and returns the structured content.
	 */
	@SuppressWarnings("unchecked")
	private Map<String, Object> ok(McpClient client, String tool, Map<String, Object> arguments) throws Exception {
		Map<String, Object> result = result(client.post(client.call(tool, arguments)));
		assertEquals(Boolean.FALSE, result.get("isError"), result.toString());
		Map<String, Object> structured = (Map<String, Object>) Objects.requireNonNull(result.get("structuredContent"), result.toString());
		AgentSchemas.assertValid(structured, Objects.requireNonNull(outputSchemas.get(tool), tool), tool);
		assertEquals(structured, JSON.unmarshall(text(result), Map.class), "the text block");
		return structured;
	}

	/**
	 * Returns a result's one text block.
	 */
	private static String text(Map<String, Object> result) {
		List<Map<String, Object>> content = list(result, "content");
		assertEquals(1, content.size(), result.toString());
		return (String) content.get(0).get("text");
	}
}
