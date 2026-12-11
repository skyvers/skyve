package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.skyve.impl.web.service.agent.AgentConversationClient.AGENT_USER;
import static org.skyve.impl.web.service.agent.AgentConversationClient.assertRefused;
import static org.skyve.impl.web.service.agent.AgentFixtures.DEV;
import static org.skyve.impl.web.service.agent.AgentFixtures.agentUser;
import static org.skyve.impl.web.service.agent.AgentFixtures.result;
import static org.skyve.impl.web.service.agent.TaskFixtures.file;
import static org.skyve.impl.web.service.agent.TaskFixtures.task;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.agent.AgentPrincipal;
import org.skyve.agent.AgentTool;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.repository.ProvidedRepository;

import modules.test.AbstractSkyveTest;

/**
 * Lists and describes tasks through the agent service's catalogue tools, as an agent with a {@code read} token would:
 * {@code searchTasks} lists only the tasks whose role the caller holds (a module role, or a role of another module
 * named {@code <module>.<role>}) and whose first document they can open, filtered by text, module and effect (at
 * most), a page at a time; {@code describeTask} gives the contract as JSON Schema with {@code x-skyve}, and refuses
 * any task the caller cannot see {@code notFound}; {@code describeSystem} lists the first tasks; and a {@code read}
 * token lists the two catalogue tools but not {@code runTask}.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class AgentTaskCatalogueH2Test extends AbstractSkyveTest {
	private static final String KITCHEN_SINK = TaskFixtures.KITCHEN_SINK;
	private static final String NEW_CLAIM = "<steps><new document=\"AgentFixture\" /></steps>";
	private static final String TASKS = AgentToolNames.TASKS_KEY;
	private static final String TASK = AgentToolNames.TASK_KEY;

	private final Map<String, TaskMetaData> tasks = new LinkedHashMap<>();
	private ProvidedRepository repository;
	private AgentPrincipal reader;
	private boolean originalAccessControl;
	private boolean addedAgentRole;

	/**
	 * Lets the customer's users use agents, switches access control off, answers the test's tasks from the repository
	 * and makes a {@code read} principal of a user with the kitchen sink's role.
	 */
	@BeforeEach
	void agentSession() throws Exception {
		originalAccessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = false;
		addedAgentRole = AgentConversationClient.allowAgents(c);
		tasks.put("Visible", task("Visible", "creates", null, "<description>Makes a claim. It is visible.</description><roles><role name=\"dev\" /></roles>" + NEW_CLAIM));
		tasks.put("OtherRole", task("OtherRole", "creates", null, "<description>Needs a role no one holds.</description><roles><role name=\"nobody\" /></roles>" + NEW_CLAIM));
		tasks.put("OtherModuleRole", task("OtherModuleRole", "creates", null,
											"<description>Needs an admin role.</description><roles><role name=\"admin.SecurityAdministrator\" /></roles>" + NEW_CLAIM));
		tasks.put("HeldModuleRole", task("HeldModuleRole", "creates", null,
											"<description>Names the kitchen sink role in full.</description><roles><role name=\"kitchensink.dev\" /></roles>" + NEW_CLAIM));
		tasks.put("Unopenable", task("Unopenable", "creates", null,
										"<description>Opens what the user cannot.</description><steps><new module=\"admin\" document=\"Contact\" /></steps>"));
		tasks.put("Reader", task("Reader", "reads", null, "<description>Reads a claim. Then more.</description>" + NEW_CLAIM));
		tasks.put("MakeClaim", file("MakeClaim"));
		repository = TaskFixtures.stubTasks(tasks);
		reader = AgentFixtures.principal(agentUser(AGENT_USER, DEV));
	}

	/**
	 * Restores the repository, access control, the customer's agent roles and the test user on the persistence.
	 */
	@AfterEach
	void restore() {
		ProvidedRepositoryFactory.set(repository);
		UtilImpl.ACCESS_CONTROL = originalAccessControl;
		AgentConversationClient.disallowAgents(c, addedAgentRole);
		AbstractPersistence.get().setUser(u);
	}

	/**
	 * {@code searchTasks} lists the tasks the caller holds a role of and can open the first document of, in order,
	 * each with its key, title (its name split), summary (the first sentence), store, effect and confirm; the others
	 * are not listed, and {@code describeTask} and {@code runTask} of them are {@code notFound}.
	 */
	@Test
	void onlyTheTasksTheCallerMayRunAreListed() {
		Map<String, Object> found = result(reader, AgentToolNames.SEARCH_TASKS, Map.of());
		List<Map<String, Object>> listed = list(found, TASKS);
		Map<String, Object> visible = listed.get(0);

		assertAll(() -> assertEquals(List.of("kitchensink.Visible", "kitchensink.HeldModuleRole", "kitchensink.Reader", "kitchensink.MakeClaim"), keys(listed)),
					() -> assertEquals("Visible", visible.get(AgentToolNames.TITLE_KEY)),
					() -> assertEquals("Makes a claim.", visible.get(AgentToolNames.SUMMARY_KEY)),
					() -> assertEquals("file", visible.get(AgentToolNames.STORE_KEY)),
					() -> assertEquals("creates", visible.get(AgentToolNames.EFFECT_KEY)),
					() -> assertEquals("none", visible.get(AgentToolNames.CONFIRM_KEY)),
					() -> assertEquals("Make Claim", listed.get(3).get(AgentToolNames.TITLE_KEY), "a title is the name split"),
					() -> assertEquals(Integer.valueOf(4), found.get(AgentToolNames.TOTAL_TASKS_KEY)),
					() -> assertEquals(Boolean.FALSE, found.get(AgentToolNames.MORE_KEY)),
					() -> assertRefused(AgentFixtures.call(reader, AgentToolNames.DESCRIBE_TASK, Map.of(TASK, "kitchensink.OtherRole")), AgentRefusal.NOT_FOUND),
					() -> assertRefused(AgentFixtures.call(reader, AgentToolNames.DESCRIBE_TASK, Map.of(TASK, "kitchensink.OtherModuleRole")), AgentRefusal.NOT_FOUND),
					() -> assertRefused(AgentFixtures.call(reader, AgentToolNames.DESCRIBE_TASK, Map.of(TASK, "kitchensink.Unopenable")), AgentRefusal.NOT_FOUND),
					() -> assertRefused(AgentFixtures.call(reader, AgentToolNames.DESCRIBE_TASK, Map.of(TASK, "kitchensink.Nothing")), AgentRefusal.NOT_FOUND),
					() -> assertRefused(AgentFixtures.call(reader, AgentToolNames.DESCRIBE_TASK, Map.of(TASK, "Visible")), AgentRefusal.NOT_FOUND),
					() -> assertRefused(AgentFixtures.call(reader, AgentToolNames.DESCRIBE_TASK, Map.of(TASK, "kitchensink.")), AgentRefusal.NOT_FOUND));
	}

	/**
	 * {@code searchTasks} filters by text in the title or description (ignoring case), by module, and by an effect
	 * that is at most the one asked for, and pages from {@code start} by {@code limit}; a text too short, an effect
	 * that is not one, and a limit out of range are {@code badRequest}.
	 */
	@Test
	void theSearchFiltersAndPages() {
		List<String> text = keys(list(result(reader, AgentToolNames.SEARCH_TASKS, Map.of(AgentToolNames.TEXT_KEY, "VISIBLE")), TASKS));
		List<String> reads = keys(list(result(reader, AgentToolNames.SEARCH_TASKS, Map.of(AgentToolNames.EFFECT_KEY, "reads")), TASKS));
		List<String> updates = keys(list(result(reader, AgentToolNames.SEARCH_TASKS, Map.of(AgentToolNames.EFFECT_KEY, "updates")), TASKS));
		List<String> admin = keys(list(result(reader, AgentToolNames.SEARCH_TASKS, Map.of(AgentToolNames.MODULE_KEY, "admin")), TASKS));
		Map<String, Object> page = result(reader, AgentToolNames.SEARCH_TASKS, Map.of(AgentToolNames.START_KEY, Long.valueOf(1), AgentToolNames.LIMIT_KEY, Long.valueOf(2)));
		Map<String, Object> beyond = result(reader, AgentToolNames.SEARCH_TASKS, Map.of(AgentToolNames.START_KEY, Long.valueOf(9)));

		assertAll(() -> assertEquals(List.of("kitchensink.Visible"), text),
					() -> assertEquals(List.of("kitchensink.Reader"), reads),
					() -> assertEquals(List.of("kitchensink.Visible", "kitchensink.HeldModuleRole", "kitchensink.Reader", "kitchensink.MakeClaim"), updates),
					() -> assertTrue(admin.isEmpty(), admin.toString()),
					() -> assertEquals(List.of("kitchensink.HeldModuleRole", "kitchensink.Reader"), keys(list(page, TASKS))),
					() -> assertEquals(Boolean.TRUE, page.get(AgentToolNames.MORE_KEY)),
					() -> assertTrue(list(beyond, TASKS).isEmpty()),
					() -> assertRefused(AgentFixtures.call(reader, AgentToolNames.SEARCH_TASKS, Map.of(AgentToolNames.TEXT_KEY, "V")), AgentRefusal.BAD_REQUEST),
					() -> assertRefused(AgentFixtures.call(reader, AgentToolNames.SEARCH_TASKS, Map.of(AgentToolNames.EFFECT_KEY, "writes")), AgentRefusal.BAD_REQUEST),
					() -> assertRefused(AgentFixtures.call(reader, AgentToolNames.SEARCH_TASKS, Map.of(AgentToolNames.LIMIT_KEY, Long.valueOf(51))), AgentRefusal.BAD_REQUEST),
					() -> assertRefused(AgentFixtures.call(reader, AgentToolNames.SEARCH_TASKS, Map.of("other", "x")), AgentRefusal.BAD_REQUEST));
	}

	/**
	 * {@code describeTask} of the claim task gives its description, examples and contract: its inputs as JSON Schema
	 * in contract order with their titles, types and {@code x-skyve} (the kind's enumeration values, the amount's
	 * decimal type), the required ones, and its output; with the confirms and holds of the scan, and no {@code invalid}.
	 */
	@Test
	void describeTaskGivesTheContractAsJsonSchema() {
		Map<String, Object> described = result(reader, AgentToolNames.DESCRIBE_TASK, Map.of(TASK, "kitchensink.MakeClaim"));
		Map<String, Object> inputs = map(described, AgentToolNames.INPUTS_KEY);
		Map<String, Object> properties = map(inputs, "properties");
		Map<String, Object> kind = map(properties, "kind");
		Map<String, Object> amount = map(properties, "amount");
		Map<String, Object> category = map(properties, "category");
		Map<String, Object> tax = map(map(map(described, AgentToolNames.OUTPUTS_KEY), "properties"), "tax");
		AgentSchemas.assertWellFormed(inputs, "inputs");
		AgentSchemas.assertWellFormed(map(described, AgentToolNames.OUTPUTS_KEY), "outputs");

		assertAll(() -> assertEquals("kitchensink.MakeClaim", described.get(TASK)),
					() -> assertEquals("Make Claim", described.get(AgentToolNames.TITLE_KEY)),
					() -> assertEquals(List.of("Claim 22.00 for travel in the Fares category."), described.get(AgentToolNames.EXAMPLES_KEY)),
					() -> assertEquals(List.of("kind", "category", "amount"), new ArrayList<>(properties.keySet()), "contract order"),
					() -> assertEquals(List.of("category", "amount"), inputs.get("required"), "the typed input and the one said to be"),
					() -> assertEquals(List.of("Travel", "Office"), kind.get("enum")),
					() -> assertEquals("Kind", kind.get("title")),
					() -> assertEquals("enumeration", map(kind, AgentToolNames.X_SKYVE_KEY).get("type")),
					() -> assertEquals("kitchensink.AgentFixture.kind", map(kind, AgentToolNames.X_SKYVE_KEY).get("attribute")),
					() -> assertEquals("number", amount.get("type")),
					() -> assertEquals("decimal2", map(amount, AgentToolNames.X_SKYVE_KEY).get("type")),
					() -> assertEquals("Category", category.get("title")),
					() -> assertEquals("string", category.get("type")),
					() -> assertFalse(category.containsKey("maxLength"), "a typed text input has no length"),
					() -> assertEquals("number", tax.get("type")),
					() -> assertEquals(List.of(), described.get(AgentToolNames.CONFIRMS_KEY)),
					() -> assertEquals(List.of(), described.get(AgentToolNames.HOLDS_KEY)),
					() -> assertNull(described.get(AgentToolNames.INVALID_KEY)));
	}

	/**
	 * {@code describeSystem} lists the tasks the caller may run, each its key and summary.
	 */
	@Test
	void describeSystemListsTheTasks() {
		List<Map<String, Object>> listed = list(result(reader, AgentToolNames.DESCRIBE_SYSTEM, Map.of()), TASKS);

		assertAll(() -> assertEquals(List.of("kitchensink.Visible", "kitchensink.HeldModuleRole", "kitchensink.Reader", "kitchensink.MakeClaim"), keys(listed)),
					() -> assertEquals("Reads a claim.", listed.get(2).get(AgentToolNames.SUMMARY_KEY)));
	}

	/**
	 * A {@code read} token lists {@code searchTasks} and {@code describeTask} and not {@code runTask}.
	 */
	@Test
	void aReadTokenListsTheCatalogueToolsOnly() {
		List<String> names = new ArrayList<>();
		for (AgentTool tool : AgentTools.tools(reader)) {
			names.add(tool.name());
		}

		assertAll(() -> assertTrue(names.contains(AgentToolNames.SEARCH_TASKS), names.toString()),
					() -> assertTrue(names.contains(AgentToolNames.DESCRIBE_TASK), names.toString()),
					() -> assertFalse(names.contains(AgentToolNames.RUN_TASK), names.toString()));
	}

	/**
	 * Returns the keys of listed tasks.
	 */
	private static List<String> keys(List<Map<String, Object>> listed) {
		List<String> result = new ArrayList<>(listed.size());
		for (Map<String, Object> task : listed) {
			result.add((String) task.get(TASK));
		}
		return result;
	}

	/**
	 * Returns a map in a map.
	 */
	@SuppressWarnings("unchecked")
	private static Map<String, Object> map(Map<String, Object> map, String key) {
		return (Map<String, Object>) Objects.requireNonNull(map.get(key), () -> key + " in " + map);
	}

	/**
	 * Returns a list of maps in a map.
	 */
	@SuppressWarnings("unchecked")
	private static List<Map<String, Object>> list(Map<String, Object> map, String key) {
		return (List<Map<String, Object>>) Objects.requireNonNull(map.get(key), () -> key + " in " + map);
	}
}
