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

import java.math.BigDecimal;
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
	private static final String NEW_CLAIM = "<steps><new document=\"AgentFixture\" /></steps>";
	private static final String TASKS = AgentToolNames.TASKS_KEY;
	private static final String TASK = AgentToolNames.TASK_KEY;
	private static final String X_SKYVE = AgentToolNames.X_SKYVE_KEY;
	private static final String PROPERTIES = "properties";
	private static final String REQUIRED = "required";
	private static final String TYPE = "type";
	private static final String DESCRIPTION = "description";
	private static final String INTEGER = "integer";
	private static final String DATE_TIME = "A date and time, yyyy-MM-ddTHH:mm:ss.";
	private static final String LOOKUP_DOCUMENT = "kitchensink.LookupDescription";
	/** What a content input requires: the file's name, its content type and its bytes. */
	private static final List<String> FILE_IN = List.of("fileName", "contentType", "base64");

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
	 * are not listed, nor one with an input or an output bound to a document the caller cannot open (whose metadata
	 * its schema would show), and {@code describeTask} and {@code runTask} of them are {@code notFound}.
	 */
	@Test
	void onlyTheTasksTheCallerMayRunAreListed() {
		tasks.put("BoundInput", task("BoundInput", "creates", null,
										"<description>Takes a contact's type.</description><inputs><input name=\"who\" module=\"admin\" document=\"Contact\" attribute=\"contactType\" /></inputs>" + NEW_CLAIM));
		tasks.put("BoundOutput", task("BoundOutput", "creates", null,
										"<description>Answers a contact's type.</description><outputs><output name=\"who\" module=\"admin\" document=\"Contact\" attribute=\"contactType\" /></outputs>" + NEW_CLAIM));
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
					() -> assertRefused(AgentFixtures.call(reader, AgentToolNames.DESCRIBE_TASK, Map.of(TASK, "kitchensink.BoundInput")), AgentRefusal.NOT_FOUND),
					() -> assertRefused(AgentFixtures.call(reader, AgentToolNames.DESCRIBE_TASK, Map.of(TASK, "kitchensink.BoundOutput")), AgentRefusal.NOT_FOUND),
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
	 * decimal type), the required ones, and its output; with the confirms (the Approve action's) and holds of the scan,
	 * {@code scanned} as its steps were read, and no {@code invalid}; the Java claim task is valid and not {@code scanned}.
	 */
	@Test
	void describeTaskGivesTheContractAsJsonSchema() throws Exception {
		tasks.put("JavaClaim", file("JavaClaim"));
		Map<String, Object> described = result(reader, AgentToolNames.DESCRIBE_TASK, Map.of(TASK, "kitchensink.MakeClaim"));
		Map<String, Object> java = result(reader, AgentToolNames.DESCRIBE_TASK, Map.of(TASK, "kitchensink.JavaClaim"));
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
					() -> assertEquals(List.of("Approve this claim?"), described.get(AgentToolNames.CONFIRMS_KEY), "the Approve action's confirmation"),
					() -> assertEquals(List.of(), described.get(AgentToolNames.HOLDS_KEY)),
					() -> assertEquals(Boolean.TRUE, described.get(AgentToolNames.SCANNED_KEY), "its steps were read"),
					() -> assertNull(described.get(AgentToolNames.INVALID_KEY)),
					() -> assertEquals(Boolean.FALSE, java.get(AgentToolNames.SCANNED_KEY), "a Java task's steps cannot be read"),
					() -> assertNull(java.get(AgentToolNames.INVALID_KEY), "the Java claim task is valid"));
	}

	/**
	 * {@code describeTask} draws every type an input or output takes: each typed input's wire type (an integer's
	 * bounds, a decimal's places, a date's, time's and date-time's form, a content input's base64), a bound text's
	 * length, colour, memo, geometry, timestamp, image and association, a collection as an array of its nested inputs
	 * (a constant domain's values) at most its max, the defaults as a caller would send them, and a group in
	 * {@code x-skyve}; a content output is the file without its bytes, and an association output names its document.
	 * Only the bound input whose attribute is required is required, as every typed one is optional or has a default.
	 * No step assigns its outputs, so it is drawn as an invalid task is: listed {@code invalid} and not {@code scanned}.
	 */
	@Test
	@SuppressWarnings("java:S5961") // one contract's every shape, each checked
	void describeTaskDrawsEveryShape() {
		tasks.put("Shapes", task("Shapes", "creates", null, """
				<description>Takes every shape.</description>
				<inputs>
					<input name="quantity" type="integer" default="7" />
					<input name="greeting" type="text" default="Hello" />
					<input name="big" type="longInteger" required="false" />
					<input name="price" type="decimal2" default="1.50" />
					<input name="rate" type="decimal5" required="false" />
					<input name="ratio" type="decimal10" required="false" />
					<input name="flag" type="bool" default="true" group="Options" />
					<input name="day" type="date" required="false" />
					<input name="at" type="time" required="false" />
					<input name="when" type="dateTime" required="false" />
					<input name="file" type="content" required="false" />
					<input name="text" document="KitchenSink" attribute="text" />
					<input name="memo" document="KitchenSink" attribute="memo" />
					<input name="colour" document="KitchenSink" attribute="colour" />
					<input name="geometry" document="KitchenSink" attribute="geometry" />
					<input name="stamp" document="KitchenSink" attribute="timestamp" />
					<input name="lookup" document="KitchenSink" attribute="lookupDescription" />
					<input name="image" document="ListAttributes" attribute="image" />
					<input name="rows" document="KitchenSink" attribute="inlineGrid" max="4">
						<input name="domain" attribute="constantDomain" />
					</input>
				</inputs>
				<outputs>
					<output name="quantity" type="integer" />
					<output name="file" type="content" />
					<output name="lookup" document="KitchenSink" attribute="lookupDescription" />
				</outputs>
				<steps><new document="AgentFixture" /></steps>
				"""));

		Map<String, Object> described = result(reader, AgentToolNames.DESCRIBE_TASK, Map.of(TASK, "kitchensink.Shapes"));
		Map<String, Object> inputs = map(described, AgentToolNames.INPUTS_KEY);
		Map<String, Object> outputs = map(described, AgentToolNames.OUTPUTS_KEY);
		Map<String, Object> in = map(inputs, PROPERTIES);
		Map<String, Object> out = map(outputs, PROPERTIES);
		Map<String, Object> rows = map(in, "rows");
		Map<String, Object> domain = map(map(map(rows, "items"), PROPERTIES), "domain");
		AgentSchemas.assertWellFormed(inputs, "inputs");
		AgentSchemas.assertWellFormed(outputs, "outputs");

		assertAll(() -> assertEquals(INTEGER, map(in, "quantity").get(TYPE)),
					() -> assertEquals(Integer.valueOf(Integer.MAX_VALUE), map(in, "quantity").get("maximum")),
					() -> assertEquals(Long.valueOf(7), map(in, "quantity").get("default")),
					() -> assertEquals("Hello", map(in, "greeting").get("default")),
					() -> assertEquals(INTEGER, map(in, "big").get(TYPE)),
					() -> assertFalse(map(in, "big").containsKey("maximum"), "a long integer has no bounds"),
					() -> assertEquals(new BigDecimal("1.50"), map(in, "price").get("default")),
					() -> assertEquals("number", map(in, "rate").get(TYPE)),
					() -> assertTrue(((String) map(in, "ratio").get(DESCRIPTION)).contains("10 decimal places"), map(in, "ratio").toString()),
					() -> assertEquals(Boolean.TRUE, map(in, "flag").get("default")),
					() -> assertEquals("Options", map(map(in, "flag"), X_SKYVE).get(AgentToolNames.GROUP_KEY)),
					() -> assertEquals("A date, yyyy-MM-dd.", map(in, "day").get(DESCRIPTION)),
					() -> assertEquals("A time, HH:mm:ss.", map(in, "at").get(DESCRIPTION)),
					() -> assertEquals(DATE_TIME, map(in, "when").get(DESCRIPTION)),
					() -> assertEquals(DATE_TIME, map(in, "stamp").get(DESCRIPTION)),
					() -> assertEquals(FILE_IN, map(in, "file").get(REQUIRED)),
					() -> assertEquals(FILE_IN, map(in, "image").get(REQUIRED)),
					() -> assertTrue(map(in, "text").containsKey("maxLength"), "a bound text has its length"),
					() -> assertEquals("string", map(in, "memo").get(TYPE)),
					() -> assertEquals("string", map(in, "colour").get(TYPE)),
					() -> assertEquals("A geometry, as Well-Known Text.", map(in, "geometry").get(DESCRIPTION)),
					() -> assertEquals(LOOKUP_DOCUMENT, map(map(in, "lookup"), X_SKYVE).get(AgentToolNames.DOCUMENT_KEY)),
					() -> assertEquals("bizKey", map(map(in, "lookup"), X_SKYVE).get("displayBinding")),
					() -> assertEquals("array", rows.get(TYPE)),
					() -> assertEquals(Integer.valueOf(4), rows.get("maxItems")),
					() -> assertEquals("kitchensink.InlineGrid", map(rows, X_SKYVE).get(AgentToolNames.DOCUMENT_KEY)),
					() -> assertEquals(List.of("one", "two", "three"), domain.get("enum")),
					() -> assertEquals("constant", map(domain, X_SKYVE).get("domain")),
					() -> assertEquals(List.of("fileName", "contentType", "size"), map(out, "file").get(REQUIRED)),
					() -> assertEquals(INTEGER, map(out, "quantity").get(TYPE)),
					() -> assertEquals(LOOKUP_DOCUMENT, map(map(out, "lookup"), X_SKYVE).get(AgentToolNames.DOCUMENT_KEY)),
					() -> assertEquals(List.of("text"), inputs.get(REQUIRED), "the bound input whose attribute is required"),
					() -> assertFalse(list(described, AgentToolNames.INVALID_KEY).isEmpty(), "no step assigns the outputs, so it is invalid"),
					() -> assertEquals(Boolean.FALSE, described.get(AgentToolNames.SCANNED_KEY), "an invalid task's lists say nothing"));
	}

	/**
	 * {@code describeTask} of a task with an output bound to a collection, which no run can return, a collection input
	 * whose nested input names no attribute, and inputs of a document that does not exist, draws each as an empty
	 * schema; inputs whose defaults are not of their type are drawn without a default; and the task is {@code invalid}
	 * with their problems, rather than failing.
	 */
	@Test
	void anInputOrOutputNoRunTakesIsDrawnEmpty() {
		tasks.put("BadBindings", task("BadBindings", "creates", null, """
				<description>Binds what no run takes.</description>
				<inputs>
					<input name="rows" document="AgentGridFixture" attribute="lines" required="false"><input name="nothing" attribute="noSuchAttribute" /></input>
					<input name="nowhere" document="NoSuchDocument" attribute="name" required="false" />
					<input name="flag" type="bool" default="yes" />
					<input name="quantity" type="integer" default="many" />
				</inputs>
				<outputs><output name="lines" document="AgentGridFixture" attribute="lines" /></outputs>
				<steps><new document="AgentFixture" /></steps>
				"""));

		Map<String, Object> described = result(reader, AgentToolNames.DESCRIBE_TASK, Map.of(TASK, "kitchensink.BadBindings"));
		List<Object> paths = list(described, AgentToolNames.INVALID_KEY).stream().map(problem -> problem.get(AgentToolNames.PATH_KEY)).toList();
		Map<String, Object> inputs = map(map(described, AgentToolNames.INPUTS_KEY), PROPERTIES);
		Map<String, Object> rows = map(inputs, "rows");

		assertAll(() -> assertEquals(Map.of(), map(map(map(rows, "items"), PROPERTIES), "nothing")),
					() -> assertEquals(Map.of(), map(inputs, "nowhere")),
					() -> assertEquals("boolean", map(inputs, "flag").get(TYPE), inputs.toString()),
					() -> assertFalse(map(inputs, "flag").containsKey("default"), "yes is not a boolean"),
					() -> assertFalse(map(inputs, "quantity").containsKey("default"), "many is not an integer"),
					() -> assertEquals(Map.of(), map(map(map(described, AgentToolNames.OUTPUTS_KEY), PROPERTIES), "lines")),
					() -> assertTrue(paths.contains("outputs[0]@attribute"), paths.toString()));
	}

	/**
	 * The document a task's caller must be able to open is that of its first {@code new} or {@code open}, looked for
	 * in an {@code if}'s {@code then} and {@code else} and a {@code forEach}'s body; a task that opens a document of a
	 * module that does not exist is listed to no one, and a key of such a module is {@code notFound}.
	 */
	@Test
	void theFirstOpeningIsFoundInsideIfAndForEach() {
		tasks.put("InElse", task("InElse", "creates", null, """
				<description>Opens in its else.</description>
				<steps>
					<if condition="true">
						<then><fail message="never" /></then>
						<else><new module="admin" document="Contact" /></else>
					</if>
				</steps>
				"""));
		tasks.put("InThen", task("InThen", "creates", null, """
				<description>Opens in its then.</description>
				<steps>
					<if condition="true">
						<then><new document="AgentFixture" /></then>
					</if>
				</steps>
				"""));
		tasks.put("InNoModule", task("InNoModule", "creates", null, """
				<description>Opens in a module that does not exist.</description>
				<steps><new module="nomodule" document="Contact" /></steps>
				"""));
		tasks.put("InLoop", task("InLoop", "creates", null, """
				<description>Opens in its loop.</description>
				<inputs><input name="rows" document="AgentGridFixture" attribute="rows"><input name="name" attribute="name" /></input></inputs>
				<steps>
					<forEach input="rows" var="row"><new document="AgentFixture" /></forEach>
				</steps>
				"""));

		List<String> listed = keys(list(result(reader, AgentToolNames.SEARCH_TASKS, Map.of(AgentToolNames.TEXT_KEY, "Opens in")), TASKS));

		assertAll(() -> assertEquals(List.of("kitchensink.InThen", "kitchensink.InLoop"), listed, "the else opens what the caller cannot, and no one can open a document of no module"),
					() -> assertRefused(AgentFixtures.call(reader, AgentToolNames.DESCRIBE_TASK, Map.of(TASK, "nomodule.InThen")), AgentRefusal.NOT_FOUND));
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
