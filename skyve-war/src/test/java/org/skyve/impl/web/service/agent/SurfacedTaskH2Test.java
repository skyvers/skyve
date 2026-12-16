package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.skyve.impl.web.service.agent.AgentConversationClient.AGENT_USER;
import static org.skyve.impl.web.service.agent.AgentConversationClient.assertRefused;
import static org.skyve.impl.web.service.agent.AgentFixtures.DEV;
import static org.skyve.impl.web.service.agent.AgentFixtures.agentUser;
import static org.skyve.impl.web.service.agent.AgentFixtures.category;
import static org.skyve.impl.web.service.agent.AgentFixtures.removeInterceptor;

import java.math.BigDecimal;
import java.util.ArrayList;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentConfirmation;
import org.skyve.agent.AgentPrincipal;
import org.skyve.agent.AgentQuestion;
import org.skyve.agent.AgentScope;
import org.skyve.agent.AgentTool;
import org.skyve.agent.AgentToolAnnotations;
import org.skyve.domain.Bean;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.repository.customer.InterceptorMetaDataImpl;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.metadata.repository.task.TaskProblem;
import org.skyve.impl.metadata.repository.task.TaskStore;
import org.skyve.impl.metadata.repository.task.TaskSurface;
import org.skyve.impl.metadata.repository.task.TaskValidator;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.user.User;
import org.skyve.persistence.Persistence;
import org.skyve.persistence.SQL;

import modules.admin.RDBMSAuditInterceptor;
import modules.admin.StoredDefinition.StoredDefinitions;
import modules.admin.User.UserExtension;
import modules.admin.domain.StoredDefinition.Sharing;
import modules.admin.domain.Task;
import modules.kitchensink.domain.AgentFixture;
import modules.kitchensink.domain.AgentFixtureCategory;
import modules.kitchensink.domain.AgentGridFixture;
import modules.test.AbstractSkyveTest;

/**
 * Lists and calls a file task surfaced as a tool of its own ({@code surface="tool"}, P7 (c)) through the agent
 * service, as agents of users committed to H2 would: the kitchen sink's {@code SurfacedClaim} is the tool
 * {@value #TOOL}, listed with typed schemas and its effect's annotations to a write principal whose user the catalogue
 * lists the task to, and to no one else; a call runs it as {@code runTask} would, in one call, and its waits are
 * answered through the tool's name; a customer's override runs in its place; a stored task is never surfaced; and a
 * Java task cannot call one. The tasks are answered by a spy of the repository ({@link TaskFixtures#stubTasks}).
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class SurfacedTaskH2Test extends AbstractSkyveTest {
	private static final String KITCHEN_SINK = TaskFixtures.KITCHEN_SINK;
	private static final String SURFACED = "SurfacedClaim";
	private static final String KEY = KITCHEN_SINK + '.' + SURFACED;
	private static final String TOOL = KITCHEN_SINK + '_' + SURFACED;
	private static final String FARES = "Fares";
	private static final String AGENT_ADMINISTRATOR = "admin.AgentAdministrator";
	/** Where an audit row of {@link #taskRuns(String)} holds its task run. */
	private static final String TASK_RUN = "taskRun";

	private final Map<String, TaskMetaData> tasks = new LinkedHashMap<>();
	private ProvidedRepository repository;
	private boolean originalAccessControl;
	private boolean addedAgentRole;
	private UserExtension alice;
	private AgentConversationClient client;

	/**
	 * Lets the customer's users use agents, switches access control off, puts a spy of the repository in place that
	 * answers the surfaced claim task and a task that is not surfaced, and makes a client for a write agent of a user
	 * with the kitchen sink's role.
	 */
	@BeforeEach
	void agentSession() throws Exception {
		originalAccessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = false;
		addedAgentRole = AgentConversationClient.allowAgents(c);
		tasks.put(SURFACED, TaskFixtures.file(SURFACED));
		tasks.put("MakeClaim", TaskFixtures.file("MakeClaim"));
		repository = TaskFixtures.stubTasks(tasks);
		alice = agentUser(AGENT_USER, DEV);
		client = new AgentConversationClient(u, alice);
	}

	/**
	 * Restores the repository, access control, the customer's agent roles and the test user on the persistence, and
	 * forgets any run a test left waiting.
	 */
	@AfterEach
	void restore() {
		ProvidedRepositoryFactory.set(repository);
		UtilImpl.ACCESS_CONTROL = originalAccessControl;
		AgentConversationClient.disallowAgents(c, addedAgentRole);
		AbstractPersistence.get().setUser(u);
		TaskRuns.forget(Long.MAX_VALUE);
	}

	/**
	 * A write principal of a user with the task's role is listed the surfaced task after the fixed tools, once, named
	 * {@code <module>_<Name>}: its title and description are the task's (the description saying it runs as
	 * {@code runTask}), its annotations are those of its {@code creates} effect, its input schema is the task's inputs,
	 * typed and required, and its output schema {@code runTask}'s with the task's output allowing {@code null}; neither
	 * has {@code x-skyve}. A task that is not surfaced is not listed.
	 */
	@Test
	void aSurfacedTaskIsListedToAWritePrincipalWithTypedSchemas() {
		AgentPrincipal principal = client.principal();
		List<String> names = names(principal);
		AgentTool tool = tool(principal, TOOL);
		Map<String, Object> input = tool.inputSchema();
		Map<String, Object> output = tool.outputSchema();
		Map<String, Object> inputs = map(input, JsonSchemas.PROPERTIES);
		Map<String, Object> outputs = map(map(map(output, JsonSchemas.PROPERTIES), AgentToolNames.OUTPUTS_KEY), JsonSchemas.PROPERTIES);
		Object taxType = map(outputs, "tax").get(JsonSchemas.TYPE);
		String description = tool.description();

		assertAll(() -> assertEquals(TOOL, names.get(names.size() - 1), names::toString),
					() -> assertEquals(AgentToolNames.DRAFT_TASK, names.get(names.size() - 2), names::toString),
					() -> assertEquals(1, Collections.frequency(names, TOOL)),
					() -> assertFalse(names.stream().anyMatch(n -> n.contains("MakeClaim")), names::toString),
					() -> assertEquals("Surfaced Claim", tool.title()),
					() -> assertTrue(description.startsWith("Makes an expense claim of an amount in a category, and answers its tax. Runs the task " + KEY),
										description),
					() -> assertEquals(AgentScope.write, tool.scope()),
					() -> assertEquals(new AgentToolAnnotations(Boolean.FALSE, Boolean.FALSE, Boolean.FALSE, Boolean.FALSE), tool.annotations()),
					() -> assertEquals(List.of("kind", "category", "amount"), new ArrayList<>(inputs.keySet())),
					() -> assertEquals(List.of("kind", "category", "amount"), input.get(JsonSchemas.REQUIRED)),
					() -> assertTrue(String.valueOf(map(inputs, "kind").get("enum")).contains("Travel"), inputs::toString),
					() -> assertEquals(List.of("tax"), new ArrayList<>(outputs.keySet())),
					() -> assertTrue((taxType instanceof List<?> types) && types.contains(JsonSchemas.TYPE_NULL), String.valueOf(taxType)),
					() -> assertFalse(input.toString().contains(AgentToolNames.X_SKYVE_KEY), input::toString),
					() -> assertFalse(output.toString().contains(AgentToolNames.X_SKYVE_KEY), output::toString),
					() -> AgentSchemas.assertWellFormed(input, TOOL),
					() -> AgentSchemas.assertWellFormed(output, TOOL));
	}

	/**
	 * A surfaced task's outputs each allow {@code null}: an enumerated output's {@code enum} gains {@code null} beside
	 * its type's, and an output with no type allows anything already, so it is left as it is. A task that only reads is
	 * annotated read-only and closed.
	 */
	@Test
	void aSurfacedTasksOutputsAllowNull() {
		TaskMetaData kinds = TaskFixtures.task("SurfacedKinds", "reads", null,
												"<description>Reads a new claim's kind.</description>" +
													"<outputs><output name=\"kind\" document=\"AgentFixture\" attribute=\"kind\" />" +
													"<output name=\"anything\" /></outputs>" +
													"<roles><role name=\"dev\" /></roles>" +
													"<steps><new document=\"AgentFixture\" /><get binding=\"kind\" variable=\"kind\" /><cancel /></steps>");
		kinds.setSurface(TaskSurface.tool);
		tasks.put("SurfacedKinds", kinds);

		AgentTool tool = tool(client.principal(), KITCHEN_SINK + "_SurfacedKinds");
		Map<String, Object> outputs = map(map(map(tool.outputSchema(), JsonSchemas.PROPERTIES), AgentToolNames.OUTPUTS_KEY), JsonSchemas.PROPERTIES);
		Map<String, Object> kind = map(outputs, "kind");
		Map<String, Object> anything = map(outputs, "anything");

		assertAll(() -> assertEquals(List.of(JsonSchemas.TYPE_STRING, JsonSchemas.TYPE_NULL), kind.get(JsonSchemas.TYPE), kind::toString),
					() -> assertTrue((kind.get("enum") instanceof List<?> values) && values.contains(null) && values.contains("Travel"), kind::toString),
					() -> assertFalse(anything.containsKey(JsonSchemas.TYPE), anything::toString),
					() -> assertEquals(new AgentToolAnnotations(Boolean.TRUE, null, null, Boolean.FALSE), tool.annotations()));
	}

	/**
	 * A task declared {@code reads} whose {@code set} makes the view's handler run a server action (the agent fixture's
	 * {@code flagged} runs {@code MarkReviewed}, of {@code allow} policy, which the derived effect does not count) is
	 * valid, yet is annotated as {@code updates} is, destructive and not read-only, as the action could change and save
	 * what it likes; a client may not run it without asking. So is a {@code reads} task that calls it.
	 */
	@Test
	void aReadsTaskWhoseSetRunsAServerActionIsNotReadOnly() {
		TaskMetaData flag = TaskFixtures.task("SurfacedFlag", "reads", null,
												"<description>Flags a new claim.</description>" +
													"<roles><role name=\"dev\" /></roles>" +
													"<steps><new document=\"AgentFixture\" /><set binding=\"flagged\" expression=\"{el:true}\" />" +
													"<cancel /></steps>");
		flag.setSurface(TaskSurface.tool);
		tasks.put("SurfacedFlag", flag);
		TaskMetaData caller = TaskFixtures.task("SurfacedCaller", "reads", null,
												"<description>Calls the task that flags a new claim.</description>" +
													"<roles><role name=\"dev\" /></roles>" +
													"<steps><call task=\"SurfacedFlag\" /></steps>");
		caller.setSurface(TaskSurface.tool);
		tasks.put("SurfacedCaller", caller);

		List<TaskProblem> problems = TaskValidator.validate(c, c.getModule(KITCHEN_SINK), flag, TaskStore.file);
		AgentPrincipal principal = client.principal();
		AgentTool tool = tool(principal, KITCHEN_SINK + "_SurfacedFlag");
		AgentTool calling = tool(principal, KITCHEN_SINK + "_SurfacedCaller");
		AgentToolAnnotations destructive = new AgentToolAnnotations(Boolean.FALSE, Boolean.TRUE, Boolean.FALSE, Boolean.FALSE);

		assertAll(() -> assertEquals(List.of(), problems, "reads is valid: the derived effect does not count the handler's action"),
					() -> assertEquals(destructive, tool.annotations()),
					() -> assertEquals(destructive, calling.annotations(), "a callee's handler action counts too"));
	}

	/**
	 * A task declared {@code reads} that sets an inline grid's cell whose column widget runs a server action on change
	 * is annotated as {@code updates} is: the engine sets the cell through its column widget's field, which runs that
	 * widget's handlers. The agent grid fixture's view is replaced, for this test only, by one whose {@code lines}
	 * name column runs {@code MetaAllow} on change, so that the fixture's view, which other streams' tests replay
	 * cells of, is unchanged.
	 */
	@Test
	void aReadsTaskWhoseCellSetRunsAServerActionIsNotReadOnly() {
		AgentFixtures.substituteView(c, KITCHEN_SINK, AgentGridFixture.DOCUMENT_NAME,
										"<dataGrid binding=\"lines\" title=\"Lines\" inline=\"true\">" +
											"<boundColumn binding=\"name\"><input><textField><onChangedHandlers>" +
											"<server action=\"MetaAllow\" />" +
											"</onChangedHandlers></textField></input></boundColumn>" +
										"</dataGrid>" +
										"<actions><action className=\"MetaAllow\" displayName=\"Meta Allow\" inActionPanel=\"false\" /></actions>");
		TaskMetaData cell = TaskFixtures.task("SurfacedCell", "reads", null,
												"<description>Names a new grid's line.</description>" +
													"<roles><role name=\"dev\" /></roles>" +
													"<steps><new document=\"AgentGridFixture\" /><add binding=\"lines\" variable=\"line\" />" +
													"<set grid=\"lines\" row=\"{el:line}\" binding=\"name\" expression=\"cell\" />" +
													"<cancel /></steps>");
		cell.setSurface(TaskSurface.tool);
		tasks.put("SurfacedCell", cell);

		List<TaskProblem> problems = TaskValidator.validate(c, c.getModule(KITCHEN_SINK), cell, TaskStore.file);
		AgentTool tool = tool(client.principal(), KITCHEN_SINK + "_SurfacedCell");

		assertAll(() -> assertEquals(List.of(), problems, "reads is valid: the derived effect does not count the cell handler's action"),
					() -> assertEquals(new AgentToolAnnotations(Boolean.FALSE, Boolean.TRUE, Boolean.FALSE, Boolean.FALSE), tool.annotations()));
	}

	/**
	 * A task declared {@code reads} whose {@code onFailure} sets a field is annotated as {@code updates} is: there the
	 * record is not known to the scan (the steps that failed left it open), so the handlers the {@code set} runs may run
	 * any server action, as the agent fixture's {@code flagged} runs {@code MarkReviewed}.
	 */
	@Test
	void aReadsTaskWhoseOnFailureSetsAFieldIsNotReadOnly() {
		TaskMetaData failing = TaskFixtures.task("SurfacedFailing", "reads", null,
													"<description>Flags a new claim when it fails.</description>" +
														"<roles><role name=\"dev\" /></roles>" +
														"<steps><new document=\"AgentFixture\" /><fail message=\"stop\" /></steps>" +
														"<onFailure><set binding=\"flagged\" expression=\"{el:true}\" /><cancel /></onFailure>");
		failing.setSurface(TaskSurface.tool);
		tasks.put("SurfacedFailing", failing);

		List<TaskProblem> problems = TaskValidator.validate(c, c.getModule(KITCHEN_SINK), failing, TaskStore.file);
		AgentTool tool = tool(client.principal(), KITCHEN_SINK + "_SurfacedFailing");

		assertAll(() -> assertEquals(List.of(), problems),
					() -> assertEquals(new AgentToolAnnotations(Boolean.FALSE, Boolean.TRUE, Boolean.FALSE, Boolean.FALSE), tool.annotations()));
	}

	/**
	 * A principal with only the read scope is not listed the surfaced task, and its call is not found; nothing runs.
	 */
	@Test
	void aReadPrincipalNeitherSeesNorCallsASurfacedTask() {
		AgentPrincipal reader = AgentFixtures.principal(alice);
		category(FARES, AgentFixtureCategory.Kind.travel, true, true);

		List<String> names = names(reader);
		AgentAnswer answer = AgentFixtures.call(reader, TOOL, claimArguments(FARES));

		assertAll(() -> assertFalse(names.contains(TOOL), names::toString),
					() -> assertTrue(names(client.principal()).contains(TOOL), "the user's write principal is listed it"),
					() -> assertRefused(answer, AgentRefusal.NOT_FOUND),
					() -> assertEquals("There is no tool " + TOOL, answer.message()),
					() -> assertEquals(0, count(AgentFixture.MODULE_NAME, AgentFixture.DOCUMENT_NAME)));
	}

	/**
	 * A write principal of a user without the task's role is not listed the surfaced task, and its call is not found,
	 * with the message of a name no task makes; nothing runs.
	 */
	@Test
	void aUserWithoutTheTasksRoleGetsNotFound() {
		AgentConversationClient bob = new AgentConversationClient(u, agentUser(AGENT_USER));
		category(FARES, AgentFixtureCategory.Kind.travel, true, true);

		List<String> names = names(bob.principal());
		AgentAnswer hidden = bob.call(TOOL, claimArguments(FARES));
		AgentAnswer unknown = bob.call(KITCHEN_SINK + "_NoSuchTask", claimArguments(FARES));

		assertAll(() -> assertFalse(names.contains(TOOL), names::toString),
					() -> assertTrue(names.contains(AgentToolNames.RUN_TASK), "a write principal"),
					() -> assertRefused(hidden, AgentRefusal.NOT_FOUND),
					() -> assertRefused(unknown, AgentRefusal.NOT_FOUND),
					() -> assertEquals(unknown.message().replace("NoSuchTask", SURFACED), hidden.message()),
					() -> assertEquals(0, count(AgentFixture.MODULE_NAME, AgentFixture.DOCUMENT_NAME)));
	}

	/**
	 * A call of the surfaced task runs it in one call, as {@code runTask} with its key would: the claim of 22.00 in
	 * Fares is saved with its tax at 10 percent, 2.00, the output; the result matches the tool's output schema and the
	 * arguments its input schema; and the claim's audit holds the run's task run, as a run by {@code runTask} does.
	 */
	@Test
	void aCallRunsTheTaskInOneCall() throws Exception {
		category(FARES, AgentFixtureCategory.Kind.travel, true, true);
		AgentTool tool = tool(client.principal(), TOOL);
		Map<String, Object> arguments = claimArguments(FARES);
		CustomerImpl customer = (CustomerImpl) c;
		InterceptorMetaDataImpl interceptor = new InterceptorMetaDataImpl();
		interceptor.setClassName(RDBMSAuditInterceptor.class.getName());
		customer.putInterceptor(interceptor);
		Map<String, Object> done;
		try {
			done = done(client.call(TOOL, arguments));
		}
		finally {
			removeInterceptor(customer, interceptor);
		}
		String claimId = savedId(done);
		AgentFixture claim = retrieve(claimId);
		List<String> runs = taskRuns(claimId);
		String taskRun = done.get(AgentToolNames.RUN_KEY) + " " + KEY;

		assertAll(() -> AgentSchemas.assertValid(arguments, tool.inputSchema(), TOOL),
					() -> AgentSchemas.assertValid(done, tool.outputSchema(), TOOL),
					() -> assertEquals(AgentToolNames.DONE_STATUS, done.get(AgentToolNames.STATUS_KEY)),
					() -> assertEquals(0, new BigDecimal("2.00").compareTo(new BigDecimal(String.valueOf(outputs(done).get("tax")))), done.toString()),
					() -> assertEquals(FARES, Objects.requireNonNull(claim.getCategory()).getName()),
					() -> assertFalse(runs.isEmpty(), "the claim is audited"),
					() -> assertEquals(Collections.nCopies(runs.size(), taskRun), runs));
	}

	/**
	 * A call's arguments are the task's inputs and nothing else: an argument the task does not take, such as a
	 * confirmation the agent claims, or a missing required input, is refused {@value AgentRefusal#BAD_REQUEST} before
	 * any step runs, so nothing is saved.
	 */
	@Test
	void anArgumentTheTaskDoesNotTakeIsRefused() {
		category(FARES, AgentFixtureCategory.Kind.travel, true, true);
		Map<String, Object> confirmed = claimArguments(FARES);
		confirmed.put(AgentToolNames.CONFIRMED_KEY, Boolean.TRUE);
		Map<String, Object> missing = claimArguments(FARES);
		missing.remove("amount");

		AgentAnswer extra = client.call(TOOL, confirmed);
		AgentAnswer lacking = client.call(TOOL, missing);
		String extraMessage = extra.message();

		assertAll(() -> assertRefused(extra, AgentRefusal.BAD_REQUEST),
					() -> assertTrue(extraMessage.contains(AgentToolNames.CONFIRMED_KEY), extraMessage),
					() -> assertRefused(lacking, AgentRefusal.BAD_REQUEST),
					() -> assertEquals(0, count(AgentFixture.MODULE_NAME, AgentFixture.DOCUMENT_NAME)));
	}

	/**
	 * A surfaced task's question is answered by the agent with {@value AgentToolNames#ANSWER}, and by the person
	 * through the transport's retry of the surfaced tool's call: each reaches the run, which saves the claim in the
	 * chosen category.
	 */
	@Test
	void aQuestionIsAnsweredByTheAgentOrThePerson() {
		String fares = category(FARES, AgentFixtureCategory.Kind.travel, true, true).getBizId();
		String taxi = category("Taxi Fares", AgentFixtureCategory.Kind.travel, true, true).getBizId();
		Map<String, Object> arguments = claimArguments(FARES);

		AgentAnswer asked = client.call(TOOL, arguments);
		AgentQuestion question = question(asked);
		Map<String, Object> byAgent = done(client.call(AgentToolNames.ANSWER, Map.of(AgentToolNames.ID_KEY, question.id(), AgentToolNames.CODE_KEY, taxi)));
		AgentAnswer again = client.call(TOOL, arguments);
		AgentQuestion second = question(again);
		Map<String, Object> byPerson = done(client.personAnswers(second.id(), fares, TOOL, arguments));

		assertAll(() -> assertEquals("Taxi Fares", Objects.requireNonNull(retrieve(savedId(byAgent)).getCategory()).getName()),
					() -> assertEquals(FARES, Objects.requireNonNull(retrieve(savedId(byPerson)).getCategory()).getName()),
					() -> assertEquals(AgentToolNames.DONE_STATUS, byPerson.get(AgentToolNames.STATUS_KEY)));
	}

	/**
	 * A run confirmed {@code human} asks the person once through the surfaced tool's call, and the person's
	 * confirmation, sent with the surfaced tool's name, reaches the run, which saves the grid fixture.
	 */
	@Test
	void aRunsConfirmationReachesTheRunThroughTheSurfacedName() throws Exception {
		TaskMetaData human = TaskFixtures.file("HumanGridActions");
		human.setSurface(TaskSurface.tool);
		tasks.put("HumanGridActions", human);
		String humanTool = KITCHEN_SINK + "_HumanGridActions";
		Map<String, Object> arguments = Map.of("gridName", "Human grid", "names", List.of(Map.of("name", "A"), Map.of("name", "B")));

		AgentAnswer asked = client.call(humanTool, arguments);
		AgentConfirmation confirmation = Objects.requireNonNull(asked.confirmation(), () -> asked.code() + ": " + asked.message() + " " + asked.detail());
		Map<String, Object> done = done(client.confirm(confirmation.id(), humanTool, arguments));
		AgentGridFixture grid = AbstractPersistence.get().retrieve(AgentGridFixture.MODULE_NAME, AgentGridFixture.DOCUMENT_NAME, savedId(done));

		assertAll(() -> assertEquals(AgentToolNames.DONE_STATUS, done.get(AgentToolNames.STATUS_KEY)),
					() -> assertEquals(Integer.valueOf(3), Objects.requireNonNull(grid).getHumanCount()));
	}

	/**
	 * A person's answer or confirmation sent with the surfaced tool's name for a wait that no run holds has expired:
	 * the tool is not run again, so no claim is saved.
	 */
	@Test
	void aReplyToAWaitNoRunHoldsHasExpired() {
		category(FARES, AgentFixtureCategory.Kind.travel, true, true);
		Map<String, Object> arguments = claimArguments(FARES);

		AgentAnswer answered = client.personAnswers("no-such-wait", "anything", TOOL, arguments);
		AgentAnswer confirmed = client.confirm("no-such-wait", TOOL, arguments);

		assertAll(() -> assertRefused(answered, AgentRefusal.CONFIRMATION_EXPIRED),
					() -> assertRefused(confirmed, AgentRefusal.CONFIRMATION_EXPIRED),
					() -> assertEquals(0, count(AgentFixture.MODULE_NAME, AgentFixture.DOCUMENT_NAME)));
	}

	/**
	 * An agent administrator's override of the surfaced task, made with the Override action, runs in its place under
	 * the tool's name, and the tool is the override's: its description, and, the override confirmed {@code preview},
	 * a call answers {@code previewed} with nothing saved, then {@code endTask} commits it.
	 */
	@Test
	void anOverrideRunsInPlaceOfTheFile() throws Exception {
		category(FARES, AgentFixtureCategory.Kind.travel, true, true);
		override(overrideXml().replace("effect=\"creates\"", "effect=\"creates\" confirm=\"preview\"")
								.replaceFirst("<description>[^<]*</description>", "<description>Overridden.</description>"));

		AgentTool tool = tool(client.principal(), TOOL);
		String description = tool.description();
		Map<String, Object> preview = done(client.call(TOOL, claimArguments(FARES)));
		int before = count(AgentFixture.MODULE_NAME, AgentFixture.DOCUMENT_NAME);
		Map<String, Object> committed = done(client.call(AgentToolNames.END_TASK,
															Map.of(AgentToolNames.RUN_KEY, preview.get(AgentToolNames.RUN_KEY), AgentToolNames.COMMIT_KEY, Boolean.TRUE)));

		assertAll(() -> assertTrue(description.startsWith("Overridden. Runs the task " + KEY), description),
					() -> assertEquals(AgentToolNames.PREVIEWED_STATUS, preview.get(AgentToolNames.STATUS_KEY)),
					() -> AgentSchemas.assertValid(preview, tool.outputSchema(), TOOL),
					() -> assertEquals(0, before, "the preview saved nothing"),
					() -> assertEquals(AgentToolNames.DONE_STATUS, committed.get(AgentToolNames.STATUS_KEY)),
					() -> assertEquals(1, count(AgentFixture.MODULE_NAME, AgentFixture.DOCUMENT_NAME)));
	}

	/**
	 * An agent administrator's override with an empty definition starts as the surfaced task's file without its
	 * {@code surface}, which no stored task may declare, so it is a valid override; the tool is still listed, and runs
	 * it.
	 */
	@Test
	void anOverrideFromTheFileDropsItsSurfaceAndRuns() throws Exception {
		category(FARES, AgentFixtureCategory.Kind.travel, true, true);
		String bizId = override(null);
		String xml = CORE.getPersistence().newSQL("select xml from ADM_Task where bizId = :bizId").putParameter("bizId", bizId, false).scalarResult(String.class);

		List<String> names = names(client.principal());
		Map<String, Object> done = done(client.call(TOOL, claimArguments(FARES)));

		assertAll(() -> assertFalse(String.valueOf(xml).contains("surface="), xml),
					() -> assertTrue(String.valueOf(xml).contains("name=\"" + SURFACED + "\""), xml),
					() -> assertTrue(names.contains(TOOL), names::toString),
					() -> assertEquals(AgentToolNames.DONE_STATUS, done.get(AgentToolNames.STATUS_KEY)),
					() -> assertEquals(1, count(AgentFixture.MODULE_NAME, AgentFixture.DOCUMENT_NAME)));
	}

	/**
	 * An override that no longer validates, or whose XML cannot be read, is still listed under the tool's name, and a
	 * call of it is refused {@code taskInvalid}; the file task never runs instead.
	 */
	@Test
	void anInvalidOverrideIsListedAndRefused() throws Exception {
		category(FARES, AgentFixtureCategory.Kind.travel, true, true);
		String bizId = override(overrideXml());
		xml(bizId, overrideXml().replace("binding=\"amount\"", "binding=\"noSuchBinding\""));

		AgentPrincipal principal = client.principal();
		List<String> brokenNames = names(principal);
		AgentAnswer broken = client.call(TOOL, claimArguments(FARES));
		xml(bizId, "<task");
		List<String> unreadableNames = names(principal);
		AgentAnswer unreadable = client.call(TOOL, claimArguments(FARES));

		assertAll(() -> assertTrue(brokenNames.contains(TOOL), brokenNames::toString),
					() -> assertRefused(broken, DefaultTaskRunner.TASK_INVALID),
					() -> assertTrue(unreadableNames.contains(TOOL), unreadableNames::toString),
					() -> assertRefused(unreadable, DefaultTaskRunner.TASK_INVALID),
					() -> assertEquals(0, count(AgentFixture.MODULE_NAME, AgentFixture.DOCUMENT_NAME), "the file task never ran"));
	}

	/**
	 * An override's visibility, not the file's, decides who sees the tool, as it decides who {@code searchTasks} lists
	 * the task to: an override whose first document the user cannot open hides the tool the user was listed before it,
	 * and its call is not found, so nothing runs.
	 */
	@Test
	void anOverrideTheUserCannotSeeHidesTheTool() throws Exception {
		category(FARES, AgentFixtureCategory.Kind.travel, true, true);
		AgentPrincipal principal = client.principal();
		List<String> before = names(principal);
		override("<task xmlns=\"" + XMLMetaData.TASK_NAMESPACE + "\" name=\"" + SURFACED + "\" effect=\"creates\">" +
					"<description>Opens what the user cannot.</description>" +
					"<steps><new module=\"admin\" document=\"Contact\" /><cancel /></steps></task>");

		List<String> after = names(principal);
		AgentAnswer hidden = client.call(TOOL, Map.of());

		assertAll(() -> assertTrue(before.contains(TOOL), before::toString),
					() -> assertFalse(after.contains(TOOL), after::toString),
					() -> assertRefused(hidden, AgentRefusal.NOT_FOUND),
					() -> assertEquals("There is no tool " + TOOL, hidden.message()));
	}

	/**
	 * A saved task is never surfaced, even one whose stored XML says {@code surface="tool"} (written past the validator,
	 * which refuses it): it is not listed as a tool, and its tool name is not found.
	 */
	@Test
	void aSavedTaskIsNeverSurfaced() {
		String bizId = saved("SavedClaim");
		sql("update ADM_Task set bizVersion = bizVersion + 1, xml = replace(xml, 'effect=\"creates\"', 'effect=\"creates\" surface=\"tool\"') " +
				"where bizId = '" + bizId + "'");
		String xml = CORE.getPersistence().newSQL("select xml from ADM_Task where bizId = :bizId").putParameter("bizId", bizId, false).scalarResult(String.class);

		List<String> names = names(client.principal());
		AgentAnswer call = client.call(KITCHEN_SINK + "_SavedClaim", Map.of());

		assertAll(() -> assertTrue(String.valueOf(xml).contains("surface=\"tool\""), xml),
					() -> assertEquals(List.of(TOOL), names.stream().filter(n -> n.contains("_")).toList()),
					() -> assertRefused(call, AgentRefusal.NOT_FOUND));
	}

	/**
	 * A Java task cannot call a surfaced task's tool, as it cannot call {@code runTask}: the call is refused
	 * {@value AgentRefusal#UNSUPPORTED} inside its run, and nothing runs.
	 */
	@Test
	void aJavaTaskCannotCallASurfacedTask() {
		tasks.put("Reentrant", TaskFixtures.task("Reentrant", "reads", null,
													"<description>Calls a tool it names.</description><inputs><input name=\"tool\" type=\"text\" required=\"true\" /></inputs>" +
														"<java className=\"" + AgentTaskRunnerH2Test.ReentrantTask.class.getName() + "\" />"));

		Map<String, Object> failed = assertRefused(client.call(AgentToolNames.RUN_TASK,
																Map.of(AgentToolNames.TASK_KEY, KITCHEN_SINK + ".Reentrant",
																		AgentToolNames.INPUTS_KEY, Map.of("tool", TOOL))),
													DefaultTaskRunner.TASK_FAILED);
		Map<String, Object> cause = map(failed, DefaultTaskRunner.CAUSE_KEY);

		assertAll(() -> assertEquals(AgentRefusal.UNSUPPORTED, cause.get(AgentToolNames.CODE_KEY), cause::toString),
					() -> assertEquals("A Java task cannot call " + TOOL, cause.get(AgentToolNames.MESSAGE_KEY)),
					() -> assertEquals(0, count(AgentFixture.MODULE_NAME, AgentFixture.DOCUMENT_NAME)));
	}

	// tools

	/** Lists a principal's tools, with its user as the thread's persistence user. */
	private List<AgentTool> tools(AgentPrincipal principal) {
		AbstractPersistence persistence = AbstractPersistence.get();
		persistence.setUser(principal.user());
		try {
			return EXT.getAgentService().tools(principal);
		}
		finally {
			persistence.setUser(u);
		}
	}

	/** Lists the names of a principal's tools. */
	private List<String> names(AgentPrincipal principal) {
		return tools(principal).stream().map(AgentTool::name).toList();
	}

	/** Returns a principal's tool of a name, which must be listed. */
	private AgentTool tool(AgentPrincipal principal, String name) {
		return tools(principal).stream().filter(t -> name.equals(t.name())).findFirst().orElseThrow(() -> new AssertionError(name + " is not listed"));
	}

	/** Returns the arguments of a claim of 22.00 for travel in a category. */
	private static Map<String, Object> claimArguments(String categoryName) {
		Map<String, Object> result = new LinkedHashMap<>();
		result.put("kind", "Travel");
		result.put("category", categoryName);
		result.put("amount", new BigDecimal("22.00"));
		return result;
	}

	// stored tasks

	/** Returns the surfaced task file's XML without its {@code surface}, which the validator refuses in a stored task. */
	private String overrideXml() {
		String result = XMLMetaData.marshalTask(tasks.get(SURFACED), false);
		assertTrue(result.contains("surface=\"tool\""), result);
		return result.replace(" surface=\"tool\"", "");
	}

	/**
	 * Makes an agent administrator's override of the surfaced task with the Override action, from XML ({@code null} to
	 * start from the file), commits it and returns its bizId.
	 */
	private String override(String xml) throws Exception {
		UserExtension administrator = agentUser(AGENT_USER, AGENT_ADMINISTRATOR, DEV);
		AbstractPersistence persistence = AbstractPersistence.get();
		persistence.setUser(resolved(administrator));
		try {
			Task task = Task.newInstance();
			task.setModule(KITCHEN_SINK);
			task.setName(SURFACED);
			task.setXml(xml);
			Task result = new modules.admin.Task.actions.Override().execute(task, null).getBean();
			persistence.commit(false);
			persistence.begin();
			return result.getBizId();
		}
		finally {
			persistence.setUser(u);
		}
	}

	/** Saves and commits a task of alice's that makes a claim, and returns its bizId. */
	private String saved(String name) {
		AbstractPersistence persistence = AbstractPersistence.get();
		persistence.setUser(resolved(alice));
		try {
			Task task = Task.newInstance();
			task.setModule(KITCHEN_SINK);
			task.setName(name);
			task.setXml("<task xmlns=\"" + XMLMetaData.TASK_NAMESPACE + "\" name=\"" + name + "\" effect=\"creates\"><description>Saved.</description>" +
							"<steps><new document=\"AgentFixture\" /><ok /></steps></task>");
			task.setSharing(Sharing.none);
			Task result = StoredDefinitions.saveByAction(task);
			persistence.commit(false);
			persistence.begin();
			return result.getBizId();
		}
		finally {
			persistence.setUser(u);
		}
	}

	/** Resolves a committed user as a sign in does. */
	private static User resolved(UserExtension user) {
		User result = ProvidedRepositoryFactory.getNullSafe().retrieveUser(AgentFixtures.CUSTOMER + '/' + user.getUserName());
		assertNotNull(result);
		return result;
	}

	/** Writes a stored task's XML past its Bizlet, as a restore could, with a new version, and commits. */
	private static void xml(String bizId, String xml) {
		Persistence persistence = CORE.getPersistence();
		persistence.newSQL("update ADM_Task set bizVersion = bizVersion + 1, xml = :xml where bizId = :bizId")
					.putParameter("xml", xml, false)
					.putParameter("bizId", bizId, false)
					.execute();
		persistence.commit(false);
		persistence.evictAllCached();
		persistence.begin();
	}

	/** Runs SQL and commits. */
	private static void sql(String sql) {
		Persistence persistence = CORE.getPersistence();
		persistence.newSQL(sql).execute();
		persistence.commit(false);
		persistence.evictAllCached();
		persistence.begin();
	}

	// answers

	/** Returns the question an answer asks, which it must. */
	private static AgentQuestion question(AgentAnswer asked) {
		return Objects.requireNonNull(asked.question(), () -> asked.code() + ": " + asked.message() + " " + asked.detail());
	}

	/** Returns a result, which the answer must be. */
	private static Map<String, Object> done(AgentAnswer answer) {
		String code = answer.code();
		assertEquals(null, code, () -> code + ": " + answer.message() + ' ' + answer.detail());
		return Objects.requireNonNull(answer.result());
	}

	/** Returns a run's outputs. */
	private static Map<String, Object> outputs(Map<String, Object> done) {
		return map(done, AgentToolNames.OUTPUTS_KEY);
	}

	/** Returns the bizId of the one record a run saved. */
	@SuppressWarnings("unchecked")
	private static String savedId(Map<String, Object> done) {
		List<Map<String, Object>> saved = (List<Map<String, Object>>) Objects.requireNonNull(done.get(AgentToolNames.SAVED_KEY), done::toString);
		assertEquals(1, saved.size(), saved.toString());
		return (String) saved.get(0).get(Bean.DOCUMENT_ID);
	}

	/** Returns a map in a map, which must be there. */
	@SuppressWarnings("unchecked")
	private static Map<String, Object> map(Map<String, Object> map, String key) {
		return (Map<String, Object>) Objects.requireNonNull(map.get(key), () -> key + " in " + map);
	}

	// the database

	/** Retrieves a committed claim, which must be there. */
	private static AgentFixture retrieve(String bizId) {
		AbstractPersistence persistence = AbstractPersistence.get();
		persistence.evictAllCached();
		return Objects.requireNonNull(persistence.retrieve(AgentFixture.MODULE_NAME, AgentFixture.DOCUMENT_NAME, bizId), bizId);
	}

	/** Counts the committed records of a document. */
	private static int count(String moduleName, String documentName) {
		AbstractPersistence persistence = AbstractPersistence.get();
		persistence.evictAllCached();
		return persistence.newDocumentQuery(moduleName, documentName).beanResults().size();
	}

	/** Returns the task run of each audit row of a record. */
	private static List<String> taskRuns(String bizId) {
		SQL sql = CORE.getPersistence().newSQL("select " + TASK_RUN + " from ADM_Audit where auditBizId = :bizId order by millis, operation");
		sql.putParameter("bizId", bizId, false);
		List<String> result = new ArrayList<>();
		for (Object run : sql.scalarResults(Object.class)) {
			result.add(String.valueOf(run));
		}
		return result;
	}
}
