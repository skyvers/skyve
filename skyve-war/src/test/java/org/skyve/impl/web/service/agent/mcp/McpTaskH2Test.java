package org.skyve.impl.web.service.agent.mcp;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.spy;
import static org.skyve.impl.web.service.agent.mcp.McpClient.AGENT_USER;
import static org.skyve.impl.web.service.agent.mcp.McpClient.issue;
import static org.skyve.impl.web.service.agent.mcp.McpClient.list;
import static org.skyve.impl.web.service.agent.mcp.McpClient.result;
import static org.skyve.impl.web.service.agent.mcp.McpClient.user;

import java.math.BigDecimal;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentConfirmation;
import org.skyve.agent.AgentPrincipal;
import org.skyve.agent.AgentService;
import org.skyve.agent.StoredTaskCatalogue;
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.Decimal5;
import org.skyve.impl.agent.AgentServiceStaticSingleton;
import org.skyve.impl.agent.AgentTokens;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.metadata.repository.task.TaskSurface;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.impl.web.service.agent.AgentSchemas;
import org.skyve.impl.web.service.agent.TaskFixtures;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.user.User;
import org.skyve.persistence.DocumentQuery;
import org.skyve.persistence.Persistence;
import org.skyve.util.JSON;
import org.springframework.mock.web.MockHttpServletResponse;

import jakarta.servlet.http.HttpServletResponse;
import modules.admin.User.UserExtension;
import modules.admin.domain.Task;
import modules.kitchensink.domain.AgentFixture;
import modules.kitchensink.domain.AgentFixtureCategory;
import modules.kitchensink.domain.AgentGridFixture;
import util.AbstractH2TestTruncate;

/**
 * Lists, describes and runs the kitchen sink's Make Claim task through the real {@link McpServlet}: a read token lists
 * the two catalogue tools and not {@code runTask}; each answer's structured content holds to the tool's output schema
 * as {@code tools/list} gave it; and a run that fails is a tool error {@code taskFailed} whose step and inner refusal
 * are in the error, with the inner code and message under {@code cause}, so that the transport's flattening of a
 * refusal's detail beside its code and message cannot hide them. A preview and its commit are four calls, and a run's
 * question is asked of the person as titled choices.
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
	private static final String END_TASK = "endTask";
	private static final String DRAFT_TASK = "draftTask";
	private static final String PREVIEW_CLAIM = "PreviewClaim";
	private static final String ASK_APPROVAL = "AskApproval";
	private static final String HUMAN_GRID_ACTIONS = "HumanGridActions";
	private static final String ANSWER = "answer";
	private static final String SURFACED_CLAIM = "SurfacedClaim";
	/** The surfaced claim task's tool. */
	private static final String SURFACED_TOOL = KITCHEN_SINK + '_' + SURFACED_CLAIM;
	private static final String ANNOTATIONS = "annotations";
	private static final String READ_ONLY_HINT = "readOnlyHint";
	/** Where {@link #theToolListsSizesAreRecorded} writes the sizes, under the module's {@code target}. */
	private static final Path SIZES = Path.of("target", "agent-tool-list-sizes.txt");
	/** The client capabilities of a client that can ask its person through a form. */
	private static final Map<String, Object> FORM_ELICITATION = Map.of("elicitation", Map.of("form", Map.of()));
	/** The person's yes to a form. */
	private static final Map<String, Object> ACCEPT = Map.of("confirm", Map.of("action", "accept", "content", Map.of("confirm", Boolean.TRUE)));

	private User superUser;
	private boolean addedAgentRole;
	private String serverUrl;
	private boolean accessControl;
	private ProvidedRepository repository;
	/** The tasks the stub repository answers, by name. */
	private final Map<String, TaskMetaData> tasks = new HashMap<>();
	private McpClient writer;
	private McpClient reader;
	/** Each tool's output schema, as the write token's {@code tools/list} answered it. */
	private Map<String, Map<String, Object>> outputSchemas;

	/**
	 * Lets the customer's users use agents, switches access control off as the agent's user has no menu item that
	 * reaches the claim's view, installs a repository that holds Make Claim, adds the Fares category, and makes a
	 * client with a {@code write} token and one with a {@code read} token of a user with the kitchen sink's role.
	 */
	@BeforeEach
	void tokens() throws Exception {
		superUser = CORE.getPersistence().getUser();
		addedAgentRole = ((CustomerImpl) superUser.getCustomer()).getAgentRoles().add(AGENT_USER);
		serverUrl = UtilImpl.SERVER_URL;
		UtilImpl.SERVER_URL = McpClient.SERVER_URL;
		accessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = false;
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
	 * A read token lists {@code searchTasks} and {@code describeTask} but not {@code runTask}, {@code endTask} or
	 * {@code draftTask}; a write token lists all five, {@code runTask}, {@code endTask} then {@code draftTask} last.
	 */
	@Test
	void theTaskToolsAreListedByScope() throws Exception {
		List<String> read = names(tools(reader));
		List<String> write = names(tools(writer));

		int writeSize = write.size();
		assertAll(() -> assertTrue(read.containsAll(List.of(SEARCH_TASKS, DESCRIBE_TASK)), read.toString()),
					() -> assertFalse(read.contains(RUN_TASK), read.toString()),
					() -> assertFalse(read.contains(END_TASK), read.toString()),
					() -> assertFalse(read.contains(DRAFT_TASK), read.toString()),
					() -> assertTrue(write.containsAll(List.of(SEARCH_TASKS, DESCRIBE_TASK)), write.toString()),
					() -> assertEquals(List.of(RUN_TASK, END_TASK, DRAFT_TASK), write.subList(writeSize - 3, writeSize), write.toString()));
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
	 * A preview and its commit over MCP is four calls: {@code searchTasks} finds Preview Claim, {@code describeTask}
	 * describes it, {@code runTask} answers its preview (the claim's tax split and the grid's row pending, nothing
	 * saved) and {@code endTask} with {@code commit} runs the rest; each answer holds to its tool's output schema.
	 */
	@Test
	void aPreviewAndItsCommitAreFourCalls() throws Exception {
		tasks.put(PREVIEW_CLAIM, TaskFixtures.file(PREVIEW_CLAIM));

		Map<String, Object> found = ok(writer, SEARCH_TASKS, Map.of("text", "preview"));
		Map<String, Object> described = ok(writer, DESCRIBE_TASK, Map.of(TASK, KITCHEN_SINK + '.' + PREVIEW_CLAIM));
		Map<String, Object> previewed = ok(writer, RUN_TASK, Map.of(TASK, KITCHEN_SINK + '.' + PREVIEW_CLAIM,
																		"inputs", Map.of("kind", "Travel", "category", "Fares", "amount", "22.00", "gridName", "Over MCP")));
		Map<String, Object> committed = ok(writer, END_TASK, Map.of("run", previewed.get("run"), "commit", Boolean.TRUE));

		Map<?, ?> outputs = (Map<?, ?>) committed.get("outputs");
		String pending = String.valueOf(previewed.get("pending"));
		assertAll(() -> assertEquals(List.of(KITCHEN_SINK + '.' + PREVIEW_CLAIM), list(found, "tasks").stream().map(task -> task.get(TASK)).toList()),
					() -> assertEquals("preview", described.get("confirm"), described.toString()),
					() -> assertEquals("previewed", previewed.get("status")),
					() -> assertTrue(pending.contains("to=2.00"), pending),
					() -> assertTrue(pending.contains("added=[{binding=rows"), pending),
					() -> assertEquals("done", committed.get("status")),
					() -> assertEquals(previewed.get("run"), committed.get("run")),
					() -> assertEquals(0, new BigDecimal("2.00").compareTo(new BigDecimal(String.valueOf(outputs.get("tax")))), committed.toString()),
					() -> assertEquals(2, list(committed, "saved").size(), committed.toString()));
	}

	/**
	 * A run's question is asked of a person whose client declares form elicitation as titled choices, {@code oneOf} of
	 * {@code const} (the code) and {@code title} (the label), with the run's question id as the {@code requestState};
	 * the retry of {@code runTask} with the person's choice resumes the run. A client without elicitation is refused
	 * {@code questionPending} with the question's labelled options and the run, and answers with {@code answer}
	 * without {@code c}.
	 */
	@Test
	void aRunsQuestionIsAskedOfThePersonWithTitledChoices() throws Exception {
		tasks.put(ASK_APPROVAL, TaskFixtures.file(ASK_APPROVAL));
		McpClient person = new McpClient(superUser).token(issue(user("formAgent", AGENT_USER, DEV), AgentTokens.WRITE_SCOPE)).capabilities(FORM_ELICITATION);
		Map<String, Object> arguments = Map.of(TASK, KITCHEN_SINK + '.' + ASK_APPROVAL,
												"inputs", Map.of("kind", "Travel", "category", "Fares", "amount", "22.00"));

		Map<String, Object> asked = result(person.post(person.call(RUN_TASK, arguments)));
		@SuppressWarnings("unchecked")
		Map<String, Object> answered = (Map<String, Object>) result(person.post(person.retry(RUN_TASK, arguments, asked.get("requestState"),
																									Map.of(ANSWER, Map.of("action", "accept", "content", Map.of(ANSWER, "approve"))))))
																	.get("structuredContent");
		Map<String, Object> refused = result(writer.post(writer.call(RUN_TASK, arguments)));
		@SuppressWarnings("unchecked")
		Map<String, Object> error = (Map<String, Object>) Objects.requireNonNull(JSON.unmarshall(text(refused), Map.class)).get("error");
		Map<?, ?> pendingQuestion = (Map<?, ?>) error.get("pendingQuestion");
		Map<String, Object> agentAnswered = ok(writer, ANSWER, Map.of("id", pendingQuestion.get("id"), "code", "leave"));

		Map<?, ?> params = (Map<?, ?>) ((Map<?, ?>) ((Map<?, ?>) asked.get("inputRequests")).get(ANSWER)).get("params");
		Map<?, ?> field = (Map<?, ?>) ((Map<?, ?>) ((Map<?, ?>) params.get("requestedSchema")).get("properties")).get(ANSWER);
		assertAll(() -> assertEquals("input_required", asked.get("resultType"), asked.toString()),
					() -> assertEquals("Approve the claim?", params.get("message")),
					() -> assertEquals(Map.of("type", "string", "title", "Approval",
												"oneOf", List.of(Map.of("const", "approve", "title", "Approve it"), Map.of("const", "leave", "title", "Leave it unapproved"))),
										field),
					() -> assertEquals("done", Objects.requireNonNull(answered, "a result").get("status"), String.valueOf(answered)),
					() -> assertEquals(Map.of("choice", "approve"), answered.get("outputs")),
					() -> assertEquals(Boolean.TRUE, refused.get("isError")),
					() -> assertEquals("questionPending", error.get("code"), error.toString()),
					() -> assertTrue(error.get("run") instanceof String, error.toString()),
					() -> assertEquals(List.of(Map.of("code", "approve", "label", "Approve it"), Map.of("code", "leave", "label", "Leave it unapproved")),
										pendingQuestion.get("options")),
					() -> assertEquals(Map.of("choice", "leave"), agentAnswered.get("outputs")));
	}

	/**
	 * A run confirmed {@code human} is asked of a person whose client declares form elicitation once, as a yes or no
	 * form listing its human actions, and the retry of {@code runTask} with the person's yes runs it to the end. A
	 * client without elicitation is refused {@code humanConfirmationRequired} with where the run stopped but no
	 * confirmation id and no {@code requestState} for the agent to use, and nothing is saved.
	 */
	@Test
	void aHumanRunIsConfirmedThroughTheFormAndRefusedWithoutOne() throws Exception {
		tasks.put(HUMAN_GRID_ACTIONS, TaskFixtures.file(HUMAN_GRID_ACTIONS));
		McpClient person = new McpClient(superUser).token(issue(user("formHuman", AGENT_USER, DEV), AgentTokens.WRITE_SCOPE)).capabilities(FORM_ELICITATION);
		Map<String, Object> refusedArguments = Map.of(TASK, KITCHEN_SINK + '.' + HUMAN_GRID_ACTIONS,
														"inputs", Map.of("gridName", "Refused over MCP", "names", List.of(Map.of("name", "A"))));
		Map<String, Object> arguments = Map.of(TASK, KITCHEN_SINK + '.' + HUMAN_GRID_ACTIONS,
												"inputs", Map.of("gridName", "Confirmed over MCP", "names", List.of(Map.of("name", "A"))));

		MockHttpServletResponse refusedResponse = writer.post(writer.call(RUN_TASK, refusedArguments));
		Map<String, Object> refused = result(refusedResponse);
		@SuppressWarnings("unchecked")
		Map<String, Object> error = (Map<String, Object>) Objects.requireNonNull(JSON.unmarshall(text(refused), Map.class)).get("error");
		List<String> refusedGrids = grids("Refused over MCP");
		Map<String, Object> asked = result(person.post(person.call(RUN_TASK, arguments)));
		@SuppressWarnings("unchecked")
		Map<String, Object> confirmed = (Map<String, Object>) result(person.post(person.retry(RUN_TASK, arguments, asked.get("requestState"),
																								Map.of("confirm", Map.of("action", "accept", "content", Map.of("confirm", Boolean.TRUE))))))
																	.get("structuredContent");

		Map<?, ?> params = (Map<?, ?>) ((Map<?, ?>) ((Map<?, ?>) asked.get("inputRequests")).get("confirm")).get("params");
		assertAll(() -> assertEquals(Boolean.TRUE, refused.get("isError")),
					() -> assertEquals("humanConfirmationRequired", error.get("code"), error.toString()),
					() -> assertEquals(List.of("code", "message", "run", "step", "statement", "c"), List.copyOf(error.keySet()), error.toString()),
					() -> assertEquals("save", error.get("statement"), error.toString()),
					() -> assertFalse(McpClient.text(refusedResponse).contains("requestState")),
					() -> assertEquals(List.of(), refusedGrids, "nothing is saved"),
					() -> assertEquals("input_required", asked.get("resultType"), asked.toString()),
					() -> assertTrue(String.valueOf(params.get("message")).contains("kitchensink.AgentGridFixture.MetaHuman: once"), String.valueOf(params.get("message"))),
					() -> assertEquals("done", Objects.requireNonNull(confirmed, "a result").get("status"), String.valueOf(confirmed)),
					() -> assertEquals(List.of("Confirmed over MCP"), grids("Confirmed over MCP")));
	}

	/**
	 * A person's decline is not passed on to the runner (FOR-MIKE-3b 2 (a)), but what the agent hears is true: a
	 * declined run confirmation is {@code humanDeclined} naming the run, which still waits and which {@code endTask}
	 * with {@code commit: false} then discards; a declined run question fails the run, and the agent hears the run's
	 * failure, with what it saved, not {@code humanDeclined}.
	 */
	@Test
	void aPersonsDeclineOfARunsWaitTellsTheAgentWhatBecameOfTheRun() throws Exception {
		tasks.put(HUMAN_GRID_ACTIONS, TaskFixtures.file(HUMAN_GRID_ACTIONS));
		tasks.put(ASK_APPROVAL, TaskFixtures.file(ASK_APPROVAL));
		McpClient person = new McpClient(superUser).token(issue(user("formDecline", AGENT_USER, DEV), AgentTokens.WRITE_SCOPE)).capabilities(FORM_ELICITATION);
		Map<String, Object> human = Map.of(TASK, KITCHEN_SINK + '.' + HUMAN_GRID_ACTIONS,
											"inputs", Map.of("gridName", "Declined over MCP", "names", List.of(Map.of("name", "A"))));
		Map<String, Object> asks = Map.of(TASK, KITCHEN_SINK + '.' + ASK_APPROVAL,
											"inputs", Map.of("kind", "Travel", "category", "Fares", "amount", "22.00"));

		Map<String, Object> askedToConfirm = result(person.post(person.call(RUN_TASK, human)));
		Map<String, Object> declined = refusal(result(person.post(person.retry(RUN_TASK, human, askedToConfirm.get("requestState"),
																					Map.of("confirm", Map.of("action", "decline"))))));
		Map<String, Object> discarded = ok(person, END_TASK, Map.of("run", Objects.requireNonNull(declined.get("run"), declined::toString), "commit", Boolean.FALSE));
		Map<String, Object> askedToChoose = result(person.post(person.call(RUN_TASK, asks)));
		Map<String, Object> failed = refusal(result(person.post(person.retry(RUN_TASK, asks, askedToChoose.get("requestState"),
																				Map.of(ANSWER, Map.of("action", "decline"))))));

		assertAll(() -> assertEquals(McpServlet.HUMAN_DECLINED, declined.get("code"), declined.toString()),
					() -> assertTrue(String.valueOf(declined.get("message")).contains("endTask"), declined.toString()),
					() -> assertEquals("discarded", discarded.get("status"), discarded.toString()),
					() -> assertEquals(List.of(), grids("Declined over MCP")),
					() -> assertEquals("taskFailed", failed.get("code"), failed.toString()),
					() -> assertTrue(failed.get("run") instanceof String, failed.toString()),
					() -> assertTrue(failed.containsKey("saved"), failed.toString()));
	}

	/**
	 * A retry that carries a run's {@code requestState} but answers nothing (no {@code inputResponses}, or none for the
	 * form) asks the person the same question again, under the same id, and runs nothing: the claim the run saved
	 * before its question is saved once (review 3b correctness 1); the person's answer then resumes the run. A
	 * {@code runTask} retry whose wait is gone is refused {@code confirmationExpired} and does not run the task again.
	 */
	@Test
	void aRetryThatAnswersNothingAsksTheRunsWaitAgainAndRunsNothing() throws Exception {
		tasks.put(ASK_APPROVAL, TaskFixtures.file(ASK_APPROVAL));
		McpClient person = new McpClient(superUser).token(issue(user("formRetry", AGENT_USER, DEV), AgentTokens.WRITE_SCOPE)).capabilities(FORM_ELICITATION);
		Map<String, Object> arguments = Map.of(TASK, KITCHEN_SINK + '.' + ASK_APPROVAL,
												"inputs", Map.of("kind", "Travel", "category", "Fares", "amount", "22.00"));

		Map<String, Object> asked = result(person.post(person.call(RUN_TASK, arguments)));
		Object requestState = asked.get("requestState");
		Map<String, Object> noResponses = result(person.post(person.retry(RUN_TASK, arguments, requestState, null)));
		Map<String, Object> emptyResponses = result(person.post(person.retry(RUN_TASK, arguments, requestState, Map.of())));
		int claimsWhileAsked = allClaims();
		Map<String, Object> answered = result(person.post(person.retry(RUN_TASK, arguments, requestState,
																		Map.of(ANSWER, Map.of("action", "accept", "content", Map.of(ANSWER, "leave"))))));
		Map<String, Object> gone = refusal(result(person.post(person.retry(RUN_TASK, arguments, requestState, null))));
		int claimsAtTheEnd = allClaims();

		assertAll(() -> assertEquals("input_required", noResponses.get("resultType"), noResponses.toString()),
					() -> assertEquals(requestState, noResponses.get("requestState"), "the same wait"),
					() -> assertEquals(asked.get("inputRequests"), noResponses.get("inputRequests"), "the same question"),
					() -> assertEquals("input_required", emptyResponses.get("resultType"), emptyResponses.toString()),
					() -> assertEquals(requestState, emptyResponses.get("requestState")),
					() -> assertEquals(1, claimsWhileAsked, "the claim saved before the question is saved once"),
					() -> assertEquals(Boolean.FALSE, answered.get("isError"), answered.toString()),
					() -> assertEquals("confirmationExpired", gone.get("code"), gone.toString()),
					() -> assertEquals(1, claimsAtTheEnd, "a retry of a gone wait does not run the task again"));
	}

	/**
	 * A saved task that deletes, confirmed {@code human}, over the client's forms (checklist item 7): the person
	 * accepts the run's form, then the delete's, whose field is titled with the record it deletes; the claim is deleted
	 * only after that yes. A declined delete form is {@code humanDeclined} naming the run, which {@code endTask} without
	 * {@code commit} discards, and that claim stays.
	 */
	@Test
	void aSavedTaskThatDeletesIsConfirmedThroughTheFormNamingTheRecord() throws Exception {
		UserExtension owner = user("savedDeleter", AGENT_USER, DEV);
		McpClient person = new McpClient(superUser).token(issue(owner, AgentTokens.WRITE_SCOPE)).capabilities(FORM_ELICITATION);
		AgentFixture deleted = claim();
		AgentFixture kept = claim();
		String key = savedDelete(owner);
		String deletedId = deleted.getBizId();
		Map<String, Object> deleting = Map.of(TASK, key, "inputs", Map.of("claim", deletedId));
		String keptId = kept.getBizId();
		Map<String, Object> keeping = Map.of(TASK, key, "inputs", Map.of("claim", keptId));

		Map<String, Object> askedRun = result(person.post(person.call(RUN_TASK, deleting)));
		Map<String, Object> askedDelete = result(person.post(person.retry(RUN_TASK, deleting, askedRun.get("requestState"), ACCEPT)));
		boolean keptWhileAsked = exists(deletedId);
		Map<String, Object> done = result(person.post(person.retry(RUN_TASK, deleting, askedDelete.get("requestState"), ACCEPT)));
		Map<String, Object> askedRunToKeep = result(person.post(person.call(RUN_TASK, keeping)));
		Map<String, Object> askedDeleteToKeep = result(person.post(person.retry(RUN_TASK, keeping, askedRunToKeep.get("requestState"), ACCEPT)));
		Map<String, Object> declined = refusal(result(person.post(person.retry(RUN_TASK, keeping, askedDeleteToKeep.get("requestState"),
																				Map.of("confirm", Map.of("action", "decline"))))));
		Map<String, Object> discarded = ok(person, END_TASK, Map.of("run", Objects.requireNonNull(declined.get("run"), declined::toString), "commit", Boolean.FALSE));

		Map<?, ?> deleteForm = form(askedDelete);
		Map<?, ?> deleteField = (Map<?, ?>) ((Map<?, ?>) ((Map<?, ?>) deleteForm.get("requestedSchema")).get("properties")).get("confirm");
		assertAll(() -> assertEquals("input_required", askedRun.get("resultType"), askedRun.toString()),
					() -> assertTrue(String.valueOf(form(askedRun).get("message")).contains("Do you want to delete this Agent Fixture?"), askedRun.toString()),
					() -> assertEquals("input_required", askedDelete.get("resultType"), askedDelete.toString()),
					() -> assertEquals("Do you want to delete this Agent Fixture?", deleteForm.get("message")),
					() -> assertEquals("Agent Fixture: " + deleted.getBizKey(), deleteField.get("title"), "the delete names its record"),
					() -> assertTrue(keptWhileAsked, "nothing is deleted before the person's yes"),
					() -> assertEquals(Boolean.FALSE, done.get("isError"), done.toString()),
					() -> assertFalse(exists(deletedId), "deleted after the yes"),
					() -> assertEquals(McpServlet.HUMAN_DECLINED, declined.get("code"), declined.toString()),
					() -> assertEquals("discarded", discarded.get("status"), discarded.toString()),
					() -> assertTrue(exists(keptId), "a declined delete deletes nothing"));
	}

	/**
	 * An inner call's id never reaches the agent (checklist item 2.5): a run confirmed {@code human} calls a task that
	 * deletes a claim, and the delete's hold, met by the run's inner call, is passed on as the runner's own wait. No
	 * confirmation id the engine gave an inner call appears anywhere in what the agent receives over the wire, whose
	 * {@code requestState} is the runner's; the person's yes to it deletes the claim.
	 */
	@Test
	void anInnerCallsIdNeverReachesTheAgent() throws Exception {
		tasks.put("DeleteClaim", TaskFixtures.task("DeleteClaim", "deletes", "human", """
				<description>Deletes the claim its input names.</description>
				<inputs><input name="claim" type="text" /></inputs>
				<steps>
					<open document="AgentFixture" bizId="{el:claim}" />
					<delete confirmed="true" />
				</steps>
				"""));
		tasks.put("CallsDelete", TaskFixtures.task("CallsDelete", "deletes", "human", """
				<description>Calls Delete Claim.</description>
				<inputs><input name="claim" type="text" /></inputs>
				<steps>
					<call task="DeleteClaim"><with input="claim" expression="{el:claim}" /></call>
				</steps>
				"""));
		McpClient person = new McpClient(superUser).token(issue(user("innerIds", AGENT_USER, DEV), AgentTokens.WRITE_SCOPE)).capabilities(FORM_ELICITATION);
		String bizId = claim().getBizId();
		Map<String, Object> arguments = Map.of(TASK, KITCHEN_SINK + ".CallsDelete", "inputs", Map.of("claim", bizId));
		List<String> innerIds = new ArrayList<>();
		AgentService original = EXT.getAgentService();
		AgentService spied = spy(original);
		doAnswer(invocation -> {
			AgentAnswer answer = (AgentAnswer) invocation.callRealMethod();
			AgentPrincipal principal = invocation.getArgument(0);
			AgentConfirmation confirmation = answer.confirmation();
			if ((principal.taskRun() != null) && (confirmation != null)) {
				innerIds.add(confirmation.id());
			}
			return answer;
		}).when(spied).call(any(), any(), any());
		AgentServiceStaticSingleton.set(spied);
		List<String> wire = new ArrayList<>(3);
		Map<String, Object> askedDelete;
		Map<String, Object> done;
		try {
			MockHttpServletResponse runResponse = person.post(person.call(RUN_TASK, arguments));
			wire.add(runResponse.getContentAsString());
			MockHttpServletResponse deleteResponse = person.post(person.retry(RUN_TASK, arguments, result(runResponse).get("requestState"), ACCEPT));
			wire.add(deleteResponse.getContentAsString());
			askedDelete = result(deleteResponse);
			MockHttpServletResponse doneResponse = person.post(person.retry(RUN_TASK, arguments, askedDelete.get("requestState"), ACCEPT));
			wire.add(doneResponse.getContentAsString());
			done = result(doneResponse);
		}
		finally {
			AgentServiceStaticSingleton.set(original);
		}
		String received = String.join("\n", wire);

		Object requestState = askedDelete.get("requestState");
		assertAll(() -> assertFalse(innerIds.isEmpty(), "the delete's hold is met by an inner call"),
					() -> assertTrue(String.valueOf(form(askedDelete).get("message")).contains("Do you want to delete this Agent Fixture?"), askedDelete.toString()),
					() -> assertFalse(innerIds.contains(requestState), "the agent holds the runner's id"),
					() -> assertTrue(innerIds.stream().noneMatch(received::contains), () -> innerIds + " in " + received),
					() -> assertEquals(Boolean.FALSE, done.get("isError"), done.toString()),
					() -> assertFalse(exists(bizId), "deleted after the yes"));
	}

	/**
	 * Every tool either token lists carries its annotations, in both revisions served: a read tool says it is read-only
	 * and closed, and states no destructive or idempotent hint, which mean something only for a tool that is not
	 * read-only; the surfaced claim task's are those of its {@code creates} effect.
	 */
	@Test
	void everyListedToolCarriesItsAnnotations() throws Exception {
		tasks.put(SURFACED_CLAIM, TaskFixtures.file(SURFACED_CLAIM));
		List<Map<String, Object>> read = tools(reader);
		List<Map<String, Object>> write = tools(writer);
		List<Map<String, Object>> legacy = list(result(writer.post(writer.legacy("tools/list", Map.of()))), "tools");

		List<Executable> checks = new ArrayList<>();
		for (List<Map<String, Object>> listed : List.of(read, write, legacy)) {
			for (Map<String, Object> tool : listed) {
				Object name = tool.get("name");
				Map<?, ?> annotations = (Map<?, ?>) tool.get(ANNOTATIONS);
				checks.add(() -> assertTrue((annotations != null) && annotations.containsKey(READ_ONLY_HINT), name + ": " + annotations));
				if ((annotations != null) && Boolean.TRUE.equals(annotations.get(READ_ONLY_HINT))) {
					checks.add(() -> assertEquals(Map.of(READ_ONLY_HINT, Boolean.TRUE, "openWorldHint", Boolean.FALSE), annotations, String.valueOf(name)));
				}
			}
		}
		checks.add(() -> assertEquals(6, read.size(), names(read)::toString));
		checks.add(() -> assertEquals(Map.of(READ_ONLY_HINT, Boolean.FALSE, "destructiveHint", Boolean.FALSE, "idempotentHint", Boolean.FALSE,
												"openWorldHint", Boolean.FALSE),
										tool(write, SURFACED_TOOL).get(ANNOTATIONS)));
		checks.add(() -> assertEquals(names(write), names(legacy)));
		assertAll(checks);
	}

	/**
	 * A surfaced task is listed to a write token after {@code draftTask}, with its contract's typed input schema
	 * without {@code x-skyve}, and runs in one call: the claim is saved and its tax is the output, the structured
	 * content holding to the tool's output schema as listed. A read token is not listed it, and its call is an unknown
	 * tool.
	 */
	@Test
	void aSurfacedTaskIsListedAndRunsInOneCall() throws Exception {
		tasks.put(SURFACED_CLAIM, TaskFixtures.file(SURFACED_CLAIM));
		List<Map<String, Object>> write = tools(writer);
		List<String> writeNames = names(write);
		List<String> readNames = names(tools(reader));
		Map<String, Object> listed = tool(write, SURFACED_TOOL);
		outputSchemas.put(SURFACED_TOOL, map(listed, "outputSchema"));

		Map<String, Object> ran = ok(writer, SURFACED_TOOL, Map.of("kind", "Travel", "category", "Fares", "amount", "22.00"));
		MockHttpServletResponse unknown = reader.post(reader.call(SURFACED_TOOL, Map.of("kind", "Travel", "category", "Fares", "amount", "22.00")));

		Map<?, ?> outputs = (Map<?, ?>) ran.get("outputs");
		Map<String, Object> input = map(listed, "inputSchema");
		int size = writeNames.size();
		assertAll(() -> assertEquals(List.of(DRAFT_TASK, SURFACED_TOOL), writeNames.subList(size - 2, size), writeNames::toString),
					() -> assertFalse(readNames.contains(SURFACED_TOOL), readNames::toString),
					() -> assertEquals(List.of("kind", "category", "amount"), input.get("required"), input::toString),
					() -> assertFalse(JSON.marshall(listed).contains("x-skyve"), listed::toString),
					() -> assertEquals("done", ran.get("status")),
					() -> assertEquals(0, new BigDecimal("2.00").compareTo(new BigDecimal(String.valueOf(outputs.get("tax")))), ran.toString()),
					() -> assertEquals(1, allClaims()),
					() -> assertEquals("Unknown tool", McpClient.error(unknown, HttpServletResponse.SC_OK, McpError.INVALID_PARAMS).get("message")));
	}

	/**
	 * A surfaced task whose tool name is not valid (a file past a skipped build check) fails {@code tools/list} loudly,
	 * an internal error, while a fixed tool's call still answers, as {@code tools/call} looks up only the name it calls.
	 */
	@Test
	void aSurfacedTaskWhoseToolNameIsNotValidFailsTheListingButNotAFixedToolsCall() throws Exception {
		TaskMetaData bad = TaskFixtures.file(SURFACED_CLAIM);
		bad.setName("Bad_Claim");
		tasks.put("Bad_Claim", bad);

		MockHttpServletResponse listing = writer.post(writer.modern("tools/list", Map.of()));
		Map<String, Object> described = ok(writer, "describeSystem", Map.of());

		assertAll(() -> McpClient.error(listing, HttpServletResponse.SC_INTERNAL_SERVER_ERROR, McpError.INTERNAL_ERROR),
					() -> assertFalse(described.isEmpty(), described::toString));
	}

	/**
	 * A surfaced task's waits go through the transport as {@code runTask}'s do: a question is asked of the person
	 * through the form and the retry of the surfaced tool's call with the choice resumes the run; a run confirmed
	 * {@code human} is confirmed through the form; a preview answers {@code previewed} and {@code endTask} commits it;
	 * and a retry whose {@code requestState} is no wait the runner keeps, whether it accepts or answers nothing, is
	 * refused {@code confirmationExpired} and runs nothing.
	 */
	@Test
	void aSurfacedTasksWaitsGoThroughTheTransport() throws Exception {
		tasks.put(ASK_APPROVAL, surfaced(ASK_APPROVAL));
		tasks.put(HUMAN_GRID_ACTIONS, surfaced(HUMAN_GRID_ACTIONS));
		tasks.put(PREVIEW_CLAIM, surfaced(PREVIEW_CLAIM));
		McpClient person = new McpClient(superUser).token(issue(user("surfacedForm", AGENT_USER, DEV), AgentTokens.WRITE_SCOPE)).capabilities(FORM_ELICITATION);
		String askTool = KITCHEN_SINK + '_' + ASK_APPROVAL;
		String humanTool = KITCHEN_SINK + '_' + HUMAN_GRID_ACTIONS;
		String previewTool = KITCHEN_SINK + '_' + PREVIEW_CLAIM;
		for (Map<String, Object> tool : tools(person)) {
			outputSchemas.put((String) tool.get("name"), map(tool, "outputSchema"));
		}
		Map<String, Object> claim = Map.of("kind", "Travel", "category", "Fares", "amount", "22.00");
		Map<String, Object> grid = Map.of("gridName", "Surfaced over MCP", "names", List.of(Map.of("name", "A")));

		Map<String, Object> expired = refusal(result(person.post(person.retry(askTool, claim, "no-such-wait", ACCEPT))));
		Map<String, Object> unanswered = refusal(result(person.post(person.retry(askTool, claim, "no-such-wait", null))));
		int claimsAfterExpired = allClaims();
		Map<String, Object> asked = result(person.post(person.call(askTool, claim)));
		Map<String, Object> answered = map(result(person.post(person.retry(askTool, claim, asked.get("requestState"),
																			Map.of(ANSWER, Map.of("action", "accept", "content", Map.of(ANSWER, "approve")))))),
											"structuredContent");
		Map<String, Object> askedToConfirm = result(person.post(person.call(humanTool, grid)));
		Map<String, Object> confirmed = map(result(person.post(person.retry(humanTool, grid, askedToConfirm.get("requestState"), ACCEPT))),
											"structuredContent");
		Map<String, Object> previewed = ok(person, previewTool, Map.of("kind", "Travel", "category", "Fares", "amount", "22.00", "gridName", "Previewed"));
		Map<String, Object> committed = ok(person, END_TASK, Map.of("run", previewed.get("run"), "commit", Boolean.TRUE));

		assertAll(() -> assertEquals("confirmationExpired", expired.get("code"), expired.toString()),
					() -> assertEquals("confirmationExpired", unanswered.get("code"), "a retry that answers nothing is not made again: " + unanswered),
					() -> assertEquals(0, claimsAfterExpired, "an expired retry runs nothing"),
					() -> assertEquals("input_required", asked.get("resultType"), asked.toString()),
					() -> assertEquals("done", answered.get("status"), answered.toString()),
					() -> assertEquals(Map.of("choice", "approve"), answered.get("outputs")),
					() -> AgentSchemas.assertValid(answered, outputSchemas.get(askTool), askTool),
					() -> assertEquals("input_required", askedToConfirm.get("resultType"), askedToConfirm.toString()),
					() -> assertEquals("done", confirmed.get("status"), confirmed.toString()),
					() -> assertEquals(List.of("Surfaced over MCP"), grids("Surfaced over MCP")),
					() -> assertEquals("previewed", previewed.get("status")),
					() -> assertEquals("done", committed.get("status")),
					() -> assertEquals(List.of("Previewed"), grids("Previewed")));
	}

	/**
	 * Records the size of {@code tools/list}, in characters of its tools as JSON, for a read and a write token: before
	 * this stream (the seam's 28 tools, without annotations or surfaced tasks), with annotations, and with the surfaced
	 * claim task too, and the response's whole body; the numbers are written to {@value #SIZES} under {@code target}.
	 */
	@Test
	void theToolListsSizesAreRecorded() throws Exception {
		tasks.put(SURFACED_CLAIM, TaskFixtures.file(SURFACED_CLAIM));
		List<Map<String, Object>> read = tools(reader);
		MockHttpServletResponse writeResponse = writer.post(writer.modern("tools/list", Map.of()));
		List<Map<String, Object>> write = list(result(writeResponse), "tools");
		int readBefore = size(read, false, false);
		int readAfter = size(read, true, false);
		int writeBefore = size(write, false, false);
		int writeAnnotated = size(write, true, false);
		int writeAfter = size(write, true, true);
		int surfaced = writeAfter - writeAnnotated;
		int writeBody = McpClient.text(writeResponse).length();
		String sizes = "tools/list sizes in characters of the tools as JSON\n" +
						"read token, before (6 tools, no annotations): " + readBefore + '\n' +
						"read token, after (6 tools, annotated): " + readAfter + '\n' +
						"write token, before (28 tools, no annotations): " + writeBefore + '\n' +
						"write token, annotated (28 tools): " + writeAnnotated + '\n' +
						"write token, after (28 tools annotated + " + SURFACED_TOOL + "): " + writeAfter + '\n' +
						"the surfaced tool alone: " + surfaced + '\n' +
						"write token, after, whole response body: " + writeBody + '\n';
		Files.createDirectories(SIZES.getParent());
		Files.writeString(SIZES, sizes, StandardCharsets.UTF_8);

		assertAll(() -> assertEquals(6, read.size()),
					() -> assertEquals(29, write.size()),
					() -> assertTrue(readBefore < readAfter, sizes),
					() -> assertTrue(writeBefore < writeAnnotated, sizes),
					() -> assertTrue(writeAnnotated < writeAfter, sizes),
					() -> assertTrue(writeAfter < writeBody, sizes),
					() -> assertTrue(Files.readString(SIZES, StandardCharsets.UTF_8).contains("write token, after"), sizes));
	}

	/**
	 * Returns the characters of tools as JSON, with or without their annotations and the surfaced tasks' tools.
	 */
	private static int size(List<Map<String, Object>> tools, boolean annotations, boolean surfaced) {
		List<Map<String, Object>> kept = new ArrayList<>(tools.size());
		for (Map<String, Object> tool : tools) {
			if (surfaced || (! ((String) tool.get("name")).contains("_"))) {
				Map<String, Object> copy = new LinkedHashMap<>(tool);
				if (! annotations) {
					copy.remove(ANNOTATIONS);
				}
				kept.add(copy);
			}
		}
		return JSON.marshall(Map.of("tools", kept)).length();
	}

	/**
	 * Returns a kitchen sink task file surfaced as a tool.
	 */
	private static TaskMetaData surfaced(String name) throws Exception {
		TaskMetaData result = TaskFixtures.file(name);
		result.setSurface(TaskSurface.tool);
		return result;
	}

	/**
	 * Returns a listed tool of a name, which must be listed.
	 */
	private static Map<String, Object> tool(List<Map<String, Object>> tools, String name) {
		return tools.stream().filter(tool -> name.equals(tool.get("name"))).findFirst().orElseThrow(() -> new AssertionError(name + " is not listed"));
	}

	/**
	 * Returns a map in a map, which must be there.
	 */
	@SuppressWarnings("unchecked")
	private static Map<String, Object> map(Map<String, Object> map, String key) {
		return (Map<String, Object>) Objects.requireNonNull(map.get(key), () -> key + " in " + map);
	}

	/**
	 * Returns the parameters of an {@code input_required} result's confirmation form.
	 */
	private static Map<?, ?> form(Map<String, Object> asked) {
		return (Map<?, ?>) ((Map<?, ?>) ((Map<?, ?>) Objects.requireNonNull(asked.get("inputRequests"), asked::toString)).get("confirm")).get("params");
	}

	/**
	 * Commits a claim of 22.00 in a category of its own.
	 */
	private static AgentFixture claim() {
		AgentFixtureCategory category = AgentFixtureCategory.newInstance();
		category.setName("Deleted " + System.nanoTime());
		category.setKind(AgentFixtureCategory.Kind.travel);
		category.setTaxRate(new Decimal5("0.10000"));
		category.setTaxable(Boolean.TRUE);
		category.setActive(Boolean.TRUE);
		AgentFixture result = AgentFixture.newInstance();
		result.setKind(AgentFixture.Kind.travel);
		result.setCategory(McpClient.commit(category));
		result.setAmount(new Decimal2("22.00"));
		return McpClient.commit(result);
	}

	/**
	 * Saves and commits, as its owner would (the Task Bizlet validates it), a saved task that deletes the claim its
	 * input names, confirmed {@code human}, and returns its key.
	 */
	private String savedDelete(UserExtension owner) {
		User user = ProvidedRepositoryFactory.getNullSafe().retrieveUser(superUser.getCustomerName() + '/' + owner.getUserName());
		AbstractPersistence.get().setUser(Objects.requireNonNull(user));
		try {
			Task task = Task.newInstance();
			task.setModule(KITCHEN_SINK);
			task.setName("DeleteClaim");
			task.setXml("<task xmlns=\"" + XMLMetaData.TASK_NAMESPACE + "\" name=\"DeleteClaim\" effect=\"deletes\" confirm=\"human\">" +
							"<description>Deletes a claim.</description><inputs><input name=\"claim\" type=\"text\" required=\"true\" /></inputs>" +
							"<steps><open document=\"AgentFixture\" bizId=\"{el:claim}\" /><delete /></steps></task>");
			Task result = McpClient.commit(task);
			return StoredTaskCatalogue.SAVED_PREFIX + KITCHEN_SINK + ".DeleteClaim@" + result.getBizUserId();
		}
		finally {
			AbstractPersistence.get().setUser(superUser);
		}
	}

	/**
	 * Returns how many claims are committed.
	 */
	private static int allClaims() {
		Persistence persistence = CORE.getPersistence();
		persistence.evictAllCached();
		return persistence.newDocumentQuery(AgentFixture.MODULE_NAME, AgentFixture.DOCUMENT_NAME).beanResults().size();
	}

	/**
	 * Indicates whether a claim is committed.
	 */
	private static boolean exists(String bizId) {
		Persistence persistence = CORE.getPersistence();
		persistence.evictAllCached();
		return persistence.retrieve(AgentFixture.MODULE_NAME, AgentFixture.DOCUMENT_NAME, bizId) != null;
	}

	/**
	 * Returns a tool error's JSON: its code, message and detail.
	 */
	@SuppressWarnings("unchecked")
	private static Map<String, Object> refusal(Map<String, Object> result) throws Exception {
		assertEquals(Boolean.TRUE, result.get("isError"), result.toString());
		return (Map<String, Object>) Objects.requireNonNull(JSON.unmarshall(text(result), Map.class)).get("error");
	}

	/**
	 * Returns the names of the agent grid fixtures saved with a name.
	 */
	private static List<String> grids(String name) {
		DocumentQuery query = CORE.getPersistence().newDocumentQuery(AgentGridFixture.MODULE_NAME, AgentGridFixture.DOCUMENT_NAME);
		query.getFilter().addEquals(AgentGridFixture.namePropertyName, name);
		return query.<AgentGridFixture>beanResults().stream().map(AgentGridFixture::getName).toList();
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
