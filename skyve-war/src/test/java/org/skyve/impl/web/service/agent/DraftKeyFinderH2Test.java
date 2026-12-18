package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.skyve.impl.web.service.agent.AgentConversationClient.AGENT_USER;
import static org.skyve.impl.web.service.agent.AgentConversationClient.args;
import static org.skyve.impl.web.service.agent.AgentConversationClient.c;
import static org.skyve.impl.web.service.agent.AgentConversationClient.ok;
import static org.skyve.impl.web.service.agent.AgentFixtures.DEV;
import static org.skyve.impl.web.service.agent.AgentFixtures.agentUser;

import java.math.BigDecimal;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.regex.Pattern;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentQuestion;
import org.skyve.agent.StoredTaskCatalogue;
import org.skyve.domain.Bean;
import org.skyve.impl.metadata.model.AbstractAttribute;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.metadata.repository.task.TaskInput;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.metadata.repository.task.TaskStore;
import org.skyve.impl.metadata.repository.task.TaskValidator;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.impl.web.service.agent.draft.DraftCall;
import org.skyve.impl.web.service.agent.draft.DraftDecision;
import org.skyve.impl.web.service.agent.draft.DraftStep;
import org.skyve.impl.web.service.agent.draft.DraftUnresolved;
import org.skyve.impl.web.service.agent.draft.TaskDraft;
import org.skyve.impl.web.service.agent.draft.TaskDraftBuilder;
import org.skyve.metadata.model.Attribute.Sensitivity;
import org.skyve.persistence.Persistence;

import modules.kitchensink.domain.ActionsFixture;
import modules.kitchensink.domain.AgentFixture;
import modules.kitchensink.domain.AgentFixtureCategory;
import modules.test.AbstractSkyveTest;
import modules.test.domain.AllAttributesPersistent;

/**
 * Decision 185: a record opened from a list's rows that no filter or column singles out is found again by its
 * document's business key and the text that chose it, an input, with a {@code keyFinder} decision naming the document
 * and the text, in place of an {@code <unresolved>} open. On the SAIL path (a script's row found by its text, the query
 * not answered) the key contains the text; on the session path (the agent's query answered the rows) it equals the
 * key the row showed. The draft holds no literal bizId and no literal text, and validates as a saved task. Run on H2,
 * it opens the record the list showed when the text is unique, and waits for a choice when it is not. A key a find
 * cannot search (made by code, not one attribute, in no filterable column of the list, no text, a list that does not
 * resolve) leaves the open unresolved, saying why. Each claim is its own test.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class DraftKeyFinderH2Test extends AbstractSkyveTest {
	private static final String KITCHEN_SINK = AgentConversationClient.KITCHEN_SINK;
	private static final String CATEGORY = AgentFixtureCategory.DOCUMENT_NAME;
	private static final String FARES = "Fares";
	/** The task a script's draft is saved as. */
	private static final String SCRIPTED = "RateCategory";
	/** The tax rate a run sets. */
	private static final BigDecimal RATE = new BigDecimal("0.20000");
	/** Any UUID, as a bizId is written. */
	private static final Pattern UUID = Pattern.compile("[0-9a-fA-F]{8}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{12}");
	/** The find a script's draft writes. */
	private static final String CONTAINS_FIND = "<find document=\"AgentFixtureCategory\" variable=\"agentFixtureCategoryId\">";
	/** The term a script's draft writes. */
	private static final String CONTAINS_TERM = "<where column=\"name\" op=\"contains\" expression=\"{el:name}\"/>";

	private boolean originalAccessControl;
	private boolean addedAgentRole;
	private AgentConversationClient alice;

	/**
	 * Lets the customer's users use agents, switches access control off and makes alice's agent.
	 */
	@BeforeEach
	void agentSession() {
		originalAccessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = false;
		addedAgentRole = AgentConversationClient.allowAgents(c);
		alice = new AgentConversationClient(u, agentUser(AGENT_USER, DEV));
	}

	/**
	 * Forgets every session log and task run a test left, then restores access control, the customer's agent roles and
	 * the test user on the persistence.
	 */
	@AfterEach
	void restore() {
		AgentSessionLog.forget(Long.MAX_VALUE);
		TaskRuns.forget(Long.MAX_VALUE);
		UtilImpl.ACCESS_CONTROL = originalAccessControl;
		AgentConversationClient.disallowAgents(c, addedAgentRole);
		AbstractPersistence.get().setUser(u);
	}

	/**
	 * The SAIL path: a script's list row found by its text, with no filter, is a list {@code find} of the category
	 * whose business key, its name, contains the text, an input bound to the name; the open opens what it found; nothing
	 * is unresolved, and neither the text nor any bizId is written.
	 */
	@Test
	void aScriptsRowFoundByTextIsFoundByItsBusinessKey() {
		TaskDraft draft = TaskDraftBuilder.build(c, null, SCRIPTED, scripted(FARES));
		String xml = draft.xml();
		TaskInput name = input(XMLMetaData.unmarshalTaskString(xml), "name");

		assertAll(() -> assertTrue(xml.contains(CONTAINS_FIND), xml),
					() -> assertTrue(xml.contains(CONTAINS_TERM), xml),
					() -> assertTrue(xml.contains("bizId=\"{el:agentFixtureCategoryId}\""), xml),
					() -> assertEquals(List.of(), draft.unresolved()),
					() -> assertEquals(List.of(CATEGORY, AgentFixtureCategory.namePropertyName), List.of(name.getDocument(), name.getAttribute())),
					() -> assertFalse(xml.contains(FARES), "the text is an input, never written: " + xml),
					() -> assertFalse(xml.contains("{answer:"), xml),
					() -> assertFalse(UUID.matcher(xml).find(), xml));
	}

	/**
	 * The SAIL path's decision says the find can pick a record other than the one the list showed first, naming the
	 * document and the text, and rests on the query and the open.
	 */
	@Test
	void aScriptsKeyFinderIsADecisionNamingTheDocumentAndTheText() {
		DraftDecision decision = keyFinder(TaskDraftBuilder.build(c, null, SCRIPTED, scripted(FARES)));
		String message = decision.message();

		assertAll(() -> assertTrue(message.contains("'" + FARES + "'"), message),
					() -> assertTrue(message.contains("the draft finds the AgentFixtureCategory whose business key, name, contains that text"), message),
					() -> assertTrue(message.contains("It can find a record other than the one the list showed first"), message),
					() -> assertTrue(message.contains("a run asks which"), message),
					() -> assertEquals(List.of(Integer.valueOf(1), Integer.valueOf(2)), decision.calls()));
	}

	/** The SAIL path's draft validates as a saved task, with no problem. */
	@Test
	void aScriptsDraftValidatesAsASavedTask() {
		TaskDraft draft = TaskDraftBuilder.build(c, null, SCRIPTED, scripted(FARES));
		TaskMetaData task = XMLMetaData.unmarshalTaskString(draft.xml());

		assertEquals(List.of(), TaskValidator.validate(c, c.getModule(KITCHEN_SINK), task, TaskStore.saved), draft::xml);
	}

	/**
	 * The session path: alice's agent lists the categories, where two rows show the same values, opens the first,
	 * changes its tax rate and saves. Nothing singles its row out, so {@code draftTask} finds it by the business key the
	 * row showed, equal to it, an input; its decision names the document and the text; the draft holds no bizId and
	 * validates as a saved task.
	 */
	@Test
	void aSessionsRowNoColumnSinglesOutIsFoundByItsBusinessKey() {
		twoFares();
		Map<String, Object> draft = rateByHand();
		String xml = DraftSessions.xml(draft);
		List<String> decisions = DraftSessions.decisions(draft, "keyFinder");
		TaskMetaData task = DraftSessions.task(draft);
		String decision = decisions.isEmpty() ? "" : decisions.get(0);

		assertAll(() -> assertTrue(xml.contains("<where column=\"name\" op=\"equals\" expression=\"{el:name}\"/>"), xml),
					() -> assertEquals(List.of(), DraftSessions.unresolved(draft)),
					() -> assertEquals(1, decisions.size(), draft::toString),
					() -> assertTrue(decision.contains("'" + FARES + "'"), decisions::toString),
					() -> assertTrue(decision.contains("whose business key, name, is that text"), decisions::toString),
					() -> assertTrue(decision.contains("It can find a record other than the one the list showed first"), decisions::toString),
					() -> assertFalse(UUID.matcher(xml).find(), xml),
					() -> assertEquals(List.of(), TaskValidator.validate(c, c.getModule(KITCHEN_SINK), task, TaskStore.saved), xml));
	}

	/**
	 * Run on H2 with a text one category's name contains, the script's draft, saved by alice's agent, opens that
	 * category and saves the new rate; the other category is left as it was.
	 */
	@Test
	void aRunOpensTheRecordTheListShowedWhenTheTextIsUnique() {
		AgentFixtureCategory fares = category(FARES);
		AgentFixtureCategory meals = category("Meals");
		String key = save(TaskDraftBuilder.build(c, null, SCRIPTED, scripted(FARES)).xml());

		Map<String, Object> previewed = result(alice.call(AgentToolNames.RUN_TASK, run(key, FARES)));
		Map<String, Object> done = result(alice.call(AgentToolNames.END_TASK, Map.of(AgentToolNames.RUN_KEY, previewed.get(AgentToolNames.RUN_KEY),
																					AgentToolNames.COMMIT_KEY, Boolean.TRUE)));

		assertAll(() -> assertEquals(AgentToolNames.DONE_STATUS, done.get(AgentToolNames.STATUS_KEY), done::toString),
					() -> assertEquals(0, RATE.compareTo(rate(fares)), "the category whose name contains the text"),
					() -> assertEquals(0, new BigDecimal("0.10000").compareTo(rate(meals)), "no other category"));
	}

	/**
	 * Run on H2 with a text two categories' names contain, the script's draft waits for a person to choose which, with
	 * both as the choices, and changes neither.
	 */
	@Test
	void aRunWaitsForAChoiceWhenTheTextIsNotUnique() {
		AgentFixtureCategory fares = category(FARES);
		AgentFixtureCategory overseas = category("Fares overseas");
		String key = save(TaskDraftBuilder.build(c, null, SCRIPTED, scripted(FARES)).xml());

		AgentAnswer asked = alice.call(AgentToolNames.RUN_TASK, run(key, FARES));
		AgentQuestion question = asked.question();

		assertAll(() -> assertEquals(AgentAnswer.QUESTION_PENDING, asked.code(), asked::toString),
					() -> assertNotNull(question, asked::toString),
					() -> assertEquals(List.of(fares.getBizId(), overseas.getBizId()).stream().sorted().toList(),
										Objects.requireNonNull(question).options().stream().map(AgentQuestion.Option::code).sorted().toList()),
					() -> assertEquals(0, new BigDecimal("0.10000").compareTo(rate(fares)), "nothing saved"),
					() -> assertEquals(0, new BigDecimal("0.10000").compareTo(rate(overseas)), "nothing saved"));
	}

	/**
	 * Run on H2, the session's draft, saved by alice's agent, waits for a choice between the two categories whose rows
	 * the session could not tell apart.
	 */
	@Test
	void aSessionsDraftWaitsForAChoiceBetweenTheRowsItCouldNotTellApart() {
		List<AgentFixtureCategory> fares = twoFares();
		String key = save(DraftSessions.xml(rateByHand()));

		AgentAnswer asked = alice.call(AgentToolNames.RUN_TASK, run(key, FARES));
		AgentQuestion question = asked.question();

		assertAll(() -> assertEquals(AgentAnswer.QUESTION_PENDING, asked.code(), asked::toString),
					() -> assertEquals(fares.stream().map(Bean::getBizId).sorted().toList(),
										Objects.requireNonNull(question, asked::toString).options().stream().map(AgentQuestion.Option::code).sorted().toList()));
	}

	/**
	 * A business key a find cannot search leaves the open unresolved, saying why: one made by code, one that is not one
	 * attribute, one in no filterable column of the list, a row that shows no text of it, a document that does not
	 * resolve, and a query the module does not have.
	 */
	@Test
	void aKeyAFindCannotSearchLeavesTheOpenUnresolvedSayingWhy() {
		Map<String, Object> claims = map(AgentToolNames.MODULE_KEY, KITCHEN_SINK, AgentToolNames.DOCUMENT_KEY, AgentFixture.DOCUMENT_NAME);
		Map<String, Object> actions = map(AgentToolNames.MODULE_KEY, KITCHEN_SINK, AgentToolNames.DOCUMENT_KEY, ActionsFixture.DOCUMENT_NAME);
		Map<String, Object> associations = map(AgentToolNames.MODULE_KEY, AllAttributesPersistent.MODULE_NAME, AgentToolNames.QUERY_KEY, "qAssociations");
		Map<String, Object> categories = map(AgentToolNames.MODULE_KEY, KITCHEN_SINK, AgentToolNames.DOCUMENT_KEY, CATEGORY);
		Map<String, Object> none = map(AgentToolNames.MODULE_KEY, KITCHEN_SINK, AgentToolNames.DOCUMENT_KEY, "NoSuchDocument");
		Map<String, Object> noQuery = map(AgentToolNames.MODULE_KEY, KITCHEN_SINK, AgentToolNames.DOCUMENT_KEY, CATEGORY, AgentToolNames.QUERY_KEY, "qNoSuch");
		TaskDraft draft = TaskDraftBuilder.build(c, null, null, List.of(query(1, claims, row("a", "kind", "travel"), row("b", "kind", "travel")),
																		open(2, "c-code", AgentFixture.DOCUMENT_NAME, "a", Map.of()),
																		query(3, actions, row("c", "outcome", "x"), row("d", "outcome", "x")),
																		open(4, "c-literal", ActionsFixture.DOCUMENT_NAME, "c", Map.of()),
																		query(5, associations),
																		open(6, "c-column", AllAttributesPersistent.MODULE_NAME, AllAttributesPersistent.DOCUMENT_NAME, DraftCall.answerOf(5),
																				shown("x")),
																		query(7, categories),
																		open(8, "c-shown", CATEGORY, DraftCall.answerOf(7), Map.of()),
																		query(9, categories, row("e", "kind", "Travel"), row("f", "kind", "Travel")),
																		open(10, "c-cell", CATEGORY, "e", Map.of()),
																		query(11, none, row("g", "name", "x"), row("h", "name", "x")),
																		open(12, "c-none", CATEGORY, "g", Map.of()),
																		query(13, noQuery, row("i", "name", "x"), row("j", "name", "x")),
																		open(14, "c-query", CATEGORY, "i", Map.of())));
		List<String> reasons = draft.unresolved().stream().map(DraftUnresolved::reason).toList();
		String chosen = "The record opened was chosen from rows the draft cannot find again: ";

		assertAll(() -> assertEquals(7, reasons.size(), reasons::toString),
					() -> assertTrue(reasons.get(0).startsWith(chosen + "AgentFixture's business key is made by code, so no column of AgentFixture holds it"),
										reasons::toString),
					() -> assertTrue(reasons.get(1).startsWith(chosen + "ActionsFixture's business key, Actions Fixture, is not one attribute"), reasons::toString),
					() -> assertTrue(reasons.get(2).startsWith(chosen + "qAssociations has no column of AllAttributesPersistent's business key, text, that an " +
																"agent may see and a find can filter by"),
										reasons::toString),
					() -> assertTrue(reasons.get(3).startsWith(chosen + "nothing shows the text of the row's name"), reasons::toString),
					() -> assertTrue(reasons.get(4).startsWith(chosen + "nothing shows the text of the row's name"), reasons::toString),
					() -> assertTrue(reasons.get(5).startsWith(chosen + "NoSuchDocument does not resolve ("), reasons::toString),
					() -> assertTrue(reasons.get(6).startsWith(chosen + "qNoSuch is not a query of kitchensink, so its business key cannot be searched"),
										reasons::toString),
					() -> assertTrue(draft.decisions().stream().noneMatch(decision -> "keyFinder".equals(decision.code())), draft.decisions()::toString));
	}

	/**
	 * A text that holds personal data (the category's name made {@code personal} for the test only) is not repeated in
	 * the decision, and its input is marked personal.
	 */
	@Test
	void aPersonalTextIsNotRepeatedInTheDecision() {
		AbstractAttribute name = (AbstractAttribute) Objects.requireNonNull(c.getModule(KITCHEN_SINK).getDocument(c, CATEGORY)
																				.getAttribute(AgentFixtureCategory.namePropertyName));
		Sensitivity was = name.getSensitivity();
		TaskDraftBuilder.Built built;
		try {
			name.setSensitivity(Sensitivity.personal);
			built = TaskDraftBuilder.draft(c, null, SCRIPTED, scripted(FARES));
		}
		finally {
			name.setSensitivity(was);
		}
		String message = keyFinder(built.draft()).message();
		Set<String> personal = built.personal();

		assertAll(() -> assertFalse(message.contains(FARES), message),
					() -> assertTrue(message.contains("a text that holds personal data"), message),
					() -> assertTrue(personal.contains("name"), personal::toString));
	}

	/**
	 * A business key that is one attribute of a type other than text (the category's key made its kind, an enumeration,
	 * for the test only) cannot be searched for the text that chose the row, by a script's {@code contains} or a session's
	 * {@code equals}: both paths leave the open unresolved, saying the key is not a text, and write no key find.
	 */
	@Test
	void aKeyThatIsNotATextLeavesTheOpenUnresolvedOnBothPaths() {
		DocumentImpl category = (DocumentImpl) c.getModule(KITCHEN_SINK).getDocument(c, CATEGORY);
		String was = category.getBizKeyExpression();
		Map<String, Object> categories = map(AgentToolNames.MODULE_KEY, KITCHEN_SINK, AgentToolNames.DOCUMENT_KEY, CATEGORY);
		TaskDraft scripted;
		TaskDraft session;
		try {
			category.setBizKeyExpression("{" + AgentFixtureCategory.kindPropertyName + "}");
			scripted = TaskDraftBuilder.build(c, null, SCRIPTED, scripted("Travel"));
			session = TaskDraftBuilder.build(c, null, SCRIPTED, List.of(query(1, categories, row("a", "kind", "Travel"), row("b", "kind", "Travel")),
																		open(2, "c-a", CATEGORY, "a", Map.of())));
		}
		finally {
			category.setBizKeyExpression(was);
		}
		String reason = "The record opened was chosen from rows the draft cannot find again: AgentFixtureCategory's business key, kind, is of " +
							"type enumeration, not a text, so a find cannot search it for the text that chose the row";
		List<String> scriptedReasons = scripted.unresolved().stream().map(DraftUnresolved::reason).toList();
		List<String> sessionReasons = session.unresolved().stream().map(DraftUnresolved::reason).toList();

		assertAll(() -> assertEquals(1, scriptedReasons.size(), scriptedReasons::toString),
					() -> assertTrue(scriptedReasons.stream().allMatch(why -> why.startsWith(reason)), scriptedReasons::toString),
					() -> assertEquals(1, sessionReasons.size(), sessionReasons::toString),
					() -> assertTrue(sessionReasons.stream().allMatch(why -> why.startsWith(reason)), sessionReasons::toString),
					() -> assertTrue(scripted.decisions().stream().noneMatch(decision -> "keyFinder".equals(decision.code())), scripted.decisions()::toString),
					() -> assertTrue(session.decisions().stream().noneMatch(decision -> "keyFinder".equals(decision.code())), session.decisions()::toString));
	}

	/**
	 * A business key the document marks {@code personal} (the category's bizKey made so for the test only, its name
	 * attribute left as it is) is not repeated in the decision, and its input is marked personal.
	 */
	@Test
	void aPersonalBusinessKeyIsNotRepeatedInTheDecision() {
		DocumentImpl category = (DocumentImpl) c.getModule(KITCHEN_SINK).getDocument(c, CATEGORY);
		Sensitivity was = category.getBizKeySensitity();
		TaskDraftBuilder.Built built;
		try {
			category.setBizKeySensitity(Sensitivity.personal);
			built = TaskDraftBuilder.draft(c, null, SCRIPTED, scripted(FARES));
		}
		finally {
			category.setBizKeySensitity(was);
		}
		String message = keyFinder(built.draft()).message();
		Set<String> personal = built.personal();

		assertAll(() -> assertFalse(message.contains(FARES), message),
					() -> assertTrue(message.contains("a text that holds personal data"), message),
					() -> assertTrue(personal.contains("name"), personal::toString));
	}

	/**
	 * Returns a script's steps (S8's shape, unanswered): the categories listed with no filter, the row containing a text
	 * opened ({@code shown} under {@code bizId}), its tax rate set and saved.
	 */
	private static List<DraftStep> scripted(String text) {
		List<DraftStep> result = new ArrayList<>();
		result.add(query(1, map(AgentToolNames.MODULE_KEY, KITCHEN_SINK, AgentToolNames.DOCUMENT_KEY, CATEGORY, AgentToolNames.START_KEY, Integer.valueOf(0))));
		result.add(open(2, "c-category", CATEGORY, DraftCall.answerOf(1), shown(text)));
		result.add(call(3, "c-category", AgentToolNames.SET, map(AgentToolNames.BINDING_KEY, AgentFixtureCategory.taxRatePropertyName, AgentToolNames.VALUE_KEY, RATE)));
		result.add(call(4, "c-category", AgentToolNames.SAVE, map()));
		return result;
	}

	/**
	 * Has alice's agent list the categories, open the first row, set its tax rate and save, and returns its draft.
	 */
	private Map<String, Object> rateByHand() {
		Map<String, Object> listed = result(alice.call(AgentToolNames.QUERY, map(AgentToolNames.MODULE_KEY, KITCHEN_SINK, AgentToolNames.DOCUMENT_KEY, CATEGORY)));
		String first = (String) AgentFixtures.list(listed, AgentToolNames.ROWS_KEY).get(0).get(Bean.DOCUMENT_ID);
		String conversation = c(ok(alice.call(AgentToolNames.OPEN, AgentConversationClient.open(KITCHEN_SINK, CATEGORY, first))));
		conversation = alice.setOk(conversation, AgentFixtureCategory.taxRatePropertyName, RATE);
		ok(alice.call(AgentToolNames.SAVE, args(conversation)));
		return DraftSessions.draft(alice, null);
	}

	/**
	 * Saves a draft's XML as alice's agent would, and returns the key to run it by.
	 */
	private String save(String xml) {
		ok(DraftSessions.saveTask(alice, xml));
		return StoredTaskCatalogue.SAVED_PREFIX + KITCHEN_SINK + '.' + XMLMetaData.unmarshalTaskString(xml).getName() + '@' + alice.principal().user().getId();
	}

	/** Returns a runTask's arguments: the task, its name text and the rate. */
	private static Map<String, Object> run(String key, String name) {
		Map<String, Object> inputs = new LinkedHashMap<>();
		inputs.put("name", name);
		inputs.put(AgentFixtureCategory.taxRatePropertyName, RATE);
		return Map.of(AgentToolNames.TASK_KEY, key, AgentToolNames.INPUTS_KEY, inputs);
	}

	/** Makes two categories with the same values, both named Fares, and returns them. */
	private static List<AgentFixtureCategory> twoFares() {
		return List.of(category(FARES), category(FARES));
	}

	/** Makes a travel category with a tax rate of 10 percent. */
	private static AgentFixtureCategory category(String name) {
		return AgentFixtures.category(name, AgentFixtureCategory.Kind.travel, true, true);
	}

	/** Returns a category's tax rate as saved. */
	private static BigDecimal rate(AgentFixtureCategory category) {
		Persistence persistence = CORE.getPersistence();
		persistence.evictAllCached();
		AgentFixtureCategory saved = Objects.requireNonNull(persistence.retrieve(AgentFixtureCategory.MODULE_NAME, CATEGORY, category.getBizId()));
		return Objects.requireNonNull(saved.getTaxRate()).bigDecimalValue();
	}

	/** Asserts a call answered a result, and returns it. */
	private static Map<String, Object> result(AgentAnswer answer) {
		String code = answer.code();
		assertNull(code, () -> code + ": " + answer.message() + ' ' + answer.detail());
		return Objects.requireNonNull(answer.result());
	}

	/** Returns a draft's one keyFinder decision. */
	private static DraftDecision keyFinder(TaskDraft draft) {
		List<DraftDecision> decisions = draft.decisions().stream().filter(decision -> "keyFinder".equals(decision.code())).toList();
		assertEquals(1, decisions.size(), decisions::toString);
		return decisions.get(0);
	}

	/** Returns a task's input of a name, which it must have. */
	private static TaskInput input(TaskMetaData task, String name) {
		return task.getInputs().stream().filter(input -> name.equals(input.getName())).findFirst().orElseThrow(() -> new AssertionError(name));
	}

	/** Makes a query call, answered with the rows given (the session's shape), or not answered with none. */
	@SafeVarargs
	private static DraftCall query(int sequence, Map<String, Object> arguments, Map<String, Object>... rows) {
		return new DraftCall(sequence, rows.length > 0, null, null, null, null, AgentToolNames.QUERY, arguments, null, false, null, Map.of(), Map.of(),
								List.of(rows));
	}

	/** Makes an unanswered open of a record of a kitchen sink document, with the text that chose it. */
	private static DraftCall open(int sequence, String conversation, String document, Object bizId, Map<String, String> shown) {
		return open(sequence, conversation, KITCHEN_SINK, document, bizId, shown);
	}

	/** Makes an unanswered open of a record of a module's document, with the text that chose it. */
	private static DraftCall open(int sequence, String conversation, String module, String document, Object bizId, Map<String, String> shown) {
		return new DraftCall(sequence, false, conversation, null, module, document, AgentToolNames.OPEN,
								map(AgentToolNames.MODULE_KEY, module, AgentToolNames.DOCUMENT_KEY, document, Bean.DOCUMENT_ID, bizId),
								null, false, null, Map.of(), shown, List.of());
	}

	/** Makes an unanswered call in a category's conversation. */
	private static DraftCall call(int sequence, String conversation, String tool, Map<String, Object> arguments) {
		Map<String, Object> withC = new LinkedHashMap<>(arguments);
		withC.put(AgentToolNames.CONVERSATION_KEY, conversation);
		return new DraftCall(sequence, false, conversation, null, KITCHEN_SINK, CATEGORY, tool, withC, null, false, null, Map.of(), Map.of(), List.of());
	}

	/** Returns the text that chose a list's row, as the converter shows it on the open. */
	private static Map<String, String> shown(String text) {
		return Map.of(Bean.DOCUMENT_ID, text);
	}

	/** Makes a query's row: its bizId and cells. */
	private static Map<String, Object> row(String bizId, Object... nameValues) {
		return map(Bean.DOCUMENT_ID, bizId, AgentToolNames.VALUES_KEY, map(nameValues));
	}

	/** Makes a map of names and values, in order. */
	private static Map<String, Object> map(Object... nameValues) {
		Map<String, Object> result = new LinkedHashMap<>();
		for (int i = 0; i < nameValues.length; i += 2) {
			result.put((String) nameValues[i], nameValues[i + 1]);
		}
		return result;
	}
}
