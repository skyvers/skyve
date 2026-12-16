package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.skyve.impl.web.service.agent.AgentConversationClient.AGENT_USER;
import static org.skyve.impl.web.service.agent.AgentConversationClient.args;
import static org.skyve.impl.web.service.agent.AgentConversationClient.c;
import static org.skyve.impl.web.service.agent.AgentConversationClient.ok;
import static org.skyve.impl.web.service.agent.AgentFixtures.DEV;
import static org.skyve.impl.web.service.agent.AgentFixtures.agentUser;

import java.lang.reflect.Method;
import java.math.BigDecimal;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.TreeMap;
import java.util.TreeSet;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.impl.metadata.repository.task.TaskConfirm;
import org.skyve.impl.metadata.repository.task.TaskEffect;
import org.skyve.impl.metadata.repository.task.TaskInput;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.metadata.repository.task.TaskOutput;
import org.skyve.impl.metadata.repository.task.TaskStore;
import org.skyve.impl.metadata.repository.task.TaskValidator;
import org.skyve.impl.metadata.task.TaskForEachStatement;
import org.skyve.impl.metadata.task.TaskStatement;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;

import modules.kitchensink.domain.AgentFixture;
import modules.kitchensink.domain.AgentFixtureCategory;
import modules.kitchensink.domain.AgentGridFixture;
import modules.test.AbstractSkyveTest;

/**
 * Checklist item 3 of 3c: the prototype's three hand-written tasks ({@code agent-mcp/workflows}:
 * {@code UploadExpenseClaim}, {@code FillTimesheet}, {@code InvoiceUninvoicedTime}) compared with the drafts of
 * sessions that do what they do, every difference named in a table with its reason ("Name every difference").
 *
 * <p>None of their documents is in the Skyve tree (they are Biz Hub Apps': {@code cashbook.ExpenseClaim},
 * {@code time.WeeklyTimesheet}, {@code invoice.Invoice}), so each is compared on the kitchen-sink fixture that stands
 * in for it, with the hand-written task re-expressed on that fixture:
 * <ul>
 * <li>{@code UploadExpenseClaim}: {@code kitchensink.AgentFixture}, which is modelled on the Apps expense claim (a
 * kind, a category lookup, an amount whose tax the view works out, Approve for Submit), and whose hand-written task is
 * {@code MakeClaim}. The receipt's upload has no stand-in: no persistent kitchen-sink claim has a file field (a
 * {@code attach} drafts as a content input, which {@code TaskDraftBuilderH2Test} and the content fixture cover).</li>
 * <li>{@code FillTimesheet}: {@code kitchensink.AgentGridFixture}'s Rows, a data grid that zooms into a row as the
 * week's day grid does. Its rows are added, as the fixture has no rows to begin with, where the prototype zooms into
 * the week's existing day rows; and a row has a name and an amount where a day line has a task or work code and
 * times.</li>
 * <li>{@code InvoiceUninvoicedTime}: {@code kitchensink.AgentFixture} again: its category lookup stands for the
 * customer lookup, its kind for the agreement combo, its reference for the subject, and Flagged, whose change handler
 * runs the server action Mark Reviewed, for Load Time (an agent is not offered Mark Reviewed itself, which is not in
 * the action panel). The prototype's date window and Create Time have no stand-in field or
 * second action.</li>
 * </ul>
 * Each test asserts that the differences found are exactly its table's, so a new difference, or a named one gone,
 * fails it; each prototype is its own test.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class AgentDraftPrototypesH2Test extends AbstractSkyveTest {
	/** Why a draft has no outputs: R5 offers them only as decisions. */
	private static final String OUTPUTS_ARE_DECISIONS = "a draft offers what the application worked out as output decisions, never as outputs, as only " +
														"the agent and the person know which a caller wants";
	/** Why a draft has no if: a session took one branch. */
	private static final String ONE_BRANCH = "a session takes one branch of a choice the hand-written task leaves to its caller, so the draft " +
												"has its steps and no <if>";
	/** Why a draft has no discard: the session kept what it made. */
	private static final String NO_DISCARD = "the hand-written task deletes what it made when asked (discard); the session kept it, so the draft " +
												"neither deletes nor needs confirm=\"human\" for it";

	private boolean originalAccessControl;
	private boolean addedAgentRole;
	private AgentConversationClient client;

	/**
	 * Lets the customer's users use agents, switches access control off, makes an agent and the Fares category.
	 */
	@BeforeEach
	void agentSession() {
		originalAccessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = false;
		addedAgentRole = AgentConversationClient.allowAgents(c);
		client = new AgentConversationClient(u, agentUser(AGENT_USER, DEV));
		AgentFixtures.category("Fares", AgentFixtureCategory.Kind.travel, true, true);
	}

	/**
	 * Forgets every log and run a test left, then restores access control, the customer's agent roles and the test
	 * user on the persistence.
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
	 * {@code UploadExpenseClaim}, on {@code AgentFixture}: a claim made by hand, saved and approved (its confirmation
	 * text confirmed), against {@code MakeClaim}.
	 */
	@Test
	void uploadExpenseClaimDiffersOnlyAsNamed() throws Exception {
		Map<String, Object> saved = DraftSessions.claimByHand(client, "Fares");
		String conversation = c(ok(client.call(AgentToolNames.ACTION, args(c(saved), AgentToolNames.NAME_KEY, "Approve", AgentToolNames.CONFIRMED_KEY, Boolean.TRUE))));
		AgentConversationClient.ok(client.call(AgentToolNames.OK, args(conversation)));
		TaskMetaData draft = DraftSessions.task(DraftSessions.draft(client, null));

		Map<String, String> known = new TreeMap<>();
		known.put("confirm: none -> human", "the hand-written file task confirms Approve's text itself (confirmed=\"true\"); a saved task may not " +
												"(P18), so the draft is confirmed human and the person confirms each run");
		known.put("output only hand-written: tax", OUTPUTS_ARE_DECISIONS);
		known.put("step only hand-written: get@amountTax", "the get that feeds the output: " + OUTPUTS_ARE_DECISIONS);
		known.put("onFailure only hand-written", "a draft adds no onFailure (an onFailure decision says what a failed run leaves); the hand-written " +
													"task cancels the claim");
		assertDifferences(known, TaskFixtures.file("MakeClaim"), draft);
	}

	/**
	 * {@code FillTimesheet}, on {@code AgentGridFixture}'s Rows: a fixture named, three rows added (each zoomed into,
	 * filled and zoomed out of), saved.
	 */
	@Test
	void fillTimesheetDiffersOnlyAsNamed() {
		String conversation = client.conversation(AgentGridFixture.DOCUMENT_NAME);
		conversation = client.setOk(conversation, AgentGridFixture.namePropertyName, "Week 46");
		List<String> days = List.of("Mon", "Tue", "Wed");
		for (int i = 0; i < days.size(); i++) {
			conversation = c(ok(client.call(AgentToolNames.ADD, args(conversation, AgentToolNames.BINDING_KEY, AgentGridFixture.rowsPropertyName))));
			conversation = client.setOk(conversation, "name", days.get(i));
			conversation = client.setOk(conversation, "amount", new BigDecimal(i + ".25"));
			conversation = c(ok(client.call(AgentToolNames.ZOOM_OUT, args(conversation))));
		}
		ok(client.call(AgentToolNames.SAVE, args(conversation)));
		TaskMetaData draft = DraftSessions.task(DraftSessions.draft(client, null));

		Map<String, String> known = new TreeMap<>();
		known.put("confirm: human -> preview", NO_DISCARD + "; its one save is last, so a run previews what it saves");
		known.put("effect: deletes -> creates", NO_DISCARD);
		known.put("input only hand-written: discard", NO_DISCARD);
		known.put("input only hand-written: gridName", "the draft names an input after the attribute it sets (name); the hand-written task chose another name");
		known.put("input only drafted: name", "the same input as gridName, named after its attribute");
		known.put("input only hand-written: entries", "the draft names a collection input after the collection it fills (rows)");
		known.put("input only drafted: rows", "the same collection input as entries, named after its collection");
		known.put("output only hand-written: added", OUTPUTS_ARE_DECISIONS);
		known.put("step only hand-written: get@addCount", "the get that feeds the output: " + OUTPUTS_ARE_DECISIONS);
		known.put("step only hand-written: if", ONE_BRANCH + " (discard)");
		assertDifferences(known, fileTask(FILL_ROWS), draft);
	}

	/**
	 * {@code InvoiceUninvoicedTime}, on {@code AgentFixture}: a claim of a kind and a category found by name, with a
	 * reference, flagged (its change handler runs Mark Reviewed, as Load Time; an agent is not offered the action
	 * itself), saved.
	 */
	@Test
	void invoiceUninvoicedTimeDiffersOnlyAsNamed() {
		String conversation = client.conversation(AgentFixture.DOCUMENT_NAME);
		conversation = client.setOk(conversation, AgentFixture.kindPropertyName, DraftSessions.TRAVEL);
		Map<String, Object> found = ok(client.call(AgentToolNames.FIND, args(conversation, AgentToolNames.BINDING_KEY, AgentFixture.categoryPropertyName,
																				AgentToolNames.TEXT_KEY, "Fares")));
		conversation = client.setOk(conversation, AgentFixture.categoryPropertyName, AgentFixtures.list(found, AgentToolNames.ROWS_KEY).get(0).get("bizId"));
		conversation = client.setOk(conversation, AgentFixture.referencePropertyName, "INV-1");
		conversation = client.setOk(conversation, AgentFixture.flaggedPropertyName, Boolean.TRUE);
		ok(client.call(AgentToolNames.SAVE, args(conversation)));
		TaskMetaData draft = DraftSessions.task(DraftSessions.draft(client, null));

		Map<String, String> known = new TreeMap<>();
		known.put("confirm: human -> preview", NO_DISCARD + "; its one save is last, so a run previews what it saves");
		known.put("effect: deletes -> creates", NO_DISCARD);
		known.put("input only drafted: flagged", "the session flagged the claim itself, a value it set, so the draft makes it an input; the " +
													"hand-written task always flags it");
		known.put("input only hand-written: discard", NO_DISCARD);
		known.put("input only hand-written: customer", "the draft names a lookup's text input after the lookup (category)");
		known.put("input only drafted: category", "the same text input as customer, named after its lookup");
		known.put("input only hand-written: agreement", "the draft names an input after the attribute it sets (kind)");
		known.put("input only drafted: kind", "the same input as agreement, named after its attribute");
		known.put("input only hand-written: subject", "the draft names an input after the attribute it sets (reference)");
		known.put("input only drafted: reference", "the same input as subject, named after its attribute");
		known.put("output only hand-written: hoursLoaded", OUTPUTS_ARE_DECISIONS);
		known.put("step only hand-written: get@reviewedCount", "the get that feeds the output: " + OUTPUTS_ARE_DECISIONS);
		known.put("step only hand-written: if", ONE_BRANCH + " (a subject given, and discard)");
		known.put("step only drafted: set@reference", "the session gave a subject, so the draft sets it, outside an <if>");
		assertDifferences(known, fileTask(REVIEW_CLAIM), draft);
	}

	// the hand-written tasks re-expressed on the stand-ins

	/** {@code FillTimesheet} on {@code AgentGridFixture}'s Rows. */
	private static final String FILL_ROWS = """
			<task xmlns="http://www.skyve.org/xml/task" name="FillAgentGridRows" effect="deletes" confirm="human">
				<description>Names a new agent grid fixture, adds a row for each entry, saves it and answers how many rows were added; with discard it deletes it again.</description>
				<inputs>
					<input name="gridName" document="AgentGridFixture" attribute="name" required="true"/>
					<input name="discard" type="bool"/>
					<input name="entries" document="AgentGridFixture" attribute="rows" max="20">
						<input name="name" attribute="name"/>
						<input name="amount" attribute="amount"/>
					</input>
				</inputs>
				<outputs>
					<output name="added" document="AgentGridFixture" attribute="addCount"/>
				</outputs>
				<steps>
					<new document="AgentGridFixture"/>
					<set binding="name" expression="{el:gridName}"/>
					<forEach input="entries" var="entry" max="20">
						<add binding="rows" variable="row"/>
						<set binding="name" expression="{el:entry.name}"/>
						<set binding="amount" expression="{el:entry.amount}"/>
						<zoomOut/>
					</forEach>
					<save/>
					<get binding="addCount" variable="added"/>
					<if condition="{el:discard}">
						<then>
							<delete/>
						</then>
						<else>
							<ok/>
						</else>
					</if>
				</steps>
			</task>
			""";

	/** {@code InvoiceUninvoicedTime} on {@code AgentFixture}. */
	private static final String REVIEW_CLAIM = """
			<task xmlns="http://www.skyve.org/xml/task" name="ReviewAgentFixtureClaim" effect="deletes" confirm="human">
				<description>Makes a claim of a kind in a category found by its name, with a subject, flags it (which marks it reviewed), saves it and answers its review count; with discard it deletes it again.</description>
				<inputs>
					<input name="customer" type="text" required="true"/>
					<input name="agreement" document="AgentFixture" attribute="kind" required="true"/>
					<input name="subject" document="AgentFixture" attribute="reference"/>
					<input name="discard" type="bool"/>
				</inputs>
				<outputs>
					<output name="hoursLoaded" document="AgentFixture" attribute="reviewedCount"/>
				</outputs>
				<steps>
					<new document="AgentFixture"/>
					<set binding="kind" expression="{el:agreement}"/>
					<find binding="category" search="{el:customer}" variable="categoryId"/>
					<set binding="category" expression="{el:categoryId}"/>
					<if condition="{el:not empty subject}">
						<then>
							<set binding="reference" expression="{el:subject}"/>
						</then>
					</if>
					<set binding="flagged" expression="{el:true}"/>
					<get binding="reviewedCount" variable="hoursLoaded"/>
					<save/>
					<if condition="{el:discard}">
						<then>
							<delete/>
						</then>
						<else>
							<ok/>
						</else>
					</if>
				</steps>
			</task>
			""";

	// comparison

	/**
	 * Reads a hand-written task and asserts it is a valid file task of the kitchen sink, so that the comparison is with a
	 * task that runs.
	 */
	private TaskMetaData fileTask(String xml) {
		TaskMetaData result = org.skyve.impl.util.XMLMetaData.unmarshalTaskString(xml);
		assertEquals(List.of(), TaskValidator.validate(c, c.getModule(AgentConversationClient.KITCHEN_SINK), result, TaskStore.file), result.getName());
		return result;
	}

	/** Asserts the differences between a hand-written task and a draft are exactly the named ones. */
	private static void assertDifferences(Map<String, String> known, TaskMetaData handWritten, TaskMetaData draft) {
		Set<String> found = differences(handWritten, draft);
		assertAll(() -> assertEquals(known.keySet(), found, "differences found: " + found),
					() -> assertEquals(List.of(), known.values().stream().filter(String::isBlank).toList(), "every difference has its reason"));
	}

	/**
	 * Finds the differences between a hand-written task and a draft: how each is confirmed, its effect, the inputs and
	 * outputs of each by name, the type and binding of each input both have, whether each has an {@code onFailure}, the
	 * statements of each by element and the binding, name or task it names (a {@code forEach}'s own, prefixed), counted,
	 * and the order of the statements both have.
	 */
	static Set<String> differences(TaskMetaData handWritten, TaskMetaData draft) {
		Set<String> result = new TreeSet<>();
		TaskConfirm handConfirm = handWritten.getConfirm();
		TaskConfirm draftConfirm = draft.getConfirm();
		if (handConfirm != draftConfirm) {
			result.add("confirm: " + handConfirm + " -> " + draftConfirm);
		}
		TaskEffect handEffect = handWritten.getEffect();
		TaskEffect draftEffect = draft.getEffect();
		if (handEffect != draftEffect) {
			result.add("effect: " + handEffect + " -> " + draftEffect);
		}
		List<TaskInput> handInputs = handWritten.getInputs();
		List<TaskInput> draftInputs = draft.getInputs();
		compare("input", handInputs.stream().map(TaskInput::getName).toList(), draftInputs.stream().map(TaskInput::getName).toList(), result);
		compare("output", handWritten.getOutputs().stream().map(TaskOutput::getName).toList(), draft.getOutputs().stream().map(TaskOutput::getName).toList(), result);
		inputShapes(handInputs, draftInputs, result);
		List<String> handSteps = signatures(Objects.requireNonNull(handWritten.getSteps()).getStatements(), "");
		List<String> draftSteps = signatures(Objects.requireNonNull(draft.getSteps()).getStatements(), "");
		compare("step", handSteps, draftSteps, result);
		List<String> handOrder = common(handSteps, draftSteps);
		List<String> draftOrder = common(draftSteps, handSteps);
		if (! handOrder.equals(draftOrder)) {
			result.add("step order: " + handOrder + " -> " + draftOrder);
		}
		boolean handOnFailure = (handWritten.getOnFailure() != null);
		if (handOnFailure != (draft.getOnFailure() != null)) {
			result.add(handOnFailure ? "onFailure only hand-written" : "onFailure only drafted");
		}
		return result;
	}

	/** Adds each input both tasks have whose type or binding differs. */
	private static void inputShapes(List<TaskInput> handWritten, List<TaskInput> draft, Set<String> result) {
		for (TaskInput hand : handWritten) {
			String name = hand.getName();
			for (TaskInput drafted : draft) {
				String handShape = shape(hand);
				String draftShape = shape(drafted);
				if (name.equals(drafted.getName()) && (! handShape.equals(draftShape))) {
					result.add("input differs: " + name + " " + handShape + " -> " + draftShape);
				}
			}
		}
	}

	/** Returns an input's type and binding. */
	private static String shape(TaskInput input) {
		return input.getType() + ":" + input.getDocument() + "." + input.getAttribute();
	}

	/** Returns the items of one list that the other has too, counted, in the first list's order. */
	private static List<String> common(List<String> items, List<String> other) {
		List<String> pool = new ArrayList<>(other);
		List<String> result = new ArrayList<>();
		for (String item : items) {
			if (pool.remove(item)) {
				result.add(item);
			}
		}
		return result;
	}

	/** Adds what one list has and the other has not, counted. */
	private static void compare(String what, List<String> handWritten, List<String> draft, Set<String> result) {
		List<String> onlyHand = new ArrayList<>(handWritten);
		List<String> onlyDraft = new ArrayList<>(draft);
		for (String item : draft) {
			onlyHand.remove(item);
		}
		for (String item : handWritten) {
			onlyDraft.remove(item);
		}
		onlyHand.forEach(item -> result.add(what + " only hand-written: " + item));
		onlyDraft.forEach(item -> result.add(what + " only drafted: " + item));
	}

	/** Returns statements' signatures: the element, and the binding, name or task it names, a forEach's own prefixed. */
	private static List<String> signatures(List<TaskStatement> statements, String prefix) {
		List<String> result = new ArrayList<>();
		for (TaskStatement statement : statements) {
			String simple = statement.getClass().getSimpleName();
			String element = Character.toLowerCase(simple.charAt(4)) + simple.substring(5, simple.length() - "Statement".length());
			String named = named(statement);
			result.add(prefix + element + ((named == null) ? "" : '@' + named));
			if (statement instanceof TaskForEachStatement loop) {
				result.addAll(signatures(loop.getStatements(), prefix + "forEach/"));
			}
		}
		return result;
	}

	/** Returns the binding, name or task a statement names, if it has one. */
	private static String named(TaskStatement statement) {
		if (statement instanceof TaskForEachStatement) {
			return null;
		}
		for (String getter : List.of("getBinding", "getName", "getTask")) {
			try {
				Method method = statement.getClass().getMethod(getter);
				Object value = method.invoke(statement);
				if (value != null) {
					return value.toString();
				}
			}
			catch (@SuppressWarnings("unused") NoSuchMethodException e) {
				// not this one
			}
			catch (ReflectiveOperationException e) {
				throw new AssertionError(e);
			}
		}
		return null;
	}
}
