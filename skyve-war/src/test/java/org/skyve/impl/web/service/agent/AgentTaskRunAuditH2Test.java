package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.skyve.impl.web.service.agent.AgentConversationClient.AGENT_USER;
import static org.skyve.impl.web.service.agent.AgentConversationClient.args;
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
import java.util.regex.Pattern;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.agent.AgentAnswer;
import org.skyve.domain.Bean;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.repository.customer.InterceptorMetaDataImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.persistence.SQL;

import modules.admin.RDBMSAuditInterceptor;
import modules.kitchensink.domain.AgentFixture;
import modules.kitchensink.domain.AgentFixtureCategory;
import modules.test.AbstractSkyveTest;

/**
 * The audit of a task run that waits: every request that resumes a run (the agent's {@code answer}, and the commit
 * of a preview) carries the run's {@code taskRun} into {@code ADM_Audit} (fact 11), and a previewed run plus the
 * caller's edit in between audits as the same steps made by hand, apart from {@code taskRun} (fact 6).
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class AgentTaskRunAuditH2Test extends AbstractSkyveTest {
	private static final String KITCHEN_SINK = TaskFixtures.KITCHEN_SINK;
	private static final String FARES = "Fares";
	private static final BigDecimal AMOUNT = new BigDecimal("22.00");
	/** Where an audit row of {@link #audits(String)} holds its task run. */
	private static final int TASK_RUN_COLUMN = 5;
	/** A record's id, as Skyve makes them. */
	private static final Pattern ID = Pattern.compile("[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}");
	/** A date-time or timestamp as an audit's detail writes it. */
	private static final Pattern TIME = Pattern.compile("\\d{4}-\\d{2}-\\d{2}T\\d{2}:\\d{2}:\\d{2}(\\.\\d+)?Z?");

	private AgentConversationClient client;
	private boolean originalAccessControl;
	private boolean addedAgentRole;
	private InterceptorMetaDataImpl interceptor;

	/**
	 * Lets the customer's users use agents, switches access control off, makes a client for an agent of a user with
	 * the kitchen sink's role, and audits every change.
	 */
	@BeforeEach
	void agentSession() {
		originalAccessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = false;
		addedAgentRole = AgentConversationClient.allowAgents(c);
		client = new AgentConversationClient(u, agentUser(AGENT_USER, DEV));
		interceptor = new InterceptorMetaDataImpl();
		interceptor.setClassName(RDBMSAuditInterceptor.class.getName());
		((CustomerImpl) c).putInterceptor(interceptor);
	}

	/**
	 * Stops auditing, forgets every run a test left waiting, and restores access control, the customer's agent roles
	 * and the test user on the persistence.
	 */
	@AfterEach
	void restore() throws ReflectiveOperationException {
		removeInterceptor((CustomerImpl) c, interceptor);
		TaskRuns.forget(Long.MAX_VALUE);
		UtilImpl.ACCESS_CONTROL = originalAccessControl;
		AgentConversationClient.disallowAgents(c, addedAgentRole);
		AbstractPersistence.get().setUser(u);
	}

	/**
	 * A run resumed by the agent's {@code answer} audits with the run's {@code taskRun}: the claim's insert (before
	 * the ask) and its updates (the approval and ok, after it) all name the run.
	 */
	@Test
	void anAnswerResumedRequestAuditsTheRunsTaskRun() {
		category(FARES, AgentFixtureCategory.Kind.travel, true, true);

		AgentAnswer asked = run("AskApproval", Map.of("kind", "Travel", "category", FARES, "amount", AMOUNT));
		String run = (String) Objects.requireNonNull(asked.detail(), asked::toString).get(AgentToolNames.RUN_KEY);
		Map<String, Object> done = done(client.call(AgentToolNames.ANSWER,
													Map.of(AgentToolNames.ID_KEY, Objects.requireNonNull(asked.question()).id(), AgentToolNames.CODE_KEY, "approve")));
		List<List<String>> rows = audits(savedId(done));
		List<String> operations = rows.stream().map(row -> row.get(0)).toList();
		List<String> taskRuns = rows.stream().map(row -> row.get(TASK_RUN_COLUMN)).toList();

		assertAll(() -> assertEquals("I", operations.get(0), operations.toString()),
					() -> assertTrue(operations.contains("U"), "an update after the resume: " + operations),
					() -> assertEquals(Collections.nCopies(rows.size(), run + " kitchensink.AskApproval"), taskRuns));
	}

	/**
	 * A previewed claim, edited by the caller between the preview and the commit (its reference set through
	 * {@code set} on the claim's conversation), audits as the same steps made by hand (new, the kind, category and
	 * amount, the reference, ok): as many rows, each with the same operation, user, who acted and action, in the same
	 * order, and the same detail once ids and times are normalised. The run's rows, written by the {@code endTask}
	 * request, name the run; the hand-made ones none.
	 */
	@Test
	void aPreviewCommittedAfterAnEditAuditsAsTheSameStepsByHand() {
		String fares = category(FARES, AgentFixtureCategory.Kind.travel, true, true).getBizId();

		Map<String, Object> preview = done(run("PreviewClaim", Map.of("kind", "Travel", "category", FARES, "amount", AMOUNT, "gridName", "Audited")));
		String claimConversation = claimConversation(preview);
		ok(client.set(claimConversation, AgentFixture.referencePropertyName, "Edited"));
		Map<String, Object> committed = done(client.call(AgentToolNames.END_TASK,
															Map.of(AgentToolNames.RUN_KEY, preview.get(AgentToolNames.RUN_KEY), AgentToolNames.COMMIT_KEY, Boolean.TRUE)));
		String byTask = savedIdOf(committed, AgentFixture.DOCUMENT_NAME);
		String conversation = client.conversation(AgentFixture.DOCUMENT_NAME);
		conversation = client.setOk(conversation, AgentFixture.kindPropertyName, "Travel");
		conversation = client.setOk(conversation, AgentFixture.categoryPropertyName, fares);
		conversation = client.setOk(conversation, AgentFixture.amountPropertyName, AMOUNT);
		conversation = client.setOk(conversation, AgentFixture.referencePropertyName, "Edited");
		String byHand = AgentConversationClient.bizId(ok(client.call(AgentToolNames.OK, args(conversation))));

		List<List<String>> taskRows = audits(byTask);
		List<List<String>> handRows = audits(byHand);
		int taskSize = taskRows.size();
		List<String> taskRuns = new ArrayList<>(taskSize);
		int handSize = handRows.size();
		List<String> handRuns = new ArrayList<>(handSize);
		for (List<String> row : taskRows) {
			taskRuns.add(row.remove(TASK_RUN_COLUMN));
		}
		for (List<String> row : handRows) {
			handRuns.add(row.remove(TASK_RUN_COLUMN));
		}
		String taskRun = preview.get(AgentToolNames.RUN_KEY) + " kitchensink.PreviewClaim";

		assertAll(() -> assertFalse(taskRows.isEmpty(), "the previewed claim is audited"),
					() -> assertEquals(handRows, taskRows),
					() -> assertEquals(Collections.nCopies(taskSize, taskRun), taskRuns),
					() -> assertEquals(Collections.nCopies(handSize, "null"), handRuns));
	}

	/** Runs a task file of the kitchen sink through {@code runTask} as the client's agent. */
	private AgentAnswer run(String name, Map<String, Object> inputs) {
		Map<String, Object> arguments = new LinkedHashMap<>();
		arguments.put(AgentToolNames.TASK_KEY, KITCHEN_SINK + '.' + name);
		arguments.put(AgentToolNames.INPUTS_KEY, inputs);
		return client.call(AgentToolNames.RUN_TASK, arguments);
	}

	/** Returns the conversation of the claim among a preview's pending conversations. */
	@SuppressWarnings("unchecked")
	private static String claimConversation(Map<String, Object> preview) {
		for (Map<String, Object> pending : (List<Map<String, Object>>) Objects.requireNonNull(preview.get(AgentToolNames.PENDING_KEY))) {
			if (AgentFixture.DOCUMENT_NAME.equals(pending.get(AgentToolNames.DOCUMENT_KEY))) {
				return (String) pending.get(AgentToolNames.CONVERSATION_KEY);
			}
		}
		throw new AssertionError("No claim pending in " + preview);
	}

	/** Asserts a call answered a result, and returns it. */
	private static Map<String, Object> ok(AgentAnswer answer) {
		String code = answer.code();
		assertNull(code, () -> code + ": " + answer.message() + ' ' + answer.detail());
		return Objects.requireNonNull(answer.result());
	}

	/** Asserts a run answered a result (done or previewed), and returns it. */
	private static Map<String, Object> done(AgentAnswer answer) {
		return ok(answer);
	}

	/** Returns the bizId of the first record of a run's or an ok's {@code saved} list. */
	@SuppressWarnings("unchecked")
	private static String savedId(Map<String, Object> result) {
		return (String) ((List<Map<String, Object>>) Objects.requireNonNull(result.get(AgentToolNames.SAVED_KEY), result::toString)).get(0).get(Bean.DOCUMENT_ID);
	}

	/** Returns the bizId of the record of a document in a run's or an ok's {@code saved} list. */
	@SuppressWarnings("unchecked")
	private static String savedIdOf(Map<String, Object> result, String documentName) {
		for (Map<String, Object> saved : (List<Map<String, Object>>) Objects.requireNonNull(result.get(AgentToolNames.SAVED_KEY), result::toString)) {
			if (documentName.equals(saved.get(AgentToolNames.DOCUMENT_KEY))) {
				return (String) saved.get(Bean.DOCUMENT_ID);
			}
		}
		throw new AssertionError("No " + documentName + " saved in " + result);
	}

	/**
	 * Returns a record's audits, oldest first: each one's operation, user, who acted, action, whether it names a
	 * conversation, its task run (at {@link #TASK_RUN_COLUMN}) and its detail, whose ids and times are normalised.
	 */
	private static List<List<String>> audits(String bizId) {
		List<List<String>> result = new ArrayList<>();
		SQL sql = CORE.getPersistence().newSQL("select operation, userName, actedBy, actionName, conversationId, taskRun, auditDetail " +
												"from ADM_Audit where auditBizId = :bizId order by millis, operation");
		sql.putParameter("bizId", bizId, false);
		for (Object[] row : sql.tupleResults()) {
			List<String> values = new ArrayList<>(row.length);
			for (int i = 0; i < 4; i++) {
				values.add(String.valueOf(row[i]));
			}
			values.add(String.valueOf(row[4] != null));
			values.add(String.valueOf(row[5]));
			values.add(TIME.matcher(ID.matcher(String.valueOf(row[6])).replaceAll("{id}")).replaceAll("{time}"));
			result.add(values);
		}
		return result;
	}
}
