package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.skyve.impl.web.service.agent.AgentConversationClient.AGENT_USER;
import static org.skyve.impl.web.service.agent.AgentConversationClient.args;
import static org.skyve.impl.web.service.agent.AgentConversationClient.c;
import static org.skyve.impl.web.service.agent.AgentConversationClient.ok;
import static org.skyve.impl.web.service.agent.AgentConversationClient.open;
import static org.skyve.impl.web.service.agent.AgentConversationClient.value;
import static org.skyve.impl.web.service.agent.AgentFixtures.DEV;
import static org.skyve.impl.web.service.agent.AgentFixtures.agentUser;
import static org.skyve.impl.web.service.agent.AgentFixtures.category;

import java.math.BigDecimal;
import java.util.List;
import java.util.Map;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.domain.Bean;
import org.skyve.domain.messages.DomainException;
import org.skyve.domain.types.Decimal2;
import org.skyve.impl.bind.RefusedExpressionException;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;

import modules.kitchensink.domain.AgentFixture;
import modules.kitchensink.domain.AgentFixtureCategory;
import modules.kitchensink.domain.AgentGridFixture;
import modules.kitchensink.domain.AgentGridFixtureLine;
import modules.test.AbstractSkyveTest;

/**
 * Evaluates task expressions against real observations of the conversation engine, as the task runner does
 * ({@link TaskExpressions#evaluate}): {@code bean} is the view's visible fields, typed for EL, decimals computed at their
 * scale; a field the view hides, or does not have, or that is secret, is not there however the record holds it; a data
 * grid is the list of its rows; and the task rules hold against an observation.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class TaskExpressionsH2Test extends AbstractSkyveTest {
	private static final String TRAVEL = "Travel";
	private static final String AMOUNT = AgentFixture.amountPropertyName;
	private static final String NOTES = AgentFixture.notesPropertyName;
	private static final String SHOW_NOTES = AgentFixture.showNotesPropertyName;
	private static final String NOT_SHOWN = "which the view does not show";
	private static final String TAXI = "Taxi to the airport";

	private boolean originalAccessControl;
	private boolean addedAgentRole;
	private AgentConversationClient client;

	/**
	 * Lets the customer's users use agents, switches access control off as the agent's user has no menu item that
	 * reaches the fixtures' views, and makes a client for an agent of a user with the kitchen sink's role.
	 */
	@BeforeEach
	void agentSession() {
		originalAccessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = false;
		addedAgentRole = AgentConversationClient.allowAgents(c);
		client = new AgentConversationClient(u, agentUser(AGENT_USER, DEV));
	}

	/**
	 * Restores access control and the customer's agent roles, and the test user on the persistence.
	 */
	@AfterEach
	void restore() {
		UtilImpl.ACCESS_CONTROL = originalAccessControl;
		AgentConversationClient.disallowAgents(c, addedAgentRole);
		AbstractPersistence.get().setUser(u);
	}

	/**
	 * A claim's fields are the view's, typed for EL: its decimals compute exactly by their methods (22.00 at 10 percent
	 * is 2.00 tax on 20.00), its kind is its code and its category the bizId; text with parts is display text.
	 */
	@Test
	void theViewsFieldsAreTypedForExpressions() {
		String fares = category("Fares", AgentFixtureCategory.Kind.travel, true, true).getBizId();
		String conversation = client.setOk(client.conversation(AgentFixture.DOCUMENT_NAME), AgentFixture.kindPropertyName, TRAVEL);
		conversation = client.setOk(conversation, AgentFixture.categoryPropertyName, fares);
		conversation = client.setOk(conversation, AgentFixture.referencePropertyName, "R-1");
		Map<String, Object> taxed = ok(client.set(conversation, AMOUNT, new BigDecimal("22.00")));
		Map<String, Object> bean = TaskValues.viewMap(taxed);
		Map<String, Object> rate = Map.of("rate", new Decimal2("10"));
		assertAll(() -> assertEquals(new Decimal2("22.00"), assertInstanceOf(Decimal2.class, bean.get(AMOUNT))),
					() -> assertEquals(TRAVEL, bean.get(AgentFixture.kindPropertyName)),
					() -> assertEquals(fares, bean.get(AgentFixture.categoryPropertyName)),
					() -> assertEquals(Integer.valueOf(0), bean.get(AgentFixture.reviewedCountPropertyName)),
					() -> assertEquals(Boolean.FALSE, bean.get(AgentFixture.approvedPropertyName)),
					() -> assertEquals(new Decimal2("2.00"),
										TaskExpressions.evaluate("{el:bean.amountExTax.multiply(rate).divide(newDecimal2(100))}", rate, taxed)),
					() -> assertEquals(Boolean.TRUE,
										TaskExpressions.evaluate("{el:bean.amountExTax.add(bean.amountTax).compareTo(bean.amount) == 0}", Map.of(), taxed)),
					() -> assertEquals(Boolean.TRUE, TaskExpressions.evaluate("{el:bean.kind == 'Travel' and not empty bean.category}", Map.of(), taxed)),
					() -> assertEquals("Claim R-1 of 22.00", TaskExpressions.evaluate("Claim {reference} of {el:bean.amount}", Map.of(), taxed)),
					() -> assertEquals(fares, TaskExpressions.evaluate("{bean:category}", Map.of(), taxed)));
	}

	/**
	 * A field the view hides is not in {@code bean}, though the record holds its value, as a field the view does not
	 * have is not: neither {@code bean} nor a binding reads the record. The gate refuses {@code bean} reading it.
	 */
	@Test
	void aHiddenFieldIsNotThereThoughTheRecordHoldsIt() {
		String conversation = client.setOk(client.conversation(AgentFixture.DOCUMENT_NAME), SHOW_NOTES, Boolean.TRUE);
		Map<String, Object> shown = ok(client.set(conversation, NOTES, TAXI));
		Map<String, Object> hidden = ok(client.set(c(shown), SHOW_NOTES, Boolean.FALSE));
		Map<String, Object> reshown = ok(client.set(c(hidden), SHOW_NOTES, Boolean.TRUE));
		assertAll(() -> assertEquals(TAXI, TaskExpressions.evaluate("{notes}", Map.of(), shown)),
					() -> assertFalse(TaskValues.viewMap(hidden).containsKey(NOTES)),
					() -> assertNotShown(() -> TaskExpressions.evaluate("{notes}", Map.of(), hidden)),
					() -> assertRefusedAsNotShown(() -> TaskExpressions.evaluate("{el:empty bean.notes}", Map.of(), hidden), NOTES),
					() -> assertNotShown(() -> TaskExpressions.evaluate("{internalCode}", Map.of(), hidden)),
					() -> assertEquals(TAXI, value(reshown, NOTES), "the record held it all along"));
	}

	/**
	 * A secret field is not in {@code bean}, even where the view shows it to the person, so the gate refuses reading it.
	 */
	@Test
	void aSecretFieldIsNotThere() {
		AgentConversationClient changer = new AgentConversationClient(u, agentUser(AGENT_USER, AgentFixtures.BASIC_USER));
		Map<String, Object> opened = ok(changer.open(open("admin", "ChangePassword", null)));
		assertAll(() -> assertFalse(TaskValues.viewMap(opened).containsKey("newPassword")),
					() -> assertRefusedAsNotShown(() -> TaskExpressions.evaluate("{el:bean.newPassword}", Map.of(), opened), "newPassword"),
					() -> assertNotShown(() -> TaskExpressions.evaluate("{newPassword}", Map.of(), opened)));
	}

	/**
	 * A data grid is the list of the rows the observation shows, each with its bizId and its typed cells: empty
	 * before a row is added, then not.
	 */
	@Test
	void aDataGridIsTheListOfItsRows() {
		String lines = AgentGridFixture.linesPropertyName;
		String conversation = client.setOk(client.conversation(AgentGridFixture.DOCUMENT_NAME), AgentGridFixture.namePropertyName, "Lines");
		Map<String, Object> none = ok(client.observe(conversation));
		Map<String, Object> added = ok(client.call(AgentToolNames.ADD, args(conversation, AgentToolNames.BINDING_KEY, lines)));
		String line = (String) assertInstanceOf(Map.class, TaskExpressions.evaluate("{el:bean.lines[0]}", Map.of(), added)).get(Bean.DOCUMENT_ID);
		Map<String, Object> amounted = ok(client.call(AgentToolNames.SET, args(c(added), AgentToolNames.GRID_KEY, lines, AgentToolNames.ROW_KEY, line,
																			AgentToolNames.BINDING_KEY, AgentGridFixtureLine.amountPropertyName,
																			AgentToolNames.VALUE_KEY, new BigDecimal("2.25"))));
		assertAll(() -> assertEquals(Boolean.TRUE, TaskExpressions.evaluate("{el:empty bean.lines}", Map.of(), none)),
					() -> assertEquals(Boolean.FALSE, TaskExpressions.evaluate("{el:empty bean.lines}", Map.of(), amounted)),
					() -> assertEquals(new Decimal2("4.50"),
										TaskExpressions.evaluate("{el:bean.lines[0].amount.multiply(newDecimal2(2))}", Map.of(), amounted)),
					() -> assertEquals(List.of(), TaskValues.viewMap(none).get(lines)));
	}

	/**
	 * The task rules hold against an observation: a call on {@code bean}, which is the view's map and never the
	 * record, and {@code user}, are refused.
	 */
	@Test
	void theTaskRulesHoldAgainstAnObservation() {
		Map<String, Object> observed = ok(client.observe(client.conversation(AgentFixture.DOCUMENT_NAME)));
		String call = assertThrows(RefusedExpressionException.class,
									() -> TaskExpressions.evaluate("{el:bean.getClass().getName()}", Map.of(), observed)).getReason();
		String user = assertThrows(RefusedExpressionException.class,
									() -> TaskExpressions.evaluate("{el:user.name}", Map.of(), observed)).getReason();
		assertAll(() -> assertTrue(call.contains("an expression calls no method on the view's fields"), call),
					() -> assertTrue(user.contains("a task has no `user`"), user));
	}

	/**
	 * Asserts that what is run is refused by the gate, before it runs, as reading a field the view does not show.
	 *
	 * @param executable what is refused
	 * @param name the field's name
	 */
	private static void assertRefusedAsNotShown(org.junit.jupiter.api.function.Executable executable, String name) {
		String reason = assertThrows(RefusedExpressionException.class, executable).getReason();
		assertTrue(reason.contains("the view does not show `" + name + "`"), reason);
	}

	/**
	 * Asserts that what is run fails as reading a field the view does not show, which is not a refusal.
	 *
	 * @param executable what fails
	 */
	private static void assertNotShown(org.junit.jupiter.api.function.Executable executable) {
		DomainException e = assertThrows(DomainException.class, executable);
		assertFalse(e instanceof RefusedExpressionException, e.getMessage());
		assertTrue(e.getMessage().contains(NOT_SHOWN), e.getMessage());
	}
}
