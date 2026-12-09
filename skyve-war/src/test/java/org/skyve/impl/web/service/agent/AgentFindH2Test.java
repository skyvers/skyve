package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.ArgumentMatchers.isNull;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;
import static org.skyve.impl.web.service.agent.AgentConversationClient.AGENT_USER;
import static org.skyve.impl.web.service.agent.AgentConversationClient.args;
import static org.skyve.impl.web.service.agent.AgentConversationClient.assertRefused;
import static org.skyve.impl.web.service.agent.AgentConversationClient.c;
import static org.skyve.impl.web.service.agent.AgentConversationClient.ok;
import static org.skyve.impl.web.service.agent.AgentConversationClient.open;
import static org.skyve.impl.web.service.agent.AgentFixtures.DEV;
import static org.skyve.impl.web.service.agent.AgentFixtures.agentUser;
import static org.skyve.impl.web.service.agent.AgentFixtures.category;
import static org.skyve.impl.web.service.agent.AgentFixtures.list;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.agent.AgentAnswer;
import org.skyve.domain.Bean;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.model.AbstractAttribute;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.model.Attribute.Sensitivity;
import org.skyve.metadata.model.document.Bizlet.DomainValue;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.document.DomainType;
import org.skyve.metadata.user.DocumentPermission;
import org.skyve.metadata.view.model.list.Filter;
import org.skyve.util.Binder.TargetMetaData;

import modules.kitchensink.domain.AgentFixture;
import modules.kitchensink.domain.AgentFixtureCategory;
import modules.kitchensink.domain.LookupDescription;
import modules.kitchensink.domain.ModelLookupFixture;
import modules.test.AbstractSkyveTest;

/**
 * Tests {@value AgentTools#FIND} through the agent service on the agent fixture's Category lookup: it lists what the
 * lookup offers (its query's filter and its filter parameter on Kind), searched by text in the lookup's description as
 * PrimeFaces' lookup searches, a page at a time, changing nothing; it takes no query or parameters of the agent's; and
 * it, like a set of the lookup, is refused {@value AgentRefusal#SECURITY} when the user cannot read the categories.
 * The model lookup fixture's lookup is searched in its drop-down columns, and a variant domain by its descriptions.
 */
class AgentFindH2Test extends AbstractSkyveTest {
	private static final String CATEGORY = AgentFixture.categoryPropertyName;

	private boolean originalAccessControl;
	private boolean addedAgentRole;
	private AgentConversationClient client;

	/**
	 * Lets the customer's users use agents, switches access control off as the agent's user has no menu item that
	 * reaches the fixture's view, makes a client for an agent of a user with the kitchen sink's role, and saves the
	 * categories: two active travel ones, an inactive travel one and an active office one whose name also has "Fa".
	 */
	@BeforeEach
	void agentSession() {
		originalAccessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = false;
		addedAgentRole = AgentConversationClient.allowAgents(c);
		client = new AgentConversationClient(u, agentUser(AGENT_USER, DEV));
		category("Fares", AgentFixtureCategory.Kind.travel, true, true);
		category("Fuel", AgentFixtureCategory.Kind.travel, true, true);
		category("Fallen", AgentFixtureCategory.Kind.travel, true, false);
		category("Fax paper", AgentFixtureCategory.Kind.office, true, true);
	}

	/**
	 * Restores access control, the customer's agent roles and the test user on the persistence.
	 */
	@AfterEach
	void restore() {
		UtilImpl.ACCESS_CONTROL = originalAccessControl;
		AgentConversationClient.disallowAgents(c, addedAgentRole);
		AbstractPersistence.get().setUser(u);
	}

	/**
	 * Find lists the active categories of the claim's kind, by name, each with its bizId and description; a text
	 * narrows them to those whose name contains it, as the database compares text; and the rows come a page at a time.
	 */
	@Test
	void findListsWhatTheLookupOffers() {
		String conversation = client.setOk(client.conversation(AgentFixture.DOCUMENT_NAME), AgentFixture.kindPropertyName, "Travel");
		Map<String, Object> all = find(conversation);
		Map<String, Object> searched = find(conversation, AgentTools.TEXT_KEY, "Fa");
		Map<String, Object> second = find(conversation, AgentTools.LIMIT_KEY, Integer.valueOf(1), AgentTools.START_KEY, Integer.valueOf(1));
		Map<String, Object> first = list(all, AgentTools.ROWS_KEY).get(0);
		assertAll(() -> assertEquals(List.of("Fares", "Fuel"), descriptions(all)),
					() -> assertEquals(Long.valueOf(2), all.get(AgentTools.TOTAL_ROWS_KEY)),
					() -> assertEquals(Boolean.FALSE, all.get(AgentTools.MORE_KEY)),
					() -> assertEquals(CATEGORY, all.get(AgentTools.BINDING_KEY)),
					() -> assertEquals(36, String.valueOf(first.get(Bean.DOCUMENT_ID)).length()),
					() -> assertEquals(List.of("Fares"), descriptions(searched), "contains the text, of the claim's kind, active"),
					() -> assertEquals(List.of("Fuel"), descriptions(second)),
					() -> assertEquals(Boolean.FALSE, second.get(AgentTools.MORE_KEY)),
					() -> assertEquals(Integer.valueOf(1), second.get(AgentTools.START_KEY)));
	}

	/**
	 * The lookup's filter parameter follows the claim's kind as it is in the conversation.
	 */
	@Test
	void findFollowsTheFilterParameter() {
		String conversation = client.setOk(client.conversation(AgentFixture.DOCUMENT_NAME), AgentFixture.kindPropertyName, "Office");
		assertEquals(List.of("Fax paper"), descriptions(find(conversation, AgentTools.TEXT_KEY, "Fa")));
	}

	/**
	 * Find changes nothing: the conversation is as it was.
	 */
	@Test
	void findChangesNothing() {
		String conversation = client.conversation(AgentFixture.DOCUMENT_NAME);
		Map<String, Object> before = ok(client.observe(conversation));
		find(conversation);
		Map<String, Object> after = ok(client.observe(conversation));
		assertEquals(before, after);
	}

	/**
	 * Find takes only its own arguments: no query, parameters or filter of the agent's; and a text of 2 to 100
	 * characters and a limit of 1 to {@value AgentTools#MAX_FIND_LIMIT}.
	 */
	@Test
	void findRefusesArgumentsItDoesNotTake() {
		String conversation = client.conversation(AgentFixture.DOCUMENT_NAME);
		String bad = AgentRefusal.BAD_REQUEST;
		assertAll(() -> assertRefused(findAnswer(conversation, "parameters", Map.of("kind", "office")), bad),
					() -> assertRefused(findAnswer(conversation, AgentTools.QUERY_KEY, "qAgentFixtureCategories"), bad),
					() -> assertRefused(findAnswer(conversation, AgentTools.FILTER_KEY, List.of()), bad),
					() -> assertRefused(findAnswer(conversation, AgentTools.TEXT_KEY, "F"), bad),
					() -> assertRefused(findAnswer(conversation, AgentTools.TEXT_KEY, "F".repeat(101)), bad),
					() -> assertRefused(findAnswer(conversation, AgentTools.LIMIT_KEY, Integer.valueOf(AgentTools.MAX_FIND_LIMIT + 1)), bad),
					() -> assertRefused(findAnswer(conversation, AgentTools.START_KEY, Integer.valueOf(-1)), bad),
					() -> assertRefused(client.call(AgentTools.FIND, args(conversation)), bad));
	}

	/**
	 * Find is only of a lookup the view shows: a text field is unsupported, and a hidden or absent binding is refused
	 * as a set of it would be.
	 */
	@Test
	void findIsOnlyOfALookupTheViewShows() {
		String conversation = client.conversation(AgentFixture.DOCUMENT_NAME);
		assertAll(() -> assertRefused(findAnswer(conversation, AgentTools.BINDING_KEY, AgentFixture.referencePropertyName), AgentRefusal.UNSUPPORTED),
					() -> assertRefused(findAnswer(conversation, AgentTools.BINDING_KEY, AgentFixture.notesPropertyName), "invisible"),
					() -> assertRefused(findAnswer(conversation, AgentTools.BINDING_KEY, AgentFixture.internalCodePropertyName), "notOnView"));
	}

	/**
	 * A user who may edit claims but not read categories can neither list the categories nor pick one, as the
	 * browser's lookup list checks.
	 */
	@Test
	void aUserWhoCannotReadTheLookupsDocumentCannotFindOrPick() {
		AgentConversationClient claimsOnly = new AgentConversationClient(u, agentUser(AGENT_USER));
		AgentFixtures.permit(claimsOnly.principal().user(), AgentFixture.DOCUMENT_NAME, DocumentPermission.CRUDD);
		String fares = category("Fares 2", AgentFixtureCategory.Kind.travel, true, true).getBizId();
		String conversation = c(ok(claimsOnly.open(open(AgentFixture.DOCUMENT_NAME))));
		conversation = c(ok(claimsOnly.set(conversation, AgentFixture.kindPropertyName, "Travel")));
		AgentAnswer find = claimsOnly.call(AgentTools.FIND, args(conversation, AgentTools.BINDING_KEY, CATEGORY));
		AgentAnswer pick = claimsOnly.set(conversation, CATEGORY, fares);
		assertAll(() -> assertRefused(find, AgentRefusal.SECURITY),
					() -> assertRefused(pick, AgentRefusal.SECURITY));
	}

	/**
	 * A lookup with drop-down columns is searched in them as PrimeFaces' lookup searches: in its text column, which says
	 * nothing, and in its bizId column, which is marked filterable; each row carries the drop-down columns' values, and
	 * the columns their names and titles, and the type of one bound to an attribute.
	 */
	@Test
	void aLookupWithDropDownColumnsIsSearchedInThem() {
		String alpha = lookupValue("Alpha");
		String beta = lookupValue("Beta");
		String selection = ModelLookupFixture.selectionPropertyName;
		String conversation = client.conversation(ModelLookupFixture.DOCUMENT_NAME);
		Map<String, Object> byDescription = ok(client.call(AgentTools.FIND, args(conversation, AgentTools.BINDING_KEY, selection, AgentTools.TEXT_KEY, "lph")));
		Map<String, Object> byId = ok(client.call(AgentTools.FIND, args(conversation, AgentTools.BINDING_KEY, selection, AgentTools.TEXT_KEY, beta.substring(0, 13))));
		List<Map<String, Object>> columns = list(byDescription, AgentTools.COLUMNS_KEY);
		Map<String, Object> description = columns.get(0);
		Map<String, Object> bizId = columns.get(1);
		Map<String, Object> row = list(byDescription, AgentTools.ROWS_KEY).get(0);
		assertAll(() -> assertEquals(List.of("Alpha"), descriptions(byDescription)),
					() -> assertEquals(List.of("Beta"), descriptions(byId)),
					() -> assertEquals(2, columns.size()),
					() -> assertEquals(LookupDescription.descriptionPropertyName, description.get(AgentTools.NAME_KEY)),
					() -> assertEquals("Lookup Description", description.get(AgentTools.TITLE_KEY)),
					() -> assertEquals("text", description.get(AgentTools.TYPE_KEY)),
					() -> assertEquals(Bean.DOCUMENT_ID, bizId.get(AgentTools.NAME_KEY)),
					() -> assertNull(bizId.get(AgentTools.TYPE_KEY)),
					() -> assertEquals(Map.of(LookupDescription.descriptionPropertyName, "Alpha", Bean.DOCUMENT_ID, alpha),
										row.get(AgentTools.VALUES_KEY)));
	}

	/**
	 * A drop-down column bound to a {@code secret} attribute is left out of what find answers, as from a query: its
	 * column, its values and, as it is the lookup's description too, the rows' descriptions; and a search does not
	 * look in it.
	 */
	@Test
	void aSecretColumnIsLeftOutOfFind() {
		String alpha = lookupValue("Alpha");
		String selection = ModelLookupFixture.selectionPropertyName;
		String conversation = client.conversation(ModelLookupFixture.DOCUMENT_NAME);
		Document lookupDocument = c.getModule(LookupDescription.MODULE_NAME).getDocument(c, LookupDescription.DOCUMENT_NAME);
		AbstractAttribute description = (AbstractAttribute) Objects.requireNonNull(lookupDocument.getAttribute(LookupDescription.descriptionPropertyName));
		Sensitivity sensitivity = description.getSensitivity();
		description.setSensitivity(Sensitivity.secret);
		Map<String, Object> listed;
		Map<String, Object> searched;
		try {
			listed = ok(client.call(AgentTools.FIND, args(conversation, AgentTools.BINDING_KEY, selection)));
			searched = ok(client.call(AgentTools.FIND, args(conversation, AgentTools.BINDING_KEY, selection, AgentTools.TEXT_KEY, "lph")));
		}
		finally {
			description.setSensitivity(sensitivity);
		}
		List<Map<String, Object>> columns = list(listed, AgentTools.COLUMNS_KEY);
		Map<String, Object> row = list(listed, AgentTools.ROWS_KEY).get(0);
		assertAll(() -> assertEquals(1, columns.size(), columns.toString()),
					() -> assertEquals(Bean.DOCUMENT_ID, columns.get(0).get(AgentTools.NAME_KEY)),
					() -> assertEquals(Map.of(Bean.DOCUMENT_ID, alpha), row.get(AgentTools.VALUES_KEY)),
					() -> assertFalse(row.containsKey(AgentTools.DESCRIPTION_KEY), row.toString()),
					() -> assertEquals(List.of(), list(searched, AgentTools.ROWS_KEY), "not searched in the secret"));
	}

	/**
	 * A searched column of a variant domain is searched as PrimeFaces' lookup searches it: by the codes whose
	 * descriptions contain the text, ignoring case.
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit test methods are instance methods
	void aVariantDomainIsSearchedByItsDescriptions() {
		Attribute attribute = mock(Attribute.class);
		when(attribute.getDomainType()).thenReturn(DomainType.variant);
		when(attribute.getAttributeType()).thenReturn(AttributeType.text);
		doReturn(String.class).when(attribute).getImplementingType();
		DocumentImpl document = mock(DocumentImpl.class);
		when(document.getDomainValues(any(CustomerImpl.class), eq(DomainType.variant), eq(attribute), isNull(), eq(true)))
			.thenReturn(List.of(new DomainValue("t", "Travel"), new DomainValue("o", "Office"), new DomainValue("x", "Taxi")));
		Filter filter = mock(Filter.class);
		ConversationEngine.addSearchField(filter, new TargetMetaData(document, attribute, String.class), "kind", "TRA");
		verify(filter).addIn("kind", new Object[] {"t"});
	}

	// harness

	/** Saves and commits a kitchen sink lookup value, and returns its bizId. */
	private static String lookupValue(String description) {
		LookupDescription result = LookupDescription.newInstance();
		result.setDescription(description);
		return AgentFixtures.commit(result).getBizId();
	}

	/** Finds in the category lookup, which must answer, with more arguments. */
	private Map<String, Object> find(String conversation, Object... nameValues) {
		return ok(findAnswer(conversation, nameValues));
	}

	/** Finds in the category lookup, unless the arguments name another binding, with more arguments. */
	private AgentAnswer findAnswer(String conversation, Object... nameValues) {
		Map<String, Object> arguments = args(conversation, AgentTools.BINDING_KEY, CATEGORY);
		for (int i = 0; i < nameValues.length; i += 2) {
			arguments.put((String) nameValues[i], nameValues[i + 1]);
		}
		return client.call(AgentTools.FIND, arguments);
	}

	/** Returns the descriptions of a find's rows, in order. */
	private static List<Object> descriptions(Map<String, Object> found) {
		List<Object> result = new ArrayList<>();
		for (Map<String, Object> row : list(found, AgentTools.ROWS_KEY)) {
			result.add(row.get(AgentTools.DESCRIPTION_KEY));
		}
		return result;
	}
}
