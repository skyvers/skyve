package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.skyve.impl.web.service.agent.AgentFixtures.DEV;
import static org.skyve.impl.web.service.agent.AgentFixtures.commit;
import static org.skyve.impl.web.service.agent.AgentFixtures.list;
import static org.skyve.impl.web.service.agent.AgentFixtures.principal;
import static org.skyve.impl.web.service.agent.AgentFixtures.result;
import static org.skyve.impl.web.service.agent.AgentFixtures.user;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.skyve.agent.AgentPrincipal;
import org.skyve.agent.AgentScope;
import org.skyve.agent.AgentTool;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;

import modules.kitchensink.domain.KitchensinkDocument;
import modules.kitchensink.domain.ListAttributes;
import util.AbstractH2TestTruncate;

/**
 * Tests the tools' JSON Schemas, which an MCP client may compile and validate answers against: each is well formed, a
 * real answer of each read tool matches its output schema (the conversation tools' answers are checked by
 * {@link AgentConversationClient#ok}), and no caller can change them.
 */
@SuppressWarnings({"java:S5960", "static-method"}) // assertions are test-only; tests are instance methods
class AgentSchemaH2Test extends AbstractH2TestTruncate {
	private static final String KITCHENSINK = "kitchensink";
	private static final String LIST_ATTRIBUTES = "ListAttributes";

	@Test
	void eachToolsSchemasAreWellFormed() {
		AgentPrincipal dev = principal(commit(user("devUser", DEV)));
		AgentPrincipal writer = new AgentPrincipal(dev.user(), dev.key(), dev.actedBy(), Set.of(AgentScope.read, AgentScope.write));
		List<AgentTool> tools = AgentTools.tools(writer);

		List<Executable> checks = new ArrayList<>();
		for (AgentTool tool : tools) {
			String name = tool.name();
			Map<String, Object> input = tool.inputSchema();
			Map<String, Object> output = tool.outputSchema();
			checks.add(() -> AgentSchemas.assertWellFormed(input, name + " input"));
			checks.add(() -> AgentSchemas.assertWellFormed(output, name + " output"));
			checks.add(() -> assertEquals("object", input.get("type"), name + " takes an object"));
			checks.add(() -> assertEquals("object", output.get("type"), name + " answers an object"));
		}
		assertAll(() -> assertEquals(6, AgentTools.tools(dev).size(), "the read tools"),
					() -> assertEquals(29, tools.size(), "the read, conversation and task tools, and the kitchen sink's surfaced task"),
					() -> assertEquals("kitchensink_SurfacedClaim", tools.get(28).name(), "the surfaced task last"),
					() -> assertEquals(List.of(AgentToolNames.ATTACH, AgentToolNames.DOWNLOAD),
										tools.stream().map(AgentTool::name).filter(n -> n.equals(AgentToolNames.ATTACH) || n.equals(AgentToolNames.DOWNLOAD)).toList(),
										"the content tools"));
		assertAll(checks);
	}

	@Test
	void aRealAnswerOfEachToolMatchesItsOutputSchema() {
		AgentPrincipal dev = principal(commit(user("devUser", DEV)));
		ListAttributes row = new DataBuilder().fixture(FixtureType.crud).build(KitchensinkDocument.LIST_ATTRIBUTES);
		row.setBizDataGroupId(null);
		commit(row);
		Map<String, Object> listAttributes = Map.of("module", KITCHENSINK, "document", LIST_ATTRIBUTES);

		// result() checks each answer against its tool's output schema
		Map<String, Object> system = result(dev, AgentToolNames.DESCRIBE_SYSTEM, Map.of());
		Map<String, Object> document = result(dev, AgentToolNames.DESCRIBE_DOCUMENT, listAttributes);
		Map<String, Object> search = result(dev, AgentToolNames.SEARCH_METADATA, Map.of("text", "list"));
		Map<String, Object> query = result(dev, AgentToolNames.QUERY, listAttributes);

		Map<String, Object> kitchensink = list(system, "modules").stream().filter(module -> KITCHENSINK.equals(module.get("name"))).findFirst().orElseThrow();
		assertAll(() -> assertFalse(list(system, "modules").isEmpty()),
					() -> assertFalse(list(kitchensink, "edits").isEmpty(), "edit items to check"),
					() -> assertTrue(list(kitchensink, "lists").stream().anyMatch(entry -> entry.containsKey("model")), "a list model to check"),
					() -> assertFalse(list(document, "attributes").isEmpty()),
					() -> assertFalse(list(document, "queries").isEmpty()),
					() -> assertFalse(list(search, "hits").isEmpty(), "hits to check"),
					() -> assertEquals(1, list(query, "rows").size(), "a row to check"));
	}

	@Test
	void noCallerCanChangeASchema() {
		AgentTool tool = AgentTools.tool(AgentToolNames.QUERY);
		Map<String, Object> input = (tool == null) ? Map.of() : tool.inputSchema();
		Map<?, ?> properties = (Map<?, ?>) input.get("properties");
		Map<?, ?> filter = (Map<?, ?>) properties.get("filter");
		List<?> required = (List<?>) input.get("required");

		assertAll(() -> assertThrows(UnsupportedOperationException.class, () -> input.put("$schema", "x")),
					() -> assertThrows(UnsupportedOperationException.class, () -> properties.remove("module")),
					() -> assertThrows(UnsupportedOperationException.class, filter::clear),
					() -> assertThrows(UnsupportedOperationException.class, required::clear));
	}

	/**
	 * An agent is told that a filter's notEquals also lists the rows with no value, as the list grids do: by the query
	 * and rows tools' descriptions, and by both filters' operator.
	 */
	@Test
	void theFilterSaysWhatNotEqualsLists() {
		String note = "notEquals also lists the rows with no value, as the list grids do; add a notNull term to leave them out.";
		List<Executable> checks = new ArrayList<>();
		for (String name : List.of(AgentToolNames.QUERY, AgentToolNames.ROWS)) {
			AgentTool tool = Objects.requireNonNull(AgentTools.tool(name), name);
			String description = tool.description();
			Map<?, ?> properties = (Map<?, ?>) tool.inputSchema().get("properties");
			Map<?, ?> filter = (Map<?, ?>) properties.get(AgentToolNames.FILTER_KEY);
			Map<?, ?> term = (Map<?, ?>) filter.get("items");
			Map<?, ?> op = (Map<?, ?>) ((Map<?, ?>) term.get("properties")).get(AgentToolNames.OP_KEY);
			checks.add(() -> assertTrue(description.contains(note), name + ": " + description));
			checks.add(() -> assertEquals(note, op.get("description"), name + "'s filter operator"));
		}
		assertAll(checks);
	}
}
