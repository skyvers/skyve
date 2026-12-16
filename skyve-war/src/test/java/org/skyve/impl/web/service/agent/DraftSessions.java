package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertNull;
import static org.skyve.impl.web.service.agent.AgentConversationClient.args;
import static org.skyve.impl.web.service.agent.AgentConversationClient.c;
import static org.skyve.impl.web.service.agent.AgentConversationClient.ok;

import java.math.BigDecimal;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import org.skyve.agent.AgentAnswer;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.util.XMLMetaData;

import modules.admin.domain.StoredDefinition;
import modules.admin.domain.Task;
import modules.kitchensink.domain.AgentFixture;

/**
 * Sessions an agent works through by hand, and its draft of them, for the draft tests: a claim made on
 * {@code kitchensink.AgentFixture} (open, the fields set, the category set through {@code find}, saved), the draft
 * {@code draftTask} answers, and a drafted task saved as an {@code admin.Task} through the conversation tools.
 */
final class DraftSessions {
	/** The claim's kind, as the tools write it. */
	static final String TRAVEL = "Travel";
	/** The claim's amount including tax. */
	static final BigDecimal AMOUNT = new BigDecimal("22.00");

	private DraftSessions() {
	}

	/**
	 * Makes a travel claim of {@link #AMOUNT} by hand in a category found by its name, saves it, and returns the
	 * saved observation.
	 */
	static Map<String, Object> claimByHand(AgentConversationClient client, String categoryName) {
		String conversation = client.conversation(AgentFixture.DOCUMENT_NAME);
		conversation = client.setOk(conversation, AgentFixture.kindPropertyName, TRAVEL);
		Map<String, Object> found = ok(client.call(AgentToolNames.FIND, args(conversation, AgentToolNames.BINDING_KEY, AgentFixture.categoryPropertyName,
																				AgentToolNames.TEXT_KEY, categoryName)));
		String category = (String) AgentFixtures.list(found, AgentToolNames.ROWS_KEY).get(0).get("bizId");
		conversation = client.setOk(conversation, AgentFixture.categoryPropertyName, category);
		conversation = client.setOk(conversation, AgentFixture.amountPropertyName, AMOUNT);
		return ok(client.call(AgentToolNames.SAVE, args(conversation)));
	}

	/**
	 * Asks for a draft, of a conversation or of the latest, which must answer, checks it against the tool's output
	 * schema and returns it.
	 */
	static Map<String, Object> draft(AgentConversationClient client, String conversation) {
		AgentAnswer answer = draftAnswer(client, conversation);
		String code = answer.code();
		assertNull(code, () -> code + ": " + answer.message());
		Map<String, Object> result = Objects.requireNonNull(answer.result());
		AgentSchemas.assertValid(result, Objects.requireNonNull(AgentTools.tool(AgentToolNames.DRAFT_TASK)).outputSchema(), AgentToolNames.DRAFT_TASK);
		return result;
	}

	/** Asks for a draft, of a conversation or of the latest, and returns the answer, whatever it is. */
	static AgentAnswer draftAnswer(AgentConversationClient client, String conversation) {
		Map<String, Object> arguments = new LinkedHashMap<>();
		if (conversation != null) {
			arguments.put(AgentToolNames.CONVERSATION_KEY, conversation);
		}
		return client.call(AgentToolNames.DRAFT_TASK, arguments);
	}

	/** Returns a draft's XML. */
	static String xml(Map<String, Object> draft) {
		return (String) Objects.requireNonNull(draft.get(AgentToolNames.XML_KEY));
	}

	/** Reads a draft's XML as a task. */
	static TaskMetaData task(Map<String, Object> draft) {
		return XMLMetaData.unmarshalTaskString(xml(draft));
	}

	/** Returns the messages of a draft's decisions of a code. */
	static List<String> decisions(Map<String, Object> draft, String code) {
		List<String> result = new ArrayList<>();
		for (Map<String, Object> decision : AgentFixtures.list(draft, AgentToolNames.DECISIONS_KEY)) {
			if (code.equals(decision.get(AgentToolNames.CODE_KEY))) {
				result.add((String) decision.get(AgentToolNames.MESSAGE_KEY));
			}
		}
		return result;
	}

	/** Returns a draft's unresolved steps. */
	static List<Map<String, Object>> unresolved(Map<String, Object> draft) {
		return AgentFixtures.list(draft, AgentToolNames.UNRESOLVED_KEY);
	}

	/**
	 * Saves a draft's XML as an agent would, through the conversation tools: a new {@code admin.Task} of the kitchen
	 * sink named as the task is, with the XML, saved. Returns the save's answer, whatever it is.
	 */
	static AgentAnswer saveTask(AgentConversationClient client, String xml) {
		String name = XMLMetaData.unmarshalTaskString(xml).getName();
		String conversation = c(ok(client.call(AgentToolNames.OPEN, AgentConversationClient.open(Task.MODULE_NAME, Task.DOCUMENT_NAME, null))));
		conversation = client.setOk(conversation, StoredDefinition.modulePropertyName, AgentConversationClient.KITCHEN_SINK);
		conversation = client.setOk(conversation, StoredDefinition.namePropertyName, name);
		conversation = client.setOk(conversation, StoredDefinition.xmlPropertyName, xml);
		return client.call(AgentToolNames.SAVE, args(conversation));
	}
}
