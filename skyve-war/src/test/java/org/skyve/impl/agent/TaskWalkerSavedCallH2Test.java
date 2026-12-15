package org.skyve.impl.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;

import java.util.ArrayList;
import java.util.List;

import org.junit.jupiter.api.Test;
import org.skyve.impl.metadata.repository.task.TaskProblem;
import org.skyve.impl.metadata.repository.task.TaskStore;
import org.skyve.impl.util.XMLMetaData;

import modules.test.AbstractSkyveTest;

/**
 * P18's fifth rule: a task file may not call a saved task, refused as its own problem ({@code storedCall}) at the call,
 * wherever the call is (in the steps, an {@code if}, a {@code forEach}, an {@code onFailure}), and an administrator's
 * override of a file task likewise. A saved task may not call a saved task either: the plan resolves a call with the
 * caller's visibility, which validation, with no user, does not have. A call of a file task stays valid.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class TaskWalkerSavedCallH2Test extends AbstractSkyveTest {
	private static final String SAVED = "saved:kitchensink.SharedClaim@01a2781e-0335-708a-ad23-a55913b116ae";
	private static final String CALL = "<call task=\"" + SAVED + "\" />";
	private static final String FILE_MESSAGE = "A task file may not call a saved task (P18)";
	private static final String SYSTEM_MESSAGE = "An administrator's override may not call a saved task (P18)";
	private static final String SAVED_MESSAGE = "A saved task may not call a saved task (P18): it would be resolved with the caller's visibility, which validation does not have";

	/** Each place a call can be, in a task file, an override and a saved task. */
	@Test
	void aCallOfASavedTaskIsRefusedAsP18WhereverItIs() {
		String steps = "<steps>" + CALL + "</steps>";
		String inIf = "<steps><if condition=\"{el:true}\"><then>" + CALL + "</then></if></steps>";
		String inLoop = "<inputs><input name=\"names\" document=\"AgentGridFixture\" attribute=\"lines\" max=\"2\">" +
							"<input name=\"name\" document=\"AgentGridFixtureLine\" attribute=\"name\" /></input></inputs>" +
						"<steps><forEach input=\"names\" var=\"each\">" + CALL + "</forEach></steps>";
		String inOnFailure = "<steps><fail message=\"x\" /></steps><onFailure>" + CALL + "</onFailure>";

		assertAll(() -> assertEquals(List.of("steps[0].call@task (storedCall): " + FILE_MESSAGE), problems(steps, TaskStore.file)),
					() -> assertEquals(List.of("steps[0].if.then[0].call@task (storedCall): " + FILE_MESSAGE), problems(inIf, TaskStore.file)),
					() -> assertEquals(List.of("steps[0].forEach[0].call@task (storedCall): " + FILE_MESSAGE), problems(inLoop, TaskStore.file)),
					() -> assertEquals(List.of("onFailure[0].call@task (storedCall): " + FILE_MESSAGE), problems(inOnFailure, TaskStore.file)),
					() -> assertEquals(List.of("steps[0].call@task (storedCall): " + SYSTEM_MESSAGE), problems(steps, TaskStore.system)),
					() -> assertEquals(List.of("steps[0].call@task (storedCall): " + SAVED_MESSAGE), problems(steps, TaskStore.saved)),
					() -> assertEquals(List.of("onFailure[0].call@task (storedCall): " + SAVED_MESSAGE), problems(inOnFailure, TaskStore.saved)));
	}

	/**
	 * A saved task may call a file task (P18), the file's own {@code confirmed="true"} answering its delete's
	 * confirmation text for the caller: file trust, by design.
	 */
	@Test
	void aSavedTaskMayCallAFileTask() {
		assertEquals(List.of(), problems("effect=\"deletes\" confirm=\"human\"",
											"<inputs><input name=\"claim\" type=\"text\" required=\"true\" /></inputs>" +
											"<steps><call task=\"kitchensink.DeleteAgentFixture\"><with input=\"claim\" expression=\"{el:claim}\" /></call></steps>",
											TaskStore.saved));
	}

	/** Returns the problems of a task of the kitchen sink that creates, with a body, validated as kept in a store. */
	private List<String> problems(String body, TaskStore store) {
		return problems("effect=\"creates\"", body, store);
	}

	/** Returns the problems of a task of the kitchen sink of attributes and a body, validated as kept in a store. */
	private List<String> problems(String attributes, String body, TaskStore store) {
		String xml = "<task xmlns=\"" + XMLMetaData.TASK_NAMESPACE + "\" name=\"CallsSaved\" " + attributes + ">" +
						"<description>Calls a saved task.</description>" + body + "</task>";
		List<String> result = new ArrayList<>();
		for (TaskProblem problem : StoredTasks.validate(c, "kitchensink", "CallsSaved", xml, store).problems()) {
			result.add(StoredTasks.line(problem));
		}
		return result;
	}
}
