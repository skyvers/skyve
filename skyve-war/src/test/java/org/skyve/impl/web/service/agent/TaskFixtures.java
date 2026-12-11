package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.spy;

import java.net.URISyntaxException;
import java.net.URL;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.repository.ProvidedRepository;

/**
 * Tasks for the agent service's H2 tests: a task file of the kitchen sink read from the classpath, a task written in
 * a test, and a spy of the repository that answers them as the module's tasks, as the repository's task path will once
 * it reads the module's {@code tasks} folder.
 */
public final class TaskFixtures {
	/** The kitchen sink module. */
	public static final String KITCHEN_SINK = "kitchensink";

	private TaskFixtures() {
	}

	/**
	 * Reads a task file of the kitchen sink from the classpath ({@code modules/kitchensink/tasks/<name>.xml} in
	 * {@code target/classes}), failing if it is not there, so that a stale build cannot pass for the wrong reason.
	 */
	public static TaskMetaData file(String name) throws URISyntaxException {
		URL url = Thread.currentThread().getContextClassLoader().getResource("modules/" + KITCHEN_SINK + "/tasks/" + name + ".xml");
		assertNotNull(url, "the task file " + name + " is not on the classpath");
		return XMLMetaData.unmarshalTaskFile(Path.of(url.toURI()).toString()).convert(name);
	}

	/**
	 * Builds a task from its name, effect, confirm (or {@code null} for none) and the XML inside its root element.
	 */
	public static TaskMetaData task(String name, String effect, String confirm, String body) {
		String confirmAttribute = (confirm == null) ? "" : " confirm=\"" + confirm + '"';
		return XMLMetaData.unmarshalTaskString("<task xmlns=\"" + XMLMetaData.TASK_NAMESPACE + "\" name=\"" + name +
												"\" effect=\"" + effect + '"' + confirmAttribute + '>' + body + "</task>");
	}

	/**
	 * Puts a Mockito spy of the repository in its place that answers the kitchen sink's tasks from a map, by name in
	 * the map's order (the map can change after this is called); the caller restores the original with
	 * {@link ProvidedRepositoryFactory#set} in a {@code finally} or {@code @AfterEach}.
	 *
	 * @return the original repository
	 */
	public static ProvidedRepository stubTasks(Map<String, TaskMetaData> tasks) {
		ProvidedRepository result = ProvidedRepositoryFactory.get();
		ProvidedRepository spied = spy(result);
		doAnswer(invocation -> {
			Module module = invocation.getArgument(1);
			return KITCHEN_SINK.equals(module.getName()) ? new ArrayList<>(tasks.keySet()) : List.of();
		}).when(spied).getTaskNames(any(), any());
		doAnswer(invocation -> {
			Module module = invocation.getArgument(1);
			return KITCHEN_SINK.equals(module.getName()) ? tasks.get(invocation.getArgument(2)) : null;
		}).when(spied).getTask(any(), any(), any());
		ProvidedRepositoryFactory.set(spied);
		return result;
	}
}
