package org.skyve.impl.metadata.repository.task;

import java.util.Map;

import org.skyve.metadata.task.TaskContext;
import org.skyve.metadata.task.TaskImplementation;

/**
 * A Java task implementation that the task validator's fixtures name: a class that loads and implements
 * {@link TaskImplementation}, so that a {@code <java>} naming it passes the class check.
 */
public class FixtureTaskImplementation implements TaskImplementation {
	/**
	 * Answers no outputs; the validator never runs it.
	 */
	@Override
	public Map<String, Object> run(TaskContext context, Map<String, Object> inputs) {
		return Map.of();
	}
}
