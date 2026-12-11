package org.skyve.impl.web.service.agent;

import org.skyve.impl.metadata.repository.task.TaskConfirm;
import org.skyve.impl.metadata.repository.task.TaskEffect;
import org.skyve.impl.metadata.repository.task.TaskMetaData;

import jakarta.annotation.Nonnull;

/**
 * The catalogue's stand-in for a task whose file the repository cannot read (not well formed, not valid against
 * {@code task.xsd}, or naming another task), so that one bad file neither breaks its module's other tasks nor is
 * skipped silently: it is listed {@value AgentToolNames#INVALID_KEY}, {@code describeTask} gives a problem saying the
 * file cannot be read ({@link #LOAD_PROBLEM}), and a run or call refuses it {@value DefaultTaskRunner#TASK_INVALID}.
 * What the repository said goes to the server's log only, as it may echo the file. It has no steps, inputs or roles;
 * its effect is {@link TaskEffect#external} and its confirm {@link TaskConfirm#human}, the most a task can declare, as
 * nothing is known of it.
 *
 * <p>Threading: not thread-safe while it is made; immutable after.
 */
final class UnreadableTask extends TaskMetaData {
	/** What an agent is told of the task's problem. */
	static final String LOAD_PROBLEM = "The task's file cannot be read; the server's log says why";

	/** For serialisation, as its task is serialisable. */
	private static final long serialVersionUID = 2795301853614447112L;

	/**
	 * Makes the stand-in of a task whose file cannot be read.
	 *
	 * @param name the task's name, as its file names it; never {@code null}
	 */
	UnreadableTask(@Nonnull String name) {
		setName(name);
		setDescription("The task's file cannot be read.");
		setEffect(TaskEffect.external);
		setConfirm(TaskConfirm.human);
	}
}
