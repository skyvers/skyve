package org.skyve.agent;

import org.skyve.impl.metadata.repository.task.TaskConfirm;
import org.skyve.impl.metadata.repository.task.TaskEffect;
import org.skyve.impl.metadata.repository.task.TaskMetaData;

import jakarta.annotation.Nonnull;

/**
 * A catalogue's stand-in for a task whose definition cannot be read: a file the repository cannot read (not well
 * formed, not valid against {@code task.xsd}, or naming another task), or a stored row whose definition cannot be
 * parsed; so that one bad definition neither breaks the other tasks nor is skipped silently. It is listed as invalid,
 * {@code describeTask} gives a problem saying the definition cannot be read ({@link #LOAD_PROBLEM}), and a run or call
 * refuses it {@code taskInvalid}. What the parser said goes to the server's log only, as it may echo the definition.
 * It has no steps, inputs or roles; its effect is {@link TaskEffect#external} and its confirm {@link TaskConfirm#human},
 * the most a task can declare, as nothing is known of it.
 *
 * <p>Threading: not thread-safe while it is made; immutable after.
 */
public final class UnreadableTask extends TaskMetaData {
	/** What an agent is told of the task's problem. */
	public static final String LOAD_PROBLEM = "The task's definition cannot be read; the server's log says why";

	/** For serialisation, as its task is serialisable. */
	private static final long serialVersionUID = 2795301853614447112L;

	/**
	 * Makes the stand-in of a task whose definition cannot be read.
	 *
	 * @param name the task's name, as its file or row names it; never {@code null}
	 */
	public UnreadableTask(@Nonnull String name) {
		setName(name);
		setDescription("The task's definition cannot be read.");
		setEffect(TaskEffect.external);
		setConfirm(TaskConfirm.human);
	}
}
