package org.skyve.agent;

import org.skyve.impl.metadata.repository.task.TaskConfirm;
import org.skyve.impl.metadata.repository.task.TaskEffect;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.metadata.repository.task.TaskProblem;

import jakarta.annotation.Nonnull;

/**
 * A catalogue's stand-in for a task that cannot be used as it is defined: a file the repository cannot read (not well
 * formed, not valid against {@code task.xsd}, or naming another task), or a stored row whose definition cannot be
 * parsed, is refused before it is parsed, or no longer fits the customer's metadata (its module is gone, or its row is
 * one of two of a key); so that one bad definition neither breaks the other tasks nor is skipped silently. It is listed
 * as invalid, {@code describeTask} gives its problem (for a definition that cannot be read, {@link #LOAD_PROBLEM}),
 * and a run or call refuses it {@code taskInvalid}. What the parser said goes to the server's log only, as it may echo
 * the definition. It has no steps, inputs or roles; its effect is {@link TaskEffect#external} and its confirm
 * {@link TaskConfirm#human}, the most a task can declare, as nothing more is known of it.
 *
 * <p>Threading: not thread-safe while it is made; immutable after.
 */
public final class UnreadableTask extends TaskMetaData {
	/** What an agent is told of the problem of a task whose definition cannot be read. */
	public static final String LOAD_PROBLEM = "The task's definition cannot be read; the server's log says why";

	/** For serialisation, as its task is serialisable. */
	private static final long serialVersionUID = 2795301853614447112L;

	/** The problem's code, a {@code TaskProblem} code. */
	private final @Nonnull String problemCode;
	/** What an agent is told of the problem. */
	private final @Nonnull String problemMessage;

	/**
	 * Makes the stand-in of a task whose definition cannot be read.
	 *
	 * @param name the task's name, as its file or row names it; never {@code null}
	 */
	public UnreadableTask(@Nonnull String name) {
		this(name, "The task's definition cannot be read.", TaskProblem.LOAD, LOAD_PROBLEM);
	}

	/**
	 * Makes the stand-in of a task that cannot be used for a problem of its own.
	 *
	 * @param name the task's name, as its file or row names it; never {@code null}
	 * @param description what a listing says of the task; never {@code null}
	 * @param problemCode the problem's code, a {@code TaskProblem} code; never {@code null}
	 * @param problemMessage what an agent is told of the problem, never the definition itself; never {@code null}
	 */
	public UnreadableTask(@Nonnull String name, @Nonnull String description, @Nonnull String problemCode, @Nonnull String problemMessage) {
		setName(name);
		setDescription(description);
		setEffect(TaskEffect.external);
		setConfirm(TaskConfirm.human);
		this.problemCode = problemCode;
		this.problemMessage = problemMessage;
	}

	/**
	 * Returns the problem's code.
	 *
	 * @return a {@code TaskProblem} code; never {@code null}
	 */
	public @Nonnull String getProblemCode() {
		return problemCode;
	}

	/**
	 * Returns what an agent is told of the problem.
	 *
	 * @return the message; never {@code null}
	 */
	public @Nonnull String getProblemMessage() {
		return problemMessage;
	}
}
