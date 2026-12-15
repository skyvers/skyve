package org.skyve.impl.web.service.agent;

import java.util.Deque;

import org.skyve.agent.AgentAnswer;
import org.skyve.agent.TaskEntry;
import org.skyve.impl.metadata.repository.task.TaskScan;
import org.skyve.impl.web.service.agent.TaskInterpreter.Frame;
import org.skyve.impl.web.service.agent.TaskInterpreter.Resume;
import org.skyve.impl.web.service.agent.TaskInterpreter.Wait;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * A task run in the run store ({@link TaskRuns}): what it runs and how far it got, kept in this node's memory while it
 * runs and while it waits, so that a later request resumes it where it stopped. Its interpreter, frames, hosts and
 * caller are the run's own objects, never serialised: what a waiting run keeps is exactly what it had when it stopped.
 *
 * <p>Threading: the store's lock guards {@code busy} and the wait's fields; the run's other state is used only by the
 * request that holds the run ({@link TaskRuns#takeWait}, {@link TaskRuns#takeRun}), one at a time.
 */
final class TaskRun {
	/** The run's id, which its {@code taskRun} starts with. */
	private final @Nonnull String id;
	/** The principal key of the caller that started it. */
	private final @Nonnull String principalKey;
	/** The task, as it was found when the run started: a resumed run never reads the catalogue again for it. */
	private final @Nonnull TaskEntry entry;
	/** The run's {@code taskRun}, as the audit records it: its id, then its task's key. */
	private final @Nonnull String auditTaskRun;
	/** The run's caller. */
	private final @Nonnull TaskCaller caller;
	/** The run's interpreter. */
	private final @Nonnull TaskInterpreter interpreter;
	/** The task level the run was asked for. */
	private final @Nonnull Frame frame;
	/** The task's scan, for a run confirmed {@code human} (what its confirmation shows), else {@code null}. */
	private final @Nullable TaskScan scan;

	/** Whether a request is working on the run. */
	boolean busy = true;
	/** Why the run waits, or {@code null} while it runs. */
	@Nullable Wait wait = null;
	/** Where the run stands while it waits, or {@code null} while it runs. */
	@Nullable Deque<Resume> cursor = null;
	/** The id the runner issued for the wait's question or confirmation, or {@code null} for a preview or none. */
	@Nullable String waitId = null;
	/**
	 * What the run answered when it stopped at its wait (its question, or the confirmation it waits for), or
	 * {@code null} for a preview or while it runs: a retry that answers nothing is answered it again.
	 */
	@Nullable AgentAnswer asked = null;
	/** When the wait expires, in epoch milliseconds. */
	long expires = Long.MAX_VALUE;
	/** The tool of the request the wait answered, which a person's reply must retry, or {@code null} before it is bound. */
	@Nullable String boundTool = null;
	/** The digest of that request's arguments, or {@code null} before it is bound. */
	@Nullable String boundDigest = null;
	/** The digest of the run's open conversations when the person was asked to confirm the run, or {@code null}. */
	@Nullable String digest = null;
	/** What the person is asked to confirm for the run, or {@code null}. */
	@Nullable TaskCaller.Scope shown = null;

	/**
	 * Creates a run, busy, as its request starts it.
	 *
	 * @param id the run's id; never {@code null}
	 * @param entry the task; never {@code null}
	 * @param taskRun the run's {@code taskRun}; never {@code null}
	 * @param caller the run's caller, whose principal's key is the run's; never {@code null}
	 * @param interpreter the run's interpreter; never {@code null}
	 * @param frame the task level the run was asked for; never {@code null}
	 * @param scan the task's scan for a run confirmed {@code human}, else {@code null}
	 */
	TaskRun(@Nonnull String id,
			@Nonnull TaskEntry entry,
			@Nonnull String taskRun,
			@Nonnull TaskCaller caller,
			@Nonnull TaskInterpreter interpreter,
			@Nonnull Frame frame,
			@Nullable TaskScan scan) {
		this.id = id;
		this.principalKey = caller.getPrincipal().key();
		this.entry = entry;
		this.auditTaskRun = taskRun;
		this.caller = caller;
		this.interpreter = interpreter;
		this.frame = frame;
		this.scan = scan;
	}

	/**
	 * Returns the run's id.
	 *
	 * @return the id; never {@code null}
	 */
	@Nonnull String getId() {
		return id;
	}

	/**
	 * Returns the principal key of the caller that started the run.
	 *
	 * @return the key; never {@code null}
	 */
	@Nonnull String getPrincipalKey() {
		return principalKey;
	}

	/**
	 * Returns the task, as found when the run started.
	 *
	 * @return the task; never {@code null}
	 */
	@Nonnull TaskEntry getEntry() {
		return entry;
	}

	/**
	 * Returns the run's {@code taskRun}.
	 *
	 * @return the value; never {@code null}
	 */
	@Nonnull String getTaskRun() {
		return auditTaskRun;
	}

	/**
	 * Returns the run's caller.
	 *
	 * @return the caller; never {@code null}
	 */
	@Nonnull TaskCaller getCaller() {
		return caller;
	}

	/**
	 * Returns the run's interpreter.
	 *
	 * @return the interpreter; never {@code null}
	 */
	@Nonnull TaskInterpreter getInterpreter() {
		return interpreter;
	}

	/**
	 * Returns the task level the run was asked for.
	 *
	 * @return the level; never {@code null}
	 */
	@Nonnull Frame getFrame() {
		return frame;
	}

	/**
	 * Returns the task's scan, for a run confirmed {@code human}.
	 *
	 * @return the scan, or {@code null} for a run confirmed otherwise
	 */
	@Nullable TaskScan getScan() {
		return scan;
	}
}
