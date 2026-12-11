package org.skyve.impl.web.service.agent;

import java.util.regex.Pattern;

import org.skyve.impl.metadata.repository.task.TaskConfirm;
import org.skyve.impl.metadata.repository.task.TaskEffect;
import org.skyve.impl.metadata.repository.task.TaskMetaData;

import jakarta.annotation.Nonnull;

/**
 * The catalogue's stand-in for a task whose file the repository cannot read (not well formed, not valid against
 * {@code task.xsd}, or naming another task), so that one bad file neither breaks its module's other tasks nor is
 * skipped silently: it is listed {@value AgentToolNames#INVALID_KEY}, {@code describeTask} gives its load error as a
 * problem, and a run or call refuses it {@value DefaultTaskRunner#TASK_INVALID}. It has no steps, inputs or roles; its
 * effect is {@link TaskEffect#external} and its confirm {@link TaskConfirm#human}, the most a task can declare, as
 * nothing is known of it.
 *
 * <p>Threading: not thread-safe while it is made; immutable after.
 */
final class UnreadableTask extends TaskMetaData {
	/** For serialisation, as its task is serialisable. */
	private static final long serialVersionUID = 2795301853614447112L;

	/**
	 * A path's directories in a load error, up to the file's name, which an agent is not told: a path starts the
	 * message or follows white space, so a URL's slashes are left alone.
	 */
	private static final Pattern DIRECTORIES = Pattern.compile("(?<=^|\\s)(?:[A-Za-z]:)?[/\\\\](?:[^\\s/\\\\:]+[/\\\\])+");

	/** What the repository said when it could not read the file, without the file's directories. */
	private final @Nonnull String loadError;

	/**
	 * Makes the stand-in of a task whose file cannot be read.
	 *
	 * @param name the task's name, as its file names it; never {@code null}
	 * @param error what the repository said, whose directories are left out; never {@code null}
	 */
	UnreadableTask(@Nonnull String name, @Nonnull String error) {
		setName(name);
		setDescription("The task's file cannot be read.");
		setEffect(TaskEffect.external);
		setConfirm(TaskConfirm.human);
		loadError = DIRECTORIES.matcher(error).replaceAll("");
	}

	/**
	 * Returns what the repository said when it could not read the file, without the file's directories.
	 *
	 * @return the error; never {@code null}
	 */
	@Nonnull String getLoadError() {
		return loadError;
	}
}
