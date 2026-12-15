package org.skyve.impl.metadata.repository.task;

import org.skyve.impl.util.XMLMetaData;

import jakarta.xml.bind.annotation.XmlType;

/**
 * How a run of a task is confirmed before it commits.
 *
 * <p>A run confirmed {@link #preview} or {@link #human} stops before its first committing statement ({@code save},
 * {@code ok}, {@code delete} or {@code action}), or before the first hold met before it, and waits there in the task
 * runner's run store. A {@code call} of a task confirmed more strongly than the running task ({@code none} &lt;
 * {@code preview} &lt; {@code human}) is refused {@code unsupported}.
 *
 * <p>Threading: immutable.
 */
@XmlType(namespace = XMLMetaData.TASK_NAMESPACE, name = "confirm")
@SuppressWarnings("java:S115") // the constants are the words a task file's author writes
public enum TaskConfirm {
	/** The run is not confirmed: the default. */
	none,
	/**
	 * The run stops before its first committing statement and answers its pending changes, for the caller to commit
	 * or discard ({@code endTask}).
	 */
	preview,
	/**
	 * The run stops before its first committing statement and asks a person, once, showing the pending changes, the
	 * confirmation texts and the {@code human} actions the rest of the run may reach; each delete is still asked as it
	 * is met.
	 */
	human
}
