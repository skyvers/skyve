package org.skyve.impl.metadata.repository.task;

import org.skyve.impl.util.XMLMetaData;

import jakarta.xml.bind.annotation.XmlType;

/**
 * How a run of a task is confirmed before it commits.
 *
 * <p>In 3a only {@link #none} runs; a task with another value answers {@code unsupported} until 3b.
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
	 * or discard.
	 */
	preview,
	/** The run stops before its first committing statement and asks a person, once. */
	human
}
