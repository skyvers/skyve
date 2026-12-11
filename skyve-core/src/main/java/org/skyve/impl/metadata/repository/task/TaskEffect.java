package org.skyve.impl.metadata.repository.task;

import org.skyve.impl.util.XMLMetaData;

import jakarta.xml.bind.annotation.XmlType;

/**
 * What a task can do to data, in increasing order: a task declares one value, at least the strongest effect its steps
 * can have, so that {@link #compareTo(Enum)} orders them ({@code reads} &lt; {@code creates} &lt; {@code updates}
 * &lt; {@code deletes} &lt; {@code external}).
 *
 * <p>The effect a task's steps derive: {@code new} then {@code save} or {@code ok}, {@link #creates}; {@code open}
 * then {@code save} or {@code ok}, {@link #updates}; {@code action}, at least {@link #updates}, and {@link #external}
 * when its agent policy is {@code human}; {@code delete}, {@link #deletes}; {@code call}, the callee's. A task whose
 * effect is {@link #deletes} or {@link #external} needs {@code confirm="human"}.
 *
 * <p>Threading: immutable.
 */
@XmlType(namespace = XMLMetaData.TASK_NAMESPACE, name = "effect")
@SuppressWarnings("java:S115") // the constants are the words a task file's author writes
public enum TaskEffect {
	/** Reads only. */
	reads,
	/** Creates records. */
	creates,
	/** Updates records, or runs an action. */
	updates,
	/** Deletes records. */
	deletes,
	/** Has an effect outside the records, such as an action with the {@code human} agent policy. */
	external
}
