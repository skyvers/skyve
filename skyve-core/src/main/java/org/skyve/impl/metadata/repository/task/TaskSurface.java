package org.skyve.impl.metadata.repository.task;

import org.skyve.impl.util.XMLMetaData;

import jakarta.xml.bind.annotation.XmlType;

/**
 * Where a file task is offered besides the task catalogue. A file task may declare it, but nothing offers a task
 * elsewhere yet; a stored task may not declare it.
 *
 * <p>Threading: immutable.
 */
@XmlType(namespace = XMLMetaData.TASK_NAMESPACE, name = "surface")
@SuppressWarnings("java:S115") // the constants are the words a task file's author writes
public enum TaskSurface {
	/** Reserved for offering the task as an MCP tool of its own, named {@code <module>_<Name>}; file tasks only. */
	tool
}
