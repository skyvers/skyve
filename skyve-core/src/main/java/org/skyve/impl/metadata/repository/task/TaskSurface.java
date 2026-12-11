package org.skyve.impl.metadata.repository.task;

import org.skyve.impl.util.XMLMetaData;

import jakarta.xml.bind.annotation.XmlType;

/**
 * Where a file task is offered besides the task catalogue. The attribute exists from 3a; 3c gives it its meaning.
 *
 * <p>Threading: immutable.
 */
@XmlType(namespace = XMLMetaData.TASK_NAMESPACE, name = "surface")
@SuppressWarnings("java:S115") // the constants are the words a task file's author writes
public enum TaskSurface {
	/** The task is also an MCP tool of its own, named {@code <module>_<Name>} (3c; file tasks only). */
	tool
}
