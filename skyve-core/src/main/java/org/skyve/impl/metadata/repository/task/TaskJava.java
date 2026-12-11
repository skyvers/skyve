package org.skyve.impl.metadata.repository.task;

import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.metadata.SerializableMetaData;

import jakarta.annotation.Nonnull;
import jakarta.xml.bind.annotation.XmlAttribute;
import jakarta.xml.bind.annotation.XmlType;

/**
 * A task's {@code <java>}: the class that implements the task in place of {@code <steps>}
 * ({@link org.skyve.metadata.task.TaskImplementation}). Only a file task may have one.
 *
 * <p>Threading: not thread-safe; see {@link TaskMetaData}.
 */
@XmlType(namespace = XMLMetaData.TASK_NAMESPACE, name = "java")
public class TaskJava implements SerializableMetaData {
	private static final long serialVersionUID = 4371063946566862712L;

	/** The {@code className} attribute: the implementing class's fully qualified name. */
	private String className;

	/**
	 * Returns the {@code className} attribute.
	 *
	 * @return the implementing class's fully qualified name
	 */
	public @Nonnull String getClassName() {
		return className;
	}

	/**
	 * Sets the {@code className} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param className the implementing class's fully qualified name
	 */
	@XmlAttribute(required = true)
	public void setClassName(@Nonnull String className) {
		this.className = UtilImpl.processStringValue(className);
	}
}
