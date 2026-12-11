package org.skyve.impl.metadata.repository.task;

import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.metadata.SerializableMetaData;

import jakarta.annotation.Nonnull;
import jakarta.xml.bind.annotation.XmlAttribute;
import jakarta.xml.bind.annotation.XmlType;

/**
 * A {@code <role>} of a task's {@code <roles>}: a role of the task's module that sees the task in the catalogue.
 *
 * <p>Threading: not thread-safe; see {@link TaskMetaData}.
 */
@XmlType(namespace = XMLMetaData.TASK_NAMESPACE, name = "role")
public class TaskRole implements SerializableMetaData {
	private static final long serialVersionUID = -1755049640779300542L;

	/** The {@code name} attribute: the role's name in the task's module. */
	private String name;

	/**
	 * Returns the {@code name} attribute.
	 *
	 * @return the role's name in the task's module
	 */
	public @Nonnull String getName() {
		return name;
	}

	/**
	 * Sets the {@code name} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param name the role's name in the task's module
	 */
	@XmlAttribute(required = true)
	public void setName(@Nonnull String name) {
		this.name = UtilImpl.processStringValue(name);
	}
}
