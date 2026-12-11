package org.skyve.impl.metadata.repository.task;

import org.skyve.impl.util.XMLMetaData;
import org.skyve.metadata.model.Attribute.AttributeType;

import jakarta.annotation.Nonnull;
import jakarta.xml.bind.annotation.XmlType;

/**
 * The type of a task input or output that is not bound to an attribute: the agent service's wire type names
 * (decision 50), each the name of the {@link AttributeType} whose values it carries.
 *
 * <p>Threading: immutable.
 */
@XmlType(namespace = XMLMetaData.TASK_NAMESPACE, name = "inputType")
@SuppressWarnings("java:S115") // the constants are the words a task file's author writes
public enum TaskInputType {
	/** Text. */
	text,
	/** A whole number ({@link Integer}). */
	integer,
	/** A long whole number ({@link Long}). */
	longInteger,
	/** A decimal at scale 2. */
	decimal2,
	/** A decimal at scale 5. */
	decimal5,
	/** A decimal at scale 10. */
	decimal10,
	/** A boolean. */
	bool,
	/** A date. */
	date,
	/** A time of day. */
	time,
	/** A date and time. */
	dateTime,
	/** A file: its name, content type and bytes. */
	content;

	/**
	 * Returns the attribute type of the same name, whose values this type carries.
	 *
	 * @return the attribute type; never {@code null}
	 */
	public @Nonnull AttributeType attributeType() {
		return AttributeType.valueOf(name());
	}
}
