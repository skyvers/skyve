package org.skyve.impl.metadata.task;

import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.metadata.SerializableMetaData;

import jakarta.annotation.Nonnull;
import jakarta.xml.bind.annotation.XmlAttribute;
import jakarta.xml.bind.annotation.XmlType;

/**
 * An {@code <option>} child of an {@code <ask>}: one choice, the code the answer gives the {@code ask}'s variable and
 * the label a person is shown.
 *
 * <p>Threading: not thread-safe; see {@link TaskStatement}.
 */
@XmlType(namespace = XMLMetaData.TASK_NAMESPACE, name = "option")
public class TaskAskOption implements SerializableMetaData {
	private static final long serialVersionUID = -3027419684531190815L;

	/** The {@code code} attribute: what the answer gives the variable. */
	private String code;

	/** The {@code label} attribute: the choice as a person reads it. */
	private String label;

	/**
	 * Returns the {@code code} attribute.
	 *
	 * @return what the answer gives the {@code ask}'s variable
	 */
	public @Nonnull String getCode() {
		return code;
	}

	/**
	 * Sets the {@code code} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param code what the answer gives the {@code ask}'s variable
	 */
	@XmlAttribute(required = true)
	public void setCode(@Nonnull String code) {
		this.code = UtilImpl.processStringValue(code);
	}

	/**
	 * Returns the {@code label} attribute.
	 *
	 * @return the choice as a person reads it, in plain text
	 */
	public @Nonnull String getLabel() {
		return label;
	}

	/**
	 * Sets the {@code label} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param label the choice as a person reads it, in plain text
	 */
	@XmlAttribute(required = true)
	public void setLabel(@Nonnull String label) {
		this.label = UtilImpl.processStringValue(label);
	}
}
