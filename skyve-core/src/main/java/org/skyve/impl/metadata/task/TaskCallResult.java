package org.skyve.impl.metadata.task;

import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.metadata.SerializableMetaData;

import jakarta.annotation.Nonnull;
import jakarta.xml.bind.annotation.XmlAttribute;
import jakarta.xml.bind.annotation.XmlType;

/**
 * A {@code <result>} child of a {@code <call>}: one of the callee's outputs, taken into a variable of the caller.
 *
 * <p>Threading: not thread-safe; see {@link TaskStatement}.
 */
@XmlType(namespace = XMLMetaData.TASK_NAMESPACE, name = "result")
public class TaskCallResult implements SerializableMetaData {
	private static final long serialVersionUID = -5300711695232185067L;

	/** The {@code output} attribute: the name of the callee's output. */
	private String output;

	/** The {@code variable} attribute: the caller's variable that takes it. */
	private String variable;

	/**
	 * Returns the {@code output} attribute.
	 *
	 * @return the name of the callee's output
	 */
	public @Nonnull String getOutput() {
		return output;
	}

	/**
	 * Sets the {@code output} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param output the name of the callee's output
	 */
	@XmlAttribute(required = true)
	public void setOutput(@Nonnull String output) {
		this.output = UtilImpl.processStringValue(output);
	}

	/**
	 * Returns the {@code variable} attribute.
	 *
	 * @return the caller's variable that takes the output; an output of the caller of that name is assigned by it
	 */
	public @Nonnull String getVariable() {
		return variable;
	}

	/**
	 * Sets the {@code variable} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param variable the caller's variable that takes the output
	 */
	@XmlAttribute(required = true)
	public void setVariable(@Nonnull String variable) {
		this.variable = UtilImpl.processStringValue(variable);
	}
}
