package org.skyve.impl.metadata.task;

import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.metadata.SerializableMetaData;

import jakarta.annotation.Nonnull;
import jakarta.xml.bind.annotation.XmlAttribute;
import jakarta.xml.bind.annotation.XmlType;

/**
 * A {@code <with>} child of a {@code <call>}: the value of one of the callee's inputs.
 *
 * <p>Threading: not thread-safe; see {@link TaskStatement}.
 */
@XmlType(namespace = XMLMetaData.TASK_NAMESPACE, name = "with")
public class TaskCallWith implements SerializableMetaData {
	private static final long serialVersionUID = 6081374452040417013L;

	/** The {@code input} attribute: the name of the callee's input. */
	private String input;

	/** The {@code expression} attribute: an expression giving its value, in the caller's scope. */
	private String expression;

	/**
	 * Returns the {@code input} attribute.
	 *
	 * @return the name of the callee's input
	 */
	public @Nonnull String getInput() {
		return input;
	}

	/**
	 * Sets the {@code input} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param input the name of the callee's input
	 */
	@XmlAttribute(required = true)
	public void setInput(@Nonnull String input) {
		this.input = UtilImpl.processStringValue(input);
	}

	/**
	 * Returns the {@code expression} attribute.
	 *
	 * @return an expression giving the input's value, evaluated in the caller's scope
	 */
	public @Nonnull String getExpression() {
		return expression;
	}

	/**
	 * Sets the {@code expression} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param expression an expression giving the input's value, evaluated in the caller's scope
	 */
	@XmlAttribute(required = true)
	public void setExpression(@Nonnull String expression) {
		this.expression = UtilImpl.processStringValue(expression);
	}
}
