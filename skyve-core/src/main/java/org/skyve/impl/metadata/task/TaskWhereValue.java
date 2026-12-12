package org.skyve.impl.metadata.task;

import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.metadata.SerializableMetaData;

import jakarta.annotation.Nullable;
import jakarta.xml.bind.annotation.XmlAttribute;
import jakarta.xml.bind.annotation.XmlType;
import jakarta.xml.bind.annotation.XmlValue;

/**
 * A {@code <value>} of a {@code <where>}: one value of an {@code in}, or the one value of another operator. It is given
 * by an expression, or as plain text, which is a literal and is never evaluated.
 *
 * <p>Threading: not thread-safe; see {@link TaskStatement}.
 */
@XmlType(namespace = XMLMetaData.TASK_NAMESPACE, name = "whereValue")
public class TaskWhereValue implements SerializableMetaData {
	private static final long serialVersionUID = 4127983305918476653L;

	/** The {@code expression} attribute: an expression giving the value, or {@code null} for a plain value. */
	private String expression;

	/** The element's text: a plain value, or {@code null} for one given by an expression. */
	private String text;

	/**
	 * Returns the {@code expression} attribute.
	 *
	 * @return an expression giving the value, or {@code null} for a plain value
	 */
	public @Nullable String getExpression() {
		return expression;
	}

	/**
	 * Sets the {@code expression} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param expression an expression giving the value, or {@code null} for a plain value
	 */
	@XmlAttribute
	public void setExpression(@Nullable String expression) {
		this.expression = UtilImpl.processStringValue(expression);
	}

	/**
	 * Returns the element's text: a plain value, which is a literal and is never evaluated.
	 *
	 * @return the plain value, or {@code null} for one given by an expression
	 */
	public @Nullable String getText() {
		return text;
	}

	/**
	 * Sets the element's text, trimmed, a blank value becoming {@code null}.
	 *
	 * @param text the plain value, or {@code null} for one given by an expression
	 */
	@XmlValue
	public void setText(@Nullable String text) {
		this.text = UtilImpl.processStringValue(text);
	}
}
