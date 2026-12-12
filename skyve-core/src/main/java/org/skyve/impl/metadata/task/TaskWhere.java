package org.skyve.impl.metadata.task;

import java.util.ArrayList;
import java.util.List;

import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.metadata.SerializableMetaData;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.xml.bind.annotation.XmlAttribute;
import jakarta.xml.bind.annotation.XmlElement;
import jakarta.xml.bind.annotation.XmlType;

/**
 * A {@code <where>} filter of a {@code <find>}'s list form: a column, an operator and its values. The one value of an
 * operator other than {@code in} is given by the {@code expression} attribute or by one {@code <value>}; the values of
 * an {@code in} by {@code <value>} children (or by the attribute, for one value). {@code null} and {@code notNull} take
 * none.
 *
 * <p>Threading: not thread-safe; see {@link TaskStatement}.
 */
@XmlType(namespace = XMLMetaData.TASK_NAMESPACE, name = "where")
public class TaskWhere implements SerializableMetaData {
	private static final long serialVersionUID = -2280981512302751493L;

	/** The {@code column} attribute: the binding of the list's column. */
	private String column;

	/** The {@code op} attribute: the operator. */
	private TaskWhereOperator op;

	/** The {@code expression} attribute: an expression giving the one value, or {@code null} for values given by
	 * {@code <value>} children or for an operator with none. */
	private String expression;

	/** The {@code <value>} children: the values, each given by an expression or as plain text. */
	@XmlElement(namespace = XMLMetaData.TASK_NAMESPACE, name = "value")
	private List<TaskWhereValue> values = new ArrayList<>();

	/**
	 * Returns the {@code column} attribute.
	 *
	 * @return the binding of the list's column
	 */
	public @Nonnull String getColumn() {
		return column;
	}

	/**
	 * Sets the {@code column} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param column the binding of the list's column
	 */
	@XmlAttribute(required = true)
	public void setColumn(@Nonnull String column) {
		this.column = UtilImpl.processStringValue(column);
	}

	/**
	 * Returns the {@code op} attribute.
	 *
	 * @return the operator
	 */
	public @Nonnull TaskWhereOperator getOp() {
		return op;
	}

	/**
	 * Sets the {@code op} attribute.
	 *
	 * @param op the operator
	 */
	@XmlAttribute(required = true)
	public void setOp(@Nonnull TaskWhereOperator op) {
		this.op = op;
	}

	/**
	 * Returns the {@code expression} attribute.
	 *
	 * @return an expression giving the value, or {@code null} for an operator that takes none ({@code null},
	 * 			{@code notNull})
	 */
	public @Nullable String getExpression() {
		return expression;
	}

	/**
	 * Sets the {@code expression} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param expression an expression giving the value, or {@code null} for an operator that takes none
	 */
	@XmlAttribute
	public void setExpression(@Nullable String expression) {
		this.expression = UtilImpl.processStringValue(expression);
	}

	/**
	 * Returns the {@code <value>} children.
	 *
	 * @return the values, in order; never {@code null}, and empty when the value is the {@code expression} attribute
	 * 			or the operator takes none
	 */
	public @Nonnull List<TaskWhereValue> getValues() {
		return values;
	}
}
