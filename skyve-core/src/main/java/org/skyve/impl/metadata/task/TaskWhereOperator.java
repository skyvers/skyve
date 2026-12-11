package org.skyve.impl.metadata.task;

import org.skyve.impl.util.XMLMetaData;

import jakarta.annotation.Nonnull;
import jakarta.xml.bind.annotation.XmlEnum;
import jakarta.xml.bind.annotation.XmlEnumValue;
import jakarta.xml.bind.annotation.XmlType;

/**
 * The operator of a {@code <find>}'s {@code <where>} filter: the filter operators of the agent's {@code query} tool,
 * by the code that tool's input schema lists, so that a task's list form filters as an agent's {@code query} call does.
 *
 * <p>The codes are the agent service's ({@code FilterOp} in skyve-web); the runner maps one to the other by
 * {@link #code()}.
 *
 * <p>Threading: immutable.
 */
@XmlType(namespace = XMLMetaData.TASK_NAMESPACE, name = "whereOperator")
@XmlEnum
public enum TaskWhereOperator {
	/** The column equals the value. */
	@XmlEnumValue("equals")
	EQUALS("equals"),
	/** The column has no value, or does not equal the value. */
	@XmlEnumValue("notEquals")
	NOT_EQUALS("notEquals"),
	/** The column is greater than the value. */
	@XmlEnumValue("greaterThan")
	GREATER_THAN("greaterThan"),
	/** The column is greater than or equal to the value. */
	@XmlEnumValue("greaterThanOrEqualTo")
	GREATER_THAN_OR_EQUAL_TO("greaterThanOrEqualTo"),
	/** The column is less than the value. */
	@XmlEnumValue("lessThan")
	LESS_THAN("lessThan"),
	/** The column is less than or equal to the value. */
	@XmlEnumValue("lessThanOrEqualTo")
	LESS_THAN_OR_EQUAL_TO("lessThanOrEqualTo"),
	/** The column's text contains the value. */
	@XmlEnumValue("contains")
	CONTAINS("contains"),
	/** The column's text starts with the value. */
	@XmlEnumValue("startsWith")
	STARTS_WITH("startsWith"),
	/** The column's text ends with the value. */
	@XmlEnumValue("endsWith")
	ENDS_WITH("endsWith"),
	/** The column is null; takes no value. */
	@XmlEnumValue("null")
	NULL("null"),
	/** The column is not null; takes no value. */
	@XmlEnumValue("notNull")
	NOT_NULL("notNull"),
	/** The column equals one of a list of values. */
	@XmlEnumValue("in")
	IN("in");

	/** The operator's code, as the task file and the {@code query} tool name it. */
	private final @Nonnull String code;

	/**
	 * Creates an operator.
	 *
	 * @param code the operator's code; never {@code null}
	 */
	TaskWhereOperator(@Nonnull String code) {
		this.code = code;
	}

	/**
	 * Returns the operator's code, as the task file and the {@code query} tool name it.
	 *
	 * @return the code; never {@code null}
	 */
	public @Nonnull String code() {
		return code;
	}
}
