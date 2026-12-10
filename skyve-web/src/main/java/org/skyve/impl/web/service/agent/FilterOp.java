package org.skyve.impl.web.service.agent;

import java.util.ArrayList;
import java.util.List;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The filter operators of the {@value AgentToolNames#QUERY} tool, each with the code its input schema lists and a call
 * names, so that the schema and the parsing of a call cannot disagree.
 *
 * <p>On a date-time or timestamp column, a date value ({@code yyyy-MM-dd}) makes equals, notEquals and the four
 * comparisons compare with that whole day, as the browsers' list grids filter a date-time shown as a date
 * ({@link AgentQuery}).
 *
 * <p>Threading: immutable.
 */
public enum FilterOp {
	/** The column equals the value. */
	EQUALS("equals"),
	/**
	 * The column has no value, or does not equal the value, as a browser's list grid negates a filter (a row with no
	 * value does not equal it); add {@link #NOT_NULL} to leave out the rows with no value.
	 */
	NOT_EQUALS("notEquals"),
	/** The column is greater than the value. */
	GREATER_THAN("greaterThan"),
	/** The column is greater than or equal to the value. */
	GREATER_THAN_OR_EQUAL_TO("greaterThanOrEqualTo"),
	/** The column is less than the value. */
	LESS_THAN("lessThan"),
	/** The column is less than or equal to the value. */
	LESS_THAN_OR_EQUAL_TO("lessThanOrEqualTo"),
	/** The column's text contains the value. */
	CONTAINS("contains"),
	/** The column's text starts with the value. */
	STARTS_WITH("startsWith"),
	/** The column's text ends with the value. */
	ENDS_WITH("endsWith"),
	/** The column is null; takes no value. */
	NULL("null"),
	/** The column is not null; takes no value. */
	NOT_NULL("notNull"),
	/** The column equals one of an array of values. */
	IN("in");

	/** The operator's code, as a call names it. */
	private final @Nonnull String code;

	/**
	 * Creates an operator.
	 *
	 * @param code the operator's code; never {@code null}
	 */
	FilterOp(@Nonnull String code) {
		this.code = code;
	}

	/**
	 * Returns the operator's code, as a call names it.
	 *
	 * @return the code; never {@code null}
	 */
	public @Nonnull String code() {
		return code;
	}

	/**
	 * Returns the operator with a code.
	 *
	 * <p>Complexity: O(n) time, where n is the number of operators.
	 *
	 * @param code the code a call named; never {@code null}
	 * @return the operator, or {@code null} if there is none with that code
	 */
	static @Nullable FilterOp of(@Nonnull String code) {
		for (FilterOp op : values()) {
			if (op.code.equals(code)) {
				return op;
			}
		}
		return null;
	}

	/**
	 * Returns the operators' codes, in declaration order, as the input schema lists them.
	 *
	 * @return a new list; never {@code null}
	 */
	static @Nonnull List<String> codes() {
		FilterOp[] ops = values();
		List<String> result = new ArrayList<>(ops.length);
		for (FilterOp op : ops) {
			result.add(op.code);
		}
		return result;
	}
}
