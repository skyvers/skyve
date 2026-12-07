package org.skyve.sail.call;

import java.util.function.Function;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import org.skyve.sail.PrimeFacesVueListGrid;

/**
 * Adds a rule to a column's filter of a Vue list grid, in the column's filter menu, as a user does: a column's filter
 * can have several rules, which its rows match all of or any of. {@code <listGridFilter/>} sets a column's first rule
 * (and replaces the column's filter); this adds the next.
 * <ul>
 * <li>{@code column}: the column's binding, as {@code <listGridFilter/>} takes it (required); the column must be
 * filtered already</li>
 * <li>{@code matchMode}: the new rule's match mode, as its menu shows it, such as {@code Equals} or {@code Contains}
 * (required)</li>
 * <li>{@code value}: the new rule's value, typed into its text input: for text and number columns (required)</li>
 * <li>{@code match}: {@code all} or {@code any}, chosen for the column's rules first; left out, it is left as it is</li>
 * </ul>
 * Plus the grid's names ({@link AbstractVueListGridCall}). No variable.
 */
public final class VueListGridFilterRule extends AbstractVueListGridCall {
	/** Takes column, matchMode, value, match and the grid's names. */
	public VueListGridFilterRule() {
		super("column", "matchMode", "value", "match");
	}

	/** For the unit tests. */
	VueListGridFilterRule(@Nonnull Function<Context, PrimeFacesVueListGrid> grids) {
		super(grids, "column", "matchMode", "value", "match");
	}

	@Override
	protected @Nullable String run(@Nonnull SailCallParameters parameters, @Nonnull Grid grid) {
		String column = parameters.required("column").trim();
		String matchMode = parameters.required("matchMode").trim();
		String value = parameters.required("value");
		String match = (parameters.optional("match") == null) ?
							null :
							((parameters.requiredChoice("match", VueListGridOperator.Match.class) == VueListGridOperator.Match.ANY) ? "Match Any" : "Match All");
		grid.driver().addFilterRule(grid.id(), column, match, matchMode, value);
		return null;
	}
}
