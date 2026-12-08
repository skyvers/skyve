package org.skyve.sail.call;

import java.util.function.Function;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import org.skyve.sail.PrimeFacesVueListGrid;

/**
 * Chooses whether a Vue list grid's rows match all of its column filters or any of them, with the drop down in its
 * toolbar, as a user does. A grid with filters fetches its rows again.
 * <p>
 * {@code <listGridFilter/>} refuses to filter a grid that matches any (its filters would not be ANDed), so filter the
 * columns first, then choose {@code any}.
 * <ul>
 * <li>{@code match}: {@code all} or {@code any} (required)</li>
 * </ul>
 * Plus the grid's names ({@link AbstractVueListGridCall}). Its variable is what the drop down shows afterwards.
 */
@SuppressWarnings("java:S1192") // a call's parameter names are its published vocabulary, written as scripts write them
public final class VueListGridOperator extends AbstractVueListGridCall {
	/** The choices. */
	enum Match {
		/** Matches all of the column filters. */
		ALL,
		/** Matches any of the column filters. */
		ANY
	}

	/** Takes match and the grid's names. */
	public VueListGridOperator() {
		super("match");
	}

	/**
	 * Takes the same parameters as the public constructor, with how to get the grids' driver: for the unit tests.
	 *
	 * @param grids	gives the driver for a leg
	 */
	VueListGridOperator(@Nonnull Function<Context, PrimeFacesVueListGrid> grids) {
		super(grids, "match");
	}

	@Override
	protected @Nullable String run(@Nonnull SailCallParameters parameters, @Nonnull Grid grid) {
		Match match = parameters.requiredChoice("match", Match.class);
		PrimeFacesVueListGrid driver = grid.driver();
		driver.operator(grid.id(), match == Match.ANY);
		return String.valueOf(driver.state(grid.id()).get("operator"));
	}
}
