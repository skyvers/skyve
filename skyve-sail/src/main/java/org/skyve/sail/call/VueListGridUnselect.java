package org.skyve.sail.call;

import java.util.function.Function;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import org.skyve.sail.PrimeFacesVueListGrid;

/**
 * Unselects the selected row of a Vue list grid with a selected action, as a user does, with a click on it: the grid
 * runs its selected action with no row, which clears its {@code selectedIdBinding}. {@code <listGridSelect/>} selects a
 * row; nothing else unselects one in PrimeFaces.
 * <p>
 * Takes the grid's names ({@link AbstractVueListGridCall}). Its variable is the first cell of the row that was selected.
 */
public final class VueListGridUnselect extends AbstractVueListGridCall {
	/** Takes the grid's names. */
	public VueListGridUnselect() {
		super();
	}

	/**
	 * Takes the same parameters as the public constructor, with how to get the grids' driver: for the unit tests.
	 *
	 * @param grids	gives the driver for a leg
	 */
	VueListGridUnselect(@Nonnull Function<Context, PrimeFacesVueListGrid> grids) {
		super(grids);
	}

	@Override
	protected @Nullable String run(@Nonnull SailCallParameters parameters, @Nonnull Grid grid) {
		return grid.driver().unselect(grid.id());
	}
}
