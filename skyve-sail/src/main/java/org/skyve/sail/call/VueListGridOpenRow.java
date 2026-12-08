package org.skyve.sail.call;

import java.util.function.Function;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import org.skyve.sail.PrimeFacesVueListGrid;

/**
 * Opens a row of a Vue list grid with a click on the row, as a user does in a grid that opens a row on a click (one
 * with no selected action, whose zooming is not disabled). {@code <listGridZoom/>} presses the row's View Detail
 * button instead. The row's edit view replaces the page: follow the step with {@code <pushEditContext/>} for the row's
 * document, as the executor's contexts don't follow a call.
 * <ul>
 * <li>{@code row}: the row (from 0), or</li>
 * <li>{@code rowContaining}: text in one of the row's cells; one of the two is required</li>
 * </ul>
 * Plus the grid's names ({@link AbstractVueListGridCall}). Its variable is the text of the row's first cell.
 */
public final class VueListGridOpenRow extends AbstractVueListGridCall {
	/** The name of the parameter for text in one of the row's cells. */
	private static final String ROWCONTAINING = "rowContaining";
	/** Takes row, rowContaining and the grid's names. */
	public VueListGridOpenRow() {
		super("row", ROWCONTAINING);
	}

	/**
	 * Takes the same parameters as the public constructor, with how to get the grids' driver: for the unit tests.
	 *
	 * @param grids	gives the driver for a leg
	 */
	VueListGridOpenRow(@Nonnull Function<Context, PrimeFacesVueListGrid> grids) {
		super(grids, "row", ROWCONTAINING);
	}

	@Override
	protected @Nullable String run(@Nonnull SailCallParameters parameters, @Nonnull Grid grid) {
		String containing = parameters.optional(ROWCONTAINING);
		if ((parameters.optional("row") != null) == (containing != null)) {
			throw new IllegalArgumentException(name() + " takes either row or rowContaining");
		}
		int row = parameters.integer("row", 0, 0);
		PrimeFacesVueListGrid driver = grid.driver();
		if (containing != null) {
			row = driver.rowContaining(grid.id(), containing);
			if (row < 0) {
				throw new IllegalStateException(String.format("%s: the Vue list grid %s has no row containing '%s'", name(), grid.id(), containing));
			}
		}
		return driver.openRow(grid.id(), row);
	}
}
