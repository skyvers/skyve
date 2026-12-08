package org.skyve.sail.call;

import java.util.function.Function;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import org.skyve.sail.PrimeFacesVueListGrid;

/**
 * Right clicks a row of a Vue list grid, as a user does, and chooses an item of its context menu, or reads the menu and
 * closes it.
 * <ul>
 * <li>{@code row}: the row (from 0), or</li>
 * <li>{@code rowContaining}: text in one of the row's cells; one of the two is required</li>
 * <li>{@code item}: {@code View Detail}, which opens the row's edit view in this window (follow the step with
 * {@code <pushEditContext/>} for the row's document, as the executor's contexts don't follow a call), or {@code Popout Detail}, which opens it in a new tab
 * ({@link CheckOpenedTab} checks it); left out, the menu is read and closed</li>
 * <li>{@code expected}: the menu's items, as the variable gives them; the call fails if the menu differs</li>
 * </ul>
 * Plus the grid's names ({@link AbstractVueListGridCall}). Its variable is the menu's items, comma separated, each
 * followed by {@code (disabled)} when it is disabled; or {@code none} when the row shows no context menu (the grid has
 * none, as one that continues the conversation).
 */
public final class VueListGridContextMenu extends AbstractVueListGridCall {
	/** The name of the parameter for the menu items expected. */
	private static final String EXPECTED = "expected";
	/** The name of the parameter for text in one of the row's cells. */
	private static final String ROWCONTAINING = "rowContaining";
	/** Takes row, rowContaining, item, expected and the grid's names. */
	public VueListGridContextMenu() {
		super("row", ROWCONTAINING, "item", EXPECTED);
	}

	/**
	 * Takes row, rowContaining, item, expected and the grid's names, with how to get the grids' driver: for the unit tests.
	 *
	 * @param grids	gives the driver for a leg
	 */
	VueListGridContextMenu(@Nonnull Function<Context, PrimeFacesVueListGrid> grids) {
		super(grids, "row", ROWCONTAINING, "item", EXPECTED);
	}

	@Override
	protected @Nullable String run(@Nonnull SailCallParameters parameters, @Nonnull Grid grid) {
		String containing = parameters.optional(ROWCONTAINING);
		boolean byNumber = parameters.optional("row") != null;
		if (byNumber == (containing != null)) {
			throw new IllegalArgumentException(name() + " takes either row or rowContaining");
		}
		int row = parameters.integer("row", 0, 0);
		String item = parameters.optional("item");
		String expected = parameters.optional(EXPECTED);
		if (containing != null) {
			row = grid.driver().rowContaining(grid.id(), containing);
			if (row < 0) {
				throw new IllegalStateException(String.format("%s: the Vue list grid %s has no row containing '%s'", name(), grid.id(), containing));
			}
		}
		String result = grid.driver().contextMenu(grid.id(), row, item);
		if ((expected != null) && (! expected.trim().equals(result))) {
			throw new AssertionError(String.format("%s: the context menu of row %d of %s should offer %s but offers %s",
														name(), Integer.valueOf(row), grid.id(), expected.trim(), result));
		}
		return result;
	}
}
