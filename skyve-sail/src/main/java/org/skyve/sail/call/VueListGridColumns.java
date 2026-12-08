package org.skyve.sail.call;

import java.util.List;
import java.util.function.Function;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import org.skyve.sail.PrimeFacesVueListGrid;

/**
 * Shows exactly the named columns of a Vue list grid with its column chooser, as a user ticks and unticks them.
 * <ul>
 * <li>{@code show}: the titles of the columns to show, comma separated; or</li>
 * <li>{@code reset}: {@code true} to untick every column, so that the grid shows its default columns (those its query
 * doesn't hide)</li>
 * </ul>
 * One of the two is required. Plus the grid's names ({@link AbstractVueListGridCall}). Its variable is the titles of
 * the columns shown afterwards, in order, comma separated.
 */
@SuppressWarnings("java:S1192") // a call's parameter names are its published vocabulary, written as scripts write them
public final class VueListGridColumns extends AbstractVueListGridCall {
	/** Takes show or reset, and the grid's names. */
	public VueListGridColumns() {
		super("show", "reset");
	}

	/**
	 * Takes show or reset, and the grid's names, with how to get the grids' driver: for the unit tests.
	 *
	 * @param grids	gives the driver for a leg
	 */
	VueListGridColumns(@Nonnull Function<Context, PrimeFacesVueListGrid> grids) {
		super(grids, "show", "reset");
	}

	@Override
	protected @Nullable String run(@Nonnull SailCallParameters parameters, @Nonnull Grid grid) {
		List<String> show = parameters.list("show");
		boolean reset = parameters.bool("reset", false);
		if (show.isEmpty() == (! reset)) {
			throw new IllegalArgumentException(name() + " takes either show (the columns' titles) or reset=true");
		}
		return String.join(", ", grid.driver().showColumns(grid.id(), show));
	}
}
