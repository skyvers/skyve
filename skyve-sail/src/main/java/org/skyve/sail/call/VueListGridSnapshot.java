package org.skyve.sail.call;

import java.util.function.Function;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import org.skyve.sail.PrimeFacesVueListGrid;
import org.skyve.sail.PrimeFacesVueListGrid.Snapshot;

/**
 * Uses a Vue list grid's Snapshot menu as a user does: a snapshot keeps the grid's filters, Match All or Any, shown
 * columns, summary and sort under a name, for the user to apply again.
 * <ul>
 * <li>{@code action} (required): {@code new} saves the grid's state as a snapshot and chooses it; {@code select}
 * applies a snapshot; {@code update} saves the grid's state in the chosen snapshot; {@code delete} deletes a snapshot;
 * {@code none} goes back to the grid's default state</li>
 * <li>{@code name}: the snapshot's name; required except for {@code none}. Use {@code {run}} in it, as snapshots are
 * kept on the server.</li>
 * </ul>
 * Plus the grid's names ({@link AbstractVueListGridCall}). Its variable is the snapshot the grid's Snapshot button
 * shows afterwards ({@code None} for none).
 */
@SuppressWarnings("java:S1192") // a call's parameter names are its published vocabulary, written as scripts write them
public final class VueListGridSnapshot extends AbstractVueListGridCall {
	/** Takes action, name and the grid's names. */
	public VueListGridSnapshot() {
		super("action", "name");
	}

	/**
	 * Takes the same parameters as the public constructor, with how to get the grids' driver: for the unit tests.
	 *
	 * @param grids	gives the driver for a leg
	 */
	VueListGridSnapshot(@Nonnull Function<Context, PrimeFacesVueListGrid> grids) {
		super(grids, "action", "name");
	}

	@Override
	protected @Nullable String run(@Nonnull SailCallParameters parameters, @Nonnull Grid grid) {
		Snapshot action = parameters.requiredChoice("action", Snapshot.class);
		String name = (action == Snapshot.NONE) ? parameters.optional("name") : parameters.required("name");
		if ((action == Snapshot.NONE) && (name != null)) {
			throw new IllegalArgumentException(name() + " takes no name with action none");
		}
		return grid.driver().snapshot(grid.id(), action, name);
	}
}
