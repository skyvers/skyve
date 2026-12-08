package org.skyve.sail.call;

import java.util.function.Function;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import org.skyve.sail.PrimeFacesVueListGrid;

/**
 * Checks that a Vue list grid's load error dialog shows (the Warning a grid shows when the server answers its fetch with
 * an error), and presses its Ok, as a user does.
 * <ul>
 * <li>{@code contains}: text the dialog must show</li>
 * </ul>
 * Its variable is the dialog's text. It fails with an {@link AssertionError} if no such dialog shows, or it lacks the text.
 */
public final class VueListGridDismissError extends AbstractVueListGridCall {
	private static final String CONTAINS = "contains";
	/** Takes contains and the grid's names (which it doesn't need: the dialog is the page's). */
	public VueListGridDismissError() {
		super(CONTAINS);
	}

	/** For the unit tests. */
	VueListGridDismissError(@Nonnull Function<Context, PrimeFacesVueListGrid> grids) {
		super(grids, CONTAINS);
	}

	@Override
	protected @Nullable String run(@Nonnull SailCallParameters parameters, @Nonnull Grid grid) {
		String contains = parameters.optional(CONTAINS);
		PrimeFacesVueListGrid driver = grid.driver();
		String result;
		try {
			result = driver.dismissError();
		}
		catch (IllegalStateException e) {
			throw new AssertionError(name() + ": " + e.getMessage(), e);
		}
		if ((contains != null) && (! result.contains(contains.trim()))) {
			throw new AssertionError(String.format("%s: the error dialog should contain '%s' but shows '%s'", name(), contains.trim(), result));
		}
		return result;
	}
}
