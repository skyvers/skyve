package org.skyve.sail.call;

import java.util.Comparator;
import java.util.List;
import java.util.Map;
import java.util.function.Function;
import java.util.stream.Collectors;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import org.skyve.sail.PrimeFacesVueListGrid;

/**
 * Chooses a Vue list grid's summary, in the drop down at the start of its paginator, as a user does; the grid fetches
 * its rows again with the summary in its footer.
 * <ul>
 * <li>{@code summary}: {@code none}, {@code count}, {@code avg}, {@code sum}, {@code min} or {@code max} (required)</li>
 * </ul>
 * Plus the grid's names ({@link AbstractVueListGridCall}). Its variable is the footer afterwards, as
 * {@code Title=value; Title=value}, the form {@link VueListGridCheck}'s footer takes.
 */
@SuppressWarnings("java:S1192") // a call's parameter names are its published vocabulary, written as scripts write them
public final class VueListGridSummary extends AbstractVueListGridCall {
	/** The summaries, as the drop down offers them. */
	enum Summary {
		/** No summary. */
		NONE(""),
		/** The count of rows. */
		COUNT("Count"),
		/** The average. */
		AVG("Avg"),
		/** The sum. */
		SUM("Sum"),
		/** The minimum. */
		MIN("Min"),
		/** The maximum. */
		MAX("Max");

		/** The text the drop down shows for the summary. */
		final String label;

		/**
		 * Makes a summary.
		 *
		 * @param label	the text the drop down shows for the summary
		 */
		Summary(String label) {
			this.label = label;
		}
	}

	/** Takes summary and the grid's names. */
	public VueListGridSummary() {
		super("summary");
	}

	/**
	 * Takes the same parameters as the public constructor, with how to get the grids' driver: for the unit tests.
	 *
	 * @param grids	gives the driver for a leg
	 */
	VueListGridSummary(@Nonnull Function<Context, PrimeFacesVueListGrid> grids) {
		super(grids, "summary");
	}

	@Override
	protected @Nullable String run(@Nonnull SailCallParameters parameters, @Nonnull Grid grid) {
		Summary summary = parameters.requiredChoice("summary", Summary.class);
		PrimeFacesVueListGrid driver = grid.driver();
		driver.summary(grid.id(), summary.label);
		Map<String, Object> state = driver.state(grid.id());
		if (! (state.get("footer") instanceof Map<?, ?> cells)) {
			return "";
		}
		// The cells in the order of the grid's columns (the browser gives them in no order)
		List<?> columns = (state.get("columns") instanceof List<?> list) ? list : List.of();
		return cells.entrySet()
						.stream()
						.sorted(Comparator.comparingInt(e -> columns.indexOf(e.getKey())))
						.map(e -> e.getKey() + "=" + e.getValue())
						.collect(Collectors.joining("; "));
	}
}
