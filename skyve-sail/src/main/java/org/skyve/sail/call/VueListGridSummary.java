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
public final class VueListGridSummary extends AbstractVueListGridCall {
	private static final String SUMMARY = "summary";
	/** The summaries, as the drop down offers them. */
	enum Summary {
		NONE(""),
		COUNT("Count"),
		AVG("Avg"),
		SUM("Sum"),
		MIN("Min"),
		MAX("Max");

		final String label;

		Summary(String label) {
			this.label = label;
		}
	}

	/** Takes summary and the grid's names. */
	public VueListGridSummary() {
		super(SUMMARY);
	}

	/** For the unit tests. */
	VueListGridSummary(@Nonnull Function<Context, PrimeFacesVueListGrid> grids) {
		super(grids, SUMMARY);
	}

	@Override
	protected @Nullable String run(@Nonnull SailCallParameters parameters, @Nonnull Grid grid) {
		Summary summary = parameters.requiredChoice(SUMMARY, Summary.class);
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
