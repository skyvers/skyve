package org.skyve.sail.call;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.function.Function;

import org.skyve.util.JSON;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import org.skyve.sail.PrimeFacesVueListGrid;

/**
 * Checks what a Vue list grid shows, for the parts the list grid steps can't check (its columns, summary footer,
 * paginator, toolbar and their states). Each parameter given is an expectation; the call fails with an
 * {@link AssertionError} that names every one that doesn't hold. With none, it only reads.
 * <ul>
 * <li>{@code columns}: the shown columns' titles, in order (comma separated)</li>
 * <li>{@code rows}: the number of rows on the page</li>
 * <li>{@code empty}: text that the grid's empty message contains</li>
 * <li>{@code footer}: summary cells as {@code Title=value; Title=value}; {@code none} for no footer</li>
 * <li>{@code operator}: {@code Match All} or {@code Match Any}</li>
 * <li>{@code snapshot}: the snapshot its Snapshot button shows ({@code None} for none)</li>
 * <li>{@code newButton}, {@code zoom} (the first row's View Detail): {@code enabled}, {@code disabled} or {@code absent}</li>
 * <li>{@code fab} (a list view's floating New): {@code enabled}, {@code disabled}, {@code hidden} or {@code absent}</li>
 * <li>{@code rowClickZooms}: true if a click on a row opens it</li>
 * <li>{@code filterable}, {@code filtered}, {@code sortable}: column titles; {@code none} for no columns</li>
 * <li>{@code sort}: the sorted columns in sort order, each as {@code Title ascending} or {@code Title descending}; {@code none}</li>
 * <li>{@code selected}: text in the selected row's first cell, or {@code none}</li>
 * <li>{@code toolbar}: {@code row} or {@code stacked}; {@code pager}: {@code centred}, {@code uncentred}, {@code stacked} or
 * {@code compact}</li>
 * <li>{@code page}, {@code pages} (the compact paginator's total), {@code rowsPerPage}</li>
 * <li>{@code summary}: the chosen summary ({@code Count}, {@code Avg}, {@code Sum}, {@code Min}, {@code Max}), or {@code none}</li>
 * <li>{@code chooser}: the column chooser's label</li>
 * <li>{@code error}: text the load error dialog contains, or {@code none}</li>
 * <li>{@code images}: the thumbnails loaded on the page; {@code links}: the Content links</li>
 * <li>{@code header}: a list view's sticky header, {@code inPlace}, {@code pinned} or {@code scrolledAway}</li>
 * <li>{@code absent}: the controls the grid must not show, from {@code chooser}, {@code snapshot}, {@code operator},
 * {@code summary}, {@code paginator}</li>
 * </ul>
 * Plus the grid's names ({@link AbstractVueListGridCall}). Its variable is what the grid shows, as a JSON object with a
 * property for each of the above (see {@link PrimeFacesVueListGrid#state(String)}), for a {@code testScript}.
 */
public final class VueListGridCheck extends AbstractVueListGridCall {
	/** The name of the parameter for the chosen summary. */
	private static final String SUMMARY = "summary";
	/** The name of the parameter for the empty message. */
	private static final String EMPTY = "empty";
	/** The name of the parameter for the summary footer. */
	private static final String FOOTER = "footer";
	/** The name of the parameter for whether a click on a row opens it. */
	private static final String ROWCLICKZOOMS = "rowClickZooms";
	/** The value that expects nothing to be shown. */
	private static final String NONE = "none";
	/** The parameters that are lists of column titles. */
	private static final String[] LISTS = {"columns", "filterable", "filtered", "sortable", "sort"};
	/** The parameters that are compared with the grid's text exactly. */
	private static final String[] TEXTS = {"operator", "snapshot", "newButton", "fab", "zoom", "toolbar", "pager", "page", "pages",
											"rowsPerPage", "chooser", "header"};
	/** The parameters that are compared as text the grid's text contains. */
	private static final String[] CONTAINS = {"selected", "error"};
	/** The parameters that are counts. */
	private static final String[] COUNTS = {"rows", "images", "links"};
	/** The controls that the {@code absent} parameter may name. */
	private static final List<String> CONTROLS = List.of("chooser", "snapshot", "operator", SUMMARY, "paginator");

	/** Takes the expectations and the grid's names. */
	public VueListGridCheck() {
		super(names());
	}

	/**
	 * Takes the expectations, the grid's names, and how to get the grids' driver: for the unit tests.
	 *
	 * @param grids	gives the driver for a leg
	 */
	VueListGridCheck(@Nonnull Function<Context, PrimeFacesVueListGrid> grids) {
		super(grids, names());
	}

	/**
	 * Returns the names of every parameter the call takes besides the grid's names.
	 *
	 * @return the names
	 */
	private static @Nonnull String[] names() {
		List<String> result = new ArrayList<>(List.of(LISTS));
		result.addAll(List.of(TEXTS));
		result.addAll(List.of(CONTAINS));
		result.addAll(List.of(COUNTS));
		result.addAll(List.of(EMPTY, FOOTER, ROWCLICKZOOMS, SUMMARY, "absent"));
		return result.toArray(String[]::new);
	}

	@SuppressWarnings("java:S3776") // reads every expectation, then compares each to the grid's state: a list of independent checks
	@Override
	protected @Nullable String run(@Nonnull SailCallParameters parameters, @Nonnull Grid grid) {
		// Read every expectation before looking at the page
		Map<String, Object> expected = new LinkedHashMap<>();
		for (String name : LISTS) {
			String value = parameters.optional(name);
			if (value != null) {
				expected.put(name, NONE.equalsIgnoreCase(value.trim()) ? List.of() : parameters.list(name));
			}
		}
		for (String name : TEXTS) {
			String value = parameters.optional(name);
			if (value != null) {
				expected.put(name, value.trim());
			}
		}
		for (String name : CONTAINS) {
			String value = parameters.optional(name);
			if (value != null) {
				expected.put(name, value.trim());
			}
		}
		for (String name : COUNTS) {
			if (parameters.optional(name) != null) {
				expected.put(name, Integer.valueOf(parameters.integer(name, 0, 0)));
			}
		}
		String empty = parameters.optional(EMPTY);
		Map<String, String> footer = footer(parameters.optional(FOOTER));
		Boolean rowClickZooms = (parameters.optional(ROWCLICKZOOMS) == null) ? null : Boolean.valueOf(parameters.bool(ROWCLICKZOOMS, false));
		String summary = parameters.optional(SUMMARY);
		List<String> absent = parameters.list("absent");
		for (String control : absent) {
			if (! CONTROLS.contains(control)) {
				throw new IllegalArgumentException(name() + "'s absent takes " + CONTROLS + ", not " + control);
			}
		}

		Map<String, Object> state = grid.driver().state(grid.id());
		List<String> wrong = new ArrayList<>();
		for (Map.Entry<String, Object> expectation : expected.entrySet()) {
			String name = expectation.getKey();
			Object wanted = expectation.getValue();
			Object shown = state.get(name);
			if (List.of(CONTAINS).contains(name)) {
				String text = (String) wanted;
				boolean holds = NONE.equalsIgnoreCase(text) ? (shown == null) : ((shown != null) && shown.toString().contains(text));
				if (! holds) {
					wrong.add(String.format("%s should %s but the grid shows %s", name,
												NONE.equalsIgnoreCase(text) ? "be none" : "contain '" + text + "'", describe(shown)));
				}
			}
			else if (wanted instanceof Integer count) {
				if ((! (shown instanceof Number number)) || (number.intValue() != count.intValue())) {
					wrong.add(String.format("%s should be %s but the grid shows %s", name, count, describe(shown)));
				}
			}
			else if (! Objects.equals(wanted, (shown instanceof List<?> list) ? new ArrayList<>(list) : shown)) {
				wrong.add(String.format("%s should be %s but the grid shows %s", name, describe(wanted), describe(shown)));
			}
		}
		if ((empty != null) && ((state.get(EMPTY) == null) || (! state.get(EMPTY).toString().contains(empty.trim())))) {
			wrong.add(String.format("empty should contain '%s' but the grid shows %s", empty.trim(), describe(state.get(EMPTY))));
		}
		if (footer != null) {
			checkFooter(footer, state.get(FOOTER), wrong);
		}
		if ((rowClickZooms != null) && (! rowClickZooms.equals(state.get(ROWCLICKZOOMS)))) {
			wrong.add(String.format("rowClickZooms should be %s but the grid shows %s", rowClickZooms, describe(state.get(ROWCLICKZOOMS))));
		}
		if (summary != null) {
			String wanted = NONE.equalsIgnoreCase(summary.trim()) ? "" : summary.trim();
			if (! wanted.equals(state.get(SUMMARY))) {
				wrong.add(String.format("summary should be %s but the grid shows %s", wanted.isEmpty() ? NONE : wanted, describe(state.get(SUMMARY))));
			}
		}
		for (String control : absent) {
			Object shown = state.get("paginator".equals(control) ? "page" : control);
			if (shown != null) {
				wrong.add(String.format("the grid should not show its %s, but it shows %s", control, describe(shown)));
			}
		}
		if (! wrong.isEmpty()) {
			throw new AssertionError(name() + " of " + grid.id() + ": " + String.join("; ", wrong));
		}
		return JSON.marshall(state);
	}

	/**
	 * Reads {@code Title=value; Title=value}, or {@code none} for no footer, or null when it is left out.
	 *
	 * @param value	the parameter's value, or null
	 * @return the cells by title; empty for no footer; null if the parameter is left out
	 * @throws IllegalArgumentException	if a pair isn't {@code Title=value}
	 */
	private @Nullable Map<String, String> footer(@Nullable String value) {
		if (value == null) {
			return null;
		}
		Map<String, String> result = new LinkedHashMap<>();
		if (NONE.equalsIgnoreCase(value.trim())) {
			return result;
		}
		for (String pair : value.split(";")) {
			if (! pair.isBlank()) {
				int equals = pair.indexOf('=');
				if (equals <= 0) {
					throw new IllegalArgumentException(name() + "'s footer takes Title=value pairs separated by ';', not '" + pair.trim() + "'");
				}
				result.put(pair.substring(0, equals).trim(), pair.substring(equals + 1).trim());
			}
		}
		return result;
	}

	/**
	 * Adds to a list a message for each footer cell that differs from what is wanted.
	 *
	 * @param wanted	the footer cells wanted, by column title; empty for no footer
	 * @param shown	the footer the grid shows, a map of cells by column title
	 * @param wrong	the messages, to which one is added for each cell that differs
	 */
	private static void checkFooter(@Nonnull Map<String, String> wanted, @Nullable Object shown, @Nonnull List<String> wrong) {
		Map<?, ?> cells = (shown instanceof Map<?, ?> map) ? map : Map.of();
		if (wanted.isEmpty()) {
			if (! cells.isEmpty()) {
				wrong.add("footer should be none but the grid shows " + cells);
			}
			return;
		}
		for (Map.Entry<String, String> cell : wanted.entrySet()) {
			Object value = cells.get(cell.getKey());
			if (! cell.getValue().equals(value)) {
				wrong.add(String.format("footer %s should be %s but the grid shows %s", cell.getKey(), cell.getValue(), describe(value)));
			}
		}
	}

	/**
	 * Describes a value for a message.
	 *
	 * @param value	the value, or null
	 * @return {@code none} for null, {@code []} for an empty list, a string in single quotes, or the value as text
	 */
	private static @Nonnull String describe(@Nullable Object value) {
		if (value == null) {
			return NONE;
		}
		if ((value instanceof List<?> list) && list.isEmpty()) {
			return "[]";
		}
		return (value instanceof String) ? "'" + value + "'" : String.valueOf(value);
	}
}
