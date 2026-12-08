package org.skyve.sail.call;

import java.util.Arrays;
import java.util.function.Function;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import org.skyve.sail.PrimeFacesVueListGrid;
import org.skyve.sail.PrimeFacesVueListGrid.Page;

/**
 * Moves a Vue list grid through its pages, or changes how many rows a page shows, with its paginator, as a user does.
 * The list grid steps find rows only on the page the grid shows.
 * <ul>
 * <li>{@code rowsPerPage}: 5, 10, 25, 50, 75 or 100; chosen first</li>
 * <li>{@code page}: {@code first}, {@code previous}, {@code next}, {@code last}, or a page's number, whose link the
 * paginator must show</li>
 * </ul>
 * One or both is required. Plus the grid's names ({@link AbstractVueListGridCall}). Its variable is the page the grid
 * shows afterwards.
 */
@SuppressWarnings("java:S1192") // a call's parameter names are its published vocabulary, written as scripts write them
public final class VueListGridPage extends AbstractVueListGridCall {
	/** The numbers of rows a page may show. */
	private static final int[] ROWS_PER_PAGE = {5, 10, 25, 50, 75, 100};

	/** Takes page, rowsPerPage and the grid's names. */
	public VueListGridPage() {
		super("page", "rowsPerPage");
	}

	/**
	 * Takes the same parameters as the public constructor, with how to get the grids' driver: for the unit tests.
	 *
	 * @param grids	gives the driver for a leg
	 */
	VueListGridPage(@Nonnull Function<Context, PrimeFacesVueListGrid> grids) {
		super(grids, "page", "rowsPerPage");
	}

	@Override
	protected @Nullable String run(@Nonnull SailCallParameters parameters, @Nonnull Grid grid) {
		String pageValue = parameters.optional("page");
		int rows = parameters.integer("rowsPerPage", 0, 0);
		if ((pageValue == null) && (rows == 0)) {
			throw new IllegalArgumentException(name() + " takes page, rowsPerPage or both");
		}
		if ((rows != 0) && Arrays.stream(ROWS_PER_PAGE).noneMatch(r -> r == rows)) {
			throw new IllegalArgumentException(name() + "'s rowsPerPage is one of 5, 10, 25, 50, 75 or 100, not " + rows);
		}
		Page page = null;
		int number = 0;
		if (pageValue != null) {
			String trimmed = pageValue.trim();
			if (trimmed.chars().allMatch(Character::isDigit)) {
				page = Page.NUMBER;
				number = parameters.integer("page", 1, 1);
			}
			else {
				page = parameters.choice("page", Page.class, Page.FIRST);
				if (page == Page.NUMBER) {
					throw new IllegalArgumentException(name() + "'s page is first, previous, next, last or a page's number");
				}
			}
		}
		PrimeFacesVueListGrid driver = grid.driver();
		if (rows != 0) {
			driver.rowsPerPage(grid.id(), rows);
		}
		if (page != null) {
			driver.page(grid.id(), page, number);
		}
		return String.valueOf(driver.state(grid.id()).get("page"));
	}
}
