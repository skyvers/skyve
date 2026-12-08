package org.skyve.sail.call;

import java.util.Arrays;
import java.util.function.Function;
import java.util.stream.Stream;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import org.skyve.sail.PrimeFacesSelenide;
import org.skyve.sail.PrimeFacesVueListGrid;

/**
 * The base of the calls that drive or check a Vue list grid (skyve-vue's list grid, which renders PrimeFaces list
 * views and list grids): the parts of it that the list grid steps don't reach.
 * <p>
 * Each takes the grid's names as the list grid steps take them, all optional:
 * <ul>
 * <li>{@code query}: the grid's query (with {@code module}, if two modules have one of that name);</li>
 * <li>{@code model} and {@code document}: the grid's model, and the document it belongs to;</li>
 * <li>{@code document} alone: a grid of the document with no query or model, such as its list view;</li>
 * <li>none: the page's only Vue list grid.</li>
 * </ul>
 * The grid is looked for when the call first uses it, after it has read its own parameters, so a mistake in them fails
 * the same way whatever the page shows. Runs in a PrimeFaces leg only.
 * <p>
 * Threading: the executor makes a new instance for each step; an instance is thread-confined.
 */
public abstract class AbstractVueListGridCall extends AbstractSailCall {
	/** The names that find the grid: module, document, query and model. */
	private static final String[] GRID_NAMES = {"module", "document", "query", "model"};

	/** Gives the grids' driver for a leg. */
	private final Function<Context, PrimeFacesVueListGrid> grids;

	/**
	 * Names the parameters the call takes besides the grid's names.
	 *
	 * @param parameterNames	the call's own parameters
	 */
	protected AbstractVueListGridCall(@Nonnull String... parameterNames) {
		this(AbstractVueListGridCall::grids, parameterNames);
	}

	/**
	 * Names the call's own parameters, and how it gets the grids' driver: for the calls' unit tests.
	 *
	 * @param grids	gives the driver for a leg
	 * @param parameterNames	the call's own parameters
	 */
	AbstractVueListGridCall(@Nonnull Function<Context, PrimeFacesVueListGrid> grids, @Nonnull String... parameterNames) {
		super(Stream.concat(Arrays.stream(GRID_NAMES), Arrays.stream(parameterNames)).toArray(String[]::new));
		this.grids = grids;
	}

	/**
	 * Makes the driver of the leg's Vue list grids.
	 *
	 * @param context	the leg
	 * @return the driver
	 * @throws IllegalStateException	if the leg is not PrimeFaces
	 */
	private static @Nonnull PrimeFacesVueListGrid grids(@Nonnull Context context) {
		if (context.selenide() instanceof PrimeFacesSelenide selenide) {
			return new PrimeFacesVueListGrid(selenide);
		}
		throw new IllegalStateException("A Vue list grid is in PrimeFaces only, but this leg runs " + context.selenide().getClass().getSimpleName());
	}

	@Override
	protected final @Nullable String run(@Nonnull SailCallParameters parameters, @Nonnull Context context) throws Exception {
		Grid grid = new Grid(parameters.optional("module"),
								parameters.optional("document"),
								parameters.optional("query"),
								parameters.optional("model"),
								context);
		return run(parameters, grid);
	}

	/**
	 * Does what the call says. Read every parameter before using the grid.
	 *
	 * @param parameters	the step's parameters
	 * @param grid	the grid the step names
	 * @return	the value for the step's {@code variable}, or null for none
	 * @throws Exception	as {@link AbstractSailCall#run(SailCallParameters, Context)} says
	 */
	@SuppressWarnings("java:S112") // a call's own Java may throw anything: the harness turns it into a SAIL failure
	protected abstract @Nullable String run(@Nonnull SailCallParameters parameters, @Nonnull Grid grid) throws Exception;

	/**
	 * The grid a step names, found on the page when the call first asks for it.
	 */
	protected final class Grid {
		/** The grid's module, or null. */
		private final String module;
		/** The grid's document, or null. */
		private final String document;
		/** The grid's query, or null. */
		private final String query;
		/** The grid's model, or null. */
		private final String model;
		/** The leg the call runs in. */
		private final Context context;
		/** The grid driver, made when first asked for. */
		private PrimeFacesVueListGrid driver;
		/** The grid container's client id, found when first asked for. */
		private String id;

		/**
		 * Makes the grid a step names.
		 *
		 * @param module	the grid's module, or null
		 * @param document	the grid's document, or null
		 * @param query	the grid's query, or null
		 * @param model	the grid's model, or null
		 * @param context	the leg the call runs in
		 */
		Grid(@Nullable String module, @Nullable String document, @Nullable String query, @Nullable String model, @Nonnull Context context) {
			this.module = module;
			this.document = document;
			this.query = query;
			this.model = model;
			this.context = context;
		}

		/**
		 * Returns the driver of the leg's Vue list grids.
		 *
		 * @return	the driver
		 * @throws IllegalStateException	if the leg is not PrimeFaces
		 */
		public @Nonnull PrimeFacesVueListGrid driver() {
			if (driver == null) {
				driver = grids.apply(context);
			}
			return driver;
		}

		/**
		 * Returns the grid's container's client id, finding the grid on the page the first time.
		 *
		 * @return	the id
		 * @throws IllegalStateException	if no grid, or more than one, on the page has the step's names
		 */
		public @Nonnull String id() {
			if (id == null) {
				id = driver().find(module, document, query, model);
			}
			return id;
		}
	}
}
