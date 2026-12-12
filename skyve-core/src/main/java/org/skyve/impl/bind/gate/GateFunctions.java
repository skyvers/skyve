package org.skyve.impl.bind.gate;

import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Set;
import java.util.TreeSet;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The functions the gate allows, in EL's default namespace, with their signatures for the expression guide: the new
 * functions of {@code org.skyve.impl.bind.ELFunctions} (E4, E7, {@code today}, {@code now}, {@code format}) and the
 * existing ones that make a Skyve decimal or a Skyve temporal value. They are static methods of {@code ELFunctions},
 * so they work in full EL too (decision 139). The typer checks each call's arguments.
 *
 * <p>The {@code Decimal2('...')}, {@code Decimal5('...')} and {@code Decimal10('...')} constructors are no functions;
 * {@link #constructors()} lists them.
 *
 * <p>Threading: thread-safe; the table is immutable.
 */
public final class GateFunctions {
	/**
	 * One function.
	 *
	 * @param name the function's name
	 * @param parameters what each argument must be, in order, in words
	 * @param result what it gives, in words
	 */
	public record Function(@Nonnull String name, @Nonnull List<String> parameters, @Nonnull String result) {
		/**
		 * Makes the parameters unmodifiable.
		 */
		public Function {
			parameters = List.copyOf(parameters);
		}
	}

	/** The functions whose condition or attribute argument is evaluated against each element of a list. */
	static final Set<String> AGGREGATES = Set.of("sum", "min", "max", "count");

	/** The time between functions that take dates (days and longer). */
	static final List<String> DATE_UNITS = List.of("daysBetween", "weeksBetween", "monthsBetween", "yearsBetween");

	/** The time between functions that take times (hours and minutes). */
	static final List<String> TIME_UNITS = List.of("hoursBetween", "minutesBetween");

	/** The {@code Decimal} types whose constructor takes a string literal, by name. */
	static final List<String> DECIMAL_CONSTRUCTORS = List.of("Decimal2", "Decimal5", "Decimal10");

	private static final String DATES = "a date, date-time, timestamp, LocalDate or LocalDateTime";
	private static final String TIMES = "a time, date-time, timestamp, LocalTime or LocalDateTime";
	private static final String SAME_TYPE = "a value of the same type as from";
	private static final String WHOLE_NUMBER = "a whole number (Long)";
	private static final String LIST = "a list (a collection, or a task's rows)";
	private static final String NEW_DECIMAL = "newDecimal";

	/** Every function, in the order of the plan's lists. */
	private static final List<Function> FUNCTIONS = functions(new ArrayList<>());

	/** The functions' names. */
	private static final Set<String> NAMES = names(FUNCTIONS);

	private GateFunctions() {
		// static methods only
	}

	/**
	 * Returns every function, for the expression guide.
	 *
	 * @return the functions, in the order of the plan's lists; unmodifiable
	 */
	public static @Nonnull List<Function> functions() {
		return FUNCTIONS;
	}

	/**
	 * Returns the functions' names, sorted.
	 *
	 * @return the names; unmodifiable
	 */
	public static @Nonnull Set<String> names() {
		return NAMES;
	}

	/**
	 * Returns a function.
	 *
	 * @param name the function's name
	 * @return the function, or {@code null} when the gate has none of that name
	 */
	public static @Nullable Function get(@Nonnull String name) {
		for (Function function : FUNCTIONS) {
			if (function.name().equals(name)) {
				return function;
			}
		}
		return null;
	}

	/**
	 * Returns the {@code Decimal} constructors an expression may call, for the expression guide.
	 *
	 * @return the constructors, each taking a string literal in plain decimal notation
	 */
	public static @Nonnull List<Function> constructors() {
		List<Function> result = new ArrayList<>(DECIMAL_CONSTRUCTORS.size());
		for (String name : DECIMAL_CONSTRUCTORS) {
			result.add(new Function(name, List.of("a string literal in plain decimal notation, such as '0.1'"), name.toLowerCase()));
		}
		return result;
	}

	/**
	 * Fills the table.
	 *
	 * @param result the list to fill
	 * @return the list, unmodifiable
	 */
	private static @Nonnull List<Function> functions(@Nonnull List<Function> result) {
		result.add(new Function("today", List.of(), "today's date (a date)"));
		result.add(new Function("now", List.of(), "the date and time now (a dateTime)"));
		result.add(new Function("format",
								List.of("a temporal value (Skyve or java.time), a whole number or a decimal",
										"a string literal: a DateTimeFormatter pattern for a temporal value, a DecimalFormat pattern for a number"),
								"text in the user's locale; empty text for null"));
		for (String name : DATE_UNITS) {
			result.add(new Function(name, List.of(DATES, SAME_TYPE), WHOLE_NUMBER + ", negative when to is before from"));
		}
		for (String name : TIME_UNITS) {
			result.add(new Function(name, List.of(TIMES, SAME_TYPE), WHOLE_NUMBER + ", negative when to is before from"));
		}
		result.add(new Function("size", List.of(LIST), WHOLE_NUMBER + "; 0 for null"));
		String attribute = "a string literal naming an attribute of the list's elements";
		result.add(new Function("sum", List.of(LIST, attribute + ", a whole number or a decimal"),
								"the sum in the attribute's own type (a whole number as a Long); nulls skipped; null when there is no value"));
		for (String name : List.of("min", "max")) {
			result.add(new Function(name, List.of(LIST, attribute + ", a number, text or a Skyve temporal value"),
									"the " + ("min".equals(name) ? "least" : "greatest") + " value in the attribute's own type; nulls skipped; null when there is no value"));
		}
		result.add(new Function("count",
								List.of(LIST, "a string literal: a condition with bean as the element, evaluated in the data mode (or the task mode for a task's rows)"),
								WHOLE_NUMBER));
		for (String scale : List.of("2", "5", "10")) {
			String type = "decimal" + scale;
			result.add(new Function(NEW_DECIMAL + scale, List.of("a whole number, or a geometry's measure"), type));
			result.add(new Function(NEW_DECIMAL + scale + "FromString", List.of("text in plain decimal notation"), type));
			result.add(new Function(NEW_DECIMAL + scale + "FromDecimal", List.of("a decimal"), type + ", rounded half up"));
		}
		for (String type : List.of("DateOnly", "DateTime", "Timestamp")) {
			String attributeType = "DateOnly".equals(type) ? "date" : Character.toLowerCase(type.charAt(0)) + type.substring(1);
			result.add(new Function("new" + type + "FromLocalDate", List.of("a LocalDate"), attributeType));
			result.add(new Function("new" + type + "FromLocalDateTime", List.of("a LocalDateTime"), attributeType));
		}
		result.add(new Function("newTimeOnlyFromLocalTime", List.of("a LocalTime"), "time"));
		result.add(new Function("newTimeOnlyFromLocalDateTime", List.of("a LocalDateTime"), "time"));
		return Collections.unmodifiableList(result);
	}

	/**
	 * Collects the functions' names.
	 *
	 * @param functions the functions
	 * @return the names, sorted; unmodifiable
	 */
	private static @Nonnull Set<String> names(@Nonnull List<Function> functions) {
		Set<String> result = new TreeSet<>();
		for (Function function : functions) {
			result.add(function.name());
		}
		return Collections.unmodifiableSet(result);
	}
}
