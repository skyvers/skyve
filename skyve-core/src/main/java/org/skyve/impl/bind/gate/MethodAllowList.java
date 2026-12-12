package org.skyve.impl.bind.gate;

import java.time.LocalDate;
import java.time.LocalDateTime;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeSet;

import org.skyve.metadata.model.Attribute.AttributeType;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The methods the gate allows an expression to call, by receiver type: pure methods only, each with its parameters and
 * its declared result. A method that changes its receiver is never on
 * it, and a few that full EL would run are refused with a reason ({@link #refusal(Receiver, String)}). Collections,
 * beans, enumerations, booleans, whole numbers and content have no methods.
 *
 * <p>The constructive geometry operations' limit on their input points is enforced at run time by the data mode's
 * resolver, not here.
 *
 * <p>Threading: thread-safe; the tables are immutable.
 */
public final class MethodAllowList {
	/**
	 * The receiver types that have methods.
	 */
	public enum Receiver {
		/** Text, memo, markup, colour and id values: a {@code String}. */
		TEXT,
		/** A Skyve {@code Decimal2}, {@code Decimal5} or {@code Decimal10}. */
		DECIMAL,
		/** A Skyve {@code DateOnly}. */
		DATE,
		/** A Skyve {@code TimeOnly}. */
		TIME,
		/** A Skyve {@code DateTime}. */
		DATE_TIME,
		/** A Skyve {@code Timestamp}. */
		TIMESTAMP,
		/** A {@code java.time.LocalDate}. */
		LOCAL_DATE,
		/** A {@code java.time.LocalDateTime}. */
		LOCAL_DATE_TIME,
		/** A {@code java.time.LocalTime}. */
		LOCAL_TIME,
		/** A JTS {@code Geometry}. */
		GEOMETRY
	}

	/**
	 * What an argument may be.
	 */
	public enum Parameter {
		/** Text. */
		TEXT,
		/** A whole number, as a {@code long}. */
		WHOLE,
		/**
		 * A whole number as an {@code int}, which EL wraps a {@code long} beyond its range into: a whole literal must be
		 * within it, and the evaluator refuses any other value beyond it when it runs.
		 */
		INT,
		/** A position in text: an {@code int}, as {@link #INT}, and a literal is never negative. */
		POSITION,
		/**
		 * A Skyve decimal, at a scale no larger than the receiver's: a larger one is rounded silently, which the
		 * narrowing-scale rule refuses.
		 */
		DECIMAL,
		/** A whole number, a Skyve decimal of any scale or a geometry's measure, compared exactly. */
		NUMBER,
		/** A distance: a whole number, a Skyve decimal or a geometry's measure. */
		DISTANCE,
		/** A value of the receiver's own type. */
		SAME,
		/** A geometry. */
		GEOMETRY
	}

	/**
	 * What a method gives.
	 */
	public enum Result {
		/** Text. */
		TEXT,
		/** An {@code Integer}. */
		INTEGER,
		/** A {@code Long}. */
		LONG,
		/** A {@code Boolean}. */
		BOOLEAN,
		/** A value of the receiver's own type (a Skyve decimal keeps the receiver's scale). */
		SAME,
		/** A binary {@code Double}: a geometry's measure, allowed only in comparisons and in {@code newDecimal2/5/10}. */
		MEASURE,
		/** A geometry. */
		GEOMETRY,
		/** A {@code LocalDate}. */
		LOCAL_DATE,
		/** A {@code LocalDateTime}. */
		LOCAL_DATE_TIME,
		/** A {@code LocalTime}. */
		LOCAL_TIME,
		/** A {@code java.time.DayOfWeek}. */
		DAY_OF_WEEK
	}

	/**
	 * One method of the list.
	 *
	 * @param receiver the receiver type
	 * @param name the method's name
	 * @param parameters its parameters, in order
	 * @param result what it gives
	 */
	public record Entry(@Nonnull Receiver receiver, @Nonnull String name, @Nonnull List<Parameter> parameters, @Nonnull Result result) {
		/**
		 * Makes the parameters unmodifiable.
		 */
		public Entry {
			parameters = List.copyOf(parameters);
		}
	}

	/** The receivers that are Skyve temporal types. */
	private static final String MINUS = "minus";
	private static final Set<Receiver> SKYVE_TEMPORALS = Set.of(Receiver.DATE, Receiver.TIME, Receiver.DATE_TIME, Receiver.TIMESTAMP);

	/** Every entry, grouped by receiver. */
	private static final List<Entry> ENTRIES = entries(new ArrayList<>());

	/** The text methods full EL would run that the gate refuses, with the reason, by name. */
	private static final Map<String, String> TEXT_REFUSALS = Map.of("repeat", "it can exhaust memory");
	/** The Skyve decimal methods full EL would run that the gate refuses, with the reason, by name. */
	private static final Map<String, String> DECIMAL_REFUSALS =
			Map.of("pow", "a large exponent can exhaust memory: multiply instead",
					"approximately", "its tolerance is a binary double: compare with compareTo instead",
					"bigDecimalValue", "a BigDecimal leaves the decimal methods for EL's operators, which compare scale and round to the dividend: keep to the decimal methods");

	/** The methods that change a Skyve temporal value, never allowed. */
	private static final Set<String> TEMPORAL_MUTATORS = Set.of("setTime", "setYear", "setMonth", "setDate", "setHours", "setMinutes", "setSeconds");
	/** The methods that change a geometry, never allowed. */
	private static final Set<String> GEOMETRY_MUTATORS = Set.of("apply", "setSRID", "setUserData", "normalize", "geometryChanged");

	/**
	 * Disallows instances: the allow-list is static.
	 */
	private MethodAllowList() {
	}

	/**
	 * Returns every method of the list, grouped by receiver, for the expression guide.
	 *
	 * @return the entries; unmodifiable
	 */
	public static @Nonnull List<Entry> entries() {
		return ENTRIES;
	}

	/**
	 * Returns the receiver type of a value, when it has methods.
	 *
	 * @param type the value's type
	 * @return the receiver, or {@code null} when the type has no methods
	 */
	public static @Nullable Receiver receiver(@Nonnull GateType type) {
		return switch (GateTypes.kind(type)) {
			case TEXT -> Receiver.TEXT;
			case DECIMAL -> Receiver.DECIMAL;
			case TEMPORAL -> temporalReceiver(type);
			case JAVA_TIME -> javaTimeReceiver(type);
			case GEOMETRY -> Receiver.GEOMETRY;
			default -> null;
		};
	}

	/**
	 * Returns the receiver of a Skyve temporal type.
	 *
	 * @param type a Skyve temporal type
	 * @return the receiver
	 */
	private static @Nonnull Receiver temporalReceiver(@Nonnull GateType type) {
		AttributeType temporal = GateTypes.temporal(type);
		if (temporal == AttributeType.date) {
			return Receiver.DATE;
		}
		if (temporal == AttributeType.time) {
			return Receiver.TIME;
		}
		return (temporal == AttributeType.dateTime) ? Receiver.DATE_TIME : Receiver.TIMESTAMP;
	}

	/**
	 * Returns the receiver of a {@code java.time} type.
	 *
	 * @param type a {@code java.time} type
	 * @return the receiver
	 */
	private static @Nonnull Receiver javaTimeReceiver(@Nonnull GateType type) {
		Class<?> javaTime = GateTypes.javaTime(type);
		if (LocalDate.class.equals(javaTime)) {
			return Receiver.LOCAL_DATE;
		}
		return LocalDateTime.class.equals(javaTime) ? Receiver.LOCAL_DATE_TIME : Receiver.LOCAL_TIME;
	}

	/**
	 * Returns the methods of a receiver with a name: one per number of arguments it takes.
	 *
	 * @param receiver the receiver
	 * @param name the method's name
	 * @return the entries; empty when the receiver has no such method
	 */
	public static @Nonnull List<Entry> lookup(@Nonnull Receiver receiver, @Nonnull String name) {
		List<Entry> result = new ArrayList<>(2);
		for (Entry entry : ENTRIES) {
			if ((entry.receiver() == receiver) && entry.name().equals(name)) {
				result.add(entry);
			}
		}
		return result;
	}

	/**
	 * Returns the names of a receiver's methods, sorted.
	 *
	 * @param receiver the receiver
	 * @return the names
	 */
	public static @Nonnull Set<String> names(@Nonnull Receiver receiver) {
		Set<String> result = new TreeSet<>();
		for (Entry entry : ENTRIES) {
			if (entry.receiver() == receiver) {
				result.add(entry.name());
			}
		}
		return result;
	}

	/**
	 * Returns the names of every receiver's methods, sorted: the names a call on a value of unknown type may use.
	 *
	 * @return the names
	 */
	public static @Nonnull Set<String> names() {
		Set<String> result = new TreeSet<>();
		for (Entry entry : ENTRIES) {
			result.add(entry.name());
		}
		return Collections.unmodifiableSet(result);
	}

	/**
	 * Returns why the gate refuses a method full EL would run on a receiver.
	 *
	 * @param receiver the receiver
	 * @param name the method's name
	 * @return the reason, or {@code null} when the method is not one the gate refuses with a reason
	 */
	public static @Nullable String refusal(@Nonnull Receiver receiver, @Nonnull String name) {
		if (receiver == Receiver.TEXT) {
			return TEXT_REFUSALS.get(name);
		}
		return (receiver == Receiver.DECIMAL) ? DECIMAL_REFUSALS.get(name) : null;
	}

	/**
	 * Tells whether a method changes a value of a receiver type: a {@code Date} setter or a JTS mutator.
	 *
	 * @param receiver the receiver
	 * @param name the method's name
	 * @return {@code true} for a mutator
	 */
	public static boolean isMutator(@Nonnull Receiver receiver, @Nonnull String name) {
		if (SKYVE_TEMPORALS.contains(receiver)) {
			return TEMPORAL_MUTATORS.contains(name);
		}
		return (receiver == Receiver.GEOMETRY) && GEOMETRY_MUTATORS.contains(name);
	}

	/**
	 * Fills the list.
	 *
	 * @param result the list to fill
	 * @return the list, unmodifiable
	 */
	private static @Nonnull List<Entry> entries(@Nonnull List<Entry> result) {
		text(result);
		decimal(result);
		for (Receiver receiver : List.of(Receiver.DATE, Receiver.TIME, Receiver.DATE_TIME, Receiver.TIMESTAMP)) {
			skyveTemporal(result, receiver);
		}
		localDate(result);
		localDateTime(result);
		localTime(result);
		geometry(result);
		return Collections.unmodifiableList(result);
	}

	/**
	 * Adds the text methods: {@code repeat} is refused, as it can exhaust memory, and {@code replace} is the literal
	 * one, as EL picks {@code replace(CharSequence, CharSequence)} for text arguments.
	 *
	 * @param result the list
	 */
	private static void text(@Nonnull List<Entry> result) {
		Receiver r = Receiver.TEXT;
		for (String name : List.of("toUpperCase", "toLowerCase", "trim", "strip")) {
			add(result, r, name, Result.TEXT);
		}
		add(result, r, "substring", Result.TEXT, Parameter.POSITION);
		add(result, r, "substring", Result.TEXT, Parameter.POSITION, Parameter.POSITION);
		add(result, r, "length", Result.INTEGER);
		add(result, r, "isEmpty", Result.BOOLEAN);
		add(result, r, "isBlank", Result.BOOLEAN);
		for (String name : List.of("contains", "startsWith", "endsWith")) {
			add(result, r, name, Result.BOOLEAN, Parameter.TEXT);
		}
		add(result, r, "indexOf", Result.INTEGER, Parameter.TEXT);
		add(result, r, "replace", Result.TEXT, Parameter.TEXT, Parameter.TEXT);
	}

	/**
	 * Adds the Skyve decimal methods: arithmetic keeps the receiver's type and scale, rounding half up; the comparisons
	 * take a whole number, a decimal or a measure exactly.
	 *
	 * @param result the list
	 */
	private static void decimal(@Nonnull List<Entry> result) {
		Receiver r = Receiver.DECIMAL;
		for (String name : List.of("add", "subtract", "multiply", "divide", "min", "max")) {
			add(result, r, name, Result.SAME, Parameter.DECIMAL);
		}
		add(result, r, "negate", Result.SAME);
		add(result, r, "abs", Result.SAME);
		add(result, r, "compareTo", Result.INTEGER, Parameter.NUMBER);
		for (String name : List.of("lessThan", "greaterThan", "lessThanOrEqual", "greaterThanOrEqual")) {
			add(result, r, name, Result.BOOLEAN, Parameter.NUMBER);
		}
		add(result, r, "signum", Result.INTEGER);
		add(result, r, "scale", Result.INTEGER);
	}

	/**
	 * Adds a Skyve temporal type's methods: its {@code java.time} conversions ({@code TimeOnly} has only
	 * {@code toLocalTime}, {@code DateOnly} no {@code toLocalTime}), and the comparisons with a value of its own type.
	 *
	 * @param result the list
	 * @param r the receiver
	 */
	private static void skyveTemporal(@Nonnull List<Entry> result, @Nonnull Receiver r) {
		if (r != Receiver.TIME) {
			add(result, r, "toLocalDate", Result.LOCAL_DATE);
			add(result, r, "toLocalDateTime", Result.LOCAL_DATE_TIME);
		}
		if (r != Receiver.DATE) {
			add(result, r, "toLocalTime", Result.LOCAL_TIME);
		}
		add(result, r, "before", Result.BOOLEAN, Parameter.SAME);
		add(result, r, "after", Result.BOOLEAN, Parameter.SAME);
		add(result, r, "compareTo", Result.INTEGER, Parameter.SAME);
		add(result, r, "getTime", Result.LONG);
	}

	/**
	 * Adds the {@code LocalDate} methods.
	 *
	 * @param result the list
	 */
	private static void localDate(@Nonnull List<Entry> result) {
		Receiver r = Receiver.LOCAL_DATE;
		javaTimeComparisons(result, r, true);
		for (String unit : List.of("Days", "Weeks", "Months", "Years")) {
			add(result, r, "plus" + unit, Result.SAME, Parameter.WHOLE);
			add(result, r, MINUS + unit, Result.SAME, Parameter.WHOLE);
		}
		dateParts(result, r);
		add(result, r, "lengthOfMonth", Result.INTEGER);
		add(result, r, "isLeapYear", Result.BOOLEAN);
		add(result, r, "atStartOfDay", Result.LOCAL_DATE_TIME);
	}

	/**
	 * Adds the {@code LocalDateTime} methods.
	 *
	 * @param result the list
	 */
	private static void localDateTime(@Nonnull List<Entry> result) {
		Receiver r = Receiver.LOCAL_DATE_TIME;
		javaTimeComparisons(result, r, true);
		for (String unit : List.of("Days", "Weeks", "Months", "Years", "Hours", "Minutes")) {
			add(result, r, "plus" + unit, Result.SAME, Parameter.WHOLE);
			add(result, r, MINUS + unit, Result.SAME, Parameter.WHOLE);
		}
		dateParts(result, r);
		add(result, r, "getHour", Result.INTEGER);
		add(result, r, "getMinute", Result.INTEGER);
		add(result, r, "toLocalDate", Result.LOCAL_DATE);
		add(result, r, "toLocalTime", Result.LOCAL_TIME);
	}

	/**
	 * Adds the {@code LocalTime} methods ({@code LocalTime} has no {@code isEqual}).
	 *
	 * @param result the list
	 */
	private static void localTime(@Nonnull List<Entry> result) {
		Receiver r = Receiver.LOCAL_TIME;
		javaTimeComparisons(result, r, false);
		for (String unit : List.of("Hours", "Minutes")) {
			add(result, r, "plus" + unit, Result.SAME, Parameter.WHOLE);
			add(result, r, MINUS + unit, Result.SAME, Parameter.WHOLE);
		}
		add(result, r, "getHour", Result.INTEGER);
		add(result, r, "getMinute", Result.INTEGER);
	}

	/**
	 * Adds {@code isBefore}, {@code isAfter} and, when the type has it, {@code isEqual}.
	 *
	 * @param result the list
	 * @param r the receiver
	 * @param isEqual {@code true} when the type has {@code isEqual}
	 */
	private static void javaTimeComparisons(@Nonnull List<Entry> result, @Nonnull Receiver r, boolean isEqual) {
		add(result, r, "isBefore", Result.BOOLEAN, Parameter.SAME);
		add(result, r, "isAfter", Result.BOOLEAN, Parameter.SAME);
		if (isEqual) {
			add(result, r, "isEqual", Result.BOOLEAN, Parameter.SAME);
		}
	}

	/**
	 * Adds the date parts and the {@code with} methods of {@code LocalDate} and {@code LocalDateTime}.
	 *
	 * @param result the list
	 * @param r the receiver
	 */
	private static void dateParts(@Nonnull List<Entry> result, @Nonnull Receiver r) {
		for (String name : List.of("getYear", "getMonthValue", "getDayOfMonth", "getDayOfYear")) {
			add(result, r, name, Result.INTEGER);
		}
		add(result, r, "getDayOfWeek", Result.DAY_OF_WEEK);
		for (String name : List.of("withDayOfMonth", "withMonth", "withYear")) {
			add(result, r, name, Result.SAME, Parameter.INT);
		}
	}

	/**
	 * Adds the geometry methods: relations, checks, parts, the measures and the constructive operations.
	 *
	 * @param result the list
	 */
	private static void geometry(@Nonnull List<Entry> result) {
		Receiver r = Receiver.GEOMETRY;
		for (String name : List.of("intersects", "touches", "contains", "within", "covers", "coveredBy", "crosses", "overlaps", "disjoint", "equalsTopo")) {
			add(result, r, name, Result.BOOLEAN, Parameter.GEOMETRY);
		}
		add(result, r, "isWithinDistance", Result.BOOLEAN, Parameter.GEOMETRY, Parameter.DISTANCE);
		for (String name : List.of("isEmpty", "isValid", "isSimple")) {
			add(result, r, name, Result.BOOLEAN);
		}
		add(result, r, "getCentroid", Result.GEOMETRY);
		add(result, r, "getEnvelope", Result.GEOMETRY);
		add(result, r, "getGeometryType", Result.TEXT);
		add(result, r, "getNumPoints", Result.INTEGER);
		add(result, r, "getDimension", Result.INTEGER);
		add(result, r, "getArea", Result.MEASURE);
		add(result, r, "getLength", Result.MEASURE);
		add(result, r, "distance", Result.MEASURE, Parameter.GEOMETRY);
		add(result, r, "buffer", Result.GEOMETRY, Parameter.DISTANCE);
		for (String name : List.of("union", "intersection", "difference", "symDifference")) {
			add(result, r, name, Result.GEOMETRY, Parameter.GEOMETRY);
		}
		add(result, r, "convexHull", Result.GEOMETRY);
	}

	/**
	 * Adds an entry.
	 *
	 * @param result the list
	 * @param receiver the receiver
	 * @param name the method's name
	 * @param methodResult what it gives
	 * @param parameters its parameters
	 */
	private static void add(@Nonnull List<Entry> result,
								@Nonnull Receiver receiver,
								@Nonnull String name,
								@Nonnull Result methodResult,
								@Nonnull Parameter... parameters) {
		result.add(new Entry(receiver, name, List.of(parameters), methodResult));
	}
}
