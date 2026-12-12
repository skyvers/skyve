package org.skyve.impl.bind.gate;

import java.math.BigDecimal;
import java.time.DateTimeException;
import java.time.LocalDate;
import java.time.LocalDateTime;
import java.time.LocalTime;
import java.time.Month;
import java.time.format.DateTimeFormatter;
import java.time.temporal.TemporalAccessor;
import java.util.ArrayList;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Objects;

import org.skyve.impl.bind.gate.ExpressionTyper.Typed;
import org.skyve.impl.bind.gate.GateTypes.Kind;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.model.document.Document;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Types the calls of the gate's functions ({@link GateFunctions}): each argument checked against what the function
 * takes, the {@code 'attr'} of {@code sum}, {@code min} and {@code max} against the list's element document, and the
 * {@code 'condition'} of {@code count} as a boolean expression with {@code bean} as the element, in the data mode for
 * beans and the task mode for a task's rows. A problem inside a literal is reported at the literal.
 *
 * <p>Threading: not thread-safe; one instance belongs to one typer.
 */
final class GateCalls {
	private static final String COUNT = "count";
	private static final String TAKES = "` takes ";
	private static final String NOT = ", not ";
	private static final String ATTRIBUTE = "attribute";
	private static final String A_STRING_LITERAL = "a string literal";
	private static final String NEW_DECIMAL = "newDecimal";
	/** The most characters a pattern of {@code format} has. */
	private static final int MAX_PATTERN = 100;
	/**
	 * The date-times {@code format}'s patterns are checked by formatting, every field set: year 2000, and the first and
	 * a five-digit year, which a fixed width or a pad too narrow for the year fails on.
	 */
	private static final List<LocalDateTime> SAMPLES = List.of(LocalDateTime.of(2000, Month.JANUARY, 31, 13, 45, 30, 123_000_000),
																LocalDateTime.of(1, Month.JANUARY, 1, 0, 0),
																LocalDateTime.of(10_000, Month.DECEMBER, 31, 23, 59, 59, 999_999_999));

	private final ExpressionTyper typer;

	/**
	 * Creates the calls of a typer.
	 *
	 * @param typer the typer
	 */
	GateCalls(@Nonnull ExpressionTyper typer) {
		this.typer = typer;
	}

	/**
	 * Types a call of a function of the gate's list.
	 *
	 * @param call the call
	 * @param typed the arguments' types
	 * @return the type
	 */
	@Nonnull Typed call(@Nonnull Node.FunctionCall call, @Nonnull List<Typed> typed) {
		String name = call.name();
		List<Node> arguments = call.arguments();
		GateFunctions.Function function = Objects.requireNonNull(GateFunctions.get(name));
		int arity = function.parameters().size();
		String spliced = typer.splice(call, arguments, typed);
		int count = arguments.size();
		if (count != arity) {
			return typer.refuse(call, call.offset(), GateRules.ARGUMENT_TYPE, count + " arguments", arity + " arguments",
								"`" + name + TAKES + arity + " arguments, not " + count, null, false,
								GateType.UNKNOWN, GateType.UNKNOWN, spliced);
		}
		if ("today".equals(name)) {
			return new Typed(new GateType.Value(AttributeType.date, null), spliced, false);
		}
		if ("now".equals(name)) {
			return new Typed(new GateType.Value(AttributeType.dateTime, null), spliced, false);
		}
		if ("format".equals(name)) {
			return format(call, typed, spliced);
		}
		if (GateFunctions.DATE_UNITS.contains(name) || GateFunctions.TIME_UNITS.contains(name)) {
			return between(call, typed, spliced);
		}
		if ("size".equals(name)) {
			list(call, 0, typed.get(0));
			return new Typed(GateType.LONG, spliced, false);
		}
		if (COUNT.equals(name)) {
			return count(call, typed);
		}
		if (GateFunctions.AGGREGATES.contains(name)) {
			return aggregate(call, typed);
		}
		if (name.startsWith(NEW_DECIMAL)) {
			return newDecimal(call, typed, spliced);
		}
		return fromJavaTime(call, typed, spliced);
	}

	/**
	 * Types {@code format(value, 'pattern')}: a temporal value with a {@code DateTimeFormatter} pattern, a number with
	 * a {@code DecimalFormat} pattern.
	 *
	 * @param call the call
	 * @param typed the arguments' types
	 * @param spliced the call's text with its arguments' fixes
	 * @return the text type
	 */
	private @Nonnull Typed format(@Nonnull Node.FunctionCall call, @Nonnull List<Typed> typed, @Nullable String spliced) {
		List<Node> arguments = call.arguments();
		Node valueNode = arguments.get(0);
		Node patternNode = arguments.get(1);
		GateType type = typed.get(0).type();
		Kind kind = GateTypes.kind(type);
		boolean temporal = (kind == Kind.TEMPORAL) || (kind == Kind.JAVA_TIME);
		boolean number = (kind == Kind.WHOLE) || (kind == Kind.DECIMAL);
		int valueOffset = valueNode.offset();
		if (kind == Kind.UNTYPED) {
			typer.refuse(valueNode, valueOffset, GateRules.UNTYPED_VALUE, GateTypes.describe(type), "a temporal value or a number",
							typer.untyped(valueNode, null), null, false, GateType.UNKNOWN, GateType.UNKNOWN, null);
		}
		else if ((! temporal) && (! number) && (kind != Kind.UNKNOWN) && (kind != Kind.NULL)) {
			typer.refuse(valueNode, valueOffset, GateRules.ARGUMENT_TYPE, GateTypes.describe(type), "a temporal value or a number",
							"`format` takes a temporal value or a number, not " + GateTypes.describe(type), null, false,
							GateType.UNKNOWN, GateType.UNKNOWN, null);
		}
		if (patternNode instanceof Node.StringLiteral literal) {
			pattern(literal, type, temporal, number);
		}
		else {
			notLiteral(patternNode, "format", "pattern");
		}
		return new Typed(GateType.STRING, spliced, false);
	}

	/**
	 * Checks the pattern literal of {@code format}: at most {@value #MAX_PATTERN} characters, and a pattern that
	 * formats the value's type.
	 *
	 * @param literal the pattern
	 * @param type the value's type
	 * @param temporal {@code true} for a temporal value
	 * @param number {@code true} for a whole number or a decimal
	 */
	private void pattern(@Nonnull Node.StringLiteral literal, @Nonnull GateType type, boolean temporal, boolean number) {
		String pattern = literal.value();
		int length = pattern.length();
		String error;
		String what;
		if (length > MAX_PATTERN) {
			error = "the pattern has " + length + " characters";
			what = "a pattern of `format` has at most " + MAX_PATTERN + " characters, not " + length;
		}
		else {
			error = formatError(pattern, type, temporal, number);
			what = "'" + pattern + "' is not a pattern" + ((temporal || number) ? " for " + GateTypes.describe(type) : "") + ": " + error;
		}
		if (error != null) {
			typer.refuse(literal, literal.offset(), GateRules.FUNCTION_LITERAL, "the pattern '" + pattern + '\'',
							temporal ? "a DateTimeFormatter pattern" : "a DecimalFormat pattern", what, null, false,
							GateType.UNKNOWN, GateType.UNKNOWN, null);
		}
	}

	/**
	 * Checks a pattern of {@code format} against its value's type by formatting samples of the type with it, as
	 * {@code format} does: a temporal value with a {@code DateTimeFormatter} pattern that has a field of the value and
	 * no field it lacks, a number with a {@code DecimalFormat} pattern that has a digit (other letters in a number's
	 * pattern are printed as they are, as in {@code '0.00 kg'}). For a value of unknown type, either kind of pattern
	 * will do.
	 *
	 * @param pattern the pattern
	 * @param type the value's type
	 * @param temporal {@code true} for a temporal value
	 * @param number {@code true} for a whole number or a decimal
	 * @return the error, or {@code null} when the pattern formats the value
	 */
	private static @Nullable String formatError(@Nonnull String pattern, @Nonnull GateType type, boolean temporal, boolean number) {
		String fields = unquoted(pattern);
		if (temporal) {
			try {
				DateTimeFormatter formatter = DateTimeFormatter.ofPattern(pattern, Locale.ROOT);
				for (LocalDateTime sample : SAMPLES) {
					formatter.format(temporalSample(type, sample));
				}
			}
			catch (IllegalArgumentException | DateTimeException e) {
				return String.valueOf(e.getMessage());
			}
			return fields.chars().anyMatch(Character::isLetter) ? null : "it has no date or time field";
		}
		if (number) {
			String error = ExpressionTyper.patternError(pattern, false);
			if (error != null) {
				return error;
			}
			return ((fields.indexOf('0') >= 0) || (fields.indexOf('#') >= 0)) ? null : "it has no digit";
		}
		String error = ExpressionTyper.patternError(pattern, false);
		return (error == null) ? null : ExpressionTyper.patternError(pattern, true);
	}

	/**
	 * Returns a sample value of a temporal type, as {@code format} formats it: a date as a {@code LocalDate}, a time as a
	 * {@code LocalTime}, and a date-time or timestamp as a {@code LocalDateTime}.
	 *
	 * @param type the type, a Skyve temporal type or a {@code java.time} one
	 * @param sample the date-time the sample is taken from
	 * @return the sample
	 */
	private static @Nonnull TemporalAccessor temporalSample(@Nonnull GateType type, @Nonnull LocalDateTime sample) {
		AttributeType skyve = GateTypes.temporal(type);
		Class<?> java = GateTypes.javaTime(type);
		if ((skyve == AttributeType.date) || LocalDate.class.equals(java)) {
			return sample.toLocalDate();
		}
		if ((skyve == AttributeType.time) || LocalTime.class.equals(java)) {
			return sample.toLocalTime();
		}
		return sample;
	}

	/**
	 * Returns a pattern's text outside its quotes, where its fields are.
	 *
	 * @param pattern the pattern
	 * @return the text outside quotes
	 */
	private static @Nonnull String unquoted(@Nonnull String pattern) {
		int length = pattern.length();
		StringBuilder result = new StringBuilder(length);
		boolean quoted = false;
		for (int i = 0; i < length; i++) {
			char c = pattern.charAt(i);
			if (c == '\'') {
				quoted = ! quoted;
			}
			else if (! quoted) {
				result.append(c);
			}
		}
		return result.toString();
	}

	/**
	 * Types a time between function: two values of one temporal type that has the function's unit.
	 *
	 * @param call the call
	 * @param typed the arguments' types
	 * @param spliced the call's text with its arguments' fixes
	 * @return the whole-number type
	 */
	private @Nonnull Typed between(@Nonnull Node.FunctionCall call, @Nonnull List<Typed> typed, @Nullable String spliced) {
		String name = call.name();
		boolean dates = GateFunctions.DATE_UNITS.contains(name);
		GateType from = typed.get(0).type();
		GateType to = typed.get(1).type();
		Kind fromKind = GateTypes.kind(from);
		Kind toKind = GateTypes.kind(to);
		String expected = dates ? "two dates, date-times or timestamps of one type" : "two times, date-times or timestamps of one type";
		if ((fromKind == Kind.UNKNOWN) || (toKind == Kind.UNKNOWN)) {
			return new Typed(GateType.LONG, spliced, false);
		}
		boolean same = (fromKind == toKind) && GateTypes.same(from, to) && ((fromKind == Kind.TEMPORAL) || (fromKind == Kind.JAVA_TIME));
		if (same && hasUnit(from, dates)) {
			return new Typed(GateType.LONG, spliced, false);
		}
		String what = same ?
						"`" + name + "` does not take " + GateTypes.describe(from) + " values" :
						"`" + name + TAKES + expected + NOT + GateTypes.describe(from) + " and " + GateTypes.describe(to);
		return typer.refuse(call, call.offset(), GateRules.ARGUMENT_TYPE, GateTypes.describe(from) + " and " + GateTypes.describe(to), expected,
							what, null, false, GateType.LONG, GateType.LONG, spliced);
	}

	/**
	 * Tells whether a temporal type has a function's unit.
	 *
	 * @param type the type
	 * @param dates {@code true} for days and longer, {@code false} for hours and minutes
	 * @return {@code true} when it has
	 */
	private static boolean hasUnit(@Nonnull GateType type, boolean dates) {
		AttributeType temporal = GateTypes.temporal(type);
		Class<?> javaTime = GateTypes.javaTime(type);
		if (dates) {
			return (temporal == AttributeType.date) || (temporal == AttributeType.dateTime) || (temporal == AttributeType.timestamp) ||
					LocalDate.class.equals(javaTime) || LocalDateTime.class.equals(javaTime);
		}
		return (temporal == AttributeType.time) || (temporal == AttributeType.dateTime) || (temporal == AttributeType.timestamp) ||
				LocalTime.class.equals(javaTime) || LocalDateTime.class.equals(javaTime);
	}

	/**
	 * Checks a list argument.
	 *
	 * @param call the call
	 * @param index the argument's index
	 * @param typed its type
	 * @return the list's element type: a bean, a task row, or {@code null} when it is not known
	 */
	private @Nullable GateType list(@Nonnull Node.FunctionCall call, int index, @Nonnull Typed typed) {
		Node node = call.arguments().get(index);
		GateType type = typed.type();
		Kind kind = GateTypes.kind(type);
		if (kind == Kind.BEANS) {
			return new GateType.Beans(((GateType.Beans) type).document(), false);
		}
		if (kind == Kind.ROWS) {
			GateType.Fields rows = (GateType.Fields) type;
			return new GateType.Fields(rows.fields(), rows.document(), false); // a row has the rows' fields
		}
		int offset = node.offset();
		if (kind == Kind.UNTYPED) {
			typer.refuse(node, offset, GateRules.UNTYPED_VALUE, GateTypes.describe(type), "a list", typer.untyped(node, null), null, false,
							GateType.UNKNOWN, GateType.UNKNOWN, null);
		}
		else if (kind != Kind.UNKNOWN) {
			typer.refuse(node, offset, GateRules.ARGUMENT_TYPE, GateTypes.describe(type), "a list",
							"`" + call.name() + "` takes a list (a collection), not " + GateTypes.describe(type), null, false,
							GateType.UNKNOWN, GateType.UNKNOWN, null);
		}
		return null;
	}

	/**
	 * Types {@code sum}, {@code min} or {@code max} of a list's attribute: the attribute's own type, a whole number's
	 * sum a {@code Long}.
	 *
	 * @param call the call
	 * @param typed the arguments' types
	 * @return the type
	 */
	private @Nonnull Typed aggregate(@Nonnull Node.FunctionCall call, @Nonnull List<Typed> typed) {
		List<Node> arguments = call.arguments();
		String name = call.name();
		GateType element = list(call, 0, typed.get(0));
		Node attributeNode = arguments.get(1);
		List<Typed> checked = new ArrayList<>(typed);
		GateType result = GateType.UNKNOWN;
		if (! (attributeNode instanceof Node.StringLiteral literal)) {
			notLiteral(attributeNode, name, ATTRIBUTE);
		}
		else {
			String binding = literal.value();
			if (binding.isEmpty()) {
				typer.refuse(literal, literal.offset(), GateRules.FUNCTION_LITERAL, "''", "an attribute's name",
								"`" + name + "` needs the name of an attribute of the list's elements", null, false, GateType.UNKNOWN, GateType.UNKNOWN, null);
			}
			else if (element != null) {
				result = aggregateAttribute(call, literal, binding, element, checked);
			}
		}
		return new Typed(result, typer.splice(call, arguments, checked), false);
	}

	/**
	 * Types an aggregate's attribute as {@code bean.<binding>} on an element, and returns the aggregate's type.
	 *
	 * @param call the call
	 * @param literal the attribute's literal
	 * @param binding the attribute's binding, not empty
	 * @param element the elements' type
	 * @param checked the arguments' types, whose second is set to the literal's fix when it has one
	 * @return the aggregate's type
	 */
	private @Nonnull GateType aggregateAttribute(@Nonnull Node.FunctionCall call,
													@Nonnull Node.StringLiteral literal,
													@Nonnull String binding,
													@Nonnull GateType element,
													@Nonnull List<Typed> checked) {
		String innerText = "bean." + binding;
		Node root = new Node.Identifier(0, 4, 0, "bean");
		int at = 5;
		for (String step : binding.split("\\.", -1)) {
			int end = at + step.length();
			root = new Node.Property(0, end, at, root, step, false);
			at = end + 1;
		}
		ExpressionTyper.Nested inner = ExpressionTyper.nested(innerText, root, nestedContext(element, null, false));
		String fix = typer.nestedProblems(literal, call.name(), inner, innerText, 5, false);
		if (fix != null) {
			checked.set(1, new Typed(GateType.STRING, fix, false));
		}
		GateType type = inner.result().type();
		return aggregateType(call, literal, (type == null) ? GateType.UNKNOWN : type);
	}

	/**
	 * Returns an aggregate's type from its attribute's, refusing an attribute it cannot aggregate.
	 *
	 * @param call the call
	 * @param literal the attribute's literal
	 * @param type the attribute's type
	 * @return the aggregate's type
	 */
	private @Nonnull GateType aggregateType(@Nonnull Node.FunctionCall call, @Nonnull Node.StringLiteral literal, @Nonnull GateType type) {
		String name = call.name();
		Kind kind = GateTypes.kind(type);
		boolean sum = "sum".equals(name);
		if ((kind == Kind.UNKNOWN) || (kind == Kind.DECIMAL) || (kind == Kind.WHOLE)) {
			return (sum && (kind == Kind.WHOLE)) ? GateType.LONG : type;
		}
		if ((! sum) && ((kind == Kind.TEXT) || (kind == Kind.TEMPORAL))) {
			return type;
		}
		String expected = sum ? "a number attribute" : "a number, text or temporal attribute";
		typer.refuse(literal, literal.offset(), GateRules.ARGUMENT_TYPE, "the attribute '" + literal.value() + "' of " + GateTypes.describe(type),
						expected, "`" + name + TAKES + expected + NOT + GateTypes.describe(type), null, false,
						GateType.UNKNOWN, GateType.UNKNOWN, null);
		return GateType.UNKNOWN;
	}

	/**
	 * Types {@code count(list, 'condition')}: the condition is typed as a boolean expression with {@code bean} as the
	 * element, in the mode it is evaluated in.
	 *
	 * @param call the call
	 * @param typed the arguments' types
	 * @return the whole-number type
	 */
	private @Nonnull Typed count(@Nonnull Node.FunctionCall call, @Nonnull List<Typed> typed) {
		List<Node> arguments = call.arguments();
		GateType element = list(call, 0, typed.get(0));
		Node conditionNode = arguments.get(1);
		List<Typed> checked = new ArrayList<>(typed);
		if (! (conditionNode instanceof Node.StringLiteral literal)) {
			notLiteral(conditionNode, COUNT, "condition");
		}
		else {
			String condition = literal.value();
			if (condition.isBlank()) {
				typer.refuse(literal, literal.offset(), GateRules.FUNCTION_LITERAL, "''", "a condition",
								"`count` needs a condition", null, false, GateType.UNKNOWN, GateType.UNKNOWN, null);
			}
			else {
				String fix = typer.nestedProblems(literal, COUNT, condition(condition, element), condition, 0, gated(element));
				if (fix != null) {
					checked.set(1, new Typed(GateType.STRING, fix, false));
				}
			}
		}
		return new Typed(GateType.LONG, typer.splice(call, arguments, checked), false);
	}

	/**
	 * Types a {@code count} condition in the context it runs in; a syntax problem is given with the parser's
	 * replacement, if any, made in the condition as its fix.
	 *
	 * @param condition the condition, not blank
	 * @param element the elements' type, or {@code null} when it is not known
	 * @return the condition's result
	 */
	private @Nonnull ExpressionTyper.Nested condition(@Nonnull String condition, @Nullable GateType element) {
		try {
			return ExpressionTyper.nested(condition, ExpressionParser.parse(condition), nestedContext(element, GateType.BOOLEAN, true));
		}
		catch (GateSyntaxException e) {
			GateProblem problem = e.getProblem();
			String replacement = problem.replacement();
			int offset = problem.offset();
			String fixed = (replacement == null) ? null
								: condition.substring(0, offset) + replacement + condition.substring(offset + problem.length());
			return new ExpressionTyper.Nested(GateResult.refuse(List.of(problem)), fixed, List.of(syntaxWhat(problem)));
		}
	}

	/**
	 * Returns what a syntax problem's message says is wrong, without its position, the whole corrected text or the
	 * full stop, to put after the outer literal's position.
	 *
	 * @param problem the parser's problem
	 * @return the message's middle
	 */
	private static @Nonnull String syntaxWhat(@Nonnull GateProblem problem) {
		String message = problem.message();
		String what = message.substring(message.indexOf(": ") + 2);
		int write = (problem.replacement() == null) ? -1 : what.lastIndexOf(" Write `");
		if (write >= 0) {
			what = what.substring(0, write);
		}
		return what.endsWith(".") ? what.substring(0, what.length() - 1) : what;
	}

	/**
	 * Returns the context a list function's condition or attribute is checked in: the data mode with the element's
	 * document for beans, the task mode with the row as {@code bean} for a task's rows, and in the metadata mode, the
	 * metadata mode. A {@code count} condition is evaluated through the gate at run time, so in the metadata mode it is
	 * checked in the mode it runs in when its elements' type is known.
	 *
	 * @param element the element's type, or {@code null} when it is not known
	 * @param target the result's type, or {@code null}
	 * @param condition {@code true} for a {@code count} condition
	 * @return the context
	 */
	private @Nonnull GateContext nestedContext(@Nullable GateType element, @Nullable GateType target, boolean condition) {
		GateContext outer = typer.context();
		GateContext.Mode outerMode = outer.mode();
		Customer customer = outer.customer();
		boolean metadata = (outerMode == GateContext.Mode.METADATA) && (! (condition && gated(element)));
		if (element instanceof GateType.Fields row) {
			GateContext.Mode mode = metadata ? outerMode : GateContext.Mode.TASK;
			return new GateContext(mode, customer, null, Map.of("bean", row), target);
		}
		Document document = (element instanceof GateType.Beans beans) ? beans.document() : null;
		GateContext.Mode mode = metadata ? outerMode : GateContext.Mode.DATA;
		return new GateContext(mode, customer, document, Map.of(), target);
	}

	/**
	 * Tells whether a {@code count} condition over elements of a type is checked as the gate checks it at run time:
	 * when the elements are beans of a document or a task's rows.
	 *
	 * @param element the elements' type, or {@code null} when it is not known
	 * @return {@code true} when every rule applies to the condition
	 */
	private static boolean gated(@Nullable GateType element) {
		return (element instanceof GateType.Beans) || (element instanceof GateType.Fields);
	}

	/**
	 * Types {@code newDecimal2/5/10(number)}, {@code newDecimal2/5/10FromString(text)} and
	 * {@code newDecimal2/5/10FromDecimal(decimal)}.
	 *
	 * @param call the call
	 * @param typed the arguments' types
	 * @param spliced the call's text with its arguments' fixes
	 * @return the decimal type
	 */
	private @Nonnull Typed newDecimal(@Nonnull Node.FunctionCall call, @Nonnull List<Typed> typed, @Nullable String spliced) {
		String name = call.name();
		String rest = name.substring(NEW_DECIMAL.length());
		String suffix = rest.replaceFirst("^\\d+", "");
		int scale = Integer.parseInt(rest.substring(0, rest.length() - suffix.length()));
		GateType result = ExpressionTyper.decimalType(scale);
		Node argument = call.arguments().get(0);
		Typed argumentType = typed.get(0);
		GateType given = argumentType.type();
		Kind kind = GateTypes.kind(given);
		String text = typer.text(argument, argumentType);
		if ((kind == Kind.UNKNOWN) || (typer.mode() == GateContext.Mode.METADATA)) {
			return new Typed(result, spliced, false);
		}
		Typed accepted;
		if (suffix.isEmpty()) {
			accepted = fromNumber(argument, kind, scale, result, spliced);
		}
		else if ("FromString".equals(suffix)) {
			accepted = fromString(name, argument, kind, result, spliced);
		}
		else {
			accepted = (kind == Kind.DECIMAL) ? new Typed(result, spliced, false) : null;
		}
		if (accepted != null) {
			return accepted;
		}
		String fix = ExpressionTyper.toDecimal(scale, kind, text);
		String rule = (kind == Kind.UNTYPED) ? GateRules.UNTYPED_VALUE : GateRules.ARGUMENT_TYPE;
		String expected = Objects.requireNonNull(GateFunctions.get(name)).parameters().get(0);
		String found = GateTypes.describe(given);
		return typer.refuse(call, argument.offset(), rule, found, expected, "`" + name + TAKES + expected + NOT + found, fix, false, result, result,
							spliced);
	}

	/**
	 * Types the argument of {@code newDecimalN(number)}: a decimal literal is met at the scale, and a whole number or
	 * measure is accepted.
	 *
	 * @param argument the argument
	 * @param kind its kind
	 * @param scale the scale
	 * @param result the decimal type
	 * @param spliced the call's text with its arguments' fixes
	 * @return the type, or {@code null} when the argument is refused
	 */
	private @Nullable Typed fromNumber(@Nonnull Node argument, @Nonnull Kind kind, int scale, @Nonnull GateType result, @Nullable String spliced) {
		if (argument instanceof Node.DecimalLiteral literal) {
			Typed met = typer.meet(literal, scale);
			return new Typed(result, met.fix(), false);
		}
		return ((kind == Kind.WHOLE) || (kind == Kind.MEASURE)) ? new Typed(result, spliced, false) : null;
	}

	/**
	 * Types the argument of {@code newDecimalNFromString(text)}: text, and a string literal in plain decimal notation.
	 *
	 * @param name the function's name
	 * @param argument the argument
	 * @param kind its kind
	 * @param result the decimal type
	 * @param spliced the call's text with its arguments' fixes
	 * @return the type, or {@code null} when the argument is refused
	 */
	private @Nullable Typed fromString(@Nonnull String name, @Nonnull Node argument, @Nonnull Kind kind, @Nonnull GateType result, @Nullable String spliced) {
		if ((kind != Kind.TEXT) && (kind != Kind.UNTYPED)) {
			return null;
		}
		if (argument instanceof Node.StringLiteral literal) {
			String value = literal.value();
			int literalOffset = literal.offset();
			if (! ExpressionTyper.plainDecimal(value)) {
				return typer.refuse(literal, literalOffset, GateRules.FUNCTION_LITERAL, "'" + value + '\'', "a decimal in plain notation",
									"`" + name + "` needs a decimal in plain notation with at most 64 digits before and after the point, such as '1.50'",
									null, false, result, result, spliced);
			}
			int scale = GateTypes.decimalScale(result);
			if (! ExpressionTyper.keptWhole(new BigDecimal(value), scale)) {
				return typer.refuse(literal, literalOffset, GateRules.FUNCTION_LITERAL, "'" + value + '\'', ExpressionTyper.digitsKept(scale),
									ExpressionTyper.roundsDigits(name, scale, value), null, false, result, result, spliced);
			}
		}
		return new Typed(result, spliced, false);
	}

	/**
	 * Types a Skyve temporal value made from a {@code java.time} value, such as {@code newDateOnlyFromLocalDate}.
	 *
	 * @param call the call
	 * @param typed the arguments' types
	 * @param spliced the call's text with its arguments' fixes
	 * @return the temporal type
	 */
	private @Nonnull Typed fromJavaTime(@Nonnull Node.FunctionCall call, @Nonnull List<Typed> typed, @Nullable String spliced) {
		String name = call.name();
		int from = name.indexOf("FromLocal");
		String made = name.substring("new".length(), from);
		AttributeType type;
		if ("DateOnly".equals(made)) {
			type = AttributeType.date;
		}
		else if ("TimeOnly".equals(made)) {
			type = AttributeType.time;
		}
		else {
			type = "DateTime".equals(made) ? AttributeType.dateTime : AttributeType.timestamp;
		}
		GateType result = new GateType.Value(type, null);
		String source = name.substring(from + "From".length());
		Class<?> expected;
		if ("LocalDate".equals(source)) {
			expected = LocalDate.class;
		}
		else {
			expected = "LocalTime".equals(source) ? LocalTime.class : LocalDateTime.class;
		}
		Node argument = call.arguments().get(0);
		GateType argumentType = typed.get(0).type();
		Kind kind = GateTypes.kind(argumentType);
		if ((kind == Kind.UNKNOWN) || expected.equals(GateTypes.javaTime(argumentType)) || (typer.mode() == GateContext.Mode.METADATA)) {
			return new Typed(result, spliced, false);
		}
		return typer.refuse(call, argument.offset(), GateRules.ARGUMENT_TYPE, GateTypes.describe(argumentType), "a " + source,
							"`" + name + "` takes a " + source + NOT + GateTypes.describe(argumentType), null, false, result, result, spliced);
	}

	/**
	 * Refuses an argument that must be a string literal.
	 *
	 * @param node the argument
	 * @param function the function's name
	 * @param what what the literal is, such as {@code pattern}
	 */
	private void notLiteral(@Nonnull Node node, @Nonnull String function, @Nonnull String what) {
		typer.refuse(node, node.offset(), GateRules.FUNCTION_LITERAL, "an expression", A_STRING_LITERAL,
						"the " + what + " of `" + function + "` must be a string literal, so that the gate can check it",
						null, false, GateType.UNKNOWN, GateType.UNKNOWN, null);
	}
}
