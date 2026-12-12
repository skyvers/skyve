package org.skyve.impl.web.service.agent;

import java.lang.reflect.Method;
import java.lang.reflect.Modifier;
import java.time.LocalDate;
import java.time.LocalDateTime;
import java.time.LocalTime;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Comparator;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeSet;

import org.skyve.domain.app.AppConstants;
import org.skyve.impl.bind.ELFunctions;
import org.skyve.impl.bind.gate.ExpressionGate;
import org.skyve.impl.bind.gate.GateContext;
import org.skyve.impl.bind.gate.GateLimits;
import org.skyve.impl.bind.gate.GateProblem;
import org.skyve.impl.bind.gate.GateResult;
import org.skyve.impl.bind.gate.GateRules;
import org.skyve.impl.bind.gate.GateType;
import org.skyve.metadata.controller.AllowedMethods;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.model.document.Document;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The expression guide: what an agent must know to write an expression that the expression gate
 * ({@link ExpressionGate}) accepts the first time. Its core is part of {@value AgentToolNames#DESCRIBE_SYSTEM}'s
 * answer; its full lists are the MCP resource {@value #URI}, and {@value AgentToolNames#DESCRIBE_SYSTEM}'s answer with
 * {@value AgentToolNames#EXPRESSION_LISTS_KEY}.
 *
 * <p>The lists are generated from the gate: the functions from {@link ExpressionGate#functions()} with their
 * signatures from {@link ELFunctions}; the methods allowed on each type from {@link ExpressionGate#members}; the methods
 * the application allows from {@link AllowedMethods#allowedMethodNames()}; and the refused forms by checking an
 * example of each with the gate, which gives its message and replacement. An example the gate accepts, in the lists or
 * in the core, fails the guide loudly, as the guide must never say that the gate refuses what it accepts. The core's
 * limits come from {@link GateLimits}; its prose names decimal methods and functions from constants
 * ({@link #DECIMAL_METHODS}, {@link #DECIMAL_COMPARISONS}, {@link #CORE_FUNCTIONS}), which a test checks against the
 * gate's lists. The rest of the core's prose is written by hand, and tests check what it claims against the gate.
 *
 * <p>Threading: stateless and thread-safe.
 */
public final class ExpressionGuide {
	/** The guide's resource. */
	public static final String URI = "skyve://expressions";
	/** The guide's resource's name. */
	public static final String NAME = "expressions";
	/** The guide's resource's title. */
	public static final String TITLE = "Skyve expressions";
	/** The guide's resource's description. */
	public static final String DESCRIPTION = "How to write the expressions of agent tasks and stored templates that " +
												"Skyve accepts: the functions with their signatures, the methods " +
												"allowed on each type, and the refused forms with their replacements.";
	/** The media type of the guide's resource. */
	public static final String MIME_TYPE = "text/markdown";

	/** The key of a function's or method list's name. */
	static final String NAME_KEY = "name";
	/** The key of a function's signatures. */
	static final String SIGNATURES_KEY = "signatures";
	/** The key of a method list's receiver type. */
	static final String TYPE_KEY = "type";
	/** The key of a method list's methods. */
	static final String METHODS_KEY = "methods";
	/** The key of a refused example's expression. */
	static final String EXPRESSION_KEY = "expression";
	/** The key of a refused example's problems. */
	static final String PROBLEMS_KEY = "problems";
	/** The key of a problem's rule. */
	static final String RULE_KEY = "rule";
	/** The key of a problem's message. */
	static final String MESSAGE_KEY = "message";
	/** The key of a problem's replacement. */
	static final String REPLACEMENT_KEY = "replacement";
	/** The key of the lists' functions. */
	static final String FUNCTIONS_KEY = "functions";
	/** The key of the lists' methods by type. */
	static final String TYPES_KEY = "types";
	/** The key of the lists' refused forms. */
	static final String REFUSED_KEY = "refused";
	/** The key of the lists' methods that the application allows, on whatever class declares them. */
	static final String ALLOWED_METHODS_KEY = "allowedMethods";
	/** The key of where a refused example is checked: {@value #IN_A_TASK} or {@value #IN_STORED_TEXT}. */
	static final String CHECKED_IN_KEY = "checkedIn";
	/** A refused example checked as an agent task's expression. */
	static final String IN_A_TASK = "task";
	/** A refused example checked as stored text, the data mode, in which an enumeration is not its code. */
	static final String IN_STORED_TEXT = "stored text";

	/** The name of the record in an expression. */
	private static final String BEAN = "bean";

	/** The decimal methods the core names for arithmetic, in its order. */
	static final List<String> DECIMAL_METHODS = List.of("add", "subtract", "multiply", "divide", "negate", "abs", "min", "max");
	/** The decimal methods the core names for comparisons, in its order. */
	static final List<String> DECIMAL_COMPARISONS = List.of("greaterThan", "lessThan", "greaterThanOrEqual", "lessThanOrEqual", "compareTo");
	/** The function the core teaches for a decimal literal, as {@code Decimal2('0.1')} fails beside a function call. */
	static final String DECIMAL_FROM_TEXT = "newDecimal2FromString";
	/** The function the core teaches to narrow a decimal to two places. */
	static final String DECIMAL_FROM_DECIMAL = "newDecimal2FromDecimal";
	/** The function the core teaches to make a whole number a decimal. */
	static final String DECIMAL_FROM_WHOLE = "newDecimal2";
	/** The function the core teaches to format a value. */
	static final String FORMAT = "format";
	/** The function the core teaches to work in five places, from a decimal of fewer. */
	static final String DECIMAL5_FROM_DECIMAL = "newDecimal5FromDecimal";
	/** The function the core teaches for a five-place decimal literal. */
	static final String DECIMAL5_FROM_TEXT = "newDecimal5FromString";
	/** A decimal2 product, which keeps two places: 5.00 when {@code bean.amount} is 49.95. */
	static final String CENTS_EXAMPLE = "bean.amount.multiply(" + DECIMAL_FROM_TEXT + "('0.1'))";
	/** The same product in five places, which keeps them: 4.99500 when {@code bean.amount} is 49.95. */
	static final String MORE_PLACES_EXAMPLE = DECIMAL5_FROM_DECIMAL + "(bean.amount).multiply(" + DECIMAL5_FROM_TEXT + "('0.1'))";
	/** The functions the core names in its prose. */
	static final List<String> CORE_FUNCTIONS = List.of(DECIMAL_FROM_TEXT,
														DECIMAL_FROM_DECIMAL,
														DECIMAL_FROM_WHOLE,
														FORMAT,
														DECIMAL5_FROM_DECIMAL,
														DECIMAL5_FROM_TEXT,
														"sum",
														"min",
														"max");

	/**
	 * The fields of the record that the examples are typed against, in a task: {@code bean} with these fields.
	 */
	private static final Map<String, GateType> EXAMPLE_FIELDS = exampleFields();

	/**
	 * The examples of refused forms, by the rule each shows: one for each rule the gate reports in metadata too
	 * ({@link GateRules#METADATA_WARNINGS}: the wrong answers and the forms that always fail), and one for each of the
	 * refusals an agent meets most, a list literal, a method off the list and arithmetic on an untyped value. Each is
	 * checked with the gate in a task whose {@code bean} has {@link #EXAMPLE_FIELDS}, except those of
	 * {@link #STORED_TEXT_EXAMPLES}, which are checked as stored text.
	 */
	static final Map<String, String> EXAMPLES = Map.ofEntries(Map.entry(GateRules.DECIMAL_OPERATOR, "bean.amount > 0"),
																Map.entry(GateRules.DECIMAL_LITERAL, "bean.total.multiply(0.1)"),
																Map.entry(GateRules.WHOLE_DIVISION, "bean.quantity / 3"),
																Map.entry(GateRules.NARROWING_SCALE, "bean.total.add(bean.rate)"),
																Map.entry(GateRules.ENUM_STRING, "bean.contactType == 'Person'"),
																Map.entry(GateRules.LOSSY_ARGUMENT, "bean.name.substring(bean.total)"),
																Map.entry(GateRules.CONSTRUCTOR_WITH_FUNCTION, "newDecimal2(bean.quantity).multiply(Decimal2('0.5'))"),
																Map.entry(GateRules.COLLECTION_LITERAL, "[bean.quantity, 2]"),
																Map.entry(GateRules.UNKNOWN_METHOD, "bean.name.getClass()"),
																Map.entry(GateRules.UNTYPED_VALUE, "stash['x'] * 2"));

	/**
	 * The rules whose examples are checked as stored text, against {@code admin.Contact} in the data mode: in a task an
	 * enumeration is its code, so the comparison with the code is right there, and a task has no {@code stash}.
	 */
	static final Set<String> STORED_TEXT_EXAMPLES = Set.of(GateRules.ENUM_STRING, GateRules.UNTYPED_VALUE);

	/** The core's two examples of messages: an operator on a decimal with a decimal literal, and a comparison. */
	static final List<String> CORE_EXAMPLES = List.of("bean.total * 0.1", "bean.amount > 0");

	/** The types whose allowed methods the lists give, by the name the guide gives each. */
	static final Map<String, GateType> RECEIVERS = receivers();

	/**
	 * Prevents instances: the guide is static.
	 */
	private ExpressionGuide() {
	}

	/**
	 * Returns the guide's core, for {@value AgentToolNames#DESCRIBE_SYSTEM}: the subset in short, decimals by their
	 * methods with two of the gate's messages, the functions, nulls, and where the full lists are.
	 *
	 * @param gate the gate
	 * @param customer the customer whose metadata types the examples
	 * @return the core, as Markdown; never {@code null}
	 * @throws IllegalStateException if the gate accepts one of the {@link #CORE_EXAMPLES}, which the core shows as refused
	 */
	static @Nonnull String core(@Nonnull ExpressionGate gate, @Nonnull Customer customer) {
		int methods = DECIMAL_METHODS.size();
		int comparisons = DECIMAL_COMPARISONS.size();
		StringBuilder result = new StringBuilder(4096);
		result.append("Skyve checks an expression before it runs it: an agent task's expressions, and the {el:...} ")
				.append("parts of templates that users store (communications, report templates, export columns, tag ")
				.append("conditions). It accepts a strict subset of EL, typed from the metadata. A refusal by the gate gives ")
				.append("each problem's rule in brackets, then where (line and column), what it found, what it expected, ")
				.append("and how to write it instead; one when the expression runs says what it uses.\n\n")
				.append("- Literals: 'text' or \"text\", whole numbers, true, false, null. No decimal literals: write ")
				.append(DECIMAL_FROM_TEXT).append("('0.1') (or newDecimal5FromString, newDecimal10FromString). ")
				.append("Decimal2('0.1') works only in an expression that calls no function, as EL cannot find the ")
				.append("constructor beside a function.\n")
				.append("- Names: bean (in a task, the fields the view shows, by binding: bean.contact.name; in a stored ")
				.append("template, the record), a task's inputs and variables, an enumeration's constants as ")
				.append("Type.constant, and Decimal2.ZERO and the like. In stored templates user and stash are untyped: ")
				.append("compare them with null, test them with empty, or join them as text. Any other name is refused, ")
				.append("as is a field the view hides or a secret one.\n")
				.append("- Access: a.b, a['b'], and list[0] with a whole number.\n")
				.append("- Operators: + - * / div % mod, == != < > <= >= (eq ne lt gt le ge), && || ! (and or not), ")
				.append("empty, ? :, += to join text, and parentheses, each only on the types it gives the right answer ")
				.append("for.\n")
				.append("- Refused: ; = ->, set, list and map literals, class names, static members other than the ")
				.append("Decimal ones, methods off the list for their type (other than those the application allows), ")
				.append("and ${ or #{ inside an expression.\n")
				.append("- Limits: ").append(GateLimits.MAX_LENGTH).append(" characters, ").append(GateLimits.MAX_DEPTH)
				.append(" levels of nesting, and a tree ").append(GateLimits.MAX_HEIGHT).append(" nodes high, which a ")
				.append("chain of about that many operators reaches.\n\n")
				.append("Decimals (decimal2, decimal5, decimal10) stay Skyve decimals, and EL's operators give wrong ")
				.append("answers on them, so every operator with a decimal side is refused, comparisons included. Use ")
				.append("their methods, as Java does: a.").append(DECIMAL_METHODS.get(0)).append("(b), ")
				.append(String.join(", ", DECIMAL_METHODS.subList(1, methods))).append("; a.")
				.append(DECIMAL_COMPARISONS.get(0)).append("(0), ")
				.append(String.join(", ", DECIMAL_COMPARISONS.subList(1, comparisons - 1))).append("; a.")
				.append(DECIMAL_COMPARISONS.get(comparisons - 1)).append("(b) == 0 for ")
				.append("equality. The receiver decides the result's type and scale, rounding half up, and an argument ")
				.append("with more places than its receiver is refused: narrow it first with ").append(DECIMAL_FROM_DECIMAL)
				.append("(rate). Make a whole number a decimal with ").append(DECIMAL_FROM_WHOLE).append("(quantity). / ")
				.append("and div of two whole numbers are refused: ").append(DECIMAL_FROM_WHOLE).append("(quantity).divide(")
				.append(DECIMAL_FROM_WHOLE).append("(3)); mod of whole numbers is exact. Whole numbers wrap silently ")
				.append("past ").append(Long.MAX_VALUE).append(", and a decimal passed where a whole number is taken ")
				.append("loses its places, so that is refused too. A decimal2 result keeps two places, rounded half ")
				.append("up: ").append(CENTS_EXAMPLE).append(" is 5.00 when bean.amount is 49.95. To keep more, work in ")
				.append("decimal5: ").append(MORE_PLACES_EXAMPLE).append(" is 4.99500.\n");
		GateContext task = taskContext(customer);
		List<Map<String, Object>> examples = new ArrayList<>(CORE_EXAMPLES.size());
		for (String example : CORE_EXAMPLES) {
			examples.add(refusedOrFail(gate, example, task, IN_A_TASK, "an example of the core's"));
		}
		result.append("For example, with bean.total and bean.amount decimal2:\n");
		appendRefused(result, examples);
		result.append("\nEnumerations: in a task an enumeration is its code, so == 'code' is right there: ")
				.append("bean.contactType == 'Person'. In stored text it is the enumeration, which EL compares with its ")
				.append("constant's name: bean.contactType == 'person'.\n")
				.append("\nFunctions: ").append(String.join(", ", sortedFunctions(gate))).append(". ")
				.append(FORMAT).append("(value, 'pattern') takes a pattern of at most ")
				.append(GateLimits.MAX_FORMAT_PATTERN).append(" characters that suits the ")
				.append("value's type: a number pattern for a number, which may carry text ('#,##0.00 kg'), and a date ")
				.append("pattern for a date, wide enough for the years 1 to 10000.\n\n")
				.append("Nulls: a decimal's methods give null when the decimal they are called on is null, and throw ")
				.append("when an argument is null, so guard an argument: empty bean.tax ? bean.amount : ")
				.append("bean.amount.add(bean.tax). EL's own arithmetic takes null as 0 and its comparisons give false; ")
				.append("a condition reads null as false. sum, min and max of an empty list give null.\n\n")
				.append("The full lists, each function's signatures, the methods allowed on each type and the refused ")
				.append("forms with their replacements, are the resource ").append(URI).append(", and ")
				.append(AgentToolNames.DESCRIBE_SYSTEM).append(" with ").append(AgentToolNames.EXPRESSION_LISTS_KEY)
				.append(": true.\n");
		return result.toString();
	}

	/**
	 * Returns the guide's full lists, for {@value AgentToolNames#DESCRIBE_SYSTEM} with
	 * {@value AgentToolNames#EXPRESSION_LISTS_KEY}: the functions with their signatures, the methods allowed on each
	 * type, the methods the application allows, and the refused forms with the gate's messages and replacements.
	 *
	 * @param gate the gate
	 * @param customer the customer whose metadata types the examples
	 * @return a new map of {@value #FUNCTIONS_KEY}, {@value #TYPES_KEY}, {@value #ALLOWED_METHODS_KEY} and
	 * 			{@value #REFUSED_KEY}; never {@code null}
	 * @throws IllegalStateException if the gate accepts one of the {@link #EXAMPLES}, which the guide would show as refused
	 */
	static @Nonnull Map<String, Object> lists(@Nonnull ExpressionGate gate, @Nonnull Customer customer) {
		List<Map<String, Object>> functions = new ArrayList<>();
		for (String name : sortedFunctions(gate)) {
			Map<String, Object> function = new LinkedHashMap<>(4);
			function.put(NAME_KEY, name);
			function.put(SIGNATURES_KEY, signatures(name));
			functions.add(function);
		}
		GateContext context = taskContext(customer);
		List<Map<String, Object>> types = new ArrayList<>(RECEIVERS.size());
		for (Map.Entry<String, GateType> receiver : RECEIVERS.entrySet()) {
			Map<String, Object> type = new LinkedHashMap<>(4);
			type.put(TYPE_KEY, receiver.getKey());
			type.put(METHODS_KEY, gate.members(receiver.getValue(), context));
			types.add(type);
		}
		Map<String, Object> result = new LinkedHashMap<>(8);
		result.put(FUNCTIONS_KEY, functions);
		result.put(TYPES_KEY, types);
		result.put(ALLOWED_METHODS_KEY, new ArrayList<>(new TreeSet<>(AllowedMethods.allowedMethodNames())));
		result.put(REFUSED_KEY, refusedExamples(gate, customer));
		return result;
	}

	/**
	 * Returns the guide as the resource {@value #URI} gives it: the core, then the full lists.
	 *
	 * @param gate the gate
	 * @param customer the customer whose metadata types the examples
	 * @return the guide, as Markdown; never {@code null}
	 * @throws IllegalStateException as {@link #lists} throws it
	 */
	public static @Nonnull String resource(@Nonnull ExpressionGate gate, @Nonnull Customer customer) {
		StringBuilder result = new StringBuilder(8192);
		result.append("# ").append(TITLE).append("\n\n").append(core(gate, customer));
		Map<String, Object> lists = lists(gate, customer);
		result.append("\n## Functions\n\n");
		for (Map<String, Object> function : list(lists, FUNCTIONS_KEY)) {
			for (Object signature : (List<?>) function.get(SIGNATURES_KEY)) {
				result.append("- ").append(signature).append('\n');
			}
		}
		result.append("\n## Methods by type\n\nThe methods allowed on a value of each type; any other is refused.\n\n");
		for (Map<String, Object> type : list(lists, TYPES_KEY)) {
			result.append("- ").append(type.get(TYPE_KEY)).append(": ")
					.append(String.join(", ", strings((List<?>) type.get(METHODS_KEY)))).append('\n');
		}
		List<String> allowed = strings((List<?>) lists.get(ALLOWED_METHODS_KEY));
		result.append("\n## Methods the application allows\n\nThe application allows these methods too, on the classes ")
				.append("that declare them: ")
				.append(allowed.isEmpty() ? "none" : String.join(", ", allowed)).append(".\n");
		result.append("\n## Refused forms\n\nEach example is checked as it says: in a task, with bean.total and bean.amount ")
				.append("decimal2, bean.rate decimal5, bean.quantity integer and bean.name text; or in stored text, ")
				.append("with bean an admin.Contact, whose contactType is an enumeration, and stash untyped.\n\n");
		appendRefused(result, list(lists, REFUSED_KEY));
		return result.toString();
	}

	/**
	 * Returns the refused examples, checked with the gate, in the order of {@link #EXAMPLES}' rules sorted by name.
	 *
	 * @param gate the gate
	 * @param customer the customer
	 * @return the examples, each with where it is checked and its problems; never {@code null}
	 * @throws IllegalStateException if the gate accepts an example
	 */
	private static @Nonnull List<Map<String, Object>> refusedExamples(@Nonnull ExpressionGate gate, @Nonnull Customer customer) {
		List<Map<String, Object>> result = new ArrayList<>(EXAMPLES.size());
		GateContext task = taskContext(customer);
		GateContext storedText = contactContext(customer);
		for (String rule : new TreeSet<>(EXAMPLES.keySet())) {
			boolean stored = STORED_TEXT_EXAMPLES.contains(rule);
			result.add(refusedOrFail(gate,
										EXAMPLES.get(rule),
										stored ? storedText : task,
										stored ? IN_STORED_TEXT : IN_A_TASK,
										"the example of " + rule));
		}
		return result;
	}

	/**
	 * Checks an example with the gate, which must refuse it.
	 *
	 * @param gate the gate
	 * @param expression the example
	 * @param context the context to check it in
	 * @param checkedIn where the context is, {@value #IN_A_TASK} or {@value #IN_STORED_TEXT}
	 * @param what what the example is, for the failure
	 * @return the example with where it is checked and its problems
	 * @throws IllegalStateException if the gate accepts the example
	 */
	private static @Nonnull Map<String, Object> refusedOrFail(@Nonnull ExpressionGate gate,
																@Nonnull String expression,
																@Nonnull GateContext context,
																@Nonnull String checkedIn,
																@Nonnull String what) {
		Map<String, Object> result = refused(gate, expression, context, checkedIn);
		if (result == null) {
			throw new IllegalStateException("The expression gate accepts the guide's " + what + ", " + expression +
												", which the guide shows as refused");
		}
		return result;
	}

	/**
	 * Checks an example with the gate.
	 *
	 * @param gate the gate
	 * @param expression the example
	 * @param context the context to check it in
	 * @param checkedIn where the context is, {@value #IN_A_TASK} or {@value #IN_STORED_TEXT}
	 * @return the example with where it is checked and its problems, or {@code null} if the gate accepts it
	 */
	private static @Nullable Map<String, Object> refused(@Nonnull ExpressionGate gate,
															@Nonnull String expression,
															@Nonnull GateContext context,
															@Nonnull String checkedIn) {
		GateResult result = gate.check(expression, context);
		if (result.accepted()) {
			return null;
		}
		List<GateProblem> found = result.problems();
		List<Map<String, Object>> problems = new ArrayList<>(found.size());
		for (GateProblem problem : found) {
			Map<String, Object> each = new LinkedHashMap<>(4);
			each.put(RULE_KEY, problem.rule());
			each.put(MESSAGE_KEY, problem.message());
			String replacement = problem.replacement();
			if (replacement != null) {
				each.put(REPLACEMENT_KEY, replacement);
			}
			problems.add(each);
		}
		Map<String, Object> refused = new LinkedHashMap<>(4);
		refused.put(EXPRESSION_KEY, expression);
		refused.put(CHECKED_IN_KEY, checkedIn);
		refused.put(PROBLEMS_KEY, problems);
		return refused;
	}

	/**
	 * Appends refused examples as a list: each expression with where it is checked, then each of its problems'
	 * messages, with the replacement of the problem's span when there is one.
	 *
	 * @param result the text to append to
	 * @param examples the refused examples
	 */
	private static void appendRefused(@Nonnull StringBuilder result, @Nonnull List<Map<String, Object>> examples) {
		for (Map<String, Object> example : examples) {
			result.append("- ").append(example.get(EXPRESSION_KEY)).append(" (in ").append(example.get(CHECKED_IN_KEY)).append(")\n");
			for (Map<String, Object> problem : list(example, PROBLEMS_KEY)) {
				result.append("  - ").append(problem.get(RULE_KEY)).append(": ").append(problem.get(MESSAGE_KEY));
				Object replacement = problem.get(REPLACEMENT_KEY);
				if (replacement != null) {
					result.append(" (replace with ").append(replacement).append(')');
				}
				result.append('\n');
			}
		}
	}

	/**
	 * Returns the functions the gate allows, sorted.
	 *
	 * @param gate the gate
	 * @return the names; never {@code null}
	 */
	private static @Nonnull List<String> sortedFunctions(@Nonnull ExpressionGate gate) {
		return new ArrayList<>(new TreeSet<>(gate.functions()));
	}

	/**
	 * Returns a function's signatures, from the public static methods of {@link ELFunctions} of its name, as
	 * {@code name(Type, Type) -> Type}, sorted.
	 *
	 * @param name the function
	 * @return the signatures; never empty
	 * @throws IllegalStateException if {@link ELFunctions} has no public static method of the name, as the gate allows
	 * 			only functions registered from it
	 */
	static @Nonnull List<String> signatures(@Nonnull String name) {
		Set<String> result = new TreeSet<>();
		for (Method method : ELFunctions.class.getMethods()) {
			if (method.getName().equals(name) && Modifier.isStatic(method.getModifiers())) {
				StringBuilder signature = new StringBuilder(64).append(name).append('(');
				Class<?>[] parameters = method.getParameterTypes();
				for (int i = 0; i < parameters.length; i++) {
					if (i > 0) {
						signature.append(", ");
					}
					signature.append(parameters[i].getSimpleName());
				}
				signature.append(") -> ").append(method.getReturnType().getSimpleName());
				result.add(signature.toString());
			}
		}
		if (result.isEmpty()) {
			throw new IllegalStateException("The expression gate allows the function " + name + ", which ELFunctions does not define");
		}
		return new ArrayList<>(result);
	}

	/**
	 * Returns the context the examples are checked in: a task whose {@code bean} has {@link #EXAMPLE_FIELDS}.
	 *
	 * @param customer the customer
	 * @return the context; never {@code null}
	 */
	private static @Nonnull GateContext taskContext(@Nonnull Customer customer) {
		return GateContext.task(customer, Map.of(BEAN, new GateType.Fields(EXAMPLE_FIELDS, null, false)), null);
	}

	/**
	 * Returns the context of the enumeration example: the data mode with {@code bean} an {@code admin.Contact}.
	 *
	 * @param customer the customer
	 * @return the context; never {@code null}
	 */
	private static @Nonnull GateContext contactContext(@Nonnull Customer customer) {
		Document contact = customer.getModule(AppConstants.ADMIN_MODULE_NAME).getDocument(customer, AppConstants.CONTACT_DOCUMENT_NAME);
		return GateContext.data(customer, contact, null);
	}

	/**
	 * Builds {@link #EXAMPLE_FIELDS}.
	 *
	 * @return the fields, in order
	 */
	private static @Nonnull Map<String, GateType> exampleFields() {
		Map<String, GateType> result = new LinkedHashMap<>(8);
		result.put("total", new GateType.Value(AttributeType.decimal2, null));
		result.put("amount", new GateType.Value(AttributeType.decimal2, null));
		result.put("rate", new GateType.Value(AttributeType.decimal5, null));
		result.put("quantity", new GateType.Value(AttributeType.integer, null));
		result.put("name", new GateType.Value(AttributeType.text, null));
		return result;
	}

	/**
	 * Builds {@link #RECEIVERS}.
	 *
	 * @return the types, in the guide's order
	 */
	private static @Nonnull Map<String, GateType> receivers() {
		Map<String, GateType> result = new LinkedHashMap<>(16);
		result.put("text", GateType.STRING);
		for (AttributeType type : Arrays.asList(AttributeType.decimal2,
												AttributeType.decimal5,
												AttributeType.decimal10,
												AttributeType.date,
												AttributeType.time,
												AttributeType.dateTime,
												AttributeType.timestamp,
												AttributeType.geometry)) {
			result.put(type.name(), new GateType.Value(type, null));
		}
		for (Class<?> type : Arrays.asList(LocalDate.class, LocalDateTime.class, LocalTime.class)) {
			result.put(type.getSimpleName(), GateType.of(type));
		}
		return result;
	}

	/**
	 * Returns a list of maps from a map.
	 *
	 * @param map the map
	 * @param key the list's key
	 * @return the list
	 */
	@SuppressWarnings("unchecked")
	private static @Nonnull List<Map<String, Object>> list(@Nonnull Map<String, Object> map, @Nonnull String key) {
		return (List<Map<String, Object>>) map.get(key);
	}

	/**
	 * Returns the strings of a list.
	 *
	 * @param list the list
	 * @return the strings, sorted as given
	 */
	private static @Nonnull List<String> strings(@Nonnull List<?> list) {
		List<String> result = new ArrayList<>(list.size());
		for (Object each : list) {
			result.add(String.valueOf(each));
		}
		result.sort(Comparator.naturalOrder());
		return result;
	}
}
