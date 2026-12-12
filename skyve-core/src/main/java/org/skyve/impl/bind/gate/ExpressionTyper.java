package org.skyve.impl.bind.gate;

import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.lang.reflect.Modifier;
import java.math.BigDecimal;
import java.text.DecimalFormat;
import java.time.DayOfWeek;
import java.time.LocalDate;
import java.time.LocalDateTime;
import java.time.LocalTime;
import java.time.format.DateTimeFormatter;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Collections;
import java.util.Deque;
import java.util.IdentityHashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.TreeSet;
import java.util.function.Function;
import java.util.regex.Pattern;

import org.skyve.domain.Bean;
import org.skyve.domain.ChildBean;
import org.skyve.domain.HierarchicalBean;
import org.skyve.domain.PersistentBean;
import org.skyve.domain.types.Decimal10;
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.Decimal5;
import org.skyve.domain.types.OptimisticLock;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.bind.ELExpressionEvaluator;
import org.skyve.impl.bind.ELFunctions;
import org.skyve.impl.bind.gate.GateTypes.Kind;
import org.skyve.impl.bind.gate.MethodAllowList.Entry;
import org.skyve.impl.bind.gate.MethodAllowList.Parameter;
import org.skyve.impl.bind.gate.MethodAllowList.Receiver;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.model.document.field.Enumeration;
import org.skyve.impl.metadata.model.document.field.Enumeration.EnumeratedValue;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.controller.AllowedMethods;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.model.Extends;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.document.Relation;
import org.skyve.metadata.user.User;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Types an expression's tree against metadata and checks every operator, call and name against the gate's rules: the
 * plan's per-type table, the method allow-list ({@link MethodAllowList}), the functions ({@link GateFunctions}), the
 * names of the context, and the target type. Each problem says where it is, what was found, what was expected, and,
 * where one exists, how to write it instead; when every problem has a fix, each message gives the whole expression
 * with every fix applied.
 *
 * <p>Bindings are typed by their Skyve attribute type, through the document an attribute's document declares (never a
 * subtype, never Java generics). In {@link GateContext.Mode#TASK} values are read as a task reads them.
 * After a refusal with a fix, typing goes on with the type of the fix, so that the whole corrected expression is
 * checked too; in {@link GateContext.Mode#METADATA} it goes on with the type EL gives, and only the rules of
 * {@link GateRules#METADATA_WARNINGS} are reported, so that full EL is never warned about wrongly (except in a
 * {@code count} condition, which runs through the gate: see {@link GateRules#WRONG_ANSWER}).
 *
 * <p>Threading: thread-safe; each check uses its own instance.
 */
public final class ExpressionTyper {
	/**
	 * One chain of names after the task mode's {@code bean} (or a row) that is one binding of the view's fields: the
	 * text from {@link #start()} to {@link #end()} is rewritten as <code>['binding']</code>, so that EL reads the
	 * binding as one key of the map (the task evaluator's <code>bean['a.b']</code> rewrite).
	 *
	 * @param start the offset just after the map's value (after {@code bean}, after <code>]</code> of a row, or after the
	 * 			last <code>)</code> of parentheses around either)
	 * @param end the offset just after the binding's last name
	 * @param binding the binding, such as {@code contact.name}
	 */
	public record BeanBinding(int start, int end, @Nonnull String binding) {
	}

	/**
	 * An expression's type and, when the gate would write it otherwise, its corrected text.
	 *
	 * @param type the type: the fix's type after a refusal with a fix (but in the metadata mode, EL's type)
	 * @param fix the corrected text of the node's span, or {@code null} when it is unchanged
	 * @param compound {@code true} when the corrected text is an operation, which needs parentheses as a receiver
	 */
	record Typed(@Nonnull GateType type, @Nullable String fix, boolean compound) {
	}

	/**
	 * A text edit: the span from {@code start} to {@code end} becomes {@code text}.
	 *
	 * @param start the span's start
	 * @param end the span's end
	 * @param text the text
	 */
	private record Edit(int start, int end, @Nonnull String text) {
	}

	/**
	 * A problem found, its message made when the whole expression's fix is known.
	 *
	 * @param start the start of the span it replaces
	 * @param end the end of that span
	 * @param token the offset of the token it is about
	 * @param rule its rule's code
	 * @param found what was found
	 * @param expected what was expected
	 * @param replacement the text that replaces the span, or {@code null}
	 * @param what the message's middle: what is wrong, as a sentence without a full stop
	 */
	record Pending(int start,
							int end,
							int token,
							@Nonnull String rule,
							@Nonnull String found,
							@Nonnull String expected,
							@Nullable String replacement,
							@Nonnull String what) {
	}

	private static final String THE_PROPERTY = "the property ";
	private static final String A_DECIMAL = "a decimal";
	private static final String PLACES = " places";
	private static final String AT_MOST = "at most ";
	private static final String TAKES = "` takes ";
	private static final String BEAN = "bean";
	private static final String USER = "user";
	private static final String STASH = "stash";
	private static final String DECIMAL = "decimal";
	private static final String NEW_DECIMAL = "newDecimal";
	private static final String FROM_DECIMAL = "FromDecimal(";
	private static final String FROM_STRING = "FromString(";
	private static final String A_BOOLEAN = "a boolean";
	private static final String WRITE = " Write `";
	/** The most places a decimal keeps: {@code Decimal10}'s. */
	private static final int MAX_SCALE = 10;
	/**
	 * Ends the message for a whole literal beyond an {@code int}, a {@code short} or a {@code byte}: any other whole
	 * number is accepted, as the evaluator refuses one beyond the range when it runs.
	 */
	static final String INT_VALUES = " write one within it";
	private static final String GUARD = " guard a value that may be null, as in `empty bean.tax ? bean.amount : bean.amount.add(bean.tax)`";
	/**
	 * Ends a decimal arithmetic operator's message whose fix is a method: called on a null decimal the method gives
	 * null, and given a null argument it throws, where EL's operator takes null as 0.
	 */
	static final String NULL_GUARD = ", and the method gives null for a null decimal and throws for a null argument, where EL takes null as 0:" + GUARD;
	/** Ends the message of {@code -} with a decimal side, whose fix, {@code negate()}, gives null for a null decimal. */
	private static final String NEGATE_NULL_GUARD = ", and the method gives null for a null decimal, where EL takes null as 0:" + GUARD;
	/** Ends a decimal comparison's message whose fix is a method, which throws for a null argument. */
	static final String COMPARISON_NULL_GUARD = ", and the method throws for a null argument:" + GUARD;

	/** Logical operators. */
	private static final Set<String> LOGIC = Set.of("&&", "||", "and", "or");
	/** Text joining. */
	private static final String CONCAT = "+=";

	/** The properties of {@code user} an expression may read, all text but {@code attributes}, a map. */
	private static final Set<String> USER_PROPERTIES = Set.of("id", "name", "contactId", "contactName", "customerName",
																"dataGroupId", "homeModuleName", "languageTag");
	/** The property of {@code user} that is the user's attributes, a map of untyped values. */
	private static final String USER_ATTRIBUTES = "attributes";

	/** The implicit attributes of a bean, for completion and "did you mean". */
	private static final List<String> IMPLICIT = List.of(Bean.DOCUMENT_ID, Bean.BIZ_KEY, Bean.CUSTOMER_NAME, Bean.DATA_GROUP_ID,
															Bean.USER_ID, Bean.MODULE_KEY, Bean.DOCUMENT_KEY, Bean.ORDINAL_NAME,
															Bean.CREATED_KEY, Bean.NOT_CREATED_KEY, Bean.PERSISTED_KEY,
															Bean.NOT_PERSISTED_KEY, Bean.CHANGED_KEY, Bean.NOT_CHANGED_KEY,
															PersistentBean.LOCK_NAME, PersistentBean.VERSION_NAME,
															PersistentBean.TAGGED_NAME, PersistentBean.FLAG_COMMENT_NAME,
															ChildBean.PARENT_NAME, HierarchicalBean.PARENT_ID);

	/** The {@code Decimal} classes an expression may name, by name. */
	private static final Map<String, Class<?>> DECIMAL_CLASSES = Map.of("Decimal2", Decimal2.class, "Decimal5", Decimal5.class, "Decimal10", Decimal10.class);
	/** The constants of each {@code Decimal} class, such as {@code ZERO}. */
	private static final Map<Class<?>, Set<String>> DECIMAL_CONSTANTS = Map.of(Decimal2.class, constants(Decimal2.class),
																				Decimal5.class, constants(Decimal5.class),
																				Decimal10.class, constants(Decimal10.class));
	/**
	 * Plain decimal notation as {@code new BigDecimal(String)} reads it, in ASCII digits and untrimmed, as a
	 * {@code Decimal} constructor's literal must be written: a sign, and digits with a point before, among or after them.
	 */
	private static final Pattern PLAIN_DECIMAL = Pattern.compile("[+-]?(\\d+(\\.\\d*)?|\\.\\d+)");
	/** The most digits a {@code Decimal} constructor's literal may have before the point, and after it. */
	private static final int MAX_DECIMAL_DIGITS = 64;

	private final String text;
	private final GateContext context;
	private final GateContext.Mode mode;
	private final @Nullable Customer customer;
	/** {@code true} in the condition or attribute of a {@code count}, {@code sum}, {@code min} or {@code max}. */
	private final boolean nested;
	private final List<Pending> problems = new ArrayList<>();
	/** The problem of each decimal literal, by node, so that the parent can set the scale it meets. */
	private final Map<Node, Integer> literalProblems = new IdentityHashMap<>();
	/**
	 * The type of each operand of an operator and each branch of a conditional as it was typed, by node, so that an
	 * operator can tell what EL makes of a value read below it, such as a dividend's attributes.
	 */
	private final Map<Node, GateType> operandTypes = new IdentityHashMap<>();
	/** The conditionals whose value is displayed, not used, so that their branches may differ in type. */
	private final Set<Node> displayed = Collections.newSetFromMap(new IdentityHashMap<>());
	/** The bindings of the view's fields read, for the rewrite. */
	private final List<BeanBinding> bindings = new ArrayList<>();
	/** The whole expression with every fix applied, when there are problems and every one has a fix. */
	private @Nullable String fixedWhole;
	/** The middle of each problem's message, in the order of the result's problems. */
	private final List<String> whats = new ArrayList<>();
	/** {@code false} to give the problems no replacement and their messages no fix. */
	private boolean offerFixes = true;
	/**
	 * {@code true} for the metadata mode's second pass, which goes on with each fix's type rather than EL's, to make the
	 * whole corrected expression (a fix can reveal a wrong answer that EL's type hides, as in {@code 0.1 + 0.2}).
	 */
	private boolean fixTypes;
	/** {@code true} once a function other than a {@code Decimal} constructor is called. */
	private boolean functionCalled;
	/**
	 * {@code true} for the metadata mode's second pass when the first found a function call, so that each
	 * {@code Decimal} constructor, which then throws, is written as its fix in the whole corrected expression.
	 */
	private boolean fixConstructors;
	/** The refusal of each {@code Decimal} constructor, reported when the expression also calls a function. */
	private final List<Pending> constructors = new ArrayList<>();

	/**
	 * The result of a check with the whole checked text corrected: a nested check's, or the gate's, which checks a fix
	 * before it offers it.
	 *
	 * @param result the result
	 * @param fixed the checked text with every fix applied, or {@code null} when there is no problem or not every
	 * 			problem has a fix
	 * @param whats the middle of each problem's message (what is wrong), in the order of the result's problems
	 */
	record Nested(@Nonnull GateResult result, @Nullable String fixed, @Nonnull List<String> whats) {
	}

	/**
	 * Creates a typer for one check.
	 *
	 * @param text the expression text
	 * @param context the context
	 * @param nested {@code true} for a condition or attribute of an aggregate function
	 */
	private ExpressionTyper(@Nonnull String text, @Nonnull GateContext context, boolean nested) {
		this.text = text;
		this.context = context;
		mode = context.mode();
		customer = context.customer();
		this.nested = nested;
	}

	/**
	 * Types an expression's tree and checks it against the context.
	 *
	 * <p>Complexity: O(n) in the tree's nodes, apart from the metadata lookups of each name; "did you mean" and the
	 * enumerations of related documents are looked up only for a name the document does not have.
	 *
	 * @param text the expression text the tree was parsed from
	 * @param root the tree
	 * @param context what to check it against
	 * @return the result's type (never {@code null}, also when there are problems) and the problems, in the order of
	 * 			their position
	 */
	public static @Nonnull GateResult type(@Nonnull String text, @Nonnull Node root, @Nonnull GateContext context) {
		return new ExpressionTyper(text, context, false).run(root);
	}

	/**
	 * Types an expression's tree as {@link #type} does, and gives the whole corrected expression too, so that the gate
	 * can check a fix before it offers it.
	 *
	 * @param text the expression text the tree was parsed from
	 * @param root the tree
	 * @param context what to check it against
	 * @param offerFixes {@code false} to give the problems no replacement and their messages no fix
	 * @return the result, the whole corrected expression (when every problem has a fix and fixes are offered) and each
	 * 			problem's middle
	 */
	static @Nonnull Nested typeOffering(@Nonnull String text, @Nonnull Node root, @Nonnull GateContext context, boolean offerFixes) {
		ExpressionTyper typer = new ExpressionTyper(text, context, false);
		typer.offerFixes = offerFixes;
		GateResult result = typer.run(root);
		return new Nested(result, typer.fixedWhole, List.copyOf(typer.whats));
	}

	/**
	 * Returns the chains of names after the task mode's {@code bean}, or after a task row, that read one binding of
	 * several names, so that they can be rewritten as <code>['binding']</code>. A chain reads the longest
	 * binding the fields have, or, when they have none, the binding the document's references lead to.
	 *
	 * @param text the expression text the tree was parsed from
	 * @param root the tree
	 * @param context the task context
	 * @return the bindings, in the order of their position
	 */
	public static @Nonnull List<BeanBinding> beanBindings(@Nonnull String text, @Nonnull Node root, @Nonnull GateContext context) {
		ExpressionTyper typer = new ExpressionTyper(text, context, false);
		typer.run(root);
		List<BeanBinding> result = new ArrayList<>(typer.bindings);
		result.sort((a, b) -> Integer.compare(a.start(), b.start()));
		return result;
	}

	/**
	 * Lists the members of a type for completion (see {@link ExpressionGate#members}).
	 *
	 * @param receiver the type
	 * @param context the context
	 * @return attribute names, enumeration constants and condition names, sorted, then method names (of the type's
	 * 			list, and, but in the task mode, those the application registered for a bean or Java value), sorted,
	 * 			each as {@code name(} when it takes arguments and {@code name()} when it takes none
	 */
	static @Nonnull List<String> members(@Nonnull GateType receiver, @Nonnull GateContext context) {
		ExpressionTyper typer = new ExpressionTyper("", context, false);
		List<String> result = new ArrayList<>(typer.memberNames(receiver));
		result.addAll(typer.methodNames(receiver));
		return result;
	}

	/**
	 * Lists the attribute names, enumeration constants and condition names of a type, for completion.
	 *
	 * @param receiver the type
	 * @return the names, sorted
	 */
	private @Nonnull Set<String> memberNames(@Nonnull GateType receiver) {
		Set<String> result = new TreeSet<>();
		Kind kind = GateTypes.kind(receiver);
		if (kind == Kind.BEAN) {
			result.addAll(attributeNames(((GateType.Beans) receiver).document(), true));
		}
		else if (kind == Kind.ROW) {
			GateType.Fields fields = (GateType.Fields) receiver;
			result.addAll(fields.fields().keySet());
			Document document = fields.document();
			if (document != null) {
				result.addAll(attributeNames(document, false));
			}
		}
		else if (receiver instanceof GateType.Statics statics) {
			result.addAll(constantNames(statics));
		}
		else if ((receiver instanceof GateType.Java java) && User.class.equals(java.type())) {
			result.addAll(USER_PROPERTIES);
			result.add(USER_ATTRIBUTES);
		}
		return result;
	}

	/**
	 * Lists the methods of a type for completion: those of its list, and, but in the task mode, those the application
	 * registered for a bean or Java value.
	 *
	 * @param receiver the type
	 * @return the methods, sorted, each as {@code name(} when it takes arguments and {@code name()} when it takes none
	 */
	private @Nonnull Set<String> methodNames(@Nonnull GateType receiver) {
		Set<String> result = new TreeSet<>();
		Receiver methods = MethodAllowList.receiver(receiver);
		if (methods != null) {
			for (Entry entry : MethodAllowList.entries()) {
				if (entry.receiver() == methods) {
					String name = entry.name();
					result.add(entry.parameters().isEmpty() ? name + "()" : name + '(');
				}
			}
		}
		if ((mode != GateContext.Mode.TASK) && AllowedMethods.hasAny()) {
			Class<?> receiverClass = RegisteredMethods.receiverClass(receiver, customer);
			if (receiverClass != null) {
				result.addAll(RegisteredMethods.members(receiverClass));
			}
		}
		return result;
	}

	/**
	 * Types the tree, checks the target, and makes the result.
	 *
	 * @param root the tree
	 * @return the result
	 */
	private @Nonnull GateResult run(@Nonnull Node root) {
		GateType target = context.target();
		if (target == null) {
			displayed.add(root);
		}
		Typed typed;
		try {
			typed = value(root);
			typed = checkTarget(root, typed, target);
			if (functionCalled) {
				for (Pending constructor : constructors) {
					report(constructor);
				}
			}
		}
		catch (@SuppressWarnings("unused") StackOverflowError e) {
			problems.clear();
			report(new Pending(0, text.length(), 0, GateRules.STACK_OVERFLOW, "more nesting than the typer can follow", "less nesting",
								null, "the expression nests too deeply to type"));
			typed = new Typed(GateType.UNKNOWN, null, false);
		}
		boolean fixPass = (mode == GateContext.Mode.METADATA) && (! fixTypes) && offerFixes && (! problems.isEmpty());
		String passWhole = null;
		if (fixPass) {
			ExpressionTyper fixer = new ExpressionTyper(text, context, nested);
			fixer.fixTypes = true;
			fixer.fixConstructors = functionCalled;
			fixer.run(root);
			passWhole = fixer.fixedWhole;
		}
		return new GateResult(typed.type(), problems(root, typed, fixPass, passWhole));
	}

	/**
	 * Types a node that must be a value: a bare enumeration or {@code Decimal} class name is refused.
	 *
	 * @param node the node
	 * @return the type
	 */
	private @Nonnull Typed value(@Nonnull Node node) {
		Typed result = type(node);
		if (result.type() instanceof GateType.Statics statics) {
			String name = statics.name();
			String example = (statics.enumeration() == null) ? name + ".ZERO" : name + '.' + firstConstant(statics);
			return refuse(node, node.offset(), GateRules.STATIC_ACCESS, GateTypes.describe(statics), "a value",
							"`" + name + "` names " + GateTypes.describe(statics) + ", not a value: name one of its constants, such as `" + example + '`',
							null, false, GateType.UNKNOWN, GateType.UNKNOWN, null);
		}
		return result;
	}

	/**
	 * Returns the type an operand of an operator, or a branch of a conditional, was typed with.
	 *
	 * @param node the operand or branch
	 * @return its type
	 * @throws NullPointerException when the node is no operand or branch typed so far, which is a mistake of the caller
	 */
	@Nonnull GateType operandType(@Nonnull Node node) {
		return Objects.requireNonNull(operandTypes.get(node), "no type was recorded for the operand");
	}

	/**
	 * Types a node.
	 *
	 * @param node the node
	 * @return the type
	 */
	private @Nonnull Typed type(@Nonnull Node node) {
		if (node instanceof Node.StringLiteral) {
			return plain(GateType.STRING);
		}
		if (node instanceof Node.WholeLiteral) {
			return plain(GateType.LONG);
		}
		if (node instanceof Node.DecimalLiteral literal) {
			return decimalLiteral(literal, 0);
		}
		if (node instanceof Node.BooleanLiteral) {
			return plain(GateType.BOOLEAN);
		}
		if (node instanceof Node.NullLiteral) {
			return plain(GateType.NULL);
		}
		if (node instanceof Node.Identifier identifier) {
			return identifier(identifier);
		}
		if (node instanceof Node.Property property) {
			return property(property);
		}
		if (node instanceof Node.Index index) {
			return index(index);
		}
		if (node instanceof Node.MethodCall call) {
			return method(call);
		}
		if (node instanceof Node.FunctionCall call) {
			return function(call);
		}
		if (node instanceof Node.Unary unary) {
			return unary(unary);
		}
		if (node instanceof Node.Binary binary) {
			return binary(binary);
		}
		return conditional((Node.Conditional) node);
	}

	/**
	 * Types a decimal literal, refused with a decimal of its text at the scale it meets (see {@link #decimalText}), or with
	 * no fix when it has an exponent no decimal takes, it has more digits than a decimal takes or more places than a decimal
	 * keeps.
	 *
	 * @param literal the literal
	 * @param scale the scale of the decimal it meets, or 0 when it meets none
	 * @return the type: the constructor's decimal (in the metadata mode, EL's {@code Double})
	 */
	private @Nonnull Typed decimalLiteral(@Nonnull Node.DecimalLiteral literal, int scale) {
		String written = literal.text();
		BigDecimal number = literalNumber(written);
		BigDecimal value = (number == null) ? null : literalValue(number);
		int places = (value == null) ? 0 : Math.max(0, value.scale());
		int literalScale = ((scale > 0) && (places <= scale)) ? scale : scaleHolding(places);
		// a literal beyond the decimal digits has no value, and one with more places than a decimal keeps no decimal: no fix
		String what = "a decimal literal is a binary fraction in EL";
		String fix = null;
		if (number == null) {
			what += ", and this one has an exponent no decimal takes";
		}
		else if (value == null) {
			what += ", and this one has more than " + MAX_DECIMAL_DIGITS + " digits before or after the point, which no decimal takes";
		}
		else if (places > MAX_SCALE) {
			what += ", and this one has " + places + " places, more than any decimal keeps";
		}
		else if (! keptWhole(value, literalScale)) {
			what += ", and this one has more digits than a decimal" + literalScale + " keeps";
		}
		else {
			fix = decimalText(literalScale, value.toPlainString());
		}
		literalProblem(literal, new Pending(literal.start(), literal.end(), literal.offset(), GateRules.DECIMAL_LITERAL,
											"the decimal literal " + written, A_DECIMAL + literalScale, fix, what));
		GateType fixed = new GateType.Value(GateTypes.decimalType(literalScale), null);
		boolean elType = (mode == GateContext.Mode.METADATA) && (! (fixTypes && literalProblems.containsKey(literal)));
		return new Typed(elType ? GateType.of(Double.class) : fixed, fix, false);
	}

	/**
	 * Reports a decimal literal's problem, or replaces the one reported before, when a parent typed it again at the scale
	 * it meets.
	 *
	 * @param literal the literal
	 * @param pending its problem
	 */
	private void literalProblem(@Nonnull Node.DecimalLiteral literal, @Nonnull Pending pending) {
		Integer previous = literalProblems.get(literal);
		if (previous == null) {
			int index = problems.size();
			if (report(pending)) {
				literalProblems.put(literal, Integer.valueOf(index));
			}
		}
		else {
			problems.set(previous.intValue(), pending);
		}
	}

	/**
	 * Types a name: a name of the context, {@code bean}, {@code user}, {@code stash}, a {@code Decimal} class or an
	 * enumeration's simple name.
	 *
	 * @param identifier the name
	 * @return the type
	 */
	private @Nonnull Typed identifier(@Nonnull Node.Identifier identifier) {
		String name = identifier.name();
		Map<String, GateType> names = context.names();
		GateType named = names.get(name);
		if (named != null) {
			return plain(named);
		}
		Document document = context.document();
		Typed special = specialName(identifier, document);
		if (special != null) {
			return special;
		}
		Class<?> decimal = DECIMAL_CLASSES.get(name);
		if (decimal != null) {
			return plain(new GateType.Statics(name, decimal, null));
		}
		Customer c = customer;
		if ((document != null) && (c != null) && (mode != GateContext.Mode.TASK)) {
			Typed enumeration = enumeration(identifier, c, document);
			if (enumeration != null) {
				return enumeration;
			}
		}
		if (mode == GateContext.Mode.METADATA) {
			return plain(GateType.UNKNOWN);
		}
		List<String> candidates = new ArrayList<>(names.keySet());
		if (mode == GateContext.Mode.DATA) {
			if ((document == null) || (c == null)) {
				return plain(GateType.UNKNOWN);
			}
			candidates.addAll(List.of(BEAN, USER, STASH));
			for (Enumeration local : ELExpressionEvaluator.staticEnumerations(c, document)) {
				candidates.add(local.toJavaIdentifier());
			}
		}
		candidates.addAll(DECIMAL_CLASSES.keySet());
		return unknownName(identifier, "`" + name + "` names nothing the expression has (class names are refused)", candidates);
	}

	/**
	 * Types {@code bean}, {@code user} and {@code stash}, which a task does not have.
	 *
	 * @param identifier the name
	 * @param document the document that types {@code bean}, or {@code null}
	 * @return the type, or {@code null} for another name
	 */
	private @Nullable Typed specialName(@Nonnull Node.Identifier identifier, @Nullable Document document) {
		String name = identifier.name();
		boolean bean = BEAN.equals(name);
		if ((! bean) && (! USER.equals(name)) && (! STASH.equals(name))) {
			return null;
		}
		if (mode == GateContext.Mode.TASK) {
			String why = bean ? "no record is open, so a task has no `bean`" : "a task has no `" + name + '`';
			return unknownName(identifier, why, List.of());
		}
		if (bean) {
			return plain(((document == null) || (customer == null)) ? GateType.UNKNOWN : new GateType.Beans(document, false));
		}
		return plain(GateType.of(USER.equals(name) ? User.class : Map.class));
	}

	/**
	 * Types an enumeration's simple name, as {@code ELExpressionEvaluator} binds it: the document's own enumerations,
	 * then the closest related document's.
	 *
	 * @param identifier the name
	 * @param c the customer
	 * @param document the document
	 * @return the type, or {@code null} when no enumeration has the name
	 */
	private @Nullable Typed enumeration(@Nonnull Node.Identifier identifier, @Nonnull Customer c, @Nonnull Document document) {
		String name = identifier.name();
		for (Enumeration local : ELExpressionEvaluator.staticEnumerations(c, document)) {
			if (name.equals(local.toJavaIdentifier())) {
				return plain(new GateType.Statics(name, null, local));
			}
		}
		try {
			Enumeration related = ELExpressionEvaluator.relatedEnumeration(c, document, name);
			return (related == null) ? null : plain(new GateType.Statics(name, null, related));
		}
		catch (MetaDataException e) {
			return refuse(identifier, identifier.offset(), GateRules.STATIC_ACCESS, "an ambiguous enumeration name", "one enumeration",
							String.valueOf(e.getMessage()), null, false, GateType.UNKNOWN, GateType.UNKNOWN, null);
		}
	}

	/**
	 * Refuses a name the context does not have.
	 *
	 * @param identifier the name
	 * @param why why, as the message's middle
	 * @param candidates the names it may have meant
	 * @return the unknown type
	 */
	private @Nonnull Typed unknownName(@Nonnull Node.Identifier identifier, @Nonnull String why, @Nonnull List<String> candidates) {
		String name = identifier.name();
		int offset = identifier.offset();
		List<String> close = Suggestions.closest(name, candidates);
		String fix = close.isEmpty() ? null : close.get(0);
		GateType fixedType = (fix == null) ? GateType.UNKNOWN
								: identifier(new Node.Identifier(identifier.start(), identifier.end(), offset, fix)).type();
		return refuse(identifier, offset, GateRules.UNKNOWN_NAME, "the name " + name, "a name the expression has",
						why + didYouMean(close), fix, false, fixedType, GateType.UNKNOWN, null);
	}

	/**
	 * Types a chain of property reads from its base: the view's fields read the longest binding they have.
	 *
	 * @param top the last property of the chain
	 * @return the type
	 */
	private @Nonnull Typed property(@Nonnull Node.Property top) {
		List<Node.Property> chain = new ArrayList<>();
		Node node = top;
		while (node instanceof Node.Property property) {
			chain.add(0, property);
			node = property.target();
		}
		Typed base = type(node);
		List<Edit> edits = new ArrayList<>();
		addEdit(edits, node, base);
		GateType current = base.type();
		Node previous = node;
		int i = 0;
		int length = chain.size();
		while (i < length) {
			Node.Property step = chain.get(i);
			if ((current instanceof GateType.Fields fields) && (! fields.many())) {
				Read read = fields(fields, chain, i, previous, edits);
				int consumed = read.names();
				current = read.type();
				previous = chain.get(i + consumed - 1);
				i += consumed;
			}
			else {
				current = property(current, step, edits);
				previous = step;
				i++;
			}
		}
		return new Typed(current, splice(top, edits), false);
	}

	/**
	 * What a read of the view's fields read.
	 *
	 * @param names the number of names read
	 * @param type the type read
	 */
	private record Read(int names, @Nonnull GateType type) {
	}

	/**
	 * Reads the longest binding of the view's fields that a chain of names starts with, or walks the document's
	 * references when the fields have none.
	 *
	 * @param fields the view's fields, or a row
	 * @param chain the chain of properties
	 * @param from the index of the first name to read
	 * @param target the node the first property reads from
	 * @param edits the edits of the chain, to add to
	 * @return the number of names read and the type read
	 */
	private @Nonnull Read fields(@Nonnull GateType.Fields fields,
						@Nonnull List<Node.Property> chain,
						int from,
						@Nonnull Node target,
						@Nonnull List<Edit> edits) {
		Map<String, GateType> map = fields.fields();
		int length = groupEnd(chain, from);
		int start = chainStart(target, chain.get(from));
		for (int k = length - from; k > 0; k--) {
			String key = join(chain, from, from + k);
			GateType value = map.get(key);
			if (value != null) {
				binding(start, chain.get(from + k - 1), key, k);
				return new Read(k, value);
			}
		}
		Document document = fields.document();
		Node.Property first = chain.get(from);
		if (document == null) {
			String firstName = first.name();
			List<String> close = Suggestions.closest(firstName, map.keySet());
			return new Read(1, refuseName(first, GateRules.UNKNOWN_ATTRIBUTE, "the field " + firstName, "a field the view shows",
											"the view does not show `" + firstName + '`' + didYouMean(close), new Close(close, map::get), edits).type());
		}
		// walk the document's references, a task reading each value
		Document current = document;
		GateType type = GateType.UNKNOWN;
		int k = 0;
		boolean walking = true;
		while (walking && (from + k < length)) {
			Node.Property step = chain.get(from + k);
			String name = step.name();
			Attribute attribute = (customer == null) ? null : current.getPolymorphicAttribute(customer, name);
			k++;
			if (attribute == null) {
				type = taskImplicit(current, step, edits);
				walking = false;
			}
			else if ((from + k < length) && (attribute instanceof Relation relation) && (! isMany(attribute))) {
				current = target(current, name, relation);
			}
			else {
				type = taskType(current, name, attribute);
				walking = false;
			}
		}
		binding(start, chain.get(from + k - 1), join(chain, from, from + k), k);
		return new Read(k, type);
	}

	/**
	 * Returns the index just after the last name of a chain that the text does not close a parenthesis within, from a
	 * name on: in <code>(bean.contact).name</code> the group is read first, as EL reads it, so no binding crosses the
	 * <code>)</code>.
	 *
	 * @param chain the chain of properties
	 * @param from the index of the first name
	 * @return the index after the group's last name
	 */
	private int groupEnd(@Nonnull List<Node.Property> chain, int from) {
		int length = chain.size();
		for (int i = from + 1; i < length; i++) {
			if (text.substring(chain.get(i - 1).end(), chain.get(i).offset()).indexOf(')') >= 0) {
				return i;
			}
		}
		return length;
	}

	/**
	 * Returns where a binding's text starts: just after its target, or after the last <code>)</code> that closes the
	 * target's parentheses, as in <code>(bean).contact.name</code>, so that the rewrite leaves them whole.
	 *
	 * @param target the node the binding's first property reads from
	 * @param first the binding's first property
	 * @return the offset
	 */
	private int chainStart(@Nonnull Node target, @Nonnull Node.Property first) {
		int end = target.end();
		return Math.max(end, text.lastIndexOf(')', first.offset()) + 1);
	}

	/**
	 * Records a binding of several names, for the rewrite.
	 *
	 * @param start the offset the binding's text starts at
	 * @param last the binding's last property
	 * @param binding the binding
	 * @param names the number of names
	 */
	private void binding(int start, @Nonnull Node.Property last, @Nonnull String binding, int names) {
		if (names > 1) {
			bindings.add(new BeanBinding(start, last.end(), binding));
		}
	}

	/**
	 * Types an implicit attribute or a name the document does not have, in the task reading.
	 *
	 * @param document the document
	 * @param step the property
	 * @param edits the edits of the chain
	 * @return the type
	 */
	private @Nonnull GateType taskImplicit(@Nonnull Document document, @Nonnull Node.Property step, @Nonnull List<Edit> edits) {
		Class<?> implicit = BindUtil.implicitAttributeType(step.name());
		if (implicit != null) {
			return (Bean.class.equals(implicit) || OptimisticLock.class.equals(implicit)) ? GateType.STRING : GateTypes.of(implicit);
		}
		return unknownAttribute(document, step, edits, false);
	}

	/**
	 * Types an attribute as a task reads it: a reference, an enumeration, content or an image as its
	 * text (bizId or code), a collection as rows.
	 *
	 * @param document the document whose attribute it is
	 * @param name its name
	 * @param attribute the attribute
	 * @return the type
	 */
	private @Nonnull GateType taskType(@Nonnull Document document, @Nonnull String name, @Nonnull Attribute attribute) {
		AttributeType type = attribute.getAttributeType();
		return switch (type) {
			case association, inverseOne, enumeration, content, image -> GateType.STRING;
			case collection, inverseMany -> new GateType.Fields(Map.of(), target(document, name, (Relation) attribute), true);
			default -> new GateType.Value(type, null);
		};
	}

	/**
	 * Types one property read.
	 *
	 * @param target the type read from
	 * @param step the property
	 * @param edits the edits of the chain, to add a name's fix to
	 * @return the type
	 */
	private @Nonnull GateType property(@Nonnull GateType target, @Nonnull Node.Property step, @Nonnull List<Edit> edits) {
		String name = step.name();
		Kind kind = GateTypes.kind(target);
		switch (kind) {
			case BEAN:
				return beanProperty(((GateType.Beans) target).document(), step, edits);
			case BEANS, ROWS:
				return refuseName(step, GateRules.COLLECTION_OPERATOR, THE_PROPERTY + name + " of " + GateTypes.describe(target), "an element",
									"a list has no `" + name + "`: read one element, as in `list[0]." + name + "`, or use `sum`, `min`, `max` or `count`",
									Close.NONE, edits).type();
			case STATICS:
				return constant((GateType.Statics) target, step, edits);
			case UNTYPED:
				return GateType.UNTYPED;
			case UNKNOWN:
				return GateType.UNKNOWN;
			case OTHER:
				Class<?> java = ((GateType.Java) target).type();
				if (User.class.equals(java)) {
					if (USER_PROPERTIES.contains(name)) {
						return GateType.STRING;
					}
					if (USER_ATTRIBUTES.equals(name)) {
						return GateType.of(Map.class);
					}
					List<String> candidates = new ArrayList<>(USER_PROPERTIES);
					candidates.add(USER_ATTRIBUTES);
					List<String> close = Suggestions.closest(name, candidates);
					return refuseName(step, GateRules.UNKNOWN_ATTRIBUTE, THE_PROPERTY + name + " of the user", "a property of the user",
										"the user has no `" + name + "` an expression may read" + didYouMean(close), new Close(close,
										suggestion -> USER_ATTRIBUTES.equals(suggestion) ? GateType.of(Map.class) : GateType.STRING), edits).type();
				}
				if (Map.class.equals(java)) {
					return GateType.UNTYPED;
				}
				return valueProperty(target, step, edits);
			default:
				return valueProperty(target, step, edits);
		}
	}

	/**
	 * Refuses a property of a value that has none: a getter call in EL, which the gate writes as a method of its list.
	 *
	 * @param target the value's type
	 * @param step the property
	 * @param edits the edits of the chain
	 * @return the unknown type
	 */
	private @Nonnull GateType valueProperty(@Nonnull GateType target, @Nonnull Node.Property step, @Nonnull List<Edit> edits) {
		String name = step.name();
		Map<String, GateType> results = new LinkedHashMap<>();
		Receiver receiver = MethodAllowList.receiver(target);
		if (receiver != null) {
			String capitalised = Character.toUpperCase(name.charAt(0)) + name.substring(1);
			for (String method : List.of("get" + capitalised, "is" + capitalised, name)) {
				for (Entry entry : MethodAllowList.lookup(receiver, method)) {
					if (entry.parameters().isEmpty()) {
						results.putIfAbsent(method + "()", result(entry, target));
					}
				}
			}
		}
		List<String> close = new ArrayList<>(results.keySet());
		String described = GateTypes.describe(target);
		return refuseName(step, GateRules.VALUE_PROPERTY, THE_PROPERTY + name + " of " + described, "a method of its list",
							described + " has no properties in an expression" + didYouMean(close), new Close(close, results::get), edits).type();
	}

	/**
	 * Types an attribute, an implicit attribute or a condition of a bean.
	 *
	 * @param document the bean's declared document
	 * @param step the property
	 * @param edits the edits of the chain
	 * @return the type
	 */
	private @Nonnull GateType beanProperty(@Nonnull Document document, @Nonnull Node.Property step, @Nonnull List<Edit> edits) {
		String name = step.name();
		Customer c = customer;
		if (c == null) {
			return GateType.UNKNOWN;
		}
		Attribute attribute = document.getPolymorphicAttribute(c, name);
		if (attribute != null) {
			if (attribute instanceof Relation relation) {
				return new GateType.Beans(target(document, name, relation), isMany(attribute));
			}
			AttributeType type = attribute.getAttributeType();
			return new GateType.Value(type, (attribute instanceof Enumeration enumeration) ? enumeration : null);
		}
		Class<?> implicit = BindUtil.implicitAttributeType(name);
		if (implicit != null) {
			if (ChildBean.PARENT_NAME.equals(name)) {
				Document parent = document.getParentDocument(c);
				return (parent == null) ? unknownAttribute(document, step, edits, true) : new GateType.Beans(parent, false);
			}
			return GateTypes.of(implicit);
		}
		if (hasCondition(document, name)) {
			return GateType.BOOLEAN;
		}
		return unknownAttribute(document, step, edits, true);
	}

	/**
	 * Refuses a name a document does not have, naming the subtype that has it, or the names it may have meant.
	 *
	 * @param document the document
	 * @param step the property
	 * @param edits the edits of the chain
	 * @param conditions {@code true} when the document's conditions could be read
	 * @return the unknown type
	 */
	private @Nonnull GateType unknownAttribute(@Nonnull Document document, @Nonnull Node.Property step, @Nonnull List<Edit> edits, boolean conditions) {
		String name = step.name();
		String documentName = document.getOwningModuleName() + '.' + document.getName();
		String subtype = subtypeWith(document, name);
		if (subtype != null) {
			return refuseName(step, GateRules.SUBTYPE_ATTRIBUTE, "the attribute " + name + " of " + subtype,
								"an attribute of " + documentName,
								"`" + name + "` is an attribute of the subtype " + subtype + ", not of " + documentName + ", which types the value",
								Close.NONE, edits).type();
		}
		List<String> close = Suggestions.closest(name, attributeNames(document, conditions));
		// a task reads the suggestion through its fields' walk, which is not repeated here
		Function<String, GateType> typeOf = conditions ? suggestion -> beanProperty(document, renamed(step, suggestion), new ArrayList<>()) : null;
		return refuseName(step, GateRules.UNKNOWN_ATTRIBUTE, "the name " + name, "an attribute of " + documentName,
							documentName + " has no attribute `" + name + '`' + didYouMean(close), new Close(close, typeOf), edits).type();
	}

	/**
	 * Refuses a name of a chain, the name's span replaced by the closest suggestion when there is one. When the fix is
	 * made, typing goes on with the suggestion's type, so that the whole corrected expression is checked too.
	 *
	 * @param step the property
	 * @param rule the rule
	 * @param found what was found
	 * @param expected what was expected
	 * @param what the message's middle
	 * @param candidates the suggestions and how to type them
	 * @param edits the edits of the chain, to add the fix to
	 * @return the suggestion's type when the fix is made and its type is known, else the unknown type
	 */
	private @Nonnull Typed refuseName(@Nonnull Node.Property step,
										@Nonnull String rule,
										@Nonnull String found,
										@Nonnull String expected,
										@Nonnull String what,
										@Nonnull Close candidates,
										@Nonnull List<Edit> edits) {
		int start = step.offset();
		int end = step.end();
		List<String> close = candidates.names();
		Function<String, GateType> typeOf = candidates.typeOf();
		String fix = null;
		String suggestion = null;
		if (! close.isEmpty()) {
			suggestion = close.get(0);
			fix = step.bracketed() ? "['" + suggestion + "']" : suggestion;
		}
		GateType type = GateType.UNKNOWN;
		if (report(new Pending(start, end, start, rule, found, expected, fix, what)) && (fix != null)) {
			edits.add(new Edit(start, end, fix));
			if (typeOf != null) {
				GateType suggested = typeOf.apply(suggestion);
				if (suggested != null) {
					type = suggested;
				}
			}
		}
		return new Typed(type, null, false);
	}

	/**
	 * The names close to a wrong one, and how to type each.
	 *
	 * @param names the names, closest first
	 * @param typeOf types a name, or {@code null} when the names' types are not known here
	 */
	private record Close(@Nonnull List<String> names, @Nullable Function<String, GateType> typeOf) {
		/** No suggestions. */
		static final Close NONE = new Close(List.of(), null);
	}

	/**
	 * Returns a property node with another name, to type a suggestion in its place.
	 *
	 * @param step the property
	 * @param name the other name
	 * @return the property
	 */
	private static @Nonnull Node.Property renamed(@Nonnull Node.Property step, @Nonnull String name) {
		return new Node.Property(step.start(), step.end(), step.offset(), step.target(), name, step.bracketed());
	}

	/**
	 * Types a constant of an enumeration or a {@code Decimal} class.
	 *
	 * @param statics the enumeration or class
	 * @param step the property
	 * @param edits the edits of the chain
	 * @return the type
	 */
	private @Nonnull GateType constant(@Nonnull GateType.Statics statics, @Nonnull Node.Property step, @Nonnull List<Edit> edits) {
		String name = step.name();
		Set<String> constants = constantNames(statics);
		Enumeration enumeration = statics.enumeration();
		if (constants.contains(name)) {
			if (enumeration != null) {
				return new GateType.Value(AttributeType.enumeration, enumeration);
			}
			return GateTypes.of(DECIMAL_CLASSES.get(statics.name()));
		}
		List<String> close = closestConstants(name, enumeration, constants);
		String what = GateTypes.describe(statics) + " has no constant `" + name + '`' + didYouMean(close);
		String rule = (enumeration == null) ? GateRules.STATIC_ACCESS : GateRules.ENUM_CONSTANT;
		return refuseName(step, rule, "the static member " + name, "a constant of " + GateTypes.describe(statics), what,
							new Close(close, suggestion -> constant(statics, renamed(step, suggestion), new ArrayList<>())), edits).type();
	}

	/**
	 * Types an element of a list.
	 *
	 * @param index the element
	 * @return the type
	 */
	private @Nonnull Typed index(@Nonnull Node.Index index) {
		Node target = index.target();
		Node position = index.index();
		Typed list = value(target);
		Typed at = value(position);
		String fix = splice(index, target, list, position, at);
		int offset = index.offset();
		GateType atType = at.type();
		Kind atKind = GateTypes.kind(atType);
		if ((atKind != Kind.WHOLE) && (atKind != Kind.UNKNOWN)) {
			refuse(index, offset, GateRules.INDEX_TYPE, "an index of " + GateTypes.describe(atType), "a whole number",
					"an index must be a whole number", null, false, GateType.UNKNOWN, GateType.UNKNOWN, fix);
		}
		else if ((atKind == Kind.WHOLE) && (! GateTypes.wholeFits(Integer.class, position))) {
			lossy(position, GateTypes.describe(atType), "a whole number within an int",
					"an index is an int, and EL wraps a literal beyond its range silently:" + INT_VALUES);
		}
		else if ((atKind == Kind.WHOLE) && GateTypes.negativeLiteral(position)) {
			refuse(position, position.offset(), GateRules.INDEX_TYPE, "a negative index", "a whole number from 0",
					"an index is never negative, and EL reads nothing at one", null, false, GateType.UNKNOWN, GateType.UNKNOWN, null);
		}
		GateType type = list.type();
		Kind kind = GateTypes.kind(type);
		GateType result;
		if (kind == Kind.BEANS) {
			result = new GateType.Beans(((GateType.Beans) type).document(), false);
		}
		else if (kind == Kind.ROWS) {
			GateType.Fields rows = (GateType.Fields) type;
			result = new GateType.Fields(rows.fields(), rows.document(), false); // a row has the rows' fields
		}
		else if ((kind == Kind.UNKNOWN) || (kind == Kind.UNTYPED)) {
			result = type;
		}
		else {
			return refuse(index, offset, GateRules.INDEX_TYPE, "an index of " + GateTypes.describe(type), "a list",
							"only a list has elements", null, false, GateType.UNKNOWN, GateType.UNKNOWN, fix);
		}
		return new Typed(result, fix, false);
	}

	/**
	 * Types a method call against the receiver type's allow-list, or, in the data and metadata modes, as a method the
	 * application registered with {@code AllowedMethods} when the list has no method of the name.
	 *
	 * @param call the call
	 * @return the type
	 */
	private @Nonnull Typed method(@Nonnull Node.MethodCall call) {
		// a class name is refused as a static method's receiver below, not as a bare name
		Typed target = type(call.target());
		List<Node> arguments = call.arguments();
		List<Typed> typed = new ArrayList<>(arguments.size());
		for (Node argument : arguments) {
			typed.add(value(argument));
		}
		Receiver receiver = MethodAllowList.receiver(target.type());
		Typed registered = registered(call, target, typed, receiver);
		if (registered != null) {
			return registered;
		}
		if (receiver != null) {
			return allowedMethod(call, target, typed, receiver);
		}
		return noMethods(call, target, typed);
	}

	/**
	 * Types a call of a method the application registered, but in the task mode, when the receiver's
	 * list does not name it.
	 *
	 * @param call the call
	 * @param target the receiver
	 * @param typed the arguments
	 * @param receiver the receiver's list, or {@code null} when it has none
	 * @return the type, or {@code null} when no registered method of the name is allowed on the receiver
	 */
	private @Nullable Typed registered(@Nonnull Node.MethodCall call, @Nonnull Typed target, @Nonnull List<Typed> typed, @Nullable Receiver receiver) {
		String name = call.name();
		boolean listed = (receiver != null) && ((! MethodAllowList.lookup(receiver, name).isEmpty()) ||
												(MethodAllowList.refusal(receiver, name) != null) ||
												MethodAllowList.isMutator(receiver, name));
		if ((mode == GateContext.Mode.TASK) || listed || (! AllowedMethods.isNameAllowed(name))) {
			return null;
		}
		Class<?> receiverClass = RegisteredMethods.receiverClass(target.type(), customer);
		List<Method> methods = (receiverClass == null) ? List.of() : RegisteredMethods.allowed(receiverClass, name);
		return methods.isEmpty() ? null : new RegisteredMethods(this).call(call, target, typed, methods);
	}

	/**
	 * Refuses a call on a receiver type that has no methods; on an unknown receiver, a method on some type's list is
	 * let through, and in the metadata mode every method.
	 *
	 * @param call the call
	 * @param target the receiver
	 * @param typed the arguments
	 * @return the unknown type
	 */
	private @Nonnull Typed noMethods(@Nonnull Node.MethodCall call, @Nonnull Typed target, @Nonnull List<Typed> typed) {
		Node targetNode = call.target();
		String name = call.name();
		GateType type = target.type();
		Kind kind = GateTypes.kind(type);
		String rule = null;
		String what = "";
		if (kind == Kind.UNKNOWN) {
			if ((mode != GateContext.Mode.METADATA) && (! MethodAllowList.names().contains(name))) {
				rule = GateRules.UNKNOWN_METHOD;
				what = "`" + name + "` is on no type's list of methods" + didYouMean(Suggestions.closest(name, MethodAllowList.names()));
			}
		}
		else if (kind == Kind.UNTYPED) {
			rule = GateRules.UNTYPED_VALUE;
			what = untyped(targetNode, null);
		}
		else if ((kind == Kind.BEAN) || (kind == Kind.BEANS) || (kind == Kind.ROW) || (kind == Kind.ROWS)) {
			rule = GateRules.BEAN_METHOD;
			what = "an expression calls no method on " + GateTypes.describe(type) + ": read its attributes";
		}
		else if (kind == Kind.ENUM) {
			rule = GateRules.ENUM_METHOD;
			what = "an enumeration has no methods in an expression: compare it with a constant";
		}
		else if (kind == Kind.CONTENT) {
			rule = GateRules.CONTENT_OPERATOR;
			what = "content is an id with no methods: test it with `empty`";
		}
		else if (kind == Kind.STATICS) {
			rule = GateRules.STATIC_ACCESS;
			what = "static methods are refused";
		}
		else {
			rule = GateRules.UNKNOWN_METHOD;
			what = GateTypes.describe(type) + " has no methods in an expression";
		}
		String fix = splice(call, targetNode, target, call.arguments(), typed);
		if (rule == null) {
			return new Typed(GateType.UNKNOWN, fix, false);
		}
		return refuse(call, call.offset(), rule, "the method " + name + " on " + GateTypes.describe(type), "a method of the type's list", what,
						null, false, GateType.UNKNOWN, GateType.UNKNOWN, fix);
	}

	/**
	 * Types a call on a receiver type that has methods.
	 *
	 * @param call the call
	 * @param target the receiver
	 * @param typed the arguments
	 * @param receiver the receiver type
	 * @return the type
	 */
	private @Nonnull Typed allowedMethod(@Nonnull Node.MethodCall call, @Nonnull Typed target, @Nonnull List<Typed> typed, @Nonnull Receiver receiver) {
		String name = call.name();
		GateType type = target.type();
		String described = GateTypes.describe(type);
		Node targetNode = call.target();
		List<Node> arguments = call.arguments();
		int count = arguments.size();
		String rule = GateRules.ARGUMENT_TYPE;
		String what = "";
		String refusal = MethodAllowList.refusal(receiver, name);
		List<Entry> entries = MethodAllowList.lookup(receiver, name);
		Entry entry = null;
		if (refusal != null) {
			rule = GateRules.REFUSED_METHOD;
			what = "`" + name + "` is refused: " + refusal;
		}
		else if (MethodAllowList.isMutator(receiver, name)) {
			rule = GateRules.MUTATOR;
			what = "`" + name + "` changes the value, and an expression changes nothing";
		}
		else if (entries.isEmpty()) {
			rule = GateRules.UNKNOWN_METHOD;
			what = "`" + name + "` is not on the list of methods of " + described + didYouMean(Suggestions.closest(name, MethodAllowList.names(receiver)));
		}
		else {
			for (Entry candidate : entries) {
				if (candidate.parameters().size() == count) {
					entry = candidate;
				}
			}
			if (entry == null) {
				what = "`" + name + TAKES + arities(entries) + " arguments, not " + count;
			}
		}
		if (entry == null) {
			return refuse(call, call.offset(), rule, "the method " + name + " on " + described, "a method of its list",
							what, null, false, GateType.UNKNOWN, GateType.UNKNOWN, splice(call, targetNode, target, arguments, typed));
		}
		List<Typed> checked = new ArrayList<>(count);
		List<Parameter> parameters = entry.parameters();
		int scale = GateTypes.decimalScale(type);
		for (int i = 0; i < count; i++) {
			checked.add(argument(call, arguments.get(i), typed.get(i), parameters.get(i), type, scale));
		}
		GateType result = result(entry, type);
		return new Typed(result, splice(call, targetNode, target, arguments, checked), false);
	}

	/**
	 * Checks one argument of an allowed method.
	 *
	 * @param call the call
	 * @param node the argument
	 * @param typed its type
	 * @param parameter what it must be
	 * @param receiverType the receiver's type
	 * @param scale the receiver's scale when it is a Skyve decimal, otherwise 0
	 * @return the argument's type, with its fix
	 */
	private @Nonnull Typed argument(@Nonnull Node.MethodCall call,
									@Nonnull Node node,
									@Nonnull Typed typed,
									@Nonnull Parameter parameter,
									@Nonnull GateType receiverType,
									int scale) {
		Typed argument = typed;
		if ((node instanceof Node.DecimalLiteral literal) && (scale > 0)) {
			argument = decimalLiteral(literal, scale);
		}
		GateType type = argument.type();
		Kind kind = GateTypes.kind(type);
		String name = call.name();
		String expected = expected(parameter, receiverType);
		Typed whole = wholeArgument(node, parameter, type, name, expected);
		if (whole != null) {
			return whole;
		}
		if ((kind == Kind.UNKNOWN) || ((mode == GateContext.Mode.METADATA) && (parameter != Parameter.DECIMAL))) {
			return argument;
		}
		return checkedArgument(node, argument, parameter, receiverType, scale, name, expected);
	}

	/**
	 * Refuses an argument a whole parameter cannot take as it is: a decimal, whose places EL drops, a literal beyond an
	 * {@code int}, which EL wraps, and a negative literal for a position in text, which throws.
	 *
	 * @param node the argument
	 * @param parameter what it must be
	 * @param type its type
	 * @param name the method's name
	 * @param expected what the parameter takes, as the message says it
	 * @return the refusal, or {@code null} when the argument is none of these
	 */
	private @Nullable Typed wholeArgument(@Nonnull Node node, @Nonnull Parameter parameter, @Nonnull GateType type, @Nonnull String name,
											@Nonnull String expected) {
		Kind kind = GateTypes.kind(type);
		boolean intParameter = (parameter == Parameter.INT) || (parameter == Parameter.POSITION);
		if ((intParameter || (parameter == Parameter.WHOLE)) && (kind == Kind.DECIMAL)) {
			return lossy(node, A_DECIMAL + GateTypes.decimalScale(type), expected,
							"`" + name + TAKES + "a whole number, and EL drops a decimal's places silently");
		}
		if ((! intParameter) || (kind != Kind.WHOLE)) {
			return null;
		}
		if (! GateTypes.wholeFits(Integer.class, node)) {
			return lossy(node, GateTypes.describe(type), expected, "`" + name + TAKES + "an int, and EL wraps a literal beyond its range silently:" + INT_VALUES);
		}
		if ((parameter == Parameter.POSITION) && GateTypes.negativeLiteral(node)) {
			return refuse(node, node.offset(), GateRules.ARGUMENT_TYPE, "a negative number", expected,
							"`" + name + TAKES + "a position in the text, and throws for a negative one", null, false,
							GateType.UNKNOWN, GateType.UNKNOWN, null);
		}
		return null;
	}

	/**
	 * Checks an argument of a known type against its parameter, once the whole-number checks pass.
	 *
	 * @param node the argument
	 * @param argument its type
	 * @param parameter what it must be
	 * @param receiverType the receiver's type
	 * @param scale the receiver's scale when it is a Skyve decimal, otherwise 0
	 * @param name the method's name
	 * @param expected what the parameter takes, as the message says it
	 * @return the argument's type, with its fix
	 */
	private @Nonnull Typed checkedArgument(@Nonnull Node node,
											@Nonnull Typed argument,
											@Nonnull Parameter parameter,
											@Nonnull GateType receiverType,
											int scale,
											@Nonnull String name,
											@Nonnull String expected) {
		GateType type = argument.type();
		Kind kind = GateTypes.kind(type);
		String written = text(node, argument);
		int offset = node.offset();
		if (kind == Kind.UNTYPED) {
			String fix = (scale > 0) ? toDecimal(scale, Kind.UNTYPED, written) : null;
			return refuse(node, offset, GateRules.UNTYPED_VALUE, GateTypes.describe(type), expected, untyped(node, fix),
							fix, false, decimalOrUnknown(fix, scale), GateType.UNKNOWN, null);
		}
		if (kind == Kind.NULL) {
			return refuse(node, offset, GateRules.ARGUMENT_TYPE, "null", expected,
							"`" + name + "` throws for a null argument:" + GUARD, null, false, GateType.UNKNOWN, GateType.UNKNOWN, null);
		}
		boolean fits = fits(parameter, kind, type, receiverType);
		int argumentScale = GateTypes.decimalScale(type);
		if (fits && (parameter == Parameter.DECIMAL) && (argumentScale > scale)) {
			String fix = toDecimal(scale, Kind.DECIMAL, written);
			return refuse(node, offset, GateRules.NARROWING_SCALE, A_DECIMAL + argumentScale + " argument",
							"a decimal of at most " + scale + PLACES,
							"`" + name + "` on a decimal" + scale + " rounds its decimal" + argumentScale +
								" argument to " + scale + " places silently: narrow it explicitly",
							fix, false, decimalType(scale), receiverType, null);
		}
		if (fits || (mode == GateContext.Mode.METADATA)) {
			return argument;
		}
		String fix = (parameter == Parameter.DECIMAL) ? decimalArgument(kind, scale, written) : null;
		String found = GateTypes.describe(type);
		return refuse(node, offset, GateRules.ARGUMENT_TYPE, found, expected, "`" + name + TAKES + expected + ", not " + found,
						fix, false, decimalOrUnknown(fix, scale), GateType.UNKNOWN, null);
	}

	/**
	 * Refuses an argument EL converts with a loss to its parameter's type, with no fix: only the writer knows the
	 * conversion meant.
	 *
	 * @param node the argument
	 * @param found what it is
	 * @param expected what the parameter takes
	 * @param what the message
	 * @return the unknown type
	 */
	@Nonnull Typed lossy(@Nonnull Node node, @Nonnull String found, @Nonnull String expected, @Nonnull String what) {
		return refuse(node, node.offset(), GateRules.LOSSY_ARGUMENT, found, expected, what, null, false, GateType.UNKNOWN, GateType.UNKNOWN, null);
	}

	/**
	 * Returns the type a fix to a decimal of a scale gives.
	 *
	 * @param fix the fix, or {@code null}
	 * @param scale the scale
	 * @return the decimal type, or unknown with no fix
	 */
	private static @Nonnull GateType decimalOrUnknown(@Nullable String fix, int scale) {
		return (fix == null) ? GateType.UNKNOWN : decimalType(scale);
	}

	/**
	 * Tells whether an argument fits a parameter of an allowed method.
	 *
	 * @param parameter the parameter
	 * @param kind the argument's kind
	 * @param type the argument's type
	 * @param receiverType the receiver's type
	 * @return {@code true} when it fits
	 */
	private static boolean fits(@Nonnull Parameter parameter, @Nonnull Kind kind, @Nonnull GateType type, @Nonnull GateType receiverType) {
		return switch (parameter) {
			case TEXT -> kind == Kind.TEXT;
			case WHOLE, INT, POSITION -> kind == Kind.WHOLE;
			case DECIMAL -> kind == Kind.DECIMAL;
			case NUMBER, DISTANCE -> (kind == Kind.WHOLE) || (kind == Kind.DECIMAL) || (kind == Kind.MEASURE);
			case SAME -> (kind == GateTypes.kind(receiverType)) && GateTypes.same(type, receiverType);
			case GEOMETRY -> kind == Kind.GEOMETRY;
		};
	}

	/**
	 * Writes a whole number, measure or text argument as a decimal of a scale.
	 *
	 * @param kind the argument's kind
	 * @param scale the scale (only a Skyve decimal's methods take a decimal parameter, so it is never 0)
	 * @param written the argument's text
	 * @return the conversion, or {@code null} for another kind
	 */
	private static @Nullable String decimalArgument(@Nonnull Kind kind, int scale, @Nonnull String written) {
		return ((kind == Kind.WHOLE) || (kind == Kind.MEASURE) || (kind == Kind.TEXT)) ? toDecimal(scale, kind, written) : null;
	}

	/**
	 * Describes what a parameter takes.
	 *
	 * @param parameter the parameter
	 * @param receiver the receiver's type
	 * @return the description
	 */
	private static @Nonnull String expected(@Nonnull Parameter parameter, @Nonnull GateType receiver) {
		return switch (parameter) {
			case TEXT -> "text";
			case WHOLE -> "a whole number";
			case INT -> "a whole number within an int";
			case POSITION -> "a whole number from 0 within an int";
			case DECIMAL -> A_DECIMAL;
			case NUMBER -> "a whole number, a decimal or a measure";
			case DISTANCE -> "a distance";
			case SAME -> GateTypes.describe(receiver);
			case GEOMETRY -> "a geometry";
		};
	}

	/**
	 * Returns a method's result type.
	 *
	 * @param entry the method
	 * @param receiver the receiver's type
	 * @return the type
	 */
	private static @Nonnull GateType result(@Nonnull Entry entry, @Nonnull GateType receiver) {
		return switch (entry.result()) {
			case TEXT -> GateType.STRING;
			case INTEGER -> GateType.of(Integer.class);
			case LONG -> GateType.LONG;
			case BOOLEAN -> GateType.BOOLEAN;
			case SAME -> receiver;
			case MEASURE -> GateType.of(Double.class);
			case GEOMETRY -> new GateType.Value(AttributeType.geometry, null);
			case LOCAL_DATE -> GateType.of(LocalDate.class);
			case LOCAL_DATE_TIME -> GateType.of(LocalDateTime.class);
			case LOCAL_TIME -> GateType.of(LocalTime.class);
			case DAY_OF_WEEK -> GateType.of(DayOfWeek.class);
		};
	}

	/**
	 * Types a function call: a {@code Decimal} constructor, a function of the gate's list, or (in the metadata mode)
	 * another fixed function by its return type.
	 *
	 * @param call the call
	 * @return the type
	 */
	private @Nonnull Typed function(@Nonnull Node.FunctionCall call) {
		String name = call.name();
		int offset = call.offset();
		List<Node> arguments = call.arguments();
		List<Typed> typed = new ArrayList<>(arguments.size());
		for (Node argument : arguments) {
			typed.add(value(argument));
		}
		if (GateFunctions.DECIMAL_CONSTRUCTORS.contains(name)) {
			return constructor(call, typed);
		}
		functionCalled = true;
		if (nested && GateFunctions.AGGREGATES.contains(name)) {
			return refuse(call, offset, GateRules.NESTED_AGGREGATE, "the function " + name + " in a condition or attribute of a list function",
							"no list function", "a list function's condition or attribute may not call `" + name + '`', null, false,
							GateType.UNKNOWN, GateType.UNKNOWN, splice(call, arguments, typed));
		}
		if (GateFunctions.names().contains(name)) {
			return new GateCalls(this).call(call, typed);
		}
		String fix = splice(call, arguments, typed);
		if (mode == GateContext.Mode.METADATA) {
			Class<?> returned = fixedFunction(name);
			return new Typed((returned == null) ? GateType.UNKNOWN : GateTypes.of(returned), fix, false);
		}
		List<String> candidates = new ArrayList<>(GateFunctions.names());
		candidates.addAll(GateFunctions.DECIMAL_CONSTRUCTORS);
		List<String> close = Suggestions.closest(name, candidates);
		return refuse(call, offset, GateRules.UNKNOWN_FUNCTION, "the function " + name, "a function of the gate's list",
						"`" + name + "` is not one of the functions an expression may call" + didYouMean(close),
						null, false, GateType.UNKNOWN, GateType.UNKNOWN, fix);
	}

	/**
	 * Types a {@code Decimal} constructor of a plain literal, which throws when it runs beside a function call (Expressly
	 * looks it up among the functions it captured when it parsed the expression). Its refusal is kept until the whole
	 * expression is typed, and reported when a function is called. It is written as the {@code newDecimalFromString}
	 * function, which takes the same text, in every fix, so that no fix mixes the two.
	 *
	 * @param call the constructor
	 * @param scale its scale
	 * @param value its literal's value, plain
	 * @param type its type
	 * @return the type, with the function's text
	 */
	private @Nonnull Typed constructed(@Nonnull Node.FunctionCall call, int scale, @Nonnull String value, @Nonnull GateType type) {
		String fix = decimalText(scale, value);
		besideFunction(call, fix, "");
		return new Typed(type, fix, false);
	}

	/**
	 * Keeps a {@code Decimal} constructor's refusal for when the expression also calls a function, as it then throws
	 * every time it runs, whatever its argument.
	 *
	 * @param call the constructor
	 * @param fix its replacement, a {@code newDecimal} function, or {@code null} when there is none
	 * @param why what the message adds about the replacement, or an empty string
	 */
	private void besideFunction(@Nonnull Node.FunctionCall call, @Nullable String fix, @Nonnull String why) {
		String name = call.name();
		String what = "`" + name + "(...)` throws when it runs in an expression that also calls a function, as EL looks it up " +
						"among the functions" + why;
		int start = call.start();
		constructors.add(new Pending(start, call.end(), call.offset(), GateRules.CONSTRUCTOR_WITH_FUNCTION, "the constructor " + name,
										"a " + NEW_DECIMAL + " function", fix, what));
	}

	/**
	 * Keeps a {@code Decimal} constructor's refusal for when the expression also calls a function, in
	 * {@link GateContext.Mode#METADATA} only, where the constructor's other refusals are not reported: in the other modes
	 * that refusal's fix, or its having none, already takes the constructor out. In the metadata mode's second pass,
	 * when there is a function call, the constructor is written as its fix.
	 *
	 * @param call the constructor
	 * @param fix its replacement, or {@code null} when there is none
	 * @param why what the message adds about the replacement, such as why it widens the decimal, or an empty string
	 * @param fixedType the replacement's type
	 * @param refused the constructor's other refusal
	 * @return the type, with the text the whole corrected expression takes
	 */
	private @Nonnull Typed metadataBesideFunction(@Nonnull Node.FunctionCall call, @Nullable String fix, @Nonnull String why,
													@Nonnull GateType fixedType, @Nonnull Typed refused) {
		if (mode == GateContext.Mode.METADATA) {
			besideFunction(call, fix, why);
			if (fixConstructors && (fix != null)) {
				return new Typed(fixedType, fix, false);
			}
		}
		return refused;
	}

	/**
	 * Writes a decimal of a scale from plain text, as a fix: the {@code newDecimalFromString} function, as a
	 * {@code Decimal} constructor beside a function throws when it runs.
	 *
	 * @param scale the scale
	 * @param plain the decimal in plain notation
	 * @return the text
	 */
	private static @Nonnull String decimalText(int scale, @Nonnull String plain) {
		return NEW_DECIMAL + scale + FROM_STRING + "'" + plain + "')";
	}

	/**
	 * Writes a value's conversion to a decimal of a scale, as a fix: the {@code newDecimal} function of the value's kind.
	 *
	 * @param scale the scale
	 * @param kind the value's kind
	 * @param written the value's text
	 * @return the conversion, or {@code null} when the kind has none
	 */
	static @Nullable String toDecimal(int scale, @Nonnull Kind kind, @Nonnull String written) {
		switch (kind) {
			case WHOLE, MEASURE:
				return NEW_DECIMAL + scale + '(' + written + ')';
			case DECIMAL:
				return NEW_DECIMAL + scale + FROM_DECIMAL + written + ')';
			case TEXT, UNTYPED:
				return NEW_DECIMAL + scale + FROM_STRING + written + ')';
			default:
				return null;
		}
	}

	/**
	 * Types a {@code Decimal2('...')}, {@code Decimal5('...')} or {@code Decimal10('...')} constructor, which takes a
	 * string literal in plain decimal notation, no wider than the type keeps.
	 *
	 * @param call the call
	 * @param typed the arguments
	 * @return the type
	 */
	private @Nonnull Typed constructor(@Nonnull Node.FunctionCall call, @Nonnull List<Typed> typed) {
		String name = call.name();
		int scale = Integer.parseInt(name.substring(DECIMAL.length()));
		GateType type = decimalType(scale);
		List<Node> arguments = call.arguments();
		String spliced = splice(call, arguments, typed);
		int count = arguments.size();
		int offset = call.offset();
		if (count != 1) {
			return metadataBesideFunction(call, null, "", type,
											refuse(call, offset, GateRules.ARGUMENT_TYPE, count + " arguments", "one string literal",
													"`" + name + TAKES + "one string literal, such as " + name + "('1.50')", null, false, type, type, spliced));
		}
		Node argument = arguments.get(0);
		Typed argumentType = typed.get(0);
		if (argument instanceof Node.StringLiteral literal) {
			return constructorLiteral(call, literal, scale, spliced);
		}
		GateType given = argumentType.type();
		Kind kind = GateTypes.kind(given);
		String written = text(argument, argumentType);
		String fix = (argument instanceof Node.WholeLiteral whole) ? decimalText(scale, whole.text()) : toDecimal(scale, kind, written);
		return metadataBesideFunction(call, fix, "", type,
										refuse(call, argument.offset(), GateRules.FUNCTION_LITERAL, GateTypes.describe(given), "a string literal",
												"`" + name + TAKES + "a string literal, such as " + name + "('1.50')", fix, false, type, type, spliced));
	}

	/**
	 * Types a {@code Decimal} constructor of a string literal: plain notation, not trimmed, as the constructors'
	 * {@code BigDecimal} refuses a space; at most {@value #MAX_DECIMAL_DIGITS} digits before and after the point; no
	 * more places than the type keeps, or the narrowest decimal that keeps them is offered; and no more digits than the
	 * type keeps, which it would round.
	 *
	 * @param call the constructor
	 * @param literal its argument
	 * @param scale its scale
	 * @param spliced the call's text with its arguments' fixes
	 * @return the type
	 */
	private @Nonnull Typed constructorLiteral(@Nonnull Node.FunctionCall call, @Nonnull Node.StringLiteral literal, int scale, @Nullable String spliced) {
		String name = call.name();
		GateType type = decimalType(scale);
		String value = literal.value();
		int literalOffset = literal.offset();
		if (! PLAIN_DECIMAL.matcher(value).matches()) {
			return metadataBesideFunction(call, null, "", type,
											refuse(call, literalOffset, GateRules.FUNCTION_LITERAL, "'" + value + '\'', "a decimal in plain notation",
													"`" + name + "` needs a decimal in plain notation, such as '1.50'", null, false, type, type, spliced));
		}
		BigDecimal decimal = new BigDecimal(value);
		int places = decimal.scale();
		if ((decimal.precision() - places > MAX_DECIMAL_DIGITS) || (places > MAX_DECIMAL_DIGITS)) {
			return metadataBesideFunction(call, null, "", type,
											refuse(call, literalOffset, GateRules.FUNCTION_LITERAL, "'" + value + '\'', AT_MOST + MAX_DECIMAL_DIGITS + " digits before and after the point",
													"`" + name + TAKES + AT_MOST + MAX_DECIMAL_DIGITS + " digits before and after the point", null, false, type, type, spliced));
		}
		if (places > scale) {
			return widerLiteral(call, decimal, value, scale, spliced);
		}
		if (! keptWhole(decimal, scale)) {
			return metadataBesideFunction(call, null, "", type,
											refuse(call, literalOffset, GateRules.FUNCTION_LITERAL, "'" + value + '\'', digitsKept(scale),
													tooManyDigits(name, scale, value), null, false, type, type, spliced));
		}
		return constructed(call, scale, value, type);
	}

	/**
	 * Refuses a {@code Decimal} constructor of a literal with more places than its type keeps, which it would round,
	 * with the narrowest decimal that keeps the literal whole, when there is one.
	 *
	 * @param call the constructor
	 * @param decimal the literal's value
	 * @param value the literal's text
	 * @param scale the constructor's scale
	 * @param spliced the call's text with its arguments' fixes
	 * @return the type
	 */
	private @Nonnull Typed widerLiteral(@Nonnull Node.FunctionCall call, @Nonnull BigDecimal decimal, @Nonnull String value, int scale,
											@Nullable String spliced) {
		String name = call.name();
		int places = decimal.scale();
		int wider = scaleHolding(places);
		String fix = ((places > MAX_SCALE) || (! keptWhole(decimal, wider))) ? null : decimalText(wider, value);
		String what = "`" + name + "` keeps " + scale + " places, so '" + value + "' would be rounded";
		if (places > MAX_SCALE) {
			what += ", and no decimal keeps " + places;
		}
		else if (fix == null) {
			what += ", and a decimal" + wider + " keeps too few digits for it";
		}
		GateType widerType = decimalType(wider);
		String why = (fix == null) ? "" : ", and '" + value + "' has " + places + " places, more than `" + name +
											"` keeps, so it is written as a decimal" + wider + ", which keeps them";
		return metadataBesideFunction(call, fix, why, widerType,
										refuse(call, call.offset(), GateRules.LITERAL_SCALE, "'" + value + "' with " + places + PLACES, AT_MOST + scale + PLACES,
												what, fix, false, widerType, decimalType(scale), spliced));
	}

	/**
	 * Types a unary operation.
	 *
	 * @param unary the operation
	 * @return the type
	 */
	private @Nonnull Typed unary(@Nonnull Node.Unary unary) {
		String operator = unary.operator();
		Node operandNode = unary.operand();
		if ("-".equals(operator) && (operandNode instanceof Node.DecimalLiteral literal)) {
			Typed typed = decimalLiteral(literal, 0);
			String fix = typed.fix();
			String negated = (fix == null) ? null : fix.replace("('", "('-");
			Integer index = literalProblems.get(literal);
			if ((index != null) && (negated != null)) {
				int at = index.intValue();
				Pending pending = problems.get(at);
				problems.set(at, new Pending(unary.start(), unary.end(), literal.offset(), pending.rule(), pending.found(),
															pending.expected(), negated, pending.what()));
			}
			return new Typed(typed.type(), negated, false);
		}
		Typed operand = value(operandNode);
		String spliced = splice(unary, operandNode, operand);
		GateType type = operand.type();
		operandTypes.put(operandNode, type);
		Kind kind = GateTypes.kind(type);
		if ("empty".equals(operator)) {
			return new Typed(GateType.BOOLEAN, spliced, true);
		}
		if ("!".equals(operator) || "not".equals(operator)) {
			condition(operandNode, operand, operator);
			return new Typed(GateType.BOOLEAN, spliced, true);
		}
		// unary minus
		if ((kind == Kind.WHOLE) || (kind == Kind.UNKNOWN)) {
			return new Typed((kind == Kind.WHOLE) ? GateType.LONG : GateType.UNKNOWN, spliced, true);
		}
		if (kind == Kind.DECIMAL) {
			String fix = receiver(operandNode, operand) + ".negate()";
			return refuse(unary, unary.offset(), GateRules.DECIMAL_OPERATOR, "- with a " + GateTypes.describe(type) + " side",
							"the negate method", "`-` with a `" + GateTypes.describe(type) + "` side gives a wrong answer in EL" + NEGATE_NULL_GUARD,
							fix, false, type, GateType.LONG, spliced);
		}
		return operandRefusal(unary, operator, kind, type, null, spliced, GateType.UNKNOWN);
	}

	/**
	 * Checks an operand that must be a boolean.
	 *
	 * @param node the operand
	 * @param typed its type
	 * @param operator the operator or construct that needs it
	 */
	private void condition(@Nonnull Node node, @Nonnull Typed typed, @Nonnull String operator) {
		GateType type = typed.type();
		Kind kind = GateTypes.kind(type);
		if ((kind == Kind.BOOL) || (kind == Kind.UNKNOWN)) {
			return;
		}
		int offset = node.offset();
		if (kind == Kind.UNTYPED) {
			refuse(node, offset, GateRules.UNTYPED_VALUE, GateTypes.describe(type), A_BOOLEAN, untyped(node, null), null, false,
					GateType.UNKNOWN, GateType.UNKNOWN, null);
		}
		else {
			refuse(node, offset, GateRules.CONDITION_TYPE, GateTypes.describe(type), A_BOOLEAN,
					"`" + operator + "` needs a boolean, not " + GateTypes.describe(type), null, false, GateType.UNKNOWN, GateType.UNKNOWN, null);
		}
	}

	/**
	 * Types a binary operation. EL's binary operators are left-associative, so a chain such as {@code 1 + 1 + 1} nests
	 * to the left as deeply as it is long (about 2,048 levels within the parser's 4,096 characters, which bounds every
	 * other nesting at 64): the chain's left operands are walked in a loop, never recursively.
	 *
	 * @param binary the operation
	 * @return the type
	 */
	private @Nonnull Typed binary(@Nonnull Node.Binary binary) {
		Deque<Node.Binary> chain = new ArrayDeque<>();
		Node node = binary;
		while (node instanceof Node.Binary operation) {
			chain.push(operation);
			node = operation.left();
		}
		Typed result = value(node);
		while (! chain.isEmpty()) {
			result = operation(chain.pop(), result);
		}
		return result;
	}

	/**
	 * Types a binary operation whose left operand is typed.
	 *
	 * @param binary the operation
	 * @param typedLeft its left operand's type
	 * @return the type
	 */
	private @Nonnull Typed operation(@Nonnull Node.Binary binary, @Nonnull Typed typedLeft) {
		String operator = binary.operator();
		Node leftNode = binary.left();
		Node rightNode = binary.right();
		Typed left = typedLeft;
		Typed right = value(rightNode);
		GateType leftType = left.type();
		GateType rightType = right.type();
		operandTypes.put(leftNode, leftType);
		operandTypes.put(rightNode, rightType);
		// a decimal literal meets the scale of a decimal on the other side
		int leftScale = GateTypes.decimalScale(leftType);
		int rightScale = GateTypes.decimalScale(rightType);
		if ((leftNode instanceof Node.DecimalLiteral literal) && (rightScale > 0)) {
			left = decimalLiteral(literal, rightScale);
		}
		if ((rightNode instanceof Node.DecimalLiteral literal) && (leftScale > 0)) {
			right = decimalLiteral(literal, leftScale);
		}
		String spliced = splice(binary, leftNode, left, rightNode, right);
		if (LOGIC.contains(operator)) {
			condition(leftNode, left, operator);
			condition(rightNode, right, operator);
			return new Typed(GateType.BOOLEAN, spliced, true);
		}
		if (CONCAT.equals(operator)) {
			return concatenation(binary, left, right, spliced);
		}
		return new GateOperators(this).operate(binary, left, right, spliced);
	}

	/**
	 * Types {@code +=}, which joins text: a null literal throws, and content joins an id no person can read.
	 *
	 * @param binary the operation
	 * @param left its left operand's type
	 * @param right its right operand's type
	 * @param spliced the operation's text with its operands' fixes
	 * @return the text type
	 */
	private @Nonnull Typed concatenation(@Nonnull Node.Binary binary, @Nonnull Typed left, @Nonnull Typed right, @Nullable String spliced) {
		for (Node sideNode : List.of(binary.left(), binary.right())) {
			if (sideNode instanceof Node.NullLiteral) {
				return refuse(sideNode, sideNode.offset(), GateRules.OPERAND_TYPE, "+= with null", "text",
								"`+=` throws for a null operand in EL: leave the null out", null, false, GateType.STRING, GateType.STRING, spliced);
			}
		}
		for (Typed side : List.of(left, right)) {
			if (GateTypes.kind(side.type()) == Kind.CONTENT) {
				return refuse(binary, binary.offset(), GateRules.CONTENT_OPERATOR, "+= with content", "text",
								"content is an id: joining it gives no text a person can read", null, false,
								GateType.STRING, GateType.STRING, spliced);
			}
		}
		return new Typed(GateType.STRING, spliced, true);
	}

	/**
	 * Types a conditional, whose branches must be of one type unless its value is only displayed.
	 *
	 * @param conditional the conditional
	 * @return the type
	 */
	private @Nonnull Typed conditional(@Nonnull Node.Conditional conditional) {
		Node conditionNode = conditional.condition();
		Node whenTrue = conditional.whenTrue();
		Node whenFalse = conditional.whenFalse();
		boolean display = displayed.contains(conditional);
		if (display) {
			displayed.add(whenTrue);
			displayed.add(whenFalse);
		}
		Typed condition = value(conditionNode);
		condition(conditionNode, condition, "?");
		Typed givenA = value(whenTrue);
		Typed givenB = value(whenFalse);
		GateType givenAType = givenA.type();
		GateType givenBType = givenB.type();
		operandTypes.put(whenTrue, givenAType);
		operandTypes.put(whenFalse, givenBType);
		int aScale = GateTypes.decimalScale(givenAType);
		int bScale = GateTypes.decimalScale(givenBType);
		// a decimal literal meets the scale of a decimal in the other branch
		Typed a = ((whenTrue instanceof Node.DecimalLiteral literal) && (bScale > 0)) ? decimalLiteral(literal, bScale) : givenA;
		Typed b = ((whenFalse instanceof Node.DecimalLiteral literal) && (aScale > 0)) ? decimalLiteral(literal, aScale) : givenB;
		GateType aType = a.type();
		GateType bType = b.type();
		Kind aKind = GateTypes.kind(aType);
		Kind bKind = GateTypes.kind(bType);
		String spliced = splice(conditional, conditionNode, condition, whenTrue, a, whenFalse, b);
		if (aKind == Kind.NULL) {
			return new Typed(bType, spliced, true);
		}
		if (bKind == Kind.NULL) {
			return new Typed(aType, spliced, true);
		}
		if ((aKind == Kind.UNKNOWN) || (bKind == Kind.UNKNOWN)) {
			return new Typed(GateType.UNKNOWN, spliced, true);
		}
		if ((aKind == bKind) && GateTypes.same(aType, bType)) {
			return new Typed(((aKind == Kind.WHOLE) && (! aType.equals(bType))) ? GateType.LONG : aType, spliced, true);
		}
		if (display) {
			return new Typed(GateType.UNKNOWN, spliced, true);
		}
		return branchRefusal(conditional, condition, a, b, spliced);
	}

	/**
	 * Refuses branches of two types, widening a decimal or whole-number branch to the other's decimal.
	 *
	 * @param conditional the conditional
	 * @param condition the condition's type
	 * @param a the first branch's type
	 * @param b the second branch's type
	 * @param spliced the conditional's text with its operands' fixes
	 * @return the type
	 */
	private @Nonnull Typed branchRefusal(@Nonnull Node.Conditional conditional, @Nonnull Typed condition, @Nonnull Typed a, @Nonnull Typed b,
											@Nullable String spliced) {
		GateType aType = a.type();
		GateType bType = b.type();
		Kind aKind = GateTypes.kind(aType);
		Kind bKind = GateTypes.kind(bType);
		// a decimal and a whole number, or two decimals: widen one branch
		String fix = null;
		GateType fixed = GateType.UNKNOWN;
		if (((aKind == Kind.DECIMAL) || (aKind == Kind.WHOLE)) && ((bKind == Kind.DECIMAL) || (bKind == Kind.WHOLE))) {
			int scale = Math.max(GateTypes.decimalScale(aType), GateTypes.decimalScale(bType));
			fixed = decimalType(scale);
			String aText = widen(conditional.whenTrue(), a, scale);
			String bText = widen(conditional.whenFalse(), b, scale);
			fix = text(conditional.condition(), condition) + " ? " + aText + " : " + bText;
		}
		String types = GateTypes.describe(aType) + " and " + GateTypes.describe(bType);
		return refuse(conditional, conditional.offset(), GateRules.BRANCH_TYPES, types, "one type",
						"the branches of `?` give " + types + ": make them one type", fix, true, fixed, GateType.UNKNOWN, spliced);
	}

	/**
	 * Returns a branch's text as a decimal of a scale: a whole number through {@code newDecimal}, a narrower decimal
	 * through {@code newDecimalFromDecimal}.
	 *
	 * @param node the branch
	 * @param typed its type
	 * @param scale the scale
	 * @return the text
	 */
	private @Nonnull String widen(@Nonnull Node node, @Nonnull Typed typed, int scale) {
		String branch = text(node, typed);
		int own = GateTypes.decimalScale(typed.type());
		if (own == scale) {
			return branch;
		}
		return (own == 0) ? NEW_DECIMAL + scale + '(' + branch + ')' : NEW_DECIMAL + scale + FROM_DECIMAL + branch + ')';
	}

	/**
	 * Checks the result against the target: a measure must go through {@code newDecimal}, and the type must be one the
	 * target takes.
	 *
	 * @param root the tree
	 * @param typed its type
	 * @param target the target, or {@code null} for any
	 * @return the result's type
	 */
	private @Nonnull Typed checkTarget(@Nonnull Node root, @Nonnull Typed typed, @Nullable GateType target) {
		Typed result = typed;
		int targetScale = (target == null) ? 0 : GateTypes.decimalScale(target);
		if ((root instanceof Node.DecimalLiteral literal) && (targetScale > 0)) {
			result = decimalLiteral(literal, targetScale);
		}
		GateType type = result.type();
		Kind kind = GateTypes.kind(type);
		int offset = root.offset();
		String resultFix = result.fix();
		if (kind == Kind.MEASURE) {
			int scale = (targetScale > 0) ? targetScale : 2;
			String fix = toDecimal(scale, Kind.MEASURE, text(root, result));
			return refuse(root, offset, GateRules.MEASURE_OPERATOR, "a double", A_DECIMAL,
							"a geometry's measure is a binary double: convert it with `newDecimal" + scale + "(...)`",
							fix, false, decimalType(scale), type, resultFix);
		}
		if ((target == null) || GateTargets.accepts(target, type)) {
			return result;
		}
		String fix = (targetScale > 0) ? textFix(root, targetScale) : null;
		return refuse(root, offset, GateRules.RESULT_TYPE, GateTypes.describe(type), GateTypes.describe(target),
						"the expression gives " + GateTypes.describe(type) + ", where " + GateTypes.describe(target) + " is needed",
						fix, false, (fix == null) ? type : target, type, resultFix);
	}

	/**
	 * Returns the fix of text where a decimal is needed: the decimal made from it, when it is a string literal in plain
	 * notation that the decimal keeps unrounded.
	 *
	 * @param root the tree
	 * @param targetScale the scale of the decimal needed
	 * @return the fix, or {@code null} when the text has none
	 */
	private static @Nullable String textFix(@Nonnull Node root, int targetScale) {
		if (! (root instanceof Node.StringLiteral literal)) {
			return null;
		}
		String value = literal.value();
		if (plainDecimal(value)) {
			BigDecimal decimal = new BigDecimal(value);
			if ((decimal.scale() <= targetScale) && keptWhole(decimal, targetScale)) {
				return decimalText(targetScale, value);
			}
		}
		return null;
	}

	/**
	 * Records a refusal of a node and returns the type typing goes on with.
	 *
	 * @param node the node whose span the fix replaces
	 * @param token the offset of the token the problem is about
	 * @param rule the rule
	 * @param found what was found
	 * @param expected what was expected
	 * @param what the message's middle
	 * @param fix the node's corrected text, or {@code null}
	 * @param fixCompound {@code true} when the fix is an operation
	 * @param fixedType the type typing goes on with in the task and data modes
	 * @param elType the type typing goes on with in the metadata mode, the type EL gives
	 * @param spliced the node's text with its children's fixes when the node itself has no fix, or {@code null}
	 * @return the type
	 */
	@SuppressWarnings("java:S107") // one call records a whole problem
	@Nonnull Typed refuse(@Nonnull Node node,
							int token,
							@Nonnull String rule,
							@Nonnull String found,
							@Nonnull String expected,
							@Nonnull String what,
							@Nullable String fix,
							boolean fixCompound,
							@Nonnull GateType fixedType,
							@Nonnull GateType elType,
							@Nullable String spliced) {
		boolean reported = report(new Pending(node.start(), node.end(), token, rule, found, expected, fix, what));
		boolean fixed = reported && (fix != null);
		GateType type;
		if ((mode == GateContext.Mode.METADATA) && (! (fixTypes && fixed))) {
			type = elType;
		}
		else {
			type = fixedType;
		}
		if (fixed) {
			return new Typed(type, fix, fixCompound);
		}
		return new Typed(type, spliced, isCompound(node));
	}

	/**
	 * Records a problem, unless the mode does not report its rule.
	 *
	 * @param pending the problem
	 * @return {@code true} when it was recorded
	 */
	boolean report(@Nonnull Pending pending) {
		if ((mode == GateContext.Mode.METADATA) && (! GateRules.METADATA_WARNINGS.contains(pending.rule()))) {
			return false;
		}
		problems.add(pending);
		return true;
	}

	/**
	 * Refuses an operator on a type the per-type table does not allow it on.
	 *
	 * @param node the operation
	 * @param operator the operator
	 * @param kind the offending type's kind
	 * @param type the offending type
	 * @param fix the operation's fix, or {@code null}
	 * @param spliced the operation's text with its operands' fixes
	 * @param fixedType the type the fix gives
	 * @return the type
	 */
	@Nonnull Typed operandRefusal(@Nonnull Node node,
									@Nonnull String operator,
									@Nonnull Kind kind,
									@Nonnull GateType type,
									@Nullable String fix,
									@Nullable String spliced,
									@Nonnull GateType fixedType) {
		String rule;
		String steer;
		switch (kind) {
			case TEXT:
				rule = GateRules.TEXT_ARITHMETIC;
				steer = "text has no arithmetic: `+=` joins text, and the text methods change it";
				break;
			case BOOL:
				rule = GateRules.BOOLEAN_ARITHMETIC;
				steer = "a boolean has no arithmetic: use `and`, `or` and `not`";
				break;
			case TEMPORAL, JAVA_TIME:
				rule = GateRules.TEMPORAL_OPERATOR;
				steer = "use the temporal methods, `daysBetween` and the other time functions, and compare values of one type";
				break;
			case BEAN:
				rule = GateRules.BEAN_OPERATOR;
				steer = "a bean is not a value: compare its `bizId`, or test it with `empty`";
				break;
			case BEANS, ROWS, ROW:
				rule = GateRules.COLLECTION_OPERATOR;
				steer = "a list is not a value: use `size`, `sum`, `min`, `max`, `count` or `[n]`";
				break;
			case CONTENT:
				rule = GateRules.CONTENT_OPERATOR;
				steer = "content is an id: test it with `empty`";
				break;
			case GEOMETRY:
				rule = GateRules.GEOMETRY_OPERATOR;
				steer = "use the geometry methods, such as `equalsTopo`, `intersects` and `distance`";
				break;
			case MEASURE:
				rule = GateRules.MEASURE_OPERATOR;
				steer = "a geometry's measure is a binary double, allowed only in comparisons: convert it with `newDecimal2(...)`";
				break;
			case UNTYPED:
				rule = GateRules.UNTYPED_VALUE;
				steer = untyped((node instanceof Node.Unary unary) ? unary.operand() : node, null);
				break;
			default:
				rule = GateRules.OPERAND_TYPE;
				steer = "the values are of types that do not go together";
		}
		String described = GateTypes.describe(type);
		return refuse(node, node.offset(), rule, operator + " with " + described, "a type `" + operator + "` works on",
						"`" + operator + "` on " + described + ": " + steer, fix, isCompoundFix(fix), fixedType, GateType.UNKNOWN, spliced);
	}

	/**
	 * Refuses an operation with an untyped operand.
	 *
	 * @param operation the operation
	 * @param operand the untyped operand
	 * @param spliced the operation's text with its operands' fixes
	 * @param fixedType the type typing goes on with
	 * @return the type
	 */
	@Nonnull Typed untypedOperand(@Nonnull Node.Binary operation, @Nonnull Node operand, @Nullable String spliced, @Nonnull GateType fixedType) {
		String operator = operation.operator();
		return refuse(operation, operation.offset(), GateRules.UNTYPED_VALUE, operator + " with an untyped value", "a type `" + operator + "` works on",
						"`" + operator + "` on an untyped value: " + untyped(operand, null), null, false, fixedType, GateType.UNKNOWN, spliced);
	}

	/**
	 * Makes the message's middle for an untyped value.
	 *
	 * @param node the value
	 * @param fix the conversion, or {@code null}
	 * @return the text
	 */
	@Nonnull String untyped(@Nonnull Node node, @Nullable String fix) {
		String example = (fix == null) ? NEW_DECIMAL + "2" + FROM_STRING + source(node) + ')' : fix;
		return "`" + source(node) + "` is untyped, so it may only be compared with null, tested with `empty` or joined as text: convert first, as in `" + example + '`';
	}

	/**
	 * Makes the problems' messages, each with the whole corrected expression when every problem has a fix.
	 *
	 * @param root the tree
	 * @param typed the root's type
	 * @param fixPass {@code true} when the metadata mode's second pass made the whole corrected expression
	 * @param passWhole that pass's whole corrected expression, or {@code null} when not every problem it found has a fix
	 * @return the problems, in the order of their position
	 */
	private @Nonnull List<GateProblem> problems(@Nonnull Node root, @Nonnull Typed typed, boolean fixPass, @Nullable String passWhole) {
		List<Pending> sorted = new ArrayList<>(problems);
		sorted.sort((a, b) -> Integer.compare(a.token(), b.token()));
		boolean allFixed = offerFixes && ((! fixPass) || (passWhole != null));
		for (Pending pending : sorted) {
			allFixed = allFixed && (pending.replacement() != null);
		}
		String whole = fixPass ? passWhole : text.substring(0, root.start()) + text(root, typed) + text.substring(root.end());
		fixedWhole = (allFixed && (! sorted.isEmpty())) ? whole : null;
		List<GateProblem> result = new ArrayList<>(sorted.size());
		whats.clear();
		for (Pending pending : sorted) {
			int token = pending.token();
			String replacement = offerFixes ? pending.replacement() : null;
			String what = pending.what();
			whats.add(what);
			int line = GateProblem.line(text, token);
			int column = GateProblem.column(text, token);
			StringBuilder builder = new StringBuilder(128);
			builder.append("At line ").append(line).append(", column ").append(column).append(": ").append(GateSyntaxException.escaped(what));
			if (! what.endsWith("?")) {
				builder.append('.');
			}
			if (allFixed) {
				builder.append(WRITE).append(GateSyntaxException.escaped(String.valueOf(whole))).append("`.");
			}
			else if (replacement != null) {
				builder.append(WRITE).append(GateSyntaxException.escaped(replacement)).append("` there.");
			}
			String message = builder.toString();
			int start = pending.start();
			result.add(new GateProblem(start, pending.end() - start, line, column, pending.rule(),
										pending.found(), pending.expected(), replacement, message));
		}
		return result;
	}

	/**
	 * Adds the problems of a nested check of a string literal's value, each at the literal's span.
	 *
	 * @param literal the literal
	 * @param function the function whose argument it is
	 * @param inner the nested check's result
	 * @param innerText the text checked: the literal's value, after {@code shift} characters
	 * @param shift the characters the checked text has before the literal's value
	 * @param everyRule {@code true} to report every problem in the metadata mode too, for a condition the gate checks
	 * 			at run time
	 * @return the literal's fixed text, or {@code null} when it is unchanged or not every problem has a fix
	 */
	@Nullable String nestedProblems(@Nonnull Node.StringLiteral literal,
									@Nonnull String function,
									@Nonnull Nested inner,
									@Nonnull String innerText,
									int shift,
									boolean everyRule) {
		List<GateProblem> innerProblems = inner.result().problems();
		String fixed = inner.fixed();
		String fixedInner = (fixed == null) ? null : fixed.substring(Math.min(shift, fixed.length()));
		int literalOffset = literal.offset();
		char quote = text.charAt(literalOffset);
		List<String> innerWhats = inner.whats();
		for (int i = 0, l = innerProblems.size(); i < l; i++) {
			GateProblem problem = innerProblems.get(i);
			String replacement = problem.replacement();
			String quoted = null;
			if (replacement != null) {
				int problemOffset = problem.offset();
				String once = innerText.substring(0, problemOffset) + replacement + innerText.substring(problemOffset + problem.length());
				quoted = quote(once.substring(shift), quote);
			}
			int innerColumn = problem.column() - shift;
			String what = "in the " + function + " argument, at its column " + innerColumn + ": " + innerWhats.get(i);
			Pending pending = new Pending(literal.start(), literal.end(), literalOffset, problem.rule(), problem.found(),
											problem.expected(), quoted, what);
			if (everyRule) {
				problems.add(pending);
			}
			else {
				report(pending);
			}
		}
		return (fixedInner == null) ? null : quote(fixedInner, quote);
	}

	/**
	 * Quotes text as an EL string literal.
	 *
	 * @param value the text
	 * @param quote the quote character
	 * @return the literal
	 */
	static @Nonnull String quote(@Nonnull String value, char quote) {
		int length = value.length();
		StringBuilder result = new StringBuilder(length + 2).append(quote);
		for (int i = 0; i < length; i++) {
			char c = value.charAt(i);
			if ((c == '\\') || (c == quote)) {
				result.append('\\');
			}
			result.append(c);
		}
		return result.append(quote).toString();
	}

	/**
	 * Returns a node's source text.
	 *
	 * @param node the node
	 * @return the text of its span
	 */
	@Nonnull String source(@Nonnull Node node) {
		return text.substring(node.start(), node.end());
	}

	/**
	 * Returns a node's corrected text.
	 *
	 * @param node the node
	 * @param typed its type
	 * @return the fix, or the source when there is none
	 */
	@Nonnull String text(@Nonnull Node node, @Nonnull Typed typed) {
		String fix = typed.fix();
		return (fix == null) ? source(node) : fix;
	}

	/**
	 * Returns a node's corrected text as a method's receiver: an operation in parentheses.
	 *
	 * @param node the node
	 * @param typed its type
	 * @return the text
	 */
	@Nonnull String receiver(@Nonnull Node node, @Nonnull Typed typed) {
		String result = text(node, typed);
		boolean compound = (typed.fix() == null) ? isCompound(node) : typed.compound();
		return compound ? '(' + result + ')' : result;
	}

	/**
	 * Tells whether a node is an operation, which needs parentheses as a receiver.
	 *
	 * @param node the node
	 * @return {@code true} for a unary, binary or conditional operation
	 */
	private static boolean isCompound(@Nonnull Node node) {
		return (node instanceof Node.Unary) || (node instanceof Node.Binary) || (node instanceof Node.Conditional);
	}

	/**
	 * Tells whether a fix is an operation: one that does not end in a call's parenthesis.
	 *
	 * @param fix the fix, or {@code null}
	 * @return {@code true} for an operation
	 */
	private static boolean isCompoundFix(@Nullable String fix) {
		return (fix != null) && (! fix.endsWith(")"));
	}

	/**
	 * Adds a child's fix to a list of edits.
	 *
	 * @param edits the edits
	 * @param node the child
	 * @param typed its type
	 */
	private static void addEdit(@Nonnull List<Edit> edits, @Nonnull Node node, @Nonnull Typed typed) {
		String fix = typed.fix();
		if (fix != null) {
			edits.add(new Edit(node.start(), node.end(), fix));
		}
	}

	/**
	 * Returns a node's text with its children's fixes.
	 *
	 * @param node the node
	 * @param pairs the children and their types, alternately
	 * @return the text, or {@code null} when no child has a fix
	 */
	@Nullable String splice(@Nonnull Node node, @Nonnull Object... pairs) {
		List<Edit> edits = new ArrayList<>();
		for (int i = 0; i < pairs.length; i += 2) {
			addEdit(edits, (Node) pairs[i], (Typed) pairs[i + 1]);
		}
		return splice(node, edits);
	}

	/**
	 * Returns a call's text with its target's and arguments' fixes.
	 *
	 * @param node the call
	 * @param target the target, or {@code null} for a function
	 * @param targetType its type, or {@code null}
	 * @param arguments the arguments
	 * @param typed their types
	 * @return the text, or {@code null} when nothing has a fix
	 */
	private @Nullable String splice(@Nonnull Node node,
									@Nullable Node target,
									@Nullable Typed targetType,
									@Nonnull List<Node> arguments,
									@Nonnull List<Typed> typed) {
		List<Edit> edits = new ArrayList<>();
		if ((target != null) && (targetType != null)) {
			addEdit(edits, target, targetType);
		}
		for (int i = 0; i < arguments.size(); i++) {
			addEdit(edits, arguments.get(i), typed.get(i));
		}
		return splice(node, edits);
	}

	/**
	 * Returns a function call's text with its arguments' fixes.
	 *
	 * @param node the call
	 * @param arguments the arguments
	 * @param typed their types
	 * @return the text, or {@code null} when no argument has a fix
	 */
	@Nullable String splice(@Nonnull Node node, @Nonnull List<Node> arguments, @Nonnull List<Typed> typed) {
		return splice(node, null, null, arguments, typed);
	}

	/**
	 * Applies edits within a node's span.
	 *
	 * @param node the node
	 * @param edits the edits, within the span and not overlapping
	 * @return the text, or {@code null} when there is no edit
	 */
	private @Nullable String splice(@Nonnull Node node, @Nonnull List<Edit> edits) {
		if (edits.isEmpty()) {
			return null;
		}
		edits.sort((a, b) -> Integer.compare(a.start(), b.start()));
		int start = node.start();
		int end = node.end();
		StringBuilder result = new StringBuilder(end - start + 32);
		int at = start;
		for (Edit edit : edits) {
			result.append(text, at, edit.start()).append(edit.text());
			at = edit.end();
		}
		return result.append(text, at, end).toString();
	}

	/**
	 * Returns the document a relation names, within the module of the document that declares it.
	 *
	 * @param document the document the relation was read from
	 * @param name the relation's name
	 * @param relation the relation
	 * @return the related document
	 */
	private @Nonnull Document target(@Nonnull Document document, @Nonnull String name, @Nonnull Relation relation) {
		Customer c = Objects.requireNonNull(customer);
		Document declaring = document;
		while (declaring.getAttribute(name) == null) {
			// the relation was read from this document or a base, so a base declares it
			declaring = Objects.requireNonNull(base(c, declaring), name);
		}
		return c.getModule(declaring.getOwningModuleName()).getDocument(c, relation.getDocumentName());
	}

	/**
	 * Returns the document a document extends.
	 *
	 * @param c the customer
	 * @param document the document
	 * @return the base document, or {@code null} when it extends none
	 */
	private static @Nullable Document base(@Nonnull Customer c, @Nonnull Document document) {
		Extends inherits = document.getExtends();
		return (inherits == null) ? null : c.getModule(document.getOwningModuleName()).getDocument(c, inherits.getDocumentName());
	}

	/**
	 * Tells whether an attribute is a list.
	 *
	 * @param attribute the attribute
	 * @return {@code true} for a collection or an inverse many
	 */
	private static boolean isMany(@Nonnull Attribute attribute) {
		AttributeType type = attribute.getAttributeType();
		return (type == AttributeType.collection) || (type == AttributeType.inverseMany);
	}

	/**
	 * Tells whether a document, or one it extends, has a condition.
	 *
	 * @param document the document
	 * @param name the condition's name
	 * @return {@code true} when it has
	 */
	private boolean hasCondition(@Nonnull Document document, @Nonnull String name) {
		Customer c = Objects.requireNonNull(customer);
		for (Document current = document; current != null; current = base(c, current)) {
			if (current.getCondition(name) != null) {
				return true;
			}
		}
		return false;
	}

	/**
	 * Lists the names a bean of a document has: attributes, inherited ones too, implicit attributes and conditions.
	 *
	 * @param document the document
	 * @param conditions {@code true} to list the conditions
	 * @return the names
	 */
	private @Nonnull List<String> attributeNames(@Nonnull Document document, boolean conditions) {
		List<String> result = new ArrayList<>();
		Customer c = customer;
		if (c == null) {
			return result;
		}
		for (Attribute attribute : document.getAllAttributes(c)) {
			result.add(attribute.getName());
		}
		result.addAll(IMPLICIT);
		if (conditions) {
			for (Document current = document; current != null; current = base(c, current)) {
				result.addAll(current.getConditionNames());
			}
		}
		return result;
	}

	/**
	 * Finds a subtype of a document that has an attribute.
	 *
	 * @param document the document
	 * @param name the attribute's name
	 * @return the subtype as {@code module.document}, or {@code null} when none has it
	 */
	private @Nullable String subtypeWith(@Nonnull Document document, @Nonnull String name) {
		if (! (customer instanceof CustomerImpl impl)) {
			return null;
		}
		List<Document> level = List.of(document);
		Set<String> visited = new TreeSet<>();
		while (! level.isEmpty()) {
			List<Document> next = new ArrayList<>();
			String found = subtypeWith(impl, level, name, visited, next);
			if (found != null) {
				return found;
			}
			level = next;
		}
		return null;
	}

	/**
	 * Looks for an attribute in the direct subtypes of one level of documents.
	 *
	 * @param impl the customer
	 * @param level the documents
	 * @param name the attribute's name
	 * @param visited the subtypes already looked at, as {@code module.document}, added to
	 * @param next the next level, the subtypes without the attribute added to
	 * @return the subtype with the attribute as {@code module.document}, or {@code null} when none at this level has it
	 */
	private static @Nullable String subtypeWith(@Nonnull CustomerImpl impl,
												@Nonnull List<Document> level,
												@Nonnull String name,
												@Nonnull Set<String> visited,
												@Nonnull List<Document> next) {
		for (Document current : level) {
			for (String derived : impl.getDerivedDocuments(current)) {
				if (visited.add(derived)) {
					int dot = derived.indexOf('.');
					Document subtype = impl.getModule(derived.substring(0, dot)).getDocument(impl, derived.substring(dot + 1));
					if (subtype.getAttribute(name) != null) {
						return derived;
					}
					next.add(subtype);
				}
			}
		}
		return null;
	}

	/**
	 * Lists the constants of an enumeration or {@code Decimal} class.
	 *
	 * @param statics the enumeration or class
	 * @return the names, sorted
	 */
	static @Nonnull Set<String> constantNames(@Nonnull GateType.Statics statics) {
		Enumeration enumeration = statics.enumeration();
		if (enumeration == null) {
			Class<?> type = DECIMAL_CLASSES.get(statics.name());
			return (type == null) ? Set.of() : DECIMAL_CONSTANTS.get(type);
		}
		Set<String> result = new TreeSet<>();
		for (EnumeratedValue value : enumeration.getValues()) {
			result.add(value.toJavaIdentifier());
		}
		return result;
	}

	/**
	 * Returns the constants a misspelt constant may have meant: one whose code or description the name is, ignoring
	 * case, or one within the edit distance.
	 *
	 * @param name the name as written
	 * @param enumeration the enumeration, or {@code null} for a {@code Decimal} class
	 * @param constants the constants' names
	 * @return the closest constants
	 */
	static @Nonnull List<String> closestConstants(@Nonnull String name, @Nullable Enumeration enumeration, @Nonnull Set<String> constants) {
		if (enumeration != null) {
			for (EnumeratedValue value : enumeration.getValues()) {
				String description = value.getDescription();
				if (name.equalsIgnoreCase(value.getCode()) || name.equalsIgnoreCase(description)) {
					return List.of(value.toJavaIdentifier());
				}
			}
		}
		return Suggestions.closest(name, constants);
	}

	/**
	 * Returns the first constant of an enumeration, for an example.
	 *
	 * @param statics the enumeration
	 * @return its first constant's name, or {@code ZERO}
	 */
	private static @Nonnull String firstConstant(@Nonnull GateType.Statics statics) {
		Set<String> names = constantNames(statics);
		return names.isEmpty() ? "ZERO" : names.iterator().next();
	}

	/**
	 * Lists the public static constants of a {@code Decimal} class that are of the class itself.
	 *
	 * @param type the class
	 * @return the names, sorted
	 */
	private static @Nonnull Set<String> constants(@Nonnull Class<?> type) {
		Set<String> result = new TreeSet<>();
		for (Field field : type.getFields()) {
			int modifiers = field.getModifiers();
			if (Modifier.isStatic(modifiers) && Modifier.isFinal(modifiers) && type.equals(field.getType())) {
				result.add(field.getName());
			}
		}
		return Collections.unmodifiableSet(result);
	}

	/**
	 * Returns the return type of a fixed function of {@link ELFunctions} that is not on the gate's list, for the
	 * metadata mode.
	 *
	 * @param name the function's name
	 * @return the return type, or {@code null} when there is no such function
	 */
	private static @Nullable Class<?> fixedFunction(@Nonnull String name) {
		for (Method method : ELFunctions.class.getMethods()) {
			if (Modifier.isStatic(method.getModifiers()) && method.getName().equals(name)) {
				return method.getReturnType();
			}
		}
		return null;
	}

	/**
	 * Returns a type with no fix.
	 *
	 * @param type the type
	 * @return the typed value
	 */
	static @Nonnull Typed plain(@Nonnull GateType type) {
		return new Typed(type, null, false);
	}

	/**
	 * Returns the Skyve decimal type of a scale.
	 *
	 * @param scale 2, 5 or 10
	 * @return the type
	 */
	static @Nonnull GateType decimalType(int scale) {
		return new GateType.Value(GateTypes.decimalType(scale), null);
	}

	/**
	 * Returns the smallest Skyve decimal scale that holds a number of places.
	 *
	 * @param places the places
	 * @return 2, 5 or 10
	 */
	static int scaleHolding(int places) {
		if (places <= 2) {
			return 2;
		}
		return (places <= 5) ? 5 : MAX_SCALE;
	}

	/**
	 * Tells whether a decimal of a scale made from a value keeps it whole and fits its column: the type's significant
	 * digits ({@link Decimal2#PRECISION} and the like) are its column's, and a decimal made from text rounds to them,
	 * so the value's digits before the point and the scale's places must fit in them.
	 *
	 * @param value the value
	 * @param scale 2, 5 or 10
	 * @return {@code true} when the decimal keeps the value whole
	 */
	static boolean keptWhole(@Nonnull BigDecimal value, int scale) {
		return (value.precision() - value.scale()) + scale <= precision(scale);
	}

	/**
	 * Returns the significant digits a decimal of a scale keeps.
	 *
	 * @param scale 2, 5 or 10
	 * @return the decimal type's precision
	 */
	private static int precision(int scale) {
		if (scale == 2) {
			return Decimal2.PRECISION;
		}
		return (scale == 5) ? Decimal5.PRECISION : Decimal10.PRECISION;
	}

	/**
	 * Says what a decimal of a scale keeps, as a refusal's expected value.
	 *
	 * @param scale 2, 5 or 10
	 * @return the text
	 */
	static @Nonnull String digitsKept(int scale) {
		return AT_MOST + (precision(scale) - scale) + " digits before the point";
	}

	/**
	 * Says that text has more digits before the point than a decimal's column holds, as a refusal's message. The
	 * decimal itself may keep them, but saving it would overflow its column.
	 *
	 * @param name the constructor or function
	 * @param scale its decimal's scale
	 * @param value the text
	 * @return the message
	 */
	static @Nonnull String tooManyDigits(@Nonnull String name, int scale, @Nonnull String value) {
		return "`" + name + "` holds " + precision(scale) + " significant digits, " + scale + " of them places, as its column does, so '" +
				value + "' has too many digits before the point to fit";
	}

	/**
	 * Tells whether a string literal's value is a decimal a {@code Decimal} constructor or {@code newDecimalFromString}
	 * takes: plain notation (no exponent), with at most {@value #MAX_DECIMAL_DIGITS} digits before and after the point.
	 * Run time has the same limit too; the gate refuses early.
	 *
	 * @param value the literal's value
	 * @return {@code true} when it is such a decimal
	 */
	static boolean plainDecimal(@Nonnull String value) {
		// not trimmed: BigDecimal refuses a space
		if (! PLAIN_DECIMAL.matcher(value).matches()) {
			return false;
		}
		BigDecimal decimal = new BigDecimal(value);
		int places = decimal.scale();
		return (decimal.precision() - places <= MAX_DECIMAL_DIGITS) && (places <= MAX_DECIMAL_DIGITS);
	}

	/**
	 * Reads a decimal literal's number.
	 *
	 * @param written the literal as written, in the syntax {@code new BigDecimal(String)} reads, as the parser keeps it
	 * @return its number, or {@code null} when its exponent, or the scale it makes, is beyond an int, the one way such
	 * 			text does not read
	 */
	private static @Nullable BigDecimal literalNumber(@Nonnull String written) {
		try {
			return new BigDecimal(written);
		}
		catch (@SuppressWarnings("unused") NumberFormatException e) {
			return null;
		}
	}

	/**
	 * Returns a decimal literal's value exactly, when it has at most {@value #MAX_DECIMAL_DIGITS} digits before the point
	 * and after it, as the decimal constructors take, the bound they keep to when they run.
	 *
	 * @param number the literal's number
	 * @return its value, or {@code null} when it is beyond the bound
	 */
	private static @Nullable BigDecimal literalValue(@Nonnull BigDecimal number) {
		// decided on the unscaled form, as expanding an exponent such as 1e999999999 would take minutes and the heap
		long scale = number.scale();
		if ((number.precision() - scale > MAX_DECIMAL_DIGITS) || (scale > MAX_DECIMAL_DIGITS)) {
			return null;
		}
		return (scale < 0) ? number.setScale(0) : number;
	}

	/**
	 * Joins the names of a chain of properties.
	 *
	 * @param chain the chain
	 * @param from the first index
	 * @param to the index after the last
	 * @return the names joined by dots
	 */
	private static @Nonnull String join(@Nonnull List<Node.Property> chain, int from, int to) {
		StringBuilder result = new StringBuilder();
		for (int i = from; i < to; i++) {
			if (i > from) {
				result.append('.');
			}
			result.append(chain.get(i).name());
		}
		return result.toString();
	}

	/**
	 * Describes the numbers of arguments the overloads of a method take.
	 *
	 * @param entries the overloads
	 * @return such as {@code 1 or 2}
	 */
	private static @Nonnull String arities(@Nonnull List<Entry> entries) {
		Set<Integer> counts = new TreeSet<>();
		for (Entry entry : entries) {
			counts.add(Integer.valueOf(entry.parameters().size()));
		}
		StringBuilder result = new StringBuilder();
		for (Integer count : counts) {
			if (! result.isEmpty()) {
				result.append(" or ");
			}
			result.append(count);
		}
		return result.toString();
	}

	/**
	 * Makes the "did you mean" ending of a message.
	 *
	 * @param close the suggestions
	 * @return the ending, or the empty string when there is none
	 */
	static @Nonnull String didYouMean(@Nonnull List<String> close) {
		if (close.isEmpty()) {
			return "";
		}
		StringBuilder result = new StringBuilder("; did you mean ");
		int last = close.size() - 1;
		for (int i = 0; i <= last; i++) {
			if (i > 0) {
				result.append((i == last) ? " or " : ", ");
			}
			result.append('`').append(close.get(i)).append('`');
		}
		return result.append('?').toString();
	}

	/**
	 * Returns the mode.
	 *
	 * @return the mode
	 */
	@Nonnull GateContext.Mode mode() {
		return mode;
	}

	/**
	 * Returns the context.
	 *
	 * @return the context
	 */
	@Nonnull GateContext context() {
		return context;
	}

	/**
	 * Types an element's attribute or condition in a nested check, for the list functions.
	 *
	 * @param innerText the text to check
	 * @param root its tree
	 * @param innerContext its context
	 * @return the result, with the text corrected
	 */
	static @Nonnull Nested nested(@Nonnull String innerText, @Nonnull Node root, @Nonnull GateContext innerContext) {
		ExpressionTyper typer = new ExpressionTyper(innerText, innerContext, true);
		GateResult result = typer.run(root);
		return new Nested(result, typer.fixedWhole, List.copyOf(typer.whats));
	}

	/**
	 * Re-types a decimal literal at the scale it meets.
	 *
	 * @param literal the literal
	 * @param scale the scale
	 * @return the type
	 */
	@Nonnull Typed meet(@Nonnull Node.DecimalLiteral literal, int scale) {
		return decimalLiteral(literal, scale);
	}

	/**
	 * Formats text with a pattern, to check it: a {@code DateTimeFormatter} or a {@code DecimalFormat} pattern.
	 *
	 * @param pattern the pattern
	 * @param temporal {@code true} for a {@code DateTimeFormatter} pattern
	 * @return the pattern's error, or {@code null} when it is a pattern
	 */
	static @Nullable String patternError(@Nonnull String pattern, boolean temporal) {
		try {
			if (temporal) {
				DateTimeFormatter.ofPattern(pattern);
			}
			else {
				new DecimalFormat().applyPattern(pattern);
			}
			return null;
		}
		catch (IllegalArgumentException e) {
			return String.valueOf(e.getMessage());
		}
	}
}
