package org.skyve.impl.metadata.repository;

import java.util.ArrayList;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Map.Entry;
import java.util.Set;
import java.util.TreeMap;

import org.skyve.impl.bind.ELExpressionEvaluator;
import org.skyve.impl.bind.gate.ExpressionGate;
import org.skyve.impl.bind.gate.GateContext;
import org.skyve.impl.bind.gate.GateContext.Mode;
import org.skyve.impl.bind.gate.GateProblem;
import org.skyve.impl.bind.gate.GateResult;
import org.skyve.impl.bind.gate.GateType;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The EL gate's warnings about metadata expressions. Where {@code generateDomain}'s
 * validation, which the startup validation runs too, validates a metadata {@code {el:...}} or {@code {rtel:...}}
 * expression (a document's conditions, bizKey, default values and unique constraint messages, a view's conditions and
 * messages, and a behaviour action file's expressions), the gate also checks it in its metadata mode
 * ({@link Mode#METADATA}), which reports only the rules that find a wrong answer EL would give. {@code {rtel:...}} is
 * checked as {@code {el:...}}. Each warning names where the expression is, the expression and the gate's message, and
 * the last line counts the warnings by rule.
 *
 * <p>Warnings never fail the validation, and metadata keeps full EL: nothing it accepts changes. An expression is only
 * checked once it has validated, so an unknown binding stays the error it was.
 *
 * <p>{@code DomainGenerator.validateCustomer} starts a collection for a customer on its thread and stops it in a
 * {@code finally}, as the repository's validation methods have no parameter to pass it through. A check made on that
 * thread in between adds to it; a check made with no collection started does nothing. Collections nest: a validation
 * inside another on the same thread, such as a dev-mode reload's, collects its own, and stopping it puts the outer
 * collection back. A warning found more than once, such as in a view that serves several UX/UIs, is reported and
 * counted once.
 *
 * <p>Threading: a collection is used by the thread that started it.
 */
public final class MetadataExpressionWarnings {
	/** The rule a warning has when the gate threw instead of answering, which its contract says it never does. */
	static final String GATE_FAILURE = "gateFailure";

	/** The collection started on each thread, if any. */
	private static final ThreadLocal<MetadataExpressionWarnings> CURRENT = new ThreadLocal<>();

	/** The customer whose metadata is validated. */
	private final String customerName;
	/** The gate. */
	private final ExpressionGate gate;
	/** The warnings, in the order found, each once. */
	private final Set<String> warnings = new LinkedHashSet<>();
	/** The number of warnings by rule, sorted by rule. */
	private final Map<String, Integer> counts = new TreeMap<>();
	/** The expressions checked, each with where it is, once. */
	private final Set<String> checked = new HashSet<>();
	/** The behaviour action file whose expressions are checked, or {@code null}. */
	private @Nullable String file;
	/** The collection started on this thread before this one, which {@link #stop()} puts back, or {@code null}. */
	private @Nullable MetadataExpressionWarnings outer;

	/**
	 * Creates a collection that checks with a gate.
	 *
	 * @param customerName the customer whose metadata is validated
	 * @param gate the gate
	 */
	public MetadataExpressionWarnings(@Nonnull String customerName, @Nonnull ExpressionGate gate) {
		this.customerName = customerName;
		this.gate = gate;
	}

	/**
	 * Creates a collection that checks with {@link ExpressionGate#get()}.
	 *
	 * @param customerName the customer whose metadata is validated
	 */
	public MetadataExpressionWarnings(@Nonnull String customerName) {
		this(customerName, ExpressionGate.get());
	}

	/**
	 * Starts this collection on the current thread: the checks made on it add to this collection until {@link #stop()}.
	 * A collection already started on the thread is remembered, and collects again once this one stops.
	 */
	public void start() {
		outer = CURRENT.get();
		CURRENT.set(this);
	}

	/**
	 * Stops this collection, which must be the one last started on the current thread, and puts back the collection
	 * started before it, if any. Call it in a {@code finally}, so that a validation that throws leaves nothing collecting.
	 */
	public void stop() {
		if (outer == null) {
			CURRENT.remove();
		}
		else {
			CURRENT.set(outer);
			outer = null;
		}
	}

	/**
	 * Returns the collection started on the current thread.
	 *
	 * @return the collection, or {@code null} when none is started
	 */
	static @Nullable MetadataExpressionWarnings current() {
		return CURRENT.get();
	}

	/**
	 * Names the behaviour action file whose expressions {@link #checkBehaviour} checks next, for where they are.
	 *
	 * @param file the file, such as {@code behaviour action kitchensink.AgentGridFixture.MetaAllow}, or {@code null} when
	 * 			its validation is over
	 */
	static void file(@Nullable String file) {
		MetadataExpressionWarnings current = current();
		if (current != null) {
			current.file = file;
		}
	}

	/**
	 * Checks one whole expression, such as a condition or a default value, as {@code ExpressionEvaluator.validate} reads
	 * it: its format suffix and prefix taken off. Only an {@code el} or {@code rtel} expression is checked.
	 *
	 * @param where where the expression is: the document and attribute, or the view and widget
	 * @param expression the expression with its braces, such as {@code {el:bean.amount gt 0}}
	 * @param customer the customer
	 * @param document the document that types {@code bean}
	 * @param target the type the expression must have, or {@code null} for any
	 */
	static void checkExpression(@Nonnull String where,
									@Nonnull String expression,
									@Nonnull Customer customer,
									@Nonnull Document document,
									@Nullable GateType target) {
		MetadataExpressionWarnings current = current();
		if (current != null) {
			current.check(where, expression, GateContext.metadata(customer, document, target));
		}
	}

	/**
	 * Checks the expressions of a message, such as a bizKey or a label's value, each part as
	 * {@code BindUtil.validateMessageExpressions} reads it.
	 *
	 * @param where where the message is
	 * @param message the message
	 * @param customer the customer
	 * @param document the document that types {@code bean}
	 */
	static void checkMessage(@Nonnull String where,
								@Nonnull String message,
								@Nonnull Customer customer,
								@Nonnull Document document) {
		MetadataExpressionWarnings current = current();
		if (current != null) {
			GateContext context = GateContext.metadata(customer, document, null);
			for (String part : messageParts(message)) {
				current.check(where, part, context);
			}
		}
	}

	/**
	 * Checks an expression of a behaviour action file, with the variables of the {@code forEach}es around it, in the file
	 * named by {@link #file(String)}.
	 *
	 * @param path the expression's path in the file, such as {@code statements[0].if@condition}
	 * @param expression the expression with its braces
	 * @param customer the customer
	 * @param document the current document, which types {@code bean}
	 * @param variables the element documents of the enclosing {@code forEach}es' variables, by name
	 * @param returnType the type the expression must have, or {@code null} for any
	 */
	public static void checkBehaviour(@Nonnull String path,
										@Nonnull String expression,
										@Nonnull Customer customer,
										@Nonnull Document document,
										@Nonnull Map<String, Document> variables,
										@Nullable Class<?> returnType) {
		MetadataExpressionWarnings current = current();
		if (current != null) {
			String where = (current.file == null) ? path : (current.file + ", " + path);
			current.check(where, expression, behaviourContext(customer, document, variables, returnType));
		}
	}

	/**
	 * Adds what the EL gate says about a whole metadata expression to the error its validation found, so that an
	 * expression the validation's own evaluation refuses, such as a {@code Decimal2(...)} constructor beside a function
	 * call (which EL fails to run), fails with the gate's explanation and fix beside EL's error.
	 *
	 * @param error the validation's error, or {@code null} when the expression is valid
	 * @param expression the expression with its braces
	 * @param customer the customer
	 * @param document the document that types {@code bean}
	 * @param type the type the expression must have, or {@code null} for any
	 * @return the error with the gate's problems added, or {@code null} when there is no error
	 */
	static @Nullable String advise(@Nullable String error,
									@Nonnull String expression,
									@Nonnull Customer customer,
									@Nonnull Document document,
									@Nullable Class<?> type) {
		if (error == null) {
			return null;
		}
		return advised(error, List.of(expression), GateContext.metadata(customer, document, (type == null) ? null : GateType.of(type)));
	}

	/**
	 * Adds what the EL gate says about each expression of a message to the error its validation found, as
	 * {@link #advise(String, String, Customer, Document, Class)} does for a whole expression.
	 *
	 * @param error the validation's error, or {@code null} when the message is valid
	 * @param message the message
	 * @param customer the customer
	 * @param document the document that types {@code bean}
	 * @return the error with the gate's problems added, or {@code null} when there is no error
	 */
	static @Nullable String adviseMessage(@Nullable String error,
											@Nonnull String message,
											@Nonnull Customer customer,
											@Nonnull Document document) {
		if (error == null) {
			return null;
		}
		return advised(error, messageParts(message), GateContext.metadata(customer, document, null));
	}

	/**
	 * Adds what the EL gate says about an expression of a behaviour action file, with the variables of the
	 * {@code forEach}es around it, to the error its validation found, as
	 * {@link #advise(String, String, Customer, Document, Class)} does for a document's expression.
	 *
	 * @param error the validation's error, or {@code null} when the expression is valid
	 * @param expression the expression with its braces
	 * @param customer the customer
	 * @param document the current document, which types {@code bean}
	 * @param variables the element documents of the enclosing {@code forEach}es' variables, by name
	 * @param returnType the type the expression must have, or {@code null} for any
	 * @return the error with the gate's problems added, or {@code null} when there is no error
	 */
	public static @Nullable String adviseBehaviour(@Nullable String error,
													@Nonnull String expression,
													@Nonnull Customer customer,
													@Nonnull Document document,
													@Nonnull Map<String, Document> variables,
													@Nullable Class<?> returnType) {
		if (error == null) {
			return null;
		}
		return advised(error, List.of(expression), behaviourContext(customer, document, variables, returnType));
	}

	/**
	 * Makes the metadata context of a behaviour action file's expression: each {@code forEach} variable named as the
	 * bean of its element document.
	 *
	 * @param customer the customer
	 * @param document the current document, which types {@code bean}
	 * @param variables the element documents of the enclosing {@code forEach}es' variables, by name
	 * @param returnType the type the expression must have, or {@code null} for any
	 * @return the context
	 */
	private static @Nonnull GateContext behaviourContext(@Nonnull Customer customer,
															@Nonnull Document document,
															@Nonnull Map<String, Document> variables,
															@Nullable Class<?> returnType) {
		Map<String, GateType> names = new LinkedHashMap<>();
		variables.forEach((name, element) -> names.put(name, new GateType.Beans(element, false)));
		GateType target = (returnType == null) ? null : GateType.of(returnType);
		return new GateContext(Mode.METADATA, customer, document, names, target);
	}

	/**
	 * Adds the gate's problems with {@code el} and {@code rtel} expressions to an error, each as
	 * <code> (EL gate [rule] on {el:...}: message)</code>, the message ending with the fix where the gate has one. The
	 * gate is the one of the collection started on the thread, or {@link ExpressionGate#get()}; a gate that throws adds
	 * nothing, as the error stands without its advice.
	 *
	 * @param error the validation's error
	 * @param expressions the expressions, each with its braces
	 * @param context the context to check them in
	 * @return the error, with the problems added
	 */
	static @Nonnull String advised(@Nonnull String error, @Nonnull List<String> expressions, @Nonnull GateContext context) {
		MetadataExpressionWarnings current = current();
		ExpressionGate gate = (current == null) ? ExpressionGate.get() : current.gate;
		StringBuilder result = new StringBuilder(error);
		for (String expression : expressions) {
			String body = elBody(expression);
			if (body != null) {
				List<GateProblem> problems;
				try {
					problems = gate.check(body, context).problems();
				}
				catch (@SuppressWarnings("unused") RuntimeException e) {
					problems = List.of();
				}
				for (GateProblem problem : problems) {
					result.append(" (EL gate [").append(problem.rule()).append("] on ").append(expression).append(": ");
					result.append(problem.message()).append(')');
				}
			}
		}
		return result.toString();
	}

	/**
	 * Checks one whole expression, when it is an {@code el} or {@code rtel} one and has not been checked at the same
	 * place before, and keeps its warnings.
	 *
	 * @param where where the expression is
	 * @param expression the expression with its braces
	 * @param context the context
	 */
	private void check(@Nonnull String where, @Nonnull String expression, @Nonnull GateContext context) {
		String body = elBody(expression);
		if ((body != null) && checked.add(where + '\n' + expression)) {
			List<GateProblem> problems;
			try {
				GateResult result = gate.check(body, context);
				problems = result.problems();
			}
			catch (RuntimeException e) {
				// the gate's contract is that it never throws: say so, but a warning never fails the validation
				problems = List.of(new GateProblem(0, body.length(), 1, 1, GATE_FAILURE, e.getClass().getName(), "an answer", null,
													"The EL gate could not check this expression: " + e));
			}
			for (GateProblem problem : problems) {
				if (warnings.add(warning(customerName, where, expression, body, problem))) {
					counts.merge(problem.rule(), Integer.valueOf(1), Integer::sum);
				}
			}
		}
	}

	/**
	 * Returns the warnings found, each on a line, then the line that counts them by rule.
	 *
	 * @return the lines; the last one always the count
	 */
	public @Nonnull List<String> lines() {
		List<String> result = new ArrayList<>(warnings);
		result.add(summary(customerName, counts, checked.size()));
		return result;
	}

	/**
	 * Returns the body of an {@code el} or {@code rtel} expression, as {@code ExpressionEvaluator.validate} gives it to
	 * the evaluator: the format suffix from the last {@code |}, the braces and the prefix taken off, and trimmed.
	 *
	 * @param expression the expression with its braces
	 * @return the body, or {@code null} for an expression with another prefix or none
	 */
	static @Nullable String elBody(@Nonnull String expression) {
		String withoutSuffix = expression;
		int pipeIndex = expression.lastIndexOf('|');
		if (pipeIndex > -1) {
			withoutSuffix = expression.substring(0, pipeIndex) + '}';
		}
		int colonIndex = withoutSuffix.indexOf(':');
		if (colonIndex < 0) {
			return null;
		}
		String prefix = withoutSuffix.substring(1, colonIndex).trim();
		if (ELExpressionEvaluator.EL_PREFIX.equals(prefix) || ELExpressionEvaluator.RTEL_PREFIX.equals(prefix)) {
			return withoutSuffix.substring(colonIndex + 1, withoutSuffix.length() - 1).trim();
		}
		return null;
	}

	/**
	 * Returns the expressions of a message, each with its braces, as {@code BindUtil.validateMessageExpressions} reads
	 * them: from each <code>{</code> not escaped with a backslash to the next <code>}</code>.
	 *
	 * @param message the message
	 * @return the expressions, in order; an unclosed last one is left out, as the validation refuses it
	 */
	static @Nonnull List<String> messageParts(@Nonnull String message) {
		List<String> result = new ArrayList<>();
		int open = message.indexOf('{');
		while (open >= 0) {
			if ((open == 0) || (message.charAt(open - 1) != '\\')) {
				int close = message.indexOf('}', open);
				if (close < 0) {
					return result;
				}
				result.add(message.substring(open, close + 1));
			}
			open = message.indexOf('{', open + 1);
		}
		return result;
	}

	/**
	 * Formats a warning.
	 *
	 * @param customerName the customer
	 * @param where where the expression is
	 * @param expression the expression with its braces
	 * @param body the expression's body, which the problem's position is in
	 * @param problem the gate's problem
	 * @return the line: the rule, the customer, where, the expression and the gate's message, with its replacement when
	 * 			the message does not give it
	 */
	static @Nonnull String warning(@Nonnull String customerName,
									@Nonnull String where,
									@Nonnull String expression,
									@Nonnull String body,
									@Nonnull GateProblem problem) {
		StringBuilder result = new StringBuilder(128);
		result.append("EL gate warning [").append(problem.rule()).append("] in customer ").append(customerName);
		result.append(", ").append(where).append(": ").append(expression).append(": ");
		String message = problem.message();
		result.append(message);
		String replacement = problem.replacement();
		if ((replacement != null) && (! message.contains(replacement))) {
			int start = Math.min(problem.offset(), body.length());
			int end = Math.min(start + problem.length(), body.length());
			result.append(" (replace ").append(body, start, end).append(" with ").append(replacement).append(')');
		}
		return result.toString();
	}

	/**
	 * Formats the line that counts the warnings by rule.
	 *
	 * @param customerName the customer
	 * @param counts the number of warnings by rule
	 * @param checked the number of expressions checked
	 * @return the line
	 */
	static @Nonnull String summary(@Nonnull String customerName, @Nonnull Map<String, Integer> counts, int checked) {
		StringBuilder result = new StringBuilder(128);
		result.append("EL gate warnings in customer ").append(customerName).append(": ");
		int total = 0;
		for (Integer count : counts.values()) {
			total += count.intValue();
		}
		if (total == 0) {
			result.append("none");
		}
		else {
			result.append(total).append(" (");
			boolean first = true;
			for (Entry<String, Integer> entry : counts.entrySet()) {
				if (! first) {
					result.append(", ");
				}
				first = false;
				result.append(entry.getKey()).append(' ').append(entry.getValue());
			}
			result.append(')');
		}
		result.append(" in ").append(checked).append(" metadata expressions checked");
		return result.toString();
	}
}
