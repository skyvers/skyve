package org.skyve.impl.bind.gate;

import java.util.List;
import java.util.Set;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The gate: {@link ExpressionParser} for the syntax, then {@link ExpressionTyper} for the names and types.
 *
 * <p>{@link #check} never throws: a {@link GateSyntaxException} becomes the result's problem. The parser
 * bounds its nesting and the typer walks binary chains in a loop, so neither needs more stack than the parser allows. In
 * {@link GateContext.Mode#METADATA} a text the gate cannot parse is accepted as {@link GateType#UNKNOWN}, with no
 * warning: full EL stays for metadata.
 *
 * <p>A fix is offered only when it holds: the whole corrected expression is parsed and accepted in the same context
 * (or, when not every problem has a fix, each replacement still parses); otherwise the problems are given without
 * fixes. Typing is cheap, so the second check costs about what the first did.
 *
 * <p>Threading: thread-safe and stateless; each check uses its own typer.
 */
final class DefaultExpressionGate implements ExpressionGate {
	/** The one instance. */
	static final DefaultExpressionGate INSTANCE = new DefaultExpressionGate();

	/**
	 * Disallows other instances: the gate is stateless, so {@link #INSTANCE} serves everyone.
	 */
	private DefaultExpressionGate() {
	}

	/**
	 * {@inheritDoc}
	 *
	 * <p>Complexity: O(n) in the text's length for the parse, then O(n) in the tree's nodes for the typing, apart from
	 * the metadata lookups of each name.
	 */
	@Override
	public @Nonnull GateResult check(@Nonnull String text, @Nonnull GateContext context) {
		boolean metadata = (context.mode() == GateContext.Mode.METADATA);
		Node root;
		try {
			root = ExpressionParser.parse(text);
		}
		catch (GateSyntaxException e) {
			return metadata ? GateResult.accept(GateType.UNKNOWN) : GateResult.refuse(List.of(e.getProblem()));
		}
		ExpressionTyper.Nested typed = ExpressionTyper.typeOffering(text, root, context, true);
		GateResult result = typed.result();
		if (fixesHold(text, context, result, typed.fixed())) {
			return result;
		}
		return ExpressionTyper.typeOffering(text, root, context, false).result();
	}

	/**
	 * Tells whether the fixes a result offers hold: the whole corrected expression, when every problem has one, is
	 * accepted in the same context; otherwise each problem's replacement, put in the text alone, still parses. An
	 * operand's span leaves out its parentheses, so a fix that would need them is caught here, never offered.
	 *
	 * @param text the expression
	 * @param context the context
	 * @param result its result
	 * @param fixed the whole corrected expression, or {@code null} when not every problem has a fix
	 * @return {@code true} when the result can be given as it is
	 */
	private static boolean fixesHold(@Nonnull String text, @Nonnull GateContext context, @Nonnull GateResult result, @Nullable String fixed) {
		try {
			if (fixed != null) {
				Node root = ExpressionParser.parse(fixed);
				return ExpressionTyper.typeOffering(fixed, root, context, false).result().problems().isEmpty();
			}
			for (GateProblem problem : result.problems()) {
				String replacement = problem.replacement();
				if (replacement != null) {
					int offset = problem.offset();
					ExpressionParser.parse(text.substring(0, offset) + replacement + text.substring(offset + problem.length()));
				}
			}
			return true;
		}
		catch (@SuppressWarnings("unused") GateSyntaxException e) {
			return false;
		}
	}

	/**
	 * {@inheritDoc}
	 *
	 * <p>Lists attribute names, enumeration constants and condition names, then the methods of the type's allow-list
	 * and, but in the task mode, the methods the application registered for a bean or Java value.
	 */
	@Override
	public @Nonnull List<String> members(@Nonnull GateType receiver, @Nonnull GateContext context) {
		return ExpressionTyper.members(receiver, context);
	}

	@Override
	public @Nonnull Set<String> functions() {
		return GateFunctions.names();
	}
}
