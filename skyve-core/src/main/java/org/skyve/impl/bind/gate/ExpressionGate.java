package org.skyve.impl.bind.gate;

import java.util.List;
import java.util.Set;

import jakarta.annotation.Nonnull;

/**
 * The gate in front of EL: checks an expression's syntax against the subset of EL it accepts, and types it against
 * metadata. What it accepts is handed to EL unchanged.
 */
public interface ExpressionGate {
	/**
	 * Returns the gate.
	 *
	 * @return the gate; never {@code null}
	 */
	static @Nonnull ExpressionGate get() {
		return DefaultExpressionGate.INSTANCE;
	}

	/**
	 * Checks an expression.
	 *
	 * @param text the expression without its prefix or braces, as EL would get it between <code>${</code> and
	 * 			<code>}</code>
	 * @param context what to check it against
	 * @return the result's type and the problems found; never {@code null}
	 */
	@Nonnull GateResult check(@Nonnull String text, @Nonnull GateContext context);

	/**
	 * Lists what an expression may name after a value of a type and a dot, for completion: a bean's attributes and the
	 * methods of the type's allow-list. Nothing is evaluated.
	 *
	 * @param receiver the type of the value before the dot
	 * @param context the context the expression is checked in
	 * @return attribute names as they are, and method names followed by {@code (}, in a stable order; empty when the type
	 * 			has none
	 */
	@Nonnull List<String> members(@Nonnull GateType receiver, @Nonnull GateContext context);

	/**
	 * Lists the names of the functions the gate allows, in the default namespace.
	 *
	 * @return the names, such as {@code daysBetween}; never {@code null}
	 */
	@Nonnull Set<String> functions();
}
