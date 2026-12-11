package org.skyve.impl.bind.gate;

import java.util.List;
import java.util.Set;

import jakarta.annotation.Nonnull;

/**
 * The gate: {@link ExpressionParser} for the syntax, then the typer.
 *
 * <p>Seam stub: accepts every expression as {@link GateType#UNKNOWN}, lists no members and no functions. The typer's
 * stream replaces it.
 */
final class DefaultExpressionGate implements ExpressionGate {
	/** The one instance. */
	static final DefaultExpressionGate INSTANCE = new DefaultExpressionGate();

	private DefaultExpressionGate() {
		// one instance
	}

	@Override
	public @Nonnull GateResult check(@Nonnull String text, @Nonnull GateContext context) {
		return GateResult.accept(GateType.UNKNOWN);
	}

	@Override
	public @Nonnull List<String> members(@Nonnull GateType receiver, @Nonnull GateContext context) {
		return List.of();
	}

	@Override
	public @Nonnull Set<String> functions() {
		return Set.of();
	}
}
