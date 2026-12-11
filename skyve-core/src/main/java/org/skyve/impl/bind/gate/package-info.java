/**
 * The EL gate: Skyve's own tokenizer, parser and typer for a strict subset of EL, run in front of EL for expressions
 * that people and agents type rather than developers (agent tasks and user-entered <code>{el:}</code> and
 * <code>{rtel:}</code>), and over metadata expressions as warnings.
 *
 * <p>What the gate accepts is handed to EL unchanged, so it means exactly what it means in EL. What it refuses is
 * reported as {@link org.skyve.impl.bind.gate.GateProblem}s that say where the problem is, what was found, what was
 * expected and how to write it instead. The entry point is {@link org.skyve.impl.bind.gate.ExpressionGate}.
 *
 * <p>Internal use only.
 */
package org.skyve.impl.bind.gate;
