package org.skyve.impl.bind.gate;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.ArrayList;
import java.util.List;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import org.junit.jupiter.api.function.Executable;
import org.skyve.impl.bind.FixRunner;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Checks expressions with the typer, on trees {@link ExpressionParser} builds, for the gate's tests.
 */
final class Typing {
	/** The whole corrected expression at the end of a message. */
	private static final Pattern WHOLE = Pattern.compile(" Write `(.*)`\\.$");

	private Typing() {
		// static methods only
	}

	/**
	 * Types an expression.
	 *
	 * @param text the expression
	 * @param context the context
	 * @return the result
	 */
	static @Nonnull GateResult check(@Nonnull String text, @Nonnull GateContext context) {
		return ExpressionTyper.type(text, ExpressionParser.parse(text), context);
	}

	/**
	 * Asserts that an expression is accepted with a type.
	 *
	 * @param text the expression
	 * @param context the context
	 * @param type the type, or {@code null} not to check it
	 * @return the assertion, named by the expression
	 */
	static @Nonnull Executable accepted(@Nonnull String text, @Nonnull GateContext context, @Nullable GateType type) {
		return () -> {
			GateResult result = check(text, context);
			assertAll(text, () -> assertEquals(List.of(), messages(result), text), () -> {
				if (type != null) {
					assertEquals(type, result.type(), text);
				}
			});
		};
	}

	/**
	 * Asserts that an expression has exactly one problem, with a rule and a message.
	 *
	 * @param text the expression
	 * @param context the context
	 * @param rule the rule
	 * @param message the message
	 * @return the assertion, named by the expression
	 */
	static @Nonnull Executable refused(@Nonnull String text, @Nonnull GateContext context, @Nonnull String rule, @Nonnull String message) {
		return problems(text, context, rule, message);
	}

	/**
	 * Asserts an expression's problems, in order.
	 *
	 * @param text the expression
	 * @param context the context
	 * @param rulesAndMessages each problem's rule then its message
	 * @return the assertion, named by the expression
	 */
	static @Nonnull Executable problems(@Nonnull String text, @Nonnull GateContext context, @Nonnull String... rulesAndMessages) {
		return () -> {
			GateResult result = check(text, context);
			List<String> expected = new ArrayList<>();
			for (int i = 0; i < rulesAndMessages.length; i += 2) {
				expected.add(rulesAndMessages[i] + ": " + rulesAndMessages[i + 1]);
			}
			assertEquals(expected, messages(result), text);
			assertFixAccepted(text, context, result);
		};
	}

	/**
	 * Asserts that an expression is refused with a whole corrected expression, and that the correction is accepted.
	 *
	 * @param text the expression
	 * @param context the context
	 * @param fixed the whole corrected expression
	 * @return the assertion, named by the expression
	 */
	static @Nonnull Executable fixed(@Nonnull String text, @Nonnull GateContext context, @Nonnull String fixed) {
		return () -> {
			GateResult result = check(text, context);
			List<GateProblem> problems = result.problems();
			assertFalse(problems.isEmpty(), text);
			Matcher matcher = WHOLE.matcher(problems.get(0).message());
			assertTrue(matcher.find(), text + ": " + problems.get(0).message());
			assertEquals(fixed, matcher.group(1), text);
			assertFixAccepted(text, context, result);
		};
	}

	/**
	 * Asserts that the whole corrected expression a result's messages offer, if any, is itself accepted in the same
	 * context, so that no fix is offered that the gate would refuse (a missing parenthesis, a fix that needs a fix).
	 *
	 * @param text the expression
	 * @param context the context
	 * @param result its result
	 */
	static void assertFixAccepted(@Nonnull String text, @Nonnull GateContext context, @Nonnull GateResult result) {
		List<GateProblem> problems = result.problems();
		if (problems.isEmpty()) {
			return;
		}
		String fixed = ExpressionTyper.typeOffering(text, ExpressionParser.parse(text), context, true).fixed();
		if (fixed != null) {
			GateResult again = check(fixed, context);
			assertEquals(List.of(), messages(again), text + " fixed as " + fixed);
			assertFixRuns(text, fixed, context);
		}
	}

	/**
	 * Asserts that a fix runs without throwing, through the evaluator of its context's mode with a real bean
	 * ({@link FixRunner}).
	 *
	 * @param text the expression
	 * @param fixed its whole corrected expression
	 * @param context the context
	 */
	private static void assertFixRuns(@Nonnull String text, @Nonnull String fixed, @Nonnull GateContext context) {
		try {
			FixRunner.run(fixed, context, FixtureSamples.sample(context.document()));
		}
		catch (Exception e) {
			Throwable cause = e;
			for (Throwable next = e.getCause(); next != null; next = next.getCause()) {
				cause = next;
			}
			throw new AssertionError(text + " fixed as " + fixed + " throws " + e + ", caused by " + cause, e);
		}
	}

	/**
	 * Lists a result's problems as {@code rule: message}.
	 *
	 * @param result the result
	 * @return the problems
	 */
	static @Nonnull List<String> messages(@Nonnull GateResult result) {
		List<String> list = new ArrayList<>();
		for (GateProblem problem : result.problems()) {
			list.add(problem.rule() + ": " + problem.message());
		}
		return list;
	}
}
