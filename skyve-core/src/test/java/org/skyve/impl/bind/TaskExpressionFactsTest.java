package org.skyve.impl.bind;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;

import java.math.BigDecimal;
import java.util.List;
import java.util.Map;

import org.junit.jupiter.api.Test;
import org.skyve.domain.types.Decimal2;

import jakarta.annotation.Nonnull;
import jakarta.el.ELContext;
import jakarta.el.ELManager;
import jakarta.el.ELProcessor;
import jakarta.el.ELResolver;
import jakarta.el.FunctionMapper;
import jakarta.el.ImportHandler;
import jakarta.el.VariableMapper;

/**
 * Settles, by running Jakarta EL 6 (Expressly 6), the facts the task expression rules rest on (plan phase 3, "Facts to
 * settle by running", items 1 and 2): what the data mode's resolver alone lets through, how a map-backed {@code bean}
 * reads dotted keys, and how EL computes with decimals. Each assertion pins today's behaviour of the library, so that a
 * change in it shows up here.
 */
@SuppressWarnings("static-method")
class TaskExpressionFactsTest {
	/**
	 * Evaluates an expression through the data mode's resolver only, without the lexical check that runs before parsing.
	 *
	 * @param expression the expression without <code>${}</code>
	 * @return the value
	 */
	private static Object resolverOnly(@Nonnull String expression) {
		ELProcessor processor = new ELProcessor();
		ELContext original = processor.getELManager().getELContext();
		ELContext context = new ResolverOnlyContext(original, new DataELResolver(original.getELResolver(), expression, false));
		return ELManager.getExpressionFactory().createValueExpression(context, "${" + expression + '}', Object.class).getValue(context);
	}

	/**
	 * A context whose resolver is the data mode's, as the data context is, so that the resolver sees every resolution.
	 */
	private static final class ResolverOnlyContext extends ELContext {
		private final ELContext original;
		private final ELResolver resolver;

		private ResolverOnlyContext(@Nonnull ELContext original, @Nonnull ELResolver resolver) {
			this.original = original;
			this.resolver = resolver;
		}

		@Override
		public ELResolver getELResolver() {
			return resolver;
		}

		@Override
		public FunctionMapper getFunctionMapper() {
			return original.getFunctionMapper();
		}

		@Override
		public VariableMapper getVariableMapper() {
			return original.getVariableMapper();
		}

		@Override
		public ImportHandler getImportHandler() {
			return original.getImportHandler();
		}
	}

	/**
	 * Fact 1: a statement separator and a lambda call are evaluated inside the syntax tree, where no resolver is asked,
	 * so the resolver's rules alone let both through and only a lexical check before parsing refuses them; a
	 * self-applying lambda then overflows the stack, an {@link Error} that {@code catch (Exception)} does not catch.
	 */
	@Test
	void separatorsAndLambdasPassTheResolverAlone() {
		assertAll(() -> assertEquals(Long.valueOf(2), resolverOnly("1; 2")),
					() -> assertEquals(Long.valueOf(3), resolverOnly("(a -> a + 1)(2)")),
					() -> assertThrows(StackOverflowError.class, () -> resolverOnly("(f -> f(f))(f -> f(f))")));
	}

	/**
	 * Fact 1: stock EL reads a map's key one step at a time, so a flat map keyed by dotted binding gives
	 * {@code bean.a.b} nothing ({@code bean.a} is a missing key, so {@code null}), and only the bracket form reads the
	 * dotted key; {@code empty} works on a list, and on a missing key, which it calls empty.
	 */
	@Test
	void aFlatMapIsNotWalkedByDots() {
		ELProcessor processor = new ELProcessor();
		processor.defineBean("bean", Map.of("a.b", Long.valueOf(1), "lines", List.of(), "rows", List.of(Map.of("x", "y"))));
		assertAll(() -> assertNull(processor.eval("bean.a.b")),
					() -> assertEquals(Long.valueOf(1), processor.eval("bean['a.b']")),
					() -> assertEquals(Boolean.TRUE, processor.eval("empty bean.lines")),
					() -> assertEquals(Boolean.FALSE, processor.eval("empty bean.rows")),
					() -> assertEquals(Boolean.TRUE, processor.eval("empty bean.missing")));
	}

	/**
	 * Fact 2: {@link BigDecimal} operands keep their precision and scale ({@code 0.1 + 0.2} is {@code 0.3}), and so does
	 * arithmetic with whole numbers ({@code 22.00 * 10 / 100} is {@code 2.20}); but a decimal literal is a
	 * {@link Double}, which EL turns into a {@code BigDecimal} by its binary value, and a Skyve {@code Decimal} is not a
	 * {@code BigDecimal}, so EL computes with it as a whole number when no operand is a {@code Double} or
	 * {@code BigDecimal}, and by its binary value beside a {@code BigDecimal}.
	 */
	@Test
	void decimalsKeepTheirScaleOnlyAsBigDecimals() {
		ELProcessor processor = new ELProcessor();
		processor.defineBean("x", new BigDecimal("0.1"));
		processor.defineBean("y", new BigDecimal("0.2"));
		processor.defineBean("amount", new BigDecimal("22.00"));
		processor.defineBean("half", new Decimal2("0.5"));
		processor.defineBean("tenth", new Decimal2("0.1"));
		assertAll(() -> assertEquals(new BigDecimal("0.3"), processor.eval("x + y")),
					() -> assertEquals(new BigDecimal("2.20"), processor.eval("amount * 10 / 100")),
					() -> assertEquals(Double.valueOf(0.1 + 0.2), processor.eval("0.1 + 0.2")),
					() -> assertEquals(new BigDecimal(0.1).multiply(new BigDecimal("22.00")), processor.eval("amount * 0.1")),
					() -> assertEquals(Long.valueOf(0), processor.eval("half + half")),
					() -> assertEquals(new BigDecimal("22.00").multiply(new BigDecimal(0.1)), processor.eval("amount * tenth")));
	}
}
