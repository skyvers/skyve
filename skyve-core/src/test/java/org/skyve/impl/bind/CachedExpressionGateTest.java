package org.skyve.impl.bind;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Set;

import org.junit.jupiter.api.Test;
import org.skyve.impl.bind.gate.ExpressionGate;
import org.skyve.impl.bind.gate.GateContext;
import org.skyve.impl.bind.gate.GateProblem;
import org.skyve.impl.bind.gate.GateResult;
import org.skyve.impl.bind.gate.GateRules;
import org.skyve.impl.bind.gate.GateType;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.controller.AllowedMethods;
import org.skyve.metadata.customer.Customer;

import jakarta.annotation.Nonnull;

/**
 * Probes {@link CachedExpressionGate}: a result is kept by the text and every part of the context, the cache is
 * bounded with the least recently used result dropped first, nothing is kept in dev mode or for a text longer than the
 * gate allows, and members and functions are the gate's.
 */
@SuppressWarnings("static-method")
class CachedExpressionGateTest {
	/**
	 * A gate that records each check it is asked for, and answers a new result each time.
	 */
	private static final class CountingGate implements ExpressionGate {
		private final List<String> checked = new ArrayList<>();

		@Override
		public @Nonnull GateResult check(@Nonnull String text, @Nonnull GateContext context) {
			checked.add(text);
			return GateResult.accept(GateType.STRING);
		}

		@Override
		public @Nonnull List<String> members(@Nonnull GateType receiver, @Nonnull GateContext context) {
			return List.of("member");
		}

		@Override
		public @Nonnull Set<String> functions() {
			return Set.of("function");
		}
	}

	@Test
	void aResultIsKeptByTheTextAndEveryPartOfTheContext() {
		CountingGate counting = new CountingGate();
		CachedExpressionGate gate = new CachedExpressionGate(counting);
		Customer customer = customer("c");
		DocumentImpl document = new DocumentImpl();
		GateContext context = GateContext.data(customer, document, null);
		GateResult first = gate.check("bean.text", context);
		GateResult again = gate.check("bean.text", GateContext.data(customer("c"), document, null));
		assertAll(() -> assertSame(first, again, "the same text and context, a customer of the same name"),
					() -> assertEquals(List.of("bean.text"), counting.checked, "checked once"));
		gate.check("bean.other", context);
		gate.check("bean.text", GateContext.data(customer("d"), document, null));
		gate.check("bean.text", GateContext.data(customer, new DocumentImpl(), null));
		gate.check("bean.text", GateContext.data(customer, document, GateType.BOOLEAN));
		gate.check("bean.text", GateContext.metadata(customer, document, null));
		gate.check("bean.text", GateContext.task(customer, Map.of("amount", GateType.LONG), null));
		gate.check("bean.text", GateContext.task(customer, Map.of("amount", GateType.STRING), null));
		gate.check("bean.text", GateContext.data(null, null, null));
		assertEquals(9, counting.checked.size(), "each text, customer, document, target, mode and names is checked: " + counting.checked);
	}

	/**
	 * A class whose one method {@link #aResultIsCheckedAgainWhenTheApplicationAllowsAMethod()} allows.
	 */
	public static final class Lately {
		/**
		 * A method allowed after a check is kept.
		 *
		 * @return	nothing of note
		 */
		public String lately() {
			return "lately";
		}
	}

	@Test
	void aResultIsCheckedAgainWhenTheApplicationAllowsAMethod() {
		CountingGate counting = new CountingGate();
		CachedExpressionGate gate = new CachedExpressionGate(counting);
		GateContext context = GateContext.data(null, null, null);
		gate.check("bean.lately()", context);
		gate.check("bean.lately()", context);
		int before = counting.checked.size();
		AllowedMethods.allow(Lately.class, "lately");
		gate.check("bean.lately()", context);
		gate.check("bean.lately()", context);
		assertAll(() -> assertEquals(1, before, "kept before"),
					() -> assertEquals(2, counting.checked.size(), "checked again once the version changed, then kept"));
	}

	@Test
	void theLeastRecentlyUsedResultIsDroppedBeyondTheBound() {
		CountingGate counting = new CountingGate();
		CachedExpressionGate gate = new CachedExpressionGate(counting);
		GateContext context = GateContext.data(null, null, null);
		gate.check("0", context);
		gate.check("1", context);
		for (int i = 2; i <= CachedExpressionGate.MAX_ENTRIES; i++) {
			gate.check(String.valueOf(i), context);
			gate.check("0", context); // used again, so it stays
		}
		int checks = counting.checked.size();
		gate.check("0", context);
		gate.check("1", context);
		assertAll(() -> assertEquals(CachedExpressionGate.MAX_ENTRIES + 1, checks, "each distinct text checked once"),
					() -> assertEquals(String.valueOf(1), counting.checked.get(counting.checked.size() - 1), "the least recently used was dropped and checked again"),
					() -> assertEquals(checks + 1, counting.checked.size(), "the recently used one was kept"));
	}

	/**
	 * A text longer than {@link CachedExpressionGate#MAX_TEXT_LENGTH} characters is checked each time and never kept,
	 * and one at the bound is kept; the bound is the gate's own, which refuses a text one longer as too long, and not
	 * a text at the bound.
	 */
	@Test
	void aTextLongerThanTheGateAllowsIsNotKept() {
		CountingGate counting = new CountingGate();
		CachedExpressionGate gate = new CachedExpressionGate(counting);
		GateContext context = GateContext.data(null, null, null);
		String atTheBound = "1" + " ".repeat(CachedExpressionGate.MAX_TEXT_LENGTH - 1);
		String overTheBound = atTheBound + ' ';
		gate.check(overTheBound, context);
		gate.check(overTheBound, context);
		gate.check(atTheBound, context);
		gate.check(atTheBound, context);
		ExpressionGate real = ExpressionGate.get();
		assertAll(() -> assertEquals(3, counting.checked.size(), "the longer text checked each time, the other once"),
					() -> assertEquals(List.of(GateRules.TOO_LONG), rules(real.check(overTheBound, context)), "the gate's own limit"),
					() -> assertEquals(List.of(), rules(real.check(atTheBound, context)), "the gate's own limit"));
	}

	/**
	 * Returns the rules of a result's problems.
	 *
	 * @param result	the result
	 * @return	the rules, in order
	 */
	private static List<String> rules(GateResult result) {
		return result.problems().stream().map(GateProblem::rule).toList();
	}

	@Test
	void nothingIsKeptInDevMode() {
		boolean devMode = UtilImpl.DEV_MODE;
		UtilImpl.DEV_MODE = true;
		try {
			CountingGate counting = new CountingGate();
			CachedExpressionGate gate = new CachedExpressionGate(counting);
			GateContext context = GateContext.data(null, null, null);
			gate.check("bean.text", context);
			gate.check("bean.text", context);
			assertEquals(2, counting.checked.size());
		}
		finally {
			UtilImpl.DEV_MODE = devMode;
		}
	}

	@Test
	void membersAndFunctionsAreTheGates() {
		CachedExpressionGate gate = new CachedExpressionGate(new CountingGate());
		assertAll(() -> assertEquals(List.of("member"), gate.members(GateType.STRING, GateContext.data(null, null, null))),
					() -> assertEquals(Set.of("function"), gate.functions()));
	}

	private static @Nonnull Customer customer(@Nonnull String name) {
		Customer result = mock(Customer.class);
		when(result.getName()).thenReturn(name);
		return result;
	}
}
