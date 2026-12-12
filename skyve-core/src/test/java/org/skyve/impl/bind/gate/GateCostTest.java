package org.skyve.impl.bind.gate;

import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.IOException;
import java.lang.reflect.Proxy;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

import org.junit.jupiter.api.Test;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;

/**
 * Measures the cost of typing a typical template expression, and of the whole check (parse, type, and re-check of
 * an offered fix), against checklist 15's target of under 50 µs per check, on a warmed loop, and writes the numbers
 * to {@code target/gate-cost.txt}. The bound asserted is far above the target, so that only a
 * real regression fails it, under load too.
 */
class GateCostTest {
	/** Typical expressions of templates, conditions and tasks. */
	private static final List<String> TYPICAL = List.of("bean.rate.add(bean.amount).greaterThan(0) and bean.status == 'open'",
														"format(bean.due, 'd MMM yyyy') += ' ' += bean.contact.name",
														"empty bean.amount ? Decimal2.ZERO : bean.amount.multiply(newDecimal2(bean.quantity))",
														"sum(bean.lines, 'amount')",
														"daysBetween(bean.due, today()) > 30",
														"bean.nmae");

	/** The checks to warm up with, then the checks to time. */
	private static final int WARM = 20_000;
	private static final int TIMED = 50_000;

	@Test
	@SuppressWarnings("static-method")
	void typingIsCheap() throws IOException {
		GateFixture fixture = new GateFixture();
		Map<String, Document> documents = Map.of("Order", fixture.order, "Contact", fixture.contact, "Line", fixture.line);
		// plain proxies, as cheap as the customer's own maps, not Mockito mocks, whose calls would dominate the time
		Module module = (Module) Proxy.newProxyInstance(Module.class.getClassLoader(), new Class<?>[] {Module.class},
														(proxy, method, arguments) -> "getDocument".equals(method.getName()) ? documents.get(arguments[1]) : null);
		Customer customer = (Customer) Proxy.newProxyInstance(Customer.class.getClassLoader(), new Class<?>[] {Customer.class},
																(proxy, method, arguments) -> "getModule".equals(method.getName()) ? module : null);
		GateContext data = GateContext.data(customer, fixture.order, null);
		List<Node> trees = new ArrayList<>();
		for (String text : TYPICAL) {
			trees.add(ExpressionParser.parse(text));
		}
		int size = TYPICAL.size();
		for (int i = 0; i < WARM; i++) {
			ExpressionTyper.type(TYPICAL.get(i % size), trees.get(i % size), data);
		}
		StringBuilder report = new StringBuilder(512);
		long all = 0;
		for (int e = 0; e < size; e++) {
			String text = TYPICAL.get(e);
			Node tree = trees.get(e);
			int problems = 0;
			long start = System.nanoTime();
			for (int i = 0; i < TIMED; i++) {
				problems = ExpressionTyper.type(text, tree, data).problems().size();
			}
			long elapsed = System.nanoTime() - start;
			all += elapsed;
			report.append(String.format("%8.2f us  %d problems  %s%n", Double.valueOf(elapsed / 1000.0 / TIMED), Integer.valueOf(problems), text));
		}
		double micros = all / 1000.0 / TIMED / size;
		report.append(String.format("%8.2f us  mean per typing, %d typings of each expression after %d warm-up typings%n",
									Double.valueOf(micros), Integer.valueOf(TIMED), Integer.valueOf(WARM)));
		// the whole check: parse, type, and re-check an offered fix
		ExpressionGate gate = ExpressionGate.get();
		for (int i = 0; i < WARM; i++) {
			gate.check(TYPICAL.get(i % size), data);
		}
		long checks = 0;
		for (String text : TYPICAL) {
			long start = System.nanoTime();
			for (int i = 0; i < TIMED; i++) {
				gate.check(text, data);
			}
			long elapsed = System.nanoTime() - start;
			checks += elapsed;
			report.append(String.format("%8.2f us  whole check  %s%n", Double.valueOf(elapsed / 1000.0 / TIMED), text));
		}
		double checkMicros = checks / 1000.0 / TIMED / size;
		report.append(String.format("%8.2f us  mean per whole check (parse, type, fix re-check)%n", Double.valueOf(checkMicros)));
		Files.writeString(Path.of("target", "gate-cost.txt"), report.toString(), StandardCharsets.UTF_8);
		assertTrue(micros < 500, micros + " microseconds per typing");
		assertTrue(checkMicros < 500, checkMicros + " microseconds per check");
	}
}
