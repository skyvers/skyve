package org.skyve.impl.bind;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.lang.reflect.Field;
import java.util.Map;
import java.util.TreeMap;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.FutureTask;
import java.util.concurrent.TimeUnit;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.domain.DynamicBean;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.user.User;

import jakarta.el.ELContext;
import jakarta.el.ELException;
import jakarta.el.ELManager;
import jakarta.el.ExpressionFactory;
import jakarta.el.MethodExpression;
import jakarta.el.ValueExpression;

/**
 * The EL implementation's self-test ({@link ExpressionSelfTest}): Expressly, which Skyve ships,
 * passes it; an implementation that disagrees on one behaviour fails it with one error naming the implementation and
 * the probes, after which the gate refuses every expression from data or a task while metadata EL still evaluates; and
 * a run that agrees clears the failure. The probes are the self-test's own: these tests do not read them.
 */
class ExpressionSelfTestTest {
	/**
	 * An EL implementation with no {@code +=}, as EL 2.2 had none: it refuses to parse any text that uses it, and is
	 * Expressly otherwise.
	 */
	private static final class NoConcatenationFactory extends ExpressionFactory {
		private final ExpressionFactory expressly = ELManager.getExpressionFactory();

		@Override
		public ValueExpression createValueExpression(ELContext context, String expression, Class<?> expectedType) {
			if (expression.contains("+=")) {
				throw new ELException("Encountered \"+=\"");
			}
			return expressly.createValueExpression(context, expression, expectedType);
		}

		@Override
		public ValueExpression createValueExpression(Object instance, Class<?> expectedType) {
			return expressly.createValueExpression(instance, expectedType);
		}

		@Override
		public MethodExpression createMethodExpression(ELContext context, String expression, Class<?> expectedReturnType, Class<?>[] expectedParamTypes) {
			return expressly.createMethodExpression(context, expression, expectedReturnType, expectedParamTypes);
		}

		@Override
		public <T> T coerceToType(Object obj, Class<T> targetType) {
			return expressly.coerceToType(obj, targetType);
		}
	}

	/**
	 * An EL implementation that gets every probe wrong: it refuses to parse anything, or it parses everything and fails
	 * when it runs. It is Expressly otherwise.
	 */
	private static final class WrongFactory extends ExpressionFactory {
		private final ExpressionFactory expressly = ELManager.getExpressionFactory();
		private final boolean parses;

		/**
		 * Creates the factory.
		 *
		 * @param parses {@code true} to parse everything and fail when it runs, {@code false} to parse nothing
		 */
		WrongFactory(boolean parses) {
			this.parses = parses;
		}

		@Override
		public ValueExpression createValueExpression(ELContext context, String expression, Class<?> expectedType) {
			if (! parses) {
				throw new ELException("Encountered nothing it parses");
			}
			return expressly.createValueExpression(context, "${x.noSuchMethod()}", expectedType);
		}

		@Override
		public ValueExpression createValueExpression(Object instance, Class<?> expectedType) {
			return expressly.createValueExpression(instance, expectedType);
		}

		@Override
		public MethodExpression createMethodExpression(ELContext context, String expression, Class<?> expectedReturnType, Class<?>[] expectedParamTypes) {
			return expressly.createMethodExpression(context, expression, expectedReturnType, expectedParamTypes);
		}

		@Override
		public <T> T coerceToType(Object obj, Class<T> targetType) {
			return expressly.coerceToType(obj, targetType);
		}
	}

	/**
	 * An EL implementation that parses nothing, and that holds its first parse until it is released, so that a test can
	 * read the self-test's state while a run is under way.
	 */
	private static final class HeldFactory extends ExpressionFactory {
		private final ExpressionFactory expressly = ELManager.getExpressionFactory();
		private final CountDownLatch entered = new CountDownLatch(1);
		private final CountDownLatch release = new CountDownLatch(1);

		@Override
		public ValueExpression createValueExpression(ELContext context, String expression, Class<?> expectedType) {
			entered.countDown();
			try {
				if (! release.await(10, TimeUnit.SECONDS)) {
					throw new IllegalStateException("The held run was never released");
				}
			}
			catch (InterruptedException e) {
				Thread.currentThread().interrupt();
				throw new IllegalStateException("The held run was interrupted", e);
			}
			throw new ELException("Encountered nothing it parses");
		}

		@Override
		public ValueExpression createValueExpression(Object instance, Class<?> expectedType) {
			return expressly.createValueExpression(instance, expectedType);
		}

		@Override
		public MethodExpression createMethodExpression(ELContext context, String expression, Class<?> expectedReturnType, Class<?>[] expectedParamTypes) {
			return expressly.createMethodExpression(context, expression, expectedReturnType, expectedParamTypes);
		}

		@Override
		public <T> T coerceToType(Object obj, Class<T> targetType) {
			return expressly.coerceToType(obj, targetType);
		}
	}

	@BeforeEach
	@SuppressWarnings("static-method") // JUnit calls instance methods
	void bindPersistence() throws Exception {
		AbstractPersistence persistence = mock(AbstractPersistence.class);
		User user = mock(User.class);
		Customer customer = mock(Customer.class);
		when(user.getCustomer()).thenReturn(customer);
		when(persistence.getUser()).thenReturn(user);
		when(persistence.getStash()).thenReturn(new TreeMap<>());
		ThreadLocalPersistenceTestUtil.setThreadLocalPersistence(persistence);
	}

	@AfterEach
	@SuppressWarnings("static-method") // JUnit calls instance methods
	void unbindPersistence() throws Exception {
		// whatever a test ran, Expressly passes again, so no other test sees a failure
		ExpressionSelfTest.run(ELManager.getExpressionFactory());
		ThreadLocalPersistenceTestUtil.clearThreadLocalPersistence();
	}

	/**
	 * Expressly 6, the implementation Skyve ships, agrees with every probe, so nothing is refused for it.
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit runs instance methods
	void expresslyPasses() {
		int logged = ExpressionSelfTest.errorsLogged();
		String error = ExpressionSelfTest.run(ELManager.getExpressionFactory());
		assertAll(() -> assertNull(error),
					() -> assertEquals(logged, ExpressionSelfTest.errorsLogged(), "no error logged"),
					() -> assertNull(ExpressionSelfTest.failure()),
					() -> assertEquals(Long.valueOf(2), new ELExpressionEvaluator(true).evaluateDataWithoutPrefixOrSuffix("1 + 1", null)));
	}

	/**
	 * An implementation that disagrees with one behaviour fails the self-test with one error, which names its class, its
	 * version and the probes it disagrees with; from then on the gate refuses every expression from data or a task,
	 * saying why, and metadata EL still evaluates; a run that agrees clears the failure.
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit runs instance methods
	void aDisagreeingImplementationRefusesDataAndTaskButNotMetadata() {
		int logged = ExpressionSelfTest.errorsLogged();
		String error = ExpressionSelfTest.run(new NoConcatenationFactory());
		ELExpressionEvaluator evaluator = new ELExpressionEvaluator(true);
		DynamicBean bean = new DynamicBean("test", "Data", new java.util.HashMap<>());
		String why = "is refused in text from data: the server's EL implementation failed Skyve's expression self-test at startup (see the server log)";
		String whyInTask = "is refused in a task expression: the server's EL implementation failed Skyve's expression self-test at startup";
		assertAll(() -> assertTrue((error != null) && error.startsWith("The EL implementation " + NoConcatenationFactory.class.getName() + " (version unknown) disagrees with "), error),
					() -> assertTrue((error != null) && error.contains("`'a' += 'b' += 'c'` refused where Expressly 6 gave abc (String)"), error),
					() -> assertSame(error, ExpressionSelfTest.failure(), "the error is the failure"),
					() -> assertEquals(logged + 1, ExpressionSelfTest.errorsLogged(), "the error is logged once"),
					() -> assertTrue(assertThrows(RefusedExpressionException.class,
													() -> evaluator.evaluateDataWithoutPrefixOrSuffix("1 + 1", null)).getReason().contains(why)),
					() -> assertTrue(String.valueOf(evaluator.validateDataWithoutPrefixOrSuffix("1 + 1", null, null, null, null)).contains(why)),
					() -> assertTrue(assertThrows(RefusedExpressionException.class,
													() -> TaskExpressionEvaluator.evaluate("{el:1 + 1}", Map.of(), Map.of())).getReason().contains(whyInTask)),
					() -> assertEquals(Long.valueOf(2), evaluator.evaluateWithoutPrefixOrSuffix("1 + 1", bean), "metadata EL"),
					() -> assertEquals("plain text", TaskExpressionEvaluator.evaluate("plain text", Map.of(), Map.of()), "no expression"));
		assertAll(() -> assertNull(ExpressionSelfTest.run(ELManager.getExpressionFactory())),
					() -> assertNull(ExpressionSelfTest.failure()),
					() -> assertEquals(Long.valueOf(2), evaluator.evaluateDataWithoutPrefixOrSuffix("1 + 1", null)));
	}

	/**
	 * A self-test that never ran is not read as passed: the first expression from data runs it, once, through the
	 * default expression factory, and the failure it reads is that run's, not one left from before. The test forgets
	 * a failing run, as though startup had never run the self-test.
	 *
	 * @throws Exception	never: reflection on the self-test's state
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit runs instance methods
	void aSelfTestThatNeverRanRunsOnFirstUse() throws Exception {
		Field ran = ExpressionSelfTest.class.getDeclaredField("ran");
		ran.setAccessible(true);
		String stale = ExpressionSelfTest.run(new WrongFactory(false));
		ran.setBoolean(null, false);
		ELExpressionEvaluator evaluator = new ELExpressionEvaluator(true);
		assertAll(() -> assertTrue((stale != null) && stale.contains(" refused where Expressly 6 "), stale),
					() -> assertEquals(Long.valueOf(2), evaluator.evaluateDataWithoutPrefixOrSuffix("1 + 1", null), "the self-test ran on first use and passed"),
					() -> assertTrue(ran.getBoolean(null), "it ran"),
					() -> assertNull(ExpressionSelfTest.failure()));
	}

	/**
	 * A thread that reads the failure while the first run is under way waits for that run and reads its error; it does
	 * not run the self-test again, nor read the run as passed before its failure is published. The test forgets a passing
	 * run, starts a failing run that is held at its first probe, reads the failure from another thread, and releases the
	 * run once that thread waits or has finished.
	 *
	 * @throws Exception	never: reflection on the self-test's state, and the two threads' results
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit runs instance methods
	void aReadDuringTheFirstRunWaitsForItsFailure() throws Exception {
		Field ran = ExpressionSelfTest.class.getDeclaredField("ran");
		ran.setAccessible(true);
		ran.setBoolean(null, false);
		HeldFactory held = new HeldFactory();
		FutureTask<String> run = new FutureTask<>(() -> ExpressionSelfTest.run(held));
		FutureTask<String> read = new FutureTask<>(ExpressionSelfTest::failure);
		Thread runner = new Thread(run, "self-test run");
		Thread reader = new Thread(read, "self-test read");
		try {
			runner.start();
			// the read must start while the run is under way, so wait until the run reaches its first probe
			assertTrue(held.entered.await(10, TimeUnit.SECONDS), "the run reached its first probe");
			reader.start();
			// release the run only once the read is waiting for it, or has finished without waiting, as it did when the
			// read ran its own self-test; releasing sooner would let the read arrive after the run and prove nothing
			long deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(10);
			Thread.State state = reader.getState();
			while ((state != Thread.State.BLOCKED) && (state != Thread.State.TERMINATED)) {
				assertTrue(System.nanoTime() < deadline, "the read waited or finished, not " + state);
				Thread.onSpinWait();
				state = reader.getState();
			}
		}
		finally {
			held.release.countDown();
		}
		String error = run.get(10, TimeUnit.SECONDS);
		String failure = read.get(10, TimeUnit.SECONDS);
		assertAll(() -> assertTrue((error != null) && error.contains(" refused where Expressly 6 "), error),
					() -> assertSame(error, failure, "the read waited for the run and read its error"));
	}

	/**
	 * The error says what each disagreeing probe did and what Expressly does: an implementation that parses nothing
	 * refuses what Expressly parses or evaluates, and one that fails every evaluation fails where Expressly refuses or
	 * gives a value; only the first three probes are named.
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit runs instance methods
	void theErrorDescribesEachDisagreement() {
		String refusesAll = ExpressionSelfTest.run(new WrongFactory(false));
		String failsAll = ExpressionSelfTest.run(new WrongFactory(true));
		assertAll(() -> assertTrue((refusesAll != null) && refusesAll.contains(" refused where Expressly 6 "), refusesAll),
					() -> assertTrue((refusesAll != null) && (refusesAll.split("` refused where Expressly 6 ").length == 4), "three probes named: " + refusesAll),
					() -> assertTrue((failsAll != null) && failsAll.contains(" failed with jakarta.el."), failsAll),
					() -> assertSame(failsAll, ExpressionSelfTest.failure(), "the last run's error"));
	}
}
