package org.skyve.impl.bind;

import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Objects;
import java.util.concurrent.atomic.AtomicInteger;

import org.skyve.util.logging.SkyveLoggerFactory;
import org.slf4j.Logger;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.el.ELContext;
import jakarta.el.ELManager;
import jakarta.el.ExpressionFactory;
import jakarta.el.FunctionMapper;
import jakarta.el.StandardELContext;
import jakarta.el.VariableMapper;

/**
 * The EL implementation's behavioural self-test. The EL gate was built to read text as Eclipse Expressly 6 parses and
 * evaluates it, so at startup a fixed set of probes runs once through the server's own {@link ExpressionFactory}, by its
 * public API only: texts Expressly parses or refuses, covering every point of the gate's reading where a parser may
 * disagree with it (the ternary's middle call, keywords after a dot, identifier characters,
 * string escapes, numbers, whitespace, {@code +=}, prefix operators, names, function forms, calls on anything, what may
 * follow a dot, a <code>}</code> that ends the wrapper, nesting, statements and assignments inside brackets, and chained
 * comparisons), and texts whose value shows the tree's shape (precedence, associativity, prefix chains, nested
 * {@code ?:}, {@code +=}, {@code empty} and {@code not}, calls on brackets).
 *
 * <p>When the factory disagrees with any probe, one error is logged naming the factory's class, its jar's manifest
 * version and the first probes it disagrees with, and from then on {@link #failure()} is the reason the gate refuses
 * every expression from data or a task ({@link ELExpressionEvaluator}); metadata EL is not affected and the application
 * starts. A run that agrees clears a failure.
 *
 * <p>Threading: {@link #run(ExpressionFactory)} runs once at startup, holding the class's lock; {@link #failure()} may
 * be read from any thread, and runs the self-test once itself under the same lock when no run has finished, so that a
 * thread arriving during the first run waits for its result. A run publishes its failure before it marks itself run,
 * both volatile, so a thread that sees the run finished sees its failure.
 */
public final class ExpressionSelfTest {
	private static final Logger LOGGER = SkyveLoggerFactory.getLogger(ExpressionSelfTest.class);

	/** The most disagreeing probes the error names. */
	private static final int NAMED = 3;

	/** A probe's expectation that the text does not parse. */
	private static final Object REFUSED = new Object() {
		@Override
		public String toString() {
			return "refused";
		}
	};

	/** A probe's expectation that the text parses. */
	private static final Object PARSES = new Object() {
		@Override
		public String toString() {
			return "parsed";
		}
	};

	/**
	 * The probes: each text with what Expressly 6.0.0 does with it, {@link #PARSES}, {@link #REFUSED}, or the value it
	 * gives with {@code t} true and {@code x} the text {@code x}.
	 */
	private static final Object[][] PROBES = {
		// the ternary's middle name with a call after it reads as a namespaced function
		{"a ? b : c(1)", REFUSED},
		{"a ? b : (c(1))", PARSES},
		// a keyword is no name after a dot
		{"bean.empty", REFUSED},
		{"bean.and", REFUSED},
		{"bean.instanceof", REFUSED},
		{"bean.nonempty", PARSES},
		// identifier characters are Expressly's own table, not Java's
		{"#a", PARSES},
		{"été", PARSES},
		{"€", REFUSED},
		{"ª", REFUSED},
		// a string escapes only a backslash and its own quote
		{"'a\\\"b'", REFUSED},
		{"'a\\nb'", REFUSED},
		{"'it\\'s'", "it's"},
		{"'a\\\\b'", "a\\b"},
		// numbers
		{"1.e2", Double.valueOf(100)},
		{"007", Long.valueOf(7)},
		{"1_000", REFUSED},
		{"0x1", REFUSED},
		{"1L", REFUSED},
		{"9223372036854775808", PARSES},
		// whitespace around a dot and a call's parenthesis, but no form feed
		{"x . length()", Integer.valueOf(1)},
		{"x\f.length()", REFUSED},
		// += is its own operator, between the comparisons and +
		{"'a' + = 'b'", REFUSED},
		{"'a' += 'b' += 'c'", "abc"},
		{"x += 1 + 2", "x3"},
		{"'a' += 'b' == 'ab'", Boolean.TRUE},
		// prefix operators bind tighter than every binary operator and chain, and there is no unary +
		{"- 2 - 2", Long.valueOf(-4)},
		{"!not t", Boolean.TRUE},
		{"not t == false", Boolean.TRUE},
		{"+1", REFUSED},
		// names lex by the longest match
		{"andy", PARSES},
		{"aand b", REFUSED},
		{"t and(t)", Boolean.TRUE},
		// function forms the gate refuses still parse
		{"a:f(1)", PARSES},
		{"f(1)(2)", PARSES},
		// calls on anything, but not a second argument list after a method call
		{"('abc').length()", Integer.valueOf(3)},
		{"'abc'.substring(1)", "bc"},
		{"a.b(c)(d)", REFUSED},
		// only a name follows a dot
		{"a.(b)", REFUSED},
		{"a.[b]", REFUSED},
		{"a.1", REFUSED},
		{"a?.b", REFUSED},
		// a } in a string is text, and one outside ends the wrapping ${
		{"'}'", "}"},
		{"1 } + 1", "1 + 1}"},
		// nesting as deep as the gate allows
		{"(".repeat(64) + "1" + ")".repeat(64), Long.valueOf(1)},
		// assignments, statements and lambdas parse inside brackets and arguments
		{"f(a = b)", PARSES},
		{"a[b; c]", PARSES},
		{"a[y -> y]", PARSES},
		// comparisons nest to the left
		{"a < b < c", PARSES},
		{"1 == 1 == t", Boolean.TRUE},
		// the shape of the tree, by value
		{"1 + 2 * 3", Long.valueOf(7)},
		{"10 - 4 - 3", Long.valueOf(3)},
		{"2 * 3 mod 4", Long.valueOf(2)},
		{"-(1 + 2)", Long.valueOf(-3)},
		{"t ? 1 : t ? 2 : 3", Long.valueOf(1)},
		{"false ? 1 : false ? 2 : 3", Long.valueOf(3)},
		{"t ? false ? 1 : 2 : 3", Long.valueOf(2)},
		{"1 + 2 == 3", Boolean.TRUE},
		{"not t or t", Boolean.TRUE},
		{"t or t and false", Boolean.TRUE},
		{"empty ''", Boolean.TRUE},
		{"empty null", Boolean.TRUE},
		{"not empty x", Boolean.TRUE}
	};

	/** The last run's error, or {@code null} when it agreed; written before {@link #ran}. */
	private static volatile @Nullable String failure;

	/** Whether the self-test has run in this JVM, so that one that never ran is not read as passed. */
	private static volatile boolean ran;

	/** The function the probes call: {@link String#valueOf(Object)}, found once among String's public methods. */
	private static final Method FUNCTION = Arrays.stream(String.class.getMethods())
													.filter(m -> "valueOf".equals(m.getName()) &&
																	Arrays.equals(m.getParameterTypes(), new Class<?>[] {Object.class}))
													.findFirst()
													.orElseThrow();

	/** How many errors the self-test has logged, one per failing run. */
	private static final AtomicInteger ERRORS_LOGGED = new AtomicInteger();

	/**
	 * Prevents construction: the self-test is static.
	 */
	private ExpressionSelfTest() {
		// static
	}

	/**
	 * Runs the probes through a factory once. When it disagrees with any, logs one error naming the factory's class,
	 * its jar's manifest version and the first probes it disagrees with, and records the failure, so that the gate
	 * refuses every expression from data or a task; when it agrees, clears any failure. It holds the class's lock, so a
	 * thread that would run the self-test on first use waits for this run instead.
	 *
	 * @param factory the server's expression factory
	 * @return the error, or {@code null} when the factory agrees with every probe
	 */
	public static synchronized @Nullable String run(@Nonnull ExpressionFactory factory) {
		long start = System.nanoTime();
		List<String> disagreements = new ArrayList<>();
		for (Object[] probe : PROBES) {
			String text = (String) probe[0];
			Object expected = probe[1];
			Object actual = outcome(factory, text);
			if (! agrees(expected, actual)) {
				disagreements.add("`" + text + "` " + describe(actual) + " where Expressly 6 " + describe(expected));
			}
		}
		long millis = (System.nanoTime() - start) / 1_000_000L;
		Class<?> type = factory.getClass();
		String typeName = type.getName();
		if (disagreements.isEmpty()) {
			failure = null;
			ran = true;
			LOGGER.info("The EL implementation {} passed Skyve's expression self-test of {} probes in {} ms", typeName, Integer.valueOf(PROBES.length), Long.valueOf(millis));
			return null;
		}
		String version = type.getPackage().getImplementationVersion();
		String error = "The EL implementation " + typeName + " (version " + ((version == null) ? "unknown" : version) +
						") disagrees with " + disagreements.size() + " of Skyve's " + PROBES.length +
						" expression self-test probes, so no expression from data or a task will be evaluated: " +
						String.join("; ", disagreements.subList(0, Math.min(NAMED, disagreements.size())));
		failure = error;
		ran = true;
		LOGGER.error(error);
		ERRORS_LOGGED.incrementAndGet();
		return error;
	}

	/**
	 * Returns how many errors the self-test has logged in this JVM: one for each run that failed.
	 *
	 * @return the count
	 */
	static int errorsLogged() {
		return ERRORS_LOGGED.get();
	}

	/**
	 * Returns why expressions from data and tasks are refused: the last run's error. When the self-test has not run,
	 * as when startup did not run it, it runs first, once, through the default expression factory
	 * ({@link ELManager#getExpressionFactory()}), so that a self-test that never ran is not read as passed.
	 *
	 * @return the error, or {@code null} when the last run agreed
	 */
	public static @Nullable String failure() {
		if (! ran) {
			runOnce();
		}
		return failure;
	}

	/**
	 * Runs the self-test through the default expression factory, unless it has run meanwhile.
	 */
	private static synchronized void runOnce() {
		if (! ran) {
			run(ELManager.getExpressionFactory());
		}
	}

	/**
	 * Parses a probe's text and, unless it only parses, evaluates it.
	 *
	 * @param factory the factory
	 * @param text the text
	 * @return {@link #REFUSED} when it does not parse; the value, or the failure, when it was evaluated; otherwise
	 * 			{@link #PARSES}
	 */
	@SuppressWarnings("java:S1181") // what an implementation throws is its answer, an Error included
	private static @Nullable Object outcome(@Nonnull ExpressionFactory factory, @Nonnull String text) {
		ELContext context = context(factory);
		jakarta.el.ValueExpression expression;
		try {
			expression = factory.createValueExpression(context, "${" + text + '}', Object.class);
		}
		catch (@SuppressWarnings("unused") Throwable t) {
			return REFUSED;
		}
		try {
			return expression.getValue(context);
		}
		catch (Throwable t) {
			return t;
		}
	}

	/**
	 * Tells whether an outcome agrees with what Expressly does.
	 *
	 * @param expected what Expressly does
	 * @param actual the outcome
	 * @return {@code true} when they agree
	 */
	private static boolean agrees(@Nonnull Object expected, @Nullable Object actual) {
		if (expected == REFUSED) {
			return actual == REFUSED;
		}
		if (expected == PARSES) {
			return actual != REFUSED; // its value is not the point: it may fail when it runs
		}
		return Objects.equals(expected, actual);
	}

	/**
	 * Describes an outcome for the error.
	 *
	 * @param outcome the outcome
	 * @return the description
	 */
	private static @Nonnull String describe(@Nullable Object outcome) {
		if ((outcome == REFUSED) || (outcome == PARSES)) {
			return String.valueOf(outcome);
		}
		if (outcome instanceof Throwable t) {
			return "failed with " + t.getClass().getName();
		}
		return "gave " + ((outcome == null) ? "null" : outcome + " (" + outcome.getClass().getSimpleName() + ')');
	}

	/**
	 * Makes the context the probes run in, with the factory's own standard context: {@code t} is true and {@code x} the
	 * text {@code x}, and {@code f}, {@code c} and {@code a:f} are functions of one argument.
	 *
	 * @param factory the factory
	 * @return the context
	 */
	private static @Nonnull ELContext context(@Nonnull ExpressionFactory factory) {
		StandardELContext result = new StandardELContext(factory);
		VariableMapper variables = result.getVariableMapper();
		variables.setVariable("t", factory.createValueExpression(Boolean.TRUE, Boolean.class));
		variables.setVariable("x", factory.createValueExpression("x", String.class));
		FunctionMapper functions = result.getFunctionMapper();
		functions.mapFunction("", "f", FUNCTION);
		functions.mapFunction("", "c", FUNCTION);
		functions.mapFunction("a", "f", FUNCTION);
		return result;
	}

}
