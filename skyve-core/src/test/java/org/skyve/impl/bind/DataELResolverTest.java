package org.skyve.impl.bind;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTimeoutPreemptively;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.when;

import java.lang.invoke.MethodHandles;
import java.math.BigDecimal;
import java.time.Duration;
import java.time.LocalDate;
import java.time.Month;
import java.time.ZoneOffset;
import java.util.ArrayList;
import java.util.Date;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.SortedMap;
import java.util.TreeMap;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.stream.Stream;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.skyve.domain.Bean;
import org.skyve.domain.DynamicBean;
import org.skyve.domain.messages.DomainException;
import org.skyve.domain.types.DateOnly;
import org.skyve.domain.types.Decimal10;
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.Decimal5;
import org.skyve.impl.bind.gate.ExpressionGate;
import org.skyve.impl.bind.gate.GateContext;
import org.skyve.impl.bind.gate.GateResult;
import org.skyve.impl.bind.gate.GateType;
import org.skyve.impl.metadata.model.document.CollectionImpl;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.metadata.model.document.field.Enumeration;
import org.skyve.impl.metadata.model.document.field.Text;
import org.skyve.impl.persistence.AbstractPersistence;
import org.locationtech.jts.geom.Coordinate;
import org.locationtech.jts.geom.Geometry;
import org.locationtech.jts.geom.GeometryFactory;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.controller.AllowedMethods;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.User;

import jakarta.el.ELContext;
import jakarta.el.ELException;
import jakarta.el.ELResolver;

/**
 * Probes the data mode of {@link ELExpressionEvaluator}: the EL gate refuses each refused form when evaluated and when
 * validated, and {@link DataELResolver}, the second layer, refuses it too behind a gate that accepts everything; each
 * allowed form works; the resolver's run-time limits (the spatial points, the decimal bound, the narrowed whole numbers) hold behind the gate; and
 * the metadata mode still evaluates what the data mode refuses.
 */
@SuppressWarnings({"static-method", "null"})
class DataELResolverTest {
	private static final String REFUSED = "is refused in text from data";

	/** A gate that accepts every text, so that the second layer alone is probed. */
	private static final ExpressionGate ACCEPTING = new ExpressionGate() {
		@Override
		public GateResult check(String text, GateContext context) {
			return GateResult.accept(GateType.UNKNOWN);
		}

		@Override
		public List<String> members(GateType receiver, GateContext context) {
			return List.of();
		}

		@Override
		public Set<String> functions() {
			return Set.of();
		}
	};

	/** The forms the data mode refuses, each with the member or form the refusal names. */
	private static final String[][] REFUSED_FORMS = {
		{"Runtime.getRuntime().availableProcessors()", "the static method getRuntime of java.lang.Runtime"},
		{"System.getProperty('java.version')", "the static method getProperty of java.lang.System"},
		{"bean.getClass().getName()", "the method getClass"},
		{"''.getClass().forName('java.lang.Runtime')", "the method getClass"},
		{"bean.class", "the property class"},
		{"bean.text.class.name", "the property class"},
		{"bean.class.classLoader", "the property class"},
		{"bean['class']", "the property class"},
		{"bean.level.declaringClass", "the property declaringClass"},
		{"Integer(5)", "a constructor of java.lang.Integer"},
		{"Integer.MAX_VALUE", "the static field MAX_VALUE of java.lang.Integer"},
		{"(x -> x.getClass())(bean)", "a lambda expression"},
		{"bean.text.transform(s -> s)", "a lambda expression"},
		{"bean.text = 'x'", "an assignment to text"},
		{"x = 1; x", "an assignment to x"},
		{"stash.clear()", "the method clear on "},
		{"bean.items.clear()", "the method clear on "},
		{"bean.items.stream()", "the method stream on "},
		{"bean.isChanged()", "the method isChanged on "},
		{"user.getName()", "the method getName on "},
		{"bean.text.wait()", "the method wait"},
		{"bean.text.notifyAll()", "the method notifyAll"},
		{"newDateOnly().setTime(0)", "the method setTime"},
		{"Math.max(1, 2)", "the static method max of java.lang.Math"},
		{"true.getBoolean('x')", "the static method getBoolean of java.lang.Boolean"},
		{"(1).getLong('x')", "the static method getLong of java.lang.Long"},
		{"''.valueOf(1)", "the static method valueOf of java.lang.String"},
		{"'%s'.format('%s', 1)", "the static method format of java.lang.String"},
		{"'ab'.repeat(2)", "the method repeat on "},
		{"newDecimal2(2).pow(3)", "the method pow on "},
		{"user.passwordHash", "the property passwordHash of the user"},
		{"user.sessionId", "the property sessionId of the user"}
	};

	/** A bean with text, a collection and an enumeration the expression can name as {@code Level}. */
	public static final class DataBean extends DynamicBean {
		private static final long serialVersionUID = 1L;

		/** The levels. */
		public enum Level { LOW, HIGH }

		DataBean() {
			this(line(10, 0));
		}

		/**
		 * Creates a bean with a shape.
		 *
		 * @param shape	the shape
		 */
		DataBean(Geometry shape) {
			super("test", "Data", new HashMap<>(Map.of("text", "hello",
															"items", new ArrayList<>(List.of("a", "b")),
															"level", Level.HIGH,
															"shape", shape)));
		}
	}

	/**
	 * A bean whose methods {@link #allowGreeterMethods()} allows: {@code greet} (both overloads) and {@code pick};
	 * {@code secret} is not allowed.
	 */
	public static class Greeter extends DynamicBean {
		private static final long serialVersionUID = 1L;

		Greeter() {
			super("test", "Data", new HashMap<>(Map.of("text", "hello")));
		}

		/**
		 * Greets.
		 *
		 * @return	{@code hi}
		 */
		public String greet() {
			return "hi";
		}

		/**
		 * Greets someone.
		 *
		 * @param who	who to greet
		 * @return	{@code hi} and who
		 */
		public String greet(String who) {
			return "hi " + who;
		}

		/**
		 * Gives its argument back.
		 *
		 * @param value	the value
		 * @return	the value
		 */
		public String pick(String value) {
			return value;
		}

		/**
		 * A method the application does not allow.
		 *
		 * @return	{@code secret}
		 */
		public String secret() {
			return "secret";
		}
	}

	/**
	 * A greeter with an overload of {@code pick} that {@link Greeter} does not declare, so is not allowed.
	 */
	public static final class LoudGreeter extends Greeter {
		private static final long serialVersionUID = 1L;

		/**
		 * Gives its argument back loudly.
		 *
		 * @param value	the value
		 * @return	the value as text, with an exclamation mark
		 */
		public String pick(int value) {
			return value + "!";
		}
	}

	/**
	 * A bean whose methods take whole numbers by narrow parameters, of fixed and variable arity, and by overloads of
	 * which one is wide; {@link #allowGreeterMethods()} allows them all.
	 */
	public static final class Ranges extends DynamicBean {
		private static final long serialVersionUID = 1L;

		Ranges() {
			super("test", "Data", new HashMap<>(Map.of("items", new ArrayList<>(List.of("a", "b")),
															"amount", new Decimal2("1.50"),
															"day", LocalDate.of(2026, Month.JANUARY, 31),
															"text", "hello")));
		}

		/**
		 * Takes an int.
		 *
		 * @param value	the value
		 * @return	{@code int} and the value
		 */
		public String narrowInt(int value) {
			return "int " + value;
		}

		/**
		 * Takes a short.
		 *
		 * @param value	the value
		 * @return	{@code short} and the value
		 */
		public String narrowShort(short value) {
			return "short " + value;
		}

		/**
		 * Takes a byte.
		 *
		 * @param value	the value
		 * @return	{@code byte} and the value
		 */
		public String narrowByte(byte value) {
			return "byte " + value;
		}

		/**
		 * Takes a char.
		 *
		 * @param value	the value
		 * @return	{@code char} and the value's code
		 */
		public String narrowChar(char value) {
			return "char " + (int) value;
		}

		/**
		 * Takes any number of ints.
		 *
		 * @param numbers	the numbers
		 * @return	{@code varargs} and each number
		 */
		public String vararg(int... numbers) {
			StringBuilder result = new StringBuilder("varargs");
			for (int value : numbers) {
				result.append(' ').append(value);
			}
			return result.toString();
		}

		/**
		 * Takes an int, beside {@link #wide(long)}.
		 *
		 * @param value	the value
		 * @return	{@code int} and the value
		 */
		public String wide(int value) {
			return "int " + value;
		}

		/**
		 * Takes a long, beside {@link #wide(int)}.
		 *
		 * @param value	the value
		 * @return	{@code long} and the value
		 */
		public String wide(long value) {
			return "long " + value;
		}

		/**
		 * Takes an int, beside {@link #textual(String)}, which does not take a whole number widely.
		 *
		 * @param value	the value
		 * @return	{@code int} and the value
		 */
		public String textual(int value) {
			return "int " + value;
		}

		/**
		 * Takes an int and text, beside {@link #mixed(long, Integer)}, which takes a long but not text.
		 *
		 * @param value	the value
		 * @param text	the text
		 * @return	{@code int}, the value and the text
		 */
		public String mixed(int value, String text) {
			return "int " + value + ' ' + text;
		}

		/**
		 * Takes a long and an Integer, beside {@link #mixed(int, String)}.
		 *
		 * @param value	the value
		 * @param other	the other value
		 * @return	{@code long} and both values
		 */
		public String mixed(long value, Integer other) {
			return "long " + value + ' ' + other;
		}

		/**
		 * Takes an int, beside {@link #fixvar(long...)}, which EL calls only when this does not take the arguments.
		 *
		 * @param value	the value
		 * @return	{@code int} and the value
		 */
		public String fixvar(int value) {
			return "int " + value;
		}

		/**
		 * Takes any number of longs, beside {@link #fixvar(int)}.
		 *
		 * @param numbers	the numbers
		 * @return	{@code longs} and each number
		 */
		public String fixvar(long... numbers) {
			StringBuilder result = new StringBuilder("longs");
			for (long value : numbers) {
				result.append(' ').append(value);
			}
			return result.toString();
		}

		/**
		 * Takes an int.
		 *
		 * @param n	the int
		 * @return	what it took
		 */
		public String comparable(int n) {
			return "int " + n;
		}

		/**
		 * Takes anything comparable, which holds a whole number whole, though the range guard does not count it as wide.
		 *
		 * @param n	the value
		 * @return	what it took
		 */
		public String comparable(Comparable<?> n) {
			return "comparable " + n;
		}

		/**
		 * A project's method that fails with a {@code NullPointerException} of its own.
		 *
		 * @return	never
		 */
		public String broken() {
			throw new NullPointerException("the project's own null");
		}

		/**
		 * Takes text, beside {@link #textual(int)}.
		 *
		 * @param value	the value
		 * @return	{@code text} and the value
		 */
		public String textual(String value) {
			return "text " + value;
		}
	}

	/**
	 * Allows {@link Greeter}'s {@code greet} and {@code pick}, and every method of {@link Ranges}, for the whole JVM; no
	 * other test names these classes.
	 */
	@BeforeAll
	static void allowGreeterMethods() {
		AllowedMethods.allow(Greeter.class, "greet");
		AllowedMethods.allow(Greeter.class, "pick");
		for (String name : List.of("narrowInt", "narrowShort", "narrowByte", "narrowChar", "vararg", "wide", "textual", "mixed", "fixvar", "comparable", "broken")) {
			AllowedMethods.allow(Ranges.class, name);
		}
	}

	@BeforeEach
	void bindPersistence() throws Exception {
		AbstractPersistence persistence = mock(AbstractPersistence.class);
		User user = mock(User.class);
		when(user.getName()).thenReturn("fred");
		when(user.getContactName()).thenReturn("Fred Smith");
		Customer customer = customer();
		when(user.getCustomer()).thenReturn(customer);
		SortedMap<String, Object> stash = new TreeMap<>();
		stash.put("key", "value");
		stash.put("flag", Boolean.TRUE);
		stash.put("letter", Character.valueOf('a'));
		stash.put("count", Integer.valueOf(5));
		stash.put("date", new Date(0));
		stash.put("when", LocalDate.of(2026, Month.JANUARY, 2));
		stash.put("type", String.class);
		stash.put("loader", ClassLoader.getSystemClassLoader());
		stash.put("method", Object.class.getMethods()[0]);
		stash.put("lookup", MethodHandles.publicLookup());
		stash.put("atomic", new AtomicInteger(1));
		stash.put("big", BigDecimal.TEN);
		stash.put("zone", ZoneOffset.UTC);
		stash.put("small", line(10, 0));
		stash.put("half", line(DataELResolver.MAX_SPATIAL_POINTS / 2, 0));
		stash.put("other", line(DataELResolver.MAX_SPATIAL_POINTS / 2, 10));
		stash.put("large", line(DataELResolver.MAX_SPATIAL_POINTS + 1, 20));
		when(persistence.getUser()).thenReturn(user);
		when(persistence.getStash()).thenReturn(stash);
		ThreadLocalPersistenceTestUtil.setThreadLocalPersistence(persistence);
	}

	@AfterEach
	void unbindPersistence() throws Exception {
		ThreadLocalPersistenceTestUtil.clearThreadLocalPersistence();
	}

	/**
	 * Behind the gate, which refuses a call on a stash value as untyped, the second layer lets a value's own methods
	 * run but no reflective value's properties, no static member and no mutator.
	 */
	@Test
	void valuesHaveTheirMethodsButReflectiveValuesNoProperties() {
		ELExpressionEvaluator evaluator = new ELExpressionEvaluator(true);
		DataBean bean = new DataBean();
		assertAll(() -> assertTrue(assertThrows(RefusedExpressionException.class,
														() -> evaluator.evaluateDataWithoutPrefixOrSuffix("stash['flag'].booleanValue()", bean)).getReason().contains("is untyped")),
					() -> assertEquals(Boolean.TRUE, second("stash['flag'].booleanValue()", bean)),
					() -> assertEquals(Character.valueOf('a'), second("stash['letter'].charValue()", bean)),
					() -> assertEquals(Double.valueOf(5), second("stash['count'].doubleValue()", bean)),
					() -> assertEquals(Long.valueOf(0), second("stash['date'].getTime()", bean)),
					() -> assertEquals(Integer.valueOf(2026), second("stash['when'].getYear()", bean)),
					() -> assertEquals(Boolean.TRUE, second("stash['zone'].getRules().isFixedOffset()", bean)),
					() -> assertEquals(BigDecimal.valueOf(20), second("stash['big'].add(stash['big'])", bean)));
		assertAll(Stream.of(new String[][] {{"stash['type'].name", "the property name of java.lang.Class"},
												{"stash['loader'].parent", "the property parent of "},
												{"stash['method'].name", "the property name of java.lang.reflect.Method"},
												{"stash['lookup'].lookupClass", "the property lookupClass of java.lang.invoke.MethodHandles$Lookup"},
												{"Level.NONE", "the static field NONE of " + DataBean.Level.class.getName()},
												{"stash['atomic'].incrementAndGet()", "the method incrementAndGet on java.util.concurrent.atomic.AtomicInteger"},
												{"stash['big'].pow(999999999)", "the method pow on java.math.BigDecimal"},
												{"stash['big'].valueOf(1)", "the static method valueOf of java.math.BigDecimal"},
												{"bean.level.name()", "the method name on " + DataBean.Level.class.getName()}})
						.map(form -> (Executable) () -> {
							String message = assertThrows(RefusedExpressionException.class, () -> second(form[0], bean), form[0]).getReason();
							assertTrue(message.contains(form[1]), message);
						}));
	}

	/**
	 * Evaluates an expression in the data mode behind a gate that accepts everything: the second layer alone.
	 *
	 * @param expression	the expression
	 * @param bean	the bean
	 * @return	the value
	 */
	private static Object second(String expression, Bean bean) {
		return ELExpressionEvaluator.evaluateData(ACCEPTING, expression, bean);
	}

	@Test
	void theResolverDelegatesWhatEvaluationDoesNotAskAndRefusesACallOnNothing() {
		ELResolver delegate = mock(ELResolver.class);
		ELContext context = mock(ELContext.class);
		when(Boolean.valueOf(delegate.isReadOnly(context, "base", "property"))).thenReturn(Boolean.TRUE);
		doReturn(String.class).when(delegate).getCommonPropertyType(context, "base");
		DataELResolver resolver = new DataELResolver(delegate, "x.y()", false);
		assertAll(() -> assertTrue(resolver.isReadOnly(context, "base", "property")),
					() -> assertEquals(String.class, resolver.getCommonPropertyType(context, "base")),
					() -> assertEquals(RefusedExpressionException.message("x.y()", "the method y on nothing"),
										assertThrows(RefusedExpressionException.class,
														() -> resolver.invoke(context, null, "y", null, null)).getReason()));
	}

	/**
	 * Each refused form is refused by the gate when evaluated, and by the second layer alone behind a gate that
	 * accepts everything, which names what it refuses.
	 */
	@Test
	void refusedFormsAreRefusedWhenEvaluated() {
		ELExpressionEvaluator evaluator = new ELExpressionEvaluator(true);
		assertAll(Stream.of(REFUSED_FORMS).flatMap(form -> {
			String expression = form[0];
			DataBean bean = new DataBean();
			return Stream.of((Executable) () -> {
				String message = assertThrows(RefusedExpressionException.class,
												() -> evaluator.evaluateDataWithoutPrefixOrSuffix(expression, bean),
												expression).getReason();
				assertTrue(message.startsWith("Expression " + expression + ' ' + REFUSED), message);
			}, () -> {
				String message = assertThrows(RefusedExpressionException.class, () -> second(expression, bean), expression).getReason();
				assertTrue(message.startsWith("Expression " + expression + ' ' + REFUSED) && message.contains(form[1]), message);
			});
		}));
	}

	@Test
	void refusedFormsAreRefusedWhenValidated() {
		ELExpressionEvaluator evaluator = new ELExpressionEvaluator(true);
		Customer customer = customer();
		DocumentImpl document = document();
		assertAll(Stream.of(REFUSED_FORMS).map(form -> (Executable) () -> {
			String expression = form[0];
			String error = evaluator.validateDataWithoutPrefixOrSuffix(expression, null, customer, null, document);
			assertNotNull(error, expression);
			assertTrue(error.contains(REFUSED), error);
		}));
	}

	/**
	 * Without a document, each refused form is refused by the gate when validated, and by the second layer alone,
	 * which evaluates it against placeholders behind a gate that accepts everything.
	 */
	@Test
	void refusedFormsAreRefusedWhenValidatedWithoutTypes() {
		ELExpressionEvaluator rtel = new ELExpressionEvaluator(false);
		ELExpressionEvaluator el = new ELExpressionEvaluator(true);
		Customer customer = customer();
		assertAll(Stream.of(REFUSED_FORMS)
							// without a document, the bean's properties are of unknown type, so only calls on them are checked when evaluated
							.filter(form -> ! form[0].startsWith("bean.items"))
							.flatMap(form -> Stream.of(rtel, el).flatMap(evaluator -> Stream.of((Executable) () -> {
								String error = evaluator.validateDataWithoutPrefixOrSuffix(form[0], null, customer, null, null);
								assertNotNull(error, form[0]);
								assertTrue(error.contains(REFUSED), error);
							}, () -> {
								String error = evaluator.validateData(ACCEPTING, form[0], null, customer, null);
								assertNotNull(error, form[0]);
								assertTrue(error.contains(REFUSED) && error.contains(form[1]), error);
							}))));
	}

	@Test
	void validationWithoutTypesReportsOnlySyntaxAndRefusals() {
		ELExpressionEvaluator evaluator = new ELExpressionEvaluator(false);
		Customer customer = customer();
		assertAll(() -> assertNull(evaluator.validateDataWithoutPrefixOrSuffix("bean.anything.toUpperCase()", null, customer, null, null)),
					() -> assertNull(evaluator.validateDataWithoutPrefixOrSuffix("bean.level == Level.HIGH", null, customer, null, null)),
					() -> assertNull(evaluator.validateDataWithoutPrefixOrSuffix("user.name += stash['key']", null, customer, null, null)),
					() -> assertTrue(evaluator.validateDataWithoutPrefixOrSuffix("bean.(", null, customer, null, null).contains(REFUSED)),
					() -> assertTrue(evaluator.validateData(ACCEPTING, "bean.(", null, customer, null).contains("is malformed")),
					() -> assertTrue(evaluator.validateDataWithoutPrefixOrSuffix("bean.getBizKey()", null, customer, null, null).contains(REFUSED)),
					() -> assertEquals(RefusedExpressionException.message("bean.getBizKey()", "the method getBizKey on a bean"),
										evaluator.validateData(ACCEPTING, "bean.getBizKey()", null, customer, null)));
	}

	@Test
	void aLambdaIsRefusedBeforeItIsParsedButAnArrowInAStringIsNot() {
		ELExpressionEvaluator evaluator = new ELExpressionEvaluator(true);
		DataBean bean = new DataBean();
		Customer customer = customer();
		DocumentImpl document = document();
		String loop = "(f -> f(f))(f -> f(f))";
		String refusal = "makes a lambda expression, which is not allowed";
		assertAll(() -> assertTrue(assertThrows(RefusedExpressionException.class, () -> evaluator.evaluateDataWithoutPrefixOrSuffix(loop, bean)).getReason().contains(refusal)),
					() -> assertTrue(evaluator.validateDataWithoutPrefixOrSuffix(loop, null, customer, null, document).contains(refusal)),
					() -> assertTrue(evaluator.validateDataWithoutPrefixOrSuffix(loop, null, customer, null, null).contains(refusal)),
					() -> assertEquals(RefusedExpressionException.message(loop, "a lambda expression"),
										assertThrows(RefusedExpressionException.class, () -> second(loop, bean)).getReason()),
					() -> assertEquals("a->b", evaluator.evaluateDataWithoutPrefixOrSuffix("'a->b'", bean)),
					() -> assertEquals("x->\"y", evaluator.evaluateDataWithoutPrefixOrSuffix("\"x->\\\"y\"", bean)),
					() -> assertNull(evaluator.validateDataWithoutPrefixOrSuffix("bean.text == 'a->b'", null, customer, null, document)),
					() -> assertNull(ELExpressionEvaluator.findOutsideStringLiterals("'it\\'s->' + \"->\"", "->")),
					() -> assertEquals("->", ELExpressionEvaluator.findOutsideStringLiterals("'\\\\'->x", "->")),
					() -> assertEquals("->", ELExpressionEvaluator.findOutsideStringLiterals("\"'\" + x -> x", "->")),
					() -> assertNull(ELExpressionEvaluator.findOutsideStringLiterals("bean.text", "->")),
					() -> assertEquals(";", ELExpressionEvaluator.findOutsideStringLiterals("x = 1; x", ";")));
	}

	/**
	 * A <code>}</code> that ends the wrapping <code>${...}</code>, or a nested <code>${</code> or <code>#{</code>,
	 * would make the rest composite literal text, whose quotes would hide a lambda from the scan: refused by the gate on
	 * every path, and by the second layer's scan behind a gate that accepts everything, before anything runs, so nothing
	 * overflows the stack.
	 */
	@Test
	void textThatLeavesTheExpressionIsRefused() {
		ELExpressionEvaluator el = new ELExpressionEvaluator(true);
		ELExpressionEvaluator rtel = new ELExpressionEvaluator(false);
		DataBean bean = new DataBean();
		Customer customer = customer();
		DocumentImpl document = document();
		String[][] forms = {{"1}'${(f -> f(f))(f -> f(f))}'${1", "a } that ends the expression"},
							{"1}\"${(x -> 'LAMBDA-RAN')(0)}\"${1", "a } that ends the expression"},
							{"1}'${(g -> g(g)(16))(f -> n -> n > 0 ? f(f)(n-1) + f(f)(n-1) : 1)}'${1", "a } that ends the expression"},
							{"'a' + ${1}", "a nested ${"},
							{"'a' + #{1}", "a nested #{"}};
		assertAll(Stream.of(forms).flatMap(form -> {
			String refusal = RefusedExpressionException.message(form[0], form[1]);
			String gated = "Expression " + form[0] + ' ' + REFUSED;
			return Stream.of((Executable) () -> assertTrue(assertThrows(RefusedExpressionException.class, () -> el.evaluateDataWithoutPrefixOrSuffix(form[0], bean)).getReason().startsWith(gated)),
								() -> assertTrue(el.validateDataWithoutPrefixOrSuffix(form[0], null, customer, null, document).startsWith(gated)),
								() -> assertTrue(el.validateDataWithoutPrefixOrSuffix(form[0], null, customer, null, null).startsWith(gated)),
								() -> assertTrue(rtel.validateDataWithoutPrefixOrSuffix(form[0], null, customer, null, null).startsWith(gated)),
								() -> assertEquals(refusal, assertThrows(RefusedExpressionException.class, () -> second(form[0], bean)).getReason()),
								() -> assertEquals(refusal, rtel.validateData(ACCEPTING, form[0], null, customer, null)));
		}));
		assertAll(() -> assertEquals(Long.valueOf(1), second("{'a': 1}['a']", bean)),
					() -> assertEquals("}{${#{", el.evaluateDataWithoutPrefixOrSuffix("'}{${#{'", bean)),
					() -> assertEquals("}", ELExpressionEvaluator.findOutsideStringLiterals("{1}}", "->")));
	}

	/**
	 * Completion evaluates the penultimate expression of the typed fragment as data, so a call after a statement
	 * separator runs nothing and a refusal lists nothing; after a dot, text that is not a name, such as an argument,
	 * commences a new expression.
	 */
	@Test
	void completionEvaluatesThePenultimateExpressionAsData() {
		ELExpressionEvaluator evaluator = new ELExpressionEvaluator(true);
		Customer customer = customer();
		Module module = mock(Module.class);
		DocumentImpl document = document();
		String property = "skyve.safeEl.completion";
		List<String> refused = evaluator.completeWithoutPrefixOrSuffix("bean.text; System.setProperty('" + property + "', 'yes').", customer, module, document);
		List<String> allowed = evaluator.completeWithoutPrefixOrSuffix("bean.text.", customer, module, document);
		List<String> argument = evaluator.completeWithoutPrefixOrSuffix("bean.text.substring(be", customer, module, document);
		assertAll(() -> assertTrue(refused.isEmpty(), refused::toString),
					() -> assertTrue(argument.contains("bean.text.substring(bean"), "an argument commences a new expression: " + argument),
					() -> assertNull(System.getProperty(property)),
					() -> assertTrue(allowed.contains("bean.text.length()"), allowed::toString));
	}

	@Test
	void allowedFormsEvaluate() {
		ELExpressionEvaluator evaluator = new ELExpressionEvaluator(true);
		DataBean bean = new DataBean();
		assertAll(() -> assertEquals("HELLO", evaluator.evaluateDataWithoutPrefixOrSuffix("bean.text.toUpperCase()", bean)),
					() -> assertEquals("hello world", evaluator.evaluateDataWithoutPrefixOrSuffix("bean.text += ' world'", bean)),
					() -> assertEquals(Long.valueOf(7), evaluator.evaluateDataWithoutPrefixOrSuffix("1 + 2 * 3", bean)),
					() -> assertEquals("yes", evaluator.evaluateDataWithoutPrefixOrSuffix("bean.text == 'hello' ? 'yes' : 'no'", bean)),
					() -> assertEquals(Boolean.FALSE, evaluator.evaluateDataWithoutPrefixOrSuffix("empty bean.text", bean)),
					() -> assertInstanceOf(DateOnly.class, evaluator.evaluateDataWithoutPrefixOrSuffix("today()", bean)),
					() -> assertEquals(new Decimal2(1.5), evaluator.evaluateDataWithoutPrefixOrSuffix("newDecimal2FromString('1.5')", bean)),
					() -> assertEquals(new Decimal2("1.5"), evaluator.evaluateDataWithoutPrefixOrSuffix("Decimal2('1.5')", bean)),
					() -> assertEquals(Decimal2.ONE, evaluator.evaluateDataWithoutPrefixOrSuffix("Decimal2.ONE", bean)),
					() -> assertEquals(Boolean.TRUE, evaluator.evaluateDataWithoutPrefixOrSuffix("bean.level == Level.HIGH", bean)),
					() -> assertEquals(Long.valueOf(2), evaluator.evaluateDataWithoutPrefixOrSuffix("size(bean.items)", bean)),
					() -> assertEquals("fred", evaluator.evaluateDataWithoutPrefixOrSuffix("user.name", bean)),
					() -> assertEquals("Fred Smith", evaluator.evaluateDataWithoutPrefixOrSuffix("user.contactName", bean)),
					() -> assertEquals("value", evaluator.evaluateDataWithoutPrefixOrSuffix("stash['key']", bean)),
					() -> assertEquals(Boolean.TRUE, evaluator.evaluateDataWithoutPrefixOrSuffix("not empty stash['key']", bean)));
	}

	@Test
	void allowedFormsValidate() {
		ELExpressionEvaluator evaluator = new ELExpressionEvaluator(true);
		Customer customer = customer();
		DocumentImpl document = document();
		assertAll(Stream.of("bean.text.toUpperCase()",
								"bean.text += ' world'",
								"1 + 2 * 3",
								"bean.text == 'hello' ? 'yes' : 'no'",
								"empty bean.text",
								"newDecimal2FromString('1.5')",
								"Decimal2('1.5')",
								"Decimal2.ONE",
								"bean.level == Level.HIGH",
								"size(bean.items)",
								"user.name",
								"user.contactName",
								"user.attributes['key']",
								"stash['key']")
							.map(expression -> (Executable) () -> assertNull(evaluator.validateDataWithoutPrefixOrSuffix(expression, null, customer, null, document), expression)));
	}

	@Test
	void metadataModeStillEvaluatesWhatDataModeRefuses() {
		ELExpressionEvaluator evaluator = new ELExpressionEvaluator(true);
		assertAll(Stream.of(REFUSED_FORMS).map(form -> (Executable) () -> {
			DataBean bean = new DataBean();
			String expression = form[0];
			if (expression.endsWith(".wait()") || expression.endsWith(".notifyAll()")) {
				// called for real, without holding the monitor
				ELException e = assertThrows(ELException.class, () -> evaluator.evaluateWithoutPrefixOrSuffix(expression, bean), expression);
				assertInstanceOf(IllegalMonitorStateException.class, e.getCause(), expression);
			}
			else {
				assertDoesNotThrow(() -> evaluator.evaluateWithoutPrefixOrSuffix(expression, bean), expression);
			}
		}));
		DataBean bean = new DataBean();
		assertAll(() -> assertEquals(Integer.valueOf(Runtime.getRuntime().availableProcessors()),
										evaluator.evaluateWithoutPrefixOrSuffix("Runtime.getRuntime().availableProcessors()", bean)),
					() -> assertEquals(System.getProperty("java.version"),
										evaluator.evaluateWithoutPrefixOrSuffix("System.getProperty('java.version')", bean)),
					() -> assertEquals(DataBean.class.getName(), evaluator.evaluateWithoutPrefixOrSuffix("bean.getClass().getName()", bean)),
					() -> assertEquals(String.class.getName(), evaluator.evaluateWithoutPrefixOrSuffix("bean.text.class.name", bean)));
	}

	@Test
	void aQualifiedStaticCallResolvesInNeitherMode() {
		ELExpressionEvaluator evaluator = new ELExpressionEvaluator(true);
		DataBean bean = new DataBean();
		String expression = "java.lang.Math.max(1, 2)";
		assertTrue(assertThrows(RefusedExpressionException.class,
								() -> evaluator.evaluateDataWithoutPrefixOrSuffix(expression, bean)).getReason().contains("class names are refused"));
		Exception data = assertThrows(Exception.class, () -> second(expression, bean));
		assertFalse(data instanceof RefusedExpressionException, data.getMessage());
		assertThrows(Exception.class, () -> evaluator.evaluateWithoutPrefixOrSuffix(expression, bean));
		Customer customer = customer();
		assertNotNull(evaluator.validateDataWithoutPrefixOrSuffix(expression, null, customer, null, document()));
	}

	@Test
	void dataValidationChecksTheReturnType() {
		ELExpressionEvaluator evaluator = new ELExpressionEvaluator(true);
		Customer customer = customer();
		DocumentImpl document = document();
		assertAll(() -> assertNull(evaluator.validateDataWithoutPrefixOrSuffix("bean.text", String.class, customer, null, document)),
					() -> assertNotNull(evaluator.validateDataWithoutPrefixOrSuffix("bean.text", Integer.class, customer, null, document)));
	}

	/**
	 * A call the gate and the second layer refuse goes through when the application allows the method, the
	 * gate typing it on the document's bean class and the second layer checking every overload EL could pick on the
	 * bean's own class; any other method, overload or arity stays refused, by the gate or by the second layer.
	 */
	@Test
	void aMethodTheApplicationAllowsIsCalled() {
		ELExpressionEvaluator evaluator = new ELExpressionEvaluator(true);
		Greeter greeter = new Greeter();
		LoudGreeter loud = new LoudGreeter();
		assertAll(() -> assertEquals("hi", evaluator.evaluateDataWithoutPrefixOrSuffix("bean.greet()", greeter)),
					() -> assertEquals("hi Mike", evaluator.evaluateDataWithoutPrefixOrSuffix("bean.greet('Mike')", greeter)),
					() -> assertEquals("a", evaluator.evaluateDataWithoutPrefixOrSuffix("bean.pick('a')", greeter)),
					() -> assertEquals("hi", evaluator.evaluateDataWithoutPrefixOrSuffix("bean.greet()", loud), "a subclass inherits the allowance"));
		assertAll(Stream.of(new Object[][] {{"bean.secret()", greeter, "calls no method on a test.Data"},
												{"bean.greet(1, 2)", greeter, "`greet`"},
												{"bean.pick('a')", loud, "the method pick on "},
												{"bean.getBizKey()", greeter, "calls no method on a test.Data"},
												{"stash['atomic'].greet()", greeter, "is untyped"}})
							.map(form -> (Executable) () -> {
								String expression = (String) form[0];
								String message = assertThrows(RefusedExpressionException.class,
																() -> evaluator.evaluateDataWithoutPrefixOrSuffix(expression, (Greeter) form[1]),
																expression).getReason();
								assertTrue(message.contains((String) form[2]), expression + ": " + message);
							}));
		assertAll(() -> assertEquals(RefusedExpressionException.message("stash['atomic'].greet()", "the method greet on java.util.concurrent.atomic.AtomicInteger"),
										assertThrows(RefusedExpressionException.class, () -> second("stash['atomic'].greet()", greeter)).getReason()),
					// an arity no allowed overload takes, which the gate refuses first, the second layer refuses too
					() -> assertTrue(assertThrows(RefusedExpressionException.class, () -> second("bean.greet(1, 2)", greeter)).getReason().contains("the method greet on ")));
	}

	/**
	 * When validated, a document stands for its bean class: a document whose class cannot be loaded fails loudly, in
	 * the gate and, behind a gate that accepts everything, in the second layer, whose message names the document; a
	 * bean of no known document allows nothing in the gate, and the second layer lets a method allowed on some class
	 * through it, which evaluation checks precisely.
	 *
	 * @throws Exception	never: getBeanClass's checked exception, for the spies
	 */
	@Test
	void aMethodTheApplicationAllowsValidates() throws Exception {
		ELExpressionEvaluator el = new ELExpressionEvaluator(true);
		ELExpressionEvaluator rtel = new ELExpressionEvaluator(false);
		Customer customer = customer();
		DocumentImpl typed = spy(document());
		doReturn(Greeter.class).when(typed).getBeanClass(customer);
		DocumentImpl classless = spy(document());
		doThrow(new ClassNotFoundException("modules.test.domain.Data")).when(classless).getBeanClass(customer);
		assertAll(() -> assertNull(el.validateDataWithoutPrefixOrSuffix("bean.greet()", null, customer, null, typed)),
					() -> assertNull(el.validateDataWithoutPrefixOrSuffix("bean.greet('Mike')", String.class, customer, null, typed)),
					() -> assertTrue(el.validateDataWithoutPrefixOrSuffix("bean.secret()", null, customer, null, typed).contains("calls no method on a test.Data"), "not allowed"),
					() -> assertThrows(MetaDataException.class, () -> el.validateDataWithoutPrefixOrSuffix("bean.greet()", null, customer, null, classless), "no bean class"),
					() -> assertTrue(el.validateData(ACCEPTING, "bean.greet()", null, customer, classless).contains("The bean class of document test.Data cannot be loaded"), "no bean class, second layer"),
					() -> assertTrue(rtel.validateDataWithoutPrefixOrSuffix("bean.greet()", null, customer, null, null).contains("`greet`"), "no document"),
					() -> assertNull(rtel.validateData(ACCEPTING, "bean.greet()", null, customer, null)),
					() -> assertNull(rtel.validateData(ACCEPTING, "bean.pick('a')", null, customer, null)),
					() -> assertTrue(rtel.validateData(ACCEPTING, "bean.secret()", null, customer, null).contains("the method secret on "), "not allowed on any class"));
	}

	/**
	 * A constructive spatial operation runs on up to {@link DataELResolver#MAX_SPATIAL_POINTS} input points, the
	 * receiver's and the geometry arguments' together, and is refused beyond; {@code buffer} takes only its distance;
	 * geometry mutators are refused, and relations and accessors run. Through the gate, on a geometry attribute, which
	 * the gate lets call its operations, the limit is the second layer's; on stash values, which the gate refuses as
	 * untyped, the second layer alone.
	 */
	@Test
	void spatialOperationsAreLimited() {
		ELExpressionEvaluator evaluator = new ELExpressionEvaluator(true);
		int over = DataELResolver.MAX_SPATIAL_POINTS + 1;
		DataBean small = new DataBean(line(10, 0));
		DataBean large = new DataBean(line(over, 20));
		assertAll(() -> assertInstanceOf(Geometry.class, evaluator.evaluateDataWithoutPrefixOrSuffix("bean.shape.buffer(1)", small)),
					() -> assertInstanceOf(Geometry.class, evaluator.evaluateDataWithoutPrefixOrSuffix("bean.shape.convexHull()", small)),
					() -> assertEquals(Integer.valueOf(over), evaluator.evaluateDataWithoutPrefixOrSuffix("bean.shape.getNumPoints()", large)),
					() -> assertTrue(assertThrows(RefusedExpressionException.class,
													() -> evaluator.evaluateDataWithoutPrefixOrSuffix("bean.shape.buffer(1)", large)).getReason()
										.contains("the spatial operation buffer on " + over + " points"), "the gate accepts, the second layer limits"),
					() -> assertTrue(assertThrows(RefusedExpressionException.class,
													() -> evaluator.evaluateDataWithoutPrefixOrSuffix("bean.shape.convexHull()", large)).getReason()
										.contains("the spatial operation convexHull on " + over + " points")));
		DataBean bean = new DataBean();
		assertAll(Stream.of("buffer(1)", "union()", "convexHull()")
							.map(operation -> (Executable) () -> assertInstanceOf(Geometry.class, second("stash['small']." + operation, bean), operation)));
		assertAll(Stream.of("union", "intersection", "difference", "symDifference")
							.map(operation -> (Executable) () -> assertInstanceOf(Geometry.class,
																					second("stash['half']." + operation + "(stash['other'])", bean),
																					operation + " on the limit")));
		assertAll(() -> assertEquals(Boolean.FALSE, second("stash['small'].intersects(stash['large'])", bean)),
					() -> assertEquals(Integer.valueOf(over), second("stash['large'].getNumPoints()", bean)),
					() -> assertEquals(Boolean.TRUE, second("stash['large'].isValid()", bean)));
		String[][] refused = {{"stash['large'].buffer(1)", "the spatial operation buffer on " + over + " points"},
								{"stash['large'].convexHull()", "the spatial operation convexHull on " + over + " points"},
								{"stash['large'].union()", "the spatial operation union on " + over + " points"},
								{"stash['small'].union(stash['large'])", "the spatial operation union on " + (over + 10) + " points"},
								{"stash['small'].intersection(stash['large'])", "the spatial operation intersection on " + (over + 10) + " points"},
								{"stash['small'].difference(stash['large'])", "the spatial operation difference on " + (over + 10) + " points"},
								{"stash['small'].symDifference(stash['large'])", "the spatial operation symDifference on " + (over + 10) + " points"},
								{"stash['half'].union(stash['small'].union(stash['other']))", "the spatial operation union on " + (over + 9) + " points"},
								{"stash['small'].buffer(1, 1000000)", "the spatial operation buffer with more than its distance"},
								{"stash['small'].normalize()", "the method normalize on "},
								{"stash['small'].geometryChanged()", "the method geometryChanged on "}};
		assertAll(Stream.of(refused).map(form -> (Executable) () -> {
			String message = assertThrows(RefusedExpressionException.class, () -> second(form[0], bean), form[0]).getReason();
			assertTrue(message.contains(form[1]), form[0] + ": " + message);
		}));
	}

	/**
	 * A {@code replace} that would grow text past {@link DataELResolver#MAX_TEXT_LENGTH} characters is refused before it
	 * runs, so that a chain of calls, each multiplying the length, stops at the first that would pass the bound: the
	 * chains of five calls 313 and 443 characters long, which built 205,962,976 characters and more before, are refused
	 * within a second. Text grown exactly to the bound is made. An empty target replaces at each place between
	 * characters and at both ends, a replace that does not grow text runs however long the text, and behind a gate that
	 * accepts everything, the second layer refuses the methods of text that can grow it without a bound and the regular
	 * expressions.
	 */
	@Test
	void textGrowthIsBounded() {
		ELExpressionEvaluator evaluator = new ELExpressionEvaluator(true);
		DataBean bean = new DataBean();
		String grows = "the method replace on text of ";
		String atTheBound = "''.replace('', '" + "x".repeat(1000) + "').replace('x', '" + "y".repeat(1000) + "')";
		String overTheBound = "''.replace('', '" + "x".repeat(1000) + "').replace('x', '" + "y".repeat(1001) + "')";
		String nine = "a".repeat(999);
		String emptyTargetOverTheBound = "'" + nine + "'.replace('', '" + "x".repeat(1000) + "')";
		DataBean large = new DataBean();
		large.putDynamic("text", "a".repeat(2 * DataELResolver.MAX_TEXT_LENGTH));
		assertAll(() -> assertEquals(313, replaceChain(46).length()),
					() -> assertEquals(443, replaceChain(72).length()),
					() -> assertRefusedWithinASecond(grows + "97336 characters, which would make text of 4477456 characters",
														() -> evaluator.evaluateDataWithoutPrefixOrSuffix(replaceChain(46), bean)),
					() -> assertRefusedWithinASecond(grows + "373248 characters, which would make text of 26873856 characters",
														() -> evaluator.evaluateDataWithoutPrefixOrSuffix(replaceChain(72), bean)),
					() -> assertEquals(DataELResolver.MAX_TEXT_LENGTH,
										((String) evaluator.evaluateDataWithoutPrefixOrSuffix(atTheBound, bean)).length()),
					() -> assertTrue(assertThrows(RefusedExpressionException.class, () -> evaluator.evaluateDataWithoutPrefixOrSuffix(overTheBound, bean))
										.getReason().contains(grows + "1000 characters, which would make text of 1001000 characters, more than 1000000")),
					() -> assertEquals("xxaxxbxxcxx", evaluator.evaluateDataWithoutPrefixOrSuffix("'abc'.replace('', 'xx')", bean)),
					() -> assertEquals(999 + (1000 * 999),
										((String) evaluator.evaluateDataWithoutPrefixOrSuffix("'" + nine + "'.replace('', '" + "x".repeat(999) + "')", bean)).length()),
					() -> assertTrue(assertThrows(RefusedExpressionException.class,
													() -> evaluator.evaluateDataWithoutPrefixOrSuffix(emptyTargetOverTheBound, bean))
										.getReason().contains(grows + "999 characters, which would make text of 1000999 characters"), "an empty target"),
					() -> assertEquals("bbb", evaluator.evaluateDataWithoutPrefixOrSuffix("'aaaaaa'.replace('aa', 'b')", bean)),
					() -> assertEquals(2 * DataELResolver.MAX_TEXT_LENGTH,
										((String) evaluator.evaluateDataWithoutPrefixOrSuffix("bean.text.replace('a', 'b')", large)).length()),
					() -> assertEquals(DataELResolver.MAX_TEXT_LENGTH,
										((String) evaluator.evaluateDataWithoutPrefixOrSuffix("bean.text.replace('aa', 'b')", large)).length()));
		String[][] refused = {{"'a'.indent(5)", "the method indent on "},
								{"'%5000000s'.formatted('a')", "the method formatted on "},
								{"'a'.matches('a')", "the method matches on "},
								{"'aaa'.replaceAll('a', 'b')", "the method replaceAll on "},
								{"'aaa'.replaceFirst('a', 'b')", "the method replaceFirst on "},
								{"'a,b'.split(',')", "the method split on "},
								{"'a'.replace('a', '" + "b".repeat(1001) + "').replace('b', '" + "c".repeat(1000) + "')", grows + "1001 characters"}};
		assertAll(Stream.of(refused).map(form -> (Executable) () -> {
			String message = assertThrows(RefusedExpressionException.class, () -> second(form[0], bean), form[0]).getReason();
			assertTrue(message.contains(form[1]), form[0] + ": " + message);
		}));
	}

	/**
	 * Asserts that something is refused for a reason within a second, on another thread bound to this thread's
	 * persistence, so that a refusal that comes too late is stopped rather than waited for.
	 *
	 * @param reason	what the reason holds
	 * @param executable	what is refused
	 */
	static void assertRefusedWithinASecond(String reason, Executable executable) {
		AbstractPersistence persistence = AbstractPersistence.get();
		assertTimeoutPreemptively(Duration.ofSeconds(1), () -> {
			ThreadLocalPersistenceTestUtil.setThreadLocalPersistence(persistence);
			try {
				String actual = assertThrows(RefusedExpressionException.class, executable).getReason();
				assertTrue(actual.contains(reason), actual);
			}
			finally {
				ThreadLocalPersistenceTestUtil.clearThreadLocalPersistence();
			}
		});
	}

	/**
	 * Builds a chain of five calls of {@code replace} on {@code 'a'}, each replacing {@code a} with a run of it.
	 *
	 * @param run	the length of each run
	 * @return	the expression
	 */
	static String replaceChain(int run) {
		String call = ".replace('a','" + "a".repeat(run) + "')";
		return "'a'" + call.repeat(5);
	}

	/**
	 * A Skyve decimal made from data, by a constructor or a decimal function from text or a big decimal, is refused
	 * beyond {@link DataELResolver#MAX_DECIMAL_DIGITS} digits before or after the point, counted with the exponent
	 * applied, before it is scaled: the gate refuses a literal so, or in other than plain notation; the second layer
	 * and the bounded decimal functions ({@link DataDecimalFunctions}) refuse any value so behind a gate that accepts
	 * everything, when evaluated and when validated. At the bound it is made, and text that is not a number fails
	 * naming the expression.
	 */
	@Test
	void aDecimalBeyondTheBoundIsRefused() {
		ELExpressionEvaluator evaluator = new ELExpressionEvaluator(true);
		DataBean bean = new DataBean();
		Customer customer = customer();
		DocumentImpl document = document();
		String[][] refused = {{"Decimal2('1e999999')", "Decimal2"},
								{"Decimal5('1e-999999')", "Decimal5"},
								{"Decimal10(' 1e65 ')", "Decimal10"},
								{"newDecimal2FromString('1e999999')", "Decimal2"},
								{"newDecimal5FromString('1e-999999')", "Decimal5"},
								{"newDecimal10FromString('1e64')", "Decimal10"},
								{"newDecimal2FromBigDecimal('1e999999')", "Decimal2"},
								{"newDecimal5FromBigDecimal('1e-65')", "Decimal5"},
								{"newDecimal10FromBigDecimal('1e999999')", "Decimal10"}};
		assertAll(Stream.of(refused).flatMap(form -> {
			String refusal = RefusedExpressionException.message(form[0], "a " + form[1] + " beyond 64 digits before or after the point");
			String gated = "Expression " + form[0] + ' ' + REFUSED;
			return Stream.of((Executable) () -> assertTrue(assertThrows(RefusedExpressionException.class,
																			() -> evaluator.evaluateDataWithoutPrefixOrSuffix(form[0], bean),
																			form[0]).getReason().startsWith(gated)),
								() -> assertTrue(evaluator.validateDataWithoutPrefixOrSuffix(form[0], null, customer, null, document).startsWith(gated)),
								() -> assertEquals(refusal, assertThrows(RefusedExpressionException.class, () -> second(form[0], bean), form[0]).getReason()),
								() -> assertEquals(refusal, evaluator.validateData(ACCEPTING, form[0], null, customer, document), form[0]));
		}));
		String max = "1" + "0".repeat(63);
		assertAll(() -> assertEquals(new Decimal2(max), second("Decimal2('1e63')", bean)),
					() -> assertEquals(new Decimal2(max), second("newDecimal2FromString('" + max + "')", bean)),
					() -> assertEquals(new Decimal5("1.5"), second("newDecimal5FromBigDecimal(1.5)", bean)),
					() -> assertEquals(new Decimal10("1.5"), evaluator.evaluateDataWithoutPrefixOrSuffix("newDecimal10FromString('1.5')", bean)),
					() -> assertEquals(new Decimal2("1e-64"), second("newDecimal2FromString('1e-64')", bean)),
					() -> assertTrue(assertThrows(DomainException.class, () -> second("newDecimal2FromString('x')", bean))
										.getMessage().startsWith("Expression newDecimal2FromString('x') cannot be evaluated: "), "text that is not a number"),
					() -> assertNull(evaluator.validateData(ACCEPTING, "newDecimal2FromString('" + max + "')", null, customer, document)));
	}

	/**
	 * Behind a gate that accepts everything, a whole number is refused where EL would narrow it to another: beyond
	 * either end of an {@code int}, {@code short}, {@code byte} or {@code char} parameter, at fixed or variable arity, or
	 * a number that is not whole; each end itself is taken. When an overload of the name and arity that EL would rather
	 * call takes the number widely ({@code long}), nothing is refused; an overload that takes text is not wide, nor is a
	 * {@code long} one that another argument does not match ({@code mixed}) or of variable arity ({@code fixvar}), which
	 * EL calls only after the narrowing one, so the number is still refused. Nor is a parameter the guard does not know
	 * as wide, though it holds the number whole ({@code Comparable}): the guard refuses rather than guess.
	 */
	@Test
	void aWholeNumberANarrowParameterCannotTakeIsRefused() {
		Ranges bean = new Ranges();
		Object[][] taken = {{"bean.narrowInt(2147483647)", "int 2147483647"},
							{"bean.narrowInt(-2147483648)", "int -2147483648"},
							{"bean.narrowShort(32767)", "short 32767"},
							{"bean.narrowShort(-32768)", "short -32768"},
							{"bean.narrowByte(127)", "byte 127"},
							{"bean.narrowByte(-128)", "byte -128"},
							{"bean.narrowChar(65535)", "char 65535"},
							{"bean.narrowChar(0)", "char 0"},
							{"bean.vararg()", "varargs"},
							{"bean.vararg(1, 2147483647, -2147483648)", "varargs 1 2147483647 -2147483648"},
							{"bean.wide(5)", "long 5"},
							{"bean.wide(5000000000)", "long 5000000000"},
							{"bean.wide(-5000000000)", "long -5000000000"},
							{"bean.textual(5)", "int 5"},
							{"bean.mixed(5, 'x')", "int 5 x"},
							{"bean.fixvar(5)", "int 5"},
							{"bean.fixvar(1, 5000000000)", "longs 1 5000000000"},
							{"bean.comparable(5)", "comparable 5"}};
		String[][] refused = {{"bean.narrowInt(2147483648)", "the argument 2147483648 of narrowInt, beyond the range of its int parameter"},
								{"bean.narrowInt(-2147483649)", "the argument -2147483649 of narrowInt, beyond the range of its int parameter"},
								{"bean.narrowShort(32768)", "the argument 32768 of narrowShort, beyond the range of its short parameter"},
								{"bean.narrowShort(-32769)", "the argument -32769 of narrowShort, beyond the range of its short parameter"},
								{"bean.narrowByte(128)", "the argument 128 of narrowByte, beyond the range of its byte parameter"},
								{"bean.narrowByte(-129)", "the argument -129 of narrowByte, beyond the range of its byte parameter"},
								{"bean.narrowChar(65536)", "the argument 65536 of narrowChar, beyond the range of its char parameter"},
								{"bean.narrowChar(-1)", "the argument -1 of narrowChar, beyond the range of its char parameter"},
								{"bean.vararg(4294967298)", "the argument 4294967298 of vararg, beyond the range of its int parameter"},
								{"bean.vararg(1, 4294967298)", "the argument 4294967298 of vararg, beyond the range of its int parameter"},
								{"bean.vararg(1, -2147483649, 3)", "the argument -2147483649 of vararg, beyond the range of its int parameter"},
								{"bean.textual(5000000000)", "the argument 5000000000 of textual, beyond the range of its int parameter"},
								{"bean.mixed(5000000000, 'x')", "the argument 5000000000 of mixed, beyond the range of its int parameter"},
								{"bean.mixed(5000000000, 7)", "the argument 5000000000 of mixed, beyond the range of its int parameter"},
								{"bean.fixvar(5000000000)", "the argument 5000000000 of fixvar, beyond the range of its int parameter"},
								{"bean.comparable(5000000000)", "the argument 5000000000 of comparable, beyond the range of its int parameter"},
								{"bean.narrowInt(1.5)", "the argument 1.5 of narrowInt, which is not a whole number"},
								{"bean.items[1.5]", "the index 1.5, which is not a whole number"},
								{"bean.items[2147483648]", "the index 2147483648, beyond the range of a whole number EL can index with"}};
		assertAll(Stream.of(taken).map(form -> (Executable) () -> assertEquals(form[1], second((String) form[0], bean), (String) form[0])));
		assertAll(Stream.of(refused).map(form -> (Executable) () -> assertEquals(RefusedExpressionException.message(form[0], form[1]),
																					assertThrows(RefusedExpressionException.class, () -> second(form[0], bean), form[0]).getReason())));
	}

	/**
	 * A {@code null} from data given to a value's own method (a decimal's {@code add}, a date's {@code isAfter}, text's
	 * {@code contains}), or met by EL ({@code +=}), is described as a value that is {@code null}, not in Java's words
	 * about the method's internals; a {@code NullPointerException} a project's method throws is described as itself.
	 */
	@Test
	void aNullValueIsDescribedAsOneAndAProjectsNullPointerAsItself() {
		Ranges bean = new Ranges();
		String[] nullValues = {"bean.amount.add(bean.none)", "bean.day.isAfter(bean.none)", "bean.text.contains(bean.none)", "'a' += bean.none"};
		assertAll(Stream.of(nullValues).map(expression -> (Executable) () -> assertEquals("Expression " + expression + " cannot be evaluated: a value it uses is null",
																							assertThrows(DomainException.class, () -> second(expression, bean), expression).getMessage())));
		String project = assertThrows(DomainException.class, () -> second("bean.broken()", bean)).getMessage();
		assertAll(() -> assertTrue(project.startsWith("Expression bean.broken() cannot be evaluated: "), project),
					() -> assertTrue(project.contains("the project's own null"), project));
	}

	/**
	 * Builds a valid line of points along the x axis.
	 *
	 * @param points	how many points
	 * @param y	the line's y ordinate
	 */
	private static Geometry line(int points, double y) {
		Coordinate[] coordinates = new Coordinate[points];
		for (int i = 0; i < points; i++) {
			coordinates[i] = new Coordinate(i, y + (i % 2));
		}
		return new GeometryFactory().createLineString(coordinates);
	}

	/**
	 * Builds a customer whose test module holds {@link #document()}, whose bean class is {@link Greeter} (so that the
	 * gate types the methods the application allows on it), and the child document of its collection.
	 */
	private static Customer customer() {
		Customer customer = mock(Customer.class);
		Module module = mock(Module.class);
		DocumentImpl child = new DocumentImpl();
		child.setOwningModuleName("test");
		child.setName("Child");
		when(customer.getModule("test")).thenReturn(module);
		when(module.getDocument(customer, "Child")).thenReturn(child);
		DocumentImpl document = spy(document());
		try {
			doReturn(Greeter.class).when(document).getBeanClass(customer);
		}
		catch (ClassNotFoundException e) {
			throw new IllegalStateException(e);
		}
		when(module.getDocument(customer, "Data")).thenReturn(document);
		return customer;
	}

	/**
	 * Builds the metadata of {@link DataBean}: text, a collection of children and the Level enumeration.
	 */
	private static DocumentImpl document() {
		DocumentImpl result = new DocumentImpl();
		result.setOwningModuleName("test");
		result.setName("Data");
		Text text = new Text();
		text.setName("text");
		result.putAttribute(text);
		CollectionImpl items = new CollectionImpl();
		items.setName("items");
		items.setDocumentName("Child");
		result.putAttribute(items);
		Enumeration level = mock(Enumeration.class);
		when(level.getName()).thenReturn("level");
		when(level.getAttributeType()).thenReturn(AttributeType.enumeration);
		when(level.toJavaIdentifier()).thenReturn("Level");
		List<Enumeration.EnumeratedValue> values = new ArrayList<>();
		for (DataBean.Level constant : DataBean.Level.values()) {
			Enumeration.EnumeratedValue value = new Enumeration.EnumeratedValue();
			value.setCode(constant.name());
			value.setName(constant.name());
			values.add(value);
		}
		when(level.getValues()).thenReturn(values);
		doReturn(DataBean.Level.class).when(level).getImplementingType();
		doReturn(DataBean.Level.class).when(level).getImplementingType(any());
		result.putAttribute(level);
		org.skyve.impl.metadata.model.document.field.Geometry shape = new org.skyve.impl.metadata.model.document.field.Geometry();
		shape.setName("shape");
		result.putAttribute(shape);
		return result;
	}
}
