package org.skyve.impl.bind.gate;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.lang.reflect.Method;
import java.lang.reflect.Modifier;
import java.time.LocalDate;
import java.time.LocalDateTime;
import java.time.LocalTime;
import java.util.ArrayList;
import java.util.EnumMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeSet;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.locationtech.jts.geom.Geometry;
import org.skyve.domain.types.DateOnly;
import org.skyve.domain.types.DateTime;
import org.skyve.domain.types.Decimal10;
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.Decimal5;
import org.skyve.domain.types.TimeOnly;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.bind.ELFunctions;
import org.skyve.impl.bind.gate.GateTypes.Kind;
import org.skyve.impl.bind.gate.MethodAllowList.Entry;
import org.skyve.impl.bind.gate.MethodAllowList.Receiver;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.user.User;

/**
 * The gate's tables against the classes they describe: every allowed method, refused method and mutator is a public
 * method of its receiver's class; every function is a public static method of {@link ELFunctions}; "did you mean";
 * the type helpers; and every subclass of the sealed {@link Node} and {@link GateType} handled (seam rule 17).
 */
class GateTablesTest {
	/** The Java classes of each receiver type. */
	private static final Map<Receiver, List<Class<?>>> CLASSES = new EnumMap<>(Map.of(Receiver.TEXT, List.of(String.class),
																						Receiver.DECIMAL, List.of(Decimal2.class, Decimal5.class, Decimal10.class),
																						Receiver.DATE, List.of(DateOnly.class),
																						Receiver.TIME, List.of(TimeOnly.class),
																						Receiver.DATE_TIME, List.of(DateTime.class),
																						Receiver.TIMESTAMP, List.of(Timestamp.class),
																						Receiver.LOCAL_DATE, List.of(LocalDate.class),
																						Receiver.LOCAL_DATE_TIME, List.of(LocalDateTime.class),
																						Receiver.LOCAL_TIME, List.of(LocalTime.class),
																						Receiver.GEOMETRY, List.of(Geometry.class)));

	/** Every allowed method is a public, non-static method of its receiver's classes with as many parameters. */
	@Test
	@SuppressWarnings("static-method") // JUnit runs instance methods
	void allowedMethodsExist() {
		List<Executable> checks = new ArrayList<>();
		for (Entry entry : MethodAllowList.entries()) {
			for (Class<?> type : CLASSES.get(entry.receiver())) {
				checks.add(() -> assertTrue(hasMethod(type, entry.name(), entry.parameters().size()), type.getSimpleName() + '.' + entry.name()));
			}
		}
		assertAll(checks);
	}

	/** Refused methods and mutators are real methods, never on the list. */
	@Test
	@SuppressWarnings("static-method") // JUnit runs instance methods
	void refusalsAndMutators() {
		Map<Receiver, List<String>> refused = Map.of(Receiver.TEXT, List.of("repeat"),
														Receiver.DECIMAL, List.of("pow", "approximately", "bigDecimalValue"));
		Map<Receiver, List<String>> mutators = Map.of(Receiver.DATE, List.of("setTime", "setYear", "setMonth", "setDate", "setHours", "setMinutes", "setSeconds"),
														Receiver.GEOMETRY, List.of("apply", "setSRID", "setUserData", "normalize", "geometryChanged"));
		List<Executable> checks = new ArrayList<>();
		refused.forEach((receiver, names) -> names.forEach(name -> checks.add(() -> {
			assertNotNull(MethodAllowList.refusal(receiver, name), name);
			assertTrue(MethodAllowList.lookup(receiver, name).isEmpty(), name);
			assertTrue(hasMethod(CLASSES.get(receiver).get(0), name, -1), name);
		})));
		mutators.forEach((receiver, names) -> names.forEach(name -> checks.add(() -> {
			assertTrue(MethodAllowList.isMutator(receiver, name), name);
			assertTrue(MethodAllowList.lookup(receiver, name).isEmpty(), name);
			assertTrue(hasMethod(CLASSES.get(receiver).get(0), name, -1), name);
		})));
		checks.add(() -> assertNull(MethodAllowList.refusal(Receiver.TEXT, "trim")));
		checks.add(() -> assertFalse(MethodAllowList.isMutator(Receiver.DATE, "before")));
		assertAll(checks);
	}

	/** The receiver of each type, and the names, sorted. */
	@Test
	@SuppressWarnings("static-method") // JUnit runs instance methods
	void receivers() {
		Set<String> text = MethodAllowList.names(Receiver.TEXT);
		assertAll(() -> assertEquals(Receiver.TEXT, MethodAllowList.receiver(GateType.STRING)),
					() -> assertEquals(Receiver.TEXT, MethodAllowList.receiver(GateFixture.value(AttributeType.memo))),
					() -> assertEquals(Receiver.DECIMAL, MethodAllowList.receiver(GateFixture.value(AttributeType.decimal10))),
					() -> assertEquals(Receiver.TIMESTAMP, MethodAllowList.receiver(GateFixture.value(AttributeType.timestamp))),
					() -> assertEquals(Receiver.LOCAL_TIME, MethodAllowList.receiver(GateType.of(LocalTime.class))),
					() -> assertEquals(Receiver.GEOMETRY, MethodAllowList.receiver(GateFixture.value(AttributeType.geometry))),
					() -> assertNull(MethodAllowList.receiver(GateType.LONG)),
					() -> assertNull(MethodAllowList.receiver(GateFixture.value(AttributeType.content))),
					() -> assertEquals(new ArrayList<>(new TreeSet<>(text)), new ArrayList<>(text)),
					() -> assertTrue(MethodAllowList.names().containsAll(text)));
	}

	/** Every function of the gate's list is a public static method of {@link ELFunctions} with as many parameters. */
	@Test
	@SuppressWarnings("static-method") // JUnit runs instance methods
	void functionsExist() {
		List<Executable> checks = new ArrayList<>();
		List<GateFunctions.Function> all = new ArrayList<>(GateFunctions.functions());
		all.addAll(GateFunctions.constructors());
		for (GateFunctions.Function function : all) {
			if (! GateFunctions.DECIMAL_CONSTRUCTORS.contains(function.name())) {
				checks.add(() -> assertTrue(hasStatic(function.name(), function.parameters().size()), function.name()));
			}
		}
		Set<String> names = GateFunctions.names();
		checks.add(() -> assertEquals(new ArrayList<>(new TreeSet<>(names)), new ArrayList<>(names)));
		checks.add(() -> assertNotNull(GateFunctions.get("daysBetween")));
		checks.add(() -> assertNull(GateFunctions.get("newDateOnlyFromMillis")));
		assertAll(checks);
	}

	/** "Did you mean": within two edits, ties sorted, a difference of case closest. */
	@Test
	@SuppressWarnings("static-method") // JUnit runs instance methods
	void suggestions() {
		assertAll(() -> assertEquals(List.of("name"), Suggestions.closest("nmae", List.of("name", "notes", "amount"))),
					() -> assertEquals(List.of("Name"), Suggestions.closest("name", List.of("nam", "Name"))),
					() -> assertEquals(List.of("bat", "cat"), Suggestions.closest("at", List.of("cat", "bat", "xyzw"))),
					() -> assertEquals(List.of(), Suggestions.closest("Math", List.of("stash", "bean"))),
					() -> assertEquals(List.of(), Suggestions.closest("x", List.of("x"))),
					() -> assertEquals(3, Suggestions.distance("abcdef", "a", 2)),
					() -> assertEquals(3, Suggestions.distance("kitten", "sitting", 5)));
	}

	/** Each subclass of the sealed {@link GateType} has a kind and a description. */
	@Test
	@SuppressWarnings("static-method") // JUnit runs instance methods
	void everyGateTypeIsHandled() {
		GateFixture fixture = new GateFixture();
		Map<Class<?>, GateType> samples = new LinkedHashMap<>();
		samples.put(GateType.Value.class, GateFixture.value(AttributeType.text));
		samples.put(GateType.Java.class, GateType.of(User.class));
		samples.put(GateType.Beans.class, new GateType.Beans(fixture.order, true));
		samples.put(GateType.Fields.class, new GateType.Fields(Map.of(), null, true));
		samples.put(GateType.Statics.class, new GateType.Statics("Status", null, fixture.status));
		samples.put(GateType.Untyped.class, GateType.UNTYPED);
		samples.put(GateType.Unknown.class, GateType.UNKNOWN);
		samples.put(GateType.Null.class, GateType.NULL);
		Map<String, String> described = new LinkedHashMap<>();
		Map<String, Kind> kinds = new LinkedHashMap<>();
		for (GateType sample : samples.values()) {
			described.put(sample.getClass().getSimpleName(), GateTypes.describe(sample));
			kinds.put(sample.getClass().getSimpleName(), GateTypes.kind(sample));
		}
		assertAll(() -> assertEquals(Set.of(GateType.class.getPermittedSubclasses()), samples.keySet()),
					() -> assertEquals(List.of("text", "User", "a list of test.Order", "a list of rows", "the enumeration Status",
												"an untyped value", "an unknown value", "null"),
										new ArrayList<>(described.values())),
					() -> assertEquals(List.of(Kind.TEXT, Kind.OTHER, Kind.BEANS, Kind.ROWS, Kind.STATICS, Kind.UNTYPED, Kind.UNKNOWN, Kind.NULL),
										new ArrayList<>(kinds.values())));
	}

	/** Each subclass of the sealed {@link Node} is typed. */
	@Test
	@SuppressWarnings("static-method") // JUnit runs instance methods
	void everyNodeIsHandled() {
		GateContext data = new GateFixture().data(null);
		Map<Class<?>, String> samples = new LinkedHashMap<>();
		samples.put(Node.StringLiteral.class, "'x'");
		samples.put(Node.WholeLiteral.class, "1");
		samples.put(Node.DecimalLiteral.class, "Decimal2('1')");
		samples.put(Node.BooleanLiteral.class, "true");
		samples.put(Node.NullLiteral.class, "null");
		samples.put(Node.Identifier.class, "bean");
		samples.put(Node.Property.class, "bean.name");
		samples.put(Node.Index.class, "bean.lines[0]");
		samples.put(Node.MethodCall.class, "bean.name.trim()");
		samples.put(Node.FunctionCall.class, "today()");
		samples.put(Node.Unary.class, "-1");
		samples.put(Node.Binary.class, "1 + 1");
		samples.put(Node.Conditional.class, "true ? 1 : 2");
		List<Executable> checks = new ArrayList<>();
		checks.add(() -> assertEquals(Set.of(Node.class.getPermittedSubclasses()), samples.keySet()));
		checks.add(() -> assertTrue(ExpressionParser.parse("1.5") instanceof Node.DecimalLiteral));
		samples.forEach((type, text) -> checks.add(() -> {
			GateResult result = Typing.check(text, data);
			assertAll(text, () -> assertEquals(List.of(), Typing.messages(result)), () -> assertNotNull(result.type()));
		}));
		assertAll(checks);
	}

	/** The gate lists the functions and members it types. */
	@Test
	@SuppressWarnings("static-method") // JUnit runs instance methods
	void gate() {
		GateContext data = new GateFixture().data(null);
		ExpressionGate gate = ExpressionGate.get();
		assertAll(() -> assertEquals(GateFunctions.names(), gate.functions()),
					() -> assertEquals(ExpressionTyper.members(GateType.STRING, data), gate.members(GateType.STRING, data)));
	}

	private static boolean hasMethod(Class<?> type, String name, int parameters) {
		for (Method method : type.getMethods()) {
			if (name.equals(method.getName()) && (! Modifier.isStatic(method.getModifiers())) &&
					((parameters < 0) || (method.getParameterCount() == parameters))) {
				return true;
			}
		}
		return false;
	}

	private static boolean hasStatic(String name, int parameters) {
		for (Method method : ELFunctions.class.getMethods()) {
			if (name.equals(method.getName()) && Modifier.isStatic(method.getModifiers()) && (method.getParameterCount() == parameters)) {
				return true;
			}
		}
		return false;
	}
}
