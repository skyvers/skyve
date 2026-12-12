package org.skyve.impl.bind;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.SortedMap;
import java.util.TreeMap;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.locationtech.jts.geom.Coordinate;
import org.locationtech.jts.geom.GeometryFactory;
import org.skyve.domain.DynamicBean;
import org.skyve.domain.types.DateOnly;
import org.skyve.domain.types.DateTime;
import org.skyve.domain.types.Decimal10;
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.Decimal5;
import org.skyve.domain.types.TimeOnly;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.bind.gate.ExpressionGate;
import org.skyve.impl.bind.gate.GateContext;
import org.skyve.impl.bind.gate.GateProblem;
import org.skyve.impl.bind.gate.GateResult;
import org.skyve.impl.bind.gate.GateType;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.metadata.model.document.field.Text;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.User;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Probes the glue between the EL gate and the data and task modes with gates that record what they are asked and
 * answer as told: what each entry point asks the gate (mode, customer, document, names and target), that a refusal
 * stops evaluation before anything runs, the refusal's message, the task's types by declaration and by value, and
 * completion from the gate's types and members, which evaluates nothing.
 */
@SuppressWarnings("static-method")
class ExpressionGateWiringTest {
	private static final String TEST = "test";
	private static final String DATA = "Data";
	private static final String TEXT = "text";
	private static final String BEAN = "bean";
	private static final String PROPERTY = "el.gate.wiring.probe";

	/** A problem as the gate gives one. */
	private static final GateProblem PROBLEM = new GateProblem(5, 1, 1, 6, "decimalOperator", "* with a decimal2 side",
																"a Decimal method", "bean.total.multiply(2)",
																"At column 6: * with a decimal2 side gives a wrong answer in EL. Write bean.total.multiply(2).");

	/** The problem as a refusal shows it: its rule, then its message. */
	private static final String SHOWN = "[decimalOperator] " + PROBLEM.message();

	/**
	 * A gate that records the contexts it is asked to check, answers with a given result, and lists given members and
	 * functions.
	 */
	private static final class RecordingGate implements ExpressionGate {
		private final List<String> texts = new ArrayList<>();
		private final List<GateContext> contexts = new ArrayList<>();
		private final List<GateType> receivers = new ArrayList<>();
		private final GateResult result;
		private final List<String> members;
		private final Set<String> functions;

		private RecordingGate(@Nonnull GateResult result) {
			this(result, List.of(), Set.of());
		}

		private RecordingGate(@Nonnull GateResult result, @Nonnull List<String> members, @Nonnull Set<String> functions) {
			this.result = result;
			this.members = members;
			this.functions = functions;
		}

		@Override
		public @Nonnull GateResult check(@Nonnull String text, @Nonnull GateContext context) {
			texts.add(text);
			contexts.add(context);
			return result;
		}

		@Override
		public @Nonnull List<String> members(@Nonnull GateType receiver, @Nonnull GateContext context) {
			receivers.add(receiver);
			return members;
		}

		@Override
		public @Nonnull Set<String> functions() {
			return functions;
		}
	}

	/** A bean of test.Data. */
	private static final class DataBean extends DynamicBean {
		private static final long serialVersionUID = 1L;

		DataBean() {
			super(TEST, DATA, new HashMap<>(Map.of(TEXT, "hello")));
		}
	}

	private Customer customer;
	private DocumentImpl document;
	private SortedMap<String, Object> stash;

	@BeforeEach
	void bindPersistence() throws Exception {
		customer = mock(Customer.class);
		Module module = mock(Module.class);
		document = new DocumentImpl();
		document.setOwningModuleName(TEST);
		document.setName(DATA);
		Text text = new Text();
		text.setName(TEXT);
		document.putAttribute(text);
		when(customer.getModule(TEST)).thenReturn(module);
		when(module.getDocument(customer, DATA)).thenReturn(document);
		AbstractPersistence persistence = mock(AbstractPersistence.class);
		User user = mock(User.class);
		when(user.getCustomer()).thenReturn(customer);
		when(persistence.getUser()).thenReturn(user);
		stash = new TreeMap<>();
		when(persistence.getStash()).thenReturn(stash);
		ThreadLocalPersistenceTestUtil.setThreadLocalPersistence(persistence);
		System.clearProperty(PROPERTY);
	}

	@AfterEach
	void unbindPersistence() throws Exception {
		ThreadLocalPersistenceTestUtil.clearThreadLocalPersistence();
		System.clearProperty(PROPERTY);
	}

	@Test
	void aRefusalNamesTheExpressionAndGivesEveryProblemsRuleAndMessage() {
		GateProblem second = new GateProblem(0, 4, 1, 1, "unknownName", "bean", "a name", null, "At column 1: no such name.");
		assertAll(() -> assertEquals("Expression bean.x * 2 is refused in text from data: " + SHOWN + " [unknownName] " + second.message(),
										RefusedExpressionException.byGate("bean.x * 2", List.of(PROBLEM, second), false).getReason()),
					() -> assertEquals("Expression a < b is refused in a task expression: " + SHOWN,
										RefusedExpressionException.byGate("a < b", List.of(PROBLEM), true).getReason()),
					() -> assertEquals("Expression a &lt; b is refused in a task expression: " + SHOWN,
										RefusedExpressionException.byGate("a < b", List.of(PROBLEM), true).getMessage(), "escaped as markup"));
	}

	@Test
	void evaluationAsksTheGateWithTheBeansDocumentAndStopsAtARefusal() {
		RecordingGate accepting = new RecordingGate(GateResult.accept(GateType.STRING));
		DataBean bean = new DataBean();
		Object value = ELExpressionEvaluator.evaluateData(accepting, "bean.text", bean);
		GateContext context = accepting.contexts.get(0);
		assertAll(() -> assertEquals("hello", value),
					() -> assertEquals(List.of("bean.text"), accepting.texts),
					() -> assertEquals(GateContext.Mode.DATA, context.mode()),
					() -> assertSame(customer, context.customer()),
					() -> assertSame(document, context.document()),
					() -> assertEquals(Map.of(), context.names()),
					() -> assertNull(context.target()));

		RecordingGate refusing = new RecordingGate(GateResult.refuse(List.of(PROBLEM)));
		// a second layer that would run the expression: the stash is a map whose put the data mode refuses, so the
		// side effect is proven absent by the stash staying empty and by the gate's message, not the resolver's
		RefusedExpressionException e = assertThrows(RefusedExpressionException.class,
														() -> ELExpressionEvaluator.evaluateData(refusing, "stash.put('k', 'v')", bean));
		assertAll(() -> assertEquals("Expression stash.put('k', 'v') is refused in text from data: " + SHOWN, e.getReason()),
					() -> assertTrue(stash.isEmpty(), "nothing evaluated"));
	}

	@Test
	void evaluationWithoutAUserOrOfAnUnnamedBeanChecksSyntaxOnly() throws Exception {
		RecordingGate gate = new RecordingGate(GateResult.accept(GateType.UNKNOWN));
		DynamicBean unnamed = mock(DynamicBean.class);
		ELExpressionEvaluator.evaluateData(gate, "1", unnamed);
		ELExpressionEvaluator.evaluateData(gate, "1", null);
		AbstractPersistence persistence = mock(AbstractPersistence.class);
		ThreadLocalPersistenceTestUtil.setThreadLocalPersistence(persistence);
		ELExpressionEvaluator.evaluateData(gate, "1", new DataBean());
		assertAll(() -> assertSame(customer, gate.contexts.get(0).customer()),
					() -> assertNull(gate.contexts.get(0).document(), "a bean that names no document"),
					() -> assertNull(gate.contexts.get(1).document(), "no bean"),
					() -> assertNull(gate.contexts.get(2).customer(), "no user"),
					() -> assertNull(gate.contexts.get(2).document(), "no user"));
	}

	@Test
	void validationAsksTheGateWithTheDocumentAndTargetAndReportsItsRefusal() {
		RecordingGate refusing = new RecordingGate(GateResult.refuse(List.of(PROBLEM)));
		ELExpressionEvaluator el = new ELExpressionEvaluator(true);
		ELExpressionEvaluator rtel = new ELExpressionEvaluator(false);
		assertAll(() -> assertEquals("Expression bean.x is refused in text from data: " + SHOWN,
										el.validateData(refusing, "bean.x", Boolean.class, customer, document)),
					() -> assertEquals("Expression bean.x is refused in text from data: " + SHOWN,
										rtel.validateData(refusing, "bean.x", null, customer, document)));
		RecordingGate accepting = new RecordingGate(GateResult.accept(GateType.UNKNOWN));
		assertAll(() -> assertNull(el.validateData(accepting, "bean.text", String.class, customer, document)),
					() -> assertNull(el.validateData(accepting, "1", Object.class, customer, document)),
					() -> assertNull(rtel.validateData(accepting, "1", null, null, document)));
		List<GateContext> contexts = refusing.contexts;
		contexts.addAll(accepting.contexts);
		assertAll(() -> assertEquals(GateType.BOOLEAN, contexts.get(0).target()),
					() -> assertSame(document, contexts.get(0).document()),
					() -> assertSame(document, contexts.get(1).document(), "rtel is typed as el"),
					() -> assertNull(contexts.get(1).target()),
					() -> assertEquals(GateType.STRING, contexts.get(2).target()),
					() -> assertNull(contexts.get(3).target(), "Object is any type"),
					() -> assertNull(contexts.get(4).customer()),
					() -> assertNull(contexts.get(4).document(), "no customer, no types"));
	}

	/**
	 * An inline condition is checked with a boolean target: the gate refuses text where a boolean is needed.
	 */
	@Test
	void validateConditionDataChecksAnInlineConditionAsABoolean() {
		String text = BindUtil.validateConditionData("{el:bean.text}", customer, null, document);
		String negated = BindUtil.validateConditionData("not{el:bean.text}", customer, null, document);
		String needed = "the expression gives text, where boolean is needed";
		assertAll(() -> assertTrue((text != null) && text.contains(needed), text),
					() -> assertTrue((negated != null) && negated.contains(needed), negated),
					() -> assertNull(BindUtil.validateConditionData("{el:bean.text == 'x'}", customer, null, document)));
	}

	@Test
	void theTaskModeAsksTheGateWithTheNamesTypedAndStopsAtARefusal() {
		RecordingGate accepting = new RecordingGate(GateResult.accept(GateType.UNKNOWN));
		Map<String, Object> variables = new LinkedHashMap<>();
		variables.put("amount", new Decimal2("1.50"));
		variables.put("name", null);
		Map<String, Object> bean = new LinkedHashMap<>();
		bean.put("contact.name", "Fred");
		bean.put("lines", List.of(Map.of("bizId", "b1", "price", new Decimal5("1"))));
		assertEquals("Fred", TaskExpressionEvaluator.evaluate(accepting, "{el:bean.contact.name}", variables, bean));
		GateContext context = accepting.contexts.get(0);
		Map<String, GateType> expected = new LinkedHashMap<>();
		expected.put("amount", new GateType.Value(AttributeType.decimal2, null));
		expected.put("name", GateType.UNKNOWN);
		expected.put(BEAN, new GateType.Fields(Map.of("contact.name", GateType.STRING,
														"lines", new GateType.Fields(Map.of("bizId", GateType.STRING,
																							"price", new GateType.Value(AttributeType.decimal5, null)),
																					null, true)),
												null, false));
		assertAll(() -> assertEquals(GateContext.Mode.TASK, context.mode()),
					() -> assertSame(customer, context.customer()),
					() -> assertEquals(expected, context.names()),
					() -> assertEquals(List.of("amount", "name", BEAN), new ArrayList<>(context.names().keySet()), "in order"));

		RecordingGate refusing = new RecordingGate(GateResult.refuse(List.of(PROBLEM)));
		Map<String, Object> view = new HashMap<>();
		RefusedExpressionException e = assertThrows(RefusedExpressionException.class,
														() -> TaskExpressionEvaluator.evaluate(refusing, "Total {el:bean.contact.name}", variables, view));
		assertEquals("Expression bean.contact.name is refused in a task expression: " + SHOWN, e.getReason());
	}

	@Test
	void typingAsksTheGateWithTheNamesTypedByTheirDeclarations() {
		RecordingGate accepting = new RecordingGate(GateResult.accept(GateType.UNKNOWN));
		Map<String, Class<?>> variables = new LinkedHashMap<>();
		variables.put("amount", Decimal10.class);
		variables.put("quantity", Long.class);
		variables.put(BEAN, String.class); // reserved: reported at its declaration, left out here
		TaskExpressionEvaluator.typeOf(accepting, "{el:amount} and {text}", variables, customer, document);
		TaskExpressionEvaluator.typeOf(accepting, "{el:amount}", variables, customer, null);
		Map<String, GateType> expected = new LinkedHashMap<>();
		expected.put("amount", new GateType.Value(AttributeType.decimal10, null));
		expected.put("quantity", GateType.LONG);
		Map<String, GateType> withBean = new LinkedHashMap<>(expected);
		withBean.put(BEAN, new GateType.Fields(Map.of(), document, false));
		assertAll(() -> assertEquals(List.of("amount", "bean.text", "amount"), accepting.texts, "a binding part is checked as bean.<binding>"),
					() -> assertEquals(withBean, accepting.contexts.get(0).names()),
					() -> assertEquals(GateContext.Mode.TASK, accepting.contexts.get(0).mode()),
					() -> assertEquals(expected, accepting.contexts.get(2).names(), "no bean without a record"));

		RecordingGate refusing = new RecordingGate(GateResult.refuse(List.of(PROBLEM)));
		assertEquals("Expression amount is refused in a task expression: " + SHOWN,
						assertThrows(RefusedExpressionException.class,
										() -> TaskExpressionEvaluator.typeOf(refusing, "{el:amount}", variables, customer, document)).getReason());
	}

	@Test
	void declaredAndValueTypesFollowTheTaskReading() {
		GeometryFactory factory = new GeometryFactory();
		List<Object> mixed = new ArrayList<>();
		mixed.add("a");
		assertAll(() -> assertEquals(new GateType.Value(AttributeType.decimal2, null), TaskExpressionEvaluator.declaredType(Decimal2.class)),
					() -> assertEquals(new GateType.Value(AttributeType.decimal5, null), TaskExpressionEvaluator.declaredType(Decimal5.class)),
					() -> assertEquals(new GateType.Value(AttributeType.date, null), TaskExpressionEvaluator.declaredType(DateOnly.class)),
					() -> assertEquals(new GateType.Value(AttributeType.time, null), TaskExpressionEvaluator.declaredType(TimeOnly.class)),
					() -> assertEquals(new GateType.Value(AttributeType.dateTime, null), TaskExpressionEvaluator.declaredType(DateTime.class)),
					() -> assertEquals(new GateType.Value(AttributeType.timestamp, null), TaskExpressionEvaluator.declaredType(Timestamp.class)),
					() -> assertEquals(new GateType.Value(AttributeType.geometry, null), TaskExpressionEvaluator.declaredType(org.locationtech.jts.geom.Geometry.class)),
					() -> assertEquals(GateType.STRING, TaskExpressionEvaluator.declaredType(String.class)),
					() -> assertEquals(GateType.BOOLEAN, TaskExpressionEvaluator.declaredType(Boolean.class)),
					() -> assertEquals(GateType.of(Integer.class), TaskExpressionEvaluator.declaredType(Integer.class)),
					() -> assertEquals(GateType.of(List.class), TaskExpressionEvaluator.declaredType(List.class)),
					() -> assertEquals(GateType.UNKNOWN, TaskExpressionEvaluator.declaredType(Object.class)),
					() -> assertEquals(new GateType.Value(AttributeType.geometry, null), TaskExpressionEvaluator.valueType(factory.createPoint(new Coordinate(1, 2)))),
					() -> assertEquals(GateType.LONG, TaskExpressionEvaluator.valueType(Long.valueOf(1))),
					() -> assertEquals(GateType.UNKNOWN, TaskExpressionEvaluator.valueType(null)),
					() -> assertEquals(GateType.UNKNOWN, TaskExpressionEvaluator.valueType(List.of()), "an empty grid"),
					() -> assertEquals(GateType.UNKNOWN, TaskExpressionEvaluator.valueType(mixed), "members' bizIds"),
					() -> assertEquals(new GateType.Fields(Map.of("a", GateType.STRING), null, true),
										TaskExpressionEvaluator.valueType(List.of(new HashMap<>(Map.of()), mapOf("a", null), mapOf("a", "x"), mapOf("a", null))),
										"a field typed by the first row with a value"));
	}

	@Test
	void completionTypesTheChainBeforeTheDotAndListsItsMembers() {
		RecordingGate gate = new RecordingGate(GateResult.accept(new GateType.Beans(document, false)), List.of("text", "toString()", "trim()"), Set.of("count", "newDateOnly"));
		List<String> afterDot = ELExpressionEvaluator.complete(gate, "Dear {x} empty bean.contact['a'].lines[0].t", customer, document);
		List<String> afterCall = ELExpressionEvaluator.complete(gate, "bean.text.trim().", customer, document);
		assertAll(() -> assertEquals(List.of("Dear {x} empty bean.contact['a'].lines[0].text", "Dear {x} empty bean.contact['a'].lines[0].toString()",
												"Dear {x} empty bean.contact['a'].lines[0].trim()"), afterDot),
					() -> assertEquals(List.of("bean.contact['a'].lines[0]", "bean.text.trim()"), gate.texts, "the chain before the last dot, and nothing else"),
					() -> assertEquals(GateContext.Mode.DATA, gate.contexts.get(0).mode()),
					() -> assertSame(document, gate.contexts.get(0).document()),
					() -> assertEquals(3, afterCall.size()));
		List<String> commencing = ELExpressionEvaluator.complete(gate, "co", customer, document);
		List<String> unbalanced = ELExpressionEvaluator.complete(gate, "x) + y].z", customer, document);
		assertAll(() -> assertEquals(List.of("concat(", "count("), commencing, "the gate's functions, once each"),
					() -> assertEquals(ELExpressionEvaluator.complete(gate, "", customer, document).size(), ELExpressionEvaluator.complete(gate, null, customer, document).size()),
					() -> assertTrue(ELExpressionEvaluator.complete(gate, "", customer, document).contains("count("), "a function starts an expression"),
					() -> assertTrue(unbalanced.isEmpty(), "unbalanced brackets end the chain after the last delimiter: " + unbalanced));
	}

	@Test
	void completionOffersIndexesAndKeysByTheReceiversType() {
		DocumentImpl element = new DocumentImpl();
		RecordingGate many = new RecordingGate(GateResult.accept(new GateType.Beans(element, true)));
		RecordingGate rows = new RecordingGate(GateResult.accept(new GateType.Fields(Map.of(), null, true)));
		RecordingGate untyped = new RecordingGate(GateResult.accept(GateType.UNTYPED));
		RecordingGate map = new RecordingGate(GateResult.accept(GateType.of(Map.class)));
		RecordingGate one = new RecordingGate(GateResult.accept(new GateType.Beans(element, false)));
		RecordingGate refused = new RecordingGate(GateResult.refuse(List.of(PROBLEM)), List.of("never"), Set.of());
		List<String> indexes = ELExpressionEvaluator.complete(many, "bean.lines[", customer, document);
		assertAll(() -> assertEquals(10, indexes.size()),
					() -> assertEquals("bean.lines[0]", indexes.get(0)),
					() -> assertEquals("bean.lines[9]", indexes.get(9)),
					() -> assertEquals(10, ELExpressionEvaluator.complete(rows, "bean.lines[", customer, document).size()),
					() -> assertEquals(List.of("stash['"), ELExpressionEvaluator.complete(untyped, "stash[", customer, document)),
					() -> assertEquals(List.of("x['"), ELExpressionEvaluator.complete(map, "x[", customer, document)),
					() -> assertEquals(List.of(), ELExpressionEvaluator.complete(one, "bean.contact[", customer, document)),
					() -> assertFalse(ELExpressionEvaluator.complete(refused, "bean.x.", customer, document).contains("bean.x.never"), "a chain the gate cannot type has no members"));
	}

	@Test
	void completionHandlesEveryKindOfReceiver() {
		List<GateType> kinds = List.of(new GateType.Value(AttributeType.text, null), GateType.STRING, new GateType.Beans(document, true),
										new GateType.Fields(Map.of(), null, false), new GateType.Statics("Status", null, null), GateType.UNTYPED,
										GateType.UNKNOWN, GateType.NULL);
		List<String> handled = new ArrayList<>();
		for (GateType kind : kinds) {
			RecordingGate gate = new RecordingGate(GateResult.accept(kind), List.of("m"), Set.of());
			assertEquals(List.of("x.m"), ELExpressionEvaluator.complete(gate, "x.", customer, document), kind.toString());
			ELExpressionEvaluator.complete(gate, "x[", customer, document);
			handled.add(kind.getClass().getSimpleName());
		}
		List<String> permitted = new ArrayList<>();
		for (Class<?> type : GateType.class.getPermittedSubclasses()) {
			permitted.add(type.getSimpleName());
		}
		assertTrue(handled.containsAll(permitted), "every permitted subclass: " + permitted + " handled " + handled);
	}

	@Test
	void completionEvaluatesNothing() {
		// the text before the last dot once ran with full EL; the gate refuses it, and nothing runs
		String fragment = "bean.text; System.setProperty('" + PROPERTY + "', 'ran').";
		List<String> fullGate = ELExpressionEvaluator.complete(ELExpressionEvaluator.GATE, fragment, customer, document);
		RecordingGate accepting = new RecordingGate(GateResult.accept(GateType.UNKNOWN), List.of("x"), Set.of());
		List<String> accepted = ELExpressionEvaluator.complete(accepting, fragment, customer, document);
		assertAll(() -> assertNull(System.getProperty(PROPERTY), "nothing ran: " + fullGate + ' ' + accepted),
					() -> assertEquals(List.of("System.setProperty('" + PROPERTY + "', 'ran')"), accepting.texts, "only typed"),
					() -> assertEquals(List.of(fragment + 'x'), accepted));
	}

	private static @Nonnull Map<String, Object> mapOf(@Nonnull String key, @Nullable Object value) {
		Map<String, Object> result = new HashMap<>();
		result.put(key, value);
		return result;
	}
}
