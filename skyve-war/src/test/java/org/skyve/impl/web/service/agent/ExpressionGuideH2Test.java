package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.skyve.impl.web.service.agent.AgentFixtures.BASIC_USER;
import static org.skyve.impl.web.service.agent.AgentFixtures.call;
import static org.skyve.impl.web.service.agent.AgentFixtures.commit;
import static org.skyve.impl.web.service.agent.AgentFixtures.list;
import static org.skyve.impl.web.service.agent.AgentFixtures.principal;
import static org.skyve.impl.web.service.agent.AgentFixtures.result;
import static org.skyve.impl.web.service.agent.AgentFixtures.user;

import java.lang.reflect.Method;
import java.lang.reflect.Modifier;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.TreeSet;

import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentPrincipal;
import org.skyve.agent.AgentTool;
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.Decimal5;
import org.skyve.impl.bind.ELFunctions;
import org.skyve.impl.bind.TaskExpressionEvaluator;
import org.skyve.impl.bind.gate.ExpressionGate;
import org.skyve.impl.bind.gate.GateContext;
import org.skyve.impl.bind.gate.GateLimits;
import org.skyve.impl.bind.gate.GateProblem;
import org.skyve.impl.bind.gate.GateResult;
import org.skyve.impl.bind.gate.GateRules;
import org.skyve.impl.bind.gate.GateType;
import org.skyve.metadata.controller.AllowedMethods;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute.AttributeType;

import util.AbstractH2TestTruncate;

/**
 * Tests the expression guide ({@link ExpressionGuide}): its core in {@value AgentToolNames#DESCRIBE_SYSTEM}'s answer,
 * its full lists behind {@value AgentToolNames#EXPRESSION_LISTS_KEY}, its resource text, and that what the guide lists
 * is what the gate it is given says, using a fake gate whose answers the test knows, as no test can tell generated
 * lists from copied ones with a gate whose answers a test cannot know in advance. The real gate is tested too: every
 * example is refused with its own rule, the core's examples are refused, the decimal methods and functions the core
 * names are on its lists, and the core's limits and literal forms are what it does.
 */
@SuppressWarnings({"java:S5960", "static-method"}) // assertions are test-only; tests are instance methods
class ExpressionGuideH2Test extends AbstractH2TestTruncate {
	/** The method a test application allows, which the lists must name. */
	private static final String ALLOWED = "expressionGuideReading";
	/** The replacement the fake gate gives, except for the examples it gives none for. */
	private static final String REPLACEMENT = "the replacement";

	/**
	 * A class with a method that reads, for {@link AllowedMethods}.
	 */
	public static final class Reading {
		/**
		 * Reads nothing.
		 *
		 * @return nothing
		 */
		@SuppressWarnings("java:S3400") // a method to allow, not a constant
		public String expressionGuideReading() {
			return "";
		}
	}

	/**
	 * A gate that refuses the texts it is given with a rule each, accepts any other, lists two functions, and gives
	 * each type's methods as the type's text, so that a test can tell what the guide asked for.
	 */
	private static final class FakeGate implements ExpressionGate {
		/** The texts refused, with their rules. */
		private final Map<String, String> refused;
		/** The contexts the texts were checked in, by text. */
		final Map<String, GateContext> contexts = new HashMap<>();

		FakeGate(Map<String, String> refused) {
			this.refused = refused;
		}

		@Override
		public GateResult check(String text, GateContext context) {
			contexts.put(text, context);
			String rule = refused.get(text);
			if (rule == null) {
				return GateResult.accept(GateType.UNTYPED);
			}
			String replacement = GateRules.ENUM_STRING.equals(rule) ? null : REPLACEMENT;
			return GateResult.refuse(List.of(new GateProblem(0, text.length(), 1, 1, rule, text, "something else", replacement, "Refused " + text)));
		}

		@Override
		public List<String> members(GateType receiver, GateContext context) {
			return List.of(String.valueOf(receiver) + "()");
		}

		@Override
		public Set<String> functions() {
			return Set.of("newDecimal5", "newDecimal2");
		}
	}

	@BeforeAll
	static void allow() {
		AllowedMethods.allow(Reading.class, ALLOWED);
	}

	@Test
	void everyRuleMetadataReportsAndTheCommonRefusalsHaveAnExample() {
		Set<String> rules = ExpressionGuide.EXAMPLES.keySet();

		assertAll(() -> assertTrue(rules.containsAll(GateRules.METADATA_WARNINGS), rules.toString()),
					() -> assertTrue(rules.containsAll(Set.of(GateRules.COLLECTION_LITERAL, GateRules.UNKNOWN_METHOD, GateRules.UNTYPED_VALUE)), rules.toString()));
	}

	@Test
	void theGateRefusesEachExampleWithItsOwnRule() {
		Map<String, Object> lists = ExpressionGuide.lists(ExpressionGate.get(), CORE.getCustomer());

		List<Map<String, Object>> examples = list(lists, ExpressionGuide.REFUSED_KEY);
		Map<String, Set<Object>> rules = new HashMap<>();
		for (Map<String, Object> example : examples) {
			Set<Object> found = new TreeSet<>();
			for (Map<String, Object> problem : list(example, ExpressionGuide.PROBLEMS_KEY)) {
				found.add(problem.get(ExpressionGuide.RULE_KEY));
			}
			rules.put((String) example.get(ExpressionGuide.EXPRESSION_KEY), found);
		}
		Map<String, Set<Object>> expected = new HashMap<>();
		for (Map.Entry<String, String> example : ExpressionGuide.EXAMPLES.entrySet()) {
			expected.put(example.getValue(), Set.of(example.getKey()));
		}
		assertEquals(expected, rules);
	}

	@Test
	void theGateRefusesTheCoresExamples() {
		ExpressionGate gate = ExpressionGate.get();
		GateContext task = task();

		String core = ExpressionGuide.core(gate, CORE.getCustomer());

		assertAll(() -> assertTrue(core.contains("For example"), core),
					() -> assertTrue(ExpressionGuide.CORE_EXAMPLES.stream().allMatch(example -> ! gate.check(example, task).accepted()), "every core example is refused"),
					() -> assertTrue(ExpressionGuide.CORE_EXAMPLES.stream().allMatch(example -> core.contains("- " + example + " (in task)\n")), core));
	}

	@Test
	void theCoresLiteralsAreWhatTheGateDoes() {
		ExpressionGate gate = ExpressionGate.get();
		GateContext task = task();

		assertAll(() -> assertTrue(gate.check(ExpressionGuide.DECIMAL_FROM_TEXT + "('0.1')", task).accepted(), "the literal form the core teaches"),
					() -> assertTrue(gate.check("Decimal2('0.5').add(bean.total)", task).accepted(), "a constructor with no function call"),
					() -> assertFalse(gate.check("Decimal2('0.5').add(newDecimal2(bean.quantity))", task).accepted(), "a constructor beside a function call"),
					() -> assertFalse(gate.check("bean.notes", task).accepted(), "a field the view does not show"));
	}

	@Test
	void theCoresLimitsAreWhatTheGateDoes() {
		ExpressionGate gate = ExpressionGate.get();
		GateContext task = task();
		String withinTheHeight = "bean.quantity" + " + 1".repeat(GateLimits.MAX_HEIGHT - 10);
		String pastTheHeight = "bean.quantity" + " + 1".repeat(GateLimits.MAX_HEIGHT + 2);
		String deepest = "(".repeat(GateLimits.MAX_DEPTH - 1) + "bean.quantity" + ")".repeat(GateLimits.MAX_DEPTH - 1);
		String tooDeep = "(".repeat(GateLimits.MAX_DEPTH + 1) + "bean.quantity" + ")".repeat(GateLimits.MAX_DEPTH + 1);
		String longest = "bean.name += '" + "x".repeat(GateLimits.MAX_LENGTH - 15) + "'";
		String tooLong = "bean.name += '" + "x".repeat(GateLimits.MAX_LENGTH - 14) + "'";

		assertAll(() -> assertTrue(gate.check(withinTheHeight, task).accepted(), "a chain of about the tree's height in operators"),
					() -> assertFalse(gate.check(pastTheHeight, task).accepted(), "a chain past the tree's height"),
					() -> assertTrue(gate.check(deepest, task).accepted(), "nesting within the depth"),
					() -> assertFalse(gate.check(tooDeep, task).accepted(), "nesting past the depth"),
					() -> assertEquals(GateLimits.MAX_LENGTH, longest.length()),
					() -> assertTrue(gate.check(longest, task).accepted(), "an expression of the most characters"),
					() -> assertFalse(gate.check(tooLong, task).accepted(), "an expression of one more"));
	}

	@Test
	void theCoresFormatsAreWhatTheGateDoes() {
		ExpressionGate gate = ExpressionGate.get();
		GateContext task = task();
		String longestPattern = "format(bean.total, '" + "0".repeat(GateLimits.MAX_FORMAT_PATTERN) + "')";
		String tooLongPattern = "format(bean.total, '" + "0".repeat(GateLimits.MAX_FORMAT_PATTERN + 1) + "')";

		assertAll(() -> assertTrue(gate.check("format(bean.total, '#,##0.00')", task).accepted()),
					() -> assertTrue(gate.check("format(bean.total, '#,##0.00 kg')", task).accepted(), "a number pattern with text"),
					() -> assertFalse(gate.check("format(bean.total, 'dd/MM/yyyy')", task).accepted(), "a date pattern for a number"),
					() -> assertTrue(gate.check(longestPattern, task).accepted(), "a pattern of the most characters"),
					() -> assertFalse(gate.check(tooLongPattern, task).accepted(), "a pattern of one more"));
	}

	/**
	 * The forms the core teaches give the right answers when a task runs them, through the task evaluator and its gate:
	 * the literal form, a constructor with no function call, whole division made decimal, a number pattern with text,
	 * an enumeration's code, and the null rules (a null receiver gives null, a null argument throws, the guard works).
	 */
	@Test
	void theCoresFormsGiveTheRightAnswersInATask() {
		Map<String, Object> bean = new HashMap<>();
		bean.put("total", new Decimal2("22.00"));
		bean.put("amount", new Decimal2("10.00"));
		bean.put("quantity", Integer.valueOf(1));
		bean.put("contactType", "Person");
		bean.put("tax", null);
		Map<String, Object> noTotal = new HashMap<>(bean);
		noTotal.put("total", null);

		assertAll(() -> assertEquals(new Decimal2("2.20"), evaluate("bean.total.multiply(" + ExpressionGuide.DECIMAL_FROM_TEXT + "('0.1'))", bean)),
					() -> assertEquals(new Decimal2("22.50"), evaluate("Decimal2('0.5').add(bean.total)", bean)),
					() -> assertEquals(new Decimal2("0.33"), evaluate(ExpressionGuide.DECIMAL_FROM_WHOLE + "(bean.quantity).divide(" + ExpressionGuide.DECIMAL_FROM_WHOLE + "(3))", bean)),
					() -> assertEquals("22.00 kg", evaluate(ExpressionGuide.FORMAT + "(bean.total, '#,##0.00 kg')", bean)),
					() -> assertEquals(Boolean.TRUE, evaluate("bean.contactType == 'Person'", bean)),
					() -> assertEquals(new Decimal2("10.00"), evaluate("empty bean.tax ? bean.amount : bean.amount.add(bean.tax)", bean)),
					() -> assertNull(evaluate("bean.total.add(bean.amount)", noTotal), "a null receiver gives null"),
					() -> assertThrows(RuntimeException.class, () -> evaluate("bean.amount.add(bean.total)", noTotal), "a null argument throws"));
	}

	/**
	 * The core's two forms of a product on the real gate and in a task: a decimal2 result keeps two places, and the same
	 * product in decimal5 keeps more.
	 */
	@Test
	void theCoresDecimalPlacesAreWhatATaskGives() {
		ExpressionGate gate = ExpressionGate.get();
		GateContext task = task();
		Map<String, Object> bean = new HashMap<>();
		bean.put("amount", new Decimal2("49.95"));
		String core = ExpressionGuide.core(new FakeGate(everyExample()), CORE.getCustomer());

		assertAll(() -> assertTrue(gate.check(ExpressionGuide.CENTS_EXAMPLE, task).accepted(), "the decimal2 form"),
					() -> assertTrue(gate.check(ExpressionGuide.MORE_PLACES_EXAMPLE, task).accepted(), "the decimal5 form"),
					() -> assertEquals(new Decimal2("5.00"), evaluate(ExpressionGuide.CENTS_EXAMPLE, bean), "two places, rounded half up"),
					() -> assertEquals(new Decimal5("4.99500"), evaluate(ExpressionGuide.MORE_PLACES_EXAMPLE, bean), "five places"),
					() -> assertTrue(core.contains(ExpressionGuide.CENTS_EXAMPLE + " is 5.00 when bean.amount is 49.95"), core),
					() -> assertTrue(core.contains(ExpressionGuide.MORE_PLACES_EXAMPLE + " is 4.99500"), core));
	}

	@Test
	void theCoreNamesOnlyDecimalMethodsAndFunctionsThatExist() {
		Set<String> decimalMethods = new TreeSet<>();
		for (Method method : Decimal2.class.getMethods()) {
			decimalMethods.add(method.getName());
		}
		Set<String> functions = new TreeSet<>();
		for (Method method : ELFunctions.class.getMethods()) {
			if (Modifier.isStatic(method.getModifiers())) {
				functions.add(method.getName());
			}
		}
		String core = ExpressionGuide.core(new FakeGate(everyExample()), CORE.getCustomer());
		List<String> named = new ArrayList<>(ExpressionGuide.DECIMAL_METHODS);
		named.addAll(ExpressionGuide.DECIMAL_COMPARISONS);

		assertAll(() -> assertTrue(decimalMethods.containsAll(named), named.toString()),
					() -> assertTrue(functions.containsAll(ExpressionGuide.CORE_FUNCTIONS), ExpressionGuide.CORE_FUNCTIONS.toString()),
					() -> assertTrue(named.stream().allMatch(core::contains), core),
					() -> assertTrue(ExpressionGuide.CORE_FUNCTIONS.stream().allMatch(core::contains), core));
	}

	@Test
	void theCoreNamesOnlyDecimalMethodsAndFunctionsOnTheGatesLists() {
		ExpressionGate gate = ExpressionGate.get();
		Set<String> functions = gate.functions();
		List<String> members = gate.members(new GateType.Value(AttributeType.decimal2, null), GateContext.task(CORE.getCustomer(), Map.of(), null));
		List<String> named = new ArrayList<>(ExpressionGuide.DECIMAL_METHODS);
		named.addAll(ExpressionGuide.DECIMAL_COMPARISONS);

		// a method with arguments is listed as name(, one without as name()
		assertAll(() -> assertTrue(named.stream().allMatch(name -> members.contains(name + "(") || members.contains(name + "()")), members.toString()),
					() -> assertTrue(functions.containsAll(ExpressionGuide.CORE_FUNCTIONS), functions.toString()));
	}

	/**
	 * The guide's text methods come from the gate, so it teaches none of the methods that the data mode's resolver
	 * refuses on text when an expression runs.
	 */
	@Test
	void theGuidesTextMethodsAreNoneTheResolverRefuses() {
		List<Map<String, Object>> types = list(ExpressionGuide.lists(ExpressionGate.get(), CORE.getCustomer()), ExpressionGuide.TYPES_KEY);
		List<?> text = (List<?>) types.get(new ArrayList<>(ExpressionGuide.RECEIVERS.keySet()).indexOf("text")).get(ExpressionGuide.METHODS_KEY);
		List<String> refused = List.of("repeat(", "indent(", "formatted(", "matches(", "replaceAll(", "replaceFirst(", "split(");

		assertAll(() -> assertTrue(text.contains("replace("), text.toString()),
					() -> assertTrue(refused.stream().noneMatch(text::contains), text.toString()));
	}

	@Test
	void theCoreIsShort() {
		String core = ExpressionGuide.core(new FakeGate(everyExample()), CORE.getCustomer());

		assertTrue(core.length() < 5000, "the core is " + core.length() + " characters");
	}

	@Test
	void theCoreShowsTheGatesMessagesAndFunctions() {
		Customer customer = CORE.getCustomer();
		Map<String, String> refused = new HashMap<>();
		for (String example : ExpressionGuide.CORE_EXAMPLES) {
			refused.put(example, GateRules.DECIMAL_OPERATOR);
		}

		String core = ExpressionGuide.core(new FakeGate(refused), customer);
		String limits = "- Limits: " + GateLimits.MAX_LENGTH + " characters, " + GateLimits.MAX_DEPTH + " levels of nesting, and a tree " +
						GateLimits.MAX_HEIGHT + " nodes high";

		assertAll(() -> assertTrue(core.contains("For example"), core),
					() -> assertTrue(core.contains("A refusal by the gate gives each problem's rule in brackets"), "a refusal's shape, as RefusedExpressionException writes it: " + core),
					() -> assertTrue(core.contains("- bean.total * 0.1 (in task)\n  - decimalOperator: Refused bean.total * 0.1 (replace with the replacement)"), core),
					() -> assertTrue(core.contains("in a task an enumeration is its code, so == 'code' is right there"), core),
					() -> assertTrue(core.contains(limits), core),
					() -> assertTrue(core.contains("a pattern of at most " + GateLimits.MAX_FORMAT_PATTERN + " characters"), core),
					() -> assertTrue(core.contains("wrap silently past " + Long.MAX_VALUE), core),
					() -> assertTrue(core.contains("No decimal literals: write " + ExpressionGuide.DECIMAL_FROM_TEXT + "('0.1')"), core),
					() -> assertTrue(core.contains("Decimal2('0.1') works only in an expression that calls no function"), core),
					() -> assertTrue(core.contains("give null when the decimal they are called on is null, and throw when an argument is null"), core),
					() -> assertTrue(core.contains("Functions: newDecimal2, newDecimal5."), core),
					() -> assertTrue(core.contains(ExpressionGuide.URI), core),
					() -> assertTrue(core.contains(AgentToolNames.EXPRESSION_LISTS_KEY + ": true"), core));
	}

	@Test
	void aCoreExampleTheGateAcceptsFailsTheCoreLoudly() {
		Map<String, String> refused = everyExample();
		String example = ExpressionGuide.CORE_EXAMPLES.get(0);
		refused.remove(example);

		FakeGate gate = new FakeGate(refused);
		Customer customer = CORE.getCustomer();

		IllegalStateException core = assertThrows(IllegalStateException.class, () -> ExpressionGuide.core(gate, customer));

		assertTrue(core.getMessage().contains(example), core.getMessage());
	}

	@Test
	void theListsAreWhatTheGateSays() {
		Customer customer = CORE.getCustomer();
		FakeGate gate = new FakeGate(everyExample());

		Map<String, Object> lists = ExpressionGuide.lists(gate, customer);

		List<Map<String, Object>> functions = list(lists, ExpressionGuide.FUNCTIONS_KEY);
		List<Map<String, Object>> types = list(lists, ExpressionGuide.TYPES_KEY);
		List<Map<String, Object>> examples = list(lists, ExpressionGuide.REFUSED_KEY);
		List<String> typeNames = new ArrayList<>();
		List<Object> methods = new ArrayList<>();
		List<Object> expected = new ArrayList<>();
		for (Map<String, Object> type : types) {
			String name = (String) type.get(ExpressionGuide.TYPE_KEY);
			typeNames.add(name);
			methods.add(type.get(ExpressionGuide.METHODS_KEY));
			expected.add(gate.members(ExpressionGuide.RECEIVERS.get(name), GateContext.task(customer, Map.of(), null)));
		}
		List<String> rules = new ArrayList<>();
		for (Map<String, Object> example : examples) {
			rules.add((String) list(example, ExpressionGuide.PROBLEMS_KEY).get(0).get(ExpressionGuide.RULE_KEY));
		}
		Map<String, Object> enumerationExample = examples.get(rules.indexOf(GateRules.ENUM_STRING));
		Map<String, Object> decimalExample = examples.get(rules.indexOf(GateRules.DECIMAL_LITERAL));
		Map<String, Object> enumeration = list(enumerationExample, ExpressionGuide.PROBLEMS_KEY).get(0);
		Map<String, Object> decimal = list(decimalExample, ExpressionGuide.PROBLEMS_KEY).get(0);
		GateContext enumerationContext = gate.contexts.get(ExpressionGuide.EXAMPLES.get(GateRules.ENUM_STRING));
		GateContext untypedContext = gate.contexts.get(ExpressionGuide.EXAMPLES.get(GateRules.UNTYPED_VALUE));
		AgentTool describeSystem = AgentTools.tool(AgentToolNames.DESCRIBE_SYSTEM);
		assertNotNull(describeSystem);
		Map<?, ?> schema = (Map<?, ?>) ((Map<?, ?>) describeSystem.outputSchema().get("properties")).get(AgentToolNames.EXPRESSION_LISTS_KEY);

		assertAll(() -> assertEquals(List.of("newDecimal2", "newDecimal5"), functions.stream().map(f -> f.get(ExpressionGuide.NAME_KEY)).toList()),
					() -> assertEquals(List.of("newDecimal2(double) -> Decimal2"), functions.get(0).get(ExpressionGuide.SIGNATURES_KEY)),
					() -> assertEquals(new ArrayList<>(ExpressionGuide.RECEIVERS.keySet()), typeNames),
					() -> assertEquals(expected, methods, "each type's methods are the gate's"),
					() -> assertEquals(new ArrayList<>(new TreeSet<>(ExpressionGuide.EXAMPLES.keySet())), rules, "every example is checked, sorted by rule"),
					() -> assertTrue(((List<?>) lists.get(ExpressionGuide.ALLOWED_METHODS_KEY)).contains(ALLOWED), "the methods the application allows"),
					() -> assertEquals(REPLACEMENT, decimal.get(ExpressionGuide.REPLACEMENT_KEY)),
					() -> assertFalse(enumeration.containsKey(ExpressionGuide.REPLACEMENT_KEY), "no replacement, no key"),
					() -> assertEquals(GateContext.Mode.DATA, enumerationContext.mode(), "an enumeration is typed in the data mode"),
					() -> assertEquals(ExpressionGuide.IN_STORED_TEXT, enumerationExample.get(ExpressionGuide.CHECKED_IN_KEY), "the enumeration example says it is stored text"),
					() -> assertEquals(ExpressionGuide.IN_A_TASK, decimalExample.get(ExpressionGuide.CHECKED_IN_KEY)),
					() -> assertEquals("Contact", enumerationContext.document().getName()),
					() -> assertEquals(GateContext.Mode.DATA, untypedContext.mode(), "stash is checked in stored text"),
					() -> assertEquals(GateContext.Mode.TASK, gate.contexts.get(ExpressionGuide.EXAMPLES.get(GateRules.DECIMAL_LITERAL)).mode()));
		AgentSchemas.assertValid(lists, schema, AgentToolNames.EXPRESSION_LISTS_KEY);
	}

	@Test
	void anExampleTheGateAcceptsFailsTheListsLoudly() {
		Map<String, String> refused = everyExample();
		refused.remove(ExpressionGuide.EXAMPLES.get(GateRules.WHOLE_DIVISION));
		FakeGate gate = new FakeGate(refused);
		Customer customer = CORE.getCustomer();

		IllegalStateException lists = assertThrows(IllegalStateException.class, () -> ExpressionGuide.lists(gate, customer));
		IllegalStateException resource = assertThrows(IllegalStateException.class, () -> ExpressionGuide.resource(gate, customer));

		assertAll(() -> assertTrue(lists.getMessage().contains(GateRules.WHOLE_DIVISION), lists.getMessage()),
					() -> assertTrue(lists.getMessage().contains(ExpressionGuide.EXAMPLES.get(GateRules.WHOLE_DIVISION)), lists.getMessage()),
					() -> assertEquals(lists.getMessage(), resource.getMessage()));
	}

	@Test
	void theResourceHasTheCoreAndTheLists() {
		String resource = ExpressionGuide.resource(new FakeGate(everyExample()), CORE.getCustomer());

		assertAll(() -> assertTrue(resource.startsWith("# " + ExpressionGuide.TITLE + "\n\nSkyve checks an expression"), resource),
					() -> assertTrue(resource.contains("## Functions\n\n- newDecimal2(double) -> Decimal2\n"), resource),
					() -> assertTrue(resource.contains("## Methods by type"), resource),
					() -> assertTrue(resource.contains("- text: " + GateType.STRING + "()\n"), resource),
					() -> assertTrue(resource.contains("## Methods the application allows"), resource),
					() -> assertTrue(resource.contains(ALLOWED), resource),
					() -> assertTrue(resource.contains("## Refused forms"), resource),
					() -> assertTrue(resource.contains("  - decimalLiteral: Refused bean.total.multiply(0.1) (replace with the replacement)\n"), resource),
					() -> assertTrue(resource.contains("- bean.contactType == 'Person' (in stored text)\n  - enumString: Refused bean.contactType == 'Person'\n"), resource),
					() -> assertTrue(resource.contains("- bean.total.multiply(0.1) (in task)\n"), resource));
	}

	@Test
	void aFunctionELFunctionsDoesNotDefineFailsLoudly() {
		assertAll(() -> assertThrows(IllegalStateException.class, () -> ExpressionGuide.signatures("noSuchFunction")),
					() -> assertThrows(IllegalStateException.class, () -> ExpressionGuide.signatures("hashCode"), "an instance method is not a function"));
	}

	@Test
	void aSignatureListsEveryParameter() {
		assertEquals(List.of("newTimeOnlyFromComponents(int, int, int) -> TimeOnly"), ExpressionGuide.signatures("newTimeOnlyFromComponents"));
	}

	@Test
	void describeSystemAnswersTheCoreAndTheListsOnlyWhenAsked() {
		AgentPrincipal basic = principal(commit(user("basicUser", BASIC_USER)));
		ExpressionGate gate = ExpressionGate.get();
		Customer customer = CORE.getCustomer();

		Map<String, Object> plain = result(basic, AgentToolNames.DESCRIBE_SYSTEM, Map.of());
		Map<String, Object> no = result(basic, AgentToolNames.DESCRIBE_SYSTEM, Map.of(AgentToolNames.EXPRESSION_LISTS_KEY, Boolean.FALSE));
		Map<String, Object> yes = result(basic, AgentToolNames.DESCRIBE_SYSTEM, Map.of(AgentToolNames.EXPRESSION_LISTS_KEY, Boolean.TRUE));
		AgentAnswer bad = call(basic, AgentToolNames.DESCRIBE_SYSTEM, Map.of(AgentToolNames.EXPRESSION_LISTS_KEY, "yes"));

		assertAll(() -> assertEquals(ExpressionGuide.core(gate, customer), plain.get(AgentToolNames.EXPRESSIONS_KEY)),
					() -> assertNull(plain.get(AgentToolNames.EXPRESSION_LISTS_KEY)),
					() -> assertNull(no.get(AgentToolNames.EXPRESSION_LISTS_KEY)),
					() -> assertEquals(ExpressionGuide.lists(gate, customer), yes.get(AgentToolNames.EXPRESSION_LISTS_KEY)),
					() -> assertEquals(AgentRefusal.BAD_REQUEST, bad.code()),
					() -> assertTrue(String.valueOf(bad.message()).contains(AgentToolNames.EXPRESSION_LISTS_KEY), bad.message()),
					() -> assertTrue(Objects.requireNonNull(AgentTools.tool(AgentToolNames.DESCRIBE_SYSTEM)).description().contains(AgentToolNames.EXPRESSION_LISTS_KEY)));
	}

	/**
	 * Evaluates an expression as a task does, with the gate in its task mode, against a view's fields.
	 *
	 * @param expression the expression, without its {@code {el:...}}
	 * @param bean the view's fields by binding
	 * @return the value
	 */
	private static Object evaluate(String expression, Map<String, Object> bean) {
		return TaskExpressionEvaluator.evaluate("{el:" + expression + "}", Map.of(), bean);
	}

	/**
	 * Returns every example of a refused form, the core's and the lists', by its text, with its rule, for a fake gate that
	 * refuses them all.
	 */
	private static Map<String, String> everyExample() {
		Map<String, String> result = new HashMap<>();
		for (String example : ExpressionGuide.CORE_EXAMPLES) {
			result.put(example, GateRules.DECIMAL_OPERATOR);
		}
		for (Map.Entry<String, String> example : ExpressionGuide.EXAMPLES.entrySet()) {
			result.put(example.getValue(), example.getKey());
		}
		return result;
	}

	/**
	 * Returns the context the guide's task examples are checked in: a task whose {@code bean} has decimal2
	 * {@code total}, integer {@code quantity} and text {@code name}.
	 */
	private static GateContext task() {
		Map<String, GateType> fields = Map.of("total", new GateType.Value(AttributeType.decimal2, null),
												"amount", new GateType.Value(AttributeType.decimal2, null),
												"quantity", new GateType.Value(AttributeType.integer, null),
												"name", new GateType.Value(AttributeType.text, null));
		return GateContext.task(CORE.getCustomer(), Map.of("bean", new GateType.Fields(fields, null, false)), null);
	}
}
