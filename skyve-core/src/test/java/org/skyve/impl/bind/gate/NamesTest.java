package org.skyve.impl.bind.gate;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.skyve.impl.bind.gate.Typing.accepted;
import static org.skyve.impl.bind.gate.Typing.check;
import static org.skyve.impl.bind.gate.Typing.problems;
import static org.skyve.impl.bind.gate.Typing.refused;

import java.util.List;
import java.util.Map;

import org.junit.jupiter.api.Test;
import org.skyve.domain.types.Decimal2;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.user.User;

/**
 * The names an expression may use, in the data mode: {@code bean} and its attributes, implicit attributes and
 * conditions, {@code user}, {@code stash}, enumerations and the {@code Decimal} classes and constants; unknown names,
 * attributes of a subtype and statics, each with its message and "did you mean".
 */
class NamesTest {
	private final GateFixture fixture = new GateFixture();
	private final GateContext data = fixture.data(null);

	/** Attributes, implicit attributes, conditions and relations of {@code bean}. */
	@Test
	void beanNames() {
		assertAll(accepted("bean.name", data, GateFixture.value(AttributeType.text)),
					accepted("bean.status", data, new GateType.Value(AttributeType.enumeration, fixture.status)),
					accepted("bean.overdue", data, GateType.BOOLEAN),
					accepted("bean.bizKey", data, GateType.STRING),
					accepted("bean.persisted", data, GateType.BOOLEAN),
					accepted("bean.contact", data, new GateType.Beans(fixture.contact, false)),
					accepted("bean.lines", data, new GateType.Beans(fixture.line, true)),
					accepted("bean.lines[0].parent", data, new GateType.Beans(fixture.order, false)),
					accepted("bean['name']", data, GateFixture.value(AttributeType.text)));
	}

	/** An attribute the document does not have, with "did you mean", and one only a subtype has. */
	@Test
	void unknownAttributes() {
		assertAll(refused("bean.nmae", data, GateRules.UNKNOWN_ATTRIBUTE,
							"At line 1, column 6: test.Order has no attribute `nmae`; did you mean `name`? Write `bean.name`."),
					refused("bean['nmae']", data, GateRules.UNKNOWN_ATTRIBUTE,
							"At line 1, column 5: test.Order has no attribute `nmae`; did you mean `name`? Write `bean['name']`."),
					refused("bean.contact.balanse", data, GateRules.UNKNOWN_ATTRIBUTE,
							"At line 1, column 14: test.Contact has no attribute `balanse`; did you mean `balance`? Write `bean.contact.balance`."),
					refused("bean.parent", data, GateRules.UNKNOWN_ATTRIBUTE,
							"At line 1, column 6: test.Order has no attribute `parent`."),
					refused("bean.xyzzy", data, GateRules.UNKNOWN_ATTRIBUTE,
							"At line 1, column 6: test.Order has no attribute `xyzzy`."),
					refused("bean.extra", data, GateRules.SUBTYPE_ATTRIBUTE,
							"At line 1, column 6: `extra` is an attribute of the subtype test.SpecialOrder, not of test.Order, which types the value."));
	}

	/** {@code user}: its identity properties are text, its attributes a map of untyped values. */
	@Test
	void user() {
		assertAll(accepted("user", data, GateType.of(User.class)),
					accepted("user.name", data, GateType.STRING),
					accepted("user.attributes['x']", data, GateType.UNTYPED),
					refused("user.nmae", data, GateRules.UNKNOWN_ATTRIBUTE,
							"At line 1, column 6: the user has no `nmae` an expression may read; did you mean `name`? Write `user.name`."),
					refused("user.password", data, GateRules.UNKNOWN_ATTRIBUTE,
							"At line 1, column 6: the user has no `password` an expression may read."));
	}

	/** {@code stash} is a map of untyped values. */
	@Test
	void stash() {
		assertAll(accepted("stash['x']", data, GateType.UNTYPED),
					accepted("stash.x", data, GateType.UNTYPED));
	}

	/** A name the context does not have, with "did you mean", and class names refused. */
	@Test
	void unknownNames() {
		assertAll(refused("foo", data, GateRules.UNKNOWN_NAME,
							"At line 1, column 1: `foo` names nothing the expression has (class names are refused)."),
					refused("baen.name", data, GateRules.UNKNOWN_NAME,
							"At line 1, column 1: `baen` names nothing the expression has (class names are refused); did you mean `bean`? Write `bean.name`."),
					refused("Math.PI", data, GateRules.UNKNOWN_NAME,
							"At line 1, column 1: `Math` names nothing the expression has (class names are refused)."),
					refused("Decimal3('1')", data, GateRules.UNKNOWN_FUNCTION,
							"At line 1, column 1: `Decimal3` is not one of the functions an expression may call; did you mean `Decimal2` or `Decimal5`?"));
	}

	/** With no document or customer, {@code bean} is unknown and only the allowed forms are checked (seam rule 3). */
	@Test
	@SuppressWarnings("static-method") // JUnit runs instance methods
	void noDocument() {
		GateContext bare = GateContext.data(null, null, null);
		assertAll(accepted("bean.anything + 1", bare, GateType.UNKNOWN),
					accepted("foo", bare, GateType.UNKNOWN),
					refused("bean.x.pow(2)", bare, GateRules.UNKNOWN_METHOD,
							"At line 1, column 8: `pow` is on no type's list of methods."),
					refused("1.5", bare, GateRules.DECIMAL_LITERAL,
							"At line 1, column 1: a decimal literal is a binary fraction in EL. Write `newDecimal2FromString('1.5')`."));
	}

	/** Enumerations by their simple name and their constants, with "did you mean" by name, code or description. */
	@Test
	void enumerations() {
		assertAll(accepted("Status.open", data, new GateType.Value(AttributeType.enumeration, fixture.status)),
					refused("Status.opne", data, GateRules.ENUM_CONSTANT,
							"At line 1, column 8: the enumeration Status has no constant `opne`; did you mean `open`? Write `Status.open`."),
					refused("Status.O", data, GateRules.ENUM_CONSTANT,
							"At line 1, column 8: the enumeration Status has no constant `O`; did you mean `open`? Write `Status.open`."),
					refused("Status.Closed", data, GateRules.ENUM_CONSTANT,
							"At line 1, column 8: the enumeration Status has no constant `Closed`; did you mean `closed`? Write `Status.closed`."),
					refused("Status", data, GateRules.STATIC_ACCESS,
							"At line 1, column 1: `Status` names the enumeration Status, not a value: name one of its constants, such as `Status.closed`."));
	}

	/** The {@code Decimal} classes: their constants are values; the bare name and other statics are refused. */
	@Test
	void decimalStatics() {
		assertAll(accepted("Decimal2.ZERO", data, GateFixture.value(AttributeType.decimal2)),
					accepted("Decimal10.ONE_HUNDRED", data, GateFixture.value(AttributeType.decimal10)),
					refused("Decimal2.ZEROO", data, GateRules.STATIC_ACCESS,
							"At line 1, column 10: the class Decimal2 has no constant `ZEROO`; did you mean `ZERO`? Write `Decimal2.ZERO`."),
					refused("Decimal2", data, GateRules.STATIC_ACCESS,
							"At line 1, column 1: `Decimal2` names the class Decimal2, not a value: name one of its constants, such as `Decimal2.ZERO`."),
					refused("Decimal2.valueOf(1)", data, GateRules.STATIC_ACCESS,
							"At line 1, column 10: static methods are refused."));
	}

	/** Completion lists a type's attributes, constants and conditions, then its methods. */
	@Test
	void members() {
		List<String> order = ExpressionTyper.members(new GateType.Beans(fixture.order, false), data);
		List<String> decimal = ExpressionTyper.members(GateFixture.value(AttributeType.decimal2), data);
		List<String> statics = ExpressionTyper.members(new GateType.Statics("Decimal2", Decimal2.class, null), data);
		List<String> user = ExpressionTyper.members(GateType.of(User.class), data);
		List<String> fields = ExpressionTyper.members(new GateType.Fields(Map.of("contact.name", GateType.STRING), fixture.line, false), data);
		assertAll(() -> assertTrue(order.containsAll(List.of("amount", "bizKey", "contact", "lines", "overdue")), order.toString()),
					() -> assertEquals(0, order.indexOf("amount"), order.toString()),
					() -> assertTrue(decimal.containsAll(List.of("add(", "negate()", "greaterThan(")), decimal.toString()),
					() -> assertTrue(decimal.indexOf("abs()") < decimal.indexOf("add("), decimal.toString()),
					() -> assertTrue(statics.containsAll(List.of("ONE", "ZERO")), statics.toString()),
					() -> assertTrue(user.containsAll(List.of("attributes", "name")), user.toString()),
					() -> assertTrue(fields.containsAll(List.of("contact.name", "amount", "description")), fields.toString()),
					() -> assertEquals(List.of(), ExpressionTyper.members(GateType.UNKNOWN, data)));
	}

	/** A problem's position: line and column in text of several lines. */
	@Test
	void positions() {
		GateResult result = check("bean.name ==\n  bean.nmae", data);
		GateProblem problem = result.problems().get(0);
		assertAll(() -> assertEquals(2, problem.line()),
					() -> assertEquals(8, problem.column()),
					problems("bean.name ==\n  bean.nmae", data, GateRules.UNKNOWN_ATTRIBUTE,
								"At line 2, column 8: test.Order has no attribute `nmae`; did you mean `name`? Write `bean.name ==<U+000A>  bean.name`."));
	}

	/**
	 * Contexts the fixture's helpers do not make: a subtype's inherited relation, a bean named with no customer, and a
	 * task's fields read with no customer.
	 */
	@Test
	void otherContexts() {
		GateContext subtype = new GateContext(GateContext.Mode.DATA, fixture.customer, fixture.specialOrder, Map.of(), null);
		GateContext noCustomer = new GateContext(GateContext.Mode.DATA, null, null, Map.of("b", new GateType.Beans(fixture.order, false)),
													null);
		GateContext taskNoCustomer = new GateContext(GateContext.Mode.TASK, null, null,
														Map.of("bean", new GateType.Fields(Map.of("name", GateType.STRING), fixture.order, false)), null);
		assertAll(accepted("bean.contact.name", subtype, GateFixture.value(AttributeType.text)),
					accepted("bean.extra", subtype, GateFixture.value(AttributeType.text)),
					accepted("b.name", noCustomer, GateType.UNKNOWN),
					refused("bean.zzz", taskNoCustomer, GateRules.UNKNOWN_ATTRIBUTE, "At line 1, column 6: test.Order has no attribute `zzz`."));
	}
}
