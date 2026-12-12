package org.skyve.impl.bind.gate;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.skyve.impl.bind.gate.Typing.accepted;
import static org.skyve.impl.bind.gate.Typing.problems;
import static org.skyve.impl.bind.gate.Typing.refused;

import java.time.LocalDate;
import java.util.List;
import java.util.Map;

import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;
import org.skyve.impl.bind.gate.GateFixture.OrderBean;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.controller.AllowedMethods;
import org.skyve.metadata.model.Attribute.AttributeType;

/**
 * Methods an application registered with {@link AllowedMethods}: allowed on a bean (through its
 * document's domain class) or a Java value in the data and metadata modes, the overload EL would call picked by the
 * arguments, the result typed from the generic return type, and listed for completion; never in the task mode.
 */
class RegisteredMethodsTest {
	private final GateFixture fixture = new GateFixture();
	private final GateContext data = fixture.data(null);

	/**
	 * Registers the methods, as an application's {@code Customisations.registerAllowedMethods()} would. The registry
	 * is global to the JVM, so the names are ones no other test calls.
	 */
	@BeforeAll
	static void register() {
		for (String name : List.of("grandTotal", "mainContact", "openLines", "someLines", "caption", "pair", "sized", "counted", "tiny", "small", "big", "tally",
									"touch", "scaled", "level", "whole", "boxed", "anyBean", "decimalOf", "labelled", "captioned")) {
			AllowedMethods.allow(OrderBean.class, name);
		}
		AllowedMethods.allow(LocalDate.class, "withDayOfYear");
		AllowedMethods.allow(GateFixture.Labelled.class, "label");
		AllowedMethods.allow(GateFixture.Captioned.class, "label");
	}

	/** The result is typed from the generic return type. */
	@Test
	void results() {
		assertAll(accepted("bean.grandTotal()", data, GateFixture.value(AttributeType.decimal2)),
					accepted("bean.mainContact().name", data, GateFixture.value(AttributeType.text)),
					accepted("bean.openLines()[0].amount", data, GateFixture.value(AttributeType.decimal2)),
					accepted("size(bean.someLines())", data, GateType.LONG),
					accepted("bean.touch()", data, GateType.NULL),
					accepted("bean.lines[0].parent.caption('x')", data, GateType.STRING),
					accepted("bean.due.toLocalDate().withDayOfYear(1)", data, GateType.of(LocalDate.class)));
	}

	/** A decimal result meets the decimal rules, and so do decimal arguments. */
	@Test
	void decimalRules() {
		assertAll(refused("bean.grandTotal() + 1", data, GateRules.DECIMAL_OPERATOR,
							"At line 1, column 19: `+` with a `decimal2` side gives a wrong answer in EL, and the method gives null for a null decimal and throws for a null argument, where EL takes null as 0: guard a value that may be null, as in `empty bean.tax ? bean.amount : bean.amount.add(bean.tax)`. Write `bean.grandTotal().add(newDecimal2(1))`."),
					refused("bean.scaled(bean.rate)", data, GateRules.NARROWING_SCALE,
							"At line 1, column 18: `scaled` takes decimal2: narrow the decimal5 explicitly. Write `bean.scaled(newDecimal2FromDecimal(bean.rate))`."),
					refused("bean.scaled(1)", data, GateRules.ARGUMENT_TYPE,
							"At line 1, column 13: `scaled` takes decimal2, not whole number. Write `bean.scaled(newDecimal2(1))`."),
					refused("bean.scaled(0.5)", data, GateRules.DECIMAL_LITERAL,
							"At line 1, column 13: a decimal literal is a binary fraction in EL. Write `bean.scaled(newDecimal2FromString('0.5'))`."),
					refused("bean.whole(bean.amount)", data, GateRules.LOSSY_ARGUMENT,
							"At line 1, column 17: `whole` takes whole number, not decimal2: EL would convert the decimal through a binary double or by dropping its places."),
					accepted("bean.grandTotal(bean.amount)", data, GateFixture.value(AttributeType.decimal2)));
	}

	/** The overload EL would call, by the arguments; refused when none fits or the gate cannot tell. */
	@Test
	void overloads() {
		assertAll(accepted("bean.caption('x')", data, GateType.STRING),
					accepted("bean.caption(bean.quantity)", data, GateType.STRING),
					accepted("bean.sized(3)", data, GateType.STRING),
					accepted("bean.counted(3)", data, GateType.STRING),
					accepted("bean.tiny(-128)", data, GateType.STRING),
					refused("bean.tiny(128)", data, GateRules.LOSSY_ARGUMENT,
							"At line 1, column 11: `tiny` takes a byte, and EL wraps a literal beyond its range silently: write one within it."),
					accepted("bean.small(32767)", data, GateType.STRING),
					refused("bean.small(-32769)", data, GateRules.LOSSY_ARGUMENT,
							"At line 1, column 12: `small` takes a short, and EL wraps a literal beyond its range silently: write one within it."),
					accepted("bean.whole(9223372036854775807)", data, GateType.LONG),
					accepted("bean.big(9223372036854775807)", data, GateType.STRING),
					refused("bean.counted(3000000000)", data, GateRules.LOSSY_ARGUMENT,
							"At line 1, column 14: `counted` takes an Integer, and EL wraps a literal beyond its range silently: write one within it."),
					accepted("bean.level('high')", data, GateType.STRING),
					accepted("bean.caption(null)", data, GateType.STRING),
					refused("bean.pair('a', 'b')", data, GateRules.ARGUMENT_TYPE,
							"At line 1, column 6: EL could call more than one overload of `pair` with (text, text): convert the arguments so that one overload fits them exactly."),
					refused("bean.grandTotal(1, 2)", data, GateRules.ARGUMENT_TYPE,
							"At line 1, column 6: `grandTotal` on a test.Order takes 0 or 1 arguments, not 2 (a method that takes a variable number of arguments is refused)."),
					refused("bean.tally('a')", data, GateRules.ARGUMENT_TYPE,
							"At line 1, column 6: `tally` on a test.Order takes a variable number of arguments, not 1 (a method that takes a variable number of arguments is refused)."),
					refused("bean.level('middle')", data, GateRules.ARGUMENT_TYPE,
							"At line 1, column 12: `level` takes Level, not text."),
					refused("bean.sized(null)", data, GateRules.ARGUMENT_TYPE,
							"At line 1, column 12: `sized` takes whole number, which EL would pass as zero or false for a null value."),
					problems("bean.sized(stash['n'])", data, GateRules.UNTYPED_VALUE,
								"At line 1, column 17: `stash['n']` is untyped, so it may only be compared with null, tested with `empty` or joined as text: convert first, as in `newDecimal2FromString(stash['n'])`."));
	}

	/** Unregistered methods stay refused in the data mode and unknown in the metadata mode. */
	@Test
	void unregistered() {
		GateContext metadata = fixture.metadata(null);
		assertAll(refused("bean.notAllowed()", data, GateRules.BEAN_METHOD,
							"At line 1, column 6: an expression calls no method on a test.Order: read its attributes."),
					accepted("bean.notAllowed()", metadata, GateType.UNKNOWN),
					accepted("bean.grandTotal()", metadata, GateFixture.value(AttributeType.decimal2)),
					refused("bean.grandTotal() + 1", metadata, GateRules.DECIMAL_OPERATOR,
							"At line 1, column 19: `+` with a `decimal2` side gives a wrong answer in EL, and the method gives null for a null decimal and throws for a null argument, where EL takes null as 0: guard a value that may be null, as in `empty bean.tax ? bean.amount : bean.amount.add(bean.tax)`. Write `bean.grandTotal().add(newDecimal2(1))`."));
	}

	/** The task mode has no registered methods, on a bean or on a Java receiver. */
	@Test
	void taskMode() {
		GateContext task = fixture.task(Map.of("bean", new GateType.Fields(Map.of(), fixture.order, false)), null);
		GateContext day = fixture.task(Map.of("day", GateType.of(LocalDate.class)), null);
		assertAll(refused("bean.grandTotal()", task, GateRules.BEAN_METHOD,
							"At line 1, column 6: an expression calls no method on the view's fields: read its attributes."),
					refused("day.withDayOfYear(1)", day, GateRules.UNKNOWN_METHOD,
							"At line 1, column 5: `withDayOfYear` is not on the list of methods of LocalDate."));
	}

	/**
	 * Completion lists the registered methods of a bean beside its attributes; not in the task mode, nor with no customer
	 * to load the bean's class for.
	 */
	@Test
	void members() {
		List<String> members = ExpressionTyper.members(new GateType.Beans(fixture.order, false), data);
		List<String> task = ExpressionTyper.members(new GateType.Beans(fixture.order, false),
													fixture.task(Map.of(), null));
		List<String> noCustomer = ExpressionTyper.members(new GateType.Beans(fixture.order, false),
															GateContext.data(null, fixture.order, null));
		assertAll(() -> assertTrue(members.containsAll(List.of("grandTotal()", "grandTotal(", "caption(", "touch()")), members.toString()),
					() -> assertFalse(members.contains("notAllowed()"), members.toString()),
					() -> assertTrue(members.indexOf("amount") < members.indexOf("caption("), members.toString()),
					() -> assertFalse(task.contains("caption("), task.toString()),
					() -> assertFalse(noCustomer.contains("caption("), noCustomer.toString()));
	}

	/**
	 * Each kind of argument, as EL would pass it to an {@code Object} parameter; no overload that fits; a decimal
	 * parameter given text; and two equally specific overloads ({@code int} and {@code Integer}).
	 */
	@Test
	void argumentKinds() {
		assertAll(accepted("bean.caption(bean.due)", data, null),
					accepted("bean.caption(bean.startTime)", data, null),
					accepted("bean.caption(bean.at)", data, null),
					accepted("bean.caption(bean.stamp)", data, null),
					accepted("bean.caption(bean.total)", data, null),
					accepted("bean.caption(bean.factor)", data, null),
					accepted("bean.caption(bean.paid)", data, null),
					accepted("bean.caption(bean.status)", data, null),
					accepted("bean.caption(bean.shape)", data, null),
					accepted("bean.caption(bean.contact)", data, null),
					accepted("bean.caption(bean.lines)", data, null),
					refused("bean.caption(bean.zzz)", data, GateRules.UNKNOWN_ATTRIBUTE,
							"At line 1, column 19: test.Order has no attribute `zzz`."),
					accepted("bean.caption(stash['x'])", data, null),
					refused("bean.pair(bean.contact, bean.contact)", data, GateRules.ARGUMENT_TYPE,
							"At line 1, column 6: no overload of `pair` on a test.Order takes (a test.Contact, a test.Contact)."),
					refused("bean.scaled('1.5')", data, GateRules.ARGUMENT_TYPE,
							"At line 1, column 13: `scaled` takes decimal2, not text. Write `bean.scaled(newDecimal2FromString('1.5'))`."),
					refused("bean.scaled(bean.paid)", data, GateRules.ARGUMENT_TYPE,
							"At line 1, column 18: `scaled` takes decimal2, not bool."),
					refused("bean.boxed(1)", data, GateRules.ARGUMENT_TYPE,
							"At line 1, column 6: EL could call more than one overload of `boxed` with (whole number): convert the arguments so that one overload fits them exactly."));
	}

	/**
	 * Receivers and arguments whose class the gate reads differently: a bean class with no document constants, a
	 * document whose class cannot be loaded (which throws), no customer, a text argument to an {@code Object}
	 * parameter, the view's fields as an argument, a parameter of any Skyve decimal, and an interface that inherits a
	 * method twice (the more specific return type is the call's, whichever comes first).
	 */
	@Test
	void classesAndDocuments() {
		GateContext rows = new GateContext(GateContext.Mode.DATA, fixture.customer, fixture.order,
											Map.of("row", new GateType.Fields(Map.of(), fixture.order, false)), null);
		GateContext noCustomer = GateContext.data(null, fixture.order, null);
		GateContext ghost = GateContext.data(fixture.customer, fixture.ghost, null);
		assertAll(accepted("bean.caption(bean.name)", data, GateType.STRING),
					accepted("bean.caption(row)", rows, GateType.STRING),
					accepted("bean.anyBean()", data, null),
					refused("bean.grandTotal()", noCustomer, GateRules.UNKNOWN_METHOD,
							"At line 1, column 6: `grandTotal` is on no type's list of methods."),
					() -> assertEquals("The domain class of document test.Ghost cannot be loaded for customer " + fixture.customer.getName(),
										assertThrows(MetaDataException.class, () -> Typing.check("bean.grandTotal()", ghost)).getMessage()),
					accepted("bean.labelled().label()", data, GateType.STRING),
					accepted("bean.captioned().label()", data, GateType.STRING),
					refused("bean.decimalOf('1')", data, GateRules.ARGUMENT_TYPE,
							"At line 1, column 16: `decimalOf` takes a decimal, not text."));
	}
}
