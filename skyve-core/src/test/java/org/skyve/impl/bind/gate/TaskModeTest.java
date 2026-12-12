package org.skyve.impl.bind.gate;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.skyve.impl.bind.gate.Typing.accepted;
import static org.skyve.impl.bind.gate.Typing.problems;
import static org.skyve.impl.bind.gate.Typing.refused;

import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

import org.junit.jupiter.api.Test;
import org.skyve.metadata.model.Attribute.AttributeType;

/**
 * The task mode (seam rule 4): {@code bean} is the view's fields, read longest binding first, else by walking the
 * document as a task reads it; the task's inputs and variables are names; {@code user} and {@code stash} are not.
 */
class TaskModeTest {
	private final GateFixture fixture = new GateFixture();
	private final GateContext task;
	private final GateContext noDocument;

	TaskModeTest() {
		Map<String, GateType> fields = new LinkedHashMap<>();
		fields.put("name", GateType.STRING);
		fields.put("contact.name", GateType.STRING);
		fields.put("amount", GateFixture.value(AttributeType.decimal2));
		Map<String, GateType> names = new LinkedHashMap<>();
		names.put("bean", new GateType.Fields(fields, fixture.order, false));
		names.put("rate", GateFixture.value(AttributeType.decimal5));
		names.put("count", GateType.LONG);
		task = fixture.task(names, null);
		noDocument = fixture.task(Map.of("bean", new GateType.Fields(fields, null, false)), null);
	}

	/** The view's fields, the document's attributes as a task reads them, and the task's names. */
	@Test
	void reading() {
		assertAll(accepted("bean.name", task, GateType.STRING),
					accepted("bean.contact.name", task, GateType.STRING),
					accepted("bean.contact.since", task, GateFixture.value(AttributeType.date)),
					accepted("bean.status", task, GateType.STRING),
					accepted("bean.contact", task, GateType.STRING),
					accepted("bean.bizId", task, GateType.STRING),
					accepted("bean.lines", task, new GateType.Fields(Map.of(), fixture.line, true)),
					accepted("bean.lines[0].amount", task, GateFixture.value(AttributeType.decimal2)),
					accepted("bean.lines[0].price.add(rate)", task, GateFixture.value(AttributeType.decimal5)),
					accepted("count mod 2", task, GateType.LONG),
					accepted("bean.shape", task, GateFixture.value(AttributeType.geometry)),
					accepted("bean.shape.intersects(bean.shape) and bean.shape.getArea() > 1", task, GateType.BOOLEAN),
					accepted("bean['contact.name']", task, GateType.STRING));
	}

	/** Names the task does not have, and fields the view does not show. */
	@Test
	void refusals() {
		assertAll(refused("bean.nmae", task, GateRules.UNKNOWN_ATTRIBUTE,
							"At line 1, column 6: test.Order has no attribute `nmae`; did you mean `name`? Write `bean.name`."),
					refused("bean.nmae", noDocument, GateRules.UNKNOWN_ATTRIBUTE,
							"At line 1, column 6: the view does not show `nmae`; did you mean `name`? Write `bean.name`."),
					refused("user.name", task, GateRules.UNKNOWN_NAME, "At line 1, column 1: a task has no `user`."),
					refused("stash['x']", task, GateRules.UNKNOWN_NAME, "At line 1, column 1: a task has no `stash`."),
					refused("Status.open", task, GateRules.UNKNOWN_NAME,
							"At line 1, column 1: `Status` names nothing the expression has (class names are refused)."),
					problems("rat + 1", task,
								GateRules.UNKNOWN_NAME,
								"At line 1, column 1: `rat` names nothing the expression has (class names are refused); did you mean `rate`? Write `rate.add(newDecimal5(1))`.",
								GateRules.DECIMAL_OPERATOR,
								"At line 1, column 5: `+` with a `decimal5` side gives a wrong answer in EL, and the method gives null for a null decimal and throws for a null argument, where EL takes null as 0: guard a value that may be null, as in `empty bean.tax ? bean.amount : bean.amount.add(bean.tax)`. Write `rate.add(newDecimal5(1))`."),
					refused("rate * 2", task, GateRules.DECIMAL_OPERATOR,
							"At line 1, column 6: `*` with a `decimal5` side gives a wrong answer in EL, and the method gives null for a null decimal and throws for a null argument, where EL takes null as 0: guard a value that may be null, as in `empty bean.tax ? bean.amount : bean.amount.add(bean.tax)`. Write `rate.multiply(newDecimal5(2))`."),
					refused("bean.contact.foo()", task, GateRules.UNKNOWN_METHOD,
							"At line 1, column 14: `foo` is not on the list of methods of text."));
	}

	/** With no record open, a task has no {@code bean}. */
	@Test
	void noRecord() {
		GateContext none = fixture.task(Map.of(), null);
		assertAll(refused("bean.name", none, GateRules.UNKNOWN_NAME, "At line 1, column 1: no record is open, so a task has no `bean`."));
	}

	/** The chains of names that read one binding of several names, for the {@code bean['a.b']} rewrite. */
	@Test
	void beanBindings() {
		String text = "bean.contact.name += bean.name += bean.contact.since += bean.lines[0].amount";
		List<ExpressionTyper.BeanBinding> bindings = ExpressionTyper.beanBindings(text, ExpressionParser.parse(text), task);
		assertEquals(List.of(new ExpressionTyper.BeanBinding(4, 17, "contact.name"),
								new ExpressionTyper.BeanBinding(38, 52, "contact.since")),
						bindings);
	}
}
