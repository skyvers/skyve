package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.List;

import org.junit.jupiter.api.Test;
import org.skyve.impl.metadata.task.TaskWhereOperator;

/**
 * Tests {@link TaskInterpreter#wireValue}: {@code in} sends its values as a list, any other operator its one value, and
 * an operator but {@code in} with other than one value fails loudly, because the validator refuses that, so the task
 * was not validated.
 */
@SuppressWarnings("static-method") // JUnit test methods are instance methods
class TaskInterpreterWireValueTest {
	/**
	 * {@code in} sends the list itself, whatever its size.
	 */
	@Test
	void inSendsItsValuesAsAList() {
		List<Object> several = List.of("a", "b");
		List<Object> one = List.of("a");
		assertAll(() -> assertSame(several, TaskInterpreter.wireValue(TaskWhereOperator.IN, several)),
					() -> assertSame(one, TaskInterpreter.wireValue(TaskWhereOperator.IN, one)));
	}

	/**
	 * Another operator sends its one value, not a list of it.
	 */
	@Test
	void anotherOperatorSendsItsOneValue() {
		assertAll(() -> assertEquals("a", TaskInterpreter.wireValue(TaskWhereOperator.EQUALS, List.of("a"))),
					() -> assertEquals(Integer.valueOf(3), TaskInterpreter.wireValue(TaskWhereOperator.GREATER_THAN, List.of(Integer.valueOf(3)))));
	}

	/**
	 * Another operator with several values, or none, throws a clear {@link IllegalStateException} naming the operator and
	 * the count, rather than sending a list the query engine would have to refuse.
	 */
	@Test
	void anotherOperatorWithOtherThanOneValueFailsLoudly() {
		List<Object> two = List.of("a", "b");
		List<Object> none = List.of();
		IllegalStateException several = assertThrows(IllegalStateException.class,
														() -> TaskInterpreter.wireValue(TaskWhereOperator.EQUALS, two));
		IllegalStateException empty = assertThrows(IllegalStateException.class,
														() -> TaskInterpreter.wireValue(TaskWhereOperator.CONTAINS, none));
		String severalMessage = several.getMessage();
		String emptyMessage = empty.getMessage();
		assertAll(() -> assertTrue(severalMessage.startsWith("equals takes one value, not 2"), severalMessage),
					() -> assertTrue(severalMessage.contains("not validated"), severalMessage),
					() -> assertTrue(emptyMessage.startsWith("contains takes one value, not 0"), emptyMessage));
	}
}
