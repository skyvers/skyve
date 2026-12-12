package org.skyve.impl.bind;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.util.Map;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.impl.bind.gate.GateContext;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.user.User;

/**
 * A chain of names after a task's {@code bean} in parentheses, through {@link TaskExpressionEvaluator}: the rewrite of
 * a binding as <code>['binding']</code> leaves the parentheses whole, and a binding never crosses a <code>)</code>, so
 * what the gate accepts is what runs.
 */
class TaskParenthesisedChainTest {
	private static final String FRED = "Fred";
	private static final String CONTACT = "contact";

	private Customer customer;

	@BeforeEach
	void bindPersistence() throws Exception {
		customer = mock(Customer.class);
		AbstractPersistence persistence = mock(AbstractPersistence.class);
		User user = mock(User.class);
		when(user.getCustomer()).thenReturn(customer);
		when(persistence.getUser()).thenReturn(user);
		ThreadLocalPersistenceTestUtil.setThreadLocalPersistence(persistence);
	}

	@AfterEach
	@SuppressWarnings("static-method") // JUnit calls instance methods
	void unbindPersistence() throws Exception {
		ThreadLocalPersistenceTestUtil.clearThreadLocalPersistence();
	}

	/**
	 * In <code>(bean).contact.name</code> the binding {@code contact.name} is read from the parenthesised {@code bean},
	 * and it runs. In <code>(bean.contact).name</code> the group is read first, as EL reads it: the view shows the
	 * contact as text, which has no properties, so the gate refuses it; where the contact is a map, it runs.
	 */
	@Test
	void parenthesisedChains() {
		Map<String, Object> bean = Map.of(CONTACT, "c1", "contact.name", FRED);
		GateContext context = GateContext.task(customer, Map.of(ELExpressionEvaluator.BEAN_VARIABLE, TaskExpressionEvaluator.valueType(bean)), null);
		Map<String, Object> none = Map.of();
		assertAll(() -> assertEquals("(bean)['contact.name']", TaskExpressionEvaluator.bracketBeanBindings("(bean).contact.name", context)),
					() -> assertEquals("((bean) )['contact.name']", TaskExpressionEvaluator.bracketBeanBindings("((bean) ).contact.name", context)),
					() -> assertEquals("(bean.contact).name", TaskExpressionEvaluator.bracketBeanBindings("(bean.contact).name", context)),
					() -> assertEquals(FRED, TaskExpressionEvaluator.evaluate("{el:(bean).contact.name}", none, bean)),
					() -> assertEquals(FRED, TaskExpressionEvaluator.evaluate("{el:((bean) ).contact.name}", none, bean)),
					() -> assertEquals(Boolean.TRUE, TaskExpressionEvaluator.evaluate("{el:(bean).contact.name == 'Fred'}", none, bean)),
					() -> {
						String reason = assertThrows(RefusedExpressionException.class,
														() -> TaskExpressionEvaluator.evaluate("{el:(bean.contact).name}", none, bean)).getReason();
						assertTrue(reason.contains("text has no properties"), reason);
					},
					() -> assertEquals(FRED, TaskExpressionEvaluator.evaluate("{el:(bean.contact).name}", none, Map.of(CONTACT, Map.of("name", FRED)))));
	}
}
