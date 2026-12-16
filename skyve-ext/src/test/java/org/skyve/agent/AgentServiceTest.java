package org.skyve.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.mockito.Mockito.mock;

import java.lang.reflect.InvocationHandler;
import java.lang.reflect.Proxy;
import java.util.List;
import java.util.Map;
import java.util.Set;

import org.junit.jupiter.api.Test;
import org.skyve.metadata.user.User;

/**
 * Tests {@link AgentService#tool}'s default, which an implementation that does not look names up keeps: it finds a
 * name among the principal's listed tools, and a name not listed is {@code null}.
 */
@SuppressWarnings("static-method") // JUnit test methods are instance methods
class AgentServiceTest {
	/**
	 * The default lists the principal's tools and answers the one of the name, or {@code null} for a name none has.
	 */
	@Test
	void theDefaultFindsAListedToolByNameAndNothingElse() {
		AgentPrincipal principal = new AgentPrincipal(mock(User.class), "test:key", "agent test", Set.of(AgentScope.read));
		AgentTool first = tool("first");
		AgentTool second = tool("second");
		List<AgentTool> tools = List.of(first, second);
		// a service that only lists, as an implementation keeping the default would: its default methods run as
		// written, tools answers the two tools, and anything else is not this test's
		AgentService service = (AgentService) Proxy.newProxyInstance(AgentService.class.getClassLoader(),
																		new Class<?>[] {AgentService.class},
																		(proxy, method, arguments) -> {
																			if (method.isDefault()) {
																				return InvocationHandler.invokeDefault(proxy, method, arguments);
																			}
																			if ("tools".equals(method.getName())) {
																				return tools;
																			}
																			throw new UnsupportedOperationException(method.getName());
																		});

		AgentTool found = service.tool(principal, "second");
		AgentTool missing = service.tool(principal, "third");

		assertAll(() -> assertSame(second, found),
					() -> assertNull(missing));
	}

	/**
	 * Makes a read tool of a name.
	 *
	 * @param name the tool's name
	 * @return the tool
	 */
	private static AgentTool tool(String name) {
		return new AgentTool(name, name, name + '.', Map.of(), Map.of(), AgentScope.read, null);
	}
}
