package org.skyve.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.Mockito.mock;

import java.util.HashSet;
import java.util.Set;

import org.junit.jupiter.api.Test;
import org.skyve.metadata.user.User;

/**
 * Tests that a principal keeps its own unmodifiable copy of its scopes, so that they cannot change after it is made.
 */
@SuppressWarnings("static-method") // JUnit test methods are instance methods
class AgentPrincipalTest {
	@Test
	void aPrincipalKeepsAnUnmodifiableCopyOfItsScopes() {
		Set<AgentScope> scopes = new HashSet<>(Set.of(AgentScope.read));
		AgentPrincipal principal = new AgentPrincipal(mock(User.class), "test:key", "agent test", scopes);
		scopes.clear();

		Set<AgentScope> kept = principal.scopes();
		assertAll(() -> assertEquals(Set.of(AgentScope.read), kept, "a change to the set given is not seen"),
					() -> assertThrows(UnsupportedOperationException.class, () -> kept.add(AgentScope.read)));
	}
}
