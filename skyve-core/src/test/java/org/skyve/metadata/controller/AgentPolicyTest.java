package org.skyve.metadata.controller;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;

import org.junit.jupiter.api.Test;
import org.skyve.domain.Bean;
import org.skyve.web.WebContext;

import jakarta.annotation.Nonnull;

/**
 * Tests {@link AgentPolicy} and {@link ServerSideAction#getAgentPolicy()}: the words an author writes, an action that
 * says nothing (allow), an action's own policy, a policy inherited from the action it extends, and a subclass's own
 * policy over its superclass's.
 */
@SuppressWarnings("static-method") // JUnit test methods
class AgentPolicyTest {
	/** An action that says nothing of agents. */
	private static class Untagged implements ServerSideAction<Bean> {
		@Override
		public ServerSideActionResult<Bean> execute(Bean bean, WebContext webContext) {
			return new ServerSideActionResult<>(bean);
		}
	}

	/** An action a person must confirm for an agent. */
	private static class Human extends Untagged {
		@Override
		public @Nonnull AgentPolicy getAgentPolicy() {
			return AgentPolicy.human;
		}
	}

	/** An override that extends a human action. */
	private static class InheritsHuman extends Human {
		// keeps its superclass's policy
	}

	/** An override that declares its own policy. */
	private static class RetagsHuman extends Human {
		@Override
		public @Nonnull AgentPolicy getAgentPolicy() {
			return AgentPolicy.never;
		}
	}

	@Test
	void thePoliciesAreTheWordsAnAuthorWrites() {
		assertArrayEquals(new AgentPolicy[] {AgentPolicy.allow, AgentPolicy.human, AgentPolicy.never}, AgentPolicy.values());
		assertEquals(AgentPolicy.never, AgentPolicy.valueOf("never"));
	}

	@Test
	void anActionHasItsOwnPolicyOrItsSuperclasssOrAllow() {
		ServerSideAction<Bean> lambda = (bean, webContext) -> new ServerSideActionResult<>(bean);
		assertAll(() -> assertEquals(AgentPolicy.allow, new Untagged().getAgentPolicy(), "says nothing: the 1b rule applies"),
					() -> assertEquals(AgentPolicy.allow, lambda.getAgentPolicy(), "a lambda says nothing"),
					() -> assertEquals(AgentPolicy.human, new Human().getAgentPolicy()),
					() -> assertEquals(AgentPolicy.human, new InheritsHuman().getAgentPolicy(), "inherited"),
					() -> assertEquals(AgentPolicy.never, new RetagsHuman().getAgentPolicy(), "its own wins"));
	}
}
