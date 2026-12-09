package org.skyve.metadata.controller;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;

import org.junit.jupiter.api.Test;

/**
 * Tests {@link AgentPolicy.Kind#of(Class)}: a class's own tag, a tag inherited from a superclass, a subclass's own tag
 * over its superclass's, and an untagged class.
 */
@SuppressWarnings("static-method") // JUnit test methods
class AgentPolicyTest {
	@AgentPolicy(AgentPolicy.Kind.human)
	private static class Human {
		// a tagged action class
	}

	@AgentPolicy(AgentPolicy.Kind.never)
	private static class Never {
		// a tagged action class
	}

	private static class Untagged {
		// an untagged action class
	}

	private static class InheritsHuman extends Human {
		// an override that extends a tagged class
	}

	@AgentPolicy(AgentPolicy.Kind.never)
	private static class RetagsHuman extends Human {
		// an override that declares its own tag
	}

	private static class ExtendsUntagged extends Untagged {
		// an override of an untagged class
	}

	@Test
	void aClassHasItsOwnTagOrItsSuperclasssOrNone() {
		assertAll(() -> assertEquals(AgentPolicy.Kind.human, AgentPolicy.Kind.of(Human.class)),
					() -> assertEquals(AgentPolicy.Kind.never, AgentPolicy.Kind.of(Never.class)),
					() -> assertNull(AgentPolicy.Kind.of(Untagged.class), "untagged: the 1b rule applies"),
					() -> assertEquals(AgentPolicy.Kind.human, AgentPolicy.Kind.of(InheritsHuman.class), "inherited"),
					() -> assertEquals(AgentPolicy.Kind.never, AgentPolicy.Kind.of(RetagsHuman.class), "its own tag wins"),
					() -> assertNull(AgentPolicy.Kind.of(ExtendsUntagged.class)));
	}
}
