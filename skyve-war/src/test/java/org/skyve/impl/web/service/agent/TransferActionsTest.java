package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertEquals;

import java.util.EnumSet;
import java.util.Set;

import org.junit.jupiter.api.Test;
import org.skyve.impl.metadata.view.ActionImpl;
import org.skyve.metadata.controller.ImplicitActionName;
import org.skyve.sail.engine.SailEngineExecutor;

/**
 * Ties the SAIL engine executor's transfer actions, whose {@code testWidget} state it does not support, to the built-in
 * actions the agent engine refuses as moving a file or running a report ({@link PolicyGate#transferKind}), so that the
 * two cannot drift apart.
 */
class TransferActionsTest {
	/**
	 * Every built-in action the engine refuses as a transfer is one the executor treats as never listed, and no other.
	 */
	@Test
	@SuppressWarnings("static-method")
	void theExecutorsTransferActionsAreThoseTheEngineRefuses() {
		Set<ImplicitActionName> refused = EnumSet.noneOf(ImplicitActionName.class);
		for (ImplicitActionName implicitName : ImplicitActionName.values()) {
			ActionImpl action = new ActionImpl();
			action.setImplicitName(implicitName);
			if (PolicyGate.transferKind(action) != null) {
				refused.add(implicitName);
			}
		}
		assertEquals(SailEngineExecutor.TRANSFER_ACTIONS, refused);
	}
}
