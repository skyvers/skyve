package org.skyve.impl.metadata.behaviour;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.mockito.Mockito.verify;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;
import org.skyve.domain.Bean;
import org.skyve.impl.metadata.repository.behaviour.ActionMetaData;
import org.skyve.metadata.controller.AgentPolicy;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.web.WebContext;

@ExtendWith(MockitoExtension.class)
class ServerSideMetaDataActionTest {

	@Mock
	private ActionMetaData actionMetaData;

	@Mock
	private Bean bean;

	@Mock
	private WebContext webContext;

	@Test
	void executeCallsMetaDataActionAndReturnsBean() throws Exception {
		ServerSideMetaDataAction action = new ServerSideMetaDataAction(actionMetaData);
		ServerSideActionResult<Bean> result = action.execute(bean, webContext);
		verify(actionMetaData).execute(bean);
		assertNotNull(result);
		assertSame(bean, result.getBean());
	}

	/**
	 * The action returns the policy its metadata declares, and {@code allow} when the metadata says nothing.
	 */
	@Test
	@SuppressWarnings("static-method") // a JUnit test method
	void getAgentPolicyReturnsTheMetaDatasPolicyOrAllow() {
		ActionMetaData unsaid = new ActionMetaData();
		ActionMetaData human = new ActionMetaData();
		human.setAgentPolicy(AgentPolicy.human);
		ActionMetaData never = new ActionMetaData();
		never.setAgentPolicy(AgentPolicy.never);
		assertAll(() -> assertEquals(AgentPolicy.allow, new ServerSideMetaDataAction(unsaid).getAgentPolicy()),
					() -> assertEquals(AgentPolicy.human, new ServerSideMetaDataAction(human).getAgentPolicy()),
					() -> assertEquals(AgentPolicy.never, new ServerSideMetaDataAction(never).getAgentPolicy()));
	}
}
