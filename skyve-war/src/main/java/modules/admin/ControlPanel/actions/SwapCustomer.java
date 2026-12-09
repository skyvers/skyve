package modules.admin.ControlPanel.actions;

import org.skyve.CORE;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.ValidationException;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.metadata.controller.AgentPolicy;
import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.web.WebContext;

import jakarta.annotation.Nonnull;
import modules.admin.ControlPanel.ControlPanelExtension;
import modules.admin.domain.ControlPanel;

/**
 * Swap to the given customer.
 */
public class SwapCustomer implements ServerSideAction<ControlPanelExtension> {
	/**
	 * Performs the execute operation.
	 * @param bean the bean value
	 * @param webContext the webContext value
	 * @return the operation result
	 * @throws Exception if the operation fails
	 */
	@Override
	public ServerSideActionResult<ControlPanelExtension> execute(ControlPanelExtension bean, WebContext webContext) 
	throws Exception {
		bean.setTabIndex(null);
		String customer = bean.getCustomerNameToSwapTo();
		if (customer == null) {
			throw new ValidationException(new Message(ControlPanel.customerNameToSwapToPropertyName,
														"Select a customer"));
		}
		
		try {
			UserImpl user = (UserImpl) CORE.getPersistence().getUser();
			user.setCustomerName(customer);
			user.clearModuleMenus();
			ProvidedRepositoryFactory.getNullSafe().resetMenus(user);
		}
		catch (Exception e) {
			bean.trapException(e);
		}
		return new ServerSideActionResult<>(bean);
	}

	/**
	 * Returns {@link AgentPolicy#never}: no agent may run this action, whoever confirms it; only a person can, in Skyve.
	 */
	@Override
	public @Nonnull AgentPolicy getAgentPolicy() {
		return AgentPolicy.never;
	}
}
