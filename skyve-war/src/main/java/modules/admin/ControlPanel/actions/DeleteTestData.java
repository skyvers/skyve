package modules.admin.ControlPanel.actions;

import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.MessageSeverity;
import org.skyve.domain.messages.ValidationException;
import org.skyve.metadata.controller.AgentPolicy;
import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.module.JobMetaData;
import org.skyve.persistence.DocumentQuery;
import org.skyve.web.WebContext;

import jakarta.annotation.Nonnull;
import modules.admin.ControlPanel.ControlPanelExtension;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.AdminJob;
import modules.admin.domain.ControlPanel;
import modules.admin.domain.Tag;

/**
 * Deletes generated test data for the selected module scope.
 */
public class DeleteTestData implements ServerSideAction<ControlPanelExtension> {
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
		
		if(bean.getTestTagName()==null) {
			throw new ValidationException(new Message(ControlPanel.testTagNamePropertyName, "Enter a tag for the delete"));
		}
		Customer customer = CORE.getCustomer();
		JobMetaData job = AdminJob.J_DELETE_ALL_TAGGED_DATA_FOR_TAG.toJob(customer);
		
		// Retrieve the Tag for the delete
		DocumentQuery q = CORE.getPersistence().newDocumentQuery(AdminDocument.TAG);
		q.getFilter().addEquals(Tag.namePropertyName, bean.getTestTagName());
		Tag tagForDelete = q.beanResult();
		if(tagForDelete!=null) {
			EXT.getJobScheduler().runOneShotJob(job, tagForDelete, CORE.getUser());
			webContext.growl(MessageSeverity.info, "Delete All Tagged Data For Tag Job has been started");
		} else {
			throw new ValidationException(new Message(ControlPanel.testTagNamePropertyName, "You have no tag by that name"));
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
