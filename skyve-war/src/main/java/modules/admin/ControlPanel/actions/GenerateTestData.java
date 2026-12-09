package modules.admin.ControlPanel.actions;

import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.ValidationException;
import org.skyve.metadata.controller.AgentPolicy;
import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.module.JobMetaData;
import org.skyve.util.BeanValidator;
import org.skyve.util.PushMessage;
import org.skyve.util.Util;
import org.skyve.web.WebContext;

import jakarta.annotation.Nonnull;
import modules.admin.ControlPanel.ControlPanelExtension;
import modules.admin.domain.AdminJob;
import modules.admin.domain.ControlPanel;

/**
 * Schedules generation of test data for the selected scope.
 */
public class GenerateTestData implements ServerSideAction<ControlPanelExtension> {
	private static final String TEST_NUMBER_TO_GENERATE_DISPLAY_NAME_KEY = "admin.controlPanel.testNumberToGenerate.displayName";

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
		// validate required fields
		validateFields(bean);

		Customer customer = CORE.getCustomer();
		JobMetaData job = AdminJob.J_GENERATE_TEST_DATA.toJob(customer);

		EXT.getJobScheduler().runOneShotJob(job, bean, CORE.getUser());
		EXT.push(new PushMessage().user(CORE.getUser()).rerender());

		return new ServerSideActionResult<>(bean);
	}

	/**
	 * Validates required inputs before submitting the generate-test-data job.
	 *
	 * @param bean The control-panel request bean being validated.
	 * @throws ValidationException If one or more required inputs are missing or invalid.
	 */
	private static void validateFields(ControlPanelExtension bean) {
		ValidationException ve = new ValidationException();

		if (bean.getTestModuleName() == null) {
			ve.getMessages().add(new Message(ControlPanel.testModuleNamePropertyName,
					Util.nullSafeI18n(BeanValidator.VALIDATION_REQUIRED_KEY, Util.nullSafeI18n("admin.controlPanel.testModuleName.displayName"))));
		}

		if (bean.getTestDocumentNames().size() == 0) {
			ve.getMessages().add(new Message(ControlPanel.testDocumentNamesPropertyName, "At least one Document is required."));
		}

		if (bean.getTestNumberToGenerate() == null) {
			ve.getMessages().add(new Message(ControlPanel.testNumberToGeneratePropertyName,
					Util.nullSafeI18n(BeanValidator.VALIDATION_REQUIRED_KEY,
							Util.nullSafeI18n(TEST_NUMBER_TO_GENERATE_DISPLAY_NAME_KEY))));
		}

		if (bean.getTestNumberToGenerate() == null || bean.getTestNumberToGenerate().intValue() < 1) {
			ve.getMessages().add(new Message(ControlPanel.testNumberToGeneratePropertyName,
					Util.nullSafeI18n(TEST_NUMBER_TO_GENERATE_DISPLAY_NAME_KEY) + " must be greater than 0."));

		} else if (bean.getTestNumberToGenerate().intValue() > 10000) {
			ve.getMessages().add(new Message(ControlPanel.testNumberToGeneratePropertyName,
					Util.nullSafeI18n(TEST_NUMBER_TO_GENERATE_DISPLAY_NAME_KEY) + " must be less than 10,000."));
		}
		
		if(Boolean.TRUE.equals(bean.getTestTagGeneratedData()) && bean.getTestTagName()==null) {
			ve.getMessages().add(new Message(ControlPanel.testTagNamePropertyName, "Enter the name of a tag for data tagging"));
		}

		if (! ve.getMessages().isEmpty()) {
			throw ve;
		}
	}

	/**
	 * Returns {@link AgentPolicy#never}: no agent may run this action, whoever confirms it; only a person can, in Skyve.
	 */
	@Override
	public @Nonnull AgentPolicy getAgentPolicy() {
		return AgentPolicy.never;
	}
}
