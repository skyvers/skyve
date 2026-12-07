package modules.admin.ReportTemplate;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertIterableEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static util.RunAsTestData.proxy;
import static util.RunAsTestData.report;
import static util.RunAsTestData.saveInactiveUser;
import static util.RunAsTestData.saveUser;
import static util.RunAsTestData.setColumn;

import java.util.List;

import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.domain.messages.ValidationException;
import org.skyve.persistence.Persistence;

import modules.admin.UserProxy.UserProxyExtension;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.ReportTemplate;
import modules.admin.domain.UserProxy;
import util.AbstractH2Test;

/**
 * H2-backed tests for ReportTemplateBizlet refusing a scheduled report whose run as user is inactive.
 */
@SuppressWarnings("static-method")
class ReportTemplateBizletH2Test extends AbstractH2Test {
	@Test
	void schedulingAReportThatRunsAsAnInactiveUserIsRefused() {
		Persistence p = CORE.getPersistence();
		ReportTemplateExtension report = report(proxy(saveInactiveUser()), true);

		ValidationException e = assertThrows(ValidationException.class, () -> p.save(report));

		assertIterableEquals(List.of(ReportTemplate.runAsPropertyName), e.getMessages().get(0).getBindings());
	}

	@Test
	void unschedulingAReportThatRunsAsAnInactiveUserIsAllowed() {
		Persistence p = CORE.getPersistence();
		UserProxyExtension runAs = proxy(saveUser());
		ReportTemplateExtension report = p.save(report(runAs, true));
		// Make the user inactive the way an import would, as the user bizlet refuses it
		setColumn(AdminDocument.USER, UserProxy.inactivePropertyName, Boolean.TRUE, runAs.getBizId());

		report.setScheduled(Boolean.FALSE);
		ReportTemplateExtension result = assertDoesNotThrow(() -> p.save(report));

		assertEquals(Boolean.FALSE, result.getScheduled());
	}
}
