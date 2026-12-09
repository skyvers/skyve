package modules.admin.DataMaintenance.actions;

import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.domain.Bean;
import org.skyve.metadata.controller.AgentPolicy;
import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.module.JobMetaData;
import org.skyve.metadata.user.User;
import org.skyve.persistence.DocumentQuery;
import org.skyve.persistence.DocumentQuery.AggregateFunction;
import org.skyve.persistence.Persistence;
import org.skyve.web.WebContext;

import jakarta.annotation.Nonnull;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.AdminJob;
import modules.admin.domain.Audit;
import modules.admin.domain.DataMaintenance;

/**
 * Schedules truncation of audit log data according to retention options.
 */
public class TruncateAuditLog implements ServerSideAction<DataMaintenance> {
	/**
	 * Performs the execute operation.
	 * @param bean the bean value
	 * @param webContext the webContext value
	 * @return the operation result
	 * @throws Exception if the operation fails
	 */
	@Override
	public ServerSideActionResult<DataMaintenance> execute(DataMaintenance bean, WebContext webContext)
			throws Exception {

		Persistence pers = CORE.getPersistence();
		User user = pers.getUser();
		Customer customer = user.getCustomer();
		JobMetaData job = AdminJob.J_TRUNCATE_AUDIT_LOG.toJob(customer);
		
		EXT.getJobScheduler().runOneShotJob(job, bean, user);
	
		bean.setAuditResponse("Job commenced.");
		

		return new ServerSideActionResult<>(bean);
	}
	
	/**
	 * Create the document query for the applicable filter selections
	 * 
	 * @param pers
	 * @param bean
	 * @return
	 * @throws Exception
	 */
	public static DocumentQuery getAuditQuery(Persistence pers, DataMaintenance bean) {

		DocumentQuery qAudits = pers.newDocumentQuery(AdminDocument.AUDIT);
		if (bean.getAuditModuleName() != null) {
			qAudits.getFilter().addEquals(Audit.auditModuleNamePropertyName, bean.getAuditModuleName());
		}
		if (bean.getAuditDocumentName() != null) {
			qAudits.getFilter().addEquals(Audit.auditDocumentNamePropertyName, bean.getAuditDocumentName());
		}
		if (bean.getAuditOperation() != null) {
			qAudits.getFilter().addEquals(Audit.operationPropertyName, bean.getAuditOperation());
		}
		if (bean.getAuditTimestampStart() != null) {
			qAudits.getFilter().addGreaterThanOrEqualTo(Audit.timestampPropertyName, bean.getAuditTimestampStart());
		}
		if (bean.getAuditTimestampEnd() != null) {
			qAudits.getFilter().addLessThanOrEqualTo(Audit.timestampPropertyName, bean.getAuditTimestampEnd());
		}
		if (bean.getAuditUser() != null) {
			qAudits.getFilter().addEquals(Audit.userNamePropertyName, bean.getAuditUser().getUserName());
		}

		return qAudits;
	}

	/**
	 * Get count of affected records
	 * 
	 * @param pers
	 * @param bean
	 * @return
	 */
	public static DataMaintenance setResultCount(Persistence pers, DataMaintenance bean) {
		DataMaintenance result = bean;

		DocumentQuery qAudits = getAuditQuery(pers, bean);
		qAudits.addAggregateProjection(AggregateFunction.Count, Bean.DOCUMENT_ID, "CountOfAudits");

		Number countOfAudit = qAudits.scalarResult(Number.class);
		bean.setAuditMatchCount(Integer.valueOf((countOfAudit == null) ? 0 : countOfAudit.intValue()));

		return result;
	}

	/**
	 * Returns {@link AgentPolicy#never}: no agent may run this action, whoever confirms it; only a person can, in Skyve.
	 */
	@Override
	public @Nonnull AgentPolicy getAgentPolicy() {
		return AgentPolicy.never;
	}
}
