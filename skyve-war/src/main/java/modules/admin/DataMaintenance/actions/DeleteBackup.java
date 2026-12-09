package modules.admin.DataMaintenance.actions;

import java.io.File;

import org.skyve.CORE;
import org.skyve.impl.backup.ExternalBackup;
import org.skyve.metadata.controller.AgentPolicy;
import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.util.FileUtil;
import org.skyve.util.Util;
import org.skyve.web.WebContext;
import org.slf4j.Logger;
import org.skyve.util.logging.SkyveLoggerFactory;

import jakarta.annotation.Nonnull;
import modules.admin.domain.DataMaintenance;

/**
 * Deletes selected backup files from the maintenance backup location.
 */
public class DeleteBackup implements ServerSideAction<DataMaintenance> {
    private static final Logger LOGGER = SkyveLoggerFactory.getLogger(DeleteBackup.class);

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
		String customerName = CORE.getUser().getCustomerName();

		// delete external backup if enabled
		if (ExternalBackup.areExternalBackupsEnabled()) {
			String backupName = bean.getSelectedBackupName();
			if (ExternalBackup.getInstance().exists(backupName)) {
				LOGGER.info("Deleting backup {}", backupName);
				ExternalBackup.getInstance().deleteBackup(bean.getSelectedBackupName());
				LOGGER.info("Deleted backup {}", backupName);
			} else {
				LOGGER.info("Backup {} no longer exists", backupName);
			}
		}
		// delete from local content
		File backup = new File(String.format("%sbackup_%s%s%s",
				Util.getBackupDirectory(),
				customerName,
				File.separator,
				bean.getSelectedBackupName()));
		if (backup.exists()) {
			LOGGER.info("Deleting backup {}", backup.getAbsolutePath());
			FileUtil.delete(backup);
			LOGGER.info("Deleted backup {}", backup.getAbsolutePath());
		} else {
			LOGGER.info("Backup {} no longer exists", backup.getAbsolutePath());
		}

		// deselect the deleted backup
		bean.setSelectedBackupName(null);
		bean.setRefreshBackups(Boolean.TRUE);

		return new ServerSideActionResult<>(bean);
	}

	/**
	 * Returns {@link AgentPolicy#human}: a person must confirm each run of this action before it runs for an agent.
	 */
	@Override
	public @Nonnull AgentPolicy getAgentPolicy() {
		return AgentPolicy.human;
	}
}
