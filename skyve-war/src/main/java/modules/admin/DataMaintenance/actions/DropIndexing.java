package modules.admin.DataMaintenance.actions;

import org.skyve.EXT;
import org.skyve.content.ContentManager;
import org.skyve.metadata.controller.AgentPolicy;
import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.web.WebContext;

import jakarta.annotation.Nonnull;
import modules.admin.domain.DataMaintenance;

/**
 * Drop/Delete the content indexing (not just a truncate).
 * This is good for upgrading the content management.
 */
public class DropIndexing implements ServerSideAction<DataMaintenance> {
	/**
	 * Performs the execute operation.
	 * @param bean the bean value
	 * @param webContext the webContext value
	 * @return the operation result
	 * @throws Exception if the operation fails
	 */
	@Override
	@SuppressWarnings("resource") // See below
	public ServerSideActionResult<DataMaintenance> execute(DataMaintenance bean, WebContext webContext)
	throws Exception {
		// This content manager is not closed as the content management is stopped and started
		ContentManager cm = EXT.newContentManager();
		cm.dropIndexing();
		
		// Obtain a new content manager to prepare new indexing
		try (ContentManager newCM = EXT.newContentManager()) {
			// do nothing
		}
		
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
