package modules.admin.Tag.actions;

import org.skyve.CORE;
import org.skyve.metadata.controller.AgentPolicy;
import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.persistence.Persistence;
import org.skyve.web.WebContext;

import jakarta.annotation.Nonnull;
import modules.admin.Tag.TagExtension;

/**
 * Server-side action that clears all tagged items from a tag by deleting
 * all entries in the ADM_Tagged table and resetting the tag counts to zero.
 */
public class Clear implements ServerSideAction<TagExtension> {
	/**
	 * Removes all tagged rows associated with the current tag.
	 *
	 * @param bean The tag to clear.
	 * @param webContext The current web context.
	 * @return The same tag bean with counters reset.
	 * @throws Exception If SQL execution fails.
	 */
	@Override
	public ServerSideActionResult<TagExtension> execute(TagExtension bean, WebContext webContext)
			throws Exception {
		// clear tagged values
		StringBuilder deleteSQL = new StringBuilder();
		deleteSQL.append("delete from ADM_Tagged where tag_id = ");
		deleteSQL.append("'").append(bean.getBizId()).append("'");
		deleteSQL.append(" and bizCustomer = '").append(bean.getBizCustomer()).append("'");

		Persistence persistence = CORE.getPersistence();
		persistence.newSQL(deleteSQL.toString()).execute();

		bean.setUploadTagged(Long.valueOf(0));
		bean.setTotalTagged(Long.valueOf(0));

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
