package modules.admin.Tag.actions;

import java.util.List;

import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.domain.Bean;
import org.skyve.metadata.controller.AgentPolicy;
import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.persistence.DocumentQuery;
import org.skyve.persistence.Persistence;
import org.skyve.web.WebContext;

import jakarta.annotation.Nonnull;
import modules.admin.Tag.TagExtension;

/**
 * Server-side action that tags all records of a specified document type.
 * Queries all instances of the configured module and document, adds them
 * to the tag, and updates the tag's count statistics.
 */
public class TagAll implements ServerSideAction<TagExtension> {
	/**
	 * Tags every bean for the configured upload module/document pair.
	 *
	 * @param bean The tag definition to apply.
	 * @param webContext The current web context.
	 * @return The same tag bean with refreshed counters.
	 * @throws Exception If query or tagging fails.
	 */
	@Override
	public ServerSideActionResult<TagExtension> execute(TagExtension bean, WebContext webContext)
			throws Exception {

		Persistence pers = CORE.getPersistence();

		DocumentQuery q = pers.newDocumentQuery(bean.getUploadModuleName(), bean.getUploadDocumentName());

		List<Bean> beans = q.projectedResults();
		EXT.getTagManager().tag(bean.getBizId(), beans);

		bean.setUploadTagged(Long.valueOf(bean.countDocument(bean.getUploadModuleName(), bean.getUploadDocumentName())));
		bean.setTotalTagged(Long.valueOf(bean.count()));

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
