package modules.kitchensink.VueListGridFixture.actions;

import java.util.List;

import org.skyve.CORE;
import org.skyve.domain.messages.ValidationException;
import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.persistence.DocumentQuery;
import org.skyve.persistence.Persistence;
import org.skyve.web.WebContext;

import jakarta.annotation.Nonnull;
import modules.kitchensink.domain.ListAttributes;
import modules.kitchensink.domain.VueListGridFixture;

/**
 * Deletes the rows that Make Rows made with the fixture's tag.
 */
public class DeleteRows implements ServerSideAction<VueListGridFixture> {
	/**
	 * Deletes the fixture's tagged rows.
	 *
	 * @param bean	the fixture, whose tag names the rows
	 * @param webContext	the current web context
	 * @return	the fixture, with an outcome saying how many rows it deleted
	 * @throws ValidationException	if the fixture has no tag
	 */
	@Override
	public ServerSideActionResult<VueListGridFixture> execute(VueListGridFixture bean, WebContext webContext) {
		int deleted = deleteRows(tag(bean));
		bean.setOutcome("Deleted " + deleted + " rows");
		return new ServerSideActionResult<>(bean);
	}

	/**
	 * Returns the fixture's tag.
	 *
	 * @throws ValidationException	if it has none
	 */
	static @Nonnull String tag(@Nonnull VueListGridFixture bean) {
		String result = bean.getTag();
		if ((result == null) || result.isBlank()) {
			throw new ValidationException(VueListGridFixture.tagPropertyName, "Enter a tag for the rows");
		}
		return result;
	}

	/**
	 * Deletes the list attributes whose Id is the tag.
	 *
	 * @param tag	the tag
	 * @return	how many it deleted
	 */
	static int deleteRows(@Nonnull String tag) {
		Persistence persistence = CORE.getPersistence();
		DocumentQuery query = persistence.newDocumentQuery(ListAttributes.MODULE_NAME, ListAttributes.DOCUMENT_NAME);
		query.getFilter().addEquals(ListAttributes.idPropertyName, tag);
		List<ListAttributes> rows = query.beanResults();
		for (ListAttributes row : rows) {
			persistence.delete(row);
		}
		return rows.size();
	}
}
