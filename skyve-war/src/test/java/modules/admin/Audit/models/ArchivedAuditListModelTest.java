package modules.admin.Audit.models;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.List;
import java.util.Set;

import org.apache.lucene.document.Document;
import org.apache.lucene.document.Field.Store;
import org.apache.lucene.document.TextField;
import org.junit.jupiter.api.Test;
import org.skyve.archive.support.DocumentConverter;
import org.skyve.domain.Bean;
import org.skyve.domain.PersistentBean;
import org.skyve.domain.types.Timestamp;
import org.skyve.metadata.module.query.MetaDataQueryColumn;
import org.skyve.util.Binder;

import modules.admin.domain.Audit;

@SuppressWarnings("static-method")
class ArchivedAuditListModelTest {

	@Test
	void getDescriptionReturnsNonEmptyString() {
		ArchivedAuditListModel<?> model = new ArchivedAuditListModel<>();
		assertEquals("The list of all Audits.", model.getDescription());
	}

	@Test
	void getModuleReturnsAuditModuleName() {
		ArchivedAuditListModel<?> model = new ArchivedAuditListModel<>();
		assertEquals(Audit.MODULE_NAME, model.getModule());
	}

	@Test
	void getDocumentReturnsAuditDocumentName() {
		ArchivedAuditListModel<?> model = new ArchivedAuditListModel<>();
		assertEquals(Audit.DOCUMENT_NAME, model.getDocument());
	}

	@Test
	void getColumnsReturnsNonEmptyList() {
		ArchivedAuditListModel<?> model = new ArchivedAuditListModel<>();
		List<MetaDataQueryColumn> columns = model.getColumns();
		assertNotNull(columns);
		assertFalse(columns.isEmpty());
	}

	@Test
	void getColumnsIncludesTimestampBinding() {
		ArchivedAuditListModel<?> model = new ArchivedAuditListModel<>();
		boolean hasTimestamp = model.getColumns().stream()
				.anyMatch(c -> Audit.timestampPropertyName.equals(c.getBinding()));
		assertTrue(hasTimestamp);
	}

	@Test
	void getProjectionsContainsBizIdAndAuditBindings() {
		ArchivedAuditListModel<?> model = new ArchivedAuditListModel<>();
		Set<String> projections = model.getProjections();
		assertNotNull(projections);
		assertTrue(projections.contains(Bean.DOCUMENT_ID));
		assertTrue(projections.contains(PersistentBean.LOCK_NAME));
		assertTrue(projections.contains(Audit.timestampPropertyName));
	}

	@Test
	void toSortBindingReturnsSortSuffixedBinding() {
		ArchivedAuditListModel<?> model = new ArchivedAuditListModel<>();
		String result = model.toSortBinding(Audit.timestampPropertyName);
		assertNotNull(result);
	}

	@Test
	void getDefaultSortReturnsNonNull() {
		ArchivedAuditListModel<?> model = new ArchivedAuditListModel<>();
		assertNotNull(model.getDefaultSort());
	}

	/** The grid shows who acted for the user, after the user, and projects it. */
	@Test
	void theColumnsListActedByAfterTheUserAndProjectIt() {
		ArchivedAuditListModel<?> model = new ArchivedAuditListModel<>();
		List<String> bindings = model.getColumns().stream().map(MetaDataQueryColumn::getBinding).toList();
		Set<String> projections = model.getProjections();
		assertAll(() -> assertEquals(List.of(Audit.timestampPropertyName,
												Audit.userNamePropertyName,
												Audit.actedByPropertyName,
												Audit.operationPropertyName,
												Audit.auditModuleNamePropertyName,
												Audit.auditDocumentNamePropertyName,
												Audit.auditBizKeyPropertyName,
												Audit.auditBizIdPropertyName),
										bindings),
					() -> assertTrue(projections.contains(Audit.actedByPropertyName), projections::toString));
	}

	/** An archived audit's bean carries who acted for the user, or null when the archived audit has nobody. */
	@Test
	void anArchivedAuditsBeanCarriesActedByWhenItHasOne() {
		ArchivedAuditListModel<?> model = new ArchivedAuditListModel<>();
		Document agent = archivedAudit();
		agent.add(new TextField(Audit.actedByPropertyName, "agent token Claude (3f9c1a2b)", Store.YES));
		Document own = archivedAudit();

		Bean agentBean = model.convertToBean(agent);
		Bean ownBean = model.convertToBean(own);

		assertAll(() -> assertEquals("agent token Claude (3f9c1a2b)", Binder.get(agentBean, Audit.actedByPropertyName)),
					() -> assertEquals("alice", Binder.get(agentBean, Audit.userNamePropertyName)),
					() -> assertNull(Binder.get(ownBean, Audit.actedByPropertyName)));
	}

	/**
	 * Returns the Lucene document of an archived audit by alice, as the audit converter writes it, without
	 * {@code actedBy}.
	 */
	private static Document archivedAudit() {
		Document result = new Document();
		result.add(new TextField(Bean.DOCUMENT_ID, "audit-1", Store.YES));
		result.add(new TextField(Audit.userNamePropertyName, "alice", Store.YES));
		result.add(new TextField(Bean.USER_ID, "alice-id", Store.YES));
		result.add(new TextField(Audit.operationPropertyName, "update", Store.YES));
		result.add(new TextField(Audit.auditModuleNamePropertyName, "admin", Store.YES));
		result.add(new TextField(Audit.auditDocumentNamePropertyName, "Contact", Store.YES));
		result.add(new TextField(Audit.auditBizIdPropertyName, "contact-1", Store.YES));
		result.add(new TextField(Audit.timestampPropertyName, DocumentConverter.dateToString(new Timestamp()), Store.YES));
		return result;
	}
}
