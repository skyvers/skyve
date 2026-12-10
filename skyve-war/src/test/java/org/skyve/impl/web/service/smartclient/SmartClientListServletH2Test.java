package org.skyve.impl.web.service.smartclient;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.when;

import java.io.IOException;
import java.io.PrintWriter;
import java.io.StringWriter;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.security.Principal;
import java.util.Collections;
import java.util.Enumeration;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.SortedMap;
import java.util.TreeMap;
import java.util.UUID;
import java.util.concurrent.atomic.AtomicBoolean;

import org.skyve.EXT;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.domain.Bean;
import org.skyve.domain.PersistentBean;
import org.skyve.impl.web.SortParameterImpl;
import org.skyve.impl.cache.StateUtil;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.util.OWASP;
import org.skyve.impl.util.json.JSONReader;
import org.skyve.impl.web.AbstractWebContext;
import org.skyve.impl.web.RequestUxUiSelection;
import org.skyve.impl.web.UserAgent;
import org.skyve.impl.snapshot.SmartClientFilterOperator;
import org.skyve.metadata.SortDirection;
import org.skyve.metadata.router.UxUi;
import org.skyve.metadata.user.User;
import org.skyve.metadata.module.query.MetaDataQueryProjectedColumn;
import org.skyve.metadata.view.TextOutput.Sanitisation;
import org.skyve.metadata.view.model.list.Filter;
import org.skyve.metadata.view.model.list.ListModel;
import org.skyve.persistence.AutoClosingIterable;
import org.skyve.persistence.DocumentQuery.AggregateFunction;
import org.skyve.util.DataBuilder;
import org.skyve.util.Util;
import org.skyve.util.test.SkyveFixture.FixtureType;
import org.skyve.web.SortParameter;
import org.skyve.web.UserAgentType;
import org.skyve.web.WebContext;

import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;

import jakarta.servlet.ServletException;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpServletResponse;
import jakarta.servlet.http.HttpSession;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.CommunicationTemplate;
import modules.admin.domain.Contact;
import modules.admin.domain.MessageAuditLog;
import modules.admin.domain.Snapshot;
import modules.test.AbstractSkyveTest;
import modules.test.domain.AllAttributesPersistent;
import modules.test.domain.TestDocument;

class SmartClientListServletH2Test extends AbstractSkyveTest {
	private static final String DATASOURCE = "test_AllAttributesPersistent";
	private static final String CONTACTS_DATASOURCE = "admin_qContacts";
	private static final String CHANGED_BY_ANOTHER_REQUEST = "changed by another request";

	/**
	 * Build the test user's menus as login does; the menus are what grant list (aggregate) access.
	 */
	@BeforeEach
	void resetMenus() {
		ProvidedRepositoryFactory.getNullSafe().resetMenus(u);
	}

	@AfterEach
	void restorePersistenceUser() {
		AbstractPersistence.get().setUser(u);
	}

	@Test
	void fetchDefaultQueryRowsWithSimpleCriteria() throws Exception {
		AllAttributesPersistent bean = saveUncommittedBean("list-fetch");
		SortedMap<String, Object> parameters = new TreeMap<>();
		parameters.put("text", "list-fetch");

		String body = invokeFetch(0,
				25,
				SmartClientFilterOperator.substring,
				null,
				null,
				null,
				false,
				parameters);

		assertSuccessfulFetch(body);
		assertTrue(body.contains(bean.getBizId()));
	}

	@Test
	void fetchDefaultQueryRowsWithAdvancedCriteria() throws Exception {
		AllAttributesPersistent bean = saveUncommittedBean("list-advanced");
		String criteria = "{\"fieldName\":\"text\",\"operator\":\"iContains\",\"value\":\"list-advanced\"}";

		String body = invokeFetch(0,
				10,
				null,
				new String[] { criteria },
				null,
				null,
				false,
				new TreeMap<>(Map.of("operator", "and")));

		assertSuccessfulFetch(body);
		assertTrue(body.contains(bean.getBizId()));
	}

	/**
	 * Verifies an advanced criterion nested past the JSON reader's limit fails with the reader's parse exception,
	 * not a stack overflow, and that the servlet answers it with its normal error response.
	 */
	@Test
	void aCriterionNestedTooDeepIsMalformedAndAnUnexpectedError() throws Exception {
		String deep = "{\"operator\":\"and\",\"criteria\":" + "[".repeat(30_000) + "]".repeat(30_000) + "}";

		InvocationTargetException e = assertThrows(InvocationTargetException.class,
				() -> invokeFetch(0, 10, null, new String[] { deep }, null, null, false, new TreeMap<>(Map.of("operator", "and"))));
		IllegalStateException cause = assertInstanceOf(IllegalStateException.class, e.getCause());
		assertEquals("Malformed JSON - nested deeper than " + JSONReader.MAX_DEPTH, cause.getMessage());

		CapturedResponse response = service(newRequest(u)
				.param("_operationType", Operation.fetch.toString())
				.param("_dataSource", CONTACTS_DATASOURCE)
				.param("operator", "and")
				.param("criteria", deep)).doGet();
		assertUnexpectedFetchError(response.body());
	}

	@Test
	void fetchDefaultQueryRowsWithSortAndPagedWindow() throws Exception {
		AllAttributesPersistent first = saveUncommittedBean("list-sort-a");
		AllAttributesPersistent second = saveUncommittedBean("list-sort-b");
		SortParameterImpl sort = new SortParameterImpl();
		sort.setBy("text");
		sort.setDirection(SortDirection.descending);

		String body = invokeFetch(0,
				1,
				SmartClientFilterOperator.substring,
				null,
				new SortParameter[] { sort },
				null,
				false,
				new TreeMap<>(Map.of("text", "list-sort")));

		assertSuccessfulFetch(body);
		assertTrue(body.contains("\"endRow\":1"), body);
		assertTrue(body.contains(second.getBizId()), body);
		assertTrue(!body.contains(first.getBizId()), body);
	}

	@Test
	void fetchResetsStartRowWhenRequestedPageIsBeyondFilteredRows() throws Exception {
		AllAttributesPersistent bean = saveUncommittedBean("list-page-reset");
		SortedMap<String, Object> parameters = new TreeMap<>();
		parameters.put("text", "list-page-reset");

		String body = invokeFetch(99,
				100,
				SmartClientFilterOperator.substring,
				null,
				null,
				null,
				false,
				parameters);

		assertSuccessfulFetch(body);
		assertTrue(body.contains("\"startRow\":0"), body);
		assertTrue(body.contains("\"endRow\":1"), body);
		assertTrue(body.contains("\"totalRows\":1"), body);
		assertTrue(!body.contains(bean.getBizId()), body);
	}

	@Test
	void doGetReturnsEmptyResponseWhenOperationTypeMissing() throws Exception {
		CapturedResponse response = service(newRequest(u).param("_dataSource", DATASOURCE)).doGet();

		assertTrue(response.body().contains("{}"));
	}

	@Test
	void doPostDelegatesToEmptyResponseWhenOperationTypeMissing() throws Exception {
		CapturedResponse response = service(newRequest(u).param("_dataSource", DATASOURCE)).doPost();

		assertTrue(response.body().contains("{}"));
	}

	@Test
	void doGetReturnsSmartClientErrorForMissingDatasource() throws Exception {
		CapturedResponse response = service(newRequest(u).param("_operationType", Operation.fetch.toString())).doGet();

		assertTrue(response.body().contains("\"status\":-1"));
		assertTrue(response.body().contains("\"totalRows\":0"));
	}

	@Test
	void doPostDelegatesToSmartClientErrorForMissingDatasource() throws Exception {
		CapturedResponse response = service(newRequest(u).param("_operationType", Operation.fetch.toString())).doPost();

		assertTrue(response.body().contains("\"status\":-1"));
		assertTrue(response.body().contains("\"totalRows\":0"));
	}

	@Test
	void fetchLogsTheRowCountWhenCommandTracing() throws Exception {
		AllAttributesPersistent bean = saveUncommittedBean("list-trace");
		boolean commandTrace = UtilImpl.COMMAND_TRACE;
		UtilImpl.COMMAND_TRACE = true;
		try {
			String body = invokeFetch(0, 25, SmartClientFilterOperator.substring, null, null, null, false,
										new TreeMap<>(Map.of("text", "list-trace")));

			assertSuccessfulFetch(body);
			assertTrue(body.contains(bean.getBizId()), body);
		}
		finally {
			UtilImpl.COMMAND_TRACE = commandTrace;
		}
	}

	@Test
	void simpleCriteriaOnAVariantDomainFilterOnTheMatchingCodes() throws Exception {
		org.skyve.metadata.module.Module admin = c.getModule(Snapshot.MODULE_NAME);
		org.skyve.metadata.model.document.Document snapshot = admin.getDocument(c, Snapshot.DOCUMENT_NAME);
		ListModel<Bean> model = EXT.newListModel(admin.getDocumentDefaultQuery(c, Snapshot.DOCUMENT_NAME));
		Filter before = model.getFilter();
		assertTrue((before != null) && before.isEmpty());

		SmartClientListServlet.addSimpleFilterCriteriaToQuery(admin,
																snapshot,
																c,
																SmartClientFilterOperator.substring,
																new TreeMap<>(Map.of(Snapshot.moduleNamePropertyName, "admin")),
																null,
																model);

		Filter after = model.getFilter();
		assertTrue((after != null) && (! after.isEmpty()));
	}

	@Test
	void fetchWithABlankSortByIsAnError() throws Exception {
		CapturedResponse response = service(newRequest(u)
				.param("_operationType", Operation.fetch.toString())
				.param("_dataSource", CONTACTS_DATASOURCE)
				.param("_sortBy", " ")).doGet();

		assertUnexpectedFetchError(response.body());
	}

	@Test
	void fetchSortsByTheSortByBindingInTheRequestedDirection() throws Exception {
		Contact first = saveContact("list-sort-by-a");
		Contact second = saveContact("list-sort-by-b");

		CapturedResponse response = service(newRequest(u)
				.param("_operationType", Operation.fetch.toString())
				.param("_dataSource", CONTACTS_DATASOURCE)
				.param("_textMatchStyle", SmartClientFilterOperator.substring.toString())
				.param(Contact.namePropertyName, "list-sort-by-")
				.param("_sortBy", "-" + Contact.namePropertyName)).doGet();

		String body = response.body();
		assertSuccessfulFetch(body);
		assertTrue(body.indexOf(second.getBizId()) >= 0, body);
		assertTrue(body.indexOf(second.getBizId()) < body.indexOf(first.getBizId()), body);
	}

	@Test
	void fetchOfAModelDatasourceUsesTheModelsDrivingDocument() throws Exception {
		boolean accessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = false; // the model's access is not under test
		try {
			CapturedResponse response = service(newRequest(u)
					.param("_operationType", Operation.fetch.toString())
					.param("_dataSource", "kitchensink_ModelLookupFixture__LookupValuesModel")).doGet();

			assertSuccessfulFetch(response.body());
		}
		finally {
			UtilImpl.ACCESS_CONTROL = accessControl;
		}
	}

	/**
	 * The message of a refused access says nothing of what was refused or why, and has no reference.
	 */
	@Test
	void aFetchOfAListTheUserCannotAccessIsRefusedInPlainWords() throws Exception {
		UserImpl denied = spy((UserImpl) u);
		doReturn(Boolean.FALSE).when(denied).canAccess(any(), anyString());

		CapturedResponse response = service(newRequest(denied)
				.param("_operationType", Operation.fetch.toString())
				.param("_dataSource", CONTACTS_DATASOURCE)).doGet();

		assertEquals("{\"response\":{\"status\":-1,\"startRow\":0,\"endRow\":0,\"totalRows\":0,\"data\":\"" +
						OWASP.escapeJsonString(Util.nullSafeI18n("page.refused.explanation")) + "\"}}",
						response.body());
		assertFalse(response.body().contains("page.refused"), response.body());
	}

	@Test
	void aFetchOfADocumentTheUserCannotReadIsStillAnUnexpectedError() throws Exception {
		UserImpl denied = spy((UserImpl) u);
		doReturn(Boolean.FALSE).when(denied).canReadDocument(any());

		CapturedResponse response = service(newRequest(denied)
				.param("_operationType", Operation.fetch.toString())
				.param("_dataSource", CONTACTS_DATASOURCE)).doGet();

		assertUnexpectedFetchError(response.body());
	}

	@Test
	void aViewConversationWithoutPersistenceIsAnUnexpectedError() throws Exception {
		RequestBuilder request = newRequest(u);
		String webId = request.cacheConversation(AllAttributesPersistent.newInstance(), null);

		CapturedResponse response = service(request
				.param("_operationType", Operation.fetch.toString())
				.param("_dataSource", CONTACTS_DATASOURCE)
				.param(AbstractWebContext.CONTEXT_NAME, webId)
				.param(AbstractWebContext.CONTINUE_CONVERSATION, "true")).doGet();

		assertUnexpectedFetchError(response.body());
	}

	/**
	 * A list grid in an edit view sends the view's conversation with its fetch, which reads it but does not change it.
	 * So a change another request caches while the fetch runs (as a lookup's New does) is still there afterwards.
	 */
	@Test
	void aFetchWithTheViewsConversationKeepsAChangeAnotherRequestCachedMeanwhile() throws Exception {
		RequestBuilder request = newRequest(u);
		String webId = request.cacheConversation(Contact.newInstance(), null);

		CapturedResponse response = service(request
				.param("_operationType", Operation.fetch.toString())
				.param("_dataSource", CONTACTS_DATASOURCE)
				.param(AbstractWebContext.CONTEXT_NAME, webId)
				.param("_startRow", "0")
				.whenRead("_startRow", () -> cacheAChange(webId))).doPost();

		assertSuccessfulFetch(response.body());
		assertEquals(CHANGED_BY_ANOTHER_REQUEST, cachedContact(webId).getName());
	}

	/**
	 * A fetch in the view's conversation (a lookup's pick list, or a list grid that continues it) runs in its
	 * persistence but changes nothing the next request needs, so it too keeps a change another request caches meanwhile.
	 */
	@Test
	void aFetchInTheViewsConversationKeepsAChangeAnotherRequestCachedMeanwhile() throws Exception {
		RequestBuilder request = newRequest(u);
		String webId = request.cacheConversation(Contact.newInstance(), AbstractPersistence.get());

		CapturedResponse response = service(request
				.param("_operationType", Operation.fetch.toString())
				.param("_dataSource", CONTACTS_DATASOURCE)
				.param(AbstractWebContext.CONTEXT_NAME, webId)
				.param(AbstractWebContext.CONTINUE_CONVERSATION, "")
				.param("_startRow", "0")
				.whenRead("_startRow", () -> cacheAChange(webId))).doPost();

		assertSuccessfulFetch(response.body());
		assertEquals(CHANGED_BY_ANOTHER_REQUEST, cachedContact(webId).getName());
	}

	/**
	 * A row flagged in the view's conversation is the conversation's own bean when the view shows it, so the
	 * conversation is cached with the flag.
	 */
	@Test
	void aFlagInTheViewsConversationIsCachedWithIt() throws Exception {
		Contact contact = saveContact("list-conversation-flag");
		RequestBuilder request = newRequest(u);
		String webId = request.cacheConversation(contact, AbstractPersistence.get());

		CapturedResponse response = service(request
				.withCsrfToken()
				.param("_operationType", Operation.update.toString())
				.param("_dataSource", CONTACTS_DATASOURCE)
				.param(AbstractWebContext.CONTEXT_NAME, webId)
				.param(AbstractWebContext.CONTINUE_CONVERSATION, "")
				.param(Bean.DOCUMENT_ID, contact.getBizId())
				.param(PersistentBean.FLAG_COMMENT_NAME, "flagged in the view")).doPost();

		String body = response.body();
		assertTrue(body.startsWith("{\"response\":{\"status\":0"), body);
		assertEquals("flagged in the view", cachedContact(webId).getBizFlagComment());
		assertEquals("flagged in the view", storedFlagComment(contact));
	}

	/**
	 * A flag in the view's conversation changes it, but another request cached the conversation while the flag ran: the
	 * flag fails and is rolled back, and the other request's conversation is kept.
	 */
	@Test
	void aFlagInTheViewsConversationFailsWhenAnotherRequestCachedItMeanwhile() throws Exception {
		Contact contact = saveContact("list-conversation-flag-refused");
		RequestBuilder request = newRequest(u);
		String webId = request.cacheConversation(contact, AbstractPersistence.get());

		CapturedResponse response = service(request
				.withCsrfToken()
				.param("_operationType", Operation.update.toString())
				.param("_dataSource", CONTACTS_DATASOURCE)
				.param(AbstractWebContext.CONTEXT_NAME, webId)
				.param(AbstractWebContext.CONTINUE_CONVERSATION, "")
				.param(Bean.DOCUMENT_ID, contact.getBizId())
				.param(PersistentBean.FLAG_COMMENT_NAME, "flagged in the view")
				.whenRead(PersistentBean.FLAG_COMMENT_NAME, () -> cacheAChange(webId))).doPost();

		String body = response.body();
		assertTrue(body.startsWith("{\"response\":{\"status\":-1"), body);
		assertUnexpectedError(body);
		Contact cached = cachedContact(webId);
		assertEquals(CHANGED_BY_ANOTHER_REQUEST, cached.getName());
		assertNull(cached.getBizFlagComment());
		assertNull(storedFlagComment(contact));
	}

	/**
	 * A row removed in the view's conversation is removed in its persistence, so the conversation is cached with it; and
	 * when another request cached the conversation meanwhile, the remove fails and is rolled back, and the other
	 * request's conversation is kept.
	 */
	@Test
	void aRemoveInTheViewsConversationIsKeptOnlyWhenNoOtherRequestCachedItMeanwhile() throws Exception {
		Contact removed = saveContact("list-conversation-remove");
		Contact kept = saveContact("list-conversation-remove-refused");
		RequestBuilder request = newRequest(u);
		String webId = request.cacheConversation(Contact.newInstance(), AbstractPersistence.get());

		CapturedResponse response = service(request
				.withCsrfToken()
				.param("_operationType", Operation.remove.toString())
				.param("_dataSource", CONTACTS_DATASOURCE)
				.param(AbstractWebContext.CONTEXT_NAME, webId)
				.param(AbstractWebContext.CONTINUE_CONVERSATION, "")
				.param(Bean.DOCUMENT_ID, removed.getBizId())).doPost();
		assertEquals("{\"response\":{\"status\":0}}", response.body());
		assertEquals(0, storedContacts(removed));

		RequestBuilder refused = newRequest(u);
		String refusedWebId = refused.cacheConversation(Contact.newInstance(), AbstractPersistence.get());
		CapturedResponse failed = service(refused
				.withCsrfToken()
				.param("_operationType", Operation.remove.toString())
				.param("_dataSource", CONTACTS_DATASOURCE)
				.param(AbstractWebContext.CONTEXT_NAME, refusedWebId)
				.param(AbstractWebContext.CONTINUE_CONVERSATION, "")
				.param("_tagId", "null")
				.param(Bean.DOCUMENT_ID, kept.getBizId())
				.whenRead("_tagId", () -> cacheAChange(refusedWebId))).doPost();
		String body = failed.body();
		assertTrue(body.startsWith("{\"response\":{\"status\":-1"), body);
		assertUnexpectedError(body);
		assertEquals(CHANGED_BY_ANOTHER_REQUEST, cachedContact(refusedWebId).getName());
		assertEquals(1, storedContacts(kept));
	}

	/**
	 * Returns how many contacts with a contact's bizId are stored, counted with SQL in a new persistence.
	 */
	private int storedContacts(Contact contact) {
		AbstractPersistence persistence = AbstractPersistence.get();
		persistence.setUser(u);
		persistence.begin();
		Number count = persistence.newSQL("select count(1) from ADM_Contact where bizId = :bizId")
									.putParameter(Bean.DOCUMENT_ID, contact.getBizId(), false)
									.scalarResult(Number.class);
		return Objects.requireNonNull(count).intValue();
	}

	/**
	 * Does what another request on the conversation does: restores it, changes its bean and caches it.
	 */
	private static void cacheAChange(String webId) {
		AbstractWebContext other = Objects.requireNonNull(StateUtil.getCachedConversation(webId, null));
		((Contact) other.getCurrentBean()).setName(CHANGED_BY_ANOTHER_REQUEST);
		StateUtil.commitAndCacheConversation(other);
	}

	/**
	 * Returns the current bean of the conversation as it is cached now.
	 */
	private static Contact cachedContact(String webId) {
		return (Contact) Objects.requireNonNull(StateUtil.getCachedConversation(webId, null)).getCurrentBean();
	}

	/**
	 * Returns a contact's flag comment as it is stored, read with SQL (contacts are in the shared cache) in a new
	 * persistence (the servlet closed the one it left on the thread).
	 */
	private String storedFlagComment(Contact contact) {
		AbstractPersistence persistence = AbstractPersistence.get();
		persistence.setUser(u);
		persistence.begin();
		return persistence.newSQL("select bizFlagComment from ADM_Contact where bizId = :bizId")
							.putParameter(Bean.DOCUMENT_ID, contact.getBizId(), false)
							.scalarResult(String.class);
	}

	@Test
	void tagAndUntagARowOfTheList() throws Exception {
		Contact contact = saveContact("list-tag");
		String tagId = EXT.getTagManager().create("list-tag-" + System.nanoTime(), true);

		CapturedResponse tagged = service(newRequest(u)
				.withCsrfToken()
				.param("_operationType", Operation.update.toString())
				.param("_dataSource", CONTACTS_DATASOURCE)
				.param("_tagId", tagId)
				.param(Bean.DOCUMENT_ID, contact.getBizId())
				.param(PersistentBean.TAGGED_NAME, "TAG")).doPost();

		assertTrue(tagged.body().contains("\"status\":0"), tagged.body());
		assertTrue(tagged.body().contains("\"" + PersistentBean.TAGGED_NAME + "\":true"), tagged.body());

		CapturedResponse untagged = service(newRequest(u)
				.withCsrfToken()
				.param("_operationType", Operation.update.toString())
				.param("_dataSource", CONTACTS_DATASOURCE)
				.param("_tagId", tagId)
				.param(Bean.DOCUMENT_ID, contact.getBizId())
				.param(PersistentBean.TAGGED_NAME, "UNTAG")).doPost();

		assertTrue(untagged.body().contains("\"status\":0"), untagged.body());
		assertTrue(untagged.body().contains("\"" + PersistentBean.TAGGED_NAME + "\":false"), untagged.body());
	}

	/**
	 * A flag comment is sanitised with the basic policy and kept as the sanitiser's HTML, which the grid shows as markup,
	 * so an entity-encoded tag in it stays text.
	 */
	@Test
	void flagARowOfTheListKeepsTheCommentAsSanitisedHtml() throws Exception {
		Contact contact = saveContact("list-flag");

		CapturedResponse flagged = service(newRequest(u)
				.withCsrfToken()
				.param("_operationType", Operation.update.toString())
				.param("_dataSource", CONTACTS_DATASOURCE)
				.param(Bean.DOCUMENT_ID, contact.getBizId())
				.param(PersistentBean.FLAG_COMMENT_NAME, "Tom & Jerry's <b>flag</b><script>x</script>&lt;img src=x onerror=alert(1)&gt;")).doPost();

		String body = flagged.body();
		assertTrue(body.contains("\"status\":0"), body);
		JsonNode data = new ObjectMapper().readTree(body).path("response").path("data");
		JsonNode row = data.isArray() ? data.path(0) : data;
		assertEquals("Tom &amp; Jerry&#39;s <b>flag</b>&lt;img src&#61;x onerror&#61;alert(1)&gt;",
						row.path(PersistentBean.FLAG_COMMENT_NAME).asText(),
						body);
	}

	@Test
	void aTagWithoutTheSessionsCsrfTokenIsRefusedAndTagsNothing() throws Exception {
		Contact contact = saveContact("list-tag-refused");
		String tagId = EXT.getTagManager().create("list-tag-refused-" + System.nanoTime(), true);

		CapturedResponse refused = service(newRequest(u)
				.param(AbstractWebContext.CSRF_TOKEN_NAME, StateUtil.createToken())
				.param("_operationType", Operation.update.toString())
				.param("_dataSource", CONTACTS_DATASOURCE)
				.param("_tagId", tagId)
				.param(Bean.DOCUMENT_ID, contact.getBizId())
				.param(PersistentBean.TAGGED_NAME, "TAG")).doPost();

		assertEquals(SmartClientListServlet.LOGIN_REQUIRED_MARKER, refused.body());
		AbstractPersistence.get().setUser(u);
		try (AutoClosingIterable<Bean> tagged = EXT.getTagManager().iterate(tagId)) {
			assertFalse(tagged.iterator().hasNext(), "nothing was tagged");
		}
	}

	@Test
	void aTagSentAsAGetIsRefusedEvenWithTheSessionsCsrfToken() throws Exception {
		Contact contact = saveContact("list-tag-get");
		String tagId = EXT.getTagManager().create("list-tag-get-" + System.nanoTime(), true);

		CapturedResponse refused = service(newRequest(u)
				.withCsrfToken()
				.param("_operationType", Operation.update.toString())
				.param("_dataSource", CONTACTS_DATASOURCE)
				.param("_tagId", tagId)
				.param(Bean.DOCUMENT_ID, contact.getBizId())
				.param(PersistentBean.TAGGED_NAME, "TAG")).doGet();

		assertEquals(SmartClientListServlet.LOGIN_REQUIRED_MARKER, refused.body());
		AbstractPersistence.get().setUser(u);
		try (AutoClosingIterable<Bean> tagged = EXT.getTagManager().iterate(tagId)) {
			assertFalse(tagged.iterator().hasNext(), "nothing was tagged");
		}
	}

	@Test
	void tagWithoutATagIdIsAnError() throws Exception {
		CapturedResponse response = service(newRequest(u)
				.withCsrfToken()
				.param("_operationType", Operation.update.toString())
				.param("_dataSource", CONTACTS_DATASOURCE)
				.param(Bean.DOCUMENT_ID, "row-1")
				.param(PersistentBean.TAGGED_NAME, "TAG")).doPost();

		assertUnexpectedError(response.body());
	}

	@Test
	void untagWithoutATagIdIsAnError() throws Exception {
		CapturedResponse response = service(newRequest(u)
				.withCsrfToken()
				.param("_operationType", Operation.update.toString())
				.param("_dataSource", CONTACTS_DATASOURCE)
				.param(Bean.DOCUMENT_ID, "row-1")
				.param(PersistentBean.TAGGED_NAME, "UNTAG")).doPost();

		assertUnexpectedError(response.body());
	}

	/**
	 * Saves a contact to list. The admin menu lists contacts through their default query (qContacts),
	 * which is what gives the test user access to list them.
	 */
	private Contact saveContact(String name) {
		Contact bean = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.CONTACT);
		bean.setName(name + '-' + System.nanoTime());
		return p.save(bean);
	}

	/**
	 * Asserts the request failed unexpectedly, so the response shows the generic message with a support reference.
	 */
	private static void assertUnexpectedError(String body) {
		assertTrue(body.contains("\"status\":-1"), body);
		assertTrue(body.contains(" Reference: "), body);
	}

	/**
	 * A template stored with an entity-encoded tag in it is in an escape="false" column, which the browser shows as
	 * markup, so the column holds the sanitiser's HTML and the tag stays text. The escaped name column holds the plain
	 * text, which the client escapes.
	 */
	@Test
	void fetchKeepsAnEncodedTagAsTextInAnUnescapedColumn() throws Exception {
		String name = "lsan-" + System.nanoTime() + " Tom & Jerry's \"q\" 5 < 6";
		CommunicationTemplate template = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.COMMUNICATION_TEMPLATE);
		template.setName(name);
		template.setTemplate("<p>{body}</p><p>&amp;lt;img src=x onerror=alert(1)&amp;gt;</p>");
		template = p.save(template);

		CapturedResponse response = service(newRequest(u)
				.param("_operationType", Operation.fetch.toString())
				.param("_dataSource", "admin_qCommunicationTemplate")
				.param("_textMatchStyle", SmartClientFilterOperator.substring.toString())
				.param(CommunicationTemplate.namePropertyName, "lsan-")).doGet();

		String body = response.body();
		assertSuccessfulFetch(body);
		JsonNode row = null;
		for (JsonNode candidate : new ObjectMapper().readTree(body).path("response").path("data")) {
			if (template.getBizId().equals(candidate.path(Bean.DOCUMENT_ID).asText())) {
				row = candidate;
			}
		}
		assertNotNull(row, body);
		assertEquals("<p>{body}</p><p>&amp;lt;img src&#61;x onerror&#61;alert(1)&amp;gt;</p>",
						row.path(CommunicationTemplate.templatePropertyName).asText());
		assertEquals(name, row.path(CommunicationTemplate.namePropertyName).asText());
	}

	/**
	 * The message audit log's criteria hold what an auditor searched for, which can look like markup. Its column is not
	 * sanitised and is escaped, so the list sends SmartClient the text exactly as searched for, which its grid field
	 * escapes ({@code escapeHTML}), and PrimeFaces the text escaped: inert in both, and nothing lost.
	 */
	@Test
	void anAuditLogsCriteriaAreSentExactlyAsSearchedForInAnEscapedColumn() throws Exception {
		String criteria = "{\"containing\":\"<img src=x onerror=alert(1)> & <b>\"}";
		MessageAuditLog log = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.MESSAGE_AUDIT_LOG);
		log.setCriteria(criteria);
		log = p.save(log);
		org.skyve.metadata.module.query.MetaDataQueryDefinition query = java.util.Objects.requireNonNull(
				c.getModule(AdminDocument.MESSAGE_AUDIT_LOG.moduleName()).getMetaDataQuery("qMessageAuditLogs"));
		MetaDataQueryProjectedColumn column = null;
		for (org.skyve.metadata.module.query.MetaDataQueryColumn candidate : query.getColumns()) {
			if (MessageAuditLog.criteriaPropertyName.equals(candidate.getBinding())) {
				column = (MetaDataQueryProjectedColumn) candidate;
			}
		}
		assertNotNull(column);
		assertTrue(column.isEscape(), "escaped");
		assertEquals(Sanitisation.none, column.getSanitise(), "not sanitised");

		boolean accessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = false; // the log's access is tested in MessageAuditPrivilegesH2Test
		CapturedResponse response;
		try {
			response = service(newRequest(u)
					.param("_operationType", Operation.fetch.toString())
					.param("_dataSource", "admin_qMessageAuditLogs")).doGet();
		}
		finally {
			UtilImpl.ACCESS_CONTROL = accessControl;
		}
		String body = response.body();
		assertSuccessfulFetch(body);
		JsonNode row = null;
		for (JsonNode candidate : new ObjectMapper().readTree(body).path("response").path("data")) {
			if (log.getBizId().equals(candidate.path(Bean.DOCUMENT_ID).asText())) {
				row = candidate;
			}
		}
		assertNotNull(row, body);
		assertEquals(criteria, row.path(MessageAuditLog.criteriaPropertyName).asText(), "SmartClient: exactly as searched for");

		// the servlet's request ended with the persistence's user
		AbstractPersistence.get().setUser(u);
		ListModel<Bean> model = EXT.newListModel(query);
		model.setStartRow(0);
		model.setEndRow(Integer.MAX_VALUE);
		java.util.Objects.requireNonNull(model.getFilter()).addEquals(Bean.DOCUMENT_ID, log.getBizId());
		List<Bean> primeFaces = java.util.Objects.requireNonNull(model.fetch().getRows());
		OWASP.sanitiseAndEscapeListModelRows(primeFaces, model.getColumns(), true);
		assertEquals(OWASP.escapeHtml(criteria), org.skyve.util.Binder.get(primeFaces.get(0), MessageAuditLog.criteriaPropertyName),
						"PrimeFaces: escaped, so no tag is live");
	}

	private static void assertUnexpectedFetchError(String body) {
		assertUnexpectedError(body);
		assertTrue(body.contains("\"totalRows\":0"), body);
	}

	private AllAttributesPersistent saveUncommittedBean(String textPrefix) {
		AllAttributesPersistent bean = new DataBuilder().fixture(FixtureType.crud)
				.build(TestDocument.ALL_ATTRIBUTES_PERSISTENT);
		bean.setText(textPrefix + '-' + System.nanoTime());
		bean = p.save(bean);
		return bean;
	}

	private String invokeFetch(int startRow,
			int endRow,
			SmartClientFilterOperator operator,
			String[] criteria,
			SortParameter[] sortParameters,
			AggregateFunction summaryType,
			boolean includeExtraSummaryRow,
			SortedMap<String, Object> parameters)
			throws Exception {
		ListModel<Bean> model = EXT.newListModel(m.getDocumentDefaultQuery(c, AllAttributesPersistent.DOCUMENT_NAME));
		StringWriter sink = new StringWriter();
		try (PrintWriter writer = new PrintWriter(sink, true)) {
			Method fetch = SmartClientListServlet.class.getDeclaredMethod("fetch",
					org.skyve.metadata.module.Module.class,
					org.skyve.metadata.model.document.Document.class,
					int.class,
					int.class,
					SmartClientFilterOperator.class,
					String[].class,
					SortParameter[].class,
					AggregateFunction.class,
					boolean.class,
					String.class,
					SortedMap.class,
					AbstractPersistence.class,
					PrintWriter.class,
					ListModel.class);
			fetch.setAccessible(true);
			fetch.invoke(null,
					m,
					aapd,
					Integer.valueOf(startRow),
					Integer.valueOf(endRow),
					operator,
					criteria,
					sortParameters,
					summaryType,
					Boolean.valueOf(includeExtraSummaryRow),
					null,
					parameters,
					p,
					writer,
					model);
		}
		return sink.toString();
	}

	private static void assertSuccessfulFetch(String body) {
		assertTrue(body.contains("\"status\":0"), body);
		assertTrue(body.contains("\"data\":"), body);
		assertTrue(body.contains("\"totalRows\":"), body);
	}

	private static ServletHarness service(RequestBuilder request) throws IOException {
		CapturedResponse response = new CapturedResponse();
		return new ServletHarness(request.build(), response);
	}

	private static RequestBuilder newRequest(User user) {
		return new RequestBuilder(user);
	}

	private static final class ServletHarness {
		private final TestableSmartClientListServlet servlet = new TestableSmartClientListServlet();
		private final HttpServletRequest request;
		private final CapturedResponse response;

		private ServletHarness(HttpServletRequest request, CapturedResponse response) {
			this.request = request;
			this.response = response;
		}

		private CapturedResponse doGet() throws ServletException, IOException {
			when(request.getMethod()).thenReturn("GET");
			servlet.doGet(request, response.response);
			return response;
		}

		private CapturedResponse doPost() throws ServletException, IOException {
			when(request.getMethod()).thenReturn("POST");
			servlet.doPost(request, response.response);
			return response;
		}
	}

	private static final class TestableSmartClientListServlet extends SmartClientListServlet {
		private static final long serialVersionUID = 1L;

		@Override
		public void doGet(HttpServletRequest request, HttpServletResponse response) throws ServletException, IOException {
			super.doGet(request, response);
		}

		@Override
		public void doPost(HttpServletRequest request, HttpServletResponse response) throws ServletException, IOException {
			super.doPost(request, response);
		}
	}

	private static final class RequestBuilder {
		private final Map<String, String[]> parameters = new LinkedHashMap<>();
		private final Map<String, Runnable> readHooks = new HashMap<>();
		// the session keeps its attributes, as a container's does, so its CSRF token stays the same
		private final Map<String, Object> attributes = new HashMap<>();
		private final HttpSession session = mock(HttpSession.class);

		private RequestBuilder(User user) {
			when(session.getId()).thenReturn("smart-client-list-session-" + System.nanoTime());
			attributes.put(WebContext.USER_SESSION_ATTRIBUTE_NAME, user);
			when(session.getAttribute(anyString())).thenAnswer(i -> attributes.get(i.getArgument(0)));
			doAnswer(i -> attributes.put(i.getArgument(0), i.getArgument(1))).when(session).setAttribute(anyString(), any());
			StateUtil.addSession(user.getId(), session);
		}

		private RequestBuilder param(String name, String value) {
			parameters.put(name, new String[] { value });
			return this;
		}

		/**
		 * Sends the session's CSRF token, as the client does with a mutating request.
		 */
		private RequestBuilder withCsrfToken() {
			return param(AbstractWebContext.CSRF_TOKEN_NAME, StateUtil.getSessionToken(session));
		}

		/**
		 * Runs another request's work when the servlet reads a parameter, once: after it has read the conversation and
		 * before it ends, so that the two requests overlap without timing.
		 */
		private RequestBuilder whenRead(String name, Runnable otherRequest) {
			readHooks.put(name, otherRequest);
			return this;
		}

		/**
		 * Caches a conversation in this request's session on a bean, as a previous request leaves it.
		 *
		 * @param conversation	The conversation's persistence, or null for none.
		 * @return	The conversation's web id, which the client sends with the request.
		 */
		private String cacheConversation(Bean bean, AbstractPersistence conversation) {
			HttpServletRequest request = mock(HttpServletRequest.class);
			when(request.getSession(false)).thenReturn(session);
			SmartClientWebContext webContext = new SmartClientWebContext(UUID.randomUUID().toString(), request);
			webContext.setConversation(conversation);
			webContext.setCurrentBean(bean);
			webContext.cacheConversationAndCycleTransaction();
			return webContext.getWebId();
		}

		private HttpServletRequest build() {
			HttpServletRequest request = mock(HttpServletRequest.class);
			when(request.getParameterNames()).thenReturn(parameterNames());
			when(request.getParameterMap()).thenReturn(Collections.unmodifiableMap(parameters));
			when(request.getSession()).thenReturn(session);
			when(request.getSession(false)).thenReturn(session);
			when(request.getUserPrincipal()).thenReturn((Principal) null);
			when(request.getLocale()).thenReturn(java.util.Locale.ENGLISH);
			when(request.getHeader("User-Agent")).thenReturn("Mozilla/5.0");
			// list as the desktop UX/UI, a UX/UI the test user has list access in
			when(request.getAttribute(UserAgent.class.getName() + ".selection")).thenReturn(
					new RequestUxUiSelection(UserAgentType.desktop,
												false,
												UxUi.newSmartClient(UxUi.DESKTOP_NAME, "Cerulean", "omega")));
			for (Map.Entry<String, String[]> entry : parameters.entrySet()) {
				when(request.getParameter(entry.getKey())).thenReturn(entry.getValue()[0]);
				when(request.getParameterValues(entry.getKey())).thenReturn(entry.getValue());
			}
			for (Map.Entry<String, Runnable> hook : readHooks.entrySet()) {
				String name = hook.getKey();
				String value = parameters.get(name)[0];
				Runnable otherRequest = hook.getValue();
				AtomicBoolean ran = new AtomicBoolean();
				when(request.getParameter(name)).thenAnswer(i -> {
					if (! ran.getAndSet(true)) {
						otherRequest.run();
					}
					return value;
				});
			}
			return request;
		}

		private Enumeration<String> parameterNames() {
			return Collections.enumeration(List.copyOf(parameters.keySet()));
		}
	}

	private static final class CapturedResponse {
		private final StringWriter sink = new StringWriter();
		private final HttpServletResponse response = mock(HttpServletResponse.class);

		@SuppressWarnings("resource")
		private CapturedResponse() throws IOException {
			when(response.getWriter()).thenReturn(new PrintWriter(sink, true));
		}

		private String body() {
			return sink.toString();
		}
	}
}
