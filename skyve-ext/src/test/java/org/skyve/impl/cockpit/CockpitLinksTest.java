package org.skyve.impl.cockpit;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import java.util.Objects;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.cockpit.InboxLink;
import org.skyve.domain.messages.NoResultsException;
import org.skyve.impl.cockpit.CockpitLinks.Access;
import org.skyve.impl.cockpit.CockpitLinks.Checked;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.query.MetaDataQueryDefinition;
import org.skyve.metadata.user.User;
import org.skyve.metadata.user.UserAccess;

/**
 * Tests {@link CockpitLinks} against a user and metadata it is told: where each kind of link opens, which of a
 * document's list's two ways its href names, that a target is checked once, and what is asked of the user. There is no
 * request, persistence or database here.
 */
class CockpitLinksTest {
	private static final String UXUI = "external";
	private static final UserAccess RECORD = UserAccess.singular("time", "Timesheet");
	private static final UserAccess QUERY = UserAccess.queryAggregate("time", "qTimesheets");
	private static final UserAccess DOCUMENT = UserAccess.documentAggregate("time", "Timesheet");
	private static final InboxLink LIST = InboxLink.list("time", "Timesheet");

	private final User user = mock(User.class);
	private final Customer customer = mock(Customer.class);
	private final Module module = mock(Module.class);
	private final Module flows = mock(Module.class);
	private final Document timesheet = mock(Document.class);
	private final CockpitLinks links = new CockpitLinks(user, UXUI);

	/**
	 * Makes a module time with a document Timesheet, whose default query is the declared qTimesheets, and a user with
	 * permission on it and no access.
	 */
	@BeforeEach
	void makeMetadata() {
		when(user.getCustomer()).thenReturn(customer);
		when(customer.getModule(anyString())).thenThrow(new NoResultsException());
		doReturn(module).when(customer).getModule("time");
		when(module.getName()).thenReturn("time");
		when(timesheet.getOwningModuleName()).thenReturn("time");
		when(timesheet.getName()).thenReturn("Timesheet");
		// a module that only references Timesheet
		doReturn(flows).when(customer).getModule("flows");
		when(flows.getName()).thenReturn("flows");
		when(flows.getDocument(customer, "Timesheet")).thenReturn(timesheet);
		when(module.getDocument(any(), anyString())).thenThrow(new MetaDataException("no such document"));
		doReturn(timesheet).when(module).getDocument(customer, "Timesheet");
		MetaDataQueryDefinition query = query("qTimesheets");
		when(module.getMetaDataQuery("qTimesheets")).thenReturn(query);
		when(module.getDocumentDefaultQuery(customer, "Timesheet")).thenReturn(query);
		when(Boolean.valueOf(user.canAccessDocument(timesheet))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(user.canReadDocument(timesheet))).thenReturn(Boolean.TRUE);
	}

	@Test
	void aRecordOpensHereElsewhereOrNowhereByTheAccessThatItsPageChecks() {
		assertEquals(Access.NOWHERE, access(InboxLink.edit("time", "Timesheet", "t1")));
		give(RECORD);
		assertEquals(Access.ELSEWHERE, access(InboxLink.edit("time", "Timesheet", "t1")));
		give(RECORD, UXUI);
		assertEquals(Access.HERE, access(InboxLink.edit("time", "Timesheet", "t1")));
	}

	@Test
	void aRecordOfADocumentTheUserHasNoPermissionOnOpensNowhereThoughTheUserHasTheAccess() {
		give(RECORD, UXUI);
		when(Boolean.valueOf(user.canAccessDocument(timesheet))).thenReturn(Boolean.FALSE);

		assertEquals(Access.NOWHERE, access(InboxLink.edit("time", "Timesheet", "t1")));
	}

	/**
	 * The accesses that menus and views work out are of the owning module; a role or a view can declare the other's.
	 */
	@Test
	void aRecordThatItsModuleOnlyReferencesOpensByTheModuleThatOwnsItsDocument() {
		InboxLink link = InboxLink.edit("flows", "Timesheet", "t1");
		String href = "?a=e&m=time&d=Timesheet&i=t1";
		assertEquals(new Checked(Access.NOWHERE, "time", null, href), check(link));
		give(RECORD);
		assertEquals(new Checked(Access.ELSEWHERE, "time", null, href), check(link));
		assertEquals(new Checked(Access.ELSEWHERE, "time", null, "?a=e&m=time&d=Timesheet&i="), new CockpitLinks(user, UXUI).records("flows", "Timesheet"));
		give(RECORD, UXUI);
		assertEquals(new Checked(Access.HERE, "time", null, href), check(link));
		assertEquals(check(InboxLink.edit("time", "Timesheet", "t1")), check(link), "as the owning module's link");
	}

	@Test
	void aRecordOpensByTheModuleTheLinkNamesWhereOnlyAnAccessDeclaredThereOpensIt() {
		InboxLink link = InboxLink.edit("flows", "Timesheet", "t1");
		UserAccess declared = UserAccess.singular("flows", "Timesheet");
		give(declared);
		assertEquals(new Checked(Access.ELSEWHERE, "flows", null, "?a=e&m=flows&d=Timesheet&i=t1"), check(link));
		give(RECORD);
		assertEquals(new Checked(Access.ELSEWHERE, "time", null, "?a=e&m=time&d=Timesheet&i=t1"), check(link), "the owner on a tie");
		give(declared, UXUI);
		assertEquals(new Checked(Access.HERE, "flows", null, "?a=e&m=flows&d=Timesheet&i=t1"), check(link));

		when(Boolean.valueOf(user.canAccessDocument(timesheet))).thenReturn(Boolean.FALSE);
		assertEquals(Access.NOWHERE, access(link));
	}

	/**
	 * A list is the list of the module that the link names, whose default query it is.
	 */
	@Test
	void aListThatItsModuleOnlyReferencesTheDocumentOfOpensByTheModuleItNames() {
		MetaDataQueryDefinition made = query("Timesheet");
		when(flows.getDocumentDefaultQuery(customer, "Timesheet")).thenReturn(made);
		give(UserAccess.documentAggregate("flows", "Timesheet"), UXUI);

		assertEquals(new Checked(Access.HERE, "flows", "Timesheet", "?a=l&m=flows&q=Timesheet"), check(InboxLink.list("flows", "Timesheet")));
	}

	@Test
	void aQuerysListOpensByTheQuerysAccessAndReadOfItsDrivingDocument() {
		InboxLink link = InboxLink.query("time", "qTimesheets");
		assertEquals(Access.NOWHERE, access(link));
		give(QUERY);
		assertEquals(new Checked(Access.ELSEWHERE, "time", null, "?a=l&m=time&q=qTimesheets"), check(link));
		give(QUERY, UXUI);
		assertEquals(new Checked(Access.HERE, "time", null, "?a=l&m=time&q=qTimesheets"), check(link));

		when(Boolean.valueOf(user.canReadDocument(timesheet))).thenReturn(Boolean.FALSE);
		assertEquals(Access.NOWHERE, access(link));
	}

	@Test
	void aDocumentsListOpensByItsDefaultQueryWhereAMenuItemOfTheDocumentDoes() {
		give(QUERY, UXUI);
		assertEquals(new Checked(Access.HERE, "time", "qTimesheets", "?a=l&m=time&q=qTimesheets"), check(LIST));
		verify(user, never()).canAccess(DOCUMENT);
	}

	@Test
	void aDocumentsListOpensByTheQueryThatOpensInTheBestPlace() {
		// the query elsewhere, the document nowhere
		give(QUERY);
		assertEquals(new Checked(Access.ELSEWHERE, "time", "qTimesheets", "?a=l&m=time&q=qTimesheets"), check(LIST));
		// both elsewhere: the query
		give(DOCUMENT);
		assertEquals(new Checked(Access.ELSEWHERE, "time", "qTimesheets", "?a=l&m=time&q=qTimesheets"), check(LIST));
		// the query elsewhere, the document here
		give(DOCUMENT, UXUI);
		assertEquals(new Checked(Access.HERE, "time", "qTimesheets", "?a=l&m=time&q=Timesheet"), check(LIST));
		// both here: the query
		give(QUERY, UXUI);
		assertEquals(new Checked(Access.HERE, "time", "qTimesheets", "?a=l&m=time&q=qTimesheets"), check(LIST));
	}

	@Test
	void aDocumentsListOpensByTheDocumentWhenTheUserHasThatAccessAlone() {
		give(DOCUMENT);
		assertEquals(new Checked(Access.ELSEWHERE, "time", "qTimesheets", "?a=l&m=time&q=Timesheet"), check(LIST));
	}

	@Test
	void aDocumentsListOfWhichTheUserCannotReadTheDocumentOpensNowhere() {
		give(QUERY, UXUI);
		give(DOCUMENT, UXUI);
		when(Boolean.valueOf(user.canReadDocument(timesheet))).thenReturn(Boolean.FALSE);

		assertEquals(Access.NOWHERE, access(LIST));
	}

	@Test
	void aDocumentWithNoDeclaredDefaultQueryListsByTheDocumentsOwnAccess() {
		MetaDataQueryDefinition made = query("Timesheet");
		when(module.getDocumentDefaultQuery(customer, "Timesheet")).thenReturn(made);
		give(DOCUMENT, UXUI);

		assertEquals(new Checked(Access.HERE, "time", "Timesheet", "?a=l&m=time&q=Timesheet"), check(LIST));
		verify(user, never()).canAccess(UserAccess.queryAggregate("time", "Timesheet"));
	}

	/**
	 * The router opens q=Timesheet as the module's query Timesheet when it has one, so that query's access is checked.
	 */
	@Test
	void aQueryNamedLikeTheDocumentIsCheckedAsTheRouterOpensIt() {
		Document other = mock(Document.class);
		MetaDataQueryDefinition named = mock(MetaDataQueryDefinition.class);
		when(named.getDocumentModule(customer)).thenReturn(module);
		when(named.getDocumentName()).thenReturn("Other");
		doReturn(other).when(module).getDocument(customer, "Other");
		when(module.getMetaDataQuery("Timesheet")).thenReturn(named);
		give(DOCUMENT, UXUI);
		give(UserAccess.queryAggregate("time", "Timesheet"), UXUI);
		assertEquals(Access.NOWHERE, access(LIST), "the query's driving document cannot be read");

		when(Boolean.valueOf(user.canReadDocument(other))).thenReturn(Boolean.TRUE);
		assertEquals(new Checked(Access.HERE, "time", "qTimesheets", "?a=l&m=time&q=Timesheet"), check(LIST));
	}

	/**
	 * With no default query declared, the query made for the document has its name, and the router opens the module's own.
	 */
	@Test
	void aQueryNamedLikeADocumentWithNoDefaultQueryIsTheOneWhoseDocumentIsRead() {
		Document other = mock(Document.class);
		MetaDataQueryDefinition named = mock(MetaDataQueryDefinition.class);
		when(named.getDocumentModule(customer)).thenReturn(module);
		when(named.getDocumentName()).thenReturn("Other");
		doReturn(other).when(module).getDocument(customer, "Other");
		when(module.getMetaDataQuery("Timesheet")).thenReturn(named);
		MetaDataQueryDefinition made = query("Timesheet");
		when(module.getDocumentDefaultQuery(customer, "Timesheet")).thenReturn(made);
		give(UserAccess.queryAggregate("time", "Timesheet"), UXUI);
		assertEquals(Access.NOWHERE, access(LIST), "Timesheet can be read, and Other cannot");

		when(Boolean.valueOf(user.canReadDocument(other))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(user.canReadDocument(timesheet))).thenReturn(Boolean.FALSE);
		assertEquals(Access.HERE, access(LIST));
	}

	@Test
	void eachTargetIsCheckedOnce() {
		give(RECORD, UXUI);
		for (int i = 0; i < 100; i++) {
			assertEquals(new Checked(Access.HERE, "time", null, "?a=e&m=time&d=Timesheet&i=t" + i),
							links.check(InboxLink.edit("time", "Timesheet", "t" + i)));
			assertEquals(Access.HERE, Objects.requireNonNull(links.records("time", "Timesheet")).access());
			assertEquals(Access.NOWHERE, Objects.requireNonNull(links.check(InboxLink.query("time", "qTimesheets"))).access());
			assertNull(links.check(InboxLink.edit("nosuch", "Timesheet", "t" + i)));
		}

		verify(user, times(1)).canAccess(RECORD);
		verify(user, times(1)).canAccess(RECORD, UXUI);
		verify(user, times(1)).canAccess(QUERY);
		verify(user, never()).canAccess(QUERY, UXUI);
		verify(customer, times(1)).getModule("nosuch");
	}

	@Test
	void linksThatNameTheOwningAndAReferencingModuleAreOneTarget() {
		give(RECORD, UXUI);
		for (int i = 0; i < 10; i++) {
			assertEquals(links.check(InboxLink.edit("time", "Timesheet", "t" + i)), links.check(InboxLink.edit("flows", "Timesheet", "t" + i)));
		}

		verify(user, times(1)).canAccess(RECORD);
		verify(user, times(1)).canAccess(RECORD, UXUI);
		verify(user, never()).canAccess(UserAccess.singular("flows", "Timesheet"));
	}

	@Test
	void withNoUxUiATargetOpensHereWhereverItOpens() {
		CockpitLinks anywhere = new CockpitLinks(user, null);
		give(RECORD);

		assertEquals(Access.HERE, Objects.requireNonNull(anywhere.records("time", "Timesheet")).access());
		assertEquals(Access.NOWHERE, Objects.requireNonNull(anywhere.check(LIST)).access());
		verify(user, never()).canAccess(any(), anyString());
	}

	@Test
	void thereAreNoRecordsOfADocumentTheCustomerHasNot() {
		assertNull(links.records(null, null));
		assertNull(links.records("time", null));
		assertNull(links.records("nosuch", "Timesheet"));
		assertNull(links.records("time", "NoSuch"));
		verify(user, never()).canAccess(any());
	}

	@Test
	@SuppressWarnings("null") // a provider is application code: a link can break its contract and have no module
	void aLinkThatIsNotOneOfTheShapesIsNotValid() {
		assertNull(links.check(null));
		assertNull(links.check(new InboxLink(null, "Timesheet", null, null)));
		assertNull(links.check(new InboxLink("time", null, null, null)));
		assertNull(links.check(new InboxLink("time", null, null, "t1")));
		assertNull(links.check(new InboxLink("time", "Timesheet", "qTimesheets", null)));
		assertNull(links.check(new InboxLink("time", "Timesheet", "qTimesheets", "t1")));
		assertNull(links.check(new InboxLink("time", null, "qTimesheets", "t1")));
		assertNull(links.check(InboxLink.edit("time", "Timesheet", "")));
		assertNull(links.check(InboxLink.edit("time", "Timesheet", "has space")));
		assertNull(links.check(InboxLink.edit("time", "Timesheet", "a".repeat(37))));
	}

	@Test
	void aLinkThatNamesWhatTheCustomerHasNotIsNotValid() {
		assertNull(links.check(InboxLink.edit("nosuch", "Timesheet", "t1")));
		assertNull(links.check(InboxLink.edit("time", "NoSuch", "t1")));
		assertNull(links.check(InboxLink.query("time", "qNoSuch")));
		when(module.getDocumentDefaultQuery(customer, "Timesheet")).thenThrow(new MetaDataException("transient"));
		assertNull(links.check(LIST), "a transient document has no list");
	}

	@Test
	void theCockpitSaysWhetherAUserCanOpenALinkInSomeUxUi() {
		DefaultCockpit cockpit = new DefaultCockpit();
		InboxLink link = InboxLink.edit("time", "Timesheet", "any");

		InboxLink referenced = InboxLink.edit("flows", "Timesheet", "any");
		assertFalse(cockpit.canOpen(user, link), "in none");
		assertFalse(cockpit.canOpen(user, referenced), "in none, by a module that references it");
		give(RECORD);
		assertTrue(cockpit.canOpen(user, referenced), "in some, by a module that references it");
		assertTrue(cockpit.canOpen(user, link), "in some");
		assertFalse(cockpit.canOpen(user, InboxLink.edit("nosuch", "Timesheet", "any")), "not valid");
		verify(user, never()).canAccess(any(), anyString());
	}

	/**
	 * Makes a query of the Timesheet document.
	 */
	private MetaDataQueryDefinition query(String name) {
		MetaDataQueryDefinition result = mock(MetaDataQueryDefinition.class);
		when(result.getName()).thenReturn(name);
		when(result.getDocumentName()).thenReturn("Timesheet");
		when(result.getDocumentModule(customer)).thenReturn(module);
		return result;
	}

	/**
	 * Gives the user an access, in UX/UIs other than those named as well as in those.
	 */
	private void give(UserAccess access, String... uxuis) {
		when(Boolean.valueOf(user.canAccess(access))).thenReturn(Boolean.TRUE);
		for (String uxui : uxuis) {
			when(Boolean.valueOf(user.canAccess(access, uxui))).thenReturn(Boolean.TRUE);
		}
	}

	/**
	 * Checks a valid link afresh.
	 */
	private Checked check(InboxLink link) {
		Checked result = new CockpitLinks(user, UXUI).check(link);
		assertNotNull(result);
		return result;
	}

	private Access access(InboxLink link) {
		return check(link).access();
	}
}
