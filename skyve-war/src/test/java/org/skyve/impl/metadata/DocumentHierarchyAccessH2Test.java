package org.skyve.impl.metadata;

import static java.lang.Boolean.FALSE;
import static java.lang.Boolean.TRUE;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyBoolean;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;
import static org.skyve.impl.metadata.repository.TestRepository.refer;

import java.lang.reflect.Field;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.List;
import java.util.Objects;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.Mockito;
import org.skyve.CORE;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.generate.ViewRenderer;
import org.skyve.impl.metadata.module.ModuleImpl;
import org.skyve.impl.metadata.module.menu.AbstractDocumentMenuItem;
import org.skyve.impl.metadata.module.menu.EditItem;
import org.skyve.impl.metadata.module.menu.ListItem;
import org.skyve.impl.metadata.module.menu.MenuImpl;
import org.skyve.impl.metadata.module.query.MetaDataQueryDefinitionImpl;
import org.skyve.impl.metadata.module.query.MetaDataQueryProjectedColumnImpl;
import org.skyve.impl.metadata.module.query.MetaDataQueryReferenceImpl;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.repository.view.Actions;
import org.skyve.impl.metadata.repository.view.ViewMetaData;
import org.skyve.impl.metadata.repository.view.access.ViewQueryAggregateUserAccessMetaData;
import org.skyve.impl.metadata.repository.view.access.ViewUserAccessesMetaData;
import org.skyve.impl.metadata.user.DocumentPrivilege;
import org.skyve.impl.metadata.user.RoleImpl;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.metadata.view.component.Component;
import org.skyve.impl.metadata.view.container.form.Form;
import org.skyve.impl.metadata.view.container.form.FormColumn;
import org.skyve.impl.metadata.view.container.form.FormItem;
import org.skyve.impl.metadata.view.container.form.FormRow;
import org.skyve.impl.metadata.view.widget.bound.ZoomIn;
import org.skyve.impl.metadata.view.widget.bound.input.LookupDescription;
import org.skyve.impl.metadata.view.widget.bound.tabular.AbstractDataWidget;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataGrid;
import org.skyve.impl.metadata.view.widget.bound.tabular.ListGrid;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.web.faces.pipeline.FacesViewRenderer;
import org.skyve.impl.web.faces.pipeline.component.ComponentBuilder;
import org.skyve.impl.web.service.MetaDataServlet;
import org.skyve.impl.web.service.smartclient.SmartClientGeneratorServlet;
import org.skyve.impl.web.service.smartclient.SmartClientViewRenderer;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.SerializableMetaData;
import org.skyve.metadata.model.document.Association.AssociationType;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.document.Relation;
import org.skyve.metadata.model.document.fluent.FluentAssociation;
import org.skyve.metadata.model.document.fluent.FluentDocument;
import org.skyve.metadata.model.document.fluent.FluentDynamic;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.Module.DocumentRef;
import org.skyve.metadata.module.query.MetaDataQueryDefinition;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.user.DocumentPermission;
import org.skyve.metadata.user.User;
import org.skyve.metadata.user.UserAccess;
import org.skyve.metadata.view.View;

/**
 * Tests that what a user has access to, may do and reads is of the document that is related, and not of another of its name
 * in the module that the view or the query is in.
 */
class DocumentHierarchyAccessH2Test extends AbstractDocumentHierarchyH2Test {
	private static final String DEEP = "HierarchyDeep";
	private static final String OWN_DEEP = "HierarchyOwnDeep";
	private static final String QUERY = "qHierarchyTarget";
	private static final String UXUI = "desktop";

	private User superUser;

	@BeforeEach
	void keepTheUser() {
		superUser = CORE.getPersistence().getUser();
	}

	@AfterEach
	void restoreTheUser() {
		setUser(superUser);
	}

	/** Sets the persistence's user with the application's repository, as Hibernate has no filters for the hierarchy's documents. */
	private void setUser(User user) {
		ProvidedRepository hierarchies = ProvidedRepositoryFactory.getNullSafe();
		ProvidedRepositoryFactory.set(original);
		try {
			AbstractPersistence.get().setUser(user);
		}
		finally {
			ProvidedRepositoryFactory.set(hierarchies);
		}
	}

	/** The only access is through a menu item to a view with a zoom in over an inherited relation. */
	@Test
	void theZoomInOfAViewGivesAccessToTheDocumentRelated() {
		ZoomIn zoomIn = new ZoomIn();
		zoomIn.setBinding("topLink");
		zoomIn.setDisplayName("Zoom");

		theViewGivesAccessToTheDocumentRelated(zoomIn);
	}

	@Test
	void theGridOfAViewGivesAccessToTheDocumentRelated() {
		DataGrid grid = new DataGrid();
		grid.setBinding("topLinks");

		theViewGivesAccessToTheDocumentRelated(grid);
	}

	@Test
	void theLookupOfAViewGivesAccessToTheDocumentRelated() {
		theViewGivesAccessToTheDocumentRelated(lookup("topLink"));
	}

	/** The component is the related document's view, which gives access to the documents that it zooms in to. */
	@Test
	void theComponentOfAViewGivesTheAccessesOfTheViewOfTheDocumentRelated() {
		withEachOfTheNames(names -> {
			relatedHierarchy(names);
			Component component = new Component();
			component.setBinding("topLink");
			component.setName("edit");
			putView(bottom, component);

			UserImpl user = userWithMenuItem(new EditItem(), BOTTOM);

			assertTrue(user.canAccess(UserAccess.singular("test", BOTTOM)));
			assertTrue(user.canAccess(UserAccess.singular("admin", DEEP)));
			assertFalse(user.canAccess(UserAccess.singular("test", OWN_DEEP)));
			// the list of the lookup in the component, which the importing module can refer to
			String moduleName = (names == Names.REFERRED_TO) ? "test" : "admin";
			String otherModuleName = (names == Names.REFERRED_TO) ? "admin" : "test";
			assertTrue(user.canAccess(UserAccess.documentAggregate(moduleName, DEEP)));
			assertFalse(user.canAccess(UserAccess.documentAggregate(otherModuleName, DEEP)));
			String code = renderWithDocuments();
			assertTrue(code.contains(moduleName + '_' + DEEP + '_'), code);
			assertFalse(code.contains(otherModuleName + '_' + DEEP + '_'), code);
		});
	}

	/** The lookup in the component lists the query of its relation. */
	@Test
	void theComponentOfAViewGivesTheAccessToTheQueryOfARelation() {
		withEachOfTheNames(names -> {
			relatedHierarchy(names);
			query(admin, QUERY, DEEP);
			if (names != Names.UNKNOWN) { // another query of the name, of the other document or of the one related
				query(test, QUERY, DEEP);
			}
			repository.putDocument(admin, text(document(TARGET, "ADM").dynamic(new FluentDynamic()), "targetText")
					.addAssociation(association("deepLink", DEEP).queryName(QUERY)).get());
			putView(admin.getDocument(customer, TARGET), lookup("deepLink"));
			Component component = new Component();
			component.setBinding("topLink");
			component.setName("edit");
			putView(bottom, component);

			UserImpl user = userWithMenuItem(new EditItem(), BOTTOM);

			String moduleName = (names == Names.REFERRED_TO) ? "test" : "admin";
			assertTrue(user.canAccess(UserAccess.queryAggregate(moduleName, QUERY)));
			if (names == Names.REFERRED_TO) { // as it was
				assertFalse(user.canAccess(UserAccess.queryAggregate("admin", QUERY)));
			}
			String code = renderWithDocuments();
			assertTrue(code.contains(moduleName + '_' + QUERY + '_'), code);
		});
	}

	private void theViewGivesAccessToTheDocumentRelated(SerializableMetaData widget) {
		withEachOfTheNames(names -> {
			relatedHierarchy(names);
			putView(bottom, widget);

			UserImpl user = userWithMenuItem(new EditItem(), BOTTOM);

			assertTrue(user.canAccess(UserAccess.singular("test", BOTTOM)));
			assertTrue(user.canAccess(UserAccess.singular("admin", TARGET)));
			assertNoAccessToTheOther(names, user);
			renderWithDocuments();
			// and to what its own view zooms in to
			assertTrue(user.canAccess(UserAccess.singular("admin", DEEP)));
			assertFalse(user.canAccess(UserAccess.singular("test", OWN_DEEP)));
		});
	}

	/** Asserts that a user cannot open the first module's document of the name of the one related, if it has or refers to one. */
	private static void assertNoAccessToTheOther(Names names, UserImpl user) {
		if (names != Names.UNKNOWN) {
			assertFalse(user.canAccess(UserAccess.singular("test", TARGET)));
		}
	}

	/** The list that a lookup shows is what the user has access to, by the module that the lookup is rendered with. */
	@Test
	void aLookupListsTheDocumentRelated() {
		withEachOfTheNames(names -> {
			relatedHierarchy(names);
			putView(bottom, lookup("topLink"));

			UserImpl user = userWithMenuItem(new EditItem(), BOTTOM);

			// the module's own name for the document, if it refers to it
			String moduleName = (names == Names.REFERRED_TO) ? "test" : "admin";
			String otherModuleName = (names == Names.REFERRED_TO) ? "admin" : "test";
			assertTrue(user.canAccess(UserAccess.documentAggregate(moduleName, TARGET)));
			assertFalse(user.canAccess(UserAccess.documentAggregate(otherModuleName, TARGET)));
			String code = renderWithDocuments();
			assertTrue(code.contains(moduleName + '_' + TARGET + '_'), code);
			assertFalse(code.contains(otherModuleName + '_' + TARGET + '_'), code);
			assertEquals(moduleName, lookupModuleName("topLink"));
			assertEquals(moduleName, lookupModuleName("topInverse"));
		});
	}

	/** Names the module of what a lookup in the first module lists, with no customer, as when a view is put as vanilla metadata. */
	private String lookupModuleName(String relationName) {
		Relation relation = (Relation) Objects.requireNonNull(BindUtil.getMetaDataForBinding(null, test, bottom, relationName).getAttribute());
		return BindUtil.getLookupModule(null, test, bottom, relation).getName();
	}

	/** The relation has a query, which is of the module of the document that declares it. */
	@Test
	void aLookupListsTheQueryOfTheRelation() {
		withEachOfTheNames(names -> {
			relatedHierarchy(names);
			query(admin, QUERY, TARGET);
			repository.putDocument(admin, text(document(TOP, "ADM"), "topText").addAssociation(
					association("topLink", TARGET).queryName(QUERY)).get());
			if (names != Names.UNKNOWN) { // another query of the name, of the other document or of the one related
				query(test, QUERY, TARGET);
			}
			putView(bottom, lookup("topLink"));

			UserImpl user = userWithMenuItem(new EditItem(), BOTTOM);

			String moduleName = (names == Names.REFERRED_TO) ? "test" : "admin";
			String otherModuleName = (names == Names.REFERRED_TO) ? "admin" : "test";
			assertTrue(user.canAccess(UserAccess.queryAggregate(moduleName, QUERY)));
			assertFalse(user.canAccess(UserAccess.queryAggregate(otherModuleName, QUERY)));
			String code = renderWithDocuments();
			assertTrue(code.contains(moduleName + '_' + QUERY + '_'), code);
			assertFalse(code.contains(otherModuleName + '_' + QUERY + '_'), code);
			assertEquals(moduleName, lookupModuleName("topLink"));
		});
	}

	/** A module's query of the relation's query's name can be of a document that extends the one related. */
	@Test
	void aLookupListsTheModulesOwnQueryOfADocumentThatExtendsTheOneRelated() {
		makeTheRepository();
		relatedHierarchy(Names.REFERRED_TO);
		query(admin, QUERY, TARGET);
		repository.putDocument(admin, text(document(TOP, "ADM"), "topText").addAssociation(
				association("topLink", TARGET).queryName(QUERY)).get());
		repository.putDocument(test, text(document("HierarchySubTarget", "TEST").extendsDocument(TARGET).dynamic(new FluentDynamic()), "subText").get());
		refer(test, "HierarchySubTarget", null);
		query(test, QUERY, "HierarchySubTarget");
		putView(bottom, lookup("topLink"));

		UserImpl user = userWithMenuItem(new EditItem(), BOTTOM);

		assertTrue(user.canAccess(UserAccess.queryAggregate("test", QUERY)));
		assertFalse(user.canAccess(UserAccess.queryAggregate("admin", QUERY)));
	}

	/** A module's own document of the name of the one related can have a default query, imported say, that lists the one related. */
	@Test
	void aLookupListsTheDefaultQueryOfTheDocumentRelated() {
		withEachOfTheNames(names -> {
			relatedHierarchy(names);
			importQuery();
			DocumentRef ref = test.getDocumentRefs().get(TARGET);
			if (ref != null) {
				ref.setDefaultQueryName(QUERY);
			}
			assertAccessOfLookup((names == Names.UNKNOWN) ? UserAccess.documentAggregate("admin", TARGET) : UserAccess.queryAggregate("test", QUERY));

			admin.getDocumentRefs().get(TARGET).setDefaultQueryName(QUERY);
			assertAccessOfLookup(UserAccess.queryAggregate((names == Names.UNKNOWN) ? "admin" : "test", QUERY));

			// and not one that lists another
			if ((names == Names.ITS_OWN) && (ref != null)) {
				query(test, "qOther", OWN_DEEP);
				ref.setDefaultQueryName("qOther");
				assertAccessOfLookup(UserAccess.queryAggregate("admin", QUERY));
				query(test, "qOwn", TARGET);
				ref.setDefaultQueryName("qOwn");
				assertAccessOfLookup(UserAccess.queryAggregate("admin", QUERY));
			}
		});
	}

	/** Asserts that a lookup, in the view of the document at the bottom and in a component in it, lists this. */
	private void assertAccessOfLookup(UserAccess access) {
		refer(kitchensink, TARGET, "admin");
		putView(kitchensink.getDocument(customer, MIDDLE), lookup("topLink"));
		for (SerializableMetaData widget : new SerializableMetaData[] {lookup("topLink"), component(null, "kitchensink", MIDDLE)}) {
			putView(bottom, widget);
			assertTrue(userWithMenuItem(new EditItem(), BOTTOM).canAccess(access), access.toString());
			String code = renderWithDocuments();
			assertTrue(code.contains('\'' + access.getModuleName() + '_' + (access.isQueryAggregate() ? access.getComponent() : TARGET) + '_'), code);
		}
	}

	/** But not of a document that extends another of the name. */
	@Test
	void aLookupDoesNotListTheModulesOwnQueryOfADocumentThatExtendsAnother() {
		makeTheRepository();
		relatedHierarchy(Names.ITS_OWN);
		relationWithAQuery();
		repository.putDocument(test, text(document("HierarchySubTarget", "TEST").extendsDocument(TARGET).dynamic(new FluentDynamic()), "subText").get());
		refer(test, "HierarchySubTarget", null);
		query(test, QUERY, "HierarchySubTarget");
		putView(bottom, lookup("topLink"));

		UserImpl user = userWithMenuItem(new EditItem(), BOTTOM);

		assertFalse(user.canAccess(UserAccess.queryAggregate("test", QUERY)));
		assertTrue(user.canAccess(UserAccess.queryAggregate("admin", QUERY)));
		String code = renderWithDocuments();
		assertTrue(code.contains("admin_" + QUERY + '_'), code);
	}

	/** A module's own query of the relation's query's name can be of a document of another name, over the same table say. */
	@Test
	void aLookupListsTheModulesOwnQueryOfADocumentOfAnotherName() {
		makeTheRepository();
		relatedHierarchy(Names.REFERRED_TO);
		relationWithAQuery();
		query(test, QUERY, OWN_DEEP);
		putView(bottom, lookup("topLink"));

		UserImpl user = userWithMenuItem(new EditItem(), BOTTOM);

		assertTrue(user.canAccess(UserAccess.queryAggregate("test", QUERY)));
		assertFalse(user.canAccess(UserAccess.queryAggregate("admin", QUERY)));
		String code = render();
		assertTrue(code.contains("test_" + QUERY + '_'), code);
	}

	/** The accesses declared, and not generated, are those of the view's module. */
	@Test
	void aLookupListsTheModulesOwnQueryThatItsViewDeclaresTheAccessTo() {
		makeTheRepository();
		relatedHierarchy(Names.REFERRED_TO);
		relationWithAQuery();
		query(test, QUERY, OWN_DEEP);
		ViewQueryAggregateUserAccessMetaData declared = new ViewQueryAggregateUserAccessMetaData();
		declared.setQueryName(QUERY);
		ViewUserAccessesMetaData accesses = new ViewUserAccessesMetaData();
		accesses.getAccesses().add(declared);
		accesses.setGenerate(false);
		ViewMetaData view = view(bottom, lookup("topLink"));
		view.setAccesses(accesses);
		repository.putView(customer, bottom, view);

		UserImpl user = userWithMenuItem(new EditItem(), BOTTOM);

		assertTrue(user.canAccess(UserAccess.queryAggregate("test", QUERY)));
		assertFalse(user.canAccess(UserAccess.singular("admin", TARGET)));
		String code = render();
		assertTrue(code.contains("test_" + QUERY + '_'), code);
	}

	/** A component's list grid is of the query of the name of the module that the component is used in, which imports it. */
	@Test
	void aComponentsListGridGivesTheAccessToTheQueryOfTheModuleThatItIsUsedIn() {
		withEachOfTheNames(names -> {
			relatedHierarchy(names);
			query(admin, QUERY, DEEP);
			query(test, QUERY, OWN_DEEP);
			ListGrid grid = new ListGrid();
			grid.setQueryName(QUERY);
			grid.setTitle("Grid");
			putView(admin.getDocument(customer, TARGET), grid);
			putView(bottom, component("topLink", null, null));

			onlyTheQueryOfTheModuleIsGiven(userWithMenuItem(new EditItem(), BOTTOM), "test_" + QUERY);
		});
	}

	/** No hierarchy: a document's view uses the view of another module's document. */
	@Test
	void anotherModulesComponentGivesTheAccessToTheQueryOfTheModuleThatItIsUsedIn() {
		makeTheRepository();
		relatedHierarchy(Names.REFERRED_TO);
		query(admin, QUERY, DEEP);
		query(test, QUERY, OWN_DEEP);
		bottom = repository.putDocument(test, text(document("HierarchyPlain", "TEST"), "plainText").get());
		refer(test, "HierarchyPlain", null);
		ListGrid grid = new ListGrid();
		grid.setQueryName(QUERY);
		grid.setTitle("Grid");
		putView(admin.getDocument(customer, TARGET), grid);
		putView(bottom, component(null, "admin", TARGET));

		onlyTheQueryOfTheModuleIsGiven(userWithMenuItem(new EditItem(), "HierarchyPlain"), "test_" + QUERY);
	}

	/** A lookup in a component that names its query is of the query of the module that the component is used in too. */
	@Test
	void aComponentsLookupOfAQueryGivesTheAccessToTheQueryOfTheModuleThatItIsUsedIn() {
		withEachOfTheNames(names -> {
			relatedHierarchy(names);
			query(admin, QUERY, DEEP);
			query(test, QUERY, OWN_DEEP);
			LookupDescription lookup = new LookupDescription();
			lookup.setBinding("deepLink");
			lookup.setDescriptionBinding("bizKey");
			lookup.setQuery(QUERY);
			putView(admin.getDocument(customer, TARGET), form(lookup));
			putView(bottom, component("topLink", null, null));

			onlyTheQueryOfTheModuleIsGiven(userWithMenuItem(new EditItem(), BOTTOM), "test_" + QUERY + '_');
		});
	}

	private void onlyTheQueryOfTheModuleIsGiven(UserImpl user, String dataSource) {
		assertTrue(user.canAccess(UserAccess.queryAggregate("test", QUERY)));
		assertFalse(user.canAccess(UserAccess.queryAggregate("admin", QUERY)));
		String code = render();
		assertTrue(code.contains('\'' + dataSource), code);
		assertFalse(code.contains("admin_" + QUERY), code);
	}

	/** The component is the view of the document in the middle, whose module refers to the document related. */
	@Test
	void aComponentsLookupIsGivenAsItIsRendered() {
		withEachOfTheNames(names -> {
			relatedHierarchy(names);
			refer(kitchensink, TARGET, "admin");
			putView(kitchensink.getDocument(customer, MIDDLE), lookup("topLink"));
			putView(bottom, component(null, "kitchensink", MIDDLE));

			UserImpl user = userWithMenuItem(new EditItem(), BOTTOM);

			String moduleName = (names == Names.REFERRED_TO) ? "test" : "admin";
			for (String name : new String[] {"test", "kitchensink", "admin"}) {
				assertEquals(Boolean.valueOf(name.equals(moduleName)), Boolean.valueOf(user.canAccess(UserAccess.documentAggregate(name, TARGET))), name);
			}
			String code = renderWithDocuments();
			assertTrue(code.contains('\'' + moduleName + '_' + TARGET + '_'), code);
		});
	}

	/** As above, with the relation's query, which the module of the component has one of the name of too. */
	@Test
	void aComponentsLookupOfTheQueryOfTheRelationIsGivenAsItIsRendered() {
		withEachOfTheNames(names -> {
			relatedHierarchy(names);
			refer(kitchensink, TARGET, "admin");
			relationWithAQuery();
			query(kitchensink, QUERY, TARGET);
			if (names != Names.UNKNOWN) { // another query of the name, of the other document or of the one related
				query(test, QUERY, TARGET);
			}
			putView(kitchensink.getDocument(customer, MIDDLE), lookup("topLink"));
			putView(bottom, component(null, "kitchensink", MIDDLE));

			UserImpl user = userWithMenuItem(new EditItem(), BOTTOM);

			String moduleName = (names == Names.REFERRED_TO) ? "test" : "admin";
			for (String name : new String[] {"test", "kitchensink", "admin"}) {
				assertEquals(Boolean.valueOf(name.equals(moduleName)), Boolean.valueOf(user.canAccess(UserAccess.queryAggregate(name, QUERY))), name);
			}
			String code = renderWithDocuments();
			assertTrue(code.contains('\'' + moduleName + '_' + QUERY + '_'), code);
		});
	}

	/** A component in a component is rendered in the module of the view that they are both in. */
	@Test
	void aComponentsComponentsLookupIsGivenAsItIsRendered() {
		withEachOfTheNames(names -> {
			relatedHierarchy(names);
			refer(kitchensink, TARGET, "admin");
			putView(admin.getDocument(customer, TOP), lookup("topLink"));
			putView(kitchensink.getDocument(customer, MIDDLE), component(null, "admin", TOP));
			putView(bottom, component(null, "kitchensink", MIDDLE));

			UserImpl user = userWithMenuItem(new EditItem(), BOTTOM);

			String moduleName = (names == Names.REFERRED_TO) ? "test" : "admin";
			for (String name : new String[] {"test", "kitchensink", "admin"}) {
				assertEquals(Boolean.valueOf(name.equals(moduleName)), Boolean.valueOf(user.canAccess(UserAccess.documentAggregate(name, TARGET))), name);
			}
			String code = renderWithDocuments();
			assertTrue(code.contains('\'' + moduleName + '_' + TARGET + '_'), code);
		});
	}

	/** A document's menu item lists its default query, which can be imported, of another document of the name. */
	@Test
	void aMenuItemOfADocumentWithAnImportedDefaultQueryGivesAccessToTheDocumentOfTheQuery() {
		makeTheRepository();
		relatedHierarchy(Names.ITS_OWN);
		importQuery();
		test.getDocumentRefs().get(TARGET).setDefaultQueryName(QUERY);

		UserImpl user = userWithMenuItem(new ListItem(), TARGET);

		assertTrue(user.canAccess(UserAccess.queryAggregate("test", QUERY)));
		assertTrue(user.canAccess(UserAccess.singular("admin", TARGET)));
		assertFalse(user.canAccess(UserAccess.singular("test", TARGET)));
	}

	/** A model's menu item is of the model's document, and one of a document whose default query is of another of another name is of the document. */
	@Test
	void aMenuItemOfADocumentGivesAccessToTheDocument() {
		makeTheRepository();
		relatedHierarchy(Names.ITS_OWN);
		importQuery();
		test.getDocumentRefs().get(TARGET).setDefaultQueryName(QUERY);
		ListItem item = new ListItem();
		item.setModelName("model");
		assertTrue(userWithMenuItem(item, TARGET).canAccess(UserAccess.singular("test", TARGET)));

		importQuery("qOther", DEEP);
		test.getDocumentRefs().get(TARGET).setDefaultQueryName("qOther");
		assertTrue(userWithMenuItem(new ListItem(), TARGET).canAccess(UserAccess.singular("test", TARGET)));
	}

	/** The JSON clients' data source of a lookup is of its query, as the access is. */
	@Test
	void aJSONLookupListsItsQuery() {
		withEachOfTheNames(names -> {
			relatedHierarchy(names);
			importQuery();
			LookupDescription lookup = new LookupDescription();
			lookup.setBinding("topLink");
			lookup.setDescriptionBinding("bizKey");
			lookup.setQuery(QUERY);
			putView(bottom, form(lookup));
			assertEquals("test_" + QUERY, jsonDataSource());

			putView(bottom, lookup("topLink"));
			assertEquals(((names == Names.REFERRED_TO) ? "test_" : "admin_") + TARGET, jsonDataSource());
		});
	}

	private static String jsonDataSource() throws Exception {
		Method view = MetaDataServlet.class.getDeclaredMethod("view", User.class, String.class, String.class, String.class, boolean.class);
		view.setAccessible(true);
		String json = String.valueOf(view.invoke(null, CORE.getPersistence().getUser(), UXUI, "test", BOTTOM, FALSE));
		Matcher matcher = Pattern.compile("\"dataSource\":\"([^\"]*)\"").matcher(json);
		assertTrue(matcher.find(), json);
		return matcher.group(1);
	}

	/** A lookup is validated against what it lists. */
	@Test
	void aLookupIsValidatedAgainstWhatItLists() {
		withEachOfTheNames(names -> {
			relatedHierarchy(names);
			if (names == Names.ITS_OWN) {
				repository.putDocument(test, text(document(TARGET, "OWN").dynamic(new FluentDynamic()), "ownText").get());
			}
			for (String descriptionBinding : new String[] {"targetText", "ownText"}) {
				LookupDescription lookup = new LookupDescription();
				lookup.setBinding("topLink");
				lookup.setDescriptionBinding(descriptionBinding);
				putView(bottom, form(lookup));
				View view = bottom.getView(UXUI, customer, "edit");

				if ("targetText".equals(descriptionBinding)) {
					repository.validateViewForGenerateDomain(customer, bottom, view, UXUI);
				}
				else {
					assertThrows(MetaDataException.class, () -> repository.validateViewForGenerateDomain(customer, bottom, view, UXUI));
				}
			}
		});
	}

	/** Gives the inherited relation a query, of the module of the document that declares it. */
	private void relationWithAQuery() {
		query(admin, QUERY, TARGET);
		repository.putDocument(admin, text(document(TOP, "ADM"), "topText").addAssociation(
				association("topLink", TARGET).queryName(QUERY)).get());
	}

	private static Component component(String binding, String moduleName, String documentName) {
		Component result = new Component();
		result.setBinding(binding);
		result.setModuleName(moduleName);
		result.setDocumentName(documentName);
		result.setName("edit");
		return result;
	}

	/** What a grid's rows can have done to them is by the privileges of the document related. */
	@Test
	void aGridHasThePrivilegesOfTheDocumentRelated() {
		withEachOfTheNames(names -> {
			relatedHierarchy(names);
			DataGrid grid = new DataGrid();
			grid.setBinding("topLinks");
			putView(bottom, grid);

			setUser(userWithPrivilege("test", TARGET));
			String code = render();
			assertTrue(code.contains("_mod:'admin',_doc:'" + TARGET + '\''), code);
			assertTrue(code.contains("canCreate:false,canUpdate:false,canDelete:false"), code);

			setUser(userWithPrivilege("admin", TARGET));
			code = render();
			assertTrue(code.contains("canCreate:true,canUpdate:true,canDelete:true"), code);
		});
	}

	@Test
	void aPrimeFacesGridHasThePrivilegesOfTheDocumentRelated() {
		withEachOfTheNames(names -> {
			relatedHierarchy(names);
			DataGrid grid = new DataGrid();
			grid.setBinding("topLinks");

			assertEquals(List.of(FALSE, FALSE), primeFacesPrivileges(grid, "test"));
			assertEquals(List.of(TRUE, TRUE), primeFacesPrivileges(grid, "admin"));
		});
	}

	/** Returns whether PrimeFaces renders a grid's New and Remove for a user with privileges on a module's document of the name. */
	private List<Boolean> primeFacesPrivileges(DataGrid grid, String moduleName) throws Exception {
		ComponentBuilder builder = mock(ComponentBuilder.class);
		List<Boolean> result = new ArrayList<>();
		when(builder.addDataGridActionColumn(any(), any(), any(), any(), any(), any(), anyBoolean(), anyBoolean(), anyBoolean())).thenAnswer(i -> {
			result.add(i.getArgument(7));
			result.add(i.getArgument(8));
			throw new IllegalStateException("rendered");
		});
		FacesViewRenderer renderer = renderer(userWithPrivilege(moduleName, TARGET));
		set(renderer, "cb", builder);
		set(renderer, "gridColumnExpression", new StringBuilder());
		set(renderer, "currentTarget", BindUtil.getMetaDataForBinding(customer, test, bottom, "topLinks"));
		Method rendered = FacesViewRenderer.class.getDeclaredMethod("renderedDataWidget", String.class, AbstractDataWidget.class);
		rendered.setAccessible(true);
		assertThrows(InvocationTargetException.class, () -> rendered.invoke(renderer, null, grid));
		return result;
	}

	/** What renders a lookup, in SmartClient or PrimeFaces, is given the query it lists and the privileges of its document. */
	@Test
	void aLookupIsRenderedWithTheQueryAndThePrivilegesOfTheDocumentRelated() {
		withEachOfTheNames(names -> {
			relatedHierarchy(names);

			for (String moduleName : new String[] {"test", "admin"}) {
				FacesViewRenderer renderer = renderer(userWithPrivilege(moduleName, TARGET));
				Method process = ViewRenderer.class.getDeclaredMethod("preProcessLookupWidget", String.class, String.class, String.class, boolean.class);
				process.setAccessible(true);
				process.invoke(renderer, "topLink", null, null, TRUE);

				MetaDataQueryDefinition query = (MetaDataQueryDefinition) get(renderer, "currentLookupQuery");
				assertEquals((names == Names.REFERRED_TO) ? "test" : "admin", query.getOwningModule().getName());
				assertEquals(Boolean.valueOf("admin".equals(moduleName)), get(renderer, "currentLookupCanCreate"));
				assertEquals(Boolean.valueOf("admin".equals(moduleName)), get(renderer, "currentLookupCanUpdate"));
			}
		});
	}

	/** An imported query's document is of the module that it is imported from. */
	@Test
	void aLookupOfAnImportedQueryHasThePrivilegesOfTheDocumentOfTheQuery() {
		withEachOfTheNames(names -> {
			relatedHierarchy(names);
			importQuery();

			for (String moduleName : new String[] {"test", "admin"}) {
				UserImpl user = userWithPrivilege(moduleName, TARGET);
				FacesViewRenderer renderer = renderer(user);
				Method process = ViewRenderer.class.getDeclaredMethod("preProcessLookupWidget", String.class, String.class, String.class, boolean.class);
				process.setAccessible(true);
				process.invoke(renderer, "topLink", QUERY, null, TRUE);
				assertEquals(Boolean.valueOf("admin".equals(moduleName)), get(renderer, "currentLookupCanCreate"));

				LookupDescription lookup = new LookupDescription();
				lookup.setBinding("topLink");
				lookup.setDescriptionBinding("bizKey");
				lookup.setQuery(QUERY);
				setUser(user);
				putView(bottom, form(lookup));
				String code = render();
				assertTrue(code.contains("canCreate:" + "admin".equals(moduleName) + ",canUpdate:" + "admin".equals(moduleName)), code);
			}
		});
	}

	/** The filter of a list's column that is an association lists the document related. */
	@Test
	void aColumnListsTheDocumentRelated() {
		withEachOfTheNames(names -> {
			relatedHierarchy(names);
			MetaDataQueryProjectedColumnImpl column = new MetaDataQueryProjectedColumnImpl();
			column.setBinding("topLink");

			String dataSource = Objects.requireNonNull(SmartClientViewRenderer.getQueryColumn(null, customer, test, bottom, column, false, UXUI)
																				.getLookup()).getOptionDataSource();

			assertEquals(((names == Names.REFERRED_TO) ? "test" : "admin") + "_HierarchyTarget_HierarchyBottom_topLink", dataSource);
		});
	}

	/** Makes a renderer of the document at the bottom that renders nothing. */
	private FacesViewRenderer renderer(User user) throws Exception {
		FacesViewRenderer result = mock(FacesViewRenderer.class, Mockito.CALLS_REAL_METHODS);
		set(result, "user", user);
		set(result, "customer", customer);
		set(result, "module", test);
		set(result, "document", bottom);
		return result;
	}

	private static Field field(Object object, String name) throws NoSuchFieldException {
		for (Class<?> type = object.getClass(); type != null; type = type.getSuperclass()) {
			for (Field field : type.getDeclaredFields()) {
				if (field.getName().equals(name)) {
					field.setAccessible(true);
					return field;
				}
			}
		}
		throw new NoSuchFieldException(name);
	}

	private static void set(Object object, String name, Object value) throws Exception {
		field(object, name).set(object, value);
	}

	private static Object get(Object object, String name) throws Exception {
		return field(object, name).get(object);
	}

	/** A module imports another's query, of a document that it has another of the name of. */
	@Test
	void aMenuItemOfAnImportedQueryGivesAccessToTheDocumentOfTheQuery() {
		withEachOfTheNames(names -> {
			relatedHierarchy(names);
			importQuery();
			ListItem item = new ListItem();
			item.setQueryName(QUERY);

			UserImpl user = userWithMenuItem(item, null);

			assertTrue(user.canAccess(UserAccess.queryAggregate("test", QUERY)));
			assertTrue(user.canAccess(UserAccess.singular("admin", TARGET)));
			assertNoAccessToTheOther(names, user);
			assertTrue(user.canAccess(UserAccess.singular("admin", DEEP)));
			assertFalse(user.canAccess(UserAccess.singular("test", OWN_DEEP)));
		});
	}

	/** Puts the hierarchy into the repository, with a relation of each kind to a document that has one to another. */
	private void relatedHierarchy(Names names) {
		hierarchy(names);
		repository.putDocument(admin, text(document(DEEP, "ADM").dynamic(new FluentDynamic()), "deepText").get());
		refer(admin, DEEP, null);
		repository.putDocument(admin, target("ADM", DEEP).get());
		repository.putDocument(admin, relations(text(document(TOP, "ADM"), "topText"), TARGET).get());
		repository.putDocument(test, text(document(OWN_DEEP, "TEST").dynamic(new FluentDynamic()), "deepText").get());
		refer(test, OWN_DEEP, null);
		know(names, test, DEEP, "admin");
		if (names == Names.ITS_OWN) {
			repository.putDocument(test, target("OWN", OWN_DEEP).get());
		}
		for (Document document : new Document[] {admin.getDocument(customer, TARGET), test.getDocument(customer, OWN_DEEP)}) {
			putView(document, lookup((document.getAttribute("deepLink") == null) ? null : "deepLink"));
		}
		if (names == Names.ITS_OWN) {
			putView(test.getDocument(customer, TARGET), lookup("deepLink"));
		}
	}

	private static FluentDocument target(String tablePrefix, String deepDocumentName) {
		return text(document(TARGET, tablePrefix).dynamic(new FluentDynamic()), "targetText").addAssociation(association("deepLink", deepDocumentName));
	}

	private static FluentAssociation association(String name, String documentName) {
		return new FluentAssociation().name(name).displayName(name).documentName(documentName).type(AssociationType.aggregation);
	}

	private static MetaDataQueryDefinitionImpl query(Module module, String name, String documentName) {
		MetaDataQueryDefinitionImpl result = new MetaDataQueryDefinitionImpl();
		result.setName(name);
		result.setDescription(name);
		result.setDocumentName(documentName);
		result.setOwningModule(module);
		((ModuleImpl) module).putQuery(result);
		return result;
	}

	/** Imports a query of the document related into the test module. */
	private void importQuery() {
		importQuery(QUERY, TARGET);
	}

	private void importQuery(String name, String documentName) {
		query(admin, name, documentName);
		MetaDataQueryReferenceImpl reference = new MetaDataQueryReferenceImpl(name, "admin", name);
		reference.setOwningModule(test);
		((ModuleImpl) test).putQuery(reference);
	}

	private static Form lookup(String binding) {
		if (binding == null) {
			return form(null);
		}
		LookupDescription lookup = new LookupDescription();
		lookup.setBinding(binding);
		lookup.setDescriptionBinding("bizKey");
		return form(lookup);
	}

	private static Form form(LookupDescription lookup) {
		Form result = new Form();
		result.getColumns().add(new FormColumn());
		if (lookup != null) {
			FormItem item = new FormItem();
			item.setWidget(lookup);
			FormRow row = new FormRow();
			row.getItems().add(item);
			result.getRows().add(row);
		}
		return result;
	}

	/** Puts an edit view of widgets into the repository. */
	private void putView(Document document, SerializableMetaData... widgets) {
		repository.putView(customer, document, view(document, widgets));
	}

	private static ViewMetaData view(Document document, SerializableMetaData... widgets) {
		ViewMetaData result = new ViewMetaData();
		result.setName("edit");
		result.setTitle(document.getName());
		result.getContained().addAll(List.of(widgets));
		result.setActions(new Actions());
		return result;
	}

	/** Makes a user with no role whose only menu item is this one, of the test module. */
	private UserImpl userWithMenuItem(AbstractDocumentMenuItem item, String documentName) {
		UserImpl result = user();
		item.setName("Item");
		item.setDocumentName(documentName);
		MenuImpl menu = new MenuImpl();
		menu.getItems().add(item);
		result.putModuleMenu(test, menu);
		return result;
	}

	private UserImpl userWithPrivilege(String moduleName, String documentName) {
		UserImpl result = user();
		result.addRole(roleWithPrivilege(moduleName, documentName));
		return result;
	}

	private RoleImpl roleWithPrivilege(String moduleName, String documentName) {
		DocumentPrivilege privilege = new DocumentPrivilege();
		privilege.setName(documentName);
		privilege.setPermission(DocumentPermission.CRUDC);
		RoleImpl result = new RoleImpl();
		result.setName("Hierarchy " + moduleName);
		result.setOwningModule(customer.getModule(moduleName));
		result.getPrivileges().add(privilege);
		return result;
	}

	private static UserImpl user() {
		UserImpl result = new UserImpl();
		result.setCustomerName(CUSTOMER);
		result.setName("fred");
		result.setId("fred");
		return result;
	}

	/** Renders as below, with the documents that can be opened, which are those of the lists unless a query is of another document. */
	private String renderWithDocuments() {
		ViewAccessesH2Test.assertDocumentsAreAsRendered(customer, test, bottom, "edit");
		return render();
	}

	/** Renders the edit view of the document at the bottom for the persistence's user. */
	private String render() {
		SmartClientViewRenderer renderer = SmartClientGeneratorServlet.newRenderer(CORE.getPersistence().getUser(),
																					test,
																					bottom,
																					bottom.getView(UXUI, customer, "edit"),
																					UXUI,
																					false);
		renderer.visit();
		// and every view gives the accesses to the lists that it is rendered with
		ViewAccessesH2Test.assertListsAreAsRendered(customer, test, bottom, "edit");
		return renderer.getCode().toString();
	}
}
