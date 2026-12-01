package org.skyve.impl.metadata;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import java.io.PrintWriter;
import java.io.StringWriter;
import java.lang.reflect.Field;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.SortedMap;
import java.util.TreeMap;
import java.util.UUID;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.Mockito;
import org.skyve.CORE;
import org.skyve.domain.Bean;
import org.skyve.domain.DynamicBean;
import org.skyve.impl.metadata.module.ModuleImpl;
import org.skyve.impl.metadata.module.query.MetaDataQueryDefinitionImpl;
import org.skyve.impl.metadata.module.query.MetaDataQueryProjectedColumnImpl;
import org.skyve.impl.metadata.view.widget.bound.ParameterImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.snapshot.CompoundFilterOperator;
import org.skyve.impl.snapshot.SmartClientFilterOperator;
import org.skyve.impl.web.faces.actions.GetSelectItemsAction;
import org.skyve.impl.web.service.smartclient.SmartClientListServlet;
import org.skyve.impl.web.service.smartclient.ViewBindings;
import org.skyve.impl.web.service.smartclient.ViewJSONManipulator;
import org.skyve.metadata.SortDirection;
import org.skyve.metadata.model.document.Association.AssociationType;
import org.skyve.metadata.model.document.Collection.CollectionType;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.document.DomainType;
import org.skyve.metadata.model.document.fluent.FluentAssociation;
import org.skyve.metadata.model.document.fluent.FluentCollection;
import org.skyve.metadata.model.document.fluent.FluentDynamic;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.view.model.list.Filter;
import org.skyve.metadata.view.model.list.ListModel;
import org.skyve.metadata.view.model.list.RDBMSDynamicPersistenceListModel;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;
import org.skyve.web.WebContext;

import modules.admin.domain.AdminDocument;
import modules.admin.domain.Contact;

/**
 * Tests that what is read for an inherited relation are rows of the document that it names within the module of the document
 * that declares it: one of admin's contacts. The first module can have another document of its name.
 */
class DocumentHierarchyRowsH2Test extends AbstractDocumentHierarchyH2Test {
	private static final String RELATED = "Contact";
	private static final String QUERY = "qContacts";

	private Contact contact;

	@BeforeEach
	void makeAContact() {
		contact = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.CONTACT);
		contact.setName("related" + UUID.randomUUID());
		contact = CORE.getPersistence().save(contact);
	}

	@Test
	void theItemsToSelectAreRowsOfTheDocumentRelated() {
		withEachOfTheNames(names -> {
			contacts(names, null);

			assertTrue(selectItems().contains(contact));
		});
	}

	@Test
	void theItemsToSelectAreRowsOfTheQueryOfTheRelation() {
		withEachOfTheNames(names -> {
			contacts(names, QUERY);
			if (names == Names.ITS_OWN) { // another query of the name
				query("AllAttributesPersistent");
			}
			else if (names == Names.REFERRED_TO) { // another query of the document related, which is the one used
				query(RELATED);
			}

			assertTrue(selectItems().contains(contact));
		});
	}

	@Test
	void aParameterOfASimpleCriterionIsARowOfTheDocumentRelated() {
		withEachOfTheNames(names -> {
			contacts(names, null);
			ListModel<Bean> model = model();

			SmartClientListServlet.addSimpleFilterCriteriaToQuery(test,
																	bottom,
																	customer,
																	SmartClientFilterOperator.equals,
																	Map.of(":topLink", contact.getBizId()),
																	null,
																	model);

			verify(model).putParameter("topLink", contact);
		});
	}

	@Test
	void aParameterOfAnAdvancedCriterionIsARowOfTheDocumentRelated() {
		withEachOfTheNames(names -> {
			contacts(names, null);
			ListModel<Bean> model = model();

			SmartClientListServlet.addAdvancedFilterCriteriaToQuery(test,
																	bottom,
																	CORE.getUser(),
																	CompoundFilterOperator.and,
																	List.of(Map.of("fieldName", ":topLink", "operator", "equals", "value", contact.getBizId())),
																	null,
																	model);

			verify(model).putParameter("topLink", contact);
		});
	}

	@Test
	void aParameterOfAListIsARowOfTheDocumentRelated() {
		withEachOfTheNames(names -> {
			contacts(names, null);
			ListModel<Bean> model = model();
			ParameterImpl parameter = new ParameterImpl();
			parameter.setName("topLink");
			parameter.setValue(contact.getBizId());

			model.addParameters(bottom, null, List.of(parameter));

			verify(model).putParameter("topLink", contact);
		});
	}

	@Test
	void anAssociationUpdatedInAGridIsToARowOfTheDocumentRelated() {
		withEachOfTheNames(names -> {
			contacts(names, null);
			ListModel<Bean> model = model();
			when(model.getDrivingDocument()).thenReturn(bottom);
			MetaDataQueryProjectedColumnImpl column = new MetaDataQueryProjectedColumnImpl();
			column.setBinding("topLink");
			column.setEditable(true);
			when(model.getColumns()).thenReturn(List.of(column));
			List<Object> updated = new ArrayList<>();
			doAnswer(invocation -> {
				SortedMap<String, Object> properties = invocation.getArgument(1);
				updated.add(properties.get("topLink"));
				return null;
			}).when(model).update(anyString(), any());
			SortedMap<String, Object> properties = new TreeMap<>(Map.of("topLink", contact.getBizId(), Bean.DOCUMENT_ID, "1"));

			Method update = SmartClientListServlet.class.getDeclaredMethod("update",
																			Module.class,
																			ListModel.class,
																			boolean.class,
																			SortedMap.class,
																			AbstractPersistence.class,
																			PrintWriter.class);
			update.setAccessible(true);
			try {
				update.invoke(null, test, model, Boolean.FALSE, properties, AbstractPersistence.get(), new PrintWriter(new StringWriter()));
			}
			catch (InvocationTargetException e) { // the model updates nothing
				assertInstanceOf(IllegalStateException.class, e.getCause());
			}

			assertEquals(List.of(contact), updated);
		});
	}

	@Test
	void anAssociationAppliedFromAViewIsToARowOfTheDocumentRelated() {
		withEachOfTheNames(names -> {
			contacts(names, null);

			assertEquals("admin.Contact", retrievedWhenApplied("topLink", contact.getBizId()));
		});
	}

	@Test
	void aMemberAppliedFromAViewIsARowOfTheDocumentRelated() {
		withEachOfTheNames(names -> {
			contacts(names, null);

			assertEquals("admin.Contact", retrievedWhenApplied("topLinks", List.of(contact.getBizId())));
		});
	}

	/** A dynamic document's list joins to the table of the document related. */
	@Test
	void aDynamicListJoinsToTheTableOfTheDocumentRelated() {
		withEachOfTheNames(names -> {
			contacts(names, null);
			bottom = repository.putDocument(test, text(document(BOTTOM, "TEST").extendsDocument(MIDDLE).dynamic(new FluentDynamic()), "bottomText").get());
			MetaDataQueryDefinitionImpl query = query(BOTTOM);
			MetaDataQueryProjectedColumnImpl column = new MetaDataQueryProjectedColumnImpl();
			column.setBinding("topLink.name");
			column.setSortOrder(SortDirection.ascending);
			query.getColumns().add(column);

			RDBMSDynamicPersistenceListModel<Bean> model = new RDBMSDynamicPersistenceListModel<>(query);
			model.postConstruct(customer, true);
			model.setStartRow(0);
			model.setEndRow(10);
			assertEquals(0, model.fetch().getTotalRows());

			Field joinedTables = RDBMSDynamicPersistenceListModel.class.getDeclaredField("joinedTables");
			joinedTables.setAccessible(true);
			String sql = joinedTables.get(model).toString();
			assertTrue(sql.contains("ADM_Contact"), sql);
		});
	}

	/** Puts the hierarchy into the repository, with relations at the top to admin's contacts. */
	private void contacts(Names names, String queryName) {
		hierarchy(names);
		repository.putDocument(admin, text(document(TOP, "ADM"), "topText")
				.addAssociation(new FluentAssociation().name("topLink")
														.displayName("Top Link")
														.documentName(RELATED)
														.queryName(queryName)
														.domainType(DomainType.variant)
														.type(AssociationType.aggregation))
				.addCollection(new FluentCollection().name("topLinks")
														.displayName("Top Links")
														.documentName(RELATED)
														.type(CollectionType.aggregation)
														.minCardinality(0)).get());
		know(names, test, RELATED, "admin");
	}

	private MetaDataQueryDefinitionImpl query(String documentName) {
		MetaDataQueryDefinitionImpl result = new MetaDataQueryDefinitionImpl();
		result.setName(QUERY);
		result.setDescription(QUERY);
		result.setDocumentName(documentName);
		result.setOwningModule(test);
		((ModuleImpl) test).putQuery(result);
		return result;
	}

	private static List<Object> selectItems() throws Exception {
		return new GetSelectItemsAction("test", BOTTOM, "topLink", false).callback().stream().map(i -> i.getValue()).toList();
	}

	/** Makes a list model that only keeps what it is given. */
	private static ListModel<Bean> model() {
		ListModel<Bean> result = mock(ListModel.class, Mockito.CALLS_REAL_METHODS);
		Filter filter = mock(Filter.class);
		when(result.getFilter()).thenReturn(filter);
		when(result.newFilter()).thenReturn(filter);
		return result;
	}

	/** Applies a value from a view to a bean of the document at the bottom, and names the document that a row is retrieved of. */
	private String retrievedWhenApplied(String binding, Object value) throws Exception {
		List<Document> retrieved = new ArrayList<>();
		AbstractPersistence persistence = mock(AbstractPersistence.class);
		when(persistence.getUser()).thenReturn(CORE.getUser());
		doAnswer(invocation -> {
			retrieved.add(invocation.getArgument(0));
			throw new IllegalStateException("retrieved");
		}).when(persistence).retrieve(any(Document.class), eq(contact.getBizId()));
		Bean bean = new DynamicBean("test", BOTTOM, new TreeMap<>(Map.of("topLinks", new ArrayList<>())));
		((DynamicBean) bean).putDynamic("topLink", null);
		ViewBindings bindings = new ViewBindings(bottom);
		if (value instanceof String) {
			bindings.putBinding(binding, true, true, null, false, false);
		}
		else {
			bindings.putOrGetChild(binding, admin.getDocument(customer, RELATED));
		}

		ViewJSONManipulator manipulator = mock(ViewJSONManipulator.class, Mockito.CALLS_REAL_METHODS);
		set(manipulator, "customer", customer);
		set(manipulator, "module", test);
		set(manipulator, "document", bottom);
		set(manipulator, "user", CORE.getUser());
		set(manipulator, "bean", bean);
		set(manipulator, "tabCounts", Map.of());
		set(manipulator, "widgetWriters", Set.of());
		Method applyJSON = ViewJSONManipulator.class.getDeclaredMethod("applyJSON",
																		ViewBindings.class,
																		Document.class,
																		Map.class,
																		Bean.class,
																		AbstractPersistence.class,
																		WebContext.class);
		applyJSON.setAccessible(true);
		try {
			applyJSON.invoke(manipulator, bindings, bottom, new TreeMap<>(Map.of(binding, value)), bean, persistence, mock(WebContext.class));
		}
		catch (InvocationTargetException e) {
			if (retrieved.isEmpty()) {
				throw e;
			}
		}
		Document document = retrieved.get(0);
		return document.getOwningModuleName() + '.' + document.getName();
	}

	/** Sets a field of an object's class or one it extends. */
	private static void set(Object object, String fieldName, Object value) throws Exception {
		for (Class<?> type = object.getClass(); type != null; type = type.getSuperclass()) {
			try {
				Field field = type.getDeclaredField(fieldName);
				field.setAccessible(true);
				field.set(object, value);
				return;
			}
			catch (@SuppressWarnings("unused") NoSuchFieldException e) {
				// look in the class it extends
			}
		}
		throw new NoSuchFieldException(fieldName);
	}
}
