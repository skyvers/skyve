package org.skyve.impl.metadata;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.skyve.impl.metadata.repository.TestRepository.refer;

import java.lang.reflect.Constructor;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.TreeMap;
import java.util.UUID;

import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.domain.Bean;
import org.skyve.domain.ChildBean;
import org.skyve.domain.DynamicBean;
import org.skyve.domain.DynamicPersistentBean;
import org.skyve.domain.DynamicPersistentChildBean;
import org.skyve.domain.PersistentBean;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.module.query.MetaDataQueryDefinitionImpl;
import org.skyve.impl.metadata.module.query.MetaDataQueryProjectedColumnImpl;
import org.skyve.impl.metadata.repository.view.Actions;
import org.skyve.impl.metadata.repository.view.ViewMetaData;
import org.skyve.impl.metadata.repository.view.actions.CustomAction;
import org.skyve.impl.metadata.view.reference.ActionReference;
import org.skyve.impl.metadata.view.reference.ReferenceProcessor;
import org.skyve.impl.metadata.view.widget.bound.input.CheckMembership;
import org.skyve.impl.metadata.view.widget.bound.input.ListMembership;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataGrid;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataGridBoundColumn;
import org.skyve.impl.persistence.AbstractDocumentQuery;
import org.skyve.impl.persistence.RDBMSDynamicPersistence;
import org.skyve.impl.persistence.hibernate.AbstractHibernatePersistence;
import org.skyve.impl.web.service.smartclient.ViewBindings;
import org.skyve.impl.web.service.smartclient.ViewJSONManipulator;
import org.skyve.metadata.SerializableMetaData;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Persistent.ExtensionStrategy;
import org.skyve.metadata.model.document.Association.AssociationType;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.document.Relation;
import org.skyve.metadata.model.document.fluent.FluentAssociation;
import org.skyve.metadata.model.document.fluent.FluentDocument;
import org.skyve.metadata.model.document.fluent.FluentDynamic;
import org.skyve.metadata.model.document.fluent.FluentParentDocument;
import org.skyve.metadata.model.document.fluent.FluentPersistent;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.User;
import org.skyve.metadata.view.Action;
import org.skyve.metadata.view.View;
import org.skyve.persistence.Persistence;
import org.skyve.web.UserAgentType;

import modules.admin.domain.Contact;
import modules.test.domain.AllAttributesPersistent;

/**
 * Tests that where an inherited relation is stored, how it is read and typed, what is made for it and what is rendered for its
 * rows are of the document that it names within the module of the document that declares it.
 */
class DocumentHierarchyStoreH2Test extends AbstractDocumentHierarchyH2Test {
	private static final String DEEP = "HierarchyDeep";
	private static final String UXUI = "desktop";

	/** A relation to a dynamic document is written to the dynamic relations, and read from them. */
	@Test
	void aRelationToADynamicDocumentIsWrittenAndReadAsOne() {
		withEachOfTheNames(names -> {
			related(names, true, false);
			DynamicPersistentBean target = bean("admin", TARGET);
			persist(admin.getDocument(customer, TARGET), target);
			DynamicPersistentBean bean = bean("test", BOTTOM);
			bean.putDynamic("topLink", target);

			persist(bottom, bean);

			assertEquals(1, relations(bean));
			DynamicPersistentBean read = bean("test", BOTTOM);
			BindUtil.set(read, Bean.DOCUMENT_ID, bean.getBizId());
			read.putDynamic("topLink", null);
			populate(read);
			assertEquals(target.getBizId(), ((Bean) Objects.requireNonNull(read.getDynamic("topLink"))).getBizId());
			assertTrue(BindUtil.isDynamic(customer, test, bottom, topLink()));
		});
	}

	/** A relation to a static document is not, though another of its name is dynamic. */
	@Test
	void aRelationToAStaticDocumentIsNotWrittenAsADynamicOne() {
		withEachOfTheNames(names -> {
			related(names, false, true);
			DynamicPersistentBean bean = bean("test", BOTTOM);
			bean.putDynamic("topLink", bean("admin", TARGET));

			persist(bottom, bean);

			assertEquals(0, relations(bean));
			assertFalse(BindUtil.isDynamic(customer, test, bottom, topLink()));
		});
	}

	/** An element added to an inherited dynamic collection, whose document is a child of the one that declares it, has the bean as its parent. */
	@Test
	void anElementOfAnInheritedCollectionHasTheBeanAsItsParent() {
		withEachOfTheNames(names -> {
			children(names);
			DynamicPersistentBean bean = bean("test", BOTTOM);
			DynamicPersistentChildBean element = child();
			DynamicPersistentChildBean other = child();

			assertTrue(BindUtil.addElementToCollection(bean, "topLinks", element));
			BindUtil.addElementToCollection(bean, "topLinks", 0, other);

			assertSame(bean, element.getParent());
			assertSame(bean, other.getParent());
			assertTrue(BindUtil.removeElementFromCollection(bean, "topLinks", element));
			assertSame(other, BindUtil.removeElementFromCollection(bean, "topLinks", 0));
			assertNull(element.getParent());
			assertNull(other.getParent());
		});
	}

	/** An element of an inherited dynamic collection that is read has the bean read as its parent. */
	@Test
	void anElementOfAnInheritedCollectionReadHasTheBeanAsItsParent() {
		withEachOfTheNames(names -> {
			children(names);
			Document target = admin.getDocument(customer, TARGET);
			DynamicPersistentChildBean element = target.newInstance(CORE.getUser());
			persist(target, element);
			DynamicPersistentBean bean = bean("test", BOTTOM);
			@SuppressWarnings("unchecked")
			List<Bean> elements = (List<Bean>) Objects.requireNonNull(bean.getDynamic("topLinks"));
			elements.add(element);
			persist(bottom, bean);

			DynamicPersistentBean read = bean("test", BOTTOM);
			BindUtil.set(read, Bean.DOCUMENT_ID, bean.getBizId());
			populate(read);

			@SuppressWarnings("unchecked")
			List<Bean> readElements = (List<Bean>) Objects.requireNonNull(read.getDynamic("topLinks"));
			assertEquals(1, readElements.size());
			assertSame(read, ((ChildBean<?>) readElements.get(0)).getParent());
		});
	}

	/** The type of a dynamic bean's inherited relation that is null is the bean class of the document related. */
	@Test
	void theTypeOfANullInheritedRelationIsOfTheDocumentRelated() {
		withEachOfTheNames(names -> {
			children(names);
			DynamicPersistentBean bean = bean("test", BOTTOM);

			assertEquals(DynamicPersistentChildBean.class, BindUtil.getPropertyType(bean, "topLink"));
		});
	}

	/** A bean made to navigate an inherited relation is of the document related. */
	@Test
	void aBeanMadeForARelationIsOfTheDocumentRelated() {
		withEachOfTheNames(names -> {
			related(names, true, true);

			for (String binding : new String[] {"topLink", "topLink.deepLink"}) {
				DynamicBean bean = new DynamicBean("test", BOTTOM, new TreeMap<>(Map.of("topLinks", new ArrayList<>())));
				bean.putDynamic("topLink", null);
				Bean made = (Bean) Objects.requireNonNull(BindUtil.instantiateAndGet(CORE.getUser(), test, bottom, bean, binding));
				assertEquals("admin", made.getBizModule(), binding);
				assertEquals(binding.endsWith("deepLink") ? DEEP : TARGET, made.getBizDocument(), binding);
			}
		});
	}

	/** A list joins to what an inherited relation is to, if it can be joined to. */
	@Test
	void aListJoinsToTheDocumentRelated() {
		withEachOfTheNames(names -> {
			related(names, true, true);
			String contact = Contact.DOCUMENT_NAME;
			repository.putDocument(admin, relations(text(document(TOP, "ADM"), "topText"), contact).get());
			test.getDocumentRefs().remove(contact);
			know(names, test, contact, "admin");
			if (names == Names.ITS_OWN) {
				repository.putDocument(test, related(contact, "OWN", true).get());
			}
			String joined = query("topLink").toQueryString();
			assertTrue(joined.contains("LEFT OUTER JOIN"), joined);

			makeTheRepository();
			related(names, true, false);
			for (String binding : new String[] {"topLink", "topLink.deepLink"}) {
				String query = query(binding).toQueryString();
				assertFalse(query.contains("LEFT OUTER JOIN"), query);
			}
		});
	}

	/** An inherited embedded association is nulled on load when the document that it is to has no value in it, and kept when it has. */
	@Test
	void anInheritedEmbeddedAssociationIsNulledOnLoadByTheDocumentRelated() {
		withEachOfTheNames(names -> {
			hierarchy(names);
			repository.putDocument(admin, text(document(TOP, "ADM"), "topText").addAssociation(new FluentAssociation().name("topEmbedded")
																														.displayName("Top Embedded")
																														.documentName(TARGET)
																														.type(AssociationType.embedded)).get());
			AbstractHibernatePersistence persistence = (AbstractHibernatePersistence) CORE.getPersistence();

			for (String targetText : new String[] {"text", null}) {
				Map<String, Object> embeddedValues = new TreeMap<>();
				embeddedValues.put("targetText", targetText);
				DynamicPersistentBean bean = bean("test", BOTTOM);
				bean.putDynamic("topEmbedded", new DynamicBean("admin", TARGET, embeddedValues));

				persistence.postLoad(bean);

				if (targetText == null) {
					assertNull(bean.getDynamic("topEmbedded"));
				}
				else {
					assertNotNull(bean.getDynamic("topEmbedded"));
				}
			}
		});
	}

	/** A table is backed up with the columns of its associations to the documents related. */
	@Test
	void aTableHasTheColumnsOfItsAssociations() {
		withEachOfTheNames(names -> {
			related(names, false, true);
			assertEquals(Set.of("topLink_id"), associationColumns());

			makeTheRepository();
			related(names, true, false);
			assertEquals(Set.of(), associationColumns());

			// an arc, which has a type
			makeTheRepository();
			related(names, false, false);
			repository.putDocument(admin, text(document(TARGET, "ADM")
					.persistent(new FluentPersistent().strategy(ExtensionStrategy.mapped)), "targetText").get());
			assertEquals(Set.of("topLink_id", "topLink_type"), associationColumns());
		});
	}

	/** A row is inserted and updated by SQL with the type of an inherited arc, which the document related decides. */
	@Test
	void aRowIsWrittenWithTheTypeOfAnInheritedArc() {
		withEachOfTheNames(names -> {
			related(names, false, false);
			repository.putDocument(admin, text(document(TARGET, "ADM")
					.persistent(new FluentPersistent().strategy(ExtensionStrategy.mapped)), "targetText").get());
			createTable(", topLink_type varchar(500)");
			try {
				AbstractHibernatePersistence persistence = (AbstractHibernatePersistence) CORE.getPersistence();
				DynamicPersistentBean bean = bean("test", BOTTOM);
				bean.putDynamic("topLink", bean("admin", TARGET));

				persistence.upsertBeanTuple(bean);
				assertEquals("admin." + TARGET, column(bean, "topLink_type"));

				bean.putDynamic("topLink", null);
				persistence.upsertBeanTuple(bean);
				assertNull(column(bean, "topLink_type"));
			}
			finally {
				sql("drop table TEST_HierarchyBottom");
			}
		});
	}

	/** A row is written by SQL without a type for an inherited association that is no arc, though another document of the name is one. */
	@Test
	void aRowIsWrittenWithoutATypeWhereTheDocumentRelatedIsNoArc() {
		withEachOfTheNames(names -> {
			related(names, false, false);
			if (names == Names.ITS_OWN) {
				repository.putDocument(test, text(document(TARGET, "OWN")
						.persistent(new FluentPersistent().strategy(ExtensionStrategy.mapped)), "ownText").get());
			}
			createTable("");
			try {
				DynamicPersistentBean target = bean("admin", TARGET);
				DynamicPersistentBean bean = bean("test", BOTTOM);
				bean.putDynamic("topLink", target);

				((AbstractHibernatePersistence) CORE.getPersistence()).upsertBeanTuple(bean);

				assertEquals(target.getBizId(), column(bean, "topLink_id"));
			}
			finally {
				sql("drop table TEST_HierarchyBottom");
			}
		});
	}

	/** The action that a row's link is to is of the view of the document related. */
	@Test
	void theActionOfARowIsOfTheViewOfTheDocumentRelated() {
		withEachOfTheNames(names -> {
			related(names, true, true);
			ActionReference reference = new ActionReference();
			reference.setActionName("RelatedAction");

			Action action = ReferenceProcessor.obtainActionForActionReference(reference, customer, test, bottom, "topLinks", UserAgentType.desktop);

			assertNotNull(action);
			reference.setActionName("OwnAction");
			assertNull(ReferenceProcessor.obtainActionForActionReference(reference, customer, test, bottom, "topLinks", UserAgentType.desktop));
		});
	}

	/** The rows of a grid, and the members of a membership, are sent to SmartClient as of the document related. */
	@Test
	void whatIsSentOfARelationIsOfTheDocumentRelated() {
		withEachOfTheNames(names -> {
			related(names, true, true);
			if (names == Names.ITS_OWN) { // which is not locked, as it is not persistent
				FluentDocument own = related(TARGET, "OWN", true);
				own.get().setPersistent(null);
				repository.putDocument(test, own.get());
			}
			DataGrid grid = new DataGrid();
			grid.setBinding("topLinks");
			DataGridBoundColumn column = new DataGridBoundColumn();
			column.setBinding("targetText");
			grid.getColumns().add(column);
			assertOfTheDocumentRelated(grid);
			CheckMembership checks = new CheckMembership();
			checks.setBinding("topLinks");
			assertOfTheDocumentRelated(checks);
			ListMembership membership = new ListMembership();
			membership.setBinding("topLinks");
			assertOfTheDocumentRelated(membership);
		});
	}

	private void assertOfTheDocumentRelated(SerializableMetaData widget) throws Exception {
		ViewMetaData view = view("edit", widget);
		repository.putView(customer, bottom, view);
		Constructor<ViewJSONManipulator> constructor = ViewJSONManipulator.class.getDeclaredConstructor(User.class,
																										Module.class,
																										Document.class,
																										View.class,
																										String.class,
																										Bean.class,
																										int.class,
																										int.class,
																										boolean.class);
		constructor.setAccessible(true);
		DynamicBean bean = new DynamicBean("test", BOTTOM, new TreeMap<>(Map.of("topLinks", new ArrayList<>())));
		ViewJSONManipulator manipulator = constructor.newInstance(CORE.getUser(),
																	test,
																	bottom,
																	bottom.getView(UXUI, customer, "edit"),
																	UXUI,
																	bean,
																	Integer.valueOf(0),
																	Integer.valueOf(0),
																	Boolean.TRUE);
		manipulator.visit();
		Field tree = ViewJSONManipulator.class.getDeclaredField("bindingTree");
		tree.setAccessible(true);
		ViewBindings bindings = ((ViewBindings) tree.get(manipulator)).putOrGetChild("topLinks", null);
		assertTrue(bindings.getBindings().contains(PersistentBean.LOCK_NAME), widget.getClass().getSimpleName());
	}

	/** Puts the hierarchy into the repository, with relations at the top to a document that is dynamic or not, and another of its name that is dynamic or not. */
	private void related(Names names, boolean dynamic, boolean ownDynamic) {
		hierarchy(names);
		repository.putDocument(admin, related(DEEP, "ADM", dynamic).get());
		refer(admin, DEEP, null);
		repository.putDocument(admin, related(TARGET, "ADM", dynamic).addAssociation(association("deepLink", DEEP)).get());
		repository.putDocument(admin, relations(text(document(TOP, "ADM").persistent(new FluentPersistent().strategy(ExtensionStrategy.mapped)), "topText"), TARGET).get());
		repository.putDocument(kitchensink, text(document(MIDDLE, "KIT").extendsDocument(TOP)
				.persistent(new FluentPersistent().strategy(ExtensionStrategy.mapped)), "middleText").get());
		bottom = repository.putDocument(test, text(document(BOTTOM, "TEST").extendsDocument(MIDDLE)
				.persistent(new FluentPersistent().name("TEST_HierarchyBottom")), "bottomText").get());
		repository.putView(customer, admin.getDocument(customer, TARGET), view("edit", "RelatedAction"));
		know(names, test, DEEP, "admin");
		if (names == Names.ITS_OWN) {
			repository.putDocument(test, related(DEEP, "OWN", ownDynamic).get());
			Document own = repository.putDocument(test, related(TARGET, "OWN", ownDynamic).addAssociation(association("deepLink", DEEP)).get());
			repository.putView(customer, own, view("edit", "OwnAction"));
		}
	}

	/** Puts the hierarchy into the repository, with relations at the top to a dynamic document that is a child of the top; another of its name is dynamic and not a child. */
	private void children(Names names) {
		related(names, true, true);
		repository.putDocument(admin, related(TARGET, "ADM", true).parentDocument(new FluentParentDocument().parentDocumentName(TOP)).get());
		((CustomerImpl) customer).determineDependencies(); // as a customer's load does, for the documents put
	}

	/** Makes a new element of the child document. */
	private static DynamicPersistentChildBean child() {
		Map<String, Object> values = new TreeMap<>();
		values.put(Bean.DOCUMENT_ID, UUID.randomUUID().toString());
		values.put(ChildBean.PARENT_NAME, null);
		values.put("targetText", null);
		return new DynamicPersistentChildBean("admin", TARGET, values);
	}

	private static FluentDocument related(String name, String tablePrefix, boolean dynamic) {
		FluentDocument result = text(document(name, tablePrefix), "targetText");
		return dynamic ? result.dynamic(new FluentDynamic()) : result;
	}

	private static FluentAssociation association(String name, String documentName) {
		return new FluentAssociation().name(name).displayName(name).documentName(documentName).type(AssociationType.aggregation);
	}

	private static ViewMetaData view(String name, Object... widgetsOrActionNames) {
		ViewMetaData result = new ViewMetaData();
		result.setName(name);
		result.setTitle(name);
		Actions actions = new Actions();
		for (Object widgetOrActionName : widgetsOrActionNames) {
			if (widgetOrActionName instanceof SerializableMetaData widget) {
				result.getContained().add(widget);
			}
			else {
				CustomAction action = new CustomAction();
				action.setClassName((String) widgetOrActionName);
				action.setDisplayName((String) widgetOrActionName);
				actions.getActions().add(action);
			}
		}
		result.setActions(actions);
		return result;
	}

	private Relation topLink() {
		return (Relation) Objects.requireNonNull(bottom.getPolymorphicAttribute(customer, "topLink"));
	}

	private static DynamicPersistentBean bean(String moduleName, String documentName) {
		Map<String, Object> values = new TreeMap<>();
		for (String name : new String[] {Bean.DOCUMENT_ID,
											Bean.CUSTOMER_NAME,
											Bean.DATA_GROUP_ID,
											Bean.USER_ID,
											PersistentBean.VERSION_NAME,
											PersistentBean.LOCK_NAME,
											PersistentBean.FLAG_COMMENT_NAME,
											PersistentBean.TAGGED_NAME,
											Bean.BIZ_KEY,
											"topLink",
											"topInverse",
											"deepLink",
											"topText",
											"middleText",
											"bottomText",
											"targetText"}) {
			values.put(name, null);
		}
		values.put(Bean.DOCUMENT_ID, UUID.randomUUID().toString());
		values.put("topLinks", new ArrayList<>());
		values.put("topInverses", new ArrayList<>());
		DynamicPersistentBean result = new DynamicPersistentBean(moduleName, documentName, values);
		result.setBizCustomer(CUSTOMER);
		result.setBizUserId("fred");
		return result;
	}

	@SuppressWarnings("resource")
	private static RDBMSDynamicPersistence persistence() {
		RDBMSDynamicPersistence result = new RDBMSDynamicPersistence();
		result.postConstruct(CORE.getPersistence());
		return result;
	}

	/** Persists the dynamic part of a bean only. */
	@SuppressWarnings("resource")
	private void persist(Document document, PersistentBean bean) throws Exception {
		RDBMSDynamicPersistence persistence = persistence();
		invoke(persistence, "populatePersistentIdentifiersIfNecessary", new Class<?>[] {Customer.class}, customer);
		invoke(persistence, "persistOne", new Class<?>[] {Customer.class, Document.class, PersistentBean.class}, customer, document, bean);
	}

	@SuppressWarnings("resource")
	private static void populate(PersistentBean bean) {
		persistence().populate(bean);
	}

	private static void invoke(Object object, String name, Class<?>[] types, Object... arguments) throws Exception {
		Method method = object.getClass().getDeclaredMethod(name, types);
		method.setAccessible(true);
		method.invoke(object, arguments);
	}

	private static int relations(Bean bean) {
		return CORE.getPersistence().newSQL("select bizId from ADM_DynamicRelation where parent_id = :id")
									.putParameter("id", bean.getBizId(), false)
									.scalarResults(String.class)
									.size();
	}

	/** Creates the table of the document at the bottom, with the columns of its own and its mapped bases' attributes, and the type column given, if any. */
	private static void createTable(String typeColumn) {
		sql("create table TEST_HierarchyBottom (bizId varchar(36) primary key, bizVersion integer, bizLock varchar(271), " +
				"bizKey varchar(1024), bizFlagComment varchar(1024), bizCustomer varchar(50), bizDataGroupId varchar(36), " +
				"bizUserId varchar(36), topLink_id varchar(36)" + typeColumn + ", topText varchar(10), " +
				"middleText varchar(10), bottomText varchar(10))");
	}

	/** Reads a column of the arc of a bean's row. */
	private static String column(Bean bean, String columnName) {
		return CORE.getPersistence().newSQL("select " + columnName + " from TEST_HierarchyBottom where bizId = :id")
									.putParameter("id", bean.getBizId(), false)
									.scalarResult(String.class);
	}

	/** Executes a statement, and commits it, as H2 commits DDL. */
	private static void sql(String statement) {
		Persistence persistence = CORE.getPersistence();
		persistence.newSQL(statement).execute();
		persistence.commit(false);
		persistence.evictAllCached();
		persistence.begin();
	}

	private AbstractDocumentQuery query(String binding) {
		MetaDataQueryDefinitionImpl query = new MetaDataQueryDefinitionImpl();
		query.setName("qHierarchy");
		query.setDescription("qHierarchy");
		// a document that has a class, to be listed
		repository.putDocument(test, text(document(AllAttributesPersistent.DOCUMENT_NAME, "TEST").extendsDocument(MIDDLE), "bottomText").get());
		query.setDocumentName(AllAttributesPersistent.DOCUMENT_NAME);
		query.setOwningModule(test);
		MetaDataQueryProjectedColumnImpl column = new MetaDataQueryProjectedColumnImpl();
		column.setBinding(binding);
		query.getColumns().add(column);
		return (AbstractDocumentQuery) query.constructDocumentQuery(null, null);
	}

	/** Names the columns of the relations that the table of the document at the bottom is backed up with. */
	private Set<String> associationColumns() throws Exception {
		Class<?> tableType = Class.forName("org.skyve.impl.backup.Table");
		Constructor<?> constructor = tableType.getDeclaredConstructors()[0];
		constructor.setAccessible(true);
		Object table = constructor.newInstance("TEST_HierarchyBottom", "TEST_HierarchyBottom");
		Method add = tableType.getDeclaredMethod("addFieldsFromDocument", Customer.class, Document.class);
		add.setAccessible(true);
		add.invoke(table, customer, bottom);
		Field fields = tableType.getDeclaredField("fields");
		fields.setAccessible(true);
		List<String> result = new ArrayList<>();
		for (Object name : ((Map<?, ?>) fields.get(table)).keySet()) {
			if (((String) name).startsWith("topLink")) {
				result.add((String) name);
			}
		}
		return Set.copyOf(result);
	}
}
