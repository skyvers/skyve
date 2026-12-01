package org.skyve.impl.metadata;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.TreeMap;
import java.util.stream.Stream;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.ThrowingConsumer;
import org.skyve.domain.Bean;
import org.skyve.domain.DynamicBean;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.generate.ViewGenerator;
import org.skyve.impl.generate.jasperreports.DesignSpecification;
import org.skyve.impl.generate.jasperreports.DesignSpecification.Mode;
import org.skyve.impl.generate.jasperreports.DesignSpecification.ReportType;
import org.skyve.impl.generate.jasperreports.DocumentReportDesignGenerator;
import org.skyve.impl.generate.jasperreports.JasperReportRenderer;
import org.skyve.impl.generate.jasperreports.Renderer;
import org.skyve.impl.metadata.model.document.field.Enumeration;
import org.skyve.impl.metadata.module.ModuleImpl;
import org.skyve.impl.metadata.module.menu.MenuImpl;
import org.skyve.impl.metadata.repository.DefaultRepository;
import org.skyve.impl.metadata.repository.LocalDataStoreRepository;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.user.RoleImpl;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.metadata.SortDirection;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Persistent.ExtensionStrategy;
import org.skyve.metadata.model.document.Association.AssociationType;
import org.skyve.metadata.model.document.Collection.CollectionType;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.document.Relation;
import org.skyve.metadata.model.document.fluent.FluentAssociation;
import org.skyve.metadata.model.document.fluent.FluentAttribute;
import org.skyve.metadata.model.document.fluent.FluentCollection;
import org.skyve.metadata.model.document.fluent.FluentDocument;
import org.skyve.metadata.model.document.fluent.FluentDynamic;
import org.skyve.metadata.model.document.fluent.FluentEnumeratedValue;
import org.skyve.metadata.model.document.fluent.FluentEnumeration;
import org.skyve.metadata.model.document.fluent.FluentInverseMany;
import org.skyve.metadata.model.document.fluent.FluentInverseOne;
import org.skyve.metadata.model.document.fluent.FluentParentDocument;
import org.skyve.metadata.model.document.fluent.FluentPersistent;
import org.skyve.metadata.model.document.fluent.FluentText;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.Module.DocumentRef;
import org.skyve.metadata.module.query.MetaDataQueryColumn;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.user.UserAccess;
import org.skyve.util.Binder.TargetMetaData;
import org.skyve.util.NullableBeanVisitor;

import modules.admin.Group.GroupExtension;
import util.AbstractH2Test;

/**
 * Tests a hierarchy of documents over three modules: {@code test.HierarchyBottom} extends {@code kitchensink.HierarchyMiddle},
 * which extends {@code admin.HierarchyTop}. Each module refers to the document that its own document extends, and no further.
 * The documents and the references are put into the repository of each test.
 */
class DocumentHierarchyModulesH2Test extends AbstractH2Test {
	private static final String BOTTOM = "HierarchyBottom";
	private static final String MIDDLE = "HierarchyMiddle";
	private static final String TOP = "HierarchyTop";
	private static final String TARGET = "HierarchyTarget";
	private static final String PARENT = "HierarchyParent";

	/** What a module makes of the names of documents further up the hierarchy than the one its own document extends. */
	private enum Names {
		/** It knows none of them. */
		UNKNOWN,
		/** It has documents of its own of those names, which are other documents. */
		ITS_OWN,
		/** It refers to the documents of the hierarchy too, as an application had to for some of this to work. */
		REFERRED_TO
	}

	private ProvidedRepository original;
	private LocalDataStoreRepository repository;
	private Customer customer;
	private Module test;
	private Module kitchensink;
	private Module admin;
	private Document bottom;

	@BeforeEach
	void keepTheRepository() {
		original = ProvidedRepositoryFactory.getNullSafe();
	}

	@AfterEach
	void restore() {
		ProvidedRepositoryFactory.set(original);
	}

	/** Makes a new repository, whose modules know nothing of the hierarchy, the repository in use. */
	private void makeTheRepository() {
		repository = new LocalDataStoreRepository();
		DefaultRepository chain = new DefaultRepository();
		chain.removeDelegate(1);
		chain.addDelegate(repository);
		ProvidedRepositoryFactory.set(chain);

		customer = Objects.requireNonNull(chain.getCustomer(CUSTOMER));
		chain.getRouter(); // loads every customer, some of which have not the modules of the hierarchy
		test = customer.getModule("test");
		kitchensink = customer.getModule("kitchensink");
		admin = customer.getModule("admin");
	}

	/** Makes the checks for each of the things a module can make of the names, in a new repository. */
	private void withEachOfTheNames(ThrowingConsumer<Names> checks) {
		assertAll(Stream.of(Names.values()).map(names -> () -> assertAll(names.name(), () -> {
			makeTheRepository();
			checks.accept(names);
		})));
	}

	@Test
	void allAttributesAreThoseOfTheHierarchy() {
		withEachOfTheNames(names -> {
			hierarchy(names);

			assertEquals(List.of("bottomText", "middleText", "topText", "topLink"),
							bottom.getAllAttributes(customer).stream().map(Attribute::getName).toList());
		});
	}

	@Test
	void aPolymorphicAttributeIsThatOfTheHierarchy() {
		withEachOfTheNames(names -> {
			hierarchy(names);

			assertNotNull(bottom.getPolymorphicAttribute(customer, "middleText"));
			assertNotNull(bottom.getPolymorphicAttribute(customer, "topText"));
			assertNull(bottom.getPolymorphicAttribute(customer, "ownText"));
			assertNull(bottom.getPolymorphicAttribute(customer, "missing"));
		});
	}

	/** A customer's version of a document is used at each step. */
	@Test
	void theAttributesAreThoseOfTheCustomersVersions() {
		withEachOfTheNames(names -> {
			hierarchy(names);
			repository.putDocument(customer, kitchensink, text(document(MIDDLE, "KIT").extendsDocument(TOP), "customerMiddleText").get());
			repository.putDocument(customer, admin, text(document(TOP, "ADM"), "customerTopText").get());

			assertEquals(List.of("bottomText", "customerMiddleText", "customerTopText"),
							bottom.getAllAttributes(customer).stream().map(Attribute::getName).toList());
			assertNotNull(bottom.getPolymorphicAttribute(customer, "customerTopText"));
			assertNull(bottom.getPolymorphicAttribute(customer, "topText"));
			assertNotNull(BindUtil.getMetaDataForBinding(customer, test, bottom, "customerTopText").getAttribute());
			assertNotNull(BindUtil.getMetaDataForBinding(null, test, bottom, "topText").getAttribute());
			assertTrue(columns(test).contains("customerTopText"));
		});
	}

	/** Whether a document has anything dynamic is determined once and kept. */
	@Test
	void aDynamicAttributeOfTheDocumentAtTheTopIsFound() {
		withEachOfTheNames(names -> {
			hierarchy(names);
			repository.putDocument(admin, document(TOP, "ADM").addText(textAttribute("topText").dynamic(true)).get());

			assertTrue(bottom.hasDynamic());
			assertTrue(bottom.hasDynamic());
		});
	}

	/** The dynamic attribute is one of the document that an inherited relation names. */
	@Test
	void aDynamicAttributeOfTheDocumentRelatedToTheOneAtTheTopIsFound() {
		withEachOfTheNames(names -> {
			hierarchy(names);
			repository.putDocument(admin, document(TARGET, "ADM").addText(textAttribute("targetText").dynamic(true)).get());

			assertTrue(bottom.hasDynamic());
		});
	}

	/** Another document of the name of the one that an inherited relation names is dynamic, or has dynamic attributes. */
	@Test
	void nothingDynamicOfADocumentOfTheNameOfTheOneRelatedIsFound() {
		withEachOfTheNames(names -> {
			hierarchy(names);
			if (names == Names.ITS_OWN) {
				repository.putDocument(test, document(TARGET, "OWN").addText(textAttribute("ownText").dynamic(true)).get());
			}

			assertFalse(bottom.hasDynamic());
		});
		withEachOfTheNames(names -> {
			hierarchy(names);
			if (names == Names.ITS_OWN) {
				repository.putDocument(test, text(document(TARGET, "OWN").dynamic(new FluentDynamic()), "ownText").get());
			}

			assertFalse(bottom.hasDynamic());
		});
	}

	/** An inherited relation to a dynamic document. */
	@Test
	void aDynamicDocumentRelatedToTheOneAtTheTopIsFound() {
		withEachOfTheNames(names -> {
			hierarchy(names);
			repository.putDocument(admin, text(document(TARGET, "ADM").dynamic(new FluentDynamic()), "targetText").get());

			assertTrue(bottom.hasDynamic());
		});
	}

	/** An inherited relation names a document within the module of the document that declares it. */
	@Test
	void aRelatedDocumentIsThatOfTheInheritedRelation() {
		withEachOfTheNames(names -> {
			hierarchy(names);

			Document related = bottom.getRelatedDocument(customer, "topLink");

			assertEquals("admin", related.getOwningModuleName());
			assertEquals(TARGET, related.getName());
		});
	}

	/** A visit is to the document that each inherited relation names, whether there is a bean there or not. */
	@Test
	void aVisitIsToTheDocumentOfTheInheritedRelation() {
		withEachOfTheNames(names -> {
			hierarchy(names);
			repository.putDocument(admin, relations(text(document(TOP, "ADM"), "topText"), TARGET).get());
			List<String> visited = new ArrayList<>();
			NullableBeanVisitor visitor = new NullableBeanVisitor(true, true) {
				@Override
				protected boolean acceptNulls(String binding,
												Document document,
												Document owningDocument,
												Relation owningRelation,
												Bean bean) {
					visited.add(binding + ' ' + document.getOwningModuleName() + '.' + document.getName());
					return true;
				}
			};
			List<String> expected = List.of(" test." + BOTTOM,
												"topLink admin." + TARGET,
												"topLinks admin." + TARGET,
												"topInverse admin." + TARGET,
												"topInverses admin." + TARGET);

			visitor.visit(bottom, null, customer);
			assertEquals(expected, visited);

			visited.clear();
			Map<String, Object> values = new TreeMap<>();
			values.put("topLinks", new ArrayList<>());
			values.put("topInverses", new ArrayList<>());
			values.put("topLink", null);
			values.put("topInverse", null);
			values.put(Bean.DOCUMENT_ID, BOTTOM);
			visitor.visit(bottom, new DynamicBean("test", BOTTOM, values), customer);
			assertEquals(expected, visited);
		});
	}

	@Test
	void aBindingResolvesThroughTheHierarchy() {
		withEachOfTheNames(names -> {
			hierarchy(names);

			// with no customer, as for vanilla metadata, too
			for (Customer c : new Customer[] {customer, null}) {
				TargetMetaData target = BindUtil.getMetaDataForBinding(c, test, bottom, "topText");
				assertEquals("topText", Objects.requireNonNull(target.getAttribute()).getName());
				assertEquals(BOTTOM, target.getDocument().getName());
				// not an attribute of any of the documents
				assertEquals(String.class, BindUtil.getMetaDataForBinding(c, test, bottom, Bean.BIZ_KEY).getType());
			}
		});
	}

	@Test
	void anInheritedParentIsThatOfTheDocumentThatDeclaresIt() {
		withEachOfTheNames(names -> {
			hierarchy(names);

			for (Customer c : new Customer[] {customer, null}) {
				TargetMetaData target = BindUtil.getMetaDataForBinding(c, test, bottom, "parent.parentText");

				assertEquals("admin", target.getDocument().getOwningModuleName());
				assertEquals("parentText", Objects.requireNonNull(target.getAttribute()).getName());
				assertEquals(Bean.class, BindUtil.getMetaDataForBinding(c, test, bottom, "parent").getType());
			}
		});
	}

	/** Each inherited relation in a binding is of the document at the top, and so is that of the document it leads back to. */
	@Test
	void aBindingThroughInheritedRelationsResolvesThroughTheHierarchy() {
		withEachOfTheNames(names -> {
			hierarchy(names);
			repository.putDocument(admin, relations(text(document(TOP, "ADM"), "topText"), TARGET).get());
			repository.putDocument(admin, text(document(TARGET, "ADM"), "targetText").addAssociation(
					new FluentAssociation().name("back").displayName("Back").documentName(BOTTOM).type(AssociationType.aggregation)).get());
			refer(admin, BOTTOM, "test");

			for (Customer c : new Customer[] {customer, null}) {
				for (String relation : new String[] {"topLink", "topLinks[0]", "topLinksElementById(1)", "topInverse", "topInverses[0]"}) {
					TargetMetaData target = BindUtil.getMetaDataForBinding(c, test, bottom, relation + ".targetText");
					assertEquals("admin", target.getDocument().getOwningModuleName(), relation);
					assertEquals("targetText", Objects.requireNonNull(target.getAttribute()).getName(), relation);

					target = BindUtil.getMetaDataForBinding(c, test, bottom, relation + ".back." + relation + ".back.topText");
					assertEquals("test", target.getDocument().getOwningModuleName(), relation);
					assertEquals("topText", Objects.requireNonNull(target.getAttribute()).getName(), relation);
				}
			}
		});
	}

	/** The type of an inherited relation is the class of the document it names within the module of the one that declares it. */
	@Test
	void aBindingToAnInheritedRelationHasTheClassOfTheDocumentRelated() {
		withEachOfTheNames(names -> {
			hierarchy(names);
			repository.putDocument(admin, relations(document(TOP, "ADM"), "Group").get());
			know(names, test, "Group", "admin");

			for (Customer c : new Customer[] {customer, null}) {
				assertEquals(GroupExtension.class, BindUtil.getMetaDataForBinding(c, test, bottom, "topLink").getType());
				assertEquals(GroupExtension.class, BindUtil.getMetaDataForBinding(c, test, bottom, "topInverse").getType());
				assertEquals(List.class, BindUtil.getMetaDataForBinding(c, test, bottom, "topLinks").getType());
				assertEquals(List.class, BindUtil.getMetaDataForBinding(c, test, bottom, "topInverses").getType());
			}
		});
	}

	/** A module refers to a document of another module, but not to the document that it extends, or to its parent. */
	@Test
	void aBindingInAModuleThatRefersToTheDocumentResolvesThroughTheHierarchy() {
		makeTheRepository();
		hierarchy(Names.UNKNOWN);
		repository.putDocument(test, text(document("HierarchyChild", "TEST").parentDocument(new FluentParentDocument().parentDocumentName(BOTTOM)), "childText").get());
		refer(test, "HierarchyChild", null);
		refer(admin, BOTTOM, "test");
		refer(admin, "HierarchyChild", "test");
		Document child = admin.getDocument(customer, "HierarchyChild");
		admin.getDocumentRefs().remove(BOTTOM);

		for (Customer c : new Customer[] {customer, null}) {
			assertEquals(String.class, BindUtil.getMetaDataForBinding(c, admin, bottom, Bean.BIZ_KEY).getType());
			assertNotNull(BindUtil.getMetaDataForBinding(c, admin, bottom, "topText").getAttribute());
			assertNotNull(BindUtil.getMetaDataForBinding(c, admin, bottom, "parent.parentText").getAttribute());
			assertEquals("bottomText",
							Objects.requireNonNull(BindUtil.getMetaDataForBinding(c, admin, child, "parent.bottomText").getAttribute()).getName());
		}
	}

	@Test
	void aDefaultQueryHasTheColumnsOfTheHierarchy() {
		withEachOfTheNames(names -> {
			hierarchy(names);

			assertEquals(List.of("topText", "topLink.bizKey", "middleText", "bottomText"), columns(test));
			List<MetaDataQueryColumn> columns = test.getDocumentDefaultQuery(null, BOTTOM, false).getColumns();
			assertEquals(List.of("topText", "middleText", "bottomText"), columns.stream().map(MetaDataQueryColumn::getBinding).toList());
			assertEquals(SortDirection.ascending, columns.get(0).getSortOrder());
		});
	}

	/** A module refers to a document of another module, but not to the document that it extends. */
	@Test
	void aDefaultQueryOfADocumentReferredToHasTheColumnsOfTheHierarchy() {
		withEachOfTheNames(names -> {
			hierarchy(Names.UNKNOWN);
			refer(admin, BOTTOM, "test");
			know(names, admin, MIDDLE, "kitchensink");

			assertEquals(List.of("topText", "topLink.bizKey", "middleText", "bottomText"), columns(admin));
		});
	}

	@Test
	void aGeneratedViewHasTheAttributesOfTheHierarchy() {
		withEachOfTheNames(names -> {
			hierarchy(names);

			String view = new ViewGenerator(ProvidedRepositoryFactory.getNullSafe()).generateEditViewXML(customer, bottom, false, false);

			assertBindings(view, "topText", "topLink", "middleText", "bottomText");
		});
	}

	/** The grids are of the documents that the inherited relations name within the module of the document that declares them. */
	@Test
	void aGeneratedViewHasTheGridsOfTheHierarchy() {
		withEachOfTheNames(names -> {
			hierarchy(names);
			FluentInverseMany inverse = new FluentInverseMany().documentName(TARGET);
			inverse.get().setReferenceName("top");
			FluentCollection collection = new FluentCollection().documentName(TARGET).type(CollectionType.composition).minCardinality(0);
			for (FluentAttribute<?> relation : new FluentAttribute<?>[] {collection, inverse}) {
				repository.putDocument(admin, document(TOP, "ADM").addAttribute(relation.name("topLinks").displayName("Top Links")).get());

				String view = new ViewGenerator(ProvidedRepositoryFactory.getNullSafe()).generateEditViewXML(customer, bottom, false, false);

				assertBindings(view, "topLinks", "targetText", "middleText", "bottomText");
			}
		});
	}

	/** The columns of a grid are the attributes of the hierarchy of a document of another module. */
	@Test
	void aGeneratedGridHasTheAttributesOfTheHierarchy() {
		withEachOfTheNames(names -> {
			hierarchy(Names.UNKNOWN);
			// the grid is of a document whose hierarchy has no relations
			repository.putDocument(admin, text(document(TOP, "ADM"), "topText").get());
			refer(admin, BOTTOM, "test");
			know(names, admin, MIDDLE, "kitchensink");
			repository.putDocument(admin, document("HierarchyOwner", "ADM").addCollection(
					new FluentCollection().name("bottoms").displayName("Bottoms").documentName(BOTTOM).type(CollectionType.composition).minCardinality(0)).get());
			refer(admin, "HierarchyOwner", null);

			String view = new ViewGenerator(ProvidedRepositoryFactory.getNullSafe())
								.generateEditViewXML(customer, admin.getDocument(customer, "HierarchyOwner"), false, false);

			assertBindings(view, "bottoms", "topText", "middleText", "bottomText");
		});
	}

	/** The constant domain values found while a view is generated are kept for the document that they are of. */
	@Test
	void aGeneratedViewDoesNotKeepDomainValuesForADocumentOfTheSameName() throws Exception {
		makeTheRepository();
		hierarchy(Names.ITS_OWN);
		((ModuleImpl) test).setPrototype(true);
		repository.putDocument(admin, document(TOP, "ADM").addEnumeration(enumeration("top")).get());
		repository.putDocument(test, document(TOP, "TEST").addEnumeration(enumeration("own")).get());

		String view = new ViewGenerator(ProvidedRepositoryFactory.getNullSafe()).generateEditViewXML(customer, bottom, false, false);

		assertTrue(view.contains("radio binding=\"choice\""), view);
		Enumeration own = (Enumeration) Objects.requireNonNull(test.getDocument(customer, TOP).getAttribute("choice"));
		assertEquals("own", customer.getConstantDomainValues(null, "test", TOP, own).get(0).getCode());
	}

	/** Access to a document is access to the documents that extend it. */
	@Test
	void theAccessesOfTheHierarchyAreDetermined() {
		withEachOfTheNames(names -> {
			hierarchy(names);

			UserAccess middle = Objects.requireNonNull(UserAccess.singular("test", BOTTOM).determineSingularBaseDocument());
			assertEquals(UserAccess.singular("kitchensink", MIDDLE), middle);
			UserAccess top = Objects.requireNonNull(middle.determineSingularBaseDocument());
			assertEquals(UserAccess.singular("admin", TOP), top);
			assertNull(top.determineSingularBaseDocument());
		});
	}

	/** The access is to a document in a module that refers to it, as a request can be. */
	@Test
	void theAccessOfADocumentReferredToIsToTheDocumentItExtends() {
		withEachOfTheNames(names -> {
			hierarchy(Names.UNKNOWN);
			refer(admin, BOTTOM, "test");
			know(names, admin, MIDDLE, "kitchensink");

			assertEquals(UserAccess.singular("kitchensink", MIDDLE), UserAccess.singular("admin", BOTTOM).determineSingularBaseDocument());
		});
	}

	/** A user with access to the document extended can open the document that extends it, through a module that refers to it. */
	@Test
	void theAccessOfTheDocumentExtendedOpensADocumentReferredTo() {
		withEachOfTheNames(names -> {
			hierarchy(Names.UNKNOWN);
			refer(admin, BOTTOM, "test");
			know(names, admin, MIDDLE, "kitchensink");

			UserImpl user = userWithAccess(UserAccess.singular("kitchensink", MIDDLE));
			assertTrue(user.canAccess(UserAccess.singular("admin", BOTTOM)));
			assertTrue(user.canAccess(UserAccess.singular("test", BOTTOM)));
			user = userWithAccess(UserAccess.singular("admin", TOP));
			assertTrue(user.canAccess(UserAccess.singular("admin", BOTTOM)));
			assertTrue(user.canAccess(UserAccess.singular("test", BOTTOM)));
		});
	}

	/** A user with access to a document of the name of the one extended cannot open the document that extends the other. */
	@Test
	void theAccessOfADocumentOfTheNameOfTheOneExtendedDoesNotOpenADocument() {
		makeTheRepository();
		hierarchy(Names.UNKNOWN);
		refer(admin, BOTTOM, "test");
		know(Names.ITS_OWN, admin, MIDDLE, "kitchensink");

		UserImpl user = userWithAccess(UserAccess.singular("admin", MIDDLE));

		assertTrue(user.canAccess(UserAccess.singular("admin", MIDDLE)));
		assertFalse(user.canAccess(UserAccess.singular("admin", BOTTOM)));
		assertFalse(user.canAccess(UserAccess.singular("test", BOTTOM)));
	}

	/** A sub-report's document is named within the module of the document that has the collection. */
	@Test
	void aReportJoinsToTheTableOfTheDocumentExtended() {
		withEachOfTheNames(names -> {
			hierarchy(Names.UNKNOWN);
			refer(admin, BOTTOM, "test");
			know(names, admin, MIDDLE, "kitchensink");
			repository.putDocument(kitchensink, text(document(MIDDLE, "KIT").extendsDocument(TOP)
					.persistent(new FluentPersistent().catalog("cat").schema("sch").name("KIT_HierarchyMiddle").strategy(ExtensionStrategy.joined)), "middleText").get());
			DesignSpecification design = new DesignSpecification();
			design.setName("hierarchy");
			design.setModuleName("admin");
			design.setDocumentName(BOTTOM);
			design.setReportType(ReportType.report);
			design.setMode(Mode.sql);
			design.setDefinitionSource(DesignSpecification.DefinitionSource.document);

			new DocumentReportDesignGenerator().populateDesign(design);

			assertTrue(Objects.requireNonNull(design.getJoins()).containsValue(" join cat.sch.KIT_HierarchyMiddle b on a.bizId = b.bizId"),
						String.valueOf(design.getJoins()));
			assertTrue(Renderer.renderDesign(design).contains(" join cat.sch.KIT_HierarchyMiddle b on "));
			assertTrue(new JasperReportRenderer(design).getJrxml().contains(" join cat.sch.KIT_HierarchyMiddle b on "));
		});
	}

	private List<String> columns(Module module) {
		return module.getDocumentDefaultQuery(customer, BOTTOM, true).getColumns().stream().map(MetaDataQueryColumn::getBinding).toList();
	}

	private static void assertBindings(String view, String... bindings) {
		for (String binding : bindings) {
			assertTrue(view.contains("binding=\"" + binding + '"'), binding + " in " + view);
		}
	}

	/** Puts the hierarchy into the repository. */
	private void hierarchy(Names names) {
		repository.putDocument(admin, text(document(PARENT, "ADM"), "parentText").get());
		refer(admin, PARENT, null);
		repository.putDocument(admin, text(document(TARGET, "ADM"), "targetText").get());
		refer(admin, TARGET, null);
		repository.putDocument(admin, text(document(TOP, "ADM").parentDocument(new FluentParentDocument().parentDocumentName(PARENT)), "topText").addAssociation(
				new FluentAssociation().name("topLink").displayName("Top Link").documentName(TARGET).type(AssociationType.aggregation)).get());
		refer(admin, TOP, null);

		repository.putDocument(kitchensink, text(document(MIDDLE, "KIT").extendsDocument(TOP), "middleText").get());
		refer(kitchensink, MIDDLE, null);
		refer(kitchensink, TOP, "admin");

		bottom = repository.putDocument(test, text(document(BOTTOM, "TEST").extendsDocument(MIDDLE), "bottomText").get());
		refer(test, BOTTOM, null);
		refer(test, MIDDLE, "kitchensink");

		for (String documentName : new String[] {TOP, TARGET, PARENT}) {
			know(names, test, documentName, "admin");
		}
	}

	/** Makes the name of a document of another module known in a module, or not. */
	private void know(Names names, Module module, String documentName, String owningModuleName) {
		if (names == Names.ITS_OWN) {
			repository.putDocument(module, text(document(documentName, "OWN"), "ownText").get());
			refer(module, documentName, null);
		}
		else if (names == Names.REFERRED_TO) {
			refer(module, documentName, owningModuleName);
		}
	}

	/** Makes a user with a role of the admin module that has an access. */
	private UserImpl userWithAccess(UserAccess access) {
		RoleImpl role = new RoleImpl();
		role.setName("Hierarchy " + access);
		role.setOwningModule(admin);
		role.getAccesses().put(access, Collections.emptySet());
		((ModuleImpl) admin).putRole(role);
		UserImpl result = new UserImpl();
		result.setCustomerName(CUSTOMER);
		result.setName("fred");
		result.setId("fred");
		result.addRole(role);
		result.putModuleMenu(admin, new MenuImpl());
		return result;
	}

	/** Refers to a document in a module: one of its own, or another module's. */
	private static void refer(Module module, String documentName, String referencedModuleName) {
		DocumentRef ref = new DocumentRef();
		ref.setReferencedModuleName(referencedModuleName);
		ref.setOwningModuleName((referencedModuleName == null) ? module.getName() : referencedModuleName);
		module.getDocumentRefs().put(documentName, ref);
	}

	private static FluentDocument document(String name, String tablePrefix) {
		return new FluentDocument().name(name)
									.singularAlias(name)
									.pluralAlias(name)
									.bizKeyExpression(name)
									.persistent(new FluentPersistent().name(tablePrefix + '_' + name).strategy(ExtensionStrategy.joined));
	}

	/** Adds a relation of each kind to a document. */
	private static FluentDocument relations(FluentDocument document, String relatedDocumentName) {
		FluentInverseOne inverseOne = new FluentInverseOne().name("topInverse").documentName(relatedDocumentName);
		inverseOne.get().setReferenceName("top");
		FluentInverseMany inverseMany = new FluentInverseMany().name("topInverses").documentName(relatedDocumentName);
		inverseMany.get().setReferenceName("top");
		return document.addAssociation(new FluentAssociation().name("topLink")
																.displayName("Top Link")
																.documentName(relatedDocumentName)
																.type(AssociationType.aggregation))
						.addCollection(new FluentCollection().name("topLinks")
																.displayName("Top Links")
																.documentName(relatedDocumentName)
																.type(CollectionType.aggregation)
																.minCardinality(0))
						.addInverseOne(inverseOne.displayName("Top Inverse"))
						.addInverseMany(inverseMany.displayName("Top Inverses"));
	}

	private static FluentDocument text(FluentDocument document, String name) {
		return document.addText(textAttribute(name));
	}

	private static FluentText textAttribute(String name) {
		return new FluentText().name(name).displayName(name).length(10);
	}

	private static FluentEnumeration enumeration(String code) {
		return new FluentEnumeration().name("choice")
										.displayName("Choice")
										.required(true)
										.dynamic(true)
										.addValue(new FluentEnumeratedValue().code(code).name(code));
	}
}
