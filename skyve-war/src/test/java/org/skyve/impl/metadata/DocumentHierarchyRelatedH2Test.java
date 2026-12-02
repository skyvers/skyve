package org.skyve.impl.metadata;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.lang.reflect.Constructor;
import java.lang.reflect.Field;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.Map;
import java.util.Objects;
import java.util.TreeMap;

import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.domain.Bean;
import org.skyve.domain.DynamicBean;
import org.skyve.domain.PersistentBean;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.generate.ViewGenerator;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.repository.router.RouteCriteria;
import org.skyve.impl.metadata.repository.view.Actions;
import org.skyve.impl.metadata.repository.view.ViewMetaData;
import org.skyve.impl.web.service.smartclient.ViewBindings;
import org.skyve.impl.web.service.smartclient.ViewJSONManipulator;
import org.skyve.metadata.model.document.Association.AssociationType;
import org.skyve.metadata.model.document.Collection.CollectionType;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.document.fluent.FluentAssociation;
import org.skyve.metadata.model.document.fluent.FluentCollection;
import org.skyve.metadata.model.document.fluent.FluentDocument;
import org.skyve.metadata.model.document.fluent.FluentDynamic;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.User;
import org.skyve.metadata.view.View;
import org.skyve.metadata.view.model.comparison.ComparisonComposite;
import org.skyve.metadata.view.model.comparison.ComparisonProperty;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.TestUtil;

import modules.admin.Audit.models.AuditComparisonModel;
import modules.admin.domain.Audit;
import modules.admin.domain.Audit.Operation;

/**
 * Tests that what views, audits, routes and tools make of a relation inherited from another module's document, or of a relation of
 * another module's document reached from a view, is of the document that the relation names within the module of the document
 * that declares it.
 */
class DocumentHierarchyRelatedH2Test extends AbstractDocumentHierarchyH2Test {
	private static final String DEEP = "HierarchyDeep";
	private static final String OWNER = "HierarchyOwner";
	private static final String TARGET_TEXT = "Target Text";
	private static final String UXUI = "desktop";

	/**
	 * The bindings that a SmartClient comparison applies are of the document that each relation is to: one inherited by the
	 * document at the bottom, and one of the document related, which is of another module than the view's.
	 */
	@Test
	void aComparisonIsAppliedToTheDocumentRelated() {
		withEachOfTheNames(names -> {
			related(names);
			ComparisonComposite deep = node("deepLink", "deepText");
			ComparisonComposite target = node("topLink", "targetText");
			target.getChildren().add(deep);
			ComparisonComposite root = node(null, "bottomText");
			root.getChildren().add(target);
			ViewJSONManipulator manipulator = manipulator();

			Method apply = ViewJSONManipulator.class.getDeclaredMethod("addComparisonBindingsForApply", ComparisonComposite.class, Document.class);
			apply.setAccessible(true);
			try {
				apply.invoke(manipulator, root, bottom);
			}
			catch (InvocationTargetException e) {
				throw e.getCause();
			}

			Field tree = ViewJSONManipulator.class.getDeclaredField("bindingTree");
			tree.setAccessible(true);
			ViewBindings targetBindings = ((ViewBindings) tree.get(manipulator)).putOrGetChild("topLink", null);
			// the lock is bound only for a persistent document, which the other document of the name is not
			assertTrue(targetBindings.getBindings().contains(PersistentBean.LOCK_NAME), targetBindings.getBindings()::toString);
			assertTrue(targetBindings.getBindings().contains("targetText"), targetBindings.getBindings()::toString);
			ViewBindings deepBindings = targetBindings.putOrGetChild("deepLink", null);
			assertTrue(deepBindings.getBindings().contains(PersistentBean.LOCK_NAME), deepBindings.getBindings()::toString);
			assertEquals("topLink.deepLink", deepBindings.getFullyQualifiedBindingPrefix());
		});
	}

	/**
	 * The column of an association in a generated grid is of the document that the association is to: one inherited by the
	 * grid's document, and one of a document of another module than the view's.
	 */
	@Test
	void aGeneratedGridHasTheColumnsOfTheDocumentRelated() {
		withEachOfTheNames(names -> {
			related(names);
			refer(kitchensink, TARGET, "admin");
			know(names, kitchensink, DEEP, "admin");
			if (names == Names.ITS_OWN) {
				own(kitchensink, DEEP);
			}
			Document inherits = owner(test, "bottoms", BOTTOM);
			Document reaches = owner(kitchensink, "targets", TARGET);

			assertAll(() -> assertColumnOfTheDocumentRelated(inherits, "topLink"), () -> assertColumnOfTheDocumentRelated(reaches, "deepLink"));
		});
	}

	/** The column of an association is the association, not the business key of a document that is not persistent, which is not editable. */
	private void assertColumnOfTheDocumentRelated(Document document, String associationName) {
		String view = new ViewGenerator(ProvidedRepositoryFactory.getNullSafe()).generateEditViewXML(customer, document, false, false);
		assertTrue(view.contains("binding=\"" + associationName + '"'), view);
		assertFalse(view.contains(associationName + '.' + Bean.BIZ_KEY), view);
	}

	/** Puts a document with a grid of a document into a module. */
	private Document owner(Module module, String collectionName, String documentName) {
		Document result = repository.putDocument(module, document(OWNER, "OWN").addCollection(new FluentCollection().name(collectionName)
																											.displayName(collectionName)
																											.documentName(documentName)
																											.type(CollectionType.composition)
																											.minCardinality(0)).get());
		refer(module, OWNER, null);
		return result;
	}

	/** The node of an audit comparison of an inherited relation is of the document related, and labelled by it. */
	@Test
	void anAuditComparisonIsLabelledByTheDocumentRelated() {
		withEachOfTheNames(names -> {
			related(names);
			repository.putDocument(admin, document(TARGET, "ADM").dynamic(new FluentDynamic())
																.addText(textAttribute("targetText").displayName(TARGET_TEXT))
																.addAssociation(association("deepLink", DEEP)).get());
			String root = "\"\":{\"bizId\":\"bottom\",\"bottomText\":\"text\"}";
			String link = "\"topLink\":{\"bizId\":\"target\",\"targetText\":\"text\"}";
			AuditComparisonModel model = new AuditComparisonModel();

			// in the version audited, and only in the version it is compared with
			for (Audit audit : new Audit[] {audit('{' + root + ',' + link + '}', null), audit('{' + root + '}', '{' + root + ',' + link + '}')}) {
				ComparisonComposite node = Objects.requireNonNull(model.getComparisonComposite(audit)).getChildren().get(0);

				assertEquals("topLink", node.getReferenceName());
				assertEquals(TARGET_TEXT, node.getProperties().get(0).getTitle());
				assertEquals("admin", Objects.requireNonNull(node.getDocument()).getOwningModuleName());
			}
		});
	}

	/**
	 * A route's criteria canonicalised by a binding are of the document that its relation is to: one inherited by the document
	 * at the bottom, and one of the document related, which is of another module.
	 */
	@Test
	void aRouteIsCanonicalisedToTheDocumentRelated() {
		withEachOfTheNames(names -> {
			related(names);
			Map<String, String> bindings = Map.of("topLink", TARGET, "topLink.deepLink", DEEP);
			assertAll(bindings.entrySet().stream().map(binding -> () -> {
				RouteCriteria criteria = new RouteCriteria();
				criteria.setModuleName("test");
				criteria.setDocumentName(BOTTOM);

				criteria.canonicalise(customer, binding.getKey());

				assertEquals("admin." + binding.getValue(), criteria.getModuleName() + '.' + criteria.getDocumentName(), binding.getKey());
			}));
		});
	}

	/** Data built for tests has beans of the documents that inherited relations are to, and that their relations are to. */
	@Test
	void dataIsBuiltOfTheDocumentRelated() {
		withEachOfTheNames(names -> {
			related(names);
			FluentDynamic dynamic = new FluentDynamic();
			repository.putDocument(admin, text(document(TOP, "ADM").dynamic(dynamic), "topText").addAssociation(association("topLink", TARGET))
					.addCollection(new FluentCollection().name("topLinks").displayName("Top Links").documentName(TARGET)
											.type(CollectionType.aggregation).minCardinality(0)).get());
			repository.putDocument(kitchensink, text(document(MIDDLE, "KIT").extendsDocument(TOP).dynamic(dynamic), "middleText").get());
			bottom = repository.putDocument(test, text(document(BOTTOM, "TEST").extendsDocument(MIDDLE).dynamic(dynamic), "bottomText").get());

			assertAll(() -> assertOfTheDocumentsRelated(new DataBuilder().optional(true).depth(3).build(test, bottom)),
						() -> assertOfTheDocumentsRelated(TestUtil.constructRandomInstance(CORE.getUser(), test, bottom, 3)));
		});
	}

	private static void assertOfTheDocumentsRelated(Bean bean) {
		Map<String, String> bindings = Map.of("topLink", TARGET, "topLink.deepLink", DEEP, "topLinks[0]", TARGET);
		bindings.forEach((binding, documentName) -> {
			Bean related = (Bean) Objects.requireNonNull(BindUtil.get(bean, binding), binding);
			assertEquals("admin." + documentName, related.getBizModule() + '.' + related.getBizDocument(), binding);
		});
	}

	/** Makes an audit of the document at the bottom, compared with another, or not. */
	private static Audit audit(String detail, String comparedDetail) {
		Audit result = Audit.newInstance();
		result.setSourceVersion(version(detail, (comparedDetail == null) ? Operation.insert : Operation.update));
		if (comparedDetail != null) {
			result.setComparisonVersion(version(comparedDetail, Operation.update));
		}
		return result;
	}

	private static Audit version(String detail, Operation operation) {
		Audit result = Audit.newInstance();
		result.setAuditModuleName("test");
		result.setAuditDocumentName(BOTTOM);
		result.setOperation(operation);
		result.setAuditDetail(detail);
		return result;
	}

	/** Makes a comparison node of a relation, or the root's, with one property. */
	private static ComparisonComposite node(String referenceName, String propertyName) {
		ComparisonComposite result = new ComparisonComposite();
		result.setReferenceName(referenceName);
		ComparisonProperty property = new ComparisonProperty();
		property.setName(propertyName);
		result.getProperties().add(property);
		return result;
	}

	/** Makes a SmartClient manipulator of the edit view of the document at the bottom, to apply values. */
	private ViewJSONManipulator manipulator() throws Exception {
		repository.putView(customer, bottom, view("edit"));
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
		return constructor.newInstance(CORE.getUser(),
										test,
										bottom,
										bottom.getView(UXUI, customer, "edit"),
										UXUI,
										bean,
										Integer.valueOf(0),
										Integer.valueOf(0),
										Boolean.TRUE);
	}

	/**
	 * Puts the hierarchy into the repository, with an association at the top to a dynamic document that has one to another,
	 * both persistent, and, for {@link Names#ITS_OWN}, the test module's own documents of their names.
	 */
	private void related(Names names) {
		hierarchy(names);
		repository.putDocument(admin, text(document(DEEP, "ADM").dynamic(new FluentDynamic()), "deepText").get());
		refer(admin, DEEP, null);
		repository.putDocument(admin, text(document(TARGET, "ADM").dynamic(new FluentDynamic()), "targetText")
				.addAssociation(association("deepLink", DEEP)).get());
		know(names, test, DEEP, "admin");
		if (names == Names.ITS_OWN) {
			own(test, TARGET);
			own(test, DEEP);
		}
	}

	/**
	 * Puts another document of the name of a document related into a module: of the same attributes, so that the bindings
	 * check out, but not persistent.
	 */
	private void own(Module module, String name) {
		FluentDocument result = text(document(name, "OWN").dynamic(new FluentDynamic()), "targetText").addText(textAttribute("deepText"));
		if (TARGET.equals(name)) {
			result.addAssociation(association("deepLink", DEEP));
		}
		result.get().setPersistent(null);
		repository.putDocument(module, result.get());
		refer(module, name, null);
	}

	private static FluentAssociation association(String name, String documentName) {
		return new FluentAssociation().name(name).displayName(name).documentName(documentName).type(AssociationType.aggregation);
	}

	private static ViewMetaData view(String name) {
		ViewMetaData result = new ViewMetaData();
		result.setName(name);
		result.setTitle(name);
		result.setActions(new Actions());
		return result;
	}
}
