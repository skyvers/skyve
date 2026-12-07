package org.skyve.impl.metadata;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.skyve.impl.metadata.repository.TestRepository.refer;

import java.lang.reflect.Constructor;
import java.lang.reflect.Field;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.SortedMap;
import java.util.TreeMap;
import java.util.TreeSet;

import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.domain.Bean;
import org.skyve.domain.DynamicBean;
import org.skyve.domain.PersistentBean;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.bind.BindingExpressionEvaluator;
import org.skyve.impl.generate.ViewGenerator;
import org.skyve.impl.generate.client.ClientViewRenderer;
import org.skyve.impl.generate.client.RenderedComponent;
import org.skyve.impl.generate.client.flutter.FlutterComponentRenderer;
import org.skyve.impl.generate.client.flutter.FlutterLayoutRenderer;
import org.skyve.impl.metadata.module.ModuleImpl;
import org.skyve.impl.metadata.module.query.MetaDataQueryDefinitionImpl;
import org.skyve.impl.metadata.module.query.MetaDataQueryProjectedColumnImpl;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.repository.router.RouteCriteria;
import org.skyve.impl.metadata.repository.view.Actions;
import org.skyve.impl.metadata.repository.view.ViewMetaData;
import org.skyve.impl.metadata.repository.view.actions.CustomAction;
import org.skyve.impl.metadata.user.DocumentPrivilege;
import org.skyve.impl.metadata.user.RoleImpl;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.metadata.view.ViewVisitor;
import org.skyve.impl.metadata.view.container.form.Form;
import org.skyve.impl.metadata.view.container.form.FormColumn;
import org.skyve.impl.metadata.view.container.form.FormItem;
import org.skyve.impl.metadata.view.container.form.FormRow;
import org.skyve.impl.metadata.view.reference.ActionReference;
import org.skyve.impl.metadata.view.widget.Blurb;
import org.skyve.impl.metadata.view.widget.Link;
import org.skyve.impl.metadata.view.widget.bound.input.LookupDescription;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataGrid;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataGridBoundColumn;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataGridContainerColumn;
import org.skyve.impl.sail.execution.pf.PrimeFacesAutomationContext;
import org.skyve.impl.sail.execution.pf.PrimeFacesInlineWebDriverExecutor;
import org.skyve.impl.sail.execution.sc.Locator.InputType;
import org.skyve.impl.sail.execution.sc.Locator;
import org.skyve.impl.sail.execution.sc.SmartClientAutomationContext;
import org.skyve.impl.sail.execution.sc.SmartClientSAILViewVisitor;
import org.skyve.impl.web.faces.pipeline.component.ComponentBuilder;
import org.skyve.impl.web.faces.pipeline.layout.LayoutBuilder;
import org.skyve.impl.web.service.smartclient.ViewBindings;
import org.skyve.impl.web.service.smartclient.ViewJSONManipulator;
import org.skyve.metadata.MetaData;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.SerializableMetaData;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Association.AssociationType;
import org.skyve.metadata.model.document.Collection.CollectionType;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.document.fluent.FluentAssociation;
import org.skyve.metadata.model.document.fluent.FluentBoolean;
import org.skyve.metadata.model.document.fluent.FluentCollection;
import org.skyve.metadata.model.document.fluent.FluentDate;
import org.skyve.metadata.model.document.fluent.FluentDocument;
import org.skyve.metadata.model.document.fluent.FluentDynamic;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.query.MetaDataQueryColumn;
import org.skyve.metadata.sail.language.Step;
import org.skyve.metadata.sail.language.step.context.PushEditContext;
import org.skyve.metadata.sail.language.step.interaction.actions.ZoomIn;
import org.skyve.metadata.sail.language.step.interaction.grids.DataGridNew;
import org.skyve.metadata.user.DocumentPermission;
import org.skyve.metadata.user.User;
import org.skyve.metadata.view.View;
import org.skyve.metadata.view.model.comparison.ComparisonComposite;
import org.skyve.metadata.view.model.comparison.ComparisonProperty;
import org.skyve.metadata.view.model.list.InMemoryListModel;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.TestUtil;
import org.skyve.web.UserAgentType;

import jakarta.faces.component.UIComponent;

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
	private static final String OTHER = "Other";
	private static final String OWNER = "HierarchyOwner";
	private static final String TARGET_DATE = "targetDate";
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

	/**
	 * The column of an association in a generated grid is the business key, which is not editable, where the document that the
	 * association is to is not persistent, though another document of its name is.
	 */
	@Test
	void aGeneratedGridHasTheBusinessKeyOfADocumentRelatedThatIsNotPersistent() {
		withEachOfTheNames(names -> {
			related(names);
			FluentDocument transientDeep = text(document(DEEP, "ADM").dynamic(new FluentDynamic()), "deepText");
			transientDeep.get().setPersistent(null);
			repository.putDocument(admin, transientDeep.get());
			FluentDocument transientTarget = text(document(TARGET, "ADM").dynamic(new FluentDynamic()), "targetText").addAssociation(association("deepLink", DEEP));
			transientTarget.get().setPersistent(null);
			repository.putDocument(admin, transientTarget.get());
			refer(kitchensink, TARGET, "admin");
			// persistent other documents of the names, for ITS_OWN
			know(names, kitchensink, DEEP, "admin");
			know(names, test, TARGET, "admin");
			Document inherits = owner(test, "bottoms", BOTTOM);
			Document reaches = owner(kitchensink, "targets", TARGET);

			assertAll(() -> assertBusinessKeyColumn(inherits, "topLink"), () -> assertBusinessKeyColumn(reaches, "deepLink"));
		});
	}

	private void assertBusinessKeyColumn(Document document, String associationName) {
		String view = new ViewGenerator(ProvidedRepositoryFactory.getNullSafe()).generateEditViewXML(customer, document, false, false);
		assertTrue(view.contains("binding=\"" + associationName + '.' + Bean.BIZ_KEY + "\" editable=\"false\""), view);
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
			dynamicHierarchy(names, new FluentDynamic());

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

	/**
	 * A view is validated against the document that an inherited relation is to: an expression and an action of a grid's row, and
	 * the model of a lookup.
	 */
	@Test
	void aViewIsValidatedAgainstTheDocumentRelated() {
		withEachOfTheNames(names -> {
			dynamicHierarchy(names, new FluentDynamic().addModel("targets", TargetModel.class.getName()));
			repository.putView(customer, admin.getDocument(customer, TARGET), view("edit", "RelatedAction"));
			if (names == Names.ITS_OWN) {
				Document own = repository.putDocument(test, text(document(TARGET, "OWN").dynamic(new FluentDynamic()), "ownText").get());
				repository.putView(customer, own, view("edit", "OwnAction"));
			}
			LookupDescription lookup = new LookupDescription();
			lookup.setBinding("topLink");
			lookup.setDescriptionBinding(Bean.BIZ_KEY);
			lookup.setModelName("targets");

			assertAll(() -> assertValidation(true, grid(blurb("{targetText}"))),
						() -> assertValidation(false, grid(blurb("{ownText}"))),
						() -> assertValidation(true, grid(link("RelatedAction"))),
						() -> assertValidation(false, grid(link("OwnAction"))),
						() -> assertValidation(true, form(lookup)));
		});
	}

	/** Validates the edit view of the document at the bottom, with a widget, for the generation of the domain. */
	private void assertValidation(boolean valid, SerializableMetaData widget) {
		ViewMetaData metaData = view("edit");
		metaData.getContained().add(widget);
		repository.putView(customer, bottom, metaData);
		View view = bottom.getView(UXUI, customer, "edit");
		if (valid) {
			repository.validateViewForGenerateDomain(customer, bottom, view, UXUI);
		}
		else {
			assertThrows(MetaDataException.class, () -> repository.validateViewForGenerateDomain(customer, bottom, view, UXUI));
		}
	}

	/** Makes a grid of the inherited collection with a column of a widget. */
	private static DataGrid grid(MetaData widget) {
		DataGridContainerColumn column = new DataGridContainerColumn();
		column.getWidgets().add(widget);
		DataGrid result = new DataGrid();
		result.setBinding("topLinks");
		result.getColumns().add(column);
		return result;
	}

	private static Blurb blurb(String markup) {
		Blurb result = new Blurb();
		result.setMarkup(markup);
		return result;
	}

	/** Makes a link to an action of the edit view of a grid's row. */
	private static Link link(String actionName) {
		ActionReference reference = new ActionReference();
		reference.setActionName(actionName);
		Link result = new Link();
		result.setValue(actionName);
		result.setReference(reference);
		return result;
	}

	private static Form form(LookupDescription lookup) {
		FormItem item = new FormItem();
		item.setWidget(lookup);
		FormRow row = new FormRow();
		row.getItems().add(item);
		Form result = new Form();
		result.getColumns().add(new FormColumn());
		result.getRows().add(row);
		return result;
	}

	/** A list model of the document related, that is no document's of the hierarchy. */
	public static class TargetModel extends InMemoryListModel<Bean> {
		@Override
		public void postConstruct(Customer customer, boolean runtime) {
			Module module = customer.getModule("admin");
			setDrivingDocument(module, module.getDocument(customer, TARGET));
			super.postConstruct(customer, runtime);
		}

		@Override
		public List<Bean> getRows() {
			return List.of();
		}

		@Override
		public String getDescription() {
			return TARGET;
		}

		@Override
		public List<MetaDataQueryColumn> getColumns() {
			return List.of();
		}

		@Override
		public Bean update(String bizId, SortedMap<String, Object> properties) {
			throw new UnsupportedOperationException();
		}

		@Override
		public void remove(String bizId) {
			throw new UnsupportedOperationException();
		}
	}

	/** The completion of a binding through an inherited relation offers the attributes of the document related. */
	@Test
	void aBindingIsCompletedWithTheAttributesOfTheDocumentRelated() {
		withEachOfTheNames(names -> {
			related(names);
			if (names == Names.ITS_OWN) {
				repository.putDocument(test, text(document(TARGET, "OWN").dynamic(new FluentDynamic()), "ownText").get());
			}

			List<String> completions = new BindingExpressionEvaluator().completeWithoutPrefixOrSuffix("topLink.", customer, test, bottom);

			assertTrue(completions.contains("topLink.targetText"), completions::toString);
			assertFalse(completions.contains("topLink.ownText"), completions::toString);
		});
	}

	/**
	 * A sortable column of a query, through an inherited relation, is validated by the persistence of the document related, as
	 * a binding through a document that is not persistent cannot be sorted.
	 */
	@Test
	void aQueryIsValidatedByThePersistenceOfTheDocumentRelated() {
		withEachOfTheNames(names -> {
			related(names);
			putQuery();

			repository.validateModuleForGenerateDomain(customer, test);
		});
	}

	/** A sortable column of a query is not valid through a document related that is not persistent, though another of its name is. */
	@Test
	void aQueryThroughADocumentRelatedThatIsNotPersistentIsNotValid() {
		withEachOfTheNames(names -> {
			related(names);
			FluentDocument transientTarget = text(document(TARGET, "ADM").dynamic(new FluentDynamic()), "targetText").addAssociation(association("deepLink", DEEP));
			transientTarget.get().setPersistent(null);
			repository.putDocument(admin, transientTarget.get());
			if (names == Names.ITS_OWN) {
				repository.putDocument(test, text(document(TARGET, "OWN").dynamic(new FluentDynamic()), "targetText").addAssociation(association("deepLink", DEEP)).get());
			}
			putQuery();

			MetaDataException e = assertThrows(MetaDataException.class, () -> repository.validateModuleForGenerateDomain(customer, test));
			assertTrue(e.getMessage().contains("transient"), e::getMessage);
		});
	}

	/** Puts a query of the document at the bottom, with a sortable column through its inherited association and the one of the document related, into the test module. */
	private void putQuery() {
		MetaDataQueryDefinitionImpl query = new MetaDataQueryDefinitionImpl();
		query.setName("qHierarchy");
		query.setDescription("qHierarchy");
		query.setDocumentName(BOTTOM);
		query.setOwningModule(test);
		MetaDataQueryProjectedColumnImpl column = new MetaDataQueryProjectedColumnImpl();
		column.setBinding("topLink.deepLink.deepText");
		query.getColumns().add(column);
		((ModuleImpl) test).putQuery(query);
	}

	/**
	 * The client generators' grids are of the documents that their relations are to: one inherited by the document at the bottom,
	 * and one of a document of another module than the view's.
	 */
	@Test
	void aClientGridIsOfTheDocumentRelated() {
		withEachOfTheNames(names -> {
			dynamicHierarchy(names, new FluentDynamic());
			repository.putDocument(admin, text(document(TARGET, "ADM").dynamic(new FluentDynamic()), "targetText")
					.addAssociation(association("deepLink", DEEP))
					.addCollection(new FluentCollection().name("deepLinks").displayName("Deep Links").documentName(DEEP)
											.type(CollectionType.aggregation).minCardinality(0)).get());
			ViewMetaData view = view("edit");
			for (String binding : new String[] {"topLinks", "topLink.deepLinks"}) {
				DataGrid grid = new DataGrid();
				grid.setBinding(binding);
				view.getContained().add(grid);
			}
			repository.putView(customer, bottom, view);
			AliasRenderer renderer = new AliasRenderer(this);

			renderer.visit();

			assertEquals(List.of(TARGET, DEEP), renderer.aliases);
		});
	}

	/** A client renderer of the edit view of the document at the bottom that keeps the document alias of each grid. */
	private static final class AliasRenderer extends ClientViewRenderer {
		private final List<String> aliases = new ArrayList<>();

		private AliasRenderer(DocumentHierarchyRelatedH2Test hierarchy) {
			super(CORE.getUser(), hierarchy.test, hierarchy.bottom, hierarchy.bottom.getView(UXUI, hierarchy.customer, "edit"), UXUI);
			FlutterComponentRenderer components = new FlutterComponentRenderer(new TreeSet<>(), "") {
				@Override
				public RenderedComponent addDataGridActionColumn(RenderedComponent component,
																	RenderedComponent current,
																	DataGrid grid,
																	String dataWidgetVar,
																	String gridColumnExpression,
																	String singularDocumentAlias,
																	boolean inline) {
					aliases.add(singularDocumentAlias);
					return current;
				}
			};
			components.setUserAgentType(UserAgentType.desktop);
			FlutterLayoutRenderer layouts = new FlutterLayoutRenderer(new TreeSet<>());
			layouts.setUserAgentType(UserAgentType.desktop);
			setRenderers(components, layouts);
		}
	}

	/**
	 * A SAIL script generated for a view has a new row in the grid of an inherited collection when the user can create the
	 * document related, and not when the user can create only the other document of its name.
	 */
	@Test
	void aSAILNewRowIsGeneratedByThePrivilegesOnTheDocumentRelated() {
		withEachOfTheNames(names -> {
			dynamicHierarchy(names, new FluentDynamic());
			ViewMetaData view = view("edit");
			DataGrid grid = new DataGrid();
			grid.setBinding("topLinks");
			view.getContained().add(grid);
			repository.putView(customer, bottom, view);

			assertAll(() -> assertEquals(List.of("topLinks"), newRows(admin)),
						// not by a privilege on another document of the name, or on none
						() -> assertEquals(List.of(), newRows(test)));
		});
	}

	/** Generates the populate steps of the edit view of the document at the bottom for a user who can create documents of the name related in a module, and names the grids that have a New. */
	private List<String> newRows(Module privilegeModule) throws Exception {
		DocumentPrivilege privilege = new DocumentPrivilege();
		privilege.setName(TARGET);
		privilege.setPermission(DocumentPermission.CRUDC);
		RoleImpl role = new RoleImpl();
		role.setName("Hierarchy");
		role.setOwningModule(privilegeModule);
		role.getPrivileges().add(privilege);
		UserImpl user = new UserImpl();
		user.setCustomerName(CUSTOMER);
		user.setName("fred");
		user.setId("fred");
		user.addRole(role);
		Class<?> type = Class.forName("org.skyve.impl.generate.sail.GenerateViewVisitor");
		Constructor<?> constructor = type.getDeclaredConstructor(User.class, Customer.class, Module.class, Document.class, String.class);
		constructor.setAccessible(true);
		ViewVisitor visitor = (ViewVisitor) constructor.newInstance(user, customer, test, bottom, UXUI);

		visitor.visit();

		Method steps = type.getDeclaredMethod("getPopulateSteps");
		steps.setAccessible(true);
		List<String> result = new ArrayList<>();
		for (Object step : (List<?>) steps.invoke(visitor)) {
			if (step instanceof DataGridNew nu) {
				result.add(nu.getBinding());
			}
		}
		return result;
	}

	/**
	 * The SAIL locator of a cell of an inline grid of an inherited collection is of the attribute of the document related: a
	 * date's text field, and not another document's attribute of the name.
	 */
	@Test
	void aSAILCellIsOfTheAttributeOfTheDocumentRelated() {
		withEachOfTheNames(names -> {
			dynamicHierarchy(names, new FluentDynamic());
			repository.putDocument(admin, text(document(TARGET, "ADM").dynamic(new FluentDynamic()), "targetText")
					.addAttribute(new FluentDate().name(TARGET_DATE).displayName(TARGET_DATE)).get());
			if (names == Names.ITS_OWN) {
				repository.putDocument(test, document(TARGET, "OWN").dynamic(new FluentDynamic())
												.addAttribute(new FluentBoolean().name(TARGET_DATE).displayName(TARGET_DATE)).get());
			}
			ViewMetaData metaData = view("edit");
			DataGridBoundColumn column = new DataGridBoundColumn();
			column.setBinding(TARGET_DATE);
			DataGrid grid = new DataGrid();
			grid.setBinding("topLinks");
			grid.setInline(Boolean.TRUE);
			grid.getColumns().add(column);
			metaData.getContained().add(grid);
			repository.putView(customer, bottom, metaData);
			SmartClientAutomationContext context = new SmartClientAutomationContext();

			new SmartClientSAILViewVisitor(CORE.getUser(), test, bottom, bottom.getView(UXUI, customer, "edit"), UXUI, context).visit();

			List<Locator> locators = Objects.requireNonNull(context.getLocators("topLinks." + TARGET_DATE));
			assertEquals(InputType.TEXT, locators.get(0).getInputType(), locators::toString);
			assertTrue(locators.get(0).getLocator().contains("dateTextField"), locators::toString);
		});
	}

	/**
	 * PrimeFaces SAIL execution pushes the edit view of the document that a relation is to, for a zoom in and a grid's New:
	 * one inherited by the document at the bottom, and one of the document related, which is of another module.
	 */
	@Test
	void aPrimeFacesSAILStepPushesTheDocumentRelated() {
		withEachOfTheNames(names -> {
			dynamicHierarchy(names, new FluentDynamic());
			Map<Step, String> steps = new LinkedHashMap<>();
			for (String binding : new String[] {"topLink", "topLink.deepLink"}) {
				ZoomIn zoom = new ZoomIn();
				zoom.setBinding(binding);
				steps.put(zoom, binding.endsWith("deepLink") ? DEEP : TARGET);
			}
			DataGridNew nu = new DataGridNew();
			nu.setBinding("topLinks");
			steps.put(nu, TARGET);

			assertAll(steps.entrySet().stream().map(step -> () -> {
				PushRecorder executor = new PushRecorder();
				step.getKey().execute(executor);
				assertEquals(List.of("admin." + step.getValue()), executor.pushes, step.getKey().getClass().getSimpleName());
			}));
		});
	}

	/** A PrimeFaces SAIL executor in the edit view of the document at the bottom, with no components, that keeps the edit views pushed. */
	private static final class PushRecorder extends PrimeFacesInlineWebDriverExecutor {
		private final List<String> pushes = new ArrayList<>();

		private PushRecorder() {
			super(mock(ComponentBuilder.class), mock(LayoutBuilder.class));
			PrimeFacesAutomationContext context = new PrimeFacesAutomationContext() {
				@Override
				public List<UIComponent> getFacesComponents(String identifier) {
					return List.of();
				}
			};
			context.setModuleName("test");
			context.setDocumentName(BOTTOM);
			push(context);
		}

		@Override
		public void executePushEditContext(PushEditContext push) {
			pushes.add(push.getModuleName() + '.' + push.getDocumentName());
		}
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

	/** Puts the hierarchy into the repository as {@link #related(Names)} does, with its documents dynamic, and a collection too at the top. */
	private void dynamicHierarchy(Names names, FluentDynamic bottomDynamic) {
		related(names);
		FluentDynamic dynamic = new FluentDynamic();
		repository.putDocument(admin, text(document(TOP, "ADM").dynamic(dynamic), "topText").addAssociation(association("topLink", TARGET))
				.addCollection(new FluentCollection().name("topLinks").displayName("Top Links").documentName(TARGET)
										.type(CollectionType.aggregation).minCardinality(0)).get());
		repository.putDocument(kitchensink, text(document(MIDDLE, "KIT").extendsDocument(TOP).dynamic(dynamic), "middleText").get());
		bottom = repository.putDocument(test, text(document(BOTTOM, "TEST").extendsDocument(MIDDLE).dynamic(bottomDynamic), "bottomText").get());
	}

	/**
	 * Puts another document of the name of a document related into a module: of the same attributes, so that the bindings
	 * check out, but not persistent, and of another alias.
	 */
	private void own(Module module, String name) {
		FluentDocument result = text(document(name, "OWN").singularAlias(OTHER).dynamic(new FluentDynamic()), "targetText").addText(textAttribute("deepText"));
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

	/** Makes a view with custom actions. */
	private static ViewMetaData view(String name, String... actionNames) {
		ViewMetaData result = new ViewMetaData();
		result.setName(name);
		result.setTitle(name);
		Actions actions = new Actions();
		for (String actionName : actionNames) {
			CustomAction action = new CustomAction();
			action.setClassName(actionName);
			action.setDisplayName(actionName);
			actions.getActions().add(action);
		}
		result.setActions(actions);
		return result;
	}
}
