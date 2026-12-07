package org.skyve.impl.metadata;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.ArrayList;
import java.util.Iterator;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.TreeMap;
import java.util.TreeSet;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Collectors;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.skyve.CORE;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.view.ViewImpl;
import org.skyve.impl.sail.mock.MockApplication;
import org.skyve.impl.sail.mock.MockFacesContext;
import org.skyve.impl.web.faces.pipeline.FacesViewRenderer;
import org.skyve.impl.web.faces.pipeline.component.ResponsiveComponentBuilder;
import org.skyve.impl.web.faces.pipeline.layout.ResponsiveLayoutBuilder;
import org.skyve.impl.web.faces.views.FacesView;
import org.skyve.impl.web.service.smartclient.SmartClientGeneratorServlet;
import org.skyve.impl.web.service.smartclient.SmartClientViewRenderer;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.Module.DocumentRef;
import org.skyve.metadata.user.UserAccess;
import org.skyve.metadata.view.View;
import org.skyve.metadata.view.View.ViewType;
import org.skyve.util.Binder.TargetMetaData;
import org.skyve.web.UserAgentType;

import jakarta.el.ELContext;
import jakarta.el.ELResolver;
import jakarta.el.ExpressionFactory;
import jakarta.el.StandardELContext;
import jakarta.el.ValueExpression;
import jakarta.faces.application.Application;
import jakarta.faces.component.UIComponent;
import jakarta.faces.context.FacesContext;
import modules.admin.domain.SelfRegistration;
import util.AbstractH2Test;

/**
 * Tests that the accesses that the views of the application give are the accesses that the lists and the documents that are
 * rendered in them are asked for with.
 */
class ViewAccessesH2Test extends AbstractH2Test {
	private static final String SMART_CLIENT = "desktop";
	private static final String PRIME_FACES = "external";

	private static final Pattern DEFINITION = Pattern.compile("ID:'([^']*)',modoc:'(\\w+)\\.(\\w+)'");
	private static final Pattern DATA_SOURCE = Pattern.compile("(optionDataSource|dataSource):'([^']*)'");
	private static final Pattern DATA_GRID = Pattern.compile("DataGrid\\.create\\(\\{_mod:'(\\w+)',_doc:'(\\w+)'");
	private static final Pattern ZOOM = Pattern.compile("isc\\.BizZoomIn\\.create\\(\\{name:'[^']*',binding:'([^']*)'");
	private static final Pattern LAZY_DATA_MODEL = Pattern.compile("getLazyDataModel\\('(\\w+)','(\\w+)',(?:'(\\w+)'|null),(?:'(\\w+)'|null)");

	/** A faces context whose expressions keep their text, which the mock context discards. */
	private static final class ExpressionFacesContext extends MockFacesContext {
		private final ExpressionFactory factory = ExpressionFactory.newInstance();
		private final ELContext elContext = new StandardELContext(factory);
		private final Application application = new MockApplication() {
			@Override
			public ExpressionFactory getExpressionFactory() {
				return factory;
			}
		};

		/** Creates a context whose expressions all have no value, as some charts' models are evaluated when rendered. */
		private ExpressionFacesContext() {
			((StandardELContext) elContext).addELResolver(new ELResolver() {
				@Override
				public Object getValue(ELContext context, Object base, Object property) {
					context.setPropertyResolved(true);
					return null;
				}

				@Override
				public Class<?> getType(ELContext context, Object base, Object property) {
					return null;
				}

				@Override
				public void setValue(ELContext context, Object base, Object property, Object value) {
					// nothing to do here
				}

				@Override
				public boolean isReadOnly(ELContext context, Object base, Object property) {
					return true;
				}

				@Override
				public Class<?> getCommonPropertyType(ELContext context, Object base) {
					return Object.class;
				}
			});
		}

		@Override
		public Application getApplication() {
			return application;
		}

		@Override
		public ELContext getELContext() {
			return elContext;
		}

		private static void setCurrent(FacesContext context) {
			setCurrentInstance(context);
		}
	}

	/** The accesses to lists, and those to documents. */
	private static final class Accesses {
		private final Set<String> lists = new TreeSet<>();
		private final Set<String> documents = new TreeSet<>();
	}

	/** Every view of the application gives the accesses to what SmartClient is rendered with, and what PrimeFaces is. */
	@Test
	@SuppressWarnings("static-method")
	void theAccessesOfTheApplicationsViewsAreAsRendered() {
		Customer customer = CORE.getCustomer();
		List<Executable> assertions = new ArrayList<>();
		for (Module module : customer.getModules()) {
			for (Map.Entry<String, DocumentRef> ref : module.getDocumentRefs().entrySet()) {
				// the self registration view has a label that SmartClient does not render
				if (module.getName().equals(ref.getValue().getOwningModuleName()) && (! SelfRegistration.DOCUMENT_NAME.equals(ref.getKey()))) {
					Document document = module.getDocument(customer, ref.getKey());
					for (ViewType type : new ViewType[] {ViewType.create, ViewType.edit}) {
						assertions.add(() -> assertListsAreAsRendered(customer, module, document, type.toString()));
						assertions.add(() -> assertDocumentsAreAsRendered(customer, module, document, type.toString()));
					}
				}
			}
		}
		assertTrue(assertions.size() > 200, String.valueOf(assertions.size()));
		assertAll(assertions);
	}

	/** Asserts that a view gives the accesses to the lists that it is rendered with, in SmartClient and in PrimeFaces. */
	static void assertListsAreAsRendered(Customer customer, Module module, Document document, String viewName) {
		Accesses given = given(customer, document, viewName, SMART_CLIENT);
		Accesses rendered = renderedInSmartClient(customer, module, document, viewName);
		String view = module.getName() + '.' + document.getName() + ' ' + viewName;
		assertEquals(Set.of(), without(rendered.lists, given.lists), view + " rendered in SmartClient and not given");
		// charts and maps have models too
		assertEquals(Set.of(),
						without(given.lists, rendered.lists).stream().filter(access -> ! access.startsWith("M")).collect(Collectors.toSet()),
						view + " given and not rendered in SmartClient");
		assertEquals(Set.of(),
						without(renderedInPrimeFaces(customer, module, document, viewName), given(customer, document, viewName, PRIME_FACES).lists),
						view + " rendered in PrimeFaces and not given");
		assertSameAccessesForPrimeFaces(customer, document, viewName, view);
	}

	/**
	 * Asserts that a view with no UX/UI specific view of its own gives PrimeFaces the accesses it gives SmartClient, lists and
	 * documents, so that an access given for one and not rendered is found.
	 * A view of a component that is UX/UI specific is not told from here, and any difference is left to the assertions above.
	 */
	private static void assertSameAccessesForPrimeFaces(Customer customer, Document document, String viewName, String view) {
		if ((document.getView(SMART_CLIENT, customer, viewName) instanceof ViewImpl smartClient) &&
				(document.getView(PRIME_FACES, customer, viewName) instanceof ViewImpl primeFaces) &&
				(smartClient.getOverriddenUxUiName() == null) &&
				(primeFaces.getOverriddenUxUiName() == null)) {
			Accesses smartClientGiven = given(customer, document, viewName, SMART_CLIENT);
			Accesses primeFacesGiven = given(customer, document, viewName, PRIME_FACES);
			assertAll(() -> assertEquals(smartClientGiven.lists, primeFacesGiven.lists, view + " lists given for PrimeFaces and SmartClient"),
						() -> assertEquals(smartClientGiven.documents, primeFacesGiven.documents, view + " documents given for PrimeFaces and SmartClient"));
		}
	}

	/** Asserts that a view gives the accesses to the documents that can be opened from what it is rendered with. */
	static void assertDocumentsAreAsRendered(Customer customer, Module module, Document document, String viewName) {
		assertEquals(given(customer, document, viewName, SMART_CLIENT).documents,
						renderedInSmartClient(customer, module, document, viewName).documents,
						module.getName() + '.' + document.getName() + ' ' + viewName);
	}

	private static Set<String> without(Set<String> accesses, Set<String> others) {
		Set<String> result = new TreeSet<>(accesses);
		result.removeAll(others);
		return result;
	}

	private static Accesses given(Customer customer, Document document, String viewName, String uxui) {
		Accesses result = new Accesses();
		ViewImpl view = (ViewImpl) document.getView(uxui, customer, viewName);
		for (UserAccess access : Objects.requireNonNull(view.getAccesses((CustomerImpl) customer, document, uxui))) {
			if (access.isSingular()) {
				result.documents.add(access.toString());
			}
			else if (access.isDocumentAggregate() || access.isQueryAggregate() || access.isModelAggregate()) {
				result.lists.add(access.toString());
			}
		}
		return result;
	}

	/** The access that the servers check for a document or query of a name. */
	private static String list(Customer customer, String moduleName, String documentOrQueryName) {
		return ((customer.getModule(moduleName).getMetaDataQuery(documentOrQueryName) == null) ?
					UserAccess.documentAggregate(moduleName, documentOrQueryName) :
					UserAccess.queryAggregate(moduleName, documentOrQueryName)).toString();
	}

	/** Returns the accesses that the list servlet checks for the data sources of a view, and those to the documents that it can open. */
	private static Accesses renderedInSmartClient(Customer customer, Module module, Document document, String viewName) {
		View view = document.getView(SMART_CLIENT, customer, viewName);
		SmartClientViewRenderer renderer = SmartClientGeneratorServlet.newRenderer(CORE.getUser(),
																					module,
																					document,
																					view,
																					SMART_CLIENT,
																					false);
		renderer.visit();
		String code = renderer.getCode().toString();
		// The definitions of the data sources are first. The lookups in them filter columns, which a view does not give access to.
		int start = code.indexOf("var " + view.getName() + '=');
		Map<String, String> dataSourceDocuments = new TreeMap<>();
		Matcher definitions = DEFINITION.matcher(code.substring(0, start));
		while (definitions.find()) {
			dataSourceDocuments.put(definitions.group(1), UserAccess.singular(definitions.group(2), definitions.group(3)).toString());
		}

		Accesses result = new Accesses();
		String widgets = code.substring(start);
		Matcher dataSources = DATA_SOURCE.matcher(widgets);
		while (dataSources.find()) {
			String dataSource = dataSources.group(2);
			String[] tokens = dataSource.split("_");
			result.lists.add(dataSource.contains("__") ?
								UserAccess.modelAggregate(tokens[0], tokens[1], tokens[3]).toString() :
								list(customer, tokens[0], tokens[1]));
			// what a lookup is of can be opened, unless it cannot be edited or is in a grid
			if ("optionDataSource".equals(dataSources.group(1)) &&
					(! widgets.startsWith("editorProperties:{", dataSources.start() - "editorProperties:{".length()))) {
				int editable = widgets.indexOf("editable:", dataSources.end());
				if (widgets.startsWith("editable:true", editable)) {
					result.documents.add(dataSourceDocuments.get(dataSource));
				}
			}
		}
		String[] grids = widgets.split("isc\\.Biz(?=(?:Data|List)Grid\\.create)");
		for (int i = 1; i < grids.length; i++) {
			String grid = grids[i].substring(0, grids[i].indexOf("_view:view})"));
			if (! (grid.contains("isRepeater:true") || (grid.contains("showAdd:false") && grid.contains("showZoom:false")))) {
				Matcher dataGrid = DATA_GRID.matcher(grid);
				Matcher dataSource = DATA_SOURCE.matcher(grid);
				if (dataGrid.lookingAt()) {
					result.documents.add(UserAccess.singular(dataGrid.group(1), dataGrid.group(2)).toString());
				}
				else if (dataSource.find()) {
					result.documents.add(dataSourceDocuments.get(dataSource.group(2)));
				}
			}
		}
		Matcher zooms = ZOOM.matcher(widgets);
		while (zooms.find()) {
			TargetMetaData target = BindUtil.getMetaDataForBinding(customer, module, document, zooms.group(1));
			Document zoomed = target.getDocument().getRelatedDocument(customer, Objects.requireNonNull(target.getAttribute()).getName());
			result.documents.add(UserAccess.singular(zoomed.getOwningModuleName(), zoomed.getName()).toString());
		}
		return result;
	}

	/** Returns the accesses that the lists and the lookups of a view are asked for with. */
	private static Set<String> renderedInPrimeFaces(Customer customer, Module module, Document document, String viewName) {
		Set<String> result = new TreeSet<>();
		try (ExpressionFacesContext context = new ExpressionFacesContext()) {
			ExpressionFacesContext.setCurrent(context);
			ResponsiveComponentBuilder componentBuilder = new ResponsiveComponentBuilder();
			ResponsiveLayoutBuilder layoutBuilder = new ResponsiveLayoutBuilder();
			FacesView managedBean = new FacesView();
			componentBuilder.setUserAgentType(UserAgentType.desktop);
			layoutBuilder.setUserAgentType(UserAgentType.desktop);
			componentBuilder.setSAILManagedBean(managedBean);
			layoutBuilder.setSAILManagedBean(managedBean);
			FacesViewRenderer renderer = new FacesViewRenderer(CORE.getUser(),
																module,
																document,
																document.getView(PRIME_FACES, customer, viewName),
																PRIME_FACES,
																null,
																componentBuilder,
																layoutBuilder);
			renderer.visit();
			addLists(customer, renderer.getFacesView(), result);
			UIComponent sidebar = renderer.getSidebar();
			if (sidebar != null) {
				addLists(customer, sidebar, result);
			}
		}
		finally {
			ExpressionFacesContext.setCurrent(null);
		}
		return result;
	}

	private static void addLists(Customer customer, UIComponent component, Set<String> result) {
		Map<String, Object> attributes = component.getAttributes();
		String moduleName = (String) attributes.get("module");
		if (moduleName != null) { // a lookup
			String modelName = (String) attributes.get("model");
			result.add((modelName == null) ?
						list(customer, moduleName, (String) attributes.get("query")) :
						UserAccess.modelAggregate(moduleName, (String) attributes.get("document"), modelName).toString());
		}
		ValueExpression value = component.getValueExpression("value");
		Matcher model = LAZY_DATA_MODEL.matcher((value == null) ? "" : value.getExpressionString());
		if (model.find()) { // a list grid or repeater
			result.add((model.group(4) == null) ?
						list(customer, model.group(1), Objects.requireNonNullElse(model.group(3), model.group(2))) :
						UserAccess.modelAggregate(model.group(1), model.group(2), model.group(4)).toString());
		}
		Iterator<UIComponent> children = component.getFacetsAndChildren();
		while (children.hasNext()) {
			addLists(customer, children.next(), result);
		}
	}
}
