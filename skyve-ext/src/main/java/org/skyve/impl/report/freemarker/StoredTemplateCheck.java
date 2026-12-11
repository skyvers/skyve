package org.skyve.impl.report.freemarker;

import java.io.IOException;
import java.io.StringReader;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.Collections;
import java.util.IdentityHashMap;
import java.util.List;
import java.util.Set;

import org.skyve.metadata.controller.AllowedMethods;

import freemarker.cache.TemplateConfigurationFactoryException;
import freemarker.core.ParseException;
import freemarker.core.TemplateConfiguration;
import freemarker.core.TemplateElement;
import freemarker.core.TemplateObject;
import freemarker.core._CoreAPI;
import freemarker.template.Configuration;
import freemarker.template.Template;
import jakarta.annotation.Nonnull;

/**
 * Finds, without rendering, what a template stored as data uses that {@link StoredTemplateMemberAccessPolicy} and the
 * stored configuration refuse. See {@link FreemarkerReportUtil#refusedMembers(String, String)} for what it finds and
 * what it cannot.
 *
 * <p>It walks the tree FreeMarker's own parser builds, so it reads the template exactly as FreeMarker does. FreeMarker
 * exposes the expressions under a tree node only through package-private methods of <code>TemplateObject</code>
 * (<code>getParameterCount</code>, <code>getParameterValue</code> and <code>getNodeTypeSymbol</code>), the same ones its
 * own tree dump uses, so they are called by reflection. If a FreeMarker upgrade removes them, every check fails with
 * an {@link IllegalStateException} rather than passing a template.
 */
@SuppressWarnings("deprecation") // FreeMarker marks its template tree internal API, which this check reads on purpose
final class StoredTemplateCheck {
	/** The node type symbol of a method call, <code>x(...)</code>. */
	private static final String METHOD_CALL = "...(...)";
	/** The node type symbol of a member read after a dot, <code>x.name</code>. */
	private static final String DOT = ".";
	/** The node type symbol of a member read by key, <code>x[key]</code>. */
	private static final String DYNAMIC_KEY = "...[...]";
	/** The node type symbol of the <code>?new</code> built-in. */
	private static final String NEW = "?new";
	/** The node type symbol of the <code>?api</code> built-in. */
	private static final String API = "?api";

	/** <code>TemplateObject.getParameterCount()</code>: how many expressions and values a node has. */
	private static final Method PARAMETER_COUNT = treeMethod("getParameterCount");
	/** <code>TemplateObject.getParameterValue(int)</code>: one of a node's expressions or values. */
	private static final Method PARAMETER_VALUE = treeMethod("getParameterValue", int.class);
	/** <code>TemplateObject.getNodeTypeSymbol()</code>: what kind of node it is. */
	private static final Method NODE_TYPE_SYMBOL = treeMethod("getNodeTypeSymbol");

	/** The template's name, for the messages. */
	private final String templateName;
	/** The method names applications allow, read once per check. */
	private final Set<String> allowedMethodNames = AllowedMethods.allowedMethodNames();
	/** The problems found, in order. */
	private final List<String> problems = new ArrayList<>();
	/** The nodes already checked, by identity. */
	private final Set<Object> visited = Collections.newSetFromMap(new IdentityHashMap<>());

	/**
	 * Creates a check of one template.
	 */
	private StoredTemplateCheck(@Nonnull String templateName) {
		this.templateName = templateName;
	}

	/**
	 * Parses the template, as the stored configuration would, and lists what it uses that is refused.
	 *
	 * @param templateName	The template's name, for the messages.
	 * @param templateText	The template's text.
	 * @param configuration	The configuration of stored templates, whose parser settings are used.
	 * @return	One message per problem, in the order found; empty when nothing is found.
	 */
	static @Nonnull List<String> check(@Nonnull String templateName, @Nonnull String templateText, @Nonnull Configuration configuration) {
		StoredTemplateCheck check = new StoredTemplateCheck(templateName);
		Template template;
		try {
			// parse as the template cache would, with the template configuration its name gives (the output format)
			TemplateConfiguration templateConfiguration = configuration.getTemplateConfigurations().get(templateName, templateText);
			template = new Template(templateName, null, new StringReader(templateText), configuration, templateConfiguration, null);
		}
		catch (ParseException e) {
			check.problems.add(String.format("%s at line %d, column %d: the template does not parse: %s",
												templateName,
												Integer.valueOf(e.getLineNumber()),
												Integer.valueOf(e.getColumnNumber()),
												e.getEditorMessage()));
			return check.problems;
		}
		catch (IOException | TemplateConfigurationFactoryException e) {
			// a StringReader does not fail, and Skyve's template configuration factories do not throw
			throw new IllegalStateException(e);
		}
		check.visit(template.getRootTreeNode());
		return check.problems;
	}

	/**
	 * Checks a tree node, its expressions, and its child elements. Values that are not tree nodes are names, operators
	 * and other text or numbers, which are ignored: FreeMarker gives every expression of a node, method arguments,
	 * list items and named macro arguments included, as a parameter of its own.
	 */
	private void visit(Object value) {
		if ((value instanceof TemplateObject node) && visited.add(node)) {
			checkNode(node);
			int count = ((Integer) invoke(PARAMETER_COUNT, node)).intValue();
			for (int i = 0; i < count; i++) {
				visit(invoke(PARAMETER_VALUE, node, Integer.valueOf(i)));
			}
			if (node instanceof TemplateElement element) {
				int children = element.getChildCount();
				for (int i = 0; i < children; i++) {
					visit(_CoreAPI.getChildElement(element, i));
				}
			}
		}
	}

	/**
	 * Records a problem when the node is a method call that cannot be allowed, or a refused built-in.
	 */
	private void checkNode(@Nonnull TemplateObject node) {
		String symbol = (String) invoke(NODE_TYPE_SYMBOL, node);
		if (METHOD_CALL.equals(symbol)) {
			Object callee = invoke(PARAMETER_VALUE, node, Integer.valueOf(0));
			if (callee instanceof TemplateObject target) {
				String targetSymbol = (String) invoke(NODE_TYPE_SYMBOL, target);
				if (DOT.equals(targetSymbol)) {
					String name = (String) invoke(PARAMETER_VALUE, target, Integer.valueOf(1));
					if (! mayBeAllowed(name)) {
						add(node, "calls the method " + name + "(), which a stored report template may not call. " +
										"It may read bean properties, and call a method an application allows with " +
										"AllowedMethods.allow() in Customisations.registerAllowedMethods()");
					}
				}
				else if (DYNAMIC_KEY.equals(targetSymbol)) {
					add(node, "calls a method named by an expression, " + target.getSource() +
									", which cannot be checked. Name the method after a dot");
				}
			}
		}
		else if (NEW.equals(symbol)) {
			add(node, "uses ?new, which cannot create objects in a report template");
		}
		else if (API.equals(symbol)) {
			add(node, "uses ?api, which is off in stored report templates");
		}
	}

	/**
	 * Determines whether a method of that name may be allowed on some class: a getter name, the generic
	 * <code>get</code> of a dyna bean, or a name an application allows.
	 */
	private boolean mayBeAllowed(@Nonnull String name) {
		return (name.startsWith("get") || (name.startsWith("is") && (name.length() > 2)) || allowedMethodNames.contains(name));
	}

	/**
	 * Adds a problem at the node's position.
	 */
	private void add(@Nonnull TemplateObject node, @Nonnull String message) {
		problems.add(String.format("%s at line %d, column %d: %s",
									templateName,
									Integer.valueOf(node.getBeginLine()),
									Integer.valueOf(node.getBeginColumn()),
									message));
	}

	/**
	 * Returns a package-private method of <code>TemplateObject</code>, made accessible.
	 *
	 * @param name	The method's name.
	 * @param parameterTypes	Its parameter types.
	 * @return	The method.
	 * @throws IllegalStateException	When this FreeMarker version has no such method.
	 */
	static @Nonnull Method treeMethod(@Nonnull String name, @Nonnull Class<?>... parameterTypes) {
		try {
			Method result = TemplateObject.class.getDeclaredMethod(name, parameterTypes);
			result.setAccessible(true); // NOSONAR java:S3011 FreeMarker has no public way to read a node's expressions
			return result;
		}
		catch (NoSuchMethodException e) {
			throw new IllegalStateException("This FreeMarker version cannot be checked for stored report templates", e);
		}
	}

	/**
	 * Calls one of the reflected methods.
	 *
	 * @param method	The method.
	 * @param target	The object to call it on.
	 * @param arguments	Its arguments.
	 * @return	What it returns.
	 * @throws IllegalStateException	When it cannot be called or throws.
	 */
	static Object invoke(@Nonnull Method method, @Nonnull Object target, Object... arguments) {
		try {
			return method.invoke(target, arguments);
		}
		catch (IllegalAccessException | InvocationTargetException e) {
			throw new IllegalStateException("Cannot read the FreeMarker template tree", e);
		}
	}
}
