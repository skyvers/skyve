package org.skyve.impl.report.freemarker;

import java.io.IOException;
import java.io.StringReader;
import java.lang.reflect.Field;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.HashSet;
import java.util.IdentityHashMap;
import java.util.List;
import java.util.Objects;
import java.util.Set;

import org.skyve.metadata.controller.AllowedMethods;

import freemarker.cache.TemplateConfigurationFactoryException;
import freemarker.core.OutputFormat;
import freemarker.core.ParseException;
import freemarker.core.ParserConfiguration;
import freemarker.core.TemplateElement;
import freemarker.core.TemplateObject;
import freemarker.core._CoreAPI;
import freemarker.core._ParserConfigurationWithInheritedFormat;
import freemarker.template.Configuration;
import freemarker.template.Template;
import freemarker.template.TemplateScalarModel;
import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Finds, without rendering, what a template stored as data uses that {@link StoredTemplateMemberAccessPolicy} and the
 * stored configuration refuse. See {@link FreemarkerReportUtil#refusedMembers(String, String)} for what it finds and
 * what it cannot.
 *
 * <p>It walks the tree FreeMarker's own parser builds, so it reads the template exactly as FreeMarker does. FreeMarker
 * exposes the expressions under a tree node only through package-private methods of <code>TemplateObject</code>
 * (<code>getParameterCount</code>, <code>getParameterValue</code> and <code>getNodeTypeSymbol</code>), the same ones its
 * own tree dump uses, so they are called by reflection. If a FreeMarker upgrade removes them, every check fails with
 * an {@link IllegalStateException} rather than passing a template: the failure is kept when the class loads, and thrown
 * afresh by each check.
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
	/** The node type symbol of the <code>?interpret</code> built-in. */
	private static final String INTERPRET = "?interpret";
	/** The class of the built-ins bound to the output format in effect where they are, <code>?interpret</code> among them. */
	private static final String FORMAT_BOUND_BUILT_IN_CLASS = "freemarker.core.OutputFormatBoundBuiltIn";
	/** The node type symbol of an expression in parentheses, <code>(x)</code>. */
	private static final String PARENTHESES = "(...)";
	/** The class of one variable's assignment, <code>&lt;#assign g = x&gt;</code>, also of #global and #local. */
	private static final String ASSIGNMENT_CLASS = "freemarker.core.Assignment";
	/** The name of a dyna bean's generic get, <code>row.get('name')</code>. */
	private static final String GENERIC_GET = "get";
	/** The node type symbol of the <code>#import</code> directive. */
	private static final String IMPORT = "#import";
	/** The class of a plain name in an expression, such as <code>f</code> in <code>f.money()</code>. */
	private static final String IDENTIFIER_CLASS = "freemarker.core.Identifier";
	/** The class of a string literal, such as <code>"text"</code>, <code>'text'</code> or <code>r"text"</code>. */
	private static final String STRING_LITERAL_CLASS = "freemarker.core.StringLiteral";
	/** The node type symbol of a user-defined directive call, <code>&lt;@name ...&gt;</code>. */
	private static final String DIRECTIVE_CALL = "@";
	/** The name of Skyve's directive whose {@code expression} parameter is a message of expressions. */
	private static final String FORMAT_DIRECTIVE = "format";
	/** The name of the <code>&lt;@format&gt;</code> directive's parameter that holds a message. */
	private static final String EXPRESSION_PARAMETER = "expression";

	/**
	 * The package-private methods of <code>TemplateObject</code> the check reads the tree with, or why this FreeMarker
	 * version has none.
	 *
	 * @param parameterCount	<code>getParameterCount()</code>: how many expressions and values a node has.
	 * @param parameterValue	<code>getParameterValue(int)</code>: one of a node's expressions or values.
	 * @param nodeTypeSymbol	<code>getNodeTypeSymbol()</code>: what kind of node it is.
	 * @param failure	Why the methods could not be found, or null when they were.
	 */
	record TreeAccess(@Nullable Method parameterCount,
						@Nullable Method parameterValue,
						@Nullable Method nodeTypeSymbol,
						@Nullable IllegalStateException failure) {
		/**
		 * Finds the methods, keeping the failure instead of throwing it, so that a class initialiser never fails.
		 *
		 * @param countName	The name of the parameter count method.
		 * @param valueName	The name of the parameter value method, which takes an <code>int</code>.
		 * @param symbolName	The name of the node type symbol method.
		 * @return	The methods, or the failure.
		 */
		static @Nonnull TreeAccess load(@Nonnull String countName, @Nonnull String valueName, @Nonnull String symbolName) {
			try {
				return new TreeAccess(treeMethod(countName), treeMethod(valueName, int.class), treeMethod(symbolName), null);
			}
			catch (IllegalStateException e) {
				return new TreeAccess(null, null, null, e);
			}
		}
	}

	/** How the tree is read, found once when the class loads. */
	private static final TreeAccess TREE = TreeAccess.load("getParameterCount", "getParameterValue", "getNodeTypeSymbol");
	/** <code>TemplateScalarModel.getAsString()</code>, which gives a string literal's text. */
	private static final Method SCALAR_TEXT = Arrays.stream(TemplateScalarModel.class.getMethods())
														.filter(m -> "getAsString".equals(m.getName()))
														.findFirst()
														.orElseThrow();

	/** <code>TemplateObject.getParameterCount()</code>. */
	private final Method parameterCount;
	/** <code>TemplateObject.getParameterValue(int)</code>. */
	private final Method parameterValue;
	/** <code>TemplateObject.getNodeTypeSymbol()</code>. */
	private final Method nodeTypeSymbol;
	/** How the tree is read, for a template that <code>?interpret</code> runs. */
	private final TreeAccess treeAccess;
	/** The configuration of stored templates, whose parser settings are used. */
	private final Configuration configuration;
	/** The template's name, for the messages. */
	private final String templateName;
	/** The method names applications allow, read once per check. */
	private final Set<String> allowedMethodNames = AllowedMethods.allowedMethodNames();
	/** The problems found, in order. */
	private final List<String> problems = new ArrayList<>();
	/** The nodes already walked, by identity. */
	private final Set<Object> visited = Collections.newSetFromMap(new IdentityHashMap<>());
	/** The nodes walked, in order, to check once the walk is done. */
	private final List<TemplateObject> nodes = new ArrayList<>();
	/** The namespace names the template binds with <code>#import</code>, and those of the template it runs in. */
	private final Set<String> importedNamespaces;
	/**
	 * The variable names assigned a <code>get</code> method, <code>&lt;#assign g = row.get&gt;</code>, as the check
	 * reaches each node in the text's order, starting from those of the template it runs in.
	 */
	private final Set<String> getAliases;
	/** The <code>expression</code> of each <code>&lt;@format&gt;</code> directive given as a string literal, in order. */
	private final List<String> formatExpressions = new ArrayList<>();

	/**
	 * Creates a check of one template, which starts knowing the names the template it runs in binds.
	 */
	private StoredTemplateCheck(@Nonnull String templateName,
									@Nonnull Configuration configuration,
									@Nonnull TreeAccess treeAccess,
									@Nonnull Set<String> importedNamespaces,
									@Nonnull Set<String> getAliases) {
		this.templateName = templateName;
		this.configuration = configuration;
		this.treeAccess = treeAccess;
		// create checked that the methods were found
		this.parameterCount = Objects.requireNonNull(treeAccess.parameterCount());
		this.parameterValue = Objects.requireNonNull(treeAccess.parameterValue());
		this.nodeTypeSymbol = Objects.requireNonNull(treeAccess.nodeTypeSymbol());
		this.importedNamespaces = new HashSet<>(importedNamespaces);
		this.getAliases = new HashSet<>(getAliases);
	}

	/**
	 * Creates a check of one template, reading the tree with the methods given.
	 *
	 * @param templateName	The template's name, for the messages.
	 * @param configuration	The configuration of stored templates.
	 * @param tree	The methods to read the tree with.
	 * @param importedNamespaces	The namespace names the template it runs in binds with <code>#import</code>.
	 * @param getAliases	The variable names the template it runs in has assigned a <code>get</code> method.
	 * @return	The check.
	 * @throws IllegalStateException	When the methods were not found.
	 */
	private static @Nonnull StoredTemplateCheck create(@Nonnull String templateName,
															@Nonnull Configuration configuration,
															@Nonnull TreeAccess tree,
															@Nonnull Set<String> importedNamespaces,
															@Nonnull Set<String> getAliases) {
		if ((tree.parameterCount() == null) || (tree.parameterValue() == null) || (tree.nodeTypeSymbol() == null)) {
			throw new IllegalStateException("This FreeMarker version cannot be checked for stored report templates", tree.failure());
		}
		return new StoredTemplateCheck(templateName, configuration, tree, importedNamespaces, getAliases);
	}

	/**
	 * Parses the template, as the stored configuration would, and lists what it uses that is refused.
	 *
	 * @param templateName	The template's name, for the messages.
	 * @param templateText	The template's text.
	 * @param configuration	The configuration of stored templates, whose parser settings are used.
	 * @return	One message per problem, in the order found; empty when nothing is found.
	 * @throws IllegalStateException	When this FreeMarker version cannot be checked, on every call.
	 */
	static @Nonnull List<String> check(@Nonnull String templateName, @Nonnull String templateText, @Nonnull Configuration configuration) {
		return check(templateName, templateText, configuration, TREE);
	}

	/**
	 * Parses the template, as the stored configuration would, and lists what it uses that is refused, reading the tree
	 * with the methods given.
	 *
	 * @param templateName	The template's name, for the messages.
	 * @param templateText	The template's text.
	 * @param configuration	The configuration of stored templates, whose parser settings are used.
	 * @param tree	The methods to read the tree with.
	 * @return	One message per problem, in the order found; empty when nothing is found.
	 * @throws IllegalStateException	When the methods were not found, on every call.
	 */
	static @Nonnull List<String> check(@Nonnull String templateName,
										@Nonnull String templateText,
										@Nonnull Configuration configuration,
										@Nonnull TreeAccess tree) {
		return run(templateName, templateText, configuration, tree).problems;
	}

	/**
	 * Parses the template, as the stored configuration would, and returns the <code>expression</code> parameter of each
	 * <code>&lt;@format&gt;</code> directive given as a string literal, as the template has it: between its quotes, a
	 * FreeMarker escape in it not undone. A directive in a comment or in <code>#noparse</code> is not one; a directive in
	 * the text <code>?interpret</code> runs is one when that text is a string literal without interpolations.
	 *
	 * @param templateName	The template's name, which picks its template configuration.
	 * @param templateText	The template's text.
	 * @param configuration	The configuration of stored templates, whose parser settings are used.
	 * @return	The parameters' texts, in order; empty when the template does not parse, which {@link #check} reports.
	 * @throws IllegalStateException	When this FreeMarker version cannot be checked, on every call.
	 */
	static @Nonnull List<String> formatExpressions(@Nonnull String templateName, @Nonnull String templateText, @Nonnull Configuration configuration) {
		return run(templateName, templateText, configuration, TREE).formatExpressions;
	}

	/**
	 * Parses the template, with the template configuration its name gives (the output format) as the template cache
	 * would, and walks its tree, checking each node.
	 *
	 * @param templateName	The template's name, for the messages and its template configuration.
	 * @param templateText	The template's text.
	 * @param configuration	The configuration of stored templates, whose parser settings are used.
	 * @param tree	The methods to read the tree with.
	 * @return	The check, with its problems and the format directives' expressions.
	 * @throws IllegalStateException	When the methods were not found, on every call.
	 */
	private static @Nonnull StoredTemplateCheck run(@Nonnull String templateName,
													@Nonnull String templateText,
													@Nonnull Configuration configuration,
													@Nonnull TreeAccess tree) {
		StoredTemplateCheck check = create(templateName, configuration, tree, Set.of(), Set.of());
		try {
			check.parseAndCheck(templateText, configuration.getTemplateConfigurations().get(templateName, templateText));
		}
		catch (IOException | TemplateConfigurationFactoryException e) {
			// Skyve's template configuration factories do not throw, and a template read from a string fails only to
			// parse, which parseAndCheck reports
			throw new IllegalStateException(e);
		}
		return check;
	}

	/**
	 * Parses the text with the parser configuration given and walks its tree, checking each node in the text's order.
	 *
	 * @param templateText	The text.
	 * @param parserConfiguration	The parser configuration, or null for the configuration's own.
	 * @throws IOException	Never: FreeMarker declares it for a reader that fails, and a string's reader does not.
	 */
	private void parseAndCheck(@Nonnull String templateText, @Nullable ParserConfiguration parserConfiguration) throws IOException {
		Template template;
		try {
			template = new Template(templateName, null, new StringReader(templateText), configuration, parserConfiguration, null);
		}
		catch (ParseException e) {
			problems.add(String.format("%s at line %d, column %d: the template does not parse: %s",
										templateName,
										Integer.valueOf(e.getLineNumber()),
										Integer.valueOf(e.getColumnNumber()),
										e.getEditorMessage()));
			return;
		}
		visit(template.getRootTreeNode());
		for (TemplateObject node : nodes) {
			recordAssignment(node);
			checkNode(template, node);
		}
	}

	/**
	 * Walks a tree node, its expressions, and its child elements, recording each node to check and the namespace names
	 * bound by <code>#import</code>. Values that are not tree nodes are names, operators and other text or numbers,
	 * which are ignored: FreeMarker gives every expression of a node, method arguments, list items and named macro
	 * arguments included, as a parameter of its own.
	 */
	private void visit(@Nullable Object value) {
		if ((value instanceof TemplateObject node) && visited.add(node)) {
			nodes.add(node);
			recordImport(node);
			int count = ((Integer) Objects.requireNonNull(invoke(parameterCount, node))).intValue();
			for (int i = 0; i < count; i++) {
				visit(invoke(parameterValue, node, Integer.valueOf(i)));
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
	 * Records a namespace name the node binds with <code>#import</code>, wherever it is in the template.
	 */
	private void recordImport(@Nonnull TemplateObject node) {
		if (IMPORT.equals(invoke(nodeTypeSymbol, node))) {
			// #import's parameters are the template name expression and the namespace name
			importedNamespaces.add((String) invoke(parameterValue, node, Integer.valueOf(1)));
		}
	}

	/**
	 * Follows a variable's assignment: assigned a <code>get</code> method after a dot (in parentheses or not), not on an
	 * imported namespace, <code>&lt;#assign g = row.get&gt;</code>, the variable names a get from here on; assigned
	 * anything else, it no longer does.
	 */
	private void recordAssignment(@Nonnull TemplateObject node) {
		if (ASSIGNMENT_CLASS.equals(node.getClass().getName())) {
			// an assignment's parameters are the variable name, the operator and the value
			String variable = (String) invoke(parameterValue, node, Integer.valueOf(0));
			if ((unwrap(invoke(parameterValue, node, Integer.valueOf(2))) instanceof TemplateObject assigned) &&
					DOT.equals(invoke(nodeTypeSymbol, assigned)) &&
					GENERIC_GET.equals(invoke(parameterValue, assigned, Integer.valueOf(1))) &&
					(! isImportedNamespace(invoke(parameterValue, assigned, Integer.valueOf(0))))) {
				getAliases.add(variable);
			}
			else {
				getAliases.remove(variable);
			}
		}
	}

	/**
	 * Records a problem when the node is a method call that cannot be allowed, a key a row refuses, or a refused
	 * built-in, keeps a format directive's expression, and checks the text <code>?interpret</code> runs.
	 */
	private void checkNode(@Nonnull Template template, @Nonnull TemplateObject node) throws IOException {
		String symbol = (String) invoke(nodeTypeSymbol, node);
		if (METHOD_CALL.equals(symbol)) {
			checkMethodCall(node);
		}
		else if (DYNAMIC_KEY.equals(symbol)) {
			checkKey(node, invoke(parameterValue, node, Integer.valueOf(1)));
		}
		else if (NEW.equals(symbol)) {
			add(node, "uses ?new, which cannot create objects in a report template");
		}
		else if (API.equals(symbol)) {
			add(node, "uses ?api, which is off in stored report templates");
		}
		else if (DIRECTIVE_CALL.equals(symbol)) {
			addFormatExpression(node);
		}
		else if (INTERPRET.equals(symbol)) {
			checkInterpretedText(template, node);
		}
	}

	/**
	 * Records a problem when a method call cannot be allowed, or passes <code>get</code> a key a row refuses, whether
	 * the method is named after a dot, in parentheses, <code>(row.get)('a.b')</code>, or through a variable assigned it,
	 * <code>g('a.b')</code>.
	 */
	private void checkMethodCall(@Nonnull TemplateObject node) {
		if (unwrap(invoke(parameterValue, node, Integer.valueOf(0))) instanceof TemplateObject target) {
			String targetSymbol = (String) invoke(nodeTypeSymbol, target);
			if (DOT.equals(targetSymbol)) {
				checkDotCall(node, target);
			}
			else if (DYNAMIC_KEY.equals(targetSymbol)) {
				add(node, "calls a method named by an expression, " + target.getSource() +
								", which cannot be checked. Name the method after a dot");
			}
			else if (IDENTIFIER_CLASS.equals(target.getClass().getName()) && getAliases.contains(targetSymbol)) {
				checkFirstArgument(node);
			}
		}
	}

	/**
	 * Records a problem when a method named after a dot, <code>x.name(...)</code>, cannot be allowed, or is
	 * <code>get</code> given a key a row refuses. A call on a namespace the template imports, <code>f.money(...)</code>,
	 * calls a library function, not a Java method, so it is never reported.
	 */
	private void checkDotCall(@Nonnull TemplateObject node, @Nonnull TemplateObject target) {
		if (isImportedNamespace(invoke(parameterValue, target, Integer.valueOf(0)))) {
			return;
		}
		String name = (String) Objects.requireNonNull(invoke(parameterValue, target, Integer.valueOf(1)));
		if (! mayBeAllowed(name)) {
			add(node, "calls the method " + name + "(), which a stored report template may not call. " +
							"It may read bean properties, and call a method an application allows with " +
							"AllowedMethods.allow() in Customisations.registerAllowedMethods()");
		}
		else if (GENERIC_GET.equals(name)) {
			checkFirstArgument(node);
		}
	}

	/**
	 * Checks the first argument of a call to <code>get</code> as a key a row reads.
	 */
	private void checkFirstArgument(@Nonnull TemplateObject node) {
		// a method call's parameters are the callee and then each argument
		if (((Integer) Objects.requireNonNull(invoke(parameterCount, node))).intValue() > 1) {
			checkKey(node, invoke(parameterValue, node, Integer.valueOf(1)));
		}
	}

	/**
	 * Checks the text <code>?interpret</code> runs, when it is a string literal without interpolations: its methods,
	 * keys and built-ins as this template's, and its format directives' expressions. It is parsed as FreeMarker parses
	 * it when the report runs, with this template's parser settings and the output format in effect where
	 * <code>?interpret</code> is (from the name's extension, <code>&lt;#ftl output_format&gt;</code> or an enclosing
	 * <code>&lt;#outputformat&gt;</code>), and starts knowing the namespaces this template imports and the variables it
	 * has assigned a <code>get</code>. Its problems name the position of <code>?interpret</code> and their own within
	 * the text. Text made when the report runs cannot be checked here; it is refused then, as the stored wrapper and
	 * configuration also hold for what <code>?interpret</code> runs.
	 */
	private void checkInterpretedText(@Nonnull Template template, @Nonnull TemplateObject node) throws IOException {
		// a built-in's parameters are its target and its name
		if ((unwrap(invoke(parameterValue, node, Integer.valueOf(0))) instanceof TemplateObject text) && isPlainLiteral(text)) {
			String name = String.format("%s (the text ?interpret runs at line %d, column %d)",
											templateName,
											Integer.valueOf(node.getBeginLine()),
											Integer.valueOf(node.getBeginColumn()));
			StoredTemplateCheck interpreted = create(name, configuration, treeAccess, importedNamespaces, getAliases);
			interpreted.parseAndCheck((String) Objects.requireNonNull(invoke(SCALAR_TEXT, text)), interpretedParserConfiguration(template, node));
			problems.addAll(interpreted.problems);
			formatExpressions.addAll(interpreted.formatExpressions);
		}
	}

	/**
	 * Returns the parser configuration FreeMarker parses the text of a <code>?interpret</code> with: the template's,
	 * with the output format and auto-escaping bound to the built-in where it is, when they differ.
	 *
	 * @param template	The template <code>?interpret</code> is in.
	 * @param interpret	The <code>?interpret</code> built-in.
	 * @return	The parser configuration.
	 * @throws IllegalStateException	When this FreeMarker version keeps the bound output format elsewhere.
	 */
	private static @Nonnull ParserConfiguration interpretedParserConfiguration(@Nonnull Template template, @Nonnull TemplateObject interpret) {
		ParserConfiguration result = template.getParserConfiguration();
		OutputFormat outputFormat = (OutputFormat) read(builtInField(FORMAT_BOUND_BUILT_IN_CLASS, "outputFormat"), interpret);
		if (result.getOutputFormat() != outputFormat) {
			Integer autoEscapingPolicy = (Integer) read(builtInField(FORMAT_BOUND_BUILT_IN_CLASS, "autoEscapingPolicy"), interpret);
			result = new _ParserConfigurationWithInheritedFormat(result, outputFormat, autoEscapingPolicy);
		}
		return result;
	}

	/**
	 * Keeps the <code>expression</code> parameter of a directive call when the directive is <code>format</code> and the
	 * parameter is a string literal. A call's values are its name, then its positional arguments, then each named
	 * argument's name and value, then its body parameters' names.
	 */
	private void addFormatExpression(@Nonnull TemplateObject node) {
		if ((invoke(parameterValue, node, Integer.valueOf(0)) instanceof TemplateObject name) &&
				FORMAT_DIRECTIVE.equals(name.getSource())) {
			int count = ((Integer) Objects.requireNonNull(invoke(parameterCount, node))).intValue();
			for (int i = 1; i < count - 1; i++) {
				if (EXPRESSION_PARAMETER.equals(invoke(parameterValue, node, Integer.valueOf(i))) &&
						(invoke(parameterValue, node, Integer.valueOf(i + 1)) instanceof TemplateObject value) &&
						STRING_LITERAL_CLASS.equals(value.getClass().getName())) {
					String source = value.getSource();
					// r"..." is raw; either way the text is between the quotes
					int start = (source.charAt(0) == 'r') ? 2 : 1;
					formatExpressions.add(source.substring(start, source.length() - 1));
				}
			}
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
	 * Records a problem when a key read with brackets, <code>x['key']</code>, or passed to <code>get</code>,
	 * <code>x.get('key')</code>, is text that holds <code>.</code>, <code>[</code> or <code>(</code>, which a row refuses
	 * (see {@link StoredTemplateObjectWrapper}). Only a string literal without interpolations is checked: a key made by
	 * an expression, <code>"${x.y}"</code> included, is read when the report runs. Without rendering, the check cannot
	 * tell a row from a map, so a map's key is reported too, although a map reads it.
	 *
	 * @param node	The node to report at.
	 * @param keyExpression	The key's expression.
	 */
	private void checkKey(@Nonnull TemplateObject node, @Nullable Object keyExpression) {
		if ((keyExpression instanceof TemplateObject key) && isPlainLiteral(key) &&
				StoredTemplateObjectWrapper.isCompoundKey((String) Objects.requireNonNull(invoke(SCALAR_TEXT, key)))) {
			// the canonical form is the key quoted as FreeMarker writes it
			add(node, "reads the key " + key.getCanonicalForm() + ", which a stored report template may not read from a row: a key holding " +
							"'.', '[' or '(' is refused. Read one property at a time, as in row.a.b");
		}
	}

	/**
	 * Determines whether an expression is a string literal without interpolations, whose text is known before the
	 * report runs.
	 */
	private boolean isPlainLiteral(@Nonnull TemplateObject literal) {
		return STRING_LITERAL_CLASS.equals(literal.getClass().getName()) &&
				(((Integer) Objects.requireNonNull(invoke(parameterCount, literal))).intValue() == 0);
	}

	/**
	 * Returns the expression inside any parentheses around it.
	 */
	private @Nullable Object unwrap(@Nullable Object expression) {
		Object result = expression;
		while ((result instanceof TemplateObject parenthesised) && PARENTHESES.equals(invoke(nodeTypeSymbol, parenthesised))) {
			result = invoke(parameterValue, parenthesised, Integer.valueOf(0));
		}
		return result;
	}

	/**
	 * Determines whether an expression is a plain name the template binds with <code>#import</code>.
	 */
	private boolean isImportedNamespace(@Nullable Object expression) {
		return (expression instanceof TemplateObject name) &&
				IDENTIFIER_CLASS.equals(name.getClass().getName()) &&
				importedNamespaces.contains(invoke(nodeTypeSymbol, name));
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
	 * Returns a field FreeMarker declares on one of its built-in classes, made accessible.
	 *
	 * @param className	The class's name.
	 * @param name	The field's name.
	 * @return	The field.
	 * @throws IllegalStateException	When this FreeMarker version has no such class or field.
	 */
	static @Nonnull Field builtInField(@Nonnull String className, @Nonnull String name) {
		try {
			Field result = Class.forName(className).getDeclaredField(name);
			result.setAccessible(true); // NOSONAR java:S3011 FreeMarker has no public way to read the output format a built-in is bound to
			return result;
		}
		catch (ClassNotFoundException | NoSuchFieldException e) {
			throw new IllegalStateException("This FreeMarker version cannot be checked for stored report templates", e);
		}
	}

	/**
	 * Reads one of the reflected fields.
	 *
	 * @param field	The field.
	 * @param target	The object to read it of.
	 * @return	Its value, boxed.
	 * @throws IllegalStateException	When it cannot be read.
	 */
	static @Nullable Object read(@Nonnull Field field, @Nonnull Object target) {
		try {
			return field.get(target);
		}
		catch (IllegalAccessException e) {
			throw new IllegalStateException("Cannot read the FreeMarker template tree", e);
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
	static @Nullable Object invoke(@Nonnull Method method, @Nonnull Object target, @Nullable Object... arguments) {
		try {
			return method.invoke(target, arguments);
		}
		catch (IllegalAccessException | InvocationTargetException e) {
			throw new IllegalStateException("Cannot read the FreeMarker template tree", e);
		}
	}
}
