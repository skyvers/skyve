package org.skyve.impl.web.service.agent;

import java.util.ArrayList;
import java.util.Collections;
import java.util.Comparator;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.TreeMap;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import org.skyve.domain.Bean;
import org.skyve.domain.app.AppConstants;
import org.skyve.impl.agent.AgentTokens;
import org.skyve.impl.bind.BindingExpressionEvaluator;
import org.skyve.impl.bind.DescriptionExpressionEvaluator;
import org.skyve.impl.bind.DisplayNameExpressionEvaluator;
import org.skyve.impl.bind.ELExpressionEvaluator;
import org.skyve.impl.bind.I18NExpressionEvaluator;
import org.skyve.impl.bind.RoleExpressionEvaluator;
import org.skyve.impl.bind.StashExpressionEvaluator;
import org.skyve.impl.bind.UserAttributesExpressionEvaluator;
import org.skyve.impl.bind.gate.ExpressionGate;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.metadata.model.document.field.LengthField;
import org.skyve.impl.metadata.module.menu.AbstractDocumentOrQueryOrModelMenuItem;
import org.skyve.impl.metadata.module.menu.EditItem;
import org.skyve.impl.metadata.module.menu.ListItem;
import org.skyve.impl.metadata.repository.task.TaskLiterals;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.model.Attribute.Sensitivity;
import org.skyve.metadata.model.Attribute.UsageType;
import org.skyve.metadata.model.document.Bizlet.DomainValue;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.document.DomainType;
import org.skyve.metadata.model.document.Relation;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.menu.Menu;
import org.skyve.metadata.module.menu.MenuGroup;
import org.skyve.metadata.module.menu.MenuItem;
import org.skyve.metadata.module.query.MetaDataQueryDefinition;
import org.skyve.metadata.module.query.QueryDefinition;
import org.skyve.metadata.router.UxUi;
import org.skyve.metadata.user.User;
import org.skyve.metadata.user.UserAccess;
import org.skyve.metadata.view.model.list.ListModel;
import org.skyve.util.Binder;
import org.skyve.util.Binder.TargetMetaData;
import org.skyve.util.ExpressionEvaluator;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The discover tools ({@value AgentToolNames#DESCRIBE_SYSTEM}, {@value AgentToolNames#DESCRIBE_DOCUMENT} and
 * {@value AgentToolNames#SEARCH_METADATA}) and the one rule of what a user can see, which {@link AgentQuery} applies too.
 *
 * <p>What the user can see, in the agent UX/UI ({@value UxUi#AGENT_NAME}: a menu item or role access with a
 * {@code <uxui>} list reaches agents only when it names {@code agent}):
 * <ul>
 * <li>a document that the user can read and can open or list, of a module whose menu has an item for the user
 * ({@link User#getAccessibleModuleNames()});</li>
 * <li>a module query the user can list, over a document the user can read;</li>
 * <li>a document's default list, which the user can list, over a document the user can read;</li>
 * <li>a document's list model that a list item of the module's menu offers, which the user can list
 * ({@link UserAccess#modelAggregate}), over a driving document the user can read: a model only a view lists is read
 * through its grid in a conversation;</li>
 * <li>a menu's edit item, whose document the user can open as {@value AgentToolNames#OPEN} opens it: its view in the
 * agent UX/UI and the document's access, without needing to read it;</li>
 * <li>a module whose menu has an item for the user, and in which the user can see one of the first three: a module
 * whose items are all for other UX/UIs is left out.</li>
 * </ul>
 * Anything else answers {@value AgentRefusal#NOT_FOUND}, as something that does not exist does, so that names do not
 * leak. An attribute that is {@code secret}, or for views only, is never described; nor is a related document the
 * user cannot see, nor a bizKey whose expression names such an attribute.
 *
 * <p>Threading: thread-confined; an instance serves one call, for the thread's persistence user.
 */
final class AgentDiscovery {
	/** An expression's part in braces, such as {@code {contact.name}} or {@code {el:bean.total}}. */
	private static final Pattern EXPRESSION = Pattern.compile("\\{([^}]*)}");
	/** A binding, or what could be one, in an EL expression: names joined by dots (possessive: it never backtracks). */
	private static final Pattern BINDING = Pattern.compile("[A-Za-z_]\\w*+(?:\\.[A-Za-z_]\\w*+)*+");
	/** How an EL expression names the bean it is evaluated on. */
	private static final String BEAN_PREFIX = "bean.";
	/**
	 * The prefixes of Skyve's expressions whose remainder reads no value of the bean: an attribute's display name or
	 * description, a resource bundle key, a role, the stash and the user's attributes.
	 */
	private static final Set<String> VALUELESS_PREFIXES = Set.of(DisplayNameExpressionEvaluator.PREFIX,
																	DescriptionExpressionEvaluator.PREFIX,
																	I18NExpressionEvaluator.PREFIX,
																	RoleExpressionEvaluator.PREFIX,
																	StashExpressionEvaluator.PREFIX,
																	UserAttributesExpressionEvaluator.PREFIX);
	/** The prefixes of Skyve's EL expressions, which read the bean's values as {@code bean.<binding>}. */
	private static final Set<String> EL_PREFIXES = Set.of(ELExpressionEvaluator.EL_PREFIX, ELExpressionEvaluator.RTEL_PREFIX);
	/** Skyve's expressions with no prefix that are not bindings: the user, the customer, the time and the URL. */
	private static final Set<String> IMPLICIT_EXPRESSIONS = Set.of(ExpressionEvaluator.USER_EXPRESSION,
																	ExpressionEvaluator.USERID_EXPRESSION,
																	ExpressionEvaluator.USERNAME_EXPRESSION,
																	ExpressionEvaluator.DATAGROUPID_EXPRESSION,
																	ExpressionEvaluator.CONTACTID_EXPRESSION,
																	ExpressionEvaluator.CUSTOMER_EXPRESSION,
																	ExpressionEvaluator.DATE_EXPRESSION,
																	ExpressionEvaluator.TIME_EXPRESSION,
																	ExpressionEvaluator.DATETIME_EXPRESSION,
																	ExpressionEvaluator.TIMESTAMP_EXPRESSION,
																	ExpressionEvaluator.URL_EXPRESSION);

	/** The user the agent acts for. */
	private final @Nonnull User user;
	/** The user's customer. */
	private final @Nonnull Customer customer;
	/** The names of the modules the user can see, worked out when first needed, or {@code null} until then. */
	private @Nullable Set<String> moduleNames;

	/**
	 * Creates the tools for a user.
	 *
	 * @param user the user the agent acts for; never {@code null}
	 */
	AgentDiscovery(@Nonnull User user) {
		this.user = user;
		customer = user.getCustomer();
	}

	/**
	 * Returns the names of the modules the user can see: those whose menu has an item for the user, in which the user
	 * can see a document of its own, list a module query, or list a document's default list.
	 *
	 * <p>Complexity: O(d + q) time the first time, where d and q are the numbers of documents and queries of the
	 * modules whose menu has an item for the user.
	 *
	 * @return the names, unmodifiable; never {@code null}
	 */
	private @Nonnull Set<String> moduleNames() {
		Set<String> result = moduleNames;
		if (result == null) {
			Set<String> accessible = user.getAccessibleModuleNames();
			Set<String> visible = new HashSet<>(accessible.size());
			for (String moduleName : accessible) {
				if (hasVisible(customer.getModule(moduleName))) {
					visible.add(moduleName);
				}
			}
			result = Collections.unmodifiableSet(visible);
			moduleNames = result;
		}
		return result;
	}

	/**
	 * Decides whether a module whose menu has an item for the user shows the user anything: a document of its own the
	 * user can open or list, a module query the user can list, or a document's default list from it the user can list.
	 *
	 * @param module the module; never {@code null}
	 * @return {@code true} if it does
	 */
	private boolean hasVisible(@Nonnull Module module) {
		String moduleName = module.getName();
		for (String documentName : module.getDocumentRefs().keySet()) {
			Document document = module.getDocument(customer, documentName);
			if (moduleName.equals(document.getOwningModuleName()) ? isOpenable(document) : isDefaultListVisible(moduleName, document)) {
				return true;
			}
		}
		for (MetaDataQueryDefinition query : metaDataQueries(module)) {
			if (isVisible(moduleName, query, drivingDocument(query))) {
				return true;
			}
		}
		return false;
	}

	/**
	 * Returns the user's customer.
	 *
	 * @return the customer; never {@code null}
	 */
	@Nonnull Customer getCustomer() {
		return customer;
	}

	/**
	 * Returns a module the user can see.
	 *
	 * @param moduleName the module's name, as the agent gave it; never {@code null}
	 * @return the module; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#NOT_FOUND} if the user cannot see a module of that name
	 */
	@Nonnull Module module(@Nonnull String moduleName) {
		if (! moduleNames().contains(moduleName)) {
			throw new AgentRefusal(AgentRefusal.NOT_FOUND, "There is no module " + moduleName);
		}
		return customer.getModule(moduleName);
	}

	/**
	 * Returns a document of a module, as the module refers to it (its own or another module's).
	 *
	 * @param module the module; never {@code null}
	 * @param documentName the document's name, as the agent gave it; never {@code null}
	 * @return the document, or {@code null} if the module has no document of that name
	 */
	@Nullable Document document(@Nonnull Module module, @Nonnull String documentName) {
		return module.getDocumentRefs().containsKey(documentName) ? module.getDocument(customer, documentName) : null;
	}

	/**
	 * Indicates whether the user can see a document: it is in a module the user can see, the user can read it, and
	 * the user can open it or list it in the agent UX/UI.
	 *
	 * @param document the document; never {@code null}
	 * @return {@code true} if the user can see it
	 */
	boolean isVisible(@Nonnull Document document) {
		return moduleNames().contains(document.getOwningModuleName()) && isOpenable(document);
	}

	/**
	 * Indicates whether the user can read a document and open it or list it in the agent UX/UI, whatever its module.
	 *
	 * @param document the document; never {@code null}
	 * @return {@code true} if the user can
	 */
	private boolean isOpenable(@Nonnull Document document) {
		String moduleName = document.getOwningModuleName();
		String documentName = document.getName();
		return user.canReadDocument(document) &&
				(user.canAccess(UserAccess.singular(moduleName, documentName), UxUi.AGENT_NAME) ||
					user.canAccess(UserAccess.documentAggregate(moduleName, documentName), UxUi.AGENT_NAME));
	}

	/**
	 * Indicates whether the user can list a module query: the user can access it as a list in the agent UX/UI and can
	 * read the document it is over.
	 *
	 * @param moduleName the name of the module the query is in; never {@code null}
	 * @param query the query; never {@code null}
	 * @param drivingDocument the document the query is over; never {@code null}
	 * @return {@code true} if the user can list it
	 */
	boolean isVisible(@Nonnull String moduleName, @Nonnull MetaDataQueryDefinition query, @Nonnull Document drivingDocument) {
		return user.canAccess(UserAccess.queryAggregate(moduleName, query.getName()), UxUi.AGENT_NAME) && user.canReadDocument(drivingDocument);
	}

	/**
	 * Indicates whether the user can list a document's default query from a module: the user can access the document
	 * as a list in the agent UX/UI and can read it.
	 *
	 * @param moduleName the name of the module the list is in; never {@code null}
	 * @param document the document; never {@code null}
	 * @return {@code true} if the user can list it
	 */
	boolean isDefaultListVisible(@Nonnull String moduleName, @Nonnull Document document) {
		return user.canAccess(UserAccess.documentAggregate(moduleName, document.getName()), UxUi.AGENT_NAME) && user.canReadDocument(document);
	}

	/**
	 * Returns the document a query is over.
	 *
	 * @param query the query; never {@code null}
	 * @return the document; never {@code null}
	 */
	@Nonnull Document drivingDocument(@Nonnull MetaDataQueryDefinition query) {
		return query.getDocumentModule(customer).getDocument(customer, query.getDocumentName());
	}

	/**
	 * Indicates whether an attribute may be described or sent to an agent: it is not {@code secret}, and it is not
	 * for views only.
	 *
	 * @param attribute the attribute; never {@code null}
	 * @return {@code true} if it may
	 */
	static boolean isDescribed(@Nonnull Attribute attribute) {
		return (attribute.getSensitivity() != Sensitivity.secret) && (attribute.getUsage() != UsageType.view);
	}

	/**
	 * Indicates whether a document's bizKey may be described or sent to an agent: it has no expression (it is made by
	 * code, which is the metadata author's to keep clear of secrets), or every part in braces of its expression is
	 * {@linkplain #isPartDescribed(Customer, Module, Document, String) described}. Literal text outside braces names
	 * nothing.
	 *
	 * <p>Complexity: O(n) time, where n is the number of steps of the bindings in the expression.
	 *
	 * @param customer the user's customer; never {@code null}
	 * @param document the document; never {@code null}
	 * @return {@code true} if it may
	 */
	static boolean isBizKeyDescribed(@Nonnull Customer customer, @Nonnull Document document) {
		String expression = document.getBizKeyExpression();
		return (expression == null) || isExpressionDescribed(customer, document, expression);
	}

	/**
	 * Indicates whether a message whose parts in braces are evaluated against a bean of a document, such as a view's
	 * title, may be sent to an agent once evaluated: every part in braces is
	 * {@linkplain #isPartDescribed(Customer, Module, Document, String) described}. Literal text outside braces names
	 * nothing.
	 *
	 * <p>Complexity: O(n) time, where n is the number of steps of the bindings in the expression.
	 *
	 * @param customer the user's customer; never {@code null}
	 * @param document the document of the bean the message is evaluated against; never {@code null}
	 * @param expression the message; never {@code null}
	 * @return {@code true} if it may
	 */
	static boolean isExpressionDescribed(@Nonnull Customer customer, @Nonnull Document document, @Nonnull String expression) {
		Module module = customer.getModule(document.getOwningModuleName());
		Matcher part = EXPRESSION.matcher(expression);
		while (part.find()) {
			if (! isPartDescribed(customer, module, document, part.group(1))) {
				return false;
			}
		}
		return true;
	}

	/**
	 * Indicates whether an expression's part in braces reads no attribute that is not
	 * {@linkplain #isDescribed(Attribute) described}, failing closed: what cannot be checked is not described.
	 *
	 * <p>A formatter suffix ({@code |name}) is ignored. With no prefix, or the prefix {@code bean}, the part is a
	 * binding, unless it is one of Skyve's implicit expressions ({@code USER}, {@code DATE} and the like); with
	 * {@code el} or {@code rtel}, every {@code bean.<binding>} in it is checked; a prefix that reads no value of the
	 * bean (display names, descriptions, i18n, roles, the stash, the user's attributes) passes; any other prefix (a
	 * project's own evaluator) does not. A part with an index ({@code [}) does not, since resolution stops silently at
	 * an index, and neither does a binding that does not resolve.
	 *
	 * @param customer the user's customer; never {@code null}
	 * @param module the document's module; never {@code null}
	 * @param document the document; never {@code null}
	 * @param part the text between the braces; never {@code null}
	 * @return {@code true} if it may be described
	 */
	private static boolean isPartDescribed(@Nonnull Customer customer,
											@Nonnull Module module,
											@Nonnull Document document,
											@Nonnull String part) {
		if (part.indexOf('[') >= 0) {
			return false;
		}
		int pipe = part.lastIndexOf('|');
		String expression = ((pipe < 0) ? part : part.substring(0, pipe)).strip();
		int colon = expression.indexOf(':');
		if (colon < 0) {
			return IMPLICIT_EXPRESSIONS.contains(expression) || (! namesUndescribed(customer, module, document, expression));
		}
		String prefix = expression.substring(0, colon).strip();
		String rest = expression.substring(colon + 1).strip();
		if (BindingExpressionEvaluator.PREFIX.equals(prefix)) {
			return ! namesUndescribed(customer, module, document, rest);
		}
		if (EL_PREFIXES.contains(prefix)) {
			Matcher binding = BINDING.matcher(rest);
			while (binding.find()) {
				String path = binding.group();
				if (path.startsWith(BEAN_PREFIX) &&
						namesUndescribed(customer, module, document, path.substring(BEAN_PREFIX.length()))) {
					return false;
				}
			}
			return true;
		}
		return VALUELESS_PREFIXES.contains(prefix);
	}

	/**
	 * Indicates whether a binding, at any of its steps, resolves to an attribute that may not be described, or to a
	 * {@code bizKey} that may not be ({@link #isBizKeyDescribed}), or does not resolve, so that it cannot be checked.
	 *
	 * @param customer the user's customer; never {@code null}
	 * @param module the document's module; never {@code null}
	 * @param document the document; never {@code null}
	 * @param path names joined by dots; never {@code null}
	 * @return {@code true} if a step does, or the binding does not resolve; {@code false} if every step resolves to an
	 * 			attribute that may be described, or to none (an implicit attribute)
	 */
	private static boolean namesUndescribed(@Nonnull Customer customer,
												@Nonnull Module module,
												@Nonnull Document document,
												@Nonnull String path) {
		int end = 0;
		while (end < path.length()) {
			int dot = path.indexOf('.', end);
			end = (dot < 0) ? path.length() : dot;
			TargetMetaData target = null;
			try {
				target = Binder.getMetaDataForBinding(customer, module, document, path.substring(0, end));
			}
			catch (@SuppressWarnings("unused") MetaDataException e) {
				// not a binding of the document: it cannot be checked
				return true;
			}
			Attribute attribute = target.getAttribute();
			if ((attribute != null) && (! isDescribed(attribute))) {
				return true;
			}
			// an implicit bizKey step reads what its document's bizKey expression reads
			String step = path.substring(path.lastIndexOf('.', end - 1) + 1, end);
			if ((attribute == null) && Bean.BIZ_KEY.equals(step) && (! isBizKeyDescribed(customer, target.getDocument()))) {
				return true;
			}
			end++;
		}
		return false;
	}

	/**
	 * Answers {@value AgentToolNames#DESCRIBE_SYSTEM}: the modules the user can see, in the customer's order, each with
	 * the lists and the edit items its menu offers the user and the documents of its own the user can see; and the
	 * first {@value AgentToolNames#MAX_SYSTEM_TASKS} tasks the user can run ({@link AgentTasks#systemTasks}); and the
	 * expression guide's core ({@link ExpressionGuide#core}), with its full lists when
	 * {@value AgentToolNames#EXPRESSION_LISTS_KEY} is {@code true}.
	 *
	 * <p>Complexity: O(m + d) time, where m is the number of menu items and d the number of documents of the modules
	 * the user can see, and it builds each list model on the user's menu (running its application code) to find the
	 * document it lists, where the browsers build one only when its menu item is clicked.
	 *
	 * @param arguments the call's arguments: at most {@value AgentToolNames#EXPRESSION_LISTS_KEY}, a boolean; never
	 * 			{@code null}
	 * @return the result; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#BAD_REQUEST} for any other argument, or one that is not a boolean
	 * @throws RuntimeException what a list model on the user's menu throws when it is built: the whole tool fails, loudly
	 * 			and on purpose, as bad metadata does, rather than leave the item out
	 */
	@Nonnull Map<String, Object> describeSystem(@Nonnull Map<String, Object> arguments) {
		AgentTools.refuseOtherArguments(arguments, AgentToolNames.EXPRESSION_LISTS_KEY);
		boolean expressionLists = AgentTools.optionalBoolean(arguments, AgentToolNames.EXPRESSION_LISTS_KEY);
		Set<String> visible = moduleNames();
		List<Map<String, Object>> modules = new ArrayList<>(visible.size());
		for (Module module : customer.getModules()) {
			String moduleName = module.getName();
			if (visible.contains(moduleName)) {
				Map<String, Object> entry = new LinkedHashMap<>(8);
				entry.put(AgentToolNames.NAME_KEY, moduleName);
				entry.put(AgentToolNames.TITLE_KEY, module.getLocalisedTitle());
				List<Map<String, Object>> lists = new ArrayList<>();
				List<Map<String, Object>> edits = new ArrayList<>();
				Menu menu = ((UserImpl) user).getModuleMenu(moduleName);
				if (menu != null) {
					addItems(module, menu, null, lists, edits);
				}
				entry.put(AgentToolNames.LISTS_KEY, lists);
				entry.put(AgentToolNames.EDITS_KEY, edits);
				List<Map<String, Object>> documents = new ArrayList<>();
				for (Document document : ownDocuments(module)) {
					if (isVisible(document)) {
						documents.add(describe(document));
					}
				}
				entry.put(AgentToolNames.DOCUMENTS_KEY, documents);
				modules.add(entry);
			}
		}

		Map<String, Object> result = new LinkedHashMap<>(8);
		putIfNotNull(result, AgentToolNames.APPLICATION_KEY, UtilImpl.ARCHIVE_NAME);
		result.put(AgentToolNames.CUSTOMER_KEY, customer.getName());
		Map<String, Object> person = new LinkedHashMap<>(4);
		person.put(AgentToolNames.NAME_KEY, user.getName());
		putIfNotNull(person, AgentToolNames.CONTACT_NAME_KEY, user.getContactName());
		result.put(AgentToolNames.USER_KEY, person);
		result.put(AgentToolNames.MODULES_KEY, modules);
		result.put(AgentToolNames.TASKS_KEY, AgentTasks.systemTasks(user));
		result.put(AgentToolNames.INSTRUCTIONS_KEY, AgentTools.INSTRUCTIONS);
		ExpressionGate gate = ExpressionGate.get();
		result.put(AgentToolNames.EXPRESSIONS_KEY, ExpressionGuide.core(gate, customer));
		if (expressionLists) {
			result.put(AgentToolNames.EXPRESSION_LISTS_KEY, ExpressionGuide.lists(gate, customer));
		}
		return result;
	}

	/**
	 * Adds the lists and the edit items of a menu, and of the groups in it, that the user can reach.
	 *
	 * @param module the menu's module; never {@code null}
	 * @param menu the menu or group; never {@code null}
	 * @param path the titles of the groups the menu is in, joined with {@code " / "}, or {@code null} at the top
	 * @param lists the lists to add to; never {@code null}
	 * @param edits the edit items to add to; never {@code null}
	 */
	private void addItems(@Nonnull Module module,
							@Nonnull Menu menu,
							@Nullable String path,
							@Nonnull List<Map<String, Object>> lists,
							@Nonnull List<Map<String, Object>> edits) {
		String moduleName = module.getName();
		for (MenuItem item : menu.getItems()) {
			Map<String, Object> entry = null;
			List<Map<String, Object>> entries = lists;
			if (item instanceof MenuGroup group) {
				String title = group.getLocalisedName();
				addItems(module, group, (path == null) ? title : path + " / " + title, lists, edits);
			}
			else if (item instanceof ListItem list) {
				entry = list(module, list);
			}
			else if (item instanceof EditItem edit) {
				entry = edit(module, edit);
				entries = edits;
			}
			if (entry != null) {
				entry.put(AgentToolNames.TITLE_KEY, item.getLocalisedName());
				entry.put(AgentToolNames.MODULE_KEY, moduleName);
				putIfNotNull(entry, AgentToolNames.PATH_KEY, path);
				entries.add(entry);
			}
		}
	}

	/**
	 * Describes a menu's edit item if the user can open its document ({@link #canOpen}). The user need not read the
	 * document, as the edit servlet does not ask.
	 *
	 * @param module the menu's module; never {@code null}
	 * @param item the edit item; never {@code null}
	 * @return a new entry naming the document, as the module refers to it, or {@code null} if the user cannot open it
	 * @throws NullPointerException if the item names no document of the module, which loading the menu prevents
	 */
	private @Nullable Map<String, Object> edit(@Nonnull Module module, @Nonnull EditItem item) {
		String documentName = Objects.requireNonNull(item.getDocumentName(), "An edit menu item names no document");
		Document document = Objects.requireNonNull(document(module, documentName), () -> "Module " + module.getName() + " has no document " + documentName);
		if (! canOpen(user, document)) {
			return null;
		}
		Map<String, Object> result = new LinkedHashMap<>(8);
		result.put(AgentToolNames.DOCUMENT_KEY, documentName);
		return result;
	}

	/**
	 * Indicates whether a user may open a document in the agent UX/UI, the one rule both {@value AgentToolNames#OPEN}
	 * ({@code ConversationEngine.checkAccess}) and {@value AgentToolNames#DESCRIBE_SYSTEM}'s edit items apply: it is
	 * not {@code admin.AgentToken} ({@link #isAgentToken}), the user can access the document's view in the agent UX/UI
	 * ({@link UserAccess#singular}), and can access the document.
	 *
	 * @param user the user; never {@code null}
	 * @param document the document; never {@code null}
	 * @return {@code true} if the user may open it
	 */
	static boolean canOpen(@Nonnull User user, @Nonnull Document document) {
		return (! isAgentToken(document)) &&
				user.canAccess(UserAccess.singular(document.getOwningModuleName(), document.getName()), UxUi.AGENT_NAME) &&
				user.canAccessDocument(document);
	}

	/**
	 * Indicates whether a document is {@code admin.AgentToken}, which no agent may open or be shown, so that an agent
	 * can neither issue a token nor read one.
	 *
	 * @param document the document; never {@code null}
	 * @return {@code true} for {@code admin.AgentToken}
	 */
	static boolean isAgentToken(@Nonnull Document document) {
		return AppConstants.ADMIN_MODULE_NAME.equals(document.getOwningModuleName()) &&
				AgentTokens.AGENT_TOKEN_DOCUMENT_NAME.equals(document.getName());
	}

	/**
	 * Returns a document's list model if the module's menu offers the user a list of it, as
	 * {@value AgentToolNames#DESCRIBE_SYSTEM} lists it ({@link #listModel}). A model only a view lists is left out,
	 * though the view's list widget grants its access: it may read the view's bean, which a list off the menu does not
	 * have, and is read through its grid in a conversation instead.
	 *
	 * <p>Complexity: O(m) time, where m is the number of items of the module's menu.
	 *
	 * @param module the module the menu names it in; never {@code null}
	 * @param documentName the model's document, as the module refers to it; never {@code null}
	 * @param modelName the model; never {@code null}
	 * @return the model, or {@code null} if the module's menu offers the user no list of it, or the user cannot list it
	 * @throws NullPointerException if the model has no driving document, as both browsers' list servlets fail
	 */
	@Nullable ListModel<Bean> menuListModel(@Nonnull Module module, @Nonnull String documentName, @Nonnull String modelName) {
		Menu menu = ((UserImpl) user).getModuleMenu(module.getName());
		return ((menu != null) && hasModelList(menu, documentName, modelName)) ? listModel(module, documentName, modelName) : null;
	}

	/**
	 * Indicates whether a menu, or a group in it, has a list item of a document's list model.
	 *
	 * @param menu the menu or group; never {@code null}
	 * @param documentName the model's document, as the module refers to it; never {@code null}
	 * @param modelName the model; never {@code null}
	 * @return {@code true} if it has one
	 */
	private static boolean hasModelList(@Nonnull Menu menu, @Nonnull String documentName, @Nonnull String modelName) {
		for (MenuItem item : menu.getItems()) {
			if (item instanceof MenuGroup group) {
				if (hasModelList(group, documentName, modelName)) {
					return true;
				}
			}
			else if ((item instanceof ListItem list) && modelName.equals(list.getModelName()) && documentName.equals(list.getDocumentName())) {
				return true;
			}
		}
		return false;
	}

	/**
	 * Returns a document's list model if the user can list it, as a menu's list of it is served
	 * (SmartClientListServlet and PrimeFaces' SkyveLazyDataModel): the user can access the model as a list in the agent
	 * UX/UI ({@link UserAccess#modelAggregate}, which a menu item or a view's list widget grants), and can read the
	 * model's driving document. The model is given no bean, as a menu's list has none. It does not ask whether the
	 * menu offers the model: the caller has its menu item ({@link #menuListModel}).
	 *
	 * @param module the module the menu names it in; never {@code null}
	 * @param documentName the model's document, as the module refers to it; never {@code null}
	 * @param modelName the model; never {@code null}
	 * @return the model, or {@code null} if the module has no such document, or the user cannot list the model
	 * @throws NullPointerException if the model has no driving document, as both browsers' list servlets fail
	 */
	private @Nullable ListModel<Bean> listModel(@Nonnull Module module, @Nonnull String documentName, @Nonnull String modelName) {
		Document document = document(module, documentName);
		// the access first, so that a model the user cannot reach is not made
		if ((document == null) || (! user.canAccess(UserAccess.modelAggregate(module.getName(), documentName, modelName), UxUi.AGENT_NAME))) {
			return null;
		}
		ListModel<Bean> result = document.getListModel(customer, modelName, true);
		Document drivingDocument = Objects.requireNonNull(result.getDrivingDocument(), "List model " + modelName + " has no driving document");
		return user.canReadDocument(drivingDocument) ? result : null;
	}

	/**
	 * Describes a menu's list if the user can see it: a module query, a document's default list, or a document's list
	 * model.
	 *
	 * @param module the menu's module; never {@code null}
	 * @param item the list item; never {@code null}
	 * @return a new entry naming the query, or the document and perhaps its model, or {@code null} if the user cannot
	 * 			see it
	 */
	private @Nullable Map<String, Object> list(@Nonnull Module module, @Nonnull AbstractDocumentOrQueryOrModelMenuItem item) {
		String moduleName = module.getName();
		String queryName = item.getQueryName();
		String documentName = item.getDocumentName();
		String modelName = item.getModelName();
		Map<String, Object> result = null;
		if (modelName != null) {
			// a model's menu item always names its document
			String modelDocumentName = Objects.requireNonNull(documentName, "A model's menu item names no document");
			if (listModel(module, modelDocumentName, modelName) != null) {
				result = new LinkedHashMap<>(8);
				result.put(AgentToolNames.DOCUMENT_KEY, modelDocumentName);
				result.put(AgentToolNames.MODEL_KEY, modelName);
			}
		}
		else if (queryName != null) {
			MetaDataQueryDefinition query = module.getMetaDataQuery(queryName);
			if ((query != null) && isVisible(moduleName, query, drivingDocument(query))) {
				result = new LinkedHashMap<>(8);
				result.put(AgentToolNames.QUERY_KEY, queryName);
				result.put(AgentToolNames.DOCUMENT_KEY, query.getDocumentName());
			}
		}
		else if (documentName != null) {
			Document document = document(module, documentName);
			if ((document != null) && isDefaultListVisible(moduleName, document)) {
				result = new LinkedHashMap<>(8);
				result.put(AgentToolNames.DOCUMENT_KEY, documentName);
			}
		}
		return result;
	}

	/**
	 * Returns the documents a module defines (not those it refers to in another module), in name order.
	 *
	 * <p>Complexity: O(d log d) time, where d is the number of documents the module refers to.
	 *
	 * @param module the module; never {@code null}
	 * @return a new list; never {@code null}
	 */
	private @Nonnull List<Document> ownDocuments(@Nonnull Module module) {
		String moduleName = module.getName();
		List<Document> result = new ArrayList<>();
		for (String documentName : new TreeMap<>(module.getDocumentRefs()).keySet()) {
			Document document = module.getDocument(customer, documentName);
			if (moduleName.equals(document.getOwningModuleName())) {
				result.add(document);
			}
		}
		return result;
	}

	/**
	 * Describes a document briefly, as {@value AgentToolNames#DESCRIBE_SYSTEM} lists it.
	 *
	 * @param document the document; never {@code null}
	 * @return a new entry; never {@code null}
	 */
	private static @Nonnull Map<String, Object> describe(@Nonnull Document document) {
		Map<String, Object> result = new LinkedHashMap<>(8);
		result.put(AgentToolNames.MODULE_KEY, document.getOwningModuleName());
		result.put(AgentToolNames.NAME_KEY, document.getName());
		result.put(AgentToolNames.SINGULAR_ALIAS_KEY, document.getLocalisedSingularAlias());
		result.put(AgentToolNames.PLURAL_ALIAS_KEY, document.getLocalisedPluralAlias());
		putIfNotNull(result, AgentToolNames.DESCRIPTION_KEY, document.getLocalisedDescription());
		return result;
	}

	/**
	 * Answers {@value AgentToolNames#DESCRIBE_DOCUMENT}: a document of a module the user can see, its attributes, and the
	 * lists over it the user can query (its default list and the module queries over it), with their columns.
	 *
	 * <p>Complexity: O(a + q) time, where a is the number of the document's attributes and q the number of module
	 * queries of the customer.
	 *
	 * @param arguments {@code module} and {@code document}; never {@code null}
	 * @return the result; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#NOT_FOUND} if the user cannot see the document (or it does not exist),
	 * 			{@value AgentRefusal#BAD_REQUEST} for missing or other arguments
	 */
	@Nonnull Map<String, Object> describeDocument(@Nonnull Map<String, Object> arguments) {
		AgentTools.refuseOtherArguments(arguments, AgentToolNames.MODULE_KEY, AgentToolNames.DOCUMENT_KEY);
		String moduleName = AgentTools.requiredString(arguments, AgentToolNames.MODULE_KEY);
		String documentName = AgentTools.requiredString(arguments, AgentToolNames.DOCUMENT_KEY);
		Module module = module(moduleName);
		Document document = document(module, documentName);
		if ((document == null) || (! moduleName.equals(document.getOwningModuleName())) || (! isVisible(document))) {
			throw new AgentRefusal(AgentRefusal.NOT_FOUND, "There is no document " + documentName + " in module " + moduleName);
		}

		Map<String, Object> result = new LinkedHashMap<>(16);
		result.put(AgentToolNames.MODULE_KEY, moduleName);
		result.put(AgentToolNames.DOCUMENT_KEY, documentName);
		result.put(AgentToolNames.SINGULAR_ALIAS_KEY, document.getLocalisedSingularAlias());
		result.put(AgentToolNames.PLURAL_ALIAS_KEY, document.getLocalisedPluralAlias());
		putIfNotNull(result, AgentToolNames.DESCRIPTION_KEY, document.getLocalisedDescription());
		if (isBizKeyDescribed(customer, document)) {
			putIfNotNull(result, Bean.BIZ_KEY, document.getBizKeyExpression());
		}
		List<Map<String, Object>> attributes = new ArrayList<>();
		for (Attribute attribute : document.getAllAttributes(customer)) {
			if (isDescribed(attribute)) {
				attributes.add(describe(module, document, attribute));
			}
		}
		result.put(AgentToolNames.ATTRIBUTES_KEY, attributes);
		result.put(AgentToolNames.QUERIES_KEY, queries(module, document));
		return result;
	}

	/**
	 * Describes an attribute, as {@value AgentToolNames#DESCRIBE_DOCUMENT} lists it: a relation names its related document
	 * and module only if the user can see that document.
	 *
	 * @param module the document's module; never {@code null}
	 * @param document the document; never {@code null}
	 * @param attribute the attribute; never {@code null}
	 * @return a new entry; never {@code null}
	 */
	private @Nonnull Map<String, Object> describe(@Nonnull Module module, @Nonnull Document document, @Nonnull Attribute attribute) {
		AttributeType type = attribute.getAttributeType();
		Map<String, Object> result = new LinkedHashMap<>(16);
		result.put(AgentToolNames.NAME_KEY, attribute.getName());
		result.put(AgentToolNames.DISPLAY_NAME_KEY, attribute.getLocalisedDisplayName());
		putIfNotNull(result, AgentToolNames.DESCRIPTION_KEY, attribute.getLocalisedDescription());
		result.put(AgentToolNames.TYPE_KEY, type.name());
		result.put(AgentToolNames.REQUIRED_KEY, Boolean.valueOf(attribute.isRequired()));
		if (attribute instanceof LengthField field) {
			result.put(AgentToolNames.LENGTH_KEY, Integer.valueOf(field.getLength()));
		}
		if ((type == AttributeType.decimal2) || (type == AttributeType.decimal5) || (type == AttributeType.decimal10)) {
			result.put(AgentToolNames.SCALE_KEY, Integer.valueOf(TaskLiterals.scale(type)));
		}
		if ((type == AttributeType.enumeration) || (attribute.getDomainType() == DomainType.constant)) {
			List<DomainValue> domainValues = ((DocumentImpl) document).getDomainValues((CustomerImpl) customer,
																						DomainType.constant,
																						attribute,
																						null,
																						true);
			List<Map<String, Object>> values = new ArrayList<>(domainValues.size());
			for (DomainValue domainValue : domainValues) {
				Map<String, Object> value = new LinkedHashMap<>(4);
				value.put(AgentToolNames.CODE_KEY, domainValue.getCode());
				value.put(AgentToolNames.DESCRIPTION_KEY, domainValue.getLocalisedDescription());
				values.add(value);
			}
			result.put(AgentToolNames.VALUES_KEY, values);
		}
		if (attribute instanceof Relation relation) {
			Document related = module.getDocument(customer, relation.getDocumentName());
			if (isVisible(related)) {
				result.put(AgentToolNames.DOCUMENT_KEY, related.getName());
				result.put(AgentToolNames.MODULE_KEY, related.getOwningModuleName());
			}
		}
		return result;
	}

	/**
	 * Describes the lists over a document that the user can reach: its default list, then the module queries over it
	 * in module and name order, each with the columns {@link AgentQuery} answers.
	 *
	 * @param module the document's module; never {@code null}
	 * @param document the document; never {@code null}
	 * @return a new list; never {@code null}
	 */
	private @Nonnull List<Map<String, Object>> queries(@Nonnull Module module, @Nonnull Document document) {
		String moduleName = module.getName();
		String documentName = document.getName();
		List<Map<String, Object>> result = new ArrayList<>();
		if (isDefaultListVisible(moduleName, document)) {
			Map<String, Object> entry = new LinkedHashMap<>(8);
			entry.put(AgentToolNames.MODULE_KEY, moduleName);
			entry.put(AgentToolNames.DOCUMENT_KEY, documentName);
			result.add(describe(entry, module.getDocumentDefaultQuery(customer, documentName)));
		}
		for (Module queryModule : customer.getModules()) {
			String queryModuleName = queryModule.getName();
			for (MetaDataQueryDefinition query : metaDataQueries(queryModule)) {
				if (moduleName.equals(query.getDocumentModule(customer).getName()) &&
						documentName.equals(query.getDocumentName()) &&
						isVisible(queryModuleName, query, document)) {
					Map<String, Object> entry = new LinkedHashMap<>(8);
					entry.put(AgentToolNames.MODULE_KEY, queryModuleName);
					entry.put(AgentToolNames.QUERY_KEY, query.getName());
					result.add(describe(entry, query));
				}
			}
		}
		return result;
	}

	/**
	 * Completes the entry of a list: its description, why it cannot be queried if it cannot, and its columns, which
	 * are neither sortable nor filterable if it cannot.
	 *
	 * @param entry the entry, which names the list; never {@code null}
	 * @param query the list's query; never {@code null}
	 * @return the entry; never {@code null}
	 */
	private @Nonnull Map<String, Object> describe(@Nonnull Map<String, Object> entry, @Nonnull MetaDataQueryDefinition query) {
		putIfNotNull(entry, AgentToolNames.DESCRIPTION_KEY, query.getLocalisedDescription());
		String unsupported = AgentQuery.unsupported(query);
		List<AgentQuery.Column> columns = AgentQuery.columns(this, query);
		if (unsupported != null) {
			entry.put(AgentToolNames.UNSUPPORTED_KEY, unsupported);
			columns.replaceAll(AgentQuery.Column::unqueryable);
		}
		entry.put(AgentToolNames.COLUMNS_KEY, AgentQuery.describe(columns));
		return entry;
	}

	/**
	 * Returns a module's metadata queries in name order.
	 *
	 * @param module the module; never {@code null}
	 * @return a new list; never {@code null}
	 */
	private static @Nonnull List<MetaDataQueryDefinition> metaDataQueries(@Nonnull Module module) {
		List<MetaDataQueryDefinition> result = new ArrayList<>();
		for (QueryDefinition query : module.getMetadataQueries()) {
			if (query instanceof MetaDataQueryDefinition metaDataQuery) {
				result.add(metaDataQuery);
			}
		}
		result.sort(Comparator.comparing(QueryDefinition::getName));
		return result;
	}

	/**
	 * Answers {@value AgentToolNames#SEARCH_METADATA}: what the user can see whose names, titles, aliases, display names
	 * or descriptions contain a text, ignoring case; modules, then documents, then queries, then attributes, each in
	 * name order, up to a limit.
	 *
	 * <p>Complexity: O(m + d + q + a) time, where m, d, q and a are the numbers of modules, documents, module queries
	 * and attributes of the documents the user can see.
	 *
	 * @param arguments {@code text} and an optional {@code limit}; never {@code null}
	 * @return the result; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#BAD_REQUEST} for a text shorter or longer than allowed, a limit out of
	 * 			range, or other arguments
	 */
	@Nonnull Map<String, Object> searchMetadata(@Nonnull Map<String, Object> arguments) {
		AgentTools.refuseOtherArguments(arguments, AgentToolNames.TEXT_KEY, AgentToolNames.LIMIT_KEY);
		String text = AgentTools.requiredString(arguments, AgentToolNames.TEXT_KEY);
		int length = text.length();
		if ((length < AgentToolNames.MIN_SEARCH_TEXT) || (length > AgentToolNames.MAX_SEARCH_TEXT)) {
			throw new AgentRefusal(AgentRefusal.BAD_REQUEST,
									"The text must be from " + AgentToolNames.MIN_SEARCH_TEXT + " to " + AgentToolNames.MAX_SEARCH_TEXT + " characters");
		}
		int limit = AgentTools.integer(arguments, AgentToolNames.LIMIT_KEY, AgentToolNames.DEFAULT_SEARCH_LIMIT, 1, AgentToolNames.MAX_SEARCH_LIMIT);
		String lowerText = text.toLowerCase(Locale.ROOT);

		List<Map<String, Object>> modules = new ArrayList<>();
		List<Map<String, Object>> documents = new ArrayList<>();
		List<Map<String, Object>> queries = new ArrayList<>();
		List<Map<String, Object>> attributes = new ArrayList<>();
		Set<String> visible = moduleNames();
		for (Module module : customer.getModules()) {
			if (visible.contains(module.getName())) {
				searchModule(lowerText, module, modules, documents, attributes);
			}
			searchQueries(lowerText, module, queries);
		}

		Comparator<Map<String, Object>> byName = Comparator.comparing((Map<String, Object> hit) -> (String) hit.get(AgentToolNames.NAME_KEY))
																.thenComparing(hit -> (String) hit.get(AgentToolNames.MODULE_KEY));
		List<Map<String, Object>> hits = new ArrayList<>(limit);
		for (List<Map<String, Object>> kind : List.of(modules, documents, queries, attributes)) {
			kind.sort(byName);
			hits.addAll(kind.subList(0, Math.min(kind.size(), limit - hits.size())));
		}
		Map<String, Object> result = new LinkedHashMap<>(2);
		result.put(AgentToolNames.HITS_KEY, hits);
		return result;
	}

	/**
	 * Adds a module the user can see, and the documents and attributes of its own the user can see, that match a text.
	 *
	 * @param lowerText the text in lower case; never {@code null}
	 * @param module the module; never {@code null}
	 * @param modules the module hits to add to; never {@code null}
	 * @param documents the document hits to add to; never {@code null}
	 * @param attributes the attribute hits to add to; never {@code null}
	 */
	private void searchModule(@Nonnull String lowerText,
								@Nonnull Module module,
								@Nonnull List<Map<String, Object>> modules,
								@Nonnull List<Map<String, Object>> documents,
								@Nonnull List<Map<String, Object>> attributes) {
		String moduleName = module.getName();
		String title = module.getLocalisedTitle();
		if (matches(lowerText, moduleName, title)) {
			modules.add(hit(AgentToolNames.MODULE_KEY, moduleName, null, moduleName, title));
		}
		for (Document document : ownDocuments(module)) {
			if (isVisible(document)) {
				searchDocument(lowerText, document, documents, attributes);
			}
		}
	}

	/**
	 * Adds the queries of a module that the user can list and that match a text.
	 *
	 * @param lowerText the text in lower case; never {@code null}
	 * @param module the module; never {@code null}
	 * @param queries the query hits to add to; never {@code null}
	 */
	private void searchQueries(@Nonnull String lowerText, @Nonnull Module module, @Nonnull List<Map<String, Object>> queries) {
		String moduleName = module.getName();
		for (MetaDataQueryDefinition query : metaDataQueries(module)) {
			String queryName = query.getName();
			String description = query.getLocalisedDescription();
			if (matches(lowerText, queryName, description)) {
				Document drivingDocument = drivingDocument(query);
				if (isVisible(moduleName, query, drivingDocument)) {
					queries.add(hit(AgentToolNames.QUERY_KEY, moduleName, drivingDocument.getName(), queryName, description));
				}
			}
		}
	}

	/**
	 * Adds a document, and those of its attributes that may be described, that match a text.
	 *
	 * @param lowerText the text in lower case; never {@code null}
	 * @param document the document, which the user can see; never {@code null}
	 * @param documents the document hits to add to; never {@code null}
	 * @param attributes the attribute hits to add to; never {@code null}
	 */
	private void searchDocument(@Nonnull String lowerText,
									@Nonnull Document document,
									@Nonnull List<Map<String, Object>> documents,
									@Nonnull List<Map<String, Object>> attributes) {
		String moduleName = document.getOwningModuleName();
		String documentName = document.getName();
		String singularAlias = document.getLocalisedSingularAlias();
		if (matches(lowerText, documentName, singularAlias, document.getLocalisedPluralAlias(), document.getLocalisedDescription())) {
			documents.add(hit(AgentToolNames.DOCUMENT_KEY, moduleName, null, documentName, singularAlias));
		}
		for (Attribute attribute : document.getAllAttributes(customer)) {
			if (isDescribed(attribute)) {
				String attributeName = attribute.getName();
				String displayName = attribute.getLocalisedDisplayName();
				if (matches(lowerText, attributeName, displayName, attribute.getLocalisedDescription())) {
					attributes.add(hit(AgentToolNames.ATTRIBUTE_KIND, moduleName, documentName, attributeName, displayName));
				}
			}
		}
	}

	/**
	 * Indicates whether any of some texts contains a text, ignoring case.
	 *
	 * @param lowerText the text to find, in lower case; never {@code null}
	 * @param texts the texts to look in, any of them {@code null}; never {@code null}
	 * @return {@code true} if one contains it
	 */
	private static boolean matches(@Nonnull String lowerText, @Nonnull String... texts) {
		for (String text : texts) {
			if ((text != null) && text.toLowerCase(Locale.ROOT).contains(lowerText)) {
				return true;
			}
		}
		return false;
	}

	/**
	 * Makes a search hit.
	 *
	 * @param kind {@code module}, {@code document}, {@code query} or {@code attribute}; never {@code null}
	 * @param moduleName the module; never {@code null}
	 * @param documentName the document of an attribute, or the document a query is over; otherwise {@code null}
	 * @param name the name; never {@code null}
	 * @param title the title, or {@code null} for none, which answers the name
	 * @return a new hit; never {@code null}
	 */
	private static @Nonnull Map<String, Object> hit(@Nonnull String kind,
														@Nonnull String moduleName,
														@Nullable String documentName,
														@Nonnull String name,
														@Nullable String title) {
		Map<String, Object> result = new LinkedHashMap<>(8);
		result.put(AgentToolNames.KIND_KEY, kind);
		result.put(AgentToolNames.MODULE_KEY, moduleName);
		putIfNotNull(result, AgentToolNames.DOCUMENT_KEY, documentName);
		result.put(AgentToolNames.NAME_KEY, name);
		result.put(AgentToolNames.TITLE_KEY, (title == null) ? name : title);
		return result;
	}

	/**
	 * Puts a value in a result only if it is not {@code null}, so that an answer leaves out what it does not know.
	 *
	 * @param result the result; never {@code null}
	 * @param key the key; never {@code null}
	 * @param value the value, or {@code null}
	 */
	static void putIfNotNull(@Nonnull Map<String, Object> result, @Nonnull String key, @Nullable Object value) {
		if (value != null) {
			result.put(key, value);
		}
	}
}
