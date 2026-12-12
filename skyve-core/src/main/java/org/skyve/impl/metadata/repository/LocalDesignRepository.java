package org.skyve.impl.metadata.repository;

import java.io.File;
import java.sql.Connection;
import java.util.ArrayList;
import java.util.Iterator;
import java.util.List;
import java.util.Map.Entry;
import java.util.Objects;
import java.util.Set;
import java.util.StringTokenizer;
import java.util.TreeSet;

import org.skyve.domain.Bean;
import org.skyve.domain.types.formatters.Formatter;
import org.skyve.domain.types.formatters.Formatters;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.bind.gate.GateType;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.model.document.AbstractInverse;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.metadata.model.document.field.Enumeration;
import org.skyve.impl.metadata.model.document.field.Field;
import org.skyve.impl.metadata.module.menu.AbstractDocumentMenuItem;
import org.skyve.impl.metadata.module.menu.AbstractDocumentOrQueryOrModelMenuItem;
import org.skyve.impl.metadata.module.menu.EditItem;
import org.skyve.impl.metadata.module.menu.ListItem;
import org.skyve.impl.metadata.module.menu.MapItem;
import org.skyve.impl.metadata.module.menu.TreeItem;
import org.skyve.impl.metadata.module.query.BizQLReferenceImpl;
import org.skyve.impl.metadata.module.query.MetaDataQueryDefinitionImpl;
import org.skyve.impl.metadata.module.query.MetaDataQueryReferenceImpl;
import org.skyve.impl.metadata.module.query.QueryReferenceImpl;
import org.skyve.impl.metadata.module.query.SQLReferenceImpl;
import org.skyve.impl.metadata.repository.customer.CustomerModuleRoleMetaData;
import org.skyve.impl.metadata.repository.behaviour.ActionMetaData;
import org.skyve.impl.metadata.repository.customer.CustomerRoleMetaData;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.metadata.repository.task.TaskProblem;
import org.skyve.impl.metadata.repository.task.TaskStore;
import org.skyve.impl.metadata.repository.task.TaskValidator;
import org.skyve.impl.metadata.user.ActionPrivilege;
import org.skyve.impl.metadata.user.Privilege;
import org.skyve.impl.metadata.user.RoleImpl;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.metadata.view.ViewImpl;
import org.skyve.impl.metadata.view.container.form.FormLabelLayout;
import org.skyve.impl.util.UtilImpl;
import org.skyve.job.UserJobSchedule;
import org.skyve.metadata.FormatterName;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.Ordering;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.customer.CustomerRole;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.model.document.Association.AssociationType;
import org.skyve.metadata.model.document.Collection;
import org.skyve.metadata.model.document.Collection.CollectionType;
import org.skyve.metadata.model.document.Condition;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.document.Inverse;
import org.skyve.metadata.model.document.Inverse.InverseCardinality;
import org.skyve.metadata.model.document.Reference;
import org.skyve.metadata.model.document.Relation;
import org.skyve.metadata.model.document.UniqueConstraint;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.Module.DocumentRef;
import org.skyve.metadata.module.menu.Menu;
import org.skyve.metadata.module.menu.MenuGroup;
import org.skyve.metadata.module.menu.MenuItem;
import org.skyve.metadata.module.query.MetaDataQueryColumn;
import org.skyve.metadata.module.query.MetaDataQueryDefinition;
import org.skyve.metadata.module.query.MetaDataQueryProjectedColumn;
import org.skyve.metadata.module.query.QueryDefinition;
import org.skyve.metadata.user.Role;
import org.skyve.metadata.user.User;
import org.skyve.metadata.user.UserAccess;
import org.skyve.metadata.view.View;
import org.skyve.metadata.view.View.ViewType;
import org.skyve.metadata.view.model.list.ListModel;
import org.skyve.util.Binder.TargetMetaData;
import org.skyve.util.ExpressionEvaluator;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * File-system repository used by local design-time metadata validation flows.
 *
 * <p>This implementation enables scaffolded views and provides the full
 * generate-domain validation pipeline for customers, modules, documents and
 * views. Runtime-only user and scheduling operations are intentionally
 * unsupported in this repository variant.
 *
 * Do not instantiate directly, use CORE.getRepository().
 *
 * <p>Threading: intended for startup and tooling workflows; not designed for
 * concurrent mutation.
 */
public class LocalDesignRepository extends FileSystemRepository {
	private static final String FOR_CUSTOMER = " for customer ";
	/** The suffix of a behaviour action file. */
	private static final String ACTION_FILE_SUFFIX = ".xml";
	private static final String IN_DOCUMENT = " in document ";
	private static final String IN_INVERSE = " in Inverse ";
	private static final String IN_MODULE = " in module ";
	private static final String IN_MODULE_DOCUMENT = "] in module.document ";
	private static final String IN_REFERENCE = " in Reference ";
	private static final String IN_VIEW = " in view ";
	private static final String IS_FOR_DOCUMENT = " is for document ";
	private static final String IS_FOR_MODEL = " is for model ";
	private static final String IMPORTED_QUERY_PREFIX = "Imported query ";
	private static final String IS_NOT_VALID_BINDING = " is not a valid binding.";
	private static final String IS_REFERENCING_UNKNOWN_QUERY = " is referencing unknown query ";
	private static final String MAP_MENU_PREFIX = "Map Menu [";
	private static final String MENU_PREFIX = "Menu [";
	private static final String HAS_GEOMETRY_BINDING_OF = " has a geometryBinding of ";
	private static final String DEFAULT_VALUE_PREFIX = "The default value ";
	/** The start of where a document's expression is, for the EL gate's warnings. */
	private static final String DOCUMENT_WHERE = "document ";
	private static final String TARGET_DOCUMENT_NAME_OF = "The target [documentName] of ";
	private static final String TARGET_REFERENCE_NAME_OF = "The target [referenceName] of ";
	private static final String QUERY_PREFIX = "Query ";
	private static final String USER_ACCESS_PREFIX = "User Access [";
	private static final String USER_ACCESS_MODULE_SUFFIX = "] in module ";
	private static final String WHICH_DOES_NOT_EXIST = " which does not exist.";
	private static final String WITH_COLUMN_BINDING = " with column binding ";

	/**
	 * Creates a repository rooted at the default Skyve base path.
	 */
	public LocalDesignRepository() {
		super();
	}

	/**
	 * Creates a repository rooted at the supplied absolute path.
	 *
	 * @param absolutePath absolute filesystem root that contains repository metadata
	 */
	public LocalDesignRepository(@Nonnull String absolutePath) {
		super(absolutePath);
	}

	/**
	 * Creates a repository rooted at the supplied path and class-loading mode.
	 *
	 * @param absolutePath absolute filesystem root that contains repository metadata
	 * @param loadClasses whether Java metadata classes should be loaded reflectively
	 */
	public LocalDesignRepository(@Nonnull String absolutePath, boolean loadClasses) {
		super(absolutePath, loadClasses);
	}

	/**
	 * Enables scaffolded fallback views when explicit view metadata is absent.
	 */
	@Override
	public boolean getUseScaffoldedViews() {
		return true;
	}

	/**
	 * Unsupported in local design-time repository mode.
	 *
	 * @param userPrincipal ignored principal name
	 * @return never returns normally
	 * @throws UnsupportedOperationException always
	 */
	@Override
	public @Nullable UserImpl retrieveUser(@Nonnull String userPrincipal) {
		throw new UnsupportedOperationException();
	}

	/**
	 * Unsupported in local design-time repository mode.
	 *
	 * @param user ignored
	 * @return never returns normally
	 * @throws UnsupportedOperationException always
	 */
	@Override
	public boolean populatePermissions(@Nonnull User user) {
		throw new UnsupportedOperationException();
	}

	/**
	 * Unsupported in local design-time repository mode.
	 *
	 * @param user ignored
	 * @throws UnsupportedOperationException always
	 */
	@Override
	public void resetUserPermissions(@Nonnull User user) {
		throw new UnsupportedOperationException();
	}

	/**
	 * Unsupported in local design-time repository mode.
	 *
	 * @param user ignored
	 * @param connection ignored
	 * @return never returns normally
	 * @throws UnsupportedOperationException always
	 */
	@Override
	public boolean populateUser(@Nonnull User user, @Nonnull Connection connection) {
		throw new UnsupportedOperationException();
	}

	/**
	 * Unsupported in local design-time repository mode.
	 *
	 * @return never returns normally
	 * @throws UnsupportedOperationException always
	 */
	@Override
	public @Nonnull List<UserJobSchedule> retrieveAllScheduledJobsForAllCustomers() {
		throw new UnsupportedOperationException();
	}

	/**
	 * Unsupported in local design-time repository mode.
	 *
	 * @return never returns normally
	 * @throws UnsupportedOperationException always
	 */
	@Override
	public @Nonnull List<UserJobSchedule> retrieveAllScheduledReportsForAllCustomers() {
		throw new UnsupportedOperationException();
	}

	/**
	 * Unsupported in local design-time repository mode.
	 *
	 * @param customerName ignored customer name
	 * @return never returns normally
	 * @throws UnsupportedOperationException always
	 */
	@Override
	public @Nullable String retrievePublicUserName(@Nonnull String customerName) {
		throw new UnsupportedOperationException();
	}

	/**
	 * Rebuilds per-module user menus with inaccessible items removed.
	 *
	 * @param user the user whose module menus are recalculated
	 */
	@Override
	public final void resetMenus(@Nonnull User user) {
		UserImpl internalUser = (UserImpl) user;
		for (Module module : user.getCustomer().getModules()) {
			Menu menu = UtilImpl.cloneBySerialization(module.getMenu());
			removeInaccessibleItems(module.getName(), menu, user);
			internalUser.putModuleMenu(module, menu);
		}
	}

	/**
	 * Removes menu entries the user cannot access for the current module.
	 *
	 * <p>Side effects: mutates {@code menu} in place by pruning inaccessible
	 * items and empty groups.
	 *
	 * @param moduleName the module context used for role checks
	 * @param menu the menu tree to prune
	 * @param user the user whose role membership is evaluated
	 */
	@SuppressWarnings("java:S3776") // Complexity OK
	private static void removeInaccessibleItems(@Nonnull String moduleName, @Nonnull Menu menu, @Nonnull User user) {
		// Check all the child items to see if we have access
		Iterator<MenuItem> i = menu.getItems().iterator();
		while (i.hasNext()) {
			MenuItem menuItem = i.next();

			// If we are dealing with a menu group, recurse the check to its menu items
			if (menuItem instanceof Menu menuGroup) {
				removeInaccessibleItems(moduleName, menuGroup, user);

				// If there are no menu items left, remove the menu group as well.
				if (menuGroup.getItems().isEmpty()) {
					i.remove();
				}
			}
			else { // we are dealing with menu items (not a group)
				// Only menu groups have no role names
				Set<String> roleNames = menuItem.getRoleNames();
				if (roleNames == null) {
					throw new IllegalStateException("Menu item " + menuItem.getName() + " in module " + moduleName + " has no role names");
				}

				// item is secured by at least 1 role
				boolean secureMenuItem = (! roleNames.isEmpty());

				// if not a secured item then it is automatically accessible
				boolean accessibleMenuItem = (! secureMenuItem);

				if (! accessibleMenuItem) {
					// check for a role name in the menu item that the user has permissions to.
					for (String roleName : roleNames) {
						if (user.isInRole(moduleName, roleName)) {
							accessibleMenuItem = true;
							break;
						}
					}
				}

				// Remove the menu item if it is not accessible,
				if (! accessibleMenuItem) {
					i.remove();
				}
			}
		}
	}

	/**
	 * Validates customer-level references required for generate-domain.
	 *
	 * <p>This includes home module existence, module entry references and layout
	 * compatibility, and module-qualified role references used by feature flags. The customer's tasks
	 * and behaviour action files are validated by {@link #validateTasksForGenerateDomain}, once its
	 * modules, documents and views have.
	 *
	 * @param customer the customer to validate
	 * @throws MetaDataException when any customer-level reference is invalid
	 */
	@Override
	@SuppressWarnings("java:S3776") // Complexity OK
	public void validateCustomerForGenerateDomain(@Nonnull Customer customer) {
		try {
			Module homeModule = customer.getHomeModule();
			if (homeModule == null) {
				throw new MetaDataException("Repository returned null for [homeModule] in customer " + customer.getName());
			}
		}
		catch (MetaDataException e) {
			throw new MetaDataException("Home Module reference does not reference a module in customer " + customer.getName(), e);
		}

		CustomerImpl customerImpl = (CustomerImpl) customer;

		// NB Module entry names (keys) are in defined order
		for (Entry<String, FormLabelLayout> moduleEntry : customerImpl.getModuleEntries().entrySet()) {
			String moduleName = moduleEntry.getKey();
			FormLabelLayout formLabelLayout = moduleEntry.getValue();

			Module module = null;
			try {
				module = getModule(customer, moduleName);
				if (module == null) {
					throw new MetaDataException("Repository returned null for " + moduleName +
													FOR_CUSTOMER + customer.getName());
				}
			}
			catch (MetaDataException e) {
				throw new MetaDataException("Module reference " + moduleName +
												" does not reference a module in customer " + customer.getName(), e);
			}

			// Catch where we can't convert from top defined to side rendered
			// NB null = side (the default)
			if ((formLabelLayout != FormLabelLayout.top) && (module.getFormLabelLayout() == FormLabelLayout.top)) {
				throw new MetaDataException("Module reference " + moduleName + FOR_CUSTOMER + customer.getName() +
												" has a layout of side but the module is defined with a layout of top and cannot be converted");
			}
		}

		// Validate the role metadata module roles point to valid module roles
		// NB We don't need to check the module name of the role as this is checked when the metadata
		// is converted and we know all module names are correct from the validation performed above.
		for (CustomerRole role : customer.getRoles()) {
			for (CustomerModuleRoleMetaData moduleRole : ((CustomerRoleMetaData) role).getRoles()) {
				String moduleName = moduleRole.getModuleName();
				Module module = getNullSafeModule(customer, moduleName);
				String moduleRoleName = moduleRole.getName();
				if ((moduleRoleName == null) || (module.getRole(moduleRoleName) == null)) {
					throw new MetaDataException("Module role " + moduleRole.getName() +
													" for module " + moduleName +
													" for customer role " + role.getName() +
													" in customer " + customer.getName() +
													" does not reference a valid module role");
				}
			}
		}

		// Validate text search roles point to valid module roles
		validateFeatureRoles(customer, customerImpl.getTextSearchRoles());

		// Validate flag roles point to valid module roles
		validateFeatureRoles(customer, customerImpl.getFlagRoles());

		// Validate switch mode roles point to valid module roles
		validateFeatureRoles(customer, customerImpl.getSwitchModeRoles());

		// Validate cockpit roles point to valid module roles
		validateFeatureRoles(customer, customerImpl.getCockpitRoles());

		// Validate agent roles point to valid module roles
		validateFeatureRoles(customer, customerImpl.getAgentRoles());

		// TODO check the converter type corresponds to the type required.
	}

	/**
	 * Validates every task of every module of a customer, referenced or not, and every behaviour
	 * action file of every document the modules own, loaded whether a view or privilege names it or
	 * not, collecting all their problems before failing once.
	 *
	 * <p>Complexity: O(t + a) validations for t tasks and a action files, each walking its statements
	 * and reading the views it reaches.
	 *
	 * <p>Called by {@code generateDomain} after the customer's modules, documents and views have validated, which the
	 * checks of a task rely on: a document a task names loads, and a list grid's query exists.
	 *
	 * @param customer the customer to validate
	 * @throws MetaDataException naming every problem found, one per line, if there are any
	 */
	@Override
	public void validateTasksForGenerateDomain(@Nonnull Customer customer) {
		List<String> problems = new ArrayList<>();
		for (Module module : customer.getModules()) {
			validateTasks(customer, module, problems);
			validateActionFiles(customer, module, problems);
		}
		if (! problems.isEmpty()) {
			throw new MetaDataException("Customer " + customer.getName() + " has " + problems.size() +
											" problem(s) in its tasks and behaviour action files:\n" +
											String.join("\n", problems));
		}
	}

	/**
	 * Validates every task of a module for a customer, the customer's overrides and additions included. A task whose
	 * validation throws is a problem of its own, naming the exception, so that the other tasks are still listed.
	 *
	 * @param customer the customer
	 * @param module the module
	 * @param problems the problems found so far, one line each, added to
	 */
	private void validateTasks(@Nonnull Customer customer, @Nonnull Module module, @Nonnull List<String> problems) {
		String moduleName = module.getName();
		for (String taskName : getTaskNames(customer, module)) {
			String prefix = "Task " + moduleName + '.' + taskName + ' ';
			TaskMetaData task = null;
			try {
				// a task the module lists is found, or reading its file throws
				task = Objects.requireNonNull(getTask(customer, module, taskName));
			}
			catch (MetaDataException e) {
				problems.add(prefix + "task [" + TaskProblem.LOAD + "] cannot be read: " + messageOf(e));
			}
			if (task != null) {
				try {
					for (TaskProblem problem : TaskValidator.validate(customer, module, task, TaskStore.file)) {
						problems.add(prefix + line(problem));
					}
				}
				catch (RuntimeException e) {
					problems.add(prefix + "task [" + TaskProblem.FAILED + "] " + failure(e));
				}
			}
		}
	}

	/**
	 * Describes an exception that a file's validation threw, as its problem says.
	 *
	 * @param e the exception
	 * @return what failed, naming the exception's class and message
	 */
	private static @Nonnull String failure(@Nonnull RuntimeException e) {
		return "could not be validated: " + e.getClass().getName() + ": " + messageOf(e);
	}

	/**
	 * Validates every behaviour action file of the documents a module owns for a customer, the
	 * customer's overrides and additions included. A file whose validation throws is a problem of
	 * its own, naming the exception, so that the other files are still listed.
	 *
	 * @param customer the customer
	 * @param module the module
	 * @param problems the problems found so far, one line each, added to
	 */
	private void validateActionFiles(@Nonnull Customer customer, @Nonnull Module module, @Nonnull List<String> problems) {
		String moduleName = module.getName();
		for (Entry<String, DocumentRef> entry : module.getDocumentRefs().entrySet()) {
			if (moduleName.equals(entry.getValue().getOwningModuleName())) {
				String documentName = entry.getKey();
				Document document = module.getDocument(customer, documentName);
				for (String actionName : actionFileNames(customer, moduleName, documentName)) {
					String prefix = "Action " + moduleName + '.' + documentName + '.' + actionName + ' ';
					ActionMetaData action = null;
					try {
						// the action's file is there, so it is found, or reading it throws
						action = Objects.requireNonNull(getMetaDataAction(customer, document, actionName));
					}
					catch (MetaDataException e) {
						problems.add(prefix + "action [" + TaskProblem.LOAD + "] cannot be read: " + messageOf(e));
					}
					if (action != null) {
						validateActionFile(customer, document, action, prefix, problems);
					}
				}
			}
		}
	}

	/**
	 * Validates one behaviour action file, its problems (or the exception its validation threw) added as lines.
	 *
	 * @param customer the customer
	 * @param document the action's document
	 * @param action the action
	 * @param prefix the file's name, as each line starts
	 * @param problems the problems found so far, one line each, added to
	 */
	private static void validateActionFile(@Nonnull Customer customer,
											@Nonnull Document document,
											@Nonnull ActionMetaData action,
											@Nonnull String prefix,
											@Nonnull List<String> problems) {
		MetadataExpressionWarnings.file(prefix.trim());
		try {
			for (TaskProblem problem : TaskValidator.validateAction(customer, document, action)) {
				problems.add(prefix + line(problem));
			}
		}
		catch (RuntimeException e) {
			problems.add(prefix + "action [" + TaskProblem.FAILED + "] " + failure(e));
		}
		finally {
			MetadataExpressionWarnings.file(null);
		}
	}

	/**
	 * Returns the names of a document's behaviour action files: the module's and the customer's.
	 *
	 * @param customer the customer
	 * @param moduleName the document's module
	 * @param documentName the document
	 * @return the action names, sorted
	 */
	private @Nonnull Set<String> actionFileNames(@Nonnull Customer customer, @Nonnull String moduleName, @Nonnull String documentName) {
		Set<String> result = new TreeSet<>();
		String folder = MODULES_NAMESPACE + moduleName + '/' + documentName + '/' + ACTIONS_NAMESPACE;
		addActionFileNames(new File(absolutePath + folder), result);
		addActionFileNames(new File(absolutePath + CUSTOMERS_NAMESPACE + customer.getName() + '/' + folder), result);
		return result;
	}

	/**
	 * Adds the names of the behaviour action files in a folder.
	 *
	 * @param folder the folder, which need not exist
	 * @param names the names, added to
	 */
	private static void addActionFileNames(@Nonnull File folder, @Nonnull Set<String> names) {
		File[] files = folder.listFiles((directory, name) -> name.endsWith(ACTION_FILE_SUFFIX));
		if (files != null) {
			for (File file : files) {
				String name = file.getName();
				names.add(name.substring(0, name.length() - ACTION_FILE_SUFFIX.length()));
			}
		}
	}

	/**
	 * Formats a problem as a line of the customer's exception.
	 *
	 * @param problem the problem
	 * @return its path, code and message
	 */
	private static @Nonnull String line(@Nonnull TaskProblem problem) {
		return problem.path() + " [" + problem.code() + "] " + problem.message();
	}

	/**
	 * Returns an exception's message, with its cause's, which names what could not be read.
	 *
	 * @param e the exception
	 * @return the message
	 */
	private static @Nonnull String messageOf(@Nonnull Exception e) {
		Throwable cause = e.getCause();
		return (cause == null) ? String.valueOf(e.getMessage()) : (e.getMessage() + ": " + cause.getMessage());
	}

	/**
	 * Validates module-level metadata required for generate-domain.
	 *
	 * <p>This checks home document constraints, imported query references,
	 * query column bindings and formatter compatibility, menu item references,
	 * action privileges, and role access targets.
	 *
	 * @param customer the customer context used for metadata resolution
	 * @param module the module to validate
	 * @throws MetaDataException when module metadata is inconsistent or invalid
	 */
	@Override
	@SuppressWarnings({"java:S3776", "java:S6541"}) // complexity OK
	public void validateModuleForGenerateDomain(@Nonnull Customer customer, @Nonnull Module module) {
		// if home document is transient then home ref had better be edit
		String homeDocumentName = module.getHomeDocumentName();
		Document homeDocument = module.getDocument(customer, homeDocumentName);
		if ((homeDocument.getPersistent() == null) && (! ViewType.edit.equals(module.getHomeRef()))) { // is transient but not edit
			throw new MetaDataException("Home document " + homeDocumentName +
											FOR_CUSTOMER + customer.getName() +
											IN_MODULE + module.getName() +
											" is transient and therefore the module requires a homeRef of 'edit'.");
		}

		// check query columns and query references
		for (QueryDefinition query : module.getMetadataQueries()) {
			if (query instanceof QueryReferenceImpl reference) { // check all query imports
				Module m = getModule(customer, reference.getModuleRef());
				if (m == null) {
					throw new MetaDataException(IMPORTED_QUERY_PREFIX + query.getName() +
							IN_MODULE + query.getOwningModule().getName() +
							" is referencing unknown module " + reference.getModuleRef());
				}

				if (query instanceof MetaDataQueryReferenceImpl q) {
					MetaDataQueryDefinition imported = m.getMetaDataQuery(q.getRef());
					if (imported == null) {
						throw new MetaDataException(IMPORTED_QUERY_PREFIX + query.getName() +
														IN_MODULE + query.getOwningModule().getName() +
														IS_REFERENCING_UNKNOWN_QUERY + q.getRef() +
														IN_MODULE + reference.getModuleRef());
					}
					else if (getDocument(customer, query.getOwningModule(), imported.getDocumentName()) == null) {
						throw new MetaDataException(IMPORTED_QUERY_PREFIX + query.getName() +
														IN_MODULE + query.getOwningModule().getName() +
														" is referencing query " + q.getRef() +
														IN_MODULE + reference.getModuleRef() +
														" with a driving document of " + imported.getDocumentName() +
														" that does not exist");
					}
				}
				else if ((query instanceof SQLReferenceImpl q) &&
							(m.getMetaDataQuery(q.getRef()) == null)) {
					throw new MetaDataException("Imported SQL query " + query.getName() +
													IN_MODULE + query.getOwningModule().getName() +
													IS_REFERENCING_UNKNOWN_QUERY + q.getRef() +
													IN_MODULE + reference.getModuleRef());
				}
				else if ((query instanceof BizQLReferenceImpl q) &&
							(m.getMetaDataQuery(q.getRef()) == null)) {
					throw new MetaDataException("Imported BizQL query " + query.getName() +
													IN_MODULE + query.getOwningModule().getName() +
													IS_REFERENCING_UNKNOWN_QUERY + q.getRef() +
													IN_MODULE + reference.getModuleRef());
				}
			}
			else if (query instanceof MetaDataQueryDefinition documentQuery) {
				Module queryDocumentModule = documentQuery.getDocumentModule(customer);
				Document queryDocument = queryDocumentModule.getDocument(customer, documentQuery.getDocumentName());
				for (MetaDataQueryColumn column : documentQuery.getColumns()) {
					String binding = column.getBinding();
					if (binding != null) {
						// Check that the column binding is valid/exists
						TargetMetaData target = null;
						try {
							target = BindUtil.getMetaDataForBinding(customer,
																		queryDocumentModule,
																		queryDocument,
																		binding);
						}
						catch (MetaDataException e) {
							throw new MetaDataException(QUERY_PREFIX + query.getName() +
															IN_MODULE + query.getOwningModule().getName() +
															WITH_COLUMN_BINDING + binding +
															IS_NOT_VALID_BINDING, e);
						}

						final Document targetDocument = target.getDocument();
						final Attribute targetAttribute = target.getAttribute();

						MetaDataQueryProjectedColumn projectedColumn = (column instanceof MetaDataQueryProjectedColumn pc) ? pc : null;

						// Check that non-persistent column bindings are not sortable, filterable or editable
						if ((projectedColumn != null) &&
								(projectedColumn.isSortable() || projectedColumn.isFilterable() || projectedColumn.isEditable())) {
							boolean nonPersistent = false;
							// target document is non-persistent and not a mapped document
							if (! targetDocument.isPersistable()) {
								nonPersistent = true;
							}
							// target attribute is a non-persistent non-implicit attribute
							else if ((targetAttribute != null) &&
										(! BindUtil.isImplicit(targetAttribute.getName())) &&
										(! targetAttribute.isPersistent())) {
								nonPersistent = true;
							}
							else {
								// Test for a compound binding and any of the interim relations or documents along the way are not persistent
								int lastDotIndex = binding.lastIndexOf('.');
								if (lastDotIndex > 0) { // compound
									Module owningModule = queryDocumentModule;
									Document owningDocument = queryDocument;

									// Tokenise the relation bindings up to the ultimate binding (which we know is OK from the above tests)
									StringTokenizer tokenizer = new StringTokenizer(binding.substring(0, lastDotIndex), ".");
									while (tokenizer.hasMoreTokens()) {
										// Test if document is not persistent or mapped
										// Note that mapped is allowed through an interim binding
										if (owningDocument.getPersistent() == null) {
											nonPersistent = true;
											break;
										}

										// Check if relation is not persistent
										String relationBindingPart = tokenizer.nextToken();
										TargetMetaData relationTarget = BindUtil.getMetaDataForBinding(customer, owningModule, owningDocument, relationBindingPart);
										Relation relationAttribute = (Relation) relationTarget.getAttribute();
										// Attribute could be null if 'parent' binding part is used in query
										if (relationAttribute == null) { // "parent" binding
											owningDocument = relationTarget.getDocument().getParentDocument(customer);
											if (owningDocument == null) {
												throw new MetaDataException(QUERY_PREFIX + query.getName() +
																				IN_MODULE + query.getOwningModule().getName() +
																				WITH_COLUMN_BINDING + binding +
																				IS_NOT_VALID_BINDING);
											}
										}
										else { // relation binding
											if (! relationAttribute.isPersistent()) {
												nonPersistent = true;
												break;
											}
											owningDocument = BindUtil.getRelatedDocument(customer, owningModule, owningDocument, relationAttribute);
										}
										owningModule = customer.getModule(owningDocument.getOwningModuleName());
									}
								}
							}

							if (nonPersistent) {
								throw new MetaDataException(QUERY_PREFIX + query.getName() +
																IN_MODULE + query.getOwningModule().getName() +
																WITH_COLUMN_BINDING + binding +
																" references a transient (or mapped) attribute and should not be sortable, filterable or editable.");
							}
						}

						// Check that the formatter or customerFormatter are compatible if defined
						if ((projectedColumn != null) && (targetAttribute != null)) {
							AttributeType targetAttributeType = targetAttribute.getAttributeType();
							FormatterName formatterName = projectedColumn.getFormatterName();
							if (formatterName != null) {
								// Check any implicit formatter is compatible with the column attribute type
								// TODO This is a hack for the chicken and egg enum generation problem to be solved by making generate domain 2 phased.
								// Class<?> targetAttributeImplementingType = targetAttribute.getImplementingType();
								Class<?> targetAttributeImplementingType = getImplementingTypeForGenerateDomainValidation(targetAttribute);
								if ((targetAttributeImplementingType != null) &&
										(! formatterName.getFormatter().getValueType().isAssignableFrom(targetAttributeImplementingType))) {
									throw new MetaDataException(QUERY_PREFIX + query.getName() +
																IN_MODULE + query.getOwningModule().getName() +
																WITH_COLUMN_BINDING + binding +
																" has formatter " + formatterName.name() +
																" for type " + formatterName.getFormatter().getValueType() +
																" but the column binding is to attribute type " + targetAttributeType +
																" of incompatible type " + targetAttributeImplementingType);
								}
							}
							String customFormatterName = projectedColumn.getCustomFormatterName();
							if (customFormatterName != null) {
								// Check any custom formatter is compatible with the column attribute type
								// NB Formatter existence checked in ModuleMetaData.convert()
								Formatter<?> formatter = Formatters.get(customFormatterName);
								// TODO This is a hack for the chicken and egg enum generation problem to be solved by making generate domain 2 phased.
								// Class<?> targetAttributeImplementingType = targetAttribute.getImplementingType();
								Class<?> targetAttributeImplementingType = getImplementingTypeForGenerateDomainValidation(targetAttribute);
								if ((formatter != null) &&
										(targetAttributeImplementingType != null) &&
										(! formatter.getValueType().isAssignableFrom(targetAttributeImplementingType))) {
									throw new MetaDataException(QUERY_PREFIX + query.getName() +
																IN_MODULE + query.getOwningModule().getName() +
																WITH_COLUMN_BINDING + binding +
																" has formatter " + customFormatterName +
																" for type " + formatter.getValueType() +
																" but the column binding is to attribute type " + targetAttributeType +
																" of incompatible type " + targetAttributeImplementingType);
								}
							}
						}

						// Customer overridden documents that are used in metadata queries cause an error unless
						// <association>.bizId is used as the binding.
						if ((targetAttribute != null) &&
								AttributeType.association.equals(targetAttribute.getAttributeType()) &&
								(column.getFilterOperator() != null)) {
							throw new MetaDataException(QUERY_PREFIX + query.getName() +
															IN_MODULE + query.getOwningModule().getName() +
															WITH_COLUMN_BINDING + binding +
															" references an association which has a column filter defined.  Use [" +
															binding + ".bizId] as the binding for the column.");
						}
					}
					else if ((column instanceof MetaDataQueryProjectedColumn projectedColumn) &&
								(projectedColumn.getExpression() != null) &&
								projectedColumn.isFilterable()) {
						// Expression columns can be sorted but not filtered, as a filter needs a binding
						throw new MetaDataException(QUERY_PREFIX + query.getName() +
														IN_MODULE + query.getOwningModule().getName() +
														" with column " + column.getName() +
														" has an expression and should not be filterable. Set filterable=\"false\" on the column.");
					}
				}
			}
		}

		// check menu items
		checkMenu(module.getMenu().getItems(), customer, module);

		// check action privilege references an action in the given document view
		for (Role role : module.getRoles()) {
			RoleImpl roleImpl = (RoleImpl) role;
			for (Privilege privilege : roleImpl.getPrivileges()) {
				if (privilege instanceof ActionPrivilege actionPrivilege) {
					String actionPrivilegeName = actionPrivilege.getName();
					Document actionDocument = module.getDocument(customer, actionPrivilege.getDocumentName());
					if (getClassAction(customer, actionDocument, actionPrivilegeName, false, false) == null) {
						if (getMetaDataAction(customer, actionDocument, actionPrivilegeName) == null) {
							throw new MetaDataException("Action privilege " + actionPrivilege.getName() +
															FOR_CUSTOMER + customer.getName() +
															IN_MODULE + module.getName() +
															" for document " + actionDocument.getName() +
															" for role " + role.getName() +
															" does not reference a valid action");
						}
					}
				}
			}

			// Check modelAggregate and previousComplete UserAccesses
			for (UserAccess access : roleImpl.getAccesses().keySet()) {
				if (access.isModelAggregate()) {
					Document accessDocument = module.getDocument(customer, getAccessDocumentName(access));
					String modelName = getAccessComponent(access);
					try {
						getModel(customer, accessDocument, modelName, false);
					}
					catch (Exception e) {
						throw new MetaDataException(USER_ACCESS_PREFIX + access.toString() +
														USER_ACCESS_MODULE_SUFFIX + module.getName() +
														IS_FOR_MODEL + modelName +
														WHICH_DOES_NOT_EXIST,
														e);
					}
				}
				else if (access.isDynamicImage()) {
					Document accessDocument = module.getDocument(customer, getAccessDocumentName(access));
					String imageName = getAccessComponent(access);
					try {
						getDynamicImage(customer, accessDocument, imageName, false);
					}
					catch (Exception e) {
						throw new MetaDataException(USER_ACCESS_PREFIX + access.toString() +
														USER_ACCESS_MODULE_SUFFIX + module.getName() +
														" is for dynamic image " + imageName +
														WHICH_DOES_NOT_EXIST,
														e);
					}
				}
				else if (access.isPreviousComplete() || access.isContent()) {
					Document accessDocument = module.getDocument(customer, getAccessDocumentName(access));
					String binding = getAccessComponent(access);
					try {
						BindUtil.getMetaDataForBinding(customer, module, accessDocument, binding);
					}
					catch (MetaDataException e) {
						throw new MetaDataException(USER_ACCESS_PREFIX + access.toString() +
														USER_ACCESS_MODULE_SUFFIX + module.getName() +
														" with binding " + binding +
														IS_NOT_VALID_BINDING, e);
					}
				}
				else if (access.isReport()) {
					String reportModuleName = access.getModuleName();
					String reportDocumentName = getAccessDocumentName(access);
					String reportName = getAccessComponent(access);
					Document reportDocument = customer.getModule(reportModuleName).getDocument(customer, reportDocumentName);
					if (getReportFileName(customer, reportDocument, reportName) == null) { // not found
						throw new MetaDataException(USER_ACCESS_PREFIX + access.toString() +
														USER_ACCESS_MODULE_SUFFIX + module.getName() +
														" for module/document/report " + reportModuleName + "/" +
														reportDocumentName + "/" + reportName +
														" does not exist.");
					}
				}
			}
		}
	}

	/**
	 * Validates menu items recursively for document, query, model, and map integrity.
	 *
	 * @param items menu items to validate
	 * @param customer the customer context used for metadata resolution; may be {@code null}
	 * @param module the owning module
	 * @throws MetaDataException when any menu item references invalid metadata
	 */
	@SuppressWarnings({"java:S3776", "java:S6541"}) // complexity OK
	private void checkMenu(@Nonnull List<MenuItem> items, @Nullable Customer customer, @Nonnull Module module) {
		for (MenuItem item : items) {
			if (item instanceof MenuGroup group) {
				checkMenu(group.getItems(), customer, module);
			}
			else {
				if (item instanceof AbstractDocumentMenuItem documentItem) {
					String documentName = documentItem.getDocumentName();
					Document document = null;
					if (documentName != null) {
						try {
							document = module.getDocument(customer, documentName);
						}
						catch (Exception e) {
							throw new MetaDataException(MENU_PREFIX + item.getName() +
															USER_ACCESS_MODULE_SUFFIX + module.getName() +
															IS_FOR_DOCUMENT + documentName +
															WHICH_DOES_NOT_EXIST, e);
						}
						// NB Only EditItems or ListModel ListItems can be to a transient document
						if (document.getPersistent() == null) { // non-persistent document
							boolean listModelItem = false;
							if (item instanceof AbstractDocumentOrQueryOrModelMenuItem dataItem) {
								listModelItem = (dataItem.getQueryName() == null) && (dataItem.getModelName() != null);
							}
							boolean editItem = (item instanceof EditItem);
							if (! (listModelItem || editItem)) {
								throw new MetaDataException(MENU_PREFIX + item.getName() +
																USER_ACCESS_MODULE_SUFFIX + module.getName() +
																IS_FOR_DOCUMENT + documentName +
																" which is not persistent.");
							}
						}
					}

					if (item instanceof AbstractDocumentOrQueryOrModelMenuItem dataItem) {
						String queryName = dataItem.getQueryName();
						MetaDataQueryDefinition query = null;
						if (queryName != null) {
							query = module.getMetaDataQuery(queryName);
							if (query == null) {
								throw new MetaDataException(MENU_PREFIX + item.getName() +
																USER_ACCESS_MODULE_SUFFIX + module.getName() +
																" is for query " + queryName +
																WHICH_DOES_NOT_EXIST);
							}
							// Can't check query references here as we cannot call MetaDataQueryDefinitionImpl.getTarget() as we have no
							// persistence or customer set, but the query reference itself checks that the driving document exists (is imported).
							if (query instanceof MetaDataQueryDefinitionImpl) { // not a reference
								documentName = query.getDocumentName();
								document = module.getDocument(customer, documentName);
							}
						}

						String modelName = dataItem.getModelName();
						if (modelName != null) {
							// NB model menu items require a document when the module metadata is converted
							if (document == null) {
								throw new MetaDataException(MENU_PREFIX + item.getName() +
																USER_ACCESS_MODULE_SUFFIX + module.getName() +
																IS_FOR_MODEL + modelName +
																" but has no document.");
							}
							try {
								if (item instanceof ListItem) { // includes TreeItem
									ListModel<Bean> model = getListModel(customer, document, modelName, false);
									// Check driving document can be obtained to ensure bindings and accesses can be calculated
									model.getDrivingDocument();
								}
								else if (item instanceof MapItem) {
									getMapModel(customer, document, modelName, false);
								}
							}
							catch (Exception e) {
								throw new MetaDataException(MENU_PREFIX + item.getName() +
																USER_ACCESS_MODULE_SUFFIX + module.getName() +
																IS_FOR_MODEL + documentName + '.' + modelName +
																" which does not exist or cannot be instantiated.",
																e);
							}
						}

						if (item instanceof TreeItem) {
							// Not a model, then its a query or document so check the document is hierarchical
							if ((modelName == null) && (documentName != null) && (document != null)) {
								if (! documentName.equals(document.getParentDocumentName())) {
									throw new MetaDataException("Tree Menu [" + item.getName() +
																	USER_ACCESS_MODULE_SUFFIX + module.getName() +
																	IS_FOR_DOCUMENT + document.getName() +
																	" which is not hierarchical.");
								}
							}
						}
						else if (item instanceof MapItem mapItem) {
							if (document != null) {
								// Check binding is valid
								// NB the geometry binding is required when the module metadata is converted
								String binding = mapItem.getGeometryBinding();
								if (binding == null) {
									throw new MetaDataException(MAP_MENU_PREFIX + item.getName() +
																	USER_ACCESS_MODULE_SUFFIX + module.getName() +
																	" has no geometryBinding.");
								}
								try {
									TargetMetaData target = BindUtil.getMetaDataForBinding(customer, module, document, binding);
									Attribute attribute = target.getAttribute();
									if ((attribute == null) ||
											(! AttributeType.geometry.equals(attribute.getAttributeType()))) {
										throw new MetaDataException(MAP_MENU_PREFIX + item.getName() +
																		USER_ACCESS_MODULE_SUFFIX + module.getName() +
																		HAS_GEOMETRY_BINDING_OF + binding +
																		" which is not a geometry.");
									}
								}
								catch (Exception e) {
									throw new MetaDataException(MAP_MENU_PREFIX + item.getName() +
																	USER_ACCESS_MODULE_SUFFIX + module.getName() +
																	HAS_GEOMETRY_BINDING_OF + binding +
																	WHICH_DOES_NOT_EXIST,
																	e);
								}

								// If the query is defined and not polymorphic, check that the binding is in the query.
								if ((queryName == null) && (documentName != null)) { // default document query
									query = module.getDocumentDefaultQuery(customer, documentName);
								}
								if (query != null) {
									if (! Boolean.TRUE.equals(query.getPolymorphic())) {
										if (query.getColumns().stream().noneMatch(c -> ((c instanceof MetaDataQueryProjectedColumn projected) && binding.equals(projected.getBinding())))) {
											throw new MetaDataException(MAP_MENU_PREFIX + item.getName() +
																			USER_ACCESS_MODULE_SUFFIX + module.getName() +
																			HAS_GEOMETRY_BINDING_OF + binding +
																			" which is not a column in the " +
																			((queryName == null) ? "default query" : "query " + queryName) +
																			". Either add the column (preferable) to the query or set the query to be polymorphic.");
										}
									}
								}
							}
						}
					}
				}
			}
		}
	}

	/**
	 * Validates document-level metadata required for generate-domain.
	 *
	 * <p>This checks condition expressions, bizKey expressions, parent document,
	 * attribute defaults, relation targets, ordering bindings, inverse mappings,
	 * and unique-constraint message bindings.
	 *
	 * @param customer the customer context used for metadata resolution
	 * @param document the document to validate
	 * @throws MetaDataException when document metadata is inconsistent or invalid
	 */
	@Override
	@SuppressWarnings({"java:S3776", "java:S6541"}) // complexity OK
	public void validateDocumentForGenerateDomain(@Nonnull Customer customer, @Nonnull Document document) {
		String documentIdentifier = document.getOwningModuleName() + '.' + document.getName();
		Module module = getNullSafeModule(customer, document.getOwningModuleName());

		// Check conditions
		for (String conditionName : document.getConditionNames()) {
			// Check expression conditions
			Condition condition = document.getCondition(conditionName);
			if (condition == null) {
				throw new IllegalStateException("Condition " + conditionName + IN_DOCUMENT + documentIdentifier + " is named but not defined");
			}
			String expression = condition.getExpression();
			if (BindUtil.isSkyveExpression(expression)) {
				String error = MetadataExpressionWarnings.advise(ExpressionEvaluator.validate(expression, Boolean.class, customer, module, document),
																	expression,
																	customer,
																	document,
																	Boolean.class);
				if (error != null) {
					throw new MetaDataException("Condition " + conditionName + IN_DOCUMENT + documentIdentifier + " with expression " + expression + " has an error : " + error);
				}
				MetadataExpressionWarnings.checkExpression(DOCUMENT_WHERE + documentIdentifier + ", condition " + conditionName,
															expression,
															customer,
															document,
															GateType.BOOLEAN);
			}
		}

		// Check the bizKey expression, if defined
		String bizKeyExpression = document.getBizKeyExpression();
		if (bizKeyExpression != null) {
			String error = MetadataExpressionWarnings.adviseMessage(BindUtil.validateMessageExpressions(bizKeyExpression, customer, document),
																		bizKeyExpression,
																		customer,
																		document);
			if (error != null) {
				throw new MetaDataException("The biz key [expression] defined contains malformed binding expressions in document " + documentIdentifier + ": " + error);
			}
			MetadataExpressionWarnings.checkMessage(DOCUMENT_WHERE + documentIdentifier + ", bizKey", bizKeyExpression, customer, document);
		}

		// If document has a parentDocument defined, ensure that it exists in the document's module.
		try {
			document.getParentDocument(customer);
		}
		catch (@SuppressWarnings("unused") MetaDataException e) {
			throw new MetaDataException("The document " + documentIdentifier +
											" has a parent document of " +
											document.getParentDocumentName() + " that does not exist in this module.");
		}

		// NOTE - Persistent etc is checked when generating documents as it is dependent on the hierarchy and persistence strategy etc

		// Check attributes
		for (Attribute attribute : document.getAttributes()) {
			// TODO for all fields that hasDomain is true, ensure that a bizlet exists and it returns domain values (collection length not zero)
			// TODO for all composition collections (ie reference a document that has a parentDocument = to this one) - no queryName is defined on the collection.
			// TODO for all aggregation collections (ie reference a document that has does not have a parentDocument = to this one {or parentDocument is not defined}) - a queryName must be defined on the collection.

			if (attribute instanceof Field field) {
				// Check the default value expressions, if defined
				String defaultValue = field.getDefaultValue();
				if (defaultValue != null) {
					String attributeName = field.getName();
					String where = DOCUMENT_WHERE + documentIdentifier + ", attribute " + attributeName + " default value";
					// We can get a MetaDataException out of this when an enumeration that have not been generated previously is asked for its type
					// In this case, we can only validate so far as we don;t have the Java type
					Class<?> type = null;
					try {
						type = attribute.getImplementingType();
					}
					catch (MetaDataException e) { // thrown when enumerations haven't been generated yet
						if (! (attribute instanceof Enumeration)) {
							throw e;
						}
					}

					if (String.class.equals(type)) {
						if (BindUtil.containsSkyveExpressions(defaultValue)) {
							String error = MetadataExpressionWarnings.adviseMessage(BindUtil.validateMessageExpressions(defaultValue, customer, document),
																						defaultValue,
																						customer,
																						document);
							if (error != null) {
								throw new MetaDataException(DEFAULT_VALUE_PREFIX + defaultValue + " is not a valid expression for attribute " +
																module.getName() + '.' + document.getName() + '.' + attributeName + ": " + error);
							}
							MetadataExpressionWarnings.checkMessage(where, defaultValue, customer, document);
						}
						// NB nothing to do here as its a string already
					}
					else {
						if (BindUtil.isSkyveExpression(defaultValue)) {
							String error = MetadataExpressionWarnings.advise(ExpressionEvaluator.validate(defaultValue, type, customer, module, document),
																				defaultValue,
																				customer,
																				document,
																				type);
							if (error != null) {
								throw new MetaDataException(DEFAULT_VALUE_PREFIX + defaultValue + " is not a valid expression for attribute " +
																module.getName() + '.' + document.getName() + '.' + attributeName + ": " + error);
							}
							MetadataExpressionWarnings.checkExpression(where, defaultValue, customer, document, (type == null) ? null : GateType.of(type));
						}
						else {
							// Don't test enumerations that have not been generated previously - their default value should be the enumeration name constant.
							// If it is wrong then its a compile time error, and we don't wanna depend on the generated class to validate - chicken and egg.
							if (type != null) {
								try {
									BindUtil.fromSerialised(type, defaultValue);
								}
								catch (Exception e) {
									throw new MetaDataException(DEFAULT_VALUE_PREFIX + defaultValue + " for attribute " +
																	module.getName() + '.' + document.getName() + '.' + attributeName + " is not coercible to type " + type +
																	".  Date based types should be expressed as a standard XML date format - YYYY-MM-DD or YYYY-MM-DDTHH24:MM:SS", e);
								}
							}
						}
					}
				}
			}
			else if (attribute instanceof Reference reference) {
				// Check the document points to a document that exists within this module
				String targetDocumentName = reference.getDocumentName();
				DocumentRef targetDocumentRef = module.getDocumentRefs().get(targetDocumentName);
				if (targetDocumentRef == null) {
					throw new MetaDataException(TARGET_DOCUMENT_NAME_OF +
													targetDocumentName + IN_REFERENCE +
													reference.getName() + IN_DOCUMENT +
													documentIdentifier + " is not a valid document reference in this module.");
				}
				Document targetDocument = module.getDocument(customer, targetDocumentName);

				// Check the query (if defined) points to a query of the required document type
				String queryName = reference.getQueryName();
				if (queryName != null) {
					MetaDataQueryDefinition query = module.getMetaDataQuery(queryName);
					if (query == null) {
						throw new MetaDataException("The target [queryName] of " +
														queryName + IN_REFERENCE +
														reference.getName() + IN_DOCUMENT +
														documentIdentifier + " is not a valid document query in this module.");
					}

					String queryDocumentName = query.getDocumentName();
					if (! targetDocumentName.equals(queryDocumentName)) {
						throw new MetaDataException("The target [queryName] of " +
														queryName + IN_REFERENCE +
														reference.getName() + IN_DOCUMENT +
														documentIdentifier + " references a document query for document " +
														queryDocumentName + ", not document " + targetDocumentName);
					}
				}

				// Check collection order by bindings are valid
				if (reference instanceof Collection collection) {
					Module targetModule = getNullSafeModule(customer, targetDocument.getOwningModuleName());
					for (Ordering ordering : collection.getOrdering()) {
						String by = ordering.getBy();
						TargetMetaData target = null;
						try {
							target = BindUtil.validateBinding(customer, targetModule, targetDocument, by);
						}
						catch (MetaDataException e) {
							throw new MetaDataException("The order by binding of " + by + " in collection " + collection.getName() +
															IN_DOCUMENT +  documentIdentifier + " is invalid", e);
						}
						if (! BindUtil.isAScalarType(target.getType())) {
							throw new MetaDataException("The order by binding of " + by + " in collection " + collection.getName() +
															IN_DOCUMENT +  documentIdentifier + " is not scalar.");
						}
					}
				}

				boolean dynamicDocument = document.isDynamic();
				boolean dynamicTargetDocument = targetDocument.isDynamic();

				// Disallow a dynamic embedded association to a static document (can't save it in hibernate without a static owner)
				if (dynamicDocument && (! dynamicTargetDocument) && (reference.getType() == AssociationType.embedded)) {
					throw new MetaDataException("The dynamic embedded association " + reference.getName() +
													IN_DOCUMENT + documentIdentifier + " references document " +
													targetDocumentName + " which is not a dynamic document. Dynamic embedded associations to static documents are not permitted.");
				}

				// Disallow a dynamic child collection to a static document (can't save it in hibernate without a static owner)
				if (dynamicDocument && (! dynamicTargetDocument) && (reference.getType() == CollectionType.child)) {
					throw new MetaDataException("The dynamic child collection " + reference.getName() +
													IN_DOCUMENT + documentIdentifier + " references document " +
													targetDocumentName + " which is not a dynamic document. Dynamic child collections to static documents are not permitted.");
				}
			}
			else if (attribute instanceof Inverse) {
				// Check that the document name and reference name point to a reference
				AbstractInverse inverse = (AbstractInverse) attribute;
				String targetDocumentName = inverse.getDocumentName();
				DocumentRef inverseDocumentRef = module.getDocumentRefs().get(targetDocumentName);
				if (inverseDocumentRef == null) {
					throw new MetaDataException(TARGET_DOCUMENT_NAME_OF +
													targetDocumentName + IN_INVERSE +
													inverse.getName() + IN_DOCUMENT +
													documentIdentifier + " is not a valid document reference in this module.");
				}
				Module targetModule = module;
				String targetModuleName = inverseDocumentRef.getReferencedModuleName();
				if (targetModuleName != null) {
					targetModule = getNullSafeModule(customer, targetModuleName);
				}
				Document targetDocument = getDocument(customer, targetModule, targetDocumentName);
				if (targetDocument == null) {
					throw new MetaDataException(TARGET_DOCUMENT_NAME_OF +
													targetDocumentName + IN_INVERSE +
													inverse.getName() + IN_DOCUMENT +
													documentIdentifier + " cannot be found.");
				}

				String targetReferenceName = inverse.getReferenceName();
				Reference targetReference = targetDocument.getReferenceByName(targetReferenceName);
				if (targetReference == null) {
					throw new MetaDataException(TARGET_REFERENCE_NAME_OF +
													targetReferenceName + IN_INVERSE +
													inverse.getName() + IN_DOCUMENT +
													documentIdentifier + " is not a valid reference within the document " +
													targetModule.getName() + '.' + targetDocumentName);
				}
				boolean one = InverseCardinality.one.equals(inverse.getCardinality());
				if (targetReference instanceof Collection collection) {
					if (one) {
						throw new MetaDataException(TARGET_REFERENCE_NAME_OF +
														targetReferenceName + IN_INVERSE +
														inverse.getName() + IN_DOCUMENT +
														documentIdentifier + " points to a valid collection within the document " +
														targetModule.getName() + '.' + targetDocumentName +
														" but the cardinality of the inverse is set to one.");
					}
					if (CollectionType.child.equals(collection.getType())) {
						throw new MetaDataException(TARGET_REFERENCE_NAME_OF +
														targetReferenceName + IN_INVERSE +
														inverse.getName() + IN_DOCUMENT +
														documentIdentifier + " points to a valid collection within the document " +
														targetModule.getName() + '.' + targetDocumentName +
														" but the collection is a child collection.  The [parent] attribute should be used instead of an inverse reference.");
					}
				}
				inverse.setRelationship(inverse.relationshipTo(targetReference));
			}
		}

		// Check the message binding expressions, if present
		List<UniqueConstraint> constraints = document.getUniqueConstraints();
		for (UniqueConstraint constraint : constraints) {
			String constraintName = constraint.getName();
			String message = constraint.getMessage();
			String error = MetadataExpressionWarnings.adviseMessage(BindUtil.validateMessageExpressions(message, customer, document),
																		message,
																		customer,
																		document);
			if (error != null) {
				throw new MetaDataException("The unique constraint [message] contains malformed binding expressions in constraint " +
												constraintName + IN_DOCUMENT + documentIdentifier + ": " + error);
			}
			MetadataExpressionWarnings.checkMessage(DOCUMENT_WHERE + documentIdentifier + ", unique constraint " + constraintName + " message",
														message,
														customer,
														document);
		}
		// TODO check binding in uniqueConstraint.fieldReference.ref as above and ensure the binding is persistent
	}

	/**
	 * Validates a view and its access declarations for generate-domain.
	 *
	 * <p>Runs structural validation via {@code ViewValidator} and then validates
	 * model, image, binding, and report targets referenced by computed accesses.
	 *
	 * @param customer the customer context used for metadata resolution
	 * @param document the document owning the view
	 * @param view the view to validate
	 * @param uxui the UX/UI variant key
	 * @throws MetaDataException when view metadata or access targets are invalid
	 */
	@Override
	@SuppressWarnings("java:S3776") // Complexity OK
	public void validateViewForGenerateDomain(@Nonnull Customer customer, @Nonnull Document document, @Nonnull View view, @Nonnull String uxui) {
		CustomerImpl customerImpl = (CustomerImpl) customer;
		ViewImpl viewImpl = (ViewImpl) view;
		new ViewValidator(viewImpl, this, customerImpl, (DocumentImpl) document, uxui).visit();

		// Check modelAggregate and previousComplete UserAccesses
		Set<UserAccess> accesses = viewImpl.getAccesses(customerImpl, document, uxui);
		if (accesses != null) { // can be null if access control is turned off
			for (UserAccess access : accesses) {
				if (access.isModelAggregate()) {
					String modelName = getAccessComponent(access);
					try {
						getModel(customer, document, modelName, false);
					}
					catch (Exception e) {
						throw new MetaDataException(USER_ACCESS_PREFIX + access.toString() +
														IN_MODULE_DOCUMENT + document.getOwningModuleName() + '.' + document.getName() +
														IN_VIEW + view.getName() +
														IS_FOR_MODEL + modelName +
														WHICH_DOES_NOT_EXIST,
														e);
					}
				}
				else if (access.isDynamicImage()) {
					String imageName = getAccessComponent(access);
					try {
						getDynamicImage(customer, document, imageName, false);
					}
					catch (Exception e) {
						throw new MetaDataException(USER_ACCESS_PREFIX + access.toString() +
														IN_MODULE_DOCUMENT + document.getOwningModuleName() + '.' + document.getName() +
														IN_VIEW + view.getName() +
														" is for dynamic image " + imageName +
														WHICH_DOES_NOT_EXIST,
														e);
					}
				}
				else if (access.isPreviousComplete() || access.isContent()) {
					final Module module = getNullSafeModule(customer, document.getOwningModuleName());
					final String binding = getAccessComponent(access);
					try {
						BindUtil.getMetaDataForBinding(customer, module, document, binding);
					}
					catch (MetaDataException e) {
						throw new MetaDataException(USER_ACCESS_PREFIX + access.toString() +
														IN_MODULE_DOCUMENT + module.getName() + '.' + document.getName() +
														IN_VIEW + view.getName() +
														" with binding " + binding +
														IS_NOT_VALID_BINDING, e);
					}
				}
				else if (access.isReport()) {
					String reportModuleName = access.getModuleName();
					String reportDocumentName = getAccessDocumentName(access);
					String reportName = getAccessComponent(access);
					Document reportDocument = customer.getModule(reportModuleName).getDocument(customer, reportDocumentName);
					if (getReportFileName(customer, reportDocument, reportName) == null) { // not found
						final Module module = getNullSafeModule(customer, document.getOwningModuleName());
						throw new MetaDataException(USER_ACCESS_PREFIX + access.toString() +
														IN_MODULE_DOCUMENT + module.getName() + '.' + document.getName() +
														IN_VIEW + view.getName() +
														" for module/document/report " + reportModuleName + "/" +
														reportDocumentName + "/" + reportName +
														" does not exist.");
					}
				}
			}
		}
	}

	/**
	 * TODO This is a hack for the chicken and egg enum generation problem to be solved by making generate domain 2 phased.
	 * Generated enum classes may not exist yet during generateDomain validation.
	 * In this case, skip type compatibility checks and allow generation to continue.
	 *
	 * Returns an attribute implementing type for validation when available.
	 *
	 * <p>During generate-domain validation, enum classes can be temporarily
	 * unavailable because generation has not yet completed. In that specific case,
	 * this method returns {@code null} so callers can defer strict type checks.
	 *
	 * @param attribute the attribute whose implementing type is required
	 * @return the implementing type, or {@code null} when enum class loading is not yet possible
	 */
	static @Nullable Class<?> getImplementingTypeForGenerateDomainValidation(@Nonnull Attribute attribute) {
		try {
			return attribute.getImplementingType();
		}
		catch (MetaDataException e) {
			if ((attribute instanceof Enumeration) && Enumeration.isEnumClassLoadingFailure(e)) {
				return null;
			}
			throw e;
		}
	}

	/**
	 * Validates module-qualified feature roles against declared module roles.
	 *
	 * <p>Each entry must be in {@code module.role} format and resolve to an
	 * existing role in the referenced module.
	 *
	 * @param customer the owning customer context
	 * @param featureRoles module-qualified role names to validate
	 */
	private void validateFeatureRoles(@Nonnull Customer customer, @Nonnull Set<String> featureRoles) {
		for (String textSearchModuleRole : featureRoles) {
			String[] moduleAndRoleName = textSearchModuleRole.split("\\.");
			String moduleName = moduleAndRoleName[0];
			Module module = getNullSafeModule(customer, moduleName);
			String roleName = moduleAndRoleName[1];
			if (module.getRole(roleName) == null) {
				throw new MetaDataException("Module role " + roleName +
						" for module " + moduleName +
						" does not reference a valid module role");
			}
		}
	}

	/**
	 * Resolves a module that is known to exist for the customer, such as a document's owning module
	 * or a module that has already been validated as a customer module entry.
	 *
	 * @param customer the customer context
	 * @param moduleName the module name
	 * @return the module; never {@code null}
	 * @throws MetaDataException when the repository cannot resolve the module
	 */
	private @Nonnull Module getNullSafeModule(@Nonnull Customer customer, @Nonnull String moduleName) {
		Module result = getModule(customer, moduleName);
		if (result == null) {
			throw new MetaDataException("Repository returned null for module " + moduleName + FOR_CUSTOMER + customer.getName());
		}
		return result;
	}

	/**
	 * Returns the document name of a user access that is always created with one
	 * (model aggregate, dynamic image, previous complete, content and report accesses).
	 *
	 * @param access the user access
	 * @return the document name; never {@code null}
	 * @throws IllegalStateException when the access has no document name
	 */
	private static @Nonnull String getAccessDocumentName(@Nonnull UserAccess access) {
		String result = access.getDocumentName();
		if (result == null) {
			throw new IllegalStateException(USER_ACCESS_PREFIX + access + "] has no document name");
		}
		return result;
	}

	/**
	 * Returns the component (model, image, binding or report name) of a user access that is always
	 * created with one (every access type except singular).
	 *
	 * @param access the user access
	 * @return the component; never {@code null}
	 * @throws IllegalStateException when the access has no component
	 */
	private static @Nonnull String getAccessComponent(@Nonnull UserAccess access) {
		String result = access.getComponent();
		if (result == null) {
			throw new IllegalStateException(USER_ACCESS_PREFIX + access + "] has no component");
		}
		return result;
	}
}
