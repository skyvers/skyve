package org.skyve.metadata.repository;

import java.sql.Connection;
import java.util.List;
import java.util.Optional;
import java.util.function.Consumer;

import org.skyve.domain.Bean;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.repository.behaviour.ActionMetaData;
import org.skyve.impl.metadata.repository.behaviour.BizletMetaData;
import org.skyve.impl.metadata.repository.router.Router;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.util.UtilImpl;
import org.skyve.job.UserJobSchedule;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.controller.BizExportAction;
import org.skyve.metadata.controller.BizImportAction;
import org.skyve.metadata.controller.DownloadAction;
import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.UploadAction;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Extends;
import org.skyve.metadata.model.Persistent;
import org.skyve.metadata.model.Persistent.ExtensionStrategy;
import org.skyve.metadata.model.document.Bizlet;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.document.DynamicImage;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.User;
import org.skyve.metadata.view.View;
import org.skyve.metadata.view.model.chart.ChartModel;
import org.skyve.metadata.view.model.comparison.ComparisonModel;
import org.skyve.metadata.view.model.list.ListModel;
import org.skyve.metadata.view.model.map.MapModel;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The primary metadata resolution API used throughout the Skyve framework at runtime.
 *
 * <p>{@code ProvidedRepository} extends {@link CachedRepository} with the full set of
 * operations needed to resolve modules, documents, views, bizlets, actions, models,
 * reports, and user/permission state &mdash; always honouring customer overrides and
 * UX/UI-specific variants.
 *
 * <p>Constant fields define the standard folder namespaces (e.g.
 * {@link #MODULES_NAMESPACE}, {@link #VIEWS_NAMESPACE}) used throughout the metadata
 * file system layout.
 *
 * <p>The singleton instance is obtained via
 * {@link org.skyve.CORE#getRepository()}.
 *
 * @see Repository
 * @see CachedRepository
 * @see MutableRepository
 */
public interface ProvidedRepository extends CachedRepository {
	final String DOCUMENT_PREFIX = "Document ";

	final String ROUTER_NAME = "router";
	final String ROUTER_NAMESPACE = ROUTER_NAME + '/';
	final String CUSTOMERS_NAME = "customers";
	final String CUSTOMERS_NAMESPACE = CUSTOMERS_NAME + '/';
	final String RESOURCES_NAMESPACE = "resources/";
	final String MODULES_NAME = "modules";
	final String MODULES_NAMESPACE = MODULES_NAME + '/';
	final String CONVERTERS_NAMESPACE = "converters/";
	final String VIEWS_NAME = "views";
	final String VIEWS_NAMESPACE = VIEWS_NAME + '/';
	final String MODELS_NAME = "models";
	final String MODELS_NAMESPACE = MODELS_NAME + '/';
	final String ACTIONS_NAME = "actions";
	final String ACTIONS_NAMESPACE = ACTIONS_NAME + '/';
	/**
	 * The folder of a module's agent tasks, {@code modules/<module>/tasks/}; never a document's folder.
	 * @since 12.0
	 */
	final String TASKS_NAME = "tasks";
	/**
	 * The key segment of a module's agent tasks, {@code tasks/}.
	 * @since 12.0
	 */
	final String TASKS_NAMESPACE = TASKS_NAME + '/';
	final String IMAGES_NAME = "images";
	final String IMAGES_NAMESPACE = IMAGES_NAME + '/';
	final String REPORTS_NAME = "reports";
	final String REPORTS_NAMESPACE = REPORTS_NAME + '/';
	final String DOMAIN_NAME = "domain";
	final String DOMAIN_NAMESPACE = DOMAIN_NAME + '/';
	final String BIZLET_SUFFIX = "Bizlet";
	public final String JASPER_SUFFIX = "Jasper";
	public final String FREEMARKER_SUFFIX = "Freemarker";
	final String META_DATA_SUFFIX = "MetaData";

	/**
	 * Return all configured customer names.
	 *
	 * @return non-null list of customer names (may be empty)
	 */
	@Nonnull List<String> getAllCustomerNames();

	/**
	 * Return all module names defined in the modules area (excluding customer overrides).
	 *
	 * <p>An implementation may answer with those that it last found there, rather than look again.
	 *
	 * @return non-null list of base module names (may be empty)
	 */
	@Nonnull List<String> getAllVanillaModuleNames();

	/**
	 * Resolve a module by name, optionally using a customer override.
	 *
	 * @param customer optional customer; if {@code null}, return the un-overridden module
	 * @param moduleName module name to resolve
	 * @return resolved module, or {@code null} when not found
	 */
	@Nullable Module getModule(@Nullable Customer customer, @Nonnull String moduleName);

	/**
	 * Resolve a document by name, optionally using a customer override.
	 *
	 * @param customer optional customer; if {@code null}, return the un-overridden document
	 * @param module module that owns the document
	 * @param documentName document name to resolve
	 * @return resolved document, or {@code null} when not found
	 */
	@Nullable Document getDocument(@Nullable Customer customer, @Nonnull Module module, @Nonnull String documentName);

	/**
	 * Resolve a view by name for the given document and UX/UI, optionally using a customer override.
	 *
	 * @param uxui optional UX/UI name
	 * @param customer optional customer override
	 * @param document document the view belongs to
	 * @param name view name
	 * @return view if found; otherwise {@code null}
	 */
	@Nullable View getView(@Nullable String uxui, @Nullable Customer customer, @Nonnull Document document, @Nonnull String name);

	/**
	 * @return {@code true} if scaffolded views should be used; otherwise {@code false}
	 */
	boolean getUseScaffoldedViews();
	
	/**
	 * Resolve an action metadata definition for the given document.
	 *
	 * @param customer optional customer override
	 * @param document document the action belongs to
	 * @param actionName action name
	 * @return action metadata if found; otherwise {@code null}
	 */
	@Nullable ActionMetaData getMetaDataAction(@Nullable Customer customer, @Nonnull Document document, @Nonnull String actionName);

	/**
	 * Returns the names of a module's agent tasks: its task files ({@code modules/<module>/tasks/<Name>.xml}) and,
	 * with a customer, the customer's additions ({@code customers/<customer>/modules/<module>/tasks/}). A customer's
	 * override of a module's task is named once.
	 *
	 * <p>This default names none, so that a repository written before agent tasks compiles and serves no tasks; a
	 * repository that holds tasks overrides both this and {@link #getTask(Customer, Module, String)}.
	 *
	 * @param customer the customer whose additions to include, or {@code null} for the module's own tasks
	 * @param module the module
	 * @return the task names, each once, in no defined order; never {@code null}, and empty for a module with none
	 * @since 12.0
	 */
	default @Nonnull List<String> getTaskNames(@Nullable Customer customer, @Nonnull Module module) {
		return List.of();
	}

	/**
	 * Resolves an agent task of a module, the customer's override first.
	 *
	 * <p>This default has none, so that a repository written before agent tasks compiles and serves no tasks.
	 *
	 * @param customer the customer whose override or addition to prefer, or {@code null} for the module's own task
	 * @param module the task's module
	 * @param taskName the task's name, which is its file's name
	 * @return the task, or {@code null} when there is none of that name
	 * @throws org.skyve.metadata.MetaDataException if the task's file cannot be read, is not valid against
	 * 			{@code task.xsd}, or names a task other than its file
	 * @since 12.0
	 */
	default @Nullable TaskMetaData getTask(@Nullable Customer customer, @Nonnull Module module, @Nonnull String taskName) {
		return null;
	}

	/**
	 * Resolve a customer-specific vtable entry.
	 *
	 * @param customerName customer name, or {@code null} to resolve the vanilla entry
	 * @param key vtable key
	 * @return resolved value; otherwise {@code null}
	 */
	@Nullable String vtable(@Nullable String customerName, @Nonnull String key);

	/**
	 * Resolve a bizlet instance for a document.
	 *
	 * @param customer customer
	 * @param document document
	 * @param runtime {@code true} to prefer runtime overrides
	 * @return bizlet if present; otherwise {@code null}
	 */
	@Nullable <T extends Bean> Bizlet<T> getBizlet(@Nullable Customer customer, @Nonnull Document document, boolean runtime);

	/**
	 * Resolve a bizlet metadata definition for a document.
	 *
	 * @param customer optional customer override
	 * @param document document
	 * @return bizlet metadata if found; otherwise {@code null}
	 */
	@Nullable BizletMetaData getMetaDataBizlet(@Nullable Customer customer, @Nonnull Document document);

	/**
	 * Resolve a dynamic image definition for a document.
	 *
	 * @param customer optional customer override
	 * @param document document
	 * @param imageName image name
	 * @param runtime {@code true} to prefer runtime overrides
	 * @return dynamic image if found; otherwise {@code null}
	 */
	@Nullable <T extends Bean> DynamicImage<T> getDynamicImage(@Nullable Customer customer,
																@Nonnull Document document,
																@Nonnull String imageName,
																boolean runtime);

	/**
	 * Resolve a comparison model for a document.
	 *
	 * @param customer optional customer override
	 * @param document document
	 * @param modelName model name
	 * @param runtime {@code true} to prefer runtime overrides
	 * @return comparison model if found; otherwise {@code null}
	 */
	@Nullable <T extends Bean, C extends Bean> ComparisonModel<T, C> getComparisonModel(@Nullable Customer customer,
																						@Nonnull Document document,
																						@Nonnull String modelName,
																						boolean runtime);

	/**
	 * Resolve a map model for a document.
	 *
	 * @param customer optional customer override
	 * @param document document
	 * @param modelName model name
	 * @param runtime {@code true} to prefer runtime overrides
	 * @return map model if found; otherwise {@code null}
	 */
	@Nullable <T extends Bean> MapModel<T> getMapModel(@Nullable Customer customer,
														@Nonnull Document document,
														@Nonnull String modelName,
														boolean runtime);

	/**
	 * Resolve a chart model for a document.
	 *
	 * @param customer optional customer override
	 * @param document document
	 * @param modelName model name
	 * @param runtime {@code true} to prefer runtime overrides
	 * @return chart model if found; otherwise {@code null}
	 */
	@Nullable <T extends Bean> ChartModel<T> getChartModel(@Nullable Customer customer,
															@Nonnull Document document,
															@Nonnull String modelName,
															boolean runtime);

	/**
	 * Resolve a list model for a document.
	 *
	 * @param customer optional customer override
	 * @param document document
	 * @param modelName model name
	 * @param runtime {@code true} to prefer runtime overrides
	 * @return list model if found; otherwise {@code null}
	 */
	@Nullable <T extends Bean> ListModel<T> getListModel(@Nullable Customer customer,
															@Nonnull Document document,
															@Nonnull String modelName,
															boolean runtime);

	/**
	 * Resolve a server-side action implementation.
	 *
	 * @param customer optional customer override
	 * @param document document the action belongs to
	 * @param className action class name (fully qualified)
	 * @param runtime {@code true} to prefer runtime overrides
	 * @return server-side action if found; otherwise {@code null}
	 */
	@Nullable ServerSideAction<Bean> getServerSideAction(@Nullable Customer customer, @Nonnull Document document, @Nonnull String className, boolean runtime);

	/**
	 * Resolve a biz export action implementation.
	 *
	 * @param customer optional customer override
	 * @param document document the action belongs to
	 * @param className action class name (fully qualified)
	 * @param runtime {@code true} to prefer runtime overrides
	 * @return export action if found; otherwise {@code null}
	 */
	@Nullable BizExportAction getBizExportAction(@Nullable Customer customer, @Nonnull Document document, @Nonnull String className, boolean runtime);

	/**
	 * Resolve a biz import action implementation.
	 *
	 * @param customer optional customer override
	 * @param document document the action belongs to
	 * @param className action class name (fully qualified)
	 * @param runtime {@code true} to prefer runtime overrides
	 * @return import action if found; otherwise {@code null}
	 */
	@Nullable BizImportAction getBizImportAction(@Nullable Customer customer, @Nonnull Document document, @Nonnull String className, boolean runtime);

	/**
	 * Resolve a download action implementation.
	 *
	 * @param customer optional customer override
	 * @param document document the action belongs to
	 * @param className action class name (fully qualified)
	 * @param runtime {@code true} to prefer runtime overrides
	 * @return download action if found; otherwise {@code null}
	 */
	@Nullable DownloadAction<Bean> getDownloadAction(@Nullable Customer customer, @Nonnull Document document, @Nonnull String className, boolean runtime);

	/**
	 * Resolve an upload action implementation.
	 *
	 * @param customer optional customer override
	 * @param document document the action belongs to
	 * @param className action class name (fully qualified)
	 * @param runtime {@code true} to prefer runtime overrides
	 * @return upload action if found; otherwise {@code null}
	 */
	@Nullable UploadAction<Bean> getUploadAction(@Nullable Customer customer, @Nonnull Document document, @Nonnull String className, boolean runtime);

	/**
	 * Validate a customer for domain generation.
	 *
	 * @param customer customer to validate
	 */
	void validateCustomerForGenerateDomain(@Nonnull Customer customer);

	/**
	 * Validate a customer's agent tasks and behaviour action files for domain generation, once its modules, documents
	 * and views have validated, so that the checks of a task can rely on them.
	 *
	 * <p>The default validates nothing, for a repository that holds no task or behaviour action file.
	 *
	 * @param customer customer to validate
	 * @since 12.0
	 */
	default void validateTasksForGenerateDomain(@Nonnull Customer customer) {
		// nothing to validate
	}

	/**
	 * Validate a module for domain generation.
	 *
	 * @param customer customer
	 * @param module module to validate
	 */
	void validateModuleForGenerateDomain(@Nonnull Customer customer, @Nonnull Module module);

	/**
	 * Validate a document for domain generation.
	 *
	 * @param customer customer
	 * @param document document to validate
	 */
	void validateDocumentForGenerateDomain(@Nonnull Customer customer, @Nonnull Document document);

	/**
	 * Validate a view for domain generation.
	 *
	 * @param customer customer
	 * @param document document
	 * @param view view to validate
	 * @param uxui UX/UI name
	 */
	void validateViewForGenerateDomain(@Nonnull Customer customer, @Nonnull Document document, @Nonnull View view, @Nonnull String uxui);

	/**
	 * @return the global router that is not module specific, or {@code null} when none exists
	 */
	@Nullable Router getGlobalRouter();

	/**
	 * @return list of module-specific routers
	 */
	@Nonnull List<Router> getModuleRouters();

	/**
	 * Resolve the report file name for a document.
	 *
	 * @param customer optional customer override
	 * @param document document the report belongs to
	 * @param reportName report name
	 * @return report file name if found; otherwise {@code null}
	 */
	@Nullable String getReportFileName(@Nullable Customer customer, @Nonnull Document document, @Nonnull String reportName);

	/**
	 * Resolve a Java class by fully qualified name.
	 *
	 * @param customer optional customer override
	 * @param fullyQualifiedJavaCodeName fully qualified class name
	 * @return class if found; otherwise {@code null}
	 */
	@Nullable Class<?> getJavaClass(@Nullable Customer customer, @Nonnull String fullyQualifiedJavaCodeName);

	/**
	 * Overridden to return a {@link UserImpl} in this interface.
	 *
	 * @param userPrincipal user principal
	 * @return user if found; otherwise {@code null}
	 */
	@Override
	@Nullable UserImpl retrieveUser(@Nonnull String userPrincipal);

	/**
	 * Clear any cached menus for the given user.
	 *
	 * @param user user to reset menus for
	 */
	void resetMenus(@Nonnull User user);
	
	
	/**
	 * Populate the permissions available to a user.
	 *
	 * @param user the user to populate permissions for
	 * @return {@code true} if the user's permissions are successfully populated
	 */
	boolean populatePermissions(@Nonnull User user);
	
	
	/**
	 * Clear permissions and menus, then re-populate permissions and menus for the user.
	 * This is equivalent to clearing permissions and menus from a user, then calling
	 * {@link Repository#populatePermissions(User)} and {@link Repository#resetMenus(User)}.
	 *
	 * @param user the user to reset permissions for
	 */
	void resetUserPermissions(@Nonnull User user);
	
	/**
	 * Populate user data from a data store using the given connection.
	 *
	 * @param user user to populate
	 * @param connection connection to use
	 * @return {@code true} if user is successfully populated
	 */
	boolean populateUser(@Nonnull User user, @Nonnull Connection connection);
	
	/**
	 * Retrieve all scheduled jobs for all customers (jobs that are not disabled).
	 *
	 * @return list of {@link UserJobSchedule} containing job schedules and their associated users
	 */
	@Nonnull List<UserJobSchedule> retrieveAllScheduledJobsForAllCustomers();
	
	/**
	 * Retrieve all scheduled reports for all customers (reports flagged as scheduled).
	 *
	 * @return list of {@link UserJobSchedule} containing report schedules and their associated users
	 */
	@Nonnull List<UserJobSchedule> retrieveAllScheduledReportsForAllCustomers();
	
	/**
	 * Return the name of the public user for a customer set on the Configuration document.
	 *
	 * <p>A repository that cannot find out throws rather than answering {@code null}: {@code null} means the
	 * customer has no public user, so callers would take the user they ask about for an ordinary one.
	 *
	 * <p>Cost: Skyve's repository keeps each customer's answer, a name or none, on each node for a while (see
	 * {@code LocalDataStoreRepository}), so most calls are a map lookup; a miss is a query on a database connection of
	 * its own. A kept answer can be stale:
	 * <ul>
	 * <li>on other nodes, and after a database restore or a change made directly in the data store, until it expires;</li>
	 * <li>after a Configuration save that sets the public user and then rolls back, until it expires, as the save
	 * 		keeps the new name at once ({@link #primePublicUserName(String, String)});</li>
	 * <li>after a rename of the public user's account, until it expires, when a lookup on this node comes between the
	 * 		save and its commit: the rename only forgets the answer ({@link #resetPublicUserName(String)}), so such a
	 * 		lookup reads the old name.</li>
	 * </ul>
	 *
	 * @param customerName customer to get the public user for
	 * @return public user name (without the customer name), or {@code null} if not configured
	 * @throws org.skyve.domain.messages.DomainException when the public user cannot be found out (in Skyve's
	 * 			repository, when the query fails); nothing is kept, so the next call asks again
	 */
	public @Nullable String retrievePublicUserName(@Nonnull String customerName);

	/**
	 * Forgets what {@link #retrievePublicUserName(String)} keeps for a customer, on this node, so that the next call asks
	 * the data store again. Skyve calls it when a save renames a user, who might be the public user. Does nothing by
	 * default, for a repository that keeps nothing.
	 *
	 * @param customerName customer whose public user may have changed
	 */
	default void resetPublicUserName(@Nonnull String customerName) {
		// nothing kept by default
	}

	/**
	 * Keeps a customer's public user name, on this node, as {@link #retrievePublicUserName(String)} answers from then
	 * on, as though it had just been loaded. Skyve calls it when a save of the customer's configuration changes its
	 * public user, before that save commits, so that lookups made before the commit see the new name too. Does nothing
	 * by default, for a repository that keeps nothing.
	 *
	 * @param customerName customer whose public user changed
	 * @param publicUserName the new public user's name, or {@code null} for none
	 */
	default void primePublicUserName(@Nonnull String customerName, @Nullable String publicUserName) {
		// nothing kept by default
	}

	/**
	 * Find the nearest persistent single or joined super-document in the inheritance hierarchy for a document.
	 *
	 * @param customer optional customer override
	 * @param module module containing the document
	 * @param document document to inspect
	 * @return nearest persistent single/joined super-document, or {@code null} if none
	 */
	default @Nullable Document findNearestPersistentSingleOrJoinedSuperDocument(@Nullable Customer customer, @Nonnull Module module, @Nonnull Document document) {
		Document result = resolveInheritedDocument(customer, module, document);
		return isPersistentSingleOrJoinedDocument(result) ? result : null;
	}

	private @Nullable Document resolveInheritedDocument(@Nullable Customer customer, @Nonnull Module module, @Nonnull Document document) {
		Extends inherits = document.getExtends();
		if (inherits == null) {
			return null;
		}

		Document inheritedDocument = null;
		try {
			inheritedDocument = Optional.ofNullable(module.getDocument(customer, inherits.getDocumentName()))
									.orElseThrow(() -> new MetaDataException(DOCUMENT_PREFIX + document.getName() +
																" extends document " + inherits.getDocumentName() +
																" which does not exist in module " + module.getName()));
		}
		catch (IllegalStateException e) {
			throw new MetaDataException(DOCUMENT_PREFIX + document.getName() +
									" extends document " + inherits.getDocumentName() +
									" which does not exist in module " + module.getName(), e);
		}

		Persistent persistent = inheritedDocument.getPersistent();
		if ((persistent != null) && ExtensionStrategy.mapped.equals(persistent.getStrategy())) {
			Extends baseInherits = inheritedDocument.getExtends();
			if (baseInherits != null) {
				Module baseModule = getModule(customer, inheritedDocument.getOwningModuleName());
				if (baseModule == null) {
					throw new MetaDataException(DOCUMENT_PREFIX + inheritedDocument.getName() +
									" is owned by module " + inheritedDocument.getOwningModuleName() +
									" which does not exist.");
				}
				return findNearestPersistentSingleOrJoinedSuperDocument(customer, baseModule, inheritedDocument);
			}
		}

		return inheritedDocument;
	}

	private static boolean isPersistentSingleOrJoinedDocument(@Nullable Document document) {
		if (document == null) {
			return false;
		}

		Persistent persistent = document.getPersistent();
		if ((persistent == null) || (persistent.getName() == null)) {
			return false;
		}

		return ! ExtensionStrategy.mapped.equals(persistent.getStrategy());
	}
	
	/**
	 * Notify the configured customer, or every customer when no default customer is configured.
	 *
	 * @param notifier The customer notification to invoke.
	 */
	static void notifyAllCustomersObservers(@Nonnull Consumer<Customer> notifier) {
		ProvidedRepository repository = ProvidedRepositoryFactory.getNullSafe();
		if (UtilImpl.CUSTOMER != null) {
			notifyObserver(repository, UtilImpl.CUSTOMER, "UtilImpl.CUSTOMER ", notifier);
		}
		else {
			for (String customerName : repository.getAllCustomerNames()) {
				notifyObserver(repository, customerName, "Customer ", notifier);
			}
		}
	}

	private static void notifyObserver(@Nonnull ProvidedRepository repository,
										@Nonnull String customerName,
										@Nonnull String errorPrefix,
										@Nonnull Consumer<Customer> notifier) {
		Customer customer = repository.getCustomer(customerName);
		if (customer == null) {
			throw new IllegalStateException(errorPrefix + customerName + " does not exist.");
		}
		notifier.accept(customer);
	}
}
