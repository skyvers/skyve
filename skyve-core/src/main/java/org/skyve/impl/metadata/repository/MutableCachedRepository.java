package org.skyve.impl.metadata.repository;

import java.util.ArrayList;
import java.util.Iterator;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.Set;
import java.util.TreeSet;
import java.util.concurrent.ConcurrentHashMap;

import org.skyve.CORE;
import org.skyve.impl.generate.DomainGenerator;
import org.skyve.impl.generate.ViewGenerator;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.metadata.repository.behaviour.ActionMetaData;
import org.skyve.impl.metadata.repository.behaviour.BizletMetaData;
import org.skyve.impl.metadata.repository.customer.CustomerMetaData;
import org.skyve.impl.metadata.repository.document.DocumentMetaData;
import org.skyve.impl.metadata.repository.module.ModuleMetaData;
import org.skyve.impl.metadata.repository.router.Router;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.metadata.repository.view.ViewMetaData;
import org.skyve.impl.metadata.repository.view.access.ViewUserAccessesMetaData;
import org.skyve.impl.metadata.user.ActionPrivilege;
import org.skyve.impl.metadata.user.Privilege;
import org.skyve.impl.metadata.user.RoleImpl;
import org.skyve.impl.metadata.view.ViewImpl;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.MetaData;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.Module.DocumentRef;
import org.skyve.metadata.repository.MutableRepository;
import org.skyve.metadata.repository.OnDemandRepository;
import org.skyve.metadata.user.Role;
import org.skyve.metadata.view.View;
import org.skyve.metadata.view.View.ViewType;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Abstract cached repository that supports on-demand reloading of mutable metadata.
 *
 * <p>Maintains an in-memory cache of all loaded {@link org.skyve.metadata.MetaData}
 * objects keyed by their qualified name.  Provides a throttled reload check so that
 * metadata file changes made at runtime are picked up without a full application
 * restart.  The reload throttle defaults to {@value #RELOAD_CHECK_THROTTLE_MILLIS} ms.
 *
 * <p>Threading: the internal cache is a {@link java.util.concurrent.ConcurrentHashMap};
 * individual cache entries are updated under write locks.  Callers that iterate over
 * the cache while a reload is in progress may observe a transiently inconsistent view.
 *
 * @see FileSystemRepository
 * @see org.skyve.metadata.repository.MutableRepository
 * @see org.skyve.metadata.repository.OnDemandRepository
 */
public abstract class MutableCachedRepository extends ProvidedRepositoryFactory implements MutableRepository, OnDemandRepository {
	protected static final String ROUTER_KEY = ROUTER_NAMESPACE + ROUTER_NAME;

	// The throttle time for repository reload checks
	private static final long RELOAD_CHECK_THROTTLE_MILLIS = 5000L;

	/**
	 * The cache.
	 * MetaData namespace and name -> MetaData.
	 * eg customers/bizhub
	 *    modules/admin
	 *    modules/admin/Contact
	 * NB The population of the cache cannot use computeIfPresent() and computeIfAbsent() because the processing could
	 * 		end up trying to compute the same key within the lambda functions arguments to these methods which will throw
	 * 		java.lang.IllegalStateException: Recursive update as per the API contract.
	 */
	private Map<String, Optional<MetaData>> cache;

	/**
	 * Views scaffolded outside dev mode, by customer, module, document and view name - eg
	 * bizhub/admin/Contact/edit. They are kept apart from the cache, as a customer's override of a
	 * document can have other attributes, so each customer has its own, and as they come from no
	 * metadata file, so the cache's keys stay those of the metadata that exists.
	 */
	private final Map<String, View> scaffoldedViews = new ConcurrentHashMap<>();

	/**
	 * Used to supply the Map implementation required by this repository.
	 * Creates a mutable repository using the supplied cache implementation.
	 *
	 * @param cache map used for metadata key-to-object storage
	 */
	protected MutableCachedRepository(@Nonnull Map<String, Optional<MetaData>> cache) {
		this.cache = cache;
	}
	
	/**
	 * Evicts cached metadata entries, so that they are loaded again on next access.
	 *
	 * <p>When {@code customer} is {@code null}, the full cache is cleared. Otherwise,
	 * customer overrides and cached module/document/view/action/bizlet entries for
	 * the customer's accessible modules are removed, as are the customer's scaffolded views
	 * and every customer's scaffolded views of documents in those modules.
	 *
	 * <p>The keys are then populated again with {@link #populateKeys()}, as lookups resolve only
	 * the keys present. A repository whose keys come from a metadata store gets its evicted keys
	 * back as unloaded placeholders, reflecting what the store now has, while one whose metadata
	 * is added programmatically, and that has no keys to populate, is left without the evicted
	 * metadata.
	 *
	 * <p>Complexity: O(k) in the number of cached keys, plus the cost of
	 * {@link #populateKeys()}, which scans the whole metadata store of a file system repository.
	 * A lookup that runs while the keys are evicted and not yet populated again can miss them.
	 *
	 * @param customer the customer scope to evict, or {@code null} for a full eviction
	 */
	@Override
	@SuppressWarnings("java:S3776") // Complexity OK
	public void evictCachedMetaData(@Nullable Customer customer) {
		// Clear the lot
		if (customer == null) {
			cache.clear();
			scaffoldedViews.clear();
		}
		else {
			// Clear any customer overrides and any modules the customer has access to.
			// NB moduleNames set is in insertion order
			Set<String> moduleNames = ((CustomerImpl) customer).getModuleEntries().keySet();
			List<String> moduleKeys = new ArrayList<>(moduleNames.size());
			for (String moduleName : moduleNames) {
				moduleKeys.add(MODULES_NAMESPACE + moduleName);
			}
			
			// Match a key itself or the keys below it, so that customer test2 or module admin2 is
			// not evicted with test or admin
			Iterator<String> i = cache.keySet().iterator();
			final String customerKey = CUSTOMERS_NAMESPACE + customer.getName();
			while (i.hasNext()) {
				String key = i.next();
				if (isOrIsBelow(key, customerKey)) {
					i.remove();
					continue;
				}
				for (String moduleKey : moduleKeys) {
					if (isOrIsBelow(key, moduleKey)) {
						i.remove();
						break;
					}
				}
			}

			// Clear the customer's scaffolded views, and every customer's of the evicted modules'
			// documents, which are scaffolded from them
			final String customerName = customer.getName();
			scaffoldedViews.keySet().removeIf(key -> {
				String[] parts = key.split("/", 3); // customer, module, rest
				return customerName.equals(parts[0]) || moduleNames.contains(parts[1]);
			});
		}

		populateKeys();
	}
	
	/**
	 * Determines whether a cache key is the given key or a key below it.
	 *
	 * @param key	The cache key.
	 * @param parentKey	The key, such as <code>customers/test</code> or <code>modules/admin</code>.
	 * @return	true if the key is the parent key or starts with the parent key and a '/'.
	 */
	private static boolean isOrIsBelow(@Nonnull String key, @Nonnull String parentKey) {
		return key.startsWith(parentKey) &&
				((key.length() == parentKey.length()) || (key.charAt(parentKey.length()) == '/'));
	}

	/**
	 * Returns the cached global router, loading and converting it on first access.
	 *
	 * <p>In development mode, the router is reloaded when its backing metadata is newer
	 * than the cached instance and the reload-check throttle has elapsed.
	 *
	 * @return the resolved router, or {@code null} when no router key exists in the cache
	 */
	@Override
	@SuppressWarnings({"java:S2789", "java:S3776"}) // Complexity OK
	public @Nullable Router getRouter() {
		Optional<MetaData> result = cache.get(ROUTER_KEY);
		if (result != null) { // key is present
			// Load if empty
			if (result.isEmpty()) {
				Router router = loadRouter();
				if (router != null) {
					router = router.convert(ROUTER_NAME);
					result = Optional.of(router);
					cache.put(ROUTER_KEY, result);
				}
			}
			else {
				// Load if dev mode and new repository version
				if (UtilImpl.DEV_MODE) {
					Router r = (Router) result.get();
					long currentTimeMillis = System.currentTimeMillis();
					if (r.getLastCheckedMillis() < (currentTimeMillis - RELOAD_CHECK_THROTTLE_MILLIS)) {
						r.setLastCheckedMillis(currentTimeMillis);
						
						if (r.getLastModifiedMillis() < routerLastModifiedMillis()) {
							Router router = loadRouter();
							if (router != null) {
								router = router.convert(ROUTER_NAME);
								result = Optional.of(router);
								cache.put(ROUTER_KEY, result);
							}
						}
					}
				}
			}
		}

		return ((result == null) || result.isEmpty()) ? null : (Router) result.get();
	}
	
	/**
	 * Stores and returns a converted global router instance.
	 *
	 * @param router the router metadata to cache
	 * @return the converted router instance
	 */
	@Override
	public @Nonnull Router setRouter(@Nonnull Router router) {
		Router result = router.convert(ROUTER_NAME);
		// Ignore dev mode flag here as we need to seed the cache in this method.
		cache.put(ROUTER_KEY, Optional.of(result));
		return result;
	}

	/**
	 * Returns a customer by name, loading and converting it on first access.
	 *
	 * <p>In development mode, stale cached customers are reloaded after the
	 * reload-check throttle and then validated via generate-domain checks.
	 *
	 * @param customerName the customer name
	 * @return the resolved customer, or {@code null} when the key is not present
	 */
	@Override
	@SuppressWarnings({"java:S2789", "java:S3776"}) // Complexity OK
	public @Nullable Customer getCustomer(@Nonnull String customerName) {
		String customerKey = CUSTOMERS_NAMESPACE + customerName;
		Optional<MetaData> result = cache.get(customerKey);
		if (result != null) { // key is present
			// Load if empty
			if (result.isEmpty()) {
				CustomerMetaData customerMetaData = loadCustomer(customerName);
				if (customerMetaData != null) {
					Customer customer = customerMetaData.convert(customerName);
					result = Optional.of(customer);
					cache.put(customerKey, result);
				}
			}
			else {
				// Load if dev mode and new repository version
				if (UtilImpl.DEV_MODE) {
					Customer c = (Customer) result.get();
					long currentTimeMillis = System.currentTimeMillis();
					if (c.getLastCheckedMillis() < (currentTimeMillis - RELOAD_CHECK_THROTTLE_MILLIS)) {
						c.setLastCheckedMillis(currentTimeMillis);
						
						if (c.getLastModifiedMillis() < customerLastModifiedMillis(customerName)) {
							CustomerMetaData customerMetaData = loadCustomer(customerName);
							if (customerMetaData != null) {
								Customer customer = customerMetaData.convert(customerName);
								result = Optional.of(customer);
								cache.put(customerKey, result);
								// Validate the current customer if we are in dev mode and the metadata has been touched
								DomainGenerator.validate(customerName);
							}
						}
					}
				}
			}
		}
		
		return ((result == null) || result.isEmpty()) ? null : (Customer) result.get();
	}
	
	/**
	 * Converts and caches customer metadata.
	 *
	 * @param customer customer metadata
	 * @return the converted customer
	 */
	@Override
	public @Nonnull Customer putCustomer(@Nonnull CustomerMetaData customer) {
		String customerName = customer.getName();
		if (customerName == null) {
			throw new MetaDataException("The customer [name] is required");
		}
		Customer result = customer.convert(customerName);
		cache.put(CUSTOMERS_NAMESPACE + customerName, Optional.of(result));
		return result;
	}

	/**
	 * Returns a module for the supplied customer context.
	 *
	 * <p>Customer overrides are resolved first, then vanilla module metadata is used.
	 *
	 * @param customer the customer context, or {@code null} for vanilla lookup
	 * @param moduleName the module name
	 * @return the resolved module, or {@code null} when not found in this repository
	 */
	@Override
	public @Nullable Module getModule(@Nullable Customer customer, @Nonnull String moduleName) {
		Module result = null;
		if (customer != null) {
			if (! ((CustomerImpl) customer).getModuleEntries().containsKey(moduleName)) {
				throw new MetaDataException("Module " + moduleName + " does not exist for customer " + customer.getName());
			}
			// get customer overridden
			result = getModuleInternal(customer, moduleName);
		}
		if (result == null) { // not overridden
			result = getModuleInternal(null, moduleName);
		}
		// Note we can not test for existence of the module here because it may be a repository in a DelegatedProvidedRepositoryChain (DefaultRepository)
		return result;
	}
	
	@SuppressWarnings({"java:S2789", "java:S3776"}) // Complexity OK
	private @Nullable Module getModuleInternal(@Nullable Customer customer, @Nonnull String moduleName) {
		final String customerName = (customer == null) ? null : customer.getName();
		StringBuilder moduleKeySB = new StringBuilder(64);
		if (customerName != null) {
			moduleKeySB.append(CUSTOMERS_NAMESPACE).append(customerName).append('/');
		}
		moduleKeySB.append(MODULES_NAMESPACE).append(moduleName);
		String moduleKey = moduleKeySB.toString();
		Optional<MetaData> result = cache.get(moduleKey);
		if (result != null) { // key is present
			// Load if empty
			if (result.isEmpty()) {
				ModuleMetaData moduleMetaData = loadModule(customerName, moduleName);
				if (moduleMetaData != null) {
					Module module = convertModule(customerName, moduleName, moduleMetaData);
					result = Optional.of(module);
					cache.put(moduleKey, result);
				}
			}
			else {
				// Load if dev mode and new repository version
				if (UtilImpl.DEV_MODE) {
					Module m = (Module) result.get();
					long currentTimeMillis = System.currentTimeMillis();
					if (m.getLastCheckedMillis() < (currentTimeMillis - RELOAD_CHECK_THROTTLE_MILLIS)) {
						m.setLastCheckedMillis(currentTimeMillis);
						
						if (m.getLastModifiedMillis() < moduleLastModifiedMillis(customerName, moduleName)) {
							ModuleMetaData moduleMetaData = loadModule(customerName, moduleName);
							if (moduleMetaData != null) {
								Module module = convertModule(customerName, moduleName, moduleMetaData);
								result = Optional.of(module);
								cache.put(moduleKey, result);
								// Validate the current customer if we are in dev mode and the metadata has been touched
								DomainGenerator.validate((customerName == null) ? CORE.getCustomer().getName() : customerName);
							}
						}
					}
				}
			}
		}
		
		return ((result == null) || result.isEmpty()) ? null : (Module) result.get();
	}

	private static @Nonnull Module convertModule(@Nullable String customerName, @Nonnull String moduleName, @Nonnull ModuleMetaData module) {
		String metaDataName = null;
		if (customerName != null) {
			metaDataName = new StringBuilder(64).append(moduleName).append(" (").append(customerName).append(')').toString();
		}
		else {
			metaDataName = moduleName;
		}
		return module.convert(metaDataName);
	}
	
	/**
	 * Converts and caches a customer-specific module override.
	 *
	 * @param customer the owning customer
	 * @param module module metadata
	 * @return the converted module
	 */
	@Override
	public @Nonnull Module putModule(@Nonnull Customer customer, @Nonnull ModuleMetaData module) {
		String customerName = customer.getName();
		String moduleName = requireModuleName(module);
		Module result = convertModule(customerName, moduleName, module);
		
		StringBuilder moduleKey = new StringBuilder(64);
		moduleKey.append(CUSTOMERS_NAMESPACE).append(customerName).append('/').append(MODULES_NAMESPACE).append(moduleName);
		cache.put(moduleKey.toString(), Optional.of(result));
		
		return result;
	}
	
	/**
	 * Converts and caches a vanilla module definition.
	 *
	 * @param module module metadata
	 * @return the converted module
	 */
	@Override
	public @Nonnull Module putModule(@Nonnull ModuleMetaData module) {
		String moduleName = requireModuleName(module);

		Module result = convertModule(null, moduleName, module);
		cache.put(MODULES_NAMESPACE + moduleName, Optional.of(result));
		
		return result;
	}
	
	/**
	 * Returns a document for a module, preferring customer overrides.
	 *
	 * @param customer the customer context, or {@code null}
	 * @param module the module declaring or referencing the document
	 * @param documentName the document name
	 * @return the resolved document, or {@code null} when not found in this repository
	 * @throws MetaDataException if the module does not declare or reference the document
	 */
	@Override
	public @Nullable Document getDocument(@Nullable Customer customer, @Nonnull Module module, @Nonnull String documentName) {
		Document result = null;
		if (customer != null) {
			// get customer overridden
			result = getDocumentInternal(true, customer, module, documentName);
		}
		if (result == null) { // not overridden
			result = getDocumentInternal(false, customer, module, documentName);
		}
		// Note we can not test for existence of the module here because it may be a repository in a DelegatedProvidedRepositoryChain (DefaultRepository)
		return result;
	}

	@SuppressWarnings({"java:S2789", "java:S3776"}) // Complexity OK
	private @Nullable Document getDocumentInternal(boolean customerOverride, @Nullable Customer customer, @Nonnull Module module, @Nonnull String documentName) {
		DocumentRef ref = module.getDocumentRefs().get(documentName);
		if (ref == null) {
			throw new MetaDataException("Document " + documentName + " does not exist in module " + module.getName());
		}

		final String referencedModuleName = ref.getReferencedModuleName();
		String documentModuleName = null;
		Module documentModule = module;
		if (referencedModuleName == null) {
			documentModuleName = module.getName();
		}
		else {
			documentModuleName = referencedModuleName;
			documentModule = requireModule(ProvidedRepositoryFactory.getNullSafe().getModule(customer, documentModuleName), documentModuleName);
		}

		final String customerName = (customer == null) ? null : customer.getName();
		StringBuilder documentKeySB = new StringBuilder(64);
		if (customerOverride) {
			documentKeySB.append(CUSTOMERS_NAMESPACE).append(customerName).append('/');
		}
		documentKeySB.append(MODULES_NAMESPACE).append(documentModuleName).append('/').append(documentName);
		String documentKey = documentKeySB.toString();
		Optional<MetaData> result = cache.get(documentKey);
		if (result != null) { // key is present
			// Load if empty
			if (result.isEmpty()) {
				DocumentMetaData documentMetaData = loadDocument(customerOverride ? customerName : null, documentModuleName, documentName);
				if (documentMetaData != null) {
					Document document = convertDocument(customerName, documentModuleName, documentModule, documentName, documentMetaData);
					result = Optional.of(document);
					cache.put(documentKey, result);
				}
			}
			else {
				// Load if dev mode and new repository version
				if (UtilImpl.DEV_MODE) {
					Document d = (Document) result.get();
					long currentTimeMillis = System.currentTimeMillis();
					if (d.getLastCheckedMillis() < (currentTimeMillis - RELOAD_CHECK_THROTTLE_MILLIS)) {
						d.setLastCheckedMillis(currentTimeMillis);
						
						if (d.getLastModifiedMillis() < documentLastModifiedMillis(customerOverride ? customerName : null, documentModuleName, documentName)) {
							DocumentMetaData documentMetaData = loadDocument(customerOverride ? customerName : null, documentModuleName, documentName);
							if (documentMetaData != null) {
								Document document = convertDocument(customerName, documentModuleName, documentModule, documentName, documentMetaData);
								result = Optional.of(document);
								cache.put(documentKey, result);
								// Validate the current customer if we are in dev mode and the metadata has been touched
								DomainGenerator.validate((customerName == null) ? CORE.getCustomer().getName() : customerName);
							}
						}
					}
				}
			}
		}
		
		return ((result == null) || result.isEmpty()) ? null : (Document) result.get();
	}

	private static @Nonnull Document convertDocument(@Nullable String customerName,
														@Nonnull String moduleName,
														@Nonnull Module module,
														@Nonnull String documentName,
														@Nonnull DocumentMetaData document) {
		StringBuilder metaDataName = new StringBuilder(128);
		metaDataName.append(moduleName).append('.').append(documentName);
		if (customerName != null) {
			metaDataName.append(" (").append(customerName).append(')');
		}
		Document result = document.convert(metaDataName.toString());
		
		DocumentImpl internalResult = (DocumentImpl) result;
		internalResult.setOwningModuleName(moduleName);

		// check each document reference query name links to a module query
		for (String referenceName : result.getReferenceNames()) {
			String queryName = result.getNullSafeReferenceByName(referenceName).getQueryName();
			if ((queryName != null) && (module.getMetaDataQuery(queryName) == null)) {
				StringBuilder mde = new StringBuilder(documentName);
				mde.append(" : The reference ");
				mde.append(referenceName);
				mde.append(" has a query ");
				mde.append(queryName);
				mde.append(" that does not exist in module ");
				if (customerName != null) {
					mde.append(customerName);
					mde.append(".");
				}
				mde.append(moduleName);
				
				throw new MetaDataException(mde.toString());
			}
		}

		// Add actions in privileges to the document to enable good view generation
		for (Role role : module.getRoles()) {
			for (Privilege privilege : ((RoleImpl) role).getPrivileges()) {
				if ((privilege instanceof ActionPrivilege actionPrivilege) && 
						actionPrivilege.getDocumentName().equals(result.getName())) {
					internalResult.getDefinedActionNames().add(actionPrivilege.getName());
				}
			}
		}
		
		return result;
	}

	private static @Nonnull String requireModuleName(@Nonnull ModuleMetaData module) {
		String result = module.getName();
		if (result == null) {
			throw new MetaDataException("The module [name] is required");
		}
		return result;
	}

	private static @Nonnull String requireDocumentName(@Nonnull String moduleName, @Nonnull DocumentMetaData document) {
		String result = document.getName();
		if (result == null) {
			throw new MetaDataException("The document [name] is required in module " + moduleName);
		}
		return result;
	}

	private static @Nonnull Module requireModule(@Nullable Module module, @Nonnull String moduleName) {
		if (module == null) {
			throw new MetaDataException("Module " + moduleName + " does not exist.");
		}
		return module;
	}
	
	/**
	 * Converts and caches a customer-specific document override.
	 *
	 * @param customer the owning customer
	 * @param module the owning module
	 * @param document document metadata
	 * @return the converted document
	 */
	@Override
	public @Nonnull Document putDocument(@Nonnull Customer customer, @Nonnull Module module, @Nonnull DocumentMetaData document) {
		String customerName = customer.getName();
		String moduleName = module.getName();
		String documentName = requireDocumentName(moduleName, document);
		Document result = convertDocument(customerName, moduleName, module, documentName, document);
		
		StringBuilder documentKey = new StringBuilder(64);
		documentKey.append(CUSTOMERS_NAMESPACE).append(customerName).append('/').append(MODULES_NAMESPACE).append(moduleName).append('/').append(documentName);
		cache.put(documentKey.toString(), Optional.of(result));
		
		return result;
	}

	/**
	 * Converts and caches a vanilla document definition.
	 *
	 * @param module the owning module
	 * @param document document metadata
	 * @return the converted document
	 */
	@Override
	public @Nonnull Document putDocument(@Nonnull Module module, @Nonnull DocumentMetaData document) {
		String moduleName = module.getName();
		String documentName = requireDocumentName(moduleName, document);
		Document result = convertDocument(null, moduleName, module, documentName, document);
		
		StringBuilder documentKey = new StringBuilder(64);
		documentKey.append(MODULES_NAMESPACE).append(moduleName).append('/').append(documentName);
		cache.put(documentKey.toString(), Optional.of(result));
		
		return result;
	}

	/**
	 * Returns a view for a document, resolving customer and UX/UI overrides.
	 *
	 * <p>Lookup order is customer+uxui, customer default, vanilla+uxui, then vanilla
	 * default. When enabled, scaffolded edit/pick/params views are generated if no
	 * metadata view exists. Outside dev mode a scaffolded view is cached for the customer,
	 * as a customer's override of the document can have other attributes.
	 *
	 * @param uxui the UX/UI variant key, or {@code null}
	 * @param customer the customer context, or {@code null}
	 * @param document the owning document
	 * @param name the view name
	 * @return the resolved or scaffolded view, or {@code null} when unavailable
	 */
	@Override
	@SuppressWarnings({"java:S2789", "java:S3776"}) // Complexity OK
	public @Nullable View getView(@Nullable String uxui,
										@Nullable Customer customer, 
										@Nonnull Document document, 
										@Nonnull String name) {
		View result = null;
		String owningModuleName = document.getOwningModuleName();
		Module owningModule = requireModule(ProvidedRepositoryFactory.getNullSafe().getModule(customer, owningModuleName), owningModuleName);
		if (customer != null) {
			String searchCustomerName = customer.getName();
			// get customer overridden
			if (uxui != null) {
				// get uxui specific
				result = getViewInternal(searchCustomerName, uxui, customer, owningModule, document, uxui, name);
			}
			if (result == null) {
				result = getViewInternal(searchCustomerName, null, customer, owningModule, document, uxui, name);
			}
		}
		
		if (result == null) { // not overridden
			if (uxui != null) {
				// get uxui specific
				result = getViewInternal(null, uxui, customer, owningModule, document, uxui, name);
			}
			if (result == null) {
				result = getViewInternal(null, null, customer, owningModule, document, uxui, name);
			}
		}
		
		// scaffold
		if ((result == null) && getUseScaffoldedViews()) {
			// No customer throws in scaffoldView()
			if (UtilImpl.DEV_MODE || (customer == null)) {
				result = scaffoldView(customer, owningModule, document, name, uxui);
			}
			else {
				String viewKey = new StringBuilder(128).append(customer.getName()).append('/')
															.append(owningModule.getName()).append('/')
															.append(document.getName()).append('/')
															.append(name).toString();
				result = scaffoldedViews.get(viewKey);
				if (result == null) {
					result = scaffoldView(customer, owningModule, document, name, uxui);
					if (result != null) {
						View previous = scaffoldedViews.putIfAbsent(viewKey, result);
						if (previous != null) {
							result = previous;
						}
					}
				}
			}
		}
		return result;
	}

	@SuppressWarnings({"java:S2789", "java:S3776"}) // Complexity OK
	private @Nullable View getViewInternal(@Nullable String searchCustomerName, // the name of the customer to try to load
											@Nullable String searchUxUi, // the uxui to try to load  - from getView()
											@Nullable Customer customer,
											@Nonnull Module module,
											@Nonnull Document document,
											@Nullable String uxui, // the current uxui
											@Nonnull String viewName) {
		StringBuilder viewKeySB = new StringBuilder(128);
		if (searchCustomerName != null) {
			viewKeySB.append(CUSTOMERS_NAMESPACE).append(searchCustomerName).append('/');
		}
		viewKeySB.append(MODULES_NAMESPACE);
		String moduleName = module.getName();
		String documentName = document.getName();
		viewKeySB.append(moduleName).append('/').append(documentName).append('/').append(VIEWS_NAMESPACE);
		if (searchUxUi != null) {
			viewKeySB.append(searchUxUi).append('/');
		}
		viewKeySB.append(viewName);
		String viewKey = viewKeySB.toString();
		Optional<MetaData> result = cache.get(viewKey);
		if (result != null) { // key is present
			// Load if empty
			if (result.isEmpty()) {
				// Load the view using the searchUxUi
				ViewMetaData viewMetaData = loadView(searchCustomerName, moduleName, documentName, searchUxUi, viewName);
				if (viewMetaData != null) {
					// Convert the view ensuring view components within vanilla views are resolved with the current uxui
					View view = convertView(searchCustomerName, searchUxUi, customer, moduleName, module, documentName, document, uxui, viewMetaData);
					result = Optional.of(view);
					cache.put(viewKey, result);
				}
			}
			else {
				// Load if dev mode and new repository version
				if (UtilImpl.DEV_MODE) {
					ViewImpl view = (ViewImpl) result.get();
					// check last modified for the view
					long currentTimeMillis = System.currentTimeMillis();
					if (view.getLastCheckedMillis() < (currentTimeMillis - RELOAD_CHECK_THROTTLE_MILLIS)) {
						view.setLastCheckedMillis(currentTimeMillis);
						
						if (view.getLastModifiedMillis() < viewLastModifiedMillis(searchCustomerName, moduleName, documentName, searchUxUi, viewName)) {
							// Load the view using the searchUxUi
							ViewMetaData viewMetaData = loadView(searchCustomerName, moduleName, documentName, searchUxUi, viewName);
							if (viewMetaData != null) {
								// Convert the view ensuring view components within vanilla views are resolved with the current uxui
								View newView = convertView(searchCustomerName, searchUxUi, customer, moduleName, module, documentName, document, uxui, viewMetaData);
								result = Optional.of(newView);
								cache.put(viewKey, result);
								// Validate the current customer if we are in dev mode and the metadata has been touched
								DomainGenerator.validate((customer == null) ? CORE.getCustomer().getName() : customer.getName());
							}
						}
					}
				}
			}
		}
		
		return ((result == null) || result.isEmpty()) ? null : (View) result.get();
	}

	@SuppressWarnings("java:S107")
	private static @Nonnull ViewImpl convertView(@Nullable String searchCustomerName,
													@Nullable String searchUxUi, // only used to make the metadata name
													@Nullable Customer customer,
													@Nonnull String moduleName,
													@Nonnull Module module,
													@Nonnull String documentName,
													@Nonnull Document document,
													@Nullable String uxui, // the current uxui used to resolve view components
													@Nonnull ViewMetaData view) {
		StringBuilder metaDataNameSB = new StringBuilder(128);
		metaDataNameSB.append(moduleName).append('.').append(documentName).append('.');
		if (searchUxUi != null) {
			metaDataNameSB.append(searchUxUi).append('.');
		}
		metaDataNameSB.append(view.getName());
		if (searchCustomerName != null) {
			metaDataNameSB.append(" (").append(searchCustomerName).append(')');
		}
		String metaDataName = metaDataNameSB.toString();
		
		// Convert the view
		ViewImpl result = view.convert(metaDataName);
		result.setOverriddenCustomerName(searchCustomerName);
		result.setOverriddenUxUiName(searchUxUi);

		// Convert accesses in ViewMetaData to view, which requires customer/module/document context
		ViewUserAccessesMetaData accesses = view.getAccesses();
		result.convertAccesses(module, documentName, metaDataName, accesses);
		
		// Resolve the view ensuring view components within vanilla views are resolved with the current uxui
		result.resolve(uxui, customer, module, document, (accesses == null) || accesses.isGenerate());
		return result;
	}
	
	private @Nullable View scaffoldView(@Nullable Customer customer,
											@Nonnull Module module,
											@Nonnull Document document,
											@Nonnull String viewName,
											@Nullable String uxui) {
		if (ViewType.edit.toString().equals(viewName) || 
				ViewType.pick.toString().equals(viewName) || 
				ViewType.params.toString().equals(viewName)) {
			if (customer == null) {
				throw new MetaDataException("Cannot scaffold view " + viewName + " for document " +
												module.getName() + '.' + document.getName() + " without a customer");
			}
			ViewImpl result = new ViewGenerator(this).generate(customer, document, viewName);
			result.resolve(uxui, customer, module, document, true);
			return result;
		}
		return null;
	}

	/**
	 * Converts and caches a customer-specific UX/UI view definition.
	 *
	 * @param customer the owning customer
	 * @param uxui the UX/UI variant key
	 * @param document the owning document
	 * @param view view metadata
	 * @return the converted view
	 */
	@Override
	public @Nonnull View putView(@Nonnull Customer customer, @Nonnull String uxui, @Nonnull Document document, @Nonnull ViewMetaData view) {
		String customerName = customer.getName();
		String documentName = document.getName();
		String owningModuleName = document.getOwningModuleName();
		Module owningModule = requireModule(ProvidedRepositoryFactory.getNullSafe().getModule(null, owningModuleName), owningModuleName);
		View result = convertView(customerName, uxui, customer, owningModuleName, owningModule, documentName, document, uxui, view);
		
		StringBuilder viewKey = new StringBuilder(128);
		viewKey.append(CUSTOMERS_NAMESPACE).append(customerName).append('/');
		viewKey.append(MODULES_NAMESPACE).append(owningModuleName).append('/');
		viewKey.append(documentName).append('/').append(VIEWS_NAMESPACE);
		viewKey.append(uxui).append('/').append(view.getName());
		cache.put(viewKey.toString(), Optional.of(result));
		
		return result;
	}

	/**
	 * Converts and caches a vanilla UX/UI view definition.
	 *
	 * @param uxui the UX/UI variant key
	 * @param document the owning document
	 * @param view view metadata
	 * @return the converted view
	 */
	@Override
	public @Nonnull View putView(@Nonnull String uxui, @Nonnull Document document, @Nonnull ViewMetaData view) {
		String documentName = document.getName();
		String owningModuleName = document.getOwningModuleName();
		Module owningModule = requireModule(ProvidedRepositoryFactory.getNullSafe().getModule(null, owningModuleName), owningModuleName);
		View result = convertView(null, uxui, null, owningModuleName, owningModule, documentName, document, uxui, view);
		
		StringBuilder viewKey = new StringBuilder(128);
		viewKey.append(MODULES_NAMESPACE).append(owningModuleName).append('/');
		viewKey.append(documentName).append('/').append(VIEWS_NAMESPACE);
		viewKey.append(uxui).append('/').append(view.getName());
		cache.put(viewKey.toString(), Optional.of(result));
		
		return result;
	}
	
	/**
	 * Converts and caches a customer-specific default view definition.
	 *
	 * @param customer the owning customer
	 * @param document the owning document
	 * @param view view metadata
	 * @return the converted view
	 */
	@Override
	public @Nonnull View putView(@Nonnull Customer customer, @Nonnull Document document, @Nonnull ViewMetaData view) {
		String customerName = customer.getName();
		String documentName = document.getName();
		String owningModuleName = document.getOwningModuleName();
		Module owningModule = requireModule(ProvidedRepositoryFactory.getNullSafe().getModule(customer, owningModuleName), owningModuleName);
		View result = convertView(customerName, null, customer, owningModuleName, owningModule, documentName, document, null, view);
		
		StringBuilder viewKey = new StringBuilder(128);
		viewKey.append(CUSTOMERS_NAMESPACE).append(customerName).append('/');
		viewKey.append(MODULES_NAMESPACE).append(owningModuleName).append('/');
		viewKey.append(documentName).append('/');
		viewKey.append(VIEWS_NAMESPACE).append(view.getName());
		cache.put(viewKey.toString(), Optional.of(result));
		
		return result;
	}
	
	/**
	 * Converts and caches a vanilla default view definition.
	 *
	 * @param document the owning document
	 * @param view view metadata
	 * @return the converted view
	 */
	@Override
	public @Nonnull View putView(@Nonnull Document document, @Nonnull ViewMetaData view) {
		String documentName = document.getName();
		String owningModuleName = document.getOwningModuleName();
		Module owningModule = requireModule(ProvidedRepositoryFactory.getNullSafe().getModule(null, owningModuleName), owningModuleName);
		View result = convertView(null, null, null, owningModuleName, owningModule, documentName, document, null, view);
		
		StringBuilder viewKey = new StringBuilder(128);
		viewKey.append(MODULES_NAMESPACE).append(owningModuleName).append('/');
		viewKey.append(documentName).append('/');
		viewKey.append(VIEWS_NAMESPACE).append(view.getName());
		cache.put(viewKey.toString(), Optional.of(result));
		
		return result;
	}

	/**
	 * Returns metadata action definition for a document, preferring customer overrides.
	 *
	 * @param customer the customer context, or {@code null}
	 * @param document the owning document
	 * @param actionName the action name
	 * @return the resolved action metadata, or {@code null} when not found
	 */
	@Override
	public @Nullable ActionMetaData getMetaDataAction(@Nullable Customer customer, @Nonnull Document document, @Nonnull String actionName) {
		ActionMetaData result = null;
		if (customer != null) {
			// get customer overridden
			result = getMetaDataActionInternal(customer.getName(), document, actionName);
		}
		if (result == null) { // not overridden
			result = getMetaDataActionInternal(null, document, actionName);
		}
		return result;
	}

	/**
	 * Returns the names of a module's tasks, with the customer's additions, from the keys of the task files found
	 * (or tasks put) for the module and for the customer's version of it.
	 *
	 * <p>Complexity: O(k) in the number of cached keys.
	 *
	 * @param customer the customer whose additions to include, or {@code null} for the module's own tasks
	 * @param module the module
	 * @return the task names, each once, sorted; never {@code null}
	 */
	@Override
	public @Nonnull List<String> getTaskNames(@Nullable Customer customer, @Nonnull Module module) {
		String moduleName = module.getName();
		String vanillaPrefix = taskKey(null, moduleName, "");
		String customerPrefix = (customer == null) ? null : taskKey(customer.getName(), moduleName, "");
		Set<String> result = new TreeSet<>();
		for (String key : cache.keySet()) {
			addTaskName(result, key, vanillaPrefix);
			if (customerPrefix != null) {
				addTaskName(result, key, customerPrefix);
			}
		}
		return new ArrayList<>(result);
	}

	/**
	 * Adds the task name of a key directly below a module's tasks key.
	 *
	 * @param names	the names to add to
	 * @param key	a cache key
	 * @param tasksPrefix	the module's tasks key, ending in {@code tasks/}
	 */
	private static void addTaskName(@Nonnull Set<String> names, @Nonnull String key, @Nonnull String tasksPrefix) {
		int prefixLength = tasksPrefix.length();
		if ((key.length() > prefixLength) && key.startsWith(tasksPrefix) && (key.indexOf('/', prefixLength) < 0)) {
			names.add(key.substring(prefixLength));
		}
	}

	/**
	 * Resolves a module's task, the customer's override or addition first, loading and converting it on first use.
	 *
	 * <p>In development mode, a task is loaded again when its file is newer than the cached one and the reload-check
	 * throttle has elapsed.
	 *
	 * @param customer the customer whose override or addition to prefer, or {@code null} for the module's own task
	 * @param module the task's module
	 * @param taskName the task's name
	 * @return the task, or {@code null} when there is none of that name
	 * @throws MetaDataException if the task's file cannot be read, is not valid against {@code task.xsd}, names a
	 * 			task other than its file, or has no name, effect or description
	 */
	@Override
	public @Nullable TaskMetaData getTask(@Nullable Customer customer, @Nonnull Module module, @Nonnull String taskName) {
		String moduleName = module.getName();
		TaskMetaData result = null;
		if (customer != null) {
			result = getTaskInternal(customer.getName(), moduleName, taskName);
		}
		if (result == null) { // not overridden or added by the customer
			result = getTaskInternal(null, moduleName, taskName);
		}
		return result;
	}

	/**
	 * Returns a customer's or a module's task from the cache, loading it on first use.
	 *
	 * <p>A key that is not in the cache is no such task, and {@code null} is returned without caching anything. A key
	 * not yet loaded (an empty value) is loaded, converted and cached. In dev mode, at most once per
	 * {@code RELOAD_CHECK_THROTTLE_MILLIS}, a cached task whose file is newer than the one it was read from is loaded
	 * again.
	 *
	 * @param customerName the customer name for an override or addition; {@code null} for the module's task
	 * @param moduleName the module name
	 * @param taskName the task name
	 * @return the task, or {@code null} when there is none for the key, or this repository loads none for it
	 */
	@SuppressWarnings("java:S2789") // a null Optional is a key that is not in the cache
	private @Nullable TaskMetaData getTaskInternal(@Nullable String customerName,
													@Nonnull String moduleName,
													@Nonnull String taskName) {
		String key = taskKey(customerName, moduleName, taskName);
		Optional<MetaData> result = cache.get(key);
		if (result == null) { // no such task
			return null;
		}
		if (result.isEmpty()) {
			result = loadTaskIntoCache(customerName, moduleName, taskName, key, result);
		}
		else if (UtilImpl.DEV_MODE) {
			TaskMetaData task = (TaskMetaData) result.get();
			long currentTimeMillis = System.currentTimeMillis();
			if (task.getLastCheckedMillis() < (currentTimeMillis - RELOAD_CHECK_THROTTLE_MILLIS)) {
				task.setLastCheckedMillis(currentTimeMillis);
				if (task.getLastModifiedMillis() < taskLastModifiedMillis(customerName, moduleName, taskName)) {
					result = loadTaskIntoCache(customerName, moduleName, taskName, key, result);
				}
			}
		}
		return result.isEmpty() ? null : (TaskMetaData) result.get();
	}

	/**
	 * Loads a task, converts it and caches it under its key.
	 *
	 * @return the cached task, or {@code current} when this repository loads no task
	 */
	private @Nonnull Optional<MetaData> loadTaskIntoCache(@Nullable String customerName,
															@Nonnull String moduleName,
															@Nonnull String taskName,
															@Nonnull String key,
															@Nonnull Optional<MetaData> current) {
		TaskMetaData task = loadTask(customerName, moduleName, taskName);
		if (task == null) {
			return current;
		}
		Optional<MetaData> result = Optional.of(convertTask(customerName, moduleName, task));
		cache.put(key, result);
		return result;
	}

	/**
	 * Converts a task, naming it {@code <module>.<name>}, with {@code (<customer>)} after a customer's, in the failures.
	 *
	 * @param customerName the customer name for an override or addition; may be {@code null}
	 * @param moduleName the module name
	 * @param task the task
	 * @return the converted task
	 */
	private static @Nonnull TaskMetaData convertTask(@Nullable String customerName,
														@Nonnull String moduleName,
														@Nonnull TaskMetaData task) {
		StringBuilder metaDataName = new StringBuilder(128);
		metaDataName.append(moduleName).append('.').append(task.getName());
		if (customerName != null) {
			metaDataName.append(" (").append(customerName).append(')');
		}
		return task.convert(metaDataName.toString());
	}

	/**
	 * Returns a task's cache key, {@code [customers/<customer>/]modules/<module>/tasks/<taskName>}.
	 */
	private static @Nonnull String taskKey(@Nullable String customerName, @Nonnull String moduleName, @Nonnull String taskName) {
		StringBuilder result = new StringBuilder(128);
		if (customerName != null) {
			result.append(CUSTOMERS_NAMESPACE).append(customerName).append('/');
		}
		result.append(MODULES_NAMESPACE).append(moduleName).append('/').append(TASKS_NAMESPACE).append(taskName);
		return result.toString();
	}

	/**
	 * Converts and caches a customer's task, an override of the module's or an addition.
	 *
	 * @param customer the customer
	 * @param module the task's module
	 * @param task the task
	 * @return the converted task
	 */
	@Override
	public @Nonnull TaskMetaData putTask(@Nonnull Customer customer, @Nonnull Module module, @Nonnull TaskMetaData task) {
		return putTask(customer.getName(), module.getName(), task);
	}

	/**
	 * Converts and caches a module's task.
	 *
	 * @param module the task's module
	 * @param task the task
	 * @return the converted task
	 */
	@Override
	public @Nonnull TaskMetaData putTask(@Nonnull Module module, @Nonnull TaskMetaData task) {
		return putTask(null, module.getName(), task);
	}

	/**
	 * Converts a task and caches it under the key of its converted name.
	 *
	 * @param customerName the customer name for an override or addition; {@code null} for the module's task
	 * @param moduleName the module name
	 * @param task the task
	 * @return the converted task
	 */
	private @Nonnull TaskMetaData putTask(@Nullable String customerName, @Nonnull String moduleName, @Nonnull TaskMetaData task) {
		TaskMetaData result = convertTask(customerName, moduleName, task);
		cache.put(taskKey(customerName, moduleName, result.getName()), Optional.of(result));
		return result;
	}

	@SuppressWarnings({"java:S2789", "java:S3776"}) // Complexity OK
	private @Nullable ActionMetaData getMetaDataActionInternal(@Nullable String customerName,
																@Nonnull Document document,
																@Nonnull String actionName) {
		StringBuilder actionKeySB = new StringBuilder(128);
		if (customerName != null) {
			actionKeySB.append(CUSTOMERS_NAMESPACE).append(customerName).append('/');
		}
		actionKeySB.append(MODULES_NAMESPACE);
		String documentModuleName = document.getOwningModuleName();
		String documentName = document.getName();
		actionKeySB.append(documentModuleName).append('/').append(documentName).append('/').append(ACTIONS_NAMESPACE);
		actionKeySB.append(actionName).append(META_DATA_SUFFIX);
		String actionKey = actionKeySB.toString();
		Optional<MetaData> result = cache.get(actionKey);
		if (result != null) { // key is present
			// Load if empty
			if (result.isEmpty()) {
				// Load the action
				ActionMetaData action = loadMetaDataAction(customerName, documentModuleName, documentName, actionName);
				if (action != null) {
					action = convertMetaDataAction(customerName, documentModuleName, documentName, action);
					result = Optional.of(action);
					cache.put(actionKey, result);
				}
			}
			else {
				// Load if dev mode and new repository version
				if (UtilImpl.DEV_MODE) {
					ActionMetaData action = (ActionMetaData) result.get();
					// check last modified for the action
					long currentTimeMillis = System.currentTimeMillis();
					if (action.getLastCheckedMillis() < (currentTimeMillis - RELOAD_CHECK_THROTTLE_MILLIS)) {
						action.setLastCheckedMillis(currentTimeMillis);
						
						if (action.getLastModifiedMillis() < metaDataActionLastModifiedMillis(customerName, documentModuleName, documentName, actionName)) {
							// Load the action
							ActionMetaData newAction = loadMetaDataAction(customerName, documentModuleName, documentName, actionName);
							if (newAction != null) {
								newAction = convertMetaDataAction(customerName, documentModuleName, documentName, newAction);
								result = Optional.of(newAction);
								cache.put(actionKey, result);
							}
						}
					}
				}
			}
		}
		
		return ((result == null) || result.isEmpty()) ? null : (ActionMetaData) result.get();
	}

	private static @Nonnull ActionMetaData convertMetaDataAction(@Nullable String customerName,
																	@Nonnull String moduleName,
																	@Nonnull String documentName,
																	@Nonnull ActionMetaData action) {
		StringBuilder metaDataNameSB = new StringBuilder(128);
		metaDataNameSB.append(moduleName).append('.').append(documentName).append('.');
		metaDataNameSB.append(action.getName());
		if (customerName != null) {
			metaDataNameSB.append(" (").append(customerName).append(')');
		}
		String metaDataName = metaDataNameSB.toString();
		
		// Convert the action
		return action.convert(metaDataName);
	}

	/**
	 * Converts and caches a customer-specific action metadata definition.
	 *
	 * @param customer the owning customer
	 * @param document the owning document
	 * @param action action metadata
	 * @return the converted action metadata
	 */
	@Override
	public @Nonnull ActionMetaData putMetaDataAction(@Nonnull Customer customer, @Nonnull Document document, @Nonnull ActionMetaData action) {
		String customerName = customer.getName();
		String moduleName = document.getOwningModuleName();
		String documentName = document.getName();
		ActionMetaData result = convertMetaDataAction(customerName, moduleName, documentName, action);
		
		StringBuilder actionKey = new StringBuilder(128);
		actionKey.append(CUSTOMERS_NAMESPACE).append(customerName).append('/');
		actionKey.append(MODULES_NAMESPACE).append(moduleName).append('/');
		actionKey.append(documentName).append('/');
		actionKey.append(ACTIONS_NAMESPACE).append(action.getName()).append(META_DATA_SUFFIX);
		cache.put(actionKey.toString(), Optional.of(result));
		
		return result;
	}
	
	/**
	 * Converts and caches a vanilla action metadata definition.
	 *
	 * @param document the owning document
	 * @param action action metadata
	 * @return the converted action metadata
	 */
	@Override
	public @Nonnull ActionMetaData putMetaDataAction(@Nonnull Document document, @Nonnull ActionMetaData action) {
		String moduleName = document.getOwningModuleName();
		String documentName = document.getName();
		ActionMetaData result = convertMetaDataAction(null, moduleName, documentName, action);
		
		StringBuilder actionKey = new StringBuilder(128);
		actionKey.append(MODULES_NAMESPACE).append(moduleName).append('/');
		actionKey.append(documentName).append('/');
		actionKey.append(ACTIONS_NAMESPACE).append(action.getName()).append(META_DATA_SUFFIX);
		cache.put(actionKey.toString(), Optional.of(result));
		
		return result;
	}

	/**
	 * Returns Bizlet metadata for a document, preferring customer overrides.
	 *
	 * @param customer the customer context, or {@code null}
	 * @param document the owning document
	 * @return the resolved Bizlet metadata, or {@code null} when not found
	 */
	@Override
	public @Nullable BizletMetaData getMetaDataBizlet(@Nullable Customer customer, @Nonnull Document document) {
		BizletMetaData result = null;
		if (customer != null) {
			// get customer overridden
			result = getMetaDataBizletInternal(customer.getName(), document);
		}
		if (result == null) { // not overridden
			result = getMetaDataBizletInternal(null, document);
		}
		return result;
	}

	@SuppressWarnings({"java:S2789", "java:S3776"}) // Complexity OK
	private @Nullable BizletMetaData getMetaDataBizletInternal(@Nullable String customerName, @Nonnull Document document) {
		StringBuilder bizletKeySB = new StringBuilder(128);
		if (customerName != null) {
			bizletKeySB.append(CUSTOMERS_NAMESPACE).append(customerName).append('/');
		}
		bizletKeySB.append(MODULES_NAMESPACE);
		String documentModuleName = document.getOwningModuleName();
		String documentName = document.getName();
		bizletKeySB.append(documentModuleName).append('/').append(documentName).append('/');
		bizletKeySB.append(documentName).append(BIZLET_SUFFIX).append(META_DATA_SUFFIX);
		String bizletKey = bizletKeySB.toString();
		Optional<MetaData> result = cache.get(bizletKey);
		if (result != null) { // key is present
			// Load if empty
			if (result.isEmpty()) {
				// Load the bizlet
				BizletMetaData bizlet = loadMetaDataBizlet(customerName, documentModuleName, documentName);
				if (bizlet != null) {
					bizlet = convertMetaDataBizlet(customerName, documentModuleName, documentName, bizlet);
					result = Optional.of(bizlet);
					cache.put(bizletKey, result);
				}
			}
			else {
				// Load if dev mode and new repository version
				if (UtilImpl.DEV_MODE) {
					BizletMetaData bizlet = (BizletMetaData) result.get();
					// check last modified for the bizlet
					long currentTimeMillis = System.currentTimeMillis();
					if (bizlet.getLastCheckedMillis() < (currentTimeMillis - RELOAD_CHECK_THROTTLE_MILLIS)) {
						bizlet.setLastCheckedMillis(currentTimeMillis);
						
						if (bizlet.getLastModifiedMillis() < metaDataBizletLastModifiedMillis(customerName, documentModuleName, documentName)) {
							// Load the bizlet
							BizletMetaData newBizlet = loadMetaDataBizlet(customerName, documentModuleName, documentName);
							if (newBizlet != null) {
								newBizlet = convertMetaDataBizlet(customerName, documentModuleName, documentName, newBizlet);
								result = Optional.of(newBizlet);
								cache.put(bizletKey, result);
							}
						}
					}
				}
			}
		}
		
		return ((result == null) || result.isEmpty()) ? null : (BizletMetaData) result.get();
	}

	private static @Nonnull BizletMetaData convertMetaDataBizlet(@Nullable String customerName,
																	@Nonnull String moduleName,
																	@Nonnull String documentName,
																	@Nonnull BizletMetaData bizlet) {
		StringBuilder metaDataNameSB = new StringBuilder(128);
		metaDataNameSB.append(moduleName).append('.').append(documentName).append('.');
		metaDataNameSB.append(documentName).append(BIZLET_SUFFIX).append(META_DATA_SUFFIX);
		if (customerName != null) {
			metaDataNameSB.append(" (").append(customerName).append(')');
		}
		String metaDataName = metaDataNameSB.toString();
		
		// Convert the bizlet
		return bizlet.convert(metaDataName);
	}

	/**
	 * Converts and caches a customer-specific Bizlet metadata definition.
	 *
	 * @param customer the owning customer
	 * @param document the owning document
	 * @param bizlet Bizlet metadata
	 * @return the converted Bizlet metadata
	 */
	@Override
	public @Nonnull BizletMetaData putMetaDataBizlet(@Nonnull Customer customer, @Nonnull Document document, @Nonnull BizletMetaData bizlet) {
		String customerName = customer.getName();
		String moduleName = document.getOwningModuleName();
		String documentName = document.getName();
		BizletMetaData result = convertMetaDataBizlet(customerName, moduleName, documentName, bizlet);
		
		StringBuilder bizletKey = new StringBuilder(128);
		bizletKey.append(CUSTOMERS_NAMESPACE).append(customerName).append('/');
		bizletKey.append(MODULES_NAMESPACE).append(moduleName).append('/');
		bizletKey.append(documentName).append('/');
		bizletKey.append(documentName).append(BIZLET_SUFFIX).append(META_DATA_SUFFIX);
		cache.put(bizletKey.toString(), Optional.of(result));
		
		return result;
	}
	
	/**
	 * Converts and caches a vanilla Bizlet metadata definition.
	 *
	 * @param document the owning document
	 * @param bizlet Bizlet metadata
	 * @return the converted Bizlet metadata
	 */
	@Override
	public @Nonnull BizletMetaData putMetaDataBizlet(@Nonnull Document document, @Nonnull BizletMetaData bizlet) {
		String moduleName = document.getOwningModuleName();
		String documentName = document.getName();
		BizletMetaData result = convertMetaDataBizlet(null, moduleName, documentName, bizlet);
		
		StringBuilder bizletKey = new StringBuilder(128);
		bizletKey.append(MODULES_NAMESPACE).append(moduleName).append('/');
		bizletKey.append(documentName).append('/');
		bizletKey.append(documentName).append(BIZLET_SUFFIX).append(META_DATA_SUFFIX);
		cache.put(bizletKey.toString(), Optional.of(result));
		
		return result;
	}

	/**
	 * Registers a key placeholder for lazy metadata loading.
 	 * Called by populateKeys() implementations.
	 *
	 * @param key the repository key to add when absent
	 */
	protected void addKey(@Nonnull String key) {
		cache.putIfAbsent(key, Optional.empty());
	}
	
	/**
	 * Resolves a logical repository key through customer override precedence.
	 *
	 * <p>When {@code customerName} is provided, this first checks for a customer-specific
	 * key and then falls back to the vanilla key.
	 *
	 * @param customerName the customer name for override resolution, or {@code null}
	 * @param key the logical key
	 * @return the resolved key present in the cache, or {@code null} when not found
	 */
	@Override
	public @Nullable String vtable(@Nullable String customerName, @Nonnull String key) {
		String result = null;
		if (customerName != null) {
			result = new StringBuilder(128).append(CUSTOMERS_NAMESPACE).append(customerName).append('/').append(key).toString();
			if (! cache.containsKey(result)) {
				if (cache.containsKey(key)) {
					result = key;
				}
				else {
					result = null;
				}
			}
		}
		else if (cache.containsKey(key)) {
			result = key;
		}
		return result;
	}
}
