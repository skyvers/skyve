package org.skyve.impl.metadata.model.document;

import java.lang.reflect.Modifier;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;
import java.util.TreeSet;
import java.util.concurrent.ConcurrentHashMap;

import org.skyve.domain.Bean;
import org.skyve.domain.ChildBean;
import org.skyve.domain.DynamicBean;
import org.skyve.domain.DynamicChildBean;
import org.skyve.domain.DynamicHierarchicalBean;
import org.skyve.domain.DynamicPersistentBean;
import org.skyve.domain.DynamicPersistentChildBean;
import org.skyve.domain.DynamicPersistentHierarchicalBean;
import org.skyve.domain.HierarchicalBean;
import org.skyve.domain.PersistentBean;
import org.skyve.domain.types.converters.Converter;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.metadata.behaviour.ServerSideMetaDataAction;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.model.ModelImpl;
import org.skyve.impl.metadata.model.document.field.Enumeration;
import org.skyve.impl.metadata.model.document.field.Field;
import org.skyve.impl.metadata.model.document.field.Text;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.repository.behaviour.ActionMetaData;
import org.skyve.impl.metadata.repository.behaviour.BizletMetaData;
import org.skyve.impl.persistence.AbstractDocumentQuery;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UUIDv7;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.controller.BizExportAction;
import org.skyve.metadata.controller.BizImportAction;
import org.skyve.metadata.controller.DownloadAction;
import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.UploadAction;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.model.Attribute.Sensitivity;
import org.skyve.metadata.model.Extends;
import org.skyve.metadata.model.Persistent;
import org.skyve.metadata.model.document.Bizlet;
import org.skyve.metadata.model.document.Bizlet.DomainValue;
import org.skyve.metadata.model.document.Collection;
import org.skyve.metadata.model.document.Condition;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.document.DomainType;
import org.skyve.metadata.model.document.DynamicImage;
import org.skyve.metadata.model.document.Reference;
import org.skyve.metadata.model.document.Relation;
import org.skyve.metadata.model.document.UniqueConstraint;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.query.MetaDataQueryDefinition;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.user.User;
import org.skyve.metadata.view.View;
import org.skyve.metadata.view.View.ViewType;
import org.skyve.metadata.view.model.chart.ChartModel;
import org.skyve.metadata.view.model.comparison.ComparisonModel;
import org.skyve.metadata.view.model.list.ListModel;
import org.skyve.metadata.view.model.map.MapModel;
import org.skyve.util.ExpressionEvaluator;
import org.skyve.util.logging.Category;
import org.slf4j.Logger;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Runtime implementation of the {@link Document} contract, populated from a
 * document XML descriptor during repository bootstrap.
 *
 * <p>Extends {@link ModelImpl} with document-specific metadata: persistence
 * descriptor, conditions, bizlet class reference, actions, and the complete
 * attribute hierarchy (owned attributes and inherited ones from the parent
 * document).  After loading the fully-resolved instance is placed in the
 * repository cache and shared read-only across all threads.
 *
 * <p>Threading: not thread-safe.  The instance is written during loading and
 * read-only afterwards.
 *
 * <p>Subclass contract: subclasses must preserve the metadata lifecycle. Mutation is
 * permitted only while repository metadata is being assembled, and resolved instances
 * must be treated as read-only once published.
 *
 * @see Document
 * @see ModelImpl
 */
public class DocumentImpl extends ModelImpl implements Document {
    private static final long serialVersionUID = 9091172268741052691L;
    private static final Logger BIZLET_LOGGER = Category.BIZLET.logger();
    
	private static final String DOCUMENT_PREFIX = "Document ";

	/**
	 * The suffix of the concrete vanilla class the domain generator generates when a customer's
	 * override leaves out a vanilla attribute, and so makes the vanilla domain class abstract -
	 * <code>modules.&lt;m&gt;.domain.&lt;Document&gt;Vanilla</code>.
	 */
	public static final String VANILLA_CLASS_SUFFIX = "Vanilla";

	/**
	 * The suffix of the class the domain generator generates for a customer's override of a vanilla
	 * document - <code>customers.&lt;c&gt;.modules.&lt;m&gt;.domain.&lt;Document&gt;Override</code>.
	 */
	public static final String OVERRIDE_CLASS_SUFFIX = "Override";

	/**
	 * A bean class, with the context class loader it was loaded through.
	 */
	private record LoadedBeanClass(@Nonnull ClassLoader classLoader, @Nonnull Class<?> beanClass) {
	}

	/**
	 * The bean classes {@link #getBeanClass(Customer)} resolved outside dev mode, by customer name,
	 * or "" for the vanilla bean class. Thread-safe. Evicting cached metadata loads the document
	 * again, which drops them. A bean class loaded through another context class loader is resolved
	 * again. Transient, as class loaders are not serializable - see {@link #readResolve()}.
	 */
	private transient Map<String, LoadedBeanClass> beanClasses = new ConcurrentHashMap<>();

	private long lastModifiedMillis = Long.MAX_VALUE;
	private long lastCheckedMillis = System.currentTimeMillis();
	
	private List<UniqueConstraint> uniqueConstraints = new ArrayList<>();

	private Map<String, Reference> referencesByFieldNames = new HashMap<>();

	private Map<String, Relation> relationsByFieldNames = new HashMap<>();
	
	/**
	 * This is this document's master or parent document name. This can be <code>null</code> if no parent document exists.
	 */
	private String parentDocumentName;
	
	/**
	 * This indicates whether a database index should be created on the "parent_id" foreign key column.
	 */
	private Boolean parentDatabaseIndex;
	
	private String bizKeyMethodCode;
	// Although this is code generated into the domain class, we need it here
	// so that it can be checked by the repository implementor, as only then
	// will all the references be resolved enough to check the bindings.
	private String bizKeyExpression;
	
	private Sensitivity bizKeySensitity;

	/**
	 * A map of condition name -> Condition.
	 */
	private Map<String, Condition> conditions = new TreeMap<>();

	/**
	 * Action names defined in module privileges - Used when generating views.
	 */
	private Set<String> definedActionNames = new TreeSet<>();

	/**
	 * Indicates if the document is the target end of some ordered collection.
	 * Any collection type can be ordered.  This just indicates it.
	 */
	private boolean ordered;
	
	private String documentation;
	
	private Map<String, String> properties = new LinkedHashMap<>();
	
	/**
	 * Returns the last metadata modification timestamp recorded for this document.
	 *
	 * @return the last modification time in milliseconds since the epoch.
	 */
	@Override
	public long getLastModifiedMillis() {
		return lastModifiedMillis;
	}

	/**
	 * Sets the last metadata modification timestamp recorded for this document.
	 *
	 * @param lastModifiedMillis the last modification time in milliseconds since the epoch.
	 */
	public void setLastModifiedMillis(long lastModifiedMillis) {
		this.lastModifiedMillis = lastModifiedMillis;
	}

	/**
	 * Returns the last repository validation timestamp recorded for this document.
	 *
	 * @return the last check time in milliseconds since the epoch.
	 */
	@Override
	public long getLastCheckedMillis() {
		return lastCheckedMillis;
	}

	/**
	 * Sets the last repository validation timestamp recorded for this document.
	 *
	 * @param lastCheckedMillis the last check time in milliseconds since the epoch.
	 */
	@Override
	public void setLastCheckedMillis(long lastCheckedMillis) {
		this.lastCheckedMillis = lastCheckedMillis;
	}

	/**
	 * Creates a new bean instance for the supplied user context.
	 *
	 * <p>Side effects: performs dependency injection, applies implicit biz identity fields,
	 * executes customer interceptors and the document bizlet {@code newInstance()} hook,
	 * and clears initial dirty-tracking values.
	 *
	 * @param user the active user context used to derive customer and ownership values.
	 * @return a fully initialised bean instance.
	 * @throws Exception if bean creation, interception, or bizlet execution fails.
	 */
	@Override
	@SuppressWarnings({ "unused", "null" }) // Defensive check against App coders Bizlet.newIntance() returning null
	public @Nonnull <T extends Bean> T newInstance(@Nonnull User user) throws Exception {
		Customer customer = user.getCustomer();
		T result = newInstance(customer);
		
		// Inject any dependencies
		UtilImpl.inject(result);

		// Set implicit properties
		// NB These properties need to be set before the bizlet.newInstance() is called.
		// For singletons, if we were to set these after the bizlet call, 
		// this could make the object dirty and cause it to be flushed to the datastore
		// (and uprevved resulting in more contention and optimistic locks etc)
		result.setBizCustomer(customer.getName());
		result.setBizDataGroupId(user.getDataGroupId());
		result.setBizUserId(user.getId());

		CustomerImpl internalCustomer = (CustomerImpl) customer;
		boolean vetoed = internalCustomer.interceptBeforeNewInstance(result);
		if (! vetoed) {
			// Run bizlet newInstance()
			Bizlet<T> bizlet = getBizlet(customer);
			if (bizlet != null) {
				if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info("Entering {}.newInstance: {}", bizlet.getClass().getName(), result);
				result = bizlet.newInstance(result);
				if (result == null) {
					throw new IllegalStateException(bizlet.getClass().getName() + ".newInstance() returned null");
				}
                if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info("Exiting {}.newInstance: {}", bizlet.getClass().getName(), result);
			}

			internalCustomer.interceptAfterNewInstance(result);
		}

		// clear the object's dirtiness
		result.originalValues().clear();

		return result;
	}

	/**
	 * Resolves the concrete bean class for this document and customer.
	 *
	 * <p>For dynamic documents this returns an in-memory dynamic bean type. For static
	 * documents this resolves generated domain and optional extension classes through the
	 * repository vtable, including customer overrides.
	 *
	 * <p>Side effects: outside dev mode, caches the class for the customer, so that the classes
	 * that do not exist are looked for once. Evicting cached metadata, which loads the document
	 * again, or another context class loader, resolves it again.
	 *
	 * @param customer the customer context used for repository vtable resolution, or {@code null}
	 * 			for the vanilla bean class, which a customer that does not override the document gets.
	 * @return the concrete bean class.
	 * @throws ClassNotFoundException if a mapped class cannot be loaded.
	 */
	@SuppressWarnings("unchecked")
	public @Nonnull <T extends Bean> Class<T> getBeanClass(@Nullable Customer customer)
	throws ClassNotFoundException {
		if (isDynamic()) {
			return (Class<T>) dynamicBeanClass();
		}
		
		String customerName = (customer == null) ? null : customer.getName();
		ClassLoader classLoader = Thread.currentThread().getContextClassLoader();
		if (UtilImpl.DEV_MODE) { // classes can be regenerated and reloaded
			return (Class<T>) loadBeanClass(customerName, classLoader);
		}
		String key = (customerName == null) ? "" : customerName;
		LoadedBeanClass result = beanClasses.get(key);
		if ((result == null) || (result.classLoader() != classLoader)) {
			result = new LoadedBeanClass(classLoader, loadBeanClass(customerName, classLoader));
			beanClasses.put(key, result);
		}
		return (Class<T>) result.beanClass();
	}

	/**
	 * Returns the framework bean class of this dynamic document, by whether it is persistent and
	 * whether it is hierarchical or a child.
	 *
	 * @return	the dynamic bean class.
	 */
	private @Nonnull Class<? extends Bean> dynamicBeanClass() {
		boolean persistent = (getPersistent() != null);
		if (parentDocumentName == null) {
			return persistent ? DynamicPersistentBean.class : DynamicBean.class;
		}
		if (parentDocumentName.equals(getName())) { // hierarchical
			return persistent ? DynamicPersistentHierarchicalBean.class : DynamicHierarchicalBean.class;
		}
		// child
		return persistent ? DynamicPersistentChildBean.class : DynamicChildBean.class;
	}

	/**
	 * Loads the bean class of this static document for a customer (see {@link #getBeanClass(Customer)}).
	 * A hand-crafted extension is looked for first, in the module or as a customer override, unless the
	 * customer overrides the document with the vanilla extension - its generated override class extends it.
	 *
	 * @param customerName	The customer name, or {@code null} for the vanilla bean class.
	 * @param classLoader	The context class loader to load it through.
	 * @return	the bean class.
	 * @throws ClassNotFoundException	if a mapped class cannot be loaded.
	 */
	private @Nonnull Class<?> loadBeanClass(@Nullable String customerName, @Nonnull ClassLoader classLoader)
	throws ClassNotFoundException {
		String documentName = getName();

		ProvidedRepository repository = ProvidedRepositoryFactory.getNullSafe();
		StringBuilder key = new StringBuilder(128).append(ProvidedRepository.MODULES_NAMESPACE).append(getOwningModuleName()).append('/').append(documentName);
		String packagePath = repository.vtable(customerName, key.toString());
		if (packagePath == null) {
			throw new ClassNotFoundException(key + " not found in the repository vtable");
		}
		
		StringBuilder className = new StringBuilder(128);
		try {
			key.append('/').append(documentName).append("Extension");
			String extensionKey = repository.vtable(customerName, key.toString());
			boolean customerDocument = packagePath.startsWith(ProvidedRepository.CUSTOMERS_NAMESPACE);
			if ((extensionKey != null) &&
					((! customerDocument) || extensionKey.startsWith(ProvidedRepository.CUSTOMERS_NAMESPACE))) {
				className.append(extensionKey.replace('/', '.'));
				return classLoader.loadClass(className.toString());
			}

			// Convert the vtable key to a package path
			packagePath = packagePath.replace('/', '.');
			packagePath = packagePath.substring(0, packagePath.lastIndexOf('.') + 1);
			return customerDocument ?
					loadCustomerBeanClass(packagePath, extensionKey, className, classLoader) :
					loadVanillaBeanClass(packagePath, className, classLoader);
		}
		catch (ClassNotFoundException e) {
			if (UtilImpl.DEV_MODE) {
				throw new ClassNotFoundException("Bean Class " + className.toString() + " not found. Is domain generation required or are there compile errors?", e);
			}
			throw e;
		}
	}

	/**
	 * Loads the bean class of a customer's override of this document, or of a new customer document:
	 * the customer's <code>&lt;Document&gt;Override</code>, else the customer's domain class, else the
	 * vanilla extension or the vanilla domain class.
	 *
	 * @param packagePath	The customer's package of the document, ending in '.'.
	 * @param extensionKey	The vtable key of the vanilla extension, or {@code null} if there is none.
	 * @param className	Set to the name of the class last looked for.
	 * @param classLoader	The context class loader to load it through.
	 * @return	the bean class.
	 * @throws ClassNotFoundException	if no class can be loaded.
	 */
	private @Nonnull Class<?> loadCustomerBeanClass(@Nonnull String packagePath,
														@Nullable String extensionKey,
														@Nonnull StringBuilder className,
														@Nonnull ClassLoader classLoader)
	throws ClassNotFoundException {
		String documentName = getName();
		String customerClassName = packagePath + ProvidedRepository.DOMAIN_NAME + '.' + documentName;
		Class<?> result = loadClassIfPresent(customerClassName + OVERRIDE_CLASS_SUFFIX, className, classLoader);
		if (result == null) {
			result = loadClassIfPresent(customerClassName, className, classLoader);
		}
		if (result == null) { // no override or base class in customer area
			// Use the vanilla extension, or else the domain class in the modules area
			className.setLength(0);
			if (extensionKey != null) {
				className.append(extensionKey.replace('/', '.'));
			}
			else {
				className.append(ProvidedRepository.MODULES_NAME).append('.').append(getOwningModuleName()).append('.').append(ProvidedRepository.DOMAIN_NAME).append('.').append(documentName);
			}
			result = classLoader.loadClass(className.toString());
		}
		return result;
	}

	/**
	 * Loads the vanilla bean class of this document: its domain class, or <code>&lt;Document&gt;Vanilla</code>
	 * if the domain class is abstract because a customer's override leaves out a vanilla attribute.
	 *
	 * @param packagePath	The module's package of the document, ending in '.'.
	 * @param className	Set to the name of the class last looked for.
	 * @param classLoader	The context class loader to load it through.
	 * @return	the bean class.
	 * @throws ClassNotFoundException	if the domain class cannot be loaded.
	 */
	private @Nonnull Class<?> loadVanillaBeanClass(@Nonnull String packagePath,
													@Nonnull StringBuilder className,
													@Nonnull ClassLoader classLoader)
	throws ClassNotFoundException {
		className.setLength(0);
		className.append(packagePath).append(ProvidedRepository.DOMAIN_NAME).append('.').append(getName());
		Class<?> result = classLoader.loadClass(className.toString());
		if (Modifier.isAbstract(result.getModifiers())) {
			Class<?> vanillaClass = loadClassIfPresent(className + VANILLA_CLASS_SUFFIX, className, classLoader);
			if (vanillaClass != null) { // otherwise stick with the domain class
				result = vanillaClass;
			}
		}
		return result;
	}

	/**
	 * Loads a class if it exists.
	 *
	 * @param name	The class name.
	 * @param className	Set to the class name.
	 * @param classLoader	The class loader to load it through.
	 * @return	the class, or {@code null} if it does not exist.
	 */
	private static @Nullable Class<?> loadClassIfPresent(@Nonnull String name,
															@Nonnull StringBuilder className,
															@Nonnull ClassLoader classLoader) {
		className.setLength(0);
		className.append(name);
		try {
			return classLoader.loadClass(name);
		}
		catch (@SuppressWarnings("unused") ClassNotFoundException e) {
			return null;
		}
	}

	/**
	 * Creates the transient bean class cache again after deserialisation.
	 *
	 * @return	this document.
	 */
	protected @Nonnull Object readResolve() {
		beanClasses = new ConcurrentHashMap<>();
		return this;
	}

	/**
	 * Instantiates a base bean without running interceptors or bizlet {@code newInstance()}.
	 *
	 * <p>Creates either a dynamic bean with default framework properties or a compiled
	 * domain bean via its default constructor, then applies dynamic attribute defaults.
	 *
	 * @param customer the customer context used for class resolution and attribute defaults.
	 * @return the newly created base bean.
	 * @throws Exception if class resolution or object construction fails.
	 */
	@SuppressWarnings({"java:S3776", "java:S112"}) // Complexity OK; throws Exception in API for app coder convenience
	public @Nonnull <T extends Bean> T newInstance(@Nonnull Customer customer) throws Exception {
		T result = null;
		
		if (isDynamic()) {
			final Map<String, Object> p = new TreeMap<>();
			
			// Bean
			p.put(Bean.DOCUMENT_ID, UUIDv7.create().toString());
			p.put(Bean.BIZ_KEY, null);
			p.put(Bean.CUSTOMER_NAME, null);
			p.put(Bean.DATA_GROUP_ID, null);
			p.put(Bean.USER_ID, null);
			
			// PersistentBean
			boolean isPersistent = false;
			Persistent persistent = getPersistent();
			if (persistent != null) { // includes mapped strategy as these are generated to AbstractPersistentBean extensions
				isPersistent = true;
				p.put(PersistentBean.VERSION_NAME, null);
				p.put(PersistentBean.LOCK_NAME, null);
				p.put(PersistentBean.FLAG_COMMENT_NAME, null);
				p.put(PersistentBean.TAGGED_NAME, null);
			}
			
			boolean isHierarchical = false;
			boolean isChild = false;
			if (parentDocumentName != null) {
				String name = getName();
				// HierarchicalBean
				if (parentDocumentName.equals(name)) {
					isHierarchical = true;
					p.put(HierarchicalBean.PARENT_ID, null);
				}
				// ChildBean
				else {
				 isChild = true;
				 p.put(ChildBean.PARENT_NAME, null);
				 p.put(Bean.ORDINAL_NAME, null);
				}
			}
			
			if (isHierarchical) {
				@SuppressWarnings("unchecked")
				T t = isPersistent ?
						(T) new DynamicPersistentHierarchicalBean(getOwningModuleName(), getName(), p) :
						(T) new DynamicHierarchicalBean(getOwningModuleName(), getName(), p);
				result = t;
			}
			else if (isChild) {
				@SuppressWarnings("unchecked")
				T t = isPersistent ?
						(T) new DynamicPersistentChildBean(getOwningModuleName(), getName(), p) :
						(T) new DynamicChildBean(getOwningModuleName(), getName(), p);
				result = t;
			}
			else {
				@SuppressWarnings("unchecked")
				T t = isPersistent ?
						(T) new DynamicPersistentBean(getOwningModuleName(), getName(), p) :
						(T) new DynamicBean(getOwningModuleName(), getName(), p);
				result = t;
			}
			// default any dynamic values here
			final T t = result; // to get around final required in forEach()
			getAllAttributes(customer).forEach(a -> t.putDynamic(a.getName(), dynamicDefaultValue(a, t)));
		}
		else {
			final Class<T> beanClass = getBeanClass(customer);
			result = beanClass.getDeclaredConstructor().newInstance();
			populateDynamicAttributeDefaults(customer, result);
		}
		
		return result;
	}
	
	/**
	 * Populates dynamic default values for dynamic attributes on a compiled bean instance.
	 */
	public void populateDynamicAttributeDefaults(@Nonnull Customer customer, @Nonnull Bean bean) {
		Module m = customer.getModule(getOwningModuleName());

		getAllAttributes(customer).forEach(a -> {
			if (BindUtil.isDynamic(customer, m, this, a)) {
				bean.putDynamic(a.getName(), dynamicDefaultValue(a, bean));
			}
		});
	}
	
	/**
	 * Computes the framework default value for a dynamic attribute.
	 *
	 * @param attribute the attribute being initialised.
	 * @param bean the bean receiving the default value.
	 * @return the resolved default value, or {@code null} when no default applies.
	 */
	@SuppressWarnings("java:S3776") // Complexity OK
	private static @Nullable Object dynamicDefaultValue(@Nonnull Attribute attribute, @Nonnull Bean bean) {
		Object result = null;
		
		if (attribute instanceof Field field) {
			String defaultValue = field.getDefaultValue();
			if (defaultValue != null) {
				Class<?> implementingType = attribute.getImplementingType();
				if (String.class.equals(implementingType)) {
					if (BindUtil.containsSkyveExpressions(defaultValue)) {
						result = BindUtil.formatMessage(defaultValue, bean);
					}
					else {
						// NB Take care of escaped '{'
						result = defaultValue.replace("\\{", "{");
					}
				}
				else {
					if (BindUtil.isSkyveExpression(defaultValue)) {
						result = ExpressionEvaluator.evaluate(defaultValue, bean);
					}
					else {
						Converter<?> converter = null;
						if (attribute instanceof Enumeration enumeration) {
							converter = enumeration.getConverter();
						}

						result = BindUtil.fromSerialised(converter, implementingType, defaultValue);
					}
				}
			}
		}
		else if ((attribute instanceof Collection) || (attribute instanceof InverseMany)) {
			result = new ArrayList<>();
		}
		
		return result;
	}

	/**
	 * Returns the named unique constraint declared on this document.
	 *
	 * @param name the unique-constraint name.
	 * @return the matching constraint, or {@code null} if it is not defined.
	 */
	@Override
	public @Nullable UniqueConstraint getUniqueConstraint(@Nonnull String name) {
		return (UniqueConstraint) getMetaData(name);
	}

	/**
	 * Registers a unique constraint on this document.
	 *
	 * <p>Side effects: stores the constraint in both the general metadata map and the
	 * ordered unique-constraint list.
	 *
	 * @param constraint the constraint metadata to register.
	 */
	public void putUniqueConstraint(@Nonnull UniqueConstraint constraint) {
		putMetaData(constraint.getName(), constraint);
		uniqueConstraints.add(constraint);
	}

	/**
	 * Resolves a dynamic image definition for this document.
	 *
	 * @param customer the customer context used for repository lookup.
	 * @param name the dynamic-image name.
	 * @return the resolved dynamic image.
	 * @throws MetaDataException if none is defined.
	 */
	@Override
	public @Nonnull <T extends Bean> DynamicImage<T> getDynamicImage(@Nullable Customer customer, @Nonnull String name) {
		DynamicImage<T> result = ProvidedRepositoryFactory.getNullSafe().getDynamicImage(customer, this, name, true);
		if (result == null) {
			throw new MetaDataException(DOCUMENT_PREFIX + getName() + " has no dynamic image defined for " + name);
		}
		return result;
	}

	/**
	 * Returns the unique constraints declared on this document.
	 *
	 * @return an unmodifiable list of unique constraints in declaration order.
	 */
	@Override
	public @Nonnull List<UniqueConstraint> getUniqueConstraints() {
		return Collections.unmodifiableList(uniqueConstraints);
	}

	/**
	 * Returns the reference metadata registered under the supplied field name.
	 *
	 * @param referenceName the reference field name.
	 * @return the matching reference, or {@code null} if the field is not a reference.
	 */
	@Override
	public @Nullable Reference getReferenceByName(@Nonnull String referenceName) {
		return referencesByFieldNames.get(referenceName);
	}

	/**
	 * Resolves the related document for the named relation, searching up the document
	 * inheritance hierarchy when necessary. Each document's base document and relations are
	 * resolved through the module that owns it.
	 *
	 * @param customer the customer context used for document resolution.
	 * @param relationName the relation field name.
	 * @return the related document metadata.
	 * @throws IllegalStateException if the relation or its target document is not defined.
	 */
	@Override
	public @Nonnull Document getRelatedDocument(@Nonnull Customer customer, @Nonnull String relationName) {
		Relation relation = relationsByFieldNames.get(relationName);

		// Find the relation up the document extension hierarchy
		DocumentImpl currentDocument = this;
		Extends currentExtends = getExtends();
		while ((relation == null) && (currentExtends != null)) {
			Module module = customer.getModule(currentDocument.getOwningModuleName());
			currentDocument = (DocumentImpl) module.getDocument(customer, currentExtends.getDocumentName());
			relation = currentDocument.relationsByFieldNames.get(relationName);
			currentExtends = currentDocument.getExtends();
		}
		
		if (relation == null) {
			throw new IllegalStateException("Document has no related document defined for " + relationName);
		}

		String relatedDocumentName = relation.getDocumentName();
		@SuppressWarnings("null") // relations built in code bypass the XSD; unit tests assert this
		boolean relatedDocumentNameMissing = (relatedDocumentName == null);
		if (relatedDocumentNameMissing) {
			throw new IllegalStateException("Document has no related document defined for " + relationName);
		}

		// the relation names a document within the module of the document that declares it
		return customer.getModule(currentDocument.getOwningModuleName()).getDocument(customer, relatedDocumentName);
	}

	/**
	 * Returns the names of reference relations declared on this document.
	 *
	 * @return the live set view of reference field names.
	 */
	@Override
	public @Nonnull Set<String> getReferenceNames() {
		return referencesByFieldNames.keySet();
	}

	/**
	 * Registers a relation on this document.
	 *
	 * <p>Side effects: updates the relation map, optionally records the relation as a
	 * reference, and exposes it through the document attribute registry.
	 *
	 * @param relation the relation metadata to register.
	 */
	public void putRelation(@Nonnull Relation relation) {
		relationsByFieldNames.put(relation.getName(), relation);
		if (relation instanceof Reference reference) {
			referencesByFieldNames.put(reference.getName(), reference);
		}
		putAttribute(relation);
	}

	/**
	 * Returns the parent or master document name for this document.
	 *
	 * @return the parent document name, or {@code null} when this document has no parent.
	 */
	@Override
	public @Nullable String getParentDocumentName() {
		return parentDocumentName;
	}

	/**
	 * Sets the parent or master document name for this document.
	 *
	 * @param parentDocumentName the parent document name, or {@code null} for a root document.
	 */
	public void setParentDocumentName(@Nullable String parentDocumentName) {
		this.parentDocumentName = parentDocumentName;
	}
	
	/**
	 * Indicates whether the parent foreign key should be indexed in the database.
	 *
	 * @return {@code Boolean.TRUE} to create the index, {@code Boolean.FALSE} to suppress it,
	 *         or {@code null} to use repository defaults.
	 */
	public @Nullable Boolean getParentDatabaseIndex() {
		return parentDatabaseIndex;
	}

	/**
	 * Sets whether the parent foreign key should be indexed in the database.
	 *
	 * @param parentDatabaseIndex {@code Boolean.TRUE} to create the index,
	 *        {@code Boolean.FALSE} to suppress it, or {@code null} to use repository defaults.
	 */
	public void setParentDatabaseIndex(@Nullable Boolean parentDatabaseIndex) {
		this.parentDatabaseIndex = parentDatabaseIndex;
	}

	/**
	 * Returns the generated Java source used to implement the business-key method.
	 *
	 * @return the business-key method source, or {@code null} if none is defined.
	 */
	public @Nullable String getBizKeyMethodCode() {
		return bizKeyMethodCode;
	}

	/**
	 * Sets the generated Java source used to implement the business-key method.
	 *
	 * @param bizKeyMethodCode the business-key method source.
	 */
	public void setBizKeyMethodCode(@Nullable String bizKeyMethodCode) {
		this.bizKeyMethodCode = bizKeyMethodCode;
	}

	/**
	 * Returns the declarative business-key expression for this document.
	 *
	 * @return the business-key expression, or {@code null} if none is defined.
	 */
	@Override
	public @Nullable String getBizKeyExpression() {
		return bizKeyExpression;
	}

	/**
	 * Sets the declarative business-key expression for this document.
	 *
	 * @param bizKeyExpression the expression used to derive the business key.
	 */
	public void setBizKeyExpression(@Nullable String bizKeyExpression) {
		this.bizKeyExpression = bizKeyExpression;
	}
	
	/**
	 * Returns the sensitivity classification applied to this document's business key.
	 *
	 * @return the business-key sensitivity.
	 */
	@Override
	public @Nullable Sensitivity getBizKeySensitity() {
		return bizKeySensitity;
	}

	/**
	 * Sets the sensitivity classification applied to this document's business key.
	 *
	 * @param bizKeySensitity the business-key sensitivity.
	 */
	public void setBizKeySensitity(@Nullable Sensitivity bizKeySensitity) {
		this.bizKeySensitity = bizKeySensitity;
	}

	/**
	 * Sets the business-key value on the supplied persistent bean.
	 *
	 * <p>Side effects: evaluates the dynamic business-key expression when required,
	 * normalises blank values, substitutes {@code "Unknown"} for missing results, and
	 * truncates the final key to the database dialect's maximum supported length.
	 *
	 * @param bean the persistent bean whose business key should be updated.
	 */
	@Override
	public void setBizKey(@Nonnull PersistentBean bean) {
		// Get the bizKey value
		String bizKey = null;
		if (isDynamic()) {
			try {
				if (bizKeyExpression != null) {
					bizKey = BindUtil.formatMessage(bizKeyExpression, bean);
				}
			}
			catch (@SuppressWarnings("unused") Exception e) {
				// nothing to do here
			}
		}
		else {
			bizKey = bean.getBizKey();
		}
		
		// Process the value
		bizKey = UtilImpl.processStringValue(bizKey);
		if (bizKey == null) {
			bizKey = "Unknown";
		}
		else {
			int bizKeyLength = AbstractPersistence.getBizKeyLength();
			if (bizKey.length() > bizKeyLength) {
				bizKey = bizKey.substring(0, bizKeyLength);
			}
		}

		// Set the value
		bean.setBizKey(bizKey);
	}
	
	/**
	 * Indicates whether any collection targeting this document preserves row order.
	 *
	 * @return {@code true} if the document participates in an ordered collection.
	 */
	@Override
	public boolean isOrdered() {
		return ordered;
	}

	/**
	 * Sets whether any collection targeting this document preserves row order.
	 *
	 * @param ordered {@code true} if the document participates in an ordered collection.
	 */
	public void setOrdered(boolean ordered) {
		this.ordered = ordered;
	}

	/**
	 * Returns the condition metadata declared on this document.
	 *
	 * @return the live condition map keyed by condition name.
	 */
	public @Nonnull Map<String, Condition> getConditions() {
		return conditions;
	}

	/**
	 * Resolves the parent document metadata for this document.
	 *
	 * @param customer the customer context used for repository resolution, or {@code null}
	 *        to resolve against the base repository only.
	 * @return the parent document metadata, or {@code null} when this document has no parent.
	 */
	@Override
	public @Nullable Document getParentDocument(@Nullable Customer customer) {
		Document result = null;

		if (parentDocumentName != null) {
			String owningModuleName = getOwningModuleName();
			if (customer == null) {
				Module owningModule = ProvidedRepositoryFactory.getNullSafe().getModule(null, owningModuleName);
				if (owningModule != null) {
					result = owningModule.getDocument(null, parentDocumentName);
				}
				else {
					throw new MetaDataException("Owning module " + owningModuleName + " not found in repository");
				}
			}
			else {
				result = customer.getModule(owningModuleName).getDocument(customer, parentDocumentName);
			}
		}

		return result;
	}

	/**
	 * Resolves the bizlet for this document and attaches any metadata-defined bizlet.
	 *
	 * @param customer the customer context used for repository lookup.
	 * @return the resolved bizlet, a metadata-only adapter, or {@code null} if no bizlet exists.
	 */
	@Override
	public @Nullable <T extends Bean> Bizlet<T> getBizlet(@Nullable Customer customer) {
		ProvidedRepository repository = ProvidedRepositoryFactory.getNullSafe();
		Bizlet<T> result = repository.getBizlet(customer, this, true);
		BizletMetaData metaDataBizlet = repository.getMetaDataBizlet(customer, this);
		if (result != null) {
			result.setMetaDataBizlet(metaDataBizlet);
		}
		else if (metaDataBizlet != null) {
			result = new Bizlet<>();
			result.setMetaDataBizlet(metaDataBizlet);
		}
		return result;
	}

	/**
	 * Resolves the named comparison model for this document.
	 *
	 * @param customer the customer context used for repository lookup.
	 * @param modelName the comparison-model name.
	 * @param runtime whether runtime overrides should be consulted.
	 * @return the resolved comparison model.
	 * @throws MetaDataException if none is defined.
	 */
	@Override
	public @Nonnull <T extends Bean, C extends Bean> ComparisonModel<T, C> getComparisonModel(@Nullable Customer customer, @Nonnull String modelName, boolean runtime) {
		ComparisonModel<T, C> result = ProvidedRepositoryFactory.getNullSafe().getComparisonModel(customer, this, modelName, runtime);
		if (result == null) {
			throw new MetaDataException(DOCUMENT_PREFIX + getName() + " has no comparison model defined for " + modelName);
		}
		return result;
	}

	/**
	 * Resolves the named map model for this document.
	 *
	 * @param customer the customer context used for repository lookup.
	 * @param modelName the map-model name.
	 * @param runtime whether runtime overrides should be consulted.
	 * @return the resolved map model.
	 * @throws MetaDataException if none is defined.
	 */
	@Override
	public @Nonnull <T extends Bean> MapModel<T> getMapModel(@Nullable Customer customer, @Nonnull String modelName, boolean runtime) {
		MapModel<T> result = ProvidedRepositoryFactory.getNullSafe().getMapModel(customer, this, modelName, runtime);
		if (result == null) {
			throw new MetaDataException(DOCUMENT_PREFIX + getName() + " has no map model defined for " + modelName);
		}
		return result;
	}

	/**
	 * Resolves the named chart model for this document.
	 *
	 * @param customer the customer context used for repository lookup.
	 * @param modelName the chart-model name.
	 * @param runtime whether runtime overrides should be consulted.
	 * @return the resolved chart model.
	 * @throws MetaDataException if none is defined.
	 */
	@Override
	public @Nonnull <T extends Bean> ChartModel<T> getChartModel(@Nullable Customer customer, @Nonnull String modelName, boolean runtime) {
		ChartModel<T> result = ProvidedRepositoryFactory.getNullSafe().getChartModel(customer, this, modelName, runtime);
		if (result == null) {
			throw new MetaDataException(DOCUMENT_PREFIX + getName() + " has no chart model defined for " + modelName);
		}
		return result;
	}

	/**
	 * Resolves the named list model for this document.
	 *
	 * @param customer the customer context used for repository lookup.
	 * @param modelName the list-model name.
	 * @param runtime whether runtime overrides should be consulted.
	 * @return the resolved list model.
	 * @throws MetaDataException if none is defined.
	 */
	@Override
	public @Nonnull <T extends Bean> ListModel<T> getListModel(@Nullable Customer customer, @Nonnull String modelName, boolean runtime) {
		ListModel<T> result = ProvidedRepositoryFactory.getNullSafe().getListModel(customer, this, modelName, runtime);
		if (result == null) {
			throw new MetaDataException(DOCUMENT_PREFIX + getName() + " has no list model defined for " + modelName);
		}
		return result;
	}

	/**
	 * Resolves the named server-side action for this document.
	 *
	 * <p>If the action is declared purely in metadata, this returns a metadata-backed
	 * {@link ServerSideMetaDataAction} wrapper instead of a compiled action class.
	 *
	 * @param customer the customer context used for repository lookup.
	 * @param className the action class or metadata action name.
	 * @param runtime whether runtime overrides should be consulted.
	 * @return the resolved server-side action.
	 * @throws MetaDataException if none is defined.
	 */
	@Override
	public @Nonnull ServerSideAction<Bean> getServerSideAction(@Nullable Customer customer, @Nonnull String className, boolean runtime) {
		ProvidedRepository repository = ProvidedRepositoryFactory.getNullSafe();
		ActionMetaData metaDataAction = repository.getMetaDataAction(customer, this, className);
		if (metaDataAction != null) {
			return new ServerSideMetaDataAction(metaDataAction);
		}
		
		ServerSideAction<Bean> result = repository.getServerSideAction(customer, this, className, runtime);
		if (result == null) {
			throw new MetaDataException(DOCUMENT_PREFIX + getName() + " has no server-side action defined for " + className);
		}
		return result;
	}

	/**
	 * Resolves the named BizPort export action for this document.
	 *
	 * @param customer the customer context used for repository lookup.
	 * @param className the export action class name.
	 * @param runtime whether runtime overrides should be consulted.
	 * @return the resolved export action.
	 * @throws MetaDataException if none is defined.
	 */
	@Override
	public @Nonnull BizExportAction getBizExportAction(@Nullable Customer customer, @Nonnull String className, boolean runtime) {
		BizExportAction result = ProvidedRepositoryFactory.getNullSafe().getBizExportAction(customer, this, className, runtime);
		if (result == null) {
			throw new MetaDataException(DOCUMENT_PREFIX + getName() + " has no BizPort export action defined for " + className);
		}
		return result;
	}

	/**
	 * Resolves the named BizPort import action for this document.
	 *
	 * @param customer the customer context used for repository lookup.
	 * @param className the import action class name.
	 * @param runtime whether runtime overrides should be consulted.
	 * @return the resolved import action.
	 * @throws MetaDataException if none is defined.
	 */
	@Override
	public @Nonnull BizImportAction getBizImportAction(@Nullable Customer customer, @Nonnull String className, boolean runtime) {
		BizImportAction result = ProvidedRepositoryFactory.getNullSafe().getBizImportAction(customer, this, className, runtime);
		if (result == null) {
			throw new MetaDataException(DOCUMENT_PREFIX + getName() + " has no BizPort import action defined for " + className);
		}
		return result;
	}

	/**
	 * Resolves the named download action for this document.
	 *
	 * @param customer the customer context used for repository lookup.
	 * @param className the download action class name.
	 * @param runtime whether runtime overrides should be consulted.
	 * @return the resolved download action.
	 * @throws MetaDataException if none is defined.
	 */
	@Override
	public @Nonnull DownloadAction<Bean> getDownloadAction(@Nullable Customer customer, @Nonnull String className, boolean runtime) {
		DownloadAction<Bean> result = ProvidedRepositoryFactory.getNullSafe().getDownloadAction(customer, this, className, runtime);
		if (result == null) {
			throw new MetaDataException(DOCUMENT_PREFIX + getName() + " has no download action defined for " + className);
		}
		return result;
	}

	/**
	 * Resolves the named upload action for this document.
	 *
	 * @param customer the customer context used for repository lookup.
	 * @param className the upload action class name.
	 * @param runtime whether runtime overrides should be consulted.
	 * @return the resolved upload action.
	 * @throws MetaDataException if none is defined.
	 */
	@Override
	public @Nonnull UploadAction<Bean> getUploadAction(@Nullable Customer customer, @Nonnull String className, boolean runtime) {
		UploadAction<Bean> result = ProvidedRepositoryFactory.getNullSafe().getUploadAction(customer, this, className, runtime);
		if (result == null) {
			throw new MetaDataException(DOCUMENT_PREFIX + getName() + " has no upload action defined for " + className);
		}
		return result;
	}

	/**
	 * Resolves domain values for the supplied attribute.
	 *
	 * <p>Delegates to constant, variant, or dynamic bizlet hooks as required and falls
	 * back to reference-query based resolution when business logic does not supply values.
	 *
	 * @param customer the internal customer context used for interception and caching.
	 * @param domainType the domain strategy declared by the attribute.
	 * @param attribute the attribute whose domain values are required.
	 * @param owningBean the current owning bean for dynamic-domain resolution.
	 * @param runtime whether runtime overrides should be consulted.
	 * @param <T> the owning bean type.
	 * @return the resolved domain values, never {@code null}.
	 * @throws MetaDataException if bizlet or query-based resolution fails.
	 */
	@SuppressWarnings("java:S3776") // Complexity OK
	public @Nonnull <T extends Bean> List<DomainValue> getDomainValues(@Nonnull CustomerImpl customer,
																		@Nullable DomainType domainType,
																		@Nonnull Attribute attribute,
																		@Nullable T owningBean,
																		boolean runtime) {
		List<DomainValue> result = null;
		
		if (domainType != null) {
			ProvidedRepository repository = ProvidedRepositoryFactory.getNullSafe();
			// Note - Can't call this.getBizlet() here as it has no runtime parameter
			Bizlet<T> bizlet = repository.getBizlet(customer, this, runtime);
			BizletMetaData metaDataBizlet = repository.getMetaDataBizlet(customer, this);
			if (bizlet != null) {
				bizlet.setMetaDataBizlet(metaDataBizlet);
			}
			else if (metaDataBizlet != null) {
				bizlet = new Bizlet<>();
				bizlet.setMetaDataBizlet(metaDataBizlet);
			}

			try {
				if (DomainType.constant.equals(domainType)) {
					result = customer.getConstantDomainValues(bizlet,
																getOwningModuleName(),
																getName(),
																attribute);
				}
				else {
					String attributeName = attribute.getName();
					if (DomainType.variant.equals(domainType)) {
						boolean vetoed = customer.interceptBeforeGetVariantDomainValues(attributeName);
						if (! vetoed) {
							if (bizlet != null) {
                                if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info("Entering {}.getVariantDomainValues: {}", bizlet.getClass().getName(), attributeName);
								result = bizlet.getVariantDomainValues(attributeName);
								if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info("Exiting {}.getVariantDomainValues: {}", bizlet.getClass().getName(), result);
							}
							customer.interceptAfterGetVariantDomainValues(attributeName, result);
						}
					}
					else if (DomainType.dynamic.equals(domainType)) {
						boolean vetoed = customer.interceptBeforeGetDynamicDomainValues(attributeName, owningBean);
						if (! vetoed) {
							if (bizlet != null) {
								if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info("Entering {}.getDynamicDomainValues: {}, {}", bizlet.getClass().getName(), attributeName, owningBean);
								result = bizlet.getDynamicDomainValues(attributeName, owningBean);
								if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info("Exiting {}.getDynamicDomainValues: {}", bizlet.getClass().getName(), result);
							}
							customer.interceptAfterGetDynamicDomainValues(attributeName, owningBean, result);
						}
					}
					if (result == null) {
						result = useQuery(customer, attribute);
					}
				}
			}
			catch (Exception e) {
				throw new MetaDataException(e);
			}
		}
		
		if (result == null) {
			result = new ArrayList<>();
		}
		
		return result;
	}

	/**
	 * Resolves domain values from a referenced document query.
	 *
	 * @param customer the customer context used for repository and query resolution.
	 * @param attribute the reference attribute driving the lookup.
	 * @return the resolved query-backed domain values, an empty list for transient targets,
	 *         or {@code null} when the attribute is not query-backed.
	 */
	private @Nullable List<DomainValue> useQuery(@Nonnull Customer customer, @Nonnull Attribute attribute) {
		List<DomainValue> result = null;
		
		if (attribute instanceof Reference reference) {
			Document referencedDocument = getRelatedDocument(customer, attribute.getName());
			// Query only if persistent
			if (referencedDocument.isPersistable()) { // persistent referenced document
				AbstractDocumentQuery referenceQuery = null;
				String queryName = reference.getQueryName();
				if (queryName != null) {
					Module module = BindUtil.getLookupModule(customer, customer.getModule(getOwningModuleName()), this, reference);
					MetaDataQueryDefinition query = module.getNullSafeMetaDataQuery(queryName);
					referenceQuery = (AbstractDocumentQuery) query.constructDocumentQuery(null, null);
					referenceQuery.clearProjections();
					referenceQuery.clearOrderings();
				}
				else {
					referenceQuery = (AbstractDocumentQuery) AbstractPersistence.get().newDocumentQuery(referencedDocument);
				}
				
				referenceQuery.addBoundProjection(Bean.DOCUMENT_ID);
				referenceQuery.addBoundProjection(Bean.BIZ_KEY);
				referenceQuery.addBoundOrdering(Bean.BIZ_KEY);
	
				List<Bean> beans = referenceQuery.projectedResults();
				result = new ArrayList<>(beans.size());
				for (Bean bean : beans) {
					String bizKey = (String) BindUtil.get(bean, Bean.BIZ_KEY);
					if (bizKey == null) {
						bizKey = "<Unknown>";
					}
					result.add(new DomainValue(bean.getBizId(), bizKey));
				}
			}
			else { // transient referenced document
				result = Collections.emptyList();
			}
		}

		return result;
	}
	
	/**
	 * Returns the action names declared for privilege-driven view generation.
	 *
	 * @return the live set of defined action names.
	 */
	@Override
	public @Nonnull Set<String> getDefinedActionNames() {
		return definedActionNames;
	}

	/**
	 * Returns the names of conditions declared on this document.
	 *
	 * @return the live set view of condition names.
	 */
	@Override
	public @Nonnull Set<String> getConditionNames() {
		return conditions.keySet();
	}

	/**
	 * Returns the named condition declared on this document.
	 *
	 * @param conditionName the condition name.
	 * @return the matching condition, or {@code null} if it is not defined.
	 */
	@Override
	public @Nullable Condition getCondition(@Nonnull String conditionName) {
		return conditions.get(conditionName);
	}

	/**
	 * Resolves a named view for this document and UX/UI combination.
	 *
	 * <p>If no explicit create view exists, this falls back to the edit view.
	 *
	 * @param uxui the UX/UI profile.
	 * @param customer the customer context used for repository lookup.
	 * @param name the view name.
	 * @return the resolved view.
	 * @throws MetaDataException if no suitable view exists.
	 */
	@Override
	public @Nonnull View getView(@Nullable String uxui, @Nullable Customer customer, @Nonnull String name) {
		ProvidedRepository repository = ProvidedRepositoryFactory.getNullSafe();
		View view = repository.getView(uxui, customer, this, name);
		// if we want a create view and there isn't one, get the edit view instead
		if ((view == null) && (ViewType.create.toString().equals(name))) {
			view = repository.getView(uxui, customer, this, ViewType.edit.toString());
		}
		
		if (view == null) {
			throw new MetaDataException(DOCUMENT_PREFIX + getName() + " has no view defined for " + name);
		}

		return view;
	}

	/**
	 * Returns the free-form documentation text associated with this document.
	 *
	 * @return the document documentation, or {@code null} if none is defined.
	 */
	@Override
	public @Nullable String getDocumentation() {
		return documentation;
	}

	/**
	 * Sets the free-form documentation text associated with this document.
	 *
	 * <p>Side effects: normalises blank values via {@link UtilImpl#processStringValue(String)}.
	 *
	 * @param documentation the documentation text.
	 */
	public void setDocumentation(@Nullable String documentation) {
		this.documentation = UtilImpl.processStringValue(documentation);
	}
	
	/**
	 * Returns the arbitrary property map declared for this document.
	 *
	 * @return the live property map keyed by property name.
	 */
	@Override
	public @Nonnull Map<String, String> getProperties() {
		return properties;
	}
	
	private static Text bizKeyField = new Text();
	static {
		bizKeyField.setAttributeType(AttributeType.text);
		bizKeyField.setDisplayName("Business Key");
		bizKeyField.setName(Bean.BIZ_KEY);
		bizKeyField.setPersistent(false);
		bizKeyField.setRequired(false);
		bizKeyField.setDescription(null);
		bizKeyField.setDomainType(null);
		bizKeyField.setLength(1024);
	}

	/**
	 * Returns the synthetic business-key attribute exposed by the framework.
	 *
	 * @return the shared business-key attribute metadata.
	 */
	public static @Nonnull Text getBizKeyAttribute() {
		return bizKeyField;
	}
	
	private static org.skyve.impl.metadata.model.document.field.Integer bizOrdinalField = new org.skyve.impl.metadata.model.document.field.Integer();
	static {
		bizOrdinalField.setAttributeType(AttributeType.integer);
		bizOrdinalField.setDisplayName("Order");
		bizOrdinalField.setName(Bean.ORDINAL_NAME);
		bizOrdinalField.setPersistent(true);
		bizOrdinalField.setRequired(false);
		bizOrdinalField.setDescription(null);
		bizOrdinalField.setDomainType(null);
	}

	/**
	 * Returns the synthetic ordinal attribute used for ordered child collections.
	 *
	 * @return the shared ordinal attribute metadata.
	 */
	public static @Nonnull org.skyve.impl.metadata.model.document.field.Integer getBizOrdinalAttribute() {
		return bizOrdinalField;
	}
}
