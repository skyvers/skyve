package org.skyve.impl.persistence.hibernate;

import java.io.File;
import java.sql.Connection;
import java.sql.SQLException;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.Date;
import java.util.Deque;
import java.util.EnumSet;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Map.Entry;
import java.util.Set;
import java.util.TreeMap;
import java.util.TreeSet;
import java.util.function.BiFunction;
import java.util.function.Consumer;
import java.util.function.Function;

import javax.cache.management.CacheStatisticsMXBean;

import org.apache.commons.codec.digest.DigestUtils;
import org.hibernate.Filter;
import org.hibernate.FlushMode;
import org.hibernate.HibernateException;
import org.hibernate.LockMode;
import org.hibernate.MappingException;
import org.hibernate.ScrollMode;
import org.hibernate.ScrollableResults;
import org.hibernate.Session;
import org.hibernate.SessionFactory;
import org.hibernate.StaleObjectStateException;
import org.hibernate.boot.Metadata;
import org.hibernate.boot.MetadataSources;
import org.hibernate.boot.SessionFactoryBuilder;
import org.hibernate.boot.cfgxml.spi.LoadedConfig;
import org.hibernate.boot.registry.StandardServiceRegistry;
import org.hibernate.boot.registry.StandardServiceRegistryBuilder;
import org.hibernate.boot.spi.MetadataImplementor;
import org.hibernate.cache.CacheException;
import org.hibernate.cfg.AvailableSettings;
import org.hibernate.engine.config.spi.ConfigurationService;
import org.hibernate.engine.spi.SessionFactoryImplementor;
import org.hibernate.event.service.spi.EventListenerRegistry;
import org.hibernate.event.spi.EventType;
import org.hibernate.hql.internal.ast.QuerySyntaxException;
import org.hibernate.hql.spi.id.inline.InlineIdsOrClauseBulkIdStrategy;
import org.hibernate.integrator.spi.Integrator;
import org.hibernate.integrator.spi.IntegratorService;
import org.hibernate.internal.SessionImpl;
import org.hibernate.mapping.Column;
import org.hibernate.persister.entity.EntityPersister;
import org.hibernate.query.NativeQuery;
import org.hibernate.query.Query;
import org.hibernate.service.spi.SessionFactoryServiceRegistry;
import org.hibernate.tool.hbm2ddl.SchemaExport;
import org.hibernate.tool.schema.TargetType;
import org.hibernate.tool.schema.internal.ExceptionHandlerLoggedImpl;
import org.hibernate.tool.schema.spi.ExecutionOptions;
import org.hibernate.tool.schema.spi.SchemaManagementTool;
import org.hibernate.tool.schema.spi.ScriptTargetOutput;
import org.hibernate.tool.schema.spi.TargetDescriptor;
import org.hibernate.type.StringType;
import org.hibernate.type.Type;
import org.skyve.EXT;
import org.skyve.content.BeanContent;
import org.skyve.content.TextExtractor;
import org.skyve.dialog.QuestionException;
import org.skyve.domain.Bean;
import org.skyve.domain.ChildBean;
import org.skyve.domain.DynamicBean;
import org.skyve.domain.HierarchicalBean;
import org.skyve.domain.PersistentBean;
import org.skyve.domain.app.AppConstants;
import org.skyve.domain.messages.DomainException;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.NoResultsException;
import org.skyve.domain.messages.OptimisticLockException;
import org.skyve.domain.messages.OptimisticLockException.OperationType;
import org.skyve.domain.messages.ReferentialConstraintViolationException;
import org.skyve.domain.messages.UniqueConstraintViolationException;
import org.skyve.domain.messages.ValidationException;
import org.skyve.domain.types.OptimisticLock;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.dataaccess.sql.ConnectionCustomiserStaticSingleton;
import org.skyve.impl.domain.AbstractPersistentBean;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.customer.ExportedReference;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.metadata.model.document.field.Enumeration;
import org.skyve.impl.metadata.model.document.field.Field;
import org.skyve.impl.metadata.model.document.field.Field.IndexType;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.persistence.RDBMSDynamicPersistence;
import org.skyve.impl.persistence.hibernate.dialect.DDLDelegate;
import org.skyve.impl.persistence.hibernate.dialect.SkyveDialect;
import org.skyve.impl.util.AsyncExecutor;
import org.skyve.impl.util.AsyncExecutor.PendingAction;
import org.skyve.impl.util.CascadeDeleteBeanVisitor;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.ValidationUtil;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.model.Extends;
import org.skyve.metadata.model.Persistent;
import org.skyve.metadata.model.Persistent.ExtensionStrategy;
import org.skyve.metadata.model.document.Association;
import org.skyve.metadata.model.document.Association.AssociationType;
import org.skyve.metadata.model.document.Bizlet;
import org.skyve.metadata.model.document.Bizlet.DomainValue;
import org.skyve.metadata.model.document.Collection;
import org.skyve.metadata.model.document.Collection.CollectionType;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.document.DomainType;
import org.skyve.metadata.model.document.Inverse;
import org.skyve.metadata.model.document.Reference;
import org.skyve.metadata.model.document.Reference.ReferenceType;
import org.skyve.metadata.model.document.Relation;
import org.skyve.metadata.model.document.UniqueConstraint;
import org.skyve.metadata.model.document.UniqueConstraint.DocumentScope;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.Module.DocumentRef;
import org.skyve.metadata.module.query.BizQLDefinition;
import org.skyve.metadata.module.query.MetaDataQueryDefinition;
import org.skyve.metadata.module.query.SQLDefinition;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.user.DocumentPermissionScope;
import org.skyve.metadata.user.User;
import org.skyve.persistence.BizQL;
import org.skyve.persistence.DocumentQuery;
import org.skyve.persistence.DynamicPersistence;
import org.skyve.persistence.Persistence;
import org.skyve.persistence.SQL;
import org.skyve.util.BeanVisitor;
import org.skyve.util.Binder;
import org.skyve.util.Binder.TargetMetaData;
import org.skyve.util.ThrowingRunnable;
import org.skyve.util.Util;
import org.skyve.util.logging.Category;
import org.skyve.util.logging.SkyveLoggerFactory;
import org.slf4j.Logger;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.persistence.EntityManager;
import jakarta.persistence.EntityNotFoundException;
import jakarta.persistence.EntityTransaction;
import jakarta.persistence.RollbackException;

/**
 * Base Hibernate-backed persistence implementation for Skyve.
 * <p>
 * This class wires the Hibernate {@link SessionFactory} and per-instance
 * {@link EntityManager}/{@link Session} pair, configures caching and schema
 * update behavior, and provides shared persistence utilities used by concrete
 * persistence implementations.
 * </p>
 * <p>
 * Key responsibilities include:
 * </p>
 * <ul>
 *   <li>Initializing Hibernate from Skyve configuration and repository metadata.</li>
 *   <li>Registering Skyve event listeners for Bizlet, CMS, and BizKey/BizLock callbacks.</li>
 *   <li>Managing per-instance session lifecycle with manual flush mode.</li>
 *   <li>Providing database dialect discovery and DDL migration hooks.</li>
 *   <li>Delegating content storage operations to subclasses via abstract methods.</li>
 * </ul>
 * <p>
 * Subclasses must implement content handling for binary/text attachments via
 * {@link #removeBeanContent(PersistentBean)}, {@link #putBeanContent(BeanContent)},
 * and {@link #closeContent()}.
 * </p>
 * <p>
 * Threading: thread-confined — do not share instances across threads.
 * </p>
 *
 * @see AbstractPersistence
 * @see Persistence
 * @see DynamicPersistence
 * @see HibernateContentPersistence
 * @see HibernateNoContentPersistence
 */
public abstract class AbstractHibernatePersistence extends AbstractPersistence {
	private static final long serialVersionUID = -1813679859498468849L;

	private static final Logger LOGGER = SkyveLoggerFactory.getLogger(AbstractHibernatePersistence.class);
    private static final Logger QUERY_LOGGER = Category.QUERY.logger();
    private static final Logger BIZLET_LOGGER = Category.BIZLET.logger();

    private static final String DOCUMENT_PREFIX = "Document ";
	private static final String ID_COLUMN_SUFFIX = "_id";
	private static final String INSERT_INTO_SQL = "insert into ";
	private static final String IS_NOT_PERSISTABLE = " is not persistable";
	private static final String AND_SQL = " and ";
	private static final String CONFIG_FALSE = "false";
	private static final String FROM_BEAN = " from bean ";
	private static final String TYPE_COLUMN_SUFFIX = "_type";
	private static final String NONE_FILTER = "NoneFilter";
	private static final String VALUES_SQL = ") values (:";
	private static final String WHERE_SQL = " where ";

	/**
	 * SQL Server's driver-specific SNAPSHOT isolation level.
	 */
	static final int SQL_SERVER_TRANSACTION_SNAPSHOT = Connection.TRANSACTION_READ_COMMITTED + 4094;

	private static final String ISOLATION_UNKNOWN = "Could not read the data store's transaction isolation level, which Skyve needs to be READ COMMITTED: {}";

    /**
     * Shared Hibernate session factory for all persistence instances.
     */
	// static lifecycle is controlled by configure()/shutdown hooks
	// a session factory is thread-safe and is replaced whole, so volatile publishes it safely
	@SuppressWarnings({"resource", "java:S3077"})
	private static volatile SessionFactory sf = null;

	/**
	 * The names of the entities that the session factory has filters of document permission scopes of: those at the top of
	 * each hierarchy, whoever's they are. Never modified: a new list replaces it, just before the session factory, so that
	 * whoever has a session of the new one has the new list.
	 */
	@SuppressWarnings("java:S3077") // the list is never modified and is replaced whole, so volatile publishes it safely
	private static volatile List<String> filteredEntityNames = List.of();
	
	/**
	 * Hibernate metadata assembled from Skyve repository mappings.
	 */
	private static Metadata metadata = null;
	
	/**
	 * Cache of instantiated dialects by Hibernate dialect class name.
	 */
	private static final Map<String, SkyveDialect> DIALECTS = new TreeMap<>();

	static {
		try {
			configure();
		}
		catch (MetaDataException e) {
			throw new IllegalStateException("Cannot initialize persistence", e);
		}
		Factory.initialised = true;
	}

	/**
	 * The shared session factory's lifecycle for a JVM that goes on after using Skyve's persistence, such as a build's:
	 * whether it is built, building it, and closing it without building it again (which
	 * {@link #disposeAllPersistenceInstances()} does). A class of its own, so that asking whether the factory is built
	 * never initialises {@link AbstractHibernatePersistence}, whose initialisation builds it over the data store set then.
	 */
	public static final class Factory {
		/**
		 * Whether {@link AbstractHibernatePersistence} has been initialised, which built the factory; until then its
		 * fields are not read, so that reading them does not initialise it.
		 */
		private static volatile boolean initialised = false;

		/**
		 * Prevents instances.
		 */
		private Factory() {
		}

		/**
		 * Indicates whether the shared session factory is built, without building it.
		 *
		 * @return {@code true} if {@link AbstractHibernatePersistence} has been initialised and its factory is open
		 */
		public static boolean isBuilt() {
			return initialised && (sf != null);
		}

		/**
		 * Builds the shared session factory over the data store set now ({@link UtilImpl#DATA_STORE}), if it is not
		 * built: by initialising {@link AbstractHibernatePersistence} the first time, or after {@link #close()}.
		 *
		 * <p>Side effects: builds Hibernate's metadata from the repository and opens the data store's connections.
		 */
		public static synchronized void build() {
			if (sf == null) {
				configure();
			}
		}

		/**
		 * Closes the shared session factory, if it is built, without building it again, so that nothing of it is left
		 * in the JVM: its connections are closed, and the next persistence made, or {@link #build()}, builds it again
		 * over the data store set then. The persistence bound to a thread should be closed first ({@code commit(true)}).
		 */
		public static synchronized void close() {
			if (initialised) {
				// closed at the end of the block unless there is none
				try (SessionFactory factory = sf) {
					sf = null;
					metadata = null;
				}
			}
		}
	}

	/**
	 * JPA EntityManager for the current persistence instance.
	 */
	@SuppressWarnings("resource") // closed by persistence lifecycle
	private EntityManager em = null;
	
	/**
	 * Hibernate Session unwrapped from the EntityManager.
	 */
	@SuppressWarnings("resource") // closed by persistence lifecycle
	private Session session = null;

	/**
	 * The actions added with {@link #addAfterCommit(ThrowingRunnable)} in the current transaction, in the order added,
	 * or {@code null} when there are none. Handed to {@link AsyncExecutor} by a commit that commits, and dropped by
	 * every other end of the transaction. Transient: a lambda cannot be serialised with a conversation, and a
	 * conversation is cached between requests, after its transaction has ended.
	 */
	private transient List<PendingAction> afterCommitActions = null;

	/**
	 * The document whose scope each entity that has filters has, by entity name, as last found when document permission
	 * scopes were applied, or {@code null} before they have been. Transient, as the user is set on a conversation's
	 * persistence each time it is used.
	 */
	private transient Map<String, ScopedDocument> scopedDocuments = null;

	/**
	 * A document whose scope an entity's filters have.
	 *
	 * @param moduleName The name of the module that owns the document.
	 * @param documentName The document name.
	 */
	private record ScopedDocument(@Nonnull String moduleName, @Nonnull String documentName) {
		// a value
	}
	
	/**
	 * Create a new persistence instance with a manual-flush Hibernate session.
	 */
	@SuppressWarnings("resource") // em/session are closed by close() lifecycle
	protected AbstractHibernatePersistence() {
		// the factory is missing only after Factory.close(): the next persistence builds one over the data store set now
		if (sf == null) {
			Factory.build();
		}
		em = sf.createEntityManager();
		session = em.unwrap(Session.class);
		session.setHibernateFlushMode(FlushMode.MANUAL);
	}

	/**
	 * Remove all content associated with the supplied bean.
	 *
	 * @param bean The bean whose content should be removed.
	 * @throws Exception If the underlying content store fails.
	 */
	protected abstract void removeBeanContent(@Nonnull PersistentBean bean) throws Exception;
	
	/**
	 * Persist or update content for a bean.
	 *
	 * @param content The content to store.
	 * @throws Exception If the underlying content store fails.
	 */
	protected abstract void putBeanContent(@Nonnull BeanContent content) throws Exception;
	
	/**
	 * Close any content-store resources associated with this persistence instance.
	 *
	 * @throws Exception If the underlying content store fails to close.
	 */
	protected abstract void closeContent() throws Exception;
	
	/**
	 * Performs disposeAllPersistenceInstances.
	 */
	@Override
	@SuppressWarnings("unchecked")
	public final void disposeAllPersistenceInstances() {
		// remove this instance - and hopefully the only instance running
		commit(true);

		// the factory is missing only after Factory.close(); either way, it is built again below
		if (sf != null) {
			sf.close();
		}
		sf = null;
		metadata = null;

		if (UtilImpl.SKYVE_PERSISTENCE_CLASS == null) {
			AbstractPersistence.IMPLEMENTATION_CLASS = HibernateContentPersistence.class;
		}
		else {
			try {
				AbstractPersistence.IMPLEMENTATION_CLASS = (Class<? extends AbstractPersistence>) Thread.currentThread().getContextClassLoader().loadClass(UtilImpl.SKYVE_PERSISTENCE_CLASS);
			}
			catch (ClassNotFoundException e) {
				throw new IllegalStateException("Could not find SKYVE_PERSISTENCE_CLASS " + UtilImpl.SKYVE_PERSISTENCE_CLASS, e);
			}
		}

		if (UtilImpl.SKYVE_DYNAMIC_PERSISTENCE_CLASS == null) {
			AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS = RDBMSDynamicPersistence.class;
		}
		else {
			try {
				AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS = (Class<? extends DynamicPersistence>) Thread.currentThread().getContextClassLoader().loadClass(UtilImpl.SKYVE_DYNAMIC_PERSISTENCE_CLASS);
			}
			catch (ClassNotFoundException e) {
				throw new IllegalStateException("Could not find SKYVE_DYNAMIC_PERSISTENCE_CLASS " + UtilImpl.SKYVE_DYNAMIC_PERSISTENCE_CLASS, e);
			}
		}

		configure();
	}

	/**
	 * Configure the shared Hibernate SessionFactory and metadata.
	 */
	@SuppressWarnings({"resource", "java:S3776"}) // Complexity OK
	private static void configure() {
		LoadedConfig config = LoadedConfig.baseline();
		Map<String, String> cfg = config.getConfigurationValues();
		
		String dataSource = UtilImpl.DATA_STORE.getJndiDataSourceName();
		if (dataSource == null) {
			cfg.put(AvailableSettings.DRIVER, UtilImpl.DATA_STORE.getJdbcDriverClassName());
			cfg.put(AvailableSettings.URL, UtilImpl.DATA_STORE.getJdbcUrl());
			String value = UtilImpl.DATA_STORE.getUserName();
			if (value != null) {
				cfg.put(AvailableSettings.USER, value);
			}
			value = UtilImpl.DATA_STORE.getPassword();
			if (value != null) {
				cfg.put(AvailableSettings.PASS, value);
			}
			cfg.put(AvailableSettings.AUTOCOMMIT, CONFIG_FALSE);
		}
		else {
			cfg.put(AvailableSettings.DATASOURCE, dataSource);
		}
		if (ConnectionCustomiserStaticSingleton.get() != null) {
			cfg.put(AvailableSettings.CONNECTION_PROVIDER, (dataSource == null) ?
																CustomisingDriverManagerConnectionProvider.class.getName() :
																CustomisingDatasourceConnectionProvider.class.getName());
		}
		cfg.put(AvailableSettings.DIALECT, UtilImpl.DATA_STORE.getDialectClassName());

		// Query Caching screws up pessimistic locking
		cfg.put(AvailableSettings.USE_QUERY_CACHE, CONFIG_FALSE);

		// turn on second level caching
		cfg.put(AvailableSettings.USE_SECOND_LEVEL_CACHE, "true");
		cfg.put(AvailableSettings.CACHE_REGION_FACTORY, "org.hibernate.cache.jcache.JCacheRegionFactory");
		cfg.put("hibernate.javax.cache.provider", "org.ehcache.jsr107.EhcacheCachingProvider");
		cfg.put("hibernate.javax.cache.missing_cache_strategy", UtilImpl.HIBERNATE_FAIL_ON_MISSING_CACHE ? "fail" : "create");
		
		// Allow more than 1 representation of the same detached entity to be merged,
		// possibly from multiple sessions, multiple caches, or various serializations.
		cfg.put(AvailableSettings.MERGE_ENTITY_COPY_OBSERVER, "allow");
		
		// JDBC parameters
		cfg.put(AvailableSettings.USE_STREAMS_FOR_BINARY, "true");
		cfg.put(AvailableSettings.STATEMENT_BATCH_SIZE, "16");
		cfg.put(AvailableSettings.MAX_FETCH_DEPTH, "3");

		if (UtilImpl.CATALOG != null) {
			cfg.put(AvailableSettings.DEFAULT_CATALOG, UtilImpl.CATALOG);
		}
		if (UtilImpl.SCHEMA != null) {
			cfg.put(AvailableSettings.DEFAULT_SCHEMA, UtilImpl.SCHEMA);
		}

		// Whether to generate dynamic proxies as classes or not (adds to classes loaded and thus Permanent Generation)
		cfg.put(AvailableSettings.USE_REFLECTION_OPTIMIZER, CONFIG_FALSE);

		// Update the database schema on first use
		if (UtilImpl.DDL_SYNC) {
			cfg.put(AvailableSettings.HBM2DDL_AUTO, "update");
		}
		// The default of "grouped" may require hibernate.default_schema and/or hibernate.default_catalog to be provided.
		// Will have more luck with "individually".
		cfg.put(AvailableSettings.HBM2DDL_JDBC_METADATA_EXTRACTOR_STRATEGY, "individually");

		// Keep stats on usage
		cfg.put(AvailableSettings.GENERATE_STATISTICS, CONFIG_FALSE);

		// Log SQL to stdout
		cfg.put(AvailableSettings.SHOW_SQL, Boolean.toString(UtilImpl.SQL_TRACE));
		cfg.put(AvailableSettings.FORMAT_SQL, Boolean.toString(UtilImpl.PRETTY_SQL_OUTPUT));

		// Don't import simple class names as entity names
		cfg.put("auto-import", CONFIG_FALSE);

		// Disable the unsafe inline bulk-id strategy that is vulnerable to CVE-2026-0603, even if configured by the user, and fail fast with a clear error message.
		validateBulkIdStrategyConfiguration(cfg);

		StandardServiceRegistryBuilder ssrb = new StandardServiceRegistryBuilder().configure(config);
		ssrb.addService(IntegratorService.class, new IntegratorService() {
			private static final long serialVersionUID = -1078480021120121931L;

			/**
			 * Add the JPA Integrator and then the skyve event listeners.
			 */
			@Override
			public @Nonnull Iterable<Integrator> getIntegrators() {
				List<Integrator> result = new ArrayList<>(1);
				
				result.add(new Integrator() {
					@Override
					public void integrate(@SuppressWarnings({"hiding", "null"}) @Nonnull Metadata metadata,
											@SuppressWarnings("null") @Nonnull SessionFactoryImplementor sessionFactory,
											@SuppressWarnings("null") @Nonnull SessionFactoryServiceRegistry serviceRegistry) {
						HibernateListener listener = new HibernateListener();
						final EventListenerRegistry eventListenerRegistry = serviceRegistry.getService(EventListenerRegistry.class);

						// For Bizlet callbacks
						eventListenerRegistry.appendListeners(EventType.POST_LOAD, listener);
						eventListenerRegistry.appendListeners(EventType.PRE_DELETE, listener);
						eventListenerRegistry.appendListeners(EventType.POST_DELETE, listener);
						
						// For CMS Update callbacks
						eventListenerRegistry.appendListeners(EventType.POST_UPDATE, listener);
						eventListenerRegistry.appendListeners(EventType.POST_INSERT, listener);

						// For BizLock and BizKey callbacks
						eventListenerRegistry.appendListeners(EventType.PRE_UPDATE, listener);

						// For ordering collection elements when initialised
						eventListenerRegistry.appendListeners(EventType.INIT_COLLECTION, listener);
					}
					
					/**
					 * {@inheritDoc}
					 */
					@Override
					public void disintegrate(@SuppressWarnings("null") @Nonnull SessionFactoryImplementor sessionFactory,
											@SuppressWarnings("null") @Nonnull SessionFactoryServiceRegistry serviceRegistry) {
						// nothing to clean up here
					}
				});
				return result;
			}
		});
		
		// NB try-with-resources fails on standardRegistry here as the standard registry is used
		// as long as the session factory is open.
		StandardServiceRegistry standardRegistry = ssrb.build();
		MetadataSources sources = new MetadataSources(standardRegistry);

		sources.addAnnotatedClass(AbstractPersistentBean.class);
		sources.addAnnotatedClass(UniquenessEntity.class);

		ProvidedRepository repository = ProvidedRepositoryFactory.getNullSafe();
		StringBuilder sb = new StringBuilder(64);

		for (String moduleName : repository.getAllVanillaModuleNames()) {
			// repository.REPOSITORY_DIRECTORY
			sb.setLength(0);
			sb.append(ProvidedRepository.MODULES_NAME).append('/');
			sb.append(moduleName).append('/');
			sb.append(ProvidedRepository.DOMAIN_NAME).append('/');
			sb.append(moduleName).append("_orm.hbm.xml");
			String mappingPath = sb.toString();

			File mappingFile = new File(UtilImpl.getAbsoluteBasePath() + mappingPath);
			if (mappingFile.exists()) {
				sources.addResource(mappingPath);
			}
		}

		// Check for customer overridden ORMs
		for (String customerName : repository.getAllCustomerNames()) {
			sb.setLength(0);
			sb.append(ProvidedRepository.CUSTOMERS_NAMESPACE).append(customerName).append('/');
			sb.append(ProvidedRepository.MODULES_NAME).append("/orm.hbm.xml");
			String ormResourcePath = sb.toString();
			
			File ormFile = new File(UtilImpl.getAbsoluteBasePath() + ormResourcePath);
			if (ormFile.exists()) {
				sources.addResource(ormResourcePath);
			}
		}

		metadata = sources.getMetadataBuilder().build();
		SessionFactoryBuilder sessionFactoryBuilder = metadata.getSessionFactoryBuilder();

		bizKeyLength = ((Column) metadata.getEntityBinding(AppConstants.ADMIN_MODULE_NAME + AppConstants.CONTACT_DOCUMENT_NAME).getProperty(Bean.BIZ_KEY).getValue().getColumnIterator().next()).getLength();
		
		try {
			SessionFactory sessionFactory = sessionFactoryBuilder.build();
			filteredEntityNames = getFilteredEntityNames(sessionFactory);
			sf = sessionFactory;
		}
		catch (CacheException e) {
			throw new IllegalStateException("A cache definition is missing from the json that is referenced in a document - see the hibernate exception below for the cache name in []", e);
		}

		if (UtilImpl.DDL_SYNC) {
			try {
				DDLDelegate.migrate(standardRegistry, metadata, AbstractHibernatePersistence.getDialect(), true);
			}
			catch (Exception e) {
				LOGGER.error("Could not apply skyve extra schema updates", e);
			}
		}

		warnUnlessReadCommitted();
	}

	/**
	 * Returns the names of the entities that a session factory has filters of document permission scopes of.
	 *
	 * @param sessionFactory The session factory.
	 * @return The entity names, in an unmodifiable list.
	 */
	private static @Nonnull List<String> getFilteredEntityNames(@Nonnull SessionFactory sessionFactory) {
		List<String> result = new ArrayList<>();
		for (Object filterName : sessionFactory.getDefinedFilterNames()) {
			String name = (String) filterName;
			if (name.endsWith(NONE_FILTER)) {
				result.add(name.substring(0, name.length() - NONE_FILTER.length()));
			}
		}
		return Collections.unmodifiableList(result);
	}

	/**
	 * Logs a warning at startup when the data store's connections do not use READ COMMITTED.
	 *
	 * <p>Side effects: opens a session on the new session factory and reads one pooled connection's
	 * isolation level; any failure is logged, not thrown, so it never stops start-up.
	 */
	private static void warnUnlessReadCommitted() {
		try (Session session = sf.openSession()) {
			session.doWork(AbstractHibernatePersistence::warnUnlessReadCommitted);
		}
		catch (RuntimeException e) { // never let the check stop the static initialiser
			LOGGER.warn(ISOLATION_UNKNOWN, e.getLocalizedMessage());
		}
	}

	/**
	 * Logs a warning when {@code connection}'s isolation level is not READ COMMITTED.
	 *
	 * <p>Side effects: reads the connection's isolation level; logs the warning, or that the level
	 * could not be read, at WARN.
	 *
	 * @param connection the connection to check
	 * @return the warning logged, or {@code null} at READ COMMITTED or if the level could not be read
	 */
	static @Nullable String warnUnlessReadCommitted(@Nonnull Connection connection) {
		try {
			String result = isolationWarning(connection.getTransactionIsolation());
			if (result != null) {
				LOGGER.warn(result);
			}
			return result;
		}
		catch (SQLException e) {
			LOGGER.warn(ISOLATION_UNKNOWN, e.getLocalizedMessage());
			return null;
		}
	}

	/**
	 * Returns the warning for a connection isolation level other than READ COMMITTED.
	 *
	 * <p>Skyve's unique constraint checks (and so document number generation) wait for a
	 * concurrent transaction's commit and then read committed data; they are correct only at
	 * READ COMMITTED.
	 *
	 * @param isolation a {@link Connection} {@code TRANSACTION_*} level, or SQL Server's SNAPSHOT (4096)
	 * @return the warning naming the level and how to set READ COMMITTED, or {@code null} for READ COMMITTED
	 */
	static @Nullable String isolationWarning(int isolation) {
		if (isolation == Connection.TRANSACTION_READ_COMMITTED) {
			return null;
		}
		String level = switch (isolation) {
			case Connection.TRANSACTION_NONE -> "NONE";
			case Connection.TRANSACTION_READ_UNCOMMITTED -> "READ UNCOMMITTED";
			case Connection.TRANSACTION_REPEATABLE_READ -> "REPEATABLE READ";
			case Connection.TRANSACTION_SERIALIZABLE -> "SERIALIZABLE";
			case SQL_SERVER_TRANSACTION_SNAPSHOT -> "SNAPSHOT";
			default -> "level " + isolation;
		};
		return "The data store's transaction isolation level is " + level + ", not READ COMMITTED. " +
				"At this level Skyve's unique constraints and document numbers are not enforced between concurrent transactions: " +
				"concurrent saves can store duplicate values and take duplicate document numbers. " +
				"Set READ COMMITTED on the datasource, for example <transaction-isolation>TRANSACTION_READ_COMMITTED</transaction-isolation> " +
				"in a WildFly datasource (as skyve-war/config/skyve-mysql-ds.xml does), and do not use SQLServer2016HibernateContentPersistence.";
	}

	/**
	 * Validate the configured Hibernate bulk-id strategy to prevent unsafe inline strategies that are vulnerable to CVE-2026-0603.
	 * @param cfg
	 */
	private static void validateBulkIdStrategyConfiguration(@Nonnull Map<String, String> cfg) {
		String configuredStrategy = cfg.get(AvailableSettings.HQL_BULK_ID_STRATEGY);
		if (configuredStrategy == null) {
			return;
		}

		configuredStrategy = configuredStrategy.trim();
		if (configuredStrategy.isEmpty()) {
			return;
		}

		if (InlineIdsOrClauseBulkIdStrategy.class.getName().equals(configuredStrategy)) {
			LOGGER.error("Attempted configuration of unsafe Hibernate bulk-id strategy '{}' was blocked due to CVE-2026-0603", configuredStrategy);
			throw new IllegalStateException(String.format(
					"Unsafe Hibernate bulk-id strategy '%s' is disabled due to CVE-2026-0603. "
							+ "Use a non-inline strategy (or the dialect default).",
					configuredStrategy));
		}
	}

	/**
	 * Resolve or create a Skyve dialect instance for the specified Hibernate dialect class name.
	 *
	 * @param dialectClassName Fully qualified Hibernate dialect class name.
	 * @return A cached or newly instantiated Skyve dialect.
	 */
	public static @Nonnull SkyveDialect getDialect(@Nonnull String dialectClassName) {
		SkyveDialect dialect = DIALECTS.get(dialectClassName);
		if (dialect == null) {
			synchronized (AbstractHibernatePersistence.class) {
				dialect = DIALECTS.get(dialectClassName);
				if (dialect == null) {
					try {
						Class<?> dialectClass = Thread.currentThread().getContextClassLoader().loadClass(dialectClassName);
						dialect = (SkyveDialect) dialectClass.getDeclaredConstructor().newInstance();
						DIALECTS.put(dialectClassName, dialect);
					}
					catch (Exception e) {
						throw new IllegalStateException(dialectClassName + " cannot be loaded.", e);
					}
				}
			}
		}
		return dialect;
	}	
	
	/**
	 * Resolve the Skyve dialect for the current data store configuration.
	 *
	 * @return The configured Skyve dialect.
	 */
	public static @Nonnull SkyveDialect getDialect() {
		return getDialect(UtilImpl.DATA_STORE.getDialectClassName());
	}
	
	/**
	 * Log second-level cache statistics for a named cache region.
	 *
	 * @param cacheName The cache region name.
	 */
	public static void logSecondLevelCacheStats(@Nonnull String cacheName) {
		CacheStatisticsMXBean bean = EXT.getCaching().getJCacheStatisticsMXBean(cacheName);
		if ((bean != null) && LOGGER.isInfoEnabled()) {
			LOGGER.info("HIBERNATE SHARED CACHE:- {} => {} gets : {} puts : {} hits : {} misses : {} removals : {} evictions",
							cacheName,
							String.valueOf(bean.getCacheGets()),
							String.valueOf(bean.getCachePuts()),
							String.valueOf(bean.getCacheHits()),
							String.valueOf(bean.getCacheMisses()),
							String.valueOf(bean.getCacheRemovals()),
							String.valueOf(bean.getCacheEvictions()));
			}
		
	}
	
	/**
	 * Performs generateDDL.
	 */
	@Override
	@SuppressWarnings("resource")
	public final void generateDDL(@Nullable List<String> dropDDL, @Nullable List<String> createDDL, @Nullable List<String> updateDDL) {
		try {
			if (dropDDL != null) {
				new SchemaExport().perform(SchemaExport.Action.DROP, metadata, new ListScriptTargetOutput(dropDDL));
			}
			if (createDDL != null) {
				new SchemaExport().perform(SchemaExport.Action.CREATE, metadata, new ListScriptTargetOutput(createDDL));
			}
			if (updateDDL != null) {
				// NOTE: In later Hibernate, the old org.hibernate.tool.hbm2ddl.SchemaUpdate path appears to be gone
				// from the published 6.6/7.0 Javadocs, and the supported API is the schema tooling SPI under org.hibernate.tool.schema.
				// That SPI does support in-memory collection, but through SchemaMigrator plus TargetDescriptor and ScriptTargetOutput, not through a convenience SchemaUpdate wrapper.
				MetadataImplementor metadataImplementor = (MetadataImplementor) metadata;
				org.hibernate.service.ServiceRegistry serviceRegistry = metadataImplementor.getMetadataBuildingOptions().getServiceRegistry();
				Map<?, ?> configurationValues = serviceRegistry.getService(ConfigurationService.class).getSettings();

				ExecutionOptions executionOptions = new ExecutionOptions() {
					@Override
					public @Nonnull Map<?, ?> getConfigurationValues() {
						return configurationValues;
					}

					@Override
					public boolean shouldManageNamespaces() {
						return false;
					}

					@Override
					public @Nonnull org.hibernate.tool.schema.spi.ExceptionHandler getExceptionHandler() {
						return ExceptionHandlerLoggedImpl.INSTANCE;
					}
				};

				TargetDescriptor targetDescriptor = new TargetDescriptor() {
					@Override
					public @Nonnull EnumSet<TargetType> getTargetTypes() {
						return EnumSet.of(TargetType.SCRIPT);
					}

					@Override
					public @Nonnull ScriptTargetOutput getScriptTargetOutput() {
						return new ListScriptTargetOutput(updateDDL);
					}
				};

				serviceRegistry.getService(SchemaManagementTool.class)
							.getSchemaMigrator(configurationValues)
							.doMigration(metadata, executionOptions, targetDescriptor);

				updateDDL.addAll(DDLDelegate.migrate(serviceRegistry,
												metadata,
												AbstractHibernatePersistence.getDialect(),
												false));
			}
		}
		catch (Exception e) {
			throw new DomainException("Could not generate DDL", e);
		}
	}

	private static final class ListScriptTargetOutput implements ScriptTargetOutput {
		private final List<String> commands;

		private ListScriptTargetOutput(@Nonnull List<String> commands) {
			this.commands = commands;
		}

		@Override
		public void prepare() {
			// nothing to prepare
		}

		@Override
		public void accept(@Nullable String command) {
			if (command != null) {
				String sql = command.trim();
				if (! sql.isEmpty()) {
					if (sql.endsWith(";")) {
						sql = sql.substring(0, sql.length() - 1);
					}
					commands.add(sql);
				}
			}
		}

		@Override
		public void release() {
			// nothing to release
		}
	}

	/**
	 * Resolve the Hibernate entity name for a document, considering customer overrides.
	 *
	 * @param moduleName The module name.
	 * @param documentName The document name.
	 * @return The Hibernate entity name to use.
	 */
	@Override
	public final @Nonnull String getDocumentEntityName(@Nonnull String moduleName, @Nonnull String documentName) {
		String overriddenEntityName = user.getCustomerName() + moduleName + documentName;

		if (sf.getMetamodel().entity(overriddenEntityName) != null) {
			return overriddenEntityName;
		}

		return moduleName + documentName;
	}
	
	/**
	 * Build the Hibernate collection role name for a document collection.
	 *
	 * @param moduleName The module name.
	 * @param documentName The document name.
	 * @param collectionName The collection name.
	 * @return The Hibernate role name for the collection.
	 */
	private @Nonnull String getCollectionRoleName(@Nonnull String moduleName,
													@Nonnull String documentName,
													@Nonnull String collectionName) {
		return getDocumentEntityName(moduleName, documentName) + '.' + collectionName;
	}

	/**
	 * Normalise and rethrow persistence exceptions as Skyve domain exceptions.
	 * A {@link QuestionException} is rethrown as it is, without being logged.
	 * An expected refusal ({@link #expectedRefusal(Throwable)}) is logged at INFO with the bean's module and document,
	 * the user's name and the refusal's message (never a value of the bean), and its stack trace at DEBUG; anything
	 * else at ERROR with its stack trace.
	 *
	 * @param t The throwable to interpret.
	 * @param operationType The persistence operation being performed.
	 * @param bean The bean involved, if any.
	 */
	@SuppressWarnings("java:S3776") // Complexity OK
	private void treatPersistenceThrowable(@Nonnull Throwable t,
											@Nonnull OperationType operationType,
											@Nullable PersistentBean bean) {
		// A question asked from a Bizlet or interceptor is not an error - let it through as it is
		if (t instanceof QuestionException question) {
			throw question;
		}
		Throwable refusal = expectedRefusal(t);
		if (refusal == null) {
			LOGGER.error(t.getMessage(), t);
		}
		else {
			// an ordinary user mistake, which the user is shown: not a failure of the server; the document and the user
			// say which save it was
			User current = user;
			LOGGER.info("Refused with {} on {} by {}: {}",
							refusal.getClass().getSimpleName(),
							(bean == null) ? "no document" : bean.getBizModule() + '.' + bean.getBizDocument(),
							(current == null) ? "no user" : current.getName(),
							refusal.getMessage());
			LOGGER.debug("The stack trace of the refusal", t);
		}
		if (t instanceof jakarta.persistence.OptimisticLockException) {
			if (bean == null) {
				throw new DomainException(t);
			}
			if (bean.isPersisted()) {
				try {
					session.refresh(bean);
				}
				catch (@SuppressWarnings("unused") Exception e) {
					// Cannot send in an entity name to refresh, so this happens when the object is transient or detached
					// So do nothing, we're about to throw Optimistic Lock anyway
				}
			}
			throw new OptimisticLockException(user, operationType, bean.getBizLock());
		}
		else if (t instanceof StaleObjectStateException) {
			if (bean == null) {
				throw new DomainException(t);
			}
			if (bean.isPersisted()) {
				try {
					session.refresh(bean);
				}
				catch (@SuppressWarnings("unused") Exception e) {
					// Cannot send in an entity name to refresh, so this happens when the object is transient or detached
					// So do nothing, we're about to throw Optimistic Lock anyway
				}
			}
			throw new OptimisticLockException(user, operationType, bean.getBizLock());
		}
		else if (t instanceof EntityNotFoundException) {
			if (bean == null) {
				throw new DomainException(t);
			}
			throw new OptimisticLockException(user, operationType, bean.getBizLock());
		}
		else if (t instanceof DomainException de) {
			throw de;
		}
		else if (t instanceof MetaDataException me) {
			throw me;
		}
		else if (t.getCause() instanceof DomainException de) {
			throw de;
		}
		else if (t.getCause() instanceof MetaDataException me) {
			throw me;
		}
		else {
			if (UtilImpl.DEV_MODE) {
				if (t instanceof QuerySyntaxException) {
					String m = t.getMessage();
					if ((m != null) && m.contains("is not mapped")) {
						throw new DomainException("Entity is not mapped.  Is domain generation required or are there compile errors?", t);
					}
				}
			}
			throw new DomainException(t);
		}
	}

	/**
	 * Returns the refusal that a throwable caught by a save or delete rethrows, when it is an expected one: a
	 * {@link ValidationException} (a Bizlet's, an interceptor's or an action's refusal, or Skyve's validation of the
	 * bean against its document), a {@link UniqueConstraintViolationException} (Skyve's check of a document's unique
	 * constraints before the save) or a {@link ReferentialConstraintViolationException} (a delete that a reference
	 * blocks). These are an ordinary user's mistakes, which the user is shown, not failures of the server. What
	 * {@link #treatPersistenceThrowable} rethrows is the throwable itself when it is a {@link DomainException} or a
	 * {@link MetaDataException}, else its cause, so the refusal is looked for in that one place.
	 *
	 * @param t The throwable caught.
	 * @return The expected refusal, or {@code null} when it is not one.
	 */
	static @Nullable Throwable expectedRefusal(@Nonnull Throwable t) {
		Throwable thrown = ((t instanceof DomainException) || (t instanceof MetaDataException)) ? t : t.getCause();
		return ((thrown instanceof ValidationException) ||
					(thrown instanceof UniqueConstraintViolationException) ||
					(thrown instanceof ReferentialConstraintViolationException)) ?
				thrown :
				null;
	}

	/**
	 * Begin a transaction for both static and dynamic persistence contexts.
	 *
	 * <p>An active transaction is joined, unless it is marked rollback-only. That one is rolled back first,
	 * because joining it would lose all the new work at the next commit. A transaction is marked rollback-only
	 * by {@link #setRollbackOnly()}, or by Hibernate when a statement fails in the database other than with
	 * a timeout, and {@link #rollback()} leaves it open so that a Faces page can still render, and lazy load,
	 * after a failed action. Rolling it back here clears the session, so beans loaded before this call are detached.
	 */
	@Override
	public final void begin() {
		try {
			EntityTransaction et = em.getTransaction();
			if (et.isActive() && et.getRollbackOnly()) {
				rollbackRollbackOnly(et);
			}
			if (! et.isActive()) {
				// FROM THE HIBERNATE_REFERENCE DOCS Page 190
	            // Earlier versions of Hibernate required explicit disconnection and reconnection of a Session. 
	            // These methods are deprecated, as beginning and ending a transaction has the same effect.
				et.begin();
				customiseConnection();
			}
		}
		finally {
			if (dynamicPersistence != null) {
				dynamicPersistence.begin();
			}
		}
	}

	/**
	 * Roll back a transaction marked rollback-only, as {@link #commit(boolean, boolean)} does,
	 * and forget the unique constraint checks made in it, since their hashes were rolled back too,
	 * and the actions added to run after it commits.
	 */
	private void rollbackRollbackOnly(@Nonnull EntityTransaction et) {
		afterCommitActions = null;
		try {
			et.rollback();
		}
		finally {
			try {
				if (dynamicPersistence != null) {
					dynamicPersistence.rollback();
				}
			}
			finally {
				try {
					uniqueBeansChecked.clear();
				}
				finally {
					uniqueHashes.clear();
				}
			}
		}
	}

	/**
	 * Set the current user and refresh document permission scopes.
	 *
	 * @param user The current user.
	 */
	@Override
	public void setUser(@Nonnull User user) {
		super.setUser(user);
		resetDocumentPermissionScopes();
		if ((em != null) && em.getTransaction().isActive()) {
			customiseConnection();
		}
	}

	/**
	 * Customises the connection of the active transaction for this persistence's user, with the
	 * {@code factories.connectionCustomiserClass} implementation if there is one.
	 * Called when a transaction begins and when the user is set during one, because a persistence often
	 * begins its transaction before its user is known.
	 */
	@SuppressWarnings("resource") // this method doesn't own this connection
	private void customiseConnection() {
		if (ConnectionCustomiserStaticSingleton.get() != null) {
			ConnectionCustomiserStaticSingleton.customise(getConnection(), getUser(), UtilImpl.DATA_STORE);
		}
	}

	/**
	 * Execute work with an overridden document permission scope and return a result.
	 *
	 * @param scope The scope to apply for the duration of the call.
	 * @param function The work to execute.
	 * @param <R> The return type.
	 * @return The value returned by the function.
	 */
	@Override
	public <R> R withDocumentPermissionScopes(@Nonnull DocumentPermissionScope scope, @Nonnull Function<Persistence, R> function) {
		try {
			setDocumentPermissionScopes(scope);
			return function.apply(this);
		}
		finally {
			resetDocumentPermissionScopes();
		}
	}

	/**
	 * Execute work with an overridden document permission scope.
	 *
	 * @param scope The scope to apply for the duration of the call.
	 * @param consumer The work to execute.
	 */
	@Override
	public void withDocumentPermissionScopes(@Nonnull DocumentPermissionScope scope, @Nonnull Consumer<Persistence> consumer) {
		try {
			setDocumentPermissionScopes(scope);
			consumer.accept(this);
		}
		finally {
			resetDocumentPermissionScopes();
		}
	}
	
	/**
	 * Apply Hibernate filters for all documents for the supplied scope.
	 *
	 * @param scope The document permission scope.
	 */
	private void setDocumentPermissionScopes(@Nonnull DocumentPermissionScope scope) {
		applyDocumentPermissionScopes((moduleName, documentName) -> scope);
	}
	
	/**
	 * Reset Hibernate filters to each document's default permission scope.
	 */
	private void resetDocumentPermissionScopes() {
		applyDocumentPermissionScopes(user::getScope);
	}

	/**
	 * Apply Hibernate filters to every entity that has them.
	 * The metadata says only which documents there are: those that the customer's version of each module that it has
	 * declares, whether or not there is a vanilla module of the name, and those that each vanilla module does, as an entity
	 * stays mapped when the customer's version leaves its document out. The mapping says which of their entities have
	 * filters, whatever either version makes of a document or of the one it extends. The user's menus play no part.
	 * Every entity that this does not get to, whoever's it is, is left with no rows in any scope, super users' included:
	 * another customer's, one whose document nothing declares any more, the vanilla entity of a document that the customer
	 * has its own of and, when this throws, the rest.
	 *
	 * <p>Complexity: O(d + e) in the numbers of documents declared and of entities with filters.
	 *
	 * @param scopeOf Answers the scope to apply to a document of a module.
	 */
	private void applyDocumentPermissionScopes(@Nonnull BiFunction<String, String, DocumentPermissionScope> scopeOf) {
		Map<String, ScopedDocument> documents = new HashMap<>();
		scopedDocuments = documents;

		try {
			ProvidedRepository repository = ProvidedRepositoryFactory.getNullSafe();
			Customer customer = user.getCustomer();
			List<String> vanillaModuleNames = repository.getAllVanillaModuleNames();
			Set<String> moduleNames = new LinkedHashSet<>(vanillaModuleNames);
			Set<String> customerModuleNames = ((CustomerImpl) customer).getModuleEntries().keySet();
			moduleNames.addAll(customerModuleNames);

			for (String moduleName : moduleNames) {
				boolean vanilla = vanillaModuleNames.contains(moduleName);
				Set<String> documentNames = new HashSet<>();
				Module customerModule = customerModuleNames.contains(moduleName) ? repository.getModule(customer, moduleName) : null;
				if (customerModule != null) {
					applyFilters(customer, customerModule, moduleName, vanilla, documentNames, documents, scopeOf);
				}

				Module vanillaModule = vanilla ? repository.getModule(null, moduleName) : null;
				if (vanillaModule != null) {
					applyFilters(null, vanillaModule, moduleName, vanilla, documentNames, documents, scopeOf);
				}
			}
		}
		finally {
			for (String entityName : filteredEntityNames) {
				if (! documents.containsKey(entityName)) {
					applyFilters(entityName, DocumentPermissionScope.none);
				}
			}
		}
	}

	/**
	 * Apply Hibernate filters to the documents that a version of a module declares, except those already done.
	 *
	 * @param customer The customer whose version of the module it is, or <code>null</code> for the vanilla module.
	 * @param module The module.
	 * @param moduleName The module name.
	 * @param vanilla Whether there is a vanilla module of the name.
	 * @param documentNames The names of the documents done, to which those done here are added.
	 * @param documents The documents whose scopes were applied, by entity name, to which those applied here are added.
	 * @param scopeOf Answers the scope to apply to a document of a module.
	 */
	private void applyFilters(@Nullable Customer customer,
								@Nonnull Module module,
								@Nonnull String moduleName,
								boolean vanilla,
								@Nonnull Set<String> documentNames,
								@Nonnull Map<String, ScopedDocument> documents,
								@Nonnull BiFunction<String, String, DocumentPermissionScope> scopeOf) {
		for (Entry<String, DocumentRef> ref : module.getDocumentRefs().entrySet()) {
			String documentName = ref.getKey();
			if (moduleName.equals(ref.getValue().getOwningModuleName()) && // document belongs to this module
					documentNames.add(documentName)) {
				String entityName = getDocumentEntityName(moduleName, documentName);
				if (isMapped(entityName) ?
						entityName.equals(getRootEntityName(entityName)) : // an ORM sub-class has the filters of the top of its hierarchy
						(vanilla && shouldBeMapped(customer, module, documentName))) { // so that applying them reports that it is not
					applyFilters(entityName, scopeOf.apply(moduleName, documentName));
					documents.put(entityName, new ScopedDocument(moduleName, documentName));
				}
			}
		}
	}

	/**
	 * Determines whether the metadata says that a document has an entity with filters. The domain generator maps every
	 * such document of a vanilla module, but not always one of a module that only a customer has.
	 *
	 * @param customer The customer whose version of the module it is, or <code>null</code> for the vanilla module.
	 * @param module The module.
	 * @param documentName The name of a document that belongs to the module.
	 * @return <code>true</code> if it should be mapped.
	 */
	private static boolean shouldBeMapped(@Nullable Customer customer, @Nonnull Module module, @Nonnull String documentName) {
		Document document = module.getDocument(customer, documentName);
		return (! document.isDynamic()) &&
				document.isPersistable() &&
				(ProvidedRepositoryFactory.getNullSafe().findNearestPersistentSingleOrJoinedSuperDocument(customer, module, document) == null);
	}

	/**
	 * Determines whether an entity is mapped.
	 *
	 * @param entityName The entity name.
	 * @return <code>true</code> if it is.
	 */
	private static boolean isMapped(@Nonnull String entityName) {
		return ((SessionFactoryImplementor) sf).getMetamodel().entityPersisters().containsKey(entityName);
	}

	/**
	 * Returns the name of the entity at the top of an entity's hierarchy, which has the filters of them all.
	 *
	 * @param entityName The entity name.
	 * @return The name of the entity at the top, which is this one's when it is at the top, or is not mapped.
	 */
	private static @Nonnull String getRootEntityName(@Nonnull String entityName) {
		EntityPersister persister = ((SessionFactoryImplementor) sf).getMetamodel().entityPersisters().get(entityName);
		return (persister == null) ? entityName : persister.getEntityMetamodel().getRootName();
	}

	/**
	 * Configure Hibernate filters for a specific document and scope.
	 * The filters of an ORM sub-class are those of the entity at the top of its hierarchy.
	 *
	 * @param document The document to apply filters to.
	 * @param scope The permission scope.
	 */
	private void setFilters(@Nonnull Document document, @Nonnull DocumentPermissionScope scope) {
		applyFilters(getRootEntityName(getDocumentEntityName(document.getOwningModuleName(), document.getName())), scope);
	}

	/**
	 * Enable the Hibernate filters of an entity that a scope needs, and disable its others.
	 *
	 * @param entityName The name of the entity that has the filters, so not of an ORM sub-class.
	 * @param scope The permission scope.
	 */
	@SuppressWarnings("java:S3776") // Complexity OK
	private void applyFilters(@Nonnull String entityName, @Nonnull DocumentPermissionScope scope) {
		String userDataGroupId = user.getDataGroupId();
		
		// Catch HibernateException here which may mean that gen domain needs to be run.
		try {
			String noneFilterName = new StringBuilder(32).append(entityName).append(NONE_FILTER).toString();
			String customerFilterName = new StringBuilder(32).append(entityName).append("CustomerFilter").toString();
			String dataGroupIdFilterName = new StringBuilder(32).append(entityName).append("DataGroupIdFilter").toString();
			String userIdFilterName = new StringBuilder(32).append(entityName).append("UserIdFilter").toString();
			session.disableFilter(noneFilterName);
			session.disableFilter(customerFilterName);
			session.disableFilter(dataGroupIdFilterName);
			session.disableFilter(userIdFilterName);
			
			if (DocumentPermissionScope.none.equals(scope)) {
				session.enableFilter(noneFilterName);
			}
			// Only apply the customer filter if we are in multi-tenant mode
			if (UtilImpl.CUSTOMER == null) {
				if (DocumentPermissionScope.customer.equals(scope) ||
						DocumentPermissionScope.dataGroup.equals(scope) ||
						DocumentPermissionScope.user.equals(scope)) {
					Filter filter = session.enableFilter(customerFilterName);
					filter.setParameter("customerParam", user.getCustomer().getName());
				}
			}
			if ((userDataGroupId != null) && 
					(DocumentPermissionScope.dataGroup.equals(scope) ||
						DocumentPermissionScope.user.equals(scope))) {
				Filter filter = session.enableFilter(dataGroupIdFilterName);
				filter.setParameter("dataGroupIdParam", userDataGroupId);
			}
			if (DocumentPermissionScope.user.equals(scope)) {
				Filter filter = session.enableFilter(userIdFilterName);
				filter.setParameter("userIdParam", user.getId());
			}
		}
		catch (HibernateException e) {
			if (UtilImpl.DEV_MODE) {
				throw new DomainException("Unable to set hibernate filters - Is domain generation required or are there compile errors?", e);
			}
			throw e;
		}
	}
	
	/**
	 * Reset the filters that {@link #setFilters(Document, DocumentPermissionScope)} set for the document to the user's own
	 * scope, as they are once the user is set. That of an ORM sub-class is the scope of the document at the top of its
	 * hierarchy, whose filters they are, and not its own. No rows can be read when no document is known to have them.
	 *
	 * @param document The document whose scope should be restored.
	 */
	private void resetFilters(@Nonnull Document document) {
		String entityName = getRootEntityName(getDocumentEntityName(document.getOwningModuleName(), document.getName()));
		ScopedDocument scoped = (scopedDocuments == null) ? null : scopedDocuments.get(entityName);
		applyFilters(entityName,
						(scoped == null) ? DocumentPermissionScope.none : user.getScope(scoped.moduleName(), scoped.documentName()));
	}
	
	/**
	 * Mark the current transaction for rollback.
	 */
	@Override
	public final void setRollbackOnly() {
		if (em != null) {
			EntityTransaction et = em.getTransaction();
			if ((et != null) && et.isActive()) {
				et.setRollbackOnly();
			}
		}
	}

	/**
	 * {@inheritDoc}
	 * <p>
	 * Side effects: holds the action and this persistence's user until the transaction ends. Complexity: O(1).
	 */
	@Override
	public final void addAfterCommit(@Nonnull ThrowingRunnable action) {
		addAfterCommit("addAfterCommit", action, true);
	}

	/**
	 * Adds an action as {@link #addAfterCommit(ThrowingRunnable)} does, but one that runs with its persistence bound
	 * and no transaction begun, so it holds no database connection while it runs. For Skyve's after-commit mail,
	 * whose send writes nothing through the thread's persistence (the mail log saves in a persistence of its own), and
	 * the cockpit's after-commit push of {@code inboxChanged}, which writes nothing at all.
	 *
	 * @param action	The work to do after the commit.
	 * @throws IllegalStateException	when this persistence has no user, which the action runs as.
	 */
	public final void addAfterCommitWithoutTransaction(@Nonnull ThrowingRunnable action) {
		addAfterCommit("addAfterCommitWithoutTransaction", action, false);
	}

	private void addAfterCommit(@Nonnull String method, @Nonnull ThrowingRunnable action, boolean transaction) {
		User actionUser = user;
		if (actionUser == null) {
			throw new IllegalStateException(noUserMessage(method));
		}
		List<PendingAction> actions = afterCommitActions;
		if (actions == null) {
			actions = new ArrayList<>();
			afterCommitActions = actions;
		}
		actions.add(new PendingAction(action, actionUser, transaction));
	}
	
	// This code is called in exception blocks all over the place.
	// So we have to ensure its robust as all fuck
	/**
	 * Roll back the current transaction and clear unique-constraint tracking state.
	 * Drops the actions added with {@link #addAfterCommit(ThrowingRunnable)}, also when a rollback-only transaction
	 * is left open, as that one cannot commit.
	 */
	@Override
	public final void rollback() {
		afterCommitActions = null;
		boolean rollbackOnly = false;
		try {
			if (em != null) {
				EntityTransaction et = em.getTransaction();
				if ((et != null) && et.isActive()) {
					rollbackOnly = et.getRollbackOnly();
					if (! rollbackOnly) {
						// FROM THE HIBERNATE_REFERENCE DOCS Page 190
		                // Earlier versions of Hibernate required explicit disconnection and reconnection of a Session. 
		                // These methods are deprecated, as beginning and ending a transaction has the same effect.
						et.rollback();
					}
				}
			}
		}
		finally {
			try {
				if ((! rollbackOnly) && (dynamicPersistence != null)) {
					dynamicPersistence.rollback();
				}
			}
			finally {
				try {
					uniqueBeansChecked.clear();
				}
				finally {
					uniqueHashes.clear();
				}
			}				
		}
	}

	// This code is called in finally blocks all over the place, so it has to be robust.
	// See the comment at the rollback-only branch of commit(boolean, boolean) for why a rollback-only commit does not throw.
	/**
	 * Commit the current transaction and close resources if requested.
	 * A transaction that is rollback-only, because a statement failed and the code that caught the exception carried on,
	 * is rolled back and not committed, and all of its work is lost.
	 * That is logged as a warning, but the call still returns normally.
	 * See {@link #commit(boolean, boolean)}.
	 *
	 * @param close Whether to close this persistence instance after commit.
	 */
	@Override
	public final void commit(boolean close) {
		commit(close, true);
	}
	
	// this variant is used by BackupUtil.executeScript() where the ADM_Uniqueness table 
	// may not exist after a script - eg drop script
	/**
	 * Commit the current transaction, optionally removing temporary unique hashes.
	 * <p>
	 * A transaction that is rollback-only, because a statement failed in the database (or {@link #setRollbackOnly()}
	 * was called) and the code that caught the exception carried on, is rolled back and not committed.
	 * All of its work is lost, including work that ran before the failure.
	 * This is logged as a warning ("Commit discarded"), naming the user and customer, but the call still returns normally.
	 * Enable DEBUG for this class's logger to log the stack of the commit call as well, to find the code that swallowed the exception.
	 * A transaction that cannot be committed and is rolled back by the persistence provider is treated and logged the same way.
	 * <p>
	 * The actions added with {@link #addAfterCommit(ThrowingRunnable)} are handed to {@link AsyncExecutor} only when
	 * the transaction and the dynamic persistence have committed, after the unique hashes are cleared and before
	 * this persistence is closed. Otherwise (a rollback-only transaction, a failure, no active transaction) they are
	 * dropped. When the executor runs them on this thread, this thread's persistence is bound again afterwards.
	 *
	 * @param close Whether to close this persistence instance after commit.
	 * @param removeUniqueHashes Whether to remove temporary unique hashes before commit.
	 */
	@SuppressWarnings("java:S3776") // Complexity OK
	public final void commit(boolean close, boolean removeUniqueHashes) {
		boolean rollbackOnly = false;
		// set only once et.commit() has returned, so the after-commit actions never run for work that was rolled back
		boolean committed = false;
		List<PendingAction> afterCommit = null;
		try {
			if (em != null) { // can be null after a relogin
				EntityTransaction et = em.getTransaction();
				if ((et != null) && et.isActive()) {
					rollbackOnly = et.getRollbackOnly();
					if (rollbackOnly) {
						// =====================================================================================
						// A ROLLBACK-ONLY COMMIT IS DISCARDED WITH A WARNING, NOT AN EXCEPTION. THIS IS DELIBERATE.
						// Decided by Mike Sands, November 2026. It is a decision, not an outstanding task, and does not need raising again.
						//
						// When: a transaction becomes rollback-only only after a statement fails in the database
						// (a constraint violation, bad SQL and so on). Hibernate marks the transaction then.
						//
						// The normal path: the exception carries on to the web layer or the job runner, which
						// rolls back and reports it. Nothing is hidden there.
						//
						// The silent case: code that catches the exception and carries on ("try to save, catch,
						// continue"). Then this commit rolls back and returns normally. All of the transaction's
						// work is lost, including work done before the failure, and the caller sees success.
						//
						// Why commit() does not throw here: it is called from finally blocks all over Skyve, and
						// from code that has already handled its error. Throwing would turn each of those
						// cleanups into a new failure, and would change behaviour for every application.
						// So commit() keeps returning normally and logs a warning.
						//
						// The warning: search the logs for "Commit discarded". Turn on DEBUG for this class's
						// logger to get the stack of the code that swallowed the exception.
						//
						// The rule for application and framework code: do not catch a persistence exception and
						// carry on in the same transaction. Rethrow it, or roll back and begin again.
						// =====================================================================================
						LOGGER.warn("Commit discarded: the transaction was rollback-only, so all of its work was rolled back. Code that catches a persistence exception and carries on loses the whole transaction. User {}, customer {}.",
										(user == null) ? null : user.getName(),
										(user == null) ? null : user.getCustomerName());
						if (LOGGER.isDebugEnabled()) {
							LOGGER.debug("Commit discarded here", new Throwable());
						}
		                // FROM THE HIBERNATE_REFERENCE DOCS Page 190
		                // Earlier versions of Hibernate required explicit disconnection and reconnection of a Session. 
		                // These methods are deprecated, as beginning and ending a transaction has the same effect.
						et.rollback();
					}
					else {
						// Remove all inserted unique hashes if we were told to (can only do if we have an em)
						// If we cannot, rollback, and continue closing resources
						if (removeUniqueHashes) {
							try {
								final Persistent persistent = new Persistent();
								persistent.setName(UniquenessEntity.TABLE_NAME);
								final String persistentIdentifier = persistent.getPersistentIdentifier();
								for (String hash : uniqueHashes) {
									StringBuilder query = new StringBuilder(64);
									query.append("delete from ").append(persistentIdentifier).append(WHERE_SQL);
									query.append(UniquenessEntity.HASH_COLUMN_NAME).append(" = :").append(UniquenessEntity.HASH_COLUMN_NAME);
									newSQL(query.toString()).putParameter(UniquenessEntity.HASH_COLUMN_NAME, hash, false).execute();
								}
							}
							// Note if we can't remove the hashes here that could screw every subsequent
							// persistence operation on the server if we were to commit, so rollback and chuck.
							catch (Exception e) {
								// Set this for dynamic persistence treatment below
								rollbackOnly = true;

								LOGGER.error("Cannot remove unique hashes (stack trace underneath) - attempting a rollback....", e);

								// try rollback
								et.rollback();
								// keep throwing
								throw e;
							}
						}

						// Commit only if no error above
						// FROM THE HIBERNATE_REFERENCE DOCS Page 190
						// Earlier versions of Hibernate required explicit disconnection and reconnection of a Session. 
						// These methods are deprecated, as beginning and ending a transaction has the same effect.
						et.commit();
						committed = true;
					}
				}
			}
		}
		catch (RollbackException e) {
			LOGGER.warn("Commit discarded: the transaction was rolled back instead of committed, so all of its work was lost - {}", e.getLocalizedMessage());
			if (LOGGER.isDebugEnabled()) {
				LOGGER.debug("Commit discarded here", e);
			}
		}
		finally {
			try {
				if (dynamicPersistence != null) {
					if (rollbackOnly) {
						dynamicPersistence.rollback();
					}
					else {
						dynamicPersistence.commit();
					}
				}
				if (committed) {
					afterCommit = afterCommitActions;
				}
			}
			finally {
				List<PendingAction> dropped = afterCommitActions;
				if (committed && (afterCommit == null) && (dropped != null)) {
					LOGGER.warn("{} after-commit actions were dropped, as the dynamic persistence failed to commit after the transaction had committed. User {}, customer {}.",
									Integer.valueOf(dropped.size()),
									(user == null) ? null : user.getName(),
									(user == null) ? null : user.getCustomerName());
				}
				afterCommitActions = null;
				try {
					closeContent();
				}
				catch (Exception e) {
					LOGGER.warn("Cannot commit content manager - {}", e.getLocalizedMessage(), e);
				}
				finally {
					try {
						try {
							uniqueBeansChecked.clear();
						}
						finally {
							uniqueHashes.clear();
						}
					}
					finally {
						try {
							if (afterCommit != null) {
								AsyncExecutor.submit(afterCommit);
							}
						}
						finally {
							if (close) {
								try {
									close();
								}
								finally {
									threadLocalPersistence.remove();
								}
							}
						}
					}
				}
			}
		}
	}

	/**
	 * Close the underlying EntityManager, Session, and dynamic persistence resources.
	 * Drops the actions added with {@link #addAfterCommit(ThrowingRunnable)} whose transaction has neither committed
	 * nor rolled back, with a warning, as they would otherwise be lost without trace.
	 */
	public void close() {
		List<PendingAction> dropped = afterCommitActions;
		if (dropped != null) {
			afterCommitActions = null;
			LOGGER.warn("{} after-commit actions were dropped, as this persistence was closed before its transaction committed. User {}, customer {}.",
							Integer.valueOf(dropped.size()),
							(user == null) ? null : user.getName(),
							(user == null) ? null : user.getCustomerName());
		}
		try {
			if (em != null) { // can be null after a relogin
				em.close();
			}
			em = null;
			session = null;
		}
		finally {
			if (dynamicPersistence != null) {
				dynamicPersistence.close();
			}
		}
	}
	
	/**
	 * Evict all first-level cached entities and delegate to dynamic persistence.
	 */
	@Override
	public void evictAllCached() {
		session.clear();
		dynamicPersistence.evictAllCached();
	}

	/**
	 * Evict a bean from the first-level cache, delegating to dynamic persistence when required.
	 *
	 * @param bean The bean to evict.
	 */
	@Override
	public void evictCached(@Nonnull Bean bean) {
		if (bean instanceof DynamicBean) {
			dynamicPersistence.evictCached(bean);
		}
		else if (cached(bean)) {
			session.evict(bean);
		}
	}
	
	/**
	 * Determine if a bean is present in the first-level cache.
	 *
	 * @param bean The bean to check.
	 * @return True if cached in the session or dynamic persistence.
	 */
	@Override
	public boolean cached(@Nonnull Bean bean) {
		if (bean instanceof DynamicBean) {
			return dynamicPersistence.cached(bean);
		}
		return session.contains(getDocumentEntityName(bean.getBizModule(), bean.getBizDocument()), bean);
	}
	
	/**
	 * Check if a collection is present in the shared (second-level) cache.
	 *
	 * @param moduleName The module name.
	 * @param documentName The document name.
	 * @param collectionName The collection name.
	 * @param ownerBizId The owner bean id.
	 * @return True if cached.
	 */
	@Override
	public boolean sharedCacheCollection(@Nonnull String moduleName, @Nonnull String documentName, @Nonnull String collectionName, @Nonnull String ownerBizId) {
		String role = getCollectionRoleName(moduleName, documentName, collectionName);
		return sf.getCache().containsCollection(role, ownerBizId);
	}
	
	/**
	 * Check if a collection is present in the shared (second-level) cache.
	 *
	 * @param owner The owning bean.
	 * @param collectionName The collection name.
	 * @return True if cached.
	 */
	@Override
	public boolean sharedCacheCollection(@Nonnull Bean owner, @Nonnull String collectionName) {
		return sharedCacheCollection(owner.getBizModule(), owner.getBizDocument(), collectionName, owner.getBizId());
	}
	
	/**
	 * Check if an entity is present in the shared (second-level) cache.
	 *
	 * @param moduleName The module name.
	 * @param documentName The document name.
	 * @param bizId The bean id.
	 * @return True if cached.
	 */
	@Override
	public boolean sharedCacheBean(@Nonnull String moduleName, @Nonnull String documentName, @Nonnull String bizId) {
		return sf.getCache().containsEntity(getDocumentEntityName(moduleName, documentName), bizId);
	}

	/**
	 * Check if an entity is present in the shared (second-level) cache.
	 *
	 * @param bean The bean to check.
	 * @return True if cached.
	 */
	@Override
	public boolean sharedCacheBean(@Nonnull Bean bean) {
		return sharedCacheBean(bean.getBizModule(), bean.getBizDocument(), bean.getBizId());
	}
	
	/**
	 * Evict all shared (second-level) cache regions.
	 */
	@Override
	public void evictAllSharedCache() {
		sf.getCache().evictAllRegions();
	}
	
	/**
	 * Evict all shared cache collection data.
	 */
	@Override
	public void evictSharedCacheCollections() {
		sf.getCache().evictCollectionData();
	}
	
	/**
	 * Evict shared cache collection data for a specific collection.
	 *
	 * @param moduleName The module name.
	 * @param documentName The document name.
	 * @param collectionName The collection name.
	 */
	@Override
	public void evictSharedCacheCollections(@Nonnull String moduleName, @Nonnull String documentName, @Nonnull String collectionName) {
		String role = getCollectionRoleName(moduleName, documentName, collectionName);
		sf.getCache().evictCollectionData(role);
	}
	
	/**
	 * Evict shared cache data for a specific collection owner.
	 *
	 * @param moduleName The module name.
	 * @param documentName The document name.
	 * @param collectionName The collection name.
	 * @param ownerBizId The owner bean id.
	 */
	@Override
	public void evictSharedCacheCollection(@Nonnull String moduleName, @Nonnull String documentName, @Nonnull String collectionName, @Nonnull String ownerBizId) {
		String role = getCollectionRoleName(moduleName, documentName, collectionName);
		sf.getCache().evictCollectionData(role, ownerBizId);
	}
	
	/**
	 * Evict shared cache data for a specific collection owner.
	 *
	 * @param owner The owner bean.
	 * @param collectionName The collection name.
	 */
	@Override
	public void evictSharedCacheCollection(@Nonnull Bean owner, @Nonnull String collectionName) {
		evictSharedCacheCollection(owner.getBizModule(), owner.getBizDocument(), collectionName, owner.getBizId());
	}
	
	/**
	 * Evict all shared cache entity data.
	 */
	@Override
	public void evictSharedCacheBeans() {
		sf.getCache().evictEntityData();
	}
	
	/**
	 * Evict shared cache entity data for a document.
	 *
	 * @param moduleName The module name.
	 * @param documentName The document name.
	 */
	@Override
	public void evictSharedCacheBeans(@Nonnull String moduleName, @Nonnull String documentName) {
		sf.getCache().evictEntityData(getDocumentEntityName(moduleName, documentName));
	}
	
	/**
	 * Evict shared cache entity data for a specific bean id.
	 *
	 * @param moduleName The module name.
	 * @param documentName The document name.
	 * @param bizId The bean id.
	 */
	@Override
	public void evictSharedCachedBean(@Nonnull String moduleName, @Nonnull String documentName, @Nonnull String bizId) {
		sf.getCache().evictEntityData(getDocumentEntityName(moduleName, documentName), bizId);
	}
	
	/**
	 * Evict shared cache entity data for a bean.
	 *
	 * @param bean The bean to evict.
	 */
	@Override
	public void evictSharedCachedBean(@Nonnull Bean bean) {
		evictSharedCachedBean(bean.getBizModule(), bean.getBizDocument(), bean.getBizId());
	}

	/**
	 * The refresh method is not on the Persistence interface as Hibernate can
	 * call et.setRollbackOnly() when exceptions are thrown by session.refresh().
	 * Use this with caution - if et.setRollbackOnly() is called there is no way to undo it
	 * and any calls to Persistence.commit() will just not work.
	 * @param bean
	 */
	public void refresh(@Nonnull Bean bean) {
		if (bean.isPersisted()) {
			try {
				session.refresh(bean);
			}
			catch (MappingException | IllegalArgumentException e) {
				// Cannot send in an entity name to refresh, so this happens when the object is transient or detached
				// So do nothing, we're about to throw Optimistic Lock anyway
				throw new DomainException("Bean " + bean.toString() + " is transient or detached", e);
			}
		}
	}

	/**
	 * Flush pending changes to the database.
	 */
	@Override
	public void flush() {
		em.flush();
	}
	
	/**
	 * Populate implicit mandatory fields for a bean graph prior to merge.
	 *
	 * @param document The root document metadata.
	 * @param beanToSave The root bean being saved.
	 * @param beansToMerge Optional map of static beans reachable via dynamic relations.
	 */
	@SuppressWarnings("java:S3776") // Complexity OK
	private void setMandatories(@Nonnull Document document,
									final @Nonnull PersistentBean beanToSave,
									@Nullable Map<PersistentBean, PersistentBean> beansToMerge) {
		final Customer customer = user.getCustomer();

		new BeanVisitor(true, false) {
			@Override
			@SuppressWarnings("synthetic-access")
			protected boolean accept(@Nonnull String binding,
										@SuppressWarnings("hiding") @Nonnull Document document,
										@Nullable Document owningDocument,
										@Nullable Relation owningRelation,
										@Nonnull Bean bean) 
			throws Exception {
				// Process an inverse if the inverse is specified as cascading.
				if ((owningRelation instanceof Inverse inverse) && 
						(! Boolean.TRUE.equals(inverse.getCascade()))) {
					return false;
				}
			
				if (document.isPersistable()) {
					// dataGroup and user are NOT set here - it is only set on newInstance()
					// this allows us to set the data group programmatically.
					// DataGroup and user are used to create a path
					// for content and so can not change.
					// 
					// Content should be saved in the 1 workspace, this means bizCustomer is not syched a massive security risk.
					// Customer is not the broadest scope - global is, so customer data can be interrelated at the customer level.
					// eg bizhub could maintain global post codes for all its customers, who may link to it, but when the other
					// customers save their data, we do not want them taking ownership of our postcodes.
					//	So don't call bean.setBizCustomer()

					// We set the bizKey unconditionally as the bizKey may be dependent on child or related
					// beans and not just on properties in this bean.
					// That means we can't rely on preUpdate event listener as preUpdate may not get fired if this 
					// bean hasn't changed, but the related dependent bean has changed requiring the update to bizKey.
					PersistentBean persistentBean = (PersistentBean) bean;
					document.setBizKey(persistentBean);

					// This only sets the bizLock if the bean is about to be inserted
					// If we set it here on update, we are making the bean dirty even if there
					// are no actual changes made to it.
					// The HibernateListener is used to generate bizLock on update.
					// Note:- This stops hibernate metadata validation from moaning
					if (! bean.isPersisted()) {
						persistentBean.setBizLock(new OptimisticLock(user.getName(), new Date()));

						// Add non-dynamic (static) unpersisted (transient) beans reachable by persistent dynamic relations to the Set to persist later (excluding top-level).
						// This implements persistence by reachability for dynamic -> static beans in mixed graphs
						if ((beansToMerge != null) && 
								(owningRelation != null) && // not the top-level bean or parent
								(owningDocument != null) && // not the top-level bean or parent
								(persistentBean != beanToSave) && // not a reference to the top level bean
								(! document.isDynamic()) && // bean is not dynamic
									owningRelation.isPersistent() && // persistent relation
									owningDocument.isDynamic()) { // dynamic relation
							beansToMerge.put(persistentBean, null);
						}
					}
				}

				return true;
			}
		}.visit(document, beanToSave, customer);
	}
	
	/**
	 * Pre-merge processing for a single bean.
	 *
	 * @param document The document metadata.
	 * @param beanToSave The bean to save.
	 */
	@Override
	public void preMerge(@Nonnull Document document, @Nonnull PersistentBean beanToSave) {
		preMerge(document, beanToSave, null);
	}
	
	/**
	 * Pre-merge processing for a bean with optional dynamic-reachability tracking.
	 *
	 * @param document The document metadata.
	 * @param beanToSave The bean to save.
	 * @param beansToMerge Optional map of static beans to be merged.
	 */
	private void preMerge(@Nonnull Document document,
							@Nonnull PersistentBean beanToSave,
							@Nullable Map<PersistentBean, PersistentBean> beansToMerge) {
		// set bizCustomer, bizLock & bizKey
		setMandatories(document, beanToSave, null);
		
		// Validate all and sundry before touching the database
		// Note that preSave events are all fired for the object graph and then validate for the graph is called.
		// This allows preSave events to mutate values and build more object graph nodes on before it is all validated.
		Customer customer = user.getCustomer();
		firePreSaveEvents(customer, document, beanToSave);
		validatePreMerge(customer, document, beanToSave);

		// set bizCustomer, bizLock & bizKey again in case more object hierarchy has been added during preSave()
		setMandatories(document, beanToSave, beansToMerge);
	}

	/**
	 * Fire preSave Bizlet callbacks across a bean graph.
	 *
	 * @param customer The current customer.
	 * @param document The root document metadata.
	 * @param beanToSave The root bean.
	 */
	@SuppressWarnings("java:S3776") // Complexity OK
	private static void firePreSaveEvents(@Nonnull final Customer customer,
											@Nonnull Document document,
											@Nonnull final Bean beanToSave) {
		new BeanVisitor(true, false) {
			@Override
			protected boolean accept(@Nonnull String binding,
										@SuppressWarnings("hiding") @Nonnull Document document,
										@Nullable Document owningDocument,
										@Nullable Relation owningRelation,
										@Nonnull Bean bean)
			throws Exception {
				// Process an inverse if the inverse is specified as cascading.
				if ((owningRelation instanceof Inverse inverse) && 
						(! Boolean.TRUE.equals(inverse.getCascade()))) {
					return false;
				}
				
				// Persistent references will persist non-persisted (but persistent) beans, or cascade persisted beans.
				// Transient references will NOT persist non-persisted (but persistent) beans, but changes are cascaded (by hibernate).
				// We could have a transient reference to a persisted bean and 
				// the save operation still needs to cascade persist any changes to the 
				// persistent attributes in the referenced document.
				try {
					Bizlet<Bean> bizlet = ((DocumentImpl) document).getBizlet(customer);

					// If it is the top-level bean or parent bean it is of course persistent since we are in preSave() here
					// If bean is persisted, call preSave as changes will be flushed
					// If bean is transient, it will be persisted by reachability by hibernate if it is a persistent reference
					if ((owningRelation == null) || bean.isPersisted() || owningRelation.isPersistent()) {
						CustomerImpl internalCustomer = (CustomerImpl) customer;
						boolean vetoed = internalCustomer.interceptBeforePreSave(bean);
						if (! vetoed) {
							if (bizlet != null) {
								if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info("Entering {}.preSave: {}", bizlet.getClass().getName(), bean);
								bizlet.preSave(bean);
								if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info("Exiting {}.preSave", bizlet.getClass().getName());
							}
							internalCustomer.interceptAfterPreSave(bean);
						}
					}
				}
				catch (ValidationException e) {
					for (Message message : e.getMessages()) {
						ValidationUtil.processMessageBindings(customer, message, beanToSave, bean);
					}
					throw e;
				}

				return true;
			}
		}.visit(document, beanToSave, customer);
	}
	
	/**
	 * Validate a bean graph prior to merge, including uniqueness checks.
	 *
	 * @param customer The current customer.
	 * @param document The root document metadata.
	 * @param beanToSave The root bean.
	 */
	@SuppressWarnings("java:S3776") // Complexity OK
	private void validatePreMerge(@Nonnull final Customer customer,
									@Nonnull Document document,
									@Nonnull final Bean beanToSave) {
		// Tracks all persistent binding prefixes visited
		// Used to stop unique constraint checking beans that will not be cascade persisted
		final Set<String> persisentBindingPrefixes = new TreeSet<>();
		
		new BeanVisitor(true, false) {
			@Override
			protected boolean accept(@Nonnull String binding,
										@SuppressWarnings("hiding") @Nonnull Document document,
										@Nullable Document owningDocument,
										@Nullable Relation owningRelation,
										@Nonnull Bean bean)
			throws Exception {
				// Process an inverse if the inverse is specified as cascading.
				if ((owningRelation instanceof Inverse inverse) && 
						(! Boolean.TRUE.equals(inverse.getCascade()))) {
					return false;
				}
				
				try {
					ValidationUtil.validateBeanAgainstDocument(document, bean);

					Bizlet<Bean> bizlet = ((DocumentImpl) document).getBizlet(customer);
					if (bizlet != null) { // has a bizlet
						ValidationUtil.validateBeanAgainstBizlet(bizlet, bean);
					}

					ValidationUtil.checkCollectionUniqueConstraints(customer, document, bean);

					// NOTE:- We only check if the document is a persistent document here,
					// not if the reference (if any) is persistent.
					// We could have a transient reference to a persistent document and 
					// the save operation still needs to cascade persist any changes to the 
					// persistent attributes in the referenced document.
					if (document.isPersistable()) {
						boolean persistentRelation = false;
						boolean checkUniqueness = bean.isPersisted();
						
						if (owningRelation == null) { // top level or parent binding
							if (binding.isEmpty()) { // top level
								checkUniqueness = true; // ensure the check happens
							}
							else { // parent reference
								persistentRelation = true;
							}
						}
						else if (owningRelation.isPersistent()) {
							persistentRelation = true;
						}
						
						// If top-level bean or persisted, check it - it does not matter if the owningReference is persistent or not
						if (checkUniqueness) {
							checkUniqueConstraints(customer, document, bean);
						}
						
						if (persistentRelation) {
							// Use to check if the complete binding is persistent
							String unindexedBinding = binding.replaceAll("\\[\\d*\\]", "");

							// If this is an unpersisted bean, check if the bean will be persisted by reachability
							if (! checkUniqueness) {
								// If this is a compound binding, check that the binding prefix is persistent
								int lastDotIndex = unindexedBinding.lastIndexOf('.');
								if (lastDotIndex >= 0) { // compound binding
									// Is the binding prefix persistent (visited previously)
									if (persisentBindingPrefixes.contains(unindexedBinding.substring(0, lastDotIndex))) {
										checkUniqueConstraints(customer, document, bean);
									}
								}
								// Its a simple persistent binding, so check uniqueness as it'll be reachable
								else { // simple binding
									checkUniqueConstraints(customer, document, bean);
								}
							}
							
							// Add this unindexed binding to the set of persistent binding prefixes
							persisentBindingPrefixes.add(unindexedBinding);
						}
						
						// Re-evaluate the bizKey after all events have fired
						// as the bizKey may be dependent on values that have mutated  
						// NB - We do unconditionally as the bizKey may be dependent on child or related
						// beans and not just on properties in this bean.
						// That means we can't rely on preUpdate event listener as preUpdate may not get fired if this 
						// bean hasn't changed, but the related dependent bean has changed requiring the update to bizKey.
						document.setBizKey((PersistentBean) bean);
					}
				}
				catch (ValidationException e) {
					for (Message message : e.getMessages()) {
						ValidationUtil.processMessageBindings(customer, message, beanToSave, bean);
					}
					throw e;
				}

				return true;
			}
		}.visit(document, beanToSave, customer);
	}
	
	/**
	 * Save a bean with flush enabled.
	 *
	 * @param document The document metadata.
	 * @param bean The bean to save.
	 * @param <T> The bean type.
	 * @return The persisted bean instance.
	 */
	@Override
	public final @Nonnull <T extends PersistentBean> T save(@Nonnull Document document, @Nonnull T bean) {
		return save(document, bean, true);
	}
	
	/**
	 * Merge a bean with flush disabled.
	 *
	 * @param document The document metadata.
	 * @param bean The bean to merge.
	 * @param <T> The bean type.
	 * @return The persisted bean instance.
	 */
	@Override
	public final @Nonnull <T extends PersistentBean> T merge(@Nonnull Document document, @Nonnull T bean) {
		return save(document, bean, false);
	}

	/**
	 * Save a variable number of beans with flush enabled.
	 *
	 * @param beans The beans to save.
	 * @param <T> The bean type.
	 * @return The persisted bean instances.
	 */
	@Override
	public final @Nonnull <T extends PersistentBean> List<T> save(@SuppressWarnings("unchecked") @Nonnull T... beans) {
		return save(Arrays.asList(beans), true);
	}
	
	/**
	 * Save a list of beans with flush enabled.
	 *
	 * @param beans The beans to save.
	 * @param <T> The bean type.
	 * @return The persisted bean instances.
	 */
	@Override
	public final @Nonnull <T extends PersistentBean> List<T> save(@Nonnull List<T> beans) {
		return save(beans, true);
	}

	/**
	 * Merge a variable number of beans with flush disabled.
	 *
	 * @param beans The beans to merge.
	 * @param <T> The bean type.
	 * @return The persisted bean instances.
	 */
	@Override
	public final @Nonnull <T extends PersistentBean> List<T> merge(@SuppressWarnings("unchecked") @Nonnull T... beans) {
		return save(Arrays.asList(beans), false);
	}
	
	/**
	 * Merge a list of beans with flush disabled.
	 *
	 * @param beans The beans to merge.
	 * @param <T> The bean type.
	 * @return The persisted bean instances.
	 */
	@Override
	public final @Nonnull <T extends PersistentBean> List<T> merge(@Nonnull List<T> beans) {
		return save(beans, false);
	}

	/**
	 * This is a stack so that save operations called in preSave Bizlet methods will work correctly.
	 * 
	 * Non-dynamic (static/generated) beans that are not persisted and are reachable by persistent dynamic references
	 * need to be merged and have the new hibernate object replace any transient references in the bean graph.
	 * 
	 * The top-level bean is not added to this set.
	 * 
	 * A new context is pushed onto the stack at the beginning of a save(T) or save(T...) operation.
	 * This stack is popped and the Map variable is cleared at the end of the save operation.
	 * See the finally blocks below.
	 * 
	 * The set of beans is merged in the guts of the save(T) or save(T...) methods.
	 * This is a Map of the unmerged beans found in preMerge() that should be persisted to null.
	 * Once they are merged, the merged bean is placed against each unmerged bean.
	 */
	private Deque<Map<PersistentBean, PersistentBean>> saveContext = new ArrayDeque<>(32); // non-null elements

	@SuppressWarnings({"unchecked", "java:S3776"}) // Complexity OK
	private @Nonnull <T extends PersistentBean> T save(@Nonnull Document document, @Nonnull T bean, boolean flush) {
		T result = null;
		
		Map<PersistentBean, PersistentBean> beansToMerge = null;
		
		try {
			CustomerImpl internalCustomer = (CustomerImpl) getUser().getCustomer();
			boolean vetoed = false;
			
			// We need to replace transient properties before calling postMerge as
			// Bizlet.postSave() implementations could manipulate these transients for display after save.
			try {
				vetoed = internalCustomer.interceptBeforeSave(document, bean);
				if (! vetoed) {
					// Start a new save context
					beansToMerge = new LinkedHashMap<>();
					saveContext.push(beansToMerge);
					
					preMerge(document, bean, beansToMerge);

					// Merge the bean to save
					if (document.isDynamic()) {
						result = bean;
					}
					else {
						String entityName = getDocumentEntityName(document.getOwningModuleName(), document.getName());
						result = (T) session.merge(entityName, bean);
					}
					
					// Persist (by reachability) static beans referenced by dynamic relations found in preMerge()
					for (PersistentBean beanToMerge : beansToMerge.keySet()) {
						String entityName = getDocumentEntityName(beanToMerge.getBizModule(), beanToMerge.getBizDocument());
						try {
							beansToMerge.put(beanToMerge, (PersistentBean) session.merge(entityName, beanToMerge));
						}
						// if we cant merge any bean, act like we didn't merge the main bean
						catch (Throwable t) {
							result = null;
							throw t;
						}
					}
					
					if (flush) {
						em.flush();
					}
				}
			}
			finally {
				if (result != null) { // only do if we got a result from the merge
					if (beansToMerge != null) { // shut the compiler up here
						beansToMerge.put(bean, result);
						// Prepare all merged beans (reinstate non-persistents and re-point to persistent instances)
						for (Entry<PersistentBean, PersistentBean> entry : beansToMerge.entrySet()) {
							PersistentBean beanToMerge = entry.getKey();
							PersistentBean mergedBean = entry.getValue();
							if (mergedBean != null) { // only do if we got a result from the merge
								Module m = internalCustomer.getModule(mergedBean.getBizModule());
								Document d = m.getDocument(internalCustomer, mergedBean.getBizDocument());
								prepareMergedBean(d, mergedBean, beanToMerge, beansToMerge);
							}
						}
					}
				}
			}

			if (result != null) {
				if (! vetoed) {
					// Flush dynamic domain
					if ((document.getPersistent() != null) && document.hasDynamic()) { // persistent (somehow) with dynamism somewhere
						dynamicPersistence.persist(result);
					}
	
					postMerge(document, result);
					internalCustomer.interceptAfterSave(document, result);
				}
			}
		}
		catch (Throwable t) {
			treatPersistenceThrowable(t, OperationType.update, bean);
		}
		finally {
			if (beansToMerge != null) { // save context was pushed
				beansToMerge.clear();
				saveContext.pop();
			}
		}

		if (result == null) {
			result = bean;
		}
		return result;
	}

	@SuppressWarnings({"unchecked", "java:S3776"}) // Complexity OK
	private @Nonnull <T extends PersistentBean> List<T> save(@Nonnull List<T> beans, boolean flush) {
		List<T> results = new ArrayList<>();
		PersistentBean currentBean = null; // used in exception handling

		Map<PersistentBean, PersistentBean> beansToMerge = null;

		try {
			CustomerImpl internalCustomer = (CustomerImpl) getUser().getCustomer();
			boolean vetoed = false;
			
			// We need to replace transient properties before calling postMerge as
			// Bizlet.postSave() implementations could manipulate these transients for display after save.
			try {
				// fire any interceptors before any other processing as these are being treated like a batch
				for (PersistentBean bean : beans) {
					currentBean = bean; // for exception handling
					Module m = internalCustomer.getModule(bean.getBizModule());
					Document d = m.getDocument(internalCustomer, bean.getBizDocument());
					vetoed = internalCustomer.interceptBeforeSave(d, bean);
					if (vetoed) {
						break;
					}
				}
				if (! vetoed) {
					// Start a new save context
					beansToMerge = new LinkedHashMap<>();
					saveContext.push(beansToMerge);
					
					for (PersistentBean bean : beans) {
						currentBean = bean; // for exception handling
						Module m = internalCustomer.getModule(bean.getBizModule());
						Document d = m.getDocument(internalCustomer, bean.getBizDocument());
						preMerge(d, bean, beansToMerge);
					}
					
					// Merge the beans to save
					for (PersistentBean bean : beans) {
						currentBean = bean; // for exception handling
						Module m = internalCustomer.getModule(bean.getBizModule());
						Document d = m.getDocument(internalCustomer, bean.getBizDocument());

						if (d.isDynamic()) {
							results.add((T) bean);
						}
						else {
							String entityName = getDocumentEntityName(d.getOwningModuleName(), d.getName());
							results.add((T) session.merge(entityName, bean));
						}
					}
					
					// Persist (by reachability) static beans referenced by dynamic relations found in preMerge()
					for (PersistentBean beanToMerge : beansToMerge.keySet()) {
						String entityName = getDocumentEntityName(beanToMerge.getBizModule(), beanToMerge.getBizDocument());
						try {
							beansToMerge.put(beanToMerge, (PersistentBean) session.merge(entityName, beanToMerge));
						}
						// if we can't merge any bean, act like we didn't merge the main beans
						catch (Throwable t) {
							results.clear();
							throw t;
						}
					}

					if (flush) {
						em.flush();
					}
				}
			}
			finally {
				if (beansToMerge != null) { // shut the compiler up here
					int i = 0;
					// Add results to the beansToMerge
					for (PersistentBean result : results) {
						if (result != null) { // only do if we got a result from the merge
							PersistentBean bean = beans.get(i);
							beansToMerge.put(bean, result);
						}
						i++;
					}
					// Prepare all merged beans (reinstate non-persistents and re-point to persistent instances)
					for (Entry<PersistentBean, PersistentBean> entry : beansToMerge.entrySet()) {
						PersistentBean beanToMerge = entry.getKey();
						PersistentBean mergedBean = entry.getValue();
						if (mergedBean != null) { // only do if we got a result from the merge
							Module m = internalCustomer.getModule(mergedBean.getBizModule());
							Document d = m.getDocument(internalCustomer, mergedBean.getBizDocument());
							prepareMergedBean(d, mergedBean, beanToMerge, beansToMerge);
						}
					}
				}
			}
			if (! vetoed) {
				// Flush dynamic domain
				for (PersistentBean result : results) {
					currentBean = result; // for exception handling
					Module m = internalCustomer.getModule(result.getBizModule());
					Document d = m.getDocument(internalCustomer, result.getBizDocument());
					if ((d.getPersistent() != null) && d.hasDynamic()) { // persistent (somehow) with dynamism somewhere
						dynamicPersistence.persist(result);
					}
				}
				
				// Post merge
				for (PersistentBean result : results) {
					currentBean = result; // for exception handling
					Module m = internalCustomer.getModule(result.getBizModule());
					Document d = m.getDocument(internalCustomer, result.getBizDocument());
					postMerge(d, result);
				}
				
				// Fire interceptors
				for (PersistentBean result : results) {
					currentBean = result; // for exception handling
					Module m = internalCustomer.getModule(result.getBizModule());
					Document d = m.getDocument(internalCustomer, result.getBizDocument());
					internalCustomer.interceptAfterSave(d, result);
				}
			}
		}
		catch (Throwable t) {
			treatPersistenceThrowable(t, OperationType.update, currentBean);
		}
		finally {
			if (beansToMerge != null) { // save context was pushed
				beansToMerge.clear();
				saveContext.pop();
			}
		}

		return results;
	}
	
	/**
	 * Post-merge callbacks for a bean graph.
	 *
	 * @param document The document metadata.
	 * @param beanToSave The merged bean.
	 */
	@Override
	@SuppressWarnings("java:S3776") // Complexity OK
	public void postMerge(@Nonnull Document document, final @Nonnull PersistentBean beanToSave) {
		final Customer customer = user.getCustomer();
		
		new BeanVisitor(true, false) {
			@Override
			protected boolean accept(@Nonnull String binding,
										@SuppressWarnings("hiding") @Nonnull Document document,
										@Nullable Document owningDocument,
										@Nullable Relation owningRelation,
										@Nonnull Bean bean) 
			throws Exception {
				// Process an inverse if the inverse is specified as cascading.
				if ((owningRelation instanceof Inverse inverse) && 
						(! Boolean.TRUE.equals(inverse.getCascade()))) {
					return false;
				}
				
				// persisted for this bean graph
				if (bean.isPersisted()) {
					try {
						CustomerImpl internalCustomer = (CustomerImpl) customer;
						boolean vetoed = internalCustomer.interceptBeforePostSave(bean);
						if (! vetoed) {
							Bizlet<Bean> bizlet = ((DocumentImpl) document).getBizlet(customer);
							if (bizlet != null) {
								if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info("Entering {}.postSave: {}", bizlet.getClass().getName(), bean);
								bizlet.postSave(bean);
								if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info("Exiting {}.postSave", bizlet.getClass().getName());
							}
							internalCustomer.interceptAfterPostSave(bean);
						}
					}
					catch (ValidationException e) {
						for (Message message : e.getMessages()) {
							ValidationUtil.processMessageBindings(customer, message, beanToSave, bean);
						}
						throw e;
					}
				}

				// now that we have saved, clear the values
				bean.originalValues().clear();

				return true;
			}

		}.visit(document, beanToSave, customer);
	}

	/**
	 * Prepare merged beans by restoring transient values and updating references.
	 *
	 * @param document The document metadata.
	 * @param mergedBean The merged bean instance.
	 * @param unmergedBean The original instance, if available.
	 * @param otherMergedBeans Mapping of original to merged beans.
	 */
	@SuppressWarnings({"java:S2637", "java:S3776"}) // Complexity OK & False positive - merged bean is never null
	private void prepareMergedBean(@Nonnull Document document,
									@Nonnull final PersistentBean mergedBean,
									@Nullable final PersistentBean unmergedBean,
									@Nonnull Map<PersistentBean, PersistentBean> otherMergedBeans) {
		Customer customer = user.getCustomer();

		new BeanVisitor(true, false) {
			@Override
			protected boolean accept(@Nonnull String binding,
										@SuppressWarnings("hiding") @Nonnull Document document,
										@Nullable Document owningDocument,
										@Nullable Relation owningRelation,
										@Nonnull Bean unmergedPart) {
				// Replace any bean that has been persisted by reachability but is the old unpersisted/detached version
				Bean mergedPart = binding.isEmpty() ? mergedBean : (Bean) BindUtil.get(mergedBean, binding);
				if (mergedPart == null) { // when a dynamic relation encountered and not persisted
					BindUtil.set(mergedBean, binding, unmergedPart);
					mergedPart = unmergedPart;
				}
				else if (! binding.isEmpty()) { // not top level bean
					// Set any deeper references to the top level unmerged bean to the top level merged bean
					if ((unmergedPart == unmergedBean) && // a deeper reference to the top level bean (unmerged)
							(unmergedPart != mergedBean)) { // but the reference is not the merged bean
						BindUtil.set(mergedBean, binding, mergedBean);
						mergedPart = mergedBean;
					}
					// Set any references that were merged by persistence-by-reachability
					else if (otherMergedBeans.containsKey(unmergedPart)) {
						PersistentBean otherMergedBean = otherMergedBeans.get(unmergedPart);
						if (unmergedPart != otherMergedBean) {
							BindUtil.set(mergedBean, binding, otherMergedBean);
							mergedPart = otherMergedBean;
						}
					}
				}
				
				// Process an inverse only if the inverse is specified as cascading.
				if ((owningRelation instanceof Inverse inverse) && 
						(! Boolean.TRUE.equals(inverse.getCascade()))) {
					return false;
				}
				
				if (mergedPart != null) {
					// Reinstate any "biz" attributes lost when detached or persisted for the first time (some "biz" attributes are not used when embedded)
					String bizCustomer = mergedPart.getBizCustomer();
					if (bizCustomer == null) {
						mergedPart.setBizCustomer(unmergedPart.getBizCustomer());
					}
					String bizDataGroupId = mergedPart.getBizDataGroupId();
					if (bizDataGroupId == null) {
						mergedPart.setBizDataGroupId(unmergedPart.getBizDataGroupId());
					}
					String bizUserId = mergedPart.getBizUserId();
					if (bizUserId == null) {
						mergedPart.setBizUserId(unmergedPart.getBizUserId());
					}
					if (mergedPart instanceof PersistentBean mergedPersistentBean) {
						PersistentBean unmergedPersistentBean = (PersistentBean) unmergedPart;
						String bizKey = mergedPersistentBean.getBizKey();
						if (bizKey == null) {
							mergedPersistentBean.setBizKey(unmergedPersistentBean.getBizKey());
						}
						String bizFlagComment = mergedPersistentBean.getBizFlagComment();
						if (bizFlagComment == null) {
							mergedPersistentBean.setBizFlagComment(unmergedPersistentBean.getBizFlagComment());
						}
					}
					
					// Reinstate the transient attributes in the mergedBean from the unmerged bean lost when detached or persisted for the first time.
					Module module = customer.getModule(document.getOwningModuleName());
					for (Attribute attribute : document.getAllAttributes(customer)) {
						String attributeName = attribute.getName();
						
						boolean dynamic = BindUtil.isDynamic(customer, module, document, attribute);
						if ((dynamic || (! attribute.isPersistent())) && (! Bean.BIZ_KEY.equals(attributeName))) {
							if (attribute instanceof Collection) {
								@SuppressWarnings("unchecked")
								List<Bean> mergedCollection = (List<Bean>) BindUtil.get(mergedPart, attributeName);
								@SuppressWarnings("unchecked")
								List<Bean> unmergedCollection = (List<Bean>) BindUtil.get(unmergedPart, attributeName);
	
								// ensure that we do not try to add the elements of a collection to itself
								if ((mergedCollection != null) && 
										(unmergedCollection != null) &&
										(mergedCollection != unmergedCollection)) {
									mergedCollection.clear();
									mergedCollection.addAll(unmergedCollection);
								}
							}
							else {
								BindUtil.set(mergedPart, attributeName, BindUtil.get(unmergedPart, attributeName));
							}
						}
					}
				}
				
				return true;
			}
		}.visit(document, unmergedBean, customer);
	}

	// A set of unique constraint hashes from when a transaction begins until it commits or rolls back.
	// This set of hashes is inserted in ADM_Uniqueness (temporarily) to allow database locking between transactions.
	private Set<String> uniqueHashes = new TreeSet<>();
	
	// A set of unique beans (bizId unique) from when a transaction begins until it commits or rolls back.
	// This ensures we don't run unique constraint checking on the same bean in vararg save() calls.
	private Set<Bean> uniqueBeansChecked = new TreeSet<>();
	
	/**
	 * Check unique constraints for a document bean.
	 *
	 * @param customer The current customer.
	 * @param document The document metadata.
	 * @param bean The bean to validate.
	 */
	@SuppressWarnings({"java:S3776", "java:S6541"}) // complexity OK
	private void checkUniqueConstraints(@Nonnull Customer customer, @Nonnull Document document, @Nonnull Bean bean) {
// TODO - Work the dynamic something in here - remove the short-circuit on dynamic
if (document.isDynamic()) return;

		final boolean persisted = isPersisted(bean);
		// Don't check for insert uniqueness if we've already checked this instance
		final boolean insertUniquenessRequiredButNotChecked = (! persisted) && uniqueBeansChecked.add(bean);

		try {
			Document currentDocument = document;
			Extends currentExtends = null;
			do {
				final String currentOwningModuleName = currentDocument.getOwningModuleName();
				final Module currentOwningModule = customer.getModule(currentOwningModuleName);
				final String currentDocumentName = currentDocument.getName();
				final String currentEntityName = getDocumentEntityName(currentOwningModuleName, currentDocumentName);

				for (UniqueConstraint constraint : currentDocument.getUniqueConstraints()) {
					DocumentScope scope = constraint.getScope();
					
					// Don't check unique constraints if any of the parameters is null
					boolean nullParameter = false;
	
					// Calculate a hash of the unique key and place into the uniqueHashes Set.
					// If the hash is inserted twice then we have a unique constraint violation within the same transaction.
					// To detect unique constraints between simultaneous transactions, we insert into ADM_Uniqueness.
					// This will lock any transaction with the same hash until the commit of the first transaction.
					// At this point the normal read lock unique constraint check will find the freshly inserted duplicate.
					// Note that these rows are deleted just before commit of the transaction to release the locks
					// and nothing is actually ever committed to this table.
					if (insertUniquenessRequiredButNotChecked) {
						StringBuilder uniqueKey = new StringBuilder(128);
						uniqueKey.append(currentOwningModuleName).append('|').append(currentDocumentName).append('|');
						if (DocumentScope.customer.equals(scope)) {
							uniqueKey.append(bean.getBizCustomer()).append('|');
						}
						else if (DocumentScope.dataGroup.equals(scope)) {
							uniqueKey.append(bean.getBizCustomer()).append('|');
							uniqueKey.append(bean.getBizDataGroupId()).append('|');
						}
						else if (DocumentScope.user.equals(scope)) {
							uniqueKey.append(bean.getBizCustomer()).append('|');
							uniqueKey.append(bean.getBizDataGroupId()).append('|');
							uniqueKey.append(bean.getBizUserId()).append('|');
						}
						uniqueKey.append(constraint.getName()).append('|');
						for (String fieldName : constraint.getFieldNames()) {
							Object constraintFieldValue = null;
							try {
								constraintFieldValue = BindUtil.get(bean, fieldName);
							}
							catch (Exception e) {
								throw new DomainException(e);
							}
							
							// Don't do the constraint check if any query parameter is null
							if (constraintFieldValue == null) {
								if (UtilImpl.QUERY_TRACE) {
									QUERY_LOGGER.info("NOT TESTING CONSTRAINT {}.{}.{} as field {} is null", currentOwningModuleName, currentDocumentName, constraint.getName(), fieldName);
								}
								nullParameter = true;
								break; // stop checking the field names of this constraint
							}
							uniqueKey.append(constraintFieldValue.toString()).append('|');
						}
						if (nullParameter) {
							continue; // iterate to next constraint
						}
	
						String hash = DigestUtils.sha256Hex(uniqueKey.toString());
						if (! uniqueHashes.add(hash)) { // this transaction has this hash already
							throw newUniqueConstraintViolationException(constraint, document, bean, null);
						}
						try {
							final Persistent persistent = new Persistent();
							persistent.setName(UniquenessEntity.TABLE_NAME);
							String persistentIdentifier = persistent.getPersistentIdentifier();
							StringBuilder sql = new StringBuilder(64);
							sql.append(INSERT_INTO_SQL).append(persistentIdentifier).append(" (").append(UniquenessEntity.HASH_COLUMN_NAME);
							sql.append(VALUES_SQL).append(UniquenessEntity.HASH_COLUMN_NAME).append(')');
							newSQL(sql.toString()).putParameter(UniquenessEntity.HASH_COLUMN_NAME, hash, false).execute();
						}
						catch (DomainException e) {
							// Unique constraint violation caught here - within the same transaction.
							// The insert failure (which may also be a timeout, deadlock or serialisation failure) is the cause.
							throw newUniqueConstraintViolationException(constraint, document, bean, e);
						}
					}
					
					StringBuilder queryString = new StringBuilder(48);
					queryString.append("select bean from ").append(currentEntityName).append(" as bean");
					
					setFilters(document, scope.toDocumentPermissionScope());
	
					// indicates if we have appended any where clause conditions
					boolean noWhere = true;
	
					// Don't check unique constraints if any of the parameters is an unpersisted bean.
					// The query will produce an error and there is no use anyway as there cannot possibly be unique constraint violation.
					boolean unpersistedBeanParameter = false;
					
					// Don't check unique constraints if all of the parameters haven't changed and the bean is persisted
					boolean persistedBeanAndNoDirtyParameters = persisted;
					
					List<Object> constraintFieldValues = new ArrayList<>();
					int i = 1;
					for (String fieldName : constraint.getFieldNames()) {
						Object constraintFieldValue = null;
						try {
							constraintFieldValue = BindUtil.get(bean, fieldName);
						}
						catch (Exception e) {
							throw new DomainException(e);
						}
						
						// Don't do the constraint check if any query parameter is null
						if (constraintFieldValue == null) {
							if (UtilImpl.QUERY_TRACE) {
								QUERY_LOGGER.info("NOT TESTING CONSTRAINT {}.{}.{} as field {} is null", currentOwningModuleName, currentDocumentName, constraint.getName(), fieldName);
							}
							nullParameter = true;
							break; // stop checking the field names of this constraint
						}
						
						// Don't do the constraint check if any query parameters is not persisted
						if ((constraintFieldValue instanceof PersistentBean) && (! isPersisted((Bean) constraintFieldValue))) {
							if (UtilImpl.QUERY_TRACE) {
								QUERY_LOGGER.info("NOT TESTING CONSTRAINT {}.{}.{} as field {} with value {} is not persisted", currentOwningModuleName, currentDocumentName, constraint.getName(), fieldName, constraintFieldValue);
							}
							unpersistedBeanParameter = true;
							break; // stop checking the field names of this constraint
						}
	
						if (persistedBeanAndNoDirtyParameters) {
							// Check if the query parameter is dirty
							TargetMetaData target = BindUtil.getMetaDataForBinding(customer, currentOwningModule, currentDocument, fieldName);
							Attribute attribute = target.getAttribute();
							// Implicit attribute, so we have to assume we need to do the check
							if (attribute == null) { // implicit
								if (UtilImpl.QUERY_TRACE) {
									QUERY_LOGGER.info("TEST CONSTRAINT {}.{}.{} as field {} is an implicit attribute", currentOwningModuleName, currentDocumentName, constraint.getName(), fieldName);
								}
								persistedBeanAndNoDirtyParameters = false;
							}
							else {
								// Track changes is on so we can check to see if its dirty or not.
								if (attribute.isTrackChanges()) {
									if (bean.originalValues().containsKey(fieldName)) {
										if (UtilImpl.QUERY_TRACE) {
											QUERY_LOGGER.info("TEST CONSTRAINT {}.{}.{} as field {} has changed", currentOwningModuleName, currentDocumentName, constraint.getName(), fieldName);
										}
										persistedBeanAndNoDirtyParameters = false;
									}
								}
								// Track changes is off, so we have to assume we need to do the check
								else {
									if (UtilImpl.QUERY_TRACE) {
										QUERY_LOGGER.info("TEST CONSTRAINT {}.{}.{} as field {} has track changes off", currentOwningModuleName, currentDocumentName, constraint.getName(), fieldName);
									}
									persistedBeanAndNoDirtyParameters = false;
								}
							}
						}
						
						constraintFieldValues.add(constraintFieldValue);
						if (noWhere) {
							queryString.append(" where bean.");
							noWhere = false;
						}
						else {
							queryString.append(" and bean.");
						}
						queryString.append(fieldName);
						queryString.append(" = ?").append(i++);
					}
		
					if (nullParameter || unpersistedBeanParameter || persistedBeanAndNoDirtyParameters) {
						continue; // iterate to next constraint
					}
	
					Query<?> query = session.createQuery(queryString.toString());
					if (UtilImpl.QUERY_TRACE) {
						QUERY_LOGGER.info("TEST CONSTRAINT {}.{}.{} using {}", currentOwningModuleName, currentDocumentName, constraint.getName(), queryString);
					}
					
					// Fetch the scrolled rows in batches to avoid out of memory errors on large result sets
					query.setFetchSize(JDBC_FETCH_SIZE);

					query.setLockMode("bean", LockMode.READ); // take a read lock on all referenced documents
					
					// Set timeout if applicable
					int timeout = UtilImpl.DATA_STORE.getOltpConnectionTimeoutInSeconds();
					if (timeout > 0) {
						query.setTimeout(timeout);
					}
	
					int index = 1;
					for (@SuppressWarnings("unused") String fieldName : constraint.getFieldNames()) {
						Object value = constraintFieldValues.get(index - 1);
						query.setParameter(index, value);
						if (UtilImpl.QUERY_TRACE) {
						    QUERY_LOGGER.info("    SET PARAM {} = {}", String.valueOf(i), value);
						}
						index++;
					}
		
					// Use a scrollable result set in case the result set is massive
					try (ScrollableResults results = query.scroll(ScrollMode.FORWARD_ONLY)) {
						if (results.next()) {
							boolean persistent = isPersisted(bean);
							Bean first = (Bean) results.get()[0];
							if ((! persistent) || // we are inserting and 1 already exists
									results.next() || // more than 1 exists
									(persistent && (! first.getBizId().equals(bean.getBizId())))) { // updating, and 1 exists that is not this ID
								throw newUniqueConstraintViolationException(constraint, document, bean, null);
							}
						}
					}
				}

				// Process the extension document if applicable
				currentExtends = currentDocument.getExtends();
				if (currentExtends != null) {
					currentDocument = currentOwningModule.getDocument(customer, currentExtends.getDocumentName());
				}
			}
			while (currentExtends != null);
		}
		finally {
			resetFilters(document);
		}
	}
	
	/**
	 * Creates a formatted unique constraint violation exception, for the caller to throw.
	 *
	 * @param constraint The violated constraint.
	 * @param document The document metadata.
	 * @param bean The offending bean.
	 * @param cause The database failure that signalled the violation, or {@code null} when the violation was
	 *        detected in Java (a key this transaction already holds, or a committed duplicate found by the check
	 *        query), in which case the transaction is still usable.
	 * @return the exception, with {@code cause} as its cause when given
	 */
	private static @Nonnull UniqueConstraintViolationException newUniqueConstraintViolationException(@Nonnull UniqueConstraint constraint,
																									@Nonnull Document document,
																									@Nonnull Bean bean,
																									@Nullable Throwable cause) {
		String message = null;
		try {
			message = BindUtil.formatMessage(constraint.getMessage(), bean);
		}
		catch (Exception e) {
			LOGGER.error(e.getMessage(), e);
			message = "Unique Constraint Violation occurred but could not display the unique constraint message for constraint " +
							constraint.getName();
		}

		UniqueConstraintViolationException result = new UniqueConstraintViolationException(document, constraint.getName(), message);
		if (cause != null) {
			result.initCause(cause);
		}
		return result;
	}

	/**
	 * This is a stack so that delete operations called in preDelete bizlet methods will work correctly.
	 * 
	 * The beanToDelete is put into the Map under the key of "" with a singleton set.
	 * The beanToDelete is used to detect the same event in preRemove.
	 * 
	 * Other beans that will be cascaded are put using 
	 * module.document -> set of beans that are being deleted during the delete operation.
	 * This attribute holds all beans being deleted during the delete operation, by module.document,
	 * so that when we check referential integrity, we can ensure that we do not include links to these beans
	 * which will be deleted (by cascading) anyway.
	 * 
	 * This stack is popped and the set variable is cleared at the end of the delete operation.
	 * See the finally block below.
	 * The beans to delete are collected by delete() firstly.
	 * The referential integrity test is done in the preDelete() callback.
	 */
	private Deque<Map<String, Set<Bean>>> deleteContext = new ArrayDeque<>(32); // non-null elements

	/**
	 * Delete a document bean from the data store.
	 */
	@Override
	@SuppressWarnings("java:S3776") // Complexity OK
	public final <T extends PersistentBean> void delete(@Nonnull Document document, @Nonnull T bean) {
		if (isPersisted(bean)) {
			try {
				CustomerImpl internalCustomer = (CustomerImpl) getUser().getCustomer();
				boolean vetoed = internalCustomer.interceptBeforeDelete(document, bean);
				if (! vetoed) {
					Set<PersistentBean> staticBeansToDelete = new TreeSet<>();
					boolean dynamic = document.isDynamic();

					if (! dynamic) {
						String entityName = getDocumentEntityName(document.getOwningModuleName(), document.getName());
						PersistentBean beanToDelete = (PersistentBean) session.merge(entityName, bean);
						em.flush();
						UtilImpl.populateFully(beanToDelete);
						
						staticBeansToDelete.add(beanToDelete);
					}
					
					// Find any other static beans referenced by dynamic relations
					new BeanVisitor(true, false) {
						@Override
						protected boolean accept(@Nonnull String binding,
													@Nonnull Document visitedDocument,
													@Nullable Document owningDocument,
													@Nullable Relation owningRelation,
													@Nonnull Bean visitedBean) throws Exception {
							if ((owningRelation == null) || (owningDocument == null)) { // top level bean or parent
								return true;
							}
							
							if (visitedBean.isPersisted()) {
								if (owningRelation instanceof Reference reference) {
									ReferenceType type = reference.getType();
									// Requires cascading
									if (! (AssociationType.aggregation.equals(type) || CollectionType.aggregation.equals(type))) {
										if ((visitedBean != bean) && // not a reference to the top level bean
												(! visitedDocument.isDynamic()) && // visitedBean is not dynamic
												owningRelation.isPersistent() && // persistent relation
												owningDocument.isDynamic()) { // dynamic relation
											staticBeansToDelete.add((PersistentBean) visitedBean);
										}
										return true;
									}
								}
							}

							return false;
						}
					}.visit(document, bean, internalCustomer);
					
					deleteStatic(staticBeansToDelete);
						
					if (document.isDynamic() || document.hasDynamic()) { // document with dynamism somewhere
						dynamicPersistence.delete(bean);
					}

					internalCustomer.interceptAfterDelete(document, bean);
				}
			}
			catch (Throwable t) {
				treatPersistenceThrowable(t, OperationType.update, bean);
			}
		}
	}
	
	/**
	 * Delete a set of static (non-dynamic) persistent beans, firing Bizlet callbacks
	 * and enforcing referential integrity checks.
	 *
	 * @param beans The beans to delete.
	 * @throws Exception If validation or persistence fails during deletion.
	 */
	@SuppressWarnings("java:S3776") // Complexity OK
	private void deleteStatic(@Nonnull Set<PersistentBean> beans) throws Exception {
		Map<String, Set<Bean>> beansToDelete = null;
		for (PersistentBean bean : beans) {
			try {
				// need to merge before validation to ensure that the FK constraints
				// can check for members of collections etc - need the persistent version for this
					
				// Push a new delete context on
				beansToDelete = new TreeMap<>();
				beansToDelete.put("", Collections.singleton(bean));
				deleteContext.push(beansToDelete);
					
				// Call Bizlet preDelete()
				CustomerImpl internalCustomer = (CustomerImpl) getUser().getCustomer();
				Module m = internalCustomer.getModule(bean.getBizModule());
				Document document = m.getDocument(internalCustomer, bean.getBizDocument());
				boolean vetoed = internalCustomer.interceptBeforePreDelete(bean);
				if (! vetoed) {
					Bizlet<Bean> bizlet = document.getBizlet(internalCustomer);
					if (bizlet != null) {
						if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info("Entering {}.preDelete: {}", bizlet.getClass().getName(), bean);
						bizlet.preDelete(bean);
						if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info("Exiting {}.preDelete", bizlet.getClass().getName());
					}
					internalCustomer.interceptAfterPreDelete(bean);
				}
					
				Set<String> documentsVisited = new TreeSet<>();
				// Check composed collections/associations here in case we are 
				// deleting a composed collection element or an association directly using p.delete().
				checkReferentialIntegrityOnDelete(document,
													bean,
													documentsVisited,
													beansToDelete,
													false);
				
				String entityName = getDocumentEntityName(document.getOwningModuleName(), document.getName());
				session.delete(entityName, bean);
				em.flush();
			
				// Call Bizlet postDelete()
				vetoed = internalCustomer.interceptBeforePostDelete(bean);
				if (! vetoed) {
					Bizlet<Bean> bizlet = document.getBizlet(internalCustomer);
					if (bizlet != null) {
						if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info("Entering {}.postDelete: {}", bizlet.getClass().getName(), bean);
						bizlet.postDelete(bean);
						if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info("Exiting {}.postDelete", bizlet.getClass().getName());
					}
					internalCustomer.interceptAfterPostDelete(bean);
				}
			}
			finally {
				if (beansToDelete != null) { // delete context was pushed
					beansToDelete.clear();
					deleteContext.pop();
				}
			}
		}
	}

	/**
	 * Enforce referential integrity for a delete operation, traversing base/derived documents.
	 *
	 * @param document The document being deleted.
	 * @param bean The bean being deleted.
	 * @param documentsVisited Documents already visited in this traversal.
	 * @param beansToBeCascaded Beans being cascaded by delete.
	 * @param preRemove True when invoked from Hibernate pre-remove events.
	 */
	// Do not increase visibility of this method as we don't want it to be public.
	@SuppressWarnings("java:S3776") // Complexity OK
	private void checkReferentialIntegrityOnDelete(@Nonnull Document document, 
													@Nonnull PersistentBean bean, 
													@Nonnull Set<String> documentsVisited,
													@Nonnull Map<String, Set<Bean>> beansToBeCascaded,
													boolean preRemove) {
		Customer customer = user.getCustomer();
		List<ExportedReference> refs = ((CustomerImpl) customer).getExportedReferences(document);
		if (refs != null) {
			for (ExportedReference ref : refs) {
				ReferenceType type = ref.getType();
				// Need to check aggregation FKs
				// Need to check collection joining table element_id FKs
				// but do NOT need to check child collection parent_ids as they point back
				// and do NOT need to check embedded associations as they have no *_id FKs
				if (! (CollectionType.child.equals(type) || AssociationType.embedded.equals(type))) {
					// Check composed collections if we are deleting a composed collection element
					// directly using p.delete(), otherwise,
					// if preRemove() is being fired, we should NOT check composed collections or associations
					// as they are going to be deleted by hibernate 
					// as a collection.remove() was performed or an association was nulled.
					if ((! preRemove) ||
							(preRemove && 
								(! CollectionType.composition.equals(type)) && 
								(! AssociationType.composition.equals(type)))) {
						String moduleName = ref.getModuleName();
						String documentName = ref.getDocumentName();
						String modoc = new StringBuilder(64).append(moduleName).append('.').append(documentName).toString();
						Module referenceModule = customer.getModule(moduleName);
						Document referenceDocument = referenceModule.getDocument(customer, documentName);
						Persistent persistent = document.getPersistent();
						if (persistent != null) {
							if (persistent.isPolymorphicallyMapped()) {
								checkPolymorphicallyMappedReference(bean, beansToBeCascaded, document, ref, modoc, referenceDocument);
							}
							else {
								checkTypedReference(bean, beansToBeCascaded, document, ref, modoc, referenceDocument);
							}
						}
					}
				}
			}
		}

		documentsVisited.add(new StringBuilder(32).append(document.getOwningModuleName()).append('.').append(document.getName()).toString());

		// Process base document if present
		String baseDocumentName = ((CustomerImpl) customer).getBaseDocument(document);
		if ((baseDocumentName != null) && (! documentsVisited.contains(baseDocumentName))) {
			int dotIndex = baseDocumentName.indexOf('.');
			Module baseModule = customer.getModule(baseDocumentName.substring(0, dotIndex));
			Document baseDocument = baseModule.getDocument(customer, baseDocumentName.substring(dotIndex + 1));
			checkReferentialIntegrityOnDelete(baseDocument, bean, documentsVisited, beansToBeCascaded, preRemove);
		}

		// Process derived documents if present
		for (String derivedDocumentName : ((CustomerImpl) customer).getDerivedDocuments(document)) {
			if ((derivedDocumentName != null) && (! documentsVisited.contains(derivedDocumentName))) {
				int dotIndex = derivedDocumentName.indexOf('.');
				Module derivedModule = customer.getModule(derivedDocumentName.substring(0, dotIndex));
				Document derivedDocument = derivedModule.getDocument(customer, derivedDocumentName.substring(dotIndex + 1));
				checkReferentialIntegrityOnDelete(derivedDocument, bean, documentsVisited, beansToBeCascaded, preRemove);
			}
		}
	}

	/**
	 * Check referential integrity for a typed reference (non-mapped strategy).
	 *
	 * @param beanToDelete The bean being deleted.
	 * @param beansToBeCascaded Beans that are being cascaded.
	 * @param documentToDelete The document being deleted.
	 * @param ref The exported reference.
	 * @param modoc Module/document identifier for the reference owner.
	 * @param referenceDocument The document that holds the reference.
	 * @throws ReferentialConstraintViolationException If a reference would be broken.
	 */
	private void checkTypedReference(@Nonnull PersistentBean beanToDelete, 
										@Nonnull Map<String, Set<Bean>> beansToBeCascaded,
										@Nonnull Document documentToDelete,
										@Nonnull ExportedReference ref,
										@Nonnull String modoc,
										@Nonnull Document referenceDocument)
	throws ReferentialConstraintViolationException {
		Persistent persistent = referenceDocument.getPersistent();
		if ((persistent != null) && persistent.isPolymorphicallyMapped()) {
			// Find all implementations below the mapped and check these instead
			Set<Document> derivations = new HashSet<>();
			populateImmediateMapImplementingDerivations((CustomerImpl) user.getCustomer(), referenceDocument, derivations);
			for (Document derivation : derivations) {
				checkTypedReference(beanToDelete, beansToBeCascaded, documentToDelete, ref, modoc, derivation);
			}
		}
		else {
			Set<Bean> beansToBeExcluded = beansToBeCascaded.get(modoc);
			
			// Check static references only - dynamic ones are checked in DynamicPersistence implementation
			if (! (referenceDocument.isDynamic() || documentToDelete.isDynamic())) {
				if (! hasReferentialIntegrity(beanToDelete, ref, referenceDocument, beansToBeExcluded)) {
					throw new ReferentialConstraintViolationException(documentToDelete.getLocalisedSingularAlias(), beanToDelete.getBizKey(), ref.getLocalisedDocumentAlias());
				}
			}
		}
	}
	
	/**
	 * Determine if any rows still reference the bean being deleted.
	 *
	 * @param beanToDelete The bean being deleted.
	 * @param exportedReference The exported reference metadata.
	 * @param referenceDocument The document that holds the reference.
	 * @param beansToBeExcluded Beans to exclude from integrity checks.
	 * @return True if no references exist.
	 */
	private boolean hasReferentialIntegrity(@Nonnull Bean beanToDelete,
												@Nonnull ExportedReference exportedReference,
												@Nonnull Document referenceDocument,
												@Nullable Set<Bean> beansToBeExcluded) {
		try {
			setFilters(referenceDocument, DocumentPermissionScope.global);

			StringBuilder queryString = new StringBuilder(64);
			queryString.append("select bean from ");
			queryString.append(getDocumentEntityName(referenceDocument.getOwningModuleName(), referenceDocument.getName()));
			queryString.append(" as bean");
			if (exportedReference.isCollection()) {
				// Use the id, not the entity as hibernate cannot resolve the entity mapping of the parameter under some circumstances.
				queryString.append(" where :referencedBeanId member of bean.");
				queryString.append(exportedReference.getReferenceFieldName());
			}
			else {
				queryString.append(" where bean.");
				queryString.append(exportedReference.getReferenceFieldName());
				// Use the id, not the entity as hibernate cannot resolve the entity mapping of the parameter under some circumstances.
				queryString.append(".bizId = :referencedBeanId");
			}
			
			if (beansToBeExcluded != null) {
				int i = 0;
				for (@SuppressWarnings("unused") Bean thisBeanToBeCascaded : beansToBeExcluded) {
					// Use the id, not the entity as hibernate cannot resolve the entity mapping of the parameter under some circumstances.
					queryString.append(" and bean.bizId != :deletedBeanId").append(i++);
				}
			}
			if (UtilImpl.QUERY_TRACE) QUERY_LOGGER.info("FK check : {}", queryString);

			Query<?> query = session.createQuery(queryString.toString());

			// Fetch the scrolled rows in batches to avoid out of memory errors on large result sets
			query.setFetchSize(JDBC_FETCH_SIZE);

			query.setLockMode("bean", LockMode.READ); // read lock required for referential integrity

			// Set timeout if applicable
			int timeout = UtilImpl.DATA_STORE.getOltpConnectionTimeoutInSeconds();
			if (timeout > 0) {
				query.setTimeout(timeout);
			}

			// Use the id, not the entity as hibernate cannot resolve the entity mapping of the parameter under some circumstances.
			query.setParameter("referencedBeanId", beanToDelete.getBizId(), StringType.INSTANCE);
			if (beansToBeExcluded != null) {
				int i = 0;
				for (Bean thisBeanToBeCascaded : beansToBeExcluded) {
					// Use the id, not the entity as hibernate cannot resolve the entity mapping of the parameter under some circumstances.
					query.setParameter("deletedBeanId" + i++, thisBeanToBeCascaded.getBizId(), StringType.INSTANCE);
				}
			}

			try (ScrollableResults results = query.scroll(ScrollMode.FORWARD_ONLY)) {
				return (! results.next());
			}
		}
		finally {
			resetFilters(referenceDocument);
		}
	}
	
	/**
	 * Check referential integrity for a mapped reference strategy.
	 *
	 * @param bean The bean being deleted.
	 * @param beansToBeCascaded Beans that are being cascaded.
	 * @param document The document being deleted.
	 * @param ref The exported reference metadata.
	 * @param modoc Module/document identifier for the reference owner.
	 * @param referenceDocument The document that holds the reference.
	 */
	@SuppressWarnings("java:S3776") // Complexity OK
	private void checkPolymorphicallyMappedReference(@Nonnull PersistentBean bean, 
														@Nonnull Map<String, Set<Bean>> beansToBeCascaded,
														@Nonnull Document document,
														@Nonnull ExportedReference ref,
														@Nonnull String modoc,
														@Nonnull Document referenceDocument) {
		Persistent persistent = referenceDocument.getPersistent();
		if (persistent != null) {
			if (persistent.isPolymorphicallyMapped()) {
				// Find all implementations below the mapped and check these instead
				Set<Document> derivations = new HashSet<>();
				populateImmediateMapImplementingDerivations((CustomerImpl) user.getCustomer(), referenceDocument, derivations);
				for (Document derivation : derivations) {
					checkPolymorphicallyMappedReference(bean, beansToBeCascaded, document, ref, modoc, derivation);
				}
			}
			else {
				StringBuilder queryString = new StringBuilder(64);
				queryString.append("select 1 from ");
				queryString.append(persistent.getPersistentIdentifier());
				if (ref.isCollection()) {
					queryString.append('_').append(ref.getReferenceFieldName());
					queryString.append(WHERE_SQL).append(PersistentBean.ELEMENT_COLUMN_NAME).append(" = :reference_id");
				}
				else {
					queryString.append(WHERE_SQL).append(ref.getReferenceFieldName());
					queryString.append("_id = :reference_id");
				}
				
				Set<Bean> theseBeansToBeCascaded = beansToBeCascaded.get(modoc);
				if (theseBeansToBeCascaded != null) {
					int i = 0;
					for (@SuppressWarnings("unused") Bean thisBeanToBeCascaded : theseBeansToBeCascaded) {
						if (ref.isCollection()) {
							queryString.append(AND_SQL).append(PersistentBean.OWNER_COLUMN_NAME).append(" != :deleted_id");
						}
						else {
							queryString.append(AND_SQL).append(Bean.DOCUMENT_ID).append(" != :deleted_id");
						}
						queryString.append(i++);
					}
				}
				if (UtilImpl.QUERY_TRACE) QUERY_LOGGER.info("FK check : {}", queryString);
		
				NativeQuery<?> query = session.createNativeQuery(queryString.toString());

				// Fetch the scrolled rows in batches to avoid out of memory errors on large result sets
				query.setFetchSize(JDBC_FETCH_SIZE);
				
				// Set timeout if applicable
				int timeout = UtilImpl.DATA_STORE.getOltpConnectionTimeoutInSeconds();
				if (timeout > 0) {
					query.setTimeout(timeout);
				}
	
				if (UtilImpl.QUERY_TRACE) {
				    QUERY_LOGGER.info("    SET PARAM reference_id = {}", bean.getBizId());
				}
				query.setParameter("reference_id", bean.getBizId(), StringType.INSTANCE);
				if (theseBeansToBeCascaded != null) {
					int i = 0;
					for (Bean thisBeanToBeCascaded : theseBeansToBeCascaded) {
						if (UtilImpl.QUERY_TRACE) {
						    QUERY_LOGGER.info("    SET PARAM deleted_id {} = {}", String.valueOf(i), thisBeanToBeCascaded.getBizId());
						}
						query.setParameter("deleted_id" + i++, thisBeanToBeCascaded.getBizId(), StringType.INSTANCE);
					}
				}
		
				try (ScrollableResults results = query.scroll(ScrollMode.FORWARD_ONLY)) {
					if (results.next()) {
						throw new ReferentialConstraintViolationException(document.getLocalisedSingularAlias(), bean.getBizKey(), ref.getLocalisedDocumentAlias());
					}
				}
			}
		}
	}

	/**
	 * Populate the immediate mapped inheritance derivations for a document.
	 *
	 * @param customer The current customer.
	 * @param document The base document.
	 * @param result The set to populate with derivations.
	 */
	private void populateImmediateMapImplementingDerivations(@Nonnull CustomerImpl customer,
																@Nonnull Document document,
																@Nonnull Set<Document> result) {
		for (String derivedDocumentName : customer.getDerivedDocuments(document)) {
			int dotIndex = derivedDocumentName.indexOf('.');
			Module derivedModule = customer.getModule(derivedDocumentName.substring(0, dotIndex));
			Document derivedDocument = derivedModule.getDocument(customer, derivedDocumentName.substring(dotIndex + 1));

			if (derivedDocument.isPersistable()) {
				result.add(derivedDocument);
			}
			else {
				populateImmediateMapImplementingDerivations(customer, derivedDocument, result);
			}
		}
	}
	
	/**
	 * Retrieve a bean by id.
	 *
	 * @param document The document metadata.
	 * @param id The bean id.
	 * @param <T> The bean type.
	 * @return The bean instance, or null if not found.
	 */
	@Override
	public @Nullable <T extends Bean> T retrieve(@Nonnull Document document, @Nonnull String id) {
		return retrieve(document, id, false);
	}
	
	/**
	 * Retrieve and pessimistically lock a bean by id.
	 *
	 * @param document The document metadata.
	 * @param id The bean id.
	 * @param <T> The bean type.
	 * @return The bean instance.
	 * @throws NoResultsException If no bean is found.
	 */
	@Override
	public @Nonnull <T extends Bean> T retrieveAndLock(@Nonnull Document document, @Nonnull String id) {
		T result = retrieve(document, id, true);
		if (result == null) {
			throw new NoResultsException();
		}
		return result;
	}
	
	/**
	 * Retrieve a bean by id with optional pessimistic locking.
	 *
	 * @param document The document metadata.
	 * @param id The bean id.
	 * @param forUpdate Whether to lock the row for update.
	 * @param <T> The bean type.
	 * @return The bean instance, or null if not found.
	 */
	@SuppressWarnings("unchecked")
	private final @Nullable <T extends Bean> T retrieve(@Nonnull Document document, @Nonnull String id, boolean forUpdate) {
		T result = null;
		String entityName = getDocumentEntityName(document.getOwningModuleName(), document.getName());
		try {
			if (document.isDynamic()) {
				try {
					result = (T) dynamicPersistence.populate(id);
				}
				catch (Exception e) {
					// throw this to be caught below
					throw new ClassNotFoundException("Could not create a new instance of document " + document.getOwningModuleName() + "." + document.getName(), e);
				}
			}
			else {
				if (forUpdate) {
					result = (T) session.load(entityName, id, LockMode.PESSIMISTIC_WRITE);
				}
				else // works with transient instances
				{
					result = (T) session.get(entityName, id);
				}
			}
		}
		catch (@SuppressWarnings("unused") StaleObjectStateException e) { // thrown from session.load() with LockMode.UPGRADE
			// Database was updated by another user.
			// The select for update is by [bizId] and [bizVersion] and other transaction changed the bizVersion
			// so it cannot be found.
			// The result is null here, so retrieve it again (from the database) without trying to lock
			result = (T) session.get(entityName, id);

			session.refresh(result, LockMode.PESSIMISTIC_WRITE);
		}
		catch (@SuppressWarnings("unused") org.hibernate.ObjectNotFoundException e) {
			// session.load() with a pessimistic lock issues immediate SQL; if the row does not exist
			// Hibernate throws ObjectNotFoundException rather than returning null. Normalise to null
			// so callers see the standard "not found" contract.
			result = null;
		}
		catch (ClassNotFoundException e) { // Can emanate out of hibernate innards
			throw new MetaDataException("Could not find bean", e);
		}

		return result;
	}

	/**
	 * Post-load callback invoked by Hibernate event listeners.
	 *
	 * @param loadedBean The bean that has been loaded.
	 * @throws Exception If post-load processing fails.
	 */
	@Override
	public void postLoad(@Nonnull PersistentBean loadedBean)
	throws Exception {
		// Inject any dependencies
		UtilImpl.inject(loadedBean);

		Customer customer = user.getCustomer();
		Module module = customer.getModule(loadedBean.getBizModule());
		Document document = module.getDocument(customer, loadedBean.getBizDocument());

		((DocumentImpl) document).populateDynamicAttributeDefaults(customer, loadedBean);

		if (document.hasDynamic()) {
			dynamicPersistence.populate(loadedBean);
		}

		// check that embedded objects are empty and null them if they are
		nullEmbeddedReferencesOnLoad(customer, module, document, loadedBean);
		
		CustomerImpl internalCustomer = (CustomerImpl) customer;
		boolean vetoed = internalCustomer.interceptBeforePostLoad(loadedBean);
		if (! vetoed) {
			Bizlet<Bean> bizlet = ((DocumentImpl) document).getBizlet(customer);
			if (bizlet != null) {
				if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info("Entering {}.postLoad: {}", bizlet.getClass().getName(), loadedBean);
				bizlet.postLoad(loadedBean);
				if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info("Exiting {}.postLoad", bizlet.getClass().getName());
			}
			internalCustomer.interceptAfterPostLoad(loadedBean);
		}

		// clear the object's dirtiness
		loadedBean.originalValues().clear();
	}

	/**
	 * Null out embedded references that contain only empty values.
	 *
	 * @param customer The current customer.
	 * @param module The module containing the document.
	 * @param document The document metadata.
	 * @param loadedBean The bean being processed.
	 */
	@SuppressWarnings("java:S3776") // Complexity OK
	private static void nullEmbeddedReferencesOnLoad(@Nonnull Customer customer,
														@Nonnull Module module,
														@Nonnull Document document,
														@Nonnull PersistentBean loadedBean) {
		for (Attribute attribute : document.getAllAttributes(customer)) {
			if (attribute instanceof Association association) {
				if (AssociationType.embedded.equals(association.getType())) {
					String embeddedName = association.getName();
					Bean embeddedBean = (Bean) BindUtil.get(loadedBean, embeddedName);
					if (embeddedBean != null) {
						Document embeddedDocument = BindUtil.getRelatedDocument(customer, module, document, association);
						boolean empty = true;
						for (Attribute embeddedAttribute : embeddedDocument.getAllAttributes(customer)) {
							// ignore inverses since they are stored directly in the data store
							if (! (embeddedAttribute instanceof Inverse)) {
								Object value = BindUtil.get(embeddedBean, embeddedAttribute.getName());
								if (value != null) {
									if ((value instanceof List<?> list) && list.isEmpty()) {
										continue;
									}
									empty = false;
									break;
								}
							}
						}
						if (empty) {
							BindUtil.set(loadedBean, embeddedName, null);
							// clear the object's dirtiness read for interceptor and bizlet callbacks
							loadedBean.originalValues().remove(embeddedName);
						}
					}
				}
			}
		}
	}
	
	/**
	 * Reindex a bean by extracting textual fields and updating content storage.
	 *
	 * @param beanToReindex The bean to reindex.
	 * @throws Exception If indexing or content storage fails.
	 */
	@Override
	@SuppressWarnings("java:S3776") // Complexity OK
	public void reindex(@Nonnull PersistentBean beanToReindex)
	throws Exception {
		TextExtractor extractor = null; // lazily instantiated
		BeanContent content = new BeanContent(beanToReindex);
		Map<String, String> properties = content.getProperties();
		Customer customer = user.getCustomer();
		Module module = customer.getModule(beanToReindex.getBizModule());
		Document document = module.getDocument(customer, beanToReindex.getBizDocument());
		for (Attribute attribute : document.getAllAttributes(customer)) {
			if (attribute instanceof Field field) {
				AttributeType type = attribute.getAttributeType();
				IndexType index = field.getIndex();
				if (IndexType.textual.equals(index) || IndexType.both.equals(index)) {
					String fieldName = field.getName();
					String value = BindUtil.getDisplay(customer, beanToReindex, fieldName);
					if (AttributeType.markup.equals(type)) {
						if (extractor == null) {
							extractor = EXT.getAddInManager().getExtension(TextExtractor.class);
						}
						if (extractor != null) {
							value = extractor.extractTextFromMarkup(value);
						}
					}
					value = Util.processStringValue(value);
					if (value != null) {
						properties.put(fieldName, value);
					}
				}
			}
		}

		if (properties.isEmpty()) {
			removeBeanContent(beanToReindex);
		}
		else {
			putBeanContent(content);
		}
	}

	/**
	 * Index updated bean properties during persistence events.
	 *
	 * @param beanToIndex The bean being indexed.
	 * @param propertyNames Hibernate property names.
	 * @param propertyTypes Hibernate property types.
	 * @param oldState Old property state (null for inserts).
	 * @param state Current property state.
	 * @throws Exception If indexing or content storage fails.
	 */
	@SuppressWarnings("java:S3776") // Complexity OK
	public void index(@Nonnull PersistentBean beanToIndex,
						@Nonnull String[] propertyNames,
						@Nonnull Type[] propertyTypes,
						@Nullable Object[] oldState,
						@Nonnull Object[] state)
	throws Exception {
		BeanContent content = new BeanContent(beanToIndex);
		Map<String, String> properties = content.getProperties();
		Customer customer = user.getCustomer();
		Module module = customer.getModule(beanToIndex.getBizModule());
		Document document = module.getDocument(customer, beanToIndex.getBizDocument());
		TextExtractor extractor = null; // lazily instantiated

		for (int i = 0, l = propertyNames.length; i < l; i++) {
			String propertyName = propertyNames[i];

			// NB use getMetaForBinding() to ensure that base document attributes are also retrieved
			TargetMetaData target = Binder.getMetaDataForBinding(customer, module, document, propertyName);
			Attribute attribute = target.getAttribute();
			if (attribute instanceof Field field) {
				AttributeType type = field.getAttributeType();
				IndexType index = field.getIndex();
				if (IndexType.textual.equals(index) || IndexType.both.equals(index)) {
					if (oldState != null) { // an update
						if (! propertyTypes[i].isEqual(state[i], oldState[i])) {
							String value = (state[i] == null) ? null : state[i].toString();
							if (value != null) {
								if (AttributeType.markup.equals(type)) {
									if (extractor == null) {
										extractor = EXT.getAddInManager().getExtension(TextExtractor.class);
									}
									if (extractor != null) {
										value = extractor.extractTextFromMarkup(value);
									}
								}
								if (value != null) {
									properties.put(propertyName, value);
								}
							}
						}
					}
					else {
						String value = (state[i] == null) ? null : state[i].toString();
						if (value != null) {
							if (AttributeType.markup.equals(type)) {
								if (extractor == null) {
									extractor = EXT.getAddInManager().getExtension(TextExtractor.class);
								}
								if (extractor != null) {
									value = extractor.extractTextFromMarkup(value);
								}
							}
							if (value != null) {
								properties.put(propertyName, value);
							}
						}
					}
				}
				// Do not remove attachment content here...
				// If the transaction rolls back and we are using a file store content manager
				// the file could be deleted when its not meant to be orphaning the content link.
				// Let Content Garbage Collection pick it up in another thread once committed to the RDBMS.
			}
		}

		if (! properties.isEmpty()) {
			putBeanContent(content);
		}
	}

	// Need the callback because an element removed from a collection will be deleted and only this event will pick it up
	@Override
	@SuppressWarnings("java:S3776") // Complexity OK
	public void preRemove(@Nonnull PersistentBean bean)
	throws Exception {
		final Map<String, Set<Bean>> beansToDelete = deleteContext.isEmpty() ? new TreeMap<>() : deleteContext.peek();

		if (! deleteContext.isEmpty()) { // called within a Persistence.delete() operation 
			// Don't continue if we've already called preDelete on this bean 
			// as it was the argument in a Persistence.delete() call
			Set<Bean> rootBeansToDelete = beansToDelete.get("");
			if (rootBeansToDelete != null) {
				Bean beanToDelete = rootBeansToDelete.stream().findFirst().orElse(null);
				if (bean.equals(beanToDelete)) {
					return;
				}
			}
		}
		
		final Customer customer = user.getCustomer();
		Module module = customer.getModule(bean.getBizModule());
		Document document = module.getDocument(customer, bean.getBizDocument());
		
		// Collect beans to be cascaded
		new CascadeDeleteBeanVisitor() {
			@Override
			public void preDeleteProcessing(@Nonnull Document documentToCascade, @Nonnull Bean beanToCascade) 
			throws Exception {
				add(documentToCascade, beanToCascade);
			}
			
			private void add(@Nonnull Document documentToCascade, @Nonnull Bean beanToCascade) 
			throws Exception {
				String modoc = new StringBuilder(64).append(documentToCascade.getOwningModuleName()).append('.').append(documentToCascade.getName()).toString();
				Set<Bean> theseBeansToDelete = beansToDelete.get(modoc);
				if (theseBeansToDelete == null) {
					theseBeansToDelete = new TreeSet<>();
					beansToDelete.put(modoc, theseBeansToDelete);
				}
				theseBeansToDelete.add(beanToCascade);

				// Ensure that this bean is registered against any module.document defined in its base documents too
				Extends inherits = documentToCascade.getExtends();
				if (inherits != null) {
					Document baseDocument = customer.getModule(documentToCascade.getOwningModuleName()).getDocument(customer, inherits.getDocumentName());
					add(baseDocument, beanToCascade);
				}
			}
		}.visit(document, bean, customer);
		
		try {
			CustomerImpl internalCustomer = (CustomerImpl) customer;
			boolean vetoed = internalCustomer.interceptBeforePreDelete(bean);
			if (! vetoed) {
				Bizlet<Bean> bizlet = ((DocumentImpl) document).getBizlet(customer);
				if (bizlet != null) {
					if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info("Entering {}.preDelete: {}",  bizlet.getClass().getName(), bean);
					bizlet.preDelete(bean);
					if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info("Exiting {}.preDelete", bizlet.getClass().getName());
				}
				internalCustomer.interceptAfterPreDelete(bean);
			}

			Set<String> documentsVisited = new TreeSet<>();
			// We should NOT check composed collections/associations here 
			// as they are going to be deleted by hibernate 
			// as a collection.remove() was performed or an association was nulled.
			checkReferentialIntegrityOnDelete(document,
												bean,
												documentsVisited,
												beansToDelete,
												true);
			bean.setBizLock(new OptimisticLock(user.getName(), new Date()));
		}
		catch (ValidationException e) {
			for (Message message : e.getMessages()) {
				ValidationUtil.processMessageBindings(customer, message, bean, bean);
			}
			throw e;
		}
	}

	@Override
	@SuppressWarnings("java:S3776") // Complexity OK
	public void postRemove(@Nonnull PersistentBean bean)
	throws Exception {
		final Customer customer = user.getCustomer();
		final Module module = customer.getModule(bean.getBizModule());
		final Document document = module.getDocument(customer, bean.getBizDocument());

		// check we are not calling postRemove from delete operation
		final Map<String, Set<Bean>> beansToDelete = deleteContext.isEmpty() ? new TreeMap<>() : deleteContext.peek();
		if (! deleteContext.isEmpty()) { // called within a Persistence.delete() operation 
			// Don't continue if we've already called preDelete on this bean 
			// as it was the argument in a Persistence.delete() call
			Set<Bean> rootBeansToDelete = beansToDelete.get("");
			if (rootBeansToDelete != null) {
				Bean beanToDelete = rootBeansToDelete.stream().findFirst().orElse(null);
				if (bean.equals(beanToDelete)) {
					// remove content and unique constraints state but don't call Bizlet.postDelete()
					try {
						removeBeanContent(bean);
					}
					finally {
						removeInsertedUniqueConstraintState(customer, document, bean);
					}
					return;
				}
			}
		}

		// call Bizlet.postDelete() and then remove content
		try {
			final CustomerImpl internalCustomer = (CustomerImpl) customer;
			boolean vetoed = internalCustomer.interceptBeforePostDelete(bean);
			if (! vetoed) {
				Bizlet<Bean> bizlet = ((DocumentImpl) document).getBizlet(customer);
				if (bizlet != null) {
					if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info("Entering {}.postDelete: {}", bizlet.getClass().getName(), bean);
					bizlet.postDelete(bean);
					if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info("Exiting {}.postDelete", bizlet.getClass().getName());
				}
				internalCustomer.interceptAfterPostDelete(bean);
			}
		}
		catch (ValidationException e) {
			for (Message message : e.getMessages()) {
				ValidationUtil.processMessageBindings(customer, message, bean, bean);
			}
			throw e;
		}

		// remove content and unique constraint state
		try {
			removeBeanContent(bean);
		}
		finally {
			removeInsertedUniqueConstraintState(customer, document, bean);
		}
	}
	
	@SuppressWarnings("java:S3776") // Complexity OK
	private void removeInsertedUniqueConstraintState(@Nonnull Customer customer, @Nonnull Document document, @Nonnull Bean bean) {
// TODO - Work the dynamic something in here - remove the short-circuit on dynamic
if (document.isDynamic()) return;

		Document currentDocument = document;
		Extends currentExtends = null;
		do {
			final String currentOwningModuleName = currentDocument.getOwningModuleName();
			final Module currentOwningModule = customer.getModule(currentOwningModuleName);
			final String currentDocumentName = currentDocument.getName();

			for (UniqueConstraint constraint : currentDocument.getUniqueConstraints()) {
				DocumentScope scope = constraint.getScope();
				
				// Don't check for unique constraint state if any of the parameters are null
				boolean nullParameter = false;

				// Calculate a hash of the unique key
				StringBuilder uniqueKey = new StringBuilder(128);
				uniqueKey.append(currentOwningModuleName).append('|').append(currentDocumentName).append('|');
				if (DocumentScope.customer.equals(scope)) {
					uniqueKey.append(bean.getBizCustomer()).append('|');
				}
				else if (DocumentScope.dataGroup.equals(scope)) {
					uniqueKey.append(bean.getBizCustomer()).append('|');
					uniqueKey.append(bean.getBizDataGroupId()).append('|');
				}
				else if (DocumentScope.user.equals(scope)) {
					uniqueKey.append(bean.getBizCustomer()).append('|');
					uniqueKey.append(bean.getBizDataGroupId()).append('|');
					uniqueKey.append(bean.getBizUserId()).append('|');
				}
				uniqueKey.append(constraint.getName()).append('|');
				for (String fieldName : constraint.getFieldNames()) {
					Object constraintFieldValue = null;
					try {
						constraintFieldValue = BindUtil.get(bean, fieldName);
					}
					catch (Exception e) {
						throw new DomainException(e);
					}
					
					// Don't do the constraint check if any query parameter is null
					if (constraintFieldValue == null) {
						nullParameter = true;
						break; // stop checking the field names of this constraint
					}
					uniqueKey.append(constraintFieldValue.toString()).append('|');
				}
				if (nullParameter) {
					continue; // iterate to next constraint
				}
				String hash = DigestUtils.sha256Hex(uniqueKey.toString());

				// if the hash is present, remove it and delete it from ADM_Uniqueness
				if (uniqueHashes.remove(hash)) {
					final Persistent persistent = new Persistent();
					persistent.setName(UniquenessEntity.TABLE_NAME);
					String persistentIdentifier = persistent.getPersistentIdentifier();
					StringBuilder sql = new StringBuilder(64);
					sql.append("delete from ").append(persistentIdentifier);
					sql.append(WHERE_SQL).append(UniquenessEntity.HASH_COLUMN_NAME).append(" = :").append(UniquenessEntity.HASH_COLUMN_NAME);
					newSQL(sql.toString()).putParameter(UniquenessEntity.HASH_COLUMN_NAME, hash, false).execute();
				}
			}

			// Process the extension document if applicable
			currentExtends = currentDocument.getExtends();
			if (currentExtends != null) {
				currentDocument = currentOwningModule.getDocument(customer, currentExtends.getDocumentName());
			}
		}
		while (currentExtends != null);
	}

	@SuppressWarnings("resource") // connection lifecycle remains owned by the underlying session
	public final @Nonnull Connection getConnection() {
/*
Maybe use this...
public void doWorkOnConnection(Session session) {
  session.doWork(new Work() {
    public void execute(Connection connection) throws SQLException {
      //use the connection here...
    }
  });
}
*/
		return ((SessionImpl) session).connection();
	}
	
	private static final Integer NEW_VERSION = Integer.valueOf(0);
	
	/**
	 * {@inheritDoc}
	 */
	@Override
	@SuppressWarnings({"java:S3776", "java:S6541"}) // complexity OK
	public void upsertBeanTuple(@Nonnull PersistentBean bean) {
		CustomerImpl customer = (CustomerImpl) user.getCustomer();
		Module module = customer.getModule(bean.getBizModule());
		Document document = module.getDocument(customer, bean.getBizDocument());
		if (! document.isPersistable()) {
			throw new MetaDataException(DOCUMENT_PREFIX + module.getName() + '.' + document.getName() + IS_NOT_PERSISTABLE);
		}
		@SuppressWarnings("null") // tested above
		String persistentIdentifier = document.getPersistent().getPersistentIdentifier();
		
		String parentDocumentName = document.getParentDocumentName();
		String bizDiscriminator = null;
		StringBuilder query = new StringBuilder(256);

		// Get all attributes that are required for the table backing this document
		// including any single or mapped inheritance
		List<Attribute> attributes = new ArrayList<>(document.getAttributes());
		Document baseDocument = document;
		Extends inherits = document.getExtends();
		while (inherits != null) {
			Module baseModule = customer.getModule(baseDocument.getOwningModuleName());
			baseDocument = baseModule.getDocument(customer, inherits.getDocumentName());
			Persistent basePersistent = baseDocument.getPersistent();
			if (basePersistent != null) {
				ExtensionStrategy baseStrategy = basePersistent.getStrategy();
				if (ExtensionStrategy.single.equals(baseStrategy) || ExtensionStrategy.mapped.equals(baseStrategy)) {
					attributes.addAll(baseDocument.getAttributes());
				}
			}
			inherits = baseDocument.getExtends();
		}

		// now get on with the upsert
		
		if (bean.isPersisted()) { // update an existing row
			query.append("update ").append(persistentIdentifier).append(" set ");
			query.append(PersistentBean.VERSION_NAME).append('=').append(PersistentBean.VERSION_NAME).append("+1");
			query.append(',').append(PersistentBean.LOCK_NAME).append("=:").append(PersistentBean.LOCK_NAME);
			query.append(',').append(PersistentBean.FLAG_COMMENT_NAME).append("=:").append(PersistentBean.FLAG_COMMENT_NAME);
			query.append(',').append(Bean.CUSTOMER_NAME).append("=:").append(Bean.CUSTOMER_NAME);
			query.append(',').append(Bean.DATA_GROUP_ID).append("=:").append(Bean.DATA_GROUP_ID);
			query.append(',').append(Bean.USER_ID).append("=:").append(Bean.USER_ID);
			query.append(',').append(Bean.BIZ_KEY).append("=:").append(Bean.BIZ_KEY);
			if (parentDocumentName != null) {
				if (parentDocumentName.equals(document.getName())) {
					query.append(',').append(HierarchicalBean.PARENT_ID).append("=:").append(HierarchicalBean.PARENT_ID);
				}
				else {
					query.append(',').append(ChildBean.CHILD_PARENT_ID).append("=:").append(ChildBean.CHILD_PARENT_ID);
				}
			}

			for (Attribute attribute : attributes) {
				if (! attribute.isPersistent()) {
					continue;
				}

				String attributeName = attribute.getName();
				if (Bean.BIZ_KEY.equals(attributeName)) {
					continue;
				}
				else if (attribute instanceof Association association) {
					// Exclude embedded associations
					if (association.getType() != AssociationType.embedded) {
						query.append(',').append(attributeName).append("_id=:").append(attributeName).append(ID_COLUMN_SUFFIX);

						// If this is an arc, add the type column to the insert
						Document referencedDocument = BindUtil.getRelatedDocument(customer, module, document, association);
						Persistent referencedPersistent = referencedDocument.getPersistent();
						if ((referencedPersistent != null) && referencedPersistent.isPolymorphicallyMapped()) {
							query.append(',').append(attributeName).append("_type=:").append(attributeName).append(TYPE_COLUMN_SUFFIX);
						}
					}
				}
				else if (attribute instanceof Field) {
					query.append(',').append(attributeName).append("=:").append(attributeName);
				}
			}

			query.append(WHERE_SQL).append(Bean.DOCUMENT_ID).append("=:").append(Bean.DOCUMENT_ID);
		}
		else { // insert a new row
			// Add the built ins
			StringBuilder columns = new StringBuilder(128);
			columns.append(Bean.DOCUMENT_ID).append(',').append(PersistentBean.VERSION_NAME).append(',');
			columns.append(PersistentBean.LOCK_NAME).append(',').append(Bean.BIZ_KEY).append(',').append(PersistentBean.FLAG_COMMENT_NAME).append(',');
			columns.append(Bean.CUSTOMER_NAME).append(',').append(Bean.DATA_GROUP_ID).append(',').append(Bean.USER_ID);
			StringBuilder values = new StringBuilder(128);
			values.append(':').append(Bean.DOCUMENT_ID).append(",:").append(PersistentBean.VERSION_NAME).append(",:");
			values.append(PersistentBean.LOCK_NAME).append(",:").append(Bean.BIZ_KEY).append(",:").append(PersistentBean.FLAG_COMMENT_NAME).append(",:");
			values.append(Bean.CUSTOMER_NAME).append(",:").append(Bean.DATA_GROUP_ID).append(",:").append(Bean.USER_ID);

			// Add parent if required
			if (parentDocumentName != null) {
				if (parentDocumentName.equals(document.getName())) {
					columns.append(',').append(HierarchicalBean.PARENT_ID);
					values.append(",:").append(HierarchicalBean.PARENT_ID);
				}
				else {
					columns.append(',').append(ChildBean.CHILD_PARENT_ID);
					values.append(",:").append(ChildBean.CHILD_PARENT_ID);
				}
			}
			
			// Add bizDiscriminator if required
			Persistent persistent = document.getPersistent();
			if (persistent != null) {
				if (ExtensionStrategy.single.equals(persistent.getStrategy())) {
					bizDiscriminator = persistent.getDiscriminator();
					if (bizDiscriminator == null) {
						bizDiscriminator = new StringBuilder(64).append(module.getName()).append(document.getName()).toString();
					}
					columns.append(',').append(PersistentBean.DISCRIMINATOR_NAME);
					values.append(",:").append(PersistentBean.DISCRIMINATOR_NAME);
				}
			}
					
			// Add fields and associations
			for (Attribute attribute : attributes) {
				if (! attribute.isPersistent()) {
					continue;
				}

				String attributeName = attribute.getName();
				if (Bean.BIZ_KEY.equals(attributeName)) {
					continue;
				}
				else if (attribute instanceof Association association) {
					// Exclude embedded associations
					if (association.getType() != AssociationType.embedded) {
						columns.append(',').append(attributeName).append(ID_COLUMN_SUFFIX);
						values.append(",:").append(attributeName).append(ID_COLUMN_SUFFIX);
	
						// If this is an arc, add the type column to the insert
						Document referencedDocument = BindUtil.getRelatedDocument(customer, module, document, association);
						Persistent referencedPersistent = referencedDocument.getPersistent();
						if ((referencedPersistent != null) && referencedPersistent.isPolymorphicallyMapped()) {
							columns.append(',').append(attributeName).append(TYPE_COLUMN_SUFFIX);
							values.append(",:").append(attributeName).append(TYPE_COLUMN_SUFFIX);
						}
					}
				}
				else if (attribute instanceof Field) {
					columns.append(',').append(attributeName);
					values.append(",:").append(attributeName);
				}
			}

			// build the query
			query.append(" insert into ").append(persistentIdentifier).append(" (");
			query.append(columns).append(") values (").append(values).append(')');
		}

		// bind the built in parameters
		SQL sql = newSQL(query.toString());
		sql.putParameter(Bean.DOCUMENT_ID, bean.getBizId(), false);
		bean.setBizLock(new OptimisticLock(user.getName(), new Date()));
		sql.putParameter(PersistentBean.LOCK_NAME, bean.getBizLock().toString(), false);
		if (! bean.isPersisted()) {
			sql.putParameter(PersistentBean.VERSION_NAME, NEW_VERSION);
		}
		sql.putParameter(PersistentBean.FLAG_COMMENT_NAME, bean.getBizFlagComment(), true);
		sql.putParameter(Bean.CUSTOMER_NAME, bean.getBizCustomer(), false);
		sql.putParameter(Bean.DATA_GROUP_ID, bean.getBizDataGroupId(), false);
		sql.putParameter(Bean.USER_ID, bean.getBizUserId(), false);
		sql.putParameter(Bean.BIZ_KEY, Util.processStringValue(bean.getBizKey()), false);

		// Bind parent if required
		if (parentDocumentName != null) {
			if (parentDocumentName.equals(document.getName())) {
				sql.putParameter(HierarchicalBean.PARENT_ID, ((HierarchicalBean<?>) bean).getBizParentId(), false);
			}
			else {
				Bean parent = ((ChildBean<?>) bean).getParent();
				sql.putParameter(ChildBean.CHILD_PARENT_ID, (parent == null) ? null : parent.getBizId(), false);
			}
		}

		// Bind discriminator if required
		if (bizDiscriminator != null) {
			sql.putParameter(PersistentBean.DISCRIMINATOR_NAME, bizDiscriminator, false);
		}
		
		// Bind fields and associations
		for (Attribute attribute : attributes) {
			if (! attribute.isPersistent()) {
				continue;
			}
			String attributeName = attribute.getName();
			if (Bean.BIZ_KEY.equals(attributeName)) {
				continue;
			}

			try {
				if (attribute instanceof Association association) {
					// Exclude embedded associations
					if (association.getType() != AssociationType.embedded) {
						String columnName = new StringBuilder(64).append(attributeName).append(ID_COLUMN_SUFFIX).toString();
						String binding = new StringBuilder(64).append(attributeName).append('.').append(Bean.DOCUMENT_ID).toString();
						sql.putParameter(columnName, (String) BindUtil.get(bean, binding), false);
	
						// If this is an arc, add the type column to the insert
						Document referencedDocument = BindUtil.getRelatedDocument(customer, module, document, association);
						Persistent referencedPersistent = referencedDocument.getPersistent();
						if ((referencedPersistent != null) && referencedPersistent.isPolymorphicallyMapped()) {
							columnName = new StringBuilder(64).append(attributeName).append(TYPE_COLUMN_SUFFIX).toString();
							Bean referencedBean = (Bean) BindUtil.get(bean, attributeName);
							String value = null;
							if (referencedBean != null) {
								value = new StringBuilder(64).append(referencedBean.getBizModule()).append('.').append(referencedBean.getBizDocument()).toString();
							}
							sql.putParameter(columnName, value, false);
						}
					}
				}
				else if (attribute instanceof Enumeration) {
					org.skyve.domain.types.Enumeration value = (org.skyve.domain.types.Enumeration) BindUtil.get(bean, attributeName);
					sql.putParameter(attributeName, value);
				}
				else if (attribute instanceof Field) {
					List<DomainValue> domainValues = null;
					DomainType domainType = attribute.getDomainType();
					if (domainType != null) {
						domainValues = ((DocumentImpl) document).getDomainValues(customer, domainType, attribute, bean, true);
					}
					Object value = BindUtil.get(bean, attributeName);
					if (domainValues != null) {
						for (DomainValue domainValue : domainValues) {
							if (domainValue.getLocalisedDescription().equals(value)) {
								value = domainValue.getCode();
								break;
							}
						}
					}
					sql.putParameter(attributeName, value, attribute.getAttributeType());
				}
			}
			catch (Exception e) {
				throw new DomainException("Could not grab the value in attribute " + attributeName +
											FROM_BEAN + bean, e);
			}
		}

		// execute it
		sql.execute();
		
		// Set the bizVersion appropriately, if the upsert was successful
		Integer bizVersion = bean.getBizVersion();
		bean.setBizVersion((bizVersion == null) ? NEW_VERSION : Integer.valueOf(bizVersion.intValue() + 1));
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public void upsertCollectionTuples(@Nonnull PersistentBean owningBean, @Nonnull String collectionName) {
		Customer customer = user.getCustomer();
		Module module = customer.getModule(owningBean.getBizModule());
		Document document = module.getDocument(customer, owningBean.getBizDocument());
		if (! document.isPersistable()) {
			throw new MetaDataException(DOCUMENT_PREFIX + module.getName() + '.' + document.getName() + IS_NOT_PERSISTABLE);
		}
		@SuppressWarnings("null") // tested above
		String persistentIdentifier = document.getPersistent().getPersistentIdentifier();
		
		StringBuilder query = new StringBuilder(256);

		List<PersistentBean> elementBeans = null;
		try {
			@SuppressWarnings("unchecked")
			List<PersistentBean> list = (List<PersistentBean>) BindUtil.get(owningBean, collectionName);
			elementBeans = list;
		}
		catch (Exception e) {
			throw new DomainException("Could not get collection " + collectionName + 
										FROM_BEAN + owningBean, e);
		}
		
		if (elementBeans != null) {
			for (Bean elementBean : elementBeans) {
				query.append("select * from ").append(persistentIdentifier).append('_').append(collectionName);
				query.append(WHERE_SQL).append(PersistentBean.OWNER_COLUMN_NAME).append("=:");
				query.append(PersistentBean.OWNER_COLUMN_NAME).append(AND_SQL).append(PersistentBean.ELEMENT_COLUMN_NAME);
				query.append("=:").append(PersistentBean.ELEMENT_COLUMN_NAME);
	
				SQL sql = newSQL(query.toString());
				sql.putParameter(PersistentBean.OWNER_COLUMN_NAME, owningBean.getBizId(), false);
				sql.putParameter(PersistentBean.ELEMENT_COLUMN_NAME, elementBean.getBizId(), false);
	
				boolean notExists = sql.tupleResults().isEmpty();
				query.setLength(0);
				if (notExists) {
					query.append(INSERT_INTO_SQL).append(persistentIdentifier).append('_').append(collectionName);
					query.append(" (").append(PersistentBean.OWNER_COLUMN_NAME).append(',').append(PersistentBean.ELEMENT_COLUMN_NAME);
					query.append(VALUES_SQL).append(PersistentBean.OWNER_COLUMN_NAME).append(",:");
					query.append(PersistentBean.ELEMENT_COLUMN_NAME).append(')');
	
					sql = newSQL(query.toString());
					sql.putParameter(PersistentBean.OWNER_COLUMN_NAME, owningBean.getBizId(), false);
					sql.putParameter(PersistentBean.ELEMENT_COLUMN_NAME, elementBean.getBizId(), false);
	
					sql.execute();
					query.setLength(0);
				}
			}
		}
	}
	
	/**
	 * {@inheritDoc}
	 */
	@Override
	public void insertCollectionTuples(@Nonnull PersistentBean owningBean, @Nonnull String collectionName) {
		Customer customer = user.getCustomer();
		Module module = customer.getModule(owningBean.getBizModule());
		Document document = module.getDocument(customer, owningBean.getBizDocument());
		if (! document.isPersistable()) {
			throw new MetaDataException(DOCUMENT_PREFIX + module.getName() + '.' + document.getName() + IS_NOT_PERSISTABLE);
		}
		@SuppressWarnings("null") // tested above
		String persistentIdentifier = document.getPersistent().getPersistentIdentifier();
		StringBuilder query = new StringBuilder(256);
		query.append(INSERT_INTO_SQL).append(persistentIdentifier).append('_').append(collectionName);
		query.append(" (").append(PersistentBean.OWNER_COLUMN_NAME).append(',').append(PersistentBean.ELEMENT_COLUMN_NAME);
		query.append(VALUES_SQL).append(PersistentBean.OWNER_COLUMN_NAME).append(",:");
		query.append(PersistentBean.ELEMENT_COLUMN_NAME).append(')');

		List<PersistentBean> elementBeans = null;
		try {
			@SuppressWarnings("unchecked")
			List<PersistentBean> list = (List<PersistentBean>) BindUtil.get(owningBean, collectionName);
			elementBeans = list;
		}
		catch (Exception e) {
			throw new DomainException("Could not get collection " + collectionName + 
										FROM_BEAN + owningBean, e);
		}
		
		if (elementBeans != null) {
			for (Bean elementBean : elementBeans) {
				SQL sql = newSQL(query.toString());
				sql.putParameter(PersistentBean.OWNER_COLUMN_NAME, owningBean.getBizId(), false);
				sql.putParameter(PersistentBean.ELEMENT_COLUMN_NAME, elementBean.getBizId(), false);
	
				sql.execute();
			}
		}
	}

	@Override
	public final @Nonnull EntityManager getEntityManager() {
		return em;
	}
	
	/**
	 * In case of emergency, break glass
	 */
	public final @Nonnull Session getSession() {
		return session;
	}

	/**
	 * Create a new SQL wrapper for the given query string.
	 *
	 * @param query The SQL query.
	 * @return The SQL wrapper.
	 */
	@Override
	public @Nonnull SQL newSQL(@Nonnull String query) {
		return new HibernateSQL(query, this);
	}

	/**
	 * Create a new named SQL wrapper defined in the module.
	 *
	 * @param moduleName The module name.
	 * @param queryName The named SQL definition.
	 * @return The SQL wrapper.
	 */
	@Override
	public @Nonnull SQL newNamedSQL(@Nonnull String moduleName, @Nonnull String queryName) {
		Module module = user.getCustomer().getModule(moduleName);
		SQLDefinition sql = module.getNullSafeSQL(queryName);
		HibernateSQL result = new HibernateSQL(sql.getQuery(), this);
		result.setTimeoutInSeconds(sql.getTimeoutInSeconds());
		return result;
	}

	/**
	 * Create a new named BizQL wrapper defined in the module.
	 *
	 * @param module The module.
	 * @param queryName The named BizQL definition.
	 * @return The BizQL wrapper.
	 */
	@Override
	public @Nonnull SQL newNamedSQL(@Nonnull Module module, @Nonnull String queryName) {
		SQLDefinition sql = module.getNullSafeSQL(queryName);
		HibernateSQL result = new HibernateSQL(sql.getQuery(), this);
		result.setTimeoutInSeconds(sql.getTimeoutInSeconds());
		return result;
	}

	/**
	 * Create a new SQL wrapper with module/document context.
	 *
	 * @param moduleName The module name.
	 * @param documentName The document name.
	 * @param query The SQL query.
	 * @return The SQL wrapper.
	 */
	@Override
	public @Nonnull SQL newSQL(@Nonnull String moduleName, @Nonnull String documentName, @Nonnull String query) {
		return new HibernateSQL(moduleName, documentName, query, this);
	}

	/**
	 * Create a new SQL wrapper for a document context.
	 *
	 * @param document The document metadata.
	 * @param query The SQL query.
	 * @return The SQL wrapper.
	 */
	@Override
	public @Nonnull SQL newSQL(@Nonnull Document document, @Nonnull String query) {
		return new HibernateSQL(document, query, this);
	}

	/**
	 * Create a new named SQL wrapper with module/document context.
	 *
	 * @param moduleName The module name.
	 * @param documentName The document name.
	 * @param queryName The named SQL definition.
	 * @return The SQL wrapper.
	 */
	@Override
	public @Nonnull SQL newNamedSQL(@Nonnull String moduleName, @Nonnull String documentName, @Nonnull String queryName) {
		Module module = user.getCustomer().getModule(moduleName);
		SQLDefinition sql = module.getNullSafeSQL(queryName);
		HibernateSQL result = new HibernateSQL(moduleName, documentName, sql.getQuery(), this);
		result.setTimeoutInSeconds(sql.getTimeoutInSeconds());
		return result;
	}

	/**
	 * Create a new named SQL wrapper for a document.
	 *
	 * @param document The document metadata.
	 * @param queryName The named SQL definition.
	 * @return The SQL wrapper.
	 */
	@Override
	public @Nonnull SQL newNamedSQL(@Nonnull Document document, @Nonnull String queryName) {
		Module module = user.getCustomer().getModule(document.getOwningModuleName());
		SQLDefinition sql = module.getNullSafeSQL(queryName);
		HibernateSQL result = new HibernateSQL(document, sql.getQuery(), this);
		result.setTimeoutInSeconds(sql.getTimeoutInSeconds());
		return result;
	}

	/**
	 * Create a new BizQL wrapper for the given query string.
	 *
	 * @param query The BizQL query.
	 * @return The BizQL wrapper.
	 */
	@Override
	public @Nonnull BizQL newBizQL(@Nonnull String query) {
		return new HibernateBizQL(query, this);
	}

	/**
	 * Create a new named BizQL wrapper defined in the module.
	 *
	 * @param moduleName The module name.
	 * @param queryName The named BizQL definition.
	 * @return The BizQL wrapper.
	 */
	@Override
	public @Nonnull BizQL newNamedBizQL(@Nonnull String moduleName, @Nonnull String queryName) {
		Module module = user.getCustomer().getModule(moduleName);
		BizQLDefinition bizql = module.getNullSafeBizQL(queryName);
		HibernateBizQL result = new HibernateBizQL(bizql.getQuery(), this);
		result.setTimeoutInSeconds(bizql.getTimeoutInSeconds());
		return result;
	}

	/**
	 * Create a new named BizQL wrapper defined in the module.
	 *
	 * @param module The module.
	 * @param queryName The named BizQL definition.
	 * @return The BizQL wrapper.
	 */
	@Override
	public @Nonnull BizQL newNamedBizQL(@Nonnull Module module, @Nonnull String queryName) {
		BizQLDefinition bizql = module.getNullSafeBizQL(queryName);
		HibernateBizQL result = new HibernateBizQL(bizql.getQuery(), this);
		result.setTimeoutInSeconds(bizql.getTimeoutInSeconds());
		return result;
	}

	/**
	 * Construct a named document query from module metadata.
	 *
	 * @param moduleName The module name.
	 * @param queryName The named query.
	 * @return The document query instance.
	 */
	@Override
	public @Nonnull DocumentQuery newNamedDocumentQuery(@Nonnull String moduleName, @Nonnull String queryName) {
		Module module = user.getCustomer().getModule(moduleName);
		MetaDataQueryDefinition query = module.getNullSafeMetaDataQuery(queryName);
		return query.constructDocumentQuery(null, null);
	}

	/**
	 * Construct a named document query from module metadata.
	 *
	 * @param module The module.
	 * @param queryName The named query.
	 * @return The document query instance.
	 */
	@Override
	public @Nonnull DocumentQuery newNamedDocumentQuery(@Nonnull Module module, @Nonnull String queryName) {
		MetaDataQueryDefinition query = module.getNullSafeMetaDataQuery(queryName);
		return query.constructDocumentQuery(null, null);
	}

	/**
	 * Create a document query for a document.
	 *
	 * @param document The document metadata.
	 * @return The document query instance.
	 */
	@Override
	public @Nonnull DocumentQuery newDocumentQuery(@Nonnull Document document) {
		return new HibernateDocumentQuery(document, this);
	}

	/**
	 * Create a document query for a module/document.
	 *
	 * @param moduleName The module name.
	 * @param documentName The document name.
	 * @return The document query instance.
	 */
	@Override
	public @Nonnull DocumentQuery newDocumentQuery(@Nonnull String moduleName, @Nonnull String documentName) {
		return new HibernateDocumentQuery(moduleName, documentName, this);
	}

	/**
	 * Create a document query with explicit clauses.
	 *
	 * @param document The document metadata.
	 * @param fromClause The query from clause.
	 * @param filterClause The query filter clause.
	 * @param groupClause The query group clause.
	 * @param orderClause The query order clause.
	 * @return The document query instance.
	 */
	@Override
	public @Nonnull DocumentQuery newDocumentQuery(@Nonnull Document document, @Nullable String fromClause, @Nullable String filterClause, @Nullable String groupClause, @Nullable String orderClause) {
		return new HibernateDocumentQuery(document, fromClause, filterClause, groupClause, orderClause, this);
	}

	/**
	 * Create a document query from a query-by-example bean.
	 *
	 * @param queryByExampleBean The query-by-example bean.
	 * @return The document query instance.
	 */
	@Override
	public @Nonnull DocumentQuery newDocumentQuery(@Nonnull Bean queryByExampleBean) {
		return new HibernateDocumentQuery(queryByExampleBean, this);
	}
}
