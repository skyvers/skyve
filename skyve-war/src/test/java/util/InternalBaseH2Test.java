package util;

import java.io.File;
import java.io.IOException;
import java.util.TreeMap;
import java.util.UUID;

import org.jboss.weld.environment.se.Weld;
import org.skyve.EXT;
import org.skyve.cache.AgentConversationCacheConfig;
import org.skyve.cache.ConversationCacheConfig;
import org.skyve.cache.GeoIPCacheConfig;
import org.skyve.cache.SessionCacheConfig;
import org.skyve.impl.cdi.SkyveCDIProducer;
import org.skyve.impl.agent.AgentServiceStaticSingleton;
import org.skyve.impl.agent.TaskRunnerStaticSingleton;
import org.skyve.impl.cockpit.CockpitStaticSingleton;
import org.skyve.impl.content.AbstractContentManager;
import org.skyve.impl.content.NoOpContentManager;
import org.skyve.impl.dialog.DialogsStaticSingleton;
import org.skyve.impl.domain.number.NumberGeneratorStaticSingleton;
import org.skyve.impl.geoip.GeoIPServiceStaticSingleton;
import org.skyve.impl.job.JobSchedulerStaticSingleton;
import org.skyve.impl.job.MockJobScheduler;
import org.skyve.impl.mail.MailServiceStaticSingleton;
import org.skyve.impl.mail.NoOpMailService;
import org.skyve.impl.metadata.controller.CustomisationsStaticSingleton;
import org.skyve.impl.metadata.repository.DefaultRepository;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.user.SuperUser;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.persistence.RDBMSDynamicPersistence;
import org.skyve.impl.persistence.hibernate.HibernateContentPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.AbstractWebContext;
import org.skyve.impl.web.service.agent.DefaultAgentService;
import org.skyve.impl.web.service.agent.DefaultTaskRunner;
import org.skyve.impl.web.service.smartclient.SmartClientWebContext;
import org.skyve.metadata.model.document.SingletonCachedBizlet;
import org.skyve.persistence.DataStore;
import org.skyve.util.DataBuilder;
import org.skyve.util.FileUtil;
import org.skyve.util.test.SkyveFixture.FixtureType;
import org.springframework.mock.web.MockHttpServletRequest;
import org.springframework.mock.web.MockServletContext;

import jakarta.enterprise.inject.spi.CDI;
import jakarta.servlet.http.HttpServletRequest;
import modules.admin.Group.GroupExtension;
import modules.admin.User.UserExtension;
import modules.admin.User.UserService;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.User;

/**
 * Common extension point for Junit 4 and 5 Abstract H2 Tests.
 * Note:- The skyve maven AssembleMojo uses skyve-ext MavenSkyveProject.copySkyveTestFiles()
 * to substitute the appropriate customer name. 
 */
abstract class InternalBaseH2Test {
	protected static final String USER = "TestUser";
	protected static final String PASSWORD = "TestPassword0!";
	// This value is substituted in AssembleMojo uses MavenSkyveProject.copySkyveTestFiles()
	protected static final String CUSTOMER = "bizhub";

	private static final String DB_DIALECT = "org.skyve.impl.persistence.hibernate.dialect.H2SpatialDialect";
	private static final String DB_DRIVER = "org.h2.Driver";
	private static final String DB_URL = "jdbc:h2:mem:test";
	private static final String DB_UNAME = "user";
	private static final String DB_PWD = "password";
	private static final String CONTENT_DIRECTORY = "./target/test/content/";

	// Add common mocks here
	// @Mock
	// protected WebContext webContext;

	private static Weld weld;

	protected InternalBaseH2Test() {
		// support injected classes in unit tests
		UtilImpl.inject(this);
	}

	/**
	 * Common setup before all tests
	 */
	@SuppressWarnings("resource")
	protected static void internalSetup() {
		// init the cache once
		UtilImpl.CONTENT_DIRECTORY = CONTENT_DIRECTORY + UUID.randomUUID().toString() + "/";

		UtilImpl.CONVERSATION_CACHE = new ConversationCacheConfig(10, 0, 0, 60);
		// room for the agent service's cap of 20 conversations per token, and more
		UtilImpl.AGENT_CONVERSATION_CACHE = new AgentConversationCacheConfig(100, 0, 0, 30);
		UtilImpl.SESSION_CACHE = new SessionCacheConfig(10, 0, 0, 60);
		UtilImpl.GEO_IP_CACHE = new GeoIPCacheConfig(10, 0, 0, 60);
		UtilImpl.FORCE_NON_PERSISTENT_CACHING = true;
		EXT.getCaching().startup();

		// init injection
		weld = new Weld();
		weld.addPackage(true, SkyveCDIProducer.class); // skyve producer
		// For omnifaces to be injected
		weld.addBeanClass(MockHttpServletRequest.class);
		weld.addBeanClass(MockServletContext.class);

		weld.initialize();
	}

	/**
	 * Common tear down after all tests
	 */
	protected static void internalTearDown() throws IOException {
		if (weld != null) {
			weld.shutdown();
		}

		// Note:- Don't shutdown the Cache Manager here as Persistence thread locals have a hold of the hibernate level 2 caches by reference

		// clean up any temporary content directories after shutdown
		File contentDir = new File(UtilImpl.CONTENT_DIRECTORY);
		if (contentDir.exists()) {
			FileUtil.delete(contentDir);
		}
	}

	/**
	 * Common setup before each test
	 */
	protected static void internalBefore() {
		AbstractPersistence.IMPLEMENTATION_CLASS = HibernateContentPersistence.class;
		AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS = RDBMSDynamicPersistence.class;
		AbstractContentManager.IMPLEMENTATION_CLASS = NoOpContentManager.class;
		NumberGeneratorStaticSingleton.setDefault();
		GeoIPServiceStaticSingleton.setDefault();
		CustomisationsStaticSingleton.setDefault();
		// tests run without a request, so answer questions with their positive button; see TestDialogs
		DialogsStaticSingleton.set(new TestDialogs());
		JobSchedulerStaticSingleton.set(new MockJobScheduler());
		// ignore mail in tests; tests that check mail install their own mail service
		MailServiceStaticSingleton.set(new NoOpMailService());
		// the cockpit, as SkyveContextListener installs it; tests that need another install their own
		CockpitStaticSingleton.setDefault();
		// the agent service and its task runner, as SkyveContextListener installs them
		AgentServiceStaticSingleton.set(new DefaultAgentService());
		TaskRunnerStaticSingleton.set(new DefaultTaskRunner());
		UtilImpl.DATA_STORE = new DataStore(DB_DRIVER, DB_URL, DB_UNAME, DB_PWD, DB_DIALECT);
		UtilImpl.DATA_STORES.put("test", UtilImpl.DATA_STORE);
		UtilImpl.DDL_SYNC = true;
		UtilImpl.SQL_TRACE = false;
		UtilImpl.QUERY_TRACE = false;
		UtilImpl.JOB_SCHEDULER = false;
		UtilImpl.SMTP = "localhost";
		UtilImpl.SMTP_SENDER = "noreply@skyve.org";
		UtilImpl.SMTP_TEST_RECIPIENT = "noreceive@skyve.org";
		UtilImpl.SMTP_TEST_BOGUS_SEND = true;
		UtilImpl.CONFIGURATION = new TreeMap<>();

		ProvidedRepositoryFactory.set(new DefaultRepository());
		// Warm up the repository so the customer and its modules are loaded before
		// setUser is called, otherwise SuperUser.getAccessibleModuleNames()
		// silently returns null when the customer metadata hasn't been loaded yet,
		// which causes a NPE in AbstractHibernatePersistence.resetDocumentPermissionScopes().
		ProvidedRepositoryFactory.getNullSafe().getCustomer(CUSTOMER);

		final SuperUser user = new SuperUser();
		user.setCustomerName(CUSTOMER);
		user.setName(USER);
		user.setId(USER);

		final AbstractPersistence persistence = AbstractPersistence.get();
		persistence.setUser(user);
		persistence.begin();

		// create admin user
		if (CDI.current().select(UserService.class).get().currentAdminUser() == null) {
			User adminUser = createAdminUser(user);
			persistence.save(adminUser);
		}
	}

	/**
	 * Common tear down after each test
	 */
	protected static void internalAfter() {
		internalAfter(true);
	}

	/**
	 * Common tear down after each test.
	 * @param close Whether to close and remove the current persistence after rollback.
	 */
	protected static void internalAfter(boolean close) {
		final AbstractPersistence persistence = AbstractPersistence.get();
		persistence.rollback();
		persistence.evictAllCached();
		persistence.evictAllSharedCache();
		if (close) {
			persistence.commit(true);
		}
		SingletonCachedBizlet.dispose();
	}

	/**
	 * Create a new {@link User} which corresponds to the metadata superuser running
	 * as the current persistence user so that requests to currentAdminUser resolve.
	 */
	@SuppressWarnings("null") // a null here fails the test
	private static UserExtension createAdminUser(SuperUser superUser) {
		UserExtension adminUser = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.USER);
		adminUser.setUserName(superUser.getName());
		adminUser.setPassword(EXT.hashPassword(PASSWORD));
		adminUser.setPasswordHistory(null);
		// DataBuilder names groups with random lorem text, and group names are unique, so a test that builds another
		// user could build a group of the same name (about 1 test in 500): use names that lorem text never has
		int groupNumber = 0;
		for (GroupExtension group : adminUser.getGroups()) {
			group.setName("Test admin group " + (++groupNumber));
		}
		// a fixed contact name, as tests that search people by name (the cockpit's directory) would find this user
		// when DataBuilder's random name happened to match their search
		adminUser.getContact().setName("Test Admin");
		superUser.setContactId(adminUser.getContact().getBizId());
		adminUser.setBizId(superUser.getId());
		return adminUser;
	}
	
	/**
	 * Create a WebContext with mock request, response and session objects.
	 * @return	A mock WebContext.
	 */
	protected static AbstractWebContext mockWebContext() {
		HttpServletRequest request = new MockHttpServletRequest();
		request.getSession(true); // establish session
		return new SmartClientWebContext(UUID.randomUUID().toString(), request);
	}
}
