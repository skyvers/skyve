package org.skyve.impl.web;

import static org.hamcrest.MatcherAssert.assertThat;
import static org.hamcrest.Matchers.instanceOf;
import static org.hamcrest.Matchers.is;
import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.io.OutputStream;
import java.lang.reflect.Field;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.nio.file.Files;
import java.nio.file.Path;
import java.sql.Connection;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.skyve.cache.AgentConversationCacheConfig;
import org.skyve.cache.CacheConfig;
import org.skyve.cache.EHCacheConfig;
import org.skyve.cache.HibernateCacheConfig;
import org.skyve.cache.JCacheConfig;
import org.skyve.dataaccess.sql.ConnectionCustomiser;
import org.skyve.dialog.Dialogs;
import org.skyve.dialog.Question;
import org.skyve.domain.number.NumberGenerator;
import org.skyve.impl.dataaccess.sql.ConnectionCustomiserStaticSingleton;
import org.skyve.impl.cockpit.CockpitStaticSingleton;
import org.skyve.impl.cockpit.DefaultCockpit;
import org.skyve.impl.cockpit.InternalCockpit;
import org.skyve.impl.dialog.DefaultDialogs;
import org.skyve.impl.dialog.DialogsStaticSingleton;
import org.skyve.impl.domain.number.NumberGeneratorStaticSingleton;
import org.skyve.impl.geoip.GeoIPServiceStaticSingleton;
import org.skyve.impl.mail.MailServiceStaticSingleton;
import org.skyve.impl.mail.NoOpMailService;
import org.skyve.impl.metadata.controller.CustomisationsStaticSingleton;
import org.skyve.impl.metadata.controller.NoCustomisations;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.repository.task.TaskValidator;
import org.skyve.impl.metadata.view.HorizontalAlignment;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.sms.SMSServiceStaticSingleton;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.filter.ResponseHeaderFilter;
import org.skyve.impl.web.service.agent.DefaultTaskRunner;
import org.skyve.metadata.controller.Customisations;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.user.User;
import org.skyve.persistence.DataStore;
import org.skyve.persistence.DynamicPersistence;
import org.skyve.report.ReportFormat;
import org.skyve.metadata.controller.AllowedMethods;
import org.skyve.util.GeoIPService;
import org.skyve.util.IPGeolocation;
import org.skyve.util.Mail;
import org.skyve.util.MailService;
import org.skyve.util.SMSService;

import jakarta.servlet.FilterRegistration;
import jakarta.servlet.ServletContext;
import jakarta.servlet.ServletContextEvent;

class SkyveContextListenerTest {
	/** The test configuration's state.agentConversations section, with a value for each key that no default gives. */
	private static final String AGENT_CONVERSATIONS_STANZA =
			"\"agentConversations\":{\"heapSizeEntries\":20,\"offHeapSizeMB\":3,\"diskSizeGB\":1,\"expiryTimeMinutes\":30},";

	private final MailService originalMailService = defaultMailService();
	private final String originalMailServiceClass = UtilImpl.SKYVE_MAIL_SERVICE_CLASS;
	private final String originalSmtp = UtilImpl.SMTP;
	private final int originalSmtpPort = UtilImpl.SMTP_PORT;
	private final String originalSmtpUid = UtilImpl.SMTP_UID;
	private final String originalSmtpPwd = UtilImpl.SMTP_PWD;
	private final Map<String, String> originalSmtpProperties = UtilImpl.SMTP_PROPERTIES;
	private final Map<String, String> originalSmtpHeaders = UtilImpl.SMTP_HEADERS;
	private final String originalSmtpSender = UtilImpl.SMTP_SENDER;
	private final String originalSmtpTestRecipient = UtilImpl.SMTP_TEST_RECIPIENT;
	private final boolean originalSmtpTestBogusSend = UtilImpl.SMTP_TEST_BOGUS_SEND;
	private final boolean originalSmtpLogBodyExcerpt = UtilImpl.SMTP_LOG_BODY_EXCERPT;
	private final boolean originalSmtpLogAttachments = UtilImpl.SMTP_LOG_ATTACHMENTS;
	private final long originalSmtpLogAttachmentsMaxBytes = UtilImpl.SMTP_LOG_ATTACHMENTS_MAX_BYTES;
	private final UtilImpl.ArchiveConfig originalArchiveConfig = UtilImpl.ARCHIVE_CONFIG;
	private final String originalCustomer = UtilImpl.CUSTOMER;
	private final String originalSkyveContextRealPath = UtilImpl.SKYVE_CONTEXT_REAL_PATH;
	private final String originalPropertiesFilePath = UtilImpl.PROPERTIES_FILE_PATH;
	private final String originalArchiveName = UtilImpl.ARCHIVE_NAME;
	private final boolean originalDevLoginFilterUsed = UtilImpl.DEV_LOGIN_FILTER_USED;
	private final int originalAccountLockoutThreshold = UtilImpl.ACCOUNT_LOCKOUT_THRESHOLD;
	private final int originalAccountLockoutDurationMultipleInSeconds = UtilImpl.ACCOUNT_LOCKOUT_DURATION_MULTIPLE_IN_SECONDS;

	private static MailService defaultMailService() {
		MailServiceStaticSingleton.setDefault();
		return MailServiceStaticSingleton.get();
	}

	@AfterEach
	void after() {
		MailServiceStaticSingleton.set(originalMailService);
		UtilImpl.SKYVE_MAIL_SERVICE_CLASS = originalMailServiceClass;
		UtilImpl.SMTP = originalSmtp;
		UtilImpl.SMTP_PORT = originalSmtpPort;
		UtilImpl.SMTP_UID = originalSmtpUid;
		UtilImpl.SMTP_PWD = originalSmtpPwd;
		UtilImpl.SMTP_PROPERTIES = originalSmtpProperties;
		UtilImpl.SMTP_HEADERS = originalSmtpHeaders;
		UtilImpl.SMTP_SENDER = originalSmtpSender;
		UtilImpl.SMTP_TEST_RECIPIENT = originalSmtpTestRecipient;
		UtilImpl.SMTP_TEST_BOGUS_SEND = originalSmtpTestBogusSend;
		UtilImpl.SMTP_LOG_BODY_EXCERPT = originalSmtpLogBodyExcerpt;
		UtilImpl.SMTP_LOG_ATTACHMENTS = originalSmtpLogAttachments;
		UtilImpl.SMTP_LOG_ATTACHMENTS_MAX_BYTES = originalSmtpLogAttachmentsMaxBytes;
		UtilImpl.ARCHIVE_CONFIG = originalArchiveConfig;
		UtilImpl.CUSTOMER = originalCustomer;
		UtilImpl.SKYVE_CONTEXT_REAL_PATH = originalSkyveContextRealPath;
		UtilImpl.PROPERTIES_FILE_PATH = originalPropertiesFilePath;
		UtilImpl.ARCHIVE_NAME = originalArchiveName;
		UtilImpl.DEV_LOGIN_FILTER_USED = originalDevLoginFilterUsed;
		UtilImpl.ACCOUNT_LOCKOUT_THRESHOLD = originalAccountLockoutThreshold;
		UtilImpl.ACCOUNT_LOCKOUT_DURATION_MULTIPLE_IN_SECONDS = originalAccountLockoutDurationMultipleInSeconds;
	}

	@Test
	@SuppressWarnings("static-method")
	void testContextInitializedRequiresSecurityHeadersFilter() {
		ServletContextEvent event = mock(ServletContextEvent.class);
		ServletContext context = mock(ServletContext.class);
		when(event.getServletContext()).thenReturn(context);
		when(context.getRealPath("/")).thenReturn("/tmp/skyve-test.war");
		when(context.getInitParameter("PROPERTIES_FILE_PATH")).thenReturn("/tmp/skyve-test.json");
		when(context.getFilterRegistrations()).thenReturn(Map.of());

		SkyveContextListener listener = new SkyveContextListener();
		IllegalStateException e = assertThrows(IllegalStateException.class,
				() -> listener.contextInitialized(event));

		assertThat(e.getMessage(),
				is("A Filter <filter-name>SecurityHeadersFilter</filter-name> of <filter-class>org.skyve.impl.web.filter.ResponseHeaderFilter</filter-class> is required in web.xml."));
	}

	@Test
	@SuppressWarnings("static-method")
	void testCleanupContentDirectoryHandlesEmptyStrings() {
		// setup the test data
		final String test1 = null, test2 = "";

		// perform the method under test
		String result1 = SkyveContextListener.cleanupDirectory(test1);
		String result2 = SkyveContextListener.cleanupDirectory(test2);

		// verify the results
		assertThat(result1, is(test1));
		assertThat(result2, is(test2));
	}

	@Test
	@SuppressWarnings("static-method")
	void testCleanupContentDirectoryAppendsSlash() {
		// setup the test data
		final String test1 = "C:/workspace/content",
				test2 = "C:/workspace/content/",
				test3 = "C:\\workspace\\content",
				test4 = "C:\\workspace\\content\\";
		final String expected = "C:/workspace/content/";

		// perform the method under test
		String result1 = SkyveContextListener.cleanupDirectory(test1);
		String result2 = SkyveContextListener.cleanupDirectory(test2);
		String result3 = SkyveContextListener.cleanupDirectory(test3);
		String result4 = SkyveContextListener.cleanupDirectory(test4);

		// verify the results
		assertThat(result1, is(expected));
		assertThat(result2, is(expected));
		assertThat(result3, is(expected));
		assertThat(result4, is(expected));
	}

	@Test
	@SuppressWarnings("static-method")
	void testCleanupModuleDirectoryHandlesEmptyStrings() {
		// setup the test data
		final String test1 = null, test2 = "";

		// perform the method under test
		String result1 = UtilImpl.cleanupModuleDirectory(test1);
		String result2 = UtilImpl.cleanupModuleDirectory(test2);

		// verify the results
		assertThat(result1, is(test1));
		assertThat(result2, is(test2));
	}
	
	@Test
	@SuppressWarnings("static-method")
	void testCleanupModuleDirectoryAppendsModules() {
		// setup the test data
		final String test1 = "/src/main/java/",
				test2 = "/src/main/java",
				test3 = "\\src\\main\\java\\",
				test4 = "\\src\\main\\java";

		// perform the method under test
		String result1 = UtilImpl.cleanupModuleDirectory(test1);
		String result2 = UtilImpl.cleanupModuleDirectory(test2);
		String result3 = UtilImpl.cleanupModuleDirectory(test3);
		String result4 = UtilImpl.cleanupModuleDirectory(test4);

		// verify the results
		assertThat(result1, is(test1 + "modules/"));
		assertThat(result2, is(test2 + "/modules/"));
		assertThat(result3, is("\\src\\main\\java/modules/"));
		assertThat(result4, is(test4 + "/modules/"));
	}

	@Test
	@SuppressWarnings("static-method")
	void testCleanupModuleDirectoryWithModulesAppendsSlash() {
		// setup the test data
		final String test1 = "/src/main/java/modules",
				test2 = "/src/main/java/modules/",
				test3 = "\\src\\main\\java\\modules",
				test4 = "\\src\\main\\java\\modules\\";

		// perform the method under test
		String result1 = UtilImpl.cleanupModuleDirectory(test1);
		String result2 = UtilImpl.cleanupModuleDirectory(test2);
		String result3 = UtilImpl.cleanupModuleDirectory(test3);
		String result4 = UtilImpl.cleanupModuleDirectory(test4);

		// verify the results
		assertThat(result1, is(test1 + "/"));
		assertThat(result2, is(test2));
		assertThat(result3, is(test3 + "/"));
		assertThat(result4, is("\\src\\main\\java\\modules" + "/"));
	}

	@Test
	@SuppressWarnings("static-method")
	void testConfigureMailServiceAndSmtpAllowsMissingSmtpForNonSMTPMailService() {
		Map<String, Object> properties = new HashMap<>();
		Map<String, Object> factories = new HashMap<>();
		factories.put("mailServiceClass", TestMailService.class.getName());
		Map<String, String> smtpProperties = new HashMap<>();
		smtpProperties.put("smtp.auth", "true");
		Map<String, String> smtpHeaders = new HashMap<>();
		smtpHeaders.put("X-Test", "value");

		UtilImpl.SMTP = "existing.smtp.skyve.org";
		UtilImpl.SMTP_PORT = 2525;
		UtilImpl.SMTP_UID = "existing-user";
		UtilImpl.SMTP_PWD = "existing-pwd";
		UtilImpl.SMTP_PROPERTIES = smtpProperties;
		UtilImpl.SMTP_HEADERS = smtpHeaders;
		UtilImpl.SMTP_SENDER = "existing-sender@skyve.org";
		UtilImpl.SMTP_TEST_RECIPIENT = "existing-recipient@skyve.org";
		UtilImpl.SMTP_TEST_BOGUS_SEND = true;

		SkyveContextListener.configureMailServiceAndSmtp(properties, factories);

		assertThat(MailServiceStaticSingleton.get(), instanceOf(TestMailService.class));
		assertThat(UtilImpl.SMTP, is("existing.smtp.skyve.org"));
		assertEquals(2525, UtilImpl.SMTP_PORT);
		assertThat(UtilImpl.SMTP_UID, is("existing-user"));
		assertThat(UtilImpl.SMTP_PWD, is("existing-pwd"));
		assertThat(UtilImpl.SMTP_PROPERTIES, is(smtpProperties));
		assertThat(UtilImpl.SMTP_HEADERS, is(smtpHeaders));
		assertThat(UtilImpl.SMTP_SENDER, is("existing-sender@skyve.org"));
		assertThat(UtilImpl.SMTP_TEST_RECIPIENT, is("existing-recipient@skyve.org"));
		assertTrue(UtilImpl.SMTP_TEST_BOGUS_SEND);
	}

	@Test
	@SuppressWarnings("static-method")
	void testConfigureMailServiceAndSmtpRequiresSmtpForDefaultSMTPService() {
		Map<String, Object> properties = new HashMap<>();
		Map<String, Object> factories = new HashMap<>();

		assertThrows(IllegalStateException.class, () -> SkyveContextListener.configureMailServiceAndSmtp(properties, factories));
	}

	@Test
	@SuppressWarnings("static-method")
	void testConfigureMailServiceAndSmtpReadsConfiguredSmtp() {
		Map<String, Object> properties = new HashMap<>();
		Map<String, Object> smtp = new HashMap<>();
		smtp.put("server", "localhost");
		smtp.put("port", Integer.valueOf(25));
		smtp.put("sender", "mailer@skyve.org");
		smtp.put("testBogusSend", Boolean.FALSE);
		properties.put("smtp", smtp);

		Map<String, Object> factories = new HashMap<>();
		factories.put("mailServiceClass", NoOpMailService.class.getName());

		UtilImpl.SMTP_LOG_BODY_EXCERPT = true;
		UtilImpl.SMTP_LOG_ATTACHMENTS = true;
		UtilImpl.SMTP_LOG_ATTACHMENTS_MAX_BYTES = 1L;

		SkyveContextListener.configureMailServiceAndSmtp(properties, factories);

		assertThat(UtilImpl.SMTP, is("localhost"));
		assertEquals(25, UtilImpl.SMTP_PORT);
		assertThat(UtilImpl.SMTP_SENDER, is("mailer@skyve.org"));
		assertFalse(UtilImpl.SMTP_LOG_BODY_EXCERPT);
		assertFalse(UtilImpl.SMTP_LOG_ATTACHMENTS);
		assertEquals(UtilImpl.DEFAULT_SMTP_LOG_ATTACHMENTS_MAX_BYTES, UtilImpl.SMTP_LOG_ATTACHMENTS_MAX_BYTES);
	}

	@Test
	@SuppressWarnings("static-method")
	void testConfigureMailServiceAndSmtpReadsLogBodyExcerpt() {
		Map<String, Object> properties = new HashMap<>();
		Map<String, Object> smtp = new HashMap<>();
		smtp.put("server", "localhost");
		smtp.put("port", Integer.valueOf(25));
		smtp.put("sender", "mailer@skyve.org");
		smtp.put("testBogusSend", Boolean.FALSE);
		smtp.put("logBodyExcerpt", Boolean.TRUE);
		properties.put("smtp", smtp);

		Map<String, Object> factories = new HashMap<>();
		factories.put("mailServiceClass", NoOpMailService.class.getName());

		SkyveContextListener.configureMailServiceAndSmtp(properties, factories);

		assertTrue(UtilImpl.SMTP_LOG_BODY_EXCERPT);
	}

	@Test
	@SuppressWarnings("static-method")
	void testConfigureMailServiceAndSmtpClampsNegativeLogAttachmentsMaxBytes() {
		Map<String, Object> properties = new HashMap<>();
		Map<String, Object> smtp = new HashMap<>();
		smtp.put("server", "localhost");
		smtp.put("port", Integer.valueOf(25));
		smtp.put("sender", "mailer@skyve.org");
		smtp.put("testBogusSend", Boolean.FALSE);
		smtp.put("logAttachmentsMaxBytes", Integer.valueOf(-1));
		properties.put("smtp", smtp);

		Map<String, Object> factories = new HashMap<>();
		factories.put("mailServiceClass", NoOpMailService.class.getName());

		SkyveContextListener.configureMailServiceAndSmtp(properties, factories);

		assertEquals(0L, UtilImpl.SMTP_LOG_ATTACHMENTS_MAX_BYTES);
	}

	@Test
	@SuppressWarnings("static-method")
	void testConfigureMailServiceAndSmtpReadsLogAttachments() {
		Map<String, Object> properties = new HashMap<>();
		Map<String, Object> smtp = new HashMap<>();
		smtp.put("server", "localhost");
		smtp.put("port", Integer.valueOf(25));
		smtp.put("sender", "mailer@skyve.org");
		smtp.put("testBogusSend", Boolean.FALSE);
		smtp.put("logAttachments", Boolean.TRUE);
		smtp.put("logAttachmentsMaxBytes", Integer.valueOf(1024));
		properties.put("smtp", smtp);

		Map<String, Object> factories = new HashMap<>();
		factories.put("mailServiceClass", NoOpMailService.class.getName());

		SkyveContextListener.configureMailServiceAndSmtp(properties, factories);

		assertTrue(UtilImpl.SMTP_LOG_ATTACHMENTS);
		assertEquals(1024L, UtilImpl.SMTP_LOG_ATTACHMENTS_MAX_BYTES);
	}

	@Test
	@SuppressWarnings("static-method")
	void testConfigureMailServiceAndSmtpReadsConfiguredHeaders() {
		Map<String, Object> properties = new HashMap<>();
		Map<String, Object> smtp = new HashMap<>();
		smtp.put("server", "localhost");
		smtp.put("port", Integer.valueOf(25));
		smtp.put("sender", "mailer@skyve.org");
		smtp.put("testBogusSend", Boolean.FALSE);
		smtp.put("headers", Map.of("X-PM-Message-Stream", "outbound", "X-Test-Header", "skyve-header-test"));
		properties.put("smtp", smtp);

		Map<String, Object> factories = new HashMap<>();

		SkyveContextListener.configureMailServiceAndSmtp(properties, factories);

		assertThat(UtilImpl.SMTP_HEADERS.get("X-PM-Message-Stream"), is("outbound"));
		assertThat(UtilImpl.SMTP_HEADERS.get("X-Test-Header"), is("skyve-header-test"));
	}

	@Test
	@SuppressWarnings("static-method")
	void testConfigureArchivePropertiesReadsMailLogConfig() throws Exception {
		Map<String, Object> properties = new HashMap<>();
		Map<String, Object> archive = new HashMap<>();
		archive.put("exportRuntimeSec", Integer.valueOf(300));
		archive.put("exportBatchSize", Integer.valueOf(100));

		Map<String, Object> mailLogDoc = new HashMap<>();
		mailLogDoc.put("module", "admin");
		mailLogDoc.put("document", "MailLog");
		mailLogDoc.put("directory", "maillog-archive");
		mailLogDoc.put("retainDeletedDocumentsDays", Integer.valueOf(30));
		archive.put("documents", List.of(mailLogDoc));
		properties.put("archive", archive);

		UtilImpl.CUSTOMER = "demo";

		Method configureArchive = SkyveContextListener.class.getDeclaredMethod("configureArchiveProperties", Map.class);
		configureArchive.setAccessible(true);
		configureArchive.invoke(null, properties);

		Optional<UtilImpl.ArchiveConfig.ArchiveDocConfig> config = UtilImpl.ARCHIVE_CONFIG.findArchiveDocConfig("admin", "MailLog");
		assertTrue(config.isPresent());
		assertThat(config.get().directory(), is("maillog-archive"));
		assertEquals(30, config.get().retainDeletedDocumentsDays());
	}

	public static class TestMailService implements MailService {
		@Override
		public void writeMail(Mail mail, OutputStream out) {
			// no-op
		}

		@Override
		public void sendMail(Mail mail) {
			// no-op
		}

		@Override
		public void sendBulkMail(List<Mail> mails) {
			// no-op
		}
	}

	public static class TestNumberGenerator implements NumberGenerator {
		@Override
		public String next(String moduleName, String documentName, String fieldName, String name, int length) {
			return "TEST";
		}
	}

	public static class TestCustomisations implements Customisations {
		@Override
		public HorizontalAlignment determineDefaultWidgetTextAlignment(String widgetType, AttributeType attributeType) {
			return HorizontalAlignment.centre;
		}

		@Override
		public HorizontalAlignment determineDefaultColumnTextAlignment(String widgetType, AttributeType attributeType) {
			return HorizontalAlignment.centre;
		}

		@Override
		public Integer determineDefaultColumnWidth(String widgetType, AttributeType attributeType) {
			return null;
		}

		@Override
		public Integer determineDefaultEditableColumnWidth(String widgetType, AttributeType attributeType) {
			return null;
		}

		@Override
		public void registerCustomExpressions() {
			// no-op
		}

		@Override
		public void registerCustomFormatters() {
			// no-op
		}

		@Override
		public ReportFormat[] listGridExportFormats() {
			return new ReportFormat[0];
		}
	}

	/**
	 * Customisations that allow one of their own methods in stored report templates.
	 */
	public static class ReportMethodsCustomisations extends NoCustomisations {
		@Override
		public void registerAllowedMethods() {
			AllowedMethods.allow(ReportMethodsCustomisations.class, "allowedInStoredReportTemplates");
		}

		/**
		 * @return	a value
		 */
		@SuppressWarnings("static-method") // a method for a template to call
		public String allowedInStoredReportTemplates() {
			return "allowed";
		}
	}

	public static class TestGeoIPService implements GeoIPService {
		@Override
		public IPGeolocation geolocate(String ipAddress) {
			return mock(IPGeolocation.class);
		}
	}

	public static class TestConnectionCustomiser implements ConnectionCustomiser {
		@Override
		public void customise(Connection connection, User user, DataStore dataStore) {
			// nothing to customise
		}
	}

	public static class TestDialogs implements Dialogs {
		@Override
		public String ask(Question question) {
			return question.getButtons().get(0).name();
		}

		@Override
		public boolean canAsk() {
			return true;
		}
	}

	public static class TestSMSService implements SMSService {
		@Override
		public boolean text(String phoneNumber, String message) {
			return true;
		}

		@Override
		public boolean text(String customerName, String phoneNumber, String message) {
			return true;
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testPopulateUtilImplReadsConcurrentSessionSettingsWhenPresent() throws Exception {
		boolean originalWarnings = UtilImpl.CONCURRENT_SESSION_WARNINGS;
		boolean originalNotifications = UtilImpl.CONCURRENT_SESSION_NOTIFICATIONS;
		String savedPropertiesFilePath = System.getProperty("PROPERTIES_FILE_PATH");
		Class<? extends AbstractPersistence> originalPersistenceImplementation = AbstractPersistence.IMPLEMENTATION_CLASS;
		Class<? extends DynamicPersistence> originalDynamicPersistenceImplementation = AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS;
		Path tempDir = Files.createTempDirectory("skyve-context-listener-present");
		try {
			UtilImpl.CONCURRENT_SESSION_WARNINGS = true;
			UtilImpl.CONCURRENT_SESSION_NOTIFICATIONS = true;

			Path configFile = writeConfiguration(tempDir, true);
			System.setProperty("PROPERTIES_FILE_PATH", configFile.toString());

			ProvidedRepository originalRepository = ProvidedRepositoryFactory.get();
			ProvidedRepositoryFactory.set(mock(ProvidedRepository.class));
			try {
				invokePopulateUtilImpl(configFile, tempDir);
			}
			finally {
				ProvidedRepositoryFactory.set(originalRepository);
			}

			assertFalse(UtilImpl.CONCURRENT_SESSION_WARNINGS);
			assertFalse(UtilImpl.CONCURRENT_SESSION_NOTIFICATIONS);
		}
		finally {
			restoreProperty("PROPERTIES_FILE_PATH", savedPropertiesFilePath);
			AbstractPersistence.IMPLEMENTATION_CLASS = originalPersistenceImplementation;
			AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS = originalDynamicPersistenceImplementation;
			UtilImpl.CONCURRENT_SESSION_WARNINGS = originalWarnings;
			UtilImpl.CONCURRENT_SESSION_NOTIFICATIONS = originalNotifications;
			deleteTree(tempDir);
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testPopulateUtilImplDetectsDevLoginFilter() throws Exception {
		boolean savedDevLoginFilterUsed = UtilImpl.DEV_LOGIN_FILTER_USED;
		String savedPropertiesFilePath = System.getProperty("PROPERTIES_FILE_PATH");
		Class<? extends AbstractPersistence> originalPersistenceImplementation = AbstractPersistence.IMPLEMENTATION_CLASS;
		Class<? extends DynamicPersistence> originalDynamicPersistenceImplementation = AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS;
		Path tempDir = Files.createTempDirectory("skyve-context-listener-devlogin");
		try {
			Path configFile = writeConfiguration(tempDir, false);
			System.setProperty("PROPERTIES_FILE_PATH", configFile.toString());

			ProvidedRepository originalRepository = ProvidedRepositoryFactory.get();
			ProvidedRepositoryFactory.set(mock(ProvidedRepository.class));
			try {
				invokePopulateUtilImplWithDevLoginFilter(configFile, tempDir);
			}
			finally {
				ProvidedRepositoryFactory.set(originalRepository);
			}

			assertTrue(UtilImpl.DEV_LOGIN_FILTER_USED);
		}
		finally {
			restoreProperty("PROPERTIES_FILE_PATH", savedPropertiesFilePath);
			AbstractPersistence.IMPLEMENTATION_CLASS = originalPersistenceImplementation;
			AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS = originalDynamicPersistenceImplementation;
			UtilImpl.DEV_LOGIN_FILTER_USED = savedDevLoginFilterUsed;
			deleteTree(tempDir);
		}
	}

	/**
	 * Startup asks the configured customisations for the methods stored report templates may call.
	 */
	@Test
	@SuppressWarnings("static-method")
	void testPopulateUtilImplRegistersAllowedMethods() throws Exception {
		Customisations originalCustomisations = CustomisationsStaticSingleton.get();
		String savedPropertiesFilePath = System.getProperty("PROPERTIES_FILE_PATH");
		Class<? extends AbstractPersistence> originalPersistenceImplementation = AbstractPersistence.IMPLEMENTATION_CLASS;
		Class<? extends DynamicPersistence> originalDynamicPersistenceImplementation = AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS;
		Path tempDir = Files.createTempDirectory("skyve-context-listener-report-methods");
		try {
			Path configFile = writeConfiguration(tempDir, false);
			String json = Files.readString(configFile);
			String customised = json.replace("\"customisationsClass\":null", "\"customisationsClass\":\"" + ReportMethodsCustomisations.class.getName() + "\"");
			assertNotEquals(json, customised, "the configuration names the customisations");
			Files.writeString(configFile, customised);
			System.setProperty("PROPERTIES_FILE_PATH", configFile.toString());
			Method method = ReportMethodsCustomisations.class.getMethod("allowedInStoredReportTemplates");
			assertFalse(AllowedMethods.isAllowed(ReportMethodsCustomisations.class, method), "not allowed before startup");

			ProvidedRepository originalRepository = ProvidedRepositoryFactory.get();
			ProvidedRepositoryFactory.set(mock(ProvidedRepository.class));
			try {
				invokePopulateUtilImpl(configFile, tempDir);
			}
			finally {
				ProvidedRepositoryFactory.set(originalRepository);
			}

			assertTrue(AllowedMethods.isAllowed(ReportMethodsCustomisations.class, method));
		}
		finally {
			restoreProperty("PROPERTIES_FILE_PATH", savedPropertiesFilePath);
			AbstractPersistence.IMPLEMENTATION_CLASS = originalPersistenceImplementation;
			AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS = originalDynamicPersistenceImplementation;
			CustomisationsStaticSingleton.set(originalCustomisations);
			deleteTree(tempDir);
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testPopulateUtilImplLeavesConcurrentSessionSettingsWhenMissing() throws Exception {
		boolean originalWarnings = UtilImpl.CONCURRENT_SESSION_WARNINGS;
		boolean originalNotifications = UtilImpl.CONCURRENT_SESSION_NOTIFICATIONS;
		String savedPropertiesFilePath = System.getProperty("PROPERTIES_FILE_PATH");
		Class<? extends AbstractPersistence> originalPersistenceImplementation = AbstractPersistence.IMPLEMENTATION_CLASS;
		Class<? extends DynamicPersistence> originalDynamicPersistenceImplementation = AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS;
		Path tempDir = Files.createTempDirectory("skyve-context-listener-missing");
		try {
			UtilImpl.CONCURRENT_SESSION_WARNINGS = true;
			UtilImpl.CONCURRENT_SESSION_NOTIFICATIONS = false;

			Path configFile = writeConfiguration(tempDir, false);
			System.setProperty("PROPERTIES_FILE_PATH", configFile.toString());

			ProvidedRepository originalRepository = ProvidedRepositoryFactory.get();
			ProvidedRepositoryFactory.set(mock(ProvidedRepository.class));
			try {
				invokePopulateUtilImpl(configFile, tempDir);
			}
			finally {
				ProvidedRepositoryFactory.set(originalRepository);
			}

			assertTrue(UtilImpl.CONCURRENT_SESSION_WARNINGS);
			assertFalse(UtilImpl.CONCURRENT_SESSION_NOTIFICATIONS);
		}
		finally {
			restoreProperty("PROPERTIES_FILE_PATH", savedPropertiesFilePath);
			AbstractPersistence.IMPLEMENTATION_CLASS = originalPersistenceImplementation;
			AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS = originalDynamicPersistenceImplementation;
			UtilImpl.CONCURRENT_SESSION_WARNINGS = originalWarnings;
			UtilImpl.CONCURRENT_SESSION_NOTIFICATIONS = originalNotifications;
			deleteTree(tempDir);
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testPopulateUtilImplReadsBackupStanza() throws Exception {
		String originalBackupExternalClass = UtilImpl.BACKUP_EXTERNAL_BACKUP_CLASS;
		String savedPropertiesFilePath = System.getProperty("PROPERTIES_FILE_PATH");
		Class<? extends AbstractPersistence> originalPersistenceImplementation = AbstractPersistence.IMPLEMENTATION_CLASS;
		Class<? extends DynamicPersistence> originalDynamicPersistenceImplementation = AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS;
		Path tempDir = Files.createTempDirectory("skyve-context-listener-backup");
		try {
			String extraStanza = "\"backup\":{\"externalBackupClass\":\"com.example.TestBackup\",\"properties\":null}";
			Path configFile = writeConfigurationWithExtra(tempDir, extraStanza);
			System.setProperty("PROPERTIES_FILE_PATH", configFile.toString());
			ProvidedRepository originalRepository = ProvidedRepositoryFactory.get();
			ProvidedRepositoryFactory.set(mock(ProvidedRepository.class));
			try {
				invokePopulateUtilImpl(configFile, tempDir);
			}
			finally {
				ProvidedRepositoryFactory.set(originalRepository);
			}
			assertEquals("com.example.TestBackup", UtilImpl.BACKUP_EXTERNAL_BACKUP_CLASS);
		}
		finally {
			restoreProperty("PROPERTIES_FILE_PATH", savedPropertiesFilePath);
			AbstractPersistence.IMPLEMENTATION_CLASS = originalPersistenceImplementation;
			AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS = originalDynamicPersistenceImplementation;
			UtilImpl.BACKUP_EXTERNAL_BACKUP_CLASS = originalBackupExternalClass;
			deleteTree(tempDir);
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testPopulateUtilImplReadsCockpitNotificationRetentionDays() throws Exception {
		int originalRetentionDays = UtilImpl.COCKPIT_NOTIFICATION_RETENTION_DAYS;
		int originalUnreadRetentionDays = UtilImpl.COCKPIT_UNREAD_NOTIFICATION_RETENTION_DAYS;
		String savedPropertiesFilePath = System.getProperty("PROPERTIES_FILE_PATH");
		Class<? extends AbstractPersistence> originalPersistenceImplementation = AbstractPersistence.IMPLEMENTATION_CLASS;
		Class<? extends DynamicPersistence> originalDynamicPersistenceImplementation = AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS;
		Path tempDir = Files.createTempDirectory("skyve-context-listener-cockpit");
		try {
			Path configFile = writeConfigurationWithExtra(tempDir, "\"cockpit\":{\"notificationRetentionDays\":7,\"unreadNotificationRetentionDays\":90}");
			System.setProperty("PROPERTIES_FILE_PATH", configFile.toString());
			ProvidedRepository originalRepository = ProvidedRepositoryFactory.get();
			ProvidedRepositoryFactory.set(mock(ProvidedRepository.class));
			try {
				invokePopulateUtilImpl(configFile, tempDir);
			}
			finally {
				ProvidedRepositoryFactory.set(originalRepository);
			}
			assertEquals(7, UtilImpl.COCKPIT_NOTIFICATION_RETENTION_DAYS);
			assertEquals(90, UtilImpl.COCKPIT_UNREAD_NOTIFICATION_RETENTION_DAYS);
		}
		finally {
			restoreProperty("PROPERTIES_FILE_PATH", savedPropertiesFilePath);
			AbstractPersistence.IMPLEMENTATION_CLASS = originalPersistenceImplementation;
			AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS = originalDynamicPersistenceImplementation;
			UtilImpl.COCKPIT_NOTIFICATION_RETENTION_DAYS = originalRetentionDays;
			UtilImpl.COCKPIT_UNREAD_NOTIFICATION_RETENTION_DAYS = originalUnreadRetentionDays;
			deleteTree(tempDir);
		}
	}

	/**
	 * Startup reads {@code agent.requestsPerMinute} into the agent service's rate limit.
	 */
	@Test
	@SuppressWarnings("static-method")
	void testPopulateUtilImplReadsTheAgentRequestsPerMinute() throws Exception {
		int originalRequestsPerMinute = UtilImpl.AGENT_REQUESTS_PER_MINUTE;
		String savedPropertiesFilePath = System.getProperty("PROPERTIES_FILE_PATH");
		Class<? extends AbstractPersistence> originalPersistenceImplementation = AbstractPersistence.IMPLEMENTATION_CLASS;
		Class<? extends DynamicPersistence> originalDynamicPersistenceImplementation = AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS;
		Path tempDir = Files.createTempDirectory("skyve-context-listener-agent");
		try {
			Path configFile = writeConfigurationWithExtra(tempDir, "\"agent\":{\"requestsPerMinute\":500}");
			System.setProperty("PROPERTIES_FILE_PATH", configFile.toString());
			ProvidedRepository originalRepository = ProvidedRepositoryFactory.get();
			ProvidedRepositoryFactory.set(mock(ProvidedRepository.class));
			try {
				invokePopulateUtilImpl(configFile, tempDir);
			}
			finally {
				ProvidedRepositoryFactory.set(originalRepository);
			}
			assertEquals(500, UtilImpl.AGENT_REQUESTS_PER_MINUTE);
		}
		finally {
			restoreProperty("PROPERTIES_FILE_PATH", savedPropertiesFilePath);
			AbstractPersistence.IMPLEMENTATION_CLASS = originalPersistenceImplementation;
			AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS = originalDynamicPersistenceImplementation;
			UtilImpl.AGENT_REQUESTS_PER_MINUTE = originalRequestsPerMinute;
			deleteTree(tempDir);
		}
	}

	/**
	 * With no {@code agent} section, or no {@code requestsPerMinute} in it, the rate limit stays 120 a minute.
	 */
	@Test
	@SuppressWarnings("static-method")
	void testConfigureAgentSettingsKeeps120WhenTheSettingIsMissing() throws Exception {
		int originalRequestsPerMinute = UtilImpl.AGENT_REQUESTS_PER_MINUTE;
		try {
			UtilImpl.AGENT_REQUESTS_PER_MINUTE = 120;
			invokePrivateStatic("configureAgentSettings", new Class<?>[] {Map.class}, new HashMap<>());
			int noSection = UtilImpl.AGENT_REQUESTS_PER_MINUTE;

			Map<String, Object> properties = new HashMap<>();
			properties.put("agent", new HashMap<>());
			invokePrivateStatic("configureAgentSettings", new Class<?>[] {Map.class}, properties);
			int noSetting = UtilImpl.AGENT_REQUESTS_PER_MINUTE;

			assertAll(() -> assertEquals(120, noSection, "no agent section"),
						() -> assertEquals(120, noSetting, "no requestsPerMinute"));
		}
		finally {
			UtilImpl.AGENT_REQUESTS_PER_MINUTE = originalRequestsPerMinute;
		}
	}

	/**
	 * A rate limit of less than one request a minute fails startup, naming the setting, and leaves the limit as it was.
	 */
	@Test
	@SuppressWarnings("static-method")
	void testConfigureAgentSettingsRejectsLessThanOneRequestAMinute() {
		int originalRequestsPerMinute = UtilImpl.AGENT_REQUESTS_PER_MINUTE;
		try {
			UtilImpl.AGENT_REQUESTS_PER_MINUTE = 120;
			InvocationTargetException zero = assertThrows(InvocationTargetException.class,
					() -> invokePrivateStatic("configureAgentSettings", new Class<?>[] {Map.class}, Map.of("agent", Map.of("requestsPerMinute", Integer.valueOf(0)))));
			InvocationTargetException negative = assertThrows(InvocationTargetException.class,
					() -> invokePrivateStatic("configureAgentSettings", new Class<?>[] {Map.class}, Map.of("agent", Map.of("requestsPerMinute", Integer.valueOf(-1)))));
			Throwable zeroCause = zero.getCause();
			Throwable negativeCause = negative.getCause();

			assertAll(() -> assertThat(zeroCause, instanceOf(IllegalStateException.class)),
						() -> assertEquals("agent.requestsPerMinute must be greater than 0", zeroCause.getMessage()),
						() -> assertThat(negativeCause, instanceOf(IllegalStateException.class)),
						() -> assertEquals("agent.requestsPerMinute must be greater than 0", negativeCause.getMessage()),
						() -> assertEquals(120, UtilImpl.AGENT_REQUESTS_PER_MINUTE));
		}
		finally {
			UtilImpl.AGENT_REQUESTS_PER_MINUTE = originalRequestsPerMinute;
		}
	}

	/**
	 * The {@code agent.task} section sets each of a task run's limits; a section that names only some leaves the rest
	 * as they were, and no section leaves them all. A {@code maxSeconds} of an MCP client's timeout or more is taken
	 * (with a warning).
	 */
	@Test
	@SuppressWarnings("static-method")
	void testConfigureAgentSettingsReadsTheTaskBudget() throws Exception {
		int[] original = taskBudget();
		try {
			setTaskBudget(new int[] {500, 200, 45, 5, 10, 3000, 10000});
			invokePrivateStatic("configureAgentSettings", new Class<?>[] {Map.class}, Map.of("agent", Map.of()));
			int[] noSection = taskBudget();

			Map<String, Object> task = new HashMap<>();
			task.put("maxSteps", Integer.valueOf(7));
			task.put("maxIterations", Integer.valueOf(8));
			task.put("maxSeconds", Integer.valueOf(9));
			task.put("maxDepth", Integer.valueOf(6));
			task.put("maxOpenConversations", Integer.valueOf(3));
			task.put("stepsPerMinute", Integer.valueOf(4));
			task.put("maxStatements", Integer.valueOf(12));
			invokePrivateStatic("configureAgentSettings", new Class<?>[] {Map.class}, Map.of("agent", Map.of("task", task)));
			int[] all = taskBudget();

			invokePrivateStatic("configureAgentSettings", new Class<?>[] {Map.class}, Map.of("agent", Map.of("task", Map.of("maxSteps", Integer.valueOf(11)))));
			int[] some = taskBudget();

			invokePrivateStatic("configureAgentSettings", new Class<?>[] {Map.class}, Map.of("agent", Map.of("task", Map.of("maxSeconds", Integer.valueOf(60)))));
			int[] slow = taskBudget();

			assertAll(() -> assertArrayEquals(new int[] {500, 200, 45, 5, 10, 3000, 10000}, noSection, "no task section"),
						() -> assertArrayEquals(new int[] {7, 8, 9, 6, 3, 4, 12}, all, "every setting"),
						() -> assertArrayEquals(new int[] {11, 8, 9, 6, 3, 4, 12}, some, "maxSteps only"),
						() -> assertEquals(60, slow[2], "a maxSeconds at the MCP timeout is taken, with a warning"));
		}
		finally {
			setTaskBudget(original);
		}
	}

	/**
	 * A task limit of less than 1 fails startup, naming the setting, and so does a {@code maxDepth} less than
	 * {@link TaskValidator#MAX_CALL_DEPTH}, as deep as a valid task's calls can nest, and a
	 * {@code maxOpenConversations} more than {@link DefaultTaskRunner#MOST_OPEN_CONVERSATIONS}, the most a token keeps.
	 */
	@Test
	@SuppressWarnings("static-method")
	void testConfigureAgentSettingsRejectsATaskLimitLessThanOne() {
		int[] original = taskBudget();
		try {
			List<Executable> checks = new ArrayList<>();
			for (String name : List.of("maxSteps", "maxIterations", "maxSeconds", "maxDepth", "maxOpenConversations", "stepsPerMinute", "maxStatements")) {
				InvocationTargetException refused = assertThrows(InvocationTargetException.class,
						() -> invokePrivateStatic("configureAgentSettings", new Class<?>[] {Map.class}, Map.of("agent", Map.of("task", Map.of(name, Integer.valueOf(0))))));
				Throwable cause = refused.getCause();
				checks.add(() -> assertThat(cause, instanceOf(IllegalStateException.class)));
				String least = "maxDepth".equals(name) ? String.valueOf(TaskValidator.MAX_CALL_DEPTH) : "1";
				checks.add(() -> assertEquals("agent.task." + name + " must be at least " + least, cause.getMessage()));
			}
			Integer shallow = Integer.valueOf(TaskValidator.MAX_CALL_DEPTH - 1);
			InvocationTargetException tooShallow = assertThrows(InvocationTargetException.class,
					() -> invokePrivateStatic("configureAgentSettings", new Class<?>[] {Map.class}, Map.of("agent", Map.of("task", Map.of("maxDepth", shallow)))));
			Throwable shallowCause = tooShallow.getCause();
			checks.add(() -> assertEquals("agent.task.maxDepth must be at least " + TaskValidator.MAX_CALL_DEPTH, shallowCause.getMessage()));
			Integer many = Integer.valueOf(DefaultTaskRunner.MOST_OPEN_CONVERSATIONS + 1);
			InvocationTargetException tooMany = assertThrows(InvocationTargetException.class,
					() -> invokePrivateStatic("configureAgentSettings", new Class<?>[] {Map.class}, Map.of("agent", Map.of("task", Map.of("maxOpenConversations", many)))));
			Throwable manyCause = tooMany.getCause();
			checks.add(() -> assertEquals("agent.task.maxOpenConversations must be at most " + DefaultTaskRunner.MOST_OPEN_CONVERSATIONS +
											", the conversations a token keeps open", manyCause.getMessage()));
			assertAll(checks);
		}
		finally {
			setTaskBudget(original);
		}
	}

	/**
	 * The task budget's defaults are the ones decided (45 seconds, below an MCP client's 60 second timeout, and 10,000
	 * statements), and the sample {@code skyve.json} of skyve-war sets each to its default.
	 */
	@Test
	@SuppressWarnings({"static-method", "unchecked"})
	void testTheTaskBudgetDefaultsAreTheSampleConfigurations() throws Exception {
		int[] defaults = {UtilImpl.DEFAULT_AGENT_TASK_MAX_STEPS,
							UtilImpl.DEFAULT_AGENT_TASK_MAX_ITERATIONS,
							UtilImpl.DEFAULT_AGENT_TASK_MAX_SECONDS,
							UtilImpl.DEFAULT_AGENT_TASK_MAX_DEPTH,
							UtilImpl.DEFAULT_AGENT_TASK_MAX_OPEN_CONVERSATIONS,
							UtilImpl.DEFAULT_AGENT_TASK_STEPS_PER_MINUTE,
							UtilImpl.DEFAULT_AGENT_TASK_MAX_STATEMENTS};
		Map<String, Object> config;
		try (var in = Files.newInputStream(Path.of("..", "skyve-war", "config", "skyve.json"))) {
			config = UtilImpl.readJSONConfig(in);
		}
		Map<String, Object> task = (Map<String, Object>) ((Map<String, Object>) Objects.requireNonNull(config).get("agent")).get("task");
		String[] names = {"maxSteps", "maxIterations", "maxSeconds", "maxDepth", "maxOpenConversations", "stepsPerMinute", "maxStatements"};
		int[] sample = new int[names.length];
		for (int i = 0; i < names.length; i++) {
			sample[i] = ((Number) task.get(names[i])).intValue();
		}

		assertAll(() -> assertArrayEquals(new int[] {500, 200, 45, 5, 10, 3000, 10000}, defaults, "the defaults"),
					() -> assertArrayEquals(defaults, sample, "the sample skyve.json"));
	}

	/**
	 * Returns the task budget's settings, in the order {@link #setTaskBudget(int[])} takes them.
	 */
	private static int[] taskBudget() {
		return new int[] {UtilImpl.AGENT_TASK_MAX_STEPS,
							UtilImpl.AGENT_TASK_MAX_ITERATIONS,
							UtilImpl.AGENT_TASK_MAX_SECONDS,
							UtilImpl.AGENT_TASK_MAX_DEPTH,
							UtilImpl.AGENT_TASK_MAX_OPEN_CONVERSATIONS,
							UtilImpl.AGENT_TASK_STEPS_PER_MINUTE,
							UtilImpl.AGENT_TASK_MAX_STATEMENTS};
	}

	/**
	 * Sets the task budget's settings: steps, iterations, seconds, depth, open conversations, steps a minute and
	 * statements.
	 */
	private static void setTaskBudget(int[] budget) {
		UtilImpl.AGENT_TASK_MAX_STEPS = budget[0];
		UtilImpl.AGENT_TASK_MAX_ITERATIONS = budget[1];
		UtilImpl.AGENT_TASK_MAX_SECONDS = budget[2];
		UtilImpl.AGENT_TASK_MAX_DEPTH = budget[3];
		UtilImpl.AGENT_TASK_MAX_OPEN_CONVERSATIONS = budget[4];
		UtilImpl.AGENT_TASK_STEPS_PER_MINUTE = budget[5];
		UtilImpl.AGENT_TASK_MAX_STATEMENTS = budget[6];
	}

	@Test
	@SuppressWarnings("static-method")
	void testConfigureCockpitSettingsKeeps30DaysWhenTheSettingIsMissing() throws Exception {
		int originalRetentionDays = UtilImpl.COCKPIT_NOTIFICATION_RETENTION_DAYS;
		try {
			UtilImpl.COCKPIT_NOTIFICATION_RETENTION_DAYS = 30;
			invokePrivateStatic("configureCockpitSettings", new Class<?>[] {Map.class}, new HashMap<>());
			assertEquals(30, UtilImpl.COCKPIT_NOTIFICATION_RETENTION_DAYS, "no cockpit section");

			Map<String, Object> properties = new HashMap<>();
			properties.put("cockpit", new HashMap<>());
			invokePrivateStatic("configureCockpitSettings", new Class<?>[] {Map.class}, properties);
			assertEquals(30, UtilImpl.COCKPIT_NOTIFICATION_RETENTION_DAYS, "no notificationRetentionDays");
		}
		finally {
			UtilImpl.COCKPIT_NOTIFICATION_RETENTION_DAYS = originalRetentionDays;
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testConfigureCockpitSettingsKeeps365DaysForUnreadWhenTheSettingIsMissing() throws Exception {
		int originalRetentionDays = UtilImpl.COCKPIT_NOTIFICATION_RETENTION_DAYS;
		int originalUnreadRetentionDays = UtilImpl.COCKPIT_UNREAD_NOTIFICATION_RETENTION_DAYS;
		try {
			UtilImpl.COCKPIT_UNREAD_NOTIFICATION_RETENTION_DAYS = 365;
			Map<String, Object> properties = new HashMap<>();
			properties.put("cockpit", Map.of("notificationRetentionDays", Integer.valueOf(60)));

			invokePrivateStatic("configureCockpitSettings", new Class<?>[] {Map.class}, properties);

			assertEquals(60, UtilImpl.COCKPIT_NOTIFICATION_RETENTION_DAYS);
			assertEquals(365, UtilImpl.COCKPIT_UNREAD_NOTIFICATION_RETENTION_DAYS);
		}
		finally {
			UtilImpl.COCKPIT_NOTIFICATION_RETENTION_DAYS = originalRetentionDays;
			UtilImpl.COCKPIT_UNREAD_NOTIFICATION_RETENTION_DAYS = originalUnreadRetentionDays;
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testConfigureCockpitSettingsRejectsAnUnreadRetentionOfLessThanOneDay() {
		int originalRetentionDays = UtilImpl.COCKPIT_NOTIFICATION_RETENTION_DAYS;
		int originalUnreadRetentionDays = UtilImpl.COCKPIT_UNREAD_NOTIFICATION_RETENTION_DAYS;
		try {
			Map<String, Object> properties = new HashMap<>();
			properties.put("cockpit", Map.of("unreadNotificationRetentionDays", Integer.valueOf(0)));

			InvocationTargetException thrown = assertThrows(InvocationTargetException.class,
					() -> invokePrivateStatic("configureCockpitSettings", new Class<?>[] {Map.class}, properties));

			assertThat(thrown.getCause(), instanceOf(IllegalStateException.class));
			assertEquals("cockpit.unreadNotificationRetentionDays must be greater than 0", thrown.getCause().getMessage());
			assertEquals(originalUnreadRetentionDays, UtilImpl.COCKPIT_UNREAD_NOTIFICATION_RETENTION_DAYS);
		}
		finally {
			UtilImpl.COCKPIT_NOTIFICATION_RETENTION_DAYS = originalRetentionDays;
			UtilImpl.COCKPIT_UNREAD_NOTIFICATION_RETENTION_DAYS = originalUnreadRetentionDays;
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testConfigureCockpitSettingsRejectsAnUnreadRetentionShorterThanTheReadOne() {
		int originalRetentionDays = UtilImpl.COCKPIT_NOTIFICATION_RETENTION_DAYS;
		int originalUnreadRetentionDays = UtilImpl.COCKPIT_UNREAD_NOTIFICATION_RETENTION_DAYS;
		try {
			// set shorter, and left at its default of 365 when the read retention is longer: the message names both values
			Map<Map<String, Object>, String> refusals = Map.of(
					Map.<String, Object>of("notificationRetentionDays", Integer.valueOf(30), "unreadNotificationRetentionDays", Integer.valueOf(10)),
					"cockpit.unreadNotificationRetentionDays (10) must be at least cockpit.notificationRetentionDays (30)",
					Map.<String, Object>of("notificationRetentionDays", Integer.valueOf(400)),
					"cockpit.unreadNotificationRetentionDays (365) must be at least cockpit.notificationRetentionDays (400)");
			for (Map.Entry<Map<String, Object>, String> refusal : refusals.entrySet()) {
				Map<String, Object> cockpit = refusal.getKey();
				UtilImpl.COCKPIT_NOTIFICATION_RETENTION_DAYS = 30;
				UtilImpl.COCKPIT_UNREAD_NOTIFICATION_RETENTION_DAYS = 365;
				Map<String, Object> properties = new HashMap<>();
				properties.put("cockpit", cockpit);

				InvocationTargetException thrown = assertThrows(InvocationTargetException.class,
						() -> invokePrivateStatic("configureCockpitSettings", new Class<?>[] {Map.class}, properties));

				assertThat(thrown.getCause(), instanceOf(IllegalStateException.class));
				assertEquals(refusal.getValue(), thrown.getCause().getMessage(), cockpit.toString());
			}
		}
		finally {
			UtilImpl.COCKPIT_NOTIFICATION_RETENTION_DAYS = originalRetentionDays;
			UtilImpl.COCKPIT_UNREAD_NOTIFICATION_RETENTION_DAYS = originalUnreadRetentionDays;
		}
	}

	/**
	 * The unread retention is "at least" the read one: equal is accepted, at 30 days and at the 1-day minimum of both.
	 */
	@Test
	@SuppressWarnings("static-method")
	void testConfigureCockpitSettingsAcceptsAnUnreadRetentionEqualToTheReadOne() throws Exception {
		int originalRetentionDays = UtilImpl.COCKPIT_NOTIFICATION_RETENTION_DAYS;
		int originalUnreadRetentionDays = UtilImpl.COCKPIT_UNREAD_NOTIFICATION_RETENTION_DAYS;
		try {
			for (Integer days : List.of(Integer.valueOf(30), Integer.valueOf(1))) {
				UtilImpl.COCKPIT_NOTIFICATION_RETENTION_DAYS = 30;
				UtilImpl.COCKPIT_UNREAD_NOTIFICATION_RETENTION_DAYS = 365;
				Map<String, Object> properties = new HashMap<>();
				properties.put("cockpit", Map.of("notificationRetentionDays", days, "unreadNotificationRetentionDays", days));

				invokePrivateStatic("configureCockpitSettings", new Class<?>[] {Map.class}, properties);

				assertEquals(days.intValue(), UtilImpl.COCKPIT_NOTIFICATION_RETENTION_DAYS, "read " + days);
				assertEquals(days.intValue(), UtilImpl.COCKPIT_UNREAD_NOTIFICATION_RETENTION_DAYS, "unread " + days);
			}
		}
		finally {
			UtilImpl.COCKPIT_NOTIFICATION_RETENTION_DAYS = originalRetentionDays;
			UtilImpl.COCKPIT_UNREAD_NOTIFICATION_RETENTION_DAYS = originalUnreadRetentionDays;
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testConfigureCockpitSettingsAcceptsARetentionOfOneDay() throws Exception {
		int originalRetentionDays = UtilImpl.COCKPIT_NOTIFICATION_RETENTION_DAYS;
		try {
			Map<String, Object> properties = new HashMap<>();
			properties.put("cockpit", Map.of("notificationRetentionDays", Integer.valueOf(1)));

			invokePrivateStatic("configureCockpitSettings", new Class<?>[] {Map.class}, properties);

			assertEquals(1, UtilImpl.COCKPIT_NOTIFICATION_RETENTION_DAYS);
		}
		finally {
			UtilImpl.COCKPIT_NOTIFICATION_RETENTION_DAYS = originalRetentionDays;
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testConfigureCockpitSettingsRejectsARetentionOfLessThanOneDay() {
		int originalRetentionDays = UtilImpl.COCKPIT_NOTIFICATION_RETENTION_DAYS;
		try {
			for (int days : new int[] {0, -5}) {
				Map<String, Object> properties = new HashMap<>();
				properties.put("cockpit", Map.of("notificationRetentionDays", Integer.valueOf(days)));

				InvocationTargetException thrown = assertThrows(InvocationTargetException.class,
						() -> invokePrivateStatic("configureCockpitSettings", new Class<?>[] {Map.class}, properties));

				assertThat(thrown.getCause(), instanceOf(IllegalStateException.class));
				assertEquals("cockpit.notificationRetentionDays must be greater than 0", thrown.getCause().getMessage(), String.valueOf(days));
				assertEquals(originalRetentionDays, UtilImpl.COCKPIT_NOTIFICATION_RETENTION_DAYS, String.valueOf(days));
			}
		}
		finally {
			UtilImpl.COCKPIT_NOTIFICATION_RETENTION_DAYS = originalRetentionDays;
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testConfigureCockpitSettingsReadsTheDigestSettings() throws Exception {
		int originalInterval = UtilImpl.COCKPIT_DIGEST_INTERVAL_MINUTES;
		int originalDelay = UtilImpl.COCKPIT_DIGEST_DELAY_MINUTES;
		boolean originalIncludesText = UtilImpl.COCKPIT_DIGEST_INCLUDES_TEXT;
		try {
			Map<String, Object> properties = new HashMap<>();
			properties.put("cockpit", Map.of("digestIntervalMinutes", Integer.valueOf(1),
												"digestDelayMinutes", Integer.valueOf(15),
												"digestIncludesText", Boolean.FALSE));

			invokePrivateStatic("configureCockpitSettings", new Class<?>[] {Map.class}, properties);

			assertEquals(1, UtilImpl.COCKPIT_DIGEST_INTERVAL_MINUTES);
			assertEquals(15, UtilImpl.COCKPIT_DIGEST_DELAY_MINUTES);
			assertFalse(UtilImpl.COCKPIT_DIGEST_INCLUDES_TEXT);
		}
		finally {
			UtilImpl.COCKPIT_DIGEST_INTERVAL_MINUTES = originalInterval;
			UtilImpl.COCKPIT_DIGEST_DELAY_MINUTES = originalDelay;
			UtilImpl.COCKPIT_DIGEST_INCLUDES_TEXT = originalIncludesText;
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testConfigureCockpitSettingsKeepsTheDigestDefaultsWhenTheSettingsAreMissing() throws Exception {
		int originalInterval = UtilImpl.COCKPIT_DIGEST_INTERVAL_MINUTES;
		int originalDelay = UtilImpl.COCKPIT_DIGEST_DELAY_MINUTES;
		boolean originalIncludesText = UtilImpl.COCKPIT_DIGEST_INCLUDES_TEXT;
		try {
			UtilImpl.COCKPIT_DIGEST_INTERVAL_MINUTES = 15;
			UtilImpl.COCKPIT_DIGEST_DELAY_MINUTES = 30;
			UtilImpl.COCKPIT_DIGEST_INCLUDES_TEXT = true;
			Map<String, Object> properties = new HashMap<>();
			properties.put("cockpit", Map.of("notificationRetentionDays", Integer.valueOf(30)));

			invokePrivateStatic("configureCockpitSettings", new Class<?>[] {Map.class}, properties);

			assertEquals(15, UtilImpl.COCKPIT_DIGEST_INTERVAL_MINUTES);
			assertEquals(30, UtilImpl.COCKPIT_DIGEST_DELAY_MINUTES);
			assertTrue(UtilImpl.COCKPIT_DIGEST_INCLUDES_TEXT);
		}
		finally {
			UtilImpl.COCKPIT_DIGEST_INTERVAL_MINUTES = originalInterval;
			UtilImpl.COCKPIT_DIGEST_DELAY_MINUTES = originalDelay;
			UtilImpl.COCKPIT_DIGEST_INCLUDES_TEXT = originalIncludesText;
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testConfigureCockpitSettingsRejectsADigestIntervalOfLessThanOneMinute() {
		int originalInterval = UtilImpl.COCKPIT_DIGEST_INTERVAL_MINUTES;
		try {
			for (int minutes : new int[] {0, -5}) {
				Map<String, Object> properties = new HashMap<>();
				properties.put("cockpit", Map.of("digestIntervalMinutes", Integer.valueOf(minutes)));

				InvocationTargetException thrown = assertThrows(InvocationTargetException.class,
						() -> invokePrivateStatic("configureCockpitSettings", new Class<?>[] {Map.class}, properties));

				assertThat(thrown.getCause(), instanceOf(IllegalStateException.class));
				assertEquals("cockpit.digestIntervalMinutes must be greater than 0", thrown.getCause().getMessage(), String.valueOf(minutes));
				assertEquals(originalInterval, UtilImpl.COCKPIT_DIGEST_INTERVAL_MINUTES, String.valueOf(minutes));
			}
		}
		finally {
			UtilImpl.COCKPIT_DIGEST_INTERVAL_MINUTES = originalInterval;
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testConfigureCockpitSettingsRejectsADigestDelayShorterThanTheEditWindow() {
		int originalDelay = UtilImpl.COCKPIT_DIGEST_DELAY_MINUTES;
		try {
			Map<String, Object> properties = new HashMap<>();
			// 14 minutes: a message posted then could still be edited or deleted after the digest mailed it
			properties.put("cockpit", Map.of("digestDelayMinutes", Integer.valueOf(14)));

			InvocationTargetException thrown = assertThrows(InvocationTargetException.class,
					() -> invokePrivateStatic("configureCockpitSettings", new Class<?>[] {Map.class}, properties));

			assertThat(thrown.getCause(), instanceOf(IllegalStateException.class));
			assertEquals("cockpit.digestDelayMinutes must be at least 15, the minutes a message can be edited", thrown.getCause().getMessage());
			assertEquals(originalDelay, UtilImpl.COCKPIT_DIGEST_DELAY_MINUTES);
		}
		finally {
			UtilImpl.COCKPIT_DIGEST_DELAY_MINUTES = originalDelay;
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testPopulateUtilImplReadsBackupRestoreLimits() throws Exception {
		int originalMaxEntries = UtilImpl.BACKUP_RESTORE_MAX_EXTRACT_ENTRIES;
		int originalMaxSizeMB = UtilImpl.BACKUP_RESTORE_MAX_EXTRACT_SIZE_MB;
		String savedPropertiesFilePath = System.getProperty("PROPERTIES_FILE_PATH");
		Class<? extends AbstractPersistence> originalPersistenceImplementation = AbstractPersistence.IMPLEMENTATION_CLASS;
		Class<? extends DynamicPersistence> originalDynamicPersistenceImplementation = AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS;
		Path tempDir = Files.createTempDirectory("skyve-context-listener-backup-limits");
		try {
			String extraStanza = "\"backup\":{\"restoreMaxExtractEntries\":5000,\"restoreMaxExtractSizeMB\":250,\"properties\":null}";
			Path configFile = writeConfigurationWithExtra(tempDir, extraStanza);
			System.setProperty("PROPERTIES_FILE_PATH", configFile.toString());
			ProvidedRepository originalRepository = ProvidedRepositoryFactory.get();
			ProvidedRepositoryFactory.set(mock(ProvidedRepository.class));
			try {
				invokePopulateUtilImpl(configFile, tempDir);
			}
			finally {
				ProvidedRepositoryFactory.set(originalRepository);
			}
			assertEquals(5000, UtilImpl.BACKUP_RESTORE_MAX_EXTRACT_ENTRIES);
			assertEquals(250, UtilImpl.BACKUP_RESTORE_MAX_EXTRACT_SIZE_MB);
		}
		finally {
			restoreProperty("PROPERTIES_FILE_PATH", savedPropertiesFilePath);
			AbstractPersistence.IMPLEMENTATION_CLASS = originalPersistenceImplementation;
			AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS = originalDynamicPersistenceImplementation;
			UtilImpl.BACKUP_RESTORE_MAX_EXTRACT_ENTRIES = originalMaxEntries;
			UtilImpl.BACKUP_RESTORE_MAX_EXTRACT_SIZE_MB = originalMaxSizeMB;
			deleteTree(tempDir);
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testPopulateUtilImplReadsUploadsStanza() throws Exception {
		int originalFileSizeMb = UtilImpl.UPLOADS_FILE_MAXIMUM_SIZE_IN_MB;
		int originalContentSizeMb = UtilImpl.UPLOADS_CONTENT_MAXIMUM_SIZE_IN_MB;
		int originalImageSizeMb = UtilImpl.UPLOADS_IMAGE_MAXIMUM_SIZE_IN_MB;
		int originalVideoSizeMb = UtilImpl.UPLOADS_VIDEO_MAXIMUM_SIZE_IN_MB;
		int originalBizportSizeMb = UtilImpl.UPLOADS_BIZPORT_MAXIMUM_SIZE_IN_MB;
		String savedPropertiesFilePath = System.getProperty("PROPERTIES_FILE_PATH");
		Class<? extends AbstractPersistence> originalPersistenceImplementation = AbstractPersistence.IMPLEMENTATION_CLASS;
		Class<? extends DynamicPersistence> originalDynamicPersistenceImplementation = AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS;
		Path tempDir = Files.createTempDirectory("skyve-context-listener-uploads");
		try {
			String extraStanza = "\"uploads\":{\"file\":{\"maximumSizeMB\":75},\"content\":{\"maximumSizeMB\":150},\"image\":{\"maximumSizeMB\":20},\"video\":{\"maximumSizeMB\":100},\"bizport\":{\"maximumSizeMB\":20}}";
			Path configFile = writeConfigurationWithExtra(tempDir, extraStanza);
			System.setProperty("PROPERTIES_FILE_PATH", configFile.toString());
			ProvidedRepository originalRepository = ProvidedRepositoryFactory.get();
			ProvidedRepositoryFactory.set(mock(ProvidedRepository.class));
			try {
				invokePopulateUtilImpl(configFile, tempDir);
			}
			finally {
				ProvidedRepositoryFactory.set(originalRepository);
			}
			assertEquals(75, UtilImpl.UPLOADS_FILE_MAXIMUM_SIZE_IN_MB);
			assertEquals(100, UtilImpl.UPLOADS_VIDEO_MAXIMUM_SIZE_IN_MB);
		}
		finally {
			restoreProperty("PROPERTIES_FILE_PATH", savedPropertiesFilePath);
			AbstractPersistence.IMPLEMENTATION_CLASS = originalPersistenceImplementation;
			AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS = originalDynamicPersistenceImplementation;
			UtilImpl.UPLOADS_FILE_MAXIMUM_SIZE_IN_MB = originalFileSizeMb;
			UtilImpl.UPLOADS_CONTENT_MAXIMUM_SIZE_IN_MB = originalContentSizeMb;
			UtilImpl.UPLOADS_IMAGE_MAXIMUM_SIZE_IN_MB = originalImageSizeMb;
			UtilImpl.UPLOADS_VIDEO_MAXIMUM_SIZE_IN_MB = originalVideoSizeMb;
			UtilImpl.UPLOADS_BIZPORT_MAXIMUM_SIZE_IN_MB = originalBizportSizeMb;
			deleteTree(tempDir);
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testPopulateUtilImplReadsPushStanza() throws Exception {
		int originalKeepAlive = UtilImpl.PUSH_KEEP_ALIVE_TIME_IN_SECONDS;
		String savedPropertiesFilePath = System.getProperty("PROPERTIES_FILE_PATH");
		Class<? extends AbstractPersistence> originalPersistenceImplementation = AbstractPersistence.IMPLEMENTATION_CLASS;
		Class<? extends DynamicPersistence> originalDynamicPersistenceImplementation = AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS;
		Path tempDir = Files.createTempDirectory("skyve-context-listener-push");
		try {
			String extraStanza = "\"push\":{\"keepAliveTimeInSeconds\":45,\"queueSize\":20,\"maxReceiversPerUser\":3,\"maxReceiversTotal\":50,\"staleReceiverTimeoutInSeconds\":90}";
			Path configFile = writeConfigurationWithExtra(tempDir, extraStanza);
			System.setProperty("PROPERTIES_FILE_PATH", configFile.toString());
			ProvidedRepository originalRepository = ProvidedRepositoryFactory.get();
			ProvidedRepositoryFactory.set(mock(ProvidedRepository.class));
			try {
				invokePopulateUtilImpl(configFile, tempDir);
			}
			finally {
				ProvidedRepositoryFactory.set(originalRepository);
			}
			assertEquals(45, UtilImpl.PUSH_KEEP_ALIVE_TIME_IN_SECONDS);
		}
		finally {
			restoreProperty("PROPERTIES_FILE_PATH", savedPropertiesFilePath);
			AbstractPersistence.IMPLEMENTATION_CLASS = originalPersistenceImplementation;
			AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS = originalDynamicPersistenceImplementation;
			UtilImpl.PUSH_KEEP_ALIVE_TIME_IN_SECONDS = originalKeepAlive;
			deleteTree(tempDir);
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testPopulateUtilImplReadsThumbnailStanza() throws Exception {
		int originalThreads = UtilImpl.THUMBNAIL_CONCURRENT_THREADS;
		int originalMaximumDimension = UtilImpl.THUMBNAIL_MAXIMUM_DIMENSION;
		String savedPropertiesFilePath = System.getProperty("PROPERTIES_FILE_PATH");
		Class<? extends AbstractPersistence> originalPersistenceImplementation = AbstractPersistence.IMPLEMENTATION_CLASS;
		Class<? extends DynamicPersistence> originalDynamicPersistenceImplementation = AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS;
		Path tempDir = Files.createTempDirectory("skyve-context-listener-thumbnail");
		try {
			String extraStanza = "\"thumbnail\":{\"concurrentThreads\":8,\"subsamplingMinimumTargetSize\":50,\"maximumDimension\":1000,\"fileStorage\":false}";
			Path configFile = writeConfigurationWithExtra(tempDir, extraStanza);
			System.setProperty("PROPERTIES_FILE_PATH", configFile.toString());
			ProvidedRepository originalRepository = ProvidedRepositoryFactory.get();
			ProvidedRepositoryFactory.set(mock(ProvidedRepository.class));
			try {
				invokePopulateUtilImpl(configFile, tempDir);
			}
			finally {
				ProvidedRepositoryFactory.set(originalRepository);
			}
			assertEquals(8, UtilImpl.THUMBNAIL_CONCURRENT_THREADS);
			assertEquals(1000, UtilImpl.THUMBNAIL_MAXIMUM_DIMENSION);
		}
		finally {
			restoreProperty("PROPERTIES_FILE_PATH", savedPropertiesFilePath);
			AbstractPersistence.IMPLEMENTATION_CLASS = originalPersistenceImplementation;
			AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS = originalDynamicPersistenceImplementation;
			UtilImpl.THUMBNAIL_CONCURRENT_THREADS = originalThreads;
			UtilImpl.THUMBNAIL_MAXIMUM_DIMENSION = originalMaximumDimension;
			deleteTree(tempDir);
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testPopulateUtilImplReadsHealthStanza() throws Exception {
		boolean originalHealthCheck = UtilImpl.HEALTH_CHECK;
		int originalCacheTime = UtilImpl.HEALTH_CACHE_TIME_IN_SECONDS;
		String savedPropertiesFilePath = System.getProperty("PROPERTIES_FILE_PATH");
		Class<? extends AbstractPersistence> originalPersistenceImplementation = AbstractPersistence.IMPLEMENTATION_CLASS;
		Class<? extends DynamicPersistence> originalDynamicPersistenceImplementation = AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS;
		Path tempDir = Files.createTempDirectory("skyve-context-listener-health");
		try {
			String extraStanza = "\"health\":{\"check\":true,\"cacheTimeInSeconds\":60}";
			Path configFile = writeConfigurationWithExtra(tempDir, extraStanza);
			System.setProperty("PROPERTIES_FILE_PATH", configFile.toString());
			ProvidedRepository originalRepository = ProvidedRepositoryFactory.get();
			ProvidedRepositoryFactory.set(mock(ProvidedRepository.class));
			try {
				invokePopulateUtilImpl(configFile, tempDir);
			}
			finally {
				ProvidedRepositoryFactory.set(originalRepository);
			}
			assertTrue(UtilImpl.HEALTH_CHECK);
			assertEquals(60, UtilImpl.HEALTH_CACHE_TIME_IN_SECONDS);
		}
		finally {
			restoreProperty("PROPERTIES_FILE_PATH", savedPropertiesFilePath);
			AbstractPersistence.IMPLEMENTATION_CLASS = originalPersistenceImplementation;
			AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS = originalDynamicPersistenceImplementation;
			UtilImpl.HEALTH_CHECK = originalHealthCheck;
			UtilImpl.HEALTH_CACHE_TIME_IN_SECONDS = originalCacheTime;
			deleteTree(tempDir);
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testPopulateUtilImplReadsSailRecording() throws Exception {
		assertTrue(populateSailRecording("\"sail\":{\"recording\":true}", false));
	}

	/**
	 * Recording is off unless the configuration turns it on: an absent sail section or setting means false.
	 */
	@Test
	@SuppressWarnings("static-method")
	void testPopulateUtilImplSailRecordingDefaultsToFalse() throws Exception {
		assertFalse(populateSailRecording("\"sail\":{}", true));
		assertFalse(populateSailRecording("\"sail\":{\"recording\":false}", true));
		assertFalse(populateSailRecording(null, true));
	}

	/**
	 * Populates UtilImpl from a configuration with the extra stanza, or none, and returns {@link UtilImpl#SAIL_RECORDING}.
	 * The setting starts as {@code initial}, the opposite of what is expected, so that the result proves it was read.
	 */
	private static boolean populateSailRecording(String extraStanza, boolean initial) throws Exception {
		boolean originalSailRecording = UtilImpl.SAIL_RECORDING;
		String savedPropertiesFilePath = System.getProperty("PROPERTIES_FILE_PATH");
		Class<? extends AbstractPersistence> originalPersistenceImplementation = AbstractPersistence.IMPLEMENTATION_CLASS;
		Class<? extends DynamicPersistence> originalDynamicPersistenceImplementation = AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS;
		Path tempDir = Files.createTempDirectory("skyve-context-listener-sail");
		try {
			UtilImpl.SAIL_RECORDING = initial;
			Path configFile = (extraStanza == null) ? writeConfiguration(tempDir, false) : writeConfigurationWithExtra(tempDir, extraStanza);
			System.setProperty("PROPERTIES_FILE_PATH", configFile.toString());
			ProvidedRepository originalRepository = ProvidedRepositoryFactory.get();
			ProvidedRepositoryFactory.set(mock(ProvidedRepository.class));
			try {
				invokePopulateUtilImpl(configFile, tempDir);
			}
			finally {
				ProvidedRepositoryFactory.set(originalRepository);
			}
			return UtilImpl.SAIL_RECORDING;
		}
		finally {
			restoreProperty("PROPERTIES_FILE_PATH", savedPropertiesFilePath);
			AbstractPersistence.IMPLEMENTATION_CLASS = originalPersistenceImplementation;
			AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS = originalDynamicPersistenceImplementation;
			UtilImpl.SAIL_RECORDING = originalSailRecording;
			deleteTree(tempDir);
		}
	}

	/**
	 * Start-up reads the required state.agentConversations section into {@link UtilImpl#AGENT_CONVERSATION_CACHE}, each
	 * key, and fails naming the section when it is missing, as it does for state.conversations.
	 */
	@Test
	@SuppressWarnings("static-method")
	void testPopulateUtilImplReadsTheRequiredAgentConversationsSection() throws Exception {
		AgentConversationCacheConfig read = populateAgentConversations(false);
		InvocationTargetException missing = assertThrows(InvocationTargetException.class, () -> populateAgentConversations(true));

		assertNotNull(read);
		Throwable cause = missing.getCause();
		assertAll(() -> assertEquals("agentConversations", read.getName()),
					() -> assertEquals(20L, read.getHeapSizeEntries()),
					() -> assertEquals(3L, read.getOffHeapSizeInMB()),
					() -> assertEquals(1024L, read.getDiskSizeInMB()),
					() -> assertEquals(30L, read.getExpiryInMinutes()),
					() -> assertThat(cause, instanceOf(IllegalStateException.class)),
					() -> assertEquals("Property state.agentConversations does not exist in the JSON configuration.", cause.getMessage()));
	}

	/**
	 * Populates UtilImpl from the test configuration, or from it without its state.agentConversations section, and
	 * returns {@link UtilImpl#AGENT_CONVERSATION_CACHE}, which starts as {@code null} so that the result proves it was
	 * read.
	 *
	 * @param withoutTheSection whether to remove the section from the configuration
	 * @return the agent conversation cache's configuration as read
	 */
	private static AgentConversationCacheConfig populateAgentConversations(boolean withoutTheSection) throws Exception {
		AgentConversationCacheConfig originalAgentConversations = UtilImpl.AGENT_CONVERSATION_CACHE;
		String savedPropertiesFilePath = System.getProperty("PROPERTIES_FILE_PATH");
		Class<? extends AbstractPersistence> originalPersistenceImplementation = AbstractPersistence.IMPLEMENTATION_CLASS;
		Class<? extends DynamicPersistence> originalDynamicPersistenceImplementation = AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS;
		Path tempDir = Files.createTempDirectory("skyve-context-listener-agent-conversations");
		try {
			UtilImpl.AGENT_CONVERSATION_CACHE = null;
			Path configFile = writeConfiguration(tempDir, false);
			if (withoutTheSection) {
				String json = Files.readString(configFile);
				String without = json.replace(AGENT_CONVERSATIONS_STANZA, "");
				assertNotEquals(json, without, "the configuration has the section to remove");
				Files.writeString(configFile, without);
			}
			System.setProperty("PROPERTIES_FILE_PATH", configFile.toString());
			ProvidedRepository originalRepository = ProvidedRepositoryFactory.get();
			ProvidedRepositoryFactory.set(mock(ProvidedRepository.class));
			try {
				invokePopulateUtilImpl(configFile, tempDir);
			}
			finally {
				ProvidedRepositoryFactory.set(originalRepository);
			}
			return UtilImpl.AGENT_CONVERSATION_CACHE;
		}
		finally {
			restoreProperty("PROPERTIES_FILE_PATH", savedPropertiesFilePath);
			AbstractPersistence.IMPLEMENTATION_CLASS = originalPersistenceImplementation;
			AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS = originalDynamicPersistenceImplementation;
			UtilImpl.AGENT_CONVERSATION_CACHE = originalAgentConversations;
			deleteTree(tempDir);
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testPopulateUtilImplReadsBootstrapStanza() throws Exception {
		String originalBootstrapCustomer = UtilImpl.BOOTSTRAP_CUSTOMER;
		String originalUser = UtilImpl.BOOTSTRAP_USER;
		String originalEmail = UtilImpl.BOOTSTRAP_EMAIL;
		String originalPassword = UtilImpl.BOOTSTRAP_PASSWORD;
		String savedPropertiesFilePath = System.getProperty("PROPERTIES_FILE_PATH");
		Class<? extends AbstractPersistence> originalPersistenceImplementation = AbstractPersistence.IMPLEMENTATION_CLASS;
		Class<? extends DynamicPersistence> originalDynamicPersistenceImplementation = AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS;
		Path tempDir = Files.createTempDirectory("skyve-context-listener-bootstrap");
		try {
			String extraStanza = "\"bootstrap\":{\"customer\":\"testcustomer\",\"user\":\"testuser\",\"email\":\"boot@test.com\",\"password\":\"pass123\"}";
			Path configFile = writeConfigurationWithExtra(tempDir, extraStanza);
			System.setProperty("PROPERTIES_FILE_PATH", configFile.toString());
			ProvidedRepository originalRepository = ProvidedRepositoryFactory.get();
			ProvidedRepositoryFactory.set(mock(ProvidedRepository.class));
			try {
				invokePopulateUtilImpl(configFile, tempDir);
			}
			finally {
				ProvidedRepositoryFactory.set(originalRepository);
			}
			assertEquals("testcustomer", UtilImpl.BOOTSTRAP_CUSTOMER);
			assertEquals("testuser", UtilImpl.BOOTSTRAP_USER);
			assertEquals("boot@test.com", UtilImpl.BOOTSTRAP_EMAIL);
		}
		finally {
			restoreProperty("PROPERTIES_FILE_PATH", savedPropertiesFilePath);
			AbstractPersistence.IMPLEMENTATION_CLASS = originalPersistenceImplementation;
			AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS = originalDynamicPersistenceImplementation;
			UtilImpl.BOOTSTRAP_CUSTOMER = originalBootstrapCustomer;
			UtilImpl.BOOTSTRAP_USER = originalUser;
			UtilImpl.BOOTSTRAP_EMAIL = originalEmail;
			UtilImpl.BOOTSTRAP_PASSWORD = originalPassword;
			deleteTree(tempDir);
		}
	}

	private static void invokePopulateUtilImpl(Path configFile, Path tempDir) throws Exception {
		ServletContext context = mock(ServletContext.class);
		when(context.getRealPath("/")).thenReturn(tempDir.toString());
		when(context.getInitParameter("PROPERTIES_FILE_PATH")).thenReturn(configFile.toString());

		FilterRegistration securityHeadersFilter = mock(FilterRegistration.class);
		when(securityHeadersFilter.getClassName()).thenReturn(ResponseHeaderFilter.class.getName());
		when(securityHeadersFilter.getName()).thenReturn(ResponseHeaderFilter.SECURITY_HEADERS_FILTER_NAME);

		HashMap<String, FilterRegistration> filterRegistrations = new HashMap<>();
		filterRegistrations.put(ResponseHeaderFilter.SECURITY_HEADERS_FILTER_NAME, securityHeadersFilter);
		doReturn(filterRegistrations).when(context).getFilterRegistrations();

		Method populateUtilImpl = SkyveContextListener.class.getDeclaredMethod("populateUtilImpl", ServletContext.class);
		populateUtilImpl.setAccessible(true);
		populateUtilImpl.invoke(null, context);
	}

	private static void invokePopulateUtilImplWithDevLoginFilter(Path configFile, Path tempDir) throws Exception {
		ServletContext context = mock(ServletContext.class);
		when(context.getRealPath("/")).thenReturn(tempDir.toString());
		when(context.getInitParameter("PROPERTIES_FILE_PATH")).thenReturn(configFile.toString());

		FilterRegistration securityHeadersFilter = mock(FilterRegistration.class);
		when(securityHeadersFilter.getClassName()).thenReturn(ResponseHeaderFilter.class.getName());
		when(securityHeadersFilter.getName()).thenReturn(ResponseHeaderFilter.SECURITY_HEADERS_FILTER_NAME);

		FilterRegistration devLoginFilter = mock(FilterRegistration.class);
		when(devLoginFilter.getClassName()).thenReturn(org.skyve.impl.web.filter.DevLoginFilter.class.getName());
		when(devLoginFilter.getName()).thenReturn("DevLoginFilter");

		HashMap<String, FilterRegistration> filterRegistrations = new HashMap<>();
		filterRegistrations.put(ResponseHeaderFilter.SECURITY_HEADERS_FILTER_NAME, securityHeadersFilter);
		filterRegistrations.put("DevLoginFilter", devLoginFilter);
		doReturn(filterRegistrations).when(context).getFilterRegistrations();

		Method populateUtilImpl = SkyveContextListener.class.getDeclaredMethod("populateUtilImpl", ServletContext.class);
		populateUtilImpl.setAccessible(true);
		populateUtilImpl.invoke(null, context);
	}

	private static Path writeConfigurationWithExtra(Path tempDir, String extraStanza) throws Exception {
		// Build from writeConfiguration base JSON, appending the extra stanza
		Path baseConfig = writeConfiguration(tempDir, false);
		String baseJson = Files.readString(baseConfig);
		// Remove trailing } and append extra stanza
		String json = baseJson.substring(0, baseJson.lastIndexOf('}')) + "," + extraStanza + "}";
		Path configFile = tempDir.resolve("skyve-extra.json");
		Files.writeString(configFile, json);
		return configFile;
	}

	private static Path writeConfiguration(Path tempDir, boolean includeConcurrentSessionSettings) throws Exception {
		StringBuilder security = new StringBuilder()
				.append("\"ipAddressChecks\":true,")
				.append("\"ipAddressHistoryCheckCount\":1,")
				.append("\"securityNotificationsEmail\":\"security@test.com\",")
				.append("\"geoIPBlockNotifications\":true,")
				.append("\"passwordChangeNotifications\":true,")
				.append("\"differentCountryLoginNotifications\":true,")
				.append("\"ipAddressChangeNotifications\":true,")
				.append("\"accessExceptionNotifications\":true,")
				.append("\"securityExceptionNotifications\":true");
		if (includeConcurrentSessionSettings) {
			security.append(",\"concurrentSessionWarnings\":false,\"concurrentSessionNotifications\":false");
		}

		String json = "{"
				+ "\"trace\":{\"xml\":false,\"http\":false,\"query\":false,\"command\":false,\"faces\":false,\"sql\":false,\"content\":false,\"security\":false,\"bizlet\":false,\"dirty\":false},"
				+ "\"content\":{\"directory\":\"" + escapeJson(tempDir.toString()) + "\",\"gcCron\":\"0 7 0/1 1/1 * ? *\",\"fileStorage\":true,\"fileSuffixes\":false},"
				+ "\"url\":{\"server\":\"http://localhost:8080\",\"context\":\"/skyve\",\"home\":\"/\"},"
				+ "\"state\":{\"directory\":null,\"multiple\":false,"
				+ "\"conversations\":{\"heapSizeEntries\":10,\"offHeapSizeMB\":0,\"diskSizeGB\":0,\"expiryTimeMinutes\":10},"
				+ AGENT_CONVERSATIONS_STANZA
				+ "\"csrfTokens\":{\"heapSizeEntries\":10,\"offHeapSizeMB\":0,\"diskSizeGB\":0,\"expiryTimeMinutes\":10},"
				+ "\"geoIPs\":{\"heapSizeEntries\":10,\"offHeapSizeMB\":0,\"diskSizeGB\":0,\"expiryTimeMinutes\":10},"
				+ "\"sessions\":{\"heapSizeEntries\":10,\"offHeapSizeMB\":0,\"diskSizeGB\":0,\"expiryTimeMinutes\":10},"
				+ "\"evictCron\":\"0 37 0 1/1 * ? *\"},"
				+ "\"dataStores\":{\"skyve\":{\"jndi\":\"java:/SkyveDB\",\"dialect\":\"org.skyve.impl.persistence.hibernate.dialect.H2SpatialDialect\",\"oltpConnectionTimeoutInSeconds\":30,\"asyncConnectionTimeoutInSeconds\":300}},"
				+ "\"hibernate\":{\"dataStore\":\"skyve\",\"ddlSync\":true,\"catalog\":null,\"schema\":null,\"prettySql\":false},"
				+ "\"factories\":{\"persistenceClass\":null,\"dynamicPersistenceClass\":null,\"repositoryClass\":null,\"contentManagerClass\":null,\"numberGeneratorClass\":null,\"customisationsClass\":null,\"geoIPServiceClass\":null},"
				+ "\"smtp\":{\"server\":\"localhost\",\"port\":25,\"uid\":null,\"pwd\":null,\"properties\":null,\"headers\":null,\"sender\":\"mailer@skyve.org\",\"testBogusSend\":false,\"testRecipient\":\"test@yourdomain.com\"},"
				+ "\"map\":{\"type\":\"leaflet\",\"layers\":\"[]\"},"
				+ "\"api\":{\"googleMapsV3Key\":null,\"googleRecaptchaSiteKey\":null,\"googleRecaptchaSecretKey\":null,\"cloudflareTurnstileSiteKey\":null,\"cloudflareTurnstileSecretKey\":null,\"geoIPKey\":null,\"geoIPCountryCodes\":null,\"geoIPWhitelist\":null,\"ckEditorConfigFileUrl\":null},"
				+ "\"account\":{\"passwordHashingAlgorithm\":\"argon2\",\"allowUserSelfRegistration\":false,\"accountLockoutThreshold\":3,\"accountLockoutDurationMultipleInSeconds\":10,\"loginUri\":\"/login\",\"rememberMeTokenTimeoutHours\":336},"
				+ "\"environment\":{\"identifier\":\"test\",\"devMode\":true,\"accessControl\":true,\"customer\":\"demo\",\"jobScheduler\":false,\"moduleDirectory\":null,\"supportEmailAddress\":\"support@test.com\",\"showSetup\":true},"
				+ "\"security\":{" + security + "}"
				+ "}";

		Path configFile = tempDir.resolve("skyve-test.json");
		Files.writeString(configFile, json);
		return configFile;
	}

	private static void restoreProperty(String key, String originalValue) {
		if (originalValue == null) {
			System.clearProperty(key);
		}
		else {
			System.setProperty(key, originalValue);
		}
	}

	private static void deleteTree(Path root) throws Exception {
		if (root == null) {
			return;
		}
		try (var walk = Files.walk(root)) {
			walk.sorted((a, b) -> b.compareTo(a))
					.forEach(path -> path.toFile().delete());
		}
	}

	private static String escapeJson(String value) {
		return value.replace("\\", "\\\\");
	}

	@Test
	@SuppressWarnings("static-method")
	void testPopulateUtilImplReadsApiStanzaWithValues() throws Exception {
		String originalMapsKey = UtilImpl.GOOGLE_MAPS_V3_API_KEY;
		boolean originalBreachedPwd = UtilImpl.CHECK_FOR_BREACHED_PASSWORD;
		boolean originalGeoIPWhitelist = UtilImpl.GEO_IP_WHITELIST;
		java.util.concurrent.CopyOnWriteArraySet<String> originalGeoIPCountryCodes = UtilImpl.GEO_IP_COUNTRY_CODES;
		String originalCkEditor = UtilImpl.CKEDITOR_CONFIG_FILE_URL;
		String savedPropertiesFilePath = System.getProperty("PROPERTIES_FILE_PATH");
		Class<? extends AbstractPersistence> originalPersistenceImplementation = AbstractPersistence.IMPLEMENTATION_CLASS;
		Class<? extends DynamicPersistence> originalDynamicPersistenceImplementation = AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS;
		Path tempDir = Files.createTempDirectory("skyve-context-listener-api");
		try {
			String oldApiStanza = "\"api\":{\"googleMapsV3Key\":null,\"googleRecaptchaSiteKey\":null,\"googleRecaptchaSecretKey\":null,\"cloudflareTurnstileSiteKey\":null,\"cloudflareTurnstileSecretKey\":null,\"geoIPKey\":null,\"geoIPCountryCodes\":null,\"geoIPWhitelist\":null,\"ckEditorConfigFileUrl\":null}";
			String newApiStanza = "\"api\":{\"googleMapsV3Key\":\"maps-test-key\",\"checkForBreachedPassword\":false,\"googleRecaptchaSiteKey\":null,\"googleRecaptchaSecretKey\":null,\"cloudflareTurnstileSiteKey\":null,\"cloudflareTurnstileSecretKey\":null,\"geoIPKey\":null,\"geoIPCountryCodes\":\"US|CA|GB\",\"geoIPWhitelist\":false,\"ckEditorConfigFileUrl\":\"http://example.com/ckeditor.js\"}";
			Path configFile = writeConfigurationWithReplacedApi(tempDir, oldApiStanza, newApiStanza);
			System.setProperty("PROPERTIES_FILE_PATH", configFile.toString());
			ProvidedRepository originalRepository = ProvidedRepositoryFactory.get();
			ProvidedRepositoryFactory.set(mock(ProvidedRepository.class));
			try {
				invokePopulateUtilImpl(configFile, tempDir);
			}
			finally {
				ProvidedRepositoryFactory.set(originalRepository);
			}
			assertEquals("maps-test-key", UtilImpl.GOOGLE_MAPS_V3_API_KEY);
			assertFalse(UtilImpl.GEO_IP_WHITELIST);
			assertNotNull(UtilImpl.GEO_IP_COUNTRY_CODES);
			assertTrue(UtilImpl.GEO_IP_COUNTRY_CODES.contains("US"));
			assertTrue(UtilImpl.GEO_IP_COUNTRY_CODES.contains("CA"));
			assertTrue(UtilImpl.GEO_IP_COUNTRY_CODES.contains("GB"));
			assertEquals("http://example.com/ckeditor.js", UtilImpl.CKEDITOR_CONFIG_FILE_URL);
		}
		finally {
			restoreProperty("PROPERTIES_FILE_PATH", savedPropertiesFilePath);
			AbstractPersistence.IMPLEMENTATION_CLASS = originalPersistenceImplementation;
			AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS = originalDynamicPersistenceImplementation;
			UtilImpl.GOOGLE_MAPS_V3_API_KEY = originalMapsKey;
			UtilImpl.CHECK_FOR_BREACHED_PASSWORD = originalBreachedPwd;
			UtilImpl.GEO_IP_WHITELIST = originalGeoIPWhitelist;
			UtilImpl.GEO_IP_COUNTRY_CODES = originalGeoIPCountryCodes;
			UtilImpl.CKEDITOR_CONFIG_FILE_URL = originalCkEditor;
			deleteTree(tempDir);
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testPopulateUtilImplReadsAddinsStanza() throws Exception {
		String originalAddinsDirectory = UtilImpl.ADDINS_DIRECTORY;
		String savedPropertiesFilePath = System.getProperty("PROPERTIES_FILE_PATH");
		Class<? extends AbstractPersistence> originalPersistenceImplementation = AbstractPersistence.IMPLEMENTATION_CLASS;
		Class<? extends DynamicPersistence> originalDynamicPersistenceImplementation = AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS;
		Path tempDir = Files.createTempDirectory("skyve-context-listener-addins");
		try {
			String extraStanza = "\"addins\":{\"directory\":\"" + escapeJson(tempDir.toString()) + "\"}";
			Path configFile = writeConfigurationWithExtra(tempDir, extraStanza);
			System.setProperty("PROPERTIES_FILE_PATH", configFile.toString());
			ProvidedRepository originalRepository = ProvidedRepositoryFactory.get();
			ProvidedRepositoryFactory.set(mock(ProvidedRepository.class));
			try {
				invokePopulateUtilImpl(configFile, tempDir);
			}
			finally {
				ProvidedRepositoryFactory.set(originalRepository);
			}
			assertNotNull(UtilImpl.ADDINS_DIRECTORY);
			assertTrue(UtilImpl.ADDINS_DIRECTORY.startsWith(tempDir.toString().replace("\\", "/")));
		}
		finally {
			restoreProperty("PROPERTIES_FILE_PATH", savedPropertiesFilePath);
			AbstractPersistence.IMPLEMENTATION_CLASS = originalPersistenceImplementation;
			AbstractPersistence.DYNAMIC_IMPLEMENTATION_CLASS = originalDynamicPersistenceImplementation;
			UtilImpl.ADDINS_DIRECTORY = originalAddinsDirectory;
			deleteTree(tempDir);
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testMergeOverridesCompatibleNestedValues() throws Exception {
		Map<String, Object> originalNested = new HashMap<>();
		originalNested.put("enabled", Boolean.TRUE);
		originalNested.put("max", Integer.valueOf(5));

		Map<String, Object> original = new HashMap<>();
		original.put("name", "default");
		original.put("nested", originalNested);

		Map<String, Object> overrideNested = new HashMap<>();
		overrideNested.put("enabled", Boolean.FALSE);
		overrideNested.put("max", Integer.valueOf(10));

		Map<String, Object> overrides = new HashMap<>();
		overrides.put("name", "override");
		overrides.put("nested", overrideNested);

		invokePrivateStatic("merge", new Class<?>[] {Map.class, Map.class}, overrides, original);

		assertEquals("override", original.get("name"));
		@SuppressWarnings("unchecked")
		Map<String, Object> mergedNested = (Map<String, Object>) original.get("nested");
		assertEquals(Boolean.FALSE, mergedNested.get("enabled"));
		assertEquals(Integer.valueOf(10), mergedNested.get("max"));
	}

	@Test
	@SuppressWarnings("static-method")
	void testMergeRejectsIncompatibleOverrideType() {
		Map<String, Object> original = new HashMap<>();
		original.put("nested", Map.of("value", "ok"));

		Map<String, Object> overrides = new HashMap<>();
		overrides.put("nested", "not-a-map");

		InvocationTargetException thrown = assertThrows(InvocationTargetException.class,
				() -> invokePrivateStatic("merge", new Class<?>[] {Map.class, Map.class}, overrides, original));

		assertThat(thrown.getCause(), instanceOf(IllegalStateException.class));
		assertTrue(thrown.getCause().getMessage().contains("Cannot apply override"));
	}

	@Test
	@SuppressWarnings("static-method")
	void testGetHelpersReturnTypedValues() throws Exception {
		Map<String, Object> nested = new HashMap<>();
		nested.put("sub", "value");

		Map<String, Object> properties = new HashMap<>();
		properties.put("flag", Boolean.TRUE);
		properties.put("number", Integer.valueOf(7));
		properties.put("name", "demo");
		properties.put("object", nested);
		properties.put("items", List.of("a", "b"));

		Boolean flag = (Boolean) invokePrivateStatic("getBoolean",
				new Class<?>[] {String.class, String.class, Map.class},
				"security",
				"flag",
				properties);
		Integer number = (Integer) invokePrivateStatic("getInt",
				new Class<?>[] {String.class, String.class, Map.class},
				"limits",
				"number",
				properties);
		String name = (String) invokePrivateStatic("getRequiredString",
				new Class<?>[] {String.class, String.class, Map.class},
				"environment",
				"name",
				properties);
		Number optionalMissingNumber = (Number) invokePrivateStatic("getOptionalNumber",
				new Class<?>[] {String.class, Map.class},
				"missing",
				properties);
		@SuppressWarnings("unchecked")
		Map<String, Object> object = (Map<String, Object>) invokePrivateStatic("getRequiredObject",
				new Class<?>[] {String.class, String.class, Map.class},
				"api",
				"object",
				properties);
		@SuppressWarnings("unchecked")
		List<String> items = (List<String>) invokePrivateStatic("getOptionalList",
				new Class<?>[] {String.class, Map.class},
				"items",
				properties);

		assertTrue(flag.booleanValue());
		assertEquals(Integer.valueOf(7), number);
		assertEquals("demo", name);
		assertNull(optionalMissingNumber);
		assertEquals("value", object.get("sub"));
		assertEquals(List.of("a", "b"), items);
	}

	@Test
	@SuppressWarnings("static-method")
	void testGetThrowsWhenRequiredValueMissing() {
		Map<String, Object> properties = new HashMap<>();

		InvocationTargetException withPrefix = assertThrows(InvocationTargetException.class,
				() -> invokePrivateStatic("getRequired",
						new Class<?>[] {String.class, String.class, Map.class},
						"security",
						"missing",
						properties));
		assertThat(withPrefix.getCause(), instanceOf(IllegalStateException.class));
		assertEquals("Property security.missing does not exist in the JSON configuration.", withPrefix.getCause().getMessage());

		InvocationTargetException withoutPrefix = assertThrows(InvocationTargetException.class,
				() -> invokePrivateStatic("getRequired",
						new Class<?>[] {String.class, String.class, Map.class},
						null,
						"missing",
						properties));
		assertThat(withoutPrefix.getCause(), instanceOf(IllegalStateException.class));
		assertEquals("Property missing does not exist in the JSON configuration.", withoutPrefix.getCause().getMessage());
	}

	@Test
	@SuppressWarnings("static-method")
	void testTypedRequiredGettersThrowWhenValueMissing() {
		Map<String, Object> properties = new HashMap<>();

		for (String methodName : List.of("getRequiredNumber", "getRequiredString", "getRequiredObject")) {
			InvocationTargetException thrown = assertThrows(InvocationTargetException.class,
					() -> invokePrivateStatic(methodName,
							new Class<?>[] {String.class, String.class, Map.class},
							"api",
							"missing",
							properties),
					methodName);
			assertThat(methodName, thrown.getCause(), instanceOf(IllegalStateException.class));
			assertEquals("Property api.missing does not exist in the JSON configuration.", thrown.getCause().getMessage(), methodName);
		}
	}

	@Test
	@SuppressWarnings({"static-method", "unchecked"})
	void testOptionalGettersReturnValueOrNull() throws Exception {
		Map<String, Object> nested = new HashMap<>();
		nested.put("sub", "value");

		Map<String, Object> properties = new HashMap<>();
		properties.put("number", Integer.valueOf(7));
		properties.put("name", "demo");
		properties.put("object", nested);
		properties.put("items", List.of("a", "b"));
		properties.put("raw", Boolean.TRUE);

		assertEquals(Integer.valueOf(7), invokePrivateStatic("getOptionalNumber", new Class<?>[] {String.class, Map.class}, "number", properties));
		assertEquals("demo", invokePrivateStatic("getOptionalString", new Class<?>[] {String.class, Map.class}, "name", properties));
		assertEquals("value", ((Map<String, Object>) invokePrivateStatic("getOptionalObject", new Class<?>[] {String.class, Map.class}, "object", properties)).get("sub"));
		assertEquals(List.of("a", "b"), invokePrivateStatic("getOptionalList", new Class<?>[] {String.class, Map.class}, "items", properties));
		assertEquals(Boolean.TRUE, invokePrivateStatic("getOptional", new Class<?>[] {String.class, Map.class}, "raw", properties));

		for (String methodName : List.of("getOptional", "getOptionalNumber", "getOptionalString", "getOptionalObject", "getOptionalList")) {
			assertNull(invokePrivateStatic(methodName, new Class<?>[] {String.class, Map.class}, "missing", properties), methodName);
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testIsMultiTenantReturnsTrueWhenCustomerNull() throws Exception {
		String savedCustomer = UtilImpl.CUSTOMER;
		try {
			UtilImpl.CUSTOMER = null;
			Boolean result = (Boolean) invokePrivateStatic("isMultiTenant", new Class<?>[] {});
			assertTrue(result.booleanValue());
		}
		finally {
			UtilImpl.CUSTOMER = savedCustomer;
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testIsMultiTenantReturnsFalseWhenCustomerSet() throws Exception {
		String savedCustomer = UtilImpl.CUSTOMER;
		try {
			UtilImpl.CUSTOMER = "demo";
			Boolean result = (Boolean) invokePrivateStatic("isMultiTenant", new Class<?>[] {});
			assertFalse(result.booleanValue());
		}
		finally {
			UtilImpl.CUSTOMER = savedCustomer;
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testToStringMapReturnsEmptyForNull() throws Exception {
		@SuppressWarnings("unchecked")
		java.util.TreeMap<String, String> result = (java.util.TreeMap<String, String>)
			invokePrivateStatic("toStringMap", new Class<?>[] {Map.class}, (Object) null);
		assertNotNull(result);
		assertTrue(result.isEmpty());
	}

	@Test
	@SuppressWarnings("static-method")
	void testToStringMapConvertsValues() throws Exception {
		Map<String, Object> input = new HashMap<>();
		input.put("key1", "value1");
		input.put("key2", Integer.valueOf(42));
		input.put(null, "ignored");
		input.put("key3", null);

		@SuppressWarnings("unchecked")
		java.util.TreeMap<String, String> result = (java.util.TreeMap<String, String>)
			invokePrivateStatic("toStringMap", new Class<?>[] {Map.class}, input);

		// Only non-null key+value pairs should be included
		assertEquals(2, result.size());
		assertEquals("value1", result.get("key1"));
		assertEquals("42", result.get("key2"));
	}

	@Test
	@SuppressWarnings("static-method")
	void testValidateRegexAcceptsValidPattern() throws Exception {
		Object result = invokePrivateStatic("validateRegex", new Class<?>[] {String.class, String.class}, "test", "[a-z]+");
		assertNull(result);
	}

	@Test
	@SuppressWarnings("static-method")
	void testValidateRegexRejectsInvalidPattern() {
		InvocationTargetException thrown = assertThrows(InvocationTargetException.class,
				() -> invokePrivateStatic("validateRegex", new Class<?>[] {String.class, String.class}, "test", "[unclosed"));
		assertThat(thrown.getCause(), instanceOf(IllegalStateException.class));
		assertTrue(thrown.getCause().getMessage().contains("not a valid regex pattern"));
	}

	@Test
	@SuppressWarnings("static-method")
	void testCleanupDirectoryRemovesTrailingBackslash() {
		String result = SkyveContextListener.cleanupDirectory("C:\\workspace\\content\\");
		assertEquals("C:/workspace/content/", result);
	}

	@Test
	@SuppressWarnings("static-method")
	void testCleanupDirectoryHandlesMixedSeparators() {
		String result = SkyveContextListener.cleanupDirectory("C:\\workspace/content\\");
		assertEquals("C:/workspace/content/", result);
	}

	@Test
	@SuppressWarnings("static-method")
	void testIsMultiTenantReflectsConfiguredCustomer() throws Exception {
		String originalCustomerValue = UtilImpl.CUSTOMER;
		try {
			UtilImpl.CUSTOMER = null;
			Boolean multiTenant = (Boolean) invokePrivateStatic("isMultiTenant", new Class<?>[0]);
			assertTrue(multiTenant.booleanValue());

			UtilImpl.CUSTOMER = "demo";
			multiTenant = (Boolean) invokePrivateStatic("isMultiTenant", new Class<?>[0]);
			assertFalse(multiTenant.booleanValue());
		}
		finally {
			UtilImpl.CUSTOMER = originalCustomerValue;
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testTestWritableDirectoryThrowsForMissingDirectory() {
		InvocationTargetException thrown = assertThrows(InvocationTargetException.class,
				() -> invokePrivateStatic("testWritableDirectory",
						new Class<?>[] {String.class, String.class},
						"content.directory",
						"/path/that/does/not/exist/for/skyve/tests"));

		assertThat(thrown.getCause(), instanceOf(IllegalStateException.class));
		assertTrue(thrown.getCause().getMessage().contains("does not exist"));
	}

	@Test
	@SuppressWarnings("static-method")
	void testTestWritableDirectoryThrowsWhenPathIsAFile() throws Exception {
		Path tempFile = Files.createTempFile("skyve-context-listener", ".txt");
		try {
			InvocationTargetException thrown = assertThrows(InvocationTargetException.class,
					() -> invokePrivateStatic("testWritableDirectory",
							new Class<?>[] {String.class, String.class},
							"content.directory",
							tempFile.toString()));

			assertThat(thrown.getCause(), instanceOf(IllegalStateException.class));
			assertTrue(thrown.getCause().getMessage().contains("is not a directory"));
		}
		finally {
			Files.deleteIfExists(tempFile);
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testTestWritableDirectoryAcceptsWritableDirectory() throws Exception {
		Path tempDirectory = Files.createTempDirectory("skyve-context-listener-writable");
		try {
			Object result = invokePrivateStatic("testWritableDirectory",
					new Class<?>[] {String.class, String.class},
					"content.directory",
					tempDirectory.toString());
			assertNull(result);
		}
		finally {
			deleteTree(tempDirectory);
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testReadExpandedConfigurationThrowsForMissingFile() {
		InvocationTargetException thrown = assertThrows(InvocationTargetException.class,
				() -> invokePrivateStatic("readExpandedConfiguration",
						new Class<?>[] {java.io.File.class},
						new java.io.File("/path/that/does/not/exist/skyve.json")));

		assertThat(thrown.getCause(), instanceOf(IllegalStateException.class));
		assertTrue(thrown.getCause().getMessage().contains("Cannot open or read"));
	}

	@Test
	@SuppressWarnings("static-method")
	void testReadExpandedConfigurationThrowsForJsonNull() throws Exception {
		Path file = Files.createTempFile("skyve-context-listener-null", ".json");
		try {
			Files.writeString(file, "null");

			InvocationTargetException thrown = assertThrows(InvocationTargetException.class,
					() -> invokePrivateStatic("readExpandedConfiguration",
							new Class<?>[] {java.io.File.class},
							file.toFile()));

			assertThat(thrown.getCause(), instanceOf(IllegalStateException.class));
			assertTrue(thrown.getCause().getMessage().contains("Cannot open or read"));
			assertTrue(thrown.getCause().getCause().getMessage().contains("does not contain a JSON object"));
		}
		finally {
			Files.deleteIfExists(file);
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testConfigureApplicationCachesAddsJCacheAndEhcache() throws Exception {
		List<CacheConfig<? extends java.io.Serializable, ? extends java.io.Serializable>> originalCaches = UtilImpl.APP_CACHES;
		try {
			UtilImpl.APP_CACHES = new java.util.ArrayList<>();
			Map<String, Object> properties = new HashMap<>();
			properties.put("caches", Map.of(
					"local", Map.of(
							"type", "jcache",
							"heapSizeEntries", Integer.valueOf(25),
							"offHeapSizeMB", Integer.valueOf(2),
							"expiryTimeMinutes", Integer.valueOf(15),
							"keyClass", String.class.getName(),
							"valueClass", Integer.class.getName()),
					"disk", Map.of(
							"type", "ehcache",
							"heapSizeEntries", Integer.valueOf(50),
							"offHeapSizeMB", Integer.valueOf(4),
							"diskSizeGB", Integer.valueOf(3),
							"expiryPolicy", "timeToLive",
							"expiryTimeMinutes", Integer.valueOf(30),
							"persistent", Boolean.TRUE,
							"keyClass", String.class.getName(),
							"valueClass", String.class.getName())));

			invokePrivateStatic("configureApplicationCaches", new Class<?>[] {Map.class}, properties);

			assertEquals(2, UtilImpl.APP_CACHES.size());
			CacheConfig<? extends java.io.Serializable, ? extends java.io.Serializable> local = UtilImpl.APP_CACHES.stream()
					.filter(cache -> "local".equals(cache.getName()))
					.findFirst()
					.orElseThrow();
			CacheConfig<? extends java.io.Serializable, ? extends java.io.Serializable> disk = UtilImpl.APP_CACHES.stream()
					.filter(cache -> "disk".equals(cache.getName()))
					.findFirst()
					.orElseThrow();
			assertThat(local, instanceOf(JCacheConfig.class));
			assertThat(disk, instanceOf(EHCacheConfig.class));
			assertEquals(25L, local.getHeapSizeEntries());
			assertEquals(2L, local.getOffHeapSizeInMB());
			EHCacheConfig<?, ?> ehcache = (EHCacheConfig<?, ?>) disk;
			assertEquals(3L * 1024L, ehcache.getDiskSizeInMB());
			assertTrue(ehcache.isPersistent());
		}
		finally {
			UtilImpl.APP_CACHES = originalCaches;
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testConfigureApplicationCachesRejectsUnknownType() {
		List<CacheConfig<? extends java.io.Serializable, ? extends java.io.Serializable>> originalCaches = UtilImpl.APP_CACHES;
		try {
			UtilImpl.APP_CACHES = new java.util.ArrayList<>();
			Map<String, Object> properties = new HashMap<>();
			properties.put("caches", Map.of("broken", Map.of(
					"type", "unknown",
					"heapSizeEntries", Integer.valueOf(1),
					"keyClass", String.class.getName(),
					"valueClass", String.class.getName())));

			InvocationTargetException thrown = assertThrows(InvocationTargetException.class,
					() -> invokePrivateStatic("configureApplicationCaches", new Class<?>[] {Map.class}, properties));

			assertThat(thrown.getCause(), instanceOf(IllegalStateException.class));
			assertTrue(thrown.getCause().getMessage().contains("Cache type unknown"));
		}
		finally {
			UtilImpl.APP_CACHES = originalCaches;
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testConfigureDataStoresReadsJdbcAndHibernateCaches() throws Exception {
		Map<String, DataStore> originalDataStores = UtilImpl.DATA_STORES;
		DataStore originalDataStore = UtilImpl.DATA_STORE;
		List<HibernateCacheConfig> originalHibernateCaches = UtilImpl.HIBERNATE_CACHES;
		try {
			UtilImpl.DATA_STORES = new HashMap<>();
			UtilImpl.HIBERNATE_CACHES = new java.util.ArrayList<>();
			Map<String, Object> properties = new HashMap<>();
			properties.put("dataStores", Map.of("jdbc", Map.of(
					"driver", "org.h2.Driver",
					"url", "jdbc:h2:mem:skyve_context_listener",
					"user", "sa",
					"password", "",
					"dialect", "org.skyve.impl.persistence.hibernate.dialect.H2SpatialDialect",
					"oltpConnectionTimeoutInSeconds", Integer.valueOf(11),
					"asyncConnectionTimeoutInSeconds", Integer.valueOf(22))));
			properties.put("hibernate", Map.of(
					"dataStore", "jdbc",
					"ddlSync", Boolean.FALSE,
					"catalog", "CAT",
					"schema", "PUBLIC",
					"prettySql", Boolean.TRUE,
					"caches", Map.of("domain", Map.of(
							"heapSizeEntries", Integer.valueOf(100),
							"offHeapSizeMB", Integer.valueOf(8),
							"expiryPolicy", "timeToIdle",
							"expiryTimeMinutes", Integer.valueOf(60)))));

			invokePrivateStatic("configureDataStores", new Class<?>[] {Map.class}, properties);
			invokePrivateStatic("configureHibernateSettings", new Class<?>[] {Map.class}, properties);

			DataStore store = UtilImpl.DATA_STORES.get("jdbc");
			assertNotNull(store);
			assertEquals("org.h2.Driver", store.getJdbcDriverClassName());
			assertEquals("jdbc:h2:mem:skyve_context_listener", store.getJdbcUrl());
			assertEquals(11, store.getOltpConnectionTimeoutInSeconds());
			assertEquals(store, UtilImpl.DATA_STORE);
			assertTrue(UtilImpl.PRETTY_SQL_OUTPUT);
			assertEquals(1, UtilImpl.HIBERNATE_CACHES.size());
			assertEquals("domain", UtilImpl.HIBERNATE_CACHES.get(0).getName());
		}
		finally {
			UtilImpl.DATA_STORES = originalDataStores;
			UtilImpl.DATA_STORE = originalDataStore;
			UtilImpl.HIBERNATE_CACHES = originalHibernateCaches;
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testConfigureHibernateSettingsRejectsMissingDataStore() {
		Map<String, DataStore> originalDataStores = UtilImpl.DATA_STORES;
		DataStore originalDataStore = UtilImpl.DATA_STORE;
		try {
			UtilImpl.DATA_STORES = new HashMap<>();
			Map<String, Object> properties = Map.of("hibernate", Map.of(
					"dataStore", "missing",
					"ddlSync", Boolean.FALSE,
					"prettySql", Boolean.FALSE));

			InvocationTargetException thrown = assertThrows(InvocationTargetException.class,
					() -> invokePrivateStatic("configureHibernateSettings", new Class<?>[] {Map.class}, properties));

			assertThat(thrown.getCause(), instanceOf(IllegalStateException.class));
			assertTrue(thrown.getCause().getMessage().contains("hibernate.dataStore missing"));
		}
		finally {
			UtilImpl.DATA_STORES = originalDataStores;
			UtilImpl.DATA_STORE = originalDataStore;
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testConfigureArchivePropertiesReadsCacheAndSchedule() throws Exception {
		UtilImpl.ArchiveConfig originalConfig = UtilImpl.ARCHIVE_CONFIG;
		String savedCustomer = UtilImpl.CUSTOMER;
		try {
			UtilImpl.CUSTOMER = "demo";
			Map<String, Object> document = Map.of(
					"module", "admin",
					"document", "Audit",
					"directory", "audit",
					"retainDeletedDocumentsDays", Integer.valueOf(14));
			Map<String, Object> properties = Map.of("archive", Map.of(
					"exportRuntimeSec", Integer.valueOf(600),
					"exportBatchSize", Integer.valueOf(200),
					"documents", List.of(document),
					"cache", Map.of(
							"heapSizeEntries", Integer.valueOf(123),
							"expiryTimeMinutes", Integer.valueOf(45)),
					"schedule", Map.of("cron", "0 0 1 * * ?")));

			invokePrivateStatic("configureArchiveProperties", new Class<?>[] {Map.class}, properties);

			assertEquals(600, UtilImpl.ARCHIVE_CONFIG.exportRuntimeSec());
			assertEquals(200, UtilImpl.ARCHIVE_CONFIG.exportBatchSize());
			assertTrue(UtilImpl.ARCHIVE_CONFIG.findArchiveDocConfig("admin", "Audit").isPresent());
			assertEquals("0 0 1 * * ?", UtilImpl.ARCHIVE_CONFIG.schedule().cron());
			assertEquals("demo", UtilImpl.ARCHIVE_CONFIG.schedule().customerName());
		}
		finally {
			UtilImpl.ARCHIVE_CONFIG = originalConfig;
			UtilImpl.CUSTOMER = savedCustomer;
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testConfigureArchivePropertiesRejectsMultiTenantArchive() {
		String savedCustomer = UtilImpl.CUSTOMER;
		try {
			UtilImpl.CUSTOMER = null;
			Map<String, Object> properties = Map.of("archive", Map.of(
					"exportRuntimeSec", Integer.valueOf(1),
					"exportBatchSize", Integer.valueOf(1),
					"documents", List.of()));

			InvocationTargetException thrown = assertThrows(InvocationTargetException.class,
					() -> invokePrivateStatic("configureArchiveProperties", new Class<?>[] {Map.class}, properties));

			assertThat(thrown.getCause(), instanceOf(IllegalArgumentException.class));
			assertTrue(thrown.getCause().getMessage().contains("multi-tenancy"));
		}
		finally {
			UtilImpl.CUSTOMER = savedCustomer;
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testConfigureUploadsSettingsReadsRegexesAndSizes() throws Exception {
		String originalFileRegex = UtilImpl.UPLOADS_FILE_WHITELIST_REGEX;
		String originalContentRegex = UtilImpl.UPLOADS_CONTENT_WHITELIST_REGEX;
		String originalImageRegex = UtilImpl.UPLOADS_IMAGE_WHITELIST_REGEX;
		String originalVideoRegex = UtilImpl.UPLOADS_VIDEO_WHITELIST_REGEX;
		String originalBizportRegex = UtilImpl.UPLOADS_BIZPORT_WHITELIST_REGEX;
		int originalFileSizeMb = UtilImpl.UPLOADS_FILE_MAXIMUM_SIZE_IN_MB;
		int originalContentSizeMb = UtilImpl.UPLOADS_CONTENT_MAXIMUM_SIZE_IN_MB;
		int originalImageSizeMb = UtilImpl.UPLOADS_IMAGE_MAXIMUM_SIZE_IN_MB;
		int originalVideoSizeMb = UtilImpl.UPLOADS_VIDEO_MAXIMUM_SIZE_IN_MB;
		int originalBizportSizeMb = UtilImpl.UPLOADS_BIZPORT_MAXIMUM_SIZE_IN_MB;
		try {
			Map<String, Object> category = Map.of("whitelistRegex", ".*\\.txt", "maximumSizeMB", Integer.valueOf(9));
			Map<String, Object> properties = Map.of("uploads", Map.of(
					"file", category,
					"content", category,
					"image", category,
					"video", category,
					"bizport", category));

			invokePrivateStatic("configureUploadsSettings", new Class<?>[] {Map.class}, properties);

			assertEquals(".*\\.txt", UtilImpl.UPLOADS_FILE_WHITELIST_REGEX);
			assertEquals(".*\\.txt", UtilImpl.UPLOADS_CONTENT_WHITELIST_REGEX);
			assertEquals(".*\\.txt", UtilImpl.UPLOADS_IMAGE_WHITELIST_REGEX);
			assertEquals(".*\\.txt", UtilImpl.UPLOADS_VIDEO_WHITELIST_REGEX);
			assertEquals(".*\\.txt", UtilImpl.UPLOADS_BIZPORT_WHITELIST_REGEX);
			assertEquals(9, UtilImpl.UPLOADS_FILE_MAXIMUM_SIZE_IN_MB);
			assertEquals(9, UtilImpl.UPLOADS_CONTENT_MAXIMUM_SIZE_IN_MB);
			assertEquals(9, UtilImpl.UPLOADS_IMAGE_MAXIMUM_SIZE_IN_MB);
			assertEquals(9, UtilImpl.UPLOADS_VIDEO_MAXIMUM_SIZE_IN_MB);
			assertEquals(9, UtilImpl.UPLOADS_BIZPORT_MAXIMUM_SIZE_IN_MB);
		}
		finally {
			UtilImpl.UPLOADS_FILE_WHITELIST_REGEX = originalFileRegex;
			UtilImpl.UPLOADS_CONTENT_WHITELIST_REGEX = originalContentRegex;
			UtilImpl.UPLOADS_IMAGE_WHITELIST_REGEX = originalImageRegex;
			UtilImpl.UPLOADS_VIDEO_WHITELIST_REGEX = originalVideoRegex;
			UtilImpl.UPLOADS_BIZPORT_WHITELIST_REGEX = originalBizportRegex;
			UtilImpl.UPLOADS_FILE_MAXIMUM_SIZE_IN_MB = originalFileSizeMb;
			UtilImpl.UPLOADS_CONTENT_MAXIMUM_SIZE_IN_MB = originalContentSizeMb;
			UtilImpl.UPLOADS_IMAGE_MAXIMUM_SIZE_IN_MB = originalImageSizeMb;
			UtilImpl.UPLOADS_VIDEO_MAXIMUM_SIZE_IN_MB = originalVideoSizeMb;
			UtilImpl.UPLOADS_BIZPORT_MAXIMUM_SIZE_IN_MB = originalBizportSizeMb;
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testUploadDefaultsIncludeVideoButNoMediaOrAudioCategory() {
		assertEquals("^.+\\.(MP4|WEBM|MOV|M4V|OGV|AVI)$", UtilImpl.UPLOADS_VIDEO_WHITELIST_REGEX);
		assertEquals(100, UtilImpl.UPLOADS_VIDEO_MAXIMUM_SIZE_IN_MB);
		assertNoUtilImplUploadField("UPLOADS_MEDIA_WHITELIST_REGEX");
		assertNoUtilImplUploadField("UPLOADS_MEDIA_MAXIMUM_SIZE_IN_MB");
		assertNoUtilImplUploadField("UPLOADS_AUDIO_WHITELIST_REGEX");
		assertNoUtilImplUploadField("UPLOADS_AUDIO_MAXIMUM_SIZE_IN_MB");
	}

	@Test
	@SuppressWarnings("static-method")
	void testConfigurePushSettingsRejectsInvalidLimits() {
		assertInvalidPrivateConfiguration("configurePushSettings",
				Map.of("push", Map.of("keepAliveTimeInSeconds", Integer.valueOf(0))),
				"push.keepAliveTimeInSeconds");
		assertInvalidPrivateConfiguration("configurePushSettings",
				Map.of("push", Map.of("keepAliveTimeInSeconds", Integer.valueOf(1), "queueSize", Integer.valueOf(0))),
				"push.queueSize");
		assertInvalidPrivateConfiguration("configurePushSettings",
				Map.of("push", Map.of("keepAliveTimeInSeconds", Integer.valueOf(1), "maxReceiversPerUser", Integer.valueOf(-1))),
				"push.maxReceiversPerUser");
		assertInvalidPrivateConfiguration("configurePushSettings",
				Map.of("push", Map.of("keepAliveTimeInSeconds", Integer.valueOf(1), "maxReceiversTotal", Integer.valueOf(-1))),
				"push.maxReceiversTotal");
		assertInvalidPrivateConfiguration("configurePushSettings",
				Map.of("push", Map.of("keepAliveTimeInSeconds", Integer.valueOf(1), "staleReceiverTimeoutInSeconds", Integer.valueOf(-1))),
				"push.staleReceiverTimeoutInSeconds");
	}

	@Test
	@SuppressWarnings("static-method")
	void testConfigureAsyncSettingsKeepsTheDefaultsWhenTheSectionOrASettingIsMissing() throws Exception {
		int originalThreads = UtilImpl.ASYNC_THREADS;
		int originalQueueSize = UtilImpl.ASYNC_QUEUE_SIZE;
		int originalShutdownTime = UtilImpl.ASYNC_SHUTDOWN_TIME_IN_SECONDS;
		try {
			UtilImpl.ASYNC_THREADS = 2;
			UtilImpl.ASYNC_QUEUE_SIZE = 1000;
			UtilImpl.ASYNC_SHUTDOWN_TIME_IN_SECONDS = 10;
			invokePrivateStatic("configureAsyncSettings", new Class<?>[] {Map.class}, new HashMap<>());
			assertEquals(2, UtilImpl.ASYNC_THREADS, "no async section");
			assertEquals(1000, UtilImpl.ASYNC_QUEUE_SIZE, "no async section");
			assertEquals(10, UtilImpl.ASYNC_SHUTDOWN_TIME_IN_SECONDS, "no async section");

			invokePrivateStatic("configureAsyncSettings", new Class<?>[] {Map.class}, Map.of("async", Map.of("queueSize", Integer.valueOf(5))));
			assertEquals(2, UtilImpl.ASYNC_THREADS, "no threads");
			assertEquals(5, UtilImpl.ASYNC_QUEUE_SIZE);
			assertEquals(10, UtilImpl.ASYNC_SHUTDOWN_TIME_IN_SECONDS, "no shutdownTimeInSeconds");
		}
		finally {
			UtilImpl.ASYNC_THREADS = originalThreads;
			UtilImpl.ASYNC_QUEUE_SIZE = originalQueueSize;
			UtilImpl.ASYNC_SHUTDOWN_TIME_IN_SECONDS = originalShutdownTime;
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testConfigureAsyncSettingsReadsEachSetting() throws Exception {
		int originalThreads = UtilImpl.ASYNC_THREADS;
		int originalQueueSize = UtilImpl.ASYNC_QUEUE_SIZE;
		int originalShutdownTime = UtilImpl.ASYNC_SHUTDOWN_TIME_IN_SECONDS;
		try {
			invokePrivateStatic("configureAsyncSettings",
									new Class<?>[] {Map.class},
									Map.of("async", Map.of("threads", Integer.valueOf(4),
															"queueSize", Integer.valueOf(50),
															"shutdownTimeInSeconds", Integer.valueOf(0))));

			assertEquals(4, UtilImpl.ASYNC_THREADS);
			assertEquals(50, UtilImpl.ASYNC_QUEUE_SIZE);
			assertEquals(0, UtilImpl.ASYNC_SHUTDOWN_TIME_IN_SECONDS);
		}
		finally {
			UtilImpl.ASYNC_THREADS = originalThreads;
			UtilImpl.ASYNC_QUEUE_SIZE = originalQueueSize;
			UtilImpl.ASYNC_SHUTDOWN_TIME_IN_SECONDS = originalShutdownTime;
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testConfigureAsyncSettingsRejectsInvalidValues() {
		int originalThreads = UtilImpl.ASYNC_THREADS;
		int originalQueueSize = UtilImpl.ASYNC_QUEUE_SIZE;
		int originalShutdownTime = UtilImpl.ASYNC_SHUTDOWN_TIME_IN_SECONDS;
		try {
			assertInvalidPrivateConfiguration("configureAsyncSettings",
					Map.of("async", Map.of("threads", Integer.valueOf(0))),
					"async.threads must be greater than 0");
			assertInvalidPrivateConfiguration("configureAsyncSettings",
					Map.of("async", Map.of("queueSize", Integer.valueOf(0))),
					"async.queueSize must be greater than 0");
			assertInvalidPrivateConfiguration("configureAsyncSettings",
					Map.of("async", Map.of("shutdownTimeInSeconds", Integer.valueOf(-1))),
					"async.shutdownTimeInSeconds must be greater than or equal to 0");
			assertEquals(originalThreads, UtilImpl.ASYNC_THREADS, "a refused value is not kept");
			assertEquals(originalQueueSize, UtilImpl.ASYNC_QUEUE_SIZE, "a refused value is not kept");
			assertEquals(originalShutdownTime, UtilImpl.ASYNC_SHUTDOWN_TIME_IN_SECONDS, "a refused value is not kept");
		}
		finally {
			UtilImpl.ASYNC_THREADS = originalThreads;
			UtilImpl.ASYNC_QUEUE_SIZE = originalQueueSize;
			UtilImpl.ASYNC_SHUTDOWN_TIME_IN_SECONDS = originalShutdownTime;
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testConfigureAccountSettingsReadsOptionalPolicyAndTfaCustomers() throws Exception {
		java.util.Set<String> originalCustomers = UtilImpl.TWO_FACTOR_AUTH_CUSTOMERS;
		int originalResendCooldown = UtilImpl.TWO_FACTOR_AUTH_RESEND_COOLDOWN_SECONDS;
		try {
			Map<String, Object> properties = Map.of("account", Map.of(
					"passwordHashingAlgorithm", "argon2",
					"passwordExpiryInDays", Integer.valueOf(90),
					"passwordHistoryRetention", Integer.valueOf(5),
					"accountLockoutThreshold", Integer.valueOf(4),
					"accountLockoutDurationMultipleInSeconds", Integer.valueOf(20),
					"allowUserSelfRegistration", Boolean.TRUE,
					"tfaCustomers", List.of("demo", "  ", "admin"),
					"tfaResendCooldownSeconds", Integer.valueOf(30)));

			invokePrivateStatic("configureAccountSettings", new Class<?>[] {Map.class}, properties);

			assertEquals(90, UtilImpl.PASSWORD_EXPIRY_IN_DAYS);
			assertEquals(5, UtilImpl.PASSWORD_HISTORY_RETENTION);
			assertEquals(4, UtilImpl.ACCOUNT_LOCKOUT_THRESHOLD);
			assertEquals(20, UtilImpl.ACCOUNT_LOCKOUT_DURATION_MULTIPLE_IN_SECONDS);
			assertTrue(UtilImpl.ACCOUNT_ALLOW_SELF_REGISTRATION);
			assertTrue(UtilImpl.TWO_FACTOR_AUTH_CUSTOMERS.contains("demo"));
			assertTrue(UtilImpl.TWO_FACTOR_AUTH_CUSTOMERS.contains("admin"));
			assertEquals(30, UtilImpl.TWO_FACTOR_AUTH_RESEND_COOLDOWN_SECONDS);
		}
		finally {
			UtilImpl.TWO_FACTOR_AUTH_CUSTOMERS = originalCustomers;
			UtilImpl.TWO_FACTOR_AUTH_RESEND_COOLDOWN_SECONDS = originalResendCooldown;
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testConfigureEnvironmentSettingsRejectsDevLoginFilterWithoutEnvironmentIdentifier() {
		boolean originalDevLogin = UtilImpl.DEV_LOGIN_FILTER_USED;
		try {
			UtilImpl.DEV_LOGIN_FILTER_USED = true;
			Map<String, Object> environment = new HashMap<>();
			environment.put("identifier", null);
			environment.put("devMode", Boolean.FALSE);
			environment.put("jobScheduler", Boolean.FALSE);
			environment.put("showSetup", Boolean.FALSE);
			Map<String, Object> properties = Map.of("environment", environment);

			InvocationTargetException thrown = assertThrows(InvocationTargetException.class,
					() -> invokePrivateStatic("configureEnvironmentSettings", new Class<?>[] {Map.class}, properties));

			assertThat(thrown.getCause(), instanceOf(IllegalStateException.class));
			assertTrue(thrown.getCause().getMessage().contains("DevLoginFilter"));
		}
		finally {
			UtilImpl.DEV_LOGIN_FILTER_USED = originalDevLogin;
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testConfigureEnvironmentSettingsValidatesModuleDirectory() throws Exception {
		String originalModuleDirectory = UtilImpl.MODULE_DIRECTORY;
		Path tempDirectory = Files.createTempDirectory("skyve-context-listener-modules");
		try {
			Files.createDirectories(tempDirectory.resolve("modules"));
			Map<String, Object> properties = Map.of("environment", Map.of(
					"identifier", "test",
					"devMode", Boolean.TRUE,
					"jobScheduler", Boolean.FALSE,
					"moduleDirectory", tempDirectory.toString(),
					"showSetup", Boolean.FALSE));

			invokePrivateStatic("configureEnvironmentSettings", new Class<?>[] {Map.class}, properties);

			assertTrue(UtilImpl.MODULE_DIRECTORY.endsWith("/modules/"));
		}
		finally {
			UtilImpl.MODULE_DIRECTORY = originalModuleDirectory;
			deleteTree(tempDirectory);
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testConfigureThumbnailSettingsRejectsAMaximumDimensionThatIsNotAPositiveInt() {
		int originalMaximumDimension = UtilImpl.THUMBNAIL_MAXIMUM_DIMENSION;
		try {
			// 1e10 would overflow an int and leave no effective cap
			for (Number maximumDimension : new Number[] {Integer.valueOf(0), Integer.valueOf(-1), Double.valueOf(1000.5), Long.valueOf(10_000_000_000L)}) {
				InvocationTargetException thrown = assertThrows(InvocationTargetException.class,
						() -> configureThumbnailSettings(maximumDimension),
						maximumDimension::toString);

				assertThat(thrown.getCause(), instanceOf(IllegalStateException.class));
				assertEquals("thumbnail.maximumDimension must be a whole number greater than 0",
								thrown.getCause().getMessage(),
								maximumDimension::toString);
			}
		}
		finally {
			UtilImpl.THUMBNAIL_MAXIMUM_DIMENSION = originalMaximumDimension;
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testConfigureThumbnailSettingsKeepsTheMaximumDimensionWhenTheKeyIsMissing() throws Exception {
		int originalMaximumDimension = UtilImpl.THUMBNAIL_MAXIMUM_DIMENSION;
		try {
			UtilImpl.THUMBNAIL_MAXIMUM_DIMENSION = 2048;
			configureThumbnailSettings(null);
			assertEquals(2048, UtilImpl.THUMBNAIL_MAXIMUM_DIMENSION);

			configureThumbnailSettings(Integer.valueOf(1));
			assertEquals(1, UtilImpl.THUMBNAIL_MAXIMUM_DIMENSION);
		}
		finally {
			UtilImpl.THUMBNAIL_MAXIMUM_DIMENSION = originalMaximumDimension;
		}
	}

	/**
	 * Runs the listener's thumbnail configuration with a minimal stanza.
	 *
	 * @param maximumDimension the maximumDimension value, or {@code null} to leave the key out
	 */
	private static void configureThumbnailSettings(Number maximumDimension) throws Exception {
		Map<String, Object> thumbnail = new HashMap<>();
		thumbnail.put("concurrentThreads", Integer.valueOf(2));
		thumbnail.put("subsamplingMinimumTargetSize", Integer.valueOf(20));
		thumbnail.put("fileStorage", Boolean.FALSE);
		if (maximumDimension != null) {
			thumbnail.put("maximumDimension", maximumDimension);
		}
		invokePrivateStatic("configureThumbnailSettings", new Class<?>[] {Map.class}, Map.of("thumbnail", thumbnail));
	}

	@Test
	@SuppressWarnings("static-method")
	void testConfigureDirectoryBackedSettingsValidateWritableDirectories() throws Exception {
		String originalBackupDirectory = UtilImpl.BACKUP_DIRECTORY;
		String originalThumbnailDirectory = UtilImpl.THUMBNAIL_DIRECTORY;
		String originalCacheDirectory = UtilImpl.CACHE_DIRECTORY;
		Path backupDirectory = Files.createTempDirectory("skyve-context-listener-backup-dir");
		Path thumbnailDirectory = Files.createTempDirectory("skyve-context-listener-thumbnail-dir");
		Path cacheDirectory = Files.createTempDirectory("skyve-context-listener-cache-dir");
		try {
			invokePrivateStatic("configureBackupSettings",
					new Class<?>[] {Map.class},
					Map.of("backup", Map.of("directory", backupDirectory.toString())));
			invokePrivateStatic("configureThumbnailSettings",
					new Class<?>[] {Map.class},
					Map.of("thumbnail", Map.of(
							"concurrentThreads", Integer.valueOf(2),
							"subsamplingMinimumTargetSize", Integer.valueOf(20),
							"fileStorage", Boolean.TRUE,
							"directory", thumbnailDirectory.toString())));

			Map<String, Object> state = new HashMap<>();
			state.put("directory", cacheDirectory.toString());
			state.put("multiple", Boolean.TRUE);
			state.put("conversations", cacheSettings());
			state.put("agentConversations", cacheSettings());
			state.put("sessions", cacheSettings());
			state.put("geoIPs", cacheSettings());
			invokePrivateStatic("configureStateSettings", new Class<?>[] {Map.class}, Map.of("state", state));

			assertTrue(UtilImpl.BACKUP_DIRECTORY.endsWith("/"));
			assertTrue(UtilImpl.THUMBNAIL_DIRECTORY.endsWith("/"));
			assertTrue(UtilImpl.CACHE_DIRECTORY.endsWith("/"));
		}
		finally {
			UtilImpl.BACKUP_DIRECTORY = originalBackupDirectory;
			UtilImpl.THUMBNAIL_DIRECTORY = originalThumbnailDirectory;
			UtilImpl.CACHE_DIRECTORY = originalCacheDirectory;
			deleteTree(backupDirectory);
			deleteTree(thumbnailDirectory);
			deleteTree(cacheDirectory);
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testConfigureContentMapBootstrapAndPrimeFlexOptionalValues() throws Exception {
		int originalGcEligibleAge = UtilImpl.CONTENT_GC_ELIGIBLE_AGE_MINUTES;
		int originalMapZoom = UtilImpl.MAP_ZOOM;
		String originalBootstrapEmail = UtilImpl.BOOTSTRAP_EMAIL;
		boolean originalPrimeFlex = UtilImpl.PRIMEFLEX;
		try {
			invokePrivateStatic("configureContentSettings",
					new Class<?>[] {Map.class},
					Map.of(
							"gcCron", "0 0 * * * ?",
							"gcEligibleAgeMinutes", Integer.valueOf(77),
							"fileStorage", Boolean.TRUE,
							"fileSuffixes", Boolean.FALSE));
			invokePrivateStatic("configureMapSettings",
					new Class<?>[] {Map.class},
					Map.of("map", Map.of(
							"type", "leaflet",
							"layers", "[]",
							"zoom", Integer.valueOf(13))));
			invokePrivateStatic("configureBootstrapSettings",
					new Class<?>[] {Map.class},
					Map.of("bootstrap", Map.of(
							"customer", "demo",
							"user", "admin",
							"password", "secret")));

			ServletContext context = mock(ServletContext.class);
			when(context.getInitParameter("org.skyve.web.faces.PRIMEFLEX")).thenReturn("true");
			invokePrivateStatic("configurePrimeFlex", new Class<?>[] {ServletContext.class}, context);

			assertEquals(77, UtilImpl.CONTENT_GC_ELIGIBLE_AGE_MINUTES);
			assertEquals(13, UtilImpl.MAP_ZOOM);
			assertEquals("pleaseupdate@test.com", UtilImpl.BOOTSTRAP_EMAIL);
			assertTrue(UtilImpl.PRIMEFLEX);
		}
		finally {
			UtilImpl.CONTENT_GC_ELIGIBLE_AGE_MINUTES = originalGcEligibleAge;
			UtilImpl.MAP_ZOOM = originalMapZoom;
			UtilImpl.BOOTSTRAP_EMAIL = originalBootstrapEmail;
			UtilImpl.PRIMEFLEX = originalPrimeFlex;
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testConfigureMailServiceRejectsUnknownConfiguredClass() {
		Map<String, Object> factories = Map.of("mailServiceClass", "does.not.Exist");

		InvocationTargetException thrown = assertThrows(InvocationTargetException.class,
				() -> invokePrivateStatic("configureMailServiceAndSmtp",
						new Class<?>[] {Map.class, Map.class},
						new HashMap<>(),
						factories));

		assertThat(thrown.getCause(), instanceOf(IllegalStateException.class));
		assertTrue(thrown.getCause().getMessage().contains("factories.mailServiceClass"));
	}

	@Test
	@SuppressWarnings("static-method")
	void testLoadAndInstantiateFactoryErrors() {
		InvocationTargetException missing = assertThrows(InvocationTargetException.class,
				() -> invokePrivateStatic("loadFactoryClass",
						new Class<?>[] {String.class, String.class},
						"does.not.Exist",
						"factories.example"));
		assertThat(missing.getCause(), instanceOf(IllegalStateException.class));
		assertTrue(missing.getCause().getMessage().contains("Could not find factories.example"));

		InvocationTargetException wrongType = assertThrows(InvocationTargetException.class,
				() -> invokePrivateStatic("instantiateFactory",
						new Class<?>[] {Class.class, String.class, String.class},
						MailService.class,
						String.class.getName(),
						"factories.mailServiceClass"));
		assertThat(wrongType.getCause(), instanceOf(IllegalStateException.class));
		assertTrue(wrongType.getCause().getMessage().contains("Could not create factories.mailServiceClass"));
	}

	@Test
	@SuppressWarnings({"static-method", "null"}) // checks values the annotations say are non-null
	void testConfigureCustomSingletonAndServiceFactories() throws Exception {
		NumberGenerator originalNumberGenerator = NumberGeneratorStaticSingleton.get();
		Customisations originalCustomisations = CustomisationsStaticSingleton.get();
		GeoIPService originalGeoIpService = GeoIPServiceStaticSingleton.get();
		SMSService originalSmsService = SMSServiceStaticSingleton.get();
		try {
			Map<String, Object> factories = Map.of(
					"numberGeneratorClass", TestNumberGenerator.class.getName(),
					"customisationsClass", TestCustomisations.class.getName(),
					"geoIPServiceClass", TestGeoIPService.class.getName(),
					"smsServiceClass", TestSMSService.class.getName(),
					"dialogsClass", TestDialogs.class.getName(),
					"connectionCustomiserClass", TestConnectionCustomiser.class.getName());

			invokePrivateStatic("configureSingletonFactories", new Class<?>[] {Map.class}, factories);
			invokePrivateStatic("configureServiceFactories", new Class<?>[] {Map.class}, factories);

			assertThat(NumberGeneratorStaticSingleton.get(), instanceOf(TestNumberGenerator.class));
			assertThat(CustomisationsStaticSingleton.get(), instanceOf(TestCustomisations.class));
			assertThat(GeoIPServiceStaticSingleton.get(), instanceOf(TestGeoIPService.class));
			assertThat(SMSServiceStaticSingleton.get(), instanceOf(TestSMSService.class));
			assertThat(DialogsStaticSingleton.get(), instanceOf(TestDialogs.class));
			assertThat(ConnectionCustomiserStaticSingleton.get(), instanceOf(TestConnectionCustomiser.class));
		}
		finally {
			if (originalNumberGenerator == null) {
				NumberGeneratorStaticSingleton.setDefault();
			}
			else {
				NumberGeneratorStaticSingleton.set(originalNumberGenerator);
			}
			if (originalCustomisations == null) {
				CustomisationsStaticSingleton.setDefault();
			}
			else {
				CustomisationsStaticSingleton.set(originalCustomisations);
			}
			GeoIPServiceStaticSingleton.set(originalGeoIpService);
			SMSServiceStaticSingleton.set(originalSmsService);
			DialogsStaticSingleton.setDefault();
			ConnectionCustomiserStaticSingleton.set(null);
			UtilImpl.SKYVE_CONNECTION_CUSTOMISER_CLASS = null;
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testConfigureSingletonFactoriesInstallsNoConnectionCustomiserWhenNoneIsConfigured() throws Exception {
		Customisations originalCustomisations = CustomisationsStaticSingleton.get();
		NumberGenerator originalNumberGenerator = NumberGeneratorStaticSingleton.get();
		ConnectionCustomiserStaticSingleton.set(new TestConnectionCustomiser());
		try {
			invokePrivateStatic("configureSingletonFactories", new Class<?>[] {Map.class}, Map.of());

			assertNull(ConnectionCustomiserStaticSingleton.get());
			assertNull(UtilImpl.SKYVE_CONNECTION_CUSTOMISER_CLASS);
		}
		finally {
			CustomisationsStaticSingleton.set(originalCustomisations);
			NumberGeneratorStaticSingleton.set(originalNumberGenerator);
			ConnectionCustomiserStaticSingleton.set(null);
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testConfigureServiceFactoriesInstallsDefaultsWhenNoClassesAreConfigured() throws Exception {
		GeoIPService originalGeoIpService = GeoIPServiceStaticSingleton.get();
		SMSService originalSmsService = SMSServiceStaticSingleton.get();
		try {
			CockpitStaticSingleton.set(mock(InternalCockpit.class));
			invokePrivateStatic("configureServiceFactories", new Class<?>[] {Map.class}, Map.of());

			assertThat(DialogsStaticSingleton.get(), instanceOf(DefaultDialogs.class));
			assertNull(UtilImpl.SKYVE_DIALOGS_CLASS);
			assertThat(CockpitStaticSingleton.get(), instanceOf(DefaultCockpit.class));
		}
		finally {
			GeoIPServiceStaticSingleton.set(originalGeoIpService);
			SMSServiceStaticSingleton.set(originalSmsService);
			DialogsStaticSingleton.setDefault();
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testConfigureOptionalBranchesThatReturnEarlyOrRejectValues() {
		assertInvalidPrivateConfiguration("configureAccountSettings",
				Map.of("account", Map.of(
						"passwordHashingAlgorithm", "argon2",
						"allowUserSelfRegistration", Boolean.FALSE,
						"tfaResendCooldownSeconds", Integer.valueOf(0))),
				"account.tfaResendCooldownSeconds");
		assertInvalidPrivateConfiguration("configureEnvironmentSettings",
				Map.of("environment", Map.of(
						"identifier", "test",
						"devMode", Boolean.FALSE,
						"jobScheduler", Boolean.FALSE,
						"moduleDirectory", "/path/that/does/not/exist/skyve/modules",
						"showSetup", Boolean.FALSE)),
				"environment.moduleDirectory");
	}

	@Test
	@SuppressWarnings("static-method")
	void testMergeAppliesNullOverrideValues() throws Exception {
		Map<String, Object> original = new HashMap<>();
		original.put("name", "demo");
		original.put("enabled", Boolean.TRUE);
		Map<String, Object> overrides = new HashMap<>();
		overrides.put("name", null);
		overrides.put("enabled", null);

		invokePrivateStatic("merge", new Class<?>[] {Map.class, Map.class}, overrides, original);

		assertNull(original.get("name"));
		assertNull(original.get("enabled"));
	}

	private static Map<String, Object> cacheSettings() {
		return Map.of(
				"heapSizeEntries", Integer.valueOf(10),
				"offHeapSizeMB", Integer.valueOf(0),
				"diskSizeGB", Integer.valueOf(0),
				"expiryTimeMinutes", Integer.valueOf(10));
	}

	private static void assertInvalidPrivateConfiguration(String methodName, Map<String, Object> properties, String expectedMessage) {
		InvocationTargetException thrown = assertThrows(InvocationTargetException.class,
				() -> invokePrivateStatic(methodName, new Class<?>[] {Map.class}, properties));
		assertThat(thrown.getCause(), instanceOf(IllegalStateException.class));
		assertTrue(thrown.getCause().getMessage().contains(expectedMessage));
	}

	private static Object invokePrivateStatic(String methodName, Class<?>[] parameterTypes, Object... args) throws Exception {
		Method method = SkyveContextListener.class.getDeclaredMethod(methodName, parameterTypes);
		method.setAccessible(true);
		return method.invoke(null, args);
	}

	private static void assertNoUtilImplUploadField(String fieldName) {
		for (Field field : UtilImpl.class.getDeclaredFields()) {
			if (fieldName.equals(field.getName())) {
				throw new AssertionError(fieldName + " should not be defined.");
			}
		}
	}

	private static Path writeConfigurationWithReplacedApi(Path tempDir, String oldApiStanza, String newApiStanza) throws Exception {
		Path baseConfig = writeConfiguration(tempDir, false);
		String baseJson = Files.readString(baseConfig);
		String updatedJson = baseJson.replace(oldApiStanza, newApiStanza);
		Path configFile = tempDir.resolve("skyve-api.json");
		Files.writeString(configFile, updatedJson);
		return configFile;
	}
}
