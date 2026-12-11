package org.skyve.impl.util;

import static java.util.Collections.emptyList;

import java.io.InputStream;
import java.io.Serializable;
import java.net.URL;
import java.net.URLClassLoader;
import java.net.URLDecoder;
import java.nio.charset.StandardCharsets;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.Scanner;
import java.util.Set;
import java.util.TreeMap;
import java.util.concurrent.CopyOnWriteArraySet;

import org.apache.commons.lang3.StringUtils;
import org.apache.deltaspike.core.api.provider.BeanProvider;
import org.hibernate.internal.util.SerializationHelper;
import org.hibernate.proxy.HibernateProxy;
import org.skyve.CORE;
import org.skyve.cache.AgentConversationCacheConfig;
import org.skyve.cache.ArchivedDocumentCacheConfig;
import org.skyve.cache.CacheConfig;
import org.skyve.cache.ConversationCacheConfig;
import org.skyve.cache.GeoIPCacheConfig;
import org.skyve.cache.HibernateCacheConfig;
import org.skyve.cache.SessionCacheConfig;
import org.skyve.domain.Bean;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.domain.AbstractPersistentBean;
import org.skyve.impl.metadata.user.SuperUser;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.json.Minifier;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Association;
import org.skyve.metadata.model.document.Association.AssociationType;
import org.skyve.metadata.model.document.Collection;
import org.skyve.metadata.model.document.Collection.CollectionType;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.document.ModuleDocument;
import org.skyve.metadata.model.document.Reference;
import org.skyve.metadata.model.document.Relation;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.User;
import org.skyve.persistence.DataStore;
import org.skyve.util.BeanVisitor;
import org.skyve.util.JSON;
import org.skyve.util.logging.Category;
import org.skyve.util.logging.SkyveLoggerFactory;
import org.slf4j.Logger;

import net.gcardone.junidecode.Junidecode;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Primary framework configuration façade and miscellaneous utility class.
 *
 * <p>All fields are public and mutable because they are set once during application
 * bootstrap (typically from {@code skyve.json}) and then treated as read-only for the
 * lifetime of the application.
 *
 * <p>Key responsibilities:
 * <ul>
 *   <li>Holds global configuration: application name, data-store settings,
 *       environment name, cache configs, bootstrap user credentials, etc.
 *   <li>Provides deep-clone, serialisation, and Hibernate-proxy utilities via
 *       {@link #cloneToTransientBeanFromPersistentBean} and {@link #cloneToTransientBeanFromPersistentBean}.
 *   <li>Provides bean-graph traversal helpers used throughout the framework.
 * </ul>
 *
 * <p>Threading: configuration fields are read after bootstrap without synchronisation;
 * callers must not modify these fields outside of the bootstrap phase.
 */
@SuppressWarnings({"java:S3008", "java:S1104", "java:S1444", "java:S2386"})
public class UtilImpl {
	/**
	 * Disallow instantiation
	 */
	private UtilImpl() {
		// no-op
	}

	/**
	 * The raw configuration data from reading the JSON.
	 */
	public static Map<String, Object> CONFIGURATION = null;

	/**
	 * The raw configuration data from reading the override JSON.
	 * This will be an empty map if there are no overrides defined.
	 */
	public static Map<String, Object> OVERRIDE_CONFIGURATION;

	// For versioning javascript/css etc for web site
	public static final String WEB_RESOURCE_FILE_VERSION = "60";
	public static final String SKYVE_VERSION = "10.0.0-SNAPSHOT";
	public static final String SMART_CLIENT_DIR = "isomorphic130";

	public static boolean XML_TRACE = false;
	public static boolean HTTP_TRACE = false;
	public static boolean QUERY_TRACE = false;
	public static boolean COMMAND_TRACE = false;
	public static boolean FACES_TRACE = false;
	public static boolean SQL_TRACE = false;
	public static boolean CONTENT_TRACE = false;
	public static boolean SECURITY_TRACE = false;
	public static boolean BIZLET_TRACE = false;
	public static boolean DIRTY_TRACE = false;
	public static boolean PRETTY_SQL_OUTPUT = false;

    /**
     * Skyve's framework logger
     * <p>
     * Replace with someting like this:
     * <p>
     * <code>
     * private final org.slf4j.Logger logger = org.skyve.util.logging.SkyveLoggerFactory.getLogger(MyClass.class);
     * </code>
     * 
     * @deprecated This logger will be removed; please switch to using
     *             a logger named appropriately for the class doing the logging.
     *             For example <a href="https://www.slf4j.org/manual.html#typical_usage">
     *             see the Typical usage pattern suggested by slf4j</a>.
     * 
     */
    @Deprecated(since = "9.3.0", forRemoval = true)
    public static final java.util.logging.Logger LOGGER = java.util.logging.Logger.getLogger(Category.LEGACY.getName());

    private static final Logger utilLogger = SkyveLoggerFactory.getLogger(UtilImpl.class);

	// the name of the application archive, e.g. typically projectName.war or projectName.ear
	public static String ARCHIVE_NAME;
	
	// whether the DevLoginFilter is turned on or not
	public static boolean DEV_LOGIN_FILTER_USED = false;
	
	// This is set in the web.xml but defaults to windows
	// as a dev environment for design time and generation gear
	public static String CONTENT_DIRECTORY = "/_/Apps/content/";

	// The cron expression to use to fire off the content garbage collection
	// Defaults to run at 7 past the hour every hour.
	public static String CONTENT_GC_CRON = "0 7 0/1 1/1 * ? *";

	// The age in minutes content must be to be eligible for garbage collection
	public static int CONTENT_GC_ELIGIBLE_AGE_MINUTES = 720;

	// The cron expression to use to fire off the evict expired state job
	// Defaults to run at 37 past midnight every day.
	public static String STATE_EVICT_CRON = "0 37 0 1/1 * ? *";

	// Should the attachments be stored on the file system or inline.
	public static boolean CONTENT_FILE_STORAGE = true;

	// Should the attachments be stored on the file system with file suffixes or not.
	// This makes the content files more accessible if on an accessible file system.
	public static boolean CONTENT_FILE_SUFFIXES = false;

	// The arguments to send to the JDBC TCP server when running the content management in server mode.
	public static String CONTENT_JDBC_SERVER_ARGS = null;

	// The URL to connect to the REST server when running the content management in server mode.
	public static String CONTENT_REST_SERVER_URL = null;

	// Backup folder - defaults to <content.directory>
	// If defined it must exist at startup.
	public static String BACKUP_DIRECTORY = null;
	
	// A class to load to provide external cloud backups.
	public static String BACKUP_EXTERNAL_BACKUP_CLASS = null;
	
	// Properties required to connect to a cloud provider for backup storage
	public static Map<String, Object> BACKUP_PROPERTIES = null;

	// Maximum number of zip entries to extract from a backup archive before aborting (zip bomb protection)
	public static int BACKUP_RESTORE_MAX_EXTRACT_ENTRIES = 10_000;

	// Maximum total uncompressed size in MB to extract from a backup archive before aborting (zip bomb protection)
	public static int BACKUP_RESTORE_MAX_EXTRACT_SIZE_MB = 500;

	// Allowed file upload file names - default is a blacklist of harmful "executable" files
	public static String UPLOADS_FILE_WHITELIST_REGEX = "^.+\\.(?!(ADE|ADP|APP|ASA|ASP|BAS|BAT|CAB|CER|CHM|CMD|COM|CPL|CRT|CSH|DLL|DOCM|DOTM|EXE|FXP|HLP|HTA|HTR|INF|INS|ISP|ITS|JS|JSE|KSH|LNK|MAD|MAF|MAG|MAM|MAQ|MAR|MAS|MAT|MAU|MAV|MAW|MDA|MDB|MDE|MDT|MDW|MDZ|MSC|MSI|MSP|MST|OCX|OPS|PCD|PIF|POTM|PPAM|PPSM|PPTM|PRF|PRG|REG|SCF|SO|SCR|SCT|SHB|SHS|TMP|URL|VB|VBE|VBS|VBX|VSMACROS|VSS|VST|VSW|WS|WSC|WSF|WSH|XLAM|XLSB|XLSM|XSTM|XSL)$)([^.]+$)";
	
	// Max file upload size - default is 10MB the same as wildfly default
	public static int UPLOADS_FILE_MAXIMUM_SIZE_IN_MB = 10;
	
	// Allowed content upload file names - default is a blacklist of harmful "executable" files
	public static String UPLOADS_CONTENT_WHITELIST_REGEX = UPLOADS_FILE_WHITELIST_REGEX;
	
	// Max content upload size - default is 10MB the same as wildfly default
	public static int UPLOADS_CONTENT_MAXIMUM_SIZE_IN_MB = UPLOADS_FILE_MAXIMUM_SIZE_IN_MB;

	// Allowed image upload file names - default is a blacklist of harmful "executable" files
	public static String UPLOADS_IMAGE_WHITELIST_REGEX = UPLOADS_FILE_WHITELIST_REGEX;
	
	// Max image upload size - default is 10MB the same as wildfly default
	public static int UPLOADS_IMAGE_MAXIMUM_SIZE_IN_MB = UPLOADS_FILE_MAXIMUM_SIZE_IN_MB;

	// Allowed video upload file names - default is common browser/mobile video containers
	public static String UPLOADS_VIDEO_WHITELIST_REGEX = "^.+\\.(MP4|WEBM|MOV|M4V|OGV|AVI)$";

	// Max video upload size - default is 100MB for about one minute of typical mobile video
	public static int UPLOADS_VIDEO_MAXIMUM_SIZE_IN_MB = 100;

	// Allowed bizport upload file names - default is a XLS and XLSX files
	public static String UPLOADS_BIZPORT_WHITELIST_REGEX = "^.+\\.(XLS|XLSX)$";
	
	// Max bizport upload size - default is 10MB the same as wildfly default
	public static int UPLOADS_BIZPORT_MAXIMUM_SIZE_IN_MB = UPLOADS_FILE_MAXIMUM_SIZE_IN_MB;

	// Timeout (in seconds) to wait for a new PushMessage before sending a keep-alive.
	public static int PUSH_KEEP_ALIVE_TIME_IN_SECONDS = 20;

	// Maximum number of pending push messages to buffer per SSE client before dropping the oldest.
	public static int PUSH_MESSAGE_QUEUE_SIZE = 256;

	// Timeout (in seconds) to wait for a single SSE send to complete before treating the client as stale.
	public static int PUSH_SEND_TIMEOUT_IN_SECONDS = 30;

	// Maximum number of concurrent SSE receivers (browser tabs/connections) allowed per user.
	// When exceeded, the oldest receiver for that user is evicted. 0 means no limit.
	public static int PUSH_MAX_RECEIVERS_PER_USER = 5;

	// Maximum number of concurrent push receivers across all users.
	// 0 means no global limit.
	public static int PUSH_MAX_RECEIVERS_TOTAL = 0;

	// How long (in seconds) since the last successful send before a receiver is considered stale.
	// The reaper runs on this same interval. 0 means no reaper.
	public static int PUSH_STALE_RECEIVER_TIMEOUT_IN_SECONDS = 60;

	/**
	 * The {@code async.threads} setting: how many threads run after-commit actions, {@code EXT.runAsync} and
	 * {@code EXT.callAsync} work and asynchronous mail. At least 1. Defaults to 2.
	 */
	public static int ASYNC_THREADS = 2;

	/**
	 * The {@code async.queueSize} setting: how many batches of after-commit actions and async calls can wait for a
	 * thread; when it is full, the work runs on the thread that handed it over. At least 1. Defaults to 1000.
	 */
	public static int ASYNC_QUEUE_SIZE = 1000;

	/**
	 * The {@code async.shutdownTimeInSeconds} setting: the longest an undeploy or server stop waits for queued and
	 * running async work to finish before it interrupts the running work and drops the rest. The wait ends as soon as
	 * the work has finished, so an idle executor adds nothing. 0 does not wait. At least 0. Defaults to 10.
	 */
	public static int ASYNC_SHUTDOWN_TIME_IN_SECONDS = 10;

	// Where to look for add-ins - defaults to <content.directory>/addins/
	public static String ADDINS_DIRECTORY = null;

    // Where to store/retrieve archive documents (Audits, etc)
    public static ArchiveConfig ARCHIVE_CONFIG = ArchiveConfig.DISABLED;

	/**
	 * The {@code cockpit.notificationRetentionDays} setting: how many days after it was read a read cockpit
	 * notification is kept before it is purged. Defaults to 30.
	 */
	public static int COCKPIT_NOTIFICATION_RETENTION_DAYS = 30;

	/**
	 * The {@code cockpit.unreadNotificationRetentionDays} setting: how many days after it was created an unread cockpit
	 * notification is kept before it is purged. At least {@link #COCKPIT_NOTIFICATION_RETENTION_DAYS}. Defaults to 365.
	 */
	public static int COCKPIT_UNREAD_NOTIFICATION_RETENTION_DAYS = 365;

	/**
	 * The {@code cockpit.digestIntervalMinutes} setting: how many minutes pass between two runs of a customer's email
	 * digest of unread messages. At least 1. Defaults to 15.
	 */
	public static int COCKPIT_DIGEST_INTERVAL_MINUTES = 15;

	/**
	 * The {@code cockpit.digestDelayMinutes} setting: how many minutes a message or mention notification stays unread
	 * before an email digest includes it. At least the 15 minutes a message can be edited. Defaults to 30.
	 */
	public static int COCKPIT_DIGEST_DELAY_MINUTES = 30;

	/**
	 * The {@code cockpit.digestIncludesText} setting: whether the email digest shows the messages' text and authors;
	 * when false it lists only the conversations and their counts. Defaults to true.
	 */
	public static boolean COCKPIT_DIGEST_INCLUDES_TEXT = true;

	// The number of thumb nails that can be made at once - 0 means half the processors.
	// Either way it is no more than a quarter of the maximum heap allows, at up to 128MB per thumb nail for the default
	// maximumDimension of 2048 (a photo taken on its side is turned upright in a copy), so making thumb nails uses at most
	// about a quarter of the heap.
	// Other requests wait their turn. Stored thumb nails are served without waiting.
	// A request that cannot start within 60 seconds (a safety limit) gets a 503 (Service Unavailable) response.
	public static int THUMBNAIL_CONCURRENT_THREADS = 0;

	// The sub-sampling doesn't kick in until the image's largest dimension is at least double the target size
	// Then it sub-samples pixels by 2, 3 etc.
	// You can calculate the approximate max memory used per image with
	// targetSize * 2 (double width) * targetSize * 2 (double height) * 4 (ARGB bytes per pixel) / 1024 (KB) / 1024 (MB)
	// assuming the images are relatively square.
	// target of 256 = max 1MB; target of 512 = max 4MB, target of 1024 = max 16MB per image.
	// This applies to an image read without a size, such as an original with its markup drawn in.
	// A thumbnail is instead decoded at between once and twice its own size, so it shrinks smoothly - see maximumDimension.
	public static int THUMBNAIL_SUBSAMPLING_MINIMUM_TARGET_SIZE = 512;

	// The largest width or height in pixels of a requested thumbnail or dynamic image; a bigger image is shrunk to fit, keeping its shape.
	// A requested thumbnail fits a square of its larger side rounded up to 64, 128, 256 and so on, up to this size,
	// so a request can only choose from a few sizes, and only a few are stored per image.
	// This limits the memory a thumbnail can use: one of up to half this size decodes at most maximumDimension squared
	// pixels at 4 bytes each (16MB for 2048), and one of this size at most (2 x maximumDimension) squared (64MB for 2048).
	// An image of more than 256 megapixels is not read at all, and shows its file type icon.
	// It must be a whole number greater than 0.
	public static int THUMBNAIL_MAXIMUM_DIMENSION = 2048;

	// Thumbnails can be stored on the file system or generated on the fly each time.
	// Nothing is stored when the drive has less than 10% of its space free.
	// An attachment's thumbnails are deleted with it by content garbage collection.
	// Making thumbnails still takes CPU, so rate limit the content and resources URLs at your reverse proxy.
	public static boolean THUMBNAIL_FILE_STORAGE = true;

	// Where to put thumbnails if fileStorage is true - defaults to <content.directory>/SKYVE_THUMBNAILS/
	// Skyve will recreate this folder if it is deleted whilst running but if defined it must exist at startup.
	public static String THUMBNAIL_DIRECTORY = null;
	
	// This is set in web.xml and should only be used when the APP server in use
	// doesn't allow us to get the absolute path of a resource - jboss 4.0.5.GA, WebLogic or any zipped deployment
	public static String APPS_JAR_DIRECTORY;

	public static boolean DEV_MODE = false;

	// If true, determine everything accessible to a user based on the skyve metadata and block access to anything else
	public static boolean ACCESS_CONTROL = true;
	
	// If it is null, then the login infrastructure will prompt for the customer name.
	// If it is set, the customer will be set to that value always.
	// This property is also used for single sign on purposes.
	public static String CUSTOMER = null;

	// eg https://www.bizhub.com.au
	public static String SERVER_URL = null;
	// eg /bizhub/web
	public static String SKYVE_CONTEXT = null;
	// eg /init.biz
	public static String HOME_URI = null;

	// This is the path on the server file system of the web context root
	public static String SKYVE_CONTEXT_REAL_PATH = null;

	// This is the path on the server file system of the properties file
	public static String PROPERTIES_FILE_PATH = null;
	
	// Implementations of Key SKYVE classes
	public static String SKYVE_REPOSITORY_CLASS = null;
	public static String SKYVE_PERSISTENCE_CLASS = null;
	public static String SKYVE_DYNAMIC_PERSISTENCE_CLASS = null;
	public static String SKYVE_CONTENT_MANAGER_CLASS = null;
	public static String SKYVE_NUMBER_GENERATOR_CLASS = null;
	public static String SKYVE_CUSTOMISATIONS_CLASS = null;
	public static String SKYVE_GEOIP_SERVICE_CLASS = null;
	public static String SKYVE_MAIL_SERVICE_CLASS = null;
	public static String SKYVE_SMS_SERVICE_CLASS = null;
	/** The {@code factories.dialogsClass} setting: the dialogs service class, or {@code null} for the default. */
	public static String SKYVE_DIALOGS_CLASS = null;
	/** The {@code factories.connectionCustomiserClass} setting: the connection customiser class, or {@code null} for none. */
	public static String SKYVE_CONNECTION_CUSTOMISER_CLASS = null;

	// The directory used for temp files for file uploads etc
	public static final String TEMP_DIRECTORY = System.getProperty("java.io.tmpdir");

	// For caches
	// Cache folder - defaults to <content.directory>/SKYVE_CACHE/
	// Skyve will create this folder at startup but if defined it must exist at startup.
	public static String CACHE_DIRECTORY = null;
	// Determines if caches will create a random folder under the cache folder per Skyve instance
	// This is useful for clustered Skyve servers using the same volume and blue/green deployments
	// but can only be used if no caches are set as persistent
	public static boolean CACHE_MULTIPLE = false;
	// Set in test classes to ensure EHCaches are never set to be persistent when testing
	public static boolean FORCE_NON_PERSISTENT_CACHING = false; 
	public static ConversationCacheConfig CONVERSATION_CACHE = null;
	/**
	 * The cache of the conversations agents drive through the agent service (state.agentConversations), apart from the
	 * browser's {@link #CONVERSATION_CACHE}. Set by the context listener from the required section, or by a test harness.
	 */
	public static @Nullable AgentConversationCacheConfig AGENT_CONVERSATION_CACHE = null;
	public static SessionCacheConfig SESSION_CACHE = null;
	public static GeoIPCacheConfig GEO_IP_CACHE = null;
	public static List<HibernateCacheConfig> HIBERNATE_CACHES = new ArrayList<>();
	public static boolean HIBERNATE_FAIL_ON_MISSING_CACHE = false;
	public static List<CacheConfig<? extends Serializable, ? extends Serializable>> APP_CACHES = new ArrayList<>();

	// For database
	public static Map<String, DataStore> DATA_STORES = new TreeMap<>();
	public static DataStore DATA_STORE = null;
	public static boolean DDL_SYNC = true;
	public static String CATALOG = null;
	public static String SCHEMA = null;
	
	// For E-Mail
	public static String SMTP = null;
	public static int SMTP_PORT = 0;
	public static String SMTP_UID = null;
	public static String SMTP_PWD = null;
	// Extra java mail properties
	public static Map<String, String> SMTP_PROPERTIES = null;
	// Extra java mail headers
	public static Map<String, String> SMTP_HEADERS = null;
	public static String SMTP_SENDER = null;
	// used to intercept all email and send to this test email account
	public static String SMTP_TEST_RECIPIENT = null;
	// used to switch whether to send an email or not - false to actually send the email
	public static boolean SMTP_TEST_BOGUS_SEND = false;
	// used to switch whether MailLog stores a masked plain-text body excerpt - false to always redact
	public static boolean SMTP_LOG_BODY_EXCERPT = false;
	// used to switch whether MailLog stores the mail attachments as a zip - false to store attachment file names only
	public static boolean SMTP_LOG_ATTACHMENTS = false;
	// the maximum total size in bytes of the attachments stored against a single MailLog
	public static final long DEFAULT_SMTP_LOG_ATTACHMENTS_MAX_BYTES = 5242880L;
	public static long SMTP_LOG_ATTACHMENTS_MAX_BYTES = DEFAULT_SMTP_LOG_ATTACHMENTS_MAX_BYTES;

	// Map Keys
	@SuppressWarnings("java:S115") // Suppress "Constant names should comply with a naming convention" as these are not constants but enum values
	public enum MapType {
		gmap, leaflet;
	}
	public static MapType MAP_TYPE = MapType.leaflet;
	// the layers to display on the map backdrop
	public static String MAP_LAYERS = null;
	// opening a new empty map will centre here
	public static String MAP_CENTRE = null;
	// opening a new empty map will apply this zoom level
	public static int MAP_ZOOM = 1;

	// API Keys etc
	public static String GOOGLE_MAPS_V3_API_KEY = null;
	public static String GOOGLE_RECAPTCHA_SITE_KEY = null;
	public static String GOOGLE_RECAPTCHA_SECRET_KEY = null;
	public static String CLOUDFLARE_TURNSTILE_SITE_KEY = null;
	public static String CLOUDFLARE_TURNSTILE_SECRET_KEY = null;
	public static String CKEDITOR_CONFIG_FILE_URL = "";
	public static String GEO_IP_KEY = null;
	// NB This is a thread-safe set because it can be changed in setup UI on the fly
	@SuppressWarnings("java:S1319") // Expose the thread-safe implementation
	public static CopyOnWriteArraySet<String> GEO_IP_COUNTRY_CODES = null;
	public static boolean GEO_IP_WHITELIST = true;

	// null = prod, could be dev, test, uat or another arbitrary environment
	public static String ENVIRONMENT_IDENTIFIER = null;
	
	// email address for error.jsp
	public static String SUPPORT_EMAIL_ADDRESS = null;

	// Should scheduled jobs be manipulated by the database.
	public static boolean JOB_SCHEDULER = true;

	// Password hashing algorithm - usually argon2, bcrypt, pbkdf2, scrypt.
	@SuppressWarnings("java:S2068") // false positive - this is not a hard coded password, it's a hashing algorithm that we need to specify for security purposes
	public static String PASSWORD_HASHING_ALGORITHM = "argon2";
	// Number of days until a password change is required - Use null to indicate no password aging
	public static int PASSWORD_EXPIRY_IN_DAYS = 0;
	// Number of previous passwords to check for duplicates - Use null to indicate no password history
	public static int PASSWORD_HISTORY_RETENTION = 0;
	// Number of sign in attempts until the user account is locked - Use null to indicate no account lockout
	public static int ACCOUNT_LOCKOUT_THRESHOLD = 3;
	// Number of seconds per failed sign in attempt to lock the account for - Only relevant if account lockout is in use.
	public static int ACCOUNT_LOCKOUT_DURATION_MULTIPLE_IN_SECONDS = 10;
	// How long to remember a login on a device (if checked)
	public static int REMEMBER_ME_TOKEN_TIMEOUT_HOURS = 336; // 336hrs = 14 days
	// Determines whether or not HaveIBeenPwned API is used as part of password validation
	public static boolean CHECK_FOR_BREACHED_PASSWORD = true;
	// Enables new users to register for an account when true, requires email
	public static boolean ACCOUNT_ALLOW_SELF_REGISTRATION = false;
	// google auth client id
	public static String AUTHENTICATION_GOOGLE_CLIENT_ID = null;
	// google auth secret
	public static String AUTHENTICATION_GOOGLE_SECRET = null;
	// facebook auth client id
	public static String AUTHENTICATION_FACEBOOK_CLIENT_ID = null;
	// facebook auth secret
	public static String AUTHENTICATION_FACEBOOK_SECRET = null;
	// github auth client id
	public static String AUTHENTICATION_GITHUB_CLIENT_ID = null;
	// github auth secret
	public static String AUTHENTICATION_GITHUB_SECRET = null;

	// azure AD auth client id
	public static String AUTHENTICATION_AZUREAD_CLIENT_ID = null;
	// azure AD auth tenant id
	public static String AUTHENTICATION_AZUREAD_TENANT_ID = null;
	// azure AD auth secret
	public static String AUTHENTICATION_AZUREAD_SECRET = null;

	// The Login URI to forward to
	public static String AUTHENTICATION_LOGIN_URI = "/login";
	// The Logged Out URI to forward to
	public static String AUTHENTICATION_LOGGED_OUT_URI = "/loggedOut";

	// Show setup screen on sign-in for DevOps users
	public static boolean SHOW_SETUP = false;
	
	// Enable/Disable "/health" endpoint to show health status JSON
	public static boolean HEALTH_CHECK = true;
	// Number of seconds to cache the health results to alleviate denial of service
	public static int HEALTH_CACHE_TIME_IN_SECONDS = 60; // 1 min

	// Allow users with the admin.SAILRecorder role to record SAIL scripts (sail.recording)
	public static boolean SAIL_RECORDING = false;
	// The most steps one SAIL recording keeps (sail.maximumSteps)
	public static int SAIL_RECORDING_MAXIMUM_STEPS = 5000;

	/**
	 * The requests one user's agents may make in a minute through the agent endpoint, all of the user's agent tokens
	 * together, on each server (agent.requestsPerMinute); a request over it is answered 429. At least 1.
	 */
	public static int AGENT_REQUESTS_PER_MINUTE = 120;

	/** The default of {@link #AGENT_TASK_MAX_STEPS}: the one place it is written. */
	public static final int DEFAULT_AGENT_TASK_MAX_STEPS = 500;
	/** The default of {@link #AGENT_TASK_MAX_ITERATIONS}: the one place it is written. */
	public static final int DEFAULT_AGENT_TASK_MAX_ITERATIONS = 200;
	/** The default of {@link #AGENT_TASK_MAX_SECONDS}: the one place it is written. */
	public static final int DEFAULT_AGENT_TASK_MAX_SECONDS = 45;
	/** The default of {@link #AGENT_TASK_MAX_DEPTH}: the one place it is written. */
	public static final int DEFAULT_AGENT_TASK_MAX_DEPTH = 5;
	/** The default of {@link #AGENT_TASK_MAX_OPEN_CONVERSATIONS}: the one place it is written. */
	public static final int DEFAULT_AGENT_TASK_MAX_OPEN_CONVERSATIONS = 10;
	/** The default of {@link #AGENT_TASK_STEPS_PER_MINUTE}: the one place it is written. */
	public static final int DEFAULT_AGENT_TASK_STEPS_PER_MINUTE = 3000;
	/** The default of {@link #AGENT_TASK_MAX_STATEMENTS}: the one place it is written. */
	public static final int DEFAULT_AGENT_TASK_MAX_STATEMENTS = 10000;
	/**
	 * The most engine calls one agent task run makes, nested calls included (agent.task.maxSteps). At least 1.
	 */
	public static int AGENT_TASK_MAX_STEPS = DEFAULT_AGENT_TASK_MAX_STEPS;
	/**
	 * The most iterations of one forEach of an agent task (agent.task.maxIterations). At least 1.
	 */
	public static int AGENT_TASK_MAX_ITERATIONS = DEFAULT_AGENT_TASK_MAX_ITERATIONS;
	/**
	 * The most seconds one agent task run takes, checked before each statement and engine call
	 * (agent.task.maxSeconds). At least 1. Its default leaves time inside an MCP client's 60 second tool call timeout.
	 */
	public static int AGENT_TASK_MAX_SECONDS = DEFAULT_AGENT_TASK_MAX_SECONDS;
	/**
	 * How deeply the tasks an agent task run calls may nest (agent.task.maxDepth). At least 1.
	 */
	public static int AGENT_TASK_MAX_DEPTH = DEFAULT_AGENT_TASK_MAX_DEPTH;
	/**
	 * The most conversations one agent task run has open at once (agent.task.maxOpenConversations). At least 1.
	 */
	public static int AGENT_TASK_MAX_OPEN_CONVERSATIONS = DEFAULT_AGENT_TASK_MAX_OPEN_CONVERSATIONS;
	/**
	 * The engine calls one user's agent task runs may make in a minute, all of them together, on each server
	 * (agent.task.stepsPerMinute). At least 1.
	 */
	public static int AGENT_TASK_STEPS_PER_MINUTE = DEFAULT_AGENT_TASK_STEPS_PER_MINUTE;
	/**
	 * The most statements one agent task run executes, those of its calls and every forEach iteration included
	 * (agent.task.maxStatements), so that a loop that makes no engine call ends. At least 1.
	 */
	public static int AGENT_TASK_MAX_STATEMENTS = DEFAULT_AGENT_TASK_MAX_STATEMENTS;

	// These 3 are used to create a user with all roles for the customer assigned, if the user does not already exist
	public static String BOOTSTRAP_CUSTOMER = null;
	public static String BOOTSTRAP_USER = null;
	public static String BOOTSTRAP_EMAIL = null;
	public static String BOOTSTRAP_PASSWORD = null;
	
	// IP tracking configurations
	public static boolean IP_ADDRESS_CHECKS = true;
	public static int IP_ADDRESS_HISTORY_CHECK_COUNT = 1;

	// Security notifications configurations
	public static String SECURITY_NOTIFICATIONS_EMAIL_ADDRESS = null;
	public static boolean GEO_IP_BLOCK_NOTIFICATIONS = true;
	public static boolean PASSWORD_CHANGE_NOTIFICATIONS = true;
	public static boolean DIFFERENT_COUNTRY_LOGIN_NOTIFICATIONS = true;
	public static boolean IP_ADDRESS_CHANGE_NOTIFICATIONS = true;
	public static boolean ACCESS_EXCEPTION_NOTIFICATIONS = true;
	public static boolean SECURITY_EXCEPTION_NOTIFICATIONS = true;
	public static boolean CONCURRENT_SESSION_WARNINGS = true;
	public static boolean CONCURRENT_SESSION_NOTIFICATIONS = true;

	public static boolean PRIMEFLEX = false;
	
	public static Set<String> TWO_FACTOR_AUTH_CUSTOMERS = null;
	public static int TWO_FACTOR_AUTH_RESEND_COOLDOWN_SECONDS = 60;
	
	// for skyve script
	/**
	 * Absolute path on the filesystem to the source directory where modules live.
	 * E.g. c:/workspace/project/src/main/java
	 */
	public static String MODULE_DIRECTORY = null;

	private static String absoluteBasePath;

	@SuppressWarnings("java:S3776")
	public static @Nullable String getAbsoluteBasePath() {
		if (absoluteBasePath == null) {
			if (APPS_JAR_DIRECTORY != null) {
				absoluteBasePath = APPS_JAR_DIRECTORY;
			}
			else {
				URL url = Thread.currentThread().getContextClassLoader().getResource("schemas/common.xsd");
				if (url == null) {
				    utilLogger.error("Cannot determine absolute base path. Where is schemas/common.xsd?");
					ClassLoader cl = Thread.currentThread().getContextClassLoader();
					if (cl instanceof URLClassLoader urlcl) {
					    utilLogger.error("The context classloader paths are:-");
						for (URL entry : urlcl.getURLs()) {
						    utilLogger.error(entry.getFile());
						}
					}
					else {
					    utilLogger.error("Cannot determine the context classloader paths...");
					}
				}
				else {
					absoluteBasePath = URLDecoder.decode(url.getPath(), StandardCharsets.UTF_8);
					absoluteBasePath = absoluteBasePath.substring(0, absoluteBasePath.length() - 18); // remove schemas/common.xsd
					absoluteBasePath = absoluteBasePath.replace('\\', '/');
				}
			}
		}

		return absoluteBasePath;
	}

	@SuppressWarnings("unchecked")
	public static @Nullable Map<String, Object> readJSONConfig(@Nonnull InputStream inputStream) throws Exception {
		String json = null;
		try (Scanner scanner = new Scanner(inputStream)) {
			json = scanner.useDelimiter("\\Z").next();
		}
		
		// minify the file to remove any comments
		json = Minifier.minify(json);

		return (Map<String, Object>) JSON.unmarshall(json);
	}

	@SuppressWarnings("unchecked")
	public static final @Nonnull <T extends Serializable> T cloneBySerialization(@Nonnull T object) {
		return (T) SerializationHelper.clone(object);
	}

	public static final @Nonnull <T extends Serializable> T cloneToTransientBySerialization(@Nonnull T object) {
		if (object instanceof List<?> list) {
			for (Object element : list) {
				if (element instanceof AbstractPersistentBean bean) {
					populateFully(bean);
				}
			}
		}
		else if (object instanceof AbstractPersistentBean bean) {
			populateFully(bean);
		}

		T result = cloneBySerialization(object);
		setTransient(result);

		return result;
	}

	/**
	 * Recurse the bean ensuring that everything is touched and loaded from the database.
	 * 
	 * @param bean The bean to load.
	 */
	public static void populateFully(final @Nonnull Bean bean) {
		User user = CORE.getUser();
		Customer customer = user.getCustomer();

		Module module = customer.getModule(bean.getBizModule());
		Document document = module.getDocument(customer, bean.getBizDocument());

		// Ensure that everything is loaded
		new BeanVisitor(true, false) {
			@Override
			protected boolean accept(@Nonnull String binding,
										@Nonnull Document documentAccepted,
										@Nullable Document owningDocument,
										@Nullable Relation owningRelation,
										@Nonnull Bean beanAccepted) {
				// do nothing - just visiting loads the instance from the database
				return true;
			}
		}.visit(document, bean, customer);
	}

	/**
	 * Utility method to ensure that CDI injects are performed on existing (newly created) objects.
	 * @param target	The target object to inject dependencies into (recursively)
	 */
	public static void inject(@Nonnull Object target) {
		BeanProvider.injectFields(target);
	}
	
	/**
	 * Utility method that tries to properly initialise the persistence layer proxies used by lazy loading.
	 * 
	 * @param <T>
	 * @param possibleProxy The possible proxy
	 * @return the resolved proxy or possibleProxy
	 */
	@SuppressWarnings("unchecked")
	public static @Nullable <T> T deproxy(@Nullable T possibleProxy) throws ClassCastException {
		if (possibleProxy instanceof HibernateProxy hibernateProxy) {
			return (T) hibernateProxy.getHibernateLazyInitializer().getImplementation();
		}

		return possibleProxy;
	}

	@SuppressWarnings("java:S3776")
	public static void setTransient(@Nullable Object object) {
		if (object instanceof List<?> list) {
			for (Object element : list) {
				setTransient(element);
			}
		}
		else if (object instanceof AbstractPersistentBean bean) {
			bean.setBizId(UUIDv7.create().toString());
			bean.setBizLock(null);
			bean.setBizVersion(null);

			// set references transient if applicable
			Customer customer = AbstractPersistence.get().getUser().getCustomer();
			Module module = customer.getModule(bean.getBizModule());
			Document document = module.getDocument(customer, bean.getBizDocument());

			for (String referenceName : document.getReferenceNames()) {
				Reference reference = document.getNullSafeReferenceByName(referenceName);
				if (reference.isPersistent()) {
					if (reference instanceof Association association) {
						if (association.getType() != AssociationType.aggregation) {
							setTransient(BindUtil.get(bean, referenceName));
						}
					}
					else if ((reference instanceof Collection collection) && 
								(collection.getType() != CollectionType.aggregation)) {
						// set each element of the collection transient
						setTransient(BindUtil.get(bean, referenceName));
					}
				}
			}
		}
	}

	// set the data group of a bean and all its children
	@SuppressWarnings("java:S3776")
	public static void setDataGroup(@Nullable Object object, @Nullable String bizDataGroupId) {
		if (object instanceof List<?> list) {
			for (Object element : list) {
				setDataGroup(element, bizDataGroupId);
			}
		}
		else if (object instanceof AbstractPersistentBean bean) {
			bean.setBizDataGroupId(bizDataGroupId);

			// set the bizDatagroup of references if applicable
			Customer customer = AbstractPersistence.get().getUser().getCustomer();
			Module module = customer.getModule(bean.getBizModule());
			Document document = module.getDocument(customer, bean.getBizDocument());

			for (String referenceName : document.getReferenceNames()) {
				Reference reference = document.getNullSafeReferenceByName(referenceName);
				if (reference.isPersistent()) {
					if (reference instanceof Association association) {
						if (association.getType() != AssociationType.aggregation) {
							setDataGroup(BindUtil.get(bean, referenceName), bizDataGroupId);
						}
					}
					else if ((reference instanceof Collection collection) && 
								(collection.getType() != CollectionType.aggregation)) {
						// set each element of the collection transient
						setDataGroup(BindUtil.get(bean, referenceName), bizDataGroupId);
					}
				}
			}
		}
	}

	/**
	 * Process and transform empty Strings.
	 * 
	 * @param value The String.
	 * @return null, if the trimmed value is empty, otherwise value.
	 */
	public static @Nullable String processStringValue(@Nullable String value) {
		String result = value;

		if (result != null) {
			result = result.trim();
			if (result.isEmpty()) {
				result = null;
			}
		}

		return result;
	}
	
	/**
	 * Change unicode text to ascii.
	 */
	public static @Nonnull String unidecode(@Nonnull String value) {
		return Junidecode.unidecode(value);
	}

	/**
	 * Checks that the module directory:
	 * <ul>
	 * <li>ends with a trailing slash
	 * <li>ends with modules
	 * </ul>
	 * 
	 * @param path The supplied content path
	 * @return The updated path if any slashes or <code>/modules</code> need to be added
	 */
	@SuppressWarnings("java:S1075") // always use *nix style slashes internally
	public static @Nullable String cleanupModuleDirectory(final @Nullable String path) {
		if ((path != null) && (! path.isEmpty())) {
			String updatedPath = path;

			// strip the trailing slash if any
			if (path.endsWith("/") || path.endsWith("\\")) {
				updatedPath = path.substring(0, path.length() - 1);
			}

			if (! updatedPath.endsWith("modules")) {
				updatedPath = updatedPath + "/modules/";
			}

			if ((! updatedPath.endsWith("/")) && (! updatedPath.endsWith("\\"))) {
				updatedPath = updatedPath + "/";
			}

			return updatedPath;
		}

		return path;
	}

    public static record ArchiveConfig(
            int exportRuntimeSec,
            int exportBatchSize,
            @Nullable List<ArchiveDocConfig> docConfigs,
            @Nullable ArchivedDocumentCacheConfig cacheConfig, 
            @Nonnull ArchiveSchedule schedule) {

        protected static final String ARCHIVE_DIR = "archive";
        protected static final String INDEX_DIR = "index";

        public static final ArchiveConfig DISABLED = new ArchiveConfig(-1, -1, emptyList(),
                ArchivedDocumentCacheConfig.DEFAULT, ArchiveSchedule.DEFUALT);

        /**
         * Is the archiving process enabled to run on a cron schedule?
         */
        public boolean cronScheduleEnabled() {

            return StringUtils.trimToNull(schedule().cron()) != null;
        }

        public @Nonnull Optional<ArchiveDocConfig> findArchiveDocConfig(@Nullable String module, @Nullable String document) {

            if (docConfigs == null || module == null || document == null) {
                return Optional.empty();
            }

            return docConfigs.stream()
                             .filter(adc -> module.equals(adc.module()))
                             .filter(adc -> document.equals(adc.document()))
                             .findFirst();
        }

        /**
         * Finds the archive configuration of the referenced document; a typed shortcut for
         * {@link #findArchiveDocConfig(String, String)}. It matches the module and document names exactly as the
         * archive configuration writes them, which is normally the owning module. So a document that a module only
         * references (<code>&lt;document ref="..." moduleRef="..."/&gt;</code>) is found through the referencing
         * module's enum only if the configuration names that module.
         *
         * @param document The compile-time document reference
         * @return The archive configuration, or an empty optional when the document isn't archived
         */
        public @Nonnull Optional<ArchiveDocConfig> findArchiveDocConfig(@Nonnull ModuleDocument document) {
            return findArchiveDocConfig(document.moduleName(), document.documentName());
        }

        public static record ArchiveDocConfig(@Nonnull String module, @Nonnull String document, @Nonnull String directory, int retainDeletedDocumentsDays) {

            /**
             * Creates the archive configuration of the referenced document; a typed shortcut for
             * {@link #ArchiveDocConfig(String, String, String, int)}. The module and document names are recorded as
             * given, so pass the owning module's constant, such as <code>AdminDocument.MAIL_LOG</code>.
             *
             * @param document The compile-time document reference
             * @param directory The directory, within the content archive directory, of the document's archive files
             * @param retainDeletedDocumentsDays How many days an archived bean stays in the database before it is deleted
             */
            public ArchiveDocConfig(@Nonnull ModuleDocument document, @Nonnull String directory, int retainDeletedDocumentsDays) {
                this(document.moduleName(), document.documentName(), directory, retainDeletedDocumentsDays);
            }

            /**
             * The directory we will store exported documents in <em>.archive</em> files
             * 
             * @return
             */
            public @Nonnull Path getArchiveDirectory() {
                return Path.of(CONTENT_DIRECTORY, ARCHIVE_DIR, this.directory);
            }

            /**
             * The directory (within the archive directory) where the lucene index is located.
             * 
             * @return
             */
            public @Nonnull Path getIndexDirectory() {
                return getArchiveDirectory().resolve(INDEX_DIR);
            }
        }
        
        public static record ArchiveSchedule(@Nonnull String cron, @Nonnull String customerName, @Nonnull String userName) {

            public static final ArchiveSchedule DEFUALT = new ArchiveSchedule("", "", "");

            public @Nonnull User getUser() {
                SuperUser u = new SuperUser();
                u.setName(userName());
                u.setId(userName());
                u.setCustomerName(customerName());
                return u;
            }
        }
    }

    @SuppressWarnings("java:S2068") // false positive - this is not a hard coded password, it's a hashing algorithm that we need to specify for security purposes
    public static void clear() {
    	// reset the state of this class (mostly static) to what it would be on JVM startup
    	CONFIGURATION = null;
    	OVERRIDE_CONFIGURATION = null;
    	
    	XML_TRACE = false;
    	HTTP_TRACE = false;
    	QUERY_TRACE = false;
    	COMMAND_TRACE = false;
    	FACES_TRACE = false;
    	SQL_TRACE = false;
    	CONTENT_TRACE = false;
    	SECURITY_TRACE = false;
    	BIZLET_TRACE = false;
    	DIRTY_TRACE = false;
    	PRETTY_SQL_OUTPUT = false;
    	
    	ARCHIVE_NAME = null;
    	
    	DEV_LOGIN_FILTER_USED = false;
    	
    	CONTENT_DIRECTORY = "/_/Apps/content/";
    	CONTENT_GC_CRON = "0 7 0/1 1/1 * ? *";
    	CONTENT_GC_ELIGIBLE_AGE_MINUTES = 720;
    	STATE_EVICT_CRON = "0 37 0 1/1 * ? *";
    	CONTENT_FILE_STORAGE = true;
    	CONTENT_FILE_SUFFIXES = false;
    	CONTENT_JDBC_SERVER_ARGS = null;
    	CONTENT_REST_SERVER_URL = null;
    	BACKUP_DIRECTORY = null;
    	BACKUP_EXTERNAL_BACKUP_CLASS = null;
    	BACKUP_PROPERTIES = null;
    	BACKUP_RESTORE_MAX_EXTRACT_ENTRIES = 10_000;
    	BACKUP_RESTORE_MAX_EXTRACT_SIZE_MB = 500;
    	
    	UPLOADS_FILE_WHITELIST_REGEX = "^.+\\.(?!(ADE|ADP|APP|ASA|ASP|BAS|BAT|CAB|CER|CHM|CMD|COM|CPL|CRT|CSH|DLL|DOCM|DOTM|EXE|FXP|HLP|HTA|HTR|INF|INS|ISP|ITS|JS|JSE|KSH|LNK|MAD|MAF|MAG|MAM|MAQ|MAR|MAS|MAT|MAU|MAV|MAW|MDA|MDB|MDE|MDT|MDW|MDZ|MSC|MSI|MSP|MST|OCX|OPS|PCD|PIF|POTM|PPAM|PPSM|PPTM|PRF|PRG|REG|SCF|SO|SCR|SCT|SHB|SHS|TMP|URL|VB|VBE|VBS|VBX|VSMACROS|VSS|VST|VSW|WS|WSC|WSF|WSH|XLAM|XLSB|XLSM|XSTM|XSL)$)([^.]+$)";
    	UPLOADS_FILE_MAXIMUM_SIZE_IN_MB = 10;
    	
    	UPLOADS_CONTENT_WHITELIST_REGEX = UPLOADS_FILE_WHITELIST_REGEX;
    	UPLOADS_CONTENT_MAXIMUM_SIZE_IN_MB = UPLOADS_FILE_MAXIMUM_SIZE_IN_MB;
    	UPLOADS_IMAGE_WHITELIST_REGEX = UPLOADS_FILE_WHITELIST_REGEX;
    	UPLOADS_IMAGE_MAXIMUM_SIZE_IN_MB = UPLOADS_FILE_MAXIMUM_SIZE_IN_MB;
    	UPLOADS_VIDEO_WHITELIST_REGEX = "^.+\\.(MP4|WEBM|MOV|M4V|OGV|AVI)$";
    	UPLOADS_VIDEO_MAXIMUM_SIZE_IN_MB = 100;
    	UPLOADS_BIZPORT_WHITELIST_REGEX = "^.+\\.(XLS|XLSX)$";
    	UPLOADS_BIZPORT_MAXIMUM_SIZE_IN_MB = UPLOADS_FILE_MAXIMUM_SIZE_IN_MB;
    	
    	PUSH_KEEP_ALIVE_TIME_IN_SECONDS = 20;
    	PUSH_MESSAGE_QUEUE_SIZE = 256;
    	PUSH_SEND_TIMEOUT_IN_SECONDS = 30;
    	PUSH_MAX_RECEIVERS_PER_USER = 5;
		PUSH_MAX_RECEIVERS_TOTAL = 0;
    	PUSH_STALE_RECEIVER_TIMEOUT_IN_SECONDS = 60;
    	ASYNC_THREADS = 2;
    	ASYNC_QUEUE_SIZE = 1000;
    	ASYNC_SHUTDOWN_TIME_IN_SECONDS = 10;

    	ADDINS_DIRECTORY = null;
        ARCHIVE_CONFIG = ArchiveConfig.DISABLED;
    	COCKPIT_NOTIFICATION_RETENTION_DAYS = 30;
    	COCKPIT_UNREAD_NOTIFICATION_RETENTION_DAYS = 365;
    	COCKPIT_DIGEST_INTERVAL_MINUTES = 15;
    	COCKPIT_DIGEST_DELAY_MINUTES = 30;
    	COCKPIT_DIGEST_INCLUDES_TEXT = true;

    	THUMBNAIL_CONCURRENT_THREADS = 0;
    	THUMBNAIL_SUBSAMPLING_MINIMUM_TARGET_SIZE = 512;
    	THUMBNAIL_MAXIMUM_DIMENSION = 2048;
    	THUMBNAIL_FILE_STORAGE = true;
    	THUMBNAIL_DIRECTORY = null;
    	
    	APPS_JAR_DIRECTORY = null;

    	DEV_MODE = false;
    	ACCESS_CONTROL = true;
    	CUSTOMER = null;
    	SERVER_URL = null;
    	SKYVE_CONTEXT = null;
    	HOME_URI = null;
    	SKYVE_CONTEXT_REAL_PATH = null;
    	PROPERTIES_FILE_PATH = null;
    	
    	SKYVE_REPOSITORY_CLASS = null;
    	SKYVE_PERSISTENCE_CLASS = null;
    	SKYVE_DYNAMIC_PERSISTENCE_CLASS = null;
    	SKYVE_CONTENT_MANAGER_CLASS = null;
    	SKYVE_NUMBER_GENERATOR_CLASS = null;
    	SKYVE_CUSTOMISATIONS_CLASS = null;
    	SKYVE_GEOIP_SERVICE_CLASS = null;
    	SKYVE_MAIL_SERVICE_CLASS = null;
    	SKYVE_SMS_SERVICE_CLASS = null;
    	SKYVE_DIALOGS_CLASS = null;
    	SKYVE_CONNECTION_CUSTOMISER_CLASS = null;

    	CACHE_DIRECTORY = null;
    	CACHE_MULTIPLE = false;
    	FORCE_NON_PERSISTENT_CACHING = false; 
    	CONVERSATION_CACHE = null;
    	AGENT_CONVERSATION_CACHE = null;
    	SESSION_CACHE = null;
    	GEO_IP_CACHE = null;
    	HIBERNATE_CACHES = new ArrayList<>();
    	HIBERNATE_FAIL_ON_MISSING_CACHE = false;
    	APP_CACHES = new ArrayList<>();

    	DATA_STORES = new TreeMap<>();
    	DATA_STORE = null;
    	DDL_SYNC = true;
    	CATALOG = null;
    	SCHEMA = null;
    	
    	SMTP = null;
    	SMTP_PORT = 0;
    	SMTP_UID = null;
    	SMTP_PWD = null;
    	SMTP_PROPERTIES = null;
    	SMTP_HEADERS = null;
    	SMTP_SENDER = null;
    	SMTP_TEST_RECIPIENT = null;
    	SMTP_TEST_BOGUS_SEND = false;
    	SMTP_LOG_BODY_EXCERPT = false;
    	SMTP_LOG_ATTACHMENTS = false;
    	SMTP_LOG_ATTACHMENTS_MAX_BYTES = DEFAULT_SMTP_LOG_ATTACHMENTS_MAX_BYTES;

    	MAP_TYPE = MapType.leaflet;
    	MAP_LAYERS = null;
    	MAP_CENTRE = null;
    	MAP_ZOOM = 1;

    	GOOGLE_MAPS_V3_API_KEY = null;
    	GOOGLE_RECAPTCHA_SITE_KEY = null;
    	GOOGLE_RECAPTCHA_SECRET_KEY = null;
    	CLOUDFLARE_TURNSTILE_SITE_KEY = null;
    	CLOUDFLARE_TURNSTILE_SECRET_KEY = null;
    	CKEDITOR_CONFIG_FILE_URL = "";
    	GEO_IP_KEY = null;
    	GEO_IP_COUNTRY_CODES = null;
    	GEO_IP_WHITELIST = true;

    	ENVIRONMENT_IDENTIFIER = null;
    	
    	SUPPORT_EMAIL_ADDRESS = null;

    	JOB_SCHEDULER = true;

    	PASSWORD_HASHING_ALGORITHM = "argon2";
    	PASSWORD_EXPIRY_IN_DAYS = 0;
    	PASSWORD_HISTORY_RETENTION = 0;
    	ACCOUNT_LOCKOUT_THRESHOLD = 3;
    	ACCOUNT_LOCKOUT_DURATION_MULTIPLE_IN_SECONDS = 10;
    	REMEMBER_ME_TOKEN_TIMEOUT_HOURS = 336; // 336hrs = 14 days
    	CHECK_FOR_BREACHED_PASSWORD = true;
    	ACCOUNT_ALLOW_SELF_REGISTRATION = false;
    	AUTHENTICATION_GOOGLE_CLIENT_ID = null;
    	AUTHENTICATION_GOOGLE_SECRET = null;
    	AUTHENTICATION_FACEBOOK_CLIENT_ID = null;
    	AUTHENTICATION_FACEBOOK_SECRET = null;
    	AUTHENTICATION_GITHUB_CLIENT_ID = null;
    	AUTHENTICATION_GITHUB_SECRET = null;

    	AUTHENTICATION_AZUREAD_CLIENT_ID = null;
    	AUTHENTICATION_AZUREAD_TENANT_ID = null;
    	AUTHENTICATION_AZUREAD_SECRET = null;

    	AUTHENTICATION_LOGIN_URI = "/login";
    	AUTHENTICATION_LOGGED_OUT_URI = "/loggedOut";

    	SHOW_SETUP = false;
    	
    	HEALTH_CHECK = true;
    	HEALTH_CACHE_TIME_IN_SECONDS = 60; // 1 min

    	SAIL_RECORDING = false;
    	SAIL_RECORDING_MAXIMUM_STEPS = 5000;

    	AGENT_REQUESTS_PER_MINUTE = 120;
    	AGENT_TASK_MAX_STEPS = DEFAULT_AGENT_TASK_MAX_STEPS;
    	AGENT_TASK_MAX_ITERATIONS = DEFAULT_AGENT_TASK_MAX_ITERATIONS;
    	AGENT_TASK_MAX_SECONDS = DEFAULT_AGENT_TASK_MAX_SECONDS;
    	AGENT_TASK_MAX_DEPTH = DEFAULT_AGENT_TASK_MAX_DEPTH;
    	AGENT_TASK_MAX_OPEN_CONVERSATIONS = DEFAULT_AGENT_TASK_MAX_OPEN_CONVERSATIONS;
    	AGENT_TASK_STEPS_PER_MINUTE = DEFAULT_AGENT_TASK_STEPS_PER_MINUTE;
    	AGENT_TASK_MAX_STATEMENTS = DEFAULT_AGENT_TASK_MAX_STATEMENTS;

    	BOOTSTRAP_CUSTOMER = null;
    	BOOTSTRAP_USER = null;
    	BOOTSTRAP_EMAIL = null;
    	BOOTSTRAP_PASSWORD = null;
    	
    	SECURITY_NOTIFICATIONS_EMAIL_ADDRESS = null;
    	GEO_IP_BLOCK_NOTIFICATIONS = true;
    	PASSWORD_CHANGE_NOTIFICATIONS = true;
    	DIFFERENT_COUNTRY_LOGIN_NOTIFICATIONS = true;
    	IP_ADDRESS_CHANGE_NOTIFICATIONS = true;
    	ACCESS_EXCEPTION_NOTIFICATIONS = true;
    	SECURITY_EXCEPTION_NOTIFICATIONS = true;

	    	PRIMEFLEX = false;
	    	
	    	TWO_FACTOR_AUTH_CUSTOMERS = null;
	    	TWO_FACTOR_AUTH_RESEND_COOLDOWN_SECONDS = 60;
	    	
	    	MODULE_DIRECTORY = null;

    	absoluteBasePath = null;
    }
}
