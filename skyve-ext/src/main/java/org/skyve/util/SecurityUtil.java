package org.skyve.util;

import java.time.Instant;
import java.time.ZoneId;
import java.time.ZonedDateTime;
import java.time.format.DateTimeFormatter;
import java.util.HashMap;
import java.util.Map;

import org.apache.commons.text.StringTokenizer;
import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.domain.app.admin.SecurityLog;
import org.skyve.domain.messages.DomainException;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.mail.MailServiceStaticSingleton;
import org.skyve.impl.metadata.user.SuperUser;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.persistence.hibernate.AbstractHibernatePersistence;
import org.skyve.impl.security.LegacyBCryptPasswordEncoder;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.HttpServletRequestResponse;
import org.skyve.impl.web.WebContainer;
import org.skyve.metadata.user.User;
import org.skyve.util.logging.SkyveLoggerFactory;
import org.slf4j.Logger;
import org.springframework.security.crypto.argon2.Argon2PasswordEncoder;
import org.springframework.security.crypto.password.DelegatingPasswordEncoder;
import org.springframework.security.crypto.password.PasswordEncoder;
import org.springframework.security.crypto.password.Pbkdf2PasswordEncoder;
import org.springframework.security.crypto.scrypt.SCryptPasswordEncoder;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.servlet.http.HttpServletRequest;

/**
 * Utility class for handling security-related operations.
 * Provides functionality for security logging, password hashing, and IP address handling.
 */
@SuppressWarnings("java:S2068") // Suppress "Hardcoded password" false positives
public class SecurityUtil {
	private static final Logger LOGGER = SkyveLoggerFactory.getLogger(SecurityUtil.class);

	private static final String ANONYMOUS_SECURITY_USER = "securityUser";
	private static final String ARGON2_ALGORITHM = "argon2";
	private static final String HTML_LINE_BREAK = "<br/>";
	private static final String UNKNOWN_IP_ADDRESS = "unknown";
	private static final PasswordEncoder BCRYPT_PASSWORD_ENCODER = new LegacyBCryptPasswordEncoder();

	/**
	 * Prevent instantiation.
	 */
	private SecurityUtil() {
		// nothing to see here
	}

	/**
	 * Creates a security log entry and optionally sends an email notification for the specified exception.
	 * The event type is derived from the exception class name (the class it extends when it is anonymous), and the message
	 * is taken from the exception.
	 *
	 * @param exception The exception that triggered the security event
	 * @param email Whether to attempt sending an email notification
	 * @throws IllegalArgumentException if exception is null
	 */
	public static void log(@Nonnull Exception exception, boolean email) {
		// Get human-readable exception name
		Class<?> exceptionClass = exception.getClass();
		if (exceptionClass.isAnonymousClass()) {
			exceptionClass = exceptionClass.getSuperclass();
		}
		String eventType = exceptionClass.getSimpleName()
				.replaceAll("([a-z])([A-Z]+)", "$1 $2");

		String eventMessage = exception.getMessage();
		String provenance = getProvenance(exception);

		log(eventType, eventMessage, provenance, null, email);
	}

	/**
	 * Creates a security log entry and optionally sends an email notification for a security event.
	 * Uses the current user from the persistence context.
	 *
	 * @param eventType The type of security event (e.g., "Password Change")
	 * @param eventMessage A detailed description of the security event
	 * @param email Whether to attempt sending an email notification
	 * @throws IllegalArgumentException if eventType or eventMessage is null
	 */
	public static void log(@Nonnull String eventType, @Nonnull String eventMessage, boolean email) {
		log(eventType, eventMessage, null, null, email);
	}

	/**
	 * Creates a security log entry and optionally sends an email notification for a security event with a specific user.
	 * Use this method when the user for the security event is not available in the current persistence context.
	 *
	 * @param eventType The type of security event (e.g., "Password Change")
	 * @param eventMessage A detailed description of the security event
	 * @param user The user associated with this security event
	 * @param email Whether to attempt sending an email notification
	 * @throws IllegalArgumentException if eventType, eventMessage, or user is null
	 */
	public static void log(@Nonnull String eventType, @Nonnull String eventMessage, @Nonnull User user, boolean email) {
		log(eventType, eventMessage, null, user, email);
	}

	/**
	 * Creates a security log entry and optionally sends an email notification.
	 * Creates a new persistence instance to handle the logging operation.
	 *
	 * @param eventType The type of security event
	 * @param eventMessage A detailed description of the security event
	 * @param provenance The stack trace information for the event
	 * @param user The user associated with this security event (if null, uses current persistence user)
	 * @param email Whether to attempt sending an email notification
	 * @throws IllegalArgumentException if eventType or eventMessage is null
	 */
	@SuppressWarnings({"java:S3776", "java:S1141", "null", "unused"}) // Complexity OK, nested try OK, null test associated user regardless of interface contract here for robustness
	private static void log(@Nonnull String eventType, @Nonnull String eventMessage, @Nullable String provenance, @Nullable User user, boolean email) {
		// If no user is specified, attempt to retrieve from current persistence
		User associatedUser = user;
		if (associatedUser == null) {
			associatedUser = CORE.getUser();
		}

		// Create a new, temporary persistence
		AbstractHibernatePersistence tempP = (AbstractHibernatePersistence) AbstractPersistence.newInstance();
		try {
			SuperUser superUser;
			if (associatedUser != null) {
				superUser = new SuperUser(associatedUser);
			} else {
				superUser = new SuperUser();
				superUser.setName(ANONYMOUS_SECURITY_USER);
				superUser.setId(ANONYMOUS_SECURITY_USER);

				// Attempt to determine the customer
				String defaultCustomerName = UtilImpl.CUSTOMER;
				if (defaultCustomerName != null) {
					superUser.setCustomerName(defaultCustomerName);
				} else {
					LOGGER.warn("Cannot log as customer is indeterminate");
					return;
				}
			}

			tempP.setUser(superUser);
			tempP.begin();

			try {
				SecurityLog sl = SecurityLog.newInstance(superUser);

				sl.setTimestamp(new Timestamp());

				// Attempt to retrieve thread data
				Thread currentThread = Thread.currentThread();
				if (currentThread != null) {
					sl.setThreadId(Long.valueOf(currentThread.getId()));
					sl.setThreadName(currentThread.getName());
				}

				// Attempt to retrieve source IP
				HttpServletRequestResponse requestResponse = WebContainer.getHttpServletRequestResponse();
				if (requestResponse != null) {
					HttpServletRequest request = requestResponse.getRequest();
					sl.setSourceIP(SecurityUtil.getSourceIpAddress(request));
				} else {
					LOGGER.error("Failed to get HTTP request/response");
				}

				// If we have an associated user, reference
				if (associatedUser != null) {
					sl.setUsername(associatedUser.getName());
					sl.setLoggedInUserId(associatedUser.getId());
				}

				// Store event information
				sl.setEventType(eventType);
				sl.setEventMessage(eventMessage);
				sl.setProvenance(provenance);

				try {
					tempP.upsertBeanTuple(sl);
				} catch (Exception e) {
					LOGGER.error("Failed to save security log entry", e);
				}

				if (email) {
					try {
						email(sl);
					} catch (Exception e) {
						LOGGER.error("Failed to email security log entry", e);
					}
				}
			} catch (Exception e) {
				LOGGER.error("Failed to create security log entry", e);
			} finally {
				try {
					tempP.commit(false);
				} catch (Exception e) {
					LOGGER.error("Failed to commit temporary persistence", e);
				}
			}
		} finally {
			try {
				tempP.close();
			} catch (Exception e) {
				LOGGER.error("Failed to close temporary persistence", e);
			}
		}
	}
	
	/**
	 * Sends an email notification about a security log entry to the configured security notifications or support email address.
	 * The email includes detailed information about the security event.
	 * It is sent off this thread, so a slow mail server does not hold up the request that logged the event;
	 * a failure is logged and recorded in the mail log.
	 *
	 * @param sl The security log entry to be notified about
	 * @throws IllegalArgumentException if sl is null
	 */
	private static void email(@Nonnull SecurityLog sl) {
		// Retrieve email address
		String sendTo = UtilImpl.SECURITY_NOTIFICATIONS_EMAIL_ADDRESS;
		if (sendTo == null) {
			sendTo = UtilImpl.SUPPORT_EMAIL_ADDRESS;
			if (sendTo == null) {
				LOGGER.warn("Cannot send security log notification as no email address is specified");
				return;
			}
		}

		// Check email configuration
		if (MailServiceStaticSingleton.isSmtpServerUnconfigured()) {
			LOGGER.warn("Cannot send security log notification as email is not configured");
			return;
		}

		// Extract event information
		String timestamp = formatTimestampWithServerAndUTCZone(sl.getTimestamp());
		Long threadId = sl.getThreadId();
		String threadName = sl.getThreadName();
		String sourceIP = sl.getSourceIP();
		String username = sl.getUsername();
		String loggedInUserId = sl.getLoggedInUserId();
		String eventType = sl.getEventType();
		String eventMessage = sl.getEventMessage();
		String provenance = sl.getProvenance();

		// Format email content
		// nameEnv is the application name and environment identifier.
		StringBuilder nameEnv = new StringBuilder();
		nameEnv.append("[").append(UtilImpl.ARCHIVE_NAME);
		if (UtilImpl.ENVIRONMENT_IDENTIFIER != null) {
			nameEnv.append(" - ").append(UtilImpl.ENVIRONMENT_IDENTIFIER);
		}
		nameEnv.append("]");
		StringBuilder body = new StringBuilder();
		body.append("A new security event has been logged for application: ")
				.append(nameEnv);
		body.append("<br/><br/>");
		if (timestamp != null) {
			body.append("Timestamp: ").append(timestamp).append(HTML_LINE_BREAK);
		}
		if (threadId != null) {
			body.append("Thread ID: ").append(threadId).append(HTML_LINE_BREAK);
		}
		if (threadName != null) {
			body.append("Thread Name: ").append(threadName).append(HTML_LINE_BREAK);
		}
		if (sourceIP != null) {
			body.append("Source IP: ").append(sourceIP).append(HTML_LINE_BREAK);
		}
		if (username != null) {
			body.append("Username: ").append(username).append(HTML_LINE_BREAK);
		}
		if (loggedInUserId != null) {
			body.append("Logged in User ID: ").append(loggedInUserId).append(HTML_LINE_BREAK);
		}
		if (eventType != null) {
			body.append("Event Type: ").append(eventType).append(HTML_LINE_BREAK);
		}
		if (eventMessage != null) {
			body.append("Event Message: ").append(eventMessage).append(HTML_LINE_BREAK);
		}
		if (provenance != null) {
			body.append("Provenance: ").append(provenance).append(HTML_LINE_BREAK);
		}

		// Send
		StringBuilder subjectBuilder = new StringBuilder(nameEnv);
		subjectBuilder.append(" Security Log Entry - ")
				.append(eventType != null ? eventType : "Unknown");
		EXT.getMailService()
				.sendMailAsync(new Mail().from(UtilImpl.SMTP_SENDER)
				.addTo(sendTo)
				.subject(subjectBuilder.toString())
				.body(body.toString()));
	}

	/**
	 * Formats a {@link Timestamp} including both the server-local time and UTC time to ensure
	 * clarity in security notification, as recipients may be in different timezones.
	 *
	 * @param timestamp the {@link Timestamp} to format, may be null
	 * @return a string in the format "yyyy-MM-dd HH:mm:ss (UTC: yyyy-MM-dd HH:mm:ss)"
	 */
	private static @Nullable String formatTimestampWithServerAndUTCZone(@Nullable Timestamp timestamp) {
		if (timestamp == null) {
			return null;
		}

		Instant instant = timestamp.toInstant();

		// Server timezone
		ZoneId serverZone = ZoneId.systemDefault();
		ZonedDateTime serverTime = instant.atZone(serverZone);

		// UTC timezone
		ZoneId utcZone = ZoneId.of("UTC");
		ZonedDateTime utcTime = instant.atZone(utcZone);

		DateTimeFormatter formatter = DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm:ss");

		return String.format("%s (UTC: %s)", serverTime.format(formatter), utcTime.format(formatter));
	}

	/**
	 * Extracts the source IP address from an HTTP request, checking various headers in order:
	 * 1. "Forwarded" header
	 * 2. "X-Forwarded-For" header
	 * 3. Remote address
	 *
	 * @param request The HTTP request to extract the IP address from
	 * @return The first non-blank source IP address, or {@code "unknown"} when none is available
	 * @throws IllegalArgumentException if request is null
	 */
	@SuppressWarnings("java:S3776") // complexity OK
	public static @Nonnull String getSourceIpAddress(@Nonnull HttpServletRequest request) {
		// Check "Forwarded" header
		String forwardedHeader = UtilImpl.processStringValue(request.getHeader("Forwarded"));
		if (forwardedHeader != null) {
			// Parse the "Forwarded" header for the 'for' field
			for (String rawPart : forwardedHeader.split(";")) {
				String part = UtilImpl.processStringValue(rawPart);
				if ((part != null) && part.startsWith("for=")) {
					String forwardedFor = part.substring(4);
					int commaIndex = forwardedFor.indexOf(',');
					if (commaIndex >= 0) {
						forwardedFor = forwardedFor.substring(0, commaIndex);
					}
					String ipAddress = UtilImpl.processStringValue(forwardedFor);
					if (ipAddress != null) {
						return ipAddress;
					}
				}
			}
		}

		// Check "X-Forwarded-For" header
		String xForwardedForHeader = UtilImpl.processStringValue(request.getHeader("X-Forwarded-For"));
		if (xForwardedForHeader != null) {
			StringTokenizer tokenizer = new StringTokenizer(xForwardedForHeader, ",");
			if (tokenizer.hasNext()) {
				String ipAddress = UtilImpl.processStringValue(tokenizer.nextToken());
				if (ipAddress != null) {
					return ipAddress;
				}
			}
		}

		// If no header address is present, return the remote address or unknown
		String remoteAddress = UtilImpl.processStringValue(request.getRemoteAddr());
		return (remoteAddress == null) ? UNKNOWN_IP_ADDRESS : remoteAddress;
	}

	/**
	 * Extracts the first line of the stack trace from an exception to use as provenance information.
	 *
	 * @param e The exception to extract provenance from
	 * @return The first line of the stack trace, or null if no stack trace is available
	 * @throws IllegalArgumentException if e is null
	 */
	public static @Nullable String getProvenance(@Nonnull Exception e) {
		StackTraceElement[] stackTrace = e.getStackTrace();
		if (stackTrace.length > 0) {
			StackTraceElement firstElement = stackTrace[0];
			return firstElement.toString();
		}
		return null;
	}

	/**
	 * Create Skyve's version of Spring Security's DelegatingPasswordEncoder (from their PasswordEncoderFactories class).
	 *
	 * <p>Unlike Spring's, its {@code matches} never throws for a stored password it cannot use: one with no
	 * {@code {id}} prefix, a malformed or unknown prefix, or a hash its encoder cannot decode. Such a stored
	 * password matches no password, so a sign in with it fails as bad credentials. This is what a password
	 * redacted in a backup (sensitivity secret) looks like after a restore.
	 *
	 * <p>Side effects: logs a warning, without the stored value, each time a stored password cannot be used.
	 *
	 * @return	Skyve's delegating password encoder
	 */
	public static @Nonnull PasswordEncoder createDelegatingPasswordEncoder() {
		String encodingId = ARGON2_ALGORITHM;
		Map<String, PasswordEncoder> encoders = new HashMap<>();
		encoders.put(ARGON2_ALGORITHM, Argon2PasswordEncoder.defaultsForSpringSecurity_v5_8());
		encoders.put("bcrypt", BCRYPT_PASSWORD_ENCODER);
		encoders.put("pbkdf2", Pbkdf2PasswordEncoder.defaultsForSpringSecurity_v5_8());
		encoders.put("scrypt", SCryptPasswordEncoder.defaultsForSpringSecurity_v5_8());
		return new DelegatingPasswordEncoder(encodingId, encoders) {
			@Override
			public boolean matches(CharSequence rawPassword, String prefixEncodedPassword) {
				try {
					return super.matches(rawPassword, prefixEncodedPassword);
				}
				// Spring Security and its encoders throw these for a stored value they cannot decode.
				// Their messages can hold the stored value, so only the exception type is logged.
				catch (IllegalArgumentException | IndexOutOfBoundsException e) {
					LOGGER.warn("A stored password hash cannot be used, so it matches no password ({})", e.getClass().getSimpleName());
					return false;
				}
			}
		};
	}
	
	/**
	 * Provide a hash of a clear text password.
	 * 
	 * @param clearText
	 * @return	The encoded password.
	 */
	public static @Nonnull String hashPassword(@Nonnull String clearText) {
		String result = null;

		String passwordHashingAlgorithm = Util.getPasswordHashingAlgorithm();
		if (ARGON2_ALGORITHM.equals(passwordHashingAlgorithm)) {
			result = "{argon2}" + Argon2PasswordEncoder.defaultsForSpringSecurity_v5_8().encode(clearText);
		}
		else if ("bcrypt".equals(passwordHashingAlgorithm)) {
			result = "{bcrypt}" + BCRYPT_PASSWORD_ENCODER.encode(clearText);
		}
		else if ("pbkdf2".equals(passwordHashingAlgorithm)) {
			result = "{pbkdf2}" + Pbkdf2PasswordEncoder.defaultsForSpringSecurity_v5_8().encode(clearText);
		}
		else if ("scrypt".equals(passwordHashingAlgorithm)) {
			result = "{scrypt}" + SCryptPasswordEncoder.defaultsForSpringSecurity_v5_8().encode(clearText);
		}
		else {
			throw new DomainException(passwordHashingAlgorithm + " not supported");
		}
		
		return result;
	}
}
