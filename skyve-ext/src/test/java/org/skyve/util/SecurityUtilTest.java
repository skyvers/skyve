package org.skyve.util;

import static org.hamcrest.CoreMatchers.containsString;
import static org.hamcrest.CoreMatchers.is;
import static org.hamcrest.MatcherAssert.assertThat;
import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.lang.reflect.Method;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.stream.Stream;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.skyve.domain.app.admin.SecurityLog;
import org.skyve.domain.messages.DomainException;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.mail.CaptureMailService;
import org.skyve.impl.mail.MailServiceStaticSingleton;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.AsyncExecutor;
import org.skyve.impl.util.UtilImpl;

@SuppressWarnings({"static-method", "java:S4144"})
class SecurityUtilTest {
	private final CaptureMailService capture = new CaptureMailService();

	private MailService originalMailService;
	private String originalArchiveName;
	private String originalEnvironmentIdentifier;
	private String originalSecurityNotificationsEmailAddress;
	private String originalSupportEmailAddress;
	private String originalSmtp;
	private String originalSmtpSender;
	private String originalSmtpTestRecipient;
	private boolean originalSmtpTestBogusSend;

	@BeforeEach
	void beforeEach() {
		MailServiceStaticSingleton.setDefault();
		originalMailService = MailServiceStaticSingleton.get();
		originalArchiveName = UtilImpl.ARCHIVE_NAME;
		originalEnvironmentIdentifier = UtilImpl.ENVIRONMENT_IDENTIFIER;
		originalSecurityNotificationsEmailAddress = UtilImpl.SECURITY_NOTIFICATIONS_EMAIL_ADDRESS;
		originalSupportEmailAddress = UtilImpl.SUPPORT_EMAIL_ADDRESS;
		originalSmtp = UtilImpl.SMTP;
		originalSmtpSender = UtilImpl.SMTP_SENDER;
		originalSmtpTestRecipient = UtilImpl.SMTP_TEST_RECIPIENT;
		originalSmtpTestBogusSend = UtilImpl.SMTP_TEST_BOGUS_SEND;

		MailServiceStaticSingleton.set(capture);
		UtilImpl.ARCHIVE_NAME = "SkyveTest";
		UtilImpl.ENVIRONMENT_IDENTIFIER = "TEST";
		UtilImpl.SECURITY_NOTIFICATIONS_EMAIL_ADDRESS = "security@skyve.org";
		UtilImpl.SUPPORT_EMAIL_ADDRESS = "support@skyve.org";
		UtilImpl.SMTP = "mail.skyve.org";
		UtilImpl.SMTP_SENDER = "noreply@skyve.org";
		UtilImpl.SMTP_TEST_RECIPIENT = null;
		UtilImpl.SMTP_TEST_BOGUS_SEND = false;
	}

	@AfterEach
	void afterEach() {
		MailServiceStaticSingleton.set(originalMailService);
		UtilImpl.ARCHIVE_NAME = originalArchiveName;
		UtilImpl.ENVIRONMENT_IDENTIFIER = originalEnvironmentIdentifier;
		UtilImpl.SECURITY_NOTIFICATIONS_EMAIL_ADDRESS = originalSecurityNotificationsEmailAddress;
		UtilImpl.SUPPORT_EMAIL_ADDRESS = originalSupportEmailAddress;
		UtilImpl.SMTP = originalSmtp;
		UtilImpl.SMTP_SENDER = originalSmtpSender;
		UtilImpl.SMTP_TEST_RECIPIENT = originalSmtpTestRecipient;
		UtilImpl.SMTP_TEST_BOGUS_SEND = originalSmtpTestBogusSend;
	}

	@Test
	void testEmailUsesExtMailService() throws Exception {
		SecurityLog securityLog = mock(SecurityLog.class);
		when(securityLog.getTimestamp()).thenReturn(new Timestamp());
		when(securityLog.getEventType()).thenReturn("Login Failure");
		when(securityLog.getEventMessage()).thenReturn("Bad password");
		when(securityLog.getSourceIP()).thenReturn("127.0.0.1");

		invokeEmail(securityLog);

		assertEquals(1, capture.getSent().size());
		assertTrue(capture.getLastSent().getRecipientEmailAddresses().contains("security@skyve.org"));
		assertThat(capture.getLastSent().getSenderEmailAddress(), is("noreply@skyve.org"));
		assertThat(capture.getLastSent().getSubject(), is("[SkyveTest - TEST] Security Log Entry - Login Failure"));
		assertThat(capture.getLastSent().getBody(), containsString("Event Message: Bad password"));
	}

	@Test
	void testEmailFallsBackToSupportAddressAndIncludesOptionalFields() throws Exception {
		UtilImpl.SECURITY_NOTIFICATIONS_EMAIL_ADDRESS = null;
		SecurityLog securityLog = mock(SecurityLog.class);
		when(securityLog.getTimestamp()).thenReturn(new Timestamp());
		when(securityLog.getThreadId()).thenReturn(Long.valueOf(42));
		when(securityLog.getThreadName()).thenReturn("worker");
		when(securityLog.getSourceIP()).thenReturn("192.0.2.7");
		when(securityLog.getUsername()).thenReturn("admin");
		when(securityLog.getLoggedInUserId()).thenReturn("U1");
		when(securityLog.getEventType()).thenReturn("Password Change");
		when(securityLog.getEventMessage()).thenReturn("Changed");
		when(securityLog.getProvenance()).thenReturn("SecurityUtilTest.java:1");

		invokeEmail(securityLog);

		assertEquals(1, capture.getSent().size());
		assertTrue(capture.getLastSent().getRecipientEmailAddresses().contains("support@skyve.org"));
		assertThat(capture.getLastSent().getBody(), containsString("Thread ID: 42"));
		assertThat(capture.getLastSent().getBody(), containsString("Thread Name: worker"));
		assertThat(capture.getLastSent().getBody(), containsString("Username: admin"));
		assertThat(capture.getLastSent().getBody(), containsString("Logged in User ID: U1"));
		assertThat(capture.getLastSent().getBody(), containsString("Provenance: SecurityUtilTest.java:1"));
	}

	@Test
	void testEmailDoesNotSendWithoutRecipientAddress() throws Exception {
		UtilImpl.SECURITY_NOTIFICATIONS_EMAIL_ADDRESS = null;
		UtilImpl.SUPPORT_EMAIL_ADDRESS = null;

		invokeEmail(mock(SecurityLog.class));

		assertEquals(0, capture.getSent().size());
	}

	@Test
	void testEmailDoesNotSendWhenSmtpIsLocalhost() throws Exception {
		UtilImpl.SMTP = "localhost";

		invokeEmail(mock(SecurityLog.class));

		assertEquals(0, capture.getSent().size());
	}

	@Test
	void testEmailUsesArchiveNameOnlyAndUnknownEventWhenOptionalFieldsAreNull() throws Exception {
		UtilImpl.ENVIRONMENT_IDENTIFIER = null;
		SecurityLog securityLog = mock(SecurityLog.class);

		invokeEmail(securityLog);

		assertEquals(1, capture.getSent().size());
		assertThat(capture.getLastSent().getSubject(), is("[SkyveTest] Security Log Entry - Unknown"));
		assertThat(capture.getLastSent().getBody(), containsString("A new security event has been logged for application: [SkyveTest]"));
	}

	@Test
	void testFormatTimestampReturnsNullForNullTimestamp() throws Exception {
		Method method = SecurityUtil.class.getDeclaredMethod("formatTimestampWithServerAndUTCZone", Timestamp.class);
		method.setAccessible(true);

		org.junit.jupiter.api.Assertions.assertNull(method.invoke(null, new Object[] { null }));
	}

	/**
	 * With the started pool's only thread held, the mail is not sent until the pool is released,
	 * so it is sent off the calling thread (sendMailAsync), with no persistence, as no user is bound here.
	 */
	@Test
	void testEmailIsSentOffTheCallingThread() throws Exception {
		assertFalse(AbstractPersistence.isPresent());
		SecurityLog securityLog = mock(SecurityLog.class);
		when(securityLog.getEventType()).thenReturn("Login Failure");
		AsyncExecutor.start(1, 10);
		CountDownLatch held = new CountDownLatch(1);
		CountDownLatch release = new CountDownLatch(1);
		try {
			AsyncExecutor.callWithoutTransaction(null, () -> {
				held.countDown();
				return Boolean.valueOf(release.await(30, TimeUnit.SECONDS));
			});
			assertTrue(held.await(30, TimeUnit.SECONDS));

			invokeEmail(securityLog);
			assertEquals(0, capture.getSent().size(), "queued, not sent on this thread");

			release.countDown();
			// the pool's only thread runs this after the mail
			AsyncExecutor.callWithoutTransaction(null, () -> null).get(30, TimeUnit.SECONDS);
			assertEquals(1, capture.getSent().size());
			assertThat(capture.getLastSent().getSubject(), is("[SkyveTest - TEST] Security Log Entry - Login Failure"));
		}
		finally {
			release.countDown();
			AsyncExecutor.stop(30);
		}
		assertFalse(AbstractPersistence.isPresent());
	}

	private static void invokeEmail(SecurityLog securityLog) throws Exception {
		Method method = SecurityUtil.class.getDeclaredMethod("email", SecurityLog.class);
		method.setAccessible(true);
		method.invoke(null, securityLog);
	}

	// ======== getSourceIpAddress() ========

	@Test
	@SuppressWarnings("java:S5976") // each header combination is a named scenario with its own stubbing; separate tests read better than a parameter table
	void testGetSourceIpAddressFromForwardedHeader() {
		jakarta.servlet.http.HttpServletRequest request = mock(jakarta.servlet.http.HttpServletRequest.class);
		when(request.getHeader("Forwarded")).thenReturn("for=203.0.113.5; proto=https");
		when(request.getHeader("X-Forwarded-For")).thenReturn(null);
		String ip = SecurityUtil.getSourceIpAddress(request);
		assertThat(ip, is("203.0.113.5"));
	}

	@Test
	void testGetSourceIpAddressUsesFirstForwardedAddressWithLeadingWhitespace() {
		jakarta.servlet.http.HttpServletRequest request = mock(jakarta.servlet.http.HttpServletRequest.class);
		when(request.getHeader("Forwarded")).thenReturn("  for=203.0.113.5, for=198.51.100.10; proto=https");
		String ip = SecurityUtil.getSourceIpAddress(request);
		assertThat(ip, is("203.0.113.5"));
	}

	@Test
	void testGetSourceIpAddressFromForwardedHeaderWithoutForFieldFallsBackToRemoteAddr() {
		// Forwarded header present but no "for=" field — should fall through to remote addr
		jakarta.servlet.http.HttpServletRequest request = mock(jakarta.servlet.http.HttpServletRequest.class);
		when(request.getHeader("Forwarded")).thenReturn("proto=https; host=example.com");
		when(request.getHeader("X-Forwarded-For")).thenReturn(null);
		when(request.getRemoteAddr()).thenReturn("10.0.0.2");
		String ip = SecurityUtil.getSourceIpAddress(request);
		assertThat(ip, is("10.0.0.2"));
	}

	@Test
	void testGetSourceIpAddressWithBlankForwardedForFallsBackToXForwardedFor() {
		jakarta.servlet.http.HttpServletRequest request = mock(jakarta.servlet.http.HttpServletRequest.class);
		when(request.getHeader("Forwarded")).thenReturn("for=   ; proto=https");
		when(request.getHeader("X-Forwarded-For")).thenReturn("198.51.100.10");
		when(request.getRemoteAddr()).thenReturn("10.0.0.2");
		String ip = SecurityUtil.getSourceIpAddress(request);
		assertThat(ip, is("198.51.100.10"));
	}

	@Test
	void testGetSourceIpAddressWithEmptyForwardedListEntryFallsBackToXForwardedFor() {
		jakarta.servlet.http.HttpServletRequest request = mock(jakarta.servlet.http.HttpServletRequest.class);
		when(request.getHeader("Forwarded")).thenReturn("for=,");
		when(request.getHeader("X-Forwarded-For")).thenReturn("198.51.100.11");
		String ip = SecurityUtil.getSourceIpAddress(request);
		assertThat(ip, is("198.51.100.11"));
	}

	@Test
	void testGetSourceIpAddressWithBlankForwardedPartFallsBackToXForwardedFor() {
		jakarta.servlet.http.HttpServletRequest request = mock(jakarta.servlet.http.HttpServletRequest.class);
		when(request.getHeader("Forwarded")).thenReturn(" ;proto=https");
		when(request.getHeader("X-Forwarded-For")).thenReturn("198.51.100.13");
		String ip = SecurityUtil.getSourceIpAddress(request);
		assertThat(ip, is("198.51.100.13"));
	}

	@Test
	void testGetSourceIpAddressFromXForwardedForHeader() {
		jakarta.servlet.http.HttpServletRequest request = mock(jakarta.servlet.http.HttpServletRequest.class);
		when(request.getHeader("Forwarded")).thenReturn(null);
		when(request.getHeader("X-Forwarded-For")).thenReturn("198.51.100.10, 192.0.2.1");
		String ip = SecurityUtil.getSourceIpAddress(request);
		assertThat(ip, is("198.51.100.10"));
	}

	@Test
	void testGetSourceIpAddressWithBlankXForwardedForHeaderFallsBackToRemoteAddr() {
		jakarta.servlet.http.HttpServletRequest request = mock(jakarta.servlet.http.HttpServletRequest.class);
		when(request.getHeader("Forwarded")).thenReturn(null);
		when(request.getHeader("X-Forwarded-For")).thenReturn("   ");
		when(request.getRemoteAddr()).thenReturn("10.0.0.3");
		String ip = SecurityUtil.getSourceIpAddress(request);
		assertThat(ip, is("10.0.0.3"));
	}

	@Test
	void testGetSourceIpAddressWithEmptyXForwardedForListFallsBackToRemoteAddr() {
		jakarta.servlet.http.HttpServletRequest request = mock(jakarta.servlet.http.HttpServletRequest.class);
		when(request.getHeader("Forwarded")).thenReturn(null);
		when(request.getHeader("X-Forwarded-For")).thenReturn(",");
		when(request.getRemoteAddr()).thenReturn("10.0.0.4");
		String ip = SecurityUtil.getSourceIpAddress(request);
		assertThat(ip, is("10.0.0.4"));
	}

	@Test
	void testGetSourceIpAddressWithBlankXForwardedForListTokenFallsBackToRemoteAddr() {
		jakarta.servlet.http.HttpServletRequest request = mock(jakarta.servlet.http.HttpServletRequest.class);
		when(request.getHeader("Forwarded")).thenReturn(null);
		when(request.getHeader("X-Forwarded-For")).thenReturn(", \t ,");
		when(request.getRemoteAddr()).thenReturn("10.0.0.5");
		String ip = SecurityUtil.getSourceIpAddress(request);
		assertThat(ip, is("10.0.0.5"));
	}

	@Test
	void testGetSourceIpAddressFromRemoteAddr() {
		jakarta.servlet.http.HttpServletRequest request = mock(jakarta.servlet.http.HttpServletRequest.class);
		when(request.getHeader("Forwarded")).thenReturn(null);
		when(request.getHeader("X-Forwarded-For")).thenReturn(null);
		when(request.getRemoteAddr()).thenReturn("10.0.0.1");
		String ip = SecurityUtil.getSourceIpAddress(request);
		assertThat(ip, is("10.0.0.1"));
	}

	@Test
	void testGetSourceIpAddressReturnsUnknownWhenAllSourcesAreBlank() {
		jakarta.servlet.http.HttpServletRequest request = mock(jakarta.servlet.http.HttpServletRequest.class);
		when(request.getHeader("Forwarded")).thenReturn("   ");
		when(request.getHeader("X-Forwarded-For")).thenReturn("\t");
		when(request.getRemoteAddr()).thenReturn("   ");
		String ip = SecurityUtil.getSourceIpAddress(request);
		assertThat(ip, is("unknown"));
	}

	// ======== getProvenance() ========

	@Test
	void testGetProvenanceReturnsFirstStackTraceElement() {
		Exception e = new RuntimeException("test");
		String provenance = SecurityUtil.getProvenance(e);
		assertThat(provenance, containsString("SecurityUtilTest"));
	}

	@Test
	void testGetProvenanceReturnsNullForEmptyStackTrace() {
		Exception e = new RuntimeException("test");
		e.setStackTrace(new StackTraceElement[0]);
		String provenance = SecurityUtil.getProvenance(e);
		assertThat(provenance, org.hamcrest.CoreMatchers.nullValue());
	}

	// ======== createDelegatingPasswordEncoder() ========

	@Test
	void testCreateDelegatingPasswordEncoderIsNotNull() {
		org.springframework.security.crypto.password.PasswordEncoder encoder = SecurityUtil.createDelegatingPasswordEncoder();
		assertThat(encoder, org.hamcrest.CoreMatchers.notNullValue());
	}

	@Test
	void testCreateDelegatingPasswordEncoderCanEncode() {
		org.springframework.security.crypto.password.PasswordEncoder encoder = SecurityUtil.createDelegatingPasswordEncoder();
		String encoded = encoder.encode("password");
		assertThat(encoded, containsString("{argon2}"));
	}

	@Test
	void testCreateDelegatingPasswordEncoderCanMatch() {
		org.springframework.security.crypto.password.PasswordEncoder encoder = SecurityUtil.createDelegatingPasswordEncoder();
		String encoded = encoder.encode("myPassword");
		assertTrue(encoder.matches("myPassword", encoded));
	}

	/**
	 * A stored password the encoder cannot use, such as one a backup redacted, must fail a sign in as bad credentials.
	 * Spring's own DelegatingPasswordEncoder, and some of its encoders, throw IllegalArgumentException (or an index
	 * exception) for each of these, which escaped sign in as a server error.
	 */
	@Test
	void testCreateDelegatingPasswordEncoderMatchesNoPasswordToAStoredValueItCannotUse() {
		org.springframework.security.crypto.password.PasswordEncoder encoder = SecurityUtil.createDelegatingPasswordEncoder();
		String argon2 = encoder.encode("admin");
		assertAll(Stream.of("{a**********Nk", // a redacted {argon2} hash: an opening brace without a closing one
							"ad**********Nk", // a redacted hash with no prefix
							"{unknown}abc", // an unknown encoder
							"{}abc", // an empty encoder id
							"{pbkdf2}zz", // not hex
							"{pbkdf2}abcd", // shorter than its salt
							"{scrypt}$e0801$!!!!$!!!!", // not base64
							"{argon2}$a**********Nk", // a redacted hash that kept its prefix
							"{bcrypt}$2a$1**********Nk") // a redacted hash that kept its prefix
							.<Executable> map(stored -> () -> assertFalse(encoder.matches("admin", stored), stored)));
		assertTrue(encoder.matches("admin", argon2), "a good hash still matches");
	}

	// ======== hashPassword() ========

	@Test
	void testHashPasswordReturnsArgon2Prefix() {
		// Default algorithm is argon2
		String hashed = SecurityUtil.hashPassword("secret");
		assertThat(hashed, containsString("{argon2}"));
	}

	@Test
	void testHashPasswordBcrypt() {
		String originalAlgorithm = UtilImpl.PASSWORD_HASHING_ALGORITHM;
		try {
			UtilImpl.PASSWORD_HASHING_ALGORITHM = "bcrypt";
			String hashed = SecurityUtil.hashPassword("secret");
			assertThat(hashed, containsString("{bcrypt}"));
		} finally {
			UtilImpl.PASSWORD_HASHING_ALGORITHM = originalAlgorithm;
		}
	}

	@Test
	void testHashPasswordPbkdf2() {
		String originalAlgorithm = UtilImpl.PASSWORD_HASHING_ALGORITHM;
		try {
			UtilImpl.PASSWORD_HASHING_ALGORITHM = "pbkdf2";
			String hashed = SecurityUtil.hashPassword("secret");
			assertThat(hashed, containsString("{pbkdf2}"));
		} finally {
			UtilImpl.PASSWORD_HASHING_ALGORITHM = originalAlgorithm;
		}
	}

	@Test
	void testHashPasswordScrypt() {
		String originalAlgorithm = UtilImpl.PASSWORD_HASHING_ALGORITHM;
		try {
			UtilImpl.PASSWORD_HASHING_ALGORITHM = "scrypt";
			String hashed = SecurityUtil.hashPassword("secret");
			assertThat(hashed, containsString("{scrypt}"));
		} finally {
			UtilImpl.PASSWORD_HASHING_ALGORITHM = originalAlgorithm;
		}
	}

	@Test
	void testHashPasswordUnsupportedAlgorithmThrowsDomainException() {
		// covers SecurityUtil.hashPassword@379 (else throw new DomainException)
		String originalAlgorithm = UtilImpl.PASSWORD_HASHING_ALGORITHM;
		try {
			UtilImpl.PASSWORD_HASHING_ALGORITHM = "unsupported";
			assertThrows(DomainException.class, () -> SecurityUtil.hashPassword("test"));
		} finally {
			UtilImpl.PASSWORD_HASHING_ALGORITHM = originalAlgorithm;
		}
	}

	@Test
	void testCreateDelegatingPasswordEncoderReturnsNonNull() {
		org.springframework.security.crypto.password.PasswordEncoder encoder = SecurityUtil.createDelegatingPasswordEncoder();
		assertThat(encoder, org.hamcrest.CoreMatchers.notNullValue());
	}

	@Test
	void testCreateDelegatingPasswordEncoderCanEncodeAndMatch() {
		org.springframework.security.crypto.password.PasswordEncoder encoder = SecurityUtil.createDelegatingPasswordEncoder();
		String encoded = encoder.encode("myPassword");
		assertTrue(encoder.matches("myPassword", encoded));
	}
}
