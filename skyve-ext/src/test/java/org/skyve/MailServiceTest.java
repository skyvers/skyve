package org.skyve;

import static org.hamcrest.CoreMatchers.containsString;
import static org.hamcrest.CoreMatchers.instanceOf;
import static org.hamcrest.CoreMatchers.is;
import static org.hamcrest.MatcherAssert.assertThat;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotSame;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.junit.jupiter.api.Assertions.assertEquals;

import java.io.ByteArrayOutputStream;
import java.lang.reflect.Field;
import java.lang.reflect.Modifier;
import java.util.Arrays;
import java.util.Collection;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeSet;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.content.MimeType;
import org.skyve.impl.cdi.MailServiceInjectable;
import org.skyve.impl.mail.AzureCommunication;
import org.skyve.impl.mail.CaptureMailService;
import org.skyve.impl.mail.MailServiceStaticSingleton;
import org.skyve.impl.mail.Postmark;
import org.skyve.impl.mail.SMTPMailService;
import org.skyve.impl.util.UtilImpl;
import org.skyve.util.Mail;
import org.skyve.util.MailAttachment;
import org.skyve.util.MailService;

@SuppressWarnings("java:S5778")
class MailServiceTest {
	private MailService originalMailService;
	private String originalSmtpSender;
	private String originalSmtpTestRecipient;
	private boolean originalSmtpTestBogusSend;

	@BeforeEach
	void beforeEach() {
		MailServiceStaticSingleton.setDefault();
		originalMailService = MailServiceStaticSingleton.get();
		originalSmtpSender = UtilImpl.SMTP_SENDER;
		originalSmtpTestRecipient = UtilImpl.SMTP_TEST_RECIPIENT;
		originalSmtpTestBogusSend = UtilImpl.SMTP_TEST_BOGUS_SEND;

		UtilImpl.SMTP_SENDER = "default-sender@skyve.org";
		UtilImpl.SMTP_TEST_RECIPIENT = null;
		UtilImpl.SMTP_TEST_BOGUS_SEND = false;
	}

	@AfterEach
	void afterEach() {
		MailServiceStaticSingleton.set(originalMailService);
		UtilImpl.SMTP_SENDER = originalSmtpSender;
		UtilImpl.SMTP_TEST_RECIPIENT = originalSmtpTestRecipient;
		UtilImpl.SMTP_TEST_BOGUS_SEND = originalSmtpTestBogusSend;
	}

	@SuppressWarnings("static-method")
	@Test
	void testSetDefaultUsesSMTPImplementation() {
		MailServiceStaticSingleton.setDefault();
		assertThat(MailServiceStaticSingleton.get(), instanceOf(SMTPMailService.class));
	}

	@SuppressWarnings({"static-method"})
	@Test
	void testSendMailAppliesSenderFallbackAndTestRecipientOverride() {
		CaptureMailService capture = new CaptureMailService();
		MailServiceStaticSingleton.set(capture);
		UtilImpl.SMTP_TEST_RECIPIENT = "redirect@skyve.org";
		MailService mailService = new MailServiceInjectable();

		mailService.sendMail(new Mail().addTo("to@skyve.org")
										.addCC("cc@skyve.org")
										.addBCC("bcc@skyve.org")
										.subject("subject")
										.body("body"));

		assertEquals(1, capture.getSent().size());
		assertThat(capture.getLastSent().getSenderEmailAddress(), is("default-sender@skyve.org"));
		assertThat(capture.getLastSent().getRecipientEmailAddresses(), is(setOf("redirect@skyve.org")));
		assertTrue(capture.getLastSent().getCcEmailAddresses().isEmpty());
		assertTrue(capture.getLastSent().getBccEmailAddresses().isEmpty());
	}

	@SuppressWarnings({"static-method"})
	@Test
	void testSendMailSenderFallbackReusesMailInstanceWithoutTestRecipientOverride() {
		CaptureMailService capture = new CaptureMailService();
		MailServiceStaticSingleton.set(capture);
		MailService mailService = new MailServiceInjectable();
		Mail mail = new Mail().addTo("to@skyve.org")
								.subject("subject")
								.body("body");

		mailService.sendMail(mail);

		assertEquals(1, capture.getSent().size());
		assertSame(mail, capture.getLastSent());
		assertThat(capture.getLastSent().getSenderEmailAddress(), is("default-sender@skyve.org"));
		assertThat(capture.getLastSent().getRecipientEmailAddresses(), is(setOf("to@skyve.org")));
	}

	@SuppressWarnings({"static-method"})
	@Test
	void testBogusSendSkipsDispatchForAllServices() {
		CaptureMailService capture = new CaptureMailService();
		MailServiceStaticSingleton.set(capture);
		UtilImpl.SMTP_TEST_BOGUS_SEND = true;
		MailService mailService = new MailServiceInjectable();

		mailService.sendMail(new Mail().from("sender@skyve.org").addTo("to@skyve.org").subject("subject").body("body"));
		ByteArrayOutputStream out = new ByteArrayOutputStream();
		mailService.writeMail(new Mail().from("sender@skyve.org").addTo("to@skyve.org").subject("subject").body("body"), out);
		mailService.sendBulkMail(Arrays.asList(new Mail().from("sender@skyve.org").addTo("to@skyve.org").subject("subject").body("body")));

		assertEquals(0, capture.getSent().size());
		assertEquals(0, capture.getWritten().size());
		assertEquals(0, capture.getBulkSent().size());
		assertEquals(0, out.size());
	}

	@SuppressWarnings({"static-method"})
	@Test
	void testSendBulkMailAppliesNormalisation() {
		CaptureMailService capture = new CaptureMailService();
		MailServiceStaticSingleton.set(capture);
		UtilImpl.SMTP_TEST_RECIPIENT = "redirect@skyve.org";
		MailService mailService = new MailServiceInjectable();

		Mail first = new Mail().addTo("to1@skyve.org")
								.addCC("cc1@skyve.org")
								.subject("subject1")
								.body("body1");
		Mail second = new Mail().from("sender2@skyve.org")
								.addTo("to2@skyve.org")
								.addBCC("bcc2@skyve.org")
								.subject("subject2")
								.body("body2");

		mailService.sendBulkMail(Arrays.asList(first, second));

		assertEquals(1, capture.getBulkSent().size());
		assertEquals(2, capture.getLastBulkSent().size());
		assertThat(capture.getLastBulkSent().get(0).getSenderEmailAddress(), is("default-sender@skyve.org"));
		assertThat(capture.getLastBulkSent().get(0).getRecipientEmailAddresses(), is(setOf("redirect@skyve.org")));
		assertTrue(capture.getLastBulkSent().get(0).getCcEmailAddresses().isEmpty());
		assertThat(capture.getLastBulkSent().get(1).getSenderEmailAddress(), is("sender2@skyve.org"));
		assertThat(capture.getLastBulkSent().get(1).getRecipientEmailAddresses(), is(setOf("redirect@skyve.org")));
		assertTrue(capture.getLastBulkSent().get(1).getBccEmailAddresses().isEmpty());
	}

	/**
	 * The copy that sendMailAsync (and the after-commit methods) send carries every field of Mail, so a field added to
	 * Mail later fails this until MailService.copy carries it. The mail is populated in every field, which is checked
	 * too, and sent through a CaptureMailService directly, with no pre-processing; the pool is not started in unit
	 * tests, so it is sent before sendMailAsync returns.
	 */
	@SuppressWarnings("static-method")
	@Test
	void testTheAsyncCopyCarriesEveryFieldOfMail() throws ReflectiveOperationException {
		Mail mail = new Mail().addTo("to@skyve.org")
								.addCC("cc@skyve.org")
								.addBCC("bcc@skyve.org")
								.from("from@skyve.org")
								.subject("subject")
								.body("body")
								.textPlain()
								.attach("file.txt", new byte[] {1, 2}, MimeType.plain)
								.header("X-Test", "value");
		CaptureMailService capture = new CaptureMailService();

		capture.sendMailAsync(mail).join();

		Mail copy = capture.getLastSent();
		assertNotSame(mail, copy);
		for (Field field : Mail.class.getDeclaredFields()) {
			if (Modifier.isStatic(field.getModifiers())) {
				continue;
			}
			field.setAccessible(true);
			Object original = field.get(mail);
			Object copied = field.get(copy);
			String name = field.getName();
			assertNotNull(original, name + " is populated in this test");
			assertFalse((original instanceof Collection<?> c) && c.isEmpty(), name + " is populated in this test");
			assertFalse((original instanceof Map<?, ?> m) && m.isEmpty(), name + " is populated in this test");
			if (original instanceof List<?> list) {
				// the attachments: new objects with the same file name, bytes and content type
				List<?> copiedList = (List<?>) copied;
				assertNotSame(original, copied, name);
				assertEquals(list.size(), copiedList.size(), name);
				for (int i = 0; i < list.size(); i++) {
					MailAttachment a = (MailAttachment) list.get(i);
					MailAttachment b = (MailAttachment) copiedList.get(i);
					assertEquals(a.getAttachmentFileName(), b.getAttachmentFileName(), name);
					assertSame(a.getAttachment(), b.getAttachment(), name);
					assertEquals(a.getAttachmentContentType(), b.getAttachmentContentType(), name);
				}
			}
			else {
				assertEquals(original, copied, name);
				if ((original instanceof Collection<?>) || (original instanceof Map<?, ?>)) {
					assertNotSame(original, copied, name + " is a collection of its own");
				}
			}
		}
	}

	@SuppressWarnings({"static-method"})
	@Test
	void testInjectableDelegatesViaExtMailService() {
		CaptureMailService capture = new CaptureMailService();
		MailServiceStaticSingleton.set(capture);
		UtilImpl.SMTP_TEST_RECIPIENT = "redirect@skyve.org";

		MailService injectable = new MailServiceInjectable();
		injectable.sendMail(new Mail().addTo("to@skyve.org")
									.subject("subject")
									.body("body"));

		assertEquals(1, capture.getSent().size());
		assertThat(capture.getLastSent().getSenderEmailAddress(), is("default-sender@skyve.org"));
		assertThat(capture.getLastSent().getRecipientEmailAddresses(), is(setOf("redirect@skyve.org")));
	}

	@SuppressWarnings({"static-method", "deprecation"})
	@Test
	void testExtSendMailDelegatesToEffectiveMailService() {
		CaptureMailService capture = new CaptureMailService();
		MailServiceStaticSingleton.set(capture);

		EXT.sendMail(new Mail().from("sender@skyve.org").addTo("to@skyve.org").subject("subject").body("body"));

		assertEquals(1, capture.getSent().size());
		assertThat(capture.getLastSent().getRecipientEmailAddresses(), is(setOf("to@skyve.org")));
	}

	@SuppressWarnings({"static-method", "deprecation"})
	@Test
	void testExtWriteMailDelegatesToEffectiveMailService() {
		CaptureMailService capture = new CaptureMailService();
		MailServiceStaticSingleton.set(capture);
		ByteArrayOutputStream out = new ByteArrayOutputStream();

		EXT.writeMail(new Mail().from("sender@skyve.org").addTo("to@skyve.org").subject("subject").body("body"), out);

		assertEquals(1, capture.getWritten().size());
	}

	@SuppressWarnings("static-method")
	@Test
	void testGetEffectiveReturnsDecoratedMailService() {
		CaptureMailService capture = new CaptureMailService();
		MailServiceStaticSingleton.set(capture);
		MailService effective = MailServiceStaticSingleton.getEffective();
		assertNotNull(effective, "getEffective() should return a non-null MailService");
	}

	@SuppressWarnings("static-method")
	@Test
	void testAzureCommunicationIsScaffoldOnly() {
		IllegalStateException e = assertThrows(IllegalStateException.class,
				() -> new AzureCommunication().sendMail(new Mail()));
		assertThat(e.getMessage(), containsString("scaffold-only"));
	}

	@SuppressWarnings("static-method")
	@Test
	void testPostmarkIsScaffoldOnly() {
		IllegalStateException e = assertThrows(IllegalStateException.class,
				() -> new Postmark().sendMail(new Mail()));
		assertThat(e.getMessage(), containsString("scaffold-only"));
	}

	private static Set<String> setOf(String... values) {
		Set<String> result = new TreeSet<>();
		for (String value : values) {
			result.add(value);
		}
		return result;
	}
}
