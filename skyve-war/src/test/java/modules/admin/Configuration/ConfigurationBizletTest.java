package modules.admin.Configuration;

import static org.hamcrest.CoreMatchers.is;
import static org.hamcrest.CoreMatchers.notNullValue;
import static org.hamcrest.MatcherAssert.assertThat;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.List;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.domain.messages.ValidationException;
import org.skyve.impl.util.UtilImpl;

import jakarta.inject.Inject;
import modules.admin.User.UserService;
import modules.admin.domain.Configuration;
import modules.admin.domain.Configuration.TwoFactorType;
import util.AbstractH2Test;

class ConfigurationBizletTest extends AbstractH2Test {

	private ConfigurationBizlet bizlet;
	private ConfigurationExtension configuration;
	@Inject
	private transient UserService userService;

	@BeforeEach
	void setup() {
		UtilImpl.SMTP_SENDER = "test@test.com";
		bizlet = new ConfigurationBizlet();
		configuration = Configuration.newInstance();
	}

	@Test
	void testNewInstance() throws Exception {
		// validate the test data
		assertThat(userService.currentAdminUserProxy(), is(notNullValue()));

		// call the method under test
		ConfigurationExtension result = bizlet.newInstance(configuration);

		// verify the result
		assertThat(result, is(notNullValue()));
		assertThat(result.getEmailFrom(), is(notNullValue()));
		assertThat(result.getStartup(), is(notNullValue()));
	}

	@Test
	void testCompleteReturnsEmptyListForUnknownAttribute() throws Exception {
		List<String> result = bizlet.complete("unknownAttribute", "val", configuration);
		assertNotNull(result);
		assertTrue(result.isEmpty());
	}

	@Test
	void testCompleteTwoFactorEmailBodyWithNullValueReturnsTfaCode() throws Exception {
		List<String> result = bizlet.complete(Configuration.twoFactorEmailBodyPropertyName, null, configuration);
		assertNotNull(result);
		assertEquals(1, result.size());
		assertEquals("{tfaCode}", result.get(0));
	}

	@Test
	void testCompleteTwoFactorEmailBodyWithTfaCodePrefixReturnsTfaCode() throws Exception {
		List<String> result = bizlet.complete(Configuration.twoFactorEmailBodyPropertyName, "{tfaC", configuration);
		assertNotNull(result);
		assertEquals(1, result.size());
		assertEquals("{tfaCode}", result.get(0));
	}

	@Test
	void testCompleteTwoFactorEmailBodyWithNonMatchingValueReturnsEmpty() throws Exception {
		List<String> result = bizlet.complete(Configuration.twoFactorEmailBodyPropertyName, "hello", configuration);
		assertNotNull(result);
		assertTrue(result.isEmpty());
	}

	@Test
	void testCompletePasswordResetEmailSubjectReturnsNotNull() throws Exception {
		List<String> result = bizlet.complete(Configuration.passwordResetEmailSubjectPropertyName, null, configuration);
		assertNotNull(result);
	}

	@Test
	void testCompletePasswordResetEmailBodyReturnsResetUrl() throws Exception {
		List<String> result = bizlet.complete(Configuration.passwordResetEmailBodyPropertyName, null, configuration);
		assertNotNull(result);
		assertTrue(result.contains("{#resetPasswordUrl}"));
	}

	/** The messages are markup, so the expressions the administrator typed, quoted in them, are escaped. */
	@Test
	void anInvalidExpressionIsEscapedInItsMessages() throws Exception {
		configuration.setPasswordResetEmailSubject("{<b>nope</b>}");
		configuration.setPasswordResetEmailBody("{<b>nope</b>}");
		ValidationException e = new ValidationException();
		bizlet.validate(configuration, e);

		assertEquals(2, e.getMessages().size());
		for (org.skyve.domain.messages.Message message : e.getMessages()) {
			assertTrue(message.getText().contains("&lt;b&gt;nope&lt;/b&gt;"), message.getText());
		}
	}

	/** The reset templates are data, so a method call in an expression is refused, while a plain binding is valid. */
	@Test
	void aMethodCallInAResetTemplateIsRefused() throws Exception {
		configuration.setPasswordResetEmailSubject("Reset {el:bean.getClass().getName()}");
		configuration.setPasswordResetEmailBody("Hi {el:bean.contact.name}, {el:bean.getClass().getName()}");
		ValidationException e = new ValidationException();
		bizlet.validate(configuration, e);

		assertEquals(2, e.getMessages().size());
		for (org.skyve.domain.messages.Message message : e.getMessages()) {
			assertEquals("Expression bean.getClass().getName() is refused in text from data: it uses the method getClass", message.getText());
		}

		configuration.setPasswordResetEmailSubject("Reset for {el:bean.userName}");
		configuration.setPasswordResetEmailBody("Hi {contact.name}, {el:bean.contact.name}");
		ValidationException valid = new ValidationException();
		bizlet.validate(configuration, valid);
		assertTrue(valid.getMessages().isEmpty());
	}

	@Test
	void testValidateWithNullFieldsProducesNoErrors() throws Exception {
		configuration.setPasswordResetEmailSubject(null);
		configuration.setPasswordResetEmailBody(null);
		configuration.setTwoFactorEmailBody(null);
		ValidationException e = new ValidationException();
		bizlet.validate(configuration, e);
		assertTrue(e.getMessages().isEmpty());
	}

	@Test
	void testValidateWithValidPasswordResetSubjectProducesNoErrors() throws Exception {
		configuration.setPasswordResetEmailSubject("Reset your password");
		ValidationException e = new ValidationException();
		bizlet.validate(configuration, e);
		assertTrue(e.getMessages().isEmpty());
	}

	@Test
	void testValidateWithTfaCodeOnlyInBodyProducesNoErrors() throws Exception {
		configuration.setTwoFactorEmailBody("Your code is: {tfaCode}");
		ValidationException e = new ValidationException();
		bizlet.validate(configuration, e);
		assertTrue(e.getMessages().isEmpty());
	}

	@Test
	void testValidateWithInvalidSkyveExpressionInTfaBodyProducesError() throws Exception {
		configuration.setTwoFactorEmailBody("{currentUser.name}");
		ValidationException e = new ValidationException();
		bizlet.validate(configuration, e);
		assertEquals(1, e.getMessages().size());
	}

	// ===== preRerender() — twoFactorType/email branch (no H2 needed for bean modifications) =====

	@SuppressWarnings("null") // passes null on purpose
	@Test
	void testPreRerenderTwoFactorTypeEmailSetsDefaultsWhenNull() throws Exception {
		configuration.setTwoFactorType(TwoFactorType.email);
		configuration.setTwoFactorEmailBody(null);
		configuration.setTwoFactorEmailSubject(null);
		configuration.setTwofactorPushCodeTimeOutSeconds(null);

		bizlet.preRerender(Configuration.twoFactorTypePropertyName, configuration, null);

		assertNotNull(configuration.getTwoFactorEmailBody());
		assertTrue(configuration.getTwoFactorEmailBody().contains("{tfaCode}"));
		assertEquals("Email verification security code", configuration.getTwoFactorEmailSubject());
		assertEquals(Integer.valueOf(5 * 60), configuration.getTwofactorPushCodeTimeOutSeconds());
	}

	@SuppressWarnings("null") // passes null on purpose
	@Test
	void testPreRerenderTwoFactorTypeEmailDoesNotOverwriteExistingBody() throws Exception {
		configuration.setTwoFactorType(TwoFactorType.email);
		configuration.setTwoFactorEmailBody("Custom body");
		configuration.setTwoFactorEmailSubject("Custom subject");
		configuration.setTwofactorPushCodeTimeOutSeconds(Integer.valueOf(120));

		bizlet.preRerender(Configuration.twoFactorTypePropertyName, configuration, null);

		assertEquals("Custom body", configuration.getTwoFactorEmailBody());
		assertEquals("Custom subject", configuration.getTwoFactorEmailSubject());
		assertEquals(Integer.valueOf(120), configuration.getTwofactorPushCodeTimeOutSeconds());
	}

	@SuppressWarnings("null") // passes null on purpose
	@Test
	void testPreRerenderTwoFactorTypeOffDoesNotSetDefaults() throws Exception {
		configuration.setTwoFactorType(TwoFactorType.off);
		configuration.setTwoFactorEmailBody(null);

		bizlet.preRerender(Configuration.twoFactorTypePropertyName, configuration, null);

		assertNull(configuration.getTwoFactorEmailBody());
	}

	@SuppressWarnings("null") // passes null on purpose
	@Test
	void testPreRerenderUnknownSourceDoesNotModifyBean() throws Exception {
		configuration.setTwoFactorType(TwoFactorType.email);
		configuration.setTwoFactorEmailBody("existing body");

		bizlet.preRerender("someOtherSource", configuration, null);

		assertEquals("existing body", configuration.getTwoFactorEmailBody());
	}

}
