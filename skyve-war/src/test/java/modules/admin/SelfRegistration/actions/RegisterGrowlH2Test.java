package modules.admin.SelfRegistration.actions;

import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;

import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.domain.messages.MessageSeverity;
import org.skyve.persistence.Persistence;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;
import org.skyve.web.WebContext;

import jakarta.inject.Inject;
import modules.admin.Configuration.ConfigurationExtension;
import modules.admin.Contact.ContactExtension;
import modules.admin.Group.GroupExtension;
import modules.admin.SelfRegistration.SelfRegistrationExtension;
import modules.admin.Startup.StartupBizlet;
import modules.admin.User.UserExtension;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.Configuration;
import util.AbstractH2Test;

/**
 * Tests the growl of a successful self-registration, which is markup: the email address in it is escaped.
 */
@SuppressWarnings("java:S5786") // Weld injects only into a public test class
public class RegisterGrowlH2Test extends AbstractH2Test {
	private static final String REGISTRATION_PASSWORD = "Correct-Horse-Battery-9";

	// its GeoIP service is the configured one, which does not block (no country codes are configured)
	@Inject
	private Register register;

	@Test
	@SuppressWarnings("java:S1854") // the saved group and configuration are not read again
	void aRegistrationGrowlsTheEscapedEmailAddress() throws Exception {
		Persistence p = CORE.getPersistence();
		DataBuilder db = new DataBuilder().fixture(FixtureType.crud);
		GroupExtension group = db.build(AdminDocument.GROUP);
		group = p.save(group);
		ConfigurationExtension configuration = Configuration.newInstance();
		if (! configuration.isPersisted()) {
			configuration = db.build(AdminDocument.CONFIGURATION);
		}
		configuration.getStartup().setMapLayer(StartupBizlet.MAP_LAYER_GMAP);
		configuration.getStartup().setMailPort(Integer.valueOf(25));
		// a fixture's password rules are random: these let the test's password through
		configuration.setPasswordMinLength(Integer.valueOf(ConfigurationExtension.PASSWORD_DEFAULT_MIN_LENGTH));
		configuration.setPasswordRequireLowercase(Boolean.TRUE);
		configuration.setPasswordRequireUppercase(Boolean.TRUE);
		configuration.setPasswordRequireNumeric(Boolean.TRUE);
		configuration.setPasswordRequireSpecial(Boolean.TRUE);
		configuration.setUserSelfRegistrationGroup(group);
		configuration = p.save(configuration);

		String email = "<b>new</b>@example.com";
		UserExtension user = db.build(AdminDocument.USER);
		// a new registration: no groups or roles of its own (registering adds the self-registration group)
		user.getGroups().clear();
		user.getRoles().clear();
		ContactExtension contact = db.build(AdminDocument.CONTACT);
		contact.setEmail1(email);
		user.setContact(contact);
		user.setPassword(REGISTRATION_PASSWORD);
		SelfRegistrationExtension bean = db.build(AdminDocument.SELF_REGISTRATION);
		bean.setUser(user);
		bean.setConfirmEmail(email);
		bean.setConfirmPassword(REGISTRATION_PASSWORD);
		WebContext webContext = mock(WebContext.class);

		register.execute(bean, webContext);

		verify(webContext).growl(MessageSeverity.info,
									"An activation email has been sent to &lt;b&gt;new&lt;/b&gt;@example.com. " +
										"Please use the link in the email to activate your account prior to signing in.");
	}
}
