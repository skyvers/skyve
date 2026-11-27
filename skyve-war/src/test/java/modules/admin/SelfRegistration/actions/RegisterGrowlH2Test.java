package modules.admin.SelfRegistration.actions;

import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;

import java.lang.reflect.Field;

import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.domain.messages.MessageSeverity;
import org.skyve.persistence.Persistence;
import org.skyve.util.DataBuilder;
import org.skyve.util.GeoIPService;
import org.skyve.util.test.SkyveFixture.FixtureType;
import org.skyve.web.WebContext;

import modules.admin.Configuration.ConfigurationExtension;
import modules.admin.Contact.ContactExtension;
import modules.admin.Group.GroupExtension;
import modules.admin.SelfRegistration.SelfRegistrationExtension;
import modules.admin.Startup.StartupBizlet;
import modules.admin.User.UserExtension;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.Configuration;
import modules.admin.domain.Contact;
import modules.admin.domain.SelfRegistration;
import modules.admin.domain.User;
import util.AbstractH2Test;

/**
 * Tests the growl of a successful self-registration, which is markup: the email address in it is escaped.
 */
class RegisterGrowlH2Test extends AbstractH2Test {
	private static final String REGISTRATION_PASSWORD = "Correct-Horse-Battery-9";

	@Test
	@SuppressWarnings({"static-method", "java:S1854"}) // the saved group and configuration are not read again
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
		ContactExtension contact = Contact.newInstance();
		contact.setName("New Person");
		contact.setEmail1(email);
		UserExtension user = User.newInstance();
		user.setContact(contact);
		user.setPassword(REGISTRATION_PASSWORD);
		SelfRegistrationExtension bean = SelfRegistration.newInstance();
		bean.setUser(user);
		bean.setConfirmEmail(email);
		bean.setConfirmPassword(REGISTRATION_PASSWORD);
		GeoIPService geoIPService = mock(GeoIPService.class);
		doReturn(Boolean.FALSE).when(geoIPService).isBlocking();
		Register register = new Register();
		Field field = Register.class.getDeclaredField("geoIPService");
		field.setAccessible(true);
		field.set(register, geoIPService);
		WebContext webContext = mock(WebContext.class);

		register.execute(bean, webContext);

		verify(webContext).growl(MessageSeverity.info,
									"An activation email has been sent to &lt;b&gt;new&lt;/b&gt;@example.com. " +
										"Please use the link in the email to activate your account prior to signing in.");
	}
}
