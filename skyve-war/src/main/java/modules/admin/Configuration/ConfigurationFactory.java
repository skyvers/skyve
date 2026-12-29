package modules.admin.Configuration;

import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFactory;
import org.skyve.util.test.SkyveFixture;
import org.skyve.util.test.SkyveFixture.FixtureType;

import modules.admin.Configuration.actions.SendMail;
import modules.admin.domain.AdminDocument;

/**
 * Creates default Configuration document instances for the admin module.
 */
@SkyveFactory(testDomain = false, excludedActions = { SendMail.class })
public class ConfigurationFactory {
	/**
	 * Builds a configuration whose password reset email body holds the reset link, so that saving it passes the
	 * bizlet's validation, which generated text would not.
	 *
	 * <p>The return type has to be the extension class for the data builder to use this method.
	 *
	 * @return a configuration that can be saved
	 */
	@SkyveFixture(types = FixtureType.crud)
	public static ConfigurationExtension crudInstance() {
		ConfigurationExtension bean = new DataBuilder().fixture(FixtureType.crud).factoryBuild(AdminDocument.CONFIGURATION);
		bean.setPasswordResetEmailBody("<p>Please click below to reset your password.</p><a href=\"{#resetPasswordUrl}\">Reset Password</a>");
		return bean;
	}
}
