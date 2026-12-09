package modules.admin.User.actions;

import org.skyve.metadata.controller.AgentPolicy;
import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.web.WebContext;

import jakarta.annotation.Nonnull;
import modules.admin.PasswordGenerator;
import modules.admin.domain.User;

/**
 * Generates and applies a temporary password for a user.
 */
public class GeneratePassword implements ServerSideAction<User> {
	/**
	 * Generates a random password and sets corresponding password fields on the bean.
	 *
	 * @param user The user bean to update.
	 * @param webContext The current web context.
	 * @return The same user bean.
	 * @throws Exception If password generation fails.
	 */
	@Override
	public ServerSideActionResult<User> execute(User user, WebContext webContext) throws Exception {

		generatePassword(user);

		return new ServerSideActionResult<>(user);
	}

	/**
	 * Updates temporary and confirmation password fields and marks password as expired.
	 *
	 * @param user The user bean receiving generated credentials.
	 */
	private static void generatePassword(User user) {
		user.setGeneratedPassword(PasswordGenerator.generate());

		user.setNewPassword(user.getGeneratedPassword());
		user.setConfirmPassword(user.getGeneratedPassword());
		user.setPasswordExpired(Boolean.TRUE);
	}

	/**
	 * Returns {@link AgentPolicy#human}: a person must confirm each run of this action before it runs for an agent.
	 */
	@Override
	public @Nonnull AgentPolicy getAgentPolicy() {
		return AgentPolicy.human;
	}
}
