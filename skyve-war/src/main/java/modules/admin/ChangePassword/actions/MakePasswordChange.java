package modules.admin.ChangePassword.actions;

import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.domain.app.AppConstants;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.ValidationException;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.controller.AgentPolicy;
import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.user.User;
import org.skyve.persistence.Persistence;
import org.skyve.util.BeanValidator;
import org.skyve.util.Util;
import org.skyve.web.WebContext;

import jakarta.annotation.Nonnull;
import modules.admin.Configuration.ConfigurationExtension;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.ChangePassword;
import modules.admin.domain.Configuration;

/**
 * Applies a password change and triggers follow-up notification handling.
 */
public class MakePasswordChange implements ServerSideAction<ChangePassword> {

	/**
	 * Performs the execute operation.
	 * 
	 * @param bean the bean value
	 * @param webContext the webContext value
	 * @return the operation result
	 * @throws Exception if the operation fails
	 */
	@Override
	@SuppressWarnings("java:S3776") // Complexity OK
	public ServerSideActionResult<ChangePassword> execute(ChangePassword bean, WebContext webContext) throws Exception {
		Persistence persistence = CORE.getPersistence();
		User user = persistence.getUser();
		Customer customer = user.getCustomer();
		Document changePasswordDocument = AdminDocument.CHANGE_PASSWORD.toDocument(customer);
		BeanValidator.validateBeanAgainstDocument(changePasswordDocument, bean);

		String oldPassword = bean.getOldPassword();
		String newPassword = bean.getNewPassword();
		String confirmPassword = bean.getConfirmPassword();

		// check for suitable complexity
		ConfigurationExtension configuration = Configuration.newInstance();

		if (!configuration.meetsComplexity(newPassword)) {
			StringBuilder sb = new StringBuilder("The password you have entered is not sufficiently complex. ");
			sb.append(configuration.getPasswordRuleDescription());
			sb.append(" Please re-enter and confirm the password.");

			Message message = new Message(ChangePassword.newPasswordPropertyName, sb.toString());
			throw new ValidationException(message);
		}

		if (!newPassword.equals(confirmPassword)) { // these 2 are mandatory in the document
			Message message = new Message(ChangePassword.newPasswordPropertyName,
					"You did not type the same password.  Please re-enter and confirm the password.");
			message.addBinding(ChangePassword.confirmPasswordPropertyName);
			throw new ValidationException(message);
		}

		Document userDocument = AdminDocument.USER.toDocument(customer);
		modules.admin.domain.User userBean = persistence.retrieveAndLock(userDocument, user.getId());

		// The old password is required (and must be right) for every change but a reset by token,
		// which WebUtil.resetPassword marks in the stash (and removes) around the call.
		boolean tokenReset = (CORE.getStash().remove(AppConstants.PASSWORD_RESET_STASH_KEY) != null);
		if (!tokenReset) {
			if ((oldPassword == null) || (!EXT.checkPassword(oldPassword, userBean.getPassword()))) {
				Message message = new Message(ChangePassword.oldPasswordPropertyName,
						"The old password is incorrect.  Please re-enter the old/existing password.");
				throw new ValidationException(message);
			}
		}

		if (EXT.checkPassword(newPassword, userBean.getPassword())) {
			Message message = new Message("This password matches a previous one.  Please re-enter and confirm the password.");
			message.addBinding(ChangePassword.confirmPasswordPropertyName);
			throw new ValidationException(message);
		}

		String hashedPassword = EXT.hashPassword(newPassword);

		// check password history if it is switched on
		if (UtilImpl.PASSWORD_HISTORY_RETENTION > 0) {
			String passwordHistory = userBean.getPasswordHistory();
			if (passwordHistory == null) { // no history
				// just set this password in the history
				userBean.setPasswordHistory(hashedPassword);
			} else { // we have history
				String[] passwords = passwordHistory.split("\\t");

				// Check this password doesn't match a previous one
				for (String password : passwords) {
					if (EXT.checkPassword(newPassword, password)) {
						Message message = new Message(
								"This password matches a previous one.  Please re-enter and confirm the password.");
						message.addBinding(ChangePassword.confirmPasswordPropertyName);
						throw new ValidationException(message);
					}
				}

				// We are right, make the new history
				StringBuilder newPasswordHistory = new StringBuilder(passwords.length * 128);

				// Cull old history
				if (passwords.length >= UtilImpl.PASSWORD_HISTORY_RETENTION) {
					for (int i = passwords.length - UtilImpl.PASSWORD_HISTORY_RETENTION + 1, l = passwords.length; i < l; i++) {
						newPasswordHistory.append(passwords[i]).append('\t');
					}
				} else {
					newPasswordHistory.append(passwordHistory).append('\t');
				}
				newPasswordHistory.append(hashedPassword);
				userBean.setPasswordHistory(newPasswordHistory.toString());
			}
		} else { // zero password history if it is switched off
			userBean.setPasswordHistory(null);
		}

		userBean.setPassword(hashedPassword);

		// clear reset password details
		userBean.setPasswordExpired(Boolean.FALSE);
		userBean.setPasswordResetToken(null);

		userBean = persistence.save(userDocument, userBean);

		// clear out the passwords since the change was successful
		bean.setOldPassword(null);
		bean.setNewPassword(null);
		bean.setConfirmPassword(null);

		bean.setResponse(Util.i18n("admin.changePassword.passwordChanged", Util.getLoginUrl()));

		// Ensure the user doesn't need to change their password any more.
		((UserImpl) user).setPasswordChangeRequired(false);

		return new ServerSideActionResult<>(bean); // stay on the same form
	}

	/**
	 * Returns {@link AgentPolicy#human}: a person must confirm each run of this action before it runs for an agent.
	 */
	@Override
	public @Nonnull AgentPolicy getAgentPolicy() {
		return AgentPolicy.human;
	}
}
