package modules.admin.User.actions;

import org.skyve.CORE;
import org.skyve.domain.messages.DomainException;
import org.skyve.domain.messages.MessageSeverity;
import org.skyve.metadata.controller.AgentPolicy;
import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.util.OWASP;
import org.skyve.web.WebContext;

import jakarta.annotation.Nonnull;
import modules.admin.User.UserExtension;

/**
 * Resends the registration email with the activation code to the user. Used when a user
 * has lost or did not receive their activation email upon registration.
 */
public class ResendActivation implements ServerSideAction<UserExtension> {
	/**
	 * Regenerates activation details and sends a replacement activation email.
	 *
	 * @param bean The user receiving activation details.
	 * @param webContext The current web context.
	 * @return The same user bean.
	 * @throws Exception If activation generation or email dispatch fails.
	 */
	@Override
	public ServerSideActionResult<UserExtension> execute(UserExtension bean, WebContext webContext) throws Exception {

		if (bean != null && bean.getContact() != null) {
			if (bean.getContact().getEmail1() == null) {
				throw new DomainException("This user's contact does not have an email address.");
			}

			// Set activation details
			bean.generateActivationDetailsAndSave(CORE.getPersistence());
			bean.sendUserRegistrationEmail();

			if (webContext != null) {
				// the email is the user's data, escaped in the growl's markup
				webContext.growl(MessageSeverity.info, "Activation email sent to " + OWASP.escapeHtml(bean.getContact().getEmail1()) + ".");
			}
		}

		return new ServerSideActionResult<>(bean);
	}

	/**
	 * Returns {@link AgentPolicy#human}: a person must confirm each run of this action before it runs for an agent.
	 */
	@Override
	public @Nonnull AgentPolicy getAgentPolicy() {
		return AgentPolicy.human;
	}
}
