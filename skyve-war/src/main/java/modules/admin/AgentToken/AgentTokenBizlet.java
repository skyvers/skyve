package modules.admin.AgentToken;

import org.skyve.CORE;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.SecurityException;
import org.skyve.domain.messages.ValidationException;
import org.skyve.metadata.model.document.Bizlet;
import org.skyve.metadata.user.User;
import org.skyve.persistence.Persistence;
import org.skyve.util.SecurityUtil;

import modules.admin.User.UserExtension;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.AgentToken;

/**
 * Ties an agent token to the user who issued it, and lets only those who may see a token revoke it.
 *
 * <p>A token's {@code user} is the user it was issued for (its {@code bizUserId}) and never changes, so the user an agent
 * acts for is the user whose scope holds the row. Revoking deletes the row and writes a security log entry.
 */
public class AgentTokenBizlet extends Bizlet<AgentToken> {
	/**
	 * Sets the token's user to the user making it, as the view shows before the token is issued.
	 *
	 * @param bean	The new token.
	 * @return	The token.
	 * @throws Exception	When the user cannot be retrieved.
	 */
	@Override
	public AgentToken newInstance(AgentToken bean) throws Exception {
		Persistence p = CORE.getPersistence();
		UserExtension user = p.retrieve(AdminDocument.USER, p.getUser().getId());
		bean.setUser(user);
		return super.newInstance(bean);
	}

	/**
	 * Refuses a new token whose user is not the user it is saved for (its {@code bizUserId}), and any change to a saved
	 * token's user.
	 *
	 * @param bean	The token being saved.
	 * @throws ValidationException	When the user is not the token's owner, or was changed.
	 */
	@Override
	public void preSave(AgentToken bean) throws Exception {
		if (bean.isPersisted()) {
			if (bean.originalValues().containsKey(AgentToken.userPropertyName)) {
				throw new ValidationException(new Message(AgentToken.userPropertyName, "admin.agentToken.user.unchangeable"));
			}
		}
		else {
			UserExtension user = bean.getUser();
			if ((user == null) || (! user.getBizId().equals(bean.getBizUserId()))) {
				throw new ValidationException(new Message(AgentToken.userPropertyName, "admin.agentToken.user.notOwner"));
			}
		}
	}

	/**
	 * Refuses to revoke a token that the user cannot see: another user's, unless the user has customer scope over agent
	 * tokens (a security administrator). The list's delete reaches a row by its id alone, so this is the check.
	 *
	 * @param bean	The token being revoked.
	 * @throws SecurityException	When the user cannot see the token.
	 */
	@Override
	public void preDelete(AgentToken bean) throws Exception {
		User user = CORE.getUser();
		if (! user.canReadBean(bean.getBizId(),
								bean.getBizModule(),
								bean.getBizDocument(),
								bean.getBizCustomer(),
								bean.getBizDataGroupId(),
								bean.getBizUserId())) {
			throw new SecurityException("this agent token", user.getName());
		}
	}

	/**
	 * Writes an "Agent Token Revoked" security log entry with the token's name and id.
	 *
	 * @param bean	The revoked token.
	 */
	@Override
	public void postDelete(AgentToken bean) throws Exception {
		SecurityUtil.log("Agent Token Revoked", "Agent token " + bean.getName() + " (" + bean.getBizId() + ") revoked", false);
	}
}
