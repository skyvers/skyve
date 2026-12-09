package modules.admin.AgentToken;

import org.skyve.CORE;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.SecurityException;
import org.skyve.domain.messages.ValidationException;
import org.skyve.impl.agent.AgentTokens;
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
 * <p>A token is made only by issuing it, for the user issuing it (its {@code bizUserId}), and never changes after, so the
 * user an agent acts for is the user whose scope holds the row. Revoking deletes the row and writes a security log entry.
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
	 * Refuses every save but the one that issues the token: a new token is saved only by
	 * {@link AgentTokens#issue(org.skyve.metadata.user.User, String, int, String)} (which keeps to the cap, the lifetime and the
	 * token's randomness), and a saved token never changes (its {@code lastUsed} is written by SQL, not saved).
	 *
	 * @param bean	The token being saved.
	 * @throws ValidationException	When the token is new but not being issued, or is saved and was changed.
	 */
	@Override
	public void preSave(AgentToken bean) throws Exception {
		if (bean.isPersisted()) {
			if (! bean.originalValues().isEmpty()) {
				throw new ValidationException(new Message("admin.agentToken.unchangeable"));
			}
		}
		else if (! AgentTokens.isBeingIssued(bean)) {
			throw new ValidationException(new Message("admin.agentToken.notIssued"));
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
