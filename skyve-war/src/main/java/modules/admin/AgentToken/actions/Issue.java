package modules.admin.AgentToken.actions;

import java.util.Objects;

import org.skyve.CORE;
import org.skyve.domain.messages.MessageSeverity;
import org.skyve.domain.messages.ValidationException;
import org.skyve.impl.agent.AgentTokens;
import org.skyve.impl.agent.AgentTokens.TokenRow;
import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.persistence.Persistence;
import org.skyve.util.BeanValidator;
import org.skyve.util.OWASP;
import org.skyve.util.Util;
import org.skyve.web.WebContext;

import modules.admin.domain.AdminDocument;
import modules.admin.domain.AgentToken;

/**
 * Issues an agent token with the name and lifetime the user entered, and shows the token once.
 *
 * <p>The token is shown in the response's message and never put on a bean, because the conversation (and its beans)
 * is cached, and the cache can be written to disk. The view moves to the saved token, which holds only the token's
 * hash. {@link AgentTokens#issue} refuses a user who may not use agents, the public user, a lifetime out of range and
 * an eleventh live token.
 */
public class Issue implements ServerSideAction<AgentToken> {
	/**
	 * Issues the token.
	 *
	 * @param bean	The new token, with its name and days.
	 * @param webContext	The web context, which shows the token in a message. Required: without one the token could not
	 * 						be shown, so the action fails and the token's save is rolled back.
	 * @return	The saved token.
	 * @throws ValidationException	When the name or days are missing or invalid, or the token is refused.
	 * @throws NullPointerException	When there is no web context.
	 */
	@Override
	public ServerSideActionResult<AgentToken> execute(AgentToken bean, WebContext webContext) throws Exception {
		if (bean.isPersisted()) {
			throw new IllegalStateException("Agent token " + bean.getBizId() + " is already issued");
		}
		ValidationException e = new ValidationException();
		BeanValidator.validateBeanPropertyAgainstAttribute(AgentToken.namePropertyName, bean, e);
		BeanValidator.validateBeanPropertyAgainstAttribute(AgentToken.daysPropertyName, bean, e);
		String name = bean.getName();
		Integer days = bean.getDays();
		if ((! e.getMessages().isEmpty()) || (name == null) || (days == null)) {
			throw e;
		}

		Persistence p = CORE.getPersistence();
		String token = AgentTokens.issue(p.getUser(), name, days.intValue());
		TokenRow row = Objects.requireNonNull(AgentTokens.find(token), "The agent token just issued cannot be found");
		AgentToken result = Objects.requireNonNull(p.retrieve(AdminDocument.AGENT_TOKEN, row.bizId()),
													"The agent token just issued cannot be retrieved");

		WebContext context = Objects.requireNonNull(webContext, "Issue shows the token in a message, so it needs a web context");
		context.message(MessageSeverity.info,
							Util.nullSafeI18n("admin.agentToken.actions.issue.issued", OWASP.escapeHtml(name), token));
		return new ServerSideActionResult<>(result);
	}
}
