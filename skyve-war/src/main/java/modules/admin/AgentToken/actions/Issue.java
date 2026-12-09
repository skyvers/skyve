package modules.admin.AgentToken.actions;

import java.util.Objects;

import org.skyve.CORE;
import org.skyve.domain.messages.MessageSeverity;
import org.skyve.domain.messages.ValidationException;
import org.skyve.impl.agent.AgentTokens;
import org.skyve.impl.agent.AgentTokens.Issued;
import org.skyve.metadata.controller.AgentPolicy;
import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.util.BeanValidator;
import org.skyve.util.OWASP;
import org.skyve.util.Util;
import org.skyve.web.WebContext;

import jakarta.annotation.Nonnull;
import modules.admin.domain.AgentToken;
import modules.admin.domain.AgentToken.Scope;

/**
 * Issues an agent token with the name, lifetime and scope the user entered, and shows the token once.
 *
 * <p>The token is shown in the response's message and never put on a bean, because the conversation (and its beans)
 * is cached, and the cache can be written to disk. The view moves to the saved token, which holds only the token's
 * hash. {@link AgentTokens#issue} refuses a user who may not use agents, the public user, a lifetime out of range, a
 * scope other than read or write, and an eleventh live token.
 */
public class Issue implements ServerSideAction<AgentToken> {
	/**
	 * Issues the token.
	 *
	 * @param bean	The new token, with its name, days and scope.
	 * @param webContext	The web context, which shows the token in a message. Required: without one the token could not
	 * 						be shown, so the action fails before anything is issued.
	 * @return	The saved token.
	 * @throws ValidationException	When the name, days or scope are missing or invalid, or the token is refused.
	 * @throws NullPointerException	When there is no web context.
	 */
	@Override
	public ServerSideActionResult<AgentToken> execute(AgentToken bean, WebContext webContext) throws Exception {
		WebContext context = Objects.requireNonNull(webContext, "Issue shows the token in a message, so it needs a web context");
		if (bean.isPersisted()) {
			throw new IllegalStateException("Agent token " + bean.getBizId() + " is already issued");
		}
		ValidationException e = new ValidationException();
		BeanValidator.validateBeanPropertyAgainstAttribute(AgentToken.namePropertyName, bean, e);
		BeanValidator.validateBeanPropertyAgainstAttribute(AgentToken.daysPropertyName, bean, e);
		BeanValidator.validateBeanPropertyAgainstAttribute(AgentToken.scopePropertyName, bean, e);
		String name = bean.getName();
		Integer days = bean.getDays();
		Scope scope = bean.getScope();
		if ((! e.getMessages().isEmpty()) || (name == null) || (days == null) || (scope == null)) {
			throw e;
		}

		Issued issued = AgentTokens.issue(CORE.getPersistence().getUser(), name, days.intValue(), scope.toCode());

		context.message(MessageSeverity.info,
							Util.nullSafeI18n("admin.agentToken.actions.issue.issued", OWASP.escapeHtml(name), issued.token()));
		return new ServerSideActionResult<>((AgentToken) issued.bean());
	}

	/**
	 * Returns {@link AgentPolicy#never}: no agent may run this action, whoever confirms it; only a person can, in Skyve.
	 */
	@Override
	public @Nonnull AgentPolicy getAgentPolicy() {
		return AgentPolicy.never;
	}
}
