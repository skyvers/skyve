package org.skyve.metadata.controller;

import org.skyve.domain.Bean;
import org.skyve.metadata.MetaData;
import org.skyve.web.WebContext;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The primary Skyve action contract executed when a user activates an action widget.
 *
 * <p>Implementations are wired to action widgets in view metadata via the {@code action}
 * attribute. When the user clicks the button, Skyve pushes the current view state into
 * the bean, instantiates the action class, calls {@link #execute}, and then re-renders
 * the view using the returned bean.
 *
 * <p>The action may replace the returned bean (e.g. navigate to a different document
 * instance) or modify it in-place. Replacing a persistent bean will cause Skyve to
 * update the conversation state and re-navigate.
 *
 * <p>Implementations must be stateless or request-scoped; Skyve creates a new instance
 * per invocation.
 *
 * @param <T>  the document bean type the action operates on
 * @see ServerSideActionResult
 * @see Interceptor#beforeServerSideAction
 */
public interface ServerSideAction<T extends Bean> extends MetaData {
	/**
	 * Executes the action and returns the (possibly updated) bean.
	 *
	 * @param bean        the current bean from the view; never {@code null}
	 * @param webContext  the current web context providing access to conversation and
	 *                    session state or {@code null} if the action is not executing from a web request
	 * @return a result wrapping the (potentially replaced) bean; never {@code null}
	 * @throws Exception if the action cannot complete; Skyve will surface the exception
	 *                   to the user as an error message
	 */
	public @Nonnull ServerSideActionResult<T> execute(@Nonnull T bean, @Nullable WebContext webContext) throws Exception;

	/**
	 * Returns whether an agent, driving a conversation for a user over Skyve's agent service, may run this action:
	 * {@link AgentPolicy#allow} (the default) when the view offers it, and, when the view gives it a confirmation text,
	 * only when the agent's call says it is confirmed; {@link AgentPolicy#human} only once a person confirms each run,
	 * as the agent service holds the call and asks them; {@link AgentPolicy#never} never, whoever confirms it, so only
	 * a person can run it, in Skyve.
	 *
	 * <p>It changes nothing for people in a browser. It covers every view, customer override and event handler that
	 * reaches the action: a toolbar action, button or link, a widget's {@code <server>} handler, and the handlers a grid
	 * or lookup runs. A customer override that extends the action class inherits it and may override it.
	 *
	 * @implSpec Return a constant. The agent service asks before a person confirms a call and again when the action
	 * 			runs, so the answer must not depend on the instance's state, an injected bean or the request.
	 *
	 * @return the policy; never {@code null}
	 * @since 12.0
	 */
	public default @Nonnull AgentPolicy getAgentPolicy() {
		return AgentPolicy.allow;
	}
}
