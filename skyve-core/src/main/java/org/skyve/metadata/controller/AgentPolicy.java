package org.skyve.metadata.controller;

import java.lang.annotation.Documented;
import java.lang.annotation.ElementType;
import java.lang.annotation.Inherited;
import java.lang.annotation.Retention;
import java.lang.annotation.RetentionPolicy;
import java.lang.annotation.Target;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Says whether an agent, driving a conversation for a user over Skyve's agent service, may run a server-side action.
 *
 * <p>Put it on the action class: {@code @AgentPolicy(AgentPolicy.Kind.human)} or
 * {@code @AgentPolicy(AgentPolicy.Kind.never)}. It covers every view and customer override that declares the action,
 * and every way an agent can reach it: a toolbar action, button or link, a widget's {@code <server>} event handler, and
 * the handlers a grid or lookup runs. It changes nothing for people in a browser.
 *
 * <p>An action class without it follows the default rule: the agent may run it when the view offers it, and, when
 * the view gives the action a confirmation text, only when the agent's call says it is confirmed.
 *
 * <p>The annotation is {@link Inherited}: a customer override that extends a tagged action class keeps the tag, and
 * may declare its own to change it.
 *
 * @since 12.0
 */
@Documented
@Inherited
@Retention(RetentionPolicy.RUNTIME)
@Target(ElementType.TYPE)
public @interface AgentPolicy {
	/**
	 * What an agent may do with a tagged action.
	 */
	@SuppressWarnings("java:S115") // the constants are the words an application author writes in the annotation
	enum Kind {
		/**
		 * A person must confirm before the action runs for an agent: the agent service holds the operation and asks the
		 * person (by MCP form elicitation where the client offers it), or refuses it for the person to run in the
		 * browser. For actions with an effect outside the record, or one that cannot be undone, such as sending mail,
		 * restoring a backup or rerunning a job.
		 */
		human,

		/**
		 * An agent may never run the action, whoever confirms it. For actions whose effect is too wide for a person's
		 * answer relayed by an agent's client to be enough, such as truncating the schema or the audit log, changing
		 * the schema, or running queries or scripts.
		 */
		never;

		/**
		 * Returns the policy of an action class, as declared on the class or inherited from a superclass.
		 *
		 * @param actionClass the action class; must not be {@code null}
		 * @return the policy, or {@code null} when the class is not tagged and the default rule applies
		 */
		public static @Nullable Kind of(@Nonnull Class<?> actionClass) {
			AgentPolicy policy = actionClass.getAnnotation(AgentPolicy.class);
			return (policy == null) ? null : policy.value();
		}
	}

	/**
	 * Returns what an agent may do with the action.
	 *
	 * @return the policy; never {@code null}
	 */
	Kind value();
}
