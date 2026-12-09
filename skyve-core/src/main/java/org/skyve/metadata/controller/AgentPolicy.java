package org.skyve.metadata.controller;

import org.skyve.impl.util.XMLMetaData;

import jakarta.xml.bind.annotation.XmlType;

/**
 * Says whether an agent, driving a conversation for a user over Skyve's agent service, may run a server-side action.
 *
 * <p>A Java action returns it from {@link ServerSideAction#getAgentPolicy()}; a metadata action (a behaviour
 * {@code <action>}) declares it in its {@code agentPolicy} attribute. It covers every view and customer override that
 * declares the action, and every way an agent can reach it: a toolbar action, button or link, a widget's
 * {@code <server>} event handler, and the handlers a grid or lookup runs. It changes nothing for people in a browser.
 *
 * @since 12.0
 */
@XmlType(namespace = XMLMetaData.BEHAVIOUR_NAMESPACE)
@SuppressWarnings("java:S115") // the constants are the words an application author writes in the action's metadata
public enum AgentPolicy {
	/**
	 * The default rule: an agent may run the action when the view offers it, and, when the view gives the action a
	 * confirmation text, only when the agent's call says it is confirmed. For actions whose effect stays within the
	 * record, as when a person presses the button.
	 */
	allow,

	/**
	 * A person must confirm before the action runs for an agent: the agent service holds the operation and asks the
	 * person (by MCP form elicitation where the client offers it), or refuses it for the person to run in the browser.
	 * For actions with an effect outside the record, or one that cannot be undone, such as sending mail, restoring a
	 * backup or rerunning a job.
	 */
	human,

	/**
	 * An agent may never run the action, whoever confirms it. For actions whose effect is too wide for a person's
	 * answer relayed by an agent's client to be enough, such as truncating the schema or the audit log, changing the
	 * schema, or running queries or scripts.
	 */
	never
}
