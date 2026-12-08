package org.skyve.agent;

/**
 * What a principal may do through the agent service; each tool needs one scope, which
 * {@link AgentService#call(AgentPrincipal, String, java.util.Map)} checks before it runs the tool.
 *
 */
@SuppressWarnings("java:S115") // a scope's name is its code: what a token stores and what an agent is told
public enum AgentScope {
	/** Reads metadata and data the principal's user can see, and changes nothing. */
	read
}
