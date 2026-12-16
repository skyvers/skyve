/**
 * The agent service: what an AI agent, acting for a user with a token that user issued, can find out and read in a
 * Skyve application, with that user's permissions or fewer.
 *
 * <p>{@link org.skyve.agent.AgentService} is the one entry point, obtained through
 * {@link org.skyve.EXT#getAgentService()}. A transport turns a request into an {@link org.skyve.agent.AgentPrincipal}
 * with {@link org.skyve.agent.AgentService#authenticate(String)}, lists the {@link org.skyve.agent.AgentTool}s the
 * principal may call, each with its {@link org.skyve.agent.AgentToolAnnotations}, and runs one with
 * {@link org.skyve.agent.AgentService#call(AgentPrincipal, String, java.util.Map)}, which answers an
 * {@link org.skyve.agent.AgentAnswer}. The service is switched on per customer by the {@code <agentRoles>} of the
 * customer XML.
 *
 * @see org.skyve.agent.AgentService
 */
package org.skyve.agent;
