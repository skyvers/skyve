package org.skyve.sail.engine;

import java.util.List;
import java.util.Map;

import org.skyve.agent.AgentAnswer;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * How {@link SailEngineExecutor} reaches the agent engine: it signs in as a user, calls the engine's tools as that user's
 * agent with a {@code write} token would, confirms what the engine holds for the person and answers the questions it
 * asks, each answering an {@link AgentAnswer} as {@link org.skyve.agent.AgentService} answers it. The executor makes
 * every other decision (the steps, the checks, which hold to confirm and which button to choose), so a run through any
 * endpoint is the same run.
 *
 * <p>{@link InProcessAgentEndpoint} calls the service in this JVM (the executor's default). An endpoint that calls a
 * deployed server over MCP drives the same executor against it (a parity run, plan_agent_mcp_2.md 2c).
 *
 * <p>The executor makes a JSON round trip of each call's arguments before it passes them, and of each answer's result
 * and detail after, as an MCP transport does, so an endpoint need not.
 *
 * <p>Threading: an endpoint serves one executor, on the thread that runs the script.
 */
public interface AgentEndpoint {
	/**
	 * Signs in as a user, whose agent then makes the calls until the next sign in or sign out. A sign in that fails
	 * leaves no one signed in.
	 *
	 * @param customerName the customer, or {@code null} for the customer the run is for
	 * @param userName the user name; never {@code null}
	 * @param password the password; never {@code null}
	 * @param roleNames the roles the user signs in with, registered for the user ({@link org.skyve.sail.SailViewRoles}),
	 * 			or {@code null} for the user's own
	 * @return why the user cannot sign in (a wrong password, or a user agents may not act for), or {@code null} if signed
	 * 			in
	 * @throws IllegalStateException if the user cannot have the roles registered for it
	 */
	@Nullable String signIn(@Nullable String customerName,
								@Nonnull String userName,
								@Nonnull String password,
								@Nullable List<String> roleNames);

	/**
	 * Signs out: no one is signed in until the next sign in. The signed-out agent's conversations are left to expire.
	 */
	void signOut();

	/**
	 * Ends an automation: signs out, and puts back what the sign ins of the automation changed outside the endpoint.
	 */
	void endAutomation();

	/**
	 * Calls a tool as the signed-in user's agent ({@link org.skyve.agent.AgentService#call}).
	 *
	 * @param tool the tool; never {@code null}
	 * @param arguments the arguments, as JSON reads them; never {@code null}
	 * @return the result, or a refusal; a hold for the person with its {@link org.skyve.agent.AgentConfirmation}, a
	 * 			question with its {@link org.skyve.agent.AgentQuestion}; never {@code null}
	 * @throws IllegalStateException if no one is signed in
	 */
	@Nonnull AgentAnswer call(@Nonnull String tool, @Nonnull Map<String, Object> arguments);

	/**
	 * Confirms a hold for the person, running the held call again ({@link org.skyve.agent.AgentService#confirm}).
	 *
	 * @param id the hold's {@link org.skyve.agent.AgentConfirmation#id()}; never {@code null}
	 * @param tool the held call's tool; never {@code null}
	 * @param arguments the held call's arguments, as JSON reads them; never {@code null}
	 * @return what the call run again answers, as {@link #call} does; never {@code null}
	 * @throws IllegalStateException if no one is signed in
	 */
	@Nonnull AgentAnswer confirm(@Nonnull String id, @Nonnull String tool, @Nonnull Map<String, Object> arguments);

	/**
	 * Answers a question a call asked, as the person would ({@link org.skyve.agent.AgentService#answer}).
	 *
	 * @param id the question's {@link org.skyve.agent.AgentQuestion#id()}; never {@code null}
	 * @param code the code of the button chosen, or {@code null} to decline the question, which ends the call with
	 * 			nothing run
	 * @param tool the tool of the call that asked; never {@code null}
	 * @param arguments the arguments of the call that asked, as JSON reads them; never {@code null}
	 * @return what the call run again answers, as {@link #call} does; never {@code null}
	 * @throws IllegalStateException if no one is signed in
	 */
	@Nonnull AgentAnswer answer(@Nonnull String id, @Nullable String code, @Nonnull String tool, @Nonnull Map<String, Object> arguments);
}
