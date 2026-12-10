package sail.engine;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.spy;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.agent.AgentAnswer;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.sail.engine.AgentEndpoint;
import org.skyve.sail.engine.InProcessAgentEndpoint;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import util.AbstractEngineSail;

/**
 * Tests the seam between the SAIL engine executor and the engine ({@link AgentEndpoint}): a script run through an
 * endpoint that only replays what the in-process endpoint answered makes exactly the calls the in-process run made,
 * in the same order, and reaches the same step results, with no engine behind it. So an endpoint that reaches a
 * deployed server over MCP and answers as the service does drives the same run.
 */
class AgentEndpointH2Test extends AbstractEngineSail {
	/** A script that signs in, calls, confirms holds, answers questions (declining one) and signs out. */
	private static final String SCRIPT = "<automation uxui=\"desktop\" userAgentType=\"desktop\" testStrategy=\"Assert\" " +
											"xmlns=\"http://www.skyve.org/xml/sail\"><interaction name=\"Seam\"><method>" +
											"<login user=\"seam\" password=\"seam\" />" +
											"<navigateEdit module=\"kitchensink\" document=\"AgentGridFixture\" />" +
											"<action name=\"HumanAction\" />" +
											"<testValue binding=\"humanCount\" value=\"1\" />" +
											"<navigateEdit module=\"kitchensink\" document=\"DialogsFixture\" />" +
											"<action name=\"AskOnce\" confirm=\"false\" />" +
											"<action name=\"AskYesNo\" />" +
											"<navigateEdit module=\"kitchensink\" document=\"AgentFixture\" />" +
											"<dataEnter binding=\"reference\" value=\"R-seam\" />" +
											"<save />" +
											"<delete />" +
											"<testSuccess />" +
											"<logout />" +
											"</method></interaction></automation>";

	/**
	 * One call the executor made of its endpoint, and what the endpoint answered.
	 *
	 * @param method the endpoint's method
	 * @param request the call's arguments, in order
	 * @param answer what it answered: an {@link AgentAnswer}, a sign in's refusal, or {@code null}
	 */
	private record Exchange(@Nonnull String method, @Nonnull List<Object> request, @Nullable Object answer) {}

	/**
	 * An endpoint that passes each call to another and records it with its answer.
	 */
	private static final class RecordingEndpoint implements AgentEndpoint {
		/** The endpoint called. */
		private final AgentEndpoint delegate;
		/** The calls made, in order. */
		private final List<Exchange> exchanges = new ArrayList<>();

		/**
		 * Creates the endpoint.
		 *
		 * @param delegate the endpoint called
		 */
		RecordingEndpoint(@Nonnull AgentEndpoint delegate) {
			this.delegate = delegate;
		}

		@Override
		public @Nullable String signIn(@Nullable String customerName, @Nonnull String userName, @Nonnull String password, @Nullable List<String> roleNames) {
			String result = delegate.signIn(customerName, userName, password, roleNames);
			exchanges.add(new Exchange("signIn", Arrays.asList(customerName, userName, password, roleNames), result));
			return result;
		}

		@Override
		public void signOut() {
			delegate.signOut();
			exchanges.add(new Exchange("signOut", List.of(), null));
		}

		@Override
		public void endAutomation() {
			delegate.endAutomation();
			exchanges.add(new Exchange("endAutomation", List.of(), null));
		}

		@Override
		public @Nonnull AgentAnswer call(@Nonnull String tool, @Nonnull Map<String, Object> arguments) {
			AgentAnswer result = delegate.call(tool, arguments);
			exchanges.add(new Exchange("call", List.of(tool, arguments), result));
			return result;
		}

		@Override
		public @Nonnull AgentAnswer confirm(@Nonnull String id, @Nonnull String tool, @Nonnull Map<String, Object> arguments) {
			AgentAnswer result = delegate.confirm(id, tool, arguments);
			exchanges.add(new Exchange("confirm", List.of(id, tool, arguments), result));
			return result;
		}

		@Override
		public @Nonnull AgentAnswer answer(@Nonnull String id, @Nullable String code, @Nonnull String tool, @Nonnull Map<String, Object> arguments) {
			AgentAnswer result = delegate.answer(id, code, tool, arguments);
			exchanges.add(new Exchange("answer", Arrays.asList(id, code, tool, arguments), result));
			return result;
		}
	}

	/**
	 * A stub endpoint with no engine behind it: it answers each call with what the recorded run answered the call in
	 * the same position, and records the calls it receives.
	 */
	private static final class ReplayingEndpoint implements AgentEndpoint {
		/** The recorded run's calls, in order. */
		private final List<Exchange> recorded;
		/** The calls received, in order. */
		private final List<Exchange> received = new ArrayList<>();

		/**
		 * Creates the stub.
		 *
		 * @param recorded the recorded run's calls
		 */
		ReplayingEndpoint(@Nonnull List<Exchange> recorded) {
			this.recorded = recorded;
		}

		/**
		 * Records a call and answers what the recorded run answered in its position.
		 *
		 * @param method the method
		 * @param request the arguments
		 * @return the recorded answer
		 */
		private @Nullable Object receive(@Nonnull String method, @Nonnull List<Object> request) {
			int position = received.size();
			Object result = (position < recorded.size()) ? recorded.get(position).answer() : null;
			received.add(new Exchange(method, request, result));
			return result;
		}

		@Override
		public @Nullable String signIn(@Nullable String customerName, @Nonnull String userName, @Nonnull String password, @Nullable List<String> roleNames) {
			return (String) receive("signIn", Arrays.asList(customerName, userName, password, roleNames));
		}

		@Override
		public void signOut() {
			receive("signOut", List.of());
		}

		@Override
		public void endAutomation() {
			receive("endAutomation", List.of());
		}

		@Override
		public @Nonnull AgentAnswer call(@Nonnull String tool, @Nonnull Map<String, Object> arguments) {
			return answer(receive("call", List.of(tool, arguments)));
		}

		@Override
		public @Nonnull AgentAnswer confirm(@Nonnull String id, @Nonnull String tool, @Nonnull Map<String, Object> arguments) {
			return answer(receive("confirm", List.of(id, tool, arguments)));
		}

		@Override
		public @Nonnull AgentAnswer answer(@Nonnull String id, @Nullable String code, @Nonnull String tool, @Nonnull Map<String, Object> arguments) {
			return answer(receive("answer", Arrays.asList(id, code, tool, arguments)));
		}

		/**
		 * Returns a recorded answer, which must be an agent answer.
		 *
		 * @param answer the recorded answer
		 * @return it, as an agent answer
		 */
		private static @Nonnull AgentAnswer answer(@Nullable Object answer) {
			return (AgentAnswer) Objects.requireNonNull(answer, "The recorded run made no such call here");
		}
	}

	@BeforeEach
	@SuppressWarnings("static-method") // JUnit runs it on the instance
	void data() {
		user("seam", "seam");
	}

	@Test
	void aStubEndpointReceivesExactlyTheCallsTheInProcessOneDoesAndTheRunIsTheSame() {
		RecordingEndpoint inProcess = new RecordingEndpoint(new InProcessAgentEndpoint());
		EngineRun recorded = engineString("in process", SCRIPT, inProcess);
		List<Exchange> exchanges = inProcess.exchanges;
		ReplayingEndpoint stub = new ReplayingEndpoint(exchanges);
		EngineRun replayed = engineString("replayed", SCRIPT, stub);
		List<String> methods = exchanges.stream().map(Exchange::method).distinct().toList();
		assertAll(() -> assertNull(recorded.failure(), recorded.table()),
					// the script reaches every method of the endpoint
					() -> assertEquals(List.of("signIn", "call", "confirm", "answer", "signOut", "endAutomation"), methods),
					() -> assertTrue(exchanges.stream().anyMatch(e -> "answer".equals(e.method()) && (e.request().get(1) == null)),
										"a declined question is answered with no code"),
					() -> assertEquals(exchanges, stub.received),
					() -> assertEquals(recorded.steps(), replayed.steps(), replayed.table()),
					() -> assertNull(replayed.failure(), replayed.table()));
	}

	@Test
	void theExecutorPassesTheRolesRegisteredForTheUserToTheEndpoint() {
		viewRoles("seam", "admin.BasicUser");
		RecordingEndpoint inProcess = new RecordingEndpoint(new InProcessAgentEndpoint());
		engineString("roles", "<automation uxui=\"desktop\" userAgentType=\"desktop\" testStrategy=\"Assert\" " +
								"xmlns=\"http://www.skyve.org/xml/sail\"><interaction name=\"Seam\"><method>" +
								"<login user=\"seam\" password=\"seam\" />" +
								"</method></interaction></automation>",
						inProcess);
		assertEquals(new Exchange("signIn", Arrays.asList(null, "seam", "seam", List.of("admin.BasicUser")), null), inProcess.exchanges.get(0));
	}

	@Test
	void anEndpointWithNoOneSignedInRefusesEveryCallAndALoginMayNameItsCustomer() {
		InProcessAgentEndpoint nobody = new InProcessAgentEndpoint();
		Map<String, Object> none = Map.of();
		String refused = "No one is signed in: a <login/> must succeed first";
		RecordingEndpoint inProcess = new RecordingEndpoint(new InProcessAgentEndpoint());
		EngineRun run = engineString("customer", "<automation uxui=\"desktop\" userAgentType=\"desktop\" testStrategy=\"Assert\" " +
													"xmlns=\"http://www.skyve.org/xml/sail\"><interaction name=\"Seam\"><method>" +
													"<login customer=\"" + CUSTOMER + "\" user=\"seam\" password=\"seam\" />" +
													"</method></interaction></automation>",
										inProcess);
		assertAll(() -> assertEquals(refused, assertThrows(IllegalStateException.class, () -> nobody.call("observe", none)).getMessage()),
					() -> assertEquals(refused, assertThrows(IllegalStateException.class, () -> nobody.confirm("hold", "observe", none)).getMessage()),
					() -> assertEquals(refused, assertThrows(IllegalStateException.class, () -> nobody.answer("question", null, "observe", none)).getMessage()),
					() -> assertNull(run.failure(), run.table()),
					() -> assertEquals(new Exchange("signIn", Arrays.asList(CUSTOMER, "seam", "seam", null), null), inProcess.exchanges.get(0)));
	}

	/**
	 * A repository that knows no such user (its {@code retrieveUser} answers {@code null}, as a chain of repositories
	 * may) refuses the sign in as a wrong password does.
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit runs it on the instance
	void aUserTheRepositoryDoesNotKnowIsRefusedAsAWrongPasswordIs() {
		ProvidedRepository original = ProvidedRepositoryFactory.get();
		InProcessAgentEndpoint endpoint = new InProcessAgentEndpoint();
		ProvidedRepository unknowing = spy(original);
		doReturn(null).when(unknowing).retrieveUser(anyString());
		String refusal;
		ProvidedRepositoryFactory.set(unknowing);
		try {
			refusal = endpoint.signIn(CUSTOMER, "seam", "seam", null);
		}
		finally {
			ProvidedRepositoryFactory.set(original);
		}
		assertEquals("The user name or password is not correct", refusal);
	}

	/**
	 * A step that reads the agent's menu fails, naming the refusal, when the engine refuses to describe the system.
	 */
	@Test
	void aRefusedDescribeSystemFailsTheMenuStep() {
		AgentAnswer refused = new AgentAnswer(null, "rateLimited", "Too many requests");
		ReplayingEndpoint stub = new ReplayingEndpoint(List.of(new Exchange("signIn", List.of(), null), new Exchange("call", List.of(), refused)));
		EngineRun run = engineString("refused", "<automation uxui=\"desktop\" userAgentType=\"desktop\" testStrategy=\"Assert\" " +
													"xmlns=\"http://www.skyve.org/xml/sail\"><interaction name=\"Seam\"><method>" +
													"<login user=\"seam\" password=\"seam\" />" +
													"<testMenu module=\"kitchensink\" />" +
													"</method></interaction></automation>",
										stub);
		String reason = run.steps().get(1).reason();
		assertAll(() -> assertEquals(List.of("signIn", "call"), stub.received.stream().map(Exchange::method).limit(2).toList()),
					() -> assertEquals("describeSystem", stub.received.get(1).request().get(0)),
					() -> assertEquals("IllegalStateException: The engine refused to describe the system: rateLimited: Too many requests", reason, run.table()));
	}
}
