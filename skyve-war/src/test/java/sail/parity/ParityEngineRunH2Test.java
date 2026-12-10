package sail.parity;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;

import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.agent.AgentAnswer;
import org.skyve.sail.engine.AgentEndpoint;
import org.skyve.sail.engine.EngineStepResult;
import org.skyve.sail.engine.EngineStepResult.Outcome;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import util.AbstractH2Test;

/**
 * Tests the parity engine leg's run ({@link AbstractParitySail#engineRun}) with an endpoint that only notes what it is
 * asked: the executor runs as a user of the server's customer, whose metadata it reads, not as the test's H2 customer
 * ({@code bizhub}); the thread's user is put back after; and the run answers the run token it ran with and its steps.
 */
@SuppressWarnings("static-method") // tests are instance methods
class ParityEngineRunH2Test extends AbstractH2Test {
	/** A script that only signs in, and checks the run token's variable. */
	private static final String SCRIPT = """
			<automation uxui="tablet" userAgentType="tablet" testStrategy="Assert" xmlns="http://www.skyve.org/xml/sail">
				<interaction name="Sign in">
					<method>
						<login user="admin" password="{var:password}" />
					</method>
				</interaction>
			</automation>
			""";

	/**
	 * An endpoint that signs anyone in, noting the thread user's customer at each sign in, and makes no calls.
	 */
	private static final class NotingEndpoint implements AgentEndpoint {
		/** The thread user's customer at each sign in. */
		private final List<String> customers = new ArrayList<>();
		/** The passwords signed in with. */
		private final List<String> passwords = new ArrayList<>();

		/**
		 * Notes the thread user's customer and the password, and signs in.
		 */
		@Override
		public @Nullable String signIn(@Nullable String customerName,
										@Nonnull String userName,
										@Nonnull String password,
										@Nullable List<String> roleNames) {
			customers.add(CORE.getUser().getCustomerName());
			passwords.add(password);
			return null;
		}

		/** Does nothing: there is no one to sign out. */
		@Override
		public void signOut() {
			// nothing signed in
		}

		/** Does nothing: no sign in changed anything. */
		@Override
		public void endAutomation() {
			// nothing to put back
		}

		/** Never called by the script. */
		@Override
		public @Nonnull AgentAnswer call(@Nonnull String tool, @Nonnull Map<String, Object> arguments) {
			throw new UnsupportedOperationException(tool);
		}

		/** Never called by the script. */
		@Override
		public @Nonnull AgentAnswer confirm(@Nonnull String id, @Nonnull String tool, @Nonnull Map<String, Object> arguments) {
			throw new UnsupportedOperationException(tool);
		}

		/** Never called by the script. */
		@Override
		public @Nonnull AgentAnswer answer(@Nonnull String id, @Nullable String code, @Nonnull String tool, @Nonnull Map<String, Object> arguments) {
			throw new UnsupportedOperationException(tool);
		}
	}

	/**
	 * The engine runs as a user of the server's customer ({@code demo}), the run's variables are the settings', the
	 * test's user is put back after, and the run answers its token.
	 */
	@Test
	void theEngineRunsAsAUserOfTheServersCustomer() {
		NotingEndpoint endpoint = new NotingEndpoint();
		StringBuilder steps = new StringBuilder();
		String before = CORE.getUser().getCustomerName();

		AbstractParitySail.LegRun run = AbstractParitySail.engineRun("a sign in", SCRIPT, Map.of("password", "secret"), endpoint, "demo", steps);
		String token = run.runToken();

		String after = CORE.getUser().getCustomerName();
		String table = steps.toString();
		assertAll(() -> assertEquals(List.of("demo"), endpoint.customers, table),
					() -> assertEquals(List.of("secret"), endpoint.passwords, table),
					() -> assertEquals("bizhub", before),
					() -> assertEquals(before, after, "the test's user is put back"),
					() -> assertTrue(token.matches("[0-9a-z]{8,13}"), token),
					() -> assertTrue(table.startsWith("1 steps: PASSED 1"), table),
					() -> assertEquals(List.of(Outcome.PASSED), run.steps().stream().map(EngineStepResult::outcome).toList()));
	}
}
