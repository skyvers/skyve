package sail.parity;

import java.nio.file.Path;

import org.skyve.metadata.sail.language.Suite.Evidence;
import org.skyve.sail.BrowserConfiguration;
import org.skyve.sail.SailScenario;
import org.skyve.sail.SailSettings;
import org.skyve.sail.SailViewRoles;
import org.skyve.sail.engine.McpAgentEndpoint;

import jakarta.annotation.Nonnull;

/**
 * Issues and revokes the agent token a parity run's engine leg signs in with, through the UI as admin, as a person does:
 * {@code parity-issue-token.xml} issues a one day write token named for the run and {@link TakeIssuedToken} reads it
 * from the page into memory; {@code parity-revoke-token.xml} deletes it from the Agent Tokens list; then
 * {@link #revoke(McpAgentEndpoint, String, String)} checks that the token answers 401.
 *
 * <p>Token hygiene: the token is held only in memory, by the caller and the endpoint it registers it with. The scripts
 * run in a scenario of their own that keeps no evidence (no failure page, snapshot or video), and refuses to run if a
 * setting would make it keep any; the token is never a variable, a log line or a message.
 *
 * <p>Threading: not thread-safe; one per parity run, on the test's thread.
 */
final class ParityToken implements AutoCloseable {
	/** The script that issues the token. */
	private static final String ISSUE = "sail/parity/parity-issue-token.xml";
	/** The script that revokes it. */
	private static final String REVOKE = "sail/parity/parity-revoke-token.xml";
	/** The variable the scripts name the token with. */
	private static final String NAME_VARIABLE = "parityTokenName";

	/** The token's name, unique to the run. */
	private final String name;
	/** The scenario the scripts run in, which keeps no evidence. */
	private final SailScenario scenario = new SailScenario(new SailViewRoles());
	/** Whether the issue script has started, so that a token may exist. */
	private boolean issuing;

	/**
	 * Prepares to issue a token with a name.
	 *
	 * @param name the token's name, unique to the run, as the audit's {@code actedBy} shows it; never {@code null}
	 * @throws IllegalStateException if the settings would keep evidence of the scripts' pages
	 */
	ParityToken(@Nonnull String name) {
		this.name = name;
		scenario.settings().evidence(Evidence.none).variable(NAME_VARIABLE, name);
		SailSettings settings = new BrowserConfiguration().settings(scenario.settings()).resolve();
		Path failures = settings.failureDir();
		Path snapshots = settings.snapshotDir();
		Path video = settings.videoDir();
		if ((failures != null) || (snapshots != null) || (video != null)) {
			throw new IllegalStateException("The agent token's page must never be recorded, but the SAIL settings keep evidence (failures " +
												failures + ", snapshots " + snapshots + ", video " + video +
												"): remove -Dsail.failureDir, -Dsail.snapshotDir, -Dsail.videoDir and -Dsail.evidence for a parity run");
		}
	}

	/**
	 * Returns the token's name, which the audit's {@code actedBy} shows for the token's changes.
	 *
	 * @return the name; never {@code null}
	 */
	@Nonnull String name() {
		return name;
	}

	/**
	 * Issues the token through the UI as admin, and answers it, from memory.
	 *
	 * @return the token; never {@code null}
	 * @throws AssertionError if the script fails
	 * @throws IllegalStateException if the script ran but read no token
	 */
	@Nonnull String issue() {
		issuing = true;
		String result;
		try {
			scenario.runResources(ISSUE);
		}
		finally {
			// taken even when the script fails after the call read it, so that no token is left in the call's static holder
			result = TakeIssuedToken.take();
		}
		if (result == null) {
			throw new IllegalStateException(ISSUE + " passed but read no agent token");
		}
		return result;
	}

	/**
	 * Revokes the token through the UI as admin, then checks that it answers 401: the endpoint, which holds the token for
	 * the user, must be refused a sign in with HTTP 401.
	 *
	 * @param endpoint the endpoint the token is registered with; never {@code null}
	 * @param userName the user the token is for; never {@code null}
	 * @param password the password the token is registered with; never {@code null}
	 * @throws AssertionError if the script fails, or the token still answers
	 */
	void revoke(@Nonnull McpAgentEndpoint endpoint, @Nonnull String userName, @Nonnull String password) {
		scenario.runResources(REVOKE);
		issuing = false;
		String refusal = endpoint.signIn(null, userName, password, null);
		if ((refusal == null) || (! refusal.startsWith("HTTP 401"))) {
			throw new AssertionError("The revoked agent token " + name + " should answer HTTP 401, but its sign in answered " + refusal);
		}
	}

	/**
	 * Revokes the token through the UI if the issue script started and {@link #revoke} has not run, as when the issue
	 * failed after the token was issued; then closes the scripts' scenario.
	 *
	 * @throws AssertionError if the revoke script fails
	 */
	@Override
	public void close() {
		try {
			if (issuing) {
				issuing = false;
				scenario.runResources(REVOKE);
			}
		}
		finally {
			scenario.close();
		}
	}

	/**
	 * Describes the token for a report: its name, never its value.
	 *
	 * @return the description; never {@code null}
	 */
	@Override
	public @Nonnull String toString() {
		return "ParityToken[" + name + "]";
	}
}
