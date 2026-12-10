package sail.parity;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;

import java.io.IOException;
import java.io.InputStream;
import java.io.UncheckedIOException;
import java.net.URI;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.function.Supplier;

import org.junit.jupiter.api.Assumptions;
import org.junit.jupiter.api.Tag;
import org.skyve.CORE;
import org.skyve.impl.metadata.user.SuperUser;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.sail.execution.RunState;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.sail.language.Automation;
import org.skyve.metadata.sail.language.Automation.TestStrategy;
import org.skyve.metadata.sail.language.Scenario;
import org.skyve.metadata.user.User;
import org.skyve.sail.BrowserConfiguration;
import org.skyve.sail.SailSettings;
import org.skyve.sail.SailViewRoles;
import org.skyve.sail.engine.AgentEndpoint;
import org.skyve.sail.engine.EngineStepResult;
import org.skyve.sail.engine.McpAgentEndpoint;
import org.skyve.sail.engine.SailEngineExecutor;
import org.skyve.web.UserAgentType;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import sail.parity.AuditComparison.Difference;
import sail.parity.AuditComparison.KnownDifference;
import sail.parity.AuditComparison.Report;
import sail.parity.AuditNormaliser.Leg;
import sail.parity.AuditNormaliser.Normalisation;
import util.AbstractInterpretedSailScenario;

/**
 * The base of parity layer 2's ITs: runs a SAIL script in a browser and through the agent engine over {@code /mcp}
 * against one deployed server, from the same data, and compares what each leg saved, as the audit rows show it.
 *
 * <p><b>The run</b> ({@link #parity(String, List)}):
 * <ol>
 * <li>Checks that the customer audits its writes ({@link AuditReader#requireAuditInterceptor}).</li>
 * <li>Backs up the data ({@code parity-backup.xml}, in PrimeFaces).</li>
 * <li>The browser leg: runs {@code parity-run-token-<device>.xml}, whose call ({@link TakeRunToken}) notes the run token,
 * then the script, unchanged, through the SAIL browser harness, as one run; and reads the audit rows written after the
 * watermark taken before it ({@link AuditReader#written}).</li>
 * <li>Restores the backup ({@code parity-restore.xml}, in SmartClient), so that the engine leg starts from the same
 * data, its document numbers included.</li>
 * <li>Issues a write token for admin through the UI ({@link ParityToken}), held in memory only.</li>
 * <li>The engine leg: runs the same script through {@link SailEngineExecutor} with a {@link McpAgentEndpoint}, so that
 * every step is a call of {@code /mcp} as admin's agent, under Verify, so that a step the executor cannot do yet does
 * not stop the saves after it; the executor reads the metadata as a user of the server's customer; then reads its
 * audit rows.</li>
 * <li>Revokes the token through the UI, whether or not the leg failed, and checks that it answers 401.</li>
 * <li>Restores the backup again, whether or not a leg failed, and deletes it only once it is restored, so that the
 * server's data is left as it was found; a restore that fails leaves the backup on the server to restore by hand
 * ({@link ParityBracket}). A failed leg is the failure reported, with any failure of the clean-up after it suppressed
 * on it.</li>
 * <li>Normalises both legs' rows ({@link AuditNormaliser}) and compares them ({@link AuditComparison}) with the IT's
 * table of known differences; writes the report to {@code target/sail/parity/<script>.txt} with the normalisations and
 * the engine's step table; fails on any unexpected difference, on any engine row not written by this run's token, and
 * on any browser row written by an agent.</li>
 * </ol>
 *
 * <p><b>What it cannot see</b>: the audit detail ({@code AuditJSONGenerator}) leaves out relations, so an association's
 * target (a wrong lookup, say) is not compared; and content shows as its id, a UUID that is normalised, so its bytes are
 * not compared.
 *
 * <p><b>Settings</b> ({@code -D}): {@code sail.baseUrl} (required, as for every SAIL IT); {@value #JDBC_URL}, the
 * deployed server's JDBC URL, which the audit reader reads directly (see {@link AuditReader} for why), such as the
 * run-skyve server's {@code jdbc:h2:file:<run>/content/skyve;IFEXISTS=TRUE;AUTO_SERVER=TRUE}: without it the IT is
 * skipped, saying so; {@value #JDBC_USER} and {@value #JDBC_PASSWORD} (default {@code sa} and {@code sa});
 * {@value #CUSTOMER} (default {@code demo}, which has the audit interceptor). The scripts sign in as admin, password
 * admin, as the members do.
 *
 * <p>Threading: one run at a time, on the test's thread, under the SAIL server lock.
 */
@Tag("sail")
public abstract class AbstractParitySail extends AbstractInterpretedSailScenario {
	/** The deployed server's JDBC URL. */
	public static final String JDBC_URL = "parity.jdbcUrl";
	/** The deployed server's database user. */
	public static final String JDBC_USER = "parity.jdbcUser";
	/** The deployed server's database password. */
	public static final String JDBC_PASSWORD = "parity.jdbcPassword";
	/** The customer the scripts run as. */
	public static final String CUSTOMER_NAME = "parity.customer";

	/** The user the scripts sign in as, and the token is for. */
	protected static final String ADMIN = "admin";
	/** The user's password, as the scripts give it. */
	protected static final String ADMIN_PASSWORD = "admin";

	private static final Logger LOGGER = LoggerFactory.getLogger(AbstractParitySail.class);

	/** The bracket's backup. */
	private static final String BACKUP = "sail/parity/parity-backup.xml";
	/** The bracket's restore. */
	private static final String RESTORE = "sail/parity/parity-restore.xml";
	/** The bracket's last step. */
	private static final String DELETE_BACKUP = "sail/parity/parity-delete-backup.xml";
	/** The browser leg's first script, before its device ({@code desktop} or {@code tablet}). */
	private static final String RUN_TOKEN_SCRIPT = "sail/parity/parity-run-token-";
	/** How long the endpoint waits for each answer of {@code /mcp}. */
	private static final Duration TIMEOUT = Duration.ofSeconds(120);
	/** Where the reports are written. */
	private static final Path REPORTS = Path.of("target", "sail", "parity");

	/**
	 * What a leg wrote.
	 *
	 * @param leg the leg's name, times and run token; never {@code null}
	 * @param rows the audit rows it wrote; never {@code null}
	 * @param actedBy how each row's {@code actedBy} starts, naming the leg's agent token, or {@code null} if a person
	 * 			wrote them, so none may have one
	 */
	private record Written(@Nonnull Leg leg, @Nonnull List<AuditRow> rows, @Nullable String actedBy) {
		/**
		 * Describes each row whose {@code actedBy} is not the leg's.
		 *
		 * @return the rows' descriptions; never {@code null}
		 */
		@Nonnull List<String> notActedByTheLeg() {
			String expected = actedBy;
			return rows.stream()
						.filter(row -> {
							String acted = row.actedBy();
							return (expected == null) ? (acted != null) : ((acted == null) || (! acted.startsWith(expected)));
						})
						.map(row -> leg.name() + ": " + row.describe())
						.toList();
		}
	}

	/**
	 * The legs of a run.
	 *
	 * @param browser the browser leg; never {@code null}
	 * @param engine the engine leg; never {@code null}
	 */
	private record Legs(@Nonnull Written browser, @Nonnull Written engine) {
	}

	/**
	 * Runs a parity run of a script and compares its legs, as the class describes.
	 *
	 * @param member the script's test classpath resource, such as {@code sail/kitchenSink/pf/pf-converters-dates.xml};
	 * 			never {@code null}
	 * @param known the IT's table of known differences, each with its kind and reason; never {@code null}
	 * @return the comparison; never {@code null}
	 * @throws AssertionError if the browser leg fails, the token does not answer 401 once revoked, the comparison finds
	 * 			an unexpected difference, an engine row was not written by this run's token, or a browser row by an agent
	 * @throws IllegalStateException if a leg wrote no audit rows, or the browser leg's run token was not noted
	 */
	protected final @Nonnull Report parity(@Nonnull String member, @Nonnull List<KnownDifference> known) {
		String url = System.getProperty(JDBC_URL);
		Assumptions.assumeTrue((url != null) && (! url.isBlank()),
								"Parity layer 2 reads the deployed server's audit rows from its database: set -D" + JDBC_URL);
		String customerName = System.getProperty(CUSTOMER_NAME, "demo");
		Customer customer = CORE.getRepository().getCustomer(customerName);
		if (customer == null) {
			throw new IllegalStateException("There is no customer " + customerName + " (-D" + CUSTOMER_NAME + ")");
		}
		AuditReader.requireAuditInterceptor(customer);
		AuditReader reader = new AuditReader(Objects.requireNonNull(url),
												System.getProperty(JDBC_USER, "sa"),
												System.getProperty(JDBC_PASSWORD, "sa"),
												customerName);
		SailSettings resolved = new BrowserConfiguration().settings(settings()).resolve();
		String baseUrl = resolved.requireBaseUrl();
		Map<String, String> variables = resolved.variables();

		String sail = resource(member);
		String engineSail = engineScript(sail);
		StringBuilder steps = new StringBuilder(4096);
		if (! engineSail.equals(sail)) {
			steps.append("The engine leg ran the script as the IT adapts it (engineScript), not as the browser leg ran it\n");
		}
		URI mcp = URI.create(baseUrl + "mcp");
		Legs legs = ParityBracket.run(() -> sailScenario(BACKUP),
										() -> {
											Written browser = browserLeg(member, sail, reader);
											sailScenario(RESTORE);
											return new Legs(browser, engineLeg(member, engineSail, variables, reader, mcp, customerName, steps));
										},
										() -> sailScenario(RESTORE),
										() -> sailScenario(DELETE_BACKUP));

		Written browser = legs.browser();
		Written engine = legs.engine();
		Report result = AuditComparison.compare(AuditNormaliser.normalise(browser.rows(), browser.leg()),
												AuditNormaliser.normalise(engine.rows(), engine.leg()),
												known);
		String text = report(member, known, result, engine, steps);
		List<Difference> unexpected = result.unexpected();
		List<String> engineNotByItsToken = engine.notActedByTheLeg();
		List<String> browserByAnAgent = browser.notActedByTheLeg();
		assertAll(() -> assertEquals(List.of(), unexpected, text),
					() -> assertEquals(List.of(), engineNotByItsToken, "Engine leg rows not written by " + engine.actedBy() + "...)"),
					() -> assertEquals(List.of(), browserByAnAgent, "Browser leg rows written by an agent"));
		return result;
	}

	/**
	 * Returns the script the engine leg runs: the member's, as the browser leg runs it. An IT overrides this only to
	 * take out a step the executor does not support yet that would stop the engine leg before it saves anything, saying
	 * why; the report then says the engine leg ran the script adapted.
	 *
	 * @param sail the member's script; never {@code null}
	 * @return the script the engine leg runs; never {@code null}
	 */
	@SuppressWarnings("static-method") // an IT overrides it
	protected @Nonnull String engineScript(@Nonnull String sail) {
		return sail;
	}

	/**
	 * Runs the browser leg: the run token script, then the member, as one run of the SAIL browser harness.
	 *
	 * @param member the script's resource; never {@code null}
	 * @param sail the script; never {@code null}
	 * @param reader the audit reader; never {@code null}
	 * @return the leg and its rows; never {@code null}
	 * @throws IllegalStateException if the run token was not noted, or the leg wrote no audit rows
	 */
	private @Nonnull Written browserLeg(@Nonnull String member, @Nonnull String sail, @Nonnull AuditReader reader) {
		String tokenScript = runTokenScript(member, sail);
		return leg("browser", reader, () -> {
			String result;
			try {
				sailScenario(tokenScript, member);
			}
			finally {
				// taken even when the member fails, so that no later leg reads this one's
				result = TakeRunToken.take();
			}
			if (result == null) {
				throw new IllegalStateException(tokenScript + " ran without noting the browser leg's run token");
			}
			return result;
		}, null);
	}

	/**
	 * Returns the run token script for a member: the one of its first automation's device, so that the member carries on
	 * in the same browser.
	 *
	 * @param member the script's resource; never {@code null}
	 * @param sail the script; never {@code null}
	 * @return the run token script's resource; never {@code null}
	 * @throws IllegalArgumentException if there is no run token script for the device
	 */
	private static @Nonnull String runTokenScript(@Nonnull String member, @Nonnull String sail) {
		UserAgentType device = XMLMetaData.unmarshalSAILScenarioString(sail).getAutomations().get(0).getUserAgentType();
		String result = RUN_TOKEN_SCRIPT + device.toString() + ".xml";
		if (Thread.currentThread().getContextClassLoader().getResource(result) == null) {
			throw new IllegalArgumentException("Parity layer 2 has no run token script for " + member + "'s first device, " + device + ": add " + result);
		}
		return result;
	}

	/**
	 * Runs a leg between watermarks and reads what it wrote.
	 *
	 * @param name the leg's name; never {@code null}
	 * @param reader the audit reader; never {@code null}
	 * @param run runs the leg and answers its run token; never {@code null}
	 * @param actedBy how each row's {@code actedBy} starts, or {@code null} if a person wrote them
	 * @return the leg and its rows; never {@code null}
	 * @throws IllegalStateException if the leg wrote no audit rows
	 */
	private static @Nonnull Written leg(@Nonnull String name,
										@Nonnull AuditReader reader,
										@Nonnull Supplier<String> run,
										@Nullable String actedBy) {
		long watermark = reader.watermark();
		long start = System.currentTimeMillis();
		String runToken = run.get();
		Leg leg = new Leg(name, start, System.currentTimeMillis(), runToken);
		return new Written(leg, reader.written(watermark, name), actedBy);
	}

	/**
	 * Runs the engine leg: issues admin's token, runs the script through the engine over {@code /mcp} with it, reads
	 * what it wrote, and revokes the token, checking it answers 401, whether or not the leg failed (a failure of the
	 * revoke is then suppressed on the leg's).
	 *
	 * @param member the script's resource; never {@code null}
	 * @param sail the script the engine leg runs; never {@code null}
	 * @param variables the run's variables from the settings, as the browser leg has them; never {@code null}
	 * @param reader the audit reader; never {@code null}
	 * @param mcp the server's {@code /mcp} URL; never {@code null}
	 * @param customerName the customer; never {@code null}
	 * @param steps where the engine's step table is put; never {@code null}
	 * @return the leg and its rows; never {@code null}
	 */
	private static @Nonnull Written engineLeg(@Nonnull String member,
												@Nonnull String sail,
												@Nonnull Map<String, String> variables,
												@Nonnull AuditReader reader,
												@Nonnull URI mcp,
												@Nonnull String customerName,
												@Nonnull StringBuilder steps) {
		try (McpAgentEndpoint endpoint = new McpAgentEndpoint(mcp, customerName, TIMEOUT);
				ParityToken token = new ParityToken("SAIL parity " + Long.toString(System.currentTimeMillis(), Character.MAX_RADIX))) {
			endpoint.register(ADMIN, ADMIN_PASSWORD, token.issue());
			// AgentTokens.actedBy: "agent token <name> (<id>)"
			String actedBy = "agent token " + token.name() + " (";
			return ParityBracket.thenAlways(() -> leg("engine", reader, () -> engineRun(member, sail, variables, endpoint, customerName, steps), actedBy),
											() -> token.revoke(endpoint, ADMIN, ADMIN_PASSWORD));
		}
	}

	/**
	 * Runs a script through the engine with an endpoint, under Verify, and puts its step table. Each automation of a
	 * scenario runs even if one before it failed, as the saves of a later automation are what the leg compares; the
	 * variables an earlier one captured carry on.
	 *
	 * <p>The executor reads the metadata (menus, attributes, display values) as the thread's user's customer, so it runs
	 * as a user of the server's customer, not the test's H2 customer ({@code bizhub}), whose modules and roles differ;
	 * the thread's user is put back after.
	 *
	 * @param member names the script; never {@code null}
	 * @param sail the script; never {@code null}
	 * @param variables the run's variables from the settings; never {@code null}
	 * @param endpoint the endpoint; never {@code null}
	 * @param customerName the server's customer; never {@code null}
	 * @param steps where the step table is put, with the failure of each automation that failed; never {@code null}
	 * @return the run token the script ran with; never {@code null}
	 */
	static @Nonnull String engineRun(@Nonnull String member,
										@Nonnull String sail,
										@Nonnull Map<String, String> variables,
										@Nonnull AgentEndpoint endpoint,
										@Nonnull String customerName,
										@Nonnull StringBuilder steps) {
		Scenario scenario = XMLMetaData.unmarshalSAILScenarioString(sail);
		SailEngineExecutor executor = new SailEngineExecutor(endpoint);
		executor.useViewRoles(new SailViewRoles());
		RunState run = new RunState();
		variables.forEach(run::putVariable);
		executor.shareRun(run);
		executor.useTestStrategy(TestStrategy.Verify);
		StringBuilder failures = new StringBuilder();
		AbstractPersistence persistence = AbstractPersistence.get();
		User testUser = persistence.getUser();
		SuperUser serverUser = new SuperUser();
		serverUser.setCustomerName(customerName);
		serverUser.setName(ADMIN);
		serverUser.setId(ADMIN);
		persistence.setUser(serverUser);
		try {
			for (Automation automation : scenario.getAutomations()) {
				try {
					automation.execute(executor);
				}
				catch (AssertionError e) {
					// carry on: a later automation may still save (a browser scenario would stop here)
					failures.append("An engine leg automation ended with: ").append(e.getMessage()).append('\n');
				}
			}
		}
		finally {
			persistence.setUser(testUser);
		}
		String table = EngineStepResult.table(executor.getResults());
		LOGGER.info("Parity engine leg of {}:\n{}", member, table);
		steps.append(table).append('\n').append(failures);
		return run.getRunToken();
	}

	/**
	 * Writes the report of a run to {@code target/sail/parity/<script>.txt}, and logs it.
	 *
	 * @param member the script's resource; never {@code null}
	 * @param known the known differences; never {@code null}
	 * @param report the comparison; never {@code null}
	 * @param engine the engine leg; never {@code null}
	 * @param steps the engine's step table; never {@code null}
	 * @return the report's text; never {@code null}
	 */
	private static @Nonnull String report(@Nonnull String member,
											@Nonnull List<KnownDifference> known,
											@Nonnull Report report,
											@Nonnull Written engine,
											@Nonnull CharSequence steps) {
		StringBuilder text = new StringBuilder(8192);
		text.append("Parity layer 2 of ").append(member).append('\n').append(report.text()).append('\n');
		text.append("Known differences (").append(known.size()).append("):\n");
		for (KnownDifference each : known) {
			text.append("  ").append(each.kind()).append(": ").append(each.reason()).append(" /").append(each.pattern().pattern())
					.append("/ at most ").append(each.most()).append('\n');
		}
		text.append("\nNormalisations:\n");
		for (Normalisation normalisation : Normalisation.values()) {
			text.append("  ").append(normalisation.name()).append(": ").append(normalisation.what()).append(": ").append(normalisation.reason()).append('\n');
		}
		List<AuditRow> rows = engine.rows();
		text.append("\nEngine leg rows (").append(rows.size()).append("):\n");
		for (AuditRow row : rows) {
			text.append("  ").append(row.describe()).append(' ').append(row.actionName()).append('\n');
		}
		text.append("\nEngine leg steps:\n").append(steps);
		String result = text.toString();
		String file = member.substring(member.lastIndexOf('/') + 1).replace(".xml", ".txt");
		try {
			Files.createDirectories(REPORTS);
			Files.writeString(REPORTS.resolve(file), result, StandardCharsets.UTF_8);
		}
		catch (IOException e) {
			throw new UncheckedIOException("Could not write the parity report " + file, e);
		}
		LOGGER.info("{}", result);
		return result;
	}

	/**
	 * Reads a script from the test classpath.
	 *
	 * @param resourceName the resource; never {@code null}
	 * @return its text; never {@code null}
	 * @throws IllegalArgumentException if it is missing
	 */
	private static @Nonnull String resource(@Nonnull String resourceName) {
		try (InputStream stream = Thread.currentThread().getContextClassLoader().getResourceAsStream(resourceName)) {
			if (stream == null) {
				throw new IllegalArgumentException("SAIL resource " + resourceName + " is not on the test classpath");
			}
			return new String(stream.readAllBytes(), StandardCharsets.UTF_8);
		}
		catch (IOException e) {
			throw new UncheckedIOException("Could not read resource " + resourceName, e);
		}
	}
}
