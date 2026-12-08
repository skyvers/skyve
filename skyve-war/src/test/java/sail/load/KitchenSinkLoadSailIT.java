package sail.load;

import java.time.Duration;

import org.junit.jupiter.api.AfterAll;
import org.junit.jupiter.api.Tag;
import org.junit.jupiter.api.Test;

import util.AbstractH2Test;
import org.skyve.sail.SailLoad;
import org.skyve.sail.SailServerLock;

/**
 * A load run of the kitchen sink conformance suite ({@code sail/kitchenSink/kitchensink.suite.xml}): 5 virtual users,
 * started over 20 seconds, each running the suite once (about 10 minutes with 5 users at once), each with its own
 * browser and run token. The suite has no bracket, and its members make and delete their own data, so the users can
 * run it at once.
 * <p>
 * It shows that {@link SailLoad} composes with any test: this one extends {@link AbstractH2Test}, as the Biz Hub Apps
 * ITs do, and releases the server lock itself. The settings beat the code as usual, e.g. {@code -Dsail.load.users=2},
 * or {@code -Dsail.load.iterations=3 -Dsail.load.maxP95=60s}.
 * <p>
 * {@code pf/pf-kitchensink-sail.xml} is left out: it signs in as admin with a wrong password on purpose, and every
 * virtual user signs in as admin, so with several users at once the failed attempts lock admin's account for all of
 * them. Tagged {@code performance}, not {@code smoke}: the {@code sail} profile leaves it out unless
 * {@code -Dgroups=performance} asks for it. Runs against {@code -Dsail.baseUrl} (required), never a shared server.
 */
@Tag("sail")
@Tag("performance")
class KitchenSinkLoadSailIT extends AbstractH2Test {
	@Test
	@SuppressWarnings({"static-method", "java:S2699"}) // the scripts' test steps are the assertions: the load run fails the test when an iteration fails
	void load() {
		// an iteration of the suite takes about 10 minutes: the time limit stops a run that hangs
		SailLoad load = SailLoad.users(5).rampUp(Duration.ofSeconds(20)).iterations(1).timeLimit(Duration.ofMinutes(20));
		// the bootstrap user's password on a test server; never in the scripts
		load.settings().variable("password", "admin")
				.suiteOnly("pf/pf-kitchensink-row-link.xml", "sc/", "workflow/");
		load.run("sail/kitchenSink/kitchensink.suite.xml");
	}

	@AfterAll
	static void releaseServer() {
		SailServerLock.releaseAll();
	}
}
