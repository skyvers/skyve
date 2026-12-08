package sail;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assumptions.assumeFalse;

import java.util.ArrayList;
import java.util.List;

import org.junit.jupiter.api.Tag;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;

import util.AbstractInterpretedSailScenario;
import org.skyve.sail.SailLoad;
import org.skyve.sail.SailSettings;

/**
 * The generic SAIL runner: runs the scripts and suites that {@value SailSettings#RUN} names, so a recorded script or a
 * suite file runs with no Java. Each entry is a file path (if such a file exists) or a classpath resource, and may be a
 * {@code <suite>}, a {@code <scenario>} or an {@code <automation>}, e.g.
 * <pre>
 * mvn -pl skyve-war -am verify -Psail -Dit.test=SailRunIT -Dfailsafe.failIfNoSpecifiedTests=false \
 * 	-Dsail.baseUrl=http://localhost:8080/skyve/ \
 * 	-Dsail.run=sail/kitchenSink/kitchensink.suite.xml,/home/me/recorded.xml -Dsail.var.password=admin
 * </pre>
 * ({@code -Psail} alone runs every SAIL IT but the load ones (tag {@code performance}), the destructive admin suite
 * included.) Entries run in order, each independent of the others: the test fails with every entry that failed.
 * Skipped (not failed) when {@value SailSettings#RUN} is not set. Runs against {@code -Dsail.baseUrl} (required); the other settings, such as
 * {@code sail.var.<name>} for a script's {@code {var:name}}, apply as usual.
 * <p>
 * With {@value SailSettings#LOAD_USERS} set, it is a load run ({@link SailLoad}): that many virtual users run the entries
 * at once, again and again, as the other {@code sail.load.*} settings say, e.g.
 * {@code -Dsail.load.users=5 -Dsail.load.rampUp=20s -Dsail.load.duration=2m}; a suite with a backup and restore bracket
 * is refused.
 */
@Tag("sail")
class SailRunIT extends AbstractInterpretedSailScenario {
	@Test
	void run() {
		SailSettings resolved = settings().resolve();
		List<String> entries = resolved.run();
		assumeFalse(entries.isEmpty(), "Set -D" + SailSettings.RUN + " (or SAIL_RUN) to the scripts and suites to run");
		if (resolved.loadUsers() > 0) {
			// a load run: every virtual user runs every entry in each iteration
			SailLoad.create().settings(settings()).run(entries.toArray(String[]::new));
			return;
		}
		List<Executable> outcomes = new ArrayList<>(entries.size());
		for (String entry : entries) {
			Throwable failure = runEntry(entry);
			if (failure != null) {
				outcomes.add(() -> {
					throw new AssertionError(entry + " failed: " + failure.getMessage(), failure);
				});
			}
		}
		assertAll("SAIL run of " + entries, outcomes);
	}

	/**
	 * Runs one entry.
	 *
	 * @return its failure, or null if it passed
	 */
	private Throwable runEntry(String entry) {
		System.out.println("SAIL run: " + entry);
		try {
			sailRun(entry);
			return null;
		}
		catch (AssertionError | RuntimeException e) { // a failed script, or a missing or invalid one
			return e;
		}
	}
}
