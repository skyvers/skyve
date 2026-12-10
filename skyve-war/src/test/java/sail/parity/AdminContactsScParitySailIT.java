package sail.parity;

import java.util.List;
import java.util.regex.Pattern;

import org.junit.jupiter.api.Tag;
import org.junit.jupiter.api.Test;

import jakarta.annotation.Nonnull;
import sail.parity.AuditComparison.Kind;
import sail.parity.AuditComparison.KnownDifference;

/**
 * Parity layer 2 of the admin suite's {@code sc/02-contacts-communications.xml}: the SmartClient twin of
 * {@link AdminContactsParitySailIT}, the same contacts, communication templates and communications made, changed and
 * deleted, in SmartClient (desktop). The browser leg and the engine leg over {@code /mcp} must insert, update and delete
 * the same records with the same values (see {@link AbstractParitySail}, and docs/sail.md, "Parity layer 2").
 *
 * <p>Why this member: it shows by a run what the PrimeFaces member's renderer difference says, that SmartClient saves a
 * communication's untouched two-state check boxes as null, as the engine does; it signs in only as admin, so one token
 * covers it, and the bracket's restore and sign in are SmartClient's already. The SmartClient leg needs the desktop
 * {@code skyve-min.js} built in the server's war.
 *
 * <p>The engine leg runs the script without its {@code <switchMode/>}: the step chooses a renderer, which the engine
 * does not have, and the executor does not support it yet ({@code SailEngineExecutor.executeSwitchMode}); in the
 * {@code <before>}, it would stop the automation before anything is saved, so the leg would write no audit rows. Take
 * {@link #engineScript} out once the executor supports the step.
 *
 * <p>What it leaves uncovered: as for {@link AdminContactsParitySailIT}, association targets, and the bytes of the
 * contact's image and the communication's attachment.
 */
@Tag("sail")
class AdminContactsScParitySailIT extends AbstractParitySail {
	/** The step the engine leg runs without, with the white space before it. */
	private static final Pattern SWITCH_MODE = Pattern.compile("\\s*<switchMode\\s*/>");

	/**
	 * The differences accepted, each with its kind and the reason found in the oracle code (2026-12-10).
	 * <table>
	 * <caption>Known differences</caption>
	 * <tr><th>Kind</th><th>Difference</th><th>Reason</th></tr>
	 * <tr><td>executor gap</td><td>the contact of generated data is browser only: its insert, update and delete</td>
	 * 		<td>{@code testDataEnter} is not yet supported ({@code SailEngineExecutor}), so the engine's save is refused
	 * 		and nothing is saved, as in {@link AdminContactsParitySailIT}</td></tr>
	 * </table>
	 */
	private static final List<KnownDifference> KNOWN = List.of(
			new KnownDifference(Kind.EXECUTOR_GAP,
								"testDataEnter is not yet supported, so the engine saves no contact of generated data",
								"^browser only: browser #\\d+ [IUD] admin\\.Contact [IUD] admin\\.Contact \"(?!SAIL Contact )",
								3));

	/**
	 * Takes the {@code <switchMode/>} out of the engine leg's script, as the class says.
	 *
	 * @param sail the member's script; never {@code null}
	 * @return the script without the step; never {@code null}
	 * @throws IllegalStateException if the script has no {@code <switchMode/>}, so this override is no longer needed
	 */
	@Override
	protected @Nonnull String engineScript(@Nonnull String sail) {
		String result = SWITCH_MODE.matcher(sail).replaceAll("");
		if (result.equals(sail)) {
			throw new IllegalStateException("The script has no <switchMode/> to take out of the engine leg: remove AdminContactsScParitySailIT.engineScript");
		}
		return result;
	}

	/**
	 * Compares what the browser and the engine save for the script.
	 */
	@Test
	@SuppressWarnings("java:S2699") // parity() asserts: no unexpected difference, every row by its leg's actor
	void parity() {
		parity("sail/admin/sc/02-contacts-communications.xml", KNOWN);
	}
}
