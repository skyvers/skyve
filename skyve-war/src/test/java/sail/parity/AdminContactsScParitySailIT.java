package sail.parity;

import java.util.List;
import java.util.Map;

import org.junit.jupiter.api.Tag;
import org.junit.jupiter.api.Test;
import org.skyve.sail.engine.EngineStepResult.Outcome;

import sail.parity.AuditComparison.Kind;
import sail.parity.AuditComparison.KnownDifference;

/**
 * Parity layer 2 of the admin suite's {@code sc/02-contacts-communications.xml}: the SmartClient twin of
 * {@link AdminContactsParitySailIT}, the same contacts, communication templates and communications made, changed and
 * deleted, in SmartClient (desktop). The browser leg and the engine leg over {@code /mcp} must insert, update and delete
 * the same records with the same values (see {@link AbstractParitySail}, and docs/sail.md, "Parity layer 2").
 *
 * <p>Why this member: it shows by a run what the PrimeFaces member's renderer difference says, that SmartClient saves a
 * communication's untouched two-state check boxes as null, as the engine does (no difference in them, 2026-12-10); it signs in only as admin, so one token
 * covers it, and the bracket's restore and sign in are SmartClient's already. The SmartClient leg needs the desktop
 * {@code skyve-min.js} built in the server's war.
 *
 * <p>What it leaves uncovered: as for {@link AdminContactsParitySailIT}, association targets, and the bytes of the
 * contact's image and the communication's attachment.
 */
@Tag("sail")
class AdminContactsScParitySailIT extends AbstractParitySail {
	/**
	 * The differences accepted, each with its kind and the reason found in the oracle code (2026-12-10).
	 * <table>
	 * <caption>Known differences</caption>
	 * <tr><th>Kind</th><th>Difference</th><th>Reason</th></tr>
	 * <tr><td>renderer difference</td><td>a communication template's {@code template}, in its three rows: SmartClient
	 * 		saves {@code <p>{body}</p>}, the engine {@code {body}}</td><td>the SmartClient view edits the template in its
	 * 		HTML editor (the script says so), which saves the typed text as a paragraph; PrimeFaces
	 * 		({@link AdminContactsParitySailIT}) and the engine save the text as typed</td></tr>
	 * <tr><td>normalisation gap</td><td>the contact of generated data's random values</td><td>as in
	 * 		{@link AdminContactsParitySailIT#GENERATED_CONTACT}</td></tr>
	 * </table>
	 */
	private static final List<KnownDifference> KNOWN = List.of(
			new KnownDifference(Kind.RENDERER,
								"SmartClient's HTML editor saves the typed template as a paragraph, <p>{body}</p>; PrimeFaces and the engine save it as typed",
								"^browser #\\d+ engine #\\d+ [IUD] admin\\.CommunicationTemplate value template: browser \"<p>\\{body\\}</p>\" engine \"\\{body\\}\"$",
								3),
			AdminContactsParitySailIT.GENERATED_CONTACT);

	/** How many of the engine leg's steps have each outcome: as in layer 1 ({@code AdminSuiteEngineH2Test}, its table {@code SC_02}: 78 passed, 2 not supported). */
	private static final Map<Outcome, Integer> ENGINE_OUTCOMES = Map.of(Outcome.PASSED, Integer.valueOf(78), Outcome.NOT_SUPPORTED, Integer.valueOf(2));

	/**
	 * Compares what the browser and the engine save for the script.
	 */
	@Test
	@SuppressWarnings("java:S2699") // parity() asserts: no unexpected difference, every row by its leg's actor, the engine's outcomes
	void parity() {
		parity("sail/admin/sc/02-contacts-communications.xml", KNOWN, ENGINE_OUTCOMES);
	}
}
