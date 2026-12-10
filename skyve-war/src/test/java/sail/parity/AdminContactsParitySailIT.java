package sail.parity;

import java.util.List;

import org.junit.jupiter.api.Tag;
import org.junit.jupiter.api.Test;

import sail.parity.AuditComparison.Kind;
import sail.parity.AuditComparison.KnownDifference;

/**
 * Parity layer 2 of the admin suite's {@code pf/02-contacts-communications.xml}: contacts, communication templates and
 * communications made, changed and deleted in PrimeFaces (tablet), with uploads and a contact of generated data. The
 * browser leg and the engine leg over {@code /mcp} must insert, update and delete the same records with the same values
 * (see {@link AbstractParitySail}, and docs/sail.md, "Parity layer 2").
 *
 * <p>Why this member: of the admin members in layer 1's set, it is the one that signs in only as admin, so one token
 * covers it, and it inserts, updates and deletes documents of the admin module, uploads content and runs actions that
 * save. 03 and 11 sign in as users they make during the run, who would need a token each, issued mid-run, which the
 * executor's endpoint cannot do (it signs in with the tokens registered before the run); 08 is mostly uploads and tags.
 * Its generated data ({@code testDataEnter}) differs between any two runs, so those rows are accepted below.
 */
@Tag("sail")
class AdminContactsParitySailIT extends AbstractParitySail {
	/**
	 * The differences accepted, each with its kind and the reason found in the oracle code (2026-12-10, on the seam
	 * {@code 05b64477db}).
	 * <table>
	 * <caption>Known differences</caption>
	 * <tr><th>Kind</th><th>Difference</th><th>Reason</th></tr>
	 * <tr><td>engine difference</td><td>a new communication's {@code includeCalendar}, {@code monitorBcc} and
	 * 		{@code systemUse}: the browser saves false, the engine null</td><td>{@code Communication.xml} gives the three
	 * 		booleans no default, and the edit view shows them as {@code <checkBox triState="false"/>}, which PrimeFaces
	 * 		builds as a two-state {@code SelectBooleanCheckbox} ({@code TabularComponentBuilder.checkBoxInput}) that
	 * 		submits false when left unticked; the engine sets only the values a step enters, so the three stay
	 * 		null</td></tr>
	 * <tr><td>executor gap</td><td>the contact of generated data is browser only</td><td>{@code testDataEnter} is not
	 * 		yet supported ({@code SailEngineExecutor}), so the engine's save is refused ("Name is required") and nothing is
	 * 		saved. Once it is supported, its random values will differ between the legs, as they do between any two
	 * 		browser runs (a normalisation gap)</td></tr>
	 * </table>
	 */
	private static final List<KnownDifference> KNOWN = List.of(
			new KnownDifference(Kind.ENGINE,
								"two-state check boxes (triState=\"false\") with no default: the browser submits false, the engine leaves null",
								" admin\\.Communication value (includeCalendar|monitorBcc|systemUse): browser false engine null$"),
			new KnownDifference(Kind.EXECUTOR_GAP,
								"testDataEnter is not yet supported, so the engine saves no contact of generated data",
								"^browser only: browser #\\d+ [IUD] admin\\.Contact [IUD] admin\\.Contact \"(?!SAIL Contact )"));

	/**
	 * Compares what the browser and the engine save for the script.
	 */
	@Test
	@SuppressWarnings("java:S2699") // parity() asserts: no unexpected difference, every engine row the agent's
	void parity() {
		parity("sail/admin/pf/02-contacts-communications.xml", KNOWN);
	}
}
