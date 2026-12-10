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
 *
 * <p>What it leaves uncovered: the audit leaves out associations, so a communication's or contact's association targets
 * are not compared; and a contact's image and a communication's attachment are compared only as content ids, which are
 * normalised, so their bytes are not. {@link AdminContactsScParitySailIT} runs the SmartClient member, whose check boxes
 * save as the engine's do.
 */
@Tag("sail")
class AdminContactsParitySailIT extends AbstractParitySail {
	/**
	 * The differences accepted, each with its kind and the reason found in the oracle code (2026-12-10, on the seam
	 * {@code 05b64477db}).
	 * <table>
	 * <caption>Known differences</caption>
	 * <tr><th>Kind</th><th>Difference</th><th>Reason</th></tr>
	 * <tr><td>renderer difference</td><td>a communication's {@code includeCalendar}, {@code monitorBcc} and
	 * 		{@code systemUse}, in each of its four rows: PrimeFaces saves false, the engine null</td><td>{@code Communication.xml}
	 * 		gives the three booleans no default, and the edit view shows them as {@code <checkBox triState="false"/>}, which
	 * 		PrimeFaces builds as a two-state {@code SelectBooleanCheckbox} ({@code TabularComponentBuilder.checkBoxInput})
	 * 		that submits false when left unticked. SmartClient's check box ({@code renderFormCheckBox}) sends nothing when
	 * 		untouched, so it saves null, as the engine does (it sets only the values a step enters); decision 53 has the
	 * 		engine match SmartClient, so the difference is PrimeFaces'. {@link AdminContactsScParitySailIT} shows it by a
	 * 		run</td></tr>
	 * <tr><td>executor gap</td><td>the contact of generated data is browser only: its insert, update and delete</td><td>{@code testDataEnter} is not
	 * 		yet supported ({@code SailEngineExecutor}), so the engine's save is refused ("Name is required") and nothing is
	 * 		saved. Once it is supported, its random values will differ between the legs, as they do between any two
	 * 		browser runs (a normalisation gap)</td></tr>
	 * </table>
	 */
	private static final List<KnownDifference> KNOWN = List.of(
			new KnownDifference(Kind.RENDERER,
								"two-state check boxes (triState=\"false\") with no default: PrimeFaces' SelectBooleanCheckbox submits false; SmartClient sends nothing and saves null, as the engine does (decision 53)",
								" admin\\.Communication value (includeCalendar|monitorBcc|systemUse): browser false engine null$",
								12),
			new KnownDifference(Kind.EXECUTOR_GAP,
								"testDataEnter is not yet supported, so the engine saves no contact of generated data",
								"^browser only: browser #\\d+ [IUD] admin\\.Contact [IUD] admin\\.Contact \"(?!SAIL Contact )",
								3));

	/**
	 * Compares what the browser and the engine save for the script.
	 */
	@Test
	@SuppressWarnings("java:S2699") // parity() asserts: no unexpected difference, every row by its leg's actor
	void parity() {
		parity("sail/admin/pf/02-contacts-communications.xml", KNOWN);
	}
}
