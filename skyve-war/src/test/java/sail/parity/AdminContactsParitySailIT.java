package sail.parity;

import java.util.List;
import java.util.Map;

import org.junit.jupiter.api.Tag;
import org.junit.jupiter.api.Test;
import org.skyve.sail.engine.EngineStepResult.Outcome;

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
 * Its generated data ({@code testDataEnter}) differs between any two runs, so those values are accepted below.
 *
 * <p>What it leaves uncovered: the audit leaves out associations, so a communication's or contact's association targets
 * are not compared; and a contact's image and a communication's attachment are compared only as content ids, which are
 * normalised, so their bytes are not. {@link AdminContactsScParitySailIT} runs the SmartClient member, whose check boxes
 * save as the engine's do.
 */
@Tag("sail")
class AdminContactsParitySailIT extends AbstractParitySail {
	/**
	 * The generated contact's random values, in both admin contacts ITs: its name, email, mobile, contact type and
	 * business key, only in the generated contact's own rows (aligned #11 to #13 in both legs: its insert, update and
	 * delete, after the scripted contact's four rows, the template's three and the communication's four), and only
	 * where both legs saved a value. So a scripted contact's value never matches, nor a generated field the engine left
	 * empty (a {@code testDataEnter} defect). The pattern can match only those 18 cells (3 rows of 6 values), each at
	 * most one line, so its cap of 18 is the number of cells: when a random value happens to agree (the contact type, about
	 * half the time), the slot it leaves cannot accept anything else.
	 */
	static final KnownDifference GENERATED_CONTACT =
			new KnownDifference(Kind.NORMALISATION,
								"testDataEnter enters random values (DataBuilder's sail fixture), so the generated contact's name, email, mobile, type and business key differ between any two runs",
								"^browser #(1[123]) engine #\\1 [IUD] admin\\.Contact (column auditBizKey|value (bizKey|name|email1|mobile|contactType)): browser \"[^\"]*\" engine \"[^\"]*\"$",
								18);

	/**
	 * The differences accepted, each with its kind and the reason found in the oracle code (2026-12-10, on agent-2
	 * {@code 06410ce738}).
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
	 * <tr><td>normalisation gap</td><td>the contact of generated data: its name, email, mobile, contact type and the
	 * 		business key built from them, in its insert, update and delete</td><td>{@code testDataEnter} enters random
	 * 		values ({@code DataBuilder}'s {@code sail} fixture, in each leg's executor), so they differ between any two runs;
	 * 		the contact's rows still align, and every other value of theirs is compared. Narrowed to those six values, to
	 * 		the generated contact's own three rows, to values both legs saved, and to 18 lines, its 18 cells
	 * 		({@link #GENERATED_CONTACT})</td></tr>
	 * </table>
	 */
	private static final List<KnownDifference> KNOWN = List.of(
			new KnownDifference(Kind.RENDERER,
								"two-state check boxes (triState=\"false\") with no default: PrimeFaces' SelectBooleanCheckbox submits false; SmartClient sends nothing and saves null, as the engine does (decision 53)",
								" admin\\.Communication value (includeCalendar|monitorBcc|systemUse): browser false engine null$",
								12),
			GENERATED_CONTACT);

	/** How many of the engine leg's steps have each outcome: as in layer 1 ({@code AdminSuiteEngineH2Test}, its table {@code PF_02}: 76 passed, 4 not supported, 2 vacuous). */
	private static final Map<Outcome, Integer> ENGINE_OUTCOMES = Map.of(Outcome.PASSED, Integer.valueOf(76), Outcome.NOT_SUPPORTED, Integer.valueOf(4), Outcome.VACUOUS, Integer.valueOf(2));

	/**
	 * Compares what the browser and the engine save for the script.
	 */
	@Test
	@SuppressWarnings("java:S2699") // parity() asserts: no unexpected difference, every row by its leg's actor, the engine's outcomes
	void parity() {
		parity("sail/admin/pf/02-contacts-communications.xml", KNOWN, ENGINE_OUTCOMES);
	}
}
