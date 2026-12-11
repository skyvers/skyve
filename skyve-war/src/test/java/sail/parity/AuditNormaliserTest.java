package sail.parity;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static sail.parity.AuditFixtures.BROWSER;
import static sail.parity.AuditFixtures.BROWSER_MILLIS;
import static sail.parity.AuditFixtures.ENGINE;
import static sail.parity.AuditFixtures.ENGINE_MILLIS;
import static sail.parity.AuditFixtures.browserRow;
import static sail.parity.AuditFixtures.engineRow;
import static sail.parity.AuditFixtures.with;

import java.time.Instant;
import java.util.EnumSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;

import jakarta.annotation.Nonnull;
import sail.parity.AuditComparison.Report;
import sail.parity.AuditNormaliser.Leg;
import sail.parity.AuditNormaliser.Normalisation;
import sail.parity.AuditNormaliser.Operation;

/**
 * Tests the parity normaliser on real audit JSON: a browser leg's rows and an engine leg's rows of the same saves
 * compare equal once normalised, and each normalisation of the table is needed: without it, the comparison finds the
 * difference it is there to remove.
 */
@SuppressWarnings("static-method") // tests are instance methods
class AuditNormaliserTest {
	/** A task run, as a task run records it: the run's id, then its outermost task's key. */
	private static final String TASK_RUN = "0193a3c5-0000-7000-8000-000000000002 kitchensink.FileClaim";

	/**
	 * Returns the browser leg's rows: record a inserted, then saved again with OK, with a time stamped at each save.
	 *
	 * @return the rows; never {@code null}
	 */
	private static @Nonnull List<AuditRow> browserRows() {
		return List.of(stamped(browserRow("I", BROWSER_MILLIS), BROWSER_MILLIS),
						stamped(browserRow("U", BROWSER_MILLIS + 501L), BROWSER_MILLIS + 501L));
	}

	/**
	 * Returns the engine leg's rows of the same saves.
	 *
	 * @return the rows; never {@code null}
	 */
	private static @Nonnull List<AuditRow> engineRows() {
		return List.of(stamped(engineRow("I", ENGINE_MILLIS), ENGINE_MILLIS),
						stamped(engineRow("U", ENGINE_MILLIS + 230L), ENGINE_MILLIS + 230L));
	}

	/**
	 * Returns a row with a time stamped at its save, as a created or changed time is.
	 *
	 * @param row the row; never {@code null}
	 * @param millis the save's time
	 * @return the row; never {@code null}
	 */
	private static @Nonnull AuditRow stamped(@Nonnull AuditRow row, long millis) {
		return with(row, "", "ddMmYyyyDateTime", Instant.ofEpochMilli(millis - (millis % 60_000L)).toString().replace("Z", ".000Z"));
	}

	/**
	 * Compares the legs normalised with some of the normalisations.
	 *
	 * @param applied the normalisations applied; never {@code null}
	 * @return the report; never {@code null}
	 */
	private static @Nonnull Report compare(@Nonnull Set<Normalisation> applied) {
		return AuditComparison.compare(AuditNormaliser.normalise(browserRows(), BROWSER, applied),
										AuditNormaliser.normalise(engineRows(), ENGINE, applied),
										List.of());
	}

	/**
	 * The two legs' rows of the same saves compare equal once normalised as an IT normalises them, and so do two
	 * records' rows written in one millisecond in either order: so leaving any normalisation out of
	 * {@link AuditNormaliser#normalise(List, AuditNormaliser.Leg)} fails this test.
	 */
	@Test
	void theLegsOfTheSameSavesMatchOnceNormalised() {
		Report report = AuditComparison.compare(AuditNormaliser.normalise(browserRows(), BROWSER),
												AuditNormaliser.normalise(engineRows(), ENGINE),
												List.of());
		List<AuditRow> moment = sameMoment();
		Report ordered = AuditComparison.compare(AuditNormaliser.normalise(moment, BROWSER),
													AuditNormaliser.normalise(List.of(moment.get(1), moment.get(0)), BROWSER),
													List.of());
		String text = report.text();
		assertAll(() -> assertEquals(List.of(), report.differences(), text),
					() -> assertEquals(2, report.matched(), text),
					() -> assertEquals(List.of(), ordered.differences(), ordered.text()));
	}

	/**
	 * Without each normalisation the comparison finds what it removes: the audit row's own id and time, the agent's
	 * columns, the record ids, the run token, the stamped times, and (for rows written in the same
	 * millisecond in another order) the order.
	 */
	@Test
	void eachNormalisationIsNeeded() {
		Report withoutAuditRow = compare(EnumSet.complementOf(EnumSet.of(Normalisation.AUDIT_ROW)));
		List<Executable> checks = List.of(
				() -> assertDifference(Normalisation.AUDIT_ROW, withoutAuditRow, "column bizId: "),
				() -> assertDifference(Normalisation.AUDIT_ROW, withoutAuditRow, "column millis: "),
				() -> assertDifference(Normalisation.AGENT_COLUMNS, compare(EnumSet.complementOf(EnumSet.of(Normalisation.AGENT_COLUMNS))), "column actedBy: browser null engine \"agent token parity"),
				() -> assertDifference(Normalisation.RECORD_IDS, compare(EnumSet.complementOf(EnumSet.of(Normalisation.RECORD_IDS))), "value dateRows[0].bizId: "),
				() -> assertDifference(Normalisation.RUN_TOKEN, compare(EnumSet.complementOf(EnumSet.of(Normalisation.RUN_TOKEN))), "value name: browser \"SAIL dates mxhdbq6f a\""),
				() -> assertDifference(Normalisation.NOW_TIMES, compare(EnumSet.complementOf(EnumSet.of(Normalisation.NOW_TIMES))), "value ddMmYyyyDateTime: "),
				() -> assertDifference(Normalisation.ROW_ORDER, sameMillisecond(EnumSet.complementOf(EnumSet.of(Normalisation.ROW_ORDER))), "browser only: "));
		assertAll(checks.stream());
	}

	/**
	 * Compares a leg that wrote two records' rows in one millisecond with a leg that wrote them in the other order.
	 *
	 * @param applied the normalisations applied; never {@code null}
	 * @return the report; never {@code null}
	 */
	private static @Nonnull Report sameMillisecond(@Nonnull Set<Normalisation> applied) {
		List<AuditRow> moment = sameMoment();
		return AuditComparison.compare(AuditNormaliser.normalise(moment, BROWSER, applied),
										AuditNormaliser.normalise(List.of(moment.get(1), moment.get(0)), BROWSER, applied),
										List.of());
	}

	/**
	 * Returns two records' rows written in one millisecond: record a's insert and a lookup value's.
	 *
	 * @return the rows; never {@code null}
	 */
	private static @Nonnull List<AuditRow> sameMoment() {
		AuditRow converters = browserRow("I", BROWSER_MILLIS);
		AuditRow other = new AuditRow("01a25f55-2a2e-7000-8000-0000000000ff", BROWSER_MILLIS, "I", "kitchensink", "LookupDescription",
										"01a25f55-2a2e-7000-8000-0000000000fe", "Other", "admin", null, null, null, null,
										AuditReader.detail("{\"\":{\"bizId\":\"01a25f55-2a2e-7000-8000-0000000000fe\",\"description\":\"Other\"}}"));
		return List.of(converters, other);
	}

	/**
	 * Asserts a comparison found a difference that starts as given.
	 *
	 * @param left the normalisation left out; never {@code null}
	 * @param report the comparison; never {@code null}
	 * @param text found in a difference's text; never {@code null}
	 */
	private static void assertDifference(@Nonnull Normalisation left, @Nonnull Report report, @Nonnull String text) {
		assertTrue(report.differences().stream().anyMatch(d -> d.text().contains(text)),
					"without " + left + " a difference containing [" + text + "]:\n" + report.text());
	}

	/**
	 * An engine leg a task runs, whose rows record the task run that a browser leg never has, matches the browser leg
	 * once normalised; without the agent's columns dropped, the task run is a difference.
	 */
	@Test
	void aTaskRunsRowsMatchTheBrowsersOnceNormalised() {
		List<AuditRow> taskRows = engineRows().stream().map(AuditNormaliserTest::ofTheTaskRun).toList();
		Report report = AuditComparison.compare(AuditNormaliser.normalise(browserRows(), BROWSER),
												AuditNormaliser.normalise(taskRows, ENGINE),
												List.of());
		Set<Normalisation> withoutAgentColumns = EnumSet.complementOf(EnumSet.of(Normalisation.AGENT_COLUMNS));
		Report without = AuditComparison.compare(AuditNormaliser.normalise(browserRows(), BROWSER, withoutAgentColumns),
													AuditNormaliser.normalise(taskRows, ENGINE, withoutAgentColumns),
													List.of());
		assertAll(() -> assertEquals(List.of(), report.differences(), report.text()),
					() -> assertEquals(2, report.matched(), report.text()),
					() -> assertDifference(Normalisation.AGENT_COLUMNS, without, "column taskRun: browser null engine \""));
	}

	/**
	 * Returns a copy of a row as a task run wrote it: with {@link #TASK_RUN}.
	 *
	 * @param row the row; never {@code null}
	 * @return the copy; never {@code null}
	 */
	private static @Nonnull AuditRow ofTheTaskRun(@Nonnull AuditRow row) {
		return new AuditRow(row.bizId(), row.millis(), row.operation(), row.moduleName(), row.documentName(), row.auditBizId(),
							row.auditBizKey(), row.userName(), row.actedBy(), row.actionName(), row.conversationId(), TASK_RUN,
							row.detail());
	}

	/**
	 * The leg's own run token is replaced wherever it is, after text as well as on its own; another leg's token, and
	 * another base-36 word of the leg's time, stay to be compared.
	 */
	@Test
	void theLegsRunTokenBecomesRun() {
		String ofTheLegsTime = Long.toString(BROWSER.startMillis() + 1_000L, Character.MAX_RADIX);
		assertAll(() -> assertEquals("SAIL dates {run} a", normalisedName("SAIL dates mxhdbq6f a", BROWSER)),
					() -> assertEquals("jane{run}", normalisedName("janemxhdbq6f", BROWSER)),
					() -> assertEquals("0400 002 {run} and {run}", normalisedName("0400 002 mxhdbq6f and mxhdbq6f", BROWSER)),
					() -> assertEquals("SAIL dates mxhdbq6f a", normalisedName("SAIL dates mxhdbq6f a", ENGINE), "another leg's token"),
					() -> assertEquals("SAIL dates " + ofTheLegsTime + " a", normalisedName("SAIL dates " + ofTheLegsTime + " a", BROWSER),
										"a word of the leg's time that is not its token"),
					() -> assertEquals("converters fixture", normalisedName("converters fixture", BROWSER)));
	}

	/**
	 * Returns the record's name once the run token is normalised.
	 *
	 * @param name the record's name; never {@code null}
	 * @param leg the leg; never {@code null}
	 * @return the normalised name; never {@code null}
	 */
	private static @Nonnull Object normalisedName(@Nonnull String name, @Nonnull Leg leg) {
		AuditRow row = with(browserRow("I", BROWSER_MILLIS), "", "name", name);
		return AuditNormaliser.normalise(List.of(row), leg, EnumSet.of(Normalisation.RUN_TOKEN)).get(0).nodes().get("").get("name");
	}

	/**
	 * A date-time of the leg's time becomes now, a minute either side included as a date-time keeps whole minutes; a
	 * date, a date-time long before, and a malformed one stay.
	 */
	@Test
	void timesOfTheLegBecomeNow() {
		assertAll(() -> assertEquals(AuditNormaliser.NOW, AuditNormaliser.now("2026-12-10T09:42:00.000Z", BROWSER)),
					() -> assertEquals(AuditNormaliser.NOW, AuditNormaliser.now(Instant.ofEpochMilli(BROWSER.startMillis() - 59_000L).toString(), BROWSER)),
					() -> assertEquals("2026-06-05T09:42:00.000Z", AuditNormaliser.now("2026-06-05T09:42:00.000Z", BROWSER)),
					() -> assertEquals("2026-06-05", AuditNormaliser.now("2026-06-05", BROWSER)),
					() -> assertEquals("2026-13-45T09:42:00.000Z", AuditNormaliser.now("2026-13-45T09:42:00.000Z", BROWSER)));
	}

	/**
	 * Normalising leaves the operation and document that align a row, and drops or replaces only what the table says.
	 */
	@Test
	void aNormalisedRowKeepsWhatIsCompared() {
		Operation operation = AuditNormaliser.normalise(List.of(engineRow("I", ENGINE_MILLIS)), ENGINE).get(0);
		Map<String, Object> columns = operation.columns();
		Map<String, Map<String, Object>> nodes = operation.nodes();
		Map<String, Object> top = nodes.get("");
		Map<String, Object> row = nodes.get("dateRows[0]");
		assertAll(() -> assertEquals("I kitchensink.ConvertersFixture", operation.key()),
					() -> assertEquals(Map.of(AuditNormaliser.USER_NAME, "admin",
											AuditNormaliser.AUDIT_BIZ_ID, AuditNormaliser.ID,
											AuditNormaliser.AUDIT_BIZ_KEY, "SAIL dates {run} a"),
										columns),
					() -> assertEquals("SAIL dates {run} a", top.get("name")),
					() -> assertEquals("2026-06-05", top.get("ddMmYyyy")),
					() -> assertEquals(AuditNormaliser.ID, row.get("bizId")),
					() -> assertEquals("SAIL dates {run} a", top.get("bizKey"), "the business key is kept, its run token normalised"));
	}
}
