package sail.parity;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static sail.parity.AuditFixtures.BROWSER;
import static sail.parity.AuditFixtures.BROWSER_MILLIS;
import static sail.parity.AuditFixtures.ENGINE;
import static sail.parity.AuditFixtures.ENGINE_MILLIS;
import static sail.parity.AuditFixtures.browserRow;
import static sail.parity.AuditFixtures.engineRow;
import static sail.parity.AuditFixtures.with;

import java.util.List;
import java.util.Map;
import java.util.TreeMap;

import org.junit.jupiter.api.Test;

import jakarta.annotation.Nonnull;
import sail.parity.AuditComparison.Difference;
import sail.parity.AuditComparison.Kind;
import sail.parity.AuditComparison.KnownDifference;
import sail.parity.AuditComparison.Report;

/**
 * Tests the parity comparison on real audit JSON: a field the engine leg saved otherwise is found and reported with
 * both values; a known difference accepts exactly the differences its pattern matches, with its kind and reason, and
 * one that matches none is reported as no longer met; any other difference is unexpected; a row one leg did not write
 * is reported without shifting the rows after it; and a bean one leg's detail does not have is reported.
 */
@SuppressWarnings("static-method") // tests are instance methods
class AuditComparisonTest {
	/** The difference of the inline row's first date, as the comparison reports it. */
	private static final String ROW_DATE = "browser #0 engine #0 I kitchensink.ConvertersFixture value dateRows[0].ddMmYyyy: browser \"2026-05-06\" engine \"2026-05-07\"";

	/**
	 * Compares the browser leg's record a with an engine leg's whose rows are given.
	 *
	 * @param engine the engine leg's rows; never {@code null}
	 * @param known the known differences; never {@code null}
	 * @return the report; never {@code null}
	 */
	private static @Nonnull Report compare(@Nonnull List<AuditRow> engine, @Nonnull List<KnownDifference> known) {
		return AuditComparison.compare(AuditNormaliser.normalise(List.of(browserRow("I", BROWSER_MILLIS), browserRow("U", BROWSER_MILLIS + 501L)), BROWSER),
										AuditNormaliser.normalise(engine, ENGINE),
										known);
	}

	/**
	 * A value the engine leg saved otherwise is a difference, reported with where it is and both values, and is
	 * unexpected when no known difference accepts it.
	 */
	@Test
	void aDifferentValueIsFoundAndReported() {
		Report report = compare(List.of(with(engineRow("I", ENGINE_MILLIS), "dateRows[0]", "ddMmYyyy", "2026-05-07"), engineRow("U", ENGINE_MILLIS + 230L)),
								List.of());
		List<Difference> differences = report.differences();
		String text = report.text();
		assertAll(() -> assertEquals(List.of(new Difference(ROW_DATE, null)), differences),
					() -> assertEquals(differences, report.unexpected()),
					() -> assertEquals(1, report.matched(), "the update matched"),
					() -> assertTrue(text.startsWith("Browser leg 2 audit rows, engine leg 2; 1 matched; 1 differences, 0 accepted, 1 unexpected"), text),
					() -> assertTrue(text.contains("UNEXPECTED " + ROW_DATE), text));
	}

	/**
	 * A known difference accepts the difference its pattern matches, which the report shows with its kind and reason;
	 * a difference it does not match stays unexpected; and a known difference that matches nothing is no longer met.
	 */
	@Test
	void aKnownDifferenceAcceptsOnlyWhatItsPatternMatches() {
		KnownDifference rowDates = new KnownDifference(Kind.EXECUTOR_GAP, "the inline row's dates", "value dateRows\\[0\\]\\.ddMmYyyy: ", 1);
		KnownDifference unmet = new KnownDifference(Kind.RENDERER, "a renderer's difference not met", "value plainDecimal2: ", 1);
		AuditRow changed = with(with(engineRow("I", ENGINE_MILLIS), "dateRows[0]", "ddMmYyyy", "2026-05-07"), "", "ddMmmYyyy", "2026-06-06");
		Report report = compare(List.of(changed, engineRow("U", ENGINE_MILLIS + 230L)), List.of(rowDates, unmet));
		List<Difference> differences = report.differences();
		List<Difference> unexpected = report.unexpected();
		String text = report.text();
		assertAll(() -> assertEquals(2, differences.size(), text),
					() -> assertSame(rowDates, differences.get(1).accepted(), text),
					() -> assertEquals(1, unexpected.size(), text),
					() -> assertTrue(unexpected.get(0).text().endsWith("value ddMmmYyyy: browser \"2026-06-05\" engine \"2026-06-06\""), text),
					() -> assertEquals(List.of(unmet), report.unmet()),
					() -> assertTrue(text.contains("accepted (executor gap: the inline row's dates) " + ROW_DATE), text),
					() -> assertTrue(text.contains("no longer met (renderer difference: a renderer's difference not met) /value plainDecimal2: / at most 1"), text));
	}

	/**
	 * A known difference accepts no more differences than it says, in the order of the rows: one more that its pattern
	 * matches is unexpected, so that a broad pattern cannot hide what the IT did not expect.
	 */
	@Test
	void aKnownDifferenceAcceptsNoMoreThanItsMost() {
		KnownDifference oneDate = new KnownDifference(Kind.EXECUTOR_GAP, "one of the inline row's dates", "value dateRows\\[0\\]\\.", 1);
		AuditRow changed = with(with(engineRow("I", ENGINE_MILLIS), "dateRows[0]", "ddMmYyyy", "2026-05-07"), "dateRows[0]", "ddMmmYyyy", "2026-05-08");
		Report report = compare(List.of(changed, engineRow("U", ENGINE_MILLIS + 230L)), List.of(oneDate));
		List<Difference> differences = report.differences();
		List<Difference> unexpected = report.unexpected();
		String text = report.text();
		assertAll(() -> assertEquals(2, differences.size(), text),
					() -> assertSame(oneDate, differences.get(0).accepted(), text),
					() -> assertEquals(List.of(differences.get(1)), unexpected, text),
					() -> assertEquals(List.of(), report.unmet(), text));
	}

	/**
	 * A known difference that would accept none is refused when it is made.
	 */
	@Test
	void aKnownDifferenceAcceptsAtLeastOne() {
		assertThrows(IllegalArgumentException.class, () -> new KnownDifference(Kind.ENGINE, "none", "x", 0));
	}

	/**
	 * A row only the browser leg wrote is reported as such, and the rows after it still align: one missing update does
	 * not make every later row differ.
	 */
	@Test
	void aMissingRowIsReportedWithoutShiftingTheRest() {
		AuditRow browserB = with(browserRow("I", BROWSER_MILLIS + 5_000L), "", "name", "SAIL dates mxhdbq6f b");
		AuditRow engineB = with(engineRow("I", ENGINE_MILLIS + 5_000L), "", "name", "SAIL dates " + AuditFixtures.ENGINE_TOKEN + " b");
		Report report = AuditComparison.compare(AuditNormaliser.normalise(List.of(browserRow("I", BROWSER_MILLIS), browserRow("U", BROWSER_MILLIS + 501L), browserB), BROWSER),
												AuditNormaliser.normalise(List.of(engineRow("I", ENGINE_MILLIS), engineB), ENGINE),
												List.of());
		List<Difference> differences = report.differences();
		String text = report.text();
		assertAll(() -> assertEquals(1, differences.size(), text),
					() -> assertTrue(text.contains("UNEXPECTED browser only: browser #1 U kitchensink.ConvertersFixture U kitchensink.ConvertersFixture \"SAIL dates mxhdbq6f a\" by admin\n"),
										text),
					() -> assertEquals(2, report.matched(), text));
	}

	/**
	 * A row only the engine leg wrote is reported as such.
	 */
	@Test
	void anExtraEngineRowIsReported() {
		Report report = compare(List.of(engineRow("I", ENGINE_MILLIS), engineRow("U", ENGINE_MILLIS + 230L), engineRow("U", ENGINE_MILLIS + 900L)), List.of());
		List<Difference> differences = report.differences();
		String text = report.text();
		assertAll(() -> assertEquals(1, differences.size(), text),
					() -> assertTrue(text.contains("UNEXPECTED engine only: engine #2 U kitchensink.ConvertersFixture U kitchensink.ConvertersFixture \"SAIL dates "
													+ AuditFixtures.ENGINE_TOKEN + " a\" by admin (acted by agent token parity (01a25f60))\n"), text));
	}

	/**
	 * A bean that only one leg's detail has is a difference of that bean, and the other beans still compare.
	 */
	@Test
	void aBeanOnlyOneLegSavedIsReported() {
		AuditRow browserWithout = browserRow("I", BROWSER_MILLIS);
		Map<String, Map<String, Object>> detail = new TreeMap<>(browserWithout.detail());
		detail.remove("dateRows[0]");
		AuditRow browser = new AuditRow(browserWithout.bizId(), BROWSER_MILLIS, "I", "kitchensink", "ConvertersFixture",
											browserWithout.auditBizId(), browserWithout.auditBizKey(), "admin", null, null, null, null, detail);
		Report report = AuditComparison.compare(AuditNormaliser.normalise(List.of(browser), BROWSER),
												AuditNormaliser.normalise(List.of(engineRow("I", ENGINE_MILLIS)), ENGINE),
												List.of());
		assertEquals(List.of(new Difference("browser #0 engine #0 I kitchensink.ConvertersFixture bean dateRows[0]: engine only", null)),
						report.differences(),
						report.text());
	}
}
