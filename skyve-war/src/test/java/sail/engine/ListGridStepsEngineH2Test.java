package sail.engine;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.time.LocalDate;
import java.time.LocalDateTime;
import java.time.Month;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.domain.types.DateOnly;
import org.skyve.domain.types.DateTime;
import org.skyve.metadata.sail.language.Automation.TestStrategy;
import org.skyve.persistence.Persistence;
import org.skyve.sail.engine.EngineStepResult;
import org.skyve.sail.engine.EngineStepResult.Outcome;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;

import modules.kitchensink.domain.KitchensinkDocument;
import modules.kitchensink.domain.ListAttributes;
import modules.kitchensink.domain.ListAttributes.ConstantEnum;
import modules.kitchensink.domain.LookupDescription;
import util.AbstractEngineSail;

/**
 * Tests the list grid steps through the agent engine on H2 (plan_agent_mcp_2.md item 15, the list rows of R5.2): each
 * filter operator, sort and clear, through the query tool on a list view and the rows tool on a list grid of an edit
 * view, applied to every later read of the list (testGridRows, listGridZoom, listGridSelect, captureCell), and each
 * step's failure as a browser's step gives it. The list is the Kitchen Sink's qListGridFixtureVueAttributes over three
 * List Attributes rows, a, b and c, with the values a browser shows:
 * <table>
 * <caption>The rows</caption>
 * <tr><th>text</th><th>date</th><th>dateTimeAsDate</th><th>constantEnum</th><th>variantDomain</th></tr>
 * <tr><td>SAIL a</td><td>01-Jan-2020</td><td>01/01/2020 (10:00)</td><td>One (1)!</td><td>One (1)!</td></tr>
 * <tr><td>SAIL b</td><td>15-Jun-2021</td><td>06/15/2021 (12:30)</td><td>Two (2)!</td><td>Two (2)!</td></tr>
 * <tr><td>SAIL c</td><td>31-Dec-2022</td><td>12/31/2022 (18:45)</td><td>Three (3)!</td><td>(none)</td></tr>
 * </table>
 */
class ListGridStepsEngineH2Test extends AbstractEngineSail {
	/** The step that signs in. */
	private static final String LOGIN = "<login user=\"admin\" password=\"admin\" />";
	/** The step that opens the list as a list view. */
	private static final String LIST_VIEW = "<navigateList module=\"kitchensink\" query=\"qListGridFixtureVueAttributes\" />";
	/** The step that opens the edit view whose list grid lists it. */
	private static final String EDIT_VIEW = "<navigateEdit module=\"kitchensink\" document=\"ListGridFixture\" />";
	/** The attributes that name the list grid on the edit view. */
	private static final String GRID = "module=\"kitchensink\" query=\"qListGridFixtureVueAttributes\" ";

	@BeforeEach
	void rows() {
		user("admin", "admin");
		testStrategy(TestStrategy.Verify);
		Persistence p = CORE.getPersistence();
		p.save(row("SAIL a", LocalDateTime.of(2020, Month.JANUARY, 1, 10, 0), ConstantEnum.one1, "one"));
		p.save(row("SAIL b", LocalDateTime.of(2021, Month.JUNE, 15, 12, 30), ConstantEnum.two2, "two"));
		p.save(row("SAIL c", LocalDateTime.of(2022, Month.DECEMBER, 31, 18, 45), ConstantEnum.three3, null));
		p.commit(false);
		p.evictAllCached();
		p.begin();
	}

	/**
	 * Builds a List Attributes row, unsaved.
	 *
	 * @param text its text
	 * @param when its date time, shown as a date by dateTimeAsDate, and its date
	 * @param constantEnum its enumeration value
	 * @param variantDomain its variant domain code, or {@code null}
	 * @return the row
	 */
	private static ListAttributes row(String text, LocalDateTime when, ConstantEnum constantEnum, String variantDomain) {
		ListAttributes result = new DataBuilder().fixture(FixtureType.crud).build(KitchensinkDocument.LIST_ATTRIBUTES);
		result.setText(text);
		result.setDate(new DateOnly(LocalDate.from(when)));
		result.setDateTime(new DateTime(when));
		result.setDateTimeAsDate(new DateTime(when));
		result.setConstantEnum(constantEnum);
		result.setVariantDomain(variantDomain);
		result.setBizDataGroupId(null);
		return result;
	}

	/**
	 * Builds an automation of one interaction.
	 *
	 * @param steps the steps
	 * @return the automation's XML
	 */
	private static String automation(String... steps) {
		return "<automation uxui=\"desktop\" userAgentType=\"desktop\" testStrategy=\"Verify\" xmlns=\"http://www.skyve.org/xml/sail\">" +
				"<interaction name=\"Test\"><method>" + String.join("", steps) + "</method></interaction></automation>";
	}

	/**
	 * Builds an automation of an interaction for each step list, so a step that ends its interaction does not end the
	 * others.
	 *
	 * @param each each interaction's steps
	 * @return the automation's XML
	 */
	private static String interactions(String... each) {
		StringBuilder result = new StringBuilder("<automation uxui=\"desktop\" userAgentType=\"desktop\" testStrategy=\"Verify\" xmlns=\"http://www.skyve.org/xml/sail\">");
		for (int i = 0; i < each.length; i++) {
			result.append("<interaction name=\"Test ").append(i).append("\"><method>").append(each[i]).append("</method></interaction>");
		}
		return result.append("</automation>").toString();
	}

	/**
	 * Builds a filter step.
	 *
	 * @param grid the attributes that name a list grid on an edit view, or empty for the list view's list
	 * @param column the column
	 * @param operator the operator, or {@code null} for the default (contains)
	 * @param value the value, or {@code null} to clear the column's filter
	 * @return the step
	 */
	private static String filter(String grid, String column, String operator, String value) {
		return "<listGridFilter " + grid + "column=\"" + column + '"' +
				((operator == null) ? "" : " operator=\"" + operator + '"') +
				((value == null) ? "" : " value=\"" + value + '"') + " />";
	}

	/**
	 * Builds a check of how many rows a list has, and how many of them contain some text.
	 *
	 * @param grid the attributes that name a list grid on an edit view, or empty for the list view's list
	 * @param rows the rows the list has
	 * @param containing the text of the one row it must have, or {@code null} for no such check
	 * @return the steps
	 */
	private static String rows(String grid, int rows, String containing) {
		String result = "<testGridRows " + grid + "minRows=\"" + rows + "\" maxRows=\"" + rows + "\" />";
		return (containing == null) ? result : result + "<testGridRows " + grid + "rowContaining=\"" + containing + "\" minRows=\"1\" maxRows=\"1\" />";
	}

	/**
	 * Returns the steps of a run that did not pass, by interaction and number, with their outcome and reason.
	 *
	 * @param run the run
	 * @return the steps, in order
	 */
	private static Map<String, String> notPassed(EngineRun run) {
		Map<String, String> result = new LinkedHashMap<>();
		for (EngineStepResult step : run.steps()) {
			Outcome outcome = step.outcome();
			if (outcome != Outcome.PASSED) {
				result.put(step.procedure() + " #" + step.number(), outcome + " " + step.reason());
			}
		}
		return result;
	}

	/**
	 * Asserts that every step of a run passed.
	 *
	 * @param run the run
	 */
	private static void assertPassed(EngineRun run) {
		assertAll(() -> assertEquals(Map.of(), notPassed(run), run.table()),
					() -> assertNull(run.failure(), run.table()));
	}

	/**
	 * Each operator filters the list view's list through the query tool, with the value as the column shows it; a new
	 * filter on a column replaces its old one, and the filters of different columns must all match.
	 */
	@Test
	void eachOperatorFiltersAListViewsList() {
		assertPassed(engineString("operators", automation(LOGIN, LIST_VIEW,
																rows("", 3, null),
																filter("", "text", null, "AIL b"), rows("", 1, "SAIL b"),
																filter("", "text", "equals", "SAIL b"), rows("", 1, "SAIL b"),
																filter("", "text", "notEquals", "SAIL b"), rows("", 2, "SAIL a"),
																filter("", "text", "startsWith", "AIL"), rows("", 0, null),
																filter("", "text", "startsWith", "SAIL c"), rows("", 1, "SAIL c"),
																filter("", "text", null, null), rows("", 3, null),
																filter("", "date", "lessThan", "15-Jun-2021"), rows("", 1, "SAIL a"),
																filter("", "date", "greaterThan", "15-Jun-2021"), rows("", 1, "SAIL c"),
																filter("", "date", "equals", "15-Jun-2021"), rows("", 1, "SAIL b"),
																filter("", "date", "notEquals", "15-Jun-2021"), rows("", 2, "SAIL c"),
																filter("", "text", "notEquals", "SAIL a"), rows("", 1, "SAIL c"),
																filter("", "date", null, null), rows("", 2, "SAIL b"),
																filter("", "text", null, null), rows("", 3, null))));
	}

	/**
	 * Each operator filters a list grid on an edit view through the rows tool.
	 */
	@Test
	void eachOperatorFiltersAListGridOnAnEditView() {
		assertPassed(engineString("operators", automation(LOGIN, EDIT_VIEW,
																rows(GRID, 3, null),
																filter(GRID, "text", null, "AIL b"), rows(GRID, 1, "SAIL b"),
																filter(GRID, "text", "equals", "SAIL b"), rows(GRID, 1, "SAIL b"),
																filter(GRID, "text", "notEquals", "SAIL b"), rows(GRID, 2, "SAIL a"),
																filter(GRID, "text", "startsWith", "AIL"), rows(GRID, 0, null),
																filter(GRID, "text", "startsWith", "SAIL c"), rows(GRID, 1, "SAIL c"),
																filter(GRID, "text", null, null), rows(GRID, 3, null),
																filter(GRID, "date", "lessThan", "15-Jun-2021"), rows(GRID, 1, "SAIL a"),
																filter(GRID, "date", "greaterThan", "15-Jun-2021"), rows(GRID, 1, "SAIL c"),
																filter(GRID, "date", "equals", "15-Jun-2021"), rows(GRID, 1, "SAIL b"),
																filter(GRID, "date", "notEquals", "15-Jun-2021"), rows(GRID, 2, "SAIL c"),
																"<listGridClearFilter " + GRID + "/>", rows(GRID, 3, null),
																filter(GRID, "dateTimeAsDate", "notEquals", "06/15/2021"), rows(GRID, 2, "SAIL a"),
																"<listGridClearFilter " + GRID + "/>", rows(GRID, 3, null))));
	}

	/**
	 * A date time shown as a date is filtered by the day it shows, not equals leaving out that day; an option by its
	 * label or its code; a variant domain by its values' descriptions, where not contains also lists the row with no
	 * value.
	 */
	@Test
	void daysOptionsAndVariantDomainsAreFilteredAsTheBrowsersFilterThem() {
		assertPassed(engineString("columns", automation(LOGIN, LIST_VIEW,
																filter("", "dateTimeAsDate", "equals", "06/15/2021"), rows("", 1, "SAIL b"),
																filter("", "dateTimeAsDate", "lessThan", "06/15/2021"), rows("", 1, "SAIL a"),
																filter("", "dateTimeAsDate", "greaterThan", "06/15/2021"), rows("", 1, "SAIL c"),
																filter("", "dateTimeAsDate", "notEquals", "06/15/2021"), rows("", 2, "SAIL a"),
																rows("", 2, "SAIL c"),
																filter("", "dateTimeAsDate", null, null), rows("", 3, null),
																filter("", "constantEnum", "equals", "Two (2)!"), rows("", 1, "SAIL b"),
																filter("", "constantEnum", "equals", "three"), rows("", 1, "SAIL c"),
																filter("", "constantEnum", "notEquals", "One (1)!"), rows("", 2, "SAIL b"),
																filter("", "constantEnum", null, null),
																filter("", "variantDomain", null, "wo (2)"), rows("", 1, "SAIL b"),
																filter("", "variantDomain", null, ")!"), rows("", 2, "SAIL a"),
																filter("", "variantDomain", "notEquals", "TWO"), rows("", 2, "SAIL c"),
																filter("", "variantDomain", null, "zzz"), rows("", 0, null),
																filter("", "variantDomain", "notEquals", "zzz"), rows("", 3, null))));
	}

	/**
	 * A sort and a filter apply to every later read of the list: the row a zoom opens, a cell kept, a row selected,
	 * and the rows counted; a clear leaves the sort.
	 */
	@Test
	void aFilterAndASortApplyToEveryLaterReadOfAListView() {
		assertPassed(engineString("later reads", automation(LOGIN, LIST_VIEW,
																"<listGridSort column=\"text\" descending=\"true\" />",
																"<listGridZoom row=\"0\" />", "<testValue binding=\"text\" value=\"SAIL c\" />", "<cancel />",
																"<captureCell row=\"0\" column=\"text\" variable=\"top\" />",
																filter("", "text", "equals", "{var:top}"), rows("", 1, "SAIL c"),
																"<listGridSelect rowContaining=\"SAIL c\" />",
																"<listGridSort column=\"text\" />",
																filter("", "text", "notEquals", "SAIL a"),
																"<listGridZoom row=\"0\" />", "<testValue binding=\"text\" value=\"SAIL b\" />", "<cancel />",
																"<captureCell row=\"1\" column=\"date\" variable=\"second\" />",
																filter("", "date", "equals", "{var:second}"), rows("", 1, "SAIL c"),
																"<listGridClearFilter />", rows("", 3, null),
																"<listGridSort column=\"text\" descending=\"true\" />",
																"<listGridZoom rowContaining=\"SAIL\" />", "<testValue binding=\"text\" value=\"SAIL c\" />", "<cancel />")));
	}

	/**
	 * A sort and a filter of a list grid on an edit view apply to its later reads through the rows tool.
	 */
	@Test
	void aFilterAndASortApplyToEveryLaterReadOfAListGridOnAnEditView() {
		assertPassed(engineString("later reads", automation(LOGIN, EDIT_VIEW,
																filter(GRID, "text", "notEquals", "SAIL b"), rows(GRID, 2, null),
																"<listGridSort " + GRID + "column=\"text\" descending=\"true\" />",
																"<captureCell " + GRID + "row=\"0\" column=\"text\" variable=\"top\" />",
																filter(GRID, "text", "equals", "{var:top}"), rows(GRID, 1, "SAIL c"),
																"<listGridSelect " + GRID + "row=\"0\" />",
																"<listGridClearFilter " + GRID + "/>", rows(GRID, 3, null),
																"<listGridZoom " + GRID + "row=\"1\" />", "<testValue binding=\"text\" value=\"SAIL b\" />")));
	}

	/**
	 * Refresh, and clear selection on a list view, read the list again and change nothing; clear selection on a list
	 * grid of an edit view deselects through the select tool, as SmartClient's Deselect does: the grid's selected id
	 * binding is cleared, and a grid with neither a selected id binding nor a selected handler changes nothing.
	 */
	@Test
	void listGridToolsReadTheListOrDeselect() {
		LookupDescription lookup = LookupDescription.newInstance();
		lookup.setDescription("SAIL deselected");
		Persistence p = CORE.getPersistence();
		p.save(lookup);
		p.commit(false);
		p.begin();
		String vue = "module=\"kitchensink\" query=\"qListGridFixtureVue\" ";
		assertPassed(engineString("tools", interactions(LOGIN + LIST_VIEW + filter("", "text", "equals", "SAIL b") +
																"<listGridTool tool=\"refresh\" />" + "<listGridTool tool=\"clearSelection\" />" + rows("", 1, null),
														LOGIN + EDIT_VIEW + "<listGridTool " + GRID + "tool=\"refresh\" />" +
																"<listGridTool " + GRID + "tool=\"clearSelection\" />" +
																"<listGridSelect " + vue + "rowContaining=\"SAIL deselected\" />" +
																// a capture of an empty field fails: the select set it
																"<captureValue binding=\"selectedVueId\" variable=\"selected\" />" +
																"<listGridTool " + vue + "tool=\"clearSelection\" />" +
																"<testValue binding=\"selectedVueId\" value=\"\" />")));
	}

	/**
	 * Each list step fails as a browser's step does: a column the list does not have, a value the column cannot read,
	 * an operator a variant domain or a column filtered by the day does not take, a row the filtered list does not have,
	 * a cell that shows nothing or that a capture's pattern does not match, and a filter, clear or tool on a list the
	 * view does not show.
	 */
	@Test
	void eachListStepFailsAsABrowsersStepDoes() {
		EngineRun run = engineString("failures", interactions(LOGIN + LIST_VIEW + filter("", "memo", null, "x"),
																LOGIN + LIST_VIEW + "<listGridSort column=\"memo\" />",
																LOGIN + LIST_VIEW + filter("", "date", "equals", "5 June"),
																LOGIN + LIST_VIEW + filter("", "constantEnum", "equals", "Four"),
																LOGIN + LIST_VIEW + filter("", "variantDomain", "startsWith", "One"),
																LOGIN + LIST_VIEW + "<captureCell row=\"0\" column=\"memo\" variable=\"x\" />",
																LOGIN + LIST_VIEW + filter("", "text", "equals", "SAIL b") + "<listGridSelect rowContaining=\"SAIL a\" />",
																LOGIN + EDIT_VIEW + filter(GRID, "text", "equals", "SAIL b") + "<listGridZoom " + GRID + "row=\"1\" />",
																LOGIN + EDIT_VIEW + "<listGridFilter column=\"text\" value=\"x\" />",
																LOGIN + LIST_VIEW + "<captureCell row=\"2\" column=\"variantDomain\" variable=\"x\" />",
																LOGIN + LIST_VIEW + "<captureCell row=\"0\" column=\"text\" pattern=\"^Nope(.*)\" variable=\"x\" />",
																LOGIN + LIST_VIEW + filter("", "dateTimeAsDate", null, "06/15/2021"),
																LOGIN + LIST_VIEW + filter("", "dateTimeAsDate", "startsWith", "06/15/2021"),
																LOGIN + EDIT_VIEW + "<listGridClearFilter />",
																LOGIN + EDIT_VIEW + "<listGridTool tool=\"refresh\" />"));
		Map<String, String> failed = notPassed(run);
		List<String> expected = List.of("Test 0 #3", "Test 1 #3", "Test 2 #3", "Test 3 #3", "Test 4 #3", "Test 5 #3", "Test 6 #4", "Test 7 #4", "Test 8 #3", "Test 9 #3", "Test 10 #3",
										"Test 11 #3", "Test 12 #3", "Test 13 #3", "Test 14 #3");
		List<String> reasons = new ArrayList<>();
		for (String key : expected) {
			reasons.add(String.valueOf(failed.get(key)));
		}
		assertAll(() -> assertEquals(expected, List.copyOf(failed.keySet()), run.table()),
					() -> assertTrue(reasons.get(0).startsWith("FAILED IllegalStateException: The engine refused: badRequest: "), reasons.get(0)),
					() -> assertTrue(reasons.get(1).startsWith("FAILED IllegalStateException: The engine refused: badRequest: "), reasons.get(1)),
					() -> assertTrue(reasons.get(2).startsWith("FAILED IllegalArgumentException: '5 June' is not a date for [date]: "), reasons.get(2)),
					() -> assertTrue(reasons.get(3).startsWith("FAILED IllegalArgumentException: 'Four' names no option of column [constantEnum]"), reasons.get(3)),
					() -> assertEquals("FAILED IllegalArgumentException: [variantDomain] is a variant domain, filtered by contains or notEquals on its descriptions, not startsWith",
										reasons.get(4)),
					() -> assertEquals("FAILED IllegalStateException: The list has no column [memo] to keep in {var:x}", reasons.get(5)),
					() -> assertEquals("FAILED IllegalStateException: The list has no row containing 'SAIL a'", reasons.get(6)),
					() -> assertEquals("FAILED IllegalStateException: The list has no row 1", reasons.get(7)),
					() -> assertTrue(reasons.get(8).startsWith("FAILED IllegalStateException: The view shows no list grid"), reasons.get(8)),
					() -> assertEquals("FAILED IllegalStateException: Column [variantDomain] of the row 2 shows no value to keep in {var:x}", reasons.get(9)),
					() -> assertEquals("FAILED IllegalStateException: Column [text] of the row 0 shows 'SAIL a', which the pattern ^Nope(.*) does not match", reasons.get(10)),
					() -> assertEquals("FAILED IllegalArgumentException: [dateTimeAsDate] is filtered by the day it shows, by equals, lessThan, greaterThan or notEquals, not contains",
										reasons.get(11)),
					() -> assertEquals("FAILED IllegalArgumentException: [dateTimeAsDate] is filtered by the day it shows, by equals, lessThan, greaterThan or notEquals, not startsWith",
										reasons.get(12)),
					() -> assertTrue(reasons.get(13).startsWith("FAILED IllegalStateException: The view shows no list grid"), reasons.get(13)),
					() -> assertTrue(reasons.get(14).startsWith("FAILED IllegalStateException: The view shows no list grid"), reasons.get(14)));
	}

	/**
	 * A filter that would give the list more terms than the query and rows tools take (20) is not supported, and the
	 * list keeps its filters: ten days (two terms each) are taken, an eleventh column is not, and once a day is cleared
	 * it is.
	 */
	@Test
	void aFilterOverTheToolsTermLimitIsNotSupported() {
		String dates = "module=\"kitchensink\" query=\"qConvertersDateOnly\" ";
		StringBuilder steps = new StringBuilder(LOGIN).append("<navigateList ").append(dates).append("/>");
		for (String format : List.of("ddMmYyyy", "ddMmmYyyy", "mmDdYyyy", "mmmDdYyyy", "yyyyMmDd")) {
			// a day far from any record's, so the days filter out every row
			String day = switch (format) {
				case "ddMmYyyy" -> "01/02/1990";
				case "ddMmmYyyy" -> "01-Feb-1990";
				case "mmDdYyyy" -> "02/01/1990";
				case "mmmDdYyyy" -> "Feb-01-1990";
				default -> "1990/02/01";
			};
			steps.append(filter(dates, format + "DateTime", "equals", day)).append(filter(dates, format + "Timestamp", "equals", day));
		}
		steps.append(filter(dates, "name", null, "SAIL"))
				.append(rows(dates, 0, null))
				.append(filter(dates, "ddMmYyyyDateTime", null, null))
				.append(filter(dates, "name", null, "SAIL"))
				.append(rows(dates, 0, null));
		EngineRun run = engineString("terms", automation(steps.toString()));
		// the check after the filter that did nothing is vacuous; the filter of the same column after the clear puts it back
		assertEquals(Map.of("Test #13", "NOT_SUPPORTED not yet supported: listGridFilter on [name] would filter the list by 21 terms, and the query and rows tools take at most 20",
							"Test #14", "VACUOUS step 13 did nothing"),
						notPassed(run), run.table());
	}
}
