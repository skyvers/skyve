package sail.engine;

import static java.util.Map.entry;
import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeSet;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.skyve.metadata.sail.language.Automation.TestStrategy;
import org.skyve.sail.engine.EngineStepResult;
import org.skyve.sail.engine.EngineStepResult.Outcome;

import util.AbstractEngineSail;

/**
 * Layer 1 for the converters suite (plan_agent_mcp_2.md P14): runs each of the 12 member scripts of
 * {@code sail/kitchenSink/converters.suite.xml} through the agent engine on H2 and asserts what happens to every step.
 * The scripts' {@code dataEnter} and {@code testValue} pairs, and their list filters written as the cells show the
 * values, are a table of test vectors for every converter of kitchensink.ConvertersFixture.
 * <ul>
 * <li>Every step that does not pass is named in its script's table of known differences, by its interaction and
 * number, with why and the group of the difference, and its reason must match the pattern of that why.</li>
 * <li>A named step that passes, a step that does not pass and is not named, or a change in a script's count of each
 * outcome, fails the test.</li>
 * <li>A check (a {@code test*} step) that passes after a NOT_SUPPORTED step in its interaction may pass only because
 * that step did nothing, so it is not a pass for parity: each script's count of them is asserted too.</li>
 * </ul>
 * The scripts run under Verify, not their own Assert, so that every step runs and is reported: under Assert the first
 * known difference would end the script and hide every step after it.
 */
class ConvertersEngineH2Test extends AbstractEngineSail {
	/** The groups a known difference falls in, named in a failure's message. */
	private enum Group {
		/** The engine does differently what the browsers do, or cannot do it. */
		ENGINE_DIFFERENCE,
		/** The renderers differ, and the engine does as one of them does. */
		RENDERER_DIFFERENCE,
		/** The executor maps the step wrongly, or not yet. */
		EXECUTOR_GAP
	}

	/**
	 * Why a step does not pass: the group of the difference, in words, and the pattern its reason must contain, so a
	 * different failure at the same step is not taken for the named one.
	 *
	 * @param group the group of the difference
	 * @param text why, in words
	 * @param reason the pattern found in the step's reason
	 */
	private record Why(Group group, String text, Pattern reason) {
		/**
		 * @param group the group of the difference
		 * @param text why, in words
		 * @param regex the regular expression found in the step's reason
		 */
		Why(Group group, String text, String regex) {
			this(group, text, Pattern.compile(regex));
		}
	}

	/** Not equals on a date time or timestamp column shown as a date. */
	private static final Why NOT_ON_THE_DAY = new Why(Group.ENGINE_DIFFERENCE,
														"notEquals on a column filtered by the day is before it, after it or no value, "
															+ "an OR the tools' filter terms (all of which must match) cannot say",
														"^not yet supported: listGridFilter notEquals on \\[\\w+\\], a column filtered by the day$");
	/**
	 * A check of the rows a filter the engine cannot take would have left, at a step, with the rows it expects and finds.
	 *
	 * @param step the step's number in its interaction
	 * @param counted the regular expression of the rows the check expects and finds, after "expected "
	 * @return the why
	 */
	private static Why afterNotOnTheDay(int step, String counted) {
		return new Why(Group.ENGINE_DIFFERENCE,
						"checks the rows the notEquals filter before it leaves, which the engine cannot take",
						"step " + step + " <testGridRows [^>]*>: expected " + counted + "$");
	}

	/**
	 * A check of a list that has record c's stored negative in a Decimal2DollarsAndCentsAbsolute field, saved again
	 * without typing, at a step, with the rows it expects and finds.
	 *
	 * @param step the step's number in its interaction
	 * @param counted the regular expression of the rows the check expects and finds, after "expected "
	 * @return the why
	 */
	private static Why savedAsItsMagnitude(int step, String counted) {
		return new Why(Group.RENDERER_DIFFERENCE,
						"docs/sail.md \"Converters\", Decimal2DollarsAndCentsAbsolute: PrimeFaces saves a stored negative as its "
							+ "magnitude on any save of the form; SmartClient keeps it unless the field is focused, and the engine, "
							+ "which sets only what is typed, keeps it as SmartClient does, so record c is still -7.50",
						"step " + step + " <testGridRows [^>]*>: expected " + counted + "$");
	}
	/** A menu's list of a list model. */
	private static final Why A_MODEL_LIST = new Why(Group.ENGINE_DIFFERENCE,
													"engine gap: no tool reads a menu's list of a list model (the query tool reads a query or a "
														+ "document's default query; rows reads a list grid on a view)",
													"^not yet supported: testGridRows on a list of a model, which the query tool does not read$");
	/** The SmartClient scripts' switchMode, before their interactions. */
	private static final Why SWITCH_MODE = new Why(Group.EXECUTOR_GAP,
													"S7's switchMode is not yet supported, and a before procedure halts at a step that is not "
														+ "supported, so no interaction runs (gates/2c-converters/for-s7.md 1)",
													"^not yet supported: switchMode$");

	/** The PrimeFaces date times and timestamps shown as dates: the Vue list grid's filters. */
	private static final String PF_DATE_ONLY_FILTERS = "Date times and timestamps shown as dates: filter the Vue list grid by each column, as its cells show the values #";
	/** The PrimeFaces numbers: the Vue list grid's filters. */
	private static final String PF_NUMBER_FILTERS = "Numbers: filter the Vue list grid by each column, as its cells show the values #";
	/** The numbers' menu list of a list model. */
	private static final String MODEL_LIST = "Numbers: the menu's list of a list model, whose document has a default query #";

	/** A step's column. */
	private static final Pattern COLUMN = Pattern.compile(" column=\"(\\w+)\"");
	/** The groups of converters, a script each in each renderer. */
	private static final List<String> GROUPS = List.of("dates", "dateTimes", "timestamps", "dateOnly", "times", "numbers");

	/**
	 * A script's expected run: its known differences, its count of each outcome, and its checks that passed after a
	 * step that was not supported.
	 *
	 * @param named the steps that do not pass, by interaction and step number, and why
	 * @param counts the count of each outcome, in {@link Outcome} order
	 * @param vacuous the checks that passed after a NOT_SUPPORTED step in their interaction
	 */
	private record Expected(Map<String, Why> named, List<Integer> counts, int vacuous) {
		/**
		 * @param named the steps that do not pass, by interaction and step number, and why
		 * @param passed the PASSED count
		 * @param failed the FAILED count
		 * @param notSupported the NOT_SUPPORTED count
		 * @param notRun the NOT_RUN count
		 * @param vacuous the checks that passed after a NOT_SUPPORTED step in their interaction
		 */
		Expected(Map<String, Why> named, int passed, int failed, int notSupported, int notRun, int vacuous) {
			this(named,
					List.of(Integer.valueOf(passed), Integer.valueOf(failed), Integer.valueOf(notSupported), Integer.valueOf(notRun)),
					vacuous);
		}
	}

	/** Each PrimeFaces script's expected run, by its group of converters. */
	private static final Map<String, Expected> PF = Map.ofEntries(
			entry("dates", new Expected(Map.of(), 265, 0, 0, 0, 0)),
			entry("dateTimes", new Expected(Map.of(), 465, 0, 0, 0, 0)),
			entry("timestamps", new Expected(Map.of(), 465, 0, 0, 0, 0)),
			entry("dateOnly", new Expected(Map.ofEntries(entry(PF_DATE_ONLY_FILTERS + 41, NOT_ON_THE_DAY),
															entry(PF_DATE_ONLY_FILTERS + 42, afterNotOnTheDay(42, "2 to 2 rows but found 1")),
															entry(PF_DATE_ONLY_FILTERS + 43, afterNotOnTheDay(43, "1 to 1 rows containing 'SAIL dateOnly \\w+ b' but found 0")),
															entry(PF_DATE_ONLY_FILTERS + 44, afterNotOnTheDay(44, "1 to 1 rows containing 'SAIL dateOnly \\w+ c' but found 0"))),
											461, 3, 1, 0, 0)),
			entry("times", new Expected(Map.of(), 197, 0, 0, 0, 0)),
			entry("numbers", new Expected(Map.ofEntries(entry(PF_NUMBER_FILTERS + 138, savedAsItsMagnitude(138, "at most 0 rows but found 1")),
														entry(PF_NUMBER_FILTERS + 140, savedAsItsMagnitude(140, "at most 0 rows but found 1")),
														entry(PF_NUMBER_FILTERS + 142, savedAsItsMagnitude(142, "3 to 3 rows but found 2")),
														entry(PF_NUMBER_FILTERS + 144, savedAsItsMagnitude(144, "1 to 1 rows containing 'SAIL numbers \\w+ c negative' but found 0")),
														entry(PF_NUMBER_FILTERS + 147, savedAsItsMagnitude(147, "1 to 1 rows but found 0")),
														entry(PF_NUMBER_FILTERS + 148, savedAsItsMagnitude(148, "1 to 1 rows containing 'SAIL numbers \\w+ c negative' but found 0")),
														entry(MODEL_LIST + 2, A_MODEL_LIST),
														entry(MODEL_LIST + 4, A_MODEL_LIST)),
											1328, 6, 2, 0, 0)));

	/**
	 * Each SmartClient script's expected run: each signs in, then halts at its switchMode, until S7 maps it. Then the
	 * tables are regenerated (gates/2c-converters/for-s7.md 1 has them).
	 */
	private static final Expected HALTED_AT_SWITCH_MODE = new Expected(Map.of("Before Automation #2", SWITCH_MODE), 1, 0, 1, 0, 0);

	@BeforeEach
	void admin() {
		// the scripts sign in as admin, the bootstrap user the suites use
		user("admin", "admin");
		testStrategy(TestStrategy.Verify);
	}

	/**
	 * Counts the checks of a run that passed after a NOT_SUPPORTED step in their interaction, which may pass only
	 * because that step did nothing: until the end of the interaction, or for a column filter not supported, until the
	 * next filter of the same column or a clear, which leave the list as a browser's.
	 *
	 * @param run the run
	 * @return the count
	 */
	private static int vacuous(EngineRun run) {
		int result = 0;
		String noOpIn = null;
		String noOpColumn = null;
		for (EngineStepResult step : run.steps()) {
			String procedure = step.procedure();
			Outcome outcome = step.outcome();
			String opCode = step.opCode();
			Matcher column = COLUMN.matcher(step.step());
			String filtered = ("listGridFilter".equals(opCode) && column.find()) ? column.group(1) : null;
			if (outcome == Outcome.NOT_SUPPORTED) {
				noOpIn = procedure;
				noOpColumn = filtered;
			}
			else if (procedure.equals(noOpIn) && (noOpColumn != null) && (noOpColumn.equals(filtered) || "listGridClearFilter".equals(opCode))) {
				noOpIn = null;
			}
			else if ((outcome == Outcome.PASSED) && procedure.equals(noOpIn) && opCode.startsWith("test")) {
				result++;
			}
		}
		return result;
	}

	/**
	 * Returns the assertions of a script's run: every step that does not pass is named, with the cause its why claims;
	 * every named step does not pass; the counts and the vacuous checks are as expected.
	 *
	 * @param script the script's resource
	 * @param run the run
	 * @param expected the script's expected run
	 * @return the assertions
	 */
	private static List<Executable> assertNamed(String script, EngineRun run, Expected expected) {
		Map<String, Why> named = expected.named();
		List<String> unnamed = new ArrayList<>();
		List<String> wrongCause = new ArrayList<>();
		Set<String> stale = new TreeSet<>(named.keySet());
		for (EngineStepResult step : run.steps()) {
			Outcome outcome = step.outcome();
			if (outcome == Outcome.PASSED) {
				continue;
			}
			String key = step.procedure() + " #" + step.number();
			String reason = String.valueOf(step.reason());
			stale.remove(key);
			Why why = named.get(key);
			if (why == null) {
				unnamed.add(outcome + " " + key + ' ' + step.step() + " -- " + reason);
			}
			else if (! why.reason().matcher(reason).find()) {
				wrongCause.add(key + " is named " + why.group() + " \"" + why.text() + "\" but its reason is: " + reason);
			}
		}
		List<Integer> counts = new ArrayList<>();
		for (Outcome outcome : Outcome.values()) {
			counts.add(Integer.valueOf(run.steps(outcome).size()));
		}
		int vacuous = vacuous(run);
		return List.of(() -> assertTrue(unnamed.isEmpty(), script + ": steps that do not pass and are not named:\n" + String.join("\n", unnamed)),
						() -> assertTrue(wrongCause.isEmpty(), script + ": named steps that fail for another cause:\n" + String.join("\n", wrongCause)),
						() -> assertTrue(stale.isEmpty(), script + ": named steps that pass:\n" + String.join("\n", stale)),
						() -> assertEquals(expected.counts(), counts, () -> script + ": the count of each outcome:\n" + run.table()),
						() -> assertEquals(expected.vacuous(), vacuous, script + ": the checks that passed after a step that was not supported"));
	}

	/**
	 * A check that passes after a filter that was not supported in its interaction is counted, until the column is
	 * filtered again or the list's filters are cleared; a filter of another column does not end it, and another
	 * interaction does not count.
	 */
	@Test
	void aCheckAfterAFilterThatDidNothingIsCountedVacuous() {
		String login = "<login user=\"admin\" password=\"admin\" />";
		String list = "<navigateList module=\"kitchensink\" query=\"qConvertersDateOnly\" />";
		String notOnTheDay = "<listGridFilter column=\"ddMmYyyyDateTime\" operator=\"notEquals\" value=\"05/06/2026\" />";
		String check = "<testGridRows minRows=\"0\" maxRows=\"1000\" />";
		EngineRun run = engineString("vacuous",
										"<automation uxui=\"desktop\" userAgentType=\"desktop\" testStrategy=\"Verify\" xmlns=\"http://www.skyve.org/xml/sail\">" +
											"<interaction name=\"counted\"><method>" + login + list + notOnTheDay + check +
												"<listGridFilter column=\"name\" value=\"SAIL\" />" + check +
												"<listGridFilter column=\"ddMmYyyyDateTime\" operator=\"equals\" value=\"05/06/2026\" />" + check +
											"</method></interaction>" +
											"<interaction name=\"cleared\"><method>" + login + list + notOnTheDay + "<listGridClearFilter />" + check +
											"</method></interaction>" +
											"<interaction name=\"another\"><method>" + login + list + check + "</method></interaction>" +
										"</automation>");
		assertAll(() -> assertEquals(List.of(Integer.valueOf(14), Integer.valueOf(0), Integer.valueOf(2), Integer.valueOf(0)),
										List.of(Integer.valueOf(run.steps(Outcome.PASSED).size()), Integer.valueOf(run.steps(Outcome.FAILED).size()),
												Integer.valueOf(run.steps(Outcome.NOT_SUPPORTED).size()), Integer.valueOf(run.steps(Outcome.NOT_RUN).size())),
										run.table()),
					() -> assertEquals(2, vacuous(run), run.table()));
	}

	@Test
	void thePrimeFacesConvertersScriptsStepsPassOrAreNamed() {
		List<Executable> assertions = new ArrayList<>();
		for (String group : GROUPS) {
			String script = "sail/kitchenSink/pf/pf-converters-" + group + ".xml";
			assertions.addAll(assertNamed(script, engineResource(script), PF.get(group)));
		}
		assertAll(assertions);
	}

	@Test
	void theSmartClientConvertersScriptsStepsPassOrAreNamed() {
		List<Executable> assertions = new ArrayList<>();
		for (String group : GROUPS) {
			String script = "sail/kitchenSink/sc/sc-converters-" + group + ".xml";
			assertions.addAll(assertNamed(script, engineResource(script), HALTED_AT_SWITCH_MODE));
		}
		assertAll(assertions);
	}
}
