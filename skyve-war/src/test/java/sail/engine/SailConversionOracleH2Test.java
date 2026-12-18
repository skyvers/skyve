package sail.engine;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.IOException;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Base64;
import java.util.Deque;
import java.util.EnumMap;
import java.util.HashMap;
import java.util.HashSet;
import java.util.Iterator;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.TreeSet;
import java.util.regex.Pattern;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.skyve.CORE;
import org.skyve.domain.Bean;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.metadata.repository.task.TaskProblem;
import org.skyve.impl.metadata.repository.task.TaskStore;
import org.skyve.impl.metadata.repository.task.TaskValidator;
import org.skyve.impl.sail.execution.RunState;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.impl.web.service.agent.AgentContent;
import org.skyve.impl.web.service.agent.AgentToolNames;
import org.skyve.impl.web.service.agent.draft.DraftCall;
import org.skyve.impl.web.service.agent.draft.DraftDecision;
import org.skyve.impl.web.service.agent.draft.DraftStep;
import org.skyve.impl.web.service.agent.draft.DraftUnresolved;
import org.skyve.impl.web.service.agent.draft.TaskDraft;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.sail.language.Automation;
import org.skyve.metadata.sail.language.Automation.TestStrategy;
import org.skyve.metadata.sail.language.Interaction;
import org.skyve.metadata.sail.language.Procedure;
import org.skyve.metadata.sail.language.Scenario;
import org.skyve.metadata.sail.language.Step;
import org.skyve.metadata.sail.language.Suite;
import org.skyve.metadata.sail.language.SuiteMember;
import org.skyve.sail.engine.EngineStepResult;
import org.skyve.sail.engine.SailConversion;
import org.skyve.sail.engine.SailEngineExecutor;
import org.skyve.sail.engine.SailStepReport;
import org.skyve.sail.engine.SailTaskConverter;
import org.skyve.util.JSON;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import util.AbstractEngineSail;

/**
 * The SAIL converter's oracle (plan_agent_mcp_3.md, the 3c checklist item 4; "Name every difference"): every member of
 * the kitchen-sink and converters suites is converted ({@link SailTaskConverter}) and run through the engine executor on
 * H2 with an endpoint that records every call ({@link RecordingEndpoint}), and the converter's calls for each step it
 * converts equal the calls the executor made for it where the executor's step passed: the same tools with the same
 * arguments, a conversation label standing for the same engine conversation throughout, and each
 * {@code DraftCall.answerOf(n)} a value an earlier executor call {@code n} answered, and a call that stays in its frame
 * naming the module and document the executor's observation of the frame names. Every other difference is one of
 * {@link Difference}'s, and every step the converter refuses where the executor's step passed one of {@link Refusal}'s,
 * each with its reason, and each is met; each suite's counts meet the floors kept here. The claims are split so that
 * each fails on its own: every step reported in script order; every step that cannot cross an unresolved step; the
 * calls equal; the steps that carry nothing only read; no call holding a bizId the run saw; every named difference and
 * refusal met; every refusal named; the floors met.
 */
class SailConversionOracleH2Test extends AbstractEngineSail {
	/** The kitchen-sink suite. */
	private static final String KITCHEN_SINK = "sail/kitchenSink/kitchensink.suite.xml";
	/** The converters suite. */
	private static final String CONVERTERS = "sail/kitchenSink/converters.suite.xml";
	/** The run's variables, as the suites' integration tests give them. */
	private static final Map<String, String> VARIABLES = Map.of("password", "admin");
	/** The tools that change nothing. */
	private static final Set<String> READS = Set.of(AgentToolNames.DESCRIBE_SYSTEM,
													AgentToolNames.OBSERVE,
													AgentToolNames.GET,
													AgentToolNames.ROWS,
													AgentToolNames.QUERY,
													AgentToolNames.FIND);
	/** Signs in as admin. */
	private static final String LOGIN = "<login user=\"admin\" password=\"admin\" />";

	/** The tools whose answer a draft can name with {@code DraftCall.answerOf(n)}: a record, a row or a value. */
	private static final Set<String> ANSWERING = Set.of(AgentToolNames.FIND,
														AgentToolNames.QUERY,
														AgentToolNames.ADD,
														AgentToolNames.ROWS,
														AgentToolNames.GET);
	/** The tools whose answer is rows, one of which an answer names by its bizId. */
	private static final Set<String> ROW_ANSWERING = Set.of(AgentToolNames.FIND, AgentToolNames.QUERY, AgentToolNames.ROWS);
	/**
	 * The tools whose answer is the observation of a frame other than the one the call was made in: those that enter a
	 * frame (the call names the parent) and those that leave one (the call names the frame left).
	 */
	private static final Set<String> FRAME_CHANGING = Set.of(AgentToolNames.ZOOM_IN,
																AgentToolNames.ADD,
																AgentToolNames.OK,
																AgentToolNames.CANCEL,
																AgentToolNames.DELETE,
																AgentToolNames.ZOOM_OUT,
																AgentToolNames.REMOVE);
	/** The logger. */
	private static final Logger LOGGER = LoggerFactory.getLogger(SailConversionOracleH2Test.class);

	/** Each member's run, by suite and member, run once for the class's tests. */
	private static final Map<String, Ran> RUNS = new HashMap<>();

	/**
	 * The named differences between the converter's calls and the executor's, each with why. The converter writes the
	 * calls a task makes; the executor drives the engine as a person would, and reads what a person would see.
	 */
	enum Difference {
		/** The executor confirms or answers as the person who stands in for the run. */
		PERSON_STANDS_IN("the executor confirms a held call or answers a question as the person standing in; a task's confirm policy does that");

		/** Why. */
		private final @Nonnull String why;

		/**
		 * @param why why
		 */
		Difference(@Nonnull String why) {
			this.why = why;
		}

		@Override
		public String toString() {
			return name() + " (" + why + ")";
		}
	}

	/**
	 * The named refusals of steps the executor passed: a step the converter says cannot cross where the executor's step
	 * passed is a difference too, so each is named here by a pattern its reason starts with, with why a task does not
	 * make the step. A refusal no name covers fails, so the converter cannot start refusing more without saying so.
	 */
	enum Refusal {
		/** A row by its position. */
		ROW_BY_POSITION("row \\d+ of .+: a row by position is known only to a run$",
						"a task finds a row by what it shows; which row is at a position is the run's order of its data"),
		/** A step in a view a step that cannot cross opened. */
		VIEW_NOT_FOLLOWED("the view is one the converter cannot follow: ",
							"the step is in a view that a step that cannot cross opened, whose refusal covers it"),
		/** A list grid on an edit view. */
		LIST_GRID_ON_AN_EDIT_VIEW("(a list grid's (zoom|row selection)|clearing a list grid's selection) on an edit view: ",
									"an edit view's list grid is a query whose name and rows only a run's observation gives"),
		/** A declined confirmation. */
		CONFIRM_DECLINED("confirm=\"false\": ",
							"a declined confirmation is a click a task does not make; its confirm policy says whether it goes on"),
		/** A read the task language has no statement for. */
		NO_STATEMENT_READS("no statement reads a (grid's cell|view's title)",
							"the task language has no statement that reads a grid's cell or a view's title"),
		/** A path expected to fail. */
		EXPECTED_TO_FAIL("(expected to fail: |testFailure marks a path expected to fail)",
							"a script's failing path checks that the app refuses; a task is a path that succeeds"),
		/** A variant domain's options. */
		VARIANT_DOMAIN("\\[\\w+\\]'s options come from a variant domain",
						"a variant domain's options depend on the record a run has"),
		/** A fixture's generated values. */
		TEST_DATA_ENTER("testDataEnter types ",
						"a fixture's generated values are test data, not a task's values"),
		/** A capture of what a widget shows, or part of it. */
		CAPTURE_NOT_A_VALUE("a capture (of what a combo shows|with a pattern)",
							"a task keeps a value it reads, not what a widget shows or a part of it"),
		/** A variable a step that cannot cross keeps. */
		KEPT_BY_A_REFUSED_STEP("\\{var:\\w+\\} is kept by ",
								"a variable that a step that cannot cross keeps has no answer to name"),
		/** A membership's members. */
		MEMBERSHIP("a membership's members are bizIds",
					"a membership's members are bizIds only a run's observation offers, and a draft holds no bizId (P18)"),
		/** A token typed through a converter. */
		TOKEN_THROUGH_A_CONVERTER("(the list's filter cannot be typed without running: )?a (filter )?value with a token typed through ",
									"a token's value is known only to a run, and a converter or type makes it the value set");

		/** The pattern the reason starts with. */
		private final @Nonnull Pattern words;
		/** Why. */
		private final @Nonnull String why;

		/**
		 * @param words the pattern the reason starts with
		 * @param why why
		 */
		Refusal(@Nonnull String words, @Nonnull String why) {
			this.words = Pattern.compile(words);
			this.why = why;
		}

		/**
		 * Returns the refusal a reason is.
		 *
		 * @param reason the reason
		 * @return the refusal, or {@code null} if no name covers it
		 */
		static @Nullable Refusal of(@Nonnull String reason) {
			for (Refusal refusal : values()) {
				if (refusal.words.matcher(reason).lookingAt()) {
					return refusal;
				}
			}
			return null;
		}

		@Override
		public String toString() {
			return name() + " (" + why + ")";
		}
	}

	/**
	 * The named gaps of the task draft builder: a step the converter converts that the builder cannot carry, and so
	 * writes as an {@code <unresolved>} element of its own, named by a pattern its reason starts with and the shape of
	 * the call it leaves, with why and the most steps of both suites it may leave. A gap no name covers fails, and so
	 * do a name no draft meets and a gap past its ceiling. A list's row found by its text with no filter was such a gap
	 * (64 opens) until the builder found it by its document's business key (decision 185); no step of either suite is
	 * left so, so its name is gone, and any that were would fail as unnamed.
	 */
	enum DraftGap {
		/** A grid's row, found by its text, of a record the part did not make: a zoomIn of a row a rows read answered. */
		GRID_ROW_NOT_ADDED("A row the task did not add",
							"a task finds a grid's rows by looping over them with forEach or adding them; the row a rows read found by its " +
								"text is the person's to write",
							4) {
			@Override
			boolean shapes(@Nonnull DraftCall call, @Nonnull Map<Integer, DraftCall> calls) {
				Integer answeredBy = DraftCall.answeredBy(call.arguments().get(AgentToolNames.ROW_KEY));
				DraftCall rows = (answeredBy == null) ? null : calls.get(answeredBy);
				return AgentToolNames.ZOOM_IN.equals(call.tool()) && (rows != null) && AgentToolNames.ROWS.equals(rows.tool());
			}
		},
		/** The zoomed row removed from inside its zoom. */
		ZOOMED_ROW_REMOVED("The remove of the zoomed row from inside its zoom has no task statement",
							"a task removes a row from its grid by the row, not the zoomed record from inside its zoom",
							2) {
			@Override
			boolean shapes(@Nonnull DraftCall call, @Nonnull Map<Integer, DraftCall> calls) {
				return AgentToolNames.REMOVE.equals(call.tool());
			}
		};

		/** The pattern the reason starts with. */
		private final @Nonnull Pattern words;
		/** Why. */
		private final @Nonnull String why;
		/** The most steps of both suites the gap may leave, held at today's count. */
		final int ceiling;

		/**
		 * @param words the pattern the reason starts with
		 * @param why why
		 * @param ceiling the most steps of both suites the gap may leave
		 */
		DraftGap(@Nonnull String words, @Nonnull String why, int ceiling) {
			this.words = Pattern.compile(Pattern.quote(words));
			this.why = why;
			this.ceiling = ceiling;
		}

		/**
		 * Returns whether a call has the gap's shape.
		 *
		 * @param call the call the builder left unresolved
		 * @param calls the part's calls by their sequence
		 * @return {@code true} if it has
		 */
		abstract boolean shapes(@Nonnull DraftCall call, @Nonnull Map<Integer, DraftCall> calls);

		/**
		 * Returns the gap an unresolved step is: its reason starts with the gap's words and its call has the gap's shape.
		 *
		 * @param step the unresolved step
		 * @param calls the part's calls by their sequence
		 * @return the gap, or {@code null} if no name covers it
		 */
		static @Nullable DraftGap of(@Nonnull DraftUnresolved step, @Nonnull Map<Integer, DraftCall> calls) {
			DraftCall call = calls.get(Integer.valueOf(step.sequence()));
			if (call != null) {
				String reason = step.reason();
				for (DraftGap gap : values()) {
					if (gap.words.matcher(reason).lookingAt() && gap.shapes(call, calls)) {
						return gap;
					}
				}
			}
			return null;
		}

		@Override
		public String toString() {
			return name() + " (" + why + ")";
		}
	}

	/**
	 * The fewest opens of both suites' drafts that find a list's row, chosen by its text with no filter, by its
	 * document's business key (decision 185): each such open is a {@code keyFinder} decision.
	 */
	private static final int KEY_FINDERS = 66;

	/** The fewest parts of both suites with no step that cannot cross whose drafts validate as saved tasks. */
	private static final int VALIDATED_DRAFTS = 20;

	/**
	 * What each suite's comparison is expected to find at least: a converter that compares fewer steps, carries fewer,
	 * or refuses more of the steps the executor passed fails, and a suite that changes moves these with it.
	 *
	 * @param compared the converted steps compared, at least
	 * @param carriedNothing the steps that carry nothing, at least
	 * @param refused the refusals of steps the executor passed, at most
	 * @param framed the calls whose module and document were compared with the executor's observation, at least
	 * @param notCompared the converted steps whose executor step did not pass, at most: a converter that starts converting
	 * 			a step the executor fails grows it
	 * @param chosen the answered rows whose text the converter showed that were compared with the row the executor
	 * 			chose, at least
	 * @param rowsChosen of those, the rows a {@code rows} read answered (a grid's row, found by its text, of a record the
	 * 			part did not make, decision 182), at least
	 */
	private record Floors(int compared, int carriedNothing, int refused, int framed, int notCompared, int chosen, int rowsChosen) {}

	/** The kitchen-sink suite's floors. */
	private static final Floors KITCHEN_SINK_FLOORS = new Floors(472, 967, 105, 355, 56, 30, 4);
	/** The converters suite's floors. */
	private static final Floors CONVERTERS_FLOORS = new Floors(1174, 4632, 40, 1054, 0, 40, 0);

	/**
	 * A suite member converted and run.
	 *
	 * @param name the member, as {@code suite member}
	 * @param automations the member's automations
	 * @param conversions each automation's conversion
	 * @param run what each step did
	 * @param endpoint the recorded calls
	 * @param state the run's token and variables
	 */
	private record Ran(@Nonnull String name,
						@Nonnull List<Automation> automations,
						@Nonnull List<List<SailConversion>> conversions,
						@Nullable EngineRun run,
						@Nullable RecordingEndpoint endpoint,
						@Nullable RunState state) {}

	/**
	 * What the comparison of one suite found.
	 */
	private static final class Comparison {
		/** The steps compared. */
		private int compared;
		/** The converted steps whose executor step did not pass, so were not compared. */
		private int notCompared;
		/** The steps that carry nothing that the run reached. */
		private int carriedNothing;
		/** The steps that cannot cross whose executor step passed. */
		private int refused;
		/** The calls whose module and document were compared with the executor's observation. */
		private int framed;
		/** The answered rows whose text the converter showed that were compared with the row the executor chose. */
		private int chosen;
		/** Of those, the rows a {@code rows} read answered. */
		private int rowsChosen;
		/** How often each named refusal was met. */
		private final Map<Refusal, Integer> refusals = new EnumMap<>(Refusal.class);
		/** Each refusal of a step the executor passed that no name covers. */
		private final List<String> unnamedRefusals = new ArrayList<>();
		/** How often each named difference was met. */
		private final Map<Difference, Integer> met = new EnumMap<>(Difference.class);
		/** Each difference no name covers. */
		private final List<String> unnamed = new ArrayList<>();
		/** Each call the executor made that changed something for a step the converter says carries nothing. */
		private final List<String> writes = new ArrayList<>();
		/** Each draft call that holds a bizId the run saw. */
		private final List<String> literals = new ArrayList<>();

		/**
		 * Counts a named difference.
		 *
		 * @param difference the difference
		 */
		void met(@Nonnull Difference difference) {
			met.merge(difference, Integer.valueOf(1), Integer::sum);
		}

		/**
		 * Counts a refusal of a step the executor passed, named or not.
		 *
		 * @param place the step's place
		 * @param reason the refusal's reason
		 */
		void refused(@Nonnull String place, @Nonnull String reason) {
			refused++;
			Refusal refusal = Refusal.of(reason);
			if (refusal == null) {
				unnamedRefusals.add(place + ": " + reason);
			}
			else {
				refusals.merge(refusal, Integer.valueOf(1), Integer::sum);
			}
		}
	}

	/**
	 * Signs in as admin, the bootstrap user the suites use, under Verify so that every step that can run does.
	 */
	@BeforeEach
	void admin() {
		user("admin", "admin");
		testStrategy(TestStrategy.Verify);
	}

	/**
	 * Every step of every member is reported once, in script order, at its place as the executor names it.
	 */
	@Test
	@SuppressWarnings("static-method")
	void everyStepIsReportedInScriptOrder() {
		List<Executable> checks = new ArrayList<>();
		for (Ran ran : converted()) {
			List<Automation> automations = ran.automations();
			List<List<SailConversion>> conversions = ran.conversions();
			for (int a = 0, l = automations.size(); a < l; a++) {
				List<String> expected = places(automations.get(a));
				List<String> reported = new ArrayList<>();
				for (SailConversion conversion : conversions.get(a)) {
					for (SailStepReport line : conversion.report()) {
						reported.add(line.procedure() + " #" + line.number() + ' ' + line.step());
					}
				}
				String what = ran.name() + " automation " + a;
				checks.add(() -> assertEquals(expected, reported, what));
			}
		}
		assertFalse(checks.isEmpty(), "no member was converted");
		assertAll(checks);
	}

	/**
	 * Every step that cannot cross is one {@code DraftUnresolved} with its step and reason, every converted step's calls
	 * are calls not answered, every step that carries nothing says why and has no draft step, and the draft steps of each
	 * part are numbered from 1 and each belongs to one report line.
	 */
	@Test
	@SuppressWarnings("static-method")
	void everyStepThatCannotCrossIsAnUnresolvedStep() {
		List<Executable> checks = new ArrayList<>();
		int unresolved = 0;
		for (Ran ran : converted()) {
			for (List<SailConversion> automation : ran.conversions()) {
				for (SailConversion conversion : automation) {
					String part = ran.name() + " part " + conversion.name();
					List<DraftStep> steps = conversion.steps();
					Set<Integer> claimed = new HashSet<>();
					for (int i = 0, l = steps.size(); i < l; i++) {
						int sequence = steps.get(i).sequence();
						int expected = i + 1;
						checks.add(() -> assertEquals(expected, sequence, part + " numbers its steps from 1"));
					}
					for (SailStepReport line : conversion.report()) {
						String place = part + ' ' + line.procedure() + " #" + line.number();
						List<Integer> sequences = line.sequences();
						for (Integer sequence : sequences) {
							checks.add(() -> assertTrue(claimed.add(sequence), place + " claims a draft step another line claims"));
						}
						SailStepReport.Result result = line.result();
						if (result == SailStepReport.Result.CANNOT_CROSS) {
							unresolved++;
							checks.add(() -> assertUnresolved(place, line, steps));
						}
						else if (result == SailStepReport.Result.CARRIED_NOTHING) {
							checks.add(() -> assertTrue(sequences.isEmpty() && (line.reason() != null), place + " carries nothing, with a reason"));
						}
						else {
							checks.add(() -> assertConverted(place, line, steps));
						}
					}
					int count = steps.size();
					checks.add(() -> assertEquals(count, claimed.size(), part + ": every draft step belongs to a line"));
				}
			}
		}
		assertTrue(unresolved > 0, "the suites have steps that cannot cross");
		assertAll(checks);
	}

	/**
	 * Asserts that a line that cannot cross is one unresolved step with the line's step and reason.
	 *
	 * @param place the line's place
	 * @param line the line
	 * @param steps the part's draft steps
	 */
	private static void assertUnresolved(@Nonnull String place, @Nonnull SailStepReport line, @Nonnull List<DraftStep> steps) {
		List<Integer> sequences = line.sequences();
		assertEquals(1, sequences.size(), place + " cannot cross with one unresolved step");
		DraftStep step = steps.get(sequences.get(0).intValue() - 1);
		assertTrue(step instanceof DraftUnresolved, place + " is an unresolved step");
		DraftUnresolved unresolved = (DraftUnresolved) step;
		assertEquals(line.step(), unresolved.step(), place + " names its step");
		assertEquals(line.reason(), unresolved.reason(), place + " gives its reason");
	}

	/**
	 * Asserts that a converted line's steps are calls that are not answered.
	 *
	 * @param place the line's place
	 * @param line the line
	 * @param steps the part's draft steps
	 */
	private static void assertConverted(@Nonnull String place, @Nonnull SailStepReport line, @Nonnull List<DraftStep> steps) {
		List<Integer> sequences = line.sequences();
		assertFalse(sequences.isEmpty(), place + " converts to calls");
		for (Integer sequence : sequences) {
			DraftStep step = steps.get(sequence.intValue() - 1);
			assertTrue((step instanceof DraftCall call) &&
							(! call.answered()) &&
							call.changes().isEmpty() &&
							call.rows().isEmpty() &&
							(call.refusal() == null),
						place + " call " + sequence + " is a call not answered");
		}
	}

	/**
	 * The converter's calls for each kitchen-sink step it converts equal the executor's, but for the named differences.
	 */
	@Test
	void kitchenSinkCallsEqualTheExecutors() {
		assertCallsEqual(KITCHEN_SINK, compare(KITCHEN_SINK));
	}

	/**
	 * The converter's calls for each converters step it converts equal the executor's, but for the named differences.
	 */
	@Test
	void convertersCallsEqualTheExecutors() {
		assertCallsEqual(CONVERTERS, compare(CONVERTERS));
	}

	/**
	 * Asserts a suite's comparison found no difference no name covers.
	 *
	 * @param suite the suite, for the log
	 * @param comparison the comparison
	 */
	private static void assertCallsEqual(@Nonnull String suite, @Nonnull Comparison comparison) {
		LOGGER.info("SAIL conversion oracle {}: {} steps compared, {} converted steps whose executor step did not pass, {} carry nothing, " +
						"{} refusals of steps the executor passed, {} calls' module and document compared, {} chosen rows compared ({} of a rows read), " +
						"named differences {}, named refusals {}",
						suite,
						Integer.valueOf(comparison.compared),
						Integer.valueOf(comparison.notCompared),
						Integer.valueOf(comparison.carriedNothing),
						Integer.valueOf(comparison.refused),
						Integer.valueOf(comparison.framed),
						Integer.valueOf(comparison.chosen),
						Integer.valueOf(comparison.rowsChosen),
						comparison.met,
						comparison.refusals);
		assertTrue(comparison.compared > 0, "no converted step was compared");
		assertEquals(List.of(), comparison.unnamed, "differences no name covers");
	}

	/**
	 * Each suite compares, carries and refuses as much as its floors say, so a converter that refuses more of what the
	 * executor passes, or compares less, fails.
	 */
	@Test
	void eachSuiteMeetsItsFloors() {
		Comparison kitchenSink = compare(KITCHEN_SINK);
		Comparison converters = compare(CONVERTERS);
		assertAll(() -> assertFloors(KITCHEN_SINK, KITCHEN_SINK_FLOORS, kitchenSink),
					() -> assertFloors(CONVERTERS, CONVERTERS_FLOORS, converters));
	}

	/**
	 * Asserts a suite's comparison meets its floors.
	 *
	 * @param suite the suite
	 * @param floors the floors
	 * @param comparison the comparison
	 */
	private static void assertFloors(@Nonnull String suite, @Nonnull Floors floors, @Nonnull Comparison comparison) {
		Floors found = new Floors(comparison.compared, comparison.carriedNothing, comparison.refused, comparison.framed, comparison.notCompared,
									comparison.chosen, comparison.rowsChosen);
		String message = suite + " found " + found + " against " + floors;
		assertAll(() -> assertTrue(found.compared() >= floors.compared(), message),
					() -> assertTrue(found.carriedNothing() >= floors.carriedNothing(), message),
					() -> assertTrue(found.refused() <= floors.refused(), message),
					() -> assertTrue(found.framed() >= floors.framed(), message),
					() -> assertTrue(found.notCompared() <= floors.notCompared(), message),
					() -> assertTrue(found.chosen() >= floors.chosen(), message),
					() -> assertTrue(found.rowsChosen() >= floors.rowsChosen(), message));
	}

	/**
	 * Every step the converter says cannot cross where the executor's step passed is a named refusal.
	 */
	@Test
	void everyRefusalOfAStepTheExecutorPassedIsNamed() {
		List<String> unnamed = new ArrayList<>(compare(KITCHEN_SINK).unnamedRefusals);
		unnamed.addAll(compare(CONVERTERS).unnamedRefusals);
		assertEquals(List.of(), unnamed);
	}

	/**
	 * Every named refusal is met by some step, so no name outlives its refusal.
	 */
	@Test
	void everyNamedRefusalIsMet() {
		Set<Refusal> met = new TreeSet<>(compare(KITCHEN_SINK).refusals.keySet());
		met.addAll(compare(CONVERTERS).refusals.keySet());
		Set<Refusal> stale = new TreeSet<>(List.of(Refusal.values()));
		stale.removeAll(met);
		assertEquals(Set.of(), stale, "named refusals no step meets");
	}

	/**
	 * Every step the converter says carries nothing makes only reads in the executor, so a task without it changes
	 * nothing the script changes.
	 */
	@Test
	void stepsThatCarryNothingOnlyRead() {
		List<String> writes = new ArrayList<>(compare(KITCHEN_SINK).writes);
		writes.addAll(compare(CONVERTERS).writes);
		assertEquals(List.of(), writes);
	}

	/**
	 * No draft call, and no part's draft XML, holds a bizId the run saw: a record a run finds is an answer, never a
	 * constant (P18).
	 */
	@Test
	void noCallHoldsABizIdTheRunSaw() {
		List<String> literals = new ArrayList<>(compare(KITCHEN_SINK).literals);
		literals.addAll(compare(CONVERTERS).literals);
		assertEquals(List.of(), literals);
	}

	/**
	 * Every named difference is met by some step, so no name outlives its difference.
	 */
	@Test
	void everyNamedDifferenceIsMet() {
		Set<Difference> met = new TreeSet<>(compare(KITCHEN_SINK).met.keySet());
		met.addAll(compare(CONVERTERS).met.keySet());
		Set<Difference> stale = new TreeSet<>(List.of(Difference.values()));
		stale.removeAll(met);
		assertEquals(Set.of(), stale, "named differences no step meets");
	}

	/**
	 * A combo's cell in an inline grid is chosen by its code or label: the engine's grid columns show a combo's options
	 * as a field shows them, so the executor's steps pass (it would refuse a cell whose column shows none), and the
	 * converter converts them to sets of the same codes.
	 */
	@Test
	void aComboCellIsChosenByCodeOrLabelAsTheExecutorChoosesIt() {
		String[] steps = {"<navigateEdit module=\"kitchensink\" document=\"ConditionsFixture\" />",
							"<dataGridNew binding=\"inlineGrid1\" />",
							"<dataEnter binding=\"choice\" value=\"one\" match=\"code\" />",
							"<dataEnter binding=\"choice\" value=\"two\" match=\"label\" />"};
		EngineRun run = engineString("a combo cell", automation(TestStrategy.Verify, LOGIN, String.join("", steps)));
		String xml = automation(TestStrategy.Verify, steps);
		Automation automation = XMLMetaData.unmarshalSAILScenarioString(xml).getAutomations().get(0);
		SailConversion conversion = SailTaskConverter.convert(CORE.getUser().getCustomer(), automation).get(0);
		List<SailStepReport> report = conversion.report();
		assertAll(() -> assertEquals(5, run.steps(EngineStepResult.Outcome.PASSED).size(), run.table()),
					() -> assertEquals("one", cellValue(conversion, report.get(2)), report.get(2).text()),
					() -> assertEquals("two", cellValue(conversion, report.get(3)), report.get(3).text()));
	}

	/**
	 * Returns the value of the one cell a converted step's set sets.
	 *
	 * @param conversion the part
	 * @param line the step's line
	 * @return the value
	 */
	@SuppressWarnings("unchecked")
	private static @Nullable Object cellValue(@Nonnull SailConversion conversion, @Nonnull SailStepReport line) {
		List<Integer> sequences = line.sequences();
		String text = line.text();
		assertEquals(1, sequences.size(), text);
		DraftStep step = conversion.steps().get(sequences.get(0).intValue() - 1);
		assertTrue(step instanceof DraftCall, text + " is a call");
		List<Map<String, Object>> values = (List<Map<String, Object>>) ((DraftCall) step).arguments().get(AgentToolNames.VALUES_KEY);
		return Objects.requireNonNull(values).get(0).get(AgentToolNames.VALUE_KEY);
	}

	/**
	 * Every part with a call that names a module has a draft (and no other part has one), whose XML is a task document;
	 * every step that cannot cross is one of the draft's unresolved steps, with its reason; every other unresolved step
	 * is a named gap of the builder; and the validator refuses every draft that holds one, in every store's terms
	 * (as a saved task here; the walker refuses it in each store).
	 */
	@Test
	@SuppressWarnings("static-method")
	void everyPartsDraftIsATaskDocumentThatHoldsItsUnresolvedSteps() {
		Customer customer = CORE.getUser().getCustomer();
		List<Executable> checks = new ArrayList<>();
		for (Ran ran : converted()) {
			for (List<SailConversion> automation : ran.conversions()) {
				for (SailConversion conversion : automation) {
					String part = ran.name() + " part " + conversion.name();
					TaskDraft draft = conversion.draft();
					String module = moduleOf(conversion);
					if (draft == null) {
						checks.add(() -> assertNull(module, part + " names a module but has no draft"));
						continue;
					}
					checks.add(() -> assertEquals(draft.task().getName(), XMLMetaData.unmarshalTaskString(draft.xml()).getName(), part + "'s XML is a task document"));
					List<DraftUnresolved> unresolved = draft.unresolved();
					List<DraftUnresolved> gaps = new ArrayList<>(unresolved);
					for (SailStepReport line : conversion.report()) {
						if (line.result() == SailStepReport.Result.CANNOT_CROSS) {
							String expected = line.step() + ": " + line.reason();
							checks.add(() -> assertTrue(removeOne(gaps, expected), part + " " + line.text() + " is not unresolved in its draft"));
						}
					}
					Map<Integer, DraftCall> calls = calls(conversion);
					checks.add(() -> {
						for (DraftUnresolved gap : gaps) {
							assertNotNull(DraftGap.of(gap, calls), part + "'s draft leaves unresolved what no gap names: " + gap.step() + ": " + gap.reason());
						}
					});
					if (! unresolved.isEmpty()) {
						List<String> codes = problems(customer, Objects.requireNonNull(module), draft);
						checks.add(() -> assertTrue(codes.contains(TaskProblem.UNRESOLVED), part + "'s draft holds an unresolved step, which the validator does not refuse: " + codes));
					}
				}
			}
		}
		assertFalse(checks.isEmpty(), "no part was drafted");
		assertAll(checks);
	}

	/**
	 * Every named gap of the draft builder is met by some draft, so no name outlives its gap, and leaves no more steps
	 * of both suites than its ceiling.
	 */
	@Test
	@SuppressWarnings("static-method")
	void everyNamedDraftGapIsMetWithinItsCeiling() {
		Map<DraftGap, Integer> met = new EnumMap<>(DraftGap.class);
		for (Ran ran : converted()) {
			for (List<SailConversion> automation : ran.conversions()) {
				for (SailConversion conversion : automation) {
					TaskDraft draft = conversion.draft();
					if (draft != null) {
						Map<Integer, DraftCall> calls = calls(conversion);
						for (DraftUnresolved step : draft.unresolved()) {
							DraftGap gap = DraftGap.of(step, calls);
							if (gap != null) {
								met.merge(gap, Integer.valueOf(1), Integer::sum);
							}
						}
					}
				}
			}
		}
		Set<DraftGap> stale = new TreeSet<>(List.of(DraftGap.values()));
		stale.removeAll(met.keySet());
		List<Executable> checks = new ArrayList<>();
		checks.add(() -> assertEquals(Set.of(), stale, "named draft gaps no draft meets"));
		met.forEach((gap, count) -> checks.add(() -> assertTrue(count.intValue() <= gap.ceiling,
																gap.name() + " leaves " + count + " steps, at most " + gap.ceiling + " expected")));
		assertAll(checks);
	}

	/**
	 * Every list row a script finds by its text with no filter is found by its document's business key (decision 185):
	 * both suites' drafts hold at least {@link #KEY_FINDERS} {@code keyFinder} decisions, and each is a key that contains
	 * the text, as a script's query is never answered. A builder that wrote these opens another way (a bizId input, an
	 * unresolved step, an {@code equals}) fails here.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aListRowFoundByItsTextIsFoundByItsBusinessKey() {
		int keyFinders = 0;
		List<String> notContains = new ArrayList<>();
		for (Ran ran : converted()) {
			for (List<SailConversion> automation : ran.conversions()) {
				for (SailConversion conversion : automation) {
					TaskDraft draft = conversion.draft();
					if (draft != null) {
						for (DraftDecision decision : draft.decisions()) {
							if ("keyFinder".equals(decision.code())) {
								keyFinders++;
								String message = decision.message();
								if (! message.contains(" contains that text, an input.")) {
									notContains.add(ran.name() + " part " + conversion.name() + ": " + message);
								}
							}
						}
					}
				}
			}
		}
		int found = keyFinders;
		assertAll(() -> assertTrue(found >= KEY_FINDERS, found + " key finds, at least " + KEY_FINDERS + " expected"),
					() -> assertEquals(List.of(), notContains, "a script's key find that does not contain the text"));
	}

	/**
	 * Returns a part's calls by their sequence.
	 *
	 * @param conversion the part
	 * @return the calls; never {@code null}
	 */
	private static @Nonnull Map<Integer, DraftCall> calls(@Nonnull SailConversion conversion) {
		Map<Integer, DraftCall> result = new HashMap<>();
		for (DraftStep step : conversion.steps()) {
			if (step instanceof DraftCall call) {
				result.put(Integer.valueOf(call.sequence()), call);
			}
		}
		return result;
	}

	/**
	 * Removes the first unresolved step a report line names.
	 *
	 * @param steps the unresolved steps
	 * @param expected the line's step and reason, as {@code step: reason}
	 * @return {@code true} if one was removed
	 */
	private static boolean removeOne(@Nonnull List<DraftUnresolved> steps, @Nonnull String expected) {
		for (Iterator<DraftUnresolved> i = steps.iterator(); i.hasNext(); ) {
			DraftUnresolved step = i.next();
			if (expected.equals(step.step() + ": " + step.reason())) {
				i.remove();
				return true;
			}
		}
		return false;
	}

	/**
	 * A part with no step that cannot cross, whose draft the builder carried whole, validates as a saved task with no
	 * problem; at least {@link #VALIDATED_DRAFTS} of the suites' parts do.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aFullyConvertedPartsDraftValidates() {
		Customer customer = CORE.getUser().getCustomer();
		List<Executable> checks = new ArrayList<>();
		int validated = 0;
		for (Ran ran : converted()) {
			for (List<SailConversion> automation : ran.conversions()) {
				for (SailConversion conversion : automation) {
					TaskDraft draft = conversion.draft();
					if ((draft != null) && draft.unresolved().isEmpty() &&
							conversion.report().stream().noneMatch(line -> line.result() == SailStepReport.Result.CANNOT_CROSS)) {
						validated++;
						String part = ran.name() + " part " + conversion.name();
						List<String> codes = problems(customer, Objects.requireNonNull(moduleOf(conversion)), draft);
						checks.add(() -> assertEquals(List.of(), codes, part + " validates\n" + draft.xml()));
					}
				}
			}
		}
		int count = validated;
		checks.add(() -> assertTrue(count >= VALIDATED_DRAFTS, count + " fully converted parts' drafts, at least " + VALIDATED_DRAFTS + " expected"));
		assertAll(checks);
	}

	/**
	 * Returns the module of a part's first call that names one, which is the draft's module.
	 *
	 * @param conversion the part
	 * @return the module, or {@code null} if no call names one
	 */
	private static @Nullable String moduleOf(@Nonnull SailConversion conversion) {
		for (DraftStep step : conversion.steps()) {
			if (step instanceof DraftCall call) {
				String module = call.module();
				if (module != null) {
					return module;
				}
			}
		}
		return null;
	}

	/**
	 * Returns the codes of the problems the validator finds in a draft's task, read back from its XML, as a saved task.
	 *
	 * @param customer the customer
	 * @param module the draft's module
	 * @param draft the draft
	 * @return the codes, in order
	 */
	private static @Nonnull List<String> problems(@Nonnull Customer customer, @Nonnull String module, @Nonnull TaskDraft draft) {
		TaskMetaData task = XMLMetaData.unmarshalTaskString(draft.xml());
		return TaskValidator.validate(customer, customer.getModule(module), task, TaskStore.saved).stream().map(TaskProblem::code).toList();
	}

	/**
	 * Returns every member of both suites, converted, without running them.
	 *
	 * @return the members; never {@code null}
	 */
	private static @Nonnull List<Ran> converted() {
		List<Ran> result = new ArrayList<>();
		for (String suite : List.of(KITCHEN_SINK, CONVERTERS)) {
			for (String member : members(suite)) {
				Ran ran = RUNS.get(suite + ' ' + member);
				result.add((ran == null) ? convert(suite, member) : ran);
			}
		}
		return result;
	}

	/**
	 * Returns the member files of a suite.
	 *
	 * @param suite the suite's resource
	 * @return the files; never {@code null}
	 */
	private static @Nonnull List<String> members(@Nonnull String suite) {
		Suite parsed = XMLMetaData.unmarshalSAILSuiteString(resource(suite), suite);
		List<String> result = new ArrayList<>();
		for (SuiteMember member : parsed.getMembers()) {
			result.add(member.getFile());
		}
		return result;
	}

	/**
	 * Converts a member, each automation.
	 *
	 * @param suite the suite's resource
	 * @param member the member's file
	 * @return the member, not run; never {@code null}
	 */
	private static @Nonnull Ran convert(@Nonnull String suite, @Nonnull String member) {
		String resource = suite.substring(0, suite.lastIndexOf('/') + 1) + member;
		Scenario scenario = XMLMetaData.unmarshalSAILScenarioString(resource(resource));
		Customer customer = CORE.getUser().getCustomer();
		List<Automation> automations = scenario.getAutomations();
		List<List<SailConversion>> conversions = new ArrayList<>();
		for (Automation automation : automations) {
			conversions.add(SailTaskConverter.convert(customer, automation));
		}
		return new Ran(suite + ' ' + member, automations, conversions, null, null, null);
	}

	/**
	 * Converts and runs every member of a suite, once for the class.
	 *
	 * @param suite the suite's resource
	 * @return the comparison; never {@code null}
	 */
	private @Nonnull Comparison compare(@Nonnull String suite) {
		Comparison result = new Comparison();
		for (String member : members(suite)) {
			String key = suite + ' ' + member;
			Ran ran = RUNS.get(key);
			if (ran == null) {
				Ran converted = convert(suite, member);
				RecordingEndpoint endpoint = new RecordingEndpoint();
				SailEngineExecutor executor = new SailEngineExecutor(endpoint);
				endpoint.watch(executor);
				RunState state = new RunState();
				for (Map.Entry<String, String> variable : VARIABLES.entrySet()) {
					state.putVariable(variable.getKey(), variable.getValue());
				}
				EngineRun run = engineMember(suite, member, executor, state);
				ran = new Ran(key, converted.automations(), converted.conversions(), run, endpoint, state);
				RUNS.put(key, ran);
			}
			compare(ran, result);
		}
		return result;
	}

	/**
	 * Compares a member's conversion with its run.
	 *
	 * @param ran the member; never {@code null}
	 * @param comparison what the comparison found so far; never {@code null}
	 */
	private static void compare(@Nonnull Ran ran, @Nonnull Comparison comparison) {
		EngineRun run = Objects.requireNonNull(ran.run());
		RecordingEndpoint endpoint = Objects.requireNonNull(ran.endpoint());
		RunState state = Objects.requireNonNull(ran.state());
		List<EngineStepResult> results = run.steps();
		List<RecordingEndpoint.Recorded> calls = endpoint.calls();
		Map<Integer, List<RecordingEndpoint.Recorded>> byStep = new HashMap<>();
		for (RecordingEndpoint.Recorded call : calls) {
			byStep.computeIfAbsent(Integer.valueOf(call.step()), k -> new ArrayList<>()).add(call);
		}
		Map<String, String> roots = conversationRoots(calls);
		Set<String> bizIds = new HashSet<>();
		for (RecordingEndpoint.Recorded call : calls) {
			collectBizIds(call.answer().result(), bizIds);
		}
		List<Integer> ends = endpoint.automationEnds();
		List<List<SailConversion>> conversions = ran.conversions();
		int start = 0;
		for (int a = 0, l = conversions.size(); a < l; a++) {
			int end = (a < ends.size()) ? ends.get(a).intValue() : start;
			Map<String, Deque<Integer>> at = new HashMap<>();
			for (int i = start; i < end; i++) {
				EngineStepResult result = results.get(i);
				at.computeIfAbsent(result.procedure() + " #" + result.number(), k -> new ArrayDeque<>()).add(Integer.valueOf(i));
			}
			Map<String, String> labels = new HashMap<>();
			for (SailConversion conversion : conversions.get(a)) {
				Part step = new Part(ran.name() + " automation " + a, conversion, labels, roots, state);
				for (DraftStep draft : conversion.steps()) {
					if (draft instanceof DraftCall call) {
						literals(call.arguments(), bizIds, step.where + " call " + call.sequence(), comparison);
					}
				}
				TaskDraft taskDraft = conversion.draft();
				if (taskDraft != null) {
					String xml = taskDraft.xml();
					for (String bizId : bizIds) {
						if (xml.contains(bizId)) {
							comparison.literals.add(step.where + "'s draft holds the bizId " + bizId);
						}
					}
				}
				for (SailStepReport line : conversion.report()) {
					String number = line.procedure() + " #" + line.number();
					String place = step.where + ' ' + number + ' ' + line.step();
					Deque<Integer> indexes = at.get(number);
					Integer index = (indexes == null) ? null : indexes.poll();
					if (index == null) {
						continue;
					}
					List<RecordingEndpoint.Recorded> theirs = byStep.getOrDefault(index, List.of());
					SailStepReport.Result outcome = line.result();
					EngineStepResult.Outcome executed = results.get(index.intValue()).outcome();
					if (outcome == SailStepReport.Result.CARRIED_NOTHING) {
						comparison.carriedNothing++;
						for (RecordingEndpoint.Recorded call : theirs) {
							String kind = call.kind();
							String tool = call.tool();
							if (! ("call".equals(kind) && READS.contains(tool))) {
								comparison.writes.add(place + " carries nothing, but the executor's " + kind + ' ' + tool + " is not a read");
							}
						}
					}
					else if (outcome == SailStepReport.Result.CONVERTED) {
						step.compare(line, theirs, executed, comparison);
					}
					else if (executed == EngineStepResult.Outcome.PASSED) {
						comparison.refused(place, String.valueOf(line.reason()));
					}
				}
			}
			start = end;
		}
	}

	/**
	 * The comparison of one part's steps: the draft steps by sequence, which executor call each converter call was
	 * paired with, and the conversation labels' engine conversations.
	 */
	private static final class Part {
		/** The member and automation, for messages. */
		private final @Nonnull String where;
		/** The part's draft steps, by sequence. */
		private final Map<Integer, DraftStep> drafts = new HashMap<>();
		/** The executor call each converter call was paired with, by the converter call's sequence. */
		private final Map<Integer, RecordingEndpoint.Recorded> paired = new HashMap<>();
		/** The engine conversation (its root c) each converter label stands for, across the automation. */
		private final Map<String, String> labels;
		/** The root of each engine c. */
		private final Map<String, String> roots;
		/** The run's token and variables. */
		private final RunState state;

		/**
		 * @param where the member and automation
		 * @param conversion the part
		 * @param labels the labels' conversations, shared by the automation's parts
		 * @param roots the root of each engine c
		 * @param state the run's state
		 */
		Part(@Nonnull String where,
				@Nonnull SailConversion conversion,
				@Nonnull Map<String, String> labels,
				@Nonnull Map<String, String> roots,
				@Nonnull RunState state) {
			this.where = where + " part " + conversion.name();
			for (DraftStep step : conversion.steps()) {
				drafts.put(Integer.valueOf(step.sequence()), step);
			}
			this.labels = labels;
			this.roots = roots;
			this.state = state;
		}

		/**
		 * Compares a converted step's calls with the executor's.
		 *
		 * @param line the step's line
		 * @param theirs the executor's calls for the step
		 * @param outcome the executor's outcome for the step
		 * @param comparison what the comparison found so far
		 */
		void compare(@Nonnull SailStepReport line,
						@Nonnull List<RecordingEndpoint.Recorded> theirs,
						@Nonnull EngineStepResult.Outcome outcome,
						@Nonnull Comparison comparison) {
			boolean passed = (outcome == EngineStepResult.Outcome.PASSED);
			List<RecordingEndpoint.Recorded> kept = new ArrayList<>();
			for (RecordingEndpoint.Recorded call : theirs) {
				if ("call".equals(call.kind())) {
					kept.add(call);
				}
				else if (passed) {
					comparison.met(Difference.PERSON_STANDS_IN);
				}
			}
			List<DraftCall> ours = new ArrayList<>();
			for (Integer sequence : line.sequences()) {
				ours.add((DraftCall) drafts.get(sequence));
			}
			String place = where + ' ' + line.procedure() + " #" + line.number() + ' ' + line.step();
			int size = ours.size();
			boolean aligned = (size == kept.size());
			for (int i = 0; aligned && (i < size); i++) {
				aligned = ours.get(i).tool().equals(kept.get(i).tool());
			}
			if (aligned) {
				for (int i = 0; i < size; i++) {
					paired.put(Integer.valueOf(ours.get(i).sequence()), kept.get(i));
				}
			}
			if (! passed) {
				comparison.notCompared++;
				return;
			}
			comparison.compared++;
			if (! aligned) {
				comparison.unnamed.add(place + ": the converter calls " + tools(ours) + " and the executor " + tools(kept));
				return;
			}
			for (int i = 0; i < size; i++) {
				DraftCall call = ours.get(i);
				String difference = differ(call, kept.get(i), comparison);
				if (difference != null) {
					comparison.unnamed.add(place + " call " + call.sequence() + ' ' + call.tool() + ": " + difference);
				}
			}
		}

		/**
		 * Compares one converter call with the executor call it was paired with.
		 *
		 * @param ours the converter's call
		 * @param theirs the executor's call
		 * @param comparison what the comparison found so far
		 * @return the difference, or {@code null} for none
		 */
		@SuppressWarnings("unchecked")
		private @Nullable String differ(@Nonnull DraftCall ours, @Nonnull RecordingEndpoint.Recorded theirs, @Nonnull Comparison comparison) {
			Map<String, Object> mine = (Map<String, Object>) roundTrip(substituted(ours.arguments()));
			Map<String, Object> executor = (Map<String, Object>) roundTrip(attached(theirs.arguments()));
			Object c = executor.remove(AgentToolNames.CONVERSATION_KEY);
			mine.remove(AgentToolNames.CONVERSATION_KEY);
			String label = ours.conversation();
			Map<String, Object> answered = theirs.answer().result();
			if ((c == null) && (answered != null)) {
				c = answered.get(AgentToolNames.CONVERSATION_KEY);
			}
			if ((label != null) && (c instanceof String engine)) {
				String root = root(roots, engine);
				String known = labels.putIfAbsent(label, root);
				if ((known != null) && (! known.equals(root))) {
					return "the label " + label + " stands for two engine conversations";
				}
			}
			String tool = ours.tool();
			if ((answered != null) && answered.containsKey(AgentToolNames.FIELDS_KEY) && (! FRAME_CHANGING.contains(tool))) {
				// a call that stays in its frame is answered with the frame's observation, which names its document
				comparison.framed++;
				String module = ours.module();
				String document = ours.document();
				Object observedModule = answered.get(AgentToolNames.MODULE_KEY);
				Object observedDocument = answered.get(AgentToolNames.DOCUMENT_KEY);
				if ((! Objects.equals(module, observedModule)) || (! Objects.equals(document, observedDocument))) {
					return "the converter names " + module + '.' + document + ", the executor's observation " + observedModule + '.' + observedDocument;
				}
			}
			Map<String, String> shownAt = new HashMap<>();
			String unplaced = shownAt(ours, mine, shownAt);
			if (unplaced != null) {
				return unplaced;
			}
			return differ(ours.sequence(), "", mine, executor, shownAt, comparison);
		}

		/**
		 * Places the text that chose each answered value of a converter call at the value's path in its arguments: a
		 * {@code bizId}, a grid's {@code row}, or a binding's {@code value}.
		 *
		 * @param ours the converter's call
		 * @param arguments its arguments, its tokens substituted
		 * @param shownAt the texts, by path, to fill
		 * @return the difference, for a text that is at no answered value of a call that does not answer rows itself, or
		 * 			{@code null} for none
		 */
		private @Nullable String shownAt(@Nonnull DraftCall ours, @Nonnull Map<String, Object> arguments, @Nonnull Map<String, String> shownAt) {
			Object binding = arguments.get(AgentToolNames.BINDING_KEY);
			String tool = ours.tool();
			for (Map.Entry<String, String> entry : ours.shown().entrySet()) {
				String key = entry.getKey();
				String path = null;
				if (Bean.DOCUMENT_ID.equals(key) && arguments.containsKey(Bean.DOCUMENT_ID)) {
					path = "." + Bean.DOCUMENT_ID;
				}
				else if (key.equals(binding)) {
					path = arguments.containsKey(AgentToolNames.ROW_KEY) ? "." + AgentToolNames.ROW_KEY : "." + AgentToolNames.VALUE_KEY;
				}
				if ((path == null) || (DraftCall.answeredBy(arguments.get(path.substring(1))) == null)) {
					if (! ROW_ANSWERING.contains(tool)) {
						return "the converter shows '" + entry.getValue() + "' for " + key + ", which names no answered value of its " + tool;
					}
				}
				else {
					shownAt.put(path, String.valueOf(substituted(entry.getValue())));
				}
			}
			return null;
		}

		/**
		 * Compares two argument values, an answer by the value the executor used.
		 *
		 * @param sequence the converter call's sequence, which an answer it uses must come before
		 * @param path where in the arguments
		 * @param ours the converter's value
		 * @param theirs the executor's value
		 * @param shownAt the text that chose each answered value, by path
		 * @param comparison what the comparison found so far
		 * @return the difference, or {@code null} for none
		 */
		private @Nullable String differ(int sequence,
											@Nonnull String path,
											@Nullable Object ours,
											@Nullable Object theirs,
											@Nonnull Map<String, String> shownAt,
											@Nonnull Comparison comparison) {
			Integer answer = DraftCall.answeredBy(ours);
			if (answer != null) {
				if (answer.intValue() >= sequence) {
					return path + ": the answer of call " + answer + ", which is not an earlier call";
				}
				RecordingEndpoint.Recorded source = paired.get(answer);
				if (source == null) {
					return path + ": the answer of call " + answer + ", which no executor call was paired with";
				}
				String tool = source.tool();
				if (! ANSWERING.contains(tool)) {
					return path + ": the answer of call " + answer + ", a " + tool + ", which answers no record, row or value";
				}
				if (ROW_ANSWERING.contains(tool)) {
					return chosen(path, source, theirs, shownAt.get(path), comparison);
				}
				return holds(source.answer().result(), theirs) ? null : path + ": " + theirs + " is not in the answer of the executor's " + tool;
			}
			if ((ours instanceof Map<?, ?> mine) && (theirs instanceof Map<?, ?> executor)) {
				if (! mine.keySet().equals(executor.keySet())) {
					return path + ": the converter's keys " + new TreeSet<>(mine.keySet()) + ", the executor's " + new TreeSet<>(executor.keySet());
				}
				for (Map.Entry<?, ?> entry : mine.entrySet()) {
					Object key = entry.getKey();
					String difference = differ(sequence, path + '.' + key, entry.getValue(), executor.get(key), shownAt, comparison);
					if (difference != null) {
						return difference;
					}
				}
				return null;
			}
			if ((ours instanceof List<?> mine) && (theirs instanceof List<?> executor)) {
				int size = mine.size();
				if (size != executor.size()) {
					return path + ": the converter's " + mine + ", the executor's " + executor;
				}
				for (int i = 0; i < size; i++) {
					String difference = differ(sequence, path + '[' + i + ']', mine.get(i), executor.get(i), shownAt, comparison);
					if (difference != null) {
						return difference;
					}
				}
				return null;
			}
			return Objects.equals(ours, theirs) ? null : path + ": the converter's " + ours + ", the executor's " + theirs;
		}

		/**
		 * Compares the row the executor chose from an answer of rows with the converter's: the executor's value must be a
		 * row's bizId, and when the converter showed the text that chose it, the first row containing that text, as the
		 * executor picks it.
		 *
		 * @param path where in the arguments
		 * @param source the executor call whose answer the converter's value names
		 * @param theirs the executor's value
		 * @param shown the text the converter showed for the value, or {@code null} for none (a row by position)
		 * @param comparison what the comparison found so far
		 * @return the difference, or {@code null} for none
		 */
		private static @Nullable String chosen(@Nonnull String path,
												@Nonnull RecordingEndpoint.Recorded source,
												@Nullable Object theirs,
												@Nullable String shown,
												@Nonnull Comparison comparison) {
			String tool = source.tool();
			List<Map<String, Object>> rows = rows(source);
			String bizId = String.valueOf(theirs);
			if (rows.stream().noneMatch(row -> bizId.equals(row.get(Bean.DOCUMENT_ID)))) {
				return path + ": " + theirs + " is not the bizId of a row of the executor's " + tool;
			}
			if (shown == null) {
				return null;
			}
			comparison.chosen++;
			if (AgentToolNames.ROWS.equals(tool)) {
				comparison.rowsChosen++;
			}
			for (Map<String, Object> row : rows) {
				if (contains(row, shown)) {
					Object first = row.get(Bean.DOCUMENT_ID);
					return bizId.equals(first) ? null :
							path + ": the executor chose " + theirs + ", but the first row of its " + tool + " with the converter's text '" + shown + "' is " + first;
				}
			}
			return path + ": no row of the executor's " + tool + " has the converter's text '" + shown + "'";
		}

		/**
		 * Puts the run's token and variables in place of the tokens in the converter's strings, as the executor
		 * substitutes them.
		 *
		 * @param value the value
		 * @return the value with the tokens substituted
		 */
		private @Nullable Object substituted(@Nullable Object value) {
			if (value instanceof String text) {
				String result = text.replace("{run}", state.getRunToken());
				for (Map.Entry<String, String> variable : state.variables().entrySet()) {
					result = result.replace("{var:" + variable.getKey() + '}', variable.getValue());
				}
				return result;
			}
			if (value instanceof Map<?, ?> map) {
				Map<String, Object> result = new LinkedHashMap<>();
				for (Map.Entry<?, ?> entry : map.entrySet()) {
					result.put((String) entry.getKey(), substituted(entry.getValue()));
				}
				return result;
			}
			if (value instanceof List<?> list) {
				List<Object> result = new ArrayList<>();
				for (Object element : list) {
					result.add(substituted(element));
				}
				return result;
			}
			return value;
		}
	}

	/**
	 * Puts an attach's file size and SHA-256 in place of its bytes, as a draft names the file.
	 *
	 * @param arguments the executor's arguments
	 * @return the arguments a draft would hold
	 */
	private static @Nonnull Map<String, Object> attached(@Nonnull Map<String, Object> arguments) {
		Object base64 = arguments.get(AgentToolNames.BASE64_KEY);
		if (! (base64 instanceof String encoded)) {
			return arguments;
		}
		byte[] bytes = Base64.getDecoder().decode(encoded);
		Map<String, Object> result = new LinkedHashMap<>(arguments);
		result.remove(AgentToolNames.BASE64_KEY);
		result.put("size", Long.valueOf(bytes.length));
		result.put(AgentContent.SHA256_KEY, AgentContent.sha256(bytes));
		return result;
	}

	/**
	 * Makes a JSON round trip of a value, as the executor makes of its arguments, so numbers compare alike.
	 *
	 * @param value the value
	 * @return the value read back
	 */
	private static @Nonnull Object roundTrip(@Nullable Object value) {
		try {
			return Objects.requireNonNull(JSON.unmarshall(JSON.marshall(value), Map.class));
		}
		catch (Exception e) {
			throw new IllegalStateException("No JSON round trip of " + value, e);
		}
	}

	/**
	 * Returns the rows an executor call answered: a {@code find}'s or {@code query}'s page, or the rows of the grid a
	 * {@code rows} call read.
	 *
	 * @param call the call
	 * @return the rows; never {@code null}
	 */
	@SuppressWarnings("unchecked")
	private static @Nonnull List<Map<String, Object>> rows(@Nonnull RecordingEndpoint.Recorded call) {
		Map<String, Object> page = call.answer().result();
		if (page == null) {
			return List.of();
		}
		if (page.get(AgentToolNames.GRIDS_KEY) instanceof List<?> grids) {
			Object binding = call.arguments().get(AgentToolNames.BINDING_KEY);
			for (Object grid : grids) {
				if ((grid instanceof Map<?, ?> map) && (binding != null) &&
						(binding.equals(map.get(AgentToolNames.BINDING_KEY)) || binding.equals(map.get(AgentToolNames.NAME_KEY)))) {
					page = (Map<String, Object>) map;
					break;
				}
			}
		}
		return (page.get(AgentToolNames.ROWS_KEY) instanceof List<?> rows) ? (List<Map<String, Object>>) rows : List.of();
	}

	/**
	 * Indicates whether a row has some text in its description, its business key or one of its cells, as the
	 * executor's {@code Observations.contains} reads it (an independent copy: the oracle checks the executor too).
	 *
	 * @param row the row
	 * @param text the text
	 * @return {@code true} if it has
	 */
	private static boolean contains(@Nonnull Map<String, Object> row, @Nonnull String text) {
		for (String key : List.of(AgentToolNames.DESCRIPTION_KEY, Bean.BIZ_KEY)) {
			Object description = row.get(key);
			if ((description != null) && description.toString().contains(text)) {
				return true;
			}
		}
		if (row.get(AgentToolNames.VALUES_KEY) instanceof Map<?, ?> values) {
			for (Object value : values.values()) {
				if ((value != null) && value.toString().contains(text)) {
					return true;
				}
			}
		}
		return false;
	}

	/**
	 * Indicates whether a value is one of the leaves of an answer.
	 *
	 * @param answer the answer
	 * @param value the value
	 * @return {@code true} if a leaf equals it
	 */
	private static boolean holds(@Nullable Object answer, @Nullable Object value) {
		if (answer instanceof Map<?, ?> map) {
			for (Object element : map.values()) {
				if (holds(element, value)) {
					return true;
				}
			}
			return false;
		}
		if (answer instanceof List<?> list) {
			for (Object element : list) {
				if (holds(element, value)) {
					return true;
				}
			}
			return false;
		}
		return (answer != null) && (value != null) && answer.toString().equals(value.toString());
	}

	/**
	 * Collects the bizIds in an answer.
	 *
	 * @param answer the answer
	 * @param bizIds the bizIds so far
	 */
	private static void collectBizIds(@Nullable Object answer, @Nonnull Set<String> bizIds) {
		if (answer instanceof Map<?, ?> map) {
			for (Map.Entry<?, ?> entry : map.entrySet()) {
				Object value = entry.getValue();
				if ("bizId".equals(entry.getKey()) && (value instanceof String bizId)) {
					bizIds.add(bizId);
				}
				collectBizIds(value, bizIds);
			}
		}
		else if (answer instanceof List<?> list) {
			for (Object element : list) {
				collectBizIds(element, bizIds);
			}
		}
	}

	/**
	 * Records each string in a draft call's arguments that is a bizId the run saw.
	 *
	 * @param value the arguments, or a value in them
	 * @param bizIds the bizIds the run saw
	 * @param where the call
	 * @param comparison what the comparison found so far
	 */
	private static void literals(@Nullable Object value, @Nonnull Set<String> bizIds, @Nonnull String where, @Nonnull Comparison comparison) {
		if (value instanceof String text) {
			if (bizIds.contains(text)) {
				comparison.literals.add(where + " holds the bizId " + text);
			}
		}
		else if (value instanceof Map<?, ?> map) {
			for (Object element : map.values()) {
				literals(element, bizIds, where, comparison);
			}
		}
		else if (value instanceof List<?> list) {
			for (Object element : list) {
				literals(element, bizIds, where, comparison);
			}
		}
	}

	/**
	 * Groups the engine's conversation ids that are one conversation: a call's c and the c its answer gives, unless the
	 * answer opened a conversation from it.
	 *
	 * @param calls the recorded calls
	 * @return each c's parent; read through {@link #root}
	 */
	private static @Nonnull Map<String, String> conversationRoots(@Nonnull List<RecordingEndpoint.Recorded> calls) {
		Map<String, String> result = new HashMap<>();
		for (RecordingEndpoint.Recorded call : calls) {
			Map<String, Object> answer = call.answer().result();
			Object answered = (answer == null) ? null : answer.get(AgentToolNames.CONVERSATION_KEY);
			Object asked = call.arguments().get(AgentToolNames.CONVERSATION_KEY);
			if ((answer != null) && (answered instanceof String to) && (asked instanceof String from) && (! answer.containsKey(AgentToolNames.OPENED_FROM_KEY))) {
				String a = root(result, from);
				String b = root(result, to);
				if (! a.equals(b)) {
					result.put(b, a);
				}
			}
		}
		return result;
	}

	/**
	 * Returns the root of an engine c.
	 *
	 * @param parents each c's parent
	 * @param c the c
	 * @return its root
	 */
	private static @Nonnull String root(@Nonnull Map<String, String> parents, @Nonnull String c) {
		String result = c;
		String parent = parents.get(result);
		while (parent != null) {
			result = parent;
			parent = parents.get(result);
		}
		return result;
	}

	/**
	 * Returns the tools of calls.
	 *
	 * @param calls the converter's or the executor's calls
	 * @return the tools, in order
	 */
	private static @Nonnull List<String> tools(@Nonnull List<?> calls) {
		List<String> result = new ArrayList<>();
		for (Object call : calls) {
			result.add((call instanceof DraftCall draft) ? draft.tool() : ((RecordingEndpoint.Recorded) call).tool());
		}
		return result;
	}

	/**
	 * Returns the place and op-code of each step of an automation, as the executor names them.
	 *
	 * @param automation the automation
	 * @return the places, in script order
	 */
	private static @Nonnull List<String> places(@Nonnull Automation automation) {
		List<String> result = new ArrayList<>();
		Procedure before = automation.getBefore();
		if (before != null) {
			places("Before Automation", before.getSteps(), result);
		}
		for (Interaction interaction : automation.getInteractions()) {
			String name = interaction.getName();
			List<Step> steps = new ArrayList<>();
			Procedure interactionBefore = interaction.getBefore();
			if (interactionBefore != null) {
				steps.addAll(interactionBefore.getSteps());
			}
			steps.addAll(interaction.getSteps());
			places(name, steps, result);
			Procedure after = interaction.getAfter();
			if (after != null) {
				places(name + " (after)", after.getSteps(), result);
			}
		}
		Procedure after = automation.getAfter();
		if (after != null) {
			places("After Automation", after.getSteps(), result);
		}
		return result;
	}

	/**
	 * Adds the places and op-codes of a procedure's steps.
	 *
	 * @param procedure the procedure's name
	 * @param steps the steps
	 * @param places the places so far
	 */
	private static void places(@Nonnull String procedure, @Nonnull List<Step> steps, @Nonnull List<String> places) {
		for (int i = 0, l = steps.size(); i < l; i++) {
			String simpleName = steps.get(i).getClass().getSimpleName();
			places.add(procedure + " #" + (i + 1) + ' ' + Character.toLowerCase(simpleName.charAt(0)) + simpleName.substring(1));
		}
	}

	/**
	 * Reads a test classpath resource.
	 *
	 * @param name the resource's name
	 * @return its text
	 */
	private static @Nonnull String resource(@Nonnull String name) {
		try (InputStream stream = Thread.currentThread().getContextClassLoader().getResourceAsStream(name)) {
			if (stream == null) {
				throw new IllegalArgumentException(name + " is not on the test classpath");
			}
			return new String(stream.readAllBytes(), StandardCharsets.UTF_8);
		}
		catch (IOException e) {
			throw new IllegalArgumentException(name + " cannot be read", e);
		}
	}
}
