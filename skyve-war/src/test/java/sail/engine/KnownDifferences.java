package sail.engine;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;
import java.util.TreeSet;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import org.skyve.sail.engine.EngineStepResult;
import org.skyve.sail.engine.EngineStepResult.Outcome;

import jakarta.annotation.Nonnull;
import util.AbstractEngineSail.EngineRun;

/**
 * The known differences between a SAIL script's run through the agent engine and its run in a browser, and the
 * assertion that a run meets them exactly (plan_agent_mcp_2.md, layer 1). Every step of the run that does not pass
 * must be named, with why, by kind, and a pattern its reason must match, so that a different failure at the same step
 * is not taken for the named one:
 * <ul>
 * <li>a FAILED step by its interaction and number ({@link Table#step});</li>
 * <li>a NOT_SUPPORTED step by its op-code ({@link Table#opCode}), or by its interaction and number;</li>
 * <li>a VACUOUS step (a check that held after a step that did nothing, with no navigation, login or logout since) by
 * the op-code of the step that did nothing ({@link Table#after}), or by its interaction and number;</li>
 * <li>a NOT_RUN step by the step that threw and ended its procedure ({@link Table#end}), with the number of steps
 * after it that did not run.</li>
 * </ul>
 * A step not named, a named step that passes (or did not run), a name no step meets, a step that fails for another
 * cause than its name's, or a change in the count of any outcome, fails the assertion.
 */
final class KnownDifferences {
	/**
	 * The kinds of difference, as plan_agent_mcp_2.md groups them.
	 */
	enum Kind {
		/** The step has no meaning without a browser. */
		BROWSER_ONLY("browser only"),
		/** The engine does differently what the renderer does, by design or not; its oracle code was read. */
		ENGINE("engine difference"),
		/** The renderers differ from each other, so the engine cannot match both. */
		RENDERER("renderer difference"),
		/** The executor does not map a step it could: there should be none once 2c is done. */
		EXECUTOR_GAP("executor gap"),
		/** The plan leaves the step, or what it needs, out of scope. */
		OUT_OF_SCOPE("out of scope");

		/** The kind in words. */
		private final String text;

		/**
		 * @param text the kind in words
		 */
		Kind(String text) {
			this.text = text;
		}

		@Override
		public String toString() {
			return text;
		}
	}

	/**
	 * Why a step does not pass: its kind, why in words, and the pattern found in its reason.
	 *
	 * @param kind the kind
	 * @param text why, in words
	 * @param reason the pattern found in the step's reason
	 */
	record Why(@Nonnull Kind kind, @Nonnull String text, @Nonnull Pattern reason) {
		/**
		 * @param kind the kind
		 * @param text why, in words
		 * @param regex the regular expression found in the step's reason
		 */
		Why(@Nonnull Kind kind, @Nonnull String text, @Nonnull String regex) {
			this(kind, text, Pattern.compile(regex));
		}
	}

	// Out of scope (the 2c brief: name them, do not map them)

	/** navigateLink to a URL. */
	static final Why OUT_LINK = new Why(Kind.OUT_OF_SCOPE, "navigateLink to a URL", "not yet supported: navigateLink");
	/** The four JavaScript steps. */
	static final Why OUT_SCRIPT = new Why(Kind.OUT_OF_SCOPE, "JavaScript in the page (execute, executeAsync, waitFor, testScript)",
											"not yet supported: (execute|executeAsync|waitFor|testScript)");
	/** The tree, map and calendar views. */
	static final Why OUT_TREE_MAP_CALENDAR = new Why(Kind.OUT_OF_SCOPE, "a tree, map or calendar view", "not yet supported: navigate(Tree|Map|Calendar)");
	/** A tree or calendar menu item, which the agent's menu does not list. */
	static final Why MENU_TREE_CALENDAR = new Why(Kind.OUT_OF_SCOPE, "a tree, map or calendar menu item: describeSystem lists no such item",
													"not yet supported: testMenu of a (TreeItem|MapItem|CalendarItem)");
	/** Dragging rows or members into a new order. */
	static final Why OUT_MOVE = new Why(Kind.OUT_OF_SCOPE, "dragging a row or member into a new order (dataGridMove, listMembershipMove)",
										"not yet supported: (dataGridMove|listMembershipMove)");
	/** A link in a data grid row. */
	static final Why OUT_ROW_LINK = new Why(Kind.OUT_OF_SCOPE, "dataGridLink: a link in a data grid row", "not yet supported: dataGridLink");
	/** An upload action's file. */
	static final Why OUT_UPLOAD_ACTION = new Why(Kind.OUT_OF_SCOPE, "<upload action>: no tool runs an upload action (attach sets a content field only)",
													"not yet supported: upload");
	/** An upload action pressed as an action. */
	static final Why OUT_UPLOAD_ACTION_BY_ACTION = new Why(Kind.OUT_OF_SCOPE, "an upload action pressed as an action: the engine refuses it as unsupported",
															"not yet supported: by the engine \\(unsupported: \\w+ is an upload action");
	/** A download, upload, BizPort, report or print action's visible or enabled state. */
	static final Why TRANSFER_ACTION_STATE = new Why(Kind.OUT_OF_SCOPE,
														"a download, upload, BizPort, report or print action's state: the engine refuses to run one and never lists it",
														"^not yet supported: testWidget of \\w+ \\((Download|Upload|BizExport|BizImport|Report|Print)\\), which the engine never lists$");
	/** A check after an out-of-scope step that did nothing. */
	static final Why AFTER_OUT_OF_SCOPE = new Why(Kind.OUT_OF_SCOPE, "a check after an out-of-scope step that did nothing", "^step \\d+( of .+)? did nothing$");
	/** A check of the step before it, an out-of-scope step that did nothing. */
	static final Why AFTER_UNSUPPORTED = new Why(Kind.OUT_OF_SCOPE, "checks the step before it, an out-of-scope step that did nothing",
													"the step before did not run: not yet supported: (upload|navigateTree|navigateCalendar|navigateMap|navigateLink|dataGridLink|execute)");
	/** A check of what an upload action did. */
	static final Why AFTER_UPLOAD = new Why(Kind.OUT_OF_SCOPE, "checks what the upload action before it did, which no tool runs",
											"expected \\[outcome\\] to show 'Actions Upload ran'");
	/** A step in a context pushed after a link. */
	static final Why AFTER_A_LINK = new Why(Kind.OUT_OF_SCOPE, "its context was pushed after a navigateLink, which the engine does not follow",
											"was pushed without one");
	/** A check of what a row link did. */
	static final Why AFTER_A_ROW_LINK = new Why(Kind.OUT_OF_SCOPE, "checks what the dataGridLink before it did",
												"rows containing 'Run From Row ran' but found 0$|\\[rows\\] column \\[outcome\\] shows no value to keep in \\{var:outcome\\}$");
	/** A step after a row move. */
	static final Why AFTER_A_MOVE = new Why(Kind.OUT_OF_SCOPE, "names or checks a row by the order the dataGridMove before it makes",
											"has no row containing|which the pattern \\^Third does not match");
	/** A check of a membership's order after a move. */
	static final Why AFTER_A_MEMBERSHIP_MOVE = new Why(Kind.OUT_OF_SCOPE, "checks the order the listMembershipMove before it makes",
														"members to be \\[.*\\] in that order but they are");
	/** A step that uses a variable a JavaScript step keeps. */
	static final Why AFTER_A_SCRIPT = new Why(Kind.OUT_OF_SCOPE, "uses a variable the execute step before it keeps", "\\{var:executed\\} is not defined");
	/** What a job does: jobs do not run in H2. */
	static final Why NO_JOBS = new Why(Kind.OUT_OF_SCOPE, "the H2 rig runs no jobs, so the Create Users job's users and its completed-job row are not there",
										"\\[qCompletedJobs\\] has no row containing 'Create Users'$|rows containing 'Create Users' but found 0$|"
											+ "rows containing 'bulk\\w+(a@example\\.com)?' but found 0$|\\[qUsers\\] has no row containing 'bulk\\w+a@example\\.com'$");
	/** A Configuration save of startup values. */
	static final Why NO_OVERRIDE_CONFIGURATION = new Why(Kind.OUT_OF_SCOPE,
															"the H2 rig has no override configuration (UtilImpl.OVERRIDE_CONFIGURATION is null), which StartupExtension.saveConfiguration copies",
															"Cannot invoke \"java.util.Map.size\\(\\)\" because \"m\" is null");

	// Browser only

	/** A tab's visible or enabled state. */
	static final Why TAB_STATE = new Why(Kind.BROWSER_ONLY, "a tab's visible or enabled state: the engine shows every tab's fields at once",
											"not yet supported: testWidget of a tab's state");

	// Engine differences (the oracle code read is named)

	/** A lookup in an inline grid cell. */
	static final Why IN_A_CELL = new Why(Kind.ENGINE, "find searches a field's lookup, not a lookup in a grid cell (ConversationEngine.find), so a cell's lookup steps cannot run",
											"in a grid cell$|expected \\[singleSelection\\] to show 'SAIL lookup \\w+' but it shows ''$|"
												+ "rows containing 'SAIL lookup \\w+' but found 0$|\\[rows\\] has no row containing 'SAIL lookup \\w+'$");
	/** A check after a lookup in a cell that did nothing. */
	static final Why AFTER_IN_A_CELL = new Why(Kind.ENGINE, "a check after a lookup in a grid cell that did nothing", "^step \\d+( of .+)? did nothing$");
	/** A document no menu reaches. */
	static final Why NOT_IN_A_MENU = new Why(Kind.ENGINE,
												"the agent UX/UI gives no access to a document no agent menu item or role reaches (ConversationEngine.checkAccess), which a browser opens by URL",
												"security: \\w+ does not have access to \\w+ in module|notFound: There is no document");
	/** A menu item the agent UX/UI does not have, or has when the renderer's does not. */
	static final Why AGENT_MENU = new Why(Kind.ENGINE,
											"the agent's menu is the agent UX/UI's: an item with a <uxui> list without agent is not there (Tags, Snapshots), one listing agent is (Reports) (AgentDiscovery.describeSystem, ConversationEngine.checkAccess)",
											"Reports/Reports|does not offer an agent the item Tags|does not have access to (Snapshots|Tag) in|There is no query qTags");
	/** A step that needs what an item the agent's menu does not have would have made. */
	static final Why AFTER_AGENT_MENU = new Why(Kind.ENGINE, "needs the tags the Tags list (not in the agent's menu) would have made", "has no option with the label");
	/** An edit item whose document describeSystem does not list. */
	static final Why EDIT_ITEM_NOT_DESCRIBED = new Why(Kind.ENGINE,
														"describeSystem lists only the documents the user can read (AgentDiscovery.isOpenable needs canReadDocument), so an edit item of a document with no read permission (KitchenSink, UserList: _____) is not shown, though open reaches it",
														"expected the menu to show the item (Kitchen Sink|Security Admin/Users) ");
	/** A secret attribute. */
	static final Why SECRET = new Why(Kind.ENGINE, "agents never set a secret attribute (decision 73, ConversationEngine's ViewGuard): newPassword is notOnView",
										"notOnView: newPassword is not on the view");
	/** A tab a condition may stop the renderer selecting. */
	static final Why TAB_SELECT_STATE = new Why(Kind.ENGINE,
												"the observation has no tab state, so whether the renderer selects a tab a condition may disable or hide (SmartClient), or hide (PrimeFaces), is not known",
												"^not yet supported: tabSelect of tab \\[.+\\], which a condition may (disable or hide|hide), a state the engine does not observe$");
	/** A step after the user the secret password would have made. */
	static final Why AFTER_SECRET = new Why(Kind.ENGINE, "needs the user the wizard would have made with its secret password, or its sign in",
											"The user name or password is not correct|No one is signed in|has no context|has no row containing .sailgenpe1");
	/** A sign in through the endpoint. */
	static final Why NO_SIGN_IN_HISTORY = new Why(Kind.ENGINE, "a sign in through the endpoint is not a web sign in, so SecurityListener writes no Sign In History row",
													"^expected at least 1 rows but found 0$|has no row 0$");

	// List steps: the differences S7b named (docs/sail.md "Engine executor details")

	/** notEquals on a date time shown as a date. */
	static final Why NOT_ON_THE_DAY = new Why(Kind.ENGINE, "notEquals on a column filtered by the day is before it, after it or no value, "
													+ "an OR the tools' filter terms (all of which must match) cannot say",
												"^not yet supported: listGridFilter notEquals on \\[\\w+\\], a column filtered by the day$");
	/** A check of the rows the notEquals filter before it, which the engine cannot take, would have left. */
	static final Why AFTER_NOT_ON_THE_DAY = new Why(Kind.ENGINE, "checks the rows the notEquals filter before it leaves, which the engine cannot take",
													"qListGridFixtureVueAttributes\".*: expected (2 to 2 rows but found 1|at most 0 rows containing 'SAIL types \\w+ b' but found 1)$");
	/** Deselecting a list grid's row on an edit view. */
	static final Why NO_DESELECT = new Why(Kind.ENGINE, "SmartClient's Deselect clears the grid's selected id binding and runs its selected handlers, "
													+ "and the select tool takes a row to select, not none",
												"^not yet supported: listGridTool clearSelection on a list grid of an edit view: ");
	/** A check of what the deselect before it did. */
	static final Why AFTER_NO_DESELECT = new Why(Kind.ENGINE, "checks the selected id binding the clearSelection before it clears",
													"expected \\[selectedVueId\\] to show '' but it shows '[\\w-]+'$");
	/** A check that holds after the deselect, which did nothing. */
	static final Why VACUOUS_AFTER_NO_DESELECT = new Why(Kind.ENGINE, "a check after the clearSelection, which did nothing", "^step \\d+( of .+)? did nothing$");

	/** The reason the executor gives a step it does not map, before the op-code. */
	static final String NOT_YET_SUPPORTED = "not yet supported: ";
	/** The reason of a step that did not run, naming the step that threw. */
	private static final Pattern THREW = Pattern.compile("^step (\\d+) threw$");
	/** The reason of a vacuous check, naming the step that did nothing, and its procedure when it is another. */
	private static final Pattern DID_NOTHING = Pattern.compile("^step (\\d+)(?: of (.+))? did nothing$");

	/**
	 * A script's table of known differences.
	 */
	static final class Table {
		/** The NOT_SUPPORTED steps named by op-code. */
		private final Map<String, Why> byOpCode = new LinkedHashMap<>();
		/** The VACUOUS steps named by the op-code of the step that did nothing. */
		private final Map<String, Why> afterOpCode = new LinkedHashMap<>();
		/** The steps named by interaction and number. */
		private final Map<String, Why> steps = new LinkedHashMap<>();
		/** The steps that threw, and the number of steps after each that did not run. */
		private final Map<String, Integer> ends = new TreeMap<>();

		/**
		 * Names the NOT_SUPPORTED steps of an op-code.
		 *
		 * @param opCode the op-code
		 * @param why why
		 * @return this table
		 */
		@Nonnull Table opCode(@Nonnull String opCode, @Nonnull Why why) {
			byOpCode.put(opCode, why);
			return this;
		}

		/**
		 * Names the VACUOUS steps after a step of an op-code that did nothing.
		 *
		 * @param opCode the op-code of the step that did nothing
		 * @param why why
		 * @return this table
		 */
		@Nonnull Table after(@Nonnull String opCode, @Nonnull Why why) {
			afterOpCode.put(opCode, why);
			return this;
		}

		/**
		 * Names steps by their interaction and number.
		 *
		 * @param why why
		 * @param keys each step as {@code interaction #number}
		 * @return this table
		 */
		@Nonnull Table step(@Nonnull Why why, @Nonnull String... keys) {
			for (String key : keys) {
				if (steps.put(key, why) != null) {
					throw new IllegalArgumentException(key + " is named twice");
				}
			}
			return this;
		}

		/**
		 * Names a step that threw, and how many steps after it did not run.
		 *
		 * @param key the step as {@code interaction #number}
		 * @param notRun how many steps after it did not run
		 * @return this table
		 */
		@Nonnull Table end(@Nonnull String key, int notRun) {
			ends.put(key, Integer.valueOf(notRun));
			return this;
		}
	}

	/**
	 * Not to be made.
	 */
	private KnownDifferences() {
		// statics only
	}

	/**
	 * Counts a run's steps by outcome.
	 *
	 * @param run the run
	 * @return the counts, in {@link Outcome} order
	 */
	static @Nonnull List<Integer> counts(@Nonnull EngineRun run) {
		List<Integer> result = new ArrayList<>();
		for (Outcome outcome : Outcome.values()) {
			result.add(Integer.valueOf(run.steps(outcome).size()));
		}
		return result;
	}

	/**
	 * Asserts that a run meets its table of known differences exactly, and has the counts given.
	 *
	 * @param run the run
	 * @param table the table
	 * @param counts the count of each outcome, in {@link Outcome} order: PASSED, FAILED, NOT_SUPPORTED, NOT_RUN,
	 * 			VACUOUS
	 */
	static void assertKnown(@Nonnull EngineRun run, @Nonnull Table table, int... counts) {
		Map<String, String> opCodes = new HashMap<>();
		for (EngineStepResult step : run.steps()) {
			opCodes.put(step.procedure() + " #" + step.number(), step.opCode());
		}
		List<String> unnamed = new ArrayList<>();
		List<String> wrongCause = new ArrayList<>();
		Set<String> notPassing = new HashSet<>();
		Set<String> opCodesMet = new TreeSet<>();
		Set<String> afterMet = new TreeSet<>();
		Map<String, Integer> endsMet = new TreeMap<>();
		Map<Kind, Integer> byKind = new TreeMap<>();
		for (EngineStepResult step : run.steps()) {
			Outcome outcome = step.outcome();
			if (outcome == Outcome.PASSED) {
				continue;
			}
			String procedure = step.procedure();
			String key = procedure + " #" + step.number();
			String reason = String.valueOf(step.reason());
			if (outcome == Outcome.NOT_RUN) {
				Matcher threw = THREW.matcher(reason);
				if (threw.matches()) {
					endsMet.merge(procedure + " #" + threw.group(1), Integer.valueOf(1), Integer::sum);
				}
				else {
					unnamed.add(outcome + " " + key + " -- " + reason);
				}
				continue;
			}
			Why why = table.steps.get(key);
			if (why != null) {
				notPassing.add(key);
			}
			else if (outcome == Outcome.NOT_SUPPORTED) {
				String opCode = step.opCode();
				why = table.byOpCode.get(opCode);
				if (why != null) {
					opCodesMet.add(opCode);
					if (! reason.startsWith(NOT_YET_SUPPORTED + opCode)) {
						wrongCause.add(key + " is named by its op-code " + opCode + " but its reason is: " + reason);
					}
				}
			}
			else if (outcome == Outcome.VACUOUS) {
				Matcher didNothing = DID_NOTHING.matcher(reason);
				String opCode = null;
				if (didNothing.matches()) {
					String other = didNothing.group(2);
					opCode = opCodes.get(((other == null) ? procedure : other) + " #" + didNothing.group(1));
				}
				why = (opCode == null) ? null : table.afterOpCode.get(opCode);
				if (why != null) {
					afterMet.add(opCode);
				}
			}
			if (why == null) {
				unnamed.add(outcome + " " + key + ' ' + step.step() + " -- " + reason);
			}
			else {
				byKind.merge(why.kind(), Integer.valueOf(1), Integer::sum);
				if (! why.reason().matcher(reason).find()) {
					wrongCause.add(key + " is named \"" + why.text() + "\" but its reason is: " + reason);
				}
			}
		}
		List<String> stale = new ArrayList<>();
		for (String key : table.steps.keySet()) {
			if (! notPassing.contains(key)) {
				stale.add(key);
			}
		}
		List<Integer> expected = new ArrayList<>();
		for (int count : counts) {
			expected.add(Integer.valueOf(count));
		}
		assertAll(() -> assertTrue(unnamed.isEmpty(), () -> "Steps that do not pass and are not named:\n" + String.join("\n", unnamed)),
					() -> assertTrue(wrongCause.isEmpty(), () -> "Named steps that fail for another cause:\n" + String.join("\n", wrongCause)),
					() -> assertTrue(stale.isEmpty(), () -> "Named steps that pass (or did not run):\n" + String.join("\n", stale)),
					() -> assertEquals(new TreeSet<>(table.byOpCode.keySet()), opCodesMet, "The op-codes named NOT_SUPPORTED that the run meets"),
					() -> assertEquals(new TreeSet<>(table.afterOpCode.keySet()), afterMet, "The op-codes named before a VACUOUS check that the run meets"),
					() -> assertEquals(table.ends, endsMet, () -> "The steps that ended their procedure, in the run:\n" + run.table()),
					() -> assertEquals(expected, counts(run), () -> "The count of each outcome " + List.of(Outcome.values()) + " (by kind " + byKind + "):\n" + run.table()));
	}
}
