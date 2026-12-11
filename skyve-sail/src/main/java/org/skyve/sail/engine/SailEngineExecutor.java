package org.skyve.sail.engine;

import java.beans.Introspector;
import java.io.IOException;
import java.io.InputStream;
import java.time.LocalDateTime;
import java.util.ArrayList;
import java.util.Base64;
import java.util.Collections;
import java.util.EnumSet;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.Set;
import java.util.function.Supplier;

import org.opentest4j.TestAbortedException;
import org.skyve.CORE;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentConfirmation;
import org.skyve.agent.AgentQuestion;
import org.skyve.content.MimeType;
import org.skyve.dialog.Question.Button;
import org.skyve.domain.Bean;
import org.skyve.domain.messages.DomainException;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.metadata.module.ModuleImpl;
import org.skyve.impl.metadata.module.menu.CalendarItem;
import org.skyve.impl.metadata.module.menu.EditItem;
import org.skyve.impl.metadata.module.menu.LinkItem;
import org.skyve.impl.metadata.module.menu.ListItem;
import org.skyve.impl.metadata.module.menu.MapItem;
import org.skyve.impl.metadata.module.menu.TreeItem;
import org.skyve.impl.metadata.view.NoOpViewVisitor;
import org.skyve.impl.metadata.view.ViewImpl;
import org.skyve.impl.metadata.view.container.Tab;
import org.skyve.impl.metadata.view.container.form.FormItem;
import org.skyve.impl.metadata.view.widget.bound.Label;
import org.skyve.impl.metadata.view.widget.bound.ProgressBar;
import org.skyve.impl.metadata.view.widget.bound.input.CheckMembership;
import org.skyve.impl.metadata.view.widget.bound.input.Combo;
import org.skyve.impl.metadata.view.widget.bound.input.Comparison;
import org.skyve.impl.metadata.view.widget.bound.input.DefaultWidget;
import org.skyve.impl.metadata.view.widget.bound.input.InputWidget;
import org.skyve.impl.metadata.view.widget.bound.input.ListMembership;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataGrid;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataRepeater;
import org.skyve.impl.sail.execution.ContextualExecutor;
import org.skyve.impl.sail.execution.TestDataEnterViewVisitor;
import org.skyve.impl.web.service.agent.AgentContent;
import org.skyve.impl.web.service.agent.AgentRefusal;
import org.skyve.impl.web.service.agent.AgentToolNames;
import org.skyve.impl.web.service.agent.AgentValues;
import org.skyve.impl.web.service.agent.FilterOp;
import org.skyve.metadata.MetaData;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.SortDirection;
import org.skyve.metadata.controller.ImplicitActionName;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.model.Attribute.Sensitivity;
import org.skyve.metadata.model.document.Collection;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.document.DomainType;
import org.skyve.metadata.model.document.Relation;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.menu.MenuGroup;
import org.skyve.metadata.module.menu.MenuItem;
import org.skyve.metadata.module.query.MetaDataQueryDefinition;
import org.skyve.metadata.router.UxUi;
import org.skyve.metadata.sail.language.Automation;
import org.skyve.metadata.sail.language.Automation.TestStrategy;
import org.skyve.metadata.sail.language.Interaction;
import org.skyve.metadata.sail.language.Procedure;
import org.skyve.metadata.sail.language.Step;
import org.skyve.metadata.sail.execution.SailCall;
import org.skyve.metadata.sail.language.step.Call;
import org.skyve.metadata.sail.language.step.CallParameter;
import org.skyve.metadata.sail.language.step.CaptureCell;
import org.skyve.metadata.sail.language.step.CaptureStep;
import org.skyve.metadata.sail.language.step.CaptureTitle;
import org.skyve.metadata.sail.language.step.CaptureValue;
import org.skyve.metadata.sail.language.step.Comment;
import org.skyve.metadata.sail.language.step.Execute;
import org.skyve.metadata.sail.language.step.ExecuteAsync;
import org.skyve.metadata.sail.language.step.Pause;
import org.skyve.metadata.sail.language.step.TestFailure;
import org.skyve.metadata.sail.language.step.TestGridRows;
import org.skyve.metadata.sail.language.step.TestMessage;
import org.skyve.metadata.sail.language.step.TestScript;
import org.skyve.metadata.sail.language.step.TestSuccess;
import org.skyve.metadata.sail.language.step.TestValue;
import org.skyve.metadata.sail.language.step.TestWidget;
import org.skyve.metadata.sail.language.step.WaitFor;
import org.skyve.metadata.sail.language.step.context.ClearContext;
import org.skyve.metadata.sail.language.step.context.PopContext;
import org.skyve.metadata.sail.language.step.context.PushEditContext;
import org.skyve.metadata.sail.language.step.context.PushListContext;
import org.skyve.metadata.sail.language.step.interaction.DataEnter;
import org.skyve.metadata.sail.language.step.interaction.DataEnter.Match;
import org.skyve.metadata.sail.language.step.interaction.TabSelect;
import org.skyve.metadata.sail.language.step.interaction.TestDataEnter;
import org.skyve.metadata.sail.language.step.interaction.Upload;
import org.skyve.metadata.sail.language.step.interaction.actions.AbstractAction;
import org.skyve.metadata.sail.language.step.interaction.actions.Action;
import org.skyve.metadata.sail.language.step.interaction.actions.Cancel;
import org.skyve.metadata.sail.language.step.interaction.actions.Delete;
import org.skyve.metadata.sail.language.step.interaction.actions.Ok;
import org.skyve.metadata.sail.language.step.interaction.actions.Remove;
import org.skyve.metadata.sail.language.step.interaction.actions.Save;
import org.skyve.metadata.sail.language.step.interaction.actions.ZoomIn;
import org.skyve.metadata.sail.language.step.interaction.actions.ZoomOut;
import org.skyve.metadata.sail.language.step.interaction.grids.DataGridEdit;
import org.skyve.metadata.sail.language.step.interaction.grids.DataGridLink;
import org.skyve.metadata.sail.language.step.interaction.grids.DataGridMove;
import org.skyve.metadata.sail.language.step.interaction.grids.DataGridNew;
import org.skyve.metadata.sail.language.step.interaction.grids.DataGridRemove;
import org.skyve.metadata.sail.language.step.interaction.grids.DataGridSelect;
import org.skyve.metadata.sail.language.step.interaction.grids.DataGridZoom;
import org.skyve.metadata.sail.language.step.interaction.grids.GridRowStep;
import org.skyve.metadata.sail.language.step.interaction.grids.ListGridClearFilter;
import org.skyve.metadata.sail.language.step.interaction.grids.ListGridFilter;
import org.skyve.metadata.sail.language.step.interaction.grids.ListGridFilter.FilterOperator;
import org.skyve.metadata.sail.language.step.interaction.grids.ListGridNew;
import org.skyve.metadata.sail.language.step.interaction.grids.ListGridSelect;
import org.skyve.metadata.sail.language.step.interaction.grids.ListGridSort;
import org.skyve.metadata.sail.language.step.interaction.grids.ListGridTool;
import org.skyve.metadata.sail.language.step.interaction.grids.ListGridZoom;
import org.skyve.metadata.sail.language.step.interaction.grids.ListMembershipMove;
import org.skyve.metadata.sail.language.step.interaction.lookup.LookupDescriptionAutoComplete;
import org.skyve.metadata.sail.language.step.interaction.lookup.LookupDescriptionEdit;
import org.skyve.metadata.sail.language.step.interaction.lookup.LookupDescriptionNew;
import org.skyve.metadata.sail.language.step.interaction.lookup.LookupDescriptionPick;
import org.skyve.metadata.sail.language.step.interaction.navigation.CloseWindow;
import org.skyve.metadata.sail.language.step.interaction.navigation.NavigateBack;
import org.skyve.metadata.sail.language.step.interaction.navigation.NavigateCalendar;
import org.skyve.metadata.sail.language.step.interaction.navigation.NavigateEdit;
import org.skyve.metadata.sail.language.step.interaction.navigation.NavigateLink;
import org.skyve.metadata.sail.language.step.interaction.navigation.NavigateList;
import org.skyve.metadata.sail.language.step.interaction.navigation.NavigateMap;
import org.skyve.metadata.sail.language.step.interaction.navigation.NavigateMenu;
import org.skyve.metadata.sail.language.step.interaction.navigation.NavigateTree;
import org.skyve.metadata.sail.language.step.interaction.navigation.Refresh;
import org.skyve.metadata.sail.language.step.interaction.navigation.TestMenu;
import org.skyve.metadata.sail.language.step.interaction.session.Login;
import org.skyve.metadata.sail.language.step.interaction.session.Logout;
import org.skyve.metadata.sail.language.step.interaction.session.SwitchMode;
import org.skyve.metadata.view.View.ViewType;
import org.skyve.metadata.view.widget.bound.Bound;
import org.skyve.metadata.view.model.list.ListModel;
import org.skyve.sail.InterpretedWebDriverExecutor;
import org.skyve.sail.SailViewRoles;
import org.skyve.sail.call.AbstractSailCall;
import org.skyve.sail.engine.EngineStepResult.HoldAnswer;
import org.skyve.sail.engine.EngineStepResult.HoldKind;
import org.skyve.util.Binder.TargetMetaData;
import org.skyve.util.DataBuilder;
import org.skyve.util.JSON;
import org.skyve.util.OWASP;
import org.skyve.util.test.SkyveFixture.FixtureType;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Runs SAIL scripts through the agent engine, with no browser: each step becomes a call of the agent service's tools
 * through an {@link AgentEndpoint}, as an agent with a {@code write} token would make it over MCP, and each assertion is
 * checked against what the engine answered (plan_agent_mcp_2.md, 2a scope item 8 and P13). The endpoint is the engine
 * in this JVM ({@link InProcessAgentEndpoint}) unless the executor is made with another, such as one that reaches a
 * deployed server over MCP.
 *
 * <p><b>Sign in.</b> {@code <login/>} signs in through the endpoint (see {@link InProcessAgentEndpoint} for how it
 * signs in in this JVM), with the roles registered for the user with {@link #useViewRoles(SailViewRoles)}, if any. A
 * wrong password, an unknown or an inactive user fails the login, nobody is then signed in, and the engine is never
 * called. The endpoint puts back what the sign ins changed when the automation ends.
 *
 * <p><b>Contexts and conversations.</b> {@code <navigateEdit/>} opens a conversation and pushes a context for its root
 * frame. A zoom (a data grid's New or row, {@code <zoomIn/>}, a lookup's New or Edit, a list grid's New or row that
 * continues the conversation) pushes a context for the next frame of the same conversation, and {@code <zoomOut/>} or
 * {@code <remove/>} pops it. A list grid's New or row that does not continue the conversation pushes a context for the
 * root of a new conversation. {@code <ok/>}, {@code <cancel/>} and {@code <delete/>} end the conversation and pop every
 * context that is a frame of it; in a record a list grid opened in the conversation, the engine goes back to the record
 * below instead, so only the record's context is popped. An operation the engine holds for the person (a delete, or an action or value its
 * policy keeps for a person) is confirmed through {@link org.skyve.agent.AgentService#confirm}, this executor standing
 * in for the person (P13); one the engine refuses to agents ({@code notForAgents}) fails its step.
 *
 * <p><b>Values.</b> A script's display text becomes the attribute's typed value with its converter, and a typed value
 * is formatted back for {@code <testValue/>} the same way ({@link DisplayText}). Arguments and answers make a JSON round
 * trip, as they do over MCP.
 *
 * <p><b>Test strategy.</b> The loop is copied from {@link InterpretedWebDriverExecutor} (research R5.1.3: copied, not
 * extracted, so that the browser harness is untouched): {@code Assert} (or none) stops at the first failure,
 * {@code Verify} records each failure and carries on (a step that throws ends its interaction), and {@code None} makes no
 * assertion (a step that throws still fails). A step the executor does not map yet fails with
 * {@value #NOT_YET_SUPPORTED}{@code <opCode>}; under Verify the interaction then carries on with its next step, so that
 * a run shows every step that remains. The overrides that only throw {@link #notYetSupported} are those steps, and
 * carry no Javadoc of their own. {@link #getResults()} has what each step did. A check of the state the steps before it
 * left ({@code testValue}, {@code testGridRows}, {@code testWidget}) that holds after a step that did nothing (not
 * supported), with no navigation, login or logout since, is recorded {@link EngineStepResult.Outcome#VACUOUS}, not
 * passed, as it may hold only because that step did nothing.
 *
 * <p><b>Steps without a browser.</b> {@code <switchMode/>} does nothing (the engine has one UX/UI); {@code <tabSelect/>}
 * checks the tab is on the view, as the automation's renderer finds it, and fails where the observation's tab state
 * says the renderer would not select it; {@code <testMenu/>} and {@code <navigateMenu/>} read the agent's menu
 * ({@value AgentToolNames#DESCRIBE_SYSTEM}); {@code <call/>} runs a call that needs no browser; {@code <testDataEnter/>} enters
 * generated data. The steps that need a browser (a tree, map or calendar, the JavaScript steps, row and member moves,
 * row links, windows, history, pauses and upload actions) are not supported.
 *
 * <p>The engine works in the {@code agent} UX/UI, whose view is the generic one where an application has no agent view
 * (decision 54, P13); a step that names a widget only a {@code desktop} or {@code tablet} view has fails as a widget not
 * on the view.
 *
 * <p>Threading: not thread-safe; one per run, on the thread that runs the script.
 */
public final class SailEngineExecutor extends ContextualExecutor<EngineContext> {
	/** Who the audit records as having acted for the signed-in user. */
	public static final String ACTED_BY = "sail engine";
	/** The start of the reason a step the executor has no mapping for yet fails with. */
	public static final String NOT_YET_SUPPORTED = "not yet supported: ";

	/**
	 * The built-in actions that move a file or run a report, which the engine refuses to run and never lists in an
	 * observation (as {@code PolicyGate.transferKind} in skyve-web decides them; a test ties the two together).
	 */
	public static final Set<ImplicitActionName> TRANSFER_ACTIONS = Collections.unmodifiableSet(EnumSet.of(ImplicitActionName.Download,
																												ImplicitActionName.Upload,
																												ImplicitActionName.BizExport,
																												ImplicitActionName.BizImport,
																												ImplicitActionName.Report,
																												ImplicitActionName.Print));

	/** The media type a browser sends for a file whose name gives none. */
	private static final String UNKNOWN_MEDIA_TYPE = "application/octet-stream";
	/** The most times one call is confirmed for the person before the step fails: each hold after the first is a replay
	 * that reached more runs than the engine counted. */
	private static final int MAX_CONFIRMATIONS = 5;
	/** The most questions one call answers before the step fails: as many answers as a browser's request carries. */
	private static final int MAX_QUESTIONS = 20;
	/** The buttons a step that confirms chooses, the first a question has: Yes, else OK. */
	private static final List<String> AFFIRMATIVE = List.of(Button.YES.name(), Button.OK.name());
	/** The buttons a step that declines chooses, the first a question has: No, else Cancel. */
	private static final List<String> NEGATIVE = List.of(Button.NO.name(), Button.CANCEL.name());
	/** The procedure name of the automation's before steps. */
	private static final String BEFORE_AUTOMATION = "Before Automation";
	/** The procedure name of the automation's after steps. */
	private static final String AFTER_AUTOMATION = "After Automation";
	/** The refusals of what the engine cannot do yet, which fail a step as not yet supported. */
	private static final Set<String> ENGINE_GAPS = Set.of(AgentRefusal.UNSUPPORTED);
	/** The severities of a message that is an error. */
	private static final Set<String> ERRORS = Set.of("error", "fatal");
	/** The severity of a warning message, as the engine names it. */
	private static final String WARN = "warn";
	/** The severity of an information message. */
	private static final String INFO = "info";
	/** The steps that check what the step before them did, so they keep its answer. */
	private static final Set<Class<? extends Step>> CHECKS_THE_STEP_BEFORE = Set.of(TestSuccess.class, TestFailure.class, TestMessage.class, Comment.class);
	/** The steps that start a context, after which no step before them left what the checks read. */
	private static final Set<Class<? extends Step>> NEW_CONTEXT = Set.of(NavigateEdit.class, NavigateList.class, NavigateMenu.class, NavigateLink.class,
																			Login.class, Logout.class);

	/**
	 * A step that did nothing: where it is, and what a later step can put back as a browser would have left it.
	 *
	 * @param procedure its procedure's name
	 * @param number its number in its procedure, from 1
	 * @param filter a list filter's list and column (see {@link #filterKey}), which a later filter of that column of
	 * 			that list, or a clear of that list, replaces; else {@code null}
	 */
	private record DidNothing(@Nonnull String procedure, int number, @Nullable String filter) {}

	/**
	 * The steps that check the state the steps before them left, whose pass after a step that did nothing (since the
	 * latest step that starts a context) is vacuous. A check of the step before it alone (testSuccess, testFailure,
	 * testMessage) fails after a step that did nothing instead, and testMenu reads the user's menu, which no step
	 * changes.
	 */
	private static final Set<Class<? extends Step>> CHECKS = Set.of(TestValue.class, TestGridRows.class, TestWidget.class);
	/** The steps that keep addressing the cells of an inline grid row, as in PrimeFaces' executor. */
	private static final Set<Class<? extends Step>> KEEPS_INLINE_ROW = Set.of(DataEnter.class,
																				TestValue.class,
																				LookupDescriptionPick.class,
																				LookupDescriptionAutoComplete.class,
																				CaptureValue.class,
																				Comment.class,
																				TestSuccess.class,
																				TestFailure.class);

	/** The log of each step and failure. */
	private static final Logger LOGGER = LoggerFactory.getLogger(SailEngineExecutor.class);

	/** What each step did, in the order the steps ran. */
	private final List<EngineStepResult> results = new ArrayList<>();
	/** The failures recorded under Verify in this automation, in order. */
	private final List<String> failures = new ArrayList<>();
	/** What the steps that failed by throwing threw under Verify in this automation, kept as the browser loop does. */
	private final List<Throwable> thrown = new ArrayList<>();
	/** The roles each user signs in with, or {@code null} to keep the database's. */
	private @Nullable SailViewRoles viewRoles;
	/** The test strategy that replaces the automation's own, or {@code null} for the automation's. */
	private @Nullable TestStrategy strategyOverride;
	/** How the executor reaches the engine. */
	private final AgentEndpoint endpoint;
	/** Whether a login succeeded and no logout followed it. */
	private boolean signedIn;
	/** Why the latest login failed, or {@code null} if it succeeded. */
	private @Nullable String loginError;
	/** The engine's answer to the step before a check, as an MCP client reads it, or {@code null} if it made no call. */
	private @Nullable AgentAnswer lastAnswer;
	/** Why the step before a check was not yet supported, or {@code null} if it ran. */
	private @Nullable String unsupportedBefore;
	/**
	 * The steps that did nothing (not supported) and do not only read (see {@link #readsOnly}) since the latest step
	 * that starts a context ({@link #NEW_CONTEXT}), oldest first. The taint outlives its procedure, as the contexts do:
	 * an interaction's after procedure, and the next interaction, read the same view until a step opens another.
	 */
	private final List<DidNothing> didNothing = new ArrayList<>();
	/** What {@value AgentToolNames#DESCRIBE_SYSTEM} answered the signed-in user, or {@code null} until a step asks for it. */
	private @Nullable Map<String, Object> system;
	/** The inline grid row whose cells the steps address, or {@code null} when they address the view's fields. */
	private @Nullable InlineRow inlineRow;
	/** The confirmations the step being run has met and how it answered them, in the order met. */
	private final List<EngineStepResult.Hold> holds = new ArrayList<>();

	/** The procedure being run, for failure messages. */
	private @Nonnull String procedureName = BEFORE_AUTOMATION;
	/** The current step's number in its procedure, from 1. */
	private int stepNumber;
	/** The step being run, or {@code null} between steps. */
	private @Nullable Step currentStep;
	/** The step run before the current one in its procedure, or {@code null}. */
	private @Nullable Step previousStep;
	/** The step after the current one in its procedure, or {@code null}. */
	private @Nullable Step nextStep;

	/**
	 * Creates an executor that reaches the engine in this JVM ({@link InProcessAgentEndpoint}), keeping the roles the
	 * database gives each user and the automations' own test strategies.
	 */
	public SailEngineExecutor() {
		this(new InProcessAgentEndpoint());
	}

	/**
	 * Creates an executor that reaches the engine through an endpoint, keeping each user's own roles and the
	 * automations' own test strategies.
	 *
	 * @param endpoint how the executor reaches the engine; never {@code null}
	 */
	public SailEngineExecutor(@Nonnull AgentEndpoint endpoint) {
		this.endpoint = endpoint;
	}

	/**
	 * Signs each user a script signs in as in with the roles registered for it, instead of the database's.
	 *
	 * @param roles the registered roles; never {@code null}
	 */
	public final void useViewRoles(@Nonnull SailViewRoles roles) {
		viewRoles = roles;
	}

	/**
	 * Runs the automations under a test strategy other than their own, as {@code -Dsail.testStrategy} does for the
	 * browser executors.
	 *
	 * @param strategy the test strategy, or {@code null} for each automation's own
	 */
	public final void useTestStrategy(@Nullable TestStrategy strategy) {
		strategyOverride = strategy;
	}

	/**
	 * Returns what each step did, in the order the steps ran, across every automation this executor ran.
	 *
	 * @return the results; an unmodifiable view; never {@code null}
	 */
	public final @Nonnull List<EngineStepResult> getResults() {
		return Collections.unmodifiableList(results);
	}

	/**
	 * Returns the test strategy the steps run under: the override, else the automation's.
	 *
	 * @return the strategy, or {@code null} (Assert) if neither gives one
	 */
	@Override
	public @Nullable TestStrategy getTestStrategy() {
		TestStrategy result = strategyOverride;
		return (result == null) ? super.getTestStrategy() : result;
	}

	// The test strategy loop, copied from InterpretedWebDriverExecutor (R5.1.3).

	/**
	 * Runs the automation's before procedure, interactions and after procedure, applying the test strategy.
	 *
	 * @param automation the automation; never {@code null}
	 * @throws AssertionError at the first failure under Assert, or at the end under Verify when anything failed
	 * @throws TestAbortedException when a step skips the test, such as a call that needs what is not there, and nothing
	 * 			failed before it
	 */
	@Override
	public void executeAutomation(@Nonnull Automation automation) {
		initialiseAutomation(automation);
		failures.clear();
		thrown.clear();
		inlineRow = null;
		lastAnswer = null;
		unsupportedBefore = null;
		didNothing.clear();
		TestAbortedException skipped = null;
		try {
			Procedure before = automation.getBefore();
			if (before != null) {
				runSteps(BEFORE_AUTOMATION, before.getSteps(), true);
			}
			for (Interaction interaction : automation.getInteractions()) {
				executeInteraction(interaction);
			}
			Procedure after = automation.getAfter();
			if (after != null) {
				runSteps(AFTER_AUTOMATION, after.getSteps(), true);
			}
		}
		catch (TestAbortedException e) {
			// as in the browser: a failure recorded under Verify before the skip wins, and says it was then skipped
			if (failures.isEmpty()) {
				throw e;
			}
			skipped = e;
		}
		finally {
			signOut();
			clear();
		}
		if (! failures.isEmpty()) {
			StringBuilder message = new StringBuilder(256);
			message.append("SAIL automation failed with ").append(failures.size()).append(" failure(s):");
			for (String failure : failures) {
				message.append("\n  - ").append(failure);
			}
			if (skipped != null) {
				message.append("\nThen a step skipped the test, so no later step ran: ").append(skipped.getMessage());
			}
			AssertionError error = new AssertionError(message.toString());
			for (Throwable t : thrown) {
				error.addSuppressed(t);
			}
			if (skipped != null) {
				error.addSuppressed(skipped);
			}
			throw error;
		}
	}

	/**
	 * Runs the interaction's before procedure, steps and after procedure. Under Verify, the after procedure still runs
	 * when an earlier step throws, and the next interaction starts with no contexts.
	 *
	 * @param interaction the interaction; never {@code null}
	 */
	@Override
	public void executeInteraction(@Nonnull Interaction interaction) {
		String name = interaction.getName();
		LOGGER.info("Execute Interaction {}", name);
		List<Step> steps = new ArrayList<>();
		Procedure before = interaction.getBefore();
		if (before != null) {
			steps.addAll(before.getSteps());
		}
		steps.addAll(interaction.getSteps());
		boolean completed = runSteps(name, steps, false);

		Procedure after = interaction.getAfter();
		if (after != null) {
			completed = runSteps(name + " (after)", after.getSteps(), false) && completed;
		}
		if (! completed) {
			// start the next interaction with no stale contexts
			clear();
			inlineRow = null;
		}
	}

	/**
	 * Runs steps in order, recording what each did.
	 *
	 * @param name the procedure's name, for failure messages; never {@code null}
	 * @param steps the steps; never {@code null}
	 * @param halt {@code true} to stop with an error at a step that throws, whatever the strategy
	 * @return {@code true} if every step ran, {@code false} if a step threw and was recorded under Verify
	 */
	private boolean runSteps(@Nonnull String name, @Nonnull List<Step> steps, boolean halt) {
		procedureName = name;
		previousStep = null;
		for (int i = 0, l = steps.size(); i < l; i++) {
			Step step = steps.get(i);
			stepNumber = i + 1;
			currentStep = step;
			nextStep = (i + 1 < l) ? steps.get(i + 1) : null;
			int failuresBefore = failures.size();
			try {
				executeStep(step);
			}
			catch (SailFailure e) {
				// a check that failed under Assert: already described
				recordStep(step, EngineStepResult.Outcome.FAILED, e.reason);
				notRun(steps, i + 1);
				throw e;
			}
			catch (TestAbortedException e) {
				// skipped under every strategy, as in the browser: no later step runs
				recordStep(step, EngineStepResult.Outcome.NOT_RUN, "skipped the test: " + e.getMessage());
				notRun(steps, i + 1);
				throw e;
			}
			catch (NotYetSupportedException e) {
				// nothing ran, so under Verify the next step can: carry on, to show every step that remains
				unsupported(e, step, steps, i, halt);
				previousStep = step;
				continue;
			}
			catch (Throwable t) { // NOSONAR java:S1181 any step failure, including assertion errors, is a SAIL failure
				threw(t, step, steps, i, halt);
				return false;
			}
			putBack(step);
			recordChecked(step, failuresBefore);
			if (NEW_CONTEXT.contains(step.getClass())) {
				// what the steps before it left behind is no longer what the checks read
				didNothing.clear();
			}
			previousStep = step;
		}
		return true;
	}

	/**
	 * Executes a step. Each step that is not a check first forgets the answer and the unsupported step before it, as a
	 * check reads what the step before it did, and only that.
	 *
	 * @param step the step; never {@code null}
	 */
	private void executeStep(@Nonnull Step step) {
		startingStep(step);
		holds.clear();
		if (! CHECKS_THE_STEP_BEFORE.contains(step.getClass())) {
			lastAnswer = null;
			unsupportedBefore = null;
		}
		step.execute(this);
	}

	/**
	 * Records a step the executor does not map yet. Under Verify (unless halting) the failure is kept and the run
	 * carries on; otherwise the steps after it do not run, and the run stops.
	 *
	 * @param e the exception; never {@code null}
	 * @param step the step; never {@code null}
	 * @param steps the procedure's steps; never {@code null}
	 * @param i the step's position from 0
	 * @param halt {@code true} to stop whatever the strategy
	 * @throws SailFailure unless the run carries on
	 */
	private void unsupported(@Nonnull NotYetSupportedException e, @Nonnull Step step, @Nonnull List<Step> steps, int i, boolean halt) {
		String reason = Objects.requireNonNull(e.getMessage());
		recordStep(step, EngineStepResult.Outcome.NOT_SUPPORTED, reason);
		unsupportedBefore = reason;
		if (! readsOnly(step)) {
			didNothing.add(new DidNothing(procedureName, stepNumber, (step instanceof ListGridFilter filter) ? filterKey(filter) : null));
		}
		String failure = failureMessage(reason);
		if (carriesOn(halt)) {
			failures.add(failure);
			LOGGER.info("FAILED: {}", failure);
			return;
		}
		notRun(steps, i + 1);
		throw new SailFailure(failure, reason, e);
	}

	/**
	 * Indicates whether a step only reads (a check, a capture, a comment or a pause), so that when it does nothing the
	 * state the checks after it read is as a browser would leave it, and they are not vacuous. (A tab select, which
	 * changes nothing the engine answers, is never left undone: it passes or fails as the renderer would.)
	 *
	 * @param step the step; never {@code null}
	 * @return {@code true} if it only reads
	 */
	private static boolean readsOnly(@Nonnull Step step) {
		Class<? extends Step> type = step.getClass();
		return CHECKS_THE_STEP_BEFORE.contains(type) || CHECKS.contains(type) || (step instanceof CaptureStep) ||
				(step instanceof TestMenu) || (step instanceof TestScript) || (step instanceof Pause);
	}

	/**
	 * Forgets the list filters that did nothing which a step that ran puts back as a browser would have left them: a
	 * filter of the same column of the same list replaces one, and a clear of the list clears them all. The list is then
	 * as a browser's, so a check after it is not vacuous because of them.
	 *
	 * @param step the step that ran; never {@code null}
	 */
	private void putBack(@Nonnull Step step) {
		if (step instanceof ListGridFilter filter) {
			String key = filterKey(filter);
			didNothing.removeIf(nothing -> key.equals(nothing.filter()));
		}
		else if (step instanceof ListGridClearFilter clear) {
			String list = filteredList(clear.getQueryName(), clear.getDocumentName(), clear.getModelName());
			didNothing.removeIf(nothing -> {
				String filter = nothing.filter();
				return (filter != null) && filter.startsWith(list);
			});
		}
	}

	/**
	 * Returns the key of a list filter's list and column, for {@link #didNothing}.
	 *
	 * @param filter the filter; never {@code null}
	 * @return the key; never {@code null}
	 */
	private static @Nonnull String filterKey(@Nonnull ListGridFilter filter) {
		return filteredList(filter.getQueryName(), filter.getDocumentName(), filter.getModelName()) + filter.getColumn();
	}

	/**
	 * Returns the start of the keys of a list's filters, for {@link #didNothing}: the list as the step names it.
	 *
	 * @param queryName the step's query, or {@code null}
	 * @param documentName the step's document, or {@code null}
	 * @param modelName the step's model, or {@code null}
	 * @return the start of the keys; never {@code null}
	 */
	private static @Nonnull String filteredList(@Nullable String queryName, @Nullable String documentName, @Nullable String modelName) {
		return queryName + "/" + documentName + "/" + modelName + ":";
	}

	/**
	 * Records a step that threw, and the steps after it in its procedure as not run. Under Verify (unless halting) the
	 * failure and its cause are kept and only the interaction ends; otherwise the run stops.
	 *
	 * @param t what the step threw; never {@code null}
	 * @param step the step; never {@code null}
	 * @param steps the procedure's steps; never {@code null}
	 * @param i the step's position from 0
	 * @param halt {@code true} to stop whatever the strategy
	 * @throws SailFailure unless only the interaction ends
	 */
	private void threw(@Nonnull Throwable t, @Nonnull Step step, @Nonnull List<Step> steps, int i, boolean halt) {
		String reason = reason(t);
		recordStep(step, EngineStepResult.Outcome.FAILED, reason);
		notRun(steps, i + 1);
		String failure = failureMessage(reason);
		if (carriesOn(halt)) {
			failures.add(failure);
			thrown.add(t);
			LOGGER.info("FAILED: {}", failure);
			return;
		}
		throw new SailFailure(failure, reason, t);
	}

	/**
	 * Decides whether a failed step lets the run carry on: under Verify, unless halting.
	 *
	 * @param halt {@code true} to stop whatever the strategy
	 * @return {@code true} to carry on
	 */
	private boolean carriesOn(boolean halt) {
		return (! halt) && (TestStrategy.Verify == getTestStrategy());
	}

	/**
	 * Records a step that ran to its end: failed if a check of it recorded a failure (under Verify); vacuous if it is a
	 * check that held after a step that did nothing (see {@link #didNothing}), as it may hold only because that step did
	 * nothing; else passed.
	 *
	 * @param step the step; never {@code null}
	 * @param failuresBefore how many failures were recorded before it
	 */
	private void recordChecked(@Nonnull Step step, int failuresBefore) {
		int failuresAfter = failures.size();
		if (failuresAfter > failuresBefore) {
			recordStep(step, EngineStepResult.Outcome.FAILED, failures.get(failuresAfter - 1));
		}
		else if ((! didNothing.isEmpty()) && CHECKS.contains(step.getClass())) {
			DidNothing latest = didNothing.get(didNothing.size() - 1);
			String where = latest.procedure().equals(procedureName) ? "" : " of " + latest.procedure();
			recordStep(step, EngineStepResult.Outcome.VACUOUS, "step " + latest.number() + where + " did nothing");
		}
		else {
			recordStep(step, EngineStepResult.Outcome.PASSED, null);
		}
	}

	/**
	 * Records what a step of the current procedure did, with the confirmations it met.
	 *
	 * @param step the step; never {@code null}
	 * @param outcome what it did; never {@code null}
	 * @param reason why it failed, or {@code null}
	 */
	private void recordStep(@Nonnull Step step, @Nonnull EngineStepResult.Outcome outcome, @Nullable String reason) {
		results.add(new EngineStepResult(procedureName, stepNumber, opCode(step), InterpretedWebDriverExecutor.describe(step), outcome, reason, List.copyOf(holds)));
	}

	/**
	 * Records the steps of the current procedure from a position on as not run.
	 *
	 * @param steps the procedure's steps; never {@code null}
	 * @param from the position of the first step not run, from 0
	 */
	private void notRun(@Nonnull List<Step> steps, int from) {
		for (int i = from, l = steps.size(); i < l; i++) {
			Step step = steps.get(i);
			results.add(new EngineStepResult(procedureName,
												i + 1,
												opCode(step),
												InterpretedWebDriverExecutor.describe(step),
												EngineStepResult.Outcome.NOT_RUN,
												"step " + stepNumber + " threw",
												List.of()));
		}
	}

	/**
	 * Applies the test strategy to an assertion: under Assert (or no strategy) a false condition throws; under Verify
	 * it is recorded and the step carries on; under None nothing is checked.
	 *
	 * @param condition {@code true} if the assertion holds
	 * @param reason describes the failure; called only when the condition is false
	 * @throws AssertionError under Assert when the condition is false
	 */
	private void check(boolean condition, @Nonnull Supplier<String> reason) {
		if (condition || isNoneStrategy()) {
			return;
		}
		String why = reason.get();
		String failure = failureMessage(why);
		if (TestStrategy.Verify == getTestStrategy()) {
			failures.add(failure);
			LOGGER.info("FAILED: {}", failure);
		}
		else {
			throw new SailFailure(failure, why, null);
		}
	}

	/**
	 * Indicates whether the automation makes no assertions: as in a browser, a check step under None does no work, so
	 * it neither reads the view nor fails for what it would have checked.
	 *
	 * @return {@code true} for the None test strategy
	 */
	private boolean isNoneStrategy() {
		return TestStrategy.None == getTestStrategy();
	}

	/**
	 * Ends the inline row before a step that does not address its cells, as PrimeFaces' executor does.
	 *
	 * @param step the step about to run; never {@code null}
	 */
	private void startingStep(@Nonnull Step step) {
		if ((inlineRow != null) && (! KEEPS_INLINE_ROW.contains(step.getClass()))) {
			inlineRow = null;
		}
	}

	/**
	 * Builds a failure message naming the procedure, the step and the reason.
	 *
	 * @param reason what went wrong; never {@code null}
	 * @return the message; never {@code null}
	 */
	private @Nonnull String failureMessage(@Nonnull String reason) {
		StringBuilder result = new StringBuilder(128);
		result.append("Interaction \"").append(procedureName).append("\" step ").append(stepNumber);
		Step step = currentStep;
		if (step != null) {
			result.append(' ').append(InterpretedWebDriverExecutor.describe(step));
		}
		return result.append(": ").append(reason).toString();
	}

	/**
	 * Describes a throwable as its simple class name and the first line of its message.
	 *
	 * @param t the throwable; never {@code null}
	 * @return the description; never {@code null}
	 */
	private static @Nonnull String reason(@Nonnull Throwable t) {
		String message = t.getMessage();
		if (message == null) {
			message = "";
		}
		else {
			int newline = message.indexOf('\n');
			if (newline > 0) {
				message = message.substring(0, newline);
			}
			message = message.trim();
		}
		return t.getClass().getSimpleName() + (message.isEmpty() ? "" : ": " + message);
	}

	/**
	 * Returns a step's op-code, as SAIL XML names it, such as {@code dataEnter}.
	 *
	 * @param step the step; never {@code null}
	 * @return the op-code; never {@code null}
	 */
	private static @Nonnull String opCode(@Nonnull Step step) {
		return Introspector.decapitalize(step.getClass().getSimpleName());
	}

	/**
	 * Makes the exception that fails a step the executor has no mapping for yet.
	 *
	 * @param step the step; never {@code null}
	 * @return the exception to throw; never {@code null}
	 */
	private static @Nonnull NotYetSupportedException notYetSupported(@Nonnull Step step) {
		return new NotYetSupportedException(NOT_YET_SUPPORTED + opCode(step));
	}

	/**
	 * Signs in through the endpoint, with the roles registered for the user, if any. A failed sign in fails the step,
	 * unless the next step is a {@code <testFailure/>}, which then asserts that it failed.
	 *
	 * @param login the step; never {@code null}
	 * @throws IllegalStateException if the sign in fails and the next step is not a {@code <testFailure/>}
	 */
	@Override
	public void executeLogin(@Nonnull Login login) {
		String customerName = login.getCustomer();
		if (customerName != null) {
			customerName = substituteTokens(customerName);
		}
		String scriptUserName = login.getUser();
		String userName = substituteTokens(scriptUserName);
		String password = substituteTokens(login.getPassword());
		SailViewRoles roles = viewRoles;
		List<String> roleNames = (roles == null) ? null : roles.roleNames(scriptUserName, userName);

		signedIn = false;
		lastAnswer = null;
		loginError = null;
		system = null;
		String refusal = endpoint.signIn(customerName, userName, password, roleNames);
		if (refusal != null) {
			loginError = refusal;
			if ((! (nextStep instanceof TestFailure)) && (! isNoneStrategy())) {
				throw new IllegalStateException(String.format("Login as %s failed: %s", userName, loginError));
			}
			return;
		}
		signedIn = true;
	}

	/**
	 * Signs out: the agent is forgotten, its conversations are left to expire, and the contexts are cleared.
	 *
	 * @param logout the step; never {@code null}
	 */
	@Override
	public void executeLogout(@Nonnull Logout logout) {
		signedIn = false;
		system = null;
		endpoint.signOut();
		lastAnswer = null;
		clear();
	}

	/**
	 * Forgets the agent, and has the endpoint put back what the sign ins changed.
	 */
	private void signOut() {
		signedIn = false;
		loginError = null;
		system = null;
		endpoint.endAutomation();
	}

	/**
	 * Does nothing: a browser's switch changes only the renderer that shows the views, and the engine has one, the
	 * {@code agent} UX/UI, whatever the script's {@code uxui}. No data and nothing the engine answers changes.
	 *
	 * @param switchMode the step; never {@code null}
	 */
	@Override
	public void executeSwitchMode(@Nonnull SwitchMode switchMode) {
		// the engine shows every script the agent UX/UI: there is no renderer to switch
	}

	/**
	 * Pushes a list context, which no engine call opens: a list's steps query it.
	 *
	 * @param push the step; never {@code null}
	 */
	@Override
	public void executePushListContext(@Nonnull PushListContext push) {
		push(newContext(push, new EngineContext()));
	}

	/**
	 * Pushes an edit context. When it names the document of the view showing (the current context's), it is that view:
	 * it shares the current context's conversation and frame. Otherwise, as a script pushes one after a step the
	 * executor cannot follow (such as a link), it is not a frame of any conversation, and the steps that need one fail
	 * until a step opens a record.
	 *
	 * @param push the step; never {@code null}
	 */
	@Override
	public void executePushEditContext(@Nonnull PushEditContext push) {
		EngineContext pushed = newContext(push, new EngineContext());
		EngineContext showing = peek();
		if (showing != null) {
			EngineContext.Conversation conversation = showing.getConversation();
			if ((conversation != null) &&
					(showing.getViewType() != ViewType.list) &&
					Objects.equals(showing.getModuleName(), pushed.getModuleName()) &&
					Objects.equals(showing.getDocumentName(), pushed.getDocumentName())) {
				pushed.frame(conversation, showing.getDepth());
			}
		}
		push(pushed);
	}

	/**
	 * Pops the current context.
	 *
	 * @param pop the step; never {@code null}
	 */
	@Override
	public void executePopContext(@Nonnull PopContext pop) {
		pop();
	}

	/**
	 * Clears every context.
	 *
	 * @param clear the step; never {@code null}
	 */
	@Override
	public void executeClearContext(@Nonnull ClearContext clear) {
		clear();
	}

	/**
	 * Pushes a list context for the list; the engine is asked for its rows when a step reads them.
	 *
	 * @param list the step; never {@code null}
	 */
	@Override
	public void executeNavigateList(@Nonnull NavigateList list) {
		PushListContext push = new PushListContext();
		push.setModuleName(list.getModuleName());
		push.setDocumentName(list.getDocumentName());
		push.setQueryName(list.getQueryName());
		push.setModelName(list.getModelName());
		executePushListContext(push);
	}

	/**
	 * Opens a new record, or the record with the {@code bizId} (its tokens substituted), in a new conversation, and
	 * pushes a context for its root frame.
	 *
	 * @param edit the step; never {@code null}
	 */
	@Override
	public void executeNavigateEdit(@Nonnull NavigateEdit edit) {
		String moduleName = edit.getModuleName();
		String documentName = edit.getDocumentName();
		PushEditContext push = new PushEditContext();
		push.setModuleName(moduleName);
		push.setDocumentName(documentName);
		EngineContext context = newContext(push, new EngineContext());
		push(context);

		Map<String, Object> arguments = new LinkedHashMap<>();
		arguments.put(AgentToolNames.MODULE_KEY, moduleName);
		arguments.put(AgentToolNames.DOCUMENT_KEY, documentName);
		String bizId = edit.getBizId();
		if (bizId != null) {
			arguments.put(Bean.DOCUMENT_ID, substituteTokens(bizId));
		}
		Map<String, Object> observation = result(call(AgentToolNames.OPEN, arguments));
		if (observation != null) {
			context.frame(new EngineContext.Conversation(c(observation), observation), 0);
		}
	}

	@Override
	public void executeNavigateTree(@Nonnull NavigateTree tree) {
		throw notYetSupported(tree);
	}

	@Override
	public void executeNavigateMap(@Nonnull NavigateMap map) {
		throw notYetSupported(map);
	}

	@Override
	public void executeNavigateCalendar(@Nonnull NavigateCalendar calendar) {
		throw notYetSupported(calendar);
	}

	@Override
	public void executeNavigateLink(@Nonnull NavigateLink link) {
		throw notYetSupported(link);
	}

	@Override
	public void executeNavigateBack(@Nonnull NavigateBack back) {
		throw notYetSupported(back);
	}

	@Override
	public void executeRefresh(@Nonnull Refresh refresh) {
		throw notYetSupported(refresh);
	}

	@Override
	public void executeCloseWindow(@Nonnull CloseWindow close) {
		throw notYetSupported(close);
	}

	/**
	 * Follows a module's menu item, found in the module's menu metadata by its path of names or labels: a list item
	 * pushes a list context, as {@code <navigateList/>} does, and an edit item opens a new record, as
	 * {@code <navigateEdit/>} does. The item must be one the user's menu offers an agent ({@value AgentToolNames#DESCRIBE_SYSTEM}'s
	 * lists and edit items, which leave out what the {@code agent} UX/UI does not give the user), as a browser can
	 * follow only an item its menu shows; the tools check the user's access again when they read a list or open a
	 * record. A tree, map, calendar or link item has no meaning without a browser, and a group only opens in a
	 * browser's menu: each fails as not yet supported.
	 *
	 * @param menu the step; never {@code null}
	 * @throws IllegalStateException if the module's menu has no such item, or the user's menu does not offer it
	 */
	@Override
	public void executeNavigateMenu(@Nonnull NavigateMenu menu) {
		String moduleName = menu.getModuleName();
		String itemName = menu.getItemName();
		MenuPath path = menuItem(moduleName, itemName);
		if (path == null) {
			throw new IllegalStateException(String.format("<navigateMenu/> module %s has no menu item %s", moduleName, itemName));
		}
		MenuItem item = path.item();
		if (isBrowserOnly(item)) {
			throw new NotYetSupportedException(NOT_YET_SUPPORTED + "navigateMenu to a " + item.getClass().getSimpleName());
		}
		if (item instanceof MenuGroup) {
			// a browser opens the group in its menu, which shows nothing else and changes no data
			throw new NotYetSupportedException(NOT_YET_SUPPORTED + "navigateMenu to a menu group, which only opens the group in a browser's menu");
		}
		if (! offers(moduleName, path)) {
			throw new IllegalStateException(String.format("The menu of %s does not offer an agent the item %s of module %s", signedInName(), itemName, moduleName));
		}
		if (item instanceof ListItem listItem) {
			PushListContext push = new PushListContext();
			push.setModuleName(moduleName);
			push.setDocumentName(listItem.getDocumentName());
			push.setQueryName(listItem.getQueryName());
			push.setModelName(listItem.getModelName());
			executePushListContext(push);
			return;
		}
		EditItem editItem = (EditItem) item;
		NavigateEdit edit = new NavigateEdit();
		edit.setModuleName(moduleName);
		edit.setDocumentName(Objects.requireNonNull(editItem.getDocumentName(), "The edit menu item has no document"));
		executeNavigateEdit(edit);
	}

	/**
	 * Indicates whether a menu item has no meaning without a browser: a tree, map, calendar or link.
	 *
	 * @param item the item; never {@code null}
	 * @return {@code true} if it has none
	 */
	private static boolean isBrowserOnly(@Nonnull MenuItem item) {
		return (item instanceof TreeItem) || (item instanceof MapItem) || (item instanceof CalendarItem) || (item instanceof LinkItem);
	}

	/**
	 * A menu item, and the labels of the groups it is in, outermost first, joined as {@value AgentToolNames#DESCRIBE_SYSTEM} joins
	 * them.
	 *
	 * @param item the item; never {@code null}
	 * @param groups the groups' labels joined with {@code " / "}, or {@code null} at the top of the menu
	 */
	private record MenuPath(@Nonnull MenuItem item, @Nullable String groups) {}

	/**
	 * Finds a menu item by its path of names or localised names, separated by {@code /}, as the browser executors do.
	 *
	 * @param moduleName the module; never {@code null}
	 * @param itemPath the item's path; never {@code null}
	 * @return the item and its groups, or {@code null} if the module's menu has none on the path
	 */
	private static @Nullable MenuPath menuItem(@Nonnull String moduleName, @Nonnull String itemPath) {
		List<MenuItem> items = customer().getModule(moduleName).getMenu().getItems();
		MenuItem result = null;
		String groups = null;
		for (String part : itemPath.split("/")) {
			String name = part.trim();
			if (result instanceof MenuGroup group) {
				items = group.getItems();
				String label = group.getLocalisedName();
				groups = (groups == null) ? label : groups + " / " + label;
			}
			else if (result != null) {
				return null;
			}
			result = named(items, name);
			if (result == null) {
				return null;
			}
		}
		return (result == null) ? null : new MenuPath(result, groups);
	}

	/**
	 * Returns the first of some menu items with a name or localised name.
	 *
	 * @param items the items; never {@code null}
	 * @param name the name; never {@code null}
	 * @return the item, or {@code null} if none has the name
	 */
	private static @Nullable MenuItem named(@Nonnull List<MenuItem> items, @Nonnull String name) {
		for (MenuItem candidate : items) {
			if (name.equals(candidate.getName()) || name.equals(candidate.getLocalisedName())) {
				return candidate;
			}
		}
		return null;
	}

	/**
	 * Indicates whether the user's menu offers an agent a list or edit item: {@value AgentToolNames#DESCRIBE_SYSTEM} lists a list or
	 * edit item of the module with the item's label, groups, and query, document or model (see {@link #names}). A
	 * group is offered when an item in it is, as a browser's menu shows a group that has an item for the user.
	 *
	 * @param moduleName the module; never {@code null}
	 * @param path the menu item and its groups; never {@code null}
	 * @return {@code true} if it is offered
	 */
	private boolean offers(@Nonnull String moduleName, @Nonnull MenuPath path) {
		Map<String, Object> module = systemModule(moduleName);
		if (module == null) {
			return false;
		}
		MenuItem item = path.item();
		String label = item.getLocalisedName();
		String groups = path.groups();
		if (item instanceof MenuGroup group) {
			String inner = (groups == null) ? label : groups + " / " + label;
			for (MenuItem child : group.getItems()) {
				if (offers(moduleName, new MenuPath(child, inner))) {
					return true;
				}
			}
			return false;
		}
		for (Map<String, Object> entry : Observations.list(module, (item instanceof ListItem) ? AgentToolNames.LISTS_KEY : AgentToolNames.EDITS_KEY)) {
			if (Objects.equals(label, entry.get(AgentToolNames.TITLE_KEY)) && Objects.equals(groups, entry.get(AgentToolNames.PATH_KEY)) && names(item, entry)) {
				return true;
			}
		}
		return false;
	}

	/**
	 * Indicates whether an entry of {@value AgentToolNames#DESCRIBE_SYSTEM}'s lists or edit items names what a menu item does: a list
	 * of a model by its document and model, of a query by its query, and of a document by its document alone; an edit
	 * item by its document.
	 *
	 * @param item the list or edit item; never {@code null}
	 * @param entry the entry; never {@code null}
	 * @return {@code true} if it names it
	 */
	private static boolean names(@Nonnull MenuItem item, @Nonnull Map<String, Object> entry) {
		Object document = entry.get(AgentToolNames.DOCUMENT_KEY);
		if (item instanceof ListItem list) {
			String modelName = list.getModelName();
			String queryName = list.getQueryName();
			if (modelName != null) {
				return modelName.equals(entry.get(AgentToolNames.MODEL_KEY)) && Objects.equals(list.getDocumentName(), document);
			}
			if (queryName != null) {
				return queryName.equals(entry.get(AgentToolNames.QUERY));
			}
			return Objects.equals(list.getDocumentName(), document) && (! entry.containsKey(AgentToolNames.QUERY)) && (! entry.containsKey(AgentToolNames.MODEL_KEY));
		}
		return (item instanceof EditItem edit) && Objects.equals(edit.getDocumentName(), document);
	}

	/**
	 * Returns a module as {@value AgentToolNames#DESCRIBE_SYSTEM} describes it to the signed-in user, asking the engine once for each
	 * sign in.
	 *
	 * @param moduleName the module; never {@code null}
	 * @return the module, or {@code null} if the user cannot see it
	 * @throws IllegalStateException if the engine refuses
	 */
	private @Nullable Map<String, Object> systemModule(@Nonnull String moduleName) {
		Map<String, Object> described = system;
		if (described == null) {
			AgentAnswer answer = call(AgentToolNames.DESCRIBE_SYSTEM, new LinkedHashMap<>());
			described = answer.result();
			if (described == null) {
				throw new IllegalStateException("The engine refused to describe the system: " + describeAnswer(answer));
			}
			system = described;
		}
		return Observations.entry(described, AgentToolNames.MODULES_KEY, AgentToolNames.NAME_KEY, moduleName);
	}

	/**
	 * Returns the signed-in user's name, for a failure message.
	 *
	 * @return the name; never {@code null}
	 */
	private @Nonnull String signedInName() {
		Map<String, Object> described = system;
		Object user = (described == null) ? null : described.get(AgentToolNames.USER_KEY);
		Object name = (user instanceof Map<?, ?> map) ? map.get(AgentToolNames.NAME_KEY) : null;
		return (name == null) ? "the user" : name.toString();
	}

	/**
	 * Asserts that the user's menu shows the module, or an item of it, or does not ({@code present="false"}), as an
	 * agent's menu has them ({@value AgentToolNames#DESCRIBE_SYSTEM}, which leaves out what the {@code agent} UX/UI does not give the
	 * user): a module is shown when it is described; a list or edit item when it is one of the module's lists or edit
	 * items, and a group when an item in it is (see {@link #offers}). As in a browser, under None it does nothing, and
	 * a module or item the menu metadata does not have fails the step whether or not it is expected. A tree, map,
	 * calendar or link item, which the engine does not navigate (the agent's menu lists a tree item with the lists, and
	 * no map, calendar or link item), fails as not yet supported.
	 *
	 * @param test the step; never {@code null}
	 * @throws IllegalStateException if the module's menu has no such item
	 */
	@Override
	public void executeTestMenu(@Nonnull TestMenu test) {
		String moduleName = test.getModuleName();
		String itemName = test.getItemName();
		if (isNoneStrategy()) {
			return;
		}
		boolean present = ! Boolean.FALSE.equals(test.getPresent());
		// as in the browser, a module the metadata does not have fails (getModule throws), and so does an item
		customer().getModule(moduleName);
		MenuPath path = (itemName == null) ? null : menuItem(moduleName, itemName);
		if ((itemName != null) && (path == null)) {
			throw new IllegalStateException(String.format("<testMenu/> module %s has no menu item %s", moduleName, itemName));
		}
		MenuItem item = (path == null) ? null : path.item();
		if ((item != null) && isBrowserOnly(item)) {
			throw new NotYetSupportedException(NOT_YET_SUPPORTED + "testMenu of a " + item.getClass().getSimpleName() + ", which the agent's menu does not list");
		}
		boolean shown = (path == null) ? (systemModule(moduleName) != null) : offers(moduleName, path);
		String what = (itemName == null) ? "module " + moduleName : "item " + itemName + " of module " + moduleName;
		check(shown == present, () -> String.format("expected the menu %s the %s but it does%s", present ? "to show" : "not to show", what, shown ? "" : " not"));
	}

	/**
	 * Selects a tab as the automation's renderer would, and does nothing else: the engine shows the fields of every tab
	 * at once, so selecting one changes nothing it answers, and no data. The path is read as that renderer's executor
	 * reads it, and a tab it would not find on the view at all fails as there (see {@link #requireTab}). Whether the
	 * renderer would select the tab is decided from the observation's {@value AgentToolNames#TABS_KEY}, which lists the
	 * visible tabs, each disabled one marked, and the step fails as the renderer's executor fails it:
	 * <ul>
	 * <li>SmartClient ({@code SmartClientInterpretedWebDriverExecutor.executeTabSelect}) clicks each title of the path in
	 * turn. The engine reads the first visible tab of the title in view order; SmartClient's helper takes the first one
	 * shown in TabSet order ({@code smartclient-sail.js} {@code tabs} and {@code pick}, an outer tab set's tabs before an
	 * inner one's), so they differ only for a title shared across nesting levels. A tab hidden by its own condition is
	 * removed from its tab bar, so its wait fails with an {@link IllegalStateException} ({@code SmartClientSelenide.require}
	 * and {@code requireShown}); a tab under a hidden tab pane, tab or box is reported hidden the same way, whatever its
	 * disabled state (a browser may instead find its button and fail it as disabled: FAILED either way). A disabled tab is
	 * not clicked ({@code SmartClientSelenide.tab}, which reads SmartClient's {@code isDisabled}, true under a disabled
	 * tab pane or tab), and the executor throws a {@link DomainException} "Tab [path] not selected".</li>
	 * <li>PrimeFaces ({@code PrimeFacesInterpretedWebDriverExecutor.executeTabSelect}) clicks the header of a tab with
	 * the path as its title. A hidden tab is not rendered, so with none shown the step throws a {@link DomainException}
	 * "Tab not selected"; a disabled tab's header is still there and is clicked, so the step passes
	 * ({@code PrimeFacesSelenide.tab}).</li>
	 * </ul>
	 * The engine has no selected tab: a tab under another tab counts as shown when the conditions show it, as a script
	 * selects the outer tab first.
	 *
	 * @param tabSelect the step; never {@code null}
	 * @throws MetaDataException if the renderer's executor would not find the tab
	 * @throws IllegalStateException if SmartClient would not find a hidden tab of the path shown
	 * @throws DomainException if SmartClient would not select a disabled tab of the path, or PrimeFaces finds no shown
	 * 			tab
	 */
	@Override
	public void executeTabSelect(@Nonnull TabSelect tabSelect) {
		boolean smartClient = UxUi.DESKTOP_NAME.equals(getCurrentUxUi());
		String path = tabSelect.getTabPath();
		EngineContext context = editContext(tabSelect);
		Set<String> onView = TabFinder.titles(context);
		if (! smartClient) {
			requireTab(context, onView, path, path, path, "tabSelect");
			if (tabsTitled(shownTabs(context, tabSelect), path).isEmpty()) {
				throw new DomainException("Tab not selected");
			}
			return;
		}
		List<Map<String, Object>> shown = null;
		StringBuilder prefix = new StringBuilder(path.length());
		for (String title : path.split("::")) {
			if (! prefix.isEmpty()) {
				prefix.append("::");
			}
			prefix.append(title);
			requireTab(context, onView, title, path, prefix.toString(), "tabSelect");
			if (shown == null) {
				shown = shownTabs(context, tabSelect);
			}
			List<Map<String, Object>> titled = tabsTitled(shown, title);
			if (titled.isEmpty()) {
				throw new IllegalStateException(String.format("The tab [%s] is on the view but not shown (hidden)", prefix));
			}
			if (Boolean.TRUE.equals(titled.get(0).get(AgentToolNames.DISABLED_KEY))) {
				throw new DomainException("Tab [" + prefix + "] not selected");
			}
		}
	}

	/**
	 * Requires the {@code agent} UX/UI's edit view of a context to have a tab with a title, as the automation's renderer
	 * registers the view's tabs: by localised title, wherever the tab is (SmartClient's {@code SmartClientSAILViewVisitor}
	 * registers a nested tab under its own title too, and its executor falls back to it; PrimeFaces'
	 * {@code ComponentCollectingComponentBuilder} registers each tab by its title only). A hidden tab is on the view.
	 *
	 * @param context the context; never {@code null}
	 * @param onView the localised titles of the view's tabs ({@link TabFinder#titles}); never {@code null}
	 * @param title the title to find; never {@code null}
	 * @param path the tab's path, as the step gives it, for the failure; never {@code null}
	 * @param prefix the path up to the title, for the failure; never {@code null}
	 * @param opCode the step's name, for the failure; never {@code null}
	 * @throws MetaDataException if no tab of the view has the title
	 */
	private static void requireTab(@Nonnull EngineContext context,
									@Nonnull Set<String> onView,
									@Nonnull String title,
									@Nonnull String path,
									@Nonnull String prefix,
									@Nonnull String opCode) {
		if (! onView.contains(title)) {
			throw new MetaDataException(String.format("<%s /> with path [%s] is not valid or is not on the %s view of %s.%s (no tab [%s])",
														opCode, path, UxUi.AGENT_NAME, context.getModuleName(), context.getDocumentName(), prefix));
		}
	}

	/**
	 * Observes the conversation of a context for its tabs, keeping no answer for the checks after the step: a tab's step
	 * makes no call in a browser, so a {@code <testMessage/>} after it reads no answer, as after any step that makes none.
	 *
	 * @param context the context; never {@code null}
	 * @param step the step; never {@code null}
	 * @return the visible tabs, in view order, each with its title, group and whether it is disabled; never {@code null}
	 * @throws IllegalStateException if the context opened no record, or the engine refuses to observe the view
	 */
	private @Nonnull List<Map<String, Object>> shownTabs(@Nonnull EngineContext context, @Nonnull Step step) {
		Map<String, Object> observation = observation(conversation(context, step));
		lastAnswer = null;
		return Observations.list(observation, AgentToolNames.TABS_KEY);
	}

	/**
	 * Returns the observed tabs with a title, in view order, comparing the plain text of the title, as the observation
	 * gives it and as SmartClient's SAIL helper compares its tabs' titles.
	 *
	 * @param tabs the observed tabs; never {@code null}
	 * @param title the title as the script gives it; never {@code null}
	 * @return a new list; never {@code null}
	 */
	private static @Nonnull List<Map<String, Object>> tabsTitled(@Nonnull List<Map<String, Object>> tabs, @Nonnull String title) {
		String text = OWASP.messageText(title);
		List<Map<String, Object>> result = new ArrayList<>();
		for (Map<String, Object> tab : tabs) {
			if (text.equals(tab.get(AgentToolNames.TITLE_KEY))) {
				result.add(tab);
			}
		}
		return result;
	}

	/**
	 * Finds the localised titles of a view's tabs, hidden or not, as the browser executors register them.
	 */
	private static final class TabFinder extends NoOpViewVisitor {
		/** The localised titles of the view's tabs. */
		private final Set<String> found = new HashSet<>();

		/**
		 * Creates a finder.
		 *
		 * @param customer the customer; never {@code null}
		 * @param module the module; never {@code null}
		 * @param document the document; never {@code null}
		 * @param view the view; never {@code null}
		 */
		private TabFinder(@Nonnull CustomerImpl customer, @Nonnull ModuleImpl module, @Nonnull DocumentImpl document, @Nonnull ViewImpl view) {
			super(customer, module, document, view, UxUi.AGENT_NAME);
		}

		/**
		 * Returns the localised titles of the tabs of the {@code agent} UX/UI's edit view of a context.
		 *
		 * @param context the context; never {@code null}
		 * @return the titles; never {@code null}
		 */
		static @Nonnull Set<String> titles(@Nonnull EngineContext context) {
			TabFinder finder = new TabFinder((CustomerImpl) customer(), (ModuleImpl) moduleOf(context), (DocumentImpl) documentOf(context), editView(context));
			finder.visit();
			return finder.found;
		}

		/**
		 * Notes the tab's localised title.
		 *
		 * @param tab the tab; never {@code null}
		 * @param parentVisible not used
		 * @param parentEnabled not used
		 */
		@Override
		public void visitTab(@Nonnull Tab tab, boolean parentVisible, boolean parentEnabled) {
			found.add(Objects.requireNonNullElse(tab.getLocalisedTitle(), tab.getTitle()));
		}
	}

	/**
	 * Sets a field, or a cell of the inline grid row the steps address: a combo's or radio's option by position, code
	 * or label; a lookup description by searching its records for the text and picking the first, as SmartClient's
	 * executor does (blank text clears it); a list or check membership to the candidates its {@code |}-separated
	 * descriptions name; any other value as display text turned into the attribute's typed value
	 * (see {@link DisplayText}). The text's tokens are substituted.
	 *
	 * @param dataEnter the step; never {@code null}
	 */
	@Override
	public void executeDataEnter(@Nonnull DataEnter dataEnter) {
		EngineContext context = editContext(dataEnter);
		EngineContext.Conversation conversation = conversation(context, dataEnter);
		String binding = dataEnter.getBinding();
		// SAIL XML turns a blank value into null, whatever the getter's annotation says
		String text = Optional.ofNullable(dataEnter.getValue()).map(value -> substituteTokens(value).replace("\r\n", "\n")).orElse(null);
		InlineRow row = inlineRow(context, conversation, binding);
		Map<String, Object> field = (row == null) ?
										Observations.entry(conversation.observation(), AgentToolNames.FIELDS_KEY, AgentToolNames.BINDING_KEY, binding) :
										row.column(conversation.observation(), binding);
		if ((row == null) && (field != null) && field.containsKey(AgentToolNames.LOOKUP_KEY)) {
			if ((text == null) || text.isEmpty()) {
				setLookup(conversation, binding, null);
			}
			else {
				searchLookup(conversation, binding, text, null);
			}
			return;
		}
		if ((row == null) && (field != null) && field.containsKey(AgentToolNames.MEMBERS_KEY)) {
			setMembers(conversation, binding, field, text);
			return;
		}
		Object json = jsonValue(dataEnter, context, row, field, binding, text);

		Map<String, Object> arguments = conversationArguments(conversation);
		if (row == null) {
			arguments.put(AgentToolNames.BINDING_KEY, binding);
			arguments.put(AgentToolNames.VALUE_KEY, json);
		}
		else {
			Map<String, Object> cell = new LinkedHashMap<>();
			cell.put(AgentToolNames.BINDING_KEY, binding);
			cell.put(AgentToolNames.VALUE_KEY, json);
			cell.put(AgentToolNames.GRID_KEY, row.grid());
			cell.put(AgentToolNames.ROW_KEY, row.bizId());
			arguments.put(AgentToolNames.VALUES_KEY, List.of(cell));
		}
		observed(conversation, call(AgentToolNames.SET, arguments));
	}

	/**
	 * Sets a list or check membership to the members a SAIL value names, as the browser executors do: the value is a
	 * {@code |}-separated list of the candidates' descriptions, every other candidate left out; each must name exactly
	 * one of the field's options (its candidates), and the members are given in the value's order, which an ordered
	 * membership keeps.
	 *
	 * @param conversation the conversation; never {@code null}
	 * @param binding the membership's binding; never {@code null}
	 * @param field the observed field; never {@code null}
	 * @param text the value, or {@code null} for SAIL's blank, which names no members
	 * @throws IllegalStateException if a description names no candidate, or more than one
	 */
	private void setMembers(@Nonnull EngineContext.Conversation conversation,
							@Nonnull String binding,
							@Nonnull Map<String, Object> field,
							@Nullable String text) {
		List<Map<String, Object>> options = Observations.list(field, AgentToolNames.OPTIONS_KEY);
		List<String> members = new ArrayList<>();
		for (String description : membershipItems(text)) {
			members.add(option(options, binding, description, Match.label));
		}
		Map<String, Object> arguments = conversationArguments(conversation);
		arguments.put(AgentToolNames.BINDING_KEY, binding);
		arguments.put(AgentToolNames.MEMBERS_KEY, members);
		observed(conversation, call(AgentToolNames.SET, arguments));
	}

	/**
	 * Splits a membership's SAIL value ({@code A|B}) into its members' descriptions, in order, as the browser executors
	 * do.
	 *
	 * @param value the value, or {@code null}
	 * @return the descriptions, trimmed, without blanks; never {@code null}
	 */
	private static @Nonnull List<String> membershipItems(@Nullable String value) {
		List<String> result = new ArrayList<>();
		if (value != null) {
			for (String item : value.split("\\|")) {
				String trimmed = item.trim();
				if (! trimmed.isEmpty()) {
					result.add(trimmed);
				}
			}
		}
		return result;
	}

	/**
	 * Works out the JSON value a data entry sets.
	 *
	 * @param dataEnter the step; never {@code null}
	 * @param context the step's context; never {@code null}
	 * @param row the inline row the step addresses, or {@code null}
	 * @param field the observed field or column, or {@code null} if the view does not show it
	 * @param binding the binding; never {@code null}
	 * @param text the text typed, or {@code null} for SAIL's blank
	 * @return the JSON value; or {@code null} to clear
	 */
	private static @Nullable Object jsonValue(@Nonnull DataEnter dataEnter,
											@Nonnull EngineContext context,
											@Nullable InlineRow row,
											@Nullable Map<String, Object> field,
											@Nonnull String binding,
											@Nullable String text) {
		Match match = dataEnter.getEffectiveMatch();
		List<Map<String, Object>> options = (field == null) ? null : options(field);
		if ((match != Match.index) && (text != null)) {
			if ((options == null) && (row != null)) {
				// the engine's grid columns carry no options (engine-findings.md 10), so a cell's choices cannot be matched
				throw new NotYetSupportedException(NOT_YET_SUPPORTED + "dataEnter by " + match + " in a grid cell");
			}
			if (options == null) {
				throw new IllegalStateException(String.format("<dataEnter match=\"%s\"/> needs a combo or radio, and [%s] shows no options", match, binding));
			}
			return option(options, binding, text, match);
		}
		if ((options != null) && (text != null)) {
			return indexedOption(context, row, options, binding, text);
		}
		if ((field != null) && field.containsKey(AgentToolNames.LOOKUP_KEY)) {
			throw new NotYetSupportedException(NOT_YET_SUPPORTED + "dataEnter into a lookup description in a grid cell");
		}
		Attribute attribute = attribute(context, row, binding);
		if (attribute == null) {
			throw new IllegalStateException("[" + binding + "] is not an attribute that takes data entry");
		}
		AttributeType type = attribute.getAttributeType();
		String typed = text;
		if ((typed != null) && (type != AttributeType.memo) && (type != AttributeType.markup)) {
			// a new line typed into a single line field would press the form's default button: a space instead
			typed = typed.replace('\n', ' ');
		}
		return DisplayText.toJson(customer(), attribute, binding, typed);
	}

	/**
	 * Returns a field's or column's options.
	 *
	 * @param field the field or column; never {@code null}
	 * @return the options, or {@code null} if it is not a combo or radio
	 */
	private static @Nullable List<Map<String, Object>> options(@Nonnull Map<String, Object> field) {
		return field.containsKey(AgentToolNames.OPTIONS_KEY) ? Observations.list(field, AgentToolNames.OPTIONS_KEY) : null;
	}

	/**
	 * Returns the code of the option a value names by code or label.
	 *
	 * @param options the options; never {@code null}
	 * @param binding the binding, for the failure; never {@code null}
	 * @param value the code or label; never {@code null}
	 * @param match {@link Match#code} or {@link Match#label}; never {@code null}
	 * @return the option's code; never {@code null}
	 * @throws IllegalStateException if not exactly one option has it
	 */
	private static @Nonnull String option(@Nonnull List<Map<String, Object>> options,
											@Nonnull String binding,
											@Nonnull String value,
											@Nonnull Match match) {
		String key = (match == Match.code) ? AgentToolNames.CODE_KEY : AgentToolNames.DESCRIPTION_KEY;
		String result = null;
		int matches = 0;
		for (Map<String, Object> option : options) {
			if (value.equals(option.get(key))) {
				result = (String) option.get(AgentToolNames.CODE_KEY);
				matches++;
			}
		}
		if (matches != 1) {
			throw new IllegalStateException(String.format("[%s] has %s option with the %s '%s'",
															binding, (matches == 0) ? "no" : "more than one", match, value));
		}
		return Objects.requireNonNull(result);
	}

	/**
	 * Returns the code of the option at a zero-based position, counting a combo's empty first entry, as the browsers
	 * show it.
	 *
	 * @param context the step's context; never {@code null}
	 * @param row the inline row, or {@code null}
	 * @param options the options; never {@code null}
	 * @param binding the binding; never {@code null}
	 * @param text the position; never {@code null}
	 * @return the option's code, or {@code null} for a combo's empty entry
	 * @throws IllegalStateException if the text is not a position, or no option is there
	 */
	private static @Nullable String indexedOption(@Nonnull EngineContext context,
												@Nullable InlineRow row,
												@Nonnull List<Map<String, Object>> options,
												@Nonnull String binding,
												@Nonnull String text) {
		int index;
		try {
			index = Integer.parseInt(text);
		}
		catch (@SuppressWarnings("unused") NumberFormatException e) {
			throw new IllegalStateException(String.format("<dataEnter/> with binding [%s] needs a zero-based index for a combo or radio, not '%s'", binding, text));
		}
		if (row != null) {
			throw new NotYetSupportedException(NOT_YET_SUPPORTED + "dataEnter of an option by position in a grid cell");
		}
		boolean combo = isCombo(context, binding);
		int position = combo ? index - 1 : index;
		if ((position < -1) || (position >= options.size()) || ((position == -1) && (! combo))) {
			throw new IllegalStateException(String.format("[%s] has no option at %d: it has %d", binding, Integer.valueOf(index), Integer.valueOf(options.size())));
		}
		return (position == -1) ? null : (String) options.get(position).get(AgentToolNames.CODE_KEY);
	}

	/**
	 * Indicates whether the view of a context shows a binding in a combo (whose list starts with an empty entry),
	 * rather than a radio.
	 *
	 * @param context the context; never {@code null}
	 * @param binding the binding; never {@code null}
	 * @return {@code true} for a combo
	 */
	private static boolean isCombo(@Nonnull EngineContext context, @Nonnull String binding) {
		Customer customer = customer();
		Module module = moduleOf(context);
		Document document = documentOf(context);
		ComboFinder finder = new ComboFinder((CustomerImpl) customer, (ModuleImpl) module, (DocumentImpl) document, editView(context), binding);
		finder.visit();
		return finder.found;
	}

	/**
	 * Finds whether a view shows a binding in a combo.
	 */
	private static final class ComboFinder extends NoOpViewVisitor {
		/** The binding to find. */
		private final String binding;
		/** Whether a combo shows the binding. */
		private boolean found;

		/**
		 * Creates a finder.
		 *
		 * @param customer the customer; never {@code null}
		 * @param module the module; never {@code null}
		 * @param document the document; never {@code null}
		 * @param view the view; never {@code null}
		 * @param binding the binding to find; never {@code null}
		 */
		ComboFinder(@Nonnull CustomerImpl customer,
						@Nonnull ModuleImpl module,
						@Nonnull DocumentImpl document,
						@Nonnull ViewImpl view,
						@Nonnull String binding) {
			super(customer, module, document, view, UxUi.AGENT_NAME);
			this.binding = binding;
		}

		/**
		 * Notes a combo with the binding.
		 *
		 * @param combo the combo; never {@code null}
		 * @param parentVisible not used
		 * @param parentEnabled not used
		 */
		@Override
		public void visitCombo(@Nonnull Combo combo, boolean parentVisible, boolean parentEnabled) {
			if (binding.equals(combo.getBinding())) {
				found = true;
			}
		}
	}

	/**
	 * Asserts that the field (or inline cell) shows the value: its display text, with the attribute's converter; for a
	 * combo or radio its position, code or label; for a lookup its description; for a check box true or false; for a
	 * list or check membership its members' descriptions, {@code |}-separated, in order for an ordered collection and in
	 * any order otherwise, as the browser executors compare them.
	 *
	 * @param test the step; never {@code null}
	 */
	@Override
	public void executeTestValue(@Nonnull TestValue test) {
		String binding = test.getBinding();
		if (isNoneStrategy()) {
			return;
		}
		// SAIL XML turns a blank value into null, whatever the getter's annotation says
		String expected = substituteTokens(Objects.toString(test.getValue(), ""));
		EngineContext context = editContext(test);
		EngineContext.Conversation conversation = conversation(context, test);
		Map<String, Object> membership = (inlineRow(context, conversation, binding) == null) ?
												membership(conversation.observation(), binding) :
												null;
		if (membership != null) {
			List<String> members = memberDescriptions(membership);
			List<String> expectedMembers = membershipItems(expected);
			boolean ordered = (attribute(context, null, binding) instanceof Collection collection) && Boolean.TRUE.equals(collection.getOrdered());
			check(ordered ? members.equals(expectedMembers) : new HashSet<>(members).equals(new HashSet<>(expectedMembers)),
					() -> String.format("expected [%s] members to be %s%s but they are %s", binding, expectedMembers, ordered ? " in that order" : "", members));
			return;
		}
		List<String> shown = shown(test, binding);
		check(shown.contains(expected), () -> String.format("expected [%s] to show '%s' but it shows '%s'", binding, expected, shown.get(0)));
	}

	/**
	 * Returns the observed field of a membership widget with a binding.
	 *
	 * @param observation the observation; never {@code null}
	 * @param binding the binding; never {@code null}
	 * @return the field, or {@code null} if the view shows no membership with the binding
	 */
	private static @Nullable Map<String, Object> membership(@Nonnull Map<String, Object> observation, @Nonnull String binding) {
		Map<String, Object> field = Observations.entry(observation, AgentToolNames.FIELDS_KEY, AgentToolNames.BINDING_KEY, binding);
		return ((field != null) && field.containsKey(AgentToolNames.MEMBERS_KEY)) ? field : null;
	}

	/**
	 * Returns the descriptions of a membership's members, in order, as its candidates (the field's options) describe
	 * them; a member the options do not list (past their cap) by its bizId.
	 *
	 * @param field the membership's field; never {@code null}
	 * @return the descriptions; never {@code null}
	 */
	private static @Nonnull List<String> memberDescriptions(@Nonnull Map<String, Object> field) {
		Map<Object, Object> descriptions = new HashMap<>();
		for (Map<String, Object> option : Observations.list(field, AgentToolNames.OPTIONS_KEY)) {
			descriptions.put(option.get(AgentToolNames.CODE_KEY), option.get(AgentToolNames.DESCRIPTION_KEY));
		}
		List<String> result = new ArrayList<>();
		for (Object member : (List<?>) field.get(AgentToolNames.MEMBERS_KEY)) {
			result.add(String.valueOf(descriptions.getOrDefault(member, member)));
		}
		return result;
	}

	/**
	 * Keeps the text a field shows in a variable, trimmed, or the part the step's pattern picks.
	 *
	 * @param capture the step; never {@code null}
	 * @throws IllegalStateException if the field shows no text, or the pattern does not match it or finds nothing in it
	 */
	@Override
	public void executeCaptureValue(@Nonnull CaptureValue capture) {
		String binding = capture.getBinding();
		// a combo's or radio's label is what it shows; its position and code follow
		keepCapture(capture, "[" + binding + "]", shown(capture, binding).get(0));
	}

	/**
	 * Reads what a field, or a cell of the inline row, shows, in every form a SAIL value may name it.
	 *
	 * @param step the step, for its context; never {@code null}
	 * @param binding the binding; never {@code null}
	 * @return the texts the value matches: first what a browser shows, then for an option its code and position; never
	 * 			empty
	 */
	private @Nonnull List<String> shown(@Nonnull Step step, @Nonnull String binding) {
		EngineContext context = editContext(step);
		EngineContext.Conversation conversation = conversation(context, step);
		InlineRow row = inlineRow(context, conversation, binding);
		Map<String, Object> field;
		Object json;
		if (row == null) {
			Map<String, Object> arguments = conversationArguments(conversation);
			arguments.put(AgentToolNames.BINDING_KEY, binding);
			Map<String, Object> answer = observed(conversation, call(AgentToolNames.GET, arguments));
			if (answer == null) {
				throw new IllegalStateException("[" + binding + "] cannot be read: " + lastRefusal());
			}
			field = Observations.entry(answer, AgentToolNames.FIELDS_KEY, AgentToolNames.BINDING_KEY, binding);
			json = answer.get(AgentToolNames.VALUE_KEY);
		}
		else {
			Map<String, Object> observation = conversation.observation();
			field = row.column(observation, binding);
			json = row.value(observation, binding);
		}
		List<Map<String, Object>> options = (field == null) ? null : options(field);
		if (options != null) {
			return optionTexts(context, row, options, binding, json);
		}
		if ((field != null) && field.containsKey(AgentToolNames.LOOKUP_KEY)) {
			Object description = field.get(AgentToolNames.DESCRIPTION_KEY);
			return List.of((description == null) ? "" : description.toString());
		}
		Attribute attribute = attribute(context, row, binding);
		if (attribute == null) {
			// an implicit attribute, such as bizKey, shown as its text
			return List.of((json == null) ? "" : json.toString());
		}
		return List.of(DisplayText.toDisplay(customer(), attribute, binding, json));
	}

	/**
	 * Returns the texts an option value matches: its label, its code and its position (a combo counting its empty first
	 * entry); for no value, empty, and a combo's position 0.
	 *
	 * @param context the step's context; never {@code null}
	 * @param row the inline row, or {@code null}
	 * @param options the options; never {@code null}
	 * @param binding the binding; never {@code null}
	 * @param json the code, or {@code null}
	 * @return the texts, the label first; never empty
	 */
	private static @Nonnull List<String> optionTexts(@Nonnull EngineContext context,
													@Nullable InlineRow row,
													@Nonnull List<Map<String, Object>> options,
													@Nonnull String binding,
													@Nullable Object json) {
		boolean combo = (row == null) && isCombo(context, binding);
		if (json == null) {
			return combo ? List.of("", "0") : List.of("");
		}
		String code = json.toString();
		for (int i = 0, l = options.size(); i < l; i++) {
			Map<String, Object> option = options.get(i);
			if (code.equals(option.get(AgentToolNames.CODE_KEY))) {
				return List.of(String.valueOf(option.get(AgentToolNames.DESCRIPTION_KEY)), code, String.valueOf(combo ? i + 1 : i));
			}
		}
		return List.of(code);
	}

	/**
	 * Returns the attribute a binding names in the context's document, or in the inline row's document.
	 *
	 * @param context the context; never {@code null}
	 * @param row the inline row, or {@code null}
	 * @param binding the binding; never {@code null}
	 * @return the attribute, or {@code null} for an implicit one (such as {@code bizKey})
	 */
	private static @Nullable Attribute attribute(@Nonnull EngineContext context, @Nullable InlineRow row, @Nonnull String binding) {
		Customer customer = customer();
		Module module = moduleOf(context);
		Document document = documentOf(context);
		if (row != null) {
			Attribute grid = BindUtil.getMetaDataForBinding(customer, module, document, row.grid()).getAttribute();
			if (! (grid instanceof Relation relation)) {
				throw new IllegalStateException("[" + row.grid() + "] is not a collection");
			}
			document = module.getDocument(customer, relation.getDocumentName());
			module = customer.getModule(document.getOwningModuleName());
		}
		return BindUtil.getMetaDataForBinding(customer, module, document, binding).getAttribute();
	}

	/**
	 * Builds a record of the view's document with {@link DataBuilder} (the step's fixture, else the {@code sail}
	 * fixture), as the browser executors do, and enters its values into every scalar widget the {@code agent} UX/UI's
	 * edit view shows for it, each through {@code <dataEnter/>} ({@link TestDataEnterViewVisitor}, which the browsers
	 * use too). The values are random, so a run cannot be compared value for value with a browser's.
	 *
	 * @param testDataEnter the step; never {@code null}
	 */
	@Override
	public void executeTestDataEnter(@Nonnull TestDataEnter testDataEnter) {
		EngineContext context = editContext(testDataEnter);
		Document document = documentOf(context);
		String fixture = testDataEnter.getFixture();
		Bean bean = (fixture == null) ?
						new DataBuilder().fixture(FixtureType.sail).build(document) :
						new DataBuilder().fixture(fixture).build(document);
		TestDataEnterViewVisitor visitor = new TestDataEnterViewVisitor((CustomerImpl) customer(),
																			(ModuleImpl) moduleOf(context),
																			(DocumentImpl) document,
																			editView(context),
																			UxUi.AGENT_NAME,
																			Objects.requireNonNull(bean, "DataBuilder built no record"));
		visitor.visit();
		for (Step step : visitor.getScalarSteps()) {
			step.execute(this);
		}
	}

	/**
	 * Attaches the step's file to the content field it binds, as a person choosing the file in the content widget's
	 * upload page does: the file is the classpath resource the step names, read as the browser executors read it, sent
	 * with its name and the media type its name gives ({@link MimeType#fromFileName}, else
	 * {@code application/octet-stream}, as a browser sends an unknown file). Unless {@code testSuccess="false"}, checks
	 * that it was not refused, raised no error message and left the field holding a file; with it, the answer is kept
	 * for the {@code <testFailure/>} after it. An upload through an upload action ({@code action}) is not supported:
	 * the engine runs no upload action (they are refused for agents by kind).
	 *
	 * @param upload the step; never {@code null}
	 * @throws MetaDataException if the file is not on the classpath
	 */
	@Override
	public void executeUpload(@Nonnull Upload upload) {
		String binding = upload.getBinding();
		if (binding == null) {
			throw notYetSupported(upload);
		}
		EngineContext context = editContext(upload);
		EngineContext.Conversation conversation = conversation(context, upload);
		String resource = upload.getFile();
		String fileName = resource.substring(resource.lastIndexOf('/') + 1);
		MimeType mimeType = MimeType.fromFileName(fileName);
		Map<String, Object> arguments = conversationArguments(conversation);
		arguments.put(AgentToolNames.BINDING_KEY, binding);
		arguments.put(AgentContent.FILE_NAME_KEY, fileName);
		arguments.put(AgentContent.CONTENT_TYPE_KEY, (mimeType == null) ? UNKNOWN_MEDIA_TYPE : mimeType.toString());
		arguments.put(AgentToolNames.BASE64_KEY, Base64.getEncoder().encodeToString(classpathFile(resource)));
		AgentAnswer answer = call(AgentToolNames.ATTACH, arguments);
		Map<String, Object> result = answer.result();
		if ((result != null) && result.containsKey(AgentToolNames.FIELDS_KEY)) {
			conversation.observed(c(result), result);
		}
		if (! Boolean.FALSE.equals(upload.getTestSuccess())) {
			if (! (nextStep instanceof TestFailure)) {
				refuseEngineGap(answer);
			}
			boolean succeeded = success(answer);
			check(succeeded, () -> "expected no error messages after <upload/> to [" + binding + "] but " + describeFailure(answer));
			// a success has a result: the test is for the null analysis
			if (succeeded && (result != null)) {
				Map<String, Object> field = Observations.entry(result, AgentToolNames.FIELDS_KEY, AgentToolNames.BINDING_KEY, binding);
				check((field != null) && (field.get(AgentToolNames.VALUE_KEY) != null),
						() -> "<upload/> to [" + binding + "] finished but the field holds no file");
			}
		}
	}

	/**
	 * Reads a classpath resource, the file an {@code <upload/>} names, from the test JVM's classpath as the browser
	 * executors find it.
	 *
	 * @param resource the resource path; never {@code null}
	 * @return the file's bytes; never {@code null}
	 * @throws MetaDataException if it is not on the classpath or cannot be read
	 */
	private static @Nonnull byte[] classpathFile(@Nonnull String resource) {
		try (InputStream in = Thread.currentThread().getContextClassLoader().getResourceAsStream(resource)) {
			if (in == null) {
				throw new MetaDataException("<upload /> file " + resource + " is not on the test classpath");
			}
			return in.readAllBytes();
		}
		catch (IOException e) {
			throw new MetaDataException("<upload /> file " + resource + " cannot be read", e);
		}
	}

	/**
	 * Keeps the text a grid cell shows in a variable, as {@code <captureValue/>} keeps a field's: a data grid's cell,
	 * named by the step's {@code binding} on an edit view (see {@link #captureDataGridCell}); else a list's cell, the
	 * cell of the column, in the row the step names, of the list as its filter and sort leave it.
	 *
	 * @param capture the step; never {@code null}
	 */
	@Override
	public void executeCaptureCell(@Nonnull CaptureCell capture) {
		String binding = capture.getBinding();
		if (binding != null) {
			captureDataGridCell(capture, binding);
			return;
		}
		captureListCell(capture);
	}

	/**
	 * Keeps the text a data grid's cell shows in a variable, trimmed, or the part the step's pattern picks: the cell of
	 * the column whose binding the step names, in the row it names (by position, or the first containing its text, as
	 * the other grid steps find a row), as its display text, from the view's latest observation.
	 *
	 * @param capture the step; never {@code null}
	 * @param binding the data grid's binding; never {@code null}
	 * @throws IllegalStateException if the grid has no such row or column, the cell shows no text, or the pattern does
	 * 			not match it
	 */
	private void captureDataGridCell(@Nonnull CaptureCell capture, @Nonnull String binding) {
		EngineContext context = editContext(capture);
		EngineContext.Conversation conversation = conversation(context, capture);
		Map<String, Object> grid = Observations.dataGrid(conversation.observation(), binding);
		String bizId = gridRow(context, conversation, binding, grid, capture);
		String column = capture.getColumn();
		Map<String, Object> row = Observations.entry(grid, AgentToolNames.ROWS_KEY, Bean.DOCUMENT_ID, bizId);
		Object values = (row == null) ? null : displayed(rowDocument(context, grid), List.of(row)).get(0).get(AgentToolNames.VALUES_KEY);
		if ((! (values instanceof Map<?, ?> cells)) || (! cells.containsKey(column))) {
			throw new IllegalStateException(String.format("[%s] shows no column [%s] in its %s", binding, column, describeRow(capture)));
		}
		keepCapture(capture, "[" + binding + "] column [" + column + "]", cells.get(column));
	}

	/**
	 * Keeps the title the view shows in a variable, trimmed, or the part the step's pattern picks: the title of the
	 * view's latest observation, which is the view's title evaluated against the record, as the browsers show it. A
	 * list view's title is not observed, and fails as not yet supported.
	 *
	 * @param capture the step; never {@code null}
	 * @throws IllegalStateException if the title is empty, or the pattern does not match it
	 */
	@Override
	public void executeCaptureTitle(@Nonnull CaptureTitle capture) {
		EngineContext context = context(capture);
		if (context.getViewType() == ViewType.list) {
			throw new NotYetSupportedException(NOT_YET_SUPPORTED + "captureTitle of a list view, whose title the engine does not answer");
		}
		Object title = conversation(context, capture).observation().get(AgentToolNames.TITLE_KEY);
		keepCapture(capture, "The title", title);
	}

	/**
	 * Keeps captured text in the step's variable, trimmed, or the part its pattern picks, trimmed, as the browser
	 * executors keep it: what is kept is never blank, as a blank variable would match anything.
	 *
	 * @param capture the step; never {@code null}
	 * @param what what shows the text, for a failure, which starts with it; never {@code null}
	 * @param shown what is shown, as text, or {@code null} for nothing
	 * @throws IllegalStateException if the text is blank, or the pattern does not match it or finds a blank value in it
	 */
	private void keepCapture(@Nonnull CaptureStep capture, @Nonnull String what, @Nullable Object shown) {
		String variable = capture.getVariable();
		String text = (shown == null) ? "" : shown.toString().trim();
		if (text.isEmpty()) {
			throw new IllegalStateException(String.format("%s shows no value to keep in {var:%s}", what, variable));
		}
		String pattern = capture.getPattern();
		String kept = CaptureStep.extract(pattern, text);
		if (kept == null) {
			throw new IllegalStateException(String.format("%s shows '%s', which the pattern %s does not match", what, text, pattern));
		}
		String value = kept.trim();
		if (value.isEmpty()) {
			throw new IllegalStateException(String.format("%s shows '%s', in which the pattern %s finds no value to keep in {var:%s}", what, text, pattern, variable));
		}
		putVariable(variable, value);
	}

	/**
	 * Runs a custom action, confirming any confirmation it meets as a person clicking OK would, or declining it
	 * ({@code confirm="false"}, see {@link #confirming}), when it does not run; then checks for error messages unless
	 * {@code testSuccess="false"}. The engine names actions by the class they run, so the step's view
	 * action is named by its class.
	 *
	 * @param action the step; never {@code null}
	 */
	@Override
	public void executeAction(@Nonnull Action action) {
		EngineContext context = editContext(action);
		EngineContext.Conversation conversation = conversation(context, action);
		String name = actionClassName(context, action.getActionName());
		Map<String, Object> arguments = conversationArguments(conversation);
		arguments.put(AgentToolNames.NAME_KEY, name);
		arguments.put(AgentToolNames.CONFIRMED_KEY, Boolean.TRUE);
		AgentAnswer answer = confirming(action.getConfirm(), conversation, name, AgentToolNames.ACTION, arguments);
		if (answer != null) {
			succeeded(action, conversation, answer);
		}
	}

	/**
	 * Returns the class an action of the context's view runs, which is how the engine names its actions: a script names
	 * a view action by its name, and two view actions may run one class.
	 *
	 * @param context the context; never {@code null}
	 * @param name the view action's name; never {@code null}
	 * @return the action's class name, or the name if the view has no action of that name; never {@code null}
	 */
	private static @Nonnull String actionClassName(@Nonnull EngineContext context, @Nonnull String name) {
		org.skyve.metadata.view.Action viewAction = editView(context).getAction(name);
		String result = (viewAction == null) ? null : viewAction.getResourceName();
		return (result == null) ? name : result;
	}

	/**
	 * Returns the view the engine shows a context's document with, as the engine picks it: the {@code agent} UX/UI's
	 * create view while the record the conversation last showed is new (not yet created), else its edit view.
	 *
	 * @param context the context; never {@code null}
	 * @return the view; never {@code null}
	 */
	private static @Nonnull ViewImpl editView(@Nonnull EngineContext context) {
		EngineContext.Conversation conversation = context.getConversation();
		boolean created = (conversation == null) || (! Boolean.FALSE.equals(conversation.observation().get(AgentToolNames.CREATED_KEY)));
		String viewType = created ? ViewType.edit.toString() : ViewType.create.toString();
		return (ViewImpl) documentOf(context).getView(UxUi.AGENT_NAME, customer(), viewType);
	}

	/**
	 * Returns the module a context names.
	 *
	 * @param context the context; never {@code null}
	 * @return the module; never {@code null}
	 */
	private static @Nonnull Module moduleOf(@Nonnull EngineContext context) {
		return customer().getModule(Objects.requireNonNull(context.getModuleName(), "A context with no module"));
	}

	/**
	 * Returns the document a context names.
	 *
	 * @param context the context; never {@code null}
	 * @return the document; never {@code null}
	 */
	private static @Nonnull Document documentOf(@Nonnull EngineContext context) {
		return moduleOf(context).getDocument(customer(), Objects.requireNonNull(context.getDocumentName(), "A context with no document"));
	}

	/**
	 * Saves, confirming any confirmation it meets or declining it ({@code confirm="false"}, see {@link #confirming});
	 * then checks for error messages unless {@code testSuccess="false"}.
	 *
	 * @param save the step; never {@code null}
	 */
	@Override
	public void executeSave(@Nonnull Save save) {
		EngineContext.Conversation conversation = conversation(editContext(save), save);
		Map<String, Object> arguments = conversationArguments(conversation);
		arguments.put(AgentToolNames.CONFIRMED_KEY, Boolean.TRUE);
		AgentAnswer answer = confirming(save.getConfirm(), conversation, "Save", AgentToolNames.SAVE, arguments);
		if (answer != null) {
			succeeded(save, conversation, answer);
		}
	}

	/**
	 * Saves and ends the conversation, confirming any confirmation it meets or declining it ({@code confirm="false"},
	 * see {@link #confirming}), and pops its contexts if it ended.
	 *
	 * @param ok the step; never {@code null}
	 */
	@Override
	public void executeOk(@Nonnull Ok ok) {
		EngineContext.Conversation conversation = conversation(editContext(ok), ok);
		Map<String, Object> arguments = conversationArguments(conversation);
		arguments.put(AgentToolNames.CONFIRMED_KEY, Boolean.TRUE);
		AgentAnswer answer = confirming(ok.getConfirm(), conversation, "OK", AgentToolNames.OK, arguments);
		if ((answer != null) && succeeded(ok, conversation, answer)) {
			closed(conversation, answer);
		}
	}

	/**
	 * Ends the conversation, discarding what was not saved, and pops its contexts.
	 *
	 * @param cancel the step; never {@code null}
	 */
	@Override
	public void executeCancel(@Nonnull Cancel cancel) {
		EngineContext.Conversation conversation = conversation(editContext(cancel), cancel);
		AgentAnswer answer = call(AgentToolNames.CANCEL, conversationArguments(conversation));
		if (succeeded(cancel, conversation, answer)) {
			closed(conversation, answer);
		}
	}

	/**
	 * Deletes the record: the engine holds the delete for the person, and the step confirms it, standing in for the
	 * person (P13), or declines it ({@code confirm="false"}, see {@link #confirming}). Pops the conversation's contexts
	 * if it ended.
	 *
	 * @param delete the step; never {@code null}
	 */
	@Override
	public void executeDelete(@Nonnull Delete delete) {
		EngineContext.Conversation conversation = conversation(editContext(delete), delete);
		Map<String, Object> arguments = conversationArguments(conversation);
		arguments.put(AgentToolNames.CONFIRMED_KEY, Boolean.TRUE);
		AgentAnswer answer = confirming(delete.getConfirm(), conversation, "Delete", AgentToolNames.DELETE, arguments);
		if ((answer != null) && succeeded(delete, conversation, answer)) {
			closed(conversation, answer);
		}
	}

	/**
	 * Leaves the zoom: the engine validates the frame's bean, and pops it; the context is popped if it did. A
	 * confirmation is confirmed or declined as for any step with {@code confirm} (see {@link #confirming}).
	 *
	 * @param zoomOut the step; never {@code null}
	 */
	@Override
	public void executeZoomOut(@Nonnull ZoomOut zoomOut) {
		EngineContext.Conversation conversation = conversation(editContext(zoomOut), zoomOut);
		AgentAnswer answer = confirming(zoomOut.getConfirm(), conversation, "ZoomOut", AgentToolNames.ZOOM_OUT, conversationArguments(conversation));
		if ((answer != null) && succeeded(zoomOut, conversation, answer)) {
			pop();
		}
	}

	/**
	 * Removes the zoomed-in row from its grid, confirming any confirmation it meets (see {@link #confirming}), and pops
	 * the context if it did. Both browsers always ask before a Remove, so {@code confirm="false"} is the person
	 * declining: nothing is called, so nothing changes, and the step passes with the declined confirmation recorded,
	 * with the view's confirmation text for Remove if it has one. This refines the rule that a step that declines when
	 * nothing asks fails (see {@link #confirming}), for Remove only, as the browsers do ask there.
	 *
	 * @param remove the step; never {@code null}
	 */
	@Override
	public void executeRemove(@Nonnull Remove remove) {
		EngineContext.Conversation conversation = conversation(editContext(remove), remove);
		Boolean confirm = remove.getConfirm();
		String actionName = ImplicitActionName.Remove.name();
		if (Boolean.FALSE.equals(confirm)) {
			Map<String, Object> action = Observations.entry(conversation.observation(), AgentToolNames.ACTIONS_KEY, AgentToolNames.NAME_KEY, actionName);
			Object text = (action == null) ? null : action.get(AgentRefusal.CONFIRM_KEY);
			holds.add(new EngineStepResult.Hold(HoldKind.VIEW_CONFIRMATION, AgentToolNames.REMOVE, actionName,
												(text == null) ? "the browsers ask before every Remove" : text.toString(), HoldAnswer.DECLINED));
			return;
		}
		AgentAnswer answer = confirming(confirm, conversation, actionName, AgentToolNames.REMOVE, conversationArguments(conversation));
		if ((answer != null) && succeeded(remove, conversation, answer)) {
			pop();
		}
	}

	/**
	 * Zooms into an association (the {@code zoomIn} widget), pushing a context for the new frame if it did.
	 *
	 * @param zoom the step; never {@code null}
	 */
	@Override
	public void executeZoomIn(@Nonnull ZoomIn zoom) {
		EngineContext context = editContext(zoom);
		EngineContext.Conversation conversation = conversation(context, zoom);
		Map<String, Object> arguments = conversationArguments(conversation);
		arguments.put(AgentToolNames.BINDING_KEY, zoom.getBinding());
		if (succeeded(zoom, conversation, call(AgentToolNames.ZOOM_IN, arguments))) {
			pushFrame(context, conversation);
		}
	}

	/**
	 * Calls the tool of a step that has a {@code confirm}, answering the confirmations it meets as the step says.
	 *
	 * <p>With {@code confirm} absent or {@code true} every confirmation is confirmed, as a person clicking OK: the view
	 * action's own confirmation text (the call carries {@code confirmed}), each hold the engine keeps for the
	 * person, and each server-side question, answered Yes or OK, through {@link #call}. With {@code confirm="false"} the
	 * step declines every confirmation it meets, as a browser's No does: an action whose view confirmation text the
	 * observation shows (and does not list {@code disabled}, as a disabled action shows no confirmation) is not called;
	 * otherwise the call is made, and its hold is left unconfirmed (the service has no
	 * decline call: the hold expires with its conversation unused), or its question is answered No or Cancel
	 * ({@code Save.setConfirm}'s rule for the browsers). Where nothing ran (a hold, or a Cancel that ends the call), the
	 * conversation is observed before and after to check that nothing changed; a No that goes on runs the call, and its
	 * answer is the step's. A step that declines and meets no confirmation or question fails, as a browser step fails
	 * when no confirmation shows. Each confirmation and question is recorded in the step's result.
	 *
	 * @param confirm the step's {@code confirm}, or {@code null}
	 * @param conversation the conversation; never {@code null}
	 * @param viewAction the name the observation gives the step's action, to find its confirmation text; never
	 * 			{@code null}
	 * @param tool the tool the step calls; never {@code null}
	 * @param arguments the tool's arguments; never {@code null}
	 * @return the engine's answer, or {@code null} if the step declined a confirmation and nothing ran
	 * @throws IllegalStateException if the step declines and meets no confirmation, or the declined call changed the
	 * 			conversation
	 */
	private @Nullable AgentAnswer confirming(@Nullable Boolean confirm,
												@Nonnull EngineContext.Conversation conversation,
												@Nonnull String viewAction,
												@Nonnull String tool,
												@Nonnull Map<String, Object> arguments) {
		boolean declining = Boolean.FALSE.equals(confirm);
		HoldAnswer answered = declining ? HoldAnswer.DECLINED : HoldAnswer.CONFIRMED;
		Map<String, Object> action = Observations.entry(conversation.observation(), AgentToolNames.ACTIONS_KEY, AgentToolNames.NAME_KEY, viewAction);
		// a disabled action cannot be pressed, so its confirmation never shows: the call is made and refused disabled
		Object text = ((action == null) || Boolean.TRUE.equals(action.get(AgentToolNames.DISABLED_KEY))) ? null : action.get(AgentRefusal.CONFIRM_KEY);
		if (text != null) {
			holds.add(new EngineStepResult.Hold(HoldKind.VIEW_CONFIRMATION, tool, viewAction, text.toString(), answered));
			LOGGER.info("Confirmation of {} {}", viewAction, answered);
			if (declining) {
				return null;
			}
		}
		if (! declining) {
			return call(tool, arguments, true).answer();
		}
		Map<String, Object> before = observation(conversation);
		Called called = call(tool, arguments, false);
		AgentAnswer answer = called.answer();
		Declined declined = called.declined();
		if (declined == Declined.ANSWERED_NO) {
			return answer;
		}
		if (declined == Declined.NONE) {
			refuseEngineGap(answer);
			throw new IllegalStateException("Nothing was held or asked for <" + tool + "/> to decline: " + describeAnswer(answer));
		}
		Map<String, Object> after = observation(conversation);
		if (! before.equals(after)) {
			throw new IllegalStateException("<" + tool + "/> declined its hold but the conversation changed");
		}
		return null;
	}

	/**
	 * Reads the conversation's view afresh, as it is now, without keeping it.
	 *
	 * @param conversation the conversation; never {@code null}
	 * @return the observation; never {@code null}
	 * @throws IllegalStateException if the engine refuses
	 */
	private @Nonnull Map<String, Object> observation(@Nonnull EngineContext.Conversation conversation) {
		AgentAnswer answer = call(AgentToolNames.OBSERVE, conversationArguments(conversation), true).answer();
		Map<String, Object> result = answer.result();
		if (result == null) {
			throw new IllegalStateException("The view cannot be observed: " + describeAnswer(answer));
		}
		return result;
	}

	/**
	 * Keeps what an action-like step answered and, unless the step says {@code testSuccess="false"}, checks that it was
	 * not refused and raised no error message, as a browser checks the page after a click.
	 *
	 * @param step the step; never {@code null}
	 * @param conversation the conversation; never {@code null}
	 * @param answer the engine's answer; never {@code null}
	 * @return {@code true} if the engine did it and raised no error message
	 */
	private boolean succeeded(@Nonnull AbstractAction step, @Nonnull EngineContext.Conversation conversation, @Nonnull AgentAnswer answer) {
		Map<String, Object> result = answer.result();
		if ((result != null) && result.containsKey(AgentToolNames.FIELDS_KEY)) {
			conversation.observed(c(result), result);
		}
		boolean success = success(answer);
		if (! Boolean.FALSE.equals(step.getTestSuccess())) {
			if (! (nextStep instanceof TestFailure)) {
				refuseEngineGap(answer);
			}
			check(success, () -> "expected no error messages after <" + opCode(step) + "/> but " + describeFailure(answer));
		}
		return success;
	}

	/**
	 * Adds a row to a data grid: zooms into it (pushing a context for the frame), or, for an inline grid, makes it the
	 * row whose cells the next steps address.
	 *
	 * @param nu the step; never {@code null}
	 */
	@Override
	public void executeDataGridNew(@Nonnull DataGridNew nu) {
		EngineContext context = editContext(nu);
		EngineContext.Conversation conversation = conversation(context, nu);
		String binding = nu.getBinding();
		Set<String> before = bizIds(Observations.dataGrid(conversation.observation(), binding));
		Map<String, Object> arguments = conversationArguments(conversation);
		arguments.put(AgentToolNames.BINDING_KEY, binding);
		Map<String, Object> observation = observed(conversation, call(AgentToolNames.ADD, arguments));
		if (observation == null) {
			return;
		}
		if (Observations.depth(observation) > context.getDepth()) {
			pushFrame(context, conversation);
			return;
		}
		for (String bizId : bizIds(Observations.dataGrid(observation, binding))) {
			if (! before.contains(bizId)) {
				inlineRow = new InlineRow(context, binding, bizId);
				return;
			}
		}
		throw new IllegalStateException("<dataGridNew/> on [" + binding + "] neither zoomed in nor showed a new row");
	}

	/**
	 * Zooms into a row of a data grid, pushing a context for the frame.
	 *
	 * @param zoom the step; never {@code null}
	 */
	@Override
	public void executeDataGridZoom(@Nonnull DataGridZoom zoom) {
		zoomIntoRow(zoom, zoom.getBinding());
	}

	/**
	 * Edits a row of a data grid: for an inline grid, makes it the row whose cells the next steps address; otherwise
	 * zooms into it, as SmartClient's edit does.
	 *
	 * @param edit the step; never {@code null}
	 */
	@Override
	public void executeDataGridEdit(@Nonnull DataGridEdit edit) {
		EngineContext context = editContext(edit);
		EngineContext.Conversation conversation = conversation(context, edit);
		String binding = edit.getBinding();
		Map<String, Object> grid = Observations.dataGrid(conversation.observation(), binding);
		if (Boolean.TRUE.equals(grid.get(AgentToolNames.INLINE_KEY))) {
			inlineRow = new InlineRow(context, binding, gridRow(context, conversation, binding, grid, edit));
			return;
		}
		zoomIntoRow(edit, binding);
	}

	/**
	 * Zooms into a row of a data grid, pushing a context for the frame.
	 *
	 * @param step the step naming the row; never {@code null}
	 * @param binding the grid's binding; never {@code null}
	 */
	private void zoomIntoRow(@Nonnull GridRowStep step, @Nonnull String binding) {
		EngineContext context = editContext(step);
		EngineContext.Conversation conversation = conversation(context, step);
		Map<String, Object> grid = Observations.dataGrid(conversation.observation(), binding);
		Map<String, Object> arguments = conversationArguments(conversation);
		arguments.put(AgentToolNames.BINDING_KEY, binding);
		arguments.put(AgentToolNames.ROW_KEY, gridRow(context, conversation, binding, grid, step));
		if (observed(conversation, call(AgentToolNames.ZOOM_IN, arguments)) != null) {
			pushFrame(context, conversation);
		}
	}

	/**
	 * Removes a row of a data grid.
	 *
	 * @param remove the step; never {@code null}
	 */
	@Override
	public void executeDataGridRemove(@Nonnull DataGridRemove remove) {
		rowOperation(remove, remove.getBinding(), AgentToolNames.REMOVE);
	}

	/**
	 * Selects a row of a data grid.
	 *
	 * @param select the step; never {@code null}
	 */
	@Override
	public void executeDataGridSelect(@Nonnull DataGridSelect select) {
		rowOperation(select, select.getBinding(), AgentToolNames.SELECT);
	}

	/**
	 * Runs a tool on a row of a data grid that stays in the frame.
	 *
	 * @param step the step naming the row; never {@code null}
	 * @param binding the grid's binding; never {@code null}
	 * @param tool {@value AgentToolNames#REMOVE} or {@value AgentToolNames#SELECT}; never {@code null}
	 */
	private void rowOperation(@Nonnull GridRowStep step, @Nonnull String binding, @Nonnull String tool) {
		EngineContext context = editContext(step);
		EngineContext.Conversation conversation = conversation(context, step);
		Map<String, Object> grid = Observations.dataGrid(conversation.observation(), binding);
		Map<String, Object> arguments = conversationArguments(conversation);
		arguments.put(AgentToolNames.BINDING_KEY, binding);
		arguments.put(AgentToolNames.ROW_KEY, gridRow(context, conversation, binding, grid, step));
		observed(conversation, call(tool, arguments));
	}

	@Override
	public void executeDataGridMove(@Nonnull DataGridMove move) {
		throw notYetSupported(move);
	}

	@Override
	public void executeDataGridLink(@Nonnull DataGridLink link) {
		throw notYetSupported(link);
	}

	@Override
	public void executeListMembershipMove(@Nonnull ListMembershipMove move) {
		throw notYetSupported(move);
	}

	/**
	 * Makes a new record from a list: on a list view, opens a new record of the list's document in a new conversation;
	 * on an edit view, adds through the list grid, which opens a frame or a new conversation. Pushes a context for it.
	 *
	 * @param nu the step; never {@code null}
	 */
	@Override
	public void executeListGridNew(@Nonnull ListGridNew nu) {
		EngineContext context = context(nu);
		String queryName = nu.getQueryName();
		String documentName = nu.getDocumentName();
		String modelName = nu.getModelName();
		if (context.getViewType() == ViewType.list) {
			EngineContext list = listContext(context, nu.getModuleName(), queryName, documentName, modelName);
			openInNewContext(Objects.requireNonNull(list.getModuleName()), Objects.requireNonNull(list.getDocumentName()), null);
			return;
		}
		EngineContext.Conversation conversation = conversation(context, nu);
		Map<String, Object> grid = listGridOf(conversation, queryName, documentName, modelName);
		Map<String, Object> arguments = conversationArguments(conversation);
		arguments.put(AgentToolNames.BINDING_KEY, grid.get(AgentToolNames.NAME_KEY));
		enterFromListGrid(context, conversation, call(AgentToolNames.ADD, arguments));
	}

	/**
	 * Opens a row of a list: on a list view, finds the row in the list's pages and opens it in a new conversation; on
	 * an edit view, zooms in through the list grid, which opens a frame or a new conversation. Pushes a context for it.
	 *
	 * @param zoom the step; never {@code null}
	 */
	@Override
	public void executeListGridZoom(@Nonnull ListGridZoom zoom) {
		EngineContext context = context(zoom);
		String moduleName = zoom.getModuleName();
		String queryName = zoom.getQueryName();
		String documentName = zoom.getDocumentName();
		String modelName = zoom.getModelName();
		// the step's own identifier names the zoom: the list's filter and sort are kept under the list's
		EngineContext.ListCriteria criteria = context.criteria(NavigateList.listGridIdentifier(context, moduleName, queryName, documentName, modelName));
		if (context.getViewType() == ViewType.list) {
			EngineContext list = listContext(context, moduleName, queryName, documentName, modelName);
			openInNewContext(Objects.requireNonNull(list.getModuleName()),
								Objects.requireNonNull(list.getDocumentName()),
								listRow(list, criteria, zoom));
			return;
		}
		EngineContext.Conversation conversation = conversation(context, zoom);
		Map<String, Object> arguments = listGridRowArguments(context, conversation, listGridOf(conversation, queryName, documentName, modelName), criteria, zoom);
		enterFromListGrid(context, conversation, call(AgentToolNames.ZOOM_IN, arguments));
	}

	/**
	 * Selects a row of a list grid on an edit view, which sets its selected id binding and runs its selected handlers.
	 * On a list view, where selecting changes nothing on the server, the row must be in the list.
	 *
	 * @param select the step; never {@code null}
	 */
	@Override
	public void executeListGridSelect(@Nonnull ListGridSelect select) {
		EngineContext context = context(select);
		String moduleName = select.getModuleName();
		String queryName = select.getQueryName();
		String documentName = select.getDocumentName();
		String modelName = select.getModelName();
		// the step's own identifier names the selection: the list's filter and sort are kept under the list's
		EngineContext.ListCriteria criteria = context.criteria(NavigateList.listGridIdentifier(context, moduleName, queryName, documentName, modelName));
		if (context.getViewType() == ViewType.list) {
			// selecting a row of a list view changes nothing on the server: the row must be there
			listRow(listContext(context, moduleName, queryName, documentName, modelName), criteria, select);
			return;
		}
		EngineContext.Conversation conversation = conversation(context, select);
		Map<String, Object> arguments = listGridRowArguments(context, conversation, listGridOf(conversation, queryName, documentName, modelName), criteria, select);
		observed(conversation, call(AgentToolNames.SELECT, arguments));
	}

	/**
	 * Finds the list grid a step names in the conversation's observation.
	 *
	 * @param conversation the conversation; never {@code null}
	 * @param queryName the step's query, or {@code null}
	 * @param documentName the step's document, or {@code null}
	 * @param modelName the step's model, or {@code null}
	 * @return the observed grid; never {@code null}
	 * @throws IllegalStateException if the view shows no such list grid
	 */
	private static @Nonnull Map<String, Object> listGridOf(@Nonnull EngineContext.Conversation conversation,
															@Nullable String queryName,
															@Nullable String documentName,
															@Nullable String modelName) {
		return Observations.listGrid(conversation.observation(), listName(queryName, documentName), modelName);
	}

	/**
	 * Builds the arguments that name a row of a list grid: the grid by its name and the row the step names, in the list
	 * as the grid's filter and sort leave it.
	 *
	 * @param context the step's context; never {@code null}
	 * @param conversation its conversation; never {@code null}
	 * @param grid the observed list grid; never {@code null}
	 * @param criteria the list's filter and sort; never {@code null}
	 * @param step the step; never {@code null}
	 * @return the arguments; never {@code null}
	 */
	private @Nonnull Map<String, Object> listGridRowArguments(@Nonnull EngineContext context,
																@Nonnull EngineContext.Conversation conversation,
																@Nonnull Map<String, Object> grid,
																@Nonnull EngineContext.ListCriteria criteria,
																@Nonnull GridRowStep step) {
		String name = Objects.requireNonNull((String) grid.get(AgentToolNames.NAME_KEY), "A list grid with no name");
		Map<String, Object> result = conversationArguments(conversation);
		result.put(AgentToolNames.BINDING_KEY, name);
		// the observation's rows are the list as it lists itself: a filtered or sorted list is read with the rows tool
		String row = criteria.isEmpty() ?
						gridRow(context, conversation, name, grid, step) :
						bizIdOf(listedRow(viewListRead(context, conversation, grid).with(criteria), step));
		result.put(AgentToolNames.ROW_KEY, row);
		return result;
	}

	/**
	 * Pushes a context for what a list grid's New or row opened: the root of a new conversation when the answer names
	 * the conversation it was opened from ({@code openedFrom}), else the next frame of this conversation when the
	 * answer's zoom path is deeper, else the root of the conversation the answer starts.
	 *
	 * @param context the list grid's context; never {@code null}
	 * @param conversation its conversation; never {@code null}
	 * @param answer the engine's answer; never {@code null}
	 */
	private void enterFromListGrid(@Nonnull EngineContext context, @Nonnull EngineContext.Conversation conversation, @Nonnull AgentAnswer answer) {
		Map<String, Object> observation = result(answer);
		if (observation == null) {
			return;
		}
		if ((! observation.containsKey(AgentToolNames.OPENED_FROM_KEY)) && (Observations.depth(observation) > context.getDepth())) {
			conversation.observed(c(observation), observation);
			pushFrame(context, conversation);
			return;
		}
		pushRoot(new EngineContext.Conversation(c(observation), observation));
	}

	/**
	 * Returns the name a list grid on an edit view goes by: its query's, or for a document's default query, the
	 * document's, as {@link NavigateList#listGridIdentifier} names it.
	 *
	 * @param queryName the step's query, or {@code null}
	 * @param documentName the step's document, or {@code null}
	 * @return the name, or {@code null} if the step names neither
	 */
	private static @Nullable String listName(@Nullable String queryName, @Nullable String documentName) {
		return (queryName == null) ? documentName : queryName;
	}

	/**
	 * Resolves the list a list grid step names, or the list the context shows, to a context with its driving
	 * document.
	 *
	 * @param context the step's list context; never {@code null}
	 * @param moduleName the step's module, or {@code null}
	 * @param queryName the step's query, or {@code null}
	 * @param documentName the step's document, or {@code null}
	 * @param modelName the step's model, or {@code null}
	 * @return a context (not pushed) holding the list and its driving document; never {@code null}
	 */
	private @Nonnull EngineContext listContext(@Nonnull EngineContext context,
												@Nullable String moduleName,
												@Nullable String queryName,
												@Nullable String documentName,
												@Nullable String modelName) {
		PushListContext list = context.getList();
		if ((moduleName != null) || (queryName != null) || (documentName != null) || (modelName != null) || (list == null)) {
			list = new PushListContext();
			list.setModuleName((moduleName == null) ? Objects.requireNonNull(context.getModuleName(), "The context has no module") : moduleName);
			list.setQueryName(queryName);
			list.setDocumentName((documentName == null) && (queryName == null) ? context.getDocumentName() : documentName);
			list.setModelName(modelName);
		}
		return newContext(list, new EngineContext());
	}

	/**
	 * Finds the bizId of the row a list grid step names in a list view's list, as its filter and sort leave it.
	 *
	 * @param list the list's context; never {@code null}
	 * @param criteria the list's filter and sort; never {@code null}
	 * @param step the step naming the row; never {@code null}
	 * @return the bizId; never {@code null}
	 * @throws IllegalStateException if no row is at the position or contains the text
	 */
	private @Nonnull String listRow(@Nonnull EngineContext list, @Nonnull EngineContext.ListCriteria criteria, @Nonnull GridRowStep step) {
		return bizIdOf(listedRow(listViewRead(list).with(criteria), step));
	}

	/**
	 * Returns a row's bizId.
	 *
	 * @param row the row as the tools answer it; never {@code null}
	 * @return the bizId; never {@code null}
	 */
	private static @Nonnull String bizIdOf(@Nonnull Map<String, Object> row) {
		return Objects.requireNonNull((String) row.get(Bean.DOCUMENT_ID), "A row with no bizId");
	}

	/**
	 * How a list grid step reads a list's rows, as its filter and sort leave them: a list view's list through the
	 * {@value AgentToolNames#QUERY} tool, or a list grid on an edit view through the {@value AgentToolNames#ROWS} tool.
	 *
	 * @param tool {@value AgentToolNames#QUERY} or {@value AgentToolNames#ROWS}; never {@code null}
	 * @param arguments the tool's arguments, with the filter and sort, without the page's start; never {@code null}
	 * @param startKey the argument of the page's first row; never {@code null}
	 * @param grid the list grid's name, whose page the {@value AgentToolNames#ROWS} tool's observation holds, or {@code null} for
	 * 			the {@value AgentToolNames#QUERY} tool, which answers the page itself
	 * @param document the rows' document, to show their values as display text, or {@code null} to leave the values as
	 * 			the tools answer them
	 */
	private record ListRead(@Nonnull String tool,
							@Nonnull Map<String, Object> arguments,
							@Nonnull String startKey,
							@Nullable String grid,
							@Nullable Document document) {
		/**
		 * Returns this read with a filter and sort.
		 *
		 * @param criteria the filter and sort; never {@code null}
		 * @return a new read; never {@code null}
		 */
		@Nonnull ListRead with(@Nonnull EngineContext.ListCriteria criteria) {
			Map<String, Object> result = new LinkedHashMap<>(arguments);
			List<Map<String, Object>> terms = criteria.filterTerms();
			if (! terms.isEmpty()) {
				result.put(AgentToolNames.FILTER_KEY, terms);
			}
			Map<String, Object> sort = criteria.sort();
			if (sort != null) {
				result.put(AgentToolNames.SORT_KEY, List.of(sort));
			}
			return new ListRead(tool, result, startKey, grid, document);
		}
	}

	/**
	 * Builds the read of the list a list grid step names, as it lists itself: the list view's list (or another the step
	 * names), or a list grid on the edit view.
	 *
	 * @param context the step's context; never {@code null}
	 * @param step the step; never {@code null}
	 * @param moduleName the step's module, or {@code null}
	 * @param queryName the step's query, or {@code null}
	 * @param documentName the step's document, or {@code null}
	 * @param modelName the step's model, or {@code null}
	 * @return the read; never {@code null}
	 */
	private @Nonnull ListRead listRead(@Nonnull EngineContext context,
										@Nonnull Step step,
										@Nullable String moduleName,
										@Nullable String queryName,
										@Nullable String documentName,
										@Nullable String modelName) {
		if (context.getViewType() == ViewType.list) {
			return listViewRead(listContext(context, moduleName, queryName, documentName, modelName));
		}
		EngineContext.Conversation conversation = conversation(context, step);
		return viewListRead(context, conversation, listGridOf(conversation, queryName, documentName, modelName));
	}

	/**
	 * Builds the read of a list view's list, as it lists itself, through the {@value AgentToolNames#QUERY} tool.
	 *
	 * @param list the list's context; never {@code null}
	 * @return the read; never {@code null}
	 */
	private static @Nonnull ListRead listViewRead(@Nonnull EngineContext list) {
		return new ListRead(AgentToolNames.QUERY, queryArguments(Objects.requireNonNull(list.getList())), AgentToolNames.START_KEY, null, documentOf(list));
	}

	/**
	 * Builds the read of a list grid on an edit view, as it lists itself, through the {@value AgentToolNames#ROWS} tool.
	 *
	 * @param context the edit view's context; never {@code null}
	 * @param conversation its conversation; never {@code null}
	 * @param grid the observed list grid; never {@code null}
	 * @return the read; never {@code null}
	 */
	private static @Nonnull ListRead viewListRead(@Nonnull EngineContext context,
													@Nonnull EngineContext.Conversation conversation,
													@Nonnull Map<String, Object> grid) {
		String name = Objects.requireNonNull((String) grid.get(AgentToolNames.NAME_KEY), "A list grid with no name");
		Map<String, Object> arguments = conversationArguments(conversation);
		arguments.put(AgentToolNames.BINDING_KEY, name);
		arguments.put(AgentToolNames.LIMIT_KEY, Integer.valueOf(AgentToolNames.MAX_ROWS_LIMIT));
		return new ListRead(AgentToolNames.ROWS, arguments, AgentToolNames.OFFSET_KEY, name, rowDocument(context, grid));
	}

	/**
	 * Reads a page of a list, as its filter and sort leave it.
	 *
	 * @param read the read; never {@code null}
	 * @param start the page's first row, from 0
	 * @return the page: its rows ({@value AgentToolNames#ROWS_KEY}) and whether more follow; never {@code null}
	 * @throws IllegalStateException if the engine refuses the read
	 */
	private @Nonnull Map<String, Object> listPage(@Nonnull ListRead read, int start) {
		Map<String, Object> arguments = new LinkedHashMap<>(read.arguments());
		arguments.put(read.startKey(), Integer.valueOf(start));
		Map<String, Object> page = result(call(read.tool(), arguments));
		if (page == null) {
			throw new IllegalStateException("The list cannot be read: " + lastRefusal());
		}
		String grid = read.grid();
		// the rows tool answers an observation with the page in its grid; the query tool answers the page itself
		return (grid == null) ? page : Observations.grid(page, grid);
	}

	/**
	 * Finds the row a step names in a list's pages: the row at its position, or the first row with a value whose display
	 * text contains its text.
	 *
	 * @param read the list's read; never {@code null}
	 * @param step the step naming the row; never {@code null}
	 * @return the row, with its values as display text; never {@code null}
	 * @throws IllegalStateException if no row is at the position or contains the text
	 */
	private @Nonnull Map<String, Object> listedRow(@Nonnull ListRead read, @Nonnull GridRowStep step) {
		Integer row = step.getRow();
		String rowContaining = step.getRowContaining();
		String text = (rowContaining == null) ? null : substituteTokens(rowContaining);
		int start = 0;
		while (true) {
			Map<String, Object> page = listPage(read, start);
			List<Map<String, Object>> rows = displayed(read.document(), Observations.list(page, AgentToolNames.ROWS_KEY));
			for (int i = 0, l = rows.size(); i < l; i++) {
				Map<String, Object> candidate = rows.get(i);
				if ((row == null) ? Observations.contains(candidate, Objects.requireNonNull(text)) : (row.intValue() == start + i)) {
					return candidate;
				}
			}
			if (rows.isEmpty() || (! Observations.hasMore(page, start + rows.size()))) {
				throw new IllegalStateException("The list has no " + describeRow(step));
			}
			start += rows.size();
		}
	}

	/**
	 * Keeps the display text of a list's cell in a capture step's variable, trimmed, or the part of it the step's
	 * pattern picks.
	 *
	 * @param capture the step; never {@code null}
	 * @throws IllegalStateException if the list has no such row or column, the cell shows nothing, or the pattern does
	 * 			not match it or finds nothing in it
	 */
	private void captureListCell(@Nonnull CaptureCell capture) {
		EngineContext context = context(capture);
		ListRead read = listRead(context, capture, capture.getModuleName(), capture.getQueryName(), capture.getDocumentName(), capture.getModelName());
		Map<String, Object> row = listedRow(read.with(context.criteria(capture.getIdentifier(context))), capture);
		String column = capture.getColumn();
		String variable = capture.getVariable();
		if (! ((row.get(AgentToolNames.VALUES_KEY) instanceof Map<?, ?> values) && values.containsKey(column))) {
			throw new IllegalStateException(String.format("The list has no column [%s] to keep in {var:%s}", column, variable));
		}
		keepCapture(capture, "Column [" + column + "] of the " + describeRow(capture), values.get(column));
	}

	/**
	 * Counts the rows of a list, as its filter and sort leave it, that contain some text, through every page.
	 *
	 * @param read the list's read; never {@code null}
	 * @param rowContaining the text the rows counted contain, or {@code null} for every row
	 * @return the count
	 */
	private int countRows(@Nonnull ListRead read, @Nullable String rowContaining) {
		int result = 0;
		int start = 0;
		while (true) {
			Map<String, Object> page = listPage(read, start);
			List<Map<String, Object>> rows = Observations.list(page, AgentToolNames.ROWS_KEY);
			result += Observations.count(displayed(read.document(), rows), rowContaining);
			if (rows.isEmpty() || (! Observations.hasMore(page, start + rows.size()))) {
				return result;
			}
			start += rows.size();
		}
	}

	/**
	 * Starts the {@value AgentToolNames#QUERY} tool's arguments for a list: a list of a document's default query names the document
	 * as its query (ContextualExecutor.newContext), and is passed as the document; a list of a model is passed as its
	 * document and model, as the menu names it.
	 *
	 * @param push the list; never {@code null}
	 * @return a new mutable map; never {@code null}
	 */
	private static @Nonnull Map<String, Object> queryArguments(@Nonnull PushListContext push) {
		String moduleName = Objects.requireNonNull(push.getModuleName());
		String modelName = push.getModelName();
		Map<String, Object> result = new LinkedHashMap<>();
		result.put(AgentToolNames.MODULE_KEY, moduleName);
		if (modelName == null) {
			String queryName = Objects.requireNonNull(push.getQueryName());
			result.put((customer().getModule(moduleName).getMetaDataQuery(queryName) == null) ? AgentToolNames.DOCUMENT_KEY : AgentToolNames.QUERY, queryName);
		}
		else {
			result.put(AgentToolNames.DOCUMENT_KEY, Objects.requireNonNull(push.getDocumentName()));
			result.put(AgentToolNames.MODEL_KEY, modelName);
		}
		result.put(AgentToolNames.LIMIT_KEY, Integer.valueOf(AgentToolNames.MAX_QUERY_LIMIT));
		return result;
	}

	/**
	 * Returns the document a grid's rows on an edit view are of: a data grid's collection's, or a list grid's query's
	 * driving document.
	 *
	 * @param context the view's context; never {@code null}
	 * @param grid the observed grid; never {@code null}
	 * @return the document, or {@code null} for a grid of a model
	 */
	private static @Nullable Document rowDocument(@Nonnull EngineContext context, @Nonnull Map<String, Object> grid) {
		Customer customer = customer();
		Module module = moduleOf(context);
		if (grid.get(AgentToolNames.BINDING_KEY) instanceof String binding) {
			Document document = documentOf(context);
			Attribute attribute = BindUtil.getMetaDataForBinding(customer, module, document, binding).getAttribute();
			return (attribute instanceof Relation relation) ? module.getDocument(customer, relation.getDocumentName()) : null;
		}
		if (grid.get(AgentToolNames.QUERY_KEY) instanceof String queryName) {
			MetaDataQueryDefinition query = module.getMetaDataQuery(queryName);
			// as the list grid does, a query name that is not a query is a document's default query
			return (query == null) ?
						module.getDocument(customer, queryName) :
						query.getDocumentModule(customer).getDocument(customer, query.getDocumentName());
		}
		return null;
	}

	/**
	 * Returns rows with each value as a browser's grid shows it: its display text, with the attribute's converter.
	 * A value whose binding is not an attribute that takes display text (such as an association) is left as the tools
	 * answer it; the row's description is left as it is.
	 *
	 * @param document the rows' document, or {@code null} to leave the values as the tools answer them
	 * @param rows the rows as the tools answer them; never {@code null}
	 * @return the rows; never {@code null}
	 */
	@SuppressWarnings("unchecked") // a row's values are a JSON object
	private static @Nonnull List<Map<String, Object>> displayed(@Nullable Document document, @Nonnull List<Map<String, Object>> rows) {
		if (document == null) {
			return rows;
		}
		Customer customer = customer();
		Module module = customer.getModule(document.getOwningModuleName());
		List<Map<String, Object>> result = new ArrayList<>(rows.size());
		for (Map<String, Object> row : rows) {
			Map<String, Object> displayed = new LinkedHashMap<>(row);
			if (row.get(AgentToolNames.VALUES_KEY) instanceof Map<?, ?> values) {
				Map<String, Object> texts = new LinkedHashMap<>();
				for (Map.Entry<String, Object> value : ((Map<String, Object>) values).entrySet()) {
					String binding = value.getKey();
					texts.put(binding, displayed(customer, module, document, binding, value.getValue()));
				}
				displayed.put(AgentToolNames.VALUES_KEY, texts);
			}
			result.add(displayed);
		}
		return result;
	}

	/**
	 * Returns a value as a browser's grid shows it.
	 *
	 * @param customer the customer; never {@code null}
	 * @param module the document's module; never {@code null}
	 * @param document the row's document; never {@code null}
	 * @param binding the column's binding; never {@code null}
	 * @param json the value as the tools answer it, or {@code null}
	 * @return the display text, or the value as the tools answer it if its binding takes no display text
	 */
	private static @Nullable Object displayed(@Nonnull Customer customer,
												@Nonnull Module module,
												@Nonnull Document document,
												@Nonnull String binding,
												@Nullable Object json) {
		if ((json == null) || (json instanceof Map<?, ?>) || (json instanceof List<?>)) {
			return json;
		}
		Attribute attribute = BindUtil.getMetaDataForBinding(customer, module, document, binding).getAttribute();
		return ((attribute == null) || (! AgentValues.isSupported(attribute.getAttributeType()))) ? json : DisplayText.toDisplay(customer, attribute, binding, json);
	}

	/**
	 * Opens a record in a new conversation and pushes a context for its root frame.
	 *
	 * @param moduleName the record's module; never {@code null}
	 * @param documentName the record's document; never {@code null}
	 * @param bizId the record's bizId, or {@code null} for a new record
	 */
	private void openInNewContext(@Nonnull String moduleName, @Nonnull String documentName, @Nullable String bizId) {
		Map<String, Object> arguments = new LinkedHashMap<>();
		arguments.put(AgentToolNames.MODULE_KEY, moduleName);
		arguments.put(AgentToolNames.DOCUMENT_KEY, documentName);
		if (bizId != null) {
			arguments.put(Bean.DOCUMENT_ID, bizId);
		}
		Map<String, Object> observation = result(call(AgentToolNames.OPEN, arguments));
		if (observation != null) {
			pushRoot(new EngineContext.Conversation(c(observation), observation));
		}
	}

	/**
	 * Returns the bizId of the row of a grid on the view that a step names, reading further pages through the
	 * {@value AgentToolNames#ROWS} tool when the observation's first rows do not have it.
	 *
	 * @param context the view's context; never {@code null}
	 * @param conversation the conversation; never {@code null}
	 * @param binding the grid's binding or name; never {@code null}
	 * @param grid the observed grid; never {@code null}
	 * @param step the step naming the row; never {@code null}
	 * @return the bizId; never {@code null}
	 * @throws IllegalStateException if no row is at the position or contains the text
	 */
	private @Nonnull String gridRow(@Nonnull EngineContext context,
									@Nonnull EngineContext.Conversation conversation,
									@Nonnull String binding,
									@Nonnull Map<String, Object> grid,
									@Nonnull GridRowStep step) {
		Integer row = step.getRow();
		String rowContaining = step.getRowContaining();
		if (rowContaining != null) {
			rowContaining = substituteTokens(rowContaining);
		}
		Document document = rowDocument(context, grid);
		String result = Observations.rowBizId(displayed(document, Observations.list(grid, AgentToolNames.ROWS_KEY)), row, rowContaining);
		if ((result == null) && Boolean.TRUE.equals(grid.get(AgentToolNames.TRUNCATED_KEY))) {
			Map<String, Object> arguments = conversationArguments(conversation);
			arguments.put(AgentToolNames.BINDING_KEY, binding);
			arguments.put(AgentToolNames.LIMIT_KEY, Integer.valueOf(AgentToolNames.MAX_ROWS_LIMIT));
			result = pagedRow(AgentToolNames.ROWS, arguments, AgentToolNames.OFFSET_KEY, step, document);
		}
		if (result == null) {
			throw new IllegalStateException("[" + binding + "] has no " + describeRow(step));
		}
		return result;
	}

	/**
	 * Pages through a tool's rows to the row a step names.
	 *
	 * @param tool the tool that answers pages of rows; never {@code null}
	 * @param arguments the tool's arguments without the page's start; never {@code null}
	 * @param startKey the argument of the page's first row; never {@code null}
	 * @param step the step naming the row; never {@code null}
	 * @param document the rows' document, to match their values' display text, or {@code null} to match the values as
	 * 			the tools answer them
	 * @return the bizId, or {@code null} if no row is at the position or contains the text
	 */
	private @Nullable String pagedRow(@Nonnull String tool,
										@Nonnull Map<String, Object> arguments,
										@Nonnull String startKey,
										@Nonnull GridRowStep step,
										@Nullable Document document) {
		Integer row = step.getRow();
		String rowContaining = step.getRowContaining();
		if (rowContaining != null) {
			rowContaining = substituteTokens(rowContaining);
		}
		int start = 0;
		while (true) {
			arguments.put(startKey, Integer.valueOf(start));
			Map<String, Object> page = result(call(tool, arguments));
			if (page == null) {
				throw new IllegalStateException("The rows cannot be read: " + lastRefusal());
			}
			// the rows tool answers an observation with the page in its grid; query and find answer the page itself
			Map<String, Object> source = page.containsKey(AgentToolNames.GRIDS_KEY) ?
											Observations.grid(page, (String) Objects.requireNonNull(arguments.get(AgentToolNames.BINDING_KEY))) :
											page;
			List<Map<String, Object>> rows = Observations.list(source, AgentToolNames.ROWS_KEY);
			Integer index = (row == null) ? null : Integer.valueOf(row.intValue() - start);
			String result = Observations.rowBizId(displayed(document, rows), index, rowContaining);
			if ((result != null) || rows.isEmpty() || (! Observations.hasMore(source, start + rows.size()))) {
				return result;
			}
			start += rows.size();
		}
	}

	/**
	 * Describes the row a step names, for a failure message.
	 *
	 * @param step the step; never {@code null}
	 * @return the description; never {@code null}
	 */
	private @Nonnull String describeRow(@Nonnull GridRowStep step) {
		Integer row = step.getRow();
		return (row != null) ? "row " + row : "row containing '" + substituteTokens(String.valueOf(step.getRowContaining())) + "'";
	}

	/**
	 * Returns the bizIds of a grid's observed rows.
	 *
	 * @param grid the grid; never {@code null}
	 * @return the bizIds; never {@code null}
	 */
	private static @Nonnull Set<String> bizIds(@Nonnull Map<String, Object> grid) {
		Set<String> result = new HashSet<>();
		for (Map<String, Object> row : Observations.list(grid, AgentToolNames.ROWS_KEY)) {
			result.add((String) row.get(Bean.DOCUMENT_ID));
		}
		return result;
	}

	/**
	 * Asserts how many rows of a grid contain some text, or how many it has, as a browser shows them: a list view's rows
	 * (its list, or the list the step names) through the {@value AgentToolNames#QUERY} tool, and a list grid on the current edit view
	 * whose list has a filter or a sort through the {@value AgentToolNames#ROWS} tool, each with the list's filter and sort (see
	 * {@link #executeListGridFilter}); any other grid on the edit view (a data grid by binding, or a list grid with
	 * neither) from a fresh observation. Values are matched as their display text. Under None it does nothing, as in a
	 * browser; a browser still waits out the step's timeout there, for rows a job adds, which the engine has no need of
	 * (it runs no jobs, and has no waits).
	 *
	 * @param test the step; never {@code null}
	 */
	@Override
	public void executeTestGridRows(@Nonnull TestGridRows test) {
		if (isNoneStrategy()) {
			return;
		}
		EngineContext context = context(test);
		String containing = test.getRowContaining();
		String rowContaining = (containing == null) ? null : substituteTokens(containing);
		// a list grid's filter and sort apply; a data grid (named by its binding) has neither
		EngineContext.ListCriteria criteria = (test.getBinding() == null) ? context.criteria(test.getIdentifier(context)) : EngineContext.ListCriteria.NONE;
		int rows = ((context.getViewType() == ViewType.list) || (! criteria.isEmpty())) ?
						countRows(listRead(context, test, test.getModuleName(), test.getQueryName(), test.getDocumentName(), test.getModelName()).with(criteria),
									rowContaining) :
						viewGridRows(context, test, rowContaining);
		Integer min = test.getMinRows();
		Integer max = test.getMaxRows();
		String range;
		if (min == null) {
			range = "at most " + max;
		}
		else if (max == null) {
			range = "at least " + min;
		}
		else {
			range = min + " to " + max;
		}
		String within = (rowContaining == null) ? "" : " containing '" + rowContaining + "'";
		check(((min == null) || (rows >= min.intValue())) && ((max == null) || (rows <= max.intValue())),
				() -> String.format("expected %s rows%s but found %d", range, within, Integer.valueOf(rows)));
	}

	/**
	 * Counts the rows of a grid on the current edit view, from a fresh observation.
	 *
	 * @param context the edit view's context; never {@code null}
	 * @param test the step; never {@code null}
	 * @param rowContaining the text the rows counted contain, or {@code null} for every row
	 * @return the count
	 */
	private int viewGridRows(@Nonnull EngineContext context, @Nonnull TestGridRows test, @Nullable String rowContaining) {
		EngineContext.Conversation conversation = conversation(context, test);
		Map<String, Object> observation = observed(conversation, call(AgentToolNames.OBSERVE, conversationArguments(conversation)));
		if (observation == null) {
			throw new IllegalStateException("The view cannot be observed: " + lastRefusal());
		}
		String binding = test.getBinding();
		Map<String, Object> grid = (binding == null) ?
										Observations.listGrid(observation, listName(test.getQueryName(), test.getDocumentName()), test.getModelName()) :
										Observations.dataGrid(observation, binding);
		if (Boolean.TRUE.equals(grid.get(AgentToolNames.TRUNCATED_KEY))) {
			throw new NotYetSupportedException(NOT_YET_SUPPORTED + "testGridRows of a grid with more rows than the observation shows");
		}
		return Observations.count(displayed(rowDocument(context, grid), Observations.list(grid, AgentToolNames.ROWS_KEY)), rowContaining);
	}

	/**
	 * Filters a column of a list, or clears the column's filter, as a browser's column filter does: the filter is kept
	 * with the list's other column filters (all of which must match) and applies to every later read of the list
	 * ({@code <testGridRows/>}, {@code <listGridZoom/>}, {@code <listGridSelect/>}, {@code <captureCell/>}) until it is
	 * cleared. The value is the column's display text, turned into the column's typed value as a browser reads it (see
	 * {@link #filterTerms}). The list is read once with the filter, as a browser fetches it, so a filter the list cannot
	 * take fails this step, with the engine's reason. A variant domain's not equals is a term per value it names, so the
	 * list's filters may need more terms than the tools take ({@value AgentToolNames#MAX_FILTER_TERMS}), which a
	 * browser's list does not limit: such a filter is not supported, and the list keeps its old filters.
	 *
	 * @param filter the step; never {@code null}
	 * @throws NotYetSupportedException if the list's filters would need more terms than the tools take
	 */
	@Override
	public void executeListGridFilter(@Nonnull ListGridFilter filter) {
		EngineContext context = context(filter);
		String column = filter.getColumn();
		ListRead read = listRead(context, filter, filter.getModuleName(), filter.getQueryName(), filter.getDocumentName(), filter.getModelName());
		String value = filter.getValue();
		List<Map<String, Object>> terms = (value == null) ?
											null :
											filterTerms(read.document(), column, filter.getEffectiveOperator(), substituteTokens(value));
		String identifier = filter.getIdentifier(context);
		EngineContext.ListCriteria criteria = context.criteria(identifier).withFilter(column, terms);
		int count = criteria.filterTerms().size();
		if (count > AgentToolNames.MAX_FILTER_TERMS) {
			throw new NotYetSupportedException(NOT_YET_SUPPORTED + "listGridFilter on [" + column + "] would filter the list by " + count +
												" terms, and the query and rows tools take at most " + AgentToolNames.MAX_FILTER_TERMS);
		}
		applyCriteria(context, identifier, read, criteria);
	}

	/**
	 * Clears every column filter of a list, as a browser's clear does; the sort stays. The list is read once without
	 * them, as a browser fetches it.
	 *
	 * @param clear the step; never {@code null}
	 */
	@Override
	public void executeListGridClearFilter(@Nonnull ListGridClearFilter clear) {
		EngineContext context = context(clear);
		ListRead read = listRead(context, clear, clear.getModuleName(), clear.getQueryName(), clear.getDocumentName(), clear.getModelName());
		String identifier = clear.getIdentifier(context);
		applyCriteria(context, identifier, read, context.criteria(identifier).withoutFilters());
	}

	/**
	 * Sorts a list by a column alone, as a click on a browser's column title does; the filters stay. The list is read
	 * once in that order, so a column the list cannot sort by fails this step, with the engine's reason.
	 *
	 * @param sort the step; never {@code null}
	 */
	@Override
	public void executeListGridSort(@Nonnull ListGridSort sort) {
		EngineContext context = context(sort);
		ListRead read = listRead(context, sort, sort.getModuleName(), sort.getQueryName(), sort.getDocumentName(), sort.getModelName());
		Map<String, Object> term = new LinkedHashMap<>();
		term.put(AgentToolNames.BINDING_KEY, sort.getColumn());
		term.put(AgentToolNames.DIRECTION_KEY, Boolean.TRUE.equals(sort.getDescending()) ? SortDirection.descending.name() : SortDirection.ascending.name());
		String identifier = sort.getIdentifier(context);
		applyCriteria(context, identifier, read, context.criteria(identifier).withSort(term));
	}

	/**
	 * Presses a list grid's tool. Refresh reads the list again, with its filter and sort, as SmartClient's Refresh
	 * fetches it: the engine reads the list afresh at every step, so the read only checks the list is there. Clear
	 * selection on a list view changes nothing on the server, so it too only checks the list is there; on a list grid of
	 * an edit view it is the {@value AgentToolNames#SELECT} tool with no row, which clears the grid's selection as SmartClient's
	 * Deselect does (its selected id binding and its selected handlers).
	 *
	 * @param tool the step; never {@code null}
	 */
	@Override
	public void executeListGridTool(@Nonnull ListGridTool tool) {
		EngineContext context = context(tool);
		if ((tool.getTool() == ListGridTool.Tool.clearSelection) && (context.getViewType() != ViewType.list)) {
			EngineContext.Conversation conversation = conversation(context, tool);
			Map<String, Object> arguments = conversationArguments(conversation);
			arguments.put(AgentToolNames.BINDING_KEY, listGridOf(conversation, tool.getQueryName(), tool.getDocumentName(), tool.getModelName()).get(AgentToolNames.NAME_KEY));
			observed(conversation, call(AgentToolNames.SELECT, arguments));
			return;
		}
		ListRead read = listRead(context, tool, tool.getModuleName(), tool.getQueryName(), tool.getDocumentName(), tool.getModelName());
		String identifier = tool.getIdentifier(context);
		applyCriteria(context, identifier, read, context.criteria(identifier));
	}

	/**
	 * Reads a list once with a filter and sort, as a browser fetches it when they change, and keeps them for every later
	 * read of the list if the engine takes them. A refusal fails the step, unless the next step is a
	 * {@code <testFailure/>}, which then checks it; the list's filter and sort are then as they were.
	 *
	 * @param context the step's context, which keeps the list's filter and sort; never {@code null}
	 * @param identifier the list's identifier; never {@code null}
	 * @param read the list's read, as it lists itself; never {@code null}
	 * @param criteria the filter and sort; never {@code null}
	 * @throws IllegalStateException if the engine refuses them and the next step is not a {@code <testFailure/>}
	 */
	private void applyCriteria(@Nonnull EngineContext context,
								@Nonnull String identifier,
								@Nonnull ListRead read,
								@Nonnull EngineContext.ListCriteria criteria) {
		ListRead filtered = read.with(criteria);
		Map<String, Object> arguments = new LinkedHashMap<>(filtered.arguments());
		arguments.put(filtered.startKey(), Integer.valueOf(0));
		if (result(call(filtered.tool(), arguments)) != null) {
			context.criteria(identifier, criteria);
		}
	}

	/**
	 * Builds the filter terms of a column filter, as the agent tools take them, from the value as a browser's list grid
	 * reads it (docs/sail.md "Filtering lists"): for an option (an enumeration or a constant domain), the option whose
	 * label, else whose code, is the text; for text, the text; for any other type, the column's typed value, read with
	 * the attribute's converter ({@link DisplayText#toFilterJson}). A variant domain is filtered by its values'
	 * descriptions ({@link #variantTerms}). A date time or timestamp column shown as a date is filtered by the whole local
	 * day, as both browsers filter it ({@link DisplayText#showsOnlyTheDay}): equals is the day, less than before it,
	 * greater than after it, and not equals outside it or no value, which the tools take as the day's date.
	 *
	 * @param document the list's driving document, or {@code null} for a list of a model
	 * @param column the column's binding; never {@code null}
	 * @param operator the operator; never {@code null}
	 * @param text the value as written, with its tokens substituted; never {@code null}
	 * @return the terms; never {@code null}
	 * @throws NotYetSupportedException for a list of a model, whose columns' attributes are not known
	 * @throws IllegalArgumentException if the text names no option, the converter refuses it, a variant domain does
	 * 			not take the operator, or the operator is contains or starts with on a column filtered by the day, which
	 * 			takes neither, as no date column does
	 */
	private static @Nonnull List<Map<String, Object>> filterTerms(@Nullable Document document,
																	@Nonnull String column,
																	@Nonnull FilterOperator operator,
																	@Nonnull String text) {
		if (document == null) {
			throw new NotYetSupportedException(NOT_YET_SUPPORTED + "listGridFilter on a list grid of a model, whose columns are not known");
		}
		Customer customer = customer();
		TargetMetaData target = BindUtil.getMetaDataForBinding(customer, customer.getModule(document.getOwningModuleName()), document, column);
		Attribute attribute = target.getAttribute();
		// the operators are named as the tools name them
		String op = operator.name();
		if (attribute == null) {
			// an implicit attribute holds text
			return List.of(filterTerm(column, op, text));
		}
		DomainType domainType = attribute.getDomainType();
		Document owner = target.getDocument();
		if (domainType == DomainType.variant) {
			return variantTerms(Objects.requireNonNull(owner), attribute, column, operator, text);
		}
		Object value;
		if (domainType == DomainType.constant) {
			value = DisplayText.optionCode(((DocumentImpl) Objects.requireNonNull(owner)).getDomainValues((CustomerImpl) customer, DomainType.constant, attribute, null, true), column, text);
		}
		else if (isText(attribute.getAttributeType())) {
			value = text;
		}
		else {
			value = Objects.requireNonNull(DisplayText.toFilterJson(customer, attribute, column, text));
		}
		if (! DisplayText.showsOnlyTheDay(customer, attribute)) {
			return List.of(filterTerm(column, op, value));
		}
		return switch (operator) {
			// the tools compare a date-time column with the whole day given as a date, one term for each operator
			case equals, lessThan, greaterThan, notEquals -> List.of(filterTerm(column, op, LocalDateTime.parse((String) value).toLocalDate().toString()));
			// contains and starts with: a step error, as a browser fails it for an operator its date filter does not take
			default -> throw new IllegalArgumentException(String.format("[%s] is filtered by the day it shows, by equals, lessThan, greaterThan or notEquals, not %s",
																		column, op));
		};
	}

	/**
	 * Indicates whether an attribute type holds text, which a list filter takes as it is written.
	 *
	 * @param type the type; never {@code null}
	 * @return {@code true} for text, memo, markup, colour and id
	 */
	private static boolean isText(@Nonnull AttributeType type) {
		return switch (type) {
			case text, memo, markup, colour, id -> true;
			default -> false;
		};
	}

	/**
	 * Builds the filter terms of a variant domain column, as both browsers filter one: the text is matched, ignoring
	 * case, against the values' descriptions, and the row's code must be one of the (at most 100) codes whose description
	 * contains it, for {@code contains}, or none of them, for {@code notEquals} (the PrimeFaces Vue list grid's Not
	 * Contains, which also lists the rows with no value, as the tools' {@code notEquals} does), as SmartClientListServlet
	 * finds them (ListModel.getTop100VariantDomainValueCodesFromDescriptionFilter). When no description contains the text,
	 * {@code contains} lists no row (no value is both missing and present: the tools' {@code in} takes one value or more)
	 * and {@code notEquals} every row.
	 *
	 * @param owner the document that holds the attribute; never {@code null}
	 * @param attribute the column's attribute; never {@code null}
	 * @param column the column's binding; never {@code null}
	 * @param operator the operator; never {@code null}
	 * @param text the text, as written, with its tokens substituted; never {@code null}
	 * @return the terms; never {@code null}
	 * @throws IllegalArgumentException for an operator other than {@code contains} and {@code notEquals}, which a
	 * 			browser's variant domain filter does not offer
	 */
	private static @Nonnull List<Map<String, Object>> variantTerms(@Nonnull Document owner,
																	@Nonnull Attribute attribute,
																	@Nonnull String column,
																	@Nonnull FilterOperator operator,
																	@Nonnull String text) {
		if ((operator != FilterOperator.contains) && (operator != FilterOperator.notEquals)) {
			throw new IllegalArgumentException(String.format("[%s] is a variant domain, filtered by contains or notEquals on its descriptions, not %s",
																column, operator));
		}
		AttributeType type = attribute.getAttributeType();
		List<Object> codes = new ArrayList<>();
		for (Object code : ListModel.getTop100VariantDomainValueCodesFromDescriptionFilter(owner, attribute, text)) {
			// a text code and an association's bizId are as the tools take them
			codes.add((code instanceof String) ? code : Objects.requireNonNull(AgentValues.encode(type, code)));
		}
		List<Map<String, Object>> result = new ArrayList<>();
		if (operator == FilterOperator.notEquals) {
			for (Object code : codes) {
				result.add(filterTerm(column, operator.name(), code));
			}
		}
		else if (codes.isEmpty()) {
			result.add(filterTerm(column, FilterOp.NULL.code(), null));
			result.add(filterTerm(column, FilterOp.NOT_NULL.code(), null));
		}
		else {
			result.add(filterTerm(column, FilterOp.IN.code(), codes));
		}
		return result;
	}

	/**
	 * Builds one filter term, as the agent tools take it.
	 *
	 * @param column the column's binding; never {@code null}
	 * @param op the operator's code; never {@code null}
	 * @param value the value, as the agent tools take it, or {@code null} for an operator that takes none
	 * @return a new term; never {@code null}
	 */
	private static @Nonnull Map<String, Object> filterTerm(@Nonnull String column, @Nonnull String op, @Nullable Object value) {
		Map<String, Object> result = new LinkedHashMap<>();
		result.put(AgentToolNames.BINDING_KEY, column);
		result.put(AgentToolNames.OP_KEY, op);
		if (value != null) {
			result.put(AgentToolNames.VALUE_KEY, value);
		}
		return result;
	}

	/**
	 * Picks a lookup's record: the row at a position of its drop down, or the first row containing some text, from the
	 * records {@value AgentToolNames#FIND} answers, then sets the lookup to it.
	 *
	 * @param pick the step; never {@code null}
	 */
	@Override
	public void executeLookupDescriptionPick(@Nonnull LookupDescriptionPick pick) {
		EngineContext context = editContext(pick);
		EngineContext.Conversation conversation = conversation(context, pick);
		String binding = pick.getBinding();
		refuseInlineLookup(context, conversation, binding, pick);
		Map<String, Object> arguments = conversationArguments(conversation);
		arguments.put(AgentToolNames.BINDING_KEY, binding);
		arguments.put(AgentToolNames.LIMIT_KEY, Integer.valueOf(AgentToolNames.MAX_FIND_LIMIT));
		String bizId = pagedRow(AgentToolNames.FIND, arguments, AgentToolNames.START_KEY, pick, null);
		if (bizId == null) {
			throw new IllegalStateException("Lookup [" + binding + "] offers no " + describeRow(pick));
		}
		setLookup(conversation, binding, bizId);
	}

	/**
	 * Searches a lookup's records for the step's text, as a person typing into it, and picks the first, or the first
	 * containing the step's {@code pick}, then sets the lookup to it.
	 *
	 * @param complete the step; never {@code null}
	 */
	@Override
	public void executeLookupDescriptionAutoComplete(@Nonnull LookupDescriptionAutoComplete complete) {
		EngineContext context = editContext(complete);
		EngineContext.Conversation conversation = conversation(context, complete);
		String binding = complete.getBinding();
		refuseInlineLookup(context, conversation, binding, complete);
		String pick = complete.getPick();
		searchLookup(conversation, binding, substituteTokens(complete.getSearch()), (pick == null) ? null : substituteTokens(pick));
	}

	/**
	 * Searches a lookup's records for some text, as a person typing into it, and sets the lookup to the first, or the
	 * first containing some other text.
	 *
	 * @param conversation the conversation; never {@code null}
	 * @param binding the lookup's binding; never {@code null}
	 * @param search the text typed; never {@code null}
	 * @param picked the text the record picked contains, or {@code null} for the first
	 * @throws IllegalStateException if the lookup cannot be searched, or offers no such record
	 */
	private void searchLookup(@Nonnull EngineContext.Conversation conversation,
								@Nonnull String binding,
								@Nonnull String search,
								@Nullable String picked) {
		Map<String, Object> arguments = conversationArguments(conversation);
		arguments.put(AgentToolNames.BINDING_KEY, binding);
		arguments.put(AgentToolNames.TEXT_KEY, search);
		arguments.put(AgentToolNames.LIMIT_KEY, Integer.valueOf(AgentToolNames.MAX_FIND_LIMIT));
		arguments.put(AgentToolNames.START_KEY, Integer.valueOf(0));
		Map<String, Object> found = result(call(AgentToolNames.FIND, arguments));
		if (found == null) {
			// refused, and the next step is a <testFailure/> (or the strategy None), which checks the refusal
			return;
		}
		List<Map<String, Object>> rows = Observations.list(found, AgentToolNames.ROWS_KEY);
		String bizId = (picked == null) ? Observations.rowBizId(rows, Integer.valueOf(0), null) : Observations.rowBizId(rows, null, picked);
		if (bizId == null) {
			throw new IllegalStateException(String.format("Lookup [%s] offers no record for '%s'%s",
															binding, search, (picked == null) ? "" : " containing '" + picked + "'"));
		}
		setLookup(conversation, binding, bizId);
	}

	/**
	 * Fails a lookup step that addresses a cell of an inline grid row, which the tools do not search yet.
	 *
	 * @param context the step's context; never {@code null}
	 * @param conversation the conversation; never {@code null}
	 * @param binding the lookup's binding; never {@code null}
	 * @param step the step; never {@code null}
	 */
	private void refuseInlineLookup(@Nonnull EngineContext context,
									@Nonnull EngineContext.Conversation conversation,
									@Nonnull String binding,
									@Nonnull Step step) {
		if (inlineRow(context, conversation, binding) != null) {
			throw new NotYetSupportedException(NOT_YET_SUPPORTED + opCode(step) + " in a grid cell");
		}
	}

	/**
	 * Sets a lookup to a record.
	 *
	 * @param conversation the conversation; never {@code null}
	 * @param binding the lookup's binding; never {@code null}
	 * @param bizId the record's bizId, or {@code null} to clear the lookup
	 */
	private void setLookup(@Nonnull EngineContext.Conversation conversation, @Nonnull String binding, @Nullable String bizId) {
		Map<String, Object> arguments = conversationArguments(conversation);
		arguments.put(AgentToolNames.BINDING_KEY, binding);
		arguments.put(AgentToolNames.VALUE_KEY, bizId);
		observed(conversation, call(AgentToolNames.SET, arguments));
	}

	/**
	 * Makes a new record for a lookup (its New), in a frame of the conversation; pushes a context for it.
	 *
	 * @param nu the step; never {@code null}
	 */
	@Override
	public void executeLookupDescriptionNew(@Nonnull LookupDescriptionNew nu) {
		zoomIntoLookup(nu.getBinding(), AgentToolNames.ADD, nu);
	}

	/**
	 * Zooms into a lookup's record (its Edit), in a frame of the conversation; pushes a context for it.
	 *
	 * @param edit the step; never {@code null}
	 */
	@Override
	public void executeLookupDescriptionEdit(@Nonnull LookupDescriptionEdit edit) {
		zoomIntoLookup(edit.getBinding(), AgentToolNames.ZOOM_IN, edit);
	}

	/**
	 * Runs a lookup's New or Edit and pushes a context for its frame.
	 *
	 * @param binding the lookup's binding; never {@code null}
	 * @param tool {@value AgentToolNames#ADD} or {@value AgentToolNames#ZOOM_IN}; never {@code null}
	 * @param step the step; never {@code null}
	 */
	private void zoomIntoLookup(@Nonnull String binding, @Nonnull String tool, @Nonnull Step step) {
		EngineContext context = editContext(step);
		EngineContext.Conversation conversation = conversation(context, step);
		Map<String, Object> arguments = conversationArguments(conversation);
		arguments.put(AgentToolNames.BINDING_KEY, binding);
		if (observed(conversation, call(tool, arguments)) != null) {
			pushFrame(context, conversation);
		}
	}

	/**
	 * Asserts that the latest login succeeded, straight after it, or that the engine's latest answer was not a refusal
	 * and raised no error message.
	 *
	 * @param test the step; never {@code null}
	 */
	@Override
	public void executeTestSuccess(@Nonnull TestSuccess test) {
		if (previousStep instanceof Login) {
			check(loginError == null, () -> "expected the login to succeed but it failed: " + loginError);
			return;
		}
		String skipped = unsupportedBefore;
		if (skipped != null) {
			check(false, () -> "expected success but the step before did not run: " + skipped);
			return;
		}
		if ((! signedIn) && (! (previousStep instanceof Logout))) {
			// as in the browser: signed out, there is nothing to succeed
			check(false, () -> "expected success but no one is signed in");
			return;
		}
		// no answer: the step before did its work without the engine (a context or a list)
		AgentAnswer answer = lastAnswer;
		check((answer == null) || success(answer), () -> "expected success but " + describeFailure(Objects.requireNonNull(answer)));
	}

	/**
	 * Asserts that the latest login failed, straight after it, or that the engine's latest answer was a refusal or
	 * raised an error message, containing the step's message if it has one.
	 *
	 * @param test the step; never {@code null}
	 */
	@Override
	public void executeTestFailure(@Nonnull TestFailure test) {
		String message = test.getMessage();
		String expected = (message == null) ? null : substituteTokens(message);
		if (previousStep instanceof Login) {
			String error = loginError;
			check((error != null) && ((expected == null) || error.contains(expected)),
					() -> (error == null) ? "expected the login to fail but it succeeded" : "expected the login error to contain '" + expected + "' but it was: " + error);
			return;
		}
		String what = (expected == null) ? "a failure" : "a failure containing '" + expected + "'";
		String skipped = unsupportedBefore;
		if (skipped != null) {
			check(false, () -> "expected " + what + " but the step before did not run: " + skipped);
			return;
		}
		AgentAnswer answer = lastAnswer;
		check((answer != null) && failed(answer, expected),
				() -> "expected " + what + " but " + ((answer == null) ? "the engine was not called" : describeAnswer(answer)));
	}

	/**
	 * Writes the comment, its tokens substituted, to the log.
	 *
	 * @param comment the step; never {@code null}
	 */
	@Override
	public void executeComment(@Nonnull Comment comment) {
		String text = comment.getComment();
		LOGGER.info("    {}", (text == null) ? "" : substituteTokens(text));
	}

	/**
	 * Asserts that a message the step before raised contains the text, case-sensitively, and has the step's severity
	 * if it gives one ({@code error} counts {@code fatal} too): the messages of the engine's latest answer, as the page
	 * shows them after that step; a refusal's own message and messages as errors, as the browsers show a refused save's
	 * messages. When the step before made no call, the messages of the view's latest answer.
	 *
	 * @param test the step; never {@code null}
	 */
	@Override
	public void executeTestMessage(@Nonnull TestMessage test) {
		if (isNoneStrategy()) {
			return;
		}
		String contains = substituteTokens(test.getContains());
		TestMessage.MessageType type = test.getType();
		String what = "a" + ((type == null) ? "" : "n " + type) + " message containing '" + contains + "'";
		String skipped = unsupportedBefore;
		if (skipped != null) {
			check(false, () -> "expected " + what + " but the step before did not run: " + skipped);
			return;
		}
		List<Map<String, Object>> messages = shownMessages(test);
		for (Map<String, Object> message : messages) {
			Object summary = message.get(AgentToolNames.SUMMARY_KEY);
			if ((summary != null) && summary.toString().contains(contains) && hasSeverity(message, type)) {
				return;
			}
		}
		check(false, () -> "expected " + what + " but the messages are " + messages);
	}

	/**
	 * Returns the messages a {@code <testMessage/>} reads: the latest answer's (a result's messages, or a refusal's
	 * message and messages as errors), or, when the step before made no call, the messages of the current view's
	 * latest answer.
	 *
	 * @param step the step; never {@code null}
	 * @return each message with its {@code severity} and {@code summary}; never {@code null}
	 */
	private @Nonnull List<Map<String, Object>> shownMessages(@Nonnull Step step) {
		AgentAnswer answer = lastAnswer;
		if (answer == null) {
			EngineContext context = context(step);
			EngineContext.Conversation conversation = context.getConversation();
			return (conversation == null) ? List.of() : Observations.list(conversation.observation(), AgentToolNames.MESSAGES_KEY);
		}
		Map<String, Object> result = answer.result();
		if (result != null) {
			return Observations.list(result, AgentToolNames.MESSAGES_KEY);
		}
		List<Map<String, Object>> errors = new ArrayList<>();
		errors.add(Map.of(AgentToolNames.SEVERITY_KEY, TestMessage.MessageType.error.name(), AgentToolNames.SUMMARY_KEY, Objects.requireNonNull(answer.message())));
		Map<String, Object> detail = answer.detail();
		if ((detail != null) && (detail.get(AgentToolNames.MESSAGES_KEY) instanceof List<?> texts)) {
			for (Object text : texts) {
				errors.add(Map.of(AgentToolNames.SEVERITY_KEY, TestMessage.MessageType.error.name(), AgentToolNames.SUMMARY_KEY, String.valueOf(text)));
			}
		}
		return errors;
	}

	/**
	 * Indicates whether a message has a severity, as the engine names it: any, for none; for {@code error},
	 * {@code error} or {@code fatal}; for {@code warning}, {@code warn}, as PrimeFaces maps it; for {@code info},
	 * {@code info}.
	 *
	 * @param message the message; never {@code null}
	 * @param type the severity, or {@code null} for any
	 * @return {@code true} if it has it
	 */
	private static boolean hasSeverity(@Nonnull Map<String, Object> message, @Nullable TestMessage.MessageType type) {
		if (type == null) {
			return true;
		}
		Object severity = message.get(AgentToolNames.SEVERITY_KEY);
		return switch (type) {
			case error -> ERRORS.contains(severity);
			case warning -> WARN.equals(severity);
			case info -> INFO.equals(severity);
		};
	}

	/**
	 * Asserts what the view the engine shows has of a widget, from a fresh observation:
	 * <ul>
	 * <li>a binding must be bound by a widget of the {@code agent} view, or the step fails as the browsers fail it
	 * ({@code is not in the view}); a binding only a kind of widget the observation does not list binds (such as a zoom
	 * in), or one of a {@code secret} attribute, which the observation never shows (decision 73), is not supported.
	 * Otherwise it is visible when the observation shows a field, a grid or a display widget with it, and enabled when
	 * its field is not {@code disabled} (the observation takes in the client-only overrides); a grid's or display
	 * widget's enabled state is not observed, so asserting it fails as not supported;</li>
	 * <li>an action, named as a script names it, is visible when the observation lists it, and enabled when its entry is
	 * not {@code disabled} (the observation lists a disabled action with {@code disabled: true}, and leaves out one the
	 * view hides); {@code enabled="false"} needs it listed and disabled, as a browser needs it shown and disabled, and
	 * {@code visible="false"} needs it not listed. A download, upload, BizPort, report or print action is never listed
	 * (the engine refuses to run one), so asserting anything of it fails as not supported;</li>
	 * <li>a tab must be on the view as the renderer's executor finds it, or the step fails as there; then, as both
	 * browser executors check a widget's state ({@code InterpretedWebDriverExecutor.checkWidget}), with
	 * {@code enabled} given it must be shown and enabled or disabled as asked, else shown or not as asked. SmartClient
	 * ({@code SmartClientInterpretedWebDriverExecutor.executeTestWidget}) reads the path's last title, and the engine the
	 * first visible tab of it in view order ({@code smartclient-sail.js} {@code widgetState} takes the first in TabSet
	 * order, which differs only for a title shared across nesting levels): shown when the observation lists it, enabled
	 * when it is not {@code disabled}. PrimeFaces ({@code PrimeFacesInterpretedWebDriverExecutor.executeTestWidget},
	 * {@code PrimeFacesSelenide.tabState}) reads every tab with the path as its title: shown when one is listed,
	 * enabled when a listed one is not {@code disabled}. The observation disables a tab under a disabled tab pane or tab
	 * as SmartClient does, where PrimeFaces disables a tab only by its own condition, so for such a tab the engine
	 * answers SmartClient's state (decision 53). The engine has no selected tab, so a tab under an outer tab that is not
	 * selected is shown when its conditions show it, where both browsers find it not shown.</li>
	 * </ul>
	 * Under None it does nothing, a tab's step included, as in a browser.
	 *
	 * @param test the step; never {@code null}
	 * @throws MetaDataException if the view has no widget with the binding, or no such tab
	 */
	@Override
	public void executeTestWidget(@Nonnull TestWidget test) {
		if (isNoneStrategy()) {
			return;
		}
		EngineContext context = editContext(test);
		String tabPath = test.getTabPath();
		if (tabPath != null) {
			testTabWidget(context, test, tabPath);
			return;
		}
		String binding = test.getBinding();
		if (binding != null) {
			requireBinding(context, binding);
		}
		EngineContext.Conversation conversation = conversation(context, test);
		Map<String, Object> observation = observed(conversation, call(AgentToolNames.OBSERVE, conversationArguments(conversation)));
		if (observation == null) {
			throw new IllegalStateException("The view cannot be observed: " + lastRefusal());
		}
		boolean visible = test.isExpectedVisible();
		Boolean enabled = test.getEnabled();
		if (binding != null) {
			testBindingWidget(observation, binding, visible, enabled);
			return;
		}
		String actionName = Objects.requireNonNull(test.getActionName(), "<testWidget/> names a binding, an action or a tab");
		String name = actionClassName(context, actionName);
		org.skyve.metadata.view.Action viewAction = editView(context).getAction(actionName);
		ImplicitActionName implicitName = (viewAction == null) ? null : viewAction.getImplicitName();
		if ((implicitName != null) && TRANSFER_ACTIONS.contains(implicitName)) {
			throw new NotYetSupportedException(NOT_YET_SUPPORTED + "testWidget of " + actionName + " (" + implicitName + "), which the engine never lists");
		}
		Map<String, Object> entry = Observations.entry(observation, AgentToolNames.ACTIONS_KEY, AgentToolNames.NAME_KEY, name);
		if ((entry == null) && (! isImplicitAction(name)) && (viewAction == null)) {
			throw new IllegalStateException(String.format("The %s view has no action %s", UxUi.AGENT_NAME, actionName));
		}
		boolean disabled = (entry != null) && Boolean.TRUE.equals(entry.get(AgentToolNames.DISABLED_KEY));
		if (! visible) {
			check(entry == null, () -> String.format("expected the action %s to be hidden but the view shows it%s", actionName, disabled ? ", disabled" : ""));
			return;
		}
		check(entry != null, () -> String.format("expected the action %s to be visible but the view does not show it", actionName));
		if ((entry != null) && (enabled != null)) {
			check(disabled != enabled.booleanValue(),
					() -> String.format("expected the action %s to be %s but it is %s",
											actionName, state(! enabled.booleanValue()), state(disabled)));
		}
	}

	/**
	 * Asserts what the observation shows of a tab (see {@link #executeTestWidget}).
	 *
	 * @param context the context; never {@code null}
	 * @param test the step; never {@code null}
	 * @param tabPath the tab's path, as the step gives it; never {@code null}
	 * @throws MetaDataException if the renderer's executor would not find the tab
	 */
	private void testTabWidget(@Nonnull EngineContext context, @Nonnull TestWidget test, @Nonnull String tabPath) {
		boolean smartClient = UxUi.DESKTOP_NAME.equals(getCurrentUxUi());
		// SmartClient's locator of a path, registered or not, is that of its last tab
		int last = tabPath.lastIndexOf("::");
		String title = (smartClient && (last >= 0)) ? tabPath.substring(last + 2) : tabPath;
		requireTab(context, TabFinder.titles(context), title, tabPath, title, "testWidget");
		List<Map<String, Object>> titled = tabsTitled(shownTabs(context, test), title);
		boolean shown = ! titled.isEmpty();
		boolean enabled = false;
		for (Map<String, Object> tab : titled) {
			enabled = enabled || (! Boolean.TRUE.equals(tab.get(AgentToolNames.DISABLED_KEY)));
			if (smartClient) {
				break;
			}
		}
		Boolean expectedEnabled = test.getEnabled();
		if (expectedEnabled != null) {
			boolean expected = expectedEnabled.booleanValue();
			String actual = shown ? state(! enabled) : "not shown";
			check(shown && (enabled == expected),
					() -> String.format("expected the tab [%s] to be shown and %s but it is %s", tabPath, state(! expected), actual));
			return;
		}
		boolean visible = test.isExpectedVisible();
		check(shown == visible,
				() -> String.format("expected the tab [%s] to be %s but it is%s", tabPath, visible ? "shown" : "hidden", shown ? " shown" : " not shown"));
	}

	/**
	 * Requires a widget of the {@code agent} view of a context to bind a binding, of a kind the observation lists, as
	 * the browsers require the widget a {@code <testWidget/>} names to be in the view.
	 *
	 * @param context the context; never {@code null}
	 * @param binding the binding; never {@code null}
	 * @throws MetaDataException if no widget of the view binds it
	 * @throws NotYetSupportedException if it is a {@code secret} attribute, or only kinds of widget the observation does
	 * 			not list bind it
	 */
	private static void requireBinding(@Nonnull EngineContext context, @Nonnull String binding) {
		Document document = documentOf(context);
		BindingFinder finder = new BindingFinder((CustomerImpl) customer(), (ModuleImpl) moduleOf(context), (DocumentImpl) document, editView(context));
		finder.visit();
		Boolean listed = finder.bindings.get(binding);
		if (listed == null) {
			throw new MetaDataException(String.format("<testWidget /> [%s] is not in the view", binding));
		}
		if (isSecret(document, binding)) {
			throw new NotYetSupportedException(NOT_YET_SUPPORTED + "testWidget of [" + binding + "], a secret attribute, which agents never observe (decision 73)");
		}
		if (! listed.booleanValue()) {
			throw new NotYetSupportedException(NOT_YET_SUPPORTED + "testWidget of [" + binding + "], whose kind of widget the observation does not list");
		}
	}

	/**
	 * Indicates whether a binding of a document names a {@code secret} attribute, which the engine never shows an
	 * agent.
	 *
	 * @param document the document; never {@code null}
	 * @param binding the binding, which a widget of the document's view binds; never {@code null}
	 * @return {@code true} if it does; {@code false} if not, or it names no attribute (a condition)
	 * @throws MetaDataException if the binding is not valid, which loading the view prevents
	 */
	private static boolean isSecret(@Nonnull Document document, @Nonnull String binding) {
		Customer customer = customer();
		// as the view's widgets were validated, so that a condition is taken as one
		TargetMetaData target = BindUtil.validateBinding(customer, customer.getModule(document.getOwningModuleName()), document, binding);
		Attribute attribute = target.getAttribute();
		return (attribute != null) && (attribute.getSensitivity() == Sensitivity.secret);
	}

	/**
	 * Finds the bindings a view's widgets bind outside data widgets, as the browser executors register them, with
	 * whether a widget of a kind the observation lists binds each: an input widget (a field), a data grid or repeater (a
	 * grid), or a label or progress bar (a display widget).
	 */
	private static final class BindingFinder extends NoOpViewVisitor {
		/** Whether a widget of a kind the observation lists binds each binding, by binding. */
		private final Map<String, Boolean> bindings = new HashMap<>();
		/** How many data widgets are being visited. */
		private int inDataWidgets;

		/**
		 * Creates a finder.
		 *
		 * @param customer the customer; never {@code null}
		 * @param module the module; never {@code null}
		 * @param document the document; never {@code null}
		 * @param view the view; never {@code null}
		 */
		BindingFinder(@Nonnull CustomerImpl customer, @Nonnull ModuleImpl module, @Nonnull DocumentImpl document, @Nonnull ViewImpl view) {
			super(customer, module, document, view, UxUi.AGENT_NAME);
		}

		/**
		 * Notes a widget's binding, unless it is in a data widget.
		 *
		 * @param binding its binding, or {@code null} for none
		 * @param listed {@code true} if the observation lists its kind
		 */
		private void note(@Nullable String binding, boolean listed) {
			if ((binding != null) && (inDataWidgets == 0)) {
				bindings.merge(binding, Boolean.valueOf(listed), (was, is) -> Boolean.valueOf(was.booleanValue() || is.booleanValue()));
			}
		}

		/**
		 * Notes a form item's widget, if it is bound: an input widget, or a default widget (which is one), is listed as a
		 * field, and a label or progress bar as a display widget.
		 *
		 * @param item the item; never {@code null}
		 * @param parentVisible not used
		 * @param parentEnabled not used
		 */
		@Override
		public void visitFormItem(@Nonnull FormItem item, boolean parentVisible, boolean parentEnabled) {
			MetaData widget = item.getWidget();
			if (widget instanceof Bound bound) {
				note(bound.getBinding(), (widget instanceof InputWidget) || (widget instanceof DefaultWidget) || (widget instanceof Label) ||
											(widget instanceof ProgressBar));
			}
		}

		/**
		 * Notes a list membership, listed as a field.
		 *
		 * @param membership the widget; never {@code null}
		 * @param parentVisible not used
		 * @param parentEnabled not used
		 */
		@Override
		public void visitListMembership(@Nonnull ListMembership membership, boolean parentVisible, boolean parentEnabled) {
			note(membership.getBinding(), true);
		}

		/**
		 * Notes a check membership, listed as a field.
		 *
		 * @param membership the widget; never {@code null}
		 * @param parentVisible not used
		 * @param parentEnabled not used
		 */
		@Override
		public void visitCheckMembership(@Nonnull CheckMembership membership, boolean parentVisible, boolean parentEnabled) {
			note(membership.getBinding(), true);
		}

		/**
		 * Notes a comparison, listed as a field.
		 *
		 * @param comparison the widget; never {@code null}
		 * @param parentVisible not used
		 * @param parentEnabled not used
		 */
		@Override
		public void visitComparison(@Nonnull Comparison comparison, boolean parentVisible, boolean parentEnabled) {
			note(comparison.getBinding(), true);
		}

		/**
		 * Notes a label, listed as a display widget when bound.
		 *
		 * @param label the widget; never {@code null}
		 * @param parentVisible not used
		 * @param parentEnabled not used
		 */
		@Override
		public void visitLabel(@Nonnull Label label, boolean parentVisible, boolean parentEnabled) {
			note(label.getBinding(), true);
		}

		/**
		 * Notes a progress bar, listed as a display widget.
		 *
		 * @param progressBar the widget; never {@code null}
		 * @param parentVisible not used
		 * @param parentEnabled not used
		 */
		@Override
		public void visitProgressBar(@Nonnull ProgressBar progressBar, boolean parentVisible, boolean parentEnabled) {
			note(progressBar.getBinding(), true);
		}

		/**
		 * Notes a zoom in, which the observation does not list.
		 *
		 * @param zoomIn the widget; never {@code null}
		 * @param parentVisible not used
		 * @param parentEnabled not used
		 */
		@Override
		public void visitZoomIn(@Nonnull org.skyve.impl.metadata.view.widget.bound.ZoomIn zoomIn, boolean parentVisible, boolean parentEnabled) {
			note(zoomIn.getBinding(), false);
		}

		/**
		 * Notes a data grid, listed as a grid, and enters it.
		 *
		 * @param grid the widget; never {@code null}
		 * @param parentVisible not used
		 * @param parentEnabled not used
		 */
		@Override
		public void visitDataGrid(@Nonnull DataGrid grid, boolean parentVisible, boolean parentEnabled) {
			note(grid.getBinding(), true);
			inDataWidgets++;
		}

		/**
		 * Leaves a data grid.
		 *
		 * @param grid the widget; never {@code null}
		 * @param parentVisible not used
		 * @param parentEnabled not used
		 */
		@Override
		public void visitedDataGrid(@Nonnull DataGrid grid, boolean parentVisible, boolean parentEnabled) {
			inDataWidgets--;
		}

		/**
		 * Notes a data repeater, listed as a grid, and enters it.
		 *
		 * @param repeater the widget; never {@code null}
		 * @param parentVisible not used
		 * @param parentEnabled not used
		 */
		@Override
		public void visitDataRepeater(@Nonnull DataRepeater repeater, boolean parentVisible, boolean parentEnabled) {
			note(repeater.getBinding(), true);
			inDataWidgets++;
		}

		/**
		 * Leaves a data repeater.
		 *
		 * @param repeater the widget; never {@code null}
		 * @param parentVisible not used
		 * @param parentEnabled not used
		 */
		@Override
		public void visitedDataRepeater(@Nonnull DataRepeater repeater, boolean parentVisible, boolean parentEnabled) {
			inDataWidgets--;
		}
	}

	/**
	 * Asserts what an observation shows of a binding's widget (see {@link #executeTestWidget}).
	 *
	 * @param observation the observation; never {@code null}
	 * @param binding the binding; never {@code null}
	 * @param visible whether it must be visible
	 * @param enabled whether it must be enabled or disabled, or {@code null} for either
	 */
	private void testBindingWidget(@Nonnull Map<String, Object> observation, @Nonnull String binding, boolean visible, @Nullable Boolean enabled) {
		Map<String, Object> field = Observations.entry(observation, AgentToolNames.FIELDS_KEY, AgentToolNames.BINDING_KEY, binding);
		boolean shown = (field != null) ||
							(Observations.entry(observation, AgentToolNames.GRIDS_KEY, AgentToolNames.BINDING_KEY, binding) != null) ||
							(Observations.entry(observation, AgentToolNames.DISPLAY_KEY, AgentToolNames.BINDING_KEY, binding) != null);
		if (! visible) {
			check(! shown, () -> "expected [" + binding + "] to be hidden but the view shows it");
			return;
		}
		check(shown, () -> "expected [" + binding + "] to be visible but the view does not show it");
		if (shown && (enabled != null)) {
			if (field == null) {
				throw new NotYetSupportedException(NOT_YET_SUPPORTED + "testWidget of a grid's or display widget's enabled state, which the observation does not give");
			}
			boolean disabled = Boolean.TRUE.equals(field.get(AgentToolNames.DISABLED_KEY));
			boolean enabledExpected = enabled.booleanValue();
			check(disabled != enabledExpected,
					() -> String.format("expected [%s] to be %s but it is %s", binding, state(! enabledExpected), state(disabled)));
		}
	}

	/**
	 * Names a widget's or an action's enabled state, as a check's reason says it.
	 *
	 * @param disabled whether it is disabled
	 * @return {@code disabled} or {@code enabled}; never {@code null}
	 */
	private static @Nonnull String state(boolean disabled) {
		return disabled ? "disabled" : "enabled";
	}

	/**
	 * Indicates whether an action's name is a built-in action's, which the observation names by its implicit name.
	 *
	 * @param name the name; never {@code null}
	 * @return {@code true} for a built-in action
	 */
	private static boolean isImplicitAction(@Nonnull String name) {
		for (ImplicitActionName implicit : ImplicitActionName.values()) {
			if (implicit.name().equals(name)) {
				return true;
			}
		}
		return false;
	}

	@Override
	public void executePause(@Nonnull Pause pause) {
		throw notYetSupported(pause);
	}

	@Override
	public void executeExecute(@Nonnull Execute execute) {
		throw notYetSupported(execute);
	}

	@Override
	public void executeExecuteAsync(@Nonnull ExecuteAsync execute) {
		throw notYetSupported(execute);
	}

	@Override
	public void executeWaitFor(@Nonnull WaitFor wait) {
		throw notYetSupported(wait);
	}

	@Override
	public void executeTestScript(@Nonnull TestScript test) {
		throw notYetSupported(test);
	}

	/**
	 * Runs the step's {@link SailCall} in this JVM, as the browser executors do, with this executor as its executor: a
	 * call that only computes (such as {@code EchoCall}) means the same without a browser. A call that needs the browser
	 * (an {@link AbstractSailCall}, which refuses any executor but a browser's) is not yet supported, and is not run, so
	 * that its parameters are not checked either. Its result is kept
	 * in the step's variable, if it names one; an {@link AssertionError} it throws is a failed check, a
	 * {@link TestAbortedException} skips the test, and anything else it throws fails the step, as in the browser.
	 *
	 * @param call the step; never {@code null}
	 * @throws MetaDataException if the class is missing, is not a {@link SailCall}, or cannot be made
	 * @throws IllegalStateException if the call throws, or gives no value for the step's variable
	 * @throws TestAbortedException what the call threw to skip the test
	 */
	@Override
	@SuppressWarnings("java:S1181") // a call's AssertionError is a failed check, as the browser executors take it
	public void executeCall(@Nonnull Call call) {
		String className = call.getClassName();
		SailCall handler = sailCall(className);
		if (handler instanceof AbstractSailCall) {
			throw new NotYetSupportedException(NOT_YET_SUPPORTED + "call of " + className + ", which needs the browser");
		}
		Map<String, String> values = new HashMap<>();
		for (CallParameter parameter : call.getParameters()) {
			values.put(parameter.getName(), substituteTokens(parameter.getValue()));
		}
		String result;
		try {
			result = handler.call(values, this);
		}
		catch (SailFailure | TestAbortedException e) {
			// a step the call ran through this executor failed, and said so; or the call skips the test, as in the browser
			throw e;
		}
		catch (AssertionError e) {
			String message = e.getMessage();
			check(false, () -> String.format("<call className=\"%s\" /> failed: %s", className, (message == null) ? e.toString() : message));
			return;
		}
		catch (Exception e) {
			throw new IllegalStateException(String.format("<call className=\"%s\" /> threw %s", className, reason(e)), e);
		}
		String variable = call.getVariable();
		if (variable != null) {
			if (result == null) {
				throw new IllegalStateException(String.format("<call className=\"%s\" variable=\"%s\" /> gave no value to keep in {var:%s}", className, variable, variable));
			}
			putVariable(variable, result);
		}
	}

	/**
	 * Makes the {@link SailCall} a step names, as the browser executors make it: with its public no-argument
	 * constructor, from the thread context class loader.
	 *
	 * @param className the class; never {@code null}
	 * @return a new call; never {@code null}
	 * @throws MetaDataException if the class is missing, is not a {@link SailCall}, or cannot be made
	 */
	private static @Nonnull SailCall sailCall(@Nonnull String className) {
		Class<?> type;
		try {
			// not initialised yet: a class that is not a SailCall never runs its static initialiser
			type = Class.forName(className, false, Thread.currentThread().getContextClassLoader());
		}
		catch (ClassNotFoundException | LinkageError e) {
			throw new MetaDataException(String.format("<call className=\"%s\" /> names a class that cannot be loaded: %s", className, e), e);
		}
		if (! SailCall.class.isAssignableFrom(type)) {
			throw new MetaDataException(String.format("<call className=\"%s\" /> names a class that is not a %s", className, SailCall.class.getName()));
		}
		try {
			return (SailCall) type.getConstructor().newInstance();
		}
		catch (ReflectiveOperationException | LinkageError e) {
			throw new MetaDataException(String.format("<call className=\"%s\" /> names a class that cannot be made with a public no-argument constructor: %s", className, e), e);
		}
	}

	/**
	 * Calls a tool as the signed-in agent, with its arguments and answer making a JSON round trip as over MCP, and
	 * keeps the answer for {@code <testSuccess/>} and {@code <testFailure/>}. An operation the engine holds for the
	 * person ({@code humanConfirmationRequired} with a confirmation) is confirmed with the same tool and arguments
	 * through {@link org.skyve.agent.AgentService#confirm}, this executor standing in for the person (P13); a replay the
	 * engine holds again (it reached more runs than it counted) is confirmed again, at most {@value #MAX_CONFIRMATIONS}
	 * times.
	 *
	 * @param tool the tool; never {@code null}
	 * @param arguments the arguments; never {@code null}
	 * @return the answer, as an MCP client reads it; never {@code null}
	 * @throws IllegalStateException if no one is signed in, or the engine still holds the call after the most
	 * 			confirmations
	 */
	private @Nonnull AgentAnswer call(@Nonnull String tool, @Nonnull Map<String, Object> arguments) {
		return call(tool, arguments, true).answer();
	}

	/**
	 * What a step that declines met, which says whether its call ran.
	 */
	private enum Declined {
		/** Nothing to decline: no hold and no question. */
		NONE,
		/** A hold left unconfirmed, or a question's button that ends the call: nothing ran. */
		NOTHING_RAN,
		/** A question answered No, which goes on: the call ran. */
		ANSWERED_NO
	}

	/**
	 * What a call answered, and what a step that declines met on the way.
	 *
	 * @param answer the answer, as an MCP client reads it; never {@code null}
	 * @param declined what was declined; never {@code null}
	 */
	private record Called(@Nonnull AgentAnswer answer, @Nonnull Declined declined) {}

	/**
	 * Calls a tool as {@link #call(String, Map)} does, but, if {@code confirming} is {@code false}, leaves a hold
	 * unconfirmed and answers the held refusal: a person's No. The service has no decline call, so the hold is not used
	 * and expires with the conversation. A question the call asks ({@value AgentRefusal#QUESTION_PENDING} with
	 * {@code asked}) is answered as the person would answer its form, through
	 * {@link org.skyve.agent.AgentService#answer}, this executor standing in for the person: Yes or OK when confirming,
	 * else No or Cancel; a button that ends the call is sent as the form's decline. The call runs again on each answer,
	 * and may ask again, at most {@value #MAX_QUESTIONS} times. Each hold and question met is recorded in the step's
	 * result, never with its id.
	 *
	 * @param tool the tool; never {@code null}
	 * @param arguments the arguments; never {@code null}
	 * @param confirming {@code true} to confirm each hold and answer each question Yes or OK, {@code false} to decline
	 * @return the answer, as an MCP client reads it (the held refusal if a hold was declined), and what was declined;
	 * 			never {@code null}
	 * @throws IllegalStateException if no one is signed in, or the engine still holds the call after the most
	 * 			confirmations, or still asks after the most questions
	 */
	private @Nonnull Called call(@Nonnull String tool, @Nonnull Map<String, Object> arguments, boolean confirming) {
		requireSignedIn();
		AgentAnswer answer = keep(endpoint.call(tool, json(arguments)));
		Declined declined = Declined.NONE;
		int confirmed = 0;
		int questions = 0;
		while (true) {
			AgentConfirmation confirmation = answer.confirmation();
			AgentQuestion question = answer.question();
			if (confirmation != null) {
				held(holdKind(tool), tool, confirmation.title(), confirmation.message(), confirming);
				if (! confirming) {
					LOGGER.info("Hold of {} {}", tool, HoldAnswer.DECLINED);
					return new Called(answer, Declined.NOTHING_RAN);
				}
				answer = confirmHold(tool, arguments, confirmation, confirmed);
				confirmed++;
			}
			else if (question != null) {
				Called called = answerQuestion(tool, arguments, question, confirming, questions);
				questions++;
				answer = called.answer();
				Declined outcome = called.declined();
				if (outcome == Declined.NOTHING_RAN) {
					return called;
				}
				if (outcome == Declined.ANSWERED_NO) {
					declined = outcome;
				}
			}
			else {
				return new Called(answer, declined);
			}
		}
	}

	/**
	 * Returns what a hold of a call is: a delete's, or a human action's.
	 *
	 * @param tool the held call's tool; never {@code null}
	 * @return the kind; never {@code null}
	 */
	private static @Nonnull HoldKind holdKind(@Nonnull String tool) {
		return AgentToolNames.DELETE.equals(tool) ? HoldKind.DELETE : HoldKind.HUMAN_ACTION;
	}

	/**
	 * Records a hold or question the call met in the step's result, never with its id.
	 *
	 * @param kind what it is; never {@code null}
	 * @param tool the call's tool; never {@code null}
	 * @param subject the record it is about; never {@code null}
	 * @param message what the person is asked; never {@code null}
	 * @param confirming {@code true} if it is confirmed or answered Yes or OK, {@code false} if declined
	 */
	private void held(@Nonnull HoldKind kind,
						@Nonnull String tool,
						@Nonnull String subject,
						@Nonnull String message,
						boolean confirming) {
		holds.add(new EngineStepResult.Hold(kind, tool, subject, message, confirming ? HoldAnswer.CONFIRMED : HoldAnswer.DECLINED));
	}

	/**
	 * Confirms a hold for the person, as the person's Yes would through the transport.
	 *
	 * @param tool the held call's tool; never {@code null}
	 * @param arguments the held call's arguments; never {@code null}
	 * @param confirmation the hold; never {@code null}
	 * @param confirmed how many times the call was confirmed before this
	 * @return the answer to the call run again; never {@code null}
	 * @throws IllegalStateException if the call was confirmed the most times already
	 */
	private @Nonnull AgentAnswer confirmHold(@Nonnull String tool,
												@Nonnull Map<String, Object> arguments,
												@Nonnull AgentConfirmation confirmation,
												int confirmed) {
		LOGGER.info("Hold of {} {}", tool, HoldAnswer.CONFIRMED);
		// a replay that reaches more runs than the engine counted is held again, with the count raised
		if (confirmed == MAX_CONFIRMATIONS) {
			throw new IllegalStateException(String.format("The engine held %s again after %d confirmations: %s",
															tool, Integer.valueOf(confirmed), confirmation.message()));
		}
		String id = confirmation.id();
		return keep(endpoint.confirm(id, tool, json(arguments)));
	}

	/**
	 * Answers a question the call asked, as the person would answer its form through the transport: Yes or OK when
	 * confirming, else No or Cancel; a button that ends the call is sent as the form's decline.
	 *
	 * @param tool the tool of the call that asked; never {@code null}
	 * @param arguments the arguments of the call that asked; never {@code null}
	 * @param question the pending question; never {@code null}
	 * @param confirming {@code true} to answer Yes or OK, {@code false} No or Cancel
	 * @param questions how many questions the call was asked before this
	 * @return the answer, and {@link Declined#NOTHING_RAN} for a button that ends the call,
	 * 			{@link Declined#ANSWERED_NO} for a negative button that goes on, else {@link Declined#NONE}; never
	 * 			{@code null}
	 * @throws IllegalStateException if the call was asked the most questions already, or the question has no button
	 * 			to choose
	 */
	private @Nonnull Called answerQuestion(@Nonnull String tool,
											@Nonnull Map<String, Object> arguments,
											@Nonnull AgentQuestion question,
											boolean confirming,
											int questions) {
		String message = question.message();
		held(HoldKind.QUESTION, tool, question.title(), message, confirming);
		if (questions == MAX_QUESTIONS) {
			throw new IllegalStateException(String.format("The engine asked %s again after %d answers: %s",
															tool, Integer.valueOf(questions), message));
		}
		String code = button(question, confirming);
		boolean ends = question.aborts().contains(code);
		LOGGER.info("Question of {} answered {}", tool, code);
		String id = question.id();
		String sent = ends ? null : code;
		AgentAnswer answer = keep(endpoint.answer(id, sent, tool, json(arguments)));
		if (ends) {
			return new Called(answer, Declined.NOTHING_RAN);
		}
		return new Called(answer, confirming ? Declined.NONE : Declined.ANSWERED_NO);
	}

	/**
	 * Returns the button a step's {@code confirm} chooses of a question's, as {@code Save.setConfirm} says for the
	 * browsers: Yes, else OK, when confirming; No, else Cancel, when not.
	 *
	 * @param question the pending question; never {@code null}
	 * @param confirming {@code true} for the affirmative button, {@code false} for the negative
	 * @return the button's code; never {@code null}
	 * @throws IllegalStateException if the question has neither
	 */
	private static @Nonnull String button(@Nonnull AgentQuestion question, boolean confirming) {
		List<String> buttons = question.buttons();
		for (String code : confirming ? AFFIRMATIVE : NEGATIVE) {
			if (buttons.contains(code)) {
				return code;
			}
		}
		throw new IllegalStateException("The question has no " + (confirming ? "Yes or OK" : "No or Cancel") + " button: " + buttons);
	}

	/**
	 * Keeps an answer, as an MCP client reads it, as the latest.
	 *
	 * @param answer the engine's answer; never {@code null}
	 * @return the answer after a JSON round trip of its result and detail; never {@code null}
	 */
	private @Nonnull AgentAnswer keep(@Nonnull AgentAnswer answer) {
		Map<String, Object> result = answer.result();
		Map<String, Object> detail = answer.detail();
		AgentAnswer kept = new AgentAnswer((result == null) ? null : json(result),
											answer.code(),
											answer.message(),
											(detail == null) ? null : json(detail),
											answer.confirmation(),
											answer.question());
		lastAnswer = kept;
		return kept;
	}

	/**
	 * Requires someone to be signed in.
	 *
	 * @throws IllegalStateException if no one is signed in
	 */
	private void requireSignedIn() {
		if (! signedIn) {
			throw new IllegalStateException("No one is signed in: a <login/> must succeed first");
		}
	}

	/**
	 * Makes a JSON round trip of a map, as an MCP transport writes and reads it.
	 *
	 * @param map the map; never {@code null}
	 * @return the map as JSON reads it: strings, {@link Long}s, {@link java.math.BigDecimal}s, booleans, lists and
	 * 			maps; never {@code null}
	 */
	private static @Nonnull Map<String, Object> json(@Nonnull Map<String, Object> map) {
		try {
			return Objects.requireNonNull(JSON.unmarshall(JSON.marshall(map), Map.class));
		}
		catch (Exception e) {
			throw new IllegalStateException("Could not make a JSON round trip of " + map.keySet(), e);
		}
	}

	/**
	 * Returns the customer of the signed-in user.
	 *
	 * @return the customer; never {@code null}
	 */
	private static @Nonnull Customer customer() {
		return CORE.getUser().getCustomer();
	}

	/**
	 * Returns a result, or, for a refusal, throws unless the next step is a {@code <testFailure/>}, which then checks
	 * it.
	 *
	 * @param answer the answer; never {@code null}
	 * @return the result, or {@code null} for a refusal the next step checks
	 * @throws IllegalStateException for a refusal the next step does not check
	 * @throws UnsupportedOperationException (not yet supported) for a refusal because the engine cannot do it yet
	 */
	private @Nullable Map<String, Object> result(@Nonnull AgentAnswer answer) {
		Map<String, Object> result = answer.result();
		if ((result == null) && (! (nextStep instanceof TestFailure)) && (! isNoneStrategy())) {
			refuseEngineGap(answer);
			throw new IllegalStateException("The engine refused: " + describeAnswer(answer));
		}
		return result;
	}

	/**
	 * Fails a step as not yet supported when the engine refused it because it cannot do it yet: a value type it cannot
	 * read or set, or a client-only event handler (2b), rather than because the step was wrong.
	 *
	 * @param answer the refusal; never {@code null}
	 * @throws UnsupportedOperationException (not yet supported) for such a refusal
	 */
	private static void refuseEngineGap(@Nonnull AgentAnswer answer) {
		String code = answer.code();
		// an immutable set refuses to look for null
		if ((code != null) && ENGINE_GAPS.contains(code)) {
			throw new NotYetSupportedException(NOT_YET_SUPPORTED + "by the engine (" + code + ": " + answer.message() + ")");
		}
	}

	/**
	 * Returns a result, as {@link #result(AgentAnswer)} does, keeping it as the conversation's latest observation.
	 *
	 * @param conversation the conversation; never {@code null}
	 * @param answer the answer; never {@code null}
	 * @return the observation, or {@code null} for a refusal the next step checks
	 */
	private @Nullable Map<String, Object> observed(@Nonnull EngineContext.Conversation conversation, @Nonnull AgentAnswer answer) {
		Map<String, Object> result = result(answer);
		if ((result != null) && result.containsKey(AgentToolNames.FIELDS_KEY)) {
			conversation.observed(c(result), result);
		}
		return result;
	}

	/**
	 * Returns an observation's {@code c}.
	 *
	 * @param observation the observation; never {@code null}
	 * @return the conversation's {@code c}; never {@code null}
	 */
	private static @Nonnull String c(@Nonnull Map<String, Object> observation) {
		return (String) Objects.requireNonNull(observation.get(AgentToolNames.CONVERSATION_KEY), "The observation has no c");
	}

	/**
	 * Starts a tool's arguments with the conversation's {@code c}.
	 *
	 * @param conversation the conversation; never {@code null}
	 * @return a new mutable map; never {@code null}
	 */
	private static @Nonnull Map<String, Object> conversationArguments(@Nonnull EngineContext.Conversation conversation) {
		Map<String, Object> result = new LinkedHashMap<>();
		result.put(AgentToolNames.CONVERSATION_KEY, conversation.c());
		return result;
	}

	/**
	 * Indicates whether an answer is a success: not a refusal, and no error message.
	 *
	 * @param answer the answer; never {@code null}
	 * @return {@code true} for a success
	 */
	private static boolean success(@Nonnull AgentAnswer answer) {
		Map<String, Object> result = answer.result();
		return (result != null) && errorMessages(result).isEmpty();
	}

	/**
	 * Indicates whether an answer is a failure (a refusal, or an error message) whose text contains some text.
	 *
	 * @param answer the answer; never {@code null}
	 * @param expected the text, or {@code null} for any failure
	 * @return {@code true} for such a failure
	 */
	@SuppressWarnings("unchecked") // a refusal's detail is maps, lists and scalars
	private static boolean failed(@Nonnull AgentAnswer answer, @Nullable String expected) {
		List<String> texts = new ArrayList<>();
		Map<String, Object> result = answer.result();
		if (result == null) {
			texts.add(Objects.requireNonNull(answer.message()));
			Map<String, Object> detail = answer.detail();
			Object messages = (detail == null) ? null : detail.get(AgentToolNames.MESSAGES_KEY);
			if (messages instanceof List<?> list) {
				for (Object text : (List<Object>) list) {
					texts.add(String.valueOf(text));
				}
			}
		}
		else {
			texts.addAll(errorMessages(result));
			if (texts.isEmpty()) {
				return false;
			}
		}
		if (expected == null) {
			return true;
		}
		for (String text : texts) {
			if (text.contains(expected)) {
				return true;
			}
		}
		return false;
	}

	/**
	 * Returns the error messages of an observation.
	 *
	 * @param observation the observation; never {@code null}
	 * @return the messages' texts; never {@code null}
	 */
	private static @Nonnull List<String> errorMessages(@Nonnull Map<String, Object> observation) {
		List<String> result = new ArrayList<>();
		for (Map<String, Object> message : Observations.list(observation, AgentToolNames.MESSAGES_KEY)) {
			Object severity = message.get(AgentToolNames.SEVERITY_KEY);
			if ((severity != null) && ERRORS.contains(severity)) {
				result.add(String.valueOf(message.get(AgentToolNames.SUMMARY_KEY)));
			}
		}
		return result;
	}

	/**
	 * Describes why an answer is not a success, for a failure message.
	 *
	 * @param answer the answer; never {@code null}
	 * @return the description; never {@code null}
	 */
	private static @Nonnull String describeFailure(@Nonnull AgentAnswer answer) {
		Map<String, Object> result = answer.result();
		return (result == null) ? "the engine refused: " + describeAnswer(answer) : "found error messages " + errorMessages(result);
	}

	/**
	 * Describes an answer, for a failure message: a refusal's code, message and messages, or a result's messages.
	 *
	 * @param answer the answer; never {@code null}
	 * @return the description; never {@code null}
	 */
	private static @Nonnull String describeAnswer(@Nonnull AgentAnswer answer) {
		Map<String, Object> result = answer.result();
		if (result != null) {
			return "it answered with the messages " + Observations.list(result, AgentToolNames.MESSAGES_KEY);
		}
		Map<String, Object> detail = answer.detail();
		Object messages = (detail == null) ? null : detail.get(AgentToolNames.MESSAGES_KEY);
		return answer.code() + ": " + answer.message() + ((messages == null) ? "" : " " + messages);
	}

	/**
	 * Describes the latest refusal, for a failure message.
	 *
	 * @return the description; never {@code null}
	 */
	private @Nonnull String lastRefusal() {
		AgentAnswer answer = lastAnswer;
		return (answer == null) ? "the engine was not called" : describeAnswer(answer);
	}

	/**
	 * Returns the current context.
	 *
	 * @param step the step that needs it; never {@code null}
	 * @return the context; never {@code null}
	 * @throws IllegalStateException if there is none
	 */
	private @Nonnull EngineContext context(@Nonnull Step step) {
		EngineContext result = peek();
		if (result == null) {
			throw new IllegalStateException("<" + opCode(step) + "/> has no context: navigate to a view first");
		}
		return result;
	}

	/**
	 * Returns the current context, which must be an edit view.
	 *
	 * @param step the step that needs it; never {@code null}
	 * @return the context; never {@code null}
	 * @throws IllegalStateException if there is none, or it is a list
	 */
	private @Nonnull EngineContext editContext(@Nonnull Step step) {
		EngineContext result = context(step);
		if (result.getViewType() == ViewType.list) {
			throw new IllegalStateException("<" + opCode(step) + "/> needs an edit view, and the context is a list");
		}
		return result;
	}

	/**
	 * Returns the conversation a context is a frame of.
	 *
	 * @param context the context; never {@code null}
	 * @param step the step that needs it; never {@code null}
	 * @return the conversation; never {@code null}
	 * @throws IllegalStateException if the context opened no record
	 */
	private static @Nonnull EngineContext.Conversation conversation(@Nonnull EngineContext context, @Nonnull Step step) {
		EngineContext.Conversation result = context.getConversation();
		if (result == null) {
			throw new IllegalStateException("<" + opCode(step) + "/> needs a record the engine opened, and the context " +
												context.getModuleName() + '.' + context.getDocumentName() + " was pushed without one");
		}
		return result;
	}

	/**
	 * Pushes a context for the next frame of a conversation, of the document its latest observation shows.
	 *
	 * @param parent the frame's parent context; never {@code null}
	 * @param conversation the conversation; never {@code null}
	 */
	private void pushFrame(@Nonnull EngineContext parent, @Nonnull EngineContext.Conversation conversation) {
		EngineContext frame = editContextFor(conversation.observation());
		frame.frame(conversation, parent.getDepth() + 1);
		push(frame);
	}

	/**
	 * Pushes a context for the root frame of a conversation.
	 *
	 * @param conversation the conversation; never {@code null}
	 */
	private void pushRoot(@Nonnull EngineContext.Conversation conversation) {
		EngineContext root = editContextFor(conversation.observation());
		root.frame(conversation, 0);
		push(root);
	}

	/**
	 * Makes an edit context for the document an observation shows.
	 *
	 * @param observation the observation; never {@code null}
	 * @return the context, not pushed; never {@code null}
	 */
	private @Nonnull EngineContext editContextFor(@Nonnull Map<String, Object> observation) {
		PushEditContext push = new PushEditContext();
		push.setModuleName((String) observation.get(AgentToolNames.MODULE_KEY));
		push.setDocumentName((String) observation.get(AgentToolNames.DOCUMENT_KEY));
		return newContext(push, new EngineContext());
	}

	/**
	 * Leaves what an OK, Cancel or Delete closed. When the engine answers the conversation, it goes on: the record was a
	 * list grid's record opened in the conversation, and the engine went back to the record below, so only the record's
	 * context is popped, and the record below is observed again, as the browser shows it when the record's window
	 * closes; the answer the step's check reads stays the step's. Otherwise the conversation ended, and every context
	 * of it is popped.
	 *
	 * @param conversation the conversation; never {@code null}
	 * @param answer the engine's answer to the OK, Cancel or Delete; never {@code null}
	 */
	private void closed(@Nonnull EngineContext.Conversation conversation, @Nonnull AgentAnswer answer) {
		Map<String, Object> result = answer.result();
		if ((result == null) || (! result.containsKey(AgentToolNames.CONVERSATION_KEY))) {
			popConversation(conversation);
			return;
		}
		pop();
		EngineContext below = peek();
		EngineContext.Conversation goesOn = (below == null) ? null : below.getConversation();
		if (goesOn == null) {
			throw new IllegalStateException("The engine went back to the record below, but no context shows it");
		}
		goesOn.observed(c(result), goesOn.observation());
		observed(goesOn, call(AgentToolNames.OBSERVE, conversationArguments(goesOn)));
		lastAnswer = answer;
	}

	/**
	 * Pops every context, from the top, that is a frame of a conversation that has ended.
	 *
	 * @param conversation the ended conversation; never {@code null}
	 */
	private void popConversation(@Nonnull EngineContext.Conversation conversation) {
		EngineContext top = peek();
		while ((top != null) && (top.getConversation() == conversation)) {
			pop();
			top = peek();
		}
	}

	/**
	 * Returns the inline row the steps address, when a binding is one of its grid's columns.
	 *
	 * @param context the step's context; never {@code null}
	 * @param conversation the conversation; never {@code null}
	 * @param binding the binding; never {@code null}
	 * @return the row, or {@code null} when the step addresses the view's field
	 */
	private @Nullable InlineRow inlineRow(@Nonnull EngineContext context, @Nonnull EngineContext.Conversation conversation, @Nonnull String binding) {
		InlineRow result = inlineRow;
		if ((result == null) || (result.context() != context)) {
			return null;
		}
		return (result.column(conversation.observation(), binding) == null) ? null : result;
	}

	/**
	 * The row of an inline data grid whose cells the steps address, as PrimeFaces' executor keeps it.
	 *
	 * @param context the context of the grid's view; never {@code null}
	 * @param grid the grid's binding; never {@code null}
	 * @param bizId the row's bizId; never {@code null}
	 */
	private record InlineRow(@Nonnull EngineContext context, @Nonnull String grid, @Nonnull String bizId) {
		/**
		 * Returns the grid's column with a binding in an observation.
		 *
		 * @param observation the observation; never {@code null}
		 * @param binding the column's binding; never {@code null}
		 * @return the column, or {@code null} if the grid has none with the binding
		 */
		@Nullable Map<String, Object> column(@Nonnull Map<String, Object> observation, @Nonnull String binding) {
			Map<String, Object> shownGrid = Observations.entry(observation, AgentToolNames.GRIDS_KEY, AgentToolNames.BINDING_KEY, grid());
			return (shownGrid == null) ? null : Observations.entry(shownGrid, "columns", AgentToolNames.BINDING_KEY, binding);
		}

		/**
		 * Returns the row's value of a column in an observation.
		 *
		 * @param observation the observation; never {@code null}
		 * @param binding the column's binding; never {@code null}
		 * @return the value as the tools answer it, or {@code null}
		 * @throws IllegalStateException if the grid no longer shows the row
		 */
		@SuppressWarnings("unchecked") // a row's values are a JSON object
		@Nullable Object value(@Nonnull Map<String, Object> observation, @Nonnull String binding) {
			String gridBinding = grid();
			String rowId = bizId();
			Map<String, Object> row = Observations.entry(Observations.dataGrid(observation, gridBinding), AgentToolNames.ROWS_KEY, Bean.DOCUMENT_ID, rowId);
			if (row == null) {
				throw new IllegalStateException("[" + gridBinding + "] no longer shows the row " + rowId);
			}
			Object values = row.get(AgentToolNames.VALUES_KEY);
			return (values instanceof Map<?, ?> map) ? ((Map<String, Object>) map).get(binding) : null;
		}
	}

	/**
	 * A step that the executor has no mapping for yet: it fails as {@value SailEngineExecutor#NOT_YET_SUPPORTED}.
	 */
	static final class NotYetSupportedException extends UnsupportedOperationException {
		private static final long serialVersionUID = 1L;

		/**
		 * Creates the exception.
		 *
		 * @param message {@value SailEngineExecutor#NOT_YET_SUPPORTED} and what is not supported; never {@code null}
		 */
		NotYetSupportedException(@Nonnull String message) {
			super(message);
		}
	}

	/**
	 * A failed step that stops the automation, already described.
	 */
	private static final class SailFailure extends AssertionError {
		private static final long serialVersionUID = 1L;

		/** Why the step failed, without the procedure and the step. */
		private final String reason;

		/**
		 * Creates the failure.
		 *
		 * @param message the failure, naming the procedure and the step; never {@code null}
		 * @param reason why the step failed; never {@code null}
		 * @param cause what the step threw, or {@code null} for a failed check
		 */
		SailFailure(@Nonnull String message, @Nonnull String reason, @Nullable Throwable cause) {
			super(message, cause);
			this.reason = reason;
		}
	}
}
