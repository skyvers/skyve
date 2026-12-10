package org.skyve.sail.engine;

import java.beans.Introspector;
import java.io.IOException;
import java.io.InputStream;
import java.util.ArrayList;
import java.util.Base64;
import java.util.Collections;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.Set;
import java.util.UUID;
import java.util.function.Supplier;

import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentConfirmation;
import org.skyve.agent.AgentPrincipal;
import org.skyve.agent.AgentScope;
import org.skyve.content.MimeType;
import org.skyve.domain.messages.SecurityException;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.metadata.module.ModuleImpl;
import org.skyve.impl.metadata.module.menu.AbstractDocumentOrQueryOrModelMenuItem;
import org.skyve.impl.metadata.module.menu.EditItem;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.metadata.view.NoOpViewVisitor;
import org.skyve.impl.metadata.view.ViewImpl;
import org.skyve.impl.metadata.view.widget.bound.input.Combo;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.sail.execution.ContextualExecutor;
import org.skyve.impl.web.service.agent.AgentContent;
import org.skyve.impl.web.service.agent.AgentRefusal;
import org.skyve.impl.web.service.agent.AgentValues;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.model.document.Collection;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.document.Relation;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.menu.MenuGroup;
import org.skyve.metadata.module.menu.MenuItem;
import org.skyve.metadata.module.query.MetaDataQueryDefinition;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.router.UxUi;
import org.skyve.metadata.sail.language.Automation;
import org.skyve.metadata.sail.language.Automation.TestStrategy;
import org.skyve.metadata.sail.language.Interaction;
import org.skyve.metadata.sail.language.Procedure;
import org.skyve.metadata.sail.language.Step;
import org.skyve.metadata.sail.language.step.Call;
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
import org.skyve.metadata.user.Role;
import org.skyve.metadata.user.User;
import org.skyve.metadata.view.View.ViewType;
import org.skyve.sail.InterpretedWebDriverExecutor;
import org.skyve.sail.SailUsers;
import org.skyve.sail.SailViewRoles;
import org.skyve.sail.engine.EngineStepResult.HoldAnswer;
import org.skyve.sail.engine.EngineStepResult.HoldKind;
import org.skyve.util.JSON;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Runs SAIL scripts through the agent engine, in this JVM, with no browser: each step becomes a call of the agent
 * service's tools ({@link EXT#getAgentService()}), as an agent with a {@code write} token would make it over MCP, and
 * each assertion is checked against what the engine answered (plan_agent_mcp_2.md, 2a scope item 8 and P13).
 *
 * <p><b>Sign in.</b> {@code <login/>} loads the user as a sign-in does, checks the password against the stored hash, and
 * builds an {@link AgentPrincipal} for the user in-process, acted by {@value #ACTED_BY} (the user's
 * {@link UserImpl#setActedBy(String) actedBy} too, so the audit records it), with no token; the user becomes the thread's
 * persistence user, which the engine requires. It refuses whom a token's sign-in refuses
 * ({@code DefaultAgentService.authenticate}) where that makes sense in-process: the public user and a user who must
 * change their password. A user registered with {@link #useViewRoles(SailViewRoles)} gets exactly its registered
 * roles, which must be roles the database gives it (here the executor is the server, so a role the database does not
 * give would be real authority); any other user keeps the database's roles. A wrong password, an unknown or an
 * inactive user fails the login, nobody is then signed in, and the engine is never called. The user from before the
 * first login is put back when the automation ends.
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
 * carry no Javadoc of their own. {@link #getResults()} has what each step did.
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

	/** The tool that opens a record. */
	private static final String OPEN = "open";
	/** The tool that sets fields. */
	private static final String SET = "set";
	/** The tool that reads a field. */
	private static final String GET = "get";
	/** The tool that runs a custom action. */
	private static final String ACTION = "action";
	/** The tool that lists a lookup's records. */
	private static final String FIND = "find";
	/** The tool that saves. */
	private static final String SAVE = "save";
	/** The tool that ends a conversation. */
	private static final String CANCEL = "cancel";
	/** The tool that deletes. */
	private static final String DELETE = "delete";
	/** The tool that reads a page of a list. */
	private static final String QUERY = "query";
	/** The tool that zooms into a grid row or an association. */
	private static final String ZOOM_IN = "zoomIn";
	/** The tool that leaves a zoom. */
	private static final String ZOOM_OUT = "zoomOut";
	/** The tool that adds a grid row or a new record. */
	private static final String ADD = "add";
	/** The tool that removes a grid row. */
	private static final String REMOVE = "remove";
	/** The tool that selects a grid row. */
	private static final String SELECT = "select";
	/** The tool that reads more rows of a grid. */
	private static final String ROWS = "rows";
	/** The tool that saves and ends the conversation. */
	private static final String OK = "ok";
	/** The tool that stores a file and sets a content field to it. */
	private static final String ATTACH = "attach";
	/** The argument of a file's bytes in base64. */
	private static final String BASE64 = "base64";
	/** The media type a browser sends for a file whose name gives none. */
	private static final String UNKNOWN_MEDIA_TYPE = "application/octet-stream";
	/** The most times one call is confirmed for the person before the step fails: each hold after the first is a replay
	 * that reached more runs than the engine counted. */
	private static final int MAX_CONFIRMATIONS = 5;
	/** The most questions one call answers before the step fails: as many answers as a browser's request carries. */
	private static final int MAX_QUESTIONS = 20;
	/** The tool that observes the conversation's view. */
	private static final String OBSERVE = "observe";
	/** The argument that says the user confirmed. */
	private static final String CONFIRMED = "confirmed";
	/** The argument that names a grid row. */
	private static final String ROW = "row";
	/** The argument that names the grid of an inline cell. */
	private static final String GRID = "grid";
	/** The argument that searches a lookup's records. */
	private static final String TEXT = "text";
	/** The argument of the first row of a page. */
	private static final String START = "start";
	/** The argument of the first row of a grid's page. */
	private static final String OFFSET = "offset";
	/** The argument of a page's size. */
	private static final String LIMIT = "limit";
	/** The most rows a page of {@value #FIND} answers. */
	private static final int FIND_PAGE = 50;
	/** The most rows a page of {@value #QUERY} answers. */
	private static final int QUERY_PAGE = 100;
	/** The most rows a page of {@value #ROWS} answers. */
	private static final int ROWS_PAGE = 200;
	/** The procedure name of the automation's before steps. */
	private static final String BEFORE_AUTOMATION = "Before Automation";
	/** The procedure name of the automation's after steps. */
	private static final String AFTER_AUTOMATION = "After Automation";
	/** The refusals of what the engine cannot do yet, which fail a step as not yet supported. */
	private static final Set<String> ENGINE_GAPS = Set.of(AgentRefusal.UNSUPPORTED);
	/** The severities of a message that is an error. */
	private static final Set<String> ERRORS = Set.of("error", "fatal");
	/** The steps that check what the step before them did, so they keep its answer. */
	private static final Set<Class<? extends Step>> CHECKS_THE_STEP_BEFORE = Set.of(TestSuccess.class, TestFailure.class, Comment.class);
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
	/** The signed-in agent, or {@code null} when no one is signed in. */
	private @Nullable AgentPrincipal principal;
	/** The thread's persistence user from before the first login, put back when the automation ends. */
	private @Nullable User userBeforeLogin;
	/** Why the latest login failed, or {@code null} if it succeeded. */
	private @Nullable String loginError;
	/** The engine's answer to the step before a check, as an MCP client reads it, or {@code null} if it made no call. */
	private @Nullable AgentAnswer lastAnswer;
	/** Why the step before a check was not yet supported, or {@code null} if it ran. */
	private @Nullable String unsupportedBefore;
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
	 * Creates an executor that keeps the roles the database gives each user and the automations' own test strategies.
	 */
	public SailEngineExecutor() {
		// see useViewRoles and useTestStrategy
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
	 */
	@Override
	public void executeAutomation(@Nonnull Automation automation) {
		initialiseAutomation(automation);
		failures.clear();
		thrown.clear();
		inlineRow = null;
		lastAnswer = null;
		unsupportedBefore = null;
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
			AssertionError error = new AssertionError(message.toString());
			for (Throwable t : thrown) {
				error.addSuppressed(t);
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
			recordChecked(step, failuresBefore);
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
	 * Records a step that ran to its end: failed if a check of it recorded a failure (under Verify), else passed.
	 *
	 * @param step the step; never {@code null}
	 * @param failuresBefore how many failures were recorded before it
	 */
	private void recordChecked(@Nonnull Step step, int failuresBefore) {
		int failuresAfter = failures.size();
		if (failuresAfter > failuresBefore) {
			recordStep(step, EngineStepResult.Outcome.FAILED, failures.get(failuresAfter - 1));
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
	 * Indicates whether the automation makes no assertions.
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
	 * Signs in: loads the user, checks the password, and builds the agent principal (see the class comment). A failed
	 * sign in fails the step, unless the next step is a {@code <testFailure/>}, which then asserts that it failed.
	 *
	 * @param login the step; never {@code null}
	 * @throws IllegalStateException if the sign in fails and the next step is not a {@code <testFailure/>}
	 */
	@Override
	public void executeLogin(@Nonnull Login login) {
		AbstractPersistence persistence = AbstractPersistence.get();
		User before = userBeforeLogin;
		if (before == null) {
			before = Objects.requireNonNull(persistence.getUser(), "The thread's persistence has no user to run SAIL as");
			userBeforeLogin = before;
		}
		String customerName = login.getCustomer();
		customerName = (customerName == null) ?
							Objects.requireNonNull(before.getCustomerName(), "The user to run SAIL as has no customer") :
							substituteTokens(customerName);
		String scriptUserName = login.getUser();
		String userName = substituteTokens(scriptUserName);
		String password = substituteTokens(login.getPassword());

		principal = null;
		lastAnswer = null;
		UserImpl user = signIn(customerName, userName, password);
		String refusal = (user == null) ? "The user name or password is not correct" : refusedToAgents(user);
		if ((user == null) || (refusal != null)) {
			loginError = refusal;
			persistence.setUser(before);
			if ((! (nextStep instanceof TestFailure)) && (! isNoneStrategy())) {
				throw new IllegalStateException(String.format("Login as %s failed: %s", userName, loginError));
			}
			return;
		}
		loginError = null;
		SailViewRoles roles = viewRoles;
		List<String> roleNames = (roles == null) ? null : roles.roleNames(scriptUserName, userName);
		UserImpl agentUser = user;
		if (roleNames != null) {
			agentUser = SailUsers.userWithRoles(user, roleNames);
			requireDatabaseRoles(user, agentUser, roleNames);
			ProvidedRepositoryFactory.getNullSafe().resetMenus(agentUser);
		}
		agentUser.setActedBy(ACTED_BY);
		AgentPrincipal agent = new AgentPrincipal(agentUser, "sail:" + UUID.randomUUID(), ACTED_BY, Set.of(AgentScope.read, AgentScope.write));
		principal = agent;
		persistence.setUser(agent.user());
	}

	/**
	 * Says why a token's sign-in would refuse a user, where that makes sense in-process, as
	 * {@code DefaultAgentService.authenticate} does (its checks are private to it): the public user, and a user who must
	 * change their password. A user who cannot {@link UserImpl#canUseAgents() use agents} is not refused: the test
	 * customer lists no agent roles, so every script would be refused, and the principal is a test principal on a test
	 * database (decision D23).
	 *
	 * @param user the user; never {@code null}
	 * @return why the user is refused, or {@code null} if not
	 */
	private static @Nullable String refusedToAgents(@Nonnull UserImpl user) {
		if (ProvidedRepositoryFactory.isPublicUser(user, ProvidedRepositoryFactory.getNullSafe())) {
			return "The public user may not use agents";
		}
		if (user.isPasswordChangeRequired()) {
			return "The user must change their password first";
		}
		return null;
	}

	/**
	 * Requires the roles registered for a user to be roles the database gives the user: here the executor is the
	 * server, so a role the database does not give would become real authority, which no token could have.
	 *
	 * @param user the user as the database gives it; never {@code null}
	 * @param agentUser the user with its registered roles; never {@code null}
	 * @param roleNames the registered roles' names; never {@code null}
	 * @throws IllegalStateException if a registered role is not one the database gives the user
	 */
	private static void requireDatabaseRoles(@Nonnull UserImpl user, @Nonnull UserImpl agentUser, @Nonnull List<String> roleNames) {
		Customer customer = user.getCustomer();
		List<String> extra = new ArrayList<>();
		for (Module module : customer.getModules()) {
			String moduleName = module.getName();
			for (Role role : module.getRoles()) {
				String roleName = role.getName();
				if (agentUser.isInRole(moduleName, roleName) && (! user.isInRole(moduleName, roleName))) {
					extra.add(moduleName + '.' + roleName);
				}
			}
		}
		if (! extra.isEmpty()) {
			throw new IllegalStateException(String.format("The roles registered for %s %s include %s, which the database does not give them",
															user.getName(), roleNames, extra));
		}
	}

	/**
	 * Loads a user as a sign-in does and checks the password against the stored hash.
	 *
	 * @param customerName the customer; never {@code null}
	 * @param userName the user name; never {@code null}
	 * @param password the password typed; never {@code null}
	 * @return the user with its roles, menus and data scope, or {@code null} if the user is unknown, inactive, has no
	 * 			roles, or the password is wrong
	 */
	private static @Nullable UserImpl signIn(@Nonnull String customerName, @Nonnull String userName, @Nonnull String password) {
		ProvidedRepository repository = ProvidedRepositoryFactory.getNullSafe();
		UserImpl result;
		try {
			result = repository.retrieveUser(customerName + '/' + userName);
		}
		catch (@SuppressWarnings("unused") SecurityException | MetaDataException e) {
			// an inactive user, a user with no roles, or no such customer: refused as a sign in refuses them
			return null;
		}
		if (result == null) {
			return null;
		}
		String hash = result.getPasswordHash();
		return ((hash != null) && EXT.checkPassword(password, hash)) ? result : null;
	}

	/**
	 * Signs out: the agent is forgotten, its conversations are left to expire, and the contexts are cleared.
	 *
	 * @param logout the step; never {@code null}
	 */
	@Override
	public void executeLogout(@Nonnull Logout logout) {
		principal = null;
		lastAnswer = null;
		clear();
	}

	/**
	 * Forgets the agent and puts the thread's persistence user from before the first login back.
	 */
	private void signOut() {
		principal = null;
		loginError = null;
		User before = userBeforeLogin;
		if (before != null) {
			AbstractPersistence.get().setUser(before);
			userBeforeLogin = null;
		}
	}

	/**
	 * Fails the step as not yet supported: there is no other renderer to switch to without a browser.
	 *
	 * @param switchMode the step; never {@code null}
	 */
	@Override
	public void executeSwitchMode(@Nonnull SwitchMode switchMode) {
		throw notYetSupported(switchMode);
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
		arguments.put(Observations.MODULE, moduleName);
		arguments.put(Observations.DOCUMENT, documentName);
		String bizId = edit.getBizId();
		if (bizId != null) {
			arguments.put(Observations.BIZ_ID, substituteTokens(bizId));
		}
		Map<String, Object> observation = result(call(OPEN, arguments));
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
	 * Follows a module's menu item: a list item pushes a list context, as {@code <navigateList/>} does, and an edit item
	 * opens a new record, as {@code <navigateEdit/>} does. The engine has no menu, so the item is found in the module's
	 * menu metadata, and the tools check the user's access when they read the list or open the record; any other kind
	 * of item fails as not yet supported.
	 *
	 * @param menu the step; never {@code null}
	 * @throws IllegalStateException if the module's menu has no such item
	 */
	@Override
	public void executeNavigateMenu(@Nonnull NavigateMenu menu) {
		String moduleName = menu.getModuleName();
		String itemName = menu.getItemName();
		MenuItem item = menuItem(moduleName, itemName);
		if (item == null) {
			throw new IllegalStateException(String.format("<navigateMenu/> module %s has no menu item %s", moduleName, itemName));
		}
		if (item instanceof AbstractDocumentOrQueryOrModelMenuItem listItem) {
			PushListContext push = new PushListContext();
			push.setModuleName(moduleName);
			push.setDocumentName(listItem.getDocumentName());
			push.setQueryName(listItem.getQueryName());
			push.setModelName(listItem.getModelName());
			executePushListContext(push);
			return;
		}
		if (item instanceof EditItem editItem) {
			NavigateEdit edit = new NavigateEdit();
			edit.setModuleName(moduleName);
			edit.setDocumentName(Objects.requireNonNull(editItem.getDocumentName(), "The edit menu item has no document"));
			executeNavigateEdit(edit);
			return;
		}
		throw new NotYetSupportedException(NOT_YET_SUPPORTED + "navigateMenu to a " + item.getClass().getSimpleName());
	}

	/**
	 * Finds a menu item by its path of names or localised names, separated by {@code /}, as the browser executors do.
	 *
	 * @param moduleName the module; never {@code null}
	 * @param itemPath the item's path; never {@code null}
	 * @return the item, or {@code null} if the module's menu has none on the path
	 */
	private static @Nullable MenuItem menuItem(@Nonnull String moduleName, @Nonnull String itemPath) {
		List<MenuItem> items = customer().getModule(moduleName).getMenu().getItems();
		MenuItem result = null;
		for (String part : itemPath.split("/")) {
			String name = part.trim();
			if (result instanceof MenuGroup group) {
				items = group.getItems();
			}
			else if (result != null) {
				return null;
			}
			result = null;
			for (MenuItem candidate : items) {
				if (name.equals(candidate.getName()) || name.equals(candidate.getLocalisedName())) {
					result = candidate;
					break;
				}
			}
			if (result == null) {
				return null;
			}
		}
		return result;
	}

	@Override
	public void executeTestMenu(@Nonnull TestMenu test) {
		throw notYetSupported(test);
	}

	@Override
	public void executeTabSelect(@Nonnull TabSelect tabSelect) {
		throw notYetSupported(tabSelect);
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
										Observations.entry(conversation.observation(), Observations.FIELDS, Observations.BINDING, binding) :
										row.column(conversation.observation(), binding);
		if ((row == null) && (field != null) && field.containsKey(Observations.LOOKUP)) {
			if ((text == null) || text.isEmpty()) {
				setLookup(conversation, binding, null);
			}
			else {
				searchLookup(conversation, binding, text, null);
			}
			return;
		}
		if ((row == null) && (field != null) && field.containsKey(Observations.MEMBERS)) {
			setMembers(conversation, binding, field, text);
			return;
		}
		Object json = jsonValue(dataEnter, context, row, field, binding, text);

		Map<String, Object> arguments = conversationArguments(conversation);
		if (row == null) {
			arguments.put(Observations.BINDING, binding);
			arguments.put(Observations.VALUE, json);
		}
		else {
			Map<String, Object> cell = new LinkedHashMap<>();
			cell.put(Observations.BINDING, binding);
			cell.put(Observations.VALUE, json);
			cell.put(GRID, row.grid());
			cell.put(ROW, row.bizId());
			arguments.put(Observations.VALUES, List.of(cell));
		}
		observed(conversation, call(SET, arguments));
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
		List<Map<String, Object>> options = Observations.list(field, Observations.OPTIONS);
		List<String> members = new ArrayList<>();
		for (String description : membershipItems(text)) {
			members.add(option(options, binding, description, Match.label));
		}
		Map<String, Object> arguments = conversationArguments(conversation);
		arguments.put(Observations.BINDING, binding);
		arguments.put(Observations.MEMBERS, members);
		observed(conversation, call(SET, arguments));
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
		if ((field != null) && field.containsKey(Observations.LOOKUP)) {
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
		return field.containsKey(Observations.OPTIONS) ? Observations.list(field, Observations.OPTIONS) : null;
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
		String key = (match == Match.code) ? Observations.CODE : Observations.DESCRIPTION;
		String result = null;
		int matches = 0;
		for (Map<String, Object> option : options) {
			if (value.equals(option.get(key))) {
				result = (String) option.get(Observations.CODE);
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
		return (position == -1) ? null : (String) options.get(position).get(Observations.CODE);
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
		// SAIL XML turns a blank value into null, whatever the getter's annotation says
		if (isNoneStrategy()) {
			// as in the browser: under None a check does no work
			return;
		}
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
		Map<String, Object> field = Observations.entry(observation, Observations.FIELDS, Observations.BINDING, binding);
		return ((field != null) && field.containsKey(Observations.MEMBERS)) ? field : null;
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
		for (Map<String, Object> option : Observations.list(field, Observations.OPTIONS)) {
			descriptions.put(option.get(Observations.CODE), option.get(Observations.DESCRIPTION));
		}
		List<String> result = new ArrayList<>();
		for (Object member : (List<?>) field.get(Observations.MEMBERS)) {
			result.add(String.valueOf(descriptions.getOrDefault(member, member)));
		}
		return result;
	}

	/**
	 * Keeps the text a field shows in a variable, trimmed, or the part the step's pattern picks.
	 *
	 * @param capture the step; never {@code null}
	 * @throws IllegalStateException if the field shows no text, or the pattern does not match it
	 */
	@Override
	public void executeCaptureValue(@Nonnull CaptureValue capture) {
		String binding = capture.getBinding();
		String variable = capture.getVariable();
		List<String> shown = shown(capture, binding);
		// a combo's or radio's label is what it shows; its position and code follow
		String text = shown.get(0).trim();
		if (text.isEmpty()) {
			throw new IllegalStateException(String.format("[%s] shows no value to keep in {var:%s}", binding, variable));
		}
		String pattern = capture.getPattern();
		String kept = CaptureStep.extract(pattern, text);
		if (kept == null) {
			throw new IllegalStateException(String.format("[%s] shows '%s', which the pattern %s does not match", binding, text, pattern));
		}
		putVariable(variable, kept.trim());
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
			arguments.put(Observations.BINDING, binding);
			Map<String, Object> answer = observed(conversation, call(GET, arguments));
			if (answer == null) {
				throw new IllegalStateException("[" + binding + "] cannot be read: " + lastRefusal());
			}
			field = Observations.entry(answer, Observations.FIELDS, Observations.BINDING, binding);
			json = answer.get(Observations.VALUE);
		}
		else {
			field = row.column(conversation.observation(), binding);
			json = row.value(conversation.observation(), binding);
		}
		List<Map<String, Object>> options = (field == null) ? null : options(field);
		if (options != null) {
			return optionTexts(context, row, options, binding, json);
		}
		if ((field != null) && field.containsKey(Observations.LOOKUP)) {
			Object description = field.get(Observations.DESCRIPTION);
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
			if (code.equals(option.get(Observations.CODE))) {
				return List.of(String.valueOf(option.get(Observations.DESCRIPTION)), code, String.valueOf(combo ? i + 1 : i));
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

	@Override
	public void executeTestDataEnter(@Nonnull TestDataEnter testDataEnter) {
		throw notYetSupported(testDataEnter);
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
		arguments.put(Observations.BINDING, binding);
		arguments.put(AgentContent.FILE_NAME_KEY, fileName);
		arguments.put(AgentContent.CONTENT_TYPE_KEY, (mimeType == null) ? UNKNOWN_MEDIA_TYPE : mimeType.toString());
		arguments.put(BASE64, Base64.getEncoder().encodeToString(classpathFile(resource)));
		AgentAnswer answer = call(ATTACH, arguments);
		Map<String, Object> result = answer.result();
		if ((result != null) && result.containsKey(Observations.FIELDS)) {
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
				Map<String, Object> field = Observations.entry(result, Observations.FIELDS, Observations.BINDING, binding);
				check((field != null) && (field.get(Observations.VALUE) != null),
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

	@Override
	public void executeCaptureCell(@Nonnull CaptureCell capture) {
		throw notYetSupported(capture);
	}

	@Override
	public void executeCaptureTitle(@Nonnull CaptureTitle capture) {
		throw notYetSupported(capture);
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
		arguments.put(Observations.NAME, name);
		arguments.put(CONFIRMED, Boolean.TRUE);
		AgentAnswer answer = confirming(action.getConfirm(), conversation, name, ACTION, arguments);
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
	 * Returns the edit view the engine shows a context's document with.
	 *
	 * @param context the context; never {@code null}
	 * @return the {@code agent} UX/UI's edit view; never {@code null}
	 */
	private static @Nonnull ViewImpl editView(@Nonnull EngineContext context) {
		return (ViewImpl) documentOf(context).getView(UxUi.AGENT_NAME, customer(), ViewType.edit.toString());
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
		arguments.put(CONFIRMED, Boolean.TRUE);
		AgentAnswer answer = confirming(save.getConfirm(), conversation, "Save", SAVE, arguments);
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
		arguments.put(CONFIRMED, Boolean.TRUE);
		AgentAnswer answer = confirming(ok.getConfirm(), conversation, "OK", OK, arguments);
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
		AgentAnswer answer = call(CANCEL, conversationArguments(conversation));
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
		arguments.put(CONFIRMED, Boolean.TRUE);
		AgentAnswer answer = confirming(delete.getConfirm(), conversation, "Delete", DELETE, arguments);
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
		AgentAnswer answer = confirming(zoomOut.getConfirm(), conversation, "ZoomOut", ZOOM_OUT, conversationArguments(conversation));
		if ((answer != null) && succeeded(zoomOut, conversation, answer)) {
			pop();
		}
	}

	/**
	 * Removes the zoomed-in row from its grid, confirming any confirmation it meets or declining it
	 * ({@code confirm="false"}, see {@link #confirming}), and pops the context if it did.
	 *
	 * @param remove the step; never {@code null}
	 */
	@Override
	public void executeRemove(@Nonnull Remove remove) {
		EngineContext.Conversation conversation = conversation(editContext(remove), remove);
		AgentAnswer answer = confirming(remove.getConfirm(), conversation, "Remove", REMOVE, conversationArguments(conversation));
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
		arguments.put(Observations.BINDING, zoom.getBinding());
		if (succeeded(zoom, conversation, call(ZOOM_IN, arguments))) {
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
	 * observation shows is not called; otherwise the call is made, and its hold is left unconfirmed (the service has no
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
		Map<String, Object> action = Observations.entry(conversation.observation(), Observations.ACTIONS, Observations.NAME, viewAction);
		Object text = (action == null) ? null : action.get(Observations.CONFIRM);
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
		AgentAnswer answer = call(OBSERVE, conversationArguments(conversation), true).answer();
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
		if ((result != null) && result.containsKey(Observations.FIELDS)) {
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
		arguments.put(Observations.BINDING, binding);
		Map<String, Object> observation = observed(conversation, call(ADD, arguments));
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
		if (Boolean.TRUE.equals(grid.get(Observations.INLINE))) {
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
		arguments.put(Observations.BINDING, binding);
		arguments.put(ROW, gridRow(context, conversation, binding, grid, step));
		if (observed(conversation, call(ZOOM_IN, arguments)) != null) {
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
		rowOperation(remove, remove.getBinding(), REMOVE);
	}

	/**
	 * Selects a row of a data grid.
	 *
	 * @param select the step; never {@code null}
	 */
	@Override
	public void executeDataGridSelect(@Nonnull DataGridSelect select) {
		rowOperation(select, select.getBinding(), SELECT);
	}

	/**
	 * Runs a tool on a row of a data grid that stays in the frame.
	 *
	 * @param step the step naming the row; never {@code null}
	 * @param binding the grid's binding; never {@code null}
	 * @param tool {@value #REMOVE} or {@value #SELECT}; never {@code null}
	 */
	private void rowOperation(@Nonnull GridRowStep step, @Nonnull String binding, @Nonnull String tool) {
		EngineContext context = editContext(step);
		EngineContext.Conversation conversation = conversation(context, step);
		Map<String, Object> grid = Observations.dataGrid(conversation.observation(), binding);
		Map<String, Object> arguments = conversationArguments(conversation);
		arguments.put(Observations.BINDING, binding);
		arguments.put(ROW, gridRow(context, conversation, binding, grid, step));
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
		arguments.put(Observations.BINDING, grid.get(Observations.NAME));
		enterFromListGrid(context, conversation, call(ADD, arguments));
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
		String queryName = zoom.getQueryName();
		String documentName = zoom.getDocumentName();
		String modelName = zoom.getModelName();
		if (context.getViewType() == ViewType.list) {
			EngineContext list = listContext(context, zoom.getModuleName(), queryName, documentName, modelName);
			openInNewContext(Objects.requireNonNull(list.getModuleName()),
								Objects.requireNonNull(list.getDocumentName()),
								listRow(list, zoom));
			return;
		}
		EngineContext.Conversation conversation = conversation(context, zoom);
		Map<String, Object> arguments = listGridRowArguments(context, conversation, listGridOf(conversation, queryName, documentName, modelName), zoom);
		enterFromListGrid(context, conversation, call(ZOOM_IN, arguments));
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
		String queryName = select.getQueryName();
		String documentName = select.getDocumentName();
		String modelName = select.getModelName();
		if (context.getViewType() == ViewType.list) {
			// selecting a row of a list view changes nothing on the server: the row must be there
			listRow(listContext(context, select.getModuleName(), queryName, documentName, modelName), select);
			return;
		}
		EngineContext.Conversation conversation = conversation(context, select);
		Map<String, Object> arguments = listGridRowArguments(context, conversation, listGridOf(conversation, queryName, documentName, modelName), select);
		observed(conversation, call(SELECT, arguments));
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
	 * Builds the arguments that name a row of a list grid: the grid by its name and the row the step names.
	 *
	 * @param context the step's context; never {@code null}
	 * @param conversation its conversation; never {@code null}
	 * @param grid the observed list grid; never {@code null}
	 * @param step the step; never {@code null}
	 * @return the arguments; never {@code null}
	 */
	private @Nonnull Map<String, Object> listGridRowArguments(@Nonnull EngineContext context,
																@Nonnull EngineContext.Conversation conversation,
																@Nonnull Map<String, Object> grid,
																@Nonnull GridRowStep step) {
		String name = Objects.requireNonNull((String) grid.get(Observations.NAME), "A list grid with no name");
		Map<String, Object> result = conversationArguments(conversation);
		result.put(Observations.BINDING, name);
		result.put(ROW, gridRow(context, conversation, name, grid, step));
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
		if ((! observation.containsKey(Observations.OPENED_FROM)) && (Observations.depth(observation) > context.getDepth())) {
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
	 * Finds the bizId of the row a list grid step names in a list's pages, through the {@value #QUERY} tool, in the
	 * list's own order. A model's list cannot be queried yet.
	 *
	 * @param list the list's context; never {@code null}
	 * @param step the step naming the row; never {@code null}
	 * @return the bizId; never {@code null}
	 * @throws IllegalStateException if no row is at the position or contains the text
	 */
	private @Nonnull String listRow(@Nonnull EngineContext list, @Nonnull GridRowStep step) {
		PushListContext push = Objects.requireNonNull(list.getList());
		if (push.getModelName() != null) {
			throw new NotYetSupportedException(NOT_YET_SUPPORTED + opCode(step) + " on a list of a model, which the query tool does not read");
		}
		String result = pagedRow(QUERY, queryArguments(push), START, step, documentOf(list));
		if (result == null) {
			throw new IllegalStateException("The list has no " + describeRow(step));
		}
		return result;
	}

	/**
	 * Starts the {@value #QUERY} tool's arguments for a list: a list of a document's default query names the document
	 * as its query (ContextualExecutor.newContext), and is passed as the document.
	 *
	 * @param push the list; never {@code null}
	 * @return a new mutable map; never {@code null}
	 */
	private static @Nonnull Map<String, Object> queryArguments(@Nonnull PushListContext push) {
		String moduleName = Objects.requireNonNull(push.getModuleName());
		String queryName = Objects.requireNonNull(push.getQueryName());
		Map<String, Object> result = new LinkedHashMap<>();
		result.put(Observations.MODULE, moduleName);
		result.put((customer().getModule(moduleName).getMetaDataQuery(queryName) == null) ? Observations.DOCUMENT : QUERY, queryName);
		result.put(LIMIT, Integer.valueOf(QUERY_PAGE));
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
		if (grid.get(Observations.BINDING) instanceof String binding) {
			Document document = documentOf(context);
			Attribute attribute = BindUtil.getMetaDataForBinding(customer, module, document, binding).getAttribute();
			return (attribute instanceof Relation relation) ? module.getDocument(customer, relation.getDocumentName()) : null;
		}
		if (grid.get(Observations.QUERY) instanceof String queryName) {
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
			if (row.get(Observations.VALUES) instanceof Map<?, ?> values) {
				Map<String, Object> texts = new LinkedHashMap<>();
				for (Map.Entry<String, Object> value : ((Map<String, Object>) values).entrySet()) {
					String binding = value.getKey();
					texts.put(binding, displayed(customer, module, document, binding, value.getValue()));
				}
				displayed.put(Observations.VALUES, texts);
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
		arguments.put(Observations.MODULE, moduleName);
		arguments.put(Observations.DOCUMENT, documentName);
		if (bizId != null) {
			arguments.put(Observations.BIZ_ID, bizId);
		}
		Map<String, Object> observation = result(call(OPEN, arguments));
		if (observation != null) {
			pushRoot(new EngineContext.Conversation(c(observation), observation));
		}
	}

	/**
	 * Returns the bizId of the row of a grid on the view that a step names, reading further pages through the
	 * {@value #ROWS} tool when the observation's first rows do not have it.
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
		String result = Observations.rowBizId(displayed(document, Observations.list(grid, Observations.ROWS)), row, rowContaining);
		if ((result == null) && Boolean.TRUE.equals(grid.get(Observations.TRUNCATED))) {
			Map<String, Object> arguments = conversationArguments(conversation);
			arguments.put(Observations.BINDING, binding);
			arguments.put(LIMIT, Integer.valueOf(ROWS_PAGE));
			result = pagedRow(ROWS, arguments, OFFSET, step, document);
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
			Map<String, Object> source = page.containsKey(Observations.GRIDS) ?
											Observations.grid(page, (String) Objects.requireNonNull(arguments.get(Observations.BINDING))) :
											page;
			List<Map<String, Object>> rows = Observations.list(source, Observations.ROWS);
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
		for (Map<String, Object> row : Observations.list(grid, Observations.ROWS)) {
			result.add((String) row.get(Observations.BIZ_ID));
		}
		return result;
	}

	/**
	 * Asserts how many rows of a grid contain some text, or how many it has: a list view's rows (its list, or the list
	 * the step names) through the {@value #QUERY} tool, with no filter; a grid on the current edit view (a data grid by
	 * binding, a list grid by query or model) from a fresh observation. Values are matched as their display text.
	 *
	 * @param test the step; never {@code null}
	 */
	@Override
	public void executeTestGridRows(@Nonnull TestGridRows test) {
		EngineContext context = context(test);
		String containing = test.getRowContaining();
		String rowContaining = (containing == null) ? null : substituteTokens(containing);
		int rows = (context.getViewType() == ViewType.list) ? listRows(context, test, rowContaining) : viewGridRows(context, test, rowContaining);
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
	 * Counts the rows of a list, through every page of the {@value #QUERY} tool.
	 *
	 * @param context the list view's context; never {@code null}
	 * @param test the step, which may name another list; never {@code null}
	 * @param rowContaining the text the rows counted contain, or {@code null} for every row
	 * @return the count
	 */
	private int listRows(@Nonnull EngineContext context, @Nonnull TestGridRows test, @Nullable String rowContaining) {
		EngineContext list = listContext(context, test.getModuleName(), test.getQueryName(), test.getDocumentName(), test.getModelName());
		PushListContext push = Objects.requireNonNull(list.getList());
		if (push.getModelName() != null) {
			throw new NotYetSupportedException(NOT_YET_SUPPORTED + "testGridRows on a list of a model, which the query tool does not read");
		}
		Map<String, Object> arguments = queryArguments(push);
		Document document = documentOf(list);
		int result = 0;
		int start = 0;
		while (true) {
			arguments.put(START, Integer.valueOf(start));
			Map<String, Object> page = result(call(QUERY, arguments));
			if (page == null) {
				throw new IllegalStateException("The list cannot be read: " + lastRefusal());
			}
			List<Map<String, Object>> rows = Observations.list(page, Observations.ROWS);
			result += Observations.count(displayed(document, rows), rowContaining);
			if (rows.isEmpty() || (! Observations.hasMore(page, start + rows.size()))) {
				return result;
			}
			start += rows.size();
		}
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
		Map<String, Object> observation = observed(conversation, call(OBSERVE, conversationArguments(conversation)));
		if (observation == null) {
			throw new IllegalStateException("The view cannot be observed: " + lastRefusal());
		}
		String binding = test.getBinding();
		Map<String, Object> grid = (binding == null) ?
										Observations.listGrid(observation, listName(test.getQueryName(), test.getDocumentName()), test.getModelName()) :
										Observations.dataGrid(observation, binding);
		if (Boolean.TRUE.equals(grid.get(Observations.TRUNCATED))) {
			throw new NotYetSupportedException(NOT_YET_SUPPORTED + "testGridRows of a grid with more rows than the observation shows");
		}
		return Observations.count(displayed(rowDocument(context, grid), Observations.list(grid, Observations.ROWS)), rowContaining);
	}

	@Override
	public void executeListGridFilter(@Nonnull ListGridFilter filter) {
		throw notYetSupported(filter);
	}

	@Override
	public void executeListGridClearFilter(@Nonnull ListGridClearFilter clear) {
		throw notYetSupported(clear);
	}

	@Override
	public void executeListGridSort(@Nonnull ListGridSort sort) {
		throw notYetSupported(sort);
	}

	@Override
	public void executeListGridTool(@Nonnull ListGridTool tool) {
		throw notYetSupported(tool);
	}

	/**
	 * Picks a lookup's record: the row at a position of its drop down, or the first row containing some text, from the
	 * records {@value #FIND} answers, then sets the lookup to it.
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
		arguments.put(Observations.BINDING, binding);
		arguments.put(LIMIT, Integer.valueOf(FIND_PAGE));
		String bizId = pagedRow(FIND, arguments, START, pick, null);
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
		arguments.put(Observations.BINDING, binding);
		arguments.put(TEXT, search);
		arguments.put(LIMIT, Integer.valueOf(FIND_PAGE));
		arguments.put(START, Integer.valueOf(0));
		Map<String, Object> found = result(call(FIND, arguments));
		if (found == null) {
			// refused, and the next step is a <testFailure/> (or the strategy None), which checks the refusal
			return;
		}
		List<Map<String, Object>> rows = Observations.list(found, Observations.ROWS);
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
		arguments.put(Observations.BINDING, binding);
		arguments.put(Observations.VALUE, bizId);
		observed(conversation, call(SET, arguments));
	}

	/**
	 * Makes a new record for a lookup (its New), in a frame of the conversation; pushes a context for it.
	 *
	 * @param nu the step; never {@code null}
	 */
	@Override
	public void executeLookupDescriptionNew(@Nonnull LookupDescriptionNew nu) {
		zoomIntoLookup(nu.getBinding(), ADD, nu);
	}

	/**
	 * Zooms into a lookup's record (its Edit), in a frame of the conversation; pushes a context for it.
	 *
	 * @param edit the step; never {@code null}
	 */
	@Override
	public void executeLookupDescriptionEdit(@Nonnull LookupDescriptionEdit edit) {
		zoomIntoLookup(edit.getBinding(), ZOOM_IN, edit);
	}

	/**
	 * Runs a lookup's New or Edit and pushes a context for its frame.
	 *
	 * @param binding the lookup's binding; never {@code null}
	 * @param tool {@value #ADD} or {@value #ZOOM_IN}; never {@code null}
	 * @param step the step; never {@code null}
	 */
	private void zoomIntoLookup(@Nonnull String binding, @Nonnull String tool, @Nonnull Step step) {
		EngineContext context = editContext(step);
		EngineContext.Conversation conversation = conversation(context, step);
		Map<String, Object> arguments = conversationArguments(conversation);
		arguments.put(Observations.BINDING, binding);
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
		if ((principal == null) && (! (previousStep instanceof Logout))) {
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

	@Override
	public void executeTestMessage(@Nonnull TestMessage test) {
		throw notYetSupported(test);
	}

	@Override
	public void executeTestWidget(@Nonnull TestWidget test) {
		throw notYetSupported(test);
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

	@Override
	public void executeCall(@Nonnull Call call) {
		throw notYetSupported(call);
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
		AgentPrincipal agent = signedIn();
		AgentAnswer answer = keep(inTransaction(agent, () -> EXT.getAgentService().call(agent, tool, json(arguments))));
		Declined declined = Declined.NONE;
		int confirmed = 0;
		int questions = 0;
		while (true) {
			AgentConfirmation confirmation = answer.confirmation();
			Map<String, Object> question = asked(answer);
			if (confirmation != null) {
				held(tool, confirmation, confirming);
				if (! confirming) {
					LOGGER.info("Hold of {} {}", tool, HoldAnswer.DECLINED);
					return new Called(answer, Declined.NOTHING_RAN);
				}
				answer = confirmHold(agent, tool, arguments, confirmation, confirmed);
				confirmed++;
			}
			else if (question != null) {
				Called called = answerQuestion(agent, tool, arguments, question, confirming, questions);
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
	 * Records a hold the call met in the step's result, never with its id.
	 *
	 * @param tool the held call's tool; never {@code null}
	 * @param confirmation the hold; never {@code null}
	 * @param confirming {@code true} if the hold is confirmed, {@code false} if declined
	 */
	private void held(@Nonnull String tool, @Nonnull AgentConfirmation confirmation, boolean confirming) {
		holds.add(new EngineStepResult.Hold(DELETE.equals(tool) ? HoldKind.DELETE : HoldKind.HUMAN_ACTION,
												tool,
												confirmation.title(),
												confirmation.message(),
												confirming ? HoldAnswer.CONFIRMED : HoldAnswer.DECLINED));
	}

	/**
	 * Confirms a hold for the person, as the person's Yes would through the transport.
	 *
	 * @param agent the signed-in agent; never {@code null}
	 * @param tool the held call's tool; never {@code null}
	 * @param arguments the held call's arguments; never {@code null}
	 * @param confirmation the hold; never {@code null}
	 * @param confirmed how many times the call was confirmed before this
	 * @return the answer to the call run again; never {@code null}
	 * @throws IllegalStateException if the call was confirmed the most times already
	 */
	private @Nonnull AgentAnswer confirmHold(@Nonnull AgentPrincipal agent,
												@Nonnull String tool,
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
		return keep(inTransaction(agent, () -> EXT.getAgentService().confirm(agent, id, tool, json(arguments))));
	}

	/**
	 * Answers a question the call asked, as the person would answer its form through the transport: Yes or OK when
	 * confirming, else No or Cancel; a button that ends the call is sent as the form's decline.
	 *
	 * @param agent the signed-in agent; never {@code null}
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
	private @Nonnull Called answerQuestion(@Nonnull AgentPrincipal agent,
											@Nonnull String tool,
											@Nonnull Map<String, Object> arguments,
											@Nonnull Map<String, Object> question,
											boolean confirming,
											int questions) {
		String message = String.valueOf(question.get(Observations.MESSAGE));
		holds.add(new EngineStepResult.Hold(HoldKind.QUESTION,
												tool,
												String.valueOf(question.get(Observations.TITLE)),
												message,
												confirming ? HoldAnswer.CONFIRMED : HoldAnswer.DECLINED));
		if (questions == MAX_QUESTIONS) {
			throw new IllegalStateException(String.format("The engine asked %s again after %d answers: %s",
															tool, Integer.valueOf(questions), message));
		}
		String code = button(question, confirming);
		boolean ends = strings(question.get(Observations.ABORTS)).contains(code);
		LOGGER.info("Question of {} answered {}", tool, code);
		String id = String.valueOf(question.get(Observations.ID));
		String sent = ends ? null : code;
		AgentAnswer answer = keep(inTransaction(agent, () -> EXT.getAgentService().answer(agent, id, sent, tool, json(arguments))));
		if (ends) {
			return new Called(answer, Declined.NOTHING_RAN);
		}
		return new Called(answer, confirming ? Declined.NONE : Declined.ANSWERED_NO);
	}

	/**
	 * Returns the question a call asked, if its answer is the refusal of one ({@value AgentRefusal#QUESTION_PENDING}
	 * with {@code asked}); not one an earlier call asked, which this call cannot answer.
	 *
	 * @param answer the answer; never {@code null}
	 * @return the pending question, or {@code null} if the call asked none
	 */
	@SuppressWarnings("unchecked") // the agent tools' answers are maps, lists and scalars
	private static @Nullable Map<String, Object> asked(@Nonnull AgentAnswer answer) {
		Map<String, Object> detail = answer.detail();
		if (AgentRefusal.QUESTION_PENDING.equals(answer.code()) &&
				(detail != null) &&
				Boolean.TRUE.equals(detail.get(AgentRefusal.ASKED_KEY)) &&
				(detail.get(AgentRefusal.PENDING_QUESTION_KEY) instanceof Map<?, ?> question)) {
			return (Map<String, Object>) question;
		}
		return null;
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
	private static @Nonnull String button(@Nonnull Map<String, Object> question, boolean confirming) {
		List<String> buttons = strings(question.get(Observations.BUTTONS));
		for (String code : confirming ? List.of("YES", "OK") : List.of("NO", "CANCEL")) {
			if (buttons.contains(code)) {
				return code;
			}
		}
		throw new IllegalStateException("The question has no " + (confirming ? "Yes or OK" : "No or Cancel") + " button: " + buttons);
	}

	/**
	 * Returns a list of strings from an answer, as JSON gives it.
	 *
	 * @param value the value, a list of strings or {@code null}
	 * @return the strings, empty for {@code null}; never {@code null}
	 */
	private static @Nonnull List<String> strings(@Nullable Object value) {
		List<String> result = new ArrayList<>();
		if (value instanceof List<?> list) {
			for (Object item : list) {
				result.add(String.valueOf(item));
			}
		}
		return result;
	}

	/**
	 * Calls the agent service as the agent's user, then rolls the thread's transaction back and begins another.
	 *
	 * @param agent the signed-in agent; never {@code null}
	 * @param service the call; never {@code null}
	 * @return the service's answer; never {@code null}
	 */
	private static @Nonnull AgentAnswer inTransaction(@Nonnull AgentPrincipal agent, @Nonnull Supplier<AgentAnswer> service) {
		AbstractPersistence persistence = AbstractPersistence.get();
		persistence.setUser(agent.user());
		try {
			return service.get();
		}
		finally {
			// a write tool ended the thread's transaction; a read tool leaves it to the caller, who rolls it back
			persistence.rollback();
			persistence.begin();
		}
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
											answer.confirmation());
		lastAnswer = kept;
		return kept;
	}

	/**
	 * Returns the signed-in agent.
	 *
	 * @return the agent; never {@code null}
	 * @throws IllegalStateException if no one is signed in
	 */
	private @Nonnull AgentPrincipal signedIn() {
		AgentPrincipal result = principal;
		if (result == null) {
			throw new IllegalStateException("No one is signed in: a <login/> must succeed first");
		}
		return result;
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
		if ((result != null) && result.containsKey(Observations.FIELDS)) {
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
		return (String) Objects.requireNonNull(observation.get(Observations.C), "The observation has no c");
	}

	/**
	 * Starts a tool's arguments with the conversation's {@code c}.
	 *
	 * @param conversation the conversation; never {@code null}
	 * @return a new mutable map; never {@code null}
	 */
	private static @Nonnull Map<String, Object> conversationArguments(@Nonnull EngineContext.Conversation conversation) {
		Map<String, Object> result = new LinkedHashMap<>();
		result.put(Observations.C, conversation.c());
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
			Object messages = (detail == null) ? null : detail.get(Observations.MESSAGES);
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
		for (Map<String, Object> message : Observations.list(observation, Observations.MESSAGES)) {
			Object severity = message.get(Observations.SEVERITY);
			if ((severity != null) && ERRORS.contains(severity)) {
				result.add(String.valueOf(message.get(Observations.SUMMARY)));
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
			return "it answered with the messages " + Observations.list(result, Observations.MESSAGES);
		}
		Map<String, Object> detail = answer.detail();
		Object messages = (detail == null) ? null : detail.get(Observations.MESSAGES);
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
		push.setModuleName((String) observation.get(Observations.MODULE));
		push.setDocumentName((String) observation.get(Observations.DOCUMENT));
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
		if ((result == null) || (! result.containsKey(Observations.C))) {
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
		observed(goesOn, call(OBSERVE, conversationArguments(goesOn)));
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
			Map<String, Object> shownGrid = Observations.entry(observation, Observations.GRIDS, Observations.BINDING, grid());
			return (shownGrid == null) ? null : Observations.entry(shownGrid, "columns", Observations.BINDING, binding);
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
			Map<String, Object> row = Observations.entry(Observations.dataGrid(observation, gridBinding), Observations.ROWS, Observations.BIZ_ID, rowId);
			if (row == null) {
				throw new IllegalStateException("[" + gridBinding + "] no longer shows the row " + rowId);
			}
			Object values = row.get(Observations.VALUES);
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
