package org.skyve.sail.engine;

import java.beans.Introspector;
import java.io.IOException;
import java.io.InputStream;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.time.LocalDateTime;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.HexFormat;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.Set;

import org.skyve.content.MimeType;
import org.skyve.domain.Bean;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.metadata.model.document.field.ConvertibleField;
import org.skyve.impl.metadata.module.ModuleImpl;
import org.skyve.impl.metadata.module.menu.CalendarItem;
import org.skyve.impl.metadata.module.menu.EditItem;
import org.skyve.impl.metadata.module.menu.LinkItem;
import org.skyve.impl.metadata.module.menu.ListItem;
import org.skyve.impl.metadata.module.menu.MapItem;
import org.skyve.impl.metadata.module.menu.TreeItem;
import org.skyve.impl.metadata.view.NoOpViewVisitor;
import org.skyve.impl.metadata.view.ViewImpl;
import org.skyve.impl.metadata.view.widget.bound.input.CheckMembership;
import org.skyve.impl.metadata.view.widget.bound.input.Combo;
import org.skyve.impl.metadata.view.widget.bound.input.ListMembership;
import org.skyve.impl.metadata.view.widget.bound.input.LookupDescription;
import org.skyve.impl.metadata.view.widget.bound.input.Radio;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataGrid;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataGridBoundColumn;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataRepeater;
import org.skyve.impl.sail.execution.ContextualExecutor;
import org.skyve.impl.web.service.agent.AgentContent;
import org.skyve.impl.web.service.agent.AgentToolNames;
import org.skyve.impl.web.service.agent.draft.DraftCall;
import org.skyve.impl.web.service.agent.draft.DraftStep;
import org.skyve.impl.web.service.agent.draft.DraftUnresolved;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.SortDirection;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.model.document.Bizlet.DomainValue;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.document.DomainType;
import org.skyve.metadata.model.document.Relation;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.menu.MenuGroup;
import org.skyve.metadata.module.menu.MenuItem;
import org.skyve.metadata.router.UxUi;
import org.skyve.metadata.sail.language.Automation;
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
import org.skyve.util.Binder.TargetMetaData;
import org.skyve.util.JSON;
import org.skyve.util.OWASP;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The SAIL-to-task converter's step mapper ({@link SailTaskConverter}): an executor that runs nothing, but for each step
 * derives the calls {@link SailEngineExecutor} makes for it, as {@link DraftCall}s that are not answered, or says why the
 * step carries nothing or cannot cross. It follows the contexts as the executor does, with what the metadata tells in
 * place of what an observation would: a field's widget, a grid's inline flag and columns, a constant domain's options,
 * an action's class. The executor's private helpers that shape the calls (the list's query arguments, a list filter's
 * terms, an action's class name, the menu's items) are repeated here; the oracle test
 * ({@code SailConversionOracleH2Test} in skyve-war) pins them to the executor's.
 *
 * <p>A value only a run would know is an {@link Answer} while a part is mapped, and {@code DraftCall.answerOf(n)} once the
 * part's calls are numbered at its end, so that a step that cannot cross takes its calls back without renumbering the
 * answers that later steps hold.
 *
 * <p>Threading: not thread-safe; one converter's thread uses an instance for one automation.
 */
final class SailStepMapper extends ContextualExecutor<ConversionContext> {
	/** The procedure name of an automation's before steps, as the executor names it. */
	private static final String BEFORE_AUTOMATION = "Before Automation";
	/** The procedure name of an automation's after steps, as the executor names it. */
	private static final String AFTER_AUTOMATION = "After Automation";
	/** The suffix of the procedure name of an interaction's after steps, as the executor names it. */
	private static final String AFTER = " (after)";
	/** An attach's argument naming the SHA-256 of the file, in place of its bytes (the seam's draft model). */
	static final String SHA256_KEY = "sha256";
	/** The media type of a file whose name has no known type, as the executor sends it. */
	private static final String UNKNOWN_MEDIA_TYPE = "application/octet-stream";
	/** The steps that keep an inline row's edit, as the executor's {@code KEEPS_INLINE_ROW}. */
	private static final Set<Class<? extends Step>> KEEPS_INLINE_ROW = Set.of(DataEnter.class,
																				TestValue.class,
																				LookupDescriptionPick.class,
																				LookupDescriptionAutoComplete.class,
																				CaptureValue.class,
																				Comment.class,
																				TestSuccess.class,
																				TestFailure.class);
	/** Why a context step carries nothing. */
	private static final String A_CONTEXT_STEP = "a context step: it names the view later steps address";
	/** What a place is said to be when its step could not cross. */
	private static final String WHICH_CANNOT_CROSS = ", which cannot cross";
	/** Why a check carries nothing. */
	private static final String A_CHECK = "a check: a task has outputs and fails loudly, it does not assert";
	/** Why a row found by text is said. */
	private static final String FOUND_BY_TEXT = "row found by text '%s': the first row that contains it in any column";

	/** The customer whose metadata types the values. */
	private final @Nonnull Customer customer;
	/** The parts converted so far. */
	private final List<SailConversion> conversions = new ArrayList<>();
	/** The widgets of each view the converter has read, by module, document and view type. */
	private final Map<String, ViewWidgets> widgets = new HashMap<>();
	/** The calls and unresolved steps of the part being converted, in order. */
	private List<Pending> pending = new ArrayList<>();
	/** The report lines of the part being converted, in order. */
	private List<Line> lines = new ArrayList<>();
	/** The finder each list step's filter or sort was folded into, by the list step's place. */
	private final Map<String, String> folded = new HashMap<>();
	/** The provisional ids of the calls a step that could not cross took back. */
	private final Set<Integer> voided = new HashSet<>();
	/** The values a convertible {@code captureValue} kept, by variable. */
	private final Map<String, Capture> captures = new HashMap<>();
	/** Why each variable a step that cannot cross kept is not known, by variable. */
	private final Map<String, String> uncaptured = new HashMap<>();
	/** The index of the part being converted, from 0. */
	private int part = -1;
	/** The name of the part being converted. */
	private @Nonnull String partName = "";
	/** The last provisional id given to a call. */
	private int ids;
	/** The last conversation label made up. */
	private int labels;
	/** The line of the step being converted. */
	private @Nullable Line line;
	/** The step after the one being converted in its procedure, or {@code null}. */
	private @Nullable Step nextStep;
	/** The inline grid row the steps address, as the executor's {@code inlineRow}, or {@code null}. */
	private @Nullable Inline inline;

	/**
	 * Creates a mapper for one automation.
	 *
	 * @param customer the customer whose metadata types the values; never {@code null}
	 */
	SailStepMapper(@Nonnull Customer customer) {
		this.customer = customer;
	}

	/**
	 * Converts an automation, part by part.
	 *
	 * @param automation the automation; never {@code null}
	 * @return the parts; never {@code null}
	 */
	@Nonnull List<SailConversion> convert(@Nonnull Automation automation) {
		executeAutomation(automation);
		return List.copyOf(conversions);
	}

	/**
	 * A value only a run would know, while a part is converted: the answer of the call with a provisional id, made in a
	 * part.
	 *
	 * @param id the call's provisional id
	 * @param part the index of the part that made the call
	 */
	record Answer(int id, int part) {
		// a marker; DraftCall.answerOf replaces it when the part's calls are numbered
	}

	/**
	 * A value a convertible {@code captureValue} kept: the answer of its {@code get}, and whether the value is text a
	 * later step can use as it is (a text attribute with no converter, or an implicit one such as a bizId).
	 *
	 * @param answer the {@code get}'s answer; never {@code null}
	 * @param plain whether the captured value is its own text
	 * @param place the place of the capture
	 */
	private record Capture(@Nonnull Answer answer, boolean plain, @Nonnull String place) {}

	/**
	 * The inline grid row the steps address: the context of its view, the grid's binding, the answer that stands for the
	 * row's bizId, and the row the converter added, if it did.
	 *
	 * @param context the context; never {@code null}
	 * @param grid the grid's binding; never {@code null}
	 * @param row the row's answer; never {@code null}
	 * @param added the row the converter's {@code add} made, or {@code null}
	 */
	private record Inline(@Nonnull ConversionContext context, @Nonnull String grid, @Nonnull Answer row, @Nullable ConversionContext.AddedRow added) {}

	/**
	 * A call or an unresolved step of a part, before the part's calls are numbered.
	 *
	 * @param id the call's provisional id, or 0 for an unresolved step
	 * @param conversation the call's conversation label, or {@code null}
	 * @param module the module the call addresses, or {@code null}
	 * @param document the document the call addresses, or {@code null}
	 * @param tool the tool, or the unresolved step's op-code
	 * @param arguments the call's arguments, which may hold {@link Answer}s, or {@code null} for an unresolved step
	 * @param shown the text that chose each answered value, by binding; never {@code null}
	 * @param reason why the step cannot cross, or {@code null} for a call
	 */
	private record Pending(int id,
							@Nullable String conversation,
							@Nullable String module,
							@Nullable String document,
							@Nonnull String tool,
							@Nullable Map<String, Object> arguments,
							@Nonnull Map<String, String> shown,
							@Nullable String reason) {}

	/**
	 * A report line while its part is converted.
	 *
	 * <p>Threading: not thread-safe.
	 */
	private static final class Line {
		/** The step's procedure. */
		private final @Nonnull String procedure;
		/** The step's number in its procedure, from 1. */
		private final int number;
		/** The step's op-code. */
		private final @Nonnull String step;
		/** The step's result, once known. */
		private @Nullable SailStepReport.Result result;
		/** Why the step carries nothing or cannot cross. */
		private @Nullable String reason;
		/** The provisional ids of the step's calls, or of its unresolved step. */
		private final List<Integer> ids = new ArrayList<>();
		/** What the report says of the step. */
		private final Set<String> notes = new LinkedHashSet<>();
		/** Whether the step's filter or sort may be folded into a later finder. */
		private boolean listState;

		/**
		 * @param procedure the step's procedure
		 * @param number the step's number
		 * @param step the step's op-code
		 */
		Line(@Nonnull String procedure, int number, @Nonnull String step) {
			this.procedure = procedure;
			this.number = number;
			this.step = step;
		}

		/**
		 * @return the step's place, as the known differences name a step: its procedure, {@code #} and its number
		 */
		@Nonnull String place() {
			return procedure + " #" + number;
		}
	}

	/**
	 * Thrown by a step's mapping when the step cannot cross.
	 */
	private static final class CannotCross extends Exception {
		private static final long serialVersionUID = 1L;

		/**
		 * @param reason why the step cannot cross
		 */
		CannotCross(@Nonnull String reason) {
			super(reason, null, false, false);
		}
	}

	// The parts

	/**
	 * Converts the automation's parts: its before steps, each interaction, then its after steps.
	 *
	 * @param automation the automation; never {@code null}
	 */
	@Override
	public void executeAutomation(@Nonnull Automation automation) {
		initialiseAutomation(automation);
		conversions.clear();
		Procedure before = automation.getBefore();
		if (before != null) {
			startPart(BEFORE_AUTOMATION);
			runSteps(BEFORE_AUTOMATION, before.getSteps());
			endPart();
		}
		for (Interaction interaction : automation.getInteractions()) {
			executeInteraction(interaction);
		}
		Procedure after = automation.getAfter();
		if (after != null) {
			startPart(AFTER_AUTOMATION);
			runSteps(AFTER_AUTOMATION, after.getSteps());
			endPart();
		}
	}

	/**
	 * Converts an interaction as one part: its before steps and its steps, numbered together as the executor numbers
	 * them, then its after steps.
	 *
	 * @param interaction the interaction; never {@code null}
	 */
	@Override
	public void executeInteraction(@Nonnull Interaction interaction) {
		String name = interaction.getName();
		startPart(name);
		List<Step> steps = new ArrayList<>();
		Procedure before = interaction.getBefore();
		if (before != null) {
			steps.addAll(before.getSteps());
		}
		steps.addAll(interaction.getSteps());
		runSteps(name, steps);
		Procedure after = interaction.getAfter();
		if (after != null) {
			runSteps(name + AFTER, after.getSteps());
		}
		endPart();
	}

	/**
	 * Starts a part.
	 *
	 * @param name the part's name; never {@code null}
	 */
	private void startPart(@Nonnull String name) {
		part++;
		partName = name;
		pending = new ArrayList<>();
		lines = new ArrayList<>();
	}

	/**
	 * Ends a part: numbers its calls from 1, puts each call's number in place of the answers that name it, says what
	 * each list step's filter or sort came to, and keeps the part's conversion.
	 */
	private void endPart() {
		Map<Integer, Integer> sequences = new HashMap<>();
		int sequence = 0;
		for (Pending each : pending) {
			sequence++;
			if (each.reason() == null) {
				sequences.put(Integer.valueOf(each.id()), Integer.valueOf(sequence));
			}
		}
		List<DraftStep> steps = new ArrayList<>(pending.size());
		sequence = 0;
		for (Pending each : pending) {
			sequence++;
			String reason = each.reason();
			if (reason != null) {
				steps.add(new DraftUnresolved(sequence, each.tool(), reason));
				sequences.put(Integer.valueOf(-each.id()), Integer.valueOf(sequence));
				continue;
			}
			@SuppressWarnings("unchecked")
			Map<String, Object> arguments = (Map<String, Object>) Objects.requireNonNull(numbered(Objects.requireNonNull(each.arguments()), sequences));
			steps.add(new DraftCall(sequence,
									false,
									each.conversation(),
									null,
									each.module(),
									each.document(),
									each.tool(),
									arguments,
									null,
									null,
									false,
									null,
									Map.of(),
									each.shown(),
									List.of()));
		}
		List<SailStepReport> report = new ArrayList<>(lines.size());
		for (Line each : lines) {
			String reason = each.reason;
			if (each.listState) {
				String finder = folded.get(each.place());
				reason = (finder == null) ? reason : "folded into the finder of " + finder;
			}
			List<Integer> numbers = new ArrayList<>(each.ids.size());
			for (Integer id : each.ids) {
				numbers.add(Objects.requireNonNull(sequences.get(id), "A report line's call was not numbered"));
			}
			report.add(new SailStepReport(each.procedure,
											each.number,
											each.step,
											Objects.requireNonNull(each.result, "A step with no result"),
											reason,
											numbers,
											List.copyOf(each.notes)));
		}
		conversions.add(new SailConversion(partName, steps, report));
	}

	/**
	 * Replaces each {@link Answer} in an argument value with {@code DraftCall.answerOf} of its call's number.
	 *
	 * @param value the value; may be {@code null}
	 * @param sequences the number of each call, by provisional id; never {@code null}
	 * @return the value with numbered answers, a new map or list where it holds one
	 */
	private static @Nullable Object numbered(@Nullable Object value, @Nonnull Map<Integer, Integer> sequences) {
		if (value instanceof Answer answer) {
			Integer sequence = Objects.requireNonNull(sequences.get(Integer.valueOf(answer.id())), "An answer of a call that is not in its part");
			return DraftCall.answerOf(sequence.intValue());
		}
		if (value instanceof Map<?, ?> map) {
			Map<String, Object> result = new LinkedHashMap<>();
			for (Map.Entry<?, ?> entry : map.entrySet()) {
				result.put((String) entry.getKey(), numbered(entry.getValue(), sequences));
			}
			return result;
		}
		if (value instanceof List<?> list) {
			List<Object> result = new ArrayList<>(list.size());
			for (Object element : list) {
				result.add(numbered(element, sequences));
			}
			return result;
		}
		return value;
	}

	/**
	 * Converts a procedure's steps.
	 *
	 * @param procedure the procedure's name, as the executor names it; never {@code null}
	 * @param steps the steps; never {@code null}
	 */
	private void runSteps(@Nonnull String procedure, @Nonnull List<Step> steps) {
		for (int i = 0, l = steps.size(); i < l; i++) {
			Step step = steps.get(i);
			nextStep = (i + 1 < l) ? steps.get(i + 1) : null;
			runStep(procedure, i + 1, step);
		}
	}

	/**
	 * Converts one step: its calls, or why it carries nothing, or the unresolved step that says why it cannot cross, in
	 * place of any call it began.
	 *
	 * @param procedure the step's procedure; never {@code null}
	 * @param number the step's number in its procedure, from 1
	 * @param step the step; never {@code null}
	 */
	private void runStep(@Nonnull String procedure, int number, @Nonnull Step step) {
		Inline row = inline;
		if ((row != null) && (! KEEPS_INLINE_ROW.contains(step.getClass()))) {
			inline = null;
		}
		String opCode = opCode(step);
		Line current = new Line(procedure, number, opCode);
		line = current;
		int mark = pending.size();
		String reason = null;
		try {
			step.execute(this);
			reason = expectedToFail(step);
		}
		catch (CannotCrossUnchecked e) {
			reason = Objects.requireNonNull(e.getMessage());
		}
		catch (MetaDataException | IllegalStateException | IllegalArgumentException | UnsupportedOperationException e) {
			// the executor's step would fail as the script stands (a menu item, view or binding the metadata does not have)
			reason = "the step fails as the script stands: " + e.getMessage();
		}
		if (reason != null) {
			List<Pending> taken = pending.subList(mark, pending.size());
			for (Pending call : taken) {
				voided.add(Integer.valueOf(call.id()));
			}
			taken.clear();
			current.ids.clear();
			current.notes.clear();
			int id = ++ids;
			pending.add(new Pending(id, null, null, null, opCode, null, Map.of(), reason));
			current.ids.add(Integer.valueOf(-id));
			current.result = SailStepReport.Result.CANNOT_CROSS;
			current.reason = reason;
		}
		else if (! current.ids.isEmpty()) {
			current.result = SailStepReport.Result.CONVERTED;
			current.reason = null;
		}
		else if (current.result == null) {
			throw new IllegalStateException("The step " + opCode + " neither made a call nor said why it carries nothing");
		}
		lines.add(current);
		line = null;
	}

	/**
	 * Says why a step that converted is a path expected to fail: the step after it is a {@code testFailure}, or it asks
	 * not to be checked.
	 *
	 * @param step the step; never {@code null}
	 * @return why it cannot cross, or {@code null}
	 */
	private @Nullable String expectedToFail(@Nonnull Step step) {
		if (nextStep instanceof TestFailure) {
			return "expected to fail: the next step is testFailure, and a task of a failing path is not a task";
		}
		Boolean testSuccess = null;
		if (step instanceof AbstractAction action) {
			testSuccess = action.getTestSuccess();
		}
		else if (step instanceof Upload upload) {
			testSuccess = upload.getTestSuccess();
		}
		if (Boolean.FALSE.equals(testSuccess)) {
			return "testSuccess=\"false\": the script does not check the step succeeds, and a task fails on a failed call";
		}
		return null;
	}

	// Calls and report lines

	/**
	 * Adds a call to the part.
	 *
	 * @param conversation the call's conversation, or {@code null} for a call outside one
	 * @param module the module the call addresses, or {@code null}
	 * @param document the document the call addresses, or {@code null}
	 * @param tool the tool; never {@code null}
	 * @param arguments the arguments, which may hold {@link Answer}s; never {@code null}
	 * @param shown the text that chose each answered value, by binding; never {@code null}
	 * @return the answer of the call; never {@code null}
	 */
	private @Nonnull Answer call(@Nullable ConversionContext.Conversation conversation,
									@Nullable String module,
									@Nullable String document,
									@Nonnull String tool,
									@Nonnull Map<String, Object> arguments,
									@Nonnull Map<String, String> shown) {
		int id = ++ids;
		pending.add(new Pending(id, (conversation == null) ? null : conversation.label(), module, document, tool, arguments, Map.copyOf(shown), null));
		current().ids.add(Integer.valueOf(id));
		return new Answer(id, part);
	}

	/**
	 * Adds a call in a context's conversation, naming the context's module and document.
	 *
	 * @param context the context; never {@code null}
	 * @param conversation the context's conversation; never {@code null}
	 * @param tool the tool; never {@code null}
	 * @param arguments the arguments, starting with the conversation's; never {@code null}
	 * @param shown the text that chose each answered value, by binding; never {@code null}
	 * @return the answer of the call; never {@code null}
	 */
	private @Nonnull Answer call(@Nonnull ConversionContext context,
									@Nonnull ConversionContext.Conversation conversation,
									@Nonnull String tool,
									@Nonnull Map<String, Object> arguments,
									@Nonnull Map<String, String> shown) {
		return call(conversation, context.getModuleName(), context.getDocumentName(), tool, arguments, shown);
	}

	/**
	 * Returns the line of the step being converted.
	 *
	 * @return the line; never {@code null}
	 */
	private @Nonnull Line current() {
		return Objects.requireNonNull(line, "No step is being converted");
	}

	/**
	 * Says that the step being converted carries nothing.
	 *
	 * @param reason why; never {@code null}
	 */
	private void nothing(@Nonnull String reason) {
		Line current = current();
		current.result = SailStepReport.Result.CARRIED_NOTHING;
		current.reason = reason;
	}

	/**
	 * Adds a note to the step being converted.
	 *
	 * @param note the note; never {@code null}
	 */
	private void note(@Nonnull String note) {
		current().notes.add(note);
	}

	/**
	 * Uses an answer a step holds, refusing one of a call that was taken back or made in another part.
	 *
	 * @param answer the answer; never {@code null}
	 * @param what what the answer stands for, for the reason; never {@code null}
	 * @return the answer; never {@code null}
	 * @throws CannotCross if the answer cannot be used
	 */
	private @Nonnull Answer use(@Nonnull Answer answer, @Nonnull String what) throws CannotCross {
		if (voided.contains(Integer.valueOf(answer.id()))) {
			throw new CannotCross(what + " comes from a step that cannot cross");
		}
		if (answer.part() != part) {
			throw new CannotCross(what + " comes from an earlier part of the script; a task opens and reads its own records");
		}
		return answer;
	}

	/**
	 * Returns the op-code of a step, as the executor names it.
	 *
	 * @param step the step; never {@code null}
	 * @return the op-code; never {@code null}
	 */
	private static @Nonnull String opCode(@Nonnull Step step) {
		return Introspector.decapitalize(step.getClass().getSimpleName());
	}

	/**
	 * Makes up the label of a new conversation, which a converted call opens.
	 *
	 * @return the conversation; never {@code null}
	 */
	private @Nonnull ConversionContext.Conversation newConversation() {
		return new ConversionContext.Conversation("c" + (++labels), part);
	}

	/**
	 * Returns a conversation's arguments: its label.
	 *
	 * @param conversation the conversation; never {@code null}
	 * @return a new mutable map; never {@code null}
	 */
	private static @Nonnull Map<String, Object> conversationArguments(@Nonnull ConversionContext.Conversation conversation) {
		Map<String, Object> result = new LinkedHashMap<>();
		result.put(AgentToolNames.CONVERSATION_KEY, conversation.label());
		return result;
	}

	// Tokens and captured values

	/**
	 * Reads the tokens in a value: notes each {@code {run}} and each {@code {var:x}} from outside as an input, and
	 * returns the capture a whole value names.
	 *
	 * @param text the value, as the script gives it; may be {@code null}
	 * @param whole whether a value that is exactly a captured {@code {var:x}} may be the capture's answer
	 * @return the capture the whole value names, or {@code null}
	 * @throws CannotCross if the value uses a variable a step that cannot cross kept, or a captured one inside other
	 * 			text or where a capture cannot go
	 */
	private @Nullable Capture tokens(@Nullable String text, boolean whole) throws CannotCross {
		if (text == null) {
			return null;
		}
		Capture result = null;
		int brace = text.indexOf('{');
		while (brace >= 0) {
			int end = brace + 1;
			if (text.startsWith(RUN_TOKEN, brace)) {
				note("{run} becomes an input: each run gives its own token");
				end = brace + RUN_TOKEN.length();
			}
			else if (text.startsWith(VARIABLE_TOKEN_START, brace)) {
				int close = text.indexOf('}', brace);
				if (close < 0) {
					throw new CannotCross("'" + text + "' has a " + VARIABLE_TOKEN_START + " with no closing }");
				}
				end = close + 1;
				Capture capture = variable(text.substring(brace + VARIABLE_TOKEN_START.length(), close),
											whole && (brace == 0) && (end == text.length()));
				if (capture != null) {
					result = capture;
				}
			}
			brace = text.indexOf('{', end);
		}
		return result;
	}

	/**
	 * Reads a {@code {var:x}} token: a variable the script is given from outside becomes an input, and a captured one
	 * is its {@code get}'s answer when it is the whole value.
	 *
	 * @param name the variable; never {@code null}
	 * @param whole whether the token is the whole value, where a capture's answer may go
	 * @return the capture, or {@code null} for a variable given from outside
	 * @throws CannotCross if a step that cannot cross kept the variable, or a captured one is not the whole value
	 */
	private @Nullable Capture variable(@Nonnull String name, boolean whole) throws CannotCross {
		String why = uncaptured.get(name);
		if (why != null) {
			throw new CannotCross("{var:" + name + "} is kept by " + why);
		}
		Capture result = captures.get(name);
		if (result == null) {
			note("{var:" + name + "} becomes an input: the script is given it from outside");
		}
		else if (! whole) {
			throw new CannotCross("{var:" + name + "}, which the get of " + result.place() +
									" reads, is used here inside other text or where only text can go; only a whole value can be a run's answer");
		}
		else {
			use(result.answer(), "{var:" + name + "}");
		}
		return result;
	}

	/**
	 * Reads the tokens in a text that is not a value (a search, a row's text), where a captured value cannot go.
	 *
	 * @param text the text; may be {@code null}
	 * @throws CannotCross if the text uses a captured variable, or one a step that cannot cross kept
	 */
	private void textTokens(@Nullable String text) throws CannotCross {
		tokens(text, false);
	}

	/**
	 * Indicates whether a text has a {@code {run}} or a {@code {var:x}}.
	 *
	 * @param text the text; never {@code null}
	 * @return {@code true} if it has one
	 */
	private static boolean hasTokens(@Nonnull String text) {
		return text.contains(RUN_TOKEN) || text.contains(VARIABLE_TOKEN_START);
	}

	// Contexts

	/**
	 * Returns the context a step acts in.
	 *
	 * @param step what the step needs, for the reason; never {@code null}
	 * @return the context; never {@code null}
	 * @throws CannotCross if there is none, or the converter cannot follow its view
	 */
	private @Nonnull ConversionContext context(@Nonnull String step) throws CannotCross {
		ConversionContext result = peek();
		if (result == null) {
			throw new CannotCross(step + " has no context: the script navigates to no view before it");
		}
		String opaque = result.getOpaque();
		if (opaque != null) {
			throw new CannotCross("the view is one the converter cannot follow: " + opaque);
		}
		return result;
	}

	/**
	 * Returns the edit context a step acts in.
	 *
	 * @return the context; never {@code null}
	 * @throws CannotCross if there is none, it is a list, or the converter cannot follow its view
	 */
	private @Nonnull ConversionContext editContext() throws CannotCross {
		ConversionContext result = context(current().step);
		if (result.getViewType() == ViewType.list) {
			throw new CannotCross(current().step + " needs an edit view, and the context is a list");
		}
		return result;
	}

	/**
	 * Returns the conversation of an edit context, which must be one the part's calls opened.
	 *
	 * @param context the context; never {@code null}
	 * @return the conversation; never {@code null}
	 * @throws CannotCross if the context has no conversation, or one an earlier part opened
	 */
	private @Nonnull ConversionContext.Conversation conversation(@Nonnull ConversionContext context) throws CannotCross {
		ConversionContext.Conversation result = context.getConversation();
		if (result == null) {
			throw new CannotCross("needs a record a converted call opened, and the context " + context.getModuleName() + '.' +
									context.getDocumentName() + " was pushed without one");
		}
		if (result.part() != part) {
			throw new CannotCross("the record was opened in an earlier part of the script; a task opens its own records");
		}
		return result;
	}

	/**
	 * Returns the module of a context.
	 *
	 * @param context the context; never {@code null}
	 * @return the module; never {@code null}
	 */
	private @Nonnull Module moduleOf(@Nonnull ConversionContext context) {
		return customer.getModule(Objects.requireNonNull(context.getModuleName(), "A context with no module"));
	}

	/**
	 * Returns the document of a context.
	 *
	 * @param context the context; never {@code null}
	 * @return the document; never {@code null}
	 */
	private @Nonnull Document documentOf(@Nonnull ConversionContext context) {
		return moduleOf(context).getDocument(customer, Objects.requireNonNull(context.getDocumentName(), "A context with no document"));
	}

	/**
	 * Returns the agent view a context's record shows, as the executor's {@code editView}: the create view while the
	 * record is new.
	 *
	 * @param context the context; never {@code null}
	 * @return the view; never {@code null}
	 */
	private @Nonnull ViewImpl editView(@Nonnull ConversionContext context) {
		String viewType = context.isCreated() ? ViewType.edit.toString() : ViewType.create.toString();
		return (ViewImpl) documentOf(context).getView(UxUi.AGENT_NAME, customer, viewType);
	}

	/**
	 * Returns the widgets of the view a context's record shows.
	 *
	 * @param context the context; never {@code null}
	 * @return the widgets; never {@code null}
	 */
	private @Nonnull ViewWidgets widgets(@Nonnull ConversionContext context) {
		Document document = documentOf(context);
		String key = document.getOwningModuleName() + '.' + document.getName() + '.' + context.isCreated();
		return widgets.computeIfAbsent(key, k -> {
			ViewWidgets visited = new ViewWidgets((CustomerImpl) customer, (ModuleImpl) moduleOf(context), (DocumentImpl) document, editView(context));
			visited.visit();
			return visited;
		});
	}

	/**
	 * Pushes the context of a frame a converted call entered: the root of a conversation, or a zoom in one.
	 *
	 * @param conversation the conversation; never {@code null}
	 * @param moduleName the frame's module; never {@code null}
	 * @param documentName the frame's document; never {@code null}
	 * @param depth the frame's depth
	 * @param created whether the frame's record has been created
	 * @param made whether a converted call made the frame's record
	 * @return the pushed context; never {@code null}
	 */
	private @Nonnull ConversionContext pushFrame(@Nonnull ConversionContext.Conversation conversation,
													@Nonnull String moduleName,
													@Nonnull String documentName,
													int depth,
													boolean created,
													boolean made) {
		PushEditContext push = new PushEditContext();
		push.setModuleName(moduleName);
		push.setDocumentName(documentName);
		ConversionContext result = newContext(push, new ConversionContext());
		result.frame(conversation, depth, created, made);
		push(result);
		return result;
	}

	/**
	 * Pushes the context of a view a step opened that cannot cross, so that later steps in it cannot cross either.
	 *
	 * @param moduleName the view's module, or {@code null} if not known
	 * @param documentName the view's document, or {@code null} if not known
	 * @param reason why the converter cannot follow the view; never {@code null}
	 */
	private void pushOpaque(@Nullable String moduleName, @Nullable String documentName, @Nonnull String reason) {
		ConversionContext context = new ConversionContext();
		context.setModuleName(moduleName);
		context.setDocumentName(documentName);
		context.setViewType(ViewType.edit);
		context.setOpaque(reason);
		push(context);
	}

	/**
	 * Returns the module and document a binding leads to from a context's document: the related document of a
	 * collection, an association or a lookup.
	 *
	 * @param context the context; never {@code null}
	 * @param binding the binding; never {@code null}
	 * @return the related document; never {@code null}
	 * @throws CannotCross if the binding is not a relation
	 */
	private @Nonnull Document related(@Nonnull ConversionContext context, @Nonnull String binding) throws CannotCross {
		TargetMetaData target = BindUtil.getMetaDataForBinding(customer, moduleOf(context), documentOf(context), binding);
		if (! (target.getAttribute() instanceof Relation relation)) {
			throw new CannotCross("[" + binding + "] is not a collection, an association or an inverse");
		}
		Document owner = Objects.requireNonNull(target.getDocument());
		return owner.getRelatedDocument(customer, relation.getName());
	}

	/**
	 * Returns the attribute a binding names in a context's record, or in a row of an inline grid, as the executor's
	 * {@code attribute}.
	 *
	 * @param context the context; never {@code null}
	 * @param grid the inline grid's binding, or {@code null} for the record's own field
	 * @param binding the binding; never {@code null}
	 * @return the attribute, or {@code null} for an implicit one
	 * @throws CannotCross if the grid is not a collection
	 */
	private @Nullable Attribute attribute(@Nonnull ConversionContext context, @Nullable String grid, @Nonnull String binding) throws CannotCross {
		Module module = moduleOf(context);
		Document document = documentOf(context);
		if (grid != null) {
			document = related(context, grid);
			module = customer.getModule(document.getOwningModuleName());
		}
		return BindUtil.getMetaDataForBinding(customer, module, document, binding).getAttribute();
	}

	/**
	 * Returns the inline row a binding addresses in a context, as the executor's {@code inlineRow}: the row being edited,
	 * when the binding is one of its grid's columns.
	 *
	 * @param context the context; never {@code null}
	 * @param binding the binding; never {@code null}
	 * @return the row, or {@code null} for the record's own field
	 */
	private @Nullable Inline inlineFor(@Nonnull ConversionContext context, @Nonnull String binding) {
		Inline result = inline;
		if ((result == null) || (result.context() != context)) {
			return null;
		}
		Grid grid = widgets(context).grids.get(result.grid());
		return ((grid != null) && grid.columns.containsKey(binding)) ? result : null;
	}

	// Session and context steps

	/**
	 * Carries nothing: the runner's identity.
	 *
	 * @param login the step; never {@code null}
	 */
	@Override
	public void executeLogin(@Nonnull Login login) {
		nothing("the runner's identity: a task runs as whoever runs it");
	}

	/**
	 * Carries nothing, and forgets the contexts, as the executor does.
	 *
	 * @param logout the step; never {@code null}
	 */
	@Override
	public void executeLogout(@Nonnull Logout logout) {
		clear();
		nothing("the runner's identity: a task runs as whoever runs it");
	}

	/**
	 * Carries nothing: the engine shows every script the agent UX/UI.
	 *
	 * @param switchMode the step; never {@code null}
	 */
	@Override
	public void executeSwitchMode(@Nonnull SwitchMode switchMode) {
		nothing("the engine has no renderer to switch");
	}

	/**
	 * Carries nothing; pushes the list context as the executor does.
	 *
	 * @param push the step; never {@code null}
	 */
	@Override
	public void executePushListContext(@Nonnull PushListContext push) {
		push(newContext(push, new ConversionContext()));
		nothing(A_CONTEXT_STEP);
	}

	/**
	 * Carries nothing; pushes the edit context as the executor does, a frame of the conversation the view below shows
	 * when it shows the same document.
	 *
	 * @param push the step; never {@code null}
	 */
	@Override
	public void executePushEditContext(@Nonnull PushEditContext push) {
		ConversionContext pushed = newContext(push, new ConversionContext());
		ConversionContext showing = peek();
		if ((showing != null) &&
				(showing.getOpaque() == null) &&
				(showing.getConversation() != null) &&
				(showing.getViewType() != ViewType.list) &&
				Objects.equals(showing.getModuleName(), pushed.getModuleName()) &&
				Objects.equals(showing.getDocumentName(), pushed.getDocumentName())) {
			pushed.share(showing);
		}
		push(pushed);
		nothing(A_CONTEXT_STEP);
	}

	/**
	 * Carries nothing; pops the context.
	 *
	 * @param pop the step; never {@code null}
	 */
	@Override
	public void executePopContext(@Nonnull PopContext pop) {
		if (peek() == null) {
			throw new IllegalStateException("<popContext/> has no context to pop");
		}
		pop();
		nothing(A_CONTEXT_STEP);
	}

	/**
	 * Carries nothing; clears the contexts.
	 *
	 * @param clear the step; never {@code null}
	 */
	@Override
	public void executeClearContext(@Nonnull ClearContext clear) {
		clear();
		nothing(A_CONTEXT_STEP);
	}

	// Navigation

	/**
	 * Carries nothing; pushes the list's context, as the executor does.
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
		push(newContext(push, new ConversionContext()));
		nothing("a list view: its finders carry its filter and sort");
	}

	/**
	 * Converts to an {@code open}: of a new record, or of the record a {@code bizId} names, which the report says
	 * becomes an identity input unless a converted {@code captureValue} read it.
	 *
	 * @param edit the step; never {@code null}
	 */
	@Override
	public void executeNavigateEdit(@Nonnull NavigateEdit edit) {
		String moduleName = edit.getModuleName();
		String documentName = edit.getDocumentName();
		String bizId = edit.getBizId();
		Object id = null;
		if (bizId != null) {
			Capture capture;
			try {
				capture = tokens(bizId, true);
			}
			catch (CannotCross e) {
				pushOpaque(moduleName, documentName, "the record of " + current().place() + WHICH_CANNOT_CROSS);
				throw new CannotCrossUnchecked(e);
			}
			if (capture != null) {
				if (! capture.plain()) {
					pushOpaque(moduleName, documentName, "the record of " + current().place() + WHICH_CANNOT_CROSS);
					throw cannot("a captured value its converter formats cannot name a record");
				}
				id = capture.answer();
			}
			else {
				id = bizId;
				if (! hasTokens(bizId)) {
					note("identity input: the literal bizId '" + bizId + "' becomes an input, never a constant of the task");
				}
			}
		}
		open(moduleName, documentName, id);
	}

	/**
	 * Adds an {@code open} of a record and pushes its root frame.
	 *
	 * @param moduleName the module; never {@code null}
	 * @param documentName the document; never {@code null}
	 * @param bizId the record's bizId (a value or an {@link Answer}), or {@code null} for a new record
	 */
	private void open(@Nonnull String moduleName, @Nonnull String documentName, @Nullable Object bizId) {
		Map<String, Object> arguments = new LinkedHashMap<>();
		arguments.put(AgentToolNames.MODULE_KEY, moduleName);
		arguments.put(AgentToolNames.DOCUMENT_KEY, documentName);
		if (bizId != null) {
			arguments.put(Bean.DOCUMENT_ID, bizId);
		}
		ConversionContext.Conversation conversation = newConversation();
		call(conversation, moduleName, documentName, AgentToolNames.OPEN, arguments, Map.of());
		pushFrame(conversation, moduleName, documentName, 0, bizId != null, bizId == null);
	}

	/**
	 * Cannot cross: a tree view needs a browser. The context follows the browser's.
	 *
	 * @param tree the step; never {@code null}
	 */
	@Override
	public void executeNavigateTree(@Nonnull NavigateTree tree) {
		pushOpaque(tree.getModuleName(), tree.getDocumentName(), current().place() + " is browser only: a tree view");
		throw cannot("browser only: a tree view");
	}

	/**
	 * Cannot cross: a map view needs a browser. The context follows the browser's.
	 *
	 * @param map the step; never {@code null}
	 */
	@Override
	public void executeNavigateMap(@Nonnull NavigateMap map) {
		pushOpaque(map.getModuleName(), map.getDocumentName(), current().place() + " is browser only: a map view");
		throw cannot("browser only: a map view");
	}

	/**
	 * Cannot cross: a calendar view needs a browser. The context follows the browser's.
	 *
	 * @param calendar the step; never {@code null}
	 */
	@Override
	public void executeNavigateCalendar(@Nonnull NavigateCalendar calendar) {
		pushOpaque(calendar.getModuleName(), calendar.getDocumentName(), current().place() + " is browser only: a calendar view");
		throw cannot("browser only: a calendar view");
	}

	/**
	 * Cannot cross: a link needs a browser. The context follows the browser's.
	 *
	 * @param link the step; never {@code null}
	 */
	@Override
	public void executeNavigateLink(@Nonnull NavigateLink link) {
		super.executeNavigateLink(link);
		throw browserOnly("a link");
	}

	/**
	 * Cannot cross: the browser's Back. The context follows the browser's.
	 *
	 * @param back the step; never {@code null}
	 */
	@Override
	public void executeNavigateBack(@Nonnull NavigateBack back) {
		super.executeNavigateBack(back);
		throw browserOnly("the browser's Back");
	}

	/**
	 * Cannot cross: the browser's Reload, which reloads the record and drops what was not saved.
	 *
	 * @param refresh the step; never {@code null}
	 */
	@Override
	public void executeRefresh(@Nonnull Refresh refresh) {
		throw browserOnly("the browser's Reload");
	}

	/**
	 * Cannot cross: closing a browser window. The contexts follow the browser's.
	 *
	 * @param close the step; never {@code null}
	 */
	@Override
	public void executeCloseWindow(@Nonnull CloseWindow close) {
		closeWindowContexts();
		throw cannot("browser only: closing a window");
	}

	/**
	 * Marks the view a browser-only step left as one the converter cannot follow, and returns the failure of the step.
	 *
	 * @param what what the step does; never {@code null}
	 * @return the failure, for the step to throw; never {@code null}
	 */
	private @Nonnull CannotCrossUnchecked browserOnly(@Nonnull String what) {
		ConversionContext context = peek();
		String reason = "browser only: " + what;
		if (context != null) {
			context.setOpaque(current().place() + " is " + reason);
		}
		return cannot(reason);
	}

	/**
	 * Converts a menu item as the executor does: an edit item to an {@code open} of a new record, a list item to its
	 * list's context (carrying nothing); any other item cannot cross.
	 *
	 * @param menu the step; never {@code null}
	 */
	@Override
	public void executeNavigateMenu(@Nonnull NavigateMenu menu) {
		String moduleName = menu.getModuleName();
		String itemName = menu.getItemName();
		MenuItem item = menuItem(moduleName, itemName);
		if (item == null) {
			throw new IllegalStateException(String.format("<navigateMenu/> module %s has no menu item %s", moduleName, itemName));
		}
		if ((item instanceof TreeItem) || (item instanceof MapItem) || (item instanceof CalendarItem) || (item instanceof LinkItem)) {
			String reason = "browser only: a menu's " + item.getClass().getSimpleName();
			pushOpaque(moduleName, null, current().place() + " is " + reason);
			throw cannot(reason);
		}
		if (item instanceof MenuGroup) {
			throw cannot("browser only: a menu group only opens in a browser's menu");
		}
		if (item instanceof ListItem listItem) {
			PushListContext push = new PushListContext();
			push.setModuleName(moduleName);
			push.setDocumentName(listItem.getDocumentName());
			push.setQueryName(listItem.getQueryName());
			push.setModelName(listItem.getModelName());
			push(newContext(push, new ConversionContext()));
			nothing("a list view: its finders carry its filter and sort");
			return;
		}
		EditItem editItem = (EditItem) item;
		open(moduleName, Objects.requireNonNull(editItem.getDocumentName(), "The edit menu item has no document"), null);
	}

	/**
	 * Finds a menu item by its path of names or labels, as the executor's {@code menuItem}.
	 *
	 * @param moduleName the module; never {@code null}
	 * @param itemPath the item's path, {@code /}-separated; never {@code null}
	 * @return the item, or {@code null} if the menu has none at the path
	 */
	private @Nullable MenuItem menuItem(@Nonnull String moduleName, @Nonnull String itemPath) {
		List<MenuItem> items = customer.getModule(moduleName).getMenu().getItems();
		MenuItem result = null;
		for (String segment : itemPath.split("/")) {
			String name = segment.trim();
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

	/**
	 * Carries nothing: a check of the menu.
	 *
	 * @param test the step; never {@code null}
	 */
	@Override
	public void executeTestMenu(@Nonnull TestMenu test) {
		nothing(A_CHECK);
	}

	/**
	 * Carries nothing: the engine shows every tab's fields at once.
	 *
	 * @param tabSelect the step; never {@code null}
	 */
	@Override
	public void executeTabSelect(@Nonnull TabSelect tabSelect) {
		nothing("a tab: a call needs none, as the engine shows every tab's fields at once");
	}

	// Data entry

	/**
	 * Converts as the executor does: a lookup to a {@code find} by the text and a {@code set} of the record it answers;
	 * an inline row's cell to a {@code set} of the cell; any other field to a {@code set} of the value typed as a
	 * browser types it ({@link DisplayText}). A membership cannot cross.
	 *
	 * @param dataEnter the step; never {@code null}
	 */
	@Override
	public void executeDataEnter(@Nonnull DataEnter dataEnter) {
		try {
			dataEnter(dataEnter);
		}
		catch (CannotCross e) {
			throw new CannotCrossUnchecked(e);
		}
	}

	/**
	 * Converts a {@code dataEnter}.
	 *
	 * @param dataEnter the step; never {@code null}
	 * @throws CannotCross if it cannot cross
	 */
	private void dataEnter(@Nonnull DataEnter dataEnter) throws CannotCross {
		ConversionContext context = editContext();
		ConversionContext.Conversation conversation = conversation(context);
		String binding = dataEnter.getBinding();
		// an empty value reads as null (UtilImpl.processStringValue), whatever getValue's annotation says
		String text = Optional.ofNullable(dataEnter.getValue()).map(value -> value.replace("\r\n", "\n")).orElse(null);
		Inline row = inlineFor(context, binding);
		ViewWidgets view = widgets(context);
		Kind kind = (row == null) ? view.fields.get(binding) : Objects.requireNonNull(view.grids.get(row.grid())).columns.get(binding);
		if ((row == null) && (kind == Kind.LOOKUP)) {
			enterLookup(context, conversation, binding, text);
			return;
		}
		if ((row == null) && (kind == Kind.MEMBERSHIP)) {
			throw new CannotCross("a membership's members are bizIds that only a run's observation offers");
		}
		Object json = jsonValue(dataEnter, context, row, kind, binding, text);
		Map<String, Object> arguments = conversationArguments(conversation);
		if (row == null) {
			arguments.put(AgentToolNames.BINDING_KEY, binding);
			arguments.put(AgentToolNames.VALUE_KEY, json);
		}
		else {
			arguments.put(AgentToolNames.VALUES_KEY, List.of(cell(context, row, kind, binding, json, text)));
		}
		call(context, conversation, AgentToolNames.SET, arguments, Map.of());
		ConversionContext.AddedRow entered = context.getEnteredRow();
		if ((row == null) && (entered != null)) {
			// the zoomed row's grid shows the record's fields as its cells
			entered.texts().put(binding, shownText(context, null, binding, kind, json, text));
		}
		conversation.saved(null);
	}

	/**
	 * Converts a {@code dataEnter} into a lookup: a {@code find} with the text and a {@code set} of the record it
	 * answers, or a {@code set} of nothing for no text.
	 *
	 * @param context the context; never {@code null}
	 * @param conversation the conversation; never {@code null}
	 * @param binding the lookup's binding; never {@code null}
	 * @param text the text typed, or {@code null} for none
	 * @throws CannotCross if the text uses a captured variable, or one a step that cannot cross kept
	 */
	private void enterLookup(@Nonnull ConversionContext context,
								@Nonnull ConversionContext.Conversation conversation,
								@Nonnull String binding,
								@Nullable String text) throws CannotCross {
		if ((text == null) || text.isEmpty()) {
			set(context, conversation, binding, null);
		}
		else {
			textTokens(text);
			find(context, conversation, binding, text, text);
		}
		conversation.saved(null);
	}

	/**
	 * Returns a {@code set}'s value of an inline row's cell, and records the text the cell shows when the task added
	 * the row.
	 *
	 * @param context the context; never {@code null}
	 * @param row the inline row; never {@code null}
	 * @param kind the cell's widget kind, or {@code null}
	 * @param binding the cell's binding; never {@code null}
	 * @param json the value; may be {@code null} or an {@link Answer}
	 * @param text the text typed, or {@code null} for none
	 * @return the cell's value, as {@code set} takes it; never {@code null}
	 * @throws CannotCross if the row comes from a step that cannot cross
	 */
	private @Nonnull Map<String, Object> cell(@Nonnull ConversionContext context,
												@Nonnull Inline row,
												@Nullable Kind kind,
												@Nonnull String binding,
												@Nullable Object json,
												@Nullable String text) throws CannotCross {
		Map<String, Object> result = new LinkedHashMap<>();
		result.put(AgentToolNames.BINDING_KEY, binding);
		result.put(AgentToolNames.VALUE_KEY, json);
		String grid = row.grid();
		result.put(AgentToolNames.GRID_KEY, grid);
		result.put(AgentToolNames.ROW_KEY, use(row.row(), "the inline row"));
		ConversionContext.AddedRow added = row.added();
		if (added != null) {
			added.texts().put(binding, shownText(context, grid, binding, kind, json, text));
		}
		return result;
	}

	/**
	 * Returns the text a grid's cell shows after a value is set in it, for finding its row by text later.
	 *
	 * @param context the context; never {@code null}
	 * @param grid the grid's binding, or {@code null} for a field of the context's own record
	 * @param binding the cell's binding; never {@code null}
	 * @param kind the cell's widget kind, or {@code null}
	 * @param json the value set; may be {@code null} or an {@link Answer}
	 * @param text the text the script typed, or {@code null} for none
	 * @return the text; never {@code null}
	 * @throws CannotCross if the grid is not a collection
	 */
	private @Nonnull String shownText(@Nonnull ConversionContext context,
										@Nullable String grid,
										@Nonnull String binding,
										@Nullable Kind kind,
										@Nullable Object json,
										@Nullable String text) throws CannotCross {
		if ((json == null) || (json instanceof Answer)) {
			return (text == null) ? "" : text;
		}
		Attribute attribute = attribute(context, grid, binding);
		if ((attribute == null) || (kind == Kind.COMBO) || (kind == Kind.RADIO)) {
			return (text == null) ? json.toString() : text;
		}
		return DisplayText.toDisplay(customer, attribute, binding, json);
	}

	/**
	 * Types a {@code dataEnter}'s value as the executor's {@code jsonValue} does.
	 *
	 * @param dataEnter the step; never {@code null}
	 * @param context the context; never {@code null}
	 * @param row the inline row, or {@code null}
	 * @param kind the widget kind of the field or cell, or {@code null} for a plain one
	 * @param binding the binding; never {@code null}
	 * @param text the text, or {@code null} for none
	 * @return the value, which may be an {@link Answer} for a captured value; may be {@code null}
	 * @throws CannotCross if the value cannot be typed without running
	 */
	private @Nullable Object jsonValue(@Nonnull DataEnter dataEnter,
										@Nonnull ConversionContext context,
										@Nullable Inline row,
										@Nullable Kind kind,
										@Nonnull String binding,
										@Nullable String text) throws CannotCross {
		String grid = (row == null) ? null : row.grid();
		Match match = dataEnter.getEffectiveMatch();
		if (((kind == Kind.COMBO) || (kind == Kind.RADIO)) && (text != null)) {
			textTokens(text);
			if (match == Match.index) {
				return indexedOption(context, row, kind == Kind.COMBO, binding, text);
			}
			if (hasTokens(text)) {
				throw new CannotCross("an option chosen by a text with a token is known only to a run");
			}
			return option(options(context, grid, binding), binding, text, match);
		}
		if ((match != Match.index) && (text != null)) {
			throw new CannotCross((row == null) ?
									"match=\"" + match + "\" needs a combo or radio, and [" + binding + "] is neither" :
									"dataEnter by " + match + " in a grid cell, which the engine's columns give no options for");
		}
		if (kind == Kind.LOOKUP) {
			throw new CannotCross("dataEnter into a lookup description in a grid cell, which the engine does not support");
		}
		return typedValue(context, grid, binding, text);
	}

	/**
	 * Types a value into a field or cell that has no options, through {@code DisplayText} as the executor types it; a
	 * whole captured value of a plain field is the capture's answer.
	 *
	 * @param context the context; never {@code null}
	 * @param grid the inline grid's binding, or {@code null} for the record's own field
	 * @param binding the binding; never {@code null}
	 * @param text the text, or {@code null} for none
	 * @return the value, which may be an {@link Answer} for a captured value; may be {@code null}
	 * @throws CannotCross if the value cannot be typed without running
	 */
	private @Nullable Object typedValue(@Nonnull ConversionContext context,
										@Nullable String grid,
										@Nonnull String binding,
										@Nullable String text) throws CannotCross {
		Attribute attribute = attribute(context, grid, binding);
		if (attribute == null) {
			throw new CannotCross("[" + binding + "] is not an attribute that takes data entry");
		}
		AttributeType type = attribute.getAttributeType();
		// a new line typed into a single line field would press the form's default button: a space instead
		String typed = ((text == null) || (type == AttributeType.memo) || (type == AttributeType.markup)) ? text : text.replace('\n', ' ');
		Capture capture = tokens(typed, true);
		if (capture != null) {
			if ((! capture.plain()) || (! isPlain(attribute))) {
				throw new CannotCross("a captured value typed through a converter is known only to a run");
			}
			return capture.answer();
		}
		if ((typed != null) && hasTokens(typed)) {
			if (! isPlain(attribute)) {
				throw new CannotCross("a value with a token typed through [" + binding + "]'s converter or type is known only to a run");
			}
			return typed;
		}
		return displayTyped(attribute, binding, typed);
	}

	/**
	 * Types display text through {@code DisplayText} as the executor types it, and says when the value is stored
	 * differently from how it was typed.
	 *
	 * @param attribute the attribute; never {@code null}
	 * @param binding the binding; never {@code null}
	 * @param typed the text, with no token, or {@code null} for none
	 * @return the value, after a JSON round trip; may be {@code null}
	 * @throws CannotCross if the text cannot be typed into the attribute
	 */
	private @Nullable Object displayTyped(@Nonnull Attribute attribute, @Nonnull String binding, @Nullable String typed) throws CannotCross {
		Object result;
		try {
			result = json(DisplayText.toJson(customer, attribute, binding, typed));
		}
		catch (UnsupportedOperationException | IllegalArgumentException | MetaDataException e) {
			throw new CannotCross("'" + typed + "' cannot be typed into [" + binding + "]: " + e.getMessage());
		}
		if ((typed != null) && (result != null)) {
			String shown = DisplayText.toDisplay(customer, attribute, binding, result);
			if (! shown.equals(typed)) {
				note("typed '" + typed + "' is stored as shown, '" + shown + "', as a browser stores it");
			}
		}
		return result;
	}

	/**
	 * Makes a JSON round trip of a typed value, as the executor makes of its arguments, so that a decimal is the number
	 * the tools take and read back.
	 *
	 * @param value the value; may be {@code null}
	 * @return the value read back; {@code null} for {@code null}
	 */
	private static @Nullable Object json(@Nullable Object value) {
		if (value == null) {
			return null;
		}
		try {
			Map<String, Object> read = JSON.unmarshall(JSON.marshall(Map.of(AgentToolNames.VALUE_KEY, value)), Map.class);
			return Objects.requireNonNull(read).get(AgentToolNames.VALUE_KEY);
		}
		catch (Exception e) {
			throw new IllegalStateException("Could not make a JSON round trip of a " + value.getClass().getSimpleName(), e);
		}
	}

	/**
	 * Indicates whether an attribute takes text as it is: a text attribute with no converter.
	 *
	 * @param attribute the attribute, or {@code null} for an implicit one, which is text
	 * @return {@code true} if a value typed into it is its own text
	 */
	private boolean isPlain(@Nullable Attribute attribute) {
		if (attribute == null) {
			return true;
		}
		AttributeType type = attribute.getAttributeType();
		boolean text = (type == AttributeType.text) || (type == AttributeType.memo) || (type == AttributeType.id);
		return text && (! ((attribute instanceof ConvertibleField field) && (field.getConverterForCustomer(customer) != null)));
	}

	/**
	 * Returns a combo's or radio's options, as the engine gives them, from its constant domain.
	 *
	 * @param context the context; never {@code null}
	 * @param grid the inline grid's binding, or {@code null} for the record's own field
	 * @param binding the binding; never {@code null}
	 * @return each option's code and description; never {@code null}
	 * @throws CannotCross if the domain is not constant, so its options are known only to a run
	 */
	private @Nonnull List<Map<String, Object>> options(@Nonnull ConversionContext context, @Nullable String grid, @Nonnull String binding) throws CannotCross {
		Module module = moduleOf(context);
		Document document = documentOf(context);
		if (grid != null) {
			document = related(context, grid);
			module = customer.getModule(document.getOwningModuleName());
		}
		TargetMetaData target = BindUtil.getMetaDataForBinding(customer, module, document, binding);
		Attribute attribute = target.getAttribute();
		DomainType domainType = (attribute == null) ? null : attribute.getDomainType();
		if ((attribute == null) || (domainType != DomainType.constant)) {
			throw new CannotCross("[" + binding + "]'s options come from a " + ((domainType == null) ? "missing" : domainType.toString()) +
									" domain, known only to a run");
		}
		DocumentImpl owner = (DocumentImpl) Objects.requireNonNull(target.getDocument());
		List<Map<String, Object>> result = new ArrayList<>();
		for (DomainValue value : owner.getDomainValues((CustomerImpl) customer, DomainType.constant, attribute, null, true)) {
			Map<String, Object> option = new LinkedHashMap<>();
			option.put(AgentToolNames.CODE_KEY, value.getCode());
			option.put(AgentToolNames.DESCRIPTION_KEY, OWASP.messageText(value.getLocalisedDescription()));
			result.add(option);
		}
		return result;
	}

	/**
	 * Chooses an option by its code or description, as the executor's {@code option}.
	 *
	 * @param options the options; never {@code null}
	 * @param binding the binding; never {@code null}
	 * @param value the code or description; never {@code null}
	 * @param match how the value names the option; never {@code null}
	 * @return the option's code; never {@code null}
	 * @throws CannotCross unless exactly one option matches
	 */
	private static @Nonnull String option(@Nonnull List<Map<String, Object>> options,
											@Nonnull String binding,
											@Nonnull String value,
											@Nonnull Match match) throws CannotCross {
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
			throw new CannotCross(String.format("[%s] has %s option with the %s '%s'", binding, (matches == 0) ? "no" : "more than one", match, value));
		}
		return Objects.requireNonNull(result);
	}

	/**
	 * Chooses an option by its position, as the executor's {@code indexedOption}: a combo's first position is empty.
	 *
	 * @param context the context; never {@code null}
	 * @param row the inline row, or {@code null}
	 * @param combo whether the widget is a combo
	 * @param binding the binding; never {@code null}
	 * @param text the position; never {@code null}
	 * @return the option's code, or {@code null} for a combo's empty first position
	 * @throws CannotCross if the position does not name an option the converter knows
	 */
	private @Nullable String indexedOption(@Nonnull ConversionContext context,
											@Nullable Inline row,
											boolean combo,
											@Nonnull String binding,
											@Nonnull String text) throws CannotCross {
		int index;
		try {
			index = Integer.parseInt(text);
		}
		catch (@SuppressWarnings("unused") NumberFormatException e) {
			throw new CannotCross(String.format("<dataEnter/> with binding [%s] needs a zero-based index for a combo or radio, not '%s'", binding, text));
		}
		if (row != null) {
			throw new CannotCross("dataEnter of an option by position in a grid cell, which the engine does not support");
		}
		List<Map<String, Object>> options = options(context, null, binding);
		int position = combo ? index - 1 : index;
		if ((position < -1) || (position >= options.size()) || ((position == -1) && (! combo))) {
			throw new CannotCross(String.format("[%s] has no option at %d: it has %d", binding, Integer.valueOf(index), Integer.valueOf(options.size())));
		}
		return (position == -1) ? null : (String) options.get(position).get(AgentToolNames.CODE_KEY);
	}

	/**
	 * Adds a {@code set} of a lookup, or of a field, to a value.
	 *
	 * @param context the context; never {@code null}
	 * @param conversation the conversation; never {@code null}
	 * @param binding the binding; never {@code null}
	 * @param value the value, or an {@link Answer}; may be {@code null}
	 */
	private void set(@Nonnull ConversionContext context,
						@Nonnull ConversionContext.Conversation conversation,
						@Nonnull String binding,
						@Nullable Object value) {
		set(context, conversation, binding, value, Map.of());
	}

	/**
	 * Adds a {@code set} of a lookup, or of a field, to a value, with the text that chose it.
	 *
	 * @param context the context; never {@code null}
	 * @param conversation the conversation; never {@code null}
	 * @param binding the binding; never {@code null}
	 * @param value the value, or an {@link Answer}; may be {@code null}
	 * @param shown the text that chose the value, by binding; never {@code null}
	 */
	private void set(@Nonnull ConversionContext context,
						@Nonnull ConversionContext.Conversation conversation,
						@Nonnull String binding,
						@Nullable Object value,
						@Nonnull Map<String, String> shown) {
		Map<String, Object> arguments = conversationArguments(conversation);
		arguments.put(AgentToolNames.BINDING_KEY, binding);
		arguments.put(AgentToolNames.VALUE_KEY, value);
		call(context, conversation, AgentToolNames.SET, arguments, shown);
	}

	/**
	 * Adds a lookup's {@code find} by a search text and a {@code set} of the record it answers, as the executor's
	 * {@code searchLookup}.
	 *
	 * @param context the context; never {@code null}
	 * @param conversation the conversation; never {@code null}
	 * @param binding the lookup's binding; never {@code null}
	 * @param search the search text; never {@code null}
	 * @param chose the text that chose the record: the pick, or the search; never {@code null}
	 */
	private void find(@Nonnull ConversionContext context,
						@Nonnull ConversionContext.Conversation conversation,
						@Nonnull String binding,
						@Nonnull String search,
						@Nonnull String chose) {
		Map<String, Object> arguments = conversationArguments(conversation);
		arguments.put(AgentToolNames.BINDING_KEY, binding);
		arguments.put(AgentToolNames.TEXT_KEY, search);
		arguments.put(AgentToolNames.LIMIT_KEY, Integer.valueOf(AgentToolNames.MAX_FIND_LIMIT));
		arguments.put(AgentToolNames.START_KEY, Integer.valueOf(0));
		Answer found = call(context, conversation, AgentToolNames.FIND, arguments, Map.of(binding, chose));
		set(context, conversation, binding, found, Map.of(binding, chose));
		note("record found by '" + chose + "' in the lookup's search");
	}

	/**
	 * Cannot cross: a fixture's generated values are not a task's.
	 *
	 * @param testDataEnter the step; never {@code null}
	 */
	@Override
	public void executeTestDataEnter(@Nonnull TestDataEnter testDataEnter) {
		throw cannot("testDataEnter types a fixture's generated values, which are not a task's");
	}

	/**
	 * Converts to an {@code attach} of the classpath file, named by its size and SHA-256, never its bytes. An upload
	 * with no binding (an action's upload) cannot cross.
	 *
	 * @param upload the step; never {@code null}
	 */
	@Override
	public void executeUpload(@Nonnull Upload upload) {
		try {
			String binding = upload.getBinding();
			if (binding == null) {
				throw new CannotCross("an upload to an action's upload, which the engine does not support");
			}
			ConversionContext context = editContext();
			ConversionContext.Conversation conversation = conversation(context);
			String resource = upload.getFile();
			String fileName = resource.substring(resource.lastIndexOf('/') + 1);
			MimeType mimeType = MimeType.fromFileName(fileName);
			byte[] bytes = classpathFile(resource);
			Map<String, Object> arguments = conversationArguments(conversation);
			arguments.put(AgentToolNames.BINDING_KEY, binding);
			arguments.put(AgentContent.FILE_NAME_KEY, fileName);
			arguments.put(AgentContent.CONTENT_TYPE_KEY, (mimeType == null) ? UNKNOWN_MEDIA_TYPE : mimeType.toString());
			arguments.put(AgentContent.SIZE_KEY, Long.valueOf(bytes.length));
			arguments.put(SHA256_KEY, sha256(bytes));
			call(context, conversation, AgentToolNames.ATTACH, arguments, Map.of());
			conversation.saved(null);
			note("the file " + resource + " is an example of a content input");
		}
		catch (CannotCross e) {
			throw new CannotCrossUnchecked(e);
		}
	}

	/**
	 * Reads a classpath file, as the executor's {@code classpathFile}.
	 *
	 * @param resource the file's classpath name; never {@code null}
	 * @return its bytes; never {@code null}
	 * @throws CannotCross if it is not on the classpath or cannot be read
	 */
	private static @Nonnull byte[] classpathFile(@Nonnull String resource) throws CannotCross {
		try (InputStream in = Thread.currentThread().getContextClassLoader().getResourceAsStream(resource)) {
			if (in == null) {
				throw new CannotCross("<upload/> file " + resource + " is not on the classpath");
			}
			return in.readAllBytes();
		}
		catch (IOException e) {
			throw new CannotCross("<upload/> file " + resource + " cannot be read: " + e.getMessage());
		}
	}

	/**
	 * Returns the SHA-256 of bytes, as lower-case hexadecimal.
	 *
	 * @param bytes the bytes; never {@code null}
	 * @return the digest; never {@code null}
	 */
	static @Nonnull String sha256(@Nonnull byte[] bytes) {
		try {
			return HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(bytes));
		}
		catch (NoSuchAlgorithmException e) {
			throw new IllegalStateException("Every Java platform has SHA-256", e);
		}
	}

	// Captures

	/**
	 * Converts a {@code captureValue} with no pattern, of a field that shows its own value, to a {@code get}, whose
	 * answer a later whole {@code {var:x}} becomes. Any other capture cannot cross, and neither can a later use of its
	 * variable.
	 *
	 * @param capture the step; never {@code null}
	 */
	@Override
	public void executeCaptureValue(@Nonnull CaptureValue capture) {
		String variable = capture.getVariable();
		captures.remove(variable);
		try {
			if (capture.getPattern() != null) {
				throw new CannotCross("a capture with a pattern keeps part of what a run shows");
			}
			ConversionContext context = editContext();
			ConversionContext.Conversation conversation = conversation(context);
			String binding = capture.getBinding();
			if (inlineFor(context, binding) != null) {
				throw new CannotCross("a capture of an inline row's cell, which no statement reads");
			}
			Kind kind = widgets(context).fields.get(binding);
			if (kind != null) {
				throw new CannotCross("a capture of what a " + kind.words + " shows, not of its value");
			}
			Map<String, Object> arguments = conversationArguments(conversation);
			arguments.put(AgentToolNames.BINDING_KEY, binding);
			Answer answer = call(context, conversation, AgentToolNames.GET, arguments, Map.of());
			String place = current().place();
			captures.put(variable, new Capture(answer, isPlain(attribute(context, null, binding)), place));
			uncaptured.remove(variable);
		}
		catch (CannotCross e) {
			uncaptured.put(variable, current().place() + WHICH_CANNOT_CROSS);
			throw new CannotCrossUnchecked(e);
		}
	}

	/**
	 * Cannot cross: no statement reads a grid's cell.
	 *
	 * @param capture the step; never {@code null}
	 */
	@Override
	public void executeCaptureCell(@Nonnull CaptureCell capture) {
		throw cannotCapture(capture, "no statement reads a grid's cell");
	}

	/**
	 * Cannot cross: no statement reads a view's title.
	 *
	 * @param capture the step; never {@code null}
	 */
	@Override
	public void executeCaptureTitle(@Nonnull CaptureTitle capture) {
		throw cannotCapture(capture, "no statement reads a view's title");
	}

	/**
	 * Forgets a capture that cannot cross, so that its variable cannot be used, and returns the failure of the step.
	 *
	 * @param capture the step; never {@code null}
	 * @param reason why; never {@code null}
	 * @return the failure, for the step to throw; never {@code null}
	 */
	private @Nonnull CannotCrossUnchecked cannotCapture(@Nonnull CaptureStep capture, @Nonnull String reason) {
		String variable = capture.getVariable();
		captures.remove(variable);
		uncaptured.put(variable, current().place() + WHICH_CANNOT_CROSS);
		return cannot(reason);
	}

	// Actions

	/**
	 * Converts to an {@code action} of the action's class, confirmed; a declined confirmation cannot cross.
	 *
	 * @param action the step; never {@code null}
	 */
	@Override
	public void executeAction(@Nonnull Action action) {
		try {
			ConversionContext context = editContext();
			ConversionContext.Conversation conversation = conversation(context);
			declined(action.getConfirm());
			String actionName = action.getActionName();
			org.skyve.metadata.view.Action viewAction = editView(context).getAction(actionName);
			String resource = (viewAction == null) ? null : viewAction.getResourceName();
			Map<String, Object> arguments = conversationArguments(conversation);
			arguments.put(AgentToolNames.NAME_KEY, (resource == null) ? actionName : resource);
			arguments.put(AgentToolNames.CONFIRMED_KEY, Boolean.TRUE);
			call(context, conversation, AgentToolNames.ACTION, arguments, Map.of());
			conversation.saved(null);
		}
		catch (CannotCross e) {
			throw new CannotCrossUnchecked(e);
		}
	}

	/**
	 * Refuses a step whose confirmation the script declines.
	 *
	 * @param confirm the step's {@code confirm}, or {@code null}
	 * @throws CannotCross if the step declines its confirmation
	 */
	private static void declined(@Nullable Boolean confirm) throws CannotCross {
		if (Boolean.FALSE.equals(confirm)) {
			throw new CannotCross("confirm=\"false\": a task has a confirm policy, not a declined click");
		}
	}

	/**
	 * Converts to a {@code save}, confirmed.
	 *
	 * @param save the step; never {@code null}
	 */
	@Override
	public void executeSave(@Nonnull Save save) {
		try {
			ConversionContext context = editContext();
			ConversionContext.Conversation conversation = conversation(context);
			declined(save.getConfirm());
			Map<String, Object> arguments = conversationArguments(conversation);
			arguments.put(AgentToolNames.CONFIRMED_KEY, Boolean.TRUE);
			call(context, conversation, AgentToolNames.SAVE, arguments, Map.of());
			context.created();
			conversation.saved(current().place());
		}
		catch (CannotCross e) {
			throw new CannotCrossUnchecked(e);
		}
	}

	/**
	 * Converts to an {@code ok}, confirmed; the converter leaves the frame as the executor does.
	 *
	 * @param ok the step; never {@code null}
	 */
	@Override
	public void executeOk(@Nonnull Ok ok) {
		closing(ok.getConfirm(), AgentToolNames.OK, true);
	}

	/**
	 * Converts to a {@code cancel}; the converter leaves the frame as the executor does.
	 *
	 * @param cancel the step; never {@code null}
	 */
	@Override
	public void executeCancel(@Nonnull Cancel cancel) {
		closing(null, AgentToolNames.CANCEL, false);
	}

	/**
	 * Converts to a {@code delete}, confirmed; the converter leaves the frame as the executor does.
	 *
	 * @param delete the step; never {@code null}
	 */
	@Override
	public void executeDelete(@Nonnull Delete delete) {
		closing(delete.getConfirm(), AgentToolNames.DELETE, true);
	}

	/**
	 * Converts a step that leaves its frame: back to the frame below in a zoom, else out of the conversation.
	 *
	 * @param confirm the step's {@code confirm}, or {@code null}
	 * @param tool the tool; never {@code null}
	 * @param confirmed whether the call carries {@code confirmed}
	 */
	private void closing(@Nullable Boolean confirm, @Nonnull String tool, boolean confirmed) {
		try {
			ConversionContext context = editContext();
			ConversionContext.Conversation conversation = conversation(context);
			declined(confirm);
			Map<String, Object> arguments = conversationArguments(conversation);
			if (confirmed) {
				arguments.put(AgentToolNames.CONFIRMED_KEY, Boolean.TRUE);
			}
			call(context, conversation, tool, arguments, Map.of());
			if (context.getDepth() > 0) {
				pop();
				conversation.saved(null);
				return;
			}
			ConversionContext top = peek();
			while ((top != null) && (top.getConversation() == conversation)) {
				pop();
				top = peek();
			}
		}
		catch (CannotCross e) {
			throw new CannotCrossUnchecked(e);
		}
	}

	/**
	 * Converts to a {@code zoomOut}; the converter pops the frame.
	 *
	 * @param zoomOut the step; never {@code null}
	 */
	@Override
	public void executeZoomOut(@Nonnull ZoomOut zoomOut) {
		try {
			ConversionContext context = editContext();
			ConversionContext.Conversation conversation = conversation(context);
			declined(zoomOut.getConfirm());
			call(context, conversation, AgentToolNames.ZOOM_OUT, conversationArguments(conversation), Map.of());
			pop();
			conversation.saved(null);
		}
		catch (CannotCross e) {
			throw new CannotCrossUnchecked(e);
		}
	}

	/**
	 * Converts to a {@code remove} of the zoomed row; the converter pops the frame and forgets the row.
	 *
	 * @param remove the step; never {@code null}
	 */
	@Override
	public void executeRemove(@Nonnull Remove remove) {
		try {
			ConversionContext context = editContext();
			ConversionContext.Conversation conversation = conversation(context);
			declined(remove.getConfirm());
			call(context, conversation, AgentToolNames.REMOVE, conversationArguments(conversation), Map.of());
			pop();
			ConversionContext.AddedRow entered = context.getEnteredRow();
			ConversionContext below = peek();
			if ((entered != null) && (below != null)) {
				below.removeRow(entered);
			}
			conversation.saved(null);
		}
		catch (CannotCross e) {
			throw new CannotCrossUnchecked(e);
		}
	}

	/**
	 * Converts to a {@code zoomIn} of an association; the converter pushes the frame.
	 *
	 * @param zoom the step; never {@code null}
	 */
	@Override
	public void executeZoomIn(@Nonnull ZoomIn zoom) {
		try {
			ConversionContext context = editContext();
			ConversionContext.Conversation conversation = conversation(context);
			String binding = zoom.getBinding();
			Document related = related(context, binding);
			Map<String, Object> arguments = conversationArguments(conversation);
			arguments.put(AgentToolNames.BINDING_KEY, binding);
			call(context, conversation, AgentToolNames.ZOOM_IN, arguments, Map.of());
			pushFrame(conversation, related.getOwningModuleName(), related.getName(), context.getDepth() + 1, true, false);
		}
		catch (CannotCross e) {
			throw new CannotCrossUnchecked(e);
		}
	}

	// Data grids

	/**
	 * Converts to an {@code add}: an inline grid's new row, which the steps after it address, or a zoom into the new
	 * row's frame.
	 *
	 * @param nu the step; never {@code null}
	 */
	@Override
	public void executeDataGridNew(@Nonnull DataGridNew nu) {
		try {
			ConversionContext context = editContext();
			ConversionContext.Conversation conversation = conversation(context);
			String binding = nu.getBinding();
			Grid grid = grid(context, binding);
			Document related = related(context, binding);
			Map<String, Object> arguments = conversationArguments(conversation);
			arguments.put(AgentToolNames.BINDING_KEY, binding);
			Answer answer = call(context, conversation, AgentToolNames.ADD, arguments, Map.of());
			ConversionContext.AddedRow row = new ConversionContext.AddedRow(answer, new LinkedHashMap<>());
			context.rows(binding).add(row);
			conversation.saved(null);
			if (grid.inline) {
				inline = new Inline(context, binding, answer, row);
				return;
			}
			ConversionContext frame = pushFrame(conversation, related.getOwningModuleName(), related.getName(), context.getDepth() + 1, false, true);
			frame.setEnteredRow(row);
		}
		catch (CannotCross e) {
			throw new CannotCrossUnchecked(e);
		}
	}

	/**
	 * Returns a data grid or repeater of a context's view.
	 *
	 * @param context the context; never {@code null}
	 * @param binding the grid's binding; never {@code null}
	 * @return the grid; never {@code null}
	 * @throws CannotCross if the view has none with the binding
	 */
	private @Nonnull Grid grid(@Nonnull ConversionContext context, @Nonnull String binding) throws CannotCross {
		Grid result = widgets(context).grids.get(binding);
		if (result == null) {
			throw new CannotCross("the view has no data grid or repeater [" + binding + "]");
		}
		return result;
	}

	/**
	 * A row a grid row step names: the answer that stands for its bizId, the row the converter added if it did, and
	 * the text that chose it.
	 *
	 * @param answer the answer; never {@code null}
	 * @param added the added row, or {@code null}
	 * @param text the text that chose it, or {@code null} for a row the converter added named by position
	 */
	private record Row(@Nonnull Answer answer, @Nullable ConversionContext.AddedRow added, @Nullable String text) {}

	/**
	 * Finds the row a data grid row step names: one the converter's calls added to a record they made (by position or
	 * text), else one the grid's {@code rows} answer (by text), as a run reads the record's rows; a row by position in a
	 * record the converter did not make cannot cross.
	 *
	 * @param context the context; never {@code null}
	 * @param conversation the conversation; never {@code null}
	 * @param binding the grid's binding; never {@code null}
	 * @param step the step; never {@code null}
	 * @return the row; never {@code null}
	 * @throws CannotCross if the row is known only to a run
	 */
	private @Nonnull Row gridRow(@Nonnull ConversionContext context,
									@Nonnull ConversionContext.Conversation conversation,
									@Nonnull String binding,
									@Nonnull GridRowStep step) throws CannotCross {
		Integer position = step.getRow();
		String containing = step.getRowContaining();
		textTokens(containing);
		if (context.isMade()) {
			List<ConversionContext.AddedRow> added = context.rows(binding);
			if (position != null) {
				int index = position.intValue();
				if ((index < 0) || (index >= added.size())) {
					throw new CannotCross("[" + binding + "] has " + added.size() + " rows the task added, and no row " + index);
				}
				ConversionContext.AddedRow row = added.get(index);
				return new Row(use(row.answer(), "row " + index), row, null);
			}
			String text = Objects.requireNonNull(containing, "A grid row step with neither row nor rowContaining");
			for (ConversionContext.AddedRow row : added) {
				if (row.contains(text)) {
					note("row found by text '" + text + "' among the rows the task added");
					return new Row(use(row.answer(), "the row containing '" + text + "'"), row, text);
				}
			}
			throw new CannotCross("no row the task added to [" + binding + "] shows '" + text + "'");
		}
		if (position != null) {
			throw new CannotCross("row " + position + " of [" + binding + "] in a record the task did not make: a row by position is known only to a run");
		}
		String text = Objects.requireNonNull(containing, "A grid row step with neither row nor rowContaining");
		Map<String, Object> arguments = conversationArguments(conversation);
		arguments.put(AgentToolNames.BINDING_KEY, binding);
		arguments.put(AgentToolNames.LIMIT_KEY, Integer.valueOf(AgentToolNames.MAX_ROWS_LIMIT));
		arguments.put(AgentToolNames.OFFSET_KEY, Integer.valueOf(0));
		Answer answer = call(context, conversation, AgentToolNames.ROWS, arguments, Map.of(binding, text));
		note(String.format(FOUND_BY_TEXT, text));
		return new Row(answer, null, text);
	}

	/**
	 * Converts to a {@code zoomIn} of the row; the converter pushes the row's frame.
	 *
	 * @param zoom the step; never {@code null}
	 */
	@Override
	public void executeDataGridZoom(@Nonnull DataGridZoom zoom) {
		try {
			zoomIntoRow(zoom, zoom.getBinding());
		}
		catch (CannotCross e) {
			throw new CannotCrossUnchecked(e);
		}
	}

	/**
	 * Converts an inline grid's row edit to nothing but the row the steps after it address (a row found by text is read
	 * with {@code rows}); any other grid's to a {@code zoomIn} of the row.
	 *
	 * @param edit the step; never {@code null}
	 */
	@Override
	public void executeDataGridEdit(@Nonnull DataGridEdit edit) {
		try {
			ConversionContext context = editContext();
			ConversionContext.Conversation conversation = conversation(context);
			String binding = edit.getBinding();
			if (grid(context, binding).inline) {
				Row row = gridRow(context, conversation, binding, edit);
				inline = new Inline(context, binding, row.answer(), row.added());
				if (current().ids.isEmpty()) {
					nothing("an inline row's edit: the cells' sets that follow name the row");
				}
				return;
			}
			zoomIntoRow(edit, binding);
		}
		catch (CannotCross e) {
			throw new CannotCrossUnchecked(e);
		}
	}

	/**
	 * Adds a {@code zoomIn} of a grid's row and pushes its frame.
	 *
	 * @param step the step; never {@code null}
	 * @param binding the grid's binding; never {@code null}
	 * @throws CannotCross if the row is known only to a run
	 */
	private void zoomIntoRow(@Nonnull GridRowStep step, @Nonnull String binding) throws CannotCross {
		ConversionContext context = editContext();
		ConversionContext.Conversation conversation = conversation(context);
		grid(context, binding);
		Document related = related(context, binding);
		Row row = gridRow(context, conversation, binding, step);
		Map<String, Object> arguments = conversationArguments(conversation);
		arguments.put(AgentToolNames.BINDING_KEY, binding);
		arguments.put(AgentToolNames.ROW_KEY, row.answer());
		call(context, conversation, AgentToolNames.ZOOM_IN, arguments, shown(binding, row));
		ConversionContext.AddedRow added = row.added();
		ConversionContext frame = pushFrame(conversation, related.getOwningModuleName(), related.getName(), context.getDepth() + 1, added == null, added != null);
		frame.setEnteredRow(added);
	}

	/**
	 * Returns the text that chose a row, by the grid's binding.
	 *
	 * @param binding the grid's binding; never {@code null}
	 * @param row the row; never {@code null}
	 * @return the text, or no entry for a row named by position; never {@code null}
	 */
	private static @Nonnull Map<String, String> shown(@Nonnull String binding, @Nonnull Row row) {
		String text = row.text();
		return (text == null) ? Map.of() : Map.of(binding, text);
	}

	/**
	 * Converts to a {@code remove} of the row; the converter forgets the row.
	 *
	 * @param remove the step; never {@code null}
	 */
	@Override
	public void executeDataGridRemove(@Nonnull DataGridRemove remove) {
		rowOperation(remove, remove.getBinding(), AgentToolNames.REMOVE);
	}

	/**
	 * Converts to a {@code select} of the row.
	 *
	 * @param select the step; never {@code null}
	 */
	@Override
	public void executeDataGridSelect(@Nonnull DataGridSelect select) {
		rowOperation(select, select.getBinding(), AgentToolNames.SELECT);
	}

	/**
	 * Adds a call on a grid's row, as the executor's {@code rowOperation}.
	 *
	 * @param step the step; never {@code null}
	 * @param binding the grid's binding; never {@code null}
	 * @param tool the tool; never {@code null}
	 */
	private void rowOperation(@Nonnull GridRowStep step, @Nonnull String binding, @Nonnull String tool) {
		try {
			ConversionContext context = editContext();
			ConversionContext.Conversation conversation = conversation(context);
			grid(context, binding);
			Row row = gridRow(context, conversation, binding, step);
			Map<String, Object> arguments = conversationArguments(conversation);
			arguments.put(AgentToolNames.BINDING_KEY, binding);
			arguments.put(AgentToolNames.ROW_KEY, row.answer());
			call(context, conversation, tool, arguments, shown(binding, row));
			ConversionContext.AddedRow added = row.added();
			if (AgentToolNames.REMOVE.equals(tool) && (added != null)) {
				context.removeRow(added);
			}
			conversation.saved(null);
		}
		catch (CannotCross e) {
			throw new CannotCrossUnchecked(e);
		}
	}

	/**
	 * Cannot cross: no tool moves a row.
	 *
	 * @param move the step; never {@code null}
	 */
	@Override
	public void executeDataGridMove(@Nonnull DataGridMove move) {
		throw cannot("no tool moves a grid's row");
	}

	/**
	 * Cannot cross: no tool follows a row's link.
	 *
	 * @param link the step; never {@code null}
	 */
	@Override
	public void executeDataGridLink(@Nonnull DataGridLink link) {
		throw cannot("no tool follows a grid row's link");
	}

	/**
	 * Cannot cross: no tool moves a membership's member.
	 *
	 * @param move the step; never {@code null}
	 */
	@Override
	public void executeListMembershipMove(@Nonnull ListMembershipMove move) {
		throw cannot("no tool moves a membership's member");
	}

	// List grids

	/**
	 * Converts a list view's New to an {@code open} of a new record of the list's driving document. A list grid's New
	 * on an edit view cannot cross: whether it continues the conversation is known only to a run.
	 *
	 * @param nu the step; never {@code null}
	 */
	@Override
	public void executeListGridNew(@Nonnull ListGridNew nu) {
		try {
			ConversionContext context = context(current().step);
			ConversionContext list = listContext(context, nu.getModuleName(), nu.getQueryName(), nu.getDocumentName(), nu.getModelName());
			String moduleName = Objects.requireNonNull(list.getModuleName());
			String documentName = Objects.requireNonNull(list.getDocumentName());
			if (context.getViewType() != ViewType.list) {
				pushOpaque(moduleName, documentName, "the record " + current().place() + " opened from a list grid on an edit view");
				throw new CannotCross("a list grid's New on an edit view: whether it continues the conversation is known only to a run");
			}
			open(moduleName, documentName, null);
		}
		catch (CannotCross e) {
			throw new CannotCrossUnchecked(e);
		}
	}

	/**
	 * Converts a list view's zoom into a row found by text to a {@code query} with the list's filter and sort, and an
	 * {@code open} of the record it answers. A row by position, a list whose filter cannot be typed, and a list grid on
	 * an edit view cannot cross.
	 *
	 * @param zoom the step; never {@code null}
	 */
	@Override
	public void executeListGridZoom(@Nonnull ListGridZoom zoom) {
		try {
			ConversionContext context = context(current().step);
			String moduleName = zoom.getModuleName();
			String queryName = zoom.getQueryName();
			String documentName = zoom.getDocumentName();
			String modelName = zoom.getModelName();
			ConversionContext list = listContext(context, moduleName, queryName, documentName, modelName);
			String listModule = Objects.requireNonNull(list.getModuleName());
			String listDocument = Objects.requireNonNull(list.getDocumentName());
			String opaque = "the record " + current().place() + " opened, which cannot cross";
			if (context.getViewType() != ViewType.list) {
				pushOpaque(listModule, listDocument, opaque);
				throw new CannotCross("a list grid's zoom on an edit view: whether it continues the conversation is known only to a run");
			}
			ConversionContext.ListState state = context.list(NavigateList.listGridIdentifier(context, moduleName, queryName, documentName, modelName));
			String text = zoom.getRowContaining();
			String refusal = zoomRefusal(state.why(), zoom.getRow(), text);
			if (refusal != null) {
				pushOpaque(listModule, listDocument, opaque);
				throw new CannotCross(refusal);
			}
			String row = Objects.requireNonNull(text, "A list row step with neither row nor rowContaining");
			Answer found = query(list, state, row);
			Map<String, Object> arguments = new LinkedHashMap<>();
			arguments.put(AgentToolNames.MODULE_KEY, listModule);
			arguments.put(AgentToolNames.DOCUMENT_KEY, listDocument);
			arguments.put(Bean.DOCUMENT_ID, found);
			ConversionContext.Conversation conversation = newConversation();
			call(conversation, listModule, listDocument, AgentToolNames.OPEN, arguments, Map.of(listName(list), row));
			pushFrame(conversation, listModule, listDocument, 0, true, false);
		}
		catch (CannotCross e) {
			throw new CannotCrossUnchecked(e);
		}
	}

	/**
	 * Says why a list view's zoom cannot cross: a filter that cannot be typed without running, a row by position, or a
	 * text that uses a captured variable.
	 *
	 * @param why why the list's filter cannot be typed, or {@code null}
	 * @param position the row's position, or {@code null}
	 * @param text the text that chooses the row, or {@code null}
	 * @return why, or {@code null} if the zoom crosses
	 */
	private @Nullable String zoomRefusal(@Nullable String why, @Nullable Integer position, @Nullable String text) {
		if (why != null) {
			return "the list's filter cannot be typed without running: " + why;
		}
		if (position != null) {
			return "row " + position + " of a list: a row by position is known only to a run";
		}
		try {
			textTokens(text);
			return null;
		}
		catch (CannotCross e) {
			return e.getMessage();
		}
	}

	/**
	 * Adds the {@code query} a list view's finder reads, with the list's filter and sort, as the executor's first page,
	 * and folds the list steps in effect into it.
	 *
	 * @param list the list's context; never {@code null}
	 * @param state the list's filter and sort; never {@code null}
	 * @param text the text that chooses the row; never {@code null}
	 * @return the query's answer; never {@code null}
	 */
	private @Nonnull Answer query(@Nonnull ConversionContext list, @Nonnull ConversionContext.ListState state, @Nonnull String text) {
		Map<String, Object> arguments = queryArguments(Objects.requireNonNull(list.getList()));
		EngineContext.ListCriteria criteria = state.criteria();
		List<Map<String, Object>> terms = criteria.filterTerms();
		if (! terms.isEmpty()) {
			arguments.put(AgentToolNames.FILTER_KEY, terms);
		}
		Map<String, Object> sort = criteria.sort();
		if (sort != null) {
			arguments.put(AgentToolNames.SORT_KEY, List.of(sort));
		}
		arguments.put(AgentToolNames.START_KEY, Integer.valueOf(0));
		Answer result = call(null, list.getModuleName(), list.getDocumentName(), AgentToolNames.QUERY, arguments, Map.of(listName(list), text));
		String place = current().place();
		for (String filter : state.places()) {
			folded.put(filter, place);
		}
		note(String.format(FOUND_BY_TEXT, text));
		return result;
	}

	/**
	 * Returns the name of a list: its query, or its document.
	 *
	 * @param list the list's context; never {@code null}
	 * @return the name; never {@code null}
	 */
	private static @Nonnull String listName(@Nonnull ConversionContext list) {
		PushListContext push = Objects.requireNonNull(list.getList());
		String queryName = push.getQueryName();
		return (queryName == null) ? Objects.requireNonNull(push.getDocumentName()) : queryName;
	}

	/**
	 * Carries nothing on a list view, where a selection changes nothing on the server; cannot cross on an edit view.
	 *
	 * @param select the step; never {@code null}
	 */
	@Override
	public void executeListGridSelect(@Nonnull ListGridSelect select) {
		try {
			ConversionContext context = context(current().step);
			if (context.getViewType() != ViewType.list) {
				throw new CannotCross("a list grid's row selection on an edit view: the row is known only to a run");
			}
			nothing("selecting a list view's row changes nothing on the server");
		}
		catch (CannotCross e) {
			throw new CannotCrossUnchecked(e);
		}
	}

	/**
	 * Returns the context of the list a list step names, as the executor's {@code listContext}.
	 *
	 * @param context the context the step acts in; never {@code null}
	 * @param moduleName the step's module, or {@code null}
	 * @param queryName the step's query, or {@code null}
	 * @param documentName the step's document, or {@code null}
	 * @param modelName the step's model, or {@code null}
	 * @return a new context for the list; never {@code null}
	 */
	private @Nonnull ConversionContext listContext(@Nonnull ConversionContext context,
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
		return newContext(list, new ConversionContext());
	}

	/**
	 * Returns a list's query arguments, as the executor's {@code queryArguments}.
	 *
	 * @param push the list; never {@code null}
	 * @return a new mutable map; never {@code null}
	 */
	private @Nonnull Map<String, Object> queryArguments(@Nonnull PushListContext push) {
		String moduleName = Objects.requireNonNull(push.getModuleName());
		String modelName = push.getModelName();
		Map<String, Object> result = new LinkedHashMap<>();
		result.put(AgentToolNames.MODULE_KEY, moduleName);
		if (modelName == null) {
			String queryName = Objects.requireNonNull(push.getQueryName());
			result.put((customer.getModule(moduleName).getMetaDataQuery(queryName) == null) ? AgentToolNames.DOCUMENT_KEY : AgentToolNames.QUERY, queryName);
		}
		else {
			result.put(AgentToolNames.DOCUMENT_KEY, Objects.requireNonNull(push.getDocumentName()));
			result.put(AgentToolNames.MODEL_KEY, modelName);
		}
		result.put(AgentToolNames.LIMIT_KEY, Integer.valueOf(AgentToolNames.MAX_QUERY_LIMIT));
		return result;
	}

	/**
	 * Carries nothing: a list view's filter is folded into its later finders, typed as the executor types it.
	 *
	 * @param filter the step; never {@code null}
	 */
	@Override
	public void executeListGridFilter(@Nonnull ListGridFilter filter) {
		try {
			String moduleName = filter.getModuleName();
			String queryName = filter.getQueryName();
			String documentName = filter.getDocumentName();
			String modelName = filter.getModelName();
			ConversionContext context = listState(moduleName, queryName, documentName, modelName);
			if (context == null) {
				return;
			}
			String column = filter.getColumn();
			String identifier = filter.getIdentifier(context);
			ConversionContext.ListState state = context.list(identifier);
			ConversionContext.ListState next = filtered(context, filter, column, state);
			int count = next.criteria().filterTerms().size();
			if (count > AgentToolNames.MAX_FILTER_TERMS) {
				next = state.withFilter(column, null, current().place(), "the list would be filtered by " + count + " terms, more than the tools take");
			}
			context.list(identifier, next);
			String unknown = next.unknown().get(column);
			listLine((unknown == null) ? "view state with no effect: no finder of the list follows" :
											"view state with no effect, and a later finder of the list cannot cross: " + unknown);
		}
		catch (CannotCross e) {
			throw new CannotCrossUnchecked(e);
		}
	}

	/**
	 * Returns a list's state with a filter step's column filtered by its value, typed as the executor types it, or
	 * with why it cannot be typed without running; a filter with no value clears the column.
	 *
	 * @param context the list view's context; never {@code null}
	 * @param filter the step; never {@code null}
	 * @param column the step's column; never {@code null}
	 * @param state the list's state before the step; never {@code null}
	 * @return the list's state after the step; never {@code null}
	 */
	private @Nonnull ConversionContext.ListState filtered(@Nonnull ConversionContext context,
															@Nonnull ListGridFilter filter,
															@Nonnull String column,
															@Nonnull ConversionContext.ListState state) {
		String value = filter.getValue();
		String place = current().place();
		if (value == null) {
			return state.withFilter(column, null, place, null);
		}
		try {
			textTokens(value);
			ConversionContext list = listContext(context, filter.getModuleName(), filter.getQueryName(), filter.getDocumentName(), filter.getModelName());
			return state.withFilter(column, filterTerms(list.getList(), column, filter.getEffectiveOperator(), value), place, null);
		}
		catch (CannotCross e) {
			return state.withFilter(column, null, place, e.getMessage());
		}
	}

	/**
	 * Carries nothing: clears a list view's filter for its later finders.
	 *
	 * @param clear the step; never {@code null}
	 */
	@Override
	public void executeListGridClearFilter(@Nonnull ListGridClearFilter clear) {
		try {
			ConversionContext context = listState(clear.getModuleName(), clear.getQueryName(), clear.getDocumentName(), clear.getModelName());
			if (context == null) {
				return;
			}
			String identifier = clear.getIdentifier(context);
			context.list(identifier, context.list(identifier).withoutFilters());
			nothing("view state: it clears the list's filters for its later finders");
		}
		catch (CannotCross e) {
			throw new CannotCrossUnchecked(e);
		}
	}

	/**
	 * Carries nothing: a list view's sort is folded into its later finders.
	 *
	 * @param sort the step; never {@code null}
	 */
	@Override
	public void executeListGridSort(@Nonnull ListGridSort sort) {
		try {
			ConversionContext context = listState(sort.getModuleName(), sort.getQueryName(), sort.getDocumentName(), sort.getModelName());
			if (context == null) {
				return;
			}
			Map<String, Object> term = new LinkedHashMap<>();
			term.put(AgentToolNames.BINDING_KEY, sort.getColumn());
			term.put(AgentToolNames.DIRECTION_KEY, Boolean.TRUE.equals(sort.getDescending()) ? SortDirection.descending.name() : SortDirection.ascending.name());
			String identifier = sort.getIdentifier(context);
			context.list(identifier, context.list(identifier).withSort(term, current().place()));
			listLine("view state with no effect: no finder of the list follows");
		}
		catch (CannotCross e) {
			throw new CannotCrossUnchecked(e);
		}
	}

	/**
	 * Carries nothing: a refresh, or a list view's selection cleared; a selection cleared on an edit view's list grid
	 * cannot cross.
	 *
	 * @param tool the step; never {@code null}
	 */
	@Override
	public void executeListGridTool(@Nonnull ListGridTool tool) {
		try {
			ConversionContext context = context(current().step);
			if ((tool.getTool() == ListGridTool.Tool.clearSelection) && (context.getViewType() != ViewType.list)) {
				throw new CannotCross("clearing a list grid's selection on an edit view: the list grid's name is known only to a run");
			}
			nothing("view state: the grid's refresh or selection changes nothing a task reads");
		}
		catch (CannotCross e) {
			throw new CannotCrossUnchecked(e);
		}
	}

	/**
	 * Returns the list view context a list step changes the filter or sort of, or says why the step carries nothing.
	 *
	 * @param moduleName the step's module, or {@code null}
	 * @param queryName the step's query, or {@code null}
	 * @param documentName the step's document, or {@code null}
	 * @param modelName the step's model, or {@code null}
	 * @return the list view's context, or {@code null} for a list grid on an edit view, whose step carries nothing
	 * @throws CannotCross if there is no context the converter follows
	 */
	private @Nullable ConversionContext listState(@Nullable String moduleName,
													@Nullable String queryName,
													@Nullable String documentName,
													@Nullable String modelName) throws CannotCross {
		ConversionContext context = context(current().step);
		if (context.getViewType() != ViewType.list) {
			nothing("view state of a list grid on an edit view, whose finders cannot cross");
			return null;
		}
		return context;
	}

	/**
	 * Says that the list step carries nothing, with the reason given if no finder takes its filter or sort.
	 *
	 * @param reason the reason if no finder takes it; never {@code null}
	 */
	private void listLine(@Nonnull String reason) {
		nothing(reason);
		current().listState = true;
	}

	/**
	 * Types a list filter's terms, as the executor's {@code filterTerms}.
	 *
	 * @param push the list; may be {@code null}
	 * @param column the column; never {@code null}
	 * @param operator the operator; never {@code null}
	 * @param text the value as the script gives it; never {@code null}
	 * @return the terms; never {@code null}
	 * @throws CannotCross if the terms cannot be typed without running
	 */
	private @Nonnull List<Map<String, Object>> filterTerms(@Nullable PushListContext push,
															@Nonnull String column,
															@Nonnull FilterOperator operator,
															@Nonnull String text) throws CannotCross {
		if ((push == null) || (push.getModelName() != null)) {
			throw new CannotCross("a filter of a model's list, whose columns are not known");
		}
		ConversionContext list = newContext(push, new ConversionContext());
		Document document = documentOf(list);
		TargetMetaData target = BindUtil.getMetaDataForBinding(customer, customer.getModule(document.getOwningModuleName()), document, column);
		Attribute attribute = target.getAttribute();
		String op = operator.name();
		if (attribute == null) {
			// an implicit attribute holds text
			return List.of(filterTerm(column, op, text));
		}
		DomainType domainType = attribute.getDomainType();
		Document owner = target.getDocument();
		if (domainType == DomainType.variant) {
			throw new CannotCross("[" + column + "] is a variant domain, whose codes a run reads from its descriptions");
		}
		Object value;
		if (hasTokens(text)) {
			if (! isPlain(attribute)) {
				throw new CannotCross("a filter value with a token typed through [" + column + "]'s converter or type is known only to a run");
			}
			value = text;
		}
		else if (domainType == DomainType.constant) {
			try {
				value = DisplayText.optionCode(((DocumentImpl) Objects.requireNonNull(owner)).getDomainValues((CustomerImpl) customer, DomainType.constant, attribute, null, true),
												column,
												text);
			}
			catch (IllegalArgumentException e) {
				throw new CannotCross(e.getMessage());
			}
		}
		else if (isText(attribute.getAttributeType())) {
			value = text;
		}
		else {
			try {
				value = Objects.requireNonNull(json(DisplayText.toFilterJson(customer, attribute, column, text)));
			}
			catch (UnsupportedOperationException | IllegalArgumentException | MetaDataException e) {
				throw new CannotCross("'" + text + "' cannot be typed into the filter of [" + column + "]: " + e.getMessage());
			}
		}
		if (! DisplayText.showsOnlyTheDay(customer, attribute)) {
			return List.of(filterTerm(column, op, value));
		}
		return switch (operator) {
			case equals, lessThan, greaterThan, notEquals -> List.of(filterTerm(column, op, LocalDateTime.parse((String) value).toLocalDate().toString()));
			default -> throw new CannotCross(String.format("[%s] is filtered by the day it shows, by equals, lessThan, greaterThan or notEquals, not %s", column, op));
		};
	}

	/**
	 * Indicates whether an attribute type is filtered by its text, as the executor's {@code isText}.
	 *
	 * @param type the type; never {@code null}
	 * @return {@code true} for text
	 */
	private static boolean isText(@Nonnull AttributeType type) {
		return switch (type) {
			case text, memo, markup, colour, id -> true;
			default -> false;
		};
	}

	/**
	 * Makes a filter term, as the executor's {@code filterTerm}.
	 *
	 * @param column the column; never {@code null}
	 * @param op the operator, as the tools name it; never {@code null}
	 * @param value the value, or {@code null} for none
	 * @return a new map; never {@code null}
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

	// Lookups

	/**
	 * Converts a pick of a lookup's row found by text to a {@code find} with no search and a {@code set} of the record it
	 * answers; a row by position cannot cross.
	 *
	 * @param pick the step; never {@code null}
	 */
	@Override
	public void executeLookupDescriptionPick(@Nonnull LookupDescriptionPick pick) {
		try {
			ConversionContext context = editContext();
			ConversionContext.Conversation conversation = conversation(context);
			String binding = pick.getBinding();
			refuseInlineLookup(context, binding);
			Integer position = pick.getRow();
			if (position != null) {
				throw new CannotCross("row " + position + " of a lookup's list: a row by position is known only to a run");
			}
			String text = Objects.requireNonNull(pick.getRowContaining(), "A lookup pick with neither row nor rowContaining");
			textTokens(text);
			Map<String, Object> arguments = conversationArguments(conversation);
			arguments.put(AgentToolNames.BINDING_KEY, binding);
			arguments.put(AgentToolNames.LIMIT_KEY, Integer.valueOf(AgentToolNames.MAX_FIND_LIMIT));
			arguments.put(AgentToolNames.START_KEY, Integer.valueOf(0));
			Answer found = call(context, conversation, AgentToolNames.FIND, arguments, Map.of(binding, text));
			set(context, conversation, binding, found, Map.of(binding, text));
			note(String.format(FOUND_BY_TEXT, text));
			conversation.saved(null);
		}
		catch (CannotCross e) {
			throw new CannotCrossUnchecked(e);
		}
	}

	/**
	 * Converts to a {@code find} by the search text and a {@code set} of the record it answers.
	 *
	 * @param complete the step; never {@code null}
	 */
	@Override
	public void executeLookupDescriptionAutoComplete(@Nonnull LookupDescriptionAutoComplete complete) {
		try {
			ConversionContext context = editContext();
			ConversionContext.Conversation conversation = conversation(context);
			String binding = complete.getBinding();
			refuseInlineLookup(context, binding);
			String search = complete.getSearch();
			String pick = complete.getPick();
			textTokens(search);
			textTokens(pick);
			find(context, conversation, binding, search, (pick == null) ? search : pick);
			conversation.saved(null);
		}
		catch (CannotCross e) {
			throw new CannotCrossUnchecked(e);
		}
	}

	/**
	 * Refuses a lookup step on an inline row's cell, as the executor does.
	 *
	 * @param context the context; never {@code null}
	 * @param binding the binding; never {@code null}
	 * @throws CannotCross if the binding is an inline row's cell
	 */
	private void refuseInlineLookup(@Nonnull ConversionContext context, @Nonnull String binding) throws CannotCross {
		if (inlineFor(context, binding) != null) {
			throw new CannotCross(current().step + " in a grid cell, which the engine does not support");
		}
	}

	/**
	 * Converts a lookup's New to an {@code add}; the converter pushes the new record's frame.
	 *
	 * @param nu the step; never {@code null}
	 */
	@Override
	public void executeLookupDescriptionNew(@Nonnull LookupDescriptionNew nu) {
		zoomIntoLookup(nu.getBinding(), AgentToolNames.ADD);
	}

	/**
	 * Converts a lookup's Edit to a {@code zoomIn}; the converter pushes the record's frame.
	 *
	 * @param edit the step; never {@code null}
	 */
	@Override
	public void executeLookupDescriptionEdit(@Nonnull LookupDescriptionEdit edit) {
		zoomIntoLookup(edit.getBinding(), AgentToolNames.ZOOM_IN);
	}

	/**
	 * Adds a lookup's zoom and pushes its frame, as the executor's {@code zoomIntoLookup}.
	 *
	 * @param binding the lookup's binding; never {@code null}
	 * @param tool {@code add} for a new record, or {@code zoomIn}; never {@code null}
	 */
	private void zoomIntoLookup(@Nonnull String binding, @Nonnull String tool) {
		try {
			ConversionContext context = editContext();
			ConversionContext.Conversation conversation = conversation(context);
			Document related = related(context, binding);
			Map<String, Object> arguments = conversationArguments(conversation);
			arguments.put(AgentToolNames.BINDING_KEY, binding);
			call(context, conversation, tool, arguments, Map.of());
			boolean made = AgentToolNames.ADD.equals(tool);
			pushFrame(conversation, related.getOwningModuleName(), related.getName(), context.getDepth() + 1, ! made, made);
			conversation.saved(null);
		}
		catch (CannotCross e) {
			throw new CannotCrossUnchecked(e);
		}
	}

	// Checks and the rest

	/**
	 * Carries nothing: a check. After a save, with no change since, the field and its value are an output candidate.
	 *
	 * @param test the step; never {@code null}
	 */
	@Override
	public void executeTestValue(@Nonnull TestValue test) {
		nothing(A_CHECK);
		ConversionContext context = peek();
		if ((context == null) || (context.getOpaque() != null)) {
			return;
		}
		ConversionContext.Conversation conversation = context.getConversation();
		String saved = (conversation == null) ? null : conversation.saved();
		if ((conversation != null) && (saved != null) && (conversation.part() == part)) {
			note("output candidate: [" + test.getBinding() + "] after the save of " + saved + " shows '" + Objects.toString(test.getValue(), "") + "'");
		}
	}

	/**
	 * Carries nothing: a check.
	 *
	 * @param test the step; never {@code null}
	 */
	@Override
	public void executeTestGridRows(@Nonnull TestGridRows test) {
		nothing(A_CHECK);
	}

	/**
	 * Carries nothing: a check.
	 *
	 * @param test the step; never {@code null}
	 */
	@Override
	public void executeTestWidget(@Nonnull TestWidget test) {
		nothing(A_CHECK);
	}

	/**
	 * Carries nothing: a check.
	 *
	 * @param test the step; never {@code null}
	 */
	@Override
	public void executeTestMessage(@Nonnull TestMessage test) {
		nothing(A_CHECK);
	}

	/**
	 * Carries nothing: a check, in the page's JavaScript.
	 *
	 * @param test the step; never {@code null}
	 */
	@Override
	public void executeTestScript(@Nonnull TestScript test) {
		nothing(A_CHECK);
	}

	/**
	 * Carries nothing: a task fails loudly on a call that fails, so its success needs no check.
	 *
	 * @param test the step; never {@code null}
	 */
	@Override
	public void executeTestSuccess(@Nonnull TestSuccess test) {
		nothing("a check of the step before: a task fails loudly on a call that fails");
	}

	/**
	 * Cannot cross: it marks a path expected to fail, which a task is not.
	 *
	 * @param test the step; never {@code null}
	 */
	@Override
	public void executeTestFailure(@Nonnull TestFailure test) {
		throw cannot("testFailure marks a path expected to fail, and a task of a failing path is not a task");
	}

	/**
	 * Carries nothing: its text is description material.
	 *
	 * @param comment the step; never {@code null}
	 */
	@Override
	public void executeComment(@Nonnull Comment comment) {
		nothing("a comment: its text is description material");
	}

	/**
	 * Carries nothing: engine calls are synchronous.
	 *
	 * @param pause the step; never {@code null}
	 */
	@Override
	public void executePause(@Nonnull Pause pause) {
		nothing("a wait: engine calls are synchronous");
	}

	/**
	 * Carries nothing: engine calls are synchronous.
	 *
	 * @param wait the step; never {@code null}
	 */
	@Override
	public void executeWaitFor(@Nonnull WaitFor wait) {
		nothing("a wait: engine calls are synchronous");
	}

	/**
	 * Cannot cross: JavaScript in the page.
	 *
	 * @param execute the step; never {@code null}
	 */
	@Override
	public void executeExecute(@Nonnull Execute execute) {
		throw cannot("browser only: JavaScript in the page");
	}

	/**
	 * Cannot cross: JavaScript in the page.
	 *
	 * @param execute the step; never {@code null}
	 */
	@Override
	public void executeExecuteAsync(@Nonnull ExecuteAsync execute) {
		throw cannot("browser only: JavaScript in the page");
	}

	/**
	 * Cannot cross: test-side Java; a task reaches Java by an action or a class's implementation.
	 *
	 * @param call the step; never {@code null}
	 */
	@Override
	public void executeCall(@Nonnull Call call) {
		throw cannot("test-side Java: a task reaches Java by an action or a class implementation");
	}

	/**
	 * Makes the exception that says a step cannot cross, from an {@code execute} method.
	 *
	 * @param reason why; never {@code null}
	 * @return the exception to throw; never {@code null}
	 */
	private static @Nonnull CannotCrossUnchecked cannot(@Nonnull String reason) {
		return new CannotCrossUnchecked(new CannotCross(reason));
	}

	/**
	 * Carries a step's {@link CannotCross} out of an {@code execute} method, which the {@code Executor} interface does
	 * not let throw a checked exception.
	 */
	private static final class CannotCrossUnchecked extends RuntimeException {
		private static final long serialVersionUID = 1L;

		/**
		 * @param cause the step's reason
		 */
		CannotCrossUnchecked(@Nonnull CannotCross cause) {
			super(cause.getMessage(), cause, false, false);
		}
	}

	// Widgets

	/**
	 * The kind of a field's widget, as the engine's observation tells it.
	 */
	enum Kind {
		/** A combo: options, and an empty first position. */
		COMBO("combo"),
		/** A radio group: options. */
		RADIO("radio"),
		/** A lookup description. */
		LOOKUP("lookup description"),
		/** A membership. */
		MEMBERSHIP("membership"),
		/** Any other widget. */
		PLAIN("field");

		/** The kind in words. */
		private final @Nonnull String words;

		/**
		 * @param words the kind in words
		 */
		Kind(@Nonnull String words) {
			this.words = words;
		}
	}

	/**
	 * A data grid or repeater of a view: whether it edits its rows inline, and its columns' widget kinds, by binding.
	 *
	 * <p>Threading: not thread-safe while its view is visited.
	 */
	private static final class Grid {
		/** Whether the grid edits its rows inline. */
		private final boolean inline;
		/** The kind of each bound column's widget, by binding. */
		private final Map<String, Kind> columns = new HashMap<>();

		/**
		 * @param inline whether the grid edits its rows inline
		 */
		Grid(boolean inline) {
			this.inline = inline;
		}
	}

	/**
	 * The widgets of a view, as the engine's observation would describe them: each field's widget kind, and each data
	 * grid and repeater.
	 *
	 * <p>Threading: not thread-safe while it visits.
	 */
	private static final class ViewWidgets extends NoOpViewVisitor {
		/** The kind of each field's widget, by binding; the first widget of a binding wins. */
		private final Map<String, Kind> fields = new HashMap<>();
		/** Each data grid and repeater, by binding; the first of a binding wins. */
		private final Map<String, Grid> grids = new HashMap<>();
		/** The grid whose columns are being visited, or {@code null}. */
		private @Nullable Grid within;

		/**
		 * @param customer the customer
		 * @param module the module
		 * @param document the document
		 * @param view the view
		 */
		ViewWidgets(@Nonnull CustomerImpl customer, @Nonnull ModuleImpl module, @Nonnull DocumentImpl document, @Nonnull ViewImpl view) {
			super(customer, module, document, view, UxUi.AGENT_NAME);
		}

		/**
		 * Records a widget of a binding: a column of the grid being visited, else a field. A widget with no binding (which
		 * the view's schema does not allow) has nothing to record.
		 *
		 * @param binding the binding, or {@code null}
		 * @param kind the widget's kind; never {@code null}
		 */
		private void widget(@Nullable String binding, @Nonnull Kind kind) {
			Grid grid = within;
			if ((binding != null) && (grid != null)) {
				grid.columns.put(binding, kind);
			}
			else if (binding != null) {
				fields.putIfAbsent(binding, kind);
			}
		}

		@Override
		public void visitDataGrid(@Nonnull DataGrid grid, boolean parentVisible, boolean parentEnabled) {
			Grid visited = new Grid(Boolean.TRUE.equals(grid.getInline()));
			String binding = grid.getBinding();
			if (binding != null) {
				grids.putIfAbsent(binding, visited);
			}
			within = visited;
		}

		@Override
		public void visitedDataGrid(@Nonnull DataGrid grid, boolean parentVisible, boolean parentEnabled) {
			within = null;
		}

		@Override
		public void visitDataRepeater(@Nonnull DataRepeater repeater, boolean parentVisible, boolean parentEnabled) {
			Grid visited = new Grid(false);
			String binding = repeater.getBinding();
			if (binding != null) {
				grids.putIfAbsent(binding, visited);
			}
			within = visited;
		}

		@Override
		public void visitedDataRepeater(@Nonnull DataRepeater repeater, boolean parentVisible, boolean parentEnabled) {
			within = null;
		}

		@Override
		public void visitDataGridBoundColumn(@Nonnull DataGridBoundColumn column, boolean parentVisible, boolean parentEnabled) {
			Grid grid = within;
			String binding = column.getBinding();
			if ((grid != null) && (binding != null)) {
				grid.columns.putIfAbsent(binding, Kind.PLAIN);
			}
		}

		@Override
		public void visitCombo(@Nonnull Combo combo, boolean parentVisible, boolean parentEnabled) {
			widget(combo.getBinding(), Kind.COMBO);
		}

		@Override
		public void visitRadio(@Nonnull Radio radio, boolean parentVisible, boolean parentEnabled) {
			widget(radio.getBinding(), Kind.RADIO);
		}

		@Override
		public void visitLookupDescription(@Nonnull LookupDescription lookup, boolean parentVisible, boolean parentEnabled) {
			widget(lookup.getBinding(), Kind.LOOKUP);
		}

		@Override
		public void visitCheckMembership(@Nonnull CheckMembership membership, boolean parentVisible, boolean parentEnabled) {
			widget(membership.getBinding(), Kind.MEMBERSHIP);
		}

		@Override
		public void visitListMembership(@Nonnull ListMembership membership, boolean parentVisible, boolean parentEnabled) {
			widget(membership.getBinding(), Kind.MEMBERSHIP);
		}
	}
}
