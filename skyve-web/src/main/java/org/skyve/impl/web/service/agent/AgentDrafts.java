package org.skyve.impl.web.service.agent;

import java.math.BigDecimal;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Deque;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.UUID;

import org.skyve.agent.AgentPrincipal;
import org.skyve.agent.TaskEntry;
import org.skyve.domain.Bean;
import org.skyve.impl.metadata.repository.task.TaskConfirm;
import org.skyve.impl.metadata.repository.task.TaskInput;
import org.skyve.impl.metadata.repository.task.TaskInputType;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.metadata.repository.task.TaskScan;
import org.skyve.impl.metadata.repository.task.TaskStore;
import org.skyve.impl.metadata.repository.task.TaskValidator;
import org.skyve.impl.web.service.agent.TaskFailures.CleanupFailedException;
import org.skyve.impl.web.service.agent.TaskFailures.ExpressionFailedException;
import org.skyve.impl.web.service.agent.TaskFailures.LimitReachedException;
import org.skyve.impl.web.service.agent.TaskFailures.StepFailedException;
import org.skyve.impl.web.service.agent.TaskInterpreter.Frame;
import org.skyve.impl.web.service.agent.TaskInterpreter.RunWaitsException;
import org.skyve.impl.web.service.agent.TaskInterpreter.WaitKind;
import org.skyve.impl.web.service.agent.draft.DraftCall;
import org.skyve.impl.web.service.agent.draft.DraftDecision;
import org.skyve.impl.web.service.agent.draft.DraftStep;
import org.skyve.impl.web.service.agent.draft.DraftUnresolved;
import org.skyve.impl.web.service.agent.draft.TaskDraft;
import org.skyve.impl.web.service.agent.draft.TaskDraftBuilder;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.user.User;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The {@value AgentToolNames#DRAFT_TASK} tool: a task drafted from the principal's own session log
 * ({@link AgentSessionLog}) by the draft builder ({@link TaskDraftBuilder}).
 *
 * <p>The span drafted is a conversation and those opened from it (by a list grid's {@code zoomIn} or {@code add},
 * {@value AgentToolNames#OPENED_FROM_KEY}), with the calls naming no conversation ({@code query}, {@code runTask})
 * made just before or among them: the conversation {@code c} names, else the root of the latest one the agent worked
 * in (up through the conversations it was opened from). A task run's own calls are not in the log (its
 * {@code runTask} or surfaced tool's call stands for them).
 *
 * <p>The preview replay check (R5.2.6 step 3): a draft confirmed {@code preview}, with nothing unresolved, that the
 * validator passes as a {@code saved} task, with no file among its inputs (the log keeps a file's hash, not its bytes),
 * and whose steps make no view handler run a server action (as a {@code set}, {@code select} or {@code zoomOut} can,
 * and which may save through application code; an {@code action} or a {@code call} commits, so a draft holding one is
 * not confirmed {@code preview}), is run in preview with the session's own input values, as the agent's own run, which
 * stops before its first commit; each value it would save is compared with what the session last showed for a record of
 * the same document, and the outcome is a {@value #REPLAY_DECISION} decision naming each binding that differs (never a
 * value). The replay's conversations are cancelled, and its calls leave nothing in the log, so drafting again drafts
 * the same session. Where it cannot run, the decision says why.
 *
 * <p>Threading: stateless.
 */
final class AgentDrafts {
	/** The decision {@value}: the outcome of the preview replay check. */
	static final String REPLAY_DECISION = "replay";
	/** The decision {@value}: the calls naming no conversation taken in before the span's first that names one. */
	static final String TAKEN_BEFORE_DECISION = "takenBefore";
	/**
	 * How a preview replay's run id and the key of the draft it runs start: the run id, so that the session log keeps
	 * nothing of the replay ({@link #isReplay}); the key, so that the run's id and log lines name the draft as one,
	 * never as a file task ({@code <module>.<Name>}) or a saved one ({@code saved:...}). Reserved: every run id is made
	 * on the server, and no other task runner may start one with it.
	 */
	private static final String REPLAY_PREFIX = "draft:";

	/**
	 * Prevents instances.
	 */
	private AgentDrafts() {
	}

	/**
	 * Drafts a task from the principal's session log.
	 *
	 * @param principal the agent; never {@code null}
	 * @param arguments the call's arguments: {@code c}, optional; never {@code null}
	 * @return the result, as {@value AgentToolNames#DRAFT_TASK}'s output schema gives it; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#BAD_REQUEST} for other arguments, or a {@code c} that is not a web id;
	 * 			{@value AgentRefusal#NOT_FOUND} for a log with nothing to draft (empty, forgotten when idle, or with no
	 * 			call of {@code c} left); {@value AgentRefusal#INVALID} for calls the builder cannot draft from
	 */
	static @Nonnull Map<String, Object> draftTask(@Nonnull AgentPrincipal principal, @Nonnull Map<String, Object> arguments) {
		AgentTools.refuseOtherArguments(arguments, AgentToolNames.CONVERSATION_KEY);
		String c = AgentTools.optionalString(arguments, AgentToolNames.CONVERSATION_KEY);
		String root = null;
		if (c != null) {
			root = AgentSessionLog.conversationKey(c);
			if (root == null) {
				throw new AgentRefusal(AgentRefusal.BAD_REQUEST, "c is not a conversation's c");
			}
		}
		long now = System.currentTimeMillis();
		AgentSessionLog.Kept kept = AgentSessionLog.kept(principal.key(), now);
		List<DraftStep> span = span(kept, root);
		if (span.isEmpty()) {
			throw new AgentRefusal(AgentRefusal.NOT_FOUND, nothingToDraft(c != null, kept.steps().isEmpty()));
		}
		User user = principal.user();
		TaskDraftBuilder.Built built;
		try {
			built = TaskDraftBuilder.draft(user.getCustomer(), user, null, span);
		}
		catch (IllegalArgumentException e) {
			throw new AgentRefusal(AgentRefusal.INVALID, "The session cannot be drafted: " + e.getMessage());
		}
		TaskDraft draft = built.draft();
		List<DraftDecision> decisions = new ArrayList<>(draft.decisions());
		DraftDecision before = takenBefore(span, kept);
		if (before != null) {
			decisions.add(before);
		}
		decisions.add(replay(principal, built, span, now));
		return answer(draft, decisions);
	}

	/**
	 * Says why there is nothing to draft, naming only what can be known: a log with no call at all was never made or was
	 * forgotten when idle; a log with calls has none of the span's left, as the oldest are dropped past its bounds.
	 *
	 * @param named whether {@code c} named the conversation
	 * @param empty whether the log keeps no call at all
	 * @return the refusal's message; never {@code null}
	 */
	private static @Nonnull String nothingToDraft(boolean named, boolean empty) {
		String what = named ? "There is no session of that c to draft from: " : "There is no session to draft from: ";
		if (empty) {
			return what + "the session log has none of your calls (it forgets them once they are idle as long as a conversation may be)";
		}
		return what + "the session log keeps none of " + (named ? "its" : "your session's") + " calls (it keeps your last " +
				AgentSessionLog.MAX_ENTRIES + " calls and " + AgentSessionLog.MAX_KEY_CHARACTERS + " characters of text, the oldest dropped first)";
	}

	/**
	 * Returns whether a task run's id is that of a preview replay, whose calls the session log keeps nothing of.
	 *
	 * @param taskRun a run's {@code taskRun} ({@link AgentPrincipal#taskRun()}); never {@code null}
	 * @return {@code true} for a replay's
	 */
	static boolean isReplay(@Nonnull String taskRun) {
		return taskRun.startsWith(REPLAY_PREFIX);
	}

	/**
	 * Returns the steps of the span drafted: the calls of the root conversation and of those opened from it, with the
	 * steps naming no conversation that come just before the first of them or among them. With no root, the root is
	 * that of the conversation of the latest call the agent itself worked in (not a refused call), up through
	 * {@link DraftCall#openedFrom()}; with no such call, the span is the steps naming no conversation. The
	 * {@value AgentToolNames#DRAFT_TASK} calls are left out. A step the log
	 * kept as unresolved is taken by its own conversation ({@link AgentSessionLog.Kept#unresolvedIn()}), not by where it
	 * lies, and if the log dropped calls the span would have held (a call of its conversations, or one naming none just
	 * before its first step), the span starts with a {@link DraftUnresolved} that says so in their place, never with a
	 * silent gap.
	 *
	 * @param kept what the log kept; never {@code null}
	 * @param root the root conversation's key, or {@code null} for the latest
	 * @return the steps, in order; empty when there is nothing to draft
	 */
	static @Nonnull List<DraftStep> span(@Nonnull AgentSessionLog.Kept kept, @Nullable String root) {
		// a draftTask call names the conversation it drafted, and is no step of a session
		List<DraftStep> steps = kept.steps().stream()
										.filter(step -> ! ((step instanceof DraftCall call) && AgentToolNames.DRAFT_TASK.equals(call.tool())))
										.toList();
		Map<String, String> parents = new HashMap<>();
		String latest = latest(steps, parents);
		String top = (root == null) ? root(latest, parents) : root;
		if (top == null) {
			return withGap(conversationless(steps, kept.unresolvedIn()), kept.droppedLoose());
		}
		return spanOf(steps, top, parents, kept);
	}

	/**
	 * Puts the step standing for dropped calls in front of a span that is not empty.
	 *
	 * @param span the span; never {@code null}
	 * @param gap the step standing for the calls dropped, or {@code null} for none
	 * @return the span, with the step first; never {@code null}
	 */
	private static @Nonnull List<DraftStep> withGap(@Nonnull List<DraftStep> span, @Nullable DraftUnresolved gap) {
		if ((gap == null) || span.isEmpty()) {
			return span;
		}
		List<DraftStep> result = new ArrayList<>(span.size() + 1);
		result.add(gap);
		result.addAll(span);
		return result;
	}

	/**
	 * Returns the step standing for the latest call a log dropped that a span would have held: a call of the root or
	 * of a conversation of the span, or, for a span that starts with the first step kept, the last call dropped if it
	 * named no conversation. Calls are dropped oldest first, so every one of them came before the span's first step.
	 *
	 * @param kept what the log kept; never {@code null}
	 * @param top the root's key; never {@code null}
	 * @param conversations the span's conversations; never {@code null}
	 * @param fromHead whether the span starts with the first step kept
	 * @return the step, or {@code null} for none
	 */
	private static @Nullable DraftUnresolved gap(@Nonnull AgentSessionLog.Kept kept,
													@Nonnull String top,
													@Nonnull Set<String> conversations,
													boolean fromHead) {
		DraftUnresolved result = fromHead ? kept.droppedAtHead() : null;
		Map<String, DraftUnresolved> dropped = kept.dropped();
		Set<String> named = new HashSet<>(conversations);
		named.add(top);
		for (String conversation : named) {
			DraftUnresolved candidate = dropped.get(conversation);
			if ((candidate != null) && ((result == null) || (candidate.sequence() > result.sequence()))) {
				result = candidate;
			}
		}
		return result;
	}

	/**
	 * Returns the conversation of the latest call the agent itself worked in (not a refused call), noting each
	 * conversation's parent.
	 *
	 * @param steps the log; never {@code null}
	 * @param parents filled with the conversation each was opened from, by conversation; never {@code null}
	 * @return the latest conversation's key, or {@code null} for none
	 */
	private static @Nullable String latest(@Nonnull List<DraftStep> steps, @Nonnull Map<String, String> parents) {
		String result = null;
		for (DraftStep step : steps) {
			if (step instanceof DraftCall call) {
				String conversation = call.conversation();
				if (conversation != null) {
					String parent = call.openedFrom();
					if (parent != null) {
						parents.put(conversation, parent);
					}
					// a refused call may name a conversation the agent never worked in (a stale or mistyped c)
					if (call.refusal() == null) {
						result = conversation;
					}
				}
			}
		}
		return result;
	}

	/**
	 * Returns a conversation's root, up through the conversations it was opened from.
	 *
	 * @param conversation the conversation's key, or {@code null}
	 * @param parents the conversation each was opened from ({@link #latest}); never {@code null}
	 * @return the root's key, or {@code null} for no conversation
	 */
	private static @Nullable String root(@Nullable String conversation, @Nonnull Map<String, String> parents) {
		if (conversation == null) {
			return null;
		}
		String result = conversation;
		Set<String> climbed = new HashSet<>();
		String parent = parents.get(result);
		while ((parent != null) && climbed.add(parent)) {
			result = parent;
			parent = parents.get(result);
		}
		return result;
	}

	/**
	 * Returns the steps of a root conversation and those opened from it, with the steps naming no conversation that
	 * come just before the first of them or among them.
	 *
	 * @param steps the log; never {@code null}
	 * @param top the root's key; never {@code null}
	 * @param parents the conversation each was opened from ({@link #latest}); never {@code null}
	 * @param kept what the log kept, for the calls it dropped ({@link #gap}); never {@code null}
	 * @return the steps, in order, after the step standing for any calls dropped; empty when the root has none
	 */
	private static @Nonnull List<DraftStep> spanOf(@Nonnull List<DraftStep> steps,
													@Nonnull String top,
													@Nonnull Map<String, String> parents,
													@Nonnull AgentSessionLog.Kept kept) {
		Map<Integer, String> unresolvedIn = kept.unresolvedIn();
		Set<String> conversations = new HashSet<>();
		int first = -1;
		int last = -1;
		for (int i = 0; i < steps.size(); i++) {
			String conversation = conversationOf(steps.get(i), unresolvedIn);
			if ((conversation != null) && descends(conversation, top, parents)) {
				conversations.add(conversation);
				first = (first < 0) ? i : first;
				last = i;
			}
		}
		if (first < 0) {
			return List.of();
		}
		int start = first;
		while ((start > 0) && (conversationOf(steps.get(start - 1), unresolvedIn) == null)) {
			start--;
		}
		List<DraftStep> result = new ArrayList<>(last - start + 2);
		DraftUnresolved gap = gap(kept, top, conversations, start == 0);
		if (gap != null) {
			result.add(gap);
		}
		for (int i = start; i <= last; i++) {
			DraftStep step = steps.get(i);
			String conversation = conversationOf(step, unresolvedIn);
			if ((conversation == null) || conversations.contains(conversation)) {
				result.add(step);
			}
		}
		return result;
	}

	/**
	 * Returns the steps naming no conversation, but a run's own.
	 *
	 * @param steps the log; never {@code null}
	 * @param unresolvedIn the conversation of each step kept as unresolved, by sequence; never {@code null}
	 * @return the steps; never {@code null}
	 */
	private static @Nonnull List<DraftStep> conversationless(@Nonnull List<DraftStep> steps, @Nonnull Map<Integer, String> unresolvedIn) {
		List<DraftStep> result = new ArrayList<>();
		for (DraftStep step : steps) {
			if (conversationOf(step, unresolvedIn) == null) {
				result.add(step);
			}
		}
		return result;
	}

	/**
	 * Returns the decision naming the calls a span took in because they named no conversation and came just before its
	 * first step that names one ({@link #span}), the calls the log kept as unresolved among them (one too large to keep,
	 * say), but for refused calls and those that only read, which draft nothing, and for the step standing for calls
	 * the log dropped, which names itself. The log keeps no call's time, so such a call may be earlier work on the same
	 * key, as another run of the agent.
	 *
	 * @param span the span; never {@code null}
	 * @param kept what the log kept, whose steps the span's are; never {@code null}
	 * @return the decision, or {@code null} when there are none, or when no step of the span names a conversation (the
	 * 			span is then those calls alone)
	 */
	static @Nullable DraftDecision takenBefore(@Nonnull List<DraftStep> span, @Nonnull AgentSessionLog.Kept kept) {
		Map<Integer, String> unresolvedIn = kept.unresolvedIn();
		List<DraftStep> steps = kept.steps();
		List<Integer> calls = new ArrayList<>();
		List<String> named = new ArrayList<>();
		for (DraftStep step : span) {
			if (conversationOf(step, unresolvedIn) != null) {
				if (calls.isEmpty()) {
					return null;
				}
				return new DraftDecision(TAKEN_BEFORE_DECISION,
											"The draft's first steps are calls that named no conversation and came just before the conversation's " +
												"first call (" + String.join(", ", named) + "): the session log keeps no call's time, so one may be " +
												"earlier work on the same key, such as another run of the agent; remove the steps of any that are " +
												"not part of this task",
											calls);
			}
			String tool = drafting(step, steps);
			if (tool != null) {
				int sequence = step.sequence();
				calls.add(Integer.valueOf(sequence));
				named.add(sequence + " " + tool);
			}
		}
		return null;
	}

	/**
	 * Returns the tool of a step naming no conversation that a draft takes in as one of its steps: a call answered,
	 * or one the log kept as unresolved, of a tool that does more than read.
	 *
	 * @param step the step; never {@code null}
	 * @param kept the steps the log kept; never {@code null}
	 * @return the tool, or {@code null} for a refused call, a read, or a step the log did not keep (the step standing
	 * 			for calls it dropped)
	 */
	private static @Nullable String drafting(@Nonnull DraftStep step, @Nonnull List<DraftStep> kept) {
		String tool = null;
		if (step instanceof DraftCall call) {
			tool = (call.refusal() == null) ? call.tool() : null;
		}
		else if ((step instanceof DraftUnresolved unresolved) && kept.contains(unresolved)) {
			tool = unresolved.step();
		}
		return ((tool == null) || TaskDraftBuilder.onlyReads(tool)) ? null : tool;
	}

	/**
	 * Returns a step's conversation: a call's own, or the one the log kept beside a step it kept as unresolved.
	 *
	 * @param step the step; never {@code null}
	 * @param unresolvedIn the conversation of each step kept as unresolved, by sequence; never {@code null}
	 * @return its conversation's key, or {@code null} for none
	 */
	private static @Nullable String conversationOf(@Nonnull DraftStep step, @Nonnull Map<Integer, String> unresolvedIn) {
		return (step instanceof DraftCall call) ? call.conversation() : unresolvedIn.get(Integer.valueOf(step.sequence()));
	}

	/**
	 * Indicates whether a conversation is a root or was opened from it, at any depth.
	 *
	 * @param conversation the conversation; never {@code null}
	 * @param root the root; never {@code null}
	 * @param parents the conversation each was opened from; never {@code null}
	 * @return {@code true} if it is
	 */
	private static boolean descends(@Nonnull String conversation, @Nonnull String root, @Nonnull Map<String, String> parents) {
		Set<String> climbed = new HashSet<>();
		String at = conversation;
		while ((at != null) && climbed.add(at)) {
			if (at.equals(root)) {
				return true;
			}
			at = parents.get(at);
		}
		return false;
	}

	/**
	 * Runs the preview replay check, where it can run.
	 *
	 * @param principal the agent; never {@code null}
	 * @param built the draft and its replay's parts; never {@code null}
	 * @param span the steps drafted; never {@code null}
	 * @param now the time, in epoch milliseconds
	 * @return the decision on its outcome; never {@code null}
	 */
	static @Nonnull DraftDecision replay(@Nonnull AgentPrincipal principal,
													@Nonnull TaskDraftBuilder.Built built,
													@Nonnull List<DraftStep> span,
													long now) {
		String why = cannotReplay(principal, built);
		if (why != null) {
			return new DraftDecision(REPLAY_DECISION, "The draft was not replayed: " + why, List.of());
		}
		TaskMetaData task = built.draft().task();
		String module = built.module();
		String name = task.getName();
		String key = REPLAY_PREFIX + module + '.' + name;
		TaskEntry entry = new TaskEntry(key, module, name, name, task.getDescription(), TaskStore.saved, task.getEffect(), TaskConfirm.preview, task, null);
		Map<String, Object> variables;
		try {
			variables = DefaultTaskRunner.inputs(principal.user().getCustomer(), entry, built.values());
		}
		catch (AgentRefusal e) {
			return new DraftDecision(REPLAY_DECISION, "The draft was not replayed: the session's values do not fit its inputs (" + e.getMessage() + ')', List.of());
		}
		TaskCaller caller = new TaskCaller(principal.withTaskRun(DefaultTaskRunner.taskRun(REPLAY_PREFIX + UUID.randomUUID(), key)),
											TaskCaller.Budget.current(),
											now);
		TaskInterpreter interpreter = new TaskInterpreter(caller);
		interpreter.confirmed(TaskConfirm.preview);
		try {
			interpreter.run(new Frame(entry, 0, "", variables, Set.of()));
			// a preview stops before its first commit, which a draft confirmed preview has: said loudly if it ever does not
			return new DraftDecision(REPLAY_DECISION,
										"The replay ran to its end without reaching a commit, which a draft confirmed preview always has: " +
											"nothing was compared; run the task in preview to check what it would save",
										List.of());
		}
		catch (RunWaitsException e) {
			WaitKind kind = e.getWait().kind();
			if (kind != WaitKind.BOUNDARY) {
				return new DraftDecision(REPLAY_DECISION,
											"The replay waited (" + kind + ") before its first commit: run the task in preview to check what it " +
												"would save",
											List.of());
			}
			return compare(saved(span), caller.pending());
		}
		catch (StepFailedException | ExpressionFailedException | LimitReachedException | CleanupFailedException e) {
			return new DraftDecision(REPLAY_DECISION,
										"The replay with the session's values failed before its first commit (" + e.getMessage() +
											"): fix the draft, or run it in preview to see why",
										List.of());
		}
		finally {
			caller.cancelOpen();
		}
	}

	/**
	 * Says why a draft cannot be replayed, if it cannot.
	 *
	 * @param principal the agent; never {@code null}
	 * @param built the draft and its replay's parts; never {@code null}
	 * @return why, or {@code null} when it can be
	 */
	private static @Nullable String cannotReplay(@Nonnull AgentPrincipal principal, @Nonnull TaskDraftBuilder.Built built) {
		TaskDraft draft = built.draft();
		TaskMetaData task = draft.task();
		if (! draft.unresolved().isEmpty()) {
			return "it has steps to resolve";
		}
		if (task.getConfirm() != TaskConfirm.preview) {
			return "it is not confirmed preview, so a replay could not stop before it saves; check it by a run before you share it";
		}
		for (TaskInput input : task.getInputs()) {
			if (input.getType() == TaskInputType.content) {
				return "a file is among its inputs, and the session log keeps a file's hash, not its bytes";
			}
		}
		Customer customer = principal.user().getCustomer();
		if (! TaskValidator.validate(customer, customer.getModule(built.module()), task, TaskStore.saved).isEmpty()) {
			return "it would not save as it is (see its problem decisions)";
		}
		// a handler's action runs before the first commit; an action or a call commits, so a draft confirmed preview holds
		// none, but a call of a Java task, which cannot be scanned, is refused as well should one ever get here
		TaskScan scan = built.scan();
		if ((! scan.scanned()) || scan.handlerActions()) {
			return "its steps make a view's handlers run a server action (a set, select or zoomOut does), or call a Java task, " +
					"which a replay would run again and which may save; check it by a run in preview";
		}
		return null;
	}

	/**
	 * Returns what the session showed of each record its conversations' frames showed, in the order each was first
	 * shown: the values each call's answer showed, kept for the record of the frame the conversation's next call acted
	 * on (which is the answer's frame), the last call's for its own, with the values first shown; and the {@code set}
	 * and {@code attach} calls that acted on it, forgotten when the session discarded them. A {@code cancel} discards,
	 * as the engine does, the record of its frame and every record of the conversation entered since (all the changes
	 * of a list grid's record reached), and all the conversation's records when it is the conversation's last call (a
	 * cancel of its own record or of a zoomed row ends it); a {@code remove} discards the row's record. A row's record is
	 * the one the {@code add} that made it, or a {@code zoomIn} that named it, entered: entered again, it is the same
	 * record, showing its first visit's values as its first. An inline grid's cells are set on the parent's frame, so an inline row is no record of its
	 * own. A conversation's frames are a stack of records: a frame of the document of the record on top is that record;
	 * one of the document of any record under it returns to that record (a {@code zoomOut}); any other enters a new
	 * record (an {@code add} or {@code zoomIn} that zooms), so that each row added and filled is a record of its own,
	 * as a replay's rows are. Limit: a document that recurs on a conversation's zoom path (a row of the
	 * document of its parent, or of any record the path passed through) is taken for a return to the earlier record,
	 * so the two records' values are kept as one, and the replay's second record of the pair is compared with none.
	 *
	 * @param span the steps drafted; never {@code null}
	 * @return the records; never {@code null}
	 */
	static @Nonnull List<ShownRecord> saved(@Nonnull List<DraftStep> span) {
		ShownWalk walk = new ShownWalk();
		for (DraftStep step : span) {
			if ((step instanceof DraftCall call) && (call.refusal() == null)) {
				String conversation = call.conversation();
				if (conversation != null) {
					walk.take(call, conversation);
				}
			}
		}
		return walk.finish();
	}

	/**
	 * A record on a conversation's stack of frames, with where its conversation entered it last.
	 *
	 * @param shown the record; never {@code null}
	 * @param index its place among the conversation's visits, in the order its frames entered them
	 */
	private record Visit(@Nonnull ShownRecord shown, int index) {
	}

	/**
	 * The walk {@link #saved} makes of a span's answered calls, as its Javadoc says.
	 *
	 * <p>Threading: one walk, on one thread.
	 */
	private static final class ShownWalk {
		/** The records, in the order each was first shown. */
		private final List<ShownRecord> records = new ArrayList<>();
		/** Each conversation's stack of frames, the current on top. */
		private final Map<String, Deque<Visit>> frames = new HashMap<>();
		/** Each conversation's last call so far. */
		private final Map<String, DraftCall> previous = new LinkedHashMap<>();
		/** The record each row stands for, by the row's bizId. */
		private final Map<String, ShownRecord> rows = new HashMap<>();
		/** Each conversation's records, in the order its frames entered them (a record entered again, again). */
		private final Map<String, List<ShownRecord>> visits = new HashMap<>();

		/**
		 * Takes one answered call of a conversation: keeps what the previous call showed for the record of this call's
		 * frame, and what this call wrote or discarded.
		 *
		 * @param call the call; never {@code null}
		 * @param conversation its conversation's key; never {@code null}
		 */
		void take(@Nonnull DraftCall call, @Nonnull String conversation) {
			Deque<Visit> stack = frames.computeIfAbsent(conversation, k -> new ArrayDeque<>());
			List<ShownRecord> entered = visits.computeIfAbsent(conversation, k -> new ArrayList<>());
			DraftCall before = previous.put(conversation, call);
			String row = (before == null) ? null : enteredRow(before);
			int entries = entered.size();
			Visit visit = frameRecord(stack, call.module() + "." + call.document(), entered, (row == null) ? null : rows.get(row));
			ShownRecord shown = visit.shown();
			if (before != null) {
				shown(shown, before.changes());
			}
			if ((row != null) && (entered.size() > entries)) {
				rows.put(row, shown);
			}
			act(call, shown, entered.subList(visit.index(), entered.size()));
		}

		/**
		 * Keeps what a call wrote to the record of its frame, or forgets what it discarded: a {@code cancel} discards,
		 * as the engine does, the record and every record its conversation entered since; a {@code remove} discards
		 * its row's record.
		 *
		 * @param call the call; never {@code null}
		 * @param shown the record of its frame; never {@code null}
		 * @param since the record and the records its conversation entered since; never {@code null}
		 */
		private void act(@Nonnull DraftCall call, @Nonnull ShownRecord shown, @Nonnull List<ShownRecord> since) {
			String tool = call.tool();
			if (AgentToolNames.SET.equals(tool) || AgentToolNames.ATTACH.equals(tool)) {
				shown.writes().add(Integer.valueOf(call.sequence()));
			}
			else if (AgentToolNames.CANCEL.equals(tool)) {
				discard(since);
			}
			else if (AgentToolNames.REMOVE.equals(tool) && (call.arguments().get(AgentToolNames.ROW_KEY) instanceof String gone)) {
				ShownRecord removed = rows.get(gone);
				if (removed != null) {
					removed.writes().clear();
				}
			}
		}

		/**
		 * Keeps what each conversation's last call showed for the record of its own frame, discards all of a
		 * conversation whose last call is a {@code cancel} (of its own record, or of a zoomed row, which ends it), and
		 * returns the records.
		 *
		 * @return the records, in the order each was first shown; never {@code null}
		 */
		@Nonnull List<ShownRecord> finish() {
			for (Map.Entry<String, DraftCall> last : previous.entrySet()) {
				String conversation = last.getKey();
				DraftCall lastCall = last.getValue();
				Visit top = Objects.requireNonNull(Objects.requireNonNull(frames.get(conversation)).peek());
				shown(top.shown(), lastCall.changes());
				if (AgentToolNames.CANCEL.equals(lastCall.tool())) {
					discard(Objects.requireNonNull(visits.get(conversation)));
				}
			}
			return records;
		}

		/**
		 * Returns the visit of the record a conversation's frame shows, as {@link #saved} says, popping the records it
		 * returned from or pushing the one it entered: the record of the row the entering call named, entered before,
		 * else a new one.
		 *
		 * @param stack the conversation's frames, the current on top; never {@code null}
		 * @param document the frame's module and document; never {@code null}
		 * @param entered the conversation's visits, which receive a record entered; never {@code null}
		 * @param again the record of the row the entering call named, if one was entered before, else {@code null}
		 * @return the visit; never {@code null}
		 */
		private @Nonnull Visit frameRecord(@Nonnull Deque<Visit> stack,
											@Nonnull String document,
											@Nonnull List<ShownRecord> entered,
											@Nullable ShownRecord again) {
			int depth = 0;
			for (Visit candidate : stack) {
				if (candidate.shown().document().equals(document)) {
					for (int i = 0; i < depth; i++) {
						stack.pop();
					}
					return candidate;
				}
				depth++;
			}
			ShownRecord result = again;
			if ((result == null) || (! result.document().equals(document))) {
				result = new ShownRecord(document, new HashMap<>(), new HashMap<>(), new ArrayList<>());
				records.add(result);
			}
			Visit visit = new Visit(result, entered.size());
			stack.push(visit);
			entered.add(result);
			return visit;
		}

		/**
		 * Forgets the writes of records the session discarded.
		 *
		 * @param discarded the records; never {@code null}
		 */
		private static void discard(@Nonnull List<ShownRecord> discarded) {
			for (ShownRecord gone : discarded) {
				gone.writes().clear();
			}
		}

		/**
		 * Keeps what an answer showed of a record: its values, and its first values when it showed none before.
		 *
		 * @param shownRecord the record; never {@code null}
		 * @param changes the values the answer showed, by binding; never {@code null}
		 */
		private static void shown(@Nonnull ShownRecord shownRecord, @Nonnull Map<String, Object> changes) {
			Map<String, Object> values = shownRecord.values();
			if (values.isEmpty()) {
				shownRecord.first().putAll(changes);
			}
			values.putAll(changes);
		}

		/**
		 * Returns the row a call entered: the one an {@code add} made, or the one a {@code zoomIn} named.
		 *
		 * @param call the call whose answer entered a record; never {@code null}
		 * @return the row's bizId, or {@code null} when neither names one
		 */
		private static @Nullable String enteredRow(@Nonnull DraftCall call) {
			String tool = call.tool();
			if (AgentToolNames.ADD.equals(tool)) {
				for (Map<String, Object> row : call.rows()) {
					if (row.get(Bean.DOCUMENT_ID) instanceof String bizId) {
						return bizId;
					}
				}
			}
			else if (AgentToolNames.ZOOM_IN.equals(tool) && (call.arguments().get(AgentToolNames.ROW_KEY) instanceof String bizId)) {
				return bizId;
			}
			return null;
		}
	}

	/**
	 * What the session showed of one record.
	 *
	 * @param document the record's module and document, as {@code <module>.<document>}; never {@code null}
	 * @param values the values shown, by binding, the last of each; never {@code null}
	 * @param first the values first shown, by binding; never {@code null}
	 * @param writes the sequences of the {@code set} and {@code attach} calls that acted on it and were not discarded;
	 * 			never {@code null}
	 */
	record ShownRecord(@Nonnull String document,
						@Nonnull Map<String, Object> values,
						@Nonnull Map<String, Object> first,
						@Nonnull List<Integer> writes) {
	}

	/**
	 * One record a replay would save, from its pending changes.
	 *
	 * @param document the record's module and document, as {@code <module>.<document>}; never {@code null}
	 * @param name the record's document's name, for the bindings named; never {@code null}
	 * @param values the record's changed values, each its binding, from and to; never {@code null}
	 */
	private record Replayed(@Nonnull String document, @Nonnull String name, @Nonnull List<?> values) {
	}

	/**
	 * Compares what a replay would save with what the session showed, each record the session showed taken for one
	 * replayed record of the same document: first, every replayed record that some record showed all its compared
	 * values the same takes that record; then each other takes the record left that differs from it least, whose
	 * different values are reported. A replayed record with none left of a document the session showed records of is
	 * reported as one more than the session showed; a record whose writes survive ({@link ReplayComparison#written}) that no replayed
	 * record took, as one fewer. A replayed record of a document the session showed no value of is not
	 * compared, nor is a record the session showed no value of.
	 *
	 * @param saved what the session showed ({@link #saved}); never {@code null}
	 * @param pending the replay's pending changes ({@link TaskCaller#pending()}); never {@code null}
	 * @return the decision; never {@code null}
	 */
	static @Nonnull DraftDecision compare(@Nonnull List<ShownRecord> saved, @Nonnull List<Map<String, Object>> pending) {
		ReplayComparison comparison = new ReplayComparison(saved);
		comparison.compare(replayed(pending));
		return comparison.decision();
	}

	/**
	 * The comparison {@link #compare} makes, as its Javadoc says.
	 *
	 * <p>Threading: one comparison, on one thread.
	 */
	private static final class ReplayComparison {
		/** The records the session showed values of not yet taken by a replayed record. */
		private final List<ShownRecord> left = new ArrayList<>();
		/** The documents the session showed values of records of, by module and document. */
		private final Set<String> shownDocuments = new HashSet<>();
		/** What differs, as the decision lists it. */
		private final List<String> differ = new ArrayList<>();
		/** The replayed records of each document more than the session showed, by the document's name. */
		private final Map<String, Integer> more = new LinkedHashMap<>();
		/** How many values were compared. */
		private int compared = 0;

		/**
		 * Makes a comparison with what the session showed.
		 *
		 * @param saved what the session showed ({@link #saved}); never {@code null}
		 */
		ReplayComparison(@Nonnull List<ShownRecord> saved) {
			// a record the session showed no value of (a step it never saw answered) has nothing to compare
			for (ShownRecord shown : saved) {
				if (! shown.values().isEmpty()) {
					left.add(shown);
					shownDocuments.add(shown.document());
				}
			}
		}

		/**
		 * Compares the replayed records: exact matches first, so that a record that differs never takes the one
		 * another replayed record matched; then the rest, each with the record left that differs from it least.
		 *
		 * @param replayed the replayed records ({@link #replayed}); never {@code null}
		 */
		void compare(@Nonnull List<Replayed> replayed) {
			List<Replayed> unmatched = new ArrayList<>();
			for (Replayed replayedRecord : replayed) {
				int count = exact(left, replayedRecord);
				if (count > 0) {
					compared += count;
				}
				else {
					unmatched.add(replayedRecord);
				}
			}
			for (Replayed replayedRecord : unmatched) {
				closest(replayedRecord);
			}
		}

		/**
		 * Takes the record left of a replayed record's document that differs from it least (the first on a tie), and
		 * notes its different values; or notes the replayed record as one more, when no record of a document the
		 * session showed is left.
		 *
		 * @param replayedRecord the replayed record; never {@code null}
		 */
		private void closest(@Nonnull Replayed replayedRecord) {
			ShownRecord closest = null;
			List<String> different = List.of();
			int count = 0;
			boolean anyLeft = false;
			String document = replayedRecord.document();
			List<?> values = replayedRecord.values();
			for (ShownRecord candidate : left) {
				if (candidate.document().equals(document)) {
					anyLeft = true;
					List<String> bindings = new ArrayList<>();
					int n = differ(candidate.values(), values, bindings);
					if ((n > 0) && ((closest == null) || (bindings.size() < different.size()))) {
						closest = candidate;
						different = bindings;
						count = n;
					}
				}
			}
			String name = replayedRecord.name();
			if (closest != null) {
				left.remove(closest);
				compared += count;
				for (String binding : different) {
					differ.add(name + "." + binding + " differently");
				}
			}
			else if ((! anyLeft) && shownDocuments.contains(document)) {
				more.merge(name, Integer.valueOf(1), Integer::sum);
			}
		}

		/**
		 * Returns the decision: what differs, with the records more and fewer, else the values that are the same, else
		 * that there was nothing to compare.
		 *
		 * @return the decision; never {@code null}
		 */
		@Nonnull DraftDecision decision() {
			Map<String, Integer> fewer = new LinkedHashMap<>();
			for (ShownRecord untaken : left) {
				if (written(untaken)) {
					String document = untaken.document();
					fewer.merge(document.substring(document.indexOf('.') + 1), Integer.valueOf(1), Integer::sum);
				}
			}
			more.forEach((name, n) -> differ.add(n + " " + name + " more than the session showed"));
			fewer.forEach((name, n) -> differ.add(n + " " + name + " fewer than the session wrote"));
			if (! differ.isEmpty()) {
				return new DraftDecision(REPLAY_DECISION,
											"A preview replay with the session's values would not save what the session showed: " +
												String.join(", ", differ) + ": check the steps that set them, as a value may come from what " +
												"the session saw rather than what it typed",
											List.of());
			}
			if (compared == 0) {
				return new DraftDecision(REPLAY_DECISION,
											"The replay with the session's values stopped before its first commit, but changed no value the " +
												"session showed, so there was nothing to compare: run the task in preview to check what it would save",
											List.of());
			}
			return new DraftDecision(REPLAY_DECISION,
										"A preview replay with the session's values would save the same " + compared + " value" +
											((compared == 1) ? "" : "s") + " as the session showed",
										List.of());
		}

		/**
		 * Indicates whether the session's writes to a record survive: a {@code set} or {@code attach} acted on it, not
		 * discarded, and a value it last showed differs from the one it first showed.
		 *
		 * @param shownRecord the record; never {@code null}
		 * @return {@code true} if they do
		 */
		private static boolean written(@Nonnull ShownRecord shownRecord) {
			if (shownRecord.writes().isEmpty()) {
				return false;
			}
			Map<String, Object> first = shownRecord.first();
			for (Map.Entry<String, Object> value : shownRecord.values().entrySet()) {
				String binding = value.getKey();
				if ((! first.containsKey(binding)) || (! same(first.get(binding), value.getValue()))) {
					return true;
				}
			}
			return false;
		}

		/**
		 * Takes the first record left of a replayed record's document that showed all its compared values the same.
		 *
		 * @param left the records the session showed not yet taken; never {@code null}, and taken from
		 * @param replayedRecord the replayed record; never {@code null}
		 * @return how many values were compared, or 0 when none matched
		 */
		private static int exact(@Nonnull List<ShownRecord> left, @Nonnull Replayed replayedRecord) {
			String document = replayedRecord.document();
			List<?> values = replayedRecord.values();
			for (ShownRecord shown : left) {
				if (shown.document().equals(document)) {
					List<String> bindings = new ArrayList<>();
					int n = differ(shown.values(), values, bindings);
					if ((n > 0) && bindings.isEmpty()) {
						left.remove(shown);
						return n;
					}
				}
			}
			return 0;
		}

		/**
		 * Compares one record's changed values with what the session showed of a record.
		 *
		 * @param shown what the session showed, by binding; never {@code null}
		 * @param values the record's changed values, each its binding, from and to; never {@code null}
		 * @param different receives each binding that differs; never {@code null}
		 * @return how many values were compared
		 */
		private static int differ(@Nonnull Map<String, Object> shown, @Nonnull List<?> values, @Nonnull List<String> different) {
			int result = 0;
			for (Object item : values) {
				if ((item instanceof Map<?, ?> value) && (value.get(AgentToolNames.BINDING_KEY) instanceof String binding) && shown.containsKey(binding)) {
					result++;
					if (! same(shown.get(binding), value.get(AgentToolNames.TO_KEY))) {
						different.add(binding);
					}
				}
			}
			return result;
		}
	}

	/**
	 * Returns the records a replay would save that have changed values, in the order its pending changes list them.
	 *
	 * @param pending the replay's pending changes ({@link TaskCaller#pending()}); never {@code null}
	 * @return the records; never {@code null}
	 */
	private static @Nonnull List<Replayed> replayed(@Nonnull List<Map<String, Object>> pending) {
		List<Replayed> result = new ArrayList<>();
		for (Map<String, Object> conversation : pending) {
			if (conversation.get(AgentToolNames.CHANGES_KEY) instanceof List<?> changes) {
				for (Object change : changes) {
					if ((change instanceof Map<?, ?> bean) && (bean.get(AgentToolNames.VALUES_KEY) instanceof List<?> values)) {
						String name = String.valueOf(bean.get(AgentToolNames.DOCUMENT_KEY));
						result.add(new Replayed(bean.get(AgentToolNames.MODULE_KEY) + "." + name, name, values));
					}
				}
			}
		}
		return result;
	}

	/**
	 * Indicates whether two values as the tools write them are the same: numbers by value, anything else by equality.
	 *
	 * @param one a value, or {@code null}
	 * @param other a value, or {@code null}
	 * @return {@code true} if they are
	 */
	static boolean same(@Nullable Object one, @Nullable Object other) {
		if ((one instanceof Number first) && (other instanceof Number second)) {
			return new BigDecimal(first.toString()).compareTo(new BigDecimal(second.toString())) == 0;
		}
		return Objects.equals(one, other);
	}

	/**
	 * Answers a draft as {@value AgentToolNames#DRAFT_TASK}'s output schema gives it.
	 *
	 * @param draft the draft; never {@code null}
	 * @param decisions its decisions, with the replay's; never {@code null}
	 * @return the answer; never {@code null}
	 */
	private static @Nonnull Map<String, Object> answer(@Nonnull TaskDraft draft, @Nonnull List<DraftDecision> decisions) {
		List<Map<String, Object>> decided = new ArrayList<>(decisions.size());
		for (DraftDecision decision : decisions) {
			Map<String, Object> item = new LinkedHashMap<>(4);
			item.put(AgentToolNames.CODE_KEY, decision.code());
			item.put(AgentToolNames.MESSAGE_KEY, decision.message());
			item.put(AgentToolNames.CALLS_KEY, decision.calls());
			decided.add(item);
		}
		List<Map<String, Object>> unresolved = new ArrayList<>();
		for (DraftUnresolved step : draft.unresolved()) {
			Map<String, Object> item = new LinkedHashMap<>(4);
			item.put(DefaultTaskRunner.STEP_KEY, step.step());
			item.put(AgentToolNames.REASON_KEY, step.reason());
			item.put(AgentToolNames.CALLS_KEY, List.of(Integer.valueOf(step.sequence())));
			unresolved.add(item);
		}
		Map<String, Object> result = new LinkedHashMap<>(4);
		result.put(AgentToolNames.XML_KEY, draft.xml());
		result.put(AgentToolNames.DECISIONS_KEY, decided);
		result.put(AgentToolNames.UNRESOLVED_KEY, unresolved);
		return result;
	}
}
