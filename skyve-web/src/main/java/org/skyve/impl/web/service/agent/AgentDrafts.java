package org.skyve.impl.web.service.agent;

import java.math.BigDecimal;
import java.util.ArrayList;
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
	 * Returns what the session's last observation of each document's records showed: the values each call's answer
	 * showed, kept for the frame the conversation's next call acted on (which is the answer's frame), the last call's
	 * for its own.
	 *
	 * @param span the steps drafted; never {@code null}
	 * @return the values, by module and document, then by binding; never {@code null}
	 */
	static @Nonnull Map<String, Map<String, Object>> saved(@Nonnull List<DraftStep> span) {
		Map<String, Map<String, Object>> result = new LinkedHashMap<>();
		Map<String, DraftCall> previous = new LinkedHashMap<>();
		for (DraftStep step : span) {
			if ((step instanceof DraftCall call) && (call.refusal() == null)) {
				String conversation = call.conversation();
				DraftCall before = (conversation == null) ? null : previous.put(conversation, call);
				if (before != null) {
					result.computeIfAbsent(call.module() + "." + call.document(), k -> new HashMap<>()).putAll(before.changes());
				}
			}
		}
		for (DraftCall call : previous.values()) {
			result.computeIfAbsent(call.module() + "." + call.document(), k -> new HashMap<>()).putAll(call.changes());
		}
		return result;
	}

	/**
	 * Compares what a replay would save with what the session last showed: each value of a record the replay changes
	 * that the session showed for a record of the same document.
	 *
	 * @param saved what the session showed, by module and document ({@link #saved}); never {@code null}
	 * @param pending the replay's pending changes ({@link TaskCaller#pending()}); never {@code null}
	 * @return the decision; never {@code null}
	 */
	static @Nonnull DraftDecision compare(@Nonnull Map<String, Map<String, Object>> saved, @Nonnull List<Map<String, Object>> pending) {
		List<String> differ = new ArrayList<>();
		int compared = 0;
		for (Map<String, Object> conversation : pending) {
			if (conversation.get(AgentToolNames.CHANGES_KEY) instanceof List<?> changes) {
				compared += changes(saved, changes, differ);
			}
		}
		if (compared == 0) {
			return new DraftDecision(REPLAY_DECISION,
										"The replay with the session's values stopped before its first commit, but changed no value the session " +
											"showed, so there was nothing to compare: run the task in preview to check what it would save",
										List.of());
		}
		if (differ.isEmpty()) {
			return new DraftDecision(REPLAY_DECISION,
										"A preview replay with the session's values would save the same " + compared + " value" +
											((compared == 1) ? "" : "s") + " as the session showed",
										List.of());
		}
		return new DraftDecision(REPLAY_DECISION,
									"A preview replay with the session's values would save " + String.join(", ", differ) +
										" differently from what the session showed: check the steps that set them, as a value may come from " +
										"what the session saw rather than what it typed",
									List.of());
	}

	/**
	 * Compares one conversation's pending changes with what the session showed.
	 *
	 * @param saved what the session showed, by module and document ({@link #saved}); never {@code null}
	 * @param changes the conversation's pending changes, each a record's; never {@code null}
	 * @param differ receives each binding that differs, with its document; never {@code null}
	 * @return how many values were compared
	 */
	private static int changes(@Nonnull Map<String, Map<String, Object>> saved, @Nonnull List<?> changes, @Nonnull List<String> differ) {
		int result = 0;
		for (Object change : changes) {
			if (change instanceof Map<?, ?> bean) {
				Object document = bean.get(AgentToolNames.DOCUMENT_KEY);
				Map<String, Object> shown = saved.get(bean.get(AgentToolNames.MODULE_KEY) + "." + document);
				if ((shown != null) && (bean.get(AgentToolNames.VALUES_KEY) instanceof List<?> values)) {
					result += differ(document, shown, values, differ);
				}
			}
		}
		return result;
	}

	/**
	 * Compares one record's changed values with what the session showed.
	 *
	 * @param document the record's document, for the bindings named
	 * @param shown what the session showed, by binding; never {@code null}
	 * @param values the record's changed values, each its binding, from and to; never {@code null}
	 * @param differ receives each binding that differs, with its document; never {@code null}
	 * @return how many values were compared
	 */
	private static int differ(@Nullable Object document, @Nonnull Map<String, Object> shown, @Nonnull List<?> values, @Nonnull List<String> differ) {
		int result = 0;
		for (Object item : values) {
			if ((item instanceof Map<?, ?> value) && (value.get(AgentToolNames.BINDING_KEY) instanceof String binding) && shown.containsKey(binding)) {
				result++;
				if (! same(shown.get(binding), value.get(AgentToolNames.TO_KEY))) {
					differ.add(document + "." + binding);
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
