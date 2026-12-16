package org.skyve.impl.web.service.agent;

import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Base64;
import java.util.Collections;
import java.util.Deque;
import java.util.HashMap;
import java.util.HashSet;
import java.util.Iterator;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentPrincipal;
import org.skyve.domain.Bean;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.service.agent.draft.DraftCall;
import org.skyve.impl.web.service.agent.draft.DraftStep;
import org.skyve.impl.web.service.agent.draft.DraftUnresolved;
import org.skyve.util.logging.SkyveLoggerFactory;
import org.slf4j.Logger;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The session log (P19, decision 126): every call through {@code DefaultAgentService.gate}, kept in node memory per
 * principal key, bounded and expiring with the agent conversations, never persisted or logged, and read only by the
 * key that made it, so that {@value AgentToolNames#DRAFT_TASK} can draft a task from what an agent did.
 *
 * <p>Each call is kept as a {@link DraftCall} (R5.1.4): its sequence, the conversation it acted in (the key, never the
 * bizId part of its web id) and the one that conversation was opened from, the module and document it acted on (the
 * frame's before the call; for an {@code open}, the one it opened), its tool and arguments, its refusal, the person's
 * confirmation or answer it carried, and what its answer showed: every field of a frame it
 * entered, else the fields whose value its answer changed (diffed against the last observation kept for the
 * conversation), the text a lookup then showed, and the rows its answer offered or made. A file's bytes are never
 * kept: every {@value AgentToolNames#BASE64_KEY} beside a {@code fileName} in an answered call's arguments (an
 * {@code attach}'s file, a content input of a {@code runTask}) becomes its {@code size} and {@value AgentContent#SHA256_KEY},
 * worked out before the log's lock is taken; one that does not decode makes the call a step that says so. A refused
 * call keeps only the arguments that are never data ({@link #STRUCTURAL_KEYS}, at any depth), and a refused surfaced
 * task's call none, so that a value the tools refused (a {@code secret} field's, decision 73) is never kept; the tools
 * never show a {@code secret} value, so no answer brings one. Which values are {@code personal} or stricter is read
 * from metadata by the draft builder, which never makes one a constant.
 *
 * <p>Bounds: at most {@value #MAX_ENTRIES} calls a key and {@value #MAX_KEY_CHARACTERS} characters of text in them
 * all, the oldest dropped first (a draft whose span lost calls so is given a {@link DraftUnresolved} that says so, in
 * their place: {@link Kept}); at most {@value #MAX_ENTRY_CHARACTERS} characters of text in one call (its arguments
 * and what its answer showed), past which its rows are dropped and, if that is not enough, the call is kept as a
 * {@link DraftUnresolved} that says so, with its conversation beside it, as is a call whose arguments nest deeper than
 * {@value #MAX_DEPTH}, or one the log failed to keep; the last observations of at most {@value #MAX_CONVERSATIONS}
 * conversations a key, for the diffs, each of at most {@value #MAX_ENTRY_CHARACTERS} characters (a larger one is not
 * kept, so that the next observation's every field counts as changed). There is no bound across keys but the idle
 * expiry.
 *
 * <p>A task run's own calls take no place in the log: no draft holds them, as the {@code runTask} or surfaced tool's
 * call that made the run stands for them, so they would only push out the agent's own calls. Their observations are
 * still diffed, so that a conversation the run left open and the agent goes on with by hand is diffed against what the
 * run last saw. The calls of {@value AgentToolNames#DRAFT_TASK}'s own preview replay leave nothing at all
 * ({@link AgentDrafts#isReplay}), so that drafting again never changes what is drafted. A
 * key's log is forgotten once it has been idle as long
 * as an agent conversation may be ({@link UtilImpl#AGENT_CONVERSATION_CACHE}'s time to idle), by the next call of any
 * key, so that no key's log outlives its conversations. Revoking a token does not clear its log: a revoked token cannot
 * call {@value AgentToolNames#DRAFT_TASK} again, and its log is forgotten when it is idle.
 *
 * <p>Node-local, as the conversations are: in a cluster, {@code /mcp} needs affinity by its {@code Authorization}
 * header, and a restart forgets every log.
 *
 * <p>Threading: thread-safe; calls of one principal key can arrive on several request threads. Every method holds the
 * store's lock ({@link #SESSIONS}) while it reads or changes it.
 */
final class AgentSessionLog {
	/** The most calls a principal key's log keeps; the oldest is dropped for a newer one. */
	static final int MAX_ENTRIES = 500;
	/**
	 * The most characters of text a principal key's calls keep in all, counted as one call's are against
	 * {@link #MAX_ENTRY_CHARACTERS}; the oldest calls are dropped for a newer one.
	 */
	static final int MAX_KEY_CHARACTERS = 4 * 1024 * 1024;
	/**
	 * The most characters of text one call keeps, in its arguments and what its answer showed: as much as an MCP
	 * request without a file may carry, which a {@code set} of {@value AgentToolNames#MAX_SET_VALUES} values fits in.
	 */
	static final int MAX_ENTRY_CHARACTERS = 64 * 1024;
	/** The most conversations whose last observation a key's log keeps, for the diffs. */
	static final int MAX_CONVERSATIONS = 2 * AgentConversations.MAX_PER_PRINCIPAL;
	/** The most levels of maps and lists a call's arguments are kept with: an agent's call never needs more. */
	static final int MAX_DEPTH = 32;

	/**
	 * The arguments a refused call keeps, at any depth, as they are never data: what a call acted on and how, never what
	 * it sent. Every other argument is removed, so that no value a tool refused is kept, whatever its name.
	 */
	static final Set<String> STRUCTURAL_KEYS = Set.of(AgentToolNames.CONVERSATION_KEY,
														AgentToolNames.MODULE_KEY,
														AgentToolNames.DOCUMENT_KEY,
														AgentToolNames.QUERY_KEY,
														AgentToolNames.BINDING_KEY,
														AgentToolNames.GRID_KEY,
														AgentToolNames.ROW_KEY,
														AgentToolNames.VALUES_KEY,
														AgentToolNames.NAME_KEY,
														AgentToolNames.OP_KEY,
														AgentToolNames.DIRECTION_KEY,
														AgentToolNames.ID_KEY,
														AgentToolNames.CODE_KEY,
														AgentToolNames.CONFIRMED_KEY,
														AgentToolNames.TASK_KEY,
														AgentToolNames.START_KEY,
														AgentToolNames.LIMIT_KEY,
														AgentToolNames.OFFSET_KEY,
														AgentToolNames.RUN_KEY,
														AgentToolNames.COMMIT_KEY);

	/** The logger: one line for a call that could not be kept, never with a value. */
	private static final Logger LOGGER = SkyveLoggerFactory.getLogger(AgentSessionLog.class);
	/** Each principal key's log; guarded by itself, as are the logs. */
	private static final Map<String, Session> SESSIONS = new HashMap<>();

	/**
	 * What a principal key's log keeps, read in one go: its calls, and what it dropped of them that a draft's span may
	 * have needed, each as the step a draft is given in place of the calls dropped.
	 *
	 * <p>Threading: immutable once made: its maps and list are copied as it is made.
	 *
	 * @param steps the calls kept, oldest first; never {@code null}
	 * @param unresolvedIn the conversation of each step kept as unresolved (a call too large or too deep to keep) that
	 * 			named one, by its sequence, so that a span takes only its own; never {@code null}
	 * @param dropped for each conversation some of whose calls were dropped and that a kept call still names (as its own
	 * 			or as the one it was opened from), a step standing for the last of them; never {@code null}
	 * @param droppedLoose a step standing for the last dropped call that named no conversation, or {@code null} for none
	 * @param droppedAtHead a step standing for the last call dropped, if it named no conversation, else {@code null}: a
	 * 			span that starts with the first call kept would have started with it
	 */
	record Kept(@Nonnull List<DraftStep> steps,
				@Nonnull Map<Integer, String> unresolvedIn,
				@Nonnull Map<String, DraftUnresolved> dropped,
				@Nullable DraftUnresolved droppedLoose,
				@Nullable DraftUnresolved droppedAtHead) {
		/**
		 * Copies the maps and list, so that what the log goes on to keep or drop never changes what was read.
		 *
		 * @param steps the calls kept, oldest first; never {@code null}
		 * @param unresolvedIn the conversation of each step kept as unresolved, by its sequence; never {@code null}
		 * @param dropped a step standing for the dropped calls of each conversation; never {@code null}
		 * @param droppedLoose a step standing for the last dropped call that named no conversation, or {@code null}
		 * @param droppedAtHead a step standing for the last call dropped, if it named no conversation, or {@code null}
		 */
		Kept {
			steps = List.copyOf(steps);
			unresolvedIn = Map.copyOf(unresolvedIn);
			dropped = Map.copyOf(dropped);
		}
	}

	/**
	 * One call a log keeps, with the characters of text it holds ({@link #characters(DraftStep)}) and its conversation,
	 * which a step kept as unresolved does not carry itself.
	 *
	 * @param step the call; never {@code null}
	 * @param characters its characters of text
	 * @param conversation the key of the conversation the call acted in or answered, or {@code null} for none
	 */
	private record Entry(@Nonnull DraftStep step, long characters, @Nullable String conversation) {
	}

	/**
	 * What {@link #sent} worked out of a call's arguments before the log's lock is taken.
	 *
	 * @param copy the arguments copied, each file's base64 replaced by its size and SHA-256, for an answered call;
	 * 			{@code null} for a refused call, or one the log cannot keep
	 * @param unkept why the log cannot keep the call, or {@code null} if it can
	 */
	private record Sent(@Nullable Map<String, Object> copy, @Nullable String unkept) {
	}

	/**
	 * One principal key's log.
	 */
	private static final class Session {
		/** The calls, oldest first. */
		private final Deque<Entry> entries = new ArrayDeque<>();
		/** The characters of text the calls hold in all. */
		private long characters;
		/** What {@link Kept#dropped()} gives, by conversation. */
		private final Map<String, DraftUnresolved> dropped = new HashMap<>();
		/** What {@link Kept#droppedLoose()} gives, or {@code null}. */
		private DraftUnresolved droppedLoose;
		/** What {@link Kept#droppedAtHead()} gives, or {@code null}. */
		private DraftUnresolved droppedAtHead;
		/** The last observation of each conversation, least recently used first. */
		private final Map<String, Seen> seen = new LinkedHashMap<>(16, 0.75f, true) {
			private static final long serialVersionUID = 1L;

			/**
			 * Forgets the least recently used conversation past {@value AgentSessionLog#MAX_CONVERSATIONS}.
			 */
			@Override
			protected boolean removeEldestEntry(Map.Entry<String, Seen> eldest) {
				return size() > MAX_CONVERSATIONS;
			}
		};
		/** The sequence of the last call kept. */
		private int sequence;
		/** When the key last called, in epoch milliseconds. */
		private long used;
	}

	/**
	 * What the log last saw of a conversation.
	 */
	private static final class Seen {
		/** The frame its last observation showed (document, bizId and zoom), or {@code null} for none yet. */
		private String frame;
		/** The fields its last observation showed, by binding. */
		private Map<String, Object> fields = Map.of();
		/** The bizIds of the rows each grid of its last observation showed, by binding and by name. */
		private Map<String, Set<String>> gridRows = Map.of();
		/** The module of the document of its last observation. */
		private String module;
		/** The document of its last observation. */
		private String document;
		/** The key of the conversation it was opened from, or {@code null}. */
		private String openedFrom;
	}

	/**
	 * Prevents instances: the log is static.
	 */
	private AgentSessionLog() {
	}

	/**
	 * Keeps one call of the gate in its principal key's log: called by {@code DefaultAgentService.gate} after the call
	 * has answered, for every tool, refused calls and a task run's own calls included (a run's calls only feed the
	 * diffs of what the agent saw, as {@link #keep} says).
	 *
	 * <p>It never throws: it runs after the call has answered (and may have committed), outside the gate's {@code try},
	 * so an exception here would replace the call's answer. A call it fails to keep is logged in one line naming no
	 * value and kept as a step that says so, so that a draft names the gap. A call that fails with an exception the
	 * gate does not answer leaves the gate before this is called, and leaves no entry.
	 *
	 * @param principal the agent that called; never {@code null}
	 * @param tool the tool called; never {@code null}
	 * @param arguments the call's arguments, as the agent sent them; never {@code null}
	 * @param reply the person's confirmation or answer the call carried, or {@code null} for a plain call
	 * @param answer the call's answer or refusal; {@code null} keeps nothing (the gate always gives one)
	 */
	static void recordCall(@Nonnull AgentPrincipal principal,
							@Nonnull String tool,
							@Nonnull Map<String, Object> arguments,
							@Nullable DefaultAgentService.Reply reply,
							@Nullable AgentAnswer answer) {
		try {
			keep(principal, tool, arguments, reply, answer, System.currentTimeMillis());
		}
		catch (RuntimeException e) {
			// one line, naming no value: the exception's class only, as its message may hold one
			LOGGER.warn("The session log could not keep a call: {}", e.getClass().getName());
		}
	}

	/**
	 * Keeps one call, as {@link #recordCall} does, at a time, after forgetting every log that has been idle too long. A
	 * task run's own call only feeds the diffs of what the agent saw, and a call of draftTask's own replay leaves
	 * nothing.
	 *
	 * @param principal the agent that called; never {@code null}
	 * @param tool the tool called; never {@code null}
	 * @param arguments the call's arguments; never {@code null}
	 * @param reply the person's confirmation or answer the call carried, or {@code null}
	 * @param answer the call's answer or refusal, or {@code null}, which keeps nothing
	 * @param now the time, in epoch milliseconds
	 */
	static void keep(@Nonnull AgentPrincipal principal,
						@Nonnull String tool,
						@Nonnull Map<String, Object> arguments,
						@Nullable DefaultAgentService.Reply reply,
						@Nullable AgentAnswer answer,
						long now) {
		forget(now);
		if (answer == null) {
			return;
		}
		String principalKey = principal.key();
		String taskRun = principal.taskRun();
		if (taskRun != null) {
			if (! AgentDrafts.isReplay(taskRun)) {
				synchronized (SESSIONS) {
					Session session = SESSIONS.computeIfAbsent(principalKey, k -> new Session());
					session.used = now;
					observeRun(session, arguments, answer);
				}
			}
			return;
		}
		// outside the lock, so that decoding and hashing a large file holds up no other key's call
		Sent sent;
		try {
			sent = sent(arguments, answer);
		}
		catch (RuntimeException e) {
			sent = new Sent(null, couldNotKeep(e));
		}
		// best effort, so that a call whose step cannot be kept stays in its conversation's draft and out of any other's
		String conversation;
		try {
			conversation = conversation(arguments, answer.result());
		}
		catch (@SuppressWarnings("unused") RuntimeException e) {
			conversation = null;
		}
		synchronized (SESSIONS) {
			Session session = SESSIONS.computeIfAbsent(principalKey, k -> new Session());
			session.used = now;
			int sequence = ++session.sequence;
			Entry entry;
			try {
				entry = step(session, sequence, tool, arguments, sent, reply, answer);
			}
			catch (RuntimeException e) {
				entry = unkept(sequence, conversation, tool, couldNotKeep(e));
			}
			Deque<Entry> entries = session.entries;
			entries.addLast(entry);
			session.characters += entry.characters();
			boolean dropped = false;
			// one call is within MAX_ENTRY_CHARACTERS, far below the key's bound, so the new call is never dropped
			while ((entries.size() > MAX_ENTRIES) || (session.characters > MAX_KEY_CHARACTERS)) {
				drop(session, entries.removeFirst());
				dropped = true;
			}
			if (dropped) {
				forgetDropped(session);
			}
		}
	}

	/**
	 * Logs, in one line naming no value, that the log failed to keep a call, and returns the reason the step kept in its
	 * place gives, so that a draft says a call is missing rather than silently lacking it.
	 *
	 * @param e what failed; never {@code null}
	 * @return the reason; never {@code null}
	 */
	private static @Nonnull String couldNotKeep(@Nonnull RuntimeException e) {
		// the exception's class only, as its message may hold a value
		String failure = e.getClass().getName();
		LOGGER.warn("The session log could not keep a call: {}", failure);
		return "The session log could not keep this call (" + failure + "): write the step it took";
	}

	/**
	 * Diffs what a task run's own call showed against the last observation of its conversation and keeps it as the
	 * last, for the agent's own calls that may go on in that conversation; the call itself is not kept.
	 *
	 * @param session the key's log, whose lock is held; never {@code null}
	 * @param arguments the call's arguments; never {@code null}
	 * @param answer the call's answer or refusal; never {@code null}
	 */
	private static void observeRun(@Nonnull Session session, @Nonnull Map<String, Object> arguments, @Nonnull AgentAnswer answer) {
		Map<String, Object> result = answer.result();
		if (result != null) {
			String answered = conversationKey(result.get(AgentToolNames.CONVERSATION_KEY));
			if ((answered != null) && (result.get(AgentToolNames.FIELDS_KEY) instanceof List<?> fields)) {
				observed(session, answered, conversationKey(arguments.get(AgentToolNames.CONVERSATION_KEY)), result, fields,
							new LinkedHashMap<>(), new LinkedHashMap<>());
			}
		}
	}

	/**
	 * Works out, before the log's lock is taken, whether the log can keep a call's arguments and, for an answered call,
	 * copies them with each file's base64 decoded and hashed.
	 *
	 * @param arguments the call's arguments; never {@code null}
	 * @param answer the call's answer or refusal; never {@code null}
	 * @return what was worked out; never {@code null}
	 */
	private static @Nonnull Sent sent(@Nonnull Map<String, Object> arguments, @Nonnull AgentAnswer answer) {
		// before anything recurses through the arguments
		if (deeper(arguments, MAX_DEPTH)) {
			return new Sent(null, "The call's arguments nested deeper than the session log keeps (" + MAX_DEPTH + " levels)");
		}
		if (answer.result() == null) {
			// a refused call keeps only what is never data, and never decodes a file
			return new Sent(null, null);
		}
		try {
			return new Sent(copy(arguments), null);
		}
		catch (@SuppressWarnings("unused") IllegalArgumentException e) {
			return new Sent(null, "A file the call sent was not base64: the session log keeps a file only as its size and SHA-256");
		}
	}

	/**
	 * Notes a call dropped from a log: the step a draft's span is given in place of it and the calls before it, under
	 * its conversation, or as the last that named none. A {@value AgentToolNames#DRAFT_TASK} call is noted for nothing,
	 * as no span holds one.
	 *
	 * @param session the key's log; never {@code null}
	 * @param entry the call dropped; never {@code null}
	 */
	private static void drop(@Nonnull Session session, @Nonnull Entry entry) {
		session.characters -= entry.characters();
		DraftStep step = entry.step();
		String tool = (step instanceof DraftCall call) ? call.tool() : ((DraftUnresolved) step).step();
		if (AgentToolNames.DRAFT_TASK.equals(tool)) {
			return;
		}
		String conversation = entry.conversation();
		DraftUnresolved gap = new DraftUnresolved(step.sequence(),
													tool,
													"The session log dropped this call and the session's calls before it, to keep within its bounds (" +
														MAX_ENTRIES + " calls and " + MAX_KEY_CHARACTERS +
														" characters of text a key): write the steps they took");
		if (conversation == null) {
			session.droppedLoose = gap;
			session.droppedAtHead = gap;
		}
		else {
			session.dropped.put(conversation, gap);
			session.droppedAtHead = null;
		}
	}

	/**
	 * Forgets the dropped calls of the conversations no kept call names, as its own or as the one it was opened from:
	 * no span can hold them, as every span is made of kept calls.
	 *
	 * @param session the key's log; never {@code null}
	 */
	private static void forgetDropped(@Nonnull Session session) {
		Set<String> named = new HashSet<>();
		for (Entry entry : session.entries) {
			named.add(entry.conversation());
			if (entry.step() instanceof DraftCall call) {
				named.add(call.openedFrom());
			}
		}
		session.dropped.keySet().retainAll(named);
	}

	/**
	 * Returns what a principal key's log keeps, if it is still kept: its calls and what it dropped of them that a span
	 * may have needed; read only for the key that made it.
	 *
	 * @param principalKey the key; never {@code null}
	 * @param now the time, in epoch milliseconds
	 * @return a copy; with no calls for a key with none, or whose log was forgotten; never {@code null}
	 */
	static @Nonnull Kept kept(@Nonnull String principalKey, long now) {
		forget(now);
		synchronized (SESSIONS) {
			Session session = SESSIONS.get(principalKey);
			if (session == null) {
				return new Kept(List.of(), Map.of(), Map.of(), null, null);
			}
			List<DraftStep> steps = new ArrayList<>(session.entries.size());
			Map<Integer, String> unresolvedIn = new HashMap<>();
			for (Entry entry : session.entries) {
				DraftStep step = entry.step();
				steps.add(step);
				String conversation = entry.conversation();
				if ((step instanceof DraftUnresolved) && (conversation != null)) {
					unresolvedIn.put(Integer.valueOf(step.sequence()), conversation);
				}
			}
			return new Kept(steps,
							unresolvedIn,
							session.dropped,
							session.droppedLoose,
							session.droppedAtHead);
		}
	}

	/**
	 * Forgets every log idle for as long as an agent conversation may be, or longer.
	 *
	 * @param now the time, in epoch milliseconds
	 */
	static void forget(long now) {
		long idle = idleMillis();
		if (idle <= 0L) {
			return;
		}
		synchronized (SESSIONS) {
			Iterator<Session> sessions = SESSIONS.values().iterator();
			while (sessions.hasNext()) {
				if (sessions.next().used + idle <= now) {
					sessions.remove();
				}
			}
		}
	}

	/**
	 * Returns how long a log is kept idle: the agent conversation cache's time to idle, so that the log expires with
	 * the conversations (decision 71).
	 *
	 * @return the milliseconds; 0 when the cache's entries do not expire, and then neither do the logs
	 * @throws NullPointerException if the agent conversation cache is not configured, which start-up requires
	 */
	static long idleMillis() {
		return Objects.requireNonNull(UtilImpl.AGENT_CONVERSATION_CACHE, "The agent conversation cache's configuration").getExpiryInMinutes() *
				60_000L;
	}

	/**
	 * Works out what the log keeps of one call, and what it now knows of the conversation the call answered.
	 *
	 * @param session the key's log, whose lock is held; never {@code null}
	 * @param sequence the call's sequence
	 * @param tool the tool; never {@code null}
	 * @param arguments the call's arguments; never {@code null}
	 * @param sent what {@link #sent} worked out of them; never {@code null}
	 * @param reply the person's confirmation or answer the call carried, or {@code null}
	 * @param answer the call's answer or refusal; never {@code null}
	 * @return the call, or a step that says why it could not be kept ({@link #unkept}); never {@code null}
	 */
	private static @Nonnull Entry step(@Nonnull Session session,
										int sequence,
										@Nonnull String tool,
										@Nonnull Map<String, Object> arguments,
										@Nonnull Sent sent,
										@Nullable DefaultAgentService.Reply reply,
										@Nonnull AgentAnswer answer) {
		Map<String, Object> result = answer.result();
		String acted = conversationKey(arguments.get(AgentToolNames.CONVERSATION_KEY));
		String answered = (result == null) ? null : conversationKey(result.get(AgentToolNames.CONVERSATION_KEY));
		String conversation = (acted == null) ? answered : acted;
		String unkept = sent.unkept();
		if (unkept != null) {
			return unkept(sequence, conversation, tool, unkept);
		}
		String refusal = (result == null) ? Objects.requireNonNullElse(answer.code(), AgentRefusal.INVALID) : null;
		Frame frame = frame((conversation == null) ? null : session.seen.get(conversation), result, arguments);
		String module = frame.module;
		String document = frame.document;
		String openedFrom = frame.openedFrom;

		Map<String, Object> changes = new LinkedHashMap<>();
		Map<String, String> shown = new LinkedHashMap<>();
		List<Map<String, Object>> rows = new ArrayList<>();
		if (result != null) {
			rows(tool, arguments, result, rows);
			if ((answered != null) && (result.get(AgentToolNames.FIELDS_KEY) instanceof List<?> fields)) {
				Seen prior = before(session.seen.get(answered));
				Seen seen = observed(session, answered, acted, result, fields, changes, shown);
				added(tool, arguments, result, prior, seen, rows);
			}
		}
		// an answered call's arguments were copied by sent, a refused call's are not
		Map<String, Object> kept = (refusal == null) ? Objects.requireNonNull(sent.copy()) : withoutValues(tool, arguments);
		long told = characters(kept) + characters(changes) + characters(shown);
		if (told + characters(rows) > MAX_ENTRY_CHARACTERS) {
			if (told > MAX_ENTRY_CHARACTERS) {
				return unkept(sequence,
								conversation,
								tool,
								"The call carried more than " + MAX_ENTRY_CHARACTERS + " characters of text, more than the session log keeps for one call");
			}
			rows.clear();
		}
		String answerCode = answerCode(reply);
		boolean personConfirmed = (reply != null) && (! reply.question());
		DraftCall call = new DraftCall(sequence,
										true,
										conversation,
										openedFrom,
										module,
										document,
										tool,
										kept,
										refusal,
										personConfirmed,
										answerCode,
										changes,
										shown,
										rows);
		return new Entry(call, characters(call), conversation);
	}

	/**
	 * Makes the entry of a call the log cannot keep: a {@link DraftUnresolved} that says why, kept with its conversation.
	 *
	 * @param sequence the call's sequence
	 * @param conversation the key of the conversation it acted in or answered, or {@code null} when not known
	 * @param tool the tool; never {@code null}
	 * @param reason why it could not be kept; never {@code null}
	 * @return the entry; never {@code null}
	 */
	private static @Nonnull Entry unkept(int sequence, @Nullable String conversation, @Nonnull String tool, @Nonnull String reason) {
		DraftUnresolved step = new DraftUnresolved(sequence, tool, reason);
		return new Entry(step, characters(step), conversation);
	}

	/**
	 * Diffs an observation against the last one kept for its conversation and keeps it as the last: every field of a
	 * frame it entered (another document, record or zoom), else the fields whose value changed, each with the text a
	 * lookup shows for it.
	 *
	 * @param session the key's log; never {@code null}
	 * @param answered the key of the conversation the observation is of; never {@code null}
	 * @param acted the key of the conversation the call acted in, or {@code null} for an {@code open}
	 * @param result the observation; never {@code null}
	 * @param fields the observation's fields; never {@code null}
	 * @param changes receives the changed fields' values, by binding; never {@code null}
	 * @param shown receives the text a lookup shows for a changed field, by binding; never {@code null}
	 * @return what the log now knows of the conversation; never {@code null}
	 */
	private static @Nonnull Seen observed(@Nonnull Session session,
											@Nonnull String answered,
											@Nullable String acted,
											@Nonnull Map<String, Object> result,
											@Nonnull List<?> fields,
											@Nonnull Map<String, Object> changes,
											@Nonnull Map<String, String> shown) {
		Seen seen = session.seen.computeIfAbsent(answered, k -> new Seen());
		if ((acted != null) && (! acted.equals(answered))) {
			// a list grid's zoomIn or add opened this conversation from the one the call acted in
			seen.openedFrom = acted;
		}
		String frame = String.valueOf(result.get(AgentToolNames.DOCUMENT_KEY)) + '#' + result.get(Bean.DOCUMENT_ID) + '#' +
						result.get(AgentToolNames.ZOOM_KEY);
		boolean entered = ! frame.equals(seen.frame);
		Map<String, Object> last = seen.fields;
		Map<String, Object> values = new LinkedHashMap<>();
		for (Object field : fields) {
			if ((field instanceof Map<?, ?> entry) && (entry.get(AgentToolNames.BINDING_KEY) instanceof String binding)) {
				Object value = copyValue(entry.get(AgentToolNames.VALUE_KEY));
				values.put(binding, value);
				if (entered || (! last.containsKey(binding)) || (! Objects.equals(last.get(binding), value))) {
					changes.put(binding, value);
					if (entry.get(AgentToolNames.DESCRIPTION_KEY) instanceof String description) {
						shown.put(binding, description);
					}
				}
			}
		}
		seen.frame = frame;
		// an observation too large to keep is not kept for the diffs: the next one's every field counts as changed
		seen.fields = (characters(values) > MAX_ENTRY_CHARACTERS) ? Map.of() : values;
		seen.gridRows = gridRows(result);
		seen.module = text(result.get(AgentToolNames.MODULE_KEY));
		seen.document = text(result.get(AgentToolNames.DOCUMENT_KEY));
		return seen;
	}

	/**
	 * Returns the bizIds of the rows each grid of an observation shows, by the grid's binding and by its name.
	 *
	 * @param result the observation; never {@code null}
	 * @return a new map; never {@code null}
	 */
	@SuppressWarnings("unchecked")
	private static @Nonnull Map<String, Set<String>> gridRows(@Nonnull Map<String, Object> result) {
		Map<String, Set<String>> rows = new HashMap<>();
		if (result.get(AgentToolNames.GRIDS_KEY) instanceof List<?> grids) {
			for (Object grid : grids) {
				if (grid instanceof Map<?, ?> entry) {
					Set<String> ids = TaskInterpreter.rowIds((Map<String, Object>) entry);
					if (entry.get(AgentToolNames.BINDING_KEY) instanceof String binding) {
						rows.put(binding, ids);
					}
					if (entry.get(AgentToolNames.NAME_KEY) instanceof String name) {
						rows.put(name, ids);
					}
				}
			}
		}
		return rows;
	}

	/**
	 * Adds the rows an answer offered: a {@code find}'s candidates, a {@code query} page, or the page a {@code rows}
	 * call read of its grid.
	 *
	 * @param tool the tool; never {@code null}
	 * @param arguments the call's arguments; never {@code null}
	 * @param result the answer; never {@code null}
	 * @param rows receives the rows; never {@code null}
	 */
	@SuppressWarnings("unchecked")
	private static void rows(@Nonnull String tool,
								@Nonnull Map<String, Object> arguments,
								@Nonnull Map<String, Object> result,
								@Nonnull List<Map<String, Object>> rows) {
		Object page = null;
		if (AgentToolNames.FIND.equals(tool) || AgentToolNames.QUERY.equals(tool)) {
			page = result.get(AgentToolNames.ROWS_KEY);
		}
		else if (AgentToolNames.ROWS.equals(tool) && (arguments.get(AgentToolNames.BINDING_KEY) instanceof String binding)) {
			Map<String, Object> grid = TaskInterpreter.grid(result, binding);
			page = (grid == null) ? null : grid.get(AgentToolNames.ROWS_KEY);
		}
		if (page instanceof List<?> list) {
			for (Object row : list) {
				if (copyValue(row) instanceof Map<?, ?> map) {
					rows.add((Map<String, Object>) map);
				}
			}
		}
	}

	/**
	 * Returns the code of the question a person's reply answered.
	 *
	 * @param reply the person's confirmation or answer, or {@code null}
	 * @return the question's code, or {@code null} for a confirmation or no reply
	 */
	private static @Nullable String answerCode(@Nullable DefaultAgentService.Reply reply) {
		return ((reply != null) && reply.question()) ? reply.code() : null;
	}

	/**
	 * Returns what the log last saw of a conversation's frame and grid rows, before an observation replaces them.
	 *
	 * @param seen what the log last saw, or {@code null} for nothing yet
	 * @return its frame and grid rows, copied; never {@code null}
	 */
	private static @Nonnull Seen before(@Nullable Seen seen) {
		Seen result = new Seen();
		if (seen != null) {
			result.frame = seen.frame;
			result.gridRows = seen.gridRows;
		}
		return result;
	}

	/**
	 * Returns the module, document and conversation opened from that a call is of: those of the conversation's last
	 * observation, else the answer's, else the call's own.
	 *
	 * @param before what the log last saw of the call's conversation, or {@code null}
	 * @param result the answer, or {@code null} for a refusal
	 * @param arguments the call's arguments; never {@code null}
	 * @return the frame; never {@code null}
	 */
	private static @Nonnull Frame frame(@Nullable Seen before, @Nullable Map<String, Object> result, @Nonnull Map<String, Object> arguments) {
		String module = null;
		String document = null;
		String openedFrom = null;
		if (before != null) {
			module = before.module;
			document = before.document;
			openedFrom = before.openedFrom;
		}
		else if (result != null) {
			module = text(result.get(AgentToolNames.MODULE_KEY));
			document = text(result.get(AgentToolNames.DOCUMENT_KEY));
		}
		if (module == null) {
			module = text(arguments.get(AgentToolNames.MODULE_KEY));
			document = text(arguments.get(AgentToolNames.DOCUMENT_KEY));
		}
		return new Frame(module, document, openedFrom);
	}

	/**
	 * The module, document and conversation opened from that a call is of.
	 *
	 * @param module the document's module, or {@code null}
	 * @param document the document, or {@code null}
	 * @param openedFrom the key of the conversation the call's was opened from, or {@code null}
	 */
	private record Frame(@Nullable String module, @Nullable String document, @Nullable String openedFrom) {
	}

	/**
	 * Adds the row an {@code add} made: the record of the frame it zoomed into or the conversation it opened, else the
	 * one row its inline grid shows that it did not show before.
	 *
	 * @param tool the tool; nothing is added unless it is {@value AgentToolNames#ADD}; never {@code null}
	 * @param arguments the call's arguments; never {@code null}
	 * @param result the answer, an observation; never {@code null}
	 * @param prior what the log saw of the conversation before the call ({@link #before}); never {@code null}
	 * @param seen what the log saw of it after; never {@code null}
	 * @param rows receives the row; never {@code null}
	 */
	private static void added(@Nonnull String tool,
								@Nonnull Map<String, Object> arguments,
								@Nonnull Map<String, Object> result,
								@Nonnull Seen prior,
								@Nonnull Seen seen,
								@Nonnull List<Map<String, Object>> rows) {
		if (! AgentToolNames.ADD.equals(tool)) {
			return;
		}
		Map<String, Set<String>> before = prior.gridRows;
		Map<String, Set<String>> after = seen.gridRows;
		if (! seen.frame.equals(prior.frame)) {
			if (result.get(Bean.DOCUMENT_ID) instanceof String bizId) {
				rows.add(Map.of(Bean.DOCUMENT_ID, bizId));
			}
		}
		else if (arguments.get(AgentToolNames.BINDING_KEY) instanceof String binding) {
			List<String> made = new ArrayList<>(after.getOrDefault(binding, Set.of()));
			made.removeAll(before.getOrDefault(binding, Set.of()));
			if (made.size() == 1) {
				rows.add(Map.of(Bean.DOCUMENT_ID, made.get(0)));
			}
		}
	}

	/**
	 * Returns the key of the conversation a call acted in, else of the one its answer names, as {@link #step} works it
	 * out, for a call whose step could not be kept.
	 *
	 * @param arguments the call's arguments; never {@code null}
	 * @param result the call's answer, or {@code null} for a refusal
	 * @return the key, or {@code null} for neither
	 */
	private static @Nullable String conversation(@Nonnull Map<String, Object> arguments, @Nullable Map<String, Object> result) {
		String acted = conversationKey(arguments.get(AgentToolNames.CONVERSATION_KEY));
		if ((acted != null) || (result == null)) {
			return acted;
		}
		return conversationKey(result.get(AgentToolNames.CONVERSATION_KEY));
	}

	/**
	 * Returns the key of the conversation a web id names, if it can name one.
	 *
	 * @param c the web id, or anything else an agent sent as {@code c}
	 * @return the key, or {@code null} for no web id
	 */
	static @Nullable String conversationKey(@Nullable Object c) {
		return ((c instanceof String webId) && (webId.length() > AgentConversations.KEY_LENGTH)) ?
				webId.substring(0, AgentConversations.KEY_LENGTH) :
				null;
	}

	/**
	 * Returns a value if it is text.
	 *
	 * @param value the value, or {@code null}
	 * @return the text, or {@code null} for anything else
	 */
	private static @Nullable String text(@Nullable Object value) {
		return (value instanceof String result) ? result : null;
	}

	/**
	 * Copies arguments, every map and list in them copied too (a {@code null} value kept), with each file's base64
	 * replaced by its size and SHA-256: a {@value AgentToolNames#BASE64_KEY} beside a
	 * {@value AgentContent#FILE_NAME_KEY}, as an {@code attach} and a content input send a file. Any other
	 * {@value AgentToolNames#BASE64_KEY} is text, kept as sent.
	 *
	 * @param arguments the arguments; never {@code null}
	 * @return a new unmodifiable map; never {@code null}
	 * @throws IllegalArgumentException if a file's base64 does not decode
	 */
	private static @Nonnull Map<String, Object> copy(@Nonnull Map<?, ?> arguments) {
		Map<String, Object> result = new LinkedHashMap<>(arguments.size());
		boolean file = arguments.containsKey(AgentContent.FILE_NAME_KEY);
		for (Map.Entry<?, ?> entry : arguments.entrySet()) {
			String name = String.valueOf(entry.getKey());
			Object item = entry.getValue();
			if (file && AgentToolNames.BASE64_KEY.equals(name) && (item instanceof String base64)) {
				file(base64, result);
			}
			else {
				result.put(name, copyValue(item));
			}
		}
		return Collections.unmodifiableMap(result);
	}

	/**
	 * Copies a value as {@link #copy} does.
	 *
	 * @param value the value, or {@code null}
	 * @return the copy, a map or list unmodifiable; or the value itself for anything else
	 */
	private static @Nullable Object copyValue(@Nullable Object value) {
		if (value instanceof Map<?, ?> map) {
			return copy(map);
		}
		if (value instanceof List<?> list) {
			List<Object> result = new ArrayList<>(list.size());
			for (Object item : list) {
				result.add(copyValue(item));
			}
			return Collections.unmodifiableList(result);
		}
		return value;
	}

	/**
	 * Puts a file's size and SHA-256 in place of its base64, which is never kept. The tools decode the base64 as this
	 * does and refuse a call whose base64 does not decode, and a refused call never reaches here, so it decodes.
	 *
	 * @param base64 the file's base64; never {@code null}
	 * @param result the map being copied, added to; never {@code null}
	 * @throws IllegalArgumentException if the base64 does not decode, which {@link #sent} turns into a step that says
	 * 			so
	 */
	private static void file(@Nonnull String base64, @Nonnull Map<String, Object> result) {
		byte[] bytes = Base64.getDecoder().decode(base64);
		result.put(AgentContent.SIZE_KEY, Long.valueOf(bytes.length));
		result.put(AgentContent.SHA256_KEY, AgentContent.sha256(bytes));
	}

	/**
	 * Copies a refused call's arguments keeping only those that are never data ({@link #STRUCTURAL_KEYS}, at any depth);
	 * a surfaced task's arguments are all its inputs, so none of them is kept.
	 *
	 * @param tool the tool called; never {@code null}
	 * @param arguments the arguments; never {@code null}
	 * @return a new unmodifiable map; never {@code null}
	 */
	private static @Nonnull Map<String, Object> withoutValues(@Nonnull String tool, @Nonnull Map<?, ?> arguments) {
		return SurfacedTasks.isSurfaced(tool) ? Map.of() : withoutValues(arguments);
	}

	/**
	 * Copies arguments keeping only the {@link #STRUCTURAL_KEYS}, at any depth.
	 *
	 * @param arguments the arguments; never {@code null}
	 * @return a new unmodifiable map; never {@code null}
	 */
	private static @Nonnull Map<String, Object> withoutValues(@Nonnull Map<?, ?> arguments) {
		Map<String, Object> result = new LinkedHashMap<>(arguments.size());
		for (Map.Entry<?, ?> entry : arguments.entrySet()) {
			String name = String.valueOf(entry.getKey());
			if (STRUCTURAL_KEYS.contains(name)) {
				result.put(name, valueless(entry.getValue()));
			}
		}
		return Collections.unmodifiableMap(result);
	}

	/**
	 * Copies a value as {@link #withoutValues} does.
	 *
	 * @param value the value, or {@code null}
	 * @return the copy, a map or list unmodifiable; or the value itself for anything else
	 */
	private static @Nullable Object valueless(@Nullable Object value) {
		if (value instanceof Map<?, ?> map) {
			return withoutValues(map);
		}
		if (value instanceof List<?> list) {
			List<Object> result = new ArrayList<>(list.size());
			for (Object item : list) {
				result.add(valueless(item));
			}
			return Collections.unmodifiableList(result);
		}
		return value;
	}

	/**
	 * Indicates whether a value nests maps and lists deeper than some levels, looking no deeper than that.
	 *
	 * @param value the value, or {@code null}
	 * @param levels the levels allowed below the value
	 * @return {@code true} if it nests deeper
	 */
	private static boolean deeper(@Nullable Object value, int levels) {
		Iterable<?> items = null;
		if (value instanceof Map<?, ?> map) {
			items = map.values();
		}
		else if (value instanceof List<?> list) {
			items = list;
		}
		if (items == null) {
			return false;
		}
		if (levels == 0) {
			return true;
		}
		for (Object item : items) {
			if (deeper(item, levels - 1)) {
				return true;
			}
		}
		return false;
	}

	/**
	 * Counts the characters of text a kept call holds, as {@link #MAX_ENTRY_CHARACTERS} counts them: its arguments, the
	 * values and text it showed and its rows; a step that could not be kept, its reason.
	 *
	 * @param step the call; never {@code null}
	 * @return the count
	 */
	static long characters(@Nonnull DraftStep step) {
		if (step instanceof DraftCall call) {
			return characters(call.arguments()) + characters(call.changes()) + characters(call.shown()) + characters(call.rows());
		}
		return characters(((DraftUnresolved) step).reason());
	}

	/**
	 * Counts the characters of text in a value: every key and text value, at any depth, and each other value's text.
	 *
	 * @param value the value, or {@code null}
	 * @return the count
	 */
	private static long characters(@Nullable Object value) {
		long result = 0L;
		if (value instanceof Map<?, ?> map) {
			for (Map.Entry<?, ?> entry : map.entrySet()) {
				result += String.valueOf(entry.getKey()).length() + characters(entry.getValue());
			}
		}
		else if (value instanceof List<?> list) {
			for (Object item : list) {
				result += characters(item);
			}
		}
		else if (value != null) {
			result = value.toString().length();
		}
		return result;
	}
}
