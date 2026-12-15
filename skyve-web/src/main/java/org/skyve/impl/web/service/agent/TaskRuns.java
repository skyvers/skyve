package org.skyve.impl.web.service.agent;

import java.nio.charset.StandardCharsets;
import java.security.MessageDigest;
import java.util.ArrayList;
import java.util.Deque;
import java.util.HashMap;
import java.util.Iterator;
import java.util.List;
import java.util.Map;

import org.skyve.agent.AgentAnswer;
import org.skyve.impl.web.service.agent.TaskFailures.LimitReachedException;
import org.skyve.impl.web.service.agent.TaskInterpreter.Resume;
import org.skyve.impl.web.service.agent.TaskInterpreter.Wait;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The run store: the task runs of this node, each under the principal key of the caller that started it, from when it
 * starts until it ends, so that a run that waits (for an answer, a person's confirmation, or the end of its preview)
 * keeps its place and is resumed by a later request of the same key ({@link TaskRun}).
 *
 * <p>Each run has a lock ({@code busy}): a request takes it to work on the run and gives it back when the run waits
 * again ({@link #suspend}) or ends ({@link #remove}); a second request on a busy run is refused
 * {@value AgentRefusal#BUSY}, as a conversation's is, so that an answer, an {@code endTask} and the run's expiry cannot
 * race. A wait expires {@value #WAIT_MINUTES} minutes after it was asked, a preview {@value #PREVIEW_MINUTES} minutes
 * after it was answered; a run that is not busy and has expired is forgotten by the next request of any key that uses
 * the store, and its conversations with it ({@link AgentConversations#remove}), as the agent conversation cache forgets
 * a conversation. Expiry is decided by the time each method is given.
 *
 * <p>Caps across a key's runs (P8, review M6): at most {@value #MAX_RUNS} runs at once, and
 * {@value #MAX_RUN_CONVERSATIONS} conversations open between them ({@link TaskCaller} holds a place among them
 * ({@link #reserve}) for each call that may open one, until the call's conversation is counted, so that two runs of a
 * key cannot pass the cap together); a run does not start while the key keeps {@value #MAX_CONVERSATIONS_AT_START} or
 * more of its {@value AgentConversations#MAX_PER_PRINCIPAL} conversations, so that a waiting run's conversations are
 * not the first the agent's own make the cache forget. Each refusal is a {@link LimitReachedException}. A run that is
 * not busy can always be ended ({@link #takeRun}), so that a run waiting for a person who cannot be asked does not
 * keep a place until it expires.
 *
 * <p>Node-local: in a cluster, {@code /mcp} needs affinity by its {@code Authorization} header, as conversations do. A
 * restart forgets every run.
 *
 * <p>Threading: thread-safe; every method holds the store's lock ({@link #RUNS}) while it reads or changes it.
 */
final class TaskRuns {
	/** The most runs a principal key has at once, running or waiting. */
	static final int MAX_RUNS = 2;
	/** The most conversations a principal key's runs keep open between them. */
	static final int MAX_RUN_CONVERSATIONS = 10;
	/** The most conversations a principal key may keep when a run starts, less one. */
	static final int MAX_CONVERSATIONS_AT_START = 15;
	/** The limit {@value} of a {@code taskLimit}: a third run of a key. */
	static final String RUNS_LIMIT = "maxRuns";
	/** The limit {@value} of a {@code taskLimit}: an eleventh conversation of a key's runs. */
	static final String RUN_CONVERSATIONS = "maxRunConversations";
	/** The limit {@value} of a {@code taskLimit}: a run started while its key keeps 15 conversations. */
	static final String CONVERSATIONS_AT_START = "maxConversationsAtStart";
	/** How many minutes a wait for an answer or a confirmation is kept. */
	static final int WAIT_MINUTES = 5;
	/** How many minutes a preview is kept, from when it was answered. */
	static final int PREVIEW_MINUTES = 30;
	/** How many milliseconds a wait for an answer or a confirmation is kept. */
	static final long WAIT_MILLIS = WAIT_MINUTES * 60L * 1000L;
	/** How many milliseconds a preview is kept. */
	static final long PREVIEW_MILLIS = PREVIEW_MINUTES * 60L * 1000L;

	/** The runs of each principal key; guarded by itself, as are its lists. */
	private static final Map<String, List<TaskRun>> RUNS = new HashMap<>();

	/**
	 * Prevents instances: the store is static.
	 */
	private TaskRuns() {
	}

	/**
	 * Keeps a run that starts, busy, unless its key is at a cap.
	 *
	 * @param run the run; never {@code null}
	 * @param now the time, in epoch milliseconds
	 * @throws LimitReachedException {@value #RUNS_LIMIT} if the key has {@value #MAX_RUNS} runs;
	 * 			{@value #CONVERSATIONS_AT_START} if it keeps {@value #MAX_CONVERSATIONS_AT_START} conversations or more
	 */
	static void start(@Nonnull TaskRun run, long now) {
		forget(now);
		String principalKey = run.getPrincipalKey();
		synchronized (RUNS) {
			List<TaskRun> runs = RUNS.computeIfAbsent(principalKey, k -> new ArrayList<>(MAX_RUNS));
			if (runs.size() >= MAX_RUNS) {
				throw new LimitReachedException(RUNS_LIMIT,
												MAX_RUNS,
												"The agent has " + MAX_RUNS + " task runs already, the most it may have at once: " +
													"wait for one to end, or end one that waits with endTask (its run, and commit false)");
			}
			if (AgentConversations.count(principalKey) >= MAX_CONVERSATIONS_AT_START) {
				throw new LimitReachedException(CONVERSATIONS_AT_START,
												MAX_CONVERSATIONS_AT_START,
												"The agent keeps " + MAX_CONVERSATIONS_AT_START +
													" conversations or more: end some before running a task");
			}
			runs.add(run);
		}
	}

	/**
	 * Gives a run back as it waits: no longer busy, with why it waits, where it stands, the id issued for its wait and
	 * when it expires.
	 *
	 * @param run the run, busy; never {@code null}
	 * @param wait why it waits; never {@code null}
	 * @param cursor where it stands; never {@code null}
	 * @param waitId the id issued for its question or confirmation, or {@code null} for a preview
	 * @param asked what the run answered at its wait (its question or confirmation), or {@code null} for a preview
	 * @param expires when the wait expires, in epoch milliseconds
	 */
	static void suspend(@Nonnull TaskRun run,
						@Nonnull Wait wait,
						@Nonnull Deque<Resume> cursor,
						@Nullable String waitId,
						@Nullable AgentAnswer asked,
						long expires) {
		synchronized (RUNS) {
			run.wait = wait;
			run.cursor = cursor;
			run.waitId = waitId;
			run.asked = asked;
			run.expires = expires;
			run.boundTool = null;
			run.boundDigest = null;
			run.busy = false;
		}
	}

	/**
	 * Marks a run taken from its wait as resumed: its wait's id is no longer one the store keeps, so that a second reply
	 * to it is refused as an expired one, whatever the run does next.
	 *
	 * @param run the run, busy; never {@code null}
	 */
	static void resumed(@Nonnull TaskRun run) {
		synchronized (RUNS) {
			run.waitId = null;
			run.asked = null;
			run.expires = Long.MAX_VALUE;
		}
	}

	/**
	 * Gives a run back without resuming it, as it waits on: a reply that does not fit its wait.
	 *
	 * @param run the run, busy; never {@code null}
	 */
	static void release(@Nonnull TaskRun run) {
		synchronized (RUNS) {
			run.busy = false;
		}
	}

	/**
	 * Forgets a run that ended.
	 *
	 * @param run the run; never {@code null}
	 */
	static void remove(@Nonnull TaskRun run) {
		String principalKey = run.getPrincipalKey();
		synchronized (RUNS) {
			List<TaskRun> runs = RUNS.get(principalKey);
			if ((runs != null) && runs.remove(run) && runs.isEmpty()) {
				RUNS.remove(principalKey);
			}
		}
	}

	/**
	 * Binds the wait a request's answer issued to that request, which a person's reply retries: its tool and the digest
	 * of its arguments (seam decision S-2). An id the store does not keep binds nothing.
	 *
	 * @param principalKey the requesting principal's key; never {@code null}
	 * @param id the id the answer issued; never {@code null}
	 * @param tool the request's tool; never {@code null}
	 * @param digest the digest of its arguments ({@link DefaultAgentService#digest}); never {@code null}
	 */
	static void bind(@Nonnull String principalKey, @Nonnull String id, @Nonnull String tool, @Nonnull String digest) {
		synchronized (RUNS) {
			TaskRun run = waiting(principalKey, id);
			if ((run != null) && (run.boundTool == null)) {
				run.boundTool = tool;
				run.boundDigest = digest;
			}
		}
	}

	/**
	 * Indicates whether a principal key has a waiting run whose question or confirmation has an id, unexpired. It never
	 * uses the wait up.
	 *
	 * @param principalKey the requesting principal's key; never {@code null}
	 * @param id the id; never {@code null}
	 * @param now the time, in epoch milliseconds
	 * @return {@code true} if it has
	 */
	static boolean isWait(@Nonnull String principalKey, @Nonnull String id, long now) {
		synchronized (RUNS) {
			TaskRun run = waiting(principalKey, id);
			return (run != null) && (now < run.expires);
		}
	}

	/**
	 * Takes the run whose question or confirmation has an id, for the request that answers or confirms it, forgetting
	 * expired runs first.
	 *
	 * @param principalKey the requesting principal's key; never {@code null}
	 * @param id the id; never {@code null}
	 * @param now the time, in epoch milliseconds
	 * @return the run, now busy, or {@code null} if the key has no such run, or it expired
	 * @throws AgentRefusal {@value AgentRefusal#BUSY} if another request is working on it
	 */
	static @Nullable TaskRun takeWait(@Nonnull String principalKey, @Nonnull String id, long now) {
		forget(now);
		synchronized (RUNS) {
			return take(waiting(principalKey, id));
		}
	}

	/**
	 * Takes a run by its id, for the request that ends it, forgetting expired runs first: one at its preview, or one
	 * waiting for an answer or a confirmation, whose wait the request then withdraws ({@link #resumed}).
	 *
	 * @param principalKey the requesting principal's key; never {@code null}
	 * @param runId the run's id; never {@code null}
	 * @param now the time, in epoch milliseconds
	 * @return the run, now busy, or {@code null} if the key has no such run, or it expired
	 * @throws AgentRefusal {@value AgentRefusal#BUSY} if another request is working on it
	 */
	static @Nullable TaskRun takeRun(@Nonnull String principalKey, @Nonnull String runId, long now) {
		forget(now);
		synchronized (RUNS) {
			List<TaskRun> runs = RUNS.get(principalKey);
			TaskRun found = null;
			if (runs != null) {
				for (TaskRun run : runs) {
					if (sameId(run.getId(), runId)) {
						found = run;
					}
				}
			}
			return take(found);
		}
	}

	/**
	 * Returns the id of a principal key's run whose question or confirmation has an id, unexpired, so that a transport
	 * can name the run in what it answers for a person who declined it. It never uses the wait up.
	 *
	 * @param principalKey the requesting principal's key; never {@code null}
	 * @param id the wait's id; never {@code null}
	 * @param now the time, in epoch milliseconds
	 * @return the run's id, or {@code null} if the key has no such wait
	 */
	static @Nullable String runOf(@Nonnull String principalKey, @Nonnull String id, long now) {
		synchronized (RUNS) {
			TaskRun run = waiting(principalKey, id);
			return ((run != null) && (now < run.expires)) ? run.getId() : null;
		}
	}

	/**
	 * Returns what a run answered at the wait an id names (its question, or the confirmation it waits for), if the
	 * store keeps the wait for a principal key and it has not expired. It never uses the wait up.
	 *
	 * @param principalKey the caller's principal key; never {@code null}
	 * @param id the wait's id; never {@code null}
	 * @param now the time, in epoch milliseconds
	 * @return the answer, or {@code null} when the store keeps no such wait for the key
	 */
	static @Nullable AgentAnswer askedOf(@Nonnull String principalKey, @Nonnull String id, long now) {
		synchronized (RUNS) {
			TaskRun run = waiting(principalKey, id);
			return ((run != null) && (now < run.expires)) ? run.asked : null;
		}
	}

	/**
	 * Holds a place among a principal key's run conversations for a call of a run that may open one, until the call's
	 * conversation is counted among the run's open ones and {@link TaskCaller#opened} gives the place back: checked and
	 * held under the store's lock, so that two runs of a key cannot both take the last place.
	 *
	 * @param principalKey the run's principal key; never {@code null}
	 * @param caller the run's caller, which holds the place; never {@code null}
	 * @throws LimitReachedException {@value #RUN_CONVERSATIONS} if the key's runs have {@value #MAX_RUN_CONVERSATIONS}
	 * 			conversations open or held between them
	 */
	static void reserve(@Nonnull String principalKey, @Nonnull TaskCaller caller) {
		synchronized (RUNS) {
			if (runConversations(principalKey) >= MAX_RUN_CONVERSATIONS) {
				throw new LimitReachedException(RUN_CONVERSATIONS,
												MAX_RUN_CONVERSATIONS,
												"The agent's task runs have " + MAX_RUN_CONVERSATIONS + " conversations open, the most they keep between them");
			}
			caller.reserve();
		}
	}

	/**
	 * Returns how many conversations a principal key's runs keep open between them, the running ones' included, and
	 * the places their calls hold ({@link #reserve}).
	 *
	 * @param principalKey the principal's key; never {@code null}
	 * @return the count
	 */
	static int runConversations(@Nonnull String principalKey) {
		synchronized (RUNS) {
			List<TaskRun> runs = RUNS.get(principalKey);
			int result = 0;
			if (runs != null) {
				for (TaskRun run : runs) {
					TaskCaller caller = run.getCaller();
					result += caller.openCount() + caller.reserved();
				}
			}
			return result;
		}
	}

	/**
	 * Marks a run busy for the request that takes it.
	 *
	 * @param run the run, or {@code null}
	 * @return the run, or {@code null} for none
	 * @throws AgentRefusal {@value AgentRefusal#BUSY} if it is busy
	 */
	private static @Nullable TaskRun take(@Nullable TaskRun run) {
		if (run == null) {
			return null;
		}
		if (run.busy) {
			throw new AgentRefusal(AgentRefusal.BUSY, "Another request is working on this task run");
		}
		run.busy = true;
		return run;
	}

	/**
	 * Returns a principal key's waiting run whose question or confirmation has an id, expired or not; the caller holds
	 * the store's lock.
	 *
	 * @param principalKey the principal's key; never {@code null}
	 * @param id the id; never {@code null}
	 * @return the run, or {@code null} for none
	 */
	private static @Nullable TaskRun waiting(@Nonnull String principalKey, @Nonnull String id) {
		List<TaskRun> runs = RUNS.get(principalKey);
		TaskRun result = null;
		if (runs != null) {
			for (TaskRun run : runs) {
				String waitId = run.waitId;
				if ((waitId != null) && sameId(waitId, id)) {
					result = run;
				}
			}
		}
		return result;
	}

	/**
	 * Compares two ids in constant time, so that a guess learns nothing from how long the comparison takes.
	 *
	 * @param id the id kept; never {@code null}
	 * @param given the id given; never {@code null}
	 * @return {@code true} if they are equal
	 */
	private static boolean sameId(@Nonnull String id, @Nonnull String given) {
		return MessageDigest.isEqual(id.getBytes(StandardCharsets.UTF_8), given.getBytes(StandardCharsets.UTF_8));
	}

	/**
	 * Forgets every run that is not busy and has expired, with the conversations it keeps open, which are removed from
	 * the agent conversation cache as an expired conversation is.
	 *
	 * <p>Complexity: O(r) time in the node's runs, at most {@value #MAX_RUNS} a principal key.
	 *
	 * @param now the time, in epoch milliseconds
	 */
	static void forget(long now) {
		List<TaskRun> expired = new ArrayList<>(2);
		synchronized (RUNS) {
			Iterator<Map.Entry<String, List<TaskRun>>> keys = RUNS.entrySet().iterator();
			while (keys.hasNext()) {
				List<TaskRun> runs = keys.next().getValue();
				Iterator<TaskRun> i = runs.iterator();
				while (i.hasNext()) {
					TaskRun run = i.next();
					if ((! run.busy) && (now >= run.expires)) {
						expired.add(run);
						i.remove();
					}
				}
				if (runs.isEmpty()) {
					keys.remove();
				}
			}
		}
		for (TaskRun run : expired) {
			removeConversations(run);
		}
	}

	/**
	 * Forgets a run whose request faulted before the run went on, with the conversations it keeps open, removed from
	 * the agent conversation cache as an expired run's are, without a call of the engine, which the fault may have
	 * left unusable for the request.
	 *
	 * @param run the run, busy; never {@code null}
	 */
	static void abandon(@Nonnull TaskRun run) {
		remove(run);
		removeConversations(run);
	}

	/**
	 * Removes the conversations a forgotten run keeps open from the agent conversation cache.
	 *
	 * @param run the run; never {@code null}
	 */
	private static void removeConversations(@Nonnull TaskRun run) {
		String principalKey = run.getPrincipalKey();
		for (String key : run.getCaller().openWebIds().keySet()) {
			AgentConversations.remove(principalKey, key);
		}
	}
}
