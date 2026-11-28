package org.skyve.impl.util;

import java.util.List;
import java.util.concurrent.Callable;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.LinkedBlockingQueue;
import java.util.concurrent.RejectedExecutionException;
import java.util.concurrent.ThreadPoolExecutor;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.user.User;
import org.skyve.util.ThrowingRunnable;
import org.skyve.util.logging.SkyveLoggerFactory;
import org.slf4j.Logger;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Runs Skyve work off the calling thread, on one pool shared by the batches of actions that
 * {@link org.skyve.persistence.Persistence#addAfterCommit(ThrowingRunnable)} hands over at a commit, and by the single
 * calls behind {@code EXT.runAsync}, {@code EXT.callAsync} and asynchronous mail.
 *
 * <p>Each action runs as the user it was given, in a new persistence bound to the thread and a transaction of its own,
 * which commits when the action returns and is rolled back when it throws. A failure, an {@link Error} included, is
 * logged at ERROR and does not stop the actions after it, nor reach the thread that handed the work over. When the
 * work has finished, the action's persistence is closed and the thread's persistence binding is what it was before.
 * On a pool thread, a batch whose thread is interrupted (by {@link #stop(int)}) stops, and the actions it did not
 * run are logged. On the calling thread an interrupt neither stops a batch nor is left on the thread by an action.
 *
 * <p>{@code SkyveContextListener} calls {@link #start(int, int)} at startup and {@link #stop(int)} at shutdown. When the
 * pool is not started (unit tests and tools that do not start Skyve's web application), after it has stopped, and
 * when its queue is full, the work runs on the calling thread before {@link #submit(List)} or {@link #call(User, Callable)}
 * (or {@link #callWithoutTransaction(User, Callable)}) returns. So nothing handed over is lost while the application
 * runs; work still queued at a stop is lost, and counted in the log.
 *
 * <p>Threading: thread-safe. {@link #start(int, int)} and {@link #stop(int)} hold the class lock; {@link #submit(List)}
 * and {@link #call(User, Callable)} read the pool without it.
 */
public final class AsyncExecutor {
	private static final Logger LOGGER = SkyveLoggerFactory.getLogger(AsyncExecutor.class);

	/**
	 * The running pool, or {@code null} before {@link #start(int, int)} and after {@link #stop(int)}.
	 * Set under the class lock, read without it.
	 */
	private static final AtomicReference<ThreadPoolExecutor> executor = new AtomicReference<>();

	/**
	 * An action added with {@code addAfterCommit}, and the user who added it, which it runs as.
	 *
	 * @param action	The work.
	 * @param user	The user of the persistence that added it.
	 * @param transaction	Whether it runs in a transaction of its own; without one its persistence only carries the
	 * 						user (Skyve's after-commit mail).
	 */
	public record PendingAction(@Nonnull ThrowingRunnable action, @Nonnull User user, boolean transaction) {
	}

	/**
	 * Disallow instantiation.
	 */
	private AsyncExecutor() {
		// nothing to see here
	}

	/**
	 * Starts the pool, with {@code threads} named daemon threads ({@code skyve-async-1} and so on) and a queue of
	 * {@code queueSize} batches or calls. A start while it is running is logged and ignored.
	 *
	 * @param threads	The number of threads; greater than 0.
	 * @param queueSize	The number of batches or calls that can wait; greater than 0.
	 * @throws IllegalArgumentException	when either is not greater than 0.
	 */
	public static synchronized void start(int threads, int queueSize) {
		if (executor.get() != null) {
			LOGGER.warn("The async executor is already running - ignoring the duplicate start");
			return;
		}
		AtomicInteger threadNumber = new AtomicInteger();
		executor.set(new ThreadPoolExecutor(threads,
											threads,
											0L,
											TimeUnit.MILLISECONDS,
											new LinkedBlockingQueue<>(queueSize),
											r -> {
												// no inherited thread-locals, and Skyve's class loader, whichever thread made it
												Thread result = new Thread(null, r, "skyve-async-" + threadNumber.incrementAndGet(), 0, false);
												result.setContextClassLoader(AsyncExecutor.class.getClassLoader());
												result.setDaemon(true);
												return result;
											},
											AsyncExecutor::runOnCallingThread));
		LOGGER.info("Async executor started with {} threads and a queue of {}", Integer.valueOf(threads), Integer.valueOf(queueSize));
	}

	/**
	 * Stops the pool. Work handed over from now on runs on the calling thread. The work already queued and running
	 * is given up to {@code shutdownTimeInSeconds} to finish: this returns as soon as it has, so an idle pool stops at
	 * once. After that wait the running actions are interrupted, and the batches and calls still queued are dropped
	 * and their number logged at WARN; a dropped call's future completes exceptionally with a
	 * {@link RejectedExecutionException}. An interrupt of the calling thread during the wait ends the wait in the same
	 * way, and the thread's interrupt status is kept. Does nothing when the pool is not running.
	 *
	 * <p>Side effects: an action blocked on a socket does not notice the interrupt and keeps running after this returns.
	 *
	 * @param shutdownTimeInSeconds	The longest wait; 0 does not wait.
	 */
	public static synchronized void stop(int shutdownTimeInSeconds) {
		ThreadPoolExecutor pool = executor.getAndSet(null);
		if (pool == null) {
			return;
		}
		pool.shutdown();
		try {
			if (! pool.awaitTermination(shutdownTimeInSeconds, TimeUnit.SECONDS)) {
				dropUnfinished(pool);
			}
		}
		catch (@SuppressWarnings("unused") InterruptedException e) {
			dropUnfinished(pool);
			Thread.currentThread().interrupt();
		}
	}

	/**
	 * Interrupts the pool's running actions, drops its queued work, completes the dropped calls' futures exceptionally,
	 * and logs what was not run.
	 *
	 * @param pool	The pool, already shut down.
	 */
	private static void dropUnfinished(@Nonnull ThreadPoolExecutor pool) {
		int running = pool.getActiveCount();
		List<Runnable> queued = pool.shutdownNow();
		int actions = 0;
		for (Runnable work : queued) {
			actions += ((Work) work).drop();
		}
		if ((running > 0) || (! queued.isEmpty())) {
			LOGGER.warn("The async executor stopped before its work finished: {} running batches or calls were interrupted, and {} queued batches or calls ({} actions) were not run and are lost",
							Integer.valueOf(running),
							Integer.valueOf(queued.size()),
							Integer.valueOf(actions));
		}
	}

	/**
	 * Runs a batch of after-commit actions, one after another in their order, each as its user in a persistence and
	 * transaction of its own. A failing action is logged and rolled back, and the next one runs.
	 * The batch runs on the pool, or on the calling thread when the pool is not running or its queue is full.
	 *
	 * @param batch	The actions of one commit. The list is the caller's no longer: it must not change it.
	 */
	public static void submit(@Nonnull List<PendingAction> batch) {
		execute(new Batch(batch));
	}

	/**
	 * Calls {@code callable} as {@code user} in a persistence and transaction of its own, on the pool, or on the
	 * calling thread when the pool is not running or its queue is full (then the future is complete when this returns).
	 * The future completes with the result, or exceptionally with the failure, which is also logged at ERROR, once the
	 * transaction has ended, the persistence is closed and the thread's binding is put back.
	 *
	 * @param user	The user to run as.
	 * @param callable	The work.
	 * @return	The future of the result.
	 */
	public static @Nonnull <T> CompletableFuture<T> call(@Nonnull User user, @Nonnull Callable<T> callable) {
		Call<T> result = new Call<>(user, callable, true);
		execute(result);
		return result.future;
	}

	/**
	 * Calls {@code callable} as {@link #call(User, Callable)} does, but with no transaction: the persistence bound for
	 * it only carries the user, so no database connection is held while the callable runs. For Skyve's own mail, whose
	 * send writes nothing through the thread's persistence (the mail log saves in a persistence of its own).
	 *
	 * @param user	The user to run as, or {@code null} when the calling thread has none (mail before sign-in): then no
	 * 				persistence is bound, and one the callable makes and binds is closed and unbound afterwards.
	 * @param callable	The work.
	 * @return	The future of the result.
	 */
	public static @Nonnull <T> CompletableFuture<T> callWithoutTransaction(@Nullable User user, @Nonnull Callable<T> callable) {
		Call<T> result = new Call<>(user, callable, false);
		execute(result);
		return result.future;
	}

	private static void execute(@Nonnull Work work) {
		ThreadPoolExecutor pool = executor.get();
		if (pool == null) {
			work.run(false);
		}
		else {
			pool.execute(work);
		}
	}

	/**
	 * The pool's rejection handler: runs the work on the calling thread, so it is not lost.
	 * The pool rejects work when its queue is full, which is logged, and when it was stopped after the work was
	 * handed to it.
	 */
	private static void runOnCallingThread(@Nonnull Runnable work, @Nonnull ThreadPoolExecutor pool) {
		if (! pool.isShutdown()) {
			LOGGER.warn("The async executor's queue is full, so this work runs on the calling thread - raise async.queueSize or async.threads if this persists");
		}
		((Work) work).run(false);
	}

	/**
	 * Calls the work as the user, in a new persistence bound to this thread, in a transaction of its own (when
	 * {@code transaction} is set) that commits when the work returns and is rolled back when it throws, an
	 * {@link Error} included. The persistence is closed, and this thread's binding is what it was before, when this
	 * returns or throws. The actions the work adds with {@code addAfterCommit} are handed over when its transaction
	 * commits.
	 *
	 * @param user	The user, or {@code null} to bind no persistence; a persistence that becomes bound during the call,
	 * 				when there was none, is rolled back, closed and unbound afterwards.
	 * @param transaction	Whether to begin a transaction; without one the persistence only carries the user.
	 * @param work	The work.
	 * @return	The work's result.
	 * @throws Exception	what the work, or the commit of its transaction, throws.
	 */
	private static @Nullable <T> T callAs(@Nullable User user, boolean transaction, @Nonnull Callable<T> work)
	throws Exception {
		boolean present = AbstractPersistence.isPresent();
		if (user == null) {
			try {
				return work.call();
			}
			finally {
				if ((! present) && AbstractPersistence.isPresent()) {
					rollbackAndClose(AbstractPersistence.get());
				}
			}
		}

		AbstractPersistence saved = present ? AbstractPersistence.get() : null;
		AbstractPersistence p = AbstractPersistence.newInstance();
		// set when commit(true) is called, which closes p and unbinds it even when the commit fails
		boolean ended = false;
		try {
			p.setForThread();
			p.setUser(user);
			if (transaction) {
				p.begin();
			}
			T result = work.call();
			ended = true;
			p.commit(true);
			return result;
		}
		finally {
			try {
				if (! ended) {
					rollbackAndClose(p);
				}
			}
			finally {
				if (saved != null) {
					saved.setForThread();
				}
			}
		}
	}

	/**
	 * Ends a persistence's transaction with a rollback, whatever its state, then closes and unbinds it, logging rather
	 * than throwing a failure. Not {@code rollback()}, which leaves a rollback-only transaction open.
	 * {@code commit(true)} closes and unbinds the persistence even when it fails, so it is called whatever
	 * {@code setRollbackOnly()} did, and a broken persistence is not left bound to a pool thread.
	 */
	private static void rollbackAndClose(@Nonnull AbstractPersistence p) {
		try {
			try {
				p.setRollbackOnly();
			}
			finally {
				p.commit(true);
			}
		}
		catch (Exception e) {
			LOGGER.error("Failed to roll back an async action's transaction", e);
		}
	}

	/**
	 * Calls the work as the user ({@link #callAs(User, boolean, Callable)}) and completes the future, if there is one,
	 * with its result. Any failure, an {@link Error} included, is logged, completes the future exceptionally and goes
	 * no further, so the next action of a batch still runs and an inline run does not throw into the committing
	 * caller. On a pool thread an interrupt is kept, so the batch stops; on the calling thread it is not left set.
	 *
	 * @param user	The user, or {@code null}.
	 * @param transaction	Whether the work runs in a transaction.
	 * @param workClass	The class of the action or callable, named in the log.
	 * @param callable	The work.
	 * @param future	The future to complete, or {@code null} for an after-commit action.
	 * @param pooled	Whether this runs on a pool thread rather than the calling thread.
	 */
	@SuppressWarnings("java:S1181") // an action's Error must not leak its persistence, hang its future or stop the batch
	private static <T> void run(@Nullable User user,
									boolean transaction,
									@Nonnull Class<?> workClass,
									@Nonnull Callable<T> callable,
									@Nullable CompletableFuture<T> future,
									boolean pooled) {
		try {
			T result = callAs(user, transaction, callable);
			if (future != null) {
				future.complete(result);
			}
		}
		catch (Throwable t) {
			if (pooled && (t instanceof InterruptedException)) {
				Thread.currentThread().interrupt();
			}
			LOGGER.error("Async action {} failed for user {} - its own work was rolled back",
							workClass.getName(),
							(user == null) ? null : (user.getCustomerName() + '/' + user.getName()),
							t);
			if (future != null) {
				future.completeExceptionally(t);
			}
		}
	}

	/**
	 * Work for the pool, which knows whether it runs on a pool thread or the calling thread, and can say what is lost
	 * when it is dropped unrun.
	 */
	private interface Work extends Runnable {
		/**
		 * Runs on a pool thread: the pool calls this.
		 */
		@Override
		default void run() {
			run(true);
		}

		/**
		 * Does the work.
		 *
		 * @param pooled	{@code true} on a pool thread, {@code false} on the thread that handed it over.
		 */
		void run(boolean pooled);

		/**
		 * Gives up this work unrun.
		 *
		 * @return	The number of actions in it.
		 */
		int drop();
	}

	/**
	 * The actions of one commit.
	 */
	private static final class Batch implements Work {
		private final List<PendingAction> actions;

		Batch(@Nonnull List<PendingAction> actions) {
			this.actions = actions;
		}

		/**
		 * Runs each action in turn, logging a failure and carrying on. On a pool thread, stops when the thread is
		 * interrupted (the shutdown interrupt, or an action that was interrupted), logging the actions it did not run
		 * as lost.
		 */
		@Override
		public void run(boolean pooled) {
			for (int i = 0, size = actions.size(); i < size; i++) {
				if (pooled && Thread.currentThread().isInterrupted()) {
					LOGGER.warn("An async batch was interrupted: {} of its {} actions were not run and are lost",
									Integer.valueOf(size - i),
									Integer.valueOf(size));
					return;
				}
				PendingAction pending = actions.get(i);
				ThrowingRunnable action = pending.action();
				AsyncExecutor.<Void> run(pending.user(), pending.transaction(), action.getClass(), () -> {
					action.run();
					return null;
				}, null, pooled);
			}
		}

		@Override
		public int drop() {
			return actions.size();
		}
	}

	/**
	 * One call and its future.
	 */
	private static final class Call<T> implements Work {
		private final User user;
		private final Callable<T> callable;
		private final boolean transaction;
		private final CompletableFuture<T> future = new CompletableFuture<>();

		Call(@Nullable User user, @Nonnull Callable<T> callable, boolean transaction) {
			this.user = user;
			this.callable = callable;
			this.transaction = transaction;
		}

		@Override
		public void run(boolean pooled) {
			AsyncExecutor.run(user, transaction, callable.getClass(), callable, future, pooled);
		}

		/**
		 * Completes the future exceptionally, as the call will not run.
		 */
		@Override
		public int drop() {
			future.completeExceptionally(new RejectedExecutionException("The async executor stopped before this ran"));
			return 1;
		}
	}
}
