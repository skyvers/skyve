package org.skyve.impl.util;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertNotSame;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.List;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutionException;
import java.util.concurrent.RejectedExecutionException;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicReference;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.AsyncExecutor.PendingAction;
import org.skyve.util.ThrowingRunnable;

import jakarta.persistence.EntityManager;
import modules.test.AbstractSkyveTest;

/**
 * {@link AsyncExecutor} with its pool started: which thread runs the work, the full queue, and stopping.
 * Waits are on latches, each bounded so that a broken executor fails the test rather than hanging it.
 */
class AsyncExecutorH2Test extends AbstractSkyveTest {
	private static final long WAIT_SECONDS = 30;

	/** What the actions saw, from any thread. */
	private final List<String> ran = new CopyOnWriteArrayList<>();
	/** Counted down by {@link #blocker()} when it starts. */
	private final CountDownLatch blockerStarted = new CountDownLatch(1);
	/** Releases {@link #blocker()}. */
	private final CountDownLatch releaseBlocker = new CountDownLatch(1);
	/** Counted down by {@link #blocker()} when it ends, however it ends. */
	private final CountDownLatch blockerEnded = new CountDownLatch(1);

	@AfterEach
	void stopThePool() {
		releaseBlocker.countDown();
		AsyncExecutor.stop((int) WAIT_SECONDS);
	}

	@Test
	void testTheStartedPoolRunsABatchOnAPoolThreadAsItsUserAndLeavesNoPersistenceBound() throws Exception {
		AsyncExecutor.start(1, 10);
		CountDownLatch done = new CountDownLatch(1);

		AsyncExecutor.submit(List.of(pending(() -> {
			ran.add(Thread.currentThread().getName() + " as " + CORE.getPersistence().getUser().getName());
			done.countDown();
		})));

		assertTrue(done.await(WAIT_SECONDS, TimeUnit.SECONDS));
		assertEquals(List.of("skyve-async-1 as " + u.getName()), ran);
		// the next call runs on the same, only, thread, which the batch left with nothing bound
		assertEquals(Boolean.FALSE, AsyncExecutor.callWithoutTransaction(null, AbstractPersistence::isPresent).get(WAIT_SECONDS, TimeUnit.SECONDS));
	}

	@Test
	void testNotStartedRunsOnTheCallingThreadAndPutsItsPersistenceBack() {
		AbstractPersistence callers = AbstractPersistence.get();
		String caller = Thread.currentThread().getName();

		AsyncExecutor.submit(List.of(pending(() -> ran.add(Thread.currentThread().getName() + " own " + (CORE.getPersistence() != callers)))));
		CompletableFuture<String> future = AsyncExecutor.call(u, () -> Thread.currentThread().getName());

		assertEquals(List.of(caller + " own true"), ran);
		assertTrue(future.isDone());
		assertEquals(caller, future.join());
		assertSame(callers, AbstractPersistence.get());
	}

	/** A second start is ignored, so with 1 thread and a queue of 1 the third batch finds the queue full. */
	@Test
	void testAFullQueueRunsTheWorkOnTheCallingThreadAndPutsItsPersistenceBack() throws Exception {
		AsyncExecutor.start(1, 1);
		AsyncExecutor.start(5, 5);
		AbstractPersistence callers = AbstractPersistence.get();
		String caller = Thread.currentThread().getName();
		AsyncExecutor.submit(List.of(pending(this::blocker)));
		assertTrue(blockerStarted.await(WAIT_SECONDS, TimeUnit.SECONDS));
		AsyncExecutor.submit(List.of(pending(() -> ran.add("queued"))));

		AsyncExecutor.submit(List.of(pending(() -> ran.add("batch on " + Thread.currentThread().getName()))));
		CompletableFuture<String> future = AsyncExecutor.call(u, () -> "call on " + Thread.currentThread().getName());

		assertEquals(List.of("batch on " + caller), ran);
		assertTrue(future.isDone());
		assertEquals("call on " + caller, future.join());
		assertSame(callers, AbstractPersistence.get());

		// stopping waits for the queued batch
		releaseBlocker.countDown();
		AsyncExecutor.stop((int) WAIT_SECONDS);
		assertEquals(List.of("batch on " + caller, "blocker released", "queued"), ran);
	}

	@Test
	void testStopOnAnIdlePoolReturnsAtOnce() throws Exception {
		AsyncExecutor.start(2, 10);
		CountDownLatch done = new CountDownLatch(1);
		AsyncExecutor.submit(List.of(pending(done::countDown)));
		assertTrue(done.await(WAIT_SECONDS, TimeUnit.SECONDS));

		long start = System.nanoTime();
		AsyncExecutor.stop((int) WAIT_SECONDS);

		// the pool's threads only have to see the shutdown and end; far under the 30 second setting
		assertTrue(System.nanoTime() - start < TimeUnit.SECONDS.toNanos(5), "did not wait out the shutdown time");
	}

	@Test
	void testStopWithZeroDoesNotWaitInterruptsTheRunningWorkAndDropsTheQueuedWork() throws Exception {
		AsyncExecutor.start(1, 10);
		AsyncExecutor.submit(List.of(pending(this::blocker)));
		assertTrue(blockerStarted.await(WAIT_SECONDS, TimeUnit.SECONDS));
		CompletableFuture<String> queuedCall = AsyncExecutor.call(u, () -> "ran");
		AsyncExecutor.submit(List.of(pending(() -> ran.add("queued 1")), pending(() -> ran.add("queued 2"))));

		AsyncExecutor.stop(0);

		assertDropped(queuedCall);
		assertTrue(blockerEnded.await(WAIT_SECONDS, TimeUnit.SECONDS));
		assertEquals(List.of("blocker interrupted"), ran);
		// after the stop, work runs on the calling thread
		AsyncExecutor.submit(List.of(pending(() -> ran.add("after the stop on " + Thread.currentThread().getName()))));
		assertEquals("after the stop on " + Thread.currentThread().getName(), ran.get(1));
	}

	/** awaitTermination waits the whole timeout unless the pool terminates, so the elapsed time is at least 1 second. */
	@Test
	void testStopWaitsTheShutdownTimeThenInterruptsAndDrops() throws Exception {
		AsyncExecutor.start(1, 10);
		AsyncExecutor.submit(List.of(pending(this::blocker)));
		assertTrue(blockerStarted.await(WAIT_SECONDS, TimeUnit.SECONDS));
		CompletableFuture<String> queuedCall = AsyncExecutor.call(u, () -> "ran");

		long start = System.nanoTime();
		AsyncExecutor.stop(1);

		assertTrue(System.nanoTime() - start >= TimeUnit.SECONDS.toNanos(1), "waited the shutdown time");
		assertDropped(queuedCall);
		assertTrue(blockerEnded.await(WAIT_SECONDS, TimeUnit.SECONDS));
		assertEquals(List.of("blocker interrupted"), ran);
	}

	@Test
	void testAnInterruptWhileStoppingEndsTheWaitAndKeepsTheInterrupt() throws Exception {
		AsyncExecutor.start(1, 10);
		AsyncExecutor.submit(List.of(pending(this::blocker)));
		assertTrue(blockerStarted.await(WAIT_SECONDS, TimeUnit.SECONDS));
		CompletableFuture<String> queuedCall = AsyncExecutor.call(u, () -> "ran");

		Thread.currentThread().interrupt();
		AsyncExecutor.stop((int) WAIT_SECONDS);

		assertTrue(Thread.interrupted(), "the interrupt is kept (and cleared here)");
		assertDropped(queuedCall);
		assertTrue(blockerEnded.await(WAIT_SECONDS, TimeUnit.SECONDS));
		assertEquals(List.of("blocker interrupted"), ran);
	}

	@Test
	void testAFailingCallOnThePoolCompletesExceptionallyWithItsFailure() {
		AsyncExecutor.start(1, 10);
		IllegalStateException failure = new IllegalStateException("the call fails");

		CompletableFuture<Object> future = AsyncExecutor.call(u, () -> {
			throw failure;
		});

		ExecutionException e = assertThrows(ExecutionException.class, () -> future.get(WAIT_SECONDS, TimeUnit.SECONDS));
		assertSame(failure, e.getCause());
	}

	/**
	 * A failure that also breaks the action's persistence (here its EntityManager is closed, so the rollback fails)
	 * is still reported, and leaves no persistence bound: the calling thread's is bound again, and a pool thread has
	 * none.
	 */
	@Test
	void testAFailureThatBreaksTheActionsPersistenceIsReportedAndLeavesNothingBound() throws Exception {
		AbstractPersistence callers = AbstractPersistence.get();
		IllegalStateException failure = new IllegalStateException("the call fails");

		CompletableFuture<Object> inline = AsyncExecutor.call(u, () -> breakThePersistenceAndThrow(callers, failure));
		ExecutionException e = assertThrows(ExecutionException.class, inline::get);
		assertSame(failure, e.getCause());
		assertSame(callers, AbstractPersistence.get());

		AsyncExecutor.start(1, 10);
		CompletableFuture<Object> pooled = AsyncExecutor.call(u, () -> breakThePersistenceAndThrow(callers, failure));
		e = assertThrows(ExecutionException.class, () -> pooled.get(WAIT_SECONDS, TimeUnit.SECONDS));
		assertSame(failure, e.getCause());
		assertEquals(Boolean.FALSE, AsyncExecutor.callWithoutTransaction(null, AbstractPersistence::isPresent).get(WAIT_SECONDS, TimeUnit.SECONDS));
	}

	private static Object breakThePersistenceAndThrow(AbstractPersistence callers, IllegalStateException failure) {
		AbstractPersistence own = AbstractPersistence.get();
		assertNotSame(callers, own);
		own.getEntityManager().close();
		throw failure;
	}

	/** The shutdown interrupt stops a batch: the actions after the interrupted one are not run. */
	@Test
	void testAnInterruptedBatchDoesNotRunItsRemainingActions() throws Exception {
		AsyncExecutor.start(1, 10);
		AtomicReference<Thread> poolThread = new AtomicReference<>();
		AsyncExecutor.submit(List.of(pending(() -> {
										poolThread.set(Thread.currentThread());
										blocker();
									}),
									pending(() -> ran.add("second")),
									pending(() -> ran.add("third"))));
		assertTrue(blockerStarted.await(WAIT_SECONDS, TimeUnit.SECONDS));

		AsyncExecutor.stop(0);
		// the pool thread ends once the batch has seen the interrupt
		poolThread.get().join(TimeUnit.SECONDS.toMillis(WAIT_SECONDS));

		assertFalse(poolThread.get().isAlive());
		assertEquals(List.of("blocker interrupted"), ran);
	}

	/**
	 * An Error (here an AssertionError) in an action is handled like an exception: the action's persistence is
	 * rolled back and closed, a call's future fails with it, the next action of a batch runs, nothing is left bound,
	 * and an inline run does not throw.
	 */
	@Test
	@SuppressWarnings("resource") // the action's persistence owns and closes the EntityManager; this only checks it did
	void testAnErrorInAnActionIsRolledBackAndReportedOnThePoolAndInline() throws Exception {
		AbstractPersistence callers = AbstractPersistence.get();
		AssertionError error = new AssertionError("the action errs");
		List<EntityManager> entityManagers = new CopyOnWriteArrayList<>();
		ThrowingRunnable erring = () -> {
			entityManagers.add(AbstractPersistence.get().getEntityManager());
			throw error;
		};

		// inline
		AsyncExecutor.submit(List.of(pending(erring), pending(() -> ran.add("inline next"))));
		CompletableFuture<Object> inline = AsyncExecutor.call(u, () -> {
			erring.run();
			return null;
		});
		assertSame(error, assertThrows(ExecutionException.class, inline::get).getCause());
		assertEquals(List.of("inline next"), ran);
		assertSame(callers, AbstractPersistence.get());

		// on the pool
		AsyncExecutor.start(1, 10);
		CountDownLatch next = new CountDownLatch(1);
		AsyncExecutor.submit(List.of(pending(erring), pending(next::countDown)));
		assertTrue(next.await(WAIT_SECONDS, TimeUnit.SECONDS));
		CompletableFuture<Object> pooled = AsyncExecutor.call(u, () -> {
			erring.run();
			return null;
		});
		assertSame(error, assertThrows(ExecutionException.class, () -> pooled.get(WAIT_SECONDS, TimeUnit.SECONDS)).getCause());
		assertEquals(Boolean.FALSE, AsyncExecutor.callWithoutTransaction(null, AbstractPersistence::isPresent).get(WAIT_SECONDS, TimeUnit.SECONDS));

		assertEquals(4, entityManagers.size());
		for (EntityManager em : entityManagers) {
			assertFalse(em.isOpen(), "closed");
		}
	}

	/**
	 * On the calling thread, an action interrupted is only that action's failure: the next action runs and the
	 * caller's thread is not left interrupted. (On a pool thread the interrupt stops the batch: see
	 * testAnInterruptedBatchDoesNotRunItsRemainingActions.)
	 */
	@Test
	void testAnInterruptedActionOnTheCallingThreadIsOnlyItsFailure() {
		AsyncExecutor.submit(List.of(pending(() -> {
										throw new InterruptedException("interrupted by the test");
									}),
									pending(() -> ran.add("next"))));
		assertFalse(Thread.interrupted(), "batch");
		assertEquals(List.of("next"), ran);

		CompletableFuture<Object> future = AsyncExecutor.call(u, () -> {
			throw new InterruptedException("interrupted by the test");
		});
		assertFalse(Thread.interrupted(), "call");
		assertTrue(future.isCompletedExceptionally());
	}

	/** On the calling thread, an interrupt the caller already has does not stop the batch, and is left as it was. */
	@Test
	void testABatchOnAnInterruptedCallingThreadStillRunsEveryAction() {
		Thread.currentThread().interrupt();
		try {
			AsyncExecutor.submit(List.of(pending(() -> ran.add("first")), pending(() -> ran.add("second"))));
		}
		finally {
			assertTrue(Thread.interrupted(), "the caller's interrupt is kept (and cleared here)");
		}

		assertEquals(List.of("first", "second"), ran);
	}

	/**
	 * Work with no user binds no persistence; one it makes (a mail service calling CORE.getPersistence(), say) is
	 * closed and unbound afterwards, so nothing is left on the pool thread.
	 */
	@Test
	@SuppressWarnings("static-method")
	void testAPersistenceMadeByWorkWithNoUserIsNotLeftOnThePoolThread() throws Exception {
		AsyncExecutor.start(1, 10);

		CompletableFuture<Boolean> made = AsyncExecutor.callWithoutTransaction(null, () -> {
			boolean before = AbstractPersistence.isPresent();
			CORE.getPersistence();
			return Boolean.valueOf((! before) && AbstractPersistence.isPresent());
		});

		assertEquals(Boolean.TRUE, made.get(WAIT_SECONDS, TimeUnit.SECONDS), "the work made and bound one");
		assertEquals(Boolean.FALSE, AsyncExecutor.callWithoutTransaction(null, AbstractPersistence::isPresent).get(WAIT_SECONDS, TimeUnit.SECONDS));
	}

	@SuppressWarnings("static-method")
	@Test
	void testStopWhenNotStartedDoesNothing() {
		AsyncExecutor.stop(0);
		AsyncExecutor.stop(0);

		assertFalse(Thread.currentThread().isInterrupted());
	}

	/** Blocks until released, and records an interrupt. */
	private void blocker() throws InterruptedException {
		blockerStarted.countDown();
		try {
			releaseBlocker.await();
			ran.add("blocker released");
		}
		catch (InterruptedException e) {
			ran.add("blocker interrupted");
			throw e;
		}
		finally {
			blockerEnded.countDown();
		}
	}

	private PendingAction pending(ThrowingRunnable action) {
		return new PendingAction(action, u, true);
	}

	private static void assertDropped(CompletableFuture<?> future) {
		ExecutionException e = assertThrows(ExecutionException.class, () -> future.get(WAIT_SECONDS, TimeUnit.SECONDS));
		assertInstanceOf(RejectedExecutionException.class, e.getCause());
	}
}
