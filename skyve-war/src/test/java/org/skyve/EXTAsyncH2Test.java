package org.skyve;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.List;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.ExecutionException;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicReference;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.persistence.hibernate.AbstractHibernatePersistence;
import org.skyve.impl.util.AsyncExecutor;
import org.skyve.persistence.DocumentQuery;
import org.skyve.persistence.Persistence;

import jakarta.persistence.EntityManager;
import modules.test.AbstractSkyveTest;
import modules.test.domain.AllAttributesPersistent;

/**
 * {@link EXT#runAsync(org.skyve.util.ThrowingRunnable)} and {@link EXT#callAsync(java.util.concurrent.Callable)},
 * on the started pool and, when it is not started, on this thread.
 */
class EXTAsyncH2Test extends AbstractSkyveTest {
	private static final long WAIT_SECONDS = 30;

	private final List<String> ran = new CopyOnWriteArrayList<>();

	@AfterEach
	@SuppressWarnings("static-method")
	void stopThePool() {
		AsyncExecutor.stop((int) WAIT_SECONDS);
	}

	@Test
	@SuppressWarnings("resource") // the action's persistence owns and closes the EntityManager; this only checks it did
	void testRunAsyncRunsOnThePoolAsTheCallerInItsOwnCommittedTransaction() throws Exception {
		AsyncExecutor.start(1, 10);
		AtomicReference<EntityManager> actionEntityManager = new AtomicReference<>();

		CompletableFuture<Void> future = EXT.runAsync(() -> {
			Persistence own = CORE.getPersistence();
			actionEntityManager.set(own.getEntityManager());
			ran.add(Thread.currentThread().getName() + " as " + own.getUser().getName());
			own.save(newBean("saved by runAsync"));
		});

		assertNull(future.get(WAIT_SECONDS, TimeUnit.SECONDS));
		assertEquals(List.of("skyve-async-1 as " + u.getName()), ran);
		assertEquals(List.of("saved by runAsync"), committedTexts(p));
		// complete only once the action's persistence is closed and unbound from the pool thread
		assertFalse(actionEntityManager.get().isOpen(), "closed");
		assertEquals(Boolean.FALSE, AsyncExecutor.callWithoutTransaction(null, AbstractPersistence::isPresent).get(WAIT_SECONDS, TimeUnit.SECONDS));
	}

	@Test
	void testCallAsyncCompletesWithTheResult() throws Exception {
		AsyncExecutor.start(1, 10);

		CompletableFuture<String> future = EXT.callAsync(() -> "result for " + CORE.getPersistence().getUser().getName());

		assertEquals("result for " + u.getName(), future.get(WAIT_SECONDS, TimeUnit.SECONDS));
	}

	@Test
	void testAFailureIsRolledBackAndCompletesTheFutureExceptionally() {
		AsyncExecutor.start(1, 10);
		IllegalStateException failure = new IllegalStateException("the work fails");

		CompletableFuture<Void> run = EXT.runAsync(() -> {
			CORE.getPersistence().save(newBean("saved by the failing runAsync"));
			throw failure;
		});
		CompletableFuture<String> call = EXT.callAsync(() -> {
			CORE.getPersistence().save(newBean("saved by the failing callAsync"));
			throw failure;
		});

		assertSame(failure, assertThrows(ExecutionException.class, () -> run.get(WAIT_SECONDS, TimeUnit.SECONDS)).getCause());
		assertSame(failure, assertThrows(ExecutionException.class, () -> call.get(WAIT_SECONDS, TimeUnit.SECONDS)).getCause());
		assertEquals(List.of(), committedTexts(p));
	}

	/**
	 * Mike's decision A18: an action's transaction ends as commit() ends it. An action that leaves it rollback-only has
	 * its work discarded (with commit()'s "Commit discarded" warning) and its future completes normally. If commit()
	 * is changed to throw there, this test is to be updated on purpose: the future would then fail.
	 */
	@Test
	void testARollbackOnlyActionIsDiscardedAndItsFutureCompletesNormally() throws Exception {
		AsyncExecutor.start(1, 10);

		CompletableFuture<String> future = EXT.callAsync(() -> {
			Persistence own = CORE.getPersistence();
			own.save(newBean("saved then abandoned"));
			own.setRollbackOnly();
			return "returned";
		});

		assertEquals("returned", future.get(WAIT_SECONDS, TimeUnit.SECONDS));
		assertEquals(List.of(), committedTexts(p));
	}

	@Test
	void testNotStartedRunsOnThisThreadAndReturnsACompletedFuture() {
		Persistence callers = CORE.getPersistence();
		String caller = Thread.currentThread().getName();

		CompletableFuture<Void> run = EXT.runAsync(() -> ran.add(Thread.currentThread().getName() + " own " + (CORE.getPersistence() != callers)));
		CompletableFuture<String> call = EXT.callAsync(() -> "called");

		assertTrue(run.isDone());
		assertTrue(call.isDone());
		assertEquals("called", call.join());
		assertEquals(List.of(caller + " own true"), ran);
		assertSame(callers, CORE.getPersistence());
	}

	@Test
	@SuppressWarnings("static-method")
	void testAPersistenceWithNoUserIsRefused() {
		AbstractPersistence callers = AbstractPersistence.get();
		AbstractHibernatePersistence noUser = (AbstractHibernatePersistence) AbstractPersistence.newInstance();
		noUser.setForThread();
		try {
			assertEquals("runAsync needs the calling thread's persistence to have a user, as it has in a Skyve request, job or background task",
							assertThrows(IllegalStateException.class, () -> EXT.runAsync(() -> { /* nothing */ })).getMessage());
			assertEquals("callAsync needs the calling thread's persistence to have a user, as it has in a Skyve request, job or background task",
							assertThrows(IllegalStateException.class, () -> EXT.callAsync(() -> "nothing")).getMessage());
		}
		finally {
			callers.setForThread();
			noUser.close();
		}
	}

	/** A thread with no persistence bound is refused too, and is not given one. */
	@Test
	@SuppressWarnings("static-method")
	void testAThreadWithNoPersistenceIsRefused() throws InterruptedException {
		AtomicReference<String> message = new AtomicReference<>();
		AtomicReference<Boolean> bound = new AtomicReference<>();
		Thread thread = new Thread(() -> {
			message.set(assertThrows(IllegalStateException.class, () -> EXT.runAsync(() -> { /* nothing */ })).getMessage());
			bound.set(Boolean.valueOf(AbstractPersistence.isPresent()));
		});

		thread.start();
		thread.join(TimeUnit.SECONDS.toMillis(WAIT_SECONDS));

		assertEquals("runAsync needs the calling thread's persistence to have a user, as it has in a Skyve request, job or background task", message.get());
		assertEquals(Boolean.FALSE, bound.get());
	}

	private static AllAttributesPersistent newBean(String text) {
		AllAttributesPersistent result = AllAttributesPersistent.newInstance();
		result.setText(text);
		return result;
	}

	/** The texts of the committed beans, as the persistence sees them with an empty session. */
	private List<String> committedTexts(Persistence persistence) {
		persistence.evictAllCached();
		DocumentQuery q = persistence.newDocumentQuery(aapd);
		q.addBoundProjection(AllAttributesPersistent.textPropertyName);
		q.addBoundOrdering(AllAttributesPersistent.textPropertyName);
		return q.scalarResults(String.class);
	}
}
