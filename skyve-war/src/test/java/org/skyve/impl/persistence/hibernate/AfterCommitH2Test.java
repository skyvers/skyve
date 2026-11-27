package org.skyve.impl.persistence.hibernate;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotSame;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.lang.reflect.Field;
import java.util.ArrayList;
import java.util.List;
import java.util.Set;

import org.hibernate.Session;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.domain.messages.DomainException;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.user.User;
import org.skyve.persistence.DocumentQuery;
import org.skyve.persistence.DynamicPersistence;
import org.skyve.persistence.Persistence;

import jakarta.persistence.EntityManager;
import jakarta.persistence.EntityTransaction;
import jakarta.persistence.RollbackException;
import modules.test.AbstractSkyveTest;
import modules.test.domain.AllAttributesPersistent;

/**
 * {@link AbstractHibernatePersistence#addAfterCommit(org.skyve.util.ThrowingRunnable)} in the transaction lifecycle.
 * The async executor is not started in unit tests, so the actions run on this thread before {@code commit()} returns.
 */
// The Session and EntityManager belong to the test harness persistence, so they are not closed here
@SuppressWarnings("resource")
class AfterCommitH2Test extends AbstractSkyveTest {
	/** What the actions saw, in the order they ran. */
	private final List<String> ran = new ArrayList<>();

	@Test
	void testActionRunsAfterTheCommitAsTheUserInAPersistenceOfItsOwn() {
		AbstractHibernatePersistence ahp = persistence();
		List<Persistence> actionPersistences = new ArrayList<>();
		List<User> actionUsers = new ArrayList<>();
		ahp.save(newBean("saved before the commit"));
		ahp.addAfterCommit(() -> {
			Persistence actionPersistence = CORE.getPersistence();
			actionPersistences.add(actionPersistence);
			actionUsers.add(actionPersistence.getUser());
			ran.add("sees " + committedTexts(actionPersistence));
		});
		assertEquals(List.of(), ran, "not before the commit");

		ahp.commit(false);

		assertEquals(List.of("sees [saved before the commit]"), ran);
		assertNotSame(ahp, actionPersistences.get(0));
		assertSame(u, actionUsers.get(0));
		assertSame(ahp, AbstractPersistence.get(), "the caller's persistence is bound again after commit(false)");
		ahp.begin();
	}

	@Test
	void testActionsWorkIsCommittedInItsOwnTransaction() {
		AbstractHibernatePersistence ahp = persistence();
		ahp.addAfterCommit(() -> CORE.getPersistence().save(newBean("saved by the action")));

		ahp.commit(false);
		ahp.begin();

		assertEquals(List.of("saved by the action"), committedTexts(ahp));
	}

	@Test
	void testNoPersistenceIsBoundAfterCommitTrue() {
		AbstractHibernatePersistence ahp = persistence();
		ahp.addAfterCommit(() -> ran.add("bound " + (CORE.getPersistence() != ahp)));

		ahp.commit(true);

		assertEquals(List.of("bound true"), ran);
		assertFalse(AbstractPersistence.isPresent());
		// give the test harness a persistence with the user again
		AbstractPersistence again = AbstractPersistence.get();
		again.setUser(u);
		again.begin();
	}

	@Test
	void testActionsRunInTheOrderAddedAndAFailureIsRolledBackWithoutStoppingTheRest() {
		AbstractHibernatePersistence ahp = persistence();
		ahp.addAfterCommit(() -> ran.add("first"));
		ahp.addAfterCommit(() -> {
			CORE.getPersistence().save(newBean("saved by the failing action"));
			ran.add("second");
			throw new IllegalStateException("the second action fails");
		});
		ahp.addAfterCommit(() -> ran.add("third sees " + committedTexts(CORE.getPersistence())));

		ahp.commit(false);
		ahp.begin();

		assertEquals(List.of("first", "second", "third sees []"), ran);
		assertEquals(List.of(), committedTexts(ahp));
	}

	/** An Error in an action (here an AssertionError) is handled like an exception, and never reaches the commit. */
	@Test
	void testAnErrorInAnActionIsRolledBackAndDoesNotReachTheCommitOrStopTheRest() {
		AbstractHibernatePersistence ahp = persistence();
		ahp.addAfterCommit(() -> {
			CORE.getPersistence().save(newBean("saved by the action that errs"));
			throw new AssertionError("the action errs");
		});
		ahp.addAfterCommit(() -> ran.add("next sees " + committedTexts(CORE.getPersistence())));

		ahp.commit(false);

		assertEquals(List.of("next sees []"), ran);
		assertSame(ahp, AbstractPersistence.get(), "the caller's persistence is bound again");
		ahp.begin();
	}

	@Test
	void testAnActionAddedByAnActionRunsAfterThatActionsCommit() {
		AbstractHibernatePersistence ahp = persistence();
		ahp.addAfterCommit(() -> {
			Persistence first = CORE.getPersistence();
			first.save(newBean("saved by the first action"));
			first.addAfterCommit(() -> ran.add("second sees " + committedTexts(CORE.getPersistence())));
			ran.add("first");
		});

		ahp.commit(false);
		ahp.begin();

		assertEquals(List.of("first", "second sees [saved by the first action]"), ran);
	}

	@Test
	void testACommitPartWayRunsOnlyTheActionsAddedBeforeIt() {
		AbstractHibernatePersistence ahp = persistence();
		ahp.addAfterCommit(() -> ran.add("before the commit"));
		ahp.commit(false);
		ahp.begin();
		ahp.addAfterCommit(() -> ran.add("after the commit"));

		ahp.rollback();
		ahp.commit(false);
		ahp.begin();

		assertEquals(List.of("before the commit"), ran);
	}

	@Test
	void testRollbackDropsTheActions() {
		AbstractHibernatePersistence ahp = persistence();
		ahp.addAfterCommit(() -> ran.add("ran"));

		ahp.rollback();
		assertNoActionsHeld(ahp);
		// the next transaction's commit does not run them
		ahp.begin();
		ahp.commit(false);
		ahp.begin();

		assertEquals(List.of(), ran);
	}

	@Test
	void testRollbackOfARollbackOnlyTransactionDropsTheActions() {
		AbstractHibernatePersistence ahp = persistence();
		ahp.addAfterCommit(() -> ran.add("ran"));
		ahp.setRollbackOnly();

		// left open, rollback-only, for a Faces page to render
		ahp.rollback();
		assertTrue(transaction(ahp).isActive());
		assertNoActionsHeld(ahp);
		ahp.commit(false);
		ahp.begin();

		assertEquals(List.of(), ran);
	}

	@Test
	void testCommitOfARollbackOnlyTransactionDropsTheActions() {
		AbstractHibernatePersistence ahp = persistence();
		ahp.addAfterCommit(() -> ran.add("ran"));
		ahp.setRollbackOnly();

		ahp.commit(false);
		ahp.begin();
		ahp.commit(false);
		ahp.begin();

		assertEquals(List.of(), ran);
	}

	@Test
	void testBeginOnARollbackOnlyTransactionDropsTheActions() {
		AbstractHibernatePersistence ahp = persistence();
		ahp.addAfterCommit(() -> ran.add("ran"));
		ahp.setRollbackOnly();

		ahp.begin();
		ahp.commit(false);
		ahp.begin();

		assertEquals(List.of(), ran);
	}

	/**
	 * A commit that the provider refuses with RollbackException is logged and not rethrown (Mike is deciding whether
	 * that should throw); either way the actions do not run, now or at the next commit.
	 * As in RollbackOnlyTransactionH2Test, the entity manager is swapped for the call for one whose transaction refuses.
	 */
	@Test
	void testCommitThatTheProviderRollsBackDropsTheActions() throws ReflectiveOperationException {
		AbstractHibernatePersistence ahp = persistence();
		ahp.addAfterCommit(() -> ran.add("ran"));
		EntityManager real = ahp.getEntityManager();
		EntityTransaction refusing = mock(EntityTransaction.class);
		doReturn(Boolean.TRUE).when(refusing).isActive();
		doThrow(new RollbackException("refused by the test")).when(refusing).commit();
		EntityManager refusingManager = mock(EntityManager.class);
		when(refusingManager.getTransaction()).thenReturn(refusing);

		Field em = AbstractHibernatePersistence.class.getDeclaredField("em");
		em.setAccessible(true);
		try {
			em.set(ahp, refusingManager);
			ahp.commit(false);
		}
		finally {
			em.set(ahp, real);
		}
		assertEquals(List.of(), ran);

		// the real transaction is still active, and committing it does not run them either
		ahp.commit(false);
		ahp.begin();
		assertEquals(List.of(), ran);
	}

	/**
	 * A failure to remove the transaction's unique hashes rolls it back and throws, and drops the actions.
	 * The delete cannot be made to fail in H2 for real, so the session is swapped, for the call, for one that refuses
	 * every statement, and a hash is put in the set for the commit to remove.
	 */
	@Test
	@SuppressWarnings("unchecked")
	void testAFailedRemovalOfTheUniqueHashesDropsTheActions() throws ReflectiveOperationException {
		AbstractHibernatePersistence ahp = persistence();
		ahp.addAfterCommit(() -> ran.add("ran"));
		Field session = AbstractHibernatePersistence.class.getDeclaredField("session");
		session.setAccessible(true);
		Field uniqueHashes = AbstractHibernatePersistence.class.getDeclaredField("uniqueHashes");
		uniqueHashes.setAccessible(true);
		Object real = session.get(ahp);
		((Set<String>) uniqueHashes.get(ahp)).add("hash added by the test");
		IllegalStateException refusal = new IllegalStateException("refused by the test");
		Session refusing = mock(Session.class, invocation -> {
			throw refusal;
		});
		try {
			session.set(ahp, refusing);
			// the SQL wraps the session's refusal
			Throwable thrown = assertThrows(DomainException.class, () -> ahp.commit(false));
			while ((thrown != null) && (thrown != refusal)) {
				thrown = thrown.getCause();
			}
			assertSame(refusal, thrown);
		}
		finally {
			session.set(ahp, real);
		}
		assertNoActionsHeld(ahp);

		ahp.begin();
		ahp.commit(false);
		ahp.begin();
		assertEquals(List.of(), ran);
	}

	/**
	 * A dynamic persistence commit that fails after the transaction has committed throws, and drops the actions:
	 * they are taken only once the dynamic commit has returned. The dynamic persistence is swapped for the call.
	 */
	@Test
	void testAFailedDynamicCommitDropsTheActions() throws ReflectiveOperationException {
		AbstractHibernatePersistence ahp = persistence();
		ahp.addAfterCommit(() -> ran.add("ran"));
		Field dynamic = AbstractPersistence.class.getDeclaredField("dynamicPersistence");
		dynamic.setAccessible(true);
		Object real = dynamic.get(ahp);
		DynamicPersistence failing = mock(DynamicPersistence.class);
		IllegalStateException failure = new IllegalStateException("the dynamic commit fails");
		doThrow(failure).when(failing).commit();
		try {
			dynamic.set(ahp, failing);
			assertSame(failure, assertThrows(IllegalStateException.class, () -> ahp.commit(false)));
		}
		finally {
			dynamic.set(ahp, real);
		}
		assertNoActionsHeld(ahp);

		ahp.begin();
		ahp.commit(false);
		ahp.begin();
		assertEquals(List.of(), ran);
	}

	/** Closing without a commit (a persistence left open) drops the actions, with a warning; they are not kept. */
	@Test
	void testCloseWithoutACommitDropsTheActions() throws ReflectiveOperationException {
		AbstractHibernatePersistence other = (AbstractHibernatePersistence) AbstractPersistence.newInstance();
		other.setUser(u);
		other.addAfterCommit(() -> ran.add("ran"));
		assertEquals(1, ((List<?>) afterCommitActions().get(other)).size());

		other.close();

		assertNoActionsHeld(other);
		assertEquals(List.of(), ran);
	}

	@Test
	@SuppressWarnings("static-method")
	void testAddAfterCommitNeedsAUser() {
		AbstractHibernatePersistence noUser = (AbstractHibernatePersistence) AbstractPersistence.newInstance();
		try {
			IllegalStateException e = assertThrows(IllegalStateException.class, () -> noUser.addAfterCommit(() -> { /* nothing */ }));
			assertEquals("addAfterCommit needs the calling thread's persistence to have a user, as it has in a Skyve request, job or background task", e.getMessage());
		}
		finally {
			noUser.close();
		}
	}

	/** The actions are dropped, not held for a later commit. */
	private static void assertNoActionsHeld(AbstractHibernatePersistence ahp) {
		try {
			assertNull(afterCommitActions().get(ahp));
		}
		catch (IllegalAccessException e) {
			throw new AssertionError(e);
		}
	}

	private static Field afterCommitActions() {
		try {
			Field result = AbstractHibernatePersistence.class.getDeclaredField("afterCommitActions");
			result.setAccessible(true);
			return result;
		}
		catch (NoSuchFieldException e) {
			throw new AssertionError(e);
		}
	}

	private static AbstractHibernatePersistence persistence() {
		return (AbstractHibernatePersistence) AbstractPersistence.get();
	}

	private static EntityTransaction transaction(AbstractHibernatePersistence ahp) {
		return ahp.getEntityManager().getTransaction();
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
