package org.skyve.impl.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyBoolean;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.RETURNS_SELF;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.inOrder;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockingDetails;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import java.time.LocalDateTime;
import java.time.Month;
import java.util.ArrayList;
import java.util.Date;
import java.util.List;
import java.util.concurrent.atomic.AtomicBoolean;

import org.junit.jupiter.api.Test;
import org.mockito.InOrder;
import org.skyve.domain.Bean;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.agent.AgentTokens.TokenRow;
import org.skyve.impl.metadata.user.SuperUser;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.persistence.SQL;

/**
 * Tests {@link AgentTokens}' hash, its reading of the times that SQL queries give, its refusal of malformed tokens
 * without a query, and the transaction of its last-use write.
 */
@SuppressWarnings("static-method") // tests are instance methods
class AgentTokensTest {
	/**
	 * The hash is SHA-256 in lower case hexadecimal (the FIPS 180-2 test vector for "abc").
	 */
	@Test
	void theHashIsSha256InLowerCaseHexadecimal() {
		assertEquals("ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad", AgentTokens.hash("abc"));
	}

	/**
	 * A date (as JDBC gives a timestamp column) and a local date time become the same timestamp; null stays null.
	 */
	@Test
	void aDateOrALocalDateTimeIsReadAsATimestamp() {
		LocalDateTime local = LocalDateTime.of(2026, Month.DECEMBER, 9, 10, 30, 15);
		long millis = java.sql.Timestamp.valueOf(local).getTime();

		Timestamp fromDate = AgentTokens.timestamp(new Date(millis));
		Timestamp fromLocal = AgentTokens.timestamp(local);

		assertAll(() -> assertEquals(new Timestamp(millis), fromDate),
					() -> assertEquals(new Timestamp(millis), fromLocal),
					() -> assertNull(AgentTokens.timestamp(null)));
	}

	/**
	 * Any other type of time fails loudly, naming the type.
	 */
	@Test
	void anotherTypeOfTimeFailsLoudly() {
		IllegalStateException e = assertThrows(IllegalStateException.class, () -> AgentTokens.timestamp("2026-12-09"));
		assertEquals("A timestamp column gave a java.lang.String", e.getMessage());
	}

	/**
	 * A token that is not the prefix and 49 characters in all is not found, and costs no query; a well formed one is
	 * looked up.
	 */
	@Test
	void aMalformedTokenIsNotFoundWithoutAQuery() throws Exception {
		AbstractPersistence p = mock(AbstractPersistence.class);
		SQL sql = mock(SQL.class, RETURNS_SELF);
		when(p.newSQL(anyString())).thenReturn(sql);
		when(sql.tupleResults()).thenReturn(List.of());
		List<TokenRow> found = new ArrayList<>();
		List<Integer> queriesForMalformed = new ArrayList<>();

		// a thread of its own, as the mock becomes its persistence
		Thread thread = new Thread(() -> {
			p.setForThread();
			for (String malformed : List.of("",
											AgentTokens.TOKEN_PREFIX + "x".repeat(42),
											AgentTokens.TOKEN_PREFIX + "x".repeat(44),
											"other_" + "x".repeat(43))) {
				TokenRow row = AgentTokens.find(malformed);
				if (row != null) {
					found.add(row);
				}
			}
			queriesForMalformed.add(Integer.valueOf(mockingDetails(p).getInvocations().size()));
			AgentTokens.find(AgentTokens.TOKEN_PREFIX + "x".repeat(43));
		});
		thread.start();
		thread.join();

		assertAll(() -> assertEquals(List.of(), found),
					() -> assertEquals(List.of(Integer.valueOf(0)), queriesForMalformed),
					() -> verify(p).newSQL(anyString()));
	}

	/**
	 * A bean is being issued only while {@code issue} saves it, so a bean not handed to {@code issue} never is.
	 */
	@Test
	void aBeanIsNotBeingIssuedOutsideIssue() {
		assertFalse(AgentTokens.isBeingIssued(mock(Bean.class)));
	}

	/**
	 * The write runs as a super user of the token's customer in a transaction of its own, committed and closed.
	 */
	@Test
	void theWriteCommitsAndClosesItsOwnPersistence() {
		AbstractPersistence p = mock(AbstractPersistence.class);
		SQL sql = mock(SQL.class, RETURNS_SELF);
		when(p.newSQL(anyString())).thenReturn(sql);
		Runnable close = mock(Runnable.class);

		AgentTokens.write(row(), 1_000L, p, close);

		InOrder order = inOrder(p, sql, close);
		order.verify(p).setUser(any(SuperUser.class));
		order.verify(p).begin();
		order.verify(sql).execute();
		order.verify(p).commit(false);
		order.verify(close).run();
		verify(p, never()).rollback();
	}

	/**
	 * When the update fails after the transaction began, the failure propagates and the transaction still ends (commit
	 * ends a rollback-only transaction; Skyve's rollback leaves one open, with its connection) before the persistence
	 * closes.
	 */
	@Test
	void aFailedWriteEndsItsTransactionBeforeClosingAndPropagates() {
		AbstractPersistence p = mock(AbstractPersistence.class);
		SQL sql = mock(SQL.class, RETURNS_SELF);
		when(p.newSQL(anyString())).thenReturn(sql);
		IllegalStateException failure = new IllegalStateException("lock timeout");
		doThrow(failure).when(sql).execute();
		AtomicBoolean active = new AtomicBoolean();
		AtomicBoolean activeAtClose = new AtomicBoolean();
		doAnswer(invocation -> {
			active.set(true);
			return null;
		}).when(p).begin();
		doAnswer(invocation -> {
			active.set(false);
			return null;
		}).when(p).commit(anyBoolean());
		AtomicBoolean closed = new AtomicBoolean();
		Runnable close = () -> {
			activeAtClose.set(active.get());
			closed.set(true);
		};

		TokenRow row = row();
		IllegalStateException thrown = assertThrows(IllegalStateException.class, () -> AgentTokens.write(row, 1_000L, p, close));

		assertAll(() -> assertSame(failure, thrown),
					() -> assertTrue(closed.get(), "the persistence was not closed"),
					() -> assertFalse(activeAtClose.get(), "a transaction was left active when the persistence closed"),
					() -> verify(p, never()).rollback());
	}

	/**
	 * A token as {@code find} gives it.
	 */
	private static TokenRow row() {
		return new TokenRow("token-1", "demo", "alice", "Claude", "read", new Timestamp(), null);
	}
}
