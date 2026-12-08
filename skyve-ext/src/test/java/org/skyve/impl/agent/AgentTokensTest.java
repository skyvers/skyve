package org.skyve.impl.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockingDetails;

import java.time.LocalDateTime;
import java.time.Month;
import java.util.ArrayList;
import java.util.Date;
import java.util.List;

import org.junit.jupiter.api.Test;
import org.skyve.domain.Bean;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.agent.AgentTokens.TokenRow;
import org.skyve.impl.persistence.AbstractPersistence;

/**
 * Tests {@link AgentTokens}' hash, its reading of the times that SQL queries give, and its refusal of malformed tokens
 * without a query. The rest, the last-use write's failure included, is tested against H2 in skyve-war
 * ({@code AgentTokenH2Test}).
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
	 * A token that is not the prefix and 49 characters in all is not found, and costs no query (nor a look at the
	 * metadata).
	 */
	@Test
	void aMalformedTokenIsNotFoundWithoutAQuery() throws Exception {
		AbstractPersistence p = mock(AbstractPersistence.class);
		List<TokenRow> found = new ArrayList<>();
		List<Throwable> failures = new ArrayList<>();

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
		});
		thread.setUncaughtExceptionHandler((t, e) -> failures.add(e));
		thread.start();
		thread.join();

		assertAll(() -> assertEquals(List.of(), failures),
					() -> assertEquals(List.of(), found),
					() -> assertEquals(0, mockingDetails(p).getInvocations().size()));
	}

	/**
	 * A bean is being issued only while {@code issue} saves it, so a bean not handed to {@code issue} never is.
	 */
	@Test
	void aBeanIsNotBeingIssuedOutsideIssue() {
		assertFalse(AgentTokens.isBeingIssued(mock(Bean.class)));
	}
}
