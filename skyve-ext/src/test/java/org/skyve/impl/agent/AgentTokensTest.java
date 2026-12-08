package org.skyve.impl.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;

import java.time.LocalDateTime;
import java.time.Month;
import java.util.Date;

import org.junit.jupiter.api.Test;
import org.skyve.domain.types.Timestamp;

/**
 * Tests {@link AgentTokens}' hash and its reading of the times that SQL queries give.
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
}
