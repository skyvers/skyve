package org.skyve.impl.metadata.repository.task;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.math.BigDecimal;
import java.time.LocalDate;
import java.time.LocalDateTime;
import java.time.LocalTime;
import java.time.Month;

import org.junit.jupiter.api.Test;
import org.locationtech.jts.geom.Geometry;
import org.skyve.domain.types.DateOnly;
import org.skyve.domain.types.DateTime;
import org.skyve.domain.types.Decimal10;
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.Decimal5;
import org.skyve.domain.types.TimeOnly;
import org.skyve.domain.types.Timestamp;
import org.skyve.metadata.model.Attribute.AttributeType;

/**
 * The text readers that the task validator and the runner's converter share (D-D): what each type reads, and what it
 * refuses.
 */
@SuppressWarnings({"static-method", "java:S5960"}) // JUnit assertions belong in this test class.
class TaskLiteralsTest {
	/**
	 * The types written as text are the decimals, the temporal types and geometry; the others are not.
	 */
	@Test
	void theDecimalTemporalAndGeometryTypesConvert() {
		assertAll(() -> assertTrue(TaskLiterals.converts(AttributeType.decimal2)),
					() -> assertTrue(TaskLiterals.converts(AttributeType.decimal5)),
					() -> assertTrue(TaskLiterals.converts(AttributeType.decimal10)),
					() -> assertTrue(TaskLiterals.converts(AttributeType.date)),
					() -> assertTrue(TaskLiterals.converts(AttributeType.time)),
					() -> assertTrue(TaskLiterals.converts(AttributeType.dateTime)),
					() -> assertTrue(TaskLiterals.converts(AttributeType.timestamp)),
					() -> assertTrue(TaskLiterals.converts(AttributeType.geometry)),
					() -> assertFalse(TaskLiterals.converts(AttributeType.text)),
					() -> assertFalse(TaskLiterals.converts(AttributeType.integer)),
					() -> assertFalse(TaskLiterals.converts(AttributeType.bool)));
	}

	/**
	 * A decimal is plain notation with no more places than its type keeps and no more digits than it holds, never
	 * rounded.
	 */
	@Test
	void aDecimalIsPlainAndFitsItsType() {
		assertAll(() -> assertEquals(new Decimal2("12.50"), TaskLiterals.decode(AttributeType.decimal2, "12.50")),
					() -> assertEquals(new Decimal2("-3"), TaskLiterals.decode(AttributeType.decimal2, "-3")),
					() -> assertEquals(new Decimal5("1.12345"), TaskLiterals.decode(AttributeType.decimal5, "1.12345")),
					() -> assertEquals(new Decimal10("1.1234567890"), TaskLiterals.decode(AttributeType.decimal10, "1.1234567890")),
					() -> assertNull(TaskLiterals.decode(AttributeType.decimal2, "12.505"), "more places than it keeps"),
					() -> assertNull(TaskLiterals.decode(AttributeType.decimal2, "1" + "0".repeat(20)), "more digits than it holds"),
					() -> assertNull(TaskLiterals.decode(AttributeType.decimal2, "1e5"), "not plain notation"),
					() -> assertNull(TaskLiterals.decode(AttributeType.decimal2, "abc")));
	}

	/**
	 * Dates, times, date-times and timestamps are read strictly in their one format.
	 */
	@Test
	void aTemporalValueIsReadStrictly() {
		assertAll(() -> assertEquals(new DateOnly(LocalDate.of(2026, Month.DECEMBER, 31)), TaskLiterals.decode(AttributeType.date, "2026-12-31")),
					() -> assertEquals(new TimeOnly(LocalTime.of(13, 45)), TaskLiterals.decode(AttributeType.time, "13:45:00")),
					() -> assertEquals(new DateTime(LocalDateTime.of(2026, Month.DECEMBER, 31, 13, 45)), TaskLiterals.decode(AttributeType.dateTime, "2026-12-31T13:45:00")),
					() -> assertEquals(new Timestamp(LocalDateTime.of(2026, Month.DECEMBER, 31, 13, 45)), TaskLiterals.decode(AttributeType.timestamp, "2026-12-31T13:45:00")),
					() -> assertNull(TaskLiterals.decode(AttributeType.date, "2026-02-30"), "no such day"),
					() -> assertNull(TaskLiterals.decode(AttributeType.date, "31/12/2026"), "another format"),
					() -> assertNull(TaskLiterals.decode(AttributeType.time, "25:00:00")),
					() -> assertNull(TaskLiterals.decode(AttributeType.dateTime, "2026-12-31 13:45:00")));
	}

	/**
	 * A geometry is Well-Known Text; another type is not read at all.
	 */
	@Test
	void aGeometryIsWellKnownTextAndOtherTypesAreNotRead() {
		assertAll(() -> assertInstanceOf(Geometry.class, TaskLiterals.decode(AttributeType.geometry, "POINT (1 2)")),
					() -> assertNull(TaskLiterals.decode(AttributeType.geometry, "POINT")),
					() -> assertNull(TaskLiterals.decode(AttributeType.text, "text")));
	}

	/**
	 * Each decimal type's scale and precision are its Skyve type's, and a decimal fits only within both.
	 */
	@Test
	void eachDecimalTypeHasItsScaleAndPrecision() {
		assertAll(() -> assertEquals(2, TaskLiterals.scale(AttributeType.decimal2)),
					() -> assertEquals(5, TaskLiterals.scale(AttributeType.decimal5)),
					() -> assertEquals(10, TaskLiterals.scale(AttributeType.decimal10)),
					() -> assertEquals(Decimal2.PRECISION, TaskLiterals.precision(AttributeType.decimal2)),
					() -> assertEquals(Decimal5.PRECISION, TaskLiterals.precision(AttributeType.decimal5)),
					() -> assertEquals(Decimal10.PRECISION, TaskLiterals.precision(AttributeType.decimal10)),
					() -> assertThrows(IllegalArgumentException.class, () -> TaskLiterals.scale(AttributeType.text)),
					() -> assertThrows(IllegalArgumentException.class, () -> TaskLiterals.precision(AttributeType.text)),
					() -> assertTrue(TaskLiterals.fits(new BigDecimal("1.5"), AttributeType.decimal2)),
					() -> assertFalse(TaskLiterals.fits(new BigDecimal("1E+3"), AttributeType.decimal2), "a negative scale"));
	}
}
