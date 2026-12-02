package org.skyve.impl.archive.job;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.List;
import java.util.Objects;
import java.util.stream.Stream;

import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.domain.types.Timestamp;
import org.skyve.persistence.Persistence;

import util.AbstractH2Test;

/**
 * The archive job reads the rows of an archived document not yet exported ({@code archiveTimestamp} is null), and
 * deletes those exported before the retention ({@code archiveTimestamp} before the cutoff), so each admin document that
 * Skyve archives has an index of its own on {@code archiveTimestamp}, and H2 plans both filters, as the job writes them,
 * on it. {@code ADM_Message}'s is checked with the messages' archive.
 */
class ArchiveTimestampIndexH2Test extends AbstractH2Test {
	@Test
	@SuppressWarnings("static-method")
	void theExportAndTheDeleteOfEachArchivedAdminDocumentFilterOnTheIndexOfArchiveTimestamp() {
		assertAll(Stream.of("ADM_Audit", "ADM_MailLog", "ADM_MessageAuditLog").map(table -> () -> {
			Persistence p = CORE.getPersistence();
			String index = ("IDX_" + table + "_archiveTimestamp").toUpperCase();
			String exportPlan = p.newSQL("explain select bizId from " + table + " where bizCustomer = :customer " +
											"and archiveTimestamp is null")
									.putParameter("customer", CUSTOMER, false)
									.scalarResult(String.class);
			String deletePlan = p.newSQL("explain select bizId from " + table + " where bizCustomer = :customer " +
											"and archiveTimestamp <= :cutoff")
									.putParameter("customer", CUSTOMER, false)
									.putParameter("cutoff", new Timestamp())
									.scalarResult(String.class);
			List<String> indexes = p.newSQL("select INDEX_NAME from INFORMATION_SCHEMA.INDEX_COLUMNS " +
												"where upper(TABLE_NAME) = :table and upper(COLUMN_NAME) = 'ARCHIVETIMESTAMP'")
									.putParameter("table", table.toUpperCase(), false)
									.scalarResults(String.class);

			assertAll(table,
						() -> assertEquals(List.of(index), indexes),
						() -> assertTrue(Objects.requireNonNull(exportPlan).contains(index + ": ARCHIVETIMESTAMP IS NULL"), exportPlan),
						() -> assertTrue(Objects.requireNonNull(deletePlan).contains(index + ": ARCHIVETIMESTAMP <="), deletePlan));
		}));
	}
}
