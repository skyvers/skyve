package org.skyve.sail;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.Mockito.inOrder;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import org.junit.jupiter.api.Test;
import org.mockito.InOrder;

/**
 * Tests the parts of the Vue list grid driver that need no browser: how the Snapshot menu shows a snapshot's name, and
 * how a row is found by its text.
 */
class PrimeFacesVueListGridTest {
	@Test
	@SuppressWarnings("static-method")
	void aSnapshotsLabelIsCutAt45Characters() {
		String fortyFour = "a".repeat(44);
		String fortyFive = "b".repeat(45);
		assertAll(() -> assertEquals(fortyFour, PrimeFacesVueListGrid.truncated(fortyFour)),
					() -> assertEquals(fortyFive + '…', PrimeFacesVueListGrid.truncated(fortyFive)),
					() -> assertEquals("b".repeat(45) + '…', PrimeFacesVueListGrid.truncated(fortyFive + "cd")));
	}

	@Test
	@SuppressWarnings("static-method")
	void aRowIsFoundOnceTheGridHasSettled() {
		PrimeFacesSelenide selenide = mock(PrimeFacesSelenide.class);
		when(Integer.valueOf(selenide.rowContaining("g", "found"))).thenReturn(Integer.valueOf(3));
		when(Integer.valueOf(selenide.rowContaining("g", "lost"))).thenReturn(Integer.valueOf(-1));
		when(Integer.valueOf(selenide.rowContaining("gone", "any"))).thenReturn(Integer.valueOf(-2));
		PrimeFacesVueListGrid grids = new PrimeFacesVueListGrid(selenide);
		int found = grids.rowContaining("g", "found");
		int lost = grids.rowContaining("g", "lost");
		IllegalStateException gone = assertThrows(IllegalStateException.class, () -> grids.rowContaining("gone", "any"));
		InOrder order = inOrder(selenide);
		assertAll(() -> assertEquals(3, found),
					() -> assertEquals(-1, lost),
					() -> assertEquals("The Vue list grid gone is not on the page", gone.getMessage()),
					() -> order.verify(selenide).waitForAjaxResponse(),
					() -> order.verify(selenide).rowContaining("g", "found"));
	}
}
