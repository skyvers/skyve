package modules.kitchensink.VueListGridFixture;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;

import java.math.BigDecimal;
import java.time.LocalDate;
import java.time.Month;
import java.util.List;

import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.domain.messages.ValidationException;
import org.skyve.domain.types.DateOnly;
import org.skyve.persistence.DocumentQuery;

import modules.kitchensink.VueListGridFixture.actions.CountSelection;
import modules.kitchensink.VueListGridFixture.actions.DeleteRows;
import modules.kitchensink.VueListGridFixture.actions.MakeRows;
import modules.kitchensink.domain.ListAttributes;
import modules.kitchensink.domain.ListAttributes.ConstantEnum;
import modules.kitchensink.domain.VueListGridFixture;
import util.AbstractH2Test;

/**
 * Tests the Vue List Grid Fixture's actions, which make and delete the tagged rows its grids list and count its grid's
 * selections, for the Vue list grid SAIL suite. The first row's image is not checked here: the H2 tests' content
 * manager is a no-op, which gives the image no content id (the suite's list view member checks the thumbnail).
 */
@SuppressWarnings("static-method")
class VueListGridFixtureH2Test extends AbstractH2Test {
	private static VueListGridFixture fixture(String tag, Integer rowCount) {
		VueListGridFixture result = VueListGridFixture.newInstance();
		result.setTag(tag);
		result.setRowCount(rowCount);
		return result;
	}

	/** The rows with the tag, in the order of their Normal Integer. */
	private static List<ListAttributes> rows(String tag) {
		DocumentQuery query = CORE.getPersistence().newDocumentQuery(ListAttributes.MODULE_NAME, ListAttributes.DOCUMENT_NAME);
		query.getFilter().addEquals(ListAttributes.idPropertyName, tag);
		query.addBoundOrdering(ListAttributes.normalIntegerPropertyName);
		return query.beanResults();
	}

	@Test
	void makeRowsMakesTheTaggedRows() throws Exception {
		VueListGridFixture fixture = fixture("make", Integer.valueOf(4));
		new MakeRows().execute(fixture, null);
		List<ListAttributes> rows = rows("make");
		ListAttributes first = rows.get(0);
		ListAttributes fourth = rows.get(3);
		assertAll(() -> assertEquals("Made 4 rows", fixture.getOutcome()),
					() -> assertEquals(4, rows.size()),
					() -> assertEquals("make 01", first.getText()),
					() -> assertEquals(Integer.valueOf(1), first.getNormalInteger()),
					() -> assertEquals(0, new BigDecimal("1.25").compareTo(first.getDecimal2().bigDecimalValue())),
					() -> assertEquals(ConstantEnum.one1, first.getConstantEnum()),
					() -> assertEquals(Boolean.TRUE, first.getBooleanFlag()),
					() -> assertEquals(new DateOnly(LocalDate.of(2026, Month.JANUARY, 1)), first.getDate()),
					() -> assertEquals("<b>Bold 1</b>", first.getMarkup()),
					() -> assertEquals("Memo 1", first.getMemo()),
					() -> assertEquals("make 04", fourth.getText()),
					() -> assertEquals(0, new BigDecimal("5").compareTo(fourth.getDecimal2().bigDecimalValue())),
					() -> assertEquals(ConstantEnum.one1, fourth.getConstantEnum()),
					() -> assertEquals(Boolean.FALSE, fourth.getBooleanFlag()),
					() -> assertNull(fourth.getImage()));
	}

	@Test
	void makeRowsReplacesTheTagsRowsAndMakesTwelveByDefault() throws Exception {
		new MakeRows().execute(fixture("again", Integer.valueOf(3)), null);
		VueListGridFixture fixture = fixture("again", null);
		new MakeRows().execute(fixture, null);
		assertAll(() -> assertEquals("Made 12 rows", fixture.getOutcome()),
					() -> assertEquals(12, rows("again").size()));
	}

	@Test
	void makeRowsRefusesNoTagAndCountsOutside1To200() {
		MakeRows make = new MakeRows();
		VueListGridFixture blank = fixture(" ", Integer.valueOf(2));
		VueListGridFixture zero = fixture("count", Integer.valueOf(0));
		VueListGridFixture overMax = fixture("count", Integer.valueOf(201));
		ValidationException noTag = assertThrows(ValidationException.class, () -> make.execute(blank, null));
		ValidationException none = assertThrows(ValidationException.class, () -> make.execute(zero, null));
		ValidationException tooMany = assertThrows(ValidationException.class, () -> make.execute(overMax, null));
		assertAll(() -> assertEquals("Enter a tag for the rows", noTag.getMessages().get(0).getText()),
					() -> assertEquals("Make between 1 and 200 rows", none.getMessages().get(0).getText()),
					() -> assertEquals("Make between 1 and 200 rows", tooMany.getMessages().get(0).getText()),
					() -> assertEquals(List.of(), rows("count")));
	}

	@Test
	void deleteRowsDeletesOnlyTheTagsRows() throws Exception {
		new MakeRows().execute(fixture("mine", Integer.valueOf(2)), null);
		new MakeRows().execute(fixture("theirs", Integer.valueOf(3)), null);
		VueListGridFixture fixture = fixture("mine", null);
		new DeleteRows().execute(fixture, null);
		DeleteRows delete = new DeleteRows();
		VueListGridFixture untagged = fixture(null, null);
		assertAll(() -> assertEquals("Deleted 2 rows", fixture.getOutcome()),
					() -> assertEquals(List.of(), rows("mine")),
					() -> assertEquals(3, rows("theirs").size()),
					() -> assertThrows(ValidationException.class, () -> delete.execute(untagged, null)));
	}

	@Test
	void countSelectionCountsFromNone() {
		VueListGridFixture fixture = VueListGridFixture.newInstance();
		fixture.setSelections(null);
		new CountSelection().execute(fixture, null);
		Integer once = fixture.getSelections();
		new CountSelection().execute(fixture, null);
		assertAll(() -> assertEquals(Integer.valueOf(1), once),
					() -> assertEquals(Integer.valueOf(2), fixture.getSelections()));
	}
}
