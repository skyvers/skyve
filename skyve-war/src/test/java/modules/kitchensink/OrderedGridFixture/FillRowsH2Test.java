package modules.kitchensink.OrderedGridFixture;

import static org.junit.jupiter.api.Assertions.assertEquals;

import java.util.ArrayList;
import java.util.List;

import org.junit.jupiter.api.Test;

import modules.kitchensink.OrderedGridFixture.actions.FillRows;
import modules.kitchensink.domain.OrderedGridFixture;
import modules.kitchensink.domain.OrderedGridFixtureRow;
import modules.test.AbstractSkyveTest;

/**
 * The Fill Rows action of the ordered grid fixture, which the kitchen-sink SAIL suite's grid-rows member uses (decision
 * 182): it adds rows "Row 01" to "Row 55" after any rows the fixture has, so a script can find a row past the 50 an
 * agent's observation of the grid shows.
 */
class FillRowsH2Test extends AbstractSkyveTest {
	/**
	 * The action adds 55 rows, named "Row 01" to "Row 55" in order, after the fixture's own row, and returns the fixture.
	 */
	@Test
	@SuppressWarnings("static-method")
	void itAdds55RowsAfterAnyTheFixtureHas() {
		OrderedGridFixture fixture = OrderedGridFixture.newInstance();
		OrderedGridFixtureRow own = OrderedGridFixtureRow.newInstance();
		own.setName("Own");
		fixture.addRowsElement(own);

		OrderedGridFixture result = new FillRows().execute(fixture, null).getBean();

		List<String> expected = new ArrayList<>();
		expected.add("Own");
		for (int n = 1; n <= 55; n++) {
			expected.add(String.format("Row %02d", Integer.valueOf(n)));
		}
		assertEquals(expected, result.getRows().stream().map(OrderedGridFixtureRow::getName).toList());
	}
}
