package org.skyve.impl.metadata.repository.task;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.math.BigDecimal;
import java.math.BigInteger;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.locationtech.jts.geom.Geometry;
import org.skyve.CORE;
import org.skyve.domain.Bean;
import org.skyve.domain.types.DateOnly;
import org.skyve.domain.types.DateTime;
import org.skyve.domain.types.Decimal10;
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.Decimal5;
import org.skyve.domain.types.TimeOnly;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.module.Module;

import modules.kitchensink.domain.AgentGridFixture;
import util.AbstractH2Test;

/**
 * Checks the types the task validator gives fields, inputs and outputs, and which types a target takes.
 */
@SuppressWarnings({"java:S5960", "static-method"}) // assertions are test-only; JUnit runs instance test methods
class TaskTypesH2Test extends AbstractH2Test {
	@Test
	void everyAttributeTypeHasAVariableType() {
		Map<AttributeType, Class<?>> expected = Map.ofEntries(Map.entry(AttributeType.text, String.class),
																Map.entry(AttributeType.memo, String.class),
																Map.entry(AttributeType.markup, String.class),
																Map.entry(AttributeType.colour, String.class),
																Map.entry(AttributeType.id, String.class),
																Map.entry(AttributeType.association, String.class),
																Map.entry(AttributeType.inverseOne, String.class),
																Map.entry(AttributeType.enumeration, String.class),
																Map.entry(AttributeType.content, String.class),
																Map.entry(AttributeType.image, String.class),
																Map.entry(AttributeType.collection, List.class),
																Map.entry(AttributeType.inverseMany, List.class),
																Map.entry(AttributeType.decimal2, Decimal2.class),
																Map.entry(AttributeType.decimal5, Decimal5.class),
																Map.entry(AttributeType.decimal10, Decimal10.class),
																Map.entry(AttributeType.integer, Integer.class),
																Map.entry(AttributeType.longInteger, Long.class),
																Map.entry(AttributeType.bool, Boolean.class),
																Map.entry(AttributeType.date, DateOnly.class),
																Map.entry(AttributeType.time, TimeOnly.class),
																Map.entry(AttributeType.dateTime, DateTime.class),
																Map.entry(AttributeType.timestamp, Timestamp.class),
																Map.entry(AttributeType.geometry, Geometry.class));
		List<Executable> checks = new ArrayList<>();
		for (AttributeType type : AttributeType.values()) {
			checks.add(() -> assertEquals(expected.get(type), TaskTypes.variableType(type), type.toString()));
		}
		assertAll(checks);
	}

	@Test
	void aTypeIsCompatibleWithWhatItCanTake() {
		assertAll(() -> assertTrue(TaskTypes.compatible(Object.class, String.class)),
					() -> assertTrue(TaskTypes.compatible(Integer.class, Object.class)),
					() -> assertTrue(TaskTypes.compatible(Integer.class, Void.class)),
					() -> assertTrue(TaskTypes.compatible(BigDecimal.class, Integer.class)),
					() -> assertTrue(TaskTypes.compatible(BigDecimal.class, Double.class)),
					() -> assertFalse(TaskTypes.compatible(BigDecimal.class, String.class)),
					() -> assertTrue(TaskTypes.compatible(Decimal2.class, BigDecimal.class)),
					() -> assertTrue(TaskTypes.compatible(Decimal10.class, Long.class)),
					() -> assertFalse(TaskTypes.compatible(Decimal5.class, String.class)),
					() -> assertFalse(TaskTypes.compatible(Integer.class, Decimal2.class)),
					() -> assertTrue(TaskTypes.compatible(Integer.class, Short.class)),
					() -> assertTrue(TaskTypes.compatible(Long.class, BigInteger.class)),
					() -> assertFalse(TaskTypes.compatible(Integer.class, BigDecimal.class)),
					() -> assertTrue(TaskTypes.compatible(String.class, AttributeType.class)),
					() -> assertTrue(TaskTypes.compatible(String.class, Bean.class)),
					() -> assertFalse(TaskTypes.compatible(String.class, Boolean.class)),
					() -> assertTrue(TaskTypes.compatible(List.class, ArrayList.class)),
					() -> assertFalse(TaskTypes.compatible(Boolean.class, String.class)));
	}

	@Test
	void aContentFieldTakesAFileAContentIdOrWhatIsNotKnown() {
		assertAll(() -> assertTrue(TaskTypes.accepts(AttributeType.content, Map.class)),
					() -> assertTrue(TaskTypes.accepts(AttributeType.image, String.class)),
					() -> assertTrue(TaskTypes.accepts(AttributeType.content, Object.class)),
					() -> assertTrue(TaskTypes.accepts(AttributeType.image, Void.class)),
					() -> assertFalse(TaskTypes.accepts(AttributeType.content, Boolean.class)),
					() -> assertTrue(TaskTypes.accepts(AttributeType.text, String.class)),
					() -> assertFalse(TaskTypes.accepts(AttributeType.bool, String.class)));
	}

	@Test
	void inputsAndOutputsAreTypedByTheirTypeOrTheirAttribute() {
		Customer c = CORE.getUser().getCustomer();
		Module kitchenSink = c.getModule(AgentGridFixture.MODULE_NAME);
		TaskMetaData task = XMLMetaData.unmarshalTaskString("<task xmlns=\"http://www.skyve.org/xml/task\" name=\"Types\" effect=\"reads\">" +
																"<description>Types.</description>" +
																"<inputs>" +
																	"<input name=\"file\" type=\"content\" />" +
																	"<input name=\"amount\" type=\"decimal2\" required=\"false\" />" +
																	"<input name=\"rowName\" document=\"AgentGridFixtureRow\" attribute=\"name\" />" +
																	"<input name=\"rowNameDefaulted\" document=\"AgentGridFixtureRow\" attribute=\"name\" default=\"x\" />" +
																	"<input name=\"kind\" document=\"AgentGridFixture\" attribute=\"kind\" />" +
																	"<input name=\"needed\" type=\"text\" required=\"true\" />" +
																	"<input name=\"content\" document=\"ConditionsFixture\" attribute=\"content1\" />" +
																	"<input name=\"unresolved\" document=\"AgentGridFixture\" attribute=\"noSuch\" />" +
																	"<input name=\"otherModule\" module=\"test\" document=\"AllAttributesPersistent\" attribute=\"normalInteger\" />" +
																"</inputs>" +
																"<outputs>" +
																	"<output name=\"quantity\" type=\"integer\" />" +
																	"<output name=\"total\" type=\"decimal2\" />" +
																	"<output name=\"rows\" document=\"AgentGridFixture\" attribute=\"rows\" />" +
																	"<output name=\"unresolved\" document=\"AgentGridFixture\" attribute=\"noSuch\" />" +
																	"<output name=\"untyped\" />" +
																"</outputs>" +
																"</task>");
		Map<String, Class<?>> inputs = TaskTypes.inputTypes(c, kitchenSink, task);
		Map<String, Class<?>> outputs = TaskTypes.outputTypes(c, kitchenSink, task);
		assertAll(() -> assertEquals(Map.class, inputs.get("file")),
					() -> assertEquals(Decimal2.class, inputs.get("amount")),
					() -> assertEquals(String.class, inputs.get("rowName")),
					() -> assertEquals(String.class, inputs.get("kind")),
					() -> assertEquals(Map.class, inputs.get("content")),
					() -> assertEquals(Object.class, inputs.get("unresolved")),
					() -> assertEquals(Integer.class, inputs.get("otherModule")),
					() -> assertEquals(List.of("rowName", "needed"), TaskTypes.requiredInputs(c, kitchenSink, task)),
					() -> assertEquals(Integer.class, outputs.get("quantity")),
					// a decimal output keeps its Skyve type, as a variable set from an expression does (gap D33)
					() -> assertEquals(Decimal2.class, outputs.get("total")),
					() -> assertEquals(List.class, outputs.get("rows")),
					() -> assertEquals(Object.class, outputs.get("unresolved")),
					() -> assertEquals(Object.class, outputs.get("untyped")));
	}

	@Test
	void aScanMadeWithoutSayingIsAFullScan() {
		assertTrue(new TaskScan(TaskEffect.reads, List.of(), List.of()).scanned());
	}
}
