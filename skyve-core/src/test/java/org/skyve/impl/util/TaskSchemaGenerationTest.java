package org.skyve.impl.util;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.stream.Stream;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

/**
 * Tests how {@link XMLMetaData#generateSchemas(Path)}, which {@link XMLMetaData#main(String[])} runs, makes the
 * required string attributes of {@code task.xsd} refuse a blank value, and that the schema in the tree was generated
 * that way.
 */
@SuppressWarnings("static-method")
class TaskSchemaGenerationTest {
	/** skyve-core's copy of task.xsd; SchemaCopiesTest keeps skyve-war's equal to it. */
	private static final Path TASK_XSD = Path.of("src", "test", "resources", "schemas", "task.xsd");

	private static final String REQUIRED_STRING = "type=\"xs:string\" use=\"required\"";

	@Test
	void everyRequiredStringAttributeIsMadeNonBlank() {
		String generated = """
				<?xml version="1.0" standalone="yes"?>
				<xs:schema version="1.0" targetNamespace="http://www.skyve.org/xml/task">
				  <xs:complexType name="set">
				    <xs:attribute name="binding" type="xs:string" use="required"/>
				    <xs:attribute name="grid" type="xs:string"/>
				  </xs:complexType>
				</xs:schema>
				""";

		String result = XMLMetaData.refuseBlankRequiredTaskAttributes(generated);

		assertAll(() -> assertTrue(result.contains("<xs:attribute name=\"binding\" type=\"tns:nonBlank\" use=\"required\"/>"), result),
					() -> assertTrue(result.contains("<xs:attribute name=\"grid\" type=\"xs:string\"/>"), "optional stays a string"),
					() -> assertTrue(result.contains("""
							  <xs:simpleType name="nonBlank">
							    <xs:restriction base="xs:string">
							      <xs:pattern value="\\s*\\S[\\s\\S]*"/>
							    </xs:restriction>
							  </xs:simpleType>
							</xs:schema>
							"""), result));
	}

	@Test
	void aSchemaThatIsNotTaskXsdAsGeneratedFailsLoudly() {
		assertAll(() -> assertThrows(IllegalStateException.class,
										() -> XMLMetaData.refuseBlankRequiredTaskAttributes("<xs:schema></xs:schema>")),
					() -> assertThrows(IllegalStateException.class,
										() -> XMLMetaData.refuseBlankRequiredTaskAttributes("<a " + REQUIRED_STRING + "/>")));
	}

	/**
	 * Generating the schemas writes one file for each namespace, and the task.xsd written is the tree's, so the tree's
	 * copy is up to date with the task model.
	 *
	 * @param folder	where the schemas are generated
	 * @throws Exception	if they cannot be
	 */
	@Test
	void generatingTheSchemasWritesTheTreesTaskXsd(@TempDir Path folder) throws Exception {
		XMLMetaData.generateSchemas(folder);

		List<String> names = new ArrayList<>();
		try (Stream<Path> files = Files.list(folder)) {
			files.forEach(file -> names.add(String.valueOf(file.getFileName())));
		}
		names.sort(null);
		String generated = Files.readString(folder.resolve("task.xsd"), StandardCharsets.UTF_8);
		String tree = Files.readString(TASK_XSD, StandardCharsets.UTF_8);
		assertAll(() -> assertEquals(List.of("behaviour.xsd", "common.xsd", "customer.xsd", "document.xsd", "module.xsd",
												"router.xsd", "sail.xsd", "task.xsd", "view.xsd"),
										names),
					() -> assertEquals(tree, generated, "the tree's task.xsd is not as generated; run XMLMetaData.main and copy it"));
	}

	@Test
	void theTreesTaskXsdWasGeneratedWithNonBlankRequiredAttributes() throws IOException {
		String xsd = Files.readString(TASK_XSD, StandardCharsets.UTF_8);

		assertAll(() -> assertFalse(xsd.contains(REQUIRED_STRING), "a required string attribute can be blank"),
					() -> assertTrue(xsd.contains("<xs:simpleType name=\"" + XMLMetaData.NON_BLANK_TYPE + "\">"), "no nonBlank type"));
	}
}
