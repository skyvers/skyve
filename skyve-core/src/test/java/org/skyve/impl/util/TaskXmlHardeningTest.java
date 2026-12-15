package org.skyve.impl.util;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.time.Duration;

import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.skyve.metadata.MetaDataException;

/**
 * Pins that the task parser ({@link XMLMetaData#unmarshalTaskString}), which reads stored tasks' XML that users wrote,
 * neither reads an external entity nor expands entities without end (review N1): the JAXB runtime's secure processing
 * refuses both, and this fails should that change.
 */
class TaskXmlHardeningTest {
	/** A task's root, up to its description's text. */
	private static final String START = "<task xmlns=\"" + XMLMetaData.TASK_NAMESPACE + "\" name=\"Hardened\" effect=\"reads\"><description>";
	/** A task's root, from its description's text. */
	private static final String END = "</description><steps><find document=\"AgentFixture\" /></steps></task>";

	/**
	 * An external entity is not read: the parse fails, and nothing of the file it names reaches the message.
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit runs instance methods
	void anExternalEntityIsNotRead() {
		String xml = "<?xml version=\"1.0\"?><!DOCTYPE task [<!ENTITY outside SYSTEM \"file:///etc/hosts\">]>" + START + "&outside;" + END;

		MetaDataException e = assertThrows(MetaDataException.class, () -> XMLMetaData.unmarshalTaskString(xml));

		String message = messages(e);
		assertAll(() -> assertTrue(message.contains("accessExternalDTD"), message),
					() -> assertFalse(message.contains("localhost"), message));
	}

	/**
	 * Entities nested to expand ten billion times are refused at the parser's expansion limit, promptly.
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit runs instance methods
	void entitiesAreNotExpandedWithoutEnd() {
		StringBuilder doctype = new StringBuilder("<?xml version=\"1.0\"?><!DOCTYPE task [<!ENTITY e0 \"lol\">");
		for (int i = 1; i <= 10; i++) {
			doctype.append("<!ENTITY e").append(i).append(" \"").append(("&e" + (i - 1) + ';').repeat(10)).append("\">");
		}
		String xml = doctype.append("]>").append(START).append("&e10;").append(END).toString();

		MetaDataException e = Assertions.assertTimeoutPreemptively(Duration.ofSeconds(30),
																	() -> assertThrows(MetaDataException.class, () -> XMLMetaData.unmarshalTaskString(xml)));

		String message = messages(e);
		assertTrue(message.contains("64000"), message);
	}

	/**
	 * Returns the messages of an exception and its causes, one a line.
	 *
	 * @param e the exception
	 * @return the messages
	 */
	private static String messages(Throwable e) {
		StringBuilder result = new StringBuilder();
		for (Throwable t = e; t != null; t = t.getCause()) {
			result.append(t.getMessage()).append('\n');
		}
		return result.toString();
	}
}
