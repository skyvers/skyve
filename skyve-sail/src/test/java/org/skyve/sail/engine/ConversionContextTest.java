package org.skyve.sail.engine;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.mockito.Mockito.mock;

import org.junit.jupiter.api.Test;
import org.skyve.impl.sail.execution.GenerateEditContext;
import org.skyve.impl.sail.execution.GenerateListContext;

/**
 * Tests {@link ConversionContext}: the SAIL converter's context of a view.
 */
@SuppressWarnings("static-method")
class ConversionContextTest {
	/**
	 * The converter generates nothing for a list or an edit view, which the web executors generate for their browser:
	 * a context asked to does nothing and is left as it was.
	 */
	@Test
	void aContextGeneratesNothing() {
		ConversionContext context = new ConversionContext();
		assertAll(() -> assertDoesNotThrow(() -> context.generate(mock(GenerateListContext.class))),
					() -> assertDoesNotThrow(() -> context.generate(mock(GenerateEditContext.class))),
					() -> assertNull(context.getConversation()));
	}
}
