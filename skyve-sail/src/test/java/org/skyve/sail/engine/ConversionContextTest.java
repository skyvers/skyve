package org.skyve.sail.engine;

import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verifyNoInteractions;

import org.junit.jupiter.api.Test;
import org.skyve.impl.sail.execution.GenerateEditContext;
import org.skyve.impl.sail.execution.GenerateListContext;

/**
 * The SAIL converter's context generates nothing for a view: the converter reads the metadata, not a page.
 */
class ConversionContextTest {
	/**
	 * Generating a list or an edit view's context does nothing with it.
	 */
	@Test
	@SuppressWarnings("static-method")
	void generatingAViewsContextDoesNothing() {
		ConversionContext context = new ConversionContext();
		GenerateListContext list = mock(GenerateListContext.class);
		GenerateEditContext edit = mock(GenerateEditContext.class);
		context.generate(list);
		context.generate(edit);
		verifyNoInteractions(list, edit);
	}
}
