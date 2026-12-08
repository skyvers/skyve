package org.skyve.sail.commands.impl;

import org.skyve.sail.commands.ListGridButtonCommand;

/**
 * Command representing a list grid button interaction in a SmartClient UI.
 * <p>
 * Contains parameters for identification and interaction.
 * Used by the SmartClient-specific implementation of the test framework.
 *
 * @param locator the component identifier
 * @param confirm how to answer a confirmation after clicking: null or true answers yes if one shows, false answers no and one must show
 */
public record SmartClientListGridButtonCommand(
		String locator,
		Boolean confirm) implements ListGridButtonCommand {
}
