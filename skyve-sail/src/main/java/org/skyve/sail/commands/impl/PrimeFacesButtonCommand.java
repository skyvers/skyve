package org.skyve.sail.commands.impl;

import org.skyve.sail.commands.ButtonCommand;

/**
 * Command representing a button interaction in a PrimeFaces UI.
 * <p>
 * Contains parameters for identification and interaction.
 * Used by the PrimeFaces-specific implementation of the test framework.
 *
 * @param id the component identifier
 * @param ajax whether the button triggers an AJAX request
 * @param confirm true to answer yes to a confirmation that shows; PrimeFacesSelenide answers yes to one for false too
 */
public record PrimeFacesButtonCommand(
		String id,
		boolean ajax,
		boolean confirm) implements ButtonCommand {
}
