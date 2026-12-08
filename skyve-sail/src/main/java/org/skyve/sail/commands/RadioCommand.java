package org.skyve.sail.commands;

/**
 * Marker interface for commands representing radio interactions in the UI test framework.
 * <p>
 * Implementations encapsulate parameters required to perform radio actions on different UI technologies.
 */
public interface RadioCommand {

	/**
	 * Returns the zero-based index of the radio option to select.
	 *
	 * @return the option's position in the group, from 0; a position the group does not have fails the step
	 */
	int index();
}
