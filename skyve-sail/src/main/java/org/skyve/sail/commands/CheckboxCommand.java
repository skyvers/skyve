package org.skyve.sail.commands;

/**
 * Marker interface for commands representing checkbox interactions in the UI test framework.
 * <p>
 * Implementations encapsulate parameters required to perform checkbox actions on different UI technologies.
 */
public interface CheckboxCommand {

	/**
	 * Returns the state to set: checked, unchecked, or null for a tri-state check box's third state (neither).
	 *
	 * @return {@code true}, {@code false}, or {@code null} for the third state; the box is clicked only until it shows
	 * 			this state
	 */
	Boolean value();
}
