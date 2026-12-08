package org.skyve.sail.commands;

/**
 * Marker interface for commands representing data grid select interactions in the UI test framework.
 * <p>
 * Implementations encapsulate parameters required to perform data grid select actions on different UI technologies.
 */
public interface DataGridSelectCommand {

	/**
	 * Returns the zero-based index of the data grid row to select.
	 *
	 * @return the row's position in the grid, from 0; a row the grid does not have fails the step
	 */
	int row();
}
