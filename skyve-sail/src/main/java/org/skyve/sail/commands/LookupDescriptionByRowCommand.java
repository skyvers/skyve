package org.skyve.sail.commands;

/**
 * Marker interface for commands representing lookup description by row interactions in the UI test framework.
 * <p>
 * Implementations encapsulate parameters required to perform lookup description by row actions on different UI technologies.
 */
public interface LookupDescriptionByRowCommand {

	/**
	 * Returns the zero-based index of the row to pick from the lookup description's drop down list.
	 *
	 * @return the row's position in the drop down list, from 0; a row the list does not have fails the step
	 */
	int row();
}
