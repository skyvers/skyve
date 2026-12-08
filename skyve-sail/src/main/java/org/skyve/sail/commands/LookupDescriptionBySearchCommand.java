package org.skyve.sail.commands;

/**
 * Marker interface for commands representing lookup description by search interactions in the UI test framework.
 * <p>
 * Implementations encapsulate parameters required to perform lookup description by search actions on different UI technologies.
 */
public interface LookupDescriptionBySearchCommand {

	/**
	 * Returns the text to type into the lookup description, whose first suggestion is then picked.
	 *
	 * @return the search text; a search that shows no suggestion fails the step
	 */
	String search();
}
