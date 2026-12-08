package org.skyve.sail.commands;

/**
 * Marker interface for commands representing select one interactions in the UI test framework.
 * <p>
 * Implementations encapsulate parameters required to perform select one actions on different UI technologies.
 */
public interface SelectOneCommand {

	/**
	 * Returns the zero-based index of the option to select.
	 *
	 * @return the option's position in the drop down list, from 0, as the list shows the options; a position the list
	 * 			does not have fails the step
	 */
	int index();
}
