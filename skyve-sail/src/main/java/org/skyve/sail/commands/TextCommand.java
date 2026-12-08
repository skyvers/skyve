package org.skyve.sail.commands;

/**
 * Marker interface for commands representing text interactions in the UI test framework.
 * <p>
 * Implementations encapsulate parameters required to perform text actions on different UI technologies.
 */
public interface TextCommand {

	/**
	 * Returns the text to enter.
	 *
	 * @return the text to enter
	 */
	String value();

	/**
	 * Returns whether the text is typed key by key rather than set as a value.
	 *
	 * @return whether the text is typed key by key rather than set as a value
	 */
	boolean keyPresses();
}
