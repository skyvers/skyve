package org.skyve.sail.commands;

/**
 * Marker interface for commands representing text interactions in the UI test framework.
 * <p>
 * Implementations encapsulate parameters required to perform text actions on different UI technologies.
 */
public interface TextCommand {

	/**
	 * Returns the text to enter, or null to clear the field.
	 */
	String value();

	/**
	 * Returns true to type the text key by key, false to enter it as a value (set, or typed and committed, as the
	 * renderer does).
	 */
	boolean keyPresses();
}
