package org.skyve.sail.commands;

/**
 * Marker interface for commands representing text interactions in the UI test framework.
 * <p>
 * Implementations encapsulate parameters required to perform text actions on different UI technologies.
 */
public interface TextCommand {

	/**
	 * Returns the text to enter, or null to clear the field.
	 *
	 * @return the text, or {@code null}, which leaves the field empty as an empty text does
	 */
	String value();

	/**
	 * Returns true to type the text key by key, false to enter it as a value (set, or typed and committed, as the
	 * renderer does).
	 *
	 * @return {@code true} to type the text and stay in the field, as a lookup's search does to keep its suggestions;
	 * 			{@code false} to enter it and leave the field, so that its change handlers run and the value is committed
	 */
	boolean keyPresses();
}
