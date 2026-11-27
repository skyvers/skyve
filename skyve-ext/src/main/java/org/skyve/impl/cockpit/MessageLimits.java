package org.skyve.impl.cockpit;

/**
 * Holds the fixed limits of the cockpit's messages: the edit window, the export delay, the sizes of a message, a
 * mention list, an excerpt, a page and a channel. They are constants, not settings.
 *
 * <p>Public, because skyve-war's message converter and list models use them as the cockpit's own code does.
 */
public final class MessageLimits {
	/** How many minutes after it was posted the author can still edit or delete a message (plan decision 6). */
	public static final int EDIT_WINDOW_MINUTES = 15;

	/** {@link #EDIT_WINDOW_MINUTES} in milliseconds. */
	public static final long EDIT_WINDOW_MILLIS = EDIT_WINDOW_MINUTES * 60_000L;

	/**
	 * How many milliseconds after it was posted a message may be exported to the archive, 20 minutes (plan decision
	 * 51): longer than {@link #EDIT_WINDOW_MINUTES}, so a message is exported only once it can no longer change.
	 */
	public static final long EXPORT_DELAY_MILLIS = 20 * 60_000L;

	/** The most characters a message's text can have (plan decision 27). */
	public static final int MAX_TEXT_LENGTH = 8_000;

	/** The most distinct people one message can mention; the server drops the rest (plan decision 48). */
	public static final int MAX_MENTIONS = 20;

	/** The most people the user directory answers for one search, for the mention list (plan decision 48). */
	public static final int MENTION_LIST_SIZE = 8;

	/**
	 * The most characters of a message's text that a notification and the email digest quote, the ellipsis
	 * included (plan decision 49).
	 */
	public static final int EXCERPT_LENGTH = 300;

	/** How many threads or messages a page holds when the request does not say. */
	public static final int DEFAULT_PAGE_SIZE = 30;

	/** The most threads or messages a page can hold. */
	public static final int MAX_PAGE_SIZE = 100;

	/** The most members a channel can have, its owner included. */
	public static final int MAX_CHANNEL_MEMBERS = 500;

	/**
	 * Disallows instantiation.
	 */
	private MessageLimits() {
		// constants only
	}
}
