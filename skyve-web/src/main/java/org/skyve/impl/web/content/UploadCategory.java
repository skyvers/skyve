package org.skyve.impl.web.content;

/**
 * The upload configuration bucket a file is checked against: each one has its own size limit and whitelist
 * ({@link UploadChecks#maximumSizeInMB}, {@link UploadChecks#whitelistRegex}), for the browser's upload pages and the
 * agent's {@code attach} alike.
 */
@SuppressWarnings("java:S115") // Values intentionally match lower-case upload configuration keys.
public enum UploadCategory {
	/**
	 * Action-file upload configuration.
	 */
	file,

	/**
	 * Managed-content upload configuration.
	 */
	content,

	/**
	 * Image upload/crop/camera configuration.
	 */
	image,

	/**
	 * Video upload/capture configuration.
	 */
	video
}
