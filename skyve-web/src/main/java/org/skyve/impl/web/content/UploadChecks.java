package org.skyve.impl.web.content;

import java.util.regex.Pattern;

import org.skyve.impl.metadata.view.widget.bound.input.ContentCapture;
import org.skyve.impl.metadata.view.widget.bound.input.ContentDisplay;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.content.ContentMediaClassifier.ContentMediaKind;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The checks every upload of a file makes before it is stored: its size against the limit of its upload category, its
 * name against the category's whitelist and for hidden segments, and, for an image or video category, its media kind.
 * The browser's upload pages and the agent's {@code attach} both make them, each with its own messages.
 *
 * <p>The limits are the {@code UPLOADS_*} settings of {@link UtilImpl}, read at each call.
 */
public final class UploadChecks {
	/** The number of bytes in a megabyte, as the upload limits count them. */
	public static final long MB_IN_BYTES = 1024L * 1024L;

	/**
	 * Prevents instances: the checks are static.
	 */
	private UploadChecks() {
	}

	/**
	 * Answers the upload category of a file uploaded to a bound content widget through its primary way in: a camera
	 * capture or an image display takes images, a video capture or a video display takes videos, and anything else
	 * takes content. This is the category the browser's upload page selects when it opens for the widget: keep it in
	 * step with {@code UnifiedUploadState.categoryFor}, which {@code ContentUploadView} applies to the widget's primary
	 * affordance; {@code UploadChecksPinTest.eachDisplayAndCaptureSelectsItsCategorysLimits} pins the two together.
	 *
	 * @param display the widget's resolved display
	 * @param capture the widget's resolved capture
	 * @return the upload category
	 */
	public static @Nonnull UploadCategory boundCategory(@Nonnull ContentDisplay display, @Nonnull ContentCapture capture) {
		if (ContentCapture.camera.equals(capture)) {
			return UploadCategory.image;
		}
		if (ContentCapture.video.equals(capture)) {
			return UploadCategory.video;
		}
		if (ContentDisplay.image.equals(display)) {
			return UploadCategory.image;
		}
		if (ContentDisplay.video.equals(display)) {
			return UploadCategory.video;
		}
		return UploadCategory.content;
	}

	/**
	 * Answers the largest file, in megabytes, an upload category takes.
	 *
	 * @param category the upload category
	 * @return the limit in megabytes
	 */
	public static int maximumSizeInMB(@Nonnull UploadCategory category) {
		return switch (category) {
			case image -> UtilImpl.UPLOADS_IMAGE_MAXIMUM_SIZE_IN_MB;
			case video -> UtilImpl.UPLOADS_VIDEO_MAXIMUM_SIZE_IN_MB;
			case file -> UtilImpl.UPLOADS_FILE_MAXIMUM_SIZE_IN_MB;
			case content -> UtilImpl.UPLOADS_CONTENT_MAXIMUM_SIZE_IN_MB;
		};
	}

	/**
	 * Answers the case-insensitive whitelist an upload category checks file names against.
	 *
	 * @param category the upload category
	 * @return the whitelist regex, or {@code null} when names are not restricted by one
	 */
	public static @Nullable String whitelistRegex(@Nonnull UploadCategory category) {
		return switch (category) {
			case image -> UtilImpl.UPLOADS_IMAGE_WHITELIST_REGEX;
			case video -> UtilImpl.UPLOADS_VIDEO_WHITELIST_REGEX;
			case file -> UtilImpl.UPLOADS_FILE_WHITELIST_REGEX;
			case content -> UtilImpl.UPLOADS_CONTENT_WHITELIST_REGEX;
		};
	}

	/**
	 * Answers whether a file is larger than a limit; a file exactly at the limit is not.
	 *
	 * @param size the file's size in bytes
	 * @param maximumSizeInBytes the limit in bytes
	 * @return {@code true} when the file is too large
	 */
	public static boolean isTooLarge(long size, long maximumSizeInBytes) {
		return size > maximumSizeInBytes;
	}

	/**
	 * Answers whether a file name may be uploaded: it matches the whitelist, if there is one, case-insensitively, and
	 * neither it nor any of its path segments starts with a dot. A missing name is allowed (the upload names nothing).
	 * A regex that does not compile is refused at startup.
	 *
	 * @param name the file name or path, or {@code null} when none was given
	 * @param whitelistRegex the whitelist, or {@code null} for none
	 * @return {@code true} when the name is allowed
	 */
	public static boolean isFileNameAllowed(@Nullable String name, @Nullable String whitelistRegex) {
		if (name == null) {
			return true;
		}
		if ((whitelistRegex != null) &&
				(! Pattern.compile(whitelistRegex, Pattern.CASE_INSENSITIVE | Pattern.MULTILINE).matcher(name).matches())) {
			return false;
		}
		// Always disallow files starting with . or any path segment starting with .
		return ! (name.startsWith(".") || name.contains("/.") || name.contains("\\."));
	}

	/**
	 * Answers whether a file is of the media kind its upload category requires: an image for the image category, a
	 * video for the video category, and anything for the others. The kind is classified from the content type, or
	 * from the name's extension when the type says nothing.
	 *
	 * @param category the upload category
	 * @param contentType the file's content type, or {@code null} when unknown
	 * @param fileName the file's name, or {@code null} when unknown
	 * @return {@code true} when the file is of the kind required
	 */
	public static boolean isMediaKindAllowed(@Nonnull UploadCategory category, @Nullable String contentType, @Nullable String fileName) {
		ContentMediaKind required = switch (category) {
			case image -> ContentMediaKind.image;
			case video -> ContentMediaKind.video;
			case file, content -> null;
		};
		return (required == null) || required.equals(ContentMediaClassifier.classify(contentType, fileName));
	}
}
