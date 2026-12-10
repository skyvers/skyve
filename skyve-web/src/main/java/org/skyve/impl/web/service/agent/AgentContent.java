package org.skyve.impl.web.service.agent;

import java.util.Base64;
import java.util.LinkedHashMap;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.regex.Pattern;

import org.skyve.content.AttachmentContent;
import org.skyve.impl.web.content.UploadChecks;
import org.skyve.impl.web.faces.views.UnifiedUploadState.UploadCategory;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The files of content and image fields as the agent service gives and takes them: a field's value in the
 * observation ({@code fileName}, {@code contentType} and {@code size}, never the bytes), the checks a file given to
 * {@code attach} passes before it is stored, and what {@code download} answers.
 *
 * <p>{@code download}'s result holds the file's bytes in base64 under {@value #DATA_KEY}, which the MCP transport moves
 * into an image content block or an embedded resource ({@link #isImageBlock}); its structured content is the rest.
 *
 * <p>Threading: thread-safe; stateless.
 */
public final class AgentContent {
	/** The key of a downloaded file's field binding. */
	public static final String BINDING_KEY = AgentTools.BINDING_KEY;
	/** The key of a file's name. */
	public static final String FILE_NAME_KEY = "fileName";
	/** The key of a file's media type. */
	public static final String CONTENT_TYPE_KEY = "contentType";
	/** The key of a file's size in bytes. */
	public static final String SIZE_KEY = "size";
	/** The key of a downloaded file's bytes in base64, which the MCP transport moves out of the structured content. */
	public static final String DATA_KEY = "data";
	/** The largest file {@code download} gives, in bytes (1 MiB); a larger one is refused {@value AgentRefusal#TOO_LARGE}. */
	public static final int DOWNLOAD_MAXIMUM_BYTES = 1024 * 1024;
	/** The media type of a file whose stored type is unknown. */
	static final String UNKNOWN_CONTENT_TYPE = "application/octet-stream";

	/** The image types an MCP client can show as an image block, as the model APIs take them. */
	private static final Set<String> IMAGE_BLOCK_TYPES = Set.of("image/png", "image/jpeg", "image/gif", "image/webp");
	/** A media type, {@code type/subtype}, with optional parameters. */
	private static final Pattern MEDIA_TYPE = Pattern.compile("[A-Za-z0-9][A-Za-z0-9!#$&^_.+-]*/[A-Za-z0-9][A-Za-z0-9!#$&^_.+-]*(\\s*;.*)?");

	/**
	 * Prevents instances: the operations are static.
	 */
	private AgentContent() {
	}

	/**
	 * Decides whether a file goes back to an MCP client as an image content block: a PNG, JPEG, GIF or WebP image.
	 * Any other file, an SVG image included, goes back as an embedded resource.
	 *
	 * @param contentType the file's media type, with any parameters, or {@code null} when unknown
	 * @return {@code true} for an image block
	 */
	public static boolean isImageBlock(@Nullable String contentType) {
		return IMAGE_BLOCK_TYPES.contains(mediaType(contentType));
	}

	/**
	 * Returns a media type without its parameters, trimmed and in lower case.
	 *
	 * @param contentType the media type, with any parameters, or {@code null} when unknown
	 * @return the bare type, or {@value #UNKNOWN_CONTENT_TYPE} when unknown or blank; never {@code null}
	 */
	public static @Nonnull String mediaType(@Nullable String contentType) {
		if (contentType == null) {
			return UNKNOWN_CONTENT_TYPE;
		}
		int semicolon = contentType.indexOf(';');
		String result = ((semicolon < 0) ? contentType : contentType.substring(0, semicolon)).strip().toLowerCase(Locale.ROOT);
		return result.isEmpty() ? UNKNOWN_CONTENT_TYPE : result;
	}

	/**
	 * Describes a stored file as a content field's value: its name, media type and size, never its bytes.
	 *
	 * @param content the stored file; must not be {@code null}
	 * @return a new mutable map; never {@code null}
	 */
	static @Nonnull Map<String, Object> describe(@Nonnull AttachmentContent content) {
		String fileName = content.getFileName();
		Map<String, Object> result = new LinkedHashMap<>(4);
		result.put(FILE_NAME_KEY, (fileName == null) ? "content" : fileName);
		result.put(CONTENT_TYPE_KEY, mediaType(content.getContentType()));
		result.put(SIZE_KEY, Long.valueOf(Math.max(content.getContentLength(), 0L)));
		return result;
	}

	/**
	 * Checks a file given to {@code attach} for a content field, as the browser's upload page checks one for the same
	 * upload category ({@link UploadChecks}), and decodes it: its size against the category's limit (counted from the
	 * base64's length, before anything is decoded), its name against the category's whitelist and for hidden segments,
	 * and for an image or video category its media kind. Its media type must be a media type, and its base64 valid.
	 *
	 * @param binding the field's binding, for the messages; must not be {@code null}
	 * @param fileName the file's name; must not be {@code null}
	 * @param contentType the file's media type; must not be {@code null}
	 * @param base64 the file's bytes in base64 (RFC 4648, without line breaks); must not be {@code null}
	 * @param category the upload category the field's widget selects; must not be {@code null}
	 * @return the file's bytes; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#BAD_REQUEST} for a blank name, a media type that is not one, a name the category does
	 * 			not allow, or base64 that is not valid; {@value AgentRefusal#TOO_LARGE} for a file over the category's
	 * 			limit; {@value AgentRefusal#TYPE_MISMATCH} for a file of the wrong media kind
	 */
	static @Nonnull byte[] checkedFile(@Nonnull String binding,
										@Nonnull String fileName,
										@Nonnull String contentType,
										@Nonnull String base64,
										@Nonnull UploadCategory category) {
		if (fileName.isBlank()) {
			throw new AgentRefusal(AgentRefusal.BAD_REQUEST, "The fileName is blank");
		}
		if (! MEDIA_TYPE.matcher(contentType).matches()) {
			throw new AgentRefusal(AgentRefusal.BAD_REQUEST, "The contentType " + contentType + " is not a media type such as image/png");
		}
		long maximumSizeInBytes = UploadChecks.maximumSizeInMB(category) * UploadChecks.MB_IN_BYTES;
		long size = decodedLength(base64);
		if (UploadChecks.isTooLarge(size, maximumSizeInBytes)) {
			throw new AgentRefusal(AgentRefusal.TOO_LARGE,
									fileName + " is " + size + " bytes, over the limit of " + maximumSizeInBytes + " bytes for " + binding +
										": nothing was stored");
		}
		if (! UploadChecks.isFileNameAllowed(fileName, UploadChecks.whitelistRegex(category))) {
			throw new AgentRefusal(AgentRefusal.BAD_REQUEST, "Filename " + fileName + " is not allowed for " + binding);
		}
		if (! UploadChecks.isMediaKindAllowed(category, contentType, fileName)) {
			String kind = (category == UploadCategory.video) ? "a video" : "an image";
			throw new AgentRefusal(AgentRefusal.TYPE_MISMATCH, "Filename " + fileName + " is not " + kind + ", which " + binding + " takes");
		}
		try {
			return Base64.getDecoder().decode(base64);
		}
		catch (@SuppressWarnings("unused") IllegalArgumentException e) {
			throw new AgentRefusal(AgentRefusal.BAD_REQUEST, "The base64 of " + fileName + " is not valid base64");
		}
	}

	/**
	 * Returns the number of bytes base64 decodes to, from its length and padding, without decoding it: exact for
	 * valid base64, padded or not.
	 *
	 * @param base64 the base64; must not be {@code null}
	 * @return the number of bytes
	 */
	static long decodedLength(@Nonnull String base64) {
		int length = base64.length();
		int padding = 0;
		while ((padding < 2) && (length - padding > 0) && (base64.charAt(length - padding - 1) == '=')) {
			padding++;
		}
		return ((length - padding) * 3L) / 4L;
	}
}
