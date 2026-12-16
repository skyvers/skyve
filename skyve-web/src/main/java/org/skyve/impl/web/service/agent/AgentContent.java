package org.skyve.impl.web.service.agent;

import java.net.URLEncoder;
import java.nio.ByteBuffer;
import java.nio.charset.CharacterCodingException;
import java.nio.charset.Charset;
import java.nio.charset.CodingErrorAction;
import java.nio.charset.IllegalCharsetNameException;
import java.nio.charset.StandardCharsets;
import java.util.Arrays;
import java.util.Base64;
import java.util.LinkedHashMap;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import org.apache.commons.codec.digest.DigestUtils;
import org.skyve.content.AttachmentContent;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.content.UploadCategory;
import org.skyve.impl.web.content.UploadChecks;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The files of content and image fields as the agent service gives and takes them: a field's value in the
 * observation ({@code fileName}, {@code contentType} and {@code size}, never the bytes), the checks a file given to
 * {@code attach} passes before it is stored, and what {@code download} answers.
 *
 * <p>{@code download}'s result holds the file's bytes in base64 under {@value #DATA_KEY}, which the MCP transport moves
 * into an image content block ({@link #isImageBlock}) or an embedded resource, with the file's text when it is text
 * ({@link #text}); its structured content is the rest.
 *
 * <p>Threading: thread-safe; stateless.
 */
public final class AgentContent {
	/**
	 * The name of the tool that downloads a file, whose result the MCP transport makes into a content block. It is
	 * {@code AgentToolNames.DOWNLOAD} for the transport in the {@code mcp} package, which cannot reach the package-private
	 * tool catalogue.
	 */
	public static final String DOWNLOAD_TOOL = AgentToolNames.DOWNLOAD;
	/** The key of a file's name. */
	public static final String FILE_NAME_KEY = "fileName";
	/** The key of a file's media type. */
	public static final String CONTENT_TYPE_KEY = "contentType";
	/** The key of a file's size in bytes. */
	public static final String SIZE_KEY = "size";
	/**
	 * The key of a file's SHA-256, in lower-case hexadecimal, which a draft call holds in place of the file's bytes (the
	 * session log's, and the SAIL converter's for an upload).
	 */
	public static final String SHA256_KEY = "sha256";
	/** The key of a downloaded file's bytes in base64, which the MCP transport moves out of the structured content. */
	public static final String DATA_KEY = "data";
	/** The largest file {@code download} gives, in bytes (1 MiB); a larger one is refused {@value AgentRefusal#TOO_LARGE}. */
	public static final int DOWNLOAD_MAXIMUM_BYTES = 1024 * 1024;
	/** The media type of a file whose stored type is unknown. */
	static final String UNKNOWN_CONTENT_TYPE = "application/octet-stream";

	/** The first bytes of a PNG image. */
	private static final byte[] PNG = {(byte) 0x89, 'P', 'N', 'G', '\r', '\n', 0x1A, '\n'};
	/** The first bytes of a JPEG image. */
	private static final byte[] JPEG = {(byte) 0xFF, (byte) 0xD8, (byte) 0xFF};
	/** The first bytes of a GIF image of the earlier version. */
	private static final byte[] GIF87A = {'G', 'I', 'F', '8', '7', 'a'};
	/** The first bytes of a GIF image of the later version. */
	private static final byte[] GIF89A = {'G', 'I', 'F', '8', '9', 'a'};
	/** The first bytes of a RIFF file, of which a WebP image is one. */
	private static final byte[] RIFF = {'R', 'I', 'F', 'F'};
	/** The RIFF form type of a WebP image, at byte 8. */
	private static final byte[] WEBP = {'W', 'E', 'B', 'P'};
	/** The application media types, besides {@code text/*} and the {@code +json} and {@code +xml} suffixes, that are text. */
	private static final Set<String> TEXT_APPLICATION_TYPES = Set.of("application/json", "application/xml", "application/csv");
	/** A media type's {@code charset} parameter, its name quoted or not, in any case. */
	private static final Pattern CHARSET_PARAMETER = Pattern.compile(";\\s*charset\\s*=\\s*\"?([^\";\\s]+)\"?", Pattern.CASE_INSENSITIVE);
	/**
	 * A media type, {@code type/subtype}, with optional parameters of printable ASCII, so that no control character is
	 * stored in a type the content servlet later sends as a header.
	 */
	private static final Pattern MEDIA_TYPE = Pattern.compile("[A-Za-z0-9][A-Za-z0-9!#$&^_.+-]*/[A-Za-z0-9][A-Za-z0-9!#$&^_.+-]*( *;[\\x20-\\x7E]*)?");

	/**
	 * Prevents instances: the operations are static.
	 */
	private AgentContent() {
	}

	/**
	 * Returns a file's SHA-256, in lower-case hexadecimal, as a draft call holds it under {@link #SHA256_KEY}: the one
	 * digest the session log and the SAIL converter both name a file by.
	 *
	 * @param bytes the file's bytes; never {@code null}
	 * @return the digest; never {@code null}
	 */
	public static @Nonnull String sha256(@Nonnull byte[] bytes) {
		return DigestUtils.sha256Hex(bytes);
	}

	/**
	 * Decides whether a file goes back to an MCP client as an image content block: a PNG, JPEG, GIF or WebP image whose
	 * bytes start with that format's signature. The stored type is what the uploader said, and a model API refuses an
	 * image block whose bytes are not the image it claims, so a file whose bytes do not match its type, and any other
	 * file, an SVG image included, goes back as an embedded resource.
	 *
	 * @param contentType the file's media type, with any parameters, or {@code null} when unknown
	 * @param bytes the file's bytes; must not be {@code null}
	 * @return {@code true} for an image block
	 */
	public static boolean isImageBlock(@Nullable String contentType, @Nonnull byte[] bytes) {
		return switch (mediaType(contentType)) {
			case "image/png" -> startsWith(bytes, 0, PNG);
			case "image/jpeg" -> startsWith(bytes, 0, JPEG);
			case "image/gif" -> startsWith(bytes, 0, GIF87A) || startsWith(bytes, 0, GIF89A);
			case "image/webp" -> startsWith(bytes, 0, RIFF) && startsWith(bytes, 8, WEBP);
			default -> false;
		};
	}

	/**
	 * Returns a file's text, for an embedded resource's {@code text}, so that a client shows a model the words rather
	 * than a blob it may only save: for a {@code text/*} type, JSON, XML or CSV ({@code application/json},
	 * {@code application/xml}, {@code application/csv}, or a {@code +json} or {@code +xml} type), decoded strictly in the
	 * charset its type names ({@code charset=}) when Java supports it, else as UTF-8. Any other file, and a text file
	 * whose bytes do not decode cleanly in that charset, goes back as a {@code blob}.
	 *
	 * <p>Complexity: O(n) time and space in the file's size, which {@code download} caps at
	 * {@value #DOWNLOAD_MAXIMUM_BYTES} bytes.
	 *
	 * @param contentType the file's media type, with any parameters, or {@code null} when unknown
	 * @param bytes the file's bytes; must not be {@code null}
	 * @return the text, or {@code null} for a blob
	 */
	public static @Nullable String text(@Nullable String contentType, @Nonnull byte[] bytes) {
		String type = mediaType(contentType);
		if (! (type.startsWith("text/") || TEXT_APPLICATION_TYPES.contains(type) || type.endsWith("+json") || type.endsWith("+xml"))) {
			return null;
		}
		try {
			return charset(contentType).newDecoder()
						.onMalformedInput(CodingErrorAction.REPORT)
						.onUnmappableCharacter(CodingErrorAction.REPORT)
						.decode(ByteBuffer.wrap(bytes))
						.toString();
		}
		catch (@SuppressWarnings("unused") CharacterCodingException e) {
			return null;
		}
	}

	/**
	 * Returns the charset a media type names in its {@code charset} parameter (quoted or not, any case), when Java
	 * supports it.
	 *
	 * @param contentType the media type, with any parameters, or {@code null}
	 * @return the named charset, or UTF-8 when the type names none, or one that is not a legal or supported name;
	 * 			never {@code null}
	 */
	static @Nonnull Charset charset(@Nullable String contentType) {
		if (contentType != null) {
			Matcher matcher = CHARSET_PARAMETER.matcher(contentType);
			if (matcher.find()) {
				String name = matcher.group(1);
				try {
					if (Charset.isSupported(name)) {
						return Charset.forName(name);
					}
				}
				catch (@SuppressWarnings("unused") IllegalCharsetNameException e) {
					// not a charset name: as none
				}
			}
		}
		return StandardCharsets.UTF_8;
	}

	/**
	 * Returns the path that names a downloaded file in an embedded resource's URI: its field's binding and its file
	 * name, each one percent-encoded UTF-8 path segment (a space as {@code %20}), joined by a slash.
	 *
	 * @param structured the download's structured content: its binding and file name; must not be {@code null}
	 * @return the path; never {@code null}
	 */
	public static @Nonnull String resourcePath(@Nonnull Map<String, Object> structured) {
		return uriSegment(String.valueOf(structured.get(AgentToolNames.BINDING_KEY))) + '/' +
				uriSegment(String.valueOf(structured.get(FILE_NAME_KEY)));
	}

	/**
	 * Encodes text as one URI path segment: percent-encoded UTF-8, a space as {@code %20}.
	 *
	 * @param text the text; must not be {@code null}
	 * @return the segment; never {@code null}
	 */
	private static @Nonnull String uriSegment(@Nonnull String text) {
		return URLEncoder.encode(text, StandardCharsets.UTF_8).replace("+", "%20");
	}

	/**
	 * Decides whether bytes hold a signature at an offset.
	 *
	 * @param bytes the bytes; must not be {@code null}
	 * @param offset where the signature starts
	 * @param signature the signature; must not be {@code null}
	 * @return {@code true} if the bytes are long enough and hold it there
	 */
	private static boolean startsWith(@Nonnull byte[] bytes, int offset, @Nonnull byte[] signature) {
		int end = offset + signature.length;
		return (bytes.length >= end) && Arrays.equals(bytes, offset, end, signature, 0, signature.length);
	}

	/**
	 * Returns the length of the base64 of a file at the content upload limit ({@code UPLOADS_CONTENT_MAXIMUM_SIZE_IN_MB}):
	 * 4 characters for every 3 bytes, padded. It is the longest base64 {@code attach} takes in a request's body, whose
	 * limit for a {@code write} token is made from it.
	 *
	 * @return the number of characters
	 */
	public static long maximumAttachBase64Length() {
		long file = UtilImpl.UPLOADS_CONTENT_MAXIMUM_SIZE_IN_MB * UploadChecks.MB_IN_BYTES;
		return 4L * ((file + 2L) / 3L);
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
	 * and for an image or video category its media kind. Its name may hold no control character (which the browser
	 * cannot send, and the store refuses as a failure), its media type must be a media type, and its base64 valid.
	 *
	 * @param binding the field's binding, for the messages; must not be {@code null}
	 * @param fileName the file's name; must not be {@code null}
	 * @param contentType the file's media type; must not be {@code null}
	 * @param base64 the file's bytes in base64 (RFC 4648, without line breaks); must not be {@code null}
	 * @param category the upload category the field's widget selects; must not be {@code null}
	 * @return the file's bytes; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#BAD_REQUEST} for a blank name, a name with a control character, a media
	 * 			type that is not one, a name the category does not allow, or base64 that is not valid; {@value AgentRefusal#TOO_LARGE} for a file over the category's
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
		if (fileName.chars().anyMatch(Character::isISOControl)) {
			throw new AgentRefusal(AgentRefusal.BAD_REQUEST, "The fileName holds a control character");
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
