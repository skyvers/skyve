package org.skyve.impl.web.content;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

import org.junit.jupiter.api.Test;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.faces.views.UnifiedUploadState.UploadCategory;

/**
 * The shared upload checks on their own: each category's limits come from its own settings, a file or content category
 * takes any media kind, and an image or video category only its own. The browser's use of them is pinned by
 * {@code UploadChecksPinTest}.
 */
@SuppressWarnings({"static-method", "java:S5960"}) // assertions are test-only
class UploadChecksTest {
	/**
	 * Each category reads its own size and whitelist settings.
	 */
	@Test
	void eachCategoryReadsItsOwnSettings() {
		assertAll(() -> assertEquals(UtilImpl.UPLOADS_CONTENT_MAXIMUM_SIZE_IN_MB, UploadChecks.maximumSizeInMB(UploadCategory.content)),
					() -> assertEquals(UtilImpl.UPLOADS_IMAGE_MAXIMUM_SIZE_IN_MB, UploadChecks.maximumSizeInMB(UploadCategory.image)),
					() -> assertEquals(UtilImpl.UPLOADS_VIDEO_MAXIMUM_SIZE_IN_MB, UploadChecks.maximumSizeInMB(UploadCategory.video)),
					() -> assertEquals(UtilImpl.UPLOADS_FILE_MAXIMUM_SIZE_IN_MB, UploadChecks.maximumSizeInMB(UploadCategory.file)),
					() -> assertEquals(UtilImpl.UPLOADS_CONTENT_WHITELIST_REGEX, UploadChecks.whitelistRegex(UploadCategory.content)),
					() -> assertEquals(UtilImpl.UPLOADS_IMAGE_WHITELIST_REGEX, UploadChecks.whitelistRegex(UploadCategory.image)),
					() -> assertEquals(UtilImpl.UPLOADS_VIDEO_WHITELIST_REGEX, UploadChecks.whitelistRegex(UploadCategory.video)),
					() -> assertEquals(UtilImpl.UPLOADS_FILE_WHITELIST_REGEX, UploadChecks.whitelistRegex(UploadCategory.file)));
	}

	/**
	 * An image or video category takes only its own kind, classified by type and then by extension; the others take
	 * any kind.
	 */
	@Test
	void onlyAnImageOrVideoCategoryChecksTheMediaKind() {
		assertAll(() -> assertTrue(UploadChecks.isMediaKindAllowed(UploadCategory.image, "image/png", "a.bin")),
					() -> assertTrue(UploadChecks.isMediaKindAllowed(UploadCategory.image, null, "a.jpg")),
					() -> assertFalse(UploadChecks.isMediaKindAllowed(UploadCategory.image, "application/pdf", "a.pdf")),
					() -> assertTrue(UploadChecks.isMediaKindAllowed(UploadCategory.video, "video/mp4", "a")),
					() -> assertFalse(UploadChecks.isMediaKindAllowed(UploadCategory.video, "image/png", "a.png")),
					() -> assertTrue(UploadChecks.isMediaKindAllowed(UploadCategory.content, "application/pdf", "a.pdf")),
					() -> assertTrue(UploadChecks.isMediaKindAllowed(UploadCategory.file, null, null)));
	}
}
