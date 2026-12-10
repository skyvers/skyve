package org.skyve.impl.web.faces.views;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.isNull;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import java.lang.reflect.Field;
import java.util.ArrayList;
import java.util.List;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.mockito.ArgumentCaptor;
import org.primefaces.model.file.UploadedFile;
import org.skyve.impl.metadata.view.widget.bound.input.ContentCapture;
import org.skyve.impl.metadata.view.widget.bound.input.ContentDisplay;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.content.UploadChecks;

import jakarta.faces.application.FacesMessage;
import jakarta.faces.context.ExternalContext;
import jakarta.faces.context.FacesContext;

/**
 * Pins the checks the browser's upload pages make on a file, as they were before the checks moved into a helper shared
 * with the agent's {@code attach}: the exact messages, their order (size, then name, then media kind), the boundaries,
 * and the limits each content widget's display and capture select. Each upload category is given its own limits here,
 * so that a page that picks the wrong category's limits fails.
 */
@SuppressWarnings({"static-method", "java:S5960"}) // assertions are test-only
class UploadChecksPinTest {
	private static final int CONTENT_MB = 3;
	private static final int IMAGE_MB = 5;
	private static final int VIDEO_MB = 7;
	private static final int FILE_MB = 2;
	private static final String CONTENT_REGEX = "^.+\\.(TXT|PNG|MP4|JPG)$";
	private static final String IMAGE_REGEX = "^.+\\.(PNG|JPG|MP4)$";
	private static final String VIDEO_REGEX = "^.+\\.(MP4|PNG)$";
	private static final String FILE_REGEX = "^.+\\.(CSV)$";
	private static final long MB = 1024L * 1024L;

	private int contentMB;
	private int imageMB;
	private int videoMB;
	private int fileMB;
	private String contentRegex;
	private String imageRegex;
	private String videoRegex;
	private String fileRegex;

	/** A base upload page with given limits, whose check a test can call. */
	private static final class TestUploadView extends AbstractUploadView {
		private static final long serialVersionUID = 5240213317232407917L;

		TestUploadView(String whitelistRegex, int maximumSizeMB) {
			super(whitelistRegex, maximumSizeMB);
		}

		boolean isValidFile(UploadedFile file, FacesContext context) {
			return validFile(file, context);
		}
	}

	/** A content upload page whose check a test can call. */
	private static final class TestContentUploadView extends ContentUploadView {
		private static final long serialVersionUID = -2390473420787095006L;

		boolean isValidFile(UploadedFile file, FacesContext context) {
			return validFile(file, context);
		}
	}

	/** Lets a test set the current Faces context. */
	private abstract static class FacesContextBridge extends FacesContext {
		static void setCurrent(FacesContext context) {
			setCurrentInstance(context);
		}
	}

	@BeforeEach
	void distinctLimits() {
		contentMB = UtilImpl.UPLOADS_CONTENT_MAXIMUM_SIZE_IN_MB;
		imageMB = UtilImpl.UPLOADS_IMAGE_MAXIMUM_SIZE_IN_MB;
		videoMB = UtilImpl.UPLOADS_VIDEO_MAXIMUM_SIZE_IN_MB;
		fileMB = UtilImpl.UPLOADS_FILE_MAXIMUM_SIZE_IN_MB;
		contentRegex = UtilImpl.UPLOADS_CONTENT_WHITELIST_REGEX;
		imageRegex = UtilImpl.UPLOADS_IMAGE_WHITELIST_REGEX;
		videoRegex = UtilImpl.UPLOADS_VIDEO_WHITELIST_REGEX;
		fileRegex = UtilImpl.UPLOADS_FILE_WHITELIST_REGEX;
		UtilImpl.UPLOADS_CONTENT_MAXIMUM_SIZE_IN_MB = CONTENT_MB;
		UtilImpl.UPLOADS_IMAGE_MAXIMUM_SIZE_IN_MB = IMAGE_MB;
		UtilImpl.UPLOADS_VIDEO_MAXIMUM_SIZE_IN_MB = VIDEO_MB;
		UtilImpl.UPLOADS_FILE_MAXIMUM_SIZE_IN_MB = FILE_MB;
		UtilImpl.UPLOADS_CONTENT_WHITELIST_REGEX = CONTENT_REGEX;
		UtilImpl.UPLOADS_IMAGE_WHITELIST_REGEX = IMAGE_REGEX;
		UtilImpl.UPLOADS_VIDEO_WHITELIST_REGEX = VIDEO_REGEX;
		UtilImpl.UPLOADS_FILE_WHITELIST_REGEX = FILE_REGEX;
	}

	@AfterEach
	void restoreLimits() {
		UtilImpl.UPLOADS_CONTENT_MAXIMUM_SIZE_IN_MB = contentMB;
		UtilImpl.UPLOADS_IMAGE_MAXIMUM_SIZE_IN_MB = imageMB;
		UtilImpl.UPLOADS_VIDEO_MAXIMUM_SIZE_IN_MB = videoMB;
		UtilImpl.UPLOADS_FILE_MAXIMUM_SIZE_IN_MB = fileMB;
		UtilImpl.UPLOADS_CONTENT_WHITELIST_REGEX = contentRegex;
		UtilImpl.UPLOADS_IMAGE_WHITELIST_REGEX = imageRegex;
		UtilImpl.UPLOADS_VIDEO_WHITELIST_REGEX = videoRegex;
		UtilImpl.UPLOADS_FILE_WHITELIST_REGEX = fileRegex;
		FacesContextBridge.setCurrent(null);
	}

	/**
	 * The base page refuses a file over its limit with "File is too large", before it looks at the name, and accepts a
	 * file exactly at the limit.
	 */
	@Test
	void theSizeIsCheckedFirstAndTheLimitIsInclusive() {
		TestUploadView view = new TestUploadView("^.+\\.TXT$", 1);
		assertAll(() -> assertEquals("File is too large", refused(view, "a.exe", MB + 1)),
					() -> assertEquals("File is too large", refused(view, "a.txt", MB + 1)),
					() -> assertAccepted(view, "a.txt", MB),
					() -> assertEquals(MB, view.getMaximumSizeInBytes()));
	}

	/**
	 * The base page refuses a name the whitelist does not match, case-insensitively, and a hidden name or path segment
	 * whatever the whitelist; it accepts a missing name, and any visible name when there is no whitelist.
	 */
	@Test
	void theNameIsCheckedAgainstTheWhitelistAndForHiddenSegments() {
		TestUploadView listed = new TestUploadView("^.+\\.TXT$", 1);
		TestUploadView unlisted = new TestUploadView(null, 1);
		assertAll(() -> assertEquals("Filename a.exe is not allowed", refused(listed, "a.exe", 1)),
					() -> assertAccepted(listed, "a.TxT", 1),
					() -> assertEquals("Filename &lt;b&gt;.exe is not allowed", refused(listed, "<b>.exe", 1)),
					() -> assertEquals("Filename .a.txt is not allowed", refused(unlisted, ".a.txt", 1)),
					() -> assertEquals("Filename d/.a.txt is not allowed", refused(unlisted, "d/.a.txt", 1)),
					() -> assertEquals("Filename d\\.a.txt is not allowed", refused(unlisted, "d\\.a.txt", 1)),
					() -> assertAccepted(unlisted, "a.exe", 1),
					() -> assertAccepted(listed, null, 1));
	}

	/**
	 * A content page checks the media kind last, and only when its display or capture selects images or videos; its
	 * messages name the file.
	 */
	@Test
	void theMediaKindIsCheckedLastAndOnlyForImagesAndVideos() throws Exception {
		assertAll(() -> assertEquals("Filename a.mp4 is not an image", refused(content("image", "none"), "a.mp4", "video/mp4", 1)),
					() -> assertEquals("Filename a.png is not a video", refused(content("video", "none"), "a.png", "image/png", 1)),
					() -> assertEquals("Filename a.txt is not allowed", refused(content("image", "none"), "a.txt", "text/plain", 1)),
					() -> assertEquals("File is too large", refused(content("image", "none"), "a.mp4", "video/mp4", (IMAGE_MB * MB) + 1)),
					() -> assertAccepted(content("link", "none"), "a.mp4", "video/mp4", 1),
					() -> assertAccepted(content("image", "none"), "a.jpg", "image/jpeg", 1),
					() -> assertAccepted(content("video", "all"), "a.mp4", null, 1));
	}

	/**
	 * Each display and capture of a bound content widget selects the limits of one upload category: capture by camera
	 * or an image display selects images, capture of video or a video display selects videos, and anything else
	 * selects content. An action's upload selects files. The agent's {@code attach} selects the same category.
	 */
	@Test
	void eachDisplayAndCaptureSelectsItsCategorysLimits() {
		List<Executable> checks = new ArrayList<>();
		String[][] cases = {
			{"auto", "none", "content"}, {"auto", "camera", "image"}, {"auto", "video", "video"}, {"auto", "all", "content"},
			{"link", "none", "content"}, {"link", "camera", "image"}, {"link", "video", "video"}, {"link", "all", "content"},
			{"image", "none", "image"}, {"image", "camera", "image"}, {"image", "all", "image"},
			{"video", "none", "video"}, {"video", "video", "video"}, {"video", "all", "video"}
		};
		for (String[] c : cases) {
			checks.add(() -> assertLimits(c[2], content(c[0], c[1]), c[0] + '/' + c[1]));
			// the agent's attach selects the same category from the widget's display and capture
			checks.add(() -> assertEquals(c[2],
											UploadChecks.boundCategory(ContentDisplay.valueOf(c[0]), ContentCapture.valueOf(c[1])).name(),
											c[0] + '/' + c[1]));
		}
		checks.add(() -> assertLimits("file", action(), "action"));
		assertAll(checks);
	}

	/**
	 * Asserts the limits and media-kind state a content page selected.
	 */
	private static void assertLimits(String category, TestContentUploadView view, String name) {
		long size = view.getMaximumSizeInBytes();
		String regex = view.getWhitelistRegex();
		boolean image = view.isImageUpload();
		boolean video = view.isVideoUpload();
		switch (category) {
			case "image" -> assertAll(name,
										() -> assertEquals(IMAGE_MB * MB, size),
										() -> assertEquals(IMAGE_REGEX, regex),
										() -> assertEquals(Boolean.TRUE, Boolean.valueOf(image)),
										() -> assertEquals(Boolean.FALSE, Boolean.valueOf(video)));
			case "video" -> assertAll(name,
										() -> assertEquals(VIDEO_MB * MB, size),
										() -> assertEquals(VIDEO_REGEX, regex),
										() -> assertEquals(Boolean.FALSE, Boolean.valueOf(image)),
										() -> assertEquals(Boolean.TRUE, Boolean.valueOf(video)));
			case "file" -> assertAll(name,
										() -> assertEquals(FILE_MB * MB, size),
										() -> assertEquals(FILE_REGEX, regex));
			default -> assertAll(name,
									() -> assertEquals(CONTENT_MB * MB, size),
									() -> assertEquals(CONTENT_REGEX, regex),
									() -> assertEquals(Boolean.FALSE, Boolean.valueOf(image)),
									() -> assertEquals(Boolean.FALSE, Boolean.valueOf(video)));
		}
	}

	/**
	 * Builds a bound content page for a display and capture, as its route would.
	 */
	private static TestContentUploadView content(String display, String capture) throws Exception {
		currentContext();
		TestContentUploadView result = new TestContentUploadView();
		setField(AbstractUploadView.class, result, "context", "ctx");
		setField(ContentUploadView.class, result, "contentBinding", "media");
		setField(ContentUploadView.class, result, "uploadKind", "boundContent");
		setField(ContentUploadView.class, result, "display", display);
		setField(ContentUploadView.class, result, "capture", capture);
		result.postConstruct();
		return result;
	}

	/**
	 * Builds an action's upload page, as its route would.
	 */
	private static TestContentUploadView action() throws Exception {
		currentContext();
		TestContentUploadView result = new TestContentUploadView();
		setField(AbstractUploadView.class, result, "context", "ctx");
		setField(ContentUploadView.class, result, "uploadKind", "action");
		setField(ContentUploadView.class, result, "action", "UploadAction");
		result.postConstruct();
		return result;
	}

	/**
	 * Makes a Faces context with no session current, as a page's post construction reads it.
	 */
	private static void currentContext() {
		FacesContext context = mock(FacesContext.class);
		ExternalContext externalContext = mock(ExternalContext.class);
		when(context.getExternalContext()).thenReturn(externalContext);
		FacesContextBridge.setCurrent(context);
	}

	/**
	 * Checks a file a page refuses, and answers the detail of its one message, after checking its summary.
	 */
	private static String refused(TestUploadView view, String fileName, long size) {
		FacesContext context = mock(FacesContext.class);
		assertEquals(Boolean.FALSE, Boolean.valueOf(view.isValidFile(file(fileName, null, size), context)));
		return detail(context);
	}

	/**
	 * Checks a file a content page refuses, and answers the detail of its one message, after checking its summary.
	 */
	private static String refused(TestContentUploadView view, String fileName, String contentType, long size) {
		FacesContext context = mock(FacesContext.class);
		assertEquals(Boolean.FALSE, Boolean.valueOf(view.isValidFile(file(fileName, contentType, size), context)));
		return detail(context);
	}

	/**
	 * Answers the detail of the one message a check added, after checking its summary and severity.
	 */
	private static String detail(FacesContext context) {
		ArgumentCaptor<FacesMessage> message = ArgumentCaptor.forClass(FacesMessage.class);
		verify(context).addMessage(isNull(), message.capture());
		FacesMessage value = message.getValue();
		assertEquals("Failure", value.getSummary());
		assertEquals(FacesMessage.SEVERITY_INFO, value.getSeverity());
		return value.getDetail();
	}

	/**
	 * Checks a page accepts a file without a message.
	 */
	private static void assertAccepted(TestUploadView view, String fileName, long size) {
		FacesContext context = mock(FacesContext.class);
		assertEquals(Boolean.TRUE, Boolean.valueOf(view.isValidFile(file(fileName, null, size), context)));
		verify(context, never()).addMessage(any(), any());
	}

	/**
	 * Checks a content page accepts a file without a message.
	 */
	private static void assertAccepted(TestContentUploadView view, String fileName, String contentType, long size) {
		FacesContext context = mock(FacesContext.class);
		assertEquals(Boolean.TRUE, Boolean.valueOf(view.isValidFile(file(fileName, contentType, size), context)));
		verify(context, never()).addMessage(any(), any());
	}

	/**
	 * Mocks an uploaded file.
	 */
	private static UploadedFile file(String fileName, String contentType, long size) {
		UploadedFile result = mock(UploadedFile.class);
		doReturn(Long.valueOf(size)).when(result).getSize();
		when(result.getFileName()).thenReturn(fileName);
		when(result.getContentType()).thenReturn(contentType);
		return result;
	}

	/**
	 * Sets a private field of a page, as its route's parameters would.
	 */
	private static void setField(Class<?> owner, Object target, String name, Object value) throws Exception {
		Field field = owner.getDeclaredField(name);
		field.setAccessible(true);
		field.set(target, value);
	}
}
