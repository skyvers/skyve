package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.argThat;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.spy;
import static org.skyve.impl.web.service.agent.AgentConversationClient.AGENT_USER;
import static org.skyve.impl.web.service.agent.AgentConversationClient.args;
import static org.skyve.impl.web.service.agent.AgentConversationClient.assertRefused;
import static org.skyve.impl.web.service.agent.AgentConversationClient.c;
import static org.skyve.impl.web.service.agent.AgentConversationClient.field;
import static org.skyve.impl.web.service.agent.AgentConversationClient.ok;
import static org.skyve.impl.web.service.agent.AgentConversationClient.value;
import static org.skyve.impl.web.service.agent.AgentFixtures.DEV;
import static org.skyve.impl.web.service.agent.AgentFixtures.agentUser;

import java.io.IOException;
import java.io.UncheckedIOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Base64;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Random;
import java.util.stream.Stream;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentConfirmation;
import org.skyve.content.AttachmentContent;
import org.skyve.domain.Bean;
import org.skyve.impl.content.AbstractContentManager;
import org.skyve.impl.content.FileSystemContentManager;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.view.ViewGuard.Refusal;
import org.skyve.impl.metadata.view.ViewImpl;
import org.skyve.impl.metadata.view.container.form.Form;
import org.skyve.impl.metadata.view.event.Changeable;
import org.skyve.impl.metadata.view.event.EventAction;
import org.skyve.impl.metadata.view.event.ServerSideActionEventAction;
import org.skyve.impl.metadata.view.widget.bound.input.ContentUpload;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.metadata.controller.AgentPolicy;
import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.router.UxUi;
import org.skyve.metadata.user.User;
import org.skyve.metadata.user.UserAccess;
import org.skyve.web.WebContext;

import modules.kitchensink.domain.ConditionsFixture;
import modules.kitchensink.domain.UploadFixture;
import modules.test.AbstractSkyveTest;

/**
 * Drives content fields through the agent service: a file attached, observed (its name, type and size, never its bytes
 * or its id), got and downloaded with the same bytes; the browser upload's size, name and media-kind checks for the
 * category the widget selects, with nothing stored when one refuses; the 1 MiB download cap; the view guard; a
 * signature refused; the two access checks the content servlet makes, on attach and download, and a file the user may
 * not access left out of the observation; a field cleared with {@code null}, running its handlers; an attach held for
 * the person before its file is stored; and the actions that move files or run reports, refused naming their kind.
 *
 * <p>Files are stored by the file system content manager in the test's content directory, whose files are counted to
 * show what was stored. Content widgets take no handlers in view metadata, so the tests of handlers build a view in
 * code whose content widget has changed handlers.
 */
@SuppressWarnings("java:S5960") // assertions are test-only
class AgentContentH2Test extends AbstractSkyveTest {
	private static final String UPLOAD = UploadFixture.DOCUMENT_NAME;
	private static final String CONDITIONS = ConditionsFixture.DOCUMENT_NAME;
	private static final String LINK = UploadFixture.contentLinkNonePropertyName;
	private static final String IMAGE = UploadFixture.contentImageNonePropertyName;
	private static final String VIDEO = UploadFixture.contentVideoNonePropertyName;
	private static final String CONTENT = ConditionsFixture.content1PropertyName;
	private static final String SIGNATURE = ConditionsFixture.contentSignature1PropertyName;
	private static final String HANDLER = "ConditionsAction1";
	private static final String PDF = "application/pdf";
	private static final int MB = 1024 * 1024;

	/** A view of the conditions fixture whose content field's changed handler runs Conditions Action 1. */
	private static final String HANDLED_VIEW = """
			<form>
				<column />
				<row><item><content binding="content1" /></item></row>
				<row><item><contentSignature binding="contentSignature1" /></item></row>
				<row><item><textField binding="text" /></item></row>
			</form>
			<actions>
				<defaults />
				<action className="ConditionsAction1" displayName="Conditions Action 1" inActionPanel="false" />
				<download className="ConditionsDownload" name="Download1" displayName="Download 1" />
			</actions>
			""";

	private AgentConversationClient client;
	private boolean originalAccessControl;
	private boolean addedAgentRole;
	private Class<? extends AbstractContentManager> originalContentManager;
	private boolean originalFileStorage;
	private int originalContentLimit;
	private int originalImageLimit;
	private ProvidedRepository repository;

	/** A content store that has lost every file: a field's id points to nothing. */
	public static final class EmptyContentManager extends FileSystemContentManager {
		@Override
		public AttachmentContent getAttachment(String contentId) {
			return null;
		}
	}

	/** A content store whose disk fails when a file is read. */
	public static final class FailingContentManager extends FileSystemContentManager {
		@Override
		public AttachmentContent getAttachment(String contentId) throws IOException {
			throw new IOException("the disk failed");
		}
	}

	/** A content store that fails with a runtime exception when a file is read. */
	public static final class BrokenContentManager extends FileSystemContentManager {
		/** The failure every read throws. */
		static final UnsupportedOperationException FAILURE = new UnsupportedOperationException("the store is down");

		@Override
		public AttachmentContent getAttachment(String contentId) {
			throw FAILURE;
		}
	}

	/**
	 * A content upload with changed handlers, which view metadata does not give a content widget, so that a test can
	 * show that attach and a clear check, hold and run a field's handlers as any set does.
	 */
	private static final class HandledContent extends ContentUpload implements Changeable {
		private static final long serialVersionUID = 1L;

		private final List<EventAction> changedActions = new ArrayList<>();

		@Override
		public List<EventAction> getChangedActions() {
			return changedActions;
		}
	}

	@BeforeEach
	void agentSession() {
		originalAccessControl = UtilImpl.ACCESS_CONTROL;
		UtilImpl.ACCESS_CONTROL = false;
		originalContentManager = AbstractContentManager.IMPLEMENTATION_CLASS;
		originalFileStorage = UtilImpl.CONTENT_FILE_STORAGE;
		originalContentLimit = UtilImpl.UPLOADS_CONTENT_MAXIMUM_SIZE_IN_MB;
		originalImageLimit = UtilImpl.UPLOADS_IMAGE_MAXIMUM_SIZE_IN_MB;
		AbstractContentManager.IMPLEMENTATION_CLASS = FileSystemContentManager.class;
		UtilImpl.CONTENT_FILE_STORAGE = true;
		addedAgentRole = AgentConversationClient.allowAgents(c);
		client = new AgentConversationClient(u, agentUser(AGENT_USER, DEV));
		repository = AgentFixtures.spyRepository();
	}

	@AfterEach
	void restore() {
		ProvidedRepositoryFactory.set(repository);
		UtilImpl.ACCESS_CONTROL = originalAccessControl;
		AbstractContentManager.IMPLEMENTATION_CLASS = originalContentManager;
		UtilImpl.CONTENT_FILE_STORAGE = originalFileStorage;
		UtilImpl.UPLOADS_CONTENT_MAXIMUM_SIZE_IN_MB = originalContentLimit;
		UtilImpl.UPLOADS_IMAGE_MAXIMUM_SIZE_IN_MB = originalImageLimit;
		AgentConversationClient.disallowAgents(c, addedAgentRole);
		AbstractPersistence.get().setUser(u);
	}

	/**
	 * A file attached to a content field is stored and set: the observation and get show its name, type and size and
	 * nothing else (no bytes, no content id), and download gives the same bytes with them.
	 */
	@Test
	void aFileIsAttachedObservedGotAndDownloadedWithTheSameBytes() {
		byte[] bytes = bytes(70_000);
		String conversation = client.conversation(UPLOAD);
		int before = storedFiles();

		Map<String, Object> attached = ok(client.attach(conversation, LINK, "receipt.pdf", PDF, bytes));
		Object observed = value(ok(client.observe(c(attached))), LINK);
		Object got = ok(client.get(c(attached), LINK)).get(AgentTools.VALUE_KEY);
		Map<String, Object> downloaded = ok(client.download(c(attached), LINK));

		Map<String, Object> file = Map.of(AgentContent.FILE_NAME_KEY, "receipt.pdf", AgentContent.CONTENT_TYPE_KEY, PDF,
											AgentContent.SIZE_KEY, Long.valueOf(bytes.length));
		assertAll(() -> assertEquals(file, value(attached, LINK), "the attach's observation"),
					() -> assertEquals(file, observed, "only the name, type and size"),
					() -> assertEquals(file, got),
					() -> assertTrue(storedFiles() > before, "stored"),
					() -> assertEquals(LINK, downloaded.get(AgentContent.BINDING_KEY)),
					() -> assertEquals("receipt.pdf", downloaded.get(AgentContent.FILE_NAME_KEY)),
					() -> assertEquals(PDF, downloaded.get(AgentContent.CONTENT_TYPE_KEY)),
					() -> assertEquals(Long.valueOf(bytes.length), downloaded.get(AgentContent.SIZE_KEY)),
					() -> assertEquals(Base64.getEncoder().encodeToString(bytes), downloaded.get(AgentContent.DATA_KEY)));
	}

	/**
	 * A file over the limit of the category its widget selects is refused tooLarge before anything is stored: an image
	 * field takes images up to the image limit, while a link field takes the same file up to the content limit.
	 */
	@Test
	void aFileOverItsCategorysLimitIsRefusedTooLargeAndNothingIsStored() {
		UtilImpl.UPLOADS_IMAGE_MAXIMUM_SIZE_IN_MB = 1;
		byte[] over = bytes(MB + 1);
		String conversation = client.conversation(UPLOAD);
		int before = storedFiles();

		AgentAnswer refused = client.attach(conversation, IMAGE, "receipt.png", "image/png", over);
		int afterRefusal = storedFiles();
		AgentAnswer atLimit = client.attach(conversation, IMAGE, "receipt.png", "image/png", bytes(MB));
		Map<String, Object> asContent = ok(client.attach(c(ok(atLimit)), LINK, "receipt.png", "image/png", over));

		assertAll(() -> assertRefused(refused, AgentRefusal.TOO_LARGE),
					() -> assertEquals("receipt.png is 1048577 bytes, over the limit of 1048576 bytes for contentImageNone: nothing was stored",
										refused.message()),
					() -> assertEquals(before, afterRefusal, "nothing stored"),
					() -> assertEquals(Long.valueOf(MB + 1L), size(value(asContent, LINK)), "the content limit is 10 MB"));
	}

	/**
	 * A file over {@value AgentContent#DOWNLOAD_MAXIMUM_BYTES} bytes is refused tooLarge by download, which a file at
	 * that size is not.
	 */
	@Test
	void aDownloadOverOneMebibyteIsRefusedTooLarge() {
		String conversation = c(ok(client.attach(client.conversation(UPLOAD), LINK, "big.pdf", PDF, bytes(MB + 1))));
		AgentAnswer refused = client.download(conversation, LINK);
		String atCap = c(ok(client.attach(conversation, IMAGE, "cap.png", "image/png", bytes(MB))));
		Map<String, Object> downloaded = ok(client.download(atCap, IMAGE));

		assertAll(() -> assertRefused(refused, AgentRefusal.TOO_LARGE),
					() -> assertEquals("The file of contentLinkNone is 1048577 bytes, over the download limit of 1048576 bytes", refused.message()),
					() -> assertEquals(Long.valueOf(MB), downloaded.get(AgentContent.SIZE_KEY)));
	}

	/**
	 * The browser's name and media-kind checks refuse a blocked name, a hidden name, an image for a video field and a
	 * PDF for an image field; a media type that is not one, base64 that is not valid and a blank name are refused as
	 * bad requests. Nothing is stored for any of them.
	 */
	@Test
	void namesKindsAndMalformedFilesAreRefusedAndNothingIsStored() {
		String conversation = client.conversation(UPLOAD);
		byte[] bytes = bytes(10);
		int before = storedFiles();

		AgentAnswer blocked = client.attach(conversation, LINK, "run.exe", "application/octet-stream", bytes);
		AgentAnswer hidden = client.attach(conversation, LINK, ".htaccess", "text/plain", bytes);
		AgentAnswer notVideo = client.attach(conversation, VIDEO, "still.mp4", "image/png", bytes);
		AgentAnswer notImage = client.attach(conversation, IMAGE, "receipt.pdf", PDF, bytes);
		AgentAnswer notAType = client.attach(conversation, LINK, "receipt.pdf", "pdf", bytes);
		AgentAnswer blank = client.attach(conversation, LINK, " ", PDF, bytes);
		AgentAnswer notBase64 = client.call(AgentTools.ATTACH, args(conversation, AgentTools.BINDING_KEY, LINK, AgentContent.FILE_NAME_KEY, "a.pdf",
																		AgentContent.CONTENT_TYPE_KEY, PDF, AgentTools.BASE64_KEY, "not*base64"));

		assertAll(() -> assertRefused(blocked, AgentRefusal.BAD_REQUEST),
					() -> assertEquals("Filename run.exe is not allowed for contentLinkNone", blocked.message()),
					() -> assertRefused(hidden, AgentRefusal.BAD_REQUEST),
					() -> assertRefused(notVideo, AgentRefusal.TYPE_MISMATCH),
					() -> assertEquals("Filename still.mp4 is not a video, which contentVideoNone takes", notVideo.message()),
					() -> assertRefused(notImage, AgentRefusal.TYPE_MISMATCH),
					() -> assertEquals("Filename receipt.pdf is not an image, which contentImageNone takes", notImage.message()),
					() -> assertRefused(notAType, AgentRefusal.BAD_REQUEST),
					() -> assertRefused(blank, AgentRefusal.BAD_REQUEST),
					() -> assertRefused(notBase64, AgentRefusal.BAD_REQUEST),
					() -> assertEquals("The base64 of a.pdf is not valid base64", notBase64.message()),
					() -> assertEquals(before, storedFiles(), "nothing stored"));
	}

	/**
	 * The guard refuses a field the user cannot set: one disabled, one not editable (which no renderer offers an
	 * upload for), and one not on the view; download refuses one not on the view; and neither takes a field that is not
	 * a content field.
	 */
	@Test
	void theGuardRefusesWhatTheViewDoesNotLetTheUserChange() {
		String conversation = client.conversation(UPLOAD);
		byte[] bytes = bytes(10);
		AgentAnswer disabled = client.attach(conversation, UploadFixture.contentDisabledAutoPropertyName, "a.pdf", PDF, bytes);
		AgentAnswer readOnly = client.attach(conversation, UploadFixture.contentReadOnlyLinkPropertyName, "a.pdf", PDF, bytes);
		AgentAnswer notOnView = client.attach(conversation, "nowhere", "a.pdf", PDF, bytes);
		AgentAnswer downloadNotOnView = client.download(conversation, "nowhere");
		AgentAnswer empty = client.download(conversation, LINK);
		Map<String, Object> observed = ok(client.observe(conversation));
		handledView(HANDLER);
		String conditions = client.conversation(CONDITIONS);
		AgentAnswer text = client.attach(conditions, ConditionsFixture.textPropertyName, "a.pdf", PDF, bytes);
		AgentAnswer downloadText = client.download(conditions, ConditionsFixture.textPropertyName);

		assertAll(() -> assertRefused(disabled, Refusal.DISABLED.getCode()),
					() -> assertRefused(readOnly, Refusal.DISABLED.getCode()),
					() -> assertEquals(Boolean.TRUE, Objects.requireNonNull(field(observed, UploadFixture.contentReadOnlyLinkPropertyName)).get(AgentTools.DISABLED_KEY)),
					() -> assertRefused(notOnView, Refusal.NOT_ON_VIEW.getCode()),
					() -> assertRefused(downloadNotOnView, Refusal.NOT_ON_VIEW.getCode()),
					() -> assertRefused(empty, AgentRefusal.NOT_FOUND),
					() -> assertRefused(text, AgentRefusal.UNSUPPORTED),
					() -> assertRefused(downloadText, AgentRefusal.UNSUPPORTED));
	}

	/**
	 * A content widget bound to an attribute that is not content (which view validation refuses, so only a view built
	 * in code has one) is refused unsupported before anything is stored.
	 */
	@Test
	void aContentWidgetOnAnAttributeThatIsNotContentIsRefusedAndNothingIsStored() {
		ContentUpload upload = new ContentUpload();
		upload.setBinding(ConditionsFixture.textPropertyName);
		conditionsView(2, upload);
		int before = storedFiles();

		AgentAnswer attached = client.attach(client.conversation(CONDITIONS), ConditionsFixture.textPropertyName, "a.pdf", PDF, bytes(10));

		assertAll(() -> assertRefused(attached, AgentRefusal.UNSUPPORTED),
					() -> assertEquals(before, storedFiles(), "nothing stored"));
	}

	/**
	 * A field whose file the content store no longer has shows null, as there is nothing to show, and download refuses
	 * it notFound.
	 */
	@Test
	void aFileMissingFromTheStoreShowsNullAndIsNotFound() {
		String conversation = c(ok(client.attach(client.conversation(UPLOAD), LINK, "receipt.pdf", PDF, bytes(10))));
		AbstractContentManager.IMPLEMENTATION_CLASS = EmptyContentManager.class;

		Map<String, Object> observed = Objects.requireNonNull(field(ok(client.observe(conversation)), LINK));
		AgentAnswer downloaded = client.download(conversation, LINK);

		assertAll(() -> assertTrue(observed.containsKey(AgentTools.VALUE_KEY), observed.toString()),
					() -> assertNull(observed.get(AgentTools.VALUE_KEY)),
					() -> assertRefused(downloaded, AgentRefusal.NOT_FOUND),
					() -> assertEquals("The file of " + LINK + " is not in the content store", downloaded.message()));
	}

	/**
	 * A content store that fails is a failure, never a missing file: a checked failure is wrapped in an
	 * IllegalStateException with it as the cause, and a runtime one is thrown as it is.
	 */
	@Test
	void aContentStoreThatFailsIsAFailure() {
		String conversation = c(ok(client.attach(client.conversation(UPLOAD), LINK, "receipt.pdf", PDF, bytes(10))));
		AbstractContentManager.IMPLEMENTATION_CLASS = FailingContentManager.class;
		IllegalStateException checked = assertThrows(IllegalStateException.class, () -> client.observe(conversation));
		AbstractContentManager.IMPLEMENTATION_CLASS = BrokenContentManager.class;
		UnsupportedOperationException runtime = assertThrows(UnsupportedOperationException.class, () -> client.download(conversation, LINK));

		assertAll(() -> assertEquals("The content store failed reading a file", checked.getMessage()),
					() -> assertInstanceOf(IOException.class, checked.getCause()),
					() -> assertSame(BrokenContentManager.FAILURE, runtime));
	}

	/**
	 * A signature is a person's act: attaching to it and clearing it are refused notForAgents.
	 */
	@Test
	void aSignatureIsRefusedToAttachAndToClear() {
		handledView(HANDLER);
		String conversation = client.conversation(CONDITIONS);
		AgentAnswer attached = client.attach(conversation, SIGNATURE, "signature.png", "image/png", bytes(10));
		AgentAnswer cleared = client.set(conversation, SIGNATURE, null);

		assertAll(() -> assertRefused(attached, AgentRefusal.NOT_FOR_AGENTS),
					() -> assertEquals("contentSignature1 is a signature, which only a person can give in Skyve", attached.message()),
					() -> assertRefused(cleared, AgentRefusal.NOT_FOR_AGENTS));
	}

	/**
	 * A file the user may not access ({@code canAccessContent}) is refused on attach, before anything is stored, and on
	 * download and get; the observation shows the field without its value.
	 */
	@Test
	void aFileTheUserMayNotAccessIsRefusedAndLeftOutOfTheObservation() {
		String conversation = c(ok(client.attach(client.conversation(UPLOAD), LINK, "receipt.pdf", PDF, bytes(10))));
		User restricted = spy(client.principal().user());
		doReturn(Boolean.FALSE).when(restricted).canAccessContent(any(), any(), any(), any(), any(), any(), eq(LINK));
		client.actAs(restricted);
		int before = storedFiles();

		AgentAnswer attached = client.attach(conversation, LINK, "other.pdf", PDF, bytes(10));
		AgentAnswer downloaded = client.download(conversation, LINK);
		AgentAnswer got = client.get(conversation, LINK);
		Map<String, Object> observed = Objects.requireNonNull(field(ok(client.observe(conversation)), LINK));

		assertAll(() -> assertRefused(attached, AgentRefusal.SECURITY),
					() -> assertEquals(before, storedFiles(), "nothing stored"),
					() -> assertRefused(downloaded, AgentRefusal.SECURITY),
					() -> assertRefused(got, AgentRefusal.SECURITY),
					() -> assertFalse(observed.containsKey(AgentTools.VALUE_KEY), observed.toString()));
	}

	/**
	 * Access to a field's content in the agent UX/UI ({@code UserAccess.content}) is needed to attach and to download,
	 * as the content servlet and the browser's upload page need it in theirs: an access the user has only in other
	 * UX/UIs does not do.
	 */
	@Test
	void contentAccessTheUserLacksIsRefusedOnAttachAndDownload() {
		String conversation = c(ok(client.attach(client.conversation(UPLOAD), LINK, "receipt.pdf", PDF, bytes(10))));
		User restricted = spy(client.principal().user());
		doReturn(Boolean.FALSE).when(restricted).canAccess(argThat((UserAccess access) -> (access != null) && access.isContent()), eq(UxUi.AGENT_NAME));
		doReturn(Boolean.TRUE).when(restricted).canAccess(argThat((UserAccess access) -> (access != null) && access.isContent()));
		client.actAs(restricted);
		int before = storedFiles();

		AgentAnswer attached = client.attach(conversation, LINK, "other.pdf", PDF, bytes(10));
		AgentAnswer downloaded = client.download(conversation, LINK);

		assertAll(() -> assertRefused(attached, AgentRefusal.SECURITY),
					() -> assertEquals(before, storedFiles(), "nothing stored"),
					() -> assertRefused(downloaded, AgentRefusal.SECURITY));
	}

	/**
	 * Setting a content field to null clears it through set, which runs its changed handler, as attaching to it does.
	 */
	@Test
	void settingNullClearsAFileAndRunsItsHandlers() {
		handledView(HANDLER);
		int[] runs = new int[1];
		substituteHandler(counter(runs, AgentPolicy.allow));
		String attached = c(ok(client.attach(client.conversation(CONDITIONS), CONTENT, "receipt.pdf", PDF, bytes(10))));
		int afterAttach = runs[0];

		Map<String, Object> cleared = ok(client.set(attached, CONTENT, null));

		assertAll(() -> assertEquals(1, afterAttach, "the attach ran the handler"),
					() -> assertNull(value(cleared, CONTENT)),
					() -> assertEquals(2, runs[0], "the clear ran it again"));
	}

	/**
	 * An attach whose field's handler runs an action tagged human is held before the file is stored or the handler
	 * runs; confirmed, it stores the file once and runs the handler once.
	 */
	@Test
	void anAttachHeldForThePersonStoresNothingUntilConfirmed() {
		handledView(HANDLER);
		int[] runs = new int[1];
		substituteHandler(counter(runs, AgentPolicy.human));
		String conversation = client.conversation(CONDITIONS);
		byte[] bytes = bytes(10);
		Map<String, Object> arguments = args(conversation, AgentTools.BINDING_KEY, CONTENT, AgentContent.FILE_NAME_KEY, "receipt.pdf",
												AgentContent.CONTENT_TYPE_KEY, PDF, AgentTools.BASE64_KEY, Base64.getEncoder().encodeToString(bytes));
		int before = storedFiles();

		AgentAnswer held = client.call(AgentTools.ATTACH, arguments);
		int storedWhileHeld = storedFiles();
		int runsWhileHeld = runs[0];
		assertRefused(held, AgentRefusal.HUMAN_CONFIRMATION_REQUIRED);
		AgentConfirmation confirmation = Objects.requireNonNull(held.confirmation(), "the person is asked");
		Map<String, Object> confirmed = ok(client.confirm(confirmation.id(), AgentTools.ATTACH, arguments));

		assertAll(() -> assertEquals(before, storedWhileHeld, "nothing stored while held"),
					() -> assertEquals(0, runsWhileHeld, "no handler ran while held"),
					() -> assertEquals(1, runs[0], "the handler ran once confirmed"),
					() -> assertTrue(storedFiles() > before, "stored once confirmed"),
					() -> assertEquals("receipt.pdf", ((Map<?, ?>) Objects.requireNonNull(value(confirmed, CONTENT))).get(AgentContent.FILE_NAME_KEY)));
	}

	/**
	 * A file the user may not access on the record that would own it is refused before the field's handlers are
	 * checked, so that the person is never asked about an attach that storing the file would refuse, and nothing runs.
	 */
	@Test
	void anInaccessibleFileIsRefusedBeforeThePersonIsAsked() {
		handledView(HANDLER);
		int[] runs = new int[1];
		substituteHandler(counter(runs, AgentPolicy.human));
		String conversation = client.conversation(CONDITIONS);
		User restricted = spy(client.principal().user());
		doReturn(Boolean.FALSE).when(restricted).canAccessContent(any(), any(), any(), any(), any(), any(), eq(CONTENT));
		client.actAs(restricted);
		int before = storedFiles();

		AgentAnswer attached = client.attach(conversation, CONTENT, "receipt.pdf", PDF, bytes(10));

		assertAll(() -> assertRefused(attached, AgentRefusal.SECURITY),
					() -> assertNull(attached.confirmation(), "the person is not asked"),
					() -> assertEquals(0, runs[0], "no handler ran"),
					() -> assertEquals(before, storedFiles(), "nothing stored"));
	}

	/**
	 * Download, upload, BizPort export and import, report and print actions are refused, by class or by name, offered
	 * or not, naming their kind and saying that nothing ran; so is a handler that would run one.
	 */
	@Test
	void actionsThatMoveFilesOrRunReportsAreRefusedNamingTheirKind() {
		String conversation = client.conversation(CONDITIONS);
		List<String> messages = new ArrayList<>();
		for (String name : List.of("ConditionsDownload", "Download1", "ConditionsUpload", "ConditionsExport", "ConditionsImport", "Report1", "Print1")) {
			AgentAnswer refused = client.action(conversation, name);
			messages.add(refused.code() + ": " + refused.message());
		}
		handledView("Download1");
		AgentAnswer handled = client.set(client.conversation(CONDITIONS), CONTENT, null);

		String suffix = " action, which agents cannot run yet: nothing ran";
		assertAll(() -> assertEquals(List.of("unsupported: ConditionsDownload is a download" + suffix,
												"unsupported: Download1 is a download" + suffix,
												"unsupported: ConditionsUpload is an upload" + suffix,
												"unsupported: ConditionsExport is a BizPort export" + suffix,
												"unsupported: ConditionsImport is a BizPort import" + suffix,
												"unsupported: Report1 is a report" + suffix,
												"unsupported: Print1 is a print" + suffix),
										messages),
					() -> assertRefused(handled, AgentRefusal.UNSUPPORTED),
					() -> assertEquals("content1's event action Download1 is a download" + suffix, handled.message()));
	}

	/**
	 * Puts in place a view of the conditions fixture ({@link #HANDLED_VIEW}) whose content field's changed handler runs
	 * an action of the view.
	 */
	private void handledView(String actionName) {
		HandledContent handled = new HandledContent();
		handled.setBinding(CONTENT);
		ServerSideActionEventAction server = new ServerSideActionEventAction();
		server.setActionName(actionName);
		handled.getChangedActions().add(server);
		conditionsView(0, handled);
	}

	/**
	 * Puts in place a view of the conditions fixture ({@link #HANDLED_VIEW}) with a widget in place of one row's.
	 */
	private void conditionsView(int row, ContentUpload widget) {
		String xml = "<view name=\"edit\" title=\"" + CONDITIONS + "\" xmlns=\"http://www.skyve.org/xml/view\">" + HANDLED_VIEW + "</view>";
		ViewImpl view = XMLMetaData.unmarshalViewString(xml).convert(CONDITIONS + "'s edit view in a test");
		((Form) view.getContained().get(0)).getRows().get(row).getItems().get(0).setWidget(widget);
		Module module = c.getModule(AgentConversationClient.KITCHEN_SINK);
		view.resolve(UxUi.AGENT_NAME, c, module, module.getDocument(c, CONDITIONS), false);
		AgentFixtures.substituteView(CONDITIONS, view);
	}

	/**
	 * Makes the conditions fixture's Conditions Action 1, a metadata action, the given Java action: the repository
	 * answers no metadata for it, so that the document resolves the substituted class.
	 */
	private static void substituteHandler(ServerSideAction<Bean> action) {
		doReturn(null).when(ProvidedRepositoryFactory.get()).getMetaDataAction(any(), any(), eq(HANDLER));
		AgentFixtures.substituteAction(CONDITIONS, HANDLER, action);
	}

	/**
	 * An action of a policy that counts its runs.
	 */
	private static ServerSideAction<Bean> counter(int[] runs, AgentPolicy policy) {
		return new ServerSideAction<>() {
			@Override
			public ServerSideActionResult<Bean> execute(Bean bean, WebContext webContext) {
				runs[0]++;
				return new ServerSideActionResult<>(bean);
			}

			@Override
			public AgentPolicy getAgentPolicy() {
				return policy;
			}
		};
	}

	/**
	 * Returns a file's size from a content field's observed value.
	 */
	private static Object size(Object value) {
		return ((Map<?, ?>) Objects.requireNonNull(value, "a file")).get(AgentContent.SIZE_KEY);
	}

	/**
	 * Makes some bytes that are not all the same, so that a mangled copy would differ.
	 */
	private static byte[] bytes(int length) {
		byte[] result = new byte[length];
		new Random(length).nextBytes(result);
		return result;
	}

	/**
	 * Counts the files in the test's content directory.
	 */
	private static int storedFiles() {
		Path directory = Path.of(UtilImpl.CONTENT_DIRECTORY);
		if (! Files.isDirectory(directory)) {
			return 0;
		}
		try (Stream<Path> files = Files.walk(directory)) {
			return (int) files.filter(Files::isRegularFile).count();
		}
		catch (IOException e) {
			throw new UncheckedIOException(e);
		}
	}
}
