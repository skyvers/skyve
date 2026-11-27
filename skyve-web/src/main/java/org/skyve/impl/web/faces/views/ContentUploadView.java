package org.skyve.impl.web.faces.views;

import java.io.IOException;
import java.text.DecimalFormat;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import org.apache.commons.io.FilenameUtils;
import org.primefaces.PrimeFaces;
import org.primefaces.event.FileUploadEvent;
import org.primefaces.model.file.UploadedFile;
import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.content.AttachmentContent;
import org.skyve.content.MimeType;
import org.skyve.domain.Bean;
import org.skyve.domain.messages.ActionUnavailableException;
import org.skyve.domain.messages.DomainException;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.MessageException;
import org.skyve.domain.messages.MessageSeverity;
import org.skyve.domain.messages.SecurityException;
import org.skyve.domain.messages.UploadException;
import org.skyve.domain.messages.UploadException.Problem;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.cache.StateUtil;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.view.ActionAvailability;
import org.skyve.impl.metadata.view.widget.bound.input.ContentCapture;
import org.skyve.impl.metadata.view.widget.bound.input.ContentDisplay;
import org.skyve.impl.util.SvgMarkupSanitiser;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.AbstractWebContext;
import org.skyve.impl.web.UserAgent;
import org.skyve.impl.web.WebErrorUtil;
import org.skyve.impl.web.content.ContentMediaClassifier;
import org.skyve.impl.web.content.ContentMediaClassifier.ContentMediaKind;
import org.skyve.impl.web.faces.FacesAction;
import org.skyve.impl.web.faces.FacesWebContext;
import org.skyve.impl.web.faces.views.UnifiedUploadState.UploadAffordance;
import org.skyve.impl.web.faces.views.UnifiedUploadState.UploadCategory;
import org.skyve.impl.web.faces.views.UnifiedUploadState.UploadKind;
import org.skyve.metadata.controller.Upload;
import org.skyve.metadata.controller.UploadAction;
import org.skyve.metadata.controller.WebFileInputStream;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.router.UxUi;
import org.skyve.metadata.user.User;
import org.skyve.metadata.user.UserAccess;
import org.skyve.metadata.view.TextOutput.Sanitisation;
import org.skyve.metadata.view.View.ViewType;
import org.skyve.persistence.Persistence;
import org.skyve.util.Binder;
import org.skyve.util.OWASP;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.annotation.PostConstruct;
import jakarta.enterprise.context.RequestScoped;
import jakarta.faces.annotation.ManagedProperty;
import jakarta.faces.application.FacesMessage;
import jakarta.faces.application.FacesMessage.Severity;
import jakarta.faces.context.ExternalContext;
import jakarta.faces.context.FacesContext;
import jakarta.inject.Inject;
import jakarta.inject.Named;
import jakarta.servlet.http.HttpServletRequest;

/**
 * Models a view interaction and binds it to the active Skyve web context.
 */
@RequestScoped
@Named("_skyveContent")
@SuppressWarnings("java:S1192") // Repeated literals are deliberate upload view response fragments.
public class ContentUploadView extends AbstractUploadView {
	private static final long serialVersionUID = -6769960348990922565L;

	private static final String FAILURE_MESSAGE_SUMMARY = "Failure";

	/**
	 * Tells a PrimeFaces upload page's owner, from within the page's frame, that its upload action has run, so that hiding
	 * the page refreshes the view; with {@code true} and the page's messages (the upload succeeded), also shows the
	 * messages in the view's growl and closes the page, as a content upload's page is closed. See
	 * {@code SKYVE.PF.afterActionUpload}. A SmartClient upload window has no PrimeFaces owner, so the script does nothing
	 * there.
	 */
	private static final String AFTER_ACTION_UPLOAD_SCRIPT = "var w=SKYVE.Util.findPrimeFacesWindow();if(w){w.SKYVE.PF.afterActionUpload(window,%s)}";

	/**
	 * The callback parameter that tells a SmartClient upload window, once its upload action has run, whether the upload
	 * succeeded: upload.xhtml's {@code skyveAfterActionUpload} (the upload's {@code oncomplete}) refreshes the view, and
	 * when it is {@code true}, shows the page's messages ({@link #MESSAGES_PARAM}) in the view's growl and closes the
	 * window, as a content upload's window is closed.
	 */
	private static final String ACTION_UPLOAD_SUCCEEDED_PARAM = "actionUploadSucceeded";

	@Inject
	@ManagedProperty(value = "#{param." + AbstractWebContext.RESOURCE_FILE_NAME + "}")
	@SuppressWarnings("java:S6813") // allow member injection
	private @Nullable String contentBinding;

	@Inject
	@ManagedProperty(value = "#{param." + AbstractWebContext.ACTION_NAME + "}")
	@SuppressWarnings("java:S6813") // allow member injection
	private @Nullable String action;

	@Inject
	@ManagedProperty(value = "#{param._m}")
	@SuppressWarnings("java:S6813") // allow member injection
	private @Nullable String companionBinding;

	@Inject
	@ManagedProperty(value = "#{param._u}")
	@SuppressWarnings("java:S6813") // allow member injection
	private @Nullable String uploadKind;

	@Inject
	@ManagedProperty(value = "#{param._d}")
	@SuppressWarnings("java:S6813") // allow member injection
	private @Nullable String display;

	@Inject
	@ManagedProperty(value = "#{param._cap}")
	@SuppressWarnings("java:S6813") // allow member injection
	private @Nullable String capture;

	@Inject
	@ManagedProperty(value = "#{param._af}")
	@SuppressWarnings("java:S6813") // allow member injection
	private @Nullable String uploadAffordance;

	/**
	 * SVG markup drawn over an image in the upload page's editor, posted with the image.
	 */
	@Inject
	@ManagedProperty(value = "#{param._mk}")
	@SuppressWarnings("java:S6813") // allow member injection
	private @Nullable String markup;

	@Inject
	@ManagedProperty(value = "#{param." + AbstractWebContext.GRID_BINDING_NAME + "}")
	@SuppressWarnings("java:S6813") // allow member injection
	private @Nullable String dataWidgetBinding;

	@Inject
	@ManagedProperty(value = "#{param." + AbstractWebContext.ID_NAME + "}")
	@SuppressWarnings("java:S6813") // allow member injection
	private @Nullable String elementBizId;

	// Request state is nullable until JSF has injected parameters and @PostConstruct has parsed them.
	private @Nullable UnifiedUploadState uploadState;
	private @Nullable UploadAffordance activeUploadAffordance;

	/**
	 * Creates the request-scoped content upload view with framework content upload limits.
	 */
	public ContentUploadView() {
		super(UtilImpl.UPLOADS_CONTENT_WHITELIST_REGEX, UtilImpl.UPLOADS_CONTENT_MAXIMUM_SIZE_IN_MB);
	}

	/**
	 * Creates a content upload view with explicit whitelist and size constraints.
	 *
	 * @param whitelistRegex case-insensitive regex used to validate file names; may be {@code null}
	 * @param maximumSizeMB maximum allowed upload size in megabytes
	 */
	protected ContentUploadView(@Nullable String whitelistRegex, int maximumSizeMB) {
		super(whitelistRegex, maximumSizeMB);
	}

	@Override
	@PostConstruct
	public void postConstruct() {
		super.postConstruct();
		contentBinding = OWASP.sanitise(Sanitisation.text, UtilImpl.processStringValue(contentBinding));
		action = OWASP.sanitise(Sanitisation.text, UtilImpl.processStringValue(action));
		companionBinding = OWASP.sanitise(Sanitisation.text, UtilImpl.processStringValue(companionBinding));
		uploadKind = OWASP.sanitise(Sanitisation.text, UtilImpl.processStringValue(uploadKind));
		display = OWASP.sanitise(Sanitisation.text, UtilImpl.processStringValue(display));
		capture = OWASP.sanitise(Sanitisation.text, UtilImpl.processStringValue(capture));
		uploadAffordance = OWASP.sanitise(Sanitisation.text, UtilImpl.processStringValue(uploadAffordance));
		dataWidgetBinding = OWASP.sanitise(Sanitisation.text, UtilImpl.processStringValue(dataWidgetBinding));
		elementBizId = OWASP.sanitise(Sanitisation.text, UtilImpl.processStringValue(elementBizId));
		UnifiedUploadState state = UnifiedUploadState.fromRoute(
				(uploadKind == null) ? UploadKind.boundContent.name() : uploadKind,
				getContext(),
				getBinding(),
				contentBinding,
				action,
				(display == null) ? defaultDisplay().name() : display,
				(capture == null) ? defaultCapture().name() : capture,
				null,
				companionBinding,
				null);
		UploadAffordance affordance = resolveActiveUploadAffordance(state, uploadAffordance);
		uploadState = state;
		activeUploadAffordance = affordance;
		uploadAffordance = affordance.name();
		applyUploadLimits(state.categoryFor(affordance));
	}

	/**
	 * Restores cached upload conversation state before the page is rendered.
	 */
	public void preRender() {
		new FacesAction<Void>() {
			@Override
			public @Nullable Void callback() throws Exception {
				initialise();
				return null;
			}
		}.execute();
	}

	/**
	 * Returns the binding that stores the uploaded content identifier.
	 *
	 * @return sanitised content binding, or {@code null} before post construction or for malformed routes
	 */
	public @Nullable String getContentBinding() {
		return contentBinding;
	}

	/**
	 * Returns the upload action name requested by an action-upload route.
	 *
	 * @return sanitised action name, or {@code null} for bound content uploads
	 */
	public @Nullable String getAction() {
		return action;
	}

	private final List<Problem> problems = new ArrayList<>();

	/**
	 * Returns action-upload problems accumulated during processing.
	 *
	 * @return collected upload problems
	 */
	public @Nonnull List<Problem> getProblems() {
		return problems;
	}

	/**
	 * Returns the validated unified upload state for the current request.
	 *
	 * @return upload state, or {@code null} before JSF post construction
	 */
	public @Nullable UnifiedUploadState getUploadState() {
		return uploadState;
	}

	/**
	 * Returns the selected upload affordance represented by the current request.
	 *
	 * <p>The value is posted by {@code upload.xhtml} as {@code _af} when a route
	 * exposes more than one affordance, for example {@code capture="all"}. The
	 * value is validated against the metadata-derived route state during
	 * {@link #postConstruct()} before it is used to select upload limits.
	 *
	 * @return selected upload affordance value for the hidden form field, or {@code null} before post construction
	 */
	public @Nullable String getUploadAffordance() {
		return uploadAffordance;
	}

	/**
	 * Returns the sanitised data-widget binding for row-targeted content uploads.
	 *
	 * @return data-widget binding, or {@code null} for parent/current-bean uploads
	 */
	public @Nullable String getDataWidgetBinding() {
		return dataWidgetBinding;
	}

	/**
	 * Returns the row biz id for row-targeted content uploads.
	 *
	 * @return row biz id, or {@code null} for parent/current-bean uploads
	 */
	public @Nullable String getElementBizId() {
		return elementBizId;
	}

	/**
	 * Returns the resolved display mode for the bound content upload route.
	 *
	 * @return resolved display mode
	 */
	public @Nonnull ContentDisplay getDisplay() {
		return (uploadState == null) ? ContentDisplay.auto : uploadState.getDisplay();
	}

	/**
	 * Returns the resolved capture mode for the bound content upload route.
	 *
	 * @return resolved capture mode
	 */
	public @Nonnull ContentCapture getCapture() {
		return (uploadState == null) ? ContentCapture.none : uploadState.getCapture();
	}

	/**
	 * Indicates whether this route uses image-specific upload controls.
	 *
	 * @return {@code true} when the route is image-capable
	 */
	public boolean isImageUpload() {
		return (uploadState != null) && UploadCategory.image.equals(uploadState.categoryFor(getActiveUploadAffordance()));
	}

	/**
	 * Indicates whether this route uses video-specific upload controls.
	 *
	 * @return {@code true} when the route is video-capable
	 */
	public boolean isVideoUpload() {
		return (uploadState != null) && UploadCategory.video.equals(uploadState.categoryFor(getActiveUploadAffordance()));
	}

	/**
	 * Indicates whether the normal choose/upload control should be shown.
	 *
	 * @return {@code true} after post construction when generic file upload is an allowed affordance
	 */
	public boolean isGenericUploadAllowed() {
		return isAffordanceAllowed(UploadAffordance.generic);
	}

	/**
	 * Indicates whether the camera/photo capture affordance should be shown.
	 *
	 * @return {@code true} after post construction when camera capture is an allowed affordance
	 */
	public boolean isCameraUploadAllowed() {
		return isAffordanceAllowed(UploadAffordance.camera);
	}

	/**
	 * Indicates whether the video capture affordance should be shown.
	 *
	 * @return {@code true} after post construction when video capture is an allowed affordance
	 */
	public boolean isVideoUploadAllowed() {
		return isAffordanceAllowed(UploadAffordance.video);
	}

	/**
	 * Returns the HTML accept hint for the active upload affordance.
	 *
	 * @return {@code image/*} for image/camera routes, {@code video/*} for video routes, or {@code null} for generic managed-content uploads
	 */
	public @Nullable String getAccept() {
		UploadAffordance affordance = getActiveUploadAffordance();
		if (UploadAffordance.camera.equals(affordance)) {
			return "image/*";
		}
		if (UploadAffordance.video.equals(affordance)) {
			return "video/*";
		}
		if ((uploadState != null) && UploadCategory.image.equals(uploadState.categoryFor(affordance))) {
			return "image/*";
		}
		if ((uploadState != null) && UploadCategory.video.equals(uploadState.categoryFor(affordance))) {
			return "video/*";
		}
		return null;
	}

	/**
	 * Returns the HTML capture hint for the active upload affordance.
	 *
	 * @return {@code environment} for camera capture, {@code camcorder} for video capture, or {@code null} when the generic file picker is active
	 */
	public @Nullable String getCaptureHint() {
		UploadAffordance affordance = getActiveUploadAffordance();
		if (UploadAffordance.camera.equals(affordance)) {
			return "environment";
		}
		if (UploadAffordance.video.equals(affordance)) {
			return "camcorder";
		}
		return null;
	}

	/**
	 * Returns the image upload limit used by client-side camera capture compression.
	 *
	 * @return image upload maximum size in bytes
	 */
	@SuppressWarnings("static-method") // JSF EL resolves upload.xhtml bean properties through instance getters.
	public long getCameraMaximumSizeInBytes() {
		return UtilImpl.UPLOADS_IMAGE_MAXIMUM_SIZE_IN_MB * MB_IN_BYTES;
	}

	/**
	 * Validates the uploaded file against the active upload route.
	 *
	 * <p>Side effects: delegates to the base upload validation, which may enqueue a
	 * Faces message. Adds a media-specific validation message when an image-capable
	 * or video-capable route receives content that cannot be classified as the
	 * route's required media kind.
	 *
	 * @param file uploaded file metadata and content wrapper; must not be {@code null}
	 * @param fc active Faces context used for validation messages; must not be {@code null}
	 * @return {@code true} when the file satisfies size, whitelist, and route media-kind checks
	 */
	@Override
	protected boolean validFile(@Nonnull UploadedFile file, @Nonnull FacesContext fc) {
		if (! super.validFile(file, fc)) {
			return false;
		}
		ContentMediaKind mediaKind = ContentMediaClassifier.classify(file.getContentType(), file.getFileName());
		if (isImageUpload() && (! ContentMediaKind.image.equals(mediaKind))) {
			LOGGER.warn("FileUpload - Filename {} is not an image upload", file.getFileName());
			FacesMessage msg = new FacesMessage("Failure", "Filename " + OWASP.escapeHtml(file.getFileName()) + " is not an image");
			fc.addMessage(null, msg);
			return false;
		}
		if (isVideoUpload() && (! ContentMediaKind.video.equals(mediaKind))) {
			LOGGER.warn("FileUpload - Filename {} is not a video upload", file.getFileName());
			FacesMessage msg = new FacesMessage("Failure", "Filename " + OWASP.escapeHtml(file.getFileName()) + " is not a video");
			fc.addMessage(null, msg);
			return false;
		}
		return true;
	}

	/**
	 * Returns the default display mode when legacy upload routes omit unified route
	 * metadata.
	 *
	 * @return default display mode
	 */
	@SuppressWarnings("static-method") // Legacy image wrapper overrides this route default.
	protected @Nonnull ContentDisplay defaultDisplay() {
		return ContentDisplay.auto;
	}

	/**
	 * Returns the default capture mode when legacy upload routes omit unified route
	 * metadata.
	 *
	 * @return default capture mode
	 */
	private static @Nonnull ContentCapture defaultCapture() {
		return ContentCapture.none;
	}

	/**
	 * Processes a PrimeFaces file upload event for a bound managed-content field.
	 *
	 * <p>Side effects: when access and validation pass, stores the content,
	 * refreshes the cached web conversation, and writes a browser callback script to
	 * update the opener.
	 *
	 * @param event PrimeFaces upload event; must not be {@code null}
	 * @throws Exception if file streaming or content persistence fails
	 */
	public void handleFileUpload(@Nonnull FileUploadEvent event) throws Exception {
		Objects.requireNonNull(event, "Upload event");
		if ((uploadState != null) && UploadKind.action.equals(uploadState.getUploadKind())) {
			handleActionFileUpload(event);
			return;
		}
		FacesContext fc = Objects.requireNonNull(FacesContext.getCurrentInstance(), "Faces context");
		UploadedFile file = Objects.requireNonNull(event.getFile(), "Uploaded file");
		if (! validFile(file, fc)) {
			return;
		}
		upload(file.getFileName(),
				file.getContent(),
				file.getContentType(),
				fc);
	}

	/**
	 * Stores uploaded content against the bound managed-content field.
	 *
	 * <p>Side effects: verifies content and document access, writes the content to
	 * the content repository, caches the updated web conversation, rolls back
	 * persistence on failure, and enqueues a Faces message for user-visible upload
	 * errors. This method deliberately avoids {@link FacesAction} so upload iframe
	 * errors render as growls instead of being swallowed by normal action handling.
	 *
	 * @param fileName uploaded file name; must not be {@code null} when the upload reaches content persistence
	 * @param fileContents uploaded bytes; must not be {@code null} when the upload reaches content persistence
	 * @param contentType uploaded MIME type, or {@code null} when the browser did not supply one
	 * @param fc active Faces context used for messages and request lookup; must not be {@code null}
	 * @throws Exception if content persistence or access checks fail before the method handles the error
	 */
	private void upload(@Nullable String fileName,
							@Nullable byte[] fileContents,
							@Nullable String contentType,
							@Nonnull FacesContext fc) throws Exception {
		// If there is no access, don't process the upload and return to allow the view to render the no access message
		if (! isCanAccess()) {
			return;
		}

		String context = getContext();
		if ((context == null) || (contentBinding == null)) {
			LOGGER.warn("FileUpload - Malformed URL on Upload Action - context or contentBinding is null");
			FacesMessage msg = new FacesMessage("Failure", "Malformed URL");
			fc.addMessage(null, msg);
			return;
		}

		ExternalContext ec = fc.getExternalContext();
		HttpServletRequest request = (HttpServletRequest) ec.getRequest();

		AbstractWebContext webContext = StateUtil.getCachedConversation(context, request);
		if (webContext == null) {
			LOGGER.warn("FileUpload - Malformed URL on Content Upload - context does not exist");
			FacesMessage msg = new FacesMessage("Failure", "Malformed URL");
			fc.addMessage(null, msg);
			return;
		}

		// NB Persistence has been set with the restore processing inside the SkyveFacesPhaseListener
		Persistence persistence = CORE.getPersistence();
		try {
			Bean currentBean = webContext.getCurrentBean();
			Bean bean = currentBean;

			String binding = getBinding();
			if (binding != null) {
				bean = (Bean) BindUtil.get(bean, binding);
			}
			if (dataWidgetBinding != null) {
				String unsanitisedDataWidgetBinding = BindUtil.unsanitiseBinding(dataWidgetBinding);
				if ((unsanitisedDataWidgetBinding == null) || (elementBizId == null)) {
					throw new IllegalStateException("dataWidgetBinding or elementBizId is null");
				}
				bean = Binder.getElementInCollection(Objects.requireNonNull(bean, "bean"), unsanitisedDataWidgetBinding, Objects.requireNonNull(elementBizId, "elementBizId"));
			}
			if (bean == null) { // should never happen
				throw new IllegalStateException("bean is null");
			}

			// Check content access
			User user = persistence.getUser();
			String bizModule = bean.getBizModule();
			String bizDocument = bean.getBizDocument();
			UxUi uxui = UserAgent.getSelection(request).getUxUi();
			String unsanitisedContentBinding = BindUtil.unsanitiseBinding(contentBinding);
			if (unsanitisedContentBinding == null) { // contentBinding was checked above
				throw new IllegalStateException("contentBinding is null");
			}
			EXT.checkAccess(user, UserAccess.content(bizModule, bizDocument, unsanitisedContentBinding), uxui.getName());

			// Check document access
			Customer customer = user.getCustomer();
			Document document = customer.getModule(bizModule).getDocument(customer, bizDocument);
			if (! user.canAccessDocument(document)) {
				throw new SecurityException("view this document", user.getName());
			}

			// Add to content
			// NB This handles compound bindings and checks for content access on the content owning bean
			String uploadedFileName = Objects.requireNonNull(fileName, "Uploaded file name");
			byte[] uploadedFileContents = Objects.requireNonNull(fileContents, "Uploaded file content");
			AttachmentContent content = FacesContentUtil.handleFileUpload(uploadedFileName,
																			uploadedFileContents,
																			contentType,
																			sanitisedMarkup(contentType),
																			bean,
																			unsanitisedContentBinding);
			String contentId = Objects.requireNonNull(content.getContentId(), "Uploaded content id");

			// only put conversation in cache if we have been successful in executing
			StateUtil.commitAndCacheConversation(webContext);

			// update the content UUID value on the client and popoff the window on the stack
			String sanitisedContentBinding = Objects.requireNonNull(BindUtil.sanitiseBinding(contentBinding), "Sanitised content binding");
			PrimeFaces.current().executeScript(createUploadSuccessScript(bean, content, contentId, sanitisedContentBinding));
		}
		catch (Exception e) {
			persistence.rollback();
			addContentUploadFailure(e, fc);
		}
		// NB No need to disconnect Persistence as it is done in the SkyveFacesPhaseListener after the response is rendered.
	}

	/**
	 * Returns the SVG markup posted with an image upload as {@code _mk}, sanitised for storage.
	 *
	 * <p>Markup is only kept for raster images, as that is what it is drawn over.
	 * Markup that cannot be sanitised is logged and dropped, so the image still uploads.
	 *
	 * @param contentType the uploaded content type, or {@code null} when unknown
	 * @return the sanitised markup, or {@code null} when there is none to store
	 */
	private @Nullable String sanitisedMarkup(@Nullable String contentType) {
		if ((markup == null) ||
				(contentType == null) ||
				(! contentType.startsWith("image/")) ||
				MimeType.svg.toString().equals(contentType)) {
			return null;
		}
		try {
			return SvgMarkupSanitiser.sanitise(markup);
		}
		catch (IllegalArgumentException e) {
			LOGGER.warn("Image markup posted with an upload to {} was dropped: {}", OWASP.sanitiseLog(contentBinding), e.getMessage());
			return null;
		}
	}

	/**
	 * Processes an uploaded file for an action route while preserving
	 * legacy action-upload semantics.
	 *
	 * <p>The upload is refused unless the view of the bean's own document, for the
	 * request's UX/UI, offers a reachable trigger for the action in the bean's
	 * current state (see {@link ActionAvailability}). SmartClient saves the form
	 * before it opens the upload page, so a saved edit that changes the action's
	 * conditions decides the check; PrimeFaces opens the upload page without
	 * saving, so the state of the last postback decides.
	 *
	 * <p>Side effects: executes the configured upload action, updates the cached
	 * conversation bean when the action returns one, rolls persistence back for
	 * upload errors, and enqueues user-facing JSF messages. Once the upload action
	 * has run, the page is sent a script that, in PrimeFaces, has the view
	 * refreshed when the page closes, and closes the page if the upload had no
	 * problems; and a callback parameter that, in SmartClient, has the window
	 * closed if the upload had no problems (the view is refreshed either way). An
	 * upload with problems (errors or warnings) leaves the page open, showing
	 * them. A refusal's
	 * {@link ActionUnavailableException} is caught, not thrown: it is logged as a
	 * warning, rolled back, and enqueued as the refusal's localised message. A
	 * {@link MessageException} (such as a {@code ValidationException}) that the
	 * upload action throws is shown as the upload's problems, as an
	 * {@link UploadException}'s are, except an {@link ActionUnavailableException},
	 * which the upload action or an interceptor can also throw: that is shown as the
	 * refusal, as above.
	 *
	 * @param event PrimeFaces upload event; must not be {@code null}
	 * @throws Exception if upload preconditions or processing fail unexpectedly
	 */
	@SuppressWarnings("java:S3776") // Mirrors legacy action-upload semantics.
	private void handleActionFileUpload(@Nonnull FileUploadEvent event) throws Exception {
		if (! isCanAccess()) {
			return;
		}

		FacesContext fc = Objects.requireNonNull(FacesContext.getCurrentInstance(), "Faces context");
		UploadedFile file = Objects.requireNonNull(event.getFile(), "Uploaded file");
		if (! validFile(file, fc)) {
			return;
		}

		String context = getContext();
		if ((context == null) || (action == null)) {
			LOGGER.warn("FileUpload - Malformed URL on Upload Action - context, binding, or action is null");
			FacesMessage msg = new FacesMessage(FAILURE_MESSAGE_SUMMARY, "Malformed URL");
			fc.addMessage(null, msg);
			return;
		}
		String actionName = Objects.requireNonNull(action, "Upload action");

		ExternalContext ec = fc.getExternalContext();
		HttpServletRequest request = (HttpServletRequest) ec.getRequest();

		AbstractWebContext webContext = StateUtil.getCachedConversation(context, request);
		if (webContext == null) {
			LOGGER.warn("FileUpload - Malformed URL on Upload Action - context does not exist");
			FacesMessage msg = new FacesMessage(FAILURE_MESSAGE_SUMMARY, "Malformed URL");
			fc.addMessage(null, msg);
			return;
		}

		Persistence persistence = CORE.getPersistence();
		try {
			User user = persistence.getUser();
			CustomerImpl customer = (CustomerImpl) user.getCustomer();

			Bean currentBean = webContext.getCurrentBean();

			Bean bean = currentBean;
			String binding = getBinding();
			if (binding != null) {
				bean = (Bean) BindUtil.get(bean, binding);
			}
			if (bean == null) {
				throw new IllegalStateException("bean is null");
			}

			Module module = customer.getModule(bean.getBizModule());
			Document document = module.getDocument(customer, bean.getBizDocument());

			if (! user.canExecuteAction(document, actionName)) {
				throw new SecurityException(actionName, user.getName());
			}
			String uxui = UserAgent.getSelection(request).getUxUi().getName();
			ActionAvailability.check(user,
										document,
										document.getView(uxui,
															customer,
															bean.isCreated() ?
																ViewType.edit.toString() :
																ViewType.create.toString()),
										uxui,
										bean,
										actionName);
			UploadAction<Bean> uploadAction = document.getUploadAction(customer, actionName, true);
			UploadException exception = new UploadException();
			MimeType mimeType = null;
			try {
				mimeType = MimeType.valueOf(file.getContentType());
			}
			catch (@SuppressWarnings("unused") Exception e) {
				// do nothing
			}

			try (WebFileInputStream in = new WebFileInputStream(file.getInputStream())) {
				try {
					Upload upload = new Upload(FilenameUtils.getName(file.getFileName()), in, mimeType);
					boolean vetoed = customer.interceptBeforeUploadAction(document, actionName, bean, upload, webContext);
					if (! vetoed) {
						bean = uploadAction.upload(bean, upload, exception, webContext);
						if (binding == null) {
							webContext.setCurrentBean(bean);
						}
						else {
							BindUtil.set(currentBean, binding, bean);
						}

						customer.interceptAfterUploadAction(document, actionName, bean, upload, webContext);

						if (exception.hasErrors()) {
							throw exception;
						}
					}
				}
				finally {
					in.processed();
				}
			}
			catch (UploadException e) {
				LOGGER.warn("File upload completed with user-facing upload problems.", e);
				persistence.rollback();
				exception = e;
			}
			catch (RuntimeException e) {
				// An unavailable action is refused by the outer handler, as every other action is; anything that is not a
				// message exception is unexpected, and is handled there too
				if ((e instanceof ActionUnavailableException) || (! (e instanceof MessageException messageException))) {
					throw e;
				}
				// A refusal by a validation (or another message exception) is shown as the upload's problems, as an
				// UploadException's are, rather than as an unexpected failure. As for an UploadException, the persistence
				// is rolled back and the conversation (whose bean the action did not replace) is cached again.
				LOGGER.warn("File upload refused with a message exception.", e);
				persistence.rollback();
				exception = uploadException(messageException);
			}
			catch (IOException e) {
				throw new DomainException("File Upload could not be processed", e);
			}

			addWebContextNotifications(webContext, fc);
			StateUtil.commitAndCacheConversation(webContext);

			boolean success = (! exception.hasProblems());
			if (success) {
				addActionUploadSuccess(file, fc);
			}
			else {
				addActionUploadProblems(exception, fc);
			}
			PrimeFaces primeFaces = PrimeFaces.current();
			PrimeFaces.Ajax ajax = primeFaces.ajax();
			if (success) {
				// The page closes: its messages are shown in the view's growl instead
				String messages = messagesJSON(fc);
				primeFaces.executeScript(String.format(AFTER_ACTION_UPLOAD_SCRIPT, "true," + messages));
				ajax.addCallbackParam(ACTION_UPLOAD_SUCCEEDED_PARAM, Boolean.TRUE);
				ajax.addCallbackParam(MESSAGES_PARAM, messages);
			}
			else {
				primeFaces.executeScript(String.format(AFTER_ACTION_UPLOAD_SCRIPT, "false"));
				ajax.addCallbackParam(ACTION_UPLOAD_SUCCEEDED_PARAM, Boolean.FALSE);
			}
		}
		catch (ActionUnavailableException e) {
			// Logged as a warning when refused, so show the user the refusal's message rather than an error reference
			persistence.rollback();
			FacesMessage msg = new FacesMessage(FacesMessage.SEVERITY_ERROR, FAILURE_MESSAGE_SUMMARY, OWASP.sanitiseMessage(e.getMessages().get(0).getText()));
			fc.addMessage(null, msg);
		}
		catch (Exception e) {
			persistence.rollback();
			String reference = WebErrorUtil.logUnexpectedAndGetReference(LOGGER, "File upload failed for action " + actionName, e);
			FacesMessage msg = new FacesMessage(FacesMessage.SEVERITY_ERROR, FAILURE_MESSAGE_SUMMARY, WebErrorUtil.genericMessage(reference));
			fc.addMessage(null, msg);
		}
	}

	/**
	 * Adds the growls and messages that the upload action or an interceptor added to the conversation's web context as
	 * the page's messages, as {@code FacesWebContext} adds them (but with the text once), so that the page shows them,
	 * and carries them to the view when it closes. Only a SmartClient conversation ({@code SmartClientWebContext}) holds
	 * them: a PrimeFaces one adds them to the page's messages straight away, and has none to add here.
	 *
	 * @param webContext the conversation the upload action ran in; must not be {@code null}
	 * @param fc active Faces context used for messages; must not be {@code null}
	 */
	private static void addWebContextNotifications(@Nonnull AbstractWebContext webContext, @Nonnull FacesContext fc) {
		addNotifications(webContext.getGrowls(), fc);
		addNotifications(webContext.getMessages(), fc);
	}

	/**
	 * Adds growls or messages, each a severity and a summary, as messages with that summary and an empty detail, so
	 * that the page's growl (which shows details) shows the text once.
	 *
	 * @param notifications the growls or messages, or {@code null} for none
	 * @param fc active Faces context used for messages; must not be {@code null}
	 */
	private static void addNotifications(@Nullable List<Map<String, String>> notifications, @Nonnull FacesContext fc) {
		if (notifications != null) {
			for (Map<String, String> notification : notifications) {
				String text = notification.get("summary");
				Severity severity = FacesWebContext.determineFacesSeverity(MessageSeverity.valueOf(notification.get("severity")));
				// an empty detail, not null: a message without a detail shows its summary as its detail
				fc.addMessage(null, new FacesMessage(severity, text, ""));
			}
		}
	}

	/**
	 * Converts a message exception (such as a {@code ValidationException}) that an upload action threw into the
	 * upload's errors, so that it is shown as an {@link UploadException}'s problems are.
	 *
	 * @param messageException the refusal; must not be {@code null}
	 * @return an upload exception with an error for each of the refusal's messages; where is the message's bindings
	 */
	static @Nonnull UploadException uploadException(@Nonnull MessageException messageException) {
		UploadException result = new UploadException();
		for (Message message : messageException.getMessages()) {
			String where = String.join(", ", message.getBindings());
			// the page shows a problem as text, and a message is markup
			result.addError(new Problem(OWASP.messageText(message.getText()), where.isEmpty() ? null : where));
		}
		return result;
	}

	/**
	 * Shows why a content upload failed: a refusal's messages (a {@link MessageException}, such as a validation), or
	 * else an error reference for an unexpected failure, which is logged.
	 *
	 * @param e the failure; must not be {@code null}
	 * @param fc active Faces context used for messages; must not be {@code null}
	 */
	private void addContentUploadFailure(@Nonnull Exception e, @Nonnull FacesContext fc) {
		if (e instanceof MessageException messageException) {
			// A refusal (such as a validation) is expected: show its messages as errors, as a Faces action does
			if (LOGGER.isWarnEnabled()) {
				LOGGER.warn("Content upload refused for binding {}", OWASP.sanitiseLog(contentBinding), e);
			}
			addMessageExceptionMessages(messageException, fc);
		}
		else {
			String reference = WebErrorUtil.logUnexpectedAndGetReference(LOGGER, "Content upload failed for binding " + contentBinding, e);
			FacesMessage msg = new FacesMessage(FacesMessage.SEVERITY_ERROR, FAILURE_MESSAGE_SUMMARY, WebErrorUtil.genericMessage(reference));
			fc.addMessage(null, msg);
		}
	}

	/**
	 * Adds a message exception's messages as error messages, each its sanitised markup (see
	 * {@link OWASP#sanitiseMessage(String)}), which the page's growl shows unescaped.
	 *
	 * @param messageException the refusal; must not be {@code null}
	 * @param fc active Faces context used for messages; must not be {@code null}
	 */
	private static void addMessageExceptionMessages(@Nonnull MessageException messageException, @Nonnull FacesContext fc) {
		for (Message message : messageException.getMessages()) {
			fc.addMessage(null, new FacesMessage(FacesMessage.SEVERITY_ERROR, FAILURE_MESSAGE_SUMMARY, OWASP.sanitiseMessage(message.getText())));
		}
	}

	/**
	 * Adds action-upload validation problems to the request model and queues the
	 * matching summary message.
	 *
	 * <p>Side effects: mutates {@link #problems} and adds a Faces message to the
	 * supplied context.
	 *
	 * @param exception upload exception containing user-facing errors and warnings; must not be {@code null}
	 * @param fc active Faces context used for messages; must not be {@code null}
	 */
	private void addActionUploadProblems(@Nonnull UploadException exception, @Nonnull FacesContext fc) {
		for (Problem error : exception.getErrors()) {
			problems.add(error);
		}
		for (Problem warning : exception.getWarnings()) {
			problems.add(warning);
		}

		if (exception.hasErrors()) {
			String message = "The import did <b>NOT</b> complete successfully.<br/>" +
								"No data has changed as a result of this import.<br/>" +
								"Please review the errors and warnings displayed before closing this window.<br/>" +
								"The above list includes only the first 50 errors and warnings, there may be more.<br/>" +
								"If the nature of the problem is not clear from the message, it may be because it is caused by another issue being compounded.<br/>" +
								"In this case, you may find that fixing one or two problems you can easily identify, may resolve a number of related issues.";
			FacesMessage msg = new FacesMessage(FacesMessage.SEVERITY_ERROR, "Unsuccessful", message);
			fc.addMessage(null, msg);
		}
		else {
			String message = "The import completed successfully with warnings.<br/>" +
								"Please review the warnings displayed before closing this window.<br/>" +
								"The above list includes only the first 50 errors and warnings, there may be more.<br/>" +
								"If the nature of the problem is not clear from the message, it may be because it is caused by another issue being compounded.<br/>" +
								"In this case, you may find that fixing one or two problems you can easily identify, may resolve a number of related issues.";
			FacesMessage msg = new FacesMessage(FacesMessage.SEVERITY_WARN, "Successful", message);
			fc.addMessage(null, msg);
		}
	}

	/**
	 * Queues a successful action-upload message including the uploaded file's name (escaped) and size.
	 *
	 * @param file uploaded file metadata; must not be {@code null}
	 * @param fc active Faces context used for messages; must not be {@code null}
	 */
	private static void addActionUploadSuccess(@Nonnull UploadedFile file, @Nonnull FacesContext fc) {
		long size = file.getSize();
		StringBuilder message = new StringBuilder(128);
		// The file name is the user's: escaped, as the page's growl (and the view's, which the message is carried to)
		// shows the message's markup
		message.append(OWASP.escapeHtml(file.getFileName())).append(" is uploaded. File Size is ");

		DecimalFormat format = CORE.getDecimalFormat("###,##0.00");
		if (size > 1048576) {
			message.append(format.format(size / 1048576.0)).append(" MB");
		}
		else {
			message.append(format.format(size / 1024.0)).append(" KB");
		}

		FacesMessage msg = new FacesMessage("Successful", message.toString());
		fc.addMessage(null, msg);
	}

	/**
	 * Builds the browser callback script that updates content controls after a successful upload.
	 *
	 * @param bean bean that owns the content field; must not be {@code null}
	 * @param content stored attachment metadata; must not be {@code null}
	 * @param contentId stored content identifier; must not be {@code null}
	 * @param sanitisedContentBinding client-side binding name to update; must not be {@code null}
	 * @return JavaScript callback text for SmartClient or PrimeFaces callers; never {@code null}
	 */
	@Nonnull String createUploadSuccessScript(@Nonnull Bean bean,
												@Nonnull AttachmentContent content,
												@Nonnull String contentId,
												@Nonnull String sanitisedContentBinding) {
		StringBuilder js = new StringBuilder(256);
		String mediaKind = ContentMediaClassifier.classify(content.getContentType(), content.getFileName()).name();
		js.append("var skyveUploadWindow=SKYVE.Util.findSkyveWindow();");
		js.append("if(skyveUploadWindow){");
		// if the owning frame has isc defined then we are using smart client, set the value in the values manager
		js.append("if(skyveUploadWindow.isc){");
		js.append("if(skyveUploadWindow.isc.BizUtil&&skyveUploadWindow.isc.BizUtil.afterContentUpload){");
		appendSmartClientUploadCallback(js, bean, content, contentId, sanitisedContentBinding, mediaKind);
		js.append("}else{");
		if (companionBinding != null) {
			js.append("skyveUploadWindow.isc.WindowStack.getOpener()._vm.setValue('");
			js.append(OWASP.escapeJsStringWithHtmlFormatting(companionBinding, false, false));
			js.append("','").append(mediaKind).append("');");
		}
		js.append("skyveUploadWindow.isc.WindowStack.getOpener()._vm.setValue('").append(sanitisedContentBinding);
		js.append("','").append(contentId).append("');");
		js.append("skyveUploadWindow.isc.WindowStack.popoff(false)");
		js.append('}');
		// otherwise we are using prime faces, set the hidden input element that ends with "_<binding>"
		js.append("}else if(skyveUploadWindow.SKYVE){if(skyveUploadWindow.SKYVE.PF){skyveUploadWindow.SKYVE.PF.afterContentUpload('").append(sanitisedContentBinding);
		js.append("','").append(contentId).append("','");
		js.append(bean.getBizModule()).append('.').append(bean.getBizDocument()).append("','");
		js.append(OWASP.escapeJsStringWithHtmlFormatting(content.getFileName(), false, false)).append("','");
		js.append(mediaKind).append('\'');
		if (companionBinding != null) {
			js.append(",'").append(OWASP.escapeJsStringWithHtmlFormatting(companionBinding, false, false)).append('\'');
		}
		js.append(")}}}");
		return js.toString();
	}

	private void appendSmartClientUploadCallback(@Nonnull StringBuilder js,
													@Nonnull Bean bean,
													@Nonnull AttachmentContent content,
													@Nonnull String contentId,
													@Nonnull String sanitisedContentBinding,
													@Nonnull String mediaKind) {
		js.append("skyveUploadWindow.isc.BizUtil.afterContentUpload('").append(sanitisedContentBinding);
		js.append("','").append(contentId).append("','");
		js.append(bean.getBizModule()).append('.').append(bean.getBizDocument()).append("','");
		js.append(OWASP.escapeJsStringWithHtmlFormatting(content.getFileName(), false, false)).append("','");
		js.append(mediaKind).append('\'');
		if (companionBinding != null) {
			js.append(",'").append(OWASP.escapeJsStringWithHtmlFormatting(companionBinding, false, false)).append('\'');
		}
		js.append(");");
	}

	/**
	 * Applies filename whitelist and maximum-size limits for the selected upload
	 * category.
	 *
	 * <p>Side effects: mutates the request-scoped upload validation limits used by
	 * {@link #validFile(UploadedFile, FacesContext)}.
	 *
	 * @param category selected upload category; must not be {@code null}
	 */
	private void applyUploadLimits(@Nonnull UploadCategory category) {
		if (UploadCategory.image.equals(category)) {
			setUploadLimits(UtilImpl.UPLOADS_IMAGE_WHITELIST_REGEX, UtilImpl.UPLOADS_IMAGE_MAXIMUM_SIZE_IN_MB);
		}
		else if (UploadCategory.video.equals(category)) {
			setUploadLimits(UtilImpl.UPLOADS_VIDEO_WHITELIST_REGEX, UtilImpl.UPLOADS_VIDEO_MAXIMUM_SIZE_IN_MB);
		}
		else if (UploadCategory.file.equals(category)) {
			setUploadLimits(UtilImpl.UPLOADS_FILE_WHITELIST_REGEX, UtilImpl.UPLOADS_FILE_MAXIMUM_SIZE_IN_MB);
		}
		else {
			setUploadLimits(UtilImpl.UPLOADS_CONTENT_WHITELIST_REGEX, UtilImpl.UPLOADS_CONTENT_MAXIMUM_SIZE_IN_MB);
		}
	}

	/**
	 * Returns the route affordance currently represented by the file upload control.
	 *
	 * @return selected upload affordance, or {@link UploadAffordance#generic} before post construction
	 */
	private @Nonnull UploadAffordance getActiveUploadAffordance() {
		return (activeUploadAffordance == null) ? UploadAffordance.generic : activeUploadAffordance;
	}

	/**
	 * Indicates whether an upload affordance is available for the current route.
	 *
	 * @param affordance upload affordance to test
	 * @return {@code true} after post construction when the affordance should be rendered
	 */
	private boolean isAffordanceAllowed(@Nonnull UploadAffordance affordance) {
		return (uploadState != null) && uploadState.isAffordanceAllowed(affordance);
	}

	/**
	 * Returns the upload affordance that determines the initial validation bucket for
	 * a route.
	 *
	 * <p>For capture-only routes, the selected capture affordance controls the
	 * upload category even when no generic chooser is allowed. For normal and
	 * {@code capture="all"} routes, the generic affordance is the initial bucket;
	 * later capture-specific controls choose their own bucket.
	 *
	 * @param state validated unified upload route state; must not be {@code null}
	 * @return primary upload affordance; never {@code null}
	 */
	private static @Nonnull UploadAffordance primaryUploadAffordance(@Nonnull UnifiedUploadState state) {
		ContentCapture resolvedCapture = state.getCapture();
		if (ContentCapture.camera.equals(resolvedCapture)) {
			return UploadAffordance.camera;
		}
		if (ContentCapture.video.equals(resolvedCapture)) {
			return UploadAffordance.video;
		}
		return UploadAffordance.generic;
	}

	/**
	 * Resolves the upload affordance selected by the user for this request.
	 *
	 * <p>Precondition: {@code uploadAffordanceValue}, when supplied, must be one of
	 * {@link UploadAffordance}. The parsed value must also be allowed by
	 * {@code state}; otherwise the route is rejected before upload processing.
	 *
	 * @param state validated route state
	 * @param uploadAffordanceValue optional posted affordance value
	 * @return selected affordance
	 * @throws IllegalArgumentException when the posted affordance is invalid or not allowed by {@code state}
	 */
	private static @Nonnull UploadAffordance resolveActiveUploadAffordance(@Nonnull UnifiedUploadState state,
																			@Nullable String uploadAffordanceValue) {
		UploadAffordance result = primaryUploadAffordance(state);
		if (uploadAffordanceValue != null) {
			try {
				result = UploadAffordance.valueOf(uploadAffordanceValue);
			}
			catch (IllegalArgumentException e) {
				throw new IllegalArgumentException("Invalid upload affordance value: " + uploadAffordanceValue, e);
			}
		}
		if (! state.isAffordanceAllowed(result)) {
			throw new IllegalArgumentException("Upload affordance " + result + " is not allowed for " +
												state.getDisplay() + " / " + state.getCapture() + ".");
		}
		return result;
	}
}
