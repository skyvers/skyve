package org.skyve.impl.web.faces.views;

import java.io.File;
import java.util.Locale;
import java.util.Set;

import org.skyve.CORE;
import org.skyve.domain.messages.DomainException;
import org.skyve.domain.messages.SecurityException;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.AbstractWebContext;
import org.skyve.impl.web.WebUtil;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.user.User;
import org.skyve.metadata.view.TextOutput.Sanitisation;
import org.skyve.metadata.view.View.ViewType;
import org.skyve.report.ReportFormat;
import org.skyve.util.OWASP;
import org.skyve.util.Util;
import org.skyve.web.WebAction;
import org.skyve.web.WebContext;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.faces.FacesException;
import jakarta.faces.context.ExternalContext;
import jakarta.faces.context.FacesContext;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpSession;

/**
 * Extension point that establishes state for the running Skyve app Faces Views.
 * Note that no methods should be final in here as a bean could be injected and a proxy needs to be made.
 */
@SuppressWarnings("java:S1192") // Repeated literals are deliberate harness view script fragments.
public abstract class HarnessView extends LocalisableView {
	private static final long serialVersionUID = 2805839690076647L;

	/**
	 * The cockpit's i18n keys: the keys of skyve-vue's {@code src/cockpit/strings.js}, which the panel reads from the
	 * strings it is mounted with (see {@link #getCockpitMount()}). {@code CockpitStringsTest} keeps the two lists and
	 * the bundles the same.
	 */
	private static final String[] COCKPIT_STRING_KEYS = {
		"cockpit.title", "cockpit.close", "cockpit.button", "cockpit.button.unread", "cockpit.resize", "cockpit.tabs",
		"cockpit.tab.assistant", "cockpit.tab.messages", "cockpit.tab.inbox", "cockpit.tab.activity", "cockpit.tab.unread",
		"cockpit.tab.attention", "cockpit.coming", "cockpit.loading", "cockpit.error.network", "cockpit.error.server",
		"cockpit.error.unexpected", "cockpit.error.dismiss", "cockpit.separator", "cockpit.record", "cockpit.link.elsewhere",
		"cockpit.link.nowhere", "cockpit.notifications", "cockpit.notifications.none", "cockpit.notifications.more",
		"cockpit.notifications.markAllRead",
		"cockpit.notifications.markRead", "cockpit.notifications.unread", "cockpit.reminders", "cockpit.reminders.new",
		"cockpit.reminders.edit", "cockpit.reminders.delete", "cockpit.reminders.due", "cockpit.reminders.overdue",
		"cockpit.reminders.when", "cockpit.reminders.text", "cockpit.reminders.save", "cockpit.reminders.cancel",
		"cockpit.reminders.required", "cockpit.reminders.savedUnlisted", "cockpit.remindAgain", "cockpit.remindAgain.hour",
		"cockpit.remindAgain.tomorrow", "cockpit.remindAgain.nextWeek", "cockpit.remindAgain.choose",
		"cockpit.remindAgain.when", "cockpit.remindAgain.required", "cockpit.remindAgain.past",
		"cockpit.messages.threads", "cockpit.messages.search", "cockpit.messages.new", "cockpit.messages.new.direct",
		"cockpit.messages.new.channel", "cockpit.messages.new.person", "cockpit.messages.new.name",
		"cockpit.messages.new.nameRequired", "cockpit.messages.new.members", "cockpit.messages.new.create",
		"cockpit.messages.cancel", "cockpit.messages.people.none", "cockpit.messages.people.remove",
		"cockpit.messages.reason.notMember", "cockpit.messages.reason.cannotRead", "cockpit.messages.thisRecord",
		"cockpit.messages.startDiscussion", "cockpit.messages.none", "cockpit.messages.noMatch",
		"cockpit.messages.more", "cockpit.messages.kind.direct", "cockpit.messages.kind.channel",
		"cockpit.messages.kind.record", "cockpit.messages.deletedRecord", "cockpit.messages.muted",
		"cockpit.messages.digest", "cockpit.messages.back", "cockpit.messages.memberCount", "cockpit.messages.menu",
		"cockpit.messages.mute", "cockpit.messages.notifyAll", "cockpit.messages.follow", "cockpit.messages.members",
		"cockpit.messages.leave", "cockpit.messages.recordDeleted", "cockpit.messages.owner",
		"cockpit.messages.members.handOver", "cockpit.messages.members.add", "cockpit.messages.members.done",
		"cockpit.messages.empty", "cockpit.messages.newLine", "cockpit.messages.deleted", "cockpit.messages.edited",
		"cockpit.messages.edit", "cockpit.messages.delete", "cockpit.messages.save",
		"cockpit.messages.dropped.notMember", "cockpit.messages.dropped.cannotRead", "cockpit.messages.dropped.direct",
		"cockpit.messages.dropped.limit", "cockpit.messages.dropped.ineligible", "cockpit.messages.composer",
		"cockpit.messages.send", "cockpit.messages.mentions", "cockpit.messages.thisMention",
		"cockpit.messages.thisUnsaved", "cockpit.messages.left", "cockpit.messages.over", "cockpit.messages.cannotMention",
		"cockpit.messages.someone", "cockpit.inbox.none", "cockpit.inbox.group", "cockpit.inbox.count",
		"cockpit.inbox.failed", "cockpit.inbox.retry", "cockpit.inbox.more", "cockpit.inbox.due", "cockpit.inbox.overdue",
		"cockpit.inbox.truncated"
	};

	private String logoRelativeFileNameUrl;

	/**
	 * The last answer to {@link #isCanUseCockpit()}'s public-user question: one immutable value in one volatile
	 * field, so a request thread reads a user with that user's answer. Remembered for the view's life so that the
	 * render after a save that renamed a user, which comes before that save commits, does not ask the repository
	 * again: asked then, the repository would load and keep the old name.
	 */
	@SuppressWarnings("java:S3077") // an immutable record replaced whole, so volatile publishes it safely
	private transient volatile PublicUserAnswer publicUserAnswer;

	/**
	 * Whether a user is the customer's public user.
	 *
	 * @param user the user asked about
	 * @param publicUser {@code true} for the public user
	 */
	private record PublicUserAnswer(@Nonnull User user, boolean publicUser) {
	}

	/**
	 * Returns the logo resource URL relative to the web context.
	 *
	 * @return logo resource URL, or {@code null}
	 */
	public @Nullable String getLogoRelativeFileNameUrl() {
		return logoRelativeFileNameUrl;
	}

	private String logoDarkRelativeFileNameUrl;

	/**
	 * Returns the dark mode logo resource URL relative to the web context.
	 * A dark variant is detected by convention - a customer resource named
	 * &lt;logoName&gt;-dark.&lt;extension&gt; alongside the configured logo.
	 *
	 * @return dark logo resource URL, or {@code null} when no dark variant exists
	 */
	public @Nullable String getLogoDarkRelativeFileNameUrl() {
		return logoDarkRelativeFileNameUrl;
	}

	private String cssRelativeFileNameUrl;

	/**
	 * Returns the CSS resource URL relative to the web context.
	 *
	 * @return CSS resource URL, or {@code null}
	 */
	public @Nullable String getCssRelativeFileNameUrl() {
		return cssRelativeFileNameUrl;
	}

	private String bizModuleParameter;

	/**
	 * Returns the selected module parameter.
	 *
	 * @return module parameter, or {@code null}
	 */
	public @Nullable String getBizModuleParameter() {
		return bizModuleParameter;
	}

	/**
	 * Sets the module parameter used to initialise the harness context.
	 *
	 * @param bizModuleParameter the module name parameter
	 */
	public void setBizModuleParameter(@Nullable String bizModuleParameter) {
		this.bizModuleParameter = OWASP.sanitise(Sanitisation.text, Util.processStringValue(bizModuleParameter));
	}

	private String bizDocumentParameter;

	/**
	 * Returns the selected document parameter.
	 *
	 * @return document parameter, or {@code null}
	 */
	public @Nullable String getBizDocumentParameter() {
		return bizDocumentParameter;
	}

	/**
	 * Sets the document parameter used to initialise the harness context.
	 *
	 * @param bizDocumentParameter the document name parameter
	 */
	public void setBizDocumentParameter(@Nullable String bizDocumentParameter) {
		this.bizDocumentParameter = OWASP.sanitise(Sanitisation.text, Util.processStringValue(bizDocumentParameter));
	}

	private String queryNameParameter;

	/**
	 * Returns the selected query or model parameter.
	 *
	 * @return query or model parameter, or {@code null}
	 */
	public @Nullable String getQueryNameParameter() {
		return queryNameParameter;
	}

	/**
	 * Sets the query/model parameter used to initialise list views.
	 *
	 * @param queryNameParameter the query or model name parameter
	 */
	public void setQueryNameParameter(@Nullable String queryNameParameter) {
		this.queryNameParameter = OWASP.sanitise(Sanitisation.text, Util.processStringValue(queryNameParameter));
	}

	private String bizIdParameter;

	/**
	 * Returns the selected business ID parameter.
	 *
	 * @return business ID parameter, or {@code null}
	 */
	public @Nullable String getBizIdParameter() {
		return bizIdParameter;
	}

	/**
	 * Sets the business ID parameter used to target an existing record.
	 *
	 * @param bizIdParameter the target business ID
	 */
	public void setBizIdParameter(@Nullable String bizIdParameter) {
		this.bizIdParameter = OWASP.sanitise(Sanitisation.text, Util.processStringValue(bizIdParameter));
	}

	private WebAction webActionParameter;

	/**
	 * Returns the selected web action.
	 *
	 * @return selected web action, or {@code null}
	 */
	public @Nullable WebAction getWebActionParameter() {
		return webActionParameter;
	}

	/**
	 * Sets the requested web action mode (for example edit or list).
	 *
	 * @param webActionParameter the requested web action
	 */
	public void setWebActionParameter(@Nullable WebAction webActionParameter) {
		this.webActionParameter = webActionParameter;
	}

	private ViewType viewType;

	/**
	 * Returns the resolved home view type for initial navigation.
	 *
	 * @return resolved home view type, or {@code null}
	 */
	public @Nullable ViewType getViewType() {
		return viewType;
	}

	/**
	 * Returns an HTML comment describing the current Skyve framework version.
	 *
	 * @return HTML version comment
	 */
	@SuppressWarnings("static-method")
	public @Nonnull String getSkyveVersionComment() {
		StringBuilder result = new StringBuilder(64);
		result.append("<!-- SKYVE FRAMEWORK version is ").append(UtilImpl.SKYVE_VERSION).append(" -->");
		return result.toString();
	}

	private String apiScript;

	/**
	 * Returns the generated bootstrap API script fragment.
	 *
	 * @return API bootstrap script, or {@code null}
	 */
	public @Nullable String getApiScript() {
		return apiScript;
	}

	/**
	 * Returns the computed base URL for the current request context.
	 *
	 * @return base URL
	 */
	@SuppressWarnings("static-method")
	public @Nonnull String getBaseHref() {
		return Util.getBaseUrl();
	}

	/**
	 * Returns the configured map provider type.
	 *
	 * @return map provider type name
	 */
	@SuppressWarnings("static-method")
	public @Nonnull String getMapType() {
		return UtilImpl.MAP_TYPE.toString();
	}

	private String userContactInitials;

	/**
	 * Returns the escaped initials for the current user contact avatar.
	 *
	 * @return user contact initials, or {@code null}
	 */
	public @Nullable String getUserContactInitials() {
		return userContactInitials;
	}

	private String userContactImageUrl;

	/**
	 * Returns the contact avatar image URL for the current user.
	 *
	 * @return contact avatar image URL, or {@code null}
	 */
	public @Nullable String getUserContactImageUrl() {
		return userContactImageUrl;
	}

	private String userContactName;

	/**
	 * Returns the escaped display name for the current user contact.
	 *
	 * @return user contact display name, or {@code null}
	 */
	public @Nullable String getUserContactName() {
		return userContactName;
	}

	private String userName;

	/**
	 * Returns the escaped user principal name.
	 *
	 * @return escaped user principal name, or {@code null}
	 */
	public @Nullable String getUserName() {
		return userName;
	}

	/**
	 * Initialises harness state for the current request and user context.
	 */
	@Override
	@SuppressWarnings({"null", "unused", "java:S6541", "java:S3776"}) // OK to check user for null defensively and complexity OK
	public void initialise() {
		super.initialise();

		User user = CORE.getUser();
		if (user == null) {
			return;
		}
		
		userContactImageUrl = user.getContactImageUrl(64, 64);
		userContactInitials = OWASP.escapeHtml(user.getContactAvatarInitials());
		userContactName = OWASP.escapeHtml(user.getContactName());
		userName = OWASP.escapeHtml(user.getName());

		Customer customer = user.getCustomer();

		StringBuilder sb = new StringBuilder(64);
		String logoRelativeFileName = customer.getUiResources().getLogoRelativeFileName();
		logoRelativeFileNameUrl = "resources?_n=" + logoRelativeFileName;

		// Detect an optional dark mode logo variant - <logoName>-dark.<extension> - in the customer resources
		int logoDotIndex = logoRelativeFileName.lastIndexOf('.');
		if (logoDotIndex > 0) {
			String darkLogoRelativeFileName = logoRelativeFileName.substring(0, logoDotIndex) +
												"-dark" +
												logoRelativeFileName.substring(logoDotIndex);
			File darkLogoFile = CORE.getRepository().findResourceFile(darkLogoRelativeFileName, customer.getName(), null);
			if ((darkLogoFile != null) && darkLogoFile.exists()) {
				logoDarkRelativeFileNameUrl = "resources?_n=" + darkLogoRelativeFileName;
			}
		}

		if (bizModuleParameter == null) {
			Set<String> moduleNames = user.getAccessibleModuleNames();
			if (moduleNames.isEmpty()) {
				throw new SecurityException("any module", customer.getName() + '/' + user.getName());
			}
			Module homeModule = null;
			bizModuleParameter = user.getHomeModuleName();
			if ((bizModuleParameter != null) && moduleNames.contains(bizModuleParameter)) {
				homeModule = customer.getModule(bizModuleParameter);
			}
			if (homeModule == null) {
				homeModule = customer.getHomeModule();
				bizModuleParameter = homeModule.getName();
				if (! moduleNames.contains(bizModuleParameter)) {
					homeModule = null;
				}
			}
			if (homeModule == null) {
				bizModuleParameter = moduleNames.iterator().next();
				homeModule = customer.getModule(bizModuleParameter);
			}
			bizDocumentParameter = homeModule.getHomeDocumentName();

			viewType = homeModule.getHomeRef();

			if (ViewType.edit.equals(viewType)) {
				webActionParameter = WebAction.e;

				// Set to document owning module in case the home document is imported in the home module
				Document homeDocument = homeModule.getDocument(customer, bizDocumentParameter);
				bizModuleParameter = homeDocument.getOwningModuleName();
			}
			else {
				if (queryNameParameter == null) {
					queryNameParameter = bizDocumentParameter;
				}
				bizDocumentParameter = null;
				webActionParameter = WebAction.l;
			}
		}
		else {
			if (webActionParameter == null) {
				webActionParameter = (queryNameParameter != null) ? WebAction.l : WebAction.e;
			}
		}

		// Protected bizModule, bizDocument, query from URL tampering
		try {
			if (bizModuleParameter != null) {
				Module m = customer.getModule(bizModuleParameter);
				Document d = null;
				if (bizDocumentParameter != null) {
					d = m.getDocument(customer, bizDocumentParameter);
				}
				if ((queryNameParameter != null) &&
						(! queryNameParameter.equals(bizDocumentParameter)) &&
						(m.getMetaDataQuery(queryNameParameter) == null)) {
					if (d == null) {
						if (m.getDocument(customer, queryNameParameter) == null) {
							throw new MetaDataException("Query name " + queryNameParameter + " does not exist for module " + bizModuleParameter);
						}
					}
					else {
						if (d.getListModel(customer, queryNameParameter, false) == null) {
							throw new MetaDataException("Model name " + queryNameParameter + " does not exist for module " + bizModuleParameter);
						}
					}
				}
			}
		}
		catch (Exception e) {
			throw new FacesException("Malformed URL", e);
		}

		String cssRelativeFileName = customer.getHtmlResources().getCssRelativeFileName();
		if (cssRelativeFileName != null) {
			sb.setLength(0);
			sb.append("resources?_n=").append(cssRelativeFileName);
			cssRelativeFileNameUrl = sb.toString();
		}
		else {
			sb.setLength(0);
			sb.append("skyve/css/basic-min.css?v=").append(UtilImpl.WEB_RESOURCE_FILE_VERSION);
			cssRelativeFileNameUrl = sb.toString();
		}

		sb.setLength(0);
		sb.append("var u=SKYVE.Util;u.setTouchCookie();u.customer='").append(customer.getName()).append("';");
		sb.append("u.v='").append(UtilImpl.WEB_RESOURCE_FILE_VERSION).append("';");
		sb.append("u.canFlag=").append(user.canFlag()).append(";");
		if (UtilImpl.GOOGLE_MAPS_V3_API_KEY == null) {
			sb.append("u.googleMapsV3ApiKey=null;");
		}
		else {
			sb.append("u.googleMapsV3ApiKey='").append(UtilImpl.GOOGLE_MAPS_V3_API_KEY).append("';");
		}
		sb.append("u.mapLayers=\"").append(UtilImpl.MAP_LAYERS).append("\";");
		if (UtilImpl.MAP_CENTRE != null) {
			sb.append("u.mapCentre='").append(UtilImpl.MAP_CENTRE).append("';");
		}
		if (UtilImpl.MAP_ZOOM != 1) {
			sb.append("u.mapZoom=").append(UtilImpl.MAP_ZOOM).append(';');
		}
		sb.append("u.ckEditorConfigFileUrl='").append(UtilImpl.CKEDITOR_CONFIG_FILE_URL).append("';");
		sb.append("u.thumbnailMaximumDimension=").append(UtilImpl.THUMBNAIL_MAXIMUM_DIMENSION).append(';');

		// Set report formats for export from Customisations
		sb.append("u.allowedReportFormats=[");
		for (ReportFormat format : CORE.getCustomisations().listGridExportFormats()) {
			sb.append('\'').append(format.name()).append("',");
		}
		sb.setLength(sb.length() - 1); // remove last comma
		sb.append("];");

		apiScript = sb.toString();
	}

	/**
	 * Returns the current session user, if present.
	 *
	 * @return current session user, or {@code null}
	 */
	@SuppressWarnings("static-method")
	public @Nullable User getUser() {
		ExternalContext ec = FacesContext.getCurrentInstance().getExternalContext();
		return (User) ec.getSessionMap().get(WebContext.USER_SESSION_ATTRIBUTE_NAME);
	}

	/**
	 * Asserts the supplied customer/user identity into the current web session.
	 *
	 * @param customerName the customer name
	 * @param userName the user name
	 */
	@SuppressWarnings("static-method")
	public void setUser(@Nonnull String customerName, @Nonnull String userName) {
		UserImpl user = null;
		ProvidedRepository repository = ProvidedRepositoryFactory.getNullSafe();
		ExternalContext ec = FacesContext.getCurrentInstance().getExternalContext();
		String userPrincipal = null;
		if (ec.getUserPrincipal() == null) { // not logged in
			userPrincipal = new StringBuilder(64).append(customerName).append('/').append(userName).toString();
		}
		else {
			userPrincipal = ec.getUserPrincipal().toString();
		}
		user = repository.retrieveUser(userPrincipal);
		HttpServletRequest request = (HttpServletRequest) ec.getRequest();
		HttpSession session = request.getSession(true);
		if (user != null) {
			WebUtil.setSessionId(user, request);
			session.setAttribute(WebContext.USER_SESSION_ATTRIBUTE_NAME, user);
			WebUtil.addSessionAndAuditConcurrentSessionWarning(user, request, session);

			AbstractPersistence persistence = AbstractPersistence.get();
			persistence.setUser(user);
		}
	}

	/**
	 * Returns whether the current user can perform text search operations.
	 *
	 * @return {@code true} when text search is available
	 */
	public boolean isCanTextSearch() {
		User u = getUser();
		return ((u != null) && (u.canTextSearch()));
	}

	/**
	 * Returns whether the current user can switch UX/UI mode.
	 *
	 * @return {@code true} when mode switching is available
	 */
	public boolean isCanSwitchMode() {
		User u = getUser();
		return ((u != null) && (u.canSwitchMode()));
	}

	/**
	 * Returns whether the current user can use the cockpit, for the PrimeFaces templates
	 * and SmartClient's home page.
	 *
	 * <p>Only a request with a principal gets the cockpit. A public page ({@code PublicFacesView}, the
	 * unsecured {@code home.jsp} route) has no principal, so the customer's public user gets no cockpit
	 * there even when it holds a cockpit role; every secured Faces page has one. Someone who signs in
	 * with the public user's own credentials gets none either, as {@code /cockpit} refuses the public user
	 * ({@link ProvidedRepositoryFactory#isPublicUser(User, ProvidedRepository)}, the same check).
	 *
	 * <p>When the public user cannot be found out, the answer is {@code false} and a warning is logged: the page shows
	 * no cockpit rather than fail, and {@code /cockpit} checks again on its own. That answer is not remembered.
	 *
	 * <p>Cost: one {@link ProvidedRepository#retrievePublicUserName(String)} per user for this view's life, so the
	 * templates can evaluate this as often as they like.
	 *
	 * @return {@code true} when the cockpit is available
	 */
	public boolean isCanUseCockpit() {
		if (FacesContext.getCurrentInstance().getExternalContext().getUserPrincipal() == null) {
			return false;
		}
		User u = getUser();
		return ((u != null) && u.canUseCockpit() && (! isPublicUserRemembered(u)));
	}

	/**
	 * Tells whether a user is the customer's public user, asking the repository once per user. A lookup that fails
	 * is logged and answers {@code true}, so the cockpit is not shown, and is asked again next time.
	 *
	 * @param u the session user
	 * @return {@code true} for the public user, or when that cannot be found out
	 */
	private boolean isPublicUserRemembered(@Nonnull User u) {
		PublicUserAnswer answer = publicUserAnswer;
		if ((answer == null) || (answer.user() != u)) {
			try {
				answer = new PublicUserAnswer(u, ProvidedRepositoryFactory.isPublicUser(u, ProvidedRepositoryFactory.getNullSafe()));
			}
			catch (DomainException e) {
				LOGGER.warn("The cockpit is not shown to user {} as the public user could not be found out", u.getName(), e);
				return true;
			}
			publicUserAnswer = answer;
		}
		return answer.publicUser();
	}

	/**
	 * Returns what the page passes to {@code SKYVE.cockpit.mount(element, options)} besides the renderer, as a
	 * JavaScript object literal for a script block: {@code {strings: {key: text, ...}, user: {id, name}}}, with the
	 * cockpit's strings in the session user's locale (as {@link Util#nullSafeI18n(String, Locale, String...)} gives
	 * them: in English when the user has no locale or a string has no translation) and the user's id and contact name.
	 * Every value is escaped with {@link OWASP#escapeJsString(String)}.
	 *
	 * <p>Complexity: one bundle lookup per cockpit key; call it once per page, where {@link #isCanUseCockpit()} is true.
	 *
	 * @return the options, or {@code null} when there is no session user
	 */
	public @Nullable String getCockpitMount() {
		User u = getUser();
		if (u == null) {
			return null;
		}
		Locale locale = u.getLocale();
		StringBuilder result = new StringBuilder(4096);
		result.append("{strings:{");
		for (int i = 0; i < COCKPIT_STRING_KEYS.length; i++) {
			String key = COCKPIT_STRING_KEYS[i];
			if (i > 0) {
				result.append(',');
			}
			result.append('\'').append(key).append("':");
			appendJsString(result, Util.nullSafeI18n(key, locale));
		}
		result.append("},user:{id:");
		appendJsString(result, u.getId());
		result.append(",name:");
		appendJsString(result, u.getContactName());
		return result.append("}}").toString();
	}

	/**
	 * Appends a value to a script as a single-quoted JavaScript string, escaped with
	 * {@link OWASP#escapeJsString(String)}, or as {@code null}.
	 *
	 * @param script the script being built
	 * @param value the value, or {@code null}
	 */
	static void appendJsString(@Nonnull StringBuilder script, @Nullable String value) {
		if (value == null) {
			script.append("null");
		}
		else {
			script.append('\'').append(OWASP.escapeJsString(value)).append('\'');
		}
	}

	/**
	 * Sets the UX/UI preference used when the next request is resolved.
	 *
	 * <p>This authorised mode switch changes only the session preference. It does not mutate
	 * the current request selection; callers reload or navigate to start a newly resolved request.
	 *
	 * @param uxui the UX/UI name
	 */
	public void setUxUi(@Nullable String uxui) {
		if (! isCanSwitchMode()) {
			User u = getUser();
			throw new SecurityException("switch modes", (u == null) ? "anonymous" : u.getName());
		}

		ExternalContext ec = FacesContext.getCurrentInstance().getExternalContext();
		if (uxui == null) {
			ec.getSessionMap().remove(AbstractWebContext.UXUI_SESSION_ATTRIBUTE_NAME);
		}
		else {
			ec.getSessionMap().put(AbstractWebContext.UXUI_SESSION_ATTRIBUTE_NAME, uxui);
		}
	}
}
