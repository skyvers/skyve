package org.skyve.impl.web;

import java.net.URLEncoder;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Map.Entry;

import org.skyve.CORE;
import org.skyve.impl.cache.StateUtil;
import org.skyve.impl.metadata.repository.router.Router;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.query.MetaDataQueryDefinition;
import org.skyve.metadata.router.UxUiSelector;
import org.skyve.metadata.user.User;
import org.skyve.metadata.user.UserAccess;
import org.skyve.metadata.view.TextOutput.Sanitisation;
import org.skyve.util.OWASP;
import org.skyve.util.Util;
import org.skyve.util.logging.SkyveLoggerFactory;
import org.skyve.web.WebAction;
import org.slf4j.Logger;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.servlet.DispatcherType;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpSession;

/**
 * What the refusal page, {@code pages/refused.jsp}, shows for a request that was refused: the UX/UIs in which the user
 * could open the record or list it was for, if any, and the parameters to open it with.
 *
 * <p>Nothing that the request says is trusted. What it was for is made again from its module, document, query and id
 * parameters, which must name metadata of the user's customer, and the user's access to it is evaluated here. A UX/UI is
 * offered only if the application's selector can switch to it ({@link UxUiSelector#switchable}), it is not the one in
 * use, the user has the access there, and the user may switch modes. So the page names a UX/UI only where the user has
 * the access, and says nothing else of what there is or who may open it.
 *
 * <p>Not thread-safe: made for one request and confined to its thread.
 */
public final class AccessRefusal {
	private static final Logger LOGGER = SkyveLoggerFactory.getLogger(AccessRefusal.class);

	/**
	 * The parameter that names the UX/UI to switch to.
	 */
	public static final String UXUI_PARAMETER = "uxui";

	/**
	 * The parameter that holds the session's CSRF token.
	 */
	public static final String CSRF_TOKEN_PARAMETER = "csrfToken";

	/**
	 * The parameters that open what was refused, by name, in the order of the URL; empty if it names no record or list.
	 */
	private final Map<String, String> parameters = new LinkedHashMap<>();

	/**
	 * The names of the UX/UIs to offer.
	 */
	private final List<String> uxuis;

	/**
	 * Works out what a request was for and the UX/UIs its user could open it in.
	 *
	 * @param request	the refused request, or a request of the refusal page
	 * @param user	the request's user, or {@code null} if there is none
	 */
	public AccessRefusal(@Nonnull HttpServletRequest request, @Nullable User user) {
		uxuis = (user == null) ? Collections.emptyList() : determineUxUis(request, user);
	}

	/**
	 * Returns the UX/UIs the user can switch to and open what was refused.
	 *
	 * @return the UX/UI names in the order to offer them, empty when there is nothing to offer; not to be modified
	 */
	public @Nonnull List<String> getUxUis() {
		return uxuis;
	}

	/**
	 * Returns the parameters that open what was refused, for the refusal page to send back with a switch.
	 *
	 * @return the parameter values by name, not escaped; not to be modified
	 */
	public @Nonnull Map<String, String> getParameters() {
		return parameters;
	}

	/**
	 * Switches the session to the UX/UI that a post of the refusal page names, if it sends the session's CSRF token and
	 * names one of {@link #getUxUis()}. Does nothing for any other request, including one forwarded to the page.
	 *
	 * <p>Side effects: sets the session's UX/UI preference, as "Switch mode" does, and logs a post that is refused.
	 *
	 * @param request	the request of the refusal page
	 * @return	the URL, within this application, that opens what was refused, or {@code null} if nothing was switched
	 */
	public @Nullable String switchUxUi(@Nonnull HttpServletRequest request) {
		if ((! "POST".equals(request.getMethod())) || (request.getDispatcherType() != DispatcherType.REQUEST)) {
			return null;
		}
		HttpSession session = request.getSession(false);
		if ((session == null) || (! StateUtil.checkSessionToken(session, request.getParameter(CSRF_TOKEN_PARAMETER)))) {
			LOGGER.warn("Switch of UX/UI refused: CSRF token missing or invalid");
			return null;
		}
		String uxui = request.getParameter(UXUI_PARAMETER);
		if ((uxui == null) || (! uxuis.contains(uxui))) {
			LOGGER.warn("Switch of UX/UI refused: not one the user can open this in");
			return null;
		}
		session.setAttribute(AbstractWebContext.UXUI_SESSION_ATTRIBUTE_NAME, uxui);

		StringBuilder result = new StringBuilder(128);
		result.append(Util.getBaseUrl());
		char separator = '?';
		for (Entry<String, String> parameter : parameters.entrySet()) {
			result.append(separator).append(parameter.getKey()).append('=');
			result.append(URLEncoder.encode(parameter.getValue(), StandardCharsets.UTF_8));
			separator = '&';
		}
		return result.toString();
	}

	/**
	 * Determines the UX/UIs to offer.
	 *
	 * @param request	the request
	 * @param user	the request's user
	 * @return	the UX/UI names in the selector's order
	 */
	private @Nonnull List<String> determineUxUis(@Nonnull HttpServletRequest request, @Nonnull User user) {
		if ((request.getUserPrincipal() == null) || (! user.canSwitchMode())) {
			return Collections.emptyList();
		}
		Router router = CORE.getRepository().getRouter();
		if (router == null) {
			return Collections.emptyList();
		}
		RequestUxUiSelection selection = UserAgent.getSelection(request);
		if (selection.isEmulated()) { // a device preview takes no notice of the preference
			return Collections.emptyList();
		}
		UserAccess access = determineAccess(request, user);
		if (access == null) {
			return Collections.emptyList();
		}

		List<String> result = new ArrayList<>();
		String uxuiInUse = selection.getUxUi().getName();
		UxUiSelector selector = (UxUiSelector) router.getUxuiSelector();
		for (String uxui : selector.switchable(selection.getUserAgentType(), request)) {
			if ((! uxui.equals(uxuiInUse)) && user.canAccess(access, uxui)) {
				result.add(uxui);
			}
		}
		return result;
	}

	/**
	 * Determines the access to the record or list that the request's parameters name, and keeps those parameters
	 * (module, document, query and id; a record's other parameters, such as a binding or a new record's values, are not
	 * kept).
	 *
	 * @param request	the request
	 * @param user	the request's user
	 * @return	the access, or {@code null} if the parameters name no record or list, or one of a document that the user
	 * 			has no permission on (a model's list is not asked for its document)
	 */
	private @Nullable UserAccess determineAccess(@Nonnull HttpServletRequest request, @Nonnull User user) {
		String moduleName = parameter(request, "m");
		String documentName = parameter(request, "d");
		String queryName = parameter(request, "q");
		String action = parameter(request, "a");
		if (action == null) { // as HarnessView defaults it
			action = ((queryName == null) ? WebAction.e : WebAction.l).toString();
		}
		if (moduleName == null) {
			return null;
		}

		UserAccess result = null;
		try {
			Customer customer = user.getCustomer();
			Module module = customer.getModule(moduleName);
			if (WebAction.e.toString().equals(action) && (documentName != null)) {
				Document document = module.getDocument(customer, documentName); // throws if there is none
				if (! user.canAccessDocument(document)) { // the page refuses it in every UX/UI
					return null;
				}
				result = UserAccess.singular(moduleName, documentName);
				keep(action, moduleName, documentName, null, parameter(request, "i"));
			}
			else if (WebAction.l.toString().equals(action) && (queryName != null)) {
				if (documentName != null) {
					// throws if there is none; a name that is no model of it is in no user's accesses, and is not loaded to see
					module.getDocument(customer, documentName);
				}
				else if (! user.canReadDocument(drivingDocument(customer, module, queryName))) {
					return null; // the fetch refuses it in every UX/UI
				}
				result = WebUtil.listAccess(module, documentName, queryName);
				keep(action, moduleName, documentName, queryName, null);
			}
		}
		catch (@SuppressWarnings("unused") MetaDataException e) {
			// The parameters name no metadata, so no record or list
		}
		return result;
	}

	/**
	 * Returns the document that a query, or a document's default query, lists.
	 *
	 * @throws MetaDataException	if there is no such query or document
	 */
	private static @Nonnull Document drivingDocument(@Nonnull Customer customer, @Nonnull Module module, @Nonnull String queryName) {
		MetaDataQueryDefinition query = module.getMetaDataQuery(queryName);
		return (query == null) ?
				module.getDocument(customer, queryName) :
				query.getDocumentModule(customer).getDocument(customer, query.getDocumentName());
	}

	/**
	 * Keeps the parameters that have a value, to open what was refused with.
	 *
	 * <p>Side effects: adds to {@link #parameters}.
	 */
	private void keep(@Nonnull String action,
						@Nonnull String moduleName,
						@Nullable String documentName,
						@Nullable String queryName,
						@Nullable String bizId) {
		parameters.put("a", action);
		parameters.put("m", moduleName);
		if (documentName != null) {
			parameters.put("d", documentName);
		}
		if (queryName != null) {
			parameters.put("q", queryName);
		}
		if (bizId != null) {
			parameters.put("i", bizId);
		}
	}

	/**
	 * Returns the sanitised value of a request parameter.
	 */
	private static @Nullable String parameter(@Nonnull HttpServletRequest request, @Nonnull String name) {
		return OWASP.sanitise(Sanitisation.text, Util.processStringValue(request.getParameter(name)));
	}
}
