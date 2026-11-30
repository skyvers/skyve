package org.skyve.impl.web.faces;

import java.io.IOException;
import java.io.PrintWriter;
import java.nio.charset.StandardCharsets;

import org.apache.commons.lang3.exception.ExceptionUtils;
import org.skyve.CORE;
import org.skyve.content.MimeType;
import org.skyve.domain.messages.AccessException;
import org.skyve.domain.messages.ConversationEndedException;
import org.skyve.domain.messages.SessionEndedException;
import org.skyve.impl.cache.StateUtil;
import org.skyve.impl.metadata.repository.router.Router;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.WebErrorUtil;
import org.skyve.util.Util;
import org.skyve.util.logging.Category;
import org.slf4j.Logger;
import org.skyve.util.logging.SkyveLoggerFactory;

import jakarta.annotation.Nonnull;
import jakarta.faces.application.ViewExpiredException;
import jakarta.servlet.Filter;
import jakarta.servlet.FilterChain;
import jakarta.servlet.FilterConfig;
import jakarta.servlet.ServletException;
import jakarta.servlet.ServletRequest;
import jakarta.servlet.ServletResponse;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpServletResponse;

/**
 * Filters inbound or outbound requests before downstream web processing.
 */
public class SkyveFacesFilter implements Filter {

    private static final Logger LOGGER = SkyveLoggerFactory.getLogger(SkyveFacesFilter.class);
    private static final Logger FACES_LOGGER = Category.FACES.logger();

	// This is used when the principal is not (or no longer) logged in.
	// This must be a protected resource so that the login page is displayed
	private String forwardURI;
	// This is used when an error is encountered redirecting or otherwise processing a faces page.
	private String errorURI;
	// This is used when access to a page is refused.
	// It is optional: without it, the error page is used.
	private String refusedURI;
	// This is used when a public unsecured page (see unsecuredURLPrefixes) loses it session.
	private String expiredURI;
	// A list of all unsecured public pages
	private String[] unsecuredURLPrefixes;
	// The value of jakarta.faces.DEFAULT_SUFFIX or ".jsf";
	private String facesSuffix = ".jsf";

	/**
	 * Initialises configured routing and security parameters used by the Faces filter.
	 */
	@Override
	public void init(@SuppressWarnings("null") @Nonnull FilterConfig config) throws ServletException {
		forwardURI = Util.processStringValue(config.getInitParameter("forward"));
		errorURI = Util.processStringValue(config.getInitParameter("error"));
		refusedURI = Util.processStringValue(config.getInitParameter("refused"));
		expiredURI = Util.processStringValue(config.getInitParameter("expired"));
		String urls = Util.processStringValue(config.getInitParameter("unsecured"));
		if (urls != null) {
			unsecuredURLPrefixes = urls.split("\n");
			for (int i = 0, l = unsecuredURLPrefixes.length; i < l; i++) {
				unsecuredURLPrefixes[i] = Util.processStringValue(unsecuredURLPrefixes[i]);
			}
		}

		String facesSuffixParameter = config.getServletContext().getInitParameter("jakarta.faces.DEFAULT_SUFFIX");
		if ((facesSuffixParameter != null) && (! facesSuffixParameter.isEmpty())) {
			facesSuffix = facesSuffixParameter;
		}
	}

	/**
	 * Clears filter configuration state.
	 */
	@Override
	public void destroy() {
		forwardURI = null;
		errorURI = null;
		unsecuredURLPrefixes = null;
	}

	/**
	 * Applies Faces-page authentication/session routing and error handling before delegating the filter chain.
	 *
	 * <p>When the {@code refused} parameter names a page, a request refused by an {@link AccessException} anywhere in the
	 * cause chain is forwarded to it, so that the page has the request's parameters and the address stays the one that
	 * was refused; an AJAX request, which is refused on a page the user could open, is redirected to it.
	 */
	@Override
	@SuppressWarnings({"javasecurity:S5146", "java:S3776"}) // false positive: see below; Complexity OK
	public void doFilter(@SuppressWarnings("null") @Nonnull ServletRequest req,
						@SuppressWarnings("null") @Nonnull ServletResponse resp,
						@SuppressWarnings("null") @Nonnull FilterChain chain)
	throws IOException, ServletException {
		HttpServletRequest request = (HttpServletRequest) req;
		HttpServletResponse response = (HttpServletResponse) resp;

		try {
			String pathToTest = request.getServletPath();

			// If this ain't a faces page then bug out
			if (! pathToTest.endsWith(facesSuffix)) {
				chain.doFilter(req, resp);
				return;
			}
			
			// Test if this URL is unsecured in the web.xml, and bug out if so
			// NB can't use queryString here as there could be AJAX posts etc in faces so
			// not good practice
			if (unsecuredURLPrefixes != null) {
				for (String unsecuredURLPrefix : unsecuredURLPrefixes) {
					if ((unsecuredURLPrefix != null) && pathToTest.startsWith(unsecuredURLPrefix)) {
						chain.doFilter(req, resp);
						return;
					}
				}
			}

			// NB Get the routes each time here in case dev mode is on
			Router router = CORE.getRepository().getRouter();

			// Test if this URL is unsecured in the router, and bug out if so
			if ((router != null) && router.isUnsecured(pathToTest)) {
				chain.doFilter(req, resp);
				return;
			}

			if (request.getUserPrincipal() == null) { // not logged in
				// NB Can't use the referer header (WebUtil.getRefererHeader()) because if we traverse a data grid,
				// the URL does not represent all of the state required to perform a get and redisplay the page.
				// This is because part of the state is temporarily saved in the session.
				// javasecurity:S5146 - false positive: these values are not user controlled.
				String redirect = Util.getSkyveContextUrl() + forwardURI;
				redirect = response.encodeRedirectURL(redirect);

				// Can't use FacesContext.getCurrentInstance().getExternalContext().redirect()
				// here coz the faces context could be gone
				if (FacesUtil.isAjax(request)) {
					response.setContentType(MimeType.xml.toString());
					response.setCharacterEncoding(StandardCharsets.UTF_8.name());
					try (PrintWriter pw = response.getWriter()) {
						pw.print(FacesUtil.xmlPartialRedirect(redirect));
					}
					response.flushBuffer();
				}
				else {
					response.sendRedirect(redirect);
				}
			}
			else {
				chain.doFilter(req, resp);
			}
		}
		catch (Exception e) {
			if ((refusedURI != null) && (ExceptionUtils.throwableOfType(e, AccessException.class) != null)) {
				if (FacesUtil.isAjax(request)) {
					writePartialRedirect(response, refusedURI);
					return;
				}
				if (! response.isCommitted()) {
					response.resetBuffer();
					request.getRequestDispatcher(refusedURI).forward(request, response);
					return;
				}
			}

			Throwable c = e.getCause();

			String reference = WebErrorUtil.logUnexpectedAndGetReference(LOGGER, "SkyveFacesFilter request failed for " + request.getServletPath(), e);

			// redirect to appropriate page
			String uri = errorURI;
			if ((e instanceof ViewExpiredException) ||
					(c instanceof ViewExpiredException) ||
					(e instanceof SessionEndedException) ||
					(c instanceof SessionEndedException) ||
					(e instanceof ConversationEndedException) ||
					(c instanceof ConversationEndedException)) {
				uri = expiredURI;
			}
			else {
				uri = WebErrorUtil.appendErrorReference(uri, reference);
			}

			// Can't use FacesContext.getCurrentInstance().getExternalContext().redirect()
			// here coz the faces context could be gone
			if (FacesUtil.isAjax(request)) {
				writePartialRedirect(response, uri);
			}
			else {
				response.sendRedirect(Util.getSkyveContextUrl() + uri);
			}
		}
		finally {
			if (UtilImpl.FACES_TRACE) FACES_LOGGER.info("SkyveFacesFilter - DISCONNECT PERSISTENCE");
			AbstractPersistence persistence = AbstractPersistence.get();
			persistence.commit(true);
			if (UtilImpl.FACES_TRACE) StateUtil.logStateStats();
		}
	}

	/**
	 * Answers an AJAX request with a redirect to one of this application's pages.
	 *
	 * @param response	the response
	 * @param uri	the page, under the context
	 * @throws IOException if the response cannot be written
	 */
	private static void writePartialRedirect(@Nonnull HttpServletResponse response, @Nonnull String uri) throws IOException {
		response.setContentType(MimeType.xml.toString());
		response.setCharacterEncoding(StandardCharsets.UTF_8.name());
		try (PrintWriter pw = response.getWriter()) {
			pw.print(FacesUtil.xmlPartialRedirect(Util.getSkyveContextUrl() + uri));
		}
		response.flushBuffer();
	}
}
