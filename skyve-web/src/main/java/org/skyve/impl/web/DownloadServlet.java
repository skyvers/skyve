package org.skyve.impl.web;

import java.io.IOException;
import java.io.OutputStream;
import java.lang.reflect.InvocationTargetException;
import java.nio.charset.StandardCharsets;
import java.security.Principal;

import org.skyve.content.MimeType;
import org.skyve.domain.Bean;
import org.skyve.domain.messages.ActionUnavailableException;
import org.skyve.domain.messages.ConversationEndedException;
import org.skyve.domain.messages.SecurityException;
import org.skyve.domain.messages.SessionEndedException;
import org.skyve.impl.cache.StateUtil;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.controller.Download;
import org.skyve.metadata.controller.DownloadAction;
import org.skyve.metadata.controller.WebFileInputStream;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.User;
import org.skyve.util.OWASP;
import org.skyve.util.logging.SkyveLoggerFactory;
import org.slf4j.Logger;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.servlet.ServletException;
import jakarta.servlet.http.HttpServlet;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpServletResponse;

/**
 * Implements file downloads for Skyve.
 *
 * <p>Servlet API override parameters are intentionally left unannotated because
 * {@link HttpServlet} does not declare nullness constraints for them.
 */
public class DownloadServlet extends HttpServlet {
	private static final long serialVersionUID = 1L;
	private static final Logger LOGGER = SkyveLoggerFactory.getLogger(DownloadServlet.class);

	/**
	 * Resolves and streams the result of a document download action for the current conversation bean.
	 *
	 * <p>This method restores the cached web conversation, binds its persistence context to the current
	 * thread, re-establishes the authenticated user, enforces download-action security, serves only the download
	 * the conversation prepared, executes document interception hooks, and writes either in-memory bytes, a backing
	 * file, or a streamed payload to the servlet response.
	 *
	 * <p>Side effects: mutates response headers, may cache the conversation again after streaming completes,
	 * and writes a minimal HTML error payload when download generation fails unexpectedly, or a page with the
	 * refusal's localised message when the download was not prepared.
	 *
	 * @param request the HTTP request containing conversation, document, and resource identifiers
	 * @param response the HTTP response used to stream generated download content
	 * @throws ServletException when servlet processing fails before response streaming can complete
	 * @throws IOException when request or response I/O fails
	 */
	@Override
	@SuppressWarnings({"java:S1989", "java:S3776", "java:S6541"}) // there exists JavaEE error pages; complexity OK
	public void doGet(@SuppressWarnings("null") @Nonnull HttpServletRequest request, @SuppressWarnings("null") @Nonnull HttpServletResponse response)
	throws ServletException, IOException {
		processDownload(request, response, false);
	}

	/**
	 * Handles HEAD requests through the same action/security path as GET without
	 * writing the download body.
	 *
	 * @param request the HTTP request containing conversation, document, and resource identifiers
	 * @param response the HTTP response used to return generated download headers
	 * @throws ServletException when servlet processing fails before response headers can be completed
	 * @throws IOException when request or response I/O fails
	 */
	@Override
	@SuppressWarnings({"java:S1989", "java:S3776", "java:S6541"}) // there exists JavaEE error pages; complexity OK
	protected void doHead(@SuppressWarnings("null") @Nonnull HttpServletRequest request,
							@SuppressWarnings("null") @Nonnull HttpServletResponse response)
	throws ServletException, IOException {
		processDownload(request, response, true);
	}

	/**
	 * Serves a GET or HEAD download request.
	 *
	 * <p>A request the user may not execute is refused with a {@link SecurityException}, and one that does not ask for
	 * exactly the download the conversation prepared last (see {@link ViewWebContext#isPreparedDownload(String, String, String, String)})
	 * with an {@link ActionUnavailableException}, before the download action is instantiated. Either is rolled back and
	 * the conversation is not cached again. A security refusal, like any other failure, is logged as an error and
	 * answered with the generic HTML error page; an unprepared download is logged as a warning and answered with an
	 * HTML page showing the refusal's localised message. HEAD requests get the headers only.
	 *
	 * @param request the HTTP request containing conversation, document, and resource identifiers
	 * @param response the HTTP response used to stream generated download content
	 * @param headOnly whether to write the headers only, for a HEAD request
	 * @throws IOException when writing the error page fails
	 */
	@SuppressWarnings({"java:S3776", "java:S6541"}) // Existing download lifecycle is intentionally kept together.
	private void processDownload(@Nonnull HttpServletRequest request, @Nonnull HttpServletResponse response, boolean headOnly)
	throws IOException {
		try {
			String contextKey = request.getParameter(AbstractWebContext.CONTEXT_NAME);
			AbstractWebContext webContext = getCachedConversation(contextKey, request);
			if (webContext == null) {
				throw new ConversationEndedException(request.getLocale());
			}

			AbstractPersistence persistence = webContext.getConversation();
			if (persistence == null) {
				throw new IllegalStateException("Cached conversation " + contextKey + " has no persistence");
			}
			persistence.setForThread();
				try {
					try {
						persistence.begin();
						User user = processUserPrincipalForRequest(request);
						if (user == null) {
							throw new SessionEndedException(request.getLocale());
						}
						persistence.setUser(user);
	
						CustomerImpl customer = (CustomerImpl) user.getCustomer();
			
						String documentName = request.getParameter(AbstractWebContext.DOCUMENT_NAME);
						int dotIndex = documentName.indexOf('.');
						String moduleName = documentName.substring(0, dotIndex);
						documentName = documentName.substring(dotIndex + 1);
						Module module = customer.getModule(moduleName);
						Document document = module.getDocument(customer, documentName);
						String resourceName = request.getParameter(AbstractWebContext.RESOURCE_FILE_NAME);
						if (! user.canExecuteAction(document, resourceName)) {
							throw new SecurityException(resourceName, user.getName());
						}
						// Serve only the download this conversation prepared, rather than check the view again,
						// as preparing a download can disable the action that requested it
						if (! ((webContext instanceof ViewWebContext viewContext) && viewContext.isPreparedDownload(
																request.getParameter(AbstractWebContext.DOCUMENT_NAME), resourceName,
																request.getParameter(AbstractWebContext.BINDING_NAME),
																request.getParameter(Bean.DOCUMENT_ID)))) {
							throw new ActionUnavailableException(user, document.getName(), resourceName);
						}
						DownloadAction<Bean> downloadAction = document.getDownloadAction(customer, resourceName, true);
						Bean bean = WebUtil.getConversationBeanFromRequest(webContext, request);
						if (bean == null) {
							throw new ConversationEndedException(request.getLocale());
						}

					boolean vetoed = customer.interceptBeforeDownloadAction(document, resourceName, bean, webContext);
					Download result = null;
					if (! vetoed) {
						result = downloadAction.download(bean, webContext);
						@SuppressWarnings("resource") // The lifecycle requires processed() before close(); the finally block handles both.
						WebFileInputStream stream = result.getInputStream();
						try { // ensure stream is always closed
							customer.interceptAfterDownloadAction(document, resourceName, bean, result, webContext);
							writeDownloadResponse(result, request.getHeader("Range"), request.getHeader("If-Range"), response, headOnly);
						}
						finally {
							if (stream != null) {
								stream.processed();
								stream.close();
							}
						}
					}
					else {
						response.setContentLength(0);
					}

					// lastly put the conversation in the cache, after the response is sent
					// and all lazy loading of domain objects has been realised
					commitAndCacheConversation(webContext);
				}
				catch (InvocationTargetException e) {
					throw e.getTargetException();
				}
			}
			catch (Throwable t) {
				persistence.rollback();
				throw t;
			}
			finally {
				persistence.commit(true);
			}
		}
		catch (ActionUnavailableException e) {
			// The logger sanitises its arguments, and the message names no bean values.
			// The refusal precedes any write, so the response is not committed yet.
			LOGGER.warn("Refused the download: {}", e.getMessage());
			response.setContentType(MimeType.html.toString());
			response.setCharacterEncoding(StandardCharsets.UTF_8.name());
			if (! headOnly) {
				try (OutputStream out = response.getOutputStream()) {
					out.write(("<html><head/><body><h3>" + OWASP.sanitiseMessage(e.getMessages().get(0).getText()) + "</h3></body></html>").getBytes(StandardCharsets.UTF_8));
				}
			}
		}
		catch (Throwable t) {
			LOGGER.error("Problem generating the download", t);
			if (! response.isCommitted()) {
				response.setContentType(MimeType.html.toString());
				response.setCharacterEncoding(StandardCharsets.UTF_8.name());
				if (! headOnly) {
					try (OutputStream out = response.getOutputStream()) {
						out.write("<html><head/><body><h3>".getBytes(StandardCharsets.UTF_8));
						out.write("An error occured whilst processing your report.".getBytes(StandardCharsets.UTF_8));
						out.write("</body></html>".getBytes(StandardCharsets.UTF_8));
					}
				}
			}
		}
	}

	@SuppressWarnings("static-method") // Test seam; subclasses override this to avoid the static StateUtil dependency.
	@Nullable AbstractWebContext getCachedConversation(@Nullable String contextKey, @Nonnull HttpServletRequest request) {
		return StateUtil.getCachedConversation(contextKey, request);
	}

	@SuppressWarnings("static-method") // Test seam; subclasses override this to avoid the static StateUtil dependency.
	@Nullable User processUserPrincipalForRequest(@Nonnull HttpServletRequest request) {
		Principal userPrincipal = request.getUserPrincipal();
		return WebUtil.processUserPrincipalForRequest(request, (userPrincipal == null) ? null : userPrincipal.getName());
	}

	@SuppressWarnings("static-method") // Test seam; subclasses override this to observe lifecycle delegation.
	void writeDownloadResponse(@Nonnull Download result,
								@Nullable String rangeHeader,
								@Nullable String ifRangeHeader,
								@Nonnull HttpServletResponse response,
								boolean headOnly)
	throws IOException {
		DownloadResponseWriter.write(result, rangeHeader, ifRangeHeader, response, headOnly);
	}

	@SuppressWarnings("static-method") // Test seam; subclasses override this to avoid the static StateUtil dependency.
	void commitAndCacheConversation(@Nonnull AbstractWebContext webContext) {
		StateUtil.commitAndCacheConversation(webContext);
	}
}
