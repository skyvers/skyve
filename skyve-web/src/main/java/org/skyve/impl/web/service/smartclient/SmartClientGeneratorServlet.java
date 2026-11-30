package org.skyve.impl.web.service.smartclient;

import java.io.IOException;
import java.io.PrintWriter;
import java.nio.charset.StandardCharsets;
import java.security.Principal;

import org.skyve.EXT;
import org.skyve.content.MimeType;
import org.skyve.domain.messages.AccessException;
import org.skyve.domain.messages.DomainException;
import org.skyve.domain.messages.MessageException;
import org.skyve.domain.messages.SessionEndedException;
import org.skyve.impl.metadata.MetadataIconResolver;
import org.skyve.impl.metadata.MetadataIconResolver.ResolvedIcon;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.web.AbstractWebContext;
import org.skyve.impl.web.UserAgent;
import org.skyve.impl.web.WebErrorUtil;
import org.skyve.impl.web.WebUtil;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.router.UxUi;
import org.skyve.metadata.user.User;
import org.skyve.metadata.user.UserAccess;
import org.skyve.metadata.view.TextOutput.Sanitisation;
import org.skyve.metadata.view.View;
import org.skyve.metadata.view.View.ViewType;
import org.skyve.util.OWASP;
import org.skyve.util.Util;
import org.skyve.util.logging.SkyveLoggerFactory;
import org.slf4j.Logger;

import jakarta.annotation.Nonnull;
import jakarta.servlet.ServletConfig;
import jakarta.servlet.ServletException;
import jakarta.servlet.http.HttpServlet;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpServletResponse;

/**
 * Generates SmartClient JavaScript for edit and create views.
 */
public class SmartClientGeneratorServlet extends HttpServlet {
	private static final long serialVersionUID = 1L;

    private static final Logger LOGGER = SkyveLoggerFactory.getLogger(SmartClientGeneratorServlet.class);

	private static Class<? extends SmartClientViewRenderer> RENDERER_CLASS = null;
	
	/**
	 * Initialises the optional SmartClient renderer override from servlet configuration.
	 *
	 * @param config servlet configuration
	 * @throws ServletException if the configured renderer class cannot be loaded
	 */
	@Override
	@SuppressWarnings("unchecked")
	public void init(@SuppressWarnings("null") @Nonnull ServletConfig config) throws ServletException {
		super.init(config);
		
		String rendererParam = Util.processStringValue(config.getInitParameter("renderer"));
		if (rendererParam != null) {
			try {
				RENDERER_CLASS = (Class<? extends SmartClientViewRenderer>) Thread.currentThread().getContextClassLoader().loadClass(rendererParam);
			}
			catch (Exception e) {
				throw new ServletException("Cannot load SmartClient renderer " + rendererParam, e);
			}
		}
	}
	
	/**
	 * Creates the renderer used to generate a SmartClient view script.
	 *
	 * @param user active user
	 * @param module module containing the document
	 * @param document document metadata to render
	 * @param view view metadata to render
	 * @param uxui active UX/UI profile name
	 * @param noCreateView whether create-view container scaffolding should be skipped
	 * @return the configured renderer
	 * @throws DomainException if the configured renderer cannot be instantiated
	 */
	public static @Nonnull SmartClientViewRenderer newRenderer(@Nonnull User user, @Nonnull Module module, @Nonnull Document document, @Nonnull View view, @Nonnull String uxui, boolean noCreateView) {
		if (RENDERER_CLASS == null) {
			return new SmartClientViewRenderer(user, module, document, view, uxui, noCreateView);
		}
		
		try {
			return (SmartClientViewRenderer) RENDERER_CLASS.getDeclaredConstructors()[0].newInstance(user, module, document, view, uxui, Boolean.valueOf(noCreateView));
		}
		catch (Exception e) {
			throw new DomainException("Cannot instantiate SmartClient renderer " + RENDERER_CLASS, e);
		}
	}

	/**
	 * Handles the SmartClient view-generation request.
	 *
	 * @param request inbound HTTP request
	 * @param response outbound HTTP response
	 * @throws ServletException if request validation fails
	 * @throws IOException if the response cannot be written
	 */
	@Override
	@SuppressWarnings("java:S1989") // there exists JavaEE error pages
	protected void doGet(@SuppressWarnings("null") @Nonnull HttpServletRequest request,
							@SuppressWarnings("null") @Nonnull HttpServletResponse response)
	throws ServletException, IOException {
		LOGGER.info("SmartClient Generate - get....");
		processRequest(request, response);
	}

	// NB - Never throw ServletException as this will halt the SmartClient Relogin flow.
	@SuppressWarnings({"java:S3776", "java:S6541"}) // complexity OK
	private static void processRequest(@Nonnull HttpServletRequest request,
										@Nonnull HttpServletResponse response)
	throws IOException {
		String moduleName = OWASP.sanitise(Sanitisation.text, Util.processStringValue(request.getParameter(AbstractWebContext.MODULE_NAME)));
		String documentName = OWASP.sanitise(Sanitisation.text, Util.processStringValue(request.getParameter(AbstractWebContext.DOCUMENT_NAME)));

		response.setContentType(MimeType.javascript.toString());
		response.setCharacterEncoding(StandardCharsets.UTF_8.name());
		response.addHeader("Cache-control", "private,no-cache,no-store"); // never
		response.addDateHeader("Expires", 0); // never
		try (PrintWriter pw = response.getWriter()) {
			AbstractPersistence persistence = AbstractPersistence.get();
			try {
				persistence.begin();
				Principal userPrincipal = request.getUserPrincipal();
				User user = WebUtil.processUserPrincipalForRequest(request, 
																	(userPrincipal == null) ? null : userPrincipal.getName());
				if (user == null) {
					throw new SessionEndedException(request.getLocale());
				}
				Customer customer = user.getCustomer();
	
				if (moduleName == null) {
					throw new ServletException("No module name in the request.");
				}
				if (documentName == null) {
					throw new ServletException("No document name in the request.");
				}

				UxUi uxui = UserAgent.getSelection(request).getUxUi();
				String uxuiName = uxui.getName();
				LOGGER.info("UX/UI = {}", uxuiName);

				EXT.checkAccess(user, UserAccess.singular(moduleName, documentName), uxuiName);

				Module module = customer.getModule(moduleName);
				Document document = module.getDocument(customer, documentName);
				View editView = document.getView(uxuiName, customer, ViewType.edit.toString());
				View createView = document.getView(uxuiName, customer, ViewType.create.toString());
	
				StringBuilder edit = null;
				StringBuilder create = null;
	
				// create and edit view are the same - use edit view
				if (ViewType.edit.toString().equals(createView.getName())) {
					SmartClientViewRenderer renderer = newRenderer(user, module, document, editView, uxuiName, true);
					renderer.visit();
					edit = renderer.getCode();
				}
				else {
					SmartClientViewRenderer renderer = newRenderer(user, module, document, editView, uxuiName, false);
					renderer.visit();
					edit = renderer.getCode();
	
					renderer = newRenderer(user, module, document, createView, uxuiName, false);
					renderer.visit();
					create = renderer.getCode();
				}
	
				pw.append(module.getName()).append('.').append(document.getName()).append(SmartClientWebContext.EDIT_ID_COUNTER).append("=0;");
				pw.append(module.getName()).append('.').append(document.getName()).append(SmartClientWebContext.CREATE_ID_COUNTER).append("=0;");
				pw.append(module.getName()).append(".create").append(document.getName()).append("=function(){");
				pw.append("var view=isc.EditView.create({width:'100%',height:'100%',title:'");
				pw.append("',_mod:'").append(module.getName()).append("',_doc:'").append(document.getName());

				ResolvedIcon icon = MetadataIconResolver.resolve(document, editView);
				appendIcon(pw, "edit", icon);

				String help = editView.getHelpRelativeFileName();
				if (help != null) {
					pw.append("',_editHelpFile:'").append(OWASP.escapeJsStringWithHtmlFormatting(help));
				}
				else {
					help = editView.getHelpURL();
					if (help != null) {
						pw.append("',_editHelpURL:'").append(OWASP.escapeJsStringWithHtmlFormatting(help));
					}
				}

				// create and edit view are not the same - add the create view icons and help stuff
				icon = MetadataIconResolver.resolve(document, createView);
				appendIcon(pw, "create", icon);

				help = createView.getHelpRelativeFileName();
				if (help != null) {
					pw.append("',_createHelpFile:'").append(OWASP.escapeJsStringWithHtmlFormatting(help));
				}
				else {
					help = createView.getHelpURL();
					if (help != null) {
						pw.append("',_createHelpURL:'").append(OWASP.escapeJsStringWithHtmlFormatting(help));
					}
				}
				
				pw.append("',_singular:'").append(OWASP.escapeJsStringWithHtmlFormatting(document.getLocalisedSingularAlias()));
				pw.append("',_ecnt:").append(module.getName()).append('.').append(document.getName()).append("_ecnt");
				pw.append(",_ccnt:").append(module.getName()).append('.').append(document.getName()).append("_ccnt});");

				Util.chunkCharsToWriter(edit, pw);
				if (create != null) {
					Util.chunkCharsToWriter(create, pw);
				}
	
				pw.append("return view;};");
			}
			catch (Throwable t) {
				persistence.rollback();
	
				pw.append("isc.warn('");
				if (t instanceof MessageException messageException) {
					pw.append(OWASP.escapeJsString(SmartClientEditServlet.errorMarkup("Could not generate view.",
																						messageException.getMessages())));
					pw.append("');");
				}
				else if (t instanceof AccessException) {
					LOGGER.warn("SmartClient view generation refused for {}.{}", OWASP.sanitiseLog(moduleName), OWASP.sanitiseLog(documentName));
					pw.append(OWASP.escapeJsString(WebErrorUtil.accessRefusedMessage()));
					pw.append("');");
				}
				else {
					String reference = WebErrorUtil.logUnexpectedAndGetReference(LOGGER, "SmartClient view generation failed for " + moduleName + "." + documentName, t);
					appendUnexpectedWarning(reference, pw);
					pw.append("');");
				}
			}
			finally {
				persistence.commit(true);
			}
		}
	}

	/**
	 * Appends the SmartClient create/edit property for a resolved icon.
	 *
	 * @param writer target JavaScript writer
	 * @param viewType create or edit property prefix
	 * @param icon resolved icon metadata
	 */
	static void appendIcon(@Nonnull PrintWriter writer,
							@Nonnull String viewType,
							@Nonnull ResolvedIcon icon) {
		String iconStyleClass = icon.iconStyleClass();
		if (iconStyleClass != null) {
			writer.append("',_").append(viewType).append("FontIcon:'")
					.append(OWASP.escapeJsStringWithHtmlFormatting(iconStyleClass));
		}
		else {
			String iconFileName = icon.iconFileName();
			if (iconFileName != null) {
				writer.append("',_").append(viewType).append("Icon:'")
						.append(OWASP.escapeJsStringWithHtmlFormatting(iconFileName));
			}
		}
	}

	/**
	 * Append a generic unexpected error message to the output, with a reference to the logs for more details.
	 * 
	 * @param reference The reference to the logs.
	 * @param pw The PrintWriter to append to.
	 */
	static void appendUnexpectedWarning(@Nonnull String reference, @Nonnull PrintWriter pw) {
		pw.append("Could not generate views. ");
		pw.append(OWASP.escapeJsString(WebErrorUtil.genericMessage(reference)));
	}
}
