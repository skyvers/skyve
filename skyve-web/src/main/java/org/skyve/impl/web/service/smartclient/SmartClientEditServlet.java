package org.skyve.impl.web.service.smartclient;

import java.io.IOException;
import java.io.PrintWriter;
import java.lang.reflect.InvocationTargetException;
import java.nio.charset.StandardCharsets;
import java.security.Principal;
import java.util.List;
import java.util.Map;
import java.util.SortedMap;
import java.util.TreeMap;
import java.util.UUID;

import org.apache.commons.lang3.exception.ExceptionUtils;
import org.skyve.EXT;
import org.skyve.content.MimeType;
import org.skyve.dialog.QuestionException;
import org.skyve.domain.Bean;
import org.skyve.domain.PersistentBean;
import org.skyve.domain.messages.AccessException;
import org.skyve.domain.messages.ActionUnavailableException;
import org.skyve.domain.messages.ConversationEndedException;
import org.skyve.domain.messages.DomainException;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.MessageException;
import org.skyve.domain.messages.NoResultsException;
import org.skyve.domain.messages.OptimisticLockException;
import org.skyve.domain.messages.OptimisticLockException.OperationType;
import org.skyve.domain.messages.SecurityException;
import org.skyve.domain.messages.SessionEndedException;
import org.skyve.domain.messages.ValidationException;
import org.skyve.domain.types.OptimisticLock;
import org.skyve.domain.types.converters.Converter;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.cache.StateUtil;
import org.skyve.impl.dialog.DialogsProtocol;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.metadata.model.document.field.ConvertibleField;
import org.skyve.impl.metadata.model.document.field.Enumeration;
import org.skyve.impl.metadata.model.document.field.Field;
import org.skyve.impl.metadata.view.ActionAvailability;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.ValidationUtil;
import org.skyve.impl.web.AbstractWebContext;
import org.skyve.impl.web.ServletConstants;
import org.skyve.impl.web.UserAgent;
import org.skyve.impl.web.ViewWebContext;
import org.skyve.impl.web.WebErrorUtil;
import org.skyve.impl.web.WebUtil;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.controller.DownloadAction;
import org.skyve.metadata.controller.ImplicitActionName;
import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.document.Association;
import org.skyve.metadata.model.document.Bizlet;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.router.UxUi;
import org.skyve.metadata.user.User;
import org.skyve.metadata.user.UserAccess;
import org.skyve.metadata.view.Action;
import org.skyve.metadata.view.TextOutput.Sanitisation;
import org.skyve.metadata.view.View;
import org.skyve.metadata.view.View.ViewParameter;
import org.skyve.metadata.view.View.ViewType;
import org.skyve.util.Binder.TargetMetaData;
import org.skyve.util.JSON;
import org.skyve.util.OWASP;
import org.skyve.util.Util;
import org.skyve.util.logging.Category;
import org.skyve.util.logging.SkyveLoggerFactory;
import org.skyve.util.monitoring.Monitoring;
import org.skyve.util.monitoring.RequestKey;
import org.slf4j.Logger;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.servlet.ServletConfig;
import jakarta.servlet.ServletException;
import jakarta.servlet.http.HttpServlet;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpServletResponse;

/**
 * Handles HTTP requests for this Skyve web endpoint.
 */
public class SmartClientEditServlet extends HttpServlet {
	private static final long serialVersionUID = 1L;

    private static final Logger LOGGER = SkyveLoggerFactory.getLogger(SmartClientEditServlet.class);
    private static final Logger BIZLET_LOGGER = Category.BIZLET.logger();

    private static final String REQUEST_MALFORMED = "Request is malformed";
	private static final String ENTERING_PRE_EXECUTE_WITH_NULL_PARENT = "Entering {}.preExecute: {}, {}, null, {}";
	private static final String ENTERING_PRE_EXECUTE = "Entering {}.preExecute: {}, {}, {}, {}";
	private static final String EXITING_PRE_EXECUTE = "Exiting {}.preExecute: {}";
	private static final String ENTERING_PRE_RERENDER = "Entering {}.preRerender: {}, {}, {}";
	private static final String EXITING_PRE_RERENDER = "Exiting {}.preRerender: {}";
	/** The response status of a refused action, which is negative and outside SmartClient's own error codes. */
	private static final int UNAVAILABLE_RESPONSE_STATUS = -51;

	private static Class<? extends SmartClientViewRenderer> MANIPULATOR_CLASS = null;
	
	/**
	 * Initializes the servlet and resolves an optional custom SmartClient view renderer implementation.
	 */
	@Override
	@SuppressWarnings("unchecked")
	public void init(@SuppressWarnings("null") @Nonnull ServletConfig config) throws ServletException {
		super.init(config);
		
		String rendererParam = Util.processStringValue(config.getInitParameter("manipulator"));
		if (rendererParam != null) {
			try {
				MANIPULATOR_CLASS = (Class<? extends SmartClientViewRenderer>) Thread.currentThread().getContextClassLoader().loadClass(rendererParam);
			}
			catch (Exception e) {
				throw new ServletException("Cannot load SmartClient renderer " + rendererParam, e);
			}
		}
	}
	
	/**
	 * Creates a JSON manipulator for SmartClient view rendering/apply operations.
	 *
	 * @param user active user
	 * @param module module containing the document
	 * @param document document metadata
	 * @param view view metadata
	 * @param uxui active UX/UI profile name
	 * @param bean bean bound to the view
	 * @param editIdCounter base edit-id counter for generated component ids
	 * @param createIdCounter base create-id counter for generated component ids
	 * @param forApply whether the manipulator is for apply processing
	 * @return configured JSON manipulator
	 */
	@SuppressWarnings("java:S107") // Long parameter list preserves the existing framework/API contract.
	private static @Nonnull ViewJSONManipulator newManipulator(@Nonnull User user,
																@Nonnull Module module, 
																@Nonnull Document document, 
																@Nonnull View view,
																@Nonnull String uxui,
																@Nonnull Bean bean,
																int editIdCounter, // the base number which is incremented for view component IDs for uniqueness
																int createIdCounter, // the base number which is incremented for view component IDs for uniqueness
																boolean forApply) {
		if (MANIPULATOR_CLASS == null) {
			return new ViewJSONManipulator(user, module, document, view, uxui, bean, editIdCounter, createIdCounter, forApply);
		}

		try {
			return (ViewJSONManipulator) MANIPULATOR_CLASS.getDeclaredConstructors()[0].newInstance(user, module, document, view, bean, uxui, Integer.valueOf(editIdCounter), Integer.valueOf(createIdCounter), Boolean.valueOf(forApply));
		}
		catch (Exception e) {
			throw new DomainException("Cannot instantiate SmartClient JSON manipulator " + MANIPULATOR_CLASS, e);
		}
	}
	
	/**
	 * Handles SmartClient edit GET requests by delegating to the shared request processor.
	 */
	@Override
	@SuppressWarnings("java:S1989") // there exists JavaEE error pages
	protected void doGet(@SuppressWarnings("null") @Nonnull HttpServletRequest request,
						@SuppressWarnings("null") @Nonnull HttpServletResponse response) 
	throws ServletException, IOException {
		LOGGER.info("SmartClientEdit - get....");
		processRequest(request, response);
	}
	
	/**
	 * Handles SmartClient edit POST requests by delegating to the shared request processor.
	 */
	@Override
	@SuppressWarnings("java:S1989") // there exists JavaEE error pages
    protected void doPost(@SuppressWarnings("null") @Nonnull HttpServletRequest request,
							@SuppressWarnings("null") @Nonnull HttpServletResponse response) 
	throws ServletException, IOException  {
		LOGGER.info("SmartClientEdit - post....");
		processRequest(request, response);
	}
	
	// NB - Never throw ServletException as this will halt the SmartClient Relogin flow.
	/**
	 * Processes SmartClient edit requests and writes a JSON response.
	 *
	 * <p>Every operation but {@code fetch} marks the request as able to ask questions. A question asked in the
	 * request rolls it back and is written as a status {@code -50} response; the conversation is not cached, so the
	 * client can resend the request with the answer.
	 *
	 * <p>A custom action, a download, OK, Save or a delete is refused with {@link ActionUnavailableException}
	 * unless the view, as last rendered, offers a reachable trigger for it (see {@link ActionAvailability}).
	 * A push request, an inline data grid's New (see {@link ServletConstants#INLINE_ADD_ACTION_NAME}) and a delete
	 * with no bean (no conversation) are not checked.
	 * Side effects of a refusal: {@link ActionAvailability} logs a warning, and the request is rolled back and written as
	 * a status {@value #UNAVAILABLE_RESPONSE_STATUS} response; as for a question, the conversation is not cached.
	 *
	 * <p>Every change (add, update, remove, a custom action or the inline grid's New, whatever the operation) is
	 * refused unless it is a POST and sends the session's CSRF token (see
	 * {@link SmartClientListServlet#checkCsrfToken(HttpServletRequest, String)}); a refusal answers with the
	 * login-required marker, on which the page goes to the home page. Every response carries the token in its
	 * {@code X-CSRF-TOKEN} header.
	 *
	 * @param request inbound HTTP request
	 * @param response outbound HTTP response
	 * @throws IOException when writing the response fails
	 */
	@SuppressWarnings({"java:S3776", "java:S6541"}) // complexity OK
	private static void processRequest(@Nonnull HttpServletRequest request, @Nonnull HttpServletResponse response) 
	throws IOException {
		response.setContentType(MimeType.json.toString());
        response.setCharacterEncoding(StandardCharsets.UTF_8.name());
        response.addHeader("Cache-control", "private,no-cache,no-store"); // never
		response.addDateHeader("Expires", 0); // never

		String csrfToken = UtilImpl.processStringValue(request.getParameter(AbstractWebContext.CSRF_TOKEN_NAME));
		// Send the session's CSRF token as a response header (must be done before getting the writer)
		StateUtil.setCsrfTokenHeader(request, response);
		String operationType = OWASP.sanitise(Sanitisation.text, Util.processStringValue(request.getParameter("_operationType")));

		try (PrintWriter pw = response.getWriter()) {
	        if (operationType == null) {
	        	pw.append("{}");
	        	return;
	        }
	        Operation operation = Operation.valueOf(operationType);
	        // Every operation but a form load can ask a question, as the client can resend its request
	        if (! Operation.fetch.equals(operation)) {
	        	DialogsProtocol.markAskable();
	        }

	        AbstractPersistence persistence = null;
	        // Declared here so that an error response can include the growls and messages raised before the error
	        AbstractWebContext webContext = null;
	        try {
				try {
					// Start or continue a smartclient conversation
			        String webId = OWASP.sanitise(Sanitisation.text, Util.processStringValue(request.getParameter(AbstractWebContext.CONTEXT_NAME)));
			        if (webId != null) {
						webContext = StateUtil.getCachedConversation(webId, request);
			        	if (webContext == null) {
			        		throw new ConversationEndedException(request.getLocale());
			        	}
			        	LOGGER.info("USE OLD CONVERSATION!!!!");
			            persistence = webContext.getConversation();
			            if (persistence == null) {
			            	throw new IllegalStateException("Cached conversation " + webId + " has no persistence");
			            }
			            persistence.setForThread();
			        }
			    	else {
			            // Create and inject any dependencies
						webContext = new SmartClientWebContext(UUID.randomUUID().toString(), request);

			    		LOGGER.info("START NEW CONVERSATION!!!!");
			            persistence = AbstractPersistence.get();
			            persistence.evictAllCached();
			            webContext.setConversation(persistence);
			    	}
			        webContext.setAction(OWASP.sanitise(Sanitisation.text, Util.processStringValue(request.getParameter(AbstractWebContext.ACTION_NAME))));
			
					UxUi uxui = UserAgent.getSelection(request).getUxUi();
					LOGGER.info("UX/UI = {}", uxui.getName());
					
			    	persistence.begin();
			    	Principal userPrincipal = request.getUserPrincipal();
			    	User user = WebUtil.processUserPrincipalForRequest(request, (userPrincipal == null) ? null : userPrincipal.getName());
					if (user == null) {
						throw new SessionEndedException(request.getLocale());
					}
			    	persistence.setUser(user);
	
			    	Customer customer = user.getCustomer();
			    	
			    	String formBinding = OWASP.sanitise(Sanitisation.text, Util.processStringValue(request.getParameter(AbstractWebContext.BINDING_NAME)));
			    	if (formBinding != null) {
			    		formBinding = BindUtil.unsanitiseBinding(formBinding);
			    	}
			    	String gridBinding = OWASP.sanitise(Sanitisation.text, Util.processStringValue(request.getParameter(AbstractWebContext.GRID_BINDING_NAME)));
			    	if (gridBinding != null) {
			    		gridBinding = BindUtil.unsanitiseBinding(gridBinding);
			    	}
			    	String source = OWASP.sanitise(Sanitisation.text, Util.processStringValue(request.getParameter(AbstractWebContext.SOURCE_NAME)));
			    	String editIdCounter = OWASP.sanitise(Sanitisation.text, Util.processStringValue(request.getParameter(SmartClientWebContext.EDIT_ID_COUNTER)));
			    	String createIdCounter = OWASP.sanitise(Sanitisation.text, Util.processStringValue(request.getParameter(SmartClientWebContext.CREATE_ID_COUNTER)));

			    	SortedMap<String, Object> parameters = collectRequestParameters(request);
					
					String bizId = OWASP.sanitise(Sanitisation.text, (String) parameters.get(Bean.DOCUMENT_ID));
					
					// the bean in the web context - the conversation context
			    	Bean contextBean = webContext.getNullableCurrentBean();
	
			    	// the bean pointed to by the form binding
			    	Bean formBean = null;
			    	if (formBinding == null) {
			    		formBean = contextBean;
			    	}
			    	else {
			    		// A form binding is relative to the conversation's bean
			    		if (contextBean == null) {
			    			throw new ServletException(REQUEST_MALFORMED);
			    		}
				    	// NB if a new bean is being added to a datagrid, the binding points to the array,
				    	// not the element, as the element isn't even created yet
			    		// find the process bean
			    		Object formValue = BindUtil.get(contextBean, formBinding);
			    		if (formValue instanceof List<?>) {
			    			if (bizId != null) { // bizId is null if a new bean is being added to a datagrid
			    				formBean = BindUtil.getElementInCollection(contextBean, formBinding, bizId);
			    				if (formBean == null) {
			    					// Somehow the app coder has removed the form bean from its collection
			    					// when zoomed in on the collection
			    					throw new IllegalStateException("The bean with bizId " + bizId + 
			    														" has been removed from collection with binding " + formBinding);
			    				}
			    			}
			    		}
			    		else {
			    			formBean = (Bean) formValue;
			    		}
			    	}
	
			    	String processModuleName = OWASP.sanitise(Sanitisation.text, Util.processStringValue(request.getParameter(AbstractWebContext.MODULE_NAME)));
			    	String processDocumentName = OWASP.sanitise(Sanitisation.text, Util.processStringValue(request.getParameter(AbstractWebContext.DOCUMENT_NAME)));
			    	if ((processModuleName == null) || (processDocumentName == null)) {
			    		throw new ServletException(REQUEST_MALFORMED);
			    	}
			    	Module processModule = customer.getModule(processModuleName);
			    	Document processDocument = processModule.getDocument(customer, processDocumentName);
	
			    	Module formModule = processModule;
			    	Document formDocument = processDocument;
			    	if (formBean != null) {
				    	formModule = customer.getModule(formBean.getBizModule());
				    	formDocument = formModule.getDocument(customer, formBean.getBizDocument());
			    	}
	
			    	// the bean pointed to by the form (and grid binding {if present})
			    	Bean processBean = null;
			    	
		    		if ((formBean != null) && (gridBinding != null)) {
		    			// A grid binding addresses a row by its bizId
		    			if (bizId == null) {
		    				throw new ServletException(REQUEST_MALFORMED);
		    			}
		    			processBean = BindUtil.getElementInCollection(formBean, gridBinding, bizId);
			    	}
		    		else {
		    			processBean = formBean;
		    		}
			    	
					EXT.checkAccess(user, UserAccess.singular(processModule.getName(), processDocument.getName()), uxui.getName());

					if (! user.canAccessDocument(processDocument)) {
						throw new SecurityException(processDocument.getName() + " in module " + processModule.getName(), user.getName());
					}
	
					String actionName = webContext.getAction();
					// an inline data grid's New button - add a new element to the grid's collection or inverse
					if (ServletConstants.INLINE_ADD_ACTION_NAME.equals(actionName)) {
						LOGGER.info("ADD to {} : {}", formBinding, gridBinding);
						if ((editIdCounter == null) || (createIdCounter == null) || (gridBinding == null) || (formBean == null)) {
							throw new ServletException(REQUEST_MALFORMED);
						}

						SmartClientListServlet.checkCsrfToken(request, csrfToken);

						add(webContext,
								user,
								customer,
								formModule,
								formDocument,
								formBean,
								gridBinding,
								Integer.parseInt(editIdCounter),
								Integer.parseInt(createIdCounter),
								parameters,
								persistence,
								uxui.getName(),
								pw);
					}
					// we have a user defined action to run
					else if ((actionName != null) &&
							(! ImplicitActionName.OK.toString().equals(actionName)) &&
							(! ImplicitActionName.Save.toString().equals(actionName)) &&
							(! ImplicitActionName.ZoomOut.toString().equals(actionName)) &&
							(! ImplicitActionName.Print.toString().equals(actionName))) {
						LOGGER.info("ACTION {} : {}", formBinding, gridBinding);
						// An action is applied to the form bean and its process bean
						if ((editIdCounter == null) || (createIdCounter == null) || (formBean == null) || (processBean == null)) {
							throw new ServletException(REQUEST_MALFORMED);
						}

						SmartClientListServlet.checkCsrfToken(request, csrfToken);
						
						apply(webContext,
			                    user,
								customer, 
								formModule,
								formDocument,
								formBean,
								processDocument,
								processBean,
								formBinding,
								gridBinding,
								source,
								null,
								actionName, 
								Integer.parseInt(editIdCounter),
								Integer.parseInt(createIdCounter),
								parameters,
								persistence,
								uxui.getName(),
								pw);
					}
					// we have an implicit action to run
					else {
						ImplicitActionName action = (actionName == null) ? null : ImplicitActionName.valueOf(actionName);
						switch (operation) {
							case fetch:
								LOGGER.info("FETCH with binding {}", formBinding);
								if ((editIdCounter == null) || (createIdCounter == null)) {
									throw new ServletException(REQUEST_MALFORMED);
								}
								fetch(webContext,
						                user,
										customer,
										contextBean,
										processModule,
										processDocument,
										formBinding,
										source,
										bizId,
										Integer.parseInt(editIdCounter),
										Integer.parseInt(createIdCounter),
										action,
										parameters,
										persistence,
										uxui.getName(),
										pw);
								break;
							case add, update:
								LOGGER.info("ADD/UPDATE with binding {} : {}", formBinding, gridBinding);
								// An add or update is applied to the form bean and its process bean
								if ((editIdCounter == null) || (createIdCounter == null) || (formBean == null) || (processBean == null)) {
									throw new ServletException(REQUEST_MALFORMED);
								}
	
								SmartClientListServlet.checkCsrfToken(request, csrfToken);
								
								apply(webContext,
					                    user, 
										customer, 
										formModule,
										formDocument,
										formBean,
										processDocument, 
										processBean,
										formBinding,
										gridBinding,
										source,
										action,
										null,
										Integer.parseInt(editIdCounter),
										Integer.parseInt(createIdCounter),
										parameters, 
										persistence,
										uxui.getName(),
										pw);
								break;
							case remove:
								LOGGER.info("REMOVE with binding {}", formBinding);
	
								SmartClientListServlet.checkCsrfToken(request, csrfToken);
	
								// With no bean (no conversation) there is nothing to delete, and remove() deletes nothing.
								if (processBean != null) {
									// The bean's own document, as _doc is not checked against the bean
									Document beanDocument = customer.getModule(processBean.getBizModule()).getDocument(customer, processBean.getBizDocument());
									ActionAvailability.check(user,
																beanDocument,
																beanDocument.getView(uxui.getName(),
																								customer,
																								processBean.isCreated() ?
																									ViewType.edit.toString() :
																									ViewType.create.toString()),
																uxui.getName(),
																processBean,
																ImplicitActionName.Delete);
								}

								Bizlet<Bean> bizletToDelete = ((DocumentImpl) processDocument).getBizlet(customer);
								remove(webContext,
										user,
						                customer,
										processDocument,
										processBean,
										bizletToDelete, 
										persistence, 
										pw);
								break;
							default:
						}
					}
				}
				catch (InvocationTargetException e) {
					throw e.getTargetException();
				}
			}
			catch (Throwable t) {
		    	if (persistence != null) {
		    		persistence.rollback();
		    	}

		    	// A question is not an error - the conversation is not cached
		    	QuestionException question = ExceptionUtils.throwableOfType(t, QuestionException.class);
		    	// A refused action is expected - it was logged when refused, and as with a question the conversation is not cached
		    	ActionUnavailableException unavailable = ExceptionUtils.throwableOfType(t, ActionUnavailableException.class);
		    	if (question != null) {
		    		produceQuestionResponse(question, pw);
		    	}
		    	else if (unavailable != null) {
		    		produceUnavailableResponse(unavailable, pw);
		    	}
		    	else if (! SmartClientListServlet.produceCsrfRefusedResponse(t, pw)) {
		    		String reference = WebErrorUtil.logFailureAndGetReference(LOGGER, "SmartClient edit request failed for operation " + operation, t);
		    		produceErrorResponse(t, operation, true, pw, reference, webContext);
		    	}
			}
		    finally {
	    	    // commit and close (its already been serialized to the conversations cache if needed)
	    		if (persistence != null) {
	    			persistence.commit(true);
	    		}
		    }
		}
	}

	/**
	 * Writes the response that asks the client a question, so that it can resend its request with the answer.
	 *
	 * <p>The response has status {@link DialogsProtocol#QUESTION_RESPONSE_STATUS}, which every client treats as a
	 * failure because it is negative and which is outside SmartClient's own error codes. {@code question} holds the question for the client to
	 * show (see {@link DialogsProtocol#toJSON(QuestionException)}). {@code data} holds plain text for a client
	 * that cannot show questions: the question's message is markup, so its text (see {@link OWASP#messageText(String)}).
	 *
	 * @param question	The question thrown by the request.
	 * @param pw	The response writer.
	 */
	private static void produceQuestionResponse(@Nonnull QuestionException question, @Nonnull PrintWriter pw) {
		String fallback = Util.nullSafeI18n("ui.dialog.unsupported", OWASP.messageText(question.getQuestion().getMessage()));
		pw.append("{\"response\":{\"status\":").append(String.valueOf(DialogsProtocol.QUESTION_RESPONSE_STATUS));
		pw.append(",\"data\":\"").append(OWASP.escapeJsonString(fallback));
		pw.append("\",\"question\":").append(DialogsProtocol.toJSON(question)).append("}}");
	}

	/**
	 * Writes the response that refuses an action the view offered no reachable trigger for.
	 *
	 * <p>The response has status {@value #UNAVAILABLE_RESPONSE_STATUS}, which every client treats as a failure because
	 * it is negative and which is outside SmartClient's own error codes. {@code data} holds the refusal's localised message, as
	 * sanitised markup (see {@link OWASP#sanitiseMessage(String)}) for the client to show.
	 *
	 * @param unavailable	The refusal thrown by the request.
	 * @param pw	The response writer.
	 */
	private static void produceUnavailableResponse(@Nonnull ActionUnavailableException unavailable, @Nonnull PrintWriter pw) {
		String message = unavailable.getMessages().get(0).getText();
		pw.append("{\"response\":{\"status\":").append(String.valueOf(UNAVAILABLE_RESPONSE_STATUS));
		pw.append(",\"data\":\"").append(OWASP.escapeJsonString(OWASP.sanitiseMessage(message))).append("\"}}");
	}

	/**
	 * Pump out error text for smart client pages.
	 *
	 * @param t The exception.
	 * @param operation fetch, add, remove or update.
	 * @param includeBindings Only edit views can use the bindings available in the error messages.
	 *        If bindings are included for errors generated from listgrids operations, no errors are shown
	 * @param pw To append to.
	 */
	static void produceErrorResponse(@Nonnull Throwable t, @Nonnull Operation operation, boolean includeBindings, @Nonnull PrintWriter pw) {
		String reference = null;
		if (! (t instanceof MessageException)) {
			reference = WebErrorUtil.logUnexpectedAndGetReference(LOGGER, "SmartClient error response generated without catch context", t);
		}
		produceErrorResponse(t, operation, includeBindings, pw, reference);
	}

	/**
	 * Pump out error text for smart client pages.
	 * 
	 * @param t The exception.
	 * @param operation fetch, add, remove or update.
	 * @param includeBindings Only edit views can use the bindings available in the error messages. If bindings
	 *        are included for errors generated from listgrids operations, no errors are shown
	 * @param pw To append to.
	 * @param reference If the error is unexpected, this is the reference logged against it, to help with support.
	 *        This will be null for expected errors (ie MessageExceptions) as these are already logged at the
	 *        point they are thrown.
	 */
	static void produceErrorResponse(@Nonnull Throwable t, @Nonnull Operation operation, boolean includeBindings, @Nonnull PrintWriter pw, @Nullable String reference) {
		produceErrorResponse(t, operation, includeBindings, pw, reference, null);
	}

	/**
	 * Pump out error text for smart client pages, with the growls and messages raised before the error.
	 * An {@link AccessException} gets {@link WebErrorUtil#accessRefusedMessage()}, with no reference.
	 *
	 * <p>The growls and messages are written beside {@code data} or {@code errors} as {@code _growls} and
	 * {@code _messages}, in the same form as a successful response, so that the client shows them as Prime Faces
	 * does. They are left out when {@code t} is a {@link SecurityException}, {@link SessionEndedException} or
	 * {@link ConversationEndedException}, as Prime Faces redirects to the error page for these instead.
	 *
	 * @param t The exception.
	 * @param operation fetch, add, remove or update.
	 * @param includeBindings Only edit views can use the bindings available in the error messages. If bindings
	 *        are included for errors generated from listgrids operations, no errors are shown
	 * @param pw To append to.
	 * @param reference If the error is unexpected, this is the reference logged against it, to help with support.
	 *        This will be null for expected errors (ie MessageExceptions and AccessExceptions) as these are already
	 *        logged at the point they are thrown.
	 * @param webContext The conversation the growls and messages were added to, or null if there is none.
	 */
	static void produceErrorResponse(@Nonnull Throwable t,
										@Nonnull Operation operation,
										boolean includeBindings,
										@Nonnull PrintWriter pw,
										@Nullable String reference,
										@Nullable AbstractWebContext webContext) {
		if (t instanceof MessageException me) {
			List<Message> ms = me.getMessages();
			
    		// We need keys to send a -4 message back
	    	StringBuilder sb = new StringBuilder(128);
	    	sb.append("{\"response\":{\"status\":-4,\"errors\":{");
	    	if (includeBindings && pumpOutValidationErrors(ms, sb)) { // are there any keys in the message?
		    	sb.setLength(sb.length() - 1); // remove the comma
		    	pw.append(sb);
                pw.append('}');
	    	}
	    	else {
                pw.append("{\"response\":{\"status\":-1,");
                if (Operation.fetch.equals(operation)) {
                    pw.append("\"startRow\":0,\"endRow\":0,\"totalRows\":0,");
                }
                pw.append("\"data\":\"");
                pw.append(OWASP.escapeJsonString(errorMarkup("The action you requested cannot be performed because: ", ms)));
                pw.append('"');
	    	}
    	}
    	else {
            pw.append("{\"response\":{\"status\":-1,");
            if (Operation.fetch.equals(operation)) {
                pw.append("\"startRow\":0,\"endRow\":0,\"totalRows\":0,");
            }
            pw.append("\"data\":\"");
            String message = null;
            if (t instanceof AccessException) {
            	message = WebErrorUtil.accessRefusedMessage();
            }
            else {
	            // An unexpected error passed without a reference has not been logged yet
	            String errorReference = (reference == null) ?
	            							WebErrorUtil.logUnexpectedAndGetReference(LOGGER, "SmartClient error response generated without a reference", t) :
	            							reference;
	            message = WebErrorUtil.genericMessage(errorReference);
            }
            pw.append(OWASP.escapeJsonString(message)).append('"');
    	}

    	if ((webContext != null) &&
    			(! (t instanceof SecurityException)) &&
    			(! (t instanceof SessionEndedException)) &&
    			(! (t instanceof ConversationEndedException))) {
    		appendNotifications("_growls", webContext.getGrowls(), pw);
    		appendNotifications("_messages", webContext.getMessages(), pw);
    	}

    	pw.append("}}");
	}

	/**
	 * Appends a property holding growls or messages to the response, if there are any.
	 *
	 * @param name The property name.
	 * @param notifications The growls or messages, each with a severity and summary, or null if there are none.
	 * @param pw To append to.
	 */
	private static void appendNotifications(@Nonnull String name,
												@Nullable List<Map<String, String>> notifications,
												@Nonnull PrintWriter pw) {
		if ((notifications != null) && (! notifications.isEmpty())) {
			pw.append(",\"").append(name).append("\":").append(JSON.marshall(notifications));
		}
	}
	
	/**
	 * Returns the markup that shows a synopsis and a list of messages, each sanitised with
	 * {@link OWASP#sanitiseMessage(String)}.
	 *
	 * <p>The result is markup, not yet escaped for its output: the caller escapes it for a JSON string
	 * ({@link OWASP#escapeJsonString(String)}) or for a JavaScript string ({@link OWASP#escapeJsString(String)}).
	 *
	 * @param synopsis leading summary text, written as it is (it must be markup that needs no sanitising)
	 * @param ms messages to render
	 * @return the markup
	 */
	static @Nonnull String errorMarkup(@Nonnull String synopsis, @Nonnull List<Message> ms) {
		StringBuilder result = new StringBuilder(128);
		result.append(synopsis).append("<br/><ul>");
		for (Message m : ms) {
			result.append("<li>").append(OWASP.sanitiseMessage(m.getText())).append("</li>");
		}
		return result.append("</ul>").toString();
	}

    /**
	 * Appends validation errors keyed by sanitised bindings, each the message's sanitised markup (see
	 * {@link OWASP#sanitiseMessage(String)}) as a JSON string.
	 *
	 * @param ms validation messages to inspect
	 * @param sb JSON fragment builder receiving errors
	 * @return {@code true} when at least one bound validation error exists
     */
    private static boolean pumpOutValidationErrors(@Nonnull List<Message> ms, @Nonnull StringBuilder sb) {
    	boolean result = false;

    	for (Message m : ms) {
	    	for (String binding : m.getBindings()) {
	    		result = true;
	    		// no '.' or '[' or ']' allowed in JSON identifiers
	    		sb.append('"').append(BindUtil.sanitiseBinding(binding)).append("\":\"");
			sb.append(OWASP.escapeJsonString(OWASP.sanitiseMessage(m.getText()))).append("\",");
	    	}
    	}
    	
    	return result;
    }
    

	/**
	 * Fetches and prepares bean/view state for SmartClient edit responses.
	 *
	 * @param webContext active web conversation context
	 * @param user active user
	 * @param customer active customer metadata
	 * @param contextBean current conversation bean
	 * @param processModule module for the requested operation
	 * @param processDocument document for the requested operation
	 * @param formBinding form binding path, or {@code null}
	 * @param source rerender source id, or {@code null}
	 * @param bizId target business id, or {@code null}
	 * @param editIdCounter base edit-id counter for generated component ids
	 * @param createIdCounter base create-id counter for generated component ids
	 * @param action implicit action, or {@code null}
	 * @param parameters request parameters map
	 * @param persistence active persistence context
	 * @param uxui active UX/UI profile name
	 * @param pw response writer
	 * @throws Exception when fetch processing fails
	 */
	@SuppressWarnings({"java:S107", "java:S3776", "java:S6541"}) // Long parameter list preserves the existing framework/API contract; complexity OK
	private static void fetch(@Nonnull AbstractWebContext webContext,
			                    @Nonnull User user,
		    					@Nonnull Customer customer,
								@Nullable Bean contextBean,
								@Nonnull Module processModule,
								@Nonnull Document processDocument,
								@Nullable String formBinding,
								@Nullable String source, // the source of a rerender event
								@Nullable String bizId,
								int editIdCounter, // the base number which is incremented to view component IDs for uniqueness
								int createIdCounter, // the base number which is incremented to view component IDs for uniqueness
								@Nullable ImplicitActionName action,
								@Nonnull SortedMap<String, Object> parameters, 
								@Nonnull AbstractPersistence persistence,
								@Nonnull String uxui,
								@Nonnull PrintWriter pw)
	throws Exception {
		final CustomerImpl internalCustomer = (CustomerImpl) customer;
		final Bizlet<Bean> processBizlet = ((DocumentImpl) processDocument).getBizlet(customer);
    	Bean processBean = null;
    	RequestKey key = null;
    	
    	if (formBinding == null) { // top level
	    	if (bizId == null) { // new instance
				// No security check is required as we are at the top of the conversation
				// If the user doesn't have create privilege, it will be stopped in SaveAction.
	    		processBean = processDocument.newInstance(user);

	    		applyNewParameters(customer,
	    							user,
	    							persistence,
	    							processModule,
	    							processDocument,
	    							processBean,
	    							parameters,
	    							uxui);
	    		
	    		if (action == null) { // callbacks not fired after a zoom out on the parent view post
					key = RequestKey.create(processDocument);

					boolean vetoed = internalCustomer.interceptBeforePreExecute(ImplicitActionName.New, processBean, null, webContext);
					if (! vetoed) {
						if (processBizlet != null) {
							if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info(ENTERING_PRE_EXECUTE_WITH_NULL_PARENT, processBizlet.getClass().getName(), ImplicitActionName.New, processBean, webContext);
			    			processBean = processBizlet.preExecute(ImplicitActionName.New, processBean, null, webContext);
								if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info(EXITING_PRE_EXECUTE, processBizlet.getClass().getName(), processBean);
						}
						internalCustomer.interceptAfterPreExecute(ImplicitActionName.New, processBean, null, webContext);
					}
	    		}
	    		else if (source != null) { // rerender event
					key = RequestKey.rerender(processDocument);

					boolean vetoed = internalCustomer.interceptBeforePreRerender(source, processBean, webContext);
					if (! vetoed) {
						if (processBizlet != null) {
							if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info(ENTERING_PRE_RERENDER, processBizlet.getClass().getName(), source, processBean, webContext);
			    			processBizlet.preRerender(source, processBean, webContext);
								if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info(EXITING_PRE_RERENDER, processBizlet.getClass().getName(), processBean);
						}
						internalCustomer.interceptAfterPreRerender(source, processBean, webContext);
					}
	    		}
	    	}
	    	else { // persisted instance (or a zoomout)
	    		// resolve the bean under edit
	    		try {
	    			processBean = WebUtil.findReferencedBean(processDocument, bizId, persistence, contextBean, webContext);
	    		}
	    		catch (NoResultsException e) {
		    		// if we have no process bean, this mean it ain't persisted yet, its a zoomOut.
		    		// We're at the top level, so just let the process bean be the contextBean
	    			if (contextBean == null) {
	    	    		// We got nothing! Either the bean has been deleted, or the user doesn't have read access on this
	    				throw e;
	    			}
	    			processBean = contextBean;
	    		}

	    		if (action == null) { // callbacks not fired after a zoom out on the parent view post
					key = RequestKey.edit(processDocument);

					boolean vetoed = internalCustomer.interceptBeforePreExecute(ImplicitActionName.Edit, processBean, null, webContext);
					if (! vetoed) {
						if (processBizlet != null) {
							if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info(ENTERING_PRE_EXECUTE_WITH_NULL_PARENT, processBizlet.getClass().getName(), ImplicitActionName.Edit, processBean, webContext);
			    			processBean = processBizlet.preExecute(ImplicitActionName.Edit, processBean, null, webContext);
								if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info(EXITING_PRE_EXECUTE, processBizlet.getClass().getName(), processBean);
						}
						internalCustomer.interceptAfterPreExecute(ImplicitActionName.Edit, processBean, null, webContext);
					}
	    		}
	    		else if (source != null) { // rerender event
					key = RequestKey.rerender(processDocument);

					boolean vetoed = internalCustomer.interceptBeforePreRerender(source, processBean, webContext);
					if (! vetoed) {
						if (processBizlet != null) {
							if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info(ENTERING_PRE_RERENDER, processBizlet.getClass().getName(), source, processBean, webContext);
			    			processBizlet.preRerender(source, processBean, webContext);
								if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info(EXITING_PRE_RERENDER, processBizlet.getClass().getName(), processBean);
						}
						internalCustomer.interceptAfterPreRerender(source, processBean, webContext);
					}
	    		}
	    	}
    	}
    	else { // sub form
    		// processRequest() only resolves a form binding against the conversation's bean
    		if (contextBean == null) {
    			throw new IllegalStateException("No context bean for the sub form with binding " + formBinding);
    		}
    		Object referenceValue = BindUtil.get(contextBean, formBinding);

			// Find the parent bean
			Bean parentBean = contextBean;
			String parentBinding = formBinding;

			// Remove the last component from the binding to get the parent binding
			int lastDotIndex = parentBinding.lastIndexOf('.');
			if (lastDotIndex >= 0) {
				parentBinding = parentBinding.substring(0, lastDotIndex);
				parentBean = (Bean) BindUtil.get(contextBean, parentBinding);
			}

    		if (bizId == null) { // new instance
    			Module contextModule = customer.getModule(contextBean.getBizModule());
    			Document contextDocument = contextModule.getDocument(customer, contextBean.getBizDocument());
    			TargetMetaData target = BindUtil.getMetaDataForBinding(customer, contextModule, contextDocument, formBinding);
        		Attribute targetRelation = target.getAttribute();

            	// check for create privilege if the collection is persistent and the collection document is persistent
            	if ((targetRelation != null) && targetRelation.isPersistent() && // collection is persistent
            			processDocument.isPersistable() &&  // collection document is persistent
    	    			(! user.canCreateDocument(processDocument))) {
    				throw new SecurityException("create this data", user.getName());
    			}

    			processBean = processDocument.newInstance(user);
	    		
	    		applyNewParameters(customer,
	    							user,
	    							persistence,
	    							processModule,
	    							processDocument,
	    							processBean,
	    							parameters,
	    							uxui);

	    		// call preExecute()
	    		if (action == null) { // callbacks not fired after a zoom out on the parent view post
					key = RequestKey.create(processDocument);

					boolean vetoed = internalCustomer.interceptBeforePreExecute(ImplicitActionName.Add, processBean, parentBean, webContext);
					if (! vetoed) {
						if (processBizlet != null) {
							if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info(ENTERING_PRE_EXECUTE, processBizlet.getClass().getName(), ImplicitActionName.Add, processBean, parentBean, webContext);
			    			processBean = processBizlet.preExecute(ImplicitActionName.Add, processBean, parentBean, webContext);
								if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info(EXITING_PRE_EXECUTE, processBizlet.getClass().getName(), processBean);
						}
						internalCustomer.interceptAfterPreExecute(ImplicitActionName.Add, processBean, parentBean, webContext);

			    		// add the newInstance to the context bean after preExecute
			    		if (referenceValue instanceof List<?>) {
			    			BindUtil.addElementToCollection(contextBean, formBinding, processBean);
			    		}
			    		else {
			    			BindUtil.setAssociation(contextBean, formBinding, processBean);
			    		}
					}
	    		}
	    		else if (source != null) { // rerender event
					key = RequestKey.rerender(processDocument);

					boolean vetoed = internalCustomer.interceptBeforePreRerender(source, processBean, webContext);
					if (! vetoed) {
			    		// add the newInstance to the context bean before preRerender
			    		if (referenceValue instanceof List<?>) {
			    			BindUtil.addElementToCollection(contextBean, formBinding, processBean);
			    		}
			    		else {
			    			BindUtil.setAssociation(contextBean, formBinding, processBean);
			    		}

			    		if (processBizlet != null) {
							if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info(ENTERING_PRE_RERENDER, processBizlet.getClass().getName(), source, processBean, webContext);
			    			processBizlet.preRerender(source, processBean, webContext);
								if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info(EXITING_PRE_RERENDER, processBizlet.getClass().getName(), processBean);
						}
						internalCustomer.interceptAfterPreRerender(source, processBean, webContext);
					}
	    		}
	    		else {
					key = RequestKey.create(processDocument);

					// add the newInstance to the context bean
		    		if (referenceValue instanceof List<?>) {
		    			BindUtil.addElementToCollection(contextBean, formBinding, processBean);
		    		}
		    		else {
		    			BindUtil.setAssociation(contextBean, formBinding, processBean);
		    		}
	    		}
    		}
    		else {
    			// We can't check for update privilege here as we don't know if the zoom in is read-only or not.
    			// Its up to the app coder to disable the UI if appropriate.

    			if (referenceValue instanceof List<?>) {
    				processBean = BindUtil.getElementInCollection(contextBean, formBinding, bizId);
    			}
    			else {
    				processBean = (Bean) referenceValue;
    			}
    			if (processBean == null) { // should never happen
    				throw new ServletException("processBean is null");
    			}
    			
	    		if (action == null) { // callbacks not fired after a zoom out on the parent view post
					key = RequestKey.edit(processDocument);

					boolean vetoed = internalCustomer.interceptBeforePreExecute(ImplicitActionName.Edit, processBean, parentBean, webContext);
					if (! vetoed) {
						if (processBizlet != null) {
							if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info(ENTERING_PRE_EXECUTE, processBizlet.getClass().getName(), ImplicitActionName.Edit, processBean, parentBean, webContext);
			    			processBean = processBizlet.preExecute(ImplicitActionName.Edit, processBean, parentBean, webContext);
								if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info(EXITING_PRE_EXECUTE, processBizlet.getClass().getName(), processBean);
						}
						internalCustomer.interceptAfterPreExecute(ImplicitActionName.Edit, processBean, parentBean, webContext);
					}
	    		}
	    		else if (source != null) { // rerender event
					key = RequestKey.rerender(processDocument);

					boolean vetoed = internalCustomer.interceptBeforePreRerender(source, processBean, webContext);
					if (! vetoed) {
		    			if (processBizlet != null) {
							if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info(ENTERING_PRE_RERENDER, processBizlet.getClass().getName(), source, processBean, webContext);
			    			processBizlet.preRerender(source, processBean, webContext);
								if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info(EXITING_PRE_RERENDER, processBizlet.getClass().getName(), processBean);
		    			}
						internalCustomer.interceptAfterPreRerender(source, processBean, webContext);
					}
	    		}
    		}
    	}

		@SuppressWarnings("null") // bizlet preExecute() is application code
		boolean processBeanMissing = (processBean == null);
		if (processBeanMissing) { // should never happen
			throw new ServletException("processBean is null");
		}

    	try {
			StringBuilder message = new StringBuilder(256);
	    	message.append("{\"response\":{\"status\":0,\"startRow\":0,\"endRow\":0,\"totalRows\":1,\"data\":[");
			ViewJSONManipulator manipulator = newManipulator(user, 
																processModule, 
																processDocument, 
																processDocument.getView(uxui, 
																							customer, 
																							processBean.isCreated() ? 
																								ViewType.edit.toString() : 
																								ViewType.create.toString()),
																uxui,
																processBean,
																editIdCounter,
																createIdCounter,
																false);
			manipulator.visit();

			webContext.setCurrentBean((formBinding == null) ? processBean : ((contextBean == null) ? processBean : contextBean));
			message.append(manipulator.toJSON(webContext, null));
			message.append("]}}");
			// append in one atomic operation so that if an error is thrown, the response isn't half-sent
			Util.chunkCharsToWriter(message, pw);
    	}
		finally {
			try {
				postRender(internalCustomer, processBizlet, processBean, webContext);
			}
			finally {
				// lastly put the conversation in the cache, after the response is sent
				// and all lazy loading of domain objects has been realised
				StateUtil.commitAndCacheConversation(webContext);

				if (key != null) {
					Monitoring.measure(key);
				}
			}
		}
    }
    
	/**
	 * Collects request parameters, removing system keys and normalising values.
	 *
	 * @param request inbound HTTP request
	 * @return sorted map of normalised parameters
	 */
    public static @Nonnull SortedMap<String, Object> collectRequestParameters(@Nonnull HttpServletRequest request) {
    	SortedMap<String, Object> result = new TreeMap<>();
		java.util.Enumeration<String> names = request.getParameterNames();
		while (names.hasMoreElements()) {
			String name = names.nextElement();
			if (SmartClientListServlet.ISC_META_DATA_PREFIX.equals(name) || 
					SmartClientListServlet.ISC_DATA_FORMAT.equals(name)) {
				continue;
			}
			String value = request.getParameter(name);
			if (name.charAt(0) != '_') {
				// no '.' allowed in smart client field names
				name = BindUtil.unsanitiseBinding(name);
				
				// "null" can be sent by Smart Client
				if (value != null) {
					if (value.isEmpty() || "null".equals(value)) {
						value = null;
					}
				}
				result.put(name, value);
			}
		}
		return result;
    }

	/**
	 * Applies declared view parameters to a new backing bean instance.
	 *
	 * @param customer active customer metadata
	 * @param user active user
	 * @param persistence active persistence context
	 * @param processModule backing bean module
	 * @param processDocument backing bean document
	 * @param processBean backing bean instance
	 * @param parameters request parameters to apply
	 * @param uxui UX/UI profile used to resolve the view
	 * @throws Exception when parameter conversion or binding fails
	 */
    @SuppressWarnings({"java:S107", "java:S3776"}) // Long parameter list preserves the existing framework/API contract; complexity OK.
    public static void applyNewParameters(@Nonnull Customer customer, 
	    									@Nonnull User user, 
	    									@Nonnull AbstractPersistence persistence, 
	    									@Nonnull Module processModule,
	    									@Nonnull Document processDocument, 
	    									@Nonnull Bean processBean,
	    									@Nonnull SortedMap<String, Object> parameters,
	    									@Nonnull String uxui)
    throws Exception {
		View view = processDocument.getView(uxui, 
												customer, 
												processBean.isCreated() ? 
													ViewType.edit.toString() : 
													ViewType.create.toString());
		TreeMap<String, String> newParameterNamesToBindings = new TreeMap<>();
		for (ViewParameter parameter : view.getParameters()) {
			newParameterNamesToBindings.put(parameter.getFromBinding(), parameter.getBoundTo());
		}
		
		if (! newParameterNamesToBindings.isEmpty()) { // we have new parameters to apply
			// apply any supplied (and allowed) parameters to the new instance
			for (String parameterBinding : parameters.keySet()) {
				if (newParameterNamesToBindings.containsKey(parameterBinding)) {
	    			Object parameterValue = parameters.get(parameterBinding);
	    			if (parameterValue != null) {
	    	    		TargetMetaData target = BindUtil.getMetaDataForBinding(customer, 
																				processModule, 
																				processDocument, 
																				parameterBinding);
	    				Attribute attribute = target.getAttribute();
	    				if (attribute != null) {
		    				if ((attribute instanceof Association) && (parameterValue instanceof String)) {
		    					// find the existing bean with retrieve
		    					Document referenceDocument = target.getDocument().getRelatedDocument(customer, 
																										attribute.getName());
		    					Bean parameterBean = persistence.retrieve(referenceDocument, 
																			(String) parameterValue);
		    					// NB parameterBean can be null if it wasn't found in the retrieve above
		    					if (parameterBean != null) {
			    					if (! user.canReadBean(parameterBean.getBizId(), 
			    											parameterBean.getBizModule(), 
			    											parameterBean.getBizDocument(), 
			    											parameterBean.getBizCustomer(), 
			    											parameterBean.getBizDataGroupId(),
			    											parameterBean.getBizUserId())) {
			    						throw new SecurityException("this data", user.getName());
			    					}
		    					}
		    					parameterValue = parameterBean;
		    				}
		    				else {
			    				// Determine the type and converter of the parameter
			    				Converter<?> converter = null;
			    	    		Class<?> type = String.class;

								if (attribute instanceof Field) {
									type = attribute.getImplementingType();
				    	    		if (attribute instanceof Enumeration enumeration) {
				    	    			converter = enumeration.getConverter();
									}
				    	    		else if (attribute instanceof ConvertibleField convertible) {
										converter = convertible.getConverterForCustomer(customer);
									}
								}
			    	    		
		    	    			parameterValue = BindUtil.fromString(customer, converter, type, parameterValue.toString());
		    				}
	    				}
	    			}
	    			
	    			// For the new parameters on the target edit view, set the value of the boundTo
	    			String boundTo = newParameterNamesToBindings.get(parameterBinding);
	    			BindUtil.set(processBean, boundTo, parameterValue);
				}
			}
		}
    }
    
	/**
	 * Applies request changes and executes action/rerender/save flows.
	 *
	 * <p>Before the request's values are applied, a custom action or download is refused unless the form view, as
	 * last rendered for the form bean, offers a reachable trigger for it; with a grid binding, unless a reachable link
	 * in that data grid or repeater's row offers it. OK and Save are refused in the same way, by the triggers of a
	 * custom action with that name or class when the form view declares one, and otherwise by the built-in action's.
	 * A push request is not checked. Side effects of a refusal: {@link ActionAvailability} logs a warning, and nothing
	 * is applied or run.
	 *
	 * @param webContext active web conversation context
	 * @param user active user
	 * @param customer active customer metadata
	 * @param formModule module of the form bean
	 * @param formDocument document of the form bean
	 * @param formBean form bean instance
	 * @param processDocument document being processed
	 * @param processBean bean being processed
	 * @param formBinding response binding context
	 * @param gridBinding grid binding context, or {@code null}
	 * @param source rerender source id, or {@code null}
	 * @param implicitAction implicit action, or {@code null}
	 * @param customActionName custom action name, or {@code null}
	 * @param editIdCounter base edit-id counter for generated component ids
	 * @param createIdCounter base create-id counter for generated component ids
	 * @param parameters request parameters map
	 * @param persistence active persistence context
	 * @param uxui active UX/UI profile name
	 * @param pw response writer
	 * @throws ActionUnavailableException when the view offers no reachable trigger for the requested action
	 * @throws Exception when apply processing fails
	 */
	@SuppressWarnings({"java:S107", "java:S3776", "java:S6541"}) // Long parameter list preserves the existing framework/API contract; complexity OK
	private static void apply(@Nonnull AbstractWebContext webContext,
		                        @Nonnull User user,
		    					@Nonnull Customer customer,
								@Nonnull Module formModule,
								@Nonnull Document formDocument,
								@Nonnull Bean formBean,
								@Nonnull Document processDocument,
								@Nonnull Bean processBean,
								@Nullable String formBinding, // the response is in terms of this binding
								@Nullable String gridBinding, // the processing may be in terms of this binding
								@Nullable String source, // the source of a rerender event (if applicable)
								@Nullable ImplicitActionName implicitAction,
								@Nullable String customActionName,
								int editIdCounter, // the base number which is incremented to view component IDs for uniqueness
								int createIdCounter, // the base number which is incremented to view component IDs for uniqueness
								@Nonnull SortedMap<String, Object> parameters, 
								@Nonnull AbstractPersistence persistence,
								@Nonnull String uxui,
								@Nonnull PrintWriter pw)
	throws Exception {
		String mutableCustomActionName = customActionName;
		if (! ServletConstants.PUSH_ACTION_NAME.equals(mutableCustomActionName)) {
			View formView = formDocument.getView(uxui,
															customer,
															formBean.isCreated() ?
																ViewType.edit.toString() :
																ViewType.create.toString());
			// Apply the JSON values
	    	ViewJSONManipulator manipulator = newManipulator(user, 
																formModule, 
																formDocument, 
																formView,
																uxui,
																formBean, 
																editIdCounter,
																createIdCounter,
																true);
			manipulator.visit();

			if (mutableCustomActionName != null) {
				if (gridBinding == null) {
					ActionAvailability.check(user, formDocument, formView, uxui, formBean, mutableCustomActionName);
				}
				else { // a link in a data grid or repeater row, whose action is declared in the row bean's own document's view
					Document rowDocument = customer.getModule(processBean.getBizModule()).getDocument(customer, processBean.getBizDocument());
					// The edit view, where ViewValidator requires a container-column link's action to be declared
					View rowView = rowDocument.getView(uxui, customer, ViewType.edit.toString());
					ActionAvailability.checkRow(user,
													formDocument,
													formView,
													uxui,
													formBean,
													gridBinding,
													rowDocument,
													rowView,
													processBean,
													mutableCustomActionName);
				}
			}
			else if ((implicitAction != null) &&
						(ImplicitActionName.OK.equals(implicitAction) || ImplicitActionName.Save.equals(implicitAction))) {
				// The client requests a custom action whose class is OK or Save by that class, and the request then runs
				// the built-in action (as admin.MonitoringDashboard's Save does), so that custom action's triggers decide.
				// Matches by class only, as ActionAvailability does, so an action merely named OK or Save does not collide
				String implicitActionName = implicitAction.toString();
				boolean custom = false;
				for (Action action : formView.getActions()) {
					if ((action.getImplicitName() == null) && implicitActionName.equals(action.getResourceName())) {
						custom = true;
						break;
					}
				}
				if (custom) {
					ActionAvailability.check(user, formDocument, formView, uxui, formBean, implicitActionName);
				}
				else {
					ActionAvailability.check(user, formDocument, formView, uxui, formBean, implicitAction);
				}
			}

			manipulator.applyJSON((String) parameters.get("bean"), persistence, webContext);
		}
		else {
			mutableCustomActionName = null;
		}
		
		final Bizlet<Bean> processBizlet = ((DocumentImpl) processDocument).getBizlet(customer);
		final CustomerImpl internalCustomer = (CustomerImpl) customer;
		Bean processedBean = processBean;
		
		// if we need to redirect once the XHR response is received by the browser, this will be not null
		String redirectUrl = null;
		RequestKey key = null;
		
		if (implicitAction == null) { // not an implicit action
			if (mutableCustomActionName != null) { // a custom action
				if (! user.canExecuteAction(processDocument, mutableCustomActionName)) {
					throw new SecurityException(mutableCustomActionName, user.getName());
				}
	
				// execute an action
				ServerSideAction<Bean> serverSideAction = null;
				DownloadAction<Bean> downloadAction = null;
				try {
					serverSideAction = processDocument.getServerSideAction(customer, mutableCustomActionName, true);
				}
				catch (@SuppressWarnings("unused") MetaDataException | ClassCastException e) {
					try {
						downloadAction = processDocument.getDownloadAction(customer, mutableCustomActionName, true);
					}
					catch (@SuppressWarnings("unused") MetaDataException | ClassCastException e1) {
						throw new MetaDataException("Could not find " + mutableCustomActionName + " in document " + 
														processDocument.getName() + " as a server-side action or a download action");
					}
				}
				if (downloadAction != null) { // download action
					downloadAction.prepare(processedBean, webContext);
					String processBizId = processBean.getBizId();
					((ViewWebContext) webContext).recordPreparedDownload(mutableCustomActionName,
															processDocument.getOwningModuleName(), processDocument.getName(),
															formBinding, gridBinding, processBizId);
					redirectUrl = WebUtil.getDownloadActionUrl(mutableCustomActionName,
																processDocument.getOwningModuleName(),
																processDocument.getName(),
																webContext.getWebId(),
																formBinding,
																gridBinding,
																processBizId);
				}
				else if (serverSideAction != null) { // server-side action
					key = RequestKey.action(processDocument, mutableCustomActionName);

					boolean vetoed = internalCustomer.interceptBeforeServerSideAction(processDocument,
																						mutableCustomActionName,
																						processedBean, 
																						webContext);
					if (! vetoed) {
						ServerSideActionResult<Bean> result = serverSideAction.execute(processedBean, webContext);
						internalCustomer.interceptAfterServerSideAction(processDocument,
																			mutableCustomActionName,
																			result, 
																			webContext);
						processedBean = result.getBean();
					}
				}
			}
			else if (source != null) { // rerender event
				key = RequestKey.rerender(processDocument);

				boolean vetoed = internalCustomer.interceptBeforePreRerender(source, processedBean, webContext);
				if (! vetoed) {
					if (processBizlet != null) {
						if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info(ENTERING_PRE_RERENDER, processBizlet.getClass().getName(), source, processedBean, webContext);
						processBizlet.preRerender(source, processedBean, webContext);
						if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info(EXITING_PRE_RERENDER, processBizlet.getClass().getName(), processedBean);
					}
					internalCustomer.interceptAfterPreRerender(source, processedBean, webContext);
				}
			}
		}
		else { // an implicit action
			LOGGER.info("PRE-EXECUTE on {}", implicitAction);
			
			key = RequestKey.action(processDocument, implicitAction.toString());

			// Process pre-execute
			boolean vetoed = internalCustomer.interceptBeforePreExecute(implicitAction, processedBean, null, webContext);
			if (! vetoed) {
				if (processBizlet != null) {
					if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info(ENTERING_PRE_EXECUTE_WITH_NULL_PARENT, processBizlet.getClass().getName(), implicitAction, processedBean, webContext);
					processedBean = processBizlet.preExecute(implicitAction, processedBean, null, webContext);
					if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info(EXITING_PRE_EXECUTE, processBizlet.getClass().getName(), processedBean);
				}
				internalCustomer.interceptAfterPreExecute(implicitAction, processedBean, null, webContext);
			}

			// We are zooming out, so run the required validation and security checks
			if (ImplicitActionName.ZoomOut.equals(implicitAction)) {
				key = RequestKey.zoomOut(processDocument);

				// We cannot do security tests at this point because
				// ZoomOut is the only way out of the UI.
				// Create privilege is checked at instantiation time - on the zoom in operation

				ValidationUtil.validateBeanAgainstDocument(processDocument, processedBean);
				if (processBizlet != null) {
					ValidationUtil.validateBeanAgainstBizlet(processBizlet, processedBean);
				}
			}
			
			// We are saving, so run security checks and save the bean
			if ((formBinding == null) && (gridBinding == null) && // top level
					(ImplicitActionName.OK.equals(implicitAction) || ImplicitActionName.Save.equals(implicitAction)) && // Save or OK pressed
					(processedBean instanceof PersistentBean persistentBean)) { // we have a persistent bean to apply
				key = RequestKey.save(processDocument);
				
				if (processedBean.isNotPersisted() && (! user.canCreateDocument(processDocument))) {
					throw new SecurityException("create this data", user.getName());
				}
				else if (processedBean.isPersisted() && (! user.canUpdateDocument(processDocument))) {
					throw new SecurityException("update this data", user.getName());
				}
				processedBean = persistence.save(processDocument, persistentBean);
			}
		}
		
		Bean beanToRender = formBean;
		
		// Set the processed bean value back into the list, if we have a grid binding
		if (gridBinding != null) {
			@SuppressWarnings("unchecked")
			List<Bean> gridList = (List<Bean>) BindUtil.get(formBean, gridBinding);
			if (gridList != null) { // should always happen
				int processedIndex = gridList.indexOf(processedBean);
				if (processedIndex < 0) { // new not in the list
					// look for old bean and replace it with the new
					int processIndex = gridList.indexOf(processBean);
					if (processIndex >= 0) { // found old bean
						gridList.set(processIndex, processedBean);
					}
				}
			}
		}
		else {
			// If we are at the top level, 
			// then processBean, formBean and contextBean are all the same
			// Ensure that we update the webContext bean as 
			// it may have changed reference in the processing above
			if (formBinding == null) { // top level
				webContext.setCurrentBean(processedBean);
			}
			
			// The processBean may have changed reference in the processing above, 
			// so use it to render out the response.
			beanToRender = processedBean; 
		}
		
		View renderView = formDocument.getView(uxui, 
												customer, 
												beanToRender.isCreated() ? 
													ViewType.edit.toString() : 
													ViewType.create.toString());
		pumpOutResponse(webContext,
							user,
							internalCustomer,
							formModule,
							formDocument,
							renderView,
							uxui,
							beanToRender,
							processBizlet,
							editIdCounter,
							createIdCounter,
							redirectUrl,
							pw);
		
		if (key != null) {
			Monitoring.measure(key);
		}
	}

	/**
	 * Adds a new element to the collection or inverse of an inline data grid and writes the form's response,
	 * as PrimeFaces' AddAction does.
	 *
	 * <p>The posted form values are applied first. The element is then created and added by
	 * {@link WebUtil#addNewElement}, with the form bean as the parent. The response renders the form bean, whose grid
	 * then holds the new row with its bizId; when an interceptor vetoes the add, the response is written without it.
	 * The request is not checked by {@link ActionAvailability}.
	 *
	 * <p>Side effects: applies the posted values to the conversation's beans, runs the element's bizlet and the
	 * interceptors, adds the element to the form bean's graph, writes the response to {@code pw} and records a
	 * monitoring measurement for the element document.
	 *
	 * @param webContext the conversation's web context; must not be {@code null}
	 * @param user the requesting user; must not be {@code null}
	 * @param customer the user's customer; must not be {@code null}
	 * @param formModule the module of the form document; must not be {@code null}
	 * @param formDocument the document of the form holding the data grid; must not be {@code null}
	 * @param formBean the bean of the form holding the data grid; must not be {@code null}
	 * @param gridBinding the data grid's binding, relative to the form bean; must not be {@code null}
	 * @param editIdCounter base edit-id counter for generated component ids
	 * @param createIdCounter base create-id counter for generated component ids
	 * @param parameters request parameters, with the form values under "bean"; must not be {@code null}
	 * @param persistence the request's persistence; must not be {@code null}
	 * @param uxui the request's UX/UI name; must not be {@code null}
	 * @param pw the response writer; must not be {@code null}
	 * @throws IllegalStateException if {@code gridBinding} does not resolve to a relation
	 * @throws SecurityException if the relation and its document are persistent and the user cannot create that document
	 * @throws Exception if applying the values, the bizlet, an interceptor or rendering fails
	 */
	@SuppressWarnings("java:S107") // Long parameter list matches the other request handlers here
	private static void add(@Nonnull AbstractWebContext webContext,
								@Nonnull User user,
								@Nonnull Customer customer,
								@Nonnull Module formModule,
								@Nonnull Document formDocument,
								@Nonnull Bean formBean,
								@Nonnull String gridBinding,
								int editIdCounter,
								int createIdCounter,
								@Nonnull SortedMap<String, Object> parameters,
								@Nonnull AbstractPersistence persistence,
								@Nonnull String uxui,
								@Nonnull PrintWriter pw)
	throws Exception {
		// Apply the JSON values
		View formView = formDocument.getView(uxui,
												customer,
												formBean.isCreated() ?
													ViewType.edit.toString() :
													ViewType.create.toString());
		ViewJSONManipulator manipulator = newManipulator(user,
															formModule,
															formDocument,
															formView,
															uxui,
															formBean,
															editIdCounter,
															createIdCounter,
															true);
		manipulator.visit();
		manipulator.applyJSON((String) parameters.get("bean"), persistence, webContext);

		Bean element = WebUtil.addNewElement(user, formBean, gridBinding, formBean, webContext);

		pumpOutResponse(webContext,
							user,
							(CustomerImpl) customer,
							formModule,
							formDocument,
							formView,
							uxui,
							formBean,
							((DocumentImpl) formDocument).getBizlet(customer),
							editIdCounter,
							createIdCounter,
							null,
							pw);

		if (element != null) {
			Module elementModule = customer.getModule(element.getBizModule());
			Monitoring.measure(RequestKey.create(elementModule.getDocument(customer, element.getBizDocument())));
		}
	}

	/**
	 * Writes a successful SmartClient response payload for the current form state.
	 *
	 * <p>The current request is first unmarked as able to ask, so a question asked while rendering
	 * throws {@link IllegalStateException} (see {@link org.skyve.dialog.Dialogs#ask(org.skyve.dialog.Question)}).
	 *
	 * @param webContext active web conversation context
	 * @param user active user
	 * @param internalCustomer internal customer metadata implementation
	 * @param formModule form module
	 * @param formDocument form document
	 * @param formView form view metadata
	 * @param uxui active UX/UI profile name
	 * @param formBean form bean to render
	 * @param formBizlet form bizlet, or {@code null}
	 * @param editIdCounter base edit-id counter for generated component ids
	 * @param createIdCounter base create-id counter for generated component ids
	 * @param redirectUrl redirect URL for client follow-up, or {@code null}
	 * @param pw response writer
	 * @throws Exception when response rendering fails
	 */
	@SuppressWarnings("java:S107") // Long parameter list preserves the existing framework/API contract.
	private static void pumpOutResponse(@Nonnull AbstractWebContext webContext,
		                                    @Nonnull User user,
		                                    @Nonnull CustomerImpl internalCustomer,
											@Nonnull Module formModule,
											@Nonnull Document formDocument,
											@Nonnull View formView,
											@Nonnull String uxui,
											@Nonnull Bean formBean,
											@Nullable Bizlet<Bean> formBizlet,
											int editIdCounter, // the base number which is incremented to view component IDs for uniqueness
											int createIdCounter, // the base number which is incremented to view component IDs for uniqueness
											@Nullable String redirectUrl,
											@Nonnull PrintWriter pw) 
	throws Exception  {
		// The operation is complete, so rendering the response cannot ask a question:
		// the conversation is committed after rendering, so a rerun would apply the changes twice
		DialogsProtocol.unmarkAskable();

		StringBuilder result = new StringBuilder(256);
		// Need to make a new JSON manipulator here to visit the view for the response
		// as conditions may have changed since applying changes to the bean
		ViewJSONManipulator manipulator = newManipulator(user, 
															formModule, 
															formDocument, 
															formView,
															uxui,
															formBean,
															editIdCounter,
															createIdCounter,
															false);
		manipulator.visit();

		try {
			result.append("{\"response\":{\"status\":0,\"data\":");
			result.append(manipulator.toJSON(webContext, redirectUrl));
			result.append("}}");

			// append in one atomic operation so that if an error is thrown, the response isn't half-sent
			Util.chunkCharsToWriter(result, pw);
		}
		finally {
			try {
				postRender(internalCustomer, formBizlet, formBean, webContext);
			}
			finally {
				// lastly put the conversation in the cache, after the response is sent
				// and all lazy loading of domain objects has been realised
				StateUtil.commitAndCacheConversation(webContext);
			}
		}
	}
	
	/**
	 * Removes a persistent bean and writes a successful delete response.
	 * As in save, a bean that is not persisted is only taken through pre-execute and post-render.
	 *
	 * @param webContext active web conversation context
	 * @param user active user
	 * @param customer active customer metadata
	 * @param processDocument document from which the bean is deleted
	 * @param bean bean requested for deletion, or {@code null} when there is no conversation bean, so nothing to delete
	 * @param bizlet document bizlet, or {@code null}
	 * @param persistence active persistence context
	 * @param pw response writer
	 * @throws Exception when delete processing fails
	 */
	@SuppressWarnings("java:S107") // Long parameter list preserves the existing framework/API contract.
	private static void remove(@Nonnull AbstractWebContext webContext,
								@Nonnull User user,
		                        @Nonnull Customer customer,
								@Nonnull Document processDocument,
								@Nullable Bean bean,
								@Nullable Bizlet<Bean> bizlet,
								@Nonnull AbstractPersistence persistence,
								@Nonnull PrintWriter pw)
	throws Exception {
		// With no bean there is nothing to delete, nor to run the interceptors and bizlet callbacks on
		if (bean == null) {
			pw.append("{\"response\":{\"status\":0}}");
			try {
				Monitoring.measure(RequestKey.delete(processDocument));
			}
			finally {
				StateUtil.commitAndCacheConversation(webContext);
			}
			return;
		}

		// Only a persisted bean is security checked and deleted
		boolean persisted = (bean instanceof PersistentBean) && bean.isPersisted();
		Bean beanToDelete = persisted ? retrieveForDelete(user, processDocument, (PersistentBean) bean, persistence) : bean;
		
		// Run preExecute after the copy is taken, in case we rollback
		LOGGER.info("PRE-EXECUTE on {}", ImplicitActionName.Delete);
		CustomerImpl internalCustomer = (CustomerImpl) customer;
		boolean vetoed = internalCustomer.interceptBeforePreExecute(ImplicitActionName.Delete, 
																		beanToDelete, 
																		null,
																		webContext);
		if (! vetoed) {
			if (bizlet != null) {
				if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info(ENTERING_PRE_EXECUTE_WITH_NULL_PARENT, bizlet.getClass().getName(), ImplicitActionName.Delete, beanToDelete, webContext);
				beanToDelete = bizlet.preExecute(ImplicitActionName.Delete, 
													beanToDelete, 
													null,
													webContext);
				if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info(EXITING_PRE_EXECUTE, bizlet.getClass().getName(), beanToDelete);
			}
			internalCustomer.interceptAfterPreExecute(ImplicitActionName.Delete, 
														beanToDelete, 
														null,
														webContext);
		}
		
		if (persisted) {
			persistence.delete(processDocument, (PersistentBean) beanToDelete);
		}

		pw.append("{\"response\":{\"status\":0}}");

		try {
			postRender(internalCustomer, bizlet, beanToDelete, webContext);
			Monitoring.measure(RequestKey.delete(processDocument));
		}
		finally {
			StateUtil.commitAndCacheConversation(webContext);
		}
	}
	
	/**
	 * Checks that the user can delete a persisted bean and retrieves the latest copy of it to delete.
	 *
	 * @param user active user
	 * @param processDocument document from which the bean is deleted
	 * @param beanToDelete bean requested for deletion
	 * @param persistence active persistence context
	 * @return the latest persisted copy of the bean
	 * @throws SecurityException when the user cannot delete or read the bean
	 * @throws ValidationException when the bean was deleted by someone else
	 * @throws OptimisticLockException when the bean was changed by someone else
	 */
	private static @Nonnull PersistentBean retrieveForDelete(@Nonnull User user,
																@Nonnull Document processDocument,
																@Nonnull PersistentBean beanToDelete,
																@Nonnull AbstractPersistence persistence) {
		if (! user.canDeleteDocument(processDocument)) {
			throw new SecurityException("delete this data", user.getName());
		}
		
		// Ensure that we are working on the latest of everything and no related entities are pointing to old data
		persistence.evictAllCached();
		PersistentBean result = persistence.retrieve(processDocument, beanToDelete.getBizId());

		if (result == null) { // deleted by another user
			throw new ValidationException(new Message("Failed to delete this information as it was already deleted by someone else after you looked at it."));
		}

		if (! user.canReadBean(result.getBizId(), 
								result.getBizModule(), 
								result.getBizDocument(), 
								result.getBizCustomer(), 
								result.getBizDataGroupId(), 
								result.getBizUserId())) {
			throw new SecurityException("read this data", user.getName());
		}
		
		// A persisted bean always has an optimistic lock
		OptimisticLock lock = result.getBizLock();
		if (lock == null) {
			throw new IllegalStateException("Persisted bean " + result.getBizId() + " has no optimistic lock");
		}
		if (! lock.equals(beanToDelete.getBizLock())) {
			throw new OptimisticLockException(user, 
												OperationType.delete, 
												lock);
		}
		
		return result;
	}
	
	/**
	 * Executes post-render interceptors and bizlet callbacks.
	 *
	 * <p>The response has already been written, so a question cannot be asked: the current request is first unmarked
	 * as able to ask, and {@link org.skyve.dialog.Dialogs#ask(org.skyve.dialog.Question)} throws
	 * {@link IllegalStateException} instead.
	 *
	 * @param internalCustomer internal customer metadata implementation
	 * @param bizlet bizlet instance, or {@code null}
	 * @param bean rendered bean
	 * @param webContext active web conversation context
	 * @param <T> rendered bean type
	 */
	private static <T extends Bean> void postRender(@Nonnull CustomerImpl internalCustomer, @Nullable Bizlet<T> bizlet, @Nonnull T bean, @Nonnull AbstractWebContext webContext) {
		DialogsProtocol.unmarkAskable();
		boolean vetoed = internalCustomer.interceptBeforePostRender(bean, webContext);
		if (! vetoed) {
			if (bizlet != null) {
				if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info("Entering {}.postRender: {}, {}", bizlet.getClass().getName(), bean, webContext);
    			bizlet.postRender(bean, webContext);
    			if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info("Exiting {}.postRender: {}, {}", bizlet.getClass().getName(), bean, webContext);
			}
			internalCustomer.interceptAfterPostRender(bean, webContext);
		}
	}
}
