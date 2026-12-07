package org.skyve.impl.web.faces;

import java.io.IOException;
import java.lang.reflect.InvocationTargetException;
import java.util.ArrayList;
import java.util.Collection;
import java.util.Iterator;
import java.util.List;
import java.util.Set;
import java.util.TreeSet;

import org.apache.commons.lang3.Strings;
import org.apache.commons.lang3.exception.ExceptionUtils;
import org.apache.commons.lang3.mutable.MutableBoolean;
import org.omnifaces.config.WebXml;
import org.primefaces.PrimeFaces;
import org.primefaces.component.datatable.DataTable;
import org.skyve.dialog.QuestionException;
import org.skyve.domain.messages.ConversationEndedException;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.MessageException;
import org.skyve.domain.messages.SecurityException;
import org.skyve.domain.messages.SessionEndedException;
import org.skyve.impl.dialog.DialogsProtocol;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.web.WebErrorUtil;
import org.skyve.util.OWASP;
import org.skyve.util.Util;
import org.slf4j.Logger;
import org.skyve.util.logging.SkyveLoggerFactory;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.el.ValueExpression;
import jakarta.faces.application.FacesMessage;
import jakarta.faces.application.FacesMessage.Severity;
import jakarta.faces.component.UIComponent;
import jakarta.faces.component.UIData;
import jakarta.faces.component.UIInput;
import jakarta.faces.component.html.HtmlInputHidden;
import jakarta.faces.component.html.HtmlInputText;
import jakarta.faces.component.visit.VisitCallback;
import jakarta.faces.component.visit.VisitContext;
import jakarta.faces.component.visit.VisitResult;
import jakarta.faces.context.ExternalContext;
import jakarta.faces.context.FacesContext;
import jakarta.servlet.http.HttpServletRequest;

/**
 * Faces Action provides standard exception handling for Faces processing that
 * occurs in the callback() method.
 * The standard faces exception handling just takes care of view expired exceptions.
 * This standard faces exception handling cannot handle exceptions elegantly half way through render response.
 * It will just provide a blank page.
 * 
 * @author mike
 * @param <T> the callback result type produced by this action
 */
public abstract class FacesAction<T> {
    private static final Logger LOGGER = SkyveLoggerFactory.getLogger(FacesAction.class);

	/**
	 * The Faces context attribute that marks a request in which an action asked a question.
	 */
	private static final String QUESTION_ASKED_ATTRIBUTE_NAME = "skyve.questionAsked";

	/**
	 * Executes this action with Skyve-aware exception handling and message propagation.
	 *
	 * <p>When the callback throws, the transaction is set rollback-only. A {@link QuestionException}
	 * anywhere in the cause chain asks the client the question instead of reporting an error: its messages
	 * and rendering are cleared and {@code SKYVE.PF.ask} is queued (see {@link #isQuestionAsked(FacesContext)}).
	 *
	 * @return the result produced by {@link #callback()}, or {@code null} when callback returns {@code null}
	 * @throws SecurityException when the callback raises a security error
	 * @throws SessionEndedException when the user session has ended
	 * @throws ConversationEndedException when the conversation has ended
	 */
	public final @Nullable T execute() {
		T result = null;
		
		FacesContext fc = FacesContext.getCurrentInstance();
		AbstractPersistence persistence = AbstractPersistence.get();
		try {
			try {
				result = callback();
			}
			catch (InvocationTargetException e) {
				throw e.getTargetException();
			}
		}
		// Allow security problems out so they are redirected to the error page
		catch (SecurityException | SessionEndedException | ConversationEndedException e) {
			ExternalContext ec = fc.getExternalContext();
			if (FacesUtil.isAjax((HttpServletRequest) ec.getRequest())) {
				try {
					String errorPageLocation = WebXml.instance().findErrorPageLocation(e);
					ec.redirect(Util.getSkyveContextUrl() + errorPageLocation);
				}
				catch (IOException ioe) {
					WebErrorUtil.logUnexpectedAndGetReference(LOGGER, "Faces security redirect failed", ioe);
				}
			}
			persistence.setRollbackOnly();
			throw e;
		}
		catch (Throwable t) {
			persistence.setRollbackOnly();
			
			QuestionException question = ExceptionUtils.throwableOfType(t, QuestionException.class);
			if (question != null) {
				ask(fc, question);
			}
			else if (t instanceof MessageException me) {
				LOGGER.warn("Faces action failed with message exception.", t);
				TreeSet<String> globalMessageSet = new TreeSet<>();
				for (Message em : me.getMessages()) {
					processFacesMessages(fc, FacesMessage.SEVERITY_ERROR, em, globalMessageSet);
				}

				// Render only field level error messages
				Collection<String> renderIds = fc.getPartialViewContext().getRenderIds();
				renderIds.clear();
				List<String> messageClientIds = new ArrayList<>();
				findAllMessageComponentClientIds(fc.getViewRoot(), messageClientIds);
				renderIds.addAll(messageClientIds);
			}
			else {
				String reference = WebErrorUtil.logUnexpectedAndGetReference(LOGGER, "Faces action failed", t);
				String message = WebErrorUtil.genericMessage(reference);
				FacesMessage msg = new FacesMessage(FacesMessage.SEVERITY_ERROR, message, message);
				fc.addMessage(null, msg);
				// render nothing here since we are only adding a global message
				fc.getPartialViewContext().getRenderIds().clear();
			}
		}
		
		return result;
	}

	/**
	 * Indicates whether an action in the current Faces request has asked a question.
	 *
	 * <p>When it has, the request has been rolled back: its conversation must not be cached, and code that
	 * treats an empty message list as success must not, as the question's messages have been removed. The
	 * client resends the request once the question is answered.
	 *
	 * @param fc	The current Faces context.
	 * @return	{@code true} if {@link #execute()} has asked a question in this request.
	 */
	public static boolean isQuestionAsked(@Nonnull FacesContext fc) {
		return Boolean.TRUE.equals(fc.getAttributes().get(QUESTION_ASKED_ATTRIBUTE_NAME));
	}

	/**
	 * Asks the client a question, so that it can resend its request with the answer.
	 *
	 * <p>Side effects: removes every message queued in this request; clears the partial render ids, so that
	 * nothing is rendered and the client keeps its inputs; marks the request as having asked a question
	 * (see {@link #isQuestionAsked(FacesContext)}); and queues the {@code SKYVE.PF.ask} script. Only the first
	 * question in a request is queued, so that actions run by another action cannot show two dialogs.
	 * The caller must already have set the transaction rollback-only.
	 *
	 * @param fc	The current Faces context.
	 * @param question	The question thrown by the action.
	 */
	private static void ask(@Nonnull FacesContext fc, @Nonnull QuestionException question) {
		Iterator<FacesMessage> messages = fc.getMessages();
		while (messages.hasNext()) {
			messages.next();
			messages.remove();
		}
		fc.getPartialViewContext().getRenderIds().clear();
		if (fc.getAttributes().putIfAbsent(QUESTION_ASKED_ATTRIBUTE_NAME, Boolean.TRUE) == null) {
			PrimeFaces.current().executeScript("SKYVE.PF.ask(" + DialogsProtocol.toJSON(question) + ')');
		}
	}

	/**
	 * If the message is bound, add it globally and add it to all it's bindings.
	 * If the message is not bound, just add it globally.
	 * The approach relies on the template.xhtmls having something like...
	 * 
	 * <p:messages id="messages" globalOnly="true">
	 * 		<p:autoUpdate />
	 * </p:messages>
	 * <p:growl id="growl" globalOnly="true" showDetail="false">
	 * 		<p:autoUpdate />
	 * </p:growl>
	 * 
	 * and
	 * 
	 * <p:message for="<binding>" on each input widget.
	 * Adding messages manually for each type of message display mechanism affords the most flexibility.
	 * 
	 * <p>The Faces message holds the message's sanitised markup (see {@link OWASP#sanitiseMessage(String)}): the
	 * templates' global messages and growl show it unescaped, and a field's message icon shows its text as a tooltip.
	 * 
	 * @param context	The current Faces context.
	 * @param severity	The Faces message severity.
	 * @param message	The Skyve message, with the bindings it is for.
	 * @param globalMessageSet	Used to add only unique/distinct messages across calls
	 */
	@SuppressWarnings("java:S3776") // Complexity OK
	public static void processFacesMessages(@Nonnull FacesContext context,
												@Nonnull Severity severity,
												@Nonnull Message message,
												@Nonnull Set<String> globalMessageSet) {
		String text = OWASP.sanitiseMessage(message.getText());
		FacesMessage msg = new FacesMessage(severity, text, text);
		for (String binding : message.getBindings()) {
			List<UIComponent> components = findComponentsByBinding(context.getViewRoot(), binding);
			for (UIComponent component : components) {
				if (component.isRendered()) {
					context.addMessage(component.getClientId(), msg);
				}
			}

			// find components if this is an indexed compound binding
			// eg dataWidgetBinding[\d*].simpleBinding or dataWidgetBinding[\d*].compound.binding etc
			int lastOpeningSquareBraceIndex = binding.lastIndexOf('[');
			int lastClosingSquareBraceIndex = binding.lastIndexOf(']');
			if ((lastOpeningSquareBraceIndex > 0) && 
					(lastClosingSquareBraceIndex > lastOpeningSquareBraceIndex)) {
				if ((lastClosingSquareBraceIndex < (binding.length() - 1)) && // not the end of the binding expression
						(binding.charAt(lastClosingSquareBraceIndex + 1) == '.')) { // followed by a '.' - eg [100].
					String simpleBinding = binding.substring(lastClosingSquareBraceIndex + 2);
					components = findComponentsByBinding(context.getViewRoot(), simpleBinding);

					// We have an indexed binding match that will probably match a data grid
					for (UIComponent component : components) {
						if (component.isRendered()) {
							// We will set s1:s2:s3 to s1:s2:<index>:s3 so it matches the row in the grid
							String clientId = component.getClientId();
							int lastColonIndex = clientId.lastIndexOf(':');
							if (lastColonIndex > 0) { // it really is a row in a grid
								clientId = String.format("%s:%s%s", 
															clientId.substring(0, lastColonIndex),
															binding.substring(lastOpeningSquareBraceIndex + 1, lastClosingSquareBraceIndex),
															clientId.substring(lastColonIndex));
								context.addMessage(clientId, msg);
							}
						}
					}
				}
			}
		}

		// only add distinct error messages globally
		if (globalMessageSet.add(text)) {
			context.addMessage(null, msg);
		}
	}
	
	/**
	 * Performs the underlying action implementation.
	 *
	 * @return the callback result value
	 * @throws Exception when callback execution fails
	 */
	public abstract @Nullable T callback() throws Exception;
	
	/**
	 * Validates required inputs in the current view and publishes field/global messages for failures.
	 */
    public static boolean validateRequiredFields() {
    	TreeSet<String> globalMessages = new TreeSet<>(); // used for removing duplicate global messages
    	FacesContext fc = FacesContext.getCurrentInstance();
    	boolean valid = validateRequiredFields(fc, fc.getViewRoot(), globalMessages);

    	// If we failed validation, set the renderIds collected for all field messages
    	if (! valid) {
    		Collection<String> renderIds = fc.getPartialViewContext().getRenderIds();
    		renderIds.clear();
    		List<String> messageClientIds = new ArrayList<>();
    		findAllMessageComponentClientIds(fc.getViewRoot(), messageClientIds);
    		renderIds.addAll(messageClientIds);
    	}
    	
    	return valid;
    }
    
	/**
	 * Recursively validates rendered required-input components beneath the supplied component subtree.
	 *
	 * @param fc the active Faces context
	 * @param component the root component to validate
	 * @param globalMessages set used to deduplicate global validation messages
	 * @return {@code true} when no required-field validation failures are found, otherwise {@code false}
	 */
	@SuppressWarnings("java:S3776") // Complexity OK
	private static boolean validateRequiredFields(final @Nonnull FacesContext fc, 
													@Nonnull UIComponent component, 
													final @Nonnull TreeSet<String> globalMessages) {
		boolean result = true;
		
		// only process this component (and it's children) if it was rendered
		if (component.isRendered()) {
			// Skip lazy tables (list grids and list repeaters): their rows are query results, never inputs.
			// Visiting a live scrolling one with 50 or more rows also never ends, as a lazy model's row index
			// wraps at its page size, so every row stays available.
			if ((component instanceof DataTable table) && table.isLazy()) {
				return result;
			}
			// If this is a collection based component, iterate it for any UIInput values
			if (component instanceof UIData data) {
				final MutableBoolean assignedResult = new MutableBoolean(result);
				data.visitTree(VisitContext.createVisitContext(fc), new VisitCallback() {
					@Override
				    public @Nonnull VisitResult visit(@SuppressWarnings("null") @Nonnull VisitContext context,
														@SuppressWarnings("null") @Nonnull UIComponent target) {
				    	if (target instanceof UIInput input) {
							// NB ensure && operator doesn't short circuit by putting the function call as the first argument
							// This way we'll get all validation error messages
							assignedResult.setValue(checkRequiredInput(fc, input, globalMessages) && 
														assignedResult.booleanValue());
				        }

				        return VisitResult.ACCEPT;
				    }
				});
				result = assignedResult.booleanValue();
			}
			else { // just check the required values
				if (component instanceof UIInput input) {
					result = checkRequiredInput(fc, input, globalMessages);
				}

				// iterate the children (if not in a UIData)
				Iterator<UIComponent> kids = component.getFacetsAndChildren();
				while (kids.hasNext()) {
					// NB ensure && operator doesn't short circuit by putting the function call as the first argument
					// This way we'll get all validation error messages
					result = validateRequiredFields(fc, kids.next(), globalMessages) && result;
				}
			}
		}

		return result;
	}

	/**
	 * Validates a single required input and publishes both field-level and distinct global error messages, each the
	 * required message's sanitised markup (see {@link OWASP#sanitiseMessage(String)}), as for other messages.
	 *
	 * @param fc the active Faces context
	 * @param input the input component to validate
	 * @param globalMessages set used to deduplicate global validation messages
	 * @return {@code true} when validation passes for the input, otherwise {@code false}
	 */
	private static boolean checkRequiredInput(@Nonnull FacesContext fc,
												@Nonnull UIInput input,
												@Nonnull TreeSet<String> globalMessages) {
		String message = input.getRequiredMessage();
		if (Util.processStringValue(message) != null) {
			Object value = input.getValue();
			if ((value == null) || ((value instanceof String string) && string.trim().isEmpty())) {
				String markup = OWASP.sanitiseMessage(message);
				FacesMessage msg = new FacesMessage(FacesMessage.SEVERITY_ERROR, markup, markup);
				// Catch hiddens - contentImage, contentLink, slider
				if (input instanceof HtmlInputHidden hidden) {
					fc.addMessage(hidden.getParent().getClientId(), msg);
				}
				// Catch text fields with display none - geometryMap
				else if ((input instanceof HtmlInputText text) && Strings.CS.contains(text.getStyle(), "display:none")) {
					fc.addMessage(text.getParent().getClientId(), msg);
				}
				else {
					fc.addMessage(input.getClientId(), msg);
				}
				
				// Add distinct global messages
				if (globalMessages.add(markup)) {
					fc.addMessage(null, msg);
				}
				
				return false;
			}
		}
		
		return true;
	}

	/**
	 * Performs a depth-first search for a component id within the supplied component subtree.
	 *
	 * @param base the root component to search
	 * @param id the component id to find
	 * @return the matching component, or {@code null} when no match exists
	 */
	public static @Nullable UIComponent findComponentById(@Nonnull UIComponent base, @Nonnull String id) {
		if (id.equals(base.getId())) {
			return base;
		}
		
		UIComponent kid = null;
		UIComponent result = null;
		Iterator<UIComponent> kids = base.getFacetsAndChildren();
		while (kids.hasNext()) {
			kid = kids.next();
			if (id.equals(kid.getId())) {
				result = kid;
				break;
			}
			result = findComponentById(kid, id);
			if (result != null) {
				break;
			}
		}
		
		return result;
	}

	/**
	 * Finds all components whose value expression resolves to the supplied binding or its simple trailing segment.
	 *
	 * @param base the root component to search
	 * @param binding the binding expression to match
	 * @return matching components in traversal order
	 */
	private static @Nonnull List<UIComponent> findComponentsByBinding(@Nonnull UIComponent base, @Nonnull String binding) {
		List<UIComponent> result = new ArrayList<>();
		findComponentsByBinding(base, binding, result);

		// check the last part of a compound binding
		// eg compound.binding
		if (result.isEmpty()) {
			int lastDotIndex = binding.lastIndexOf('.');
			if (lastDotIndex > 0) { // compound binding
				// This is the simple binding prepended with a dot (in case we have some compound bindings in the UI)
				String dotSimpleBinding = binding.substring(lastDotIndex);
				findComponentsByBinding(base, dotSimpleBinding, result);
			}
		}
		
		return result;
	}

	/**
	 * Accumulates components whose value expressions end with the supplied binding token.
	 *
	 * @param base the current component in traversal
	 * @param binding the binding expression to match
	 * @param result accumulator for matching components
	 */
	private static void findComponentsByBinding(@Nonnull UIComponent base, @Nonnull String binding, @Nonnull List<UIComponent> result) {
		ValueExpression ve = base.getValueExpression("value");
		if (ve != null) {
			String expression = ve.getExpressionString();
			int bindingIndex = expression.indexOf(binding);
			// found a match if binding is at the end of the expression (minus the last "}" or minus the last "']}" or minus the last "}']}")
			if (bindingIndex > 0) { // found a match somewhere
				int endBindingIndex = bindingIndex + binding.length();
				int expressionLength = expression.length();
				if ((endBindingIndex == expressionLength - 1) || // "}" standard expression
						(endBindingIndex == expressionLength - 3) || // "']}" BeanMapAdapter binding expression
						(endBindingIndex == expressionLength - 4)) { // "}']} BeanMapAdapter binding replacement expression
					result.add(base);
				}
			}
		}

		Iterator<UIComponent> kids = base.getFacetsAndChildren();
		while (kids.hasNext()) {
			findComponentsByBinding(kids.next(), binding, result);
		}
	}
	
	/**
	 * Collects client ids for rendered PrimeFaces message components, expanding per-row ids for data-grid messages.
	 *
	 * @param component the current component in traversal
	 * @param messageClientIds accumulator for discovered client ids
	 */
	@SuppressWarnings("java:S3776") // Complexity OK
	private static void findAllMessageComponentClientIds(@Nonnull UIComponent component, @Nonnull List<String> messageClientIds) {
		if (component.isRendered()) {
			if (component instanceof org.primefaces.component.message.Message) {
				// Determine if this Message is in a data grid
				String clientId = component.getClientId();
				int gridSize = 0;
				int lastColonIndex = clientId.lastIndexOf(':'); // positive if namespaced
				if (lastColonIndex > 0) { // namespaced clientId - could be a datagrid parent
					UIComponent parent = component.getParent();
					while (parent != null) {
						// Although PF DataTables implement both listGrids and dataGrids in PF,
						// only dataGrids have Message components in their columns.
						if (parent instanceof DataTable dataTable) {
							// Work out how many rows are in the data grid and set update strings appropriately
							List<?> value = (List<?>) dataTable.getValue();
							if (value != null) {
								gridSize = value.size();
							}
							else {
				            	LOGGER.warn("FacesAction.findAllMessageComponentClientIds: ClientID {} points to a data grid that has a data table value of null", clientId);
							}
							break;
						}
						parent = parent.getParent();
					}
				}
				if (gridSize > 0) {
					for (int i = 0; i < gridSize; i++) {
						StringBuilder sb = new StringBuilder(clientId);
						sb.insert(lastColonIndex, i);
						sb.insert(lastColonIndex, ':');
						messageClientIds.add(sb.toString());
					}
				}
				else {
					messageClientIds.add(clientId);
				}
			}
			Iterator<UIComponent> kids = component.getFacetsAndChildren();
			while (kids.hasNext()) {
				findAllMessageComponentClientIds(kids.next(), messageClientIds);
			}
		}
	}
}
