package org.skyve.impl.web.service.agent;

import java.math.BigDecimal;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.UUID;

import org.skyve.EXT;
import org.skyve.domain.Bean;
import org.skyve.domain.PersistentBean;
import org.skyve.domain.app.AppConstants;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.NoResultsException;
import org.skyve.domain.messages.OptimisticLockException;
import org.skyve.domain.messages.OptimisticLockException.OperationType;
import org.skyve.domain.messages.SecurityException;
import org.skyve.domain.messages.ValidationException;
import org.skyve.domain.types.Decimal;
import org.skyve.domain.types.OptimisticLock;
import org.skyve.impl.agent.AgentTokens;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.metadata.view.ActionAvailability;
import org.skyve.impl.metadata.view.ViewGuard;
import org.skyve.impl.metadata.view.ViewGuard.Field;
import org.skyve.impl.metadata.view.ViewGuard.Refusal;
import org.skyve.impl.metadata.view.event.EventAction;
import org.skyve.impl.metadata.view.event.RerenderEventAction;
import org.skyve.impl.metadata.view.event.ServerSideActionEventAction;
import org.skyve.impl.metadata.view.widget.bound.input.Combo;
import org.skyve.impl.metadata.view.widget.bound.input.InputWidget;
import org.skyve.impl.metadata.view.widget.bound.input.LookupDescription;
import org.skyve.impl.metadata.view.widget.bound.input.LookupDescriptionColumn;
import org.skyve.impl.metadata.view.widget.bound.input.Radio;
import org.skyve.impl.metadata.view.widget.bound.input.Slider;
import org.skyve.impl.metadata.view.widget.bound.input.Spinner;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.web.WebUtil;
import org.skyve.impl.web.service.agent.AgentQuery.Column;
import org.skyve.impl.web.service.agent.AgentWebContext.PendingConfirmation;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.controller.ImplicitActionName;
import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.model.Attribute.Sensitivity;
import org.skyve.metadata.model.document.Bizlet;
import org.skyve.metadata.model.document.Bizlet.DomainValue;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.document.DomainType;
import org.skyve.metadata.model.document.Reference;
import org.skyve.metadata.model.document.Relation;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.query.MetaDataQueryDefinition;
import org.skyve.metadata.user.User;
import org.skyve.metadata.user.UserAccess;
import org.skyve.metadata.view.Action;
import org.skyve.metadata.view.View;
import org.skyve.metadata.view.View.ViewType;
import org.skyve.metadata.view.model.list.Filter;
import org.skyve.metadata.view.model.list.ListModel;
import org.skyve.metadata.view.model.list.Page;
import org.skyve.util.Binder.TargetMetaData;
import org.skyve.util.OWASP;
import org.skyve.util.Util;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Runs typed operations on one agent conversation, through the views the user would be shown, as the SmartClient edit
 * servlet runs the browser's requests: open, observe, set, get, action, find, save and delete.
 *
 * <p>Every operation works on the conversation's current bean and its view for the UX/UI {@value #AGENT_UX_UI} (the
 * create view for a new bean, else the edit view), which no router names yet, so that the generic view is used unless
 * an application has an {@code agent} view. Every operation first checks that the user may open the bean's document in
 * some UX/UI and access it, as the edit servlet checks on every request; {@code admin.AgentToken} is never opened, so
 * that an agent cannot issue or read tokens. {@code set} and {@code get} are guarded by {@link ViewGuard}, and a binding
 * to a {@code secret} attribute is answered as not on the view; a value must be one the widget offers (a lookup's
 * records, a combo's or radio group's domain values, a spinner's or slider's range). {@code action}, {@code save} and
 * {@code delete} need a toolbar action, button or link the user can use ({@link ActionAvailability#isDirectlyReachable});
 * an action that only an event fires runs only through the {@code set} that fires it. An action or delete the view asks
 * the user to confirm needs {@code confirmed}, and a delete then needs the person's own confirmation. A refusal is
 * thrown as an {@link AgentRefusal}; other failures propagate, and the caller rolls back and does not keep the
 * conversation.
 *
 * <p>Side effects: the operations that change the conversation (all but {@code observe}, {@code get} and
 * {@code find}) run the bizlet, interceptor and action code the browser's request would, with the audit context
 * (the action's name and the conversation's key) set on the persistence; the caller then answers and keeps the
 * conversation when {@link #isChanged()}, and clears the audit context.
 *
 * <p>Threading: thread-confined; one instance per request, on the thread that holds the conversation's persistence.
 */
final class ConversationEngine {
	/** The UX/UI an agent's views are selected for, which no router names until phase 2. */
	static final String AGENT_UX_UI = "agent";
	/** The observation's type of a field bound to an implicit attribute, such as {@code bizKey}. */
	static final String IMPLICIT = "implicit";
	/** The most options a combo or radio group is observed with. */
	static final int MAX_OPTIONS = 200;
	/** How long the person has to confirm a delete. */
	static final long CONFIRMATION_MILLIS = 5L * 60L * 1000L;
	/** The action name the audit records for a save. */
	static final String SAVE_ACTION = ImplicitActionName.Save.name();
	/** The action name the audit records for a delete. */
	static final String DELETE_ACTION = ImplicitActionName.Delete.name();
	/** The i18n key of the renderers' confirmation of a delete, given the document's singular alias. */
	private static final String DELETE_CONFIRMATION_KEY = "ui.delete.confirmation";

	/** The requesting user. */
	private final @Nonnull User user;
	/** The user's customer. */
	private final @Nonnull CustomerImpl customer;
	/** The conversation. */
	private final @Nonnull AgentWebContext webContext;
	/** The conversation's persistence, begun for this request and the thread's. */
	private final @Nonnull AbstractPersistence persistence;
	/** Whether an operation changed the conversation, which the caller then keeps. */
	private boolean changed;

	/**
	 * Creates the engine for one request on a conversation.
	 *
	 * @param user the requesting user, set on the persistence; must not be {@code null}
	 * @param webContext the conversation; must not be {@code null}
	 * @param persistence the conversation's persistence, begun; must not be {@code null}
	 */
	ConversationEngine(@Nonnull User user, @Nonnull AgentWebContext webContext, @Nonnull AbstractPersistence persistence) {
		this.user = user;
		this.customer = (CustomerImpl) user.getCustomer();
		this.webContext = webContext;
		this.persistence = persistence;
	}

	/**
	 * Indicates whether an operation changed the conversation, which the caller then keeps.
	 *
	 * @return {@code true} once an operation other than observe, get or find has answered
	 */
	boolean isChanged() {
		return changed;
	}

	/**
	 * Opens a new instance of a document, or an existing one by bizId, as the conversation's bean, running the
	 * bizlet's {@code preExecute} for New or Edit as the browser's form load does.
	 *
	 * @param moduleName the document's module; must not be {@code null}
	 * @param documentName the document; must not be {@code null}
	 * @param bizId the bizId of the instance to edit, or {@code null} for a new instance
	 * @return the observation; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#NOT_FOUND} if there is no such module or document, it is
	 * 			{@code admin.AgentToken}, or there is no instance of the bizId (deleted, or never saved)
	 * @throws Exception if the user may not open the document, the instance cannot be read, or application code fails
	 */
	@Nonnull Map<String, Object> open(@Nonnull String moduleName, @Nonnull String documentName, @Nullable String bizId)
	throws Exception {
		Document document;
		try {
			document = customer.getModule(moduleName).getDocument(customer, documentName);
		}
		catch (@SuppressWarnings("unused") MetaDataException e) {
			throw notFound(moduleName, documentName);
		}
		checkAccess(document);
		audit(null);

		Bean bean;
		ImplicitActionName implicitAction;
		if (bizId == null) {
			bean = document.newInstance(user);
			implicitAction = ImplicitActionName.New;
		}
		else {
			try {
				bean = WebUtil.findReferencedBean(document, bizId, persistence, null, webContext);
			}
			catch (@SuppressWarnings("unused") NoResultsException e) {
				throw new AgentRefusal(AgentRefusal.NOT_FOUND, "There is no " + documentName + " " + bizId + " in module " + moduleName);
			}
			implicitAction = ImplicitActionName.Edit;
		}
		bean = preExecute(implicitAction, document, bean);
		webContext.setCurrentBean(bean);
		return changed(bean);
	}

	/**
	 * Observes the conversation's bean through its view, changing nothing.
	 *
	 * @return the observation; never {@code null}
	 */
	@Nonnull Map<String, Object> observe() {
		Bean bean = webContext.getCurrentBean();
		Document document = accessibleDocument(bean);
		return observation(bean, document, view(document, bean));
	}

	/**
	 * Sets bindings to typed values, in order, each as {@link #assign} does, and observes the result once, as one
	 * request. The first refusal refuses them all: the caller rolls back and does not keep the conversation, so nothing
	 * of the call is kept.
	 *
	 * @param values the bindings as the view declares them, each with its typed JSON value (see {@link AgentValues}) or
	 * 			{@code null} to clear, in order; must not be {@code null}
	 * @return the observation; never {@code null}
	 * @throws Exception if application code fails
	 */
	@Nonnull Map<String, Object> set(@Nonnull List<Map.Entry<String, Object>> values) throws Exception {
		for (Map.Entry<String, Object> value : values) {
			assign(value.getKey(), value.getValue());
		}
		return changed(webContext.getCurrentBean());
	}

	/**
	 * Sets a binding to a typed value as the user would by entering the field, typing or picking the value and leaving
	 * the field, in the order a browser produces: the view must show an enabled input widget for it (for a lookup, with
	 * its pick, or when clearing its clear, enabled); its focus handler's event actions run against the value as it
	 * was; the value is assigned; then its change and blur handlers' event actions run, in that order (for a lookup,
	 * which takes no focus, its picked handler's, or when clearing its cleared handler's). {@code <rerender>} runs
	 * {@link Bizlet#preRerender(String, Bean, org.skyve.web.WebContext)} with the binding as the source, and
	 * {@code <server>} runs its action as {@link #action(String, boolean)} does, but without needing a toolbar action,
	 * button or link, as the widget's event is what fires it; handlers after an action that replaces the bean run
	 * against the new bean's document and view. When focus handlers ran, the widget is guarded again as they left the
	 * view, as the browser shows it before the user types.
	 *
	 * <p>Refused before anything is assigned when the binding is to a {@code secret} attribute (as not on the view), the
	 * guard refuses the binding, the value is of the wrong type, a handler holds a client-only event action, or the
	 * value is not one the widget offers: an association's record its lookup would not list (or whose list the user
	 * cannot read), a combo's or radio group's value outside its domain values for the bean, or a spinner's or slider's
	 * number outside its declared minimum and maximum. A refusal after focus handlers ran rolls them back with the
	 * request.
	 *
	 * @param binding the binding as the view declares it; must not be {@code null}
	 * @param json the typed JSON value (see {@link AgentValues}), or {@code null} to clear
	 * @throws Exception if application code fails
	 */
	private void assign(@Nonnull String binding, @Nullable Object json) throws Exception {
		audit(null);
		Bean bean = webContext.getCurrentBean();
		Document document = accessibleDocument(bean);
		View view = view(document, bean);
		refuseSecret(document, binding);
		boolean clearing = (json == null);
		Field field = settableField(ViewGuard.guard(user, document, view, AGENT_UX_UI, bean), binding, clearing);

		Attribute attribute = attribute(document, binding);
		Object value = AgentValues.decode(attribute, binding, json);
		List<EventAction> focusActions = field.getFocusActions();
		refuseUnrunnable(binding, view, focusActions);
		List<EventAction> setActions = field.getSetActions(clearing);
		refuseUnrunnable(binding, view, setActions);
		if (! focusActions.isEmpty()) {
			bean = handle(binding, document, view, bean, focusActions);
			document = accessibleDocument(bean);
			view = view(document, bean);
			field = settableField(ViewGuard.guard(user, document, view, AGENT_UX_UI, bean), binding, clearing);
			setActions = field.getSetActions(clearing);
			refuseUnrunnable(binding, view, setActions);
		}
		if (value != null) {
			value = (attribute.getAttributeType() == AttributeType.association) ?
						offeredBean(field, document, attribute, bean, binding, (String) value) :
						offeredValue(field, document, bean, binding, value);
		}
		BindUtil.populateProperty(user, bean, binding, value, true);
		handle(binding, document, view, bean, setActions);
	}

	/**
	 * Runs the event actions of a widget's handlers, in order; a server action sets the audit context's action name to
	 * its class.
	 *
	 * @param binding the widget's binding, the source of a rerender; must not be {@code null}
	 * @param document the bean's document; must not be {@code null}
	 * @param view the view whose widget's handlers hold the event actions; must not be {@code null}
	 * @param bean the conversation's bean; must not be {@code null}
	 * @param actions the event actions, each a {@link RerenderEventAction} or a {@link ServerSideActionEventAction};
	 * 			must not be {@code null}
	 * @return the conversation's bean afterwards, which a server action can replace; never {@code null}
	 * @throws Exception if application code fails
	 */
	private @Nonnull Bean handle(@Nonnull String binding,
									@Nonnull Document document,
									@Nonnull View view,
									@Nonnull Bean bean,
									@Nonnull List<EventAction> actions)
	throws Exception {
		Bean result = bean;
		Document resultDocument = document;
		for (EventAction action : actions) {
			if (action instanceof RerenderEventAction) {
				preRerender(binding, resultDocument, result);
			}
			else if (action instanceof ServerSideActionEventAction server) {
				// the view validator requires an event's action to be declared in the view the handler is in
				Action viewAction = Objects.requireNonNull(view.getAction(server.getActionName()), "The event's view action");
				// the browser requests an event's action by its class, as for a button; the widget's event is its trigger
				String className = Objects.requireNonNull(viewAction.getResourceName(), "The event's action class");
				audit(className);
				result = runAction(resultDocument, result, className);
				// the action can replace the bean, so the handlers that follow work on its document, which the user
				// must be able to open
				resultDocument = accessibleDocument(result);
			}
		}
		return result;
	}

	/**
	 * Reads a binding the view shows, enabled or not.
	 *
	 * @param binding the binding as the view declares it; must not be {@code null}
	 * @return the observation, with the typed value under {@code value}; never {@code null}
	 * @throws AgentRefusal if the binding is to a {@code secret} attribute (as not on the view), or the guard refuses
	 * 			it
	 */
	@Nonnull Map<String, Object> get(@Nonnull String binding) {
		Bean bean = webContext.getCurrentBean();
		Document document = accessibleDocument(bean);
		View view = view(document, bean);
		refuseSecret(document, binding);
		Refusal refusal = ViewGuard.guard(user, document, view, AGENT_UX_UI, bean).refuseGet(binding);
		if (refusal != null) {
			throw refusal(refusal, binding);
		}
		AttributeType type = attribute(document, binding).getAttributeType();
		if (! AgentValues.isSupported(type)) {
			throw new AgentRefusal(AgentRefusal.UNSUPPORTED, binding + " is a " + type + ", which a conversation cannot read yet");
		}
		Map<String, Object> result = observation(bean, document, view);
		result.put(AgentTools.VALUE_KEY, AgentValues.encode(type, BindUtil.get(bean, binding)));
		return result;
	}

	/**
	 * Runs a custom server-side action that the view offers the user directly, as the browser's toolbar, button or link
	 * does. An action that only an event handler fires is refused here: it runs only through the {@link #set} that fires
	 * it. An action the view asks the user to confirm runs only when the call says it is confirmed.
	 *
	 * @param className the action's class (resource) name, as the browser requests it; must not be {@code null}
	 * @param confirmed whether the agent confirms the action's confirmation text
	 * @return the observation; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#ACTION_NOT_OFFERED} if no toolbar action, button or link offers it, or
	 * 			{@value AgentRefusal#CONFIRMATION_REQUIRED} with its text if it is not confirmed
	 * @throws Exception if the user may not run the action or the action fails
	 */
	@Nonnull Map<String, Object> action(@Nonnull String className, boolean confirmed) throws Exception {
		Bean bean = webContext.getCurrentBean();
		Document document = accessibleDocument(bean);
		View view = view(document, bean);
		if (! ActionAvailability.isDirectlyReachable(user, document, view, AGENT_UX_UI, bean, className)) {
			throw new AgentRefusal(AgentRefusal.ACTION_NOT_OFFERED, className + " is not offered by the view");
		}
		refuseUnconfirmed(className, confirmation(customAction(view, className)), confirmed);
		audit(className);
		return changed(runAction(document, bean, className));
	}

	/**
	 * Finds the records a lookup on the view offers, as the lookup lists them: its own list model, given the
	 * conversation's bean and the lookup's filter parameters and parameters, searched by text as PrimeFaces' lookup
	 * searches it, a page at a time. Changes nothing.
	 *
	 * <p>The text, when given, must be contained (as the database compares text: by case on H2 and PostgreSQL, but not
	 * on MySQL or SQL Server) in one of the lookup's drop-down columns that PrimeFaces filters (a column marked
	 * filterable, else a projected filterable text, memo, markup or colour column, or a variant domain column matched
	 * by its values' descriptions), or in its description when it has no such column
	 * ({@code TabularComponentBuilder.addLookupDropDownColumns}, {@code FacesView.lookup},
	 * {@code SkyveLazyDataModel.applyLookupFilter}). Each row answers its bizId, its description and the drop-down
	 * columns' typed values; a column bound to a {@code secret} attribute is left out.
	 *
	 * @param binding the lookup's binding as the view declares it; must not be {@code null}
	 * @param text the text to search for, or {@code null} for every record
	 * @param start the first row, from 0
	 * @param limit the most rows
	 * @return the page; never {@code null}
	 * @throws AgentRefusal if the binding is not a lookup the user can pick with ({@code notOnView}, {@code invisible},
	 * 			{@code disabled}, or {@value AgentRefusal#UNSUPPORTED} for another widget), or its list cannot be filtered
	 * @throws SecurityException if the user cannot read the lookup list's document
	 * @throws Exception if the list fails
	 */
	@Nonnull Map<String, Object> find(@Nonnull String binding, @Nullable String text, int start, int limit) throws Exception {
		Bean bean = webContext.getCurrentBean();
		Document document = accessibleDocument(bean);
		View view = view(document, bean);
		refuseSecret(document, binding);
		Field field = settableField(ViewGuard.guard(user, document, view, AGENT_UX_UI, bean), binding, false);
		LookupDescription lookup = lookup(field, binding);
		LookupList list = lookupList(lookup, document, bean, binding);
		ListModel<Bean> model = list.model();
		Document drivingDocument = list.drivingDocument();
		List<Column> columns = dropDownColumns(lookup, model, drivingDocument);
		String descriptionBinding = lookup.getDescriptionBinding();
		boolean described = isDescribed(drivingDocument, descriptionBinding);
		if (text != null) {
			addSearch(list, lookup, columns, descriptionBinding, described, text);
		}
		model.setStartRow(start);
		model.setEndRow((int) Math.min((long) start + limit, Integer.MAX_VALUE));
		Page page = model.fetch();
		List<Bean> beans = Objects.requireNonNull(page.getRows(), "A list model fetched a page with no rows list");
		// as SmartClient's list servlet does, with no HTML escaping: the agent reads JSON
		OWASP.sanitiseAndEscapeListModelRows(beans, model.getColumns(), false);

		List<Map<String, Object>> rows = foundRows(beans, columns, described ? descriptionBinding : null);
		long totalRows = page.getTotalRows();
		Map<String, Object> result = new LinkedHashMap<>(8);
		result.put(AgentTools.BINDING_KEY, binding);
		result.put(AgentTools.COLUMNS_KEY, foundColumns(columns));
		result.put(AgentTools.ROWS_KEY, rows);
		result.put(AgentTools.START_KEY, Integer.valueOf(start));
		result.put(AgentTools.LIMIT_KEY, Integer.valueOf(limit));
		result.put(AgentTools.TOTAL_ROWS_KEY, Long.valueOf(totalRows));
		result.put(AgentTools.MORE_KEY, Boolean.valueOf(start + (long) rows.size() < totalRows));
		return result;
	}

	/**
	 * Returns the rows {@link #find} answers: each row's bizId, its description when the agent may see it, and its
	 * drop-down columns' typed values.
	 *
	 * @param beans the page's rows; must not be {@code null}
	 * @param columns the drop-down columns the agent may see; must not be {@code null}
	 * @param descriptionBinding the lookup's description binding, or {@code null} if the agent may not see it
	 * @return a new list; never {@code null}
	 */
	private @Nonnull List<Map<String, Object>> foundRows(@Nonnull List<Bean> beans,
															@Nonnull List<Column> columns,
															@Nullable String descriptionBinding) {
		List<Map<String, Object>> result = new ArrayList<>(beans.size());
		for (Bean row : beans) {
			Map<String, Object> entry = new LinkedHashMap<>(4);
			entry.put(Bean.DOCUMENT_ID, row.getBizId());
			if (descriptionBinding != null) {
				entry.put(AgentTools.DESCRIPTION_KEY, OWASP.messageText(BindUtil.getDisplay(customer, row, descriptionBinding)));
			}
			entry.put(AgentTools.VALUES_KEY, AgentQuery.values(row, columns));
			result.add(entry);
		}
		return result;
	}

	/**
	 * Returns the columns {@link #find} answers: each one's name, title and, for an attribute, type.
	 *
	 * @param columns the drop-down columns the agent may see; must not be {@code null}
	 * @return a new list; never {@code null}
	 */
	private static @Nonnull List<Map<String, Object>> foundColumns(@Nonnull List<Column> columns) {
		List<Map<String, Object>> result = new ArrayList<>(columns.size());
		for (Column column : columns) {
			Map<String, Object> entry = new LinkedHashMap<>(4);
			entry.put(AgentTools.NAME_KEY, column.key());
			entry.put(AgentTools.TITLE_KEY, column.title());
			Attribute attribute = column.attribute();
			if (attribute != null) {
				entry.put(AgentTools.TYPE_KEY, attribute.getAttributeType().name());
			}
			result.add(entry);
		}
		return result;
	}

	/**
	 * Returns the columns of a lookup's drop-down, as an agent may see them: the projected columns of its list that it
	 * names, in the list's order.
	 *
	 * @param lookup the lookup; must not be {@code null}
	 * @param model the lookup's list model; must not be {@code null}
	 * @param drivingDocument the model's driving document; must not be {@code null}
	 * @return a new list; never {@code null}
	 */
	private @Nonnull List<Column> dropDownColumns(@Nonnull LookupDescription lookup,
													@Nonnull ListModel<Bean> model,
													@Nonnull Document drivingDocument) {
		Set<String> names = new LinkedHashSet<>();
		for (LookupDescriptionColumn dropDown : lookup.getDropDownColumns()) {
			names.add(dropDown.getName());
		}
		List<Column> result = new ArrayList<>(names.size());
		for (Column column : AgentQuery.columns(customer, drivingDocument, model)) {
			if (names.contains(name(column))) {
				result.add(column);
			}
		}
		return result;
	}

	/**
	 * Returns the name a lookup's drop-down column gives a list column by: the column's name, else its binding.
	 *
	 * @param column the column; must not be {@code null}
	 * @return the name; never {@code null}
	 */
	private static @Nonnull String name(@Nonnull Column column) {
		String result = column.column().getName();
		return (result == null) ? column.key() : result;
	}

	/**
	 * Adds a lookup's text search to its list, as PrimeFaces' lookup does ({@code TabularComponentBuilder
	 * .addLookupDropDownColumns} and {@code SkyveLazyDataModel.applyLookupFilter}): an OR of a filter per searched
	 * drop-down column, ANDed to the list's filter; the description binding alone when no drop-down column is searched.
	 * A column with no binding (an expression) is searched by its name, as text. A description an agent may not see is
	 * not searched either, so a search cannot tell what it holds.
	 *
	 * @param list the lookup's list; must not be {@code null}
	 * @param lookup the lookup, whose drop-down columns may say whether they are searched; must not be {@code null}
	 * @param columns the lookup's drop-down columns as an agent sees them; must not be {@code null}
	 * @param descriptionBinding the lookup's description binding, searched when no drop-down column is; must not be
	 * 			{@code null}
	 * @param described whether the descriptions may be answered to an agent
	 * @param text the text; must not be {@code null}
	 * @throws AgentRefusal {@code notOnView} if the search would be of a description an agent may not see
	 */
	void addSearch(@Nonnull LookupList list,
					@Nonnull LookupDescription lookup,
					@Nonnull List<Column> columns,
					@Nonnull String descriptionBinding,
					boolean described,
					@Nonnull String text) {
		Map<String, Boolean> filterable = new HashMap<>();
		for (LookupDescriptionColumn dropDown : lookup.getDropDownColumns()) {
			// the first drop-down column of a name, as PrimeFaces finds it
			String name = dropDown.getName();
			if (! filterable.containsKey(name)) {
				filterable.put(name, dropDown.getFilterable());
			}
		}
		ListModel<Bean> model = list.model();
		Document drivingDocument = list.drivingDocument();
		Module drivingModule = customer.getModule(drivingDocument.getOwningModuleName());
		Filter search = null;
		for (Column column : columns) {
			String name = name(column);
			if (searched(column, filterable.get(name))) {
				search = or(search, searchFilter(model, drivingModule, drivingDocument, column.column().getBinding(), name, text));
			}
		}
		if (search == null) {
			if (! described) {
				throw refusal(Refusal.NOT_ON_VIEW, descriptionBinding);
			}
			search = searchFilter(model, drivingModule, drivingDocument, descriptionBinding, descriptionBinding, text);
		}
		list.filter().addAnd(search);
	}

	/**
	 * Builds the search filter of one field.
	 *
	 * @param model the lookup's list model; must not be {@code null}
	 * @param drivingModule the driving document's module; must not be {@code null}
	 * @param drivingDocument the model's driving document; must not be {@code null}
	 * @param binding the field's binding, or {@code null} for an expression column
	 * @param name the field's name, filtered on for an expression column; must not be {@code null}
	 * @param text the text; must not be {@code null}
	 * @return a new filter; never {@code null}
	 */
	private @Nonnull Filter searchFilter(@Nonnull ListModel<Bean> model,
											@Nonnull Module drivingModule,
											@Nonnull Document drivingDocument,
											@Nullable String binding,
											@Nonnull String name,
											@Nonnull String text) {
		Filter result = Objects.requireNonNull(model.newFilter(), "A filtered lookup's new filter");
		TargetMetaData target = (binding == null) ? null : BindUtil.getMetaDataForBinding(customer, drivingModule, drivingDocument, binding);
		addSearchField(result, target, (binding == null) ? name : binding, text);
		return result;
	}

	/**
	 * Adds a field's search to its filter, as PrimeFaces' lookup does: a variant domain's codes whose descriptions
	 * contain the text, else the field containing the text.
	 *
	 * @param filter the field's filter; must not be {@code null}
	 * @param target what the field's binding resolves to, or {@code null} for an expression column
	 * @param field the binding, or the expression column's name; must not be {@code null}
	 * @param text the text; must not be {@code null}
	 */
	static void addSearchField(@Nonnull Filter filter, @Nullable TargetMetaData target, @Nonnull String field, @Nonnull String text) {
		if (target != null) {
			Attribute attribute = target.getAttribute();
			if ((attribute != null) && (attribute.getDomainType() == DomainType.variant)) {
				filter.addIn(field, ListModel.getTop100VariantDomainValueCodesFromDescriptionFilter(target.getDocument(), attribute, text));
				return;
			}
		}
		filter.addContains(field, text);
	}

	/**
	 * ORs a filter onto a search.
	 *
	 * @param search the search so far, or {@code null} for none
	 * @param filter the filter; must not be {@code null}
	 * @return the search; never {@code null}
	 */
	private static @Nonnull Filter or(@Nullable Filter search, @Nonnull Filter filter) {
		if (search == null) {
			return filter;
		}
		search.addOr(filter);
		return search;
	}

	/**
	 * Decides whether PrimeFaces' lookup searches a drop-down column: as the drop-down column says, or, when it says
	 * nothing, if the list column is filterable, bound, and of text, memo, markup or colour with no domain, or of a
	 * variant domain, and not an enumeration.
	 *
	 * @param column the column; must not be {@code null}
	 * @param filterable the drop-down column's {@code filterable}, or {@code null} if it says nothing
	 * @return {@code true} if a search looks in the column
	 */
	static boolean searched(@Nonnull Column column, @Nullable Boolean filterable) {
		if (filterable != null) {
			return filterable.booleanValue();
		}
		Attribute attribute = column.attribute();
		if ((attribute == null) || (! column.column().isFilterable())) {
			return false;
		}
		AttributeType type = attribute.getAttributeType();
		DomainType domain = attribute.getDomainType();
		return (type != AttributeType.enumeration) &&
				((domain == DomainType.variant) ||
					((domain == null) && ((type == AttributeType.text) || (type == AttributeType.memo) ||
											(type == AttributeType.markup) || (type == AttributeType.colour))));
	}

	/**
	 * Saves the conversation's bean as the view's Save does: refused until confirmed when the view gives Save a
	 * confirmation text, as the browser asks it; then the bizlet's {@code preExecute} for Save, then the save with the
	 * document and bizlet validation it runs.
	 *
	 * @param confirmed whether the agent confirmed the save
	 * @return the observation of the saved bean; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#ACTION_NOT_OFFERED} if the view does not offer Save, or
	 * 			{@value AgentRefusal#CONFIRMATION_REQUIRED} if its confirmation text was not confirmed
	 * @throws Exception if the user may not save the bean, validation fails or application code fails
	 */
	@Nonnull Map<String, Object> save(boolean confirmed) throws Exception {
		Bean bean = webContext.getCurrentBean();
		Document document = accessibleDocument(bean);
		View view = view(document, bean);
		refuseUnoffered(document, view, bean, ImplicitActionName.Save);
		refuseUnconfirmed(SAVE_ACTION, confirmation(implicitAction(view, ImplicitActionName.Save)), confirmed);
		audit(SAVE_ACTION);
		Bean saved = preExecute(ImplicitActionName.Save, document, bean);
		if (! (saved instanceof PersistentBean persistent)) {
			throw new AgentRefusal(AgentRefusal.UNSUPPORTED, document.getName() + " is not persistent and cannot be saved");
		}
		boolean persisted = persistent.isPersisted();
		if (! (persisted ? user.canUpdateDocument(document) : user.canCreateDocument(document))) {
			throw new SecurityException(persisted ? "update this data" : "create this data", user.getName());
		}
		saved = persistence.save(document, persistent);
		webContext.setCurrentBean(saved);
		return changed(saved);
	}

	/**
	 * Deletes the conversation's bean as the view's Delete does, which ends the conversation for the caller: the view
	 * offers Delete, the agent confirms its confirmation text, the person confirmed it, the user may delete it, it has
	 * not been changed or deleted by someone else since it was read, and the bizlet's {@code preExecute} for Delete
	 * runs before the delete.
	 *
	 * <p>Without the person's confirmation, the delete is held ({@link #hold}): a pending confirmation, titled from the
	 * stored copy, is set on the conversation for the caller to keep, and the delete is refused
	 * {@value AgentRefusal#HUMAN_CONFIRMATION_REQUIRED}.
	 *
	 * @param confirmed whether the agent confirms the delete's confirmation text
	 * @param humanConfirmed whether the person confirmed this delete
	 * @throws AgentRefusal {@value AgentRefusal#ACTION_NOT_OFFERED}, {@value AgentRefusal#CONFIRMATION_REQUIRED}, or
	 * 			{@value AgentRefusal#HUMAN_CONFIRMATION_REQUIRED} with the pending confirmation set
	 * @throws Exception if the user may not delete the bean, it changed since it was read, or application code fails
	 */
	void delete(boolean confirmed, boolean humanConfirmed) throws Exception {
		Bean bean = webContext.getCurrentBean();
		Document document = accessibleDocument(bean);
		View view = view(document, bean);
		refuseUnoffered(document, view, bean, ImplicitActionName.Delete);
		String confirmation = deleteConfirmation(document, view);
		refuseUnconfirmed(DELETE_ACTION, confirmation, confirmed);
		boolean persisted = (bean instanceof PersistentBean) && bean.isPersisted();
		if (persisted && (! user.canDeleteDocument(document))) {
			throw new SecurityException("delete this data", user.getName());
		}
		audit(DELETE_ACTION);
		// the stored copy, not the conversation's bean, which the agent may have changed without saving
		Bean beanToDelete = persisted ? retrieveForDelete(document, (PersistentBean) bean) : bean;
		if (! humanConfirmed) {
			throw hold(document, beanToDelete, confirmation);
		}
		beanToDelete = preExecute(ImplicitActionName.Delete, document, beanToDelete);
		if (persisted) {
			persistence.delete(document, (PersistentBean) beanToDelete);
		}
		postRender(document, beanToDelete);
		changed = true;
	}

	/**
	 * Holds a delete for the person's confirmation: sets a pending confirmation, single use and good for
	 * {@link #CONFIRMATION_MILLIS} milliseconds, on the conversation for the caller to keep, titled and bound to the
	 * bean as it is stored (its business key and optimistic lock), so that what the person is asked to confirm is what
	 * would be deleted.
	 *
	 * @param document the bean's document; must not be {@code null}
	 * @param stored the bean to delete: the stored copy of a persisted bean, else the conversation's; must not be
	 * 			{@code null}
	 * @param confirmation the delete's confirmation text, as plain text; must not be {@code null}
	 * @return the {@value AgentRefusal#HUMAN_CONFIRMATION_REQUIRED} refusal to throw; never {@code null}
	 */
	private @Nonnull AgentRefusal hold(@Nonnull Document document, @Nonnull Bean stored, @Nonnull String confirmation) {
		OptimisticLock lock = (stored instanceof PersistentBean persistent) ? persistent.getBizLock() : null;
		String alias = document.getLocalisedSingularAlias();
		// a bizKey that reads what an agent may not see is left out: the title goes to the agent's client
		String bizKey = isDescribed(document, Bean.BIZ_KEY) ? stored.getBizKey() : null;
		String title = (bizKey == null) ? alias : alias + ": " + OWASP.messageText(bizKey);
		webContext.setPendingConfirmation(new PendingConfirmation(UUID.randomUUID().toString(),
																	stored.getBizId(),
																	(lock == null) ? null : lock.toString(),
																	System.currentTimeMillis() + CONFIRMATION_MILLIS,
																	confirmation,
																	title));
		return new AgentRefusal(AgentRefusal.HUMAN_CONFIRMATION_REQUIRED,
								"The person must confirm this delete: ask them to delete it in Skyve");
	}

	/**
	 * Sets the persistence's audit context for application code that runs next: an action name, and the
	 * conversation's key.
	 *
	 * @param actionName the action's class name, {@value #SAVE_ACTION} or {@value #DELETE_ACTION}, or {@code null} for none
	 */
	private void audit(@Nullable String actionName) {
		persistence.setAuditContext(actionName, webContext.getKey());
	}

	/**
	 * Checks that the user may open a document, as the edit servlet does on every request but in any UX/UI, as an
	 * agent's UX/UI has no menus or routes until phase 2. {@code admin.AgentToken} is refused as a document that does
	 * not exist, so that an agent can neither issue a token nor read one.
	 *
	 * @param document the document; must not be {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#NOT_FOUND} for {@code admin.AgentToken}
	 * @throws SecurityException if the user may not open the document's view in any UX/UI, or access the document
	 */
	private void checkAccess(@Nonnull Document document) {
		String moduleName = document.getOwningModuleName();
		String documentName = document.getName();
		if (AppConstants.ADMIN_MODULE_NAME.equals(moduleName) && AgentTokens.AGENT_TOKEN_DOCUMENT_NAME.equals(documentName)) {
			throw notFound(moduleName, documentName);
		}
		String resource = documentName + " in module " + moduleName;
		if ((! user.canAccess(UserAccess.singular(moduleName, documentName))) || (! user.canAccessDocument(document))) {
			throw new SecurityException(resource, user.getName());
		}
	}

	/**
	 * Builds the refusal of a document that does not exist, or that an agent may not open.
	 *
	 * @param moduleName the module, as the agent gave it; must not be {@code null}
	 * @param documentName the document, as the agent gave it; must not be {@code null}
	 * @return the refusal; never {@code null}
	 */
	private static @Nonnull AgentRefusal notFound(@Nonnull String moduleName, @Nonnull String documentName) {
		return new AgentRefusal(AgentRefusal.NOT_FOUND, "There is no document " + documentName + " in module " + moduleName);
	}

	/**
	 * Resolves the document of the conversation's bean, checking that the user may still open it.
	 *
	 * @param bean the conversation's bean; must not be {@code null}
	 * @return the document; never {@code null}
	 * @throws SecurityException if the user may not open the document
	 */
	private @Nonnull Document accessibleDocument(@Nonnull Bean bean) {
		Document result = document(bean);
		checkAccess(result);
		return result;
	}

	/**
	 * Refuses a binding to a {@code secret} attribute as one the view does not show, so that its name is not
	 * confirmed: an agent never observes, sets, gets or finds through one.
	 *
	 * @param document the view's document; must not be {@code null}
	 * @param binding the binding; must not be {@code null}
	 * @throws AgentRefusal {@code notOnView} if the binding's attribute is {@code secret}
	 */
	private void refuseSecret(@Nonnull Document document, @Nonnull String binding) {
		if (isSecret(binding(document, binding))) {
			throw refusal(Refusal.NOT_ON_VIEW, binding);
		}
	}

	/**
	 * Resolves what a binding of the view names, if the binding resolves.
	 *
	 * @param document the view's document; must not be {@code null}
	 * @param binding the binding; must not be {@code null}
	 * @return the target, or {@code null} if the binding names nothing, which the guard then refuses as not on the view
	 */
	private @Nullable TargetMetaData binding(@Nonnull Document document, @Nonnull String binding) {
		try {
			return BindUtil.getMetaDataForBinding(customer, customer.getModule(document.getOwningModuleName()), document, binding);
		}
		catch (@SuppressWarnings("unused") MetaDataException e) {
			return null;
		}
	}

	/**
	 * Decides whether a binding's target is a {@code secret} attribute.
	 *
	 * @param target the binding's target, or {@code null} for none
	 * @return {@code true} if the target's attribute is {@code secret}
	 */
	private static boolean isSecret(@Nullable TargetMetaData target) {
		Attribute attribute = (target == null) ? null : target.getAttribute();
		return (attribute != null) && (attribute.getSensitivity() == Sensitivity.secret);
	}

	/**
	 * Decides whether a list's binding may be answered to an agent: it does not resolve to a {@code secret} attribute,
	 * and for {@code bizKey}, the document's business key names no attribute an agent may not see.
	 *
	 * @param document the list's driving document; must not be {@code null}
	 * @param binding the binding; must not be {@code null}
	 * @return {@code true} if the binding's values may be answered
	 */
	private boolean isDescribed(@Nonnull Document document, @Nonnull String binding) {
		if (Bean.BIZ_KEY.equals(binding)) {
			return AgentDiscovery.isBizKeyDescribed(customer, document);
		}
		return ! isSecret(binding(document, binding));
	}

	/**
	 * Returns the field the user can set for a binding.
	 *
	 * @param guard the view's guard for the bean; must not be {@code null}
	 * @param binding the binding as the view declares it; must not be {@code null}
	 * @param clearing {@code true} when the value is being cleared
	 * @return the field; never {@code null}
	 * @throws AgentRefusal if the guard refuses the set
	 */
	private static @Nonnull Field settableField(@Nonnull ViewGuard guard, @Nonnull String binding, boolean clearing) {
		Field result = guard.getField(binding);
		if (result == null) {
			throw refusal(Refusal.NOT_ON_VIEW, binding);
		}
		Refusal refusal = result.refuseSet(clearing);
		if (refusal != null) {
			throw refusal(refusal, binding);
		}
		return result;
	}

	/**
	 * Builds the refusal for the guard's refusal of a binding.
	 *
	 * @param refusal the guard's refusal; must not be {@code null}
	 * @param binding the binding, for the message; must not be {@code null}
	 * @return the refusal to throw; never {@code null}
	 */
	private static @Nonnull AgentRefusal refusal(@Nonnull Refusal refusal, @Nonnull String binding) {
		String reason = switch (refusal) {
			case NOT_ON_VIEW -> " is not on the view";
			case INVISIBLE -> " is not visible";
			case DISABLED -> " is disabled";
		};
		return new AgentRefusal(refusal.getCode(), binding + reason);
	}

	/**
	 * Refuses, before anything runs, a set whose handlers hold event actions the engine cannot run: ones that run only
	 * in the browser, and server actions that name a built-in action (such as Save or Delete), which the browser runs
	 * by name and the engine does not.
	 *
	 * @param binding the binding being set; must not be {@code null}
	 * @param view the view whose widget's handlers hold the event actions; must not be {@code null}
	 * @param actions the handlers' event actions; must not be {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#CLIENT_ONLY_HANDLER} naming the client-only event actions, if there are
	 * 			any; else {@value AgentRefusal#UNSUPPORTED} naming the built-in actions, if there are any
	 */
	private static void refuseUnrunnable(@Nonnull String binding, @Nonnull View view, @Nonnull List<EventAction> actions) {
		Set<String> clientOnly = new LinkedHashSet<>();
		Set<String> implicit = new LinkedHashSet<>();
		for (EventAction action : actions) {
			if (action instanceof ServerSideActionEventAction server) {
				String actionName = server.getActionName();
				// the view validator requires an event's action to be declared in the view the handler is in
				Action viewAction = Objects.requireNonNull(view.getAction(actionName), "The event's view action");
				if (viewAction.getResourceName() == null) {
					implicit.add(actionName);
				}
			}
			else if (! (action instanceof RerenderEventAction)) {
				clientOnly.add(action.getClass().getSimpleName());
			}
		}
		if (! clientOnly.isEmpty()) {
			throw new AgentRefusal(AgentRefusal.CLIENT_ONLY_HANDLER, binding + " has event actions that run only in a browser: " + clientOnly);
		}
		if (! implicit.isEmpty()) {
			throw new AgentRefusal(AgentRefusal.UNSUPPORTED, binding + " has event actions that run built-in actions: " + implicit);
		}
	}

	/**
	 * Refuses a built-in action that no toolbar action, button or link of the bean's view offers the user.
	 *
	 * @param document the bean's document; must not be {@code null}
	 * @param view the bean's view; must not be {@code null}
	 * @param bean the conversation's bean; must not be {@code null}
	 * @param implicitName the built-in action; must not be {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#ACTION_NOT_OFFERED} if the view does not offer the action
	 */
	private void refuseUnoffered(@Nonnull Document document,
									@Nonnull View view,
									@Nonnull Bean bean,
									@Nonnull ImplicitActionName implicitName) {
		if (! ActionAvailability.isDirectlyReachable(user, document, view, AGENT_UX_UI, bean, implicitName)) {
			throw new AgentRefusal(AgentRefusal.ACTION_NOT_OFFERED, implicitName + " is not offered by the view");
		}
	}

	/**
	 * Refuses an action that the view asks the user to confirm, unless the agent confirmed it.
	 *
	 * @param actionName the action, as the observation names it; must not be {@code null}
	 * @param confirmation the action's confirmation text, as plain text, or {@code null} for none
	 * @param confirmed whether the agent confirmed the action
	 * @throws AgentRefusal {@value AgentRefusal#CONFIRMATION_REQUIRED}, with the action and its text in the detail
	 */
	private static void refuseUnconfirmed(@Nonnull String actionName, @Nullable String confirmation, boolean confirmed) {
		if ((confirmation != null) && (! confirmed)) {
			Map<String, Object> detail = new LinkedHashMap<>(4);
			detail.put(AgentRefusal.ACTION_KEY, actionName);
			detail.put(AgentRefusal.CONFIRM_KEY, confirmation);
			throw new AgentRefusal(AgentRefusal.CONFIRMATION_REQUIRED,
									actionName + " asks: " + confirmation + " Call it again with confirmed: true to go ahead",
									detail);
		}
	}

	/**
	 * Returns the first of the view's custom actions of a class.
	 *
	 * @param view the view; must not be {@code null}
	 * @param className the action's class (resource) name; must not be {@code null}
	 * @return the action, or {@code null} if the view declares none of that class
	 */
	private static @Nullable Action customAction(@Nonnull View view, @Nonnull String className) {
		for (Action action : view.getActions()) {
			if ((action.getImplicitName() == null) && className.equals(action.getResourceName())) {
				return action;
			}
		}
		return null;
	}

	/**
	 * Returns the first of the view's actions of a built-in kind.
	 *
	 * @param view the view; must not be {@code null}
	 * @param implicitName the built-in action; must not be {@code null}
	 * @return the action, or {@code null} if the view declares none of that kind
	 */
	private static @Nullable Action implicitAction(@Nonnull View view, @Nonnull ImplicitActionName implicitName) {
		for (Action action : view.getActions()) {
			if (action.getImplicitName() == implicitName) {
				return action;
			}
		}
		return null;
	}

	/**
	 * Returns an action's confirmation text, localised, as plain text.
	 *
	 * @param action the action, or {@code null} for none
	 * @return the text, or {@code null} when the action asks for no confirmation
	 */
	private static @Nullable String confirmation(@Nullable Action action) {
		String text = (action == null) ? null : action.getLocalisedConfirmationText();
		return (text == null) ? null : OWASP.messageText(text);
	}

	/**
	 * Returns the confirmation text of the view's Delete, as the renderers show it: the action's own, else their
	 * default, which names the document's singular alias ({@code ViewRenderer.preProcessAction}).
	 *
	 * @param document the bean's document; must not be {@code null}
	 * @param view the bean's view; must not be {@code null}
	 * @return the text, as plain text; never {@code null}
	 */
	static @Nonnull String deleteConfirmation(@Nonnull Document document, @Nonnull View view) {
		String result = confirmation(implicitAction(view, ImplicitActionName.Delete));
		return (result == null) ?
					OWASP.messageText(Util.nullSafeI18n(DELETE_CONFIRMATION_KEY, document.getLocalisedSingularAlias())) :
					result;
	}

	/**
	 * Checks that a widget other than a lookup offers a value: a combo's or radio group's value must be one of its
	 * domain values, obtained for the bean as the renderers obtain them (constant, variant or dynamic), and a spinner's
	 * or slider's number must lie within its declared minimum and maximum. Other widgets offer any value of the type.
	 *
	 * @param field the binding's field; must not be {@code null}
	 * @param document the document of the bean being set; must not be {@code null}
	 * @param bean the bean being set; must not be {@code null}
	 * @param binding the binding being set; must not be {@code null}
	 * @param value the decoded value; must not be {@code null}
	 * @return the value; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#NOT_OFFERED} for a value outside the domain, or
	 * 			{@value AgentRefusal#OUT_OF_RANGE} for a number outside the range
	 */
	private @Nonnull Object offeredValue(@Nonnull Field field,
											@Nonnull Document document,
											@Nonnull Bean bean,
											@Nonnull String binding,
											@Nonnull Object value) {
		InputWidget widget = field.getWidget();
		if ((widget instanceof Combo) || (widget instanceof Radio)) {
			List<DomainValue> domainValues = domainValues(document, bean, binding);
			if ((domainValues == null) || (! offers(domainValues, value))) {
				throw new AgentRefusal(AgentRefusal.NOT_OFFERED, binding + " does not offer " + AgentValues.code(value));
			}
		}
		else {
			refuseOutOfRange(widget, binding, value);
		}
		return value;
	}

	/**
	 * Decides whether domain values hold a value. A decimal matches a code that is the same number, whatever its
	 * scale ({@code 1.50} matches {@code 1.5}); any other value matches a code equal to its {@link AgentValues#code}.
	 *
	 * <p>Complexity: O(d) time, where d is the number of domain values.
	 *
	 * @param domainValues the domain values; must not be {@code null}
	 * @param value the decoded value; must not be {@code null}
	 * @return {@code true} if a domain value has the value's code
	 */
	static boolean offers(@Nonnull List<DomainValue> domainValues, @Nonnull Object value) {
		BigDecimal number = (value instanceof Decimal decimal) ? decimal.bigDecimalValue() : null;
		String code = AgentValues.code(value);
		for (DomainValue domainValue : domainValues) {
			String domainCode = domainValue.getCode();
			if ((number == null) ? code.equals(domainCode) : sameNumber(number, domainCode)) {
				return true;
			}
		}
		return false;
	}

	/**
	 * Decides whether a domain code is a number equal to a decimal, whatever their scales.
	 *
	 * @param number the decimal; must not be {@code null}
	 * @param code the domain code; must not be {@code null}
	 * @return {@code true} if the code is a number equal to the decimal; {@code false} if it differs or is not a number
	 */
	private static boolean sameNumber(@Nonnull BigDecimal number, @Nonnull String code) {
		try {
			return number.compareTo(new BigDecimal(code)) == 0;
		}
		catch (@SuppressWarnings("unused") NumberFormatException e) {
			return false;
		}
	}

	/**
	 * Obtains the domain values a combo or radio group offers for a binding, as the renderers do: from the document
	 * that owns the bound attribute, for the bean that owns it.
	 *
	 * @param document the document of the bean being set; must not be {@code null}
	 * @param bean the bean being set; must not be {@code null}
	 * @param binding the binding being set; must not be {@code null}
	 * @return the domain values, or {@code null} for a dynamic domain whose owning bean is not set, which offers nothing
	 */
	private @Nullable List<DomainValue> domainValues(@Nonnull Document document, @Nonnull Bean bean, @Nonnull String binding) {
		TargetMetaData target = BindUtil.getMetaDataForBinding(customer, customer.getModule(document.getOwningModuleName()), document, binding);
		Attribute attribute = Objects.requireNonNull(target.getAttribute(), "A bound attribute the guard let through");
		int lastDot = binding.lastIndexOf('.');
		Bean owningBean = (lastDot < 0) ? bean : (Bean) BindUtil.get(bean, binding.substring(0, lastDot));
		return domainValues(customer, (DocumentImpl) target.getDocument(), attribute, owningBean);
	}

	/**
	 * Obtains an attribute's domain values for its owning bean, as the renderers do. A dynamic domain whose owning bean
	 * is not set (a compound binding through an empty association) offers nothing, as the browser's list is then
	 * empty, without its bizlet being asked for a {@code null} bean.
	 *
	 * @param customer the user's customer; must not be {@code null}
	 * @param owningDocument the document that declares the attribute; must not be {@code null}
	 * @param attribute the bound attribute; must not be {@code null}
	 * @param owningBean the bean that holds the attribute, or {@code null} if the binding's owner is not set
	 * @return the domain values, or {@code null} for a dynamic domain with no owning bean
	 */
	static @Nullable List<DomainValue> domainValues(@Nonnull CustomerImpl customer,
														@Nonnull DocumentImpl owningDocument,
														@Nonnull Attribute attribute,
														@Nullable Bean owningBean) {
		DomainType domainType = attribute.getDomainType();
		if ((owningBean == null) && (domainType == DomainType.dynamic)) {
			return null;
		}
		return owningDocument.getDomainValues(customer, domainType, attribute, owningBean, true);
	}

	/**
	 * Refuses a number outside a spinner's or slider's declared range. Other widgets, and a spinner or slider with no
	 * minimum or maximum, take any number.
	 *
	 * @param widget the binding's input widget; must not be {@code null}
	 * @param binding the binding being set; must not be {@code null}
	 * @param value the decoded value; for a spinner or slider, a {@link Decimal} or an integer {@link Number}; must
	 * 			not be {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#OUT_OF_RANGE} if the number is outside the range
	 */
	static void refuseOutOfRange(@Nonnull InputWidget widget, @Nonnull String binding, @Nonnull Object value) {
		if (widget instanceof Spinner spinner) {
			refuseOutOfRange(spinner.getMin(), spinner.getMax(), binding, value);
		}
		else if (widget instanceof Slider slider) {
			refuseOutOfRange(slider.getMin(), slider.getMax(), binding, value);
		}
	}

	/**
	 * Refuses a number outside a range.
	 *
	 * @param min the declared minimum, or {@code null} for none
	 * @param max the declared maximum, or {@code null} for none
	 * @param binding the binding being set; must not be {@code null}
	 * @param value the decoded number, a {@link Decimal} or an integer {@link Number}; must not be {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#OUT_OF_RANGE} if the number is outside the range
	 */
	private static void refuseOutOfRange(@Nullable Double min, @Nullable Double max, @Nonnull String binding, @Nonnull Object value) {
		BigDecimal number = (value instanceof Decimal decimal) ? decimal.bigDecimalValue() : BigDecimal.valueOf(((Number) value).longValue());
		if (((min != null) && (number.compareTo(BigDecimal.valueOf(min.doubleValue())) < 0)) ||
				((max != null) && (number.compareTo(BigDecimal.valueOf(max.doubleValue())) > 0))) {
			throw new AgentRefusal(AgentRefusal.OUT_OF_RANGE, binding + " must be from " + min + " to " + max);
		}
	}

	/**
	 * Returns a field's lookup.
	 *
	 * @param field the field; must not be {@code null}
	 * @param binding the field's binding; must not be {@code null}
	 * @return the lookup; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#UNSUPPORTED} if the field's widget is not a lookup
	 */
	private static @Nonnull LookupDescription lookup(@Nonnull Field field, @Nonnull String binding) {
		if (field.getWidget() instanceof LookupDescription result) {
			return result;
		}
		throw new AgentRefusal(AgentRefusal.UNSUPPORTED, binding + " is not set with a lookup");
	}

	/**
	 * Resolves the bean a lookup would offer for a bizId, refusing one it would not.
	 *
	 * <p>The lookup's list (see {@link #lookupList}) is filtered to the bizId: the record is offered when the list has
	 * it. The bean is then resolved as the browser's posted bizId is ({@link WebUtil#findReferencedBean}).
	 *
	 * @param field the lookup's field; must not be {@code null}
	 * @param document the document of the bean being set; must not be {@code null}
	 * @param attribute the association; must not be {@code null}
	 * @param bean the bean being set; must not be {@code null}
	 * @param binding the binding being set; must not be {@code null}
	 * @param bizId the bizId to set; must not be {@code null}
	 * @return the related bean; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#NOT_OFFERED} if the lookup would not offer the record, or
	 * 			{@value AgentRefusal#UNSUPPORTED} if the widget is not a lookup or its list cannot be filtered
	 * @throws SecurityException if the user cannot read the lookup list's document
	 * @throws Exception if the list fails or the bean cannot be resolved
	 */
	private @Nonnull Bean offeredBean(@Nonnull Field field,
										@Nonnull Document document,
										@Nonnull Attribute attribute,
										@Nonnull Bean bean,
										@Nonnull String binding,
										@Nonnull String bizId)
	throws Exception {
		LookupList list = lookupList(lookup(field, binding), document, bean, binding);
		list.filter().addEquals(Bean.DOCUMENT_ID, bizId);
		ListModel<Bean> model = list.model();
		model.setStartRow(0);
		model.setEndRow(1);
		List<Bean> rows = Objects.requireNonNull(model.fetch().getRows(), "A list model fetched a page with no rows list");
		if (rows.isEmpty() || (! bizId.equals(rows.get(0).getBizId()))) {
			throw new AgentRefusal(AgentRefusal.NOT_OFFERED, "The lookup for " + binding + " does not offer " + bizId);
		}
		// The related document as the browser's apply resolves it
		Module module = customer.getModule(document.getOwningModuleName());
		TargetMetaData target = BindUtil.getMetaDataForBinding(customer, module, document, binding);
		Document relatedDocument = BindUtil.getRelatedDocument(customer, module, target.getDocument(), (Relation) attribute);
		return WebUtil.findReferencedBean(relatedDocument, bizId, persistence, bean, webContext);
	}

	/**
	 * Builds the list a lookup lists its records with, as PrimeFaces' lookup list does: its list model (its model, its
	 * query, the reference's query, or the related document's default query, as the renderers choose), given the
	 * conversation's bean and the lookup's filter parameters and parameters. The user must be able to read the list's
	 * document, as the browser's list requests check ({@code SkyveLazyDataModel}, {@code SmartClientListServlet}).
	 * Implicit parameters such as {@code {USERID}} stay as the query sets them; an agent names no parameter.
	 *
	 * @param lookup the lookup; must not be {@code null}
	 * @param document the document of the view the lookup is in; must not be {@code null}
	 * @param bean the bean being set; must not be {@code null}
	 * @param binding the lookup's binding; must not be {@code null}
	 * @return the list; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#UNSUPPORTED} if the list has no driving document or cannot be filtered
	 * @throws SecurityException if the user cannot read the list's document
	 * @throws MetaDataException if the lookup has no query to use
	 * @throws Exception if a parameter cannot be evaluated
	 */
	private @Nonnull LookupList lookupList(@Nonnull LookupDescription lookup,
											@Nonnull Document document,
											@Nonnull Bean bean,
											@Nonnull String binding)
	throws Exception {
		String modelName = lookup.getModelName();
		ListModel<Bean> model = (modelName == null) ?
									EXT.newListModel(lookupQuery(lookup, document, binding)) :
									document.getListModel(customer, modelName, true);
		model.setBean(bean);
		LookupList result = filterable(model, binding);
		Document drivingDocument = result.drivingDocument();
		if (! user.canReadDocument(drivingDocument)) {
			throw new SecurityException(drivingDocument.getName() + " in module " + drivingDocument.getOwningModuleName(), user.getName());
		}
		model.addParameters(drivingDocument, lookup.getFilterParameters(), lookup.getParameters());
		return result;
	}

	/**
	 * A lookup's list as an agent pages and searches it: its model, with the driving document and the filter a list
	 * model may not have.
	 *
	 * @param model the list model; never {@code null}
	 * @param drivingDocument the model's driving document; never {@code null}
	 * @param filter the model's filter; never {@code null}
	 */
	record LookupList(@Nonnull ListModel<Bean> model, @Nonnull Document drivingDocument, @Nonnull Filter filter) {}

	/**
	 * Takes a lookup's list model as an agent pages and searches it, refusing a list it cannot: one with no driving
	 * document or no filter (a list model may have neither).
	 *
	 * @param model the lookup's list model; must not be {@code null}
	 * @param binding the lookup's binding; must not be {@code null}
	 * @return the list; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#UNSUPPORTED} if the list has no driving document or cannot be filtered
	 */
	static @Nonnull LookupList filterable(@Nonnull ListModel<Bean> model, @Nonnull String binding) {
		Document drivingDocument = model.getDrivingDocument();
		Filter filter = model.getFilter();
		if ((drivingDocument == null) || (filter == null)) {
			throw new AgentRefusal(AgentRefusal.UNSUPPORTED, "The lookup for " + binding + " cannot be filtered");
		}
		return new LookupList(model, drivingDocument, filter);
	}

	/**
	 * Resolves the query a lookup with no model lists: its own query, else the reference's query, else the related
	 * document's default query, in the module the renderers use ({@link BindUtil#getLookupModule}).
	 *
	 * @param lookup the lookup; must not be {@code null}
	 * @param document the document of the view the lookup is in; must not be {@code null}
	 * @param binding the lookup's binding; must not be {@code null}
	 * @return the query; never {@code null}
	 * @throws MetaDataException if the lookup has no query to use
	 */
	private @Nonnull MetaDataQueryDefinition lookupQuery(@Nonnull LookupDescription lookup, @Nonnull Document document, @Nonnull String binding) {
		Module module = customer.getModule(document.getOwningModuleName());
		TargetMetaData target = BindUtil.getMetaDataForBinding(customer, module, document, binding);
		Attribute attribute = target.getAttribute();
		String widgetQueryName = lookup.getQuery();
		String queryName = widgetQueryName;
		if ((queryName == null) && (attribute instanceof Reference reference)) {
			queryName = reference.getQueryName();
		}
		MetaDataQueryDefinition result = null;
		if ((widgetQueryName == null) && (attribute instanceof Relation relation)) {
			Module lookupModule = BindUtil.getLookupModule(customer, module, target.getDocument(), relation);
			result = (queryName == null) ?
						lookupModule.getDocumentDefaultQuery(customer, relation.getDocumentName()) :
						lookupModule.getMetaDataQuery(queryName);
		}
		else if (queryName != null) {
			result = module.getMetaDataQuery(queryName);
		}
		if (result == null) {
			throw new MetaDataException("Lookup " + binding + " has no query to use");
		}
		return result;
	}

	/**
	 * Runs a custom server-side action as the edit servlet runs one the browser requests, once the caller has found its
	 * trigger: the user's permission, the interceptors and the action.
	 *
	 * @param document the bean's document; must not be {@code null}
	 * @param bean the conversation's bean; must not be {@code null}
	 * @param className the action's class (resource) name; must not be {@code null}
	 * @return the action's bean, now the conversation's bean; never {@code null}
	 * @throws Exception if the user may not run the action or the action fails
	 */
	private @Nonnull Bean runAction(@Nonnull Document document, @Nonnull Bean bean, @Nonnull String className)
	throws Exception {
		if (! user.canExecuteAction(document, className)) {
			throw new SecurityException(className, user.getName());
		}
		ServerSideAction<Bean> action;
		try {
			action = document.getServerSideAction(customer, className, true);
		}
		catch (@SuppressWarnings("unused") MetaDataException | ClassCastException e) {
			throw new AgentRefusal(AgentRefusal.UNSUPPORTED, className + " is not a server-side action");
		}
		Bean result = bean;
		if (! customer.interceptBeforeServerSideAction(document, className, result, webContext)) {
			ServerSideActionResult<Bean> actionResult = action.execute(result, webContext);
			customer.interceptAfterServerSideAction(document, className, actionResult, webContext);
			result = actionResult.getBean();
		}
		webContext.setCurrentBean(result);
		return result;
	}

	/**
	 * Runs the interceptors and the bizlet's {@code preExecute} for an implicit action, as the edit servlet does.
	 *
	 * @param action the implicit action; must not be {@code null}
	 * @param document the bean's document; must not be {@code null}
	 * @param bean the bean; must not be {@code null}
	 * @return the bean the bizlet returns; never {@code null}
	 * @throws Exception if application code fails
	 */
	private @Nonnull Bean preExecute(@Nonnull ImplicitActionName action, @Nonnull Document document, @Nonnull Bean bean) throws Exception {
		Bean result = bean;
		if (! customer.interceptBeforePreExecute(action, result, null, webContext)) {
			Bizlet<Bean> bizlet = ((DocumentImpl) document).getBizlet(customer);
			if (bizlet != null) {
				result = bizlet.preExecute(action, result, null, webContext);
			}
			customer.interceptAfterPreExecute(action, result, null, webContext);
		}
		return result;
	}

	/**
	 * Runs the interceptors and the bizlet's {@code preRerender} for a source binding, as the edit servlet does for a
	 * rerender.
	 *
	 * @param source the binding of the widget whose event rerenders; must not be {@code null}
	 * @param document the bean's document; must not be {@code null}
	 * @param bean the bean; must not be {@code null}
	 * @throws Exception if application code fails
	 */
	private void preRerender(@Nonnull String source, @Nonnull Document document, @Nonnull Bean bean) throws Exception {
		if (! customer.interceptBeforePreRerender(source, bean, webContext)) {
			Bizlet<Bean> bizlet = ((DocumentImpl) document).getBizlet(customer);
			if (bizlet != null) {
				bizlet.preRerender(source, bean, webContext);
			}
			customer.interceptAfterPreRerender(source, bean, webContext);
		}
	}

	/**
	 * Runs the interceptors and the bizlet's {@code postRender}, as the edit servlet does once its response is written.
	 *
	 * @param document the bean's document; must not be {@code null}
	 * @param bean the rendered bean; must not be {@code null}
	 */
	private void postRender(@Nonnull Document document, @Nonnull Bean bean) {
		if (! customer.interceptBeforePostRender(bean, webContext)) {
			Bizlet<Bean> bizlet = ((DocumentImpl) document).getBizlet(customer);
			if (bizlet != null) {
				bizlet.postRender(bean, webContext);
			}
			customer.interceptAfterPostRender(bean, webContext);
		}
	}

	/**
	 * Observes the bean and runs {@code postRender}, as the edit servlet does after a change, and marks the
	 * conversation to be kept.
	 *
	 * @param bean the conversation's bean; must not be {@code null}
	 * @return the observation; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#NOT_FOUND} if the bean is an {@code admin.AgentToken}
	 * @throws SecurityException if the user may not open the bean's document
	 */
	private @Nonnull Map<String, Object> changed(@Nonnull Bean bean) {
		// application code may have swapped the bean for another document's, which the user must be able to open
		Document document = accessibleDocument(bean);
		Map<String, Object> result = observation(bean, document, view(document, bean));
		postRender(document, bean);
		changed = true;
		return result;
	}

	/**
	 * Retrieves the latest stored copy of a persisted bean to delete, as the edit servlet does: the user must be able to
	 * read it, and it must not have been changed or deleted by someone else since the conversation read it.
	 *
	 * @param document the bean's document; must not be {@code null}
	 * @param bean the conversation's bean; must not be {@code null}
	 * @return the latest persisted copy; never {@code null}
	 * @throws SecurityException if the user cannot read the stored bean
	 * @throws ValidationException if someone else deleted the bean
	 * @throws OptimisticLockException if someone else changed the bean
	 */
	private @Nonnull PersistentBean retrieveForDelete(@Nonnull Document document, @Nonnull PersistentBean bean) {
		persistence.evictAllCached();
		PersistentBean result = persistence.retrieve(document, bean.getBizId());
		if (result == null) {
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
		OptimisticLock lock = Objects.requireNonNull(result.getBizLock(), "The persisted bean's optimistic lock");
		if (! lock.equals(bean.getBizLock())) {
			throw new OptimisticLockException(user, OperationType.delete, lock);
		}
		return result;
	}

	/**
	 * Describes the bean as its view shows it: the conversation, the title, the document, the bean's bizId, whether it
	 * is {@code created} and {@code persisted}, the visible fields, the actions the view offers the user directly and
	 * the messages the request raised. All text is plain.
	 *
	 * <p>Each field has its binding, its label and help as the renderers show them (the form item's own, else the
	 * bound attribute's display name and description, the implicit ordinal attribute's for {@code bizOrdinal}, or the
	 * document's singular alias and description for {@code bizKey}; {@code ViewRenderer.preProcessWidget}), its group
	 * (the titles of the tabs, forms and boxes around it, outermost first), its type, typed value, required and
	 * disabled; a combo or radio group's options (at most {@value #MAX_OPTIONS}, with {@code optionsTruncated} beyond);
	 * and a lookup's query or model and the description it shows for its value. A field bound to a {@code secret} attribute is left out.
	 *
	 * <p>{@code created} is {@link Bean#isCreated()}: true for any bean made through {@code newInstance}, saved or not,
	 * which is what selects the edit view rather than the create view; {@code persisted} tells a saved bean from a new
	 * one.
	 *
	 * <p>Side effects: none beyond evaluating the view's conditions and a dynamic domain's values; an action the view
	 * does not offer is left out without logging.
	 *
	 * <p>Complexity: O(n + a * n) time, where n is the number of widgets in the view and a the number of its actions.
	 *
	 * @param bean the conversation's bean; must not be {@code null}
	 * @param document the bean's document; must not be {@code null}
	 * @param view the bean's view; must not be {@code null}
	 * @return a new mutable map; never {@code null}
	 */
	private @Nonnull Map<String, Object> observation(@Nonnull Bean bean, @Nonnull Document document, @Nonnull View view) {
		Map<String, Object> result = new LinkedHashMap<>();
		result.put(AgentTools.CONVERSATION_KEY, webContext.getWebId());
		result.put(AgentTools.TITLE_KEY, title(document, view, bean));
		String moduleName = document.getOwningModuleName();
		result.put(AgentTools.MODULE_KEY, moduleName);
		result.put(AgentTools.DOCUMENT_KEY, document.getName());
		result.put(Bean.DOCUMENT_ID, bean.getBizId());
		result.put(AgentTools.CREATED_KEY, Boolean.valueOf(bean.isCreated()));
		result.put(AgentTools.PERSISTED_KEY, Boolean.valueOf(bean.isPersisted()));

		List<Field> visibleFields = ViewGuard.guard(user, document, view, AGENT_UX_UI, bean).getVisibleFields();
		List<Map<String, Object>> fields = new ArrayList<>(visibleFields.size());
		Module module = customer.getModule(moduleName);
		for (Field field : visibleFields) {
			TargetMetaData target = BindUtil.getMetaDataForBinding(customer, module, document, field.getBinding());
			if (! isSecret(target)) {
				fields.add(field(bean, document, field, target));
			}
		}
		result.put(AgentTools.FIELDS_KEY, fields);
		result.put(AgentTools.ACTIONS_KEY, availableActions(document, view, bean));

		List<Map<String, String>> messages = new ArrayList<>();
		addTexts(messages, webContext.getGrowls());
		addTexts(messages, webContext.getMessages());
		result.put(AgentTools.MESSAGES_KEY, messages);
		return result;
	}

	/**
	 * Returns the title of an observation: the view's title, evaluated against the bean, as plain text; or the
	 * document's singular alias when the title reads what an agent may not see, as a bizKey or a binding to a
	 * {@code secret} attribute.
	 *
	 * @param document the bean's document; must not be {@code null}
	 * @param view the bean's view; must not be {@code null}
	 * @param bean the conversation's bean; must not be {@code null}
	 * @return the title; never {@code null}
	 */
	private @Nonnull String title(@Nonnull Document document, @Nonnull View view, @Nonnull Bean bean) {
		String title = view.getLocalisedTitle();
		return AgentDiscovery.isExpressionDescribed(customer, document, title) ?
					OWASP.messageText(BindUtil.formatMessage(title, bean)) :
					OWASP.messageText(document.getLocalisedSingularAlias());
	}

	/**
	 * Describes one visible field of the observation.
	 *
	 * @param bean the conversation's bean; must not be {@code null}
	 * @param document the bean's document; must not be {@code null}
	 * @param field the field; must not be {@code null}
	 * @param target what the field's binding resolves to; must not be {@code null}
	 * @return a new mutable map; never {@code null}
	 */
	private @Nonnull Map<String, Object> field(@Nonnull Bean bean,
												@Nonnull Document document,
												@Nonnull Field field,
												@Nonnull TargetMetaData target) {
		String binding = field.getBinding();
		Attribute attribute = target.getAttribute();
		Object value = BindUtil.get(bean, binding);
		Map<String, Object> result = new LinkedHashMap<>();
		result.put(AgentTools.BINDING_KEY, binding);
		putLabels(result, field, attribute, target.getDocument());
		if (attribute == null) {
			// an implicit attribute (bizKey, bizId...), which the browser shows as text and never posts back
			result.put(AgentTools.TYPE_KEY, IMPLICIT);
			// a bizKey that reads what an agent may not see is left out, as from a query
			String step = binding.substring(binding.lastIndexOf('.') + 1);
			if ((! Bean.BIZ_KEY.equals(step)) || AgentDiscovery.isBizKeyDescribed(customer, target.getDocument())) {
				result.put(AgentTools.VALUE_KEY, (value == null) ? null : value.toString());
			}
			result.put(AgentTools.REQUIRED_KEY, Boolean.FALSE);
			result.put(AgentTools.DISABLED_KEY, Boolean.TRUE);
			return result;
		}
		AttributeType type = attribute.getAttributeType();
		result.put(AgentTools.TYPE_KEY, type.name());
		if (AgentValues.isSupported(type)) {
			result.put(AgentTools.VALUE_KEY, AgentValues.encode(type, value));
		}
		result.put(AgentTools.REQUIRED_KEY, Boolean.valueOf(attribute.isRequired()));
		result.put(AgentTools.DISABLED_KEY, Boolean.valueOf(! field.isEnabled()));
		InputWidget widget = field.getWidget();
		if ((widget instanceof Combo) || (widget instanceof Radio)) {
			putOptions(result, document, bean, binding);
		}
		else if (widget instanceof LookupDescription lookup) {
			putLookup(result, document, lookup, binding, value);
		}
		return result;
	}

	/**
	 * Adds a field's label, help and group: the label and help as {@code ViewRenderer.preProcessWidget} gives them (the
	 * form item's own, else the attribute's or {@code bizOrdinal}'s display name and description, else for
	 * {@code bizKey} the document's singular alias and description, else the binding itself as the label), and the
	 * titles around it, outermost first, all as plain text.
	 *
	 * @param result the field; must not be {@code null}
	 * @param field the guarded field; must not be {@code null}
	 * @param attribute the attribute the binding resolves to, or {@code null} for an implicit one
	 * @param targetDocument the document the binding resolves in; must not be {@code null}
	 */
	private static void putLabels(@Nonnull Map<String, Object> result,
									@Nonnull Field field,
									@Nullable Attribute attribute,
									@Nonnull Document targetDocument) {
		String binding = field.getBinding();
		boolean bizKey = binding.endsWith(Bean.BIZ_KEY);
		Attribute described = described(attribute, binding);
		String label = field.getLabel();
		if (label == null) {
			if (described != null) {
				label = described.getLocalisedDisplayName();
			}
			else {
				label = bizKey ? targetDocument.getLocalisedSingularAlias() : binding;
			}
		}
		result.put(AgentTools.LABEL_KEY, OWASP.messageText(label));
		String help = field.getHelp();
		if (help == null) {
			if (described != null) {
				help = described.getLocalisedDescription();
			}
			else if (bizKey) {
				help = targetDocument.getLocalisedDescription();
			}
		}
		if (help != null) {
			result.put(AgentTools.HELP_KEY, OWASP.messageText(help));
		}
		List<String> groups = field.getGroup();
		if (! groups.isEmpty()) {
			List<String> group = new ArrayList<>(groups.size());
			for (String title : groups) {
				group.add(OWASP.messageText(title));
			}
			result.put(AgentTools.GROUP_KEY, group);
		}
	}

	/**
	 * Adds a lookup's query or model, and the description it shows for its value, as plain text.
	 *
	 * @param result the field; must not be {@code null}
	 * @param document the bean's document; must not be {@code null}
	 * @param lookup the lookup; must not be {@code null}
	 * @param binding the field's binding; must not be {@code null}
	 * @param value the field's value, or {@code null}
	 */
	private void putLookup(@Nonnull Map<String, Object> result,
							@Nonnull Document document,
							@Nonnull LookupDescription lookup,
							@Nonnull String binding,
							@Nullable Object value) {
		String modelName = lookup.getModelName();
		result.put(AgentTools.LOOKUP_KEY, (modelName == null) ? lookupQuery(lookup, document, binding).getName() : modelName);
		if (value instanceof Bean related) {
			String descriptionBinding = lookup.getDescriptionBinding();
			Document relatedDocument = customer.getModule(related.getBizModule()).getDocument(customer, related.getBizDocument());
			if (isDescribed(relatedDocument, descriptionBinding)) {
				result.put(AgentTools.DESCRIPTION_KEY, OWASP.messageText(BindUtil.getDisplay(customer, related, descriptionBinding)));
			}
		}
	}

	/**
	 * Returns the attribute whose display name and description label a field that has none of its own, as
	 * {@code ViewRenderer.preProcessWidget} does: the bound attribute, else for a binding ending {@code bizOrdinal} the
	 * implicit ordinal attribute ({@link DocumentImpl#getBizOrdinalAttribute()}), which no document declares.
	 *
	 * @param attribute the attribute the binding resolves to, or {@code null} for an implicit one
	 * @param binding the field's binding; must not be {@code null}
	 * @return the attribute, or {@code null} for any other implicit binding (such as {@code bizKey})
	 */
	static @Nullable Attribute described(@Nullable Attribute attribute, @Nonnull String binding) {
		if ((attribute == null) && binding.endsWith(Bean.ORDINAL_NAME)) {
			return DocumentImpl.getBizOrdinalAttribute();
		}
		return attribute;
	}

	/**
	 * Adds a combo's or radio group's options to its field: its domain values for the bean (none for a dynamic domain
	 * whose owning bean is not set, as the browser's list is then empty).
	 *
	 * @param result the field; must not be {@code null}
	 * @param document the bean's document; must not be {@code null}
	 * @param bean the conversation's bean; must not be {@code null}
	 * @param binding the field's binding; must not be {@code null}
	 */
	private void putOptions(@Nonnull Map<String, Object> result,
							@Nonnull Document document,
							@Nonnull Bean bean,
							@Nonnull String binding) {
		List<DomainValue> domainValues = domainValues(document, bean, binding);
		putDomainValues(result, (domainValues == null) ? List.of() : domainValues);
	}

	/**
	 * Adds options to a field: each domain value with its code and description, as plain text, at most
	 * {@value #MAX_OPTIONS}, then {@code optionsTruncated}.
	 *
	 * @param result the field; must not be {@code null}
	 * @param domainValues the domain values, in order; must not be {@code null}
	 */
	static void putDomainValues(@Nonnull Map<String, Object> result, @Nonnull List<DomainValue> domainValues) {
		int size = domainValues.size();
		List<Map<String, Object>> options = new ArrayList<>(Math.min(size, MAX_OPTIONS));
		for (DomainValue domainValue : domainValues.subList(0, Math.min(size, MAX_OPTIONS))) {
			Map<String, Object> option = new LinkedHashMap<>(4);
			option.put(AgentTools.CODE_KEY, domainValue.getCode());
			option.put(AgentTools.DESCRIPTION_KEY, OWASP.messageText(domainValue.getLocalisedDescription()));
			options.add(option);
		}
		result.put(AgentTools.OPTIONS_KEY, options);
		if (size > MAX_OPTIONS) {
			result.put(AgentTools.OPTIONS_TRUNCATED_KEY, Boolean.TRUE);
		}
	}

	/**
	 * Adds growls or messages as plain text: each is copied with its {@code summary}, which the web context holds as
	 * markup, converted with {@link OWASP#messageText(String)}, as an agent reads text, not markup.
	 *
	 * <p>Complexity: O(m) time and space, where m is the total length of the messages.
	 *
	 * @param result the list to add to; must not be {@code null}
	 * @param markup the web context's growls or messages, each with a {@code severity} and a {@code summary}, or
	 * 			{@code null} for none
	 */
	static void addTexts(@Nonnull List<Map<String, String>> result, @Nullable List<Map<String, String>> markup) {
		if (markup != null) {
			for (Map<String, String> message : markup) {
				Map<String, String> text = new LinkedHashMap<>(message);
				String summary = message.get(AgentTools.SUMMARY_KEY);
				if (summary != null) {
					text.put(AgentTools.SUMMARY_KEY, OWASP.messageText(summary));
				}
				result.add(text);
			}
		}
	}

	/**
	 * Lists the actions the view offers the user directly for the bean (a toolbar action, button or link, see
	 * {@link ActionAvailability#isDirectlyReachable}): custom actions by class, in view order and once each, then
	 * {@code Save} and {@code Delete} when offered; each with its name, its label (its localised display name, else the
	 * built-in action's, else its class) and its confirmation text, if it has one (Delete always has).
	 *
	 * @param document the bean's document; must not be {@code null}
	 * @param view the bean's view; must not be {@code null}
	 * @param bean the conversation's bean; must not be {@code null}
	 * @return a new mutable list; never {@code null}
	 */
	private @Nonnull List<Map<String, Object>> availableActions(@Nonnull Document document, @Nonnull View view, @Nonnull Bean bean) {
		List<Map<String, Object>> result = new ArrayList<>();
		Set<String> names = new LinkedHashSet<>();
		for (Action action : view.getActions()) {
			String className = action.getResourceName();
			if ((action.getImplicitName() == null) && (className != null) && (! names.contains(className)) &&
					ActionAvailability.isDirectlyReachable(user, document, view, AGENT_UX_UI, bean, className)) {
				names.add(className);
				String displayName = action.getLocalisedDisplayName();
				result.add(action(className, (displayName == null) ? className : displayName, confirmation(action)));
			}
		}
		for (ImplicitActionName implicitName : new ImplicitActionName[] {ImplicitActionName.Save, ImplicitActionName.Delete}) {
			if (ActionAvailability.isDirectlyReachable(user, document, view, AGENT_UX_UI, bean, implicitName)) {
				result.add(implicitActionEntry(document, view, implicitName));
			}
		}
		return result;
	}

	/**
	 * Describes {@code Save} or {@code Delete} as an action of the observation: its label is the view's action's
	 * localised display name, else the built-in action's; Delete has its confirmation text, and Save the view's, if it
	 * gives one.
	 *
	 * @param document the bean's document; must not be {@code null}
	 * @param view the bean's view; must not be {@code null}
	 * @param implicitName {@code Save} or {@code Delete}; must not be {@code null}
	 * @return a new mutable map; never {@code null}
	 */
	private static @Nonnull Map<String, Object> implicitActionEntry(@Nonnull Document document,
																		@Nonnull View view,
																		@Nonnull ImplicitActionName implicitName) {
		Action action = implicitAction(view, implicitName);
		String displayName = (action == null) ? null : action.getLocalisedDisplayName();
		return action(implicitName.name(),
						(displayName == null) ? implicitName.getLocalisedDisplayName() : displayName,
						(implicitName == ImplicitActionName.Delete) ? deleteConfirmation(document, view) : confirmation(action));
	}

	/**
	 * Describes an action of the observation.
	 *
	 * @param name the action's name, as {@code action} or the tool takes it; must not be {@code null}
	 * @param label the action's label; must not be {@code null}
	 * @param confirm the action's confirmation text, as plain text, or {@code null} for none
	 * @return a new mutable map; never {@code null}
	 */
	private static @Nonnull Map<String, Object> action(@Nonnull String name, @Nonnull String label, @Nullable String confirm) {
		Map<String, Object> result = new LinkedHashMap<>(4);
		result.put(AgentTools.NAME_KEY, name);
		result.put(AgentTools.LABEL_KEY, OWASP.messageText(label));
		if (confirm != null) {
			result.put(AgentRefusal.CONFIRM_KEY, confirm);
		}
		return result;
	}

	/**
	 * Resolves the document of a bean, from the bean itself.
	 *
	 * @param bean the bean; must not be {@code null}
	 * @return the document; never {@code null}
	 */
	private @Nonnull Document document(@Nonnull Bean bean) {
		return customer.getModule(bean.getBizModule()).getDocument(customer, bean.getBizDocument());
	}

	/**
	 * Resolves the view the bean is shown in, for the agent's UX/UI: the create view for a new bean, else the edit view.
	 *
	 * @param document the bean's document; must not be {@code null}
	 * @param bean the bean; must not be {@code null}
	 * @return the view; never {@code null}
	 */
	private @Nonnull View view(@Nonnull Document document, @Nonnull Bean bean) {
		return document.getView(AGENT_UX_UI, customer, bean.isCreated() ? ViewType.edit.toString() : ViewType.create.toString());
	}

	/**
	 * Resolves the attribute a binding of the view names.
	 *
	 * @param document the view's document; must not be {@code null}
	 * @param binding the binding; must not be {@code null}
	 * @return the attribute; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#UNSUPPORTED} if the binding names no attribute, such as an implicit one
	 */
	private @Nonnull Attribute attribute(@Nonnull Document document, @Nonnull String binding) {
		TargetMetaData target = binding(document, binding);
		Attribute result = (target == null) ? null : target.getAttribute();
		if (result == null) {
			throw new AgentRefusal(AgentRefusal.UNSUPPORTED, binding + " is not an attribute");
		}
		return result;
	}
}
