package org.skyve.impl.web.service.conversation;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

import org.skyve.EXT;
import org.skyve.domain.Bean;
import org.skyve.domain.PersistentBean;
import org.skyve.domain.messages.ActionUnavailableException;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.OptimisticLockException;
import org.skyve.domain.messages.OptimisticLockException.OperationType;
import org.skyve.domain.messages.SecurityException;
import org.skyve.domain.messages.ValidationException;
import org.skyve.domain.types.OptimisticLock;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.cache.StateUtil;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.metadata.view.ActionAvailability;
import org.skyve.impl.metadata.view.ViewGuard;
import org.skyve.impl.metadata.view.ViewGuard.Field;
import org.skyve.impl.metadata.view.ViewGuard.Refusal;
import org.skyve.impl.metadata.view.event.EventAction;
import org.skyve.impl.metadata.view.event.RerenderEventAction;
import org.skyve.impl.metadata.view.event.ServerSideActionEventAction;
import org.skyve.impl.metadata.view.widget.bound.input.LookupDescription;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.web.AbstractWebContext;
import org.skyve.impl.web.WebUtil;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.controller.ImplicitActionName;
import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.model.document.Bizlet;
import org.skyve.metadata.model.document.Document;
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
import org.skyve.util.Binder.TargetMetaData;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Runs typed operations on one conversation, through the views the user would be shown, as the SmartClient edit
 * servlet runs the browser's requests: open, observe, set, get, action, save and delete.
 *
 * <p>Every operation works on the conversation's current bean and its view for the request's UX/UI (the create view
 * for a new bean, else the edit view). {@code set} and {@code get} are guarded by {@link ViewGuard}; {@code action},
 * {@code save} and {@code delete} by {@link ActionAvailability}, unchanged; an association is checked against the
 * records its lookup would offer. A refusal is thrown as a {@link ConversationRefusal}; other failures propagate, and the
 * caller rolls back and does not cache the conversation.
 *
 * <p>Side effects: the operations that change the conversation (all but {@code observe} and {@code get}) run the
 * bizlet, interceptor and action code the browser's request would, commit the conversation's transaction and cache the
 * conversation ({@link StateUtil#commitAndCacheConversation(org.skyve.web.WebContext)}).
 *
 * <p>Threading: thread-confined; one instance per request, on the thread that holds the conversation's persistence.
 */
final class ConversationEngine {
	/** The reason code of a client-only event action the engine cannot run. */
	static final String CLIENT_ONLY_HANDLER = "clientOnlyHandler";
	/** The reason code of a record that a lookup would not offer. */
	static final String NOT_OFFERED = "notOffered";
	/** The reason code of an action the view does not offer. */
	static final String ACTION_NOT_OFFERED = "actionNotOffered";

	/** The requesting user. */
	private final @Nonnull User user;
	/** The user's customer. */
	private final @Nonnull CustomerImpl customer;
	/** The request's UX/UI name, which selects the views. */
	private final @Nonnull String uxui;
	/** The conversation. */
	private final @Nonnull AbstractWebContext webContext;
	/** The conversation's persistence, begun for this request. */
	private final @Nonnull AbstractPersistence persistence;

	/**
	 * Creates the engine for one request on a conversation.
	 *
	 * @param user the requesting user, set on the persistence; must not be {@code null}
	 * @param uxui the request's UX/UI name; must not be {@code null}
	 * @param webContext the conversation; must not be {@code null}
	 * @param persistence the conversation's persistence, begun; must not be {@code null}
	 */
	ConversationEngine(@Nonnull User user,
						@Nonnull String uxui,
						@Nonnull AbstractWebContext webContext,
						@Nonnull AbstractPersistence persistence) {
		this.user = user;
		this.customer = (CustomerImpl) user.getCustomer();
		this.uxui = uxui;
		this.webContext = webContext;
		this.persistence = persistence;
	}

	/**
	 * Opens a new instance of a document, or an existing one by bizId, as the conversation's bean, running the
	 * bizlet's {@code preExecute} for New or Edit as the browser's form load does.
	 *
	 * @param moduleName the document's module; must not be {@code null}
	 * @param documentName the document; must not be {@code null}
	 * @param bizId the bizId of the instance to edit, or {@code null} for a new instance
	 * @return the observation; never {@code null}
	 * @throws Exception if the user may not open the document, the instance cannot be read, or application code fails
	 */
	@Nonnull Map<String, Object> open(@Nonnull String moduleName, @Nonnull String documentName, @Nullable String bizId)
	throws Exception {
		Module module = customer.getModule(moduleName);
		Document document = module.getDocument(customer, documentName);
		EXT.checkAccess(user, UserAccess.singular(moduleName, documentName), uxui);
		if (! user.canAccessDocument(document)) {
			throw new SecurityException(documentName + " in module " + moduleName, user.getName());
		}

		Bean bean;
		ImplicitActionName implicitAction;
		if (bizId == null) {
			bean = document.newInstance(user);
			implicitAction = ImplicitActionName.New;
		}
		else {
			bean = WebUtil.findReferencedBean(document, bizId, persistence, null, webContext);
			implicitAction = ImplicitActionName.Edit;
		}
		bean = preExecute(implicitAction, document, bean);
		webContext.setCurrentBean(bean);
		return render(bean);
	}

	/**
	 * Observes the conversation's bean through its view, changing nothing.
	 *
	 * @return the observation; never {@code null}
	 */
	@Nonnull Map<String, Object> observe() {
		Bean bean = webContext.getCurrentBean();
		Document document = document(bean);
		return observation(bean, document, view(document, bean));
	}

	/**
	 * Sets a binding to a typed value as the user would by typing or picking it and leaving the field: the view must
	 * show an enabled input widget for it, then its change handlers' and blur handlers' event actions run in order
	 * ({@code <rerender>} runs {@link Bizlet#preRerender(String, Bean, org.skyve.web.WebContext)} with the binding as the
	 * source, and {@code <server>} runs its action as {@link #action(String)} does).
	 *
	 * <p>Refused before anything is assigned when the guard refuses the binding, the value is of the wrong type, a
	 * handler holds a client-only event action, or an association's record is not one its lookup would offer.
	 *
	 * @param binding the binding as the view declares it; must not be {@code null}
	 * @param json the typed JSON value (see {@link ConversationValues}), or {@code null} to clear
	 * @return the observation; never {@code null}
	 * @throws Exception if application code fails
	 */
	@Nonnull Map<String, Object> set(@Nonnull String binding, @Nullable Object json) throws Exception {
		Bean bean = webContext.getCurrentBean();
		Document document = document(bean);
		View view = view(document, bean);
		ViewGuard guard = ViewGuard.guard(user, document, view, uxui, bean);
		refuse(guard.refuseSet(binding), binding);
		Field field = Objects.requireNonNull(guard.getField(binding), "A field the guard let through");

		Attribute attribute = attribute(document, binding);
		Object value = ConversationValues.decode(attribute, binding, json);
		List<EventAction> actions = field.getSetActions(value == null);
		refuseClientOnly(binding, actions);
		if (attribute.getAttributeType() == AttributeType.association) {
			value = (value == null) ? null : offeredBean(field, document, attribute, bean, binding, (String) value);
		}
		BindUtil.populateProperty(user, bean, binding, value, true);

		for (EventAction action : actions) {
			if (action instanceof RerenderEventAction) {
				preRerender(binding, document, bean);
			}
			else if (action instanceof ServerSideActionEventAction server) {
				// the view validator requires an event's action to be declared in the view
				Action viewAction = Objects.requireNonNull(view.getAction(server.getActionName()), "The event's view action");
				// the browser requests an event's action by its class, as for a button
				bean = runAction(document, view, bean, Objects.requireNonNull(viewAction.getResourceName(), "The event's action class"));
				// the action can replace the bean, and change its view
				view = view(document, bean);
			}
		}
		return render(bean);
	}

	/**
	 * Reads a binding the view shows, enabled or not.
	 *
	 * @param binding the binding as the view declares it; must not be {@code null}
	 * @return the observation, with the typed value under {@code value}; never {@code null}
	 */
	@Nonnull Map<String, Object> get(@Nonnull String binding) {
		Bean bean = webContext.getCurrentBean();
		Document document = document(bean);
		View view = view(document, bean);
		refuse(ViewGuard.guard(user, document, view, uxui, bean).refuseGet(binding), binding);
		AttributeType type = attribute(document, binding).getAttributeType();
		if (! ConversationValues.isSupported(type)) {
			throw ConversationRefusal.unprocessable(ConversationValues.UNSUPPORTED, binding + " is a " + type + ", which a conversation cannot read yet");
		}
		Map<String, Object> result = observation(bean, document, view);
		result.put("value", ConversationValues.encode(type, BindUtil.get(bean, binding)));
		return result;
	}

	/**
	 * Runs a custom server-side action that the view offers, as the browser's toolbar, button, link or event does.
	 *
	 * @param className the action's class (resource) name, as the browser requests it; must not be {@code null}
	 * @return the observation; never {@code null}
	 * @throws Exception if the user may not run the action or the action fails
	 */
	@Nonnull Map<String, Object> action(@Nonnull String className) throws Exception {
		Bean bean = webContext.getCurrentBean();
		Document document = document(bean);
		return render(runAction(document, view(document, bean), bean, className));
	}

	/**
	 * Saves the conversation's bean as the view's Save does: the bizlet's {@code preExecute} for Save, then the save
	 * with the document and bizlet validation it runs.
	 *
	 * @return the observation of the saved bean; never {@code null}
	 * @throws Exception if the user may not save the bean, validation fails or application code fails
	 */
	@Nonnull Map<String, Object> save() throws Exception {
		Bean bean = webContext.getCurrentBean();
		Document document = document(bean);
		refuseUnavailable(() -> ActionAvailability.check(user, document, view(document, bean), uxui, bean, ImplicitActionName.Save));
		Bean saved = preExecute(ImplicitActionName.Save, document, bean);
		if (! (saved instanceof PersistentBean persistent)) {
			throw ConversationRefusal.unprocessable(ConversationValues.UNSUPPORTED, document.getName() + " is not persistent and cannot be saved");
		}
		if (persistent.isNotPersisted() && (! user.canCreateDocument(document))) {
			throw new SecurityException("create this data", user.getName());
		}
		if (persistent.isPersisted() && (! user.canUpdateDocument(document))) {
			throw new SecurityException("update this data", user.getName());
		}
		saved = persistence.save(document, persistent);
		webContext.setCurrentBean(saved);
		return render(saved);
	}

	/**
	 * Deletes the conversation's bean as the view's Delete does, which ends the conversation for the caller: the user
	 * may delete it, it has not been changed or deleted by someone else since it was read, and the bizlet's
	 * {@code preExecute} for Delete runs before the delete.
	 *
	 * @throws Exception if the user may not delete the bean, it changed since it was read, or application code fails
	 */
	void delete() throws Exception {
		Bean bean = webContext.getCurrentBean();
		Document document = document(bean);
		refuseUnavailable(() -> ActionAvailability.check(user, document, view(document, bean), uxui, bean, ImplicitActionName.Delete));

		boolean persisted = (bean instanceof PersistentBean) && bean.isPersisted();
		Bean beanToDelete = persisted ? retrieveForDelete(document, (PersistentBean) bean) : bean;
		beanToDelete = preExecute(ImplicitActionName.Delete, document, beanToDelete);
		if (persisted) {
			persistence.delete(document, (PersistentBean) beanToDelete);
		}
		postRender(document, beanToDelete);
		StateUtil.commitAndCacheConversation(webContext);
	}

	/**
	 * Throws the refusal the guard gave, if any.
	 *
	 * @param refusal the guard's refusal, or {@code null} if it allowed the operation
	 * @param binding the binding, for the message; must not be {@code null}
	 * @throws ConversationRefusal if there is a refusal
	 */
	private static void refuse(@Nullable Refusal refusal, @Nonnull String binding) {
		if (refusal != null) {
			String reason = switch (refusal) {
				case NOT_ON_VIEW -> " is not on the view";
				case INVISIBLE -> " is not visible";
				case DISABLED -> " is disabled";
			};
			throw ConversationRefusal.forbidden(refusal.getCode(), binding + reason);
		}
	}

	/**
	 * Refuses a set whose handlers hold event actions that run only in the browser, which the engine cannot reproduce.
	 *
	 * @param binding the binding being set; must not be {@code null}
	 * @param actions the handlers' event actions; must not be {@code null}
	 * @throws ConversationRefusal naming the client-only event actions, if there are any
	 */
	private static void refuseClientOnly(@Nonnull String binding, @Nonnull List<EventAction> actions) {
		Set<String> clientOnly = new LinkedHashSet<>();
		for (EventAction action : actions) {
			if ((! (action instanceof RerenderEventAction)) && (! (action instanceof ServerSideActionEventAction))) {
				clientOnly.add(action.getClass().getSimpleName());
			}
		}
		if (! clientOnly.isEmpty()) {
			throw ConversationRefusal.forbidden(CLIENT_ONLY_HANDLER, binding + " has event actions that run only in a browser: " + clientOnly);
		}
	}

	/**
	 * Runs an availability check, turning its refusal into {@value #ACTION_NOT_OFFERED}.
	 *
	 * @param check the check, which throws {@link ActionUnavailableException} to refuse; must not be {@code null}
	 * @throws ConversationRefusal if the check refuses
	 */
	private static void refuseUnavailable(@Nonnull Runnable check) {
		try {
			check.run();
		}
		catch (ActionUnavailableException e) {
			throw ConversationRefusal.forbidden(ACTION_NOT_OFFERED, e.getMessage());
		}
	}

	/**
	 * Resolves the bean a lookup would offer for a bizId, refusing one it would not.
	 *
	 * <p>The lookup's list model (its model, its query, the reference's query, or the related document's default query,
	 * as the renderers choose) is given the conversation's bean and the lookup's filter parameters and parameters, as
	 * PrimeFaces' lookup list does, and filtered to the bizId: the record is offered when the list has it. The bean is
	 * then resolved as the browser's posted bizId is ({@link WebUtil#findReferencedBean}).
	 *
	 * @param field the lookup's field; must not be {@code null}
	 * @param document the document of the bean being set; must not be {@code null}
	 * @param attribute the association; must not be {@code null}
	 * @param bean the bean being set; must not be {@code null}
	 * @param binding the binding being set; must not be {@code null}
	 * @param bizId the bizId to set; must not be {@code null}
	 * @return the related bean; never {@code null}
	 * @throws ConversationRefusal {@value #NOT_OFFERED} if the lookup would not offer the record, or
	 * 			{@code unsupported} if the widget is not a lookup or its list cannot be filtered
	 * @throws Exception if the list fails or the bean cannot be resolved
	 */
	private @Nonnull Bean offeredBean(@Nonnull Field field,
										@Nonnull Document document,
										@Nonnull Attribute attribute,
										@Nonnull Bean bean,
										@Nonnull String binding,
										@Nonnull String bizId)
	throws Exception {
		if (! (field.getWidget() instanceof LookupDescription lookup)) {
			throw ConversationRefusal.unprocessable(ConversationValues.UNSUPPORTED, binding + " is not set with a lookup");
		}
		ListModel<Bean> model = lookupModel(lookup, document, binding);
		model.setBean(bean);
		Document drivingDocument = model.getDrivingDocument();
		Filter filter = model.getFilter();
		if ((drivingDocument == null) || (filter == null)) {
			throw ConversationRefusal.unprocessable(ConversationValues.UNSUPPORTED, "The lookup for " + binding + " cannot be filtered");
		}
		model.addParameters(drivingDocument, lookup.getFilterParameters(), lookup.getParameters());
		filter.addEquals(Bean.DOCUMENT_ID, bizId);
		model.setStartRow(0);
		model.setEndRow(1);
		List<Bean> rows = model.fetch().getRows();
		if ((rows == null) || rows.isEmpty() || (! bizId.equals(rows.get(0).getBizId()))) {
			throw ConversationRefusal.forbidden(NOT_OFFERED, "The lookup for " + binding + " does not offer " + bizId);
		}
		// The related document as the browser's apply resolves it
		Module module = customer.getModule(document.getOwningModuleName());
		TargetMetaData target = BindUtil.getMetaDataForBinding(customer, module, document, binding);
		Document relatedDocument = BindUtil.getRelatedDocument(customer, module, target.getDocument(), (Relation) attribute);
		return WebUtil.findReferencedBean(relatedDocument, bizId, persistence, bean, webContext);
	}

	/**
	 * Builds the list model a lookup lists its records with, as the renderers choose it.
	 *
	 * @param lookup the lookup; must not be {@code null}
	 * @param document the document of the view the lookup is in; must not be {@code null}
	 * @param binding the lookup's binding; must not be {@code null}
	 * @return a new list model; never {@code null}
	 * @throws MetaDataException if the lookup has no query to use
	 */
	private @Nonnull ListModel<Bean> lookupModel(@Nonnull LookupDescription lookup, @Nonnull Document document, @Nonnull String binding) {
		String modelName = lookup.getModelName();
		if (modelName != null) {
			return document.getListModel(customer, modelName, true);
		}
		return EXT.newListModel(lookupQuery(lookup, document, binding));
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
	 * Runs a custom server-side action as the edit servlet runs one the browser requests: refused unless the view
	 * offers it ({@link ActionAvailability}, unchanged), then the user's permission, the interceptors and the action.
	 *
	 * @param document the bean's document; must not be {@code null}
	 * @param view the bean's view; must not be {@code null}
	 * @param bean the conversation's bean; must not be {@code null}
	 * @param className the action's class (resource) name; must not be {@code null}
	 * @return the action's bean, now the conversation's bean; never {@code null}
	 * @throws Exception if the user may not run the action or the action fails
	 */
	private @Nonnull Bean runAction(@Nonnull Document document, @Nonnull View view, @Nonnull Bean bean, @Nonnull String className)
	throws Exception {
		refuseUnavailable(() -> ActionAvailability.check(user, document, view, uxui, bean, className));
		if (! user.canExecuteAction(document, className)) {
			throw new SecurityException(className, user.getName());
		}
		ServerSideAction<Bean> action;
		try {
			action = document.getServerSideAction(customer, className, true);
		}
		catch (@SuppressWarnings("unused") MetaDataException | ClassCastException e) {
			throw ConversationRefusal.unprocessable(ConversationValues.UNSUPPORTED, className + " is not a server-side action");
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
	 * Observes the bean, runs {@code postRender} and caches the conversation, as the edit servlet does after a change.
	 *
	 * @param bean the conversation's bean; must not be {@code null}
	 * @return the observation; never {@code null}
	 */
	private @Nonnull Map<String, Object> render(@Nonnull Bean bean) {
		Document document = document(bean);
		Map<String, Object> result = observation(bean, document, view(document, bean));
		postRender(document, bean);
		StateUtil.commitAndCacheConversation(webContext);
		return result;
	}

	/**
	 * Checks that the user can delete a persisted bean and retrieves the latest copy of it, as the edit servlet does.
	 *
	 * @param document the bean's document; must not be {@code null}
	 * @param bean the conversation's bean; must not be {@code null}
	 * @return the latest persisted copy; never {@code null}
	 * @throws SecurityException if the user cannot delete or read the bean
	 * @throws ValidationException if someone else deleted the bean
	 * @throws OptimisticLockException if someone else changed the bean
	 */
	private @Nonnull PersistentBean retrieveForDelete(@Nonnull Document document, @Nonnull PersistentBean bean) {
		if (! user.canDeleteDocument(document)) {
			throw new SecurityException("delete this data", user.getName());
		}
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
	 * Describes the bean as its view shows it: the title, the conversation, the document, the bean's bizId and whether
	 * it has been created (through {@code newInstance}) and persisted, the visible fields
	 * (binding, type, typed value, required, disabled, and a lookup's query or model), the actions the view offers
	 * (custom actions by class, then Save and Delete) and the messages the request raised.
	 *
	 * <p>Side effects: each action is checked with {@link ActionAvailability}, which logs a warning for each one the view
	 * does not offer.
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
		result.put(ConversationServlet.CONVERSATION_NAME, webContext.getWebId());
		result.put("title", BindUtil.formatMessage(view.getLocalisedTitle(), bean));
		result.put("module", document.getOwningModuleName());
		result.put("document", document.getName());
		result.put("bizId", bean.getBizId());
		result.put("created", Boolean.valueOf(bean.isCreated()));
		result.put("persisted", Boolean.valueOf(bean.isPersisted()));

		List<Field> visibleFields = ViewGuard.guard(user, document, view, uxui, bean).getVisibleFields();
		List<Map<String, Object>> fields = new ArrayList<>(visibleFields.size());
		for (Field field : visibleFields) {
			String binding = field.getBinding();
			Attribute attribute = attribute(document, binding);
			AttributeType type = attribute.getAttributeType();
			Map<String, Object> entry = new LinkedHashMap<>();
			entry.put("binding", binding);
			entry.put("type", type.name());
			if (ConversationValues.isSupported(type)) {
				entry.put("value", ConversationValues.encode(type, BindUtil.get(bean, binding)));
			}
			entry.put("required", Boolean.valueOf(attribute.isRequired()));
			entry.put("disabled", Boolean.valueOf(! field.isEnabled()));
			if (field.getWidget() instanceof LookupDescription lookup) {
				String modelName = lookup.getModelName();
				entry.put("lookup", (modelName == null) ? lookupQuery(lookup, document, binding).getName() : modelName);
			}
			fields.add(entry);
		}
		result.put("fields", fields);
		result.put("actions", availableActions(document, view, bean));

		List<Map<String, String>> messages = new ArrayList<>();
		List<Map<String, String>> growls = webContext.getGrowls();
		if (growls != null) {
			messages.addAll(growls);
		}
		List<Map<String, String>> viewMessages = webContext.getMessages();
		if (viewMessages != null) {
			messages.addAll(viewMessages);
		}
		result.put("messages", messages);
		return result;
	}

	/**
	 * Lists the actions the view offers the user for the bean: custom actions by class, in view order and once each,
	 * then {@code Save} and {@code Delete} when offered.
	 *
	 * @param document the bean's document; must not be {@code null}
	 * @param view the bean's view; must not be {@code null}
	 * @param bean the conversation's bean; must not be {@code null}
	 * @return a new mutable list; never {@code null}
	 */
	private @Nonnull List<String> availableActions(@Nonnull Document document, @Nonnull View view, @Nonnull Bean bean) {
		Set<String> result = new LinkedHashSet<>();
		for (Action action : view.getActions()) {
			String className = action.getResourceName();
			if ((action.getImplicitName() == null) && (className != null) && (! result.contains(className)) &&
					offered(() -> ActionAvailability.check(user, document, view, uxui, bean, className))) {
				result.add(className);
			}
		}
		for (ImplicitActionName implicitName : new ImplicitActionName[] {ImplicitActionName.Save, ImplicitActionName.Delete}) {
			if (offered(() -> ActionAvailability.check(user, document, view, uxui, bean, implicitName))) {
				result.add(implicitName.name());
			}
		}
		return new ArrayList<>(result);
	}

	/**
	 * Runs an availability check.
	 *
	 * @param check the check, which throws {@link ActionUnavailableException} to refuse; must not be {@code null}
	 * @return {@code true} if the check passes
	 */
	private static boolean offered(@Nonnull Runnable check) {
		try {
			check.run();
			return true;
		}
		catch (@SuppressWarnings("unused") ActionUnavailableException e) {
			return false;
		}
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
	 * Resolves the view the bean is shown in: the create view for a new bean, else the edit view.
	 *
	 * @param document the bean's document; must not be {@code null}
	 * @param bean the bean; must not be {@code null}
	 * @return the view; never {@code null}
	 */
	private @Nonnull View view(@Nonnull Document document, @Nonnull Bean bean) {
		return document.getView(uxui, customer, bean.isCreated() ? ViewType.edit.toString() : ViewType.create.toString());
	}

	/**
	 * Resolves the attribute a binding of the view names.
	 *
	 * @param document the view's document; must not be {@code null}
	 * @param binding the binding; must not be {@code null}
	 * @return the attribute; never {@code null}
	 * @throws ConversationRefusal {@code unsupported} if the binding names no attribute, such as an implicit one
	 */
	private @Nonnull Attribute attribute(@Nonnull Document document, @Nonnull String binding) {
		TargetMetaData target = BindUtil.getMetaDataForBinding(customer, customer.getModule(document.getOwningModuleName()), document, binding);
		Attribute result = target.getAttribute();
		if (result == null) {
			throw ConversationRefusal.unprocessable(ConversationValues.UNSUPPORTED, binding + " is not an attribute");
		}
		return result;
	}
}
