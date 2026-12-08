package org.skyve.impl.web.service.conversation;

import java.math.BigDecimal;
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
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.OptimisticLockException;
import org.skyve.domain.messages.OptimisticLockException.OperationType;
import org.skyve.domain.messages.SecurityException;
import org.skyve.domain.messages.ValidationException;
import org.skyve.domain.types.Decimal;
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
import org.skyve.impl.metadata.view.widget.bound.input.Combo;
import org.skyve.impl.metadata.view.widget.bound.input.InputWidget;
import org.skyve.impl.metadata.view.widget.bound.input.LookupDescription;
import org.skyve.impl.metadata.view.widget.bound.input.Radio;
import org.skyve.impl.metadata.view.widget.bound.input.Slider;
import org.skyve.impl.metadata.view.widget.bound.input.Spinner;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.web.AbstractWebContext;
import org.skyve.impl.web.WebUtil;
import org.skyve.impl.web.service.agent.AgentRefusal;
import org.skyve.impl.web.service.agent.AgentValues;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.controller.ImplicitActionName;
import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Attribute.AttributeType;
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
import org.skyve.util.Binder.TargetMetaData;
import org.skyve.util.OWASP;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Runs typed operations on one conversation, through the views the user would be shown, as the SmartClient edit
 * servlet runs the browser's requests: open, observe, set, get, action, save and delete.
 *
 * <p>Every operation works on the conversation's current bean and its view for the request's UX/UI (the create view
 * for a new bean, else the edit view), and first checks, as the edit servlet does on every request, that the user may
 * access the bean's document. {@code set} and {@code get} are guarded by {@link ViewGuard}; a value must be one the
 * widget offers (a lookup's records, a combo's or radio group's domain values, a spinner's or slider's range).
 * {@code action}, {@code save} and {@code delete} need a toolbar action, button or link the user can use
 * ({@link ActionAvailability#isDirectlyReachable}); an action that only an event fires runs only through the
 * {@code set} that fires it. A refusal is thrown as a {@link ConversationRefusal}; other failures propagate, and the
 * caller rolls back and does not cache the conversation.
 *
 * <p>Side effects: the operations that change the conversation (all but {@code observe} and {@code get}) run the
 * bizlet, interceptor and action code the browser's request would; the caller then answers and {@link #keep()}s the
 * conversation, which commits its transaction and caches it.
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
	/** The reason code of a number outside a spinner's or slider's range. */
	static final String OUT_OF_RANGE = "outOfRange";
	/** The observation's type of a field bound to an implicit attribute, such as {@code bizKey}. */
	static final String IMPLICIT = "implicit";
	/** The key of a growl's or message's text. */
	private static final String SUMMARY = "summary";
	/** The member that holds a binding's typed value. */
	private static final String VALUE = "value";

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
	/** Whether an operation changed the conversation, which {@link #keep()} then caches. */
	private boolean changed;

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
	 * @throws ConversationRefusal {@code badRequest} if there is no such module or document
	 * @throws Exception if the user may not open the document, the instance cannot be read, or application code fails
	 */
	@Nonnull Map<String, Object> open(@Nonnull String moduleName, @Nonnull String documentName, @Nullable String bizId)
	throws Exception {
		Document document;
		try {
			document = customer.getModule(moduleName).getDocument(customer, documentName);
		}
		catch (@SuppressWarnings("unused") MetaDataException e) {
			throw ConversationRefusal.unprocessable(ConversationServlet.BAD_REQUEST, "There is no document " + documentName + " in module " + moduleName);
		}
		checkAccess(document);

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
	 * Sets a binding to a typed value as the user would by entering the field, typing or picking the value and leaving
	 * the field, in the order a browser produces: the view must show an enabled input widget for it (for a lookup, with
	 * its pick, or when clearing its clear, enabled); its focus handler's event actions run against the value as it
	 * was; the value is assigned; then its change and blur handlers' event actions run, in that order (for a lookup,
	 * which takes no focus, its picked handler's, or when clearing its cleared handler's). {@code <rerender>} runs
	 * {@link Bizlet#preRerender(String, Bean, org.skyve.web.WebContext)} with the binding as the source, and
	 * {@code <server>} runs its action as {@link #action(String)} does, but without needing a toolbar action, button or
	 * link, as the widget's event is what fires it; handlers after an action that replaces the bean run against the new
	 * bean's document and view. When focus handlers ran, the widget is guarded again as they left the view, as the
	 * browser shows it before the user types.
	 *
	 * <p>Refused before anything is assigned when the guard refuses the binding, the value is of the wrong type, a
	 * handler holds a client-only event action, or the value is not one the widget offers: an association's record its
	 * lookup would not list, a combo's or radio group's value outside its domain values for the bean, or a spinner's or
	 * slider's number outside its declared minimum and maximum. A refusal after focus handlers ran rolls them back with
	 * the request.
	 *
	 * @param binding the binding as the view declares it; must not be {@code null}
	 * @param json the typed JSON value (see {@link AgentValues}), or {@code null} to clear
	 * @return the observation; never {@code null}
	 * @throws Exception if application code fails
	 */
	@Nonnull Map<String, Object> set(@Nonnull String binding, @Nullable Object json) throws Exception {
		Bean bean = webContext.getCurrentBean();
		Document document = accessibleDocument(bean);
		View view = view(document, bean);
		boolean clearing = (json == null);
		Field field = settableField(ViewGuard.guard(user, document, view, uxui, bean), binding, clearing);

		Attribute attribute = attribute(document, binding);
		Object value;
		try {
			value = AgentValues.decode(attribute, binding, json);
		}
		catch (AgentRefusal e) {
			throw ConversationRefusal.unprocessable(e.getCode(), e.getMessage());
		}
		List<EventAction> focusActions = field.getFocusActions();
		refuseClientOnly(binding, focusActions);
		List<EventAction> setActions = field.getSetActions(clearing);
		refuseClientOnly(binding, setActions);
		if (! focusActions.isEmpty()) {
			bean = handle(binding, document, view, bean, focusActions);
			document = document(bean);
			view = view(document, bean);
			field = settableField(ViewGuard.guard(user, document, view, uxui, bean), binding, clearing);
			setActions = field.getSetActions(clearing);
			refuseClientOnly(binding, setActions);
		}
		if (value != null) {
			value = (attribute.getAttributeType() == AttributeType.association) ?
						offeredBean(field, document, attribute, bean, binding, (String) value) :
						offeredValue(field, document, bean, binding, value);
		}
		BindUtil.populateProperty(user, bean, binding, value, true);
		return changed(handle(binding, document, view, bean, setActions));
	}

	/**
	 * Runs the event actions of a widget's handlers, in order.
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
				result = runAction(resultDocument, result, Objects.requireNonNull(viewAction.getResourceName(), "The event's action class"));
				// the action can replace the bean, so the handlers that follow work on its document
				resultDocument = document(result);
			}
		}
		return result;
	}

	/**
	 * Reads a binding the view shows, enabled or not.
	 *
	 * @param binding the binding as the view declares it; must not be {@code null}
	 * @return the observation, with the typed value under {@code value}; never {@code null}
	 */
	@Nonnull Map<String, Object> get(@Nonnull String binding) {
		Bean bean = webContext.getCurrentBean();
		Document document = accessibleDocument(bean);
		View view = view(document, bean);
		Refusal refusal = ViewGuard.guard(user, document, view, uxui, bean).refuseGet(binding);
		if (refusal != null) {
			throw refusal(refusal, binding);
		}
		AttributeType type = attribute(document, binding).getAttributeType();
		if (! AgentValues.isSupported(type)) {
			throw ConversationRefusal.unprocessable(AgentRefusal.UNSUPPORTED, binding + " is a " + type + ", which a conversation cannot read yet");
		}
		Map<String, Object> result = observation(bean, document, view);
		result.put(VALUE, AgentValues.encode(type, BindUtil.get(bean, binding)));
		return result;
	}

	/**
	 * Runs a custom server-side action that the view offers the user directly, as the browser's toolbar, button or link
	 * does. An action that only an event handler fires is refused here: it runs only through the {@link #set} that fires
	 * it.
	 *
	 * @param className the action's class (resource) name, as the browser requests it; must not be {@code null}
	 * @return the observation; never {@code null}
	 * @throws ConversationRefusal {@value #ACTION_NOT_OFFERED} if no toolbar action, button or link offers it
	 * @throws Exception if the user may not run the action or the action fails
	 */
	@Nonnull Map<String, Object> action(@Nonnull String className) throws Exception {
		Bean bean = webContext.getCurrentBean();
		Document document = accessibleDocument(bean);
		if (! ActionAvailability.isDirectlyReachable(user, document, view(document, bean), uxui, bean, className)) {
			throw ConversationRefusal.forbidden(ACTION_NOT_OFFERED, className + " is not offered by the view");
		}
		return changed(runAction(document, bean, className));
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
		Document document = accessibleDocument(bean);
		refuseUnoffered(document, bean, ImplicitActionName.Save);
		Bean saved = preExecute(ImplicitActionName.Save, document, bean);
		if (! (saved instanceof PersistentBean persistent)) {
			throw ConversationRefusal.unprocessable(AgentRefusal.UNSUPPORTED, document.getName() + " is not persistent and cannot be saved");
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
	 * offers Delete, the user may delete it, it has not been changed or deleted by someone else since it was read, and
	 * the bizlet's {@code preExecute} for Delete runs before the delete.
	 *
	 * @throws Exception if the user may not delete the bean, it changed since it was read, or application code fails
	 */
	void delete() throws Exception {
		Bean bean = webContext.getCurrentBean();
		Document document = accessibleDocument(bean);
		refuseUnoffered(document, bean, ImplicitActionName.Delete);

		boolean persisted = (bean instanceof PersistentBean) && bean.isPersisted();
		Bean beanToDelete = persisted ? retrieveForDelete(document, (PersistentBean) bean) : bean;
		beanToDelete = preExecute(ImplicitActionName.Delete, document, beanToDelete);
		if (persisted) {
			persistence.delete(document, (PersistentBean) beanToDelete);
		}
		postRender(document, beanToDelete);
		changed = true;
	}

	/**
	 * Commits the conversation's transaction and caches the conversation, if an operation changed it, as the edit
	 * servlet does once its answer is built.
	 */
	void keep() {
		if (changed) {
			StateUtil.commitAndCacheConversation(webContext);
		}
	}

	/**
	 * Checks that the user may access a document, as the edit servlet does on every request.
	 *
	 * @param document the document; must not be {@code null}
	 * @throws SecurityException if the user may not access the document or its views
	 */
	private void checkAccess(@Nonnull Document document) {
		String moduleName = document.getOwningModuleName();
		String documentName = document.getName();
		EXT.checkAccess(user, UserAccess.singular(moduleName, documentName), uxui);
		if (! user.canAccessDocument(document)) {
			throw new SecurityException(documentName + " in module " + moduleName, user.getName());
		}
	}

	/**
	 * Resolves the document of the conversation's bean, checking that the user may still access it.
	 *
	 * @param bean the conversation's bean; must not be {@code null}
	 * @return the document; never {@code null}
	 * @throws SecurityException if the user may not access the document or its views
	 */
	private @Nonnull Document accessibleDocument(@Nonnull Bean bean) {
		Document result = document(bean);
		checkAccess(result);
		return result;
	}

	/**
	 * Returns the field the user can set for a binding.
	 *
	 * @param guard the view's guard for the bean; must not be {@code null}
	 * @param binding the binding as the view declares it; must not be {@code null}
	 * @param clearing {@code true} when the value is being cleared
	 * @return the field; never {@code null}
	 * @throws ConversationRefusal if the guard refuses the set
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
	private static @Nonnull ConversationRefusal refusal(@Nonnull Refusal refusal, @Nonnull String binding) {
		String reason = switch (refusal) {
			case NOT_ON_VIEW -> " is not on the view";
			case INVISIBLE -> " is not visible";
			case DISABLED -> " is disabled";
		};
		return ConversationRefusal.forbidden(refusal.getCode(), binding + reason);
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
	 * Refuses a built-in action that no toolbar action, button or link of the bean's view offers the user.
	 *
	 * @param document the bean's document; must not be {@code null}
	 * @param bean the conversation's bean; must not be {@code null}
	 * @param implicitName the built-in action; must not be {@code null}
	 * @throws ConversationRefusal {@value #ACTION_NOT_OFFERED} if the view does not offer the action
	 */
	private void refuseUnoffered(@Nonnull Document document, @Nonnull Bean bean, @Nonnull ImplicitActionName implicitName) {
		if (! ActionAvailability.isDirectlyReachable(user, document, view(document, bean), uxui, bean, implicitName)) {
			throw ConversationRefusal.forbidden(ACTION_NOT_OFFERED, implicitName + " is not offered by the view");
		}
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
	 * @throws ConversationRefusal {@value #NOT_OFFERED} for a value outside the domain, or {@value #OUT_OF_RANGE} for a
	 * 			number outside the range
	 */
	private @Nonnull Object offeredValue(@Nonnull Field field,
											@Nonnull Document document,
											@Nonnull Bean bean,
											@Nonnull String binding,
											@Nonnull Object value) {
		InputWidget widget = field.getWidget();
		if ((widget instanceof Combo) || (widget instanceof Radio)) {
			if (! offers(domainValues(document, bean, binding), value)) {
				throw ConversationRefusal.forbidden(NOT_OFFERED, binding + " does not offer " + AgentValues.code(value));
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
	 * @return the domain values; never {@code null}
	 * @throws ConversationRefusal {@value #NOT_OFFERED} for a dynamic domain whose owning bean is not set
	 */
	private @Nonnull List<DomainValue> domainValues(@Nonnull Document document, @Nonnull Bean bean, @Nonnull String binding) {
		TargetMetaData target = BindUtil.getMetaDataForBinding(customer, customer.getModule(document.getOwningModuleName()), document, binding);
		Attribute attribute = Objects.requireNonNull(target.getAttribute(), "A bound attribute the guard let through");
		int lastDot = binding.lastIndexOf('.');
		Bean owningBean = (lastDot < 0) ? bean : (Bean) BindUtil.get(bean, binding.substring(0, lastDot));
		return domainValues(customer, (DocumentImpl) target.getDocument(), attribute, owningBean, binding);
	}

	/**
	 * Obtains an attribute's domain values for its owning bean, as the renderers do. A dynamic domain whose owning bean
	 * is not set (a compound binding through an empty association) offers nothing, as the browser's list is then
	 * empty, and is refused rather than its bizlet being asked for a {@code null} bean.
	 *
	 * @param customer the user's customer; must not be {@code null}
	 * @param owningDocument the document that declares the attribute; must not be {@code null}
	 * @param attribute the bound attribute; must not be {@code null}
	 * @param owningBean the bean that holds the attribute, or {@code null} if the binding's owner is not set
	 * @param binding the binding being set; must not be {@code null}
	 * @return the domain values; never {@code null}
	 * @throws ConversationRefusal {@value #NOT_OFFERED} for a dynamic domain with no owning bean
	 */
	static @Nonnull List<DomainValue> domainValues(@Nonnull CustomerImpl customer,
													@Nonnull DocumentImpl owningDocument,
													@Nonnull Attribute attribute,
													@Nullable Bean owningBean,
													@Nonnull String binding) {
		DomainType domainType = attribute.getDomainType();
		if ((owningBean == null) && (domainType == DomainType.dynamic)) {
			throw ConversationRefusal.forbidden(NOT_OFFERED, binding + " offers nothing until its owner is set");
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
	 * @throws ConversationRefusal {@value #OUT_OF_RANGE} if the number is outside the range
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
	 * @throws ConversationRefusal {@value #OUT_OF_RANGE} if the number is outside the range
	 */
	private static void refuseOutOfRange(@Nullable Double min, @Nullable Double max, @Nonnull String binding, @Nonnull Object value) {
		BigDecimal number = (value instanceof Decimal decimal) ? decimal.bigDecimalValue() : BigDecimal.valueOf(((Number) value).longValue());
		if (((min != null) && (number.compareTo(BigDecimal.valueOf(min.doubleValue())) < 0)) ||
				((max != null) && (number.compareTo(BigDecimal.valueOf(max.doubleValue())) > 0))) {
			throw ConversationRefusal.forbidden(OUT_OF_RANGE, binding + " must be from " + min + " to " + max);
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
			throw ConversationRefusal.unprocessable(AgentRefusal.UNSUPPORTED, binding + " is not set with a lookup");
		}
		ListModel<Bean> model = lookupModel(lookup, document, binding);
		model.setBean(bean);
		Document drivingDocument = model.getDrivingDocument();
		Filter filter = model.getFilter();
		if ((drivingDocument == null) || (filter == null)) {
			throw ConversationRefusal.unprocessable(AgentRefusal.UNSUPPORTED, "The lookup for " + binding + " cannot be filtered");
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
			throw ConversationRefusal.unprocessable(AgentRefusal.UNSUPPORTED, className + " is not a server-side action");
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
	 */
	private @Nonnull Map<String, Object> changed(@Nonnull Bean bean) {
		Document document = document(bean);
		Map<String, Object> result = observation(bean, document, view(document, bean));
		postRender(document, bean);
		changed = true;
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
		String userName = user.getName();
		if (! user.canDeleteDocument(document)) {
			throw new SecurityException("delete this data", userName);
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
			throw new SecurityException("read this data", userName);
		}
		OptimisticLock lock = Objects.requireNonNull(result.getBizLock(), "The persisted bean's optimistic lock");
		if (! lock.equals(bean.getBizLock())) {
			throw new OptimisticLockException(user, OperationType.delete, lock);
		}
		return result;
	}

	/**
	 * Describes the bean as its view shows it: the title, the conversation, the document, the bean's bizId, whether it
	 * is {@code created} and {@code persisted}, the visible fields (binding, type, typed value, required, disabled, and
	 * a lookup's query or model), the actions the view offers the user directly (custom actions by class, then Save and
	 * Delete) and the messages the request raised.
	 *
	 * <p>{@code created} is {@link Bean#isCreated()}: true for any bean made through {@code newInstance}, saved or not,
	 * which is what selects the edit view rather than the create view; {@code persisted} tells a saved bean from a new
	 * one.
	 *
	 * <p>Side effects: none beyond evaluating the view's conditions; an action the view does not offer is left out
	 * without logging.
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
			Attribute attribute = targetAttribute(document, binding);
			Object value = BindUtil.get(bean, binding);
			Map<String, Object> entry = new LinkedHashMap<>();
			entry.put("binding", binding);
			if (attribute == null) {
				// an implicit attribute (bizKey, bizId...), which the browser shows as text and never posts back
				entry.put("type", IMPLICIT);
				entry.put(VALUE, (value == null) ? null : value.toString());
				entry.put("required", Boolean.FALSE);
				entry.put("disabled", Boolean.TRUE);
			}
			else {
				AttributeType type = attribute.getAttributeType();
				entry.put("type", type.name());
				if (AgentValues.isSupported(type)) {
					entry.put(VALUE, AgentValues.encode(type, value));
				}
				entry.put("required", Boolean.valueOf(attribute.isRequired()));
				entry.put("disabled", Boolean.valueOf(! field.isEnabled()));
			}
			if (field.getWidget() instanceof LookupDescription lookup) {
				String modelName = lookup.getModelName();
				entry.put("lookup", (modelName == null) ? lookupQuery(lookup, document, binding).getName() : modelName);
			}
			fields.add(entry);
		}
		result.put("fields", fields);
		result.put("actions", availableActions(document, view, bean));

		List<Map<String, String>> messages = new ArrayList<>();
		addTexts(messages, webContext.getGrowls());
		addTexts(messages, webContext.getMessages());
		result.put("messages", messages);
		return result;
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
				String summary = message.get(SUMMARY);
				if (summary != null) {
					text.put(SUMMARY, OWASP.messageText(summary));
				}
				result.add(text);
			}
		}
	}

	/**
	 * Lists the actions the view offers the user directly for the bean (a toolbar action, button or link, see
	 * {@link ActionAvailability#isDirectlyReachable}): custom actions by class, in view order and once each, then
	 * {@code Save} and {@code Delete} when offered.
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
					ActionAvailability.isDirectlyReachable(user, document, view, uxui, bean, className)) {
				result.add(className);
			}
		}
		for (ImplicitActionName implicitName : new ImplicitActionName[] {ImplicitActionName.Save, ImplicitActionName.Delete}) {
			if (ActionAvailability.isDirectlyReachable(user, document, view, uxui, bean, implicitName)) {
				result.add(implicitName.name());
			}
		}
		return new ArrayList<>(result);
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
	 * Resolves the attribute a binding of the view names, if it names a declared one.
	 *
	 * @param document the view's document; must not be {@code null}
	 * @param binding the binding; must not be {@code null}
	 * @return the attribute, or {@code null} for an implicit one (such as {@code bizKey})
	 */
	private @Nullable Attribute targetAttribute(@Nonnull Document document, @Nonnull String binding) {
		return BindUtil.getMetaDataForBinding(customer, customer.getModule(document.getOwningModuleName()), document, binding).getAttribute();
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
		Attribute result = targetAttribute(document, binding);
		if (result == null) {
			throw ConversationRefusal.unprocessable(AgentRefusal.UNSUPPORTED, binding + " is not an attribute");
		}
		return result;
	}
}
