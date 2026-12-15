package org.skyve.impl.web.service.agent;

import java.io.IOException;
import java.io.Serializable;
import java.math.BigDecimal;
import java.util.ArrayList;
import java.util.Base64;
import java.util.HashMap;
import java.util.IdentityHashMap;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.SortedMap;
import java.util.TreeMap;

import org.hibernate.collection.spi.PersistentCollection;
import org.skyve.EXT;
import org.skyve.content.AttachmentContent;
import org.skyve.content.ContentManager;
import org.skyve.domain.Bean;
import org.skyve.domain.HierarchicalBean;
import org.skyve.domain.PersistentBean;
import org.skyve.domain.app.AppConstants;
import org.skyve.domain.messages.ActionUnavailableException;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.NoResultsException;
import org.skyve.domain.messages.OptimisticLockException;
import org.skyve.domain.messages.OptimisticLockException.OperationType;
import org.skyve.domain.messages.SecurityException;
import org.skyve.domain.messages.ValidationException;
import org.skyve.domain.types.Decimal;
import org.skyve.domain.types.OptimisticLock;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.dialog.DialogsProtocol;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.metadata.model.document.field.LengthField;
import org.skyve.impl.metadata.view.ActionAvailability;
import org.skyve.impl.metadata.view.ActionAvailability.Offer;
import org.skyve.impl.metadata.view.ViewActionPrivileges;
import org.skyve.impl.metadata.view.ViewGuard;
import org.skyve.impl.metadata.view.ViewGuard.Cell;
import org.skyve.impl.metadata.view.ViewGuard.ClientOverrides;
import org.skyve.impl.metadata.view.ViewGuard.Display;
import org.skyve.impl.metadata.view.ViewGuard.Field;
import org.skyve.impl.metadata.view.ViewGuard.Grid;
import org.skyve.impl.metadata.view.ViewGuard.Grid.Operation;
import org.skyve.impl.metadata.view.ViewGuard.Refusal;
import org.skyve.impl.metadata.view.ViewGuard.TabState;
import org.skyve.impl.metadata.view.ViewGuard.Zoomable;
import org.skyve.impl.metadata.view.event.EventAction;
import org.skyve.impl.metadata.view.event.RerenderEventAction;
import org.skyve.impl.metadata.view.event.ServerSideActionEventAction;
import org.skyve.impl.metadata.view.widget.Blurb;
import org.skyve.impl.metadata.view.widget.Link;
import org.skyve.impl.metadata.view.widget.bound.Label;
import org.skyve.impl.metadata.view.widget.bound.input.Combo;
import org.skyve.impl.metadata.view.widget.bound.input.ContentSignature;
import org.skyve.impl.metadata.view.widget.bound.input.ContentUpload;
import org.skyve.impl.metadata.view.widget.bound.input.InputWidget;
import org.skyve.impl.metadata.view.widget.bound.input.LookupDescription;
import org.skyve.impl.metadata.view.widget.bound.input.LookupDescriptionColumn;
import org.skyve.impl.metadata.view.widget.bound.input.MembershipWidget;
import org.skyve.impl.metadata.view.widget.bound.input.Radio;
import org.skyve.impl.metadata.view.widget.bound.input.Slider;
import org.skyve.impl.metadata.view.widget.bound.input.Spinner;
import org.skyve.impl.metadata.view.widget.bound.tabular.AbstractListWidget;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.ValidationUtil;
import org.skyve.impl.web.WebUtil;
import org.skyve.impl.web.content.UploadCategory;
import org.skyve.impl.web.content.UploadChecks;
import org.skyve.impl.web.faces.views.FacesContentUtil;
import org.skyve.impl.web.service.agent.AgentQuery.Column;
import org.skyve.impl.web.service.agent.AgentWebContext.Frame;
import org.skyve.impl.web.service.agent.AgentWebContext.FrameKind;
import org.skyve.impl.web.service.agent.AgentWebContext.PendingQuestion;
import org.skyve.impl.web.service.agent.PolicyGate.Held;
import org.skyve.impl.web.service.agent.PolicyGate.Hold;
import org.skyve.impl.web.service.smartclient.SmartClientEditServlet;
import org.skyve.metadata.MetaData;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.controller.AgentPolicy;
import org.skyve.metadata.controller.ImplicitActionName;
import org.skyve.metadata.controller.ServerSideAction;
import org.skyve.metadata.controller.ServerSideActionResult;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.model.Attribute.Sensitivity;
import org.skyve.metadata.model.document.Bizlet;
import org.skyve.metadata.model.document.Bizlet.DomainValue;
import org.skyve.metadata.model.document.Collection;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.document.DomainType;
import org.skyve.metadata.model.document.Inverse;
import org.skyve.metadata.model.document.Reference;
import org.skyve.metadata.model.document.Relation;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.query.MetaDataQueryDefinition;
import org.skyve.metadata.router.UxUi;
import org.skyve.metadata.user.User;
import org.skyve.metadata.user.UserAccess;
import org.skyve.metadata.view.Action;
import org.skyve.metadata.view.View;
import org.skyve.metadata.view.View.ViewType;
import org.skyve.metadata.view.model.list.Filter;
import org.skyve.metadata.view.model.list.ListModel;
import org.skyve.metadata.view.model.list.Page;
import org.skyve.metadata.view.widget.FilterParameter;
import org.skyve.metadata.view.widget.bound.Parameter;
import org.skyve.persistence.DocumentQuery;
import org.skyve.util.Binder.TargetMetaData;
import org.skyve.util.OWASP;
import org.skyve.util.Util;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Runs typed operations on one agent conversation, through the views the user would be shown, as the SmartClient edit
 * servlet runs the browser's requests: open, observe, set, get, action, find, save, ok, cancel and delete at the
 * record; zoomIn, add, remove, select, rows and zoomOut on its grids, lookups and associations.
 *
 * <p>Every operation works on the conversation's current bean and its view for the UX/UI {@value UxUi#AGENT_NAME} (the
 * create view for a new bean, else the edit view), which admin's router declares, so that the generic view is used
 * unless an application has an {@code agent} view. The current bean is the top frame's when the conversation is zoomed into a
 * data grid's row, an association, a lookup's record or a list grid's record ({@link AgentWebContext.Frame}), else the
 * record. Every operation first checks that the user may open the bean's document in the agent UX/UI and access it, as the
 * edit servlet checks on every request; {@code admin.AgentToken} is never opened, so that an agent cannot issue or
 * read tokens. {@code set} and {@code get} are guarded by {@link ViewGuard}, and a binding to a {@code secret}
 * attribute is answered as not on the view; a value must be one the widget offers (a lookup's records, a combo's or
 * radio group's domain values, a spinner's or slider's range). Grid operations need the grid to offer them, and the
 * user's rights on the rows' document. {@code action}, {@code save}, {@code ok} and {@code delete} need a toolbar
 * action, button or link the user can use ({@link ActionAvailability#directOffer}); one the view shows but disables is
 * refused {@code disabled}, as a disabled field is, and an action that only an event fires runs only through the
 * operation that fires it. An action or delete the view asks the user to confirm needs
 * {@code confirmed}. An action is tagged by its {@link ServerSideAction#getAgentPolicy() agent policy}, Java and
 * metadata actions alike: one tagged {@code never} is refused wherever it is reached (a button, or a handler of a
 * field, grid or lookup); a delete, or an action tagged {@code human}, holds the whole call for the person's own
 * confirmation. A refusal is thrown as an {@link AgentRefusal}; other failures propagate, and the
 * caller rolls back and does not keep the conversation. The frames are walked, pushed and popped by the call's
 * {@link FrameStack}, and the policy is checked and the call held by its {@link PolicyGate}.
 *
 * <p>Questions: {@code set}, {@code action}, {@code save}, {@code ok}, {@code delete}, {@code add}, {@code remove},
 * {@code select} and {@code zoomOut} mark the request askable ({@link DialogsProtocol#markAskable()}), as the browsers
 * mark the requests they can resend, so that application code they run may ask a question, which throws out of the
 * operation for the caller to keep as a pending question. The request is unmarked once the operation's work is done,
 * before its observation is built and before {@code postRender}, and before a list grid's record is opened (a form
 * load), so that a question from there, or from {@code open}, fails loudly, as in the browser. The answers so far are
 * the caller's to set on the request ({@link DialogsProtocol#setAnswers}).
 *
 * <p>Side effects: the operations that change the conversation (all but {@code observe}, {@code get},
 * {@code find} and {@code rows}) run the bizlet, interceptor and action code the browser's request would, with the audit context
 * (the action's name and the conversation's key) set on the persistence; the caller then answers and keeps the
 * conversation when {@link #isChanged()}, and clears the audit context.
 *
 * <p>Threading: thread-confined; one instance per request, on the thread that holds the conversation's persistence.
 */
final class ConversationEngine {
	/** The observation's type of a field bound to an implicit attribute, such as {@code bizKey}. */
	static final String IMPLICIT = "implicit";
	/** The most options a combo or radio group is observed with. */
	static final int MAX_OPTIONS = 200;
	/** The action name the audit records for a save, by Save or by OK. */
	static final String SAVE_ACTION = ImplicitActionName.Save.name();
	/** The action name the audit records for a delete. */
	static final String DELETE_ACTION = ImplicitActionName.Delete.name();
	/** The {@code admin.Audit} attribute that records the task run, whose length bounds a run's value. */
	private static final String AUDIT_TASK_RUN = "taskRun";
	/** The name of a cancel, for a refusal. */
	private static final String CANCEL_ACTION = ImplicitActionName.Cancel.name();
	/** The i18n key of the renderers' confirmation of a delete, given the document's singular alias. */
	private static final String DELETE_CONFIRMATION_KEY = "ui.delete.confirmation";
	/** The resource of a refused update, as the edit servlets name it. */
	private static final String UPDATE_THIS_DATA = "update this data";
	/** What the user may not do without the right to delete a document. */
	private static final String DELETE_THIS_DATA = "delete this data";
	/** The resource of a refused create, as the edit servlets name it. */
	private static final String CREATE_THIS_DATA = "create this data";
	/** The resource of a refused read, as the edit servlets name it. */
	private static final String READ_THIS_DATA = "read this data";

	/** The end of the refusal of a zoom into an association with no record. */
	private static final String EMPTY_ASSOCIATION = " has no record to zoom into: a lookup's New (add) makes one";

	/**
	 * The most rows of a list that cannot be filtered (a list model with no filter) read to find a row: 10,000 rows,
	 * 50 pages of {@value AgentToolNames#MAX_ROWS_LIMIT}, which bounds the work of a {@code select} or {@code zoomIn} of a
	 * row the list does not hold, while being far more rows than a person scrolls through in a list grid.
	 */
	static final int MAX_SCAN_ROWS = 10_000;

	/** The requesting user. */
	private final @Nonnull User user;
	/** The user's customer. */
	private final @Nonnull CustomerImpl customer;
	/** The conversation. */
	private final @Nonnull AgentWebContext webContext;
	/** The conversation's persistence, begun for this request and the thread's. */
	private final @Nonnull AbstractPersistence persistence;
	/** The agent task run the request is a call of, which the audit records, or {@code null} for none. */
	private final @Nullable String taskRun;
	/** The conversation's zoom stack. */
	private final @Nonnull FrameStack frames;
	/** The agent policy of the actions the call reaches, and its hold for the person's confirmation. */
	private final @Nonnull PolicyGate gate;
	/** Whether an operation changed the conversation, which the caller then keeps. */
	private boolean changed;
	/** Whether an operation ended the conversation (a delete or ok of the record), which the caller then forgets. */
	private boolean ended;
	/** The record the call opens in a new conversation, or {@code null} for none. */
	private @Nullable Opening opening;

	/**
	 * A record a list grid's zoom or add opens in a new conversation, as the browser opens it in a new view.
	 *
	 * @param moduleName the record's module; never {@code null}
	 * @param documentName the record's document; never {@code null}
	 * @param bizId the record's bizId, or {@code null} for a new record
	 * @param parameters for a new record, the grid's parameters, by binding, as display text, for
	 * 			{@link SmartClientEditServlet#applyNewParameters}; never {@code null}
	 */
	record Opening(@Nonnull String moduleName,
					@Nonnull String documentName,
					@Nullable String bizId,
					@Nonnull SortedMap<String, Object> parameters) {}

	/**
	 * Creates the engine for one request on a conversation.
	 *
	 * @param user the requesting user, set on the persistence; must not be {@code null}
	 * @param webContext the conversation; must not be {@code null}
	 * @param persistence the conversation's persistence, begun; must not be {@code null}
	 * @param confirmedRuns what the person confirmed for this call (how many times each held operation may run, by its
	 * 			key), empty for a call they were not asked about; must not be {@code null}
	 * @param taskRun the agent task run the request is a call of ({@link org.skyve.agent.AgentPrincipal#taskRun()}),
	 * 			which the audit rows written by the request's operations record (those that also record the
	 * 			conversation), or {@code null} for a call no task run made
	 * @throws IllegalArgumentException if the task run is longer than {@code admin.Audit}'s {@code taskRun} attribute
	 */
	ConversationEngine(@Nonnull User user,
						@Nonnull AgentWebContext webContext,
						@Nonnull AbstractPersistence persistence,
						@Nonnull Map<String, Integer> confirmedRuns,
						@Nullable String taskRun) {
		this.user = user;
		this.customer = (CustomerImpl) user.getCustomer();
		this.webContext = webContext;
		this.persistence = persistence;
		if (taskRun != null) {
			refuseTooLong(customer, taskRun);
		}
		this.taskRun = taskRun;
		frames = new FrameStack(user, customer, webContext, persistence);
		gate = new PolicyGate(user, customer, confirmedRuns);
	}

	/**
	 * Refuses a task run longer than the audit column that records it ({@code admin.Audit}'s {@code taskRun}
	 * attribute, by its metadata), rather than let each audited save of the run fail in the database or, on some
	 * databases, keep a cut value: the runner cuts its value to fit.
	 *
	 * @param customer the user's customer; must not be {@code null}
	 * @param taskRun the task run; must not be {@code null}
	 * @throws IllegalArgumentException if the task run is longer than the attribute, naming both lengths
	 */
	private static void refuseTooLong(@Nonnull CustomerImpl customer, @Nonnull String taskRun) {
		Module admin = customer.getModule(AppConstants.ADMIN_MODULE_NAME);
		Document audit = admin.getDocument(customer, AppConstants.AUDIT_DOCUMENT_NAME);
		LengthField field = (LengthField) Objects.requireNonNull(audit.getAttribute(AUDIT_TASK_RUN), "admin.Audit.taskRun");
		int limit = field.getLength();
		int length = taskRun.length();
		if (length > limit) {
			throw new IllegalArgumentException("The task run is " + length + " characters; admin.Audit.taskRun holds " + limit);
		}
	}

	/**
	 * Indicates whether an operation changed the conversation, which the caller then keeps.
	 *
	 * @return {@code true} once an operation other than observe, get, find, rows or download has answered
	 */
	boolean isChanged() {
		return changed;
	}

	/**
	 * Indicates whether an operation ended the conversation: a delete or ok of the record, which the caller then
	 * commits and forgets.
	 *
	 * @return {@code true} if the conversation ended, or reading the conversation below a list grid's record again found
	 * 			that it cannot go on
	 */
	boolean isEnded() {
		return ended || frames.isEnded();
	}

	/**
	 * Returns what the call holds for the person's confirmation, once it was refused
	 * {@value AgentRefusal#HUMAN_CONFIRMATION_REQUIRED}.
	 *
	 * @return the hold, or {@code null} if the call holds nothing
	 */
	@Nullable Hold getHold() {
		return gate.getHold();
	}

	/**
	 * Returns the record the call opens in a new conversation, as a list grid's zoom or add does when the grid does
	 * not continue the conversation; the caller then opens it with {@link #open(Opening)} on a new conversation, and
	 * leaves this one as it was.
	 *
	 * @return the record to open, or {@code null} for none
	 */
	@Nullable Opening getOpening() {
		return opening;
	}

	/**
	 * Returns a short plain-text title of the record the call is on now (the frame's bean), as a hold names it
	 * ({@link PolicyGate#title}): for a question the call asked, which names the record as the call had it when it
	 * asked.
	 *
	 * @return the title; never {@code null}
	 */
	@Nonnull String title() {
		Bean bean = frames.currentBean();
		return gate.title(document(bean), bean);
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
		return open(new Opening(moduleName, documentName, bizId, new TreeMap<>()));
	}

	/**
	 * Opens a record as {@link #open(String, String, String)} does, with a new record given the parameters of the
	 * list grid it was added from, as the browser's new view applies them
	 * ({@link SmartClientEditServlet#applyNewParameters}): those the record's view declares as its parameters.
	 *
	 * @param opened the record to open; must not be {@code null}
	 * @return the observation; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#NOT_FOUND} as {@link #open(String, String, String)} does
	 * @throws Exception if the user may not open the document, the instance cannot be read, or application code fails
	 */
	@Nonnull Map<String, Object> open(@Nonnull Opening opened) throws Exception {
		Bean bean = load(opened);
		webContext.setCurrentBean(bean);
		answered(bean);
		return changed(bean);
	}

	/**
	 * Reads or makes a record as {@link #open(Opening)} opens it, running the bizlet's {@code preExecute} for New or
	 * Edit with no parent, as the browser's form load does.
	 *
	 * @param opened the record; must not be {@code null}
	 * @return the record, as the bizlet returns it; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#NOT_FOUND} as {@link #open(String, String, String)} does
	 * @throws Exception if the user may not open the document, the instance cannot be read, or application code fails
	 */
	private @Nonnull Bean load(@Nonnull Opening opened) throws Exception {
		String moduleName = opened.moduleName();
		String documentName = opened.documentName();
		String bizId = opened.bizId();
		Module module;
		Document document;
		try {
			module = customer.getModule(moduleName);
			document = module.getDocument(customer, documentName);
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
			SmartClientEditServlet.applyNewParameters(customer, user, persistence, module, document, bean, opened.parameters(), UxUi.AGENT_NAME);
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
		return preExecute(implicitAction, document, bean, null);
	}

	/**
	 * Observes the conversation's bean through its view, changing nothing.
	 *
	 * @return the observation; never {@code null}
	 */
	@Nonnull Map<String, Object> observe() {
		Bean bean = frames.currentBean();
		Document document = accessibleDocument(bean);
		return observation(bean, document, view(document, bean));
	}

	/**
	 * Observes the conversation as {@link #observe()} does, with what it would commit (P11, review M7): under
	 * {@value AgentToolNames#CHANGES_KEY}, each bean of the conversation's graph (the record's, and each list grid
	 * record's opened in it, as {@link Bean#hasChanged()} walks them) that is new, has changed values, or whose
	 * collections gained or lost rows, as {@code {module, document, bizId, created, values: [{binding, from, to}],
	 * added: [{binding, bizId}], removed: [{binding, bizId}]}}; and under {@value AgentToolNames#HIDDEN_CHANGES_KEY}
	 * how many changes it does not list. A value is listed only for a bean a frame shows (the record and each frame's
	 * bean, through its view's guard: a field that is visible) or a row of a data grid such a view shows (a column of
	 * the grid), never a {@code secret} one; a row gained or lost only for a data grid such a view shows; every other
	 * change, and every change of a bean nothing shows (a new one counts once), is counted, never listed. A value's
	 * before is what {@link Bean#originalValues()} holds (properties set through generated setters); a collection's rows
	 * are compared with the rows Hibernate loaded ({@link PersistentCollection#getStoredSnapshot()}), every row of a new
	 * bean's collection being gained; a collection not yet loaded has not changed. Values are written as
	 * {@link AgentValues#encode} writes them.
	 *
	 * <p>Complexity: O(b + v) time in the beans of the conversation's graph and their changed values and rows.
	 *
	 * @return the observation, with the changes; never {@code null}
	 */
	@Nonnull Map<String, Object> observeChanges() {
		Map<String, Object> result = observe();
		Map<Bean, Shown> shown = shown();
		List<Map<String, Object>> changes = new ArrayList<>();
		int hidden = 0;
		for (Bean bean : frames.graph()) {
			Map<String, Object> change = new LinkedHashMap<>(8);
			hidden += change(bean, shown.get(bean), change);
			if (! change.isEmpty()) {
				changes.add(change);
			}
		}
		result.put(AgentToolNames.CHANGES_KEY, changes);
		result.put(AgentToolNames.HIDDEN_CHANGES_KEY, Integer.valueOf(hidden));
		return result;
	}

	/**
	 * Where a bean of the conversation is shown: in a frame, through its view's guard, or as a row of a data grid a
	 * frame's view shows.
	 *
	 * @param guard the guard of the frame's view, or {@code null} for a row
	 * @param grid the data grid the row is in, or {@code null} for a frame's bean
	 */
	private record Shown(@Nullable ViewGuard guard, @Nullable Grid grid) {
		/**
		 * Indicates whether a property of the bean is shown: a visible field of the frame's view, or a column of the
		 * row's grid.
		 *
		 * @param name the property's name; must not be {@code null}
		 * @return {@code true} if it is
		 */
		boolean shows(@Nonnull String name) {
			if (guard != null) {
				Field field = guard.getField(name);
				return (field != null) && field.isVisible();
			}
			return (grid != null) && (grid.getColumn(name) != null);
		}

		/**
		 * Indicates whether a collection of a frame's bean is shown as a visible data grid of its view.
		 *
		 * @param name the collection's name; must not be {@code null}
		 * @return {@code true} if it is
		 */
		boolean showsRows(@Nonnull String name) {
			if (guard != null) {
				for (Grid shownGrid : guard.getGrids()) {
					if (name.equals(shownGrid.getBinding()) && shownGrid.isVisible() && (! isList(shownGrid))) {
						return true;
					}
				}
			}
			return false;
		}
	}

	/**
	 * Returns where the beans of the conversation are shown: the record and each frame's bean, through its view's
	 * guard, and the rows of each visible data grid of those views.
	 *
	 * @return the beans shown, by identity; never {@code null}
	 */
	private @Nonnull Map<Bean, Shown> shown() {
		Map<Bean, Shown> result = new IdentityHashMap<>();
		for (Bean bean : frames.frameBeans()) {
			Document document = document(bean);
			ViewGuard guard = guard(document, view(document, bean), bean);
			result.put(bean, new Shown(guard, null));
			for (Grid grid : guard.getGrids()) {
				shownRows(result, bean, grid);
			}
		}
		return result;
	}

	/**
	 * Adds the rows a data grid of a frame's view shows, when it is visible: each is shown as a row of the grid,
	 * unless it is shown already.
	 *
	 * @param result the beans shown, by identity; must not be {@code null}, and added to
	 * @param bean the frame's bean; must not be {@code null}
	 * @param grid the grid; must not be {@code null}
	 */
	private static void shownRows(@Nonnull Map<Bean, Shown> result, @Nonnull Bean bean, @Nonnull Grid grid) {
		String binding = grid.getBinding();
		if (grid.isVisible() && (! isList(grid)) && (binding != null) && (BindUtil.get(bean, binding) instanceof List<?> rows)) {
			for (Object row : rows) {
				if (row instanceof Bean rowBean) {
					result.putIfAbsent(rowBean, new Shown(null, grid));
				}
			}
		}
	}

	/**
	 * Describes what changed of one bean, as {@link #observeChanges()} lists it, when it is shown.
	 *
	 * @param bean the bean; must not be {@code null}
	 * @param where where it is shown, or {@code null} if nothing shows it
	 * @param result the change to fill, left empty when nothing is listed; must not be {@code null}
	 * @return how many of its changes are not listed
	 */
	private int change(@Nonnull Bean bean, @Nullable Shown where, @Nonnull Map<String, Object> result) {
		Document document = document(bean);
		List<Map<String, Object>> values = new ArrayList<>();
		int hidden = bean.isChanged() ? valueChanges(bean, document, where, values) : 0;
		List<Map<String, Object>> added = new ArrayList<>();
		List<Map<String, Object>> removed = new ArrayList<>();
		for (Attribute attribute : document.getAllAttributes(customer)) {
			if ((attribute instanceof Collection) || (attribute instanceof Inverse)) {
				hidden += collectionChanges(bean, attribute.getName(), where, added, removed);
			}
		}
		boolean created = ! bean.isPersisted();
		if (where == null) {
			return ((hidden == 0) && created) ? 1 : hidden;
		}
		if (values.isEmpty() && added.isEmpty() && removed.isEmpty() && (! created)) {
			return hidden;
		}
		result.put(AgentToolNames.MODULE_KEY, document.getOwningModuleName());
		result.put(AgentToolNames.DOCUMENT_KEY, document.getName());
		result.put(Bean.DOCUMENT_ID, bean.getBizId());
		result.put(AgentToolNames.CREATED_KEY, Boolean.valueOf(created));
		result.put(AgentToolNames.VALUES_KEY, values);
		result.put(AgentToolNames.ADDED_KEY, added);
		result.put(AgentToolNames.REMOVED_KEY, removed);
		return hidden;
	}

	/**
	 * Lists the changed values of a changed bean, as {@link #change} says, or counts those not shown.
	 *
	 * @param bean the bean; must not be {@code null}
	 * @param document its document; must not be {@code null}
	 * @param where where it is shown, or {@code null} if nothing shows it
	 * @param values the list to add each shown value to; must not be {@code null}
	 * @return how many changed values are not listed
	 */
	private int valueChanges(@Nonnull Bean bean, @Nonnull Document document, @Nullable Shown where, @Nonnull List<Map<String, Object>> values) {
		int hidden = 0;
		for (Map.Entry<String, Serializable> original : bean.originalValues().entrySet()) {
			String name = original.getKey();
			TargetMetaData target = binding(document, name);
			Attribute attribute = (target == null) ? null : target.getAttribute();
			// a collection's change is its rows
			if ((! (attribute instanceof Collection)) && (! (attribute instanceof Inverse))) {
				AttributeType type = (attribute == null) ? null : attribute.getAttributeType();
				if ((where != null) && (type != null) && AgentValues.isSupported(type) && (! isSecret(target)) && where.shows(name)) {
					Map<String, Object> value = new LinkedHashMap<>(4);
					value.put(AgentToolNames.BINDING_KEY, name);
					value.put(AgentToolNames.FROM_KEY, changeValue(type, original.getValue()));
					value.put(AgentToolNames.TO_KEY, changeValue(type, BindUtil.get(bean, name)));
					values.add(value);
				}
				else {
					hidden++;
				}
			}
		}
		return hidden;
	}

	/**
	 * Lists the rows a collection of a bean gained and lost since it was loaded, as {@link #change} says, or counts
	 * them when the collection is not shown.
	 *
	 * @param bean the bean; must not be {@code null}
	 * @param name the collection's name; must not be {@code null}
	 * @param where where the bean is shown, or {@code null} if nothing shows it
	 * @param added the list to add each row gained to; must not be {@code null}
	 * @param removed the list to add each row lost to; must not be {@code null}
	 * @return how many rows were counted rather than listed
	 */
	private static int collectionChanges(@Nonnull Bean bean,
											@Nonnull String name,
											@Nullable Shown where,
											@Nonnull List<Map<String, Object>> added,
											@Nonnull List<Map<String, Object>> removed) {
		Object rows = BindUtil.get(bean, name);
		Set<String> before = loadedRows(bean, rows);
		if (before == null) {
			return 0;
		}
		Set<String> now = rowIds(rows);
		boolean listed = (where != null) && where.showsRows(name);
		return rowChanges(name, now, before, listed, added) + rowChanges(name, before, now, listed, removed);
	}

	/**
	 * Writes a changed value as {@link AgentValues#encode} writes it; an association's before may be its bean or its
	 * bizId.
	 *
	 * @param type the attribute's type, which agent values support; must not be {@code null}
	 * @param value the value, or {@code null}
	 * @return the JSON value, or {@code null}
	 */
	private static @Nullable Object changeValue(@Nonnull AttributeType type, @Nullable Object value) {
		if ((type == AttributeType.association) && (! (value instanceof Bean))) {
			return value;
		}
		return AgentValues.encode(type, value);
	}

	/**
	 * Returns the bizIds of the rows a collection had when it was loaded: Hibernate's snapshot of a loaded collection,
	 * none for a new bean's collection (all its rows are gained), or {@code null} when it has not changed: a collection
	 * not loaded, or one of a saved bean that Hibernate does not track.
	 *
	 * @param bean the collection's owner; must not be {@code null}
	 * @param rows the collection, or {@code null}
	 * @return the bizIds, or {@code null}
	 */
	private static @Nullable Set<String> loadedRows(@Nonnull Bean bean, @Nullable Object rows) {
		if (rows instanceof PersistentCollection persistent) {
			if (! persistent.wasInitialized()) {
				return null;
			}
			Serializable snapshot = persistent.getStoredSnapshot();
			if (snapshot instanceof Map<?, ?> map) {
				return rowIds(map.values());
			}
			return rowIds(snapshot);
		}
		return bean.isPersisted() ? null : new LinkedHashSet<>();
	}

	/**
	 * Returns the bizIds of a collection's rows.
	 *
	 * @param rows the collection, or {@code null} for none
	 * @return the bizIds, in order; never {@code null}
	 */
	private static @Nonnull Set<String> rowIds(@Nullable Object rows) {
		Set<String> result = new LinkedHashSet<>();
		if (rows instanceof java.util.Collection<?> collection) {
			for (Object row : collection) {
				if (row instanceof Bean rowBean) {
					result.add(rowBean.getBizId());
				}
			}
		}
		return result;
	}

	/**
	 * Lists the rows of one set not in another, as a collection's gained or lost rows, or counts them when the
	 * collection is not shown.
	 *
	 * @param name the collection's name; must not be {@code null}
	 * @param rows the rows; must not be {@code null}
	 * @param others the rows to leave out; must not be {@code null}
	 * @param listed whether the collection is shown
	 * @param result the list to add each row to, as its binding and bizId; must not be {@code null}
	 * @return how many rows were counted rather than listed
	 */
	private static int rowChanges(@Nonnull String name,
									@Nonnull Set<String> rows,
									@Nonnull Set<String> others,
									boolean listed,
									@Nonnull List<Map<String, Object>> result) {
		int hidden = 0;
		for (String row : rows) {
			if (! others.contains(row)) {
				if (listed) {
					Map<String, Object> entry = new LinkedHashMap<>(4);
					entry.put(AgentToolNames.BINDING_KEY, name);
					entry.put(Bean.DOCUMENT_ID, row);
					result.add(entry);
				}
				else {
					hidden++;
				}
			}
		}
		return hidden;
	}

	/**
	 * Sets bindings to typed values, in order, each as {@link #assign} does, and observes the result once, as one
	 * request. The first refusal refuses them all: the caller rolls back and does not keep the conversation, so nothing
	 * of the call is kept. A call whose handlers reach an action tagged {@code human} that the person did
	 * not confirm is held before any of its handlers or actions runs ({@link #checkSetHandlers}).
	 *
	 * @param values the bindings as the view declares them, each with its typed JSON value (see {@link AgentValues}) or
	 * 			{@code null} to clear, in order; must not be {@code null}
	 * @return the observation; never {@code null}
	 * @throws Exception if application code fails
	 */
	@Nonnull Map<String, Object> set(@Nonnull List<Map.Entry<String, Object>> values) throws Exception {
		DialogsProtocol.markAskable();
		checkSetHandlers(values);
		for (Map.Entry<String, Object> value : values) {
			assign(value.getKey(), value.getValue(), true);
		}
		return changed(frames.currentBean());
	}

	/**
	 * Checks, before any value is set, the handlers that setting the values reaches on the view as it is now: each
	 * value's focus and change (or clear) handlers, as {@link PolicyGate#checkHandlers} checks one list. An action tagged
	 * {@code never} anywhere refuses the call. When the lists run an action tagged
	 * {@code human} more times than the person confirmed, the call is held before any of its handlers or
	 * actions runs, but only once its own values are set with none of their handlers ({@link #assign}): a value the call
	 * would refuse (secret, refused by the guard, of the wrong type, or not offered) refuses it first, and the person is
	 * asked about the record as the values leave it. Setting them runs only the application code that reads or assigns
	 * a value, as a browser does to show a field: conditions, a lookup's query or list model, dynamic domain values and
	 * the bean's setters. The caller rolls those values back with the hold. A value whose refusal, or whose being
	 * offered, depends on what a handler does is decided on the confirmed call. A value whose binding the view does not
	 * let the agent set adds no handlers here; handlers that the values' own handlers bring into view are checked by
	 * {@link #assign} as they are reached.
	 *
	 * @param values the bindings and values, in order; must not be {@code null}
	 * @throws AgentRefusal as {@link PolicyGate#checkHandlers} refuses, or as {@link #assign} refuses a value
	 * @throws SecurityException if the user may not run a handler's action
	 * @throws Exception if application code fails reading a value's options
	 */
	private void checkSetHandlers(@Nonnull List<Map.Entry<String, Object>> values) throws Exception {
		Bean bean = frames.currentBean();
		Document document = accessibleDocument(bean);
		View view = view(document, bean);
		ViewGuard guard = guard(document, view, bean);
		Map<String, Held> human = new LinkedHashMap<>();
		for (Map.Entry<String, Object> value : values) {
			String binding = value.getKey();
			Field field = guard.getField(binding);
			if (field == null) {
				Cell cell = guard.getCell(binding);
				field = (cell == null) ? null : cell.field();
			}
			if (field != null) {
				List<EventAction> reached = reached(field, value.getValue() == null);
				checkOffered(binding, document, view, bean, reached);
				gate.refuseHandlers(binding, document, view, reached, human);
			}
		}
		Map<String, Held> unconfirmed = gate.unconfirmed(human);
		if (unconfirmed != null) {
			for (Map.Entry<String, Object> value : values) {
				assign(value.getKey(), value.getValue(), false);
			}
			Bean held = frames.currentBean();
			throw gate.holdActions(document(held), held, unconfirmed);
		}
	}

	/**
	 * Returns the event actions that setting a field reaches: its focus handlers' then its change (or clear)
	 * handlers'.
	 *
	 * @param field the field; must not be {@code null}
	 * @param clearing {@code true} when the value is being cleared
	 * @return a new list; never {@code null}
	 */
	private static @Nonnull List<EventAction> reached(@Nonnull Field field, boolean clearing) {
		List<EventAction> result = new ArrayList<>(field.getFocusActions());
		result.addAll(field.getSetActions(clearing));
		return result;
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
	 * guard refuses the binding, the widget is a signature (a person's act), the value is of the wrong type (a content
	 * or image field takes only {@code null}, or the file {@link #attach} stored; a membership's members must be distinct
	 * bizIds), or the value is not one the widget offers: a membership's member that is neither a member nor a
	 * candidate, an association's record its lookup would not list (or whose list the user cannot read), a combo's or
	 * radio group's value outside its domain values for the bean, or a spinner's or slider's
	 * number outside its declared minimum and maximum. A refusal after focus handlers ran rolls them back with the
	 * request.
	 *
	 * <p>Without handlers, only the value is checked and assigned: no handler is checked or run, for a call held before
	 * any of its application code runs ({@link #checkSetHandlers}).
	 *
	 * @param binding the binding as the view declares it; must not be {@code null}
	 * @param json the typed JSON value (see {@link AgentValues}), or {@code null} to clear
	 * @param handlers {@code false} to check and assign the value only
	 * @throws Exception if application code fails
	 */
	private void assign(@Nonnull String binding, @Nullable Object json, boolean handlers) throws Exception {
		audit(null);
		Bean bean = frames.currentBean();
		Document document = accessibleDocument(bean);
		View view = view(document, bean);
		refuseSecret(document, binding);
		boolean clearing = (json == null);
		Field field = settableField(guard(document, view, bean), document, bean, binding, clearing);
		refuseSignature(field, binding);

		Attribute attribute = attribute(document, binding);
		boolean membership = (field.getWidget() instanceof MembershipWidget);
		List<String> bizIds = membership ? members(binding, json) : null;
		Object value = membership ? null : AgentValues.decode(attribute, binding, json);
		List<EventAction> focusActions = List.of();
		List<EventAction> setActions = List.of();
		if (handlers) {
			// both lists before anything runs, so that the person is never asked about a call one of them refuses
			List<EventAction> reached = reached(field, clearing);
			checkOffered(binding, document, view, bean, reached);
			gate.checkHandlers(binding, document, bean, view, reached);
			focusActions = field.getFocusActions();
			setActions = field.getSetActions(clearing);
		}
		if (! focusActions.isEmpty()) {
			bean = runHandlers(binding, document, view, bean, focusActions);
			document = accessibleDocument(bean);
			view = view(document, bean);
			field = settableField(guard(document, view, bean), document, bean, binding, clearing);
			setActions = field.getSetActions(clearing);
			checkOffered(binding, document, view, bean, setActions);
			gate.checkHandlers(binding, document, bean, view, setActions);
		}
		if (bizIds != null) {
			setMembers(attribute, bean, binding, offeredMembers(document, attribute, bean, binding, bizIds));
		}
		else {
			if (value != null) {
				value = (attribute.getAttributeType() == AttributeType.association) ?
							offeredBean(field, document, attribute, bean, binding, (String) value) :
							offeredValue(field, document, bean, binding, value);
			}
			BindUtil.populateProperty(user, bean, binding, value, true);
		}
		runHandlers(binding, document, view, bean, setActions);
	}

	/**
	 * Reads the members a membership widget ({@code listMembership} or {@code checkMembership}) is set to: a list of
	 * distinct bizIds, given as {@value AgentToolNames#MEMBERS_KEY}, or {@code null} for none.
	 *
	 * @param binding the membership's binding, for the refusal's message; must not be {@code null}
	 * @param json the value as read: a list of strings, or {@code null}
	 * @return the bizIds, in order; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#TYPE_MISMATCH} for anything else, or a bizId given twice
	 */
	private static @Nonnull List<String> members(@Nonnull String binding, @Nullable Object json) {
		if (json == null) {
			return List.of();
		}
		if (json instanceof List<?> list) {
			List<String> result = new ArrayList<>(list.size());
			for (Object item : list) {
				if ((! (item instanceof String bizId)) || result.contains(bizId)) {
					throw new AgentRefusal(AgentRefusal.TYPE_MISMATCH, binding + " takes distinct bizIds as its members, not " + item);
				}
				result.add(bizId);
			}
			return result;
		}
		throw new AgentRefusal(AgentRefusal.TYPE_MISMATCH,
								binding + " is a membership: give its members, a list of bizIds, as " + AgentToolNames.MEMBERS_KEY);
	}

	/**
	 * Resolves the members a membership widget is set to, refusing a bizId it would not offer: each must be a member
	 * already, or one of its candidates, the collection's domain values for the bean as the renderers list them
	 * (SmartClient's candidates list, {@code ViewJSONManipulator.putVariantAndDynamicDomainValuesInValueMaps}), which the
	 * user must be able to read, as a lookup's. A new member is resolved as the browser's posted bizId is
	 * ({@link WebUtil#findReferencedBean}).
	 *
	 * @param document the document of the bean being set; must not be {@code null}
	 * @param attribute the collection; must not be {@code null}
	 * @param bean the bean being set; must not be {@code null}
	 * @param binding the membership's binding; must not be {@code null}
	 * @param bizIds the members' bizIds, in order; must not be {@code null}
	 * @return the members, in order; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#NOT_OFFERED} for a bizId that is neither a member nor a candidate
	 * @throws SecurityException for a new member when the user cannot read the members' document
	 * @throws NoResultsException if a candidate cannot be read
	 */
	private @Nonnull List<Bean> offeredMembers(@Nonnull Document document,
												@Nonnull Attribute attribute,
												@Nonnull Bean bean,
												@Nonnull String binding,
												@Nonnull List<String> bizIds) {
		List<Bean> current = collection(bean, binding);
		List<DomainValue> candidates = null;
		Document relatedDocument = null;
		List<Bean> result = new ArrayList<>(bizIds.size());
		for (String bizId : bizIds) {
			Bean member = BindUtil.getElementInCollection(current, bizId);
			if (member == null) {
				if (candidates == null) {
					Module module = customer.getModule(document.getOwningModuleName());
					TargetMetaData target = BindUtil.getMetaDataForBinding(customer, module, document, binding);
					relatedDocument = BindUtil.getRelatedDocument(customer, module, target.getDocument(), (Relation) attribute);
					if (! user.canReadDocument(relatedDocument)) {
						throw new SecurityException(relatedDocument.getName() + " in module " + relatedDocument.getOwningModuleName(), user.getName());
					}
					candidates = domainValues(document, bean, binding);
				}
				if ((candidates == null) || (! offers(candidates, bizId))) {
					throw new AgentRefusal(AgentRefusal.NOT_OFFERED, binding + " does not offer " + bizId);
				}
				member = WebUtil.findReferencedBean(Objects.requireNonNull(relatedDocument, "The members' document"), bizId, persistence, bean, webContext);
			}
			result.add(member);
		}
		return result;
	}

	/**
	 * Returns the collection a membership widget is bound to.
	 *
	 * @param bean the bean being set; must not be {@code null}
	 * @param binding the membership's binding; must not be {@code null}
	 * @return the collection; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#UNSUPPORTED} if the binding reaches no collection, through an empty
	 * 			association
	 */
	@SuppressWarnings("unchecked")
	private static @Nonnull List<Bean> collection(@Nonnull Bean bean, @Nonnull String binding) {
		List<Bean> result = (List<Bean>) BindUtil.get(bean, binding);
		if (result == null) {
			throw new AgentRefusal(AgentRefusal.UNSUPPORTED, binding + " reaches no collection to set");
		}
		return result;
	}

	/**
	 * Sets a membership widget's collection to its members, as SmartClient's apply sets it
	 * ({@code ViewJSONManipulator.applyJSON}): an ordered collection takes the members' order; an unordered one keeps
	 * its members where they are and adds the new ones at its end. Those no longer members are removed; then the
	 * collection is put in its metadata's order.
	 *
	 * @param attribute the collection; must not be {@code null}
	 * @param bean the bean being set; must not be {@code null}
	 * @param binding the membership's binding; must not be {@code null}
	 * @param members the members, in order; must not be {@code null}
	 */
	private static void setMembers(@Nonnull Attribute attribute, @Nonnull Bean bean, @Nonnull String binding, @Nonnull List<Bean> members) {
		List<Bean> current = collection(bean, binding);
		if ((attribute instanceof Collection collection) && Boolean.TRUE.equals(collection.getOrdered())) {
			setOrderedMembers(bean, binding, current, members);
		}
		else {
			setUnorderedMembers(bean, binding, current, members);
		}
		BindUtil.orderByMetaData(bean, binding);
	}

	/**
	 * Sets an ordered collection to its members in the order given: each new member added at its place, each kept one
	 * moved there, and those left after the last member removed.
	 *
	 * @param bean the bean being set; must not be {@code null}
	 * @param binding the membership's binding; must not be {@code null}
	 * @param current the bean's collection, which this changes; must not be {@code null}
	 * @param members the members, in order; must not be {@code null}
	 */
	private static void setOrderedMembers(@Nonnull Bean bean, @Nonnull String binding, @Nonnull List<Bean> current, @Nonnull List<Bean> members) {
		for (int i = 0, l = members.size(); i < l; i++) {
			Bean member = members.get(i);
			int index = indexOf(current, member);
			if (index < 0) {
				BindUtil.addElementToCollection(bean, binding, i, member);
			}
			else if (index != i) {
				current.remove(index);
				current.add(i, member);
			}
		}
		while (current.size() > members.size()) {
			BindUtil.removeElementFromCollection(bean, binding, members.size());
		}
	}

	/**
	 * Sets an unordered collection to its members: those no longer members are removed, the rest stay where they are,
	 * and the new ones are added at the end.
	 *
	 * @param bean the bean being set; must not be {@code null}
	 * @param binding the membership's binding; must not be {@code null}
	 * @param current the bean's collection, which this changes; must not be {@code null}
	 * @param members the members; must not be {@code null}
	 */
	private static void setUnorderedMembers(@Nonnull Bean bean, @Nonnull String binding, @Nonnull List<Bean> current, @Nonnull List<Bean> members) {
		for (int i = current.size() - 1; i >= 0; i--) {
			if (indexOf(members, current.get(i)) < 0) {
				BindUtil.removeElementFromCollection(bean, binding, i);
			}
		}
		for (Bean member : members) {
			if (indexOf(current, member) < 0) {
				BindUtil.addElementToCollection(bean, binding, current.size(), member);
			}
		}
	}

	/**
	 * Finds a bean in a list by identity.
	 *
	 * @param beans the list; must not be {@code null}
	 * @param bean the bean; must not be {@code null}
	 * @return its index, or -1 if the list does not hold it
	 */
	private static int indexOf(@Nonnull List<Bean> beans, @Nonnull Bean bean) {
		for (int i = 0, l = beans.size(); i < l; i++) {
			if (beans.get(i) == bean) {
				return i;
			}
		}
		return -1;
	}

	/**
	 * Runs the event actions of a handler list, for any source (a field's focus, change, blur, pick or clear, a grid's
	 * selected, removed or edited, a lookup's edited or added), in order; a server action sets the audit context's
	 * action name to its class. The caller must have checked the list with {@link PolicyGate#checkHandlers} before anything ran;
	 * each action's policy is checked again as it runs ({@link PolicyGate#checkPolicy}), on the document in hand.
	 *
	 * @param binding the widget's binding, the source of a rerender; must not be {@code null}
	 * @param document the bean's document; must not be {@code null}
	 * @param view the view whose widget's handlers hold the event actions; must not be {@code null}
	 * @param bean the bean the handlers run against, the current frame's; must not be {@code null}
	 * @param actions the event actions; must not be {@code null}
	 * @return the bean afterwards, which a server action can replace; never {@code null}
	 * @throws AgentRefusal as {@link PolicyGate#checkPolicy} refuses an action as it runs, or
	 * 			{@value AgentRefusal#ACTION_NOT_OFFERED} for a server action SmartClient's server would refuse
	 * 			({@link #checkOffered})
	 * @throws Exception if application code fails
	 */
	private @Nonnull Bean runHandlers(@Nonnull String binding,
										@Nonnull Document document,
										@Nonnull View view,
										@Nonnull Bean bean,
										@Nonnull List<EventAction> actions)
	throws Exception {
		Bean result = bean;
		Document resultDocument = document;
		// the list's client-only actions run, but the server's answer to its rerender or server action, applied after
		// the whole list ran, forgets what they did; so they are skipped
		boolean answers = isAnswered(actions);
		ViewGuard clientGuard = null;
		for (EventAction action : actions) {
			if (action instanceof RerenderEventAction) {
				preRerender(binding, resultDocument, result);
			}
			else if (action instanceof ServerSideActionEventAction server) {
				// the browser requests an event's action by its class, as for a button; the widget's event is its trigger
				Action viewAction = PolicyGate.viewAction(view, server);
				String className = Objects.requireNonNull(viewAction.getResourceName(), PolicyGate.EVENT_ACTION_CLASS);
				// checked again on the document in hand: an earlier action can have put another document's bean in
				// place, whose action of this name is another class
				gate.checkPolicy(resultDocument, result, className, viewAction);
				checkOffered(document, view, bean, className);
				audit(className);
				result = runAction(resultDocument, result, className);
				// the action can replace the bean, so the handlers that follow work on its document, which the user
				// must be able to open
				resultDocument = accessibleDocument(result);
			}
			else if (! answers) {
				// a client-only action: as SmartClient applies it, to the view as it is, with the conditions of the
				// view's last server answer
				if (clientGuard == null) {
					clientGuard = guard(document, view, bean);
				}
				frames.overrides().apply(action, clientGuard);
			}
		}
		if (answers) {
			answered(result);
		}
		return result;
	}

	/**
	 * Refuses, before anything runs, a handler list whose server action SmartClient's server would refuse
	 * ({@link #checkOffered(Document, View, Bean, String)} for each), as SmartClient's server checks the action a request
	 * names before it applies the request's values: so that the person is never asked about, and no earlier handler
	 * runs for, a call that is then refused. Only the handlers of a widget whose binding the current frame's record
	 * forces shown are checked: only an override can show a widget the server's conditions hide (a client-only action's
	 * target is a boolean field). Any other widget is shown by the server's own conditions, which an earlier value of the
	 * same call can change, so it is left to the check as each action runs. Called with the up-front checks of the
	 * current frame's handlers; the check as each action runs stays, for a widget that the call's own client-only
	 * actions show.
	 *
	 * @param binding the widget's binding as the view declares it; must not be {@code null}
	 * @param document the document of the view whose widget's handlers hold the actions; must not be {@code null}
	 * @param view that view; must not be {@code null}
	 * @param bean the bean the handlers will run against, as it is before the call's values; must not be {@code null}
	 * @param actions the handlers' event actions; must not be {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#ACTION_NOT_OFFERED} if the view offers no reachable trigger for one
	 */
	private void checkOffered(@Nonnull String binding,
								@Nonnull Document document,
								@Nonnull View view,
								@Nonnull Bean bean,
								@Nonnull List<EventAction> actions) {
		if (Boolean.FALSE.equals(frames.overrides().getInvisible(binding))) {
			for (EventAction action : actions) {
				if (action instanceof ServerSideActionEventAction server) {
					String className = Objects.requireNonNull(PolicyGate.viewAction(view, server).getResourceName(), PolicyGate.EVENT_ACTION_CLASS);
					checkOffered(document, view, bean, className);
				}
			}
		}
	}

	/**
	 * Refuses a handler's server action that SmartClient's server would refuse ({@link ActionAvailability#check}, as
	 * {@code SmartClientEditServlet} checks each custom action a request names): one whose only trigger is the handler
	 * of a widget that the server's own conditions hide, and that a client-only event action shows. Checked only while
	 * the current view's client-only record is not empty: otherwise the guard took every widget's state from the
	 * server's conditions, so a handler that runs is on a widget the server shows, which offers its action.
	 *
	 * @param document the document of the view whose widget's handlers hold the action; must not be {@code null}
	 * @param view that view; must not be {@code null}
	 * @param bean the bean the handlers run against; must not be {@code null}
	 * @param className the action's class name; must not be {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#ACTION_NOT_OFFERED} if the view offers no reachable trigger for it
	 */
	private void checkOffered(@Nonnull Document document, @Nonnull View view, @Nonnull Bean bean, @Nonnull String className) {
		if (! frames.overrides().isEmpty()) {
			try {
				ActionAvailability.check(user, document, view, UxUi.AGENT_NAME, bean, className);
			}
			catch (@SuppressWarnings("unused") ActionUnavailableException e) {
				throw new AgentRefusal(AgentRefusal.ACTION_NOT_OFFERED, className + " is not offered by the view");
			}
		}
	}

	/**
	 * Decides whether a handler list asks the server for an answer, which SmartClient applies to the whole view once the
	 * list has run: whether it holds a rerender or a server action.
	 *
	 * @param actions the handlers' event actions; must not be {@code null}
	 * @return {@code true} if it does
	 */
	private static boolean isAnswered(@Nonnull List<EventAction> actions) {
		for (EventAction action : actions) {
			if ((action instanceof RerenderEventAction) || (action instanceof ServerSideActionEventAction)) {
				return true;
			}
		}
		return false;
	}

	/**
	 * Guards the current frame's view with what the client-only event actions changed on it since its last server
	 * answer.
	 *
	 * @param document the bean's document; must not be {@code null}
	 * @param view the bean's view; must not be {@code null}
	 * @param bean the current frame's bean; must not be {@code null}
	 * @return the guard; never {@code null}
	 */
	private @Nonnull ViewGuard guard(@Nonnull Document document, @Nonnull View view, @Nonnull Bean bean) {
		return ViewGuard.guard(user, document, view, UxUi.AGENT_NAME, bean, frames.overrides());
	}

	/**
	 * Notes that the current frame's view had a server answer, as SmartClient's {@code scatter} applies one: what the
	 * client-only event actions changed on it is forgotten, and the conditions they read are taken as the bean has
	 * them now ({@link ClientOverrides#answered}).
	 *
	 * @param bean the current frame's bean; must not be {@code null}
	 */
	private void answered(@Nonnull Bean bean) {
		Document document = document(bean);
		View view = view(document, bean);
		frames.overrides().answered(ViewGuard.guard(user, document, view, UxUi.AGENT_NAME, bean).getClientConditions());
	}

	/**
	 * Zooms into a frame from the current one: the view zoomed from is answered first, as SmartClient applies its
	 * changes to the server before it zooms (a data grid's New or zoom, a lookup's New or Edit, a {@code zoomIn}
	 * widget); then the frame is pushed, with its own record, answered as it is opened.
	 *
	 * @param from the current frame's bean, zoomed from; must not be {@code null}
	 * @param frame the frame; must not be {@code null}
	 * @param bean the frame's bean; must not be {@code null}
	 */
	private void zoomedInto(@Nonnull Bean from, @Nonnull Frame frame, @Nonnull Bean bean) {
		answered(from);
		frames.push(frame);
		answered(bean);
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
		Bean bean = frames.currentBean();
		Document document = accessibleDocument(bean);
		View view = view(document, bean);
		refuseSecret(document, binding);
		Refusal refusal = guard(document, view, bean).refuseGet(binding);
		if (refusal != null) {
			throw refusal(refusal, binding);
		}
		Attribute attribute = attribute(document, binding);
		AttributeType type = attribute.getAttributeType();
		if ((type == AttributeType.collection) || (type == AttributeType.inverseMany)) {
			throw new AgentRefusal(AgentRefusal.UNSUPPORTED, binding + " is a " + type + ": observe it, whose field lists its " +
										AgentToolNames.MEMBERS_KEY + " when a membership shows it");
		}
		Object value = BindUtil.get(bean, binding);
		if (AgentValues.isContent(type)) {
			AttachmentContent content = storedContent(value);
			if ((content != null) && (! canAccessContent(content, attribute))) {
				throw new SecurityException(binding, user.getName());
			}
			value = (content == null) ? null : AgentContent.describe(content);
		}
		else if (AgentValues.isSupported(type)) {
			value = AgentValues.encode(type, value);
		}
		else {
			throw new AgentRefusal(AgentRefusal.UNSUPPORTED, binding + " is a " + type + ", which a conversation cannot read yet");
		}
		Map<String, Object> result = observation(bean, document, view);
		result.put(AgentToolNames.VALUE_KEY, value);
		return result;
	}

	/**
	 * Stores a file and sets a content or image field to it, as the browser's upload page stores one and then sets the
	 * field: checked first as the page checks it ({@link AgentContent#checkedFile}), for the upload category the
	 * field's widget selects ({@link UploadChecks#boundCategory}), then stored at once in the content store, outside
	 * the call's transaction, as a new file owned by the field's bean, and then set through {@link #set}, so that its
	 * handlers run as for any value.
	 *
	 * <p>Nothing is stored when anything refuses first, in this order: the binding is to a {@code secret} attribute (as
	 * not on the view), the guard refuses setting the field, its widget is not a content upload (a signature is a
	 * person's act), the user may not access the field's content ({@link UserAccess#content} and
	 * {@link User#canAccessContent}), the file is refused by its checks (only then is its base64 decoded), or the field's
	 * handlers would be refused or held for the person (as {@link #set} would hold them, the hold titled from the
	 * record as it is). A call that is refused or rolled back after the file is stored, and a confirmation's or
	 * question's replay, which stores it again, leave a file no record points to, which the content garbage collector
	 * removes.
	 *
	 * @param binding the field's binding as the view declares it; must not be {@code null}
	 * @param fileName the file's name; must not be {@code null}
	 * @param contentType the file's media type; must not be {@code null}
	 * @param base64 the file's bytes in base64; must not be {@code null}
	 * @return the observation; never {@code null}
	 * @throws AgentRefusal as the checks above refuse, or as {@link #set} refuses
	 * @throws SecurityException if the user may not access the field's content
	 * @throws Exception if application code or the content store fails
	 */
	@Nonnull Map<String, Object> attach(@Nonnull String binding,
										@Nonnull String fileName,
										@Nonnull String contentType,
										@Nonnull String base64)
	throws Exception {
		Bean bean = frames.currentBean();
		Document document = accessibleDocument(bean);
		View view = view(document, bean);
		refuseSecret(document, binding);
		Field field = settableField(guard(document, view, bean), document, bean, binding, false);
		refuseSignature(field, binding);
		Attribute attribute = attribute(document, binding);
		if ((! AgentValues.isContent(attribute.getAttributeType())) || (! (field.getWidget() instanceof ContentUpload upload))) {
			throw new AgentRefusal(AgentRefusal.UNSUPPORTED, binding + " is not a content field: attach takes a file only for one");
		}
		checkContentAccess(document, binding);
		refuseInaccessibleOwner(bean, binding, attribute);
		UploadCategory category = UploadChecks.boundCategory(upload.getResolvedDisplay(), upload.getResolvedCapture());
		byte[] bytes = AgentContent.checkedFile(binding, fileName, contentType, base64, category);
		// held before the file is stored, so that a held call stores nothing and its confirmed replay stores it once
		gate.checkHandlers(binding, document, bean, view, reached(field, false));
		AttachmentContent content = FacesContentUtil.handleFileUpload(fileName, bytes, contentType, bean, binding);
		String contentId = Objects.requireNonNull(content.getContentId(), "A stored file's content id");
		return set(List.of(Map.entry(binding, new AgentValues.ContentId(contentId))));
	}

	/**
	 * Answers the file of a content or image field the view shows, enabled or not, with the checks the content servlet
	 * makes before it serves one to the browser: the user may access the field's content ({@link UserAccess#content},
	 * in the agent UX/UI, with no exception for a user who can search text) and the file itself
	 * ({@link User#canAccessContent}, on the bean that owns it). Changes nothing.
	 *
	 * @param binding the field's binding as the view declares it; must not be {@code null}
	 * @return the file's binding, name, media type and size, and its bytes in base64 under {@value AgentContent#DATA_KEY};
	 * 			never {@code null}
	 * @throws AgentRefusal if the binding is to a {@code secret} attribute (as not on the view), the guard refuses it,
	 * 			{@value AgentRefusal#UNSUPPORTED} if it is not a content or image field, {@value AgentRefusal#NOT_FOUND}
	 * 			if it has no file, its file is not in the content store or the store has no bytes for it, or
	 * 			{@value AgentRefusal#TOO_LARGE} if the file is over {@value AgentContent#DOWNLOAD_MAXIMUM_BYTES} bytes
	 * @throws SecurityException if the user may not access the field's content or the file
	 * @throws IOException if the file's bytes cannot be read
	 */
	@Nonnull Map<String, Object> download(@Nonnull String binding) throws IOException {
		Bean bean = frames.currentBean();
		Document document = accessibleDocument(bean);
		View view = view(document, bean);
		refuseSecret(document, binding);
		Refusal refusal = guard(document, view, bean).refuseGet(binding);
		if (refusal != null) {
			throw refusal(refusal, binding);
		}
		Attribute attribute = attribute(document, binding);
		if (! AgentValues.isContent(attribute.getAttributeType())) {
			throw new AgentRefusal(AgentRefusal.UNSUPPORTED, binding + " is not a content field: download gives only a content field's file");
		}
		checkContentAccess(document, binding);
		Object contentId = BindUtil.get(bean, binding);
		if (contentId == null) {
			throw new AgentRefusal(AgentRefusal.NOT_FOUND, binding + " has no file");
		}
		AttachmentContent content = storedContent(contentId);
		if (content == null) {
			throw new AgentRefusal(AgentRefusal.NOT_FOUND, "The file of " + binding + " is not in the content store");
		}
		if (! canAccessContent(content, attribute)) {
			throw new SecurityException(binding, user.getName());
		}
		long size = content.getContentLength();
		if (size < 0L) {
			// the store has the file's record but no bytes to give
			throw new AgentRefusal(AgentRefusal.NOT_FOUND, "The file of " + binding + " has no content in the content store");
		}
		if (size > AgentContent.DOWNLOAD_MAXIMUM_BYTES) {
			throw new AgentRefusal(AgentRefusal.TOO_LARGE,
									"The file of " + binding + " is " + size + " bytes, over the download limit of " +
										AgentContent.DOWNLOAD_MAXIMUM_BYTES + " bytes");
		}
		Map<String, Object> result = new LinkedHashMap<>();
		result.put(AgentToolNames.BINDING_KEY, binding);
		result.putAll(AgentContent.describe(content));
		result.put(AgentContent.DATA_KEY, Base64.getEncoder().encodeToString(content.getContentBytes()));
		return result;
	}

	/**
	 * Refuses setting a signature: signing is a person's act, which no agent does for them, and nor does it clear one.
	 *
	 * @param field the field being set; must not be {@code null}
	 * @param binding the field's binding, for the message; must not be {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#NOT_FOR_AGENTS} if the field's widget is a signature
	 */
	private static void refuseSignature(@Nonnull Field field, @Nonnull String binding) {
		if (field.getWidget() instanceof ContentSignature) {
			throw new AgentRefusal(AgentRefusal.NOT_FOR_AGENTS, binding + " is a signature, which only a person can give in Skyve");
		}
	}

	/**
	 * Checks that the user may access a content field of a document, as the content servlet and the browser's upload
	 * page do in their own UX/UI, in the agent UX/UI, as for documents ({@link #checkAccess}).
	 *
	 * @param document the view's document; must not be {@code null}
	 * @param binding the field's binding as the view declares it; must not be {@code null}
	 * @throws SecurityException if the user may not
	 */
	private void checkContentAccess(@Nonnull Document document, @Nonnull String binding) {
		if (! user.canAccess(UserAccess.content(document.getOwningModuleName(), document.getName(), binding), UxUi.AGENT_NAME)) {
			throw new SecurityException("this content", user.getName());
		}
	}

	/**
	 * Refuses a file the user may not access on the bean that will own it, as storing it would
	 * ({@link FacesContentUtil#handleFileUpload(String, byte[], String, Bean, String)}), but before the call's handlers
	 * are checked and before anything is stored. A compound binding whose owner does not exist yet is checked when the
	 * file is stored, on the owner made for it.
	 *
	 * @param bean the view's bean; must not be {@code null}
	 * @param binding the field's binding; must not be {@code null}
	 * @param attribute the field's attribute; must not be {@code null}
	 * @throws SecurityException if the user may not access the file
	 */
	private void refuseInaccessibleOwner(@Nonnull Bean bean, @Nonnull String binding, @Nonnull Attribute attribute) {
		int dot = binding.lastIndexOf('.');
		Bean owner = (dot < 0) ? bean : (Bean) BindUtil.get(bean, binding.substring(0, dot));
		if ((owner != null) &&
				(! user.canAccessContent(owner.getBizId(),
											owner.getBizModule(),
											owner.getBizDocument(),
											owner.getBizCustomer(),
											owner.getBizDataGroupId(),
											owner.getBizUserId(),
											attribute.getName()))) {
			throw new SecurityException("upload this content", user.getName());
		}
	}

	/**
	 * Decides whether the user may access a stored file, as the content servlet decides: on the bean the file records
	 * as its owner, and the field's attribute.
	 *
	 * @param content the stored file; must not be {@code null}
	 * @param attribute the field's attribute; must not be {@code null}
	 * @return {@code true} if the user may access it
	 */
	private boolean canAccessContent(@Nonnull AttachmentContent content, @Nonnull Attribute attribute) {
		return user.canAccessContent(content.getBizId(),
										content.getBizModule(),
										content.getBizDocument(),
										content.getBizCustomer(),
										content.getBizDataGroupId(),
										content.getBizUserId(),
										attribute.getName());
	}

	/**
	 * Reads a stored file's details, without its bytes.
	 *
	 * @param contentId the content id a field holds, or {@code null} for none
	 * @return the file, or {@code null} if there is no id or the content store has no such file
	 * @throws IllegalStateException if the content store fails
	 */
	private static @Nullable AttachmentContent storedContent(@Nullable Object contentId) {
		if (contentId == null) {
			return null;
		}
		try (ContentManager contentManager = EXT.newContentManager()) {
			return contentManager.getAttachment(contentId.toString());
		}
		catch (RuntimeException e) {
			throw e;
		}
		catch (Exception e) {
			throw new IllegalStateException("The content store failed reading a file", e);
		}
	}

	/**
	 * Runs a custom server-side action that the view offers the user directly, as the browser's toolbar, button or link
	 * does. An action that only an event handler fires is refused here: it runs only through the {@link #set} that fires
	 * it. An action the view asks the user to confirm runs only when the call says it is confirmed.
	 *
	 * @param className the action's class (resource) name, as the browser requests it; must not be {@code null}
	 * @param confirmed whether the agent confirms the action's confirmation text
	 * @return the observation; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#UNSUPPORTED} naming its kind if the view declares it, by class or
	 * 			name, as an action that moves a file or runs a report ({@link PolicyGate#transferKind}), offered or not;
	 * 			{@value AgentRefusal#NOT_FOR_AGENTS} if the view declares it and it is tagged {@code never}, offered or
	 * 			not; {@value AgentRefusal#ACTION_NOT_OFFERED} if no toolbar action,
	 * 			button or link offers it; {@code disabled} if the view shows such a trigger but disables it (checked after
	 * 			the user's right to run an action the view declares, so that the person is never asked about one the user
	 * 			cannot run);
	 * 			{@value AgentRefusal#CONFIRMATION_REQUIRED} with its text if it is not
	 * 			confirmed; or {@value AgentRefusal#HUMAN_CONFIRMATION_REQUIRED} with the hold set if it is tagged
	 * 			{@code human} and the person has not confirmed it
	 * @throws Exception if the user may not run the action or the action fails
	 */
	@Nonnull Map<String, Object> action(@Nonnull String className, boolean confirmed) throws Exception {
		DialogsProtocol.markAskable();
		Bean bean = frames.currentBean();
		Document document = accessibleDocument(bean);
		View view = view(document, bean);
		refuseTransfer(view, className);
		Action viewAction = customAction(view, className);
		// an action the view declares is refused to agents as such when it is tagged never, whether offered or not
		AgentPolicy policy = (viewAction == null) ? AgentPolicy.allow : gate.policy(document, className);
		PolicyGate.refuseNever(policy, className);
		// as the browsers show no trigger for it; and before the hold below, so that the person is never asked about it
		if ((viewAction != null) && (! user.canExecuteAction(document, className))) {
			throw new SecurityException(className, user.getName());
		}
		refuseUnlessEnabled(ActionAvailability.directOffer(user, document, view, UxUi.AGENT_NAME, bean, className), className);
		refuseUnconfirmed(className, PolicyGate.confirmation(viewAction), confirmed);
		if (policy == AgentPolicy.human) {
			gate.countRun(document, bean, className, Objects.requireNonNull(viewAction, "The offered action"));
		}
		audit(className);
		Bean result = runAction(document, bean, className);
		answered(result);
		return changed(result);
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
		Bean bean = frames.currentBean();
		Document document = accessibleDocument(bean);
		View view = view(document, bean);
		refuseSecret(document, binding);
		Field field = settableField(guard(document, view, bean), document, bean, binding, false);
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
		AgentQuery.Fetched page = AgentQuery.fetch(model, start, limit);

		List<Map<String, Object>> rows = foundRows(page.rows(), columns, described ? descriptionBinding : null);
		long totalRows = page.totalRows();
		Map<String, Object> result = new LinkedHashMap<>(8);
		result.put(AgentToolNames.BINDING_KEY, binding);
		result.put(AgentToolNames.COLUMNS_KEY, foundColumns(columns));
		result.put(AgentToolNames.ROWS_KEY, rows);
		result.put(AgentToolNames.START_KEY, Integer.valueOf(start));
		result.put(AgentToolNames.LIMIT_KEY, Integer.valueOf(limit));
		result.put(AgentToolNames.TOTAL_ROWS_KEY, Long.valueOf(totalRows));
		result.put(AgentToolNames.MORE_KEY, Boolean.valueOf(start + (long) rows.size() < totalRows));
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
				entry.put(AgentToolNames.DESCRIPTION_KEY, OWASP.messageText(BindUtil.getDisplay(customer, row, descriptionBinding)));
			}
			entry.put(AgentToolNames.VALUES_KEY, AgentQuery.values(row, columns));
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
			result.add(AgentQuery.entry(column, AgentToolNames.NAME_KEY, AgentToolNames.TITLE_KEY));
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
	 * The view an operation works on: the current frame's bean, its document, its view for the agent's UX/UI and the
	 * guard of that view for the bean.
	 *
	 * @param bean the current frame's bean; never {@code null}
	 * @param document the bean's document, which the user may open; never {@code null}
	 * @param view the bean's view; never {@code null}
	 * @param guard the view's guard for the bean; never {@code null}
	 */
	private record Here(@Nonnull Bean bean, @Nonnull Document document, @Nonnull View view, @Nonnull ViewGuard guard) {}

	/**
	 * Returns the view an operation works on, checking that the user may still open the current bean's document.
	 *
	 * @return the view; never {@code null}
	 * @throws SecurityException if the user may not open the document
	 */
	private @Nonnull Here here() {
		Bean bean = frames.currentBean();
		Document document = accessibleDocument(bean);
		View view = view(document, bean);
		return new Here(bean, document, view, guard(document, view, bean));
	}

	/**
	 * Zooms into a data grid's row, a list grid's row, or an association (a {@code zoomIn} widget's, or a lookup's
	 * record with its Edit), as the browser does, and answers the observation of what it zoomed into.
	 *
	 * <p>A data grid's row: the grid offers zoom, the row is in the collection, and the user may read its document;
	 * the bizlet's {@code preExecute} for Edit runs with the view's bean as the parent, as SmartClient's sub-form fetch
	 * runs it, and a frame is pushed. A list grid's row: the grid offers zoom, the user may read the list, and the row
	 * is in it; it opens in a new conversation ({@link #getOpening()}), or, when the grid continues the conversation, as
	 * a frame of its own, read and given {@code preExecute(Edit)} as {@link #open} does. An association: the lookup's
	 * Edit is offered (and the user may update the record's document, as SmartClient offers Edit only then), whose
	 * edited handlers then run on zoom out, else the {@code zoomIn} widget is offered (visible, enabled); the
	 * association must have a record ({@code add} makes a lookup's new one); {@code preExecute} for Edit runs with the
	 * view's bean as the parent, and a frame is pushed. A frame whose zoom out would run an action tagged
	 * {@code never} (the data grid's or the lookup's edited handlers) is not opened, as the agent could
	 * not leave it; for an association the {@code zoomIn} widget, which runs no handlers, is used instead when offered.
	 * A list grid that continues the conversation opens nothing while the conversation has unsaved changes.
	 *
	 * @param binding a data grid's binding, a list grid's name, or an association's binding; must not be {@code null}
	 * @param row the row's bizId for a grid, or {@code null} for an association
	 * @return the observation, or an empty map when the row opens in a new conversation; never {@code null}
	 * @throws AgentRefusal {@code notOnView}, {@code invisible} or {@code disabled} as the guard refuses the grid's zoom,
	 * 			the {@code zoomIn} widget or the lookup's Edit; {@value AgentRefusal#NOT_FOUND} for a row not in the grid;
	 * 			{@code disabled} for an association with no record, or for a list grid that continues the conversation
	 * 			while it has unsaved changes; {@value AgentRefusal#NOT_FOR_AGENTS} for a frame whose zoom out runs an
	 * 			action tagged {@code never}
	 * @throws SecurityException if the user may not read the row's document or list, or update a lookup's record when
	 * 			no {@code zoomIn} widget is offered
	 * @throws Exception if application code or the list fails
	 */
	@Nonnull Map<String, Object> zoomIn(@Nonnull String binding, @Nullable String row) throws Exception {
		audit(null);
		Here here = here();
		return (row == null) ? zoomInAssociation(here, binding) : zoomInRow(here, binding, row);
	}

	/**
	 * Zooms into a grid's row, as {@link #zoomIn} describes.
	 *
	 * @param here the view; must not be {@code null}
	 * @param binding a data grid's binding or a list grid's name; must not be {@code null}
	 * @param row the row's bizId; must not be {@code null}
	 * @return the observation, or an empty map when the row opens in a new conversation; never {@code null}
	 * @throws Exception as {@link #zoomIn} does
	 */
	private @Nonnull Map<String, Object> zoomInRow(@Nonnull Here here, @Nonnull String binding, @Nonnull String row) throws Exception {
		Bean bean = here.bean();
		Grid grid = grid(here.guard(), binding);
		refuseGrid(grid, Operation.ZOOM);
		if (isList(grid)) {
			Bean listed = listedRow(here, grid, row);
			return openListed(here, grid, new Opening(listed.getBizModule(), listed.getBizDocument(), row, new TreeMap<>()));
		}
		String gridBinding = gridBinding(grid);
		Bean element = element(bean, grid, row);
		Document elementDocument = accessibleDocument(element);
		require(user.canReadDocument(elementDocument), READ_THIS_DATA);
		gate.refuseStranding(grid.getName(), here.document(), here.view(), grid.getEditedActions());
		Bean edited = preExecute(ImplicitActionName.Edit, elementDocument, element, bean);
		if (edited != element) {
			replaceElement(bean, gridBinding, element, edited);
		}
		zoomedInto(bean, new Frame(FrameKind.ROW, gridBinding, grid.getName(), edited.getBizId(), null), edited);
		return changed(edited);
	}

	/**
	 * Zooms into an association, through a lookup's Edit or a {@code zoomIn} widget, as {@link #zoomIn} describes.
	 *
	 * @param here the view; must not be {@code null}
	 * @param binding the association's binding; must not be {@code null}
	 * @return the observation; never {@code null}
	 * @throws Exception as {@link #zoomIn} does
	 */
	private @Nonnull Map<String, Object> zoomInAssociation(@Nonnull Here here, @Nonnull String binding) throws Exception {
		Bean bean = here.bean();
		Document document = here.document();
		refuseSecret(document, binding);
		Field field = here.guard().getField(binding);
		boolean edit = zoomsByEdit(here, binding, field);
		Bean related = (Bean) BindUtil.get(bean, binding);
		if (related == null) {
			// as SmartClient refuses ("cannot zoom empty reference"); a lookup's New makes a record
			throw new AgentRefusal(Refusal.DISABLED.getCode(), binding + EMPTY_ASSOCIATION);
		}
		Document relatedDocument = accessibleDocument(related);
		if (edit) {
			gate.refuseStranding(binding, here.document(), here.view(), Objects.requireNonNull(field, "An offered lookup").getEditedActions());
		}
		Bean edited = preExecute(ImplicitActionName.Edit, relatedDocument, related, bean);
		if (edited != related) {
			BindUtil.setAssociation(bean, binding, edited);
		}
		zoomedInto(bean, new Frame(edit ? FrameKind.LOOKUP_EDIT : FrameKind.ASSOCIATION, binding, null, null, null), edited);
		return changed(edited);
	}

	/**
	 * Decides how to zoom into an association: by a lookup's Edit, which runs its edited handlers, when it is offered,
	 * as SmartClient offers it only to a user who may update the record; else by the {@code zoomIn} widget, which is
	 * also used when the edited handlers would run an action no agent may run, so that the agent can zoom out again.
	 *
	 * @param here the view; must not be {@code null}
	 * @param binding the association's binding; must not be {@code null}
	 * @param field the binding's field on the view, or {@code null} for none
	 * @return {@code true} to zoom in by the lookup's Edit, {@code false} by the {@code zoomIn} widget
	 * @throws AgentRefusal as the guard refuses both, or {@code disabled} for a {@code zoomIn} widget refused only as
	 * 			the association is empty
	 * @throws SecurityException if only the lookup's Edit is offered, and the user may not update the record
	 */
	private boolean zoomsByEdit(@Nonnull Here here, @Nonnull String binding, @Nullable Field field) {
		Document document = here.document();
		Zoomable zoomable = here.guard().getZoomable(binding);
		Refusal editRefusal = (field == null) ? Refusal.NOT_ON_VIEW : field.refuseEdit();
		Refusal zoomRefusal = (zoomable == null) ? Refusal.NOT_ON_VIEW : zoomable.refuseZoomIn();
		boolean result = (editRefusal == null) && user.canUpdateDocument(relatedDocument(document, binding));
		if (result && (zoomRefusal == null) && (gate.neverAction(document, here.view(), Objects.requireNonNull(field, "An offered lookup").getEditedActions()) != null)) {
			result = false;
		}
		if ((! result) && (zoomRefusal != null)) {
			if ((zoomable != null) && zoomable.isVisible() && zoomable.isEnabled()) {
				// refused only as it is empty
				throw new AgentRefusal(Refusal.DISABLED.getCode(), binding + EMPTY_ASSOCIATION);
			}
			if (editRefusal == null) {
				// the lookup offers Edit, but not to a user who may not update the record
				throw new SecurityException(UPDATE_THIS_DATA, user.getName());
			}
			throw refusal((zoomable == null) ? editRefusal : zoomRefusal, binding);
		}
		return result;
	}

	/**
	 * Adds a new row to a data grid, a new record from a list grid, or a new record for a lookup (its New), as the
	 * browser does, and answers the observation.
	 *
	 * <p>A data grid: the grid offers add, and the user may create the row's document; the row is made by
	 * {@link WebUtil#addNewElement} (its {@code newInstance}, its ordinal in an ordered child collection, and
	 * {@code preExecute(Add)} with the view's bean as the parent), and zoomed into unless the grid is inline. The grid's
	 * added handlers are not run, as neither renderer runs them. A list grid: the grid offers add, and the user may
	 * create its document; the new record, given the grid's parameters as its new parameters, opens in a new
	 * conversation, or as a frame of its own when the grid continues the conversation. A lookup: its New is offered,
	 * and the user may create the referenced document; the new record, given the lookup's parameters, runs
	 * {@code preExecute(Add)} with the view's bean as the parent, is set on the association and zoomed into. A frame
	 * whose zoom out would run an action tagged {@code never} (the data grid's edited handlers, or the
	 * lookup's added handlers) is not opened, as the agent could not leave it; a list grid that continues the
	 * conversation opens nothing while the conversation has unsaved changes.
	 *
	 * @param binding a data grid's binding, a list grid's name, or a lookup's binding; must not be {@code null}
	 * @return the observation, or an empty map when the record opens in a new conversation; never {@code null}
	 * @throws AgentRefusal {@code notOnView}, {@code invisible} or {@code disabled} as the guard refuses the grid's add
	 * 			or the lookup's New; {@code disabled} for a list grid that continues the conversation while it has unsaved
	 * 			changes; {@value AgentRefusal#NOT_FOR_AGENTS} for a frame whose zoom out runs an action tagged
	 * 			{@code never}
	 * @throws SecurityException if the user may not create the document
	 * @throws Exception if application code fails
	 */
	@Nonnull Map<String, Object> add(@Nonnull String binding) throws Exception {
		DialogsProtocol.markAskable();
		audit(null);
		Here here = here();
		Bean bean = here.bean();
		Document document = here.document();
		ViewGuard guard = here.guard();
		Grid grid = guard.getGrid(binding);
		if (grid != null) {
			refuseGrid(grid, Operation.ADD);
			if (isList(grid)) {
				GridList list = gridList(here, grid);
				Document drivingDocument = list.drivingDocument();
				require(user.canCreateDocument(drivingDocument), CREATE_THIS_DATA);
				AbstractListWidget widget = (AbstractListWidget) grid.getWidget();
				return openListed(here, grid, new Opening(drivingDocument.getOwningModuleName(),
														drivingDocument.getName(),
														null,
														newParameters(bean, widget.getFilterParameters(), widget.getParameters())));
			}
			String gridBinding = gridBinding(grid);
			require(user.canCreateDocument(relatedDocument(document, gridBinding)), CREATE_THIS_DATA);
			boolean inline = grid.isInline();
			String gridName = grid.getName();
			if (! inline) {
				gate.refuseStranding(gridName, here.document(), here.view(), grid.getEditedActions());
			}
			Bean element = WebUtil.addNewElement(user, bean, gridBinding, bean, webContext);
			if ((element != null) && (! inline)) {
				zoomedInto(bean, new Frame(FrameKind.ROW, gridBinding, gridName, element.getBizId(), null), element);
				return changed(element);
			}
			// an inline grid's add is a server hit, whose answer the view is rendered from again
			answered(bean);
			return changed(bean);
		}

		refuseSecret(document, binding);
		Field field = guard.getField(binding);
		if (field == null) {
			throw refusal(Refusal.NOT_ON_VIEW, binding);
		}
		Refusal refusal = field.refuseAdd();
		if (refusal != null) {
			throw refusal(refusal, binding);
		}
		Document relatedDocument = relatedDocument(document, binding);
		checkAccess(relatedDocument);
		require(user.canCreateDocument(relatedDocument), CREATE_THIS_DATA);
		LookupDescription lookup = lookup(field, binding);
		gate.refuseStranding(binding, here.document(), here.view(), field.getAddedActions());
		Bean related = relatedDocument.newInstance(user);
		SmartClientEditServlet.applyNewParameters(customer,
													user,
													persistence,
													customer.getModule(relatedDocument.getOwningModuleName()),
													relatedDocument,
													related,
													newParameters(bean, lookup.getFilterParameters(), lookup.getParameters()),
													UxUi.AGENT_NAME);
		related = preExecute(ImplicitActionName.Add, relatedDocument, related, bean);
		BindUtil.setAssociation(bean, binding, related);
		zoomedInto(bean, new Frame(FrameKind.LOOKUP_NEW, binding, null, null, null), related);
		return changed(related);
	}

	/**
	 * Opens a list grid's record: in a new conversation, which the caller opens ({@link #getOpening()}), or, when the
	 * grid continues the conversation, as a frame of its own, as SmartClient opens its view on the same conversation.
	 *
	 * <p>A grid that continues the conversation opens nothing while the conversation has unsaved changes, as
	 * SmartClient refuses its zoom and add ({@code listgrid.js}, {@code bizListGrid_UnsavedChangesSay}): the record
	 * shares the conversation's session, so saving either record would write the other's changes too.
	 *
	 * @param here the view the grid is on; must not be {@code null}
	 * @param grid the list grid; must not be {@code null}
	 * @param listed the record; must not be {@code null}
	 * @return the observation of the frame, or an empty map for a new conversation; never {@code null}
	 * @throws AgentRefusal {@code disabled} for a grid that continues the conversation while it has unsaved changes
	 * @throws Exception as {@link #open(Opening)} does
	 */
	private @Nonnull Map<String, Object> openListed(@Nonnull Here here, @Nonnull Grid grid, @Nonnull Opening listed) throws Exception {
		// opening a record is a form load, which cannot ask a question in either browser
		DialogsProtocol.unmarkAskable();
		if (! grid.isContinueConversation()) {
			opening = listed;
			return Map.of();
		}
		if (frames.hasUnsavedChanges()) {
			String singular = here.document().getLocalisedSingularAlias();
			throw new AgentRefusal(Refusal.DISABLED.getCode(),
									"There are unsaved changes in the " + singular + ". Save your changes to the " + singular +
										" first: " + grid.getName() + " opens its records in this conversation");
		}
		Bean opened = load(listed);
		// the view below is not answered: its list is refreshed when the record closes, not the view
		frames.push(new Frame(FrameKind.LIST_ROW, grid.getName(), null, opened.getBizId(), opened));
		answered(opened);
		return changed(opened);
	}

	/**
	 * Returns the new parameters a list grid's add or a lookup's New gives its new record, as SmartClient sends them
	 * ({@code BizUtil.addFilterRequestParams}): each filter parameter by its filter binding, and each parameter by its
	 * name after a colon, with its value as display text, an association's as its bizId. {@link
	 * SmartClientEditServlet#applyNewParameters} then applies those the record's view declares.
	 *
	 * @param bean the bean the values are read from; must not be {@code null}
	 * @param filterParameters the filter parameters, or {@code null} for none
	 * @param parameters the parameters, or {@code null} for none
	 * @return a new sorted map; never {@code null}
	 */
	private @Nonnull SortedMap<String, Object> newParameters(@Nonnull Bean bean,
																@Nullable List<FilterParameter> filterParameters,
																@Nullable List<Parameter> parameters) {
		SortedMap<String, Object> result = new TreeMap<>();
		if (filterParameters != null) {
			for (FilterParameter parameter : filterParameters) {
				putNewParameter(result, parameter.getFilterBinding(), bean, parameter.getValueBinding(), parameter.getValue());
			}
		}
		if (parameters != null) {
			for (Parameter parameter : parameters) {
				putNewParameter(result, ':' + parameter.getName(), bean, parameter.getValueBinding(), parameter.getValue());
			}
		}
		return result;
	}

	/**
	 * Puts one new parameter: the value binding's value as display text (an association's as its bizId), else the
	 * literal value; nothing for a value that is {@code null}.
	 *
	 * @param result the parameters; must not be {@code null}
	 * @param name the parameter's name; must not be {@code null}
	 * @param bean the bean the value binding is read from; must not be {@code null}
	 * @param valueBinding the value binding, or {@code null} for a literal value
	 * @param value the literal value, or {@code null}
	 */
	private void putNewParameter(@Nonnull SortedMap<String, Object> result,
									@Nonnull String name,
									@Nonnull Bean bean,
									@Nullable String valueBinding,
									@Nullable String value) {
		Object parameter = value;
		if (valueBinding != null) {
			Object bound = BindUtil.get(bean, valueBinding);
			if (bound instanceof Bean related) {
				parameter = related.getBizId();
			}
			else {
				parameter = (bound == null) ? null : BindUtil.toDisplay(customer, bound);
			}
		}
		if (parameter != null) {
			result.put(BindUtil.sanitiseBinding(name), parameter);
		}
	}

	/**
	 * Removes a data grid's row, or the data grid row zoomed into, as the browser's Remove does, and answers the
	 * observation.
	 *
	 * <p>A row by binding and bizId: the grid offers remove, the row is in the collection, and the user may delete the
	 * grid's row document, as both browsers require to show a grid's remove (SmartClient {@code datagrid.js}
	 * {@code canDelete && canRemove}, PrimeFaces {@code TabularComponentBuilder} {@code canDelete}); the right to update
	 * the view's document is what {@code save} checks, as for a field's {@code set}. The bizlet's {@code preExecute}
	 * for Remove runs (as PrimeFaces' zoomed-in Remove runs it, with no parent), the row is removed, and the grid's
	 * removed handlers run. With neither: the row zoomed into is removed when Remove is offered there
	 * ({@link #frameRemoveRefusal}, which decides the rights the browsers do); {@code preExecute(Remove)} runs, the row
	 * is removed, the frame is popped, and its grid's removed handlers run on the view below. An association zoomed into
	 * is never removed: {@code set} it to {@code null} through its field.
	 *
	 * @param binding the data grid's binding, or {@code null} for the row zoomed into
	 * @param row the row's bizId, or {@code null} for the row zoomed into
	 * @return the observation; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#BAD_REQUEST} for one of binding and row without the other;
	 * 			{@value AgentRefusal#UNSUPPORTED} for a list grid, whose remove deletes its record;
	 * 			{@code notOnView}, {@code invisible} or {@code disabled} as the guard refuses the grid's remove;
	 * 			{@value AgentRefusal#NOT_FOUND} for a row not in the grid; {@value AgentRefusal#NOT_ZOOMED_IN} with
	 * 			neither at the record itself; {@value AgentRefusal#ACTION_NOT_OFFERED} or the grid's refusal if Remove
	 * 			is not offered where it is zoomed in
	 * @throws SecurityException if the user may not delete the grid's row document
	 * @throws Exception if application code fails
	 */
	@Nonnull Map<String, Object> remove(@Nullable String binding, @Nullable String row) throws Exception {
		DialogsProtocol.markAskable();
		if ((binding == null) != (row == null)) {
			throw new AgentRefusal(AgentRefusal.BAD_REQUEST, "Give both binding and row, or neither for what is zoomed into");
		}
		audit(null);
		if ((binding == null) || (row == null)) {
			return removeFrame();
		}
		Here here = here();
		Bean bean = here.bean();
		Document document = here.document();
		View view = here.view();
		Grid grid = grid(here.guard(), binding);
		if (isList(grid)) {
			throw new AgentRefusal(AgentRefusal.UNSUPPORTED, binding + " is a list: zoom into its record and delete it");
		}
		refuseGrid(grid, Operation.REMOVE);
		String gridBinding = gridBinding(grid);
		Bean element = element(bean, grid, row);
		Document elementDocument = accessibleDocument(element);
		require(user.canDeleteDocument(relatedDocument(document, gridBinding)), DELETE_THIS_DATA);
		List<EventAction> removedActions = grid.getRemovedActions();
		gate.checkHandlers(gridBinding, document, bean, view, removedActions);
		element = preExecute(ImplicitActionName.Remove, elementDocument, element, null);
		BindUtil.removeElementFromCollection(bean, gridBinding, element);
		runHandlers(gridBinding, document, view, bean, removedActions);
		return changed(frames.currentBean());
	}

	/**
	 * Removes the data grid row zoomed into, as the zoomed-in view's Remove does.
	 *
	 * @return the observation of the view below; never {@code null}
	 * @throws AgentRefusal as {@link #remove} does with neither binding nor row
	 * @throws Exception if application code fails
	 */
	private @Nonnull Map<String, Object> removeFrame() throws Exception {
		if (! frames.isZoomed()) {
			throw new AgentRefusal(AgentRefusal.NOT_ZOOMED_IN, "Remove works on a row zoomed into");
		}
		Here here = here();
		Bean child = here.bean();
		Document childDocument = here.document();
		Bean parent = Objects.requireNonNull(frames.parentBean(), FrameStack.FRAME_PARENT);
		Document parentDocument = accessibleDocument(parent);
		View parentView = view(parentDocument, parent);
		ViewGuard parentGuard = ViewGuard.guard(user, parentDocument, parentView, UxUi.AGENT_NAME, parent);
		Frame frame = frames.top();
		AgentRefusal refusal = frameRemoveRefusal(here, frame, parentGuard);
		if (refusal != null) {
			throw refusal;
		}
		String binding = frame.binding();
		List<EventAction> removedActions = frameGrid(parentGuard, frame).getRemovedActions();
		gate.checkHandlers(binding, parentDocument, parent, parentView, removedActions);
		Bean removed = preExecute(ImplicitActionName.Remove, childDocument, child, null);
		frames.pop();
		BindUtil.removeElementFromCollection(parent, binding, removed);
		runHandlers(binding, parentDocument, parentView, parent, removedActions);
		return changed(frames.currentBean());
	}

	/**
	 * Decides why the zoomed-in view does not offer Remove, as SmartClient's toolbar decides
	 * ({@code editView.js} {@code _handleToolVisibility}), with the parent grid's own answer: the frame is a row opened
	 * from a data grid (never an association, zoomed into or made by a lookup's New, nor a list grid's record); that
	 * grid offers remove; the row is not yet saved, or the user may delete its document (SmartClient
	 * {@code _canDelete || ! persisted}, its {@code _canDelete} the zoomed-in view's Remove privilege,
	 * {@code ViewActionPrivileges}: delete on the view's document; PrimeFaces' {@code TabularComponentBuilder} renders
	 * the zoomed-in Remove on the same terms); and the zoomed-in view offers Remove itself
	 * enabled ({@link ActionAvailability#frameOffer}). The right to update the view below is what {@code save}
	 * checks there.
	 *
	 * @param here the zoomed-in view; must not be {@code null}
	 * @param frame the top frame; must not be {@code null}
	 * @param parentGuard the guard of the view below; must not be {@code null}
	 * @return the refusal to throw, or {@code null} when Remove is offered
	 */
	private @Nullable AgentRefusal frameRemoveRefusal(@Nonnull Here here, @Nonnull Frame frame, @Nonnull ViewGuard parentGuard) {
		if (frame.kind() != FrameKind.ROW) {
			return new AgentRefusal(AgentRefusal.ACTION_NOT_OFFERED,
										"Remove works on a data grid's row zoomed into: clear an association by setting it to null");
		}
		AgentRefusal result = gridRefusal(frameGrid(parentGuard, frame), Operation.REMOVE);
		if (result == null) {
			Bean bean = here.bean();
			if (bean.isPersisted() && (! user.canDeleteDocument(here.document()))) {
				result = new AgentRefusal(AgentRefusal.ACTION_NOT_OFFERED,
											"Remove is offered zoomed in for a saved row only to a user who may delete it");
			}
			else if (ActionAvailability.frameOffer(user, here.document(), here.view(), UxUi.AGENT_NAME, bean, ImplicitActionName.Remove, true) != Offer.ENABLED) {
				result = new AgentRefusal(AgentRefusal.ACTION_NOT_OFFERED, ImplicitActionName.Remove + " is not offered by the view");
			}
		}
		return result;
	}

	/**
	 * Selects a grid's row, as clicking it does, or clears the grid's selection, as its Deselect does: the grid offers
	 * select, and the row is in it (a data grid's collection, or a list grid's list, which the user must be able to
	 * read); the grid's selected id binding is set to the row's bizId, or to {@code null} to deselect, and its selected
	 * handlers run.
	 *
	 * <p>A deselect is as the three renderers' (SmartClient's {@code selectionUpdated} with no record in
	 * {@code listgrid.js} and {@code datagrid.js}; PrimeFaces' {@code FacesView.selectGridRow} and the Vue list grid's
	 * {@code onRowUnselect} with no bizId): it is offered wherever select is, and needs a row selected. A grid with a
	 * selected id binding has its row selected while the binding holds the bizId of a row in it, as SmartClient selects
	 * that row when it shows the view: with the binding empty nothing runs, as a deselect with no row selected changes
	 * nothing, and a bizId the grid does not have is refused. A grid without one keeps no selection the engine could
	 * read, so its selected handlers run, as for a row the agent selected before.
	 *
	 * @param binding a data grid's binding or a list grid's name; must not be {@code null}
	 * @param row the row's bizId, or {@code null} to deselect
	 * @return the observation; never {@code null}
	 * @throws AgentRefusal {@code notOnView}, {@code invisible} or {@code disabled} as the guard refuses the grid's
	 * 			select; {@value AgentRefusal#NOT_FOUND} for a row not in the grid, or a deselect whose selected id is not
	 * 			in the grid
	 * @throws SecurityException if the user may not read a list grid's list, for a select or a deselect
	 * @throws Exception if application code or the list fails
	 */
	@Nonnull Map<String, Object> select(@Nonnull String binding, @Nullable String row) throws Exception {
		DialogsProtocol.markAskable();
		audit(null);
		Here here = here();
		Bean bean = here.bean();
		Grid grid = grid(here.guard(), binding);
		refuseGrid(grid, Operation.SELECT);
		String selectedIdBinding = grid.getSelectedIdBinding();
		// the row a select names, or the row a deselect clears when the grid keeps the selected row's id
		String selected = row;
		if ((selected == null) && (selectedIdBinding != null)) {
			Object kept = BindUtil.get(bean, selectedIdBinding);
			if (kept == null) {
				// nothing is selected, so a deselect changes nothing, and a browser sends no request
				DialogsProtocol.unmarkAskable();
				return observation(here, null, null);
			}
			selected = kept.toString();
		}
		if (isList(grid)) {
			// a deselect with no row still needs the list a select reads: a browser that cannot read it selects nothing
			if (selected == null) {
				gridList(here, grid);
			}
			else {
				listedRow(here, grid, selected);
			}
		}
		else if (selected != null) {
			element(bean, grid, selected);
		}
		Document document = here.document();
		View view = here.view();
		List<EventAction> selectedActions = grid.getSelectedActions();
		gate.checkHandlers(binding, document, bean, view, selectedActions);
		if (selectedIdBinding != null) {
			BindUtil.set(bean, selectedIdBinding, row);
		}
		Bean result = runHandlers(binding, document, view, bean, selectedActions);
		return changed(result);
	}

	/**
	 * Answers the observation with a page of a grid's rows, changing nothing: a data grid's rows in the collection's
	 * order; a list grid's from its list as {@link #listedRow} reads it, filtered and sorted by the agent on the list's
	 * filterable and sortable columns, as {@value AgentToolNames#QUERY} takes them.
	 *
	 * @param binding a data grid's binding or a list grid's name; must not be {@code null}
	 * @param filter the filter terms, or {@code null} for none; a data grid takes none
	 * @param sort the sort terms, or {@code null} for the list's order; a data grid takes none
	 * @param offset the first row, from 0
	 * @param limit the most rows, at most {@value AgentToolNames#MAX_ROWS_LIMIT}
	 * @return the observation, whose grid has the page; never {@code null}
	 * @throws AgentRefusal {@code notOnView} for a grid the view does not show; {@value AgentRefusal#BAD_REQUEST} for a
	 * 			data grid's filter or sort, or a term the list does not take
	 * @throws SecurityException if the user may not read the list
	 * @throws IllegalStateException if the list fails
	 */
	@Nonnull Map<String, Object> rows(@Nonnull String binding, @Nullable Object filter, @Nullable Object sort, int offset, int limit) {
		Here here = here();
		Grid grid = grid(here.guard(), binding);
		if (! grid.isVisible()) {
			throw refusal(Refusal.INVISIBLE, binding);
		}
		if ((! isList(grid)) && ((filter != null) || (sort != null))) {
			throw new AgentRefusal(AgentRefusal.BAD_REQUEST, binding + " is a data grid, whose rows are filtered and sorted by the view");
		}
		return observation(here, binding, new RowsPage(filter, sort, offset, limit));
	}

	/**
	 * Zooms out of the row or association zoomed into, as the zoomed-in view's ZoomOut does, and answers the
	 * observation of the view below.
	 *
	 * <p>As both renderers do: the bizlet's {@code preExecute} for ZoomOut runs, then the bean is validated against its
	 * document and its bizlet ({@code validate}); a failure answers {@value AgentRefusal#INVALID} with its messages, and,
	 * as the call is rolled back and the conversation not kept, the frame stays. Otherwise the frame is popped, a
	 * collection is put in its metadata's order, and the view below runs the grid's edited handlers, or the lookup's
	 * edited (Edit) or added (New) handlers. A list grid's record opened in the conversation is a record of its own,
	 * which {@link #ok}, {@link #delete} or {@link #cancel} closes.
	 *
	 * @return the observation of the view below; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#NOT_ZOOMED_IN} at the record itself, or a list grid's record;
	 * 			{@code disabled} if the zoomed-in view shows its ZoomOut disabled
	 * @throws ValidationException if the bean does not validate
	 * @throws Exception if application code fails
	 */
	@Nonnull Map<String, Object> zoomOut() throws Exception {
		DialogsProtocol.markAskable();
		if (! frames.isZoomed()) {
			throw new AgentRefusal(AgentRefusal.NOT_ZOOMED_IN, "Nothing is zoomed into: save, ok, cancel or delete the record");
		}
		Bean child = frames.currentBean();
		Document childDocument = accessibleDocument(child);
		// as the browsers grey it; a ZoomOut the view hides still leaves, as it always has
		if (ActionAvailability.frameOffer(user, childDocument, view(childDocument, child), UxUi.AGENT_NAME, child, ImplicitActionName.ZoomOut, true) == Offer.DISABLED) {
			throw new AgentRefusal(Refusal.DISABLED.getCode(), ImplicitActionName.ZoomOut.name() + " is disabled");
		}
		audit(null);
		Frame frame = frames.top();
		FrameKind kind = frame.kind();
		Bean parent = Objects.requireNonNull(frames.parentBean(), FrameStack.FRAME_PARENT);
		Document parentDocument = accessibleDocument(parent);
		View parentView = view(parentDocument, parent);
		ViewGuard parentGuard = ViewGuard.guard(user, parentDocument, parentView, UxUi.AGENT_NAME, parent);
		String binding = frame.binding();
		List<EventAction> handlers = List.of();
		if (kind == FrameKind.ROW) {
			handlers = frameGrid(parentGuard, frame).getEditedActions();
		}
		else if (kind != FrameKind.ASSOCIATION) {
			Field field = parentGuard.getField(binding);
			if (field != null) {
				handlers = (kind == FrameKind.LOOKUP_NEW) ? field.getAddedActions() : field.getEditedActions();
			}
		}
		gate.checkHandlers(binding, parentDocument, parent, parentView, handlers);

		// as both renderers do, the bizlet's ZoomOut runs before the bean is validated
		Bean zoomed = preExecute(ImplicitActionName.ZoomOut, childDocument, child, null);
		if (zoomed != child) {
			frames.replaceCurrentBean(zoomed);
		}
		ValidationUtil.validateBeanAgainstDocument(childDocument, zoomed);
		Bizlet<Bean> bizlet = ((DocumentImpl) childDocument).getBizlet(customer);
		if (bizlet != null) {
			ValidationUtil.validateBeanAgainstBizlet(bizlet, zoomed);
		}
		frames.pop();
		if (kind == FrameKind.ROW) {
			BindUtil.orderByMetaData(parent, binding);
		}
		Bean result = runHandlers(binding, parentDocument, parentView, parent, handlers);
		// the view below is rendered again from the server, as SmartClient's zoom out does (popoff(true))
		answered(result);
		return changed(result);
	}

	/**
	 * Returns the data grid a row's frame was opened from, of the view below it, whose edited and removed handlers
	 * leaving the frame runs.
	 *
	 * @param guard the guard of the view below; must not be {@code null}
	 * @param frame a {@link FrameKind#ROW} frame; must not be {@code null}
	 * @return the grid; never {@code null}
	 * @throws AgentRefusal {@code notOnView} if the view below no longer shows it
	 */
	private static @Nonnull Grid frameGrid(@Nonnull ViewGuard guard, @Nonnull Frame frame) {
		return grid(guard, Objects.requireNonNull(frame.grid(), "A row's frame's grid"));
	}

	/**
	 * Returns a grid of the view by its name.
	 *
	 * @param guard the view's guard; must not be {@code null}
	 * @param name a data grid's binding, or a list grid's name; must not be {@code null}
	 * @return the grid; never {@code null}
	 * @throws AgentRefusal {@code notOnView} if the view has no such grid
	 */
	private static @Nonnull Grid grid(@Nonnull ViewGuard guard, @Nonnull String name) {
		Grid result = guard.getGrid(name);
		if (result == null) {
			throw refusal(Refusal.NOT_ON_VIEW, name);
		}
		return result;
	}

	/**
	 * Refuses an operation a grid does not offer.
	 *
	 * @param grid the grid; must not be {@code null}
	 * @param operation the operation; must not be {@code null}
	 * @throws AgentRefusal {@code notOnView}, {@code invisible} or {@code disabled}, naming the grid and the operation
	 */
	private static void refuseGrid(@Nonnull Grid grid, @Nonnull Operation operation) {
		AgentRefusal refusal = gridRefusal(grid, operation);
		if (refusal != null) {
			throw refusal;
		}
	}

	/**
	 * Returns the refusal of an operation a grid does not offer.
	 *
	 * @param grid the grid; must not be {@code null}
	 * @param operation the operation; must not be {@code null}
	 * @return {@code notOnView}, {@code invisible} or {@code disabled}, naming the grid and the operation; or
	 * 			{@code null} when the grid offers it
	 */
	private static @Nullable AgentRefusal gridRefusal(@Nonnull Grid grid, @Nonnull Operation operation) {
		Refusal refusal = grid.refuse(operation);
		if (refusal == null) {
			return null;
		}
		String reason = switch (refusal) {
			case NOT_ON_VIEW -> " does not offer ";
			case INVISIBLE -> " is not visible for ";
			case DISABLED -> " is disabled for ";
		};
		return new AgentRefusal(refusal.getCode(), grid.getName() + reason + operation.name().toLowerCase(Locale.ROOT));
	}

	/**
	 * Decides whether a grid lists a query or model (a list grid, list repeater or tree grid), rather than a collection.
	 *
	 * @param grid the grid; must not be {@code null}
	 * @return {@code true} for a list
	 */
	private static boolean isList(@Nonnull Grid grid) {
		return isList(grid.getKind());
	}

	/**
	 * Decides whether a kind of grid lists a query or model (a list grid, list repeater or tree grid), rather than a
	 * collection.
	 *
	 * @param kind the grid's kind; must not be {@code null}
	 * @return {@code true} for a list
	 */
	private static boolean isList(@Nonnull Grid.Kind kind) {
		return (kind == Grid.Kind.LIST_GRID) || (kind == Grid.Kind.LIST_REPEATER) || (kind == Grid.Kind.TREE_GRID);
	}

	/**
	 * Returns a data grid's or repeater's collection binding.
	 *
	 * @param grid the data grid or repeater; must not be {@code null}
	 * @return the binding; never {@code null}
	 */
	private static @Nonnull String gridBinding(@Nonnull Grid grid) {
		return Objects.requireNonNull(grid.getBinding(), "A data grid's binding");
	}

	/**
	 * Returns a data grid's row by its bizId.
	 *
	 * @param bean the view's bean; must not be {@code null}
	 * @param grid the data grid; must not be {@code null}
	 * @param row the row's bizId; must not be {@code null}
	 * @return the row; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#NOT_FOUND} if the collection has no such row
	 */
	private static @Nonnull Bean element(@Nonnull Bean bean, @Nonnull Grid grid, @Nonnull String row) {
		Bean result = BindUtil.getElementInCollection(bean, gridBinding(grid), row);
		if (result == null) {
			throw new AgentRefusal(AgentRefusal.NOT_FOUND, grid.getName() + " has no row " + row);
		}
		return result;
	}

	/**
	 * Puts a row in the place of another in a collection, as application code may replace a bean.
	 *
	 * @param bean the bean owning the collection; must not be {@code null}
	 * @param binding the collection's binding; must not be {@code null}
	 * @param old the row in the collection; must not be {@code null}
	 * @param replacement the row to put in its place; must not be {@code null}
	 */
	private static void replaceElement(@Nonnull Bean bean, @Nonnull String binding, @Nonnull Bean old, @Nonnull Bean replacement) {
		@SuppressWarnings("unchecked")
		List<Bean> rows = (List<Bean>) Objects.requireNonNull(BindUtil.get(bean, binding), "A row's collection");
		rows.set(rows.indexOf(old), replacement);
	}

	/**
	 * Requires a right of the user.
	 *
	 * @param allowed whether the user has the right
	 * @param resource what the user may not do, for the exception; must not be {@code null}
	 * @throws SecurityException if the user does not have it
	 */
	private void require(boolean allowed, @Nonnull String resource) {
		if (! allowed) {
			throw new SecurityException(resource, user.getName());
		}
	}

	/**
	 * Returns the document a relation's binding names, in the module the renderers use.
	 *
	 * @param document the view's document; must not be {@code null}
	 * @param binding the relation's binding; must not be {@code null}
	 * @return the related document; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#UNSUPPORTED} if the binding is not a relation
	 */
	private @Nonnull Document relatedDocument(@Nonnull Document document, @Nonnull String binding) {
		Module module = customer.getModule(document.getOwningModuleName());
		TargetMetaData target = BindUtil.getMetaDataForBinding(customer, module, document, binding);
		if (! (target.getAttribute() instanceof Relation relation)) {
			throw new AgentRefusal(AgentRefusal.UNSUPPORTED, binding + " is not a relation");
		}
		return BindUtil.getRelatedDocument(customer, module, target.getDocument(), relation);
	}

	/**
	 * Builds the list a list grid shows, as the renderers build it: its model (from the view's document), or its query
	 * (from the view's module), given the view's bean and the grid's filter parameters and parameters; never criteria
	 * from the agent beyond {@code rows}' filter. The user must be able to read the list's document.
	 *
	 * @param here the view; must not be {@code null}
	 * @param grid the list grid; must not be {@code null}
	 * @return the list; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#UNSUPPORTED} if the list has no driving document
	 * @throws SecurityException if the user cannot read the list's document
	 * @throws Exception if a parameter cannot be evaluated
	 */
	private @Nonnull GridList gridList(@Nonnull Here here, @Nonnull Grid grid) throws Exception {
		GridList result = unreadList(here, grid);
		Document drivingDocument = result.drivingDocument();
		require(user.canReadDocument(drivingDocument), drivingDocument.getName() + " in module " + drivingDocument.getOwningModuleName());
		return result;
	}

	/**
	 * Builds the list a list grid shows, as {@link #gridList} does, before checking that the user may read it.
	 *
	 * @param here the view; must not be {@code null}
	 * @param grid the list grid; must not be {@code null}
	 * @return the list, which the caller must not read unless the user may read its driving document; never
	 * 			{@code null}
	 * @throws AgentRefusal {@value AgentRefusal#UNSUPPORTED} if the list has no driving document
	 * @throws Exception if a parameter cannot be evaluated
	 */
	private @Nonnull GridList unreadList(@Nonnull Here here, @Nonnull Grid grid) throws Exception {
		AbstractListWidget widget = (AbstractListWidget) grid.getWidget();
		Document document = here.document();
		String modelName = widget.getModelName();
		ListModel<Bean> model;
		if (modelName == null) {
			String queryName = Objects.requireNonNull(widget.getQueryName(), "A list grid's query");
			MetaDataQueryDefinition query = customer.getModule(document.getOwningModuleName()).getNullSafeMetaDataQuery(queryName);
			model = AgentQuery.newListModel(customer, query, query.getDocumentModule(customer).getDocument(customer, query.getDocumentName()));
		}
		else {
			model = document.getListModel(customer, modelName, true);
		}
		model.setBean(here.bean());
		Document drivingDocument = model.getDrivingDocument();
		if (drivingDocument == null) {
			throw new AgentRefusal(AgentRefusal.UNSUPPORTED, "The list of " + grid.getName() + " has no document");
		}
		// a model with no filter takes no criteria, so its rows are listed as it lists them, and found by reading it
		model.addParameters(drivingDocument, widget.getFilterParameters(), widget.getParameters());
		return new GridList(model, drivingDocument);
	}

	/**
	 * A list grid's list as an agent reads it: its model, which may have no filter (a model that lists what it has,
	 * such as admin's backups), and its driving document.
	 *
	 * @param model the list model; never {@code null}
	 * @param drivingDocument the model's driving document; never {@code null}
	 */
	private record GridList(@Nonnull ListModel<Bean> model, @Nonnull Document drivingDocument) {}

	/**
	 * Returns a list grid's row by its bizId, when the grid's list has it.
	 *
	 * <p>A list that cannot be filtered (a list model with no filter) is read a page at a time, as the user scrolls it,
	 * until the row is found, the list ends, or {@value #MAX_SCAN_ROWS} rows have been read.
	 *
	 * @param here the view; must not be {@code null}
	 * @param grid the list grid; must not be {@code null}
	 * @param row the row's bizId; must not be {@code null}
	 * @return the row, as the list gives it; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#NOT_FOUND} if the list does not have the row, or cannot be filtered and
	 * 			does not have it in its first {@value #MAX_SCAN_ROWS} rows
	 * @throws SecurityException if the user cannot read the list's document
	 * @throws Exception if the list fails
	 */
	private @Nonnull Bean listedRow(@Nonnull Here here, @Nonnull Grid grid, @Nonnull String row) throws Exception {
		ListModel<Bean> model = gridList(here, grid).model();
		Filter filter = model.getFilter();
		int pageSize = (filter == null) ? AgentToolNames.MAX_ROWS_LIMIT : 1;
		if (filter != null) {
			filter.addEquals(Bean.DOCUMENT_ID, row);
		}
		String name = grid.getName();
		for (long start = 0; start < MAX_SCAN_ROWS; start += pageSize) {
			// below the cap, so an int
			int from = (int) start;
			model.setStartRow(from);
			model.setEndRow(from + pageSize);
			Page page = model.fetch();
			List<Bean> rows = AgentQuery.rows(page);
			for (Bean bean : rows) {
				if (row.equals(bean.getBizId())) {
					return bean;
				}
			}
			if ((filter != null) || rows.isEmpty() || (start + rows.size() >= page.getTotalRows())) {
				throw new AgentRefusal(AgentRefusal.NOT_FOUND, name + " does not list " + row);
			}
		}
		throw new AgentRefusal(AgentRefusal.NOT_FOUND,
								name + " does not list " + row + " in its first " + MAX_SCAN_ROWS + " rows, and is too long to search further");
	}

	/**
	 * A page of a grid's rows that a {@code rows} call asks for.
	 *
	 * @param filter the filter terms, or {@code null} for none
	 * @param sort the sort terms, or {@code null} for none
	 * @param offset the first row, from 0
	 * @param limit the most rows
	 */
	private record RowsPage(@Nullable Object filter, @Nullable Object sort, int offset, int limit) {}

	/**
	 * Lists the grids of the observation, in view order: each visible grid with its columns, at most
	 * {@value AgentToolNames#MAX_GRID_ROWS} rows (or the page a {@code rows} call asks for) and what it offers.
	 *
	 * @param here the view; must not be {@code null}
	 * @param pagedName the name of the grid a {@code rows} call pages, or {@code null} for none
	 * @param page the page it asks for, or {@code null} for none
	 * @return a new list; never {@code null}
	 */
	private @Nonnull List<Map<String, Object>> grids(@Nonnull Here here, @Nullable String pagedName, @Nullable RowsPage page) {
		List<Map<String, Object>> result = new ArrayList<>();
		for (Grid grid : here.guard().getGrids()) {
			Map<String, Object> entry = gridEntry(here, grid, grid.getName().equals(pagedName) ? page : null);
			if (entry != null) {
				result.add(entry);
			}
		}
		return result;
	}

	/**
	 * Describes one grid of the observation: its binding (a data grid's) or query or model (a list's), its name, kind,
	 * label, whether it is inline, whether it offers add (with the user's create right) and select, its columns (a
	 * {@code secret} column, and one whose values cannot be sent, is left out), and a page of its rows, each with its
	 * bizId, typed values and whether it offers zoom (with the user's read right) and remove (with the right to delete
	 * the grid's row document); a data grid's columns say whether their cells can be set (with the right to update the
	 * row document), and a combo's or radio group's column its options; a data grid whose zoom out runs an action
	 * tagged {@code never} offers no zoom (nor an add that zooms); a list's rows with their module and
	 * document, and a tree grid's with their parent's bizId. An invisible grid, and a list the user cannot read, is
	 * left out.
	 *
	 * @param here the view; must not be {@code null}
	 * @param grid the grid; must not be {@code null}
	 * @param page the page a {@code rows} call asks for, or {@code null} for the first {@value AgentToolNames#MAX_GRID_ROWS}
	 * @return a new map, or {@code null} to leave the grid out
	 */
	private @Nullable Map<String, Object> gridEntry(@Nonnull Here here, @Nonnull Grid grid, @Nullable RowsPage page) {
		if (! grid.isVisible()) {
			return null;
		}
		Map<String, Object> result = new LinkedHashMap<>(16);
		AgentDiscovery.putIfNotNull(result, AgentToolNames.BINDING_KEY, grid.getBinding());
		String name = grid.getName();
		result.put(AgentToolNames.NAME_KEY, name);
		Grid.Kind kind = grid.getKind();
		result.put(AgentToolNames.KIND_KEY, kind.getCode());
		String title = grid.getTitle();
		if (title != null) {
			result.put(AgentToolNames.LABEL_KEY, OWASP.messageText(title));
		}
		AgentDiscovery.putIfNotNull(result, AgentToolNames.QUERY_KEY, grid.getQueryName());
		AgentDiscovery.putIfNotNull(result, AgentToolNames.MODEL_KEY, grid.getModelName());
		result.put(AgentToolNames.INLINE_KEY, Boolean.valueOf(grid.isInline()));
		result.put(AgentToolNames.CAN_SELECT_KEY, Boolean.valueOf(grid.refuse(Operation.SELECT) == null));
		int offset = (page == null) ? 0 : page.offset();
		int limit = (page == null) ? AgentToolNames.MAX_GRID_ROWS : page.limit();
		if (isList(kind)) {
			try {
				// a list the user cannot read is not shown to the agent, rather than failing every observation of the
				// view; a rows call of it is refused
				GridList list = (page == null) ? unreadList(here, grid) : gridList(here, grid);
				if (! user.canReadDocument(list.drivingDocument())) {
					return null;
				}
				putListRows(result, list, grid, page, offset, limit);
			}
			catch (RuntimeException e) {
				throw e;
			}
			catch (Exception e) {
				throw new IllegalStateException("The list of " + name + " failed", e);
			}
		}
		else {
			putDataRows(result, here, grid, offset, limit);
		}
		if (page != null) {
			result.put(AgentToolNames.OFFSET_KEY, Integer.valueOf(offset));
		}
		return result;
	}

	/**
	 * Puts a data grid's columns and a page of its rows.
	 *
	 * @param result the grid's entry; must not be {@code null}
	 * @param here the view; must not be {@code null}
	 * @param grid the data grid or repeater; must not be {@code null}
	 * @param offset the first row, from 0
	 * @param limit the most rows
	 */
	private void putDataRows(@Nonnull Map<String, Object> result, @Nonnull Here here, @Nonnull Grid grid, int offset, int limit) {
		Document document = here.document();
		String gridBinding = gridBinding(grid);
		Document rowDocument = relatedDocument(document, gridBinding);
		Map<String, AttributeType> types = new LinkedHashMap<>();
		List<Map<String, Object>> columns = dataColumns(grid, rowDocument, types);
		// a zoom the agent could not leave is not offered, nor an add that zooms
		boolean leavable = gate.neverAction(document, here.view(), grid.getEditedActions()) == null;
		result.put(AgentToolNames.CAN_ADD_KEY, Boolean.valueOf((grid.refuse(Operation.ADD) == null) && user.canCreateDocument(rowDocument) &&
															(leavable || grid.isInline())));
		result.put(AgentToolNames.COLUMNS_KEY, columns);

		@SuppressWarnings("unchecked")
		List<Bean> elements = (List<Bean>) BindUtil.get(here.bean(), gridBinding);
		int total = (elements == null) ? 0 : elements.size();
		List<Map<String, Object>> rows = new ArrayList<>();
		boolean zoomable = (grid.refuse(Operation.ZOOM) == null) && leavable;
		// both browsers offer a grid's remove only with the right to delete its row document
		boolean removable = (grid.refuse(Operation.REMOVE) == null) && user.canDeleteDocument(rowDocument);
		if (elements != null) {
			int from = Math.min(offset, total);
			int to = (int) Math.min((long) offset + limit, total);
			for (Bean element : elements.subList(from, to)) {
				Document elementDocument = document(element);
				Map<String, Object> row = new LinkedHashMap<>(8);
				row.put(Bean.DOCUMENT_ID, element.getBizId());
				Map<String, Object> values = new LinkedHashMap<>(types.size() * 4 / 3 + 1);
				for (Map.Entry<String, AttributeType> type : types.entrySet()) {
					String binding = type.getKey();
					values.put(binding, AgentValues.encode(type.getValue(), BindUtil.get(element, binding)));
				}
				row.put(AgentToolNames.VALUES_KEY, values);
				row.put(AgentToolNames.CAN_ZOOM_KEY, Boolean.valueOf(zoomable && user.canReadDocument(elementDocument)));
				row.put(AgentToolNames.CAN_REMOVE_KEY, Boolean.valueOf(removable));
				rows.add(row);
			}
		}
		result.put(AgentToolNames.ROWS_KEY, rows);
		result.put(AgentToolNames.TOTAL_KEY, Integer.valueOf(total));
		result.put(AgentToolNames.TRUNCATED_KEY, Boolean.valueOf((long) offset + rows.size() < total));
	}

	/**
	 * Lists a data grid's columns an agent is shown: bound to an attribute that is described (not secret, not view
	 * only) and of a type agent values support, each binding once. A combo's or radio group's column has its options,
	 * as a field has them ({@link #putDomainValues}), when its domain is not dynamic: a dynamic domain's values are a
	 * row's own, which {@code set} checks the cell's value against.
	 *
	 * @param grid the data grid or repeater; must not be {@code null}
	 * @param rowDocument the document of the grid's rows; must not be {@code null}
	 * @param types the columns' attribute types by binding, in order, which this fills; must not be {@code null}
	 * @return the columns, each with its binding, label, type, whether its cells can be set, and a combo's or radio
	 * 			group's options; never {@code null}
	 */
	private @Nonnull List<Map<String, Object>> dataColumns(@Nonnull Grid grid,
															@Nonnull Document rowDocument,
															@Nonnull Map<String, AttributeType> types) {
		List<Map<String, Object>> result = new ArrayList<>();
		// SmartClient edits a cell only with the right to update the row document (datagrid.js canUpdate && canEdit)
		boolean updatable = user.canUpdateDocument(rowDocument);
		for (ViewGuard.Column column : grid.getColumns()) {
			String binding = column.getBinding();
			TargetMetaData target = (binding == null) ? null : binding(rowDocument, binding);
			Attribute attribute = (target == null) ? null : target.getAttribute();
			if ((binding != null) && (target != null) && (attribute != null) && AgentDiscovery.isDescribed(attribute)) {
				AttributeType type = attribute.getAttributeType();
				// the first column bound to a binding is the one shown
				if (AgentValues.isSupported(type) && (types.putIfAbsent(binding, type) == null)) {
					result.add(dataColumn(column, binding, target, attribute, updatable));
				}
			}
		}
		return result;
	}

	/**
	 * Describes a data grid's column, as {@link #dataColumns} lists it.
	 *
	 * @param column the column; must not be {@code null}
	 * @param binding the column's binding; must not be {@code null}
	 * @param target what the binding resolves to; must not be {@code null}
	 * @param attribute the bound attribute, which is described and of a supported type; must not be {@code null}
	 * @param updatable whether the user may update the row document
	 * @return a new map; never {@code null}
	 */
	private @Nonnull Map<String, Object> dataColumn(@Nonnull ViewGuard.Column column,
													@Nonnull String binding,
													@Nonnull TargetMetaData target,
													@Nonnull Attribute attribute,
													boolean updatable) {
		Map<String, Object> result = new LinkedHashMap<>(8);
		result.put(AgentToolNames.BINDING_KEY, binding);
		String title = column.getTitle();
		result.put(AgentToolNames.LABEL_KEY, OWASP.messageText((title == null) ? attribute.getLocalisedDisplayName() : title));
		result.put(AgentToolNames.TYPE_KEY, attribute.getAttributeType().name());
		Field field = column.getField();
		result.put(AgentToolNames.EDITABLE_KEY, Boolean.valueOf(updatable && (field != null) && (field.refuseSet(false) == null)));
		InputWidget widget = (field == null) ? null : field.getWidget();
		if (((widget instanceof Combo) || (widget instanceof Radio)) && (attribute.getDomainType() != DomainType.dynamic)) {
			List<DomainValue> domainValues = domainValues(customer, (DocumentImpl) target.getDocument(), attribute, null);
			putDomainValues(result, (domainValues == null) ? List.of() : domainValues);
		}
		return result;
	}

	/**
	 * Puts a list grid's columns and a page of its rows.
	 *
	 * @param result the grid's entry; must not be {@code null}
	 * @param list the grid's list, which the user may read; must not be {@code null}
	 * @param grid the list grid, list repeater or tree grid; must not be {@code null}
	 * @param page the page a {@code rows} call asks for, with its filter and sort, or {@code null} for none
	 * @param offset the first row, from 0
	 * @param limit the most rows
	 * @throws Exception if the list fails
	 */
	private void putListRows(@Nonnull Map<String, Object> result,
								@Nonnull GridList list,
								@Nonnull Grid grid,
								@Nullable RowsPage page,
								int offset,
								int limit)
	throws Exception {
		ListModel<Bean> model = list.model();
		Document drivingDocument = list.drivingDocument();
		List<Column> columns = AgentQuery.columns(customer, drivingDocument, model);
		if (model.getFilter() == null) {
			columns.replaceAll(Column::unfilterable);
		}
		if (page != null) {
			AgentQuery.addFilter(model, columns, page.filter());
			model.setSortParameters(AgentQuery.sorts(columns, page.sort()));
		}
		result.put(AgentToolNames.CAN_ADD_KEY, Boolean.valueOf((grid.refuse(Operation.ADD) == null) && user.canCreateDocument(drivingDocument)));
		List<Map<String, Object>> columnEntries = new ArrayList<>(columns.size());
		for (Column column : columns) {
			Map<String, Object> entry = AgentQuery.entry(column, AgentToolNames.BINDING_KEY, AgentToolNames.LABEL_KEY);
			entry.put(AgentToolNames.LABEL_KEY, OWASP.messageText(column.title()));
			entry.put(AgentToolNames.EDITABLE_KEY, Boolean.FALSE);
			entry.put(AgentToolNames.SORTABLE_KEY, Boolean.valueOf(column.sortable()));
			entry.put(AgentToolNames.FILTERABLE_KEY, Boolean.valueOf(column.filterable()));
			columnEntries.add(entry);
		}
		result.put(AgentToolNames.COLUMNS_KEY, columnEntries);

		AgentQuery.Fetched fetched = AgentQuery.fetch(model, offset, limit);
		List<Bean> beans = fetched.rows();
		boolean zoomable = grid.refuse(Operation.ZOOM) == null;
		Map<String, Object> parentIds = (grid.getKind() == Grid.Kind.TREE_GRID) ? parentIds(drivingDocument, beans) : null;
		List<Map<String, Object>> rows = new ArrayList<>(beans.size());
		for (Bean bean : beans) {
			String bizId = bean.getBizId();
			Map<String, Object> row = new LinkedHashMap<>(8);
			row.put(Bean.DOCUMENT_ID, bizId);
			row.put(AgentToolNames.MODULE_KEY, bean.getBizModule());
			row.put(AgentToolNames.DOCUMENT_KEY, bean.getBizDocument());
			if (parentIds != null) {
				AgentDiscovery.putIfNotNull(row, AgentToolNames.PARENT_ID_KEY, parentIds.get(bizId));
			}
			row.put(AgentToolNames.VALUES_KEY, AgentQuery.values(bean, columns));
			row.put(AgentToolNames.CAN_ZOOM_KEY, Boolean.valueOf(zoomable));
			row.put(AgentToolNames.CAN_REMOVE_KEY, Boolean.FALSE);
			rows.add(row);
		}
		result.put(AgentToolNames.ROWS_KEY, rows);
		long total = fetched.totalRows();
		result.put(AgentToolNames.TOTAL_KEY, Long.valueOf(total));
		result.put(AgentToolNames.TRUNCATED_KEY, Boolean.valueOf(offset + (long) rows.size() < total));
	}

	/**
	 * Reads the parents of a page of a tree grid's rows, which its list does not project (SmartClient fetches a tree a
	 * parent at a time, so it knows each row's parent from its request): one query of the rows' bizIds and parents.
	 *
	 * @param drivingDocument the hierarchical document the tree lists; must not be {@code null}
	 * @param rows the page's rows; must not be {@code null}
	 * @return each row's parent's bizId by its bizId, a root row's {@code null}; never {@code null}
	 */
	private @Nonnull Map<String, Object> parentIds(@Nonnull Document drivingDocument, @Nonnull List<Bean> rows) {
		Map<String, Object> result = new HashMap<>(rows.size() * 4 / 3 + 1);
		if (rows.isEmpty()) {
			return result;
		}
		Object[] bizIds = new Object[rows.size()];
		for (int i = 0, l = bizIds.length; i < l; i++) {
			bizIds[i] = rows.get(i).getBizId();
		}
		DocumentQuery query = persistence.newDocumentQuery(drivingDocument);
		query.addBoundProjection(Bean.DOCUMENT_ID);
		query.addBoundProjection(HierarchicalBean.PARENT_ID);
		query.getFilter().addIn(Bean.DOCUMENT_ID, bizIds);
		for (Bean row : query.projectedResults()) {
			result.put(row.getBizId(), BindUtil.get(row, HierarchicalBean.PARENT_ID));
		}
		return result;
	}

	/**
	 * Describes the path of frames from the record to the current frame, outermost first: each frame's binding (a
	 * list grid's name), row, document and title.
	 *
	 * @return a new list, empty at the record itself; never {@code null}
	 */
	private @Nonnull List<Map<String, Object>> zoomPath() {
		List<Frame> path = frames.frames();
		List<Map<String, Object>> result = new ArrayList<>(path.size());
		Bean bean = webContext.getCurrentBean();
		for (Frame frame : path) {
			bean = FrameStack.frameBean(bean, frame);
			Document document = document(bean);
			Map<String, Object> entry = new LinkedHashMap<>(8);
			entry.put(AgentToolNames.BINDING_KEY, frame.binding());
			AgentDiscovery.putIfNotNull(entry, AgentToolNames.ROW_KEY, frame.row());
			entry.put(AgentToolNames.DOCUMENT_KEY, document.getOwningModuleName() + '.' + document.getName());
			entry.put(AgentToolNames.TITLE_KEY, title(document, view(document, bean), bean));
			result.add(entry);
		}
		return result;
	}

	/**
	 * Saves the conversation's record as the view's Save does: refused until confirmed when the view gives Save a
	 * confirmation text, as the browser asks it; then the bizlet's {@code preExecute} for Save, then the save with the
	 * document and bizlet validation it runs.
	 *
	 * @param confirmed whether the agent confirmed the save
	 * @return the observation of the saved bean; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#ZOOMED_IN} below the record, {@value AgentRefusal#ACTION_NOT_OFFERED}
	 * 			if the view does not offer Save, or {@value AgentRefusal#CONFIRMATION_REQUIRED} if its confirmation text
	 * 			was not confirmed
	 * @throws Exception if the user may not save the bean, validation fails or application code fails
	 */
	@Nonnull Map<String, Object> save(boolean confirmed) throws Exception {
		DialogsProtocol.markAskable();
		Bean saved = persist(ImplicitActionName.Save, confirmed);
		answered(saved);
		return changed(saved);
	}

	/**
	 * Saves the conversation's record as the view's OK does, and ends the conversation: as {@link #save}, with the
	 * bizlet's {@code preExecute} for OK, as both renderers run it ({@code SmartClientEditServlet}'s implicit action,
	 * PrimeFaces' {@code SaveAction(ok)}). In a list grid's record opened in the conversation, it goes back to the record
	 * below instead, as the browser closes that record's window.
	 *
	 * @param confirmed whether the agent confirmed the OK
	 * @return {@code saved}, the saved record's bizId, and the conversation when it goes on; never {@code null}
	 * @throws AgentRefusal as {@link #save} does, with OK in place of Save
	 * @throws Exception if the user may not save the bean, validation fails or application code fails
	 */
	@Nonnull Map<String, Object> ok(boolean confirmed) throws Exception {
		DialogsProtocol.markAskable();
		Bean saved = persist(ImplicitActionName.OK, confirmed);
		Map<String, Object> result = new LinkedHashMap<>(4);
		result.put(AgentToolNames.SAVED_KEY, Boolean.TRUE);
		result.put(Bean.DOCUMENT_ID, saved.getBizId());
		postRender(accessibleDocument(saved), saved);
		close(result);
		return result;
	}

	/**
	 * Cancels the conversation, as the view's Cancel does: ends it, and the caller rolls back and forgets it; in a list
	 * grid's record opened in the conversation, closes that record unsaved and goes back to the record below, as its
	 * window's Cancel does, discarding its changes and all they reached ({@link #leaveListed}). It runs whatever the
	 * view's Cancel shows, disabled or hidden: it is the agent's only way out of a conversation.
	 *
	 * @return {@code cancelled}, and the conversation when it goes on; never {@code null}
	 * @throws AgentRefusal as {@link #leaveListed} refuses
	 */
	@Nonnull Map<String, Object> cancel() {
		Map<String, Object> result = new LinkedHashMap<>(4);
		result.put(AgentToolNames.CANCELLED_KEY, Boolean.TRUE);
		if (frames.isZoomed()) {
			// the whole conversation is cancelled, as no zoomed-in view offers Cancel
			frames.clear();
		}
		else if (! frames.isEmpty()) {
			frames.refuseLosingBelow(CANCEL_ACTION);
			persistence.evictAllCached();
			close(result);
			frames.rereadBelow();
			return result;
		}
		close(result);
		return result;
	}

	/**
	 * Ends the conversation after the record's OK or delete, or, in a list grid's record opened in the conversation,
	 * goes back to the record below and answers the conversation, which goes on.
	 *
	 * @param result the answer, to which the conversation is added when it goes on; must not be {@code null}
	 */
	private void close(@Nonnull Map<String, Object> result) {
		if (frames.isEmpty()) {
			ended = true;
		}
		else {
			frames.pop();
			result.put(AgentToolNames.CONVERSATION_KEY, webContext.getWebId());
		}
		changed = true;
	}

	/**
	 * Saves the conversation's record for a Save or OK: refused below the record, and unless the view offers the
	 * action, confirmed when it has a confirmation text; then the bizlet's {@code preExecute} for the action, the
	 * user's create or update permission, and the save with the document and bizlet validation it runs.
	 *
	 * @param action {@code Save} or {@code OK}; must not be {@code null}
	 * @param confirmed whether the agent confirmed the action
	 * @return the saved bean, now the conversation's; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#ZOOMED_IN}, {@value AgentRefusal#ACTION_NOT_OFFERED} or
	 * 			{@value AgentRefusal#CONFIRMATION_REQUIRED}
	 * @throws Exception if the user may not save the bean, validation fails or application code fails
	 */
	private @Nonnull Bean persist(@Nonnull ImplicitActionName action, boolean confirmed) throws Exception {
		String actionName = action.name();
		frames.refuseZoomedIn(actionName);
		Bean bean = frames.currentBean();
		Document document = accessibleDocument(bean);
		View view = view(document, bean);
		refuseUnoffered(document, view, bean, action);
		refuseUnconfirmed(actionName, PolicyGate.confirmation(implicitAction(view, action)), confirmed);
		// OK is a save, which the audit names as 1b names a save
		audit(SAVE_ACTION);
		Bean saved = preExecute(action, document, bean, null);
		if (! (saved instanceof PersistentBean persistent)) {
			throw new AgentRefusal(AgentRefusal.UNSUPPORTED, document.getName() + " is not persistent and cannot be saved");
		}
		boolean persisted = persistent.isPersisted();
		if (! (persisted ? user.canUpdateDocument(document) : user.canCreateDocument(document))) {
			throw new SecurityException(persisted ? UPDATE_THIS_DATA : CREATE_THIS_DATA, user.getName());
		}
		saved = persistence.save(document, persistent);
		frames.replaceCurrentBean(saved);
		return saved;
	}

	/**
	 * Deletes the conversation's record as the view's Delete does, which ends the conversation for the caller (in a
	 * list grid's record opened in the conversation, goes back to the record below): the view offers Delete, the agent
	 * confirms its confirmation text, the person confirmed it, the user may delete it, it has not been changed or
	 * deleted by someone else since it was read, and the bizlet's {@code preExecute} for Delete runs before the delete.
	 *
	 * <p>Without the person's confirmation, the delete is held ({@link PolicyGate#holdDelete}), titled from the stored copy, and
	 * refused {@value AgentRefusal#HUMAN_CONFIRMATION_REQUIRED}.
	 *
	 * @param confirmed whether the agent confirms the delete's confirmation text
	 * @return {@code deleted}, and the conversation when it goes on; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#ZOOMED_IN}, {@value AgentRefusal#ACTION_NOT_OFFERED},
	 * 			{@value AgentRefusal#CONFIRMATION_REQUIRED}, or {@value AgentRefusal#HUMAN_CONFIRMATION_REQUIRED} with
	 * 			the hold set
	 * @throws Exception if the user may not delete the bean, it changed since it was read, or application code fails
	 */
	@Nonnull Map<String, Object> delete(boolean confirmed) throws Exception {
		DialogsProtocol.markAskable();
		frames.refuseZoomedIn(DELETE_ACTION);
		boolean listed = ! frames.isEmpty();
		if (listed) {
			frames.refuseLosingBelow(DELETE_ACTION);
		}
		Bean bean = frames.currentBean();
		Document document = accessibleDocument(bean);
		View view = view(document, bean);
		refuseUnoffered(document, view, bean, ImplicitActionName.Delete);
		String confirmation = deleteConfirmation(document, view);
		refuseUnconfirmed(DELETE_ACTION, confirmation, confirmed);
		boolean persisted = (bean instanceof PersistentBean) && bean.isPersisted();
		if (persisted && (! user.canDeleteDocument(document))) {
			throw new SecurityException(DELETE_THIS_DATA, user.getName());
		}
		audit(DELETE_ACTION);
		// the stored copy, not the conversation's bean, which the agent may have changed without saving
		Bean beanToDelete = persisted ? retrieveForDelete(document, (PersistentBean) bean) : bean;
		gate.holdDelete(confirmation, document, beanToDelete);
		beanToDelete = preExecute(ImplicitActionName.Delete, document, beanToDelete, null);
		if (persisted) {
			persistence.delete(document, (PersistentBean) beanToDelete);
		}
		postRender(document, beanToDelete);
		Map<String, Object> result = new LinkedHashMap<>(4);
		result.put(AgentToolNames.DELETED_KEY, Boolean.TRUE);
		close(result);
		if (listed) {
			// nothing the record reached stays in the session for a later save of the record below to write
			persistence.evictAllCached();
			frames.rereadBelow();
		}
		return result;
	}

	/**
	 * Sets the persistence's audit context for application code that runs next: an action name, the conversation's
	 * key, and the agent task run the request is a call of, if any.
	 *
	 * @param actionName the action's class name, {@value #SAVE_ACTION} or {@value #DELETE_ACTION}, or {@code null} for none
	 */
	private void audit(@Nullable String actionName) {
		persistence.setAuditContext(actionName, webContext.getKey(), taskRun);
	}

	/**
	 * Checks that the user may open a document, as the edit servlet does on every request, in the agent UX/UI
	 * ({@value UxUi#AGENT_NAME}), by the rule {@code describeSystem}'s edit items also apply
	 * ({@link AgentDiscovery#canOpen}): a menu item or role access with a {@code <uxui>} list reaches agents only when it
	 * names {@code agent}; one with no list reaches every UX/UI. {@code admin.AgentToken} is refused as a document that
	 * does not exist.
	 *
	 * @param document the document; must not be {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#NOT_FOUND} for {@code admin.AgentToken}
	 * @throws SecurityException if the user may not open the document's view in the agent UX/UI, or access the document
	 */
	private void checkAccess(@Nonnull Document document) {
		String moduleName = document.getOwningModuleName();
		String documentName = document.getName();
		if (AgentDiscovery.isAgentToken(document)) {
			throw notFound(moduleName, documentName);
		}
		if (! AgentDiscovery.canOpen(user, document)) {
			throw new SecurityException(documentName + " in module " + moduleName, user.getName());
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
	 * Returns the field the user can set for a binding: a field of the view, or a data grid's cell, named by its
	 * element binding ({@code <grid>ElementById(<row>).<column>}), whose row must be in the collection and whose row
	 * document the user must be able to update, as SmartClient edits a cell only then ({@code datagrid.js}
	 * {@code canEdit: this.canUpdate && this.canEdit}, {@code canUpdate} the row document's right); PrimeFaces checks
	 * no right for a cell, and the right to update the view's document is what {@code save} checks, as for a field.
	 *
	 * @param guard the view's guard for the bean; must not be {@code null}
	 * @param document the view's document; must not be {@code null}
	 * @param bean the view's bean; must not be {@code null}
	 * @param binding the binding as the view declares it, or a cell's element binding; must not be {@code null}
	 * @param clearing {@code true} when the value is being cleared
	 * @return the field; never {@code null}
	 * @throws AgentRefusal if the guard refuses the set, or {@value AgentRefusal#NOT_FOUND} for a cell whose row is not
	 * 			in the collection
	 * @throws SecurityException if the user may not update the document of a cell's row
	 */
	private @Nonnull Field settableField(@Nonnull ViewGuard guard,
											@Nonnull Document document,
											@Nonnull Bean bean,
											@Nonnull String binding,
											boolean clearing) {
		Field result = guard.getField(binding);
		Cell cell = (result == null) ? guard.getCell(binding) : null;
		if (cell != null) {
			result = cell.field();
		}
		if (result == null) {
			Display display = guard.getDisplay(binding);
			if (display != null) {
				throw new AgentRefusal(Refusal.DISABLED.getCode(), binding + " is shown read-only, by a " + display.getKind().getName());
			}
			throw refusal(Refusal.NOT_ON_VIEW, binding);
		}
		Refusal refusal = result.refuseSet(clearing);
		if (refusal != null) {
			throw refusal(refusal, binding);
		}
		if (cell != null) {
			Grid grid = cell.grid();
			element(bean, grid, cell.rowId());
			require(user.canUpdateDocument(relatedDocument(document, gridBinding(grid))), UPDATE_THIS_DATA);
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
	 * Refuses a built-in action unless the user's privileges let the view show it ({@link ViewActionPrivileges}), and
	 * a toolbar action, button or link of the bean's view offers it to the user enabled.
	 *
	 * @param document the bean's document; must not be {@code null}
	 * @param view the bean's view; must not be {@code null}
	 * @param bean the conversation's bean; must not be {@code null}
	 * @param implicitName the built-in action; must not be {@code null}
	 * @throws SecurityException if the user's privileges do not let the view show it
	 * @throws AgentRefusal as {@link #refuseUnlessEnabled} refuses
	 */
	private void refuseUnoffered(@Nonnull Document document,
									@Nonnull View view,
									@Nonnull Bean bean,
									@Nonnull ImplicitActionName implicitName) {
		if (! ViewActionPrivileges.permitted(user, document, implicitName)) {
			throw new SecurityException(implicitName.name(), user.getName());
		}
		refuseUnlessEnabled(ActionAvailability.directOffer(user, document, view, UxUi.AGENT_NAME, bean, implicitName), implicitName.name());
	}

	/**
	 * Refuses an action the view does not offer the user enabled.
	 *
	 * @param offer how the view offers the action; must not be {@code null}
	 * @param actionName the action, as the observation names it; must not be {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#ACTION_NOT_OFFERED} if the view does not offer it; {@code disabled} if
	 * 			it shows it but disables it
	 */
	private static void refuseUnlessEnabled(@Nonnull Offer offer, @Nonnull String actionName) {
		if (offer == Offer.NONE) {
			throw new AgentRefusal(AgentRefusal.ACTION_NOT_OFFERED, actionName + " is not offered by the view");
		}
		if (offer == Offer.DISABLED) {
			throw new AgentRefusal(Refusal.DISABLED.getCode(), actionName + " is disabled");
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
	 * Refuses an action of the view that moves a file or runs a report, named by its class or its name, before anything
	 * runs: agents cannot run them yet.
	 *
	 * @param view the bean's view; must not be {@code null}
	 * @param name the class or name the agent asked for; must not be {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#UNSUPPORTED} naming the action's kind and saying that nothing ran
	 */
	private static void refuseTransfer(@Nonnull View view, @Nonnull String name) {
		for (Action action : view.getActions()) {
			String kind = PolicyGate.transferKind(action);
			if ((kind != null) && (name.equals(action.getResourceName()) || name.equals(action.getName()))) {
				throw PolicyGate.transferRefusal(name, kind);
			}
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
	 * Returns the confirmation text of the view's Delete, as the renderers show it: the action's own, else their
	 * default, which names the document's singular alias ({@code ViewRenderer.preProcessAction}).
	 *
	 * @param document the bean's document; must not be {@code null}
	 * @param view the bean's view; must not be {@code null}
	 * @return the text, as plain text; never {@code null}
	 */
	static @Nonnull String deleteConfirmation(@Nonnull Document document, @Nonnull View view) {
		String result = PolicyGate.confirmation(implicitAction(view, ImplicitActionName.Delete));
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
		List<Bean> rows = AgentQuery.rows(model.fetch());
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
		ServerSideAction<Bean> action = gate.serverSideAction(document, className);
		Bean result = bean;
		if (! customer.interceptBeforeServerSideAction(document, className, result, webContext)) {
			ServerSideActionResult<Bean> actionResult = action.execute(result, webContext);
			customer.interceptAfterServerSideAction(document, className, actionResult, webContext);
			result = actionResult.getBean();
		}
		frames.replaceCurrentBean(result);
		return result;
	}

	/**
	 * Runs the interceptors and the bizlet's {@code preExecute} for an implicit action, as the edit servlet does.
	 *
	 * @param action the implicit action; must not be {@code null}
	 * @param document the bean's document; must not be {@code null}
	 * @param bean the bean; must not be {@code null}
	 * @param parent the bean of the view the action is taken from, as the renderers pass it for Add and Edit of a row
	 * 			or association, or {@code null} for none
	 * @return the bean the bizlet returns; never {@code null}
	 * @throws Exception if application code fails
	 */
	private @Nonnull Bean preExecute(@Nonnull ImplicitActionName action,
										@Nonnull Document document,
										@Nonnull Bean bean,
										@Nullable Bean parent)
	throws Exception {
		Bean result = bean;
		if (! customer.interceptBeforePreExecute(action, result, parent, webContext)) {
			Bizlet<Bean> bizlet = ((DocumentImpl) document).getBizlet(customer);
			if (bizlet != null) {
				result = bizlet.preExecute(action, result, parent, webContext);
			}
			customer.interceptAfterPreExecute(action, result, parent, webContext);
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
	 * Runs the interceptors and the bizlet's {@code postRender}, as the edit servlet does once its response is written:
	 * the request can no longer ask a question ({@link DialogsProtocol#unmarkAskable()}), as the call's work is done.
	 *
	 * @param document the bean's document; must not be {@code null}
	 * @param bean the rendered bean; must not be {@code null}
	 */
	private void postRender(@Nonnull Document document, @Nonnull Bean bean) {
		DialogsProtocol.unmarkAskable();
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
	 * conversation to be kept. The request can no longer ask a question ({@link DialogsProtocol#unmarkAskable()}), before
	 * the observation is built, as the edit servlet unmarks it before rendering.
	 *
	 * @param bean the conversation's bean; must not be {@code null}
	 * @return the observation; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#NOT_FOUND} if the bean is an {@code admin.AgentToken}
	 * @throws SecurityException if the user may not open the bean's document
	 */
	private @Nonnull Map<String, Object> changed(@Nonnull Bean bean) {
		// the call's work is done: a question from here on fails loudly, as in the browser
		DialogsProtocol.unmarkAskable();
		// application code may have swapped the bean for another document's, which the user must be able to open
		Document document = accessibleDocument(bean);
		Map<String, Object> result = observation(bean, document, view(document, bean));
		postRender(document, bean);
		changed = true;
		return result;
	}

	/**
	 * Retrieves the latest stored copy of a persisted bean to delete, as the edit servlets do: the conversation's whole
	 * session is cleared ({@code SmartClientEditServlet}, PrimeFaces' {@code DeleteAction}), so that the delete's flush
	 * writes no other record's unsaved change; the user must be able to read the copy; and it must not have been changed
	 * or deleted by someone else since the conversation read it. A list grid's record's delete then reads the
	 * conversation below it again ({@link FrameStack#rereadBelow}).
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
			throw new SecurityException(READ_THIS_DATA, user.getName());
		}
		OptimisticLock lock = Objects.requireNonNull(result.getBizLock(), "The persisted bean's optimistic lock");
		if (! lock.equals(bean.getBizLock())) {
			throw new OptimisticLockException(user, OperationType.delete, lock);
		}
		return result;
	}

	/**
	 * Describes the bean as its view shows it: the conversation, the title, the document, the bean's bizId, whether it
	 * is {@code created} and {@code persisted}, the visible fields, display widgets and tabs, the actions the view
	 * offers the user directly and the messages the request raised. All text is plain.
	 *
	 * <p>Each field has its binding, its label and help as the renderers show them (the form item's own, else the
	 * bound attribute's display name and description, the implicit ordinal attribute's for {@code bizOrdinal}, or the
	 * document's singular alias and description for {@code bizKey}; {@code ViewRenderer.preProcessWidget}), its group
	 * (the titles of the tabs, forms and boxes around it, outermost first), its type, typed value, required and
	 * disabled; a combo or radio group's options (at most {@value #MAX_OPTIONS}, with {@code optionsTruncated} beyond);
	 * and a lookup's query or model and the description it shows for its value. A field bound to a {@code secret} attribute is left out.
	 *
	 * <p>{@value AgentToolNames#TABS_KEY}, when the view shows a tab, lists the visible tabs in view order, each with its
	 * title, its group (so that tabs of one title in different tab panes can be told apart) and {@code disabled: true}
	 * when it, its tab pane or a tab or tab pane around it is disabled, as SmartClient disables it; a hidden tab is left
	 * out, as a hidden field or action is. The engine shows every tab's fields at once, so a tab's state changes nothing
	 * an agent can do (a field in a disabled tab is itself disabled); it tells a script's {@code tabSelect} and
	 * {@code testWidget} of a tab what the renderer would do.
	 *
	 * <p>A field's visibility and {@code disabled} take in what SmartClient's client-only event actions changed on the view
	 * since its last server answer, which {@value AgentToolNames#CLIENT_OVERRIDES_KEY} lists when there is any.
	 *
	 * <p>{@code created} is {@link Bean#isCreated()}: true for any bean made through {@code newInstance}, saved or not,
	 * which is what selects the edit view rather than the create view; {@code persisted} tells a saved bean from a new
	 * one.
	 *
	 * <p>Side effects: none beyond evaluating the view's conditions and a dynamic domain's values; an action the view
	 * does not offer is left out without logging.
	 *
	 * <p>Complexity: O(n + a * n) time, where n is the number of widgets (tabs included) in the view and a the number of
	 * its actions.
	 *
	 * @param bean the conversation's bean; must not be {@code null}
	 * @param document the bean's document; must not be {@code null}
	 * @param view the bean's view; must not be {@code null}
	 * @return a new mutable map; never {@code null}
	 */
	private @Nonnull Map<String, Object> observation(@Nonnull Bean bean, @Nonnull Document document, @Nonnull View view) {
		return observation(new Here(bean, document, view, guard(document, view, bean)), null, null);
	}

	/**
	 * Describes the bean as {@link #observation(Bean, Document, View)} does, with one grid's rows the page a
	 * {@code rows} call asks for.
	 *
	 * @param here the view; must not be {@code null}
	 * @param pagedName the name of the grid a {@code rows} call pages, or {@code null} for none
	 * @param page the page it asks for, or {@code null} for none
	 * @return a new mutable map; never {@code null}
	 */
	private @Nonnull Map<String, Object> observation(@Nonnull Here here, @Nullable String pagedName, @Nullable RowsPage page) {
		Bean bean = here.bean();
		Document document = here.document();
		View view = here.view();
		Map<String, Object> result = new LinkedHashMap<>();
		result.put(AgentToolNames.CONVERSATION_KEY, webContext.getWebId());
		result.put(AgentToolNames.TITLE_KEY, title(document, view, bean));
		String moduleName = document.getOwningModuleName();
		result.put(AgentToolNames.MODULE_KEY, moduleName);
		result.put(AgentToolNames.DOCUMENT_KEY, document.getName());
		result.put(Bean.DOCUMENT_ID, bean.getBizId());
		result.put(AgentToolNames.CREATED_KEY, Boolean.valueOf(bean.isCreated()));
		result.put(AgentToolNames.PERSISTED_KEY, Boolean.valueOf(bean.isPersisted()));
		if (! frames.isEmpty()) {
			result.put(AgentToolNames.ZOOM_KEY, zoomPath());
		}

		List<Field> visibleFields = here.guard().getVisibleFields();
		List<Map<String, Object>> fields = new ArrayList<>(visibleFields.size());
		Module module = customer.getModule(moduleName);
		for (Field field : visibleFields) {
			TargetMetaData target = BindUtil.getMetaDataForBinding(customer, module, document, field.getBinding());
			if (! isSecret(target)) {
				fields.add(field(bean, document, field, target));
			}
		}
		result.put(AgentToolNames.FIELDS_KEY, fields);
		List<Map<String, Object>> displays = displays(here);
		if (! displays.isEmpty()) {
			result.put(AgentToolNames.DISPLAY_KEY, displays);
		}
		List<Map<String, Object>> tabs = tabs(here);
		if (! tabs.isEmpty()) {
			result.put(AgentToolNames.TABS_KEY, tabs);
		}
		result.put(AgentToolNames.ACTIONS_KEY, availableActions(here));

		List<Map<String, String>> messages = new ArrayList<>();
		addTexts(messages, webContext.getGrowls());
		addTexts(messages, webContext.getMessages());
		result.put(AgentToolNames.MESSAGES_KEY, messages);
		result.put(AgentToolNames.GRIDS_KEY, grids(here, pagedName, page));
		ClientOverrides overrides = frames.overrides();
		if (! overrides.isEmpty()) {
			result.put(AgentToolNames.CLIENT_OVERRIDES_KEY, clientOverrides(document, overrides));
		}
		PendingQuestion waiting = webContext.getWaitingQuestion();
		if (waiting != null) {
			result.put(AgentRefusal.PENDING_QUESTION_KEY, DefaultAgentService.observed(DefaultAgentService.agentQuestion(waiting)));
		}
		return result;
	}

	/**
	 * Describes the visible display widgets of the view (blurbs, labels, links and progress bars), in view order, as
	 * plain text: each with its kind, its binding when it shows a binding's value, its text and its group. A widget
	 * whose text reads what an agent may not see (a {@code secret} attribute, or a bizKey that names one) is left out,
	 * as is one with no text.
	 *
	 * @param here the view; must not be {@code null}
	 * @return a new list; never {@code null}
	 */
	private @Nonnull List<Map<String, Object>> displays(@Nonnull Here here) {
		List<Map<String, Object>> result = new ArrayList<>();
		Document document = here.document();
		Bean bean = here.bean();
		for (Display display : here.guard().getDisplays()) {
			String text = display.isVisible() ? displayText(document, bean, display) : null;
			if (text != null) {
				Map<String, Object> entry = new LinkedHashMap<>(8);
				entry.put(AgentToolNames.KIND_KEY, display.getKind().getName());
				AgentDiscovery.putIfNotNull(entry, AgentToolNames.BINDING_KEY, display.getBinding());
				entry.put(AgentToolNames.TEXT_KEY, text);
				putGroup(entry, display.getGroup());
				result.add(entry);
			}
		}
		return result;
	}

	/**
	 * Describes the visible tabs of the view, in view order, as plain text: each with its localised title, its group
	 * (the titles of the tabs, forms and boxes around it, outermost first, as a field's) and {@code disabled: true} when
	 * SmartClient would not let the user select it; a hidden tab is left out (see {@link TabState}).
	 *
	 * @param here the view; must not be {@code null}
	 * @return a new list; empty when the view shows no tab; never {@code null}
	 */
	private static @Nonnull List<Map<String, Object>> tabs(@Nonnull Here here) {
		List<TabState> all = here.guard().getTabs();
		List<Map<String, Object>> result = new ArrayList<>(all.size());
		for (TabState tab : all) {
			if (tab.isVisible()) {
				Map<String, Object> entry = new LinkedHashMap<>(4);
				entry.put(AgentToolNames.TITLE_KEY, OWASP.messageText(tab.getTitle()));
				putGroup(entry, tab.getGroup());
				if (! tab.isEnabled()) {
					entry.put(AgentToolNames.DISABLED_KEY, Boolean.TRUE);
				}
				result.add(entry);
			}
		}
		return result;
	}

	/**
	 * Adds the group of a field, display widget or tab: the titles around it, outermost first, as plain text; nothing
	 * when there are none.
	 *
	 * @param entry the entry, which this adds to; must not be {@code null}
	 * @param groups the localised titles, outermost first; must not be {@code null}
	 */
	private static void putGroup(@Nonnull Map<String, Object> entry, @Nonnull List<String> groups) {
		if (! groups.isEmpty()) {
			List<String> group = new ArrayList<>(groups.size());
			for (String title : groups) {
				group.add(OWASP.messageText(title));
			}
			entry.put(AgentToolNames.GROUP_KEY, group);
		}
	}

	/**
	 * Returns a display widget's text as the browser shows it, as plain text: a bound label's or progress bar's value
	 * as display text (empty for none); a blurb's markup, or a label's or link's own text, with its expressions
	 * evaluated against the bean.
	 *
	 * @param document the bean's document; must not be {@code null}
	 * @param bean the bean; must not be {@code null}
	 * @param display the display widget; must not be {@code null}
	 * @return the text, or {@code null} when it reads what an agent may not see, or there is none
	 */
	private @Nullable String displayText(@Nonnull Document document, @Nonnull Bean bean, @Nonnull Display display) {
		String binding = display.getBinding();
		if (binding != null) {
			if (! isDescribed(document, binding)) {
				return null;
			}
			return (BindUtil.get(bean, binding) == null) ? "" : OWASP.messageText(BindUtil.getDisplay(customer, bean, binding));
		}
		MetaData widget = display.getWidget();
		String expression = null;
		if (widget instanceof Blurb blurb) {
			expression = blurb.getLocalisedMarkup();
		}
		else if (widget instanceof Label label) {
			expression = label.getLocalisedValue();
		}
		else if (widget instanceof Link link) {
			expression = link.getLocalisedValue();
		}
		if ((expression != null) && AgentDiscovery.isExpressionDescribed(customer, document, expression)) {
			return OWASP.messageText(BindUtil.formatMessage(expression, bean));
		}
		return null;
	}

	/**
	 * Describes what the client-only event actions changed on the view since its last server answer: for each binding
	 * they forced, its forced {@code disabled} and {@code invisible} states, each only when forced; a binding to a
	 * {@code secret} attribute is left out, as from the fields.
	 *
	 * @param document the view's document; must not be {@code null}
	 * @param overrides the current frame's record, not empty; must not be {@code null}
	 * @return a new list, in the order the actions first forced each binding; never {@code null}
	 */
	private @Nonnull List<Map<String, Object>> clientOverrides(@Nonnull Document document, @Nonnull ClientOverrides overrides) {
		Set<String> bindings = overrides.getBindings();
		List<Map<String, Object>> result = new ArrayList<>(bindings.size());
		for (String binding : bindings) {
			if (! isSecret(binding(document, binding))) {
				Map<String, Object> entry = new LinkedHashMap<>(4);
				entry.put(AgentToolNames.BINDING_KEY, binding);
				AgentDiscovery.putIfNotNull(entry, AgentToolNames.DISABLED_KEY, overrides.getDisabled(binding));
				AgentDiscovery.putIfNotNull(entry, AgentToolNames.INVISIBLE_KEY, overrides.getInvisible(binding));
				result.add(entry);
			}
		}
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
		return OWASP.messageText(AgentDiscovery.isExpressionDescribed(customer, document, title) ?
									BindUtil.formatMessage(title, bean) :
									document.getLocalisedSingularAlias());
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
		result.put(AgentToolNames.BINDING_KEY, binding);
		putLabels(result, field, attribute, target.getDocument());
		if (attribute == null) {
			// an implicit attribute (bizKey, bizId...), which the browser shows as text and never posts back
			result.put(AgentToolNames.TYPE_KEY, IMPLICIT);
			// a bizKey that reads what an agent may not see is left out, as from a query
			String step = binding.substring(binding.lastIndexOf('.') + 1);
			if ((! Bean.BIZ_KEY.equals(step)) || AgentDiscovery.isBizKeyDescribed(customer, target.getDocument())) {
				result.put(AgentToolNames.VALUE_KEY, (value == null) ? null : value.toString());
			}
			result.put(AgentToolNames.REQUIRED_KEY, Boolean.FALSE);
			result.put(AgentToolNames.DISABLED_KEY, Boolean.TRUE);
			return result;
		}
		AttributeType type = attribute.getAttributeType();
		result.put(AgentToolNames.TYPE_KEY, type.name());
		if (AgentValues.isContent(type)) {
			// a file's name, type and size, never its bytes; a file the user may not access is left out, as the
			// browser would not serve it
			AttachmentContent content = storedContent(value);
			if ((content == null) || canAccessContent(content, attribute)) {
				result.put(AgentToolNames.VALUE_KEY, (content == null) ? null : AgentContent.describe(content));
			}
		}
		else if (AgentValues.isSupported(type)) {
			result.put(AgentToolNames.VALUE_KEY, AgentValues.encode(type, value));
		}
		result.put(AgentToolNames.REQUIRED_KEY, Boolean.valueOf(attribute.isRequired()));
		result.put(AgentToolNames.DISABLED_KEY, Boolean.valueOf(! field.isEnabled()));
		InputWidget widget = field.getWidget();
		if ((widget instanceof Combo) || (widget instanceof Radio)) {
			putOptions(result, document, bean, binding);
		}
		else if ((widget instanceof MembershipWidget) && (value instanceof List<?> beans)) {
			List<String> members = new ArrayList<>(beans.size());
			for (Object member : beans) {
				members.add(((Bean) member).getBizId());
			}
			result.put(AgentToolNames.MEMBERS_KEY, members);
			// the candidates, none when the user cannot read them, as a set refuses them
			if (user.canReadDocument(target.getDocument().getRelatedDocument(customer, attribute.getName()))) {
				putOptions(result, document, bean, binding);
			}
			else {
				putDomainValues(result, List.of());
			}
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
		result.put(AgentToolNames.LABEL_KEY, OWASP.messageText(label));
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
			result.put(AgentToolNames.HELP_KEY, OWASP.messageText(help));
		}
		putGroup(result, field.getGroup());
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
		result.put(AgentToolNames.LOOKUP_KEY, (modelName == null) ? lookupQuery(lookup, document, binding).getName() : modelName);
		if (value instanceof Bean related) {
			String descriptionBinding = lookup.getDescriptionBinding();
			Document relatedDocument = customer.getModule(related.getBizModule()).getDocument(customer, related.getBizDocument());
			if (isDescribed(relatedDocument, descriptionBinding)) {
				result.put(AgentToolNames.DESCRIPTION_KEY, OWASP.messageText(BindUtil.getDisplay(customer, related, descriptionBinding)));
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
			option.put(AgentToolNames.CODE_KEY, domainValue.getCode());
			option.put(AgentToolNames.DESCRIPTION_KEY, OWASP.messageText(domainValue.getLocalisedDescription()));
			options.add(option);
		}
		result.put(AgentToolNames.OPTIONS_KEY, options);
		if (size > MAX_OPTIONS) {
			result.put(AgentToolNames.OPTIONS_TRUNCATED_KEY, Boolean.TRUE);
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
				String summary = message.get(AgentToolNames.SUMMARY_KEY);
				if (summary != null) {
					text.put(AgentToolNames.SUMMARY_KEY, OWASP.messageText(summary));
				}
				result.add(text);
			}
		}
	}

	/**
	 * Lists the actions the view offers the user directly for the bean (a toolbar action, button or link, see
	 * {@link ActionAvailability#directOffer}): custom actions by class, in view order and once each, each with
	 * its {@link AgentPolicy} when it is not {@code allow} ({@code human}: the person is asked before it runs;
	 * {@code never}: no agent may run it, though the person can in Skyve); then {@code Save}, {@code Delete}, {@code OK} and {@code Cancel} when
	 * offered at the record (or a list grid's record opened in the conversation), or {@code ZoomOut} when offered zoomed
	 * in below it ({@link ActionAvailability#frameOffer}) and {@code Remove} when the row zoomed into can be
	 * removed there ({@link #frameRemoveRefusal}); each with its name, its label (its localised display name, else the
	 * built-in action's, else its class) and its confirmation text, if it has one (Delete always has). An action the view
	 * shows but disables is listed with {@code disabled: true}, as a disabled field is (Remove only when it can run, and
	 * Cancel never disabled, as {@link #cancel} always runs); one it hides, does not offer, or the user's privileges do
	 * not let it show ({@link ViewActionPrivileges}, as the browsers decide), is left out.
	 *
	 * @param here the view; must not be {@code null}
	 * @return a new mutable list; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#UNSUPPORTED} if an offered action's class is not a server-side action
	 */
	private @Nonnull List<Map<String, Object>> availableActions(@Nonnull Here here) {
		Document document = here.document();
		View view = here.view();
		Bean bean = here.bean();
		List<Map<String, Object>> result = customActions(document, view, bean);
		if (frames.isZoomed()) {
			addOffered(result, document, view, ImplicitActionName.ZoomOut,
						ActionAvailability.frameOffer(user, document, view, UxUi.AGENT_NAME, bean, ImplicitActionName.ZoomOut, true));
			if (isFrameRemoveListed(here)) {
				result.add(implicitActionEntry(document, view, ImplicitActionName.Remove));
			}
		}
		else {
			addRecordActions(result, document, view, bean);
		}
		return result;
	}

	/**
	 * Adds the built-in actions offered at the record, as {@link #availableActions} lists them: Save and Delete when
	 * the view offers them directly, then OK and Cancel when it offers them at the root, each disabled or not (Cancel
	 * never disabled).
	 *
	 * @param result the actions, which this adds to; must not be {@code null}
	 * @param document the record's document; must not be {@code null}
	 * @param view the record's view; must not be {@code null}
	 * @param bean the record; must not be {@code null}
	 */
	private void addRecordActions(@Nonnull List<Map<String, Object>> result, @Nonnull Document document, @Nonnull View view, @Nonnull Bean bean) {
		for (ImplicitActionName implicitName : new ImplicitActionName[] {ImplicitActionName.Save, ImplicitActionName.Delete}) {
			addOffered(result, document, view, implicitName, ActionAvailability.directOffer(user, document, view, UxUi.AGENT_NAME, bean, implicitName));
		}
		addOffered(result, document, view, ImplicitActionName.OK,
					ActionAvailability.frameOffer(user, document, view, UxUi.AGENT_NAME, bean, ImplicitActionName.OK, false));
		Offer cancel = ActionAvailability.frameOffer(user, document, view, UxUi.AGENT_NAME, bean, ImplicitActionName.Cancel, false);
		// cancel always runs, so it is never listed disabled
		addOffered(result, document, view, ImplicitActionName.Cancel, (cancel == Offer.DISABLED) ? Offer.ENABLED : cancel);
	}

	/**
	 * Adds a built-in action as {@link #availableActions} lists it: when the view offers it and the user's privileges
	 * let it show ({@link ViewActionPrivileges}), marked disabled when the view shows it disabled.
	 *
	 * @param result the actions, which this adds to; must not be {@code null}
	 * @param document the record's document; must not be {@code null}
	 * @param view the record's view; must not be {@code null}
	 * @param implicitName the built-in action; must not be {@code null}
	 * @param offer how the view offers it; must not be {@code null}
	 */
	private void addOffered(@Nonnull List<Map<String, Object>> result,
							@Nonnull Document document,
							@Nonnull View view,
							@Nonnull ImplicitActionName implicitName,
							@Nonnull Offer offer) {
		if ((offer != Offer.NONE) && ViewActionPrivileges.permitted(user, document, implicitName)) {
			Map<String, Object> entry = implicitActionEntry(document, view, implicitName);
			putDisabled(entry, offer);
			result.add(entry);
		}
	}

	/**
	 * Marks an action of the observation disabled when the view shows it disabled; an enabled action has no
	 * {@code disabled} key.
	 *
	 * @param entry the action's entry, which this adds to; must not be {@code null}
	 * @param offer how the view offers the action, not {@link Offer#NONE}; must not be {@code null}
	 */
	private static void putDisabled(@Nonnull Map<String, Object> entry, @Nonnull Offer offer) {
		if (offer == Offer.DISABLED) {
			entry.put(AgentToolNames.DISABLED_KEY, Boolean.TRUE);
		}
	}

	/**
	 * Lists the custom actions the view offers the user directly for the bean, by class, in view order and once each,
	 * each with its label, its confirmation text if it has one, its {@link AgentPolicy} if it is not {@code allow}, and
	 * {@code disabled} if the view shows it but disables it, as {@link #availableActions} lists them. A class two actions
	 * share is offered as the more available of them: enabled if either is. A class the user may not execute is left
	 * out, as the browsers show no trigger for it ({@link ViewActionPrivileges}).
	 *
	 * @param document the bean's document; must not be {@code null}
	 * @param view the view; must not be {@code null}
	 * @param bean the bean; must not be {@code null}
	 * @return a new mutable list; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#UNSUPPORTED} if an offered action's class is not a server-side action
	 */
	private @Nonnull List<Map<String, Object>> customActions(@Nonnull Document document, @Nonnull View view, @Nonnull Bean bean) {
		List<Map<String, Object>> result = new ArrayList<>();
		Set<String> names = new LinkedHashSet<>();
		for (Action action : view.getActions()) {
			String className = action.getResourceName();
			if ((action.getImplicitName() == null) && (className != null) && names.add(className) &&
					ViewActionPrivileges.permitted(user, document, null, action)) {
				Offer offer = ActionAvailability.directOffer(user, document, view, UxUi.AGENT_NAME, bean, className);
				if (offer != Offer.NONE) {
					String displayName = action.getLocalisedDisplayName();
					Map<String, Object> entry = action(className, (displayName == null) ? className : displayName, PolicyGate.confirmation(action));
					AgentPolicy policy = gate.policy(document, className);
					if (policy != AgentPolicy.allow) {
						entry.put(AgentToolNames.POLICY_KEY, policy.name());
					}
					putDisabled(entry, offer);
					result.add(entry);
				}
			}
		}
		return result;
	}

	/**
	 * Decides whether the observation of the zoomed-in view lists Remove: the row zoomed into can be removed there
	 * ({@link #frameRemoveRefusal}).
	 *
	 * @param here the zoomed-in view; must not be {@code null}
	 * @return {@code true} to list it
	 */
	private boolean isFrameRemoveListed(@Nonnull Here here) {
		Bean parent = Objects.requireNonNull(frames.parentBean(), FrameStack.FRAME_PARENT);
		Document parentDocument = accessibleDocument(parent);
		ViewGuard parentGuard = ViewGuard.guard(user, parentDocument, view(parentDocument, parent), UxUi.AGENT_NAME, parent);
		return frameRemoveRefusal(here, frames.top(), parentGuard) == null;
	}

	/**
	 * Describes a built-in action as an action of the observation: its label is the view's action's localised display
	 * name, else the built-in action's; Delete has its confirmation text, and the others the view's, if it gives one.
	 *
	 * @param document the bean's document; must not be {@code null}
	 * @param view the bean's view; must not be {@code null}
	 * @param implicitName the built-in action; must not be {@code null}
	 * @return a new mutable map; never {@code null}
	 */
	private static @Nonnull Map<String, Object> implicitActionEntry(@Nonnull Document document,
																		@Nonnull View view,
																		@Nonnull ImplicitActionName implicitName) {
		Action action = implicitAction(view, implicitName);
		String displayName = (action == null) ? null : action.getLocalisedDisplayName();
		return action(implicitName.name(),
						(displayName == null) ? implicitName.getLocalisedDisplayName() : displayName,
						(implicitName == ImplicitActionName.Delete) ? deleteConfirmation(document, view) : PolicyGate.confirmation(action));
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
		result.put(AgentToolNames.NAME_KEY, name);
		result.put(AgentToolNames.LABEL_KEY, OWASP.messageText(label));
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
		return document.getView(UxUi.AGENT_NAME, customer, bean.isCreated() ? ViewType.edit.toString() : ViewType.create.toString());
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
