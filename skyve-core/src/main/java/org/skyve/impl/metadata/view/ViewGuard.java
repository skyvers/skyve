package org.skyve.impl.metadata.view;

import java.io.Serial;
import java.io.Serializable;
import java.util.ArrayList;
import java.util.Collection;
import java.util.Collections;
import java.util.EnumMap;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

import org.skyve.domain.Bean;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.metadata.module.ModuleImpl;
import org.skyve.impl.metadata.view.container.HBox;
import org.skyve.impl.metadata.view.container.Tab;
import org.skyve.impl.metadata.view.container.VBox;
import org.skyve.impl.metadata.view.container.form.Form;
import org.skyve.impl.metadata.view.container.form.FormItem;
import org.skyve.impl.metadata.view.event.Changeable;
import org.skyve.impl.metadata.view.event.Editable;
import org.skyve.impl.metadata.view.event.EventAction;
import org.skyve.impl.metadata.view.event.Focusable;
import org.skyve.impl.metadata.view.event.Removable;
import org.skyve.impl.metadata.view.event.Selectable;
import org.skyve.impl.metadata.view.event.SetDisabledEventAction;
import org.skyve.impl.metadata.view.event.SetInvisibleEventAction;
import org.skyve.impl.metadata.view.event.ToggleDisabledEventAction;
import org.skyve.impl.metadata.view.event.ToggleVisibilityEventAction;
import org.skyve.impl.metadata.view.widget.Blurb;
import org.skyve.impl.metadata.view.widget.Link;
import org.skyve.impl.metadata.view.widget.bound.Label;
import org.skyve.impl.metadata.view.widget.bound.ProgressBar;
import org.skyve.impl.metadata.view.widget.bound.ZoomIn;
import org.skyve.impl.metadata.view.widget.bound.input.CheckBox;
import org.skyve.impl.metadata.view.widget.bound.input.CheckMembership;
import org.skyve.impl.metadata.view.widget.bound.input.ColourPicker;
import org.skyve.impl.metadata.view.widget.bound.input.Combo;
import org.skyve.impl.metadata.view.widget.bound.input.Comparison;
import org.skyve.impl.metadata.view.widget.bound.input.ContentSignature;
import org.skyve.impl.metadata.view.widget.bound.input.ContentUpload;
import org.skyve.impl.metadata.view.widget.bound.input.Geometry;
import org.skyve.impl.metadata.view.widget.bound.input.GeometryMap;
import org.skyve.impl.metadata.view.widget.bound.input.HTML;
import org.skyve.impl.metadata.view.widget.bound.input.InputWidget;
import org.skyve.impl.metadata.view.widget.bound.input.ListMembership;
import org.skyve.impl.metadata.view.widget.bound.input.LookupDescription;
import org.skyve.impl.metadata.view.widget.bound.input.Password;
import org.skyve.impl.metadata.view.widget.bound.input.Radio;
import org.skyve.impl.metadata.view.widget.bound.input.RichText;
import org.skyve.impl.metadata.view.widget.bound.input.Slider;
import org.skyve.impl.metadata.view.widget.bound.input.Spinner;
import org.skyve.impl.metadata.view.widget.bound.input.TextArea;
import org.skyve.impl.metadata.view.widget.bound.input.TextField;
import org.skyve.impl.metadata.view.widget.bound.tabular.AbstractDataWidget;
import org.skyve.impl.metadata.view.widget.bound.tabular.AbstractListWidget;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataGrid;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataGridBoundColumn;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataGridContainerColumn;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataRepeater;
import org.skyve.impl.metadata.view.widget.bound.tabular.ListGrid;
import org.skyve.impl.metadata.view.widget.bound.tabular.ListRepeater;
import org.skyve.impl.metadata.view.widget.bound.tabular.TreeGrid;
import org.skyve.metadata.MetaData;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.user.User;
import org.skyve.metadata.view.Disableable;
import org.skyve.metadata.view.Invisible;
import org.skyve.metadata.view.View;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Decides, for a view as rendered for a bean, which bindings a user can see and type into, and what its grids and
 * zoom-in widgets offer: the view guard of a conversation driven without a browser.
 *
 * <p>The walk finds every input widget of the view outside data grids and repeaters, with its {@code <component>}
 * fragments walked in place, and records for each binding whether its widget is visible (it and every enclosing
 * container) and enabled (it and every enclosing form and tab, and for a text field or text area, not
 * {@code editable="false"}), with the conditions evaluated against the bean, as the SmartClient renderer evaluates them
 * when it applies posted values; for a lookup, it also records whether its pick, clear, edit and add are offered. When
 * several widgets have one binding, the binding takes the one the user can do most with: enabled and visible, then
 * visible, then the first.
 *
 * <p>The walk also records each data grid, data repeater, list grid, list repeater and tree grid as a {@link Grid}:
 * whether it is visible and enabled, which of add, zoom, edit, remove and select it offers, its handlers and its
 * columns. A bound column of a data grid or repeater is a cell of each row, guarded by the field rules (see
 * {@link #getCell(String)}). Every condition of a grid, of its columns and of their widgets is evaluated against the
 * bean, not the row, as both renderers evaluate them (see {@link Grid}). Each {@code zoomIn} widget is recorded as a
 * {@link Zoomable}, and each tab as a {@link TabState}: whether it is visible and enabled through its tab pane and its
 * containers, and the groups it is in.
 *
 * <p>Each field also records what the renderers show around its widget: its form item's own localised label and help,
 * when the item gives them (the renderers otherwise fall back to the bound attribute's localised display name and
 * description, which the caller resolves; {@code ViewRenderer.preProcessWidget}), and the localised titles of the
 * groups it is in, outermost first: each enclosing tab's title, and each enclosing form, vertical box or horizontal box
 * that the renderers show with its border title, that is one with a border title that is bordered or collapsible
 * ({@code SmartClientViewRenderer.bordered} and {@code border}, {@code FacesViewRenderer}'s {@code cb.border}). A field
 * is recorded whatever its attribute's sensitivity: what may be shown to whom is the caller's to decide.
 *
 * <p>The client-only event actions ({@code <setDisabled>}, {@code <setInvisible>}, {@code <toggleDisabled>},
 * {@code <toggleVisibility>}), which only SmartClient runs, are taken into account through the caller's
 * {@link ClientOverrides}: a field the record forces disabled or hidden is so whatever its own condition says, and one
 * it forces enabled or shown is so unless an enclosing container is not, as SmartClient's server takes and sends every
 * client-only action's target whatever its own conditions say ({@code ViewJSONManipulator}). Whether a
 * {@code <server>} handler on such a field may run is {@link ActionAvailability}'s to say, against the server's own
 * conditions, as SmartClient's server decides it. The walk also evaluates the conditions those
 * actions read ({@link #getClientConditions()}), which the caller snapshots at each server answer, as SmartClient reads
 * them from the last answer's values.
 *
 * <p>The guard answers for the bean and view it is given, wherever that bean is in a conversation: for a zoomed-in
 * row or association, the caller passes the zoomed-in bean and the view shown for it, and every binding the guard
 * reports is relative to that bean.
 *
 * <p>This class only interprets view metadata; permission checks (such as the user's rights on a grid's row document)
 * and action availability (see {@link ActionAvailability}) stay with the callers.
 *
 * <p>Side effects: the bean is used through {@link Bean#evaluateCondition(String)}, which can run application code
 * (condition methods and expressions), and through {@link BindUtil#get(Object, String)} for the value of each
 * {@code zoomIn} widget's binding. As in every {@link ViewVisitor} walk, shared default input widget metadata has its
 * binding set and then restored while it is visited.
 *
 * <p>Threading: thread-confined. {@link #guard(User, Document, View, String, Bean, ClientOverrides)} creates an
 * instance for one walk; its result must not be shared across threads.
 *
 * @since 12.0
 * @see ActionAvailability
 */
public final class ViewGuard extends NoOpViewVisitor {
	/** The element form of a binding to one row of a collection, as {@link BindUtil#createIdBinding(String, String)} writes it. */
	private static final String ELEMENT_BY_ID = "ElementById(";

	/**
	 * Why the guard refuses an operation on a binding, a grid, a lookup or a zoom-in widget.
	 */
	public enum Refusal {
		/**
		 * No input widget of the view outside data grids and repeaters has the binding; or the grid, lookup or zoom-in
		 * widget does not show the operation at all (a {@code show...="false"}, a data grid that is not editable, or a
		 * repeater).
		 */
		NOT_ON_VIEW("notOnView"),
		/** The binding's widget, the grid or the zoom-in widget, or a container of it, is invisible for the bean. */
		INVISIBLE("invisible"),
		/**
		 * The binding's widget, the grid or the zoom-in widget, or a form or tab holding it, is disabled for the bean, or a
		 * text widget is not editable, or the operation's own disable condition is true.
		 */
		DISABLED("disabled");

		/** The reason code callers report the refusal with. */
		private final @Nonnull String code;

		/**
		 * Creates a refusal with its reason code.
		 *
		 * @param code the reason code; must not be {@code null}
		 */
		Refusal(@Nonnull String code) {
			this.code = code;
		}

		/**
		 * Returns the reason code callers report the refusal with, such as {@code notOnView}.
		 *
		 * @return the code; never {@code null}
		 */
		public @Nonnull String getCode() {
			return code;
		}
	}

	/**
	 * The input widget that a view shows for one binding, or for one column of a data grid or repeater, with its state
	 * for the bean the view was walked for.
	 *
	 * <p>Immutable; the widget metadata is shared with the view and must not be changed.
	 */
	public static final class Field {
		/** The binding, as the view declares it; for a cell, the column's binding, relative to the row. */
		private final @Nonnull String binding;
		/** The input widget metadata; for a {@code <default>} widget, the attribute's shared default widget. */
		private final @Nonnull InputWidget widget;
		/** Whether the widget and all its containers are visible. */
		private final boolean visible;
		/** Whether the widget and all its containers are enabled, and a text widget editable. */
		private final boolean enabled;
		/** What a lookup offers besides a value; everything for any other widget. */
		private final @Nonnull LookupState lookup;
		/** How the renderers present the widget: its form item's label and help, and its groups. */
		private final @Nonnull Presentation presentation;

		/**
		 * How the renderers present a widget, beyond its bound attribute's own display name and description.
		 *
		 * @param label the form item's own localised label (for a cell, its column's localised title), or {@code null}
		 * 			when it gives none or the widget is not in a form
		 * @param help the form item's own localised help, or {@code null} when it gives none or the widget is not in a
		 * 			form
		 * @param group the localised titles of the groups the widget is in, outermost first; unmodifiable, never
		 * 			{@code null}
		 */
		private record Presentation(@Nullable String label, @Nullable String help, @Nonnull List<String> group) {}

		/**
		 * What a lookup's buttons offer for the bean, with its conditions evaluated against it; for any other widget,
		 * {@link #ANY}.
		 *
		 * @param pickable whether a value can be picked: {@code false} when the pick is disabled
		 * @param clearable whether the value can be cleared: {@code false} when the clear is disabled
		 * @param editable whether the lookup shows Edit and New at all: {@code false} for {@code editable="false"}
		 * @param editAllowed whether Edit is not disabled by its condition
		 * @param addAllowed whether New is not disabled by its condition
		 */
		private record LookupState(boolean pickable, boolean clearable, boolean editable, boolean editAllowed, boolean addAllowed) {
			/** The state of a widget that is not a lookup: nothing is disabled. */
			private static final LookupState ANY = new LookupState(true, true, true, true, true);
		}

		/**
		 * Creates the state of one widget.
		 *
		 * @param binding the binding the widget had when it was visited; must not be {@code null}
		 * @param widget the widget metadata; must not be {@code null}
		 * @param visible whether the widget and all its containers are visible
		 * @param enabled whether the widget and all its containers are enabled, and a text widget editable
		 * @param lookup what a lookup offers besides a value; {@link LookupState#ANY} for another widget; must not be
		 * 			{@code null}
		 * @param presentation the widget's label, help and groups; must not be {@code null}
		 */
		private Field(@Nonnull String binding,
						@Nonnull InputWidget widget,
						boolean visible,
						boolean enabled,
						@Nonnull LookupState lookup,
						@Nonnull Presentation presentation) {
			this.binding = binding;
			this.widget = widget;
			this.visible = visible;
			this.enabled = enabled;
			this.lookup = lookup;
			this.presentation = presentation;
		}

		/**
		 * Returns the binding as the view declares it; for a cell, the column's binding, relative to the row.
		 *
		 * @return the binding; never {@code null}
		 */
		public @Nonnull String getBinding() {
			return binding;
		}

		/**
		 * Returns the input widget metadata, shared with the view.
		 *
		 * @return the widget; never {@code null}
		 */
		public @Nonnull InputWidget getWidget() {
			return widget;
		}

		/**
		 * Indicates whether the widget and all its containers are visible for the bean.
		 *
		 * @return {@code true} if the user can see the widget
		 */
		public boolean isVisible() {
			return visible;
		}

		/**
		 * Indicates whether the widget and all its containers are enabled for the bean, and a text widget editable; for a
		 * cell, whether the user can edit it (see {@link ViewGuard#getCell(String)}).
		 *
		 * @return {@code true} if the user can type into the widget when it is visible
		 */
		public boolean isEnabled() {
			return enabled;
		}

		/**
		 * Returns the label the widget's form item gives, localised, as the renderers show it in place of the bound
		 * attribute's display name; for a cell, its column's title.
		 *
		 * @return the label, or {@code null} when the item gives none (or the widget is not in a form), and the
		 * 			renderers show the bound attribute's localised display name
		 */
		public @Nullable String getLabel() {
			return presentation.label();
		}

		/**
		 * Returns the help the widget's form item gives, localised, as the renderers show it in place of the bound
		 * attribute's description.
		 *
		 * @return the help, or {@code null} when the item gives none (or the widget is not in a form), and the renderers
		 * 			show the bound attribute's localised description, if it has one
		 */
		public @Nullable String getHelp() {
			return presentation.help();
		}

		/**
		 * Returns the localised titles of the groups the widget is in, as the renderers show them: enclosing tabs, and
		 * enclosing forms and boxes shown with a border title, outermost first.
		 *
		 * @return the titles, unmodifiable, empty when there are none; never {@code null}
		 */
		public @Nonnull List<String> getGroup() {
			return presentation.group();
		}

		/**
		 * Decides whether the user can set the widget's value: it is visible and enabled, and for a lookup, its pick
		 * (or, when clearing, its clear) is not disabled.
		 *
		 * @param clearing {@code true} when the value is being cleared (set to {@code null})
		 * @return why the set is refused, or {@code null} if it is allowed
		 */
		public @Nullable Refusal refuseSet(boolean clearing) {
			if (! visible) {
				return Refusal.INVISIBLE;
			}
			if ((! enabled) || (! (clearing ? lookup.clearable() : lookup.pickable()))) {
				return Refusal.DISABLED;
			}
			return null;
		}

		/**
		 * Decides whether the user can zoom into the lookup's record with its Edit button, as SmartClient's lookup
		 * offers it ({@code types.js}: Edit is enabled when the lookup is not disabled, {@code editable} is not false and
		 * its edit is not disabled). The caller still checks that there is a record, and the user's right to update it.
		 *
		 * @return {@link Refusal#NOT_ON_VIEW} if the widget is not a lookup or has {@code editable="false"} (no Edit button),
		 * 			{@link Refusal#INVISIBLE} if it is invisible, {@link Refusal#DISABLED} if it, or its edit, is disabled;
		 * 			{@code null} if Edit is offered
		 */
		public @Nullable Refusal refuseEdit() {
			return refuseLookupButton(lookup.editAllowed());
		}

		/**
		 * Decides whether the user can make a new record for the lookup with its New button, as SmartClient's lookup
		 * offers it: the lookup is not disabled, {@code editable} is not false and its add is not disabled. The caller
		 * still checks the user's right to create the referenced document.
		 *
		 * @return {@link Refusal#NOT_ON_VIEW} if the widget is not a lookup or has {@code editable="false"} (no New button),
		 * 			{@link Refusal#INVISIBLE} if it is invisible, {@link Refusal#DISABLED} if it, or its add, is disabled;
		 * 			{@code null} if New is offered
		 */
		public @Nullable Refusal refuseAdd() {
			return refuseLookupButton(lookup.addAllowed());
		}

		/**
		 * Decides whether a lookup's Edit or New button is offered.
		 *
		 * @param allowed whether the button's own disable condition is false
		 * @return why the button is refused, or {@code null} if it is offered
		 */
		private @Nullable Refusal refuseLookupButton(boolean allowed) {
			if ((! (widget instanceof LookupDescription)) || (! lookup.editable())) {
				return Refusal.NOT_ON_VIEW;
			}
			if (! visible) {
				return Refusal.INVISIBLE;
			}
			if ((! enabled) || (! allowed)) {
				return Refusal.DISABLED;
			}
			return null;
		}

		/**
		 * Returns the event actions the browser runs when the user enters the widget, before the value changes: its focus
		 * handler's actions. A widget that cannot take the focus, such as a lookup, has none.
		 *
		 * <p>Complexity: O(h) time and space, where h is the number of the focus handler's event actions.
		 *
		 * @return a new mutable list, empty when there are none; never {@code null}
		 */
		public @Nonnull List<EventAction> getFocusActions() {
			List<EventAction> result = new ArrayList<>();
			if (widget instanceof Focusable focusable) {
				result.addAll(focusable.getFocusActions());
			}
			return result;
		}

		/**
		 * Returns the event actions the browser runs once the value has changed and the user leaves the widget, in the
		 * order it runs them: the widget's change handler's actions, then its blur handler's actions; for a lookup,
		 * which has none of these, its picked handler's actions, or its cleared handler's actions when the value is
		 * cleared. The focus handler's actions, which run before the value changes, are {@link #getFocusActions()}.
		 *
		 * <p>Complexity: O(h) time and space, where h is the number of event actions of those handlers.
		 *
		 * @param clearing {@code true} when the value is being cleared (set to {@code null})
		 * @return a new mutable list, empty when there are none; never {@code null}
		 */
		public @Nonnull List<EventAction> getSetActions(boolean clearing) {
			List<EventAction> result = new ArrayList<>();
			if (widget instanceof LookupDescription lookupWidget) {
				result.addAll(clearing ? lookupWidget.getClearedActions() : lookupWidget.getPickedActions());
			}
			else {
				if (widget instanceof Changeable changeable) {
					result.addAll(changeable.getChangedActions());
				}
				if (widget instanceof Focusable focusable) {
					result.addAll(focusable.getBlurActions());
				}
			}
			return result;
		}

		/**
		 * Returns the event actions a lookup's edited handler holds, which run when the user leaves the record they
		 * zoomed into with Edit.
		 *
		 * @return a new mutable list, empty when there are none or the widget is not a lookup; never {@code null}
		 */
		public @Nonnull List<EventAction> getEditedActions() {
			List<EventAction> result = new ArrayList<>();
			if (widget instanceof LookupDescription lookupWidget) {
				result.addAll(lookupWidget.getEditedActions());
			}
			return result;
		}

		/**
		 * Returns the event actions a lookup's added handler holds, which run when the user leaves the record they made
		 * with New.
		 *
		 * @return a new mutable list, empty when there are none or the widget is not a lookup; never {@code null}
		 */
		public @Nonnull List<EventAction> getAddedActions() {
			List<EventAction> result = new ArrayList<>();
			if (widget instanceof LookupDescription lookupWidget) {
				result.addAll(lookupWidget.getAddedActions());
			}
			return result;
		}

		/**
		 * Ranks what a user can do with the widget, so the most capable of several widgets with one binding is kept.
		 *
		 * @return 2 if visible and enabled, 1 if only visible, 0 otherwise
		 */
		private int rank() {
			if (! visible) {
				return 0;
			}
			return enabled ? 2 : 1;
		}
	}

	/**
	 * A data grid, data repeater, list grid, list repeater or tree grid on the view, with what it offers for the bean.
	 *
	 * <p>Every condition is evaluated against the bean the view was walked for, never a row: SmartClient sends the
	 * grid's conditions with the form's values and evaluates them there ({@code ViewJSONManipulator.visitDataGrid} and
	 * {@code visitListGrid} add them to the form's conditions; {@code datagrid.js} reads {@code canAdd}, {@code canEdit},
	 * {@code canZoom} and {@code canRemove} from them), and PrimeFaces binds them to the view's current bean
	 * ({@code TabularComponentBuilder.createDataGridAddButton} and its zoom and remove siblings,
	 * {@code AbstractFacesBuilder.createValueExpressionFromCondition}).
	 *
	 * <p>An operation is offered when the grid is visible and enabled, the grid shows it, and its disable condition is
	 * false:
	 * <ul>
	 * <li>a data grid shows add, zoom and remove unless it is {@code editable="false"} (both renderers then show no
	 * toolbar: {@code datagrid.js} {@code config.editable}, {@code TabularComponentBuilder.addDataGridActionColumn}) or
	 * the operation's {@code show...} is false; it shows edit, which is editing its cells, only when it is
	 * {@code inline}, editable and {@code showEdit} is not false, as SmartClient starts editing an existing row only from
	 * the Edit button or a double click, both gated by {@code showEdit} ({@code datagrid.js} {@code rowDoubleClick},
	 * {@code editEvent: "none"}); PrimeFaces, which renders an inline grid's inputs in place whatever {@code showEdit}
	 * says, is the laxer of the two. SmartClient still lets a check box cell be ticked with {@code showEdit} false,
	 * so a check box cell follows the grid as if {@code showEdit} were true (see {@link ViewGuard#getCell(String)});</li>
	 * <li>a list or tree grid shows each operation unless its {@code show...} is false;</li>
	 * <li>select is offered by every grid that is visible and enabled, except a repeater;</li>
	 * <li>a data or list repeater is read-only: it offers nothing, and its cells cannot be set.</li>
	 * </ul>
	 * A data grid's add handlers are recorded as the metadata gives them, but neither renderer runs them.
	 *
	 * <p>Immutable once the walk ends; the widget metadata is shared with the view and must not be changed.
	 */
	public static final class Grid {
		/**
		 * The kind of a grid, with the name the observation gives it.
		 */
		public enum Kind {
			/** A {@code <dataGrid>}: the rows of a collection of the bean. */
			DATA_GRID("dataGrid"),
			/** A {@code <dataRepeater>}: the rows of a collection of the bean, read-only. */
			DATA_REPEATER("dataRepeater"),
			/** A {@code <listGrid>}: the rows of a query or model. */
			LIST_GRID("listGrid"),
			/** A {@code <listRepeater>}: the rows of a query or model, read-only. */
			LIST_REPEATER("listRepeater"),
			/** A {@code <treeGrid>}: the rows of a hierarchical query or model. */
			TREE_GRID("treeGrid");

			/** The kind's name in the observation. */
			private final @Nonnull String code;

			/**
			 * Creates a kind with its name.
			 *
			 * @param code the kind's name in the observation; must not be {@code null}
			 */
			Kind(@Nonnull String code) {
				this.code = code;
			}

			/**
			 * Returns the kind's name in the observation, such as {@code dataGrid}.
			 *
			 * @return the name; never {@code null}
			 */
			public @Nonnull String getCode() {
				return code;
			}
		}

		/**
		 * An operation a person can do with a grid.
		 */
		public enum Operation {
			/** Add a row: a new element of a data grid's collection, or a new record from a list grid. */
			ADD,
			/** Zoom into a row. */
			ZOOM,
			/** Edit a row's cells in place: a data grid's inline editing. */
			EDIT,
			/** Remove a row. */
			REMOVE,
			/** Select a row, which sets the selected id binding and runs the selected handlers. */
			SELECT
		}

		/** The grid's kind. */
		private final @Nonnull Kind kind;
		/** The grid's metadata: an {@link AbstractDataWidget} or an {@link AbstractListWidget}. */
		private final @Nonnull MetaData widget;
		/** The grid's name, unique in the view (see {@link #getName()}). */
		private final @Nonnull String name;
		/** The localised title, or {@code null} when the view gives none. */
		private final @Nullable String title;
		/** Whether the grid and all its containers are visible. */
		private final boolean visible;
		/** Whether the grid and all its containers are enabled. */
		private final boolean enabled;
		/** Why each operation is refused; an operation absent from the map is offered. */
		private final @Nonnull Map<Operation, Refusal> refusals;
		/**
		 * Why a check box cell cannot be ticked: the edit refusal as if {@code showEdit} were not false, which
		 * SmartClient does not ask of a check box cell; the edit refusal itself for a grid other than a data grid.
		 */
		private @Nullable Refusal checkBoxEditRefusal;
		/** The columns of a data grid or repeater, in view order; empty for a list widget. */
		private final @Nonnull List<Column> columns = new ArrayList<>();

		/**
		 * Creates a grid's state.
		 *
		 * @param kind the grid's kind; must not be {@code null}
		 * @param widget the grid's metadata; must not be {@code null}
		 * @param name the grid's name, unique in the view; must not be {@code null}
		 * @param title the localised title, or {@code null}
		 * @param visible whether the grid and all its containers are visible
		 * @param enabled whether the grid and all its containers are enabled
		 * @param refusals why each refused operation is refused; must not be {@code null}
		 */
		private Grid(@Nonnull Kind kind,
						@Nonnull MetaData widget,
						@Nonnull String name,
						@Nullable String title,
						boolean visible,
						boolean enabled,
						@Nonnull Map<Operation, Refusal> refusals) {
			this.kind = kind;
			this.widget = widget;
			this.name = name;
			this.title = title;
			this.visible = visible;
			this.enabled = enabled;
			this.refusals = refusals;
			checkBoxEditRefusal = refusals.get(Operation.EDIT);
		}

		/**
		 * Returns the grid's kind.
		 *
		 * @return the kind; never {@code null}
		 */
		public @Nonnull Kind getKind() {
			return kind;
		}

		/**
		 * Returns the grid's metadata, shared with the view: a {@link DataGrid}, {@link DataRepeater}, {@link ListGrid},
		 * {@link TreeGrid} or {@link ListRepeater}, from which a caller reads a list grid's parameters and filter
		 * parameters.
		 *
		 * @return the metadata; never {@code null}
		 */
		public @Nonnull MetaData getWidget() {
			return widget;
		}

		/**
		 * Returns the grid's name, which is unique in the view: a data grid's or repeater's binding, or a list widget's
		 * query name, or else its model name (list widgets have no widget id); a name taken by an earlier grid of the
		 * view gets {@code #2}, {@code #3} and so on.
		 *
		 * @return the name; never {@code null}
		 */
		public @Nonnull String getName() {
			return name;
		}

		/**
		 * Returns the collection binding of a data grid or repeater.
		 *
		 * @return the binding, relative to the bean, or {@code null} for a list widget
		 */
		public @Nullable String getBinding() {
			return (widget instanceof AbstractDataWidget dataWidget) ? dataWidget.getBinding() : null;
		}

		/**
		 * Returns the query name of a list widget.
		 *
		 * @return the query (or document) name, or {@code null} for a data widget or a list widget over a model
		 */
		public @Nullable String getQueryName() {
			return (widget instanceof AbstractListWidget listWidget) ? listWidget.getQueryName() : null;
		}

		/**
		 * Returns the model name of a list widget.
		 *
		 * @return the model name, or {@code null} for a data widget or a list widget over a query
		 */
		public @Nullable String getModelName() {
			return (widget instanceof AbstractListWidget listWidget) ? listWidget.getModelName() : null;
		}

		/**
		 * Returns the grid's localised title.
		 *
		 * @return the title, or {@code null} when the view gives none
		 */
		public @Nullable String getTitle() {
			return title;
		}

		/**
		 * Indicates whether the grid and all its containers are visible for the bean.
		 *
		 * @return {@code true} if the user can see the grid
		 */
		public boolean isVisible() {
			return visible;
		}

		/**
		 * Indicates whether the grid and all its containers are enabled for the bean.
		 *
		 * @return {@code true} if the grid is enabled
		 */
		public boolean isEnabled() {
			return enabled;
		}

		/**
		 * Indicates whether a data grid edits its rows in place rather than by zooming into them.
		 *
		 * @return {@code true} for a data grid with {@code inline="true"}
		 */
		public boolean isInline() {
			return (widget instanceof DataGrid grid) && Boolean.TRUE.equals(grid.getInline());
		}

		/**
		 * Indicates whether a list or tree grid opens its rows in the same conversation.
		 *
		 * @return {@code true} for a list or tree grid with {@code continueConversation="true"}
		 */
		public boolean isContinueConversation() {
			return (widget instanceof ListGrid grid) && grid.getContinueConversation();
		}

		/**
		 * Returns the binding that selecting a row sets to the row's bizId.
		 *
		 * @return the binding, relative to the bean, or {@code null} when the grid has none
		 */
		public @Nullable String getSelectedIdBinding() {
			return (widget instanceof Selectable grid) ? grid.getSelectedIdBinding() : null;
		}

		/**
		 * Decides whether the grid offers an operation, by the rules of this class.
		 *
		 * @param operation the operation; must not be {@code null}
		 * @return {@link Refusal#INVISIBLE} if the grid is invisible, {@link Refusal#DISABLED} if it is disabled or the
		 * 			operation's disable condition is true, {@link Refusal#NOT_ON_VIEW} if the grid does not show the
		 * 			operation; {@code null} if the operation is offered
		 */
		public @Nullable Refusal refuse(@Nonnull Operation operation) {
			return refusals.get(operation);
		}

		/**
		 * Returns the columns of a data grid or repeater, in view order. A list widget's columns come from its query or
		 * model, not the view, so it has none here.
		 *
		 * @return the columns, unmodifiable; never {@code null}
		 */
		public @Nonnull List<Column> getColumns() {
			return Collections.unmodifiableList(columns);
		}

		/**
		 * Returns the first bound column with a binding.
		 *
		 * @param columnBinding the column's binding, relative to the row; must not be {@code null}
		 * @return the column, or {@code null} when no bound column has the binding
		 */
		public @Nullable Column getColumn(@Nonnull String columnBinding) {
			for (Column column : columns) {
				if (columnBinding.equals(column.getBinding())) {
					return column;
				}
			}
			return null;
		}

		/**
		 * Returns the event actions the grid's added handler holds. Neither renderer runs a data grid's added handler.
		 *
		 * @return the actions, shared with the view; empty for a grid other than a data grid; never {@code null}
		 */
		public @Nonnull List<EventAction> getAddedActions() {
			return (widget instanceof DataGrid grid) ? grid.getAddedActions() : Collections.emptyList();
		}

		/**
		 * Returns the event actions the grid's edited handler holds, which run when a row has been edited (zoomed out of,
		 * or a cell changed in place).
		 *
		 * @return the actions, shared with the view; empty for a repeater; never {@code null}
		 */
		public @Nonnull List<EventAction> getEditedActions() {
			return (widget instanceof Editable grid) ? grid.getEditedActions() : Collections.emptyList();
		}

		/**
		 * Returns the event actions the grid's removed handler holds, which run when a row has been removed.
		 *
		 * @return the actions, shared with the view; empty for a repeater; never {@code null}
		 */
		public @Nonnull List<EventAction> getRemovedActions() {
			return (widget instanceof Removable grid) ? grid.getRemovedActions() : Collections.emptyList();
		}

		/**
		 * Returns the event actions the grid's selected handler holds, which run when a row is selected.
		 *
		 * @return the actions, shared with the view; empty for a repeater; never {@code null}
		 */
		public @Nonnull List<EventAction> getSelectedActions() {
			return (widget instanceof Selectable grid) ? grid.getSelectedActions() : Collections.emptyList();
		}
	}

	/**
	 * A column of a data grid or repeater: a bound column, whose cells are guarded as fields, or a container column of
	 * buttons and links.
	 *
	 * <p>Immutable once the walk ends (the walk sets a bound column's field when it reaches the column's widget); the
	 * metadata is shared with the view and must not be changed.
	 */
	public static final class Column {
		/** The column's binding, relative to the row, or {@code null} for a container column or a whole-row column. */
		private final @Nullable String binding;
		/** The column's localised title, or {@code null} when the view gives none. */
		private final @Nullable String title;
		/** Whether the column is not {@code editable="false"}; {@code false} for a container column. */
		private final boolean editable;
		/** The rule for the column's cells, or {@code null} when the column has none. */
		private @Nullable Field field;

		/**
		 * Creates a column.
		 *
		 * @param binding the column's binding, relative to the row, or {@code null}
		 * @param title the column's localised title, or {@code null}
		 * @param editable whether a bound column is not {@code editable="false"}
		 */
		private Column(@Nullable String binding, @Nullable String title, boolean editable) {
			this.binding = binding;
			this.title = title;
			this.editable = editable;
		}

		/**
		 * Returns the column's binding.
		 *
		 * @return the binding, relative to the row, or {@code null} for a container column, or a bound column that shows
		 * 			the row itself
		 */
		public @Nullable String getBinding() {
			return binding;
		}

		/**
		 * Returns the column's localised title.
		 *
		 * @return the title, or {@code null} when the view gives none and the renderers show the bound attribute's
		 * 			display name
		 */
		public @Nullable String getTitle() {
			return title;
		}

		/**
		 * Indicates whether the column itself lets its cells be edited: a bound column that is not
		 * {@code editable="false"}. Whether a cell can be set for the bean is its {@link #getField() field}'s.
		 *
		 * @return {@code true} for a bound column that is not {@code editable="false"}
		 */
		public boolean isEditable() {
			return editable;
		}

		/**
		 * Returns the rule for the column's cells (see {@link ViewGuard#getCell(String)}).
		 *
		 * @return the cell field, or {@code null} for a container column, a column with no binding, or a column whose
		 * 			input widget the guard does not record
		 */
		public @Nullable Field getField() {
			return field;
		}
	}

	/**
	 * One cell of a data grid or repeater, addressed by an element binding (see {@link ViewGuard#getCell(String)}).
	 *
	 * @param grid the grid; never {@code null}
	 * @param column the cell's column; never {@code null}
	 * @param field the rule for the cell: the column's field, whose binding is the column's; never {@code null}
	 * @param rowId the row's id as the binding gives it, with none of {@code .()[]}; the caller must find the
	 * 			collection's row whose bizId equals it; never {@code null}
	 */
	public record Cell(@Nonnull Grid grid, @Nonnull Column column, @Nonnull Field field, @Nonnull String rowId) {
		// a record of the cell's parts
	}

	/**
	 * A {@code zoomIn} widget: a button that opens the record of an association, with its state for the bean.
	 *
	 * <p>Immutable; the widget metadata is shared with the view and must not be changed.
	 */
	public static final class Zoomable {
		/** The association's binding, as the view declares it. */
		private final @Nonnull String binding;
		/** The widget metadata. */
		private final @Nonnull ZoomIn widget;
		/** Whether the widget and all its containers are visible. */
		private final boolean visible;
		/** Whether the widget and all its containers are enabled. */
		private final boolean enabled;
		/** Whether the association had no value when the view was walked. */
		private final boolean empty;

		/**
		 * Creates the state of a zoom-in widget.
		 *
		 * @param binding the association's binding; must not be {@code null}
		 * @param widget the widget metadata; must not be {@code null}
		 * @param visible whether the widget and all its containers are visible
		 * @param enabled whether the widget and all its containers are enabled
		 * @param empty whether the association has no value
		 */
		private Zoomable(@Nonnull String binding, @Nonnull ZoomIn widget, boolean visible, boolean enabled, boolean empty) {
			this.binding = binding;
			this.widget = widget;
			this.visible = visible;
			this.enabled = enabled;
			this.empty = empty;
		}

		/**
		 * Returns the association's binding, as the view declares it.
		 *
		 * @return the binding, relative to the bean; never {@code null}
		 */
		public @Nonnull String getBinding() {
			return binding;
		}

		/**
		 * Returns the widget metadata, shared with the view.
		 *
		 * @return the widget; never {@code null}
		 */
		public @Nonnull ZoomIn getWidget() {
			return widget;
		}

		/**
		 * Indicates whether the widget and all its containers are visible for the bean.
		 *
		 * @return {@code true} if the user can see the widget
		 */
		public boolean isVisible() {
			return visible;
		}

		/**
		 * Indicates whether the widget and all its containers are enabled for the bean.
		 *
		 * @return {@code true} if the user can press the widget when it is visible
		 */
		public boolean isEnabled() {
			return enabled;
		}

		/**
		 * Indicates whether the association had no value when the view was walked, which SmartClient refuses to zoom
		 * into ({@code editView.js}, "cannot zoom empty reference").
		 *
		 * @return {@code true} if there is no record to zoom into
		 */
		public boolean isEmpty() {
			return empty;
		}

		/**
		 * Decides whether the user can zoom into the association's record with the widget.
		 *
		 * @return {@link Refusal#INVISIBLE} if the widget is invisible, {@link Refusal#DISABLED} if it is disabled or the
		 * 			association has no value; {@code null} if the zoom is offered
		 */
		public @Nullable Refusal refuseZoomIn() {
			if (! visible) {
				return Refusal.INVISIBLE;
			}
			if ((! enabled) || empty) {
				return Refusal.DISABLED;
			}
			return null;
		}

		/**
		 * Ranks what a user can do with the widget, so the most capable of several widgets with one binding is kept.
		 *
		 * @return 2 if visible and enabled, 1 if only visible, 0 otherwise
		 */
		private int rank() {
			if (! visible) {
				return 0;
			}
			return enabled ? 2 : 1;
		}
	}

	/**
	 * A widget the view shows for reading only: a blurb, a label (with its own text or a binding's value, not one that
	 * labels a field), a link or a progress bar, with its visibility as for the bean. Its text is not evaluated here:
	 * the caller evaluates it, and decides what of it may be shown.
	 *
	 * <p>Threading: immutable; the widget metadata is shared with the view.
	 */
	public static final class Display {
		/** What kind of display widget it is. */
		public enum Kind {
			/** A {@code blurb}: markup, with expressions. */
			BLURB("blurb"),
			/** A {@code label}: its own text, with expressions, or a binding's value. */
			LABEL("label"),
			/** A {@code link}: its text, with expressions. */
			LINK("link"),
			/** A {@code progressBar}: a binding's value. */
			PROGRESS_BAR("progressBar");

			/** The kind's name, as the view's XML names the widget. */
			private final @Nonnull String name;

			/**
			 * Creates a kind.
			 *
			 * @param name the kind's name, as the view's XML names the widget; must not be {@code null}
			 */
			Kind(@Nonnull String name) {
				this.name = name;
			}

			/**
			 * Returns the kind's name, as the view's XML names the widget.
			 *
			 * @return the name; never {@code null}
			 */
			public @Nonnull String getName() {
				return name;
			}
		}

		/** What kind of display widget it is. */
		private final @Nonnull Kind kind;
		/** The widget metadata. */
		private final @Nonnull MetaData widget;
		/** The bound label's or progress bar's binding, else {@code null}. */
		private final @Nullable String binding;
		/** Whether the widget and all its containers are visible. */
		private final boolean visible;
		/** The localised titles of the groups the widget is in, outermost first. */
		private final @Nonnull List<String> group;

		/**
		 * Creates the state of one display widget.
		 *
		 * @param kind what kind of display widget it is; must not be {@code null}
		 * @param widget the widget metadata; must not be {@code null}
		 * @param binding the bound label's or progress bar's binding, else {@code null}
		 * @param visible whether the widget and all its containers are visible
		 * @param group the groups the widget is in, outermost first; unmodifiable, never {@code null}
		 */
		private Display(@Nonnull Kind kind, @Nonnull MetaData widget, @Nullable String binding, boolean visible, @Nonnull List<String> group) {
			this.kind = kind;
			this.widget = widget;
			this.binding = binding;
			this.visible = visible;
			this.group = group;
		}

		/**
		 * Returns what kind of display widget it is.
		 *
		 * @return the kind; never {@code null}
		 */
		public @Nonnull Kind getKind() {
			return kind;
		}

		/**
		 * Returns the widget metadata, shared with the view: a {@link Blurb}, {@link Label}, {@link Link} or
		 * {@link ProgressBar}.
		 *
		 * @return the widget; never {@code null}
		 */
		public @Nonnull MetaData getWidget() {
			return widget;
		}

		/**
		 * Returns the binding whose value a bound label or a progress bar shows.
		 *
		 * @return the binding, or {@code null} for a blurb, a link or a label with its own text
		 */
		public @Nullable String getBinding() {
			return binding;
		}

		/**
		 * Indicates whether the widget and all its containers are visible for the bean.
		 *
		 * @return {@code true} if the user can see it
		 */
		public boolean isVisible() {
			return visible;
		}

		/**
		 * Returns the localised titles of the groups the widget is in, as for a field ({@link Field#getGroup()}).
		 *
		 * @return the titles, unmodifiable, empty when there are none; never {@code null}
		 */
		public @Nonnull List<String> getGroup() {
			return group;
		}
	}

	/**
	 * A tab of the view, with its state for the bean, as SmartClient shows it: hidden when it, its tab pane, or an
	 * enclosing tab, tab pane or container is invisible (an invisible tab is removed from its tab bar, and an invisible
	 * container hides all it holds; {@code editView.js} {@code _processWidgets}, {@code BizTabPane.hideMember}); disabled
	 * when it, its tab pane or an enclosing tab or tab pane is disabled (a disabled tab pane disables its tab bar, a
	 * disabled tab its pane, and a SmartClient widget is disabled when any parent is: {@code TabSet.setTabDisabled} with
	 * {@code disablePaneWithTab}, {@code Canvas.isDisabled}). PrimeFaces hides a tab the same way, as an invisible
	 * component is not rendered, but disables only a tab whose own condition is true
	 * ({@code TabularComponentBuilder.tab}; its tab view has no disabled condition).
	 *
	 * <p>The client-only event actions never change a tab: they target a binding, which SmartClient looks up as a form
	 * item ({@code editView.js} {@code setDisabled}, {@code toggleVisibility}), and a tab has none.
	 *
	 * <p>Threading: immutable; the tab metadata is shared with the view.
	 */
	public static final class TabState {
		/** The tab metadata. */
		private final @Nonnull Tab tab;
		/** The localised title, as the renderers show it. */
		private final @Nonnull String title;
		/** The localised titles of the groups the tab is in, outermost first. */
		private final @Nonnull List<String> group;
		/** Whether the tab, its tab pane and all their containers are visible. */
		private final boolean visible;
		/** Whether the tab, its tab pane and all their enclosing tabs and tab panes are enabled. */
		private final boolean enabled;

		/**
		 * Creates the state of one tab.
		 *
		 * @param tab the tab metadata; must not be {@code null}
		 * @param title the localised title; must not be {@code null}
		 * @param group the groups the tab is in, outermost first; unmodifiable, never {@code null}
		 * @param visible whether the tab and all its containers are visible
		 * @param enabled whether the tab and all its containers are enabled
		 */
		private TabState(@Nonnull Tab tab, @Nonnull String title, @Nonnull List<String> group, boolean visible, boolean enabled) {
			this.tab = tab;
			this.title = title;
			this.group = group;
			this.visible = visible;
			this.enabled = enabled;
		}

		/**
		 * Returns the tab metadata, shared with the view.
		 *
		 * @return the tab; never {@code null}
		 */
		public @Nonnull Tab getTab() {
			return tab;
		}

		/**
		 * Returns the tab's localised title, as the renderers show it, unevaluated: its own title when it has no
		 * localisation.
		 *
		 * @return the title; never {@code null}
		 */
		public @Nonnull String getTitle() {
			return title;
		}

		/**
		 * Returns the localised titles of the groups the tab is in, as for a field ({@link Field#getGroup()}): the
		 * enclosing tabs, and the enclosing forms and boxes shown with a border title, outermost first.
		 *
		 * @return the titles, unmodifiable, empty for a tab of an outermost tab pane outside any titled box; never
		 * 			{@code null}
		 */
		public @Nonnull List<String> getGroup() {
			return group;
		}

		/**
		 * Indicates whether the tab, its tab pane and all their containers are visible for the bean.
		 *
		 * @return {@code true} if the user can see the tab
		 */
		public boolean isVisible() {
			return visible;
		}

		/**
		 * Indicates whether the tab, its tab pane and all their enclosing tabs and tab panes are enabled for the bean,
		 * as SmartClient decides it.
		 *
		 * @return {@code true} if SmartClient lets the user select the tab when it is visible
		 */
		public boolean isEnabled() {
			return enabled;
		}
	}

	/**
	 * What SmartClient's client-only event actions changed on one view since its last server answer, and the conditions
	 * those actions read, as of that answer: the emulation's record for one view (a conversation's record, or one zoomed
	 * frame).
	 *
	 * <p>SmartClient applies {@code setDisabled} and {@code setInvisible} with the condition's value from the last
	 * answer's values (it never evaluates a condition itself), flips a widget's current state for
	 * {@code toggleDisabled} and {@code toggleVisibility}, does nothing for a binding with no form item, and resets
	 * every widget from the server's conditions at each answer ({@code editView.js} {@code setDisabled},
	 * {@code toggleDisabled}, {@code scatter}). The caller calls {@link #answered(Map)} at each operation that gives the
	 * browser a server answer, with the guard's {@link ViewGuard#getClientConditions()} for the bean as it is then, and
	 * {@link #apply(EventAction, ViewGuard)} for each client-only action that runs.
	 *
	 * <p>Threading: not thread-safe; it belongs to one conversation, which one request works on at a time.
	 */
	public static final class ClientOverrides implements Serializable {
		/** The serialisation version of this class. */
		@Serial
		private static final long serialVersionUID = 4196153360466185817L;

		/** The forced disabled state of each binding an action changed, in the order first changed. */
		private final @Nonnull LinkedHashMap<String, Boolean> disabled = new LinkedHashMap<>();
		/** The forced invisible state of each binding an action changed, in the order first changed. */
		private final @Nonnull LinkedHashMap<String, Boolean> invisible = new LinkedHashMap<>();
		/** The conditions the view's client-only actions read, by condition, as of the last answer. */
		private final @Nonnull HashMap<String, Boolean> conditions = new HashMap<>();

		/**
		 * Indicates whether no client-only action changed anything since the last answer.
		 *
		 * @return {@code true} if no binding is forced disabled, enabled, hidden or shown
		 */
		public boolean isEmpty() {
			return disabled.isEmpty() && invisible.isEmpty();
		}

		/**
		 * Returns the bindings an action changed since the last answer, in the order first changed.
		 *
		 * @return a new set; never {@code null}
		 */
		public @Nonnull Set<String> getBindings() {
			Set<String> result = new LinkedHashSet<>(disabled.keySet());
			result.addAll(invisible.keySet());
			return result;
		}

		/**
		 * Returns the disabled state an action forced on a binding.
		 *
		 * @param binding the binding as the view declares it; must not be {@code null}
		 * @return {@code true} if forced disabled, {@code false} if forced enabled, {@code null} if not changed
		 */
		public @Nullable Boolean getDisabled(@Nonnull String binding) {
			return disabled.get(binding);
		}

		/**
		 * Returns the invisible state an action forced on a binding.
		 *
		 * @param binding the binding as the view declares it; must not be {@code null}
		 * @return {@code true} if forced hidden, {@code false} if forced shown, {@code null} if not changed
		 */
		public @Nullable Boolean getInvisible(@Nonnull String binding) {
			return invisible.get(binding);
		}

		/**
		 * Records a server answer: forgets every forced state, as SmartClient's {@code scatter} resets every widget from
		 * the server's conditions, and keeps the conditions the view's client-only actions read as the answer has them.
		 *
		 * @param snapshot the conditions' values for the bean as answered ({@link ViewGuard#getClientConditions()});
		 * 			must not be {@code null}
		 */
		public void answered(@Nonnull Map<String, Boolean> snapshot) {
			disabled.clear();
			invisible.clear();
			conditions.clear();
			conditions.putAll(snapshot);
		}

		/**
		 * Applies a client-only event action as SmartClient does, if its target has a field on the view: a
		 * {@code setDisabled} or {@code setInvisible} forces the target to its condition's value as of the last answer;
		 * a toggle forces it to the opposite of its current state, the state forced since the last answer, else the
		 * widget's own condition as of that answer (not its containers': SmartClient flips the item itself).
		 *
		 * @param action a {@code setDisabled}, {@code setInvisible}, {@code toggleDisabled} or {@code toggleVisibility}
		 * 			event action; must not be {@code null}
		 * @param guard the guard of the view the action's handler is on, for the target's field; must not be
		 * 			{@code null}
		 * @throws IllegalArgumentException for any other event action
		 * @throws IllegalStateException if a condition the action reads was not snapshotted at the last answer
		 */
		public void apply(@Nonnull EventAction action, @Nonnull ViewGuard guard) {
			if (action instanceof SetDisabledEventAction setDisabled) {
				String binding = Objects.requireNonNull(setDisabled.getBinding(), BINDING);
				if (guard.getField(binding) != null) {
					disabled.put(binding, Boolean.valueOf(condition(setDisabled.getDisabledCondition())));
				}
			}
			else if (action instanceof SetInvisibleEventAction setInvisible) {
				String binding = Objects.requireNonNull(setInvisible.getBinding(), BINDING);
				if (guard.getField(binding) != null) {
					invisible.put(binding, Boolean.valueOf(condition(setInvisible.getInvisibleCondition())));
				}
			}
			else if (action instanceof ToggleDisabledEventAction toggleDisabled) {
				String binding = Objects.requireNonNull(toggleDisabled.getBinding(), BINDING);
				Field field = guard.getField(binding);
				if (field != null) {
					toggle(disabled, binding, field.getWidget().getDisabledCondition());
				}
			}
			else if (action instanceof ToggleVisibilityEventAction toggleVisibility) {
				String binding = Objects.requireNonNull(toggleVisibility.getBinding(), BINDING);
				Field field = guard.getField(binding);
				if (field != null) {
					toggle(invisible, binding, field.getWidget().getInvisibleCondition());
				}
			}
			else {
				throw new IllegalArgumentException(action.getClass().getSimpleName() + " is not a client-only event action");
			}
		}

		/**
		 * Flips a target's state: the opposite of the state forced since the last answer, else of the widget's own
		 * condition as of that answer.
		 *
		 * @param states the forced states, disabled or invisible, by binding, which this changes; must not be
		 * 			{@code null}
		 * @param binding the target's binding; must not be {@code null}
		 * @param condition the widget's own condition for the state, or {@code null} for none
		 * @throws IllegalStateException if the condition is read and was not snapshotted at the last answer
		 */
		private void toggle(@Nonnull Map<String, Boolean> states, @Nonnull String binding, @Nullable String condition) {
			states.compute(binding, (key, forced) -> Boolean.valueOf(! ((forced == null) ? condition(condition) : forced.booleanValue())));
		}

		/**
		 * Returns a condition's value as of the last answer, as SmartClient reads it from the answer's values: none is
		 * false, and {@code true} and {@code false} are themselves.
		 *
		 * @param condition the condition, or {@code null} for none
		 * @return its value
		 * @throws IllegalStateException if it was not snapshotted at the last answer
		 */
		private boolean condition(@Nullable String condition) {
			if ((condition == null) || String.valueOf(false).equals(condition)) {
				return false;
			}
			if (String.valueOf(true).equals(condition)) {
				return true;
			}
			Boolean result = conditions.get(condition);
			if (result == null) {
				throw new IllegalStateException("Condition " + condition + " was not taken at the last server answer");
			}
			return result.booleanValue();
		}
	}

	/** The message of a client-only event action with no binding, which view validation refuses. */
	private static final String BINDING = "A client-only event action's binding";

	/** The bean the view's conditions are evaluated against. */
	private final @Nonnull Bean bean;

	/** The client-only event actions' record for the view, or {@code null} for none. */
	private final @Nullable ClientOverrides overrides;

	/** The conditions the view's client-only event actions read, by condition, evaluated against the bean. */
	private final @Nonnull Map<String, Boolean> clientConditions = new HashMap<>();

	/** The bindings the view's toggles target, whose widgets' own conditions the walk evaluates once it ends. */
	private final @Nonnull Set<String> toggleTargets = new LinkedHashSet<>();

	/** The fields found, by binding, in the order the view first shows each binding. */
	private final @Nonnull Map<String, Field> fields = new LinkedHashMap<>();

	/** The grids found, by name, in view order. */
	private final @Nonnull Map<String, Grid> grids = new LinkedHashMap<>();

	/** How many grids have taken each base name, for naming the next one. */
	private final @Nonnull Map<String, Integer> gridNameCounts = new HashMap<>();

	/** The display widgets found outside data widgets, in view order. */
	private final @Nonnull List<Display> displays = new ArrayList<>();

	/** The zoom-in widgets found, by binding, in the order the view first shows each binding. */
	private final @Nonnull Map<String, Zoomable> zoomables = new LinkedHashMap<>();

	/** The tabs found, in view order (an outer tab before the tabs inside it). */
	private final @Nonnull List<TabState> tabs = new ArrayList<>();

	/** The data grid or repeater being walked, or {@code null} outside one; they do not nest. */
	private @Nullable Grid currentDataGrid;

	/** The column of {@link #currentDataGrid} being walked, or {@code null} outside a column. */
	private @Nullable Column currentColumn;

	/** The form item being walked, or {@code null} outside a form item. */
	private @Nullable FormItem currentItem;

	/**
	 * The enclosing groups' titles, outermost first: one entry for each enclosing tab, form and box being walked,
	 * {@code null} for one the renderers show without a title.
	 */
	private final @Nonnull List<String> titles = new ArrayList<>();

	/**
	 * Creates a visitor for one walk of a view.
	 *
	 * @param customer the user's customer, which resolves the view; must not be {@code null}
	 * @param document the document owning the view; must not be {@code null}
	 * @param view the view as rendered for the bean; must not be {@code null}
	 * @param uxui the UX/UI that resolves component fragments; must not be {@code null}
	 * @param bean the bean the view's conditions are evaluated against; must not be {@code null}
	 * @param overrides the client-only event actions' record for the view, or {@code null} for none
	 */
	private ViewGuard(@Nonnull CustomerImpl customer,
						@Nonnull Document document,
						@Nonnull View view,
						@Nonnull String uxui,
						@Nonnull Bean bean,
						@Nullable ClientOverrides overrides) {
		super(customer,
				(ModuleImpl) customer.getModule(document.getOwningModuleName()),
				(DocumentImpl) document,
				(ViewImpl) view,
				uxui);
		this.bean = bean;
		this.overrides = overrides;
	}

	/**
	 * Walks a view for a bean and returns the guard that answers for its bindings, grids and zoom-in widgets.
	 *
	 * <p>Complexity: O(n) time and space, where n is the number of widgets, columns and actions in the view including
	 * its expanded component fragments; each widget's, grid's and container's conditions are evaluated once (a tab's
	 * twice: for its own state and for its contents), and conditions are application-defined and may be costly.
	 *
	 * @param user the user the view is shown to, whose customer resolves it; must not be {@code null}
	 * @param document the document owning the view, which is the bean's document; must not be {@code null}
	 * @param view the view as it is rendered for the bean (the create view for a new bean, else the edit view);
	 * 			must not be {@code null}
	 * @param uxui the UX/UI that resolves component fragments; must not be {@code null}
	 * @param bean the bean the view is shown for: the conversation's bean, or the zoomed-in bean; must not be
	 * 			{@code null}
	 * @return the guard, with the view's state for the bean as it is now; never {@code null}
	 */
	public static @Nonnull ViewGuard guard(@Nonnull User user,
											@Nonnull Document document,
											@Nonnull View view,
											@Nonnull String uxui,
											@Nonnull Bean bean) {
		return guard(user, document, view, uxui, bean, null);
	}

	/**
	 * Walks a view for a bean, as {@link #guard(User, Document, View, String, Bean)} does, with the browser's
	 * client-only event actions since the last server answer taken into account: a field the record forces is visible
	 * or enabled as it says, and as its containers allow.
	 *
	 * @param user the user the view is shown to, whose customer resolves it; must not be {@code null}
	 * @param document the document owning the view, which is the bean's document; must not be {@code null}
	 * @param view the view as it is rendered for the bean; must not be {@code null}
	 * @param uxui the UX/UI that resolves component fragments; must not be {@code null}
	 * @param bean the bean the view is shown for; must not be {@code null}
	 * @param overrides the client-only event actions' record for the view, or {@code null} for the server's conditions
	 * 			only
	 * @return the guard; never {@code null}
	 */
	public static @Nonnull ViewGuard guard(@Nonnull User user,
											@Nonnull Document document,
											@Nonnull View view,
											@Nonnull String uxui,
											@Nonnull Bean bean,
											@Nullable ClientOverrides overrides) {
		ViewGuard result = new ViewGuard((CustomerImpl) user.getCustomer(), document, view, uxui, bean, overrides);
		result.visit();
		for (String binding : result.toggleTargets) {
			Field field = result.fields.get(binding);
			if (field != null) {
				InputWidget widget = field.getWidget();
				result.clientCondition(widget.getDisabledCondition());
				result.clientCondition(widget.getInvisibleCondition());
			}
		}
		return result;
	}

	/**
	 * Returns the conditions the view's client-only event actions read, evaluated against the bean: each
	 * {@code setDisabled} and {@code setInvisible} action's condition, and the own disabled and invisible conditions of
	 * each toggle's target, for {@link ClientOverrides#answered(Map)} to snapshot.
	 *
	 * @return the conditions' values, by condition, unmodifiable; empty for a view with no client-only event action;
	 * 			never {@code null}
	 */
	public @Nonnull Map<String, Boolean> getClientConditions() {
		return Collections.unmodifiableMap(clientConditions);
	}

	/**
	 * Evaluates a condition a client-only event action reads, once, for {@link #getClientConditions()}; none, and the
	 * literals {@code true} and {@code false}, which {@link ClientOverrides} reads as themselves, are not evaluated.
	 *
	 * @param condition the condition, or {@code null} for none
	 */
	private void clientCondition(@Nullable String condition) {
		if ((condition != null) && (! String.valueOf(true).equals(condition)) && (! String.valueOf(false).equals(condition))) {
			clientConditions.computeIfAbsent(condition, c -> Boolean.valueOf(holds(c)));
		}
	}

	/** Collects the condition a {@code setDisabled} action reads. */
	@Override
	public void visitSetDisabledEventAction(@Nonnull SetDisabledEventAction setDisabled, boolean parentVisible, boolean parentEnabled) {
		clientCondition(setDisabled.getDisabledCondition());
	}

	/** Collects the condition a {@code setInvisible} action reads. */
	@Override
	public void visitSetInvisibleEventAction(@Nonnull SetInvisibleEventAction setInvisible, boolean parentVisible, boolean parentEnabled) {
		clientCondition(setInvisible.getInvisibleCondition());
	}

	/** Collects a {@code toggleDisabled} action's target, whose own conditions the walk evaluates once it ends. */
	@Override
	public void visitToggleDisabledEventAction(@Nonnull ToggleDisabledEventAction toggleDisabled, boolean parentVisible, boolean parentEnabled) {
		toggleTargets.add(Objects.requireNonNull(toggleDisabled.getBinding(), BINDING));
	}

	/** Collects a {@code toggleVisibility} action's target, whose own conditions the walk evaluates once it ends. */
	@Override
	public void visitToggleVisibilityEventAction(@Nonnull ToggleVisibilityEventAction toggleVisibility, boolean parentVisible, boolean parentEnabled) {
		toggleTargets.add(Objects.requireNonNull(toggleVisibility.getBinding(), BINDING));
	}

	/**
	 * Returns the field the view shows for a binding.
	 *
	 * @param binding the binding as the view declares it; must not be {@code null}
	 * @return the field, or {@code null} if no input widget outside data widgets has the binding
	 */
	public @Nullable Field getField(@Nonnull String binding) {
		return fields.get(binding);
	}

	/**
	 * Returns the fields the user can see, in the order the view first shows their bindings.
	 *
	 * <p>Complexity: O(f) time and space, where f is the number of bindings found.
	 *
	 * @return a new mutable list; never {@code null}
	 */
	public @Nonnull List<Field> getVisibleFields() {
		Collection<Field> all = fields.values();
		List<Field> result = new ArrayList<>(all.size());
		for (Field field : all) {
			if (field.isVisible()) {
				result.add(field);
			}
		}
		return result;
	}

	/**
	 * Decides whether the user can read a binding: an input widget for it is visible, enabled or not; or, with none, a
	 * bound label or progress bar shows it (the first visible one, see {@link #getDisplay(String)}).
	 *
	 * @param binding the binding as the view declares it; must not be {@code null}
	 * @return why the read is refused, or {@code null} if it is allowed
	 */
	public @Nullable Refusal refuseGet(@Nonnull String binding) {
		Field field = fields.get(binding);
		if (field == null) {
			Display display = getDisplay(binding);
			if (display == null) {
				return Refusal.NOT_ON_VIEW;
			}
			return display.isVisible() ? null : Refusal.INVISIBLE;
		}
		if (! field.isVisible()) {
			return Refusal.INVISIBLE;
		}
		return null;
	}

	/**
	 * Returns the display widgets the view shows outside data widgets (blurbs, labels with their own text or a binding's
	 * value, links and progress bars), visible or not, in view order.
	 *
	 * @return the display widgets, unmodifiable; never {@code null}
	 */
	public @Nonnull List<Display> getDisplays() {
		return Collections.unmodifiableList(displays);
	}

	/**
	 * Returns the display widget that shows a binding's value: a bound label or progress bar, the first visible one, else
	 * the first.
	 *
	 * @param binding the binding as the view declares it; must not be {@code null}
	 * @return the display widget, or {@code null} if none shows the binding
	 */
	public @Nullable Display getDisplay(@Nonnull String binding) {
		Display result = null;
		for (Display display : displays) {
			if (binding.equals(display.getBinding())) {
				if (display.isVisible()) {
					return display;
				}
				if (result == null) {
					result = display;
				}
			}
		}
		return result;
	}

	/**
	 * Returns the grids of the view, in view order.
	 *
	 * @return the grids, unmodifiable; never {@code null}
	 */
	public @Nonnull Collection<Grid> getGrids() {
		return Collections.unmodifiableCollection(grids.values());
	}

	/**
	 * Returns a grid by its name (see {@link Grid#getName()}).
	 *
	 * @param name the grid's name: a data grid's binding, or a list widget's query or model name, with {@code #2} and
	 * 			so on when repeated; must not be {@code null}
	 * @return the grid, or {@code null} when the view has no grid of that name
	 */
	public @Nullable Grid getGrid(@Nonnull String name) {
		return grids.get(name);
	}

	/**
	 * Returns the cell of a data grid or repeater that an element binding names, so that a caller can decide whether
	 * the user can read or set it with the field rules ({@link Field#isVisible()}, {@link Field#refuseSet(boolean)}).
	 *
	 * <p>The binding is {@code <grid binding>ElementById(<bizId>).<column binding>}, the element form
	 * {@link BindUtil#createIdBinding(String, String)} writes, relative to the bean. The cell is found among the bound
	 * columns of the view's data grids and repeaters with that grid binding; of several, the one the user can do most
	 * with. A row id that cannot be a bizId (one with {@code .}, {@code (}, {@code )}, {@code [} or {@code ]}) gives no
	 * cell. The guard does not read the collection: the caller must find a row of the grid's collection whose bizId
	 * equals {@link Cell#rowId()}, and refuse the cell when there is none (resolving the binding with {@link BindUtil}
	 * is not that check, as BindUtil parses the binding its own way). A cell's field is visible when its grid is (the
	 * renderers ignore a column widget's own invisible condition), and enabled when:
	 * <ul>
	 * <li>the grid offers {@link Grid.Operation#EDIT}: it is an inline, editable, visible and enabled data grid whose
	 * edit is not disabled and whose {@code showEdit} is not false (a repeater never is); a check box cell needs only an
	 * inline, editable, visible and enabled data grid whose edit is not disabled, as SmartClient lets a check box be
	 * ticked without the Edit button;</li>
	 * <li>the column is not {@code editable="false"};</li>
	 * <li>the column's input widget is not disabled, nor a text widget {@code editable="false"} (PrimeFaces' inline input
	 * takes the widget's disabled condition against the bean; SmartClient ignores it, so this is the stricter of the
	 * two);</li>
	 * <li>the column's binding does not end in an implicit attribute, such as {@code bizKey}, which cannot be set.</li>
	 * </ul>
	 *
	 * <p>Complexity: O(g c) time, where g is the number of grids and c their columns.
	 *
	 * @param binding the element binding; must not be {@code null}
	 * @return the cell, or {@code null} if the binding is not in the element form or no data grid or repeater with that
	 * 			binding has a bound column of that binding whose widget the guard records
	 */
	public @Nullable Cell getCell(@Nonnull String binding) {
		int elementIndex = binding.indexOf(ELEMENT_BY_ID);
		if (elementIndex <= 0) {
			return null;
		}
		int idIndex = elementIndex + ELEMENT_BY_ID.length();
		int closeIndex = binding.indexOf(')', idIndex);
		if ((closeIndex <= idIndex) || (closeIndex + 1 >= binding.length()) || (binding.charAt(closeIndex + 1) != '.')) {
			return null;
		}
		String gridBinding = binding.substring(0, elementIndex);
		String rowId = binding.substring(idIndex, closeIndex);
		String columnBinding = binding.substring(closeIndex + 2);
		if (columnBinding.isEmpty() || (! isRowId(rowId))) {
			return null;
		}
		return bestCell(gridBinding, columnBinding, rowId);
	}

	/**
	 * Returns the cell of the data grid or repeater with the binding whose bound column's widget the user can do most
	 * with, as {@link #getCell(String)} describes.
	 *
	 * @param gridBinding the grid's binding; must not be {@code null}
	 * @param columnBinding the column's binding; must not be {@code null}
	 * @param rowId the row's id from the element binding; must not be {@code null}
	 * @return the cell, or {@code null} if no such grid has a bound column of that binding whose widget the guard records
	 */
	private @Nullable Cell bestCell(@Nonnull String gridBinding, @Nonnull String columnBinding, @Nonnull String rowId) {
		Cell result = null;
		for (Grid grid : grids.values()) {
			if (gridBinding.equals(grid.getBinding())) {
				Column column = grid.getColumn(columnBinding);
				Field field = (column == null) ? null : column.getField();
				if ((column != null) && (field != null) && ((result == null) || (field.rank() > result.field().rank()))) {
					result = new Cell(grid, column, field, rowId);
				}
			}
		}
		return result;
	}

	/**
	 * Indicates whether a row id from an element binding can be a bizId: it is not empty and has none of the characters
	 * that bindings use for steps, element ids and indexes. This is the one row-id rule: the agent engine checks the row
	 * ids it is given with it too.
	 *
	 * @param rowId the row id; must not be {@code null}
	 * @return {@code true} if it is not empty and has no {@code .}, {@code (}, {@code )}, {@code [} or {@code ]}
	 */
	public static boolean isRowId(@Nonnull String rowId) {
		for (int i = 0, l = rowId.length(); i < l; i++) {
			if (".()[]".indexOf(rowId.charAt(i)) >= 0) {
				return false;
			}
		}
		return ! rowId.isEmpty();
	}

	/**
	 * Returns the zoom-in widget the view shows for an association.
	 *
	 * @param binding the association's binding as the view declares it; must not be {@code null}
	 * @return the zoom-in widget the user can do most with, or {@code null} if no {@code zoomIn} widget outside data
	 * 			widgets has the binding
	 */
	public @Nullable Zoomable getZoomable(@Nonnull String binding) {
		return zoomables.get(binding);
	}

	/**
	 * Returns the tabs of the view, visible or not, in view order: each tab pane's tabs in turn, a tab before the tabs
	 * inside it.
	 *
	 * @return the tabs, unmodifiable; empty for a view with no tab; never {@code null}
	 */
	public @Nonnull List<TabState> getTabs() {
		return Collections.unmodifiableList(tabs);
	}

	/**
	 * Determines whether metadata is visible, by evaluating its invisible condition against the bean.
	 */
	@Override
	protected boolean visible(@Nonnull Invisible invisible) {
		return ! holds(invisible.getInvisibleCondition());
	}

	/**
	 * Determines whether metadata is enabled, by evaluating its disabled condition against the bean.
	 */
	@Override
	protected boolean enabled(@Nonnull Disableable disableable) {
		return ! holds(disableable.getDisabledCondition());
	}

	/**
	 * Evaluates a condition against the bean.
	 *
	 * @param condition the condition, or {@code null} when none was declared
	 * @return {@code true} if there is a condition and it is true for the bean
	 */
	private boolean holds(@Nullable String condition) {
		return (condition != null) && bean.evaluateCondition(condition);
	}

	/**
	 * Records an input widget's state for its binding, keeping the most capable widget when the binding was already
	 * found; or, in a bound column of a data grid or repeater, records the widget as the rule for the column's cells
	 * (see {@link #getCell(String)}). A widget with no binding is not recorded. A lookup's disable pick, clear, edit
	 * and add conditions are evaluated too, as the renderers disable those buttons when they are true.
	 *
	 * @param widget the input widget; must not be {@code null}
	 * @param parentVisible whether all ancestor metadata is visible
	 * @param parentEnabled whether all ancestor metadata is enabled
	 * @param editable the text widget's {@code editable} attribute, or {@code null} when it has none or does not apply
	 */
	private void recordField(@Nonnull InputWidget widget, boolean parentVisible, boolean parentEnabled, @Nullable Boolean editable) {
		String binding = widget.getBinding();
		Grid grid = currentDataGrid;
		Column column = currentColumn;
		// in a data grid or repeater, only a bound column's widget is recorded, as the rule for its cells
		if ((binding == null) || ((grid != null) && ((column == null) || (column.getBinding() == null)))) {
			return;
		}
		boolean cell = (grid != null) && (column != null);
		Field.LookupState lookup = Field.LookupState.ANY;
		if (widget instanceof LookupDescription lookupWidget) {
			// no renderer shows a lookup's Edit or New in a grid cell, so a cell's lookup is not editable
			lookup = new Field.LookupState(! holds(lookupWidget.getDisablePickCondition()),
											! holds(lookupWidget.getDisableClearCondition()),
											(! cell) && (! Boolean.FALSE.equals(lookupWidget.getEditable())),
											! holds(lookupWidget.getDisableEditCondition()),
											! holds(lookupWidget.getDisableAddCondition()));
		}
		List<String> group = group();
		boolean textEditable = ! Boolean.FALSE.equals(editable);
		if ((grid != null) && (column != null)) {
			// a cell: the grid's visibility, as the renderers ignore the column widget's own invisible condition
			Refusal editRefusal = (widget instanceof CheckBox) ? grid.checkBoxEditRefusal : grid.refuse(Grid.Operation.EDIT);
			boolean cellEnabled = (editRefusal == null) &&
									column.isEditable() &&
									enabled(widget) &&
									textEditable &&
									(! BindUtil.isImplicit(lastStep(binding)));
			Field.Presentation presentation = new Field.Presentation(column.getTitle(), null, group);
			column.field = new Field(binding, widget, grid.isVisible(), cellEnabled, lookup, presentation);
			return;
		}
		// a client-only event action's forced state stands in for the widget's own condition, as in SmartClient, whose
		// server takes and sends every client-only action's target
		Boolean forcedInvisible = (overrides == null) ? null : overrides.getInvisible(binding);
		Boolean forcedDisabled = (overrides == null) ? null : overrides.getDisabled(binding);
		boolean widgetVisible = parentVisible && ((forcedInvisible == null) ? visible(widget) : (! forcedInvisible.booleanValue()));
		boolean widgetEnabled = parentEnabled && ((forcedDisabled == null) ? enabled(widget) : (! forcedDisabled.booleanValue())) && textEditable;
		FormItem item = currentItem;
		String label = (item == null) ? null : item.getLocalisedLabel();
		String help = (item == null) ? null : item.getLocalisedHelp();
		Field.Presentation presentation = new Field.Presentation(label, help, group);
		Field field = new Field(binding, widget, widgetVisible, widgetEnabled, lookup, presentation);
		Field existing = fields.get(binding);
		if ((existing == null) || (field.rank() > existing.rank())) {
			fields.put(binding, field);
		}
	}

	/**
	 * Returns the last step of a binding: the property it sets.
	 *
	 * @param binding the binding; must not be {@code null}
	 * @return the part after the last dot, or the binding when it has none; never {@code null}
	 */
	private static @Nonnull String lastStep(@Nonnull String binding) {
		return binding.substring(binding.lastIndexOf('.') + 1);
	}

	/**
	 * Records a grid, naming it by its base name and how many grids took that name before it.
	 *
	 * @param kind the grid's kind; must not be {@code null}
	 * @param widget the grid's metadata; must not be {@code null}
	 * @param baseName the data widget's binding, or the list widget's query or model name; must not be {@code null}
	 * @param title the grid's localised title, or {@code null}
	 * @param visible whether the grid and all its containers are visible
	 * @param enabled whether the grid and all its containers are enabled
	 * @param refusals why each refused operation is refused; must not be {@code null}
	 * @return the grid recorded; never {@code null}
	 */
	private @Nonnull Grid recordGrid(@Nonnull Grid.Kind kind,
										@Nonnull MetaData widget,
										@Nonnull String baseName,
										@Nullable String title,
										boolean visible,
										boolean enabled,
										@Nonnull Map<Grid.Operation, Refusal> refusals) {
		int count = gridNameCounts.merge(baseName, Integer.valueOf(1), Integer::sum).intValue();
		String name = (count == 1) ? baseName : (baseName + '#' + count);
		Grid result = new Grid(kind, widget, name, title, visible, enabled, refusals);
		grids.put(name, result);
		return result;
	}

	/**
	 * Works out why each operation of a grid is refused, by the rules of {@link Grid}.
	 *
	 * @param visible whether the grid and all its containers are visible
	 * @param enabled whether the grid and all its containers are enabled
	 * @param repeater whether the grid is a repeater, which offers nothing
	 * @param shows whether the grid shows each of add, zoom, edit and remove; ignored for a repeater; must not be
	 * 			{@code null}
	 * @param disableConditions the disable condition of each of add, zoom, edit and remove, or {@code null} for none;
	 * 			must not be {@code null}
	 * @return why each refused operation is refused; never {@code null}
	 */
	private @Nonnull Map<Grid.Operation, Refusal> refusals(boolean visible,
															boolean enabled,
															boolean repeater,
															@Nonnull Map<Grid.Operation, Boolean> shows,
															@Nonnull Map<Grid.Operation, String> disableConditions) {
		Map<Grid.Operation, Refusal> result = new EnumMap<>(Grid.Operation.class);
		for (Grid.Operation operation : Grid.Operation.values()) {
			Refusal refusal = null;
			if (! visible) {
				refusal = Refusal.INVISIBLE;
			}
			else if (! enabled) {
				refusal = Refusal.DISABLED;
			}
			else if (repeater) {
				refusal = Refusal.NOT_ON_VIEW;
			}
			else if (operation != Grid.Operation.SELECT) {
				if (! Boolean.TRUE.equals(shows.get(operation))) {
					refusal = Refusal.NOT_ON_VIEW;
				}
				else if (holds(disableConditions.get(operation))) {
					refusal = Refusal.DISABLED;
				}
			}
			if (refusal != null) {
				result.put(operation, refusal);
			}
		}
		return result;
	}

	/**
	 * Records a list or tree grid.
	 *
	 * @param kind {@link Grid.Kind#LIST_GRID} or {@link Grid.Kind#TREE_GRID}; must not be {@code null}
	 * @param grid the grid metadata; must not be {@code null}
	 * @param parentVisible whether all ancestor metadata is visible
	 * @param parentEnabled whether all ancestor metadata is enabled
	 */
	private void recordListGrid(@Nonnull Grid.Kind kind, @Nonnull ListGrid grid, boolean parentVisible, boolean parentEnabled) {
		boolean gridVisible = parentVisible && visible(grid);
		boolean gridEnabled = parentEnabled && enabled(grid);
		Map<Grid.Operation, Boolean> shows = new EnumMap<>(Grid.Operation.class);
		shows.put(Grid.Operation.ADD, Boolean.valueOf(! Boolean.FALSE.equals(grid.getShowAdd())));
		shows.put(Grid.Operation.ZOOM, Boolean.valueOf(! Boolean.FALSE.equals(grid.getShowZoom())));
		shows.put(Grid.Operation.EDIT, Boolean.valueOf(! Boolean.FALSE.equals(grid.getShowEdit())));
		shows.put(Grid.Operation.REMOVE, Boolean.valueOf(! Boolean.FALSE.equals(grid.getShowRemove())));
		recordGrid(kind,
					grid,
					listWidgetName(grid),
					grid.getLocalisedTitle(),
					gridVisible,
					gridEnabled,
					refusals(gridVisible, gridEnabled, false, shows, disableConditions(grid.getDisableAddCondition(),
																						grid.getDisableZoomCondition(),
																						grid.getDisableEditCondition(),
																						grid.getDisableRemoveCondition())));
	}

	/**
	 * Returns a list widget's base name: its query name, or else its model name.
	 *
	 * @param widget the list widget; must not be {@code null}
	 * @return the name; never {@code null}
	 */
	private static @Nonnull String listWidgetName(@Nonnull AbstractListWidget widget) {
		String result = widget.getQueryName();
		if (result == null) {
			result = widget.getModelName();
		}
		if (result == null) { // the view validator requires a query or a model
			throw new IllegalStateException("A list widget has no query or model");
		}
		return result;
	}

	/**
	 * Returns a data widget's base name: its binding.
	 *
	 * @param widget the data grid or repeater; must not be {@code null}
	 * @return the binding; never {@code null}
	 */
	private static @Nonnull String dataWidgetName(@Nonnull AbstractDataWidget widget) {
		String result = widget.getBinding();
		if (result == null) { // the view validator requires a binding
			throw new IllegalStateException("A data grid or repeater has no binding");
		}
		return result;
	}

	/**
	 * Gathers the disable conditions of a grid's add, zoom, edit and remove.
	 *
	 * @param add the add's disable condition, or {@code null}
	 * @param zoom the zoom's disable condition, or {@code null}
	 * @param edit the edit's disable condition, or {@code null}
	 * @param remove the remove's disable condition, or {@code null}
	 * @return the conditions by operation, without the {@code null} ones; never {@code null}
	 */
	private static @Nonnull Map<Grid.Operation, String> disableConditions(@Nullable String add,
																			@Nullable String zoom,
																			@Nullable String edit,
																			@Nullable String remove) {
		Map<Grid.Operation, String> result = new EnumMap<>(Grid.Operation.class);
		if (add != null) {
			result.put(Grid.Operation.ADD, add);
		}
		if (zoom != null) {
			result.put(Grid.Operation.ZOOM, zoom);
		}
		if (edit != null) {
			result.put(Grid.Operation.EDIT, edit);
		}
		if (remove != null) {
			result.put(Grid.Operation.REMOVE, remove);
		}
		return result;
	}

	/**
	 * Returns the title the renderers show for a form or box: its localised border title, when it is bordered or
	 * collapsible.
	 *
	 * @param bordered the form or box; must not be {@code null}
	 * @param collapsible whether the form or box is collapsible
	 * @return the title, or {@code null} when the renderers show none
	 */
	private static @Nullable String borderTitle(@Nonnull Bordered bordered, boolean collapsible) {
		return (collapsible || Boolean.TRUE.equals(bordered.getBorder())) ? bordered.getLocalisedBorderTitle() : null;
	}

	/**
	 * Returns the groups the widget or tab being visited is in: the titles of the enclosing groups the renderers show
	 * with one, outermost first.
	 *
	 * @return a new unmodifiable list; never {@code null}
	 */
	private @Nonnull List<String> group() {
		List<String> result = new ArrayList<>(titles.size());
		for (String title : titles) {
			if (title != null) {
				result.add(title);
			}
		}
		return Collections.unmodifiableList(result);
	}

	/**
	 * Leaves a group: forgets its title.
	 */
	private void leaveGroup() {
		titles.remove(titles.size() - 1);
	}

	/**
	 * Records the tab's state (see {@link TabState}), with the groups it is in, and enters it: its title groups its
	 * widgets. The containers' states reach it through the walk: a tab pane's and an enclosing tab's conditions, and an
	 * enclosing box's or form's visibility.
	 */
	@Override
	public void visitTab(@Nonnull Tab tab, boolean parentVisible, boolean parentEnabled) {
		String title = tab.getLocalisedTitle();
		tabs.add(new TabState(tab,
								Objects.requireNonNullElse(title, tab.getTitle()),
								group(),
								parentVisible && visible(tab),
								parentEnabled && enabled(tab)));
		titles.add(title);
	}

	/** Leaves a tab. */
	@Override
	public void visitedTab(@Nonnull Tab tab, boolean parentVisible, boolean parentEnabled) {
		leaveGroup();
	}

	/** Enters a vertical box, whose border title, if shown, groups its widgets. */
	@Override
	public void visitVBox(@Nonnull VBox vbox, boolean parentVisible, boolean parentEnabled) {
		titles.add(borderTitle(vbox, vbox.getCollapsible() != null));
	}

	/** Leaves a vertical box. */
	@Override
	public void visitedVBox(@Nonnull VBox vbox, boolean parentVisible, boolean parentEnabled) {
		leaveGroup();
	}

	/** Enters a horizontal box, whose border title, if shown, groups its widgets. */
	@Override
	public void visitHBox(@Nonnull HBox hbox, boolean parentVisible, boolean parentEnabled) {
		titles.add(borderTitle(hbox, hbox.getCollapsible() != null));
	}

	/** Leaves a horizontal box. */
	@Override
	public void visitedHBox(@Nonnull HBox hbox, boolean parentVisible, boolean parentEnabled) {
		leaveGroup();
	}

	/** Enters a form, whose border title, if shown, groups its widgets. */
	@Override
	public void visitForm(@Nonnull Form form, boolean parentVisible, boolean parentEnabled) {
		titles.add(borderTitle(form, form.getCollapsible() != null));
	}

	/** Leaves a form. */
	@Override
	public void visitedForm(@Nonnull Form form, boolean parentVisible, boolean parentEnabled) {
		leaveGroup();
	}

	/** Enters a form item, whose label and help its widget's field records. */
	@Override
	public void visitFormItem(@Nonnull FormItem item, boolean parentVisible, boolean parentEnabled) {
		currentItem = item;
	}

	/** Leaves a form item. */
	@Override
	public void visitedFormItem(@Nonnull FormItem item, boolean parentVisible, boolean parentEnabled) {
		currentItem = null;
	}

	/**
	 * Records a data grid, whose bound columns' widgets then become the rules for its cells.
	 */
	@Override
	public void visitDataGrid(@Nonnull DataGrid grid, boolean parentVisible, boolean parentEnabled) {
		boolean gridVisible = parentVisible && visible(grid);
		boolean gridEnabled = parentEnabled && enabled(grid);
		boolean editable = ! Boolean.FALSE.equals(grid.getEditable());
		Map<Grid.Operation, Boolean> shows = new EnumMap<>(Grid.Operation.class);
		shows.put(Grid.Operation.ADD, Boolean.valueOf(editable && (! Boolean.FALSE.equals(grid.getShowAdd()))));
		shows.put(Grid.Operation.ZOOM, Boolean.valueOf(editable && (! Boolean.FALSE.equals(grid.getShowZoom()))));
		boolean inlineEditable = editable && Boolean.TRUE.equals(grid.getInline());
		shows.put(Grid.Operation.EDIT, Boolean.valueOf(inlineEditable && (! Boolean.FALSE.equals(grid.getShowEdit()))));
		shows.put(Grid.Operation.REMOVE, Boolean.valueOf(editable && (! Boolean.FALSE.equals(grid.getShowRemove()))));
		Map<Grid.Operation, String> disableConditions = disableConditions(grid.getDisableAddCondition(),
																			grid.getDisableZoomCondition(),
																			grid.getDisableEditCondition(),
																			grid.getDisableRemoveCondition());
		Grid result = recordGrid(Grid.Kind.DATA_GRID,
									grid,
									dataWidgetName(grid),
									grid.getLocalisedTitle(),
									gridVisible,
									gridEnabled,
									refusals(gridVisible, gridEnabled, false, shows, disableConditions));
		// SmartClient lets a check box cell be ticked whatever showEdit says
		Map<Grid.Operation, Boolean> checkBoxShows = new EnumMap<>(shows);
		checkBoxShows.put(Grid.Operation.EDIT, Boolean.valueOf(inlineEditable));
		result.checkBoxEditRefusal = refusals(gridVisible, gridEnabled, false, checkBoxShows, disableConditions).get(Grid.Operation.EDIT);
		currentDataGrid = result;
	}

	/**
	 * Leaves a data grid.
	 */
	@Override
	public void visitedDataGrid(@Nonnull DataGrid grid, boolean parentVisible, boolean parentEnabled) {
		currentDataGrid = null;
	}

	/**
	 * Records a data repeater, which offers nothing and whose cells cannot be set.
	 */
	@Override
	public void visitDataRepeater(@Nonnull DataRepeater repeater, boolean parentVisible, boolean parentEnabled) {
		boolean repeaterVisible = parentVisible && visible(repeater);
		currentDataGrid = recordGrid(Grid.Kind.DATA_REPEATER,
										repeater,
										dataWidgetName(repeater),
										repeater.getLocalisedTitle(),
										repeaterVisible,
										parentEnabled,
										refusals(repeaterVisible, parentEnabled, true, Collections.emptyMap(), Collections.emptyMap()));
	}

	/**
	 * Leaves a data repeater.
	 */
	@Override
	public void visitedDataRepeater(@Nonnull DataRepeater repeater, boolean parentVisible, boolean parentEnabled) {
		currentDataGrid = null;
	}

	/**
	 * Enters a bound column of the data grid or repeater, whose input widget becomes the rule for its cells.
	 */
	@Override
	public void visitDataGridBoundColumn(@Nonnull DataGridBoundColumn column, boolean parentVisible, boolean parentEnabled) {
		Grid grid = currentDataGrid;
		if (grid != null) {
			Column result = new Column(column.getBinding(),
										column.getLocalisedTitle(),
										! Boolean.FALSE.equals(column.getEditable()));
			grid.columns.add(result);
			currentColumn = result;
		}
	}

	/**
	 * Leaves a bound column.
	 */
	@Override
	public void visitedDataGridBoundColumn(@Nonnull DataGridBoundColumn column, boolean parentVisible, boolean parentEnabled) {
		currentColumn = null;
	}

	/**
	 * Enters a container column of the data grid or repeater.
	 */
	@Override
	public void visitDataGridContainerColumn(@Nonnull DataGridContainerColumn column, boolean parentVisible, boolean parentEnabled) {
		Grid grid = currentDataGrid;
		if (grid != null) {
			Column result = new Column(null, column.getLocalisedTitle(), false);
			grid.columns.add(result);
			currentColumn = result;
		}
	}

	/**
	 * Leaves a container column.
	 */
	@Override
	public void visitedDataGridContainerColumn(@Nonnull DataGridContainerColumn column, boolean parentVisible, boolean parentEnabled) {
		currentColumn = null;
	}

	/**
	 * Records a list grid.
	 */
	@Override
	public void visitListGrid(@Nonnull ListGrid grid, boolean parentVisible, boolean parentEnabled) {
		recordListGrid(Grid.Kind.LIST_GRID, grid, parentVisible, parentEnabled);
	}

	/**
	 * Records a tree grid.
	 */
	@Override
	public void visitTreeGrid(@Nonnull TreeGrid grid, boolean parentVisible, boolean parentEnabled) {
		recordListGrid(Grid.Kind.TREE_GRID, grid, parentVisible, parentEnabled);
	}

	/**
	 * Records a list repeater, which offers nothing.
	 */
	@Override
	public void visitListRepeater(@Nonnull ListRepeater repeater, boolean parentVisible, boolean parentEnabled) {
		boolean repeaterVisible = parentVisible && visible(repeater);
		recordGrid(Grid.Kind.LIST_REPEATER,
					repeater,
					listWidgetName(repeater),
					repeater.getLocalisedTitle(),
					repeaterVisible,
					parentEnabled,
					refusals(repeaterVisible, parentEnabled, true, Collections.emptyMap(), Collections.emptyMap()));
	}

	/**
	 * Records a zoom-in widget outside data widgets, keeping the most capable widget when its binding was already
	 * found.
	 */
	@Override
	public void visitZoomIn(@Nonnull ZoomIn zoomIn, boolean parentVisible, boolean parentEnabled) {
		String binding = zoomIn.getBinding();
		if ((currentDataGrid != null) || (binding == null)) {
			return;
		}
		Zoomable zoomable = new Zoomable(binding,
											zoomIn,
											parentVisible && visible(zoomIn),
											parentEnabled && enabled(zoomIn),
											BindUtil.get(bean, binding) == null);
		Zoomable existing = zoomables.get(binding);
		if ((existing == null) || (zoomable.rank() > existing.rank())) {
			zoomables.put(binding, zoomable);
		}
	}

	/** Records the check box's state. */
	@Override
	public void visitCheckBox(@Nonnull CheckBox checkBox, boolean parentVisible, boolean parentEnabled) {
		recordField(checkBox, parentVisible, parentEnabled, null);
	}

	/** Records the check membership's state. */
	@Override
	public void visitCheckMembership(@Nonnull CheckMembership membership, boolean parentVisible, boolean parentEnabled) {
		recordField(membership, parentVisible, parentEnabled, null);
	}

	/** Records the colour picker's state. */
	@Override
	public void visitColourPicker(@Nonnull ColourPicker colour, boolean parentVisible, boolean parentEnabled) {
		recordField(colour, parentVisible, parentEnabled, null);
	}

	/** Records the combo's state. */
	@Override
	public void visitCombo(@Nonnull Combo combo, boolean parentVisible, boolean parentEnabled) {
		recordField(combo, parentVisible, parentEnabled, null);
	}

	/**
	 * Records the content upload's state: one marked not editable is disabled, as the renderers offer no upload or
	 * clear for it and SmartClient does not post it back.
	 */
	@Override
	public void visitContent(@Nonnull ContentUpload content, boolean parentVisible, boolean parentEnabled) {
		recordField(content, parentVisible, parentEnabled, content.getEditable());
	}

	/** Records the content signature's state. */
	@Override
	public void visitContentSignature(@Nonnull ContentSignature signature, boolean parentVisible, boolean parentEnabled) {
		recordField(signature, parentVisible, parentEnabled, null);
	}

	/** Records the HTML editor's state. */
	@Override
	public void visitHTML(@Nonnull HTML html, boolean parentVisible, boolean parentEnabled) {
		recordField(html, parentVisible, parentEnabled, null);
	}

	/** Records the list membership's state. */
	@Override
	public void visitListMembership(@Nonnull ListMembership membership, boolean parentVisible, boolean parentEnabled) {
		recordField(membership, parentVisible, parentEnabled, null);
	}

	/** Records the comparison's state. */
	@Override
	public void visitComparison(@Nonnull Comparison comparison, boolean parentVisible, boolean parentEnabled) {
		recordField(comparison, parentVisible, parentEnabled, null);
	}

	/** Records the lookup's state. */
	@Override
	public void visitLookupDescription(@Nonnull LookupDescription lookup, boolean parentVisible, boolean parentEnabled) {
		recordField(lookup, parentVisible, parentEnabled, null);
	}

	/** Records the password field's state. */
	@Override
	public void visitPassword(@Nonnull Password password, boolean parentVisible, boolean parentEnabled) {
		recordField(password, parentVisible, parentEnabled, null);
	}

	/** Records the radio group's state. */
	@Override
	public void visitRadio(@Nonnull Radio radio, boolean parentVisible, boolean parentEnabled) {
		recordField(radio, parentVisible, parentEnabled, null);
	}

	/** Records the rich text editor's state. */
	@Override
	public void visitRichText(@Nonnull RichText richText, boolean parentVisible, boolean parentEnabled) {
		recordField(richText, parentVisible, parentEnabled, null);
	}

	/** Records the slider's state. */
	@Override
	public void visitSlider(@Nonnull Slider slider, boolean parentVisible, boolean parentEnabled) {
		recordField(slider, parentVisible, parentEnabled, null);
	}

	/** Records the spinner's state; as when SmartClient applies values, its {@code editable} attribute is ignored. */
	@Override
	public void visitSpinner(@Nonnull Spinner spinner, boolean parentVisible, boolean parentEnabled) {
		recordField(spinner, parentVisible, parentEnabled, null);
	}

	/** Records the text area's state, which is disabled when it is not editable. */
	@Override
	public void visitTextArea(@Nonnull TextArea text, boolean parentVisible, boolean parentEnabled) {
		recordField(text, parentVisible, parentEnabled, text.getEditable());
	}

	/** Records the text field's state, which is disabled when it is not editable. */
	@Override
	public void visitTextField(@Nonnull TextField text, boolean parentVisible, boolean parentEnabled) {
		recordField(text, parentVisible, parentEnabled, text.getEditable());
	}

	/** Records the geometry field's state. */
	@Override
	public void visitGeometry(@Nonnull Geometry geometry, boolean parentVisible, boolean parentEnabled) {
		recordField(geometry, parentVisible, parentEnabled, null);
	}

	/** Records the geometry map's state. */
	@Override
	public void visitGeometryMap(@Nonnull GeometryMap geometry, boolean parentVisible, boolean parentEnabled) {
		recordField(geometry, parentVisible, parentEnabled, null);
	}

	/** Records the blurb as a display widget. */
	@Override
	public void visitBlurb(@Nonnull Blurb blurb, boolean parentVisible, boolean parentEnabled) {
		recordDisplay(Display.Kind.BLURB, blurb, null, parentVisible && visible(blurb));
	}

	/**
	 * Records the label as a display widget, unless it labels a field ({@code for}), whose own label the observation
	 * already gives.
	 */
	@Override
	public void visitLabel(@Nonnull Label label, boolean parentVisible, boolean parentEnabled) {
		if (label.getFor() == null) {
			recordDisplay(Display.Kind.LABEL, label, label.getBinding(), parentVisible && visible(label));
		}
	}

	/** Records the link as a display widget. */
	@Override
	public void visitLink(@Nonnull Link link, boolean parentVisible, boolean parentEnabled) {
		recordDisplay(Display.Kind.LINK, link, null, parentVisible && visible(link));
	}

	/** Records the progress bar as a display widget. */
	@Override
	public void visitProgressBar(@Nonnull ProgressBar progressBar, boolean parentVisible, boolean parentEnabled) {
		recordDisplay(Display.Kind.PROGRESS_BAR, progressBar, progressBar.getBinding(), parentVisible && visible(progressBar));
	}

	/**
	 * Records a display widget outside data widgets, with the groups it is in; one in a data grid's or repeater's
	 * column is a cell's, which the grid's rows show.
	 *
	 * @param kind what kind of display widget it is; must not be {@code null}
	 * @param widget the widget metadata; must not be {@code null}
	 * @param binding the binding whose value it shows, or {@code null}
	 * @param visible whether it and all its containers are visible
	 */
	private void recordDisplay(@Nonnull Display.Kind kind, @Nonnull MetaData widget, @Nullable String binding, boolean visible) {
		if (currentDataGrid != null) {
			return;
		}
		displays.add(new Display(kind, widget, binding, visible, group()));
	}
}
