package org.skyve.impl.metadata.view;

import java.util.ArrayList;
import java.util.Collection;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

import org.skyve.domain.Bean;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.metadata.module.ModuleImpl;
import org.skyve.impl.metadata.view.container.HBox;
import org.skyve.impl.metadata.view.container.Tab;
import org.skyve.impl.metadata.view.container.VBox;
import org.skyve.impl.metadata.view.container.form.Form;
import org.skyve.impl.metadata.view.container.form.FormItem;
import org.skyve.impl.metadata.view.event.Changeable;
import org.skyve.impl.metadata.view.event.EventAction;
import org.skyve.impl.metadata.view.event.Focusable;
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
import org.skyve.impl.metadata.view.widget.bound.tabular.DataGrid;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataRepeater;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.user.User;
import org.skyve.metadata.view.Disableable;
import org.skyve.metadata.view.Invisible;
import org.skyve.metadata.view.View;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Decides, for a view as rendered for a bean, which bindings a user can see and type into: the view guard of a
 * conversation driven without a browser.
 *
 * <p>The walk finds every input widget of the view outside data grids and repeaters (whose rows are not guarded here),
 * with its {@code <component>} fragments walked in place, and records for each binding whether its widget is visible
 * (it and every enclosing container) and enabled (it and every enclosing form and tab, and for a text field or text
 * area, not {@code editable="false"}), with the conditions evaluated against the bean, as the SmartClient renderer
 * evaluates them when it applies posted values; for a lookup, it also records whether its pick and its clear are
 * disabled. When several widgets have one binding, the binding takes the one the user can do most with: enabled and
 * visible, then visible, then the first.
 *
 * <p>Each field also records what the renderers show around its widget: its form item's own localised label and help,
 * when the item gives them (the renderers otherwise fall back to the bound attribute's localised display name and
 * description, which the caller resolves; {@code ViewRenderer.preProcessWidget}), and the localised titles of the
 * groups it is in, outermost first: each enclosing tab's title, and each enclosing form, vertical box or horizontal box
 * that the renderers show with its border title, that is one with a border title that is bordered or collapsible
 * ({@code SmartClientViewRenderer.bordered} and {@code border}, {@code FacesViewRenderer}'s {@code cb.border}). A field
 * is recorded whatever its attribute's sensitivity: what may be shown to whom is the caller's to decide.
 *
 * <p>Unlike the renderers, a client-side event action that would enable or show a widget in the browser
 * ({@code <setDisabled>}, {@code <setInvisible>}, {@code <toggleDisabled>}, {@code <toggleVisibility>}) is not taken
 * into account: the guard reflects the conditions on the server only.
 *
 * <p>This class only interprets view metadata; permission checks and action availability (see
 * {@link ActionAvailability}) stay with the callers.
 *
 * <p>Side effects: the bean is only used through {@link Bean#evaluateCondition(String)}, which can run application
 * code (condition methods and expressions). As in every {@link ViewVisitor} walk, shared default input widget metadata
 * has its binding set and then restored while it is visited.
 *
 * <p>Threading: thread-confined. {@link #guard(User, Document, View, String, Bean)} creates an instance for one walk;
 * its result must not be shared across threads.
 *
 * @since 12.0
 * @see ActionAvailability
 */
public final class ViewGuard extends NoOpViewVisitor {
	/**
	 * Why the guard refuses an operation on a binding.
	 */
	public enum Refusal {
		/** No input widget of the view outside data grids and repeaters has the binding. */
		NOT_ON_VIEW("notOnView"),
		/** The binding's widget, or a container of it, is invisible for the bean. */
		INVISIBLE("invisible"),
		/** The binding's widget, or a form or tab holding it, is disabled for the bean, or a text widget is not editable. */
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
	 * The input widget that a view shows for one binding, with its state for the bean the view was walked for.
	 *
	 * <p>Immutable; the widget metadata is shared with the view and must not be changed.
	 */
	public static final class Field {
		/** The binding, as the view declares it. */
		private final @Nonnull String binding;
		/** The input widget metadata; for a {@code <default>} widget, the attribute's shared default widget. */
		private final @Nonnull InputWidget widget;
		/** Whether the widget and all its containers are visible. */
		private final boolean visible;
		/** Whether the widget and all its containers are enabled, and a text widget editable. */
		private final boolean enabled;
		/** Whether a value can be picked: {@code false} for a lookup whose pick is disabled for the bean. */
		private final boolean pickable;
		/** Whether the value can be cleared: {@code false} for a lookup whose clear is disabled for the bean. */
		private final boolean clearable;
		/** How the renderers present the widget: its form item's label and help, and its groups. */
		private final @Nonnull Presentation presentation;

		/**
		 * How the renderers present a widget, beyond its bound attribute's own display name and description.
		 *
		 * @param label the form item's own localised label, or {@code null} when it gives none or the widget is not in
		 * 			a form
		 * @param help the form item's own localised help, or {@code null} when it gives none or the widget is not in a
		 * 			form
		 * @param group the localised titles of the groups the widget is in, outermost first; unmodifiable, never
		 * 			{@code null}
		 */
		private record Presentation(@Nullable String label, @Nullable String help, @Nonnull List<String> group) {
			// a value
		}

		/**
		 * Creates the state of one widget.
		 *
		 * @param binding the binding the widget had when it was visited; must not be {@code null}
		 * @param widget the widget metadata; must not be {@code null}
		 * @param visible whether the widget and all its containers are visible
		 * @param enabled whether the widget and all its containers are enabled, and a text widget editable
		 * @param pickable whether a value can be picked; {@code false} for a lookup whose pick is disabled
		 * @param clearable whether the value can be cleared; {@code false} for a lookup whose clear is disabled
		 * @param presentation the widget's label, help and groups; must not be {@code null}
		 */
		private Field(@Nonnull String binding,
						@Nonnull InputWidget widget,
						boolean visible,
						boolean enabled,
						boolean pickable,
						boolean clearable,
						@Nonnull Presentation presentation) {
			this.binding = binding;
			this.widget = widget;
			this.visible = visible;
			this.enabled = enabled;
			this.pickable = pickable;
			this.clearable = clearable;
			this.presentation = presentation;
		}

		/**
		 * Returns the binding as the view declares it.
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
		 * Indicates whether the widget and all its containers are enabled for the bean, and a text widget editable.
		 *
		 * @return {@code true} if the user can type into the widget when it is visible
		 */
		public boolean isEnabled() {
			return enabled;
		}

		/**
		 * Returns the label the widget's form item gives, localised, as the renderers show it in place of the bound
		 * attribute's display name.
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
			if ((! enabled) || (! (clearing ? clearable : pickable))) {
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
			if (widget instanceof LookupDescription lookup) {
				result.addAll(clearing ? lookup.getClearedActions() : lookup.getPickedActions());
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

	/** The bean the view's conditions are evaluated against. */
	private final @Nonnull Bean bean;

	/** The fields found, by binding, in the order the view first shows each binding. */
	private final @Nonnull Map<String, Field> fields = new LinkedHashMap<>();

	/** Whether the walk is inside a data grid or repeater; they do not nest. */
	private boolean inDataWidget;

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
	 */
	private ViewGuard(@Nonnull CustomerImpl customer,
						@Nonnull Document document,
						@Nonnull View view,
						@Nonnull String uxui,
						@Nonnull Bean bean) {
		super(customer,
				(ModuleImpl) customer.getModule(document.getOwningModuleName()),
				(DocumentImpl) document,
				(ViewImpl) view,
				uxui);
		this.bean = bean;
	}

	/**
	 * Walks a view for a bean and returns the guard that answers for its bindings.
	 *
	 * <p>Complexity: O(n) time and space, where n is the number of widgets and actions in the view including its
	 * expanded component fragments; each widget's and container's conditions are evaluated once, and conditions are
	 * application-defined and may be costly.
	 *
	 * @param user the user the view is shown to, whose customer resolves it; must not be {@code null}
	 * @param document the document owning the view; must not be {@code null}
	 * @param view the view as it is rendered for the bean (the create view for a new bean, else the edit view);
	 * 			must not be {@code null}
	 * @param uxui the UX/UI that resolves component fragments; must not be {@code null}
	 * @param bean the bean the view is shown for; must not be {@code null}
	 * @return the guard, with the view's state for the bean as it is now; never {@code null}
	 */
	public static @Nonnull ViewGuard guard(@Nonnull User user,
											@Nonnull Document document,
											@Nonnull View view,
											@Nonnull String uxui,
											@Nonnull Bean bean) {
		ViewGuard result = new ViewGuard((CustomerImpl) user.getCustomer(), document, view, uxui, bean);
		result.visit();
		return result;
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
	 * Decides whether the user can read a binding: an input widget for it is visible, enabled or not.
	 *
	 * @param binding the binding as the view declares it; must not be {@code null}
	 * @return why the read is refused, or {@code null} if it is allowed
	 */
	public @Nullable Refusal refuseGet(@Nonnull String binding) {
		Field field = fields.get(binding);
		if (field == null) {
			return Refusal.NOT_ON_VIEW;
		}
		if (! field.isVisible()) {
			return Refusal.INVISIBLE;
		}
		return null;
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
	 * Records an input widget's state for its binding, unless it is in a data widget or has no binding, keeping the
	 * most capable widget when the binding was already found. A lookup's disable pick and disable clear conditions are
	 * evaluated too, as the renderers hide its pick and clear buttons when they are true.
	 *
	 * @param widget the input widget; must not be {@code null}
	 * @param parentVisible whether all ancestor metadata is visible
	 * @param parentEnabled whether all ancestor metadata is enabled
	 * @param editable the text widget's {@code editable} attribute, or {@code null} when it has none or does not apply
	 */
	private void recordField(@Nonnull InputWidget widget, boolean parentVisible, boolean parentEnabled, @Nullable Boolean editable) {
		String binding = widget.getBinding();
		if (inDataWidget || (binding == null)) {
			return;
		}
		boolean widgetVisible = parentVisible && visible(widget);
		boolean widgetEnabled = parentEnabled && enabled(widget) && (! Boolean.FALSE.equals(editable));
		boolean pickable = true;
		boolean clearable = true;
		if (widget instanceof LookupDescription lookup) {
			pickable = ! holds(lookup.getDisablePickCondition());
			clearable = ! holds(lookup.getDisableClearCondition());
		}
		FormItem item = currentItem;
		String label = (item == null) ? null : item.getLocalisedLabel();
		String help = (item == null) ? null : item.getLocalisedHelp();
		List<String> group = new ArrayList<>(titles.size());
		for (String title : titles) {
			if (title != null) {
				group.add(title);
			}
		}
		Field.Presentation presentation = new Field.Presentation(label, help, Collections.unmodifiableList(group));
		Field field = new Field(binding, widget, widgetVisible, widgetEnabled, pickable, clearable, presentation);
		Field existing = fields.get(binding);
		if ((existing == null) || (field.rank() > existing.rank())) {
			fields.put(binding, field);
		}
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
	 * Leaves a group: forgets its title.
	 */
	private void leaveGroup() {
		titles.remove(titles.size() - 1);
	}

	/** Enters a tab, whose title groups its widgets. */
	@Override
	public void visitTab(@Nonnull Tab tab, boolean parentVisible, boolean parentEnabled) {
		titles.add(tab.getLocalisedTitle());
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
	 * Enters a data grid, whose input widgets are not guarded.
	 */
	@Override
	public void visitDataGrid(@Nonnull DataGrid grid, boolean parentVisible, boolean parentEnabled) {
		inDataWidget = true;
	}

	/**
	 * Leaves a data grid.
	 */
	@Override
	public void visitedDataGrid(@Nonnull DataGrid grid, boolean parentVisible, boolean parentEnabled) {
		inDataWidget = false;
	}

	/**
	 * Enters a data repeater, whose input widgets are not guarded.
	 */
	@Override
	public void visitDataRepeater(@Nonnull DataRepeater repeater, boolean parentVisible, boolean parentEnabled) {
		inDataWidget = true;
	}

	/**
	 * Leaves a data repeater.
	 */
	@Override
	public void visitedDataRepeater(@Nonnull DataRepeater repeater, boolean parentVisible, boolean parentEnabled) {
		inDataWidget = false;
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

	/** Records the content upload's state. */
	@Override
	public void visitContent(@Nonnull ContentUpload content, boolean parentVisible, boolean parentEnabled) {
		recordField(content, parentVisible, parentEnabled, null);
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
}
