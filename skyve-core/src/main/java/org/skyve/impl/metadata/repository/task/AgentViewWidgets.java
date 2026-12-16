package org.skyve.impl.metadata.repository.task;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.metadata.module.ModuleImpl;
import org.skyve.impl.metadata.view.NoOpViewVisitor;
import org.skyve.impl.metadata.view.ViewImpl;
import org.skyve.impl.metadata.view.event.Addable;
import org.skyve.impl.metadata.view.event.Changeable;
import org.skyve.impl.metadata.view.event.Editable;
import org.skyve.impl.metadata.view.event.EventSource;
import org.skyve.impl.metadata.view.event.Focusable;
import org.skyve.impl.metadata.view.event.Removable;
import org.skyve.impl.metadata.view.event.Selectable;
import org.skyve.impl.metadata.view.event.ServerSideActionEventAction;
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
import org.skyve.impl.metadata.view.widget.bound.tabular.DataGrid;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataGridBoundColumn;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataRepeater;
import org.skyve.impl.metadata.view.widget.bound.tabular.ListGrid;
import org.skyve.metadata.controller.ImplicitActionName;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.view.Action;
import org.skyve.metadata.view.View;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * What the task validator's scan and walk need of a view for the {@code agent} UX/UI: the server actions each widget's
 * event handlers run, by the widget's binding (a list grid's by its query or model name, a data grid column's input
 * widget's by its cell source), the inline data grids, the list grids, and the widgets the engine finds a binding on
 * ({@code ViewGuard}): the input widgets and the bound labels and progress bars outside data widgets, the data grids
 * and repeaters with their bound columns, and the {@code zoomIn} widgets. Whether a condition hides or disables a
 * widget is left to the run: the validator needs only whether a widget is there at all. Read once per view by a view
 * visitor that resolves nothing against generated classes, so that it works in {@code generateDomain} before the
 * domain compiles.
 *
 * <p>Threading: not thread-safe; one instance per view, built and then only read by one validation.
 */
public final class AgentViewWidgets extends NoOpViewVisitor {
	/**
	 * The class (resource) names of the server actions each source's handlers run, by the source's name, but for its
	 * selected handlers.
	 */
	private final @Nonnull Map<String, List<String>> serverActions = new HashMap<>();
	/**
	 * The class (resource) names of the server actions each grid's selected handlers run, by the grid's name, which the
	 * engine runs for a {@code select} only.
	 */
	private final @Nonnull Map<String, List<String>> selectedServerActions = new HashMap<>();
	/**
	 * The handler actions the engine refuses as unsupported, by their source's name: a transfer action (download,
	 * upload, BizPort export or import, report, print) and a built-in action ({@code PolicyGate.refuseUnrunnable}).
	 */
	private final @Nonnull Map<String, List<String>> unsupportedActions = new HashMap<>();
	/** The handler actions the engine refuses as unsupported that each grid's selected handlers run, by its name. */
	private final @Nonnull Map<String, List<String>> selectedUnsupportedActions = new HashMap<>();
	/** The bindings of the view's inline data grids. */
	private final @Nonnull Set<String> inlineGrids = new HashSet<>();
	/** The view's list grids, by their source (query or model name). */
	private final @Nonnull Map<String, ListGrid> listGrids = new HashMap<>();
	/** The bindings of the input widgets outside data widgets, which a {@code set}, {@code get} or {@code find} names. */
	private final @Nonnull Set<String> fields = new HashSet<>();
	/** The bindings of the lookups outside data widgets, whose New and Edit an {@code add} and a {@code zoomIn} use. */
	private final @Nonnull Set<String> lookups = new HashSet<>();
	/** The bindings that a label or progress bar outside data widgets shows, read-only. */
	private final @Nonnull Set<String> displays = new HashSet<>();
	/** The bindings of the {@code zoomIn} widgets outside data widgets. */
	private final @Nonnull Set<String> zoomIns = new HashSet<>();
	/** The bindings of the bound columns of each data grid and repeater, by the grid's binding. */
	private final @Nonnull Map<String, Set<String>> dataGrids = new HashMap<>();
	/** The bound columns of the data grid or repeater being visited, or {@code null} outside one. */
	private @Nullable Set<String> columns;
	/** The binding of the data grid or repeater being visited, or {@code null} outside one. */
	private @Nullable String gridBinding;
	/**
	 * The binding of the bound column being visited, or {@code null} outside one: its input widget's handlers are filed
	 * under its cell's source ({@link #cellSource}), as the engine runs them when a cell of the column is set.
	 */
	private @Nullable String columnBinding;
	/** The source of the event handler being visited, or {@code null} outside one. */
	private @Nullable String source;
	/** Whether the handlers being visited are a grid's selected handlers. */
	private boolean selecting;

	/**
	 * Creates the visitor of a view.
	 *
	 * @param customer the customer; never {@code null}
	 * @param module the document's module; never {@code null}
	 * @param document the view's document; never {@code null}
	 * @param view the view; never {@code null}
	 * @param uxui the UX/UI the view is for; never {@code null}
	 */
	private AgentViewWidgets(@Nonnull CustomerImpl customer,
								@Nonnull ModuleImpl module,
								@Nonnull DocumentImpl document,
								@Nonnull ViewImpl view,
								@Nonnull String uxui) {
		super(customer, module, document, view, uxui);
		// a grid's default column widgets would be resolved against the related document's generated class
		useMetaData = false;
	}

	/**
	 * Reads a view's widgets.
	 *
	 * @param customer the customer; never {@code null}
	 * @param document the view's document; never {@code null}
	 * @param view the view; never {@code null}
	 * @param uxui the UX/UI the view is for; never {@code null}
	 * @return the view's widgets; never {@code null}
	 */
	static @Nonnull AgentViewWidgets of(@Nonnull Customer customer, @Nonnull Document document, @Nonnull View view, @Nonnull String uxui) {
		Module module = TaskBindings.moduleOf(customer, document);
		AgentViewWidgets result = new AgentViewWidgets((CustomerImpl) customer,
														(ModuleImpl) module,
														(DocumentImpl) document,
														(ViewImpl) view,
														uxui);
		result.visit();
		return result;
	}

	/**
	 * Returns the class (resource) names of the server actions that the event handlers of a widget run: a grid's
	 * selected handlers only for a {@code select}, as the engine runs them for nothing else.
	 *
	 * @param binding the widget's binding, or a list grid's query or model name; never {@code null}
	 * @param select {@code true} for a {@code select}, to include the grid's selected handlers
	 * @return the class names, in the view's order, the selected handlers' last; never {@code null}, empty when the
	 * 			widget has none or the view has no such widget
	 */
	@Nonnull List<String> serverActions(@Nonnull String binding, boolean select) {
		return withSelected(serverActions, selectedServerActions, binding, select);
	}

	/**
	 * Returns the source under which the handlers of a data grid or repeater column's input widget are filed, which
	 * {@link #serverActions} and {@link #unsupportedActions} take for the cells of that column: the engine runs the
	 * column widget's handlers when a cell is set. The {@code #} is in no binding, so the source is no widget's.
	 *
	 * @param grid the grid's binding; never {@code null}
	 * @param column the column's binding; never {@code null}
	 * @return the source; never {@code null}
	 */
	static @Nonnull String cellSource(@Nonnull String grid, @Nonnull String column) {
		return grid + '#' + column;
	}

	/**
	 * Returns the handler actions of a widget that the engine refuses as unsupported, each as a problem names it: a
	 * grid's selected handlers' only for a {@code select}, as the engine runs them for nothing else.
	 *
	 * @param binding the widget's binding, or a list grid's query or model name; never {@code null}
	 * @param select {@code true} for a {@code select}, to include the grid's selected handlers'
	 * @return the actions, such as {@code Download (a download action)}, in the view's order, the selected handlers'
	 * 			last; never {@code null}, empty when the widget has none
	 */
	@Nonnull List<String> unsupportedActions(@Nonnull String binding, boolean select) {
		return withSelected(unsupportedActions, selectedUnsupportedActions, binding, select);
	}

	/**
	 * Returns a widget's entries of a map by source, then, for a {@code select}, its entries of the matching map of
	 * selected handlers.
	 *
	 * @param all the entries of every handler but the selected ones, by source; never {@code null}
	 * @param selected the entries of the selected handlers, by source; never {@code null}
	 * @param binding the widget's binding, or a list grid's query or model name; never {@code null}
	 * @param select {@code true} for a {@code select}
	 * @return the entries; never {@code null}
	 */
	private static @Nonnull List<String> withSelected(@Nonnull Map<String, List<String>> all,
														@Nonnull Map<String, List<String>> selected,
														@Nonnull String binding,
														boolean select) {
		List<String> result = all.getOrDefault(binding, List.of());
		List<String> selectedEntries = select ? selected.get(binding) : null;
		if (selectedEntries != null) {
			result = new ArrayList<>(result);
			result.addAll(selectedEntries);
		}
		return result;
	}

	/**
	 * Returns whether the view's data grid of a binding is inline, so that adding a row does not zoom into it.
	 *
	 * @param binding the data grid's binding; never {@code null}
	 * @return {@code true} if an inline data grid has the binding
	 */
	boolean isInlineGrid(@Nonnull String binding) {
		return inlineGrids.contains(binding);
	}

	/**
	 * Returns the view's list grid of a query or model name.
	 *
	 * @param name the list grid's query or model name; never {@code null}
	 * @return the list grid, or {@code null} if the view has none of that name
	 */
	@Nullable ListGrid listGrid(@Nonnull String name) {
		return listGrids.get(name);
	}

	/**
	 * Returns whether an input widget outside data widgets has a binding, which a {@code set}, {@code get} or
	 * {@code find} can then use.
	 *
	 * @param binding the binding as the view declares it; never {@code null}
	 * @return {@code true} if the view has such a widget, whatever its conditions
	 */
	boolean isField(@Nonnull String binding) {
		return fields.contains(binding);
	}

	/**
	 * Returns whether a lookup outside data widgets has a binding, whose New an {@code add} and whose Edit a
	 * {@code zoomIn} can use.
	 *
	 * @param binding the association's binding; never {@code null}
	 * @return {@code true} if the view has such a lookup
	 */
	boolean isLookup(@Nonnull String binding) {
		return lookups.contains(binding);
	}

	/**
	 * Returns whether a label or progress bar outside data widgets shows a binding, which a {@code get} can read but
	 * nothing can set.
	 *
	 * @param binding the binding; never {@code null}
	 * @return {@code true} if the view has such a widget
	 */
	boolean isDisplay(@Nonnull String binding) {
		return displays.contains(binding);
	}

	/**
	 * Returns whether a {@code zoomIn} widget outside data widgets has a binding.
	 *
	 * @param binding the association's binding; never {@code null}
	 * @return {@code true} if the view has such a widget
	 */
	boolean isZoomIn(@Nonnull String binding) {
		return zoomIns.contains(binding);
	}

	/**
	 * Returns whether a data grid or repeater has a binding, which a {@code zoomIn}, {@code add}, {@code remove},
	 * {@code select} or {@code forEach} names.
	 *
	 * @param binding the collection's binding; never {@code null}
	 * @return {@code true} if the view has such a grid
	 */
	boolean isDataGrid(@Nonnull String binding) {
		return dataGrids.containsKey(binding);
	}

	/**
	 * Returns whether a data grid or repeater of a binding has a bound column of another, whose cells a {@code set}
	 * names.
	 *
	 * @param grid the grid's binding; never {@code null}
	 * @param column the column's binding, on the grid's element document; never {@code null}
	 * @return {@code true} if a grid of that binding has such a column
	 */
	boolean isColumn(@Nonnull String grid, @Nonnull String column) {
		Set<String> gridColumns = dataGrids.get(grid);
		return (gridColumns != null) && gridColumns.contains(column);
	}

	/**
	 * Returns the view's custom action of a class: the one the engine runs for an {@code action} statement.
	 *
	 * @param className the action's class (resource) name; never {@code null}
	 * @return the first such action, or {@code null} if the view declares none
	 */
	@Nullable Action customAction(@Nonnull String className) {
		for (Action action : view.getActions()) {
			if ((action.getImplicitName() == null) && className.equals(action.getResourceName())) {
				return action;
			}
		}
		return null;
	}

	/**
	 * Returns the view's built-in action of a kind.
	 *
	 * @param implicitName the built-in action, such as {@code Save}; never {@code null}
	 * @return the first such action, or {@code null} if the view declares none
	 */
	@Nullable Action implicitAction(@Nonnull String implicitName) {
		for (Action action : view.getActions()) {
			ImplicitActionName name = action.getImplicitName();
			if ((name != null) && implicitName.equals(name.name())) {
				return action;
			}
		}
		return null;
	}

	/**
	 * Notes a data grid, whose bound columns follow, and its binding if it is inline.
	 */
	@Override
	public void visitDataGrid(@Nonnull DataGrid grid, boolean parentVisible, boolean parentEnabled) {
		String binding = grid.getBinding();
		if (Boolean.TRUE.equals(grid.getInline())) {
			inlineGrids.add(binding);
		}
		columns = dataGrids.computeIfAbsent(binding, k -> new HashSet<>());
		gridBinding = binding;
	}

	/**
	 * Leaves a data grid.
	 */
	@Override
	public void visitedDataGrid(@Nonnull DataGrid grid, boolean parentVisible, boolean parentEnabled) {
		columns = null;
		gridBinding = null;
	}

	/**
	 * Notes a data repeater, whose bound columns follow.
	 */
	@Override
	public void visitDataRepeater(@Nonnull DataRepeater repeater, boolean parentVisible, boolean parentEnabled) {
		String binding = repeater.getBinding();
		columns = dataGrids.computeIfAbsent(binding, k -> new HashSet<>());
		gridBinding = binding;
	}

	/**
	 * Leaves a data repeater.
	 */
	@Override
	public void visitedDataRepeater(@Nonnull DataRepeater repeater, boolean parentVisible, boolean parentEnabled) {
		columns = null;
		gridBinding = null;
	}

	/**
	 * Notes a bound column of the data grid or repeater being visited.
	 */
	@Override
	public void visitDataGridBoundColumn(@Nonnull DataGridBoundColumn column, boolean parentVisible, boolean parentEnabled) {
		Set<String> gridColumns = columns;
		String binding = column.getBinding();
		if ((gridColumns != null) && (binding != null)) {
			gridColumns.add(binding);
		}
		columnBinding = binding;
	}

	/**
	 * Leaves a bound column of the data grid or repeater being visited.
	 */
	@Override
	public void visitedDataGridBoundColumn(@Nonnull DataGridBoundColumn column, boolean parentVisible, boolean parentEnabled) {
		columnBinding = null;
	}

	/**
	 * Notes a {@code zoomIn} widget outside data widgets.
	 */
	@Override
	public void visitZoomIn(@Nonnull ZoomIn zoomIn, boolean parentVisible, boolean parentEnabled) {
		String binding = zoomIn.getBinding();
		if ((columns == null) && (binding != null)) {
			zoomIns.add(binding);
		}
	}

	/**
	 * Notes a label's binding, unless the label is for a field.
	 */
	@Override
	public void visitLabel(@Nonnull Label label, boolean parentVisible, boolean parentEnabled) {
		if (label.getFor() == null) {
			display(label.getBinding());
		}
	}

	/**
	 * Notes a progress bar's binding.
	 */
	@Override
	public void visitProgressBar(@Nonnull ProgressBar progressBar, boolean parentVisible, boolean parentEnabled) {
		display(progressBar.getBinding());
	}

	/** Notes the check box's binding. */
	@Override
	public void visitCheckBox(@Nonnull CheckBox checkBox, boolean parentVisible, boolean parentEnabled) {
		field(checkBox);
	}

	/** Notes the check membership's binding. */
	@Override
	public void visitCheckMembership(@Nonnull CheckMembership membership, boolean parentVisible, boolean parentEnabled) {
		field(membership);
	}

	/** Notes the colour picker's binding. */
	@Override
	public void visitColourPicker(@Nonnull ColourPicker colour, boolean parentVisible, boolean parentEnabled) {
		field(colour);
	}

	/** Notes the combo's binding. */
	@Override
	public void visitCombo(@Nonnull Combo combo, boolean parentVisible, boolean parentEnabled) {
		field(combo);
	}

	/** Notes the content upload's binding. */
	@Override
	public void visitContent(@Nonnull ContentUpload content, boolean parentVisible, boolean parentEnabled) {
		field(content);
	}

	/** Notes the content signature's binding. */
	@Override
	public void visitContentSignature(@Nonnull ContentSignature signature, boolean parentVisible, boolean parentEnabled) {
		field(signature);
	}

	/** Notes the HTML editor's binding. */
	@Override
	public void visitHTML(@Nonnull HTML html, boolean parentVisible, boolean parentEnabled) {
		field(html);
	}

	/** Notes the list membership's binding. */
	@Override
	public void visitListMembership(@Nonnull ListMembership membership, boolean parentVisible, boolean parentEnabled) {
		field(membership);
	}

	/** Notes the comparison's binding. */
	@Override
	public void visitComparison(@Nonnull Comparison comparison, boolean parentVisible, boolean parentEnabled) {
		field(comparison);
	}

	/** Notes the lookup's binding, as a field and as a lookup. */
	@Override
	public void visitLookupDescription(@Nonnull LookupDescription lookup, boolean parentVisible, boolean parentEnabled) {
		String binding = field(lookup);
		if (binding != null) {
			lookups.add(binding);
		}
	}

	/** Notes the password's binding. */
	@Override
	public void visitPassword(@Nonnull Password password, boolean parentVisible, boolean parentEnabled) {
		field(password);
	}

	/** Notes the radio's binding. */
	@Override
	public void visitRadio(@Nonnull Radio radio, boolean parentVisible, boolean parentEnabled) {
		field(radio);
	}

	/** Notes the rich text editor's binding. */
	@Override
	public void visitRichText(@Nonnull RichText richText, boolean parentVisible, boolean parentEnabled) {
		field(richText);
	}

	/** Notes the slider's binding. */
	@Override
	public void visitSlider(@Nonnull Slider slider, boolean parentVisible, boolean parentEnabled) {
		field(slider);
	}

	/** Notes the spinner's binding. */
	@Override
	public void visitSpinner(@Nonnull Spinner spinner, boolean parentVisible, boolean parentEnabled) {
		field(spinner);
	}

	/** Notes the text area's binding. */
	@Override
	public void visitTextArea(@Nonnull TextArea text, boolean parentVisible, boolean parentEnabled) {
		field(text);
	}

	/** Notes the text field's binding. */
	@Override
	public void visitTextField(@Nonnull TextField text, boolean parentVisible, boolean parentEnabled) {
		field(text);
	}

	/** Notes the geometry's binding. */
	@Override
	public void visitGeometry(@Nonnull Geometry geometry, boolean parentVisible, boolean parentEnabled) {
		field(geometry);
	}

	/** Notes the geometry map's binding. */
	@Override
	public void visitGeometryMap(@Nonnull GeometryMap geometry, boolean parentVisible, boolean parentEnabled) {
		field(geometry);
	}

	/**
	 * Notes an input widget's binding as a field, outside data widgets, where a column's widget is the rule for its
	 * cells instead.
	 *
	 * @param widget the widget; never {@code null}
	 * @return the binding noted, or {@code null} for a widget in a data widget or with no binding
	 */
	private @Nullable String field(@Nonnull InputWidget widget) {
		String binding = widget.getBinding();
		if ((columns != null) || (binding == null)) {
			return null;
		}
		fields.add(binding);
		return binding;
	}

	/**
	 * Notes a binding a display widget outside data widgets shows.
	 *
	 * @param binding the binding, or {@code null} for a widget that shows none
	 */
	private void display(@Nullable String binding) {
		if ((columns == null) && (binding != null)) {
			displays.add(binding);
		}
	}

	/**
	 * Notes a list grid by its source.
	 */
	@Override
	public void visitListGrid(@Nonnull ListGrid grid, boolean parentVisible, boolean parentEnabled) {
		String name = grid.getSource();
		if (name != null) {
			listGrids.putIfAbsent(name, grid);
		}
	}

	/**
	 * Notes the source of the changed handlers being visited.
	 */
	@Override
	public void visitOnChangedEventHandler(@Nonnull Changeable changeable, boolean parentVisible, boolean parentEnabled) {
		handlersOf(changeable);
	}

	/**
	 * Notes the source of the focus handlers being visited.
	 */
	@Override
	public void visitOnFocusEventHandler(@Nonnull Focusable blurable, boolean parentVisible, boolean parentEnabled) {
		handlersOf(blurable);
	}

	/**
	 * Notes the source of the blur handlers being visited.
	 */
	@Override
	public void visitOnBlurEventHandler(@Nonnull Focusable blurable, boolean parentVisible, boolean parentEnabled) {
		handlersOf(blurable);
	}

	/**
	 * Notes the source of the added handlers being visited.
	 */
	@Override
	public void visitOnAddedEventHandler(@Nonnull Addable addable, boolean parentVisible, boolean parentEnabled) {
		handlersOf(addable);
	}

	/**
	 * Notes the source of the edited handlers being visited.
	 */
	@Override
	public void visitOnEditedEventHandler(@Nonnull Editable editable, boolean parentVisible, boolean parentEnabled) {
		handlersOf(editable);
	}

	/**
	 * Notes the source of the removed handlers being visited.
	 */
	@Override
	public void visitOnRemovedEventHandler(@Nonnull Removable removable, boolean parentVisible, boolean parentEnabled) {
		handlersOf(removable);
	}

	/**
	 * Notes the source of the selected handlers being visited.
	 */
	@Override
	public void visitOnSelectedEventHandler(@Nonnull Selectable selectable, boolean parentVisible, boolean parentEnabled) {
		handlersOf(selectable);
		selecting = true;
	}

	/**
	 * Notes the source of the picked handlers being visited.
	 */
	@Override
	public void visitOnPickedEventHandler(@Nonnull LookupDescription lookup, boolean parentVisible, boolean parentEnabled) {
		handlersOf(lookup);
	}

	/**
	 * Notes the source of the cleared handlers being visited.
	 */
	@Override
	public void visitOnClearedEventHandler(@Nonnull LookupDescription lookup, boolean parentVisible, boolean parentEnabled) {
		handlersOf(lookup);
	}

	/**
	 * Notes the class of a server action that the handlers being visited run, under their source; or, as the engine
	 * refuses it, a transfer action or a built-in action.
	 */
	@Override
	public void visitServerSideActionEventAction(@Nonnull ServerSideActionEventAction server, boolean parentVisible, boolean parentEnabled) {
		String name = source;
		if (name == null) {
			return;
		}
		String actionName = server.getActionName();
		// the view validator requires a handler's action to be declared in its view
		Action action = view.getAction(actionName);
		if (action == null) {
			return;
		}
		String unsupported = unsupported(actionName, action);
		if (unsupported != null) {
			(selecting ? selectedUnsupportedActions : unsupportedActions).computeIfAbsent(name, k -> new ArrayList<>()).add(unsupported);
		}
		else {
			(selecting ? selectedServerActions : serverActions).computeIfAbsent(name, k -> new ArrayList<>()).add(action.getResourceName());
		}
	}

	/**
	 * Names a handler's action that the engine refuses as unsupported, as a problem names it: a transfer action, or a
	 * built-in action (one with no class).
	 *
	 * @param actionName the action's name in the view; never {@code null}
	 * @param action the view's action; never {@code null}
	 * @return the action as a problem names it, such as {@code Exporting (a download action)}, or {@code null} for a
	 * 			server action with a class, which an agent may run
	 */
	private static @Nullable String unsupported(@Nonnull String actionName, @Nonnull Action action) {
		String kind = transferKind(action.getImplicitName());
		if (kind != null) {
			String article = (kind.charAt(0) == 'u') ? " (an " : " (a ";
			return actionName + article + kind + " action)";
		}
		return (action.getResourceName() == null) ? actionName + " (a built-in action)" : null;
	}

	/**
	 * Names the kind of a built-in action that moves a file or runs a report, which agents cannot run: the one rule the
	 * validator and the agent engine apply.
	 *
	 * @param implicitName the action's built-in kind, or {@code null} for a custom action
	 * @return the kind, as a refusal names it ({@code download}, {@code upload}, {@code BizPort export},
	 * 			{@code BizPort import}, {@code report} or {@code print}), or {@code null} for any other action
	 */
	public static @Nullable String transferKind(@Nullable ImplicitActionName implicitName) {
		if (implicitName == null) {
			return null;
		}
		return switch (implicitName) {
			case Download -> "download";
			case Upload -> "upload";
			case BizExport -> "BizPort export";
			case BizImport -> "BizPort import";
			case Report -> "report";
			case Print -> "print";
			default -> null;
		};
	}

	/**
	 * Notes the source whose handlers are being visited.
	 *
	 * @param eventSource the widget whose handlers are being visited; never {@code null}
	 */
	private void handlersOf(@Nonnull EventSource eventSource) {
		String grid = gridBinding;
		String column = columnBinding;
		source = ((grid != null) && (column != null)) ?
					cellSource(grid, column) :
					eventSource.getSource();
		selecting = false;
	}
}
