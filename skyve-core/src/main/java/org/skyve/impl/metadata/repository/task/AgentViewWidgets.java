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
import org.skyve.impl.metadata.view.widget.bound.input.LookupDescription;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataGrid;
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
 * event handlers run, by the widget's binding (a list grid's by its query or model name), the inline data grids, and the
 * list grids. Read once per view by a view visitor that resolves nothing against generated classes, so that it works in
 * {@code generateDomain} before the domain compiles.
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
	/** The bindings of the view's inline data grids. */
	private final @Nonnull Set<String> inlineGrids = new HashSet<>();
	/** The view's list grids, by their source (query or model name). */
	private final @Nonnull Map<String, ListGrid> listGrids = new HashMap<>();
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
		List<String> result = serverActions.getOrDefault(binding, List.of());
		List<String> selected = select ? selectedServerActions.get(binding) : null;
		if (selected != null) {
			result = new ArrayList<>(result);
			result.addAll(selected);
		}
		return result;
	}

	/**
	 * Returns the handler actions of a widget that the engine refuses as unsupported, each as a problem names it.
	 *
	 * @param binding the widget's binding, or a list grid's query or model name; never {@code null}
	 * @return the actions, such as {@code Download (a download action)}, in the view's order; never {@code null}, empty
	 * 			when the widget has none
	 */
	@Nonnull List<String> unsupportedActions(@Nonnull String binding) {
		List<String> result = unsupportedActions.get(binding);
		return (result == null) ? List.of() : result;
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
	 * Notes an inline data grid's binding.
	 */
	@Override
	public void visitDataGrid(@Nonnull DataGrid grid, boolean parentVisible, boolean parentEnabled) {
		if (Boolean.TRUE.equals(grid.getInline())) {
			inlineGrids.add(grid.getBinding());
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
		if (name != null) {
			String actionName = server.getActionName();
			// the view validator requires a handler's action to be declared in its view
			Action action = view.getAction(actionName);
			if (action != null) {
				String kind = transferKind(action.getImplicitName());
				String className = action.getResourceName();
				if (kind != null) {
					String article = (kind.charAt(0) == 'u') ? " (an " : " (a ";
					unsupportedActions.computeIfAbsent(name, k -> new ArrayList<>()).add(actionName + article + kind + " action)");
				}
				else if (className == null) {
					unsupportedActions.computeIfAbsent(name, k -> new ArrayList<>()).add(actionName + " (a built-in action)");
				}
				else {
					(selecting ? selectedServerActions : serverActions).computeIfAbsent(name, k -> new ArrayList<>()).add(className);
				}
			}
		}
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
		source = eventSource.getSource();
		selecting = false;
	}
}
