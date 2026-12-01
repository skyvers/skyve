package org.skyve.impl.metadata.view.component;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.metadata.module.ModuleImpl;
import org.skyve.impl.metadata.repository.PropertyMapAdapter;
import org.skyve.impl.metadata.view.ViewImpl;
import org.skyve.impl.metadata.view.widget.bound.AbstractBound;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.metadata.DecoratedMetaData;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.NamedMetaData;
import org.skyve.metadata.model.document.Association;
import org.skyve.metadata.view.Invisible;
import org.skyve.util.Binder.TargetMetaData;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.xml.bind.annotation.XmlAttribute;
import jakarta.xml.bind.annotation.XmlElement;
import jakarta.xml.bind.annotation.XmlElementWrapper;
import jakarta.xml.bind.annotation.XmlRootElement;
import jakarta.xml.bind.annotation.XmlTransient;
import jakarta.xml.bind.annotation.XmlType;
import jakarta.xml.bind.annotation.adapters.XmlJavaTypeAdapter;

/**
 * Implements a component.
 * A component can refer to another named view 
 * directly via a view name, a document name and view name, or a module name, document name and view name or
 * indirectly via a binding (can be compound)
 * A component can refer to a part of a view via a widgetId.
 *
 * <p>A component is expanded into the view that contains it, and the conditions in the component view
 * are evaluated there, against the containing view's bean.
 * Every condition in a component view must therefore be one its containing view can evaluate,
 * whether or not the component has a binding:
 * <ul>
 * <li>A condition name is never changed by the binding. It must exist on the containing view's document,
 * under the same name or through the component's condition mappings (see {@link #getConditions()}).
 * <li>An inline condition expression must be valid, and yield a boolean, for the containing view's document.
 * When the component has a binding, the references to the bean in the expression are prefixed with it first,
 * as the widget bindings in the component are - {@code {el:bean.flag}} becomes {@code {el:bean.startup.flag}};
 * when it has none, the expression is used as written.
 * An expression that has a condition mapping takes what it is mapped to instead.
 * </ul>
 * A component view that is used from several views has to satisfy this for each of them.
 *
 * <p>The action names in a component view are mapped separately (see {@link #getActions()}).
 * The rewriting is done by {@link ComponentViewVisitor} and the result is checked when the containing view is validated.
 *
 * <p>Note that equals and hash code are left as default - ie based on heap memory location.
 * This component is potentially used as a key in ComponentFragments (a concurrent WeakHashMap) on ViewImpl.
 * When the ViewImpl containing this component is evicted from the repository cache (in dev mode),
 * a new component is reloaded and the WeakHashMap entry in the component's target ViewImpl will be garbage collected.
 * If the target view is evicted from the repository cache, the ComponentFragments (ie the entire WeakHashMap) will go.
 *
 * @author mike
 */
@XmlRootElement(namespace = XMLMetaData.VIEW_NAMESPACE)
@XmlType(namespace = XMLMetaData.VIEW_NAMESPACE,
			propOrder = {"moduleName", 
							"documentName", 
							"name",
							"widgetId",
							"actions",
							"conditions",
							"properties"})
public class Component extends AbstractBound implements NamedMetaData, DecoratedMetaData, Invisible {
	private static final long serialVersionUID = 7882200042806155928L;

	private String moduleName;
	private String documentName;
	private String name;
	private String widgetId;

	private String invisibleCondition;
	private String visibleCondition;
	
	@XmlElement(namespace = XMLMetaData.VIEW_NAMESPACE)
	@XmlJavaTypeAdapter(PropertyMapAdapter.class)
	private Map<String, String> properties = new LinkedHashMap<>();

	@XmlElementWrapper(name = "actions", namespace = XMLMetaData.VIEW_NAMESPACE)
	@XmlElement(name = "action", namespace = XMLMetaData.VIEW_NAMESPACE)
	private List<ComponentTranslation> actions = new ArrayList<>();

	@XmlElementWrapper(name = "conditions", namespace = XMLMetaData.VIEW_NAMESPACE)
	@XmlElement(name = "condition", namespace = XMLMetaData.VIEW_NAMESPACE)
	private List<ComponentTranslation> conditions = new ArrayList<>();

	public @Nullable String getModuleName() {
		return moduleName;
	}

	@XmlAttribute(name = "module", required = false)
	public void setModuleName(@Nullable String moduleName) {
		this.moduleName = moduleName;
	}

	public @Nullable String getDocumentName() {
		return documentName;
	}

	@XmlAttribute(name = "document", required = false)
	public void setDocumentName(@Nullable String documentName) {
		this.documentName = documentName;
	}

	@Override
	public @Nullable String getName() {
		return name;
	}

	@XmlAttribute(name = "name")
	public void setName(@Nullable String name) {
		this.name = name;
	}

	public @Nullable String getWidgetId() {
		return widgetId;
	}

	@XmlAttribute(name = "widgetId")
	public void setWidgetId(@Nullable String widgetId) {
		this.widgetId = widgetId;
	}

	/**
	 * Returns the derived {@code invisible} condition that renderers and other consumers read.
	 *
	 * @return the {@code invisible} attribute as authored, or else the negation of the authored
	 * 			{@code visible} attribute; {@code null} when neither was authored
	 */
	@Override
	@XmlTransient
	public @Nullable String getInvisibleCondition() {
		return (invisibleCondition != null) ? invisibleCondition : BindUtil.negateCondition(visibleCondition);
	}

	/**
	 * Sets the {@code invisible} attribute as authored.
	 *
	 * <p>Side effects: clears any authored {@code visible} attribute.
	 *
	 * @param invisibleCondition a condition name, an inline condition expression or a boolean literal; may be {@code null}
	 */
	@Override
	@XmlAttribute(name = "invisible")
	public void setXmlInvisibleCondition(@Nullable String invisibleCondition) {
		this.invisibleCondition = UtilImpl.processStringValue(invisibleCondition);
		this.visibleCondition = null;
	}

	/**
	 * Returns the {@code invisible} attribute as authored.
	 *
	 * @return the authored condition, or {@code null} when {@code visible} or neither was authored
	 */
	@Override
	public @Nullable String getXmlInvisibleCondition() {
		return invisibleCondition;
	}

	/**
	 * Returns the {@code visible} attribute as authored.
	 *
	 * @return the authored condition, or {@code null} when {@code invisible} or neither was authored
	 */
	@Override
	public @Nullable String getXmlVisibleCondition() {
		return visibleCondition;
	}

	/**
	 * Sets the {@code visible} attribute as authored.
	 *
	 * <p>Side effects: clears any authored {@code invisible} attribute, so that
	 * {@link #getInvisibleCondition()} returns the negation of this condition.
	 *
	 * @param visibleCondition a condition name, an inline condition expression or a boolean literal; may be {@code null}
	 */
	@Override
	@XmlAttribute(name = "visible")
	public void setXmlVisibleCondition(@Nullable String visibleCondition) {
		this.visibleCondition = UtilImpl.processStringValue(visibleCondition);
		this.invisibleCondition = null;
	}

	@Override
	public @Nonnull Map<String, String> getProperties() {
		return properties;
	}

	/**
	 * Returns the action mappings, authored as {@code <actions><action/></actions>}.
	 *
	 * <p>Each maps an action name used in the component view to the action name to use in the containing view.
	 * An action name without a mapping is used unchanged.
	 *
	 * @return the mutable list of action mappings; never {@code null}
	 */
	public @Nonnull List<ComponentTranslation> getActions() {
		return actions;
	}

	/**
	 * Returns the condition mappings, authored as {@code <conditions><condition/></conditions>}.
	 *
	 * <p>Each maps a condition used in the component view - a condition name, or an inline condition
	 * expression exactly as it is written there - to the condition to use in the containing view,
	 * which may be a condition name or an inline condition expression of the containing view's document.
	 * The opposite sense follows the mapping: mapping {@code foo} also maps {@code notFoo}.
	 * A condition without a mapping is used unchanged, apart from an inline expression taking the binding prefix.
	 *
	 * @return the mutable list of condition mappings; never {@code null}
	 */
	public @Nonnull List<ComponentTranslation> getConditions() {
		return conditions;
	}

	// target module/document/view that this component points at
	private String targetModule;
	private String targetDocument;
	private String targetView;
	
	public @Nonnull ViewImpl getFragment(@Nonnull CustomerImpl customer, @Nonnull String uxui) {
		ModuleImpl m = (ModuleImpl) customer.getModule(targetModule);
		DocumentImpl d = (DocumentImpl) m.getDocument(customer, targetDocument);
		ViewImpl v = (ViewImpl) d.getView(uxui, customer, targetView);

		// Ensure views are always a cloned fragment.
		// NB You might think that something like  
		// if ((getBinding() == null) && (widgetId == null) && names.isEmpty()) {
		//	return v;
		// }
		// would be good to reduce cloning overhead,
		// but consider where a component has a binding to a view that has a named component.
		// The named component will have the outer components binding prefix added to it by side-effect
		// unless a fragment for that particular usage is created.
		return v.getFragment(customer, m, d, uxui, this);
	}

	@SuppressWarnings("java:S3776") // Complexity OK
	public void link(@Nullable String uxui, @Nonnull CustomerImpl customer, @Nonnull ModuleImpl owningModule, @Nonnull DocumentImpl owningDocument, @Nullable String viewName) {
		String binding = getBinding();
		ModuleImpl m = null;
		DocumentImpl d = null;
		if (binding != null) {
			try {
				TargetMetaData targetMetaData = BindUtil.getMetaDataForBinding(customer, owningModule, owningDocument, binding);
				Association a = (Association) targetMetaData.getAttribute();
				if (a == null) { // should never be
					throw new MetaDataException(binding + " doesn't point to an association");
				}
				d = (DocumentImpl) BindUtil.getRelatedDocument(customer, owningModule, targetMetaData.getDocument(), a);
				m = (ModuleImpl) customer.getModule(d.getOwningModuleName());
			}
			catch (Exception e) {
				throw new MetaDataException("Component" + ((name != null) ? " named " + name : "") +
												" with binding " + binding + " in view " + viewName + " for document " +
												owningModule.getName() + '.' + owningDocument.getName() +
												" for uxui " + uxui + " has an invalid binding.",
												e);
			}
		}
		else {
			if (moduleName != null) {
				m = (ModuleImpl) customer.getModule(moduleName);
			}
			else {
				m = owningModule;
			}
			if (documentName != null) {
				d = (DocumentImpl) m.getDocument(customer, documentName);
			}
			else {
				d = owningDocument;
			}
		}
		
		targetModule = m.getName();
		targetDocument = d.getName();
		targetView = (name == null) ? viewName : name;
		
		try {
			d.getView(uxui, customer, targetView);
		}
		catch (MetaDataException e) {
			throw new MetaDataException("Component named " + name + " in view " + viewName + " for document " +
											owningModule.getName() + '.' + owningDocument.getName() +
											" for uxui " + uxui + " does not reference a valid view " +
											((name == null) ? viewName : name) + " in document " + m.getName() + '.' + d.getName(),
											e);
		}
	}
}
