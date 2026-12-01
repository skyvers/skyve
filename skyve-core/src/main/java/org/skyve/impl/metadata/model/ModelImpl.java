package org.skyve.impl.metadata.model;

import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Set;
import java.util.TreeSet;

import org.skyve.CORE;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.metadata.AbstractMetaDataMap;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Dynamic;
import org.skyve.metadata.model.Extends;
import org.skyve.metadata.model.Model;
import org.skyve.metadata.model.Persistent;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.document.Interface;
import org.skyve.metadata.model.document.Relation;
import org.skyve.metadata.module.Module;

import com.google.common.base.MoreObjects;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Abstract base for all runtime model implementations (documents, reports, charts).
 *
 * <p>Maintains the ordered list of attributes, the set of implemented interfaces,
 * and the persistence descriptor for the model.  Provides resolvers for inherited
 * attributes, candidate keys, dynamic attributes, and related documents.
 *
 * <p>Threading: not thread-safe.  Instances are populated during metadata loading
 * and are read-only once placed in the repository cache.
 *
 * @see org.skyve.metadata.model.Model
 * @see org.skyve.impl.metadata.AbstractMetaDataMap
 */
public abstract class ModelImpl extends AbstractMetaDataMap implements Model {
	private static final long serialVersionUID = -9075615768687125545L;

	private String owningModuleName;

	/**
	 * The list of interfaces for this model in the order they are added.
	 */
	private List<Interface> interfaces = new ArrayList<>();
	/**
	 * The list of attributes for this model in the order they are added.
	 */
	private List<Attribute> attributes = new ArrayList<>();
	private String singularAlias;
	private Persistent persistent;
	private Dynamic dynamic;
	private Boolean hasDynamic = null;
	private Extends inherits;
	private boolean abstractClass;
	private String pluralAlias;
	private String icon16x16RelativeFileName;
	private String icon32x32RelativeFileName;
	private String iconStyleClass;
	private boolean audited = true;
	private String name;
	private String description;

	@Override
	public @Nonnull String getOwningModuleName() {
		return owningModuleName;
	}

	public void setOwningModuleName(@Nonnull String owningModuleName) {
		this.owningModuleName = owningModuleName;
	}

	@Override
	public @Nullable Attribute getAttribute(@SuppressWarnings("hiding") @Nonnull String name) {
		return (Attribute) getMetaData(name);
	}

	public void putAttribute(@Nonnull Attribute attribute) {
		putMetaData(attribute.getName(), attribute);
		attributes.add(attribute);
	}

	public void putInterface(@Nonnull Interface i) {
		interfaces.add(i);
	}

	@Override
	public @Nonnull List<Interface> getInterfaces() {
		return Collections.unmodifiableList(interfaces);
	}

	@Override
	public @Nonnull List<? extends Attribute> getAttributes() {
		return Collections.unmodifiableList(attributes);
	}
	
	@Override
	public @Nonnull List<? extends Attribute> getAllAttributes(@Nonnull Customer customer) {
		List<Attribute> result = new ArrayList<>(attributes);
		Extends currentInherits = inherits;
		if (currentInherits != null) {
			String currentModuleName = getOwningModuleName();
			while (currentInherits != null) {
				Module module = customer.getModule(currentModuleName);
				Document baseDocument = module.getDocument(customer, currentInherits.getDocumentName());
				result.addAll(baseDocument.getAttributes());
				currentInherits = baseDocument.getExtends();
				currentModuleName = baseDocument.getOwningModuleName();
			}
		}
		
		return Collections.unmodifiableList(result);
	}

	@Override
	public @Nullable Attribute getPolymorphicAttribute(@Nonnull Customer customer, @SuppressWarnings("hiding") @Nonnull String name) {
		Attribute result = getAttribute(name);
		if (result == null) {
			Extends currentInherits = inherits;
			if (currentInherits != null) {
				String currentModuleName = getOwningModuleName();
				while ((result == null) && (currentInherits != null)) {
					Module module = customer.getModule(currentModuleName);
					Document baseDocument = module.getDocument(customer, currentInherits.getDocumentName());
					result = baseDocument.getAttribute(name);
					currentInherits = baseDocument.getExtends();
					currentModuleName = baseDocument.getOwningModuleName();
				}
			}
		}
		return result;
	}
	
	@Override
	public @Nonnull String getPluralAlias() {
		return pluralAlias;
	}

	public void setPluralAlias(@Nonnull String pluralAlias) {
		this.pluralAlias = pluralAlias;
	}

	@Override
	public @Nonnull String getSingularAlias() {
		return singularAlias;
	}

	public void setSingularAlias(@Nonnull String singularAlias) {
		this.singularAlias = singularAlias;
	}

	@Override
	public @Nullable String getIcon16x16RelativeFileName() {
		return icon16x16RelativeFileName;
	}

	public void setIcon16x16RelativeFileName(@Nullable String icon16x16RelativeFileName) {
		this.icon16x16RelativeFileName = icon16x16RelativeFileName;
	}

	@Override
	public @Nullable String getIconStyleClass() {
		return iconStyleClass;
	}

	public void setIconStyleClass(@Nullable String iconStyleClass) {
		this.iconStyleClass = iconStyleClass;
	}

	@Override
	public @Nullable String getIcon32x32RelativeFileName() {
		return icon32x32RelativeFileName;
	}

	public void setIcon32x32RelativeFileName(@Nullable String icon32x32RelativeFileName) {
		this.icon32x32RelativeFileName = icon32x32RelativeFileName;
	}

	@Override
	public boolean isDynamic() {
		return (dynamic != null);
	}

	@Override
	public @Nullable Dynamic getDynamism() {
		return dynamic;
	}
	
	public void setDynamism(@Nullable Dynamic dynamic) {
		this.dynamic = dynamic;
	}
	
	@Override
	public boolean hasDynamic() {
		if (hasDynamic == null) {
			determineHasDynamic(new TreeSet<>());
		}

		return hasDynamic.booleanValue();
	}
	
	public void clearHasDynamic() {
		hasDynamic = null;
	}
	
	@SuppressWarnings("java:S3776") // Complexity OK
	private void determineHasDynamic(@Nonnull Set<String> modoc) {
		Customer c = CORE.getCustomer();
		String omn = getOwningModuleName();
		modoc.add(omn + "." + getName());

		if (isDynamic()) {
			hasDynamic = Boolean.TRUE;
			return;
		}

		Module m = c.getModule(omn);
		for (Attribute a : getAllAttributes(c)) {
			if (BindUtil.isDynamic(c, m, a)) {
				hasDynamic = Boolean.TRUE;
				return;
			}
			if (a instanceof Relation relation) {
				String dn = relation.getDocumentName();
				ModelImpl rd = (ModelImpl) m.getDocument(c, dn);
				if (modoc.add(rd.getOwningModuleName() + "." + dn)) {
					if (rd.hasDynamic == null) {
						rd.determineHasDynamic(modoc);
					}
					if (rd.hasDynamic.booleanValue()) {
						hasDynamic = Boolean.TRUE;
						return;
					}
				}
			}
		}

		hasDynamic = Boolean.FALSE;
	}
	
	@Override
	public boolean isAudited() {
		return audited;
	}

	public void setAudited(boolean audited) {
		this.audited = audited;
	}

	@Override
	public @Nonnull String getName() {
		return name;
	}

	public void setName(@Nonnull String name) {
		this.name = name;
	}

	@Override
	public @Nullable String getDescription() {
		return description;
	}

	public void setDescription(@Nullable String description) {
		this.description = description;
	}

	@Override
	public @Nullable Persistent getPersistent() {
		return persistent;
	}

	public void setPersistent(@Nullable Persistent persistent) {
		this.persistent = persistent;
	}

	@Override
	public @Nullable Extends getExtends() {
		return inherits;
	}

	public void setExtends(@Nullable Extends inherits) {
		this.inherits = inherits;
	}

	@Override
	public boolean isAbstract() {
		return abstractClass;
	}

	public void setAbstract(boolean abstractClass) {
		this.abstractClass = abstractClass;
	}
	
    @Override
    public @Nonnull String toString() {

        return MoreObjects.toStringHelper(this)
                          .add("name", name)
                          .toString();
    }
}
