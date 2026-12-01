package org.skyve.impl.web.faces.models;

import java.util.ArrayList;
import java.util.Collections;
import java.util.Iterator;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;

import org.primefaces.model.DualListModel;
import org.skyve.CORE;
import org.skyve.domain.Bean;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.web.AbstractWebContext;
import org.skyve.impl.web.WebUtil;
import org.skyve.impl.web.faces.views.FacesView;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.document.Bizlet.DomainValue;
import org.skyve.metadata.model.document.Collection;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.document.DomainType;
import org.skyve.metadata.model.document.Relation;
import org.skyve.metadata.module.Module;
import org.skyve.persistence.Persistence;
import org.skyve.util.Binder;
import org.skyve.util.Binder.TargetMetaData;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.faces.FacesException;

/**
 * Deals with DomainValues in this model and uses scatter and gather methods to
 * effect changes in the domain model.
 * 
 * @author mike
 */
public class SkyveDualListModelMap extends TreeMap<String, DualListModel<DomainValue>> {
	private static final long serialVersionUID = -9080244378508878127L;

	private FacesView view;

	/**
	 * Creates a dual-list model map backed by the supplied Faces view.
	 */
	public SkyveDualListModelMap(@Nullable FacesView view) {
		this.view = view;
	}

	/**
	 * Override get() to lazily create and scatter a DualListModel.
	 * 
	 * @param key	The lookup description binding.
	 */
	@Override
	public @Nonnull DualListModel<DomainValue> get(@SuppressWarnings("null") @Nonnull Object key) {
		if (! containsKey(key)) {
			scatter((String) key);
		}

		return super.get(key);
	}

	/**
	 * Populate the source and target lists of the model with domain values and domain model values.
	 * 
	 * @param binding
	 */
	private void scatter(@Nonnull String binding) {
		try {
			if (view == null) {
				put(binding, new DualListModel<>(Collections.emptyList(), Collections.emptyList()));
				return;
			}
			BeanMapAdapter currentBean = view.getCurrentBean();
			if (currentBean == null) {
				put(binding, new DualListModel<>(Collections.emptyList(), Collections.emptyList()));
				return;
			}
			Bean bean = currentBean.getBean();
			if (bean == null) {
				put(binding, new DualListModel<>(Collections.emptyList(), Collections.emptyList()));
				return;
			}
			String bizModule = bean.getBizModule();
			String bizDocument = bean.getBizDocument();

			// Find the target metadata
			Customer customer = CORE.getUser().getCustomer();
			Module module = customer.getModule(bizModule);
			Document document = module.getDocument(customer, bizDocument);
			TargetMetaData targetMetaData = Binder.getMetaDataForBinding(customer, module, document, binding);
			Attribute targetAttribute = targetMetaData.getAttribute();
			Document targetDocument = targetMetaData.getDocument();

			if (targetAttribute != null) {
				// Find the owning bean (if we have a compound binding)
				Bean owningBean = bean;
				int lastDotIndex = binding.lastIndexOf('.');
				if (lastDotIndex > 0) {
					owningBean = (Bean) Binder.get(bean, binding.substring(0, lastDotIndex));
				}

				// Find the domain values for the list membership binding
				DomainType domainType = targetAttribute.getDomainType();
				List<DomainValue> source = ((DocumentImpl) targetDocument).getDomainValues((CustomerImpl) customer,
																							domainType, 
																							targetAttribute,
																							owningBean,
																							true);

				// If the domain value exists in the target collection, 
				// move it from the source to the target in the DualListModel
				List<DomainValue> target = new ArrayList<>(10);
				if ((targetAttribute instanceof Collection collection) && Boolean.TRUE.equals(collection.getOrdered())) {
					// an ordered membership shows its members in the collection's order
					moveMembersInOrder(bean, binding, source, target);
				}
				else {
					moveMembers(bean, binding, source, target);
				}

				// put in the new list model
				put(binding, new DualListModel<>(source, target));
			}
			else { // can't find metadata, put in an empty list
				put(binding, new DualListModel<>(Collections.emptyList(), Collections.emptyList()));
			}
		}
		catch (Exception e) {
			throw new FacesException("Could not scatter list membership " + binding, e);
		}
	}

	/**
	 * Moves the domain values of a collection's members from the source list to the target list, in the domain values'
	 * order.
	 *
	 * @param bean the bean that holds the collection; must not be {@code null}
	 * @param binding the collection's binding; must not be {@code null}
	 * @param source the domain values not yet chosen, which loses each member's value; must not be {@code null}
	 * @param target the chosen domain values, which gains each member's value; must not be {@code null}
	 */
	private static void moveMembers(@Nonnull Bean bean,
									@Nonnull String binding,
									@Nonnull List<DomainValue> source,
									@Nonnull List<DomainValue> target) {
		Iterator<DomainValue> i = source.iterator();
		while (i.hasNext()) {
			DomainValue domainValue = i.next();
			Bean element = Binder.getElementInCollection(bean, binding, domainValue.getCode());
			if (element != null) {
				i.remove();
				target.add(domainValue);
			}
		}
	}

	/**
	 * Moves the domain values of an ordered collection's members from the source list to the target list, in the
	 * collection's order.
	 *
	 * <p>Complexity: O(e * s), where e is the number of members and s the number of domain values.
	 *
	 * @param bean the bean that holds the collection; must not be {@code null}
	 * @param binding the collection's binding; must not be {@code null}
	 * @param source the domain values not yet chosen, which loses each member's value; must not be {@code null}
	 * @param target the chosen domain values, which gains each member's value in order; must not be {@code null}
	 */
	private static void moveMembersInOrder(@Nonnull Bean bean,
											@Nonnull String binding,
											@Nonnull List<DomainValue> source,
											@Nonnull List<DomainValue> target) {
		@SuppressWarnings("unchecked")
		List<Bean> elements = (List<Bean>) Binder.get(bean, binding);
		if (elements == null) {
			return;
		}
		for (Bean element : elements) {
			Iterator<DomainValue> i = source.iterator();
			while (i.hasNext()) {
				DomainValue domainValue = i.next();
				if (domainValue.getCode().equals(element.getBizId())) {
					i.remove();
					target.add(domainValue);
					break;
				}
			}
		}
	}

	/**
	 * Effect the changes required to keep the model lists and the domain model collection in sync.
	 */
	@SuppressWarnings("java:S3776") // Complexity OK
	public void gather() {
		if (view == null) {
			return;
		}
		BeanMapAdapter currentBean = view.getCurrentBean();
		if (currentBean == null) {
			return;
		}
		Bean bean = currentBean.getBean();
		if (bean == null) {
			return;
		}
		Persistence p = CORE.getPersistence();
		Customer c = p.getUser().getCustomer();
		Module m = c.getModule(bean.getBizModule());
		Document d = m.getDocument(c, bean.getBizDocument());
		
		Iterator<Map.Entry<String, DualListModel<DomainValue>>> i = entrySet().iterator();
		while (i.hasNext()) {
			Map.Entry<String, DualListModel<DomainValue>> entry = i.next();
			String binding = entry.getKey();
			DualListModel<DomainValue> model = entry.getValue();
			try {
				@SuppressWarnings("unchecked")
				List<Bean> list = (List<Bean>) Binder.get(bean, binding);
				// list could be null if we have a list membership that is bound to a compound binding...
				// eg <listMembership binding="foo.bars" />
				// Now, if foo is made null by another control - maybe a combo empty value is chosen then
				// 1) foo is null
				// 2) foo.bars yields null and we don't need to apply any processing
				if (list != null) {
					TargetMetaData tmd = Binder.getMetaDataForBinding(c, m, d, binding);
					Relation r = (Relation) tmd.getAttribute();
					if (r == null) { // should never happen
						throw new MetaDataException(binding + " does not point to a relation");
					}
					Document rd = BindUtil.getRelatedDocument(c, m, tmd.getDocument(), r);

					// process the existing beans applying the changes and ordering from the model target
					int newIndex = 0;
					for (DomainValue domainValue : model.getTarget()) {
						String thisBizId = domainValue.getCode();
						Bean thisBean = BindUtil.getElementInCollection(list, thisBizId);
						if (thisBean == null) { // DNE in list
							AbstractWebContext webContext = view.getWebContext();
							if (webContext == null) { // the current bean comes from the web context
								throw new IllegalStateException("Cannot gather list membership " + binding + " as the FacesView has no web context");
							}
							thisBean = WebUtil.findReferencedBean(rd, thisBizId, p, bean, webContext);
							list.add(newIndex, thisBean);
						}
						else { // found in list
							// Only move the bean in the collection if required
							// NB We do this conditionally so we don't upset hibernate collection dirtiness
							if (list.indexOf(thisBean) != newIndex) {
								list.remove(thisBean);
								list.add(newIndex, thisBean);
							}
						}
						newIndex++;
					}
					// delete any left over beans in the list as these were not present in the model target
					while (list.size() > newIndex) {
						list.remove(newIndex);
					}

					// Order the list if required
					BindUtil.orderByMetaData(bean, binding);
					// Ensure that a new model is recreated with the correct sorting & domain values etc
					i.remove();
				}
			}
			catch (Exception e) {
				throw new FacesException("Could not gather list membership " + binding, e);
			}
		}
	}
}
