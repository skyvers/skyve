package org.skyve.impl.persistence;

import java.util.ArrayList;
import java.util.Date;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;
import java.util.TreeSet;

import org.skyve.domain.Bean;
import org.skyve.domain.DynamicPersistentBean;
import org.skyve.domain.PersistentBean;
import org.skyve.domain.messages.DomainException;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.ReferentialConstraintViolationException;
import org.skyve.domain.messages.SkyveException;
import org.skyve.domain.messages.ValidationException;
import org.skyve.domain.types.OptimisticLock;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.metadata.model.document.field.Enumeration;
import org.skyve.impl.metadata.model.document.field.Field;
import org.skyve.impl.util.UUIDv7;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.ValidationUtil;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.model.document.Association;
import org.skyve.metadata.model.document.Association.AssociationType;
import org.skyve.metadata.model.document.Bizlet;
import org.skyve.metadata.model.document.Collection.CollectionType;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.document.Reference;
import org.skyve.metadata.model.document.Reference.ReferenceType;
import org.skyve.metadata.model.document.Relation;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.User;
import org.skyve.metadata.view.model.list.RDBMSDynamicPersistenceListModel;
import org.skyve.persistence.DynamicPersistence;
import org.skyve.persistence.Persistence;
import org.skyve.persistence.SQL;
import org.skyve.util.BeanVisitor;
import org.skyve.util.JSON;
import org.skyve.util.logging.Category;
import org.slf4j.Logger;
import org.skyve.util.logging.SkyveLoggerFactory;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

// TODO Need to replicate HibernateListener functions for dynamic beans
// TODO Need to treat bizVersion and bizLock which requires change detection in DynamicBean.
// The idea here is to completely persist all beans reachable, no matter the relationship.
/**
 * RDBMS-backed {@link org.skyve.persistence.DynamicPersistence} implementation
 * that persists dynamic entity instances as JSON in a designated dynamic-entity table.
 */
public class RDBMSDynamicPersistence implements DynamicPersistence {
	private static final long serialVersionUID = -6445760028486705253L;

	private static final Logger LOGGER = SkyveLoggerFactory.getLogger(RDBMSDynamicPersistence.class);
	private static final Logger BIZLET_LOGGER = Category.BIZLET.logger();

	private static final Integer NEW_VERSION = Integer.valueOf(0);

	protected Persistence persistence;
	
	// Cache that points to each DynamicBean ever populated.
	// This cache is not concerned with dynamic static beans as hibernate caching controls them.
	// There is no merge function implemented. It is expected that an existing persisted instance was gotten from populate()
	// and any non-persistent instances saved will be put into the cache.
	private final Map<String, DynamicPersistentBean> dynamicFirstLevelCache = new TreeMap<>();
	
	// Note that these 2 cannot be static as it is technically possible that they are overridden per customer
	private String dynamicEntityPersistentIdentifier;
	private String dynamicRelationPersistentIdentifier;

	/**
	 * Binds this dynamic persistence instance to its owning relational persistence context.
	 *
	 * <p>Threading: the supplied persistence is expected to be request- or transaction-confined.
	 * This implementation stores the reference and reuses its user context, connection, and SQL services.
	 *
	 * @param persistence the parent persistence that owns the JDBC connection and user context
	 */
	@Override
	public void postConstruct(@SuppressWarnings("hiding") @Nonnull Persistence persistence) {
		// Note that the persistence instance here has not had a user assigned
		this.persistence = persistence;
	}

	/**
	 * Lazily resolves and caches persistent table identifiers for dynamic entity and relation storage.
	 *
	 * @param c the customer used to resolve dynamic persistent metadata
	 */
	private void populatePersistentIdentifiersIfNecessary(@Nonnull Customer c) {
		if (dynamicEntityPersistentIdentifier == null) {
			dynamicEntityPersistentIdentifier = RDBMSDynamicPersistenceListModel.getDynamicEntityPersistent(c).getPersistentIdentifier();
			dynamicRelationPersistentIdentifier = RDBMSDynamicPersistenceListModel.getDynamicRelationPersistent(c).getPersistentIdentifier();
		}
	}
	
	/**
	 * Persists the dynamic portion of the supplied bean graph into the dynamic entity tables.
	 *
	 * <p>Side effects: deletes previously stored dynamic rows reachable from the bean, walks the bean graph,
	 * writes JSON field payloads and dynamic relations, and refreshes the first-level dynamic cache.
	 *
	 * @param bean the root bean whose dynamic state should be flushed
	 */
	@Override
	@SuppressWarnings("java:S3776") // Complexity OK
	public void persist(@Nonnull PersistentBean bean) {
		Customer c = persistence.getUser().getCustomer();
		populatePersistentIdentifiersIfNecessary(c);
		Module m = c.getModule(bean.getBizModule());
		Document d = m.getDocument(c, bean.getBizDocument());
		
		// Do this even if bean is transient as there might be some persistent part in the graph somewhere
		delete(c, d, bean, true);

		new BeanVisitor(false, false) {
			/**
			 * Applies dynamic cascade rules while visiting each bean in the object graph.
			 *
			 * @param binding the dot binding path to the visited bean from the root bean
			 * @param visitedDocument the document metadata for the visited bean
			 * @param owningDocument the owning document metadata for the relation traversal step
			 * @param owningRelation the relation used to reach the visited bean
			 * @param visitedBean the current bean being visited
			 * @return {@code true} to continue traversal
			 * @throws Exception if traversal or persistence preparation fails
			 */
			@Override
			protected boolean accept(@Nonnull String binding,
										@Nonnull Document visitedDocument,
										@Nullable Document owningDocument,
										@Nullable Relation owningRelation,
										@Nonnull Bean visitedBean)
			throws Exception {
//System.out.println("Visit " + binding + " = " + visitedBean.getBizId() + " / " + visitedBean.getClass());
				// Use our own cascade rules for dynamic beans
				if (visitedDocument.isDynamic()) {
					// Persist persistent documents
					if (visitedDocument.isPersistable()) {
						persistOne(c, visitedDocument, (PersistentBean) visitedBean);
					}
					else {
						// Persist persistent embedded associations as its own DynamicEntity
						if ((owningRelation instanceof Association association) &&
								owningRelation.isPersistent() &&
								(association.getType() == AssociationType.embedded)) {
							persistOne(c, visitedDocument, (PersistentBean) visitedBean);
						}
					}
				}
				// Follow hibernate's lead and persist only persistent beans.
				else if (visitedDocument.hasDynamic()) {
					// Persist if hibernate has it persisted
					if (visitedBean.isPersisted()) {
						persistOne(c, visitedDocument, (PersistentBean) visitedBean);
					}
					else {
						// Persist persistent embedded associations as its own DynamicEntity if the owner is persisted
						if ((owningRelation instanceof Association association) && 
								owningRelation.isPersistent() && 
								(association.getType() == AssociationType.embedded)) {
							// Get the owning bean
							Bean owningBean = null;
							int lastDotIndex = binding.lastIndexOf('.');
							if (lastDotIndex > 0) {
								owningBean = (Bean) BindUtil.get(bean, binding.substring(0, lastDotIndex));
							}
							else {
								owningBean = bean;
							}
							// If the owningBean is persisted then the embedded object has been persisted also
							if ((owningBean != null) && owningBean.isPersisted()) {
								persistOne(c, visitedDocument, (PersistentBean) visitedBean);
							}
						}
					}
				}
				
				return true;
			}
		}.visit(d, bean, c);
	}
	
	/**
	 * Persists dynamic fields and dynamic references for a single bean instance.
	 *
	 * @param c the active customer metadata context
	 * @param d the document definition of {@code bean}
	 * @param bean the bean to persist
	 */
	@SuppressWarnings("java:S3776") // Complexity OK
	private void persistOne(@Nonnull Customer c, @Nonnull Document d, @Nonnull PersistentBean bean) {
		final Map<String, Object> dynamicFields = new TreeMap<>();
		// Reference name -> emebdded association indictor
		Map<String, Boolean> dynamicReferences = new TreeMap<>();
		final Module m = c.getModule(d.getOwningModuleName());

		final boolean dynamicDocument = d.isDynamic();

		for (Attribute a : d.getAllAttributes(c)) {
			if (! a.isPersistent()) {
				continue;
			}
			
			// if dynamic document or dynamic field or reference to dynamic document
			boolean dynamicAttribute = dynamicDocument;
			if (a instanceof Field f) {
				if (! dynamicAttribute) {
					dynamicAttribute = f.isDynamic();
				}
				if (dynamicAttribute) {
					String name = a.getName();
					dynamicFields.put(name, BindUtil.get(bean, name));
				}
			}
			else if (a instanceof Reference  r) {
				if (! dynamicAttribute) {
					dynamicAttribute = BindUtil.isDynamic(c, m, d, r);
				}
				if (dynamicAttribute) {
					dynamicReferences.put(r.getName(), Boolean.valueOf(r.getType() == AssociationType.embedded));
				}
			}
		}
		
		if (! (dynamicFields.isEmpty() && dynamicReferences.isEmpty())) {
			insertEntity(bean, JSON.marshall(dynamicFields));
			insertReferences(c, bean, dynamicReferences);

			// Cache the flushed instances
			if (dynamicDocument) {
				dynamicFirstLevelCache.put(bean.getBizId(), (DynamicPersistentBean) bean);
			}
			
			dynamicFields.clear();
			dynamicReferences.clear();
		}
	}

	/**
	 * Inserts one row into the dynamic-entity table containing the bean identity, audit columns, and JSON payload.
	 *
	 * @param bean the bean being persisted
	 * @param json the marshalled dynamic field payload
	 */
	private void insertEntity(@Nonnull PersistentBean bean, @Nonnull String json) {
		// This is automatically handled by hibernate for static domain beans
		if (bean.getBizVersion() == null) {
			bean.setBizVersion(NEW_VERSION);
		}
		
//System.out.println("insert entity " + bean.getBizDocument() + " with bizId " + bean.getBizId() + " with json " + json);
		String insert = "insert into " + dynamicEntityPersistentIdentifier + " (bizId, bizVersion, bizLock, bizKey, bizCustomer, bizFlagComment, bizDataGroupId, bizUserId, moduleName, documentName, fields) " +
							"values (:bizId, :bizVersion, :bizLock, :bizKey, :bizCustomer, :bizFlagComment, :bizDataGroupId, :bizUserId, :moduleName, :documentName, :fields)";
		SQL sql = persistence.newSQL(insert);
		sql.putParameter(Bean.DOCUMENT_ID, bean.getBizId(), false);
		sql.putParameter(PersistentBean.VERSION_NAME, bean.getBizVersion());
		sql.putParameter(PersistentBean.LOCK_NAME, new OptimisticLock(persistence.getUser().getName(), new Date()).toString(), false);
		String bizKey = bean.getBizKey();
		sql.putParameter(Bean.BIZ_KEY, (bizKey == null) ? "Unkown" : bizKey, false);
		sql.putParameter(Bean.CUSTOMER_NAME, bean.getBizCustomer(), false);
		sql.putParameter(PersistentBean.FLAG_COMMENT_NAME, bean.getBizFlagComment(), false);
		sql.putParameter(Bean.DATA_GROUP_ID, bean.getBizDataGroupId(), false);
		sql.putParameter(Bean.USER_ID, bean.getBizUserId(), false);
		sql.putParameter("moduleName", bean.getBizModule(), false);
		sql.putParameter("documentName", bean.getBizDocument(), false);
		sql.putParameter("fields", json, true);
		
		sql.execute();
	}
	
	/**
	 * Inserts dynamic relation rows for all non-null dynamic associations and collection elements.
	 *
	 * @param c the active customer metadata context
	 * @param bean the owning bean of the relations
	 * @param references map of relation names to embedded-association flags
	 */
	@SuppressWarnings("java:S3776") // Complexity OK
	private void insertReferences(@Nonnull Customer c, @Nonnull PersistentBean bean, @Nonnull Map<String, Boolean> references) {
		String insert = "insert into " + dynamicRelationPersistentIdentifier + " (bizId, bizVersion, bizLock, bizKey, bizCustomer, bizFlagComment, bizDataGroupId, bizUserId, parent_id, relatedModuleName, relatedDocumentName, relatedId, attributeName, ordinal) " + 
							"values (:bizId, 0, :bizLock, :bizKey, :bizCustomer, null, null, :bizUserId, :parent_id, :relatedModuleName, :relatedDocumentName, :relatedId, :attributeName, :ordinal)";
		SQL sql = persistence.newSQL(insert);		
		String bizLock = new OptimisticLock(persistence.getUser().getName(), new Date()).toString();
		sql.putParameter(PersistentBean.LOCK_NAME, bizLock, false);
		sql.putParameter(Bean.CUSTOMER_NAME, bean.getBizCustomer(), false);
		sql.putParameter(Bean.USER_ID, bean.getBizUserId(), false);
		String parentId = bean.getBizId();
		sql.putParameter("parent_id", parentId, false);
		
		for (String name : references.keySet()) {
			Object value = BindUtil.get(bean, name);
			// NB don't insert null references
			if (value != null) {
				if (value instanceof List<?>) {
					int ordinal = 0;
					@SuppressWarnings("unchecked")
					List<Bean> relatedBeans = (List<Bean>) value;
					for (Bean relatedBean : relatedBeans) {
						sql.putParameter(Bean.DOCUMENT_ID, UUIDv7.create().toString(), false);
						String relatedId = relatedBean.getBizId();
//System.out.println("insert collection element for " + bean.getBizDocument() + " with bizId " + bean.getBizId() + " for attribute " + name + " = " + relatedId);
						sql.putParameter(Bean.BIZ_KEY, parentId + "->" + relatedId, false);
						String relatedModuleName = relatedBean.getBizModule();
						String relatedDocumentName = relatedBean.getBizDocument();
						boolean dynamic = c.getModule(relatedModuleName).getDocument(c, relatedDocumentName).isDynamic();
						sql.putParameter("relatedModuleName", dynamic ? null : relatedModuleName, false);
						sql.putParameter("relatedDocumentName", dynamic ? null : relatedDocumentName, false);
						sql.putParameter("relatedId", relatedId, false);
						sql.putParameter("attributeName", name, false);
						sql.putParameter("ordinal", Integer.valueOf(ordinal));
						sql.execute();
						ordinal++;
					}
				}
				else {
					Bean relatedBean = (Bean) value;
					sql.putParameter(Bean.DOCUMENT_ID, UUIDv7.create().toString(), false);
					String relatedId = relatedBean.getBizId();
//System.out.println("insert association element for " + bean.getBizDocument() + " with bizId " + bean.getBizId() + " for attribute " + name + " = " + relatedId);
					sql.putParameter(Bean.BIZ_KEY, parentId + "->" + relatedId, false);
					String relatedModuleName = relatedBean.getBizModule();
					String relatedDocumentName = relatedBean.getBizDocument();
					boolean dynamic = references.get(name).booleanValue() || // an embedded association 
											c.getModule(relatedModuleName).getDocument(c, relatedDocumentName).isDynamic(); // or dynamic
					sql.putParameter("relatedModuleName", dynamic ? null : relatedModuleName, false);
					sql.putParameter("relatedDocumentName", dynamic ? null : relatedDocumentName, false);
					sql.putParameter("relatedId", relatedId, false);
					sql.putParameter("attributeName", name, false);
					sql.putParameter("ordinal", null, false);
					sql.execute();
				}
			}
		}
	}
	
	/**
	 * Deletes persisted dynamic rows reachable from the supplied bean.
	 *
	 * <p>Side effects: cascades through dynamic relations using Skyve's dynamic-delete rules,
	 * performs referential-integrity checks against dynamic relations, triggers dynamic bizlet delete hooks,
	 * and evicts deleted beans from the local dynamic cache.
	 *
	 * @param bean the root bean whose dynamic rows should be removed
	 */
	@Override
	public void delete(@Nonnull PersistentBean bean) {
		Customer c = persistence.getUser().getCustomer();
		populatePersistentIdentifiersIfNecessary(c);
		Module m = c.getModule(bean.getBizModule());
		Document d = m.getDocument(c, bean.getBizDocument());
		delete(c, d, bean, false);
	}
	
	// Remove the lot before save, we'll put it all back there if its required
	// Otherwise if its an actual delete, just cascade all but aggregations.
	// NB We don't check that the document hasDynamic here so we can clean up anything that has gone from dynamic to static
	/**
	 * Deletes dynamic rows related to the supplied bean, optionally in pre-save cleanup mode.
	 *
	 * @param customer the active customer metadata context
	 * @param document the root document metadata
	 * @param bean the root bean to delete from dynamic storage
	 * @param beforeSave when {@code true}, performs pre-save cleanup semantics instead of full delete semantics
	 */
	@SuppressWarnings("java:S3776") // Complexity OK
	private void delete(@Nonnull Customer customer, @Nonnull Document document, @Nonnull PersistentBean bean, boolean beforeSave) {
		final Map<String, Bean> bizIdsToDelete = new TreeMap<>();
		
		// Call Bizlet.preDelete() on anything that will cascade delete
		new BeanVisitor(false, false) {
			/**
			 * Determines whether each visited bean should be included in the dynamic delete set.
			 *
			 * @param binding the dot binding path to the visited bean from the root bean
			 * @param visitedDocument the document metadata for the visited bean
			 * @param owningDocument the owning document metadata for the relation traversal step
			 * @param owningRelation the relation used to reach the visited bean
			 * @param visitedBean the current bean being visited
			 * @return {@code true} to continue traversal into children, otherwise {@code false}
			 * @throws Exception if traversal fails
			 */
			@Override
			protected boolean accept(@Nonnull String binding,
										@Nonnull Document visitedDocument,
										@Nullable Document owningDocument,
										@Nullable Relation owningRelation,
										@Nonnull Bean visitedBean)
			throws Exception {
				if (owningRelation == null) {
					if (visitedBean.isPersisted()) {
						bizIdsToDelete.put(visitedBean.getBizId(), visitedBean);
					}
					return true;
				}

				if (beforeSave) {
					if (visitedBean.isPersisted()) {
						bizIdsToDelete.put(visitedBean.getBizId(), visitedBean);
					}
					return true;
				}

				if (owningRelation instanceof Reference reference) {
					ReferenceType type = reference.getType();
					// Requires cascading
					if (! (AssociationType.aggregation.equals(type) || CollectionType.aggregation.equals(type))) {
						if (visitedBean.isPersisted()) {
							if (visitedDocument.isDynamic()) {
								callBizletPreDelete(customer, visitedDocument, (PersistentBean) visitedBean);
							}
							bizIdsToDelete.put(visitedBean.getBizId(), visitedBean);
							return true;
						}
					}
				}
				
				return false;
			}
		}.visit(document, bean, customer);

		// Delete in batches of 100
//System.out.println("delete entity (and relations) for " + JSON.marshall(bizIdsToDelete));
		int i = 0;
		int l = bizIdsToDelete.size();
		List<String> batch = new ArrayList<>(100);
		for (String bizId : bizIdsToDelete.keySet()) {
			batch.add(bizId);
			i++;
			if ((i == l) || // last element reached
					((i % 100) == 0)) { // multiple of 100
				// delete all outgoing DynamicRelation for the DynamicEntity where bizId in (bizIdsToDelete)
				// NB Could be extra relations left over from schema evolution
				// NB No need to worry about clashing bizIds as it needs to be a PK in ADM_DynamicEntity (no duplicates)
				SQL sql = persistence.newSQL("delete from " + dynamicRelationPersistentIdentifier + " where parent_id in (:bizId)");
				sql.putParameter(Bean.DOCUMENT_ID, batch, AttributeType.id);
				sql.execute();

				// delete the DynamicEntity
				sql = persistence.newSQL("delete from " + dynamicEntityPersistentIdentifier + " where bizId in (:bizId)");
				sql.putParameter(Bean.DOCUMENT_ID, batch, AttributeType.id);
				sql.execute();
				
				batch.clear();
			}
		}

		if (! beforeSave) {
			// Check referential integrity
			i = 0;
			for (String bizId : bizIdsToDelete.keySet()) {
				batch.add(bizId);
				i++;
				if ((i == l) || // last element reached
						((i % 100) == 0)) { // multiple of 100
					SQL sql = persistence.newSQL("select de.moduleName, de.documentName, dr.relatedId, de.bizId, dr.attributeName from " + dynamicRelationPersistentIdentifier + 
													" dr inner join " + dynamicEntityPersistentIdentifier + " de on dr.parent_id = de.bizId where dr.relatedId in (:bizId)");
					sql.putParameter(Bean.DOCUMENT_ID, batch, AttributeType.id);
					Object[] result = sql.tupleResult();
					if (result != null) {
						Bean missingBean = bizIdsToDelete.get(result[2]);
						Module m = customer.getModule(missingBean.getBizModule());
						Document d = m.getDocument(customer, missingBean.getBizDocument());
						String documentAlias = d.getLocalisedSingularAlias();
						m = customer.getModule((String) result[0]);
						d = m.getDocument(customer, (String) result[1]);
						String referencingDocumentAlias = d.getLocalisedSingularAlias();
						throw new ReferentialConstraintViolationException(documentAlias, bean.getBizKey(), referencingDocumentAlias);
					}
					batch.clear();
				}
			}
			
			// Call Bizlet.postDelete() on all the deleted beans (except the bean being deleted)
			for (Bean deletedBean : bizIdsToDelete.values()) {
				if (! deletedBean.equals(bean)) {
					final Module m = customer.getModule(deletedBean.getBizModule());
					final Document d = m.getDocument(customer, deletedBean.getBizDocument());
					if (d.isDynamic()) {
						callBizletPostDelete(customer, d, (PersistentBean) deletedBean);
					}
				}
			}
			
			// Flush above was successful, remove from the first level cache now
			for (String bizId : bizIdsToDelete.keySet()) {
				dynamicFirstLevelCache.remove(bizId);
			}
		}

		batch.clear();
		bizIdsToDelete.clear();
	}

	/**
	 * Executes dynamic bizlet pre-delete interception and callback hooks.
	 *
	 * @param customer the active customer
	 * @param document the dynamic document containing the bizlet
	 * @param bean the bean about to be deleted
	 */
	private static void callBizletPreDelete(@Nonnull Customer customer, @Nonnull Document document, @Nonnull PersistentBean bean) {
		try {
			CustomerImpl internalCustomer = (CustomerImpl) customer;
			boolean vetoed = internalCustomer.interceptBeforePreDelete(bean);
			if (! vetoed) {
				Bizlet<Bean> bizlet = ((DocumentImpl) document).getBizlet(customer);
				if (bizlet != null) {
					if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info("Entering {}.preDelete: {}", bizlet.getClass().getName(), bean);
					bizlet.preDelete(bean);
					if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info("Exiting {}.preDelete", bizlet.getClass().getName());
				}
				internalCustomer.interceptAfterPreDelete(bean);
			}
		}
		catch (ValidationException e) {
			for (Message message : e.getMessages()) {
				ValidationUtil.processMessageBindings(customer, message, bean, bean);
			}
			throw e;
		}
		catch (SkyveException e) {
			throw e;
		}
		catch (Exception e) {
			throw new DomainException(e);
		}
	}
	
	/**
	 * Executes dynamic bizlet post-delete interception and callback hooks.
	 *
	 * @param customer the active customer
	 * @param document the dynamic document containing the bizlet
	 * @param bean the bean that was deleted
	 */
	private static void callBizletPostDelete(@Nonnull Customer customer, @Nonnull Document document, @Nonnull PersistentBean bean) {
		try {
			CustomerImpl internalCustomer = (CustomerImpl) customer;
			boolean vetoed = internalCustomer.interceptBeforePostDelete(bean);
			if (! vetoed) {
				Bizlet<Bean> bizlet = ((DocumentImpl) document).getBizlet(customer);
				if (bizlet != null) {
					if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info("Entering {}.postDelete: {}", bizlet.getClass().getName(), bean);
					bizlet.postDelete(bean);
					if (UtilImpl.BIZLET_TRACE) BIZLET_LOGGER.info("Exiting {}.postDelete", bizlet.getClass().getName());
				}
				internalCustomer.interceptAfterPostDelete(bean);
			}
		}
		catch (ValidationException e) {
			for (Message message : e.getMessages()) {
				ValidationUtil.processMessageBindings(customer, message, bean, bean);
			}
			throw e;
		}
		catch (SkyveException e) {
			throw e;
		}
		catch (Exception e) {
			throw new DomainException(e);
		}
	}

	/**
	 * Called by Skyve Persistence for a static bean with some dynamic properties
	 */
	@Override
	public void populate(@Nonnull PersistentBean bean) {
		try {
			User u = persistence.getUser();
			Customer c = u.getCustomer();
			populatePersistentIdentifiersIfNecessary(c);
//System.out.println("populate document for " + bean.getBizDocument() + " with bizId " + bean.getBizId());
			// Note that caching of these mixed beans is handled by hibernate so if AbstractHibernatePersistence.postLoad() calls this method, we don't ask questions.

			// select the json by bizId (no assertion that the row exists since this is a hybrid static/dynamic bean and is driven by the static select)
			String select = "select bizVersion, bizLock, bizKey, bizCustomer, bizFlagComment, bizDataGroupId, bizUserId, fields from " + dynamicEntityPersistentIdentifier + " where bizid = :bizId";
			Object[] tuple = persistence.newSQL(select).putParameter(Bean.DOCUMENT_ID, bean.getBizId(), false).tupleResult();
			if (tuple != null) { // dynamic properties exist
				Module m = c.getModule(bean.getBizModule());
				Document d = m.getDocument(c, bean.getBizDocument());
				
				populate(u, c, m, d, bean, tuple);
			}
		}
		catch (SkyveException e) {
			throw e;
		}
		catch (Exception e) {
			throw new DomainException(e);
		}
	}

	/**
	 * Called by Skyve Persistence for a totally dynamic bean.
	 */
	@Override
	public @Nonnull DynamicPersistentBean populate(@Nonnull String bizId) {
		try {
//System.out.println("populate entity with bizId " + bizId);
			if (dynamicFirstLevelCache.containsKey(bizId)) {
				return dynamicFirstLevelCache.get(bizId);
			}

			User u = persistence.getUser();
			Customer c = u.getCustomer();
			populatePersistentIdentifiersIfNecessary(c);

			// select the json by bizId (assert that the row exists since this is a totally dynamic bean)
			String select = "select bizVersion, bizLock, bizKey, bizCustomer, bizFlagComment, bizDataGroupId, bizUserId, fields, moduleName, documentName from " + dynamicEntityPersistentIdentifier + " where bizid = :bizId";
			Object[] tuple = persistence.newSQL(select).putParameter(Bean.DOCUMENT_ID, bizId, false).retrieveTuple();
			
			Module m = c.getModule((String) tuple[8]);
			Document d = m.getDocument(c, (String) tuple[9]);
			DynamicPersistentBean result = d.newInstance(u);
			result.setDynamic(Bean.DOCUMENT_ID, bizId); // set the new bean's bizId
			
			// Cache the newly created bean
			// NB Do this before calling populate to short circuit cyclic references
			dynamicFirstLevelCache.put(bizId, result);
			
			populate(u, c, m, d, result, tuple);

			return result;
		}
		catch (SkyveException e) {
			throw e;
		}
		catch (Exception e) {
			throw new DomainException(e);
		}
	}
	
	/**
	 * Populates a bean from a tuple row and then resolves dynamic references.
	 *
	 * @param u the current user
	 * @param c the current customer
	 * @param m the module containing the document
	 * @param d the document definition for the bean
	 * @param bean the bean to populate
	 * @param tuple the tuple row from dynamic storage
	 * @throws Exception if type conversion or related-bean population fails
	 */
	@SuppressWarnings("java:S3776") // Complexity OK
	private void populate(@Nonnull User u,
							@Nonnull Customer c,
							@Nonnull Module m,
							@Nonnull Document d,
							@Nonnull PersistentBean bean,
							@Nonnull Object[] tuple)
	throws Exception {
		// only populate the biz stuff if this is a dynamic bean, otherwise its in the static bean
		if (d.isDynamic()) {
			bean.setBizVersion(Integer.valueOf(((Number) tuple[0]).intValue()));
			bean.setBizLock(new OptimisticLock((String) tuple[1]));
			bean.setBizKey((String) tuple[2]);
			bean.setBizCustomer((String) tuple[3]);
			bean.setBizFlagComment((String) tuple[4]);
			bean.setBizDataGroupId((String) tuple[5]);
			bean.setBizUserId((String) tuple[6]);
		}
		
		@SuppressWarnings("unchecked")
		Map<String, Object> json = (Map<String, Object>) JSON.unmarshall(u, (String) tuple[7]);
		Set<String> dynamicReferenceNames = new TreeSet<>();
		final boolean dynamicDocument = d.isDynamic();
		for (Attribute a : d.getAllAttributes(c)) {
			// if dynamic document or dynamic field or reference to dynamic document
			boolean dynamicAttribute = dynamicDocument;
			if (a instanceof Field f) {
				if (! dynamicAttribute) {
					dynamicAttribute = f.isDynamic();
				}
				if (dynamicAttribute) {
					String name = a.getName();
					Object value = json.get(name);
					Class<?> type = (a instanceof Enumeration) ? String.class : a.getImplementingType();
					
					if ((value != null) && (! type.equals(value.getClass()))) {
						try {
							value = BindUtil.fromSerialised(type, value.toString());
						}
						catch (Exception e) {
                            LOGGER.warn(
                                    "RDBMSDynamicPersistence: Schema evolution problem on populate of {}.{}#{} :- [{}] cannot be coerced to type {}",
                                    d.getOwningModuleName(), d.getName(), bean.getBizId(), value, type, e);
						}
					}
					bean.setDynamic(name, value);
				}
			}
			else if (a instanceof Reference r) {
				if (! dynamicAttribute) {
					dynamicAttribute = BindUtil.isDynamic(c, m, d, r);
				}
				if (dynamicAttribute) {
					dynamicReferenceNames.add(r.getName());
				}
			}
		}
		
		populateReferences(bean, dynamicReferenceNames);
	}

	/**
	 * Populates dynamic reference attributes by resolving related identifiers in the dynamic relation table.
	 *
	 * @param bean the owning bean whose references are to be populated
	 * @param dynamicReferenceNames the set of dynamic reference attribute names to populate
	 * @throws Exception if related bean retrieval fails
	 */
	@SuppressWarnings("java:S3776") // Complexity OK
	private void populateReferences(@Nonnull PersistentBean bean, @Nonnull Set<String> dynamicReferenceNames) {
		String select = "select relatedModuleName, relatedDocumentName, relatedId, attributeName from " + dynamicRelationPersistentIdentifier + " where parent_id = :bizId order by attributeName, ordinal";
		// Note - this following SQL gets a list instead of iterating as this method is recursive (through the populate() call for relatedBean).
		// Hibernate can't manage multiple nested ScrollableResults for certain databases (MySQL) and closes the encapsulated ResultSet of the outer ScrollableResults prematurely.
		for (Object[] tuple : persistence.newSQL(select).putParameter(Bean.DOCUMENT_ID, bean.getBizId(), false).tupleResults()) {
			String relatedModuleName = (String) tuple[0];
			String relatedDocumentName = (String) tuple[1];
			String relatedId = (String) tuple[2];
			String attributeName = (String) tuple[3];

			if (dynamicReferenceNames.contains(attributeName)) {
				// Find the related bean
				PersistentBean relatedBean = null;
				if (relatedId != null) {
					// static document has related module and document name
					if ((relatedModuleName != null) && (relatedDocumentName != null)) {
						relatedBean = persistence.retrieve(relatedModuleName, relatedDocumentName, relatedId);
					}
					// otherwise dynamic document
					else {
						relatedBean = populate(relatedId);
					}
				}
				
				// Set the related bean
				Object value = bean.getDynamic(attributeName);
				if (value instanceof List<?>) {
					if (relatedBean != null) {
						BindUtil.addElementToCollection(bean, attributeName, relatedBean);
					}
				}
				else {
					BindUtil.setAssociation(bean, attributeName, relatedBean);
				}
			}
		}
	}

	/**
	 * Clears the local first-level cache of populated dynamic beans.
	 */
	@Override
	public void evictAllCached() {
		dynamicFirstLevelCache.clear();
	}
	
	/**
	 * Removes the supplied bean from the local first-level dynamic cache.
	 *
	 * @param bean the bean whose cached instance should be evicted
	 */
	@Override
	public void evictCached(@Nonnull Bean bean) {
		dynamicFirstLevelCache.remove(bean.getBizId());
	}
	
	/**
	 * Reports whether the supplied bean is currently present in the local dynamic cache.
	 *
	 * @param bean the bean to test
	 * @return {@code true} when the bean has already been populated into this instance's cache
	 */
	@Override
	public boolean cached(@Nonnull Bean bean) {
		return dynamicFirstLevelCache.containsKey(bean.getBizId());
	}

	/**
	 * Starts dynamic persistence work for the current unit of work.
	 *
	 * <p>This implementation is a no-op because it reuses the parent persistence connection and transaction.
	 */
	@Override
	public void begin() {
		// nothing to do as we use the parent persistence's connection
	}

	/**
	 * Rolls back dynamic persistence work for the current unit of work.
	 *
	 * <p>This implementation is a no-op because rollback is delegated to the parent persistence instance.
	 */
	@Override
	public void rollback() {
		// nothing to do as we use the parent persistence's connection
	}

	/**
	 * Commits dynamic persistence work for the current unit of work.
	 *
	 * <p>This implementation is a no-op because commit is delegated to the parent persistence instance.
	 */
	@Override
	public void commit() {
		// nothing to do as we use the parent persistence's connection
	}
	
	/**
	 * Releases dynamic persistence resources for the current unit of work.
	 *
	 * <p>This implementation is a no-op because lifecycle ownership remains with the parent persistence instance.
	 */
	@Override
	public void close() {
		// nothing to do as we use the parent persistence's connection
	}
}
