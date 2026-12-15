package org.skyve.impl.agent;

import java.util.ArrayList;
import java.util.Collection;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.function.Function;

import org.skyve.CORE;
import org.skyve.domain.Bean;
import org.skyve.domain.app.AppConstants;
import org.skyve.domain.types.Enumeration;
import org.skyve.domain.types.Timestamp;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.Persistent;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.DocumentPermissionScope;
import org.skyve.metadata.user.User;
import org.skyve.persistence.DocumentFilter;
import org.skyve.persistence.DocumentQuery;
import org.skyve.persistence.Persistence;
import org.skyve.util.Binder;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Reads and marks the rows of a document that extends {@code admin.StoredDefinition} ({@code admin.Task}, and
 * Flows' kinds later): the document is a parameter of every method, as a mapped base has no entity to query, so a new
 * kind reuses the store as it is.
 *
 * <p>Every read is of the thread's persistence user's customer, with customer-wide document permission scopes and one
 * visibility predicate for saved rows ({@link #visibleSaved}), never the document's own scope alone: a user sees their
 * own rows, the rows shared with them (P16: as a user, by a group they belong to, by a role they hold, or with the
 * whole customer), and an {@code admin.AgentAdministrator} every row of the customer.
 *
 * <p>The status columns are written by SQL ({@link #markStatus}, {@link #markFileChanged}), not by a save, so that
 * neither the row's Bizlet nor its audit runs for a machine's status, and each write is conditional, so that of two
 * nodes making the same write only one changes the row (and only that one tells anyone).
 *
 * <p>Threading: thread-safe; it keeps no state and works on the calling thread's persistence.
 */
public final class StoredDefinitionStore {
	/** The parameter of a conditional status update: the row's bizId. */
	private static final String BIZ_ID = "bizId";
	/** The parameter of a conditional status update: the new errors digest. */
	private static final String DIGEST = "digest";

	/**
	 * Prevents instances: the store is static.
	 */
	private StoredDefinitionStore() {
		// static
	}

	/**
	 * A stored definition's row, as the store reads it.
	 *
	 * @param bizId the row's bizId; never {@code null}
	 * @param module the definition's module; never {@code null}
	 * @param name the definition's name; never {@code null}
	 * @param xml the definition; never {@code null}
	 * @param ownerId the owner's user bizId ({@code bizUserId}); never {@code null}
	 * @param namespace {@value StoredTasks#SAVED} or {@value StoredTasks#SYSTEM}; never {@code null}
	 * @param enabled whether the definition is in use
	 * @param sharing who else may use it; never {@code null}
	 * @param sharedWith the user, group or role it is shared with, or {@code null}
	 * @param state {@value StoredTasks#VALID} or {@value StoredTasks#INVALID}; never {@code null}
	 * @param errorsDigest the digest of the errors last found, or {@code null} for a row never marked
	 * @param overridesDigest a {@code system} row's digest of the file definition it was made from, or {@code null}
	 * @param fileChangedTime when the file definition was found changed, or {@code null}
	 */
	public record StoredRow(@Nonnull String bizId,
							@Nonnull String module,
							@Nonnull String name,
							@Nonnull String xml,
							@Nonnull String ownerId,
							@Nonnull String namespace,
							boolean enabled,
							@Nonnull String sharing,
							@Nullable String sharedWith,
							@Nonnull String state,
							@Nullable String errorsDigest,
							@Nullable String overridesDigest,
							@Nullable Timestamp fileChangedTime) {
		// a value
	}

	/** The bindings every read projects, in {@link StoredRow}'s order. */
	private static final List<String> PROJECTED = List.of(Bean.DOCUMENT_ID,
															StoredTasks.MODULE,
															StoredTasks.NAME,
															StoredTasks.XML,
															Bean.USER_ID,
															StoredTasks.NAMESPACE,
															StoredTasks.ENABLED,
															StoredTasks.SHARING,
															StoredTasks.SHARED_WITH,
															StoredTasks.STATE,
															StoredTasks.ERRORS_DIGEST,
															StoredTasks.OVERRIDES_DIGEST,
															StoredTasks.FILE_CHANGED_TIME);

	/**
	 * Indicates whether a user administers the customer's stored definitions: holds {@code admin.AgentAdministrator}.
	 *
	 * @param user the user; never {@code null}
	 * @return {@code true} if they do
	 */
	public static boolean isAdministrator(@Nonnull User user) {
		return user.isInRole(AppConstants.ADMIN_MODULE_NAME, StoredTasks.AGENT_ADMINISTRATOR_ROLE_NAME);
	}

	/**
	 * Lists the enabled saved rows a user may see, of a module or of any, ordered by module, name and owner: their own,
	 * those shared with them as a user, through a group they belong to, through a role they hold or with the whole
	 * customer; every one of the customer for an {@code admin.AgentAdministrator}.
	 *
	 * <p>Complexity: one query for the user's groups and one for the rows, O(r) in the rows read (the rows shared with a
	 * role are read and kept only for a holder of the role).
	 *
	 * @param user the user, whose customer the rows are of; never {@code null}
	 * @param documentName the document that extends {@code admin.StoredDefinition}; never {@code null}
	 * @param module the module the rows must be in, or {@code null} for any
	 * @return the rows; never {@code null}
	 */
	public static @Nonnull List<StoredRow> visibleSaved(@Nonnull User user, @Nonnull String documentName, @Nullable String module) {
		Persistence persistence = CORE.getPersistence();
		boolean administrator = isAdministrator(user);
		List<String> groupIds = administrator ? List.of() : groupIds(persistence, user.getId());
		List<StoredRow> rows = persistence.withDocumentPermissionScopes(DocumentPermissionScope.customer, p -> {
			DocumentQuery query = query(p, documentName);
			DocumentFilter filter = query.getFilter();
			filter.addEquals(StoredTasks.NAMESPACE, StoredTasks.SAVED);
			filter.addEquals(StoredTasks.ENABLED, Boolean.TRUE);
			if (module != null) {
				filter.addEquals(StoredTasks.MODULE, module);
			}
			if (! administrator) {
				filter.addAnd(sharedWith(query, user.getId(), groupIds));
			}
			query.addBoundOrdering(StoredTasks.MODULE).addBoundOrdering(StoredTasks.NAME).addBoundOrdering(Bean.USER_ID);
			return rows(query);
		});
		if (administrator) {
			return rows;
		}
		List<StoredRow> result = new ArrayList<>(rows.size());
		for (StoredRow row : rows) {
			if (isVisible(user, row, groupIds)) {
				result.add(row);
			}
		}
		return result;
	}

	/**
	 * Finds an enabled saved row by its key's parts, when the user may see it ({@link #visibleSaved}'s predicate).
	 *
	 * @param user the user; never {@code null}
	 * @param documentName the document that extends {@code admin.StoredDefinition}; never {@code null}
	 * @param module the row's module; never {@code null}
	 * @param name the row's name; never {@code null}
	 * @param ownerId the owner's user bizId; never {@code null}
	 * @return the row, or {@code null} when there is none, it is disabled, or the user may not see it
	 */
	public static @Nullable StoredRow saved(@Nonnull User user,
											@Nonnull String documentName,
											@Nonnull String module,
											@Nonnull String name,
											@Nonnull String ownerId) {
		StoredRow row = one(documentName, StoredTasks.SAVED, module, name, ownerId);
		if (row == null) {
			return null;
		}
		if (isAdministrator(user)) {
			return row;
		}
		Persistence persistence = CORE.getPersistence();
		return isVisible(user, row, groupIds(persistence, user.getId())) ? row : null;
	}

	/**
	 * Finds the enabled {@code system} row of a module and name for the user's customer, whoever owns it.
	 *
	 * @param documentName the document that extends {@code admin.StoredDefinition}; never {@code null}
	 * @param module the file definition's module; never {@code null}
	 * @param name the file definition's name; never {@code null}
	 * @return the row, or {@code null} when the customer has no enabled override of it
	 */
	public static @Nullable StoredRow system(@Nonnull String documentName, @Nonnull String module, @Nonnull String name) {
		return one(documentName, StoredTasks.SYSTEM, module, name, null);
	}

	/**
	 * Lists the enabled {@code system} rows of the thread's persistence user's customer, of a module or of any, whoever
	 * owns them, ordered by module and name.
	 *
	 * @param documentName the document that extends {@code admin.StoredDefinition}; never {@code null}
	 * @param module the module the rows must be in, or {@code null} for any
	 * @return the rows; never {@code null}
	 */
	public static @Nonnull List<StoredRow> systems(@Nonnull String documentName, @Nullable String module) {
		return CORE.getPersistence().withDocumentPermissionScopes(DocumentPermissionScope.customer, p -> {
			DocumentQuery query = query(p, documentName);
			DocumentFilter filter = query.getFilter();
			filter.addEquals(StoredTasks.NAMESPACE, StoredTasks.SYSTEM);
			filter.addEquals(StoredTasks.ENABLED, Boolean.TRUE);
			if (module != null) {
				filter.addEquals(StoredTasks.MODULE, module);
			}
			query.addBoundOrdering(StoredTasks.MODULE).addBoundOrdering(StoredTasks.NAME);
			return rows(query);
		});
	}

	/**
	 * Lists every row of the thread's persistence user's customer, of any namespace, enabled or not, ordered by
	 * namespace, module, name and owner, for the startup check.
	 *
	 * @param documentName the document that extends {@code admin.StoredDefinition}; never {@code null}
	 * @return the rows; never {@code null}
	 */
	public static @Nonnull List<StoredRow> all(@Nonnull String documentName) {
		return CORE.getPersistence().withDocumentPermissionScopes(DocumentPermissionScope.customer, p -> {
			DocumentQuery query = query(p, documentName);
			query.addBoundOrdering(StoredTasks.NAMESPACE)
					.addBoundOrdering(StoredTasks.MODULE)
					.addBoundOrdering(StoredTasks.NAME)
					.addBoundOrdering(Bean.USER_ID);
			return rows(query);
		});
	}

	/**
	 * Writes a row's state, errors, errors digest and validated time by SQL, only when its errors digest is not the one
	 * given: of two writes of the same finding (two nodes checking at startup) only the first changes the row.
	 *
	 * @param documentName the document that extends {@code admin.StoredDefinition}; never {@code null}
	 * @param bizId the row's bizId; never {@code null}
	 * @param errors the problems found, one a line, or the empty text for none; never {@code null}
	 * @param now the time of the finding; never {@code null}
	 * @return {@code true} if the row changed
	 */
	public static boolean markStatus(@Nonnull String documentName, @Nonnull String bizId, @Nonnull String errors, @Nonnull Timestamp now) {
		String table = table(documentName);
		boolean valid = errors.isEmpty();
		int changed = CORE.getPersistence().newSQL("update " + table + " set " +
														StoredTasks.STATE + " = :" + StoredTasks.STATE + ", " +
														StoredTasks.ERRORS + " = :" + StoredTasks.ERRORS + ", " +
														StoredTasks.ERRORS_DIGEST + " = :" + DIGEST + ", " +
														StoredTasks.VALIDATED_TIME + " = :" + StoredTasks.VALIDATED_TIME +
														" where " + Bean.DOCUMENT_ID + " = :" + BIZ_ID +
														" and (" + StoredTasks.ERRORS_DIGEST + " is null or " + StoredTasks.ERRORS_DIGEST + " <> :" + DIGEST + ")")
												.putParameter(StoredTasks.STATE, valid ? StoredTasks.VALID : StoredTasks.INVALID, false)
												.putParameter(StoredTasks.ERRORS, valid ? null : errors, true)
												.putParameter(DIGEST, StoredTasks.digest(errors), false)
												.putParameter(StoredTasks.VALIDATED_TIME, now)
												.putParameter(BIZ_ID, bizId, false)
												.execute();
		return changed > 0;
	}

	/**
	 * Writes when a {@code system} row's file definition was found changed, by SQL, only when no change is marked yet:
	 * of two nodes marking it, only the first changes the row.
	 *
	 * @param documentName the document that extends {@code admin.StoredDefinition}; never {@code null}
	 * @param bizId the row's bizId; never {@code null}
	 * @param now the time of the finding; never {@code null}
	 * @return {@code true} if the row changed
	 */
	public static boolean markFileChanged(@Nonnull String documentName, @Nonnull String bizId, @Nonnull Timestamp now) {
		int changed = CORE.getPersistence().newSQL("update " + table(documentName) + " set " +
														StoredTasks.FILE_CHANGED_TIME + " = :" + StoredTasks.FILE_CHANGED_TIME +
														" where " + Bean.DOCUMENT_ID + " = :" + BIZ_ID +
														" and " + StoredTasks.FILE_CHANGED_TIME + " is null")
												.putParameter(StoredTasks.FILE_CHANGED_TIME, now)
												.putParameter(BIZ_ID, bizId, false)
												.execute();
		return changed > 0;
	}

	/**
	 * Returns the user names of some users of the thread's persistence user's customer.
	 *
	 * @param userIds the users' bizIds; never {@code null}
	 * @return the names by bizId, without the ids of no user; never {@code null}
	 */
	public static @Nonnull Map<String, String> userNames(@Nonnull Collection<String> userIds) {
		Map<String, String> result = new HashMap<>();
		if (userIds.isEmpty()) {
			return result;
		}
		CORE.getPersistence().withDocumentPermissionScopes(DocumentPermissionScope.customer, p -> {
			DocumentQuery query = p.newDocumentQuery(AppConstants.ADMIN_MODULE_NAME, AppConstants.USER_DOCUMENT_NAME);
			query.getFilter().addIn(Bean.DOCUMENT_ID, userIds.toArray());
			query.addBoundProjection(Bean.DOCUMENT_ID);
			query.addBoundProjection(AppConstants.USER_NAME_ATTRIBUTE_NAME);
			for (Bean user : query.projectedResults()) {
				result.put(user.getBizId(), (String) Binder.get(user, AppConstants.USER_NAME_ATTRIBUTE_NAME));
			}
		});
		return result;
	}

	/**
	 * Returns the bizIds of the groups a user belongs to.
	 *
	 * @param persistence the thread's persistence; never {@code null}
	 * @param userId the user's bizId; never {@code null}
	 * @return the ids; never {@code null}
	 */
	public static @Nonnull List<String> groupIds(@Nonnull Persistence persistence, @Nonnull String userId) {
		String bizQL = "select g." + Bean.DOCUMENT_ID + " from {" + AppConstants.ADMIN_MODULE_NAME + '.' + AppConstants.USER_DOCUMENT_NAME +
						"} as u inner join u." + AppConstants.GROUPS_ATTRIBUTE_NAME + " as g where u." + Bean.DOCUMENT_ID + " = :" + BIZ_ID;
		Function<Persistence, List<String>> select = p -> p.newBizQL(bizQL).putParameter(BIZ_ID, userId).scalarResults(String.class);
		return persistence.withDocumentPermissionScopes(DocumentPermissionScope.customer, select);
	}

	/**
	 * Returns the filter of saved rows a user (not an administrator) may see, as far as a query can say: their own, and
	 * those shared with them as a user, through one of their groups, with any role (which {@link #isVisible} then
	 * checks) or with the whole customer.
	 *
	 * @param query the query to make the filter for; never {@code null}
	 * @param userId the user's bizId; never {@code null}
	 * @param groupIds the bizIds of the user's groups; never {@code null}
	 * @return the filter; never {@code null}
	 */
	private static @Nonnull DocumentFilter sharedWith(@Nonnull DocumentQuery query, @Nonnull String userId, @Nonnull List<String> groupIds) {
		DocumentFilter result = query.newDocumentFilter().addEquals(Bean.USER_ID, userId);
		result.addOr(query.newDocumentFilter().addEquals(StoredTasks.SHARING, StoredTasks.CUSTOMER));
		result.addOr(query.newDocumentFilter().addEquals(StoredTasks.SHARING, StoredTasks.USER).addEquals(StoredTasks.SHARED_WITH, userId));
		if (! groupIds.isEmpty()) {
			result.addOr(query.newDocumentFilter().addEquals(StoredTasks.SHARING, StoredTasks.GROUP).addIn(StoredTasks.SHARED_WITH, groupIds.toArray()));
		}
		result.addOr(query.newDocumentFilter().addEquals(StoredTasks.SHARING, StoredTasks.ROLE));
		return result;
	}

	/**
	 * Indicates whether a user (not an administrator) may see a saved row: the visibility predicate in full.
	 *
	 * @param user the user; never {@code null}
	 * @param row the row; never {@code null}
	 * @param groupIds the bizIds of the user's groups; never {@code null}
	 * @return {@code true} if they may
	 */
	private static boolean isVisible(@Nonnull User user, @Nonnull StoredRow row, @Nonnull List<String> groupIds) {
		String userId = user.getId();
		String sharedWith = row.sharedWith();
		return switch (row.sharing()) {
			case StoredTasks.CUSTOMER -> true;
			case StoredTasks.USER -> userId.equals(sharedWith);
			case StoredTasks.GROUP -> groupIds.contains(sharedWith);
			case StoredTasks.ROLE -> holds(user, sharedWith);
			default -> false;
		} || userId.equals(row.ownerId());
	}

	/**
	 * Indicates whether a user holds a role named {@code <module>.<role>}.
	 *
	 * @param user the user; never {@code null}
	 * @param role the role's name, or {@code null}
	 * @return {@code true} if they hold it
	 */
	private static boolean holds(@Nonnull User user, @Nullable String role) {
		if (role == null) {
			return false;
		}
		int dot = role.indexOf('.');
		return (dot > 0) && user.isInRole(role.substring(0, dot), role.substring(dot + 1));
	}

	/**
	 * Finds the one enabled row of a namespace, module and name (and owner, for a saved row) of the thread's customer.
	 *
	 * @param documentName the document; never {@code null}
	 * @param namespace the namespace; never {@code null}
	 * @param module the module; never {@code null}
	 * @param name the name; never {@code null}
	 * @param ownerId the owner's bizId, or {@code null} for any owner
	 * @return the row, or {@code null} when there is none
	 * @throws IllegalStateException when there are several, which the Bizlet's checks prevent
	 */
	private static @Nullable StoredRow one(@Nonnull String documentName,
											@Nonnull String namespace,
											@Nonnull String module,
											@Nonnull String name,
											@Nullable String ownerId) {
		List<StoredRow> rows = CORE.getPersistence().withDocumentPermissionScopes(DocumentPermissionScope.customer, p -> {
			DocumentQuery query = query(p, documentName);
			DocumentFilter filter = query.getFilter();
			filter.addEquals(StoredTasks.NAMESPACE, namespace);
			filter.addEquals(StoredTasks.MODULE, module);
			filter.addEquals(StoredTasks.NAME, name);
			filter.addEquals(StoredTasks.ENABLED, Boolean.TRUE);
			if (ownerId != null) {
				filter.addEquals(Bean.USER_ID, ownerId);
			}
			return rows(query);
		});
		if (rows.size() > 1) {
			throw new IllegalStateException(rows.size() + " enabled " + namespace + " rows of admin." + documentName + " are " + module + '.' + name);
		}
		return rows.isEmpty() ? null : rows.get(0);
	}

	/**
	 * Makes a query of a stored definition document projecting {@link #PROJECTED}.
	 *
	 * @param persistence the persistence; never {@code null}
	 * @param documentName the document; never {@code null}
	 * @return the query; never {@code null}
	 */
	private static @Nonnull DocumentQuery query(@Nonnull Persistence persistence, @Nonnull String documentName) {
		DocumentQuery result = persistence.newDocumentQuery(AppConstants.ADMIN_MODULE_NAME, documentName);
		for (String binding : PROJECTED) {
			result.addBoundProjection(binding);
		}
		return result;
	}

	/**
	 * Runs a query and reads its rows.
	 *
	 * @param query the query; never {@code null}
	 * @return the rows; never {@code null}
	 */
	private static @Nonnull List<StoredRow> rows(@Nonnull DocumentQuery query) {
		List<Bean> beans = query.projectedResults();
		List<StoredRow> result = new ArrayList<>(beans.size());
		for (Bean bean : beans) {
			result.add(new StoredRow(bean.getBizId(),
										required(bean, StoredTasks.MODULE),
										required(bean, StoredTasks.NAME),
										required(bean, StoredTasks.XML),
										required(bean, Bean.USER_ID),
										code(Binder.get(bean, StoredTasks.NAMESPACE)),
										Boolean.TRUE.equals(Binder.get(bean, StoredTasks.ENABLED)),
										code(Binder.get(bean, StoredTasks.SHARING)),
										(String) Binder.get(bean, StoredTasks.SHARED_WITH),
										code(Binder.get(bean, StoredTasks.STATE)),
										(String) Binder.get(bean, StoredTasks.ERRORS_DIGEST),
										(String) Binder.get(bean, StoredTasks.OVERRIDES_DIGEST),
										timestamp(Binder.get(bean, StoredTasks.FILE_CHANGED_TIME))));
		}
		return result;
	}

	/**
	 * Returns a required text column of a projected row.
	 *
	 * @param bean the projected row; never {@code null}
	 * @param binding the column's binding; never {@code null}
	 * @return the text; never {@code null}
	 * @throws NullPointerException when the column is {@code null}, which only a write past Skyve makes
	 */
	private static @Nonnull String required(@Nonnull Bean bean, @Nonnull String binding) {
		return (String) Objects.requireNonNull(Binder.get(bean, binding), binding);
	}

	/**
	 * Returns an enumeration's code as a query reads it.
	 *
	 * @param value the value, a generated enumeration or its code
	 * @return the code; never {@code null}
	 * @throws NullPointerException when the value is {@code null}, which a required enumeration never is
	 */
	private static @Nonnull String code(@Nullable Object value) {
		Object result = Objects.requireNonNull(value, "A required enumeration is null");
		return (result instanceof Enumeration enumeration) ? enumeration.toCode() : result.toString();
	}

	/**
	 * Returns a timestamp as a query reads it.
	 *
	 * @param value the value, or {@code null}
	 * @return the timestamp, or {@code null}
	 */
	private static @Nullable Timestamp timestamp(@Nullable Object value) {
		return (value instanceof java.util.Date date) ? new Timestamp(date.getTime()) : null;
	}

	/**
	 * Returns the table of a stored definition document, as its metadata names it.
	 *
	 * @param documentName the document; never {@code null}
	 * @return the table; never {@code null}
	 * @throws IllegalStateException when the document is not persistent, which a kind of stored definition always is
	 */
	public static @Nonnull String table(@Nonnull String documentName) {
		Customer customer = CORE.getPersistence().getUser().getCustomer();
		Module admin = customer.getModule(AppConstants.ADMIN_MODULE_NAME);
		Document document = admin.getDocument(customer, documentName);
		Persistent persistent = document.getPersistent();
		String result = (persistent == null) ? null : persistent.getPersistentIdentifier();
		if (result == null) {
			throw new IllegalStateException("admin." + documentName + " has no table");
		}
		return result;
	}
}
