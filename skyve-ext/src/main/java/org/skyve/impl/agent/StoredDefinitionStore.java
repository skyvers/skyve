package org.skyve.impl.agent;

import java.util.ArrayList;
import java.util.Collection;
import java.util.HashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.function.Function;

import org.skyve.CORE;
import org.skyve.domain.Bean;
import org.skyve.domain.PersistentBean;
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
 * visibility predicate for saved rows ({@link #visibleSavedHeads}, {@link #saved}), never the document's own scope
 * alone: a user sees their own rows and the rows shared with them (P16: as a user, by a group they belong to, by a
 * role they hold, or with the whole customer). An {@code admin.AgentAdministrator} is held to the same predicate here,
 * as these reads are the agent catalogue's and a private task's description is text its owner wrote (FOR-MIKE-3b 5);
 * every row of the customer is theirs in the Tasks list, the export ({@link #all}) and the startup check.
 *
 * <p>A listing reads no XML ({@link StoredHead}): the module, text and effect filters run in the query, and the XML
 * of the rows a caller needs is read by id ({@link #xmls}). A row with no value in a required column, which only a
 * write past Skyve makes, is read with that as its {@code problem}, so that one bad row is reported as its own and the
 * others are read.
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
	/** The parameter of a listing's text filter. */
	private static final String TEXT = "text";
	/** The query parameter of the text a name must hold. */
	private static final String NAME_TEXT = "nameText";
	/** The escape character of a text filter's {@code like}, which no database treats specially in a literal. */
	private static final char LIKE_ESCAPE = '!';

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
	 * @param bizVersion the row's optimistic lock version, which every save of the row changes
	 * @param module the definition's module; never {@code null}, and empty when the column is
	 * @param name the definition's name; never {@code null}, and empty when the column is
	 * @param xml the definition; never {@code null}, and empty when the column is
	 * @param ownerId the owner's user bizId ({@code bizUserId}); never {@code null}, and empty when the column is
	 * @param namespace {@value StoredTasks#SAVED} or {@value StoredTasks#SYSTEM}; never {@code null}
	 * @param enabled whether the definition is in use
	 * @param sharing who else may use it; never {@code null}
	 * @param sharedWith the user, group or role it is shared with, or {@code null}
	 * @param state {@value StoredTasks#VALID} or {@value StoredTasks#INVALID}; never {@code null}
	 * @param errorsDigest the digest of the errors last found, or {@code null} for a row never marked
	 * @param overridesDigest a {@code system} row's digest of the file definition it was made from, or {@code null}
	 * @param fileChangedTime when the file definition was found changed, or {@code null}
	 * @param problem why the row cannot be used (a required column with no value), or {@code null}
	 */
	public record StoredRow(@Nonnull String bizId,
							int bizVersion,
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
							@Nullable Timestamp fileChangedTime,
							@Nullable String problem) {
		// a value
	}

	/**
	 * What a listing reads of a row: all but its XML and status.
	 *
	 * @param bizId the row's bizId; never {@code null}
	 * @param bizVersion the row's optimistic lock version, which every save of the row changes
	 * @param module the definition's module; never {@code null}, and empty when the column is
	 * @param name the definition's name; never {@code null}, and empty when the column is
	 * @param ownerId the owner's user bizId; never {@code null}, and empty when the column is
	 * @param sharing who else may use it; never {@code null}
	 * @param sharedWith the user, group or role it is shared with, or {@code null}
	 * @param description the description its last save derived, or {@code null}
	 * @param problem why the row cannot be used (a required column with no value), or {@code null}
	 */
	public record StoredHead(@Nonnull String bizId,
								int bizVersion,
								@Nonnull String module,
								@Nonnull String name,
								@Nonnull String ownerId,
								@Nonnull String sharing,
								@Nullable String sharedWith,
								@Nullable String description,
								@Nullable String problem) {
		// a value
	}

	/** The bindings a listing projects ({@link StoredHead}). */
	private static final List<String> HEAD_PROJECTED = List.of(Bean.DOCUMENT_ID,
																PersistentBean.VERSION_NAME,
																StoredTasks.MODULE,
																StoredTasks.NAME,
																Bean.USER_ID,
																StoredTasks.SHARING,
																StoredTasks.SHARED_WITH,
																StoredTasks.DESCRIPTION);

	/** The bindings every read of whole rows projects ({@link StoredRow}). */
	private static final List<String> PROJECTED = List.of(Bean.DOCUMENT_ID,
															PersistentBean.VERSION_NAME,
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
	 * Lists what a listing needs of the enabled saved rows a user may see, of a module or of any, ordered by module,
	 * name and owner: their own, and those shared with them as a user, through a group they belong to, through a role
	 * they hold or with the whole customer (an {@code admin.AgentAdministrator} included). The text and effect filters
	 * run in the query, so that a page of the listing reads only its own rows' XML: the text matches the description a
	 * save derived as the file catalogue matches a description (contained, ignoring case), and the name with the text's
	 * white space removed, in place of the title, which splits the name's words with spaces.
	 *
	 * <p>Complexity: one query for the user's groups and one for the rows, O(r) in the rows read, no XML among them
	 * (the rows shared with a role are read and kept only for a holder of the role).
	 *
	 * @param user the user, whose customer the rows are of; never {@code null}
	 * @param documentName the document that extends {@code admin.StoredDefinition}; never {@code null}
	 * @param module the module the rows must be in, or {@code null} for any
	 * @param text words the row's name or description must hold, ignoring case, or {@code null} for any
	 * @param effects the codes of {@value StoredTasks#EFFECT} a row may have, or {@code null} for any (for a document
	 * 			with no such attribute)
	 * @return the rows; never {@code null}
	 */
	public static @Nonnull List<StoredHead> visibleSavedHeads(@Nonnull User user,
																@Nonnull String documentName,
																@Nullable String module,
																@Nullable String text,
																@Nullable Collection<String> effects) {
		Persistence persistence = CORE.getPersistence();
		String userId = user.getId();
		List<String> groupIds = groupIds(persistence, userId);
		Function<Persistence, List<StoredHead>> select = p -> {
			DocumentQuery query = p.newDocumentQuery(AppConstants.ADMIN_MODULE_NAME, documentName);
			for (String binding : HEAD_PROJECTED) {
				query.addBoundProjection(binding);
			}
			DocumentFilter filter = query.getFilter();
			filter.addEquals(StoredTasks.NAMESPACE, StoredTasks.SAVED);
			filter.addEquals(StoredTasks.ENABLED, Boolean.TRUE);
			if (module != null) {
				filter.addEquals(StoredTasks.MODULE, module);
			}
			if (effects != null) {
				filter.addIn(StoredTasks.EFFECT, effects.toArray());
			}
			if (text != null) {
				// the description as a save derived it (white space collapsed), and the name, whose title splits its
				// words with spaces, without the text's white space; the text's own wildcards match only themselves
				String alias = DocumentQuery.THIS_ALIAS + '.';
				String escape = " escape '" + LIKE_ESCAPE + "'";
				filter.addExpression("(lower(" + alias + StoredTasks.DESCRIPTION + ") like :" + TEXT + escape + " or lower(" + alias +
										StoredTasks.NAME + ") like :" + NAME_TEXT + escape + ')');
				String words = likeLiteral(text.strip().toLowerCase(Locale.ROOT).replaceAll("\\s+", " "));
				query.putParameter(TEXT, '%' + words + '%');
				query.putParameter(NAME_TEXT, '%' + words.replace(" ", "") + '%');
			}
			filter.addAnd(sharedWith(query, userId, groupIds));
			query.addBoundOrdering(StoredTasks.MODULE).addBoundOrdering(StoredTasks.NAME).addBoundOrdering(Bean.USER_ID);
			return heads(query);
		};
		List<StoredHead> heads = persistence.withDocumentPermissionScopes(DocumentPermissionScope.customer, select);
		List<StoredHead> result = new ArrayList<>(heads.size());
		for (StoredHead head : heads) {
			if (isVisible(user, head.sharing(), head.sharedWith(), head.ownerId(), groupIds)) {
				result.add(head);
			}
		}
		return result;
	}

	/**
	 * Returns a text as a {@code like} pattern that matches only itself, its wildcards and the escape character escaped
	 * with {@link #LIKE_ESCAPE}.
	 *
	 * @param text the text; never {@code null}
	 * @return the pattern; never {@code null}
	 */
	static @Nonnull String likeLiteral(@Nonnull String text) {
		StringBuilder result = new StringBuilder(text.length() + 8);
		for (char c : text.toCharArray()) {
			if ((c == LIKE_ESCAPE) || (c == '%') || (c == '_')) {
				result.append(LIKE_ESCAPE);
			}
			result.append(c);
		}
		return result.toString();
	}

	/**
	 * Reads the XML of some rows of the thread's persistence user's customer.
	 *
	 * @param documentName the document that extends {@code admin.StoredDefinition}; never {@code null}
	 * @param bizIds the rows' bizIds; never {@code null}
	 * @return the XML by bizId, without a row that is gone or has none; never {@code null}
	 */
	public static @Nonnull Map<String, String> xmls(@Nonnull String documentName, @Nonnull Collection<String> bizIds) {
		Map<String, String> result = new HashMap<>();
		if (bizIds.isEmpty()) {
			return result;
		}
		Function<Persistence, List<Bean>> select = p -> {
			DocumentQuery query = p.newDocumentQuery(AppConstants.ADMIN_MODULE_NAME, documentName);
			query.addBoundProjection(Bean.DOCUMENT_ID);
			query.addBoundProjection(StoredTasks.XML);
			query.getFilter().addIn(Bean.DOCUMENT_ID, bizIds.toArray());
			return query.projectedResults();
		};
		for (Bean bean : CORE.getPersistence().withDocumentPermissionScopes(DocumentPermissionScope.customer, select)) {
			Object xml = Binder.get(bean, StoredTasks.XML);
			if (xml != null) {
				result.put(bean.getBizId(), xml.toString());
			}
		}
		return result;
	}

	/**
	 * Finds the enabled saved rows of a key's parts, when the user may see them (the predicate of
	 * {@link #visibleSavedHeads}): one, or none, or several only after a write past Skyve, as a save refuses a second.
	 *
	 * @param user the user; never {@code null}
	 * @param documentName the document that extends {@code admin.StoredDefinition}; never {@code null}
	 * @param module the row's module; never {@code null}
	 * @param name the row's name; never {@code null}
	 * @param ownerId the owner's user bizId; never {@code null}
	 * @return the rows; never {@code null}, and empty when there is none, it is disabled, or the user may not see it
	 */
	public static @Nonnull List<StoredRow> saved(@Nonnull User user,
													@Nonnull String documentName,
													@Nonnull String module,
													@Nonnull String name,
													@Nonnull String ownerId) {
		List<StoredRow> rows = enabled(documentName, StoredTasks.SAVED, module, name, ownerId);
		if (rows.isEmpty()) {
			return rows;
		}
		List<String> groupIds = groupIds(CORE.getPersistence(), user.getId());
		List<StoredRow> result = new ArrayList<>(rows.size());
		for (StoredRow row : rows) {
			if (isVisible(user, row.sharing(), row.sharedWith(), row.ownerId(), groupIds)) {
				result.add(row);
			}
		}
		return result;
	}

	/**
	 * Finds the enabled {@code system} rows of a module and name for the user's customer, whoever owns them: one, or
	 * none, or several only after a write past Skyve, as a save refuses a second.
	 *
	 * @param documentName the document that extends {@code admin.StoredDefinition}; never {@code null}
	 * @param module the file definition's module; never {@code null}
	 * @param name the file definition's name; never {@code null}
	 * @return the rows; never {@code null}, and empty when the customer has no enabled override of it
	 */
	public static @Nonnull List<StoredRow> system(@Nonnull String documentName, @Nonnull String module, @Nonnull String name) {
		return enabled(documentName, StoredTasks.SYSTEM, module, name, null);
	}

	/**
	 * Lists what a listing needs of the enabled {@code system} rows of the thread's persistence user's customer, of a
	 * module or of any, whoever owns them, ordered by module and name.
	 *
	 * @param documentName the document that extends {@code admin.StoredDefinition}; never {@code null}
	 * @param module the module the rows must be in, or {@code null} for any
	 * @return the rows; never {@code null}
	 */
	public static @Nonnull List<StoredHead> systemHeads(@Nonnull String documentName, @Nullable String module) {
		Function<Persistence, List<StoredHead>> select = p -> {
			DocumentQuery query = p.newDocumentQuery(AppConstants.ADMIN_MODULE_NAME, documentName);
			for (String binding : HEAD_PROJECTED) {
				query.addBoundProjection(binding);
			}
			DocumentFilter filter = query.getFilter();
			filter.addEquals(StoredTasks.NAMESPACE, StoredTasks.SYSTEM);
			filter.addEquals(StoredTasks.ENABLED, Boolean.TRUE);
			if (module != null) {
				filter.addEquals(StoredTasks.MODULE, module);
			}
			query.addBoundOrdering(StoredTasks.MODULE).addBoundOrdering(StoredTasks.NAME).addBoundOrdering(Bean.DOCUMENT_ID);
			return heads(query);
		};
		return CORE.getPersistence().withDocumentPermissionScopes(DocumentPermissionScope.customer, select);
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
	 * Returns the filter of saved rows a user may see, as far as a query can say: their own, and those shared with them
	 * as a user, through one of their groups, with any role (which {@link #isVisible} then checks) or with the whole
	 * customer.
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
	 * Indicates whether a user may see a saved row: the visibility predicate in full.
	 *
	 * @param user the user; never {@code null}
	 * @param sharing the row's sharing; never {@code null}
	 * @param sharedWith the user, group or role the row is shared with, or {@code null}
	 * @param ownerId the row's owner's bizId; never {@code null}
	 * @param groupIds the bizIds of the user's groups; never {@code null}
	 * @return {@code true} if they may
	 */
	private static boolean isVisible(@Nonnull User user,
										@Nonnull String sharing,
										@Nullable String sharedWith,
										@Nonnull String ownerId,
										@Nonnull List<String> groupIds) {
		String userId = user.getId();
		return switch (sharing) {
			case StoredTasks.CUSTOMER -> true;
			case StoredTasks.USER -> userId.equals(sharedWith);
			case StoredTasks.GROUP -> groupIds.contains(sharedWith);
			case StoredTasks.ROLE -> holds(user, sharedWith);
			default -> false;
		} || userId.equals(ownerId);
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
	 * Finds the enabled rows of a namespace, module and name (and owner, for a saved row) of the thread's customer,
	 * ordered by bizId.
	 *
	 * @param documentName the document; never {@code null}
	 * @param namespace the namespace; never {@code null}
	 * @param module the module; never {@code null}
	 * @param name the name; never {@code null}
	 * @param ownerId the owner's bizId, or {@code null} for any owner
	 * @return the rows: one, none, or several only after a write past Skyve; never {@code null}
	 */
	private static @Nonnull List<StoredRow> enabled(@Nonnull String documentName,
													@Nonnull String namespace,
													@Nonnull String module,
													@Nonnull String name,
													@Nullable String ownerId) {
		Function<Persistence, List<StoredRow>> select = p -> {
			DocumentQuery query = query(p, documentName);
			DocumentFilter filter = query.getFilter();
			filter.addEquals(StoredTasks.NAMESPACE, namespace);
			filter.addEquals(StoredTasks.MODULE, module);
			filter.addEquals(StoredTasks.NAME, name);
			filter.addEquals(StoredTasks.ENABLED, Boolean.TRUE);
			if (ownerId != null) {
				filter.addEquals(Bean.USER_ID, ownerId);
			}
			query.addBoundOrdering(Bean.DOCUMENT_ID);
			return rows(query);
		};
		return CORE.getPersistence().withDocumentPermissionScopes(DocumentPermissionScope.customer, select);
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
	 * Runs a query and reads its rows, a required column with no value giving the row a problem.
	 *
	 * @param query the query; never {@code null}
	 * @return the rows; never {@code null}
	 */
	private static @Nonnull List<StoredRow> rows(@Nonnull DocumentQuery query) {
		List<Bean> beans = query.projectedResults();
		List<StoredRow> result = new ArrayList<>(beans.size());
		for (Bean bean : beans) {
			List<String> missing = new ArrayList<>(1);
			result.add(new StoredRow(bean.getBizId(),
										version(bean),
										required(bean, StoredTasks.MODULE, missing),
										required(bean, StoredTasks.NAME, missing),
										required(bean, StoredTasks.XML, missing),
										required(bean, Bean.USER_ID, missing),
										code(bean, StoredTasks.NAMESPACE, missing),
										Boolean.TRUE.equals(Binder.get(bean, StoredTasks.ENABLED)),
										code(bean, StoredTasks.SHARING, missing),
										(String) Binder.get(bean, StoredTasks.SHARED_WITH),
										code(bean, StoredTasks.STATE, missing),
										(String) Binder.get(bean, StoredTasks.ERRORS_DIGEST),
										(String) Binder.get(bean, StoredTasks.OVERRIDES_DIGEST),
										timestamp(Binder.get(bean, StoredTasks.FILE_CHANGED_TIME)),
										problem(missing)));
		}
		return result;
	}

	/**
	 * Runs a query of {@link #HEAD_PROJECTED} and reads its rows, a required column with no value giving the row a
	 * problem.
	 *
	 * @param query the query; never {@code null}
	 * @return the rows; never {@code null}
	 */
	private static @Nonnull List<StoredHead> heads(@Nonnull DocumentQuery query) {
		List<Bean> beans = query.projectedResults();
		List<StoredHead> result = new ArrayList<>(beans.size());
		for (Bean bean : beans) {
			List<String> missing = new ArrayList<>(1);
			result.add(new StoredHead(bean.getBizId(),
										version(bean),
										required(bean, StoredTasks.MODULE, missing),
										required(bean, StoredTasks.NAME, missing),
										required(bean, Bean.USER_ID, missing),
										code(bean, StoredTasks.SHARING, missing),
										(String) Binder.get(bean, StoredTasks.SHARED_WITH),
										(String) Binder.get(bean, StoredTasks.DESCRIPTION),
										problem(missing)));
		}
		return result;
	}

	/**
	 * Returns a projected row's optimistic lock version.
	 *
	 * @param bean the projected row; never {@code null}
	 * @return the version, or 0 for none
	 */
	private static int version(@Nonnull Bean bean) {
		Object result = Binder.get(bean, PersistentBean.VERSION_NAME);
		return (result instanceof Number number) ? number.intValue() : 0;
	}

	/**
	 * Returns a required text column of a projected row, or the empty text, noting the column, when it has no value
	 * (only a write past Skyve makes one).
	 *
	 * @param bean the projected row; never {@code null}
	 * @param binding the column's binding; never {@code null}
	 * @param missing the columns with no value, added to; never {@code null}
	 * @return the text; never {@code null}
	 */
	private static @Nonnull String required(@Nonnull Bean bean, @Nonnull String binding, @Nonnull List<String> missing) {
		Object result = Binder.get(bean, binding);
		if (result == null) {
			missing.add(binding);
			return "";
		}
		return result.toString();
	}

	/**
	 * Returns the problem of a row with required columns that have no value.
	 *
	 * @param missing the columns; never {@code null}
	 * @return the problem, or {@code null} for none
	 */
	private static @Nullable String problem(@Nonnull List<String> missing) {
		return missing.isEmpty() ? null : "The row has no " + String.join(", ", missing) + ", which only a write past Skyve can make";
	}

	/**
	 * Returns a required enumeration column of a projected row as its code, or the empty text, noting the column, when
	 * it has no value (only a write past Skyve makes one).
	 *
	 * @param bean the projected row; never {@code null}
	 * @param binding the column's binding; never {@code null}
	 * @param missing the columns with no value, added to; never {@code null}
	 * @return the code; never {@code null}
	 */
	private static @Nonnull String code(@Nonnull Bean bean, @Nonnull String binding, @Nonnull List<String> missing) {
		Object result = Binder.get(bean, binding);
		if (result == null) {
			missing.add(binding);
			return "";
		}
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
