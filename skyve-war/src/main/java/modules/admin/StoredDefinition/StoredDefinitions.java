package modules.admin.StoredDefinition;

import java.io.Serializable;
import java.util.ArrayList;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Objects;
import java.util.function.Function;

import org.skyve.CORE;
import org.skyve.domain.Bean;
import org.skyve.domain.app.AppConstants;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.ValidationException;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.agent.StoredDefinitionStore;
import org.skyve.impl.agent.StoredTasks;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Bizlet.DomainValue;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.DocumentPermissionScope;
import org.skyve.metadata.user.Role;
import org.skyve.metadata.user.User;
import org.skyve.persistence.BizQL;
import org.skyve.persistence.Persistence;
import org.skyve.util.Binder;
import org.skyve.util.OWASP;
import org.skyve.util.Util;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import modules.admin.domain.StoredDefinition;
import modules.admin.domain.StoredDefinition.Namespace;
import modules.admin.domain.StoredDefinition.Sharing;

/**
 * What every kind of stored definition shares (P15): the plain-save rules, the derived columns, the sharing rules (P16)
 * and the saves of the {@code Share} and {@code Override} actions, over the generated abstract
 * {@link StoredDefinition}. Skyve finds a Bizlet, an action and a view by the document's own name and never through
 * {@code extends}, so each kind ({@code admin.Task} now) has its own Bizlet and actions, which call these.
 *
 * <p>A plain save (the edit view's, an agent's {@code save}, BizPort) never changes {@code namespace}, {@code sharing}
 * or {@code sharedWith}, and never writes a {@code system} row: only {@code Share} and {@code Override} do, through
 * {@link #saveByAction}, and an agent's call of either is held for a person ({@code agentPolicy human}, decision 78,
 * review M11), so that an agent cannot widen who runs a definition, or rewrite what every user runs, without a person.
 * For the same reason an agent's plain save of the definition of a row shared beyond its owner is refused, naming
 * {@code Share}. A save that only disables a row is a withdrawal, which is neither validated nor derived.
 *
 * <p>Threading: thread-safe; the definition an action is saving is kept per thread.
 */
public final class StoredDefinitions {
	/**
	 * The most targets {@link #shareTargets} lists, so that a customer of many users, groups or roles does not read and
	 * send them all at each render of the view. A target past the cap is still shared with ({@link #checkShare} tests the
	 * target itself), is reached by narrowing the list with {@code shareSearch}, and the target a definition already has
	 * is listed (see {@link #shareTargets}).
	 */
	public static final int MAX_SHARE_TARGETS = 100;

	/** The definition that {@code Share} or {@code Override} is saving on this thread, whose Bizlet lets it change. */
	private static final ThreadLocal<Bean> SAVING_BY_ACTION = new ThreadLocal<>();
	/** The query parameter of a definition's owner. */
	private static final String OWNER = "owner";
	/** The query parameter of the one share target looked for. */
	private static final String TARGET = "target";
	/** The query parameter of the pattern that a share target's name is like, when the search narrows the targets. */
	private static final String SEARCH = "search";
	/** The character that escapes a wildcard of the search in its {@code like} pattern. */
	private static final char LIKE_ESCAPE = '!';
	/** The {@code escape} clause of a {@code like} whose pattern {@link #likeContaining} made. */
	private static final String ESCAPE_CLAUSE = " escape '" + LIKE_ESCAPE + '\'';
	/** The properties that define what a stored definition is and who runs it, which a withdrawal leaves alone. */
	private static final List<String> DEFINING = List.of(StoredDefinition.namespacePropertyName,
															StoredDefinition.modulePropertyName,
															StoredDefinition.namePropertyName,
															StoredDefinition.xmlPropertyName,
															StoredDefinition.sharingPropertyName,
															StoredDefinition.sharedWithPropertyName);
	/** The properties every save derives ({@link #derive}). */
	private static final List<String> DERIVED = List.of(StoredDefinition.versionPropertyName,
															StoredDefinition.descriptionPropertyName,
															StoredDefinition.statePropertyName,
															StoredDefinition.errorsPropertyName,
															StoredDefinition.errorsDigestPropertyName,
															StoredDefinition.validatedTimePropertyName);

	/**
	 * Prevents instances: the helpers are static.
	 */
	private StoredDefinitions() {
		// static
	}

	/**
	 * Saves a definition as {@code Share} or {@code Override} does, so that its Bizlet lets the action's change of
	 * sharing or namespace through ({@link #isSavingByAction}).
	 *
	 * @param <T> the kind of definition
	 * @param bean the definition; never {@code null}
	 * @return the saved definition; never {@code null}
	 */
	public static @Nonnull <T extends StoredDefinition> T saveByAction(@Nonnull T bean) {
		SAVING_BY_ACTION.set(bean);
		try {
			return CORE.getPersistence().save(bean);
		}
		finally {
			SAVING_BY_ACTION.remove();
		}
	}

	/**
	 * Indicates whether {@code Share} or {@code Override} is saving a definition on this thread.
	 *
	 * @param bean the definition; never {@code null}
	 * @return {@code true} if it is
	 */
	public static boolean isSavingByAction(@Nonnull Bean bean) {
		return SAVING_BY_ACTION.get() == bean;
	}

	/**
	 * Refuses a plain save that changes what only the actions may: a new or changed {@code system} row (only
	 * {@code Override} writes one), a new row in any namespace but {@code saved} or shared with anyone, and a change of
	 * an existing row's namespace, sharing or target (only {@code Share} changes sharing). On a row shared beyond its
	 * owner, an agent's change of anything that defines it (its module, name or XML) is refused too, and so is an
	 * agent's enabling of it again, each naming {@code Share}, which applies the change once a person confirms it
	 * (FOR-MIKE-3b 7): a plain save is never held for a person, so without this an agent could rewrite, move or
	 * republish what every user it is shared with runs. An agent's disabling of it narrows what they run and goes
	 * through, as does a person's own save.
	 *
	 * @param bean the definition being saved; never {@code null}
	 * @param user the user saving it, whose {@link User#getActedBy()} names the agent acting for them, if one is;
	 * 			never {@code null}
	 * @throws ValidationException when the save is refused
	 */
	public static void checkPlainSave(@Nonnull StoredDefinition bean, @Nonnull User user) {
		if (isSavingByAction(bean)) {
			return;
		}
		Namespace namespace = bean.getNamespace();
		boolean persisted = bean.isPersisted();
		Map<String, Serializable> original = bean.originalValues();
		if (Namespace.system.equals(namespace) || (persisted && original.containsKey(StoredDefinition.namespacePropertyName))) {
			throw new ValidationException(new Message(StoredDefinition.namespacePropertyName, Util.nullSafeI18n("admin.storedDefinition.systemByOverride")));
		}
		Sharing sharing = bean.getSharing();
		boolean shared = persisted ?
							(original.containsKey(StoredDefinition.sharingPropertyName) || original.containsKey(StoredDefinition.sharedWithPropertyName)) :
							((! Sharing.none.equals(sharing)) || (bean.getSharedWith() != null));
		if (shared) {
			throw new ValidationException(new Message(StoredDefinition.sharingPropertyName, Util.nullSafeI18n("admin.storedDefinition.sharingByShare")));
		}
		// the sharing is the stored one here, as a change of it was refused
		if (persisted && (! Sharing.none.equals(sharing)) && (user.getActedBy() != null)) {
			checkAgentChangeOfShared(bean, original);
		}
	}

	/**
	 * Refuses an agent's plain save of a row shared beyond its owner that changes anything defining it (its module, name
	 * or XML) or enables it again, each naming {@code Share}: see {@link #checkPlainSave}.
	 *
	 * @param bean the shared, persisted definition an agent is saving; never {@code null}
	 * @param original the bean's original values, keyed by the properties the save changes; never {@code null}
	 * @throws ValidationException when the save is refused
	 */
	private static void checkAgentChangeOfShared(@Nonnull StoredDefinition bean, @Nonnull Map<String, Serializable> original) {
		for (String defining : DEFINING) {
			if (original.containsKey(defining)) {
				throw new ValidationException(new Message(defining, Util.nullSafeI18n("admin.storedDefinition.sharedDefinitionByShare")));
			}
		}
		if (Boolean.FALSE.equals(original.get(StoredDefinition.enabledPropertyName)) && Boolean.TRUE.equals(bean.getEnabled())) {
			throw new ValidationException(new Message(StoredDefinition.enabledPropertyName, Util.nullSafeI18n("admin.storedDefinition.sharedEnabledByShare")));
		}
	}

	/**
	 * Refuses an agent's withdrawal ({@link #isWithdrawal}) of a {@code system} row: an override is what every user of
	 * the customer runs in place of the file task, and may exist to narrow it, so withdrawing it can widen what they run.
	 * A person withdraws an override with their own save; an agent deletes it, which a person confirms. (A plain save
	 * that enables a {@code system} row again is not a withdrawal and {@link #checkPlainSave} refuses it, from anyone.)
	 *
	 * @param bean the definition being withdrawn; never {@code null}
	 * @param user the user saving it, whose {@link User#getActedBy()} names the agent acting for them, if one is;
	 * 			never {@code null}
	 * @throws ValidationException when the withdrawal is refused
	 */
	public static void checkWithdrawal(@Nonnull StoredDefinition bean, @Nonnull User user) {
		if (Namespace.system.equals(bean.getNamespace()) && (user.getActedBy() != null)) {
			throw new ValidationException(new Message(StoredDefinition.enabledPropertyName, Util.nullSafeI18n("admin.storedDefinition.systemWithdrawalByPerson")));
		}
	}

	/**
	 * Indicates whether a save only withdraws a stored definition: it sets {@code enabled} to false and changes nothing
	 * that defines it (namespace, module, name, XML, sharing or target). Such a save is neither validated nor derived,
	 * so that an invalid row, or an override (which a plain save never changes otherwise), can be withdrawn; it never
	 * widens what anyone runs.
	 *
	 * @param bean the definition being saved; never {@code null}
	 * @return {@code true} if it does
	 */
	public static boolean isWithdrawal(@Nonnull StoredDefinition bean) {
		if ((! bean.isPersisted()) || (! Boolean.FALSE.equals(bean.getEnabled()))) {
			return false;
		}
		Map<String, Serializable> original = bean.originalValues();
		if (! original.containsKey(StoredDefinition.enabledPropertyName)) {
			return false;
		}
		for (String defining : DEFINING) {
			if (original.containsKey(defining)) {
				return false;
			}
		}
		return true;
	}

	/**
	 * Puts back what an earlier, refused save of the conversation derived on a definition that is now being withdrawn
	 * ({@link #isWithdrawal}): each derived property that changed goes back to its stored value, so that the
	 * withdrawal writes the row as it was, disabled.
	 *
	 * @param bean the definition being withdrawn; never {@code null}
	 * @param kindDerived the properties that the kind's own save derives, such as a task's effect; never {@code null}
	 */
	public static void undoDerived(@Nonnull StoredDefinition bean, @Nonnull String... kindDerived) {
		Map<String, Serializable> original = bean.originalValues();
		List<String> derived = new ArrayList<>(DERIVED);
		derived.addAll(List.of(kindDerived));
		for (String name : derived) {
			if (original.containsKey(name)) {
				Binder.set(bean, name, original.get(name));
			}
		}
	}

	/**
	 * Refuses the delete of a {@code system} row by a user who does not administer the customer's agent tasks: an
	 * override is what every user of the customer runs in place of the file task, so only an
	 * {@code admin.AgentAdministrator} removes one.
	 *
	 * @param bean the definition being deleted; never {@code null}
	 * @param user the user deleting it; never {@code null}
	 * @throws ValidationException when the delete is refused
	 */
	public static void checkDelete(@Nonnull StoredDefinition bean, @Nonnull User user) {
		if (Namespace.system.equals(bean.getNamespace()) && (! StoredDefinitionStore.isAdministrator(user))) {
			throw new ValidationException(new Message(StoredDefinition.namespacePropertyName, Util.nullSafeI18n("admin.storedDefinition.deleteSystemByAdministrator")));
		}
	}

	/**
	 * Sets what a save derives: the version (1 for a new row; for a stored one, the version it was stored with, one more
	 * when the XML changed), the description, and the state of a definition that validated at its save
	 * ({@code valid}, no errors, the digest of none, now). The save's validation refuses a definition that does not
	 * validate, so a saved row is valid when saved. The version is worked out from the stored one, not the bean's, as a
	 * refused save has already run this on the bean: so each saved change of the XML adds exactly one.
	 *
	 * @param bean the definition being saved; never {@code null}
	 * @param description the description its XML gives, or {@code null} when the XML cannot be read
	 */
	public static void derive(@Nonnull StoredDefinition bean, @Nullable String description) {
		if (! bean.isPersisted()) {
			bean.setVersion(Integer.valueOf(1));
		}
		else {
			Map<String, Serializable> original = bean.originalValues();
			Integer version = original.containsKey(StoredDefinition.versionPropertyName) ?
								(Integer) original.get(StoredDefinition.versionPropertyName) :
								bean.getVersion();
			int stored = (version == null) ? 0 : version.intValue();
			bean.setVersion(Integer.valueOf(original.containsKey(StoredDefinition.xmlPropertyName) ? stored + 1 : Math.max(stored, 1)));
		}
		if (description != null) {
			String text = description.strip().replaceAll("\\s+", " ");
			bean.setDescription((text.length() > 500) ? text.substring(0, 497) + "..." : text);
		}
		bean.setState(StoredDefinition.State.valid);
		bean.setErrors(null);
		bean.setErrorsDigest(StoredTasks.digest(""));
		bean.setValidatedTime(new Timestamp());
	}

	/**
	 * Refuses a second {@code system} row of a module and name in the customer, whoever owns either: the unique
	 * constraint of a kind is per owner, so it cannot (review minor 17).
	 *
	 * @param bean the definition being saved; never {@code null}
	 * @param documentName the kind's document, such as {@value StoredTasks#TASK_DOCUMENT_NAME}; never {@code null}
	 * @param e the validation's messages, added to; never {@code null}
	 */
	public static void checkOneSystemRow(@Nonnull StoredDefinition bean, @Nonnull String documentName, @Nonnull ValidationException e) {
		String module = bean.getModule();
		String name = bean.getName();
		if ((! Namespace.system.equals(bean.getNamespace())) || (module == null) || (name == null)) {
			return;
		}
		String bizId = bean.getBizId();
		String bizQL = "select count(bean) from {" + AppConstants.ADMIN_MODULE_NAME + '.' + documentName + "} as bean where bean." +
						StoredTasks.NAMESPACE + " = :namespace and bean." + StoredTasks.MODULE + " = :module and bean." +
						StoredTasks.NAME + " = :name and bean." + Bean.DOCUMENT_ID + " <> :bizId";
		Function<Persistence, Long> count = p -> p.newBizQL(bizQL)
														.putParameter("namespace", Namespace.system)
														.putParameter("module", module)
														.putParameter("name", name)
														.putParameter("bizId", bizId)
														.scalarResult(Long.class);
		Long others = CORE.getPersistence().withDocumentPermissionScopes(DocumentPermissionScope.customer, count);
		if ((others != null) && (others.longValue() > 0)) {
			e.getMessages().add(new Message(StoredDefinition.namePropertyName, Util.nullSafeI18n("admin.storedDefinition.oneSystemRow", OWASP.escapeHtml(module + '.' + name))));
		}
	}

	/**
	 * Returns the customer's modules as the {@code module} attribute's values.
	 *
	 * @param customer the customer; never {@code null}
	 * @return the values; never {@code null}
	 */
	public static @Nonnull List<DomainValue> modules(@Nonnull Customer customer) {
		List<Module> modules = customer.getModules();
		List<DomainValue> result = new ArrayList<>(modules.size());
		for (Module module : modules) {
			result.add(new DomainValue(module.getName(), module.getLocalisedTitle()));
		}
		return result;
	}

	/**
	 * Returns whom a definition may be shared with as its {@code sharing} says (P16), at most
	 * {@value #MAX_SHARE_TARGETS} of them: for {@code user}, the active users of the owner's data group (any of the
	 * customer's, when the owner has none) but the owner, by user name; for {@code group}, the groups the owner belongs
	 * to, by name; for {@code role}, the roles of the customer's modules ({@code <module>.<role>}) in the modules' order,
	 * but only to an {@code admin.AgentAdministrator}; else no one, as private and whole-customer sharing name no one.
	 * The definition's {@code shareSearch}, when it has one, narrows them to those whose name (the user name, group name
	 * or {@code <module>.<role>} the list shows) contains it, case ignored, before the cap is taken: so a target past the
	 * first {@value #MAX_SHARE_TARGETS} is reached by searching for it. When there are more, the first
	 * {@value #MAX_SHARE_TARGETS} are listed, and nothing says that there are more (a dynamic domain cannot); but a
	 * target the definition already has, and may still have, is always listed, so that the view shows its name and a
	 * save of the view keeps it: after the others, in place of the last when the list is full (so the last of a
	 * search's {@value #MAX_SHARE_TARGETS} matches gives way to it, and a narrower search lists it again).
	 *
	 * <p>Complexity: one query for the targets (two for users: the owner's data group, then the users), and, only when
	 * the cap is reached or a search narrowed them without the definition's target, one more for that target.
	 *
	 * @param bean the definition; never {@code null}
	 * @param user the user who shares it; never {@code null}
	 * @return the targets, each the {@code sharedWith} code and its description; never {@code null}
	 */
	public static @Nonnull List<DomainValue> shareTargets(@Nonnull StoredDefinition bean, @Nonnull User user) {
		String search = Util.processStringValue(bean.getShareSearch());
		List<DomainValue> result = targets(bean, user, null, (search == null) ? null : search.toLowerCase(Locale.ROOT));
		String sharedWith = bean.getSharedWith();
		boolean full = (result.size() == MAX_SHARE_TARGETS);
		if ((sharedWith != null) && (full || (search != null)) && (! hasCode(result, sharedWith))) {
			List<DomainValue> current = targets(bean, user, sharedWith, null);
			if (! current.isEmpty()) {
				// after the listed ones, so their order holds
				if (full) {
					result.set(MAX_SHARE_TARGETS - 1, current.get(0));
				}
				else {
					result.add(current.get(0));
				}
			}
		}
		return result;
	}

	/**
	 * Returns whom a definition may be shared with as its {@code sharing} says (see {@link #shareTargets}): the first
	 * {@value #MAX_SHARE_TARGETS} whose name contains the search, or only the one target asked for, when it is one of
	 * them by the same rule.
	 *
	 * @param bean the definition; never {@code null}
	 * @param user the user who shares it; never {@code null}
	 * @param target the one {@code sharedWith} code to look for, or {@code null} for the first targets
	 * @param search the lower-case text that a listed target's name contains, or {@code null} for any name
	 * @return a new, changeable list of the targets, each the {@code sharedWith} code and its description, or an
	 * 			unchangeable empty list when the sharing names no one; never {@code null}
	 */
	private static @Nonnull List<DomainValue> targets(@Nonnull StoredDefinition bean,
														@Nonnull User user,
														@Nullable String target,
														@Nullable String search) {
		Sharing sharing = bean.getSharing();
		String ownerId = Objects.requireNonNull(bean.getBizUserId(), "A stored definition has an owner");
		if (Sharing.user.equals(sharing)) {
			return users(ownerId, target, search);
		}
		if (Sharing.group.equals(sharing)) {
			return groups(ownerId, target, search);
		}
		if (Sharing.role.equals(sharing) && StoredDefinitionStore.isAdministrator(user)) {
			return roles(user.getCustomer(), target, search);
		}
		return List.of();
	}

	/**
	 * Indicates whether domain values hold a code.
	 *
	 * @param values the values; never {@code null}
	 * @param code the code; never {@code null}
	 * @return {@code true} if one has it
	 */
	private static boolean hasCode(@Nonnull List<DomainValue> values, @Nonnull String code) {
		for (DomainValue value : values) {
			if (code.equals(value.getCode())) {
				return true;
			}
		}
		return false;
	}

	/**
	 * Refuses a share that P16 does not allow: of a {@code system} row, or of a stored row whose namespace changed in the
	 * conversation (which would turn an override into a saved task); by a user who neither owns the definition nor
	 * administers agent tasks; with a role or the whole customer by a user who does not administer agent tasks; with no
	 * target, or a target that is not one of those {@link #shareTargets} lists by its rule, whether listed under its cap
	 * or not (the target itself is tested, not the list); or naming a target for private or whole-customer sharing.
	 *
	 * @param bean the definition, with the sharing and target asked for; never {@code null}
	 * @param user the user who shares it; never {@code null}
	 * @throws ValidationException when the share is refused
	 */
	public static void checkShare(@Nonnull StoredDefinition bean, @Nonnull User user) {
		if (Namespace.system.equals(bean.getNamespace()) ||
				(bean.isPersisted() && bean.originalValues().containsKey(StoredDefinition.namespacePropertyName))) {
			throw new ValidationException(new Message(StoredDefinition.sharingPropertyName, Util.nullSafeI18n("admin.storedDefinition.shareSystem")));
		}
		boolean administrator = StoredDefinitionStore.isAdministrator(user);
		if ((! administrator) && (! user.getId().equals(bean.getBizUserId()))) {
			throw new ValidationException(new Message(Util.nullSafeI18n("admin.storedDefinition.shareNotOwner")));
		}
		Sharing sharing = bean.getSharing();
		String sharedWith = bean.getSharedWith();
		if ((Sharing.role.equals(sharing) || Sharing.customer.equals(sharing)) && (! administrator)) {
			throw new ValidationException(new Message(StoredDefinition.sharingPropertyName, Util.nullSafeI18n("admin.storedDefinition.shareWidely")));
		}
		if (Sharing.none.equals(sharing) || Sharing.customer.equals(sharing)) {
			if (sharedWith != null) {
				throw new ValidationException(new Message(StoredDefinition.sharedWithPropertyName, Util.nullSafeI18n("admin.storedDefinition.shareNoTarget")));
			}
			return;
		}
		if ((sharedWith == null) || targets(bean, user, sharedWith, null).isEmpty()) {
			throw new ValidationException(new Message(StoredDefinition.sharedWithPropertyName, Util.nullSafeI18n("admin.storedDefinition.shareTarget")));
		}
	}

	/**
	 * Returns the first {@value #MAX_SHARE_TARGETS} active users of an owner's data group (any of the customer's, when
	 * the owner has none) but the owner whose user name contains the search, by user name, or only the one asked for when
	 * they are one of them by that rule.
	 *
	 * @param ownerId the owner's bizId; never {@code null}
	 * @param target the one user's bizId to look for, or {@code null} for the first users
	 * @param search the lower-case text that a user name contains, or {@code null} for any
	 * @return the users, each their bizId and user name; never {@code null}
	 */
	private static @Nonnull List<DomainValue> users(@Nonnull String ownerId, @Nullable String target, @Nullable String search) {
		String user = "{" + AppConstants.ADMIN_MODULE_NAME + '.' + AppConstants.USER_DOCUMENT_NAME + '}';
		Persistence persistence = CORE.getPersistence();
		return persistence.withDocumentPermissionScopes(DocumentPermissionScope.customer, p -> {
			String dataGroupId = p.newBizQL("select bean.dataGroup.bizId from " + user + " as bean where bean.bizId = :" + OWNER)
									.putParameter(OWNER, ownerId)
									.scalarResult(String.class);
			StringBuilder bizQL = new StringBuilder(256);
			bizQL.append("select bean.bizId, bean.").append(AppConstants.USER_NAME_ATTRIBUTE_NAME).append(" from ").append(user)
					.append(" as bean where bean.bizId <> :").append(OWNER).append(" and (bean.inactive is null or bean.inactive = false)");
			if (dataGroupId != null) {
				bizQL.append(" and bean.dataGroup.bizId = :dataGroup");
			}
			if (target != null) {
				bizQL.append(" and bean.bizId = :").append(TARGET);
			}
			if (search != null) {
				bizQL.append(" and lower(bean.").append(AppConstants.USER_NAME_ATTRIBUTE_NAME).append(") like :").append(SEARCH).append(ESCAPE_CLAUSE);
			}
			bizQL.append(" order by bean.").append(AppConstants.USER_NAME_ATTRIBUTE_NAME);
			BizQL query = p.newBizQL(bizQL.toString()).putParameter(OWNER, ownerId);
			if (dataGroupId != null) {
				query.putParameter("dataGroup", dataGroupId);
			}
			return values(search(target(query, target), search).setMaxResults(MAX_SHARE_TARGETS).tupleResults());
		});
	}

	/**
	 * Returns the first {@value #MAX_SHARE_TARGETS} groups an owner belongs to whose name contains the search, by name,
	 * or only the one asked for when the owner belongs to it.
	 *
	 * @param ownerId the owner's bizId; never {@code null}
	 * @param target the one group's bizId to look for, or {@code null} for the first groups
	 * @param search the lower-case text that a group's name contains, or {@code null} for any
	 * @return the groups, each its bizId and name; never {@code null}
	 */
	private static @Nonnull List<DomainValue> groups(@Nonnull String ownerId, @Nullable String target, @Nullable String search) {
		String bizQL = "select g.bizId, g.name from {" + AppConstants.ADMIN_MODULE_NAME + '.' + AppConstants.USER_DOCUMENT_NAME +
						"} as u inner join u." + AppConstants.GROUPS_ATTRIBUTE_NAME + " as g where u.bizId = :" + OWNER +
						((target == null) ? "" : " and g.bizId = :" + TARGET) +
						((search == null) ? "" : " and lower(g.name) like :" + SEARCH + ESCAPE_CLAUSE) + " order by g.name";
		Function<Persistence, List<DomainValue>> select = p -> values(search(target(p.newBizQL(bizQL).putParameter(OWNER, ownerId), target), search)
																			.setMaxResults(MAX_SHARE_TARGETS)
																			.tupleResults());
		return CORE.getPersistence().withDocumentPermissionScopes(DocumentPermissionScope.customer, select);
	}

	/**
	 * Puts the one target a query looks for, if it looks for one.
	 *
	 * @param query the query, naming {@value #TARGET} when there is a target; never {@code null}
	 * @param target the target, or {@code null} for none
	 * @return the query; never {@code null}
	 */
	private static @Nonnull BizQL target(@Nonnull BizQL query, @Nullable String target) {
		return (target == null) ? query : query.putParameter(TARGET, target);
	}

	/**
	 * Puts the pattern that a target's name is like, if a search narrows the targets: the search's own wildcards match
	 * only themselves, and it is never part of the query's text.
	 *
	 * @param query the query, naming {@value #SEARCH} when there is a search; never {@code null}
	 * @param search the lower-case text that a target's name contains, or {@code null} for none
	 * @return the query; never {@code null}
	 */
	private static @Nonnull BizQL search(@Nonnull BizQL query, @Nullable String search) {
		return (search == null) ? query : query.putParameter(SEARCH, likeContaining(search));
	}

	/**
	 * Returns a {@code like} pattern that matches any text containing a text: its {@code %}, {@code _} and
	 * {@value #LIKE_ESCAPE} escaped with {@value #LIKE_ESCAPE} (the query's {@code escape} clause), between {@code %}s.
	 * SQL Server's {@code like} also reads {@code [...]} as a class of characters, which is not escaped (Oracle refuses
	 * an escape before an ordinary character), so there a search with {@code [} may match more names than it says, but
	 * only among the targets the share rule already allows.
	 *
	 * @param text the text; never {@code null}
	 * @return the pattern; never {@code null}
	 */
	private static @Nonnull String likeContaining(@Nonnull String text) {
		int length = text.length();
		StringBuilder result = new StringBuilder(length + 8).append('%');
		for (int i = 0; i < length; i++) {
			char c = text.charAt(i);
			if ((c == '%') || (c == '_') || (c == LIKE_ESCAPE)) {
				result.append(LIKE_ESCAPE);
			}
			result.append(c);
		}
		return result.append('%').toString();
	}

	/**
	 * Returns the first {@value #MAX_SHARE_TARGETS} roles of the customer's modules whose name, {@code <module>.<role>},
	 * contains the search, in the modules' order, or only the one asked for when the customer has it.
	 *
	 * @param customer the customer; never {@code null}
	 * @param target the one role to look for, as {@code <module>.<role>}, or {@code null} for the first roles
	 * @param search the lower-case text that a role's name contains, or {@code null} for any
	 * @return the roles; never {@code null}
	 */
	private static @Nonnull List<DomainValue> roles(@Nonnull Customer customer, @Nullable String target, @Nullable String search) {
		List<DomainValue> result = new ArrayList<>();
		for (Module module : customer.getModules()) {
			String moduleName = module.getName();
			for (Role role : module.getRoles()) {
				String name = moduleName + '.' + role.getName();
				if (((target == null) || target.equals(name)) && ((search == null) || name.toLowerCase(Locale.ROOT).contains(search))) {
					result.add(new DomainValue(name, name));
				}
			}
		}
		return (result.size() > MAX_SHARE_TARGETS) ? new ArrayList<>(result.subList(0, MAX_SHARE_TARGETS)) : result;
	}

	/**
	 * Returns a query's rows of code and description as domain values.
	 *
	 * @param rows the rows, each a code and a description; never {@code null}
	 * @return the values; never {@code null}
	 */
	private static @Nonnull List<DomainValue> values(@Nonnull List<Object[]> rows) {
		List<DomainValue> result = new ArrayList<>(rows.size());
		for (Object[] row : rows) {
			result.add(new DomainValue((String) row[0], (String) row[1]));
		}
		return result;
	}
}
