package org.skyve.impl.cockpit;

import java.util.HashMap;
import java.util.Map;
import java.util.Set;
import java.util.TreeSet;
import java.util.function.Function;

import org.skyve.CORE;
import org.skyve.domain.app.AppConstants;
import org.skyve.impl.metadata.customer.CustomerImpl;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.repository.customer.CustomerModuleRoleMetaData;
import org.skyve.impl.metadata.repository.customer.CustomerRoleMetaData;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.customer.CustomerRole;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.user.DocumentPermissionScope;
import org.skyve.metadata.user.User;
import org.skyve.persistence.Persistence;
import org.skyve.util.logging.SkyveLoggerFactory;
import org.slf4j.Logger;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Decides who is an eligible recipient of the cockpit's messages, the one check that every call which picks,
 * notifies or mails a person applies: a user of the customer who is active, holds a cockpit role
 * of their own or through a group ({@link User#canUseCockpit()}) and is not the customer's public user.
 *
 * <p>Make one for each request or job run, for the customer it works in. The customer's public user name is looked
 * up once, when it is made, and a failed lookup fails closed: the constructor throws, so the request fails (500) and
 * changes nothing, or the job skips the customer's run, rather than take the public user for an ordinary one.
 *
 * <p>A user is resolved from their id as they are now, not as a session holds them, as the cockpit's job resolves a
 * reminder's owner: their user name by a query on the calling thread's persistence
 * ({@link org.skyve.CORE#getPersistence()}), with customer-wide document permission scopes and restricted to the
 * customer, then their roles and document permissions by {@link ProvidedRepository#populatePermissions(User)}, which
 * answers {@code false} for a user who is inactive or has no roles. Not by
 * {@link ProvidedRepository#retrieveUser(String)}, which also builds every module's menu for the user. A user who has no
 * language takes the customer's. A {@link MetaDataException} while reading the roles (a role of a module the customer
 * lacks, or no data store connection) makes the user not eligible, with a warning, so that one such person does not
 * fail the call that asked about them; this fails closed.
 *
 * <p>Each answer is kept for the life of the instance, so asking about one user twice (a mention, then the
 * notification) costs nothing more.
 *
 * <p>Not thread-safe: an instance belongs to one request or run, on one thread.
 */
final class CockpitEligibility {
	private static final Logger LOGGER = SkyveLoggerFactory.getLogger(CockpitEligibility.class);

	/** The name of the parameter that {@link #holdsACockpitRole(String)} takes: {@link #cockpitRoleNames(CustomerImpl)}. */
	static final String COCKPIT_ROLE_NAMES = "cockpitRoleNames";

	private static final String SELECT_USER_NAME = "select bean." + AppConstants.USER_NAME_ATTRIBUTE_NAME + " from {" +
													AppConstants.ADMIN_MODULE_NAME + '.' + AppConstants.USER_DOCUMENT_NAME +
													"} as bean where bean.bizCustomer = :customer and bean.bizId = :bizId";

	/** The customer this instance judges users of. */
	private final String customerName;
	/** The customer's public user name, or {@code null} when it has none. */
	private final @Nullable String publicUserName;
	/** The answers so far, by user id: the resolved user, or {@code null} for one who is not eligible. */
	private final Map<String, User> recipients = new HashMap<>();

	/**
	 * Creates one for a customer, looking up its public user name.
	 *
	 * <p>Cost: one {@link ProvidedRepository#retrievePublicUserName(String)}, which Skyve's repository keeps for a while,
	 * so it is usually a map lookup and otherwise a query on a connection of its own.
	 *
	 * @param customerName	The customer whose users to judge: the signed-in user's, or the customer a job runs for. The
	 * 						calling thread's persistence must have a user of this customer, as the user names are read
	 * 						through it.
	 * @throws org.skyve.domain.messages.DomainException	when the customer's public user cannot be found out.
	 */
	CockpitEligibility(@Nonnull String customerName) {
		this.customerName = customerName;
		publicUserName = ProvidedRepositoryFactory.getNullSafe().retrievePublicUserName(customerName);
	}

	/**
	 * Returns the customer's public user name, as looked up when this was made, for a query that leaves the public
	 * user out itself (the user directory's).
	 *
	 * @return	The public user's user name, without the customer, or {@code null} when the customer has none.
	 */
	@Nullable String getPublicUserName() {
		return publicUserName;
	}

	/**
	 * Resolves a user who is an eligible recipient: a user of this customer, active, holding a cockpit role, and not
	 * the customer's public user.
	 *
	 * <p>Cost: for a user not asked about before, one query for their user name and, unless they are the public user
	 * or not of this customer, {@link ProvidedRepository#populatePermissions(User)} (a query for their roles on a
	 * connection of the repository's own); nothing for one asked about before.
	 *
	 * @param userId	The user's id.
	 * @return	The user, with their roles and permissions as they are now, their customer's language when they have none,
	 * 			and no menus, or {@code null} when they are not an eligible recipient (including when there is no such
	 * 			user in this customer).
	 */
	@Nullable User recipient(@Nonnull String userId) {
		if (recipients.containsKey(userId)) {
			return recipients.get(userId);
		}
		User result = resolve(userId);
		recipients.put(userId, result);
		return result;
	}

	/**
	 * Resolves a user whom another user may choose (a mention, a direct thread's other person, a channel's member): an
	 * eligible recipient ({@link #recipient(String)}) who is in the chooser's data group when the chooser has one.
	 *
	 * <p>Cost: as {@link #recipient(String)}.
	 *
	 * @param chooser	The user who chooses, of this customer.
	 * @param userId	The id of the user chosen.
	 * @return	The user chosen, or {@code null} when they are not an eligible recipient or not in the chooser's data
	 * 			group.
	 */
	@Nullable User recipientChosenBy(@Nonnull User chooser, @Nonnull String userId) {
		User result = recipient(userId);
		String dataGroupId = chooser.getDataGroupId();
		if ((result != null) && (dataGroupId != null) && (! dataGroupId.equals(result.getDataGroupId()))) {
			return null;
		}
		return result;
	}

	/**
	 * Returns the role names that give a user the cockpit when they or one of their groups hold one, as
	 * {@code admin.UserRole} and {@code admin.GroupRole} store them: the customer's cockpit roles
	 * ({@link CustomerImpl#getCockpitRoles()}, as {@code module.role}), and the names of the customer's own roles that
	 * include one of them, which are stored by name alone.
	 *
	 * <p>Cost: O(r) in the customer's roles and the module roles they include.
	 *
	 * @param customer	The customer.
	 * @return	A new set of role names, empty when the customer has no cockpit roles.
	 */
	static @Nonnull Set<String> cockpitRoleNames(@Nonnull CustomerImpl customer) {
		Set<String> cockpitRoles = customer.getCockpitRoles();
		Set<String> result = new TreeSet<>(cockpitRoles);
		for (CustomerRole role : customer.getRoles()) {
			for (CustomerModuleRoleMetaData moduleRole : ((CustomerRoleMetaData) role).getRoles()) {
				if (cockpitRoles.contains(moduleRole.getModuleName() + '.' + moduleRole.getName())) {
					result.add(role.getName());
					break;
				}
			}
		}
		return result;
	}

	/**
	 * Returns a BizQL condition that a user holds a cockpit role, of their own or through a group, for a query that
	 * names the user {@code alias} and puts {@link #COCKPIT_ROLE_NAMES} as {@link #cockpitRoleNames(CustomerImpl)}. It
	 * is the role part of {@link #recipient(String)}, for a query that must leave out who is not eligible, so that the
	 * people it counts or limits are those who qualify.
	 *
	 * @param alias	The alias of {@code admin.User} in the query.
	 * @return	The condition, in brackets.
	 */
	static @Nonnull String holdsACockpitRole(@Nonnull String alias) {
		String admin = "{" + AppConstants.ADMIN_MODULE_NAME + '.';
		return "(exists (select r.bizId from " + admin + AppConstants.USER_ROLE_DOCUMENT_NAME + "} as r where r.parent.bizId = " +
				alias + ".bizId and r." + AppConstants.ROLE_NAME_ATTRIBUTE_NAME + " in (:" + COCKPIT_ROLE_NAMES + "))" +
				" or exists (select gr.bizId from " + admin + AppConstants.USER_DOCUMENT_NAME + "} as u inner join u." +
				AppConstants.GROUPS_ATTRIBUTE_NAME + " as g inner join g." + AppConstants.ROLES_ATTRIBUTE_NAME + " as gr where u.bizId = " +
				alias + ".bizId and gr." + AppConstants.ROLE_NAME_ATTRIBUTE_NAME + " in (:" + COCKPIT_ROLE_NAMES + ")))";
	}

	/**
	 * Resolves a user and decides whether they are an eligible recipient, without the answers kept.
	 *
	 * @param userId	The user's id.
	 * @return	The user, or {@code null} when they are not an eligible recipient.
	 */
	private @Nullable User resolve(@Nonnull String userId) {
		Function<Persistence, String> selectUserName = p -> p.newBizQL(SELECT_USER_NAME)
																.putParameter("customer", customerName)
																.putParameter("bizId", userId)
																.scalarResult(String.class);
		String userName = CORE.getPersistence().withDocumentPermissionScopes(DocumentPermissionScope.customer, selectUserName);
		// the public user is left out by name, so it costs no lookup of its roles
		if ((userName == null) || userName.equals(publicUserName)) {
			return null;
		}
		UserImpl result = ProvidedRepositoryFactory.setCustomerAndUserFromPrincipal(customerName + '/' + userName);
		try {
			// false for one who is inactive or has no roles: not an error, just not a recipient
			if ((result == null) || (! ProvidedRepositoryFactory.getNullSafe().populatePermissions(result))) {
				return null;
			}
		}
		catch (MetaDataException e) {
			// a role of a module the customer lacks: this person cannot be judged, and the call goes on without them
			LOGGER.warn("User {} is not an eligible cockpit recipient, as their roles could not be read", userId, e);
			return null;
		}
		if (result.getLanguageTag() == null) {
			result.setLanguageTag(result.getCustomer().getLanguageTag());
		}
		return result.canUseCockpit() ? result : null;
	}
}
