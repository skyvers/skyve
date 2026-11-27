package org.skyve.impl.metadata.repository;

import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.user.User;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Static factory that provides access to the singleton {@link ProvidedRepository}.
 *
 * <p>The framework installs exactly one {@code ProvidedRepository} instance for the
 * lifetime of the application.  Callers obtain it via
 * {@link org.skyve.impl.metadata.repository.ProvidedRepositoryFactory#get()} rather than
 * constructing one directly.  The factory hides the concrete implementation from
 * framework code that only needs the repository contract.
 *
 * <p>Threading: the singleton reference is written once during bootstrap and read
 * without synchronisation thereafter; the write must complete-before-read (e.g. via
 * application server startup guarantees) to avoid a data race.
 *
 * @see ProvidedRepository
 */
public abstract class ProvidedRepositoryFactory implements ProvidedRepository {
	private static ProvidedRepository repository;
	
	/**
	 * Default constructor
	 * Prevent external instantiation.
	 */
	protected ProvidedRepositoryFactory() {
		// nothing to do here
	}

	/**
	 * Get the default repository or the session repository if set.
	 *
	 * <p>There is no repository before bootstrap installs one or after shutdown clears it.
	 * Code that runs while the application is up uses {@link #getNullSafe()} instead.
	 *
	 * @return the configured repository instance, or {@code null} if none is installed
	 */
	public static @Nullable ProvidedRepository get() {
		return repository;
	}

	/**
	 * Get the default repository or the session repository if set, failing if there is none.
	 *
	 * @return the configured repository instance
	 * @throws IllegalStateException if Skyve has not been bootstrapped (or has been shut down)
	 */
	public static @Nonnull ProvidedRepository getNullSafe() {
		ProvidedRepository result = repository;
		if (result == null) {
			throw new IllegalStateException("There is no Skyve repository - Skyve has not been bootstrapped or has been shut down");
		}
		return result;
	}
    
	/**
	 * Indicates whether a default repository has been installed.
	 *
	 * @return {@code true} when bootstrap has configured the repository singleton
	 */
	public static boolean isConfigured() {
		return repository != null;
	}

	/**
	 * Set the default repository.
	 *
	 * <p>Side effects: replaces the process-wide repository reference read by
	 * {@link #get()} and by repository-dependent static helpers.
	 *
	 * @param repository the repository implementation to expose globally, or {@code null} to clear it
	 */
	public static void set(@Nullable ProvidedRepository repository) {
		ProvidedRepositoryFactory.repository = repository;
	}
	
	/**
	 * Clear the default repository reference.
	 *
	 * <p>Intended for shutdown purposes only.
	 * After this method is called, {@link #get()} will return {@code null}
	 * until a new repository is set.
	 */
	public static void clear() {
		ProvidedRepositoryFactory.repository = null;
	}
	
	
	/**
	 * Creates a transient user identity from a login principal string.
	 *
	 * <p>Supports principals in either {@code customer/user} format or plain
	 * {@code user} format. When {@code UtilImpl.CUSTOMER} is configured, that value
	 * overrides any customer portion parsed from the principal.
	 *
	 * @param userPrincipal the authenticated principal name; may be {@code null}
	 * @return a populated {@link UserImpl}, or {@code null} when {@code userPrincipal} is {@code null}
	 */
	public static @Nullable UserImpl setCustomerAndUserFromPrincipal(@Nullable String userPrincipal) {
		UserImpl result = null;
		if (userPrincipal != null) {
			result = new UserImpl();

			// There are 3 login situations 
			// 1. Java EE web login is used and a username which includes the customer is received eg "bizhub/mike".
			// 2. Java EE web login is used but the "CUSTOMER" parameter is set in web.xml - every login should be for this customer.
			// 3. Single Sign On (SPNEGO/KERBEROS) is used - every login is the same as the network name eg "sandsm.bizhub.com.au" and "CUSTOMER" parameter is set in web.xml
			int slashIndex = userPrincipal.indexOf('/');
			if (slashIndex >= 0) {
				String customerName = userPrincipal.substring(0, slashIndex);
				String userName = userPrincipal.substring(slashIndex + 1);
				result.setName(userName);
				result.setCustomerName(customerName);
			}
			else {
				result.setName(userPrincipal);
			}
			if (UtilImpl.CUSTOMER != null) {
				result.setCustomerName(UtilImpl.CUSTOMER);
			}
		}
		
		return result;
	}

	/**
	 * Determines whether a user is their customer's public user: the user the customer's configuration names, by
	 * user name. Skyve's renderers and the cockpit refuse that user things a signed-in user gets, as anyone can sign
	 * in with its credentials.
	 *
	 * <p>Cost: Skyve's repository keeps each customer's answer to
	 * {@link ProvidedRepository#retrievePublicUserName(String)} for 30 minutes, so this usually costs a map lookup; a
	 * miss is a query on a database connection of its own.
	 *
	 * <p>Fails closed: when the repository cannot find out, this throws, so that the caller fails rather than takes
	 * the user for an ordinary one.
	 *
	 * @param user the user
	 * @param publicUserRepository the repository that knows the customer's public user name
	 * @return {@code true} when the user is the customer's public user; {@code false} for a user with no customer
	 * @throws org.skyve.domain.messages.DomainException when the repository cannot find out the customer's public user
	 */
	public static boolean isPublicUser(@Nonnull User user, @Nonnull ProvidedRepository publicUserRepository) {
		String customerName = user.getCustomerName();
		if (customerName == null) {
			return false;
		}

		String publicUserName = publicUserRepository.retrievePublicUserName(customerName);
		return (publicUserName != null) && publicUserName.equals(user.getName());
	}
}
