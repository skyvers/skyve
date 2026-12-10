package org.skyve.sail.engine;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.UUID;
import java.util.function.Supplier;

import org.skyve.EXT;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentPrincipal;
import org.skyve.agent.AgentScope;
import org.skyve.domain.messages.SecurityException;
import org.skyve.impl.metadata.repository.ProvidedRepositoryFactory;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.user.Role;
import org.skyve.metadata.user.User;
import org.skyve.sail.SailUsers;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Reaches the agent engine in this JVM: each call goes to the agent service ({@link EXT#getAgentService()}) as the
 * signed-in user's agent, in the thread's persistence, whose transaction it rolls back and begins again after.
 *
 * <p><b>Sign in.</b> A sign in loads the user as a sign-in does, checks the password against the stored hash, and builds
 * an {@link AgentPrincipal} for the user in-process, acted by {@value SailEngineExecutor#ACTED_BY} (the user's
 * {@link UserImpl#setActedBy(String) actedBy} too, so the audit records it), with no token; the user becomes the
 * thread's persistence user, which the engine requires. It refuses whom a token's sign-in refuses
 * ({@code DefaultAgentService.authenticate}) where that makes sense in-process: the public user and a user who must
 * change their password. A user signed in with registered roles gets exactly those roles, which must be roles the
 * database gives it (here the endpoint is the server, so a role the database does not give would be real authority);
 * any other user keeps the database's roles. A wrong password, an unknown or an inactive user is refused, and nobody is
 * then signed in. With no customer, the user signs in to the customer of the thread's persistence user from before
 * the first sign in, who is put back when the automation ends.
 *
 * <p>Threading: not thread-safe; one per executor, on the thread that runs the script.
 */
public final class InProcessAgentEndpoint implements AgentEndpoint {
	/** The signed-in agent, or {@code null} when no one is signed in. */
	private @Nullable AgentPrincipal principal;
	/** The thread's persistence user from before the first sign in, put back when the automation ends. */
	private @Nullable User userBeforeSignIn;

	/**
	 * Creates an endpoint with no one signed in.
	 */
	public InProcessAgentEndpoint() {
		// no one is signed in until signIn
	}

	/**
	 * Signs in (see the class comment).
	 *
	 * @param customerName the customer, or {@code null} for the customer of the thread's user from before the first
	 * 			sign in
	 * @param userName the user name; never {@code null}
	 * @param password the password; never {@code null}
	 * @param roleNames the registered roles, or {@code null} for the database's
	 * @return why the user is refused, or {@code null} if signed in
	 * @throws IllegalStateException if the thread's persistence has no user, or a registered role is not one the
	 * 			database gives the user
	 */
	@Override
	public @Nullable String signIn(@Nullable String customerName,
									@Nonnull String userName,
									@Nonnull String password,
									@Nullable List<String> roleNames) {
		AbstractPersistence persistence = AbstractPersistence.get();
		User before = userBeforeSignIn;
		if (before == null) {
			before = Objects.requireNonNull(persistence.getUser(), "The thread's persistence has no user to run SAIL as");
			userBeforeSignIn = before;
		}
		String customer = (customerName == null) ?
							Objects.requireNonNull(before.getCustomerName(), "The user to run SAIL as has no customer") :
							customerName;
		principal = null;
		UserImpl user = loadUser(customer, userName, password);
		String refusal = (user == null) ? "The user name or password is not correct" : refusedToAgents(user);
		if ((user == null) || (refusal != null)) {
			persistence.setUser(before);
			return refusal;
		}
		UserImpl agentUser = user;
		if (roleNames != null) {
			agentUser = SailUsers.userWithRoles(user, roleNames);
			requireDatabaseRoles(user, agentUser, roleNames);
			ProvidedRepositoryFactory.getNullSafe().resetMenus(agentUser);
		}
		agentUser.setActedBy(SailEngineExecutor.ACTED_BY);
		AgentPrincipal agent = new AgentPrincipal(agentUser,
													"sail:" + UUID.randomUUID(),
													SailEngineExecutor.ACTED_BY,
													Set.of(AgentScope.read, AgentScope.write));
		principal = agent;
		persistence.setUser(agent.user());
		return null;
	}

	/**
	 * Says why a token's sign-in would refuse a user, where that makes sense in-process, as
	 * {@code DefaultAgentService.authenticate} does (its checks are private to it): the public user, and a user who must
	 * change their password. A user who cannot {@link UserImpl#canUseAgents() use agents} is not refused: the test
	 * customer lists no agent roles, so every script would be refused, and the principal is a test principal on a test
	 * database (decision D23).
	 *
	 * @param user the user; never {@code null}
	 * @return why the user is refused, or {@code null} if not
	 */
	private static @Nullable String refusedToAgents(@Nonnull UserImpl user) {
		if (ProvidedRepositoryFactory.isPublicUser(user, ProvidedRepositoryFactory.getNullSafe())) {
			return "The public user may not use agents";
		}
		if (user.isPasswordChangeRequired()) {
			return "The user must change their password first";
		}
		return null;
	}

	/**
	 * Requires the roles registered for a user to be roles the database gives the user: here the endpoint is the
	 * server, so a role the database does not give would become real authority, which no token could have.
	 *
	 * @param user the user as the database gives it; never {@code null}
	 * @param agentUser the user with its registered roles; never {@code null}
	 * @param roleNames the registered roles' names; never {@code null}
	 * @throws IllegalStateException if a registered role is not one the database gives the user
	 */
	private static void requireDatabaseRoles(@Nonnull UserImpl user, @Nonnull UserImpl agentUser, @Nonnull List<String> roleNames) {
		Customer customer = user.getCustomer();
		List<String> extra = new ArrayList<>();
		for (Module module : customer.getModules()) {
			String moduleName = module.getName();
			for (Role role : module.getRoles()) {
				String roleName = role.getName();
				if (agentUser.isInRole(moduleName, roleName) && (! user.isInRole(moduleName, roleName))) {
					extra.add(moduleName + '.' + roleName);
				}
			}
		}
		if (! extra.isEmpty()) {
			throw new IllegalStateException(String.format("The roles registered for %s %s include %s, which the database does not give them",
															user.getName(), roleNames, extra));
		}
	}

	/**
	 * Loads a user as a sign-in does and checks the password against the stored hash.
	 *
	 * @param customerName the customer; never {@code null}
	 * @param userName the user name; never {@code null}
	 * @param password the password typed; never {@code null}
	 * @return the user with its roles, menus and data scope, or {@code null} if the user is unknown, inactive, has no
	 * 			roles, or the password is wrong
	 */
	private static @Nullable UserImpl loadUser(@Nonnull String customerName, @Nonnull String userName, @Nonnull String password) {
		ProvidedRepository repository = ProvidedRepositoryFactory.getNullSafe();
		UserImpl result;
		try {
			result = repository.retrieveUser(customerName + '/' + userName);
		}
		catch (@SuppressWarnings("unused") SecurityException | MetaDataException e) {
			// an inactive user, a user with no roles, or no such customer: refused as a sign in refuses them
			return null;
		}
		if (result == null) {
			return null;
		}
		String hash = result.getPasswordHash();
		return ((hash != null) && EXT.checkPassword(password, hash)) ? result : null;
	}

	/**
	 * Forgets the agent; the thread's persistence user stays the agent's user until the automation ends.
	 */
	@Override
	public void signOut() {
		principal = null;
	}

	/**
	 * Forgets the agent and puts the thread's persistence user from before the first sign in back.
	 */
	@Override
	public void endAutomation() {
		principal = null;
		User before = userBeforeSignIn;
		if (before != null) {
			AbstractPersistence.get().setUser(before);
			userBeforeSignIn = null;
		}
	}

	/**
	 * Calls the agent service's tool as the signed-in agent.
	 *
	 * @param tool the tool; never {@code null}
	 * @param arguments the arguments; never {@code null}
	 * @return the service's answer; never {@code null}
	 * @throws IllegalStateException if no one is signed in
	 */
	@Override
	public @Nonnull AgentAnswer call(@Nonnull String tool, @Nonnull Map<String, Object> arguments) {
		AgentPrincipal agent = signedIn();
		return inTransaction(agent, () -> EXT.getAgentService().call(agent, tool, arguments));
	}

	/**
	 * Confirms a hold through the agent service, as the signed-in agent.
	 *
	 * @param id the hold's id; never {@code null}
	 * @param tool the held call's tool; never {@code null}
	 * @param arguments the held call's arguments; never {@code null}
	 * @return the service's answer; never {@code null}
	 * @throws IllegalStateException if no one is signed in
	 */
	@Override
	public @Nonnull AgentAnswer confirm(@Nonnull String id, @Nonnull String tool, @Nonnull Map<String, Object> arguments) {
		AgentPrincipal agent = signedIn();
		return inTransaction(agent, () -> EXT.getAgentService().confirm(agent, id, tool, arguments));
	}

	/**
	 * Answers a question through the agent service, as the signed-in agent.
	 *
	 * @param id the question's id; never {@code null}
	 * @param code the button chosen, or {@code null} to decline
	 * @param tool the tool of the call that asked; never {@code null}
	 * @param arguments the arguments of the call that asked; never {@code null}
	 * @return the service's answer; never {@code null}
	 * @throws IllegalStateException if no one is signed in
	 */
	@Override
	public @Nonnull AgentAnswer answer(@Nonnull String id, @Nullable String code, @Nonnull String tool, @Nonnull Map<String, Object> arguments) {
		AgentPrincipal agent = signedIn();
		return inTransaction(agent, () -> EXT.getAgentService().answer(agent, id, code, tool, arguments));
	}

	/**
	 * Returns the signed-in agent.
	 *
	 * @return the agent; never {@code null}
	 * @throws IllegalStateException if no one is signed in
	 */
	private @Nonnull AgentPrincipal signedIn() {
		AgentPrincipal result = principal;
		if (result == null) {
			throw new IllegalStateException("No one is signed in: a <login/> must succeed first");
		}
		return result;
	}

	/**
	 * Calls the agent service as the agent's user, then rolls the thread's transaction back and begins another.
	 *
	 * @param agent the signed-in agent; never {@code null}
	 * @param service the call; never {@code null}
	 * @return the service's answer; never {@code null}
	 */
	private static @Nonnull AgentAnswer inTransaction(@Nonnull AgentPrincipal agent, @Nonnull Supplier<AgentAnswer> service) {
		AbstractPersistence persistence = AbstractPersistence.get();
		persistence.setUser(agent.user());
		try {
			return service.get();
		}
		finally {
			// a write tool ended the thread's transaction; a read tool leaves it to the caller, who rolls it back
			persistence.rollback();
			persistence.begin();
		}
	}
}
