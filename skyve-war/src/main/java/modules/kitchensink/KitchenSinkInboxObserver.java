package modules.kitchensink;

import org.skyve.EXT;
import org.skyve.metadata.controller.Observer;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.user.User;

import jakarta.annotation.Nonnull;
import jakarta.servlet.http.HttpSession;

/**
 * Registers the kitchen sink's inbox provider, {@link KitchenSinkInbox}, for a customer, as an application registers
 * its own: declared in the customer XML, {@code <observers><observer
 * className="modules.kitchensink.KitchenSinkInboxObserver"/></observers>}. The {@code demo} customer declares it.
 *
 * <p>Thread-safe: holds no state.
 */
public class KitchenSinkInboxObserver implements Observer {
	/**
	 * Registers the provider for the customer. A second call replaces the first registration, so the customer still
	 * has one kitchen sink provider.
	 *
	 * @param customer	The customer starting.
	 */
	@Override
	public void startup(@Nonnull Customer customer) {
		EXT.getCockpit().addInboxProvider(customer, KitchenSinkInbox.INSTANCE);
	}

	/**
	 * Does nothing: the provider needs no data.
	 *
	 * @param customer	The customer.
	 */
	@Override
	public void dataTierReady(@Nonnull Customer customer) {
		// nothing to do
	}

	/**
	 * Removes the provider from the customer.
	 *
	 * @param customer	The customer shutting down.
	 */
	@Override
	public void shutdown(@Nonnull Customer customer) {
		EXT.getCockpit().removeInboxProvider(customer, KitchenSinkInbox.PROVIDER_NAME);
	}

	/**
	 * Does nothing.
	 *
	 * @param customer	The customer.
	 */
	@Override
	public void beforeBackup(@Nonnull Customer customer) {
		// nothing to do
	}

	/**
	 * Does nothing.
	 *
	 * @param customer	The customer.
	 */
	@Override
	public void afterBackup(@Nonnull Customer customer) {
		// nothing to do
	}

	/**
	 * Does nothing: the provider's state is in memory, not in the data restored.
	 *
	 * @param customer	The customer.
	 */
	@Override
	public void beforeRestore(@Nonnull Customer customer) {
		// nothing to do
	}

	/**
	 * Does nothing.
	 *
	 * @param customer	The customer.
	 */
	@Override
	public void afterRestore(@Nonnull Customer customer) {
		// nothing to do
	}

	/**
	 * Does nothing.
	 *
	 * @param user	The user who signed in.
	 * @param session	Their session.
	 */
	@Override
	public void login(@Nonnull User user, @Nonnull HttpSession session) {
		// nothing to do
	}

	/**
	 * Does nothing: what the provider holds for a user outlasts their session.
	 *
	 * @param user	The user whose session ends.
	 * @param session	Their session.
	 */
	@Override
	public void logout(@Nonnull User user, @Nonnull HttpSession session) {
		// nothing to do
	}
}
