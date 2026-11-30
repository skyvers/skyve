package org.skyve.impl.cdi;

import java.io.Serializable;
import java.util.Collection;

import org.skyve.EXT;
import org.skyve.cockpit.Cockpit;
import org.skyve.cockpit.InboxLink;
import org.skyve.cockpit.InboxProvider;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.user.User;

import jakarta.annotation.Nonnull;
import jakarta.enterprise.inject.Alternative;

/**
 * Stateless CDI proxy for {@link Cockpit}, so that CDI beans can write {@code @Inject Cockpit cockpit;}.
 *
 * <p>Delegates every call to {@link EXT#getCockpit()}, so a serialized reference remains valid across session
 * passivation and activation, and a replacement installed on the singleton is used at once.
 */
@Alternative
public class CockpitInjectable implements Cockpit, Serializable {
	private static final long serialVersionUID = -4061322475620944719L;

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull NotificationBuilder notify(@Nonnull User recipient) {
		return EXT.getCockpit().notify(recipient);
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull ReminderBuilder remind(@Nonnull User owner) {
		return EXT.getCockpit().remind(owner);
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public void addInboxProvider(@Nonnull Customer customer, @Nonnull InboxProvider provider) {
		EXT.getCockpit().addInboxProvider(customer, provider);
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public void removeInboxProvider(@Nonnull Customer customer, @Nonnull String name) {
		EXT.getCockpit().removeInboxProvider(customer, name);
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public void inboxChanged(@Nonnull User user) {
		EXT.getCockpit().inboxChanged(user);
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public void inboxChanged(@Nonnull Collection<String> userIds) {
		EXT.getCockpit().inboxChanged(userIds);
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public boolean canOpen(@Nonnull User user, @Nonnull InboxLink link) {
		return EXT.getCockpit().canOpen(user, link);
	}
}
