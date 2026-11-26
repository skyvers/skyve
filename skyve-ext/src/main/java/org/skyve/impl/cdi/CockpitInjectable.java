package org.skyve.impl.cdi;

import java.io.Serializable;
import java.util.List;

import org.skyve.EXT;
import org.skyve.cockpit.Cockpit;
import org.skyve.domain.app.admin.Notification;
import org.skyve.domain.app.admin.Reminder;
import org.skyve.domain.types.Timestamp;
import org.skyve.metadata.user.User;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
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
	public long countUnreadNotifications(@Nonnull User user) {
		return EXT.getCockpit().countUnreadNotifications(user);
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull List<Notification> getNotifications(@Nonnull User user, @Nullable Timestamp before, int maxResults) {
		return EXT.getCockpit().getNotifications(user, before, maxResults);
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public boolean markNotificationRead(@Nonnull User user, @Nonnull String notificationId) {
		return EXT.getCockpit().markNotificationRead(user, notificationId);
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public int markAllNotificationsRead(@Nonnull User user) {
		return EXT.getCockpit().markAllNotificationsRead(user);
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull List<Reminder> getUnfiredReminders(@Nonnull User user) {
		return EXT.getCockpit().getUnfiredReminders(user);
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nullable Reminder getReminder(@Nonnull User owner, @Nonnull String reminderId) {
		return EXT.getCockpit().getReminder(owner, reminderId);
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull Reminder newReminder(@Nonnull User owner) {
		return EXT.getCockpit().newReminder(owner);
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull Reminder saveReminder(@Nonnull Reminder reminder) {
		return EXT.getCockpit().saveReminder(reminder);
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public boolean deleteReminder(@Nonnull User owner, @Nonnull String reminderId) {
		return EXT.getCockpit().deleteReminder(owner, reminderId);
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nullable Reminder remindAgain(@Nonnull User user, @Nonnull String notificationId, @Nonnull Timestamp due) {
		return EXT.getCockpit().remindAgain(user, notificationId, due);
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull List<Reminder> getDueReminders() {
		return EXT.getCockpit().getDueReminders();
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull Notification fireReminder(@Nonnull Reminder reminder) {
		return EXT.getCockpit().fireReminder(reminder);
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public int purgeReadNotifications() {
		return EXT.getCockpit().purgeReadNotifications();
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public int deleteFiredReminders() {
		return EXT.getCockpit().deleteFiredReminders();
	}
}
