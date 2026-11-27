/**
 * The cockpit: the panel on every signed-in page that holds a user's notifications and reminders (and, in later
 * phases, messages, inbox items and the assistant).
 *
 * <p>{@link org.skyve.cockpit.Cockpit} is the service facade, obtained through {@link org.skyve.EXT#getCockpit()}.
 * Application code notifies and reminds users with
 * {@link org.skyve.cockpit.Cockpit#notify(org.skyve.metadata.user.User)} and
 * {@link org.skyve.cockpit.Cockpit#remind(org.skyve.metadata.user.User)}. What the panel reads and changes is Skyve's
 * own, {@code org.skyve.impl.cockpit.InternalCockpit}, which the same implementation provides. The cockpit is switched
 * on per customer by the {@code <cockpitRoles>} of the customer XML.
 *
 * @see org.skyve.cockpit.Cockpit
 */
package org.skyve.cockpit;
