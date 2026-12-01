/**
 * The cockpit: the panel on every signed-in page that holds a user's notifications and reminders, messages and inbox
 * items (and, in a later phase, the assistant).
 *
 * <p>{@link org.skyve.cockpit.Cockpit} is the service facade, obtained through {@link org.skyve.EXT#getCockpit()}.
 * Application code notifies and reminds users with
 * {@link org.skyve.cockpit.Cockpit#notify(org.skyve.metadata.user.User)} and
 * {@link org.skyve.cockpit.Cockpit#remind(org.skyve.metadata.user.User)}. What the panel reads and changes is Skyve's
 * own, {@code org.skyve.impl.cockpit.InternalCockpit}, which the same implementation provides. The cockpit is switched
 * on per customer by the {@code <cockpitRoles>} of the customer XML.
 *
 * <p><b>The inbox.</b> An application supplies the things that wait for a user to act on as an
 * {@link org.skyve.cockpit.InboxProvider}, which it registers for each customer from an
 * {@link org.skyve.metadata.controller.Observer} declared in the customer XML:
 *
 * <pre>
 * public void startup(Customer customer) {
 * 	EXT.getCockpit().addInboxProvider(customer, TimesheetsToApprove.INSTANCE);
 * }
 *
 * public void shutdown(Customer customer) {
 * 	EXT.getCockpit().removeInboxProvider(customer, TimesheetsToApprove.NAME);
 * }
 * </pre>
 *
 * <p>The provider counts a user's items ({@link org.skyve.cockpit.InboxProvider#count(org.skyve.metadata.user.User)})
 * and returns them a page at a time ({@link org.skyve.cockpit.InboxPage}) as {@link org.skyve.cockpit.InboxItem}s of
 * plain text, each with an {@link org.skyve.cockpit.InboxLink} to the record or list where it is actioned. It runs as
 * the signed-in user, with that user's own permissions, and must be thread-safe, quick and read-only. It leaves out what
 * the user can open in no UX/UI, which
 * {@link org.skyve.cockpit.Cockpit#canOpen(org.skyve.metadata.user.User, org.skyve.cockpit.InboxLink)} tells it, in both
 * the count and the items; the UX/UI in use never decides whose work an item is. When a user's
 * items change, the application calls
 * {@link org.skyve.cockpit.Cockpit#inboxChanged(org.skyve.metadata.user.User)}, which forgets the user's cached count
 * and pushes to their panel once the change commits.
 *
 * @see org.skyve.cockpit.Cockpit
 * @see org.skyve.cockpit.InboxProvider
 */
package org.skyve.cockpit;
