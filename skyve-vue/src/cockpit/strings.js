/**
 * The cockpit's i18n keys, with their English text.
 *
 * This is the one list of the keys the panel reads from the `strings` map it is given by
 * `SKYVE.cockpit.mount(element, {strings})`. Skyve's i18n bundles hold the real text; the English here is used only by
 * the dev page (`dev.html`), and is never imported by the production entry. `{0}` is replaced with the first argument.
 * skyve-vue's unit tests (test/cockpit-*.test.js) assert some of these English texts: change them together.
 * No value may depend on leading or trailing spaces: Java's .properties loading drops leading whitespace, so the panel
 * puts any spaces around a value itself (as around cockpit.separator).
 */
export const ENGLISH = Object.freeze({
	'cockpit.title': 'Cockpit',
	'cockpit.close': 'Close the cockpit',
	'cockpit.button': 'Cockpit',
	'cockpit.button.unread': 'Cockpit, {0} unread',
	'cockpit.resize': 'Resize the cockpit ({0} pixels wide): drag, or use the left and right arrow keys',
	'cockpit.tabs': 'Cockpit sections',
	'cockpit.tab.assistant': 'Assistant',
	'cockpit.tab.messages': 'Messages',
	'cockpit.tab.inbox': 'Inbox',
	'cockpit.tab.activity': 'Activity',
	// read only by screen readers, after the tab's name
	'cockpit.tab.unread': '{0} unread',
	'cockpit.coming': 'Coming in a later release.',
	'cockpit.loading': 'Loading',
	'cockpit.error.network': 'The cockpit could not reach the server.',
	'cockpit.error.server': 'The server could not do that (status {0}).',
	'cockpit.error.unexpected': 'The server answered something the cockpit did not expect.',
	'cockpit.error.dismiss': 'Dismiss',
	'cockpit.separator': '·',
	'cockpit.record': 'The record',
	'cockpit.notifications': 'Notifications',
	'cockpit.notifications.none': 'No notifications',
	'cockpit.notifications.more': 'Show more',
	'cockpit.notifications.markAllRead': 'Mark all read',
	'cockpit.notifications.markRead': 'Mark read',
	// read only by screen readers, straight after an unread notification's title (so it starts with its own comma)
	'cockpit.notifications.unread': ', unread',
	'cockpit.reminders': 'Reminders',
	'cockpit.reminders.new': 'New reminder',
	'cockpit.reminders.edit': 'Edit reminder',
	'cockpit.reminders.delete': 'Delete reminder',
	'cockpit.reminders.due': 'Due {0}',
	'cockpit.reminders.overdue': 'Overdue, due {0}',
	'cockpit.reminders.when': 'When',
	'cockpit.reminders.text': 'Remind me to',
	'cockpit.reminders.save': 'Save',
	'cockpit.reminders.cancel': 'Cancel',
	'cockpit.reminders.required': 'Enter when and what to remind you of.',
	'cockpit.reminders.savedUnlisted': 'The reminder was saved, but the reminders could not be shown again: {0}',
	'cockpit.remindAgain': 'Remind me again',
	'cockpit.remindAgain.hour': 'In an hour',
	'cockpit.remindAgain.tomorrow': 'Tomorrow at 9:00',
	'cockpit.remindAgain.nextWeek': 'This time next week',
	'cockpit.remindAgain.choose': 'Choose a time',
	'cockpit.remindAgain.when': 'Remind me at',
	'cockpit.remindAgain.required': 'Choose when to be reminded.',
	'cockpit.remindAgain.past': 'Choose a time in the future.'
});
