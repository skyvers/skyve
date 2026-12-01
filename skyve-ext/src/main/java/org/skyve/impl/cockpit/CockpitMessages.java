package org.skyve.impl.cockpit;

import java.util.List;
import java.util.Map;

import org.skyve.domain.app.admin.MessageThread;
import org.skyve.domain.types.Timestamp;
import org.skyve.metadata.user.User;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The cockpit's messages, for Skyve's {@code CockpitServlet}: direct messages, private channels and record threads,
 * with mentions, unread counters and the user directory. One method per {@code /cockpit} call, named after the call.
 * Not for applications, which get nothing new for messages yet; reached through {@link InternalCockpit#messages()}.
 *
 * <p><b>Transactions and pushes.</b> Each method follows {@link InternalCockpit}'s contract: it runs in the calling
 * thread's persistence and transaction ({@link org.skyve.CORE#getPersistence()}), with customer-wide document
 * permission scopes because no role has privileges on the message documents, and restricts every read and write to the
 * user's customer and to what the user may see. A read by id is a query with the customer and the user's membership in
 * its {@code where}, except the read check of a record thread, which retrieves the record and asks
 * {@link User#canReadBean(String, String, String, String, String, String)}. No method commits or pushes: each returns a
 * {@link CockpitResult} holding the answer and the pushes, and the servlet commits and then sends them, so that a
 * failed commit pushes nothing. The pushes say only what changed, never content:
 * {@code new PushMessage().cockpit(InternalCockpit.MESSAGES_CHANGED, threadId).user(id)} to the members of a thread
 * that changed, and {@code new PushMessage().cockpit(Cockpit.ACTIVITY).user(id)} to each user whose notifications
 * changed.
 *
 * <p><b>Refusals and failures.</b> A request the user can be told about is answered as a refusal
 * ({@link CockpitResult#refused(int, String)}), which the servlet rolls back: 400 for a bad value, 403 for a call the
 * user may not make, 404 for a thread or message the user cannot reach, 409 for a change the rules no longer allow. The
 * text is that of a {@code cockpit.server.*} i18n key in the user's language, whose only argument is ever a number
 *. An unknown thread and one the user may not read are the same 404 ({@code noSuchThread}), so ids
 * cannot be probed; a record thread whose record the user can no longer read is too. Anything that throws fails the
 * request, which the servlet rolls back whole. In particular, two concurrent first posts to the same pair of users or
 * the same record, or two concurrent adds of the same member, are kept single by the documents' unique constraints: the
 * second throws {@link org.skyve.domain.messages.UniqueConstraintViolationException}, which the servlet answers 409
 * with its "changed while you were working" text, and trying again finds the first one's thread.
 *
 * <p><b>The user.</b> Every method takes the signed-in user first: one the servlet has already let in, who can use the
 * cockpit ({@link User#canUseCockpit()}) and is not their customer's public user. Every person the user chooses or
 * notifies must be an eligible recipient (the one check, {@code CockpitEligibility}: of the user's customer, active,
 * holding a cockpit role, and not the customer's public user); a person the user chooses must also be in the user's
 * data group, when the user has one. The email digest reads a recipient's threads as that
 * recipient, through {@link #thread}, {@link #messages} and {@link #preferences}, with the user that
 * {@code CockpitEligibility} resolved, on a persistence whose user is of the recipient's customer; those calls change
 * nothing and push nothing.
 *
 * <p><b>Answers.</b> Answers are JSON bodies as maps, lists and values: each map a {@link java.util.LinkedHashMap}
 * holding every key of its shape, in the order shown, with {@code null} for a value that is absent (never a missing
 * key, so not {@code Map.of}, which refuses nulls and has no order); times as ISO 8601 strings in UTC
 * ({@link java.time.Instant#toString()}), ids as strings and counts as numbers. The shapes:
 * <pre>
 * thread:    {"id", "kind": "direct" | "channel" | "record", "name",
 *             "members": 3, "member": true | false, "owner": true | false,
 *             "unread": 2, "muted": false, "notifyAll": false, "last": time,
 *             "about": {"module", "document", "bizId", "bizKey", "deleted": true | false} | null}
 * threads:   {"items": [thread...], "more": true | false}
 * member:    {"id", "name", "owner": true | false}
 * members:   {"items": [member...]}
 * message:   {"id", "thread", "author": {"id", "name"}, "text": string | null,
 *             "mentions": [{"id", "name"}...],
 *             "about": {"module", "document", "bizId", "bizKey"} | null,
 *             "created": time, "edited": time | null,
 *             "deleted": true | false, "editableUntil": time | null}
 * messages:  {"items": [message...], "more": true | false, "readUpTo": time | null}
 * user:      {"id", "name", "canMention": true | false, "reason": null | "not_member" | "cannot_read"}
 * users:     {"items": [user...]}
 * posted:    {"message": message, "thread": thread,
 *             "dropped": [{"id", "name": string | null,
 *                          "reason": "not_member" | "cannot_read" | "direct" | "limit" | "ineligible"}...]}
 * preferences: {"digest": true | false}
 * </pre>
 * <ul>
 * <li>A thread's {@code name} is a channel's title, the other person's name in a direct thread, or the record's
 * bizKey. {@code member} is {@code false} only for a reader of a record thread who has not joined it, whose
 * {@code unread} is 0. {@code last} is the thread's last message time, the creation time of an empty channel.</li>
 * <li>A message's {@code text} is {@code null} exactly when {@code deleted} is {@code true}: a member never receives
 * the text of a deleted message, whatever the stores hold. {@code editableUntil} is set only on the user's own
 * message while its edit window ({@link MessageLimits#EDIT_WINDOW_MINUTES}) is open and it is not archived.</li>
 * <li>A directory entry carries the person's id and name only (no email, user name or roles).</li>
 * <li>A dropped mention's {@code name} is given only for a person the user may choose (an eligible recipient in the
 * user's data group, as the directory holds), and is {@code null} otherwise, so that ids cannot be probed for
 * names.</li>
 * </ul>
 * The calls that change something and have no shape of their own answer {@code {}}. The servlet adds to each
 * {@code about} its {@code access}, and to each message its {@code links},
 * {@code {"<module>.<document>": {"module", "document", "access"}}} for the record links in its text: where the user can open those documents' records in the request's UX/UI (see
 * {@link CockpitLinks}), as these methods know of no request.
 *
 * <p><b>Paging.</b> Lists page newest first by a time and then bizId, both descending, and the next
 * page starts strictly after the last item shown: pass its time and bizId as {@code before} and {@code beforeId}. The
 * servlet refuses a bad page itself ({@code badPage}), so these methods throw {@link IllegalArgumentException} when
 * only one of {@code before} and {@code beforeId} is given, or {@code limit} is not 1 to
 * {@link MessageLimits#MAX_PAGE_SIZE}.
 *
 * <p>Thread-safe: implementations hold no mutable state.
 */
public interface CockpitMessages {
	/**
	 * The i18n key of the 404 refusal of a thread the user cannot reach, which the servlet also answers for an id that
	 * cannot be one, so that the two cannot be told apart.
	 */
	public static final String NO_SUCH_THREAD = "cockpit.server.noSuchThread";

	/**
	 * The i18n key of the 404 refusal of a message the user cannot reach, which the servlet also answers for an id that
	 * cannot be one.
	 */
	public static final String NO_SUCH_MESSAGE = "cockpit.server.noSuchMessage";

	/**
	 * Holds a record that a message or a request names: its module, document and bizId, as the client sent them. A
	 * record thread is found by the retrieved bean's own module and document, not by these names.
	 *
	 * @param moduleName	The module's name.
	 * @param documentName	The document's name.
	 * @param bizId	The record's bizId.
	 */
	record RecordReference(@Nonnull String moduleName, @Nonnull String documentName, @Nonnull String bizId) {
		// the reference only
	}

	/**
	 * Counts the user's unread messages, the Messages tab's part of the cockpit's badge ({@code GET /cockpit/counts}):
	 * the sum of the user's unread counters over the threads they are a member of and have not muted.
	 *
	 * @param user	The signed-in user.
	 * @return	The number of unread messages.
	 */
	long countUnreadMessages(@Nonnull User user);

	/**
	 * Answers {@code GET /cockpit/threads}: the threads the user is a member of, most recent message first.
	 * Threads with no message are left out, except channels.
	 *
	 * @param user	The signed-in user.
	 * @param q	Text to match, ignoring case, against a channel's title, the other person's name in a direct thread
	 * 			and the record's bizKey in a record thread, in the query; {@code null} or blank for every thread.
	 * @param before	The {@code last} time of the last thread shown, or {@code null} for the first page.
	 * @param beforeId	The id of the last thread shown, or {@code null} for the first page.
	 * @param limit	The most threads to answer.
	 * @return	{@code threads}, with no pushes.
	 */
	@Nonnull CockpitResult<Map<String, Object>> threads(@Nonnull User user,
															@Nullable String q,
															@Nullable Timestamp before,
															@Nullable String beforeId,
															int limit);

	/**
	 * Answers {@code GET /cockpit/threads/{id}}: one thread, for a member or a reader of a record thread.
	 *
	 * @param user	The signed-in user.
	 * @param threadId	The thread's id.
	 * @return	{@code thread}, with no pushes; or 404 {@code noSuchThread}.
	 */
	@Nonnull CockpitResult<Map<String, Object>> thread(@Nonnull User user, @Nonnull String threadId);

	/**
	 * Answers {@code GET /cockpit/threads/record}: the thread of a record the user can read, for "This record".
	 *
	 * @param user	The signed-in user.
	 * @param about	The record.
	 * @return	{@code {"thread": thread | null}}, {@code null} when the record has no thread yet, with no pushes; or
	 * 			404 {@code noSuchThread} when the user cannot read the record, or it is not found or not persistent.
	 */
	@Nonnull CockpitResult<Map<String, Object>> recordThread(@Nonnull User user, @Nonnull RecordReference about);

	/**
	 * Answers {@code POST /cockpit/threads}: creates a direct thread or a channel. A direct thread with the same other
	 * person is answered when there is one already. The user owns a new channel and is a member of it. Each person
	 * named must be an eligible recipient in the user's data group (when the user has one). Record threads are made
	 * by their first post, not here.
	 *
	 * @param user	The signed-in user.
	 * @param kind	{@link MessageThread.Kind#direct} or {@link MessageThread.Kind#channel}.
	 * @param title	A channel's title, 1 to {@link MessageLimits#MAX_CHANNEL_TITLE_LENGTH} characters once trimmed;
	 * 				ignored for a direct thread.
	 * @param userIds	For a direct thread, the other person's id alone; for a channel, the members besides the user.
	 * @return	{@code thread}, with {@code messages} (the thread's id) pushed to every member, the user included; or
	 * 			400 {@code badRequest} for a record kind or a direct thread not naming exactly one other person, 400
	 * 			{@code channelTitle}, 400 {@code cannotAdd} for a person who is not eligible (or is the user, for a
	 * 			direct thread), or 409 {@code channelFull} beyond {@link MessageLimits#MAX_CHANNEL_MEMBERS} members.
	 */
	@Nonnull CockpitResult<Map<String, Object>> createThread(@Nonnull User user,
																@Nonnull MessageThread.Kind kind,
																@Nullable String title,
																@Nonnull List<String> userIds);

	/**
	 * Answers {@code GET /cockpit/threads/{id}/messages}: a page of a thread's messages, newest first, for a member or
	 * a reader of a record thread. Access is checked before either store is read. Marks nothing read.
	 *
	 * @param user	The signed-in user.
	 * @param threadId	The thread's id.
	 * @param before	The {@code created} time of the last message shown, or {@code null} for the newest page.
	 * @param beforeId	The id of the last message shown, or {@code null} for the newest page.
	 * @param limit	The most messages to answer.
	 * @return	{@code messages}, whose {@code readUpTo} is the member's last read time as it stands ({@code null} for a
	 * 			reader who is not a member), with no pushes; or 404 {@code noSuchThread}.
	 */
	@Nonnull CockpitResult<Map<String, Object>> messages(@Nonnull User user,
															@Nonnull String threadId,
															@Nullable Timestamp before,
															@Nullable String beforeId,
															int limit);

	/**
	 * Answers {@code POST /cockpit/threads/{id}/read}: marks the thread read for a member (their last read time now,
	 * their counter 0, by one update), and their notifications that link to the thread read. Does nothing for a
	 * reader who is not a member.
	 *
	 * @param user	The signed-in user.
	 * @param threadId	The thread's id.
	 * @return	{@code {}}, with {@code messages} (the thread's id) and {@code activity} pushed to the user when they
	 * 			are a member; or 404 {@code noSuchThread}.
	 */
	@Nonnull CockpitResult<Map<String, Object>> markRead(@Nonnull User user, @Nonnull String threadId);

	/**
	 * Answers {@code POST /cockpit/messages}: posts a message to a thread, or to a record, finding or creating the
	 * record's thread, in the caller's transaction. Each mention is judged again, whatever the client sent; one that
	 * fails is dropped with its reason and the message still posts with its text as typed. A {@code link} the user
	 * cannot read is left off and the message posts without it.
	 *
	 * @param user	The signed-in user, the author.
	 * @param threadId	The thread to post to, or {@code null} to post to {@code about}.
	 * @param about	The record whose thread to post to, or {@code null} to post to {@code threadId}.
	 * @param text	The text as typed, stored as it is.
	 * @param mentionedUserIds	The ids of the people the text mentions, in the order typed.
	 * @param link	The record the message links to ({@code @this}), or {@code null}.
	 * @return	{@code posted}, with {@code messages} (the thread's id) pushed to every member, the author included, and
	 * 			{@code activity} to each person notified; or 400 {@code oneTarget} unless exactly one of
	 * 			{@code threadId} and {@code about} is given, 400 {@code messageBlank} for a text that is blank once
	 * 			trimmed, 400 {@code messageTooLong} beyond {@link MessageLimits#MAX_TEXT_LENGTH} characters, 400
	 * 			{@code badRequest} for a text holding a NUL character, or 404 {@code noSuchThread}.
	 */
	@Nonnull CockpitResult<Map<String, Object>> post(@Nonnull User user,
														@Nullable String threadId,
														@Nullable RecordReference about,
														@Nonnull String text,
														@Nonnull List<String> mentionedUserIds,
														@Nullable RecordReference link);

	/**
	 * Answers {@code POST /cockpit/messages/{id}/edit}: replaces the text of the user's own message inside its edit
	 * window, and the excerpt of every notification of it. The mentions and who was notified do not change.
	 *
	 * @param user	The signed-in user, who must be the author.
	 * @param messageId	The message's id.
	 * @param text	The new text, validated as for {@link #post}.
	 * @return	{@code message}, with {@code messages} (the thread's id) pushed to every member and {@code activity} to
	 * 			each person whose notification changed; or 404 {@code noSuchMessage} for a message the user cannot
	 * 			reach (also another author's message that is only in the archive, and the user's own archive-only message
	 * 			in a thread they have left, as the archive is searched only for the user's own messages in their
	 * 			threads), 403 {@code notAuthor} for another author's message in the database, 409 {@code windowClosed} once the window has closed or the message is
	 * 			archived (the only call refused for the window), or the text refusals of {@link #post}.
	 */
	@Nonnull CockpitResult<Map<String, Object>> edit(@Nonnull User user, @Nonnull String messageId, @Nonnull String text);

	/**
	 * Answers {@code POST /cockpit/messages/{id}/delete}: deletes the user's own message, at any time. A delete is
	 * never refused for the edit window: inside it (less than {@link MessageLimits#EDIT_WINDOW_MINUTES} minutes after
	 * posting, and not archived) the row is removed, so the message never reaches the archive; outside it, or once the
	 * message is archived even inside those minutes, an {@code admin.MessageDeletion} is written and the row and any
	 * archive line are kept, so the message is hidden as deleted from every member's read of either store, and its
	 * content stays for auditors. Deleting a message already hidden changes nothing more. Either way
	 * its notifications are removed and the unread counters that counted it are lowered.
	 *
	 * @param user	The signed-in user, who must be the author.
	 * @param messageId	The message's id.
	 * @return	{@code {}}, with {@code messages} (the thread's id) pushed to every member and {@code activity} to each
	 * 			person whose notification was removed; or 404 {@code noSuchMessage} (also another author's message that
	 * 			is only in the archive, and the user's own archive-only message in a thread they have left, as for
	 * 			{@link #edit}), or 403 {@code notAuthor} for another author's message in the database.
	 */
	@Nonnull CockpitResult<Map<String, Object>> delete(@Nonnull User user, @Nonnull String messageId);

	/**
	 * Answers {@code POST /cockpit/threads/{id}/settings}: changes a member's own settings of a thread.
	 *
	 * @param user	The signed-in user, a member.
	 * @param threadId	The thread's id.
	 * @param muted	Whether the thread notifies the user of nothing and is left out of their badge, or {@code null} to
	 * 				leave it.
	 * @param notifyAll	Whether every message of the thread notifies the user, or {@code null} to leave it.
	 * @return	{@code {}}, with {@code messages} (the thread's id) pushed to the user; or 404 {@code noSuchThread}.
	 */
	@Nonnull CockpitResult<Map<String, Object>> settings(@Nonnull User user,
															@Nonnull String threadId,
															@Nullable Boolean muted,
															@Nullable Boolean notifyAll);

	/**
	 * Answers {@code POST /cockpit/threads/{id}/join}: makes a reader of a record thread a member, with their last
	 * read time now and their counter 0. Joining a thread the user is a member of already changes nothing.
	 *
	 * @param user	The signed-in user.
	 * @param threadId	The thread's id.
	 * @return	{@code {}}, with {@code messages} (the thread's id) pushed to the user; or 404 {@code noSuchThread}, or
	 * 			400 {@code badRequest} for a thread that is not a record thread.
	 */
	@Nonnull CockpitResult<Map<String, Object>> join(@Nonnull User user, @Nonnull String threadId);

	/**
	 * Answers {@code POST /cockpit/threads/{id}/leave}: ends the user's membership, and deletes their notifications
	 * that link to the thread.
	 *
	 * @param user	The signed-in user, a member.
	 * @param threadId	The thread's id.
	 * @return	{@code {}}, with {@code messages} (the thread's id) pushed to the members, the user included; or 404
	 * 			{@code noSuchThread}, 400 {@code badRequest} for a direct thread, which nobody leaves, or 409
	 * 			{@code ownerCannotLeave} for a channel's owner.
	 */
	@Nonnull CockpitResult<Map<String, Object>> leave(@Nonnull User user, @Nonnull String threadId);

	/**
	 * Answers {@code GET /cockpit/threads/{id}/members}: a thread's members, by name, for a member or a reader of a
	 * record thread.
	 *
	 * @param user	The signed-in user.
	 * @param threadId	The thread's id.
	 * @return	{@code members}, with no pushes; or 404 {@code noSuchThread}.
	 */
	@Nonnull CockpitResult<Map<String, Object>> members(@Nonnull User user, @Nonnull String threadId);

	/**
	 * Answers {@code POST /cockpit/threads/{id}/members}: the owner of a channel adds and removes members. A person
	 * added must be an eligible recipient in the owner's data group (when the owner has one), and gets a membership
	 * with their last read time a second before now (times have whole seconds, so a message of this second is unread
	 * for them) and their counter 0, and reads the channel's earlier messages. A person removed
	 * loses access at once, and their notifications that link to the channel are deleted. Adding a member or removing
	 * a person who is not one changes nothing, and a member named in {@code add} is not judged again, so a member who
	 * has since become ineligible does not refuse the change.
	 *
	 * @param user	The signed-in user, the channel's owner.
	 * @param threadId	The channel's id.
	 * @param add	The ids of the people to add.
	 * @param remove	The ids of the members to remove.
	 * @return	{@code {}}, with {@code messages} (the thread's id) pushed to the members before and after; or 404
	 * 			{@code noSuchThread} for a thread the user is not a member of, 403 {@code notOwner} for a member who
	 * 			is not the owner of a channel, 400 {@code cannotAdd}, 409 {@code ownerCannotLeave} for a removal of
	 * 			the owner, or 409 {@code channelFull} beyond {@link MessageLimits#MAX_CHANNEL_MEMBERS} members.
	 */
	@Nonnull CockpitResult<Map<String, Object>> changeMembers(@Nonnull User user,
																@Nonnull String threadId,
																@Nonnull List<String> add,
																@Nonnull List<String> remove);

	/**
	 * Answers {@code POST /cockpit/threads/{id}/owner}: the owner of a channel hands it to another member.
	 *
	 * @param user	The signed-in user, the channel's owner.
	 * @param threadId	The channel's id.
	 * @param newOwnerUserId	The id of the member who becomes its owner.
	 * @return	{@code {}}, with {@code messages} (the thread's id) pushed to the members; or 404 {@code noSuchThread}
	 * 			for a thread the user is not a member of, 403 {@code notOwner} for a member who is not the owner of a
	 * 			channel, or 400 {@code cannotAdd} for a new owner who is not another member, or is a member who is no
	 * 			longer an eligible recipient in the owner's data group.
	 */
	@Nonnull CockpitResult<Map<String, Object>> handOver(@Nonnull User user,
															@Nonnull String threadId,
															@Nonnull String newOwnerUserId);

	/**
	 * Answers {@code GET /cockpit/users}: the user directory, for {@code @} mentions and for choosing people (plan
	 * decisions 23 and 48). It holds the eligible recipients of the user's customer in the user's data group (when
	 * they have one), the user left out, whose name or user name contains {@code q} ignoring case, from its first
	 * character: the first {@link MessageLimits#MENTION_LIST_SIZE} by name, the eligibility tested in the query, so
	 * the limit counts only people who qualify. Each is judged against the context: in a channel only members can be
	 * mentioned ({@code not_member}); in a record thread, or on a record with no thread yet, only people who can read
	 * the record ({@code cannot_read}).
	 *
	 * @param user	The signed-in user.
	 * @param q	The text typed; {@code null} or blank answers no one.
	 * @param threadId	The thread to judge against, or {@code null}.
	 * @param about	The record to judge against when it has no thread yet, or {@code null}; with neither, nobody is
	 * 				judged and every entry can be mentioned.
	 * @return	{@code users}, with no pushes; or 400 {@code badRequest} when both {@code threadId} and {@code about}
	 * 			are given, or 404 {@code noSuchThread} for a thread or record the user cannot read.
	 */
	@Nonnull CockpitResult<Map<String, Object>> users(@Nonnull User user,
														@Nullable String q,
														@Nullable String threadId,
														@Nullable RecordReference about);

	/**
	 * Answers {@code GET /cockpit/preferences}: whether the user gets the email digest. A user who has never chosen
	 * gets it. Read from the user's row by SQL, not through the cached {@code admin.User}.
	 *
	 * @param user	The signed-in user.
	 * @return	{@code preferences}, with no pushes.
	 */
	@Nonnull CockpitResult<Map<String, Object>> preferences(@Nonnull User user);

	/**
	 * Answers {@code POST /cockpit/preferences}: turns the user's email digest on or off, by one SQL update of their
	 * row that also increments its {@code bizVersion}, so that an administrator saving the user with an older version
	 * gets an optimistic lock failure rather than writing back the old preference.
	 *
	 * @param user	The signed-in user.
	 * @param digest	Whether the user gets the digest.
	 * @return	{@code preferences} as they now are, with no pushes.
	 */
	@Nonnull CockpitResult<Map<String, Object>> changePreferences(@Nonnull User user, boolean digest);

	/**
	 * Returns the message audit service for an auditor, for skyve-war's message audit list models.
	 * The service refuses a user who does not hold {@code admin.MessageAuditor} (see {@link MessageAuditService}).
	 *
	 * @param auditor	The signed-in user who audits.
	 * @return	A new service for this auditor.
	 */
	@Nonnull MessageAuditService audit(@Nonnull User auditor);
}
