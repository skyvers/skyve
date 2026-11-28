package util;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.function.Supplier;

import org.skyve.util.PushMessage;
import org.skyve.util.PushMessage.PushMessageReceiver;

/**
 * A push receiver for the cockpit's inbox tests: records each message sent to its user and, as each arrives, what a
 * supplier says, such as the user's cached inbox count or the provider's count, which shows what the panel's fetch
 * would find when the push reaches it.
 */
@SuppressWarnings("java:S1104") // the tests read what it recorded
public final class PushRecorder implements PushMessageReceiver {
	/** The push item {@code inboxChanged} sends: no thread and no content. */
	public static final List<Map<String, Object>> INBOX_ITEM = List.of(Map.of("type", "c", "what", "inbox"));

	private final String userId;
	private final Supplier<String> whenPushed;
	/** The messages received, in order. */
	public final List<PushMessage> messages = new ArrayList<>();
	/** What the supplier said as each message arrived. */
	public final List<String> seenWhenPushed = new ArrayList<>();

	private PushRecorder(String userId, Supplier<String> whenPushed) {
		this.userId = userId;
		this.whenPushed = whenPushed;
	}

	/**
	 * Adds a recorder for a user to {@link PushMessage#RECEIVERS}, which the test clears afterwards.
	 *
	 * @param userId	The user's id.
	 * @param whenPushed	What to record as each message arrives.
	 * @return	The recorder.
	 */
	public static PushRecorder add(String userId, Supplier<String> whenPushed) {
		PushRecorder result = new PushRecorder(userId, whenPushed);
		PushMessage.RECEIVERS.add(result);
		return result;
	}

	@Override
	public String forUserId() {
		return userId;
	}

	@Override
	public void sendMessage(PushMessage message) {
		messages.add(message);
		seenWhenPushed.add(whenPushed.get());
	}
}
