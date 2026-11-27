package org.skyve.impl.cockpit;

import java.util.List;
import java.util.Map;

import org.skyve.domain.app.admin.MessageThread;
import org.skyve.domain.types.Timestamp;
import org.skyve.metadata.user.User;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Skyve's {@link CockpitMessages}, which {@link DefaultCockpit#messages()} returns.
 *
 * <p>A stub until the messaging service is built (plan_c2 stream S10): every call throws
 * {@link UnsupportedOperationException}, except {@link #audit(User)}, which returns the message audit service for the
 * auditor.
 *
 * <p>Thread-safe: holds no state.
 */
class DefaultCockpitMessages implements CockpitMessages {
	/**
	 * {@inheritDoc}
	 */
	@Override
	public long countUnreadMessages(@Nonnull User user) {
		throw notBuilt();
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull CockpitResult<Map<String, Object>> threads(@Nonnull User user,
																@Nullable String q,
																@Nullable Timestamp before,
																@Nullable String beforeId,
																int limit) {
		throw notBuilt();
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull CockpitResult<Map<String, Object>> thread(@Nonnull User user, @Nonnull String threadId) {
		throw notBuilt();
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull CockpitResult<Map<String, Object>> recordThread(@Nonnull User user, @Nonnull RecordReference about) {
		throw notBuilt();
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull CockpitResult<Map<String, Object>> createThread(@Nonnull User user,
																	@Nonnull MessageThread.Kind kind,
																	@Nullable String title,
																	@Nonnull List<String> userIds) {
		throw notBuilt();
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull CockpitResult<Map<String, Object>> messages(@Nonnull User user,
																@Nonnull String threadId,
																@Nullable Timestamp before,
																@Nullable String beforeId,
																int limit) {
		throw notBuilt();
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull CockpitResult<Map<String, Object>> markRead(@Nonnull User user, @Nonnull String threadId) {
		throw notBuilt();
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull CockpitResult<Map<String, Object>> post(@Nonnull User user,
															@Nullable String threadId,
															@Nullable RecordReference about,
															@Nonnull String text,
															@Nonnull List<String> mentionedUserIds,
															@Nullable RecordReference link) {
		throw notBuilt();
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull CockpitResult<Map<String, Object>> edit(@Nonnull User user, @Nonnull String messageId, @Nonnull String text) {
		throw notBuilt();
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull CockpitResult<Map<String, Object>> delete(@Nonnull User user, @Nonnull String messageId) {
		throw notBuilt();
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull CockpitResult<Map<String, Object>> settings(@Nonnull User user,
																@Nonnull String threadId,
																@Nullable Boolean muted,
																@Nullable Boolean notifyAll) {
		throw notBuilt();
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull CockpitResult<Map<String, Object>> join(@Nonnull User user, @Nonnull String threadId) {
		throw notBuilt();
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull CockpitResult<Map<String, Object>> leave(@Nonnull User user, @Nonnull String threadId) {
		throw notBuilt();
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull CockpitResult<Map<String, Object>> members(@Nonnull User user, @Nonnull String threadId) {
		throw notBuilt();
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull CockpitResult<Map<String, Object>> changeMembers(@Nonnull User user,
																	@Nonnull String threadId,
																	@Nonnull List<String> add,
																	@Nonnull List<String> remove) {
		throw notBuilt();
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull CockpitResult<Map<String, Object>> handOver(@Nonnull User user,
																@Nonnull String threadId,
																@Nonnull String newOwnerUserId) {
		throw notBuilt();
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull CockpitResult<Map<String, Object>> users(@Nonnull User user,
															@Nullable String q,
															@Nullable String threadId,
															@Nullable RecordReference about) {
		throw notBuilt();
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull CockpitResult<Map<String, Object>> preferences(@Nonnull User user) {
		throw notBuilt();
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull CockpitResult<Map<String, Object>> changePreferences(@Nonnull User user, boolean digest) {
		throw notBuilt();
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull MessageAuditService audit(@Nonnull User auditor) {
		return new MessageAuditServiceImpl(auditor);
	}

	/**
	 * Makes the exception every call of this stub throws.
	 *
	 * @return	The exception, to throw.
	 */
	private static @Nonnull UnsupportedOperationException notBuilt() {
		return new UnsupportedOperationException("The cockpit's messages are not built yet");
	}
}
