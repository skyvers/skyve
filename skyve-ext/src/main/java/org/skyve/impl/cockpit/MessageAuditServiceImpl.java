package org.skyve.impl.cockpit;

import java.util.List;

import org.skyve.domain.types.Timestamp;
import org.skyve.metadata.user.User;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Skyve's {@link MessageAuditService}, for one auditor, which {@link DefaultCockpitMessages#audit(User)} returns.
 *
 * <p>A stub until message auditing is built (plan_c2 stream S13): every read throws
 * {@link UnsupportedOperationException}, and it does not yet refuse a user without {@code admin.MessageAuditor}.
 *
 * <p>Not thread-safe: an instance is for one auditor's request.
 */
class MessageAuditServiceImpl implements MessageAuditService {
	/** The auditor whose reads this service makes and logs. */
	final User auditor;
	/** The merged read the service reads through. */
	final MessageStore store;

	/**
	 * Creates the service for an auditor, with a {@link DefaultMessageStore} to read through.
	 *
	 * @param auditor	The signed-in user who audits.
	 */
	MessageAuditServiceImpl(@Nonnull User auditor) {
		this.auditor = auditor;
		store = new DefaultMessageStore();
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull List<MessageRow> search(@Nonnull Criteria criteria,
											@Nullable Timestamp before,
											@Nullable String beforeId,
											int limit) {
		throw notBuilt();
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull List<MessageRow> openThread(@Nonnull String threadId,
												@Nullable Timestamp before,
												@Nullable String beforeId,
												int limit) {
		throw notBuilt();
	}

	/**
	 * Makes the exception every read of this stub throws.
	 *
	 * @return	The exception, to throw.
	 */
	private static @Nonnull UnsupportedOperationException notBuilt() {
		return new UnsupportedOperationException("Message auditing is not built yet");
	}
}
