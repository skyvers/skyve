package org.skyve.impl.cockpit;

import java.util.List;

import org.skyve.domain.types.Timestamp;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Skyve's {@link MessageStore}: the merged read across the {@code admin.Message} rows and the archive. The messaging
 * service and the message audit service each make one with {@link #DefaultMessageStore()}.
 *
 * <p>A stub until the merged read is built (plan_c2 stream S10): every read throws
 * {@link UnsupportedOperationException}.
 *
 * <p>Thread-safe: holds no state.
 */
class DefaultMessageStore implements MessageStore {
	/**
	 * Creates the store, which holds no state, so making one costs nothing.
	 */
	DefaultMessageStore() {
		// no state
	}

	/**
	 * {@inheritDoc}
	 */
	@Override
	public @Nonnull List<MessageRow> page(@Nonnull String customerName,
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
	public @Nonnull List<MessageRow> search(@Nonnull String customerName,
											@Nonnull MessageAuditService.Criteria criteria,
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
		return new UnsupportedOperationException("The merged read of messages is not built yet");
	}
}
