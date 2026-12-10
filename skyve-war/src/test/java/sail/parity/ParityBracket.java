package sail.parity;

import java.util.function.Supplier;

import jakarta.annotation.Nonnull;

/**
 * The order and failure handling of a parity run's bracket ({@link AbstractParitySail}): the data is backed up, the legs
 * run, and the backup is restored; the backup is deleted only once it has been restored, so a failed restore leaves it
 * on the server to restore by hand. A failure of the legs is the one thrown, with any failure of the clean-up after it
 * added as suppressed, so that the report shows the cause, not the clean-up's.
 *
 * <p>Threading: stateless; each method runs its steps on the caller's thread.
 */
final class ParityBracket {
	/** Not made: the methods are static. */
	private ParityBracket() {
	}

	/**
	 * Runs the bracket: backs up, runs the body, restores, and deletes the backup once restored.
	 *
	 * @param <T> what the body answers
	 * @param backup backs up the data; never {@code null}
	 * @param body runs the legs; never {@code null}
	 * @param restore restores the backup; never {@code null}
	 * @param deleteBackup deletes the backup; never {@code null}
	 * @return what the body answered
	 * @throws RuntimeException or {@link Error}: the backup's failure (nothing else runs), the body's (with any failure of
	 * 			the restore or delete suppressed), or, after a body that passed, the restore's or delete's
	 */
	static <T> T run(@Nonnull Runnable backup, @Nonnull Supplier<T> body, @Nonnull Runnable restore, @Nonnull Runnable deleteBackup) {
		backup.run();
		return thenAlways(body, () -> {
			restore.run();
			// only once restored: until then the backup is the only copy of the data the run started from
			deleteBackup.run();
		});
	}

	/**
	 * Runs a body, then a clean-up whether or not the body failed. A failure of the body is the one thrown, with the
	 * clean-up's added to it as suppressed; after a body that passed, the clean-up's failure is thrown.
	 *
	 * @param <T> what the body answers
	 * @param body the work; never {@code null}
	 * @param cleanup the clean-up; never {@code null}
	 * @return what the body answered
	 */
	@SuppressWarnings("java:S1181") // the clean-up must run whatever the body threw (a leg fails with an AssertionError), and the body's failure is rethrown as it is
	static <T> T thenAlways(@Nonnull Supplier<T> body, @Nonnull Runnable cleanup) {
		T result;
		try {
			result = body.get();
		}
		catch (Throwable failure) {
			try {
				cleanup.run();
			}
			catch (Throwable cleanupFailure) {
				failure.addSuppressed(cleanupFailure);
			}
			throw failure;
		}
		cleanup.run();
		return result;
	}
}
