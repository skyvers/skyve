package sail.parity;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;

import java.util.ArrayList;
import java.util.List;
import java.util.function.Supplier;

import org.junit.jupiter.api.Test;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Tests the parity bracket's order and failure handling: the backup is deleted only after a restore that worked, and a
 * failure of the legs is the one thrown, with the clean-up's failures suppressed on it.
 */
class ParityBracketTest {
	/** The steps run, in order. */
	private final List<String> steps = new ArrayList<>();

	/**
	 * Returns a step that notes its name, then throws if given a failure.
	 *
	 * @param name the step's name; never {@code null}
	 * @param failure what it throws, or {@code null} to pass
	 * @return the step; never {@code null}
	 */
	private @Nonnull Runnable step(@Nonnull String name, @Nullable RuntimeException failure) {
		return () -> {
			steps.add(name);
			if (failure != null) {
				throw failure;
			}
		};
	}

	/**
	 * Returns a body that notes it ran, then answers a value or throws.
	 *
	 * @param failure what it throws, or {@code null} to answer {@code legs}
	 * @return the body; never {@code null}
	 */
	private @Nonnull Supplier<String> body(@Nullable Throwable failure) {
		return () -> {
			steps.add("legs");
			if (failure instanceof RuntimeException runtime) {
				throw runtime;
			}
			if (failure instanceof Error error) {
				throw error;
			}
			return "legs";
		};
	}

	/**
	 * A bracket whose steps all work backs up, runs the legs, restores and deletes the backup, in that order, and answers
	 * what the legs answered.
	 */
	@Test
	void aBracketThatWorksRestoresThenDeletesTheBackup() {
		String result = ParityBracket.run(step("backup", null), body(null), step("restore", null), step("delete", null));
		assertAll(() -> assertEquals("legs", result),
					() -> assertEquals(List.of("backup", "legs", "restore", "delete"), steps));
	}

	/**
	 * A restore that fails after legs that passed leaves the backup on the server, and its failure is thrown.
	 */
	@Test
	void aFailedRestoreKeepsTheBackup() {
		IllegalStateException restoreFailure = new IllegalStateException("the restore timed out");
		Runnable backup = step("backup", null);
		Supplier<String> legs = body(null);
		Runnable restore = step("restore", restoreFailure);
		Runnable delete = step("delete", null);
		IllegalStateException thrown = assertThrows(IllegalStateException.class, () -> ParityBracket.run(backup, legs, restore, delete));
		assertAll(() -> assertSame(restoreFailure, thrown),
					() -> assertEquals(List.of("backup", "legs", "restore"), steps, "the backup is not deleted"));
	}

	/**
	 * A failed leg is the failure thrown, not the restore's that failed after it, which is suppressed on it; and the
	 * backup is kept, as it was not restored.
	 */
	@Test
	void aFailedLegIsThrownWithTheRestoresFailureSuppressed() {
		AssertionError legFailure = new AssertionError("SAIL scenario: the browser leg failed");
		IllegalStateException restoreFailure = new IllegalStateException("the restore timed out");
		Runnable backup = step("backup", null);
		Supplier<String> legs = body(legFailure);
		Runnable restore = step("restore", restoreFailure);
		Runnable delete = step("delete", null);
		AssertionError thrown = assertThrows(AssertionError.class, () -> ParityBracket.run(backup, legs, restore, delete));
		assertAll(() -> assertSame(legFailure, thrown),
					() -> assertArrayEquals(new Throwable[] {restoreFailure}, thrown.getSuppressed()),
					() -> assertEquals(List.of("backup", "legs", "restore"), steps, "the backup is not deleted"));
	}

	/**
	 * A failed leg is thrown as it is after a restore that worked, and the backup is then deleted.
	 */
	@Test
	void aFailedLegStillRestoresAndDeletesTheBackup() {
		IllegalStateException legFailure = new IllegalStateException("The engine leg wrote no audit rows");
		Runnable backup = step("backup", null);
		Supplier<String> legs = body(legFailure);
		Runnable restore = step("restore", null);
		Runnable delete = step("delete", null);
		IllegalStateException thrown = assertThrows(IllegalStateException.class, () -> ParityBracket.run(backup, legs, restore, delete));
		assertAll(() -> assertSame(legFailure, thrown),
					() -> assertEquals(0, thrown.getSuppressed().length),
					() -> assertEquals(List.of("backup", "legs", "restore", "delete"), steps));
	}

	/**
	 * A backup that fails runs nothing else: there is nothing to restore.
	 */
	@Test
	void aFailedBackupRunsNothingElse() {
		IllegalStateException backupFailure = new IllegalStateException("the backup failed");
		Runnable backup = step("backup", backupFailure);
		Supplier<String> legs = body(null);
		Runnable restore = step("restore", null);
		Runnable delete = step("delete", null);
		IllegalStateException thrown = assertThrows(IllegalStateException.class, () -> ParityBracket.run(backup, legs, restore, delete));
		assertAll(() -> assertSame(backupFailure, thrown),
					() -> assertEquals(List.of("backup"), steps));
	}

	/**
	 * A clean-up that fails after a body that failed is suppressed on the body's failure; after a body that passed, it is
	 * thrown.
	 */
	@Test
	void thenAlwaysKeepsTheBodysFailure() {
		IllegalStateException bodyFailure = new IllegalStateException("the engine leg failed");
		IllegalStateException revokeFailure = new IllegalStateException("the revoke failed");
		Supplier<String> failing = body(bodyFailure);
		Runnable revoke = step("revoke", revokeFailure);
		Supplier<String> passing = body(null);
		Runnable revokeAgain = step("revoke", revokeFailure);
		IllegalStateException thrown = assertThrows(IllegalStateException.class, () -> ParityBracket.thenAlways(failing, revoke));
		IllegalStateException afterPass = assertThrows(IllegalStateException.class, () -> ParityBracket.thenAlways(passing, revokeAgain));
		assertAll(() -> assertSame(bodyFailure, thrown),
					() -> assertArrayEquals(new Throwable[] {revokeFailure}, thrown.getSuppressed()),
					() -> assertSame(revokeFailure, afterPass),
					() -> assertEquals(List.of("legs", "revoke", "legs", "revoke"), steps));
	}
}
