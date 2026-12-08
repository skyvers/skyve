package org.skyve.sail;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.BufferedReader;
import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.InputStreamReader;
import java.io.PrintStream;
import java.io.UncheckedIOException;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.nio.channels.FileChannel;
import java.nio.channels.FileLock;
import java.nio.channels.OverlappingFileLockException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardOpenOption;
import java.util.HashMap;
import java.util.Map;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicReference;
import java.util.stream.Stream;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

/**
 * Tests {@link SailServerLock}: the lock is an operating system lock on a file in {@code java.io.tmpdir} named for the
 * server's base URL, so the tests use that file directly to stand in for another test that is using the server, in this
 * JVM and in another one. Each test points {@code java.io.tmpdir} at a folder of its own, so its lock files are
 * deleted with it and cannot meet another test's, and finds the file's name by taking the lock once (so it is the name
 * the lock uses, not a copy of how the lock makes it).
 */
class SailServerLockTest {
	private final String prefix = "http://localhost:1/sail-lock-test-";
	/** The folder of this test's lock files, which is {@code java.io.tmpdir} while the test runs. */
	@TempDir
	Path locks;
	/** {@code java.io.tmpdir} before the test. */
	private String tmpdir;
	/** The lock files found, by base URL. */
	private final Map<String, Path> lockFiles = new HashMap<>();

	/** Makes the test's folder the place the lock puts its files. */
	@BeforeEach
	void useAFolderForTheLockFiles() {
		tmpdir = System.getProperty("java.io.tmpdir");
		System.setProperty("java.io.tmpdir", locks.toString());
	}

	/** Lets go of every lock, and puts {@code java.io.tmpdir} back. */
	@AfterEach
	void release() {
		SailServerLock.releaseAll();
		System.setProperty("java.io.tmpdir", tmpdir);
	}

	/**
	 * Returns the lock file for a base URL, as the lock names it: found by taking the lock once, then releasing every
	 * lock this JVM holds and deleting the file, so the test finds it as it would before any lock was taken. Call it before
	 * the test takes any lock.
	 *
	 * @param baseUrl	the server's base URL
	 * @return the file
	 */
	private Path lockFile(String baseUrl) throws IOException {
		Path known = lockFiles.get(baseUrl);
		if (known != null) {
			return known;
		}
		SailServerLock.acquire(baseUrl);
		SailServerLock.releaseAll();
		Path result;
		try (Stream<Path> files = Files.list(locks)) {
			result = files.filter(f -> f.getFileName().toString().endsWith(".lock")).findFirst().orElseThrow();
		}
		Files.delete(result);
		lockFiles.put(baseUrl, result);
		return result;
	}

	/** Takes the lock file in this JVM, as another test of this JVM would. The caller owns the channel, and closes it to release the lock. */
	@SuppressWarnings("resource")
	private static FileChannel lockHere(Path file) throws IOException {
		FileChannel channel = FileChannel.open(file, StandardOpenOption.CREATE, StandardOpenOption.WRITE);
		FileLock lock = channel.tryLock();
		assertNotNull(lock);
		return channel;
	}

	/**
	 * Starts a JVM of its own that tries to take the lock file: if it does it says "locked" and holds the lock until its
	 * input is closed, and if it cannot it exits with 3.
	 */
	private static Process startHolder(Path directory, Path file) throws IOException {
		Path holder = directory.resolve("Holder.java");
		Files.writeString(holder, """
				import java.nio.channels.FileChannel;
				import java.nio.file.Path;
				import java.nio.file.StandardOpenOption;
				public class Holder {
					public static void main(String[] args) throws Exception {
						try (FileChannel c = FileChannel.open(Path.of(args[0]), StandardOpenOption.CREATE, StandardOpenOption.WRITE)) {
							System.exit((c.tryLock() == null) ? 3 : hold());
						}
					}
					static int hold() throws Exception {
						System.out.println("locked");
						System.out.flush();
						System.in.read(); // until the test closes this JVM's input
						return 0;
					}
				}
				""");
		String java = Path.of(System.getProperty("java.home"), "bin", "java").toString();
		return new ProcessBuilder(java, holder.toString(), file.toString()).redirectErrorStream(true).start();
	}

	/** A JVM of its own that takes the lock file and holds it until its input is closed. */
	private static Process holdInAnotherJvm(Path directory, Path file) throws IOException {
		Process result = startHolder(directory, file);
		// the other JVM says so once it holds the lock: the one event to wait for before trying
		try (BufferedReader reader = new BufferedReader(new InputStreamReader(result.getInputStream(), StandardCharsets.UTF_8))) {
			assertEquals("locked", reader.readLine());
		}
		catch (IOException | AssertionError e) {
			result.destroyForcibly();
			throw e;
		}
		return result;
	}

	/** Captures what the lock says as it starts to wait: counts the latch down when it does. */
	private static PrintStream watchingForTheWait(ByteArrayOutputStream captured, CountDownLatch waiting) {
		return new PrintStream(captured, true, StandardCharsets.UTF_8) {
			@Override
			public void println(String x) {
				super.println(x);
				if ((x != null) && x.startsWith("SAIL: another test is using")) {
					waiting.countDown();
				}
			}
		};
	}

	/**
	 * Another JVM holding the lock file is waited for: the test says it is waiting, and takes the lock when that JVM
	 * has gone.
	 */
	@Test
	@SuppressWarnings("resource") // the stream that watches the console wraps a buffer, and standard output is put back
	void anotherJvmHoldingTheLockIsWaitedFor(@TempDir Path directory) throws Exception {
		String baseUrl = prefix + "wait/";
		Path file = lockFile(baseUrl);
		Process other = holdInAnotherJvm(directory, file);
		PrintStream out = System.out;
		CountDownLatch waiting = new CountDownLatch(1);
		ByteArrayOutputStream captured = new ByteArrayOutputStream();
		ExecutorService executor = Executors.newSingleThreadExecutor();
		try {
			System.setOut(watchingForTheWait(captured, waiting));
			Future<?> acquiring = executor.submit(() -> SailServerLock.acquire(baseUrl));
			// acquire() prints this before it blocks, so it is waiting on the other JVM's lock
			assertTrue(waiting.await(60, TimeUnit.SECONDS), "acquire did not say it was waiting");
			assertFalse(acquiring.isDone(), "acquire took a lock another JVM holds");

			other.getOutputStream().close(); // the other JVM exits, releasing the lock
			assertDoesNotThrow(() -> acquiring.get(60, TimeUnit.SECONDS));
			assertTrue(captured.toString(StandardCharsets.UTF_8).contains(baseUrl), captured.toString(StandardCharsets.UTF_8));
		}
		finally {
			System.setOut(out);
			executor.shutdownNow();
			other.destroyForcibly();
		}
		// held now: this JVM's own second channel cannot take it
		assertThrows(OverlappingFileLockException.class, () -> {
			try (FileChannel again = FileChannel.open(file, StandardOpenOption.WRITE)) {
				again.tryLock();
			}
		});
	}

	/**
	 * A wait for another JVM's lock that is interrupted fails with an unchecked I/O exception naming the server, and
	 * holds nothing, so the lock can be taken once the other JVM has gone.
	 */
	@Test
	@SuppressWarnings("resource") // the stream that watches the console wraps a buffer, and standard output is put back
	void anInterruptedWaitFailsAndHoldsNothing(@TempDir Path directory) throws Exception {
		String baseUrl = prefix + "interrupted/";
		Process other = holdInAnotherJvm(directory, lockFile(baseUrl));
		PrintStream out = System.out;
		CountDownLatch waiting = new CountDownLatch(1);
		AtomicReference<Throwable> thrown = new AtomicReference<>();
		Thread waiter = new Thread(() -> {
			try {
				SailServerLock.acquire(baseUrl);
			}
			catch (Throwable t) { // whatever the wait throws is what the test checks
				thrown.set(t);
			}
		});
		try {
			System.setOut(watchingForTheWait(new ByteArrayOutputStream(), waiting));
			waiter.start();
			assertTrue(waiting.await(60, TimeUnit.SECONDS), "acquire did not say it was waiting");
			waiter.interrupt(); // closes the channel it waits on
			waiter.join(TimeUnit.SECONDS.toMillis(60)); // ends as the wait fails: the event this waits for
			assertFalse(waiter.isAlive(), "the interrupted wait did not end");
		}
		finally {
			System.setOut(out);
			other.getOutputStream().close();
		}
		assertTrue(other.waitFor(60, TimeUnit.SECONDS), "the other JVM did not exit");
		assertAll(() -> assertInstanceOf(UncheckedIOException.class, thrown.get()),
					() -> assertTrue(thrown.get().getMessage().contains(baseUrl), thrown.get().getMessage()),
					// nothing was kept, so the lock is free now
					() -> assertDoesNotThrow(() -> SailServerLock.acquire(baseUrl)));
	}

	/**
	 * A lock that this JVM's other code already holds on the file is refused by the system as an overlapping lock; the
	 * channel opened for it is closed, so nothing is held, and the error is not hidden.
	 */
	@Test
	void aLockThisJvmAlreadyHoldsThroughAnotherChannelIsRefused() throws IOException {
		String baseUrl = prefix + "overlap/";
		try (FileChannel other = lockHere(lockFile(baseUrl))) {
			assertThrows(OverlappingFileLockException.class, () -> SailServerLock.acquire(baseUrl));
		}
		// nothing was kept as held: once the other lock is gone, acquiring works and releases
		assertDoesNotThrow(() -> SailServerLock.acquire(baseUrl));
	}

	/**
	 * A lock this JVM holds keeps another JVM out, however many times it is taken here, and another JVM can take it once
	 * this one has released it.
	 */
	@Test
	void aHeldLockKeepsAnotherJvmOutUntilItIsReleased(@TempDir Path directory) throws Exception {
		String baseUrl = prefix + "held/";
		Path file = lockFile(baseUrl);
		SailServerLock.acquire(baseUrl);
		SailServerLock.acquire(baseUrl); // again in this JVM: no wait
		Process refused = startHolder(directory, file);
		int refusedExit;
		try (BufferedReader reader = new BufferedReader(new InputStreamReader(refused.getInputStream(), StandardCharsets.UTF_8))) {
			// the other JVM's output ends when it exits: the event to wait for
			assertNull(reader.readLine(), "another JVM took a lock this one holds");
			assertTrue(refused.waitFor(60, TimeUnit.SECONDS), "the other JVM did not exit");
			refusedExit = refused.exitValue();
		}
		finally {
			refused.destroyForcibly();
		}
		SailServerLock.releaseAll();
		Process taken = holdInAnotherJvm(directory, file);
		taken.getOutputStream().close(); // the other JVM exits
		assertAll(() -> assertEquals(3, refusedExit, "the other JVM found the file locked"),
					() -> assertTrue(taken.waitFor(60, TimeUnit.SECONDS), "the other JVM did not exit once it held the lock"),
					() -> assertEquals(0, taken.exitValue(), "the other JVM took the lock once it was released"));
	}

	@Test
	void aLockFileThatCannotBeOpenedIsAnUncheckedIoExceptionNamingTheFileAndTheServer() throws IOException {
		String baseUrl = prefix + "directory/";
		Path file = lockFile(baseUrl);
		Files.createDirectories(file); // a directory cannot be opened for writing
		try {
			UncheckedIOException e = assertThrows(UncheckedIOException.class, () -> SailServerLock.acquire(baseUrl));
			String eMessage = e.getMessage();
			assertAll(() -> assertTrue(eMessage.contains(file.toString()), eMessage),
						() -> assertTrue(eMessage.contains(baseUrl), eMessage),
						() -> assertInstanceOf(IOException.class, e.getCause()));
		}
		finally {
			Files.deleteIfExists(file);
		}
	}

	@Test
	@SuppressWarnings("resource") // the second lock is refused, so there is none to close
	void theSameServerIsTakenOnceAndTrailingSlashAndCaseDoNotMatter() throws IOException {
		String baseUrl = prefix + "same/";
		Path file = lockFile(baseUrl);
		SailServerLock.acquire(baseUrl);
		SailServerLock.acquire(baseUrl.toUpperCase() + "/"); // the same key: no second lock to wait for
		assertAll(() -> assertTrue(Files.exists(file)),
					() -> assertThrows(OverlappingFileLockException.class, () -> {
						try (FileChannel again = FileChannel.open(file, StandardOpenOption.WRITE)) {
							again.tryLock();
						}
					}));
	}

	/**
	 * Releasing frees the file for others; a lock whose channel was closed already (so that releasing it fails) is
	 * skipped without an error, and the held locks are forgotten.
	 */
	@Test
	@SuppressWarnings("unchecked")
	void releasingToleratesALockWhoseChannelIsClosedAlready() throws Exception {
		String baseUrl = prefix + "closed/";
		SailServerLock.acquire(baseUrl);
		Field held = SailServerLock.class.getDeclaredField("HELD");
		held.setAccessible(true);
		Object entry = ((Map<String, Object>) held.get(null)).values().iterator().next();
		Method channel = entry.getClass().getDeclaredMethod("channel");
		channel.setAccessible(true);
		((FileChannel) channel.invoke(entry)).close(); // closing the channel releases the OS lock; the lock object's release now fails

		assertDoesNotThrow(SailServerLock::releaseAll);

		assertAll(() -> assertTrue(((Map<String, Object>) held.get(null)).isEmpty()),
					// the server is free to take again, and to release
					() -> assertDoesNotThrow(() -> SailServerLock.acquire(baseUrl)));
	}

	@Test
	@SuppressWarnings("static-method")
	void releasingWithNothingHeldDoesNothing() {
		assertDoesNotThrow(SailServerLock::releaseAll);
	}
}
