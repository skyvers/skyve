package org.skyve.sail;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertNotNull;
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
import java.util.Map;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicReference;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

/**
 * Tests {@link SailServerLock}: the lock is an operating system lock on a file in {@code java.io.tmpdir} named for the
 * server's base URL, so the tests make their own server names (by process id and test) and use that file directly
 * to stand in for another test that is using the server, in this JVM and in another one.
 */
class SailServerLockTest {
	private final String prefix = "http://localhost:1/sail-lock-test-" + ProcessHandle.current().pid() + "-";

	@AfterEach
	@SuppressWarnings("static-method")
	void release() {
		SailServerLock.releaseAll();
	}

	/** The lock file for a base URL: the URL without its trailing slashes, each run of other characters as an underscore. */
	private static Path lockFile(String baseUrl) {
		String key = baseUrl.trim().toLowerCase().replaceAll("/+$", "").replaceAll("[^a-z0-9]+", "_");
		return Path.of(System.getProperty("java.io.tmpdir"), "skyve-sail-" + key + ".lock");
	}

	/** Takes the lock file in this JVM, as another test of this JVM would. The caller owns the channel, and closes it to release the lock. */
	@SuppressWarnings("resource")
	private static FileChannel lockHere(Path file) throws IOException {
		FileChannel channel = FileChannel.open(file, StandardOpenOption.CREATE, StandardOpenOption.WRITE);
		FileLock lock = channel.tryLock();
		assertNotNull(lock);
		return channel;
	}

	/** A JVM of its own that takes the lock file and holds it until its input is closed. */
	private static Process holdInAnotherJvm(Path directory, Path file) throws IOException {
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
		Process result = new ProcessBuilder(java, holder.toString(), file.toString()).redirectErrorStream(true).start();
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

	@Test
	void aLockFileThatCannotBeOpenedIsAnUncheckedIoExceptionNamingTheFileAndTheServer() throws IOException {
		String baseUrl = prefix + "directory/";
		Path file = lockFile(baseUrl);
		Files.createDirectories(file); // a directory cannot be opened for writing
		try {
			UncheckedIOException e = assertThrows(UncheckedIOException.class, () -> SailServerLock.acquire(baseUrl));
			assertAll(() -> assertTrue(e.getMessage().contains(file.toString()), e.getMessage()),
						() -> assertTrue(e.getMessage().contains(baseUrl), e.getMessage()),
						() -> assertInstanceOf(IOException.class, e.getCause()));
		}
		finally {
			Files.deleteIfExists(file);
		}
	}

	@Test
	@SuppressWarnings("resource") // the second lock is refused, so there is none to close
	void theSameServerIsTakenOnceAndTrailingSlashAndCaseDoNotMatter() {
		String baseUrl = prefix + "same/";
		SailServerLock.acquire(baseUrl);
		SailServerLock.acquire(baseUrl.toUpperCase() + "/"); // the same key: no second lock to wait for
		assertAll(() -> assertTrue(Files.exists(lockFile(baseUrl))),
					() -> assertThrows(OverlappingFileLockException.class, () -> {
						try (FileChannel again = FileChannel.open(lockFile(baseUrl), StandardOpenOption.WRITE)) {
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
