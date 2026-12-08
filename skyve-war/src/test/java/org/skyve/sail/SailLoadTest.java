package org.skyve.sail;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.CALLS_REAL_METHODS;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.PrintStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.nio.file.Path;
import java.time.Duration;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.function.LongSupplier;
import java.util.stream.Stream;

import org.junit.jupiter.api.Test;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.user.User;
import org.skyve.web.UserAgentType;
import org.openqa.selenium.WebDriver;
import org.junit.jupiter.api.io.TempDir;
import org.opentest4j.MultipleFailuresError;

import org.skyve.sail.SailLoad.Plan;
import org.skyve.sail.SailLoadReport.FailureKind;
import org.skyve.sail.SailLoadReport.InteractionStats;
import org.skyve.sail.SailLoadReport.UserStats;

/**
 * Tests {@link SailLoad}'s scheduling, settings, summary and verdict with fake virtual users, a fake clock and a fake
 * scheduler: no browser starts and no real time passes.
 */
@SuppressWarnings({"static-method", "java:S5960"}) // test-only assertions
class SailLoadTest {
	@TempDir
	Path folder;

	/** A clock that moves only when a test moves it. */
	static final class FakeClock implements LongSupplier {
		long nanos = 1_000_000_000L;

		@Override
		public long getAsLong() {
			return nanos;
		}

		void advance(Duration duration) {
			nanos += duration.toNanos();
		}
	}

	/**
	 * Runs the scheduled users one after another on the test's thread, each from its own start time. The users are
	 * independent, so each user's timeline is what it would be with them all at once; the clock ends at the latest end.
	 */
	static class FakeScheduler implements SailLoad.Scheduler {
		private final FakeClock clock;
		private final long start;
		final List<Duration> delays = new ArrayList<>();
		private final List<Runnable> users = new ArrayList<>();
		/** False to act as if a user never ends, so that the time limit passes. */
		boolean ends = true;
		/** False to act as if an interrupted user does not end either. */
		boolean stops = true;
		Duration awaited;
		Duration stopLimit;

		FakeScheduler(FakeClock clock) {
			this.clock = clock;
			start = clock.getAsLong();
		}

		@Override
		public void schedule(Runnable user, Duration delay) {
			delays.add(delay);
			users.add(user);
		}

		@Override
		public boolean awaitEnd(Duration limit) throws InterruptedException {
			awaited = limit;
			long latest = start;
			List<Integer> order = new ArrayList<>();
			for (int i = 0; i < users.size(); i++) {
				order.add(Integer.valueOf(i));
			}
			order.sort(Comparator.comparing(delays::get));
			for (Integer i : order) {
				clock.nanos = start + delays.get(i.intValue()).toNanos();
				users.get(i.intValue()).run();
				latest = Math.max(latest, clock.nanos);
			}
			clock.nanos = latest;
			return ends;
		}

		@Override
		public boolean stop(Duration limit) {
			stopLimit = limit;
			return stops;
		}
	}

	private final FakeClock clock = new FakeClock();
	private FakeScheduler scheduler;

	/** A load run with the fakes, hermetic settings (no -D, environment or properties file) and the report in a temporary folder. */
	private SailLoad fake(SailLoad load) {
		return fake(load, Map.of(), Map.of());
	}

	private SailLoad fake(SailLoad load, Map<String, String> systemProperties, Map<String, String> environment) {
		return load.clock(clock)
					.scheduler(users -> scheduler = new FakeScheduler(clock))
					.environment(new SailSettings.Environment(systemProperties, environment, null, folder))
					.reportDirectory(folder.resolve("reports"))
					.userThread(() -> () -> {
						// fake users need no persistence
					});
	}

	/** A task that takes a while and notes each user's iterations. */
	private SailLoad.VirtualUserTask taking(Duration each, Map<Integer, List<Integer>> iterations) {
		return user -> {
			iterations.computeIfAbsent(Integer.valueOf(user.number()), k -> new ArrayList<>()).add(Integer.valueOf(user.iteration()));
			clock.advance(each);
		};
	}

	@Test
	void theUsersStartSpreadEvenlyOverTheRampUp() {
		Map<Integer, List<Integer>> iterations = new HashMap<>();

		fake(SailLoad.users(4).rampUp(Duration.ofSeconds(40))).run(taking(Duration.ofSeconds(1), iterations));

		assertAll(() -> assertEquals(List.of(Duration.ZERO, Duration.ofSeconds(10), Duration.ofSeconds(20), Duration.ofSeconds(30)),
										scheduler.delays),
					() -> assertEquals(4, iterations.size(), "every user ran"));
	}

	@Test
	void withNoRampUpTheUsersStartTogether() {
		fake(SailLoad.users(3)).run(taking(Duration.ofSeconds(1), new HashMap<>()));

		assertEquals(List.of(Duration.ZERO, Duration.ZERO, Duration.ZERO), scheduler.delays);
	}

	@Test
	void eachUserRunsItsIterations() {
		Map<Integer, List<Integer>> iterations = new HashMap<>();

		SailLoadReport report = fake(SailLoad.users(3).iterations(2)).execute("test", taking(Duration.ofSeconds(5), iterations));

		assertAll(() -> assertEquals(Map.of(Integer.valueOf(1), List.of(Integer.valueOf(1), Integer.valueOf(2)),
											Integer.valueOf(2), List.of(Integer.valueOf(1), Integer.valueOf(2)),
											Integer.valueOf(3), List.of(Integer.valueOf(1), Integer.valueOf(2))),
										iterations),
					() -> assertEquals(6, report.iterationCount()),
					() -> assertNull(scheduler.awaited, "no time limit without a duration"),
					() -> assertTrue(report.violations().isEmpty(), report.violations().toString()));
	}

	@Test
	void withNeitherADurationNorIterationsEachUserRunsOnce() {
		Map<Integer, List<Integer>> iterations = new HashMap<>();

		fake(SailLoad.users(2)).run(taking(Duration.ofSeconds(5), iterations));

		assertEquals(Map.of(Integer.valueOf(1), List.of(Integer.valueOf(1)), Integer.valueOf(2), List.of(Integer.valueOf(1))), iterations);
	}

	@Test
	void theDurationStopsNewIterationsAndLetsTheOnesInFlightFinish() {
		Map<Integer, List<Integer>> iterations = new HashMap<>();

		// user 1 starts at 0s: iterations at 0, 25 and 50s (the last ends at 75s, after the end); user 2 at 10s: 10, 35, 60s is the end
		SailLoadReport report = fake(SailLoad.users(2).rampUp(Duration.ofSeconds(20)).forDuration(Duration.ofSeconds(60)))
									.execute("test", taking(Duration.ofSeconds(25), iterations));

		assertAll(() -> assertEquals(List.of(Integer.valueOf(1), Integer.valueOf(2), Integer.valueOf(3)), iterations.get(Integer.valueOf(1))),
					() -> assertEquals(List.of(Integer.valueOf(1), Integer.valueOf(2)), iterations.get(Integer.valueOf(2))),
					() -> assertEquals(Duration.ofSeconds(60).plus(SailLoad.DEFAULT_FINISH), scheduler.awaited,
										"the default time limit is the duration and 5 minutes"),
					() -> assertEquals(5, report.iterationCount()));
	}

	@Test
	void aDurationAndIterationsStopAtWhicheverComesFirst() {
		Map<Integer, List<Integer>> iterations = new HashMap<>();

		fake(SailLoad.users(1).forDuration(Duration.ofSeconds(60)).iterations(2)).run(taking(Duration.ofSeconds(10), iterations));
		fake(SailLoad.users(1).forDuration(Duration.ofSeconds(30)).iterations(5)).run(taking(Duration.ofSeconds(20), iterations));

		assertEquals(List.of(Integer.valueOf(1), Integer.valueOf(2), Integer.valueOf(1), Integer.valueOf(2)), iterations.get(Integer.valueOf(1)));
	}

	@Test
	void theSummaryHasEachInteractionsCountFailuresAndDurations() {
		// user 1's "Save" takes 1, 2, ... 10 s and user 2's 11 ... 20 s; "Open" always takes 1 s and fails once
		SailLoadReport report = fake(SailLoad.users(2).iterations(10).maxFailureRate(100)).execute("test", user -> {
			int seconds = ((user.number() - 1) * 10) + user.iteration();
			user.measure("Open", () -> {
				clock.advance(Duration.ofSeconds(1));
				if ((user.number() == 2) && (user.iteration() == 3)) {
					throw new IllegalStateException("not found");
				}
			});
			user.measure("Save", () -> clock.advance(Duration.ofSeconds(seconds)));
		});

		List<InteractionStats> interactions = report.interactions();
		assertAll(() -> assertEquals(List.of("Open", "Save"), interactions.stream().map(InteractionStats::name).toList(), "in the order they first ran"),
					() -> assertEquals(new InteractionStats("Open", 20, 1, 1_000L, 1_000L, 1_000L), interactions.get(0)),
					// user 2's iteration 3 stopped at Open, so Save has 19 samples: 1..12, 14..20 s
					() -> assertEquals(new InteractionStats("Save", 19, 0, 10_000L, 20_000L, 20_000L), interactions.get(1)),
					() -> assertEquals(List.of(new UserStats(1, 10, 0), new UserStats(2, 9, 1)), report.users()),
					() -> assertEquals(5.0, report.failureRate(), 1e-9));
	}

	@Test
	void throughputIsOverTheRunsElapsedTime() {
		// 2 users x 3 iterations of 10 s, together: 30 s for 6 iterations with 2 interactions each
		SailLoadReport report = fake(SailLoad.users(2).iterations(3)).execute("test", user -> {
			user.measure("A", () -> clock.advance(Duration.ofSeconds(4)));
			user.measure("B", () -> clock.advance(Duration.ofSeconds(6)));
		});

		assertAll(() -> assertEquals(12.0, report.iterationsPerMinute(), 1e-9),
					() -> assertEquals(0.4, report.interactionsPerSecond(), 1e-9),
					() -> assertTrue(report.headline().contains("2 virtual users, 6 iterations (6 passed, 0 failed, 0.0%) in 0m 30s"), report.headline()));
	}

	@Test
	void theExecutorsInteractionsReachTheSummaryThroughTheProbe() {
		List<String> labels = new ArrayList<>();

		SailLoadReport report = fake(SailLoad.users(1).iterations(2)).execute("test", user -> {
			SailLoadProbe probe = SailLoadProbe.current();
			assertNotNull(probe, "a probe while an iteration runs");
			labels.add(SailLoadProbe.fileLabel());
			// as InterpretedWebDriverExecutor.executeInteraction reports an interaction
			long started = probe.now();
			clock.advance(Duration.ofMillis(1500));
			probe.interaction("Widgets", started, user.iteration() == 2, (user.iteration() == 2) ? "Interaction \"Widgets\" step 1: no" : null);
			if (user.iteration() == 2) {
				throw new AssertionError("SAIL scenario: x.xml failed");
			}
		});

		assertAll(() -> assertEquals(List.of("user01-it001-", "user01-it002-"), labels),
					() -> assertNull(SailLoadProbe.current(), "no probe after the run"),
					() -> assertEquals("", SailLoadProbe.fileLabel(), "no label outside a load run"),
					() -> assertEquals(new InteractionStats("Widgets", 2, 1, 1_500L, 1_500L, 1_500L), report.interactions().get(0)),
					() -> assertEquals(List.of(new FailureKind("interaction \"Widgets\"", 1, 1, 2, "Interaction \"Widgets\" step 1: no",
																report.failureKinds().get(0).cause())),
										report.failureKinds()),
					() -> assertTrue(report.failureKinds().get(0).cause() instanceof AssertionError, "the iteration's failure is the cause"));
	}

	@Test
	void anyFailedIterationFailsTheTestWithTheFirstFailureOfEachKind() {
		SailLoad load = fake(SailLoad.users(2).iterations(2));

		MultipleFailuresError e = assertThrows(MultipleFailuresError.class, () -> load.run(user -> {
			if (user.number() == 2) {
				throw new IllegalStateException("could not start the browser in iteration " + user.iteration());
			}
		}));
		String eMessage = e.getMessage();

		List<String> messages = e.getFailures().stream().map(Throwable::getMessage).toList();
		assertAll(() -> assertTrue(eMessage.startsWith("SAIL load task: 2 virtual users, 4 iterations (2 passed, 2 failed, 50.0%)"), eMessage),
					() -> assertEquals(List.of("2 of 4 iterations failed (50.0%), above the sail.load.maxFailureRate of 0%",
												"outside an interaction (IllegalStateException) failed 2 time(s); first in user 2 iteration 1: " +
													"could not start the browser in iteration 1"),
										messages),
					() -> assertTrue(e.getFailures().get(1).getCause() instanceof IllegalStateException, "with the first failure as the cause"));
	}

	@Test
	void aFailureRateWithinTheThresholdPassesAndAboveItFails() {
		SailLoad.VirtualUserTask oneInFourFails = user -> {
			if ((user.number() == 1) && (user.iteration() == 1)) {
				throw new AssertionError("flaky");
			}
		};

		// green: 25% failed, 25% allowed
		fake(SailLoad.users(2).iterations(2).maxFailureRate(25)).run(oneInFourFails);
		// red: 25% failed, 20% allowed
		SailLoad strict = fake(SailLoad.users(2).iterations(2).maxFailureRate(20));
		MultipleFailuresError e = assertThrows(MultipleFailuresError.class, () -> strict.run(oneInFourFails));

		assertEquals("1 of 4 iterations failed (25.0%), above the sail.load.maxFailureRate of 20%", e.getFailures().get(0).getMessage());
	}

	@Test
	void anInteractionsP95AboveTheThresholdFailsTheTest() {
		SailLoad.VirtualUserTask slowSave = user -> {
			user.measure("Open", () -> clock.advance(Duration.ofMillis(200)));
			user.measure("Save", () -> clock.advance(Duration.ofMillis(user.iteration() * 1000L)));
		};

		// green: Save's p95 of 20 iterations (1..20 s) is 19 s
		fake(SailLoad.users(1).iterations(20).maxP95(Duration.ofSeconds(19))).run(slowSave);
		// red: 18 s
		SailLoad strict = fake(SailLoad.users(1).iterations(20).maxP95(Duration.ofSeconds(18)));
		MultipleFailuresError e = assertThrows(MultipleFailuresError.class, () -> strict.run(slowSave));

		assertEquals(List.of("interaction \"Save\": 95th percentile 19000 ms is above the sail.load.maxP95 of 18000 ms"),
						e.getFailures().stream().map(Throwable::getMessage).toList());
	}

	@Test
	void theTimeLimitInterruptsTheUsersAndFailsTheRun() {
		SailLoad load = fake(SailLoad.users(1).forDuration(Duration.ofSeconds(10)).timeLimit(Duration.ofSeconds(20)));
		load.scheduler(users -> {
			scheduler = new FakeScheduler(clock);
			scheduler.ends = false;
			scheduler.stops = false;
			return scheduler;
		});

		MultipleFailuresError e = assertThrows(MultipleFailuresError.class, () -> load.run(user -> clock.advance(Duration.ofSeconds(1))));

		assertAll(() -> assertEquals(Duration.ofSeconds(20), scheduler.awaited),
					() -> assertEquals(Duration.ofSeconds(SailSettings.DEFAULT_TIMEOUT_SECONDS), scheduler.stopLimit, "interrupted users get the settings' timeout to end"),
					() -> assertEquals(List.of("the time limit of PT20S (sail.load.timeLimit) passed: the users still running were interrupted",
												"some users did not stop within PT30S of being interrupted: their browsers may still be open"),
										e.getFailures().stream().map(Throwable::getMessage).toList()));
	}

	@Test
	void anInterruptedIterationFailsAndTheUserStops() {
		Map<Integer, List<Integer>> iterations = new HashMap<>();
		try {
			SailLoadReport report = fake(SailLoad.users(1).iterations(3)).execute("test", user -> {
				iterations.computeIfAbsent(Integer.valueOf(user.number()), k -> new ArrayList<>()).add(Integer.valueOf(user.iteration()));
				throw new InterruptedException("stopped");
			});

			assertAll(() -> assertEquals(Map.of(Integer.valueOf(1), List.of(Integer.valueOf(1))), iterations, "no iteration after the interrupt"),
						() -> assertEquals(1, report.failedIterations()));
		}
		finally {
			assertTrue(Thread.interrupted(), "the interrupt is kept"); // and cleared, as the fake user ran on this thread
		}
	}

	@Test
	void aUserThreadThatCannotBePreparedIsAProblemOfTheRun() {
		AtomicInteger prepared = new AtomicInteger();
		SailLoad load = fake(SailLoad.users(2)).userThread(() -> {
			if (prepared.incrementAndGet() == 2) { // user 2: the fake scheduler starts the users in order
				throw new IllegalStateException("no persistence");
			}
			return () -> {
				// nothing to undo
			};
		});

		MultipleFailuresError e = assertThrows(MultipleFailuresError.class, () -> load.run(user -> clock.advance(Duration.ofSeconds(1))));

		assertEquals(List.of("user 02 ran no iteration", "user 02 stopped: java.lang.IllegalStateException: no persistence"),
						messages(e));
	}

	@Test
	void aUserThreadThatCannotBeCleanedUpIsAProblemOfTheRun() {
		SailLoad load = fake(SailLoad.users(1)).userThread(() -> () -> {
			throw new IllegalStateException("rollback failed");
		});

		MultipleFailuresError e = assertThrows(MultipleFailuresError.class, () -> load.run(user -> clock.advance(Duration.ofSeconds(1))));

		assertEquals(List.of("user 01: its thread could not be cleaned up: java.lang.IllegalStateException: rollback failed"), messages(e));
	}

	@Test
	void anErrorFailsItsIterationAndTheNextOneRuns() {
		SailLoadReport report = fake(SailLoad.users(1).iterations(3)).execute("test", user -> {
			if (user.iteration() == 1) {
				throw new NoClassDefFoundError("modules/x/X");
			}
			if (user.iteration() == 2) {
				throw new StackOverflowError();
			}
		});

		assertAll(() -> assertEquals(3, report.iterationCount()),
					() -> assertEquals(2, report.failedIterations()),
					() -> assertEquals(List.of("outside an interaction (NoClassDefFoundError)", "outside an interaction (StackOverflowError)"),
										report.failureKinds().stream().map(FailureKind::kind).toList()));
	}

	@Test
	void aBrowserThatWillNotStopFailsItsIteration() {
		SailLoadReport report = fake(SailLoad.users(1).iterations(2))
									.browserCloser(scenario -> {
										throw new AssertionError("quit failed");
									})
									.execute("test", user -> clock.advance(Duration.ofSeconds(1)));

		assertAll(() -> assertEquals(2, report.failedIterations()),
					() -> assertEquals("quit failed", report.failureKinds().get(0).message()));
	}

	@Test
	void anInterruptedTestThreadStopsTheUsersAndKeepsItsInterrupt() {
		boolean[] interruptedWhileStopping = {true};
		SailLoad load = fake(SailLoad.users(2)).scheduler(users -> scheduler = new FakeScheduler(clock) {
			@Override
			public boolean awaitEnd(Duration limit) throws InterruptedException {
				throw new InterruptedException("test stopped");
			}

			@Override
			public boolean stop(Duration limit) {
				interruptedWhileStopping[0] = Thread.currentThread().isInterrupted();
				return super.stop(limit);
			}
		});

		SailLoadReport report;
		try {
			report = load.execute("test", user -> clock.advance(Duration.ofSeconds(1)));
		}
		finally {
			assertTrue(Thread.interrupted(), "the interrupt is kept for the test's caller"); // and cleared, for the next test
		}

		assertAll(() -> assertEquals(Duration.ofSeconds(SailSettings.DEFAULT_TIMEOUT_SECONDS), scheduler.stopLimit, "the users were stopped"),
					() -> assertFalse(interruptedWhileStopping[0], "the users are waited for with the interrupt set aside"),
					() -> assertEquals(List.of("no iteration ran", "the run was interrupted: its users were stopped",
												"user 01 never started: the run stopped first", "user 02 never started: the run stopped first"),
										report.violations().stream().map(SailLoadReport.Violation::message).toList()));
	}

	@Test
	void aUserThatCannotBeScheduledStopsTheOthersAndFails() {
		IllegalStateException refused = new IllegalStateException("rejected");
		SailLoad load = fake(SailLoad.users(3)).scheduler(users -> scheduler = new FakeScheduler(clock) {
			@Override
			public void schedule(Runnable user, Duration delay) {
				if (delays.size() == 1) {
					throw refused;
				}
				super.schedule(user, delay);
			}
		});

		IllegalStateException e = assertThrows(IllegalStateException.class, () -> load.run(user -> clock.advance(Duration.ofSeconds(1))));

		assertAll(() -> assertSame(refused, e),
					() -> assertEquals(Duration.ofSeconds(SailSettings.DEFAULT_TIMEOUT_SECONDS), scheduler.stopLimit, "the scheduled user was stopped"));
	}

	@Test
	void usersThatNeverStartedAreReported() {
		SailLoad load = fake(SailLoad.users(2).forDuration(Duration.ofSeconds(10)).timeLimit(Duration.ofSeconds(20)))
							.scheduler(users -> scheduler = new FakeScheduler(clock) {
								@Override
								public boolean awaitEnd(Duration limit) {
									return false; // the time limit passes before any user starts
								}
							});

		MultipleFailuresError e = assertThrows(MultipleFailuresError.class, () -> load.run(user -> clock.advance(Duration.ofSeconds(1))));

		assertEquals(List.of("no iteration ran",
								"the time limit of PT20S (sail.load.timeLimit) passed: the users still running were interrupted",
								"user 01 never started: the run stopped first", "user 02 never started: the run stopped first"),
						messages(e));
	}

	@Test
	void realThreadsRunTheUsersAtOnce() {
		Set<String> threads = ConcurrentHashMap.newKeySet();
		SailLoad load = SailLoad.users(2).iterations(1)
							.environment(new SailSettings.Environment(Map.of(), Map.of(), null, folder))
							.reportDirectory(folder.resolve("reports"))
							.userThread(() -> () -> {
								// fake users need no persistence
							});

		CountDownLatch bothRunning = new CountDownLatch(2);
		boolean[] together = {true, true};
		long timeout = SailSettings.DEFAULT_TIMEOUT_SECONDS;

		SailLoadReport report = load.execute("test", user -> {
			threads.add(Thread.currentThread().getName() + ' ' + user.name());
			bothRunning.countDown();
			// the event: the other user's iteration is running at the same time as this one
			together[user.number() - 1] = bothRunning.await(timeout, TimeUnit.SECONDS);
		});

		assertAll(() -> assertTrue(together[0] && together[1], "both users ran at once"),
					() -> assertEquals(2, threads.size(), threads.toString()),
					() -> assertTrue(threads.stream().allMatch(t -> t.matches("sail-load-[12] user 0[12]")), threads.toString()),
					() -> assertEquals(List.of(new UserStats(1, 1, 0), new UserStats(2, 1, 0)), report.users()));
	}

	@Test
	void settingsSetOnTheRunsOwnBuilderBeforeATestsSettingsAreRefusedNotLost() {
		SailLoad used = SailLoad.users(1).rampUp(Duration.ofSeconds(5));
		used.settings().variable("password", "x");
		SailLoad read = SailLoad.users(1).rampUp(Duration.ofSeconds(5));
		SailSettings.Code own = read.settings(); // read, not used
		SailSettings.Code tests = SailSettings.code();

		IllegalStateException e = assertThrows(IllegalStateException.class, () -> used.settings(tests));
		String eMessage = e.getMessage();

		assertAll(() -> assertTrue(eMessage.contains("call settings(Code) first"), eMessage),
					() -> assertSame(tests, read.settings(tests).settings(), "only the load settings were set, which are kept"),
					() -> assertNotNull(own));
	}

	@Test
	void withoutATestBasesPersistenceTheRunFailsBeforeAnyUserStarts() throws InterruptedException {
		Throwable[] thrown = {null};
		SailLoad load = SailLoad.users(1)
							.environment(new SailSettings.Environment(Map.of(), Map.of(), null, folder))
							.scheduler(users -> scheduler = new FakeScheduler(clock));
		// a new thread has no persistence, whatever other tests left on this one
		Thread bare = new Thread(() -> {
			try {
				load.run(user -> clock.advance(Duration.ofSeconds(1)));
			}
			catch (Throwable t) { // NOSONAR java:S1181 the test reads what the run threw
				thrown[0] = t;
			}
		});
		bare.start();
		bare.join(); // the run's end on that thread

		assertAll(() -> assertTrue(thrown[0] instanceof IllegalStateException, String.valueOf(thrown[0])),
					() -> assertTrue(String.valueOf(thrown[0].getMessage()).contains("AbstractH2Test"), String.valueOf(thrown[0])),
					() -> assertNull(scheduler, "no user was scheduled"));
	}

	@Test
	void aRampUpAsLongAsTheTimeLimitIsRefused() {
		SailSettings settings = resolve(Map.of(SailSettings.LOAD_USERS, "2", SailSettings.LOAD_RAMP_UP, "30s", SailSettings.LOAD_TIME_LIMIT, "30s"),
										Map.of());

		IllegalArgumentException e = assertThrows(IllegalArgumentException.class, () -> Plan.of(settings));

		assertEquals("SAIL load: the ramp-up 30s (-Dsail.load.rampUp) must be shorter than the time limit 30s (-Dsail.load.timeLimit)",
						e.getMessage());
	}

	@Test
	void noEntryStartsOnceTheRunIsStopping() {
		SailLoad.VirtualUser stopped = new SailLoad.VirtualUser(1, new SailScenario(new SailViewRoles()), clock,
																new SailLoadReport.Recorder(), new AtomicBoolean(true));
		List<String> entries = List.of("org/skyve/sail/fixtures/plain.suite.xml", "org/skyve/sail/fixtures/scenario.xml");

		IllegalStateException e = assertThrows(IllegalStateException.class, () -> SailLoad.runEntries(stopped, entries));

		assertAll(() -> assertEquals("SAIL load: org/skyve/sail/fixtures/plain.suite.xml did not start: the run is stopping", e.getMessage()),
					() -> assertTrue(stopped.stopping()));
	}

	@Test
	void aBrowserQuitsWithTheInterruptSetAsideAndPutBack() {
		SmartClientSelenide browser = mock(SmartClientSelenide.class, CALLS_REAL_METHODS);
		WebDriver driver = mock(WebDriver.class);
		boolean[] interruptedWhileQuitting = {true};
		doAnswer(i -> {
			interruptedWhileQuitting[0] = Thread.currentThread().isInterrupted();
			return null;
		}).when(driver).quit();
		browser.driver = driver;

		Thread.currentThread().interrupt(); // as the time limit interrupts a user
		try {
			browser.stopBrowser();
		}
		finally {
			assertTrue(Thread.interrupted(), "the interrupt is put back"); // and cleared, for the next test
		}

		assertFalse(interruptedWhileQuitting[0], "the driver quits with no interrupt, so its requests can be made");
	}

	@Test
	void aUsersEngineStartsNothingOnceTheRunIsStopping() {
		AtomicBoolean stopping = new AtomicBoolean();
		SailScenario engine = SailLoad.users(1).engine(stopping);

		boolean before = engine.stopping();
		stopping.set(true);

		assertAll(() -> assertFalse(before), () -> assertTrue(engine.stopping()));
	}

	private static List<String> messages(MultipleFailuresError e) {
		return e.getFailures().stream().map(Throwable::getMessage).toList();
	}

	@Test
	void eachUserThreadsTraceStartsWithTheUser() {
		PrintStream original = System.out;
		ByteArrayOutputStream captured = new ByteArrayOutputStream();
		try (PrintStream capture = new PrintStream(captured, true, StandardCharsets.UTF_8)) {
			System.setOut(capture);
			fake(SailLoad.users(2)).run(user -> System.out.println("Interaction: Widgets"));
		}
		finally {
			System.setOut(original);
		}

		String trace = captured.toString(StandardCharsets.UTF_8);
		PrintStream after = System.out;
		assertAll(() -> assertTrue(trace.contains("[user 01] Interaction: Widgets"), trace),
					() -> assertTrue(trace.contains("[user 02] SAIL load: iteration 1 passed in 0.0 s"), trace),
					() -> assertTrue(trace.contains("\nSAIL load task: 2 virtual users"), "the summary is not prefixed: " + trace),
					() -> assertSame(original, after, "standard output is put back"));
	}

	@Test
	void theReportIsWrittenAsHtmlAndCsv() throws IOException {
		fake(SailLoad.users(1).iterations(2)).run(user -> user.measure("Save, with \"quotes\"", () -> clock.advance(Duration.ofSeconds(2))));

		Path report;
		try (Stream<Path> runs = Files.list(folder.resolve("reports"))) {
			report = runs.findFirst().orElseThrow();
		}
		String interactions = Files.readString(report.resolve("interactions.csv"));
		String samples = Files.readString(report.resolve("samples.csv"));
		String iterations = Files.readString(report.resolve("iterations.csv"));
		String html = Files.readString(report.resolve("index.html"));
		assertAll(() -> assertTrue(report.getFileName().toString().endsWith("-task"), report.toString()),
					() -> assertEquals("""
										interaction,count,failed,median_ms,p95_ms,max_ms
										"Save, with ""quotes""\",2,0,2000,2000,2000
										""", interactions),
					() -> assertEquals("""
										user,iteration,interaction,start_ms,duration_ms,failed,failure
										1,1,"Save, with ""quotes""\",0,2000,false,""
										1,2,"Save, with ""quotes""\",2000,2000,false,""
										""", samples),
					() -> assertEquals("""
										user,iteration,start_ms,duration_ms,failed,failure
										1,1,0,2000,false,""
										1,2,2000,2000,false,""
										""", iterations),
					() -> assertTrue(html.contains("<td>Save, with &quot;quotes&quot;</td>"), html),
					() -> assertTrue(html.contains("Passed."), html));
	}

	@Test
	void theSettingsBeatTheCodeAsEverySailSettingDoes() {
		Map<Integer, List<Integer>> iterations = new HashMap<>();

		fake(SailLoad.users(1).iterations(1), Map.of(SailSettings.LOAD_USERS, "3"), Map.of("SAIL_LOAD_ITERATIONS", "2"))
			.run(taking(Duration.ofSeconds(1), iterations));

		assertAll(() -> assertEquals(3, iterations.size(), "-Dsail.load.users beats users(1)"),
					() -> assertEquals(List.of(Integer.valueOf(1), Integer.valueOf(2)), iterations.get(Integer.valueOf(3)),
										"SAIL_LOAD_ITERATIONS beats iterations(1)"));
	}

	@Test
	void theLoadSettingsResolveWithTheirSourcesAndDurationFormats() {
		SailSettings settings = resolve(Map.of(SailSettings.LOAD_RAMP_UP, "30s", SailSettings.LOAD_DURATION, "5m",
												SailSettings.LOAD_TIME_LIMIT, "PT1H30M", SailSettings.LOAD_MAX_P95, "1500ms",
												SailSettings.LOAD_MAX_FAILURE_RATE, "2.5"),
										Map.of("SAIL_LOAD_USERS", "10", "SAIL_LOAD_ITERATIONS", "4"));

		assertAll(() -> assertEquals(10, settings.loadUsers()),
					() -> assertEquals("load.users=10 (SAIL_LOAD_USERS)", String.valueOf(settings.setting(SailSettings.LOAD_USERS))),
					() -> assertEquals(Duration.ofSeconds(30), settings.loadRampUp()),
					() -> assertEquals(Duration.ofMinutes(5), settings.loadDuration()),
					() -> assertEquals(4, settings.loadIterations()),
					() -> assertEquals(Duration.ofMinutes(90), settings.loadTimeLimit()),
					() -> assertEquals(Duration.ofMillis(1500), settings.loadMaxP95()),
					() -> assertEquals(2.5, settings.loadMaxFailureRate()),
					() -> assertEquals(Duration.ofHours(2), resolve(Map.of(SailSettings.LOAD_DURATION, "2h"), Map.of()).loadDuration()),
					() -> assertEquals(Duration.ofMinutes(2), resolve(Map.of(SailSettings.LOAD_DURATION, "2 M"), Map.of()).loadDuration()),
					() -> assertEquals(Duration.ZERO, resolve(Map.of(SailSettings.LOAD_RAMP_UP, "0s"), Map.of()).loadRampUp()),
					() -> assertEquals("SAIL_LOAD_MAX_FAILURE_RATE", SailSettings.environmentName(SailSettings.LOAD_MAX_FAILURE_RATE)),
					() -> assertEquals("SAIL_LOAD_RAMP_UP", SailSettings.environmentName(SailSettings.LOAD_RAMP_UP)),
					() -> assertEquals("SAIL_LOAD_MAX_P95", SailSettings.environmentName(SailSettings.LOAD_MAX_P95)));
	}

	@Test
	void theLoadSettingsHaveDefaults() {
		SailSettings settings = resolve(Map.of(), Map.of());

		assertAll(() -> assertEquals(0, settings.loadUsers()),
					() -> assertEquals(Duration.ZERO, settings.loadRampUp()),
					() -> assertNull(settings.loadDuration()),
					() -> assertEquals(0, settings.loadIterations()),
					() -> assertNull(settings.loadTimeLimit()),
					() -> assertEquals(0.0, settings.loadMaxFailureRate()),
					() -> assertNull(settings.loadMaxP95()));
	}

	@Test
	void invalidLoadSettingsFailFastNamingEachKeySourceAndTheValidValues() {
		Map<String, String> invalid = Map.of(SailSettings.LOAD_USERS, "0", SailSettings.LOAD_ITERATIONS, "many",
												SailSettings.LOAD_RAMP_UP, "-5s", SailSettings.LOAD_DURATION, "0s",
												SailSettings.LOAD_TIME_LIMIT, "soon", SailSettings.LOAD_MAX_FAILURE_RATE, "101",
												SailSettings.LOAD_MAX_P95, "fast");

		Map<String, String> none = Map.of();
		IllegalArgumentException e = assertThrows(IllegalArgumentException.class, () -> resolve(invalid, none));

		String message = e.getMessage();
		assertAll(() -> assertTrue(message.contains("sail.load.users=0 (-Dsail.load.users): use a whole number above 0"), message),
					() -> assertTrue(message.contains("sail.load.iterations=many (-Dsail.load.iterations): use a whole number above 0"), message),
					() -> assertTrue(message.contains("sail.load.rampUp=-5s (-Dsail.load.rampUp): use a duration of 0 or more such as 30s, 5m, 1h, 500ms or PT1M30S"), message),
					() -> assertTrue(message.contains("sail.load.duration=0s (-Dsail.load.duration): use a duration above 0"), message),
					() -> assertTrue(message.contains("sail.load.timeLimit=soon (-Dsail.load.timeLimit): use a duration above 0"), message),
					() -> assertTrue(message.contains("sail.load.maxFailureRate=101 (-Dsail.load.maxFailureRate): use a percentage from 0 to 100"), message),
					() -> assertTrue(message.contains("sail.load.maxP95=fast (-Dsail.load.maxP95): use a duration above 0"), message));
	}

	@Test
	void anInvalidSettingFailsBeforeAnyUserStarts() {
		SailLoad load = fake(SailLoad.users(2), Map.of(SailSettings.LOAD_DURATION, "forever"), Map.of());

		assertThrows(IllegalArgumentException.class, () -> load.run(user -> clock.advance(Duration.ofSeconds(1))));
		assertNull(scheduler, "no scheduler was made");
	}

	@Test
	void thePlanNeedsUsersARampUpShorterThanTheDurationAndALongerTimeLimit() {
		SailSettings noUsersSet = resolve(Map.of(), Map.of());
		SailSettings longRampUp = resolve(Map.of(SailSettings.LOAD_USERS, "2", SailSettings.LOAD_RAMP_UP, "1m", SailSettings.LOAD_DURATION, "60s"),
											Map.of());
		SailSettings shortLimit = resolve(Map.of(SailSettings.LOAD_USERS, "2", SailSettings.LOAD_DURATION, "2m", SailSettings.LOAD_TIME_LIMIT, "120s"),
											Map.of());

		IllegalArgumentException noUsers = assertThrows(IllegalArgumentException.class, () -> Plan.of(noUsersSet));
		IllegalArgumentException rampUp = assertThrows(IllegalArgumentException.class, () -> Plan.of(longRampUp));
		IllegalArgumentException timeLimit = assertThrows(IllegalArgumentException.class, () -> Plan.of(shortLimit));

		assertAll(() -> assertEquals("SAIL load: set the number of virtual users, with SailLoad.users(n), -Dsail.load.users or SAIL_LOAD_USERS",
										noUsers.getMessage()),
					() -> assertEquals("SAIL load: the ramp-up 1m (-Dsail.load.rampUp) must be shorter than the duration 60s (-Dsail.load.duration), which includes it",
										rampUp.getMessage()),
					() -> assertEquals("SAIL load: the time limit 120s (-Dsail.load.timeLimit) must be longer than the duration 2m (-Dsail.load.duration)",
										timeLimit.getMessage()));
	}

	@Test
	void thePlanDescribesItself() {
		Plan plan = Plan.of(resolve(Map.of(SailSettings.LOAD_USERS, "5", SailSettings.LOAD_RAMP_UP, "20s", SailSettings.LOAD_DURATION, "2m",
											SailSettings.LOAD_MAX_FAILURE_RATE, "1", SailSettings.LOAD_MAX_P95, "3s"), Map.of()));

		assertEquals("5 virtual users, ramp-up PT20S, duration PT2M, time limit PT7M, max failure rate 1.0%, max p95 PT3S", plan.toString());
	}

	@Test
	void aSuiteWithABracketIsRefusedUnlessAllowed() {
		SailLoad load = fake(SailLoad.users(2));

		IllegalArgumentException e = assertThrows(IllegalArgumentException.class, () -> load.run("org/skyve/sail/fixtures/bracket.suite.xml"));
		String eMessage = e.getMessage();

		assertAll(() -> assertTrue(eMessage.startsWith("SAIL load: the suite org/skyve/sail/fixtures/bracket.suite.xml has a bracket"), eMessage),
					() -> assertTrue(eMessage.contains("allowSuiteBracket()"), eMessage),
					() -> assertNull(scheduler, "refused before any user starts"));
	}

	@Test
	void aSuiteWithoutABracketAScenarioAndAnAllowedBracketAreAccepted() {
		IllegalStateException started = new IllegalStateException("the users would start now");
		SailLoad.Scheduler refusing = new SailLoad.Scheduler() {
			@Override
			public void schedule(Runnable user, Duration delay) {
				throw started;
			}

			@Override
			public boolean awaitEnd(Duration limit) {
				return true;
			}

			@Override
			public boolean stop(Duration limit) {
				return true;
			}
		};

		SailLoad plain = fake(SailLoad.users(1)).scheduler(users -> refusing);
		SailLoad allowing = fake(SailLoad.users(1)).allowSuiteBracket().scheduler(users -> refusing);

		assertAll(() -> assertSame(started, assertThrows(IllegalStateException.class,
															() -> plain.run("org/skyve/sail/fixtures/plain.suite.xml",
																			"org/skyve/sail/fixtures/scenario.xml"))),
					() -> assertSame(started, assertThrows(IllegalStateException.class, () -> allowing.run("org/skyve/sail/fixtures/bracket.suite.xml"))));
	}

	@Test
	void aMissingFileIsRefused() {
		SailLoad load = fake(SailLoad.users(1));

		IllegalArgumentException missing = assertThrows(IllegalArgumentException.class, () -> load.run("sail/no-such.xml"));
		IllegalArgumentException none = assertThrows(IllegalArgumentException.class, load::run);

		assertAll(() -> assertEquals("SAIL resource sail/no-such.xml is not on the test classpath", missing.getMessage()),
					() -> assertEquals("SAIL load: name at least one SAIL file to run", none.getMessage()));
	}

	@Test
	void viewRolesAreCheckedAsTheyAreGiven() {
		SailLoad load = SailLoad.users(1);

		assertAll(() -> assertThrows(IllegalArgumentException.class, () -> load.viewRoles("jane")),
					() -> assertSame(load, load.viewRoles("jane{run}", "admin.BasicUser")));
	}

	private SailSettings resolve(Map<String, String> systemProperties, Map<String, String> environment) {
		return SailSettings.resolve(new SailSettings.Environment(systemProperties, environment, null, folder), List.of());
	}

	/** The real scheduler runs each user on a thread of its own, waits for them all to end, and does so without a limit when given none. */
	@Test
	void theRealSchedulerRunsEachUserOnAThreadOfItsOwnAndWaitsForTheEnd() throws InterruptedException {
		SailLoad.ExecutorScheduler real = new SailLoad.ExecutorScheduler(2);
		Set<String> threads = ConcurrentHashMap.newKeySet();
		AtomicInteger ran = new AtomicInteger();
		for (int i = 0; i < 2; i++) {
			real.schedule(() -> {
				threads.add(Thread.currentThread().getName());
				ran.incrementAndGet();
			}, Duration.ZERO);
		}

		boolean ended = real.awaitEnd(null); // returns when both users have ended

		assertAll(() -> assertTrue(ended), () -> assertEquals(2, ran.get()),
					() -> assertTrue(threads.stream().allMatch(name -> name.startsWith("sail-load-")), threads.toString()));
	}

	/** The real scheduler gives up waiting at a limit that a user outlasts, and interrupts the users still running when told to stop. */
	@Test
	void theRealSchedulerStopsUsersStillRunningByInterruptingThem() throws InterruptedException {
		SailLoad.ExecutorScheduler real = new SailLoad.ExecutorScheduler(1);
		CountDownLatch running = new CountDownLatch(1);
		AtomicBoolean interrupted = new AtomicBoolean();
		real.schedule(() -> {
			running.countDown();
			try {
				new CountDownLatch(1).await(); // a user's blocked wait, which nothing ends but the interrupt
			}
			catch (@SuppressWarnings("unused") InterruptedException e) {
				interrupted.set(true);
			}
		}, Duration.ZERO);
		assertTrue(running.await(30, TimeUnit.SECONDS), "the user started"); // the event this waits for: the user thread running

		boolean endedInTime = real.awaitEnd(Duration.ofMillis(1));
		boolean stopped = real.stop(Duration.ofSeconds(30)); // returns once the interrupted user ends

		assertAll(() -> assertFalse(endedInTime, "the user outlasts the limit"), () -> assertTrue(stopped), () -> assertTrue(interrupted.get()));
	}

	@Test
	void aNewRunStartsWithItsOwnSettingsAndIsNotSharedWithAnother() {
		SailLoad first = SailLoad.create();
		SailLoad second = SailLoad.create();
		assertAll(() -> assertNotNull(first.settings()), () -> assertTrue(first != second), () -> assertTrue(first.settings() != second.settings()));
	}

	/** Settings that cannot be resolved count as settings the run's own builder holds, so a test's settings are refused, not lost. */
	@Test
	void anInvalidSettingOnTheRunsOwnBuilderIsRefusedNotLost() {
		SailLoad used = SailLoad.users(1);
		used.settings().set(SailSettings.BASE_URL, "not a url");
		SailSettings.Code tests = SailSettings.code();
		IllegalStateException e = assertThrows(IllegalStateException.class, () -> used.settings(tests));
		String eMessage = e.getMessage();
		assertTrue(eMessage.contains("call settings(Code) first"), eMessage);
	}

	/** Each virtual user's engine has the roles the run was given, and the browsers it was given. */
	@Test
	void eachUsersEngineHasTheRunsViewRolesAndBrowsers() throws ReflectiveOperationException {
		BrowserConfiguration tablet = new BrowserConfiguration();
		SailScenario engine = SailLoad.users(1)
										.viewRoles("jane{run}", "admin.BasicUser", "admin.Other")
										.viewRoles("joe", "admin.Third")
										.browser(UserAgentType.tablet, () -> tablet)
										.engine(new AtomicBoolean());
		Method configuration = SailScenario.class.getDeclaredMethod("configuration", UserAgentType.class);
		configuration.setAccessible(true);
		assertAll(() -> assertEquals(List.of("admin.BasicUser", "admin.Other"), engine.viewRoles().roleNames("jane{run}", "jane1")),
					() -> assertEquals(List.of("admin.Third"), engine.viewRoles().roleNames("joe", "joe")),
					() -> assertSame(tablet, configuration.invoke(engine, UserAgentType.tablet)),
					() -> assertTrue(tablet != configuration.invoke(engine, UserAgentType.desktop), "another type has the default"));
	}

	/** Prints on a thread that is not a virtual user's, and an object, while the run lasts: the first has no prefix. */
	@Test
	void anotherThreadsTraceAndAnObjectsAreHandledByThePrefixingStream() {
		PrintStream original = System.out;
		ByteArrayOutputStream captured = new ByteArrayOutputStream();
		try (PrintStream capture = new PrintStream(captured, true, StandardCharsets.UTF_8)) {
			System.setOut(capture);
			fake(SailLoad.users(1)).run(user -> {
				System.out.println(new StringBuilder("an object"));
				Thread other = new Thread(() -> System.out.println("from another thread"));
				other.start();
				other.join(); // ends when it has printed
			});
		}
		finally {
			System.setOut(original);
		}
		String trace = captured.toString(StandardCharsets.UTF_8);
		assertAll(() -> assertTrue(trace.contains("[user 01] an object"), trace),
					() -> assertTrue(trace.contains("\nfrom another thread\n"), "no prefix: " + trace));
	}

	/** Without a given report directory, the report goes under target/sail/load of the working directory. */
	@Test
	void theReportGoesUnderTheWorkingDirectoryWhenNoDirectoryIsGiven() throws IOException {
		SailLoad load = SailLoad.users(1).clock(clock)
								.scheduler(users -> scheduler = new FakeScheduler(clock))
								.environment(new SailSettings.Environment(Map.of(), Map.of(), null, folder))
								.userThread(() -> () -> {
									// fake users need no persistence
								});
		load.run(user -> clock.advance(Duration.ofSeconds(1)));
		try (Stream<Path> reports = Files.walk(folder.resolve("target").resolve("sail").resolve("load"))) {
			assertTrue(reports.anyMatch(path -> path.getFileName().toString().equals("index.html")));
		}
	}

	/** A report that cannot be written is said so on the trace, and the verdict is the run's. */
	@Test
	void aReportThatCannotBeWrittenIsSaidSoAndNotFatal() throws IOException {
		Path inTheWay = Files.writeString(folder.resolve("not-a-folder"), "a file");
		PrintStream original = System.out;
		ByteArrayOutputStream captured = new ByteArrayOutputStream();
		try (PrintStream capture = new PrintStream(captured, true, StandardCharsets.UTF_8)) {
			System.setOut(capture);
			fake(SailLoad.users(1)).reportDirectory(inTheWay).run(user -> clock.advance(Duration.ofSeconds(1)));
		}
		finally {
			System.setOut(original);
		}
		String trace = captured.toString(StandardCharsets.UTF_8);
		assertTrue(trace.contains("SAIL load: could not write the report in " + inTheWay), trace);
	}

	/**
	 * Without a given environment a run resolves its settings from this JVM's own sources, which are isolated here (no
	 * {@code sail.*} system properties, and a home directory of the test's with the properties file), so that the
	 * developer's own are never read.
	 */
	@Test
	void aRunWithoutAnEnvironmentResolvesItsSettingsFromThisJvm() throws IOException {
		Path home = Files.createDirectories(folder.resolve("home").resolve(".skyve"));
		Files.writeString(home.resolve("sail.properties"), "sail.load.users=3\n");
		Map<Integer, List<Integer>> iterations = new HashMap<>();
		JvmSettings.isolated(folder.resolve("home"), () -> {
			SailLoad.create().clock(clock)
								.scheduler(users -> scheduler = new FakeScheduler(clock))
								.reportDirectory(folder.resolve("reports"))
								.userThread(() -> () -> {
									// fake users need no persistence
								})
								.run(taking(Duration.ofSeconds(1), iterations));
			return null;
		});
		assertEquals(3, iterations.size(), "the file's three users ran");
	}

	/** With the test's persistence present, each user's thread gets one with the test's user, begun, and rolled back and closed at the end. */
	@Test
	void eachUsersThreadHasAPersistenceWithTheTestsUserWhileItRuns() throws ReflectiveOperationException {
		AbstractPersistence persistence = mock(AbstractPersistence.class);
		User testUser = mock(User.class);
		when(persistence.getUser()).thenReturn(testUser);
		Field field = AbstractPersistence.class.getDeclaredField("threadLocalPersistence");
		field.setAccessible(true);
		@SuppressWarnings("unchecked")
		ThreadLocal<AbstractPersistence> threadLocal = (ThreadLocal<AbstractPersistence>) field.get(null);
		AbstractPersistence previous = threadLocal.get();
		threadLocal.set(persistence);
		try {
			SailLoad.users(1).clock(clock)
							.scheduler(users -> scheduler = new FakeScheduler(clock))
							.environment(new SailSettings.Environment(Map.of(), Map.of(), null, folder))
							.reportDirectory(folder.resolve("reports"))
							.run(user -> clock.advance(Duration.ofSeconds(1)));
			org.mockito.InOrder order = org.mockito.Mockito.inOrder(persistence);
			order.verify(persistence).setUser(testUser);
			order.verify(persistence).begin();
			order.verify(persistence).rollback();
			order.verify(persistence).commit(true);
		}
		finally {
			if (previous == null) {
				threadLocal.remove();
			}
			else {
				threadLocal.set(previous);
			}
		}
	}

	private static final String LOAD_AUTOMATION = "<automation uxui=\"tablet\" userAgentType=\"tablet\" xmlns=\"http://www.skyve.org/xml/sail\">" +
													"<interaction name=\"%s\"><method><comment>a step</comment></method></interaction></automation>";

	/** A user whose engine runs each automation by a runner that throws what the test says for the automation. */
	private SailLoad.VirtualUser failingUser(Map<String, Throwable> failures) {
		SailScenario engine = new SailScenario(new SailViewRoles(),
												(smartClient, configuration, resolved) -> mock(PrimeFacesSelenide.class),
												(automation, browser, run, settings) -> {
													Throwable failure = failures.get(automation.getInteractions().get(0).getName());
													if (failure instanceof Error error) {
														throw error;
													}
													if (failure instanceof RuntimeException runtime) {
														throw runtime;
													}
												},
												new SailSettings.Environment(Map.of(SailSettings.BASE_URL, "http://localhost:1/sail-load-test/"), Map.of(), null, folder));
		return new SailLoad.VirtualUser(1, engine, clock, new SailLoadReport.Recorder(), new AtomicBoolean());
	}

	private String entry(String name) throws IOException {
		return Files.writeString(folder.resolve(name + ".xml"), LOAD_AUTOMATION.formatted(name)).toString();
	}

	/** One entry that fails fails the iteration with the failure the scenario reports, which keeps what the script threw as its cause. */
	@Test
	void aSingleFailedEntryFailsTheIterationWithTheScenariosFailure() throws IOException {
		AssertionError broken = new AssertionError("broken script");
		IllegalStateException crashed = new IllegalStateException("crashed script");
		SailLoad.VirtualUser user = failingUser(Map.of("broken", broken, "crashed", crashed));
		List<String> passing = List.of(entry("fine"));
		List<String> assertion = List.of(entry("fine"), entry("broken"));
		List<String> runtime = List.of(entry("crashed"));
		try {
			SailLoad.runEntries(user, passing);
			AssertionError asserted = assertThrows(AssertionError.class, () -> SailLoad.runEntries(user, assertion));
			String assertedMessage = asserted.getMessage();
			AssertionError thrown = assertThrows(AssertionError.class, () -> SailLoad.runEntries(user, runtime));
			String thrownMessage = thrown.getMessage();
			assertAll(() -> assertTrue(assertedMessage.endsWith("failed: broken script"), assertedMessage),
						() -> assertSame(broken, asserted.getCause()),
						() -> assertTrue(thrownMessage.endsWith("failed: crashed script"), thrownMessage),
						() -> assertSame(crashed, thrown.getCause()));
		}
		finally {
			SailServerLock.releaseAll();
		}
	}

	/** Several failed entries fail the iteration together, each failure kept, and the entries after one still run. */
	@Test
	void severalFailedEntriesFailTogetherAndEachOneRuns() throws IOException {
		SailLoad.VirtualUser user = failingUser(Map.of("one", new AssertionError("first broke"), "two", new IllegalStateException("second broke")));
		List<String> entries = List.of(entry("one"), entry("two"), "no/such/entry.xml");
		try {
			MultipleFailuresError e = assertThrows(MultipleFailuresError.class, () -> SailLoad.runEntries(user, entries));
			String eMessage = e.getMessage();
			List<String> messages = messages(e);
			assertAll(() -> assertTrue(eMessage.startsWith("SAIL load: 3 of 3 entries failed"), eMessage),
						() -> assertEquals(3, messages.size(), messages.toString()),
						() -> assertTrue(messages.get(0).endsWith("failed: first broke"), messages.get(0)),
						() -> assertTrue(messages.get(1).endsWith("failed: second broke"), messages.get(1)),
						() -> assertEquals("no/such/entry.xml is neither a file nor a resource on the test classpath", messages.get(2)));
		}
		finally {
			SailServerLock.releaseAll();
		}
	}

	/** A file suite with a bracket is refused as a resource one is, and a scenario file or a suite file without one is accepted. */
	@Test
	void aFileSuiteIsCheckedForABracketLikeAResourceOne() throws IOException {
		Files.writeString(folder.resolve("a.xml"), LOAD_AUTOMATION.formatted("a"));
		Files.writeString(folder.resolve("s.xml"), LOAD_AUTOMATION.formatted("s"));
		Path bracketed = Files.writeString(folder.resolve("bracketed.suite.xml"),
											"<suite xmlns=\"http://www.skyve.org/xml/sail\"><setUp file=\"s.xml\"/><member file=\"a.xml\"/></suite>");
		Path plain = Files.writeString(folder.resolve("plain.suite.xml"), "<suite xmlns=\"http://www.skyve.org/xml/sail\"><member file=\"a.xml\"/></suite>");
		Path scenario = Files.writeString(folder.resolve("w.xml"), LOAD_AUTOMATION.formatted("w"));
		SailLoad load = fake(SailLoad.users(1));
		SailLoad allowing = fake(SailLoad.users(1)).allowSuiteBracket();
		IllegalArgumentException e = assertThrows(IllegalArgumentException.class, () -> load.run(bracketed.toString()));
		String eMessage = e.getMessage();
		assertAll(() -> assertTrue(eMessage.startsWith("SAIL load: the suite " + bracketed + " has a bracket"), eMessage),
					() -> assertNull(scheduler, "refused before any user starts"),
					// the plain suite, the scenario and the allowed bracket get past the check: the run then ends with no iteration (no user ran here)
					() -> assertThrows(MultipleFailuresError.class, () -> fake(SailLoad.users(1)).scheduler(users -> new FakeScheduler(clock) {
								@Override
								public void schedule(Runnable user, Duration delay) {
									// no user runs: only the check is under test
								}

								@Override
								public boolean awaitEnd(Duration limit) {
									return true;
								}
							}).run(plain.toString(), scenario.toString())),
					() -> assertThrows(MultipleFailuresError.class, () -> allowing.scheduler(users -> new FakeScheduler(clock) {
								@Override
								public void schedule(Runnable user, Duration delay) {
									// no user runs
								}

								@Override
								public boolean awaitEnd(Duration limit) {
									return true;
								}
							}).run(bracketed.toString())));
	}

	/** A browser that will not stop does not hide the failure the iteration already had. */
	@Test
	void aBrowserThatWillNotStopDoesNotHideTheIterationsOwnFailure() {
		SailLoadReport report = fake(SailLoad.users(1))
									.browserCloser(scenario -> {
										throw new AssertionError("quit failed");
									})
									.execute("test", user -> {
										throw new AssertionError("the iteration broke");
									});

		assertEquals("the iteration broke", report.failureKinds().get(0).message());
	}

	/** Users that cannot be scheduled, and a wait for the ones that were that is interrupted, keep the interrupt for the test's caller. */
	@Test
	void anInterruptedStopAfterAUserCouldNotBeScheduledKeepsTheInterrupt() {
		IllegalStateException refused = new IllegalStateException("rejected");
		SailLoad load = fake(SailLoad.users(2)).scheduler(users -> new SailLoad.Scheduler() {
			@Override
			public void schedule(Runnable user, Duration delay) {
				throw refused;
			}

			@Override
			public boolean awaitEnd(Duration limit) {
				return true;
			}

			@Override
			public boolean stop(Duration limit) throws InterruptedException {
				throw new InterruptedException("the stop was interrupted");
			}
		});
		try {
			IllegalStateException e = assertThrows(IllegalStateException.class, () -> load.execute("test", user -> clock.advance(Duration.ofSeconds(1))));
			assertSame(refused, e);
		}
		finally {
			assertTrue(Thread.interrupted(), "the interrupt is kept for the test's caller"); // and cleared, for the next test
		}
	}

	/** Files run for each iteration by their names; with no server to sign in to, each iteration fails before any browser starts. */
	@Test
	void filesNamedToRunAreRunByEachIterationAndFailWithNoServer() throws IOException {
		Path file = Files.writeString(folder.resolve("a.xml"), LOAD_AUTOMATION.formatted("a"));
		AssertionError e = assertThrows(AssertionError.class, () -> fake(SailLoad.users(1)).run(file.toString()));
		String eMessage = e.getMessage();
		assertTrue(eMessage.contains("1 virtual users, 1 iterations (0 passed, 1 failed"), eMessage);
	}
}
