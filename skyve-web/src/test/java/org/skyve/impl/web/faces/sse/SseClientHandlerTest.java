package org.skyve.impl.web.faces.sse;

import static org.hamcrest.CoreMatchers.is;
import static org.hamcrest.CoreMatchers.not;
import static org.hamcrest.CoreMatchers.nullValue;
import static org.hamcrest.MatcherAssert.assertThat;
import static org.hamcrest.Matchers.allOf;
import static org.hamcrest.Matchers.contains;
import static org.hamcrest.Matchers.containsString;
import static org.hamcrest.Matchers.greaterThan;
import static org.hamcrest.Matchers.greaterThanOrEqualTo;
import static org.hamcrest.Matchers.hasItems;
import static org.hamcrest.Matchers.lessThanOrEqualTo;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.junit.jupiter.api.Assertions.fail;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.io.BufferedReader;
import java.io.File;
import java.io.IOException;
import java.io.InputStream;
import java.io.InputStreamReader;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.net.HttpURLConnection;
import java.net.URL;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.UUID;
import java.util.concurrent.BlockingDeque;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.CompletionException;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.TimeUnit;
import java.util.stream.Stream;

import org.glassfish.jersey.media.sse.OutboundEvent;
import org.glassfish.jersey.server.ResourceConfig;
import org.glassfish.jersey.servlet.ServletContainer;
import org.glassfish.jersey.servlet.ServletProperties;
import org.glassfish.jersey.test.DeploymentContext;
import org.glassfish.jersey.test.JerseyTest;
import org.glassfish.jersey.test.ServletDeploymentContext;
import org.glassfish.jersey.test.grizzly.GrizzlyWebTestContainerFactory;
import org.glassfish.jersey.test.spi.TestContainerFactory;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.EXT;
import org.skyve.cache.SessionCacheConfig;
import org.skyve.domain.messages.MessageSeverity;
import org.skyve.impl.cache.DefaultCaching;
import org.skyve.impl.cache.StateUtil;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.service.sse.SseClientHandler;
import org.skyve.web.WebContext;

import jakarta.servlet.Filter;
import jakarta.servlet.FilterChain;
import jakarta.servlet.ServletException;
import jakarta.servlet.ServletRequest;
import jakarta.servlet.ServletResponse;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpSession;
import jakarta.ws.rs.client.Client;
import jakarta.ws.rs.client.ClientBuilder;
import jakarta.ws.rs.client.ClientRequestFilter;
import jakarta.ws.rs.client.WebTarget;
import jakarta.ws.rs.core.Response;
import jakarta.ws.rs.sse.InboundSseEvent;
import jakarta.ws.rs.sse.OutboundSseEvent;
import jakarta.ws.rs.sse.Sse;
import jakarta.ws.rs.sse.SseBroadcaster;
import jakarta.ws.rs.sse.SseEventSink;
import jakarta.ws.rs.sse.SseEventSource;

/**
 * Integration and unit tests for {@link SseClientHandler}.
 *
 * <p>Integration tests (those that require a live HTTP connection) extend
 * {@link JerseyTest} and are run against an embedded Grizzly servlet container.
 * A {@link SessionInjectionServletFilter} is registered in the deployment so
 * that every inbound request carries an authenticated {@link org.skyve.metadata.user.User}
 * in the HTTP session, mirroring normal application behaviour.
 *
 * <p>Unit tests operate directly on a {@link SseClientHandler} instance via
 * package-visible reflection helpers ({@link #getMessageQueue},
 * {@link #setSink}, {@link #setUserId}) so that the JAX-RS machinery is not
 * required and the tests remain fast and deterministic.
 *
 * <p><strong>Static state:</strong> {@link PushMessage#RECEIVERS} and the
 * push reaper are cleaned up in {@link #clearReceiversBeforeTest()} /
 * {@link #clearReceiversAfterTest()} so that tests do not interfere with each
 * other.
 */
@SuppressWarnings({"resource", "boxing", "java:S4144", "java:S1612", "java:S2925"})
class SseClientHandlerTest extends JerseyTest {

	private static final String TEST_USER_ID = "dead-beef";

	/**
	 * How long a test waits for something that should happen at once: well under the one-minute keep-alive
	 * the eviction tests set, so nothing they see can come from a keep-alive.
	 */
	private static final int AWAIT_SECONDS = 5;

	private boolean originalForceNonPersistentCaching;
	private String originalCacheDirectory;
	private SessionCacheConfig originalSessionCache;
	private Path cacheDirectory;

	/**
	 * Ensure RECEIVERS is empty and no reaper is running before each test so
	 * that static state from one test cannot affect another, and start the caches.
	 */
	@BeforeEach
	void clearReceiversBeforeTest() throws IOException {
		org.skyve.util.PushMessage.stopReaper();
		org.skyve.util.PushMessage.RECEIVERS.clear();
		startCaching();
	}

	/**
	 * Starts the caches so that {@link SessionInjectionServletFilter} can register
	 * its session, which the endpoint checks before accepting the session user.
	 */
	private void startCaching() throws IOException {
		originalForceNonPersistentCaching = UtilImpl.FORCE_NON_PERSISTENT_CACHING;
		originalCacheDirectory = UtilImpl.CACHE_DIRECTORY;
		originalSessionCache = UtilImpl.SESSION_CACHE;

		cacheDirectory = Files.createTempDirectory("sse-client-handler-cache");
		UtilImpl.FORCE_NON_PERSISTENT_CACHING = true;
		UtilImpl.CACHE_DIRECTORY = cacheDirectory.toString() + File.separator;
		UtilImpl.SESSION_CACHE = new SessionCacheConfig(100, 10);

		DefaultCaching.get().shutdown();
		DefaultCaching.get().startup();
	}

	/**
	 * Defensive teardown: stop the reaper and clear RECEIVERS after each test
	 * in case a test threw before reaching its own finally block, and stop the caches.
	 */
	@AfterEach
	void clearReceiversAfterTest() throws IOException {
		org.skyve.util.PushMessage.stopReaper();
		org.skyve.util.PushMessage.RECEIVERS.clear();
		SessionInjectionServletFilter.SERVED.clear();
		stopCaching();
	}

	/**
	 * Stops the caches and restores the cache configuration.
	 */
	private void stopCaching() throws IOException {
		StateUtil.removeSessions(TEST_USER_ID);
		DefaultCaching.get().shutdown();
		UtilImpl.FORCE_NON_PERSISTENT_CACHING = originalForceNonPersistentCaching;
		UtilImpl.CACHE_DIRECTORY = originalCacheDirectory;
		UtilImpl.SESSION_CACHE = originalSessionCache;

		if (cacheDirectory != null) {
			try (Stream<Path> paths = Files.walk(cacheDirectory)) {
				paths.sorted((a, b) -> b.compareTo(a))
					.map(Path::toFile)
					.forEach(File::delete);
			}
		}
	}

	/**
	 * Configures the Jersey test deployment with {@link SseClientHandler} and the
	 * {@link SessionInjectionServletFilter} that injects a test user into every
	 * HTTP session, matching the security context expected by the endpoint.
	 *
	 * @return the deployment context for the embedded Grizzly servlet container
	 */
	@Override
	protected DeploymentContext configureDeployment() {
		ResourceConfig config = new ResourceConfig(SseClientHandler.class);

		config.property(ServletProperties.JAXRS_APPLICATION_CLASS, ResourceConfig.class.getName());
		return ServletDeploymentContext
				.forServlet(new ServletContainer(config))
				.addFilter(SessionInjectionServletFilter.class, "testfilter")
				.build();
	}

	/**
	 * Returns a Grizzly-based servlet test container factory so that the
	 * full servlet pipeline (filters, session management) is exercised.
	 *
	 * @return the {@link GrizzlyWebTestContainerFactory}
	 */
	@Override
	protected TestContainerFactory getTestContainerFactory() {
		return new GrizzlyWebTestContainerFactory();
	}

	@Test
	void testStreamEventsEndpoint() throws Exception {
		int originalKeepAlive = UtilImpl.PUSH_KEEP_ALIVE_TIME_IN_SECONDS;
		UtilImpl.PUSH_KEEP_ALIVE_TIME_IN_SECONDS = 1;
		try {

			assertEquals(0, org.skyve.util.PushMessage.RECEIVERS.size());

			WebTarget target = target("stream");

			List<InboundSseEvent> events = new ArrayList<>();

			try (SseEventSource eventSource = SseEventSource.target(target).build()) {
				eventSource.register(
						inboundEvent -> {
							events.add(inboundEvent);
						},
						ex -> {
							// handle error
							System.out.print(ex);
						},
						() -> {
							// on complete
						});
				eventSource.open();

				org.skyve.util.PushMessage msg = new org.skyve.util.PushMessage()
						.user(TEST_USER_ID)
						.growl(MessageSeverity.info, "I'm a unit test");
				EXT.push(msg);

				// Wait one moment
				TimeUnit.SECONDS.sleep(1);

				// Close the client side
				eventSource.close();

				// Wait for a keep-alive attempt to detect the disconnect and clean-up
				for (int waitIterations = 5; org.skyve.util.PushMessage.RECEIVERS.size() > 0 && waitIterations > 0; --waitIterations) {
					TimeUnit.SECONDS.sleep(1);
				}
			}

			// Should have received at least one event
			assertThat(events.size(), greaterThan(1));

			// Pushes should carry an event ID for Last-Event-ID reconnection support
			InboundSseEvent dataEvent = events.stream()
					.filter(SseClientHandlerTest::isPush)
					.findFirst()
					.orElse(null);
			assertThat("Expected at least one push", dataEvent, is(not(nullValue())));
			assertThat("Pushes should have an ID", dataEvent.getId(), is(not(nullValue())));

			// SseClientHandler should have unregistered itself
			assertEquals(0, org.skyve.util.PushMessage.RECEIVERS.size());
		} finally {
			UtilImpl.PUSH_KEEP_ALIVE_TIME_IN_SECONDS = originalKeepAlive;
		}
	}

	/**
	 * close() from another thread deregisters the receiver and drops queued messages, and the request thread ends
	 * the stream: it sends the last event and closes the sink as streamEvents returns. The request runs on the test
	 * thread; the close comes in during its opening event.
	 */
	@Test
	@SuppressWarnings("static-method")
	void testCloseCleansUpHandlerState() throws Exception {
		SseClientHandler handler = new SseClientHandler();
		RecordingSink sink = new RecordingSink();
		org.skyve.util.PushMessage queued = new org.skyve.util.PushMessage().growl(MessageSeverity.info, "queued");
		sink.onSend(0, () -> {
			handler.sendMessage(queued);
			assertTrue(org.skyve.util.PushMessage.RECEIVERS.contains(handler));
			handler.close();
			assertFalse(org.skyve.util.PushMessage.RECEIVERS.contains(handler), "close() should deregister the receiver");
			assertFalse(queueContains(handler, queued), "close() should drop queued messages");
			assertFalse(sink.isClosed(), "close() leaves the sink to the request thread");
		});

		serve(handler, sink);

		assertTrue(sink.isClosed(), "the request thread closes the sink");
		assertEquals(2, sink.sent.size(), "the opening event and the last event, not the dropped message");
		assertClosingEvent(sink);

		// Ensure idempotency
		handler.close();
		assertFalse(org.skyve.util.PushMessage.RECEIVERS.contains(handler));
	}

	/**
	 * A sink that fails to close as the request ends does not stop the clean-up.
	 */
	@Test
	@SuppressWarnings("static-method")
	void testCloseCleansUpAfterSinkIOException() throws Exception {
		SseClientHandler handler = new SseClientHandler();
		RecordingSink sink = new RecordingSink();
		sink.failClose = true;
		sink.onSend(0, handler::close);

		serve(handler, sink);
		handler.close();

		assertEquals(1, sink.closeCalls, "closed once, by the request thread");
		assertFalse(org.skyve.util.PushMessage.RECEIVERS.contains(handler));
	}

	@Test
	@SuppressWarnings("static-method")
	void testSendMessageIgnoredAfterClose() throws Exception {
		SseClientHandler handler = new SseClientHandler();
		TrackingSseEventSink sink = new TrackingSseEventSink();

		setSink(handler, sink);
		handler.close();

		org.skyve.util.PushMessage afterClose = new org.skyve.util.PushMessage().growl(MessageSeverity.info, "after-close");
		handler.sendMessage(afterClose);

		assertFalse(queueContains(handler, afterClose), "sendMessage() should be ignored after close");
	}

	/**
	 * F1's registration window: close() comes in while the opening event is being written, before the loop's
	 * first check. The last event is still sent.
	 */
	@Test
	@SuppressWarnings("static-method")
	void testLastEventIsSentWhenClosedWhileRegistering() throws Exception {
		SseClientHandler handler = new SseClientHandler();
		RecordingSink sink = new RecordingSink();
		sink.onSend(0, handler::close);

		serve(handler, sink);

		assertEquals(2, sink.sent.size());
		assertEquals("opened", sink.sent.get(0).getComment());
		assertClosingEvent(sink);
	}

	/**
	 * F1's mid-send window: close() comes in while a push is being written. The push completes, then the last
	 * event is sent.
	 */
	@Test
	@SuppressWarnings("static-method")
	void testLastEventIsSentWhenClosedDuringAPush() throws Exception {
		SseClientHandler handler = new SseClientHandler();
		RecordingSink sink = new RecordingSink();
		sink.onSend(0, () -> handler.sendMessage(new org.skyve.util.PushMessage().growl(MessageSeverity.info, "push")));
		sink.onSend(1, handler::close);

		serve(handler, sink);

		assertEquals(3, sink.sent.size());
		assertThat(String.valueOf(sink.sent.get(1).getData()), containsString("\"push\""));
		assertClosingEvent(sink);
	}

	/**
	 * F1's full queue: pushes that passed sendMessage's closed check refill the queue after close() cleared it,
	 * so the wake-up does not fit. The loop still ends on closed and sends the last event, not those pushes.
	 */
	@Test
	@SuppressWarnings("static-method")
	void testLastEventIsSentWhenTheWakeUpIsLostToAFullQueue() throws Exception {
		int originalQueueSize = UtilImpl.PUSH_MESSAGE_QUEUE_SIZE;
		UtilImpl.PUSH_MESSAGE_QUEUE_SIZE = 2;
		try {
			SseClientHandler handler = new SseClientHandler();
			RecordingSink sink = new RecordingSink();
			sink.onSend(0, () -> {
				handler.close();
				// as if racing pushes had filled the queue between close()'s clear and its wake-up
				BlockingDeque<org.skyve.util.PushMessage> queue = getMessageQueue(handler);
				queue.clear();
				assertTrue(queue.offerLast(new org.skyve.util.PushMessage().growl(MessageSeverity.info, "racing 1")));
				assertTrue(queue.offerLast(new org.skyve.util.PushMessage().growl(MessageSeverity.info, "racing 2")));
				assertEquals(0, queue.remainingCapacity(), "no room for a wake-up");
			});

			serve(handler, sink);

			assertEquals(2, sink.sent.size(), "the opening event and the last event");
			assertClosingEvent(sink);
		}
		finally {
			UtilImpl.PUSH_MESSAGE_QUEUE_SIZE = originalQueueSize;
		}
	}

	/**
	 * A failed send closes the sink, so no last event follows it, even when close() came in during that send.
	 */
	@Test
	@SuppressWarnings("static-method")
	void testNoLastEventAfterAFailedSend() throws Exception {
		SseClientHandler handler = new SseClientHandler();
		RecordingSink sink = new RecordingSink();
		sink.onSend(0, () -> {
			handler.close();
			sink.failSends = true;
		});
		sink.onSend(1, () -> fail("nothing is sent after the first send fails"));

		serve(handler, sink);

		assertEquals(1, sink.sent.size());
		assertTrue(sink.isClosed());
	}

	/**
	 * The same for a push: close() comes in while a push is being written, the write fails, and nothing follows.
	 */
	@Test
	@SuppressWarnings("static-method")
	void testNoLastEventAfterAFailedPush() throws Exception {
		SseClientHandler handler = new SseClientHandler();
		RecordingSink sink = new RecordingSink();
		sink.onSend(0, () -> handler.sendMessage(new org.skyve.util.PushMessage().growl(MessageSeverity.info, "push")));
		sink.onSend(1, () -> {
			handler.close();
			sink.failSends = true;
		});
		sink.onSend(2, () -> fail("nothing is sent after the push fails"));

		serve(handler, sink);

		assertEquals(2, sink.sent.size());
		assertTrue(sink.isClosed());
	}

	/**
	 * A cockpit item is sent with a spread of 10 ms for each user its push names.
	 */
	@Test
	@SuppressWarnings("static-method")
	void testCockpitItemsCarryASpreadOfTenMillisecondsForEachUser() throws Exception {
		assertEquals("[{\"spread\":10,\"type\":\"c\",\"what\":\"inbox\"}]", sentData(toUsers(1).cockpit("inbox")));
		assertEquals("[{\"spread\":30,\"thread\":\"t1\",\"type\":\"c\",\"what\":\"messages\"}]",
						sentData(toUsers(3).cockpit("messages", "t1")));
	}

	/**
	 * The spread stops growing at 10 seconds, which 1,000 users reach.
	 */
	@Test
	@SuppressWarnings("static-method")
	void testSpreadIsAtMostTenSeconds() throws Exception {
		assertThat(sentData(toUsers(999).cockpit("inbox")), containsString("\"spread\":9990,"));
		assertThat(sentData(toUsers(1000).cockpit("inbox")), containsString("\"spread\":10000,"));
		assertThat(sentData(toUsers(1001).cockpit("inbox")), containsString("\"spread\":10000,"));
	}

	/**
	 * Only cockpit items carry a spread, whatever their order in the push: every other item is sent exactly as it is,
	 * in a push with a cockpit item and in one with none.
	 */
	@Test
	@SuppressWarnings("static-method")
	void testOnlyCockpitItemsCarryASpread() throws Exception {
		String others = "{\"message\":\"hi\",\"severity\":\"info\",\"type\":\"g\"},"
							+ "{\"message\":\"there\",\"severity\":\"warn\",\"type\":\"m\"},"
							+ "{\"type\":\"r\"},"
							+ "{\"argument\":{\"type\":\"c\"},\"method\":\"f\",\"type\":\"j\"}";

		assertEquals("[" + others + "]", sentData(withOtherItems(toUsers(2))));
		assertEquals("[" + others + "]", sentData(withOtherItems(new org.skyve.util.PushMessage())), "a broadcast");
		assertEquals("[" + others + ",{\"spread\":20,\"type\":\"c\",\"what\":\"inbox\"}]",
						sentData(withOtherItems(toUsers(2)).cockpit("inbox")));
		assertEquals("[{\"spread\":20,\"type\":\"c\",\"what\":\"inbox\"}," + others + "]",
						sentData(withOtherItems(toUsers(2).cockpit("inbox"))));
	}

	/**
	 * A cockpit push that names no users (which EXT.push refuses) has no spread, as 0 would be no delay for everyone.
	 */
	@Test
	@SuppressWarnings("static-method")
	void testACockpitItemForNoNamedUsersHasNoSpread() throws Exception {
		assertEquals("[{\"type\":\"c\",\"what\":\"inbox\"}]", sentData(toUsers(0).cockpit("inbox")));
	}

	/**
	 * A push's items are shared by every receiver, so sending one leaves them as they were, and a second stream
	 * sends the same.
	 */
	@Test
	@SuppressWarnings("static-method")
	void testSendingACockpitItemLeavesThePushAsItWas() throws Exception {
		org.skyve.util.PushMessage push = toUsers(2).cockpit("messages", "t1").rerender();
		Map<String, Object> cockpitItem = push.getItems().get(0);

		String first = sentData(push);

		assertEquals(2, push.getItems().size());
		assertSame(cockpitItem, push.getItems().get(0));
		assertEquals(Map.of("type", "c", "what", "messages", "thread", "t1"), cockpitItem);
		assertEquals(first, sentData(push), "a second stream");
	}

	/**
	 * A stream opens with its reconnection delay, in an empty push with no event ID, before any push; every event
	 * that carries a delay carries that one; keep-alives carry none.
	 */
	@Test
	@SuppressWarnings("static-method")
	void testAStreamOpensWithItsReconnectionDelayAndKeepsIt() throws Exception {
		int originalKeepAlive = UtilImpl.PUSH_KEEP_ALIVE_TIME_IN_SECONDS;
		UtilImpl.PUSH_KEEP_ALIVE_TIME_IN_SECONDS = 1;
		try {
			SseClientHandler handler = new SseClientHandler();
			RecordingSink sink = new RecordingSink();
			org.skyve.util.PushMessage push = new org.skyve.util.PushMessage().growl(MessageSeverity.info, "push");
			sink.onSend(0, () -> handler.sendMessage(push));
			sink.onSend(1, () -> handler.sendMessage(push));
			// nothing is queued by the second push, so a keep-alive follows it
			sink.onSend(3, handler::close);

			serve(handler, sink);

			assertEquals(5, sink.sent.size(), "the opening event, two pushes, a keep-alive and the last event");
			OutboundSseEvent opening = sink.sent.get(0);
			assertEquals("opened", opening.getComment());
			assertEquals("[]", opening.getData());
			assertThat("no event ID", opening.getId(), is(nullValue()));
			assertReconnectDelay(opening.getReconnectDelay());
			assertEquals(opening.getReconnectDelay(), sink.sent.get(1).getReconnectDelay(), "the first push");
			assertEquals(opening.getReconnectDelay(), sink.sent.get(2).getReconnectDelay(), "the second push");
			assertEquals("keep-alive", sink.sent.get(3).getComment());
			assertFalse(sink.sent.get(3).isReconnectDelaySet(), "the keep-alive");
			assertClosingEvent(sink);
		}
		finally {
			UtilImpl.PUSH_KEEP_ALIVE_TIME_IN_SECONDS = originalKeepAlive;
		}
	}

	/**
	 * Streams pick their own delays, over the whole range from 0.5 to 1.5 times the keep-alive. Each of the 200 delays
	 * is as likely to be in any part of the range as in another of its size, so that none is in the lowest or the highest fifth
	 * is too unlikely to happen (0.8 to the power of 200 for each).
	 */
	@Test
	@SuppressWarnings("static-method")
	void testStreamsPickTheirReconnectionDelaysAtRandomOverTheRange() throws Exception {
		long keepAliveMillis = UtilImpl.PUSH_KEEP_ALIVE_TIME_IN_SECONDS * 1000L;
		List<Long> delays = new ArrayList<>();
		for (int i = 0; i < 200; i++) {
			SseClientHandler handler = new SseClientHandler();
			RecordingSink sink = new RecordingSink();
			sink.onSend(0, handler::close);
			serve(handler, sink);
			long delay = sink.sent.get(0).getReconnectDelay();
			assertReconnectDelay(delay);
			delays.add(delay);
		}

		assertTrue(delays.stream().anyMatch(delay -> delay < keepAliveMillis * 0.7), () -> "some are short: " + delays);
		assertTrue(delays.stream().anyMatch(delay -> delay > keepAliveMillis * 1.3), () -> "some are long: " + delays);
	}

	/**
	 * A signed-in client may ask whether to open its stream, whatever it accepts: it is answered at once, with no stream
	 * opened and no receiver registered.
	 */
	@Test
	void testASignedInClientIsToldItMayOpenTheStream() {
		for (String accept : List.of("text/event-stream", "*/*", "application/json")) {
			try (Response response = target("stream").request().header("Accept", accept).options()) {
				assertEquals(200, response.getStatus(), accept);
				assertFalse(response.hasEntity(), accept);
			}
			assertEquals(0, org.skyve.util.PushMessage.RECEIVERS.size(), accept);
		}
	}

	@Test
	void testStreamRejectedWhenGlobalReceiverLimitReached() {
		int originalMaxTotal = UtilImpl.PUSH_MAX_RECEIVERS_TOTAL;
		try {
			UtilImpl.PUSH_MAX_RECEIVERS_TOTAL = 1;

			org.skyve.util.PushMessage.PushMessageReceiver existing = new org.skyve.util.PushMessage.PushMessageReceiver() {
				@Override
				public String forUserId() {
					return "existing-user";
				}

				@Override
				public void sendMessage(org.skyve.util.PushMessage message) {
					// no-op
				}
			};
			org.skyve.util.PushMessage.RECEIVERS.add(existing);

			assertEquals(1, org.skyve.util.PushMessage.RECEIVERS.size());

			Response response = target("stream").request().get();
			response.close();

			assertEquals(1, org.skyve.util.PushMessage.RECEIVERS.size(), "global cap should prevent a new SSE receiver registration");
			assertTrue(org.skyve.util.PushMessage.RECEIVERS.contains(existing));
		} finally {
			org.skyve.util.PushMessage.RECEIVERS.clear();
			UtilImpl.PUSH_MAX_RECEIVERS_TOTAL = originalMaxTotal;
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testUnderGlobalReceiverLimitReturnsTrueWhenDisabled() throws Exception {
		int originalMaxTotal = UtilImpl.PUSH_MAX_RECEIVERS_TOTAL;
		try {
			UtilImpl.PUSH_MAX_RECEIVERS_TOTAL = 0;
			org.skyve.util.PushMessage.RECEIVERS.add(new org.skyve.util.PushMessage.PushMessageReceiver() {
				@Override
				public String forUserId() {
					return "existing-user";
				}

				@Override
				public void sendMessage(org.skyve.util.PushMessage message) {
					// no-op
				}
			});

			assertTrue(invokeUnderGlobalReceiverLimit());
		} finally {
			org.skyve.util.PushMessage.RECEIVERS.clear();
			UtilImpl.PUSH_MAX_RECEIVERS_TOTAL = originalMaxTotal;
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testMessageQueueDropsOldestWhenFull() throws Exception {
		int originalQueueSize = UtilImpl.PUSH_MESSAGE_QUEUE_SIZE;
		UtilImpl.PUSH_MESSAGE_QUEUE_SIZE = 2;
		try {
			SseClientHandler handler = new SseClientHandler();
			TrackingSseEventSink sink = new TrackingSseEventSink();
			setSink(handler, sink);

			org.skyve.util.PushMessage first = new org.skyve.util.PushMessage().growl(MessageSeverity.info, "first");
			org.skyve.util.PushMessage second = new org.skyve.util.PushMessage().growl(MessageSeverity.info, "second");
			org.skyve.util.PushMessage third = new org.skyve.util.PushMessage().growl(MessageSeverity.info, "third");

			handler.sendMessage(first);
			handler.sendMessage(second);
			handler.sendMessage(third);

			assertThat(new ArrayList<>(getMessageQueue(handler)), contains(second, third));
		} finally {
			UtilImpl.PUSH_MESSAGE_QUEUE_SIZE = originalQueueSize;
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testIsStaleReturnsTrueAfterTimeout() throws Exception {
		int originalTimeout = UtilImpl.PUSH_STALE_RECEIVER_TIMEOUT_IN_SECONDS;
		try {
			// Set a very short stale timeout (1 second)
			UtilImpl.PUSH_STALE_RECEIVER_TIMEOUT_IN_SECONDS = 1;

			SseClientHandler handler = new SseClientHandler();

			// Should not be stale immediately
			assertFalse(handler.isStale());

			// Wait for the timeout to elapse
			TimeUnit.MILLISECONDS.sleep(1100);

			// Should now be stale
			assertTrue(handler.isStale());
		} finally {
			UtilImpl.PUSH_STALE_RECEIVER_TIMEOUT_IN_SECONDS = originalTimeout;
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testIsStaleReturnsFalseWhenDisabled() {
		int originalTimeout = UtilImpl.PUSH_STALE_RECEIVER_TIMEOUT_IN_SECONDS;
		try {
			UtilImpl.PUSH_STALE_RECEIVER_TIMEOUT_IN_SECONDS = 0;

			SseClientHandler handler = new SseClientHandler();
			assertFalse(handler.isStale());
		} finally {
			UtilImpl.PUSH_STALE_RECEIVER_TIMEOUT_IN_SECONDS = originalTimeout;
		}
	}

	/**
	 * Verifies that opening a new SSE connection for a user that is already at
	 * the per-user handler limit evicts the oldest handler before registering
	 * the new one, so the per-user count never exceeds {@code maxReceiversPerUser}.
	 */
	@Test
	void testPerUserEvictionEvictsOldestHandler() throws Exception {
		int originalMaxPerUser = UtilImpl.PUSH_MAX_RECEIVERS_PER_USER;
		int originalKeepAlive = UtilImpl.PUSH_KEEP_ALIVE_TIME_IN_SECONDS;
		UtilImpl.PUSH_MAX_RECEIVERS_PER_USER = 1;
		UtilImpl.PUSH_KEEP_ALIVE_TIME_IN_SECONDS = 1;
		try {
			// Simulate an existing SSE handler for the test user
			SseClientHandler existingHandler = new SseClientHandler();
			setUserId(existingHandler, TEST_USER_ID);
			TrackingSseEventSink existingSink = new TrackingSseEventSink();
			setSink(existingHandler, existingSink);
			org.skyve.util.PushMessage.RECEIVERS.add(existingHandler);
			assertEquals(1, org.skyve.util.PushMessage.RECEIVERS.size());

			// Open a new SSE connection for the same user – eviction must fire
			try (SseEventSource eventSource = SseEventSource.target(target("stream")).build()) {
				eventSource.open();

				// Allow the server thread time to process the request and run evictExcessHandlers()
				TimeUnit.MILLISECONDS.sleep(500);

				assertFalse(org.skyve.util.PushMessage.RECEIVERS.contains(existingHandler), "Old handler should be evicted");
				assertFalse(existingSink.isClosed(), "the evicting request leaves the sink to the evicted stream's request thread");
				assertEquals(1, getMessageQueue(existingHandler).size(), "a wake-up waits for the evicted stream's request thread");
				assertEquals(1, org.skyve.util.PushMessage.RECEIVERS.size(), "New handler should be registered in its place");
			}

			// After the client closes, wait for the new handler to deregister
			for (int i = 5; org.skyve.util.PushMessage.RECEIVERS.size() > 0 && i > 0; i--) {
				TimeUnit.SECONDS.sleep(1);
			}
			assertEquals(0, org.skyve.util.PushMessage.RECEIVERS.size(), "Handler should deregister after client closes");
		} finally {
			org.skyve.util.PushMessage.RECEIVERS.clear();
			UtilImpl.PUSH_MAX_RECEIVERS_PER_USER = originalMaxPerUser;
			UtilImpl.PUSH_KEEP_ALIVE_TIME_IN_SECONDS = originalKeepAlive;
		}
	}

	/**
	 * An evicted stream ends at once: its response ends with the last event (the reconnection delay, no event
	 * ID), its receiver is gone, its request returns without waiting for a keep-alive, and the evicting stream
	 * is not held up. The keep-alive is a minute, so nothing here waits for one.
	 */
	@Test
	void testEvictedStreamEndsAtOnceAndFreesItsThread() throws Exception {
		int originalMaxPerUser = UtilImpl.PUSH_MAX_RECEIVERS_PER_USER;
		int originalKeepAlive = UtilImpl.PUSH_KEEP_ALIVE_TIME_IN_SECONDS;
		UtilImpl.PUSH_MAX_RECEIVERS_PER_USER = 1;
		UtilImpl.PUSH_KEEP_ALIVE_TIME_IN_SECONDS = 60;
		List<RawStream> streams = new ArrayList<>();
		try {
			RawStream oldest = open(streams);
			org.skyve.util.PushMessage.PushMessageReceiver evicted = org.skyve.util.PushMessage.RECEIVERS.iterator().next();

			RawStream newest = open(streams);

			assertTrue(within(oldest.served), "the evicted stream's request returned, so its worker thread is free");
			assertTrue(within(oldest.ended), "the evicted stream's response ends");
			assertEnded(oldest, "the evicted stream");
			assertTrue(oldest.lines().stream().noneMatch(line -> line.startsWith("id:")), "the last event has no ID");
			assertFalse(org.skyve.util.PushMessage.RECEIVERS.contains(evicted), "the evicted receiver is gone");
			assertEquals(1, org.skyve.util.PushMessage.RECEIVERS.size(), "the cap holds");
			assertFalse(newest.served.isDone(), "the newest stream is still served");
		}
		finally {
			closeAll(streams);
			UtilImpl.PUSH_MAX_RECEIVERS_PER_USER = originalMaxPerUser;
			UtilImpl.PUSH_KEEP_ALIVE_TIME_IN_SECONDS = originalKeepAlive;
		}
	}

	/**
	 * Six streams for one user with the default cap of 5 (six tabs): the oldest is evicted, and when it
	 * reconnects it is the newest and evicts the next oldest, one at a time, so five streams are always
	 * open and every open one gets a push.
	 */
	@Test
	void testSixStreamsEvictOldestFirstAndKeepTheCap() throws Exception {
		int originalMaxPerUser = UtilImpl.PUSH_MAX_RECEIVERS_PER_USER;
		int originalKeepAlive = UtilImpl.PUSH_KEEP_ALIVE_TIME_IN_SECONDS;
		UtilImpl.PUSH_MAX_RECEIVERS_PER_USER = 5;
		UtilImpl.PUSH_KEEP_ALIVE_TIME_IN_SECONDS = 60;
		List<RawStream> streams = new ArrayList<>();
		try {
			for (int i = 0; i < 6; i++) {
				open(streams);
			}
			assertEvicted(streams.get(0), "the first stream");
			assertEquals(5, org.skyve.util.PushMessage.RECEIVERS.size(), "the cap holds at six");

			// the first tab reconnects
			open(streams);
			assertEvicted(streams.get(1), "the next oldest");
			assertEquals(5, org.skyve.util.PushMessage.RECEIVERS.size(), "the cap holds after the reconnection");

			EXT.push(new org.skyve.util.PushMessage().user(TEST_USER_ID).growl(MessageSeverity.info, "to the open five"));
			for (int i = 2; i < 7; i++) {
				RawStream stream = streams.get(i);
				assertTrue(within(stream.line("\"to the open five\"")), "stream " + i + " gets the push");
				assertFalse(stream.served.isDone(), "stream " + i + " is still served");
			}
		}
		finally {
			closeAll(streams);
			UtilImpl.PUSH_MAX_RECEIVERS_PER_USER = originalMaxPerUser;
			UtilImpl.PUSH_KEEP_ALIVE_TIME_IN_SECONDS = originalKeepAlive;
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testReaperRemovesStaleReceivers() throws Exception {
		int originalTimeout = UtilImpl.PUSH_STALE_RECEIVER_TIMEOUT_IN_SECONDS;
		try {
			UtilImpl.PUSH_STALE_RECEIVER_TIMEOUT_IN_SECONDS = 1;

			SseClientHandler handler = new SseClientHandler();
			org.skyve.util.PushMessage.RECEIVERS.add(handler);

			assertEquals(1, org.skyve.util.PushMessage.RECEIVERS.size());

			// Start the reaper with a 1-second interval
			org.skyve.util.PushMessage.startReaper(1);

			// Wait for the stale timeout + reaper interval to elapse
			TimeUnit.MILLISECONDS.sleep(2500);

			// Reaper should have removed the stale handler
			assertEquals(0, org.skyve.util.PushMessage.RECEIVERS.size());
		} finally {
			org.skyve.util.PushMessage.stopReaper();
			org.skyve.util.PushMessage.RECEIVERS.clear();
			UtilImpl.PUSH_STALE_RECEIVER_TIMEOUT_IN_SECONDS = originalTimeout;
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void testPushSkipsStaleReceivers() throws Exception {
		int originalTimeout = UtilImpl.PUSH_STALE_RECEIVER_TIMEOUT_IN_SECONDS;
		try {
			UtilImpl.PUSH_STALE_RECEIVER_TIMEOUT_IN_SECONDS = 1;

			SseClientHandler handler = new SseClientHandler();
			org.skyve.util.PushMessage.RECEIVERS.add(handler);

			// Wait for handler to become stale
			TimeUnit.MILLISECONDS.sleep(1100);

			assertTrue(handler.isStale());

			// Push a broadcast — should not throw or deliver to the stale handler
			org.skyve.util.PushMessage msg = new org.skyve.util.PushMessage().growl(MessageSeverity.info, "broadcast");
			EXT.push(msg);

			// The handler's queue should be empty because push skipped it
			assertEquals(0, getMessageQueue(handler).size());
		} finally {
			org.skyve.util.PushMessage.RECEIVERS.clear();
			UtilImpl.PUSH_STALE_RECEIVER_TIMEOUT_IN_SECONDS = originalTimeout;
		}
	}

	/**
	 * Verifies that {@link SseClientHandler#sendMessage} is a no-op when the sink
	 * reference has never been set (i.e. the handler was constructed but no HTTP
	 * connection has been established yet).
	 */
	@Test
	@SuppressWarnings("static-method")
	void testSendMessageWithNullSink() throws Exception {
		SseClientHandler handler = new SseClientHandler();
		// sinkRef is null by default — never assigned

		handler.sendMessage(new org.skyve.util.PushMessage().growl(MessageSeverity.info, "test"));

		assertTrue(getMessageQueue(handler).isEmpty(), "sendMessage() should be ignored when sinkRef is null");
	}

	/**
	 * Verifies that {@link SseClientHandler#sendMessage} is a no-op when the
	 * underlying sink has already been closed (e.g. client disconnected).
	 */
	@Test
	@SuppressWarnings("static-method")
	void testSendMessageWithClosedSink() throws Exception {
		SseClientHandler handler = new SseClientHandler();
		TrackingSseEventSink sink = new TrackingSseEventSink();
		setSink(handler, sink);
		sink.close();

		handler.sendMessage(new org.skyve.util.PushMessage().growl(MessageSeverity.info, "test"));

		assertTrue(getMessageQueue(handler).isEmpty(), "sendMessage() should be ignored when sink is closed");
	}

	/**
	 * Verifies that {@link SseClientHandler#forUserId()} returns {@code null}
	 * before a real HTTP request has been processed (i.e. the userId field has
	 * not yet been populated by {@code streamEvents}).
	 */
	@Test
	@SuppressWarnings("static-method")
	void testForUserIdReturnsNullBeforeConnection() {
		SseClientHandler handler = new SseClientHandler();
		assertThat("forUserId() should return null before any connection is established",
				handler.forUserId(), is(nullValue()));
	}

	/**
	 * Smoke-tests {@link SseClientHandler#toString()} to ensure it does not
	 * throw and returns a non-null, non-empty string even on a freshly
	 * constructed handler whose fields have not yet been initialised.
	 */
	@Test
	@SuppressWarnings("static-method")
	void testToStringReturnsNonNull() {
		SseClientHandler handler = new SseClientHandler();
		String str = handler.toString();
		assertThat("toString() should return a non-null string", str, is(not(nullValue())));
		assertFalse(str.isEmpty(), "toString() should not be empty");
	}

	/**
	 * Verifies that messages placed onto the queue appear in FIFO order when
	 * the queue is not full.
	 */
	@Test
	@SuppressWarnings("static-method")
	void testMessageQueueFIFOOrdering() throws Exception {
		SseClientHandler handler = new SseClientHandler();
		TrackingSseEventSink sink = new TrackingSseEventSink();
		setSink(handler, sink);

		org.skyve.util.PushMessage first = new org.skyve.util.PushMessage().growl(MessageSeverity.info, "first");
		org.skyve.util.PushMessage second = new org.skyve.util.PushMessage().growl(MessageSeverity.info, "second");

		handler.sendMessage(first);
		handler.sendMessage(second);

		assertThat(new ArrayList<>(getMessageQueue(handler)), contains(first, second));
	}

	/**
	 * Verifies that a client reconnecting with a {@code Last-Event-ID} header
	 * causes subsequent event IDs to be greater than that value, confirming
	 * that {@code streamEvents} advances {@link SseClientHandler#eventIdSequence}
	 * past the supplied ID before sending new events.
	 */
	@Test
	void testLastEventIdReconnectAdvancesEventIdSequence() throws Exception {
		int originalKeepAlive = UtilImpl.PUSH_KEEP_ALIVE_TIME_IN_SECONDS;
		UtilImpl.PUSH_KEEP_ALIVE_TIME_IN_SECONDS = 1;
		final long RECONNECT_FROM_ID = 100L;
		Client client = ClientBuilder.newBuilder()
				.register((ClientRequestFilter) ctx ->
						ctx.getHeaders().add("Last-Event-ID", String.valueOf(RECONNECT_FROM_ID)))
				.build();
		try {
			WebTarget reconnectTarget = client.target(getBaseUri()).path("stream");
			List<InboundSseEvent> events = new ArrayList<>();

			try (SseEventSource eventSource = SseEventSource.target(reconnectTarget).build()) {
				eventSource.register(events::add);
				eventSource.open();

				EXT.push(new org.skyve.util.PushMessage().user(TEST_USER_ID).growl(MessageSeverity.info, "after-reconnect"));

				TimeUnit.SECONDS.sleep(2);
				eventSource.close();

				for (int i = 5; org.skyve.util.PushMessage.RECEIVERS.size() > 0 && i > 0; i--) {
					TimeUnit.SECONDS.sleep(1);
				}
			}

			InboundSseEvent dataEvent = events.stream()
					.filter(SseClientHandlerTest::isPush)
					.findFirst()
					.orElse(null);

			assertThat("Should receive a data event after reconnect with Last-Event-ID",
					dataEvent, is(not(nullValue())));
			long receivedId = Long.parseLong(dataEvent.getId());
			assertThat("Event ID should be greater than the supplied Last-Event-ID",
					receivedId, greaterThan(RECONNECT_FROM_ID));
		} finally {
			client.close();
			UtilImpl.PUSH_KEEP_ALIVE_TIME_IN_SECONDS = originalKeepAlive;
		}
	}

	/**
	 * Verifies that a non-numeric {@code Last-Event-ID} header is silently
	 * ignored and that the event-ID sequence therefore starts from 1 (as it
	 * would on a fresh connection with no header at all).
	 */
	@Test
	void testNonNumericLastEventIdIsIgnored() throws Exception {
		int originalKeepAlive = UtilImpl.PUSH_KEEP_ALIVE_TIME_IN_SECONDS;
		UtilImpl.PUSH_KEEP_ALIVE_TIME_IN_SECONDS = 1;
		Client client = ClientBuilder.newBuilder()
				.register((ClientRequestFilter) ctx ->
						ctx.getHeaders().add("Last-Event-ID", "not-a-number"))
				.build();
		try {
			WebTarget reconnectTarget = client.target(getBaseUri()).path("stream");
			List<InboundSseEvent> events = new ArrayList<>();

			try (SseEventSource eventSource = SseEventSource.target(reconnectTarget).build()) {
				eventSource.register(events::add);
				eventSource.open();

				EXT.push(new org.skyve.util.PushMessage().user(TEST_USER_ID).growl(MessageSeverity.info, "test"));

				TimeUnit.SECONDS.sleep(2);
				eventSource.close();

				for (int i = 5; org.skyve.util.PushMessage.RECEIVERS.size() > 0 && i > 0; i--) {
					TimeUnit.SECONDS.sleep(1);
				}
			}

			InboundSseEvent dataEvent = events.stream()
					.filter(SseClientHandlerTest::isPush)
					.findFirst()
					.orElse(null);

			assertThat("Should receive a data event even when Last-Event-ID is non-numeric",
					dataEvent, is(not(nullValue())));
			// A non-numeric Last-Event-ID is ignored: sequence starts at 0, so the
			// first incrementAndGet() produces 1.
			assertThat("Non-numeric Last-Event-ID should be ignored; event ID should start at 1",
					Long.parseLong(dataEvent.getId()), is(1L));
		} finally {
			client.close();
			UtilImpl.PUSH_KEEP_ALIVE_TIME_IN_SECONDS = originalKeepAlive;
		}
	}

	/**
	 * @param event	an event a client received
	 * @return whether it is a push, not a keep-alive (no data) or the opening event (no items)
	 */
	private static boolean isPush(InboundSseEvent event) {
		String data = event.readData();
		return (data != null) && (! data.isEmpty()) && (! "[]".equals(data));
	}

	/**
	 * Opens a stream to the endpoint and waits for its opening event, which the server sends once the
	 * stream's receiver is registered (and so once any eviction it caused is done).
	 *
	 * @param streams	the test's open streams, which the new one is added to
	 * @return the stream
	 */
	private RawStream open(List<RawStream> streams) throws IOException {
		RawStream stream = new RawStream(getBaseUri().resolve("stream").toURL());
		streams.add(stream);
		assertTrue(within(stream.line(": opened")), "stream " + (streams.size() - 1) + " opened without waiting");
		return stream;
	}

	/**
	 * Asserts that an evicted stream's request returned and its response ended with the last event.
	 *
	 * @param stream	the stream
	 * @param which	the stream, for the messages
	 */
	private static void assertEvicted(RawStream stream, String which) {
		assertTrue(within(stream.served), which + " is evicted and its request returned");
		assertTrue(within(stream.ended), which + "'s response ended");
		assertEnded(stream, which);
	}

	/**
	 * Asserts that a stream with no pushes was sent only an opening event and the last event, with the same
	 * reconnection delay, in the range for the one-minute keep-alive.
	 *
	 * @param stream	the stream, which has ended
	 * @param which	the stream, for the messages
	 */
	private static void assertEnded(RawStream stream, String which) {
		List<String> lines = stream.lines().stream().filter(line -> ! line.isEmpty()).toList();
		List<String> retries = lines.stream().filter(line -> line.startsWith("retry: ")).toList();
		assertEquals(2, retries.size(), () -> which + " was sent its delay as it opened and as it ended: " + lines);
		assertEquals(retries.get(0), retries.get(1), which + " keeps its delay");
		assertReconnectDelay(Long.parseLong(retries.get(0).substring("retry: ".length())));
		assertThat(which + " ended with the last event", lines, hasItems(": opened", ": closed", "data: []"));
	}

	/**
	 * Asserts that a reconnection delay is from 0.5 to 1.5 times the keep-alive interval.
	 *
	 * @param millis	the delay
	 */
	private static void assertReconnectDelay(long millis) {
		long keepAliveMillis = UtilImpl.PUSH_KEEP_ALIVE_TIME_IN_SECONDS * 1000L;
		assertThat(millis, allOf(greaterThanOrEqualTo(keepAliveMillis / 2), lessThanOrEqualTo(keepAliveMillis * 3 / 2)));
	}

	/**
	 * Ends every stream: closes each receiver (which wakes its request thread) and drops the connections,
	 * so that no request thread is left waiting for a keep-alive after the test.
	 */
	private static void closeAll(List<RawStream> streams) {
		for (org.skyve.util.PushMessage.PushMessageReceiver receiver : org.skyve.util.PushMessage.RECEIVERS) {
			receiver.close();
		}
		for (RawStream stream : streams) {
			stream.connection.disconnect();
		}
	}

	/**
	 * @param future	what to wait for
	 * @return whether the future completed within {@link #AWAIT_SECONDS}
	 */
	private static boolean within(CompletableFuture<Void> future) {
		try {
			future.copy().orTimeout(AWAIT_SECONDS, TimeUnit.SECONDS).join();
			return true;
		}
		catch (@SuppressWarnings("unused") CompletionException e) {
			return false;
		}
	}

	/**
	 * Runs a stream's request on the test thread, as the container's request thread would: with the test user's
	 * session, the sink, and a stand-in for the container's {@link Sse}. Returns when the request does.
	 *
	 * @param handler	the handler
	 * @param sink	the sink
	 */
	private static void serve(SseClientHandler handler, SseEventSink sink) throws Exception {
		UserImpl user = new UserImpl();
		user.setId(TEST_USER_ID);
		user.setName("test-user");
		HttpSession session = mock(HttpSession.class);
		when(session.getId()).thenReturn("served-on-the-test-thread");
		when(session.getAttribute(WebContext.USER_SESSION_ATTRIBUTE_NAME)).thenReturn(user);
		StateUtil.addSession(TEST_USER_ID, session);
		HttpServletRequest request = mock(HttpServletRequest.class);
		when(request.getSession(false)).thenReturn(session);
		Field field = SseClientHandler.class.getDeclaredField("sse");
		field.setAccessible(true);
		field.set(handler, new TestSse());

		handler.streamEvents(sink, request, null);
	}

	/**
	 * Serves a stream that is sent a push as it opens, and then closed.
	 *
	 * @param push	the push
	 * @return the data the stream sent for the push
	 */
	private static String sentData(org.skyve.util.PushMessage push) throws Exception {
		SseClientHandler handler = new SseClientHandler();
		RecordingSink sink = new RecordingSink();
		sink.onSend(0, () -> handler.sendMessage(push));
		sink.onSend(1, handler::close);

		serve(handler, sink);

		return String.valueOf(sink.sent.get(1).getData());
	}

	/**
	 * @param users	how many
	 * @return a push that names that many users
	 */
	private static org.skyve.util.PushMessage toUsers(int users) {
		org.skyve.util.PushMessage result = new org.skyve.util.PushMessage();
		for (int i = 0; i < users; i++) {
			result.user("user-" + i);
		}
		return result;
	}

	/**
	 * Adds one item of every type but the cockpit's, the last with an argument that looks like a cockpit item.
	 */
	private static org.skyve.util.PushMessage withOtherItems(org.skyve.util.PushMessage push) {
		return push.growl(MessageSeverity.info, "hi")
					.message(MessageSeverity.warn, "there")
					.rerender()
					.execute("f", Map.of("type", "c"));
	}

	/**
	 * Asserts that the last event sent is that of a stream closed by another thread, with the delay the stream opened with.
	 *
	 * @param sink	what the stream sent
	 */
	private static void assertClosingEvent(RecordingSink sink) {
		OutboundSseEvent event = sink.sent.get(sink.sent.size() - 1);
		assertEquals("closed", event.getComment());
		assertReconnectDelay(event.getReconnectDelay());
		assertEquals(sink.sent.get(0).getReconnectDelay(), event.getReconnectDelay(), "the delay the stream opened with");
		assertEquals("[]", event.getData());
		assertThat("no event ID", event.getId(), is(nullValue()));
	}

	/**
	 * @return whether the handler's queue holds the message
	 */
	private static boolean queueContains(SseClientHandler handler, org.skyve.util.PushMessage message) throws Exception {
		return getMessageQueue(handler).contains(message);
	}

	@SuppressWarnings("unchecked")
	private static BlockingDeque<org.skyve.util.PushMessage> getMessageQueue(SseClientHandler handler) throws Exception {
		Field field = SseClientHandler.class.getDeclaredField("messageQueue");
		field.setAccessible(true);
		return (BlockingDeque<org.skyve.util.PushMessage>) field.get(handler);
	}

	private static void setSink(SseClientHandler handler, SseEventSink sink) throws Exception {
		Field field = SseClientHandler.class.getDeclaredField("sinkRef");
		field.setAccessible(true);
		field.set(handler, sink);
	}

	private static void setUserId(SseClientHandler handler, String userId) throws Exception {
		Field field = SseClientHandler.class.getDeclaredField("userId");
		field.setAccessible(true);
		field.set(handler, userId);
	}

	private static boolean invokeUnderGlobalReceiverLimit() throws Exception {
		Method method = SseClientHandler.class.getDeclaredMethod("underGlobalReceiverLimit");
		method.setAccessible(true);
		return ((Boolean) method.invoke(null)).booleanValue();
	}

	/**
	 * A stream read as plain text lines on its own thread, so a test sees exactly what the server wrote,
	 * when the response ends, and does not reconnect as {@link SseEventSource} would. Its request carries
	 * a tag, so {@link SessionInjectionServletFilter} completes {@link #served} when that request returns.
	 */
	private static final class RawStream {
		private final HttpURLConnection connection;
		private final List<String> lines = new ArrayList<>();
		private final Map<String, CompletableFuture<Void>> waiting = new HashMap<>();
		private final CompletableFuture<Void> ended = new CompletableFuture<>();
		private final CompletableFuture<Void> served = new CompletableFuture<>();

		/**
		 * Connects and starts reading.
		 *
		 * @param url	the endpoint
		 */
		RawStream(URL url) throws IOException {
			String tag = UUID.randomUUID().toString();
			SessionInjectionServletFilter.SERVED.put(tag, served);
			connection = (HttpURLConnection) url.openConnection();
			connection.setRequestProperty("Accept", "text/event-stream");
			connection.setRequestProperty(SessionInjectionServletFilter.TAG_HEADER, tag);
			InputStream in = connection.getInputStream();
			Thread reader = new Thread(() -> read(in), "sse-test-reader");
			reader.setDaemon(true);
			reader.start();
		}

		/**
		 * Reads lines until the response ends (or the test drops the connection).
		 */
		private void read(InputStream in) {
			try (BufferedReader reader = new BufferedReader(new InputStreamReader(in, StandardCharsets.UTF_8))) {
				for (String line = reader.readLine(); line != null; line = reader.readLine()) {
					add(line);
				}
			}
			catch (@SuppressWarnings("unused") IOException e) {
				// dropped by the test
			}
			ended.complete(null);
		}

		/**
		 * Records a line and completes the futures waiting for it.
		 */
		private synchronized void add(String line) {
			lines.add(line);
			waiting.forEach((text, future) -> {
				if (line.contains(text)) {
					future.complete(null);
				}
			});
		}

		/**
		 * @param text	what a line must contain
		 * @return a future completed when a line containing the text has arrived
		 */
		synchronized CompletableFuture<Void> line(String text) {
			if (lines.stream().anyMatch(line -> line.contains(text))) {
				return CompletableFuture.completedFuture(null);
			}
			return waiting.computeIfAbsent(text, k -> new CompletableFuture<>());
		}

		/**
		 * @return the lines so far
		 */
		synchronized List<String> lines() {
			return new ArrayList<>(lines);
		}
	}

	/**
	 * A sink that records what is sent and can run an action during a given send (on the request thread,
	 * standing in for another thread's call at that moment). Sends complete at once unless told to fail.
	 */
	private static final class RecordingSink implements SseEventSink {
		private final List<OutboundSseEvent> sent = new ArrayList<>();
		private final Map<Integer, ThrowingRunnable> duringSend = new HashMap<>();
		private boolean closed;
		private int closeCalls;
		private boolean failClose;
		private boolean failSends;

		/**
		 * @param index	which send, from 0
		 * @param action	what to run during it
		 */
		void onSend(int index, ThrowingRunnable action) {
			duringSend.put(Integer.valueOf(index), action);
		}

		@Override
		public boolean isClosed() {
			return closed;
		}

		@Override
		public java.util.concurrent.CompletionStage<?> send(OutboundSseEvent event) {
			ThrowingRunnable action = duringSend.get(Integer.valueOf(sent.size()));
			sent.add(event);
			if (action != null) {
				try {
					action.run();
				}
				catch (Exception e) {
					throw new IllegalStateException(e);
				}
			}
			return failSends ? CompletableFuture.failedFuture(new IOException("Connection reset")) : CompletableFuture.completedFuture(null);
		}

		@Override
		public void close() throws IOException {
			closeCalls++;
			closed = true;
			if (failClose) {
				throw new IOException("Connection reset");
			}
		}
	}

	/**
	 * An action that may throw, run by {@link RecordingSink} during a send.
	 */
	@FunctionalInterface
	private interface ThrowingRunnable {
		/**
		 * Runs the action.
		 */
		void run() throws Exception;
	}

	/**
	 * Stands in for the container's {@link Sse}: Jersey's own event builder.
	 */
	private static final class TestSse implements Sse {
		@Override
		public OutboundSseEvent.Builder newEventBuilder() {
			return new OutboundEvent.Builder();
		}

		@Override
		public SseBroadcaster newBroadcaster() {
			throw new UnsupportedOperationException("not used by SseClientHandler");
		}
	}

	/**
	 * A minimal {@link SseEventSink} stub used in unit tests that do not need a
	 * real HTTP connection.
	 *
	 * <p>{@link #send} always returns an already-completed future so callers
	 * never block. {@link #close} simply flips the {@link #isClosed()} flag so
	 * that tests can assert whether the handler attempted to close the sink.
	 */
	private static final class TrackingSseEventSink implements SseEventSink {
		private volatile boolean closed;

		@Override
		public boolean isClosed() {
			return closed;
		}

		@Override
		public java.util.concurrent.CompletionStage<?> send(OutboundSseEvent event) {
			return java.util.concurrent.CompletableFuture.completedFuture(null);
		}

		@Override
		public void close() {
			closed = true;
		}
	}

	/**
	 * Servlet filter that plants a synthetic {@link UserImpl} into the HTTP
	 * session before each request reaches the JAX-RS endpoint.
	 *
	 * <p>This simulates the Skyve security filter that normally populates
	 * {@link WebContext#USER_SESSION_ATTRIBUTE_NAME} after a successful login,
	 * allowing integration tests to exercise the authenticated code paths
	 * without a real login flow.
	 */
	public static class SessionInjectionServletFilter implements Filter {
		/**
		 * The request header a {@link RawStream} tags its request with.
		 */
		static final String TAG_HEADER = "X-Test-Stream";

		/**
		 * Futures by tag, completed when the tagged request returns through this filter: the resource
		 * method has returned, and the worker thread is free.
		 */
		static final Map<String, CompletableFuture<Void>> SERVED = new ConcurrentHashMap<>();

		@Override
		public void doFilter(ServletRequest request, ServletResponse response, FilterChain chain)
				throws IOException, ServletException {

			UserImpl u = new UserImpl();
			u.setId(TEST_USER_ID);
			u.setName("test-user");

			HttpServletRequest hsr = (HttpServletRequest) request;
			HttpSession session = hsr.getSession();
			session.setAttribute(WebContext.USER_SESSION_ATTRIBUTE_NAME, u);
			StateUtil.addSession(TEST_USER_ID, session);

			String tag = hsr.getHeader(TAG_HEADER);
			try {
				chain.doFilter(request, response);
			}
			finally {
				CompletableFuture<Void> served = (tag == null) ? null : SERVED.remove(tag);
				if (served != null) {
					served.complete(null);
				}
			}
		}

	}

}
