package org.skyve.impl.web.service.sse;

import java.io.IOException;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;
import java.util.concurrent.BlockingDeque;
import java.util.concurrent.ExecutionException;
import java.util.concurrent.LinkedBlockingDeque;
import java.util.concurrent.ThreadLocalRandom;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.TimeoutException;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicLong;

import org.skyve.impl.cache.StateUtil;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.web.WebUtil;
import org.skyve.metadata.user.User;
import org.skyve.util.JSON;
import org.skyve.util.PushMessage;
import org.skyve.util.PushMessage.PushMessageReceiver;
import org.slf4j.Logger;
import org.skyve.util.logging.SkyveLoggerFactory;

import com.google.common.base.MoreObjects;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.enterprise.context.RequestScoped;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpSession;
import jakarta.ws.rs.GET;
import jakarta.ws.rs.HeaderParam;
import jakarta.ws.rs.OPTIONS;
import jakarta.ws.rs.Path;
import jakarta.ws.rs.Produces;
import jakarta.ws.rs.core.Context;
import jakarta.ws.rs.core.MediaType;
import jakarta.ws.rs.core.Response;
import jakarta.ws.rs.sse.OutboundSseEvent;
import jakarta.ws.rs.sse.Sse;
import jakarta.ws.rs.sse.SseEventSink;

/**
 * JAX-RS SSE endpoint that streams push messages to a single connected browser client.
 *
 * <p>Each HTTP request to {@code GET /stream} creates one instance of this class (CDI
 * {@code @RequestScoped}). The instance registers itself in {@link PushMessage#RECEIVERS}
 * and then blocks in {@link #sendMessageLoop} until one of the following occurs:
 * <ul>
 *   <li>The client closes the connection ({@code SseEventSink.isClosed()}).</li>
 *   <li>A send operation times out or fails.</li>
 *   <li>The container interrupts the request thread during shutdown.</li>
 *   <li>{@link #close()} is called from another thread: by a newer stream for the same user
 *       that evicts this one, or by the stale-receiver reaper because no successful send
 *       has occurred within {@link UtilImpl#PUSH_STALE_RECEIVER_TIMEOUT_IN_SECONDS}.</li>
 *   <li>The HTTP session it was opened in ends (see <a href="#session">the stream's session</a>).</li>
 * </ul>
 *
 * <p><a id="closing"><strong>Closing from another thread:</strong></a> {@link #close()} never
 * closes the sink; only the request thread does, as {@link #streamEvents} returns. Closing it on
 * another thread would not end the response, which the container ends only when the request
 * thread returns, and the closing thread would wait for the sink's flush until then (up to a
 * keep-alive interval, measured on WildFly). So {@link #close()} wakes the request thread instead:
 * it sends a last event carrying the reconnection delay ({@link #createClosing()}) and returns.
 * A thread waiting for a message does this at once; a thread in a write does it when that write
 * ends, within {@link UtilImpl#PUSH_SEND_TIMEOUT_IN_SECONDS}, and the last event's own write is
 * bounded by the same limit (the reaper's case, where writes have stopped succeeding).
 *
 * <p><a id="session"><strong>The stream's session:</strong></a> a stream ends with the HTTP session it was opened in;
 * the user's streams in other sessions go on. Only the session's id is held.
 * <ul>
 *   <li>Signed out, expired or invalidated for any reason: {@link org.skyve.impl.web.SkyveSessionListener} calls
 *       {@link #sessionEnded(String)}, which closes the session's streams at once.</li>
 *   <li>No longer registered for the user ({@link StateUtil#getSessions(String)}), as when the user is signed out everywhere
 *       or changes their password in another session: the request thread sees it before it sends anything, so within
 *       a keep-alive interval.</li>
 *   <li>Given another id, as at sign in: {@link #sessionIdChanged(String, String)} gives its streams the new id. They
 *       go on if the new id is registered for the same user by the time they next look.</li>
 * </ul>
 * Nothing pushed after the session has ended is sent, nor anything still queued then. A push that is being written as
 * the session ends is not cut short: it was pushed before the end, and it is the last one.
 *
 * <p>A stream never establishes the session's user from the request's principal, as a page's request does: the
 * reconnections of an idle page would keep its user signed in for ever. So after a session expires, a page whose user
 * is still signed in by Remember me or container SSO gets no pushes until the user comes back to it after another
 * request of theirs has signed them in, or it is reloaded.
 *
 * <p><strong>Backpressure:</strong> inbound messages are placed onto a bounded
 * {@link LinkedBlockingDeque} (capacity {@link UtilImpl#PUSH_MESSAGE_QUEUE_SIZE}).
 * When the queue is full the oldest queued message is evicted to make room.
 *
 * <p><strong>Connection limits:</strong>
 * <ul>
 *   <li>Per-user: if {@link UtilImpl#PUSH_MAX_RECEIVERS_PER_USER} &gt; 0, the oldest
 *       handlers for that user are evicted before this one is registered. An evicted stream
 *       ends, so its {@code EventSource} reconnects after the reconnection delay and becomes
 *       the newest stream, evicting the next oldest in turn: with one more tab than the cap,
 *       the tabs take turns, one reconnecting at a time, its own reconnection delay after it
 *       was evicted. They do so only while the user is active: a page whose user is idle does not
 *       reopen its stream ({@code SKYVE.connectPush} in {@code common/util.js}), as each reconnection
 *       restarts the session's timeout.</li>
 *   <li>Global: if {@link UtilImpl#PUSH_MAX_RECEIVERS_TOTAL} &gt; 0, the request is
 *       rejected when the limit is already reached.</li>
 * </ul>
 *
 * <p><strong>Reconnection:</strong> each stream picks its reconnection delay once, at random, and keeps it
 * ({@link #reconnectDelayMillis}), so that the streams that end together (a restart, or a proxy that
 * drops them all) do not all reconnect together.
 *
 * <p><a id="allowed"><strong>Asking for the stream:</strong></a> a browser ends a stream for good when its request is
 * answered with an error, as by a proxy while the server is down, and cannot say what the answer was. The client
 * ({@code SKYVE.connectPush} in {@code common/util.js}) then asks with {@code OPTIONS /stream}
 * ({@link #streamAllowed}) whether to open the stream again.
 *
 * <p><strong>Thread safety:</strong> {@link #sendMessage(PushMessage)} may be called
 * from any thread. {@link #close()} is idempotent and safe to call concurrently.
 */
@Path("/")
@RequestScoped
public class SseClientHandler implements PushMessageReceiver {
	private static final Logger LOGGER = SkyveLoggerFactory.getLogger(SseClientHandler.class);

	/**
	 * Put on {@link #messageQueue} by {@link #cleanupAndClose()} to wake the request thread
	 * waiting in {@link #sendMessageLoop}. Only a wake-up: never sent.
	 */
	private static final PushMessage WAKE = new PushMessage();

	/**
	 * The data of the events that open a stream and end one closed by another thread: a push with no items.
	 */
	private static final String NO_ITEMS = "[]";

	/**
	 * The type of a cockpit item (see {@link PushMessage#cockpit(String)}), as its "type" key holds it.
	 */
	private static final String COCKPIT_ITEM_TYPE = "c";

	/**
	 * The milliseconds that each user a push names adds to the window its clients spread their counts fetches over.
	 */
	private static final int SPREAD_MILLIS_PER_USER = 10;

	/**
	 * The most users counted in {@link #spreadMillis}, so that the window is at most 10 seconds.
	 */
	private static final int SPREAD_MAX_USERS = 1000;

	private final BlockingDeque<PushMessage> messageQueue = new LinkedBlockingDeque<>(UtilImpl.PUSH_MESSAGE_QUEUE_SIZE);

	/**
	 * Monotonically increasing event ID for this handler, used to support
	 * client reconnection via the SSE {@code Last-Event-ID} header.
	 */
	private final AtomicLong eventIdSequence = new AtomicLong(0);

	/**
	 * The stream's reconnection delay, sent with every event that has data: from 0.5 to 1.5 times the keep-alive
	 * interval ({@link UtilImpl#PUSH_KEEP_ALIVE_TIME_IN_SECONDS}), picked at random and kept for the stream's life.
	 */
	private final long reconnectDelayMillis = randomReconnectDelayMillis();

	/**
	 * Epoch millis of the last successful send (message or keep-alive).
	 * Used by the stale-receiver reaper to detect zombie handlers.
	 * 
	 * Volatile because it is written by the streaming thread and read by the reaper thread.
	 */
	private volatile long lastSuccessfulSendMillis = System.currentTimeMillis();

	/**
	 * Epoch millis when this handler was created. Used for per-user eviction
	 * (oldest handler is evicted first).
	 */
	private final long createdAtMillis = System.currentTimeMillis();

	/**
	 * The stream's sink, for {@link #sendMessage} to check before queueing. Only the request thread
	 * closes the sink (see <a href="#closing">closing from another thread</a>).
	 * Volatile because it is assigned by the request thread in streamEvents(), read by pushing
	 * threads in sendMessage() and nulled by cleanupAndClose() on any thread.
	 */
	 // This reference is effectively immutable after streamEvents() assigns it, and the small window before assignment 
	// is benign because the handler is not registered in RECEIVERS until after assignment
	@SuppressWarnings({"java:S3077", "resource"})
	private volatile SseEventSink sinkRef;
	private final AtomicBoolean closed = new AtomicBoolean(false);
	private String userId;
	private String userName;

	/**
	 * The id of the HTTP session that the stream was opened in, or {@code null} until the stream has joined it
	 * ({@link #joinSession}). Volatile because it is written by the request thread and by the thread that changes
	 * the session's id, and read by those and by the thread that ends the session.
	 */
	private volatile String sessionId;

	@Context
	private Sse sse;

	/**
	 * JAX-RS resource method that opens and maintains the SSE stream for one client.
	 *
	 * <p>The method blocks for the lifetime of the connection. It performs the following
	 * steps in order:
	 * <ol>
	 *   <li>Resolves the authenticated {@link User} from the HTTP session; rejects
	 *       unauthenticated requests immediately.</li>
	 *   <li>Honours the {@code Last-Event-ID} request header so that clients which
	 *       reconnect after a network interruption resume from the correct sequence
	 *       position.</li>
	 *   <li>Calls {@link #evictExcessHandlers()} to enforce the per-user connection
	 *       cap before registering.</li>
	 *   <li>Checks the global connection cap and rejects the request if it is
	 *       already reached.</li>
	 *   <li>Registers this handler in {@link PushMessage#RECEIVERS}, joins the HTTP session
	 *       ({@link #joinSession}) and enters {@link #sendMessageLoop}.</li>
	 *   <li>Calls {@link #cleanupAndClose()} in a {@code finally} block regardless
	 *       of how the loop exits.</li>
	 * </ol>
	 *
	 * @param eventSink   the JAX-RS sink used to write events to the client
	 * @param request     the current HTTP servlet request (used to read the session)
	 * @param lastEventId value of the {@code Last-Event-ID} header supplied by a
	 *                    reconnecting client, or {@code null} on a fresh connection
	 * @throws InterruptedException if the container interrupts the request thread
	 *                              during server shutdown
	 */
	@GET
	@Path("/stream")
	@Produces(MediaType.SERVER_SENT_EVENTS)
	public void streamEvents(@Context @Nonnull SseEventSink eventSink,
								@Context @Nonnull HttpServletRequest request,
								@HeaderParam("Last-Event-ID") @Nullable String lastEventId)
			throws InterruptedException {

		try (SseEventSink sink = eventSink) {
			sinkRef = sink;

			User user = WebUtil.getValidatedSessionUser(request);
			if (user == null) {
				LOGGER.warn("No user provided");
				return;
			}

			userId = user.getId();
			userName = user.getName();

			// If the client reconnected with a Last-Event-ID, advance our sequence past it
			// so subsequent event IDs are always increasing.
			if (lastEventId != null && !lastEventId.isEmpty()) {
				try {
					long lastId = Long.parseLong(lastEventId);
					eventIdSequence.set(lastId);
					LOGGER.debug("Client '{}' reconnected with Last-Event-ID={}", userName, Long.valueOf(lastId));
				} catch (@SuppressWarnings("unused") NumberFormatException e) {
					LOGGER.debug("Ignoring non-numeric Last-Event-ID '{}' from '{}'", lastEventId, userName);
				}
			}

			LOGGER.debug("Starting stream to '{}'", userName);

			// Evict excess handlers for this user before registering
			evictExcessHandlers();

			if (!underGlobalReceiverLimit()) {
				LOGGER.warn("Rejecting SSE stream for '{}' because global push receiver limit ({}) has been reached",
						userName,
						Integer.valueOf(UtilImpl.PUSH_MAX_RECEIVERS_TOTAL));
				return;
			}

			// Register this handler
			PushMessage.RECEIVERS.add(this);

			// Loop and send, unless the session ended before this handler was registered
			if (joinSession(request)) {
				sendMessageLoop(sink);
			}
		} catch (IOException e) {
			logSendFailure(e);
		} finally {
			cleanupAndClose();
			LOGGER.debug("Closing stream to {}", userName);
		}

	}

	/**
	 * Tells a client whose stream has ended for good whether it may open it again
	 * (see <a href="#allowed">asking for the stream</a>).
	 *
	 * <p>The client relies on the following.
	 * <ul>
	 *   <li>200 means that the request's user may open the stream, though {@link #streamEvents} may still refuse it
	 *       (the global connection cap). 403 means that there is no such user, so that the client stops asking.</li>
	 *   <li>This method opens no stream, registers no receiver and creates no session (what is in front of it may, as
	 *       Remember me does for any request). An existing session is touched, as by any request, and one that is no
	 *       longer valid for its user is invalidated ({@link WebUtil#getValidatedSessionUser}).</li>
	 *   <li>The answer does not depend on the {@code Accept} header.</li>
	 *   <li>The security configuration lets {@code OPTIONS} on {@code /sse/**} through for a signed-in user, and answers
	 *       anyone else with a redirect, 401 or 403. An application whose configuration refuses it has no reopening.</li>
	 *   <li>Skyve itself never answers it with 404, 502, 503 or 504, which the client takes for a server that is down.</li>
	 * </ul>
	 *
	 * @param request the current HTTP servlet request (used to read the session)
	 * @return an empty response: 200 when the request has a validated session user, otherwise 403
	 */
	@OPTIONS
	@Path("/stream")
	@SuppressWarnings({"static-method", "resource"}) // JAX-RS calls an instance method, and closes its response
	public @Nonnull Response streamAllowed(@Context @Nonnull HttpServletRequest request) {
		Response.Status status = (WebUtil.getValidatedSessionUser(request) == null) ? Response.Status.FORBIDDEN : Response.Status.OK;
		return Response.status(status).build();
	}

	/**
	 * Enforces the per-user SSE connection cap ({@link UtilImpl#PUSH_MAX_RECEIVERS_PER_USER}).
	 *
	 * <p>If the cap is not configured (value &le; 0) this method is a no-op. Otherwise
	 * it collects all currently registered handlers whose {@link #forUserId()} equals
	 * this handler's user ID, sorts them oldest-first by {@link #createdAtMillis}, and
	 * closes the excess ones so that after this handler is registered the per-user
	 * count does not exceed the configured maximum. Closing returns at once: each
	 * evicted stream's own request thread ends its response (see
	 * <a href="#closing">closing from another thread</a>).
	 *
	 * <p>Called from {@link #streamEvents} before the handler is added to
	 * {@link PushMessage#RECEIVERS}.
	 */
	private void evictExcessHandlers() {
		int maxPerUser = UtilImpl.PUSH_MAX_RECEIVERS_PER_USER;
		if (maxPerUser <= 0) {
			return;
		}

		// Collect all existing handlers for this user
		List<SseClientHandler> userHandlers = new ArrayList<>();
		for (PushMessageReceiver receiver : PushMessage.RECEIVERS) {
			if (receiver instanceof SseClientHandler handler && userId.equals(handler.forUserId())) {
				userHandlers.add(handler);
			}
		}

		// maxPerUser - 1 because we are about to add ourselves
		int excess = userHandlers.size() - (maxPerUser - 1);
		if (excess <= 0) {
			return;
		}

		// Sort by creation time ascending (oldest first)
		userHandlers.sort((a, b) -> Long.compare(a.createdAtMillis, b.createdAtMillis));

		for (int i = 0; i < excess && i < userHandlers.size(); i++) {
			SseClientHandler victim = userHandlers.get(i);
			PushMessage.RECEIVERS.remove(victim);
			try {
				victim.close();
			} catch (@SuppressWarnings("unused") Exception e) {
				// Best effort
			}
			LOGGER.info("Evicted oldest SSE handler for user '{}' (limit {} per user)", userName,
					Integer.valueOf(maxPerUser));
		}
	}

	/**
	 * Joins the request's HTTP session, so that the stream ends with it. Called once this handler is registered.
	 *
	 * <p>The id is made visible to {@link #sessionEnded} and {@link #sessionIdChanged} before the session is validated
	 * again, so that a session that ends at any time is seen by one or the other.
	 *
	 * @param request the stream's request
	 * @return {@code true} if the session is still that of the user the stream is for; {@code false} if it has ended
	 */
	private boolean joinSession(@Nonnull HttpServletRequest request) {
		try {
			HttpSession session = request.getSession(false);
			if (session == null) {
				return false;
			}

			// Read the id again once it is visible, as sessionIdChanged can't have seen it before
			String id;
			do {
				id = session.getId();
				sessionId = id;
			} while (! id.equals(session.getId()));

			User user = WebUtil.getValidatedSessionUser(request);
			return (user != null) && userId.equals(user.getId());
		}
		catch (@SuppressWarnings("unused") IllegalStateException e) {
			// The session was invalidated during the check
			return false;
		}
	}

	/**
	 * Ends the streams that were opened in an HTTP session, which is ending.
	 *
	 * <p>Precondition: the session is no longer registered for its user ({@link StateUtil#removeSession}), so that a
	 * stream that is opening now finds it so when it joins the session.
	 *
	 * <p>Threading: may be called on any thread. It returns at once, as {@link #close()} does.
	 *
	 * <p>Complexity: O(r) time where r is the number of receivers.
	 *
	 * @param sessionId the session's id
	 */
	public static void sessionEnded(@Nonnull String sessionId) {
		for (PushMessageReceiver receiver : PushMessage.RECEIVERS) {
			if (receiver instanceof SseClientHandler handler && sessionId.equals(handler.sessionId)) {
				handler.close();
			}
		}
	}

	/**
	 * Gives the streams that were opened in an HTTP session the session's new id.
	 *
	 * <p>Threading: may be called on any thread. It returns at once.
	 *
	 * <p>Complexity: O(r) time where r is the number of receivers.
	 *
	 * @param oldSessionId the session's id before the change
	 * @param newSessionId the session's id now
	 */
	public static void sessionIdChanged(@Nonnull String oldSessionId, @Nonnull String newSessionId) {
		for (PushMessageReceiver receiver : PushMessage.RECEIVERS) {
			if (receiver instanceof SseClientHandler handler && oldSessionId.equals(handler.sessionId)) {
				handler.sessionId = newSessionId;
			}
		}
	}

	/**
	 * Returns {@code true} if another receiver may be registered without exceeding the
	 * global connection cap ({@link UtilImpl#PUSH_MAX_RECEIVERS_TOTAL}).
	 *
	 * <p>When the cap is not configured (value &le; 0), connections are unlimited and
	 * this method always returns {@code true}.
	 *
	 * @return {@code true} if the current receiver count is below the configured maximum
	 */
	private static boolean underGlobalReceiverLimit() {
		int maxTotal = UtilImpl.PUSH_MAX_RECEIVERS_TOTAL;
		if (maxTotal <= 0) {
			return true;
		}
		return PushMessage.RECEIVERS.size() < maxTotal;
	}

	/**
	 * Blocks and streams events until the connection is terminated.
	 *
	 * <p>On entry the opening event ({@link #createOpening()}) is sent immediately, which gives the
	 * client its reconnection delay and flushes the HTTP response headers. The loop then waits up to
	 * {@link UtilImpl#PUSH_KEEP_ALIVE_TIME_IN_SECONDS} seconds for a message to appear
	 * on {@link #messageQueue}. If the wait times out a keep-alive comment is sent
	 * instead so the connection is not silently dropped by intermediate proxies.
	 *
	 * <p>The loop exits when any of the following is true:
	 * <ul>
	 *   <li>{@code sink.isClosed()} — the client has disconnected.</li>
	 *   <li>{@link #closed} — {@link #close()} was called on another thread (an eviction, the
	 *       reaper or the end of the session), seen at the loop's check or by taking {@link #WAKE}
	 *       from the queue, or the loop's check found the session no longer registered ({@link #ended()}).
	 *       The last event ({@link #createClosing()}) is then sent, however the loop saw it:
	 *       while registering, during a send, or with the wake-up lost to a full queue.</li>
	 *   <li>A send attempt fails, times out, or is interrupted. The sink is then closed
	 *       ({@link #sendEvent}), so no last event is sent.</li>
	 * </ul>
	 *
	 * @param sink the event sink to write to
	 * @throws InterruptedException if the container interrupts this thread
	 */
	@SuppressWarnings("resource") // The sink is closed by try-with-resources in streamEvents once this method returns
	private void sendMessageLoop(@Nonnull SseEventSink sink) throws InterruptedException {
		// Immediately send the reconnection delay, which flushes the headers to the client
		if (!sendEvent(sink, createOpening())) {
			return;
		}

		// Each time round, wait for a new PushMessage to be sent, then check before sending it
		for (PushMessage msg = WAKE;
				!sink.isClosed() && !ended();
				msg = messageQueue.poll(UtilImpl.PUSH_KEEP_ALIVE_TIME_IN_SECONDS, TimeUnit.SECONDS)) {
			if (msg == null) {
				// Send a keep alive message to the client instead
				if (!sendEvent(sink, createKeepAlive())) {
					return;
				}
			}
			// WAKE only ends the wait: the loop's check sees closed
			else if (msg != WAKE) {
				LOGGER.trace("Sending message '{}' to {}", msg, userName);

				if (!sendEvent(sink, createEvent(msg))) {
					return;
				}
			}
		}

		// Until streamEvents' finally runs, only close() on another thread and ended() set closed.
		if (closed.get() && !sink.isClosed()) {
			LOGGER.debug("Ending the stream to {}: closed by another thread, or its session has ended", userName);
			sendEvent(sink, createClosing());
		}
	}

	/**
	 * Determines whether the stream has been closed, and closes it when its HTTP session is no longer registered for
	 * its user, or that can't be found out (the caches are shut down before the last streams end).
	 *
	 * <p>Side effects: the look-up counts as a use of the user's entry in the session cache, for that cache's idle
	 * expiry. It does not touch the HTTP session. Logs a warning when it fails.
	 *
	 * @return {@code true} if nothing more may be sent but the last event
	 */
	private boolean ended() {
		if (! closed.get()) {
			boolean registered = false;
			try {
				registered = StateUtil.getSessions(userId).contains(sessionId);
			}
			catch (RuntimeException e) {
				// Once for each stream, as it ends; the stack is at debug, as this is expected at shutdown
				LOGGER.warn("Could not check the session of the stream to {}, so ending it: {}", userName, e.getMessage());
				LOGGER.debug("The session of the stream to {} could not be checked", userName, e);
			}
			if (! registered) {
				cleanupAndClose();
			}
		}
		return closed.get();
	}

	/**
	 * Sends a single SSE event and blocks until the write completes or a timeout occurs.
	 *
	 * <p>On success, {@link #lastSuccessfulSendMillis} is updated so that the stale-receiver
	 * reaper does not erroneously evict an active connection.
	 *
	 * <p>On any failure (timeout, interruption, or execution exception) the sink is closed
	 * via {@link #closeSink} and {@code false} is returned so the caller can exit the
	 * send loop cleanly.
	 *
	 * @param sink  the event sink to write to
	 * @param event the event to send
	 * @return {@code true} if the send completed successfully; {@code false} otherwise
	 */
	private boolean sendEvent(@Nonnull SseEventSink sink, @Nonnull OutboundSseEvent event) {
		try {
			sink.send(event).toCompletableFuture().get(UtilImpl.PUSH_SEND_TIMEOUT_IN_SECONDS, TimeUnit.SECONDS);
			lastSuccessfulSendMillis = System.currentTimeMillis();
			return true;
		}
		catch (@SuppressWarnings("unused") TimeoutException e) {
			LOGGER.debug("Send to {} timed out after {}s – treating client as stale", userName,
							Integer.valueOf(UtilImpl.PUSH_SEND_TIMEOUT_IN_SECONDS));
			closeSink(sink);
			return false;
		}
		catch (@SuppressWarnings("unused") InterruptedException e) {
			LOGGER.debug("Send to {} was interrupted – closing stream", userName);
			Thread.currentThread().interrupt();
			closeSink(sink);
			return false;
		}
		catch (ExecutionException | RuntimeException e) {
			logSendFailure(e);
			closeSink(sink);
			return false;
		}
	}

	/**
	 * Builds a keep-alive SSE comment event.
	 *
	 * <p>SSE comment lines ({@code :keep-alive}) are not delivered to JavaScript
	 * {@code EventSource} listeners but do keep the TCP connection open through
	 * idle-connection timeouts enforced by load balancers and proxies.
	 *
	 * @return a comment-only {@link OutboundSseEvent}
	 */
	private @Nonnull OutboundSseEvent createKeepAlive() {
		return sse.newEventBuilder().comment("keep-alive").build();
	}

	/**
	 * Builds the first event of a stream, which gives the client the stream's reconnection delay before any push does.
	 *
	 * @return an {@link OutboundSseEvent} with a comment, the reconnection delay and an empty push
	 */
	private @Nonnull OutboundSseEvent createOpening() {
		return createReconnectDelay("opened");
	}

	/**
	 * Builds the last event of a stream closed by another thread (an eviction or the reaper), or whose session has ended.
	 *
	 * @return an {@link OutboundSseEvent} with a comment, the reconnection delay and an empty push
	 */
	private @Nonnull OutboundSseEvent createClosing() {
		return createReconnectDelay("closed");
	}

	/**
	 * Builds an event that carries the stream's reconnection delay and nothing else to act on, so the client waits that
	 * long before it reconnects even if it has had no push (a browser's default is a few seconds).
	 *
	 * <p>Its data is an empty push, which every push handler loops over to no effect: the JAX-RS writers write a
	 * reconnection delay only on an event with data, and an empty data line would reach the handlers as an empty
	 * string, which is not JSON. It has no event ID, so the client's {@code Last-Event-ID} stays that of the last
	 * real push.
	 *
	 * @param comment the event's comment, for whoever reads the stream
	 * @return an {@link OutboundSseEvent} with the comment, the reconnection delay and an empty push
	 */
	private @Nonnull OutboundSseEvent createReconnectDelay(@Nonnull String comment) {
		return sse.newEventBuilder()
				.comment(comment)
				.reconnectDelay(reconnectDelayMillis)
				.data(NO_ITEMS)
				.mediaType(MediaType.APPLICATION_JSON_TYPE)
				.build();
	}

	/**
	 * Picks a stream's reconnection delay.
	 *
	 * @return a random number of milliseconds, from 0.5 to 1.5 times the keep-alive interval
	 */
	private static long randomReconnectDelayMillis() {
		long keepAliveMillis = UtilImpl.PUSH_KEEP_ALIVE_TIME_IN_SECONDS * 1000L;
		return ThreadLocalRandom.current().nextLong(keepAliveMillis / 2, (keepAliveMillis * 3 / 2) + 1);
	}

	/**
	 * Builds a data {@link OutboundSseEvent} from a {@link PushMessage}.
	 *
	 * <p>The message's items are serialised to a JSON array and sent as the event data,
	 * a cockpit item with its {@code spread} (see {@link #itemsToSend}).
	 * Each event is assigned a monotonically increasing ID from {@link #eventIdSequence}
	 * so that reconnecting clients can supply it in the {@code Last-Event-ID} header and
	 * resume from the correct position in the stream.
	 *
	 * @param msg the push message to serialise
	 * @return an {@link OutboundSseEvent} carrying the serialised JSON payload
	 */
	private @Nonnull OutboundSseEvent createEvent(@Nonnull PushMessage msg) {
		String msgString = JSON.marshall(itemsToSend(msg));
		long eventId = eventIdSequence.incrementAndGet();

		return sse.newEventBuilder()
				.id(String.valueOf(eventId))
				.reconnectDelay(reconnectDelayMillis)
				.data(msgString)
				.mediaType(MediaType.APPLICATION_JSON_TYPE)
				.build();
	}

	/**
	 * Returns a push's items as they are sent: each cockpit item with {@code spread}, the whole milliseconds the client
	 * may take, at random, before it fetches its counts, so that a push to many users is not answered by all of them
	 * at once. The spread says roughly how many users the push names; with none named there is no spread, and the
	 * client uses its own.
	 *
	 * <p>Threading: the message and its items are shared by every receiver, and may be written to several streams at
	 * once, so they are not changed: a cockpit item is copied. Other items are returned as they are.
	 *
	 * @param msg the push message
	 * @return the message's own list when it names no users or has no cockpit item, otherwise a new list
	 */
	private static @Nonnull List<Map<String, Object>> itemsToSend(@Nonnull PushMessage msg) {
		int users = msg.getUserIds().size();
		if ((users == 0) || (! msg.hasCockpitItem())) {
			return msg.getItems();
		}

		Integer spread = Integer.valueOf(spreadMillis(users));
		List<Map<String, Object>> result = new ArrayList<>(msg.getItems().size());
		for (Map<String, Object> item : msg.getItems()) {
			if (COCKPIT_ITEM_TYPE.equals(item.get("type"))) {
				Map<String, Object> spreadItem = new TreeMap<>(item);
				spreadItem.put("spread", spread);
				result.add(spreadItem);
			}
			else {
				result.add(item);
			}
		}
		return result;
	}

	/**
	 * Returns the window, in milliseconds, that the clients of a push spread their counts fetches over.
	 *
	 * @param users the number of users the push names
	 * @return {@value #SPREAD_MILLIS_PER_USER} for each user, for at most {@value #SPREAD_MAX_USERS} users
	 */
	private static int spreadMillis(int users) {
		return Math.min(users, SPREAD_MAX_USERS) * SPREAD_MILLIS_PER_USER;
	}

	/**
	 * Logs an exceptional completion of a {@link SseEventSink#send} call at DEBUG level.
	 *
	 * <p>The cause of an {@link java.util.concurrent.ExecutionException} is unwrapped
	 * before logging so the message reflects the root failure rather than the wrapper.
	 *
	 * @param throwable the exception thrown or produced by the send future
	 */
	private void logSendFailure(@Nonnull Throwable throwable) {
		Throwable cause = throwable.getCause();
		Throwable failure = (cause == null) ? throwable : cause;

		LOGGER.atDebug()
				.setMessage("Sending to {} failed: {}")
				.addArgument(userName)
				.addArgument(failure.getMessage())
				.log();
	}

	/**
	 * Attempts to close the given {@link SseEventSink}, swallowing any
	 * {@link IOException} or {@link RuntimeException} thrown if the sink is already closed
	 * or the underlying connection has been reset.
	 *
	 * @param sink the sink to close
	 */
	private void closeSink(@Nonnull SseEventSink sink) {
		try {
			sink.close();
		}
		catch (IOException | RuntimeException e) {
			LOGGER.atTrace()
					.setMessage("Closing stream to {} failed: {}")
					.addArgument(userName)
					.addArgument(e.getMessage())
					.log();
		}
	}

	/**
	 * Releases all resources held by this handler and deregisters it from
	 * {@link PushMessage#RECEIVERS}.
	 *
	 * <p>This method is idempotent: the first caller wins via {@link AtomicBoolean}
	 * and subsequent invocations return immediately without performing any work.
	 * It is therefore safe to call from multiple threads — for example, from the
	 * streaming thread in {@link #streamEvents} and concurrently from the reaper
	 * thread via {@link #close()}.
	 *
	 * <p>Actions performed on the first call:
	 * <ol>
	 *   <li>Removes this handler from {@link PushMessage#RECEIVERS}.</li>
	 *   <li>Nulls {@link #sinkRef} to release the reference.</li>
	 *   <li>Clears {@link #messageQueue} to release queued message objects.</li>
	 *   <li>Puts {@link #WAKE} on the queue so that a request thread waiting in
	 *       {@link #sendMessageLoop} ends the stream at once rather than at the next keep-alive.
	 *       The sink is left to the request thread (see
	 *       <a href="#closing">closing from another thread</a>).</li>
	 * </ol>
	 */
	private void cleanupAndClose() {
		if (!closed.compareAndSet(false, true)) {
			return;
		}

		PushMessage.RECEIVERS.remove(this);
		sinkRef = null;
		messageQueue.clear();
		// If a racing sendMessage() refilled the queue, the wake-up may not fit: the queued messages wake the
		// thread instead, and the loop then sees closed.
		messageQueue.offerLast(WAKE);
	}

	@Override
	public @Nonnull String forUserId() {
		return userId;
	}

	@Override
	public void sendMessage(@Nonnull PushMessage message) {
		if (closed.get()) {
			return;
		}

		SseEventSink sink = sinkRef;
		if ((sink == null) || sink.isClosed()) {
			return;
		}

		// No external synchronization needed — LinkedBlockingDeque is internally thread-safe,
		// and there is only one handler per user so contention on this queue is inherently low.
		// The small race between pollFirst() and offerLast() is benign: the worst case is an
		// extra message is dropped under extreme contention, which is already an accepted
		// degraded-service outcome.

		// Fast path: queue has space
		if (messageQueue.offerLast(message)) {
			return;
		}

		// Queue reported full, drop the oldest message and retry
		PushMessage dropped = messageQueue.pollFirst();
		String logUserName = (userName == null) ? "unknown-user" : userName;
		if (dropped == null) {
			// This should not normally happen: the queue reported full but nothing could be polled
			LOGGER.error("Unable to drop oldest queued push message for {} because the queue was unexpectedly empty while reported full (capacity = {})",
							logUserName,
							Integer.valueOf(UtilImpl.PUSH_MESSAGE_QUEUE_SIZE));
			if (! messageQueue.offerLast(message)) {
				LOGGER.error("Dropping push message for {} because the queue remains full and no message could be dropped (capacity = {})",
								logUserName,
								Integer.valueOf(UtilImpl.PUSH_MESSAGE_QUEUE_SIZE));
			}
			return;
		}

		if (messageQueue.offerLast(message)) {
			LOGGER.warn("Dropped oldest queued push message for {} because the queue is full ({})",
							logUserName,
							Integer.valueOf(UtilImpl.PUSH_MESSAGE_QUEUE_SIZE));
			return;
		}

		// At this point we have dropped one message but still cannot enqueue the new one: unexpected error
		LOGGER.error("Dropping push message for {} because the queue remained full even after dropping the oldest message (capacity = {})",
						logUserName,
						Integer.valueOf(UtilImpl.PUSH_MESSAGE_QUEUE_SIZE));
	}

	@Override
	public boolean isStale() {
		int timeoutSeconds = UtilImpl.PUSH_STALE_RECEIVER_TIMEOUT_IN_SECONDS;
		if (timeoutSeconds <= 0) {
			return false;
		}
		long elapsed = System.currentTimeMillis() - lastSuccessfulSendMillis;
		return elapsed > (timeoutSeconds * 1000L);
	}

	@Override
	public void close() {
		cleanupAndClose();
	}

	@Override
	public @Nonnull String toString() {
		return MoreObjects.toStringHelper(this)
				.add("userId", String.valueOf(userId))
				.add("userName", String.valueOf(userName))
				.add("eventId", eventIdSequence.get())
				.add("createdAt", createdAtMillis)
				.toString();
	}
}
