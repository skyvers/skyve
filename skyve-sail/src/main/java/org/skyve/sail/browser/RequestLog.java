package org.skyve.sail.browser;

import java.time.Instant;
import java.util.List;

import jakarta.annotation.Nonnull;

/**
 * The requests that the browser's pages and workers made, since the control began watching (at the latest, the first
 * call to this interface) or the log was last cleared.
 * <p>
 * The capability {@link Capability#REQUEST_LOG}.
 */
public interface RequestLog {
	/**
	 * Returns the requests logged so far. A request that a service worker answers from the network is logged twice:
	 * as the page made it ({@link LoggedRequest#fromServiceWorker()}) and as the worker did.
	 *
	 * @return the requests, in the order they started; a copy the caller owns
	 */
	@Nonnull List<LoggedRequest> requests();

	/**
	 * Forgets the requests logged so far.
	 */
	void clearRequests();

	/**
	 * Returns when the log began: when the control began watching the browser, which is the first time a step asked for
	 * the browser's control, not when the browser started. Nothing from before then is logged, so a check that the
	 * log began in its own step can't tell what happened before it.
	 *
	 * @return the time the log began
	 */
	@Nonnull Instant watchingSince();
}
