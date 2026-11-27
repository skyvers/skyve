package org.skyve.impl.cockpit;

import java.util.List;

import org.skyve.domain.types.Timestamp;
import org.skyve.util.PushMessage;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Holds what one of the cockpit's message calls ({@link CockpitMessages}) gives Skyve's {@code CockpitServlet}: an
 * answer, or a refusal with the text to show the user, and the pushes to send once the request's transaction has
 * committed.
 *
 * <p>The call neither commits nor pushes. The servlet commits an answer and then sends its pushes, on the statement
 * after the commit, so a failed commit pushes nothing; it rolls a refusal back and pushes nothing.
 * The servlet skips a push that names no users, as {@link org.skyve.EXT#push(PushMessage)} refuses one.
 *
 * <p>Invariant: an answer has status 200, a non-null {@code answer} and a {@code null} {@code error}; a refusal has a
 * 4xx status, a {@code null} {@code answer}, a non-null {@code error} and no pushes.
 *
 * @param <T>	The answer's type.
 * @param status	The HTTP status: 200 for an answer, 400 to 499 for a refusal.
 * @param answer	The answer: for {@link CockpitMessages}, the JSON body as maps, lists and values, which the servlet
 * 					writes with Skyve's {@code JSON} utility; {@code null} for a refusal.
 * @param error	The refusal's text for the user, the text of a {@code cockpit.server.*} i18n key in the user's
 * 				language, holding no user data; {@code null} for an answer.
 * @param pushes	The pushes for the servlet to send after its commit, in order; an unmodifiable copy of the list given.
 */
public record CockpitResult<T>(int status, @Nullable T answer, @Nullable String error, @Nonnull List<PushMessage> pushes) {
	/** The status of an answer. */
	private static final int OK = 200;
	/** The lowest status of a refusal. */
	private static final int FIRST_REFUSAL = 400;
	/** The highest status of a refusal. */
	private static final int LAST_REFUSAL = 499;

	/**
	 * Checks the invariant and copies the pushes.
	 *
	 * @throws IllegalArgumentException	when the values break the invariant.
	 * @throws NullPointerException	when {@code pushes} is or holds {@code null}.
	 */
	public CockpitResult {
		pushes = List.copyOf(pushes);
		boolean answered = (status == OK) && (answer != null) && (error == null);
		boolean refused = (status >= FIRST_REFUSAL) && (status <= LAST_REFUSAL) && (answer == null) && (error != null) && pushes.isEmpty();
		if (! (answered || refused)) {
			throw new IllegalArgumentException("A cockpit result is a 200 with an answer, or a 4xx with an error and no pushes, not status " + status);
		}
	}

	/**
	 * Creates an answer, with status 200.
	 *
	 * @param <T>	The answer's type.
	 * @param answer	The answer.
	 * @param pushes	The pushes to send after the commit, in order.
	 * @return	The result.
	 */
	public static @Nonnull <T> CockpitResult<T> answered(@Nonnull T answer, @Nonnull List<PushMessage> pushes) {
		return new CockpitResult<>(OK, answer, null, pushes);
	}

	/**
	 * Creates an answer, with status 200, that pushes nothing.
	 *
	 * @param <T>	The answer's type.
	 * @param answer	The answer.
	 * @return	The result.
	 */
	public static @Nonnull <T> CockpitResult<T> answered(@Nonnull T answer) {
		return new CockpitResult<>(OK, answer, null, List.of());
	}

	/**
	 * Creates a refusal, which the servlet answers as {@code {"error"}} with the status, after rolling back.
	 *
	 * @param <T>	The type the answer would have had.
	 * @param status	The status, 400 to 499.
	 * @param error	The text for the user (see {@link #error()}).
	 * @return	The result.
	 * @throws IllegalArgumentException	when the status is not a 4xx.
	 */
	public static @Nonnull <T> CockpitResult<T> refused(int status, @Nonnull String error) {
		return new CockpitResult<>(status, null, error, List.of());
	}

	/**
	 * Formats a time as the cockpit's answers carry it: ISO 8601 in UTC, as {@link java.time.Instant#toString()} does.
	 *
	 * @param time	The time.
	 * @return	The formatted time, or {@code null} for {@code null}.
	 */
	public static @Nullable String iso(@Nullable Timestamp time) {
		return (time == null) ? null : time.toInstant().toString();
	}
}
