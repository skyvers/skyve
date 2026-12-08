package org.skyve.sail;

import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Map;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.function.Function;

import org.junit.jupiter.api.function.Executable;
import org.openqa.selenium.WebElement;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The page that the drivers' tests fake: it answers the scripts a driver runs, each by a fragment of the script's text.
 * There is one rule for which answer a script gets: the latest answer added whose fragment the script contains. So a
 * test adds a general answer first and a more particular one after it, to override it.
 * <p>
 * A script that no answer matches fails the test with a message that names the script, so a change to a script in the
 * driver shows up at that script rather than as a wrong answer later. A test that does not care about the scripts it
 * does not answer says so with {@link #ignoreOthers()}, and they then answer {@code null}.
 */
final class FakePage {
	/** The answers by the fragment of the script they answer, in the order they were added. */
	private final List<Map.Entry<String, Function<Object[], Object>>> answers = new ArrayList<>();
	/** The scripts run, in order. */
	private final List<String> ran = new ArrayList<>();
	/** Whether a script that no answer matches answers {@code null}, rather than failing the test. */
	private boolean ignoringOthers = false;

	/**
	 * Answers the scripts that contain a fragment with a result.
	 *
	 * @param fragment	the fragment
	 * @param result	the result
	 * @return this page
	 */
	@Nonnull FakePage script(@Nonnull String fragment, @Nullable Object result) {
		return script(fragment, arguments -> result);
	}

	/**
	 * Answers the scripts that contain a fragment with what a function makes of the script's arguments.
	 *
	 * @param fragment	the fragment
	 * @param result	the function, which is given the script's arguments (those after the script, so a script's {@code arguments[0]} is the function's first)
	 * @return this page
	 */
	@Nonnull FakePage script(@Nonnull String fragment, @Nonnull Function<Object[], Object> result) {
		answers.add(Map.entry(fragment, result));
		return this;
	}

	/**
	 * Makes the scripts that no answer matches answer {@code null} instead of failing the test.
	 *
	 * @return this page
	 */
	@Nonnull FakePage ignoreOthers() {
		ignoringOthers = true;
		return this;
	}

	/**
	 * Runs a script: records it and gives the latest answer whose fragment it contains.
	 *
	 * @param arguments	the script followed by its arguments, as {@code executeScript} receives them
	 * @return the answer
	 * @throws AssertionError	when no answer matches, unless {@link #ignoreOthers()} was called
	 */
	@Nullable Object run(@Nonnull Object[] arguments) {
		String script = (String) arguments[0];
		ran.add(script);
		Object[] scriptArguments = Arrays.copyOfRange(arguments, 1, arguments.length);
		for (int i = answers.size() - 1; i >= 0; i--) {
			Map.Entry<String, Function<Object[], Object>> answer = answers.get(i);
			if (script.contains(answer.getKey())) {
				return answer.getValue().apply(scriptArguments);
			}
		}
		if (ignoringOthers) {
			return null;
		}
		String start = script.strip().replaceAll("\\s+", " ");
		throw new AssertionError("The page has no answer for the script: " + ((start.length() > 80) ? start.substring(0, 80) + "..." : start));
	}

	/**
	 * Returns the scripts run, in order.
	 *
	 * @return the scripts
	 */
	@Nonnull List<String> scripts() {
		return ran;
	}

	/**
	 * Counts the scripts run that contain a fragment.
	 *
	 * @param fragment	the fragment
	 * @return the count
	 */
	long ran(@Nonnull String fragment) {
		return ran.stream().filter(s -> s.contains(fragment)).count();
	}

	/**
	 * Returns answers that give each result in turn, then the last one from then on (a page that changes as it is
	 * polled); a result that is a runtime exception is thrown.
	 *
	 * @param results	the results, in turn
	 * @return the answers
	 */
	static @Nonnull Function<Object[], Object> inTurn(Object... results) {
		AtomicInteger next = new AtomicInteger();
		return arguments -> {
			Object result = results[Math.min(next.getAndIncrement(), results.length - 1)];
			if (result instanceof RuntimeException e) {
				throw e;
			}
			return result;
		};
	}

	/**
	 * Returns an element that is shown and enabled.
	 *
	 * @return the element
	 */
	static @Nonnull WebElement shown() {
		WebElement result = mock(WebElement.class);
		when(Boolean.valueOf(result.isDisplayed())).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(result.isEnabled())).thenReturn(Boolean.TRUE);
		return result;
	}

	/**
	 * Asserts that a gesture fails with an illegal state, with a message starting as expected.
	 *
	 * @param expected	the start of the message
	 * @param gesture	the gesture
	 */
	static void assertMessage(@Nonnull String expected, @Nonnull Executable gesture) {
		IllegalStateException e = assertThrows(IllegalStateException.class, gesture);
		String message = e.getMessage();
		assertTrue(message.startsWith(expected), message);
	}
}
