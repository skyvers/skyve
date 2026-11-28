package org.skyve.util.logging;

import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collection;
import java.util.Deque;
import java.util.IdentityHashMap;
import java.util.List;
import java.util.Map;

import org.skyve.util.OWASP;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.slf4j.Marker;
import org.slf4j.spi.LocationAwareLogger;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Factory for sanitising {@link Logger} wrappers that strip CR, LF, and other
 * ASCII control characters from log messages, {@link String} arguments and
 * {@link Throwable}s before delegating to the underlying SLF4J logger.
 *
 * <p>A throwable, whether passed explicitly, as the trailing varargs element or as
 * an ordinary {@code {}} argument, is forwarded as the same instance unless its
 * message, localized message or {@link Object#toString()}, or that of any cause or
 * suppressed exception, contains a control character. Otherwise each throwable in the
 * graph from which a dirty one can be reached is forwarded as a copy whose
 * {@code toString()} is the original's, sanitised, whose messages are prefixed with the
 * original class name, and whose stack trace is the original's, or empty when the
 * original's {@code getStackTrace()} returns {@code null} or holds a {@code null}
 * frame. A throwable from which
 * nothing dirty can be reached, such as a clean cause under a dirty exception, is
 * forwarded as the original instance. The copy's {@link Object#getClass()} is a
 * private nested class, so a backend that prints {@code getClass().getName()}
 * (logback, WildFly's JSON formatter) shows that name, followed by the original class
 * name from the message. A backend that prints through {@code toString()} or
 * {@link Throwable#printStackTrace()}, such as WildFly's pattern formatter, shows the
 * original header with only the control characters replaced.
 *
 * <p>When a method of a throwable in the graph throws a {@link RuntimeException}, or
 * the graph has more than 1,000 throwables, the original is forwarded unsanitised, as
 * it was before throwables were sanitised, rather than the logging call failing. An
 * {@link Error} thrown by such a method is not caught and leaves the logging call. A
 * call at a level the delegate does not log returns before any argument or throwable
 * is touched.
 *
 * <p>Other arguments are passed through unmodified; callers remain responsible for
 * sanitising objects whose {@link Object#toString()} output may contain control
 * characters.
 *
 * <p>Threading: returned loggers are thread-safe when the underlying SLF4J logger
 * is thread-safe. The wrapper holds no mutable state beyond the immutable delegate
 * reference.
 *
 * <p>The wrapper only depends on the SLF4J 1.7 {@link Logger} API surface so it can
 * run inside Maven 3 plugin classloaders, which commonly expose SLF4J 1.7 before
 * plugin dependencies.
 *
 * @implNote When the delegate implements {@link LocationAwareLogger}, the wrapper
 *           forwards through {@link LocationAwareLogger#log(Marker, String, int, String, Object[], Throwable)}
 *           with a caller boundary so compatible backends can report the original
 *           logging call site. Other delegates use the normal {@link Logger}
 *           overloads.
 */
public final class SkyveLoggerFactory {
	/**
	 * Prevents construction of this factory.
	 */
	private SkyveLoggerFactory() {
		// factory class
	}

	/**
	 * Returns a sanitising logger named after {@code clazz}.
	 *
	 * @param clazz the class to name the logger after; must not be {@code null}
	 * @return a sanitising {@link Logger}; never {@code null}
	 */
	public static @Nonnull Logger getLogger(@Nonnull Class<?> clazz) {
		return new SanitisingLogger(LoggerFactory.getLogger(clazz));
	}

	/**
	 * Wraps an existing {@link Logger} in the sanitising decorator.
	 *
	 * <p>Side effects: none; this method does not configure the delegate or resolve
	 * a backend through {@link LoggerFactory}.
	 *
	 * @param delegate the logger to wrap; must not be {@code null}
	 * @return a sanitising {@link Logger}; never {@code null}
	 */
	static @Nonnull Logger wrap(@Nonnull Logger delegate) {
		return new SanitisingLogger(delegate);
	}

	/**
	 * Returns a sanitising logger with the given name, matching the signature of
	 * {@link LoggerFactory#getLogger(String)}.
	 *
	 * @param name the logger name; must not be {@code null}
	 * @return a sanitising {@link Logger}; never {@code null}
	 */
	public static @Nonnull Logger getLogger(@Nonnull String name) {
		return new SanitisingLogger(LoggerFactory.getLogger(name));
	}

	/**
	 * Returns a sanitising logger for the given {@link Category}.
	 *
	 * @param category the framework logging category; must not be {@code null}
	 * @return a sanitising {@link Logger}; never {@code null}
	 */
	public static @Nonnull Logger getLogger(@Nonnull Category category) {
		return new SanitisingLogger(LoggerFactory.getLogger(category.getName()));
	}

	/**
	 * Sanitises SLF4J 1.7 logging calls before forwarding them to a delegate.
	 *
	 * <p>Invariant: the delegate is never replaced after construction. Messages,
	 * {@link String} arguments and {@link Throwable}s are sanitised for every logging
	 * level and marker overload; enabled checks are forwarded directly and do not
	 * allocate.
	 *
	 * <p>Threading: immutable and thread-safe when the delegate is thread-safe.
	 *
	 * @implNote This class intentionally implements {@link Logger} directly instead
	 *           of extending SLF4J helper classes. Maven 3 plugin classloaders often
	 *           expose SLF4J 1.7 before plugin dependencies, so references to SLF4J
	 *           2.x helpers can fail during generator startup.
	 */
	private static final class SanitisingLogger implements Logger {
		private static final String CALLER_BOUNDARY_FQCN = SanitisingLogger.class.getName();

		/**
		 * The most throwables a graph may have and still be sanitised. A real graph has a
		 * few, or a few dozen when retries wrap each other. The cap bounds what a
		 * pathological graph costs the logging call: thousands of wrappers, or a
		 * {@code getCause()} override that returns a new instance on each call. A larger
		 * graph is forwarded unsanitised, as every throwable was before throwables were
		 * sanitised.
		 */
		private static final int MAX_THROWABLES = 1_000;

		private final Logger delegate;

		/**
		 * Creates a wrapper around {@code delegate}.
		 *
		 * @param delegate the logger to receive sanitised calls; must not be {@code null}
		 */
		private SanitisingLogger(@Nonnull Logger delegate) {
			this.delegate = delegate;
		}

		@Override
		public @Nonnull String getName() {
			return delegate.getName();
		}

		@Override
		public boolean isTraceEnabled() {
			return delegate.isTraceEnabled();
		}

		@Override
		public void trace(@Nullable String msg) {
			log(null, LocationAwareLogger.TRACE_INT, msg, null, null, () -> delegate.trace(sanitise(msg)));
		}

		@Override
		public void trace(@Nullable String format, @Nullable Object arg) {
			log(null, LocationAwareLogger.TRACE_INT, format, new Object[] {arg}, null, () -> delegate.trace(sanitise(format), sanitiseArg(arg)));
		}

		@Override
		public void trace(@Nullable String format, @Nullable Object arg1, @Nullable Object arg2) {
			log(null, LocationAwareLogger.TRACE_INT, format, new Object[] {arg1, arg2}, null, () -> delegate.trace(sanitise(format), sanitiseArg(arg1), sanitiseArg(arg2)));
		}

		@Override
		public void trace(@Nullable String format, @Nullable Object... arguments) {
			log(null, LocationAwareLogger.TRACE_INT, format, arguments, null, () -> delegate.trace(sanitise(format), sanitiseArgs(arguments)));
		}

		@Override
		public void trace(@Nullable String msg, @Nullable Throwable t) {
			log(null, LocationAwareLogger.TRACE_INT, msg, null, t, () -> delegate.trace(sanitise(msg), sanitiseThrowable(t)));
		}

		@Override
		public boolean isTraceEnabled(@Nullable Marker marker) {
			return delegate.isTraceEnabled(marker);
		}

		@Override
		public void trace(@Nullable Marker marker, @Nullable String msg) {
			log(marker, LocationAwareLogger.TRACE_INT, msg, null, null, () -> delegate.trace(marker, sanitise(msg)));
		}

		@Override
		public void trace(@Nullable Marker marker, @Nullable String format, @Nullable Object arg) {
			log(marker, LocationAwareLogger.TRACE_INT, format, new Object[] {arg}, null, () -> delegate.trace(marker, sanitise(format), sanitiseArg(arg)));
		}

		@Override
		public void trace(@Nullable Marker marker, @Nullable String format, @Nullable Object arg1, @Nullable Object arg2) {
			log(marker, LocationAwareLogger.TRACE_INT, format, new Object[] {arg1, arg2}, null, () -> delegate.trace(marker, sanitise(format), sanitiseArg(arg1), sanitiseArg(arg2)));
		}

		@Override
		public void trace(@Nullable Marker marker, @Nullable String format, @Nullable Object... argArray) {
			log(marker, LocationAwareLogger.TRACE_INT, format, argArray, null, () -> delegate.trace(marker, sanitise(format), sanitiseArgs(argArray)));
		}

		@Override
		public void trace(@Nullable Marker marker, @Nullable String msg, @Nullable Throwable t) {
			log(marker, LocationAwareLogger.TRACE_INT, msg, null, t, () -> delegate.trace(marker, sanitise(msg), sanitiseThrowable(t)));
		}

		@Override
		public boolean isDebugEnabled() {
			return delegate.isDebugEnabled();
		}

		@Override
		public void debug(@Nullable String msg) {
			log(null, LocationAwareLogger.DEBUG_INT, msg, null, null, () -> delegate.debug(sanitise(msg)));
		}

		@Override
		public void debug(@Nullable String format, @Nullable Object arg) {
			log(null, LocationAwareLogger.DEBUG_INT, format, new Object[] {arg}, null, () -> delegate.debug(sanitise(format), sanitiseArg(arg)));
		}

		@Override
		public void debug(@Nullable String format, @Nullable Object arg1, @Nullable Object arg2) {
			log(null, LocationAwareLogger.DEBUG_INT, format, new Object[] {arg1, arg2}, null, () -> delegate.debug(sanitise(format), sanitiseArg(arg1), sanitiseArg(arg2)));
		}

		@Override
		public void debug(@Nullable String format, @Nullable Object... arguments) {
			log(null, LocationAwareLogger.DEBUG_INT, format, arguments, null, () -> delegate.debug(sanitise(format), sanitiseArgs(arguments)));
		}

		@Override
		public void debug(@Nullable String msg, @Nullable Throwable t) {
			log(null, LocationAwareLogger.DEBUG_INT, msg, null, t, () -> delegate.debug(sanitise(msg), sanitiseThrowable(t)));
		}

		@Override
		public boolean isDebugEnabled(@Nullable Marker marker) {
			return delegate.isDebugEnabled(marker);
		}

		@Override
		public void debug(@Nullable Marker marker, @Nullable String msg) {
			log(marker, LocationAwareLogger.DEBUG_INT, msg, null, null, () -> delegate.debug(marker, sanitise(msg)));
		}

		@Override
		public void debug(@Nullable Marker marker, @Nullable String format, @Nullable Object arg) {
			log(marker, LocationAwareLogger.DEBUG_INT, format, new Object[] {arg}, null, () -> delegate.debug(marker, sanitise(format), sanitiseArg(arg)));
		}

		@Override
		public void debug(@Nullable Marker marker, @Nullable String format, @Nullable Object arg1, @Nullable Object arg2) {
			log(marker, LocationAwareLogger.DEBUG_INT, format, new Object[] {arg1, arg2}, null, () -> delegate.debug(marker, sanitise(format), sanitiseArg(arg1), sanitiseArg(arg2)));
		}

		@Override
		public void debug(@Nullable Marker marker, @Nullable String format, @Nullable Object... arguments) {
			log(marker, LocationAwareLogger.DEBUG_INT, format, arguments, null, () -> delegate.debug(marker, sanitise(format), sanitiseArgs(arguments)));
		}

		@Override
		public void debug(@Nullable Marker marker, @Nullable String msg, @Nullable Throwable t) {
			log(marker, LocationAwareLogger.DEBUG_INT, msg, null, t, () -> delegate.debug(marker, sanitise(msg), sanitiseThrowable(t)));
		}

		@Override
		public boolean isInfoEnabled() {
			return delegate.isInfoEnabled();
		}

		@Override
		public void info(@Nullable String msg) {
			log(null, LocationAwareLogger.INFO_INT, msg, null, null, () -> delegate.info(sanitise(msg)));
		}

		@Override
		public void info(@Nullable String format, @Nullable Object arg) {
			log(null, LocationAwareLogger.INFO_INT, format, new Object[] {arg}, null, () -> delegate.info(sanitise(format), sanitiseArg(arg)));
		}

		@Override
		public void info(@Nullable String format, @Nullable Object arg1, @Nullable Object arg2) {
			log(null, LocationAwareLogger.INFO_INT, format, new Object[] {arg1, arg2}, null, () -> delegate.info(sanitise(format), sanitiseArg(arg1), sanitiseArg(arg2)));
		}

		@Override
		public void info(@Nullable String format, @Nullable Object... arguments) {
			log(null, LocationAwareLogger.INFO_INT, format, arguments, null, () -> delegate.info(sanitise(format), sanitiseArgs(arguments)));
		}

		@Override
		public void info(@Nullable String msg, @Nullable Throwable t) {
			log(null, LocationAwareLogger.INFO_INT, msg, null, t, () -> delegate.info(sanitise(msg), sanitiseThrowable(t)));
		}

		@Override
		public boolean isInfoEnabled(@Nullable Marker marker) {
			return delegate.isInfoEnabled(marker);
		}

		@Override
		public void info(@Nullable Marker marker, @Nullable String msg) {
			log(marker, LocationAwareLogger.INFO_INT, msg, null, null, () -> delegate.info(marker, sanitise(msg)));
		}

		@Override
		public void info(@Nullable Marker marker, @Nullable String format, @Nullable Object arg) {
			log(marker, LocationAwareLogger.INFO_INT, format, new Object[] {arg}, null, () -> delegate.info(marker, sanitise(format), sanitiseArg(arg)));
		}

		@Override
		public void info(@Nullable Marker marker, @Nullable String format, @Nullable Object arg1, @Nullable Object arg2) {
			log(marker, LocationAwareLogger.INFO_INT, format, new Object[] {arg1, arg2}, null, () -> delegate.info(marker, sanitise(format), sanitiseArg(arg1), sanitiseArg(arg2)));
		}

		@Override
		public void info(@Nullable Marker marker, @Nullable String format, @Nullable Object... arguments) {
			log(marker, LocationAwareLogger.INFO_INT, format, arguments, null, () -> delegate.info(marker, sanitise(format), sanitiseArgs(arguments)));
		}

		@Override
		public void info(@Nullable Marker marker, @Nullable String msg, @Nullable Throwable t) {
			log(marker, LocationAwareLogger.INFO_INT, msg, null, t, () -> delegate.info(marker, sanitise(msg), sanitiseThrowable(t)));
		}

		@Override
		public boolean isWarnEnabled() {
			return delegate.isWarnEnabled();
		}

		@Override
		public void warn(@Nullable String msg) {
			log(null, LocationAwareLogger.WARN_INT, msg, null, null, () -> delegate.warn(sanitise(msg)));
		}

		@Override
		public void warn(@Nullable String format, @Nullable Object arg) {
			log(null, LocationAwareLogger.WARN_INT, format, new Object[] {arg}, null, () -> delegate.warn(sanitise(format), sanitiseArg(arg)));
		}

		@Override
		public void warn(@Nullable String format, @Nullable Object... arguments) {
			log(null, LocationAwareLogger.WARN_INT, format, arguments, null, () -> delegate.warn(sanitise(format), sanitiseArgs(arguments)));
		}

		@Override
		public void warn(@Nullable String format, @Nullable Object arg1, @Nullable Object arg2) {
			log(null, LocationAwareLogger.WARN_INT, format, new Object[] {arg1, arg2}, null, () -> delegate.warn(sanitise(format), sanitiseArg(arg1), sanitiseArg(arg2)));
		}

		@Override
		public void warn(@Nullable String msg, @Nullable Throwable t) {
			log(null, LocationAwareLogger.WARN_INT, msg, null, t, () -> delegate.warn(sanitise(msg), sanitiseThrowable(t)));
		}

		@Override
		public boolean isWarnEnabled(@Nullable Marker marker) {
			return delegate.isWarnEnabled(marker);
		}

		@Override
		public void warn(@Nullable Marker marker, @Nullable String msg) {
			log(marker, LocationAwareLogger.WARN_INT, msg, null, null, () -> delegate.warn(marker, sanitise(msg)));
		}

		@Override
		public void warn(@Nullable Marker marker, @Nullable String format, @Nullable Object arg) {
			log(marker, LocationAwareLogger.WARN_INT, format, new Object[] {arg}, null, () -> delegate.warn(marker, sanitise(format), sanitiseArg(arg)));
		}

		@Override
		public void warn(@Nullable Marker marker, @Nullable String format, @Nullable Object arg1, @Nullable Object arg2) {
			log(marker, LocationAwareLogger.WARN_INT, format, new Object[] {arg1, arg2}, null, () -> delegate.warn(marker, sanitise(format), sanitiseArg(arg1), sanitiseArg(arg2)));
		}

		@Override
		public void warn(@Nullable Marker marker, @Nullable String format, @Nullable Object... arguments) {
			log(marker, LocationAwareLogger.WARN_INT, format, arguments, null, () -> delegate.warn(marker, sanitise(format), sanitiseArgs(arguments)));
		}

		@Override
		public void warn(@Nullable Marker marker, @Nullable String msg, @Nullable Throwable t) {
			log(marker, LocationAwareLogger.WARN_INT, msg, null, t, () -> delegate.warn(marker, sanitise(msg), sanitiseThrowable(t)));
		}

		@Override
		public boolean isErrorEnabled() {
			return delegate.isErrorEnabled();
		}

		@Override
		public void error(@Nullable String msg) {
			log(null, LocationAwareLogger.ERROR_INT, msg, null, null, () -> delegate.error(sanitise(msg)));
		}

		@Override
		public void error(@Nullable String format, @Nullable Object arg) {
			log(null, LocationAwareLogger.ERROR_INT, format, new Object[] {arg}, null, () -> delegate.error(sanitise(format), sanitiseArg(arg)));
		}

		@Override
		public void error(@Nullable String format, @Nullable Object arg1, @Nullable Object arg2) {
			log(null, LocationAwareLogger.ERROR_INT, format, new Object[] {arg1, arg2}, null, () -> delegate.error(sanitise(format), sanitiseArg(arg1), sanitiseArg(arg2)));
		}

		@Override
		public void error(@Nullable String format, @Nullable Object... arguments) {
			log(null, LocationAwareLogger.ERROR_INT, format, arguments, null, () -> delegate.error(sanitise(format), sanitiseArgs(arguments)));
		}

		@Override
		public void error(@Nullable String msg, @Nullable Throwable t) {
			log(null, LocationAwareLogger.ERROR_INT, msg, null, t, () -> delegate.error(sanitise(msg), sanitiseThrowable(t)));
		}

		@Override
		public boolean isErrorEnabled(@Nullable Marker marker) {
			return delegate.isErrorEnabled(marker);
		}

		@Override
		public void error(@Nullable Marker marker, @Nullable String msg) {
			log(marker, LocationAwareLogger.ERROR_INT, msg, null, null, () -> delegate.error(marker, sanitise(msg)));
		}

		@Override
		public void error(@Nullable Marker marker, @Nullable String format, @Nullable Object arg) {
			log(marker, LocationAwareLogger.ERROR_INT, format, new Object[] {arg}, null, () -> delegate.error(marker, sanitise(format), sanitiseArg(arg)));
		}

		@Override
		public void error(@Nullable Marker marker, @Nullable String format, @Nullable Object arg1, @Nullable Object arg2) {
			log(marker, LocationAwareLogger.ERROR_INT, format, new Object[] {arg1, arg2}, null, () -> delegate.error(marker, sanitise(format), sanitiseArg(arg1), sanitiseArg(arg2)));
		}

		@Override
		public void error(@Nullable Marker marker, @Nullable String format, @Nullable Object... arguments) {
			log(marker, LocationAwareLogger.ERROR_INT, format, arguments, null, () -> delegate.error(marker, sanitise(format), sanitiseArgs(arguments)));
		}

		@Override
		public void error(@Nullable Marker marker, @Nullable String msg, @Nullable Throwable t) {
			log(marker, LocationAwareLogger.ERROR_INT, msg, null, t, () -> delegate.error(marker, sanitise(msg), sanitiseThrowable(t)));
		}

		/**
		 * Forwards a sanitised logging call through the best delegate path available.
		 *
		 * <p>Nothing is sanitised or forwarded when the delegate is not enabled for
		 * {@code level} and {@code marker}, so a disabled call touches neither the
		 * arguments nor the throwable.
		 *
		 * <p>If the delegate is location-aware, this method performs the same throwable
		 * normalisation that SLF4J helper classes normally provide before invoking the
		 * lower-level API, then sanitises the selected throwable with
		 * {@link #sanitiseThrowable(Throwable)}. Otherwise it runs {@code fallback},
		 * which uses the matching ordinary {@link Logger} overload.
		 *
		 * <p>Complexity: O(1) when the level is disabled. Otherwise O(n + g) time and
		 * space, where n is the number of logging arguments and g the number of
		 * throwables reachable from the throwable arguments, at most
		 * {@link #MAX_THROWABLES} for each.
		 *
		 * @param marker    the SLF4J marker for marker overloads, or {@code null}
		 * @param level     one of the {@link LocationAwareLogger} integer level constants
		 * @param msg       the message or format string; may be {@code null}
		 * @param arguments formatting arguments; may be {@code null}
		 * @param throwable explicit throwable argument, or {@code null}
		 * @param fallback  the ordinary SLF4J call to use when the delegate is not
		 *                  location-aware; must not be {@code null}
		 */
		private void log(@Nullable Marker marker, int level, @Nullable String msg, @Nullable Object[] arguments, @Nullable Throwable throwable, @Nonnull Runnable fallback) {
			if (! isEnabled(marker, level)) {
				return;
			}
			if (delegate instanceof LocationAwareLogger law) {
				Throwable normalisedThrowable = normaliseThrowable(arguments, throwable);
				Object[] normalisedArguments = normaliseArgs(arguments, normalisedThrowable, throwable);
				law.log(marker, CALLER_BOUNDARY_FQCN, level, sanitise(msg), normalisedArguments, sanitiseThrowable(normalisedThrowable));
				return;
			}
			fallback.run();
		}

		/**
		 * Tests whether the delegate is enabled for {@code level}, through the marker
		 * overload of the enabled check when there is a marker.
		 *
		 * @param marker the SLF4J marker of the call, or {@code null}
		 * @param level  one of the {@link LocationAwareLogger} integer level constants;
		 *               any other value is checked as {@code ERROR}
		 * @return {@code true} when the delegate would log the call
		 */
		private boolean isEnabled(@Nullable Marker marker, int level) {
			return switch (level) {
				case LocationAwareLogger.TRACE_INT -> (marker == null) ? delegate.isTraceEnabled() : delegate.isTraceEnabled(marker);
				case LocationAwareLogger.DEBUG_INT -> (marker == null) ? delegate.isDebugEnabled() : delegate.isDebugEnabled(marker);
				case LocationAwareLogger.INFO_INT -> (marker == null) ? delegate.isInfoEnabled() : delegate.isInfoEnabled(marker);
				case LocationAwareLogger.WARN_INT -> (marker == null) ? delegate.isWarnEnabled() : delegate.isWarnEnabled(marker);
				default -> (marker == null) ? delegate.isErrorEnabled() : delegate.isErrorEnabled(marker);
			};
		}

		/**
		 * Returns {@code value} with log-injection control characters replaced.
		 *
		 * @param value the string to sanitise; may be {@code null}
		 * @return a sanitised string, or {@code null} when {@code value} is {@code null}
		 */
		private static @Nullable String sanitise(@Nullable String value) {
			return OWASP.sanitiseLog(value);
		}

		/**
		 * Returns a copy of {@code args} with each element sanitised by
		 * {@link #sanitiseArg(Object)}.
		 *
		 * @param args the argument array; may be {@code null}
		 * @return a sanitised copy, or an empty array if {@code args} was {@code null}
		 */
		private static @Nonnull Object[] sanitiseArgs(@Nullable Object[] args) {
			if (args == null) {
				return new Object[0];
			}
			int n = args.length;
			Object[] cleaned = new Object[n];
			for (int i = 0; i < n; i++) {
				cleaned[i] = sanitiseArg(args[i]);
			}
			return cleaned;
		}

		/**
		 * Returns {@code arg} sanitised when it is a {@link String} or a {@link Throwable}.
		 *
		 * @param arg the logging argument; may be {@code null}
		 * @return the sanitised string, the result of {@link #sanitiseThrowable(Throwable)}
		 *         for a throwable, or the original argument for any other value
		 */
		private static @Nullable Object sanitiseArg(@Nullable Object arg) {
			if (arg instanceof String string) {
				return sanitise(string);
			}
			return (arg instanceof Throwable t) ? sanitiseThrowable(t) : arg;
		}

		/**
		 * Returns {@code throwable}, or a sanitised copy of it when the text of a throwable
		 * in its graph contains a log-injection control character.
		 *
		 * <p>The graph is {@code throwable} and every throwable reachable from it through
		 * {@link Throwable#getCause()} and {@link Throwable#getSuppressed()}. A throwable's
		 * text is its {@link Throwable#getMessage()}, {@link Throwable#getLocalizedMessage()}
		 * and {@link Throwable#toString()}. A throwable from which a dirty one can be reached
		 * is copied as a {@link SanitisedThrowable}; any other throwable, including a cause or
		 * suppressed exception of a copy, is forwarded as the original instance.
		 *
		 * <p>{@code throwable} itself is returned unsanitised when its graph has more than
		 * {@link #MAX_THROWABLES} throwables, or when one of the accessors above, or
		 * {@link Throwable#getStackTrace()}, throws a {@link RuntimeException}, so that such
		 * an exception does not make the logging call fail; an {@link Error} is not caught.
		 * The backend then renders the
		 * original, as it did before throwables were sanitised.
		 *
		 * <p>Complexity: O(g) time and space where g is the number of throwables in the
		 * graph, at most {@link #MAX_THROWABLES}. The walk is iterative, so the depth of the
		 * graph costs no stack. A clean graph allocates the walk's map, queue and one node
		 * per throwable, beyond what the throwables' own accessors allocate.
		 *
		 * @param throwable the throwable to check; may be {@code null}
		 * @return {@code throwable} itself when it is {@code null}, clean, too large or
		 *         failing, otherwise its {@link SanitisedThrowable} copy
		 */
		private static @Nullable Throwable sanitiseThrowable(@Nullable Throwable throwable) {
			if (throwable == null) {
				return null;
			}
			try {
				Map<Throwable, ThrowableNode> graph = new IdentityHashMap<>();
				Deque<ThrowableNode> pending = new ArrayDeque<>();
				ThrowableNode root = ThrowableNode.of(throwable, graph, pending);
				boolean dirty = false;
				while (! pending.isEmpty()) {
					dirty |= pending.remove().read(graph, pending);
					if (graph.size() > MAX_THROWABLES) {
						return throwable;
					}
				}
				if (! dirty) {
					return throwable;
				}
				ThrowableNode.copyDirty(graph.values());
				return root.forwarded();
			}
			catch (@SuppressWarnings("unused") RuntimeException e) {
				// an accessor of a throwable in the graph failed: forward the original as before
				return throwable;
			}
		}

		/**
		 * Resolves the throwable to pass to {@link LocationAwareLogger}.
		 *
		 * <p>If the caller used an overload with an explicit {@link Throwable}, that
		 * throwable wins. Otherwise, a trailing throwable in the argument array is
		 * treated as the throwable according to SLF4J's normal varargs convention.
		 *
		 * @param arguments the formatting arguments; may be {@code null}
		 * @param throwable the explicit throwable, or {@code null}
		 * @return the throwable to forward, or {@code null}
		 */
		private static @Nullable Throwable normaliseThrowable(@Nullable Object[] arguments, @Nullable Throwable throwable) {
			if ((throwable != null) || (arguments == null) || (arguments.length == 0)) {
				return throwable;
			}
			Object candidate = arguments[arguments.length - 1];
			return (candidate instanceof Throwable t) ? t : null;
		}

		/**
		 * Returns formatting arguments with any trailing implicit throwable removed.
		 *
		 * <p>Complexity: O(n) time and space where n is the number of arguments.
		 *
		 * @param arguments           the original formatting arguments; may be {@code null}
		 * @param normalisedThrowable the throwable selected for forwarding, or {@code null}
		 * @param explicitThrowable   the throwable supplied through an explicit throwable
		 *                            overload, or {@code null}
		 * @return sanitised formatting arguments; never {@code null}
		 */
		private static @Nonnull Object[] normaliseArgs(@Nullable Object[] arguments, @Nullable Throwable normalisedThrowable, @Nullable Throwable explicitThrowable) {
			if ((arguments == null) || (normalisedThrowable == explicitThrowable)) {
				return sanitiseArgs(arguments);
			}
			int n = arguments.length - 1;
			Object[] normalisedArguments = new Object[n];
			System.arraycopy(arguments, 0, normalisedArguments, 0, n);
			return sanitiseArgs(normalisedArguments);
		}
	}

	/**
	 * Stands in for a throwable whose graph contains log-injection control characters.
	 *
	 * <p>Its {@link #toString()} is the original's, sanitised. Its {@link #getMessage()}
	 * and {@link #getLocalizedMessage()} are the original class name, followed by
	 * {@code ": "} and the original's message or localized message, sanitised, when there
	 * is one; that keeps the original class in the output of a backend that prints
	 * {@code getClass().getName()} and the message rather than {@code toString()}. The
	 * stack trace is the original's, or empty when the original's
	 * {@code getStackTrace()} returns {@code null} or holds a {@code null} frame. The
	 * cause and suppressed exceptions are those of the original: copies where a dirty
	 * throwable can be reached from them, the original instances otherwise.
	 *
	 * <p>Invariant: the text is fixed at construction; the stack trace, cause and
	 * suppressed exceptions are set once, while the graph is copied.
	 *
	 * <p>Threading: confined to the logging call that builds it until the graph is
	 * complete, and not changed after it is passed to the delegate.
	 */
	private static final class SanitisedThrowable extends Throwable {
		private static final long serialVersionUID = -2304655315480950183L;

		private final String message;
		private final String localizedMessage;
		private final String text;

		/**
		 * Captures the sanitised text read from the original throwable.
		 *
		 * @param className                the original's class name; must not be {@code null}
		 * @param originalMessage          the original's {@code getMessage()}; may be {@code null}
		 * @param originalLocalizedMessage the original's {@code getLocalizedMessage()}; may be
		 *                                 {@code null}
		 * @param originalText             the original's {@code toString()}; may be {@code null}
		 */
		private SanitisedThrowable(@Nonnull String className,
									@Nullable String originalMessage,
									@Nullable String originalLocalizedMessage,
									@Nullable String originalText) {
			message = describe(className, originalMessage);
			localizedMessage = describe(className, originalLocalizedMessage);
			text = OWASP.sanitiseLog(originalText);
		}

		/**
		 * Returns {@code className}, followed by {@code ": "} and {@code detail} when there
		 * is a detail, with control characters replaced.
		 *
		 * @param className the original throwable's class name; must not be {@code null}
		 * @param detail    the original's message or localized message; may be {@code null}
		 * @return the sanitised description; never {@code null}
		 */
		@SuppressWarnings("null") // sanitiseLog() returns null only for a null argument
		private static @Nonnull String describe(@Nonnull String className, @Nullable String detail) {
			return (detail == null) ? className : OWASP.sanitiseLog(className + ": " + detail);
		}

		/**
		 * Returns the original class name and the original's sanitised message.
		 *
		 * @return the description built at construction; never {@code null}
		 */
		@Override
		public String getMessage() {
			return message;
		}

		/**
		 * Returns the original class name and the original's sanitised localized message.
		 *
		 * @return the description built at construction; never {@code null}
		 */
		@Override
		public String getLocalizedMessage() {
			return localizedMessage;
		}

		/**
		 * Returns the original's {@code toString()}, sanitised.
		 *
		 * @return the text captured at construction
		 */
		@Override
		public String toString() {
			return text;
		}

		/**
		 * Returns this throwable without capturing the current stack, which the copy
		 * replaces with the original's.
		 *
		 * @return this throwable
		 */
		@Override
		public synchronized Throwable fillInStackTrace() {
			return this;
		}
	}

	/**
	 * One throwable of a graph being sanitised, with the text read from it once.
	 *
	 * <p>Invariant: a graph's identity map holds one node per throwable, so a cycle in the
	 * original graph is the same cycle between its nodes, and between their copies.
	 *
	 * <p>Threading: confined to the logging call that builds it.
	 */
	private static final class ThrowableNode {
		private static final ThrowableNode[] NONE = new ThrowableNode[0];

		private final Throwable original;
		private @Nullable String message;
		private @Nullable String localizedMessage;
		private @Nullable String text;
		private boolean dirty;
		private @Nullable ThrowableNode cause;
		private ThrowableNode[] suppressed = NONE;
		private final List<ThrowableNode> parents = new ArrayList<>();
		private @Nullable SanitisedThrowable replacement;

		/**
		 * Creates the unread node of {@code original}.
		 *
		 * @param original the throwable this node stands for; must not be {@code null}
		 */
		private ThrowableNode(@Nonnull Throwable original) {
			this.original = original;
		}

		/**
		 * Returns the node of {@code throwable} in {@code graph}, creating it when there is
		 * none.
		 *
		 * <p>Side effects: a new node is added to {@code graph} and to {@code pending}, to
		 * be read.
		 *
		 * @param throwable the throwable; must not be {@code null}
		 * @param graph     the nodes so far, keyed by throwable identity
		 * @param pending   the nodes still to be read
		 * @return the node; never {@code null}
		 */
		private static @Nonnull ThrowableNode of(@Nonnull Throwable throwable,
													@Nonnull Map<Throwable, ThrowableNode> graph,
													@Nonnull Deque<ThrowableNode> pending) {
			return graph.computeIfAbsent(throwable, t -> {
				ThrowableNode node = new ThrowableNode(t);
				pending.add(node);
				return node;
			});
		}

		/**
		 * Reads the text, cause and suppressed exceptions of the original throwable.
		 *
		 * <p>Side effects: adds the nodes of the cause and suppressed exceptions to
		 * {@code graph} and {@code pending} when they are new.
		 *
		 * @param graph   the nodes so far, keyed by throwable identity
		 * @param pending the nodes still to be read
		 * @return {@code true} when the original's own text contains a control character
		 * @throws RuntimeException whatever the original's accessors throw
		 */
		private boolean read(@Nonnull Map<Throwable, ThrowableNode> graph, @Nonnull Deque<ThrowableNode> pending) {
			message = original.getMessage();
			localizedMessage = original.getLocalizedMessage();
			text = original.toString();
			dirty = containsControlCharacter(message) ||
						containsControlCharacter(localizedMessage) ||
						containsControlCharacter(text);
			Throwable originalCause = original.getCause();
			if (originalCause != null) {
				cause = of(originalCause, graph, pending);
			}
			Throwable[] originalSuppressed = original.getSuppressed();
			if (originalSuppressed.length > 0) {
				suppressed = new ThrowableNode[originalSuppressed.length];
				for (int i = 0; i < originalSuppressed.length; i++) {
					suppressed[i] = of(originalSuppressed[i], graph, pending);
				}
			}
			return dirty;
		}

		/**
		 * Tests whether {@code value} contains a character that
		 * {@link OWASP#sanitiseLog(String)} replaces: U+0000 to U+001F, or U+007F.
		 *
		 * @param value the text to check; may be {@code null}
		 * @return {@code true} when {@code value} contains such a character
		 */
		private static boolean containsControlCharacter(@Nullable String value) {
			if (value != null) {
				for (int i = 0, l = value.length(); i < l; i++) {
					char c = value.charAt(i);
					if ((c < 0x20) || (c == 0x7f)) {
						return true;
					}
				}
			}
			return false;
		}

		/**
		 * Copies every node from which a dirty node can be reached, and links each copy to
		 * the forwarded throwables of its cause and suppressed exceptions.
		 *
		 * <p>Complexity: O(g + e) time and space, where g is the number of nodes and e the
		 * number of cause and suppressed links: each node is copied at most once, walking
		 * the links backwards from the dirty nodes.
		 *
		 * @param nodes every node of a graph that has been read completely
		 * @throws RuntimeException any exception from an original throwable's methods, or
		 *         from linking the copies
		 */
		private static void copyDirty(@Nonnull Collection<ThrowableNode> nodes) {
			Deque<ThrowableNode> copied = new ArrayDeque<>();
			for (ThrowableNode node : nodes) {
				ThrowableNode nodeCause = node.cause;
				if (nodeCause != null) {
					nodeCause.parents.add(node);
				}
				for (ThrowableNode nodeSuppressed : node.suppressed) {
					nodeSuppressed.parents.add(node);
				}
				if (node.dirty) {
					node.copy(copied);
				}
			}
			while (! copied.isEmpty()) {
				for (ThrowableNode parent : copied.remove().parents) {
					if (parent.replacement == null) {
						parent.copy(copied);
					}
				}
			}
			for (ThrowableNode node : nodes) {
				node.link();
			}
		}

		/**
		 * Builds this node's copy from the text read and the original's stack trace.
		 *
		 * <p>Side effects: sets {@link #replacement} and adds this node to {@code copied}.
		 *
		 * @param copied the copied nodes whose parents have still to be visited
		 * @throws RuntimeException any exception from the original throwable's methods
		 */
		private void copy(@Nonnull Deque<ThrowableNode> copied) {
			SanitisedThrowable result = new SanitisedThrowable(original.getClass().getName(), message, localizedMessage, text);
			StackTraceElement[] frames = original.getStackTrace();
			// a getStackTrace() override can return null or null frames, which setStackTrace() refuses
			if ((frames != null) && (! Arrays.asList(frames).contains(null))) {
				result.setStackTrace(frames);
			}
			replacement = result;
			copied.add(this);
		}

		/**
		 * Sets the cause and suppressed exceptions of this node's copy, when it has one.
		 */
		private void link() {
			SanitisedThrowable result = replacement;
			if (result != null) {
				ThrowableNode nodeCause = cause;
				// a getCause() override can return the throwable itself, which initCause() refuses
				if ((nodeCause != null) && (nodeCause != this)) {
					result.initCause(nodeCause.forwarded());
				}
				for (ThrowableNode nodeSuppressed : suppressed) {
					result.addSuppressed(nodeSuppressed.forwarded());
				}
			}
		}

		/**
		 * Returns the throwable to forward for this node.
		 *
		 * @return the copy, or the original when this node is not copied; never {@code null}
		 */
		private @Nonnull Throwable forwarded() {
			SanitisedThrowable result = replacement;
			return (result == null) ? original : result;
		}
	}
}
