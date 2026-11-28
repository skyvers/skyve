package org.skyve.util.logging;

import java.util.Collections;
import java.util.IdentityHashMap;
import java.util.Map;
import java.util.Set;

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
 * suppressed exception, contains a control character. Otherwise the whole graph is
 * forwarded as a copy whose {@code toString()} is the original's, sanitised, whose
 * messages are prefixed with the original class name, and whose stack traces, causes
 * and suppressed exceptions mirror the original's. The copy's {@link Object#getClass()}
 * is a private nested class, so a backend that prints {@code getClass().getName()}
 * (logback, WildFly's JSON formatter) shows that name, followed by the
 * original class name from the message. A backend that prints through
 * {@code toString()} or {@link Throwable#printStackTrace()}, such as WildFly's
 * pattern formatter, shows the original header with only the control characters
 * replaced.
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
		 * <p>If the delegate is location-aware, this method performs the same throwable
		 * normalisation that SLF4J helper classes normally provide before invoking the
		 * lower-level API, then sanitises the selected throwable with
		 * {@link #sanitiseThrowable(Throwable)}. Otherwise it runs {@code fallback},
		 * which uses the matching ordinary {@link Logger} overload.
		 *
		 * <p>Complexity: O(n) time and space where n is the number of logging arguments.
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
			if (delegate instanceof LocationAwareLogger law) {
				Throwable normalisedThrowable = normaliseThrowable(arguments, throwable);
				Object[] normalisedArguments = normaliseArgs(arguments, normalisedThrowable, throwable);
				law.log(marker, CALLER_BOUNDARY_FQCN, level, sanitise(msg), normalisedArguments, sanitiseThrowable(normalisedThrowable));
				return;
			}
			fallback.run();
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
		 * Returns {@code throwable}, or a sanitised copy of its whole graph when the text
		 * of any throwable in it contains a log-injection control character.
		 *
		 * <p>The graph is {@code throwable} and every throwable reachable from it through
		 * {@link Throwable#getCause()} and {@link Throwable#getSuppressed()}. A throwable's
		 * text is its {@link Throwable#getMessage()}, {@link Throwable#getLocalizedMessage()}
		 * and {@link Throwable#toString()}.
		 *
		 * <p>Complexity: O(n) time and space where n is the number of throwables in the
		 * graph. A clean graph allocates only the identity set that guards the walk against
		 * cycles, beyond what the throwables' own accessors allocate.
		 *
		 * @param throwable the throwable to check; may be {@code null}
		 * @return {@code throwable} itself when it is {@code null} or its graph is clean,
		 *         otherwise a {@link SanitisedThrowable} copy of the graph
		 */
		private static @Nullable Throwable sanitiseThrowable(@Nullable Throwable throwable) {
			if ((throwable == null) || (! containsControlCharacter(throwable, Collections.newSetFromMap(new IdentityHashMap<>())))) {
				return throwable;
			}
			return copy(throwable, new IdentityHashMap<>());
		}

		/**
		 * Tests whether the text of {@code throwable}, or of any throwable reachable from it
		 * through causes and suppressed exceptions, contains a log-injection control
		 * character.
		 *
		 * <p>Side effects: adds each throwable visited to {@code visited}.
		 *
		 * @param throwable the throwable to check; must not be {@code null}
		 * @param visited   the throwables already checked, compared by identity; a
		 *                  throwable in it is not checked again, so cycles terminate
		 * @return {@code true} when a control character is found
		 */
		private static boolean containsControlCharacter(@Nonnull Throwable throwable, @Nonnull Set<Throwable> visited) {
			if (! visited.add(throwable)) {
				return false;
			}
			if (containsControlCharacter(throwable.getMessage()) ||
					containsControlCharacter(throwable.getLocalizedMessage()) ||
					containsControlCharacter(throwable.toString())) {
				return true;
			}
			Throwable cause = throwable.getCause();
			if ((cause != null) && containsControlCharacter(cause, visited)) {
				return true;
			}
			for (Throwable suppressed : throwable.getSuppressed()) {
				if (containsControlCharacter(suppressed, visited)) {
					return true;
				}
			}
			return false;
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
		 * Returns the {@link SanitisedThrowable} copy of {@code original}, building it and
		 * the copies of its cause and suppressed exceptions when it is not yet in
		 * {@code copies}.
		 *
		 * <p>Side effects: adds each copy built to {@code copies} before its cause and
		 * suppressed exceptions are copied, so a cycle in the original graph becomes the
		 * same cycle in the copy.
		 *
		 * @param original the throwable to copy; must not be {@code null}
		 * @param copies   the copies built so far, keyed by original identity
		 * @return the copy of {@code original}; never {@code null}
		 */
		private static @Nonnull SanitisedThrowable copy(@Nonnull Throwable original, @Nonnull Map<Throwable, SanitisedThrowable> copies) {
			SanitisedThrowable existing = copies.get(original);
			if (existing != null) {
				return existing;
			}
			// not computeIfAbsent(): the copy must be in the map before its cause and
			// suppressed exceptions are copied, so that a cycle finds it
			SanitisedThrowable result = new SanitisedThrowable(original);
			copies.put(original, result);
			result.setStackTrace(original.getStackTrace());
			Throwable cause = original.getCause();
			if (cause != null) {
				SanitisedThrowable causeCopy = copy(cause, copies);
				// a getCause() override can return the throwable itself, which initCause() refuses
				if (causeCopy != result) {
					result.initCause(causeCopy);
				}
			}
			for (Throwable suppressed : original.getSuppressed()) {
				result.addSuppressed(copy(suppressed, copies));
			}
			return result;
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
	 * stack trace is the original's; the cause and suppressed exceptions are the copies
	 * of the original's.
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
		 * Captures the sanitised text of {@code original}.
		 *
		 * @param original the throwable to stand in for; must not be {@code null}
		 */
		private SanitisedThrowable(@Nonnull Throwable original) {
			String className = original.getClass().getName();
			message = describe(className, original.getMessage());
			localizedMessage = describe(className, original.getLocalizedMessage());
			text = OWASP.sanitiseLog(original.toString());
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
}
