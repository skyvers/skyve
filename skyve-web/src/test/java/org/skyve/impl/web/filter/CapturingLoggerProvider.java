package org.skyve.impl.web.filter;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.concurrent.ConcurrentHashMap;

import org.junit.jupiter.api.function.Executable;
import org.slf4j.ILoggerFactory;
import org.slf4j.IMarkerFactory;
import org.slf4j.Logger;
import org.slf4j.Marker;
import org.slf4j.event.Level;
import org.slf4j.helpers.BasicMarkerFactory;
import org.slf4j.helpers.LegacyAbstractLogger;
import org.slf4j.helpers.MessageFormatter;
import org.slf4j.helpers.NOPMDCAdapter;
import org.slf4j.spi.MDCAdapter;
import org.slf4j.spi.SLF4JServiceProvider;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The SLF4J provider of skyve-web's tests, found through {@code META-INF/services}, so that a test can read what a
 * class logged. skyve-web's test classpath has no other provider: without this one SLF4J drops every message.
 *
 * <p>Every logger is disabled, as SLF4J's no-operation provider's are, except the one logger named by an open
 * {@link #capture(String, Executable)}, which records each message it is given, formatted with its arguments. So the
 * other tests log nothing and take no branch that only logging enables.
 *
 * <p>Threading: one capture at a time, as the logger it names is global; the recorded messages are guarded by the
 * class's lock.
 */
public final class CapturingLoggerProvider implements SLF4JServiceProvider {
	/** The SLF4J API version this provider is written for. */
	private static final String API_VERSION = "2.0.99";
	/** The messages of the capture that is open, or {@code null} if none is. */
	private static @Nullable List<String> captured;
	/** The name of the logger the open capture records, or {@code null} if none is open. */
	private static volatile @Nullable String capturedName;

	/** The loggers made so far, by name. */
	private final Map<String, Logger> loggers = new ConcurrentHashMap<>();
	/** Makes markers. */
	private final IMarkerFactory markerFactory = new BasicMarkerFactory();
	/** Keeps no diagnostic context. */
	private final MDCAdapter mdcAdapter = new NOPMDCAdapter();

	/**
	 * Runs an action and returns every message the named logger was given meanwhile.
	 *
	 * @param loggerName the logger's name; must not be {@code null}
	 * @param action what logs; must not be {@code null}
	 * @return the messages, formatted, in order; never {@code null}
	 * @throws Throwable whatever the action throws
	 */
	public static @Nonnull List<String> capture(@Nonnull String loggerName, @Nonnull Executable action) throws Throwable {
		List<String> result = new ArrayList<>();
		synchronized (CapturingLoggerProvider.class) {
			captured = result;
		}
		capturedName = loggerName;
		try {
			action.execute();
		}
		finally {
			capturedName = null;
			synchronized (CapturingLoggerProvider.class) {
				captured = null;
			}
		}
		synchronized (CapturingLoggerProvider.class) {
			return new ArrayList<>(result);
		}
	}

	/**
	 * Returns whether a logger is being captured.
	 *
	 * @param name the logger's name
	 * @return {@code true} if a capture of that logger is open
	 */
	static boolean capturing(@Nullable String name) {
		return (name != null) && name.equals(capturedName);
	}

	/**
	 * Keeps a message of a logger if it is being captured.
	 *
	 * @param name the logger's name
	 * @param message the formatted message
	 */
	static void keep(@Nullable String name, @Nullable String message) {
		if (capturing(name)) {
			synchronized (CapturingLoggerProvider.class) {
				if (captured != null) {
					captured.add(message);
				}
			}
		}
	}

	@Override
	public ILoggerFactory getLoggerFactory() {
		return name -> loggers.computeIfAbsent(name, CapturingLogger::new);
	}

	@Override
	public IMarkerFactory getMarkerFactory() {
		return markerFactory;
	}

	@Override
	public MDCAdapter getMDCAdapter() {
		return mdcAdapter;
	}

	@Override
	public String getRequestedApiVersion() {
		return API_VERSION;
	}

	@Override
	public void initialize() {
		// nothing to set up
	}

	/**
	 * A logger that is enabled only while it is captured, and then records each message.
	 */
	private static final class CapturingLogger extends LegacyAbstractLogger {
		/** The logger's serial form. */
		private static final long serialVersionUID = 1L;

		/**
		 * Creates a logger.
		 *
		 * @param name the logger's name
		 */
		CapturingLogger(String name) {
			this.name = name;
		}

		@Override
		public boolean isTraceEnabled() {
			return capturing(name);
		}

		@Override
		public boolean isDebugEnabled() {
			return capturing(name);
		}

		@Override
		public boolean isInfoEnabled() {
			return capturing(name);
		}

		@Override
		public boolean isWarnEnabled() {
			return capturing(name);
		}

		@Override
		public boolean isErrorEnabled() {
			return capturing(name);
		}

		@Override
		protected String getFullyQualifiedCallerName() {
			return null;
		}

		@Override
		protected void handleNormalizedLoggingCall(Level level, Marker marker, String messagePattern, Object[] arguments, Throwable throwable) {
			keep(name, MessageFormatter.basicArrayFormat(messagePattern, arguments));
		}
	}
}
