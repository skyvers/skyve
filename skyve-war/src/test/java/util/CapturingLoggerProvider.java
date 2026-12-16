package util;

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
 * The SLF4J provider of skyve-war's tests, found through {@code META-INF/services}, so that a test can read what a
 * class logged and at what level, as skyve-web's tests do with theirs. skyve-war's test classpath has no other
 * provider: without this one SLF4J drops every message. (A test that names a provider of its own by SLF4J's
 * {@code slf4j.provider} property, in a class loader of its own, still gets that one, which the property puts first.)
 *
 * <p>Every logger is disabled, as SLF4J's no-operation provider's are, except the one logger named by an open
 * {@link #capture(String, Executable)}, which records each call it is given, at every level. So the other tests log
 * nothing and take no branch that only logging enables.
 *
 * <p>Threading: one capture at a time, as the logger it names is global: a capture opened while another is open fails.
 * A capture records the named logger's calls from every thread, not only the capturing one, so a test that asserts the
 * exact calls relies on nothing else logging on that logger meanwhile (tests in a fork run one at a time); the
 * recorded calls are guarded by the class's lock.
 */
public final class CapturingLoggerProvider implements SLF4JServiceProvider {
	/** The SLF4J API version this provider is written for. */
	private static final String API_VERSION = "2.0.99";
	/** The calls of the capture that is open, or {@code null} if none is. */
	private static @Nullable List<Logged> captured;
	/** The name of the logger the open capture records, or {@code null} if none is open. */
	private static volatile @Nullable String capturedName;

	/** The loggers made so far, by name. */
	private final Map<String, Logger> loggers = new ConcurrentHashMap<>();
	/** Makes markers. */
	private final IMarkerFactory markerFactory = new BasicMarkerFactory();
	/** Keeps no diagnostic context. */
	private final MDCAdapter mdcAdapter = new NOPMDCAdapter();

	/**
	 * One call of a captured logger.
	 *
	 * @param level the level; never {@code null}
	 * @param message the message, formatted with its arguments
	 * @param throwable the throwable logged with it, or {@code null}
	 */
	public record Logged(@Nonnull Level level, @Nullable String message, @Nullable Throwable throwable) {
		// a value
	}

	/**
	 * Runs an action and returns every call of the named logger meanwhile.
	 *
	 * @param loggerName the logger's name; must not be {@code null}
	 * @param action what logs; must not be {@code null}
	 * @return the calls, in order; never {@code null}
	 * @throws IllegalStateException if a capture is open already
	 * @throws Throwable whatever the action throws
	 */
	public static @Nonnull List<Logged> capture(@Nonnull String loggerName, @Nonnull Executable action) throws Throwable {
		List<Logged> result = new ArrayList<>();
		synchronized (CapturingLoggerProvider.class) {
			String open = capturedName;
			if (open != null) {
				throw new IllegalStateException("A capture of logger " + open + " is open already, so " + loggerName + " cannot be captured too");
			}
			captured = result;
			capturedName = loggerName;
		}
		try {
			action.execute();
		}
		finally {
			synchronized (CapturingLoggerProvider.class) {
				capturedName = null;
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
	 * Keeps a call of a logger if it is being captured.
	 *
	 * @param name the logger's name
	 * @param logged the call; never {@code null}
	 */
	static void keep(@Nullable String name, @Nonnull Logged logged) {
		if (capturing(name)) {
			synchronized (CapturingLoggerProvider.class) {
				if (captured != null) {
					captured.add(logged);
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
	 * A logger that is enabled only while it is captured, and then records each call.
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
			keep(name, new Logged(level, MessageFormatter.basicArrayFormat(messagePattern, arguments), throwable));
		}
	}
}
