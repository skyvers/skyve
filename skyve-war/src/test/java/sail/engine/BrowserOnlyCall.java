package sail.engine;

import java.util.Map;

import org.skyve.impl.sail.execution.WebDriverExecutor;
import org.skyve.metadata.sail.execution.Executor;
import org.skyve.metadata.sail.execution.SailCall;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * A SAIL call that needs a browser: it takes the executor it is given for a browser's, as a call that drives the page
 * does, so the engine executor reports it as needing the browser.
 */
public class BrowserOnlyCall implements SailCall {
	/**
	 * Takes the executor for a browser's.
	 *
	 * @param parameters the call's parameters; never {@code null}
	 * @param executor the executor; never {@code null}
	 * @return the executor's class name, which it never reaches with the engine executor
	 */
	@Override
	public @Nullable String call(@Nonnull Map<String, String> parameters, @Nonnull Executor executor) {
		WebDriverExecutor<?> browser = (WebDriverExecutor<?>) executor;
		return browser.getClass().getName();
	}
}
