package sail.engine;

import org.skyve.sail.call.AbstractSailCall;
import org.skyve.sail.call.SailCallParameters;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * A SAIL call that needs a browser, as the harness's calls do: it extends {@link AbstractSailCall}, which refuses any
 * executor but a browser's, so the engine executor reports it as needing the browser.
 */
public class BrowserOnlyCall extends AbstractSailCall {
	/**
	 * Takes no parameters.
	 */
	public BrowserOnlyCall() {
		super();
	}

	/**
	 * Returns the browser's title, which it never reaches with the engine executor.
	 *
	 * @param parameters not used
	 * @param context the browser
	 * @return the title
	 */
	@Override
	protected @Nullable String run(@Nonnull SailCallParameters parameters, @Nonnull Context context) {
		return context.driver().getTitle();
	}
}
