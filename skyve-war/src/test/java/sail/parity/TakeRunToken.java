package sail.parity;

import java.util.concurrent.atomic.AtomicReference;

import org.skyve.sail.call.AbstractSailCall;
import org.skyve.sail.call.SailCallParameters;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The {@code <call/>} of {@code parity-run-token-*.xml}: notes the run token of the browser leg it runs in, so that
 * the leg's audit rows can be normalised by the exact token the leg ran with ({@link AuditNormaliser.Normalisation#RUN_TOKEN}).
 * The harness keeps its run to itself, so the browser leg runs this script first, in the same run as the member; it does
 * nothing on the page, and returns nothing, so the run's variables are as the member would have them.
 *
 * <p>Threading: the token is handed over through a static reference, as the executor makes the call by its class name;
 * {@link AbstractParitySail} takes it on the same thread straight after the leg.
 */
public final class TakeRunToken extends AbstractSailCall {
	/** The token noted, until {@link #take()} takes it. */
	private static final AtomicReference<String> NOTED = new AtomicReference<>();

	/** Makes the call, which takes no parameters. */
	public TakeRunToken() {
		super();
	}

	/**
	 * Takes the token the call noted, leaving none.
	 *
	 * @return the token, or {@code null} if the call has not run since the last take
	 */
	static @Nullable String take() {
		return NOTED.getAndSet(null);
	}

	/**
	 * Notes the run's token.
	 *
	 * @param parameters none
	 * @param context the leg
	 * @return {@code null}: the token is not a new variable
	 */
	@Override
	protected @Nullable String run(@Nonnull SailCallParameters parameters, @Nonnull Context context) {
		NOTED.set(context.runToken());
		return null;
	}
}
