package sail.parity;

import java.util.concurrent.atomic.AtomicReference;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import org.openqa.selenium.JavascriptExecutor;
import org.openqa.selenium.WebDriver;
import org.skyve.sail.call.AbstractSailCall;
import org.skyve.sail.call.SailCallParameters;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The {@code <call/>} of {@code parity-issue-token.xml}: reads the agent token that the Issue action has just shown in
 * its message, keeps it in memory for {@link ParityToken}, and takes it off the page at once, so that no later step,
 * trace or evidence can hold it. It returns nothing, so the token never becomes a script variable, and nothing it says
 * (its failure included) quotes the page.
 *
 * <p>Threading: the token is handed over through a static reference, as the executor makes the call by its class name;
 * {@link ParityToken} takes it on the same thread straight after the script.
 */
public final class TakeIssuedToken extends AbstractSailCall {
	/** An agent token as {@code AgentTokens} makes one: {@code skyve_} and 32 random bytes in base 64 URL. */
	static final Pattern TOKEN = Pattern.compile("skyve_[A-Za-z0-9_-]{43}");

	/** Every message the page shows, as text: the growl that shows the token, and any other. */
	private static final String MESSAGES = "return Array.from(document.querySelectorAll('#growl, #pushGrowl, .ui-messages'))" +
											".map(function(e) {return e.textContent;}).join('\\n');";
	/** Takes every message off the page. */
	private static final String CLEAR = "document.querySelectorAll('#growl, #pushGrowl, .ui-messages')" +
										".forEach(function(e) {e.textContent = '';});";

	/** The token read, until {@link #take()} takes it. */
	private static final AtomicReference<String> ISSUED = new AtomicReference<>();

	/** Makes the call, which takes no parameters. */
	public TakeIssuedToken() {
		super();
	}

	/**
	 * Takes the token the call read, leaving none.
	 *
	 * @return the token, or {@code null} if the call has not read one since the last take
	 */
	static @Nullable String take() {
		return ISSUED.getAndSet(null);
	}

	/**
	 * Waits for the Issue action's message to show a token (it comes with the action's response), keeps the token,
	 * then clears the page's messages and leaves the page for the home page.
	 *
	 * @param parameters none
	 * @param context the leg
	 * @return {@code null}: the token is never a variable
	 * @throws AssertionError if the page shows no token, without quoting the page
	 */
	@Override
	protected @Nullable String run(@Nonnull SailCallParameters parameters, @Nonnull Context context) {
		WebDriver driver = context.driver();
		JavascriptExecutor script = (JavascriptExecutor) driver;
		String token;
		try {
			// a condition wait: the message is rendered from the Issue action's ajax response
			token = context.selenide().waitFor("the issued agent token's message", d -> {
				Matcher matcher = TOKEN.matcher(String.valueOf(script.executeScript(MESSAGES)));
				return matcher.find() ? matcher.group() : null;
			});
		}
		catch (@SuppressWarnings("unused") RuntimeException e) {
			// never e itself, nor as the cause: a wait's message can describe the page, and so the token
			throw new AssertionError("The page shows no agent token after Issue: was the token refused?");
		}
		finally {
			script.executeScript(CLEAR);
		}
		ISSUED.set(token);
		driver.get(context.baseUrl());
		return null;
	}
}
