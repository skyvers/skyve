package sail.cockpit;

import org.openqa.selenium.By;
import org.openqa.selenium.NoSuchElementException;
import org.openqa.selenium.WebElement;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import org.skyve.sail.call.AbstractSailCall;
import org.skyve.sail.call.SailCallParameters;

/**
 * Types text into an element of the page that is not a Skyve widget, such as a box of the cockpit's panel, as a
 * keyboard does: trusted key events, one character at a time, so that the page's own key and input handlers run as they
 * do for a user. An element that has the focus keeps its caret and selection, so selected text is replaced; one that
 * has not is focused first, with the caret at the end.
 * <ul>
 * <li>{@code selector}: a CSS selector; the first displayed element it finds takes the text (required)</li>
 * <li>{@code text}: the text to type, as given, spaces included (required)</li>
 * </ul>
 * No variable. Needs nothing but WebDriver, which every browser has. A step before it waits for the element: this call
 * does not wait.
 */
public final class TypeText extends AbstractSailCall {
	private static final String SELECTOR = "selector";
	private static final String TEXT = "text";

	/** Takes selector and text. */
	public TypeText() {
		super(SELECTOR, TEXT);
	}

	@Override
	protected @Nullable String run(@Nonnull SailCallParameters parameters, @Nonnull Context context) {
		String selector = parameters.required(SELECTOR);
		String text = parameters.required(TEXT);
		WebElement element = context.driver()
										.findElements(By.cssSelector(selector))
										.stream()
										.filter(WebElement::isDisplayed)
										.findFirst()
										.orElseThrow(() -> new NoSuchElementException("TypeText found no displayed element for " + selector));
		element.sendKeys(text);
		return null;
	}
}
