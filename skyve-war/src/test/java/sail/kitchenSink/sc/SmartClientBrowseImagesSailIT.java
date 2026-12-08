package sail.kitchenSink.sc;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.List;
import java.util.Set;

import org.junit.jupiter.api.Tag;
import org.junit.jupiter.api.Test;
import org.openqa.selenium.JavascriptExecutor;
import org.openqa.selenium.WebDriver;
import org.openqa.selenium.WebElement;

import com.codeborne.selenide.WebDriverRunner;

import jakarta.annotation.Nonnull;
import util.AbstractSmartClientInterpretedSail;
import org.skyve.sail.BrowserConfiguration;
import org.skyve.sail.BrowserConfiguration.Browsers;

/**
 * The image browser that SmartClient's HTML editor (CKEditor) opens in a window of its own
 * ({@code pages/htmlEdit/browseImages.jsp}): it loads SmartClient and its skin, shows the image in a tile, and a click
 * on the tile hands CKEditor the image's URL and closes the window.
 * <p>
 * The window is opened as CKEditor opens it, with the number of the function to call back, and the opener's CKEditor is
 * a stand-in that records the call: its own dialogs are CKEditor's, not Skyve's.
 * <p>
 * Runs against the server named by {@code -Dsail.baseUrl} (required), headless unless {@code -Dsail.headless=false}.
 */
@Tag("sail")
class SmartClientBrowseImagesSailIT extends AbstractSmartClientInterpretedSail {
	public SmartClientBrowseImagesSailIT() {
		super(new BrowserConfiguration().browser(Browsers.chrome));
	}

	@Test
	void aPickedImageIsHandedToTheEditor() {
		sailString(automation("<login user=\"admin\" password=\"admin\" /><switchMode />" +
								"<navigateEdit module=\"kitchensink\" document=\"KitchenSink\" />"));
		WebDriver driver = WebDriverRunner.getWebDriver();
		String view = driver.getWindowHandle();
		Set<String> before = driver.getWindowHandles();
		js("window.CKEDITOR = {tools: {callFunction: function(number, url) {window.sailPicked = [number, url];}}};" +
			"window.open('pages/htmlEdit/browseImages.jsp?_doc=kitchensink.KitchenSink&_id=1&CKEditorFuncNum=7');");
		// Wait for the window to open
		String window = selenium.waitFor("the image browser's window to open",
											d -> d.getWindowHandles().stream().filter(h -> ! before.contains(h)).findFirst().orElse(null));
		driver.switchTo().window(window);
		try {
			// Wait for the tile grid to draw the image and for the browser to load it
			WebElement image = selenium.waitFor("the image to show in a tile",
													d -> (WebElement) js("return Array.from(document.images).find(function(i) {" +
																			"return /\\/images\\/skyve\\.png$/.test(i.src) && i.complete && (i.naturalWidth > 0);}) || null;"));
			Object skin = js("return (window.isc && isc.currentSkin) ? isc.currentSkin.name : null;");
			@SuppressWarnings("unchecked")
			List<String> styles = (List<String>) js("return Array.from(document.styleSheets).map(function(s) {return s.href;});");
			// every script and stylesheet the page asks for
			@SuppressWarnings("unchecked")
			List<String> failed = (List<String>) js("return performance.getEntriesByType('resource')" +
														".filter(function(r) {return r.responseStatus >= 400;})" +
														".map(function(r) {return r.responseStatus + ' ' + r.name;});");
			assertAll(() -> assertEquals("Tahoe", skin),
						() -> assertEquals(List.of(), failed),
						() -> assertTrue(styles.stream().anyMatch(s -> (s != null) && s.matches(".*/skyve/css/basic-min\\.css\\?v=\\d+")), styles::toString));

			image.click();
			// Wait for the pick to close the window
			selenium.waitFor("the image browser's window to close", d -> d.getWindowHandles().contains(window) ? null : Boolean.TRUE);
		}
		finally {
			driver.switchTo().window(view);
		}
		assertEquals(List.of(Long.valueOf(7), "images/skyve.png"), js("return window.sailPicked || null;"));
		js("window.CKEDITOR = null;");
		sailString(automation("<logout />"));
	}

	private static Object js(@Nonnull String script) {
		return ((JavascriptExecutor) WebDriverRunner.getWebDriver()).executeScript(script);
	}

	private static @Nonnull String automation(@Nonnull String steps) {
		return "<automation uxui=\"desktop\" userAgentType=\"desktop\" testStrategy=\"Assert\" xmlns=\"http://www.skyve.org/xml/sail\">" +
				"<description>Runs part of the image browser test in SmartClient as admin: signing in and opening a new kitchensink KitchenSink, whose HTML editor opens the image browser, or signing out. " +
				"The test checks in the browser that the image browser shows its image and hands a picked one to the editor.</description>" +
				"<interaction name=\"Image browser\"><description>Does one stage of the image browser test: opens the view, or signs out.</description><method>" + steps + "</method></interaction></automation>";
	}
}
