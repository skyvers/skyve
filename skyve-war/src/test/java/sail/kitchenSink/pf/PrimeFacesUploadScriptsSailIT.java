package sail.kitchenSink.pf;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.List;

import org.junit.jupiter.api.Tag;
import org.junit.jupiter.api.Test;
import org.openqa.selenium.JavascriptExecutor;

import com.codeborne.selenide.WebDriverRunner;

import jakarta.annotation.Nonnull;
import util.AbstractPrimeFacesInterpretedSail;
import org.skyve.sail.BrowserConfiguration;
import org.skyve.sail.BrowserConfiguration.Browsers;
import org.skyve.sail.Devices;

/**
 * The scripts of the upload page that only an image or a video upload loads: {@code upload-image.js} (the image editor,
 * with its cropper) and {@code upload-video.js}. Their URLs are versioned with {@code ?v=}, in the name of a JSF
 * resource, so each has to be served with the version in its URL, and an image has to go through the editor.
 * <p>
 * Runs against the server named by {@code -Dsail.baseUrl} (required), headless unless {@code -Dsail.headless=false}.
 */
@Tag("sail")
class PrimeFacesUploadScriptsSailIT extends AbstractPrimeFacesInterpretedSail {
	/**
	 * Gets the upload page of the content widget with the binding arguments[0], and then its script arguments[1]: calls
	 * back with the script's URL, its response's status and whether it has the text arguments[2].
	 */
	private static final String UPLOAD_PAGE_SCRIPT_JS = "var done = arguments[arguments.length - 1], binding = arguments[0], name = arguments[1], text = arguments[2];" +
															"var opener = Array.from(document.querySelectorAll('[onclick*=\"upload.xhtml\"]')).find(function(e) {" +
															"  return e.getAttribute('onclick').indexOf('_n=' + binding + '&') >= 0;});" +
															"if (! opener) {done(['no upload page for ' + binding, 0, false]); return;}" +
															"var url = /'([^']*upload\\.xhtml[^']*)'/.exec(opener.getAttribute('onclick'))[1];" +
															"fetch(url).then(function(r) {return r.text();}).then(function(html) {" +
															"  var page = new DOMParser().parseFromString(html, 'text/html');" +
															"  var script = Array.from(page.querySelectorAll('script[src]')).find(function(s) {return s.getAttribute('src').indexOf(name) >= 0;});" +
															"  if (! script) {done(['no script ' + name, 0, false]); return;}" +
															"  var src = script.getAttribute('src');" +
															"  return fetch(new URL(src, url)).then(function(r) {return r.text().then(function(t) {done([src, r.status, t.indexOf(text) >= 0]);});});" +
															"}).catch(function(e) {done([String(e), 0, false]);});";

	public PrimeFacesUploadScriptsSailIT() {
		super(new BrowserConfiguration()
				.browser(Browsers.chrome)
				.userAgentString(Devices.ipad.userAgentString));
	}

	@Test
	void theImageAndVideoScriptsAreServedVersionedAndAnImageIsUploadedThroughItsEditor() {
		sailString(automation("<login user=\"admin\" password=\"admin\" />" +
								"<testSuccess />" +
								"<navigateEdit module=\"kitchensink\" document=\"UploadFixture\" />"));
		List<Object> image = uploadPageScript("contentImageNone", "upload-image.js", "cropper");
		List<Object> video = uploadPageScript("contentAutoAll", "upload-video.js", "video");
		assertAll(() -> assertServedVersioned(image),
					() -> assertServedVersioned(video));

		// The upload step chooses the file, waits for the image editor's cropper, and presses its Upload button
		sailString(automation("<pushEditContext module=\"kitchensink\" document=\"UploadFixture\" />" +
								"<upload binding=\"contentImageNone\" file=\"sail/files/sail-image.png\" />" +
								"<logout />"));
	}

	private static void assertServedVersioned(@Nonnull List<Object> script) {
		assertAll(() -> assertTrue(String.valueOf(script.get(0)).matches(".*[?&]v=\\d+$"), script::toString),
					() -> assertEquals(Long.valueOf(200), script.get(1), script::toString),
					() -> assertEquals(Boolean.TRUE, script.get(2), script::toString));
	}

	@SuppressWarnings("unchecked")
	private static @Nonnull List<Object> uploadPageScript(@Nonnull String binding, @Nonnull String name, @Nonnull String text) {
		return (List<Object>) ((JavascriptExecutor) WebDriverRunner.getWebDriver()).executeAsyncScript(UPLOAD_PAGE_SCRIPT_JS, binding, name, text);
	}

	private static @Nonnull String automation(@Nonnull String steps) {
		return "<automation uxui=\"tablet\" userAgentType=\"tablet\" testStrategy=\"Assert\" xmlns=\"http://www.skyve.org/xml/sail\">" +
				"<description>Runs part of the upload scripts test in the PrimeFaces tablet UX/UI as admin: signing in and opening a new kitchensink UploadFixture, or uploading an image through the image editor. " +
				"The test checks in the browser that the upload page's image and video scripts are served with a version in their URLs.</description>" +
				"<interaction name=\"Upload scripts\"><description>Does one stage of the upload scripts test: opens the view, or uploads an image and signs out.</description><method>" + steps + "</method></interaction></automation>";
	}
}
