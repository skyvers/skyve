package sail.kitchenSink.pf;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.regex.Pattern;

import org.junit.jupiter.api.Tag;
import org.junit.jupiter.api.Test;
import org.openqa.selenium.JavascriptExecutor;
import org.openqa.selenium.Keys;
import org.openqa.selenium.WebDriver;
import org.openqa.selenium.WebElement;
import org.openqa.selenium.interactions.Actions;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import util.AbstractPrimeFacesInterpretedSail;
import org.skyve.sail.BrowserConfiguration;
import org.skyve.sail.BrowserConfiguration.Browsers;
import org.skyve.sail.Devices;

/**
 * The SAIL recorder's round trip in PrimeFaces (the tablet UX/UI): run a script with recording on, download the
 * recording, and replay it, unedited, through the PrimeFaces executor. The workflows use only the gestures the
 * PrimeFaces recorder maps; one adds checks, notes, a delete and an undo through the recorder's panel.
 * <p>
 * The recording starts in a session that is already signed in, so its script signs in again with
 * {@code password="{var:password}"}, which the test defines.
 * <p>
 * Runs against the server named by {@code -Dsail.baseUrl} (required), whose {@code skyve.json} has
 * {@code sail.recording} on; headless unless {@code -Dsail.headless=false}.
 */
@Tag("sail")
@Tag("recording")
class PrimeFacesRecorderRoundTripSailIT extends AbstractPrimeFacesInterpretedSail {
	private static final String HEAD = "<automation uxui=\"tablet\" userAgentType=\"tablet\" testStrategy=\"Assert\" xmlns=\"http://www.skyve.org/xml/sail\">";
	private static final String TAIL = "</automation>";
	private static final String TO_CONTROL_PANEL = "<navigateMenu module=\"admin\" item=\"DevOps/Control Panel\" /><tabSelect path=\"SAIL\" />";

	/** Signs in and opens the Control Panel's SAIL tab. */
	private static final String SIGN_IN = HEAD +
			"<description>Signs in as admin in the PrimeFaces tablet UX/UI and opens the SAIL tab of the Control Panel, ready for recording to start. The recorder test runs it first. It checks nothing itself.</description>" +
			"<before><login user=\"admin\" password=\"admin\" /></before>" +
			"<interaction name=\"Control Panel\"><description>Opens the Control Panel and selects its SAIL tab.</description><method>" + TO_CONTROL_PANEL + "</method></interaction>" +
			TAIL;
	/** Starts recording: in PrimeFaces, the page loads again with the recorder. */
	private static final String START = HEAD +
			"<description>Opens the SAIL tab of the Control Panel in the PrimeFaces tablet UX/UI and starts the recorder, as a user would. It checks nothing itself.</description>" +
			"<interaction name=\"Start recording\"><description>Opens the SAIL tab of the Control Panel and runs its StartSAILRecording action.</description><method>" + TO_CONTROL_PANEL + "<action name=\"StartSAILRecording\" /></method></interaction>" +
			TAIL;
	private static final String STOP = HEAD +
			"<description>Opens the SAIL tab of the Control Panel in the PrimeFaces tablet UX/UI and stops the recorder, as a user would. It checks nothing itself.</description>" +
			"<interaction name=\"Stop recording\"><description>Opens the SAIL tab of the Control Panel and runs its StopSAILRecording action.</description><method>" + TO_CONTROL_PANEL + "<action name=\"StopSAILRecording\" /></method></interaction>" +
			TAIL;

	/** Contacts: create, find, change and delete (declined, then confirmed), from the PrimeFaces admin suite. */
	private static final String CONTACTS = HEAD +
			"<description>Records and replays the admin Contacts workflow in the PrimeFaces tablet UX/UI, signed in as admin. A contact is created, found, changed and deleted, and the test checks that the recording of those gestures replays unedited.</description>" +
			"<interaction name=\"Contacts: create, find, change and delete\"><description>Creates a contact and saves it, finds it in the Contacts list, changes its mobile number and saves, declines a delete and then confirms one. Checks the saved values and that no row for the contact remains.</description><method>" +
			"<navigateMenu module=\"admin\" item=\"Contacts\" />" +
			"<listGridNew module=\"admin\" document=\"Contact\" />" +
			"<dataEnter binding=\"name\" value=\"SAIL Recorded Contact {run}\" />" +
			"<dataEnter binding=\"email1\" value=\"sail.recorded.{run}@example.com\" />" +
			"<dataEnter binding=\"mobile\" value=\"0400 111 222\" />" +
			"<save />" +
			"<testValue binding=\"name\" value=\"SAIL Recorded Contact {run}\" />" +
			"<ok />" +
			"<testGridRows module=\"admin\" document=\"Contact\" rowContaining=\"SAIL Recorded Contact {run}\" minRows=\"1\" maxRows=\"1\" />" +
			"<listGridZoom module=\"admin\" document=\"Contact\" rowContaining=\"SAIL Recorded Contact {run}\" />" +
			"<dataEnter binding=\"mobile\" value=\"0400 333 444\" />" +
			"<save />" +
			"<testValue binding=\"mobile\" value=\"0400 333 444\" />" +
			"<delete confirm=\"false\" />" +
			"<delete />" +
			"<testGridRows module=\"admin\" document=\"Contact\" rowContaining=\"SAIL Recorded Contact {run}\" maxRows=\"0\" />" +
			"</method></interaction>" +
			TAIL;

	/** What a page has only while its session records: the recorder's script tag, map and state. */
	private static final String RECORDER_TAG = Pattern.quote("<script type=\"text/javascript\" src=\"skyve/sail/recorder-pf-min.js?v=") +
												"[^\"]*" + Pattern.quote("\"></script>");
	private static final String RECORDER_SPANS = "<span id=\"sailRecorder(Map|State)\" hidden=\"hidden\" data-(map|state)=\"[^\"]*\"></span>";

	public PrimeFacesRecorderRoundTripSailIT() {
		super(new BrowserConfiguration()
				.browser(Browsers.chrome)
				.userAgentString(Devices.ipad.userAgentString));
	}

	@Test
	void kitchenSink() {
		String xml = recordWorkflow(() -> sailResource("sail/kitchenSink/pf/pf-recorder-round-trip.xml"));
		assertAll(() -> assertTrue(xml.contains("<automation uxui=\"tablet\" userAgentType=\"tablet\""), xml),
					() -> assertTrue(xml.contains("<navigateMenu module=\"kitchensink\" item=\"Lookup values\"/>"), xml),
					() -> assertTrue(xml.contains("<listGridZoom rowContaining=\"0 SAIL Recorded "), xml),
					() -> assertTrue(xml.contains("<listGridZoom module=\"kitchensink\" query=\"qListGridFixtureVue\" rowContaining=\"0 SAIL Recorded "), xml),
					() -> assertTrue(xml.contains("<listGridZoom module=\"kitchensink\" query=\"qListGridFixtureFaces\" rowContaining=\"0 SAIL Recorded "), xml),
					() -> assertTrue(xml.contains("<dataEnter binding=\"booleanFlag\" value=\"true\"/>"), xml),
					() -> assertTrue(xml.contains("<navigateEdit module=\"kitchensink\" document=\"KitchenSink\"/>"), xml),
					() -> assertTrue(xml.contains("<dataEnter binding=\"combo\" value=\"one\" match=\"code\"/>"), xml),
					() -> assertTrue(xml.contains("<dataEnter binding=\"memo\" value=\"First line&#10;Second line\"/>"), xml),
					() -> assertTrue(xml.contains("<tabSelect path=\"Rows\"/>"), xml),
					() -> assertTrue(xml.contains("<action name=\"RunFromTabButton\"/>"), xml));
		replay(xml);
	}

	/**
	 * Lookups, data grids, uploads, Vue list grid filters, sorting and selection, a data table's selection, a generated
	 * number reused later (a capture), server-side questions, a data grid's selection, a Vue list grid's filters on
	 * dates and times written as the columns show them (each column's converter) and on a variant domain (Contains and Not
	 * Contains), and a map: see pf-recorder-round-trip-more.xml.
	 */
	@Test
	void moreGestures() {
		String xml = recordWorkflow(() -> sailResource("sail/kitchenSink/pf/pf-recorder-round-trip-more.xml"));
		assertContainsAll(xml,
				"<captureValue binding=\"number\" variable=\"number\"/>",
				"<listGridFilter column=\"number\" value=\"{var:number}\" operator=\"equals\"/>",
				"<listGridFilter column=\"number\"/>",
				"<listGridSort column=\"description\" descending=\"true\"/>",
				"<listGridClearFilter/>",
				"<listGridSelect module=\"kitchensink\" query=\"qListGridFixtureVue\" rowContaining=\"0 SAIL lookup ",
				"<listGridSelect module=\"kitchensink\" query=\"qListGridFixtureFaces\" rowContaining=\"0 SAIL lookup ",
				"<lookupDescriptionPick binding=\"lookupDescription\" rowContaining=\"0 SAIL lookup ",
				"<lookupDescriptionAutoComplete binding=\"lookupDescription\" search=\"0 SAIL lookup ",
				"<dataGridNew binding=\"containerGrid\"/>",
				"<dataGridZoom binding=\"containerGrid\"",
				"<dataGridRemove binding=\"inlineGrid\"",
				"<dataGridMove binding=\"rows\" rowContaining=\"Second ",
				"<upload action=\"ActionsUpload\" file=\"sail/files/sail-refused.txt\" testSuccess=\"false\"/>",
				"<upload binding=\"contentLink\" file=\"sail/files/sail-upload.txt\"/>",
				"text=\"Run From Row\" confirm=\"false\"/>",
				"<action name=\"AskYesNo\" confirm=\"false\"/>",
				"<navigateMap module=\"kitchensink\" document=\"ListAttributes\" geometryBinding=\"geometry\"/>",
				"<dataGridSelect binding=\"rows\" rowContaining=\"SAIL selectable ",
				"<listGridFilter module=\"kitchensink\" query=\"qListGridFixtureFacesAttributes\" column=\"text\" value=\"",
				"<listGridFilter module=\"kitchensink\" query=\"qListGridFixtureFacesAttributes\" column=\"constantEnum\" value=\"Two (2)!\" operator=\"equals\"/>",
				"<listGridFilter module=\"kitchensink\" query=\"qListGridFixtureFacesAttributes\" column=\"booleanFlag\" value=\"true\" operator=\"equals\"/>",
				"<listGridFilter module=\"kitchensink\" query=\"qListGridFixtureFacesAttributes\" column=\"date\" value=\"15-Jun-2021\" operator=\"equals\"/>",
				"<listGridSort module=\"kitchensink\" query=\"qListGridFixtureFacesAttributes\" column=\"text\" descending=\"true\"/>",
				"<listGridFilter module=\"kitchensink\" query=\"qListGridFixtureFacesAttributes\" column=\"booleanFlag\"/>",
				"<listGridSort module=\"kitchensink\" query=\"qListGridFixtureFacesAttributes\" column=\"text\"/>",
				"<listGridClearFilter module=\"kitchensink\" query=\"qListGridFixtureFacesAttributes\"/>",
				"<listGridFilter module=\"kitchensink\" query=\"qListGridFixtureVueAttributes\" column=\"date\" value=\"15-Jun-2021\" operator=\"equals\"/>",
				"<listGridFilter module=\"kitchensink\" query=\"qListGridFixtureVueAttributes\" column=\"monthFirstDate\" value=\"05/06/2026\" operator=\"equals\"/>",
				"<listGridFilter module=\"kitchensink\" query=\"qListGridFixtureVueAttributes\" column=\"twelveHourDateTime\" value=\"05/07/2026 02:47 PM\" operator=\"lessThan\"/>",
				"<listGridFilter module=\"kitchensink\" query=\"qListGridFixtureVueAttributes\" column=\"monthNameTimestamp\" value=\"May-07-2026 02:47:25 PM\" operator=\"lessThan\"/>",
				"<listGridFilter module=\"kitchensink\" query=\"qListGridFixtureVueAttributes\" column=\"time\" value=\"10:00\" operator=\"equals\"/>",
				"<listGridFilter module=\"kitchensink\" query=\"qListGridFixtureVueAttributes\" column=\"dateTimeAsDate\" value=\"12/31/2099\" operator=\"lessThan\"/>",
				"<listGridFilter module=\"kitchensink\" query=\"qListGridFixtureVueAttributes\" column=\"variantDomain\" value=\"wo (2)\"/>",
				"<listGridFilter module=\"kitchensink\" query=\"qListGridFixtureVueAttributes\" column=\"variantDomain\" value=\"Three\" operator=\"notEquals\"/>");
		replay(xml);
	}

	/**
	 * New windows, Back and Reload: see pf-recorder-round-trip-windows.xml. The links that open a new window are
	 * navigateLink window="new", a window opened by its URL navigateLink href, each new window's first page the push of
	 * its context, a step back in the window that opened one closeWindow (once for each window it closes), and Back and
	 * Reload navigateBack and refresh, each with the push of the context of the page they load.
	 */
	@Test
	void windows() {
		String xml = recordWorkflow(() -> sailResource("sail/kitchenSink/pf/pf-recorder-round-trip-windows.xml"));
		assertContainsAll(xml,
				"<navigateLink text=\"Open a new lookup value in a new window\" window=\"new\"/>",
				"<pushEditContext module=\"kitchensink\" document=\"LookupDescription\"/>",
				"<navigateLink href=\"?a=e&amp;m=kitchensink&amp;d=ListGridFixture\" window=\"new\"/>",
				"<pushEditContext module=\"kitchensink\" document=\"ListGridFixture\"/>",
				"<closeWindow/>",
				"<navigateLink text=\"Open a PDF in a new window\" window=\"new\"/>",
				"<navigateBack/>",
				"<refresh/>");
		assertEquals(3, xml.split("<closeWindow/>", -1).length - 1, "two windows closed together, then the PDF's: " + xml);
		replay(xml);
	}

	/**
	 * Data entry and Vue list grid filters on dates, times and numbers whose converters are not the defaults (the
	 * Converters Fixtures list): a month name date, a month first 12 hour date time, a month name timestamp with
	 * seconds, a 12 hour time, dollars, two percentages (one over 1000%) and a decimal with no converter (greaterThan).
	 * Each value is written as the field or column shows it, so that the recording replays unedited: see
	 * pf-recorder-round-trip-converters.xml.
	 */
	@Test
	void converters() {
		String xml = recordWorkflow(() -> sailResource("sail/kitchenSink/pf/pf-recorder-round-trip-converters.xml"));
		assertContainsAll(xml,
				"<navigateMenu module=\"kitchensink\" item=\"Converters Fixtures\"/>",
				"<dataEnter binding=\"mmmDdYyyy\" value=\"Jun-05-2026\"/>",
				"<dataEnter binding=\"mmDdYyyyHhMi\" value=\"06/05/2026 02:47 PM\"/>",
				"<dataEnter binding=\"ddMmmYyyyHhMiSs\" value=\"25-Dec-2026 12:00:59 AM\"/>",
				"<dataEnter binding=\"hhMi\" value=\"12:00 PM\"/>",
				"<dataEnter binding=\"decimal2DollarsAndCents\" value=\"1,234.56\"/>",
				"<dataEnter binding=\"decimal5TwoDecimalPlacesPercentage\" value=\"1,234.50%\"/>",
				"<dataEnter binding=\"simplePercentage\" value=\"-5%\"/>",
				"<dataEnter binding=\"plainDecimal2\" value=\"1234.56\"/>",
				"<listGridFilter column=\"mmmDdYyyy\" value=\"Jun-05-2026\" operator=\"equals\"/>",
				"<listGridFilter column=\"mmDdYyyyHhMi\" value=\"06/05/2026 02:47 PM\" operator=\"equals\"/>",
				"<listGridFilter column=\"ddMmmYyyyHhMiSs\" value=\"25-Dec-2026 12:00:59 AM\" operator=\"equals\"/>",
				"<listGridFilter column=\"hhMi\" value=\"12:00 PM\" operator=\"equals\"/>",
				"<listGridFilter column=\"decimal2DollarsAndCents\" value=\"1,234.56\" operator=\"equals\"/>",
				"<listGridFilter column=\"decimal5TwoDecimalPlacesPercentage\" value=\"1,234.50%\" operator=\"equals\"/>",
				"<listGridFilter column=\"simplePercentage\" value=\"0%\" operator=\"lessThan\"/>",
				"<listGridFilter column=\"plainDecimal2\" value=\"1000.5\" operator=\"greaterThan\"/>");
		replay(xml);
	}

	@Test
	void adminContacts() {
		String xml = recordWorkflow(() -> sailString(CONTACTS));
		assertAll(() -> assertTrue(xml.contains("<listGridNew/>"), xml),
					() -> assertTrue(xml.contains("<listGridZoom rowContaining=\"SAIL Recorded Contact "), xml),
					() -> assertTrue(xml.contains("<delete confirm=\"false\"/>"), xml),
					() -> assertTrue(xml.contains("<delete/>"), xml));
		replay(xml);
	}

	/**
	 * Checks, notes, a delete and an undo through the recorder's panel, with real gestures: a Check mode click on a
	 * field's validation error and on a list row, an alt-click on a field and on a row, two notes, the delete of one note
	 * and the undo of one check, then Stop in the panel. The checks must be in the script and pass when it is replayed.
	 */
	@Test
	void checksThroughThePanel() {
		// one value across the scripts below ({run} differs in each), that sorts first in the list's first page of rows
		String value = "0 SAIL checked " + Long.toString(System.currentTimeMillis(), 36);
		sailString(SIGN_IN);
		sailString(START);
		awaitRecorder();

		sailString(HEAD + "<description>Part of the recorder test of checks made through the recorder's panel, in the PrimeFaces tablet UX/UI. Starts a new lookup value and tries to save it with no description, which the form refuses.</description>" +
					"<interaction name=\"New lookup value\"><description>Opens the Lookup values list, starts a new lookup value, saves it with nothing entered, and checks that the save fails.</description><method>" +
					"<navigateMenu module=\"kitchensink\" item=\"Lookup values\" />" +
					"<listGridNew module=\"kitchensink\" document=\"LookupDescription\" />" +
					"<save testSuccess=\"false\" />" +
					"<testFailure />" +
					"</method></interaction>" + TAIL);
		awaitRecorder();
		panel("check");
		click(field("description"), false);
		awaitRecorder();
		new Actions(driver()).sendKeys(Keys.ESCAPE).perform();
		assertNotEquals(Boolean.TRUE, js("return SKYVE.SailRecorder.checking();"), "Esc leaves Check mode");

		sailString(HEAD + "<description>Part of the recorder test of checks made through the recorder's panel, in the PrimeFaces tablet UX/UI. Enters a lookup value's description and saves it.</description>" +
					"<interaction name=\"Lookup value\"><description>Enters a description for the lookup value and saves it.</description><method>" +
					"<pushEditContext module=\"kitchensink\" document=\"LookupDescription\" />" +
					"<dataEnter binding=\"description\" value=\"" + value + "\" />" +
					"<save />" +
					"</method></interaction>" + TAIL);
		awaitRecorder();
		click(field("description"), true);
		awaitRecorder();
		sailString(HEAD + "<description>Part of the recorder test of checks made through the recorder's panel, in the PrimeFaces tablet UX/UI. Returns from the lookup value to its list.</description>" +
					"<interaction name=\"Back to the list\"><description>Closes the lookup value to go back to its list.</description><method>" +
					"<pushListContext module=\"kitchensink\" document=\"LookupDescription\" />" +
					"<pushEditContext module=\"kitchensink\" document=\"LookupDescription\" />" +
					"<ok />" +
					"</method></interaction>" + TAIL);
		awaitRecorder();

		panel("check");
		click(row(value), false);
		awaitRecorder();
		new Actions(driver()).sendKeys(Keys.ESCAPE).perform();

		note("A note from the panel");
		note("Delete me");
		panel("expand");
		selenium.waitFor(d -> Boolean.TRUE.equals(js("return Array.prototype.some.call(document.getElementById('skyve-sail-recorder').shadowRoot.querySelectorAll('.entry'), " +
														"function (e) { return e.textContent.indexOf('Delete me') >= 0; });")) ? Boolean.TRUE : null);
		click(element("var found = null; Array.prototype.forEach.call(document.getElementById('skyve-sail-recorder').shadowRoot.querySelectorAll('.entry'), " +
						"function (e) { if (e.textContent.indexOf('Delete me') >= 0) { found = e.querySelector('button[data-act=delete]'); } }); return found;"), false);
		awaitPanel();
		click(row(value), true);
		awaitRecorder();
		panel("undo");
		awaitPanel();
		panel("collapse");
		// leave no lookup value behind
		sailString(HEAD + "<description>Part of the recorder test of checks made through the recorder's panel, in the PrimeFaces tablet UX/UI. Deletes the lookup value that the test made, so that none is left behind.</description>" +
					"<interaction name=\"Delete the lookup value\"><description>Opens the lookup value from its list and deletes it.</description><method>" +
					"<pushListContext module=\"kitchensink\" document=\"LookupDescription\" />" +
					"<listGridZoom module=\"kitchensink\" document=\"LookupDescription\" rowContaining=\"" + value + "\" />" +
					"<delete />" +
					"</method></interaction>" + TAIL);
		awaitRecorder();

		panel("stop");
		selenium.waitFor(d -> Boolean.TRUE.equals(js("return !SKYVE.SailRecorder.active() && !SKYVE.SailRecorder.busy();")) ? Boolean.TRUE : null);
		assertEquals(Boolean.TRUE, js("return !document.getElementById('skyve-sail-recorder').shadowRoot.querySelector('.bar [data-act=download]').hidden;"),
					"Stop offers the download");

		String xml = fetch("sailrecording?format=xml");
		selenium.trace("Recorded:\n" + xml);
		assertAll(() -> assertTrue(xml.contains("<save testSuccess=\"false\"/>"), xml),
					() -> assertTrue(xml.contains("<testMessage contains=\""), xml),
					() -> assertTrue(xml.contains("<testValue binding=\"description\" value=\"0 SAIL checked "), xml),
					() -> assertTrue(xml.contains("<testGridRows rowContaining=\"0 SAIL checked "), xml),
					() -> assertEquals(1, xml.split("<testGridRows ", -1).length - 1, "the undone check is gone: " + xml),
					() -> assertTrue(xml.contains("A note from the panel"), xml),
					() -> assertFalse(xml.contains("Delete me"), xml),
					() -> assertFalse(xml.contains("unmapped"), xml),
					() -> assertFalse(xml.contains("unconfirmed"), xml));
		replay(xml);
	}

	/**
	 * Signing out while recording asks first: Keep recording stays on the page and records on; Stop and download stops
	 * the recording and leaves its script to download.
	 */
	@Test
	void signOutWarns() {
		sailString(SIGN_IN);
		sailString(START);
		awaitRecorder();
		String signOut = "var a = Array.prototype.find.call(document.querySelectorAll('a[href]'), function (e) {" +
							"return /(^|\\/)loggedOut$/.test(new URL(e.href, location.href).pathname); }); if (a) { a.click(); } return !!a;";
		String warningOpen = "return document.getElementById('skyve-sail-recorder').shadowRoot.querySelector('.warning').classList.contains('open');";
		assertEquals(Boolean.TRUE, js(signOut), "the page has a sign out link");
		assertEquals(Boolean.TRUE, js(warningOpen), "signing out warns");
		panel("keep");
		assertNotEquals(Boolean.TRUE, js(warningOpen), "Keep recording closes the warning");
		assertEquals(Boolean.TRUE, js("return SKYVE.SailRecorder.active() && (location.pathname.indexOf('loggedOut') < 0);"), "still recording on the page");

		js(signOut);
		panel("stop-download");
		selenium.waitFor(d -> Boolean.TRUE.equals(js("return !SKYVE.SailRecorder.active() && !SKYVE.SailRecorder.busy();")) ? Boolean.TRUE : null);
		String xml = fetch("sailrecording?format=xml");
		assertTrue(xml.startsWith("<?xml") && xml.contains("<login user=\"admin\" password=\"{var:password}\"/>"), xml);
	}

	/**
	 * A page of a session that is not recording has no trace of the recorder: an edit page before recording starts and
	 * after it stops is the page while it records without the recorder's script tag, map and state.
	 */
	@Test
	void pagesAreUnchangedUnlessRecording() {
		sailString(SIGN_IN);
		String before = page();
		sailString(START);
		awaitRecorder();
		String during = page();
		sailString(STOP);
		String after = page();
		assertAll(() -> assertFalse(before.contains("sail/recorder") || before.contains("sailRecorder") || before.contains("xmlns:c"), before),
					() -> assertTrue(Pattern.compile(RECORDER_TAG).matcher(during).find(), during),
					() -> assertTrue(Pattern.compile(RECORDER_SPANS).matcher(during).find(), during),
					() -> assertEquals(before, during.replaceAll(RECORDER_TAG, "").replaceAll(RECORDER_SPANS, "")),
					() -> assertEquals(before, after));
	}

	/**
	 * Signs in, starts recording in the Control Panel, runs the workflow, stops recording and returns the script.
	 */
	private @Nonnull String recordWorkflow(@Nonnull Runnable workflow) {
		sailString(SIGN_IN);
		sailString(START);
		awaitRecorder();
		workflow.run();
		awaitRecorder();
		sailString(STOP);
		String xml = fetch("sailrecording?format=xml");
		selenium.trace("Recorded:\n" + xml);
		assertAll(() -> assertTrue(xml.startsWith("<?xml"), xml),
					() -> assertTrue(xml.contains("<login user=\"admin\" password=\"{var:password}\"/>"), xml),
					() -> assertFalse(xml.contains("unmapped"), xml),
					() -> assertFalse(xml.contains("unconfirmed"), xml),
					() -> assertFalse(xml.contains("StopSAILRecording"), xml),
					() -> assertFalse(xml.contains("item=\"DevOps/Control Panel\""), xml));
		return xml;
	}

	/** Asserts that the script has each of the texts, reporting every one it lacks. */
	private static void assertContainsAll(@Nonnull String xml, @Nonnull String... expected) {
		assertAll(java.util.Arrays.stream(expected).map(text -> (org.junit.jupiter.api.function.Executable) () -> assertTrue(xml.contains(text), "no " + text + " in " + xml)));
	}

	private void replay(@Nonnull String xml) {
		variable("password", "admin");
		sailString(xml);
	}

	/**
	 * Waits for the recorder that each recording page loads to start and to have sent every step so far.
	 */
	private void awaitRecorder() {
		selenium.waitFor(d -> Boolean.TRUE.equals(((JavascriptExecutor) d).executeScript(
				"return !!(window.SKYVE && SKYVE.SailRecorder && SKYVE.SailRecorder.ready());")) ? Boolean.TRUE : null);
	}

	/**
	 * Waits for the panel's requests (a delete, an undo, the script it shows) to return.
	 */
	private void awaitPanel() {
		selenium.waitFor(d -> Boolean.TRUE.equals(((JavascriptExecutor) d).executeScript(
				"return !!(window.SKYVE && SKYVE.SailRecorder && !SKYVE.SailRecorder.busy());")) ? Boolean.TRUE : null);
	}

	private void panel(@Nonnull String act) {
		WebElement button = element("var root = document.getElementById('skyve-sail-recorder').shadowRoot;" +
									"return root.querySelector('.bar [data-act=\"" + act + "\"]') || root.querySelector('.drawer [data-act=\"" + act + "\"]') ||" +
									"root.querySelector('.warning [data-act=\"" + act + "\"]');");
		click(button, false);
		awaitPanel();
	}

	private void note(@Nonnull String text) {
		panel("note");
		WebElement input = element("return document.getElementById('skyve-sail-recorder').shadowRoot.querySelector('[data-act=note-text]');");
		input.sendKeys(text + Keys.ENTER);
		awaitRecorder();
	}

	private void click(@Nonnull WebElement element, boolean alt) {
		((JavascriptExecutor) driver()).executeScript("arguments[0].scrollIntoView({block: 'center'});", element);
		Actions actions = new Actions(driver());
		if (alt) {
			actions.keyDown(Keys.ALT).moveToElement(element).click().keyUp(Keys.ALT).perform();
		}
		else {
			actions.moveToElement(element).click().perform();
		}
	}

	/**
	 * The input of a field, found through the page's client-id map.
	 */
	private @Nonnull WebElement field(@Nonnull String binding) {
		return element("var m = document.getElementById('sailRecorderMap'); if (! m) return null; var ids = JSON.parse(m.getAttribute('data-map')).ids;" +
						"for (var id in ids) { if ((ids[id].binding === '" + binding + "') && ! ids[id].step) { var e = document.getElementById(id);" +
						"if (e) { return (e.matches('input, textarea') ? e : e.querySelector('input:not([type=hidden]), textarea')) || e; } } }" +
						"return null;");
	}

	/**
	 * The first cell of the first list row that shows the text.
	 */
	private @Nonnull WebElement row(@Nonnull String text) {
		return element("var rows = document.querySelectorAll('tbody.p-datatable-tbody > tr, tbody.ui-datatable-data > tr');" +
						"for (var i = 0; i < rows.length; i++) { var cells = rows[i].querySelectorAll('td');" +
						"for (var c = 0; c < cells.length; c++) { if ((cells[c].textContent || '').indexOf('" + text + "') >= 0) { return cells[c]; } } }" +
						"return null;");
	}

	private @Nonnull WebElement element(@Nonnull String script) {
		return selenium.waitFor(d -> (((JavascriptExecutor) d).executeScript(script) instanceof WebElement element) ? element : null);
	}

	private @Nullable Object js(@Nonnull String script) {
		return ((JavascriptExecutor) driver()).executeScript(script);
	}

	private @Nonnull WebDriver driver() {
		return selenium.waitFor(d -> d);
	}

	/**
	 * Returns the kitchen sink's edit page, as the server renders it for this session, without what changes on every
	 * render: the Faces view state, the CSRF tokens and the conversation's id in the content upload URLs.
	 */
	private @Nonnull String page() {
		String html = fetch("?a=e&m=kitchensink&d=KitchenSink");
		// each <input> tag (a linear match), with the value of a view state or token input emptied
		java.util.regex.Matcher inputs = INPUT_TAG.matcher(html);
		StringBuilder result = new StringBuilder(html.length());
		while (inputs.find()) {
			String input = inputs.group();
			if (input.contains("ViewState") || input.contains("name=\"_csrf\"") || input.contains("name=\"uxuicsrf\"") ||
					input.contains("name=\"csrfToken\"")) {
				input = INPUT_VALUE.matcher(input).replaceAll("value=\"\"");
			}
			inputs.appendReplacement(result, java.util.regex.Matcher.quoteReplacement(input));
		}
		inputs.appendTail(result);
		return CONVERSATION_ID.matcher(result).replaceAll("_c=");
	}

	private static final Pattern INPUT_TAG = Pattern.compile("<input[^>]*>");
	private static final Pattern INPUT_VALUE = Pattern.compile("value=\"[^\"]*\"");
	private static final Pattern CONVERSATION_ID = Pattern.compile("_c=[0-9a-f-]+");

	private @Nonnull String fetch(@Nonnull String relativeUrl) {
		String url = selenium.getBaseUrl() + relativeUrl;
		Object result = selenium.waitFor(d -> ((JavascriptExecutor) d).executeAsyncScript(
				"var done = arguments[arguments.length - 1];" +
				"fetch(arguments[0], {credentials: 'same-origin'}).then(function (r) { return r.text(); })" +
				".then(done, function (e) { done('fetch failed: ' + e); });", url));
		return String.valueOf(result);
	}
}
