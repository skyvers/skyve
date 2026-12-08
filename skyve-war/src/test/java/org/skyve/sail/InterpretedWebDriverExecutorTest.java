package org.skyve.sail;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyBoolean;
import static org.mockito.ArgumentMatchers.anyLong;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.contains;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.ArgumentMatchers.isNull;
import static org.mockito.ArgumentMatchers.startsWith;
import static org.mockito.Mockito.CALLS_REAL_METHODS;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.doCallRealMethod;
import static org.mockito.Mockito.doNothing;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.inOrder;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;
import static org.mockito.Mockito.withSettings;

import java.io.IOException;
import java.lang.reflect.Field;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.stream.Stream;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.function.Executable;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.mockito.InOrder;
import org.openqa.selenium.JavascriptException;
import org.openqa.selenium.JavascriptExecutor;
import org.openqa.selenium.NoSuchSessionException;
import org.openqa.selenium.NoSuchWindowException;
import org.openqa.selenium.ScriptTimeoutException;
import org.openqa.selenium.WebDriver;
import org.openqa.selenium.WebDriver.Timeouts;
import org.openqa.selenium.WebDriverException;
import org.openqa.selenium.TakesScreenshot;
import org.openqa.selenium.OutputType;
import org.opentest4j.TestAbortedException;
import org.skyve.impl.metadata.user.UserImpl;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.sail.execution.sc.SmartClientAutomationContext;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.query.MetaDataQueryColumn;
import org.skyve.metadata.module.query.MetaDataQueryDefinition;
import org.skyve.metadata.module.query.MetaDataQueryProjectedColumn;
import org.skyve.metadata.sail.execution.Executor;
import org.skyve.metadata.sail.execution.SailCall;
import org.skyve.impl.sail.execution.RunState;
import org.skyve.metadata.sail.language.Automation;
import org.skyve.metadata.sail.language.Interaction;
import org.skyve.metadata.sail.language.step.Call;
import org.skyve.metadata.sail.language.step.CallParameter;
import org.skyve.metadata.sail.language.step.CaptureCell;
import org.skyve.metadata.sail.language.step.CaptureTitle;
import org.skyve.metadata.sail.language.step.CaptureValue;
import org.skyve.metadata.sail.language.step.Comment;
import org.skyve.metadata.sail.language.step.Execute;
import org.skyve.metadata.sail.language.step.ExecuteAsync;
import org.skyve.metadata.sail.language.step.TestScript;
import org.skyve.metadata.sail.language.step.WaitFor;
import org.skyve.metadata.sail.language.step.Pause;
import org.skyve.metadata.sail.language.step.TestGridRows;
import org.skyve.metadata.sail.language.step.TestMessage;
import org.skyve.metadata.sail.language.step.TestWidget;
import org.skyve.metadata.sail.language.step.context.PushListContext;
import org.skyve.metadata.sail.language.step.interaction.Upload;
import org.skyve.metadata.sail.language.step.interaction.navigation.NavigateMenu;
import org.skyve.metadata.sail.language.step.interaction.navigation.TestMenu;
import org.skyve.metadata.sail.language.step.interaction.session.Logout;
import org.skyve.metadata.sail.language.step.interaction.session.SwitchMode;
import org.skyve.metadata.sail.language.Automation.TestStrategy;
import org.skyve.metadata.sail.language.step.interaction.grids.DataGridLink;
import org.skyve.metadata.sail.language.step.interaction.DataEnter;
import org.skyve.metadata.sail.language.step.interaction.DataEnter.Match;
import org.skyve.metadata.sail.language.step.interaction.grids.ListGridClearFilter;
import org.skyve.metadata.sail.language.step.interaction.grids.ListGridFilter;
import org.skyve.metadata.sail.language.step.interaction.grids.ListGridFilter.FilterOperator;
import org.skyve.metadata.sail.language.step.interaction.grids.ListGridSort;
import org.skyve.metadata.sail.language.step.interaction.grids.ListGridTool;
import org.skyve.metadata.sail.language.step.interaction.grids.ListGridTool.Tool;
import org.skyve.metadata.sail.language.step.interaction.lookup.LookupDescriptionAutoComplete;
import org.skyve.metadata.sail.language.step.interaction.lookup.LookupDescriptionPick;
import org.skyve.metadata.sail.language.step.interaction.navigation.CloseWindow;
import org.skyve.metadata.sail.language.step.interaction.navigation.NavigateBack;
import org.skyve.metadata.sail.language.step.interaction.navigation.NavigateEdit;
import org.skyve.metadata.sail.language.step.interaction.navigation.NavigateTree;
import org.skyve.metadata.sail.language.step.interaction.navigation.NavigateMap;
import org.skyve.metadata.sail.language.step.interaction.navigation.NavigateList;
import org.skyve.metadata.sail.language.step.interaction.navigation.NavigateCalendar;
import org.skyve.metadata.sail.language.step.interaction.navigation.NavigateLink;
import org.skyve.metadata.sail.language.step.interaction.navigation.Refresh;
import org.skyve.metadata.sail.language.step.interaction.session.Login;
import org.skyve.metadata.user.User;

import com.codeborne.selenide.ex.UIAssertionError;

import org.skyve.sail.browser.FakeBrowserControl;
import org.skyve.sail.browser.NetworkConditions;
import org.skyve.sail.browser.SailCapabilityUnavailableException;

/**
 * Unit tests of what the interpreted executors share and need no browser: captured variables, the list grid step
 * checks, the renderer hooks failing until implemented, and the views being built for the signed-in user's roles.
 * The executor is a Mockito spy-like mock that calls the real methods; the renderer hooks are stubbed where a test
 * needs them to succeed.
 */
@SuppressWarnings("unchecked")
class InterpretedWebDriverExecutorTest {
	private InterpretedWebDriverExecutor<SmartClientAutomationContext, SmartClientSelenide> executor;
	private AbstractPersistence persistence;
	private AbstractPersistence previousPersistence;
	private SailViewRolesTest.Fixture fixture;
	/** The users set on the persistence, in order. */
	private List<User> usersSet;

	@BeforeEach
	void setUp() {
		executor = mock(InterpretedWebDriverExecutor.class, withSettings().useConstructor().defaultAnswer(CALLS_REAL_METHODS));
		executor.selenide = mock(SmartClientSelenide.class);
		// settings from no sources: never this JVM's system properties, environment or properties file
		executor.useSettings(SailSettings.resolve(SailSettings.Environment.none(), List.of()));

		fixture = new SailViewRolesTest.Fixture();
		persistence = mock(AbstractPersistence.class);
		usersSet = new ArrayList<>();
		User[] current = {fixture.testUser};
		when(persistence.getUser()).thenAnswer(i -> current[0]);
		doAnswer(i -> {
			current[0] = i.getArgument(0);
			usersSet.add(current[0]);
			return null;
		}).when(persistence).setUser(any());
		previousPersistence = threadLocalPersistence().get();
		threadLocalPersistence().set(persistence);
	}

	@AfterEach
	void restorePersistence() {
		if (previousPersistence == null) {
			threadLocalPersistence().remove();
		}
		else {
			threadLocalPersistence().set(previousPersistence);
		}
	}

	@Test
	void captureValueKeepsTheTrimmedValueForLaterSteps() {
		CaptureValue capture = capture("invoiceNumber", "invoice");
		doReturn("  INV-42 ").when(executor).readWidgetValue(capture);

		executor.executeCaptureValue(capture);

		assertAll(() -> assertEquals("INV-42", executor.getVariable("invoice")),
					() -> assertEquals("Invoice INV-42 of " + executor.getRunToken(), executor.substituteTokens("Invoice {var:invoice} of {run}")));
	}

	@Test
	void captureValueFailsWhenTheWidgetShowsNoValue() {
		CaptureValue blank = capture("invoiceNumber", "invoice");
		doReturn("   ").when(executor).readWidgetValue(blank);
		CaptureValue none = capture("invoiceNumber", "other");
		doReturn(null).when(executor).readWidgetValue(none);

		IllegalStateException e = assertThrows(IllegalStateException.class, () -> executor.executeCaptureValue(blank));
		String eMessage = e.getMessage();
		assertAll(() -> assertTrue(eMessage.contains("[invoiceNumber] shows no value to keep in {var:invoice}"), eMessage),
					() -> assertThrows(IllegalStateException.class, () -> executor.executeCaptureValue(none)),
					() -> assertEquals(null, executor.getVariable("invoice")));
	}

	@Test
	void usingAnUndefinedVariableFailsTheStep() {
		Login login = new Login();
		login.setUser("{var:client}");
		login.setPassword("x");
		MetaDataException e = assertThrows(MetaDataException.class, () -> executor.executeLogin(login));
		String eMessage = e.getMessage();
		assertTrue(eMessage.contains("{var:client} is not defined"), eMessage);
	}

	@Test
	void listGridFilterSubstitutesTheValueAndDefaultsTheOperator() {
		bindQuery();
		executor.putVariable("n", "42");
		ListGridFilter filter = filter("name", "Smith {var:n} {run}", null);
		doNothing().when(executor).filterListGrid(any(), anyString(), any(), any());

		executor.executeListGridFilter(filter);

		verify(executor).filterListGrid(filter, "name", "Smith 42 " + executor.getRunToken(), FilterOperator.contains);
	}

	@Test
	void listGridFilterWithoutAValueClearsTheColumn() {
		bindQuery();
		ListGridFilter filter = filter("name", null, null);
		doNothing().when(executor).filterListGrid(any(), anyString(), any(), any());

		executor.executeListGridFilter(filter);

		verify(executor).filterListGrid(eq(filter), eq("name"), isNull(), eq(FilterOperator.contains));
	}

	@Test
	void listGridStepsCheckTheColumnAgainstTheQuery() {
		bindQuery();
		ListGridSort sortName = sort("name");
		ListGridSort sortAmount = sort("amount");
		ListGridFilter filterAmount = filter("amount", "1", FilterOperator.greaterThan);
		ListGridFilter filterMissing = filter("missing", "1", null);
		MetaDataException missing = assertThrows(MetaDataException.class, () -> executor.executeListGridFilter(filterMissing));
		String missingMessage = missing.getMessage();
		assertAll(() -> assertTrue(missingMessage.contains("[missing] is not a column of query kitchensink.qThings: its columns are [name, amount]"),
										missingMessage),
					() -> assertThrows(MetaDataException.class, () -> executor.executeListGridFilter(filterAmount), "amount cannot be filtered"),
					() -> assertThrows(MetaDataException.class, () -> executor.executeListGridSort(sortName), "name cannot be sorted"),
					() -> assertThrows(UnsupportedOperationException.class, () -> executor.executeListGridSort(sortAmount), "checked, then the hook"));
		verify(executor, never()).filterListGrid(any(), anyString(), any(), any());
	}

	@Test
	void listGridSortPassesTheDirection() {
		bindQuery();
		ListGridSort ascending = sort("amount");
		ListGridSort descending = sort("amount");
		descending.setDescending(Boolean.TRUE);
		doNothing().when(executor).sortListGrid(any(), anyString(), org.mockito.ArgumentMatchers.anyBoolean());

		executor.executeListGridSort(ascending);
		executor.executeListGridSort(descending);

		verify(executor).sortListGrid(ascending, "amount", false);
		verify(executor).sortListGrid(descending, "amount", true);
	}

	@Test
	void listGridStepsOnAModelAreNotChecked() {
		ListGridFilter filter = filter("anything", "1", null);
		filter.setModuleName("kitchensink");
		filter.setDocumentName("Thing");
		filter.setModelName("model");
		doNothing().when(executor).filterListGrid(any(), anyString(), any(), any());

		executor.executeListGridFilter(filter);

		verify(executor).filterListGrid(filter, "anything", "1", FilterOperator.contains);
	}

	@Test
	void theRendererHooksFailUntilImplemented() {
		bindQuery();
		DataEnter dataEnter = new DataEnter();
		dataEnter.setBinding("status");
		NavigateLink link = new NavigateLink();
		CaptureCell cell = new CaptureCell();
		CaptureTitle title = new CaptureTitle();
		DataGridLink gridLink = new DataGridLink();
		ListGridFilter listGridFilter = filter("name", "x", null);
		ListGridClearFilter clearFilter = new ListGridClearFilter();
		ListGridSort listGridSort = sort("amount");
		CaptureValue captureValue = capture("b", "v");
		LookupDescriptionPick pick = new LookupDescriptionPick();
		LookupDescriptionAutoComplete autoComplete = new LookupDescriptionAutoComplete();
		assertAll(() -> assertThrows(UnsupportedOperationException.class, () -> executor.executeListGridFilter(listGridFilter)),
					() -> assertThrows(UnsupportedOperationException.class, () -> executor.executeListGridClearFilter(clearFilter)),
					() -> assertThrows(UnsupportedOperationException.class, () -> executor.executeListGridSort(listGridSort)),
					() -> assertThrows(UnsupportedOperationException.class, () -> executor.executeCaptureValue(captureValue)),
					() -> assertThrows(UnsupportedOperationException.class, () -> executor.enterOption(dataEnter, "x", Match.code)),
					() -> assertThrows(UnsupportedOperationException.class, () -> executor.pickLookupDescriptionRowContaining(pick, "x")),
					() -> assertThrows(UnsupportedOperationException.class,
										() -> executor.autoCompleteLookupDescriptionAndPick(autoComplete, "x", "y")),
					() -> assertThrows(UnsupportedOperationException.class, () -> executor.clickLinkContaining(link, "x")),
					() -> assertThrows(UnsupportedOperationException.class, () -> executor.readGridCell(cell)),
					() -> assertThrows(UnsupportedOperationException.class, () -> executor.readViewTitle(title)),
					() -> assertThrows(UnsupportedOperationException.class, () -> executor.clickDataGridLink(gridLink, "x", true)));
	}

	@Test
	void navigateLinkByTextSubstitutesTheTextAndCallsTheHook() {
		executor.putVariable("id", "42");
		NavigateLink link = new NavigateLink();
		link.setText("Request {var:id} of {run}");
		doNothing().when(executor).clickLinkContaining(any(), anyString());

		executor.executeNavigateLink(link);

		verify(executor).clickLinkContaining(link, "Request 42 of " + executor.getRunToken());
		verify(executor.selenide, never()).get(anyString());
	}

	@Test
	void theWindowAndToolHooksFailUntilImplemented() {
		ListGridTool tool = tool(Tool.refresh);
		NavigateLink link = new NavigateLink();
		assertAll(() -> assertThrows(UnsupportedOperationException.class, () -> executor.clickLinkIntoNewWindow(link, "x")),
					() -> assertThrows(UnsupportedOperationException.class, () -> executor.executeListGridTool(tool)));
	}

	/**
	 * A link into a new window, by text or by href, with its tokens substituted; windows nest, and each close returns to
	 * the opener of the window it closes. In the first window there is nothing to close.
	 */
	@Test
	void navigateLinkIntoANewWindowAndCloseWindowReturnToEachOpener() {
		executor.putVariable("n", "7");
		NavigateLink byText = newWindowLink("Print {var:n}");
		NavigateLink byHref = new NavigateLink();
		byHref.setHref("/?a=e&m=admin&d=Contact&i={var:n}");
		byHref.setWindow(NavigateLink.Window.newWindow);
		doReturn("first").when(executor).clickLinkIntoNewWindow(any(), anyString());
		when(executor.selenide.getInNewWindow(anyString())).thenReturn("second");

		executor.executeNavigateLink(byText);
		executor.executeNavigateLink(byHref);
		executor.executeCloseWindow(new CloseWindow());
		executor.executeCloseWindow(new CloseWindow());

		verify(executor).clickLinkIntoNewWindow(byText, "Print 7");
		verify(executor.selenide).getInNewWindow("?a=e&m=admin&d=Contact&i=7");
		InOrder order = inOrder(executor.selenide);
		order.verify(executor.selenide).closeWindowAndReturnTo("second");
		order.verify(executor.selenide).closeWindowAndReturnTo("first");
		CloseWindow close = new CloseWindow();
		MetaDataException e = assertThrows(MetaDataException.class, () -> executor.executeCloseWindow(close));
		String eMessage = e.getMessage();
		assertAll(() -> assertTrue(eMessage.contains("has no window to close"), eMessage),
					() -> verify(executor, never()).clickLinkContaining(any(), anyString()),
					() -> verify(executor.selenide, never()).get(anyString()));
	}

	@Test
	void aLinkThatOpensNoNewWindowLeavesTheStepsInThisWindow() {
		doThrow(new IllegalStateException("opened no new window")).when(executor).clickLinkIntoNewWindow(any(), anyString());

		NavigateLink link = newWindowLink("Print");
		assertThrows(IllegalStateException.class, () -> executor.executeNavigateLink(link));

		CloseWindow close = new CloseWindow();
		assertThrows(MetaDataException.class, () -> executor.executeCloseWindow(close));
		verify(executor.selenide, never()).closeWindowAndReturnTo(anyString());
	}

	/**
	 * A window left open is closed when its interaction does not complete, so the next interaction starts in the first
	 * window, and when the automation ends.
	 */
	@Test
	void aWindowLeftOpenIsClosedWhenItsInteractionFailsAndWhenTheAutomationEnds() {
		String script = "<automation uxui=\"desktop\" userAgentType=\"desktop\" testStrategy=\"Verify\" xmlns=\"http://www.skyve.org/xml/sail\">" +
							"<interaction name=\"fails\"><method><navigateLink text=\"A\" window=\"new\"/><navigateBack/></method></interaction>" +
							"<interaction name=\"left open\"><method><navigateLink text=\"B\" window=\"new\"/></method></interaction>" +
						"</automation>";
		doReturn("first").when(executor).clickLinkIntoNewWindow(any(), anyString());
		doThrow(new IllegalStateException("There is no earlier page")).when(executor.selenide).back();

		Automation automation = XMLMetaData.unmarshalSAILString(script);
		AssertionError e = assertThrows(AssertionError.class, () -> executor.executeAutomation(automation));
		String eMessage = e.getMessage();
		CloseWindow close = new CloseWindow();

		assertAll(() -> assertTrue(eMessage.contains("with 1 failure(s)"), eMessage),
					() -> assertTrue(eMessage.contains("There is no earlier page"), eMessage),
					() -> verify(executor.selenide, times(2)).closeWindowAndReturnTo("first"),
					() -> assertThrows(MetaDataException.class, () -> executor.executeCloseWindow(close)));
	}

	/**
	 * A failure's screenshot and page source are named by the suite member and the run, so that members and runs that
	 * share the failure directory keep their own files.
	 */
	@Test
	void failureFilesAreNamedByTheMemberAndTheRun(@TempDir Path directory) throws IOException {
		WebDriver driver = mock(WebDriver.class, withSettings().extraInterfaces(TakesScreenshot.class));
		when(((TakesScreenshot) driver).getScreenshotAs(OutputType.BYTES)).thenReturn(new byte[] {1});
		when(driver.getPageSource()).thenReturn("<html/>");
		executor.selenide.driver = driver;
		executor.useSettings(SailSettings.resolve(SailSettings.Environment.none(), List.of(SailSettings.code().failureDir(directory).layer())));
		doThrow(new IllegalStateException("There is no earlier page")).when(executor.selenide).back();
		Automation automation = XMLMetaData.unmarshalSAILString("<automation uxui=\"desktop\" userAgentType=\"desktop\" testStrategy=\"Verify\" xmlns=\"http://www.skyve.org/xml/sail\">" +
																	"<interaction name=\"Go back\"><method><navigateBack/></method></interaction></automation>");
		SailMedia.label("pf/01-session.xml");
		try {
			assertThrows(AssertionError.class, () -> executor.executeAutomation(automation));
		}
		finally {
			SailMedia.label(null);
		}
		List<String> files;
		try (Stream<Path> listed = Files.list(directory)) {
			files = listed.map(f -> f.getFileName().toString()).sorted().toList();
		}
		String stem = "pf-01-session.xml-" + executor.getRunToken() + "-01-Go_back-step01";
		assertEquals(List.of(stem + ".html", stem + ".png"), files);
	}

	/**
	 * An interrupted pause still leaves its screenshot and page source: the interrupt flag, which would fail the file
	 * writes at once, is set aside while they are saved, and is set again afterwards for the code that runs the test.
	 */
	@Test
	void anInterruptedPauseLeavesItsFailureFilesAndTheFlag(@TempDir Path directory) throws IOException {
		WebDriver driver = mock(WebDriver.class, withSettings().extraInterfaces(TakesScreenshot.class));
		// as a remote driver does: Selenium's HTTP client waits on a future, which a set interrupt flag ends at once
		when(((TakesScreenshot) driver).getScreenshotAs(OutputType.BYTES)).thenAnswer(i -> {
			if (Thread.currentThread().isInterrupted()) {
				throw new WebDriverException("interrupted");
			}
			return new byte[] {1};
		});
		when(driver.getPageSource()).thenAnswer(i -> {
			if (Thread.currentThread().isInterrupted()) {
				throw new WebDriverException("interrupted");
			}
			return "<html/>";
		});
		executor.selenide.driver = driver;
		executor.useSettings(SailSettings.resolve(SailSettings.Environment.none(), List.of(SailSettings.code().failureDir(directory).layer())));
		// the pause is interrupted as it sleeps
		doAnswer(i -> {
			Thread.currentThread().interrupt();
			return i.callRealMethod();
		}).when(executor.selenide).pause(60_000L);
		Automation automation = XMLMetaData.unmarshalSAILString("<automation uxui=\"desktop\" userAgentType=\"desktop\" xmlns=\"http://www.skyve.org/xml/sail\">" +
																	"<interaction name=\"Wait\"><method><pause millis=\"60000\"/></method></interaction></automation>");
		boolean interrupted;
		try {
			assertThrows(AssertionError.class, () -> executor.executeAutomation(automation));
		}
		finally {
			interrupted = Thread.interrupted(); // reads and clears the flag
		}
		List<String> files;
		try (Stream<Path> listed = Files.list(directory)) {
			files = listed.map(f -> f.getFileName().toString()).sorted().toList();
		}
		String stem = executor.getRunToken() + "-01-Wait-step01";
		boolean stillInterrupted = interrupted;
		assertAll(() -> assertEquals(List.of(stem + ".html", stem + ".png"), files),
					() -> assertTrue(stillInterrupted, "the interrupt flag is kept"));
	}

	/**
	 * The automation's and each interaction's descriptions go to the trace, a line per paragraph, and the interaction's
	 * to its steps' film strip group, under its name.
	 */
	@Test
	void descriptionsGoToTheTraceAndTheFilmStrip(@TempDir Path directory) throws IOException {
		executor.useSettings(SailSettings.resolve(SailSettings.Environment.none(), List.of(SailSettings.code().snapshotDir(directory).layer())));
		Automation automation = XMLMetaData.unmarshalSAILString("""
				<automation uxui="desktop" userAgentType="desktop" xmlns="http://www.skyve.org/xml/sail">
					<description>
						Ben claims a fare.

						Rob approves it.
					</description>
					<interaction name="Lodge">
						<description>Signs in and submits.</description>
						<method><comment>lodging</comment></method>
					</interaction>
					<interaction name="Plain"><method><comment>plain</comment></method></interaction>
				</automation>
				""");
		executor.executeAutomation(automation);
		Path run;
		try (Stream<Path> listed = Files.list(directory)) {
			run = listed.filter(Files::isDirectory).findFirst().orElseThrow();
		}
		String strip = Files.readString(run.resolve("index.html"));
		InOrder order = inOrder(executor.selenide);
		order.verify(executor.selenide).trace("  Automation: Ben claims a fare.");
		order.verify(executor.selenide).trace("    Rob approves it.");
		order.verify(executor.selenide).trace("Interaction: Lodge");
		order.verify(executor.selenide).trace("  About: Signs in and submits.");
		order.verify(executor.selenide).trace("Interaction: Plain");
		verify(executor.selenide, times(1)).trace(startsWith("  About: ")); // none for the interaction with no description
		assertAll(() -> assertTrue(strip.contains("<tr class=\"group\"><td colspan=\"5\">Lodge<div class=\"desc\"><p>Signs in and submits.</p></div></td></tr>"), strip),
					() -> assertTrue(strip.contains("<tr class=\"group\"><td colspan=\"5\">Plain</td></tr>"), strip),
					() -> assertTrue(strip.contains("<h2>This run</h2><div class=\"desc\"><p>Ben claims a fare.</p><p>Rob approves it.</p></div>"), strip));
	}

	@Test
	void backRefreshAndListGridToolDriveTheBrowserAndTheHook() {
		ListGridTool tool = tool(Tool.clearSelection);
		doNothing().when(executor).pressListGridTool(any(), any());

		executor.executeNavigateBack(new NavigateBack());
		executor.executeRefresh(new Refresh());
		executor.executeListGridTool(tool);

		InOrder order = inOrder(executor.selenide, executor);
		order.verify(executor.selenide).back();
		order.verify(executor.selenide).reload();
		order.verify(executor).pressListGridTool(tool, Tool.clearSelection);
	}

	private static NavigateLink newWindowLink(String text) {
		NavigateLink result = new NavigateLink();
		result.setText(text);
		result.setWindow(NavigateLink.Window.newWindow);
		return result;
	}

	private static ListGridTool tool(Tool which) {
		ListGridTool result = new ListGridTool();
		result.setModuleName("admin");
		result.setQueryName("qContacts");
		result.setTool(which);
		return result;
	}

	@Test
	void eachLoginBuildsTheViewsWithTheSignedInUsersRoles() {
		executor.useViewRoles(new SailViewRoles().register("client", "todo.ToDoClient").register("jane{run}", "Clients"));

		executor.executeLogin(login("client"));
		UserImpl client = (UserImpl) usersSet.get(0);
		executor.executeLogin(login("admin"));
		UserImpl admin = (UserImpl) usersSet.get(1);
		executor.executeLogin(login("jane{run}"));
		UserImpl jane = (UserImpl) usersSet.get(2);

		assertAll(() -> assertTrue(client.isInRole("todo", "ToDoClient")),
					() -> assertFalse(client.isInRole("todo", "ToDoManager")),
					() -> assertFalse(client.isInRole("admin", "BasicUser")),
					() -> assertTrue(admin.isInRole("todo", "ToDoManager"), "unregistered: every role"),
					() -> assertTrue(admin.isInRole("admin", "BasicUser"), "unregistered: every role"),
					() -> assertTrue(jane.isInRole("admin", "BasicUser"), "the customer role"),
					() -> assertFalse(jane.isInRole("todo", "ToDoManager")),
					() -> assertEquals("tester", client.getName(), "copied from the test JVM's user"));
	}

	@Test
	void theUserFromBeforeTheFirstLoginIsRestoredWhenTheAutomationEnds() {
		executor.useViewRoles(new SailViewRoles().register("client", "todo.ToDoClient"));
		String script = "<automation uxui=\"desktop\" userAgentType=\"desktop\" xmlns=\"http://www.skyve.org/xml/sail\">" +
							"<interaction name=\"i\"><method><login user=\"client\" password=\"x\"/><login user=\"admin\" password=\"x\"/></method></interaction>" +
						"</automation>";

		executor.executeAutomation(XMLMetaData.unmarshalSAILString(script));

		assertAll(() -> assertEquals(3, usersSet.size(), usersSet.toString()),
					() -> assertTrue(((UserImpl) usersSet.get(0)).isInRole("todo", "ToDoClient")),
					() -> assertTrue(((UserImpl) usersSet.get(1)).isInRole("todo", "ToDoManager")),
					() -> assertSame(fixture.testUser, usersSet.get(2)),
					() -> assertSame(fixture.testUser, persistence.getUser()));
	}

	/**
	 * A user that is not registered gets the roles the server says it has (sail.recording on); a registration wins,
	 * and the server is not asked; a role the test's customer does not have is left out.
	 */
	@Test
	void anUnregisteredUserGetsTheRolesTheServerSays() {
		executor.useViewRoles(new SailViewRoles().register("client", "todo.ToDoClient"));
		when(executor.selenide.signedInRoleNames()).thenReturn(List.of("todo.ToDoManager", "nope.Nothing"));

		executor.executeLogin(login("manager"));
		UserImpl manager = (UserImpl) usersSet.get(usersSet.size() - 1);
		assertAll(() -> assertTrue(manager.isInRole("todo", "ToDoManager")),
					() -> assertFalse(manager.isInRole("admin", "BasicUser"), "only the server's roles"));

		executor.executeLogin(login("client"));
		UserImpl client = (UserImpl) usersSet.get(usersSet.size() - 1);
		assertAll(() -> assertTrue(client.isInRole("todo", "ToDoClient")),
					() -> assertFalse(client.isInRole("todo", "ToDoManager"), "the registration wins"));
		verify(executor.selenide, times(1)).signedInRoleNames();
	}

	@Test
	void withoutAnAnswerFromTheServerAnUnregisteredUserGetsEveryRole() {
		executor.useViewRoles(new SailViewRoles());
		when(executor.selenide.signedInRoleNames()).thenReturn(null);

		executor.executeLogin(login("admin"));

		assertAll(() -> assertEquals(1, usersSet.size()),
					() -> assertTrue(((UserImpl) usersSet.get(0)).isInRole("todo", "ToDoManager")));
	}

	@Test
	void withoutViewRolesALoginKeepsThePersistenceUser() {
		executor.executeLogin(login("client"));

		verify(persistence, never()).setUser(any());
	}

	@Test
	void anUnknownRegisteredRoleFailsTheLogin() {
		executor.useViewRoles(new SailViewRoles().register("client", "todo.Nope"));

		Login clientLogin = login("client");
		IllegalArgumentException e = assertThrows(IllegalArgumentException.class, () -> executor.executeLogin(clientLogin));
		String eMessage = e.getMessage();
		assertTrue(eMessage.contains("todo.Nope"), eMessage);
	}

	private static Login login(String user) {
		Login result = new Login();
		result.setUser(user);
		result.setPassword("x");
		return result;
	}

	@Test
	void navigateEditSubstitutesTheBizIdsTokens() {
		doNothing().when(executor).executePushEditContext(any());
		executor.putVariable("id", "01a1-b2");
		NavigateEdit edit = new NavigateEdit();
		edit.setModuleName("kitchensink");
		edit.setDocumentName("LookupDescription");
		edit.setBizId("{var:id}");

		executor.executeNavigateEdit(edit);

		verify(executor.selenide).get("?a=e&m=kitchensink&d=LookupDescription&i=01a1-b2");
	}

	@Test
	void navigateLinkSubstitutesTheHrefsTokens() {
		executor.putVariable("id", "01a1-b2");
		NavigateLink relative = new NavigateLink();
		relative.setHref("?a=e&m=kitchensink&d=LookupDescription&i={var:id}&r={run}");
		NavigateLink absolute = new NavigateLink();
		absolute.setHref("https://example.com/{var:id}");

		executor.executeNavigateLink(relative);
		executor.executeNavigateLink(absolute);

		assertAll(() -> verify(executor.selenide).get("?a=e&m=kitchensink&d=LookupDescription&i=01a1-b2&r=" + executor.getRunToken()),
					() -> verify(executor.selenide).openUrl("https://example.com/01a1-b2"));
	}

	@Test
	void navigateLinkWithAnUndefinedVariableFailsBeforeNavigating() {
		NavigateLink link = new NavigateLink();
		link.setHref("?a=e&m=kitchensink&d=LookupDescription&i={var:missing}");

		assertThrows(MetaDataException.class, () -> executor.executeNavigateLink(link));
		verify(executor.selenide, never()).get(anyString());
	}

	@Test
	void aCapturePatternKeepsItsFirstGroupOrItsWholeMatch() {
		CaptureValue group = capture("reference", "number");
		group.setPattern("REF-(\\d+)");
		doReturn(" Request REF-42 - printer ").when(executor).readWidgetValue(group);
		CaptureValue whole = capture("reference", "whole");
		whole.setPattern("REF-\\d+");
		doReturn("Request REF-42").when(executor).readWidgetValue(whole);

		executor.executeCaptureValue(group);
		executor.executeCaptureValue(whole);

		assertAll(() -> assertEquals("42", executor.getVariable("number")),
					() -> assertEquals("REF-42", executor.getVariable("whole")));
	}

	@Test
	void aCapturePatternThatDoesNotMatchFailsWithTheTextRead() {
		CaptureValue capture = capture("reference", "number");
		capture.setPattern("REF-(\\d+)");
		doReturn("no reference").when(executor).readWidgetValue(capture);

		IllegalStateException e = assertThrows(IllegalStateException.class, () -> executor.executeCaptureValue(capture));
		String eMessage = e.getMessage();
		assertAll(() -> assertTrue(eMessage.contains("'no reference'"), eMessage),
					() -> assertTrue(eMessage.contains("REF-(\\d+)"), eMessage),
					() -> assertEquals(null, executor.getVariable("number")));
	}

	@Test
	void captureCellOfADataGridKeepsTheCellsText() {
		CaptureCell cell = new CaptureCell();
		cell.setBinding("rows");
		cell.setRowContaining("SAIL {run}");
		cell.setColumn("outcome");
		cell.setVariable("outcome");
		cell.setPattern("Run From (\\w+) ran");
		doReturn("Run From Row ran").when(executor).readGridCell(cell);

		executor.executeCaptureCell(cell);

		assertEquals("Row", executor.getVariable("outcome"));
	}

	@Test
	void captureCellOfAListChecksTheColumnAgainstTheQuery() {
		bindQuery();
		CaptureCell cell = new CaptureCell();
		cell.setModuleName("kitchensink");
		cell.setQueryName("qThings");
		cell.setRow(Integer.valueOf(0));
		cell.setColumn("missing");
		cell.setVariable("v");
		CaptureCell blank = new CaptureCell();
		blank.setModuleName("kitchensink");
		blank.setQueryName("qThings");
		blank.setRow(Integer.valueOf(0));
		blank.setColumn("name");
		blank.setVariable("v");
		doReturn(" ").when(executor).readGridCell(blank);

		MetaDataException e = assertThrows(MetaDataException.class, () -> executor.executeCaptureCell(cell));
		String eMessage = e.getMessage();
		IllegalStateException empty = assertThrows(IllegalStateException.class, () -> executor.executeCaptureCell(blank));
		String emptyMessage = empty.getMessage();
		assertAll(() -> assertTrue(eMessage.contains("[missing] is not a column of query kitchensink.qThings"), eMessage),
					() -> assertTrue(emptyMessage.contains("column [name] of row 0 shows no value to keep in {var:v}"), emptyMessage),
					() -> verify(executor, never()).readGridCell(cell));
	}

	@Test
	void captureTitleKeepsTheTitle() {
		CaptureTitle title = new CaptureTitle();
		title.setVariable("request");
		title.setPattern("Request (\\d+)");
		doReturn("Request 1234 - printer").when(executor).readViewTitle(title);

		executor.executeCaptureTitle(title);

		assertEquals("1234", executor.getVariable("request"));
	}

	@Test
	void dataGridLinkSubstitutesTheTextAndChecksSuccessUnlessDeclinedOrTold() {
		executor.putVariable("verb", "Revoke");
		DataGridLink checked = link(null);
		DataGridLink unchecked = link(Boolean.FALSE);
		DataGridLink declined = link(null);
		declined.setConfirm(Boolean.FALSE);
		doReturn(Boolean.FALSE).when(executor).clickDataGridLink(any(), anyString(), anyBoolean());
		doReturn(Boolean.TRUE).when(executor).clickDataGridLink(eq(declined), anyString(), anyBoolean());
		when(Boolean.valueOf(executor.selenide.verifySuccess())).thenReturn(Boolean.TRUE);

		executor.executeDataGridLink(checked);
		executor.executeDataGridLink(unchecked);
		executor.executeDataGridLink(declined);

		assertAll(() -> verify(executor).clickDataGridLink(checked, "Revoke Access", true),
					() -> verify(executor.selenide, times(1)).verifySuccess());
	}

	@Test
	void loginSubstitutesTheCustomerAndACommentItsTokens() {
		executor.putVariable("customer", "demo");
		Login login = login("admin");
		login.setCustomer("{var:customer}");
		Comment comment = new Comment();
		comment.setComment("Run {run} for {var:customer}");

		executor.executeLogin(login);
		executor.executeComment(comment);

		assertAll(() -> verify(executor.selenide).login("demo", "admin", "x", null),
					() -> verify(executor.selenide).trace("Run " + executor.getRunToken() + " for demo"));
	}

	/** The step's {@code remember} goes to the browser as it is written: true, false, or null when absent. */
	@Test
	void loginPassesRememberToTheBrowser() {
		Login ticked = login("a");
		ticked.setRemember(Boolean.TRUE);
		Login unticked = login("b");
		unticked.setRemember(Boolean.FALSE);

		executor.executeLogin(ticked);
		executor.executeLogin(unticked);
		executor.executeLogin(login("c"));

		assertAll(() -> verify(executor.selenide).login(null, "a", "x", Boolean.TRUE),
					() -> verify(executor.selenide).login(null, "b", "x", Boolean.FALSE),
					() -> verify(executor.selenide).login(null, "c", "x", null));
	}

	private static final String SIGNED_OUT = " landed on the login page: the browser is signed out " +
													"(session expired, or remember-me didn't sign it in)";

	/** Every navigate step that opens a URL fails, with the step named, when it lands on the sign in page. */
	@Test
	void navigateStepsFailOnTheLoginPage() {
		doNothing().when(executor).executePushListContext(any());
		doNothing().when(executor).executePushEditContext(any());
		when(Boolean.valueOf(executor.selenide.isLoginPage())).thenReturn(Boolean.TRUE);
		NavigateList list = new NavigateList();
		NavigateTree tree = new NavigateTree();
		NavigateCalendar calendar = new NavigateCalendar();
		NavigateMap map = new NavigateMap();
		map.setGeometryBinding("location");
		for (NavigateList l : new NavigateList[] {list, tree, calendar, map}) {
			l.setModuleName("admin");
			l.setDocumentName("User");
		}
		NavigateEdit edit = new NavigateEdit();
		edit.setModuleName("admin");
		edit.setDocumentName("User");
		NavigateLink link = new NavigateLink();
		link.setHref("?a=l&m=admin&q=User");
		NavigateLink byText = new NavigateLink();
		byText.setText("Users");
		doNothing().when(executor).clickLinkContaining(any(), anyString());

		assertAll(failsSignedOut("navigateList", () -> executor.executeNavigateList(list)),
					failsSignedOut("navigateTree", () -> executor.executeNavigateTree(tree)),
					failsSignedOut("navigateCalendar", () -> executor.executeNavigateCalendar(calendar)),
					failsSignedOut("navigateMap", () -> executor.executeNavigateMap(map)),
					failsSignedOut("navigateEdit", () -> executor.executeNavigateEdit(edit)),
					failsSignedOut("navigateLink", () -> executor.executeNavigateLink(link)),
					failsSignedOut("navigateLink by text", () -> executor.executeNavigateLink(byText)));
	}

	private static Executable failsSignedOut(String name, Executable step) {
		return () -> {
			IllegalStateException e = assertThrows(IllegalStateException.class, step, name);
			String named = name.startsWith("navigateLink") ? "<navigateLink />" : "<" + name + " />";
			assertEquals(named + SIGNED_OUT, e.getMessage(), name);
		};
	}

	/** A link whose href is itself the sign in page may land there; any other href may not. */
	@Test
	void navigateLinkToTheLoginPageMayLandThere() {
		when(Boolean.valueOf(executor.selenide.isLoginPage())).thenReturn(Boolean.TRUE);
		String[] allowed = {"login", "login?customer=demo", "/pages/login.jsp", "https://example.com/app/login.jsp#x", "{run}/login"};
		String[] refused = {"?a=l&m=admin&q=login", "/", "pages/requestPasswordReset.jsp"};
		assertAll(Stream.concat(Stream.of(allowed).map(href -> (Executable) () -> {
							NavigateLink link = new NavigateLink();
							link.setHref(href);
							executor.executeNavigateLink(link);
						}),
						Stream.of(refused).map(href -> (Executable) () -> {
							NavigateLink link = new NavigateLink();
							link.setHref(href);
							assertThrows(IllegalStateException.class, () -> executor.executeNavigateLink(link), "href '" + href + "'");
						})));
	}

	/** Without the sign in page showing, the navigate steps carry on as before. */
	@Test
	void navigateStepsCarryOnOffTheLoginPage() {
		doNothing().when(executor).executePushEditContext(any());
		NavigateEdit edit = new NavigateEdit();
		edit.setModuleName("admin");
		edit.setDocumentName("User");
		executor.executeNavigateEdit(edit);
		verify(executor.selenide).get("?a=e&m=admin&d=User");
	}

	/**
	 * {@code <testSuccess/>} on the sign in page fails as an assertion (so a Verify run records it), except straight after
	 * a logout, or after a login, which keeps its own check.
	 */
	@Test
	void testSuccessFailsOnTheLoginPageExceptAfterLogoutOrLogin() {
		when(Boolean.valueOf(executor.selenide.verifySuccess())).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(executor.selenide.isLoginPage())).thenReturn(Boolean.TRUE);
		when(executor.selenide.getLoginError()).thenReturn(null);
		String head = "<automation uxui=\"desktop\" userAgentType=\"desktop\" testStrategy=\"Verify\" xmlns=\"http://www.skyve.org/xml/sail\">" +
						"<interaction name=\"i\"><method>";
		String tail = "</method></interaction></automation>";
		Automation afterLogout = XMLMetaData.unmarshalSAILString(head + "<logout/><testSuccess/>" + tail);
		Automation afterLogin = XMLMetaData.unmarshalSAILString(head + "<login user=\"a\" password=\"x\"/><testSuccess/>" + tail);
		Automation afterNavigateLink = XMLMetaData.unmarshalSAILString(head + "<navigateLink href=\"login\"/><testSuccess/>" + tail);

		executor.executeAutomation(afterLogout);
		executor.executeAutomation(afterLogin);
		AssertionError e = assertThrows(AssertionError.class, () -> executor.executeAutomation(afterNavigateLink));
		String eMessage = e.getMessage();

		assertTrue(eMessage.contains("expected success, but the browser is on the login page (signed out)"), eMessage);
	}

	/** A signed out step stops the interaction under Verify too, as a missing element does. */
	@Test
	void aSignedOutNavigateStopsTheInteractionUnderVerify() {
		when(Boolean.valueOf(executor.selenide.isLoginPage())).thenReturn(Boolean.TRUE);
		String script = "<automation uxui=\"desktop\" userAgentType=\"desktop\" testStrategy=\"Verify\" xmlns=\"http://www.skyve.org/xml/sail\">" +
							"<interaction name=\"i\"><method><navigateLink href=\"?a=l\"/><comment>never</comment></method></interaction></automation>";
		Automation automation = XMLMetaData.unmarshalSAILString(script);
		AssertionError e = assertThrows(AssertionError.class, () -> executor.executeAutomation(automation));
		String eMessage = e.getMessage();
		assertAll(() -> assertTrue(eMessage.contains("<navigateLink />" + SIGNED_OUT), eMessage),
					() -> verify(executor.selenide, never()).trace("never"));
	}

	/**
	 * A step after which the window shows the server's error page fails, naming the page and its reference, and stops
	 * the interaction: the page has no error message for the step's own success check to find.
	 */
	@Test
	void aStepThatEndsOnTheServerErrorPageFails() {
		AssertionError e = aStepEndsOnTheServerErrorPage("Verify");
		String eMessage = e.getMessage();
		assertTrue(eMessage.contains("step 1 <comment comment=\"first\" />"), eMessage);
	}

	/**
	 * The same under Assert, which stops at the first failure without collecting a report.
	 */
	@Test
	void aStepThatEndsOnTheServerErrorPageFailsUnderAssert() {
		aStepEndsOnTheServerErrorPage("Assert");
	}

	/**
	 * Runs two comment steps where the window shows the error page only once the first has run (the page is checked
	 * after each step, not before), and checks the failure names the page and that the second step never ran.
	 */
	private AssertionError aStepEndsOnTheServerErrorPage(String testStrategy) {
		String errorPage = "http://localhost/skyve/pages/error.jsp?errorReference=r1";
		AtomicBoolean firstRan = new AtomicBoolean();
		doAnswer(i -> {
			firstRan.set(true);
			return null;
		}).when(executor.selenide).trace("first");
		when(executor.selenide.serverErrorPage()).thenAnswer(i -> firstRan.get() ? errorPage : null);
		String script = "<automation uxui=\"desktop\" userAgentType=\"desktop\" testStrategy=\"" + testStrategy + "\" xmlns=\"http://www.skyve.org/xml/sail\">" +
							"<interaction name=\"i\"><method><comment>first</comment><comment>never</comment></method></interaction></automation>";
		Automation automation = XMLMetaData.unmarshalSAILString(script);
		AssertionError e = assertThrows(AssertionError.class, () -> executor.executeAutomation(automation));
		String eMessage = e.getMessage();
		assertAll(() -> assertTrue(firstRan.get(), "the first step did not run"),
					() -> assertTrue(eMessage.contains("sent the browser to its error page " + errorPage), eMessage),
					() -> verify(executor.selenide, never()).trace("never"));
		return e;
	}

	@Test
	void testFailureAfterARefusedUploadChecksTheRefusal() {
		String script = "<automation uxui=\"desktop\" userAgentType=\"desktop\" testStrategy=\"Verify\" xmlns=\"http://www.skyve.org/xml/sail\">" +
							"<interaction name=\"refused\"><method>" +
								"<upload action=\"Up\" file=\"f.txt\" testSuccess=\"false\"/><testFailure message=\"already exists\"/>" +
								"<upload action=\"Up\" file=\"f.txt\" testSuccess=\"false\"/><testFailure message=\"something else\"/>" +
								"<upload action=\"Up\" file=\"f.txt\" testSuccess=\"false\"/><testSuccess/>" +
							"</method></interaction>" +
						"</automation>";
		doAnswer(i -> {
			executor.uploadRefused("The file f.txt already exists");
			return null;
		}).when(executor).executeUpload(any(Upload.class));
		when(executor.selenide.describeMessages()).thenReturn("no messages");

		Automation automation = XMLMetaData.unmarshalSAILString(script);
		AssertionError e = assertThrows(AssertionError.class, () -> executor.executeAutomation(automation));
		String eMessage = e.getMessage();
		assertAll(() -> assertTrue(eMessage.contains("with 2 failure(s)"), eMessage),
					() -> assertTrue(eMessage.contains("containing 'something else' but found: (the upload page said: The file f.txt already exists)"), eMessage),
					() -> assertTrue(eMessage.contains("expected the upload to succeed but it was refused: The file f.txt already exists"), eMessage));
	}

	@Test
	void aSharedRunCarriesTheTokenAndVariablesIntoTheNextAutomation() {
		RunState run = new RunState();
		run.putVariable("number", "7");
		executor.shareRun(run);
		String script = "<automation uxui=\"desktop\" userAgentType=\"desktop\" xmlns=\"http://www.skyve.org/xml/sail\">" +
							"<interaction name=\"i\"><method><login user=\"jane{run}\" password=\"{var:number}\"/></method></interaction>" +
						"</automation>";

		executor.executeAutomation(XMLMetaData.unmarshalSAILString(script));

		verify(executor.selenide).login(null, "jane" + run.getRunToken(), "7", null);
	}

	private static DataGridLink link(Boolean testSuccess) {
		DataGridLink result = new DataGridLink();
		result.setBinding("rows");
		result.setRow(Integer.valueOf(0));
		result.setText("{var:verb} Access");
		result.setTestSuccess(testSuccess);
		return result;
	}

	private static CaptureValue capture(String binding, String variable) {
		CaptureValue result = new CaptureValue();
		result.setBinding(binding);
		result.setVariable(variable);
		return result;
	}

	private static ListGridFilter filter(String column, String value, FilterOperator operator) {
		ListGridFilter result = new ListGridFilter();
		result.setModuleName("kitchensink");
		result.setQueryName("qThings");
		result.setColumn(column);
		result.setValue(value);
		result.setOperator(operator);
		return result;
	}

	private static ListGridSort sort(String column) {
		ListGridSort result = new ListGridSort();
		result.setModuleName("kitchensink");
		result.setQueryName("qThings");
		result.setColumn(column);
		return result;
	}

	/**
	 * Gives the test user's customer a module {@code kitchensink} with a query {@code qThings} whose columns are
	 * {@code name} (filterable, not sortable) and {@code amount} (sortable, not filterable).
	 */
	private Module bindQuery() {
		Module module = mock(Module.class);
		when(fixture.customer.getModule("kitchensink")).thenReturn(module);
		MetaDataQueryDefinition query = mock(MetaDataQueryDefinition.class);
		when(query.getName()).thenReturn("qThings");
		MetaDataQueryProjectedColumn name = mock(MetaDataQueryProjectedColumn.class);
		when(name.getBinding()).thenReturn("name");
		when(Boolean.valueOf(name.isFilterable())).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(name.isSortable())).thenReturn(Boolean.FALSE);
		MetaDataQueryProjectedColumn amount = mock(MetaDataQueryProjectedColumn.class);
		when(amount.getBinding()).thenReturn("amount");
		when(Boolean.valueOf(amount.isFilterable())).thenReturn(Boolean.FALSE);
		when(Boolean.valueOf(amount.isSortable())).thenReturn(Boolean.TRUE);
		List<MetaDataQueryColumn> columns = List.of(name, amount);
		when(query.getColumns()).thenReturn(columns);
		when(module.getMetaDataQuery("qThings")).thenReturn(query);
		return module;
	}

	/** An interaction that a load run's probe was told about. */
	private record Probed(String name, long startNanos, long endNanos, boolean failed, String failure) {
		// a value
	}

	/**
	 * Runs an automation with a load run's probe on this thread, as a virtual user does.
	 *
	 * @return what the probe was told, in order
	 */
	private static List<Probed> probed(Runnable run) {
		List<Probed> result = new ArrayList<>();
		long[] nanos = {0L};
		SailLoadProbe.set(new SailLoadProbe("user01-it001", () -> nanos[0] += 10L,
											(name, start, end, failed, failure) -> result.add(new Probed(name, start, end, failed, failure))));
		try {
			run.run();
		}
		finally {
			SailLoadProbe.set(null);
		}
		return result;
	}

	private static final String GO_BACK = "<interaction name=\"Go back\"><method><navigateBack/></method></interaction>";
	private static final String NOTE = "<interaction name=\"Note\"><method><comment>noted</comment></method></interaction>";

	private static Automation automation(String testStrategy, String interactions) {
		return XMLMetaData.unmarshalSAILString("<automation uxui=\"desktop\" userAgentType=\"desktop\" testStrategy=\"" + testStrategy +
												"\" xmlns=\"http://www.skyve.org/xml/sail\">" + interactions + "</automation>");
	}

	@Test
	void underVerifyALoadRunsProbeGetsEachInteractionWithItsFirstFailure() {
		doThrow(new IllegalStateException("There is no earlier page")).when(executor.selenide).back();
		Automation automation = automation("Verify", GO_BACK + NOTE);

		List<Probed> probed = probed(() -> assertThrows(AssertionError.class, () -> executor.executeAutomation(automation)));

		assertAll(() -> assertEquals(List.of("Go back", "Note"), probed.stream().map(Probed::name).toList()),
					() -> assertTrue(probed.get(0).failed()),
					() -> assertTrue(probed.get(0).failure().startsWith("Interaction \"Go back\" step 1"), probed.get(0).failure()),
					() -> assertTrue(probed.get(0).failure().contains("There is no earlier page"), probed.get(0).failure()),
					() -> assertTrue(probed.get(0).endNanos() > probed.get(0).startNanos(), "timed by the probe's clock"),
					() -> assertFalse(probed.get(1).failed()),
					() -> assertNull(probed.get(1).failure()));
	}

	@Test
	void underAssertALoadRunsProbeGetsTheThrownFailure() {
		doThrow(new IllegalStateException("There is no earlier page")).when(executor.selenide).back();
		Automation automation = automation("Assert", GO_BACK + NOTE);

		List<Probed> probed = probed(() -> assertThrows(AssertionError.class, () -> executor.executeAutomation(automation)));

		assertAll(() -> assertEquals(1, probed.size(), "the automation stops at the failure"),
					() -> assertEquals("Go back", probed.get(0).name()),
					() -> assertTrue(probed.get(0).failed()),
					() -> assertTrue(probed.get(0).failure().contains("There is no earlier page"), probed.get(0).failure()));
	}

	@Test
	void anInteractionThatThrowsSomethingElseIsFailedWithNoMessage() {
		Interaction broken = mock(Interaction.class);
		when(broken.getName()).thenReturn("Broken");
		when(broken.getBefore()).thenThrow(new IllegalStateException("not a step failure"));

		List<Probed> probed = probed(() -> assertThrows(IllegalStateException.class, () -> executor.executeInteraction(broken)));

		assertEquals(List.of(new Probed("Broken", 10L, 20L, true, null)), probed);
	}

	@Test
	void withNoProbeAnInteractionRunsAsBefore() {
		doThrow(new IllegalStateException("There is no earlier page")).when(executor.selenide).back();
		Automation automation = automation("Verify", GO_BACK);
		List<Probed> earlier = probed(() -> {
			// a load run's probe, cleared before this automation runs
		});

		AssertionError e = assertThrows(AssertionError.class, () -> executor.executeAutomation(automation));
		String eMessage = e.getMessage();

		assertAll(() -> assertNull(SailLoadProbe.current()),
					() -> assertTrue(eMessage.contains("There is no earlier page"), eMessage),
					() -> assertTrue(earlier.isEmpty(), "nothing reported to a probe"));
	}

	private static ThreadLocal<AbstractPersistence> threadLocalPersistence() {
		try {
			Field field = AbstractPersistence.class.getDeclaredField("threadLocalPersistence");
			field.setAccessible(true);
			return (ThreadLocal<AbstractPersistence>) field.get(null);
		}
		catch (ReflectiveOperationException e) {
			throw new IllegalStateException(e);
		}
	}

	@Test
	@SuppressWarnings("static-method")
	void anOrderedMembershipsMembersMatchOnlyInOrder() {
		assertAll(() -> assertTrue(InterpretedWebDriverExecutor.membersMatch(List.of("a", "c", "b"), List.of("a", "c", "b"), true)),
					() -> assertFalse(InterpretedWebDriverExecutor.membersMatch(List.of("a", "b", "c"), List.of("a", "c", "b"), true)),
					() -> assertFalse(InterpretedWebDriverExecutor.membersMatch(List.of("a", "c"), List.of("a", "c", "b"), true)));
	}

	@Test
	@SuppressWarnings("static-method")
	void anUnorderedMembershipsMembersMatchInAnyOrder() {
		assertAll(() -> assertTrue(InterpretedWebDriverExecutor.membersMatch(List.of("a", "b", "c"), List.of("c", "a", "b"), false)),
					() -> assertFalse(InterpretedWebDriverExecutor.membersMatch(List.of("a", "b"), List.of("a", "b", "c"), false)),
					() -> assertFalse(InterpretedWebDriverExecutor.membersMatch(List.of("a", "b", "d"), List.of("a", "b", "c"), false)));
	}

	@Test
	@SuppressWarnings("static-method")
	void membershipItemsSplitsTheValueInOrder() {
		assertAll(() -> assertEquals(List.of("Admin - B", "Admin - A"), InterpretedWebDriverExecutor.membershipItems(" Admin - B | Admin - A ")),
					() -> assertEquals(List.of(), InterpretedWebDriverExecutor.membershipItems(null)),
					() -> assertEquals(List.of("x"), InterpretedWebDriverExecutor.membershipItems("x||")));
	}

	/**
	 * Opening, switching or closing windows blurs pages, and a blur can arrive in the step after the switch, so neither
	 * a step that changes windows nor the step after one says the window lost the OS focus; a step in one window still
	 * does.
	 */
	@Test
	void theHarnesssOwnWindowChangesAreNotAFocusLoss() {
		long[] blurs = {0L};
		// every probe sees one more blur than the last, in the same page: a loss whenever before and after are compared
		when(executor.selenide.focusProbe()).thenAnswer(i -> new Selenide.FocusProbe("p1", blurs[0]++, false, true));
		doReturn("first").when(executor).clickLinkIntoNewWindow(any(), eq("Print"));
		doThrow(new IllegalStateException("opened no new window")).when(executor).clickLinkIntoNewWindow(any(), eq("Nothing"));
		doThrow(new IllegalStateException("There is no earlier page")).when(executor.selenide).back();
		String script = "<automation uxui=\"desktop\" userAgentType=\"desktop\" testStrategy=\"Verify\" xmlns=\"http://www.skyve.org/xml/sail\">" +
							"<interaction name=\"after a new window\"><method><navigateLink text=\"Print\" window=\"new\"/><navigateBack/></method></interaction>" +
							"<interaction name=\"opening a window\"><method><navigateLink text=\"Nothing\" window=\"new\"/></method></interaction>" +
							"<interaction name=\"one window\"><method><comment>c</comment><navigateBack/></method></interaction>" +
						"</automation>";

		Automation automation = XMLMetaData.unmarshalSAILString(script);
		AssertionError e = assertThrows(AssertionError.class, () -> executor.executeAutomation(automation));
		String eMessage = e.getMessage();

		String[] failures = eMessage.split("\n  - ");
		assertAll(() -> assertEquals(4, failures.length, eMessage),
					() -> assertTrue(failures[1].startsWith("Interaction \"after a new window\" step 2"), failures[1]),
					() -> assertFalse(failures[1].contains("lost the OS focus"), failures[1]),
					() -> assertTrue(failures[2].startsWith("Interaction \"opening a window\" step 1"), failures[2]),
					() -> assertFalse(failures[2].contains("lost the OS focus"), failures[2]),
					() -> assertTrue(failures[3].startsWith("Interaction \"one window\" step 2"), failures[3]),
					() -> assertTrue(failures[3].contains("the browser window lost the OS focus during this step (1 time)"), failures[3]));
	}

	@Test
	@SuppressWarnings("static-method")
	void aFocusLossDuringTheStepIsNoted() {
		Selenide.FocusProbe before = new Selenide.FocusProbe("p1", 2, false, true);
		Selenide.FocusProbe after = new Selenide.FocusProbe("p1", 4, false, true);
		assertEquals("the browser window lost the OS focus during this step (2 times); hint",
						InterpretedWebDriverExecutor.focusNote(before, after, "hint"));
		assertEquals("the browser window lost the OS focus during this step (1 time); hint",
						InterpretedWebDriverExecutor.focusNote(before, new Selenide.FocusProbe("p1", 3, false, true), "hint"));
	}

	@Test
	@SuppressWarnings("static-method")
	void noFocusLossSaysNothing() {
		Selenide.FocusProbe probe = new Selenide.FocusProbe("p1", 2, false, true);
		assertAll(() -> assertEquals(null, InterpretedWebDriverExecutor.focusNote(probe, probe, "hint")),
					() -> assertEquals(null, InterpretedWebDriverExecutor.focusNote(probe, null, "hint")),
					() -> assertEquals(null, InterpretedWebDriverExecutor.focusNote(null, null, "hint")));
	}

	@Test
	@SuppressWarnings("static-method")
	void aNewPageCountsAsUnknownNotAsNoLoss() {
		Selenide.FocusProbe before = new Selenide.FocusProbe("p1", 5, false, true);
		// a page load during the step: a new token, or a counter installed only by the failure's probe
		assertAll(() -> assertEquals(null, InterpretedWebDriverExecutor.focusNote(before, new Selenide.FocusProbe("p2", 7, false, true), "hint")),
					() -> assertEquals(null, InterpretedWebDriverExecutor.focusNote(before, new Selenide.FocusProbe("p1", 9, true, true), "hint")),
					() -> assertEquals(null, InterpretedWebDriverExecutor.focusNote(null, new Selenide.FocusProbe("p1", 9, false, true), "hint")),
					() -> assertEquals("the browser window did not have the OS focus when this step failed; hint",
										InterpretedWebDriverExecutor.focusNote(before, new Selenide.FocusProbe("p2", 0, true, false), "hint")));
	}

	/** The scripts the mocked browser was asked to run, with their {@code sail} argument, in order. */
	private final List<String> scripts = new ArrayList<>();
	private final List<Map<String, Object>> sailArguments = new ArrayList<>();
	/** The mocked browser's script timeouts. */
	private Timeouts timeouts;

	/**
	 * Gives the executor a mocked browser whose scripts answer, in turn, with the results given (a {@link RuntimeException}
	 * result is thrown); the last answers every later script. The script timeout starts at 30 seconds, and the settings'
	 * timeout is 5 seconds. The executor's waits are real, polling the mocked browser.
	 */
	private JavascriptExecutor browser(Object... results) {
		WebDriver driver = mock(WebDriver.class, withSettings().extraInterfaces(JavascriptExecutor.class));
		WebDriver.Options options = mock(WebDriver.Options.class);
		timeouts = mock(Timeouts.class);
		when(driver.manage()).thenReturn(options);
		when(options.timeouts()).thenReturn(timeouts);
		when(timeouts.getScriptTimeout()).thenReturn(Duration.ofSeconds(30));
		JavascriptExecutor js = (JavascriptExecutor) driver;
		int[] next = {0};
		when(js.executeScript(anyString(), any())).thenAnswer(i -> {
			scripts.add(i.getArgument(0));
			sailArguments.add((Map<String, Object>) i.getArgument(1));
			Object result = results[Math.min(next[0]++, results.length - 1)];
			if (result instanceof RuntimeException e) {
				throw e;
			}
			return result;
		});
		executor.selenide.driver = driver;
		when(executor.selenide.timeout()).thenReturn(Duration.ofSeconds(5));
		doCallRealMethod().when(executor.selenide).waitFor(any(Duration.class), any(Duration.class), any());
		return js;
	}

	private static Execute execute(String script, String variable) {
		Execute result = new Execute();
		result.setScript(script);
		result.setVariable(variable);
		return result;
	}

	private static Call call(String className, String variable, String... namesAndValues) {
		Call result = new Call();
		result.setClassName(className);
		result.setVariable(variable);
		for (int i = 0; i < namesAndValues.length; i += 2) {
			CallParameter parameter = new CallParameter();
			parameter.setName(namesAndValues[i]);
			parameter.setValue(namesAndValues[i + 1]);
			result.getParameters().add(parameter);
		}
		return result;
	}

	@Test
	void eachScriptStepRunsItsBodyAsAFunctionOfACopyOfTheRunTokenAndVariables() {
		browser(Boolean.TRUE);
		executor.putVariable("who", "Jane");
		String token = executor.getRunToken();

		execute("return sail.run;", null).execute(executor);
		ExecuteAsync async = new ExecuteAsync();
		async.setScript("await null; // ends with a line comment");
		async.execute(executor);
		WaitFor wait = new WaitFor();
		wait.setScript("return sail.vars.who;");
		wait.execute(executor);
		TestScript test = new TestScript();
		test.setScript("return {run} = 1;");
		test.execute(executor);
		Map<String, String> vars = (Map<String, String>) sailArguments.get(0).get("vars");
		vars.put("who", "changed by the page");

		assertAll(() -> assertEquals("return (function (sail) { return sail.run;\n}).apply(this, arguments);", scripts.get(0), "execute"),
					() -> assertEquals("return (async function (sail) { await null; // ends with a line comment\n}).apply(this, arguments);", scripts.get(1), "executeAsync"),
					() -> assertEquals("return (async function (sail) { return sail.vars.who;\n}).apply(this, arguments).then(function (result) { return !! result; });",
										scripts.get(2), "waitFor"),
					() -> assertEquals("return (async function (sail) { return {run} = 1;\n}).apply(this, arguments).then(function (result) { return !! result; });",
										scripts.get(3), "testScript: the body is not substituted"),
					() -> assertEquals(Map.of("run", token, "vars", Map.of("who", "Jane")), sailArguments.get(1), "the sail argument"),
					() -> assertEquals("Jane", executor.getVariable("who"), "the page's change to its copy"),
					() -> verify(executor.selenide).trace("Execute return sail.run;"),
					() -> verify(executor.selenide).trace("Execute async await null; // ends with a line comment"),
					() -> verify(executor.selenide).trace("Wait for return sail.vars.who;"),
					() -> verify(executor.selenide).trace("Test script return {run} = 1;"));
	}

	@Test
	void eachScriptRunSetsTheScriptTimeoutToTheStepsAndRestoresItEvenWhenItTimesOut() {
		browser(null, new ScriptTimeoutException("script timeout"));
		execute("window.x = 1;", null).execute(executor);
		ExecuteAsync async = new ExecuteAsync();
		async.setScript("await new Promise(() => {});");
		async.setTimeoutMillis(Integer.valueOf(300));
		IllegalStateException e = assertThrows(IllegalStateException.class, () -> async.execute(executor));

		InOrder order = inOrder(timeouts);
		assertAll(() -> assertEquals("<executeAsync /> did not settle within 300 ms", e.getMessage(), "message"),
					() -> assertTrue(e.getCause() instanceof ScriptTimeoutException, "cause"),
					() -> order.verify(timeouts).scriptTimeout(Duration.ofSeconds(5)),
					() -> order.verify(timeouts).scriptTimeout(Duration.ofSeconds(30)),
					() -> order.verify(timeouts).scriptTimeout(Duration.ofMillis(300)),
					() -> order.verify(timeouts).scriptTimeout(Duration.ofSeconds(30)));
	}

	@Test
	void executeExecuteAsyncAndCallKeepTheirResultAsTextAndFailWithoutOne() {
		browser(Long.valueOf(42), Boolean.TRUE, null);
		execute("return 42;", "answer").execute(executor);
		ExecuteAsync async = new ExecuteAsync();
		async.setScript("return true;");
		async.setVariable("ok");
		async.execute(executor);
		call("org.skyve.sail.EchoCall", "echo", "text", "made {run} for {var:answer}").execute(executor);
		String token = executor.getRunToken();

		Execute none = execute("return undefined;", "missing");
		IllegalStateException noScriptValue = assertThrows(IllegalStateException.class, () -> none.execute(executor));
		ExecuteAsync noneAsync = new ExecuteAsync();
		noneAsync.setScript("return null;");
		noneAsync.setVariable("missing");
		IllegalStateException noAsyncValue = assertThrows(IllegalStateException.class, () -> noneAsync.execute(executor));
		Call noText = call("org.skyve.sail.EchoCall", "missing");
		IllegalStateException noCallValue = assertThrows(IllegalStateException.class, () -> noText.execute(executor));

		assertAll(() -> assertEquals("42", executor.getVariable("answer"), "execute"),
					() -> assertEquals("true", executor.getVariable("ok"), "executeAsync"),
					() -> assertEquals("made " + token + " for 42", executor.getVariable("echo"), "call, with its parameter substituted"),
					() -> assertEquals("<execute variable=\"missing\" /> gave no value to keep in {var:missing}", noScriptValue.getMessage(), "execute without a value"),
					() -> assertEquals("<executeAsync variable=\"missing\" /> gave no value to keep in {var:missing}", noAsyncValue.getMessage(), "executeAsync without a value"),
					() -> assertEquals("<call className=\"org.skyve.sail.EchoCall\" variable=\"missing\" /> gave no value to keep in {var:missing}",
										noCallValue.getMessage(), "call without a value"),
					() -> assertNull(executor.getVariable("missing"), "nothing kept"),
					() -> verify(executor.selenide).trace("Keep '42' in {var:answer}"),
					() -> verify(executor.selenide).trace("Call org.skyve.sail.EchoCall with the parameters [text]"));
	}

	@Test
	void waitForPollsUntilTheScriptHoldsAndCountsAThrowingPollAsFalse() {
		browser(Boolean.FALSE, new JavascriptException("javascript error: not yet"), new WebDriverException("between pages"), Boolean.TRUE);
		WaitFor wait = new WaitFor();
		wait.setScript("return window._sailReady;");
		wait.setTimeoutMillis(Integer.valueOf(5000));
		wait.execute(executor);
		assertEquals(4, scripts.size());
	}

	@Test
	void aLostBrowserFailsAWaitOrATestScriptAtOnce() {
		browser(new NoSuchSessionException("invalid session id"));
		WaitFor wait = new WaitFor();
		wait.setScript("return true;");
		wait.setTimeoutMillis(Integer.valueOf(5000));
		TestScript test = new TestScript();
		test.setScript("return true;");
		IllegalStateException waitLost = assertThrows(IllegalStateException.class, () -> wait.execute(executor), "waitFor");
		IllegalStateException testLost = assertThrows(IllegalStateException.class, () -> test.execute(executor), "testScript");
		int afterSession = scripts.size();
		// the wait ignores a NotFoundException, which NoSuchWindowException is: it must still fail at once
		browser(new NoSuchWindowException("no such window"));
		TestScript timed = new TestScript();
		timed.setScript("return true;");
		timed.setTimeoutMillis(Integer.valueOf(5000));
		IllegalStateException windowLost = assertThrows(IllegalStateException.class, () -> timed.execute(executor), "timed testScript");
		String windowLostMessage = windowLost.getMessage();
		assertAll(() -> assertTrue(waitLost.getCause() instanceof NoSuchSessionException, "waitFor's cause"),
					() -> assertTrue(testLost.getCause() instanceof NoSuchSessionException, "testScript's cause"),
					() -> assertTrue(windowLostMessage.startsWith("The browser's window or session is gone: NoSuchWindowException"), windowLostMessage),
					() -> assertEquals(2, afterSession, "one run each"),
					() -> assertEquals(3, scripts.size(), "one run of the timed testScript"));
	}

	@Test
	void waitForFailsAtItsTimeoutWithTheFirstLineAndTheLastErrorAndRunsUnderEveryStrategy() {
		browser(new JavascriptException("javascript error: not yet\n  (Session info: chrome=158)"));
		String timesOut = "<waitFor timeoutMillis=\"300\"><![CDATA[return window._sailReady;\nreturn false;]]></waitFor>";
		List<AssertionError> errors = new ArrayList<>();
		for (String strategy : new String[] {"Assert", "Verify", "None"}) {
			Automation automation = automation(strategy, "<interaction name=\"wait\"><method>" + timesOut + "</method></interaction>");
			errors.add(assertThrows(AssertionError.class, () -> executor.executeAutomation(automation), strategy));
		}
		String reason = "IllegalStateException: <waitFor /> did not hold within 300 ms: return window._sailReady;" +
							"; the last poll threw: JavascriptException: javascript error: not yet";
		assertAll(errors.stream().map(e -> () -> assertTrue(e.getMessage().contains(reason), e::getMessage)));
	}

	@Test
	void testScriptFollowsTheStrategyWithItsMessageOrFirstLine() {
		browser(Boolean.FALSE);
		// each automation is a run of its own: the variable is supplied to every one
		executor.useSettings(SailSettings.resolve(SailSettings.Environment.none(), List.of(SailSettings.code().variable("echo", "made").layer())));
		String fails = "<interaction name=\"test\"><method>" +
							"<testScript message=\"echo {var:echo} {run}\">return false;</testScript>" +
							"<testScript>return 0;\nreturn 1;</testScript>" +
							"<comment>after the tests</comment>" +
						"</method></interaction>";
		Automation assertFails = automation("Assert", fails);
		AssertionError asserted = assertThrows(AssertionError.class, () -> executor.executeAutomation(assertFails));
		String assertedMessage = asserted.getMessage();
		String token = executor.getRunToken();
		Automation verifyFails = automation("Verify", fails);
		AssertionError verified = assertThrows(AssertionError.class, () -> executor.executeAutomation(verifyFails));
		String verifiedMessage = verified.getMessage();
		int runs = scripts.size();
		executor.executeAutomation(automation("None", fails));

		assertAll(() -> assertTrue(assertedMessage.contains(": echo made " + token), assertedMessage),
					() -> assertTrue(verifiedMessage.contains("with 2 failure(s)"), verifiedMessage),
					() -> assertTrue(verifiedMessage.contains(": <testScript /> did not hold: return 0;"), verifiedMessage),
					() -> verify(executor.selenide, times(2)).trace("after the tests"),
					() -> assertEquals(runs, scripts.size(), "None runs no test script"));
	}

	@Test
	void testScriptRunsOnceWithoutATimeoutAndPollsWithOneAndCountsAThrowAsFalse() {
		browser(Boolean.FALSE, Boolean.TRUE);
		TestScript once = new TestScript();
		once.setScript("return window._sailReady;");
		assertThrows(AssertionError.class, () -> once.execute(executor));
		int afterOnce = scripts.size();
		scripts.clear();
		browser(Boolean.FALSE, Boolean.TRUE);
		TestScript polled = new TestScript();
		polled.setScript("return window._sailReady;");
		polled.setTimeoutMillis(Integer.valueOf(5000));
		polled.execute(executor);
		int afterPolling = scripts.size();
		browser(new JavascriptException("javascript error: boom"));
		TestScript throwing = new TestScript();
		throwing.setScript("throw new Error('boom');");
		throwing.setTimeoutMillis(Integer.valueOf(300));
		AssertionError threw = assertThrows(AssertionError.class, () -> throwing.execute(executor));
		String threwMessage = threw.getMessage();

		assertAll(() -> assertEquals(1, afterOnce, "without a timeout"),
					() -> assertEquals(2, afterPolling, "with a timeout"),
					() -> assertTrue(threwMessage.contains(": <testScript /> did not hold: throw new Error('boom');; it threw: JavascriptException: javascript error: boom"),
										threwMessage));
	}

	@Test
	void aScriptThatThrowsOrRejectsIsAStepThatThrowsUnderEveryStrategy() {
		browser(new JavascriptException("javascript error: boom"));
		String throwing = "<interaction name=\"scripts\"><method><execute>throw new Error('boom');</execute><comment>after execute</comment></method></interaction>" +
							"<interaction name=\"async\"><method><executeAsync>throw new Error('boom');</executeAsync><comment>after executeAsync</comment></method></interaction>" +
							"<interaction name=\"next\"><method><comment>next interaction</comment></method></interaction>";
		Automation assertThrowing = automation("Assert", throwing);
		AssertionError asserted = assertThrows(AssertionError.class, () -> executor.executeAutomation(assertThrowing));
		String assertedMessage = asserted.getMessage();
		Automation verifyThrowing = automation("Verify", throwing);
		AssertionError verified = assertThrows(AssertionError.class, () -> executor.executeAutomation(verifyThrowing));
		String verifiedMessage = verified.getMessage();
		Automation noneThrowing = automation("None", throwing);
		AssertionError none = assertThrows(AssertionError.class, () -> executor.executeAutomation(noneThrowing));
		String noneMessage = none.getMessage();

		assertAll(() -> assertTrue(assertedMessage.contains("JavascriptException: javascript error: boom"), assertedMessage),
					() -> assertTrue(verifiedMessage.contains("with 2 failure(s)"), verifiedMessage),
					() -> assertTrue(noneMessage.contains("JavascriptException: javascript error: boom"), noneMessage),
					() -> verify(executor.selenide, never()).trace("after execute"),
					() -> verify(executor.selenide, never()).trace("after executeAsync"),
					() -> verify(executor.selenide, times(1)).trace("next interaction"));
	}

	@Test
	void underVerifyACallsAssertionErrorIsRecordedAndTheInteractionGoesOnButAnyOtherExceptionEndsIt() {
		browser(Boolean.TRUE);
		String calls = "<interaction name=\"assert\"><method>" +
							"<call className=\"org.skyve.sail.EchoCall\"><parameter name=\"text\" value=\"a\"/><parameter name=\"fail\" value=\"assert\"/></call>" +
							"<comment>after the assertion</comment></method></interaction>" +
						"<interaction name=\"error\"><method>" +
							"<call className=\"org.skyve.sail.EchoCall\"><parameter name=\"text\" value=\"e\"/><parameter name=\"fail\" value=\"error\"/></call>" +
							"<comment>after the error</comment></method></interaction>";
		Automation verifyCalls = automation("Verify", calls);
		AssertionError verified = assertThrows(AssertionError.class, () -> executor.executeAutomation(verifyCalls));
		String verifiedMessage = verified.getMessage();
		Automation assertCalls = automation("Assert", calls);
		AssertionError asserted = assertThrows(AssertionError.class, () -> executor.executeAutomation(assertCalls));
		String assertedMessage = asserted.getMessage();
		Automation noneCalls = automation("None", calls);
		AssertionError none = assertThrows(AssertionError.class, () -> executor.executeAutomation(noneCalls));
		String noneMessage = none.getMessage();

		assertAll(() -> assertTrue(verifiedMessage.contains("with 2 failure(s)"), verifiedMessage),
					() -> assertTrue(verifiedMessage.contains(": <call className=\"org.skyve.sail.EchoCall\" /> failed: EchoCall was asked to fail an assertion on a"),
										verifiedMessage),
					() -> assertTrue(verifiedMessage.contains(": IllegalStateException: <call className=\"org.skyve.sail.EchoCall\" /> threw IllegalStateException: EchoCall was asked to throw on e"),
										verifiedMessage),
					() -> assertTrue(assertedMessage.contains("failed: EchoCall was asked to fail an assertion on a"), assertedMessage),
					() -> assertTrue(noneMessage.contains("threw IllegalStateException: EchoCall was asked to throw on e"), noneMessage),
					() -> verify(executor.selenide, times(2)).trace("after the assertion"),
					() -> verify(executor.selenide, never()).trace("after the error"));
	}

	/** What {@link SkippingCall} skips the test with. */
	private static final String SKIP = "SkippingCall needs NETWORK_CONDITIONS, which firefox doesn't support";

	/**
	 * A call that needs what the browser can't do skips the test under every strategy, with the call's own exception,
	 * and nothing after it runs: not the rest of its interaction, nor the next interaction.
	 */
	@Test
	void aCallThatSkipsTheTestSkipsItUnderEveryStrategyAndNoLaterStepRuns() {
		browser(Boolean.TRUE);
		String skipping = "<interaction name=\"skip\"><method>" +
							"<call className=\"" + SkippingCall.class.getName() + "\"/>" +
							"<comment>after the skip</comment></method></interaction>" +
						"<interaction name=\"next\"><method><comment>next interaction</comment></method></interaction>";
		List<Executable> checks = new ArrayList<>();
		for (String strategy : new String[] {"Assert", "Verify", "None"}) {
			Automation automation = automation(strategy, skipping);
			TestAbortedException e = assertThrows(TestAbortedException.class, () -> executor.executeAutomation(automation), strategy);
			checks.add(() -> assertSame(SailCapabilityUnavailableException.class, e.getClass(), strategy + ": the call's own exception"));
			checks.add(() -> assertEquals(SKIP, e.getMessage(), strategy));
		}
		checks.add(() -> verify(executor.selenide, never()).trace("after the skip"));
		checks.add(() -> verify(executor.selenide, never()).trace("next interaction"));
		assertAll(checks.stream());
	}

	/**
	 * Under Verify, a failure recorded before a call skips the test wins: the test fails with it, its message says the
	 * test was then skipped, and nothing after the skip runs.
	 */
	@Test
	void underVerifyAFailureRecordedBeforeASkipWinsAndNoLaterStepRuns() {
		browser(Boolean.TRUE);
		String calls = "<interaction name=\"fail then skip\"><method>" +
							"<call className=\"org.skyve.sail.EchoCall\"><parameter name=\"text\" value=\"a\"/><parameter name=\"fail\" value=\"assert\"/></call>" +
							"<comment>after the assertion</comment>" +
							"<call className=\"" + SkippingCall.class.getName() + "\"/>" +
							"<comment>after the skip</comment></method></interaction>" +
						"<interaction name=\"next\"><method><comment>next interaction</comment></method></interaction>";
		Automation automation = automation("Verify", calls);

		AssertionError e = assertThrows(AssertionError.class, () -> executor.executeAutomation(automation));

		String message = e.getMessage();
		assertAll(() -> assertTrue(message.startsWith("SAIL automation failed with 1 failure(s):"), message),
					() -> assertTrue(message.contains("> failed: EchoCall was asked to fail an assertion on a"), message),
					() -> assertTrue(message.endsWith("\nThen a step skipped the test, so no later step ran: " + SKIP), message),
					() -> assertTrue(Stream.of(e.getSuppressed()).anyMatch(SailCapabilityUnavailableException.class::isInstance),
										"the skip is attached"),
					() -> verify(executor.selenide, times(1)).trace("after the assertion"),
					() -> verify(executor.selenide, never()).trace("after the skip"),
					() -> verify(executor.selenide, never()).trace("next interaction"));
	}

	@Test
	void aCallFailsForAClassThatCannotBeLoadedIsNotASailCallOrCannotBeConstructedOrADuplicateParameter() {
		browser(Boolean.TRUE);
		Call missing = call("org.skyve.sail.NoSuchCall", null);
		Call notACall = call("java.lang.String", null);
		Call notConstructible = call("org.skyve.metadata.sail.execution.SailCall", null);
		Call duplicate = call("org.skyve.sail.EchoCall", null, "text", "a", "text", "b");
		assertAll(() -> assertTrue(assertThrows(MetaDataException.class, () -> missing.execute(executor)).getMessage()
										.startsWith("<call className=\"org.skyve.sail.NoSuchCall\" /> names a class that cannot be loaded: java.lang.ClassNotFoundException"),
									"missing"),
					() -> assertEquals("<call className=\"java.lang.String\" /> names a class that is not a org.skyve.metadata.sail.execution.SailCall",
										assertThrows(MetaDataException.class, () -> notACall.execute(executor)).getMessage(), "not a SailCall"),
					() -> assertTrue(assertThrows(MetaDataException.class, () -> notConstructible.execute(executor)).getMessage()
										.startsWith("<call className=\"org.skyve.metadata.sail.execution.SailCall\" /> names a class that cannot be constructed with a public no-argument constructor: java.lang.NoSuchMethodException"),
									"not constructible"),
					() -> assertEquals("<call className=\"org.skyve.sail.EchoCall\" /> has more than one <parameter name=\"text\" />",
										assertThrows(MetaDataException.class, () -> duplicate.execute(executor)).getMessage(), "duplicate parameter"));
	}

	@Test
	void aCallWhoseConstructorThrowsFailsNamingTheConstructorsException() {
		browser(Boolean.TRUE);
		Call throwing = call(ThrowingConstructorCall.class.getName(), null);
		MetaDataException e = assertThrows(MetaDataException.class, () -> throwing.execute(executor));
		assertEquals("<call className=\"org.skyve.sail.InterpretedWebDriverExecutorTest$ThrowingConstructorCall\" /> names a class whose constructor threw " +
						"java.lang.IllegalStateException: no call today",
						e.getMessage());
	}

	@Test
	void aHarnessFailureInACallIsAStepThatThrowsNotTheCallsAssertion() {
		browser(Boolean.FALSE);
		String className = HarnessFailureCall.class.getName();
		String selenide = "<interaction name=\"selenide\"><method>" +
							"<call className=\"" + className + "\"><parameter name=\"fail\" value=\"selenide\"/></call>" +
							"<comment>after the Selenide failure</comment></method></interaction>";
		Automation verifySelenide = automation("Verify", selenide);
		AssertionError verified = assertThrows(AssertionError.class, () -> executor.executeAutomation(verifySelenide));
		String verifiedMessage = verified.getMessage();
		String step = "<interaction name=\"step\"><method><call className=\"" + className + "\"/></method></interaction>";
		Automation assertStep = automation("Assert", step);
		AssertionError asserted = assertThrows(AssertionError.class, () -> executor.executeAutomation(assertStep));
		String message = asserted.getMessage();

		assertAll(() -> assertTrue(verifiedMessage.contains("> threw UIAssertionError: element not found"), verifiedMessage),
					() -> verify(executor.selenide, never()).trace("after the Selenide failure"),
					() -> assertTrue(message.startsWith("Interaction \"step\" step 1 "), message),
					() -> assertTrue(message.contains(": <testScript /> did not hold: return false;"), message),
					() -> assertEquals(message.indexOf("Interaction \""), message.lastIndexOf("Interaction \""), "described once: " + message),
					() -> assertFalse(message.contains("> failed: "), "not the call's own assertion: " + message));
	}

	/** The configuration that {@link RestartCall} restarts the leg's browser on. */
	private static final BrowserConfiguration RESTART_ON = new BrowserConfiguration().baseUrl("http://localhost:1/skyve/").profile(Path.of("target", "restart-on"));

	/** A {@link SailCall} that restarts the leg's browser on {@link #RESTART_ON}, through the executor's Selenide. */
	public static final class RestartCall implements SailCall {
		@Override
		public String call(Map<String, String> parameters, Executor executor) {
			Selenide<?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?> selenide = ((InterpretedWebDriverExecutor<?, ?>) executor).getSelenide();
			SailSettings settings = java.util.Objects.requireNonNull(selenide.getSettings());
			selenide.stopBrowser();
			selenide.startBrowser(RESTART_ON, settings);
			return null;
		}
	}

	/** A call that restarts the leg's browser on another profile leaves the Selenide with it, for the next leg to compare with. */
	@Test
	void aCallRestartsTheLegsBrowserOnAnotherProfileThroughTheExecutorsSelenide() {
		List<String> events = new ArrayList<>();
		BrowserConfiguration first = new BrowserConfiguration().baseUrl("http://localhost:1/skyve/").profile(Path.of("target", "restart-from"));
		SailSettings settings = first.resolve(SailSettings.Environment.none());
		SmartClientSelenide fake = new SmartClientSelenide() {
			@Override
			public void startBrowser(BrowserConfiguration c, SailSettings r) {
				recordStart(c, r);
				events.add("start");
			}

			@Override
			public void stopBrowser() {
				events.add("stop");
			}
		};
		fake.startBrowser(first, settings);
		events.clear();
		executor.selenide = fake;

		call(RestartCall.class.getName(), null).execute(executor);

		assertAll(() -> assertSame(fake, executor.getSelenide(), "the executor's Selenide"),
					() -> assertEquals(List.of("stop", "start"), events),
					() -> assertSame(RESTART_ON, fake.getConfiguration(), "restarted on the call's configuration"),
					() -> assertNull(fake.browserChange(settings, RESTART_ON), "the next leg asking for it reuses the browser"),
					() -> assertNotNull(fake.browserChange(settings, first), "the next leg asking for the first profile does not"));
	}

	/**
	 * A {@link SailCall} that needs network conditions from a browser that has none (a fake control of a browser with no
	 * capabilities), so it skips the test.
	 */
	public static final class SkippingCall implements SailCall {
		@Override
		public String call(Map<String, String> parameters, Executor executor) {
			new FakeBrowserControl("firefox").require(NetworkConditions.class, "SkippingCall").offline();
			return "ran";
		}
	}

	/** A {@link SailCall} that cannot be constructed: its constructor throws. */
	public static final class ThrowingConstructorCall implements SailCall {
		/**
		 * Throws.
		 */
		public ThrowingConstructorCall() {
			throw new IllegalStateException("no call today");
		}

		@Override
		public String call(Map<String, String> parameters, Executor executor) {
			return null;
		}
	}

	/**
	 * A {@link SailCall} that fails as the harness does: a Selenide check with {@code fail="selenide"}, otherwise a
	 * false {@code <testScript/>} that it runs through the executor.
	 */
	public static final class HarnessFailureCall implements SailCall {
		@Override
		public String call(Map<String, String> parameters, Executor executor) {
			if ("selenide".equals(parameters.get("fail"))) {
				throw new UIAssertionError("element not found", "visible", "absent");
			}
			TestScript test = new TestScript();
			test.setScript("return false;");
			test.execute(executor);
			return "ran";
		}
	}

	@Test
	void getDriverGivesTheBrowser() {
		browser(Boolean.TRUE);
		assertSame(executor.selenide.driver, executor.getDriver());
	}

	// ---- procedures, media, settings, failure reports and the steps that only navigate

	/** The automation's and the interaction's procedures run around their steps, in order. */
	@Test
	void theBeforeAndAfterProceduresRunAroundTheStepsInOrder() {
		Automation automation = automation("Assert", "<before><comment>automation before</comment></before>" +
								"<interaction name=\"i\"><before><comment>interaction before</comment></before>" +
								"<method><comment>the step</comment></method>" +
								"<after><comment>interaction after</comment></after></interaction>" +
								"<after><comment>automation after</comment></after>");
		executor.executeAutomation(automation);
		InOrder order = inOrder(executor.selenide);
		order.verify(executor.selenide).trace("automation before");
		order.verify(executor.selenide).trace("interaction before");
		order.verify(executor.selenide).trace("the step");
		order.verify(executor.selenide).trace("interaction after");
		order.verify(executor.selenide).trace("automation after");
	}

	/** An interaction's after procedure runs even when its steps failed, under Verify. */
	@Test
	void anInteractionsAfterProcedureRunsEvenWhenItsStepsFailed() {
		doThrow(new IllegalStateException("There is no earlier page")).when(executor.selenide).back();
		Automation automation = automation("Verify", "<interaction name=\"i\"><method><navigateBack/></method>" +
								"<after><comment>cleaning up</comment></after></interaction>");
		assertThrows(AssertionError.class, () -> executor.executeAutomation(automation));
		verify(executor.selenide).trace("cleaning up");
	}

	/** The film strip records each step's outcome: a failed check, a skipped test, a step that threw, and one that passed. */
	@Test
	void theFilmStripRecordsEachStepsOutcome(@TempDir Path directory) throws IOException {
		executor.useSettings(SailSettings.resolve(SailSettings.Environment.none(), List.of(SailSettings.code().snapshotDir(directory).layer())));
		browser(Boolean.FALSE);
		Automation failedCheck = automation("Assert", "<interaction name=\"check\"><method><testScript>return false;</testScript></method></interaction>");
		Automation skipped = automation("Assert", "<interaction name=\"skip\"><method><call className=\"" + SkippingCall.class.getName() + "\"/></method></interaction>");
		Automation threw = automation("Assert", "<interaction name=\"threw\"><method><execute>throw new Error('boom');</execute></method></interaction>");
		Automation passed = automation("Assert", "<interaction name=\"passed\"><method><comment>fine</comment></method></interaction>");
		doThrow(new IllegalStateException("script broke")).when(executor.selenide).pause(anyLong());
		Automation pausing = automation("Assert", "<interaction name=\"pausing\"><method><pause millis=\"1\"/></method></interaction>");
		assertThrows(AssertionError.class, () -> executor.executeAutomation(failedCheck));
		assertThrows(TestAbortedException.class, () -> executor.executeAutomation(skipped));
		assertThrows(AssertionError.class, () -> executor.executeAutomation(pausing));
		executor.executeAutomation(passed);
		assertNotNull(threw);
		List<String> strips = new ArrayList<>();
		try (Stream<Path> runs = Files.list(directory)) {
			for (Path run : runs.filter(Files::isDirectory).toList()) {
				strips.add(Files.readString(run.resolve("index.html")));
			}
		}
		String all = String.join("\n", strips);
		assertAll(() -> assertEquals(4, strips.size()),
					() -> assertTrue(all.contains("&lt;testScript /&gt; did not hold: return false;"), "the failed check"),
					() -> assertTrue(all.contains("skipped: " + SKIP.replace("'", "&#39;")), "the skipped test"),
					() -> assertTrue(all.contains("IllegalStateException: script broke"), "the step that threw"));
	}

	/** The settings are the browser's when none were given, and the settings outside code when the browser has none. */
	@Test
	@SuppressWarnings("static-method")
	void theSettingsFallBackToTheBrowsersThenToTheEnvironments() {
		InterpretedWebDriverExecutor<SmartClientAutomationContext, SmartClientSelenide> fresh =
				mock(InterpretedWebDriverExecutor.class, withSettings().useConstructor().defaultAnswer(CALLS_REAL_METHODS));
		fresh.selenide = mock(SmartClientSelenide.class);
		when(fresh.selenide.getSettings()).thenReturn(SailSettings.resolve(SailSettings.Environment.none(),
																			List.of(SailSettings.code().testStrategy(TestStrategy.Verify).layer())));
		TestStrategy browsers = fresh.getTestStrategy();
		when(fresh.selenide.getSettings()).thenReturn(null);
		TestStrategy environments = withEmptyHome(() -> fresh.getTestStrategy());
		assertAll(() -> assertEquals(TestStrategy.Verify, browsers, "the browser's settings, with a strategy in code, decide"),
					() -> assertNull(environments, "no automation has started and nothing overrides"));
	}

	/** The strategy override is read from the settings outside code. */
	@Test
	@SuppressWarnings("static-method")
	void theStrategyOverrideIsReadFromTheSystemSettings() {
		String key = SailSettings.TEST_STRATEGY;
		assertAll(() -> assertEquals(TestStrategy.Verify, withEmptyHome(() -> {
						System.setProperty(key, "Verify");
						return InterpretedWebDriverExecutor.testStrategyOverride();
					})),
					() -> assertNull(withEmptyHome(InterpretedWebDriverExecutor::testStrategyOverride)));
	}

	/**
	 * Runs something that reads the settings outside code with no {@code sail.*} system properties and no properties file
	 * in the user's home (see {@link JvmSettings}). The home is a folder made for the run and deleted after it.
	 */
	private static <T> T withEmptyHome(java.util.function.Supplier<T> action) {
		try {
			Path home = Files.createTempDirectory("sail-home");
			try {
				return JvmSettings.isolated(home, action);
			}
			finally {
				Files.delete(home);
			}
		}
		catch (IOException e) {
			throw new java.io.UncheckedIOException(e);
		}
	}

	/** A failure says where the browser was, and what it threw down to its causes, however little the exception says. */
	@Test
	void aFailureNamesTheUrlAndEveryCauseHoweverLittleTheExceptionSays() {
		browser(Boolean.TRUE);
		when(executor.selenide.driver.getCurrentUrl()).thenReturn("http://h/skyve/?a=e");
		doThrow(new IllegalStateException(null, new IllegalArgumentException("line one\nline two"))).when(executor).clickLinkContaining(any(), anyString());
		Automation automation = automation("Verify", "<interaction name=\"i\"><method><navigateLink text=\"x\"/></method></interaction>");
		AssertionError e = assertThrows(AssertionError.class, () -> executor.executeAutomation(automation));
		String eMessage = e.getMessage();
		assertAll(() -> assertTrue(eMessage.contains("IllegalStateException [at http://h/skyve/?a=e]"), eMessage),
					() -> verify(executor.selenide).trace(contains("Cause: IllegalStateException <- caused by IllegalArgumentException: line one\n")));
	}

	/** A browser that cannot give its address leaves it out of the failure. */
	@Test
	void aFailureLeavesOutAnAddressTheBrowserCannotGive() {
		browser(Boolean.TRUE);
		when(executor.selenide.driver.getCurrentUrl()).thenThrow(new org.openqa.selenium.NoSuchWindowException("closed"));
		doThrow(new IllegalStateException("boom")).when(executor).clickLinkContaining(any(), anyString());
		Automation automation = automation("Assert", "<interaction name=\"i\"><method><navigateLink text=\"x\"/></method></interaction>");
		AssertionError e = assertThrows(AssertionError.class, () -> executor.executeAutomation(automation));
		String eMessage = e.getMessage();
		assertFalse(eMessage.contains(" [at "), eMessage);
	}

	/** A failure directory that cannot be made does not hide the failure: it is traced. */
	@Test
	void failureFilesThatCannotBeSavedAreTraced(@TempDir Path directory) throws IOException {
		browser(Boolean.TRUE);
		Path file = Files.writeString(directory.resolve("not-a-folder"), "x");
		executor.useSettings(SailSettings.resolve(SailSettings.Environment.none(), List.of(SailSettings.code().failureDir(file).layer())));
		doThrow(new IllegalStateException("boom")).when(executor).clickLinkContaining(any(), anyString());
		Automation automation = automation("Assert", "<interaction name=\"i\"><method><navigateLink text=\"x\"/></method></interaction>");
		assertThrows(AssertionError.class, () -> executor.executeAutomation(automation));
		verify(executor.selenide).trace(contains("Could not save failure diagnostics: "));
	}

	/** A step is described with its simple properties, a password masked, and what cannot be read left out. */
	@Test
	@SuppressWarnings("static-method")
	void aStepIsDescribedByItsSimplePropertiesWithPasswordsMasked() {
		Login login = new Login();
		login.setUser("admin");
		login.setPassword("secret");
		login.setRemember(Boolean.TRUE);
		TestWidget widget = new TestWidget();
		widget.setBinding("name");
		DataEnter broken = new DataEnter() {
			@Override
			public String getBinding() {
				throw new IllegalStateException("not readable");
			}
		};
		Map<String, String> loginProperties = InterpretedWebDriverExecutor.properties(login);
		assertAll(() -> assertEquals("admin", loginProperties.get("user")),
					() -> assertEquals("****", loginProperties.get("password")),
					() -> assertEquals("true", loginProperties.get("remember")),
					() -> assertTrue(InterpretedWebDriverExecutor.describe(widget).contains("expectedVisible=\"true\""), InterpretedWebDriverExecutor.describe(widget)),
					() -> assertFalse(InterpretedWebDriverExecutor.properties(broken).containsKey("binding")));
	}

	/** A refused sign in fails the step unless a failure is expected next, or no assertions are made. */
	@Test
	void aRefusedSignInFailsTheStepUnlessAFailureIsExpectedOrNothingIsChecked() {
		when(executor.selenide.getLoginError()).thenReturn("Invalid credentials");
		String login = "<login user=\"a\" password=\"x\"/>";
		Automation refused = automation("Assert", "<interaction name=\"i\"><method>" + login + "<comment>never</comment></method></interaction>");
		Automation expected = automation("Assert", "<interaction name=\"i\"><method>" + login + "<testFailure message=\"Invalid\"/></method></interaction>");
		Automation unchecked = automation("None", "<interaction name=\"i\"><method>" + login + "<comment>carried on</comment></method></interaction>");
		AssertionError e = assertThrows(AssertionError.class, () -> executor.executeAutomation(refused));
		String eMessage = e.getMessage();
		assertTrue(eMessage.contains("Login as a failed: Invalid credentials"), eMessage);
		executor.executeAutomation(expected);
		executor.executeAutomation(unchecked);
		verify(executor.selenide).trace("carried on");
		verify(executor.selenide, never()).trace("never");
	}

	/** A successful sign in is traced as checked after it, and a sign in not followed by a check is not. */
	@Test
	void testSuccessAfterALoginChecksTheLogin() {
		when(executor.selenide.getLoginError()).thenReturn(null);
		Automation afterLogin = automation("Verify", "<interaction name=\"i\"><method><login user=\"a\" password=\"x\"/><testSuccess/></method></interaction>");
		executor.executeAutomation(afterLogin);
		verify(executor.selenide).trace("Test login success");
	}

	/** A failure that was expected after a login must have a refusal that contains the message. */
	@Test
	void testFailureAfterALoginChecksTheErrorTheLoginGave() {
		when(executor.selenide.getLoginError()).thenReturn(null);
		String login = "<login user=\"a\" password=\"x\"/>";
		Automation succeeded = automation("Verify", "<interaction name=\"i\"><method>" + login + "<testFailure/></method></interaction>");
		AssertionError none = assertThrows(AssertionError.class, () -> executor.executeAutomation(succeeded));
		String noneMessage = none.getMessage();
		when(executor.selenide.getLoginError()).thenReturn("Invalid credentials");
		Automation another = automation("Verify", "<interaction name=\"i\"><method>" + login + "<testFailure message=\"Locked\"/></method></interaction>");
		AssertionError different = assertThrows(AssertionError.class, () -> executor.executeAutomation(another));
		String differentMessage = different.getMessage();
		Automation any = automation("Verify", "<interaction name=\"i\"><method>" + login + "<testFailure/></method></interaction>");
		executor.executeAutomation(any);
		assertAll(() -> assertTrue(noneMessage.contains("expected the login to fail but it succeeded"), noneMessage),
					() -> assertTrue(differentMessage.contains("expected the login error to contain 'Locked' but it was: Invalid credentials"), differentMessage));
	}

	/** A failure that is expected on the page, with or without a message, is checked against the page's messages. */
	@Test
	void testFailureChecksThePagesMessagesWithOrWithoutAMessage() {
		when(executor.selenide.describeMessages()).thenReturn("(none)");
		String body = "<testFailure/><testFailure message=\"nope {run}\"/>";
		Automation automation = automation("Verify", "<interaction name=\"i\"><method>" + body + "</method></interaction>");
		AssertionError e = assertThrows(AssertionError.class, () -> executor.executeAutomation(automation));
		String eMessage = e.getMessage();
		assertAll(() -> assertTrue(eMessage.contains("with 2 failure(s)"), eMessage),
					() -> assertTrue(eMessage.contains("expected an error message but found: (none)"), eMessage),
					() -> assertTrue(eMessage.contains("expected an error message containing 'nope " + executor.getRunToken() + "' but found: (none)"), eMessage));
	}

	/** A comment with no text writes an empty line, and a pause is the browser's. */
	@Test
	void anEmptyCommentAndAPauseGoToTheBrowser() {
		executor.executeComment(new Comment());
		Pause pause = new Pause();
		pause.setMillis(250L);
		executor.executePause(pause);
		verify(executor.selenide).trace("");
		verify(executor.selenide).pause(250L);
	}

	/** A script that never holds says nothing of a poll that threw when none did. */
	@Test
	void aWaitThatNeverHoldsSaysNothingOfAThrowingPollWhenNoneThrew() {
		browser(Boolean.FALSE);
		Automation automation = automation("Assert", "<interaction name=\"i\"><method><waitFor timeoutMillis=\"300\">return false;</waitFor></method></interaction>");
		AssertionError e = assertThrows(AssertionError.class, () -> executor.executeAutomation(automation));
		String eMessage = e.getMessage();
		assertTrue(eMessage.contains("<waitFor /> did not hold within 300 ms: return false;"), eMessage);
		assertFalse(eMessage.contains("the last poll threw"), eMessage);
	}

	/** A call that names a class whose initialiser throws, and a call that asserts nothing, or is interrupted. */
	public static final class FailingInitCall implements SailCall {
		/** Throws as the class is initialised. */
		static final int NUMBER = Integer.parseInt("not a number");

		@Override
		public String call(Map<String, String> parameters, Executor executor) {
			return String.valueOf(NUMBER);
		}
	}

	/** A call that fails an assertion with no message. */
	public static final class MuteAssertionCall implements SailCall {
		@Override
		public String call(Map<String, String> parameters, Executor executor) {
			throw new AssertionError();
		}
	}

	/** A call that is interrupted. */
	public static final class InterruptedCall implements SailCall {
		@Override
		public String call(Map<String, String> parameters, Executor executor) throws InterruptedException {
			throw new InterruptedException("stop");
		}
	}

	@Test
	void aCallWhoseClassCannotBeInitialisedAnAssertionWithNoMessageAndAnInterruptAreReported() {
		browser(Boolean.TRUE);
		Call init = call(FailingInitCall.class.getName(), null);
		MetaDataException initialiser = assertThrows(MetaDataException.class, () -> init.execute(executor));
		String initialiserMessage = initialiser.getMessage();
		Automation mute = automation("Verify", "<interaction name=\"i\"><method><call className=\"" + MuteAssertionCall.class.getName() + "\"/></method></interaction>");
		AssertionError muted = assertThrows(AssertionError.class, () -> executor.executeAutomation(mute));
		String mutedMessage = muted.getMessage();
		Call interrupted = call(InterruptedCall.class.getName(), null);
		try {
			IllegalStateException e = assertThrows(IllegalStateException.class, () -> interrupted.execute(executor));
			String eMessage = e.getMessage();
			assertAll(() -> assertTrue(initialiserMessage.contains("names a class whose static initialiser threw java.lang.NumberFormatException"), initialiserMessage),
						() -> assertTrue(mutedMessage.contains("failed: java.lang.AssertionError"), mutedMessage),
						() -> assertTrue(eMessage.contains("threw InterruptedException: stop"), eMessage),
						() -> assertTrue(Thread.currentThread().isInterrupted(), "the interrupt is kept"));
		}
		finally {
			Thread.interrupted(); // the test's own thread goes on
		}
	}

	// ---- the navigation steps

	@Test
	void logoutSignsTheBrowserOut() {
		executor.executeLogout(new Logout());
		verify(executor.selenide).logout();
	}

	@Test
	@SuppressWarnings("deprecation")
	void variablesGivenByCodeAreKeptForTheRun() {
		executor.useVariables(Map.of("who", "Ben"));
		Automation automation = automation("Assert", "<interaction name=\"i\"><method><comment>hello {var:who}</comment></method></interaction>");
		executor.executeAutomation(automation);
		verify(executor.selenide).trace("hello Ben");
	}

	private static <T extends NavigateList> T listStep(T step, String query, String document, String model) {
		step.setModuleName("admin");
		step.setQueryName(query);
		step.setDocumentName(document);
		step.setModelName(model);
		return step;
	}

	/** A list, tree, map and calendar are opened by the web action's URL, from a query, or a document with or without a model. */
	@Test
	void theListLikeStepsOpenTheUrlsOfTheirWebActions() {
		doNothing().when(executor).executePushListContext(any());
		NavigateMap byGeometry = new NavigateMap();
		byGeometry.setGeometryBinding("boundary");
		executor.executeNavigateList(listStep(new NavigateList(), "qContacts", null, null));
		executor.executeNavigateTree(listStep(new NavigateTree(), null, "Contact", null));
		executor.executeNavigateMap(listStep(byGeometry, null, "Contact", "Places"));
		executor.executeNavigateCalendar(listStep(new NavigateCalendar(), null, "Contact", null));
		verify(executor.selenide).get("?a=l&m=admin&q=qContacts");
		verify(executor.selenide).get("?a=t&m=admin&q=Contact");
		verify(executor.selenide).get("?a=m&m=admin&d=Contact&q=Places&b=boundary");
		verify(executor.selenide).get("?a=c&m=admin&q=Contact");
	}

	/** A list-like step with nothing to list, and a map with no geometry, fail before opening anything. */
	@Test
	void aListLikeStepWithNothingToListOrAMapWithNoGeometryFails() {
		doNothing().when(executor).executePushListContext(any());
		NavigateList nothing = listStep(new NavigateList(), null, null, null);
		NavigateMap noGeometry = new NavigateMap();
		listStep(noGeometry, "qContacts", null, null);
		MetaDataException none = assertThrows(MetaDataException.class, () -> executor.executeNavigateList(nothing));
		MetaDataException map = assertThrows(MetaDataException.class, () -> executor.executeNavigateMap(noGeometry));
		assertAll(() -> assertEquals("<navigateList /> needs a query, or a document with an optional model", none.getMessage()),
					() -> assertEquals("<navigateMap /> needs a geometryBinding unless it names a model", map.getMessage()),
					() -> verify(executor.selenide, never()).get(anyString()));
	}

	/** An edit of a new instance opens the document with no id. */
	@Test
	void navigateEditOfANewInstanceOpensTheDocumentWithNoId() {
		doNothing().when(executor).executePushEditContext(any());
		NavigateEdit edit = new NavigateEdit();
		edit.setModuleName("admin");
		edit.setDocumentName("Contact");
		executor.executeNavigateEdit(edit);
		verify(executor.selenide).get("?a=e&m=admin&d=Contact");
	}

	/** A link into a new window by its href opens an absolute URL as it is, or one relative to the base URL. */
	@Test
	void aLinkIntoANewWindowByHrefOpensAbsoluteOrRelativeUrls() {
		NavigateLink absolute = new NavigateLink();
		absolute.setHref("https://example.com/x");
		absolute.setWindow(NavigateLink.Window.newWindow);
		when(executor.selenide.openUrlInNewWindow(anyString())).thenReturn("opener");
		executor.executeNavigateLink(absolute);
		verify(executor.selenide).openUrlInNewWindow("https://example.com/x");
	}

	/** A window that cannot be closed after a failure is traced, and the rest are still closed. */
	@Test
	void aWindowThatCannotBeClosedAfterAFailureIsTraced() {
		doReturn("first").when(executor).clickLinkIntoNewWindow(any(), eq("Print"));
		doThrow(new IllegalStateException("gone")).when(executor.selenide).closeWindowAndReturnTo("first");
		Automation automation = automation("Assert", "<interaction name=\"i\"><method><navigateLink text=\"Print\" window=\"new\"/></method></interaction>");
		executor.executeAutomation(automation);
		verify(executor.selenide).trace("    could not close it: java.lang.IllegalStateException: gone");
	}

	/** A link that is not into a new window is followed after the context forgets its view. */
	@Test
	void backForgetsTheViewOfTheContextOnTop() {
		doNothing().when(executor).executePushListContext(any());
		NavigateList list = listStep(new NavigateList(), "qContacts", null, null);
		executor.executeNavigateList(list);
		executor.executeNavigateBack(new NavigateBack());
		verify(executor.selenide).back();
		NavigateLink link = new NavigateLink();
		link.setHref("?a=l");
		executor.executeNavigateLink(link);
		verify(executor.selenide).get("?a=l");
	}

	/** The steps that a renderer must implement say so until it does. */
	@Test
	void theStepsARendererMustImplementFailUntilItDoes() {
		assertAll(() -> assertThrows(UnsupportedOperationException.class, () -> executor.executeUpload(new Upload())),
					() -> assertThrows(UnsupportedOperationException.class, () -> executor.executeTestMessage(new TestMessage())),
					() -> assertThrows(UnsupportedOperationException.class, () -> executor.executeTestGridRows(new TestGridRows())),
					() -> assertThrows(UnsupportedOperationException.class, () -> executor.executeTestWidget(new TestWidget())),
					() -> assertThrows(UnsupportedOperationException.class, () -> executor.executeNavigateMenu(new NavigateMenu())),
					() -> assertThrows(UnsupportedOperationException.class, () -> executor.executeTestMenu(new TestMenu())),
					() -> assertThrows(UnsupportedOperationException.class, () -> executor.executeSwitchMode(new SwitchMode())),
					() -> assertThrows(UnsupportedOperationException.class, () -> executor.executeListGridClearFilter(new ListGridClearFilter())));
	}

	// ---- helpers the renderers share: resources, menus and widget, grid and menu checks

	/** A resource is a file on the test classpath, or it is not, or it is where no file is (inside a jar). */
	@Test
	@SuppressWarnings("static-method")
	void aTestResourceIsAFileOnTheClasspathOrIsRefused(@TempDir Path directory) throws IOException {
		Files.writeString(directory.resolve("up.txt"), "x");
		Path jar = directory.resolve("res.jar");
		try (java.util.jar.JarOutputStream out = new java.util.jar.JarOutputStream(Files.newOutputStream(jar))) {
			out.putNextEntry(new java.util.jar.JarEntry("packed.txt"));
			out.write('y');
			out.closeEntry();
		}
		ClassLoader original = Thread.currentThread().getContextClassLoader();
		try (java.net.URLClassLoader loader = new java.net.URLClassLoader(new java.net.URL[] {directory.toUri().toURL(), jar.toUri().toURL()}, null)) {
			Thread.currentThread().setContextClassLoader(loader);
			java.io.File found = InterpretedWebDriverExecutor.testResourceFile("up.txt");
			MetaDataException missing = assertThrows(MetaDataException.class, () -> InterpretedWebDriverExecutor.testResourceFile("nope.txt"));
			MetaDataException packed = assertThrows(MetaDataException.class, () -> InterpretedWebDriverExecutor.testResourceFile("packed.txt"));
			String packedMessage = packed.getMessage();
			assertAll(() -> assertEquals(directory.resolve("up.txt").toRealPath(), found.toPath().toRealPath()),
						() -> assertEquals("<upload /> file nope.txt is not on the test classpath", missing.getMessage()),
						() -> assertTrue(packedMessage.startsWith("<upload /> file packed.txt is not a file on disk: jar:file:"), packedMessage));
		}
		finally {
			Thread.currentThread().setContextClassLoader(original);
		}
	}

	/** A menu of a module with a group holding an item, as the customer's module gives it. */
	private org.skyve.metadata.module.Module menuModule() {
		org.skyve.metadata.module.Module module = mock(org.skyve.metadata.module.Module.class);
		org.skyve.metadata.module.menu.MenuItem item = mock(org.skyve.metadata.module.menu.MenuItem.class);
		when(item.getName()).thenReturn("Contacts");
		when(item.getLocalisedName()).thenReturn("Les Contacts");
		org.skyve.metadata.module.menu.MenuItem unnamed = mock(org.skyve.metadata.module.menu.MenuItem.class);
		when(unnamed.getName()).thenReturn("Plain");
		org.skyve.metadata.module.menu.MenuGroup group = mock(org.skyve.metadata.module.menu.MenuGroup.class);
		when(group.getName()).thenReturn("Admin");
		when(group.getLocalisedName()).thenReturn("Administration");
		when(group.getItems()).thenReturn(List.of(item, unnamed));
		org.skyve.metadata.module.menu.Menu menu = mock(org.skyve.metadata.module.menu.Menu.class);
		when(menu.getItems()).thenReturn(List.of(group, unnamed));
		when(module.getMenu()).thenReturn(menu);
		when(module.getLocalisedTitle()).thenReturn("Shop");
		when(fixture.customer.getModule("shop")).thenReturn(module);
		return module;
	}

	/** A menu path is resolved by the names the metadata gives or the labels shown, down through the groups. */
	@Test
	void aMenuPathIsResolvedByNamesOrLabels() {
		menuModule();
		InterpretedWebDriverExecutor.SailMenuPath moduleOnly = InterpretedWebDriverExecutor.resolveMenuPath("shop", null);
		InterpretedWebDriverExecutor.SailMenuPath byName = InterpretedWebDriverExecutor.resolveMenuPath("shop", "Admin/Contacts");
		InterpretedWebDriverExecutor.SailMenuPath byLabel = InterpretedWebDriverExecutor.resolveMenuPath("shop", "Administration / Les Contacts");
		InterpretedWebDriverExecutor.SailMenuPath unlabelled = InterpretedWebDriverExecutor.resolveMenuPath("shop", "Admin/Plain");
		InterpretedWebDriverExecutor.SailMenuPath topLevel = InterpretedWebDriverExecutor.resolveMenuPath("shop", "Plain");
		InterpretedWebDriverExecutor.SailMenuPath missingItem = InterpretedWebDriverExecutor.resolveMenuPath("shop", "Admin/Nothing");
		InterpretedWebDriverExecutor.SailMenuPath missingGroup = InterpretedWebDriverExecutor.resolveMenuPath("shop", "Nothing/Contacts");
		InterpretedWebDriverExecutor.SailMenuPath notAGroup = InterpretedWebDriverExecutor.resolveMenuPath("shop", "Plain/Contacts");
		assertAll(() -> assertEquals("Shop", moduleOnly.moduleTitle),
					() -> assertNull(moduleOnly.item),
					() -> assertEquals(List.of("Administration", "Les Contacts"), byName.labels()),
					() -> assertNotNull(byName.item),
					() -> assertEquals(byName.labels(), byLabel.labels()),
					() -> assertEquals(List.of("Administration", "Plain"), unlabelled.labels(), "no label shown: the name"),
					() -> assertEquals(List.of("Plain"), topLevel.labels()),
					() -> assertNull(missingItem.item),
					() -> assertEquals(List.of("Administration"), missingItem.labels()),
					() -> assertNull(missingGroup.item),
					() -> assertEquals(List.of(), missingGroup.labels()),
					() -> assertNull(notAGroup.item));
	}

	/** A widget check names what was expected and what was found, for both the enabled and the visible expectations. */
	@Test
	void aWidgetCheckSaysWhatWasExpectedAndWhatWasFound() {
		TestWidget enabled = new TestWidget();
		enabled.setEnabled(Boolean.TRUE);
		TestWidget disabled = new TestWidget();
		disabled.setEnabled(Boolean.FALSE);
		TestWidget shown = new TestWidget();
		TestWidget hidden = new TestWidget();
		hidden.setVisible(Boolean.FALSE);
		executor.checkWidget(enabled, "w", true, true);
		executor.checkWidget(disabled, "w", true, false);
		executor.checkWidget(shown, "w", true, true);
		executor.checkWidget(hidden, "w", false, false);
		AssertionError notEnabled = assertThrows(AssertionError.class, () -> executor.checkWidget(enabled, "w", true, false));
		String notEnabledMessage = notEnabled.getMessage();
		AssertionError notShown = assertThrows(AssertionError.class, () -> executor.checkWidget(disabled, "w", false, false));
		String notShownMessage = notShown.getMessage();
		AssertionError notEnabledEither = assertThrows(AssertionError.class, () -> executor.checkWidget(disabled, "w", true, true));
		String notEnabledEitherMessage = notEnabledEither.getMessage();
		AssertionError shouldBeShown = assertThrows(AssertionError.class, () -> executor.checkWidget(shown, "w", false, false));
		String shouldBeShownMessage = shouldBeShown.getMessage();
		AssertionError shouldBeHidden = assertThrows(AssertionError.class, () -> executor.checkWidget(hidden, "w", true, true));
		String shouldBeHiddenMessage = shouldBeHidden.getMessage();
		assertAll(() -> assertTrue(notEnabledMessage.contains("expected [w] to be shown and enabled but it is disabled"), notEnabledMessage),
					() -> assertTrue(notShownMessage.contains("expected [w] to be shown and disabled but it is not shown"), notShownMessage),
					() -> assertTrue(notEnabledEitherMessage.contains("expected [w] to be shown and disabled but it is enabled"), notEnabledEitherMessage),
					() -> assertTrue(shouldBeShownMessage.contains("expected [w] to be shown but it is not shown"), shouldBeShownMessage),
					() -> assertTrue(shouldBeHiddenMessage.contains("expected [w] to be not shown but it is shown"), shouldBeHiddenMessage));
	}

	/** A row count is held by the step's bounds, and a count that is not says so with the text the rows contain. */
	@Test
	void aRowCountIsCheckedAgainstTheStepsBounds() {
		TestGridRows atLeastOne = new TestGridRows();
		TestGridRows twoToThree = new TestGridRows();
		twoToThree.setMinRows(Integer.valueOf(2));
		twoToThree.setMaxRows(Integer.valueOf(3));
		executor.checkRowCount(atLeastOne, "g", null, 1);
		executor.checkRowCount(twoToThree, "g", "Ben", 3);
		AssertionError none = assertThrows(AssertionError.class, () -> executor.checkRowCount(atLeastOne, "g", null, 0));
		String noneMessage = none.getMessage();
		AssertionError many = assertThrows(AssertionError.class, () -> executor.checkRowCount(twoToThree, "g", "Ben", 4));
		String manyMessage = many.getMessage();
		assertAll(() -> assertTrue(InterpretedWebDriverExecutor.rowCountHolds(twoToThree, 2)),
					() -> assertFalse(InterpretedWebDriverExecutor.rowCountHolds(twoToThree, 1)),
					() -> assertFalse(InterpretedWebDriverExecutor.rowCountHolds(twoToThree, 4)),
					() -> assertTrue(noneMessage.contains("expected grid [g] to have 1 or more rows but it has 0"), noneMessage),
					() -> assertTrue(manyMessage.contains("expected grid [g] to have 2 to 3 rows containing 'Ben' but it has 4"), manyMessage));
	}

	/** A menu check names the module and the path, whether the menu should show it or not. */
	@Test
	void aMenuCheckNamesWhatTheMenuShouldShow() {
		menuModule();
		InterpretedWebDriverExecutor.SailMenuPath found = InterpretedWebDriverExecutor.resolveMenuPath("shop", "Admin/Contacts");
		InterpretedWebDriverExecutor.SailMenuPath moduleOnly = InterpretedWebDriverExecutor.resolveMenuPath("shop", null);
		TestMenu present = new TestMenu();
		present.setModuleName("shop");
		present.setItemName("Admin/Contacts");
		TestMenu absent = new TestMenu();
		absent.setModuleName("shop");
		absent.setItemName("Admin/Contacts");
		absent.setPresent(Boolean.FALSE);
		TestMenu module = new TestMenu();
		module.setModuleName("shop");
		executor.checkMenu(present, found, true);
		executor.checkMenu(absent, found, false);
		executor.checkMenu(module, moduleOnly, true);
		AssertionError notShown = assertThrows(AssertionError.class, () -> executor.checkMenu(present, found, false));
		String notShownMessage = notShown.getMessage();
		AssertionError shown = assertThrows(AssertionError.class, () -> executor.checkMenu(absent, found, true));
		String shownMessage = shown.getMessage();
		AssertionError noModule = assertThrows(AssertionError.class, () -> executor.checkMenu(module, moduleOnly, false));
		String noModuleMessage = noModule.getMessage();
		assertAll(() -> assertTrue(notShownMessage.contains("expected the menu Shop / Administration / Les Contacts to show but it does not"), notShownMessage),
					() -> assertTrue(shownMessage.contains("expected the menu Shop / Administration / Les Contacts not to show but it does"), shownMessage),
					() -> assertTrue(noModuleMessage.contains("expected the menu Shop to show but it does not"), noModuleMessage));
	}

	/** A binding names an ordered collection only in a context with a document; elsewhere it names none. */
	@Test
	void aBindingIsAnOrderedCollectionOnlyInAContextWithADocument() {
		assertFalse(executor.isOrderedCollection("anything"), "no context");
	}

	/** An exception that is its own cause. */
	private static final class LoopingException extends IllegalStateException {
		private static final long serialVersionUID = 1L;

		LoopingException() {
			super("went round");
		}

		@Override
		public synchronized Throwable getCause() {
			return this;
		}
	}

	/** A call that fails with an exception that is its own cause. */
	public static final class SelfCausedCall implements SailCall {
		@Override
		public String call(Map<String, String> parameters, Executor executor) {
			throw new LoopingException();
		}
	}

	/** Makes a context for the module and document and pushes it on the executor's stack, as a push step does. */
	private SmartClientAutomationContext pushContext(String moduleName, String documentName) throws ReflectiveOperationException {
		SmartClientAutomationContext context = new SmartClientAutomationContext();
		context.setModuleName(moduleName);
		context.setDocumentName(documentName);
		context.setViewType(org.skyve.metadata.view.View.ViewType.edit);
		java.lang.reflect.Method push = org.skyve.impl.sail.execution.ContextualExecutor.class.getDeclaredMethod("push", org.skyve.impl.sail.execution.AutomationContext.class);
		push.setAccessible(true);
		push.invoke(executor, context);
		return context;
	}

	/** Returns the context on top of the executor's stack, or null. */
	private SmartClientAutomationContext topContext() throws ReflectiveOperationException {
		java.lang.reflect.Method peek = org.skyve.impl.sail.execution.ContextualExecutor.class.getDeclaredMethod("peek");
		peek.setAccessible(true);
		return (SmartClientAutomationContext) peek.invoke(executor);
	}

	/** Settings that are not SAIL's are traced as ignored, and a variable an earlier automation captured is not replaced by the one code starts with. */
	@Test
	@SuppressWarnings("deprecation")
	void ignoredSettingsAreTracedAndACapturedVariableIsKept() {
		executor.useSettings(SailSettings.resolve(new SailSettings.Environment(Map.of("sail.bogus", "1"), Map.of(), null, Path.of("")), List.of()));
		RunState run = new RunState();
		run.putVariable("who", "Jane");
		executor.shareRun(run);
		executor.useVariables(Map.of("who", "Ben", "other", "Rob"));
		executor.executeAutomation(automation("Assert", "<interaction name=\"i\"><method><comment>{var:who} {var:other}</comment></method></interaction>"));
		verify(executor.selenide).trace("Jane Rob");
		verify(executor.selenide).trace(contains("ignored, as they are not SAIL settings: -Dsail.bogus"));
	}

	/** An interaction whose after procedure fails fails as a whole, even though its steps passed. */
	@Test
	void anInteractionWhoseAfterProcedureFailsFails() {
		doThrow(new IllegalStateException("There is no earlier page")).when(executor.selenide).back();
		Automation automation = automation("Verify", "<interaction name=\"i\"><method><comment>the step</comment></method>" +
								"<after><navigateBack/></after></interaction>");
		AssertionError e = assertThrows(AssertionError.class, () -> executor.executeAutomation(automation));
		String eMessage = e.getMessage();
		assertAll(() -> assertTrue(eMessage.contains("There is no earlier page"), eMessage),
					() -> verify(executor.selenide).trace("the step"));
	}

	/** A check that fails under Verify is the outcome the film strip records for its step. */
	@Test
	void theFilmStripRecordsTheFailureOfACheckThatDidNotThrow(@TempDir Path directory) throws IOException {
		executor.useSettings(SailSettings.resolve(SailSettings.Environment.none(), List.of(SailSettings.code().snapshotDir(directory).layer())));
		browser(Boolean.FALSE);
		Automation automation = automation("Verify", "<interaction name=\"check\"><method><testScript>return false;</testScript></method></interaction>");
		assertThrows(AssertionError.class, () -> executor.executeAutomation(automation));
		List<String> strips = new ArrayList<>();
		try (Stream<Path> runs = Files.list(directory)) {
			for (Path run : runs.filter(Files::isDirectory).toList()) {
				strips.add(Files.readString(run.resolve("index.html")));
			}
		}
		assertTrue(String.join("\n", strips).contains("&lt;testScript /&gt; did not hold: return false;"), strips.toString());
	}

	/** A failure whose exception is its own cause is described once, not forever. */
	@Test
	void anExceptionThatIsItsOwnCauseIsDescribedOnce() {
		browser(Boolean.TRUE);
		Automation automation = automation("Verify", "<interaction name=\"i\"><method><call className=\"" + SelfCausedCall.class.getName() + "\"/></method></interaction>");
		assertThrows(AssertionError.class, () -> executor.executeAutomation(automation));
		org.mockito.ArgumentCaptor<String> traced = org.mockito.ArgumentCaptor.forClass(String.class);
		verify(executor.selenide, org.mockito.Mockito.atLeastOnce()).trace(traced.capture());
		List<String> causes = traced.getAllValues().stream().filter(t -> t.startsWith("    Cause: ")).toList();
		assertAll(() -> assertEquals(1, causes.size(), causes.toString()),
					() -> assertTrue(causes.get(0).contains("LoopingException: went round"), causes.get(0)),
					() -> assertEquals(1, causes.get(0).split(" <- caused by ", -1).length - 1, "the loop is followed once: " + causes.get(0)));
	}

	/** Failure files are named by the run alone when the run belongs to no suite member. */
	@Test
	void failureFilesAreNamedByTheRunAloneOutsideASuite(@TempDir Path directory) throws IOException {
		WebDriver driver = mock(WebDriver.class, withSettings().extraInterfaces(TakesScreenshot.class));
		when(((TakesScreenshot) driver).getScreenshotAs(OutputType.BYTES)).thenReturn(new byte[] {1});
		when(driver.getPageSource()).thenReturn("<html/>");
		executor.selenide.driver = driver;
		executor.useSettings(SailSettings.resolve(SailSettings.Environment.none(), List.of(SailSettings.code().failureDir(directory).layer())));
		doThrow(new IllegalStateException("There is no earlier page")).when(executor.selenide).back();
		Automation automation = automation("Verify", "<interaction name=\"Go back\"><method><navigateBack/></method></interaction>");
		assertThrows(AssertionError.class, () -> executor.executeAutomation(automation));
		List<String> files;
		try (Stream<Path> listed = Files.list(directory)) {
			files = listed.map(f -> f.getFileName().toString()).sorted().toList();
		}
		String stem = executor.getRunToken() + "-01-Go_back-step01";
		assertEquals(List.of(stem + ".html", stem + ".png"), files);
	}

	/** Clearing the contexts empties the stack, and popping takes the top one off. */
	@Test
	void clearAndPopContextEmptyAndShortenTheStack() throws ReflectiveOperationException {
		pushContext("admin", "User");
		SmartClientAutomationContext second = pushContext("admin", "Contact");
		assertSame(second, topContext());
		executor.executePopContext(new org.skyve.metadata.sail.language.step.context.PopContext());
		assertEquals("User", topContext().getDocumentName());
		executor.executeClearContext(new org.skyve.metadata.sail.language.step.context.ClearContext());
		assertNull(topContext());
	}

	/** A map that names a model needs no geometry binding. */
	@Test
	void aMapThatNamesAModelNeedsNoGeometry() {
		doNothing().when(executor).executePushListContext(any());
		executor.executeNavigateMap(listStep(new NavigateMap(), null, "Contact", "Places"));
		verify(executor.selenide).get("?a=m&m=admin&d=Contact&q=Places");
	}

	/** A link followed from a context, and going back, leave the context with no view. */
	@Test
	void followingALinkOrGoingBackForgetsTheContextsView() throws ReflectiveOperationException {
		SmartClientAutomationContext context = pushContext("admin", "User");
		doNothing().when(executor).clickLinkContaining(any(), anyString());
		NavigateLink link = new NavigateLink();
		link.setText("Elsewhere");
		executor.executeNavigateLink(link);
		assertNull(context.getDocumentName(), "the link left the view");
		context.setDocumentName("User");
		executor.executeNavigateBack(new org.skyve.metadata.sail.language.step.interaction.navigation.NavigateBack());
		assertNull(context.getDocumentName(), "back left the view");
	}

	/** A success is not checked against the sign in page after a logout, which is where a signed out browser is. */
	@Test
	void testSuccessAfterALogoutAcceptsTheSignInPage() {
		when(Boolean.valueOf(executor.selenide.isLoginPage())).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(executor.selenide.verifySuccess())).thenReturn(Boolean.TRUE);
		Automation signedOut = automation("Verify", "<interaction name=\"i\"><method><logout/><testSuccess/></method></interaction>");
		executor.executeAutomation(signedOut);
		Automation stillIn = automation("Verify", "<interaction name=\"i\"><method><comment>x</comment><testSuccess/></method></interaction>");
		AssertionError e = assertThrows(AssertionError.class, () -> executor.executeAutomation(stillIn));
		String eMessage = e.getMessage();
		assertTrue(eMessage.contains("the browser is on the login page (signed out)"), eMessage);
	}

	/** An upload refused on its upload page counts as an error for a failure expected with no message. */
	@Test
	void testFailureWithNoMessageAfterARefusedUploadAcceptsTheRefusal() {
		doAnswer(i -> {
			executor.uploadRefused("The file f.txt already exists");
			return null;
		}).when(executor).executeUpload(any(Upload.class));
		Automation automation = automation("Verify", "<interaction name=\"i\"><method>" +
								"<upload action=\"Up\" file=\"f.txt\" testSuccess=\"false\"/><testFailure/></method></interaction>");
		executor.executeAutomation(automation);
		verify(executor.selenide).trace("    The upload was refused: The file f.txt already exists");
		verify(executor.selenide).trace("Test failure");
	}

	/** A binding names an ordered collection only when the collection is ordered. */
	@Test
	void aBindingNamesAnOrderedCollectionOnlyWhenTheCollectionIsOrdered() throws ReflectiveOperationException {
		pushContext("shop", "Order");
		Module module = mock(Module.class);
		org.skyve.metadata.model.document.Document document = mock(org.skyve.metadata.model.document.Document.class);
		org.skyve.metadata.model.document.Collection ordered = mock(org.skyve.metadata.model.document.Collection.class);
		when(ordered.getOrdered()).thenReturn(Boolean.TRUE);
		org.skyve.metadata.model.document.Collection unordered = mock(org.skyve.metadata.model.document.Collection.class);
		when(unordered.getOrdered()).thenReturn(Boolean.FALSE);
		when(fixture.customer.getModule("shop")).thenReturn(module);
		when(module.getDocument(fixture.customer, "Order")).thenReturn(document);
		when(document.getAttribute("lines")).thenReturn(ordered);
		when(document.getAttribute("tags")).thenReturn(unordered);
		assertAll(() -> assertTrue(executor.isOrderedCollection("lines")),
					() -> assertFalse(executor.isOrderedCollection("tags")),
					() -> assertFalse(executor.isOrderedCollection("bizKey"), "an implicit attribute is no collection"));
	}

	/** A list grid step's column is looked up in the query it names, the document's default query, or the context's list's. */
	@Test
	void aListGridColumnIsLookedUpInTheStepsOrTheContextsListsQuery() throws ReflectiveOperationException {
		Module module = bindQuery();
		MetaDataQueryDefinition query = module.getMetaDataQuery("qThings");
		when(module.getDocumentDefaultQuery(fixture.customer, "Thing")).thenReturn(query);
		doNothing().when(executor).sortListGrid(any(), anyString(), anyBoolean());
		ListGridSort byDocument = new ListGridSort();
		byDocument.setModuleName("kitchensink");
		byDocument.setDocumentName("Thing");
		byDocument.setColumn("amount");
		ListGridSort byUndefinedQuery = new ListGridSort();
		byUndefinedQuery.setModuleName("kitchensink");
		byUndefinedQuery.setQueryName("Thing");
		byUndefinedQuery.setColumn("amount");
		executor.executeListGridSort(byDocument);
		executor.executeListGridSort(byUndefinedQuery);
		SmartClientAutomationContext context = pushContext("kitchensink", "Thing");
		PushListContext list = new PushListContext();
		list.setModuleName("kitchensink");
		list.setQueryName("qThings");
		context.setList(list);
		ListGridSort fromList = new ListGridSort();
		fromList.setColumn("amount");
		ListGridSort fromContext = new ListGridSort();
		fromContext.setQueryName("qThings");
		fromContext.setColumn("amount");
		executor.executeListGridSort(fromList);
		executor.executeListGridSort(fromContext);
		verify(executor, times(4)).sortListGrid(any(), eq("amount"), eq(false));
	}

	/** A column named by no binding is found by its name, and a step that gives no module, query or document, or an unknown one, fails. */
	@Test
	void aListGridColumnNeedsAQueryAndIsFoundByItsNameWhenItHasNoBinding() {
		Module module = bindQuery();
		MetaDataQueryDefinition calculated = mock(MetaDataQueryDefinition.class);
		when(calculated.getName()).thenReturn("qCalc");
		MetaDataQueryColumn column = mock(MetaDataQueryColumn.class);
		when(column.getName()).thenReturn("calc");
		when(calculated.getColumns()).thenReturn(List.of(column));
		when(module.getMetaDataQuery("qCalc")).thenReturn(calculated);
		doNothing().when(executor).sortListGrid(any(), anyString(), anyBoolean());
		ListGridSort found = new ListGridSort();
		found.setModuleName("kitchensink");
		found.setQueryName("qCalc");
		found.setColumn("calc");
		ListGridSort notFound = new ListGridSort();
		notFound.setModuleName("kitchensink");
		notFound.setQueryName("qCalc");
		notFound.setColumn("other");
		ListGridSort noModule = new ListGridSort();
		noModule.setColumn("calc");
		ListGridSort noDocumentOrQuery = new ListGridSort();
		noDocumentOrQuery.setModuleName("kitchensink");
		noDocumentOrQuery.setColumn("calc");
		ListGridSort noQuery = new ListGridSort();
		noQuery.setModuleName("kitchensink");
		noQuery.setDocumentName("Unknown");
		noQuery.setColumn("calc");
		executor.executeListGridSort(found);
		MetaDataException missing = assertThrows(MetaDataException.class, () -> executor.executeListGridSort(notFound));
		String missingMessage = missing.getMessage();
		MetaDataException none = assertThrows(MetaDataException.class, () -> executor.executeListGridSort(noModule));
		String noneMessage = none.getMessage();
		MetaDataException nothing = assertThrows(MetaDataException.class, () -> executor.executeListGridSort(noDocumentOrQuery));
		String nothingMessage = nothing.getMessage();
		MetaDataException unknown = assertThrows(MetaDataException.class, () -> executor.executeListGridSort(noQuery));
		assertAll(() -> verify(executor).sortListGrid(found, "calc", false),
					() -> assertTrue(missingMessage.contains("column [other] is not a column of query kitchensink.qCalc: its columns are [calc]"), missingMessage),
					() -> assertTrue(noneMessage.contains("needs a module and a query or document"), noneMessage),
					() -> assertTrue(nothingMessage.contains("needs a module and a query or document"), nothingMessage),
					() -> assertEquals("<listGridSort /> has no list grid query in module kitchensink", unknown.getMessage()));
	}

	/** Clearing a list grid's filters is traced and handed to the renderer. */
	@Test
	void clearingAListGridsFiltersIsTracedAndHandedToTheRenderer() {
		ListGridClearFilter clear = new ListGridClearFilter();
		doNothing().when(executor).clearListGridFilters(clear);
		executor.executeListGridClearFilter(clear);
		verify(executor.selenide).trace("Clear the list grid's filters");
		verify(executor).clearListGridFilters(clear);
	}

	/** A link in a data grid's rows that runs an action is pressed, its success checked unless declined or not wanted. */
	@Test
	void aDataGridLinkThatRunsAnActionIsPressedAndItsSuccessChecked() {
		DataGridLink checked = link(null);
		DataGridLink unchecked = link(Boolean.FALSE);
		DataGridLink declined = link(null);
		when(Boolean.valueOf(executor.selenide.verifySuccess())).thenReturn(Boolean.TRUE);
		doReturn(Boolean.FALSE).when(executor).clickDataGridLink(eq(checked), anyString(), eq(true));
		doReturn(Boolean.FALSE).when(executor).clickDataGridLink(eq(unchecked), anyString(), eq(true));
		doReturn(Boolean.TRUE).when(executor).clickDataGridLink(eq(declined), anyString(), eq(true));
		executor.putVariable("verb", "Grant");
		executor.executeDataGridLink(checked);
		executor.executeDataGridLink(unchecked);
		executor.executeDataGridLink(declined);
		verify(executor.selenide, times(3)).trace("Click the link containing 'Grant Access' in a row of data grid [rows]");
		verify(executor.selenide).trace("    Declined: the action did not run");
		verify(executor.selenide, times(1)).verifySuccess();
	}

	/** Makes a link, as a view declares it, with the shown value and the reference it leads to. */
	private static org.skyve.impl.metadata.view.widget.Link viewLink(String value, org.skyve.impl.metadata.view.reference.Reference reference) {
		org.skyve.impl.metadata.view.widget.Link result = new org.skyve.impl.metadata.view.widget.Link();
		result.setValue(value);
		result.setReference(reference);
		return result;
	}

	/**
	 * Gives the test user's customer a module {@code kitchensink} whose document {@code Thing} has an edit view with a data
	 * grid {@code rows} whose links are given, and makes the context the edit view of that document.
	 */
	private SmartClientAutomationContext contextOfAViewWithGridLinks(org.skyve.impl.metadata.view.widget.Link... links) throws ReflectiveOperationException {
		org.skyve.impl.metadata.customer.CustomerImpl customer = mock(org.skyve.impl.metadata.customer.CustomerImpl.class);
		org.skyve.impl.metadata.model.document.DocumentImpl document = mock(org.skyve.impl.metadata.model.document.DocumentImpl.class);
		org.skyve.impl.metadata.module.ModuleImpl module = mock(org.skyve.impl.metadata.module.ModuleImpl.class);
		org.skyve.impl.metadata.view.ViewImpl view = new org.skyve.impl.metadata.view.ViewImpl();
		view.setName("edit");
		org.skyve.impl.metadata.view.widget.bound.tabular.DataGrid grid = new org.skyve.impl.metadata.view.widget.bound.tabular.DataGrid();
		grid.setBinding("rows");
		org.skyve.impl.metadata.view.widget.bound.tabular.DataGridContainerColumn column = new org.skyve.impl.metadata.view.widget.bound.tabular.DataGridContainerColumn();
		column.getWidgets().addAll(List.of(links));
		grid.getColumns().add(column);
		view.getContained().add(grid);
		when(fixture.testUser.getCustomer()).thenReturn(customer);
		when(customer.getModule("kitchensink")).thenReturn(module);
		when(module.getDocument(customer, "Thing")).thenReturn(document);
		when(document.getView(any(), any(), anyString())).thenReturn(view);
		return pushContext("kitchensink", "Thing");
	}

	/** A link in a data grid's rows that the view shows leading to another page is followed, not pressed as an action. */
	@Test
	void aDataGridLinkThatLeadsToAnotherPageIsFollowedAndTheContextLosesItsView() throws ReflectiveOperationException {
		SmartClientAutomationContext context = contextOfAViewWithGridLinks(
				viewLink("Grant Access", new org.skyve.impl.metadata.view.reference.ActionReference()),
				viewLink("Open Contact", new org.skyve.impl.metadata.view.reference.ExternalReference()),
				viewLink("Run", new org.skyve.impl.metadata.view.reference.ImplicitActionReference()),
				viewLink(null, new org.skyve.impl.metadata.view.reference.ExternalReference()));
		DataGridLink open = link(null);
		open.setText("Open");
		doReturn(Boolean.FALSE).when(executor).clickDataGridLink(eq(open), eq("Open"), eq(false));
		executor.executeDataGridLink(open);
		assertAll(() -> verify(executor.selenide).trace("Click the link containing 'Open' in a row of data grid [rows] (it leads to another page)"),
					() -> assertNull(context.getDocumentName(), "the page it reaches is not the view's"),
					() -> assertNull(context.getViewType()),
					() -> assertNull(context.getList()),
					() -> verify(executor.selenide, never()).verifySuccess());
	}

	/** Links whose shown value matches the text decide whether it is an action, else every link of the grid does. */
	@Test
	void aDataGridLinkIsAnActionWhenEveryLinkItMatchesIsOne() throws ReflectiveOperationException {
		SmartClientAutomationContext context = contextOfAViewWithGridLinks(
				viewLink("Grant Access", new org.skyve.impl.metadata.view.reference.ActionReference()),
				viewLink("Run", new org.skyve.impl.metadata.view.reference.ImplicitActionReference()),
				viewLink("Open Contact", new org.skyve.impl.metadata.view.reference.ExternalReference()));
		context.setUxui("desktop");
		when(Boolean.valueOf(executor.selenide.verifySuccess())).thenReturn(Boolean.TRUE);
		DataGridLink grant = link(null);
		grant.setText("Grant");
		DataGridLink run = link(null);
		run.setText("Run");
		DataGridLink computed = link(null);
		computed.setText("made by an expression");
		DataGridLink elsewhere = link(null);
		elsewhere.setBinding("other");
		elsewhere.setText("Anything");
		doReturn(Boolean.FALSE).when(executor).clickDataGridLink(any(), anyString(), anyBoolean());
		executor.executeDataGridLink(grant);
		executor.executeDataGridLink(run);
		executor.executeDataGridLink(elsewhere);
		executor.executeDataGridLink(computed);
		verify(executor).clickDataGridLink(grant, "Grant", true);
		verify(executor).clickDataGridLink(run, "Run", true);
		verify(executor).clickDataGridLink(elsewhere, "Anything", true);
		// no link matches the computed text, so every link of the grid counts, and one leads elsewhere
		verify(executor).clickDataGridLink(computed, "made by an expression", false);
	}

	/** A failure in the automation's before procedure stops the run, whatever the strategy, so no interaction runs. */
	@Test
	void aFailureInTheBeforeProcedureStopsTheRunEvenUnderVerify() {
		doThrow(new IllegalStateException("There is no earlier page")).when(executor.selenide).back();
		Automation automation = automation("Verify", "<before><navigateBack/></before>" +
								"<interaction name=\"i\"><method><comment>never</comment></method></interaction>");
		AssertionError e = assertThrows(AssertionError.class, () -> executor.executeAutomation(automation));
		String eMessage = e.getMessage();
		assertAll(() -> assertTrue(eMessage.contains("There is no earlier page"), eMessage),
					() -> verify(executor.selenide, never()).trace("never"));
	}

	/** A failure with no browser window to photograph leaves no failure files. */
	@Test
	void aFailureWithNoBrowserWindowLeavesNoFailureFiles(@TempDir Path directory) throws IOException {
		executor.useSettings(SailSettings.resolve(SailSettings.Environment.none(), List.of(SailSettings.code().failureDir(directory).layer())));
		doThrow(new IllegalStateException("There is no earlier page")).when(executor.selenide).back();
		Automation automation = automation("Assert", "<interaction name=\"i\"><method><navigateBack/></method></interaction>");
		assertThrows(AssertionError.class, () -> executor.executeAutomation(automation));
		try (Stream<Path> listed = Files.list(directory)) {
			assertEquals(List.of(), listed.toList());
		}
	}

	/** A step with static, short-named and unreadable methods describes only its properties. */
	@SuppressWarnings("static-method")
	public static class OddStep extends DataEnter {
		/** A static getter: not a property. */
		public static String getStatic() {
			return "static";
		}

		/** A getter with no name after the get: not a property. */
		public String get() {
			return "bare";
		}

		/** A boolean property. */
		public boolean isLoud() {
			return true;
		}

		/** A boolean getter with no name after the is: not a property. */
		public boolean is() {
			return true;
		}
	}

	/** Only a step's own getters are its properties. */
	@Test
	@SuppressWarnings("static-method")
	void onlyAStepsOwnGettersAreItsProperties() {
		OddStep step = new OddStep();
		step.setBinding("name");
		Map<String, String> properties = InterpretedWebDriverExecutor.properties(step);
		assertAll(() -> assertEquals("true", properties.get("loud")),
					() -> assertEquals("name", properties.get("binding")),
					() -> assertFalse(properties.containsKey("static"), properties.toString()),
					() -> assertFalse(properties.containsKey(""), properties.toString()));
	}

	/** Under no strategy the checks after a step check nothing. */
	@Test
	void underNoStrategyTheChecksAfterAStepCheckNothing() {
		Automation automation = automation("None", "<interaction name=\"i\"><method><comment>x</comment><testSuccess/><testFailure/></method></interaction>");
		executor.executeAutomation(automation);
		verify(executor.selenide, never()).verifySuccess();
		verify(executor.selenide, never()).verifyFailure();
	}

	/** A membership's value is split into its members, whose blanks are left out. */
	@Test
	@SuppressWarnings("static-method")
	void aMembershipsValueIsSplitIntoItsMembers() {
		assertAll(() -> assertEquals(List.of("A", "B"), InterpretedWebDriverExecutor.membershipItems(" A | |B|")),
					() -> assertEquals(List.of(), InterpretedWebDriverExecutor.membershipItems(null)));
	}

	/** A context with no document has no ordered collection. */
	@Test
	void aContextWithNoDocumentHasNoOrderedCollection() throws ReflectiveOperationException {
		pushContext("shop", null);
		assertFalse(executor.isOrderedCollection("lines"));
	}

	/** A success is checked after an ordinary step, and after an upload that was not refused. */
	@Test
	void testSuccessAfterAnOrdinaryStepOrAnUploadThatWasNotRefusedChecksThePage() {
		when(Boolean.valueOf(executor.selenide.verifySuccess())).thenReturn(Boolean.TRUE);
		doNothing().when(executor).executeUpload(any(Upload.class));
		executor.executeAutomation(automation("Verify", "<interaction name=\"i\"><method><comment>x</comment><testSuccess/></method></interaction>"));
		executor.executeAutomation(automation("Verify", "<interaction name=\"i\"><method><upload action=\"Up\" file=\"f.txt\"/><testSuccess/></method></interaction>"));
		verify(executor.selenide, times(2)).trace("Test success");
		verify(executor.selenide, times(2)).verifySuccess();
	}

	/** An upload that was not refused on its page says nothing of a refusal. */
	@Test
	void anUploadThatWasNotRefusedSaysNothing() {
		executor.uploadRefused(null);
		verify(executor.selenide, never()).trace(startsWith("    The upload was refused"));
	}

	/** A data grid link in a context with no document is pressed as an action: there is no view to say it is not one. */
	@Test
	void aDataGridLinkInAContextWithNoDocumentIsPressedAsAnAction() throws ReflectiveOperationException {
		pushContext("kitchensink", null);
		executor.putVariable("verb", "Grant");
		DataGridLink grant = link(Boolean.FALSE);
		doReturn(Boolean.FALSE).when(executor).clickDataGridLink(any(), anyString(), anyBoolean());
		executor.executeDataGridLink(grant);
		verify(executor).clickDataGridLink(grant, "Grant Access", true);
	}
}
