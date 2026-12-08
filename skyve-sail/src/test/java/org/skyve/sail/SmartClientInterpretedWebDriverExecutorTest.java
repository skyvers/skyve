package org.skyve.sail;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyBoolean;
import static org.mockito.ArgumentMatchers.anyLong;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.ArgumentMatchers.isNull;
import static org.mockito.ArgumentMatchers.startsWith;
import static org.mockito.Mockito.inOrder;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;
import static org.mockito.Mockito.withSettings;

import java.io.File;
import java.time.Duration;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;
import java.util.function.IntPredicate;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.mockito.InOrder;
import org.openqa.selenium.JavascriptExecutor;
import org.openqa.selenium.WebDriver;
import org.openqa.selenium.WebDriver.Options;
import org.openqa.selenium.WebDriver.Timeouts;
import org.openqa.selenium.WebElement;
import org.skyve.domain.messages.DomainException;
import org.skyve.impl.sail.execution.sc.Locator;
import org.skyve.impl.sail.execution.sc.Locator.InputType;
import org.skyve.impl.sail.execution.sc.Locator.Kind;
import org.skyve.impl.sail.execution.sc.SmartClientAutomationContext;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.router.UxUi;
import org.skyve.metadata.sail.language.Automation.TestStrategy;
import org.skyve.metadata.sail.language.step.Call;
import org.skyve.metadata.sail.language.step.CallParameter;
import org.skyve.metadata.sail.language.step.CaptureCell;
import org.skyve.metadata.sail.language.step.CaptureTitle;
import org.skyve.metadata.sail.language.step.CaptureValue;
import org.skyve.metadata.sail.language.step.Execute;
import org.skyve.metadata.sail.language.step.ExecuteAsync;
import org.skyve.metadata.sail.language.step.TestGridRows;
import org.skyve.metadata.sail.language.step.TestMessage;
import org.skyve.metadata.sail.language.step.TestMessage.MessageType;
import org.skyve.metadata.sail.language.step.TestValue;
import org.skyve.metadata.sail.language.step.TestWidget;
import org.skyve.metadata.sail.language.step.interaction.DataEnter;
import org.skyve.metadata.sail.language.step.interaction.DataEnter.Match;
import org.skyve.metadata.sail.language.step.interaction.TabSelect;
import org.skyve.metadata.sail.language.step.interaction.Upload;
import org.skyve.metadata.sail.language.step.interaction.grids.DataGridEdit;
import org.skyve.metadata.sail.language.step.interaction.grids.DataGridLink;
import org.skyve.metadata.sail.language.step.interaction.grids.DataGridMove;
import org.skyve.metadata.sail.language.step.interaction.grids.DataGridNew;
import org.skyve.metadata.sail.language.step.interaction.grids.DataGridRemove;
import org.skyve.metadata.sail.language.step.interaction.grids.DataGridSelect;
import org.skyve.metadata.sail.language.step.interaction.grids.DataGridZoom;
import org.skyve.metadata.sail.language.step.interaction.grids.ListGridClearFilter;
import org.skyve.metadata.sail.language.step.interaction.grids.ListGridFilter;
import org.skyve.metadata.sail.language.step.interaction.grids.ListGridFilter.FilterOperator;
import org.skyve.metadata.sail.language.step.interaction.grids.ListGridSelect;
import org.skyve.metadata.sail.language.step.interaction.grids.ListGridSort;
import org.skyve.metadata.sail.language.step.interaction.grids.ListGridTool;
import org.skyve.metadata.sail.language.step.interaction.grids.ListGridTool.Tool;
import org.skyve.metadata.sail.language.step.interaction.grids.ListMembershipMove;
import org.skyve.metadata.sail.language.step.interaction.lookup.LookupDescriptionAutoComplete;
import org.skyve.metadata.sail.language.step.interaction.lookup.LookupDescriptionEdit;
import org.skyve.metadata.sail.language.step.interaction.lookup.LookupDescriptionNew;
import org.skyve.metadata.sail.language.step.interaction.lookup.LookupDescriptionPick;
import org.skyve.metadata.sail.language.step.interaction.navigation.NavigateBack;
import org.skyve.metadata.sail.language.step.interaction.navigation.NavigateLink;
import org.skyve.metadata.sail.language.step.interaction.navigation.Refresh;
import org.skyve.metadata.sail.language.step.interaction.session.SwitchMode;
import org.skyve.metadata.view.View.ViewType;
import org.skyve.sail.commands.impl.SmartClientCheckboxCommand;
import org.skyve.sail.commands.impl.SmartClientDataGridButtonCommand;
import org.skyve.sail.commands.impl.SmartClientDataGridSelectCommand;
import org.skyve.sail.commands.impl.SmartClientListGridSelectCommand;
import org.skyve.sail.commands.impl.SmartClientLookupDescriptionByRowCommand;
import org.skyve.sail.commands.impl.SmartClientLookupDescriptionBySearchCommand;
import org.skyve.sail.commands.impl.SmartClientRadioCommand;
import org.skyve.sail.commands.impl.SmartClientSelectOneCommand;
import org.skyve.sail.commands.impl.SmartClientTabCommand;
import org.skyve.sail.commands.impl.SmartClientTextCommand;

import com.codeborne.selenide.SelenideElement;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Unit tests of the SmartClient executor's steps that need no metadata: the browser is a mock
 * {@link SmartClientSelenide}, and each test gives the executor a view whose locators it names, so that each step is
 * checked for what it asks the browser to do and for how it fails. The steps that read metadata (actions, the views
 * that lookups, zooms and list grids open, generated data and menus) are tested in skyve-war, by
 * {@code SmartClientInterpretedWebDriverExecutorH2Test}.
 * <p>
 * The data grid and list grid gestures check for error messages straight after the gesture, as the PrimeFaces executor
 * does, so that a gesture the server refused (a zoom into a row the conversation no longer holds, say) fails at that
 * step instead of being dismissed by the next one.
 */
class SmartClientInterpretedWebDriverExecutorTest {
	/** What the browser describes as showing, for the failure messages. */
	private static final String PROBLEM = "warn message: An error occurred while processing your request.";
	/** A classpath resource that is a file on disk, for uploads. */
	private static final String FILE = "org/skyve/sail/smartclient-sail.js";

	/** The browser, a mock. */
	private SmartClientSelenide selenide;
	/** The executor under test. */
	private TestExecutor executor;

	/**
	 * Exposes the context stack, so that a test can give the executor a view without generating its locators from
	 * metadata, and read the view the executor is on afterwards.
	 */
	private static final class TestExecutor extends SmartClientInterpretedWebDriverExecutor {
		/**
		 * Creates an executor that drives the mock browser.
		 *
		 * @param selenide	the browser
		 */
		TestExecutor(@Nonnull SmartClientSelenide selenide) {
			super(selenide);
		}

		/**
		 * Pushes a view onto the context stack, as navigating to it would.
		 *
		 * @param context	the view
		 */
		void show(@Nonnull SmartClientAutomationContext context) {
			push(context);
		}

		/**
		 * Returns the view on top of the context stack.
		 *
		 * @return the view, or {@code null} if there is none
		 */
		@Nullable SmartClientAutomationContext top() {
			return peek();
		}
	}

	/**
	 * A desktop edit view whose locators are the ones a test names.
	 */
	private static final class Page extends SmartClientAutomationContext {
		/** The locators, by identifier. */
		private final Map<String, List<Locator>> locators = new TreeMap<>();

		/**
		 * Creates a desktop edit view of a document.
		 *
		 * @param moduleName	the module
		 * @param documentName	the document
		 */
		Page(@Nullable String moduleName, @Nullable String documentName) {
			setModuleName(moduleName);
			setDocumentName(documentName);
			setViewType(ViewType.edit);
			setUxui(UxUi.DESKTOP_NAME);
		}

		/**
		 * Adds the locators of an identifier.
		 *
		 * @param identifier	the identifier, such as {@code lines.zoom}
		 * @param found	its locators
		 * @return this
		 */
		@Nonnull Page with(@Nonnull String identifier, @Nonnull Locator... found) {
			locators.put(identifier, List.of(found));
			return this;
		}

		@Override
		public @Nullable List<Locator> getLocators(@Nonnull String identifier) {
			return locators.get(identifier);
		}
	}

	/**
	 * Gives the executor a view whose locators are the ones named, each a data grid widget.
	 *
	 * @param identifiers	the locator identifiers, such as {@code lines.zoom}
	 */
	private void view(@Nonnull String... identifiers) {
		Page page = new Page("m", "D");
		for (String identifier : identifiers) {
			page.with(identifier, gridLocator(identifier));
		}
		executor.show(page);
	}

	/**
	 * Returns the locator {@link #view(String...)} gives an identifier.
	 *
	 * @param identifier	the identifier
	 * @return the locator
	 */
	private static @Nonnull Locator gridLocator(@Nonnull String identifier) {
		return Locator.widget(null, Kind.dataGrid, identifier, null, null, null);
	}

	/**
	 * Gives the executor a view.
	 *
	 * @param page	the view
	 * @return the view
	 */
	private @Nonnull Page show(@Nonnull Page page) {
		executor.show(page);
		return page;
	}

	/**
	 * Returns the view the executor is on.
	 *
	 * @return the context
	 */
	private @Nonnull SmartClientAutomationContext top() {
		SmartClientAutomationContext result = executor.top();
		assertNotNull(result, "the executor is on no view");
		return result;
	}

	/**
	 * Makes a locator whose text is its name.
	 *
	 * @param name	the name
	 * @param inputType	how data is entered, or {@code null}
	 * @return the locator
	 */
	private static @Nonnull Locator loc(@Nonnull String name, @Nullable InputType inputType) {
		return new Locator(name, inputType);
	}

	/**
	 * Makes a locator, whose text is its name, of a widget that takes no data.
	 *
	 * @param name	the name
	 * @return the locator
	 */
	private static @Nonnull Locator loc(@Nonnull String name) {
		return new Locator(name);
	}

	/** Creates the executor with a mock browser whose gestures succeed and that shows no error. */
	@BeforeEach
	void setUp() {
		selenide = mock(SmartClientSelenide.class);
		executor = new TestExecutor(selenide);
		// settings from no sources: never this JVM's system properties, environment or properties file
		executor.useSettings(SailSettings.resolve(SailSettings.Environment.none(), List.of()));
		when(Boolean.valueOf(selenide.dataGridSelect(any()))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.dataGridButton(any()))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.listGridSelect(any()))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.verifySuccess())).thenReturn(Boolean.TRUE);
		when(selenide.describeMessages()).thenReturn(PROBLEM);
	}

	/**
	 * Runs the executor under the None test strategy.
	 */
	private void noneStrategy() {
		executor.useSettings(SailSettings.resolve(SailSettings.Environment.none(),
													List.of(SailSettings.code().testStrategy(TestStrategy.None).layer())));
	}

	// ------------------------------------------------------------------ data grid and list grid error checks

	/** The zoom's own check fails, after the row select's check passed: the failure names the zoom and the problem. */
	@Test
	void dataGridZoomFailsAtTheZoomWhenAnErrorShows() {
		view("lines.select", "lines.zoom");
		when(Boolean.valueOf(selenide.verifySuccess())).thenReturn(Boolean.TRUE, Boolean.FALSE);
		DataGridZoom zoom = new DataGridZoom();
		zoom.setBinding("lines");
		zoom.setRow(Integer.valueOf(2));

		AssertionError e = assertThrows(AssertionError.class, () -> executor.executeDataGridZoom(zoom));
		String eMessage = e.getMessage();

		assertAll(() -> assertTrue(eMessage.contains("expected no error messages after <DataGridZoom /> but found: " + PROBLEM),
									eMessage),
					() -> verify(selenide).dataGridButton(any()),
					() -> verify(selenide, times(2)).verifySuccess());
	}

	/** A select and a remove that show no error pass, each having checked once (the remove's select checks too). */
	@Test
	void dataGridSelectAndRemoveCheckForErrors() {
		view("lines.select", "lines.remove");
		DataGridSelect select = new DataGridSelect();
		select.setBinding("lines");
		select.setRow(Integer.valueOf(0));
		DataGridRemove remove = new DataGridRemove();
		remove.setBinding("lines");
		remove.setRow(Integer.valueOf(1));

		executor.executeDataGridSelect(select);
		executor.executeDataGridRemove(remove);

		assertAll(() -> verify(selenide, times(3)).verifySuccess(),
					() -> verify(selenide, never()).endInlineEditing(),
					() -> verify(selenide, never()).ok());
	}

	/** A select whose server call failed fails at the select, before anything else is clicked. */
	@Test
	void dataGridSelectFailsWhenAnErrorShows() {
		view("lines.select", "lines.zoom");
		when(Boolean.valueOf(selenide.verifySuccess())).thenReturn(Boolean.FALSE);
		DataGridZoom zoom = new DataGridZoom();
		zoom.setBinding("lines");
		zoom.setRow(Integer.valueOf(0));

		AssertionError e = assertThrows(AssertionError.class, () -> executor.executeDataGridZoom(zoom));
		String eMessage = e.getMessage();

		assertAll(() -> assertTrue(eMessage.contains("expected no error messages after <DataGridSelect />"), eMessage),
					() -> verify(selenide, never()).dataGridButton(any()));
	}

	/** A list grid select whose selected event failed fails at the select. */
	@Test
	void listGridSelectFailsWhenAnErrorShows() {
		view("m.q.select");
		when(Boolean.valueOf(selenide.verifySuccess())).thenReturn(Boolean.FALSE);
		ListGridSelect select = new ListGridSelect();
		select.setModuleName("m");
		select.setQueryName("q");
		select.setRow(Integer.valueOf(0));

		AssertionError e = assertThrows(AssertionError.class, () -> executor.executeListGridSelect(select));
		String eMessage = e.getMessage();

		assertTrue(eMessage.contains("expected no error messages after <ListGridSelect /> but found: " + PROBLEM),
					eMessage);
	}

	/** Under the None strategy nothing is checked, as for every other check. */
	@Test
	void noneStrategyDoesNotCheck() {
		noneStrategy();
		view("lines.select");
		DataGridSelect select = new DataGridSelect();
		select.setBinding("lines");
		select.setRow(Integer.valueOf(0));

		executor.executeDataGridSelect(select);

		verify(selenide, never()).verifySuccess();
	}

	// ------------------------------------------------------------------ switch mode, scripts and calls

	/** The SmartClient executor cannot drive PrimeFaces, so a switch to it fails, saying which executor to use. */
	@Test
	void switchModeFailsForAnotherUxUi() {
		Page page = new Page("m", "D");
		page.setUxui("external");
		show(page);

		MetaDataException e = assertThrows(MetaDataException.class, () -> executor.executeSwitchMode(new SwitchMode()));
		String eMessage = e.getMessage();

		assertAll(() -> assertTrue(eMessage.contains("targets PrimeFaces for uxui external"), eMessage),
					() -> verify(selenide, never()).switchToSmartClient());
	}

	/** Switching mode in the desktop UX/UI switches the browser's session to SmartClient. */
	@Test
	void switchModeSwitchesToSmartClient() {
		show(new Page("m", "D"));

		executor.executeSwitchMode(new SwitchMode());

		verify(selenide).switchToSmartClient();
	}

	/**
	 * Gives the mock browser a driver that runs scripts, returning the result given.
	 *
	 * @param result	what every script returns
	 * @return the driver
	 */
	private @Nonnull WebDriver driver(@Nullable Object result) {
		WebDriver driver = mock(WebDriver.class, withSettings().extraInterfaces(JavascriptExecutor.class));
		Options options = mock(Options.class);
		Timeouts timeouts = mock(Timeouts.class);
		when(driver.manage()).thenReturn(options);
		when(options.timeouts()).thenReturn(timeouts);
		when(timeouts.getScriptTimeout()).thenReturn(Duration.ofSeconds(30));
		when(((JavascriptExecutor) driver).executeScript(anyString(), any())).thenReturn(result);
		selenide.driver = driver;
		when(selenide.timeout()).thenReturn(Duration.ofSeconds(5));
		return driver;
	}

	/**
	 * An execute step ends the inline edit in progress first, then runs its script and keeps the result, then lets
	 * SmartClient settle.
	 */
	@Test
	void executeEndsInlineEditingThenRunsTheScriptAndSettles() {
		WebDriver driver = driver("42");
		Page page = show(new Page("m", "D"));
		page.setInlineGridBinding("lines");
		Execute execute = new Execute();
		execute.setScript("return 42;");
		execute.setVariable("answer");

		executor.executeExecute(execute);

		InOrder order = inOrder(selenide, driver);
		assertAll(() -> assertEquals("42", executor.getVariable("answer")),
					() -> assertNull(page.getInlineGridBinding()),
					() -> order.verify(selenide).endInlineEditing(),
					() -> order.verify((JavascriptExecutor) driver).executeScript(anyString(), any()),
					() -> order.verify(selenide).settle());
	}

	/** An async execute step runs its script and keeps its promise's value, then lets SmartClient settle. */
	@Test
	void executeAsyncRunsTheScriptAndSettles() {
		driver("done");
		ExecuteAsync execute = new ExecuteAsync();
		execute.setScript("return 'done';");
		execute.setVariable("outcome");

		executor.executeExecuteAsync(execute);

		assertAll(() -> assertEquals("done", executor.getVariable("outcome")),
					() -> verify(selenide).settle());
	}

	/** A call runs its class with its tokens substituted and keeps the result, then lets SmartClient settle. */
	@Test
	void callRunsTheClassAndSettles() {
		Call call = new Call();
		call.setClassName(EchoCall.class.getName());
		CallParameter text = new CallParameter();
		text.setName("text");
		text.setValue("echo {run}");
		call.getParameters().add(text);
		call.setVariable("echo");

		executor.executeCall(call);

		assertAll(() -> assertEquals("echo " + executor.getRunToken(), executor.getVariable("echo")),
					() -> verify(selenide).settle());
	}

	// ------------------------------------------------------------------ navigation

	/** Back and Reload leave the page, so an inline edit in progress is forgotten without touching the page. */
	@Test
	void backAndRefreshAbandonInlineEditing() {
		Page page = show(new Page("m", "D"));
		page.setInlineGridBinding("lines");
		executor.executeNavigateBack(new NavigateBack());
		boolean abandonedByBack = (page.getInlineGridBinding() == null);

		page.setInlineGridBinding("lines");
		executor.executeRefresh(new Refresh());

		assertAll(() -> assertTrue(abandonedByBack),
					() -> assertNull(page.getInlineGridBinding()),
					() -> verify(selenide).back(),
					() -> verify(selenide).reload(),
					() -> verify(selenide, never()).endInlineEditing(),
					() -> verify(selenide, times(2)).trace("    the inline edit of data grid [lines] is abandoned with its page"));
	}

	/** A step that leaves the page with no inline edit in progress, or no view, has nothing to abandon. */
	@Test
	void backWithoutAnInlineEditAbandonsNothing() {
		executor.executeRefresh(new Refresh());
		show(new Page("m", "D"));
		executor.executeNavigateBack(new NavigateBack());

		assertAll(() -> verify(selenide).reload(),
					() -> verify(selenide).back(),
					() -> verify(selenide, never()).trace(startsWith("    the inline edit")));
	}

	/** A step that needs a view fails before any navigation. */
	@Test
	void aStepNeedsAView() {
		TabSelect tab = new TabSelect();
		tab.setTabPath("Details");

		IllegalStateException e = assertThrows(IllegalStateException.class, () -> executor.executeTabSelect(tab));

		assertEquals("There is no view to interact with: navigate to one first", e.getMessage());
	}

	// ------------------------------------------------------------------ dialogs in the way

	/** A message left by an earlier step is dismissed before the next step uses the view. */
	@Test
	void aMessageInTheWayIsDismissed() {
		show(new Page("m", "D").with("Details Tab", loc("tab")));
		when(selenide.dialogKind()).thenReturn("say");
		when(Boolean.valueOf(selenide.tab(any()))).thenReturn(Boolean.TRUE);
		TabSelect tab = new TabSelect();
		tab.setTabPath("Details");

		executor.executeTabSelect(tab);

		InOrder order = inOrder(selenide);
		order.verify(selenide).ok();
		order.verify(selenide).tab(new SmartClientTabCommand("tab"));
	}

	/** An unanswered question fails the next step: answering it is the script's job. */
	@Test
	void anUnansweredQuestionFailsTheNextStep() {
		show(new Page("m", "D").with("Details Tab", loc("tab")));
		when(selenide.dialogKind()).thenReturn("ask");
		when(selenide.dialogMessage()).thenReturn("ask 'Sure?'");
		TabSelect tab = new TabSelect();
		tab.setTabPath("Details");

		IllegalStateException e = assertThrows(IllegalStateException.class, () -> executor.executeTabSelect(tab));

		assertAll(() -> assertEquals("An unanswered question is showing: ask 'Sure?'", e.getMessage()),
					() -> verify(selenide, never()).tab(any()),
					() -> verify(selenide, never()).ok());
	}

	// ------------------------------------------------------------------ tabs

	/** A path of tabs selects each tab along it in turn, by its path so far. */
	@Test
	void tabSelectSelectsEachTabAlongThePath() {
		show(new Page("m", "D").with("Outer Tab", loc("outer")).with("Outer::Inner Tab", loc("inner")));
		when(Boolean.valueOf(selenide.tab(any()))).thenReturn(Boolean.TRUE);
		TabSelect tab = new TabSelect();
		tab.setTabPath("Outer::Inner");

		executor.executeTabSelect(tab);

		InOrder order = inOrder(selenide);
		order.verify(selenide).tab(new SmartClientTabCommand("outer"));
		order.verify(selenide).tab(new SmartClientTabCommand("inner"));
	}

	/** A nested tab with no locator by its path is found by its own title; the next locator is tried if one fails. */
	@Test
	void tabSelectFallsBackToTheTabsTitleAndTheNextLocator() {
		show(new Page("m", "D").with("Outer Tab", loc("outer")).with("Inner Tab", loc("hidden"), loc("inner"), loc("unused")));
		when(Boolean.valueOf(selenide.tab(new SmartClientTabCommand("outer")))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.tab(new SmartClientTabCommand("inner")))).thenReturn(Boolean.TRUE);
		TabSelect tab = new TabSelect();
		tab.setTabPath("Outer::Inner");

		executor.executeTabSelect(tab);

		assertAll(() -> verify(selenide).tab(new SmartClientTabCommand("hidden")),
					() -> verify(selenide).tab(new SmartClientTabCommand("inner")),
					() -> verify(selenide, never()).tab(new SmartClientTabCommand("unused")));
	}

	/** A tab that is not on the view fails as a script error; one that cannot be selected fails the step. */
	@Test
	void tabSelectFailsForATabNotOnTheViewOrNotSelected() {
		show(new Page("m", "D").with("Outer Tab", loc("outer")));
		TabSelect missing = new TabSelect();
		missing.setTabPath("Missing");
		TabSelect disabled = new TabSelect();
		disabled.setTabPath("Outer");

		MetaDataException notOnView = assertThrows(MetaDataException.class, () -> executor.executeTabSelect(missing));
		String notOnViewMessage = notOnView.getMessage();
		DomainException notSelected = assertThrows(DomainException.class, () -> executor.executeTabSelect(disabled));

		assertAll(() -> assertTrue(notOnViewMessage.contains("(no tab [Missing])"), notOnViewMessage),
					() -> assertEquals("Tab [Outer] not selected", notSelected.getMessage()));
	}

	// ------------------------------------------------------------------ data entry

	/**
	 * Makes a data entry step.
	 *
	 * @param binding	the binding
	 * @param value	the value
	 * @return the step
	 */
	private static @Nonnull DataEnter dataEnter(@Nonnull String binding, @Nullable String value) {
		DataEnter result = new DataEnter();
		result.setBinding(binding);
		if (value != null) {
			result.setValue(value);
		}
		return result;
	}

	/** Data entry enters the value as the widget takes it, then waits for the page's response. */
	@Test
	void dataEnterEntersTheValueAsTheWidgetTakesIt() {
		show(new Page("m", "D").with("check", loc("check", InputType.CHECKBOX))
								.with("combo", loc("combo", InputType.COMBO))
								.with("radio", loc("radio", InputType.RADIO))
								.with("lookup", loc("lookup", InputType.LOOKUP_DESCRIPTION))
								.with("rich", loc("rich", InputType.RICH_TEXT))
								.with("slider", loc("slider", InputType.SLIDER))
								.with("members", loc("members", InputType.MEMBERSHIP))
								.with("html", loc("html", InputType.HTML))
								.with("text", loc("text", InputType.TEXT)));
		when(Boolean.valueOf(selenide.checkbox(any()))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.selectOne(any()))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.radio(any()))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.lookupDescriptionBySearch(any()))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.richText(anyString(), any()))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.slider(anyString(), anyString()))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.membership(anyString(), any()))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.html(anyString(), any()))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.text(any()))).thenReturn(Boolean.TRUE);

		executor.executeDataEnter(dataEnter("check", "true"));
		executor.executeDataEnter(dataEnter("combo", "2"));
		executor.executeDataEnter(dataEnter("radio", "1"));
		executor.executeDataEnter(dataEnter("lookup", "Smith"));
		executor.executeDataEnter(dataEnter("rich", "<b>bold</b>"));
		executor.executeDataEnter(dataEnter("slider", "7"));
		executor.executeDataEnter(dataEnter("members", "A|B"));
		executor.executeDataEnter(dataEnter("html", "<p>para</p>"));
		executor.executeDataEnter(dataEnter("text", "run {run}"));

		String run = executor.getRunToken();
		assertAll(() -> verify(selenide).checkbox(new SmartClientCheckboxCommand("check", Boolean.TRUE)),
					() -> verify(selenide).selectOne(new SmartClientSelectOneCommand("combo", 2)),
					() -> verify(selenide).radio(new SmartClientRadioCommand("radio", 1)),
					() -> verify(selenide).lookupDescriptionBySearch(new SmartClientLookupDescriptionBySearchCommand("lookup", "Smith")),
					() -> verify(selenide).richText("rich", "<b>bold</b>"),
					() -> verify(selenide).slider("slider", "7"),
					() -> verify(selenide).membership("members", "A|B"),
					() -> verify(selenide).html("html", "<p>para</p>"),
					() -> verify(selenide).text(new SmartClientTextCommand("text", "run " + run, false)),
					() -> verify(selenide, times(9)).waitForFullPageResponse());
	}

	/** A text area and a rich text editor take the value's new lines; a single line field gets spaces for them. */
	@Test
	void dataEnterKeepsNewLinesOnlyForMultiLineWidgets() {
		show(new Page("m", "D").with("memo", loc("memo", InputType.TEXT))
								.with("name", loc("name", InputType.TEXT))
								.with("rich", loc("rich", InputType.RICH_TEXT)));
		when(Boolean.valueOf(selenide.multiLine("memo"))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.text(any()))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.richText(anyString(), any()))).thenReturn(Boolean.TRUE);

		executor.executeDataEnter(dataEnter("memo", "one\r\ntwo"));
		executor.executeDataEnter(dataEnter("name", "one\ntwo"));
		executor.executeDataEnter(dataEnter("rich", "one\ntwo"));
		executor.executeDataEnter(dataEnter("name", "single"));

		assertAll(() -> verify(selenide).text(new SmartClientTextCommand("memo", "one\ntwo", false)),
					() -> verify(selenide).text(new SmartClientTextCommand("name", "one two", false)),
					() -> verify(selenide).richText("rich", "one\ntwo"),
					() -> verify(selenide).text(new SmartClientTextCommand("name", "single", false)),
					// a value without new lines never asks whether the field keeps them, nor does a rich text editor
					() -> verify(selenide, never()).multiLine("rich"),
					() -> verify(selenide, times(1)).multiLine("name"));
	}

	/** A blank value clears a text field; the first locator that takes the value wins. */
	@Test
	void dataEnterTriesEachLocatorUntilOneTakesTheValue() {
		show(new Page("m", "D").with("text", loc("label"), loc("first", InputType.TEXT), loc("second", InputType.TEXT),
										loc("third", InputType.TEXT)));
		when(Boolean.valueOf(selenide.text(new SmartClientTextCommand("first", null, false)))).thenReturn(Boolean.FALSE);
		when(Boolean.valueOf(selenide.text(new SmartClientTextCommand("second", null, false)))).thenReturn(Boolean.TRUE);

		executor.executeDataEnter(dataEnter("text", null));

		assertAll(() -> verify(selenide).text(new SmartClientTextCommand("first", null, false)),
					() -> verify(selenide).text(new SmartClientTextCommand("second", null, false)),
					() -> verify(selenide, never()).text(new SmartClientTextCommand("third", null, false)));
	}

	/** Data entry fails as a script error for a binding not on the view or not taking data, and fails the step if refused. */
	@Test
	void dataEnterFailures() {
		show(new Page("m", "D").with("label", loc("label")).with("text", loc("text", InputType.TEXT)));

		MetaDataException notOnView = assertThrows(MetaDataException.class, () -> executor.executeDataEnter(dataEnter("missing", "x")));
		String notOnViewMessage = notOnView.getMessage();
		MetaDataException noEntry = assertThrows(MetaDataException.class, () -> executor.executeDataEnter(dataEnter("label", "x")));
		String noEntryMessage = noEntry.getMessage();
		DomainException refused = assertThrows(DomainException.class, () -> executor.executeDataEnter(dataEnter("text", "x")));
		String refusedMessage = refused.getMessage();

		assertAll(() -> assertTrue(notOnViewMessage.contains("binding [missing] is not supported or is not on the view"), notOnViewMessage),
					() -> assertTrue(noEntryMessage.contains("binding [label] is on the view but its widget does not take data entry"), noEntryMessage),
					() -> assertTrue(refusedMessage.contains("Data entry failed for binding [text]"), refusedMessage),
					() -> verify(selenide, never()).waitForFullPageResponse());
	}

	/** A slider needs a value, and a combo or radio takes an option's position. */
	@Test
	void dataEnterRejectsValuesTheWidgetCannotTake() {
		show(new Page("m", "D").with("slider", loc("slider", InputType.SLIDER)).with("combo", loc("combo", InputType.COMBO))
								.with("radio", loc("radio", InputType.RADIO)));

		MetaDataException slider = assertThrows(MetaDataException.class, () -> executor.executeDataEnter(dataEnter("slider", null)));
		MetaDataException combo = assertThrows(MetaDataException.class, () -> executor.executeDataEnter(dataEnter("combo", "First")));
		String comboMessage = combo.getMessage();
		MetaDataException radio = assertThrows(MetaDataException.class, () -> executor.executeDataEnter(dataEnter("radio", null)));
		String radioMessage = radio.getMessage();

		assertAll(() -> assertEquals("<dataEnter /> on a slider needs a value", slider.getMessage()),
					() -> assertTrue(comboMessage.contains("takes a zero-based option index, not [First]"), comboMessage),
					() -> assertTrue(radioMessage.contains("not [null]"), radioMessage),
					() -> verify(selenide, never()).selectOne(any()),
					() -> verify(selenide, never()).radio(any()));
	}

	/**
	 * While a data grid row is edited inline, a binding is first a column of that grid, and the row stays in edit; a
	 * binding the grid has no column of is the view's.
	 */
	@Test
	void dataEnterPrefersTheColumnOfTheRowEditedInline() {
		Page page = show(new Page("m", "D").with("lines.qty", loc("cell", InputType.TEXT))
											.with("qty", loc("form", InputType.TEXT))
											.with("name", loc("name", InputType.TEXT)));
		page.setInlineGridBinding("lines");
		when(Boolean.valueOf(selenide.text(any()))).thenReturn(Boolean.TRUE);

		executor.executeDataEnter(dataEnter("qty", "3"));
		executor.executeDataEnter(dataEnter("name", "Smith"));

		assertAll(() -> verify(selenide).text(new SmartClientTextCommand("cell", "3", false)),
					() -> verify(selenide, never()).text(new SmartClientTextCommand("form", "3", false)),
					() -> verify(selenide).text(new SmartClientTextCommand("name", "Smith", false)),
					() -> verify(selenide, never()).endInlineEditing(),
					() -> assertEquals("lines", page.getInlineGridBinding()));
	}

	/** An option is entered by its code or label: its position is found in the browser, then chosen by position. */
	@Test
	void dataEnterMatchChoosesTheOptionByCodeOrLabel() {
		show(new Page("m", "D").with("combo", loc("label"), loc("combo", InputType.COMBO))
								.with("radio", loc("radio", InputType.RADIO)));
		when(Integer.valueOf(selenide.optionIndex("combo", "two " + executor.getRunToken(), true))).thenReturn(Integer.valueOf(1));
		when(Integer.valueOf(selenide.optionIndex("radio", "Third", false))).thenReturn(Integer.valueOf(2));
		when(Boolean.valueOf(selenide.selectOne(any()))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.radio(any()))).thenReturn(Boolean.TRUE);
		DataEnter byCode = dataEnter("combo", "two {run}");
		byCode.setMatch(Match.code);
		DataEnter byLabel = dataEnter("radio", "Third");
		byLabel.setMatch(Match.label);

		executor.executeDataEnter(byCode);
		executor.executeDataEnter(byLabel);

		assertAll(() -> verify(selenide).selectOne(new SmartClientSelectOneCommand("combo", 1)),
					() -> verify(selenide).radio(new SmartClientRadioCommand("radio", 2)),
					() -> verify(selenide, times(2)).waitForFullPageResponse());
	}

	/** Matching an option needs a combo or radio on the view, and fails the step if the widget refuses it. */
	@Test
	void dataEnterMatchFailures() {
		show(new Page("m", "D").with("text", loc("text", InputType.TEXT)).with("combo", loc("combo", InputType.COMBO)));
		DataEnter missing = dataEnter("missing", "one");
		missing.setMatch(Match.code);
		DataEnter text = dataEnter("text", "one");
		text.setMatch(Match.label);
		DataEnter refused = dataEnter("combo", "one");
		refused.setMatch(Match.code);

		MetaDataException notOnView = assertThrows(MetaDataException.class, () -> executor.executeDataEnter(missing));
		String notOnViewMessage = notOnView.getMessage();
		MetaDataException notAnOption = assertThrows(MetaDataException.class, () -> executor.executeDataEnter(text));
		String notAnOptionMessage = notAnOption.getMessage();
		DomainException failed = assertThrows(DomainException.class, () -> executor.executeDataEnter(refused));
		String failedMessage = failed.getMessage();

		assertAll(() -> assertTrue(notOnViewMessage.contains("binding [missing] is not supported"), notOnViewMessage),
					() -> assertTrue(notAnOptionMessage.contains("<dataEnter match=\"label\" /> with binding [text] needs a combo or radio"),
										notAnOptionMessage),
					() -> assertTrue(failedMessage.contains("Data entry failed for binding [combo]"), failedMessage));
	}

	// ------------------------------------------------------------------ lookup descriptions

	/** A lookup auto complete types its search and picks the first match; a pick by row picks that row. */
	@Test
	void lookupDescriptionSearchesOrPicksARow() {
		show(new Page("m", "D").with("contact", loc("disabled"), loc("contact")));
		when(Boolean.valueOf(selenide.lookupDescriptionBySearch(new SmartClientLookupDescriptionBySearchCommand("contact", "Sm")))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.lookupDescriptionBySearch(new SmartClientLookupDescriptionBySearchCommand("contact", null)))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.lookupDescriptionByRow(new SmartClientLookupDescriptionByRowCommand("contact", 3)))).thenReturn(Boolean.TRUE);
		LookupDescriptionAutoComplete search = new LookupDescriptionAutoComplete();
		search.setBinding("contact");
		search.setSearch("Sm");
		LookupDescriptionAutoComplete none = new LookupDescriptionAutoComplete();
		none.setBinding("contact");
		LookupDescriptionPick pick = new LookupDescriptionPick();
		pick.setBinding("contact");
		pick.setRow(Integer.valueOf(3));

		executor.executeLookupDescriptionAutoComplete(search);
		executor.executeLookupDescriptionAutoComplete(none);
		executor.executeLookupDescriptionPick(pick);

		assertAll(() -> verify(selenide).lookupDescriptionBySearch(new SmartClientLookupDescriptionBySearchCommand("disabled", "Sm")),
					() -> verify(selenide).lookupDescriptionBySearch(new SmartClientLookupDescriptionBySearchCommand("contact", "Sm")),
					() -> verify(selenide).lookupDescriptionBySearch(new SmartClientLookupDescriptionBySearchCommand("contact", null)),
					() -> verify(selenide).lookupDescriptionByRow(new SmartClientLookupDescriptionByRowCommand("disabled", 3)),
					() -> verify(selenide).lookupDescriptionByRow(new SmartClientLookupDescriptionByRowCommand("contact", 3)));
	}

	/** Picking by the row's text opens the drop-down with its picker; auto complete with a pick types the search first. */
	@Test
	void lookupDescriptionPicksTheRowContainingTheText() {
		show(new Page("m", "D").with("contact", loc("contact")));
		when(Boolean.valueOf(selenide.lookupDescriptionContaining(anyString(), any(), anyString()))).thenReturn(Boolean.TRUE);
		LookupDescriptionPick pick = new LookupDescriptionPick();
		pick.setBinding("contact");
		pick.setRowContaining("Smith {run}");
		LookupDescriptionAutoComplete complete = new LookupDescriptionAutoComplete();
		complete.setBinding("contact");
		complete.setSearch("Sm");
		complete.setPick("Smith");

		executor.executeLookupDescriptionPick(pick);
		executor.executeLookupDescriptionAutoComplete(complete);

		assertAll(() -> verify(selenide).lookupDescriptionContaining("contact", null, "Smith " + executor.getRunToken()),
					() -> verify(selenide).lookupDescriptionContaining("contact", "Sm", "Smith"),
					() -> verify(selenide, never()).lookupDescriptionBySearch(any()));
	}

	/**
	 * While a row is edited inline, a lookup that is a column of the grid is that column's editor and the row stays in
	 * edit; a lookup the grid has no column of ends the inline edit first.
	 */
	@Test
	void lookupDescriptionUsesTheInlineColumnOrEndsTheInlineEdit() {
		Page page = show(new Page("m", "D").with("lines.contact", loc("cell")).with("owner", loc("owner")));
		page.setInlineGridBinding("lines");
		when(Boolean.valueOf(selenide.lookupDescriptionBySearch(any()))).thenReturn(Boolean.TRUE);
		LookupDescriptionAutoComplete column = new LookupDescriptionAutoComplete();
		column.setBinding("contact");
		column.setSearch("Sm");
		LookupDescriptionAutoComplete form = new LookupDescriptionAutoComplete();
		form.setBinding("owner");
		form.setSearch("Jo");

		executor.executeLookupDescriptionAutoComplete(column);
		boolean stillInline = "lines".equals(page.getInlineGridBinding());
		executor.executeLookupDescriptionAutoComplete(form);

		assertAll(() -> assertTrue(stillInline),
					() -> verify(selenide).lookupDescriptionBySearch(new SmartClientLookupDescriptionBySearchCommand("cell", "Sm")),
					() -> verify(selenide).lookupDescriptionBySearch(new SmartClientLookupDescriptionBySearchCommand("owner", "Jo")),
					() -> verify(selenide, times(1)).endInlineEditing(),
					() -> assertNull(page.getInlineGridBinding()));
	}

	/** A lookup not on the view fails as a script error; one that refuses every gesture fails the step. */
	@Test
	void lookupDescriptionFailures() {
		show(new Page("m", "D").with("contact", loc("contact")));
		LookupDescriptionPick missing = new LookupDescriptionPick();
		missing.setBinding("missing");
		missing.setRow(Integer.valueOf(0));
		LookupDescriptionPick disabled = new LookupDescriptionPick();
		disabled.setBinding("contact");
		disabled.setRow(Integer.valueOf(0));
		LookupDescriptionPick containing = new LookupDescriptionPick();
		containing.setBinding("contact");
		containing.setRowContaining("Smith");
		LookupDescriptionNew nu = new LookupDescriptionNew();
		nu.setBinding("contact");
		LookupDescriptionEdit edit = new LookupDescriptionEdit();
		edit.setBinding("contact");

		MetaDataException notOnView = assertThrows(MetaDataException.class, () -> executor.executeLookupDescriptionPick(missing));
		DomainException byRow = assertThrows(DomainException.class, () -> executor.executeLookupDescriptionPick(disabled));
		DomainException byText = assertThrows(DomainException.class, () -> executor.executeLookupDescriptionPick(containing));
		DomainException newFailed = assertThrows(DomainException.class, () -> executor.executeLookupDescriptionNew(nu));
		DomainException editFailed = assertThrows(DomainException.class, () -> executor.executeLookupDescriptionEdit(edit));

		assertAll(() -> assertEquals("<LookupDescriptionPick /> with binding [missing] is not on the view", notOnView.getMessage()),
					() -> assertEquals("Lookup description [contact] failed (is it disabled?)", byRow.getMessage()),
					() -> assertEquals("Lookup description [contact] failed (is it disabled?)", byText.getMessage()),
					() -> assertEquals("New on lookup description [contact] failed (is it disabled?)", newFailed.getMessage()),
					() -> assertEquals("Edit on lookup description [contact] failed (is it disabled?)", editFailed.getMessage()));
	}

	// ------------------------------------------------------------------ data grids

	/**
	 * An edit selects the row, then, when clicking it started editing it (an inline grid), needs no Edit button; the
	 * row is then edited inline.
	 */
	@Test
	void dataGridEditOfARowAlreadyInEdit() {
		view("lines.select", "lines.edit");
		when(Integer.valueOf(selenide.editRow(anyString()))).thenReturn(Integer.valueOf(1));
		DataGridEdit edit = new DataGridEdit();
		edit.setBinding("lines");
		edit.setRow(Integer.valueOf(1));

		executor.executeDataGridEdit(edit);

		assertAll(() -> verify(selenide).dataGridSelect(new SmartClientDataGridSelectCommand(gridLocator("lines.select").getLocator(), 1)),
					() -> verify(selenide, never()).dataGridButton(any()),
					() -> assertEquals("lines", top().getInlineGridBinding()));
	}

	/** An edit of a row that the select did not start editing presses the grid's Edit button. */
	@Test
	void dataGridEditPressesTheEditButton() {
		view("lines.select", "lines.edit");
		when(Integer.valueOf(selenide.editRow(anyString()))).thenReturn(Integer.valueOf(-1));
		DataGridEdit edit = new DataGridEdit();
		edit.setBinding("lines");
		edit.setRow(Integer.valueOf(1));

		executor.executeDataGridEdit(edit);

		assertAll(() -> verify(selenide).dataGridButton(new SmartClientDataGridButtonCommand(gridLocator("lines.edit").getLocator(), null)),
					() -> assertEquals("lines", top().getInlineGridBinding()));
	}

	/** A new row in an inline grid is edited inline, so no view opens. */
	@Test
	void dataGridNewInAnInlineGridEditsTheRowInline() {
		view("lines.new", "lines.inline");
		DataGridNew nu = new DataGridNew();
		nu.setBinding("lines");

		executor.executeDataGridNew(nu);

		assertAll(() -> verify(selenide).dataGridButton(new SmartClientDataGridButtonCommand(gridLocator("lines.new").getLocator(), null)),
					() -> verify(selenide, never()).dataGridSelect(any()),
					() -> verify(selenide).verifySuccess(),
					() -> assertEquals("lines", top().getInlineGridBinding()));
	}

	/** A row named by its text is found in the browser first. */
	@Test
	void dataGridRowContainingIsFoundInTheBrowser() {
		view("lines.select", "lines.remove");
		String rows = gridLocator("lines.select").getLocator();
		when(Integer.valueOf(selenide.rowContaining(rows, "Smith " + executor.getRunToken()))).thenReturn(Integer.valueOf(4));
		DataGridRemove remove = new DataGridRemove();
		remove.setBinding("lines");
		remove.setRowContaining("Smith {run}");

		executor.executeDataGridRemove(remove);

		assertAll(() -> verify(selenide).dataGridSelect(new SmartClientDataGridSelectCommand(rows, 4)),
					() -> verify(selenide).dataGridButton(new SmartClientDataGridButtonCommand(gridLocator("lines.remove").getLocator(), null)));
	}

	/** Data grid gestures fail as script errors for a grid not on the view or a missing row, and fail if refused. */
	@Test
	void dataGridGestureFailures() {
		view("lines.zoom", "lines.remove", "other.remove");
		DataGridZoom noRow = new DataGridZoom();
		noRow.setBinding("lines");
		DataGridSelect missing = new DataGridSelect();
		missing.setBinding("missing");
		missing.setRow(Integer.valueOf(0));
		DataGridRemove noRows = new DataGridRemove();
		noRows.setBinding("other");
		noRows.setRowContaining("x");
		when(Boolean.valueOf(selenide.dataGridButton(any()))).thenReturn(Boolean.FALSE);
		DataGridNew nu = new DataGridNew();
		nu.setBinding("lines");

		MetaDataException needsRow = assertThrows(MetaDataException.class, () -> executor.executeDataGridZoom(noRow));
		MetaDataException notOnView = assertThrows(MetaDataException.class, () -> executor.executeDataGridSelect(missing));
		MetaDataException noGrid = assertThrows(MetaDataException.class, () -> executor.executeDataGridRemove(noRows));
		view("lines.new");
		DomainException refused = assertThrows(DomainException.class, () -> executor.executeDataGridNew(nu));

		assertAll(() -> assertEquals("<DataGridZoom /> with binding [lines] needs a row", needsRow.getMessage()),
					() -> assertEquals("<DataGridSelect /> with binding [missing] is not on the view", notOnView.getMessage()),
					() -> assertEquals("<DataGridRemove /> grid [other.select] is not on the view", noGrid.getMessage()),
					() -> assertEquals("<DataGridNew /> on data grid [lines] failed: the grid's button is disabled", refused.getMessage()),
					() -> verify(selenide, never()).verifySuccess());
	}

	/** A data grid move drags the row, by number or by its text, to the position, ending any inline edit first. */
	@Test
	void dataGridMoveDragsTheRow() {
		view("lines.select");
		top().setInlineGridBinding("lines");
		String rows = gridLocator("lines.select").getLocator();
		when(Integer.valueOf(selenide.rowContaining(rows, "Second"))).thenReturn(Integer.valueOf(1));
		DataGridMove byRow = new DataGridMove();
		byRow.setBinding("lines");
		byRow.setRow(Integer.valueOf(2));
		byRow.setTo(Integer.valueOf(0));
		DataGridMove byText = new DataGridMove();
		byText.setBinding("lines");
		byText.setRowContaining("Second");
		byText.setTo(Integer.valueOf(2));
		DataGridMove missing = new DataGridMove();
		missing.setBinding("missing");
		missing.setRow(Integer.valueOf(0));
		missing.setTo(Integer.valueOf(1));

		executor.executeDataGridMove(byRow);
		executor.executeDataGridMove(byText);
		MetaDataException notOnView = assertThrows(MetaDataException.class, () -> executor.executeDataGridMove(missing));

		assertAll(() -> verify(selenide).endInlineEditing(),
					() -> verify(selenide).dataGridMove(rows, 2, 0),
					() -> verify(selenide).dataGridMove(rows, 1, 2),
					() -> assertEquals("<dataGridMove /> with binding [missing] is not on the view", notOnView.getMessage()));
	}

	/** A list membership move drags the member, by number or by its text, to the position. */
	@Test
	void listMembershipMoveDragsTheMember() {
		show(new Page("m", "D").with("members", loc("members")));
		ListMembershipMove byRow = new ListMembershipMove();
		byRow.setBinding("members");
		byRow.setRow(Integer.valueOf(2));
		byRow.setTo(Integer.valueOf(0));
		ListMembershipMove byText = new ListMembershipMove();
		byText.setBinding("members");
		byText.setRowContaining("Smith {run}");
		byText.setTo(Integer.valueOf(1));
		ListMembershipMove missing = new ListMembershipMove();
		missing.setBinding("missing");
		missing.setRow(Integer.valueOf(0));
		missing.setTo(Integer.valueOf(1));

		executor.executeListMembershipMove(byRow);
		executor.executeListMembershipMove(byText);
		MetaDataException notOnView = assertThrows(MetaDataException.class, () -> executor.executeListMembershipMove(missing));

		assertAll(() -> verify(selenide).listMembershipMove("members", 2, null, 0),
					() -> verify(selenide).listMembershipMove("members", -1, "Smith " + executor.getRunToken(), 1),
					() -> assertEquals("<listMembershipMove /> with binding [missing] is not on the view", notOnView.getMessage()));
	}

	// ------------------------------------------------------------------ list grids

	/** A list grid select by the row's text finds the row in the browser, then selects it. */
	@Test
	void listGridSelectByTheRowsText() {
		view("m.q.select");
		String rows = gridLocator("m.q.select").getLocator();
		when(Integer.valueOf(selenide.rowContaining(rows, "Smith"))).thenReturn(Integer.valueOf(5));
		ListGridSelect select = new ListGridSelect();
		select.setModuleName("m");
		select.setQueryName("q");
		select.setRowContaining("Smith");

		executor.executeListGridSelect(select);

		verify(selenide).listGridSelect(new SmartClientListGridSelectCommand(rows, 5));
	}

	/** A list grid select fails as a script error for a list not on the view or no row, and fails if refused. */
	@Test
	void listGridSelectFailures() {
		view("m.q.select");
		ListGridSelect missing = new ListGridSelect();
		missing.setModuleName("m");
		missing.setQueryName("other");
		missing.setRow(Integer.valueOf(0));
		ListGridSelect noRow = new ListGridSelect();
		noRow.setModuleName("m");
		noRow.setQueryName("q");
		ListGridSelect refused = new ListGridSelect();
		refused.setModuleName("m");
		refused.setQueryName("q");
		refused.setRow(Integer.valueOf(0));
		when(Boolean.valueOf(selenide.listGridSelect(any()))).thenReturn(Boolean.FALSE);

		MetaDataException notDefined = assertThrows(MetaDataException.class, () -> executor.executeListGridSelect(missing));
		MetaDataException needsRow = assertThrows(MetaDataException.class, () -> executor.executeListGridSelect(noRow));
		DomainException failed = assertThrows(DomainException.class, () -> executor.executeListGridSelect(refused));

		assertAll(() -> assertEquals("<ListGridSelect /> with identifier [m.other] is not defined", notDefined.getMessage()),
					() -> assertEquals("<ListGridSelect /> on list grid [m.q] needs a row", needsRow.getMessage()),
					() -> assertEquals("<ListGridSelect /> on list grid [m.q] failed: the grid's button is disabled", failed.getMessage()));
	}

	// ------------------------------------------------------------------ testValue

	/**
	 * Makes a test value step.
	 *
	 * @param binding	the binding
	 * @param value	the expected value
	 * @return the step
	 */
	private static @Nonnull TestValue testValue(@Nonnull String binding, @Nullable String value) {
		TestValue result = new TestValue();
		result.setBinding(binding);
		if (value != null) {
			result.setValue(value);
		}
		return result;
	}

	/** The displayed value, or one of its alternatives, is compared trimmed; a mismatch fails, listing them. */
	@Test
	void testValueComparesTheDisplayedValueAndItsAlternatives() {
		show(new Page("m", "D").with("text", loc("text", InputType.TEXT)).with("rich", loc("rich", InputType.RICH_TEXT)));
		when(selenide.values("text")).thenReturn(List.of(" shown "));
		when(selenide.values("rich")).thenReturn(List.of("bold", "<b>bold</b>"));

		executor.executeTestValue(testValue("text", "shown"));
		executor.executeTestValue(testValue("rich", "<b>bold</b>"));
		AssertionError e = assertThrows(AssertionError.class, () -> executor.executeTestValue(testValue("rich", "plain")));
		String eMessage = e.getMessage();

		assertTrue(eMessage.contains("<testValue /> of [rich] expected 'plain' but the widget displays 'bold' (value [<b>bold</b>])"),
					eMessage);
	}

	/** A blank expected value matches an empty widget, and a mismatch without alternatives names only the display. */
	@Test
	void testValueOfABlankValue() {
		show(new Page("m", "D").with("text", loc("text", InputType.TEXT)));
		when(selenide.values("text")).thenReturn(List.of("")).thenReturn(List.of("x"));

		executor.executeTestValue(testValue("text", null));
		AssertionError e = assertThrows(AssertionError.class, () -> executor.executeTestValue(testValue("text", null)));
		String eMessage = e.getMessage();

		assertTrue(eMessage.contains("expected '' but the widget displays 'x'"), eMessage);
	}

	/** A text area's new lines are compared; a single line field was given spaces for them. */
	@Test
	void testValueComparesNewLinesOnlyForMultiLineWidgets() {
		show(new Page("m", "D").with("memo", loc("memo", InputType.TEXT)).with("name", loc("name", InputType.TEXT)));
		when(Boolean.valueOf(selenide.multiLine("memo"))).thenReturn(Boolean.TRUE);
		when(selenide.values("memo")).thenReturn(List.of("one\r\ntwo"));
		when(selenide.values("name")).thenReturn(List.of("one two"));

		executor.executeTestValue(testValue("memo", "one\r\ntwo"));
		executor.executeTestValue(testValue("name", "one\ntwo"));

		assertAll(() -> verify(selenide).multiLine("memo"),
					() -> verify(selenide).multiLine("name"));
	}

	/** An unordered membership's members are compared in any order, and a mismatch lists them. */
	@Test
	void testValueOfAnUnorderedMembership() {
		// no document, so no collection to be ordered
		show(new Page("m", null).with("members", loc("members", InputType.MEMBERSHIP)));
		when(selenide.values("members")).thenReturn(List.of("B|A"));

		executor.executeTestValue(testValue("members", "A | B"));
		AssertionError e = assertThrows(AssertionError.class, () -> executor.executeTestValue(testValue("members", "A|C")));
		String eMessage = e.getMessage();

		assertTrue(eMessage.contains("<testValue /> of [members] expected the members [A, C] but they are [B, A]"), eMessage);
	}

	/** Under None nothing is read; a binding not on the view fails as a script error. */
	@Test
	void testValueUnderNoneOrNotOnTheView() {
		show(new Page("m", "D"));
		MetaDataException e = assertThrows(MetaDataException.class, () -> executor.executeTestValue(testValue("missing", "x")));
		noneStrategy();

		executor.executeTestValue(testValue("missing", "x"));

		assertAll(() -> assertEquals("<testValue /> with binding [missing] is not on the view", e.getMessage()),
					() -> verify(selenide, never()).values(anyString()));
	}

	// ------------------------------------------------------------------ upload

	/**
	 * Makes an upload step.
	 *
	 * @param binding	the content binding, or {@code null}
	 * @param action	the action, or {@code null}
	 * @return the step
	 */
	private static @Nonnull Upload upload(@Nullable String binding, @Nullable String action) {
		Upload result = new Upload();
		result.setBinding(binding);
		result.setActionName(action);
		result.setFile(FILE);
		return result;
	}

	/** An upload to a content widget presses its Upload button, then checks that the widget holds the content. */
	@Test
	void uploadToAContentWidget() {
		show(new Page("m", "D").with("image", loc("image")).with("file", loc("file")).with("blank", loc("blank")));
		WebElement button = mock(WebElement.class);
		when(selenide.uploadButton(anyString())).thenReturn(button);
		when(selenide.values("image")).thenReturn(List.of("image.png"));
		when(selenide.values("file")).thenReturn(List.of("", "content-id"));
		when(selenide.values("blank")).thenReturn(List.of("", "null"));

		executor.executeUpload(upload("image", null));
		executor.executeUpload(upload("file", null));
		AssertionError e = assertThrows(AssertionError.class, () -> executor.executeUpload(upload("blank", null)));
		String eMessage = e.getMessage();

		ArgumentCaptor<File> file = ArgumentCaptor.forClass(File.class);
		verify(selenide, times(3)).upload(eq(button), file.capture());
		assertAll(() -> assertTrue(file.getValue().getPath().endsWith("smartclient-sail.js"), file.getValue().getPath()),
					() -> assertTrue(eMessage.contains("<upload /> to [blank] finished but the widget holds no content"), eMessage),
					() -> verify(selenide, times(2)).verifySuccess());
	}

	/** An upload action is clicked unless it is disabled. */
	@Test
	void uploadWithAnAction() {
		show(new Page("m", "D").with("Import", loc("import")));
		SelenideElement element = mock(SelenideElement.class);
		WebElement trigger = mock(WebElement.class);
		when(element.toWebElement()).thenReturn(trigger);
		when(selenide.require("import")).thenReturn(new SmartClientSelenide.Found(element, true, false, "import"),
													new SmartClientSelenide.Found(element, true, true, "import"));

		executor.executeUpload(upload(null, "Import"));
		DomainException e = assertThrows(DomainException.class, () -> executor.executeUpload(upload(null, "Import")));

		assertAll(() -> verify(selenide).upload(eq(trigger), any()),
					() -> verify(selenide).verifySuccess(),
					() -> verify(selenide, never()).values(anyString()),
					() -> assertEquals("<upload /> action [Import] is disabled", e.getMessage()));
	}

	/** An upload that may be refused keeps the refusal for a following testFailure and checks nothing. */
	@Test
	void uploadThatMayBeRefused() {
		show(new Page("m", "D").with("file", loc("file")));
		WebElement button = mock(WebElement.class);
		when(selenide.uploadButton("file")).thenReturn(button);
		when(selenide.uploadOrRefusal(eq(button), any())).thenReturn("The file exists");
		Upload upload = upload("file", null);
		upload.setTestSuccess(Boolean.FALSE);

		executor.executeUpload(upload);

		assertAll(() -> verify(selenide).trace("    The upload was refused: The file exists"),
					() -> verify(selenide, never()).upload(any(), any()),
					() -> verify(selenide, never()).verifySuccess());
	}

	/** An upload to a binding or action not on the view, or of a file not on the classpath, fails as a script error. */
	@Test
	void uploadFailures() {
		show(new Page("m", "D").with("file", loc("file")));
		Upload noFile = upload("file", null);
		noFile.setFile("no/such/file.txt");

		MetaDataException binding = assertThrows(MetaDataException.class, () -> executor.executeUpload(upload("missing", null)));
		MetaDataException action = assertThrows(MetaDataException.class, () -> executor.executeUpload(upload(null, "Missing")));
		MetaDataException file = assertThrows(MetaDataException.class, () -> executor.executeUpload(noFile));
		String fileMessage = file.getMessage();

		assertAll(() -> assertEquals("<upload /> with binding [missing] is not on the view", binding.getMessage()),
					() -> assertEquals("<upload /> with action [Missing] is not on the view", action.getMessage()),
					() -> assertTrue(fileMessage.contains("no/such/file.txt is not on the test classpath"), fileMessage));
	}

	// ------------------------------------------------------------------ testMessage

	/** A message of any type, or of the type asked for, passes if one contains the text; otherwise it fails, listing them. */
	@Test
	void testMessageLooksForTheText() {
		when(selenide.messages(null)).thenReturn(List.of("Saved the record"));
		when(selenide.messages("error")).thenReturn(List.of("Name is required"));
		TestMessage any = new TestMessage();
		any.setContains("Saved");
		TestMessage error = new TestMessage();
		error.setContains("Name");
		error.setType(MessageType.error);
		TestMessage missing = new TestMessage();
		missing.setContains("Deleted {run}");
		missing.setType(MessageType.error);
		TestMessage none = new TestMessage();
		none.setContains("Deleted");

		executor.executeTestMessage(any);
		executor.executeTestMessage(error);
		AssertionError typed = assertThrows(AssertionError.class, () -> executor.executeTestMessage(missing));
		String typedMessage = typed.getMessage();
		AssertionError untyped = assertThrows(AssertionError.class, () -> executor.executeTestMessage(none));
		String untypedMessage = untyped.getMessage();

		assertAll(() -> assertTrue(typedMessage.contains("expected an error message containing 'Deleted " + executor.getRunToken() + "' but found: " + PROBLEM),
										typedMessage),
					() -> assertTrue(untypedMessage.contains("expected a message containing 'Deleted' but found: " + PROBLEM),
										untypedMessage));
	}

	/** Under None no message is read. */
	@Test
	void testMessageUnderNone() {
		noneStrategy();
		TestMessage test = new TestMessage();
		test.setContains("x");

		executor.executeTestMessage(test);

		verify(selenide, never()).messages(any());
	}

	// ------------------------------------------------------------------ testGridRows

	/** The rows are counted with the script's timeout and checked against the bounds. */
	@Test
	void testGridRowsCountsAndChecksTheBounds() {
		view("lines.select");
		String rows = gridLocator("lines.select").getLocator();
		ArgumentCaptor<IntPredicate> holds = ArgumentCaptor.forClass(IntPredicate.class);
		when(Integer.valueOf(selenide.awaitRows(eq(rows), any(), any(), anyLong()))).thenReturn(Integer.valueOf(2), Integer.valueOf(5));
		TestGridRows test = new TestGridRows();
		test.setBinding("lines");
		test.setMinRows(Integer.valueOf(1));
		test.setMaxRows(Integer.valueOf(3));
		test.setRowContaining("Smith {run}");
		test.setTimeoutMillis(Integer.valueOf(2000));

		executor.executeTestGridRows(test);
		AssertionError e = assertThrows(AssertionError.class, () -> executor.executeTestGridRows(test));
		String eMessage = e.getMessage();

		String contains = "Smith " + executor.getRunToken();
		verify(selenide, times(2)).awaitRows(eq(rows), eq(contains), holds.capture(), eq(2000L));
		IntPredicate predicate = holds.getValue();
		assertAll(() -> assertTrue(predicate.test(3)),
					() -> assertFalse(predicate.test(0)),
					() -> assertFalse(predicate.test(4)),
					() -> assertTrue(eMessage.contains("expected grid [lines] to have 1 to 3 rows containing '" + contains + "' but it has 5"),
										eMessage));
	}

	/** Under None a count without a timeout is skipped, while one with a timeout still waits, but checks nothing. */
	@Test
	void testGridRowsUnderNoneOnlyWaits() {
		noneStrategy();
		view("lines.select");
		when(Integer.valueOf(selenide.awaitRows(anyString(), any(), any(), anyLong()))).thenReturn(Integer.valueOf(0));
		TestGridRows skipped = new TestGridRows();
		skipped.setBinding("lines");
		skipped.setMinRows(Integer.valueOf(1));
		TestGridRows waits = new TestGridRows();
		waits.setBinding("lines");
		waits.setMinRows(Integer.valueOf(1));
		waits.setTimeoutMillis(Integer.valueOf(100));

		executor.executeTestGridRows(skipped);
		executor.executeTestGridRows(waits);

		verify(selenide, times(1)).awaitRows(anyString(), isNull(), any(), eq(100L));
	}

	/** A grid not on the view fails as a script error; with no timeout the rows are counted once. */
	@Test
	void testGridRowsWithoutATimeout() {
		view("lines.select");
		when(Integer.valueOf(selenide.awaitRows(anyString(), any(), any(), anyLong()))).thenReturn(Integer.valueOf(1));
		TestGridRows test = new TestGridRows();
		test.setBinding("lines");
		TestGridRows missing = new TestGridRows();
		missing.setBinding("missing");

		executor.executeTestGridRows(test);
		MetaDataException e = assertThrows(MetaDataException.class, () -> executor.executeTestGridRows(missing));

		assertAll(() -> verify(selenide).awaitRows(anyString(), isNull(), any(), eq(0L)),
					() -> assertEquals("<testGridRows /> grid [missing] is not on the view", e.getMessage()));
	}

	// ------------------------------------------------------------------ testWidget

	/** A widget is shown if any of its renderings is, and enabled if a shown one is. */
	@Test
	void testWidgetReadsEveryRendering() {
		show(new Page("m", "D").with("text", loc("hidden", InputType.TEXT), loc("shown", InputType.TEXT))
								.with("Save", loc("save"))
								.with("Outer::Inner Tab", loc("inner"))
								.with("Other Tab", loc("other")));
		when(selenide.widgetState("hidden")).thenReturn(new boolean[] {true, false, true});
		when(selenide.widgetState("shown")).thenReturn(new boolean[] {true, true, false});
		when(selenide.widgetState("save")).thenReturn(new boolean[] {true, true, true});
		when(selenide.widgetState("inner")).thenReturn(new boolean[] {true, true, true});
		when(selenide.widgetState("other")).thenReturn(new boolean[] {false, false, false});
		TestWidget text = new TestWidget();
		text.setBinding("text");
		text.setEnabled(Boolean.FALSE);
		TestWidget save = new TestWidget();
		save.setActionName("Save");
		save.setEnabled(Boolean.TRUE);
		TestWidget inner = new TestWidget();
		inner.setTabPath("Outer::Inner");
		TestWidget other = new TestWidget();
		other.setTabPath("Somewhere::Other");
		other.setVisible(Boolean.FALSE);
		TestWidget enabledText = new TestWidget();
		enabledText.setBinding("text");
		enabledText.setEnabled(Boolean.TRUE);

		executor.executeTestWidget(text);
		executor.executeTestWidget(save);
		executor.executeTestWidget(inner);
		executor.executeTestWidget(other);
		AssertionError e = assertThrows(AssertionError.class, () -> executor.executeTestWidget(enabledText));
		String eMessage = e.getMessage();

		assertAll(() -> assertTrue(eMessage.contains("expected [text] to be shown and enabled but it is disabled"), eMessage),
					() -> verify(selenide).widgetState("inner"),
					() -> verify(selenide).widgetState("other"));
	}

	/** Under None nothing is read; a widget not on the view fails as a script error. */
	@Test
	void testWidgetUnderNoneOrNotOnTheView() {
		show(new Page("m", "D"));
		TestWidget test = new TestWidget();
		test.setBinding("missing");
		MetaDataException e = assertThrows(MetaDataException.class, () -> executor.executeTestWidget(test));
		noneStrategy();

		executor.executeTestWidget(test);

		assertAll(() -> assertEquals("<testWidget /> [missing] is not in the view", e.getMessage()),
					() -> verify(selenide, never()).widgetState(anyString()));
	}

	// ------------------------------------------------------------------ renderer hooks

	/**
	 * Makes a list grid filter on the list {@code m.q}.
	 *
	 * @return the step
	 */
	private static @Nonnull ListGridFilter listFilter() {
		ListGridFilter result = new ListGridFilter();
		result.setModuleName("m");
		result.setQueryName("q");
		return result;
	}

	/** Filtering, clearing, sorting and pressing a tool act on the list grid's rows, then check for errors. */
	@Test
	void listGridHooksActOnTheRowsAndCheck() {
		view("m.q.select");
		String rows = gridLocator("m.q.select").getLocator();
		ListGridClearFilter clear = new ListGridClearFilter();
		clear.setModuleName("m");
		clear.setQueryName("q");
		ListGridSort sort = new ListGridSort();
		sort.setModuleName("m");
		sort.setQueryName("q");
		ListGridTool tool = new ListGridTool();
		tool.setModuleName("m");
		tool.setQueryName("q");

		executor.filterListGrid(listFilter(), "contact.name", "Smith", FilterOperator.startsWith);
		executor.clearListGridFilters(clear);
		executor.sortListGrid(sort, "contact.name", true);
		executor.pressListGridTool(tool, Tool.refresh);

		assertAll(() -> verify(selenide).filterListGrid(rows, "contact_name", "Smith", "startsWith"),
					() -> verify(selenide).clearListGridFilters(rows),
					() -> verify(selenide).sortListGrid(rows, "contact_name", true),
					() -> verify(selenide).pressListGridTool(rows, "refresh"),
					() -> verify(selenide, times(4)).verifySuccess());
	}

	/** A list grid hook on a list not on the view fails as a script error, naming the step. */
	@Test
	void listGridHookOnAListNotOnTheView() {
		view("m.other.select");

		MetaDataException e = assertThrows(MetaDataException.class,
											() -> executor.filterListGrid(listFilter(), "name", "x", FilterOperator.equals));

		assertEquals("<listGridFilter /> list grid [m.q] is not on the view", e.getMessage());
	}

	/** A pressed tool checks for errors, so a refused one fails at that step. */
	@Test
	void listGridToolFailsWhenAnErrorShows() {
		view("m.q.select");
		when(Boolean.valueOf(selenide.verifySuccess())).thenReturn(Boolean.FALSE);
		ListGridTool tool = new ListGridTool();
		tool.setModuleName("m");
		tool.setQueryName("q");

		AssertionError e = assertThrows(AssertionError.class, () -> executor.pressListGridTool(tool, Tool.clearSelection));
		String eMessage = e.getMessage();

		assertTrue(eMessage.contains("expected no error messages after <listGridTool tool=\"clearSelection\" /> but found: " + PROBLEM),
					eMessage);
	}

	/** A captured value is read from the first rendering that is shown. */
	@Test
	void readWidgetValueReadsTheShownRendering() {
		show(new Page("m", "D").with("text", loc("hidden"), loc("shown")).with("gone", loc("gone")));
		when(selenide.widgetState("hidden")).thenReturn(new boolean[] {true, false, true});
		when(selenide.widgetState("shown")).thenReturn(new boolean[] {true, true, true});
		when(selenide.widgetState("gone")).thenReturn(new boolean[] {false, false, false});
		when(selenide.value("shown")).thenReturn("INV-42");
		CaptureValue text = new CaptureValue();
		text.setBinding("text");
		CaptureValue gone = new CaptureValue();
		gone.setBinding("gone");
		CaptureValue missing = new CaptureValue();
		missing.setBinding("missing");

		String value = executor.readWidgetValue(text);
		IllegalStateException notShown = assertThrows(IllegalStateException.class, () -> executor.readWidgetValue(gone));
		MetaDataException notOnView = assertThrows(MetaDataException.class, () -> executor.readWidgetValue(missing));

		assertAll(() -> assertEquals("INV-42", value),
					() -> verify(selenide, never()).value("hidden"),
					() -> assertEquals("<captureValue /> binding [gone] has no widget showing", notShown.getMessage()),
					() -> assertEquals("<captureValue /> with binding [missing] is not on the view", notOnView.getMessage()));
	}

	/** A cell is read from the row, by number or by its text, in the column's grid field. */
	@Test
	void readGridCellReadsTheRowsField() {
		view("lines.select");
		String rows = gridLocator("lines.select").getLocator();
		when(Integer.valueOf(selenide.rowContaining(rows, "Smith"))).thenReturn(Integer.valueOf(3));
		when(selenide.cellText(rows, 1, "contact_name")).thenReturn("one");
		when(selenide.cellText(rows, 3, "number")).thenReturn("three");
		CaptureCell byRow = new CaptureCell();
		byRow.setBinding("lines");
		byRow.setRow(Integer.valueOf(1));
		byRow.setColumn("contact.name");
		CaptureCell byText = new CaptureCell();
		byText.setBinding("lines");
		byText.setRowContaining("Smith");
		byText.setColumn("number");
		CaptureCell missing = new CaptureCell();
		missing.setBinding("missing");
		missing.setRow(Integer.valueOf(0));
		missing.setColumn("number");

		String one = executor.readGridCell(byRow);
		String three = executor.readGridCell(byText);
		MetaDataException e = assertThrows(MetaDataException.class, () -> executor.readGridCell(missing));

		assertAll(() -> assertEquals("one", one),
					() -> assertEquals("three", three),
					() -> assertEquals("<captureCell /> grid [missing] is not on the view", e.getMessage()));
	}

	/** The view's title is read from its header. */
	@Test
	void readViewTitleReadsTheHeader() {
		when(selenide.viewTitle()).thenReturn("Contact");

		assertEquals("Contact", executor.readViewTitle(new CaptureTitle()));
	}

	/** A data grid link is clicked in the row, by number or by its text, with the step's confirmation. */
	@Test
	void clickDataGridLinkClicksInTheRow() {
		view("lines.select");
		String rows = gridLocator("lines.select").getLocator();
		when(Integer.valueOf(selenide.rowContaining(rows, "Smith"))).thenReturn(Integer.valueOf(2));
		when(Boolean.valueOf(selenide.clickRowLink(rows, 2, "Run", true, Boolean.FALSE))).thenReturn(Boolean.TRUE);
		DataGridLink byText = new DataGridLink();
		byText.setBinding("lines");
		byText.setRowContaining("Smith");
		byText.setConfirm(Boolean.FALSE);
		DataGridLink byRow = new DataGridLink();
		byRow.setBinding("lines");
		byRow.setRow(Integer.valueOf(0));
		DataGridLink missing = new DataGridLink();
		missing.setBinding("missing");
		missing.setRow(Integer.valueOf(0));

		boolean declined = executor.clickDataGridLink(byText, "Run", true);
		boolean ran = executor.clickDataGridLink(byRow, "Open", false);
		MetaDataException e = assertThrows(MetaDataException.class, () -> executor.clickDataGridLink(missing, "Run", true));

		assertAll(() -> assertTrue(declined),
					() -> assertFalse(ran),
					() -> verify(selenide).clickRowLink(rows, 0, "Open", false, null),
					() -> assertEquals("<dataGridLink /> with binding [missing] is not on the view", e.getMessage()));
	}

	/** A link is followed by its text, exactly or not; when there is none, the failure lists the page's links. */
	@Test
	void clickLinkContainingFollowsTheLinkOrListsThePagesLinks() {
		when(Boolean.valueOf(selenide.followLinkContaining("Home", false))).thenReturn(Boolean.TRUE);
		when(selenide.linkTexts()).thenReturn(List.of("Home", "About"));
		NavigateLink link = new NavigateLink();
		NavigateLink exact = new NavigateLink();
		exact.setExact(Boolean.TRUE);

		executor.clickLinkContaining(link, "Home");
		IllegalStateException contains = assertThrows(IllegalStateException.class, () -> executor.clickLinkContaining(link, "Nowhere"));
		IllegalStateException exactly = assertThrows(IllegalStateException.class, () -> executor.clickLinkContaining(exact, "Hom"));

		assertAll(() -> verify(selenide).followLinkContaining("Home", false),
					() -> assertEquals("<navigateLink text=\"Nowhere\" /> found no displayed link containing it: the page's links are [Home, About]",
										contains.getMessage()),
					() -> assertEquals("<navigateLink text=\"Hom\" exact=\"true\" /> found no displayed link with exactly that text for it: the page's links are [Home, About]",
										exactly.getMessage()));
	}

	/** A link into a new window gives the opener's handle; when there is none, the failure lists the page's links. */
	@Test
	void clickLinkIntoNewWindowGivesTheOpenerOrListsThePagesLinks() {
		Page page = show(new Page("m", "D"));
		page.setInlineGridBinding("lines");
		when(selenide.followLinkContainingIntoNewWindow("PDF", true)).thenReturn("opener");
		when(selenide.linkTexts()).thenReturn(List.of("PDF"));
		NavigateLink exact = new NavigateLink();
		exact.setExact(Boolean.TRUE);
		NavigateLink link = new NavigateLink();

		String opener = executor.clickLinkIntoNewWindow(exact, "PDF");
		IllegalStateException e = assertThrows(IllegalStateException.class, () -> executor.clickLinkIntoNewWindow(link, "Nowhere"));
		IllegalStateException exactly = assertThrows(IllegalStateException.class, () -> executor.clickLinkIntoNewWindow(exact, "PD"));

		assertAll(() -> assertEquals("opener", opener),
					() -> verify(selenide).endInlineEditing(),
					() -> assertEquals("<navigateLink text=\"Nowhere\" window=\"new\" /> found no displayed link containing it: the page's links are [PDF]",
										e.getMessage()),
					() -> assertEquals("<navigateLink text=\"PD\" exact=\"true\" window=\"new\" /> found no displayed link with exactly that text for it: the page's links are [PDF]",
										exactly.getMessage()));
	}

	/** The focus loss hint says what losing the focus does in SmartClient. */
	@Test
	void focusLossHintDescribesSmartClient() {
		assertTrue(executor.focusLossHint().startsWith("SmartClient closes an open pick list when its field loses the focus"));
	}

	// ------------------------------------------------------------------ edge cases

	/** A match with no value (a blank in SAIL XML) enters the blank as a plain data entry, not an option. */
	@Test
	void aMatchWithoutAValueIsAPlainDataEntry() {
		show(new Page("m", "D").with("text", loc("text", InputType.TEXT)));
		when(Boolean.valueOf(selenide.text(any()))).thenReturn(Boolean.TRUE);
		DataEnter blank = dataEnter("text", null);
		blank.setMatch(Match.code);

		executor.executeDataEnter(blank);

		assertAll(() -> verify(selenide).text(new SmartClientTextCommand("text", null, false)),
					() -> verify(selenide, never()).optionIndex(anyString(), anyString(), anyBoolean()));
	}

	/** A widget that is neither a text nor a rich text editor gets a value's new lines as spaces, without asking the browser. */
	@Test
	void otherWidgetsAreSingleLine() {
		show(new Page("m", "D").with("contact", loc("contact", InputType.LOOKUP_DESCRIPTION)));
		when(Boolean.valueOf(selenide.lookupDescriptionBySearch(any()))).thenReturn(Boolean.TRUE);
		when(selenide.values("contact")).thenReturn(List.of("Sm ith"));

		executor.executeDataEnter(dataEnter("contact", "Sm\nith"));
		executor.executeTestValue(testValue("contact", "Sm\nith"));

		assertAll(() -> verify(selenide).lookupDescriptionBySearch(new SmartClientLookupDescriptionBySearchCommand("contact", "Sm ith")),
					() -> verify(selenide, never()).multiLine(anyString()));
	}

	/** Auto complete with a pick but no search opens the drop-down and takes its first row, as without a pick. */
	@Test
	void autoCompleteWithAPickButNoSearch() {
		show(new Page("m", "D").with("contact", loc("contact")));
		when(Boolean.valueOf(selenide.lookupDescriptionBySearch(any()))).thenReturn(Boolean.TRUE);
		LookupDescriptionAutoComplete complete = new LookupDescriptionAutoComplete();
		complete.setBinding("contact");
		complete.setPick("Smith");

		executor.executeLookupDescriptionAutoComplete(complete);

		assertAll(() -> verify(selenide).lookupDescriptionBySearch(new SmartClientLookupDescriptionBySearchCommand("contact", null)),
					() -> verify(selenide, never()).lookupDescriptionContaining(anyString(), any(), anyString()));
	}

	/** Of a binding's renderings, the first that takes the step ends it: the rest are not tried. */
	@Test
	void theFirstRenderingThatTakesAStepEndsIt() {
		show(new Page("m", "D").with("contact", loc("contact"), loc("again"))
								.with("combo", loc("label"), loc("combo", InputType.COMBO), loc("radio", InputType.RADIO))
								.with("lines.select", loc("rows"), loc("rowsAgain"))
								.with("lines.edit", loc("edit"), loc("editAgain"))
								.with("text", loc("text", InputType.TEXT), loc("textAgain", InputType.TEXT)));
		when(Boolean.valueOf(selenide.lookupDescriptionBySearch(any()))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.lookupDescriptionContaining(anyString(), any(), anyString()))).thenReturn(Boolean.TRUE);
		when(Integer.valueOf(selenide.optionIndex("combo", "Two", false))).thenReturn(Integer.valueOf(1));
		when(Boolean.valueOf(selenide.selectOne(any()))).thenReturn(Boolean.TRUE);
		when(Integer.valueOf(selenide.editRow("edit"))).thenReturn(Integer.valueOf(2));
		when(selenide.widgetState(anyString())).thenReturn(new boolean[] {true, true, true});
		LookupDescriptionAutoComplete search = new LookupDescriptionAutoComplete();
		search.setBinding("contact");
		search.setSearch("Sm");
		LookupDescriptionPick containing = new LookupDescriptionPick();
		containing.setBinding("contact");
		containing.setRowContaining("Smith");
		DataEnter option = dataEnter("combo", "Two");
		option.setMatch(Match.label);
		DataGridEdit edit = new DataGridEdit();
		edit.setBinding("lines");
		edit.setRow(Integer.valueOf(2));
		TestWidget widget = new TestWidget();
		widget.setBinding("text");
		widget.setEnabled(Boolean.TRUE);

		executor.executeLookupDescriptionAutoComplete(search);
		executor.executeLookupDescriptionPick(containing);
		executor.executeDataEnter(option);
		executor.executeDataGridEdit(edit);
		executor.executeTestWidget(widget);

		assertAll(() -> verify(selenide, never()).lookupDescriptionBySearch(new SmartClientLookupDescriptionBySearchCommand("again", "Sm")),
					() -> verify(selenide, never()).lookupDescriptionContaining(eq("again"), any(), anyString()),
					() -> verify(selenide).selectOne(new SmartClientSelectOneCommand("combo", 1)),
					() -> verify(selenide, never()).optionIndex(eq("radio"), anyString(), anyBoolean()),
					() -> verify(selenide, never()).editRow("editAgain"),
					() -> verify(selenide, never()).dataGridButton(any()),
					() -> verify(selenide).widgetState("textAgain"));
	}

	/** Removing a row of an inline grid neither edits the row inline nor opens a view. */
	@Test
	void removingARowOfAnInlineGrid() {
		view("lines.select", "lines.remove", "lines.inline");
		DataGridRemove remove = new DataGridRemove();
		remove.setBinding("lines");
		remove.setRow(Integer.valueOf(0));

		executor.executeDataGridRemove(remove);

		assertAll(() -> assertNull(top().getInlineGridBinding()),
					() -> verify(selenide).dataGridButton(new SmartClientDataGridButtonCommand(gridLocator("lines.remove").getLocator(), null)));
	}

	/** Under Verify a value that does not match is recorded as a failure and the step carries on. */
	@Test
	void testValueUnderVerifyRecordsTheMismatch() {
		executor.useSettings(SailSettings.resolve(SailSettings.Environment.none(),
													List.of(SailSettings.code().testStrategy(TestStrategy.Verify).layer())));
		show(new Page("m", "D").with("text", loc("text", InputType.TEXT)));
		when(selenide.values("text")).thenReturn(List.of("shown"));

		executor.executeTestValue(testValue("text", "expected"));

		verify(selenide).trace(startsWith("FAILED: "));
	}

	/** An upload to a content widget that holds nothing, or only a blank value, fails. */
	@Test
	void uploadToAContentWidgetThatHoldsNothing() {
		show(new Page("m", "D").with("empty", loc("empty")).with("blanks", loc("blanks")));
		when(selenide.uploadButton(anyString())).thenReturn(mock(WebElement.class));
		when(selenide.values("empty")).thenReturn(List.of(""));
		when(selenide.values("blanks")).thenReturn(List.of("", ""));

		AssertionError empty = assertThrows(AssertionError.class, () -> executor.executeUpload(upload("empty", null)));
		String emptyMessage = empty.getMessage();
		AssertionError blanks = assertThrows(AssertionError.class, () -> executor.executeUpload(upload("blanks", null)));
		String blanksMessage = blanks.getMessage();

		assertAll(() -> assertTrue(emptyMessage.contains("<upload /> to [empty] finished but the widget holds no content"), emptyMessage),
					() -> assertTrue(blanksMessage.contains("<upload /> to [blanks] finished but the widget holds no content"), blanksMessage));
	}
}
