package org.skyve.sail;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotSame;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyBoolean;
import static org.mockito.ArgumentMatchers.anyInt;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.argThat;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.ArgumentMatchers.isNull;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.inOrder;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import java.time.Duration;
import java.util.Arrays;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.TreeMap;
import java.util.function.Function;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.mockito.Answers;
import org.mockito.ArgumentMatchers;
import org.mockito.InOrder;
import org.openqa.selenium.TimeoutException;
import org.openqa.selenium.WebDriver;
import org.openqa.selenium.WebElement;
import org.primefaces.component.autocomplete.AutoComplete;
import org.primefaces.component.button.Button;
import org.primefaces.component.column.Column;
import org.primefaces.component.commandbutton.CommandButton;
import org.primefaces.component.datatable.DataTable;
import org.primefaces.component.inputmask.InputMask;
import org.primefaces.component.password.Password;
import org.primefaces.component.slider.Slider;
import org.skyve.domain.messages.DomainException;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.metadata.view.widget.bound.input.TextField;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataGrid;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.sail.execution.pf.PrimeFacesAutomationContext;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.impl.web.faces.FacesUtil;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.Module.DocumentRef;
import org.skyve.metadata.sail.language.Automation;
import org.skyve.metadata.sail.language.Automation.TestStrategy;
import org.skyve.metadata.sail.language.Step;
import org.skyve.metadata.sail.language.step.interaction.grids.ListGridFilter.FilterOperator;
import org.skyve.metadata.user.User;
import org.skyve.metadata.view.View.ViewType;
import org.skyve.metadata.view.model.list.ListModel;
import org.skyve.sail.PrimeFacesSelenide.VueFilterInput;
import org.skyve.sail.commands.impl.PrimeFacesCheckboxCommand;
import org.skyve.sail.commands.impl.PrimeFacesDataGridButtonCommand;
import org.skyve.sail.commands.impl.PrimeFacesDataGridSelectCommand;
import org.skyve.sail.commands.impl.PrimeFacesListGridButtonCommand;
import org.skyve.sail.commands.impl.PrimeFacesListGridSelectCommand;
import org.skyve.sail.commands.impl.PrimeFacesLookupDescriptionByRowCommand;
import org.skyve.sail.commands.impl.PrimeFacesLookupDescriptionBySearchCommand;
import org.skyve.sail.commands.impl.PrimeFacesRadioCommand;
import org.skyve.sail.commands.impl.PrimeFacesSelectOneCommand;
import org.skyve.sail.commands.impl.PrimeFacesTabCommand;
import org.skyve.sail.commands.impl.PrimeFacesTextCommand;

import jakarta.annotation.Nonnull;
import jakarta.el.ValueExpression;
import jakarta.faces.component.UIComponent;
import jakarta.faces.component.html.HtmlInputHidden;
import jakarta.faces.component.html.HtmlOutputText;
import jakarta.faces.component.html.HtmlPanelGroup;
import util.AbstractH2Test;

/**
 * Tests the PrimeFaces executor's steps against the component trees it builds for the kitchen sink's views, with a mocked
 * {@link PrimeFacesSelenide}: which gesture each step makes on which client id, what it reads and checks, how it moves
 * between views, and how it fails. The browser's side of each gesture is the SAIL ITs' to test.
 * <p>
 * The views are built in this JVM as the PF SAIL ITs build them: on H2, as a user with every role, in the tablet UX/UI.
 */
class PrimeFacesInterpretedWebDriverExecutorH2Test extends AbstractH2Test {
	/** An automation of one interaction whose method is the steps (%s), in the tablet UX/UI. */
	private static final String AUTOMATION = "<automation uxui=\"tablet\" userAgentType=\"tablet\" xmlns=\"http://www.skyve.org/xml/sail\">" +
												"<interaction name=\"steps\"><method>%s</method></interaction></automation>";

	/** The browser the executor drives: a mock that records each command and answers as a page would. */
	private PrimeFacesSelenide selenide;
	/** The executor under test. */
	private TestExecutor executor;
	/** The test's user, restored after each test. */
	private User testUser;
	/** The faces context the executor generates views in, closed after each test. */
	@SuppressWarnings("resource") // closed in tearDownExecutor()
	private FacesUtil.SailFacesContextScope faces;

	/**
	 * Exposes the context stack and the step lifecycle that the automation drives.
	 */
	private static final class TestExecutor extends PrimeFacesInterpretedWebDriverExecutor {
		/** Drives the mock browser. */
		TestExecutor(@Nonnull PrimeFacesSelenide selenide) {
			super(selenide);
		}

		/** Returns the current context: the view the steps act on. */
		PrimeFacesAutomationContext context() {
			return peek();
		}

		/** Starts the automation, as running it does before its first step. */
		void start(@Nonnull Automation automation) {
			initialiseAutomation(automation);
		}

		/** Runs a step, as the automation runs each. */
		void run(@Nonnull Step step) {
			startingStep(step);
			step.execute(this);
		}

		/** Returns the hint a failure gives when the browser window may have lost the focus. */
		String hint() {
			return focusLossHint();
		}

		/** Makes the context the current one, as a push step does. */
		void show(@Nonnull PrimeFacesAutomationContext context) {
			push(context);
		}
	}

	/**
	 * Runs the executor as a bootstrap-like user in a faces context, against a mock browser that shows success.
	 */
	@BeforeEach
	@SuppressWarnings("resource") // the scope is closed in tearDownExecutor()
	void setUpExecutor() {
		AbstractPersistence persistence = AbstractPersistence.get();
		testUser = persistence.getUser();
		persistence.setUser(SailUsers.bootstrapLikeUser(testUser));
		faces = FacesUtil.withSailFacesContextIfNeeded();
		selenide = mock(PrimeFacesSelenide.class);
		when(Boolean.valueOf(selenide.verifySuccess())).thenReturn(Boolean.TRUE);
		executor = new TestExecutor(selenide);
		// settings from no sources: never this JVM's system properties, environment or properties file
		executor.useSettings(SailSettings.resolve(SailSettings.Environment.none(), List.of()));
		executor.start(XMLMetaData.unmarshalSAILString(String.format(AUTOMATION, "<comment>start</comment>")));
	}

	/**
	 * Closes the faces context and restores the test's user.
	 */
	@AfterEach
	void tearDownExecutor() {
		if (faces != null) {
			faces.close();
		}
		AbstractPersistence.get().setUser(testUser);
	}

	/**
	 * Unmarshals steps as a script writes them.
	 */
	private static @Nonnull List<Step> steps(@Nonnull String xml) {
		Automation automation = XMLMetaData.unmarshalSAILString(String.format(AUTOMATION, xml));
		return automation.getInteractions().get(0).getSteps();
	}

	/**
	 * Runs steps as an automation does.
	 */
	private void run(@Nonnull String xml) {
		for (Step step : steps(xml)) {
			executor.run(step);
		}
	}

	/**
	 * Returns an executable that runs the steps, for an assertion that they fail.
	 */
	private Executable running(@Nonnull String xml) {
		return () -> run(xml);
	}

	/**
	 * Opens an edit view of a kitchen sink document, as {@code <navigateEdit />} would, and returns its context.
	 */
	private @Nonnull PrimeFacesAutomationContext edit(@Nonnull String document) {
		run("<pushEditContext module=\"kitchensink\" document=\"" + document + "\" />");
		return executor.context();
	}

	/**
	 * Returns the client id of a component built for an identifier.
	 */
	/**
	 * Returns the client id of a widget the view has for the identifier, failing if it has none.
	 */
	private static @Nonnull String id(@Nonnull PrimeFacesAutomationContext context, @Nonnull String identifier, int index) {
		List<UIComponent> components = context.getFacesComponents(identifier);
		assertTrue(components != null, () -> identifier + " is not on the view");
		return PrimeFacesAutomationContext.clientId(components.get(index));
	}

	/**
	 * Returns the client id of the view's first widget for the identifier.
	 */
	private static @Nonnull String id(@Nonnull PrimeFacesAutomationContext context, @Nonnull String identifier) {
		return id(context, identifier, 0);
	}

	/**
	 * Asserts that running fails with the type of exception, its message containing the text.
	 */
	private static void assertMessage(@Nonnull Class<? extends Throwable> type, @Nonnull String contains, @Nonnull Executable executable) {
		Throwable t = assertThrows(type, executable);
		assertTrue(String.valueOf(t.getMessage()).contains(contains), t::getMessage);
	}

	// data entry

	/**
	 * Each widget gets the gesture for its kind: typed text, a check box's value, a colour, a date typed over, a spinner,
	 * a combo's or radio's option by index, a rich text editor and a slider.
	 */
	@Test
	void dataEnterMakesEachWidgetsGesture() {
		PrimeFacesAutomationContext c = edit("KitchenSink");
		when(Boolean.valueOf(selenide.text(any()))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.checkbox(any()))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.colourPicker(anyString(), any()))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.typeOver(anyString(), any()))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.spinner(anyString(), any()))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.selectOne(any()))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.radio(any()))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.textEditor(anyString(), any()))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.slider(anyString(), any()))).thenReturn(Boolean.TRUE);

		run("<dataEnter binding=\"text\" value=\"Hello {run}\" />" +
				"<dataEnter binding=\"memo\" value=\"one&#13;&#10;two\" />" +
				"<dataEnter binding=\"normalInteger\" value=\"one&#10;two\" />" +
				"<dataEnter binding=\"booleanFlag\" value=\"true\" />" +
				"<dataEnter binding=\"colour\" value=\"#FF0000\" />" +
				"<dataEnter binding=\"date\" value=\"08-Dec-2026\" />" +
				"<dataEnter binding=\"spinner\" value=\"5\" />" +
				"<dataEnter binding=\"combo\" value=\"2\" />" +
				"<dataEnter binding=\"radio\" value=\"1\" />" +
				"<dataEnter binding=\"markup\" value=\"rich\" />" +
				"<dataEnter binding=\"slider\" value=\"7\" />");

		assertAll(() -> verify(selenide).text(new PrimeFacesTextCommand(id(c, "text"), "Hello " + executor.getRunToken(), false)),
					() -> verify(selenide).text(new PrimeFacesTextCommand(id(c, "memo"), "one\ntwo", false)),
					() -> verify(selenide).text(new PrimeFacesTextCommand(id(c, "normalInteger"), "one two", false)),
					() -> verify(selenide).checkbox(new PrimeFacesCheckboxCommand(id(c, "booleanFlag"), Boolean.TRUE)),
					() -> verify(selenide).colourPicker(id(c, "colour"), "#FF0000"),
					() -> verify(selenide).typeOver(id(c, "date") + "_input", "08-Dec-2026"),
					() -> verify(selenide).spinner(id(c, "spinner"), "5"),
					() -> verify(selenide).selectOne(new PrimeFacesSelectOneCommand(id(c, "combo"), 2)),
					() -> verify(selenide).radio(new PrimeFacesRadioCommand(id(c, "radio"), 1)),
					() -> verify(selenide).textEditor(id(c, "markup"), "rich"),
					() -> verify(selenide).slider(childId(c, "slider", Slider.class), "7"));
	}

	/**
	 * Returns the client id of the first descendant of a type of the component built for an identifier.
	 */
	private static @Nonnull String childId(@Nonnull PrimeFacesAutomationContext context, @Nonnull String identifier, @Nonnull Class<? extends UIComponent> type) {
		List<UIComponent> components = context.getFacesComponents(identifier);
		assertTrue(components != null, () -> identifier + " is not on the view");
		UIComponent found = descendant(components.get(0), type);
		assertTrue(found != null, () -> identifier + " has no " + type.getSimpleName());
		return PrimeFacesAutomationContext.clientId(found);
	}

	/**
	 * Returns the component, or its first descendant, of a type, or null.
	 */
	private static UIComponent descendant(@Nonnull UIComponent component, @Nonnull Class<? extends UIComponent> type) {
		if (type.isInstance(component)) {
			return component;
		}
		for (UIComponent child : component.getChildren()) {
			UIComponent result = descendant(child, type);
			if (result != null) {
				return result;
			}
		}
		return null;
	}

	/**
	 * A binding with several widgets is entered into the first that takes the value: a widget that is not shown is
	 * passed over.
	 */
	@Test
	void dataEnterTriesTheBindingsWidgetsInTurn() {
		PrimeFacesAutomationContext c = edit("KitchenSink");
		when(Boolean.valueOf(selenide.checkbox(new PrimeFacesCheckboxCommand(id(c, "booleanFlag", 1), Boolean.FALSE)))).thenReturn(Boolean.TRUE);

		run("<dataEnter binding=\"booleanFlag\" value=\"false\" />");

		InOrder order = inOrder(selenide);
		assertAll(() -> order.verify(selenide).checkbox(new PrimeFacesCheckboxCommand(id(c, "booleanFlag", 0), Boolean.FALSE)),
					() -> order.verify(selenide).checkbox(new PrimeFacesCheckboxCommand(id(c, "booleanFlag", 1), Boolean.FALSE)),
					() -> verify(selenide, never()).checkbox(new PrimeFacesCheckboxCommand(id(c, "booleanFlag", 2), Boolean.FALSE)));
	}

	/**
	 * Data entry fails with the reason: no widget took the value, the binding is not on the view, a combo was not given an
	 * index, a lookup description needs its own steps, and a content widget takes no data entry.
	 */
	@Test
	void dataEnterFailsWithTheReason() {
		edit("KitchenSink");
		assertAll(() -> assertMessage(DomainException.class, "binding [text] has no displayed, enabled widget to enter 'x'",
										running("<dataEnter binding=\"text\" value=\"x\" />")),
					() -> assertMessage(MetaDataException.class, "binding [nothing] is not supported or is not on the view",
										running("<dataEnter binding=\"nothing\" value=\"x\" />")),
					() -> assertMessage(MetaDataException.class, "needs a zero-based index for a combo or radio, not 'second'",
										running("<dataEnter binding=\"combo\" value=\"second\" />")),
					() -> assertMessage(MetaDataException.class, "needs a zero-based index for a combo or radio, not 'null'",
										running("<dataEnter binding=\"radio\" value=\"\" />")),
					() -> assertMessage(MetaDataException.class, "is a lookup description: use <lookupDescriptionAutoComplete />",
										running("<dataEnter binding=\"lookupDescription\" value=\"x\" />")),
					() -> assertMessage(MetaDataException.class, "which PrimeFaces SAIL cannot enter data into",
										running("<dataEnter binding=\"contentImage\" value=\"x\" />")));
	}

	/**
	 * A combo's or radio's option is chosen by its code or label, from the options the page shows.
	 */
	@Test
	void dataEnterChoosesAnOptionByCodeOrLabel() {
		PrimeFacesAutomationContext c = edit("KitchenSink");
		List<List<String>> options = List.of(List.of("", ""), List.of("one", "One"), List.of("two", "Two"));
		when(selenide.selectOneOptions(id(c, "combo"))).thenReturn(options);
		when(selenide.radioOptions(id(c, "radio"))).thenReturn(options);
		when(Boolean.valueOf(selenide.selectOne(any()))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.radio(any()))).thenReturn(Boolean.TRUE);

		run("<dataEnter binding=\"combo\" value=\"two\" match=\"code\" />" +
				"<dataEnter binding=\"radio\" value=\"One\" match=\"label\" />");

		assertAll(() -> verify(selenide).selectOne(new PrimeFacesSelectOneCommand(id(c, "combo"), 2)),
					() -> verify(selenide).radio(new PrimeFacesRadioCommand(id(c, "radio"), 1)));
	}

	/**
	 * Choosing an option fails when no option, or more than one, matches; when the widget is not a combo or radio; and when
	 * no combo or radio is shown or takes the choice.
	 */
	@Test
	void choosingAnOptionFailsWithTheReason() {
		PrimeFacesAutomationContext c = edit("KitchenSink");
		when(selenide.selectOneOptions(id(c, "combo"))).thenReturn(List.of(List.of("a", "Same"), List.of("b", "Same")));
		// a radio that is not on the page has no options
		when(selenide.radioOptions(id(c, "radio"))).thenReturn(null);
		assertAll(() -> assertMessage(DomainException.class, "has more than one option with the label 'Same'",
										running("<dataEnter binding=\"combo\" value=\"Same\" match=\"label\" />")),
					() -> assertMessage(DomainException.class, "has no option with the code 'c'",
										running("<dataEnter binding=\"combo\" value=\"c\" match=\"code\" />")),
					() -> assertMessage(DomainException.class, "has no displayed, enabled combo or radio to choose 'a'",
										running("<dataEnter binding=\"combo\" value=\"a\" match=\"code\" />")),
					() -> assertMessage(DomainException.class, "has no displayed, enabled combo or radio to choose 'x'",
										running("<dataEnter binding=\"radio\" value=\"x\" match=\"code\" />")),
					() -> assertMessage(MetaDataException.class, "is a InputText: match=\"label\" chooses an option of a combo or radio",
										running("<dataEnter binding=\"text\" value=\"x\" match=\"label\" />")),
					() -> assertMessage(MetaDataException.class, "binding [nothing] is not supported or is not on the view",
										running("<dataEnter binding=\"nothing\" value=\"x\" match=\"label\" />")));
	}

	/**
	 * A list membership is given its members by their labels; one that has no such item fails, naming the items missing.
	 */
	@Test
	void dataEnterSetsAListMembershipsMembers() {
		PrimeFacesAutomationContext c = edit("OrderedGridFixture");
		String members = id(c, "members");
		when(selenide.pickList(members, List.of("Alpha", "Beta"))).thenReturn(List.of());
		when(selenide.pickList(members, List.of("Gamma"))).thenReturn(List.of("Gamma", "(the items are: Alpha | Beta)"));
		// a list membership that is not on the page
		when(selenide.pickList(members, List.of("Delta"))).thenReturn(null);

		run("<dataEnter binding=\"members\" value=\"Alpha | Beta\" />");

		assertAll(() -> verify(selenide).pickList(members, List.of("Alpha", "Beta")),
					() -> assertMessage(DomainException.class, "list membership [members] has no items [Gamma, (the items are: Alpha | Beta)]",
										running("<dataEnter binding=\"members\" value=\"Gamma\" />")),
					() -> assertMessage(DomainException.class, "binding [members] has no displayed, enabled widget",
										running("<dataEnter binding=\"members\" value=\"Delta\" />")));
	}

	// test value

	/**
	 * Each widget's value is read as its kind shows it and compared: text, a check box, a combo's index, value or label,
	 * a radio, a rich text editor's text, a date's input, a slider's hidden value, a colour ignoring case.
	 */
	@Test
	void testValueReadsEachWidgetsValue() {
		PrimeFacesAutomationContext c = edit("KitchenSink");
		when(selenide.inputValue(id(c, "text"))).thenReturn("  Hello ");
		when(selenide.inputValue(id(c, "memo"))).thenReturn("one\r\ntwo");
		when(selenide.inputValue(id(c, "booleanFlag") + "_input")).thenReturn("1");
		when(selenide.checkboxValue(id(c, "booleanFlag"))).thenReturn(Boolean.TRUE);
		when(selenide.selectOneValues(id(c, "combo"))).thenReturn(List.of("2", "two", "Two"));
		when(selenide.radioValues(id(c, "radio"))).thenReturn(List.of("1", "one", "One"));
		when(selenide.textEditorValues(id(c, "markup"))).thenReturn(List.of("rich", "<p>rich</p>"));
		when(selenide.inputValue(id(c, "date") + "_input")).thenReturn("08-Dec-2026");
		when(selenide.inputValue(id(c, "colour"))).thenReturn("#ff0000");
		when(selenide.inputValue(childId(c, "slider", HtmlInputHidden.class))).thenReturn("7");

		run("<testValue binding=\"text\" value=\"Hello\" />" +
				"<testValue binding=\"memo\" value=\"one&#10;two\" />" +
				"<testValue binding=\"booleanFlag\" value=\"true\" />" +
				"<testValue binding=\"combo\" value=\"2\" />" +
				"<testValue binding=\"combo\" value=\"Two\" />" +
				"<testValue binding=\"radio\" value=\"one\" />" +
				"<testValue binding=\"markup\" value=\"&lt;p&gt;rich&lt;/p&gt;\" />" +
				"<testValue binding=\"date\" value=\"08-Dec-2026\" />" +
				"<testValue binding=\"colour\" value=\"#FF0000\" />" +
				"<testValue binding=\"slider\" value=\"7\" />");

		assertAll(() -> verify(selenide).checkboxValue(id(c, "booleanFlag")),
					() -> verify(selenide).radioValues(id(c, "radio")),
					() -> verify(selenide).inputValue(childId(c, "slider", HtmlInputHidden.class)));
	}

	/**
	 * A value that differs fails, listing what each representation of the widget's value showed; an unset check box shows
	 * an empty value; a binding with no widget on the page fails; under None nothing is read.
	 */
	@Test
	void testValueFailsWithWhatTheWidgetShows() {
		PrimeFacesAutomationContext c = edit("KitchenSink");
		when(selenide.selectOneValues(id(c, "combo"))).thenReturn(List.of("2", "two", "Two"));
		when(selenide.inputValue(id(c, "booleanFlag") + "_input")).thenReturn("0");
		when(selenide.checkboxValue(id(c, "booleanFlag"))).thenReturn(null);
		assertAll(() -> assertMessage(AssertionError.class, "expected [combo] to be 'Three' but it was '2' / 'two' / 'Two'",
										running("<testValue binding=\"combo\" value=\"Three\" />")),
					() -> assertMessage(AssertionError.class, "expected [booleanFlag] to be 'false' but it was ''",
										running("<testValue binding=\"booleanFlag\" value=\"false\" />")),
					() -> assertMessage(DomainException.class, "<testValue /> with binding [text] has no widget on the page",
										running("<testValue binding=\"text\" value=\"x\" />")),
					() -> assertMessage(MetaDataException.class, "<testValue /> with binding [nothing] is not supported",
										running("<testValue binding=\"nothing\" value=\"x\" />")));
	}

	/**
	 * A list membership's members are compared in order when the membership is ordered.
	 */
	@Test
	void testValueComparesAnOrderedMembershipInOrder() {
		PrimeFacesAutomationContext c = edit("OrderedGridFixture");
		when(selenide.pickListMembers(id(c, "members"))).thenReturn(List.of("Alpha", "Beta"));

		run("<testValue binding=\"members\" value=\"Alpha|Beta\" />");

		assertMessage(AssertionError.class, "expected [members] members to be [Beta, Alpha] in that order but they are [Alpha, Beta]",
						running("<testValue binding=\"members\" value=\"Beta|Alpha\" />"));
	}

	/**
	 * Under the None test strategy a value is not read, so nothing can fail.
	 */
	@Test
	void testValueChecksNothingUnderNone() {
		executor.useSettings(SailSettings.resolve(SailSettings.Environment.none(), List.of(SailSettings.code().testStrategy(TestStrategy.None).layer())));
		edit("KitchenSink");

		run("<testValue binding=\"text\" value=\"anything\" />");

		verify(selenide, never()).inputValue(anyString());
	}

	// buttons

	/**
	 * Stubs every button, and every button that loads the next page, as clicked.
	 */
	private void clickable() {
		when(Boolean.valueOf(selenide.button(anyString(), anyBoolean(), any()))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.redirectButton(anyString(), ArgumentMatchers.<Boolean>any()))).thenReturn(Boolean.TRUE);
	}

	/**
	 * OK, cancel, delete, zoom out and remove click their button, answering its confirmation as the step says (OK and
	 * delete wait for the next page), and close the view.
	 */
	@Test
	void closingButtonsClickTheirButtonAndCloseTheView() {
		clickable();
		PrimeFacesAutomationContext c = edit("ListGridFixture");
		for (int i = 0; i < 5; i++) {
			edit("ListGridFixture");
		}

		run("<ok confirm=\"true\" /><cancel /><delete confirm=\"false\" /><zoomOut /><remove />");

		assertAll(() -> assertSame(c, executor.context()),
					() -> verify(selenide).redirectButton(id(c, "OK"), Boolean.TRUE),
					() -> verify(selenide).button(id(c, "Cancel"), false, null),
					() -> verify(selenide).redirectButton(id(c, "Delete"), Boolean.FALSE),
					() -> verify(selenide).button(id(c, "ZoomOut"), false, null),
					() -> verify(selenide).button(id(c, "Remove"), false, null));
	}

	/**
	 * Save clicks its button with ajax and keeps the view, which becomes the create or edit view as the step says.
	 */
	@Test
	void saveKeepsTheViewAndSetsItsViewType() {
		clickable();
		PrimeFacesAutomationContext c = edit("ListGridFixture");

		run("<save createView=\"true\" confirm=\"true\" />");
		ViewType created = c.getViewType();
		run("<save createView=\"false\" />");
		ViewType edited = c.getViewType();
		run("<save />");

		assertAll(() -> assertSame(c, executor.context()),
					() -> assertEquals(ViewType.create, created),
					() -> assertEquals(ViewType.edit, edited),
					() -> assertEquals(ViewType.edit, c.getViewType()),
					() -> verify(selenide).button(id(c, "Save"), true, Boolean.TRUE),
					() -> verify(selenide, times(2)).button(id(c, "Save"), true, null));
	}

	/**
	 * A declined button, or one whose errors are expected ({@code testSuccess="false"}), leaves the view open as it was;
	 * errors that are not expected fail the step.
	 */
	@Test
	void aDeclinedOrRefusedButtonLeavesTheViewOpen() {
		clickable();
		PrimeFacesAutomationContext c = edit("ListGridFixture");
		ViewType viewType = c.getViewType();
		when(Boolean.valueOf(selenide.wasDeclined())).thenReturn(Boolean.TRUE, Boolean.FALSE);
		run("<cancel />");
		when(Boolean.valueOf(selenide.verifySuccess())).thenReturn(Boolean.FALSE);

		run("<ok testSuccess=\"false\" /><delete testSuccess=\"false\" /><zoomOut testSuccess=\"false\" />" +
				"<remove testSuccess=\"false\" /><cancel testSuccess=\"false\" /><save createView=\"true\" testSuccess=\"false\" />");

		assertAll(() -> assertSame(c, executor.context()),
					() -> assertEquals(viewType, c.getViewType()),
					() -> assertMessage(AssertionError.class, "expected no error messages after [cancel] but found", running("<cancel />")),
					() -> assertMessage(AssertionError.class, "expected no error messages after [ok] but found", running("<ok />")),
					() -> assertSame(c, executor.context()));
	}

	/**
	 * A button fails when the view has none, when none can be clicked, and when the page's button shows another label
	 * than the one built (the page's view differs); a label that differs only in case is the same.
	 */
	@Test
	void aButtonFailsWhenItIsNotThereOrShowsAnotherLabel() {
		edit("KitchenSink");
		assertAll(() -> assertMessage(MetaDataException.class, "<save /> is not on the view", running("<save />")),
					() -> assertMessage(MetaDataException.class, "<ok /> is not on the view", running("<ok />")),
					() -> assertMessage(DomainException.class, "Could not click button [cancel]: it is not on the page or is disabled",
											running("<cancel />")));
		PrimeFacesAutomationContext c = edit("ListGridFixture");
		assertMessage(DomainException.class, "Could not click button [ok]: it is not on the page or is disabled", running("<ok />"));
		clickable();
		when(selenide.label(id(c, "OK"))).thenReturn("Keep");
		when(selenide.label(id(c, "Save"))).thenReturn("SAVE");

		run("<save />");

		assertAll(() -> verify(selenide).button(id(c, "Save"), true, null),
					() -> assertMessage(IllegalStateException.class, "<ok /> expected the button " + id(c, "OK"), running("<ok />")),
					() -> assertMessage(IllegalStateException.class, "but the page shows 'Keep'", running("<ok />")));
	}

	/**
	 * An action clicks the first of its buttons that can be clicked, with ajax, and the view stays.
	 */
	@Test
	void anActionClicksItsButton() {
		clickable();
		PrimeFacesAutomationContext c = edit("VueListGridFixture");

		run("<action name=\"MakeRows\" confirm=\"true\" />");

		assertAll(() -> verify(selenide).button(id(c, "MakeRows"), true, Boolean.TRUE),
					() -> assertSame(c, executor.context()));
	}

	/**
	 * Zoom in clicks the binding's zoom in button and opens the related document's view; a declined or refused zoom stays.
	 */
	@Test
	void zoomInOpensTheRelatedDocumentsView() {
		clickable();
		PrimeFacesAutomationContext c = edit("ConditionsFixture");
		String zoomIn = id(c, "zoomIn1.zoomIn");
		when(Boolean.valueOf(selenide.wasDeclined())).thenReturn(Boolean.TRUE, Boolean.FALSE);
		run("<zoomIn binding=\"zoomIn1\" />");
		PrimeFacesAutomationContext declined = executor.context();
		when(Boolean.valueOf(selenide.verifySuccess())).thenReturn(Boolean.FALSE, Boolean.TRUE);
		run("<zoomIn binding=\"zoomIn1\" testSuccess=\"false\" />");
		PrimeFacesAutomationContext refused = executor.context();

		run("<zoomIn binding=\"zoomIn1\" />");

		assertAll(() -> assertSame(c, declined),
					() -> assertSame(c, refused),
					() -> verify(selenide, times(3)).button(zoomIn, false, null),
					() -> assertEquals("LookupDescription", executor.context().getDocumentName()),
					() -> assertEquals("kitchensink", executor.context().getModuleName()));
	}

	// lookup descriptions

	/**
	 * A lookup description is picked by its drop down's row, searched, or searched and picked by a row's text.
	 */
	@Test
	void aLookupDescriptionIsPickedOrSearched() {
		PrimeFacesAutomationContext c = edit("KitchenSink");
		String lookup = id(c, "lookupDescription");
		when(Boolean.valueOf(selenide.lookupDescriptionByRow(any()))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.lookupDescriptionBySearch(any()))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.lookupDescriptionContaining(eq(lookup), any(), anyString()))).thenReturn(Boolean.TRUE);

		run("<lookupDescriptionPick binding=\"lookupDescription\" row=\"2\" />" +
				"<lookupDescriptionAutoComplete binding=\"lookupDescription\" search=\"abc\" />" +
				"<lookupDescriptionAutoComplete binding=\"lookupDescription\" search=\"ab\" pick=\"Alpha {run}\" />" +
				"<lookupDescriptionPick binding=\"lookupDescription\" rowContaining=\"Beta\" />");

		assertAll(() -> verify(selenide).lookupDescriptionByRow(new PrimeFacesLookupDescriptionByRowCommand(lookup, 2)),
					() -> verify(selenide).lookupDescriptionBySearch(new PrimeFacesLookupDescriptionBySearchCommand(lookup, "abc")),
					() -> verify(selenide).lookupDescriptionContaining(lookup, "ab", "Alpha " + executor.getRunToken()),
					() -> verify(selenide).lookupDescriptionContaining(lookup, null, "Beta"));
	}

	/**
	 * A lookup description fails when it is not on the view or the page; its New and Edit gestures do not exist in
	 * PrimeFaces.
	 */
	@Test
	void aLookupDescriptionFailsWithTheReason() {
		edit("KitchenSink");
		assertAll(() -> assertMessage(DomainException.class, "<LookupDescriptionPick /> with binding [lookupDescription] has no lookup on the page",
										running("<lookupDescriptionPick binding=\"lookupDescription\" row=\"0\" />")),
					() -> assertMessage(DomainException.class, "<LookupDescriptionAutoComplete /> with binding [lookupDescription] has no lookup on the page",
										running("<lookupDescriptionAutoComplete binding=\"lookupDescription\" search=\"a\" />")),
					() -> assertMessage(DomainException.class, "<LookupDescriptionPick /> with binding [lookupDescription] has no lookup on the page",
										running("<lookupDescriptionPick binding=\"lookupDescription\" rowContaining=\"a\" />")),
					() -> assertMessage(MetaDataException.class, "<LookupDescriptionPick /> with binding [nothing] is not on the view.",
										running("<lookupDescriptionPick binding=\"nothing\" row=\"0\" />")),
					() -> assertMessage(MetaDataException.class, "<LookupDescriptionAutoComplete /> with binding [nothing] is not on the view.",
										running("<lookupDescriptionAutoComplete binding=\"nothing\" search=\"a\" pick=\"b\" />")),
					() -> assertMessage(UnsupportedOperationException.class, "<lookupDescriptionNew /> on [lookupDescription] is not available in PrimeFaces",
										running("<lookupDescriptionNew binding=\"lookupDescription\" />")),
					() -> assertMessage(UnsupportedOperationException.class, "<lookupDescriptionEdit /> on [lookupDescription] is not available in PrimeFaces",
										running("<lookupDescriptionEdit binding=\"lookupDescription\" />")));
	}

	// data grids

	/**
	 * Returns the client id of a grid's button in a row.
	 */
	private static @Nonnull String rowId(@Nonnull PrimeFacesAutomationContext context, @Nonnull String identifier, int row) {
		List<UIComponent> components = context.getFacesComponents(identifier);
		assertTrue(components != null, () -> identifier + " is not on the view");
		return PrimeFacesAutomationContext.clientId(components.get(0), Integer.valueOf(row));
	}

	/**
	 * New and zoom click the grid's button and open the row's document's view; remove clicks a row's button, found by
	 * its text, with ajax, and the view stays.
	 */
	@Test
	void dataGridButtonsAreClickedInTheGrid() {
		PrimeFacesAutomationContext c = edit("KitchenSink");
		String grid = id(c, "containerGrid");
		when(Boolean.valueOf(selenide.dataGridButton(any()))).thenReturn(Boolean.TRUE);
		when(Integer.valueOf(selenide.rowContaining(grid, "third " + executor.getRunToken()))).thenReturn(Integer.valueOf(2));

		run("<dataGridRemove binding=\"containerGrid\" rowContaining=\"third {run}\" />");
		PrimeFacesAutomationContext removed = executor.context();
		run("<dataGridNew binding=\"containerGrid\" />");
		PrimeFacesAutomationContext created = executor.context();
		edit("KitchenSink");
		run("<dataGridZoom binding=\"containerGrid\" row=\"1\" />");

		assertAll(() -> assertSame(c, removed),
					() -> assertEquals("ContainerGrid", created.getDocumentName()),
					() -> assertEquals("ContainerGrid", executor.context().getDocumentName()),
					() -> verify(selenide).dataGridButton(new PrimeFacesDataGridButtonCommand(grid, rowId(c, "containerGrid.remove", 2), true)),
					() -> verify(selenide).dataGridButton(new PrimeFacesDataGridButtonCommand(grid, id(c, "containerGrid.new"), false)),
					() -> verify(selenide).dataGridButton(new PrimeFacesDataGridButtonCommand(grid, rowId(c, "containerGrid.zoom", 1), false)));
	}

	/**
	 * A data grid gesture fails naming the grid and the row when its button cannot be clicked, and when the grid is not on
	 * the view; a row's text that no row contains fails; a grid not on the page is passed over.
	 */
	@Test
	void aDataGridGestureFailsWithTheReason() {
		PrimeFacesAutomationContext c = edit("KitchenSink");
		String grid = id(c, "containerGrid");
		when(Integer.valueOf(selenide.rowContaining(grid, "none"))).thenReturn(Integer.valueOf(-1));
		when(Integer.valueOf(selenide.rowContaining(grid, "gone"))).thenReturn(Integer.valueOf(-2));
		assertAll(() -> assertMessage(DomainException.class, "<DataGridNew /> with binding [containerGrid] could not be done: the grid, it or its button",
										running("<dataGridNew binding=\"containerGrid\" />")),
					() -> assertMessage(DomainException.class, "<DataGridZoom /> with binding [containerGrid] could not be done: the grid, row 1 or its button",
										running("<dataGridZoom binding=\"containerGrid\" row=\"1\" />")),
					() -> assertMessage(DomainException.class, "the grid, the row containing 'gone' or its button",
										running("<dataGridRemove binding=\"containerGrid\" rowContaining=\"gone\" />")),
					() -> assertMessage(DomainException.class, "Grid " + grid + " has no row containing 'none'",
										running("<dataGridRemove binding=\"containerGrid\" rowContaining=\"none\" />")),
					() -> assertMessage(MetaDataException.class, "<DataGridNew /> with binding [nothing] is not on the view",
										running("<dataGridNew binding=\"nothing\" />")),
					() -> assertMessage(UnsupportedOperationException.class, "<dataGridSelect /> on [containerGrid] is not available in PrimeFaces",
										running("<dataGridSelect binding=\"containerGrid\" row=\"0\" />")),
					() -> assertMessage(UnsupportedOperationException.class, "<dataGridEdit /> on [containerGrid] is not available in PrimeFaces",
										running("<dataGridEdit binding=\"containerGrid\" row=\"0\" />")),
					() -> assertMessage(UnsupportedOperationException.class, "<dataGridEdit /> on [nothing] is not available in PrimeFaces",
										running("<dataGridEdit binding=\"nothing\" row=\"0\" />")));
	}

	/**
	 * A grid with a selected id binding has its row selected; the view stays.
	 */
	@Test
	void aDataGridWithASelectedIdHasItsRowSelected() {
		PrimeFacesAutomationContext c = edit("ListGridFixture");
		when(Boolean.valueOf(selenide.dataGridSelect(any()))).thenReturn(Boolean.TRUE);

		run("<dataGridSelect binding=\"rows\" row=\"1\" />");

		assertAll(() -> verify(selenide).dataGridSelect(new PrimeFacesDataGridSelectCommand(id(c, "rows"), 1)),
					() -> assertSame(c, executor.context()));
	}

	/**
	 * An inline grid's New adds its row in place, and the following cell steps address the new row's cells, until a step
	 * that does not; an edit addresses an existing row.
	 */
	@Test
	void anInlineGridsRowIsAddressedByTheCellSteps() {
		PrimeFacesAutomationContext c = edit("KitchenSink");
		String grid = id(c, "inlineGrid");
		String date = id(c, "date", 1);
		when(Boolean.valueOf(selenide.dataGridButton(any()))).thenReturn(Boolean.TRUE);
		when(Integer.valueOf(selenide.countRows(grid, null))).thenReturn(Integer.valueOf(3));
		when(Boolean.valueOf(selenide.typeOver(anyString(), any()))).thenReturn(Boolean.TRUE);
		when(selenide.viewTitle()).thenReturn("Kitchen Sink");

		run("<dataGridNew binding=\"inlineGrid\" />" +
				"<dataEnter binding=\"date\" value=\"01-Jan-2026\" />" +
				"<captureTitle variable=\"title\" />" +
				"<dataEnter binding=\"date\" value=\"02-Jan-2026\" />" +
				"<dataGridEdit binding=\"inlineGrid\" row=\"1\" />" +
				"<dataEnter binding=\"date\" value=\"03-Jan-2026\" />");

		assertAll(() -> verify(selenide).dataGridButton(new PrimeFacesDataGridButtonCommand(grid, id(c, "inlineGrid.new"), true)),
					() -> verify(selenide).typeOver(PrimeFacesInterpretedWebDriverExecutor.inlineCellClientId(date, grid, 2) + "_input", "01-Jan-2026"),
					() -> verify(selenide).typeOver(id(c, "date") + "_input", "02-Jan-2026"),
					() -> verify(selenide).typeOver(PrimeFacesInterpretedWebDriverExecutor.inlineCellClientId(date, grid, 1) + "_input", "03-Jan-2026"),
					() -> assertEquals("Kitchen Sink", executor.getVariable("title")),
					() -> assertSame(c, executor.context()));
	}

	/**
	 * An inline grid's row edit fails for a row the grid does not have, and when the grid is not on the page.
	 */
	@Test
	void anInlineGridsRowEditFailsWithTheReason() {
		PrimeFacesAutomationContext c = edit("KitchenSink");
		String grid = id(c, "inlineGrid");
		when(Integer.valueOf(selenide.countRows(grid, null))).thenReturn(Integer.valueOf(3), Integer.valueOf(-1));
		when(Integer.valueOf(selenide.rowContaining(grid, "gone"))).thenReturn(Integer.valueOf(-2));
		assertAll(() -> assertMessage(DomainException.class, "<dataGridEdit /> with binding [inlineGrid] has no row 5: the grid has 3 row(s)",
										running("<dataGridEdit binding=\"inlineGrid\" row=\"5\" />")),
					() -> assertMessage(DomainException.class, "<dataGridEdit /> with binding [inlineGrid] could not be done: the grid is not on the page",
										running("<dataGridEdit binding=\"inlineGrid\" row=\"0\" />")),
					() -> assertMessage(DomainException.class, "<dataGridEdit /> with binding [inlineGrid] could not be done: the grid is not on the page",
										running("<dataGridEdit binding=\"inlineGrid\" rowContaining=\"gone\" />")));
	}

	/**
	 * A row of an ordered grid is dragged to its position, and no error may show; a grid not on the page or the view fails.
	 */
	@Test
	void anOrderedGridsRowIsMoved() {
		PrimeFacesAutomationContext c = edit("KitchenSink");
		String grid = id(c, "orderedGrid");
		when(Integer.valueOf(selenide.rowContaining(grid, "gone"))).thenReturn(Integer.valueOf(-2));

		run("<dataGridMove binding=\"orderedGrid\" row=\"0\" to=\"2\" />");

		assertAll(() -> verify(selenide).dataGridMove(grid, 0, 2),
					() -> assertMessage(DomainException.class, "<dataGridMove /> with binding [orderedGrid] could not be done: the grid is not on the page",
										running("<dataGridMove binding=\"orderedGrid\" rowContaining=\"gone\" to=\"1\" />")),
					() -> assertMessage(MetaDataException.class, "<dataGridMove /> with binding [nothing] is not on the view",
										running("<dataGridMove binding=\"nothing\" row=\"0\" to=\"1\" />")));
	}

	/**
	 * A list membership's member is moved by its index or its text; a binding that is not a list membership fails.
	 */
	@Test
	void aListMembershipsMemberIsMoved() {
		PrimeFacesAutomationContext c = edit("OrderedGridFixture");
		String members = id(c, "members");

		run("<listMembershipMove binding=\"members\" row=\"1\" to=\"0\" />" +
				"<listMembershipMove binding=\"members\" rowContaining=\"Beta {run}\" to=\"2\" />");

		assertAll(() -> verify(selenide).pickListMove(members, 1, null, 0),
					() -> verify(selenide).pickListMove(members, -1, "Beta " + executor.getRunToken(), 2),
					() -> assertMessage(MetaDataException.class, "<listMembershipMove /> binding [name] is not a list membership",
										running("<listMembershipMove binding=\"name\" row=\"0\" to=\"1\" />")),
					() -> assertMessage(MetaDataException.class, "<listMembershipMove /> with binding [nothing] is not on the view",
										running("<listMembershipMove binding=\"nothing\" row=\"0\" to=\"1\" />")));
	}

	/**
	 * A link in a data grid's row is clicked, and no error may show; a grid not on the page or the view fails.
	 */
	@Test
	void aDataGridsRowLinkIsClicked() {
		PrimeFacesAutomationContext c = edit("KitchenSink");
		String grid = id(c, "containerGrid");
		when(Integer.valueOf(selenide.countRows(grid, null))).thenReturn(Integer.valueOf(2), Integer.valueOf(2), Integer.valueOf(-1));
		when(Integer.valueOf(selenide.rowContaining(grid, "gone"))).thenReturn(Integer.valueOf(-2));

		run("<dataGridLink binding=\"containerGrid\" row=\"1\" text=\"Go {run}\" confirm=\"true\" />");

		assertAll(() -> verify(selenide).clickRowLink(grid, 1, "Go " + executor.getRunToken(), true, Boolean.TRUE),
					() -> assertMessage(DomainException.class, "<dataGridLink /> data grid [containerGrid] is not on the page",
										running("<dataGridLink binding=\"containerGrid\" rowContaining=\"gone\" text=\"Go\" />")),
					() -> assertMessage(DomainException.class, "<dataGridLink /> data grid [containerGrid] is not on the page",
										running("<dataGridLink binding=\"containerGrid\" row=\"0\" text=\"Go\" />")),
					() -> assertMessage(MetaDataException.class, "<dataGridLink /> with binding [nothing] is not on the view",
										running("<dataGridLink binding=\"nothing\" row=\"0\" text=\"Go\" />")));
	}

	// list grids

	/**
	 * A PrimeFaces data table's New and zoom click its buttons and open the listed document's view; select selects a row,
	 * and the view stays.
	 */
	@Test
	void aDataTablesButtonsAreClicked() {
		PrimeFacesAutomationContext c = edit("ListGridFixture");
		String grid = id(c, "kitchensink.qListGridFixtureFaces");
		when(Boolean.valueOf(selenide.listGridButton(any()))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.listGridSelect(any()))).thenReturn(Boolean.TRUE);

		run("<listGridSelect module=\"kitchensink\" query=\"qListGridFixtureFaces\" row=\"0\" />");
		PrimeFacesAutomationContext selected = executor.context();
		run("<listGridNew module=\"kitchensink\" query=\"qListGridFixtureFaces\" createView=\"true\" />");
		PrimeFacesAutomationContext created = executor.context();
		edit("ListGridFixture");
		run("<listGridZoom module=\"kitchensink\" query=\"qListGridFixtureFaces\" row=\"1\" />");

		assertAll(() -> assertSame(c, selected),
					() -> assertEquals("LookupDescription", created.getDocumentName()),
					() -> assertEquals(ViewType.create, created.getViewType()),
					() -> assertEquals("LookupDescription", executor.context().getDocumentName()),
					() -> verify(selenide).listGridSelect(new PrimeFacesListGridSelectCommand(grid, 0)),
					() -> verify(selenide).listGridButton(new PrimeFacesListGridButtonCommand(grid, id(c, "kitchensink.qListGridFixtureFaces.new"), false)),
					() -> verify(selenide).listGridButton(new PrimeFacesListGridButtonCommand(grid, rowId(c, "kitchensink.qListGridFixtureFaces.zoom", 1), false)));
	}

	/**
	 * A Vue list grid's New, zoom and select are its own gestures; a list with no zoom button zooms by selecting a row;
	 * a model's list opens its driving document's view.
	 */
	@Test
	void aVueListGridsGesturesAreItsOwn() {
		PrimeFacesAutomationContext c = edit("ListGridFixture");
		String vue = id(c, "kitchensink.qListGridFixtureVue");
		when(Boolean.valueOf(selenide.isVueListGrid(vue))).thenReturn(Boolean.TRUE, Boolean.TRUE, Boolean.TRUE, Boolean.FALSE);
		when(Boolean.valueOf(selenide.vueListGridNew(vue))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.vueListGridZoom(vue, 2))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.vueListGridSelect(vue, 0))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.zoomRowBySelection(vue, 1))).thenReturn(Boolean.TRUE);

		run("<listGridSelect module=\"kitchensink\" query=\"qListGridFixtureVue\" row=\"0\" />" +
				"<listGridNew module=\"kitchensink\" query=\"qListGridFixtureVue\" />");
		PrimeFacesAutomationContext created = executor.context();
		edit("ListGridFixture");
		run("<listGridZoom module=\"kitchensink\" query=\"qListGridFixtureVue\" row=\"2\" />");
		edit("ListGridFixture");
		run("<listGridZoom module=\"kitchensink\" query=\"qListGridFixtureVue\" row=\"1\" />");
		PrimeFacesAutomationContext selection = executor.context();
		PrimeFacesAutomationContext m = edit("ModelLookupFixture");
		String model = id(m, "kitchensink.ModelLookupFixture.LookupValuesModel");
		when(Boolean.valueOf(selenide.isVueListGrid(model))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.vueListGridZoom(model, 0))).thenReturn(Boolean.TRUE);
		run("<listGridZoom module=\"kitchensink\" document=\"ModelLookupFixture\" model=\"LookupValuesModel\" row=\"0\" />");

		assertAll(() -> assertEquals("LookupDescription", created.getDocumentName()),
					() -> assertEquals("LookupDescription", selection.getDocumentName()),
					() -> assertEquals("LookupDescription", executor.context().getDocumentName()),
					() -> verify(selenide).vueListGridSelect(vue, 0),
					() -> verify(selenide).vueListGridNew(vue),
					() -> verify(selenide).vueListGridZoom(vue, 2),
					() -> verify(selenide).zoomRowBySelection(vue, 1),
					() -> verify(selenide).vueListGridZoom(model, 0));
	}

	/**
	 * A list grid gesture fails when its list is not defined, when it cannot be done, and, for select, when the list has no
	 * selected id binding.
	 */
	@Test
	void aListGridGestureFailsWithTheReason() {
		PrimeFacesAutomationContext c = edit("ListGridFixture");
		String vue = id(c, "kitchensink.qListGridFixtureVue");
		when(Boolean.valueOf(selenide.isVueListGrid(vue))).thenReturn(Boolean.TRUE);
		when(Integer.valueOf(selenide.rowContaining(vue, "gone"))).thenReturn(Integer.valueOf(-2));
		when(Integer.valueOf(selenide.rowContaining(id(c, "kitchensink.qListGridFixtureFaces"), "gone"))).thenReturn(Integer.valueOf(-2));
		assertAll(() -> assertMessage(DomainException.class, "<ListGridNew /> on [kitchensink.qListGridFixtureFaces] could not be done: the list, it or its button",
										running("<listGridNew module=\"kitchensink\" query=\"qListGridFixtureFaces\" />")),
					() -> assertMessage(DomainException.class, "<ListGridZoom /> on [kitchensink.qListGridFixtureVue] could not be done: the list, the row containing 'gone'",
										running("<listGridZoom module=\"kitchensink\" query=\"qListGridFixtureVue\" rowContaining=\"gone\" />")),
					() -> assertMessage(DomainException.class, "<ListGridZoom /> on [kitchensink.qListGridFixtureFaces] could not be done",
										running("<listGridZoom module=\"kitchensink\" query=\"qListGridFixtureFaces\" rowContaining=\"gone\" />")),
					() -> assertMessage(MetaDataException.class, "<ListGridNew /> with identifier [kitchensink.qNothing] is not defined",
										running("<listGridNew module=\"kitchensink\" query=\"qNothing\" />")),
					() -> assertMessage(UnsupportedOperationException.class, "<listGridSelect /> on [kitchensink.qListGridFixtureFacesAttributes] is not available in PrimeFaces",
										running("<listGridSelect module=\"kitchensink\" query=\"qListGridFixtureFacesAttributes\" row=\"0\" />")),
					() -> assertSame(c, executor.context()));
	}

	/**
	 * A list view's New opens its own document's view.
	 */
	@Test
	void aListViewsNewOpensItsDocumentsView() {
		run("<pushListContext module=\"kitchensink\" document=\"LookupDescription\" />");
		PrimeFacesAutomationContext list = executor.context();
		String grid = id(list, "kitchensink.LookupDescription");
		when(Boolean.valueOf(selenide.isVueListGrid(grid))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.vueListGridNew(grid))).thenReturn(Boolean.TRUE);

		run("<listGridNew />");

		assertAll(() -> assertEquals(ViewType.list, list.getViewType()),
					() -> verify(selenide).vueListGridNew(grid),
					() -> assertEquals("LookupDescription", executor.context().getDocumentName()),
					() -> assertEquals(ViewType.edit, executor.context().getViewType()));
	}

	/**
	 * Neither of PrimeFaces' list grids has a Refresh or Deselect tool.
	 */
	@Test
	void aListGridToolIsNotAvailable() {
		edit("ListGridFixture");
		assertAll(() -> assertMessage(UnsupportedOperationException.class,
										"<listGridTool tool=\"refresh\" /> on [kitchensink.qListGridFixtureFaces] is not available in PrimeFaces: its Vue list grids and data tables have no Refresh tool",
										running("<listGridTool module=\"kitchensink\" query=\"qListGridFixtureFaces\" tool=\"refresh\" />")),
					() -> assertMessage(UnsupportedOperationException.class, "have no Deselect tool",
										running("<listGridTool module=\"kitchensink\" query=\"qListGridFixtureVue\" tool=\"clearSelection\" />")));
	}

	// list grid filters and sorts

	/** The kitchen-sink list grid fixture's PrimeFaces data table, as a list grid step names it. */
	private static final String FACES = "module=\"kitchensink\" query=\"qListGridFixtureFacesAttributes\"";
	/** The kitchen-sink list grid fixture's Vue list grid, as a list grid step names it. */
	private static final String VUE = "module=\"kitchensink\" query=\"qListGridFixtureVueAttributes\"";

	/**
	 * Returns a column of a PrimeFaces data table for a field, from the table built for a list grid.
	 */
	private static @Nonnull Column facesColumn(@Nonnull PrimeFacesAutomationContext context, @Nonnull String identifier, @Nonnull String field) {
		List<UIComponent> components = context.getFacesComponents(identifier);
		assertTrue(components != null, () -> identifier + " is not on the view");
		UIComponent table = descendant(components.get(0), DataTable.class);
		assertTrue(table != null, () -> identifier + " has no data table");
		for (UIComponent child : table.getChildren()) {
			if ((child instanceof Column column) && field.equals(column.getField())) {
				return column;
			}
		}
		throw new AssertionError(identifier + " has no column " + field);
	}

	/**
	 * Opens the list grid fixture with its PrimeFaces data table of column types shown on the page.
	 */
	private @Nonnull PrimeFacesAutomationContext facesTableShown() {
		PrimeFacesAutomationContext result = edit("ListGridFixture");
		WebElement table = mock(WebElement.class);
		when(Boolean.valueOf(table.isDisplayed())).thenReturn(Boolean.TRUE);
		when(selenide.elementById(id(result, "kitchensink.qListGridFixtureFacesAttributes"))).thenReturn(table);
		return result;
	}

	/**
	 * Opens the list grid fixture with its Vue list grid of column types on the page.
	 */
	private @Nonnull String vueGridShown() {
		String result = id(edit("ListGridFixture"), "kitchensink.qListGridFixtureVueAttributes");
		when(Boolean.valueOf(selenide.isVueListGrid(result))).thenReturn(Boolean.TRUE);
		return result;
	}

	/**
	 * Describes a Vue list grid's column as the page does: its type, title, whether it is shown, filterable and sortable,
	 * its options and whether it filters with contains only.
	 */
	private static @Nonnull List<Object> vueColumn(@Nonnull String type, boolean shown, boolean filterable, @Nonnull List<List<String>> options, boolean containsOnly) {
		return Arrays.asList(type, "Title", Boolean.valueOf(shown), Boolean.valueOf(filterable), Boolean.valueOf(filterable), options, Boolean.valueOf(containsOnly));
	}

	/**
	 * A PrimeFaces data table's typed filter takes its column's one comparison: contains for text, equals for a date.
	 */
	@Test
	void aDataTablesTypedFilterTakesItsColumnsComparison() {
		PrimeFacesAutomationContext c = facesTableShown();
		String table = "kitchensink.qListGridFixtureFacesAttributes";
		String text = PrimeFacesAutomationContext.clientId(facesColumn(c, table, "text"));
		String date = PrimeFacesAutomationContext.clientId(facesColumn(c, table, "date"));

		run("<listGridFilter " + FACES + " column=\"text\" operator=\"contains\" value=\"abc {run}\" />" +
				"<listGridFilter " + FACES + " column=\"date\" operator=\"equals\" value=\"01-Jan-2026\" />" +
				"<listGridFilter " + FACES + " column=\"text\" />");

		assertAll(() -> verify(selenide).facesListGridFilter(eq(text), any(), eq("abc " + executor.getRunToken())),
					() -> verify(selenide).facesListGridFilter(eq(date), any(), eq("01-Jan-2026")),
					() -> verify(selenide).facesListGridFilter(eq(text), any(), isNull()),
					() -> assertMessage(UnsupportedOperationException.class, "<listGridFilter /> column [text] of the PrimeFaces data table " + id(c, table) +
																				" filters with contains only, so it cannot filter with equals",
										running("<listGridFilter " + FACES + " column=\"text\" operator=\"equals\" value=\"x\" />")),
					() -> assertMessage(UnsupportedOperationException.class, "column [date] of the PrimeFaces data table " + id(c, table) +
																				" filters with equals only, so it cannot filter with greaterThan",
										running("<listGridFilter " + FACES + " column=\"date\" operator=\"greaterThan\" value=\"x\" />")));
	}

	/**
	 * A PrimeFaces data table's combo filter chooses its option by label or code, or the empty option to clear it; its
	 * check box filter takes true or false, or is unset to clear it. Both compare with equals only.
	 */
	@Test
	void aDataTablesComboAndCheckBoxFiltersChooseTheirValue() {
		PrimeFacesAutomationContext c = facesTableShown();
		String table = "kitchensink.qListGridFixtureFacesAttributes";
		String combo = PrimeFacesAutomationContext.clientId(facesColumn(c, table, "constantDomain").getFacet("filter"));
		String check = PrimeFacesAutomationContext.clientId(facesColumn(c, table, "booleanFlag").getFacet("filter"));
		when(selenide.selectOneOptions(combo)).thenReturn(List.of(List.of("", ""), List.of("a", "Alpha"), List.of("b", "Beta")));

		run("<listGridFilter " + FACES + " column=\"constantDomain\" operator=\"equals\" value=\"Beta\" />" +
				"<listGridFilter " + FACES + " column=\"constantDomain\" operator=\"equals\" value=\"a\" />" +
				"<listGridFilter " + FACES + " column=\"constantDomain\" />" +
				"<listGridFilter " + FACES + " column=\"booleanFlag\" operator=\"equals\" value=\"true\" />" +
				"<listGridFilter " + FACES + " column=\"booleanFlag\" />");

		assertAll(() -> verify(selenide).facesListGridChooseFilter(eq(combo), any(), eq(2)),
					() -> verify(selenide).facesListGridChooseFilter(eq(combo), any(), eq(1)),
					() -> verify(selenide).facesListGridChooseFilter(eq(combo), any(), eq(0)),
					() -> verify(selenide).facesListGridCheckFilter(eq(check), any(), eq(Boolean.TRUE)),
					() -> verify(selenide).facesListGridCheckFilter(eq(check), any(), isNull()),
					() -> assertMessage(UnsupportedOperationException.class, "is filtered with a combo, which compares with equals only, so it cannot filter with notEquals",
										running("<listGridFilter " + FACES + " column=\"constantDomain\" operator=\"notEquals\" value=\"a\" />")),
					() -> assertMessage(UnsupportedOperationException.class, "is filtered with a check box, which compares with equals only",
										running("<listGridFilter " + FACES + " column=\"booleanFlag\" operator=\"notEquals\" value=\"true\" />")),
					() -> assertMessage(MetaDataException.class, "<listGridFilter /> column [booleanFlag] is a boolean column, which filters with true or false, not 'yes'",
										running("<listGridFilter " + FACES + " column=\"booleanFlag\" operator=\"equals\" value=\"yes\" />")),
					() -> assertMessage(DomainException.class, "<listGridFilter /> column [constantDomain] has no option with the label or code 'c': its options are a=Alpha, b=Beta",
										running("<listGridFilter " + FACES + " column=\"constantDomain\" operator=\"equals\" value=\"c\" />")));
		when(selenide.selectOneOptions(combo)).thenReturn(List.of(List.of("a", "Same"), List.of("b", "Same"))).thenReturn(null);
		assertAll(() -> assertMessage(DomainException.class, "column [constantDomain] has more than one option with the label 'Same': its options are a=Same, b=Same",
										running("<listGridFilter " + FACES + " column=\"constantDomain\" operator=\"equals\" value=\"Same\" />")),
					() -> assertMessage(DomainException.class, "column [constantDomain] of the PrimeFaces data table " + id(c, table) + " has no combo filter on the page",
										running("<listGridFilter " + FACES + " column=\"constantDomain\" operator=\"equals\" value=\"a\" />")));
	}

	/**
	 * A Vue list grid's column filter enters its value as the column's type takes it: typed text, an option's label, true
	 * or false, or a calendar's text in the column's converter's format.
	 */
	@Test
	void aVueListGridsFilterEntersTheValueAsItsColumnTakesIt() {
		String grid = vueGridShown();
		List<List<String>> options = List.of(List.of("one", "One"), List.of("two", "Two"));
		when(selenide.vueListGridColumn(grid, "text")).thenReturn(vueColumn("text", true, true, List.of(), false));
		when(selenide.vueListGridColumn(grid, "constantEnum")).thenReturn(vueColumn("enum", true, true, options, false));
		when(selenide.vueListGridColumn(grid, "booleanFlag")).thenReturn(vueColumn("boolean", true, true, List.of(), false));
		when(selenide.vueListGridColumn(grid, "monthFirstDate")).thenReturn(vueColumn("date", true, true, List.of(), false));
		when(selenide.vueListGridColumn(grid, "variantDomain")).thenReturn(vueColumn("text", true, true, List.of(), true));

		run("<listGridFilter " + VUE + " column=\"text\" operator=\"startsWith\" value=\"ab\" />" +
				"<listGridFilter " + VUE + " column=\"constantEnum\" operator=\"notEquals\" value=\"two\" />" +
				"<listGridFilter " + VUE + " column=\"booleanFlag\" operator=\"equals\" value=\"false\" />" +
				"<listGridFilter " + VUE + " column=\"monthFirstDate\" operator=\"lessThan\" value=\"5/6/2026\" />" +
				"<listGridFilter " + VUE + " column=\"variantDomain\" operator=\"notEquals\" value=\"x\" />" +
				"<listGridFilter " + VUE + " column=\"text\" />");

		assertAll(() -> verify(selenide).vueListGridFilter(grid, "text", "Starts With", "ab", VueFilterInput.TEXT),
					() -> verify(selenide).vueListGridFilter(grid, "constantEnum", "Not Equals", "Two", VueFilterInput.OPTION),
					() -> verify(selenide).vueListGridFilter(grid, "booleanFlag", "Equals", "false", VueFilterInput.CHECK),
					() -> verify(selenide).vueListGridFilter(grid, "monthFirstDate", "Before", "05/06/2026", VueFilterInput.CALENDAR),
					() -> verify(selenide).vueListGridFilter(grid, "variantDomain", "Not Contains", "x", VueFilterInput.TEXT),
					() -> verify(selenide).vueListGridFilter(grid, "text", null, null, VueFilterInput.TEXT));
	}

	/**
	 * A Vue list grid's filter fails when its column cannot take the comparison or the value, is not shown, cannot be
	 * filtered, is not a column of the grid, or is of a type PrimeFaces SAIL cannot filter.
	 */
	@Test
	void aVueListGridsFilterFailsWithTheReason() {
		String grid = vueGridShown();
		when(selenide.vueListGridColumn(grid, "text")).thenReturn(vueColumn("text", true, true, List.of(), false));
		when(selenide.vueListGridColumn(grid, "variantDomain")).thenReturn(vueColumn("text", true, true, List.of(), true));
		when(selenide.vueListGridColumn(grid, "monthFirstDate")).thenReturn(vueColumn("date", true, true, List.of(), false));
		when(selenide.vueListGridColumn(grid, "constantEnum")).thenReturn(vueColumn("enum", false, true, List.of(), false));
		when(selenide.vueListGridColumn(grid, "booleanFlag")).thenReturn(vueColumn("boolean", true, false, List.of(), false));
		when(selenide.vueListGridColumn(grid, "constantDomain")).thenReturn(vueColumn("geometry", true, true, List.of(), false));
		// the grid has no such column
		when(selenide.vueListGridColumn(grid, "date")).thenReturn(null);
		assertAll(() -> assertMessage(UnsupportedOperationException.class, "column [text] of the Vue list grid " + grid +
																			" is a text column, which cannot filter with lessThan: a text column filters with contains, startsWith, equals or notEquals",
										running("<listGridFilter " + VUE + " column=\"text\" operator=\"lessThan\" value=\"a\" />")),
					() -> assertMessage(UnsupportedOperationException.class, "is a contains-only text column, which cannot filter with equals: a contains-only column",
										running("<listGridFilter " + VUE + " column=\"variantDomain\" operator=\"equals\" value=\"a\" />")),
					() -> assertMessage(MetaDataException.class, "<listGridFilter /> value '31/31/2026' for column [monthFirstDate] is not a date in the format its attribute shows (MM_DD_YYYY)",
										running("<listGridFilter " + VUE + " column=\"monthFirstDate\" operator=\"equals\" value=\"31/31/2026\" />")),
					() -> assertMessage(DomainException.class, "<listGridFilter /> column [constantEnum] (Title) is not shown in the Vue list grid " + grid,
										running("<listGridFilter " + VUE + " column=\"constantEnum\" operator=\"equals\" value=\"a\" />")),
					() -> assertMessage(MetaDataException.class, "<listGridFilter /> column [booleanFlag] of the Vue list grid " + grid + " cannot be filtered",
										running("<listGridFilter " + VUE + " column=\"booleanFlag\" operator=\"equals\" value=\"true\" />")),
					() -> assertMessage(UnsupportedOperationException.class, "column [constantDomain] of the Vue list grid " + grid + " is a geometry column, which PrimeFaces SAIL cannot filter",
										running("<listGridFilter " + VUE + " column=\"constantDomain\" operator=\"equals\" value=\"a\" />")),
					() -> assertMessage(MetaDataException.class, "<listGridFilter /> column [date] is not a column of the Vue list grid " + grid,
										running("<listGridFilter " + VUE + " column=\"date\" operator=\"equals\" value=\"01-Jan-2026\" />")));
	}

	/**
	 * A list grid's filters are cleared, and it is sorted by a column, in its own way: a Vue list grid's or a PrimeFaces
	 * data table's.
	 */
	@Test
	void aListGridsFiltersAreClearedAndItIsSorted() {
		PrimeFacesAutomationContext c = facesTableShown();
		String table = id(c, "kitchensink.qListGridFixtureFacesAttributes");
		String grid = id(c, "kitchensink.qListGridFixtureVueAttributes");
		when(Boolean.valueOf(selenide.isVueListGrid(grid))).thenReturn(Boolean.TRUE);
		when(selenide.vueListGridColumn(grid, "text")).thenReturn(vueColumn("text", true, true, List.of(), false));
		when(selenide.vueListGridColumn(grid, "date")).thenReturn(vueColumn("date", true, false, List.of(), false));

		run("<listGridClearFilter " + FACES + " /><listGridClearFilter " + VUE + " />" +
				"<listGridSort " + FACES + " column=\"text\" descending=\"true\" /><listGridSort " + VUE + " column=\"text\" />");

		assertAll(() -> verify(selenide).facesListGridClearFilters(eq(table), any()),
					() -> verify(selenide).vueListGridClearFilters(grid),
					() -> verify(selenide).facesListGridSort(table,
																PrimeFacesAutomationContext.clientId(facesColumn(c, "kitchensink.qListGridFixtureFacesAttributes", "text")),
																true),
					() -> verify(selenide).vueListGridSort(grid, "text", false),
					() -> assertMessage(MetaDataException.class, "<listGridSort /> column [date] of the Vue list grid " + grid + " cannot be sorted",
										running("<listGridSort " + VUE + " column=\"date\" />")),
					() -> assertMessage(MetaDataException.class, "<listGridClearFilter /> list grid [kitchensink.qNothing] is not on the view",
										running("<listGridClearFilter module=\"kitchensink\" query=\"qNothing\" />")),
					() -> assertMessage(DomainException.class, "<listGridClearFilter /> list grid [kitchensink.qListGridFixtureFaces] is not on the page",
										running("<listGridClearFilter module=\"kitchensink\" query=\"qListGridFixtureFaces\" />")));
	}

	/**
	 * A cell is captured from its column: a data table's column by its field, a Vue list grid's by its title, and a data
	 * grid's by its place in the grid.
	 */
	@Test
	void aGridsCellIsCaptured() {
		PrimeFacesAutomationContext c = facesTableShown();
		String table = id(c, "kitchensink.qListGridFixtureFacesAttributes");
		String grid = id(c, "kitchensink.qListGridFixtureVueAttributes");
		when(Integer.valueOf(selenide.countRows(anyString(), any()))).thenReturn(Integer.valueOf(3));
		when(Boolean.valueOf(selenide.isVueListGrid(grid))).thenReturn(Boolean.TRUE);
		when(selenide.vueListGridColumn(grid, "text")).thenReturn(Arrays.asList("text", "Text", Boolean.TRUE, Boolean.TRUE, Boolean.TRUE, List.of(), Boolean.FALSE));
		String header = PrimeFacesAutomationContext.clientId(facesColumn(c, "kitchensink.qListGridFixtureFacesAttributes", "text"));
		when(selenide.cellText(table, 0, header, null)).thenReturn(List.of(" faces "));
		when(selenide.cellText(grid, 1, null, "Text")).thenReturn(List.of("vue"));

		run("<captureCell " + FACES + " column=\"text\" row=\"0\" variable=\"faces\" />" +
				"<captureCell " + VUE + " column=\"text\" row=\"1\" variable=\"vue\" />");
		PrimeFacesAutomationContext k = edit("KitchenSink");
		String inline = id(k, "inlineGrid");
		List<UIComponent> inlineComponents = k.getFacesComponents("inlineGrid");
		assertTrue(inlineComponents != null);
		UIComponent inlineTable = descendant(inlineComponents.get(0), DataTable.class);
		assertTrue(inlineTable != null);
		// date is the inline grid's sixth column
		String dateHeader = PrimeFacesAutomationContext.clientId(inlineTable.getChildren().get(5));
		when(selenide.cellText(inline, 1, dateHeader, null)).thenReturn(List.of("01-Jan-2026")).thenReturn(Arrays.asList(null, "no such cell"));
		run("<captureCell binding=\"inlineGrid\" column=\"date\" row=\"1\" variable=\"date\" />");

		assertAll(() -> assertEquals("faces", executor.getVariable("faces")),
					() -> assertEquals("vue", executor.getVariable("vue")),
					() -> assertEquals("01-Jan-2026", executor.getVariable("date")),
					() -> assertMessage(DomainException.class, "<captureCell /> could not read column [date] of row 1 of grid [inlineGrid]: no such cell",
										running("<captureCell binding=\"inlineGrid\" column=\"date\" row=\"1\" variable=\"date\" />")),
					() -> assertMessage(MetaDataException.class, "<captureCell /> column [nothing] is not a column of data grid [inlineGrid]: its columns are [constantEnum, constantDomain, variantDomain, dynamicDomain, booleanFlag, date, colour, decimal5]",
										running("<captureCell binding=\"inlineGrid\" column=\"nothing\" row=\"1\" variable=\"date\" />")),
					() -> assertMessage(MetaDataException.class, "<captureCell /> [text] is not a data grid",
										running("<captureCell binding=\"text\" column=\"text\" row=\"1\" variable=\"date\" />")),
					() -> assertMessage(MetaDataException.class, "<captureCell /> grid [nothing] is not on the view",
										running("<captureCell binding=\"nothing\" column=\"text\" row=\"1\" variable=\"date\" />")));
		when(Integer.valueOf(selenide.countRows(anyString(), any()))).thenReturn(Integer.valueOf(-1));
		assertMessage(DomainException.class, "<captureCell /> grid [inlineGrid] is not on the page",
						running("<captureCell binding=\"inlineGrid\" column=\"date\" row=\"1\" variable=\"date\" />"));
	}

	/**
	 * Test data is entered into the view's widgets from a fixture: the SAIL fixture, or one named.
	 */
	@Test
	void testDataIsEnteredFromAFixture() {
		// every gesture succeeds
		selenide = mock(PrimeFacesSelenide.class, invocation -> boolean.class.equals(invocation.getMethod().getReturnType()) ?
																	Boolean.TRUE :
																	Answers.RETURNS_DEFAULTS.answer(invocation));
		executor = new TestExecutor(selenide);
		executor.useSettings(SailSettings.resolve(SailSettings.Environment.none(), List.of()));
		executor.start(XMLMetaData.unmarshalSAILString(String.format(AUTOMATION, "<comment>start</comment>")));
		PrimeFacesAutomationContext c = edit("ListAttributes");
		String text = id(c, "text");

		run("<testDataEnter /><testDataEnter fixture=\"sail\" />");

		verify(selenide, times(2)).text(argThat(command -> text.equals(command.id())));
	}

	// navigation

	/**
	 * Navigating waits for the page's response; PrimeFaces has no tree or calendar page.
	 */
	@Test
	void navigatingWaitsForThePage() {
		when(Boolean.valueOf(selenide.followLinkContaining("Open", false))).thenReturn(Boolean.TRUE);

		run("<navigateList module=\"kitchensink\" document=\"LookupDescription\" />" +
				"<navigateEdit module=\"kitchensink\" document=\"KitchenSink\" />" +
				"<navigateMap module=\"kitchensink\" document=\"ListAttributes\" geometryBinding=\"geometry\" />" +
				"<navigateLink text=\"Open\" />");

		assertAll(() -> verify(selenide, times(4)).waitForAjaxResponse(),
					() -> assertMessage(UnsupportedOperationException.class, "<navigateTree /> is not available in PrimeFaces",
										running("<navigateTree module=\"kitchensink\" document=\"LookupDescription\" />")),
					() -> assertMessage(UnsupportedOperationException.class, "<navigateCalendar /> is not available in PrimeFaces",
										running("<navigateCalendar module=\"kitchensink\" document=\"LookupDescription\" />")));
	}

	/**
	 * A link that no displayed link's text contains (or, when exact, equals) fails, listing the page's links.
	 */
	@Test
	void aLinkThatIsNotThereFailsListingTheLinks() {
		edit("KitchenSink");
		when(selenide.linkTexts()).thenReturn(List.of("Home", "Help"));
		assertAll(() -> assertMessage(DomainException.class, "<navigateLink text=\"Away\" /> found no displayed link containing it: the page's links are [Home, Help]",
										running("<navigateLink text=\"Away\" />")),
					() -> assertMessage(DomainException.class, "<navigateLink text=\"Away\" exact=\"true\" /> found no displayed link with exactly that text for it",
										running("<navigateLink text=\"Away\" exact=\"true\" />")),
					() -> assertMessage(DomainException.class, "<navigateLink text=\"Away\" window=\"new\" /> found no displayed link containing it",
										running("<navigateLink text=\"Away\" window=\"new\" />")),
					() -> assertMessage(DomainException.class, "<navigateLink text=\"Away\" exact=\"true\" window=\"new\" /> found no displayed link with exactly",
										running("<navigateLink text=\"Away\" exact=\"true\" window=\"new\" />")));
	}

	/**
	 * A tab is clicked by its path; a tab the page does not have, or the view does not have, fails.
	 */
	@Test
	void aTabIsSelectedByItsPath() {
		PrimeFacesAutomationContext c = edit("KitchenSink");
		String tab = id(c, "Widgets Tab");
		when(Boolean.valueOf(selenide.tab(new PrimeFacesTabCommand(tab)))).thenReturn(Boolean.TRUE, Boolean.FALSE);

		run("<tabSelect path=\"Widgets\" />");

		assertAll(() -> verify(selenide).tab(new PrimeFacesTabCommand(tab)),
					() -> assertMessage(DomainException.class, "Tab not selected", running("<tabSelect path=\"Widgets\" />")),
					() -> assertMessage(MetaDataException.class, "<tabSelect /> with path [Nothing] is not valid or is not on the view",
										running("<tabSelect path=\"Nothing\" />")));
	}

	/**
	 * A menu item is clicked through the menu and opens its view's context: an edit view's, a list's, or none for a link;
	 * a tree or calendar item cannot be shown, and an item not in the menu or the module fails.
	 */
	@Test
	void aMenuItemOpensItsView() {
		when(Boolean.valueOf(selenide.menu(anyString(), any(), any(), eq(true)))).thenReturn(Boolean.TRUE);

		run("<navigateMenu module=\"kitchensink\" item=\"Kitchen Sink\" />");
		PrimeFacesAutomationContext edited = executor.context();
		run("<navigateMenu module=\"kitchensink\" item=\"List\" />");
		PrimeFacesAutomationContext listed = executor.context();
		run("<navigateMenu module=\"kitchensink\" item=\"Calendar\" />");

		assertAll(() -> assertEquals("KitchenSink", edited.getDocumentName()),
					() -> assertNotSame(edited, listed),
					() -> assertEquals("kitchensink", listed.getModuleName()),
					() -> assertSame(listed, executor.context()),
					() -> assertNull(executor.context().getDocumentName()),
					() -> assertMessage(UnsupportedOperationException.class, "<navigateMenu /> item Condition Node Tree is a tree, which PrimeFaces cannot show",
										running("<navigateMenu module=\"kitchensink\" item=\"Condition Node Tree\" />")),
					() -> assertMessage(UnsupportedOperationException.class, "is a calendar, which PrimeFaces cannot show",
										running("<navigateMenu module=\"kitchensink\" item=\"List Attribute Calendar\" />")),
					() -> assertMessage(MetaDataException.class, "<navigateMenu /> module kitchensink has no menu item Nothing",
										running("<navigateMenu module=\"kitchensink\" item=\"Nothing\" />")));
		when(Boolean.valueOf(selenide.menu(anyString(), any(), any(), eq(true)))).thenReturn(Boolean.FALSE);
		assertMessage(DomainException.class, "is not in the menu", running("<navigateMenu module=\"kitchensink\" item=\"Kitchen Sink\" />"));
	}

	/**
	 * A menu item is tested for being in the menu, or not; an item the module does not have fails; under None nothing is
	 * read.
	 */
	@Test
	void aMenuItemIsTestedInTheMenu() {
		when(Boolean.valueOf(selenide.menu(anyString(), any(), eq("Kitchen Sink"), eq(false)))).thenReturn(Boolean.TRUE);

		run("<testMenu module=\"kitchensink\" item=\"Kitchen Sink\" />" +
				"<testMenu module=\"kitchensink\" item=\"List\" present=\"false\" />");

		assertAll(() -> assertMessage(AssertionError.class, "not to show but it does",
										running("<testMenu module=\"kitchensink\" item=\"Kitchen Sink\" present=\"false\" />")),
					() -> assertMessage(MetaDataException.class, "<testMenu /> module kitchensink has no menu item Nothing",
										running("<testMenu module=\"kitchensink\" item=\"Nothing\" />")));
		executor.useSettings(SailSettings.resolve(SailSettings.Environment.none(), List.of(SailSettings.code().testStrategy(TestStrategy.None).layer())));
		run("<testMenu module=\"kitchensink\" item=\"Nothing\" />");
	}

	/**
	 * Switch mode leaves PrimeFaces showing, switching from SmartClient when it shows; SmartClient still showing fails,
	 * and switching to SmartClient is not PrimeFaces' job.
	 */
	@Test
	void switchModeShowsPrimeFaces() {
		when(Boolean.valueOf(selenide.smartClientShowing())).thenReturn(Boolean.FALSE, Boolean.TRUE, Boolean.FALSE, Boolean.TRUE, Boolean.TRUE);

		run("<switchMode /><switchMode />");

		assertAll(() -> verify(selenide).switchFromSmartClient(),
					() -> assertMessage(DomainException.class, "<switchMode /> chose Switch Mode but SmartClient is still showing", running("<switchMode />")));
		executor.start(XMLMetaData.unmarshalSAILString(String.format(AUTOMATION, "<comment>start</comment>").replace("uxui=\"tablet\"", "uxui=\"desktop\"")));
		assertMessage(UnsupportedOperationException.class, "is the SmartClient executor's job", running("<switchMode />"));
	}

	/**
	 * Scripts and calls run through the page, which then waits for what they started.
	 */
	@Test
	void scriptsAndCallsRunThroughThePage() {
		run("<execute>return 1;</execute><executeAsync>return Promise.resolve(1);</executeAsync><call className=\"sail.NoSuchCall\" />");

		verify(selenide, times(3)).runScript(any());
	}

	// captures

	/**
	 * A widget's value is captured as it shows it: an input's text, a combo's label, a list membership's members; a widget
	 * that is not shown is passed over.
	 */
	@Test
	void aWidgetsValueIsCaptured() {
		PrimeFacesAutomationContext c = edit("KitchenSink");
		when(selenide.widgetState(anyString())).thenReturn(Arrays.asList(Boolean.TRUE, Boolean.TRUE));
		when(selenide.widgetState(id(c, "booleanFlag"))).thenReturn(Arrays.asList(Boolean.FALSE, Boolean.FALSE));
		when(selenide.inputValue(id(c, "text"))).thenReturn(" Hello ");
		when(selenide.selectOneValues(id(c, "combo"))).thenReturn(List.of("2", "two", "Two"));
		when(selenide.inputValue(id(c, "booleanFlag", 1) + "_input")).thenReturn("1");
		when(selenide.checkboxValue(id(c, "booleanFlag", 1))).thenReturn(Boolean.FALSE);

		run("<captureValue binding=\"text\" variable=\"text\" />" +
				"<captureValue binding=\"combo\" variable=\"combo\" />" +
				"<captureValue binding=\"booleanFlag\" variable=\"flag\" />");
		PrimeFacesAutomationContext o = edit("OrderedGridFixture");
		when(selenide.pickListMembers(id(o, "members"))).thenReturn(List.of("Alpha", "Beta"));
		run("<captureValue binding=\"members\" variable=\"members\" />");

		assertAll(() -> assertEquals("Hello", executor.getVariable("text")),
					() -> assertEquals("Two", executor.getVariable("combo")),
					() -> assertEquals("false", executor.getVariable("flag")),
					() -> assertEquals("Alpha|Beta", executor.getVariable("members")));
	}

	/**
	 * Capturing a value fails when no widget for the binding is shown, or the view has none.
	 */
	@Test
	void capturingAValueFailsWithTheReason() {
		PrimeFacesAutomationContext c = edit("OrderedGridFixture");
		when(selenide.widgetState(anyString())).thenReturn(Arrays.asList(Boolean.TRUE, Boolean.TRUE));
		when(selenide.widgetState(id(c, "name"))).thenReturn(Arrays.asList(Boolean.FALSE, Boolean.FALSE));
		// a list membership that is not on the page
		when(selenide.pickListMembers(id(c, "members"))).thenReturn(null);
		assertAll(() -> assertMessage(DomainException.class, "<captureValue /> with binding [members] has no widget shown on the page",
										running("<captureValue binding=\"members\" variable=\"v\" />")),
					() -> assertMessage(DomainException.class, "<captureValue /> with binding [name] has no widget shown on the page",
										running("<captureValue binding=\"name\" variable=\"v\" />")),
					() -> assertMessage(MetaDataException.class, "<captureValue /> with binding [nothing] is not supported or is not on the view",
										running("<captureValue binding=\"nothing\" variable=\"v\" />")));
	}

	// tests

	/**
	 * A message of a type, or of any type, containing the text passes; one that no message contains fails; under None
	 * nothing is read.
	 */
	@Test
	void aMessageIsTestedForItsText() {
		when(selenide.messagesOfType("error")).thenReturn(List.of("A bad thing"));
		when(selenide.messagesOfType(null)).thenReturn(List.of("A good " + executor.getRunToken() + " thing"));
		when(selenide.describeMessages()).thenReturn("the messages");

		run("<testMessage type=\"error\" contains=\"bad\" /><testMessage contains=\"good {run}\" />");

		assertAll(() -> assertMessage(AssertionError.class, "expected an error message containing 'good' but found: the messages",
										running("<testMessage type=\"error\" contains=\"good\" />")),
					() -> assertMessage(AssertionError.class, "expected a message containing 'ugly' but found: the messages",
										running("<testMessage contains=\"ugly\" />")));
		executor.useSettings(SailSettings.resolve(SailSettings.Environment.none(), List.of(SailSettings.code().testStrategy(TestStrategy.None).layer())));
		run("<testMessage contains=\"ugly\" />");
		verify(selenide, times(4)).waitForAjaxResponse();
	}

	/**
	 * A grid's rows are counted (those containing the text, if given) and checked against the bounds.
	 */
	@Test
	void aGridsRowsAreCounted() {
		PrimeFacesAutomationContext c = edit("KitchenSink");
		String grid = id(c, "containerGrid");
		when(Integer.valueOf(selenide.countRows(grid, null))).thenReturn(Integer.valueOf(2));
		when(Integer.valueOf(selenide.countRows(grid, "x " + executor.getRunToken()))).thenReturn(Integer.valueOf(1));

		run("<testGridRows binding=\"containerGrid\" minRows=\"1\" maxRows=\"3\" />" +
				"<testGridRows binding=\"containerGrid\" rowContaining=\"x {run}\" minRows=\"1\" maxRows=\"1\" />");

		assertAll(() -> assertMessage(AssertionError.class, "expected grid [containerGrid] to have 3 or more rows but it has 2",
										running("<testGridRows binding=\"containerGrid\" minRows=\"3\" />")),
					() -> assertMessage(MetaDataException.class, "<testGridRows /> grid [nothing] is not on the view",
										running("<testGridRows binding=\"nothing\" />")));
		when(Integer.valueOf(selenide.countRows(grid, null))).thenReturn(Integer.valueOf(-1));
		assertMessage(DomainException.class, "<testGridRows /> grid [containerGrid] is not on the page", running("<testGridRows binding=\"containerGrid\" />"));
	}

	/**
	 * With a timeout, a grid whose rows are out of bounds is reloaded and recounted until they hold or the time is up,
	 * under None too (a script waits for a job), when nothing is checked.
	 */
	@Test
	void aGridsRowsAreRecountedUntilTheyHold() {
		PrimeFacesAutomationContext c = edit("KitchenSink");
		String grid = id(c, "containerGrid");
		// the grid has no rows until it is reloaded the second time
		when(Integer.valueOf(selenide.countRows(grid, null))).thenReturn(Integer.valueOf(0), Integer.valueOf(0), Integer.valueOf(0),
																				Integer.valueOf(1), Integer.valueOf(1));
		doAnswer(invocation -> {
			Function<WebDriver, Object> condition = invocation.getArgument(2);
			Object result = condition.apply(null);
			return (result == null) ? condition.apply(null) : result;
		}).when(selenide).waitFor(eq(Duration.ofMillis(5000)), eq(Duration.ofSeconds(1)), any());

		run("<testGridRows binding=\"containerGrid\" minRows=\"1\" timeoutMillis=\"5000\" />");

		verify(selenide, times(2)).refreshGrid(grid);
		when(Integer.valueOf(selenide.countRows(grid, null))).thenReturn(Integer.valueOf(0));
		doAnswer(invocation -> {
			throw new TimeoutException("waited");
		}).when(selenide).waitFor(eq(Duration.ofMillis(10)), eq(Duration.ofSeconds(1)), any());
		assertMessage(AssertionError.class, "expected grid [containerGrid] to have 1 or more rows but it has 0",
						running("<testGridRows binding=\"containerGrid\" minRows=\"1\" timeoutMillis=\"10\" />"));
		executor.useSettings(SailSettings.resolve(SailSettings.Environment.none(), List.of(SailSettings.code().testStrategy(TestStrategy.None).layer())));
		run("<testGridRows binding=\"containerGrid\" minRows=\"1\" timeoutMillis=\"10\" /><testGridRows binding=\"nothing\" />");
		verify(selenide, times(2)).waitFor(eq(Duration.ofMillis(10)), eq(Duration.ofSeconds(1)), any());
	}

	/**
	 * A widget or tab is tested for being shown and enabled: shown when any of its components is; an action the view has
	 * but renders no button for is not shown.
	 */
	@Test
	void aWidgetIsTestedForBeingShownAndEnabled() {
		PrimeFacesAutomationContext c = edit("KitchenSink");
		when(selenide.widgetState(anyString())).thenReturn(Arrays.asList(Boolean.FALSE, Boolean.FALSE));
		when(selenide.widgetState(id(c, "booleanFlag", 1))).thenReturn(Arrays.asList(Boolean.TRUE, Boolean.FALSE));
		when(selenide.widgetState(id(c, "text"))).thenReturn(Arrays.asList(Boolean.TRUE, Boolean.TRUE));
		when(selenide.tabState(id(c, "Widgets Tab"))).thenReturn(Arrays.asList(Boolean.TRUE, Boolean.TRUE));

		run("<testWidget binding=\"text\" visible=\"true\" enabled=\"true\" />" +
				"<testWidget binding=\"booleanFlag\" enabled=\"false\" />" +
				"<testWidget binding=\"memo\" visible=\"false\" />" +
				"<testWidget tab=\"Widgets\" visible=\"true\" />");

		assertAll(() -> assertMessage(AssertionError.class, "expected [text] to be shown and disabled but it is enabled",
										running("<testWidget binding=\"text\" enabled=\"false\" />")),
					() -> assertMessage(AssertionError.class, "expected [memo] to be shown but it is not shown",
										running("<testWidget binding=\"memo\" visible=\"true\" />")),
					() -> assertMessage(MetaDataException.class, "<testWidget /> [Nothing] is not in the view",
										running("<testWidget action=\"Nothing\" visible=\"false\" />")),
					() -> assertMessage(MetaDataException.class, "<testWidget /> [Nothing] is not in the view",
										running("<testWidget action=\"Nothing\" visible=\"true\" />")));
		edit("VueListGridFixture");
		// the view's Count Selection action is not in its action panel, and has no button
		run("<testWidget action=\"CountSelection\" visible=\"false\" />");
		executor.useSettings(SailSettings.resolve(SailSettings.Environment.none(), List.of(SailSettings.code().testStrategy(TestStrategy.None).layer())));
		run("<testWidget binding=\"nothing\" />");
	}

	// uploads

	/**
	 * A file is uploaded into a content widget, which must then hold content, or through an upload action; no error may
	 * show.
	 */
	@Test
	void aFileIsUploaded() {
		PrimeFacesAutomationContext c = edit("UploadFixture");
		String content = id(c, "contentLinkNone");
		WebElement trigger = mock(WebElement.class);
		when(selenide.contentUploadTrigger(content)).thenReturn(trigger);
		when(Boolean.valueOf(selenide.upload(eq(trigger), any(java.io.File.class)))).thenReturn(Boolean.TRUE);
		when(selenide.contentValue(content)).thenReturn("content-id", "");
		when(Boolean.valueOf(selenide.upload(eq(id(c, "UploadGeneric")), any(java.io.File.class)))).thenReturn(Boolean.TRUE);

		run("<upload binding=\"contentLinkNone\" file=\"sail/files/sail-upload.txt\" />" +
				"<upload action=\"UploadGeneric\" file=\"sail/files/sail-upload.txt\" />");

		assertAll(() -> verify(selenide).upload(eq(trigger), any(java.io.File.class)),
					() -> verify(selenide).upload(eq(id(c, "UploadGeneric")), any(java.io.File.class)),
					() -> assertMessage(DomainException.class, "<upload /> to [contentLinkNone] finished but the widget holds no content",
										running("<upload binding=\"contentLinkNone\" file=\"sail/files/sail-upload.txt\" />")),
					() -> assertMessage(MetaDataException.class, "<upload /> file sail/files/nothing.txt is not on the test classpath",
										running("<upload binding=\"contentLinkNone\" file=\"sail/files/nothing.txt\" />")),
					() -> assertMessage(MetaDataException.class, "<upload /> with binding [nothing] is not on the view",
										running("<upload binding=\"nothing\" file=\"sail/files/sail-upload.txt\" />")),
					() -> assertMessage(MetaDataException.class, "<upload /> with action [Nothing] is not on the view",
										running("<upload action=\"Nothing\" file=\"sail/files/sail-upload.txt\" />")));
		when(selenide.contentUploadTrigger(content)).thenReturn(null);
		assertMessage(DomainException.class, "<upload /> to [contentLinkNone]: no displayed, enabled widget to upload with",
						running("<upload binding=\"contentLinkNone\" file=\"sail/files/sail-upload.txt\" />"));
	}

	/**
	 * A file the application may refuse is uploaded through the widget's or action's trigger.
	 */
	@Test
	void aFileThatMayBeRefusedIsUploaded() {
		PrimeFacesAutomationContext c = edit("UploadFixture");
		WebElement trigger = mock(WebElement.class);
		when(selenide.uploadTrigger(id(c, "UploadGeneric"))).thenReturn(trigger);
		when(selenide.contentUploadTrigger(id(c, "contentLinkNone"))).thenReturn(trigger);
		when(selenide.uploadOrRefusal(eq(trigger), any(java.io.File.class))).thenReturn("The file is refused", (String) null);

		run("<upload action=\"UploadGeneric\" file=\"sail/files/sail-refused.txt\" testSuccess=\"false\" />" +
				"<upload binding=\"contentLinkNone\" file=\"sail/files/sail-refused.txt\" testSuccess=\"false\" />");

		assertAll(() -> verify(selenide, times(2)).uploadOrRefusal(eq(trigger), any(java.io.File.class)),
					() -> assertMessage(DomainException.class, "<upload /> to [contentImageNone]: no displayed, enabled widget to upload with",
										running("<upload binding=\"contentImageNone\" file=\"sail/files/sail-refused.txt\" testSuccess=\"false\" />")),
					() -> assertMessage(MetaDataException.class, "<upload /> with action [Nothing] is not on the view",
										running("<upload action=\"Nothing\" file=\"sail/files/sail-refused.txt\" testSuccess=\"false\" />")),
					() -> assertMessage(MetaDataException.class, "<upload /> with binding [nothing] is not on the view",
										running("<upload binding=\"nothing\" file=\"sail/files/sail-refused.txt\" testSuccess=\"false\" />")));
	}

	/**
	 * An upload fails when the widget's upload does not finish, or the widget then holds no content.
	 */
	@Test
	void anUploadThatDoesNotFinishFails() {
		PrimeFacesAutomationContext c = edit("UploadFixture");
		String content = id(c, "contentLinkNone");
		WebElement trigger = mock(WebElement.class);
		when(selenide.contentUploadTrigger(content)).thenReturn(trigger);
		when(Boolean.valueOf(selenide.upload(eq(trigger), any(java.io.File.class)))).thenReturn(Boolean.FALSE, Boolean.TRUE);
		when(selenide.contentValue(content)).thenReturn(null);
		assertAll(() -> assertMessage(DomainException.class, "<upload /> to [contentLinkNone]: no displayed, enabled widget to upload with",
										running("<upload binding=\"contentLinkNone\" file=\"sail/files/sail-upload.txt\" />")),
					() -> assertMessage(DomainException.class, "<upload /> to [contentLinkNone] finished but the widget holds no content",
										running("<upload binding=\"contentLinkNone\" file=\"sail/files/sail-upload.txt\" />")));
	}

	// more of each step's ways

	/**
	 * Data entry reaches the check box and password widgets; a blank value chosen by code is entered as a blank, as there
	 * is no option to choose.
	 */
	@Test
	void dataEnterReachesTheOtherWidgets() {
		PrimeFacesAutomationContext v = edit("VueListGridFixture");
		when(Boolean.valueOf(selenide.checkbox(any()))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.text(any()))).thenReturn(Boolean.TRUE);
		run("<dataEnter binding=\"disableAdd\" value=\"true\" />");
		PrimeFacesAutomationContext c = edit("ConditionsFixture");
		run("<dataEnter binding=\"password1\" value=\"secret\" /><dataEnter binding=\"password1\" value=\"\" match=\"code\" />");

		assertAll(() -> verify(selenide).checkbox(new PrimeFacesCheckboxCommand(id(v, "disableAdd"), Boolean.TRUE)),
					() -> verify(selenide).text(new PrimeFacesTextCommand(id(c, "password1"), "secret", false)),
					() -> verify(selenide).text(new PrimeFacesTextCommand(id(c, "password1"), null, false)));
	}

	/**
	 * In an inline row, a binding that is not one of the grid's columns addresses the view's widget; a step run within
	 * another (not a top-level step) in a new view addresses that view's widgets.
	 */
	@Test
	void anInlineRowAddressesOnlyItsOwnColumnsAndView() {
		PrimeFacesAutomationContext c = edit("KitchenSink");
		String grid = id(c, "inlineGrid");
		when(Boolean.valueOf(selenide.dataGridButton(any()))).thenReturn(Boolean.TRUE);
		when(Integer.valueOf(selenide.countRows(grid, null))).thenReturn(Integer.valueOf(1));
		when(Boolean.valueOf(selenide.text(any()))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.typeOver(anyString(), any()))).thenReturn(Boolean.TRUE);

		run("<dataGridNew binding=\"inlineGrid\" /><dataEnter binding=\"text\" value=\"view\" />");
		// nested steps: no new top-level step ends the row
		for (Step step : steps("<pushEditContext module=\"kitchensink\" document=\"KitchenSink\" /><dataEnter binding=\"date\" value=\"01-Jan-2026\" />")) {
			step.execute(executor);
		}

		assertAll(() -> verify(selenide).text(new PrimeFacesTextCommand(id(c, "text"), "view", false)),
					() -> verify(selenide).typeOver(id(c, "date") + "_input", "01-Jan-2026"));
	}

	/**
	 * Each other widget's value is read as its kind shows it: a spinner's and a lookup description's input, a single check
	 * box; a blank value expects an empty one; an unordered membership's members in any order.
	 */
	@Test
	void testValueReadsTheOtherWidgets() {
		PrimeFacesAutomationContext c = edit("KitchenSink");
		when(selenide.inputValue(id(c, "spinner") + "_input")).thenReturn("5");
		when(selenide.inputValue(id(c, "lookupDescription") + "_input")).thenReturn("Alpha");
		when(selenide.inputValue(id(c, "text"))).thenReturn("");
		run("<testValue binding=\"spinner\" value=\"5\" />" +
				"<testValue binding=\"lookupDescription\" value=\"Alpha\" />" +
				"<testValue binding=\"text\" value=\"\" />");
		PrimeFacesAutomationContext v = edit("VueListGridFixture");
		when(selenide.inputValue(id(v, "disableAdd") + "_input")).thenReturn("on");
		when(selenide.checkboxValue(id(v, "disableAdd"))).thenReturn(Boolean.TRUE);
		run("<testValue binding=\"disableAdd\" value=\"true\" />");
		PrimeFacesAutomationContext f = edit("ConditionsFixture");
		when(selenide.pickListMembers(id(f, "listMembership1"))).thenReturn(List.of("Beta", "Alpha"));
		run("<testValue binding=\"listMembership1\" value=\"Alpha|Beta\" />");

		assertAll(() -> verify(selenide).checkboxValue(id(v, "disableAdd")),
					() -> assertMessage(AssertionError.class, "expected [listMembership1] members to be [Alpha, Gamma] but they are [Beta, Alpha]",
										running("<testValue binding=\"listMembership1\" value=\"Alpha|Gamma\" />")));
	}

	/**
	 * A widget whose kind's value cannot be read (a combo, radio, rich text editor or membership not on the page) has no
	 * value to test.
	 */
	@Test
	void testValueFailsWhenTheWidgetsValueCannotBeRead() {
		PrimeFacesAutomationContext c = edit("KitchenSink");
		when(selenide.selectOneValues(id(c, "combo"))).thenReturn(null);
		when(selenide.radioValues(id(c, "radio"))).thenReturn(null);
		when(selenide.textEditorValues(anyString())).thenReturn(null);
		assertAll(() -> assertMessage(DomainException.class, "<testValue /> with binding [combo] has no widget on the page",
										running("<testValue binding=\"combo\" value=\"1\" />")),
					() -> assertMessage(DomainException.class, "<testValue /> with binding [radio] has no widget on the page",
										running("<testValue binding=\"radio\" value=\"1\" />")),
					() -> assertMessage(DomainException.class, "<testValue /> with binding [markup] has no widget on the page",
										running("<testValue binding=\"markup\" value=\"x\" />")));
		PrimeFacesAutomationContext o = edit("OrderedGridFixture");
		when(selenide.pickListMembers(id(o, "members"))).thenReturn(null);
		assertMessage(DomainException.class, "<testValue /> with binding [members] has no widget on the page",
						running("<testValue binding=\"members\" value=\"Alpha\" />"));
	}

	/**
	 * A radio's value is captured as its option's label.
	 */
	@Test
	void aRadiosValueIsCapturedAsItsLabel() {
		PrimeFacesAutomationContext c = edit("KitchenSink");
		when(selenide.widgetState(anyString())).thenReturn(Arrays.asList(Boolean.TRUE, Boolean.TRUE));
		when(selenide.radioValues(id(c, "radio"))).thenReturn(List.of("1", "one", "One"));

		run("<captureValue binding=\"radio\" variable=\"radio\" />");

		assertEquals("One", executor.getVariable("radio"));
	}

	/**
	 * A button whose page label is blank is not checked; a declined OK, save or delete leaves the view as it was.
	 */
	@Test
	void aDeclinedOkOrSaveLeavesTheView() {
		clickable();
		PrimeFacesAutomationContext c = edit("ListGridFixture");
		ViewType viewType = c.getViewType();
		when(selenide.label(anyString())).thenReturn("");
		when(Boolean.valueOf(selenide.wasDeclined())).thenReturn(Boolean.TRUE);

		run("<ok /><save createView=\"true\" /><delete />");

		assertAll(() -> assertSame(c, executor.context()),
					() -> assertEquals(viewType, c.getViewType()),
					() -> verify(selenide).redirectButton(id(c, "OK"), (Boolean) null),
					() -> verify(selenide).redirectButton(id(c, "Delete"), (Boolean) null));
	}

	/**
	 * A lookup description searched with no text opens its drop down; with two lookups for a binding the first that takes
	 * the gesture is used.
	 */
	@Test
	void aLookupDescriptionWithNoSearchOrTwoLookups() {
		PrimeFacesAutomationContext c = edit("KitchenSink");
		when(Boolean.valueOf(selenide.lookupDescriptionBySearch(any()))).thenReturn(Boolean.TRUE);
		run("<lookupDescriptionAutoComplete binding=\"lookupDescription\" search=\"\" />");
		PrimeFacesAutomationContext m = edit("ModelLookupFixture");
		when(Boolean.valueOf(selenide.lookupDescriptionByRow(any()))).thenReturn(Boolean.TRUE);
		run("<lookupDescriptionPick binding=\"selection\" row=\"1\" /><lookupDescriptionAutoComplete binding=\"selection\" search=\"a\" />");

		assertAll(() -> verify(selenide).lookupDescriptionBySearch(new PrimeFacesLookupDescriptionBySearchCommand(id(c, "lookupDescription"), null)),
					() -> verify(selenide).lookupDescriptionByRow(new PrimeFacesLookupDescriptionByRowCommand(id(m, "selection", 0), 1)),
					() -> verify(selenide, never()).lookupDescriptionByRow(new PrimeFacesLookupDescriptionByRowCommand(id(m, "selection", 1), 1)),
					() -> verify(selenide, never()).lookupDescriptionBySearch(new PrimeFacesLookupDescriptionBySearchCommand(id(m, "selection", 1), "a")));
	}

	/**
	 * Data grid gestures on a binding that is not a data grid, a row before the first, and an inline grid's remove.
	 */
	@Test
	void dataGridGesturesOnOtherBindingsAndRows() {
		PrimeFacesAutomationContext c = edit("KitchenSink");
		String inline = id(c, "inlineGrid");
		when(Boolean.valueOf(selenide.dataGridButton(any()))).thenReturn(Boolean.TRUE);
		when(Integer.valueOf(selenide.countRows(inline, null))).thenReturn(Integer.valueOf(2));

		run("<dataGridRemove binding=\"inlineGrid\" row=\"0\" />");

		assertAll(() -> verify(selenide).dataGridButton(new PrimeFacesDataGridButtonCommand(inline, rowId(c, "inlineGrid.remove", 0), true)),
					() -> assertSame(c, executor.context()),
					() -> assertMessage(DomainException.class, "<dataGridEdit /> with binding [inlineGrid] has no row -1: the grid has 2 row(s)",
										running("<dataGridEdit binding=\"inlineGrid\" row=\"-1\" />")),
					() -> assertMessage(UnsupportedOperationException.class, "<dataGridEdit /> on [text] is not available in PrimeFaces",
										running("<dataGridEdit binding=\"text\" row=\"0\" />")),
					() -> assertMessage(DomainException.class, "<DataGridSelect /> with binding [text] could not be done",
										running("<dataGridSelect binding=\"text\" row=\"0\" />")),
					() -> assertMessage(MetaDataException.class, "<DataGridSelect /> with binding [nothing] is not on the view",
										running("<dataGridSelect binding=\"nothing\" row=\"0\" />")));
	}

	/**
	 * A list grid named by its model alone is the view's document's model; a key that is no query or document is the
	 * view's document's model; a Vue list grid not recognised as one has no New button, and a row that is not on the page
	 * cannot be zoomed by selection.
	 */
	@Test
	void listGridsNamedByAModelOrWithoutButtons() {
		PrimeFacesAutomationContext m = edit("ModelLookupFixture");
		when(Boolean.valueOf(selenide.isVueListGrid(anyString()))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.vueListGridZoom(anyString(), anyInt()))).thenReturn(Boolean.TRUE);
		run("<listGridZoom module=\"kitchensink\" model=\"LookupValuesModel\" row=\"0\" />");
		PrimeFacesAutomationContext byModel = executor.context();
		edit("ModelLookupFixture");
		run("<listGridZoom module=\"kitchensink\" query=\"LookupValuesModel\" row=\"0\" />");
		PrimeFacesAutomationContext byKey = executor.context();
		PrimeFacesAutomationContext l = edit("ListGridFixture");
		String vue = id(l, "kitchensink.qListGridFixtureVue");
		when(Boolean.valueOf(selenide.isVueListGrid(anyString()))).thenReturn(Boolean.FALSE);
		when(Integer.valueOf(selenide.rowContaining(vue, "gone"))).thenReturn(Integer.valueOf(-2));

		assertAll(() -> assertEquals("LookupDescription", byModel.getDocumentName()),
					() -> assertEquals("LookupDescription", byKey.getDocumentName()),
					// the grid is named by its document's model, and by the model alone
					() -> verify(selenide, times(2)).vueListGridZoom(id(m, "kitchensink.ModelLookupFixture.LookupValuesModel"), 0),
					() -> assertMessage(DomainException.class, "<ListGridNew /> on [kitchensink.qListGridFixtureVue] could not be done",
										running("<listGridNew module=\"kitchensink\" query=\"qListGridFixtureVue\" />")),
					() -> assertMessage(DomainException.class, "<ListGridZoom /> on [kitchensink.qListGridFixtureVue] could not be done",
										running("<listGridZoom module=\"kitchensink\" query=\"qListGridFixtureVue\" rowContaining=\"gone\" />")),
					() -> assertMessage(MetaDataException.class, "<ListGridSelect /> with identifier [kitchensink.qNothing] is not defined",
										running("<listGridSelect module=\"kitchensink\" query=\"qNothing\" row=\"0\" />")));
	}

	/**
	 * A Vue list grid column's match mode is the label of its filter menu's match mode for the comparison, by the column's
	 * type; a comparison the type cannot make has none.
	 */
	@Test
	@SuppressWarnings("static-method")
	void aVueMatchModeIsItsMenusLabel() {
		assertAll(() -> assertEquals("Equals", PrimeFacesInterpretedWebDriverExecutor.vueMatchMode("numeric", false, FilterOperator.equals)),
					() -> assertEquals("Not Equals", PrimeFacesInterpretedWebDriverExecutor.vueMatchMode("numeric", false, FilterOperator.notEquals)),
					() -> assertEquals("Less Than", PrimeFacesInterpretedWebDriverExecutor.vueMatchMode("numeric", false, FilterOperator.lessThan)),
					() -> assertEquals("Greater Than", PrimeFacesInterpretedWebDriverExecutor.vueMatchMode("numeric", false, FilterOperator.greaterThan)),
					() -> assertNull(PrimeFacesInterpretedWebDriverExecutor.vueMatchMode("numeric", false, FilterOperator.contains)),
					() -> assertEquals("Equals", PrimeFacesInterpretedWebDriverExecutor.vueMatchMode("enum", false, FilterOperator.equals)),
					() -> assertEquals("Not Equals", PrimeFacesInterpretedWebDriverExecutor.vueMatchMode("boolean", false, FilterOperator.notEquals)),
					() -> assertNull(PrimeFacesInterpretedWebDriverExecutor.vueMatchMode("boolean", false, FilterOperator.contains)),
					() -> assertEquals("Equals", PrimeFacesInterpretedWebDriverExecutor.vueMatchMode("date", false, FilterOperator.equals)),
					() -> assertEquals("Not Equals", PrimeFacesInterpretedWebDriverExecutor.vueMatchMode("dateTime", false, FilterOperator.notEquals)),
					() -> assertEquals("Before", PrimeFacesInterpretedWebDriverExecutor.vueMatchMode("timestamp", false, FilterOperator.lessThan)),
					() -> assertEquals("After", PrimeFacesInterpretedWebDriverExecutor.vueMatchMode("date", false, FilterOperator.greaterThan)),
					() -> assertNull(PrimeFacesInterpretedWebDriverExecutor.vueMatchMode("date", false, FilterOperator.startsWith)),
					() -> assertEquals("Equals", PrimeFacesInterpretedWebDriverExecutor.vueMatchMode("time", false, FilterOperator.equals)),
					() -> assertNull(PrimeFacesInterpretedWebDriverExecutor.vueMatchMode("time", false, FilterOperator.lessThan)),
					() -> assertNull(PrimeFacesInterpretedWebDriverExecutor.vueMatchMode("image", false, FilterOperator.equals)),
					() -> assertEquals("Contains", PrimeFacesInterpretedWebDriverExecutor.vueMatchMode("text", false, FilterOperator.contains)),
					() -> assertEquals("Starts With", PrimeFacesInterpretedWebDriverExecutor.vueMatchMode("text", false, FilterOperator.startsWith)),
					() -> assertEquals("Equals", PrimeFacesInterpretedWebDriverExecutor.vueMatchMode("text", false, FilterOperator.equals)),
					() -> assertEquals("Not Equals", PrimeFacesInterpretedWebDriverExecutor.vueMatchMode("text", false, FilterOperator.notEquals)),
					() -> assertNull(PrimeFacesInterpretedWebDriverExecutor.vueMatchMode("text", false, FilterOperator.lessThan)),
					() -> assertEquals("Contains", PrimeFacesInterpretedWebDriverExecutor.vueMatchMode("text", true, FilterOperator.contains)),
					() -> assertEquals("Not Contains", PrimeFacesInterpretedWebDriverExecutor.vueMatchMode("numeric", true, FilterOperator.notEquals)),
					() -> assertNull(PrimeFacesInterpretedWebDriverExecutor.vueMatchMode("text", true, FilterOperator.equals)));
	}

	/**
	 * A comparison a Vue list grid column's type cannot make fails, naming the comparisons the type can make; an option is
	 * found by its code when no label has the value; a value of a column whose attribute has no converter is no date.
	 */
	@Test
	void aVueListGridsFilterNamesTheComparisonsItsTypeCanMake() {
		String grid = vueGridShown();
		when(selenide.vueListGridColumn(grid, "text")).thenReturn(vueColumn("numeric", true, true, List.of(), false));
		when(selenide.vueListGridColumn(grid, "constantEnum")).thenReturn(vueColumn("enum", true, true, List.of(List.of("a", "X"), List.of("a", "Y")), false));
		when(selenide.vueListGridColumn(grid, "booleanFlag")).thenReturn(vueColumn("boolean", true, true, List.of(), false));
		when(selenide.vueListGridColumn(grid, "time")).thenReturn(vueColumn("time", true, true, List.of(), false));
		when(selenide.vueListGridColumn(grid, "date")).thenReturn(vueColumn("date", true, true, List.of(), false));
		when(selenide.vueListGridColumn(grid, "constantDomain")).thenReturn(vueColumn("date", true, true, List.of(), false));
		assertAll(() -> assertMessage(UnsupportedOperationException.class, "a numeric column filters with equals, notEquals, lessThan or greaterThan",
										running("<listGridFilter " + VUE + " column=\"text\" operator=\"contains\" value=\"1\" />")),
					() -> assertMessage(UnsupportedOperationException.class, "an enum or boolean column filters with equals or notEquals",
										running("<listGridFilter " + VUE + " column=\"booleanFlag\" operator=\"lessThan\" value=\"true\" />")),
					() -> assertMessage(UnsupportedOperationException.class, "a time column filters with equals",
										running("<listGridFilter " + VUE + " column=\"time\" operator=\"greaterThan\" value=\"10:00\" />")),
					() -> assertMessage(UnsupportedOperationException.class, "a date, date time or timestamp column filters with equals, notEquals, lessThan or greaterThan",
										running("<listGridFilter " + VUE + " column=\"date\" operator=\"contains\" value=\"x\" />")),
					() -> assertMessage(DomainException.class, "<listGridFilter /> column [constantEnum] has more than one option with the code 'a': its options are a=X, a=Y",
										running("<listGridFilter " + VUE + " column=\"constantEnum\" operator=\"equals\" value=\"a\" />")),
					() -> assertMessage(MetaDataException.class, "<listGridFilter /> value '01-Jan-2026' for column [constantDomain] is not a date in the format its attribute shows",
										running("<listGridFilter " + VUE + " column=\"constantDomain\" operator=\"equals\" value=\"01-Jan-2026\" />")));
	}

	/**
	 * A data table that is not displayed is not the list grid; a cell of a row that is not on the page, or that the page
	 * does not answer for, cannot be captured.
	 */
	@Test
	void aGridThatIsNotShownCannotBeFilteredOrCaptured() {
		PrimeFacesAutomationContext k = edit("KitchenSink");
		String inline = id(k, "inlineGrid");
		when(Integer.valueOf(selenide.countRows(inline, null))).thenReturn(Integer.valueOf(2));
		when(Integer.valueOf(selenide.rowContaining(inline, "gone"))).thenReturn(Integer.valueOf(-2));
		when(selenide.cellText(eq(inline), eq(0), anyString(), isNull())).thenReturn(List.of());
		assertAll(() -> assertMessage(DomainException.class, "<captureCell /> grid [inlineGrid] is not on the page",
										running("<captureCell binding=\"inlineGrid\" column=\"date\" rowContaining=\"gone\" variable=\"v\" />")),
					() -> assertMessage(DomainException.class, "<captureCell /> could not read column [date] of row 0 of grid [inlineGrid]: ",
										running("<captureCell binding=\"inlineGrid\" column=\"date\" row=\"0\" variable=\"v\" />")));
		PrimeFacesAutomationContext c = edit("ListGridFixture");
		WebElement hidden = mock(WebElement.class);
		when(selenide.elementById(id(c, "kitchensink.qListGridFixtureFacesAttributes"))).thenReturn(hidden);
		assertMessage(DomainException.class, "<listGridClearFilter /> list grid [kitchensink.qListGridFixtureFacesAttributes] is not on the page",
						running("<listGridClearFilter " + FACES + " />"));
	}

	/**
	 * An ordered data grid's column is found after its drag handle column.
	 */
	@Test
	void anOrderedGridsCellIsFoundAfterItsDragHandle() {
		PrimeFacesAutomationContext c = edit("KitchenSink");
		String grid = id(c, "orderedGrid");
		List<UIComponent> components = c.getFacesComponents("orderedGrid");
		assertTrue(components != null);
		UIComponent table = descendant(components.get(0), DataTable.class);
		assertTrue(table != null);
		// colour is the grid's second column, after the drag handle
		String header = PrimeFacesAutomationContext.clientId(table.getChildren().get(2));
		when(Integer.valueOf(selenide.countRows(grid, null))).thenReturn(Integer.valueOf(1));
		when(selenide.cellText(grid, 0, header, null)).thenReturn(List.of("#FF0000"));

		run("<captureCell binding=\"orderedGrid\" column=\"colour\" row=\"0\" variable=\"colour\" />");

		assertEquals("#FF0000", executor.getVariable("colour"));
	}

	/**
	 * A grid whose rows already hold is not reloaded, even with a timeout.
	 */
	@Test
	void aGridWhoseRowsHoldIsNotReloaded() {
		PrimeFacesAutomationContext c = edit("KitchenSink");
		String grid = id(c, "containerGrid");
		when(Integer.valueOf(selenide.countRows(grid, null))).thenReturn(Integer.valueOf(2));

		run("<testGridRows binding=\"containerGrid\" minRows=\"1\" timeoutMillis=\"5000\" />");

		verify(selenide, never()).refreshGrid(grid);
	}

	/**
	 * After a link, the context has no view, so it has no actions; a module is tested in the menu by itself.
	 */
	@Test
	void aModuleIsTestedInTheMenuAndALinkLeavesNoView() {
		edit("KitchenSink");
		when(Boolean.valueOf(selenide.followLinkContaining("Open", false))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.menu(anyString(), any(), isNull(), eq(false)))).thenReturn(Boolean.TRUE);

		run("<navigateLink text=\"Open\" /><testMenu module=\"kitchensink\" />");

		assertAll(() -> assertNull(executor.context().getDocumentName()),
					() -> assertMessage(MetaDataException.class, "<testWidget /> [Nothing] is not in the view",
										running("<testWidget action=\"Nothing\" visible=\"false\" />")));
	}

	/**
	 * A link item with no context open leaves none; a map item opens its list's context.
	 */
	@Test
	void aMenusMapAndLinkItemsOpenTheirContexts() {
		when(Boolean.valueOf(selenide.menu(anyString(), any(), any(), eq(true)))).thenReturn(Boolean.TRUE);

		run("<navigateMenu module=\"kitchensink\" item=\"Calendar\" />");
		PrimeFacesAutomationContext none = executor.context();
		run("<navigateMenu module=\"kitchensink\" item=\"List Attribute Map\" />");

		assertAll(() -> assertNull(none),
					() -> assertEquals("kitchensink", executor.context().getModuleName()));
	}

	/**
	 * A script or call step's own work runs within the page's wait: a call gives back its result, and a script that
	 * cannot run in this page fails.
	 */
	@Test
	void aCallRunsWithinThePagesWait() {
		doAnswer(invocation -> {
			Runnable step = invocation.getArgument(0);
			step.run();
			return null;
		}).when(selenide).runScript(any());

		run("<call className=\"org.skyve.sail.EchoCall\" variable=\"echo\"><parameter name=\"text\" value=\"hello\" /></call>");

		assertAll(() -> assertEquals("hello", executor.getVariable("echo")),
					() -> assertThrows(RuntimeException.class, running("<execute>return 1;</execute>")),
					() -> assertThrows(RuntimeException.class, running("<executeAsync>return Promise.resolve(1);</executeAsync>")));
	}

	/**
	 * A link into a new window is followed there.
	 */
	@Test
	void aLinkIntoANewWindowIsFollowed() {
		edit("KitchenSink");
		when(selenide.followLinkContainingIntoNewWindow("Open", true)).thenReturn("opener");

		run("<navigateLink text=\"Open\" exact=\"true\" window=\"new\" />");

		verify(selenide).followLinkContainingIntoNewWindow("Open", true);
	}

	/**
	 * A list grid tool with no context names no list grid.
	 */
	@Test
	void aListGridToolWithNoContextNamesNoGrid() {
		assertMessage(UnsupportedOperationException.class, "<listGridTool tool=\"refresh\" /> on a list grid is not available in PrimeFaces",
						running("<listGridTool tool=\"refresh\" />"));
	}

	/**
	 * A model's list grid's column is found by its sanitised binding when its binding is compound, and a calendar value
	 * is checked against the model's driving document's attribute; a column the grid stops offering cannot be filtered.
	 */
	@Test
	void aModelsListGridIsFilteredByItsColumns() {
		String grid = id(edit("ModelLookupFixture"), "kitchensink.ModelLookupFixture.LookupValuesModel");
		String model = "module=\"kitchensink\" document=\"ModelLookupFixture\" model=\"LookupValuesModel\"";
		String sanitised = Objects.requireNonNull(BindUtil.sanitiseBinding("parent.description"));
		when(Boolean.valueOf(selenide.isVueListGrid(grid))).thenReturn(Boolean.TRUE);
		when(selenide.vueListGridColumn(grid, "parent.description")).thenReturn(null);
		when(selenide.vueListGridColumn(grid, sanitised)).thenReturn(vueColumn("text", true, true, List.of(), false));
		when(selenide.vueListGridColumn(grid, "description")).thenReturn(vueColumn("date", true, true, List.of(), false));
		when(selenide.vueListGridColumn(grid, "bizKey")).thenReturn(vueColumn("text", true, true, List.of(), false)).thenReturn(null);

		run("<listGridFilter " + model + " column=\"parent.description\" operator=\"contains\" value=\"x\" />");

		assertAll(() -> verify(selenide).vueListGridFilter(grid, sanitised, "Contains", "x", VueFilterInput.TEXT),
					() -> assertMessage(MetaDataException.class, "<listGridFilter /> value '01-Jan-2026' for column [description] is not a date in the format its attribute shows",
										running("<listGridFilter " + model + " column=\"description\" operator=\"equals\" value=\"01-Jan-2026\" />")),
					() -> assertMessage(MetaDataException.class, "<listGridFilter /> column [bizKey] of the Vue list grid " + grid + " cannot be filtered",
										running("<listGridFilter " + model + " column=\"bizKey\" operator=\"contains\" value=\"x\" />")));
	}

	/**
	 * A list view's own list grid's calendar value is checked against its document's default query's attribute; an enum
	 * column compares with equals or not; an attribute with no converter has no format.
	 */
	@Test
	void aListViewsGridIsFilteredByItsDefaultQuery() {
		run("<pushListContext module=\"kitchensink\" document=\"ListAttributes\" />");
		PrimeFacesAutomationContext list = executor.context();
		String grid = id(list, "kitchensink.ListAttributes");
		when(Boolean.valueOf(selenide.isVueListGrid(grid))).thenReturn(Boolean.TRUE);
		when(selenide.vueListGridColumn(grid, "monthFirstDate")).thenReturn(vueColumn("date", true, true, List.of(), false));
		when(selenide.vueListGridColumn(grid, "constantEnum")).thenReturn(vueColumn("date", true, true, List.of(), false));
		when(selenide.vueListGridColumn(grid, "booleanFlag")).thenReturn(vueColumn("enum", true, true, List.of(), false));

		run("<listGridFilter column=\"monthFirstDate\" operator=\"greaterThan\" value=\"5/6/2026\" />");

		assertAll(() -> verify(selenide).vueListGridFilter(grid, "monthFirstDate", "After", "05/06/2026", VueFilterInput.CALENDAR),
					() -> assertMessage(MetaDataException.class, "value 'x' for column [constantEnum] is not a date in the format its attribute shows",
										running("<listGridFilter column=\"constantEnum\" operator=\"equals\" value=\"x\" />")),
					() -> assertMessage(UnsupportedOperationException.class, "an enum or boolean column filters with equals or notEquals",
										running("<listGridFilter column=\"booleanFlag\" operator=\"lessThan\" value=\"x\" />")));
	}

	/**
	 * A data grid with only container columns has no column to capture.
	 */
	@Test
	void aContainerGridHasNoColumnToCapture() {
		PrimeFacesAutomationContext c = edit("KitchenSink");
		when(Integer.valueOf(selenide.countRows(id(c, "containerGrid"), null))).thenReturn(Integer.valueOf(1));

		assertMessage(MetaDataException.class, "<captureCell /> column [blurb] is not a column of data grid [containerGrid]: its columns are []",
						running("<captureCell binding=\"containerGrid\" column=\"blurb\" row=\"0\" variable=\"v\" />"));
	}

	/**
	 * A widget with several components is enabled when any shown one is; a binding not on the view fails; a lookup
	 * description picked with no search opens its drop down; a value one of whose representations is missing is compared
	 * with the others.
	 */
	@Test
	void theOtherWaysOfTestsAndPicks() {
		PrimeFacesAutomationContext c = edit("KitchenSink");
		when(selenide.widgetState(anyString())).thenReturn(Arrays.asList(Boolean.TRUE, Boolean.TRUE));
		when(Boolean.valueOf(selenide.lookupDescriptionBySearch(any()))).thenReturn(Boolean.TRUE);
		when(selenide.selectOneValues(id(c, "combo"))).thenReturn(Arrays.asList("2", null, "Two"));

		run("<testWidget binding=\"date\" enabled=\"true\" />" +
				"<lookupDescriptionAutoComplete binding=\"lookupDescription\" search=\"\" pick=\"Alpha\" />" +
				"<testValue binding=\"combo\" value=\"Two\" />");

		assertAll(() -> verify(selenide).lookupDescriptionBySearch(new PrimeFacesLookupDescriptionBySearchCommand(id(c, "lookupDescription"), null)),
					() -> assertMessage(MetaDataException.class, "<testWidget /> [nothing] is not in the view",
										running("<testWidget binding=\"nothing\" />")));
	}

	// views the kitchen sink does not have

	/**
	 * Shows a spy of a view's context as the current context, so that a test can give identifiers the components and
	 * widgets of a view the kitchen sink does not have.
	 *
	 * @param view	the view's context
	 * @return the spy, now the current context
	 */
	private @Nonnull PrimeFacesAutomationContext spied(@Nonnull PrimeFacesAutomationContext view) {
		PrimeFacesAutomationContext result = spy(view);
		executor.show(result);
		return result;
	}

	/**
	 * Gives a component built in the test an id, as the view's builder gives each component one.
	 *
	 * @param component	the component
	 * @param id	its id
	 * @return the component
	 */
	private static @Nonnull <T extends UIComponent> T withId(@Nonnull T component, @Nonnull String id) {
		component.setId(id);
		return component;
	}

	/**
	 * Makes the user's kitchen sink module a spy, so that a test can give it metadata the kitchen sink does not have. The
	 * test's user is restored after each test.
	 *
	 * @return the spy
	 */
	private static @Nonnull Module spiedKitchenSink() {
		AbstractPersistence persistence = AbstractPersistence.get();
		User user = spy(persistence.getUser());
		Customer customer = spy(user.getCustomer());
		Module result = spy(customer.getModule("kitchensink"));
		doReturn(customer).when(user).getCustomer();
		doReturn(result).when(customer).getModule("kitchensink");
		persistence.setUser(user);
		return result;
	}

	/**
	 * A tab built twice for its path is clicked once: the first click selects it.
	 */
	@Test
	void aTabBuiltTwiceIsClickedOnce() {
		PrimeFacesAutomationContext k = edit("KitchenSink");
		List<UIComponent> tabs = k.getFacesComponents("Widgets Tab");
		assertTrue(tabs != null);
		String tab = id(k, "Widgets Tab");
		PrimeFacesAutomationContext c = spied(k);
		doReturn(List.of(tabs.get(0), tabs.get(0))).when(c).getFacesComponents("Widgets Tab");
		when(Boolean.valueOf(selenide.tab(new PrimeFacesTabCommand(tab)))).thenReturn(Boolean.TRUE);

		run("<tabSelect path=\"Widgets\" />");

		verify(selenide).tab(new PrimeFacesTabCommand(tab));
	}

	/**
	 * An input mask and a password take typed text, as does an autocomplete built for a text field (a text field with
	 * suggestions); an autocomplete whose text field metadata is missing is a lookup description, which data entry refuses.
	 */
	@Test
	void dataEnterTypesIntoMasksPasswordsAndSuggestions() {
		PrimeFacesAutomationContext c = spied(edit("KitchenSink"));
		doReturn(List.of(withId(new InputMask(), "mask"), withId(new Password(), "password"))).when(c).getFacesComponents("text");
		doReturn(List.of(withId(new AutoComplete(), "suggest"))).when(c).getFacesComponents("memo");
		doReturn(List.of(new TextField())).when(c).getSkyveWidgets("memo");
		doReturn(List.of(withId(new AutoComplete(), "unknown"))).when(c).getFacesComponents("markup");
		doReturn(null).when(c).getSkyveWidgets("markup");
		doReturn(List.of(withId(new AutoComplete(), "unmatched"))).when(c).getFacesComponents("colour");
		doReturn(List.of()).when(c).getSkyveWidgets("colour");
		when(Boolean.valueOf(selenide.text(new PrimeFacesTextCommand("password", "secret", false)))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide._input("suggest", "one two", false))).thenReturn(Boolean.TRUE);

		run("<dataEnter binding=\"text\" value=\"secret\" /><dataEnter binding=\"memo\" value=\"one&#10;two\" />");

		assertAll(() -> verify(selenide).text(new PrimeFacesTextCommand("mask", "secret", false)),
					() -> verify(selenide).text(new PrimeFacesTextCommand("password", "secret", false)),
					() -> verify(selenide)._input("suggest", "one two", false),
					() -> assertMessage(MetaDataException.class, "<dataEnter /> with binding [markup] is a lookup description",
										running("<dataEnter binding=\"markup\" value=\"x\" />")),
					() -> assertMessage(MetaDataException.class, "<dataEnter /> with binding [colour] is a lookup description",
										running("<dataEnter binding=\"colour\" value=\"x\" />")));
	}

	/**
	 * A colour is compared ignoring case, so another colour still fails.
	 */
	@Test
	void anotherColourFails() {
		PrimeFacesAutomationContext k = edit("KitchenSink");
		when(selenide.inputValue(id(k, "colour"))).thenReturn("#00ff00");

		assertMessage(AssertionError.class, "expected [colour] to be '#FF0000' but it was",
						running("<testValue binding=\"colour\" value=\"#FF0000\" />"));
	}

	/**
	 * Only a button whose label is literal text is checked against the page: a link, and a button whose label is bound
	 * or is not text, are clicked unchecked, as is one whose label is blank or whose page label cannot be read.
	 */
	@Test
	void onlyALiteralLabelIsCheckedAgainstThePage() {
		PrimeFacesAutomationContext c = spied(edit("ListGridFixture"));
		CommandButton bound = withId(new CommandButton(), "bound");
		bound.setValueExpression("value", mock(ValueExpression.class));
		CommandButton number = withId(new CommandButton(), "number");
		number.setValue(Integer.valueOf(1));
		CommandButton blank = withId(new CommandButton(), "blank");
		blank.setValue("<b> </b>");
		CommandButton unread = withId(new CommandButton(), "unread");
		unread.setValue("Save");
		CommandButton empty = withId(new CommandButton(), "empty");
		empty.setValue("Save");
		doReturn(List.of(withId(new Button(), "link"), bound, number, blank, unread, empty)).when(c).getFacesComponents("Save");
		when(selenide.label("empty")).thenReturn("");
		when(Boolean.valueOf(selenide.button("empty", true, null))).thenReturn(Boolean.TRUE);

		run("<save />");

		assertAll(() -> verify(selenide).label("blank"),
					() -> verify(selenide).label("unread"),
					() -> verify(selenide).label("empty"),
					() -> verify(selenide, times(3)).label(anyString()),
					() -> verify(selenide, times(6)).button(anyString(), eq(true), isNull()));
	}

	/**
	 * Zoom in, and a data grid's New, on a binding that is not a relation (an implicit attribute) stay in the view: there
	 * is no related document to open.
	 */
	@Test
	void aGestureOnABindingThatIsNotARelationStays() {
		clickable();
		List<UIComponent> zoomIns = edit("ConditionsFixture").getFacesComponents("zoomIn1.zoomIn");
		PrimeFacesAutomationContext k = edit("KitchenSink");
		String grid = id(k, "containerGrid");
		PrimeFacesAutomationContext c = spied(k);
		doReturn(k.getFacesComponents("containerGrid")).when(c).getFacesComponents("bizKey");
		doReturn(k.getFacesComponents("containerGrid.new")).when(c).getFacesComponents("bizKey.new");
		doReturn(zoomIns).when(c).getFacesComponents("bizKey.zoomIn");
		when(Boolean.valueOf(selenide.dataGridButton(any()))).thenReturn(Boolean.TRUE);

		run("<zoomIn binding=\"bizKey\" /><dataGridNew binding=\"bizKey\" />");

		assertAll(() -> assertSame(c, executor.context()),
					() -> verify(selenide).dataGridButton(new PrimeFacesDataGridButtonCommand(grid, id(k, "containerGrid.new"), false)));
	}

	/**
	 * Data grid steps read the grid's widget: a binding whose widget is missing or is not a data grid has no row select or
	 * inline row, so it is not on the view; a grid whose widget is missing, is not a data grid or is not inline zooms
	 * without ajax; a grid built twice is zoomed once; an inline grid that is not on the view has no row to edit.
	 */
	@Test
	void dataGridStepsReadTheGridsWidget() {
		PrimeFacesAutomationContext k = edit("KitchenSink");
		String grid = id(k, "containerGrid");
		List<UIComponent> grids = k.getFacesComponents("containerGrid");
		assertTrue(grids != null);
		PrimeFacesAutomationContext c = spied(k);
		doReturn(List.of()).when(c).getSkyveWidgets("empty");
		doReturn(List.of(new TextField())).when(c).getSkyveWidgets("other");
		doReturn(null).when(c).getFacesComponents("inlineGrid");
		doReturn(List.of(grids.get(0), grids.get(0))).when(c).getFacesComponents("containerGrid");
		doReturn(null).doReturn(List.of()).doReturn(List.of(new TextField())).doReturn(List.of(new DataGrid()))
				.when(c).getSkyveWidgets("containerGrid");
		when(Boolean.valueOf(selenide.dataGridButton(any()))).thenReturn(Boolean.TRUE);

		for (int i = 0; i < 4; i++) {
			executor.show(c);
			run("<dataGridZoom binding=\"containerGrid\" row=\"1\" />");
		}
		executor.show(c);

		assertAll(() -> verify(selenide, times(4)).dataGridButton(new PrimeFacesDataGridButtonCommand(grid, rowId(k, "containerGrid.zoom", 1), false)),
					() -> assertMessage(MetaDataException.class, "<DataGridSelect /> with binding [empty] is not on the view",
										running("<dataGridSelect binding=\"empty\" row=\"0\" />")),
					() -> assertMessage(MetaDataException.class, "<DataGridSelect /> with binding [other] is not on the view",
										running("<dataGridSelect binding=\"other\" row=\"0\" />")),
					() -> assertMessage(UnsupportedOperationException.class, "<dataGridEdit /> on [empty] is not available in PrimeFaces",
										running("<dataGridEdit binding=\"empty\" row=\"0\" />")),
					() -> assertMessage(UnsupportedOperationException.class, "<dataGridEdit /> on [other] is not available in PrimeFaces",
										running("<dataGridEdit binding=\"other\" row=\"0\" />")),
					() -> assertMessage(DomainException.class, "<dataGridEdit /> with binding [inlineGrid] could not be done: the grid is not on the page",
										running("<dataGridEdit binding=\"inlineGrid\" row=\"0\" />")));
	}

	/**
	 * List grid steps read the grid's widget: a select whose widget is missing or is not a list grid is tried as a select;
	 * a grid built twice is zoomed once; a grid with no New or select button cannot be gestured on.
	 */
	@Test
	void listGridStepsReadTheGridsWidget() {
		PrimeFacesAutomationContext l = edit("ListGridFixture");
		String identifier = "kitchensink.qListGridFixtureFaces";
		String grid = id(l, identifier);
		List<UIComponent> grids = l.getFacesComponents(identifier);
		assertTrue(grids != null);
		PrimeFacesAutomationContext c = spied(l);
		doReturn(null).doReturn(List.of()).doReturn(List.of(new TextField())).when(c).getSkyveWidgets(identifier + ".select");
		doReturn(List.of(grids.get(0), grids.get(0))).when(c).getFacesComponents(identifier);
		when(Boolean.valueOf(selenide.listGridSelect(any()))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.listGridButton(any()))).thenReturn(Boolean.TRUE);
		String select = "<listGridSelect module=\"kitchensink\" query=\"qListGridFixtureFaces\" row=\"0\" />";

		run(select + select + select + "<listGridZoom module=\"kitchensink\" query=\"qListGridFixtureFaces\" row=\"1\" />");
		executor.show(c);
		doReturn(null).when(c).getFacesComponents(identifier + ".select");
		doReturn(null).when(c).getFacesComponents(identifier + ".new");

		assertAll(() -> verify(selenide, times(3)).listGridSelect(new PrimeFacesListGridSelectCommand(grid, 0)),
					() -> verify(selenide).listGridButton(new PrimeFacesListGridButtonCommand(grid, rowId(l, identifier + ".zoom", 1), false)),
					() -> assertMessage(DomainException.class, "<ListGridSelect /> on [" + identifier + "] could not be done", running(select)),
					() -> assertMessage(DomainException.class, "<ListGridNew /> on [" + identifier + "] could not be done",
										running("<listGridNew module=\"kitchensink\" query=\"qListGridFixtureFaces\" />")));
	}

	/**
	 * A grid's button is clicked once, in the grid: a button for the identifier outside the grid is passed over, and a
	 * button built twice is not clicked again once the gesture is done.
	 */
	@Test
	void aGridsButtonIsClickedOnceInTheGrid() {
		PrimeFacesAutomationContext k = edit("KitchenSink");
		String dataGrid = id(k, "containerGrid");
		List<UIComponent> dataZooms = k.getFacesComponents("containerGrid.zoom");
		assertTrue(dataZooms != null);
		PrimeFacesAutomationContext c = spied(k);
		doReturn(List.of(withId(new CommandButton(), "elsewhere"), dataZooms.get(0), dataZooms.get(0))).when(c).getFacesComponents("containerGrid.zoom");
		when(Boolean.valueOf(selenide.dataGridButton(any()))).thenReturn(Boolean.TRUE);
		run("<dataGridZoom binding=\"containerGrid\" row=\"1\" />");

		PrimeFacesAutomationContext l = edit("ListGridFixture");
		String identifier = "kitchensink.qListGridFixtureFaces";
		String listGrid = id(l, identifier);
		List<UIComponent> listZooms = l.getFacesComponents(identifier + ".zoom");
		assertTrue(listZooms != null);
		PrimeFacesAutomationContext f = spied(l);
		doReturn(List.of(withId(new CommandButton(), "elsewhere"), listZooms.get(0), listZooms.get(0))).when(f).getFacesComponents(identifier + ".zoom");
		when(Boolean.valueOf(selenide.listGridButton(any()))).thenReturn(Boolean.TRUE);
		run("<listGridZoom module=\"kitchensink\" query=\"qListGridFixtureFaces\" row=\"1\" />");

		assertAll(() -> verify(selenide).dataGridButton(new PrimeFacesDataGridButtonCommand(dataGrid, rowId(k, "containerGrid.zoom", 1), false)),
					() -> verify(selenide).dataGridButton(any()),
					() -> verify(selenide).listGridButton(new PrimeFacesListGridButtonCommand(listGrid, rowId(l, identifier + ".zoom", 1), false)),
					() -> verify(selenide).listGridButton(any()));
	}

	/**
	 * A list grid named by its document opens that document's view, in the module its document reference names, or else
	 * in the view's module; a list grid of a model whose document has no such model, or whose model has no driving
	 * document, fails.
	 */
	@Test
	void aListGridOfADocumentOpensItsView() {
		PrimeFacesAutomationContext l = edit("ListGridFixture");
		List<UIComponent> grids = l.getFacesComponents("kitchensink.qListGridFixtureFaces");
		List<UIComponent> zooms = l.getFacesComponents("kitchensink.qListGridFixtureFaces.zoom");
		PrimeFacesAutomationContext c = spied(l);
		for (String identifier : List.of("kitchensink.ListAttributes", "kitchensink.Contact", "kitchensink.ListGridFixture.Undriven",
											"kitchensink.ListGridFixture.Unknown")) {
			doReturn(grids).when(c).getFacesComponents(identifier);
			doReturn(zooms).when(c).getFacesComponents(identifier + ".zoom");
		}
		when(Boolean.valueOf(selenide.listGridButton(any()))).thenReturn(Boolean.TRUE);
		run("<listGridZoom module=\"kitchensink\" document=\"ListAttributes\" row=\"1\" />");
		PrimeFacesAutomationContext ofThisModule = executor.context();

		Customer customer = AbstractPersistence.get().getUser().getCustomer();
		Module kitchenSink = spiedKitchenSink();
		Map<String, DocumentRef> refs = new TreeMap<>(kitchenSink.getDocumentRefs());
		DocumentRef contact = new DocumentRef();
		contact.setReferencedModuleName("admin");
		refs.put("Contact", contact);
		doReturn(refs).when(kitchenSink).getDocumentRefs();
		Document fixture = spy(kitchenSink.getDocument(customer, "ListGridFixture"));
		doReturn(fixture).when(kitchenSink).getDocument(any(), eq("ListGridFixture"));
		doReturn(mock(ListModel.class)).when(fixture).getListModel(any(), eq("Undriven"), eq(true));
		doReturn(null).when(fixture).getListModel(any(), eq("Unknown"), eq(true));
		executor.show(c);
		run("<listGridZoom module=\"kitchensink\" document=\"Contact\" row=\"1\" />");
		PrimeFacesAutomationContext ofAnotherModule = executor.context();
		executor.show(c);

		assertAll(() -> assertEquals("kitchensink", ofThisModule.getModuleName()),
					() -> assertEquals("ListAttributes", ofThisModule.getDocumentName()),
					() -> assertEquals("admin", ofAnotherModule.getModuleName()),
					() -> assertEquals("Contact", ofAnotherModule.getDocumentName()),
					() -> assertMessage(MetaDataException.class, "<ListGridZoom /> with identifier [kitchensink.ListGridFixture.Undriven.zoom]: " +
																	"model Undriven of document ListGridFixture has no driving document",
										running("<listGridZoom module=\"kitchensink\" model=\"Undriven\" row=\"1\" />")),
					() -> assertMessage(MetaDataException.class, "<ListGridZoom /> with identifier [kitchensink.ListGridFixture.Unknown.zoom]: " +
																	"model Unknown of document ListGridFixture has no driving document",
										running("<listGridZoom module=\"kitchensink\" model=\"Unknown\" row=\"1\" />")));
	}

	/**
	 * A PrimeFaces data table's typed filter takes the comparison its column's attribute gives: contains for the business
	 * key, a variant domain, an association and text, memo, markup or colour without a domain; equals for another implicit
	 * attribute, text with a domain and a number. A constant domain or boolean column without its combo or check box has
	 * no typed filter; a column the table does not have fails.
	 */
	@Test
	void aDataTablesTypedFilterComparesAsItsAttributeSays() {
		PrimeFacesAutomationContext t = facesTableShown();
		String identifier = "kitchensink.qListGridFixtureFacesAttributes";
		String tableId = id(t, identifier);
		List<UIComponent> grids = t.getFacesComponents(identifier);
		assertTrue(grids != null);
		UIComponent table = descendant(grids.get(0), DataTable.class);
		assertTrue(table != null);
		String tableClientId = PrimeFacesAutomationContext.clientId(table);
		facesColumn(t, identifier, "constantDomain").getFacets().remove("filter");
		facesColumn(t, identifier, "booleanFlag").getFacets().remove("filter");
		for (String field : List.of("bizKey", "bizId", "variantDomain", "colour", "memo", "markup", "dynamicDomain", "normalInteger", "selection")) {
			Column column = withId(new Column(), field + "Column");
			column.setField(field);
			table.getChildren().add(0, column);
		}
		// the steps name lists whose queries (or model) have the columns, all shown by the fixture's data table
		PrimeFacesAutomationContext c = spied(t);
		for (String list : List.of("ModelLookupFixture.LookupValuesModel", "qModelLookupValues", "qListGridFixtureVueAttributes", "ListAttributes",
									"qVueListGridRows", "qModelLookupFixtures")) {
			doReturn(grids).when(c).getFacesComponents("kitchensink." + list);
		}
		String model = "module=\"kitchensink\" document=\"ModelLookupFixture\" model=\"LookupValuesModel\"";
		String values = "module=\"kitchensink\" query=\"qModelLookupValues\"";
		String rows = "module=\"kitchensink\" query=\"qVueListGridRows\"";
		String byDocument = "module=\"kitchensink\" query=\"ListAttributes\"";

		run("<listGridFilter " + model + " column=\"bizKey\" operator=\"contains\" value=\"k\" />" +
				"<listGridFilter " + values + " column=\"bizId\" operator=\"equals\" value=\"i\" />" +
				"<listGridFilter " + VUE + " column=\"variantDomain\" operator=\"contains\" value=\"v\" />" +
				"<listGridFilter " + byDocument + " column=\"colour\" operator=\"contains\" value=\"c\" />" +
				"<listGridFilter " + rows + " column=\"memo\" operator=\"contains\" value=\"m\" />" +
				"<listGridFilter " + rows + " column=\"markup\" operator=\"contains\" value=\"u\" />" +
				"<listGridFilter " + byDocument + " column=\"dynamicDomain\" operator=\"equals\" value=\"d\" />" +
				"<listGridFilter " + rows + " column=\"normalInteger\" operator=\"equals\" value=\"1\" />" +
				"<listGridFilter module=\"kitchensink\" query=\"qModelLookupFixtures\" column=\"selection\" operator=\"contains\" value=\"s\" />" +
				"<listGridFilter " + byDocument + " column=\"memo\" operator=\"contains\" value=\"q\" />");

		assertAll(() -> verify(selenide).facesListGridFilter(eq(tableClientId + ":bizKeyColumn"), any(), eq("k")),
					() -> verify(selenide).facesListGridFilter(eq(tableClientId + ":bizIdColumn"), any(), eq("i")),
					() -> verify(selenide).facesListGridFilter(eq(tableClientId + ":variantDomainColumn"), any(), eq("v")),
					() -> verify(selenide).facesListGridFilter(eq(tableClientId + ":colourColumn"), any(), eq("c")),
					() -> verify(selenide).facesListGridFilter(eq(tableClientId + ":memoColumn"), any(), eq("m")),
					() -> verify(selenide).facesListGridFilter(eq(tableClientId + ":markupColumn"), any(), eq("u")),
					() -> verify(selenide).facesListGridFilter(eq(tableClientId + ":dynamicDomainColumn"), any(), eq("d")),
					() -> verify(selenide).facesListGridFilter(eq(tableClientId + ":normalIntegerColumn"), any(), eq("1")),
					() -> verify(selenide).facesListGridFilter(eq(tableClientId + ":selectionColumn"), any(), eq("s")),
					() -> verify(selenide).facesListGridFilter(eq(tableClientId + ":memoColumn"), any(), eq("q")),
					() -> assertMessage(UnsupportedOperationException.class, "column [bizId] of the PrimeFaces data table " + tableId + " filters with equals only",
										running("<listGridFilter " + values + " column=\"bizId\" operator=\"contains\" value=\"i\" />")),
					() -> assertMessage(UnsupportedOperationException.class, "column [constantDomain] of the PrimeFaces data table " + tableId + " has no typed filter",
										running("<listGridFilter " + FACES + " column=\"constantDomain\" operator=\"equals\" value=\"a\" />")),
					() -> assertMessage(UnsupportedOperationException.class, "column [booleanFlag] of the PrimeFaces data table " + tableId + " has no typed filter",
										running("<listGridFilter " + FACES + " column=\"booleanFlag\" operator=\"equals\" value=\"true\" />")),
					() -> assertMessage(MetaDataException.class, "<listGridFilter /> column [decimal2] is not a column of the PrimeFaces data table " + tableId,
										running("<listGridFilter " + rows + " column=\"decimal2\" operator=\"equals\" value=\"1\" />")));
	}

	/**
	 * A data table's filter toggle is in its last column's header: a grid without a table, a table without columns, a last
	 * column without a header, and a header without the toggle button have none, and the filters are cleared without it.
	 * A column is only found among the table's columns.
	 */
	@Test
	void aDataTableWithoutAFilterToggleIsClearedWithoutIt() {
		PrimeFacesAutomationContext c = spied(edit("ListGridFixture"));
		WebElement shown = mock(WebElement.class);
		when(Boolean.valueOf(shown.isDisplayed())).thenReturn(Boolean.TRUE);
		when(selenide.elementById(anyString())).thenReturn(shown);

		HtmlPanelGroup none = withId(new HtmlPanelGroup(), "none");
		HtmlPanelGroup empty = withId(new HtmlPanelGroup(), "empty");
		empty.getChildren().add(withId(new DataTable(), "emptyTable"));
		HtmlPanelGroup headless = withId(new HtmlPanelGroup(), "headless");
		DataTable headlessTable = withId(new DataTable(), "headlessTable");
		headlessTable.getChildren().add(withId(new HtmlOutputText(), "notAColumn"));
		Column text = withId(new Column(), "text");
		text.setField("text");
		headlessTable.getChildren().add(text);
		headless.getChildren().add(headlessTable);
		HtmlPanelGroup toggleless = withId(new HtmlPanelGroup(), "toggleless");
		DataTable togglelessTable = withId(new DataTable(), "togglelessTable");
		Column actions = withId(new Column(), "actions");
		HtmlPanelGroup header = withId(new HtmlPanelGroup(), "header");
		header.getChildren().add(withId(new HtmlOutputText(), "title"));
		header.getChildren().add(withId(new Button(), "unclickable"));
		Button other = withId(new Button(), "other");
		other.setOnclick("PF('other').show()");
		header.getChildren().add(other);
		actions.getFacets().put("header", header);
		togglelessTable.getChildren().add(actions);
		toggleless.getChildren().add(togglelessTable);
		for (HtmlPanelGroup grid : List.of(none, empty, headless, toggleless)) {
			doReturn(List.of(grid)).when(c).getFacesComponents("kitchensink." + grid.getId());
		}

		run("<listGridClearFilter module=\"kitchensink\" query=\"none\" />" +
				"<listGridClearFilter module=\"kitchensink\" query=\"empty\" />" +
				"<listGridClearFilter module=\"kitchensink\" query=\"headless\" />" +
				"<listGridClearFilter module=\"kitchensink\" query=\"toggleless\" />");
		// a sort names a query with the column: the fixture's data table query, here shown by a grid without the column
		doReturn(List.of(none)).when(c).getFacesComponents("kitchensink.qListGridFixtureFacesAttributes");
		doReturn(List.of(headless)).when(c).getFacesComponents("kitchensink.qListGridFixtureVueAttributes");

		assertAll(() -> verify(selenide).facesListGridClearFilters("none", null),
					() -> verify(selenide).facesListGridClearFilters("empty", null),
					() -> verify(selenide).facesListGridClearFilters("headless", null),
					() -> verify(selenide).facesListGridClearFilters("toggleless", null),
					() -> assertMessage(MetaDataException.class, "<listGridSort /> column [text] is not a column of the PrimeFaces data table none",
										running("<listGridSort " + FACES + " column=\"text\" />")),
					() -> assertMessage(MetaDataException.class, "<listGridSort /> column [date] is not a column of the PrimeFaces data table headless",
										running("<listGridSort " + VUE + " column=\"date\" />")));
	}

	/**
	 * A cell is captured from a data grid by its column's place in the grid's widget: a grid whose widget is missing or is
	 * not a data grid is not a data grid; a column past the table's columns is not one of its columns.
	 */
	@Test
	void aCellIsCapturedByItsPlaceInTheDataGridsWidget() {
		PrimeFacesAutomationContext k = edit("KitchenSink");
		List<Object> widgets = k.getSkyveWidgets("inlineGrid");
		List<UIComponent> grids = k.getFacesComponents("inlineGrid");
		assertTrue(grids != null);
		UIComponent table = descendant(grids.get(0), DataTable.class);
		assertTrue(table != null);
		PrimeFacesAutomationContext c = spied(k);
		when(Integer.valueOf(selenide.countRows(anyString(), isNull()))).thenReturn(Integer.valueOf(2));
		doReturn(null).doReturn(List.of()).doReturn(List.of(new TextField())).doReturn(widgets).when(c).getSkyveWidgets("inlineGrid");
		String capture = "<captureCell binding=\"inlineGrid\" column=\"date\" row=\"1\" variable=\"v\" />";

		assertAll(() -> assertMessage(MetaDataException.class, "<captureCell /> [inlineGrid] is not a data grid", running(capture)),
					() -> assertMessage(MetaDataException.class, "<captureCell /> [inlineGrid] is not a data grid", running(capture)),
					() -> assertMessage(MetaDataException.class, "<captureCell /> [inlineGrid] is not a data grid", running(capture)));
		// date is the inline grid's sixth column: the table keeps the first five
		table.getChildren().subList(5, table.getChildCount()).clear();
		assertMessage(MetaDataException.class, "<captureCell /> column [date] is not a column of data grid [inlineGrid]: " +
												"its columns are [constantEnum, constantDomain, variantDomain, dynamicDomain, booleanFlag]",
						running(capture));
	}

	/**
	 * An action with no button is not shown only when the view declares it: a context with no module, document or view
	 * type, or whose document has no view of the type, declares none.
	 */
	@Test
	void anActionIsDeclaredOnlyByAKnownView() {
		PrimeFacesAutomationContext k = edit("KitchenSink");
		String test = "<testWidget action=\"Nothing\" visible=\"false\" />";
		String message = "<testWidget /> [Nothing] is not in the view";

		PrimeFacesAutomationContext noModule = spied(k);
		doReturn(null).when(noModule).getModuleName();
		assertMessage(MetaDataException.class, message, running(test));
		PrimeFacesAutomationContext noDocument = spied(k);
		doReturn(null).when(noDocument).getDocumentName();
		assertMessage(MetaDataException.class, message, running(test));
		PrimeFacesAutomationContext noViewType = spied(k);
		doReturn(null).when(noViewType).getViewType();
		assertMessage(MetaDataException.class, message, running(test));
		// the repository scaffolds a view a document does not declare, so only a spy has none
		executor.show(k);
		Customer customer = AbstractPersistence.get().getUser().getCustomer();
		Module kitchenSink = spiedKitchenSink();
		Document viewless = spy(kitchenSink.getDocument(customer, "KitchenSink"));
		doReturn(viewless).when(kitchenSink).getDocument(any(), eq("KitchenSink"));
		doReturn(null).when(viewless).getView(any(), any(), any());
		assertMessage(MetaDataException.class, message, running(test));
	}

	// helpers

	/**
	 * A data table cell's client id is the component's with the row's index after the table's id; a component outside the
	 * table has none.
	 */
	@Test
	@SuppressWarnings("static-method")
	void anInlineCellsClientIdHasTheRowAfterTheTable() {
		assertAll(() -> assertEquals("s3:s264:2:s304", PrimeFacesInterpretedWebDriverExecutor.inlineCellClientId("s3:s264:s304", "s3:s264", 2)),
					() -> assertNull(PrimeFacesInterpretedWebDriverExecutor.inlineCellClientId("s3:s2640:s304", "s3:s264", 2)),
					() -> assertNull(PrimeFacesInterpretedWebDriverExecutor.inlineCellClientId("s345", "s3:s264", 0)));
	}

	/**
	 * Losing the focus is explained by PrimeFaces closing its drop-downs when their field loses it.
	 */
	@Test
	void theFocusLossHintNamesPrimeFacesDropDowns() {
		assertTrue(executor.hint().startsWith("PrimeFaces closes an open drop-down or autocomplete panel"), executor.hint());
	}
}
