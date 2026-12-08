package org.skyve.sail;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.util.List;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.sail.execution.pf.PrimeFacesAutomationContext;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.impl.web.faces.FacesUtil;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.sail.language.Automation;
import org.skyve.metadata.sail.language.step.interaction.grids.ListGridNew;
import org.skyve.metadata.user.User;
import org.skyve.metadata.view.View.ViewType;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.faces.component.UIComponent;
import jakarta.faces.component.html.HtmlPanelGroup;
import util.AbstractH2Test;

/**
 * Tests which edit view the PrimeFaces executor opens after New on an edit view's list grid, when the step names a
 * document of the view's own module (whose document reference names no module). The view's list grid is put on a fake
 * view under the identifier the step resolves to, so the step reaches the metadata lookup whatever the kitchen sink's
 * views hold.
 */
class PrimeFacesListGridContextH2Test extends AbstractH2Test {
	/** The kitchen sink module, whose documents the views show. */
	private static final String MODULE = "kitchensink";
	/** An automation of one empty interaction, in the tablet UX/UI. */
	private static final String AUTOMATION = "<automation uxui=\"tablet\" userAgentType=\"tablet\" xmlns=\"http://www.skyve.org/xml/sail\">" +
												"<interaction name=\"steps\"><method><comment>start</comment></method></interaction></automation>";

	/** The browser the executor drives: a mock whose Vue list grids take every gesture. */
	private PrimeFacesSelenide selenide;
	/** The executor under test. */
	private TestExecutor executor;
	/** The test's user, restored after each test. */
	private User testUser;
	/** The faces context the executor generates views in, closed after each test. */
	@SuppressWarnings("resource") // closed in tearDownExecutor()
	private FacesUtil.SailFacesContextScope faces;

	/**
	 * Shows a fake view and exposes the current one.
	 */
	private static final class TestExecutor extends PrimeFacesInterpretedWebDriverExecutor {
		/** Drives the mock browser. */
		TestExecutor(@Nonnull PrimeFacesSelenide selenide) {
			super(selenide);
		}

		/** Starts the automation, as running it does before its first step. */
		void start(@Nonnull Automation automation) {
			initialiseAutomation(automation);
		}

		/** Shows the view, as navigating to it would. */
		void show(@Nonnull PrimeFacesAutomationContext view) {
			push(view);
		}

		/** Returns the current context: the view the steps act on. */
		PrimeFacesAutomationContext context() {
			return peek();
		}
	}

	/**
	 * A tablet edit view of a kitchen sink document that has one list grid, under the identifier a test names.
	 */
	private static final class Page extends PrimeFacesAutomationContext {
		/** The identifier of the view's list grid. */
		private final String listGridIdentifier;
		/** The list grid's component. */
		private final List<UIComponent> listGrid;

		/**
		 * Creates the view.
		 *
		 * @param documentName	the document the view edits
		 * @param listGridIdentifier	the identifier of its list grid
		 */
		Page(@Nonnull String documentName, @Nonnull String listGridIdentifier) {
			setModuleName(MODULE);
			setDocumentName(documentName);
			setViewType(ViewType.edit);
			setUxui("tablet");
			this.listGridIdentifier = listGridIdentifier;
			HtmlPanelGroup grid = new HtmlPanelGroup();
			grid.setId("grid");
			listGrid = List.of(grid);
		}

		@Override
		public @Nullable List<UIComponent> getFacesComponents(@Nonnull String identifier) {
			return listGridIdentifier.equals(identifier) ? listGrid : null;
		}
	}

	/**
	 * Runs the executor as a bootstrap-like user in a faces context, against a mock browser whose list grids are Vue list
	 * grids that take every gesture and that shows success.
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
		when(Boolean.valueOf(selenide.isVueListGrid(anyString()))).thenReturn(Boolean.TRUE);
		when(Boolean.valueOf(selenide.vueListGridNew(anyString()))).thenReturn(Boolean.TRUE);
		executor = new TestExecutor(selenide);
		// settings from no sources: never this JVM's system properties, environment or properties file
		executor.useSettings(SailSettings.resolve(SailSettings.Environment.none(), List.of()));
		executor.start(XMLMetaData.unmarshalSAILString(AUTOMATION));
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

	/** New on an edit view's list grid that names a document of the view's own module opens that document. */
	@Test
	void listGridNewOnAnEditViewOpensTheDocumentItNames() {
		executor.show(new Page("KitchenSink", "kitchensink.LookupDescription"));
		ListGridNew nu = new ListGridNew();
		nu.setDocumentName("LookupDescription");

		executor.executeListGridNew(nu);

		PrimeFacesAutomationContext opened = executor.context();
		assertAll(() -> assertEquals(MODULE, opened.getModuleName()),
					() -> assertEquals("LookupDescription", opened.getDocumentName()),
					() -> assertEquals(ViewType.edit, opened.getViewType()));
	}

	/**
	 * New on an edit view's list grid looks up the list in the step's module, as the step's identifier does: a query of
	 * another module opens its document, and a step that names no list means the view's document in that module, so it
	 * fails when that module has no such document.
	 */
	@Test
	void listGridNewOnAnEditViewLooksUpTheListInTheStepsModule() {
		executor.show(new Page("KitchenSink", "admin.KitchenSink"));
		ListGridNew unlisted = new ListGridNew();
		unlisted.setModuleName("admin");
		MetaDataException e = assertThrows(MetaDataException.class, () -> executor.executeListGridNew(unlisted));
		executor.show(new Page("KitchenSink", "admin.qContacts"));
		ListGridNew queried = new ListGridNew();
		queried.setModuleName("admin");
		queried.setQueryName("qContacts");

		executor.executeListGridNew(queried);

		PrimeFacesAutomationContext opened = executor.context();
		assertAll(() -> assertEquals("Document KitchenSink does not exist in module admin", e.getMessage()),
					() -> assertEquals("admin", opened.getModuleName()),
					() -> assertEquals("Contact", opened.getDocumentName()));
	}
}
