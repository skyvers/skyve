package org.skyve.impl.web.service.smartclient;

import java.util.List;
import java.util.Map;
import java.util.Objects;

import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.skyve.impl.metadata.repository.view.actions.BizExportAction;
import org.skyve.impl.metadata.repository.view.actions.BizImportAction;
import org.skyve.impl.metadata.repository.view.actions.CancelAction;
import org.skyve.impl.metadata.repository.view.actions.CustomAction;
import org.skyve.impl.metadata.repository.view.actions.DeleteAction;
import org.skyve.impl.metadata.repository.view.actions.DownloadAction;
import org.skyve.impl.metadata.repository.view.actions.OKAction;
import org.skyve.impl.metadata.repository.view.actions.PrintAction;
import org.skyve.impl.metadata.repository.view.actions.RemoveAction;
import org.skyve.impl.metadata.repository.view.actions.SaveAction;
import org.skyve.impl.metadata.repository.view.actions.UploadAction;
import org.skyve.impl.metadata.repository.view.actions.ZoomOutAction;
import org.skyve.impl.metadata.view.container.Sidebar;
import org.skyve.impl.metadata.view.ViewImpl;
import org.skyve.impl.metadata.view.container.HBox;
import org.skyve.impl.metadata.view.container.Tab;
import org.skyve.impl.metadata.view.container.TabPane;
import org.skyve.impl.metadata.view.container.VBox;
import org.skyve.impl.metadata.view.container.form.Form;
import org.skyve.impl.metadata.view.container.form.FormColumn;
import org.skyve.impl.metadata.view.container.form.FormItem;
import org.skyve.impl.metadata.view.container.form.FormRow;
import org.skyve.impl.metadata.view.widget.Blurb;
import org.skyve.impl.metadata.view.widget.Chart;
import org.skyve.impl.metadata.view.widget.Chart.ChartType;
import org.skyve.impl.metadata.view.widget.DialogButton;
import org.skyve.impl.metadata.view.widget.DynamicImage;
import org.skyve.impl.metadata.view.widget.Link;
import org.skyve.impl.metadata.view.widget.MapDisplay;
import org.skyve.impl.metadata.view.widget.Spacer;
import org.skyve.impl.metadata.view.widget.bound.Label;
import org.skyve.impl.metadata.view.widget.bound.ProgressBar;
import org.skyve.impl.metadata.view.widget.bound.ZoomIn;
import org.skyve.impl.metadata.view.widget.bound.input.CheckBox;
import org.skyve.impl.metadata.view.widget.bound.input.ColourPicker;
import org.skyve.impl.metadata.view.widget.bound.input.Combo;
import org.skyve.impl.metadata.view.widget.bound.input.Geometry;
import org.skyve.impl.metadata.view.widget.bound.input.GeometryMap;
import org.skyve.impl.metadata.view.widget.bound.input.HTML;
import org.skyve.impl.metadata.view.widget.bound.input.LookupDescription;
import org.skyve.impl.metadata.view.widget.bound.input.Password;
import org.skyve.impl.metadata.view.widget.bound.input.Radio;
import org.skyve.impl.metadata.view.widget.bound.input.RichText;
import org.skyve.impl.metadata.view.widget.bound.input.Slider;
import org.skyve.impl.metadata.view.widget.bound.input.Spinner;
import org.skyve.impl.metadata.view.widget.bound.input.TextArea;
import org.skyve.impl.metadata.view.widget.bound.input.TextField;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataGrid;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataGridBoundColumn;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataRepeater;
import org.skyve.impl.metadata.view.widget.bound.tabular.ListGrid;
import org.skyve.impl.metadata.view.widget.bound.tabular.TreeGrid;
import org.skyve.impl.metadata.view.widget.bound.tabular.ListRepeater;
import org.skyve.impl.metadata.view.widget.StaticImage;
import org.skyve.impl.metadata.view.widget.bound.input.CheckMembership;
import org.skyve.impl.metadata.view.widget.bound.input.ContentSignature;
import org.skyve.impl.metadata.view.widget.bound.input.ListMembership;
import org.skyve.impl.metadata.view.ActionImpl;
import org.skyve.impl.metadata.view.event.RerenderEventAction;
import org.skyve.impl.metadata.view.event.ServerSideActionEventAction;
import org.skyve.impl.metadata.view.event.SetDisabledEventAction;
import org.skyve.impl.metadata.view.event.SetInvisibleEventAction;
import org.skyve.impl.metadata.view.event.ToggleDisabledEventAction;
import org.skyve.impl.metadata.view.event.ToggleVisibilityEventAction;
import org.skyve.domain.messages.MessageSeverity;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.metadata.view.reference.ActionReference;
import org.skyve.impl.metadata.view.reference.ContentReference;
import org.skyve.impl.metadata.view.reference.EditViewReference;
import org.skyve.impl.metadata.view.reference.ExternalReference;
import org.skyve.impl.metadata.view.reference.ImplicitActionReference;
import org.skyve.impl.metadata.view.reference.ReportReference;
import org.skyve.impl.metadata.view.reference.ResourceReference;
import org.skyve.impl.metadata.view.widget.Button;
import org.skyve.impl.metadata.view.widget.bound.tabular.DataGridContainerColumn;
import org.skyve.impl.metadata.view.widget.bound.ParameterImpl;
import org.skyve.impl.web.AbstractWebContext;
import org.skyve.metadata.FormatterName;
import org.skyve.metadata.controller.ImplicitActionName;
import org.skyve.metadata.user.User;
import org.skyve.metadata.view.View;
import org.skyve.metadata.view.View.ViewType;
import org.skyve.report.ReportFormat;
import org.skyve.util.JSON;
import org.skyve.util.Util;

import modules.test.AbstractSkyveTest;
import modules.test.domain.AllAttributesPersistent;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.AdditionalAnswers.delegatesTo;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.spy;

class ViewJSONManipulatorTest extends AbstractSkyveTest {
	private static final String TEST_UXUI = "external";
	
	@Test
	void testAllFormatsVisible()
			throws Exception {
		View view = createView();

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		Assertions.assertTrue(
				json.contains("_0") && json.contains("_1"), "There should be 2 formats in the payload - " + json);
	}

	@SuppressWarnings("null") // a null here fails the test
	@Test
	void testFirstFormatVisible()
			throws Exception {
		ViewImpl view = createView();
		Blurb b2 = (Blurb) ((Form) view.getContained().get(0)).getRows().get(1).getItems().get(0).getWidget();
		b2.setXmlInvisibleCondition("true");

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		Assertions.assertTrue(
				json.contains("_0") && (!json.contains("_1")), "There should be 2 formats in the payload - " + json);
	}

	@SuppressWarnings("null") // a null here fails the test
	@Test
	void testSecondFormatVisible()
			throws Exception {
		ViewImpl view = createView();
		Blurb b1 = (Blurb) ((Form) view.getContained().get(0)).getRows().get(0).getItems().get(0).getWidget();
		b1.setXmlInvisibleCondition("true");

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		Assertions.assertTrue(
				(!json.contains("_0")) && json.contains("_1"), "There should be 2 formats in the payload - " + json);
	}

	@Test
	void testFirstFormFormatsInvisible()
			throws Exception {
		ViewImpl view = createView();
		((Form) view.getContained().get(0)).setXmlInvisibleCondition("true");
		view.getContained().add(createForm());

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		Assertions.assertTrue(
				(!json.contains("_0")) && (!json.contains("_1") &&
						json.contains("_2") && json.contains("_3")), "There should be 2 formats in the payload - " + json);
	}

	@Test
	void testViewWithTextField() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		TextField tf = new TextField();
		tf.setBinding("text");
		item.setWidget(tf);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
		assertTrue(json.contains("text"));
	}

	@Test
	void testViewWithCheckBox() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		CheckBox cb = new CheckBox();
		cb.setBinding("booleanFlag");
		item.setWidget(cb);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
		assertTrue(json.contains("booleanFlag"));
	}

	@SuppressWarnings("null") // a null here fails the test
	@Test
	void testViewWithInlineConditionsCorrelatesTheViewScriptWithThePayload() throws Exception {
		final String expression = "{el:bean.booleanFlag}";
		ViewImpl view = new ViewImpl();
		view.setName(ViewType.edit.toString());
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		CheckBox cb = new CheckBox();
		cb.setBinding("booleanFlag");
		// one expression in both senses: disabled when the flag is set, visible when the flag is set
		cb.setXmlDisabledCondition(expression);
		cb.setXmlVisibleCondition(expression);
		item.setWidget(cb);
		row.getItems().add(item);
		view.getContained().add(form);

		String identifier = BindUtil.conditionIdentifier(expression);

		// The generated view definition refers to the expression by identifier only
		SmartClientViewRenderer renderer = SmartClientGeneratorServlet.newRenderer(u, m, aapd, view, TEST_UXUI, false);
		renderer.visit();
		String code = renderer.getCode().toString();
		assertTrue(code.contains("disabledCondition:'" + identifier + "'"), code);
		assertTrue(code.contains("invisibleCondition:'not" + identifier + "'"), code);
		assertFalse(code.contains("{el:"), code);

		// and the payload carries the evaluated value and its complement under the same identifiers
		for (Boolean flag : new Boolean[] {Boolean.TRUE, Boolean.FALSE}) {
			AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
			bean.setBooleanFlag(flag);
			ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
			vjm.visit();
			AbstractWebContext ctx = mockWebContext();
			ctx.setCurrentBean(bean);
			String json = vjm.toJSON(ctx, null);
			@SuppressWarnings("unchecked")
			Map<String, Object> values = (Map<String, Object>) JSON.unmarshall(json);

			assertEquals(flag, values.get(identifier));
			assertEquals(Boolean.valueOf(! flag.booleanValue()), values.get("not" + identifier));
			assertFalse(json.contains("{el:"), json);
		}
	}

	@SuppressWarnings("null") // a null here fails the test
	@Test
	void testViewWithInlineConditionsOnGridAndLookupFlags() throws Exception {
		// one expression used only as authored, and one used only through an enable attribute (its inverse)
		final String flagged = "{el:bean.booleanFlag}";
		final String texted = "{el:bean.text eq 'x'}";
		ViewImpl view = new ViewImpl();
		view.setName(ViewType.edit.toString());
		view.setTitle("TEST");

		DataGrid grid = new DataGrid();
		grid.setBinding("aggregatedCollection");
		grid.setXmlDisableAddCondition(flagged);
		grid.setXmlDisableZoomCondition(flagged);
		grid.setXmlEnableEditCondition(texted);
		grid.setXmlEnableRemoveCondition(texted);
		DataGridBoundColumn column = new DataGridBoundColumn();
		column.setBinding("bizKey");
		grid.getColumns().add(column);
		view.getContained().add(grid);

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		LookupDescription lookup = new LookupDescription();
		lookup.setBinding("aggregatedAssociation");
		lookup.setDescriptionBinding("bizKey");
		lookup.setXmlDisablePickCondition(flagged);
		lookup.setXmlDisableClearCondition(flagged);
		lookup.setXmlEnableEditCondition(texted);
		lookup.setXmlEnableAddCondition(texted);
		item.setWidget(lookup);
		row.getItems().add(item);
		view.getContained().add(form);

		String flaggedIdentifier = BindUtil.conditionIdentifier(flagged);
		String notTextedIdentifier = "not" + BindUtil.conditionIdentifier(texted);

		SmartClientViewRenderer renderer = SmartClientGeneratorServlet.newRenderer(u, m, aapd, view, TEST_UXUI, false);
		renderer.visit();
		String code = renderer.getCode().toString();
		assertTrue(code.contains("disableAddCondition:'" + flaggedIdentifier + "'"), code);
		assertTrue(code.contains("disableZoomCondition:'" + flaggedIdentifier + "'"), code);
		assertTrue(code.contains("disableEditCondition:'" + notTextedIdentifier + "'"), code);
		assertTrue(code.contains("disableRemoveCondition:'" + notTextedIdentifier + "'"), code);
		assertTrue(code.contains("disablePickCondition:'" + flaggedIdentifier + "'"), code);
		assertTrue(code.contains("disableClearCondition:'" + flaggedIdentifier + "'"), code);
		assertTrue(code.contains("disableAddCondition:'" + notTextedIdentifier + "'"), code);
		assertFalse(code.contains("{el:"), code);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 1);
		bean.setBooleanFlag(Boolean.TRUE);
		bean.setText("x");
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		@SuppressWarnings("unchecked")
		Map<String, Object> values = (Map<String, Object>) JSON.unmarshall(vjm.toJSON(ctx, null));

		// only the senses the view refers to are sent
		assertEquals(Boolean.TRUE, values.get(flaggedIdentifier));
		assertFalse(values.containsKey("not" + flaggedIdentifier));
		assertEquals(Boolean.FALSE, values.get(notTextedIdentifier));
		assertFalse(values.containsKey(BindUtil.conditionIdentifier(texted)));
	}

	/**
	 * For a user who can use the cockpit, the edit response carries the bean's business key as _bizKey, for the cockpit's
	 * context: as it is, entities and markup included, since it is text in a JSON string.
	 */
	@Test
	void theResponseCarriesTheBusinessKeyAsItIsForACockpitUser() throws Exception {
		String key = "  Tom &amp; Jerry <b>\"bold\"</b> &#34; O'Brien \\";
		Map<String, Object> values = bizKeyResponse(key, true);

		assertEquals(key, values.get("_bizKey"));
	}

	/**
	 * For a user who cannot use the cockpit, the edit response has no _bizKey.
	 */
	@Test
	void theResponseHasNoBusinessKeyForAUserWithoutTheCockpit() throws Exception {
		Map<String, Object> values = bizKeyResponse("Tom &amp; Jerry", false);

		assertFalse(values.containsKey("_bizKey"), values::toString);
	}

	/**
	 * A business key that cannot be worked out (its expression throws) leaves _bizKey out and does not fail the edit
	 * response, which the cockpit can do without.
	 */
	@Test
	void aBusinessKeyThatThrowsLeavesItOutAndTheResponseStands() throws Exception {
		User user = mock(User.class, delegatesTo(u));
		doReturn(Boolean.TRUE).when(user).canUseCockpit();
		AllAttributesPersistent random = Util.constructRandomInstance(u, m, aapd, 0);
		AllAttributesPersistent bean = spy(random);
		doThrow(new IllegalStateException("test: no business key")).when(bean).getBizKey();
		// a view that shows no business key itself
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");
		ViewJSONManipulator vjm = new ViewJSONManipulator(user, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);

		@SuppressWarnings("unchecked")
		Map<String, Object> values = (Map<String, Object>) Objects.requireNonNull(JSON.unmarshall(vjm.toJSON(ctx, null)));

		assertFalse(values.containsKey("_bizKey"), values::toString);
		assertTrue(values.containsKey("_title"), "the rest of the response is there");
	}

	/**
	 * Answers the edit response for a bean whose business key is the given text, for the test user made one who can or
	 * cannot use the cockpit.
	 */
	private Map<String, Object> bizKeyResponse(String key, boolean canUseCockpit) throws Exception {
		User user = mock(User.class, delegatesTo(u));
		doReturn(Boolean.valueOf(canUseCockpit)).when(user).canUseCockpit();
		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		bean.setText(key);
		assertEquals(key, bean.getBizKey(), "the document's business key is its text");
		ViewJSONManipulator vjm = new ViewJSONManipulator(user, m, aapd, createView(), TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);

		@SuppressWarnings("unchecked")
		Map<String, Object> values = (Map<String, Object>) Objects.requireNonNull(JSON.unmarshall(vjm.toJSON(ctx, null)));
		return values;
	}

	@Test
	void testViewWithDataGridContainerColumnWithLabelsHavingInlineConditions() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		DataGrid grid = new DataGrid();
		grid.setBinding("aggregatedCollection");
		DataGridContainerColumn col = new DataGridContainerColumn();
		Label hiddenWhenFlagged = new Label();
		hiddenWhenFlagged.setBinding("text");
		hiddenWhenFlagged.setXmlInvisibleCondition("{el:bean.booleanFlag}");
		col.getWidgets().add(hiddenWhenFlagged);
		Label shownWhenFlagged = new Label();
		shownWhenFlagged.setBinding("text");
		shownWhenFlagged.setXmlVisibleCondition("{el:bean.booleanFlag}");
		col.getWidgets().add(shownWhenFlagged);
		Label hiddenWhenPersisted = new Label();
		hiddenWhenPersisted.setBinding("text");
		hiddenWhenPersisted.setXmlInvisibleCondition("persisted");
		col.getWidgets().add(hiddenWhenPersisted);
		grid.getColumns().add(col);
		view.getContained().add(grid);

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 2);
		List<AllAttributesPersistent> rows = bean.getAggregatedCollection();
		assertFalse(rows.isEmpty());
		// the first row is flagged and the rest are not, unlike the view's bean
		bean.setBooleanFlag(Boolean.FALSE);
		for (AllAttributesPersistent row : rows) {
			row.setBooleanFlag(Boolean.FALSE);
			row.setText("a");
		}
		rows.get(0).setBooleanFlag(Boolean.TRUE);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertFalse(json.contains("{el:"), json);

		// each row's markup carries a display style resolved from that row
		@SuppressWarnings("unchecked")
		Map<String, Object> values = (Map<String, Object>) JSON.unmarshall(json);
		@SuppressWarnings({"unchecked", "null"}) // a null here fails the test
		List<Map<String, Object>> rowValues = (List<Map<String, Object>>) values.get("aggregatedCollection");
		assertEquals(rows.size(), rowValues.size());
		String shown = "<span style=\"\">a</span>";
		String hidden = "<span style=\"display:none;\">a</span>";
		assertEquals(hidden + "&nbsp;" + shown + "&nbsp;" + shown, rowValues.get(0).get("_0"));
		for (int i = 1, l = rowValues.size(); i < l; i++) {
			assertEquals(shown + "&nbsp;" + hidden + "&nbsp;" + shown, rowValues.get(i).get("_0"));
		}
	}

	@Test
	void testViewWithCombo() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		Combo combo = new Combo();
		combo.setBinding("enum3");
		item.setWidget(combo);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
		assertTrue(json.contains("enum3"));
	}

	@Test
	void testViewWithTextArea() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		TextArea ta = new TextArea();
		ta.setBinding("memo");
		item.setWidget(ta);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
		assertTrue(json.contains("memo"));
	}

	@Test
	void testViewWithTabPane() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		TabPane tabPane = new TabPane();
		Tab tab = new Tab();
		tab.setTitle("Details");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		TextField tf = new TextField();
		tf.setBinding("text");
		item.setWidget(tf);
		row.getItems().add(item);
		tab.getContained().add(form);

		tabPane.getTabs().add(tab);
		view.getContained().add(tabPane);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithDataGrid() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		DataGrid grid = new DataGrid();
		grid.setBinding("aggregatedCollection");
		DataGridBoundColumn col = new DataGridBoundColumn();
		col.setBinding("bizKey");
		grid.getColumns().add(col);
		view.getContained().add(grid);

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 1);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	/**
	 * Verifies the instance data gives a value the client shows as markup the sanitiser's HTML, so a stored
	 * entity-encoded tag stays text, and gives a value the client shows as text (an escaped data grid column, which
	 * SmartClient escapes, and its formatted display value) the plain text.
	 */
	@Test
	void valuesShownAsMarkupKeepEncodedTagsAsTextAndValuesShownAsTextArePlainText() throws Exception {
		String hostile = "&lt;img src=x onerror=alert(1)&gt; Tom & Jerry's";
		String html = "&lt;img src&#61;x onerror&#61;alert(1)&gt; Tom &amp; Jerry&#39;s";
		String text = "<img src=x onerror=alert(1)> Tom & Jerry's";

		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");
		DataGrid grid = new DataGrid();
		grid.setBinding(AllAttributesPersistent.aggregatedCollectionPropertyName);
		DataGridBoundColumn escapedColumn = new DataGridBoundColumn();
		escapedColumn.setBinding(AllAttributesPersistent.textPropertyName);
		escapedColumn.setFormatterName(FormatterName.RelaxedHTML);
		grid.getColumns().add(escapedColumn);
		DataGridBoundColumn markupColumn = new DataGridBoundColumn();
		markupColumn.setBinding(AllAttributesPersistent.memoPropertyName);
		markupColumn.setEscape(Boolean.FALSE);
		grid.getColumns().add(markupColumn);
		view.getContained().add(grid);
		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		FormItem item = new FormItem();
		RichText richText = new RichText();
		richText.setBinding(AllAttributesPersistent.markupPropertyName);
		item.setWidget(richText);
		row.getItems().add(item);
		form.getRows().add(row);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		bean.setMarkup(hostile);
		AllAttributesPersistent element = Util.constructRandomInstance(u, m, aapd, 0);
		element.setText(hostile);
		element.setMemo(hostile);
		bean.getAggregatedCollection().clear();
		bean.getAggregatedCollection().add(element);

		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		@SuppressWarnings("unchecked")
		Map<String, Object> values = (Map<String, Object>) JSON.unmarshall(u, vjm.toJSON(ctx, null));
		assertNotNull(values);
		assertEquals(html, values.get(AllAttributesPersistent.markupPropertyName));
		@SuppressWarnings("unchecked")
		List<Map<String, Object>> rows = (List<Map<String, Object>>) values.get(AllAttributesPersistent.aggregatedCollectionPropertyName);
		Map<String, Object> gridRow = rows.get(0);
		assertEquals(text, gridRow.get(AllAttributesPersistent.textPropertyName));
		assertEquals(text, gridRow.get("_display_" + AllAttributesPersistent.textPropertyName));
		assertEquals(html, gridRow.get(AllAttributesPersistent.memoPropertyName));
	}

	@Test
	void testViewWithZoomIn() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		ZoomIn zi = new ZoomIn();
		zi.setBinding("aggregatedAssociation");
		item.setWidget(zi);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 1);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithSpacer() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		Spacer spacer = new Spacer();
		spacer.setPixelWidth(Integer.valueOf(10));
		item.setWidget(spacer);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithColourPicker() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		ColourPicker cp = new ColourPicker();
		cp.setBinding("colour");
		item.setWidget(cp);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
		assertTrue(json.contains("colour"));
	}

	@Test
	void testViewWithRichText() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		RichText rt = new RichText();
		rt.setBinding("markup");
		item.setWidget(rt);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
		assertTrue(json.contains("markup"));
	}

	@Test
	void testViewWithHTML() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		HTML html = new HTML();
		html.setBinding("markup");
		item.setWidget(html);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithPassword() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		Password pw = new Password();
		pw.setBinding("text");
		item.setWidget(pw);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithRadio() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		Radio radio = new Radio();
		radio.setBinding("enum3");
		item.setWidget(radio);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
		assertTrue(json.contains("enum3"));
	}

	@Test
	void testViewWithSlider() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		Slider slider = new Slider();
		slider.setBinding("normalInteger");
		item.setWidget(slider);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithSpinner() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		Spinner spinner = new Spinner();
		spinner.setBinding("normalInteger");
		item.setWidget(spinner);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithLookupDescription() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		LookupDescription ld = new LookupDescription();
		ld.setBinding("aggregatedAssociation");
		item.setWidget(ld);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 1);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
		assertTrue(json.contains("aggregatedAssociation"));
	}

	@Test
	void testViewWithVBox() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		VBox vbox = new VBox();
		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		TextField tf = new TextField();
		tf.setBinding("text");
		item.setWidget(tf);
		row.getItems().add(item);
		vbox.getContained().add(form);
		view.getContained().add(vbox);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithHBox() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		HBox hbox = new HBox();
		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		TextField tf = new TextField();
		tf.setBinding("text");
		item.setWidget(tf);
		row.getItems().add(item);
		hbox.getContained().add(form);
		view.getContained().add(hbox);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithGeometry() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		Geometry g = new Geometry();
		g.setBinding("geometry");
		item.setWidget(g);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithGeometryMap() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		GeometryMap gm = new GeometryMap();
		gm.setBinding("geometry");
		item.setWidget(gm);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithLabel() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		Label label = new Label();
		label.setBinding("text");
		item.setWidget(label);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithProgressBar() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		ProgressBar pb = new ProgressBar();
		pb.setBinding("normalInteger");
		item.setWidget(pb);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithProgressBarEscapesItsValue() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		ProgressBar pb = new ProgressBar();
		pb.setBinding("text");
		item.setWidget(pb);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		bean.setText("<img src=x onerror=alert(1)>");
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);

		// the client displays the value as HTML
		assertFalse(json.contains("<img"), json);
		assertTrue(json.contains("&lt;img"), json);
	}

	@Test
	void testViewWithMapDisplay() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		MapDisplay map = new MapDisplay();
		map.setModelName("testMap");
		view.getContained().add(map);

		// Need a form for the view to be valid
		view.getContained().add(createForm());

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithChart() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Chart chart = new Chart();
		chart.setType(ChartType.bar);
		chart.setModelName("testChart");
		view.getContained().add(chart);

		view.getContained().add(createForm());

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithDynamicImage() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		DynamicImage image = new DynamicImage();
		image.setName("testImage");
		view.getContained().add(image);

		view.getContained().add(createForm());

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithLink() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		Link link = new Link();
		link.setValue("Test Link");
		ExternalReference ref = new ExternalReference();
		ref.setHref("https://example.com");
		link.setReference(ref);
		item.setWidget(link);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithDialogButton() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		DialogButton db = new DialogButton();
		db.setDisplayName("Open Dialog");
		db.setDialogName("testDialog");
		item.setWidget(db);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithActionButtons() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		view.getContained().add(createForm());

		view.putAction(new SaveAction().toMetaDataAction());
		view.putAction(new DeleteAction().toMetaDataAction());
		view.putAction(new OKAction().toMetaDataAction());
		view.putAction(new CancelAction().toMetaDataAction());

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithBlurb() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		Blurb blurb = new Blurb();
		blurb.setMarkup("{bizKey}");
		item.setWidget(blurb);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	/**
	 * An unescaped blurb with no sanitise attribute is sanitised as relaxed, as a binding is, so a user value in it
	 * cannot write an event handler into the page.
	 */
	@Test
	void anUnescapedBlurbWithoutASanitisePolicyIsSanitisedAsRelaxed() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");
		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		Blurb blurb = new Blurb();
		blurb.setMarkup("<p>{text}</p>");
		blurb.setEscape(Boolean.FALSE);
		item.setWidget(blurb);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		bean.setText("<b>Tom</b><img src=x onerror=alert(1)>");
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		@SuppressWarnings("unchecked")
		Map<String, Object> values = (Map<String, Object>) JSON.unmarshall(u, vjm.toJSON(ctx, null));
		assertNotNull(values);
		assertEquals("<p><b>Tom</b><img src=\"x\" /></p>", values.get("_0"));
	}

	@Test
	void testViewWithDataRepeater() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		view.getContained().add(createForm());

		DataRepeater repeater = new DataRepeater();
		repeater.setBinding("aggregatedCollection");
		DataGridBoundColumn col = new DataGridBoundColumn();
		col.setBinding("bizKey");
		repeater.getColumns().add(col);
		view.getContained().add(repeater);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithListGrid() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		view.getContained().add(createForm());

		ListGrid listGrid = new ListGrid();
		listGrid.setQueryName("qExpressionQuery");
		view.getContained().add(listGrid);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}



	@Test
	void testViewWithContentSignature() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		ContentSignature cs = new ContentSignature();
		cs.setBinding("text");
		item.setWidget(cs);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithListMembership() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		ListMembership lm = new ListMembership();
		lm.setBinding("aggregatedCollection");
		lm.setCandidatesHeading("Available");
		lm.setMembersHeading("Selected");
		item.setWidget(lm);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithCheckMembership() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		CheckMembership cm = new CheckMembership();
		cm.setBinding("aggregatedCollection");
		item.setWidget(cm);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithStaticImage() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		StaticImage si = new StaticImage();
		si.setRelativeFile("images/test.png");
		item.setWidget(si);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithLinkExternalReference() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		Link link = new Link();
		ExternalReference ref = new ExternalReference();
		ref.setHref("https://skyve.org");
		link.setReference(ref);
		link.setValue("Skyve");
		item.setWidget(link);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithLinkContentReference() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		Link link = new Link();
		ContentReference ref = new ContentReference();
		ref.setBinding("text");
		link.setReference(ref);
		link.setValue("Download");
		item.setWidget(link);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithLinkReportReference() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		Link link = new Link();
		ReportReference ref = new ReportReference();
		ref.setModuleName("test");
		ref.setDocumentName("AllAttributesPersistent");
		ref.setReportName("TestReport");
		ref.setFormat(ReportFormat.pdf);
		link.setReference(ref);
		link.setValue("Report");
		item.setWidget(link);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithLinkResourceReference() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		Link link = new Link();
		ResourceReference ref = new ResourceReference();
		ref.setRelativeFile("resources/test.pdf");
		link.setReference(ref);
		link.setValue("Resource");
		item.setWidget(link);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithLinkEditViewReference() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		Link link = new Link();
		EditViewReference ref = new EditViewReference();
		ref.setModuleName("test");
		ref.setDocumentName("AllAttributesPersistent");
		link.setReference(ref);
		link.setValue("Edit");
		item.setWidget(link);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithLinkActionReference() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");
		ActionImpl viewAction = new ActionImpl();
		viewAction.setName("testAction");
		viewAction.setResourceName("TestAction");
		view.putAction(viewAction);

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		Link link = new Link();
		ActionReference ref = new ActionReference();
		ref.setActionName("testAction");
		link.setReference(ref);
		link.setValue("Action");
		item.setWidget(link);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithButton() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");
		ActionImpl viewAction = new ActionImpl();
		viewAction.setName("testAction");
		viewAction.setResourceName("TestAction");
		view.putAction(viewAction);

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		Button button = new Button();
		button.setActionName("testAction");
		item.setWidget(button);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithTextFieldSetDisabledEventAction() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		TextField tf = new TextField();
		tf.setBinding("text");
		SetDisabledEventAction setDisabled = new SetDisabledEventAction();
		setDisabled.setBinding("text");
		setDisabled.setXmlDisabledCondition("condition");
		tf.getChangedActions().add(setDisabled);
		item.setWidget(tf);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithTextFieldToggleDisabledEventAction() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		TextField tf = new TextField();
		tf.setBinding("text");
		ToggleDisabledEventAction toggle = new ToggleDisabledEventAction();
		toggle.setBinding("text");
		tf.getChangedActions().add(toggle);
		item.setWidget(tf);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithTextFieldToggleVisibilityEventAction() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		TextField tf = new TextField();
		tf.setBinding("text");
		ToggleVisibilityEventAction toggleVis = new ToggleVisibilityEventAction();
		toggleVis.setBinding("text");
		tf.getChangedActions().add(toggleVis);
		item.setWidget(tf);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithTextFieldSetInvisibleEventAction() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		TextField tf = new TextField();
		tf.setBinding("text");
		SetInvisibleEventAction setInvisible = new SetInvisibleEventAction();
		setInvisible.setBinding("text");
		setInvisible.setXmlInvisibleCondition("condition");
		tf.getChangedActions().add(setInvisible);
		item.setWidget(tf);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithTextFieldServerSideActionEventAction() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");
		ActionImpl viewAction = new ActionImpl();
		viewAction.setName("testAction");
		viewAction.setResourceName("TestAction");
		view.putAction(viewAction);

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		TextField tf = new TextField();
		tf.setBinding("text");
		ServerSideActionEventAction server = new ServerSideActionEventAction();
		server.setActionName("testAction");
		tf.getChangedActions().add(server);
		item.setWidget(tf);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithTextFieldRerenderEventAction() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		TextField tf = new TextField();
		tf.setBinding("text");
		RerenderEventAction rerender = new RerenderEventAction();
		rerender.setClientValidation(Boolean.FALSE);
		tf.getChangedActions().add(rerender);
		item.setWidget(tf);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testToJSONWithRedirectUrl() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");
		view.getContained().add(createForm());

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, "https://skyve.org/redirect");
		assertNotNull(json);
		assertTrue(json.contains("_redirectUrl"));
	}

	@Test
	void testViewWithListGridWithConditions() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		ListGrid lg = new ListGrid();
		lg.setQueryName("qExpressionQuery");
		lg.setXmlDisableAddCondition("condition");
		lg.setXmlDisableEditCondition("condition");
		lg.setXmlDisableZoomCondition("condition");
		lg.setXmlDisableRemoveCondition("condition");
		lg.setSelectedIdBinding("text");
		view.getContained().add(lg);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 1);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithDataGridEditable() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		DataGrid grid = new DataGrid();
		grid.setBinding("aggregatedCollection");
		grid.setEditable(Boolean.TRUE);
		DataGridBoundColumn col = new DataGridBoundColumn();
		col.setBinding("bizKey");
		grid.getColumns().add(col);
		view.getContained().add(grid);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 1);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithDataGridInline() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		DataGrid grid = new DataGrid();
		grid.setBinding("aggregatedCollection");
		grid.setInline(Boolean.TRUE);
		DataGridBoundColumn col = new DataGridBoundColumn();
		col.setBinding("text");
		grid.getColumns().add(col);
		view.getContained().add(grid);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 1);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithDataGridWithConditions() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		DataGrid grid = new DataGrid();
		grid.setBinding("aggregatedCollection");
		grid.setXmlDisableAddCondition("condition");
		grid.setXmlDisableEditCondition("condition");
		grid.setXmlDisableZoomCondition("condition");
		grid.setXmlDisableRemoveCondition("condition");
		DataGridBoundColumn col = new DataGridBoundColumn();
		col.setBinding("bizKey");
		grid.getColumns().add(col);
		view.getContained().add(grid);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 1);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithTextFieldInvisibleCondition() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		TextField tf = new TextField();
		tf.setBinding("text");
		tf.setXmlInvisibleCondition("condition");
		item.setWidget(tf);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithTextFieldDisabledCondition() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		TextField tf = new TextField();
		tf.setBinding("text");
		tf.setXmlDisabledCondition("condition");
		item.setWidget(tf);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithLookupDescriptionWithConditions() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		LookupDescription ld = new LookupDescription();
		ld.setBinding("aggregatedAssociation");
		ld.setDescriptionBinding("aggregatedAssociation_bizKey");
		ld.setXmlDisabledCondition("condition");
		ld.setXmlInvisibleCondition("notCondition");
		item.setWidget(ld);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithListGridForApply() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		ListGrid lg = new ListGrid();
		lg.setQueryName("qExpressionQuery");
		view.getContained().add(lg);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 1);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, true);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithDataGridForApply() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		DataGrid grid = new DataGrid();
		grid.setBinding("aggregatedCollection");
		DataGridBoundColumn col = new DataGridBoundColumn();
		col.setBinding("text");
		grid.getColumns().add(col);
		view.getContained().add(grid);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 1);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, true);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithTabPaneWithConditions() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		TabPane tabPane = new TabPane();
		tabPane.setXmlInvisibleCondition("condition");
		Tab tab = new Tab();
		tab.setTitle("Tab 1");
		tab.setXmlInvisibleCondition("notCondition");
		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		TextField tf = new TextField();
		tf.setBinding("text");
		item.setWidget(tf);
		row.getItems().add(item);
		tab.getContained().add(form);
		tabPane.getTabs().add(tab);
		view.getContained().add(tabPane);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithListQuery() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		ListGrid lg = new ListGrid();
		lg.setQueryName("qExpressionQuery");
		view.getContained().add(lg);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithLookupDescriptionRerenderEventInChangedActions() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		LookupDescription ld = new LookupDescription();
		ld.setBinding("aggregatedAssociation");
		ld.setDescriptionBinding("aggregatedAssociation_bizKey");
		RerenderEventAction rerender = new RerenderEventAction();
		ld.getPickedActions().add(rerender);
		item.setWidget(ld);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithFormItemVisibleConditionOnFormLevel() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		form.setXmlInvisibleCondition("condition");
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		TextField tf = new TextField();
		tf.setBinding("text");
		item.setWidget(tf);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testToJSONIncludesGrowlsWhenContextHasGrowls() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		TextField tf = new TextField();
		tf.setBinding("text");
		item.setWidget(tf);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		// Add a growl to trigger the _growls path (line 330 in ViewJSONManipulator)
		((org.skyve.impl.web.service.smartclient.SmartClientWebContext) ctx).growl(MessageSeverity.info, "Test growl message");
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
		assertTrue(json.contains("_growls"), "JSON should contain _growls key when context has growls: " + json);
	}

	@Test
	void testToJSONIncludesMessagesWhenContextHasMessages() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		TextField tf = new TextField();
		tf.setBinding("text");
		item.setWidget(tf);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		// Add a message to trigger the _messages path (line 334 in ViewJSONManipulator)
		((org.skyve.impl.web.service.smartclient.SmartClientWebContext) ctx).message(MessageSeverity.error, "Test error message");
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
		assertTrue(json.contains("_messages"), "JSON should contain _messages key when context has messages: " + json);
	}

	@Test
	void testViewWithLinkReportWithParameterBinding() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		Link link = new Link();
		link.setValue("Report with Param");
		ReportReference ref = new ReportReference();
		ref.setModuleName("test");
		ref.setDocumentName("AllAttributesPersistent");
		ref.setReportName("testReport");
		ref.setFormat(ReportFormat.pdf);
		// Add a parameter with value binding to test lines 204-207
		ParameterImpl param = new ParameterImpl();
		param.setName("paramName");
		param.setValueBinding("text");
		ref.getParameters().add(param);
		link.setReference(ref);
		item.setWidget(link);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
		assertTrue(json.contains("paramName"), "JSON should contain the parameter name: " + json);
	}

	@Test
	void testViewWithLinkReportWithParameterValue() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		Link link = new Link();
		link.setValue("Report with Param Value");
		ReportReference ref = new ReportReference();
		ref.setModuleName("test");
		ref.setDocumentName("AllAttributesPersistent");
		ref.setReportName("testReport2");
		ref.setFormat(ReportFormat.pdf);
		// Add a parameter with static value (not binding) to test lines 210-212
		ParameterImpl param = new ParameterImpl();
		param.setName("staticParam");
		param.setValue("staticValue");
		ref.getParameters().add(param);
		link.setReference(ref);
		item.setWidget(link);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
		assertTrue(json.contains("staticParam"), "JSON should contain the static parameter name: " + json);
	}

	@Test
	void testViewWithDataGridWithImplicitRemoveAction() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		DataGrid grid = new DataGrid();
		grid.setBinding("aggregatedCollection");
		DataGridBoundColumn col = new DataGridBoundColumn();
		col.setBinding("text");
		grid.getColumns().add(col);

		// Add a link column using ImplicitActionReference with Remove to trigger lines 183-191
		Link link = new Link();
		link.setValue("Remove");
		ImplicitActionReference implicitRef = new ImplicitActionReference();
		implicitRef.setImplicitActionName(ImplicitActionName.Remove);
		link.setReference(implicitRef);

		view.getContained().add(grid);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 1);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithDataGridContainerColumnWithStaticImage() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		DataGrid grid = new DataGrid();
		grid.setBinding("aggregatedCollection");
		DataGridContainerColumn col = new DataGridContainerColumn();
		StaticImage img = new StaticImage();
		img.setRelativeFile("test.png");
		col.getWidgets().add(img);
		grid.getColumns().add(col);
		view.getContained().add(grid);

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 1);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}


	@Test
	void testViewWithDataGridContainerColumnWithBlurb() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		DataGrid grid = new DataGrid();
		grid.setBinding("aggregatedCollection");
		DataGridContainerColumn col = new DataGridContainerColumn();
		Blurb blurb = new Blurb();
		blurb.setMarkup("Test {bizKey}");
		col.getWidgets().add(blurb);
		grid.getColumns().add(col);
		view.getContained().add(grid);

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 1);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithDataGridContainerColumnWithLabel() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		DataGrid grid = new DataGrid();
		grid.setBinding("aggregatedCollection");
		DataGridContainerColumn col = new DataGridContainerColumn();
		Label label = new Label();
		label.setBinding("text");
		col.getWidgets().add(label);
		grid.getColumns().add(col);
		view.getContained().add(grid);

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 1);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithDataGridContainerColumnWithDynamicImage() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		DataGrid grid = new DataGrid();
		grid.setBinding("aggregatedCollection");
		DataGridContainerColumn col = new DataGridContainerColumn();
		DynamicImage di = new DynamicImage();
		di.setName("testImage");
		col.getWidgets().add(di);
		grid.getColumns().add(col);
		view.getContained().add(grid);

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 1);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithTreeGrid() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		TreeGrid treeGrid = new TreeGrid();
		treeGrid.setQueryName("qExpressionQuery");
		view.getContained().add(treeGrid);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 1);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithTreeGridForApply() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		TreeGrid treeGrid = new TreeGrid();
		treeGrid.setQueryName("qExpressionQuery");
		view.getContained().add(treeGrid);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 1);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, true);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithTextFieldForApply() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		TextField tf = new TextField();
		tf.setBinding("text");
		item.setWidget(tf);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 1);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, true);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithCheckBoxForApply() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		CheckBox cb = new CheckBox();
		cb.setBinding("booleanFlag");
		item.setWidget(cb);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 1);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, true);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithComboForApply() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		Combo combo = new Combo();
		combo.setBinding("enum3");
		item.setWidget(combo);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 1);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, true);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithLookupDescriptionForApply() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		LookupDescription ld = new LookupDescription();
		ld.setBinding("aggregatedAssociation");
		item.setWidget(ld);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 1);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, true);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithListRepeater() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		ListRepeater listRepeater = new ListRepeater();
		listRepeater.setQueryName("qExpressionQuery");
		view.getContained().add(listRepeater);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 1);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithTextFieldDisabledAndForApply() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		TextField tf = new TextField();
		tf.setBinding("text");
		tf.setXmlDisabledCondition("true");
		item.setWidget(tf);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 1);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, true);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithListMembershipForApply() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		ListMembership lm = new ListMembership();
		lm.setBinding("aggregatedCollection");
		item.setWidget(lm);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 1);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, true);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithGeometryForApply() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		Geometry geo = new Geometry();
		geo.setBinding("geometry");
		item.setWidget(geo);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 1);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, true);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}



	@Test
	void testViewWithContentSignatureForApply() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		ContentSignature cs = new ContentSignature();
		cs.setBinding("text");
		item.setWidget(cs);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 1);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, true);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithPasswordForApply() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		Password pw = new Password();
		pw.setBinding("text");
		item.setWidget(pw);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 1);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, true);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithRadioForApply() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		Radio radio = new Radio();
		radio.setBinding("enum3");
		item.setWidget(radio);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 1);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, true);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithSliderForApply() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		Slider slider = new Slider();
		slider.setBinding("normalInteger");
		item.setWidget(slider);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 1);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, true);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithSpinnerForApply() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		Spinner spinner = new Spinner();
		spinner.setBinding("normalInteger");
		item.setWidget(spinner);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 1);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, true);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithColourPickerForApply() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		ColourPicker cp = new ColourPicker();
		cp.setBinding("colour");
		item.setWidget(cp);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 1);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, true);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithDataGridBoundColumnWithCheckBox() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		DataGrid grid = new DataGrid();
		grid.setBinding("aggregatedCollection");
		DataGridBoundColumn col = new DataGridBoundColumn();
		col.setBinding("booleanFlag");
		org.skyve.impl.metadata.view.WidgetReference wr = new org.skyve.impl.metadata.view.WidgetReference();
		CheckBox cb = new CheckBox();
		cb.setBinding("booleanFlag");
		wr.setWidget(cb);
		col.setInputWidget(wr);
		grid.getColumns().add(col);
		view.getContained().add(grid);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 1);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithDataGridBoundColumnWithCombo() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		DataGrid grid = new DataGrid();
		grid.setBinding("aggregatedCollection");
		DataGridBoundColumn col = new DataGridBoundColumn();
		col.setBinding("enum3");
		org.skyve.impl.metadata.view.WidgetReference wr = new org.skyve.impl.metadata.view.WidgetReference();
		Combo combo = new Combo();
		combo.setBinding("enum3");
		wr.setWidget(combo);
		col.setInputWidget(wr);
		grid.getColumns().add(col);
		view.getContained().add(grid);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 1);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithDataGridBoundColumnWithLookupDescription() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		DataGrid grid = new DataGrid();
		grid.setBinding("aggregatedCollection");
		DataGridBoundColumn col = new DataGridBoundColumn();
		col.setBinding("aggregatedAssociation");
		org.skyve.impl.metadata.view.WidgetReference wr = new org.skyve.impl.metadata.view.WidgetReference();
		LookupDescription ld = new LookupDescription();
		ld.setBinding("aggregatedAssociation");
		wr.setWidget(ld);
		col.setInputWidget(wr);
		grid.getColumns().add(col);
		view.getContained().add(grid);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 1);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithRichTextForApply() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");

		Form form = new Form();
		form.getColumns().add(new FormColumn());
		FormRow row = new FormRow();
		form.getRows().add(row);
		FormItem item = new FormItem();
		RichText rt = new RichText();
		rt.setBinding("markup");
		item.setWidget(rt);
		row.getItems().add(item);
		view.getContained().add(form);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 1);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, true);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	private static ViewImpl createView() {
		ViewImpl result = new ViewImpl();
		result.setTitle("TEST");

		result.getContained().add(createForm());

		return result;
	}

	private static Form createForm() {
		Form f = new Form();
		f.getColumns().add(new FormColumn());
		f.getColumns().add(new FormColumn());

		FormRow r = new FormRow();
		FormItem i = new FormItem();
		Blurb b = new Blurb();
		b.setMarkup("Test {bizKey}");
		i.setWidget(b);
		r.getItems().add(i);
		f.getRows().add(r);

		r = new FormRow();
		i = new FormItem();
		b = new Blurb();
		b.setMarkup("Test {bizId}");
		i.setWidget(b);
		r.getItems().add(i);
		f.getRows().add(r);

		return f;
	}

	@Test
	void testViewWithAdditionalActionButtons() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");
		view.getContained().add(createForm());

		// Action types not yet covered by testViewWithActionButtons
		BizExportAction exportAction = new BizExportAction();
		exportAction.setClassName("modules.test.ExportAction");
		view.putAction(exportAction.toMetaDataAction());

		BizImportAction importAction = new BizImportAction();
		importAction.setClassName("modules.test.ImportAction");
		view.putAction(importAction.toMetaDataAction());

		DownloadAction downloadAction = new DownloadAction();
		downloadAction.setClassName("modules.test.DownloadAction");
		view.putAction(downloadAction.toMetaDataAction());

		UploadAction uploadAction = new UploadAction();
		uploadAction.setClassName("modules.test.UploadAction");
		view.putAction(uploadAction.toMetaDataAction());

		RemoveAction removeAction = new RemoveAction();
		view.putAction(removeAction.toMetaDataAction());

		ZoomOutAction zoomOutAction = new ZoomOutAction();
		view.putAction(zoomOutAction.toMetaDataAction());

		CustomAction customAction = new CustomAction();
		customAction.setClassName("modules.test.CustomActionClass");
		view.putAction(customAction.toMetaDataAction());

		PrintAction printAction = new PrintAction();
		view.putAction(printAction.toMetaDataAction());

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}

	@Test
	void testViewWithSidebar() throws Exception {
		ViewImpl view = new ViewImpl();
		view.setTitle("TEST");
		view.getContained().add(createForm());

		Sidebar sidebar = new Sidebar();
		view.setSidebar(sidebar);

		AllAttributesPersistent bean = Util.constructRandomInstance(u, m, aapd, 0);
		ViewJSONManipulator vjm = new ViewJSONManipulator(u, m, aapd, view, TEST_UXUI, bean, 0, 0, false);
		vjm.visit();
		AbstractWebContext ctx = mockWebContext();
		ctx.setCurrentBean(bean);
		String json = vjm.toJSON(ctx, null);
		assertNotNull(json);
	}
}
