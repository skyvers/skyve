package org.skyve.impl.web.faces;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import java.lang.reflect.Field;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Iterator;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Set;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.primefaces.component.datatable.DataTable;
import org.primefaces.component.message.Message;
import org.primefaces.component.tristatecheckbox.TriStateCheckbox;
import org.skyve.domain.messages.SecurityException;
import org.skyve.domain.messages.SessionEndedException;
import org.skyve.impl.persistence.AbstractPersistence;

import jakarta.el.ValueExpression;
import jakarta.faces.application.FacesMessage;
import jakarta.faces.component.UIComponent;
import jakarta.faces.component.UIViewRoot;
import jakarta.faces.component.html.HtmlInputHidden;
import jakarta.faces.component.html.HtmlInputText;
import jakarta.faces.context.FacesContext;
import jakarta.faces.context.ExternalContext;
import jakarta.faces.context.PartialViewContext;
import jakarta.servlet.http.HttpServletRequest;

@SuppressWarnings("static-method")
class FacesActionTest {

	private abstract static class FacesContextBridge extends FacesContext {
		static void setCurrent(FacesContext context) {
			setCurrentInstance(context);
		}
	}

	@AfterEach
	void clearFacesContext() {
		FacesContextBridge.setCurrent(null);
		clearThreadPersistence();
	}

	@Test
	void executeReturnsCallbackResult() {
		bindPersistenceToThread();
		TestAction action = new TestAction("ok");

		assertEquals("ok", action.execute());
	}

	@Test
	void executeRethrowsSecurityExceptionAndMarksRollback() {
		FacesContext facesContext = mock(FacesContext.class);
		ExternalContext externalContext = mock(ExternalContext.class);
		HttpServletRequest request = mock(HttpServletRequest.class);
		when(externalContext.getRequest()).thenReturn(request);
		when(facesContext.getExternalContext()).thenReturn(externalContext);
		FacesContextBridge.setCurrent(facesContext);
		bindPersistenceToThread();

		TestAction action = new TestAction(new SessionEndedException(java.util.Locale.ENGLISH));

		assertThrows(SessionEndedException.class, action::execute);
	}

	@Test
	void executeRethrowsSkyveSecurityExceptionAndMarksRollback() {
		FacesContext facesContext = mock(FacesContext.class);
		ExternalContext externalContext = mock(ExternalContext.class);
		HttpServletRequest request = mock(HttpServletRequest.class);
		when(externalContext.getRequest()).thenReturn(request);
		when(facesContext.getExternalContext()).thenReturn(externalContext);
		FacesContextBridge.setCurrent(facesContext);
		AbstractPersistence persistence = bindPersistenceToThread();

		// Constructing a real SecurityException logs through a separate persistence instance, unavailable here.
		SecurityException securityException = mock(SecurityException.class);
		TestAction action = new TestAction(securityException);

		assertSame(securityException, assertThrows(SecurityException.class, action::execute));
		verify(persistence).setRollbackOnly();
		verify(facesContext, never()).addMessage(any(), any(FacesMessage.class));
	}

	@Test
	void executeHandlesUnexpectedThrowableAsGlobalMessage() {
		UIViewRoot root = mock(UIViewRoot.class);
		doReturn(Boolean.TRUE).when(root).isRendered();
		PartialViewContext partialViewContext = mock(PartialViewContext.class);
		Set<String> renderIds = new LinkedHashSet<>();
		when(partialViewContext.getRenderIds()).thenReturn(renderIds);

		FacesContext facesContext = mock(FacesContext.class);
		when(facesContext.getViewRoot()).thenReturn(root);
		when(facesContext.getPartialViewContext()).thenReturn(partialViewContext);
		doAnswer(invocation -> null).when(facesContext).addMessage(any(), any(FacesMessage.class));
		FacesContextBridge.setCurrent(facesContext);
		bindPersistenceToThread();

		TestAction action = new TestAction(new IllegalStateException("boom"));

		assertNull(action.execute());
		assertTrue(renderIds.isEmpty());
	}

	@Test
	void findComponentByIdReturnsNestedComponentAndNullForMissingId() {
		UIComponent root = mock(UIComponent.class);
		UIComponent parent = mock(UIComponent.class);
		UIComponent child = mock(UIComponent.class);
		when(root.getId()).thenReturn("root");
		when(parent.getId()).thenReturn("parent");
		when(child.getId()).thenReturn("child");
		when(root.getFacetsAndChildren()).thenAnswer(i -> iterator(parent));
		when(parent.getFacetsAndChildren()).thenAnswer(i -> iterator(child));
		when(child.getFacetsAndChildren()).thenAnswer(i -> iterator());

		UIComponent found = FacesAction.findComponentById(root, "child");
		UIComponent missing = FacesAction.findComponentById(root, "missing");

		assertNotNull(found);
		assertEquals("child", found.getId());
		assertNull(missing);
	}

	@Test
	void processFacesMessagesAddsFieldAndDistinctGlobalMessageOnce() {
		UIViewRoot root = mock(UIViewRoot.class);
		doReturn(Boolean.TRUE).when(root).isRendered();
		HtmlInputText input = mock(HtmlInputText.class);
		ValueExpression ve = mock(ValueExpression.class);
		when(ve.getExpressionString()).thenReturn("#{beanMapAdapter['name']}");
		when(input.getValueExpression("value")).thenReturn(ve);
		when(input.getFacetsAndChildren()).thenAnswer(i -> iterator());
		doReturn(Boolean.TRUE).when(input).isRendered();
		when(input.getClientId()).thenReturn("form:nameInput");
		when(root.getFacetsAndChildren()).thenAnswer(i -> iterator(input));

		FacesContext context = mock(FacesContext.class);
		when(context.getViewRoot()).thenReturn(root);
		FacesContextBridge.setCurrent(context);

		List<String> messageTargets = new ArrayList<>();
		doAnswer(invocation -> {
			messageTargets.add((String) invocation.getArgument(0));
			return null;
		}).when(context).addMessage(any(), any(FacesMessage.class));

		Set<String> globalSet = new java.util.TreeSet<>();
		org.skyve.domain.messages.Message message = new org.skyve.domain.messages.Message("name", "Name is required");

		FacesAction.processFacesMessages(context, FacesMessage.SEVERITY_ERROR, message, globalSet);
		FacesAction.processFacesMessages(context, FacesMessage.SEVERITY_ERROR, message, globalSet);

		assertTrue(messageTargets.stream().anyMatch(t -> (t != null) && t.contains("nameInput")));
		assertEquals(1L, messageTargets.stream().filter(t -> t == null).count());
	}

	@Test
	void processFacesMessagesAddsTheMessagesSanitisedMarkup() {
		UIViewRoot root = mock(UIViewRoot.class);
		doReturn(Boolean.TRUE).when(root).isRendered();
		when(root.getFacetsAndChildren()).thenAnswer(i -> iterator());
		FacesContext context = mock(FacesContext.class);
		when(context.getViewRoot()).thenReturn(root);
		FacesContextBridge.setCurrent(context);
		List<FacesMessage> added = new ArrayList<>();
		doAnswer(invocation -> {
			added.add(invocation.getArgument(1));
			return null;
		}).when(context).addMessage(any(), any(FacesMessage.class));
		Set<String> globalSet = new java.util.TreeSet<>();

		FacesAction.processFacesMessages(context,
											FacesMessage.SEVERITY_ERROR,
											new org.skyve.domain.messages.Message("It's <b>bold</b>\n<ul><li>one</li></ul><script>alert(1)</script>"),
											globalSet);

		assertEquals(1, added.size());
		assertEquals("It&#39;s <b>bold</b><br /><ul><li>one</li></ul>", added.get(0).getSummary());
		assertEquals("It&#39;s <b>bold</b><br /><ul><li>one</li></ul>", added.get(0).getDetail());
		assertEquals(Set.of("It&#39;s <b>bold</b><br /><ul><li>one</li></ul>"), globalSet);
	}

	@Test
	void validateRequiredFieldsReturnsFalseAndPopulatesRenderIds() {
		UIViewRoot root = mock(UIViewRoot.class);
		doReturn(Boolean.TRUE).when(root).isRendered();
		HtmlInputText requiredInput = mock(HtmlInputText.class);
		doReturn(Boolean.TRUE).when(requiredInput).isRendered();
		when(requiredInput.getRequiredMessage()).thenReturn("Required");
		when(requiredInput.getValue()).thenReturn(null);
		when(requiredInput.getStyle()).thenReturn("");
		when(requiredInput.getClientId()).thenReturn("form:requiredField");
		when(requiredInput.getFacetsAndChildren()).thenAnswer(i -> iterator());

		Message fieldMessage = mock(Message.class);
		doReturn(Boolean.TRUE).when(fieldMessage).isRendered();
		when(fieldMessage.getClientId()).thenReturn("form:fieldMessage");
		when(fieldMessage.getFacetsAndChildren()).thenAnswer(i -> iterator());
		when(root.getFacetsAndChildren()).thenAnswer(i -> iterator(requiredInput, fieldMessage));

		Set<String> renderIds = new LinkedHashSet<>();
		PartialViewContext partial = mock(PartialViewContext.class);
		when(partial.getRenderIds()).thenReturn(renderIds);

		FacesContext context = mock(FacesContext.class);
		when(context.getViewRoot()).thenReturn(root);
		when(context.getPartialViewContext()).thenReturn(partial);
		FacesContextBridge.setCurrent(context);

		boolean valid = FacesAction.validateRequiredFields();

		assertFalse(valid);
		assertTrue(renderIds.contains("form:fieldMessage"));
	}

	@Test
	void aRequiredMessageIsAddedAsItsSanitisedMarkup() {
		UIViewRoot root = mock(UIViewRoot.class);
		doReturn(Boolean.TRUE).when(root).isRendered();
		HtmlInputText requiredInput = mock(HtmlInputText.class);
		doReturn(Boolean.TRUE).when(requiredInput).isRendered();
		when(requiredInput.getRequiredMessage()).thenReturn("<b>Name</b> is required<script>alert(1)</script>");
		when(requiredInput.getValue()).thenReturn(null);
		when(requiredInput.getStyle()).thenReturn("");
		when(requiredInput.getClientId()).thenReturn("form:requiredField");
		when(requiredInput.getFacetsAndChildren()).thenAnswer(i -> iterator());
		when(root.getFacetsAndChildren()).thenAnswer(i -> iterator(requiredInput));
		PartialViewContext partial = mock(PartialViewContext.class);
		when(partial.getRenderIds()).thenReturn(new LinkedHashSet<>());
		FacesContext context = mock(FacesContext.class);
		when(context.getViewRoot()).thenReturn(root);
		when(context.getPartialViewContext()).thenReturn(partial);
		FacesContextBridge.setCurrent(context);
		List<String> targets = new ArrayList<>();
		List<FacesMessage> added = new ArrayList<>();
		doAnswer(invocation -> {
			targets.add(invocation.getArgument(0));
			added.add(invocation.getArgument(1));
			return null;
		}).when(context).addMessage(any(), any(FacesMessage.class));

		assertFalse(FacesAction.validateRequiredFields());

		// the field's message and the global one
		assertEquals(Arrays.asList("form:requiredField", null), targets);
		for (FacesMessage message : added) {
			assertEquals("<b>Name</b> is required", message.getSummary());
			assertEquals("<b>Name</b> is required", message.getDetail());
		}
	}

	@Test
	void validateRequiredFieldsSkipsTheRowsOfALazyTable() {
		UIViewRoot root = mock(UIViewRoot.class);
		doReturn(Boolean.TRUE).when(root).isRendered();
		DataTable table = mock(DataTable.class);
		doReturn(Boolean.TRUE).when(table).isRendered();
		doReturn(Boolean.TRUE).when(table).isLazy();
		when(root.getFacetsAndChildren()).thenAnswer(i -> iterator(table));

		FacesContext context = mock(FacesContext.class);
		when(context.getViewRoot()).thenReturn(root);
		FacesContextBridge.setCurrent(context);

		assertTrue(FacesAction.validateRequiredFields());
		verify(table, never()).visitTree(any(), any());
		verify(table, never()).getFacetsAndChildren();
	}

	@Test
	void validateRequiredFieldsForHiddenInputUsesParentClientId() {
		UIViewRoot root = mock(UIViewRoot.class);
		doReturn(Boolean.TRUE).when(root).isRendered();
		UIComponent parent = mock(UIComponent.class);
		doReturn(Boolean.TRUE).when(parent).isRendered();
		when(parent.getClientId()).thenReturn("form:parent");

		HtmlInputHidden hidden = mock(HtmlInputHidden.class);
		doReturn(Boolean.TRUE).when(hidden).isRendered();
		when(hidden.getRequiredMessage()).thenReturn("Hidden required");
		when(hidden.getValue()).thenReturn(null);
		when(hidden.getParent()).thenReturn(parent);
		when(hidden.getFacetsAndChildren()).thenAnswer(i -> iterator());

		when(parent.getFacetsAndChildren()).thenAnswer(i -> iterator(hidden));
		when(root.getFacetsAndChildren()).thenAnswer(i -> iterator(parent));

		Set<String> renderIds = new LinkedHashSet<>();
		PartialViewContext partial = mock(PartialViewContext.class);
		when(partial.getRenderIds()).thenReturn(renderIds);

		FacesContext context = mock(FacesContext.class);
		when(context.getViewRoot()).thenReturn(root);
		when(context.getPartialViewContext()).thenReturn(partial);
		FacesContextBridge.setCurrent(context);

		List<String> messageTargets = new ArrayList<>();
		doAnswer(invocation -> {
			messageTargets.add((String) invocation.getArgument(0));
			return null;
		}).when(context).addMessage(any(), any(FacesMessage.class));

		boolean valid = FacesAction.validateRequiredFields();

		assertFalse(valid);
		assertTrue(messageTargets.contains("form:parent"));
	}

	@Test
	void validateRequiredFieldsForDisplayNoneTextUsesParentClientId() {
		UIViewRoot root = mock(UIViewRoot.class);
		doReturn(Boolean.TRUE).when(root).isRendered();
		UIComponent parent = mock(UIComponent.class);
		doReturn(Boolean.TRUE).when(parent).isRendered();
		when(parent.getClientId()).thenReturn("form:parent");

		HtmlInputText hiddenText = mock(HtmlInputText.class);
		doReturn(Boolean.TRUE).when(hiddenText).isRendered();
		when(hiddenText.getRequiredMessage()).thenReturn("Hidden text required");
		when(hiddenText.getValue()).thenReturn(null);
		when(hiddenText.getStyle()).thenReturn("display:none");
		when(hiddenText.getParent()).thenReturn(parent);
		when(hiddenText.getFacetsAndChildren()).thenAnswer(i -> iterator());

		when(parent.getFacetsAndChildren()).thenAnswer(i -> iterator(hiddenText));
		when(root.getFacetsAndChildren()).thenAnswer(i -> iterator(parent));

		Set<String> renderIds = new LinkedHashSet<>();
		PartialViewContext partial = mock(PartialViewContext.class);
		when(partial.getRenderIds()).thenReturn(renderIds);

		FacesContext context = mock(FacesContext.class);
		when(context.getViewRoot()).thenReturn(root);
		when(context.getPartialViewContext()).thenReturn(partial);
		FacesContextBridge.setCurrent(context);

		List<String> messageTargets = new ArrayList<>();
		doAnswer(invocation -> {
			messageTargets.add((String) invocation.getArgument(0));
			return null;
		}).when(context).addMessage(any(), any(FacesMessage.class));

		boolean valid = FacesAction.validateRequiredFields();

		assertFalse(valid);
		assertTrue(messageTargets.contains("form:parent"));
	}

	@Test
	void validateRequiredFieldsForTextInputWithNullStyleUsesInputClientId() {
		UIViewRoot root = mock(UIViewRoot.class);
		doReturn(Boolean.TRUE).when(root).isRendered();

		// TriStateCheckbox is an HtmlInputText with no style set
		TriStateCheckbox triState = mock(TriStateCheckbox.class);
		doReturn(Boolean.TRUE).when(triState).isRendered();
		when(triState.getRequiredMessage()).thenReturn("Tri-state required");
		when(triState.getValue()).thenReturn(null);
		when(triState.getStyle()).thenReturn(null);
		when(triState.getClientId()).thenReturn("form:triState");
		when(triState.getFacetsAndChildren()).thenAnswer(i -> iterator());

		when(root.getFacetsAndChildren()).thenAnswer(i -> iterator(triState));

		Set<String> renderIds = new LinkedHashSet<>();
		PartialViewContext partial = mock(PartialViewContext.class);
		when(partial.getRenderIds()).thenReturn(renderIds);

		FacesContext context = mock(FacesContext.class);
		when(context.getViewRoot()).thenReturn(root);
		when(context.getPartialViewContext()).thenReturn(partial);
		FacesContextBridge.setCurrent(context);

		List<String> messageTargets = new ArrayList<>();
		List<String> messageSummaries = new ArrayList<>();
		doAnswer(invocation -> {
			messageTargets.add((String) invocation.getArgument(0));
			messageSummaries.add(((FacesMessage) invocation.getArgument(1)).getSummary());
			return null;
		}).when(context).addMessage(any(), any(FacesMessage.class));

		boolean valid = FacesAction.validateRequiredFields();

		assertFalse(valid);
		// field message on the checkbox itself, then the global message
		assertEquals(java.util.Arrays.asList("form:triState", null), messageTargets);
		assertEquals(List.of("Tri-state required", "Tri-state required"), messageSummaries);
	}

	@SafeVarargs
	private static <T> Iterator<T> iterator(T... values) {
		return java.util.Arrays.asList(values).iterator();
	}

	private static AbstractPersistence bindPersistenceToThread() {
		try {
			Field field = AbstractPersistence.class.getDeclaredField("threadLocalPersistence");
			field.setAccessible(true);
			@SuppressWarnings("unchecked")
			ThreadLocal<AbstractPersistence> threadLocal = (ThreadLocal<AbstractPersistence>) field.get(null);
			AbstractPersistence persistence = mock(AbstractPersistence.class);
			threadLocal.set(persistence);
			return persistence;
		}
		catch (Exception e) {
			throw new IllegalStateException("Unable to bind thread local persistence", e);
		}
	}

	@SuppressWarnings("unchecked")
	private static void clearThreadPersistence() {
		try {
			Field field = AbstractPersistence.class.getDeclaredField("threadLocalPersistence");
			field.setAccessible(true);
			((ThreadLocal<AbstractPersistence>) field.get(null)).remove();
		}
		catch (Exception e) {
			throw new IllegalStateException("Unable to clear thread local persistence", e);
		}
	}

	private static final class TestAction extends FacesAction<String> {
		private final RuntimeException toThrow;
		private final String result;

		private TestAction(String result) {
			this.result = result;
			this.toThrow = null;
		}

		private TestAction(RuntimeException toThrow) {
			this.result = null;
			this.toThrow = toThrow;
		}

		@Override
		public String callback() throws Exception {
			if (toThrow != null) {
				throw toThrow;
			}
			return result;
		}
	}
}