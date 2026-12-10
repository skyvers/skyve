package org.skyve.impl.web.service.agent;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.util.List;
import java.util.Map;
import java.util.Set;

import org.junit.jupiter.api.Test;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.model.Attribute.Sensitivity;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.model.document.Relation;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.module.Module.DocumentRef;
import org.skyve.metadata.router.UxUi;
import org.skyve.metadata.user.User;
import org.skyve.metadata.user.UserAccess;

/**
 * Tests what of {@value AgentToolNames#DESCRIBE_DOCUMENT} no document of the H2 tests' customer reaches, with mocked
 * metadata: a relation to a document the user cannot see does not name it, and a bizKey whose expression names a
 * {@code secret} attribute, at any step of a binding, or that cannot be checked, is left out.
 * {@code AgentDiscoveryH2Test} tests the tool through real metadata.
 */
@SuppressWarnings("static-method") // JUnit test methods are instance methods
class AgentDiscoveryTest {
	private static final String SHOWN = "shown";
	private static final String HIDDEN = "hidden";
	private static final String DOCUMENT = "Shown";

	@Test
	void aRelationToADocumentTheUserCannotSeeDoesNotNameIt() {
		Metadata metadata = new Metadata("{code}");

		Map<String, Object> answer = metadata.describe();

		Map<?, ?> hidden = attribute(answer, "hiddenThing");
		Map<?, ?> shown = attribute(answer, "shownThing");
		assertAll(() -> assertEquals("association", hidden.get("type")),
					() -> assertFalse(hidden.containsKey("document"), hidden.toString()),
					() -> assertFalse(hidden.containsKey("module"), hidden.toString()),
					() -> assertEquals(DOCUMENT, shown.get("document"), "a document the user can see is named"),
					() -> assertEquals(SHOWN, shown.get("module")));
	}

	@Test
	void aBizKeyThatNamesASecretAttributeIsLeftOut() {
		assertAll(() -> assertEquals("{code} of {shownThing.code}", new Metadata("{code} of {shownThing.code}").describe().get("bizKey")),
					() -> assertEquals("Password", new Metadata("Password").describe().get("bizKey"), "a literal names nothing"),
					() -> assertFalse(new Metadata("{code} {password}").describe().containsKey("bizKey"), "secret"),
					() -> assertFalse(new Metadata("{shownThing.password}").describe().containsKey("bizKey"), "secret, a step on"),
					() -> assertFalse(new Metadata("{el:bean.password}").describe().containsKey("bizKey"), "secret, in EL"),
					() -> assertFalse(new Metadata("{viewOnly}").describe().containsKey("bizKey"), "for views only"));
	}

	/**
	 * The check fails closed: what it cannot resolve is not described. A binding through an index, one that does not
	 * resolve, and an expression prefix it does not know (a project's evaluator) leave the bizKey out; Skyve's
	 * implicit expressions, the prefixes that read no value of the bean, and a formatter suffix do not.
	 */
	@Test
	void aBizKeyThatCannotBeCheckedIsLeftOut() {
		assertAll(() -> assertFalse(described("{shownThing[0].password}"), "an index"),
					() -> assertFalse(described("{el:bean.shownThing[0].password}"), "an index in EL, where bean.shownThing resolves"),
					() -> assertFalse(described("{code} {nothingLikeIt}"), "a binding that does not resolve"),
					() -> assertFalse(described("{el:bean.nothingLikeIt}"), "an EL binding that does not resolve"),
					() -> assertFalse(described("{bean:password}"), "secret, with the bean prefix"),
					() -> assertTrue(described("{bean:code}")),
					() -> assertFalse(described("{custom:code}"), "a prefix of a project's own evaluator"),
					() -> assertTrue(described("{el:bean.code}")),
					() -> assertTrue(described("{code|Uppercase} by {USER} on {DATE}")),
					() -> assertTrue(described("{i18n:some.key} {disp:password} {role:admin.BasicUser}")));
	}

	@Test
	void aBizKeyWithNoExpressionIsDescribed() {
		Metadata metadata = new Metadata(null);

		assertAll(() -> assertTrue(AgentDiscovery.isBizKeyDescribed(metadata.customer, metadata.document)),
					() -> assertFalse(metadata.describe().containsKey("bizKey")));
	}

	/**
	 * A user who can see one module, {@value #SHOWN}, with one document, {@value #DOCUMENT}, which has a text
	 * {@code code}, a secret {@code password}, a view-only {@code viewOnly}, an association {@code shownThing} to
	 * itself and an association {@code hiddenThing} to a document of the module {@value #HIDDEN}, which the user cannot
	 * see.
	 */
	private static final class Metadata {
		private final Customer customer = mock(Customer.class);
		private final Module module = mock(Module.class);
		private final Document document = mock(Document.class);
		private final User user = mock(User.class);

		Metadata(String bizKeyExpression) {
			Document hidden = mock(Document.class);
			when(hidden.getName()).thenReturn("Hidden");
			when(hidden.getOwningModuleName()).thenReturn(HIDDEN);

			when(document.getName()).thenReturn(DOCUMENT);
			when(document.getOwningModuleName()).thenReturn(SHOWN);
			when(document.getBizKeyExpression()).thenReturn(bizKeyExpression);
			Attribute code = attribute("code", AttributeType.text);
			Attribute password = attribute("password", AttributeType.text);
			when(password.getSensitivity()).thenReturn(Sensitivity.secret);
			Attribute viewOnly = attribute("viewOnly", AttributeType.text);
			when(viewOnly.getUsage()).thenReturn(Attribute.UsageType.view);
			Relation shownThing = relation("shownThing", DOCUMENT);
			Relation hiddenThing = relation("hiddenThing", "Hidden");
			doReturn(List.of(code, shownThing, hiddenThing)).when(document).getAllAttributes(customer);

			when(module.getName()).thenReturn(SHOWN);
			when(module.getDocumentRefs()).thenReturn(Map.of(DOCUMENT, mock(DocumentRef.class)));
			when(module.getDocument(customer, DOCUMENT)).thenReturn(document);
			when(module.getDocument(customer, "Hidden")).thenReturn(hidden);
			when(customer.getModule(SHOWN)).thenReturn(module);
			when(customer.getModules()).thenReturn(List.of());

			when(user.getCustomer()).thenReturn(customer);
			when(user.getAccessibleModuleNames()).thenReturn(Set.of(SHOWN));
			doReturn(Boolean.TRUE).when(user).canReadDocument(any());
			doReturn(Boolean.TRUE).when(user).canAccess(UserAccess.singular(SHOWN, DOCUMENT), UxUi.AGENT_NAME);
			doReturn(Boolean.TRUE).when(user).canAccess(UserAccess.singular(HIDDEN, "Hidden"), UxUi.AGENT_NAME);
		}

		/**
		 * Describes the document as the user's agent.
		 */
		Map<String, Object> describe() {
			return new AgentDiscovery(user).describeDocument(Map.of("module", SHOWN, "document", DOCUMENT));
		}

		/**
		 * An attribute of the document, resolvable by name in a binding.
		 */
		private Attribute attribute(String name, AttributeType type) {
			Attribute result = mock(Attribute.class);
			when(result.getName()).thenReturn(name);
			when(result.getAttributeType()).thenReturn(type);
			doReturn(String.class).when(result).getImplementingType();
			when(document.getAttribute(name)).thenReturn(result);
			return result;
		}

		/**
		 * An association of the document to another, resolvable by name in a binding.
		 */
		private Relation relation(String name, String documentName) {
			Relation result = mock(Relation.class);
			when(result.getName()).thenReturn(name);
			when(result.getAttributeType()).thenReturn(AttributeType.association);
			when(result.getDocumentName()).thenReturn(documentName);
			when(document.getAttribute(name)).thenReturn(result);
			return result;
		}
	}

	/**
	 * Indicates whether the document's bizKey is described with an expression.
	 */
	private static boolean described(String bizKeyExpression) {
		return new Metadata(bizKeyExpression).describe().containsKey("bizKey");
	}

	/**
	 * An attribute of a description, by name.
	 */
	private static Map<?, ?> attribute(Map<String, Object> answer, String name) {
		for (Object attribute : (List<?>) answer.get("attributes")) {
			if (name.equals(((Map<?, ?>) attribute).get("name"))) {
				return (Map<?, ?>) attribute;
			}
		}
		throw new AssertionError("No attribute " + name);
	}
}
