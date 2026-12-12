package modules.admin.Communication;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;

import java.util.List;

import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.skyve.CORE;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.ValidationException;
import org.skyve.persistence.Persistence;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;

import modules.admin.domain.AdminDocument;
import modules.admin.domain.Communication;
import util.AbstractH2Test;

@SuppressWarnings("static-method")
class CommunicationBizletTest extends AbstractH2Test {

	private static final CommunicationBizlet bizlet = new CommunicationBizlet();

	@Test
	void checkForUnsavedDataWithNoOriginalValuesDoesNotThrow() {
		CommunicationExtension bean = new CommunicationExtension();
		assertDoesNotThrow(() -> CommunicationBizlet.checkForUnsavedData(bean));
	}

	@SuppressWarnings("null") // passes null on purpose
	@Test
	void preRerenderWithModuleNameSourceClearsDocumentName() throws Exception {
		CommunicationExtension bean = new CommunicationExtension();
		bean.setDocumentName("someDocument");
		bizlet.preRerender(Communication.moduleNamePropertyName, bean, null);
		assertNull(bean.getDocumentName());
	}

	@SuppressWarnings("null") // passes null on purpose
	@Test
	void preRerenderWithUnknownSourceDoesNothing() throws Exception {
		CommunicationExtension bean = Assertions.assertDoesNotThrow(CommunicationExtension::new);
		bean.setDocumentName("someDocument");
		bizlet.preRerender("unknownSource", bean, null);
		// document name should be unchanged
	}

	@Test
	void preDeleteWithUnlockedBeanDoesNotThrow() {
		CommunicationExtension bean = new CommunicationExtension();
		// locked is false by default
		assertDoesNotThrow(() -> bizlet.preDelete(bean));
	}

	@Test
	void preDeleteWithLockedBeanThrowsValidationException() {
		CommunicationExtension bean = new CommunicationExtension();
		// isLocked() = isPersisted() && systemUse=true
		bean.setBizVersion(Integer.valueOf(1));
		bean.setSystemUse(Boolean.TRUE);
		assertThrows(ValidationException.class, () -> bizlet.preDelete(bean));
	}

	/** A communication's templates are data, so each refuses a method call in an expression, quoting it escaped. */
	@Test
	void validateRefusesAMethodCallInEachTemplate() throws Exception {
		String refused = "<b>{el:bean.getClass().getName()}</b>";
		CommunicationExtension bean = new CommunicationExtension();
		bean.setSendFrom(refused);
		bean.setSendTo(refused);
		bean.setCcTo(refused);
		bean.setSubject(refused);
		bean.setBody(refused);
		bean.setCalendarTitleExpression(refused);
		bean.setCalendarDescriptionExpression(refused);
		ValidationException e = new ValidationException();

		bizlet.validate(bean, e);

		List<String> properties = List.of(Communication.sendFromPropertyName,
											Communication.sendToPropertyName,
											Communication.ccToPropertyName,
											Communication.subjectPropertyName,
											Communication.bodyPropertyName,
											Communication.calendarTitleExpressionPropertyName,
											Communication.calendarDescriptionExpressionPropertyName);
		List<Message> messages = e.getMessages();
		assertEquals(properties, messages.stream().map(m -> m.getBindings().iterator().next()).toList());
		assertAll(messages.stream().map(m -> (Executable) () -> assertEquals("Expression bean.getClass().getName() is refused in text from data: [unknownMethod] At line 1, column 6: `getClass` is on no type&#39;s list of methods. [unknownMethod] At line 1, column 17: `getName` is on no type&#39;s list of methods; did you mean `getTime`?",
																	m.getText())));
	}

	/** An ordinary template, with bindings, an expression and the special tokens, saves. */
	@Test
	void saveRefusesAMethodCallInTheBodyAndSavesAnOrdinaryTemplate() {
		CommunicationExtension communication = new DataBuilder().fixture(FixtureType.crud).build(AdminDocument.COMMUNICATION);
		communication.setSubject("Hello {contact.name}");
		communication.setBody("Dear {el:bean.contact.name}, see {#url} at {#context}");
		Persistence persistence = CORE.getPersistence();
		CommunicationExtension saved = persistence.save(communication);

		saved.setBody("Dear {el:bean.getClass().getName()}");
		ValidationException e = assertThrows(ValidationException.class, () -> persistence.save(saved));

		assertEquals("Expression bean.getClass().getName() is refused in text from data: [unknownMethod] At line 1, column 6: `getClass` is on no type&#39;s list of methods. [unknownMethod] At line 1, column 17: `getName` is on no type&#39;s list of methods; did you mean `getTime`?",
						e.getMessages().get(0).getText());
	}
}
