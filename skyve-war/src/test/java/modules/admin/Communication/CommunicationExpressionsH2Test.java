package modules.admin.Communication;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.List;
import java.util.Map;
import java.util.function.BiConsumer;
import java.util.regex.Pattern;
import java.util.stream.Stream;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.skyve.CORE;
import org.skyve.domain.messages.DomainException;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.ValidationException;
import org.skyve.domain.types.DateTime;
import org.skyve.persistence.Persistence;
import org.skyve.util.CommunicationUtil;
import org.skyve.util.CommunicationUtil.ResponseMode;
import org.skyve.util.CommunicationUtil.RunMode;
import org.skyve.util.DataBuilder;
import org.skyve.util.test.SkyveFixture.FixtureType;

import jakarta.inject.Inject;
import modules.admin.Contact.ContactExtension;
import modules.admin.User.UserService;
import modules.admin.UserProxy.UserProxyExtension;
import modules.admin.domain.AdminDocument;
import modules.admin.domain.Communication;
import util.AbstractH2Test;

/**
 * Each text of a communication that is formatted as data (the sender, the addressees and their overrides, the
 * subject and body, and the calendar texts) is refused by the EL gate when it is saved, when
 * it is validated and when the communication is sent; the overrides are transient, so they have no save path.
 */
class CommunicationExpressionsH2Test extends AbstractH2Test {
	/** A method call on the bean, which the gate refuses in text from data. */
	private static final String REFUSED = "Dear {el:bean.getClass()}";
	/**
	 * The start of the gate's refusal of {@link #REFUSED}, with its rule: a method call on the bean where the text is
	 * read against a document, and a method on no type's list where it is read against none.
	 */
	private static final Pattern REFUSAL = Pattern.compile("Expression bean\\.getClass\\(\\) is refused in text from data: \\[(beanMethod|unknownMethod)\\] At line 1, column 6: ");

	/** The persistent texts, each with its setter. */
	private static final Map<String, BiConsumer<CommunicationExtension, String>> SAVED =
			Map.<String, BiConsumer<CommunicationExtension, String>> of(Communication.sendFromPropertyName, CommunicationExtension::setSendFrom,
																		Communication.sendToPropertyName, CommunicationExtension::setSendTo,
																		Communication.ccToPropertyName, CommunicationExtension::setCcTo,
																		Communication.subjectPropertyName, CommunicationExtension::setSubject,
																		Communication.bodyPropertyName, CommunicationExtension::setBody,
																		Communication.calendarTitleExpressionPropertyName, CommunicationExtension::setCalendarTitleExpression,
																		Communication.calendarDescriptionExpressionPropertyName, CommunicationExtension::setCalendarDescriptionExpression);

	/** The transient overrides, which are only sent. */
	private static final Map<String, BiConsumer<CommunicationExtension, String>> SENT_ONLY =
			Map.<String, BiConsumer<CommunicationExtension, String>> of(Communication.sendToOverridePropertyName, CommunicationExtension::setSendToOverride,
																		Communication.ccToOverridePropertyName, CommunicationExtension::setCcToOverride);

	/** Finds the current user's proxy. */
	@Inject
	private UserService userService;

	/** Builds the fixtures. */
	private DataBuilder db;
	/** The current user's contact, which a communication is sent about, as a tagged item would be. */
	private ContactExtension contact;

	/**
	 * Makes the data builder, and gives the current user a contact with an email, which sending needs.
	 */
	@BeforeEach
	void currentUserWithAContact() {
		db = new DataBuilder().fixture(FixtureType.crud);
		UserProxyExtension proxy = userService.currentAdminUserProxy();
		if (proxy == null) {
			proxy = db.build(AdminDocument.USER_PROXY);
			proxy.setBizId(CORE.getPersistence().getUser().getId());
		}
		ContactExtension userContact = proxy.getContact();
		if (userContact == null) {
			userContact = db.build(AdminDocument.CONTACT);
		}
		userContact.setEmail1("user@example.com");
		contact = CORE.getPersistence().save(userContact);
		proxy.setContact(contact);
		CORE.getPersistence().save(proxy);
	}

	/**
	 * Saving a communication refuses a method call in each persistent text, on that text's binding.
	 */
	@Test
	void eachSavedTextIsRefusedOnSave() {
		Persistence persistence = CORE.getPersistence();
		assertAll(SAVED.entrySet().stream().map(entry -> (Executable) () -> {
			CommunicationExtension communication = ordinary();
			entry.getValue().accept(communication, REFUSED);
			String binding = entry.getKey();
			Message message = assertThrows(ValidationException.class, () -> persistence.save(communication), binding).getMessages().get(0);
			String text = message.getText();
			assertAll(() -> assertEquals(binding, message.getBindings().iterator().next(), binding),
						() -> assertTrue(REFUSAL.matcher(text).lookingAt(), binding + ": " + text));
		}));
	}

	/**
	 * Validating a communication refuses a method call in each persistent text, on that text's binding.
	 */
	@Test
	void eachSavedTextIsRefusedOnValidation() {
		CommunicationBizlet bizlet = new CommunicationBizlet();
		assertAll(SAVED.entrySet().stream().map(entry -> (Executable) () -> {
			CommunicationExtension communication = ordinary();
			entry.getValue().accept(communication, REFUSED);
			String binding = entry.getKey();
			ValidationException e = new ValidationException();
			bizlet.validate(communication, e);
			List<Message> messages = e.getMessages();
			Message message = messages.get(0);
			String text = message.getText();
			assertAll(() -> assertEquals(1, messages.size(), binding),
						() -> assertEquals(binding, message.getBindings().iterator().next(), binding),
						() -> assertTrue(REFUSAL.matcher(text).lookingAt(), binding + ": " + text));
		}));
	}

	/**
	 * Sending a communication about a contact, in test mode, refuses a method call in each text it formats, the
	 * overrides included, before it evaluates any of it; an ordinary communication sends.
	 */
	@Test
	void eachTextIsRefusedWhenSent() {
		CommunicationExtension ordinary = ordinary();
		Executable sends = () -> CommunicationUtil.send(ordinary, RunMode.TEST, ResponseMode.EXPLICIT, null, contact);
		assertAll(sends);
		assertAll(Stream.concat(SAVED.entrySet().stream(), SENT_ONLY.entrySet().stream()).map(entry -> (Executable) () -> {
			CommunicationExtension communication = ordinary();
			entry.getValue().accept(communication, REFUSED);
			String binding = entry.getKey();
			String message = assertThrows(DomainException.class,
											() -> CommunicationUtil.send(communication, RunMode.TEST, ResponseMode.EXPLICIT, null, contact),
											binding).getMessage();
			assertTrue(REFUSAL.matcher(message).lookingAt(), binding + ": " + message);
		}));
	}

	/**
	 * Returns a new communication of ordinary texts, with a calendar, that validates and sends.
	 *
	 * @return the communication
	 */
	private CommunicationExtension ordinary() {
		CommunicationExtension result = db.build(AdminDocument.COMMUNICATION);
		result.setSendFrom("sender@example.com");
		result.setSendTo("to@example.com");
		result.setSendToOverride(null);
		result.setCcTo(null);
		result.setCcToOverride(null);
		result.setSubject("Subject");
		result.setBody("Body");
		result.setTemplate(null);
		result.setIncludeCalendar(Boolean.TRUE);
		result.setCalendarTitleExpression("Title");
		result.setCalendarDescriptionExpression("Description");
		result.setCalendarStartTime(new DateTime(1_700_000_000_000L));
		result.setCalendarEndTime(new DateTime(1_700_000_360_000L));
		result.setAttachment1(null);
		result.setAttachment2(null);
		result.setAttachment3(null);
		return result;
	}
}
