package modules.admin.ReportParameter;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.List;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.domain.app.admin.ReportParameter.Type;
import org.skyve.domain.messages.Message;
import org.skyve.domain.messages.ValidationException;
import org.skyve.domain.types.DateOnly;

import util.AbstractH2Test;

class ReportParameterExtensionH2Test extends AbstractH2Test {

	private ReportParameterExtension bean;

	@BeforeEach
	void setUpBean() {
		bean = new ReportParameterExtension();
		bean.setName("testParam");
	}

	@Test
	void getDefaultValueStringWithNumericalDefaultValue() {
		bean.setNumericalDefaultValue(Long.valueOf(42L));
		assertNotNull(bean.getDefaultValueString());
	}

	@Test
	void getDefaultValueStringWithDateDefaultValue() {
		bean.setDateDefaultValue(new DateOnly());
		assertNotNull(bean.getDefaultValueString());
	}

	@Test
	void getTestValueStringWithNumericalTestValue() {
		bean.setNumericalTestValue(Long.valueOf(99L));
		assertNotNull(bean.getTestValueString());
	}

	@Test
	void getTestValueStringWithDateTestValue() {
		bean.setDateTestValue(new DateOnly());
		assertNotNull(bean.getTestValueString());
	}

	@Test
	void getFormattedInputValueWithTextInput() {
		bean.setType(Type.text);
		bean.setReportInputValue("hello");
		assertNotNull(bean.getFormattedInputValue());
	}

	@Test
	void getFormattedInputValueWithValidDateInput() {
		bean.setType(Type.date);
		bean.setReportInputValue("01/02/2026");

		assertNotNull(bean.getFormattedInputValue());
	}

	@Test
	void getFormattedInputValueWithInvalidDateInputStillReturnsDisplayValue() {
		bean.setType(Type.date);
		bean.setReportInputValue("not-a-date");

		assertNotNull(bean.getFormattedInputValue());
	}

	@Test
	void validateDateTypeWithInvalidValue() {
		bean.setType(Type.date);
		bean.setReportInputValue("not-a-date");
		ValidationException e = new ValidationException();
		bean.validate(e, 0);
		assertFalse(e.getMessages().isEmpty());
	}

	/** Validation messages are markup, so the parameter's name and the typed value in them are escaped. */
	@Test
	void validationMessagesEscapeTheNameAndTheTypedValue() {
		bean.setName("<b>param</b>");
		bean.setRequired(Boolean.TRUE);
		ValidationException e = new ValidationException();
		bean.validate(e, 0);
		bean.setType(Type.date);
		bean.setReportInputValue("<i>x</i>");
		bean.validate(e, 0);
		bean.setType(Type.integer);
		bean.validate(e, 0);
		bean.setType(Type.longInteger);
		bean.validate(e, 0);
		bean.validateTest(e);

		List<String> texts = e.getMessages().stream().map(Message::getText).toList();
		assertEquals("Value for parameter '&lt;b&gt;param&lt;/b&gt;' is required.", texts.get(0));
		assertTrue(texts.get(1).startsWith("Could not parse date value '&lt;i&gt;x&lt;/i&gt;'. Expected a date in the format '"),
					texts.get(1));
		assertEquals("Could not parse numerical value '&lt;i&gt;x&lt;/i&gt;'. Expected a whole number.", texts.get(2));
		assertEquals("Could not parse numerical value '&lt;i&gt;x&lt;/i&gt;'. Expected a whole number.", texts.get(3));
		assertEquals("A test value for parameter '&lt;b&gt;param&lt;/b&gt;' is required.", texts.get(4));
	}

	@Test
	void validateDateTypeWithNullValueNoError() {
		bean.setType(Type.date);
		bean.setReportInputValue(null);
		ValidationException e = new ValidationException();
		bean.validate(e, 0);
		assertTrue(e.getMessages().isEmpty());
	}

	@Test
	void validateTestWithNumericalTestValueNoError() {
		bean.setRequired(Boolean.TRUE);
		bean.setNumericalTestValue(Long.valueOf(5L));
		ValidationException e = new ValidationException();
		bean.validateTest(e);
		assertTrue(e.getMessages().isEmpty());
	}
}
