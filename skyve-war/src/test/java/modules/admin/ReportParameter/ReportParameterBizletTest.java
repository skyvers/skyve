package modules.admin.ReportParameter;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

import org.junit.jupiter.api.Test;
import org.skyve.domain.app.admin.ReportParameter.Type;
import org.skyve.domain.messages.ValidationException;

@SuppressWarnings("static-method")
class ReportParameterBizletTest {

	private static final ReportParameterBizlet bizlet = new ReportParameterBizlet();

	@Test
	void validateWithValidNameAddsNoErrors() throws Exception {
		ReportParameterExtension bean = new ReportParameterExtension();
		bean.setName("validParam123");
		ValidationException e = new ValidationException();
		bizlet.validate(bean, e);
		assertTrue(e.getMessages().isEmpty());
	}

	@Test
	void validateWithWhitespaceInNameAddsError() throws Exception {
		ReportParameterExtension bean = new ReportParameterExtension();
		bean.setName("invalid param");
		ValidationException e = new ValidationException();
		bizlet.validate(bean, e);
		assertFalse(e.getMessages().isEmpty());
	}

	/** The message is markup, so the name the administrator typed is escaped in it. */
	@Test
	void theNameIsEscapedInItsMessages() throws Exception {
		ReportParameterExtension bean = new ReportParameterExtension();
		bean.setName("<b>a b</b>");
		ValidationException e = new ValidationException();
		bizlet.validate(bean, e);
		assertEquals("Parameter name (&lt;b&gt;a b&lt;/b&gt;) cannot contain spaces.", e.getMessages().get(0).getText());

		bean.setName("<b>ab</b>");
		e = new ValidationException();
		bizlet.validate(bean, e);
		assertEquals("Parameter name (&lt;b&gt;ab&lt;/b&gt;) can only contain letters or digits.", e.getMessages().get(0).getText());
	}

	@Test
	void validateWithSpecialCharsInNameAddsError() throws Exception {
		ReportParameterExtension bean = new ReportParameterExtension();
		bean.setName("invalid-param!");
		ValidationException e = new ValidationException();
		bizlet.validate(bean, e);
		assertFalse(e.getMessages().isEmpty());
	}

	@Test
	void validateRequiredWithNoTestValueAddsError() throws Exception {
		ReportParameterExtension bean = new ReportParameterExtension();
		bean.setName("myParam");
		bean.setRequired(Boolean.TRUE);
		bean.setType(Type.text);
		// No test value set - should fail
		ValidationException e = new ValidationException();
		bizlet.validate(bean, e);
		assertFalse(e.getMessages().isEmpty());
	}

	@Test
	void validateRequiredDateTypeWithNoTestValueAddsError() throws Exception {
		ReportParameterExtension bean = new ReportParameterExtension();
		bean.setName("dateParam");
		bean.setRequired(Boolean.TRUE);
		bean.setType(Type.date);
		ValidationException e = new ValidationException();
		bizlet.validate(bean, e);
		assertFalse(e.getMessages().isEmpty());
	}

	@Test
	void validateRequiredIntegerTypeWithNoTestValueAddsError() throws Exception {
		ReportParameterExtension bean = new ReportParameterExtension();
		bean.setName("intParam");
		bean.setRequired(Boolean.TRUE);
		bean.setType(Type.integer);
		ValidationException e = new ValidationException();
		bizlet.validate(bean, e);
		assertFalse(e.getMessages().isEmpty());
	}

	@Test
	void validateRequiredLongIntegerTypeWithNoTestValueAddsError() throws Exception {
		ReportParameterExtension bean = new ReportParameterExtension();
		bean.setName("longParam");
		bean.setRequired(Boolean.TRUE);
		bean.setType(Type.longInteger);
		ValidationException e = new ValidationException();
		bizlet.validate(bean, e);
		assertFalse(e.getMessages().isEmpty());
	}

	@Test
	void validateRequiredWithTestValueAddsNoRequiredError() throws Exception {
		ReportParameterExtension bean = new ReportParameterExtension();
		bean.setName("textParam");
		bean.setRequired(Boolean.TRUE);
		bean.setType(Type.text);
		bean.setTestValueString("sample");
		ValidationException e = new ValidationException();
		bizlet.validate(bean, e);
		assertTrue(e.getMessages().isEmpty());
	}
}
