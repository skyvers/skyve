package org.skyve.impl.web;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.IOException;
import java.io.InputStream;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Properties;
import java.util.TreeSet;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Stream;

import javax.xml.parsers.DocumentBuilderFactory;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.skyve.domain.messages.AccessException;
import org.w3c.dom.Document;
import org.w3c.dom.Element;
import org.w3c.dom.NodeList;

/**
 * The refusal page, {@code pages/refused.jsp}: the deployment descriptor sends refused requests to it, every bundle that
 * translates the error page translates it, and it writes nothing of the request that is not escaped.
 */
@SuppressWarnings({"static-method", "java:S5960"}) // assertions are test-only
class RefusedPageTest {
	private static final String PAGE = "/pages/refused.jsp";
	private static final Path JSP = Path.of("src/main/webapp" + PAGE);
	private static final Path BUNDLES = Path.of("src/main/java/resources");
	private static final Pattern KEY = Pattern.compile("\"(page\\.refused\\.[A-Za-z.]+)\"");

	@Test
	void theFacesFilterAndTheContainerSendARefusedRequestToThePage() throws Exception {
		DocumentBuilderFactory factory = DocumentBuilderFactory.newInstance();
		factory.setFeature("http://apache.org/xml/features/disallow-doctype-decl", true);
		Document webXml = factory.newDocumentBuilder().parse(Path.of("src/main/webapp/WEB-INF/web.xml").toFile());

		assertEquals(PAGE, value(webXml, "init-param", "param-name", "refused", "param-value"));
		assertEquals(PAGE, value(webXml, "error-page", "exception-type", AccessException.class.getName(), "location"));
		assertEquals("/pages/error.jsp", value(webXml, "error-page", "exception-type", Throwable.class.getName(), "location"));
	}

	@Test
	void everyBundleThatTranslatesTheErrorPageTranslatesThePage() throws IOException {
		TreeSet<String> keys = new TreeSet<>();
		Matcher matcher = KEY.matcher(Files.readString(JSP));
		while (matcher.find()) {
			keys.add(matcher.group(1));
		}
		assertEquals(7, keys.size(), keys::toString);

		List<Executable> checks = new ArrayList<>();
		try (Stream<Path> files = Files.list(BUNDLES)) {
			for (Path bundle : files.filter(path -> path.getFileName().toString().matches("i18n.*\\.properties")).sorted().toList()) {
				Properties properties = new Properties();
				try (InputStream in = Files.newInputStream(bundle)) {
					properties.load(in);
				}
				if (properties.getProperty("page.error.title") == null) {
					continue;
				}
				for (String key : keys) {
					String value = properties.getProperty(key);
					checks.add(() -> assertNotNull(value, bundle + ": " + key));
					checks.add(() -> assertFalse((value == null) || value.isBlank(), bundle + ": " + key + " is blank"));
					checks.add(() -> assertEquals(Boolean.valueOf("page.refused.switchTo".equals(key)),
													Boolean.valueOf((value != null) && value.contains("{0}")),
													bundle + ": " + key + "'s {0}"));
				}
				// a message with a value is a MessageFormat, in which a lone apostrophe quotes
				checks.add(() -> assertFalse(properties.getProperty("page.refused.switchTo", "").contains("'"), bundle.toString()));
			}
		}
		assertEquals(6 * ((7 * 3) + 1), checks.size(), "the English bundle and its five translations");
		assertAll(checks.stream());
	}

	@Test
	void thePageTakesNothingFromTheRequestItselfAndEscapesWhatAccessRefusalGivesIt() throws IOException {
		String jsp = Files.readString(JSP);

		assertFalse(jsp.contains("request.getParameter"), "AccessRefusal reads the parameters");
		assertFalse(jsp.contains("getQueryString"), "AccessRefusal reads the parameters");
		assertTrue(jsp.contains("value=\"<%=OWASP.escapeHtml(parameter.getValue())%>\""), "the hidden values");
		assertTrue(jsp.contains("value=\"<%=OWASP.escapeHtml(uxui)%>\""), "the UX/UI");
		assertTrue(jsp.contains("<form action=\"pages/refused.jsp\" method=\"post\""), "the switch is a POST");
		assertTrue(jsp.contains("StateUtil.maskToken(StateUtil.getSessionToken("), "the CSRF token");
	}

	/**
	 * Returns the text of a child of the element that has another child with the given text.
	 */
	private static String value(Document document, String tagName, String keyName, String key, String valueName) {
		NodeList elements = document.getElementsByTagName(tagName);
		for (int i = 0, length = elements.getLength(); i < length; i++) {
			Element element = (Element) elements.item(i);
			NodeList keys = element.getElementsByTagName(keyName);
			if ((keys.getLength() == 1) && key.equals(keys.item(0).getTextContent().trim())) {
				return element.getElementsByTagName(valueName).item(0).getTextContent().trim();
			}
		}
		return null;
	}
}
