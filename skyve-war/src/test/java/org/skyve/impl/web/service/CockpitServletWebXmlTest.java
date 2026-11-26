package org.skyve.impl.web.service;

import static org.junit.jupiter.api.Assertions.assertEquals;

import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;

import javax.xml.parsers.DocumentBuilderFactory;

import org.junit.jupiter.api.Test;
import org.w3c.dom.Document;
import org.w3c.dom.Element;
import org.w3c.dom.NodeList;

/**
 * Verifies that the deployment descriptor declares the cockpit's servlet at {@code /cockpit/*}, and only there.
 */
@SuppressWarnings("static-method")
class CockpitServletWebXmlTest {
	@Test
	void theCockpitServletIsDeclaredAndMappedToCockpit() throws Exception {
		DocumentBuilderFactory factory = DocumentBuilderFactory.newInstance();
		factory.setFeature("http://apache.org/xml/features/disallow-doctype-decl", true);
		Document document = factory.newDocumentBuilder().parse(Path.of("src/main/webapp/WEB-INF/web.xml").toFile());

		assertEquals(List.of(CockpitServlet.class.getName()), values(document, "servlet", "servlet-class", "CockpitServlet"));
		assertEquals(List.of("/cockpit/*"), values(document, "servlet-mapping", "url-pattern", "CockpitServlet"));
	}

	/**
	 * Returns the text of a child element of every element of a tag whose servlet-name is the one given.
	 */
	private static List<String> values(Document document, String tagName, String childName, String servletName) {
		List<String> result = new ArrayList<>();
		NodeList elements = document.getElementsByTagName(tagName);
		for (int i = 0, length = elements.getLength(); i < length; i++) {
			Element element = (Element) elements.item(i);
			if (servletName.equals(element.getElementsByTagName("servlet-name").item(0).getTextContent().trim())) {
				NodeList children = element.getElementsByTagName(childName);
				for (int j = 0, childLength = children.getLength(); j < childLength; j++) {
					result.add(children.item(j).getTextContent().trim());
				}
			}
		}
		return result;
	}
}
