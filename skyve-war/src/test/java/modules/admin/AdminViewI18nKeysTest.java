package modules.admin;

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
import java.util.Locale;
import java.util.Properties;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Stream;

import javax.xml.parsers.DocumentBuilder;
import javax.xml.parsers.DocumentBuilderFactory;

import org.junit.jupiter.api.Test;
import org.skyve.util.Util;
import org.w3c.dom.Attr;
import org.w3c.dom.Element;
import org.w3c.dom.NamedNodeMap;
import org.w3c.dom.Node;
import org.w3c.dom.NodeList;

/**
 * Every i18n key the admin module's views use resolves in the English bundle, so a view that names a key no bundle has
 * fails the build instead of showing the key to the user. Only the English bundle must have every key: a language bundle
 * without a key falls back to English.
 * <p>
 * A key is any view value (an attribute other than a binding, or an element's text) that is wholly a dotted name of
 * at least three parts starting in lower case, such as {@code admin.tag.edit.title}, and every {@code {i18n:key}} in a
 * value (blurbs). Titles, display names, tool tips, confirmations, border titles, labels and headings all carry keys
 * this way; a value with a space, a slash or a brace (literal text, icon files, expressions) is not a key.
 */
@SuppressWarnings("static-method")
class AdminViewI18nKeysTest {
	private static final Path ADMIN = Path.of("src/main/java/modules/admin");
	private static final Path BUNDLES = Path.of("src/main/java/resources");
	private static final Pattern KEY = Pattern.compile("[a-z]\\w*(?:\\.\\w+){2,}");
	private static final Pattern I18N_REFERENCE = Pattern.compile("\\{i18n:([^}]+)\\}");
	/** A key the Arabic bundle does not translate. */
	private static final String UNTRANSLATED_IN_ARABIC = "admin.dataMaintenance.actions.truncate.confirm";

	/**
	 * Every key in every admin view is in the English bundle.
	 *
	 * @throws Exception if a view or the bundle cannot be read
	 */
	@Test
	void everyKeyTheAdminViewsUseIsInTheEnglishBundle() throws Exception {
		Properties english = load(BUNDLES.resolve("i18n.properties"));
		DocumentBuilderFactory factory = DocumentBuilderFactory.newInstance();
		factory.setFeature("http://apache.org/xml/features/disallow-doctype-decl", true);
		DocumentBuilder builder = factory.newDocumentBuilder();

		List<String> keys = new ArrayList<>();
		List<String> missing = new ArrayList<>();
		try (Stream<Path> files = Files.walk(ADMIN)) {
			for (Path view : files.filter(AdminViewI18nKeysTest::isView).sorted().toList()) {
				List<String> viewKeys = new ArrayList<>();
				collectKeys(builder.parse(view.toFile()).getDocumentElement(), viewKeys);
				for (String key : viewKeys) {
					keys.add(key);
					if (! english.containsKey(key)) {
						missing.add(ADMIN.relativize(view) + ": " + key);
					}
				}
			}
		}

		assertAll(() -> assertTrue(keys.size() > 400, "the views' keys were found: " + keys.size()),
					() -> assertEquals(List.of(), missing, "keys missing from the English bundle"));
	}

	/**
	 * A language bundle without a key gives the English text, not the key: the Arabic bundle does not translate
	 * Truncate's confirmation, and Arabic shows it in English.
	 *
	 * @throws IOException if a bundle cannot be read
	 */
	@Test
	void aKeyALanguageBundleDoesNotHaveIsShownInEnglish() throws IOException {
		String english = load(BUNDLES.resolve("i18n.properties")).getProperty(UNTRANSLATED_IN_ARABIC);

		assertAll(() -> assertFalse(load(BUNDLES.resolve("i18n_ar.properties")).containsKey(UNTRANSLATED_IN_ARABIC)),
					() -> assertNotNull(english),
					() -> assertEquals(english, Util.nullSafeI18n(UNTRANSLATED_IN_ARABIC, Locale.forLanguageTag("ar"))));
	}

	/**
	 * Whether a file is a view: an XML file in a {@code views} folder.
	 *
	 * @param path	the file
	 * @return	true for a view
	 */
	private static boolean isView(Path path) {
		boolean inViews = false;
		for (Path part : path) {
			inViews = inViews || part.toString().equals("views");
		}
		return inViews && path.getFileName().toString().endsWith(".xml");
	}

	/**
	 * Adds the keys an element and its descendants carry, in document order.
	 *
	 * @param element	the element
	 * @param keys	the keys found so far
	 */
	private static void collectKeys(Element element, List<String> keys) {
		NamedNodeMap attributes = element.getAttributes();
		for (int i = 0, l = attributes.getLength(); i < l; i++) {
			Attr attribute = (Attr) attributes.item(i);
			String name = attribute.getName();
			// a binding is a dotted name too, but never a key
			if (! (name.equals("binding") || name.endsWith("Binding") || name.startsWith("xmlns") || name.contains(":"))) {
				addKeys(attribute.getValue(), keys);
			}
		}
		NodeList children = element.getChildNodes();
		for (int i = 0, l = children.getLength(); i < l; i++) {
			Node child = children.item(i);
			short type = child.getNodeType();
			if (type == Node.ELEMENT_NODE) {
				collectKeys((Element) child, keys);
			}
			else if ((type == Node.TEXT_NODE) || (type == Node.CDATA_SECTION_NODE)) {
				addKeys(child.getNodeValue(), keys);
			}
		}
	}

	/**
	 * Adds the keys a value carries: the value itself if it is a key, and every {@code {i18n:key}} in it.
	 *
	 * @param value	the attribute's value or the text
	 * @param keys	the keys found so far
	 */
	private static void addKeys(String value, List<String> keys) {
		String trimmed = value.trim();
		if (KEY.matcher(trimmed).matches()) {
			keys.add(trimmed);
		}
		Matcher reference = I18N_REFERENCE.matcher(value);
		while (reference.find()) {
			keys.add(reference.group(1));
		}
	}

	/**
	 * Loads a bundle.
	 *
	 * @param bundle	the bundle's file
	 * @return	its properties
	 * @throws IOException if it cannot be read
	 */
	private static Properties load(Path bundle) throws IOException {
		Properties result = new Properties();
		try (InputStream in = Files.newInputStream(bundle)) {
			result.load(in);
		}
		return result;
	}
}
