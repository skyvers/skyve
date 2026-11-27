package org.skyve.impl.web.faces.views;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.io.IOException;
import java.io.InputStream;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Objects;
import java.util.Properties;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Stream;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.skyve.metadata.user.User;
import org.skyve.util.OWASP;
import org.skyve.web.WebContext;

import jakarta.faces.context.ExternalContext;
import jakarta.faces.context.FacesContext;

/**
 * The cockpit's strings: the panel's list of keys (skyve-vue's {@code src/cockpit/strings.js}), the keys the pages
 * mount it with ({@link HarnessView#getCockpitMount()}) and Skyve's bundles stay the same. Every bundle that
 * translates the admin module translates every cockpit key, the English bundle has the panel's English, every
 * language with the panel's strings has CockpitServlet's messages, and no value depends on spaces at its ends.
 */
@SuppressWarnings("static-method")
class CockpitStringsTest {
	private static final Path STRINGS = Path.of("../skyve-vue/src/cockpit/strings.js");
	private static final Path BUNDLES = Path.of("src/main/java/resources");
	private static final Pattern ENTRY = Pattern.compile("^\\t'(cockpit\\.[^']+)': '((?:[^'\\\\]|\\\\.)*)',?$", Pattern.MULTILINE);
	private static final Pattern MOUNTED_KEY = Pattern.compile("'(cockpit\\.[^']+)':");
	/** The sources whose {"error"} messages the panel shows as they are. */
	private static final List<Path> SERVER_SOURCES = List.of(Path.of("../skyve-web/src/main/java/org/skyve/impl/web/service/CockpitServlet.java"),
																Path.of("../skyve-ext/src/main/java/org/skyve/impl/cockpit/DefaultCockpit.java"),
																Path.of("../skyve-ext/src/main/java/org/skyve/impl/cockpit/DefaultCockpitMessages.java"));
	private static final Pattern SERVLET_KEY = Pattern.compile("\"(cockpit\\.server\\.[A-Za-z]+)\"");

	private abstract static class FacesContextBridge extends FacesContext {
		static void setCurrent(FacesContext context) {
			setCurrentInstance(context);
		}
	}

	@AfterEach
	void clearFacesContext() {
		FacesContextBridge.setCurrent(null);
	}

	@Test
	void theEnglishBundleHasThePanelsKeysAndText() throws IOException {
		Map<String, String> panel = panelStrings();
		Properties english = load(BUNDLES.resolve("i18n.properties"));

		assertFalse(panel.isEmpty(), STRINGS + " lists its keys one to a line, as 'key': 'text'");
		List<Executable> checks = new ArrayList<>(panel.size());
		for (Map.Entry<String, String> entry : panel.entrySet()) {
			checks.add(() -> assertEquals(entry.getValue(), english.getProperty(entry.getKey()), entry.getKey()));
		}
		assertAll(checks.stream());
	}

	@Test
	void everyBundleThatTranslatesTheAdminModuleTranslatesEveryCockpitKey() throws IOException {
		Map<String, String> panel = panelStrings();
		List<Executable> checks = new ArrayList<>();
		try (Stream<Path> files = Files.list(BUNDLES)) {
			for (Path bundle : files.filter(path -> path.getFileName().toString().matches("i18n_.+\\.properties")).sorted().toList()) {
				Properties properties = load(bundle);
				if (properties.stringPropertyNames().stream().noneMatch(key -> key.startsWith("admin."))) {
					continue;
				}
				for (Map.Entry<String, String> entry : panel.entrySet()) {
					String key = entry.getKey();
					String value = properties.getProperty(key);
					checks.add(() -> assertNotNull(value, bundle + ": " + key));
					checks.add(() -> assertFalse((value != null) && value.isBlank(), bundle + ": " + key + " is blank"));
					checks.add(() -> assertTrue((value == null) || value.equals(value.strip()), bundle + ": " + key + " has spaces at its end"));
					boolean placeholder = entry.getValue().contains("{0}");
					checks.add(() -> assertEquals(Boolean.valueOf(placeholder), Boolean.valueOf((value != null) && value.contains("{0}")),
													bundle + ": " + key + "'s {0}"));
				}
			}
		}
		assertAll(checks.stream());
	}

	/**
	 * The server's {"error"} messages, which the panel shows as they are (CockpitServlet's, DefaultCockpit's
	 * validation messages and the messaging service's refusals): every key they name is in the English bundle and in every bundle that has the panel's
	 * keys, keeping the English text's placeholders.
	 */
	@Test
	void everyLanguageWithThePanelsStringsHasTheServletsMessages() throws IOException {
		List<String> keys = new ArrayList<>();
		for (Path source : SERVER_SOURCES) {
			Matcher matcher = SERVLET_KEY.matcher(Files.readString(source));
			int before = keys.size();
			while (matcher.find()) {
				keys.add(matcher.group(1));
			}
			assertTrue(keys.size() > before, source + " names its messages as \"cockpit.server.*\" keys");
		}
		Properties english = load(BUNDLES.resolve("i18n.properties"));
		List<Executable> checks = new ArrayList<>();
		try (Stream<Path> files = Files.list(BUNDLES)) {
			for (Path bundle : files.filter(path -> path.getFileName().toString().matches("i18n(_.+)?\\.properties")).sorted().toList()) {
				Properties properties = load(bundle);
				if (properties.getProperty("cockpit.title") == null) {
					continue;
				}
				for (String key : keys) {
					String value = properties.getProperty(key);
					String englishValue = english.getProperty(key);
					checks.add(() -> assertNotNull(value, bundle + ": " + key));
					checks.add(() -> assertFalse((value != null) && value.isBlank(), bundle + ": " + key + " is blank"));
					checks.add(() -> assertTrue((value == null) || value.equals(value.strip()), bundle + ": " + key + " has spaces at its end"));
					checks.add(() -> assertEquals(Boolean.valueOf((englishValue != null) && englishValue.contains("{0}")),
													Boolean.valueOf((value != null) && value.contains("{0}")),
													bundle + ": " + key + "'s {0}"));
				}
			}
		}
		assertAll(checks.stream());
	}

	/**
	 * The page mounts the panel with exactly the panel's keys, in the user's language from the bundles.
	 */
	@Test
	void thePageMountsThePanelWithItsKeysInTheUsersLanguage() throws IOException {
		Map<String, String> panel = panelStrings();
		Properties german = load(BUNDLES.resolve("i18n_de.properties"));
		User user = mock(User.class);
		when(user.getId()).thenReturn("user1");
		when(user.getContactName()).thenReturn("Anna");
		when(user.getLocale()).thenReturn(Locale.GERMAN);
		Map<String, Object> sessionMap = new HashMap<>();
		sessionMap.put(WebContext.USER_SESSION_ATTRIBUTE_NAME, user);
		FacesContext facesContext = mock(FacesContext.class);
		ExternalContext externalContext = mock(ExternalContext.class);
		when(facesContext.getExternalContext()).thenReturn(externalContext);
		when(externalContext.getSessionMap()).thenReturn(sessionMap);
		FacesContextBridge.setCurrent(facesContext);
		HarnessView view = new HarnessView() {
			private static final long serialVersionUID = 1L;
		};

		String mount = Objects.requireNonNull(view.getCockpitMount());

		List<String> mounted = new ArrayList<>(panel.size());
		Matcher matcher = MOUNTED_KEY.matcher(mount);
		while (matcher.find()) {
			mounted.add(matcher.group(1));
		}
		assertEquals(List.copyOf(panel.keySet()), mounted);
		List<Executable> checks = new ArrayList<>(panel.size());
		for (String key : panel.keySet()) {
			String text = "'" + key + "':'" + OWASP.escapeJsString(german.getProperty(key)) + "'";
			checks.add(() -> assertTrue(mount.contains(text), text));
		}
		assertAll(checks.stream());
	}

	/**
	 * The panel's keys and English text, in its order.
	 */
	private static Map<String, String> panelStrings() throws IOException {
		Map<String, String> result = new LinkedHashMap<>();
		Matcher matcher = ENTRY.matcher(Files.readString(STRINGS));
		while (matcher.find()) {
			result.put(matcher.group(1), matcher.group(2).replace("\\'", "'"));
		}
		return result;
	}

	/**
	 * Loads a bundle as Java's resource bundles do (ISO-8859-1 with Unicode escapes), as the German bundle is Latin-1.
	 */
	private static Properties load(Path bundle) throws IOException {
		Properties result = new Properties();
		try (InputStream in = Files.newInputStream(bundle)) {
			result.load(in);
		}
		return result;
	}
}
