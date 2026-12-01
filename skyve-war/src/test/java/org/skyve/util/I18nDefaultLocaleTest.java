package org.skyve.util;

import static org.junit.jupiter.api.Assertions.assertEquals;

import java.lang.reflect.Field;
import java.util.Collections;
import java.util.Locale;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

/**
 * The language of a text depends on the locale asked for, never on the JVM's default locale. These run in a German JVM
 * over Skyve's own bundles, which have German and no English but the root.
 */
@SuppressWarnings("static-method")
class I18nDefaultLocaleTest {
	private static final String KEY = "cockpit.close";
	private static final String ENGLISH = "Close the cockpit";
	private static final String GERMAN = "Cockpit schließen";

	private final Locale display = Locale.getDefault(Locale.Category.DISPLAY);
	private final Locale format = Locale.getDefault(Locale.Category.FORMAT);
	private final Locale locale = Locale.getDefault();
	private Object loaded;

	/**
	 * Makes the JVM German, and drops the texts that other tests loaded, keeping them to put back.
	 */
	@BeforeEach
	void becomeGerman() throws Exception {
		loaded = properties().get(null);
		properties().set(null, Collections.emptyMap());
		Locale.setDefault(Locale.GERMANY);
	}

	@AfterEach
	void putBack() throws Exception {
		Locale.setDefault(locale);
		Locale.setDefault(Locale.Category.DISPLAY, display);
		Locale.setDefault(Locale.Category.FORMAT, format);
		properties().set(null, loaded);
	}

	@Test
	void englishIsEnglish() {
		assertEquals(ENGLISH, Util.nullSafeI18n(KEY, Locale.ENGLISH));
		assertEquals(ENGLISH, Util.nullSafeI18n(KEY, Locale.UK));
	}

	@Test
	void noLocaleIsEnglish() {
		assertEquals(ENGLISH, Util.nullSafeI18n(KEY, (Locale) null));
	}

	@Test
	void aLanguageWithNoBundleIsEnglish() {
		assertEquals(ENGLISH, Util.nullSafeI18n(KEY, Locale.FRENCH));
	}

	@Test
	void aTextThatABundleLacksIsEnglish() {
		// the Esperanto bundle is one of the tests, with one text only
		Locale esperanto = Locale.forLanguageTag("eo");
		assertEquals("Nur en Esperanto", Util.nullSafeI18n("test.esperanto", esperanto));
		assertEquals(ENGLISH, Util.nullSafeI18n(KEY, esperanto));
	}

	@Test
	void aLanguageWithABundleIsItsOwn() {
		assertEquals(GERMAN, Util.nullSafeI18n(KEY, Locale.GERMAN));
		assertEquals(GERMAN, Util.nullSafeI18n(KEY, Locale.forLanguageTag("de-AT")));
		assertEquals("Đóng cockpit", Util.nullSafeI18n(KEY, Locale.forLanguageTag("vi")));
	}

	/**
	 * Finds {@code Util}'s texts by language, which are loaded once for the life of the JVM.
	 */
	private static Field properties() throws Exception {
		Field result = Util.class.getDeclaredField("I18N_PROPERTIES");
		result.setAccessible(true);
		return result;
	}
}
