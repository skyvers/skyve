package org.skyve.impl.web.faces.views;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;
import java.util.TreeSet;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Stream;

import javax.xml.parsers.DocumentBuilderFactory;
import javax.xml.parsers.ParserConfigurationException;

import org.junit.jupiter.api.Test;
import org.w3c.dom.Document;
import org.w3c.dom.Element;
import org.w3c.dom.NodeList;
import org.xml.sax.SAXException;

import jakarta.annotation.Nonnull;

/**
 * Scripts and stylesheets are cached for a year ({@code NeverExpiresFilter} in web.xml), so each of the war's pages has
 * to version the URL of every one it loads, or browsers keep the old one after an upgrade: with {@code ?v=} (the web
 * resource file version), or with a version in its path (a vendored library, or the SmartClient directory).
 * <p>
 * JSF resources ({@code h:outputScript} and {@code h:outputStylesheet}) are served from URLs that end in
 * {@code .xhtml}, which the filter is not mapped to, so only Skyve's own are checked.
 */
@SuppressWarnings("static-method")
class WebResourceVersionTest {
	private static final String NEVER_EXPIRES = "NeverExpiresFilter";
	private static final String PUBLIC_CACHE_CONTROL = "PublicCacheControlFilter";

	/** A script's src or a link's href, however the tag's attributes are ordered. */
	private static final Pattern SCRIPT = Pattern.compile("<script\\b[^>]*?\\bsrc=\"([^\"]+)\"");
	private static final Pattern LINK = Pattern.compile("<link\\b(?=[^>]*\\brel=\"stylesheet\")[^>]*?\\bhref=\"([^\"]+)\"");
	private static final Pattern COMMENT = Pattern.compile("<!--.*?-->|<%--.*?--%>", Pattern.DOTALL);
	/** A version in a path: fontawesome-6.5.1/, semantic24/ or zxcvbn-4.4.2-min.js. */
	private static final Pattern VERSION_IN_PATH = Pattern.compile("-\\d+\\.\\d+|\\w\\d+/");
	/** The versioned URLs that are built on the server: the SmartClient directory has SmartClient's version in its name. */
	private static final List<String> VERSIONED_EXPRESSIONS = List.of("#{desktop.smartClientDir}/", "<%=UtilImpl.SMART_CLIENT_DIR%>/", "#{desktop.cssRelativeFileNameUrl}");

	@Test
	void scriptsAndStylesheetsAreCachedForAYear() throws Exception {
		Map<String, Set<String>> patterns = filterPatterns();

		assertTrue(patterns.get(NEVER_EXPIRES).containsAll(Set.of("*.js", "*.css")), patterns::toString);
		// Two filters on one pattern would each set Cache-Control
		assertFalse(patterns.get(PUBLIC_CACHE_CONTROL).contains("*.css"), patterns::toString);
		assertFalse(patterns.get(PUBLIC_CACHE_CONTROL).contains("*.js"), patterns::toString);
	}

	@Test
	void everyPageVersionsTheScriptsAndStylesheetsItLinks() throws IOException {
		Set<String> unversioned = new TreeSet<>();
		int checked = 0;
		for (Path page : pages()) {
			String source = COMMENT.matcher(Files.readString(page)).replaceAll("");
			for (Pattern tag : List.of(SCRIPT, LINK)) {
				Matcher matcher = tag.matcher(source);
				while (matcher.find()) {
					String url = matcher.group(1);
					checked++;
					if (! isVersioned(url)) {
						unversioned.add(page + " " + url);
					}
				}
			}
		}

		assertTrue(checked > 50, "the patterns find the pages' tags: " + checked);
		assertEquals(Set.of(), unversioned);
	}

	@Test
	void everyPageVersionsSkyvesOwnFacesResources() throws IOException {
		Pattern skyveResource = Pattern.compile("<h:output(?:Script|Stylesheet)\\b(?=[^>]*(?:library=\"skyve\"|name=\"skyve/))[^>]*?\\bname=\"([^\"]+)\"");
		Set<String> unversioned = new TreeSet<>();
		Set<String> checked = new TreeSet<>();
		for (Path page : pages()) {
			Matcher matcher = skyveResource.matcher(COMMENT.matcher(Files.readString(page)).replaceAll(""));
			while (matcher.find()) {
				checked.add(matcher.group(1));
				if (! matcher.group(1).contains("?v=")) {
					unversioned.add(page + " " + matcher.group(1));
				}
			}
		}

		assertEquals(Set.of(), unversioned);
		assertTrue(checked.contains("skyve/prime/upload-image.js?v=#{_skyveContent.webResourceFileVersion}"), checked::toString);
		assertTrue(checked.contains("skyve/prime/upload-video.js?v=#{_skyveContent.webResourceFileVersion}"), checked::toString);
	}

	/** SmartClient loads CKEditor when an HTML field's editor is first opened: in the source and in the bundle. */
	@Test
	void theDesktopBundleVersionsCKEditor() throws IOException {
		Path skyveWeb = webappRoot().toAbsolutePath().normalize().resolve("../../../../skyve-web/src").normalize();
		for (String script : List.of("js/desktop/types.js", "main/resources/META-INF/resources/skyve/desktop/skyve-min.js")) {
			String source = Files.readString(skyveWeb.resolve(script));
			assertTrue(source.contains("ckeditor/ckeditor.js?v="), script);
			assertFalse(source.contains("\"ckeditor/ckeditor.js\""), script);
		}
	}

	private static boolean isVersioned(@Nonnull String url) {
		return url.contains("?v=") ||
				url.contains("&amp;v=") || // a Faces resource's URL, which already has its library (?ln=)
				url.startsWith("https://") || // another server's, which it caches as it likes
				VERSIONED_EXPRESSIONS.stream().anyMatch(url::startsWith) ||
				VERSION_IN_PATH.matcher(url).find();
	}

	/** The war's own pages: not the vendored libraries' nor app/ (the Flutter client's bootstrap page). */
	private static @Nonnull List<Path> pages() throws IOException {
		Path root = webappRoot();
		Set<String> excluded = Set.of("app", "ckeditor", "excalidraw", "resources");
		try (Stream<Path> files = Files.walk(root)) {
			return files.filter(f -> f.toString().endsWith(".xhtml") || f.toString().endsWith(".jsp"))
						.filter(f -> ! excluded.contains(root.relativize(f).getName(0).toString()))
						.sorted()
						.toList();
		}
	}

	private static @Nonnull Map<String, Set<String>> filterPatterns() throws ParserConfigurationException, SAXException, IOException {
		DocumentBuilderFactory factory = DocumentBuilderFactory.newInstance();
		factory.setFeature("http://apache.org/xml/features/disallow-doctype-decl", true);
		Document document = factory.newDocumentBuilder().parse(webappRoot().resolve("WEB-INF/web.xml").toFile());
		Map<String, Set<String>> result = new TreeMap<>();
		result.put(NEVER_EXPIRES, new TreeSet<>());
		result.put(PUBLIC_CACHE_CONTROL, new TreeSet<>());
		NodeList mappings = document.getElementsByTagName("filter-mapping");
		for (int i = 0, l = mappings.getLength(); i < l; i++) {
			Element mapping = (Element) mappings.item(i);
			String name = mapping.getElementsByTagName("filter-name").item(0).getTextContent().trim();
			NodeList urlPatterns = mapping.getElementsByTagName("url-pattern");
			for (int j = 0, m = urlPatterns.getLength(); j < m; j++) {
				result.computeIfAbsent(name, n -> new TreeSet<>()).add(urlPatterns.item(j).getTextContent().trim());
			}
		}
		return result;
	}

	private static @Nonnull Path webappRoot() {
		Path fromModule = Path.of("src/main/webapp");
		return Files.isDirectory(fromModule) ? fromModule : Path.of("skyve-war/src/main/webapp");
	}
}
