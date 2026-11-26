package org.skyve.impl.web.faces.views;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.regex.Pattern;
import java.util.stream.Stream;

import org.junit.jupiter.api.Test;
import org.skyve.metadata.router.UxUi;

@SuppressWarnings({ "static-method", "java:S1192" }) // Repeated literals are deliberate Facelets structure contracts.
class ThemeFaceletsStructureTest {
	private static final String IFRAME_TEMPLATE_PATH = "WEB-INF/pages/templates/iframe/template.xhtml";
	/**
	 * The growl that shows an upload or import page's messages in the view: bound in the opener, as
	 * the page is gone when the refresh returns, and with keep, so that it does not remove the growls showing.
	 */
	private static final String SHOW_MESSAGES_AFTER_THE_REFRESH = "owner.isc.BizUtil.growl.bind(owner.isc.BizUtil, owner.JSON.parse(args.uploadMessages), null, null, true)";
	private static final Pattern RAW_TEMPLATE_NAME = Pattern.compile("(skyve|skyvePublic|skyveStartup|adminUnsubscribe)\\.templateName");
	private static final List<String> FAMILIES = List.of("editorial", "ecuador", "ultima", "diamond");
	/** The Vue list grid's entry module, on the static path, as every family's view loads it. */
	private static final String VUE_LIST_GRID_SCRIPT =
			"<script type=\"module\" src=\"skyve/vue/listgrid.js?v=#{bean.webResourceFileVersion}\"></script>";
	/** The Vue list grid's stylesheet, on the static path, as every family's view loads it. */
	private static final String VUE_LIST_GRID_STYLESHEET =
			"<link type=\"text/css\" rel=\"stylesheet\" href=\"skyve/vue/listgrid.css?v=#{bean.webResourceFileVersion}\" />";
	private static final List<String> DYNAMIC_CLIENT_PAGES = List.of("external/home.xhtml",
			"external/edit.xhtml",
			"external/list.xhtml",
			"external/map.xhtml",
			"external/public.xhtml",
			"external/selfRegister.xhtml",
			"external/startup.xhtml",
			"unsubscribe.xhtml");

	@Test
	@SuppressWarnings("java:S5961") // one checklist of the popup pages' required markup; splitting it per page would only repeat the reads
	void popupPagesUseSharedIframeTemplateAndRetainCallbacksAndBodyScripts() throws IOException {
		String upload = read("upload.xhtml");
		String bizImport = read("bizImport.xhtml");
		String imageMarkup = read("imageMarkup.xhtml");

		assertSharedIframePage(upload);
		assertTrue(upload.contains("var owner = SKYVE.Util.findSmartClientWindow();"), upload);
		assertTrue(upload.contains("oncomplete=\"skyveAfterActionUpload('#{_skyveContent.uploadState.uploadKind}', args)\""), upload);
		// Runtime issue P3: a SmartClient action upload that succeeded closes its window
		assertTrue(upload.contains("var succeeded = args && args.actionUploadSucceeded;"), upload);
		assertTrue(upload.contains("owner.isc.WindowStack.popoff(false);"), upload);
		// and shows the page's messages in the view's growl once the refresh has returned, keeping the growls showing
		assertTrue(upload.contains(SHOW_MESSAGES_AFTER_THE_REFRESH), upload);
		assertTrue(upload.contains("saveInstance(true, '_PUSH', growl);"), upload);
		assertFalse(upload.contains("window.parent.isc"), upload);

		assertSharedIframePage(bizImport);
		assertTrue(bizImport.contains("var owner = SKYVE.Util.findSmartClientWindow();"), bizImport);
		assertTrue(bizImport.contains("oncomplete=\"skyveAfterBizImport(args)\""), bizImport);
		// Runtime issue P3: an import without problems closes its window, showing the page's messages in the view
		assertTrue(bizImport.contains("var succeeded = args && args.bizImportSucceeded;"), bizImport);
		assertTrue(bizImport.contains(SHOW_MESSAGES_AFTER_THE_REFRESH), bizImport);
		assertTrue(bizImport.contains("saveInstance(true, '_PUSH', growl);"), bizImport);
		assertTrue(bizImport.contains("owner.isc.WindowStack.popoff(false);"), bizImport);
		assertFalse(bizImport.contains("window.parent.isc"), bizImport);

		assertSharedIframePage(imageMarkup);
		assertTrue(imageMarkup.contains("<ui:define name=\"templateBodyScripts\">"), imageMarkup);
		assertTrue(imageMarkup.contains("skyve/css/image-markup-min.css?v=#{_skyveMarkup.webResourceFileVersion}"),
				imageMarkup);
		assertTrue(imageMarkup.contains("skyve/prime/image-markup-min.js?v=#{_skyveMarkup.webResourceFileVersion}"),
				imageMarkup);
		assertTrue(imageMarkup.contains("pt:data-image-width=\"#{_skyveMarkup.imageWidth}\""), imageMarkup);
		assertTrue(imageMarkup.contains("pt:data-image-height=\"#{_skyveMarkup.imageHeight}\""), imageMarkup);
		assertTrue(imageMarkup.contains("pt:data-background-url=\"#{_skyveMarkup.backgroundUrl}\""), imageMarkup);
		assertTrue(imageMarkup.contains("pt:data-forced-dark=\"#{_skyveTheme.forcedDark}\""), imageMarkup);
		assertTrue(imageMarkup.contains("pt:data-smart-client=\"#{_skyveTheme.smartClient}\""), imageMarkup);
		assertFalse(imageMarkup.contains("<style>"), imageMarkup);
		assertFalse(imageMarkup.contains("function applyMarkup()"), imageMarkup);
		assertFalse(imageMarkup.contains("theme: 'light'"), imageMarkup);
		assertFalse(imageMarkup.contains("window.parent.isc"), imageMarkup);
		assertFalse(imageMarkup.contains("top.SKYVE"), imageMarkup);

		String css = Files.readString(repositoryRoot().resolve("skyve-web/src/css/image-markup.css"));
		String script = Files.readString(repositoryRoot().resolve("skyve-web/src/js/prime/image-markup.js"));
		String packagedCss = Files.readString(repositoryRoot().resolve(
				"skyve-web/src/main/resources/META-INF/resources/skyve/css/image-markup-min.css"));
		String packagedScript = Files.readString(repositoryRoot().resolve(
				"skyve-web/src/main/resources/META-INF/resources/skyve/prime/image-markup-min.js"));
		assertTrue(css.contains("var(--skyve-editorial-button-bg, var(--primary-color, #007ad9))"), css);
		assertTrue(css.contains("var(--skyve-editorial-button-fg, var(--primary-color-text, #fff))"), css);
		assertTrue(css.contains("var(--skyve-editorial-button-hover-bg, var(--primary-color, #116fbf))"), css);
		assertTrue(script.contains("(! smartClient) && (forcedDark || darkModePreference.matches)"), script);
		assertTrue(script.contains("theme: excalidrawTheme()"), script);
		assertTrue(packagedCss.contains("--skyve-editorial-button-bg"), packagedCss);
		assertTrue(packagedScript.contains("image-markup-min.js.map"), packagedScript);
	}

	@Test
	void iframeUsesAtomicResolvedResourceFamilyBeforePageOverrides() throws IOException {
		String template = read(IFRAME_TEMPLATE_PATH);
		String headInclude = "concat(_skyveTheme.iframeResourceTemplateName).concat('/head-resources.xhtml')";
		String bodyInclude = "concat(_skyveTheme.iframeResourceTemplateName).concat('/body-resources.xhtml')";

		assertTrue(template.contains(headInclude), template);
		assertTrue(template.contains(bodyInclude), template);
		assertFalse(template.contains("concat(_skyveTheme.templateName).concat('/head-resources.xhtml')"), template);
		assertFalse(template.contains("concat(_skyveTheme.templateName).concat('/body-resources.xhtml')"), template);
		assertTrue(template.indexOf(headInclude) < template.indexOf("<ui:insert name=\"templateHead\" />"), template);
		assertTrue(template.indexOf(bodyInclude) < template.indexOf("<ui:insert name=\"templateHead\" />"), template);
		assertTrue(template.contains("<ui:param name=\"bean\" value=\"#{bean}\" />"), template);
		assertTrue(template.contains("<ui:param name=\"iframe\" value=\"true\" />"), template);
		assertTrue(template.contains("#{_skyveTheme.layoutStyleClass}"), template);
		assertFalse(template.contains("#{_skyveTheme.themeColour}"), template);
		assertTrue(template.contains("<ui:insert name=\"templateBodyScripts\" />"), template);
		assertTrue(template.contains("height: 100% !important;"), template);
	}

	@Test
	void genericIframeResourcePairIsComplete() throws IOException {
		String head = read("WEB-INF/pages/templates/iframe/head-resources.xhtml");
		String body = read("WEB-INF/pages/templates/iframe/body-resources.xhtml");
		String template = read(IFRAME_TEMPLATE_PATH);

		assertTrue(head.contains("skyve/css/prime-min.css"), head);
		assertTrue(head.contains("editorial/assets/css/main-min.css"), head);
		assertTrue(head.contains("pages/css/admin.css"), head);
		assertTrue(head.contains("skyve/prime/skyve-min.js"), head);
		assertFalse(head.contains(IFRAME_TEMPLATE_PATH), head);
		assertFalse(body.contains(IFRAME_TEMPLATE_PATH), body);
		assertFalse(template.contains("client-emulation.xhtml"), template);
	}

	@Test
	void fullTemplatesRetainFamilyResourceOrder() throws IOException {
		for (String family : FAMILIES) {
			String template = read("WEB-INF/pages/templates/" + family + "/template.xhtml");
			String headResources = read("WEB-INF/pages/templates/" + family + "/head-resources.xhtml");
			String bodyResources = read("WEB-INF/pages/templates/" + family + "/body-resources.xhtml");

			int head = template.indexOf("<ui:include src=\"./head-resources.xhtml\">");
			int pageHead = template.indexOf("<ui:insert name=\"templateHead\" />");
			int body = template.indexOf("<ui:include src=\"./body-resources.xhtml\">");
			assertTrue((head >= 0) && (head < pageHead), family + ": " + template);
			assertTrue((body > pageHead) && (body < template.indexOf("</h:body>")), family + ": " + template);
			assertFalse(template.contains("client-emulation.xhtml"), family + ": " + template);
			assertTrue(template.contains("<ui:param name=\"iframe\" value=\"false\" />"), family + ": " + template);
			assertTrue(template.contains("styleClass=\"skyve-global-messages\""), family + ": " + template);
			assertTrue(headResources.contains("skyve/prime/skyve-min.js?v=#{bean.webResourceFileVersion}"),
					family + ": " + headResources);
			// the only c:if is the SAIL recorder's tag, which must add nothing to the page unless the session records
			assertFalse(headResources.replace(PrimeFacesHeadSailRecorderTest.RECORDER, "").contains("<c:if"), family + ": " + headResources);
			assertFalse(bodyResources.contains("<c:if"), family + ": " + bodyResources);
		}
	}

	/**
	 * Checks every family: its template shows the environment banners and sets the base href before the
	 * {@code templateHead} insert; its view loads the Vue list grid's entry module and stylesheet exactly once each,
	 * only where the Vue list grid is on, by relative URLs on the plain static path {@code skyve/vue/} (which resolve
	 * against that base href), and loads no Vue file as a Faces resource: the entry imports its chunks relative to its
	 * own URL, which a Faces resource URL would break.
	 */
	@Test
	void everyFamilyShowsEnvironmentBannersAndLoadsTheVueListGridEntry() throws IOException {
		for (String family : FAMILIES) {
			String template = read("WEB-INF/pages/templates/" + family + "/template.xhtml");
			String view = read("WEB-INF/pages/templates/" + family + "/view.xhtml");

			assertTrue(template.contains("<h:outputText value=\"#{bean.environmentBanners}\" escape=\"false\" />"),
						family + ": " + template);
			int base = template.indexOf("<base href=\"#{bean.baseHref}\" />");
			assertTrue((base >= 0) && (base < template.indexOf("<ui:insert name=\"templateHead\" />")), family + ": " + template);
			int vueOn = view.indexOf("<c:if test=\"#{vue}\">");
			assertTrue(vueOn >= 0, family + ": " + view);
			int vueOff = view.indexOf("</c:if>", vueOn);
			int script = view.indexOf(VUE_LIST_GRID_SCRIPT);
			int stylesheet = view.indexOf(VUE_LIST_GRID_STYLESHEET);
			assertTrue((vueOn < script) && (script < vueOff), family + ": " + view);
			assertTrue((vueOn < stylesheet) && (stylesheet < vueOff), family + ": " + view);
			assertEquals(1, occurrences(view, VUE_LIST_GRID_SCRIPT), family + ": " + view);
			assertEquals(1, occurrences(view, VUE_LIST_GRID_STYLESHEET), family + ": " + view);
			assertFalse(view.contains("name=\"vue/"), family + ": " + view);
			assertFalse(view.contains("skyvevue"), family + ": " + view);
		}
	}

	/**
	 * Checks that editorial's palette bridge for the Vue list grid is one plain link after the grid's stylesheet, so
	 * that it still loads after it (Faces would move an {@code h:outputStylesheet} above the view's plain tags), and
	 * that the other families have no bridge.
	 */
	@Test
	void editorialLoadsItsVuePaletteBridgeAfterTheListGridStylesheet() throws IOException {
		String view = read("WEB-INF/pages/templates/editorial/view.xhtml");
		String bridge = "<link type=\"text/css\" rel=\"stylesheet\" "
				+ "href=\"#{resource['skyve:editorial/assets/css/vue.css']}&amp;v=#{bean.webResourceFileVersion}\" />";

		int stylesheet = view.indexOf(VUE_LIST_GRID_STYLESHEET);
		int palette = view.indexOf(bridge);
		assertEquals(1, occurrences(view, bridge), view);
		assertTrue((stylesheet >= 0) && (stylesheet < palette) && (palette < view.indexOf("</c:if>", stylesheet)), view);
		assertFalse(view.contains("<h:outputStylesheet library=\"skyve\" name=\"editorial/assets/css/vue.css"), view);
		for (String family : List.of("ecuador", "ultima", "diamond")) {
			String other = read("WEB-INF/pages/templates/" + family + "/view.xhtml");
			assertFalse(other.contains("editorial/assets/css/vue.css"), family + ": " + other);
		}
	}

	@Test
	void resolvedPropertiesReplaceFamilyParsingAndFallbacks() throws IOException {
		String editorialHead = read("WEB-INF/pages/templates/editorial/head-resources.xhtml");
		String ecuadorBody = read("WEB-INF/pages/templates/ecuador/body-resources.xhtml");
		String ultima = read("WEB-INF/pages/templates/ultima/template.xhtml");
		String diamond = read("WEB-INF/pages/templates/diamond/template.xhtml");
		String diamondBody = read("WEB-INF/pages/templates/diamond/body-resources.xhtml");

		assertTrue(editorialHead.contains("_skyveTheme.baseColour"), editorialHead);
		assertTrue(editorialHead.contains("_skyveTheme.forcedDark"), editorialHead);
		assertTrue(editorialHead.contains("not _skyveTheme.smartClient"), editorialHead);
		assertTrue(ecuadorBody.contains("_skyveTheme.baseColour"), ecuadorBody);
		assertTrue(ultima.contains("_skyveTheme.baseColour"), ultima);
		assertTrue(ultima.contains("_skyveTheme.layoutStyleClass"), ultima);
		assertTrue(diamond.contains("_skyveTheme.layoutStyleClass"), diamond);
		assertTrue(diamondBody.contains("_skyveTheme.scheme"), diamondBody);
	}

	@Test
	void dynamicClientPagesUseOnlyResolvedTemplateName() throws IOException {
		String expected = "concat(_skyveTheme.templateName).concat('/view.xhtml')";
		for (String pageName : DYNAMIC_CLIENT_PAGES) {
			String page = read(pageName);
			assertTrue(page.contains(expected), pageName + ": " + page);
			assertEquals(1, occurrences(page, expected), pageName + ": " + page);
			assertFalse(page.contains("skyve.userAgentType"), pageName + ": " + page);
		}
	}

	@Test
	void allWarFaceletsRejectRawThemeLogicAndEmulationPropagation() throws IOException {
		try (Stream<Path> files = Files.walk(webappRoot())) {
			for (Path file : files.filter(path -> path.toString().endsWith(".xhtml")).toList()) {
				String page = Files.readString(file);
				String description = file + ": " + page;
				assertFalse(RAW_TEMPLATE_NAME.matcher(page).find(), description);
				assertFalse(page.contains("getThemeColour("), description);
				assertFalse(page.contains("pfTheme"), description);
				assertFalse(page.contains(".split('-')"), description);
				assertFalse(page.contains("_ua"), description);
				assertFalse(page.contains("device.jsp?ua="), description);
				for (String line : page.lines().toList()) {
					if ((line.contains("value=\"Profile\"") || line.contains("value=\"Account\"")) && line.contains("url=")) {
						assertFalse(line.contains("getEmulationAwareUrl("), file + ": " + line);
					}
				}
			}
		}
	}

	@Test
	void developerGuideExamplesTrackPublicApisAndDeployedCommands() throws IOException {
		Path guidePath = repositoryRoot().resolve("docs/theme-resolution.md");
		String guide = Files.readString(guidePath);

		UxUi desktop = UxUi.newSmartClient(UxUi.DESKTOP_NAME, "Tahoe", "casablanca", "smartclient");
		UxUi vendor = UxUi.newPrimeFaces("tablet", "vendor-template", "vendor-theme", "indigo");

		assertNull(desktop.getPfTemplateName());
		assertEquals("indigo", vendor.getPfThemeColour());
		assertTrue(guide.contains("<direct path=\"/special/welcome.xhtml\" uxui=\"specialWelcome\" />"), guide);
		assertTrue(guide.contains("public UxUi resolve(String name)"), guide);
		assertTrue(guide.contains("UxUi.newPrimeFaces(\"phone\", \"editorial\", \"skyve\", \"blue\")"), guide);
		assertTrue(guide.contains("UxUi.newSmartClient("), guide);
		assertTrue(guide.contains("SKYVE_DEPLOYED_IT_TEST=example.ReusableHarnessIT tools/deployed-it/run.sh --validate-only"),
				guide);
		assertTrue(guide.contains(
				"SKYVE_DEPLOYED_IT_TEST=org.skyve.impl.web.faces.ThemeResolutionLifecycleIT"), guide);
		assertTrue(Files.readString(repositoryRoot().resolve("skyve-war/pom.xml"))
				.contains("<id>deployed-it</id>"));
		assertTrue(Files.isRegularFile(repositoryRoot().resolve("tools/deployed-it/run.sh")));
	}

	private static void assertSharedIframePage(String page) {
		assertTrue(page.contains("template=\"/WEB-INF/pages/templates/iframe/template.xhtml\""), page);
		assertFalse(page.contains("skyve/prime/skyve-min.js"), page);
	}

	private static int occurrences(String value, String token) {
		int result = 0;
		int offset = 0;
		while ((offset = value.indexOf(token, offset)) >= 0) {
			result++;
			offset += token.length();
		}
		return result;
	}

	/**
	 * The pages focus their first input only when they are loaded (a GET), never after an ajax response or another
	 * postback: the one {@code p:focus} is the shared include's, rendered only when not a postback.
	 */
	@Test
	void pagesFocusTheirFirstInputOnlyWhenLoaded() throws IOException {
		String include = read("WEB-INF/pages/includes/formFocusAndPush.xhtml");
		assertTrue(include.contains("<p:focus rendered=\"#{not facesContext.postback}\" />"), include);
		Pattern focus = Pattern.compile("<p:focus", Pattern.LITERAL);
		try (Stream<Path> files = Files.walk(webappRoot())) {
			for (Path file : files.filter(path -> path.toString().endsWith(".xhtml")).toList()) {
				String page = Files.readString(file);
				int focuses = focus.split(page, -1).length - 1;
				assertTrue(file.endsWith("formFocusAndPush.xhtml") ? (focuses == 1) : (focuses == 0), file + ": " + page);
			}
		}
		for (String page : List.of("external/home.xhtml", "external/edit.xhtml", "external/list.xhtml", "external/map.xhtml",
									"external/public.xhtml", "external/selfRegister.xhtml", "external/startup.xhtml")) {
			assertTrue(read(page).contains("<ui:include src=\"/WEB-INF/pages/includes/formFocusAndPush.xhtml\">"), page);
		}
	}

	private static String read(String relativePath) throws IOException {
		return Files.readString(webappRoot().resolve(relativePath));
	}

	/**
	 * Returns skyve-war's webapp directory, whether the tests run from skyve-war or from the repository root.
	 * @return the webapp directory
	 */
	static Path webappRoot() {
		Path fromModule = Path.of("src/main/webapp");
		return Files.isDirectory(fromModule) ? fromModule : Path.of("skyve-war/src/main/webapp");
	}

	/**
	 * Returns the repository root, whether the tests run from skyve-war or from the repository root.
	 * @return the repository root
	 */
	static Path repositoryRoot() {
		Path fromModule = Path.of("..").toAbsolutePath().normalize();
		return Files.isRegularFile(fromModule.resolve("docs/theme-resolution.md"))
				? fromModule
				: Path.of("").toAbsolutePath().normalize();
	}
}
