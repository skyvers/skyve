package org.skyve.impl.web.faces.views;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;

/**
 * Where the pages put the cockpit (plan_cockpit.md, C1 steps 5, 8 and 9): the order and the guards, not the markup's
 * text. SmartClient's home page and the editorial template load it, place its button before the avatar and its panel,
 * and tell it when the push stream opens, all only for a user who can use the cockpit (and, in editorial, only on a
 * page with the user's frame); ecuador, diamond and ultima have no cockpit and keep their placeholders. How it looks
 * and docks is checked in the browser (cockpit.suite.xml).
 */
@SuppressWarnings({ "static-method", "java:S1192" }) // Repeated literals are deliberate Facelets structure contracts.
class CockpitTemplateStructureTest {
	private static final Path WEBAPP = Path.of("src/main/webapp");
	private static final Path TEMPLATES = WEBAPP.resolve("WEB-INF/pages/templates");
	private static final Path WEB_RESOURCES = Path.of("../skyve-web/src/main/resources/META-INF/resources");
	private static final String PANEL = "<cockpit:panel ";

	@Test
	void theStreamCallsAnOpenFunctionOnlyWhenOneIsGiven() throws IOException {
		String connect = Files.readString(WEB_RESOURCES.resolve("sse/connect.xhtml"));

		assertAll(() -> assertTrue(connect.contains("<cc:attribute name=\"onOpen\" default=\"\" />"), connect),
					() -> assertTrue(connect.contains("SKYVE.connectPush((data) => #{cc.attrs.onMessage}(data)#{empty cc.attrs.onOpen ? '' : ', () => '.concat(cc.attrs.onOpen).concat('()')});"),
										"written only when given, and both looked up when they are called"),
					() -> assertTrue(connect.contains("window.addEventListener('load', "), "at load, when the page's scripts are there"));
	}

	@Test
	void theCompositeMountsThePanelAndTellsItTheRecordOnEveryRender() throws IOException {
		String panel = Files.readString(WEB_RESOURCES.resolve("cockpit/panel.xhtml"));
		int host = panel.indexOf("id=\"skyveCockpitHost\"");
		int mount = panel.indexOf("SKYVE.cockpit.mount(");
		int context = panel.indexOf("SKYVE.cockpit.context(");
		int autoUpdate = panel.indexOf("<p:autoUpdate");

		assertAll(() -> assertTrue((host >= 0) && (host < mount) && (mount < context), "the host, then the mount, then the context"),
					() -> assertTrue(panel.contains("renderer: 'pf'"), panel),
					() -> assertTrue(panel.lastIndexOf("<p:outputPanel", context) > mount && (autoUpdate > context), "the context is rendered again with every ajax response"));
	}

	@Test
	void editorialPlacesTheCockpitOnlyForItsUsersOnPagesWithTheirFrame() throws IOException {
		String template = Files.readString(TEMPLATES.resolve("editorial/template.xhtml"));
		String head = Files.readString(TEMPLATES.resolve("editorial/head-resources.xhtml"));
		String guard = "<c:if test=\"#{showCockpit}\">";
		int button = template.indexOf("id=\"cockpitButton\"");
		int attach = template.indexOf("SKYVE.cockpit.attachButton(");
		int avatar = template.indexOf("<p:avatar id=\"avatar\"");
		int panel = template.indexOf(PANEL);
		int loads = head.indexOf("skyve/vue/cockpit.js");

		assertAll(() -> assertTrue(template.contains("<c:set var=\"showCockpit\" value=\"#{bean.canUseCockpit and (showSwitchMode or showLogout)}\" />"),
										"one condition: the user can use the cockpit, on a page with the user's frame"),
					() -> assertTrue(template.indexOf("<c:set var=\"showCockpit\"") < template.indexOf("<h:head"), "set before its first use"),
					() -> assertTrue(template.contains("<ui:param name=\"showCockpit\" value=\"#{showCockpit}\" />"), "passed to the head resources"),
					() -> assertTrue(guarded(template, guard, attach) && (template.lastIndexOf(guard, button) > template.indexOf("<ul class=\"icons\">")), "the button is guarded"),
					() -> assertTrue((button < attach) && (attach < avatar), "the button, then its attach, before the avatar"),
					() -> assertFalse(template.contains("<p:badge"), "the placeholder is replaced"),
					() -> assertTrue(guarded(template, guard, panel), "the panel is guarded"),
					() -> assertTrue((panel > template.indexOf("<div id=\"wrapper\"")) && (panel < template.indexOf("<ui:include src=\"./body-resources.xhtml\">")), "the panel is outside the wrapper"),
					() -> assertEquals(1, occurrences(template, PANEL), template),
					() -> assertTrue(template.contains("onOpen=\"#{showCockpit ? 'SKYVE.cockpit.changed' : ''}\""), "the stream hook is guarded"),
					() -> assertTrue(head.lastIndexOf("rendered=\"#{not iframe and showCockpit}\"", loads) >= 0, "the scripts are guarded"),
					() -> assertTrue(head.indexOf("montserrat.css") < loads, "Montserrat is loaded first"),
					() -> assertTrue(head.indexOf("skyve/prime/skyve-min.js") < loads, "the call queue is defined first"));
	}

	@Test
	void smartClientLoadsTheCockpitOnlyForItsUsers() throws IOException {
		String home = Files.readString(WEBAPP.resolve("desktop/home.xhtml"));
		String guard = "<c:if test=\"#{desktop.canUseCockpit}\">";
		int font = home.indexOf("montserrat/montserrat.css");
		int css = home.indexOf("skyve/vue/cockpit.css");
		int entry = home.indexOf("skyve/vue/cockpit.js");
		int mount = home.indexOf("isc.BizUtil.cockpitMount=");

		assertAll(() -> assertTrue(guarded(home, guard, entry) && (home.lastIndexOf(guard, font) > home.indexOf("<h:head>")), "the head's loads are guarded"),
					() -> assertTrue((font < css) && (css < entry) && (entry < home.indexOf("</h:head>")), home),
					() -> assertTrue(home.lastIndexOf("<h:outputScript>", mount) > home.lastIndexOf(guard, mount), "the options are written by h:outputScript, unescaped"),
					() -> assertTrue(guarded(home, guard, mount), "the options are guarded"),
					() -> assertTrue(mount > home.indexOf("skyve/desktop/skyve-min.js"), "the options are set once BizUtil exists"),
					() -> assertTrue(mount < home.indexOf("#{desktop.menuScript}"), "and before the menu script builds the layout"),
					() -> assertTrue(home.contains("onOpen=\"#{desktop.canUseCockpit ? 'SKYVE.cockpit.changed' : ''}\""), "the stream hook is guarded"));
	}

	@Test
	void ecuadorDiamondAndUltimaHaveNoCockpit() throws IOException {
		List<Executable> checks = new ArrayList<>();
		for (String family : List.of("ecuador", "diamond", "ultima")) {
			try (var files = Files.list(TEMPLATES.resolve(family))) {
				for (Path file : files.filter(path -> path.toString().endsWith(".xhtml")).toList()) {
					String page = Files.readString(file);
					checks.add(() -> assertFalse(page.contains("cockpit"), file.toString()));
					checks.add(() -> assertFalse(page.contains("onOpen"), file.toString()));
				}
			}
		}
		// their placeholders stay as they were
		String placeholder = "<p:badge value=\"4\" visible=\"false\">";
		checks.add(() -> assertTrue(Files.readString(TEMPLATES.resolve("ecuador/topbar.xhtml")).contains(placeholder)));
		checks.add(() -> assertTrue(Files.readString(TEMPLATES.resolve("ultima/topbar.xhtml")).contains(placeholder)));
		assertAll(checks.stream());
	}

	/**
	 * Whether the text at an index is inside the nearest c:if guard before it.
	 */
	private static boolean guarded(String page, String guard, int index) {
		int start = page.lastIndexOf(guard, index);
		return (index >= 0) && (start >= 0) && (! page.substring(start, index).contains("</c:if>"));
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
}
