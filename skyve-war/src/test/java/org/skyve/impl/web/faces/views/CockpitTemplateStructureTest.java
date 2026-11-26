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
 * Where the pages put the cockpit (plan_cockpit.md, C1 steps 5, 8 and 9): SmartClient's home page and the editorial
 * template load it, place its button before the avatar and its panel, and tell it when the push stream opens, all
 * only for a user who can use the cockpit; ecuador, diamond and ultima have no cockpit and keep their placeholders.
 */
@SuppressWarnings({ "static-method", "java:S1192" }) // Repeated literals are deliberate Facelets structure contracts.
class CockpitTemplateStructureTest {
	private static final Path WEBAPP = Path.of("src/main/webapp");
	private static final Path TEMPLATES = WEBAPP.resolve("WEB-INF/pages/templates");
	private static final Path WEB_RESOURCES = Path.of("../skyve-web/src/main/resources/META-INF/resources");
	private static final String CONNECT_ON_OPEN = "onOpen=\"#{bean.canUseCockpit ? 'SKYVE.cockpit.changed' : ''}\"";
	private static final String PANEL = "<cockpit:panel mount=\"#{bean.cockpitMount}\" context=\"#{bean.cockpitContext}\" />";

	@Test
	void theStreamCallsAnOpenFunctionOnlyWhenOneIsGiven() throws IOException {
		String connect = Files.readString(WEB_RESOURCES.resolve("sse/connect.xhtml"));

		assertAll(() -> assertTrue(connect.contains("<cc:attribute name=\"onMessage\" required=\"true\" />"), connect),
					() -> assertTrue(connect.contains("<cc:attribute name=\"onOpen\" default=\"\" />"), connect),
					() -> assertTrue(connect.contains("#{empty cc.attrs.onOpen ? '' : 'source.onopen = () => '.concat(cc.attrs.onOpen).concat('();')}"), connect),
					() -> assertEquals(1, occurrences(connect, "onopen"), connect));
	}

	@Test
	void theCompositeMountsThePanelAndTellsItTheRecordOnEveryRender() throws IOException {
		String panel = Files.readString(WEB_RESOURCES.resolve("cockpit/panel.xhtml"));
		int host = panel.indexOf("<div id=\"skyveCockpitHost\"></div>");
		int mount = panel.indexOf("SKYVE.cockpit.mount(document.getElementById('skyveCockpitHost'), Object.assign(#{cc.attrs.mount}, {renderer: 'pf'}));");
		int context = panel.indexOf("<h:outputScript>SKYVE.cockpit.context(#{cc.attrs.context});</h:outputScript>");

		assertAll(() -> assertTrue(panel.contains("<cc:attribute name=\"mount\" required=\"true\" />"), panel),
					() -> assertTrue(panel.contains("<cc:attribute name=\"context\" required=\"true\" />"), panel),
					() -> assertTrue((host >= 0) && (host < mount), panel),
					() -> assertTrue(mount < context, panel),
					() -> assertTrue(panel.indexOf("<p:autoUpdate />") > context, panel),
					() -> assertFalse(panel.contains("display: none\"></div>"), "the host is never display: none"));
	}

	@Test
	void editorialPlacesTheCockpitOnlyForItsUsers() throws IOException {
		String template = Files.readString(TEMPLATES.resolve("editorial/template.xhtml"));
		String head = Files.readString(TEMPLATES.resolve("editorial/head-resources.xhtml"));
		String guard = "<c:if test=\"#{bean.canUseCockpit}\">";
		int button = template.indexOf("<button type=\"button\" id=\"cockpitButton\" class=\"skyve-editorial-cockpit-button\" title=\"#{bean.i18n['cockpit.button']}\">");
		int attach = template.indexOf("<script type=\"text/javascript\">SKYVE.cockpit.attachButton(document.getElementById('cockpitButton'));</script>");
		int avatar = template.indexOf("<p:avatar id=\"avatar\"");
		int panel = template.indexOf(PANEL);
		String loads = "<ui:fragment rendered=\"#{not iframe and bean.canUseCockpit}\">"
						+ "<link type=\"text/css\" rel=\"stylesheet\" href=\"skyve/vue/cockpit.css?v=#{bean.webResourceFileVersion}\" />"
						+ "<script type=\"module\" src=\"skyve/vue/cockpit.js?v=#{bean.webResourceFileVersion}\"></script></ui:fragment>";

		assertAll(() -> assertTrue(template.contains("xmlns:cockpit=\"http://xmlns.jcp.org/jsf/composite/cockpit\""), template),
					() -> assertTrue(guarded(template, guard, attach) && (template.lastIndexOf(guard, button) > template.indexOf("<ul class=\"icons\">")), "the button is guarded"),
					() -> assertTrue((button < attach) && (attach < avatar), "the button, then its attach, before the avatar"),
					() -> assertFalse(template.contains("<p:badge"), "the placeholder is replaced"),
					() -> assertTrue(guarded(template, guard, panel) && (template.lastIndexOf(guard, panel) > template.indexOf("</p:ajaxStatus>")), "the panel is guarded"),
					() -> assertTrue((panel > template.indexOf("<div id=\"wrapper\"")) && (panel < template.indexOf("<ui:include src=\"./body-resources.xhtml\">")), "the panel is outside the wrapper"),
					() -> assertEquals(1, occurrences(template, PANEL), template),
					() -> assertTrue(template.contains("<sse:connect rendered=\"#{not empty request.remoteUser}\" onMessage=\"SKYVE.PF.onPushMessage\" " + CONNECT_ON_OPEN + " />"), template),
					() -> assertTrue(head.contains(loads), head),
					() -> assertTrue(head.indexOf("montserrat.css") < head.indexOf(loads), "Montserrat is loaded first"),
					() -> assertTrue(head.indexOf("skyve/prime/skyve-min.js") < head.indexOf(loads), "the call queue is defined first"));
	}

	@Test
	void editorialDocksThePanelAndStylesTheButton() throws IOException {
		Path editorial = Path.of("../skyve-web/src/css/editorial/main.css");
		String css = Files.readString(editorial);
		String packaged = Files.readString(WEB_RESOURCES.resolve("skyve/editorial/assets/css/main-min.css"));

		assertAll(() -> assertTrue(css.contains("body.skyve-cockpit-docked #skyveCockpitHost {\n\tbottom: 0;\n\tposition: fixed;\n\tright: 0;\n\ttop: 0;\n\twidth: var(--skyve-cockpit-width);"), css),
					() -> assertTrue(css.contains("body.skyve-cockpit-docked #wrapper {\n\tmargin-right: var(--skyve-cockpit-width);\n}"), css),
					() -> assertTrue(css.contains("body.skyve-cockpit-docked #sidebarWrapper .skyve-action-bar,"), css),
					() -> assertTrue(css.contains("#header .skyve-editorial-cockpit-button {"), css),
					() -> assertTrue(css.contains("#header .skyve-editorial-cockpit-button[aria-pressed=\"true\"] {"), css),
					() -> assertFalse(css.contains("#skyveCockpitHost {\n\tdisplay: none"), css),
					() -> assertTrue(packaged.contains("body.skyve-cockpit-docked #skyveCockpitHost{"), "main-min.css is built from main.css"),
					() -> assertTrue(packaged.contains(".skyve-editorial-cockpit-button[aria-pressed=true]"), "main-min.css is built from main.css"));
	}

	@Test
	void smartClientLoadsTheCockpitOnlyForItsUsers() throws IOException {
		String home = Files.readString(WEBAPP.resolve("desktop/home.xhtml"));
		String guard = "<c:if test=\"#{desktop.canUseCockpit}\">";
		int font = home.indexOf("<link type=\"text/css\" rel=\"stylesheet\" href=\"skyve/editorial/assets/fonts/montserrat/montserrat.css?v=#{desktop.webResourceFileVersion}\" />");
		int css = home.indexOf("<link type=\"text/css\" rel=\"stylesheet\" href=\"skyve/vue/cockpit.css?v=#{desktop.webResourceFileVersion}\" />");
		int entry = home.indexOf("<script type=\"module\" src=\"skyve/vue/cockpit.js?v=#{desktop.webResourceFileVersion}\"></script>");
		int mount = home.indexOf("<script type=\"text/javascript\">isc.BizUtil.cockpitMount=#{desktop.cockpitMount};</script>");

		assertAll(() -> assertTrue(guarded(home, guard, entry) && (home.lastIndexOf(guard, font) > home.indexOf("<h:head>")), "the head's loads are guarded"),
					() -> assertTrue((font < css) && (css < entry) && (entry < home.indexOf("</h:head>")), home),
					() -> assertTrue(mount > home.indexOf("skyve/desktop/skyve-min.js"), "the options are set once BizUtil exists"),
					() -> assertTrue(mount < home.indexOf("#{desktop.menuScript}"), "and before the menu script builds the layout"),
					() -> assertTrue(home.substring(home.lastIndexOf(guard, mount) + guard.length(), mount).isBlank(), "the options are guarded"),
					() -> assertTrue(home.contains("<sse:connect onMessage=\"isc.BizUtil.onPushMessage\" onOpen=\"#{desktop.canUseCockpit ? 'SKYVE.cockpit.changed' : ''}\" />"), home),
					() -> assertTrue(home.contains(".skyveCockpitButton[aria-pressed=\"true\"] {"), "the pressed look is SmartClient's own"));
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
