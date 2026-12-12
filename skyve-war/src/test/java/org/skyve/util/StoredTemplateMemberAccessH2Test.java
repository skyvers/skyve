package org.skyve.util;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.InputStream;
import java.io.StringWriter;
import java.nio.charset.StandardCharsets;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.skyve.CORE;
import org.skyve.EXT;
import org.skyve.domain.Bean;
import org.skyve.impl.report.freemarker.FreemarkerReportUtil;
import org.skyve.domain.types.DateOnly;
import org.skyve.domain.types.Decimal2;
import org.skyve.util.test.SkyveFixture.FixtureType;

import freemarker.template.Template;
import freemarker.template.TemplateException;
import modules.admin.ReportTemplate.ReportTemplateExtension;
import modules.admin.domain.ReportTemplate;
import modules.admin.domain.ReportTemplate.ReportType;
import modules.test.domain.AllAttributesPersistent;
import util.AbstractH2Test;

/**
 * Report templates stored in <code>admin.ReportTemplate</code> rows render with the stored templates' member access,
 * through the real datastore loader and persisted beans: the template the admin module generates, and the shipped
 * header it includes, render exactly as the same text does as a project template; a project template with Skyve's
 * directives renders as before; and a stored template calling a bean method fails naming it, through the path the admin
 * actions take, without running it.
 */
@SuppressWarnings("static-method")
class StoredTemplateMemberAccessH2Test extends AbstractH2Test {
	private static final String DIRECTIVES = "${bean.text}|<@format bean=bean binding=\"text\" />|<@format bean=bean expression=\"{text} and {normalInteger}\" />|" +
												"<@displayName bean=bean binding=\"text\" />|<@sqlformat value=bean.normalInteger />|${bean.decimal2?string('0.00')}|" +
												"${bean.date?string('yyyy-MM-dd')}|${bean.booleanFlag?c}";

	private AllAttributesPersistent bean;

	@BeforeAll
	static void initFreemarker() {
		FreemarkerReportUtil.init();
	}

	@BeforeEach
	void createBean() throws Exception {
		AllAttributesPersistent built = new DataBuilder().fixture(FixtureType.crud).build(AllAttributesPersistent.MODULE_NAME, AllAttributesPersistent.DOCUMENT_NAME);
		built.setText("hello world");
		built.setNormalInteger(Integer.valueOf(42));
		built.setBooleanFlag(Boolean.TRUE);
		built.setDecimal2(new Decimal2("12.5"));
		built.setDate(new DateOnly("2026-12-12"));
		bean = CORE.getPersistence().save(built);
	}

	/**
	 * The template the admin module generates for a new report, which includes the shipped header and its styles,
	 * renders from its row exactly as the same text renders as a project template over the same data.
	 */
	@Test
	void theGeneratedAdminTemplateRendersAsTheSameProjectTemplate() throws Exception {
		ReportTemplateExtension report = new DataBuilder().fixture(FixtureType.crud).build(ReportTemplate.MODULE_NAME, ReportTemplate.DOCUMENT_NAME);
		report.setName("Generated Pin");
		report.setReportType(ReportType.freemarker);
		report.setEnabled(Boolean.TRUE);
		report.setGenerateModuleName(AllAttributesPersistent.MODULE_NAME);
		report.setGenerateDocumentName(AllAttributesPersistent.DOCUMENT_NAME);
		report.generateInitialFreemarkerTemplate();
		report.getDatasets().clear();
		report.getParameters().clear();
		report.generateInitialDataset();
		report = CORE.getPersistence().save(report);
		String templateName = report.getTemplateName();
		FreemarkerReportUtil.addTemplate("project-" + templateName, Objects.requireNonNull(report.getTemplate()));
		List<Bean> records = report.getDatasets().stream()
										.filter(dataset -> "records".equals(dataset.getDatasetName()))
										.findFirst()
										.orElseThrow()
										.executeQuery();
		Map<String, Object> root = new HashMap<>();
		root.put("reportParameters", List.of());
		root.put("records", records);
		root.put("title", "Generated Pin");

		// the bizhub test customer has no logo, so the shipped header is used without its image
		String header;
		try (InputStream in = Thread.currentThread().getContextClassLoader().getResourceAsStream("templates/headerPortrait.ftlh")) {
			if (in == null) {
				throw new IllegalStateException("templates/headerPortrait.ftlh is not on the class path");
			}
			header = new String(in.readAllBytes(), StandardCharsets.UTF_8);
		}
		String headerWithoutImage = header.replace("<@image filename=\"logo.png\" alt=\"Skyve Logo\" height=\"40\" />", "");
		FreemarkerReportUtil.addTemplate("headerPortrait.ftlh", headerWithoutImage);

		// the shipped styles print the time of rendering
		String stored = FreemarkerReportUtil.runReport(templateName, Map.of()).replaceAll("content: \"[^\"]*\";", "content: NOW;");
		String project = FreemarkerReportUtil.createReport("project-" + templateName, root).replaceAll("content: \"[^\"]*\";", "content: NOW;");

		assertAll(() -> assertNotEquals(header, headerWithoutImage, "the shipped header has the image"),
					() -> assertEquals(project, stored),
					() -> assertTrue(stored.contains("<title>Generated Pin</title>"), stored),
					() -> assertTrue(stored.contains("content: NOW;"), stored),
					() -> assertTrue(stored.contains("hello world"), stored),
					() -> assertTrue(! stored.contains("No records."), stored));
	}

	/**
	 * A project template with Skyve's directives renders as before, calling a bean method too; the same text without
	 * the method call renders the same from a row.
	 */
	@Test
	void aProjectTemplateWithDirectivesRendersAsBefore() throws Exception {
		FreemarkerReportUtil.addTemplate("project-directives.ftlh", DIRECTIVES + "|${bean.originalValues()?size}");
		String storedName = saveStoredTemplate("Stored Directives", DIRECTIVES);
		Map<String, Object> model = Map.of("bean", bean);
		String expected = "hello world|hello world|hello world and 42|Text|42|12.50|2026-12-12|true";

		String project = FreemarkerReportUtil.createReport("project-directives.ftlh", model);
		String stored = FreemarkerReportUtil.createReport(storedName, model);

		assertAll(() -> assertEquals(expected + "|0", project),
					() -> assertEquals(expected, stored));
	}

	/**
	 * A stored template that calls a bean method fails through the path the admin actions and the report job take,
	 * naming the member; the setter does not run.
	 */
	@Test
	void aStoredTemplateCallingABeanMethodFailsNamingItThroughTheAdminPath() throws Exception {
		String methodName = saveStoredTemplate("Stored Method", "${bean.originalValues()?size}");
		String setterName = saveStoredTemplate("Stored Setter", "${bean.setText('pwned')}");
		Template method = EXT.getReporting().getFreemarkerTemplate(methodName);
		Template setter = EXT.getReporting().getFreemarkerTemplate(setterName);
		Map<String, Object> root = Map.of("bean", bean);

		TemplateException methodFailure = assertThrows(TemplateException.class, () -> method.process(root, new StringWriter()));
		TemplateException setterFailure = assertThrows(TemplateException.class, () -> setter.process(root, new StringWriter()));

		assertAll(() -> assertTrue(methodFailure.getMessage().contains("bean.originalValues"), methodFailure::getMessage),
					() -> assertTrue(methodFailure.getMessage().contains("AllowedMethods.allow()"), methodFailure::getMessage),
					() -> assertTrue(setterFailure.getMessage().contains("bean.setText"), setterFailure::getMessage),
					() -> assertEquals("hello world", bean.getText()));
	}

	/**
	 * Saves an enabled FreeMarker report template row.
	 *
	 * @return	the template name, which saving derives from the report name
	 */
	private static String saveStoredTemplate(String name, String template) {
		ReportTemplateExtension stored = new DataBuilder().fixture(FixtureType.crud).build(ReportTemplate.MODULE_NAME, ReportTemplate.DOCUMENT_NAME);
		stored.setName(name);
		stored.setReportType(ReportType.freemarker);
		stored.setEnabled(Boolean.TRUE);
		stored.setTemplate(template);
		return CORE.getPersistence().save(stored).getTemplateName();
	}
}
