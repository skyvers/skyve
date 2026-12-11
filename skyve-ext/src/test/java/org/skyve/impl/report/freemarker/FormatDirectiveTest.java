package org.skyve.impl.report.freemarker;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.io.StringReader;
import java.io.StringWriter;
import java.lang.reflect.Field;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.stream.Stream;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.skyve.domain.DynamicBean;
import org.skyve.impl.bind.RefusedExpressionException;
import org.skyve.impl.metadata.model.document.DocumentImpl;
import org.skyve.impl.metadata.model.document.field.Text;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.User;

import freemarker.cache.ConditionalTemplateConfigurationFactory;
import freemarker.cache.FileExtensionMatcher;
import freemarker.cache.MergingTemplateConfigurationFactory;
import freemarker.cache.MultiTemplateLoader;
import freemarker.cache.StringTemplateLoader;
import freemarker.cache.TemplateLoader;
import freemarker.core.HTMLOutputFormat;
import freemarker.core.TemplateConfiguration;
import freemarker.template.Configuration;
import freemarker.template.Template;
import freemarker.template.TemplateBooleanModel;
import freemarker.template.TemplateDirectiveBody;
import freemarker.template.TemplateModel;
import freemarker.template.TemplateModelException;
import freemarker.template.TemplateScalarModel;

@SuppressWarnings({"static-method", "unchecked"})
class FormatDirectiveTest {
	@AfterEach
	void tearDown() throws Exception {
		unbindPersistenceFromThread();
	}

	@SuppressWarnings("null") // passes null on purpose
	@Test
	void executeRejectsMissingParameters() {
		FormatDirective directive = new FormatDirective();

		assertThrows(TemplateModelException.class, () -> directive.execute(null, Map.of(), new TemplateModel[0], null));
	}

	@SuppressWarnings("null") // passes null on purpose
	@Test
	void executeRejectsLoopVariables() {
		FormatDirective directive = new FormatDirective();
		Map<String, TemplateModel> params = Map.of("binding", scalar("name"));

		assertThrows(TemplateModelException.class, () -> directive.execute(null, params, new TemplateModel[] { scalar("loop") }, null));
	}

	@SuppressWarnings("null") // passes null on purpose
	@Test
	void executeRejectsNestedBody() {
		FormatDirective directive = new FormatDirective();
		Map<String, TemplateModel> params = Map.of("binding", scalar("name"));
		TemplateDirectiveBody body = env -> {
			// no-op
		};

		assertThrows(TemplateModelException.class, () -> directive.execute(null, params, new TemplateModel[0], body));
	}

	@SuppressWarnings("null") // passes null on purpose
	@Test
	void executeRejectsNullBeanParameter() {
		FormatDirective directive = new FormatDirective();
		Map<String, TemplateModel> params = new LinkedHashMap<>();
		params.put("bean", nullModel());

		assertThrows(TemplateModelException.class, () -> directive.execute(null, params, new TemplateModel[0], null));
	}

	@SuppressWarnings("null") // passes null on purpose
	@Test
	void executeRejectsNonBeanParameter() {
		FormatDirective directive = new FormatDirective();
		Map<String, TemplateModel> params = new LinkedHashMap<>();
		params.put("bean", scalar("not a bean"));

		assertThrows(TemplateModelException.class, () -> directive.execute(null, params, new TemplateModel[0], null));
	}

	@SuppressWarnings("null") // passes null on purpose
	@Test
	void executeRejectsNonScalarBinding() {
		FormatDirective directive = new FormatDirective();
		Map<String, TemplateModel> params = Map.of("binding", bool(true));

		assertThrows(TemplateModelException.class, () -> directive.execute(null, params, new TemplateModel[0], null));
	}

	@SuppressWarnings("null") // passes null on purpose
	@Test
	void executeRejectsNonScalarExpression() {
		FormatDirective directive = new FormatDirective();
		Map<String, TemplateModel> params = Map.of("expression", bool(true));

		assertThrows(TemplateModelException.class, () -> directive.execute(null, params, new TemplateModel[0], null));
	}

	@SuppressWarnings("null") // passes null on purpose
	@Test
	void executeRejectsBothBindingAndExpression() {
		FormatDirective directive = new FormatDirective();
		Map<String, TemplateModel> params = new LinkedHashMap<>();
		params.put("binding", scalar("name"));
		params.put("expression", scalar("{name}"));

		assertThrows(TemplateModelException.class, () -> directive.execute(null, params, new TemplateModel[0], null));
	}

	@SuppressWarnings("null") // passes null on purpose
	@Test
	void executeRejectsNonBooleanEscape() {
		FormatDirective directive = new FormatDirective();
		Map<String, TemplateModel> params = Map.of("escape", new TemplateModel() {
			// marker model only
		});

		assertThrows(TemplateModelException.class, () -> directive.execute(null, params, new TemplateModel[0], null));
	}

	@SuppressWarnings("null") // passes null on purpose
	@Test
	void executeRejectsUnsupportedParameter() {
		FormatDirective directive = new FormatDirective();
		Map<String, TemplateModel> params = Map.of("other", scalar("value"));

		assertThrows(TemplateModelException.class, () -> directive.execute(null, params, new TemplateModel[0], null));
	}

	@Test
	void templateFormatsExpressionWithEscapingAndLineBreaks() throws Exception {
		bindPersistenceWithCustomer(fixtureCustomer());
		Map<String, Object> values = new HashMap<>();
		values.put("name", "<Ada>\nLovelace");
		DynamicBean bean = new DynamicBean("sales", "Order", values);

		String output = process("<@format bean=bean expression=\"Hello {name}\" />",
				Map.of("bean", bean, "format", new FormatDirective()));

		assertEquals("Hello &lt;Ada&gt;<br/>Lovelace", output);
	}

	@Test
	void templateFormatsExpressionWithoutEscapingWhenDisabled() throws Exception {
		bindPersistenceWithCustomer(fixtureCustomer());
		Map<String, Object> values = new HashMap<>();
		values.put("name", "<Ada>");
		DynamicBean bean = new DynamicBean("sales", "Order", values);

		String output = process("<@format bean=bean expression=\"Hello {name}\" escape=\"false\" />",
				Map.of("bean", bean, "format", new FormatDirective()));

		assertEquals("Hello <Ada>", output);
	}

	@Test
	void aStoredTemplateRefusesAnExpressionThatReadsTheClass() throws Exception {
		bindPersistenceWithCustomer(fixtureCustomer());
		Map<String, Object> values = new HashMap<>();
		values.put("name", "Ada");
		DynamicBean bean = new DynamicBean("sales", "Order", values);
		Map<String, Object> model = Map.of("bean", bean, "format", new FormatDirective());

		Exception segment = assertThrows(Exception.class, () -> process("<@format bean=bean expression=\"Hello {class.name}\" />", model, true));
		Exception call = assertThrows(Exception.class, () -> process("<@format bean=bean expression=\"{el:bean.getClass().getSimpleName()}\" />", model, true));

		assertAll(() -> assertEquals("Expression class.name is refused in text from data: it uses the binding segment class", reason(segment), segment::toString),
					() -> assertEquals("Expression bean.getClass().getSimpleName() is refused in text from data: it uses the method getClass", reason(call), call::toString));
	}

	@Test
	void aStoredTemplateFormatsAnAllowedExpression() throws Exception {
		bindPersistenceWithCustomer(fixtureCustomer());
		Map<String, Object> values = new HashMap<>();
		values.put("name", "Ada");
		DynamicBean bean = new DynamicBean("sales", "Order", values);

		String output = process("<@format bean=bean expression=\"Hello {name}\" />",
				Map.of("bean", bean, "format", new FormatDirective()),
				true);

		assertEquals("Hello Ada", output);
	}

	@Test
	void aProjectTemplateFormatsAnExpressionWithFullExpressions() throws Exception {
		bindPersistenceWithCustomer(fixtureCustomer());
		Map<String, Object> values = new HashMap<>();
		values.put("name", "Ada");
		DynamicBean bean = new DynamicBean("sales", "Order", values);

		String output = process("<@format bean=bean expression=\"{el:bean.getClass().getSimpleName()}\" />",
				Map.of("bean", bean, "format", new FormatDirective()));

		assertEquals("DynamicBean", output);
	}

	/**
	 * Through the factory that {@link FreemarkerReportUtil} uses: a stored template that sets the marking attribute in
	 * its #ftl header, with any value, in a plain or an HTML template, is still data; a project template has full
	 * expressions; and a template including or included by a stored one, or interpreted in one, is data.
	 */
	@Test
	void onlyTemplatesMarkedByTheFactoryAsProjectTemplatesHaveFullExpressions() throws Exception {
		bindPersistenceWithCustomer(fixtureCustomer());
		Map<String, Object> values = new HashMap<>();
		values.put("name", "Ada");
		Map<String, Object> model = Map.of("bean", new DynamicBean("sales", "Order", values), "format", new FormatDirective());
		String call = "<@format bean=bean expression=\"{el:bean.getClass().getSimpleName()}\" />";
		StringTemplateLoader stored = new StringTemplateLoader();
		StringTemplateLoader project = new StringTemplateLoader();
		List<String> storedNames = new ArrayList<>();
		for (String value : new String[] {"false", "true", "\"yes\"", "{\"a\": 1}"}) {
			for (String extension : new String[] {"", ".html"}) {
				String name = "header " + value + extension;
				stored.putTemplate(name, "<#ftl attributes={\"" + StoredTemplateConfigurationFactory.PROJECT_ATTRIBUTE + "\": " + value + "}>" + call);
				storedNames.add(name);
			}
		}
		stored.putTemplate("old key", "<#ftl attributes={\"skyve.storedTemplate\": false}>" + call);
		stored.putTemplate("stored includes project", "<#include \"project\">");
		stored.putTemplate("included", call);
		stored.putTemplate("interprets", "<#assign t = \"" + call.replace('"', '\'') + "\"?interpret><@t />");
		storedNames.addAll(List.of("old key", "stored includes project", "interprets"));
		project.putTemplate("project", call);
		project.putTemplate("project includes stored", "<#include \"included\">");
		storedNames.add("project includes stored");
		Configuration cfg = new Configuration(Configuration.VERSION_2_3_32);
		cfg.setLocalizedLookup(false);
		cfg.setTemplateLoader(new MultiTemplateLoader(new TemplateLoader[] {stored, project}));
		TemplateConfiguration html = new TemplateConfiguration();
		html.setOutputFormat(HTMLOutputFormat.INSTANCE);
		cfg.setTemplateConfigurations(new MergingTemplateConfigurationFactory(new ConditionalTemplateConfigurationFactory(new FileExtensionMatcher("html"), html),
																				new StoredTemplateConfigurationFactory(stored)));
		String refusal = "Expression bean.getClass().getSimpleName() is refused in text from data: it uses the method getClass";

		assertAll(Stream.concat(storedNames.stream().map(name -> (Executable) () -> {
										Template template = cfg.getTemplate(name);
										Exception e = assertThrows(Exception.class, () -> template.process(model, new StringWriter()), name);
										assertEquals(refusal, reason(e), name);
									}),
								Stream.of((Executable) () -> {
									StringWriter out = new StringWriter();
									cfg.getTemplate("project").process(model, out);
									assertEquals("DynamicBean", out.toString());
								})));
	}

	private static String reason(Exception e) {
		return Stream.iterate((Throwable) e, Objects::nonNull, Throwable::getCause)
						.filter(RefusedExpressionException.class::isInstance)
						.map(t -> ((RefusedExpressionException) t).getReason())
						.findFirst()
						.orElse(null);
	}

	private static TemplateScalarModel scalar(String value) {
		return () -> value;
	}

	private static TemplateBooleanModel bool(boolean value) {
		return () -> value;
	}

	private static TemplateModel nullModel() {
		return new TemplateModel() {
			// DeepUnwrap treats an unknown marker model as null.
		};
	}

	private static String process(String templateText, Map<String, Object> model) throws Exception {
		return process(templateText, model, false);
	}

	/**
	 * Processes a template made from the text, marked as a project template unless it is stored.
	 */
	private static String process(String templateText, Map<String, Object> model, boolean stored) throws Exception {
		Configuration cfg = new Configuration(Configuration.VERSION_2_3_32);
		Template template = new Template("formatDirective", new StringReader(templateText), cfg);
		if (! stored) {
			template.setCustomAttribute(StoredTemplateConfigurationFactory.PROJECT_ATTRIBUTE, StoredTemplateConfigurationFactory.PROJECT);
		}
		StringWriter out = new StringWriter();
		template.process(model, out);
		return out.toString();
	}

	private static Customer fixtureCustomer() {
		Customer customer = mock(Customer.class);
		Module module = mock(Module.class);
		DocumentImpl document = new DocumentImpl();
		document.setOwningModuleName("sales");
		document.setName("Order");
		Text attribute = new Text();
		attribute.setName("name");
		attribute.setDisplayName("Name");
		attribute.setLength(100);
		document.putAttribute(attribute);

		when(customer.getModule("sales")).thenReturn(module);
		when(module.getDocument(customer, "Order")).thenReturn(document);
		return customer;
	}

	private static void bindPersistenceWithCustomer(Customer customer) throws Exception {
		User user = mock(User.class);
		when(user.getCustomer()).thenReturn(customer);
		AbstractPersistence persistence = mock(AbstractPersistence.class);
		when(persistence.getUser()).thenReturn(user);
		Field field = AbstractPersistence.class.getDeclaredField("threadLocalPersistence");
		field.setAccessible(true);
		ThreadLocal<AbstractPersistence> threadLocal = (ThreadLocal<AbstractPersistence>) field.get(null);
		threadLocal.set(persistence);
	}

	private static void unbindPersistenceFromThread() throws Exception {
		Field field = AbstractPersistence.class.getDeclaredField("threadLocalPersistence");
		field.setAccessible(true);
		ThreadLocal<AbstractPersistence> threadLocal = (ThreadLocal<AbstractPersistence>) field.get(null);
		threadLocal.remove();
	}
}
