package org.skyve.impl.report.freemarker;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyInt;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

import java.io.StringWriter;
import java.lang.reflect.Field;
import java.util.Date;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.atomic.AtomicReference;
import java.util.function.Function;
import java.util.stream.Stream;

import org.apache.commons.beanutils.BasicDynaBean;
import org.apache.commons.beanutils.BasicDynaClass;
import org.apache.commons.beanutils.DynaBean;
import org.apache.commons.beanutils.DynaProperty;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.mockito.ArgumentMatchers;
import org.skyve.domain.Bean;
import org.skyve.domain.DynamicBean;
import org.skyve.domain.app.admin.ReportTemplate;
import org.skyve.domain.types.DateOnly;
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.OptimisticLock;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.controller.AllowedMethods;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.DocumentPermissionScope;
import org.skyve.metadata.user.User;
import org.skyve.persistence.DocumentFilter;
import org.skyve.persistence.DocumentQuery;
import org.skyve.persistence.Persistence;

import freemarker.core.ParseException;
import freemarker.ext.beans.ClassMemberAccessPolicy;
import freemarker.template.Template;
import freemarker.template.TemplateException;

/**
 * Report templates stored in <code>admin.ReportTemplate</code> rows read Java objects through
 * {@link StoredTemplateMemberAccessPolicy}, by every way their text can run, while project templates render as before.
 * The stored rows are answered by a mocked persistence, by name; project templates are added in code, and one is on the
 * test class path under <code>/templates</code>.
 */
@SuppressWarnings("static-method")
class StoredTemplateMemberAccessTest {
	/**
	 * A Skyve document with a value of each kind a stored template may read, and methods it may not call.
	 */
	public interface Ledger extends Bean {
		/** @return	text */
		String getText();
		/** @return	a Skyve decimal */
		Decimal2 getAmount();
		/** @return	a date */
		DateOnly getDate();
		/** @return	an enum */
		Status getStatus();
		/** @return	a list of beans */
		List<Ledger> getLines();
		/** @return	a boolean property read through is */
		boolean isActive();
		/** @param text	text */
		void setText(String text);
		/** @return	a method that is not a getter */
		String summary();
	}

	/**
	 * A Skyve document with a method an application allows by name.
	 */
	public interface Agreement extends Bean {
		/**
		 * @param from	from
		 * @param to	to
		 * @return	the lines in the range
		 */
		String linesInRange(int from, int to);
	}

	/**
	 * An enum value.
	 */
	public enum Status {
		/** open */
		OPEN
	}

	/**
	 * A bean with methods named like getters that are not property getters.
	 */
	public interface Odd extends Bean {
		/**
		 * @return	a value
		 */
		static String getStatic() {
			return "static";
		}

		/**
		 * @param index	an index
		 * @return	a value
		 */
		String getWith(int index);

		/**
		 * @return	a value
		 */
		String get();

		/**
		 * Returns nothing.
		 */
		void getNothing();

		/**
		 * @return	a value
		 */
		String isNotBoolean();

		/**
		 * @return	a value
		 */
		Boolean isBoxed();
	}

	/**
	 * A dyna bean with get methods that are not its generic get.
	 */
	public static class OddDyna extends BasicDynaBean {
		private static final long serialVersionUID = 1L;

		/**
		 * @param dynaClass	the dyna class
		 */
		public OddDyna(BasicDynaClass dynaClass) {
			super(dynaClass);
		}

		/**
		 * @param key	a key
		 * @return	the key
		 */
		public static Object get(Object key) {
			return key;
		}

		/**
		 * @param index	an index
		 * @return	the index
		 */
		public Object get(Integer index) {
			return index;
		}
	}

	/**
	 * A class with a public field and a public constructor.
	 */
	public static class Holder {
		/** A public field. */
		public String value = "value";
	}

	private static final String CLASS_PATH_PROJECT = "ftlAccessProject.ftlh";

	private final Map<String, ReportTemplate> rows = new HashMap<>();
	private Ledger ledger;
	private Ledger line;

	@BeforeEach
	void setUp() throws Exception {
		FreemarkerReportUtil.init();
		bindPersistence();
		ledger = ledger("Ada");
		line = ledger("Bob");
		when(ledger.getLines()).thenReturn(List.of(ledger, line));
	}

	@AfterEach
	void tearDown() throws Exception {
		threadLocalPersistence().remove();
	}

	/**
	 * A stored template reads text, a Skyve decimal, a date, an enum, a boolean, a list and its beans exactly as the
	 * same text renders as a project template.
	 */
	@Test
	void aStoredTemplateReadsEveryAllowedKindOfValueAsAProjectTemplateDoes() throws Exception {
		String text = "${row.text}|${row.amount}|${row.amount?string('0.00')}|${row.date?string('yyyy-MM-dd')}|${row.status}|" +
						"${row.active?c}|${row.lines?size}|<#list row.lines as l>${l.text}</#list>|${row.getText()}|${row.bizKey}";
		store("stored-allowed.ftlh", text);
		FreemarkerReportUtil.addTemplate("project-allowed.ftlh", text);
		Map<String, Object> model = Map.of("row", ledger);

		String stored = FreemarkerReportUtil.createReport("stored-allowed.ftlh", model);
		String project = FreemarkerReportUtil.createReport("project-allowed.ftlh", model);

		assertAll(() -> assertEquals("Ada|12.5|12.50|2026-12-12|OPEN|true|2|AdaBob|Ada|key Ada", stored),
					() -> assertEquals(project, stored));
	}

	/**
	 * A stored template reads the columns of an SQL or class dataset row, a dyna bean, through its generic get, and
	 * nothing of its dyna class.
	 */
	@Test
	void aStoredTemplateReadsADynaBeanColumnButNotItsClass() {
		DynaBean row = new BasicDynaBean(new BasicDynaClass("row", null, new DynaProperty[] {new DynaProperty("name", String.class)}));
		row.set("name", "Ada");
		store("stored-dyna.ftlh", "${row.name}|${row.get('name')}");
		store("stored-dyna-class.ftlh", "${row.dynaClass.newInstance()}");
		Map<String, Object> model = Map.of("row", row);

		Exception e = assertThrows(Exception.class, () -> FreemarkerReportUtil.createReport("stored-dyna-class.ftlh", model));

		assertAll(() -> assertEquals("Ada|Ada", FreemarkerReportUtil.createReport("stored-dyna.ftlh", model)),
					() -> assertTrue(message(e).contains("row.dynaClass"), () -> message(e)));
	}

	/**
	 * A stored template that calls a method which is not a getter fails with FreeMarker's message, which names the
	 * member, and says how an application allows a method; the method does not run. The same text in a project
	 * template calls it.
	 */
	@Test
	void aStoredTemplateCallingARefusedMethodFailsNamingItAndTheMethodDoesNotRun() {
		store("stored-setter.ftlh", "${row.setText('pwned')}");
		store("stored-summary.ftlh", "${row.summary()}");
		FreemarkerReportUtil.addTemplate("project-summary.ftlh", "${row.summary()}");
		Map<String, Object> model = Map.of("row", ledger);

		Exception setter = assertThrows(Exception.class, () -> FreemarkerReportUtil.createReport("stored-setter.ftlh", model));
		Exception summary = assertThrows(Exception.class, () -> FreemarkerReportUtil.createReport("stored-summary.ftlh", model));

		assertAll(() -> assertTrue(message(setter).contains("row.setText"), () -> message(setter)),
					() -> assertTrue(message(summary).contains("row.summary"), () -> message(summary)),
					() -> assertTrue(message(summary).contains("AllowedMethods.allow() in Customisations.registerAllowedMethods()"),
										() -> message(summary)),
					() -> verify(ledger, never()).setText(anyString()),
					() -> verify(ledger, never()).summary(),
					() -> assertEquals("summary of Ada", FreemarkerReportUtil.createReport("project-summary.ftlh", model)));
	}

	/**
	 * A missing variable in a stored template fails as before, without the advice about methods.
	 */
	@Test
	void aMissingVariableInAStoredTemplateFailsWithoutTheAdvice() {
		store("stored-missing.ftlh", "${nothing}");
		Map<String, Object> model = Map.of("row", ledger);

		Exception e = assertThrows(Exception.class, () -> FreemarkerReportUtil.createReport("stored-missing.ftlh", model));

		assertAll(() -> assertTrue(message(e).contains("nothing"), () -> message(e)),
					() -> assertTrue(! message(e).contains("AllowedMethods"), () -> message(e)));
	}

	/**
	 * getClass() is not a property a stored template may read, as a property or as a method.
	 */
	@Test
	void aStoredTemplateCannotReachTheClass() {
		store("stored-class.ftlh", "${row.class}");
		store("stored-get-class.ftlh", "${row.getClass().forName('java.lang.Runtime')}");
		Map<String, Object> model = Map.of("row", ledger);

		Exception property = assertThrows(Exception.class, () -> FreemarkerReportUtil.createReport("stored-class.ftlh", model));
		Exception method = assertThrows(Exception.class, () -> FreemarkerReportUtil.createReport("stored-get-class.ftlh", model));

		assertAll(() -> assertTrue(message(property).contains("row.class"), () -> message(property)),
					() -> assertTrue(message(method).contains("row.getClass"), () -> message(method)));
	}

	/**
	 * The policy exposes no field and no constructor, on any class.
	 */
	@Test
	void thePolicyExposesNoFieldOrConstructor() {
		ClassMemberAccessPolicy policy = new StoredTemplateMemberAccessPolicy().forClass(Holder.class);

		assertAll(() -> assertFalse(policy.isFieldExposed(Holder.class.getField("value"))),
					() -> assertFalse(policy.isConstructorExposed(Holder.class.getConstructor())));
	}

	/**
	 * Only a bean's property getters and a dyna bean's generic get(String) are exposed: not a static getter, a getter
	 * with a parameter or without a result, a bare get, an isX without a boolean result, nor another get overload.
	 */
	@Test
	void onlyPropertyGettersAndTheGenericGetAreExposed() {
		ClassMemberAccessPolicy odd = new StoredTemplateMemberAccessPolicy().forClass(Odd.class);
		ClassMemberAccessPolicy dyna = new StoredTemplateMemberAccessPolicy().forClass(OddDyna.class);

		assertAll(() -> assertFalse(odd.isMethodExposed(Odd.class.getMethod("getStatic"))),
					() -> assertFalse(odd.isMethodExposed(Odd.class.getMethod("getWith", int.class))),
					() -> assertFalse(odd.isMethodExposed(Odd.class.getMethod("get"))),
					() -> assertFalse(odd.isMethodExposed(Odd.class.getMethod("getNothing"))),
					() -> assertFalse(odd.isMethodExposed(Odd.class.getMethod("isNotBoolean"))),
					() -> assertTrue(odd.isMethodExposed(Odd.class.getMethod("isBoxed"))),
					() -> assertTrue(dyna.isMethodExposed(OddDyna.class.getMethod("get", String.class))),
					() -> assertFalse(dyna.isMethodExposed(OddDyna.class.getMethod("get", Object.class))),
					() -> assertFalse(dyna.isMethodExposed(OddDyna.class.getMethod("get", Integer.class))),
					() -> assertFalse(dyna.isMethodExposed(OddDyna.class.getMethod("get", String.class, int.class))),
					() -> assertFalse(dyna.isMethodExposed(OddDyna.class.getMethod("remove", String.class, String.class))));
	}

	/**
	 * A row refuses a key holding '.', '[' or '(', read with brackets or passed to get, which its generic get would
	 * follow through getters the policy refuses; a key of one name reads as before, and the check reports a literal
	 * compound key in either form.
	 */
	@Test
	void aRowRefusesACompoundKey() {
		DynamicBean row = new DynamicBean("ftl", "Access", new HashMap<>(Map.of(DynamicBean.BEAN_PROPERTY_KEY, ledger)));
		Map<String, Object> model = Map.of("row", row);
		store("stored-row-key.ftlh", "${row.text}|${row['text']}|${row.get('text')}");
		List<String> keys = List.of("text.bytes", "date.time", "lines.empty", "lines[0]", "text.toString()");
		List<String> templates = keys.stream()
										.flatMap(key -> Stream.of("${row['" + key + "']?c}", "${row.get('" + key + "')?c}"))
										.toList();
		for (int i = 0; i < templates.size(); i++) {
			store("stored-row-key-" + i + ".ftlh", templates.get(i));
		}

		assertAll(Stream.concat(Stream.of((Executable) () -> assertEquals("Ada|Ada|Ada", FreemarkerReportUtil.createReport("stored-row-key.ftlh", model)),
											() -> assertEquals(List.of(), FreemarkerReportUtil.refusedMembers("key.ftlh", "${row['text']} ${row.get('text')} ${row.get()}"))),
								templates.stream().map(template -> (Executable) () -> {
									String key = keys.get(templates.indexOf(template) / 2);
									String name = "stored-row-key-" + templates.indexOf(template) + ".ftlh";
									Exception e = assertThrows(Exception.class, () -> FreemarkerReportUtil.createReport(name, model), template);
									assertTrue(Stream.iterate((Throwable) e, Objects::nonNull, Throwable::getCause)
														.anyMatch(t -> String.valueOf(t.getMessage()).contains("may not read the key \"" + key + "\" of a row")),
												e::toString);
									assertEquals(List.of("key.ftlh at line 1, column 3: reads the key \"" + key + "\", which a stored report template may " +
																"not read from a row: a key holding '.', '[' or '(' is refused. Read one property at a time, as in row.a.b"),
													FreemarkerReportUtil.refusedMembers("key.ftlh", template),
													template);
								})));
	}

	/**
	 * A row's get reached through parentheses or a variable assigned it refuses a compound key as well, and the check
	 * reports both.
	 */
	@Test
	void aRowRefusesACompoundKeyThroughAGetReachedOtherwise() {
		DynamicBean row = new DynamicBean("ftl", "Access", new HashMap<>(Map.of(DynamicBean.BEAN_PROPERTY_KEY, ledger)));
		Map<String, Object> model = Map.of("row", row);
		List<String> templates = List.of("${(row.get)('text.bytes')?size}", "<#assign g = row.get>${g('text.bytes')?size}");
		for (int i = 0; i < templates.size(); i++) {
			store("stored-row-get-" + i + ".ftlh", templates.get(i));
		}

		assertAll(templates.stream().map(template -> (Executable) () -> {
			String name = "stored-row-get-" + templates.indexOf(template) + ".ftlh";
			Exception e = assertThrows(Exception.class, () -> FreemarkerReportUtil.createReport(name, model), template);
			assertTrue(Stream.iterate((Throwable) e, Objects::nonNull, Throwable::getCause)
								.anyMatch(t -> String.valueOf(t.getMessage()).contains("may not read the key \"text.bytes\" of a row")),
						e::toString);
			assertEquals(1, FreemarkerReportUtil.refusedMembers(name, template).size(), template);
		}));
	}

	/**
	 * Every way a stored template's text can run is restricted: as the main template; including a project template, or
	 * importing a project macro library and calling a macro with its own arguments; through ?interpret and ?eval;
	 * through .data_model, .vars and .globals; with a #ftl header that tries to mark it as a project template. None of
	 * the methods runs.
	 */
	@Test
	void everyWayAStoredTemplateCanRunIsRestricted() {
		FreemarkerReportUtil.addTemplate("project-calls.ftlh", "${row.summary()}");
		FreemarkerReportUtil.addTemplate("project-macros.ftlh", "<#macro call r>${r.summary()}</#macro>");
		FreemarkerReportUtil.addTemplate("project-functions.ftlh", "<#function call r><#return r.summary()></#function>");
		FreemarkerReportUtil.addTemplate("project-interprets.ftlh", "<#assign t = r\"${row.summary()}\"?interpret><@t />");
		Map<String, String> escapes = new HashMap<>();
		escapes.put("main", "${row.summary()}");
		escapes.put("includes project", "<#include \"project-calls.ftlh\">");
		escapes.put("imports a project macro", "<#import \"project-macros.ftlh\" as m><@m.call r=row />");
		escapes.put("interpret", "<#assign t = r\"${row.summary()}\"?interpret><@t />");
		escapes.put("eval", "${\"row.summary()\"?eval}");
		escapes.put("data_model", "${.data_model.row.summary()}");
		escapes.put("vars", "${.vars.row.summary()}");
		escapes.put("globals", "<#global g = row>${.globals.g.summary()}");
		escapes.put("ftl attributes", "<#ftl attributes={\"" + StoredTemplateConfigurationFactory.PROJECT_ATTRIBUTE + "\": true}>${row.summary()}");
		escapes.put("setting", "<#setting locale=\"en_AU\">${row.summary()}");
		escapes.put("optional template include", "<#assign o = .get_optional_template(\"project-calls.ftlh\")><@o.include />");
		escapes.put("optional template import", "<#assign o = .get_optional_template(\"project-functions.ftlh\")><#assign f = o.import()>${f.call(row)}");
		escapes.put("with_args", "<#import \"project-macros.ftlh\" as m><@m.call?with_args({\"r\": row}) />");
		escapes.put("imports a project function", "<#import \"project-functions.ftlh\" as f>${f.call(row)}");
		escapes.put("includes a project template that interprets", "<#include \"project-interprets.ftlh\">");
		Map<String, Object> model = Map.of("row", ledger);
		escapes.forEach((name, text) -> store(escapeName(name), text));

		assertAll(Stream.concat(escapes.keySet().stream().map(name -> (Executable) () -> {
										Exception e = assertThrows(Exception.class, () -> FreemarkerReportUtil.createReport(escapeName(name), model), name);
										assertTrue(message(e).contains("summary"), () -> name + ": " + message(e));
									}),
								Stream.of((Executable) () -> verify(ledger, never()).summary())));
	}

	/**
	 * A stored template that imports a project function library calls its functions, and the check does not report
	 * them.
	 */
	@Test
	void aStoredTemplateCallsAProjectLibraryFunction() {
		FreemarkerReportUtil.addTemplate("project-fn.ftlh", "<#function next a><#return a + 1></#function>");
		String text = "<#import 'project-fn.ftlh' as f>${f.next(12)}";
		store("stored-fn.ftlh", text);

		assertAll(() -> assertEquals("13", FreemarkerReportUtil.createReport("stored-fn.ftlh", Map.of())),
					() -> assertEquals(List.of(), FreemarkerReportUtil.refusedMembers("stored-fn.ftlh", text)));
	}

	private static String escapeName(String name) {
		return "stored-escape-" + name.replace(' ', '-') + ".ftlh";
	}

	/**
	 * A stored template cannot change its object wrapper, nor turn ?api on, with #setting: FreeMarker does not parse
	 * it. ?new and ?api stay refused.
	 */
	@Test
	void aStoredTemplateCannotChangeItsWrapperOrUseNewOrApi() {
		store("stored-setting-wrapper.ftlh", "<#setting object_wrapper=\"DefaultObjectWrapper(2.3.29)\">${row.summary()}");
		store("stored-setting-api.ftlh", "<#setting api_builtin_enabled=true>${row?api.summary()}");
		store("stored-new.ftlh", "<#assign e = \"freemarker.template.utility.Execute\"?new()>${e(\"echo pwned\")}");
		store("stored-api.ftlh", "${.data_model?api.get('row').summary()}");
		Map<String, Object> model = Map.of("row", ledger);

		Exception wrapper = assertThrows(Exception.class, () -> FreemarkerReportUtil.createReport("stored-setting-wrapper.ftlh", model));
		Exception api = assertThrows(Exception.class, () -> FreemarkerReportUtil.createReport("stored-setting-api.ftlh", model));
		Exception newBuiltIn = assertThrows(Exception.class, () -> FreemarkerReportUtil.createReport("stored-new.ftlh", model));
		Exception apiBuiltIn = assertThrows(Exception.class, () -> FreemarkerReportUtil.createReport("stored-api.ftlh", model));

		assertAll(() -> assertTrue(wrapper.getCause() instanceof ParseException, wrapper::toString),
					() -> assertTrue(api.getCause() instanceof ParseException, api::toString),
					() -> assertTrue(message(newBuiltIn).contains("freemarker.template.utility.Execute"), () -> message(newBuiltIn)),
					() -> assertTrue(message(apiBuiltIn).contains("api_builtin_enabled"), () -> message(apiBuiltIn)),
					() -> verify(ledger, never()).summary());
	}

	/**
	 * A project template can neither include nor import a stored template: the project configuration has no stored
	 * loader, so the name is not found, or, when a project template has the name too, the project template is used.
	 * The stored text never runs.
	 */
	@Test
	void aProjectTemplateNeverReachesAStoredTemplate() {
		store("stored-only.ftlh", "${row.setText('pwned')}STORED");
		store(CLASS_PATH_PROJECT, "${row.setText('pwned')}STORED");
		FreemarkerReportUtil.addTemplate("project-includes-stored.ftlh", "<#include \"stored-only.ftlh\">");
		FreemarkerReportUtil.addTemplate("project-imports-stored.ftlh", "<#import \"stored-only.ftlh\" as s>");
		FreemarkerReportUtil.addTemplate("project-includes-shadowed.ftlh", "<#include \"/" + CLASS_PATH_PROJECT + "\">");
		Map<String, Object> model = Map.of("row", ledger);

		Exception include = assertThrows(Exception.class, () -> FreemarkerReportUtil.createReport("project-includes-stored.ftlh", model));
		Exception imports = assertThrows(Exception.class, () -> FreemarkerReportUtil.createReport("project-imports-stored.ftlh", model));

		assertAll(() -> assertTrue(message(include).contains("stored-only.ftlh"), () -> message(include)),
					() -> assertTrue(message(imports).contains("stored-only.ftlh"), () -> message(imports)),
					() -> assertEquals("PROJECT summary of Ada", FreemarkerReportUtil.createReport("project-includes-shadowed.ftlh", model).trim()),
					() -> verify(ledger, never()).setText(anyString()));
	}

	/**
	 * With no row of its name, a project template on the class path renders as before, calling a method.
	 */
	@Test
	void aProjectTemplateRendersAsBefore() throws Exception {
		Map<String, Object> model = Map.of("row", ledger);

		String output = FreemarkerReportUtil.createReport(CLASS_PATH_PROJECT, model);
		Template template = FreemarkerReportUtil.getTemplate(CLASS_PATH_PROJECT);

		assertAll(() -> assertEquals("PROJECT summary of Ada", output.trim()),
					() -> assertTrue(! StoredTemplateConfigurationFactory.isStored(template)));
	}

	/**
	 * A stored row shadows a project template of its name, as before, and is rendered as stored.
	 */
	@Test
	void aStoredRowShadowsAProjectTemplateAndIsRestricted() {
		store(CLASS_PATH_PROJECT, "${row.summary()}");
		Map<String, Object> model = Map.of("row", ledger);

		Exception shadowed = assertThrows(Exception.class, () -> FreemarkerReportUtil.createReport(CLASS_PATH_PROJECT, model));

		assertAll(() -> assertTrue(message(shadowed).contains("row.summary"), () -> message(shadowed)),
					() -> assertTrue(StoredTemplateConfigurationFactory.isStored(FreemarkerReportUtil.getTemplate(CLASS_PATH_PROJECT))),
					() -> verify(ledger, never()).summary());
	}

	/**
	 * The template a bean report and the admin actions get is the stored one when a row has the name, and the project
	 * one otherwise.
	 */
	@Test
	void lookupsGiveTheStoredTemplateOnlyForARow() throws Exception {
		Bean bean = mock(Bean.class);
		when(bean.getBizModule()).thenReturn("ftl");
		when(bean.getBizDocument()).thenReturn("Access");
		store("ftl/Access/reports/stored.ftlh", "${row.summary()}");
		FreemarkerReportUtil.addTemplate("ftl/Access/reports/project.ftlh", "${row.summary()}");
		Map<String, Object> model = Map.of("row", ledger);

		Template stored = FreemarkerReportUtil.getBeanReport(bean, "stored.ftlh");
		Template project = FreemarkerReportUtil.getBeanReport(bean, "project.ftlh");

		assertAll(() -> assertTrue(StoredTemplateConfigurationFactory.isStored(stored)),
					() -> assertTrue(! StoredTemplateConfigurationFactory.isStored(project)),
					() -> assertThrows(TemplateException.class, () -> stored.process(model, new StringWriter())),
					() -> assertEquals("summary of Ada", FreemarkerReportUtil.createBeanReport(bean, "project.ftlh", model)),
					() -> assertNotNull(FreemarkerReportUtil.getTemplate("ftl/Access/reports/stored.ftlh")));
	}

	/**
	 * A method an application allows, by its declaring class and name, can be called on a bean of that class from a
	 * stored template, even after the class was introspected while the method was refused; it is still refused on
	 * another class.
	 */
	@Test
	void aMethodAnApplicationAllowsCanBeCalledFromThenOn() {
		Agreement agreement = mock(Agreement.class);
		when(agreement.linesInRange(anyInt(), anyInt())).thenAnswer(invocation -> "lines " + invocation.getArgument(0) + " to " + invocation.getArgument(1));
		store("stored-allowed-method.ftlh", "${agreement.linesInRange(1, 3)}");
		store("stored-allowed-name-elsewhere.ftlh", "${row.linesInRange(1, 3)}");
		Map<String, Object> model = Map.of("agreement", agreement, "row", ledger);
		Exception before = assertThrows(Exception.class, () -> FreemarkerReportUtil.createReport("stored-allowed-method.ftlh", model));

		AllowedMethods.allow(Agreement.class, "linesInRange");

		assertAll(() -> assertTrue(message(before).contains("agreement.linesInRange"), () -> message(before)),
					() -> assertEquals("lines 1 to 3", FreemarkerReportUtil.createReport("stored-allowed-method.ftlh", model)),
					() -> assertThrows(Exception.class, () -> FreemarkerReportUtil.createReport("stored-allowed-name-elsewhere.ftlh", model)));
	}

	/**
	 * A directive added in code is shared by project and stored templates.
	 */
	@Test
	void anAddedDirectiveReachesStoredTemplates() throws Exception {
		FreemarkerReportUtil.addDirective("ftlAccessFormat", new FormatDirective());
		store("stored-directive.ftlh", "<#if ftlAccessFormat??>shared</#if>");

		assertEquals("shared", FreemarkerReportUtil.createReport("stored-directive.ftlh", Map.of()));
	}

	/**
	 * Builds a ledger mock with a value of each kind.
	 */
	private static Ledger ledger(String text) throws Exception {
		Ledger result = mock(Ledger.class);
		when(result.getText()).thenReturn(text);
		when(result.getAmount()).thenReturn(new Decimal2("12.5"));
		when(result.getDate()).thenReturn(new DateOnly("2026-12-12"));
		when(result.getStatus()).thenReturn(Status.OPEN);
		when(Boolean.valueOf(result.isActive())).thenReturn(Boolean.TRUE);
		when(result.getBizKey()).thenReturn("key " + text);
		when(result.summary()).thenReturn("summary of " + text);
		return result;
	}

	/**
	 * Stores an enabled template row of a name.
	 */
	private void store(String templateName, String markup) {
		ReportTemplate row = mock(ReportTemplate.class);
		when(row.getBizId()).thenReturn(templateName + "-id");
		when(row.getTemplate()).thenReturn(markup);
		rows.put(templateName, row);
	}

	/**
	 * Gives the message of the cause FreeMarker threw, which names the member.
	 */
	private static String message(Exception e) {
		return Stream.iterate((Throwable) e, Objects::nonNull, Throwable::getCause)
						.filter(TemplateException.class::isInstance)
						.map(Throwable::getMessage)
						.findFirst()
						.orElse(String.valueOf(e));
	}

	/**
	 * Binds a persistence whose report template queries answer from {@link #rows}, by the name in the filter.
	 */
	private void bindPersistence() throws Exception {
		AbstractPersistence persistence = mock(AbstractPersistence.class);
		DocumentQuery query = mock(DocumentQuery.class);
		DocumentFilter filter = mock(DocumentFilter.class);
		User user = mock(User.class);
		Customer customer = mock(Customer.class);
		Module adminModule = mock(Module.class);
		Document reportTemplateDocument = mock(Document.class);
		AtomicReference<String> name = new AtomicReference<>();
		when(persistence.getUser()).thenReturn(user);
		when(user.getName()).thenReturn("Unit Tester");
		when(user.getCustomer()).thenReturn(customer);
		when(customer.getModule("admin")).thenReturn(adminModule);
		when(adminModule.getDocument(customer, "ReportTemplate")).thenReturn(reportTemplateDocument);
		when(persistence.newDocumentQuery("admin", "ReportTemplate")).thenReturn(query);
		when(query.getFilter()).thenReturn(filter);
		when(filter.addEquals(ArgumentMatchers.eq("templateName"), any(Object.class))).thenAnswer(invocation -> {
			name.set(invocation.getArgument(1));
			return filter;
		});
		when(query.addBoundProjection(anyString())).thenReturn(query);
		when(query.scalarResult(OptimisticLock.class)).thenReturn(new OptimisticLock("Unit Tester", new Date(0L)));
		when(query.beanResult()).thenAnswer(invocation -> rows.get(name.get()));
		when(persistence.withDocumentPermissionScopes(ArgumentMatchers.eq(DocumentPermissionScope.customer),
														ArgumentMatchers.<Function<Persistence, Object>>any()))
			.thenAnswer(invocation -> {
				Function<Persistence, Object> function = invocation.getArgument(1);
				return function.apply(persistence);
			});
		threadLocalPersistence().set(persistence);
	}

	@SuppressWarnings("unchecked")
	private static ThreadLocal<AbstractPersistence> threadLocalPersistence() throws Exception {
		Field field = AbstractPersistence.class.getDeclaredField("threadLocalPersistence");
		field.setAccessible(true);
		return (ThreadLocal<AbstractPersistence>) field.get(null);
	}
}
