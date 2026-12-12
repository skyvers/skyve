package org.skyve.impl.report.freemarker;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.util.List;
import java.util.Map;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.skyve.metadata.controller.AllowedMethods;

import freemarker.cache.TemplateConfigurationFactory;
import freemarker.cache.TemplateConfigurationFactoryException;
import freemarker.core.TemplateConfiguration;
import freemarker.template.Configuration;

/**
 * {@link FreemarkerReportUtil#refusedMembers(String, String)} finds, without rendering, the method calls, built-ins and
 * parse errors that stored report templates are refused, and nothing in clean templates.
 */
@SuppressWarnings("static-method")
class StoredTemplateCheckTest {
	private static final String KEY_ADVICE = ", which a stored report template may not read from a row: a key holding '.', '[' or '(' is " +
												"refused. Read one property at a time, as in row.a.b";
	private static final String ADVICE = ", which a stored report template may not call. It may read bean properties, " +
											"and call a method an application allows with AllowedMethods.allow() in " +
											"Customisations.registerAllowedMethods()";

	/**
	 * A method a test allows, by name.
	 */
	public interface Allowed {
		/**
		 * @return	a value
		 */
		String allowedByStoredTemplateCheckTest();
	}

	@BeforeEach
	void setUp() {
		FreemarkerReportUtil.init();
	}

	/**
	 * Clean templates give nothing: the template Skyve generates for a new stored report, the reads and built-ins Apps'
	 * stored and project templates use, getters called as methods, a dyna bean's get, macros, and interpolations in
	 * strings.
	 */
	@Test
	void cleanTemplatesHaveNoRefusedMembers() {
		Map<String, String> clean = Map.of(
			"generated.ftlh", """
				<!-- report header and styles -->
				<#include "templates/headerPortrait.ftlh">

				<!-- report body -->
				\t<#list records>
				\t\t<table class="table">
				\t\t\t<thead><tr><th>Name</th></tr></thead>
				\t\t\t<tbody>
				\t\t\t<#items as bean>
				\t\t\t\t<tr><td><@format bean=bean binding="name" /></td></tr>
				\t\t\t</#items>
				\t\t\t</tbody>
				\t\t</table>
				\t<#else>
				\t\tNo records.
				\t</#list>
				</body>
				</html>""",
			"apps.ftlh", "<#list bean.agreements as agreement>${agreement.supportAgreement} ${agreement.parent.name}" +
							"<#list agreement.timesheetLines as tl>${tl.effortDate?date} ${tl.task.taskCode!} ${tl.description}</#list>" +
							"<#if ticket.statusDate?is_date>${ticket.statusDate?string('dd/MM/yyyy')}</#if>${(parm.formattedInputValue)!}" +
							"${startDate!?date?string('dd/MM/yyyy')} ${rows?size} ${rows?first.name} ${.now}</#list>",
			"getters.ftlh", "${bean.getName()} ${bean.isActive()?c} ${row.get('name')} ${row.getAmount()?string('0.00')}",
			"macros.ftlh", "<#macro line r>${r.name} ${\"${r.code}\"}</#macro><@line r=bean /><#function f x><#return x.name></#function>${f(bean)}",
			"allowed.ftlh", "${bean.allowedByStoredTemplateCheckTest()}",
			"imports.ftlh", "<#import 'project-fn.ftlh' as f>${f.money(12.5)}<#macro m>${f.money(1)}</#macro>");
		AllowedMethods.allow(Allowed.class, "allowedByStoredTemplateCheckTest");

		assertAll(clean.entrySet().stream().map(e -> (Executable) () ->
						assertEquals(List.of(), FreemarkerReportUtil.refusedMembers(e.getKey(), e.getValue()), e.getKey())));
	}

	/**
	 * Every method call that cannot be allowed is found, with its line and column, wherever it is: an interpolation, a
	 * directive argument, a string interpolation, a macro, an assignment; a call through a key, and ?new and ?api.
	 * The Apps methods are found until Apps allows them.
	 */
	@Test
	void refusedMembersAreFoundWithTheirPositions() {
		String text = """
						<#list rows as r>${r.foo(1)} ${r.getName()} ${r['bar']()}
						${"${r.baz()}"} <@format bean=r expression=r.qux() /><#assign s = r.save()>
						<#macro m a>${a.quux()}</#macro>${x?new()} ${y?api.z}</#list>
						${agreement.timesheetLineInRange(startDate, endDate)}""";

		List<String> found = FreemarkerReportUtil.refusedMembers("check.ftlh", text);

		assertEquals(List.of("check.ftlh at line 1, column 20: calls the method foo()" + ADVICE,
								"check.ftlh at line 1, column 47: calls a method named by an expression, r['bar'], which cannot be checked. Name the method after a dot",
								"check.ftlh at line 2, column 6: calls the method baz()" + ADVICE,
								"check.ftlh at line 2, column 44: calls the method qux()" + ADVICE,
								"check.ftlh at line 2, column 67: calls the method save()" + ADVICE,
								"check.ftlh at line 3, column 15: calls the method quux()" + ADVICE,
								"check.ftlh at line 3, column 35: uses ?new, which cannot create objects in a report template",
								"check.ftlh at line 3, column 46: uses ?api, which is off in stored report templates",
								"check.ftlh at line 4, column 3: calls the method timesheetLineInRange()" + ADVICE),
						found);
	}

	/**
	 * A template that does not parse is a problem, with FreeMarker's position and message; so is a #setting that
	 * would change the wrapper.
	 */
	@Test
	void aTemplateThatDoesNotParseIsAProblem() {
		List<String> unclosed = FreemarkerReportUtil.refusedMembers("broken.ftlh", "<#list rows as>");
		List<String> setting = FreemarkerReportUtil.refusedMembers("setting.ftlh", "<#setting object_wrapper=\"DefaultObjectWrapper(2.3.29)\">");

		assertAll(() -> assertEquals(1, unclosed.size(), unclosed::toString),
					() -> assertEquals(1, setting.size(), setting::toString),
					() -> assertTrue(unclosed.get(0).startsWith("broken.ftlh at line 1, column 15: the template does not parse: "), unclosed::toString),
					() -> assertTrue(setting.get(0).startsWith("setting.ftlh at line 1, column 11: the template does not parse: "), setting::toString));
	}

	/**
	 * When FreeMarker's tree cannot be read, or a template configuration cannot be made, the check fails loudly
	 * rather than passing the template.
	 */
	@Test
	void aTreeThatCannotBeReadFailsTheCheck() throws Exception {
		Method parseInt = Integer.class.getMethod("parseInt", String.class);
		Configuration broken = new Configuration(Configuration.VERSION_2_3_29);
		broken.setTemplateConfigurations(new TemplateConfigurationFactory() {
			@Override
			public TemplateConfiguration get(String sourceName, Object templateSource) throws TemplateConfigurationFactoryException {
				throw new TemplateConfigurationFactoryException("broken");
			}

			@Override
			protected void setConfigurationOfChildren(Configuration cfg) {
				// no children
			}
		});

		IllegalStateException missing = assertThrows(IllegalStateException.class, () -> StoredTemplateCheck.treeMethod("missingForStoredTemplateCheckTest"));
		IllegalStateException throwing = assertThrows(IllegalStateException.class, () -> StoredTemplateCheck.invoke(parseInt, "", "not a number"));
		IllegalStateException factory = assertThrows(IllegalStateException.class, () -> StoredTemplateCheck.check("t.ftlh", "text", broken));

		assertAll(() -> assertEquals("This FreeMarker version cannot be checked for stored report templates", missing.getMessage()),
					() -> assertEquals("Cannot read the FreeMarker template tree", throwing.getMessage()),
					() -> assertTrue(factory.getCause() instanceof TemplateConfigurationFactoryException, factory::toString));
	}

	/**
	 * When this FreeMarker version lacks a method the check reads the tree with, the failure is kept rather than failing
	 * the class's initialisation, and every check throws an IllegalStateException naming the cause.
	 */
	@Test
	void anUnsupportedFreeMarkerFailsEveryCheckWithAnIllegalStateException() {
		StoredTemplateCheck.TreeAccess tree = StoredTemplateCheck.TreeAccess.load("getParameterCount", "missingForStoredTemplateCheckTest", "getNodeTypeSymbol");
		Configuration configuration = new Configuration(Configuration.VERSION_2_3_29);

		IllegalStateException first = assertThrows(IllegalStateException.class, () -> StoredTemplateCheck.check("t.ftlh", "text", configuration, tree));
		IllegalStateException second = assertThrows(IllegalStateException.class, () -> StoredTemplateCheck.check("t.ftlh", "text", configuration, tree));

		assertAll(() -> assertEquals("This FreeMarker version cannot be checked for stored report templates", first.getMessage()),
					() -> assertTrue(first.getCause() instanceof IllegalStateException, first::toString),
					() -> assertEquals(first.getMessage(), second.getMessage()));
	}

	/**
	 * A call on a namespace the template binds with #import is a library function call, not reported; a call of the same
	 * name on anything else is.
	 */
	@Test
	void aCallOnAnImportedNamespaceIsNotReported() {
		String text = "<#import 'project-fn.ftlh' as f>${f.money(12.5)} ${g.money(1)} ${f.x.money(2)}";

		List<String> found = FreemarkerReportUtil.refusedMembers("imports.ftlh", text);

		assertEquals(List.of("imports.ftlh at line 1, column 52: calls the method money()" + ADVICE,
								"imports.ftlh at line 1, column 66: calls the method money()" + ADVICE),
						found);
	}

	/**
	 * A get reached through parentheses or a variable assigned it is checked like one after a dot, and a method in
	 * parentheses like one called directly.
	 */
	@Test
	void aGetOrMethodInParenthesesOrAVariableIsReported() {
		String text = "<#assign g = row.get>${g('a.b')} ${(row.get)('c.d')} ${(row.summary)()}";

		assertEquals(List.of("edge.ftlh at line 1, column 24: reads the key \"a.b\"" + KEY_ADVICE,
								"edge.ftlh at line 1, column 36: reads the key \"c.d\"" + KEY_ADVICE,
								"edge.ftlh at line 1, column 56: calls the method summary()" + ADVICE),
						FreemarkerReportUtil.refusedMembers("edge.ftlh", text));
	}

	/**
	 * A get on an imported namespace calls a library function; a key with an interpolation or made by an expression is
	 * read when the report runs; a variable assigned something other than a get, a get on an imported namespace, or a
	 * get and then something else is not one; text made for ?interpret when the report runs is not checked. None of
	 * these is reported.
	 */
	@Test
	void formsTheCheckCannotOrNeedNotReportAreNotReported() {
		Map<String, String> clean = Map.of(
			"import.ftlh", "<#import 'lib.ftlh' as f>${f.get('a.b')} ${(f.get)('a.b')}",
			"interpolated.ftlh", "${row.get(\"${a.b}\")} ${row[\"${a.b}\"]} ${row.get(\"x${a}.b\")}",
			"expression.ftlh", "${row.get(key)} ${row[key + '.b']} ${row.get()}",
			"variable.ftlh", "<#assign g = row.text><#assign h = (row.get)!>${g('a.b')}",
			"reassigned.ftlh", "<#assign g = row.get><#assign g = row.text>${g('a.b')}",
			"importGet.ftlh", "<#import 'lib.ftlh' as f><#assign g = f.get>${g('a.b')} <#assign h = (f.get)>${h('a.b')}",
			"made.ftlh", "<#assign t = (\"$\" + \"{row.summary()}\")?interpret><@t /><#assign u = [r\"${row.summary()}\", 'n']?interpret><@u />");

		assertAll(clean.entrySet().stream().map(e -> (Executable) () ->
						assertEquals(List.of(), FreemarkerReportUtil.refusedMembers(e.getKey(), e.getValue()), e.getKey())));
	}

	/**
	 * The text ?interpret runs, when it is a string literal without interpolations, is checked as the template is: its
	 * methods, keys, parse errors and format expressions, each named with where ?interpret runs.
	 */
	@Test
	void textInterpretRunsIsCheckedWhenItIsALiteral() {
		String text = "<#assign t = r\"${row.summary()} ${row['a.b']}\"?interpret><@t />";
		String broken = "<#assign t = r\"<#if>\"?interpret><@t />";
		String formats = "<@format expression='{el:a}' /><#assign t = \"<@format expression='{el:bean.total * 0.1}'/>\"?interpret><@t />" +
							"<#assign u = (\"<@format expression='{el:\" + x + \"}'/>\")?interpret><@u />";
		String where = "interpret.ftlh (the text ?interpret runs at line 1, column 14) at line 1, column ";

		List<String> brokenProblems = FreemarkerReportUtil.refusedMembers("interpret.ftlh", broken);
		assertAll(() -> assertEquals(List.of(where + "3: calls the method summary()" + ADVICE,
												where + "20: reads the key \"a.b\"" + KEY_ADVICE),
										FreemarkerReportUtil.refusedMembers("interpret.ftlh", text)),
					() -> assertEquals(1, brokenProblems.size(), brokenProblems::toString),
					() -> assertTrue(brokenProblems.get(0).startsWith(where), brokenProblems::toString),
					() -> assertTrue(brokenProblems.get(0).contains("the template does not parse"), brokenProblems::toString),
					() -> assertEquals(List.of("{el:a}", "{el:bean.total * 0.1}"), FreemarkerReportUtil.formatExpressions("interpret.ftlh", formats)));
	}

	/**
	 * A variable names a get from its assignment of one on, and again after it is assigned one, in the text's order.
	 */
	@Test
	void aVariableNamesAGetFromWhereItIsAssignedOne() {
		String text = "${g('a.b')}<#assign g = row.text><#assign g = row.get>${g('c.d')}";

		assertEquals(List.of("order.ftlh at line 1, column 57: reads the key \"c.d\"" + KEY_ADVICE),
						FreemarkerReportUtil.refusedMembers("order.ftlh", text));
	}

	/**
	 * The text ?interpret runs is parsed with the output format in effect where ?interpret is, from the name's
	 * extension, #ftl or #outputformat, so ?no_esc parses in it there; with no markup output format, it does not parse,
	 * as when the report runs.
	 */
	@Test
	void textInterpretRunsKeepsTheOutputFormat() {
		String interpreted = "<#assign t = r\"${row.text?no_esc}\"?interpret><@t/>";
		List<String> plain = FreemarkerReportUtil.refusedMembers("plain.ftl", interpreted);

		assertAll(() -> assertEquals(List.of(), FreemarkerReportUtil.refusedMembers("x.ftlh", interpreted)),
					() -> assertEquals(List.of(), FreemarkerReportUtil.refusedMembers("x.ftl", "<#ftl output_format='HTML'>" + interpreted)),
					() -> assertEquals(List.of(), FreemarkerReportUtil.refusedMembers("x.ftl", "<#outputformat 'HTML'>" + interpreted + "</#outputformat>")),
					() -> assertEquals(1, plain.size(), plain::toString),
					() -> assertTrue(plain.get(0).startsWith("plain.ftl (the text ?interpret runs at line 1, column 14) at line 1, column "), plain::toString),
					() -> assertTrue(plain.get(0).contains("the template does not parse"), plain::toString));
	}

	/**
	 * The text ?interpret runs knows the namespaces the template imports and the variables it has assigned a get.
	 */
	@Test
	void textInterpretRunsKnowsTheTemplatesNames() {
		String imported = "<#import 'lib.ftlh' as f><#assign t = r\"${f.money(1)} ${f.get('a.b')}\"?interpret><@t/>";
		String variable = "<#assign g = row.get><#assign t = r\"${g('a.b')}\"?interpret><@t/>";

		assertAll(() -> assertEquals(List.of(), FreemarkerReportUtil.refusedMembers("imported.ftlh", imported)),
					() -> assertEquals(List.of("variable.ftlh (the text ?interpret runs at line 1, column 35) at line 1, column 3: reads the key \"a.b\"" + KEY_ADVICE),
										FreemarkerReportUtil.refusedMembers("variable.ftlh", variable)));
	}

	/**
	 * A FreeMarker that keeps the output format a built-in is bound to elsewhere, or where it cannot be read, fails the
	 * check loudly.
	 */
	@Test
	void aMissingOrUnreadableBuiltInFieldFailsLoudly() throws Exception {
		Field inaccessible = String.class.getDeclaredField("value");

		assertAll(() -> assertThrows(IllegalStateException.class, () -> StoredTemplateCheck.read(inaccessible, "text")),
					() -> assertThrows(IllegalStateException.class, () -> StoredTemplateCheck.builtInField("freemarker.core.OutputFormatBoundBuiltIn", "missingForStoredTemplateCheckTest")),
					() -> assertThrows(IllegalStateException.class, () -> StoredTemplateCheck.builtInField("freemarker.core.MissingForStoredTemplateCheckTest", "outputFormat")));
	}

	/**
	 * Checking, or reading format expressions, before FreeMarker is initialised fails loudly.
	 */
	@Test
	void checkingBeforeInitialisationFails() throws Exception {
		Field field = FreemarkerReportUtil.class.getDeclaredField("storedCfg");
		field.setAccessible(true);
		Configuration storedCfg = (Configuration) field.get(null);
		field.set(null, null);
		try {
			assertAll(() -> assertThrows(IllegalStateException.class, () -> FreemarkerReportUtil.refusedMembers("t.ftlh", "text")),
						() -> assertThrows(IllegalStateException.class, () -> FreemarkerReportUtil.formatExpressions("t.ftlh", "text")));
		}
		finally {
			field.set(null, storedCfg);
		}
	}
}
