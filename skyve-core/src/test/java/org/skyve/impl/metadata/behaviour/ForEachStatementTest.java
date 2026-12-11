package org.skyve.impl.metadata.behaviour;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.lang.reflect.Field;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.TreeMap;
import java.util.function.Consumer;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.skyve.domain.Bean;
import org.skyve.domain.DynamicBean;
import org.skyve.domain.messages.DomainException;
import org.skyve.impl.metadata.repository.behaviour.ActionMetaData;
import org.skyve.impl.metadata.repository.behaviour.statement.StatementMetaData;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.behaviour.fluent.FluentAction;
import org.skyve.metadata.behaviour.fluent.FluentForEachStatement;
import org.skyve.metadata.behaviour.fluent.FluentSetStatement;
import org.skyve.metadata.behaviour.fluent.FluentStatement;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.User;

import jakarta.el.ELException;

/**
 * Tests behaviour {@code forEach}, the {@link StatementHost} that {@code if}, {@code set} and {@code forEach} share,
 * and the behaviour host, {@link BeanHost}.
 */
@SuppressWarnings("static-method")
class ForEachStatementTest {
	@Test
	void forEachSetsEachElementOfACollection() {
		DynamicBean order = order("Order 1", line("a"), line("b"), line("c"));

		forEach("lines", null, null, set("copy", "{bean:text}")).execute(order);

		assertEquals(List.of("a", "b", "c"), copies(order));
	}

	@Test
	void forEachInAnActionSetsEachElement() {
		DynamicBean order = order("Order 1", line("a"), line("b"));
		ActionMetaData action = new FluentAction().name("Copy")
									.addStatement(new FluentForEachStatement().binding("lines")
																				.addStatement(new FluentSetStatement().binding("copy").expression("{bean:text}")))
									.get();

		action.convert("test.Order.Copy").execute(order);

		assertEquals(List.of("a", "b"), copies(order));
	}

	@Test
	void forEachBeyondItsMaxFailsLoudlyBeforeItsBodyRuns() {
		DynamicBean order = order("Order 1", line("a"), line("b"), line("c"));
		ForEachStatement forEach = forEach("lines", null, Integer.valueOf(2), set("copy", "{bean:text}"));

		DomainException e = assertThrows(DomainException.class, () -> forEach.execute(order));

		String message = e.getMessage();
		assertAll(() -> assertTrue(message.contains("forEach over binding lines has 3 items, more than its max of 2"), message),
					() -> assertEquals(java.util.Arrays.asList(null, null, null), copies(order), "the body has not run"));
	}

	@Test
	void forEachAtItsMaxRunsItsBody() {
		DynamicBean order = order("Order 1", line("a"), line("b"));

		forEach("lines", null, Integer.valueOf(2), set("copy", "{bean:text}")).execute(order);

		assertEquals(List.of("a", "b"), copies(order));
	}

	@Test
	void forEachDefaultsItsMaxToAThousand() {
		List<Bean> lines = new ArrayList<>();
		for (int i = 0; i < ForEachStatement.DEFAULT_MAX; i++) {
			lines.add(line("x"));
		}
		DynamicBean order = order("Order 1", lines.toArray(new Bean[0]));
		CountStatement count = new CountStatement();
		ForEachStatement forEach = forEach("lines", null, null, count);

		forEach.execute(order);
		assertEquals(ForEachStatement.DEFAULT_MAX, count.count);

		lines.add(line("one too many"));
		DynamicBean tooMany = order("Order 2", lines.toArray(new Bean[0]));
		assertThrows(DomainException.class, () -> forEach.execute(tooMany));
		assertEquals(ForEachStatement.DEFAULT_MAX, count.count, "the body has not run again");
	}

	@Test
	void forEachIteratesASnapshotSoThatABodyThatRemovesSkipsNone() {
		DynamicBean order = order("Order 1", line("a"), line("b"), line("c"));
		List<Bean> lines = lines(order);
		List<Object> seen = new ArrayList<>();
		StatementMetaData removeFirst = new StatementMetaData() {
			private static final long serialVersionUID = 1L;

			@Override
			public void execute(Bean bean) {
				seen.add(((DynamicBean) bean).getDynamic("text"));
				lines.remove(0);
			}
		};

		forEach("lines", null, null, removeFirst).execute(order);

		assertAll(() -> assertEquals(List.of("a", "b", "c"), seen),
					() -> assertTrue(lines.isEmpty()));
	}

	@Test
	void forEachOverANullCollectionRunsNothing() {
		Map<String, Object> properties = new HashMap<>();
		properties.put("lines", null);
		DynamicBean order = new DynamicBean("test", "Order", properties);
		CountStatement count = new CountStatement();

		forEach("lines", null, null, count).execute(order);

		assertEquals(0, count.count);
	}

	@Test
	void forEachOverSomethingThatIsNotACollectionFailsLoudly() {
		Map<String, Object> properties = new HashMap<>();
		properties.put("lines", "not a collection");
		DynamicBean order = new DynamicBean("test", "Order", properties);
		ForEachStatement forEach = forEach("lines", null, null, new CountStatement());

		MetaDataException e = assertThrows(MetaDataException.class, () -> forEach.execute(order));

		String message = e.getMessage();
		assertTrue(message.contains("is not a collection"), message);
	}

	@Test
	void forEachOverAnElementThatIsNotABeanFailsLoudly() {
		Map<String, Object> properties = new HashMap<>();
		properties.put("lines", new ArrayList<>(java.util.Arrays.asList("text", null)));
		DynamicBean order = new DynamicBean("test", "Order", properties);
		ForEachStatement forEach = forEach("lines", null, null, new CountStatement());

		MetaDataException e = assertThrows(MetaDataException.class, () -> forEach.execute(order));

		String message = e.getMessage();
		assertTrue(message.contains("java.lang.String, not a bean"), message);
	}

	@Test
	void forEachChecksEveryElementIsABeanBeforeItsBodyRuns() {
		Map<String, Object> properties = new HashMap<>();
		properties.put("lines", new ArrayList<>(java.util.Arrays.asList(line("a"), "text")));
		DynamicBean order = new DynamicBean("test", "Order", properties);
		CountStatement count = new CountStatement();
		ForEachStatement forEach = forEach("lines", null, null, count);

		assertThrows(MetaDataException.class, () -> forEach.execute(order));

		assertEquals(0, count.count, "the body has not run for the bean before the string");
	}

	@Test
	void forEachOverANullElementFailsLoudly() {
		Map<String, Object> properties = new HashMap<>();
		properties.put("lines", new ArrayList<>(java.util.Arrays.asList((Object) null)));
		DynamicBean order = new DynamicBean("test", "Order", properties);
		ForEachStatement forEach = forEach("lines", null, null, new CountStatement());

		MetaDataException e = assertThrows(MetaDataException.class, () -> forEach.execute(order));

		String message = e.getMessage();
		assertTrue(message.contains("holds a null, not a bean"), message);
	}

	@Test
	void varNamesTheElementInElExpressionsOfTheBodyAndOfNestedBodies() throws Exception {
		DynamicBean first = order("First", line("a"));
		DynamicBean second = order("Second", line("b"), line("c"));
		Map<String, Object> properties = new HashMap<>();
		properties.put("orders", new ArrayList<>(List.of(first, second)));
		DynamicBean customer = new DynamicBean("test", "Customer", properties);
		ForEachStatement lines = forEach("lines", "line", null,
											set("copy", "{el:order.name}"),
											set("text", "{el:line.text}"));
		ForEachStatement orders = forEach("orders", "order", null, lines);

		withPersistence(() -> orders.execute(customer));

		assertAll(() -> assertEquals(List.of("First"), copies(first)),
					() -> assertEquals(List.of("Second", "Second"), copies(second)));
	}

	@Test
	void varIsNotDefinedAfterTheLoop() throws Exception {
		DynamicBean order = order("Order 1", line("a"));
		BeanHost host = new BeanHost(order);
		ForEachStatement forEach = forEach("lines", "line", null, set("copy", "{el:line.text}"));

		withPersistence(() -> {
			forEach.execute(host);
			assertUndefined(host, "line");
		});

		assertEquals(List.of("a"), copies(order));
	}

	@Test
	void varIsNotDefinedInASiblingStatement() throws Exception {
		DynamicBean order = order("Order 1", line("a"));
		// in one if body, the loop and its sibling run against one host (an action gives each statement its own)
		IfStatement both = new IfStatement();
		both.setCondition("{el:true}");
		both.getThenStatements().add(forEach("lines", "line", null, set("copy", "{el:line.text}")));
		both.getThenStatements().add(set("name", "{el:line.text}"));
		ActionMetaData action = action(both);

		withPersistence(() -> {
			ActionMetaData converted = action.convert("test.Order.Copy");
			assertThrows(ELException.class, () -> converted.execute(order));
		});

		assertAll(() -> assertEquals(List.of("a"), copies(order)),
					() -> assertEquals("Order 1", order.getDynamic("name")));
	}

	@Test
	void aNestedLoopReusingAVarHidesTheOuterItemOnlyInItsOwnBody() throws Exception {
		DynamicBean order = order("Order 1", line("a"), line("b"));
		order.putDynamic("label", null);
		Map<String, Object> properties = new HashMap<>();
		properties.put("orders", new ArrayList<>(List.of(order)));
		DynamicBean customer = new DynamicBean("test", "Customer", properties);
		ForEachStatement lines = forEach("lines", "x", null, set("copy", "{el:x.text}"));
		ForEachStatement orders = forEach("orders", "x", null, lines, set("label", "{el:x.name}"));

		withPersistence(() -> orders.execute(customer));

		assertAll(() -> assertEquals(List.of("a", "b"), copies(order)),
					() -> assertEquals("Order 1", order.getDynamic("label")));
	}

	@Test
	void aNestedLoopWithoutVarKeepsTheOuterVar() throws Exception {
		DynamicBean order = order("Order 1", line("a"), line("b"));
		Map<String, Object> properties = new HashMap<>();
		properties.put("orders", new ArrayList<>(List.of(order)));
		DynamicBean customer = new DynamicBean("test", "Customer", properties);
		ForEachStatement lines = forEach("lines", null, null, set("copy", "{el:order.name}"));
		ForEachStatement orders = forEach("orders", "order", null, lines);

		withPersistence(() -> orders.execute(customer));

		assertEquals(List.of("Order 1", "Order 1"), copies(order));
	}

	@Test
	void withoutVariablesAHostEvaluatesAsTheExpressionEvaluatorDoes() throws Exception {
		DynamicBean order = order("Order 1");
		BeanHost host = new BeanHost(order);

		Object[] values = new Object[2];
		withPersistence(() -> {
			values[0] = host.evaluate("{el:bean.name}");
			values[1] = host.evaluate("{bean:name}");
		});

		assertAll(() -> assertEquals("Order 1", values[0]),
					() -> assertEquals("Order 1", values[1]),
					() -> assertSame(order, host.getBean()));
	}

	@Test
	void anElementsHostEvaluatesOtherExpressionsAsTheExpressionEvaluatorDoes() {
		DynamicBean order = order("Order 1", line("a"));
		BeanHost host = new BeanHost(order);
		List<Object> values = new ArrayList<>();
		for (Object item : host.snapshot("lines")) {
			host.forItem(item, "line", lineHost -> values.add(lineHost.evaluate("{bean:text}")));
		}

		assertEquals(List.of("a"), values);
	}

	@Test
	void aConditionHoldsOnlyWhenItIsTrue() {
		Map<String, Object> properties = new HashMap<>();
		properties.put("yes", Boolean.TRUE);
		properties.put("no", Boolean.FALSE);
		properties.put("text", "true");
		properties.put("nothing", null);
		BeanHost host = new BeanHost(new DynamicBean("test", "Flags", properties));

		assertAll(() -> assertTrue(host.test("{bean:yes}")),
					() -> assertFalse(host.test("{bean:no}")),
					() -> assertFalse(host.test("{bean:text}")),
					() -> assertFalse(host.test("{bean:nothing}")));
	}

	@Test
	void ifSetAndForEachRunAgainstAnyHost() {
		RecordingHost host = new RecordingHost();
		IfStatement ifStatement = new IfStatement();
		ifStatement.setCondition("yes");
		ifStatement.getThenStatements().add(set("then", "1"));
		ifStatement.getElseStatements().add(set("else", "2"));
		IfStatement otherwise = new IfStatement();
		otherwise.setCondition("no");
		otherwise.getThenStatements().add(set("then", "3"));
		otherwise.getElseStatements().add(set("else", "4"));
		ForEachStatement forEach = forEach("rows", "row", Integer.valueOf(7), set("cell", "5"));

		ifStatement.execute(host);
		otherwise.execute(host);
		forEach.execute(host);

		assertEquals(List.of("then=1", "else=4", "snapshot rows", "item r1 row", "cell=5", "end r1", "item r2 row", "cell=5",
								"end r2"), host.calls);
	}

	@Test
	void aStatementThatRunsOnlyAgainstABeanRunsAgainstABeanHostsBeanAndFailsLoudlyElsewhere() {
		DynamicBean order = order("Order 1");
		CountStatement count = new CountStatement();
		RecordingHost host = new RecordingHost();

		count.execute(new BeanHost(order));
		MetaDataException e = assertThrows(MetaDataException.class, () -> count.execute(host));

		String message = e.getMessage();
		assertAll(() -> assertEquals(1, count.count),
					() -> assertSame(order, count.bean),
					() -> assertTrue(message.contains("runs only in a behaviour"), message));
	}

	@Test
	void anInvokeRunsOnlyAgainstABean() {
		InvokeStatement invoke = new InvokeStatement();
		invoke.setMethodName("toString");
		RecordingHost host = new RecordingHost();

		assertThrows(MetaDataException.class, () -> invoke.execute(host));
	}

	@Test
	void forEachAttributesRoundTrip() {
		ForEachStatement forEach = new ForEachStatement();
		forEach.setBinding(" lines ");
		forEach.setVar(" line ");
		forEach.setMax(Integer.valueOf(5));

		assertAll(() -> assertEquals("lines", forEach.getBinding()),
					() -> assertEquals("line", forEach.getVar()),
					() -> assertEquals(Integer.valueOf(5), forEach.getMax()),
					() -> assertTrue(forEach.getStatements().isEmpty()));
	}

	@Test
	void forEachMarshalsAndUnmarshalsThroughTheBehaviourSchema() {
		ActionMetaData action = new FluentAction().name("Copy")
									.addStatement(new FluentForEachStatement().binding("lines").varName("line").max(Integer.valueOf(10))
																				.addStatement(new FluentSetStatement().binding("copy").expression("{el:line.text}"))
																				.addStatement(new FluentForEachStatement().binding("parts")))
									.get();

		String xml = XMLMetaData.marshalAction(action, false);
		ActionMetaData unmarshalled = XMLMetaData.unmarshalActionString(xml);

		ForEachStatement forEach = assertInstanceOf(ForEachStatement.class, unmarshalled.getStatements().get(0));
		List<StatementMetaData> body = forEach.getStatements();
		assertAll(() -> assertTrue(xml.contains("<forEach binding=\"lines\" var=\"line\" max=\"10\">"), xml),
					() -> assertEquals("lines", forEach.getBinding()),
					() -> assertEquals("line", forEach.getVar()),
					() -> assertEquals(Integer.valueOf(10), forEach.getMax()),
					() -> assertInstanceOf(SetStatement.class, body.get(0)),
					() -> assertInstanceOf(ForEachStatement.class, body.get(1)),
					() -> assertEquals(xml, XMLMetaData.marshalAction(unmarshalled, false)));
	}

	@Test
	void forEachIsAllowedInIfBranchesByTheSchema() {
		String xml = "<action xmlns='http://www.skyve.org/xml/behaviour' name='Copy'>"
						+ "<if condition='{bean:yes}'><then><forEach binding='lines'/></then>"
						+ "<else><forEach binding='others' var='other'><set binding='a' expression='b'/></forEach></else></if>"
						+ "</action>";

		ActionMetaData action = XMLMetaData.unmarshalActionString(xml);

		IfStatement ifStatement = assertInstanceOf(IfStatement.class, action.getStatements().get(0));
		assertAll(() -> assertInstanceOf(ForEachStatement.class, ifStatement.getThenStatements().get(0)),
					() -> assertInstanceOf(ForEachStatement.class, ifStatement.getElseStatements().get(0)));
	}

	@Test
	void forEachWithoutABindingIsRefusedByTheSchema() {
		String xml = "<action xmlns='http://www.skyve.org/xml/behaviour' name='Copy'><forEach var='line'/></action>";

		assertThrows(MetaDataException.class, () -> XMLMetaData.unmarshalActionString(xml));
	}

	@Test
	void fluentForEachCopiesAForEach() {
		ForEachStatement source = forEach("lines", "line", Integer.valueOf(3), set("copy", "x"));
		source.getProperties().put("k", "v");

		FluentForEachStatement fluent = FluentStatement.from(source);
		ForEachStatement copy = fluent.get();

		assertAll(() -> assertEquals("lines", copy.getBinding()),
					() -> assertEquals("line", copy.getVar()),
					() -> assertEquals(Integer.valueOf(3), copy.getMax()),
					() -> assertEquals(Map.of("k", "v"), copy.getProperties()),
					() -> assertInstanceOf(SetStatement.class, copy.getStatements().get(0)));
	}

	@Test
	void fluentForEachEditsItsBody() {
		ForEachStatement wrapped = new ForEachStatement();
		FluentForEachStatement fluent = new FluentForEachStatement(wrapped);

		fluent.addStatement(new FluentSetStatement().binding("b").expression("2"))
				.addStatement(0, new FluentSetStatement().binding("a").expression("1"));
		List<String> bindings = new ArrayList<>();
		wrapped.getStatements().forEach(s -> bindings.add(((SetStatement) s).getBinding()));
		fluent.clearStatements();

		assertAll(() -> assertEquals(List.of("a", "b"), bindings),
					() -> assertTrue(wrapped.getStatements().isEmpty()),
					() -> assertSame(wrapped, fluent.get()));
	}

	@Test
	void convertRequiresAForEachBinding() {
		ActionMetaData action = action(new ForEachStatement());

		MetaDataException e = assertThrows(MetaDataException.class, () -> action.convert("test.Order.Copy"));

		String message = e.getMessage();
		assertTrue(message.contains("The forEach [binding] is required"), message);
	}

	@Test
	void convertRefusesAMaxBelowOne() {
		ActionMetaData action = action(forEach("lines", null, Integer.valueOf(0)));

		MetaDataException e = assertThrows(MetaDataException.class, () -> action.convert("test.Order.Copy"));

		String message = e.getMessage();
		assertTrue(message.contains("The forEach [max] of 0 is not at least 1"), message);
	}

	@Test
	void convertRefusesAVarThatHidesAnElVariableOrIsNotAnIdentifier() {
		List<String> refused = List.of("bean", "user", "stash", "1line", "a-b");
		List<String> messages = new ArrayList<>();
		for (String varName : refused) {
			ActionMetaData action = action(forEach("lines", varName, null));
			messages.add(assertThrows(MetaDataException.class, () -> action.convert("test.Order.Copy")).getMessage());
		}

		assertAll(messages.stream().map(m -> (Executable) () -> assertTrue(m.contains("The forEach [var] ") && m.contains("is not a Java identifier other than bean, user and stash"), m)));
	}

	@Test
	void convertAcceptsAValidForEachAndChecksItsBody() {
		ActionMetaData valid = action(forEach("lines", "line_1", Integer.valueOf(1), set("a", "b")));
		SetStatement unbound = new SetStatement();
		unbound.setExpression("x");
		IfStatement ifStatement = new IfStatement();
		ifStatement.setCondition("{bean:yes}");
		ifStatement.getThenStatements().add(forEach("lines", null, null, unbound));
		ActionMetaData invalid = action(ifStatement);

		MetaDataException e = assertThrows(MetaDataException.class, () -> invalid.convert("test.Order.Copy"));

		String message = e.getMessage();
		assertAll(() -> assertSame(valid, valid.convert("test.Order.Copy")),
					() -> assertTrue(message.contains("The set [binding] is required"), message));
	}

	/**
	 * Every behaviour statement can appear wherever statements can: in an action, in both branches of an {@code if}
	 * and in a {@code forEach}'s body. A statement class missing from one of the lists would unmarshal nowhere there.
	 */
	@Test
	void everyBehaviourStatementIsInEveryStatementList() throws Exception {
		List<Class<?>> statementClasses = List.of(IfStatement.class, SetStatement.class, InvokeStatement.class,
													InvokeStaticStatement.class, ForEachStatement.class);
		assertEquals(statementClasses.size(), concreteStatementClassesInThisPackage(), "a new statement class is listed here");

		List<Field> lists = List.of(ActionMetaData.class.getDeclaredField("statements"),
									IfStatement.class.getDeclaredField("thenStatements"),
									IfStatement.class.getDeclaredField("elseStatements"),
									ForEachStatement.class.getDeclaredField("statements"));
		assertAll(lists.stream().map(list -> (Executable) () -> {
			jakarta.xml.bind.annotation.XmlElementRefs refs = list.getAnnotation(jakarta.xml.bind.annotation.XmlElementRefs.class);
			List<Class<?>> types = new ArrayList<>();
			for (jakarta.xml.bind.annotation.XmlElementRef ref : refs.value()) {
				types.add(ref.type());
			}
			assertEquals(statementClasses, types, list.getDeclaringClass().getSimpleName() + '.' + list.getName());
		}));
	}

	/** Counts the concrete statement classes compiled into this package, so that the list above is checked. */
	private static int concreteStatementClassesInThisPackage() throws Exception {
		java.net.URL ifClass = IfStatement.class.getResource("IfStatement.class");
		assertTrue((ifClass != null) && "file".equals(ifClass.getProtocol()), "the package is a folder: " + ifClass);
		java.io.File[] files = new java.io.File(ifClass.toURI()).getParentFile().listFiles((d, n) -> n.endsWith(".class") && (n.indexOf('$') < 0));
		int result = 0;
		for (java.io.File file : (files == null) ? new java.io.File[0] : files) {
			String name = file.getName();
			Class<?> type = Class.forName(IfStatement.class.getPackageName() + '.' + name.substring(0, name.length() - 6));
			if (StatementMetaData.class.isAssignableFrom(type) && (! java.lang.reflect.Modifier.isAbstract(type.getModifiers()))) {
				result++;
			}
		}
		return result;
	}

	/** Counts its runs, against the bean it was given. */
	private static final class CountStatement extends StatementMetaData {
		private static final long serialVersionUID = 1L;
		private int count = 0;
		private Bean bean;

		@Override
		public void execute(Bean executeBean) {
			count++;
			bean = executeBean;
		}
	}

	/** A host that records what it is asked: a stand-in for a task's host, which calls the engine. */
	private static final class RecordingHost implements StatementHost {
		private final List<String> calls = new ArrayList<>();

		@Override
		public Object evaluate(String expression) {
			if ("yes".equals(expression)) {
				return Boolean.TRUE;
			}
			if ("no".equals(expression)) {
				return Boolean.FALSE;
			}
			return expression;
		}

		@Override
		public void set(String binding, Object value) {
			calls.add(binding + '=' + value);
		}

		@Override
		public List<Object> snapshot(String binding) {
			calls.add("snapshot " + binding);
			return List.of("r1", "r2");
		}

		@Override
		public void forItem(Object item, String varName, Consumer<StatementHost> body) {
			calls.add("item " + item + ' ' + varName);
			body.accept(this);
			calls.add("end " + item);
		}
	}

	/**
	 * Asserts that a host's {@code {el:...}} expressions cannot see a name.
	 *
	 * @param host	the host
	 * @param name	the name
	 */
	private static void assertUndefined(StatementHost host, String name) {
		assertThrows(ELException.class, () -> host.evaluate("{el:" + name + ".text}"), name + " is defined");
	}

	private static ForEachStatement forEach(String binding, String varName, Integer max, StatementMetaData... body) {
		ForEachStatement result = new ForEachStatement();
		if (binding != null) {
			result.setBinding(binding);
		}
		result.setVar(varName);
		result.setMax(max);
		result.getStatements().addAll(List.of(body));
		return result;
	}

	private static SetStatement set(String binding, String expression) {
		SetStatement result = new SetStatement();
		result.setBinding(binding);
		result.setExpression(expression);
		return result;
	}

	private static ActionMetaData action(StatementMetaData statement) {
		ActionMetaData result = new ActionMetaData();
		result.setName("Copy");
		result.getStatements().add(statement);
		return result;
	}

	private static DynamicBean order(String name, Bean... lines) {
		Map<String, Object> properties = new HashMap<>();
		properties.put("name", name);
		properties.put("lines", new ArrayList<>(List.of(lines)));
		return new DynamicBean("test", "Order", properties);
	}

	private static DynamicBean line(String text) {
		Map<String, Object> properties = new HashMap<>();
		properties.put("text", text);
		properties.put("copy", null);
		return new DynamicBean("test", "Line", properties);
	}

	private static List<Object> copies(DynamicBean order) {
		List<Object> result = new ArrayList<>();
		for (Bean line : lines(order)) {
			result.add(((DynamicBean) line).getDynamic("copy"));
		}
		return result;
	}

	@SuppressWarnings("unchecked")
	private static List<Bean> lines(DynamicBean order) {
		return (List<Bean>) Objects.requireNonNull(order.getDynamic("lines"));
	}

	@FunctionalInterface
	private interface Doing {
		void run() throws Exception;
	}

	/** Runs work with a persistence on the thread, as EL evaluation needs for {@code user} and {@code stash}. */
	@SuppressWarnings("unchecked")
	private static void withPersistence(Doing work) throws Exception {
		AbstractPersistence persistence = mock(AbstractPersistence.class);
		when(persistence.getStash()).thenReturn(new TreeMap<>());
		// EL looks an unknown name up as an enumeration of a document related to the bean's, through the user's
		// customer; plain mocks relate to nothing (a deep-stub document would have a base document without end)
		User user = mock(User.class);
		Customer customer = mock(Customer.class);
		Module module = mock(Module.class);
		Document document = mock(Document.class);
		when(user.getCustomer()).thenReturn(customer);
		when(customer.getModule(anyString())).thenReturn(module);
		when(module.getDocument(any(Customer.class), anyString())).thenReturn(document);
		when(persistence.getUser()).thenReturn(user);
		Field field = AbstractPersistence.class.getDeclaredField("threadLocalPersistence");
		field.setAccessible(true);
		ThreadLocal<Object> threadLocal = (ThreadLocal<Object>) field.get(null);
		Object previous = threadLocal.get();
		threadLocal.set(persistence);
		try {
			work.run();
		}
		finally {
			if (previous == null) {
				threadLocal.remove();
			}
			else {
				threadLocal.set(previous);
			}
		}
	}
}
