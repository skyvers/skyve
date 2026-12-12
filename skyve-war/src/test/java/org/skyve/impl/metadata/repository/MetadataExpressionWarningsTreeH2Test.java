package org.skyve.impl.metadata.repository;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.junit.jupiter.api.Assumptions.abort;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.mock;

import java.io.File;
import java.io.IOException;
import java.net.URISyntaxException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.TreeMap;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Stream;

import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;
import org.junit.jupiter.api.io.TempDir;
import org.skyve.domain.types.Decimal2;
import org.skyve.impl.bind.gate.ExpressionGate;
import org.skyve.impl.bind.gate.GateContext;
import org.skyve.impl.bind.gate.GateContext.Mode;
import org.skyve.impl.bind.gate.GateProblem;
import org.skyve.impl.bind.gate.GateResult;
import org.skyve.impl.bind.gate.GateRules;
import org.skyve.impl.bind.gate.GateType;
import org.skyve.impl.generate.DomainGenerator;
import org.skyve.impl.metadata.repository.router.UxUiMetadata;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.repository.ProvidedRepository;
import org.skyve.metadata.view.View;
import org.skyve.metadata.view.View.ViewType;
import org.slf4j.Logger;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import util.AbstractH2Test;

/**
 * Runs the EL gate's metadata warnings over a metadata tree that is the application's own
 * plus the fixture customer {@code elwarn} of {@code src/test/resources/elwarnings}, whose module {@code elwarn} holds
 * an expression breaking a wrong-answer rule at every place the validation checks one (a document's conditions, bizKey,
 * default values and unique constraint message, a view's title, widget condition, label and blurb, and a behaviour
 * action file's expressions, one with a {@code forEach} variable), and whose module {@code elclean} holds the same
 * places written as the gate steers.
 *
 * <p>The tree is read by a {@link LocalDesignRepository}, as {@code generateDomain} reads the application's.
 */
@SuppressWarnings({"java:S5960", "static-method"}) // assertions are test-only; JUnit runs instance test methods
class MetadataExpressionWarningsTreeH2Test extends AbstractH2Test {
	/** The fixture customer. */
	private static final String CUSTOMER_NAME = "elwarn";
	/** The fixture customer whose metadata holds an expression EL cannot run. */
	private static final String FAILING_CUSTOMER_NAME = "elfail";
	/** Where the fixture document's expressions are. */
	private static final String AMOUNTS = "document elwarn.Amounts, ";
	/** Where the fixture view's expressions are. */
	private static final String AMOUNTS_VIEW = AMOUNTS + "view edit";
	/** Where the fixture behaviour action file's expressions are. */
	private static final String RECALCULATE = "Action elwarn.Amounts.Recalculate, ";
	/** Where the clean document's expressions are. */
	private static final String CLEAN = "document elclean.Clean, ";
	/** What a line logged at warn level starts with, in what {@link #validateTheCustomer()} returns. */
	private static final String WARN = "WARN ";
	/** What a line logged at info level starts with, in what {@link #validateTheCustomer()} returns. */
	private static final String INFO = "INFO ";
	/** The rule the recording gate reports every expression under. */
	private static final String RECORDED = "recorded";

	@TempDir
	static Path temp;

	/** The repository over the tree. */
	private static ProvidedRepository tree;

	/**
	 * A gate that records what it is asked to check, and warns about every expression.
	 */
	private static final class RecordingGate implements ExpressionGate {
		/** The contexts it was asked to check with, by text, in order. */
		private final Map<String, List<GateContext>> checks = new LinkedHashMap<>();

		@Override
		public @Nonnull GateResult check(@Nonnull String text, @Nonnull GateContext context) {
			checks.computeIfAbsent(text, k -> new ArrayList<>()).add(context);
			return GateResult.refuse(List.of(new GateProblem(0, text.length(), 1, 1, RECORDED, text, "nothing", null, "Recorded " + text)));
		}

		@Override
		public @Nonnull List<String> members(@Nonnull GateType receiver, @Nonnull GateContext context) {
			return List.of();
		}

		@Override
		public @Nonnull Set<String> functions() {
			return Set.of();
		}
	}

	/**
	 * Assembles the tree.
	 *
	 * @throws Exception if the tree cannot be made
	 */
	@BeforeAll
	static void makeTree() throws Exception {
		internalBefore();
		makeTheTree(Path.of(Objects.requireNonNull(UtilImpl.getAbsoluteBasePath())));
		tree = new LocalDesignRepository(temp.toString() + '/');
	}

	/**
	 * Every expression of the fixture modules reaches the gate once, in its metadata mode, with the customer, the document
	 * that types {@code bean}, the target a condition has, and a {@code forEach}'s variable, and is reported where it is:
	 * a missing fixture (a stale build) or a place the validation no longer checks fails here. A view validated for every
	 * UX/UI is reported once.
	 */
	@Test
	void everyFixtureExpressionIsCheckedOnceWhereItIs() {
		ProvidedRepository original = ProvidedRepositoryFactory.get();
		ProvidedRepositoryFactory.set(tree);
		try {
			assertEveryFixtureExpressionIsCheckedOnceWhereItIs();
		}
		finally {
			ProvidedRepositoryFactory.set(original);
		}
	}

	/**
	 * Asserts what {@link #everyFixtureExpressionIsCheckedOnceWhereItIs()} says, with the tree's repository set.
	 */
	private static void assertEveryFixtureExpressionIsCheckedOnceWhereItIs() {
		RecordingGate gate = new RecordingGate();
		List<String> lines = validateFixtureModules(gate);
		Customer customer = Objects.requireNonNull(tree.getCustomer(CUSTOMER_NAME));
		Module elwarn = customer.getModule("elwarn");
		Document amounts = elwarn.getDocument(customer, "Amounts");
		Document line = elwarn.getDocument(customer, "AmountLine");
		Document clean = customer.getModule("elclean").getDocument(customer, "Clean");
		Map<String, String> expected = fixturePlaces();
		String prefix = "EL gate warning [" + RECORDED + "] in customer " + CUSTOMER_NAME + ", ";
		// the customer's other modules (the application's admin) may have expressions too: only the fixture's are known
		List<String> fixtureLines = lines.stream().filter(warning -> isInTheFixture(warning, prefix)).toList();
		int warned = lines.size() - 1;

		List<Executable> checks = new ArrayList<>();
		for (Map.Entry<String, String> entry : expected.entrySet()) {
			String where = entry.getKey();
			String body = entry.getValue();
			checks.add(() -> assertTrue(fixtureLines.contains(prefix + where + ": Recorded " + body), where + " is not warned about in " + lines));
		}
		Map<String, List<GateContext>> checked = gate.checks;
		for (String body : expected.values()) {
			checks.add(() -> assertTrue(checked.containsKey(body), body + " was not checked: " + checked.keySet()));
		}
		checks.add(() -> assertEquals(expected.size(), fixtureLines.size(), "one warning a fixture expression: " + fixtureLines));
		checks.add(() -> assertEquals("EL gate warnings in customer " + CUSTOMER_NAME + ": " + warned + " (" + RECORDED + ' ' +
										warned + ") in " + warned + " metadata expressions checked",
										lines.get(lines.size() - 1),
										"the last line counts the warnings by rule"));
		for (List<GateContext> contexts : checked.values()) {
			for (GateContext context : contexts) {
				checks.add(() -> assertEquals(Mode.METADATA, context.mode(), "the mode"));
				checks.add(() -> assertEquals(customer, context.customer(), "the customer"));
			}
		}
		checks.add(() -> assertContext(checked, "bean.total > 0", amounts, Map.of(), GateType.BOOLEAN));
		checks.add(() -> assertContext(checked, "bean.total lt 1", amounts, Map.of(), GateType.BOOLEAN));
		checks.add(() -> assertContext(checked, "newDecimal2(bean.count / 2)", amounts, Map.of(), GateType.of(Decimal2.class)));
		checks.add(() -> assertContext(checked, "bean.total * 2", amounts, Map.of(), null));
		checks.add(() -> assertContext(checked, "bean.total - 1", amounts, Map.of(), null));
		checks.add(() -> assertContext(checked, "bean.total ge 10", amounts, Map.of(), GateType.BOOLEAN));
		checks.add(() -> assertContext(checked, "bean.count / 4", amounts, Map.of(), null));
		checks.add(() -> assertContext(checked, "line.amount lt 0", line, Map.of("line", new GateType.Beans(line, false)), GateType.BOOLEAN));
		checks.add(() -> assertContext(checked, "bean.count mod 2 == 0", clean, Map.of(), GateType.BOOLEAN));
		assertAll(checks);
	}

	/**
	 * The server's validation of the fixture customer, with the real gate, succeeds, and logs the gate's warnings at warn
	 * level and then a line counting them by rule at info level: a warning never fails it. Each of the {@code elwarn}
	 * module's expressions gives the warning of the wrong-answer rule it breaks, where it is, every wrong-answer rule
	 * among them, and the {@code elclean} module's give none.
	 */
	@Test
	void theValidationGoesOnAndLogsTheWarningsThenTheCount() {
		List<String> logged = validateTheCustomer();
		String last = logged.get(logged.size() - 1);
		String count = last.substring(INFO.length());
		List<String> warnings = logged.subList(0, logged.size() - 1).stream().map(line -> line.substring(WARN.length())).toList();
		String prefix = "EL gate warning [";
		String customer = "] in customer " + CUSTOMER_NAME + ", ";
		Map<String, String> expected = fixtureWarnings();
		List<String> fixture = warnings.stream().filter(warning -> isInTheFixture(warning, warning.substring(0, warning.indexOf(customer) + customer.length()))).toList();
		Map<String, Integer> byRule = new TreeMap<>();
		for (String warning : warnings) {
			byRule.merge(warning.substring(prefix.length(), warning.indexOf(customer)), Integer.valueOf(1), Integer::sum);
		}
		Matcher checked = Pattern.compile(" in (\\d+) metadata expressions checked$").matcher(count);
		int checkedCount = checked.find() ? Integer.parseInt(checked.group(1)) : -1;
		// at least the fixture modules' expressions; the application's admin module may add its own
		int places = fixturePlaces().size();

		List<Executable> checks = new ArrayList<>();
		for (Map.Entry<String, String> entry : expected.entrySet()) {
			String start = prefix + entry.getValue() + customer + entry.getKey() + ": ";
			checks.add(() -> assertTrue(fixture.stream().anyMatch(warning -> warning.startsWith(start) && warning.contains(": At line ")),
										"no warning starting " + start + " in " + fixture));
		}
		checks.add(() -> assertEquals(expected.size(), fixture.size(), "one warning a wrong expression of the fixture: " + fixture));
		checks.add(() -> assertEquals(GateRules.WRONG_ANSWER, Set.copyOf(expected.values()), "the fixture breaks every wrong-answer rule"));
		checks.add(() -> assertTrue(fixture.stream().noneMatch(warning -> warning.contains(customer + "document elclean.") || warning.contains(customer + "Action elclean.")),
									"the clean module gives no warning: " + fixture));
		checks.add(() -> assertEquals(MetadataExpressionWarnings.summary(CUSTOMER_NAME, byRule, checkedCount),
										count,
										"the count line counts the warnings written by rule"));
		checks.add(() -> assertTrue(checkedCount >= places, count + " checks fewer than the fixture's " + places));
		checks.add(() -> assertTrue(last.startsWith(INFO + "EL gate warnings in customer " + CUSTOMER_NAME + ": "), "the count is the last line, at info: " + logged));
		checks.add(() -> assertTrue(logged.subList(0, logged.size() - 1).stream().allMatch(line -> line.startsWith(WARN + "EL gate warning [")),
									"every other line is a warning, at warn: " + logged));
		assertAll(checks);
	}

	/**
	 * The server's validation of a customer whose condition has a {@code Decimal2(...)} constructor beside a
	 * function call, which EL fails to run, fails with EL's error and, beside it, the gate's explanation and fix.
	 */
	@Test
	void anExpressionELCannotRunFailsTheValidationWithTheGatesFix() {
		ProvidedRepository original = ProvidedRepositoryFactory.get();
		ProvidedRepositoryFactory.set(tree);
		MetaDataException e;
		try {
			e = assertThrows(MetaDataException.class, () -> DomainGenerator.validate(FAILING_CUSTOMER_NAME));
		}
		finally {
			ProvidedRepositoryFactory.set(original);
		}
		String message = e.getMessage();
		String expression = "{el:Decimal2('1').add(newDecimal2(1)).greaterThan(0)}";
		assertAll(() -> assertTrue(message.startsWith("Condition constructed in document elfail.Broken with expression " + expression + " has an error : "), message),
					() -> assertTrue(message.contains(" (EL gate [" + GateRules.CONSTRUCTOR_WITH_FUNCTION + "] on " + expression + ": At line 1, column 1: "), message),
					() -> assertTrue(message.endsWith("Write `newDecimal2FromString('1').add(newDecimal2(1)).greaterThan(0)`.)"), message));
	}

	/**
	 * Returns the {@code elwarn} module's expressions that break a wrong-answer rule, each with the rule its warning has.
	 *
	 * @return the rules by where the expression is and the expression, sorted
	 */
	private static @Nonnull Map<String, String> fixtureWarnings() {
		Map<String, String> expected = new TreeMap<>();
		expected.put(AMOUNTS + "condition positive: {el:bean.total > 0}", GateRules.DECIMAL_OPERATOR);
		expected.put(AMOUNTS + "condition halfCount: {el:bean.count / 2 gt 1}", GateRules.WHOLE_DIVISION);
		expected.put(AMOUNTS + "condition statusOpen: {el:bean.status == 'Open'}", GateRules.ENUM_STRING);
		expected.put(AMOUNTS + "condition aboveHalf: {el:bean.count gt 0.5}", GateRules.DECIMAL_LITERAL);
		expected.put(AMOUNTS + "condition narrowed: {el:bean.total.add(bean.rate).greaterThan(0)}", GateRules.NARROWING_SCALE);
		expected.put(AMOUNTS + "condition lossy: {el:bean.due.toLocalDate().withDayOfMonth(bean.total).getYear() gt 0}", GateRules.LOSSY_ARGUMENT);
		expected.put(AMOUNTS + "bizKey: {el:bean.total - 1}", GateRules.DECIMAL_OPERATOR);
		expected.put(AMOUNTS + "attribute name default value: {el:bean.total * 2}", GateRules.DECIMAL_OPERATOR);
		expected.put(AMOUNTS + "attribute doubled default value: {el:newDecimal2(bean.count / 2)}", GateRules.WHOLE_DIVISION);
		expected.put(AMOUNTS + "unique constraint UniqueName message: {el:-bean.total}", GateRules.DECIMAL_OPERATOR);
		expected.put(AMOUNTS_VIEW + " (a title): {el:bean.count div 3}", GateRules.WHOLE_DIVISION);
		expected.put(AMOUNTS_VIEW + ", Text total: {el:bean.total lt 1}", GateRules.DECIMAL_OPERATOR);
		expected.put(AMOUNTS_VIEW + ", A Label (a value): {el:bean.rate * 100}", GateRules.DECIMAL_OPERATOR);
		expected.put(AMOUNTS_VIEW + ", A Blurb (markup): {el:bean.total / 2}", GateRules.DECIMAL_OPERATOR);
		expected.put(RECALCULATE + "statements[0].if@condition: {el:bean.total ge 10}", GateRules.DECIMAL_OPERATOR);
		expected.put(RECALCULATE + "statements[0].if.then[0].set@expression: {el:bean.count / 4}", GateRules.WHOLE_DIVISION);
		expected.put(RECALCULATE + "statements[1].forEach[0].if@condition: {el:line.amount lt 0}", GateRules.DECIMAL_OPERATOR);
		return expected;
	}

	/**
	 * Runs the server's validation of the fixture customer over the tree, as the startup validation does.
	 *
	 * @return what it logged, a line each, after {@link #WARN} or {@link #INFO} for its level
	 */
	private static @Nonnull List<String> validateTheCustomer() {
		ProvidedRepository original = ProvidedRepositoryFactory.get();
		List<String> logged = new ArrayList<>();
		Logger logger = mock(Logger.class);
		doAnswer(invocation -> {
			logged.add(WARN + invocation.getArgument(0));
			return null;
		}).when(logger).warn(anyString());
		doAnswer(invocation -> {
			logged.add(INFO + invocation.getArgument(0));
			return null;
		}).when(logger).info(anyString());
		ProvidedRepositoryFactory.set(tree);
		try {
			DomainGenerator.validate(CUSTOMER_NAME, logger);
		}
		finally {
			ProvidedRepositoryFactory.set(original);
		}
		return logged;
	}

	/**
	 * Returns the fixture modules' expressions, each with where it is, as a warning names it.
	 *
	 * @return the expressions' bodies by where they are and the expression, sorted
	 */
	private static @Nonnull Map<String, String> fixturePlaces() {
		Map<String, String> expected = new TreeMap<>();
		expected.put(AMOUNTS + "condition positive: {el:bean.total > 0}", "bean.total > 0");
		expected.put(AMOUNTS + "condition halfCount: {el:bean.count / 2 gt 1}", "bean.count / 2 gt 1");
		expected.put(AMOUNTS + "condition statusOpen: {el:bean.status == 'Open'}", "bean.status == 'Open'");
		expected.put(AMOUNTS + "condition aboveHalf: {el:bean.count gt 0.5}", "bean.count gt 0.5");
		expected.put(AMOUNTS + "condition narrowed: {el:bean.total.add(bean.rate).greaterThan(0)}", "bean.total.add(bean.rate).greaterThan(0)");
		expected.put(AMOUNTS + "condition tidy: {el:bean.total.greaterThan(0)}", "bean.total.greaterThan(0)");
		expected.put(AMOUNTS + "condition lossy: {el:bean.due.toLocalDate().withDayOfMonth(bean.total).getYear() gt 0}",
						"bean.due.toLocalDate().withDayOfMonth(bean.total).getYear() gt 0");
		expected.put(AMOUNTS + "bizKey: {el:bean.total - 1}", "bean.total - 1");
		expected.put(AMOUNTS + "attribute name default value: {el:bean.total * 2}", "bean.total * 2");
		expected.put(AMOUNTS + "attribute doubled default value: {el:newDecimal2(bean.count / 2)}", "newDecimal2(bean.count / 2)");
		expected.put(AMOUNTS + "unique constraint UniqueName message: {el:-bean.total}", "-bean.total");
		expected.put(AMOUNTS_VIEW + " (a title): {el:bean.count div 3}", "bean.count div 3");
		expected.put(AMOUNTS_VIEW + ", Text total: {el:bean.total lt 1}", "bean.total lt 1");
		expected.put(AMOUNTS_VIEW + ", A Label (a value): {el:bean.rate * 100}", "bean.rate * 100");
		expected.put(AMOUNTS_VIEW + ", A Blurb (markup): {el:bean.total / 2}", "bean.total / 2");
		expected.put(RECALCULATE + "statements[0].if@condition: {el:bean.total ge 10}", "bean.total ge 10");
		expected.put(RECALCULATE + "statements[0].if.then[0].set@expression: {el:bean.count / 4}", "bean.count / 4");
		expected.put(RECALCULATE + "statements[1].forEach[0].if@condition: {el:line.amount lt 0}", "line.amount lt 0");
		expected.put(RECALCULATE + "statements[1].forEach[0].if.then[0].set@expression: {el:newDecimal2(0)}", "newDecimal2(0)");
		expected.put(CLEAN + "condition positive: {el:bean.total.greaterThan(0)}", "bean.total.greaterThan(0)");
		expected.put(CLEAN + "condition even: {el:bean.count mod 2 == 0}", "bean.count mod 2 == 0");
		expected.put(CLEAN + "condition statusOpen: {el:bean.status == 'open'}", "bean.status == 'open'");
		expected.put(CLEAN + "bizKey: {el:bean.total.add(bean.total)}", "bean.total.add(bean.total)");
		expected.put(CLEAN + "attribute name default value: {el:bean.count + 1}", "bean.count + 1");
		expected.put(CLEAN + "attribute doubled default value: {el:Decimal2.ZERO}", "Decimal2.ZERO");
		expected.put(CLEAN + "unique constraint UniqueName message: {el:bean.name}", "bean.name");
		expected.put(CLEAN + "view edit (a title): {el:bean.count + 1}", "bean.count + 1");
		expected.put(CLEAN + "view edit, Text total: {el:bean.total.lessThan(1)}", "bean.total.lessThan(1)");
		expected.put(CLEAN + "view edit, A Label (a value): {el:bean.total.multiply(Decimal2.TEN)}", "bean.total.multiply(Decimal2.TEN)");
		expected.put(CLEAN + "view edit, A Blurb (markup): {el:bean.count gt 5}", "bean.count gt 5");
		expected.put("Action elclean.Clean.Tidy, statements[0].if@condition: {el:bean.total.greaterThanOrEqual(10)}", "bean.total.greaterThanOrEqual(10)");
		expected.put("Action elclean.Clean.Tidy, statements[0].if.then[0].set@expression: {el:'tidy'}", "'tidy'");
		return expected;
	}

	/**
	 * Whether a warning is about an expression of the fixture modules, {@code elwarn} and {@code elclean}.
	 *
	 * @param warning the warning
	 * @param prefix how every warning starts, up to where the expression is
	 * @return whether it is
	 */
	private static boolean isInTheFixture(@Nonnull String warning, @Nonnull String prefix) {
		for (String module : List.of("elwarn.", "elclean.")) {
			if (warning.startsWith(prefix + "document " + module) || warning.startsWith(prefix + "Action " + module)) {
				return true;
			}
		}
		return false;
	}

	/**
	 * Asserts the one context an expression was checked with.
	 *
	 * @param checked the contexts by text
	 * @param body the expression's text
	 * @param document the document that types {@code bean}
	 * @param names the names beyond {@code bean}
	 * @param target the target
	 */
	private static void assertContext(@Nonnull Map<String, List<GateContext>> checked,
										@Nonnull String body,
										@Nonnull Document document,
										@Nonnull Map<String, GateType> names,
										@Nullable GateType target) {
		List<GateContext> contexts = checked.get(body);
		assertEquals(1, contexts.size(), body + " checked once");
		GateContext context = contexts.get(0);
		assertAll(() -> assertEquals(document, context.document(), body + ": the document"),
					() -> assertEquals(names, context.names(), body + ": the names"),
					() -> assertEquals(target, context.target(), body + ": the target"));
	}

	/**
	 * Validates the fixture modules' documents and edit views, for every UX/UI, and the customer's behaviour action files,
	 * as {@code generateDomain} does, collecting the warnings of a gate. The tree's repository must be set.
	 *
	 * @param gate the gate
	 * @return the warnings, then the count
	 */
	private static @Nonnull List<String> validateFixtureModules(@Nonnull ExpressionGate gate) {
		MetadataExpressionWarnings warnings = new MetadataExpressionWarnings(CUSTOMER_NAME, gate);
		warnings.start();
		try {
			Customer customer = Objects.requireNonNull(tree.getCustomer(CUSTOMER_NAME));
			for (String moduleName : List.of("elwarn", "elclean")) {
				Module module = customer.getModule(moduleName);
				for (String documentName : module.getDocumentRefs().keySet()) {
					Document document = module.getDocument(customer, documentName);
					tree.validateDocumentForGenerateDomain(customer, document);
					for (UxUiMetadata uxui : Objects.requireNonNull(tree.getRouter()).getUxUis()) {
						String uxuiName = Objects.requireNonNull(uxui.getName());
						View view = Objects.requireNonNull(tree.getView(uxuiName, customer, document, ViewType.edit.toString()));
						tree.validateViewForGenerateDomain(customer, document, view, uxuiName);
					}
				}
			}
			tree.validateTasksForGenerateDomain(customer);
		}
		finally {
			warnings.stop();
		}
		return warnings.lines();
	}

	/**
	 * Links the application's metadata into the temporary tree, and copies the fixture customer in beside its customers.
	 *
	 * @param real the application's metadata
	 * @throws IOException if the tree cannot be made
	 * @throws URISyntaxException if the fixture cannot be found
	 */
	private static void makeTheTree(@Nonnull Path real) throws IOException, URISyntaxException {
		try {
			for (File file : Objects.requireNonNull(real.toFile().listFiles())) {
				if (! "customers".equals(file.getName())) {
					Files.createSymbolicLink(temp.resolve(file.getName()), file.toPath());
				}
			}
			Path customers = Files.createDirectory(temp.resolve("customers"));
			for (File customer : Objects.requireNonNull(real.resolve("customers").toFile().listFiles())) {
				Files.createSymbolicLink(customers.resolve(customer.getName()), customer.toPath());
			}
			for (String customerName : List.of(CUSTOMER_NAME, FAILING_CUSTOMER_NAME)) {
				Path fixture = Path.of(Objects.requireNonNull(MetadataExpressionWarningsTreeH2Test.class.getResource("/elwarnings/" + customerName + '/' + customerName + ".xml")).toURI()).getParent();
				Path to = customers.resolve(customerName);
				try (Stream<Path> paths = Files.walk(fixture)) {
					for (Path path : paths.toList()) {
						Files.copy(path, to.resolve(fixture.relativize(path).toString()));
					}
				}
			}
		}
		catch (@SuppressWarnings("unused") UnsupportedOperationException e) {
			abort("no symbolic links on this file system");
		}
	}
}
