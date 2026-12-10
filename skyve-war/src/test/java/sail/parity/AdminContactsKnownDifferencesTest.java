package sail.parity;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.List;
import java.util.regex.Pattern;
import java.util.stream.Stream;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;

/**
 * Tests what the admin contacts ITs' generated-contact entry ({@link AdminContactsParitySailIT#GENERATED_CONTACT})
 * accepts: the generated contact's random values, as two deployed runs reported them, and nothing a real defect makes,
 * such as a generated field the engine left empty or a scripted contact's value (re-check 1, R1).
 */
@SuppressWarnings("static-method") // tests are instance methods
class AdminContactsKnownDifferencesTest {
	/** Lines of the PrimeFaces run of 2026-12-10 (fix1/deployed-3), one of each kind of value and row. */
	private static final List<String> GENERATED = List.of(
			"browser #11 engine #11 I admin.Contact column auditBizKey: browser \"Skye Culcasi (person) (m) 0420 575 355\" engine \"Cassie Soros (organisation) (m) 0485 718 212\"",
			"browser #11 engine #11 I admin.Contact value bizKey: browser \"Skye Culcasi (person) (m) 0420 575 355\" engine \"Cassie Soros (organisation) (m) 0485 718 212\"",
			"browser #11 engine #11 I admin.Contact value contactType: browser \"Person\" engine \"Organisation\"",
			"browser #11 engine #11 I admin.Contact value email1: browser \"leigha.capelli@capelli.com.au\" engine \"major@gmail.com\"",
			"browser #12 engine #12 U admin.Contact value mobile: browser \"0417 833 905\" engine \"0431 669 863\"",
			"browser #13 engine #13 D admin.Contact value name: browser \"Jospeh Couzens\" engine \"Annice Kunich\"");

	/**
	 * The generated contact's random values in its own three rows are accepted.
	 */
	@Test
	void theGeneratedContactsRandomValuesAreAccepted() {
		Pattern pattern = AdminContactsParitySailIT.GENERATED_CONTACT.pattern();
		assertAll(GENERATED.stream().map(line -> () -> assertTrue(pattern.matcher(line).find(), line)));
	}

	/**
	 * A generated field the engine left empty is a {@code testDataEnter} defect, never accepted; nor is one the browser
	 * left empty.
	 */
	@Test
	void aGeneratedFieldOneLegLeftEmptyIsNotAccepted() {
		Pattern pattern = AdminContactsParitySailIT.GENERATED_CONTACT.pattern();
		Stream<Executable> checks = Stream.of(
				"browser #11 engine #11 I admin.Contact value mobile: browser \"0420 575 355\" engine null",
				"browser #11 engine #11 I admin.Contact value email1: browser \"leigha.capelli@capelli.com.au\" engine null",
				"browser #12 engine #12 U admin.Contact value name: browser null engine \"Annice Kunich\"")
			.map(line -> () -> assertFalse(pattern.matcher(line).find(), line));
		assertAll(checks);
	}

	/**
	 * A scripted contact's value is never accepted, whatever it is: its rows are not the generated contact's, and rows
	 * that did not align with each other are not either.
	 */
	@Test
	void aScriptedContactsValueIsNotAccepted() {
		Pattern pattern = AdminContactsParitySailIT.GENERATED_CONTACT.pattern();
		Stream<Executable> checks = Stream.of(
				"browser #1 engine #1 I admin.Contact value contactType: browser \"Person\" engine null",
				"browser #1 engine #1 I admin.Contact value contactType: browser \"Person\" engine \"Organisation\"",
				"browser #2 engine #2 U admin.Contact value name: browser \"SAIL Contact mxhj0ymi\" engine \"SAIL Contact mxhj0ymi x\"",
				"browser #11 engine #12 U admin.Contact value name: browser \"Jospeh Couzens\" engine \"Annice Kunich\"",
				"browser #14 engine #14 I admin.Contact value name: browser \"Jospeh Couzens\" engine \"Annice Kunich\"")
			.map(line -> () -> assertFalse(pattern.matcher(line).find(), line));
		assertAll(checks);
	}

	/**
	 * The entry's cap is the number of cells it can match: 3 rows of 6 values.
	 */
	@Test
	void theCapIsTheGeneratedContactsCells() {
		assertEquals(18, AdminContactsParitySailIT.GENERATED_CONTACT.most());
	}
}
