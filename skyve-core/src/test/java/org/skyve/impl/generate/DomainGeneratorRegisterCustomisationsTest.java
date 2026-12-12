package org.skyve.impl.generate;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.ArrayList;
import java.util.List;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.skyve.impl.metadata.controller.CustomisationsStaticSingleton;
import org.skyve.impl.metadata.controller.NoCustomisations;
import org.skyve.metadata.controller.AllowedMethods;

/**
 * Tests that {@link DomainGenerator#registerCustomisations(String)} makes the same registrations as the server's
 * startup, so that generateDomain's validation types an expression (and gives its EL gate warnings) as startup does.
 */
class DomainGeneratorRegisterCustomisationsTest {
	/**
	 * Puts the default customisations back for the tests that follow.
	 */
	@AfterEach
	@SuppressWarnings("static-method") // JUnit lifecycle method
	void restoreDefaultCustomisations() {
		CustomisationsStaticSingleton.setDefault();
	}

	/**
	 * The named customisations register their expressions, formatters and allowed methods, as at startup.
	 *
	 * @throws Exception if the customisations cannot be made
	 */
	@Test
	@SuppressWarnings("static-method") // JUnit test method
	void registersExpressionsFormattersAndAllowedMethods() throws Exception {
		RecordingCustomisations.CALLS.clear();

		DomainGenerator.registerCustomisations(RecordingCustomisations.class.getName());
		List<String> calls = List.copyOf(RecordingCustomisations.CALLS);

		assertAll(() -> assertEquals(List.of("registerCustomExpressions", "registerCustomFormatters", "registerAllowedMethods"), calls),
					() -> assertTrue(AllowedMethods.isAllowed(RecordingCustomisations.class,
																RecordingCustomisations.class.getMethod("allowedAtGenerateDomain")),
										"the allowed method is registered"));
	}

	/**
	 * Customisations that record which registrations Skyve asks for, and allow one method of their own.
	 */
	public static class RecordingCustomisations extends NoCustomisations {
		/**
		 * The registrations asked for, in order.
		 */
		static final List<String> CALLS = new ArrayList<>();

		/**
		 * Records the call.
		 */
		@Override
		public void registerCustomExpressions() {
			CALLS.add("registerCustomExpressions");
		}

		/**
		 * Records the call.
		 */
		@Override
		public void registerCustomFormatters() {
			CALLS.add("registerCustomFormatters");
		}

		/**
		 * Records the call and allows {@link #allowedAtGenerateDomain()}.
		 */
		@Override
		public void registerAllowedMethods() {
			CALLS.add("registerAllowedMethods");
			AllowedMethods.allow(RecordingCustomisations.class, "allowedAtGenerateDomain");
		}

		/**
		 * A method for an expression to call once allowed.
		 *
		 * @return a value
		 */
		@SuppressWarnings("static-method") // a method for an expression to call
		public String allowedAtGenerateDomain() {
			return "allowed";
		}
	}
}
