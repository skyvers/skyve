package org.skyve.metadata.controller;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.lang.reflect.Method;

import org.junit.jupiter.api.Test;

/**
 * {@link AllowedMethods} allows a method by its declaring class and name: on that class and its subclasses,
 * every public overload of the name the class declares, never a static method, and never a method of another class
 * with the same name.
 */
@SuppressWarnings("static-method")
class AllowedMethodsTest {
	/**
	 * A class declaring the method to allow, overloaded, beside one that is not allowed.
	 */
	public static class Agreement {
		/**
		 * @param from	from
		 * @param to	to
		 * @return	a value
		 */
		public String rangeForAllowedMethodsTest(int from, int to) {
			return from + "-" + to;
		}

		/**
		 * @param from	from
		 * @return	a value
		 */
		public String rangeForAllowedMethodsTest(String from) {
			return from;
		}

		/**
		 * @return	a value
		 */
		public String otherForAllowedMethodsTest() {
			return "other";
		}

		/**
		 * @return	a value
		 */
		public static String staticForAllowedMethodsTest() {
			return "static";
		}
	}

	/**
	 * A subclass, as a persistence proxy is, overriding the allowed method.
	 */
	public static class AgreementProxy extends Agreement {
		@Override
		public String rangeForAllowedMethodsTest(int from, int to) {
			return super.rangeForAllowedMethodsTest(from, to);
		}

		/**
		 * An overload the allowed class does not declare.
		 *
		 * @param from	from
		 * @return	a value
		 */
		public String rangeForAllowedMethodsTest(long from) {
			return String.valueOf(from);
		}
	}

	/**
	 * Another class with a method of the same name.
	 */
	public static class Unrelated {
		/**
		 * @param from	from
		 * @param to	to
		 * @return	a value
		 */
		public String rangeForAllowedMethodsTest(int from, int to) {
			return from + "-" + to;
		}
	}

	/**
	 * An allowed method is allowed on its class, its overloads and its subclasses' overrides, and nowhere else.
	 */
	@Test
	void anAllowedMethodIsAllowedOnItsClassAndSubclassesOnly() throws Exception {
		int version = AllowedMethods.version();
		AllowedMethods.allow(Agreement.class, "rangeForAllowedMethodsTest");
		int allowedVersion = AllowedMethods.version();
		AllowedMethods.allow(Agreement.class, "rangeForAllowedMethodsTest");

		Method range = Agreement.class.getMethod("rangeForAllowedMethodsTest", int.class, int.class);
		Method overload = Agreement.class.getMethod("rangeForAllowedMethodsTest", String.class);
		Method override = AgreementProxy.class.getMethod("rangeForAllowedMethodsTest", int.class, int.class);
		Method subclassOverload = AgreementProxy.class.getMethod("rangeForAllowedMethodsTest", long.class);
		Method other = Agreement.class.getMethod("otherForAllowedMethodsTest");
		Method unrelated = Unrelated.class.getMethod("rangeForAllowedMethodsTest", int.class, int.class);
		Method object = Object.class.getMethod("toString");

		assertAll(() -> assertTrue(AllowedMethods.isAllowed(Agreement.class, range)),
					() -> assertTrue(AllowedMethods.isAllowed(Agreement.class, overload)),
					() -> assertTrue(AllowedMethods.isAllowed(AgreementProxy.class, override)),
					() -> assertFalse(AllowedMethods.isAllowed(AgreementProxy.class, subclassOverload), "an overload only the subclass declares"),
					() -> assertFalse(AllowedMethods.isAllowed(Agreement.class, other)),
					() -> assertFalse(AllowedMethods.isAllowed(Unrelated.class, unrelated)),
					() -> assertFalse(AllowedMethods.isAllowed(Object.class, object)),
					() -> assertTrue(AllowedMethods.allowedMethodNames().contains("rangeForAllowedMethodsTest")),
					() -> assertTrue(AllowedMethods.isNameAllowed("rangeForAllowedMethodsTest")),
					() -> assertTrue(AllowedMethods.hasAny()),
					() -> assertEquals(version + 1, allowedVersion, "allowing a method changes the version"),
					() -> assertEquals(allowedVersion, AllowedMethods.version(), "allowing it again does not"));
	}

	/**
	 * A class with an allowed name that has a static and an instance overload.
	 */
	public static class Mixed {
		/**
		 * @param from	from
		 * @return	a value
		 */
		public static String mixedForAllowedMethodsTest(int from) {
			return String.valueOf(from);
		}

		/**
		 * @param from	from
		 * @return	a value
		 */
		public String mixedForAllowedMethodsTest(String from) {
			return from;
		}
	}

	/**
	 * When an allowed name has a static and an instance overload, only the instance one is allowed.
	 */
	@Test
	void theStaticOverloadOfAnAllowedNameIsRefused() throws Exception {
		AllowedMethods.allow(Mixed.class, "mixedForAllowedMethodsTest");
		Method staticOverload = Mixed.class.getMethod("mixedForAllowedMethodsTest", int.class);
		Method instanceOverload = Mixed.class.getMethod("mixedForAllowedMethodsTest", String.class);

		assertAll(() -> assertFalse(AllowedMethods.isAllowed(Mixed.class, staticOverload)),
					() -> assertTrue(AllowedMethods.isAllowed(Mixed.class, instanceOverload)));
	}

	/**
	 * A static method is never allowed, and a name the class does not declare is refused with the reason.
	 */
	@Test
	void staticAndMissingMethodsCannotBeAllowed() throws Exception {
		Method staticMethod = Agreement.class.getMethod("staticForAllowedMethodsTest");

		IllegalArgumentException missing = assertThrows(IllegalArgumentException.class,
															() -> AllowedMethods.allow(Agreement.class, "missingForAllowedMethodsTest"));
		IllegalArgumentException statics = assertThrows(IllegalArgumentException.class,
															() -> AllowedMethods.allow(Agreement.class, "staticForAllowedMethodsTest"));

		assertAll(() -> assertEquals(Agreement.class.getName() + " has no public, non-static method missingForAllowedMethodsTest to allow",
										missing.getMessage()),
					() -> assertTrue(statics.getMessage().contains("staticForAllowedMethodsTest"), statics::getMessage),
					() -> assertFalse(AllowedMethods.isAllowed(Agreement.class, staticMethod)),
					() -> assertFalse(AllowedMethods.allowedMethodNames().contains("missingForAllowedMethodsTest")),
					() -> assertFalse(AllowedMethods.isNameAllowed("missingForAllowedMethodsTest")));
	}
}
