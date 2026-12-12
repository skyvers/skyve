package org.skyve.impl.bind;

import java.lang.reflect.Method;
import java.math.BigDecimal;
import java.util.HashMap;
import java.util.Map;

import org.skyve.domain.types.Decimal10;
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.Decimal5;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The fixed functions that make a Skyve decimal from text or a {@link BigDecimal}, as the data mode calls them in place
 * of {@link ELFunctions}': each refuses a value beyond {@link DataELResolver#MAX_DECIMAL_DIGITS} digits before or after
 * the point, counted once the exponent is applied and before the value is scaled, as scaling a value such as
 * {@code '1e9999999'} to the type's places would take minutes and much of the heap. Within the bound each gives what
 * {@link ELFunctions} gives, and text that is not a number fails as it does there.
 *
 * <p>The data mode's context maps the functions' names to these ({@link #resolve(String, String)}). The functions
 * from a {@code double} or a {@code Decimal} need no bound: a {@code double} has at most 309 digits before the point,
 * and a {@code Decimal} keeps 10 places at most.
 *
 * <p>Threading: thread-safe; stateless.
 */
public final class DataDecimalFunctions {
	/**
	 * Signals a value beyond the bound; the data mode turns it into a {@link RefusedExpressionException} naming the
	 * expression, which a function does not know.
	 */
	static final class BeyondDecimalDigitsException extends RuntimeException {
		private static final long serialVersionUID = 6519838005941276716L;

		/**
		 * Creates the exception.
		 *
		 * @param refused	what was refused, as a refusal names it
		 */
		BeyondDecimalDigitsException(@Nonnull String refused) {
			super(refused, null, false, false);
		}
	}

	/** These functions by name. */
	private static final Map<String, Method> FUNCTIONS = functions();

	/**
	 * Disallows instantiation.
	 */
	private DataDecimalFunctions() {
		// nothing to see here
	}

	/**
	 * Returns the bounded function that stands for a fixed function in the data mode.
	 *
	 * @param prefix	the function's prefix, empty for the fixed functions
	 * @param localName	the function's name
	 * @return	the bounded function, or {@code null} when the name is not one of them
	 */
	static @Nullable Method resolve(@Nonnull String prefix, @Nonnull String localName) {
		return prefix.isEmpty() ? FUNCTIONS.get(localName) : null;
	}

	/**
	 * Creates a {@link Decimal2} from textual form, within the bound.
	 *
	 * @param value	the text
	 * @return	the decimal
	 * @throws BeyondDecimalDigitsException	when the number is beyond the bound
	 */
	public static @Nonnull Decimal2 newDecimal2FromString(@Nonnull String value) {
		refuseBeyondBound(Decimal2.class, value);
		return ELFunctions.newDecimal2FromString(value);
	}

	/**
	 * Creates a {@link Decimal2} from a {@link BigDecimal}, within the bound.
	 *
	 * @param value	the number
	 * @return	the decimal
	 * @throws BeyondDecimalDigitsException	when the number is beyond the bound
	 */
	public static @Nonnull Decimal2 newDecimal2FromBigDecimal(@Nonnull BigDecimal value) {
		refuseBeyondBound(Decimal2.class, value);
		return ELFunctions.newDecimal2FromBigDecimal(value);
	}

	/**
	 * Creates a {@link Decimal5} from textual form, within the bound.
	 *
	 * @param value	the text
	 * @return	the decimal
	 * @throws BeyondDecimalDigitsException	when the number is beyond the bound
	 */
	public static @Nonnull Decimal5 newDecimal5FromString(@Nonnull String value) {
		refuseBeyondBound(Decimal5.class, value);
		return ELFunctions.newDecimal5FromString(value);
	}

	/**
	 * Creates a {@link Decimal5} from a {@link BigDecimal}, within the bound.
	 *
	 * @param value	the number
	 * @return	the decimal
	 * @throws BeyondDecimalDigitsException	when the number is beyond the bound
	 */
	public static @Nonnull Decimal5 newDecimal5FromBigDecimal(@Nonnull BigDecimal value) {
		refuseBeyondBound(Decimal5.class, value);
		return ELFunctions.newDecimal5FromBigDecimal(value);
	}

	/**
	 * Creates a {@link Decimal10} from textual form, within the bound.
	 *
	 * @param value	the text
	 * @return	the decimal
	 * @throws BeyondDecimalDigitsException	when the number is beyond the bound
	 */
	public static @Nonnull Decimal10 newDecimal10FromString(@Nonnull String value) {
		refuseBeyondBound(Decimal10.class, value);
		return ELFunctions.newDecimal10FromString(value);
	}

	/**
	 * Creates a {@link Decimal10} from a {@link BigDecimal}, within the bound.
	 *
	 * @param value	the number
	 * @return	the decimal
	 * @throws BeyondDecimalDigitsException	when the number is beyond the bound
	 */
	public static @Nonnull Decimal10 newDecimal10FromBigDecimal(@Nonnull BigDecimal value) {
		refuseBeyondBound(Decimal10.class, value);
		return ELFunctions.newDecimal10FromBigDecimal(value);
	}

	/**
	 * Refuses a number beyond the bound; text that is not a number is left for the decimal's own parsing to fail.
	 *
	 * @param type	the decimal type made, named in the refusal
	 * @param value	the text or number
	 * @throws BeyondDecimalDigitsException	when the number is beyond the bound
	 */
	private static void refuseBeyondBound(@Nonnull Class<?> type, @Nullable Object value) {
		BigDecimal number = DataELResolver.decimalArgument(value);
		if ((number != null) && DataELResolver.isBeyondDecimalDigits(number)) {
			throw new BeyondDecimalDigitsException(DataELResolver.beyondDecimalDigits(type));
		}
	}

	/**
	 * Lists these functions by name.
	 *
	 * @return	the functions
	 */
	private static @Nonnull Map<String, Method> functions() {
		Map<String, Method> result = new HashMap<>();
		for (Method method : DataDecimalFunctions.class.getDeclaredMethods()) {
			String name = method.getName();
			if (name.startsWith("newDecimal")) {
				result.put(name, method);
			}
		}
		return Map.copyOf(result);
	}
}
