package org.skyve.sail.engine;

import org.skyve.domain.messages.SkyveException;
import org.skyve.domain.types.converters.Converter;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.metadata.model.document.field.ConvertibleField;
import org.skyve.impl.web.service.agent.AgentValues;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Attribute.AttributeType;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Turns the text a SAIL script types or expects into the typed values the agent engine takes and answers, and back,
 * with the attribute's converter, as PrimeFaces does on the server (research R5.3.3: {@code BindUtil.fromString} with
 * {@link ConvertibleField#getConverterForCustomer(Customer)}, the customer's default converter for dates and times when
 * the attribute names none; {@code BindUtil.toDisplay} with the same converter for the way back). The typed value
 * travels as the agent tools' JSON value ({@link AgentValues#encode}, {@link AgentValues#decode}), as an MCP client
 * sends and reads it.
 *
 * <p>Combos, radios, lookups and check boxes are not here: their text names an option, a row or a state, which the
 * executor resolves from the observation.
 */
final class DisplayText {
	/** Prevents instances: the conversions are static. */
	private DisplayText() {
	}

	/**
	 * Converts display text to the JSON value the agent tools take for an attribute.
	 *
	 * @param customer the customer whose default converters apply; never {@code null}
	 * @param attribute the attribute the binding names; never {@code null}
	 * @param binding the binding, for messages; never {@code null}
	 * @param text the text as typed, or {@code null} (SAIL's blank) to clear the field
	 * @return the JSON value: a {@link String}, a {@link Number} or a {@link Boolean}, or {@code null} to clear
	 * @throws UnsupportedOperationException (not yet supported) if the engine cannot set the attribute's type yet (a
	 * 			collection, content, image or geometry)
	 * @throws IllegalArgumentException if the text is not {@code true} or {@code false} for a boolean, or the converter
	 * 			(or the type's own parse) refuses the text; it says why
	 */
	static @Nullable Object toJson(@Nonnull Customer customer,
									@Nonnull Attribute attribute,
									@Nonnull String binding,
									@Nullable String text) {
		AttributeType type = attribute.getAttributeType();
		if (! AgentValues.isSupported(type)) {
			throw new SailEngineExecutor.NotYetSupportedException(SailEngineExecutor.NOT_YET_SUPPORTED + "data entry into " + binding + ", a " + type);
		}
		if ((text == null) || text.isEmpty()) {
			return null;
		}
		if (type == AttributeType.bool) {
			if ("true".equals(text) || "false".equals(text)) {
				return Boolean.valueOf(text);
			}
			throw new IllegalArgumentException(binding + " is a check box, which takes true or false, not '" + text + "'");
		}
		Object typed;
		try {
			typed = BindUtil.fromString(customer, converter(customer, attribute), attribute.getImplementingType(), text);
		}
		catch (SkyveException e) {
			// BindUtil wraps a parse failure in a DomainException with no message of its own: say what was refused
			throw new IllegalArgumentException(String.format("'%s' is not a %s for [%s]: %s", text, type, binding, why(e)), e);
		}
		return AgentValues.encode(type, typed);
	}

	/**
	 * Explains why a conversion failed: the message of the deepest cause that has one.
	 *
	 * @param e the failure; never {@code null}
	 * @return the message; never {@code null}
	 */
	private static @Nonnull String why(@Nonnull Throwable e) {
		String result = e.toString();
		for (Throwable cause = e; cause != null; cause = cause.getCause()) {
			String message = cause.getMessage();
			if (message != null) {
				result = message;
			}
		}
		return result;
	}

	/**
	 * Indicates whether an attribute's values have display text: those whose values the tools answer and take.
	 *
	 * @param attribute the attribute; never {@code null}
	 * @return {@code true} if {@link #toDisplay} formats its values
	 */
	static boolean displays(@Nonnull Attribute attribute) {
		return AgentValues.isSupported(attribute.getAttributeType());
	}

	/**
	 * Formats the JSON value the agent tools answer for an attribute as the text a browser shows: with the attribute's
	 * converter, else as the customer's default converters show dates and times, else as the value's own text; a
	 * boolean as {@code true} or {@code false}, as SAIL's check box values are written.
	 *
	 * @param customer the customer whose default converters apply; never {@code null}
	 * @param attribute the attribute the binding names; never {@code null}
	 * @param binding the binding, for messages; never {@code null}
	 * @param json the JSON value as an MCP client reads it, or {@code null}
	 * @return the text; empty for {@code null}; never {@code null}
	 * @throws RuntimeException the engine's {@code typeMismatch} refusal if the value does not fit the attribute
	 */
	static @Nonnull String toDisplay(@Nonnull Customer customer,
										@Nonnull Attribute attribute,
										@Nonnull String binding,
										@Nullable Object json) {
		if (json == null) {
			return "";
		}
		if (attribute.getAttributeType() == AttributeType.bool) {
			return json.toString();
		}
		Object typed = AgentValues.decode(attribute, binding, json);
		return BindUtil.toDisplay(customer, converter(customer, attribute), attribute.getImplementingType(), null, typed);
	}

	/**
	 * Returns the converter that shows an attribute's values.
	 *
	 * @param customer the customer; never {@code null}
	 * @param attribute the attribute; never {@code null}
	 * @return the attribute's own converter, else the customer's default for its type, or {@code null} for none
	 */
	private static @Nullable Converter<?> converter(@Nonnull Customer customer, @Nonnull Attribute attribute) {
		return (attribute instanceof ConvertibleField field) ? field.getConverterForCustomer(customer) : null;
	}
}
