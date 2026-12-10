package org.skyve.sail.engine;

import java.time.LocalDateTime;
import java.time.temporal.ChronoUnit;
import java.util.ArrayList;
import java.util.List;
import java.util.Objects;

import org.skyve.domain.messages.SkyveException;
import org.skyve.domain.types.DateTime;
import org.skyve.domain.types.converters.Converter;
import org.skyve.impl.bind.BindUtil;
import org.skyve.impl.metadata.model.document.field.ConvertibleField;
import org.skyve.impl.web.service.agent.AgentValues;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.model.document.Bizlet.DomainValue;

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
 * executor resolves from the observation. A list filter's text is here too: an option it names
 * ({@link #optionCode}), and the day a date-only column's text names ({@link #showsOnlyTheDay}), as the browsers' list
 * grids read them.
 */
final class DisplayText {
	/** Prevents instances: the conversions are static. */
	private DisplayText() {
	}

	/**
	 * Converts the text typed into a field to the JSON value the agent tools take for its attribute: the value the field
	 * holds when its form is saved. A field shows its value as its converter writes it, and a browser saves what the
	 * field shows, so a value typed with more places than the converter shows is stored as shown (docs/sail.md, Known
	 * Limitations, "A number typed with more places than shown is stored as shown": 2.345 typed into a two decimal
	 * places field is stored 2.35), as is any value the converter writes otherwise than it was typed: the text is read
	 * with the converter, written with it, and read again.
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
		Object typed = typed(customer, attribute, binding, text);
		Converter<?> converter = converter(customer, attribute);
		if ((typed != null) && (converter != null)) {
			Class<?> type = attribute.getImplementingType();
			typed = parse(customer, converter, attribute, binding, BindUtil.toDisplay(customer, converter, type, null, typed));
		}
		return AgentValues.encode(attribute.getAttributeType(), typed);
	}

	/**
	 * Converts the text typed into a list's column filter to the JSON value the agent tools take for the column's
	 * attribute: read with the converter, as a browser's list grid reads it, and compared as it is, unrounded beyond
	 * what the converter keeps (docs/sail.md, Known Limitations, "Equals on a rounded value").
	 *
	 * @param customer the customer whose default converters apply; never {@code null}
	 * @param attribute the column's attribute; never {@code null}
	 * @param binding the column's binding, for messages; never {@code null}
	 * @param text the text as typed; never {@code null}
	 * @return the JSON value: a {@link String}, a {@link Number} or a {@link Boolean}; {@code null} for empty text
	 * @throws UnsupportedOperationException (not yet supported) if the engine cannot read the attribute's type
	 * @throws IllegalArgumentException if the converter (or the type's own parse) refuses the text; it says why
	 */
	static @Nullable Object toFilterJson(@Nonnull Customer customer,
											@Nonnull Attribute attribute,
											@Nonnull String binding,
											@Nonnull String text) {
		return AgentValues.encode(attribute.getAttributeType(), typed(customer, attribute, binding, text));
	}

	/**
	 * Reads typed text as an attribute's Java value: a boolean from {@code true} or {@code false}, anything else with the
	 * attribute's converter, else the type's own parse.
	 *
	 * @param customer the customer whose default converters apply; never {@code null}
	 * @param attribute the attribute; never {@code null}
	 * @param binding the binding, for messages; never {@code null}
	 * @param text the text, or {@code null} or empty for no value
	 * @return the value, or {@code null} for no value
	 * @throws UnsupportedOperationException (not yet supported) if the engine cannot set the attribute's type yet
	 * @throws IllegalArgumentException if the text is not a value of the attribute's type; it says why
	 */
	private static @Nullable Object typed(@Nonnull Customer customer,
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
		return parse(customer, converter(customer, attribute), attribute, binding, text);
	}

	/**
	 * Reads text as an attribute's Java value, with a converter, else the type's own parse.
	 *
	 * @param customer the customer; never {@code null}
	 * @param converter the converter, or {@code null} for the type's own parse
	 * @param attribute the attribute; never {@code null}
	 * @param binding the binding, for messages; never {@code null}
	 * @param text the text; never {@code null}
	 * @return the value; never {@code null}
	 * @throws IllegalArgumentException if the text is not a value of the attribute's type; it says why
	 */
	private static @Nonnull Object parse(@Nonnull Customer customer,
											@Nullable Converter<?> converter,
											@Nonnull Attribute attribute,
											@Nonnull String binding,
											@Nonnull String text) {
		try {
			return Objects.requireNonNull(BindUtil.fromString(customer, converter, attribute.getImplementingType(), text), "fromString of text");
		}
		catch (SkyveException e) {
			// BindUtil wraps a parse failure in a DomainException with no message of its own: say what was refused
			throw new IllegalArgumentException(String.format("'%s' is not a %s for [%s]: %s", text, attribute.getAttributeType(), binding, why(e)), e);
		}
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

	/**
	 * Indicates whether a browser's list filters an attribute's column by the whole local day: a date time or timestamp
	 * whose converter shows only the date (its format has no hours), as SmartClient's list grid
	 * ({@code SmartClientAttributeDefinition.dateOnly}) and the Vue list grid ({@code Criteria.js isDayColumn}) decide it.
	 *
	 * @param customer the customer whose default converters apply; never {@code null}
	 * @param attribute the column's attribute; never {@code null}
	 * @return {@code true} for a date time or timestamp shown as a date
	 */
	static boolean showsOnlyTheDay(@Nonnull Customer customer, @Nonnull Attribute attribute) {
		AttributeType type = attribute.getAttributeType();
		if ((type != AttributeType.dateTime) && (type != AttributeType.timestamp)) {
			return false;
		}
		Converter<?> converter = converter(customer, attribute);
		String pattern = (converter == null) ? null : converter.getFormatPattern();
		return (pattern != null) && (pattern.indexOf('H') < 0) && (pattern.indexOf('h') < 0);
	}

	/**
	 * Returns the start of the day a date time or timestamp is in, and the start of the next day, as the agent tools
	 * take them, for a filter by the whole local day ({@link #showsOnlyTheDay}).
	 *
	 * @param json the date time or timestamp as the agent tools take it ({@code yyyy-MM-ddTHH:mm:ss}); never {@code null}
	 * @return the day's start and the next day's start; never {@code null}
	 */
	static @Nonnull List<String> day(@Nonnull String json) {
		LocalDateTime start = LocalDateTime.parse(json).truncatedTo(ChronoUnit.DAYS);
		return List.of(String.valueOf(AgentValues.encode(AttributeType.dateTime, new DateTime(start))),
						String.valueOf(AgentValues.encode(AttributeType.dateTime, new DateTime(start.plusDays(1)))));
	}

	/**
	 * Returns the code of the option a list filter's text names, as the browsers' list grids read it: the option whose
	 * label is the text exactly, or else the option whose code is the text exactly.
	 *
	 * @param options the column's options; never {@code null}
	 * @param column the column, for messages; never {@code null}
	 * @param text the filter's text; never {@code null}
	 * @return the option's code; never {@code null}
	 * @throws IllegalArgumentException if no option, or more than one, has the text as its label, and none, or more than
	 * 			one, as its code; it lists the options as {@code code=label}
	 */
	static @Nonnull String optionCode(@Nonnull List<DomainValue> options, @Nonnull String column, @Nonnull String text) {
		List<String> byLabel = new ArrayList<>(1);
		List<String> byCode = new ArrayList<>(1);
		List<String> pairs = new ArrayList<>(options.size());
		for (DomainValue option : options) {
			String code = option.getCode();
			String label = option.getLocalisedDescription();
			if (text.equals(label)) {
				byLabel.add(code);
			}
			if (text.equals(code)) {
				byCode.add(code);
			}
			pairs.add(code + '=' + label);
		}
		if (byLabel.size() == 1) {
			return byLabel.get(0);
		}
		if (byLabel.isEmpty() && (byCode.size() == 1)) {
			return byCode.get(0);
		}
		throw new IllegalArgumentException(String.format("'%s' names %s option of column [%s]; its options are %s",
															text,
															(byLabel.size() + byCode.size() == 0) ? "no" : "more than one",
															column,
															pairs));
	}
}
