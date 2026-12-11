package org.skyve.impl.metadata.repository.task;

import java.math.BigDecimal;
import java.math.BigInteger;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

import org.locationtech.jts.geom.Geometry;
import org.skyve.domain.Bean;
import org.skyve.domain.types.DateOnly;
import org.skyve.domain.types.DateTime;
import org.skyve.domain.types.Decimal;
import org.skyve.domain.types.Decimal10;
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.Decimal5;
import org.skyve.domain.types.TimeOnly;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.bind.BindUtil;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.module.Module;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The types the task validator gives inputs, outputs and variables, and the rules for what a statement takes, from
 * attribute types in metadata (never the generated classes, so that a task added with a new document validates on the
 * first generate). A value is typed as the wire carries it ({@code AgentValues.decode}): an association or an
 * enumeration as its {@link String} bizId or code, a decimal as its {@code Decimal} type ({@link Decimal2},
 * {@link Decimal5} or {@link Decimal10}, a {@link BigDecimal} at that scale on the wire, so that an expression is typed
 * at the scale it will have at run), a collection as a {@link List}, and a content input as a {@link Map} (its file's
 * name, type and bytes). {@link Object} means "not known", which every
 * check accepts.
 *
 * <p>Threading: thread-safe; it keeps no state.
 */
final class TaskTypes {
	/** The whole-number types a whole-number field takes. */
	private static final Set<Class<?>> WHOLE = Set.of(Integer.class, Long.class, Short.class, Byte.class, BigInteger.class);

	/**
	 * Prevents construction: the rules are static.
	 */
	private TaskTypes() {
		// static
	}

	/**
	 * Returns the type of a variable that holds what a binding resolves to.
	 *
	 * @param target the binding's target; never {@code null}
	 * @return the type; never {@code null}
	 */
	static @Nonnull Class<?> variableType(@Nonnull TaskBindings.Target target) {
		AttributeType type = target.type();
		if (type == null) {
			Class<?> implicit = BindUtil.implicitAttributeType(target.name());
			return (implicit == null) ? Object.class : implicit;
		}
		return variableType(type);
	}

	/**
	 * Returns the type of a variable that holds a value of an attribute type.
	 *
	 * @param type the attribute type; never {@code null}
	 * @return the type; never {@code null}
	 */
	static @Nonnull Class<?> variableType(@Nonnull AttributeType type) {
		return switch (type) {
			case text, memo, markup, colour, id, association, inverseOne, enumeration, content, image -> String.class;
			case collection, inverseMany -> List.class;
			case decimal2 -> Decimal2.class;
			case decimal5 -> Decimal5.class;
			case decimal10 -> Decimal10.class;
			case integer -> Integer.class;
			case longInteger -> Long.class;
			case bool -> Boolean.class;
			case date -> DateOnly.class;
			case time -> TimeOnly.class;
			case dateTime -> DateTime.class;
			case timestamp -> Timestamp.class;
			case geometry -> Geometry.class;
		};
	}

	/**
	 * Returns the types of a task's inputs, by name, as its steps see them; an input that does not resolve is an
	 * {@link Object} (the validator reports it where it checks the inputs).
	 *
	 * @param customer the customer; never {@code null}
	 * @param module the task's module; never {@code null}
	 * @param task the task; never {@code null}
	 * @return the types, in contract order; never {@code null}
	 */
	static @Nonnull Map<String, Class<?>> inputTypes(@Nonnull Customer customer, @Nonnull Module module, @Nonnull TaskMetaData task) {
		Map<String, Class<?>> result = new LinkedHashMap<>();
		for (TaskInput input : task.getInputs()) {
			result.put(input.getName(), inputType(customer, module, input));
		}
		return result;
	}

	/**
	 * Returns the types of a task's outputs, by name. A decimal output is a {@link BigDecimal}, of no known scale: an
	 * output is the callee's variable as it is, which an expression may have set at another scale than the type's.
	 *
	 * @param customer the customer; never {@code null}
	 * @param module the task's module; never {@code null}
	 * @param task the task; never {@code null}
	 * @return the types, in contract order; never {@code null}
	 */
	static @Nonnull Map<String, Class<?>> outputTypes(@Nonnull Customer customer, @Nonnull Module module, @Nonnull TaskMetaData task) {
		Map<String, Class<?>> result = new LinkedHashMap<>();
		for (TaskOutput output : task.getOutputs()) {
			TaskInputType type = output.getType();
			Class<?> outputType = Object.class;
			if (type != null) {
				outputType = variableType(type.attributeType());
			}
			else {
				Attribute attribute = attribute(customer, module, output.getModule(), output.getDocument(), output.getAttribute());
				if (attribute != null) {
					outputType = variableType(attribute.getAttributeType());
				}
			}
			result.put(output.getName(), Decimal.class.isAssignableFrom(outputType) ? BigDecimal.class : outputType);
		}
		return result;
	}

	/**
	 * Returns the names of a task's inputs that a caller must give, by {@link TaskValidator#isRequired}: those marked
	 * required, and bound inputs whose attribute is required and that say nothing, unless they have a default.
	 *
	 * @param customer the customer; never {@code null}
	 * @param module the task's module; never {@code null}
	 * @param task the task; never {@code null}
	 * @return the names, in contract order; never {@code null}
	 */
	static @Nonnull List<String> requiredInputs(@Nonnull Customer customer, @Nonnull Module module, @Nonnull TaskMetaData task) {
		List<String> result = new ArrayList<>();
		for (TaskInput input : task.getInputs()) {
			Attribute attribute = ((input.getDefault() == null) && (input.getRequired() == null) && (input.getType() == null)) ?
									attribute(customer, module, input.getModule(), input.getDocument(), input.getAttribute()) :
									null;
			if (TaskValidator.isRequired(input, attribute)) {
				result.add(input.getName());
			}
		}
		return result;
	}

	/**
	 * Returns the type of an input as the steps see it.
	 *
	 * @param customer the customer; never {@code null}
	 * @param module the task's module; never {@code null}
	 * @param input the input; never {@code null}
	 * @return the type, or {@link Object} when it does not resolve; never {@code null}
	 */
	static @Nonnull Class<?> inputType(@Nonnull Customer customer, @Nonnull Module module, @Nonnull TaskInput input) {
		TaskInputType type = input.getType();
		AttributeType attributeType = null;
		if (type != null) {
			attributeType = type.attributeType();
		}
		else {
			Attribute attribute = attribute(customer, module, input.getModule(), input.getDocument(), input.getAttribute());
			if (attribute != null) {
				attributeType = attribute.getAttributeType();
			}
		}
		if (attributeType == null) {
			return Object.class;
		}
		// a content input carries its file, which a set attaches
		return ((attributeType == AttributeType.content) || (attributeType == AttributeType.image)) ? Map.class : variableType(attributeType);
	}

	/**
	 * Returns whether a field of an attribute type takes a value of a type, as the runner encodes it for the field.
	 *
	 * @param target the field's attribute type; never {@code null}
	 * @param actual the value's type; never {@code null}
	 * @return {@code true} if the field takes it, or the type is not known
	 */
	static boolean accepts(@Nonnull AttributeType target, @Nonnull Class<?> actual) {
		if ((target == AttributeType.content) || (target == AttributeType.image)) {
			// a content input's file to attach, a content id, or not known
			return (actual == Object.class) || (actual == Void.class) || (actual == String.class) || Map.class.isAssignableFrom(actual);
		}
		return compatible(variableType(target), actual);
	}

	/**
	 * Returns whether a value of one type can stand where another is expected: a whole number for a whole number, any
	 * number for a decimal, an enumeration or a bean for its code or bizId, or an assignable type.
	 *
	 * @param expected the type expected; never {@code null}
	 * @param actual the value's type; never {@code null}
	 * @return {@code true} if it can, or either type is not known
	 */
	static boolean compatible(@Nonnull Class<?> expected, @Nonnull Class<?> actual) {
		if ((expected == Object.class) || (actual == Object.class) || (actual == Void.class)) {
			return true;
		}
		if ((expected == BigDecimal.class) || Decimal.class.isAssignableFrom(expected)) {
			return Number.class.isAssignableFrom(actual);
		}
		if ((expected == Integer.class) || (expected == Long.class)) {
			return WHOLE.contains(actual);
		}
		if ((expected == String.class) && (Enum.class.isAssignableFrom(actual) || Bean.class.isAssignableFrom(actual))) {
			return true;
		}
		return expected.isAssignableFrom(actual);
	}

	/**
	 * Resolves a bound input's or output's attribute, quietly.
	 *
	 * @param customer the customer; never {@code null}
	 * @param module the task's module; never {@code null}
	 * @param moduleName the {@code module} attribute, or {@code null} for the task's module
	 * @param documentName the {@code document} attribute, or {@code null}
	 * @param binding the {@code attribute} attribute, or {@code null}
	 * @return the attribute, or {@code null} when it is not bound or does not resolve
	 */
	static @Nullable Attribute attribute(@Nonnull Customer customer,
											@Nonnull Module module,
											@Nullable String moduleName,
											@Nullable String documentName,
											@Nullable String binding) {
		if ((documentName == null) || (binding == null)) {
			return null;
		}
		try {
			Module documentModule = (moduleName == null) ? module : customer.getModule(moduleName);
			return TaskBindings.resolve(customer, documentModule.getDocument(customer, documentName), binding, false).attribute();
		}
		catch (@SuppressWarnings("unused") MetaDataException e) {
			return null;
		}
	}
}
