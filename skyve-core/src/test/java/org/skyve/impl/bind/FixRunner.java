package org.skyve.impl.bind;

import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.SortedMap;
import java.util.TreeMap;

import org.locationtech.jts.geom.Coordinate;
import org.locationtech.jts.geom.GeometryFactory;
import org.skyve.domain.Bean;
import org.skyve.domain.types.DateOnly;
import org.skyve.domain.types.DateTime;
import org.skyve.domain.types.Decimal10;
import org.skyve.domain.types.Decimal2;
import org.skyve.domain.types.Decimal5;
import org.skyve.domain.types.TimeOnly;
import org.skyve.domain.types.Timestamp;
import org.skyve.impl.bind.gate.GateContext;
import org.skyve.impl.bind.gate.GateType;
import org.skyve.impl.metadata.model.document.field.Enumeration;
import org.skyve.impl.persistence.AbstractPersistence;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.user.User;

import jakarta.el.ELProcessor;
import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Runs a gate fix through the evaluator of its mode, with real values: the full EL processor for the metadata mode,
 * the data processor for the data mode, and the task evaluator for the task mode, with each of the task's names given
 * a value of its type. The gate's tests run every whole fix they are offered through it, so that no fix is offered that
 * throws when it runs.
 *
 * <p>Until G4 puts the gate in front of the data and task modes, their evaluators still refuse forms the gate accepts:
 * the data processor a registered method or a geometry's method, and the task evaluator any method and the
 * {@code newDecimal} functions, as well as in a {@code count} condition, which they evaluate. A fix they refuse is run
 * through the full EL processor instead, which must not throw; but a task's {@code count} over its rows evaluates its
 * condition with the task evaluator whatever the processor, so a refusal there waits for G4.
 */
public final class FixRunner {
	private FixRunner() {
		// static methods only
	}

	/**
	 * Evaluates a fix in its context, with the context's customer as the current user's and {@code 1.5} in the stash
	 * under {@code x}.
	 *
	 * @param fixed the fixed expression
	 * @param context the context the gate checked it in
	 * @param bean the bean of the context's document, or {@code null}
	 * @return the value
	 * @throws Exception when the fix throws, or the current user cannot be bound
	 */
	public static @Nullable Object run(@Nonnull String fixed, @Nonnull GateContext context, @Nullable Bean bean) throws Exception {
		Customer customer = context.customer();
		AbstractPersistence persistence = mock(AbstractPersistence.class);
		User user = mock(User.class);
		when(user.getCustomer()).thenReturn(customer);
		when(persistence.getUser()).thenReturn(user);
		SortedMap<String, Object> stash = new TreeMap<>();
		stash.put("x", "1.5");
		when(persistence.getStash()).thenReturn(stash);
		ThreadLocalPersistenceTestUtil.setThreadLocalPersistence(persistence);
		try {
			ELExpressionEvaluator evaluator = new ELExpressionEvaluator(true);
			switch (context.mode()) {
				case DATA:
					try {
						return evaluator.evaluateDataWithoutPrefixOrSuffix(fixed, bean);
					}
					catch (RuntimeException e) {
						rethrowUnlessRefused(e);
						return evaluator.evaluateWithoutPrefixOrSuffix(fixed, bean);
					}
				case TASK:
					Map<String, Object> names = names(context.names());
					try {
						return ELExpressionEvaluator.evaluateTask(fixed, names);
					}
					catch (RuntimeException e) {
						rethrowUnlessRefused(e);
						return full(fixed, names);
					}
				default:
					return evaluator.evaluateWithoutPrefixOrSuffix(fixed, bean);
			}
		}
		finally {
			ThreadLocalPersistenceTestUtil.clearThreadLocalPersistence();
		}
	}

	/**
	 * Evaluates a task's fix through the full EL processor, with the task's names as beans and a dotted binding after
	 * {@code bean} read as the task evaluator reads it.
	 *
	 * @param fixed the fixed expression
	 * @param names the names' values
	 * @return the value
	 */
	private static @Nullable Object full(@Nonnull String fixed, @Nonnull Map<String, Object> names) {
		ELProcessor processor = ELExpressionEvaluator.newSkyveEvaluationProcessor(null);
		for (Map.Entry<String, Object> entry : names.entrySet()) {
			processor.defineBean(entry.getKey(), entry.getValue());
		}
		Object bean = names.get("bean");
		try {
			return processor.eval((bean instanceof Map<?, ?> fields) ? TaskExpressionText.bracketBeanBindings(fixed, fields) : fixed);
		}
		catch (RuntimeException e) {
			// a count over the task's rows, whose condition the task evaluator refuses until G4
			rethrowUnlessRefused(e);
			return null;
		}
	}

	/**
	 * Rethrows an exception unless the evaluator refused a form, here or in a condition it evaluated.
	 *
	 * @param e the exception
	 */
	private static void rethrowUnlessRefused(@Nonnull RuntimeException e) {
		for (Throwable cause = e; cause != null; cause = cause.getCause()) {
			if (cause instanceof RefusedExpressionException) {
				return;
			}
		}
		throw e;
	}

	/**
	 * Gives each of a task's names a value of its type.
	 *
	 * @param types the names' types
	 * @return the values, by name
	 */
	private static @Nonnull Map<String, Object> names(@Nonnull Map<String, GateType> types) {
		Map<String, Object> result = new LinkedHashMap<>();
		for (Map.Entry<String, GateType> entry : types.entrySet()) {
			result.put(entry.getKey(), sample(entry.getValue()));
		}
		return result;
	}

	/**
	 * Makes a value of a task name's type: a view's fields as a map by binding, and a list of one for many.
	 *
	 * @param type the type
	 * @return the value
	 * @throws IllegalArgumentException for a type with no sample value, so that a new one is added here
	 */
	private static @Nullable Object sample(@Nonnull GateType type) {
		if (type instanceof GateType.Value value) {
			Enumeration enumeration = value.enumeration();
			return sample(value.type(), (enumeration == null) ? null : enumeration.getValues().get(0).getCode());
		}
		if (type instanceof GateType.Fields fields) {
			Map<String, Object> map = new LinkedHashMap<>();
			for (Map.Entry<String, GateType> entry : fields.fields().entrySet()) {
				map.put(entry.getKey(), sample(entry.getValue()));
			}
			return fields.many() ? List.of(map) : map;
		}
		if (type instanceof GateType.Java java) {
			return sample(java.type());
		}
		throw new IllegalArgumentException("No sample value of " + type);
	}

	/**
	 * Makes a value of a Java type: a number, text, a boolean, or an enum's or a class's first constant of its type.
	 *
	 * @param type the type
	 * @return the value
	 * @throws IllegalArgumentException for a type with no sample value
	 */
	private static @Nonnull Object sample(@Nonnull Class<?> type) {
		if (Long.class.equals(type)) {
			return Long.valueOf(7);
		}
		if (Integer.class.equals(type)) {
			return Integer.valueOf(7);
		}
		if (String.class.equals(type)) {
			return "text";
		}
		if (Boolean.class.equals(type)) {
			return Boolean.TRUE;
		}
		if (List.class.equals(type)) {
			return List.of("text");
		}
		for (java.lang.reflect.Field field : type.getFields()) {
			if (java.lang.reflect.Modifier.isStatic(field.getModifiers()) && type.equals(field.getType())) {
				try {
					return field.get(null);
				}
				catch (IllegalAccessException e) {
					throw new IllegalArgumentException("No sample value of " + type, e);
				}
			}
		}
		throw new IllegalArgumentException("No sample value of " + type);
	}

	/**
	 * Makes a value of an attribute type.
	 *
	 * @param type the type
	 * @param code an enumeration's first code, or {@code null}
	 * @return the value, {@code null} for a relation
	 */
	private static @Nullable Object sample(@Nonnull AttributeType type, @Nullable String code) {
		return switch (type) {
			case text, memo, markup, content, image, id -> "text";
			case colour -> "#000000";
			case date -> new DateOnly();
			case dateTime -> new DateTime();
			case time -> new TimeOnly();
			case timestamp -> new Timestamp();
			case decimal2 -> new Decimal2("1.50");
			case decimal5 -> new Decimal5("0.12345");
			case decimal10 -> new Decimal10("2.5");
			case integer -> Integer.valueOf(7);
			case longInteger -> Long.valueOf(7);
			case bool -> Boolean.TRUE;
			case enumeration -> code;
			case geometry -> new GeometryFactory().createPoint(new Coordinate(1, 2));
			case association, collection, inverseOne, inverseMany -> null;
		};
	}
}
