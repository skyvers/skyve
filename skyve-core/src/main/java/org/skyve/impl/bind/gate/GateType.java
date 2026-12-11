package org.skyve.impl.bind.gate;

import java.lang.invoke.MethodType;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.Map;

import org.skyve.impl.metadata.model.document.field.Enumeration;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.model.document.Document;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The type the typer gives a value of an expression. Bindings are typed by their Skyve attribute type from metadata,
 * never by Java generics; the results of methods and functions that are no Skyve attribute type, and literals, by their
 * Java type. The typer treats a {@link Value} and the {@link Java} type EL gives it as the same kind
 * ({@code Value(bool)} and {@link #BOOLEAN}, {@code Value(longInteger)} and {@link #LONG}, {@code Value(text)} and
 * {@link #STRING}); {@link #of(Class)} makes the {@code Java} form from a class.
 *
 * <p>In {@link GateContext.Mode#TASK} values are read as a task reads them: an association, an inverse one, an
 * enumeration, a content or an image is a {@code String} (its bizId or code); a collection is {@link Fields} rows. So
 * {@link Beans} and {@code Value(enumeration)} are never produced in the task mode.
 */
public sealed interface GateType permits GateType.Value, GateType.Java, GateType.Beans, GateType.Fields,
											GateType.Statics, GateType.Untyped, GateType.Unknown, GateType.Null {
	/**
	 * A value the gate cannot type and treats strictly: a {@code stash} entry, a {@code user} attribute, an application
	 * prefix's value. It may only be compared with {@code null}, tested with {@code empty} or joined as text.
	 */
	@Nonnull GateType UNTYPED = new Untyped();

	/**
	 * A value the gate does not know and treats leniently: no rule refuses or warns about it. The result of a method
	 * full EL allows but the gate's lists do not (in the metadata mode), and {@code bean} with no document.
	 */
	@Nonnull GateType UNKNOWN = new Unknown();

	/** The type of {@code null}. */
	@Nonnull GateType NULL = new Null();

	/** A {@code Boolean}: a condition's target, a comparison's result. */
	@Nonnull GateType BOOLEAN = new Java(Boolean.class);

	/** A {@code String}. */
	@Nonnull GateType STRING = new Java(String.class);

	/** A {@code Long}: a whole-number literal, a count. */
	@Nonnull GateType LONG = new Java(Long.class);

	/**
	 * Returns the {@link Java} type of a class, a primitive as its wrapper.
	 *
	 * @param type the class
	 * @return the type
	 */
	static @Nonnull GateType of(@Nonnull Class<?> type) {
		return new Java(MethodType.methodType(type).wrap().returnType());
	}

	/**
	 * A value of a Skyve attribute type that is not a reference: text, numbers, decimals, booleans, enumerations,
	 * temporal types, content, images, geometry and the rest.
	 *
	 * @param type the attribute type; never {@code association}, {@code inverseOne}, {@code collection} or
	 * 			{@code inverseMany}, which are {@link Beans}
	 * @param enumeration the enumeration's metadata, with its values, when {@code type} is {@code enumeration}
	 */
	record Value(@Nonnull AttributeType type, @Nullable Enumeration enumeration) implements GateType {
		// a record
	}

	/**
	 * A value of a Java type that is no Skyve attribute type: a method's or function's result, such as a
	 * {@code LocalDate}, a {@code Double} measure of a geometry, or a {@code Long} count; or a literal's type.
	 *
	 * @param type the Java type, never a primitive (see {@link GateType#of(Class)})
	 */
	record Java(@Nonnull Class<?> type) implements GateType {
		// a record
	}

	/**
	 * A bean of a document, or a list of them (the data and metadata modes).
	 *
	 * @param document the document an attribute declares: values are typed by it, not by a subtype
	 * @param many {@code true} for a collection or an inverse many, {@code false} for an association or an inverse one
	 */
	record Beans(@Nonnull Document document, boolean many) implements GateType {
		// a record
	}

	/**
	 * The task mode's {@code bean}, or a task collection's rows: a map of fields by binding. A dotted binding
	 * (<code>contact.name</code>) is one key, read longest key first, as 3a's <code>bean['a.b']</code> rewrite reads it.
	 * A binding not among the fields is resolved by walking {@code document} with the task reading.
	 *
	 * @param fields the fields' types by binding, in a stable order (the current view's visible fields at run time;
	 * 			empty at validation)
	 * @param document the document the fields belong to, or {@code null} when there is none
	 * @param many {@code true} for a list of rows
	 */
	record Fields(@Nonnull Map<String, GateType> fields, @Nullable Document document, boolean many) implements GateType {
		/**
		 * Makes the fields unmodifiable, in their given order.
		 */
		public Fields {
			fields = Collections.unmodifiableMap(new LinkedHashMap<>(fields));
		}
	}

	/**
	 * A name that is no value: an enumeration's simple name (<code>Status</code> in <code>Status.open</code>) or a
	 * {@code Decimal} class (<code>Decimal2</code> in <code>Decimal2.ZERO</code>).
	 *
	 * @param name the name as written
	 * @param type the class, or {@code null} when it is not loaded (an enumeration while the domain is generated)
	 * @param enumeration the enumeration's metadata for an enumeration's name, or {@code null}
	 */
	record Statics(@Nonnull String name, @Nullable Class<?> type, @Nullable Enumeration enumeration) implements GateType {
		// a record
	}

	/**
	 * See {@link GateType#UNTYPED}.
	 */
	record Untyped() implements GateType {
		// a record
	}

	/**
	 * See {@link GateType#UNKNOWN}.
	 */
	record Unknown() implements GateType {
		// a record
	}

	/**
	 * See {@link GateType#NULL}.
	 */
	record Null() implements GateType {
		// a record
	}
}
