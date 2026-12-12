package org.skyve.impl.bind.gate;

import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.Map;

import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * What the gate checks an expression against.
 *
 * @param mode how the expression is checked
 * @param customer the customer whose metadata types the bindings, or {@code null} to check syntax and allowed forms
 * 			only; required in the task and metadata modes
 * @param document the document that types {@code bean} in the data and metadata modes, or {@code null}, when
 * 			{@code bean} is {@link GateType#UNKNOWN} and only syntax and allowed forms are checked
 * @param names the names the context defines beyond {@code bean} in the data and metadata modes, by name, with their
 * 			types: in the task mode {@code bean} (a {@link GateType.Fields}) and the task's inputs and variables, typed
 * 			by their declarations; empty in the other modes
 * @param target the type the result must have, or {@code null} for any: {@link GateType#BOOLEAN} for a condition,
 * 			the attribute's type for a task's {@code set} (the typer applies the task conversions)
 */
public record GateContext(@Nonnull Mode mode,
							@Nullable Customer customer,
							@Nullable Document document,
							@Nonnull Map<String, GateType> names,
							@Nullable GateType target) {
	/**
	 * How the gate checks an expression.
	 */
	public enum Mode {
		/** An agent task's expression: every rule, refusals are errors. */
		TASK,
		/** A user-entered {@code el} or {@code rtel} expression (data mode): every rule, refusals are errors. */
		DATA,
		/** A metadata expression: full EL stays, and only the wrong-answer rules are reported, as warnings. */
		METADATA
	}

	/**
	 * Copies the names into an unmodifiable map, in their given order, as {@code CachedExpressionGate} keeps results
	 * by them: a caller changing its map afterwards would otherwise change a key the cache holds.
	 */
	public GateContext {
		names = Collections.unmodifiableMap(new LinkedHashMap<>(names));
	}

	/**
	 * Creates the context of a user-entered expression.
	 *
	 * @param customer the customer, or {@code null} to check syntax and allowed forms only
	 * @param document the document that types {@code bean}, or {@code null}
	 * @param target the result's type, or {@code null} for any
	 * @return the context
	 */
	public static @Nonnull GateContext data(@Nullable Customer customer, @Nullable Document document, @Nullable GateType target) {
		return new GateContext(Mode.DATA, customer, document, Map.of(), target);
	}

	/**
	 * Creates the context of an agent task's expression.
	 *
	 * @param customer the customer
	 * @param names {@code bean} and the task's inputs and variables, typed
	 * @param target the result's type, or {@code null} for any
	 * @return the context
	 */
	public static @Nonnull GateContext task(@Nonnull Customer customer, @Nonnull Map<String, GateType> names, @Nullable GateType target) {
		return new GateContext(Mode.TASK, customer, null, names, target);
	}

	/**
	 * Creates the context of a metadata expression, checked for warnings.
	 *
	 * @param customer the customer
	 * @param document the document that types {@code bean}, or {@code null}
	 * @param target the result's type, or {@code null} for any
	 * @return the context
	 */
	public static @Nonnull GateContext metadata(@Nonnull Customer customer, @Nullable Document document, @Nullable GateType target) {
		return new GateContext(Mode.METADATA, customer, document, Map.of(), target);
	}
}
