package org.skyve.impl.bind;

import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

import org.skyve.impl.bind.gate.ExpressionGate;
import org.skyve.impl.bind.gate.GateContext;
import org.skyve.impl.bind.gate.GateLimits;
import org.skyve.impl.bind.gate.GateResult;
import org.skyve.impl.bind.gate.GateType;
import org.skyve.impl.util.UtilImpl;
import org.skyve.metadata.controller.AllowedMethods;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.document.Document;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Remembers the EL gate's results, so that an expression checked again against the same context is a map lookup: a
 * Communication sent to thousands of contacts types its body once.
 *
 * <p>A result is kept by the expression's text and its context: the mode, the customer's name, the document by
 * identity, the names with their types, and the target; and by the version of the methods the application allows
 * ({@link AllowedMethods#version()}), so that a method allowed later is seen. The most recently used
 * {@value #MAX_ENTRIES} results are kept, and the least recently used is dropped when another is added. A metadata
 * change cannot give a stale result: outside dev mode metadata does not change once loaded, and a document that is
 * loaded again is a new object, so a new key; the results of the old one are dropped as they become the least recently
 * used. In dev mode, where metadata reloads, nothing is kept. Nor is a text longer than the gate allows
 * ({@value #MAX_TEXT_LENGTH} characters), which the gate refuses at once, so that the cache holds no more than
 * {@value #MAX_ENTRIES} texts of at most that length.
 *
 * <p>Threading: thread-safe; lookups and additions synchronise on the results. Two threads that miss together both
 * check the expression, and the second result replaces the first, which is equal.
 */
final class CachedExpressionGate implements ExpressionGate {
	/** The most results kept. */
	static final int MAX_ENTRIES = 4096;
	/** The most characters of a text whose result is kept: the gate's own limit, beyond which it refuses the text. */
	static final int MAX_TEXT_LENGTH = GateLimits.MAX_LENGTH;

	/**
	 * What a result is kept by. The document is compared by identity, as documents do not override {@code equals}.
	 *
	 * @param text the expression's text
	 * @param mode the context's mode
	 * @param customerName the context's customer's name, or {@code null} when it has none
	 * @param document the context's document, or {@code null}
	 * @param names the context's names with their types
	 * @param target the context's target, or {@code null}
	 * @param allowedMethods the version of the methods the application allows ({@link AllowedMethods#version()}), which
	 * 			the gate allows calls by
	 */
	private record Key(@Nonnull String text,
						@Nonnull GateContext.Mode mode,
						@Nullable String customerName,
						@Nullable Document document,
						@Nonnull Map<String, GateType> names,
						@Nullable GateType target,
						int allowedMethods) {
		// equals and hashCode compare every component, and the document by identity
	}

	private final ExpressionGate gate;
	private final Map<Key, GateResult> results = new LinkedHashMap<>(64, 0.75f, true) {
		private static final long serialVersionUID = 1L;

		@Override
		protected boolean removeEldestEntry(Map.Entry<Key, GateResult> eldest) {
			return size() > MAX_ENTRIES;
		}
	};

	/**
	 * Creates the cache in front of a gate.
	 *
	 * @param gate the gate whose results are kept
	 */
	CachedExpressionGate(@Nonnull ExpressionGate gate) {
		this.gate = gate;
	}

	/**
	 * Returns the result kept for the text and context, checking the expression with the gate when there is none, and
	 * keeping its result outside dev mode when the text is no longer than {@value #MAX_TEXT_LENGTH} characters.
	 */
	@Override
	public @Nonnull GateResult check(@Nonnull String text, @Nonnull GateContext context) {
		if (UtilImpl.DEV_MODE || (text.length() > MAX_TEXT_LENGTH)) {
			return gate.check(text, context);
		}
		Customer customer = context.customer();
		Key key = new Key(text, context.mode(), (customer == null) ? null : customer.getName(), context.document(), context.names(), context.target(),
							AllowedMethods.version());
		GateResult result;
		synchronized (results) {
			result = results.get(key);
		}
		if (result == null) {
			result = gate.check(text, context);
			synchronized (results) {
				results.put(key, result);
			}
		}
		return result;
	}

	/**
	 * Delegates to the gate; nothing is kept.
	 */
	@Override
	public @Nonnull List<String> members(@Nonnull GateType receiver, @Nonnull GateContext context) {
		return gate.members(receiver, context);
	}

	/**
	 * Delegates to the gate.
	 */
	@Override
	public @Nonnull Set<String> functions() {
		return gate.functions();
	}
}
