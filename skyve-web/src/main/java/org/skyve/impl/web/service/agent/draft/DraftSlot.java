package org.skyve.impl.web.service.agent.draft;

import java.util.ArrayList;
import java.util.List;

import org.skyve.impl.metadata.repository.task.TaskInputType;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * A value in a drafted statement before the draft's inputs are named: a candidate input (bound to an attribute, or
 * typed), a fixed expression (a variable the draft defines, or the saver's own identity), a column of a collection
 * input inside a {@code forEach}, or that collection input itself.
 *
 * <p>Threading: made and changed by one build only.
 */
final class DraftSlot {
	/**
	 * What a slot is.
	 */
	enum Kind {
		/** A candidate input, which the writer names. */
		INPUT,
		/** A fixed expression, written as it is. */
		FIXED,
		/** A column of a collection input, read through the {@code forEach}'s variable. */
		COLUMN,
		/** A collection input, over which a {@code forEach} runs. */
		COLLECTION
	}

	/** What the slot is. */
	final @Nonnull Kind kind;
	/** The name the writer starts from for an input, or the fixed expression. */
	final @Nonnull String name;
	/** The module of the attribute a bound input sets, or {@code null}. */
	final @Nullable String module;
	/** The document of the attribute a bound input sets, or {@code null}. */
	final @Nullable String document;
	/** The attribute a bound input sets, or {@code null} for a typed input. */
	final @Nullable String attribute;
	/** The type of a typed input, or {@code null} for a bound one. */
	final @Nullable TaskInputType type;
	/** The value the session gave the input, encoded as the tools send it, or {@code null}. */
	final @Nullable Object value;
	/** Whether the value is of a {@code personal} or stricter attribute, so never a constant or shown. */
	final boolean personal;
	/** A column's collection, or {@code null}. */
	@Nullable DraftSlot collection;
	/** A column's input inside its collection, or {@code null}. */
	@Nullable DraftSlot column;
	/** A collection's columns, in order. */
	final @Nonnull List<DraftSlot> columns = new ArrayList<>();
	/** A collection's items, each the values of its columns in order. */
	final @Nonnull List<List<Object>> items = new ArrayList<>();
	/** A collection's {@code forEach} variable, or {@code null}. */
	@Nullable String variable;

	/**
	 * Creates a slot.
	 *
	 * @param kind what it is; never {@code null}
	 * @param name the input's starting name, or the fixed expression; never {@code null}
	 * @param module the bound attribute's module, or {@code null}
	 * @param document the bound attribute's document, or {@code null}
	 * @param attribute the bound attribute, or {@code null}
	 * @param type a typed input's type, or {@code null}
	 * @param value the session's value, or {@code null}
	 * @param personal whether the value is {@code personal} or stricter
	 */
	@SuppressWarnings("java:S107") // one input's parts
	private DraftSlot(@Nonnull Kind kind,
						@Nonnull String name,
						@Nullable String module,
						@Nullable String document,
						@Nullable String attribute,
						@Nullable TaskInputType type,
						@Nullable Object value,
						boolean personal) {
		this.kind = kind;
		this.name = name;
		this.module = module;
		this.document = document;
		this.attribute = attribute;
		this.type = type;
		this.value = value;
		this.personal = personal;
	}

	/**
	 * Makes a candidate input bound to an attribute.
	 *
	 * @param module the attribute's module; never {@code null}
	 * @param document the attribute's document; never {@code null}
	 * @param attribute the attribute; never {@code null}
	 * @param value the session's value, or {@code null}
	 * @param personal whether the attribute is {@code personal} or stricter
	 * @return the slot; never {@code null}
	 */
	static @Nonnull DraftSlot bound(@Nonnull String module,
									@Nonnull String document,
									@Nonnull String attribute,
									@Nullable Object value,
									boolean personal) {
		return new DraftSlot(Kind.INPUT, attribute, module, document, attribute, null, value, personal);
	}

	/**
	 * Makes a candidate input of a type.
	 *
	 * @param name the name to start from; never {@code null}
	 * @param type the type; never {@code null}
	 * @param value the session's value, or {@code null}
	 * @param personal whether the value is {@code personal} or stricter
	 * @return the slot; never {@code null}
	 */
	static @Nonnull DraftSlot typed(@Nonnull String name, @Nonnull TaskInputType type, @Nullable Object value, boolean personal) {
		return new DraftSlot(Kind.INPUT, name, null, null, null, type, value, personal);
	}

	/**
	 * Makes a fixed expression.
	 *
	 * @param expression the expression, such as <code>{el:categoryId}</code> or <code>{USERID}</code>; never {@code null}
	 * @return the slot; never {@code null}
	 */
	static @Nonnull DraftSlot fixed(@Nonnull String expression) {
		return new DraftSlot(Kind.FIXED, expression, null, null, null, null, null, false);
	}

	/**
	 * Makes a collection input bound to a collection attribute, with no columns or items yet.
	 *
	 * @param module the attribute's module; never {@code null}
	 * @param document the attribute's document; never {@code null}
	 * @param attribute the collection attribute; never {@code null}
	 * @param variable the {@code forEach}'s variable; never {@code null}
	 * @return the slot; never {@code null}
	 */
	static @Nonnull DraftSlot newCollection(@Nonnull String module, @Nonnull String document, @Nonnull String attribute, @Nonnull String variable) {
		DraftSlot result = new DraftSlot(Kind.COLLECTION, attribute, module, document, attribute, null, null, false);
		result.variable = variable;
		return result;
	}

	/**
	 * Makes a column of a collection input, read in its {@code forEach}.
	 *
	 * @param collection the collection; never {@code null}
	 * @param column the column's input, one of the collection's columns; never {@code null}
	 * @return the slot; never {@code null}
	 */
	static @Nonnull DraftSlot newColumn(@Nonnull DraftSlot collection, @Nonnull DraftSlot column) {
		DraftSlot result = new DraftSlot(Kind.COLUMN, column.name, null, null, null, null, null, column.personal);
		result.collection = collection;
		result.column = column;
		return result;
	}

	/**
	 * Returns the slot's shape, for comparing groups of statements: its kind and what it is bound to or fixed to,
	 * never its value.
	 *
	 * @return the shape; never {@code null}
	 */
	@Nonnull String shape() {
		if (kind == Kind.FIXED) {
			return "fixed:" + name;
		}
		return kind + ":" + module + '.' + document + '.' + attribute + ':' + type;
	}
}
