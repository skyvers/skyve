package org.skyve.impl.web.service.agent.draft;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

import org.skyve.impl.metadata.task.TaskWhereOperator;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * One drafted statement before the draft's inputs are named: its element, its fixed attributes, the values it takes
 * ({@link DraftSlot}s, by the attribute they fill), a list {@code find}'s {@code where} terms, a {@code forEach}'s body,
 * and the steps it came from.
 *
 * <p>Threading: made and changed by one build only.
 */
final class DraftOp {
	/** The statement {@value}. */
	static final String NEW = "new";
	/** The statement {@value}. */
	static final String OPEN = "open";
	/** The statement {@value}. */
	static final String SET = "set";
	/** The statement {@value}. */
	static final String GET = "get";
	/** The statement {@value}. */
	static final String FIND = "find";
	/** The statement {@value}. */
	static final String ADD = "add";
	/** The statement {@value}. */
	static final String ZOOM_IN = "zoomIn";
	/** The statement {@value}. */
	static final String ZOOM_OUT = "zoomOut";
	/** The statement {@value}. */
	static final String REMOVE = "remove";
	/** The statement {@value}. */
	static final String SELECT = "select";
	/** The statement {@value}. */
	static final String ACTION = "action";
	/** The statement {@value}. */
	static final String SAVE = "save";
	/** The statement {@value}. */
	static final String OK = "ok";
	/** The statement {@value}. */
	static final String CANCEL = "cancel";
	/** The statement {@value}. */
	static final String DELETE = "delete";
	/** The statement {@value}. */
	static final String CALL_STATEMENT = "call";
	/** The statement {@value}. */
	static final String FOR_EACH = "forEach";
	/** The statement {@value}. */
	static final String UNRESOLVED = "unresolved";

	/** The attribute {@value}. */
	static final String BINDING = "binding";
	/** The attribute {@value}. */
	static final String MODULE_ATTRIBUTE = "module";
	/** The attribute {@value}. */
	static final String DOCUMENT_ATTRIBUTE = "document";
	/** The attribute {@value}. */
	static final String QUERY = "query";
	/** The attribute {@value}. */
	static final String VARIABLE = "variable";
	/** The attribute {@value}. */
	static final String GRID = "grid";
	/** The attribute {@value}. */
	static final String ROW = "row";
	/** The attribute {@value}. */
	static final String NAME = "name";
	/** The attribute {@value}. */
	static final String TASK = "task";
	/** The attribute {@value}. */
	static final String EXPRESSION = "expression";
	/** The attribute {@value}. */
	static final String SEARCH = "search";
	/** The attribute {@value}. */
	static final String BIZ_ID = "bizId";
	/** The attribute {@value}. */
	static final String STEP = "step";
	/** The attribute {@value}. */
	static final String REASON = "reason";
	/** The prefix of a {@code call}'s {@code with} slot, before the callee's input's name. */
	static final String WITH = "with:";

	/**
	 * A list {@code find}'s term.
	 *
	 * @param column the column; never {@code null}
	 * @param op the operator; never {@code null}
	 * @param value the value, or {@code null} for {@code null} and {@code notNull}
	 */
	record Where(@Nonnull String column, @Nonnull TaskWhereOperator op, @Nullable DraftSlot value) {
	}

	/** The statement's element. */
	final @Nonnull String kind;
	/** The sequence of the step it came from. */
	final int call;
	/** The module of the document the statement acts on (its frame's), or {@code null}. */
	final @Nullable String module;
	/** The document the statement acts on (its frame's), or {@code null}. */
	final @Nullable String document;
	/** The conversation the step acted in, or {@code null}. */
	final @Nullable String conversation;
	/** The fixed attributes, by name, in the order written. */
	final @Nonnull Map<String, String> attributes = new LinkedHashMap<>();
	/** The values, by the attribute they fill. */
	final @Nonnull Map<String, DraftSlot> slots = new LinkedHashMap<>();
	/** A list {@code find}'s terms. */
	final @Nonnull List<Where> wheres = new ArrayList<>();
	/** A {@code forEach}'s body. */
	final @Nonnull List<DraftOp> body = new ArrayList<>();
	/** The steps it came from, by sequence (more than one for a folded {@code forEach}). */
	final @Nonnull List<Integer> calls = new ArrayList<>();

	/**
	 * Creates a statement.
	 *
	 * @param kind its element; never {@code null}
	 * @param call the sequence of the step it came from
	 * @param module its frame's module, or {@code null}
	 * @param document its frame's document, or {@code null}
	 * @param conversation the step's conversation, or {@code null}
	 */
	DraftOp(@Nonnull String kind, int call, @Nullable String module, @Nullable String document, @Nullable String conversation) {
		this.kind = kind;
		this.call = call;
		this.module = module;
		this.document = document;
		this.conversation = conversation;
		calls.add(Integer.valueOf(call));
	}

	/**
	 * Sets a fixed attribute.
	 *
	 * @param name the attribute; never {@code null}
	 * @param value its value, or {@code null} to leave it out
	 * @return this; never {@code null}
	 */
	@Nonnull DraftOp attribute(@Nonnull String name, @Nullable String value) {
		if (value != null) {
			attributes.put(name, value);
		}
		return this;
	}

	/**
	 * Sets a value.
	 *
	 * @param name the attribute it fills; never {@code null}
	 * @param slot the value; never {@code null}
	 * @return this; never {@code null}
	 */
	@Nonnull DraftOp slot(@Nonnull String name, @Nonnull DraftSlot slot) {
		slots.put(name, slot);
		return this;
	}

	/**
	 * Indicates whether the statement commits: as the runner reads it, a {@code save}, {@code ok}, {@code delete} or
	 * {@code action}, or a {@code call} of a task that may.
	 *
	 * @return {@code true} if it does
	 */
	boolean commits() {
		return SAVE.equals(kind) || OK.equals(kind) || DELETE.equals(kind) || ACTION.equals(kind) || CALL_STATEMENT.equals(kind);
	}
}
