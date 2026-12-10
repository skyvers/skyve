package org.skyve.sail.engine;

import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

import org.skyve.impl.sail.execution.AutomationContext;
import org.skyve.impl.sail.execution.GenerateEditContext;
import org.skyve.impl.sail.execution.GenerateListContext;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * A SAIL context as {@link SailEngineExecutor} keeps it: a list, or an edit view that is a frame of an engine
 * conversation. The root edit view of a conversation is frame 0; each zoom (a data grid row, an association, a lookup's
 * Edit or New, or a list grid row that continues the conversation) pushes a context for the next frame of the same
 * conversation, and leaving the zoom pops it. A list grid row that opens a conversation of its own pushes a context for
 * the root frame of that conversation.
 *
 * <p>Threading: not thread-safe; one executor's thread uses it.
 */
public final class EngineContext extends AutomationContext<GenerateListContext, GenerateEditContext> {
	/** The conversation this context's edit view is a frame of, or {@code null} for a list or a view not yet opened. */
	private @Nullable Conversation conversation;
	/** The frame's depth in its conversation: 0 for the root, 1 for the first zoom, and so on. */
	private int depth;
	/** The filter and sort the list grid steps have put on each list this context's view shows, by the list's
	 * identifier (as {@code NavigateList.listGridIdentifier} names it); a list not here has neither. */
	private final Map<String, ListCriteria> lists = new HashMap<>();

	/**
	 * Creates a context with no view, for {@code ContextualExecutor.newContext} to fill.
	 */
	public EngineContext() {
		// filled in by newContext and the executor
	}

	/**
	 * Returns the conversation this context's edit view is a frame of.
	 *
	 * @return the conversation, or {@code null} for a list or a view not yet opened
	 */
	@Nullable Conversation getConversation() {
		return conversation;
	}

	/**
	 * Returns the frame's depth in its conversation.
	 *
	 * @return 0 for the root, 1 for the first zoom, and so on
	 */
	int getDepth() {
		return depth;
	}

	/**
	 * Makes this context a frame of a conversation.
	 *
	 * @param framed the conversation; never {@code null}
	 * @param frameDepth the frame's depth: 0 for the root
	 */
	void frame(@Nonnull Conversation framed, int frameDepth) {
		conversation = framed;
		depth = frameDepth;
	}

	/**
	 * Returns the filter and sort the list grid steps have put on a list this context's view shows.
	 *
	 * @param identifier the list's identifier, as {@code NavigateList.listGridIdentifier} names it; never {@code null}
	 * @return the criteria, {@link ListCriteria#NONE} for a list with neither; never {@code null}
	 */
	@Nonnull ListCriteria criteria(@Nonnull String identifier) {
		return lists.getOrDefault(identifier, ListCriteria.NONE);
	}

	/**
	 * Keeps the filter and sort of a list this context's view shows, for every later read of the list.
	 *
	 * @param identifier the list's identifier, as {@code NavigateList.listGridIdentifier} names it; never {@code null}
	 * @param criteria the criteria; never {@code null}
	 */
	void criteria(@Nonnull String identifier, @Nonnull ListCriteria criteria) {
		lists.put(identifier, criteria);
	}

	/**
	 * Does nothing: the engine builds the view itself, so there is nothing to generate for a list.
	 *
	 * @param listContext not used
	 */
	@Override
	public void generate(@Nonnull GenerateListContext listContext) {
		// the engine builds the view
	}

	/**
	 * Does nothing: the engine builds the view itself, so there is nothing to generate for an edit view.
	 *
	 * @param editContext not used
	 */
	@Override
	public void generate(@Nonnull GenerateEditContext editContext) {
		// the engine builds the view
	}

	/**
	 * An engine conversation as the executor follows it: the {@code c} to pass to the next call, and the latest
	 * observation the engine answered for it, which the frames of the conversation share.
	 *
	 * <p>Threading: not thread-safe.
	 */
	static final class Conversation {
		/** The conversation's {@code c}, from its latest answer. */
		private @Nonnull String c;
		/** The latest observation answered for the conversation, as an MCP client reads it. */
		private @Nonnull Map<String, Object> observation;

		/**
		 * Starts following a conversation from the observation that opened it.
		 *
		 * @param c the conversation's {@code c}; never {@code null}
		 * @param observation the observation; never {@code null}
		 */
		Conversation(@Nonnull String c, @Nonnull Map<String, Object> observation) {
			this.c = c;
			this.observation = observation;
		}

		/**
		 * Returns the {@code c} to pass to the next call.
		 *
		 * @return the conversation's {@code c}; never {@code null}
		 */
		@Nonnull String c() {
			return c;
		}

		/**
		 * Returns the latest observation answered for the conversation.
		 *
		 * @return the observation; never {@code null}
		 */
		@Nonnull Map<String, Object> observation() {
			return observation;
		}

		/**
		 * Keeps an observation the engine answered for the conversation, and its {@code c}.
		 *
		 * @param answeredC the conversation's {@code c} in the answer; never {@code null}
		 * @param latest the observation; never {@code null}
		 */
		void observed(@Nonnull String answeredC, @Nonnull Map<String, Object> latest) {
			c = answeredC;
			observation = latest;
		}
	}

	/**
	 * The filter and sort of a list, as the agent tools take them: each filtered column's terms, in the order the
	 * columns were first filtered (all of them must match, as a browser's column filters do), and the sort, which a
	 * browser's click on a column title makes that column's alone.
	 *
	 * <p>Threading: immutable.
	 *
	 * @param filters each filtered column's terms, by its binding; never {@code null}
	 * @param sort the sort term, or {@code null} for the list's own order
	 */
	record ListCriteria(@Nonnull Map<String, List<Map<String, Object>>> filters, @Nullable Map<String, Object> sort) {
		/** A list with neither a filter nor a sort. */
		static final ListCriteria NONE = new ListCriteria(Map.of(), null);

		/**
		 * Makes the criteria, keeping the filters' order.
		 *
		 * @param filters each filtered column's terms, by its binding; never {@code null}
		 * @param sort the sort term, or {@code null}
		 */
		ListCriteria {
			filters = Collections.unmodifiableMap(new LinkedHashMap<>(filters));
		}

		/**
		 * Returns these criteria with a column's filter replaced, or cleared.
		 *
		 * @param column the column's binding; never {@code null}
		 * @param terms the column's terms, or {@code null} to clear its filter
		 * @return the new criteria; never {@code null}
		 */
		@Nonnull ListCriteria withFilter(@Nonnull String column, @Nullable List<Map<String, Object>> terms) {
			Map<String, List<Map<String, Object>>> result = new LinkedHashMap<>(filters);
			if (terms == null) {
				result.remove(column);
			}
			else {
				result.put(column, List.copyOf(terms));
			}
			return new ListCriteria(result, sort);
		}

		/**
		 * Returns these criteria with no filter, and the same sort.
		 *
		 * @return the new criteria; never {@code null}
		 */
		@Nonnull ListCriteria withoutFilters() {
			return new ListCriteria(Map.of(), sort);
		}

		/**
		 * Returns these criteria with another sort, and the same filters.
		 *
		 * @param term the sort term; never {@code null}
		 * @return the new criteria; never {@code null}
		 */
		@Nonnull ListCriteria withSort(@Nonnull Map<String, Object> term) {
			return new ListCriteria(filters, Map.copyOf(term));
		}

		/**
		 * Indicates whether the list is read as it lists itself: with no filter and no sort.
		 *
		 * @return {@code true} for neither a filter nor a sort
		 */
		boolean isEmpty() {
			return filters.isEmpty() && (sort == null);
		}

		/**
		 * Returns every column's filter terms, as the tools' {@code filter} argument takes them.
		 *
		 * @return a new list; never {@code null}
		 */
		@Nonnull List<Map<String, Object>> filterTerms() {
			List<Map<String, Object>> result = new ArrayList<>();
			for (List<Map<String, Object>> terms : filters.values()) {
				result.addAll(terms);
			}
			return result;
		}
	}
}
