package org.skyve.sail.engine;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.TreeMap;

import org.skyve.impl.sail.execution.AutomationContext;
import org.skyve.impl.sail.execution.GenerateEditContext;
import org.skyve.impl.sail.execution.GenerateListContext;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * A SAIL context as the SAIL-to-task converter ({@link SailStepMapper}) follows it, without running anything: a list,
 * or an edit view that is a frame of a conversation the converter's calls open, as {@link EngineContext} is for
 * {@link SailEngineExecutor}. The converter knows no observation, so a frame keeps what a run would read from one and
 * the converter can know: whether its record is new (the engine shows a new record in its create view), whether the
 * converter made the record (so a grid of it holds only the rows the converter's calls added), and those rows.
 *
 * <p>Threading: not thread-safe; one converter's thread uses it.
 */
final class ConversionContext extends AutomationContext<GenerateListContext, GenerateEditContext> {
	/** The conversation this context's edit view is a frame of, or {@code null} for a list or a view not yet opened. */
	private @Nullable Conversation conversation;
	/** The frame's depth in its conversation: 0 for the root. */
	private int depth;
	/** Whether the frame's record has been created (saved); a new record is shown in its create view. */
	private boolean created = true;
	/** Whether the converter's calls made the frame's record, so that its grids hold only the rows they added. */
	private boolean made;
	/** The rows the converter's calls added to each grid of the frame's record, by the grid's binding, in order. */
	private Map<String, List<AddedRow>> rows = new HashMap<>();
	/** The row of a grid this frame was entered through, or {@code null} for a root or an association. */
	private @Nullable AddedRow enteredRow;
	/** The filter and sort the list steps put on each list this context's view shows, by the list's identifier. */
	private final Map<String, ListState> lists = new HashMap<>();
	/** Why the converter cannot follow the view this context shows, or {@code null} for one it follows. */
	private @Nullable String opaque;

	/**
	 * Creates a context with no view, for {@code ContextualExecutor.newContext} to fill.
	 */
	ConversionContext() {
		// filled in by newContext and the converter
	}

	/**
	 * Returns the conversation this context's edit view is a frame of.
	 *
	 * @return the conversation, or {@code null} for a list or a view the converter did not open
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
	 * Indicates whether the frame's record has been created.
	 *
	 * @return {@code false} for a new record, which the engine shows in its create view
	 */
	boolean isCreated() {
		return created;
	}

	/**
	 * Records that the frame's record was saved, so the engine shows it in its edit view from now on.
	 */
	void created() {
		created = true;
	}

	/**
	 * Indicates whether the converter's calls made the frame's record, so that its grids hold only the rows they added.
	 *
	 * @return {@code true} for a record a converted call made
	 */
	boolean isMade() {
		return made;
	}

	/**
	 * Makes this context a frame of a conversation.
	 *
	 * @param framed the conversation; never {@code null}
	 * @param frameDepth the frame's depth: 0 for the root
	 * @param isCreated {@code false} for a new record, not yet created
	 * @param isMade {@code true} for a record a converted call made, whose grids hold only the rows converted calls add
	 */
	void frame(@Nonnull Conversation framed, int frameDepth, boolean isCreated, boolean isMade) {
		conversation = framed;
		depth = frameDepth;
		created = isCreated;
		made = isMade;
	}

	/**
	 * Returns why the converter cannot follow the view this context shows: a browser-only step (a link, back, a refresh,
	 * a tree, map or calendar) left it showing a page the converter does not know.
	 *
	 * @return the reason, or {@code null} for a view the converter follows
	 */
	@Nullable String getOpaque() {
		return opaque;
	}

	/**
	 * Records that the converter cannot follow the view this context shows.
	 *
	 * @param reason why; never {@code null}
	 */
	void setOpaque(@Nonnull String reason) {
		opaque = reason;
	}

	/**
	 * Forgets a row the converter's calls added to a grid of the frame's record, as a remove of it does.
	 *
	 * @param row the row; never {@code null}
	 */
	void removeRow(@Nonnull AddedRow row) {
		for (List<AddedRow> added : rows.values()) {
			added.remove(row);
		}
	}

	/**
	 * Makes this context the view another context shows, as a pushed edit context of the same document is: the same
	 * frame, record and rows.
	 *
	 * @param showing the context that shows the view; never {@code null}
	 */
	void share(@Nonnull ConversionContext showing) {
		conversation = showing.conversation;
		depth = showing.depth;
		created = showing.created;
		made = showing.made;
		rows = showing.rows;
		enteredRow = showing.enteredRow;
	}

	/**
	 * Returns the rows the converter's calls added to a grid of the frame's record.
	 *
	 * @param binding the grid's binding; never {@code null}
	 * @return the rows, in the order they were added, which a caller may change; never {@code null}
	 */
	@Nonnull List<AddedRow> rows(@Nonnull String binding) {
		return rows.computeIfAbsent(binding, k -> new ArrayList<>());
	}

	/**
	 * Returns the row of a grid this frame was entered through.
	 *
	 * @return the row, or {@code null} for a root, an association, or a row the converter did not add
	 */
	@Nullable AddedRow getEnteredRow() {
		return enteredRow;
	}

	/**
	 * Records the row of a grid this frame was entered through.
	 *
	 * @param row the row, or {@code null} for one the converter did not add
	 */
	void setEnteredRow(@Nullable AddedRow row) {
		enteredRow = row;
	}

	/**
	 * Returns the filter and sort the list steps put on a list this context's view shows.
	 *
	 * @param identifier the list's identifier, as {@code NavigateList.listGridIdentifier} names it; never {@code null}
	 * @return the list's state, {@link ListState#NONE} for a list with neither; never {@code null}
	 */
	@Nonnull ListState list(@Nonnull String identifier) {
		return lists.getOrDefault(identifier, ListState.NONE);
	}

	/**
	 * Keeps the filter and sort of a list this context's view shows, for every later finder of the list.
	 *
	 * @param identifier the list's identifier; never {@code null}
	 * @param state the list's state; never {@code null}
	 */
	void list(@Nonnull String identifier, @Nonnull ListState state) {
		lists.put(identifier, state);
	}

	/**
	 * Does nothing: the converter generates nothing for a list.
	 *
	 * @param listContext not used
	 */
	@Override
	public void generate(@Nonnull GenerateListContext listContext) {
		// the converter generates nothing
	}

	/**
	 * Does nothing: the converter generates nothing for an edit view.
	 *
	 * @param editContext not used
	 */
	@Override
	public void generate(@Nonnull GenerateEditContext editContext) {
		// the converter generates nothing
	}

	/**
	 * A conversation the converter's calls act in: the label its calls carry as their {@code c}, which part of the
	 * script opened it, and, for one whose view the converter cannot follow, why.
	 *
	 * <p>Threading: not thread-safe.
	 */
	static final class Conversation {
		/** The label the conversation's calls carry, made up by the converter, such as {@code c1}. */
		private final @Nonnull String label;
		/** The part of the script (its index in the conversion) whose call opened the conversation. */
		private final int part;
		/** The place of the latest save in the conversation since a call changed a value, or {@code null}. */
		private @Nullable String saved;

		/**
		 * Starts following a conversation.
		 *
		 * @param label the label its calls carry; never {@code null}
		 * @param part the index of the part of the script that opened it
		 */
		Conversation(@Nonnull String label, int part) {
			this.label = label;
			this.part = part;
		}

		/**
		 * Returns the label the conversation's calls carry.
		 *
		 * @return the label; never {@code null}
		 */
		@Nonnull String label() {
			return label;
		}

		/**
		 * Returns the index of the part of the script that opened the conversation.
		 *
		 * @return the part's index, from 0
		 */
		int part() {
			return part;
		}

		/**
		 * Returns the place of the latest save in the conversation, if no call has changed a value since.
		 *
		 * @return the save's place, such as {@code step 7}, or {@code null}
		 */
		@Nullable String saved() {
			return saved;
		}

		/**
		 * Records a save, or a change after one.
		 *
		 * @param place the save's place, or {@code null} for a change since the latest save
		 */
		void saved(@Nullable String place) {
			saved = place;
		}
	}

	/**
	 * A row the converter's calls added to a grid: the answer that stands for its bizId in later calls (the
	 * {@code add}'s), and the text shown in its cells after the values set in them, by binding, which a later step may
	 * find the row by.
	 *
	 * <p>Threading: not thread-safe: the texts are filled in as the row's cells are set.
	 *
	 * @param answer the answer that stands for the row's bizId; never {@code null}
	 * @param texts the display text of each value set in the row, by binding; never {@code null}
	 */
	record AddedRow(@Nonnull SailStepMapper.Answer answer, @Nonnull Map<String, String> texts) {
		/**
		 * Indicates whether a value set in the row shows some text, as a grid row contains it.
		 *
		 * @param text the text; never {@code null}
		 * @return {@code true} if a value's display text contains it
		 */
		boolean contains(@Nonnull String text) {
			for (String value : texts.values()) {
				if (value.contains(text)) {
					return true;
				}
			}
			return false;
		}
	}

	/**
	 * The filter and sort the list steps put on a list, as the agent tools take them, the places of the steps whose
	 * filter or sort is in effect, and why a filter in effect cannot be typed without running.
	 *
	 * <p>Threading: immutable.
	 *
	 * @param criteria the filter and sort, as the executor keeps them; never {@code null}
	 * @param filters the place of the step whose filter on each column is in effect, by column; never {@code null}
	 * @param sort the place of the step whose sort is in effect, or {@code null} for none
	 * @param unknown why the filter on a column cannot be typed without running, by column; never {@code null}
	 */
	record ListState(@Nonnull EngineContext.ListCriteria criteria,
						@Nonnull Map<String, String> filters,
						@Nullable String sort,
						@Nonnull Map<String, String> unknown) {
		/** A list with neither a filter nor a sort. */
		static final ListState NONE = new ListState(EngineContext.ListCriteria.NONE, Map.of(), null, Map.of());

		/**
		 * Makes the state, copying the maps.
		 *
		 * @param criteria the filter and sort; never {@code null}
		 * @param filters the place of each filter step in effect, by column; never {@code null}
		 * @param sort the place of the sort step in effect, or {@code null}
		 * @param unknown why each untypable filter cannot be typed, by column; never {@code null}
		 */
		ListState {
			filters = Map.copyOf(filters);
			unknown = Map.copyOf(unknown);
		}

		/**
		 * Returns this state with a column's filter replaced, or cleared.
		 *
		 * @param column the column; never {@code null}
		 * @param terms the column's terms, or {@code null} to clear its filter
		 * @param place the place of the step; never {@code null}
		 * @param why why the filter cannot be typed without running, or {@code null} for a filter typed as the executor
		 * 			types it
		 * @return the new state; never {@code null}
		 */
		@Nonnull ListState withFilter(@Nonnull String column, @Nullable List<Map<String, Object>> terms, @Nonnull String place, @Nullable String why) {
			Map<String, String> nextFilters = new HashMap<>(filters);
			Map<String, String> nextUnknown = new HashMap<>(unknown);
			nextUnknown.remove(column);
			if ((terms == null) && (why == null)) {
				nextFilters.remove(column);
			}
			else {
				nextFilters.put(column, place);
				if (why != null) {
					nextUnknown.put(column, why);
				}
			}
			return new ListState(criteria.withFilter(column, terms), nextFilters, sort, nextUnknown);
		}

		/**
		 * Returns this state with no filter, and the same sort.
		 *
		 * @return the new state; never {@code null}
		 */
		@Nonnull ListState withoutFilters() {
			return new ListState(criteria.withoutFilters(), Map.of(), sort, Map.of());
		}

		/**
		 * Returns this state with another sort, and the same filters.
		 *
		 * @param term the sort term, as the tools take it; never {@code null}
		 * @param place the place of the step; never {@code null}
		 * @return the new state; never {@code null}
		 */
		@Nonnull ListState withSort(@Nonnull Map<String, Object> term, @Nonnull String place) {
			return new ListState(criteria.withSort(term), filters, place, unknown);
		}

		/**
		 * Returns the places of the steps whose filter or sort is in effect.
		 *
		 * @return the places; never {@code null}
		 */
		@Nonnull List<String> places() {
			List<String> result = new ArrayList<>(filters.values());
			if (sort != null) {
				result.add(sort);
			}
			return result;
		}

		/**
		 * Returns why a filter in effect cannot be typed without running.
		 *
		 * @return the first reason, by column name, or {@code null} if every filter in effect is typed
		 */
		@Nullable String why() {
			return unknown.isEmpty() ? null : new TreeMap<>(unknown).firstEntry().getValue();
		}
	}
}
