package org.skyve.sail.engine;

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
}
