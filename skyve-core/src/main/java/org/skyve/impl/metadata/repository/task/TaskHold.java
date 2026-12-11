package org.skyve.impl.metadata.repository.task;

import jakarta.annotation.Nonnull;

/**
 * Something a task's steps can reach that a person must confirm when an agent runs it (decisions 69 and 78): a
 * {@code human}-policy action, reached by an {@code <action>} or by a widget's server handler, or a delete.
 *
 * <p>Threading: immutable.
 *
 * @param kind what is held; never {@code null}
 * @param name what it is: an action as {@code <module>.<document>.<action>}, or a deleted document as
 * 			{@code <module>.<document>}; never {@code null}
 */
public record TaskHold(@Nonnull Kind kind, @Nonnull String name) {
	/**
	 * What a hold is held for.
	 *
	 * <p>Threading: immutable.
	 */
	@SuppressWarnings("java:S115") // the constants are the words of describeTask's answer
	public enum Kind {
		/** An action whose agent policy is {@code human}. */
		action,
		/** A delete of a record. */
		delete
	}
}
