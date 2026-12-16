package org.skyve.impl.web.service.agent.draft;

/**
 * One step a task draft is made from, in the order of the session or script: an engine call ({@link DraftCall}), or a
 * step that could not become one ({@link DraftUnresolved}), which the draft keeps as an {@code <unresolved>} element.
 *
 * <p>Threading: implementations are immutable records.
 */
public sealed interface DraftStep permits DraftCall, DraftUnresolved {
	/**
	 * Returns the step's place in its session or script.
	 *
	 * @return the sequence number, from 1, increasing in the order the steps were made
	 */
	int sequence();
}
