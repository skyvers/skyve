/**
 * The draft builder (3c): turns the steps of a session or a script into a task draft, the XML of a task the agent and
 * the person refine before it is saved, with the decisions left to them and the steps it could not carry.
 *
 * <p>Two sources feed it. The session log ({@code AgentSessionLog}) gives the calls an agent made through the gate,
 * for {@code draftTask}; the SAIL converter in {@code skyve-sail} ({@code org.skyve.sail.engine}) gives the calls its
 * static mapper derives from a script's steps, without running them. Both hand the builder {@link
 * org.skyve.impl.web.service.agent.draft.DraftStep}s and get back a {@link org.skyve.impl.web.service.agent.draft.TaskDraft}.
 *
 * <ul>
 *   <li>{@code DraftStep}, {@code DraftCall}, {@code DraftUnresolved}: what a draft is made from;</li>
 *   <li>{@code TaskDraft}, {@code DraftDecision}: what the builder gives back;</li>
 *   <li>{@code TaskDraftBuilder}: the builder.</li>
 * </ul>
 */
package org.skyve.impl.web.service.agent.draft;
