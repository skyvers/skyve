package org.skyve.agent;

import java.util.Map;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Runs an agent's task on the conversation engine as its caller, through the view guard: each statement is a call of
 * the agent service with the caller's principal, carrying the run in {@link AgentPrincipal#taskRun()} so that every
 * audit row of the run names it.
 *
 * <p>A run can wait, and is then kept in the runner's run store, node-local, under the caller's principal key, until
 * it is resumed, ended or expires ({@code taskEnded}): at an {@code <ask>} or a {@code <find>} with several candidates
 * ({@code questionPending} with an {@link AgentQuestion} whose id the runner issued), for a person's confirmation of the
 * run or of a hold met inside it ({@code humanConfirmationRequired} with an {@link AgentConfirmation} whose id the runner
 * issued), and at a preview ({@code status: "previewed"}, ended by {@link #end}). An id an inner call issued never
 * reaches the caller. The agent service sends the ids the runner issued to {@link #confirm} and {@link #answer}, and
 * {@code endTask} to {@link #end}.
 *
 * <p>Threading: thread-safe; a request marks the run busy in the run store while it works on the run, so that an
 * answer, a confirmation, an end and the run's expiry cannot race: a second request on a busy run is refused
 * {@code busy}, as a conversation's is.
 */
public interface TaskRunner {
	/**
	 * Runs a task for the caller.
	 *
	 * <p>Side effects: whatever the task's statements do, as the caller; earlier saves stay when a later step fails
	 * (decisions 21 and 28). A run that waits keeps its conversations open in the caller's principal key.
	 *
	 * @param principal the caller; never {@code null}
	 * @param task the task's key, such as {@code kitchensink.ClaimTask}; never {@code null}
	 * @param inputs the caller's inputs by name, as wire values; never {@code null}
	 * @return the run's outputs and saved records ({@code status: "done"}), its preview ({@code status: "previewed"}),
	 * 			a wait ({@code questionPending}, {@code humanConfirmationRequired}), or a refusal: {@code notFound} (an
	 * 			unknown task, or one the caller may not see), {@code taskInvalid}, {@code taskFailed},
	 * 			{@code taskExpression} or {@code taskLimit}; never {@code null}
	 */
	@Nonnull AgentAnswer run(@Nonnull AgentPrincipal principal,
							@Nonnull String task,
							@Nonnull Map<String, Object> inputs);

	/**
	 * Ends a run: commits a previewed one by running the rest of its statements from where it stopped, with whatever
	 * the caller changed in its conversations in between; or discards any run of the caller's that waits (at its
	 * preview, or for an answer or a person's confirmation, whose wait is withdrawn) by cancelling its conversations,
	 * the records it saved before staying saved.
	 *
	 * @param principal the caller, whose run it must be; never {@code null}
	 * @param run the run's id, as the run's answers give it; never {@code null}
	 * @param commit {@code true} to run the rest, {@code false} to discard
	 * @return as {@link #run}, {@code status: "discarded"} with the records saved, {@code badRequest} for a commit of a
	 * 			run that is not at its preview (it still waits), or {@code taskEnded} for a run that is unknown, not the
	 * 			caller's, expired, or one of whose conversations has ended; never {@code null}
	 */
	@Nonnull AgentAnswer end(@Nonnull AgentPrincipal principal, @Nonnull String run, boolean commit);

	/**
	 * Resumes a run that waited for a person's confirmation, the person having confirmed: the run's own confirmation
	 * (once per run) or a hold met inside it, passed on under the runner's id. Single use.
	 *
	 * @param principal the caller, whose run it must be; never {@code null}
	 * @param id the confirmation's id, as the runner issued it; never {@code null}
	 * @param tool the tool of the call the confirmation answers, as the refused call named it; never {@code null}
	 * @param arguments that call's arguments; never {@code null}
	 * @return as {@link #run}, or {@code confirmationExpired} for an id that is not the run's pending confirmation (or
	 * 			for another call), or once one of the run's conversations changed while it waited; never {@code null}
	 */
	@Nonnull AgentAnswer confirm(@Nonnull AgentPrincipal principal,
									@Nonnull String id,
									@Nonnull String tool,
									@Nonnull Map<String, Object> arguments);

	/**
	 * Resumes a run that waited at a question with the chosen option's code, at the statement after the question,
	 * never running an earlier statement again; or, with no code (the person declined), ends the run as a failure that
	 * its {@code onFailure} sees. Single use.
	 *
	 * @param principal the caller, whose run it must be; never {@code null}
	 * @param id the question's id, as the runner issued it; never {@code null}
	 * @param code the chosen option's code, or {@code null} for a decline
	 * @param tool the tool of the call the answer is for: {@code answer} for an agent's answer, or the refused call's
	 * 			tool for a person's; never {@code null}
	 * @param arguments that call's arguments; never {@code null}
	 * @return as {@link #run}; {@code badRequest} for a code that is not one of the question's options, the question
	 * 			still waiting; {@code confirmationExpired} for an id that is not the run's pending question; never
	 * 			{@code null}
	 */
	@Nonnull AgentAnswer answer(@Nonnull AgentPrincipal principal,
								@Nonnull String id,
								@Nullable String code,
								@Nonnull String tool,
								@Nonnull Map<String, Object> arguments);

	/**
	 * Indicates whether an id is one the runner issued to a principal key and still keeps: a run's pending question or
	 * confirmation, which the agent service sends to {@link #answer} or {@link #confirm} rather than to a conversation.
	 * It never uses the wait up; one that expires between this and the resuming call is refused there, as any expired
	 * wait is.
	 *
	 * @param principalKey the caller's principal key; never {@code null}
	 * @param id the id; never {@code null}
	 * @return {@code true} if the runner keeps it for that key
	 */
	boolean isRunWait(@Nonnull String principalKey, @Nonnull String id);
}
