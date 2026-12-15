package org.skyve.impl.web.service.agent;

import java.util.Map;

import org.skyve.agent.AgentAnswer;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * The ways a task run stops short, as the runner throws them between its interpreter, its caller and a Java task's
 * context, and answers them: a refused engine call, a call that waits for a person or the agent, a step that failed,
 * an expression that failed, and a limit of the budget reached.
 *
 * <p>Threading: each exception is made and thrown on one thread.
 */
final class TaskFailures {
	/**
	 * Prevents instances: the class holds the exceptions only.
	 */
	private TaskFailures() {
		// holder
	}

	/**
	 * An engine call that answered a refusal, or that threw: its code, message and detail, before the runner knows
	 * which step made it.
	 */
	static final class CallRefusedException extends RuntimeException {
		/** The serialisation version of this class. */
		private static final long serialVersionUID = 2218069713522404731L;

		/** The refusal's code; {@value DefaultTaskRunner#EXCEPTION_CODE} for a call that threw. */
		private final @Nonnull String code;
		/** The refusal's detail, with no confirmation or question id, or {@code null} for none. */
		private final transient @Nullable Map<String, Object> detail;

		/**
		 * Creates the refusal of a call.
		 *
		 * @param code the refusal's code; never {@code null}
		 * @param message the refusal's message; never {@code null}
		 * @param detail the refusal's detail, with no id of a confirmation or question, or {@code null} for none
		 */
		CallRefusedException(@Nonnull String code, @Nonnull String message, @Nullable Map<String, Object> detail) {
			super(message, null, false, false);
			this.code = code;
			this.detail = detail;
		}

		/**
		 * Returns the refusal's code.
		 *
		 * @return the code; never {@code null}
		 */
		@Nonnull String getCode() {
			return code;
		}

		/**
		 * Returns the refusal's detail.
		 *
		 * @return the detail, or {@code null} for none
		 */
		@Nullable Map<String, Object> getDetail() {
			return detail;
		}
	}

	/**
	 * A statement's engine call that waits: held for the person's confirmation ({@value AgentAnswer#HUMAN_CONFIRMATION_REQUIRED},
	 * with the engine's confirmation) or asking a question of application code ({@value AgentAnswer#QUESTION_PENDING}, with the
	 * engine's question); with the call's tool and arguments, so that the run can wait under its own id and resume by
	 * confirming or answering the call in-process.
	 */
	static final class CallWaitsException extends RuntimeException {
		/** The serialisation version of this class. */
		private static final long serialVersionUID = -4806718839566170362L;

		/** The engine's answer, with its confirmation or question and the engine's id. */
		private final transient @Nonnull AgentAnswer answer;
		/** The tool of the call that waits. */
		private final @Nonnull String tool;
		/** The arguments of the call that waits, as the engine bound its confirmation or question to them. */
		private final transient @Nonnull Map<String, Object> wire;

		/**
		 * Creates the wait of a call.
		 *
		 * @param answer the engine's answer, with a confirmation or a question; never {@code null}
		 * @param tool the call's tool; never {@code null}
		 * @param wire the call's arguments, as it made them; never {@code null}
		 */
		CallWaitsException(@Nonnull AgentAnswer answer, @Nonnull String tool, @Nonnull Map<String, Object> wire) {
			super(answer.message(), null, false, false);
			this.answer = answer;
			this.tool = tool;
			this.wire = wire;
		}

		/**
		 * Returns the engine's answer.
		 *
		 * @return the answer, with its confirmation or question; never {@code null}
		 */
		@Nonnull AgentAnswer getAnswer() {
			return answer;
		}

		/**
		 * Returns the tool of the call that waits.
		 *
		 * @return the tool; never {@code null}
		 */
		@Nonnull String getTool() {
			return tool;
		}

		/**
		 * Returns the arguments of the call that waits, which its confirmation or answer must carry again.
		 *
		 * @return the arguments; never {@code null}
		 */
		@Nonnull Map<String, Object> getWire() {
			return wire;
		}

		/**
		 * Returns the wait as a refusal of the call, with no confirmation or question id, for where a run cannot wait:
		 * a Java task, or a task's {@code onFailure}.
		 *
		 * @return the refusal; never {@code null}
		 */
		@Nonnull CallRefusedException refused() {
			return new CallRefusedException(String.valueOf(answer.code()), String.valueOf(answer.message()), TaskCaller.withoutIds(answer.detail()));
		}
	}

	/**
	 * A step of a task that failed: a refused call, a {@code find} that did not find one record, a {@code call} that
	 * could not run its task, a {@code fail}, or a Java task's failure; answered {@value DefaultTaskRunner#TASK_FAILED}.
	 */
	static final class StepFailedException extends RuntimeException {
		/** The serialisation version of this class. */
		private static final long serialVersionUID = -3290358108838311734L;

		/** The inner code: the engine's refusal code, or the runner's own. */
		private final @Nonnull String code;
		/** The inner detail, or {@code null} for none. */
		private final transient @Nullable Map<String, Object> detail;
		/** The step's path in the task, such as {@code steps[2].then[0]}. */
		private final @Nonnull String step;
		/** The step's statement, as the task file names its element. */
		private final @Nonnull String statement;

		/**
		 * Creates a failure of a step.
		 *
		 * @param code the inner code; never {@code null}
		 * @param message the inner message; never {@code null}
		 * @param detail the inner detail, or {@code null} for none
		 * @param step the step's path; never {@code null}
		 * @param statement the step's statement; never {@code null}
		 */
		StepFailedException(@Nonnull String code,
							@Nonnull String message,
							@Nullable Map<String, Object> detail,
							@Nonnull String step,
							@Nonnull String statement) {
			super(message, null, false, false);
			this.code = code;
			this.detail = detail;
			this.step = step;
			this.statement = statement;
		}

		/**
		 * Returns the inner code.
		 *
		 * @return the code; never {@code null}
		 */
		@Nonnull String getCode() {
			return code;
		}

		/**
		 * Returns the inner detail.
		 *
		 * @return the detail, or {@code null} for none
		 */
		@Nullable Map<String, Object> getDetail() {
			return detail;
		}

		/**
		 * Returns the step's path.
		 *
		 * @return the path; never {@code null}
		 */
		@Nonnull String getStep() {
			return step;
		}

		/**
		 * Returns the step's statement.
		 *
		 * @return the statement's element name; never {@code null}
		 */
		@Nonnull String getStatement() {
			return statement;
		}
	}

	/**
	 * An expression that could not be evaluated, or whose value a step cannot use; answered
	 * {@value DefaultTaskRunner#TASK_EXPRESSION}.
	 */
	static final class ExpressionFailedException extends RuntimeException {
		/** The serialisation version of this class. */
		private static final long serialVersionUID = 4693005219734312877L;

		/** The step's path, or {@code null} until the interpreter knows it. */
		private final @Nullable String step;
		/** The step's statement, or {@code null} until the interpreter knows it. */
		private final @Nullable String statement;

		/**
		 * Creates the failure of an expression.
		 *
		 * @param message what failed, without the expression's value; never {@code null}
		 * @param step the step's path, or {@code null}
		 * @param statement the step's statement, or {@code null}
		 */
		ExpressionFailedException(@Nonnull String message, @Nullable String step, @Nullable String statement) {
			super(message, null, false, false);
			this.step = step;
			this.statement = statement;
		}

		/**
		 * Returns the step's path.
		 *
		 * @return the path, or {@code null}
		 */
		@Nullable String getStep() {
			return step;
		}

		/**
		 * Returns the step's statement.
		 *
		 * @return the statement, or {@code null}
		 */
		@Nullable String getStatement() {
			return statement;
		}
	}

	/**
	 * A limit of the run's budget reached; answered {@value DefaultTaskRunner#TASK_LIMIT}, with no {@code onFailure}.
	 */
	static final class LimitReachedException extends RuntimeException {
		/** The serialisation version of this class. */
		private static final long serialVersionUID = -6185707734025930514L;

		/** The setting's name under {@code agent.task}, such as {@code maxSteps}. */
		private final @Nonnull String limit;
		/** The setting's value. */
		private final int value;

		/**
		 * Creates a limit reached.
		 *
		 * @param limit the setting's name under {@code agent.task}; never {@code null}
		 * @param value the setting's value
		 * @param message what was over the limit; never {@code null}
		 */
		LimitReachedException(@Nonnull String limit, int value, @Nonnull String message) {
			super(message, null, false, false);
			this.limit = limit;
			this.value = value;
		}

		/**
		 * Returns the setting's name.
		 *
		 * @return the name under {@code agent.task}; never {@code null}
		 */
		@Nonnull String getLimit() {
			return limit;
		}

		/**
		 * Returns the setting's value.
		 *
		 * @return the value
		 */
		int getValue() {
			return value;
		}
	}

	/**
	 * A failure inside a task's {@code onFailure}, run for an earlier failure; answered
	 * {@value DefaultTaskRunner#TASK_FAILED} with both.
	 */
	static final class CleanupFailedException extends RuntimeException {
		/** The serialisation version of this class. */
		private static final long serialVersionUID = 7730842953104418236L;

		/** The failure {@code onFailure} ran for: a {@link StepFailedException} or {@link ExpressionFailedException}. */
		private final @Nonnull RuntimeException failure;
		/** The failure inside {@code onFailure}. */
		private final @Nonnull RuntimeException cleanup;

		/**
		 * Creates a failure inside {@code onFailure}.
		 *
		 * @param failure the failure it ran for; never {@code null}
		 * @param cleanup the failure inside it; never {@code null}
		 */
		CleanupFailedException(@Nonnull RuntimeException failure, @Nonnull RuntimeException cleanup) {
			super(failure.getMessage(), null, false, false);
			this.failure = failure;
			this.cleanup = cleanup;
		}

		/**
		 * Returns the failure {@code onFailure} ran for.
		 *
		 * @return the failure; never {@code null}
		 */
		@Nonnull RuntimeException getFailure() {
			return failure;
		}

		/**
		 * Returns the failure inside {@code onFailure}.
		 *
		 * @return the failure; never {@code null}
		 */
		@Nonnull RuntimeException getCleanup() {
			return cleanup;
		}
	}
}
