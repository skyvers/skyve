package org.skyve.impl.web.service.agent;

import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

import org.skyve.impl.metadata.repository.task.TaskJava;
import org.skyve.impl.web.service.agent.TaskFailures.CallRefusedException;
import org.skyve.impl.web.service.agent.TaskFailures.LimitReachedException;
import org.skyve.impl.web.service.agent.TaskFailures.StepFailedException;
import org.skyve.impl.web.service.agent.TaskInterpreter.Frame;
import org.skyve.metadata.task.TaskContext;
import org.skyve.metadata.task.TaskImplementation;
import org.skyve.metadata.task.TaskStepException;
import org.skyve.metadata.user.User;
import org.skyve.util.OWASP;
import org.skyve.util.logging.SkyveLoggerFactory;
import org.slf4j.Logger;

import jakarta.annotation.Nonnull;

/**
 * Runs a Java task ({@code <java className>}): an instance of its class, made with its no-argument constructor from
 * the thread's context class loader, given the task's decoded inputs and a {@link TaskContext} whose every call is one
 * engine call of the run, as the run's principal, through the view guard and within the budget. A Java task runs to
 * its end in one exchange: a hold or a question its call meets is refused to it, as any refusal is, by a
 * {@link TaskStepException}, and the run fails {@value DefaultTaskRunner#TASK_FAILED}, as no scan can show the person
 * what a Java task will reach.
 *
 * <p>The context refuses {@value AgentToolNames#RUN_TASK}, {@value #END_TASK}, {@value #DRAFT_TASK},
 * {@value AgentToolNames#ANSWER} and the catalogue tools {@value AgentToolNames#SEARCH_TASKS} and
 * {@value AgentToolNames#DESCRIBE_TASK}, so that a Java task cannot run a task, answer for a person, or read the
 * catalogue around its own contract.
 *
 * <p>Threading: one per run, on the run's thread.
 */
final class JavaTasks {
	/** The tool {@value}, reserved for ending a task that waits, which a Java task may not call. */
	static final String END_TASK = "endTask";
	/** The tool {@value}, reserved for drafting a task, which a Java task may not call. */
	static final String DRAFT_TASK = "draftTask";
	/** The tools a Java task may not call. */
	static final Set<String> REFUSED = Set.of(AgentToolNames.RUN_TASK,
												END_TASK,
												DRAFT_TASK,
												AgentToolNames.ANSWER,
												AgentToolNames.SEARCH_TASKS,
												AgentToolNames.DESCRIBE_TASK);

	/** The logger. */
	private static final Logger LOGGER = SkyveLoggerFactory.getLogger(JavaTasks.class);

	/** The run's caller. */
	private final @Nonnull TaskCaller caller;
	/** The user the run acts for. */
	private final @Nonnull User user;

	/**
	 * Creates the runner of a run's Java tasks.
	 *
	 * @param caller the run's caller; never {@code null}
	 * @param user the user the run acts for; never {@code null}
	 */
	JavaTasks(@Nonnull TaskCaller caller, @Nonnull User user) {
		this.caller = caller;
		this.user = user;
	}

	/**
	 * Runs a task level's Java class, and keeps the outputs it answers as the level's variables.
	 *
	 * @param level the task level, whose task has a Java class; never {@code null}
	 * @param path the path of its body, for a failure; never {@code null}
	 * @throws StepFailedException for a class that cannot be made, a {@link TaskStepException} it throws (a refused
	 * 			call, or its own), or any other exception it throws ({@value DefaultTaskRunner#EXCEPTION_CODE})
	 * @throws LimitReachedException for a limit of the budget its calls reached, whether or not the task caught it, and
	 * 			whatever it threw after
	 */
	void run(@Nonnull Frame level, @Nonnull String path) {
		TaskJava java = Objects.requireNonNull(level.entryTask().getJava(), "The task has neither steps nor a Java class");
		String className = java.getClassName();
		TaskImplementation implementation = instantiate(className, path);
		try {
			Map<String, Object> outputs = implementation.run(new Context(), Collections.unmodifiableMap(new LinkedHashMap<>(level.getVariables())));
			// a limit the task's calls reached ends the run, even when the task caught it
			caller.checkReached();
			level.putAll(Objects.requireNonNull(outputs, "The Java task answered no outputs"));
		}
		catch (LimitReachedException e) {
			throw e;
		}
		catch (TaskStepException e) {
			// a limit the task caught, then threw past, still ends the run as the limit
			caller.checkReached();
			throw new StepFailedException(e.getCode(), e.getMessage(), e.getDetail(), path, TaskInterpreter.JAVA);
		}
		catch (RuntimeException e) {
			caller.checkReached();
			LOGGER.warn("Agent task run {} Java task {} failed", OWASP.sanitiseLog(caller.getPrincipal().taskRun()), className, e);
			throw new StepFailedException(DefaultTaskRunner.EXCEPTION_CODE,
											"The Java task failed with " + e.getClass().getName(),
											null,
											path,
											TaskInterpreter.JAVA);
		}
	}

	/**
	 * Makes an instance of a Java task's class.
	 *
	 * @param className the class's name; never {@code null}
	 * @param path the path of the task's body, for a failure; never {@code null}
	 * @return the instance; never {@code null}
	 * @throws StepFailedException {@value DefaultTaskRunner#EXCEPTION_CODE} if the class is not a
	 * 			{@link TaskImplementation} that can be made
	 */
	private static @Nonnull TaskImplementation instantiate(@Nonnull String className, @Nonnull String path) {
		try {
			// not initialised until it is known to be a task
			Class<? extends TaskImplementation> type = Class.forName(className, false, Thread.currentThread().getContextClassLoader())
																.asSubclass(TaskImplementation.class);
			return type.getDeclaredConstructor().newInstance();
		}
		catch (ReflectiveOperationException | ClassCastException | LinkageError e) {
			LOGGER.warn("Agent task Java class {} cannot be made", className, e);
			throw new StepFailedException(DefaultTaskRunner.EXCEPTION_CODE,
											"The Java task's class " + className + " cannot be made",
											null,
											path,
											TaskInterpreter.JAVA);
		}
	}

	/**
	 * The context a Java task calls the engine through.
	 */
	private final class Context implements TaskContext {
		/**
		 * {@inheritDoc}
		 *
		 * @implNote One engine call of the run, counted against its budget; its arguments make a JSON round trip first.
		 * 			A conversation the call opens is followed, and cancelled at the run's end if still open.
		 */
		@Override
		public @Nonnull Map<String, Object> call(@Nonnull String tool, @Nonnull Map<String, Object> arguments) {
			if (REFUSED.contains(tool)) {
				throw new TaskStepException(AgentRefusal.UNSUPPORTED, "A Java task cannot call " + tool, null);
			}
			try {
				return caller.call(tool, arguments);
			}
			catch (CallRefusedException e) {
				throw new TaskStepException(e.getCode(), Objects.requireNonNull(e.getMessage()), e.getDetail());
			}
		}

		@Override
		public @Nonnull User getUser() {
			return user;
		}
	}
}
