package org.skyve.impl.agent;

import org.skyve.agent.TaskRunner;

import jakarta.annotation.Nonnull;

/**
 * A singleton for the {@link TaskRunner} implementation that {@link org.skyve.EXT#getTaskRunner()} returns. The
 * implementation is Skyve's web module's, which installs it at startup beside the agent service.
 * NB This doesn't need to be thread safe as it is set at startup only.
 *
 * <p>Tests can install an implementation with {@link #set(TaskRunner)}. Such tests must not run in parallel threads in
 * the same JVM.
 */
public class TaskRunnerStaticSingleton {
	/** The installed implementation; {@code null} until startup sets it. */
	private static TaskRunner instance;

	/**
	 * Disallows instantiation.
	 */
	private TaskRunnerStaticSingleton() {
	}

	/**
	 * Returns the installed implementation.
	 *
	 * @return	The implementation; never {@code null}.
	 * @throws IllegalStateException	if no implementation has been set at startup.
	 */
	public static @Nonnull TaskRunner get() {
		if (instance == null) {
			throw new IllegalStateException("The task runner has not been initialised.");
		}
		return instance;
	}

	/**
	 * Installs an implementation.
	 *
	 * @param instance	The implementation to install.
	 */
	public static void set(@Nonnull TaskRunner instance) {
		TaskRunnerStaticSingleton.instance = instance;
	}
}
