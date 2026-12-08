package org.skyve.impl.agent;

import org.skyve.agent.AgentService;

import jakarta.annotation.Nonnull;

/**
 * A singleton for the {@link AgentService} implementation that {@link org.skyve.EXT#getAgentService()} returns. The
 * implementation is Skyve's web module's, which installs it at startup.
 * NB This doesn't need to be thread safe as it is set at startup only.
 *
 * <p>Tests can install an implementation with {@link #set(AgentService)}. Such tests must not run in parallel threads
 * in the same JVM.
 */
public class AgentServiceStaticSingleton {
	/** The installed implementation; {@code null} until startup sets it. */
	private static AgentService instance;

	/**
	 * Disallows instantiation.
	 */
	private AgentServiceStaticSingleton() {
		// nothing to see here
	}

	/**
	 * Returns the installed implementation.
	 *
	 * @return	The implementation; never {@code null}.
	 * @throws IllegalStateException	if no implementation has been set at startup.
	 */
	public static @Nonnull AgentService get() {
		if (instance == null) {
			throw new IllegalStateException("The agent service has not been initialised.");
		}
		return instance;
	}

	/**
	 * Installs an implementation.
	 *
	 * @param instance	The implementation to install.
	 */
	public static void set(@Nonnull AgentService instance) {
		AgentServiceStaticSingleton.instance = instance;
	}
}
