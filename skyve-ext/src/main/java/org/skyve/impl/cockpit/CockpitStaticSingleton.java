package org.skyve.impl.cockpit;

import org.skyve.cockpit.Cockpit;

import jakarta.annotation.Nonnull;

/**
 * A singleton for the cockpit implementation: {@link org.skyve.EXT#getCockpit()} returns it as a {@link Cockpit}, and
 * Skyve's {@code CockpitServlet} uses it as an {@link InternalCockpit}, as do the admin module's message audit list
 * models, through {@link InternalCockpit#messages()}.
 * NB This doesn't need to be thread safe as it is set at startup only.
 *
 * <p>Tests can install a replacement with {@link #set(InternalCockpit)}, and must restore the default with
 * {@link #setDefault()} afterwards. Such tests must not run in parallel threads in the same JVM.
 */
public class CockpitStaticSingleton {
	/** The installed implementation; {@code null} until startup sets it. */
	private static InternalCockpit instance;

	/**
	 * Disallows instantiation.
	 */
	private CockpitStaticSingleton() {
		// nothing to see here
	}

	/**
	 * Returns the installed implementation.
	 *
	 * @return	The implementation; never {@code null}.
	 * @throws IllegalStateException	if no implementation has been set at startup.
	 */
	public static @Nonnull InternalCockpit get() {
		if (instance == null) {
			throw new IllegalStateException("Cockpit has not been initialised.");
		}
		return instance;
	}

	/**
	 * Installs an implementation.
	 *
	 * @param instance	The implementation to install.
	 */
	public static void set(@Nonnull InternalCockpit instance) {
		CockpitStaticSingleton.instance = instance;
	}

	/**
	 * Installs a new {@link DefaultCockpit}.
	 */
	public static void setDefault() {
		instance = new DefaultCockpit();
	}
}
