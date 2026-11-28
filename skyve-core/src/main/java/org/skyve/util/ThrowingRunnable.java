package org.skyve.util;

/**
 * A {@link Runnable} whose {@link #run()} may throw a checked exception.
 *
 * <p>Use it where a piece of work is handed over to run later or elsewhere and nothing receives a result, such as
 * {@link org.skyve.persistence.Persistence#addAfterCommit(ThrowingRunnable)}. Whoever runs it decides what happens
 * to an exception it throws.
 *
 * @see java.util.concurrent.Callable
 */
@FunctionalInterface
public interface ThrowingRunnable {
	/**
	 * Does the work.
	 *
	 * @throws Exception	when the work fails.
	 */
	@SuppressWarnings("java:S112") // the point of this type: like Callable.call(), the work may throw any checked exception
	void run() throws Exception;
}
