package org.skyve.impl.metadata.repository.task;

/**
 * Where a task is kept, which sets the rules the task validator applies to it: a task kept in the database may not
 * have a Java implementation, a literal bizId, {@code confirmed="true"}, a {@code surface}, and so on.
 *
 * <p>Threading: immutable.
 */
@SuppressWarnings("java:S115") // the constants are the words of the task's key and of describeTask's answer
public enum TaskStore {
	/** A task file of the module, or the customer's override or addition. */
	file,
	/** A task a user saved in the database, under the {@code saved} namespace. */
	saved,
	/** An administrator's override of a file task, kept in the database under the {@code system} namespace. */
	system;

	/** The start of a saved task's key: {@code saved:<module>.<Name>@<owner bizId>}. */
	public static final String SAVED_PREFIX = "saved:";
}
