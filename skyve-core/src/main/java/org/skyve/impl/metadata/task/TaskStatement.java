package org.skyve.impl.metadata.task;

import org.skyve.metadata.SerializableMetaData;

import jakarta.annotation.Nonnull;
import jakarta.xml.bind.annotation.XmlTransient;

/**
 * The base of every statement of a task's steps (the {@code task.xsd} namespace), which an agent's task runs through
 * the conversation engine as its caller, and which the task validator checks against the metadata.
 *
 * <p>A statement holds only what its element says; it has no behaviour of its own. The validator and the runner walk
 * one model by {@link #accept(TaskStatementVisitor)}, each with its own {@link TaskStatementVisitor}, so that the two
 * cannot read a statement differently. Task statements are not behaviour statements
 * ({@link org.skyve.impl.metadata.repository.behaviour.statement.StatementMetaData}): {@code if}, {@code set} and
 * {@code forEach} mean the same in both, but each namespace has its own classes, and only its own statements.
 *
 * <p>The class is transient to JAXB: it adds nothing to the schema, so each statement's schema type stands alone.
 *
 * <p>Threading: not thread-safe. Instances are filled by JAXB unmarshalling, or by code that builds a task, and are
 * read-only once the task is in the repository's cache.
 *
 * @see TaskStatementVisitor
 * @see org.skyve.impl.metadata.repository.task.TaskMetaData
 */
@XmlTransient
public abstract class TaskStatement implements SerializableMetaData {
	private static final long serialVersionUID = 3624401853766254311L;

	/**
	 * Calls the visitor's method for this statement's class, and nothing else: a visitor walks the statements a
	 * statement holds ({@code if}'s branches, {@code forEach}'s body) itself, in the order it needs.
	 *
	 * @param visitor the visitor to call; never {@code null}
	 */
	public abstract void accept(@Nonnull TaskStatementVisitor visitor);
}
