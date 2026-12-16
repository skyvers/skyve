package org.skyve.impl.metadata.task;

import jakarta.annotation.Nonnull;

/**
 * Visits the statements of a task, one method per statement class, so that every walker of a task's steps (the task
 * validator, the runner) handles every statement: a statement added to the language adds a method here, and each
 * walker stops compiling until it handles it.
 *
 * <p>A statement calls the method for its class from {@link TaskStatement#accept(TaskStatementVisitor)}. A method
 * does not walk into the statements a statement holds unless the visitor does so itself: {@code if}'s
 * {@link TaskIfStatement#getThen()} and {@link TaskIfStatement#getElse()}, and {@code forEach}'s
 * {@link TaskForEachStatement#getStatements()}.
 *
 * <p>The methods return nothing: a walker keeps its own state, and stops a walk by throwing.
 *
 * @see TaskStatement
 */
public interface TaskStatementVisitor {
	/**
	 * Visits {@code <new>}: a new record of a document.
	 *
	 * @param statement the statement; never {@code null}
	 */
	void visit(@Nonnull TaskNewStatement statement);

	/**
	 * Visits {@code <open>}: an existing record by its bizId.
	 *
	 * @param statement the statement; never {@code null}
	 */
	void visit(@Nonnull TaskOpenStatement statement);

	/**
	 * Visits {@code <zoomIn>}: into an association, or a row of a grid or list grid.
	 *
	 * @param statement the statement; never {@code null}
	 */
	void visit(@Nonnull TaskZoomInStatement statement);

	/**
	 * Visits {@code <zoomOut>}: back to the frame below.
	 *
	 * @param statement the statement; never {@code null}
	 */
	void visit(@Nonnull TaskZoomOutStatement statement);

	/**
	 * Visits {@code <ok>}: save the record and end its conversation.
	 *
	 * @param statement the statement; never {@code null}
	 */
	void visit(@Nonnull TaskOkStatement statement);

	/**
	 * Visits {@code <cancel>}: end the conversation without saving.
	 *
	 * @param statement the statement; never {@code null}
	 */
	void visit(@Nonnull TaskCancelStatement statement);

	/**
	 * Visits {@code <save>}: save the record and keep its conversation.
	 *
	 * @param statement the statement; never {@code null}
	 */
	void visit(@Nonnull TaskSaveStatement statement);

	/**
	 * Visits {@code <delete>}: delete the record.
	 *
	 * @param statement the statement; never {@code null}
	 */
	void visit(@Nonnull TaskDeleteStatement statement);

	/**
	 * Visits {@code <add>}: a new row of a grid, zoomed into.
	 *
	 * @param statement the statement; never {@code null}
	 */
	void visit(@Nonnull TaskAddStatement statement);

	/**
	 * Visits {@code <remove>}: a row of a grid.
	 *
	 * @param statement the statement; never {@code null}
	 */
	void visit(@Nonnull TaskRemoveStatement statement);

	/**
	 * Visits {@code <select>}: a row of a grid, or none.
	 *
	 * @param statement the statement; never {@code null}
	 */
	void visit(@Nonnull TaskSelectStatement statement);

	/**
	 * Visits {@code <set>}: a field, an inline grid cell or a content field.
	 *
	 * @param statement the statement; never {@code null}
	 */
	void visit(@Nonnull TaskSetStatement statement);

	/**
	 * Visits {@code <get>}: a field's value into a variable.
	 *
	 * @param statement the statement; never {@code null}
	 */
	void visit(@Nonnull TaskGetStatement statement);

	/**
	 * Visits {@code <find>}: a lookup's value, or a row of a list, into a variable.
	 *
	 * @param statement the statement; never {@code null}
	 */
	void visit(@Nonnull TaskFindStatement statement);

	/**
	 * Visits {@code <ask>}: wait for a choice among labelled options, into a variable.
	 *
	 * @param statement the statement; never {@code null}
	 */
	void visit(@Nonnull TaskAskStatement statement);

	/**
	 * Visits {@code <action>}: a view action.
	 *
	 * @param statement the statement; never {@code null}
	 */
	void visit(@Nonnull TaskActionStatement statement);

	/**
	 * Visits {@code <if>}: one of two branches by a condition.
	 *
	 * @param statement the statement; never {@code null}
	 */
	void visit(@Nonnull TaskIfStatement statement);

	/**
	 * Visits {@code <forEach>}: a body run for each item of an input, a variable or a grid.
	 *
	 * @param statement the statement; never {@code null}
	 */
	void visit(@Nonnull TaskForEachStatement statement);

	/**
	 * Visits {@code <call>}: another task, as the same caller.
	 *
	 * @param statement the statement; never {@code null}
	 */
	void visit(@Nonnull TaskCallStatement statement);

	/**
	 * Visits {@code <fail>}: end the run as failed, with a message.
	 *
	 * @param statement the statement; never {@code null}
	 */
	void visit(@Nonnull TaskFailStatement statement);

	/**
	 * Visits {@code <unresolved>}: a draft's placeholder for a step that could not become a statement, which no task
	 * may run.
	 *
	 * @param statement the statement; never {@code null}
	 */
	void visit(@Nonnull TaskUnresolvedStatement statement);
}
