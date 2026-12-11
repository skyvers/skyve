/**
 * The statements of an agent's task ({@code task.xsd}, namespace {@code http://www.skyve.org/xml/task}): JAXB classes
 * that hold what each statement element says, and a visitor over them.
 *
 * <p>Key types:
 * <ul>
 *   <li>{@code TaskStatement}: the base of every statement, with {@code accept(TaskStatementVisitor)}.
 *   <li>{@code TaskStatementVisitor}: one method per statement class, implemented by every walker of the steps (the
 *       task validator and the runner), so that both read one model.
 *   <li>{@code TaskStatements}: the statement list of {@code <steps>}, {@code <onFailure>}, {@code <then>} and
 *       {@code <else>}.
 * </ul>
 *
 * <p>The statements have no behaviour: the runner acts on each through the agent's conversation engine, as the caller
 * and through the view guard. They are not the behaviour statements of {@link org.skyve.impl.metadata.behaviour}:
 * {@code if}, {@code set} and {@code forEach} mean the same in both, but each namespace has its own classes and admits
 * only its own statements.
 *
 * @see org.skyve.impl.metadata.repository.task
 */
package org.skyve.impl.metadata.task;
