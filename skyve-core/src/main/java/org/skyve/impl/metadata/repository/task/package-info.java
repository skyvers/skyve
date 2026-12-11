/**
 * The JAXB model of an agent's task file ({@code task.xsd}, namespace {@code http://www.skyve.org/xml/task}) and the
 * task validator's contract.
 *
 * <p>Key types:
 * <ul>
 *   <li>{@code TaskMetaData}: the root, {@code <task>}, read from {@code modules/<module>/tasks/<Name>.xml} or a
 *       customer's override, or from a saved task's XML.
 *   <li>{@code TaskInput}, {@code TaskOutput}, {@code TaskRole}, {@code TaskJava}: the contract's parts.
 *   <li>{@code TaskEffect}, {@code TaskConfirm}, {@code TaskSurface}, {@code TaskInputType}: the enumerations of the
 *       schema.
 *   <li>{@code TaskValidator}, {@code TaskProblem}, {@code TaskStore}, {@code TaskScan}, {@code TaskHold}: validation
 *       of a task against the metadata, and the scan of what its steps can reach.
 * </ul>
 *
 * @see org.skyve.impl.metadata.task
 * @see org.skyve.metadata.task
 */
package org.skyve.impl.metadata.repository.task;
