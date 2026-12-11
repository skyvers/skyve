package org.skyve.impl.metadata.task;

import java.util.ArrayList;
import java.util.List;

import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.XMLMetaData;

import jakarta.annotation.Nonnull;
import jakarta.xml.bind.annotation.XmlAttribute;
import jakarta.xml.bind.annotation.XmlElement;
import jakarta.xml.bind.annotation.XmlRootElement;
import jakarta.xml.bind.annotation.XmlType;

/**
 * A task statement, {@code <call>}: runs another task as the same caller, in a scope of its own, passing its inputs by
 * {@code <with>} and taking its outputs by {@code <result>}; no engine call of its own.
 *
 * <p>Threading: not thread-safe; see {@link TaskStatement}.
 */
@XmlRootElement(namespace = XMLMetaData.TASK_NAMESPACE, name = "call")
@XmlType(namespace = XMLMetaData.TASK_NAMESPACE,
			name = "call",
			propOrder = {"with", "results"})
public class TaskCallStatement extends TaskStatement {
	private static final long serialVersionUID = 3696531433242309680L;

	/**
	 * The {@code task} attribute: the callee's name in the task's module, or its key ({@code <module>.<name>}) in
	 * another; resolved with the caller's visibility.
	 */
	private String task;

	/** The {@code <with>} children: the callee's inputs, in order. */
	@XmlElement(namespace = XMLMetaData.TASK_NAMESPACE, name = "with")
	private List<TaskCallWith> with = new ArrayList<>();

	/** The {@code <result>} children: the callee's outputs taken into variables, in order. */
	@XmlElement(namespace = XMLMetaData.TASK_NAMESPACE, name = "result")
	private List<TaskCallResult> results = new ArrayList<>();

	/**
	 * Returns the {@code task} attribute.
	 *
	 * @return the callee's name in the task's module, or its key ({@code <module>.<name>}) in another;
	 * 			resolved with the caller's visibility
	 */
	public @Nonnull String getTask() {
		return task;
	}

	/**
	 * Sets the {@code task} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param task the callee's name in the task's module, or its key ({@code <module>.<name>}) in another;
	 * 			resolved with the caller's visibility
	 */
	@XmlAttribute(required = true)
	public void setTask(@Nonnull String task) {
		this.task = UtilImpl.processStringValue(task);
	}

	/**
	 * Returns the {@code <with>} children: the callee's inputs.
	 *
	 * @return the mutable list, in order; never {@code null}
	 */
	public @Nonnull List<TaskCallWith> getWith() {
		return with;
	}

	/**
	 * Returns the {@code <result>} children: the callee's outputs taken into the caller's variables.
	 *
	 * @return the mutable list, in order; never {@code null}
	 */
	public @Nonnull List<TaskCallResult> getResults() {
		return results;
	}

	/**
	 * Calls {@link TaskStatementVisitor#visit(TaskCallStatement)}.
	 *
	 * @param visitor the visitor; never {@code null}
	 */
	@Override
	public void accept(@Nonnull TaskStatementVisitor visitor) {
		visitor.visit(this);
	}
}
