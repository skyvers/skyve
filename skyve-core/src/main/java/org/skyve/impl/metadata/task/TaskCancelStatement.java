package org.skyve.impl.metadata.task;

import org.skyve.impl.util.XMLMetaData;

import jakarta.annotation.Nonnull;
import jakarta.xml.bind.annotation.XmlRootElement;
import jakarta.xml.bind.annotation.XmlType;

/**
 * A task statement, {@code <cancel>}: ends the current conversation without saving it (the engine's {@code cancel}).
 *
 * <p>Threading: not thread-safe; see {@link TaskStatement}.
 */
@XmlRootElement(namespace = XMLMetaData.TASK_NAMESPACE, name = "cancel")
@XmlType(namespace = XMLMetaData.TASK_NAMESPACE, name = "cancel")
public class TaskCancelStatement extends TaskStatement {
	private static final long serialVersionUID = 5685669831325548505L;

	/**
	 * Calls {@link TaskStatementVisitor#visit(TaskCancelStatement)}.
	 *
	 * @param visitor the visitor; never {@code null}
	 */
	@Override
	public void accept(@Nonnull TaskStatementVisitor visitor) {
		visitor.visit(this);
	}
}
