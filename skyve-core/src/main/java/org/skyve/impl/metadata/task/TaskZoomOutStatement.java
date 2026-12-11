package org.skyve.impl.metadata.task;

import org.skyve.impl.util.XMLMetaData;

import jakarta.annotation.Nonnull;
import jakarta.xml.bind.annotation.XmlRootElement;
import jakarta.xml.bind.annotation.XmlType;

/**
 * A task statement, {@code <zoomOut>}: returns to the frame below the current one (the engine's {@code zoomOut}).
 *
 * <p>Threading: not thread-safe; see {@link TaskStatement}.
 */
@XmlRootElement(namespace = XMLMetaData.TASK_NAMESPACE, name = "zoomOut")
@XmlType(namespace = XMLMetaData.TASK_NAMESPACE, name = "zoomOut")
public class TaskZoomOutStatement extends TaskStatement {
	private static final long serialVersionUID = 4472372156980035837L;

	/**
	 * Calls {@link TaskStatementVisitor#visit(TaskZoomOutStatement)}.
	 *
	 * @param visitor the visitor; never {@code null}
	 */
	@Override
	public void accept(@Nonnull TaskStatementVisitor visitor) {
		visitor.visit(this);
	}
}
