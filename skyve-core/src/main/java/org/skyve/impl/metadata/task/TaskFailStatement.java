package org.skyve.impl.metadata.task;

import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.XMLMetaData;

import jakarta.annotation.Nonnull;
import jakarta.xml.bind.annotation.XmlAttribute;
import jakarta.xml.bind.annotation.XmlRootElement;
import jakarta.xml.bind.annotation.XmlType;

/**
 * A task statement, {@code <fail>}: ends the run as failed ({@code taskFailed}) with a message, after running the
 * task's {@code <onFailure>} statements.
 *
 * <p>Threading: not thread-safe; see {@link TaskStatement}.
 */
@XmlRootElement(namespace = XMLMetaData.TASK_NAMESPACE, name = "fail")
@XmlType(namespace = XMLMetaData.TASK_NAMESPACE,
			name = "fail",
			propOrder = {"message"})
public class TaskFailStatement extends TaskStatement {
	private static final long serialVersionUID = 3762919915061528752L;

	/** The {@code message} attribute: an expression giving the message the run fails with. */
	private String message;

	/**
	 * Returns the {@code message} attribute.
	 *
	 * @return an expression giving the message the run fails with
	 */
	public @Nonnull String getMessage() {
		return message;
	}

	/**
	 * Sets the {@code message} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param message an expression giving the message the run fails with
	 */
	@XmlAttribute(required = true)
	public void setMessage(@Nonnull String message) {
		this.message = UtilImpl.processStringValue(message);
	}

	/**
	 * Calls {@link TaskStatementVisitor#visit(TaskFailStatement)}.
	 *
	 * @param visitor the visitor; never {@code null}
	 */
	@Override
	public void accept(@Nonnull TaskStatementVisitor visitor) {
		visitor.visit(this);
	}
}
