package org.skyve.impl.metadata.task;

import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.XMLMetaData;

import jakarta.annotation.Nonnull;
import jakarta.xml.bind.annotation.XmlAttribute;
import jakarta.xml.bind.annotation.XmlRootElement;
import jakarta.xml.bind.annotation.XmlType;

/**
 * A task statement, {@code <unresolved>}: a placeholder a draft writes where a step it was made from could not become a
 * statement, naming the step and why, so that the gap cannot be missed.
 *
 * <p>The schema accepts it anywhere a statement goes, so a draft (from {@code draftTask} or the SAIL converter) is a
 * task document that can be read, edited and saved as text; the validator refuses it in every task, so a task that
 * still holds one never runs. An XML comment would not do: it can be saved and run past.
 *
 * <p>Threading: not thread-safe; see {@link TaskStatement}.
 */
@XmlRootElement(namespace = XMLMetaData.TASK_NAMESPACE, name = "unresolved")
@XmlType(namespace = XMLMetaData.TASK_NAMESPACE,
			name = "unresolved",
			propOrder = {"step", "reason"})
public class TaskUnresolvedStatement extends TaskStatement {
	private static final long serialVersionUID = -2419867745215163338L;

	/** The {@code step} attribute: the step that could not cross, such as a SAIL step's name or an agent call's tool. */
	private String step;

	/** The {@code reason} attribute: why it could not become a statement. */
	private String reason;

	/**
	 * Returns the {@code step} attribute.
	 *
	 * @return the step that could not cross, such as a SAIL step's name or an agent call's tool
	 */
	public @Nonnull String getStep() {
		return step;
	}

	/**
	 * Sets the {@code step} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param step the step that could not cross
	 */
	@XmlAttribute(required = true)
	public void setStep(@Nonnull String step) {
		this.step = UtilImpl.processStringValue(step);
	}

	/**
	 * Returns the {@code reason} attribute.
	 *
	 * @return why the step could not become a statement
	 */
	public @Nonnull String getReason() {
		return reason;
	}

	/**
	 * Sets the {@code reason} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param reason why the step could not become a statement
	 */
	@XmlAttribute(required = true)
	public void setReason(@Nonnull String reason) {
		this.reason = UtilImpl.processStringValue(reason);
	}

	/**
	 * Calls {@link TaskStatementVisitor#visit(TaskUnresolvedStatement)}.
	 *
	 * @param visitor the visitor; never {@code null}
	 */
	@Override
	public void accept(@Nonnull TaskStatementVisitor visitor) {
		visitor.visit(this);
	}
}
