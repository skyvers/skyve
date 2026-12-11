package org.skyve.impl.metadata.task;

import org.skyve.impl.util.XMLMetaData;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.xml.bind.annotation.XmlAttribute;
import jakarta.xml.bind.annotation.XmlRootElement;
import jakarta.xml.bind.annotation.XmlType;

/**
 * A task statement, {@code <delete>}: deletes the current record (the engine's {@code delete}), which a person confirms
 * (decision 69).
 *
 * <p>Threading: not thread-safe; see {@link TaskStatement}.
 */
@XmlRootElement(namespace = XMLMetaData.TASK_NAMESPACE, name = "delete")
@XmlType(namespace = XMLMetaData.TASK_NAMESPACE,
			name = "delete",
			propOrder = {"confirmed"})
public class TaskDeleteStatement extends TaskStatement {
	private static final long serialVersionUID = 4427904458897121193L;

	/**
	 * The {@code confirmed} attribute: {@code true} to answer the view's confirm text for this call, as a person
	 * pressing the button would; only a file task may say so (a saved task's validator refuses it); {@code null} or
	 * {@code false} leaves a confirm text unanswered, so that the call is refused {@code confirmationRequired}.
	 */
	private Boolean confirmed;

	/**
	 * Returns the {@code confirmed} attribute.
	 *
	 * @return {@code true} to answer the view's confirm text for this call, as a person pressing the button
	 * 			would; only a file task may say so (a saved task's validator refuses it); {@code null} or
	 * 			{@code false} leaves a confirm text unanswered, so that the call is refused
	 * 			{@code confirmationRequired}
	 */
	public @Nullable Boolean getConfirmed() {
		return confirmed;
	}

	/**
	 * Sets the {@code confirmed} attribute.
	 *
	 * @param confirmed {@code true} to answer the view's confirm text for this call, as a person pressing
	 * 			the button would; only a file task may say so (a saved task's validator refuses it); {@code null} or
	 * 			{@code false} leaves a confirm text unanswered, so that the call is refused
	 * 			{@code confirmationRequired}
	 */
	@XmlAttribute
	public void setConfirmed(@Nullable Boolean confirmed) {
		this.confirmed = confirmed;
	}

	/**
	 * Calls {@link TaskStatementVisitor#visit(TaskDeleteStatement)}.
	 *
	 * @param visitor the visitor; never {@code null}
	 */
	@Override
	public void accept(@Nonnull TaskStatementVisitor visitor) {
		visitor.visit(this);
	}
}
