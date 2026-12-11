package org.skyve.impl.metadata.task;

import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.XMLMetaData;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.xml.bind.annotation.XmlAttribute;
import jakarta.xml.bind.annotation.XmlRootElement;
import jakarta.xml.bind.annotation.XmlType;

/**
 * A task statement, {@code <action>}: runs an action the current view offers (the engine's {@code action}).
 *
 * <p>Threading: not thread-safe; see {@link TaskStatement}.
 */
@XmlRootElement(namespace = XMLMetaData.TASK_NAMESPACE, name = "action")
@XmlType(namespace = XMLMetaData.TASK_NAMESPACE,
			name = "action",
			propOrder = {"name", "confirmed"})
public class TaskActionStatement extends TaskStatement {
	private static final long serialVersionUID = 5169452754643211893L;

	/** The {@code name} attribute: the action's name, as the view names it. */
	private String name;

	/**
	 * The {@code confirmed} attribute: {@code true} to answer the view's confirm text for this call, as a person
	 * pressing the button would; only a file task may say so (a saved task's validator refuses it); {@code null} or
	 * {@code false} leaves a confirm text unanswered, so that the call is refused {@code confirmationRequired}.
	 */
	private Boolean confirmed;

	/**
	 * Returns the {@code name} attribute.
	 *
	 * @return the action's name, as the view names it
	 */
	public @Nonnull String getName() {
		return name;
	}

	/**
	 * Sets the {@code name} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param name the action's name, as the view names it
	 */
	@XmlAttribute(required = true)
	public void setName(@Nonnull String name) {
		this.name = UtilImpl.processStringValue(name);
	}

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
	 * Calls {@link TaskStatementVisitor#visit(TaskActionStatement)}.
	 *
	 * @param visitor the visitor; never {@code null}
	 */
	@Override
	public void accept(@Nonnull TaskStatementVisitor visitor) {
		visitor.visit(this);
	}
}
