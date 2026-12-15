package org.skyve.impl.metadata.task;

import java.util.ArrayList;
import java.util.List;

import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.XMLMetaData;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.xml.bind.annotation.XmlAttribute;
import jakarta.xml.bind.annotation.XmlElement;
import jakarta.xml.bind.annotation.XmlRootElement;
import jakarta.xml.bind.annotation.XmlType;

/**
 * A task statement, {@code <ask>}: the run waits for a choice among labelled options, answered by the agent or a
 * person, and resumes at the next statement with the chosen option's code in a variable; no engine call.
 *
 * <p>Threading: not thread-safe; see {@link TaskStatement}.
 */
@XmlRootElement(namespace = XMLMetaData.TASK_NAMESPACE, name = "ask")
@XmlType(namespace = XMLMetaData.TASK_NAMESPACE,
			name = "ask",
			propOrder = {"options", "variable", "title", "message"})
public class TaskAskStatement extends TaskStatement {
	private static final long serialVersionUID = -6268102539417906262L;

	/** The {@code variable} attribute: the variable the chosen option's code is assigned to. */
	private String variable;

	/** The {@code title} attribute: a short title of the question, in plain text, or {@code null} for the task's. */
	private String title;

	/** The {@code message} attribute: an expression giving the question. */
	private String message;

	/** The {@code <option>} children: the choices, in order. */
	@XmlElement(namespace = XMLMetaData.TASK_NAMESPACE, name = "option", required = true)
	private List<TaskAskOption> options = new ArrayList<>();

	/**
	 * Returns the {@code variable} attribute.
	 *
	 * @return the variable the chosen option's code is assigned to
	 */
	public @Nonnull String getVariable() {
		return variable;
	}

	/**
	 * Sets the {@code variable} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param variable the variable the chosen option's code is assigned to
	 */
	@XmlAttribute(required = true)
	public void setVariable(@Nonnull String variable) {
		this.variable = UtilImpl.processStringValue(variable);
	}

	/**
	 * Returns the {@code title} attribute.
	 *
	 * @return a short title of the question, in plain text, or {@code null} for the task's title
	 */
	public @Nullable String getTitle() {
		return title;
	}

	/**
	 * Sets the {@code title} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param title a short title of the question, in plain text, or {@code null} for the task's title
	 */
	@XmlAttribute
	public void setTitle(@Nullable String title) {
		this.title = UtilImpl.processStringValue(title);
	}

	/**
	 * Returns the {@code message} attribute.
	 *
	 * @return an expression giving the question
	 */
	public @Nonnull String getMessage() {
		return message;
	}

	/**
	 * Sets the {@code message} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param message an expression giving the question
	 */
	@XmlAttribute(required = true)
	public void setMessage(@Nonnull String message) {
		this.message = UtilImpl.processStringValue(message);
	}

	/**
	 * Returns the {@code <option>} children: the choices.
	 *
	 * @return the mutable list, in order; never {@code null}
	 */
	public @Nonnull List<TaskAskOption> getOptions() {
		return options;
	}

	/**
	 * Calls {@link TaskStatementVisitor#visit(TaskAskStatement)}.
	 *
	 * @param visitor the visitor; never {@code null}
	 */
	@Override
	public void accept(@Nonnull TaskStatementVisitor visitor) {
		visitor.visit(this);
	}
}
