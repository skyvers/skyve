package org.skyve.impl.metadata.task;

import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.XMLMetaData;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.xml.bind.annotation.XmlAttribute;
import jakarta.xml.bind.annotation.XmlRootElement;
import jakarta.xml.bind.annotation.XmlType;

/**
 * A task statement, {@code <add>}: adds a new row to a grid and zooms into it (the engine's {@code add}).
 *
 * <p>Threading: not thread-safe; see {@link TaskStatement}.
 */
@XmlRootElement(namespace = XMLMetaData.TASK_NAMESPACE, name = "add")
@XmlType(namespace = XMLMetaData.TASK_NAMESPACE,
			name = "add",
			propOrder = {"binding", "variable"})
public class TaskAddStatement extends TaskStatement {
	private static final long serialVersionUID = 5180091673919555140L;

	/** The {@code binding} attribute: the binding of the grid's collection on the current view. */
	private String binding;

	/** The {@code variable} attribute: the variable that takes the new row's bizId, or {@code null} for none. */
	private String variable;

	/**
	 * Returns the {@code binding} attribute.
	 *
	 * @return the binding of the grid's collection on the current view
	 */
	public @Nonnull String getBinding() {
		return binding;
	}

	/**
	 * Sets the {@code binding} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param binding the binding of the grid's collection on the current view
	 */
	@XmlAttribute(required = true)
	public void setBinding(@Nonnull String binding) {
		this.binding = UtilImpl.processStringValue(binding);
	}

	/**
	 * Returns the {@code variable} attribute.
	 *
	 * @return the variable that takes the new row's bizId, or {@code null} for none
	 */
	public @Nullable String getVariable() {
		return variable;
	}

	/**
	 * Sets the {@code variable} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param variable the variable that takes the new row's bizId, or {@code null} for none
	 */
	@XmlAttribute
	public void setVariable(@Nullable String variable) {
		this.variable = UtilImpl.processStringValue(variable);
	}

	/**
	 * Calls {@link TaskStatementVisitor#visit(TaskAddStatement)}.
	 *
	 * @param visitor the visitor; never {@code null}
	 */
	@Override
	public void accept(@Nonnull TaskStatementVisitor visitor) {
		visitor.visit(this);
	}
}
