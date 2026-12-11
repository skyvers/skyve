package org.skyve.impl.metadata.task;

import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.XMLMetaData;

import jakarta.annotation.Nonnull;
import jakarta.xml.bind.annotation.XmlAttribute;
import jakarta.xml.bind.annotation.XmlRootElement;
import jakarta.xml.bind.annotation.XmlType;

/**
 * A task statement, {@code <get>}: reads a field of the current view into a variable (the engine's {@code get}).
 *
 * <p>Threading: not thread-safe; see {@link TaskStatement}.
 */
@XmlRootElement(namespace = XMLMetaData.TASK_NAMESPACE, name = "get")
@XmlType(namespace = XMLMetaData.TASK_NAMESPACE,
			name = "get",
			propOrder = {"binding", "variable"})
public class TaskGetStatement extends TaskStatement {
	private static final long serialVersionUID = 5089603396867797108L;

	/** The {@code binding} attribute: the binding of the field on the current view. */
	private String binding;

	/** The {@code variable} attribute: the variable that takes the value; an output of that name is assigned by it. */
	private String variable;

	/**
	 * Returns the {@code binding} attribute.
	 *
	 * @return the binding of the field on the current view
	 */
	public @Nonnull String getBinding() {
		return binding;
	}

	/**
	 * Sets the {@code binding} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param binding the binding of the field on the current view
	 */
	@XmlAttribute(required = true)
	public void setBinding(@Nonnull String binding) {
		this.binding = UtilImpl.processStringValue(binding);
	}

	/**
	 * Returns the {@code variable} attribute.
	 *
	 * @return the variable that takes the value; an output of that name is assigned by it
	 */
	public @Nonnull String getVariable() {
		return variable;
	}

	/**
	 * Sets the {@code variable} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param variable the variable that takes the value; an output of that name is assigned by it
	 */
	@XmlAttribute(required = true)
	public void setVariable(@Nonnull String variable) {
		this.variable = UtilImpl.processStringValue(variable);
	}

	/**
	 * Calls {@link TaskStatementVisitor#visit(TaskGetStatement)}.
	 *
	 * @param visitor the visitor; never {@code null}
	 */
	@Override
	public void accept(@Nonnull TaskStatementVisitor visitor) {
		visitor.visit(this);
	}
}
