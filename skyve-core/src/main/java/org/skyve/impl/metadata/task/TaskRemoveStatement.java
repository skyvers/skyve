package org.skyve.impl.metadata.task;

import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.XMLMetaData;

import jakarta.annotation.Nonnull;
import jakarta.xml.bind.annotation.XmlAttribute;
import jakarta.xml.bind.annotation.XmlRootElement;
import jakarta.xml.bind.annotation.XmlType;

/**
 * A task statement, {@code <remove>}: removes a row of a grid (the engine's {@code remove}).
 *
 * <p>Threading: not thread-safe; see {@link TaskStatement}.
 */
@XmlRootElement(namespace = XMLMetaData.TASK_NAMESPACE, name = "remove")
@XmlType(namespace = XMLMetaData.TASK_NAMESPACE,
			name = "remove",
			propOrder = {"binding", "row"})
public class TaskRemoveStatement extends TaskStatement {
	private static final long serialVersionUID = 1868527152493174067L;

	/** The {@code binding} attribute: the binding of the grid's collection on the current view. */
	private String binding;

	/**
	 * The {@code row} attribute, required: an expression giving the bizId of the row. The engine removes a grid's row
	 * only with both a binding and a row (its other form, the row zoomed into, has neither, which a task cannot write
	 * as {@code binding} is required).
	 */
	private String row;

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
	 * Returns the {@code row} attribute.
	 *
	 * @return an expression giving the bizId of the row
	 */
	public @Nonnull String getRow() {
		return row;
	}

	/**
	 * Sets the {@code row} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param row an expression giving the bizId of the row
	 */
	@XmlAttribute(required = true)
	public void setRow(@Nonnull String row) {
		this.row = UtilImpl.processStringValue(row);
	}

	/**
	 * Calls {@link TaskStatementVisitor#visit(TaskRemoveStatement)}.
	 *
	 * @param visitor the visitor; never {@code null}
	 */
	@Override
	public void accept(@Nonnull TaskStatementVisitor visitor) {
		visitor.visit(this);
	}
}
