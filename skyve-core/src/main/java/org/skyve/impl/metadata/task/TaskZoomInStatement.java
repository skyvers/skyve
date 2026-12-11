package org.skyve.impl.metadata.task;

import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.XMLMetaData;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.xml.bind.annotation.XmlAttribute;
import jakarta.xml.bind.annotation.XmlRootElement;
import jakarta.xml.bind.annotation.XmlType;

/**
 * A task statement, {@code <zoomIn>}: zooms into an association, a row of a data grid, or a row of a list grid (which
 * moves the run to the conversation the zoom opens) (the engine's {@code zoomIn}).
 *
 * <p>Threading: not thread-safe; see {@link TaskStatement}.
 */
@XmlRootElement(namespace = XMLMetaData.TASK_NAMESPACE, name = "zoomIn")
@XmlType(namespace = XMLMetaData.TASK_NAMESPACE,
			name = "zoomIn",
			propOrder = {"binding", "row"})
public class TaskZoomInStatement extends TaskStatement {
	private static final long serialVersionUID = 8548099766859293092L;

	/** The {@code binding} attribute: the binding of the association, grid or list grid on the current view. */
	private String binding;

	/**
	 * The {@code row} attribute: an expression giving the bizId of the row of a grid or list grid, or {@code null} for
	 * an association.
	 */
	private String row;

	/**
	 * Returns the {@code binding} attribute.
	 *
	 * @return the binding of the association, grid or list grid on the current view
	 */
	public @Nonnull String getBinding() {
		return binding;
	}

	/**
	 * Sets the {@code binding} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param binding the binding of the association, grid or list grid on the current view
	 */
	@XmlAttribute(required = true)
	public void setBinding(@Nonnull String binding) {
		this.binding = UtilImpl.processStringValue(binding);
	}

	/**
	 * Returns the {@code row} attribute.
	 *
	 * @return an expression giving the bizId of the row of a grid or list grid, or {@code null} for an
	 * 			association
	 */
	public @Nullable String getRow() {
		return row;
	}

	/**
	 * Sets the {@code row} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param row an expression giving the bizId of the row of a grid or list grid, or {@code null} for an
	 * 			association
	 */
	@XmlAttribute
	public void setRow(@Nullable String row) {
		this.row = UtilImpl.processStringValue(row);
	}

	/**
	 * Calls {@link TaskStatementVisitor#visit(TaskZoomInStatement)}.
	 *
	 * @param visitor the visitor; never {@code null}
	 */
	@Override
	public void accept(@Nonnull TaskStatementVisitor visitor) {
		visitor.visit(this);
	}
}
