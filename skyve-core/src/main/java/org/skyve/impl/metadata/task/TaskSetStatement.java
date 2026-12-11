package org.skyve.impl.metadata.task;

import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.XMLMetaData;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.xml.bind.annotation.XmlAttribute;
import jakarta.xml.bind.annotation.XmlRootElement;
import jakarta.xml.bind.annotation.XmlType;

/**
 * A task statement, {@code <set>}: sets a field of the current view, an inline cell of a grid's row, or a content field
 * from a content input (the engine's {@code set}, one binding per call, or {@code attach} for content).
 *
 * <p>Threading: not thread-safe; see {@link TaskStatement}.
 */
@XmlRootElement(namespace = XMLMetaData.TASK_NAMESPACE, name = "set")
@XmlType(namespace = XMLMetaData.TASK_NAMESPACE,
			name = "set",
			propOrder = {"binding", "expression", "grid", "row"})
public class TaskSetStatement extends TaskStatement {
	private static final long serialVersionUID = 8041527230358353962L;

	/**
	 * The {@code binding} attribute: the binding of the field on the current view, or of the cell's column in the
	 * grid's row.
	 */
	private String binding;

	/**
	 * The {@code expression} attribute: an expression giving the value, which is typed by the target attribute and sent
	 * as wire JSON.
	 */
	private String expression;

	/**
	 * The {@code grid} attribute: the binding of the grid whose row holds the cell, or {@code null} for a field of the
	 * view.
	 */
	private String grid;

	/**
	 * The {@code row} attribute: an expression giving the bizId of the grid's row that holds the cell, or {@code null}
	 * for a field of the view.
	 */
	private String row;

	/**
	 * Returns the {@code binding} attribute.
	 *
	 * @return the binding of the field on the current view, or of the cell's column in the grid's row
	 */
	public @Nonnull String getBinding() {
		return binding;
	}

	/**
	 * Sets the {@code binding} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param binding the binding of the field on the current view, or of the cell's column in the grid's
	 * 			row
	 */
	@XmlAttribute(required = true)
	public void setBinding(@Nonnull String binding) {
		this.binding = UtilImpl.processStringValue(binding);
	}

	/**
	 * Returns the {@code expression} attribute.
	 *
	 * @return an expression giving the value, which is typed by the target attribute and sent as wire JSON
	 */
	public @Nonnull String getExpression() {
		return expression;
	}

	/**
	 * Sets the {@code expression} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param expression an expression giving the value, which is typed by the target attribute and sent as
	 * 			wire JSON
	 */
	@XmlAttribute(required = true)
	public void setExpression(@Nonnull String expression) {
		this.expression = UtilImpl.processStringValue(expression);
	}

	/**
	 * Returns the {@code grid} attribute.
	 *
	 * @return the binding of the grid whose row holds the cell, or {@code null} for a field of the view
	 */
	public @Nullable String getGrid() {
		return grid;
	}

	/**
	 * Sets the {@code grid} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param grid the binding of the grid whose row holds the cell, or {@code null} for a field of the view
	 */
	@XmlAttribute
	public void setGrid(@Nullable String grid) {
		this.grid = UtilImpl.processStringValue(grid);
	}

	/**
	 * Returns the {@code row} attribute.
	 *
	 * @return an expression giving the bizId of the grid's row that holds the cell, or {@code null} for a
	 * 			field of the view
	 */
	public @Nullable String getRow() {
		return row;
	}

	/**
	 * Sets the {@code row} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param row an expression giving the bizId of the grid's row that holds the cell, or {@code null} for
	 * 			a field of the view
	 */
	@XmlAttribute
	public void setRow(@Nullable String row) {
		this.row = UtilImpl.processStringValue(row);
	}

	/**
	 * Calls {@link TaskStatementVisitor#visit(TaskSetStatement)}.
	 *
	 * @param visitor the visitor; never {@code null}
	 */
	@Override
	public void accept(@Nonnull TaskStatementVisitor visitor) {
		visitor.visit(this);
	}
}
