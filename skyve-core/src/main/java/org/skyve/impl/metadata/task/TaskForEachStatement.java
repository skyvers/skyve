package org.skyve.impl.metadata.task;

import java.util.ArrayList;
import java.util.List;

import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.XMLMetaData;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.xml.bind.annotation.XmlAttribute;
import jakarta.xml.bind.annotation.XmlElementRef;
import jakarta.xml.bind.annotation.XmlElementRefs;
import jakarta.xml.bind.annotation.XmlRootElement;
import jakarta.xml.bind.annotation.XmlType;

/**
 * A task statement, {@code <forEach>}: runs its body once for each item of a collection input, a variable holding a
 * list, or the rows of a grid on the current view (snapshotted by bizId first). It means what a behaviour
 * {@code <forEach>} means; no engine call, or the engine's {@code rows} to snapshot a grid.
 *
 * <p>Exactly one of {@code input}, {@code variable} and {@code binding} names the source; the task validator checks it.
 *
 * <p>Threading: not thread-safe; see {@link TaskStatement}.
 */
@XmlRootElement(namespace = XMLMetaData.TASK_NAMESPACE, name = "forEach")
@XmlType(namespace = XMLMetaData.TASK_NAMESPACE,
			name = "forEach",
			propOrder = {"statements"})
public class TaskForEachStatement extends TaskStatement {
	private static final long serialVersionUID = 8639325011804567428L;

	/** The {@code input} attribute: the collection input to iterate, or {@code null}. */
	private String input;

	/** The {@code variable} attribute: the variable holding the list to iterate, or {@code null}. */
	private String variable;

	/**
	 * The {@code binding} attribute: the binding of the grid on the current view whose rows to iterate, or
	 * {@code null}.
	 */
	private String binding;

	/**
	 * The {@code var} attribute: the name the body gives the current item (an input's item, or a grid row's bizId), or
	 * {@code null}.
	 */
	private String varName;

	/**
	 * The {@code max} attribute: the most items the loop takes before it fails loudly, or {@code null} for the runner's
	 * limit.
	 */
	private Integer max;

	/** The body: the statements run for each item, in order. Keep this list equal to {@link TaskStatements}'s. */
	@XmlElementRefs({@XmlElementRef(type = TaskNewStatement.class),
						@XmlElementRef(type = TaskOpenStatement.class),
						@XmlElementRef(type = TaskZoomInStatement.class),
						@XmlElementRef(type = TaskZoomOutStatement.class),
						@XmlElementRef(type = TaskOkStatement.class),
						@XmlElementRef(type = TaskCancelStatement.class),
						@XmlElementRef(type = TaskSaveStatement.class),
						@XmlElementRef(type = TaskDeleteStatement.class),
						@XmlElementRef(type = TaskAddStatement.class),
						@XmlElementRef(type = TaskRemoveStatement.class),
						@XmlElementRef(type = TaskSelectStatement.class),
						@XmlElementRef(type = TaskSetStatement.class),
						@XmlElementRef(type = TaskGetStatement.class),
						@XmlElementRef(type = TaskFindStatement.class),
						@XmlElementRef(type = TaskAskStatement.class),
						@XmlElementRef(type = TaskActionStatement.class),
						@XmlElementRef(type = TaskIfStatement.class),
						@XmlElementRef(type = TaskForEachStatement.class),
						@XmlElementRef(type = TaskCallStatement.class),
						@XmlElementRef(type = TaskFailStatement.class),
						@XmlElementRef(type = TaskUnresolvedStatement.class)})
	private List<TaskStatement> statements = new ArrayList<>();

	/**
	 * Returns the {@code input} attribute.
	 *
	 * @return the collection input to iterate, or {@code null}
	 */
	public @Nullable String getInput() {
		return input;
	}

	/**
	 * Sets the {@code input} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param input the collection input to iterate, or {@code null}
	 */
	@XmlAttribute
	public void setInput(@Nullable String input) {
		this.input = UtilImpl.processStringValue(input);
	}

	/**
	 * Returns the {@code variable} attribute.
	 *
	 * @return the variable holding the list to iterate, or {@code null}
	 */
	public @Nullable String getVariable() {
		return variable;
	}

	/**
	 * Sets the {@code variable} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param variable the variable holding the list to iterate, or {@code null}
	 */
	@XmlAttribute
	public void setVariable(@Nullable String variable) {
		this.variable = UtilImpl.processStringValue(variable);
	}

	/**
	 * Returns the {@code binding} attribute.
	 *
	 * @return the binding of the grid on the current view whose rows to iterate, or {@code null}
	 */
	public @Nullable String getBinding() {
		return binding;
	}

	/**
	 * Sets the {@code binding} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param binding the binding of the grid on the current view whose rows to iterate, or {@code null}
	 */
	@XmlAttribute
	public void setBinding(@Nullable String binding) {
		this.binding = UtilImpl.processStringValue(binding);
	}

	/**
	 * Returns the {@code var} attribute.
	 *
	 * @return the name the body gives the current item (an input's item, or a grid row's bizId), or
	 * 			{@code null}
	 */
	public @Nullable String getVar() {
		return varName;
	}

	/**
	 * Sets the {@code var} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param varName the name the body gives the current item (an input's item, or a grid row's bizId), or
	 * 			{@code null}
	 */
	@XmlAttribute
	public void setVar(@Nullable String varName) {
		this.varName = UtilImpl.processStringValue(varName);
	}

	/**
	 * Returns the {@code max} attribute.
	 *
	 * @return the most items the loop takes before it fails loudly, or {@code null} for the runner's limit
	 */
	public @Nullable Integer getMax() {
		return max;
	}

	/**
	 * Sets the {@code max} attribute.
	 *
	 * @param max the most items the loop takes before it fails loudly, or {@code null} for the runner's
	 * 			limit
	 */
	@XmlAttribute
	public void setMax(@Nullable Integer max) {
		this.max = max;
	}

	/**
	 * Returns the body: the statements run for each item, which are the element's direct children.
	 *
	 * @return the mutable list, in order; never {@code null}
	 */
	public @Nonnull List<TaskStatement> getStatements() {
		return statements;
	}

	/**
	 * Calls {@link TaskStatementVisitor#visit(TaskForEachStatement)}.
	 *
	 * @param visitor the visitor; never {@code null}
	 */
	@Override
	public void accept(@Nonnull TaskStatementVisitor visitor) {
		visitor.visit(this);
	}
}
