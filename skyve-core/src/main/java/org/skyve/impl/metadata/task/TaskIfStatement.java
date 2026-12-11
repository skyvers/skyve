package org.skyve.impl.metadata.task;

import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.XMLMetaData;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.xml.bind.annotation.XmlAttribute;
import jakarta.xml.bind.annotation.XmlElement;
import jakarta.xml.bind.annotation.XmlRootElement;
import jakarta.xml.bind.annotation.XmlType;

/**
 * A task statement, {@code <if>}: runs its {@code <then>} statements when its condition is true, and its {@code <else>}
 * statements, if any, when it is not. It means what a behaviour {@code <if>} means; no engine call.
 *
 * <p>Threading: not thread-safe; see {@link TaskStatement}.
 */
@XmlRootElement(namespace = XMLMetaData.TASK_NAMESPACE, name = "if")
@XmlType(namespace = XMLMetaData.TASK_NAMESPACE,
			name = "if",
			propOrder = {"condition", "then", "else"})
public class TaskIfStatement extends TaskStatement {
	private static final long serialVersionUID = 1498469537879702143L;

	/**
	 * The {@code condition} attribute: an expression giving the condition, which is true only when it is
	 * {@link Boolean#TRUE}.
	 */
	private String condition;

	/** The {@code <then>} statements, run when the condition is true. */
	private TaskStatements then = new TaskStatements();

	/** The {@code <else>} statements, run when the condition is not true, or {@code null} for none. */
	private TaskStatements elseStatements;

	/**
	 * Returns the {@code condition} attribute.
	 *
	 * @return an expression giving the condition, which is true only when it is {@link Boolean#TRUE}
	 */
	public @Nonnull String getCondition() {
		return condition;
	}

	/**
	 * Sets the {@code condition} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param condition an expression giving the condition, which is true only when it is
	 * 			{@link Boolean#TRUE}
	 */
	@XmlAttribute(required = true)
	public void setCondition(@Nonnull String condition) {
		this.condition = UtilImpl.processStringValue(condition);
	}

	/**
	 * Returns the {@code <then>} statements, run when the condition is {@code true}.
	 *
	 * @return the statements; never {@code null}
	 */
	public @Nonnull TaskStatements getThen() {
		return then;
	}

	/**
	 * Sets the {@code <then>} statements.
	 *
	 * @param then the statements; never {@code null}
	 */
	@XmlElement(namespace = XMLMetaData.TASK_NAMESPACE, required = true)
	public void setThen(@Nonnull TaskStatements then) {
		this.then = then;
	}

	/**
	 * Returns the {@code <else>} statements, run when the condition is not {@code true}.
	 *
	 * @return the statements, or {@code null} when the element has no {@code <else>}
	 */
	public @Nullable TaskStatements getElse() {
		return elseStatements;
	}

	/**
	 * Sets the {@code <else>} statements.
	 *
	 * @param elseStatements the statements, or {@code null} for no {@code <else>}
	 */
	@XmlElement(namespace = XMLMetaData.TASK_NAMESPACE, name = "else")
	public void setElse(@Nullable TaskStatements elseStatements) {
		this.elseStatements = elseStatements;
	}

	/**
	 * Calls {@link TaskStatementVisitor#visit(TaskIfStatement)}.
	 *
	 * @param visitor the visitor; never {@code null}
	 */
	@Override
	public void accept(@Nonnull TaskStatementVisitor visitor) {
		visitor.visit(this);
	}
}
