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
 * A task statement, {@code <find>}: finds one record and puts its bizId in a variable. It has two forms, which the task
 * validator tells apart: a lookup ({@code binding} and {@code search}, the engine's {@code find}) or a list
 * ({@code document} or {@code query}, with {@code <where>} children, the engine's {@code query}).
 *
 * <p>Exactly one record found sets the variable; none fails {@code noMatch}, 2 to 20 {@code ambiguous} (a question in
 * 3b), and more {@code tooMany}, each inside the run's {@code taskFailed}.
 *
 * <p>Threading: not thread-safe; see {@link TaskStatement}.
 */
@XmlRootElement(namespace = XMLMetaData.TASK_NAMESPACE, name = "find")
@XmlType(namespace = XMLMetaData.TASK_NAMESPACE,
			name = "find",
			propOrder = {"where"})
public class TaskFindStatement extends TaskStatement {
	private static final long serialVersionUID = 2239102909026978885L;

	/**
	 * The {@code binding} attribute: the binding of the lookup on the current view, for the lookup form; otherwise
	 * {@code null}.
	 */
	private String binding;

	/**
	 * The {@code search} attribute: an expression giving the lookup's search text, for the lookup form; otherwise
	 * {@code null}.
	 */
	private String search;

	/**
	 * The {@code module} attribute: the module of the list form's document or query, or {@code null} for the task's
	 * own.
	 */
	private String module;

	/** The {@code document} attribute: the document whose default query the list form reads, or {@code null}. */
	private String document;

	/** The {@code query} attribute: the query the list form reads, or {@code null}. */
	private String query;

	/** The {@code variable} attribute: the variable that takes the bizId of the one record found. */
	private String variable;

	/** The {@code <where>} children of the list form, in order. */
	@XmlElement(namespace = XMLMetaData.TASK_NAMESPACE, name = "where")
	private List<TaskWhere> where = new ArrayList<>();

	/**
	 * Returns the {@code binding} attribute.
	 *
	 * @return the binding of the lookup on the current view, for the lookup form; otherwise {@code null}
	 */
	public @Nullable String getBinding() {
		return binding;
	}

	/**
	 * Sets the {@code binding} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param binding the binding of the lookup on the current view, for the lookup form; otherwise
	 * 			{@code null}
	 */
	@XmlAttribute
	public void setBinding(@Nullable String binding) {
		this.binding = UtilImpl.processStringValue(binding);
	}

	/**
	 * Returns the {@code search} attribute.
	 *
	 * @return an expression giving the lookup's search text, for the lookup form; otherwise {@code null}
	 */
	public @Nullable String getSearch() {
		return search;
	}

	/**
	 * Sets the {@code search} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param search an expression giving the lookup's search text, for the lookup form; otherwise
	 * 			{@code null}
	 */
	@XmlAttribute
	public void setSearch(@Nullable String search) {
		this.search = UtilImpl.processStringValue(search);
	}

	/**
	 * Returns the {@code module} attribute.
	 *
	 * @return the module of the list form's document or query, or {@code null} for the task's own
	 */
	public @Nullable String getModule() {
		return module;
	}

	/**
	 * Sets the {@code module} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param module the module of the list form's document or query, or {@code null} for the task's own
	 */
	@XmlAttribute
	public void setModule(@Nullable String module) {
		this.module = UtilImpl.processStringValue(module);
	}

	/**
	 * Returns the {@code document} attribute.
	 *
	 * @return the document whose default query the list form reads, or {@code null}
	 */
	public @Nullable String getDocument() {
		return document;
	}

	/**
	 * Sets the {@code document} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param document the document whose default query the list form reads, or {@code null}
	 */
	@XmlAttribute
	public void setDocument(@Nullable String document) {
		this.document = UtilImpl.processStringValue(document);
	}

	/**
	 * Returns the {@code query} attribute.
	 *
	 * @return the query the list form reads, or {@code null}
	 */
	public @Nullable String getQuery() {
		return query;
	}

	/**
	 * Sets the {@code query} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param query the query the list form reads, or {@code null}
	 */
	@XmlAttribute
	public void setQuery(@Nullable String query) {
		this.query = UtilImpl.processStringValue(query);
	}

	/**
	 * Returns the {@code variable} attribute.
	 *
	 * @return the variable that takes the bizId of the one record found
	 */
	public @Nonnull String getVariable() {
		return variable;
	}

	/**
	 * Sets the {@code variable} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param variable the variable that takes the bizId of the one record found
	 */
	@XmlAttribute(required = true)
	public void setVariable(@Nonnull String variable) {
		this.variable = UtilImpl.processStringValue(variable);
	}

	/**
	 * Returns the {@code <where>} children: the list form's filters, all of which a row meets.
	 *
	 * @return the mutable list, in order; never {@code null}, and empty for the lookup form
	 */
	public @Nonnull List<TaskWhere> getWhere() {
		return where;
	}

	/**
	 * Calls {@link TaskStatementVisitor#visit(TaskFindStatement)}.
	 *
	 * @param visitor the visitor; never {@code null}
	 */
	@Override
	public void accept(@Nonnull TaskStatementVisitor visitor) {
		visitor.visit(this);
	}
}
