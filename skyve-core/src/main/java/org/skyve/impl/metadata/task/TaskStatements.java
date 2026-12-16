package org.skyve.impl.metadata.task;

import java.util.ArrayList;
import java.util.List;

import org.skyve.impl.util.XMLMetaData;
import org.skyve.metadata.SerializableMetaData;

import jakarta.annotation.Nonnull;
import jakarta.xml.bind.annotation.XmlElementRef;
import jakarta.xml.bind.annotation.XmlElementRefs;
import jakarta.xml.bind.annotation.XmlType;

/**
 * A list of task statements in order: the content of a task's {@code <steps>} and {@code <onFailure>}, and of
 * {@code <if>}'s {@code <then>} and {@code <else>}.
 *
 * <p>One schema type holds the statement list that these four elements share, so that the list of statement elements
 * is written once here and once in {@link TaskForEachStatement}, whose body statements are its direct children (as a
 * behaviour {@code <forEach>}'s are), rather than once per element.
 *
 * <p>Threading: not thread-safe; see {@link TaskStatement}.
 */
@XmlType(namespace = XMLMetaData.TASK_NAMESPACE, name = "statements")
public class TaskStatements implements SerializableMetaData {
	private static final long serialVersionUID = -6911587140151366139L;

	/** The statements, in the order they run. Keep this list equal to {@link TaskForEachStatement}'s. */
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
	 * Returns the statements, in the order they run.
	 *
	 * @return the mutable list; never {@code null}, and empty for an element with no statements
	 */
	public @Nonnull List<TaskStatement> getStatements() {
		return statements;
	}
}
