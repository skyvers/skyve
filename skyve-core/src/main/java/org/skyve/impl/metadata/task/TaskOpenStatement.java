package org.skyve.impl.metadata.task;

import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.XMLMetaData;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.xml.bind.annotation.XmlAttribute;
import jakarta.xml.bind.annotation.XmlRootElement;
import jakarta.xml.bind.annotation.XmlType;

/**
 * A task statement, {@code <open>}: opens an existing record of a document by its bizId in a new conversation, which
 * becomes the current one (the engine's {@code open}).
 *
 * <p>Threading: not thread-safe; see {@link TaskStatement}.
 */
@XmlRootElement(namespace = XMLMetaData.TASK_NAMESPACE, name = "open")
@XmlType(namespace = XMLMetaData.TASK_NAMESPACE,
			name = "open",
			propOrder = {"document", "module", "bizId"})
public class TaskOpenStatement extends TaskStatement {
	private static final long serialVersionUID = 1302937964474309450L;

	/**
	 * The {@code document} attribute: the document's name, in the task's module unless {@code module} names another.
	 */
	private String document;

	/** The {@code module} attribute: the document's module, or {@code null} for the task's own module. */
	private String module;

	/**
	 * The {@code bizId} attribute: an expression giving the record's bizId; a literal bizId is allowed only in a file
	 * task.
	 */
	private String bizId;

	/**
	 * Returns the {@code document} attribute.
	 *
	 * @return the document's name, in the task's module unless {@code module} names another
	 */
	public @Nonnull String getDocument() {
		return document;
	}

	/**
	 * Sets the {@code document} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param document the document's name, in the task's module unless {@code module} names another
	 */
	@XmlAttribute(required = true)
	public void setDocument(@Nonnull String document) {
		this.document = UtilImpl.processStringValue(document);
	}

	/**
	 * Returns the {@code module} attribute.
	 *
	 * @return the document's module, or {@code null} for the task's own module
	 */
	public @Nullable String getModule() {
		return module;
	}

	/**
	 * Sets the {@code module} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param module the document's module, or {@code null} for the task's own module
	 */
	@XmlAttribute
	public void setModule(@Nullable String module) {
		this.module = UtilImpl.processStringValue(module);
	}

	/**
	 * Returns the {@code bizId} attribute.
	 *
	 * @return an expression giving the record's bizId; a literal bizId is allowed only in a file task
	 */
	public @Nonnull String getBizId() {
		return bizId;
	}

	/**
	 * Sets the {@code bizId} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param bizId an expression giving the record's bizId; a literal bizId is allowed only in a file task
	 */
	@XmlAttribute(required = true)
	public void setBizId(@Nonnull String bizId) {
		this.bizId = UtilImpl.processStringValue(bizId);
	}

	/**
	 * Calls {@link TaskStatementVisitor#visit(TaskOpenStatement)}.
	 *
	 * @param visitor the visitor; never {@code null}
	 */
	@Override
	public void accept(@Nonnull TaskStatementVisitor visitor) {
		visitor.visit(this);
	}
}
