package org.skyve.impl.metadata.repository.task;

import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.metadata.SerializableMetaData;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.xml.bind.annotation.XmlAttribute;
import jakarta.xml.bind.annotation.XmlType;

/**
 * An {@code <output>} of a task: a value a run answers, bound to an attribute or typed as an input is, and assigned by
 * a {@code <get>}, {@code <find>} or {@code <call>} whose variable has its name.
 *
 * <p>Threading: not thread-safe; see {@link TaskMetaData}.
 */
@XmlType(namespace = XMLMetaData.TASK_NAMESPACE, name = "output")
public class TaskOutput implements SerializableMetaData {
	private static final long serialVersionUID = 3741603982383516983L;

	/**
	 * The {@code name} attribute: the output's name: a variable of that name assigns it, and a caller's
	 * {@code <result>} takes it by it.
	 */
	private String name;

	/** The {@code module} attribute: the module of the bound document, or {@code null} for the task's own. */
	private String module;

	/** The {@code document} attribute: the bound document, or {@code null} for a typed one. */
	private String document;

	/**
	 * The {@code attribute} attribute: the bound attribute of the document, or a binding from it, or {@code null} for a
	 * typed one; the type, any enumeration or domain values, the label and the help come from it.
	 */
	private String attribute;

	/** The {@code type} attribute: the type when not bound, or {@code null} when bound. */
	private TaskInputType type;

	/**
	 * The {@code label} attribute: the output's label, or {@code null} for the bound attribute's display name (a typed
	 * output's name).
	 */
	private String label;

	/** The {@code help} attribute: the output's help, or {@code null} for the bound attribute's description. */
	private String help;

	/**
	 * Returns the {@code name} attribute.
	 *
	 * @return the output's name: a variable of that name assigns it, and a caller's {@code <result>} takes
	 * 			it by it
	 */
	public @Nonnull String getName() {
		return name;
	}

	/**
	 * Sets the {@code name} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param name the output's name: a variable of that name assigns it, and a caller's {@code <result>}
	 * 			takes it by it
	 */
	@XmlAttribute(required = true)
	public void setName(@Nonnull String name) {
		this.name = UtilImpl.processStringValue(name);
	}

	/**
	 * Returns the {@code module} attribute.
	 *
	 * @return the module of the bound document, or {@code null} for the task's own
	 */
	public @Nullable String getModule() {
		return module;
	}

	/**
	 * Sets the {@code module} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param module the module of the bound document, or {@code null} for the task's own
	 */
	@XmlAttribute
	public void setModule(@Nullable String module) {
		this.module = UtilImpl.processStringValue(module);
	}

	/**
	 * Returns the {@code document} attribute.
	 *
	 * @return the bound document, or {@code null} for a typed one
	 */
	public @Nullable String getDocument() {
		return document;
	}

	/**
	 * Sets the {@code document} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param document the bound document, or {@code null} for a typed one
	 */
	@XmlAttribute
	public void setDocument(@Nullable String document) {
		this.document = UtilImpl.processStringValue(document);
	}

	/**
	 * Returns the {@code attribute} attribute.
	 *
	 * @return the bound attribute of the document, or a binding from it, or {@code null} for a typed one;
	 * 			the type, any enumeration or domain values, the label and the help come from it
	 */
	public @Nullable String getAttribute() {
		return attribute;
	}

	/**
	 * Sets the {@code attribute} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param attribute the bound attribute of the document, or a binding from it, or {@code null} for a
	 * 			typed one; the type, any enumeration or domain values, the label and the help come from it
	 */
	@XmlAttribute
	public void setAttribute(@Nullable String attribute) {
		this.attribute = UtilImpl.processStringValue(attribute);
	}

	/**
	 * Returns the {@code type} attribute.
	 *
	 * @return the type when not bound, or {@code null} when bound
	 */
	public @Nullable TaskInputType getType() {
		return type;
	}

	/**
	 * Sets the {@code type} attribute.
	 *
	 * @param type the type when not bound, or {@code null} when bound
	 */
	@XmlAttribute
	public void setType(@Nullable TaskInputType type) {
		this.type = type;
	}

	/**
	 * Returns the {@code label} attribute.
	 *
	 * @return the output's label, or {@code null} for the bound attribute's display name (a typed output's
	 * 			name)
	 */
	public @Nullable String getLabel() {
		return label;
	}

	/**
	 * Sets the {@code label} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param label the output's label, or {@code null} for the bound attribute's display name (a typed
	 * 			output's name)
	 */
	@XmlAttribute
	public void setLabel(@Nullable String label) {
		this.label = UtilImpl.processStringValue(label);
	}

	/**
	 * Returns the {@code help} attribute.
	 *
	 * @return the output's help, or {@code null} for the bound attribute's description
	 */
	public @Nullable String getHelp() {
		return help;
	}

	/**
	 * Sets the {@code help} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param help the output's help, or {@code null} for the bound attribute's description
	 */
	@XmlAttribute
	public void setHelp(@Nullable String help) {
		this.help = UtilImpl.processStringValue(help);
	}
}
