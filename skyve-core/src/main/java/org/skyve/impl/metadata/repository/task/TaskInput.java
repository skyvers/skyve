package org.skyve.impl.metadata.repository.task;

import java.util.ArrayList;
import java.util.List;

import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.metadata.SerializableMetaData;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.xml.bind.annotation.XmlAttribute;
import jakarta.xml.bind.annotation.XmlElement;
import jakarta.xml.bind.annotation.XmlType;

/**
 * An {@code <input>} of a task: a value the caller gives a run, either bound to an attribute ({@code document} and
 * {@code attribute}) or typed ({@code type}). A bound collection attribute makes a collection input, whose nested
 * inputs are the fields of each item, bound to the element document's attributes. An input bound to an association is
 * an identity (a bizId).
 *
 * <p>Threading: not thread-safe; see {@link TaskMetaData}.
 */
@XmlType(namespace = XMLMetaData.TASK_NAMESPACE,
			name = "input",
			propOrder = {"inputs"})
public class TaskInput implements SerializableMetaData {
	private static final long serialVersionUID = 8842514861359412280L;

	/**
	 * The {@code name} attribute: the input's name: the steps' expressions read it by it, and a caller's arguments or
	 * {@code <with>} give it by it.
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
	 * The {@code required} attribute: whether the caller must give it, or {@code null} for the bound attribute's own (a
	 * typed input is then not required).
	 */
	private Boolean required;

	/**
	 * The {@code default} attribute: the value a run takes when the caller gives none, as a literal of the input's
	 * type, or {@code null} for none.
	 */
	private String defaultValue;

	/**
	 * The {@code group} attribute: the title of the group the input is shown in by a form drawn from the contract, or
	 * {@code null}.
	 */
	private String group;

	/**
	 * The {@code label} attribute: the input's label, or {@code null} for the bound attribute's display name (a typed
	 * input's name).
	 */
	private String label;

	/**
	 * The {@code help} attribute: the input's help for an agent or a person, or {@code null} for the bound attribute's
	 * description.
	 */
	private String help;

	/**
	 * The {@code max} attribute: the most items a collection input takes, or {@code null} for the default (50, the
	 * {@code set} list limit).
	 */
	private Integer max;

	/** The nested {@code <input>} children of a collection input: the fields of each item. */
	@XmlElement(namespace = XMLMetaData.TASK_NAMESPACE, name = "input")
	private List<TaskInput> inputs = new ArrayList<>();

	/**
	 * Returns the {@code name} attribute.
	 *
	 * @return the input's name: the steps' expressions read it by it, and a caller's arguments or
	 * 			{@code <with>} give it by it
	 */
	public @Nonnull String getName() {
		return name;
	}

	/**
	 * Sets the {@code name} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param name the input's name: the steps' expressions read it by it, and a caller's arguments or
	 * 			{@code <with>} give it by it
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
	 * Returns the {@code required} attribute.
	 *
	 * @return whether the caller must give it, or {@code null} for the bound attribute's own (a typed input
	 * 			is then not required)
	 */
	public @Nullable Boolean getRequired() {
		return required;
	}

	/**
	 * Sets the {@code required} attribute.
	 *
	 * @param required whether the caller must give it, or {@code null} for the bound attribute's own (a
	 * 			typed input is then not required)
	 */
	@XmlAttribute
	public void setRequired(@Nullable Boolean required) {
		this.required = required;
	}

	/**
	 * Returns the {@code default} attribute.
	 *
	 * @return the value a run takes when the caller gives none, as a literal of the input's type, or
	 * 			{@code null} for none
	 */
	public @Nullable String getDefault() {
		return defaultValue;
	}

	/**
	 * Sets the {@code default} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param defaultValue the value a run takes when the caller gives none, as a literal of the input's
	 * 			type, or {@code null} for none
	 */
	@XmlAttribute
	public void setDefault(@Nullable String defaultValue) {
		this.defaultValue = UtilImpl.processStringValue(defaultValue);
	}

	/**
	 * Returns the {@code group} attribute.
	 *
	 * @return the title of the group the input is shown in by a form drawn from the contract, or
	 * 			{@code null}
	 */
	public @Nullable String getGroup() {
		return group;
	}

	/**
	 * Sets the {@code group} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param group the title of the group the input is shown in by a form drawn from the contract, or
	 * 			{@code null}
	 */
	@XmlAttribute
	public void setGroup(@Nullable String group) {
		this.group = UtilImpl.processStringValue(group);
	}

	/**
	 * Returns the {@code label} attribute.
	 *
	 * @return the input's label, or {@code null} for the bound attribute's display name (a typed input's
	 * 			name)
	 */
	public @Nullable String getLabel() {
		return label;
	}

	/**
	 * Sets the {@code label} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param label the input's label, or {@code null} for the bound attribute's display name (a typed
	 * 			input's name)
	 */
	@XmlAttribute
	public void setLabel(@Nullable String label) {
		this.label = UtilImpl.processStringValue(label);
	}

	/**
	 * Returns the {@code help} attribute.
	 *
	 * @return the input's help for an agent or a person, or {@code null} for the bound attribute's
	 * 			description
	 */
	public @Nullable String getHelp() {
		return help;
	}

	/**
	 * Sets the {@code help} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param help the input's help for an agent or a person, or {@code null} for the bound attribute's
	 * 			description
	 */
	@XmlAttribute
	public void setHelp(@Nullable String help) {
		this.help = UtilImpl.processStringValue(help);
	}

	/**
	 * Returns the {@code max} attribute.
	 *
	 * @return the most items a collection input takes, or {@code null} for the default (50, the {@code set}
	 * 			list limit)
	 */
	public @Nullable Integer getMax() {
		return max;
	}

	/**
	 * Sets the {@code max} attribute.
	 *
	 * @param max the most items a collection input takes, or {@code null} for the default (50, the
	 * 			{@code set} list limit)
	 */
	@XmlAttribute
	public void setMax(@Nullable Integer max) {
		this.max = max;
	}

	/**
	 * Returns the nested {@code <input>} children of a collection input: the fields of each item, bound to the
	 * attributes of the collection's element document.
	 *
	 * @return the mutable list, in order; never {@code null}, and empty for an input that is not a collection
	 */
	public @Nonnull List<TaskInput> getInputs() {
		return inputs;
	}
}
