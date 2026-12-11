package org.skyve.impl.metadata.repository.task;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

import org.skyve.impl.domain.types.jaxb.CDATAAdapter;
import org.skyve.impl.metadata.repository.ConvertibleMetaData;
import org.skyve.impl.metadata.repository.PropertyMapAdapter;
import org.skyve.impl.metadata.task.TaskStatements;
import org.skyve.impl.util.UtilImpl;
import org.skyve.impl.util.XMLMetaData;
import org.skyve.metadata.DecoratedMetaData;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.NamedMetaData;
import org.skyve.metadata.ReloadableMetaData;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.xml.bind.annotation.XmlAttribute;
import jakarta.xml.bind.annotation.XmlElement;
import jakarta.xml.bind.annotation.XmlElementWrapper;
import jakarta.xml.bind.annotation.XmlRootElement;
import jakarta.xml.bind.annotation.XmlTransient;
import jakarta.xml.bind.annotation.XmlType;
import jakarta.xml.bind.annotation.adapters.XmlJavaTypeAdapter;

/**
 * JAXB root element of an agent's task ({@code modules/<module>/tasks/<Name>.xml}, or a customer's override or
 * addition under {@code customers/<customer>/modules/<module>/tasks/}; {@code task.xsd}, namespace
 * {@code http://www.skyve.org/xml/task}): a contract of inputs and outputs, and a body of statements (or a Java class)
 * that an agent's task runner runs on the conversation engine as whoever calls it.
 *
 * <p>The children are, in order: {@code documentation?} (for developers), {@code description} (for agents, and the
 * catalogue's text), {@code examples?}, {@code inputs?}, {@code outputs?}, {@code roles?}, {@code steps?},
 * {@code java?}, {@code onFailure?} and {@code properties?}. A task has exactly one of {@code steps} and {@code java};
 * the schema admits both or neither, so that the task validator reports it among every other problem of the file,
 * rather than the load failing at the first.
 *
 * <p>The location gives the task's module, so the root has no {@code module} attribute; its {@code name} equals the
 * file's name.
 *
 * <p>Threading: not thread-safe. Instances are filled by JAXB unmarshalling, or by code that builds a task, and are
 * read-only once the task is in the repository's cache.
 *
 * @see org.skyve.impl.metadata.task.TaskStatement
 * @see TaskValidator
 */
@XmlRootElement(namespace = XMLMetaData.TASK_NAMESPACE, name = "task")
@XmlType(namespace = XMLMetaData.TASK_NAMESPACE,
			name = "task",
			propOrder = {"documentation",
							"description",
							"examples",
							"inputs",
							"outputs",
							"roles",
							"steps",
							"java",
							"onFailure",
							"properties"})
public class TaskMetaData implements NamedMetaData,
										ConvertibleMetaData<TaskMetaData>,
										ReloadableMetaData,
										DecoratedMetaData {
	private static final long serialVersionUID = -8013716622389905126L;

	/** The {@code name} attribute: the task's name, which equals its file's name. */
	private String name;

	/** The {@code effect} attribute: at least the strongest effect the steps can have. */
	private TaskEffect effect;

	/** The {@code confirm} attribute, or {@code null} when the file does not say ({@link TaskConfirm#none}). */
	private TaskConfirm confirm;

	/** The {@code surface} attribute, or {@code null} for the catalogue only. */
	private TaskSurface surface;

	/** The {@code <documentation>}: text for developers, or {@code null}. */
	private String documentation;

	/** The {@code <description>}: what the task does, for agents and the catalogue. */
	private String description;

	/** The {@code <example>} children of {@code <examples>}: requests a person might make that the task answers. */
	@XmlElementWrapper(namespace = XMLMetaData.TASK_NAMESPACE, name = "examples")
	@XmlElement(namespace = XMLMetaData.TASK_NAMESPACE, name = "example", required = true)
	private List<String> examples = new ArrayList<>();

	/** The {@code <input>} children of {@code <inputs>}, in contract order. */
	@XmlElementWrapper(namespace = XMLMetaData.TASK_NAMESPACE, name = "inputs")
	@XmlElement(namespace = XMLMetaData.TASK_NAMESPACE, name = "input", required = true)
	private List<TaskInput> inputs = new ArrayList<>();

	/** The {@code <output>} children of {@code <outputs>}, in contract order. */
	@XmlElementWrapper(namespace = XMLMetaData.TASK_NAMESPACE, name = "outputs")
	@XmlElement(namespace = XMLMetaData.TASK_NAMESPACE, name = "output", required = true)
	private List<TaskOutput> outputs = new ArrayList<>();

	/** The {@code <role>} children of {@code <roles>}: the module roles that see the task in the catalogue. */
	@XmlElementWrapper(namespace = XMLMetaData.TASK_NAMESPACE, name = "roles")
	@XmlElement(namespace = XMLMetaData.TASK_NAMESPACE, name = "role", required = true)
	private List<TaskRole> roles = new ArrayList<>();

	/** The {@code <steps>}, or {@code null} when the file has none. */
	private TaskStatements steps;

	/** The {@code <java>}, or {@code null} when the file has none. */
	private TaskJava java;

	/** The {@code <onFailure>} statements, or {@code null} when the file has none. */
	private TaskStatements onFailure;

	/** The {@code <properties>}: decorator properties. */
	@XmlElement(namespace = XMLMetaData.TASK_NAMESPACE)
	@XmlJavaTypeAdapter(PropertyMapAdapter.class)
	private Map<String, String> properties = new LinkedHashMap<>();

	/** When the file was last modified, or {@link Long#MAX_VALUE} for a task not read from a file. */
	private long lastModifiedMillis = Long.MAX_VALUE;

	/** When the repository last checked the file for a change, in development mode. */
	private long lastCheckedMillis = System.currentTimeMillis();

	/**
	 * Returns the {@code name} attribute.
	 *
	 * @return the task's name, which equals its file's name
	 */
	@Override
	public @Nonnull String getName() {
		return name;
	}

	/**
	 * Sets the {@code name} attribute, trimmed, a blank value becoming {@code null}.
	 *
	 * @param name the task's name, which equals its file's name
	 */
	@XmlAttribute(required = true)
	public void setName(@Nonnull String name) {
		this.name = UtilImpl.processStringValue(name);
	}

	/**
	 * Returns the {@code effect} attribute.
	 *
	 * @return the declared effect, at least the strongest effect the steps can have (the task validator checks it)
	 */
	public @Nonnull TaskEffect getEffect() {
		return effect;
	}

	/**
	 * Sets the {@code effect} attribute.
	 *
	 * @param effect the declared effect
	 */
	@XmlAttribute(required = true)
	public void setEffect(@Nonnull TaskEffect effect) {
		this.effect = effect;
	}

	/**
	 * Returns the {@code confirm} attribute.
	 *
	 * @return how a run is confirmed; {@link TaskConfirm#none} when the file does not say
	 */
	public @Nonnull TaskConfirm getConfirm() {
		return (confirm == null) ? TaskConfirm.none : confirm;
	}

	/**
	 * Sets the {@code confirm} attribute.
	 *
	 * @param confirm how a run is confirmed, or {@code null} for {@link TaskConfirm#none}
	 */
	@XmlAttribute
	public void setConfirm(@Nullable TaskConfirm confirm) {
		this.confirm = confirm;
	}

	/**
	 * Returns the {@code surface} attribute.
	 *
	 * @return where else the task is offered, or {@code null} for the catalogue only
	 */
	public @Nullable TaskSurface getSurface() {
		return surface;
	}

	/**
	 * Sets the {@code surface} attribute.
	 *
	 * @param surface where else the task is offered, or {@code null} for the catalogue only
	 */
	@XmlAttribute
	public void setSurface(@Nullable TaskSurface surface) {
		this.surface = surface;
	}

	/**
	 * Returns the {@code <documentation>}.
	 *
	 * @return text for developers, or {@code null}
	 */
	public @Nullable String getDocumentation() {
		return documentation;
	}

	/**
	 * Sets the {@code <documentation>}, trimmed, a blank value becoming {@code null}.
	 *
	 * @param documentation text for developers, or {@code null}
	 */
	@XmlElement(namespace = XMLMetaData.TASK_NAMESPACE)
	@XmlJavaTypeAdapter(CDATAAdapter.class)
	public void setDocumentation(@Nullable String documentation) {
		this.documentation = UtilImpl.processStringValue(documentation);
	}

	/**
	 * Returns the {@code <description>}.
	 *
	 * @return what the task does, for agents and the catalogue
	 */
	public @Nonnull String getDescription() {
		return description;
	}

	/**
	 * Sets the {@code <description>}, trimmed, a blank value becoming {@code null}.
	 *
	 * @param description what the task does, for agents and the catalogue
	 */
	@XmlElement(namespace = XMLMetaData.TASK_NAMESPACE, required = true)
	@XmlJavaTypeAdapter(CDATAAdapter.class)
	public void setDescription(@Nonnull String description) {
		this.description = UtilImpl.processStringValue(description);
	}

	/**
	 * Returns the {@code <example>} children of {@code <examples>}.
	 *
	 * @return the mutable list, in order; never {@code null}
	 */
	public @Nonnull List<String> getExamples() {
		return examples;
	}

	/**
	 * Returns the {@code <input>} children of {@code <inputs>}.
	 *
	 * @return the mutable list, in contract order; never {@code null}
	 */
	public @Nonnull List<TaskInput> getInputs() {
		return inputs;
	}

	/**
	 * Returns the {@code <output>} children of {@code <outputs>}.
	 *
	 * @return the mutable list, in contract order; never {@code null}
	 */
	public @Nonnull List<TaskOutput> getOutputs() {
		return outputs;
	}

	/**
	 * Returns the {@code <role>} children of {@code <roles>}: the module roles that see the task in the catalogue.
	 * Visibility only: every step is still guarded. Empty means anyone who can open the document of the first
	 * {@code <new>} or {@code <open>}.
	 *
	 * @return the mutable list; never {@code null}
	 */
	public @Nonnull List<TaskRole> getRoles() {
		return roles;
	}

	/**
	 * Returns the {@code <steps>}.
	 *
	 * @return the statements, or {@code null} when the task has none (a Java task)
	 */
	public @Nullable TaskStatements getSteps() {
		return steps;
	}

	/**
	 * Sets the {@code <steps>}.
	 *
	 * @param steps the statements, or {@code null} for none
	 */
	@XmlElement(namespace = XMLMetaData.TASK_NAMESPACE)
	public void setSteps(@Nullable TaskStatements steps) {
		this.steps = steps;
	}

	/**
	 * Returns the {@code <java>}.
	 *
	 * @return the implementing class, or {@code null} when the task has none (a task of steps)
	 */
	public @Nullable TaskJava getJava() {
		return java;
	}

	/**
	 * Sets the {@code <java>}.
	 *
	 * @param java the implementing class, or {@code null} for none
	 */
	@XmlElement(namespace = XMLMetaData.TASK_NAMESPACE)
	public void setJava(@Nullable TaskJava java) {
		this.java = java;
	}

	/**
	 * Returns the {@code <onFailure>}: the statements run once when a step fails, with {@code failedStep},
	 * {@code failureCode} and {@code failureMessage} defined.
	 *
	 * @return the statements, or {@code null} when the task has none
	 */
	public @Nullable TaskStatements getOnFailure() {
		return onFailure;
	}

	/**
	 * Sets the {@code <onFailure>}.
	 *
	 * @param onFailure the statements, or {@code null} for none
	 */
	@XmlElement(namespace = XMLMetaData.TASK_NAMESPACE)
	public void setOnFailure(@Nullable TaskStatements onFailure) {
		this.onFailure = onFailure;
	}

	/**
	 * Returns the {@code <properties>}.
	 *
	 * @return the mutable decorator property map; never {@code null}
	 */
	@Override
	public @Nonnull Map<String, String> getProperties() {
		return properties;
	}

	/**
	 * Returns when the file was last modified.
	 *
	 * @return milliseconds since the epoch, or {@link Long#MAX_VALUE} for a task not read from a file
	 */
	@Override
	public long getLastModifiedMillis() {
		return lastModifiedMillis;
	}

	/**
	 * Sets when the file was last modified.
	 *
	 * @param lastModifiedMillis milliseconds since the epoch
	 */
	@XmlTransient
	public void setLastModifiedMillis(long lastModifiedMillis) {
		this.lastModifiedMillis = lastModifiedMillis;
	}

	/**
	 * Returns when the repository last checked the file for a change.
	 *
	 * @return milliseconds since the epoch
	 */
	@Override
	public long getLastCheckedMillis() {
		return lastCheckedMillis;
	}

	/**
	 * Sets when the repository last checked the file for a change.
	 *
	 * @param lastCheckedMillis milliseconds since the epoch
	 */
	@Override
	@XmlTransient
	public void setLastCheckedMillis(long lastCheckedMillis) {
		this.lastCheckedMillis = lastCheckedMillis;
	}

	/**
	 * Checks the attributes and elements that the schema requires, for a task built in code, which bypasses the
	 * schema. Everything else (the statements, bindings, expressions, effect) is the task validator's.
	 *
	 * @param metaDataName the task's metadata key, for the message
	 * @return this task
	 * @throws MetaDataException if the name, the effect or the description is missing
	 */
	@Override
	public @Nonnull TaskMetaData convert(@Nonnull String metaDataName) {
		// fields, not the @Nonnull getters: metadata built in code bypasses the XSD
		if (name == null) {
			throw new MetaDataException(metaDataName + " : The task [name] is required for task " + metaDataName);
		}
		if (effect == null) {
			throw new MetaDataException(metaDataName + " : The task [effect] is required for task " + name);
		}
		if (description == null) {
			throw new MetaDataException(metaDataName + " : The task <description> is required for task " + name);
		}
		return this;
	}
}
