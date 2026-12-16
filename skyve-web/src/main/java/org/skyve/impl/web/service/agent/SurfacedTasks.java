package org.skyve.impl.web.service.agent;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

import org.skyve.EXT;
import org.skyve.agent.AgentAnswer;
import org.skyve.agent.AgentPrincipal;
import org.skyve.agent.AgentTool;
import org.skyve.agent.AgentToolAnnotations;
import org.skyve.agent.TaskEntry;
import org.skyve.impl.metadata.repository.task.TaskEffect;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.metadata.repository.task.TaskScan;
import org.skyve.impl.metadata.repository.task.TaskSurface;
import org.skyve.impl.metadata.repository.task.TaskValidator;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.module.Module;
import org.skyve.metadata.user.User;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * File tasks surfaced as tools of their own (P7 (c), decision 114): a task file with {@code surface="tool"} is listed
 * as {@code <module>_<Name>}, with its contract's typed schemas, to a principal with the {@code write} scope (P9)
 * whose user the catalogue lists the task to, and a call of it runs the task in one call through the task runner,
 * exactly as {@value AgentToolNames#RUN_TASK} with the task's key and the call's arguments as its inputs would.
 *
 * <ul>
 * <li>A stored task is never surfaced (P18): only a task file says {@code surface="tool"}, and the validator refuses it
 * in a stored task. A customer's override ({@code system} row) of a surfaced task file is what its key runs, as for
 * {@value AgentToolNames#RUN_TASK}: the tool is listed while the catalogue finds the key for the user (the override's
 * roles and documents then decide), its schemas, title and annotations are the override's, and an override that is not
 * valid is listed and refused {@code taskInvalid} when called.</li>
 * <li>Who sees the tool is who {@code searchTasks} lists the task to: the catalogue's own {@code find} of the task's key
 * ({@link WholeTaskCatalogue#find}), never a copy of its rules. A name the principal is not listed is no tool, so the
 * gate answers {@value AgentRefusal#NOT_FOUND}, as for a name that does not exist.</li>
 * <li>The input schema is {@code describeTask}'s ({@link AttributeSchemas#inputs}), and the output schema is
 * {@value AgentToolNames#RUN_TASK}'s with the task's outputs ({@link AttributeSchemas#outputs}) as its
 * {@value AgentToolNames#OUTPUTS_KEY}, each output also allowing {@code null} (a {@code get} of an empty field); both
 * without {@value AgentToolNames#X_SKYVE_KEY}, which is for a form drawn from the contract, not for a client's
 * validator, and would cost every listing its size. Both are drawn leniently, as no listing validates a task: a task
 * that is not valid allows anything for an input it cannot draw, and its call is refused.</li>
 * <li>The annotations follow the task's declared effect, which the validator holds at least the effect its steps
 * derive ({@link #annotations(TaskEffect)}); but a task declared {@code reads} whose steps make a view's handlers run a
 * server action is annotated as {@code updates} ({@link #annotations(User, TaskEntry)}), as such an action of
 * {@code allow} policy is not in the derived effect.</li>
 * <li>The tool's name is the module's, {@value AgentToolNames#SURFACED_SEPARATOR}, then the task's: the validator
 * refuses a surfaced task whose name has an underscore or whose tool name is not a valid MCP name
 * ({@code surfaceName}), so {@code generateDomain} fails on it. A task past that check whose tool name is not valid
 * fails the listing and every lookup of a surfaced name loudly; a call of a fixed tool does not list them. As the
 * task's name has no underscore, the last one of a tool name parts the module from the task, so no two surfaced
 * tasks make one name.</li>
 * </ul>
 *
 * <p>Threading: stateless; every listing and lookup reads the repository's cached task files and the catalogue.
 */
final class SurfacedTasks {
	/** The JSON Schema keyword of a value's allowed values. */
	private static final String ENUM = "enum";

	/**
	 * Prevents instances.
	 */
	private SurfacedTasks() {
	}

	/**
	 * Indicates whether a tool name is a surfaced task's: it has {@value AgentToolNames#SURFACED_SEPARATOR}, which no
	 * fixed tool's name has.
	 *
	 * @param name the tool's name; never {@code null}
	 * @return {@code true} if a call by that name would run a surfaced task
	 */
	static boolean isSurfaced(@Nonnull String name) {
		return name.contains(AgentToolNames.SURFACED_SEPARATOR);
	}

	/**
	 * Indicates whether a tool, as {@code AgentTools.tool(principal, name)} found it, is a surfaced task.
	 *
	 * @param tool the tool; never {@code null}
	 * @return {@code true} if a call of it runs a task
	 */
	static boolean isSurfaced(@Nonnull AgentTool tool) {
		return isSurfaced(tool.name());
	}

	/**
	 * Lists the tools of the file tasks surfaced to a user, in the catalogue's order.
	 *
	 * <p>Complexity: O(t) time in the task files of the user's customer's modules, from the repository's cache, plus,
	 * for each surfaced one, the catalogue's {@code find} (one query for the customer's override) and the drawing of
	 * its schemas.
	 *
	 * @param user the user; never {@code null}
	 * @return a new list; never {@code null}
	 * @throws IllegalStateException if a surfaced task makes a tool name that is not valid
	 */
	static @Nonnull List<AgentTool> tools(@Nonnull User user) {
		Map<String, TaskEntry> files = files(user);
		List<AgentTool> result = new ArrayList<>(files.size());
		for (Map.Entry<String, TaskEntry> file : files.entrySet()) {
			AgentTool tool = tool(user, file.getKey(), file.getValue());
			if (tool != null) {
				result.add(tool);
			}
		}
		return result;
	}

	/**
	 * Returns a surfaced task's tool, if the user is listed it.
	 *
	 * <p>Complexity: as {@link #tools}, for one task.
	 *
	 * @param user the user; never {@code null}
	 * @param name the tool's name; never {@code null}
	 * @return the tool, or {@code null} if no task file surfaced to the user makes that name
	 * @throws IllegalStateException if a surfaced task makes a tool name that is not valid
	 */
	static @Nullable AgentTool tool(@Nonnull User user, @Nonnull String name) {
		TaskEntry file = files(user).get(name);
		return (file == null) ? null : tool(user, name, file);
	}

	/**
	 * Runs a surfaced task's tool: the task its name makes, as {@value AgentToolNames#RUN_TASK} runs it
	 * ({@link org.skyve.agent.TaskRunner#run}), with the call's arguments as the task's inputs. The runner finds the key
	 * again with the user's visibility, validates what it found, and refuses an input the task does not take.
	 *
	 * @param principal the agent; never {@code null}
	 * @param tool the surfaced task's tool; never {@code null}
	 * @param arguments the call's arguments, the task's inputs; never {@code null}
	 * @return the run's answer, as {@value AgentToolNames#RUN_TASK} answers; never {@code null}
	 * @throws AgentRefusal {@value AgentRefusal#NOT_FOUND} if no task file makes the tool's name any more (a task file
	 * 			reloaded between the gate's lookup and the run)
	 */
	static @Nonnull AgentAnswer run(@Nonnull AgentPrincipal principal, @Nonnull AgentTool tool, @Nonnull Map<String, Object> arguments) {
		String name = tool.name();
		TaskEntry file = files(principal.user()).get(name);
		if (file == null) {
			throw new AgentRefusal(AgentRefusal.NOT_FOUND, "There is no tool " + name);
		}
		return EXT.getTaskRunner().run(principal, file.key(), arguments);
	}

	/**
	 * Returns the surfaced task files of a user's customer's modules, by tool name, in the catalogue's order, whether
	 * or not the user may see them. A task file that cannot be read is not known to be surfaced; the catalogue lists it
	 * as invalid.
	 *
	 * @param user the user; never {@code null}
	 * @return a new map; never {@code null}
	 * @throws IllegalStateException if a surfaced task makes a name that is not a valid MCP tool name (a task past a
	 * 			skipped build check)
	 */
	private static @Nonnull Map<String, TaskEntry> files(@Nonnull User user) {
		Map<String, TaskEntry> result = new LinkedHashMap<>();
		for (TaskEntry file : FileTaskCatalogue.entries(user, null)) {
			if (file.task().getSurface() == TaskSurface.tool) {
				String moduleName = file.module();
				String taskName = file.name();
				String name = moduleName + AgentToolNames.SURFACED_SEPARATOR + taskName;
				if (! TaskValidator.isValidToolName(moduleName, taskName)) {
					throw new IllegalStateException("The surfaced task " + file.key() + " makes the tool name " + name +
														", which is not a valid MCP tool name: its validation (surfaceName) was skipped");
				}
				result.put(name, file);
			}
		}
		return result;
	}

	/**
	 * Makes a surfaced task file's tool for a user, from what its key resolves to: the customer's override, or the file.
	 *
	 * @param user the user; never {@code null}
	 * @param name the tool's name; never {@code null}
	 * @param file the task file; never {@code null}
	 * @return the tool, or {@code null} if the catalogue does not find the task's key for the user
	 */
	@SuppressWarnings("unchecked") // a schema is a map of strings to schema values
	private static @Nullable AgentTool tool(@Nonnull User user, @Nonnull String name, @Nonnull TaskEntry file) {
		String key = file.key();
		TaskEntry entry = AgentTasks.CATALOGUE.find(user, key);
		if (entry == null) {
			return null;
		}
		TaskMetaData task = entry.task();
		String moduleName = entry.module();
		Map<String, Object> inputs = AttributeSchemas.inputs(user, moduleName, task.getInputs(), true);
		Map<String, Object> outputs = AttributeSchemas.outputs(user, moduleName, task.getOutputs(), true);
		stripSkyve(inputs);
		stripSkyve(outputs);
		for (Object output : ((Map<String, Object>) outputs.get(JsonSchemas.PROPERTIES)).values()) {
			nullable((Map<String, Object>) output);
		}
		String description = task.getDescription() + " Runs the task " + key + " in one call, as runTask with it would: the " +
								"arguments are its inputs, and it answers, waits, previews and fails as runTask does.";
		return AgentTools.surfaced(name, entry.title(), description, inputs, outputs, annotations(user, entry));
	}

	/**
	 * Returns the annotations of a surfaced task as the user's catalogue resolves it: those of its declared effect
	 * ({@link #annotations(TaskEffect)}), except that a task declared {@code reads} whose steps make a view's handlers
	 * run a server action ({@link TaskScan#handlerActions()}) has those of {@code updates}, as the derived effect does
	 * not count such an action of {@code allow} policy, which can change and save what it likes. A Java task cannot be
	 * scanned: its deployer's declared effect stands.
	 *
	 * <p>Complexity: O(1) for any effect but {@code reads}; for {@code reads}, the scan's, O(s) in the task's statements
	 * and its callees', without instantiating Java actions.
	 *
	 * @param user the user; never {@code null}
	 * @param entry the task as the catalogue found it for the user; never {@code null}
	 * @return the annotations; never {@code null}
	 */
	private static @Nonnull AgentToolAnnotations annotations(@Nonnull User user, @Nonnull TaskEntry entry) {
		TaskEffect effect = entry.effect();
		if (effect == TaskEffect.reads) {
			Customer customer = user.getCustomer();
			Module module = customer.getModule(entry.module());
			if (TaskValidator.scan(customer, module, entry.task(), false).handlerActions()) {
				effect = TaskEffect.updates;
			}
		}
		return annotations(effect);
	}

	/**
	 * Removes {@value AgentToolNames#X_SKYVE_KEY} from a schema and every schema in it.
	 *
	 * @param schema the schema, changed in place; never {@code null}
	 */
	@SuppressWarnings("unchecked") // a schema is a map of strings to schema values
	private static void stripSkyve(@Nonnull Map<String, Object> schema) {
		schema.remove(AgentToolNames.X_SKYVE_KEY);
		if (schema.get(JsonSchemas.PROPERTIES) instanceof Map<?, ?> properties) {
			for (Object property : properties.values()) {
				stripSkyve((Map<String, Object>) property);
			}
		}
		if (schema.get(JsonSchemas.ITEMS) instanceof Map<?, ?> items) {
			stripSkyve((Map<String, Object>) items);
		}
	}

	/**
	 * Makes an output's schema allow {@code null} too, as a run answers an output that a {@code get} read from an empty
	 * field: its type becomes a list with {@code null}, and an {@code enum}'s values gain {@code null}. An empty schema
	 * allows it already.
	 *
	 * @param schema the output's schema, changed in place; never {@code null}
	 */
	private static void nullable(@Nonnull Map<String, Object> schema) {
		Object type = schema.get(JsonSchemas.TYPE);
		if (type == null) {
			return;
		}
		schema.put(JsonSchemas.TYPE, List.of(type, JsonSchemas.TYPE_NULL));
		if (schema.get(ENUM) instanceof List<?> values) {
			List<Object> withNull = new ArrayList<>(values);
			withNull.add(null);
			schema.put(ENUM, withNull);
		}
	}

	/**
	 * Returns the annotations of a task's effect (R4.3.6): a task that only reads is read-only; one that creates adds
	 * and destroys nothing; one that updates or deletes may destroy; one with an {@code external} effect may destroy and
	 * reaches past this application. None is idempotent, as a second run makes, changes or runs again.
	 *
	 * @param effect the task's declared effect; never {@code null}
	 * @return the annotations; never {@code null}
	 */
	static @Nonnull AgentToolAnnotations annotations(@Nonnull TaskEffect effect) {
		return switch (effect) {
			case reads -> AgentTools.READ_ONLY;
			case creates -> AgentTools.ADDITIVE;
			case updates, deletes -> AgentTools.DESTRUCTIVE;
			case external -> AgentTools.OPEN_WORLD;
		};
	}
}
