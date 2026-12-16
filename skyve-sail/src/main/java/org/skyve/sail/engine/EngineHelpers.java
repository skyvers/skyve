package org.skyve.sail.engine;

import java.io.IOException;
import java.io.InputStream;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

import org.skyve.impl.sail.execution.AutomationContext;
import org.skyve.impl.web.service.agent.AgentToolNames;
import org.skyve.metadata.MetaDataException;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.model.Attribute.AttributeType;
import org.skyve.metadata.module.menu.MenuGroup;
import org.skyve.metadata.module.menu.MenuItem;
import org.skyve.metadata.sail.language.Step;
import org.skyve.metadata.sail.language.step.CaptureValue;
import org.skyve.metadata.sail.language.step.Comment;
import org.skyve.metadata.sail.language.step.TestFailure;
import org.skyve.metadata.sail.language.step.TestSuccess;
import org.skyve.metadata.sail.language.step.TestValue;
import org.skyve.metadata.sail.language.step.context.PushListContext;
import org.skyve.metadata.sail.language.step.interaction.DataEnter;
import org.skyve.metadata.sail.language.step.interaction.DataEnter.Match;
import org.skyve.metadata.sail.language.step.interaction.lookup.LookupDescriptionAutoComplete;
import org.skyve.metadata.sail.language.step.interaction.lookup.LookupDescriptionPick;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * What the engine executor ({@link SailEngineExecutor}) and the SAIL converter ({@link SailStepMapper}) decide the
 * same way about a step, kept in one place so the converter's calls stay the executor's: which steps keep an inline
 * row's edit, how a list a step names is resolved and queried, how a filter term is built, how a menu item is found,
 * how an option is chosen by its code or label, and how an upload's file is read. Each caller makes its own failure of
 * what these return.
 */
final class EngineHelpers {
	/** The steps that keep addressing the cells of an inline grid row, as in PrimeFaces' executor. */
	static final Set<Class<? extends Step>> KEEPS_INLINE_ROW = Set.of(DataEnter.class,
																		TestValue.class,
																		LookupDescriptionPick.class,
																		LookupDescriptionAutoComplete.class,
																		CaptureValue.class,
																		Comment.class,
																		TestSuccess.class,
																		TestFailure.class);

	/**
	 * A menu item, and the labels of the groups it is in, outermost first, joined as {@value AgentToolNames#DESCRIBE_SYSTEM} joins
	 * them.
	 *
	 * @param item the item; never {@code null}
	 * @param groups the groups' labels joined with {@code " / "}, or {@code null} at the top of the menu
	 */
	record MenuPath(@Nonnull MenuItem item, @Nullable String groups) {}

	/**
	 * Not instantiable.
	 */
	private EngineHelpers() {
		// static helpers only
	}

	/**
	 * Finds a menu item by its path of names or localised names, separated by {@code /}, as the browser executors do.
	 *
	 * @param customer the customer whose module's menu it is; never {@code null}
	 * @param moduleName the module; never {@code null}
	 * @param itemPath the item's path; never {@code null}
	 * @return the item and its groups, or {@code null} if the module's menu has none on the path
	 */
	static @Nullable MenuPath menuItem(@Nonnull Customer customer, @Nonnull String moduleName, @Nonnull String itemPath) {
		List<MenuItem> items = customer.getModule(moduleName).getMenu().getItems();
		MenuItem result = null;
		String groups = null;
		for (String segment : itemPath.split("/")) {
			String name = segment.trim();
			if (result instanceof MenuGroup group) {
				items = group.getItems();
				String label = group.getLocalisedName();
				groups = (groups == null) ? label : groups + " / " + label;
			}
			else if (result != null) {
				return null;
			}
			result = named(items, name);
			if (result == null) {
				return null;
			}
		}
		return (result == null) ? null : new MenuPath(result, groups);
	}

	/**
	 * Returns the first of some menu items with a name or localised name.
	 *
	 * @param items the items; never {@code null}
	 * @param name the name; never {@code null}
	 * @return the item, or {@code null} if none has the name
	 */
	private static @Nullable MenuItem named(@Nonnull List<MenuItem> items, @Nonnull String name) {
		for (MenuItem candidate : items) {
			if (name.equals(candidate.getName()) || name.equals(candidate.getLocalisedName())) {
				return candidate;
			}
		}
		return null;
	}

	/**
	 * Resolves the list a list grid step names, or else the list the context shows.
	 *
	 * @param context the step's context; never {@code null}
	 * @param moduleName the step's module, or {@code null}
	 * @param queryName the step's query, or {@code null}
	 * @param documentName the step's document, or {@code null}
	 * @param modelName the step's model, or {@code null}
	 * @return the list, which the caller makes a context of; never {@code null}
	 */
	static @Nonnull PushListContext list(@Nonnull AutomationContext<?, ?> context,
											@Nullable String moduleName,
											@Nullable String queryName,
											@Nullable String documentName,
											@Nullable String modelName) {
		PushListContext result = context.getList();
		if ((moduleName != null) || (queryName != null) || (documentName != null) || (modelName != null) || (result == null)) {
			result = new PushListContext();
			result.setModuleName((moduleName == null) ? Objects.requireNonNull(context.getModuleName(), "The context has no module") : moduleName);
			result.setQueryName(queryName);
			result.setDocumentName((documentName == null) && (queryName == null) ? context.getDocumentName() : documentName);
			result.setModelName(modelName);
		}
		return result;
	}

	/**
	 * Starts the {@value AgentToolNames#QUERY} tool's arguments for a list: a list of a document's default query names the document
	 * as its query (ContextualExecutor.newContext), and is passed as the document; a list of a model is passed as its
	 * document and model, as the menu names it.
	 *
	 * @param customer the customer whose module the list is in; never {@code null}
	 * @param push the list; never {@code null}
	 * @return a new mutable map; never {@code null}
	 */
	static @Nonnull Map<String, Object> queryArguments(@Nonnull Customer customer, @Nonnull PushListContext push) {
		String moduleName = Objects.requireNonNull(push.getModuleName());
		String modelName = push.getModelName();
		Map<String, Object> result = new LinkedHashMap<>();
		result.put(AgentToolNames.MODULE_KEY, moduleName);
		if (modelName == null) {
			String queryName = Objects.requireNonNull(push.getQueryName());
			result.put((customer.getModule(moduleName).getMetaDataQuery(queryName) == null) ? AgentToolNames.DOCUMENT_KEY : AgentToolNames.QUERY, queryName);
		}
		else {
			result.put(AgentToolNames.DOCUMENT_KEY, Objects.requireNonNull(push.getDocumentName()));
			result.put(AgentToolNames.MODEL_KEY, modelName);
		}
		result.put(AgentToolNames.LIMIT_KEY, Integer.valueOf(AgentToolNames.MAX_QUERY_LIMIT));
		return result;
	}

	/**
	 * Indicates whether an attribute type holds text, which a list filter takes as it is written.
	 *
	 * @param type the type; never {@code null}
	 * @return {@code true} for text, memo, markup, colour and id
	 */
	static boolean isText(@Nonnull AttributeType type) {
		return switch (type) {
			case text, memo, markup, colour, id -> true;
			default -> false;
		};
	}

	/**
	 * Builds one filter term, as the agent tools take it.
	 *
	 * @param column the column's binding; never {@code null}
	 * @param op the operator's code; never {@code null}
	 * @param value the value, as the agent tools take it, or {@code null} for an operator that takes none
	 * @return a new term; never {@code null}
	 */
	static @Nonnull Map<String, Object> filterTerm(@Nonnull String column, @Nonnull String op, @Nullable Object value) {
		Map<String, Object> result = new LinkedHashMap<>();
		result.put(AgentToolNames.BINDING_KEY, column);
		result.put(AgentToolNames.OP_KEY, op);
		if (value != null) {
			result.put(AgentToolNames.VALUE_KEY, value);
		}
		return result;
	}

	/**
	 * Returns the codes of the options a value names by code or label; exactly one names an option.
	 *
	 * @param options the options, each with its code and description; never {@code null}
	 * @param value the code or label; never {@code null}
	 * @param match {@link Match#code} or {@link Match#label}; never {@code null}
	 * @return the codes of the options that have it; never {@code null}
	 */
	static @Nonnull List<String> optionCodes(@Nonnull List<Map<String, Object>> options, @Nonnull String value, @Nonnull Match match) {
		String key = (match == Match.code) ? AgentToolNames.CODE_KEY : AgentToolNames.DESCRIPTION_KEY;
		List<String> result = new ArrayList<>();
		for (Map<String, Object> option : options) {
			if (value.equals(option.get(key))) {
				result.add((String) option.get(AgentToolNames.CODE_KEY));
			}
		}
		return result;
	}

	/**
	 * Says why a value names no single option, for a caller's failure.
	 *
	 * @param binding the binding; never {@code null}
	 * @param matches how many options the value names, not 1
	 * @param value the code or label; never {@code null}
	 * @param match {@link Match#code} or {@link Match#label}; never {@code null}
	 * @return why; never {@code null}
	 */
	static @Nonnull String noSingleOption(@Nonnull String binding, int matches, @Nonnull String value, @Nonnull Match match) {
		return String.format("[%s] has %s option with the %s '%s'", binding, (matches == 0) ? "no" : "more than one", match, value);
	}

	/**
	 * Reads a classpath resource, the file an {@code <upload/>} names, from the test JVM's classpath as the browser
	 * executors find it.
	 *
	 * @param resource the resource path; never {@code null}
	 * @return the file's bytes; never {@code null}
	 * @throws MetaDataException if it is not on the classpath or cannot be read
	 */
	static @Nonnull byte[] classpathFile(@Nonnull String resource) {
		try (InputStream in = Thread.currentThread().getContextClassLoader().getResourceAsStream(resource)) {
			if (in == null) {
				throw new MetaDataException("<upload /> file " + resource + " is not on the test classpath");
			}
			return in.readAllBytes();
		}
		catch (IOException e) {
			throw new MetaDataException("<upload /> file " + resource + " cannot be read", e);
		}
	}
}
