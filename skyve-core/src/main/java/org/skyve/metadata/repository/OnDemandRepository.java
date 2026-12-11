package org.skyve.metadata.repository;

import org.skyve.impl.metadata.repository.behaviour.ActionMetaData;
import org.skyve.impl.metadata.repository.behaviour.BizletMetaData;
import org.skyve.impl.metadata.repository.customer.CustomerMetaData;
import org.skyve.impl.metadata.repository.document.DocumentMetaData;
import org.skyve.impl.metadata.repository.module.ModuleMetaData;
import org.skyve.impl.metadata.repository.router.Router;
import org.skyve.impl.metadata.repository.task.TaskMetaData;
import org.skyve.impl.metadata.repository.view.ViewMetaData;
import org.skyve.metadata.model.document.ModuleDocument;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * SPI for lazy, on-demand loading of raw metadata artefacts from the backing store
 * (file system, database, classpath, etc.).
 *
 * <p>An {@code OnDemandRepository} is the read side of the metadata store abstraction.
 * Implementations load each artefact type on demand and report its last-modified
 * timestamp so the caching layer ({@link CachedRepository}) can decide whether a
 * reload is necessary.
 *
 * <p>{@code load*} methods return fully-parsed (but not yet resolved) raw metadata
 * objects that the {@link MutableRepository} then converts to the runtime representation,
 * or {@code null} when the backing store has no artefact for the requested key.
 *
 * @see MutableRepository
 * @see CachedRepository
 */
public interface OnDemandRepository {
	/**
	 * Populates the repository's internal key set with all known artefact identifiers
	 * (customer names, module names, document names, view names, etc.) so that
	 * {@link CachedRepository} can enumerate available artefacts without loading each one.
	 *
	 * <p>Implementations typically scan a directory structure, database table, or
	 * manifest file.
	 */
	void populateKeys();

	/**
	 * Loads and returns the router metadata.
	 *
	 * @return the parsed router, or {@code null} when no router is available
	 */
	@Nullable Router loadRouter();

	/**
	 * Loads and returns the customer metadata for {@code customerName}.
	 *
	 * @param customerName the customer name; must not be {@code null}
	 * @return the parsed customer metadata, or {@code null} when no customer is available
	 */
	@Nullable CustomerMetaData loadCustomer(@Nonnull String customerName);

	/**
	 * Loads and returns the module metadata for {@code moduleName}, optionally scoped
	 * to a specific customer for customer-overridden modules.
	 *
	 * @param customerName the customer name, or {@code null} for the default module
	 * @param moduleName   the module name; must not be {@code null}
	 * @return the parsed module metadata, or {@code null} when no module is available
	 */
	@Nullable ModuleMetaData loadModule(@Nullable String customerName, @Nonnull String moduleName);

	/**
	 * Loads and returns the document metadata for {@code documentName} within the
	 * given module.
	 *
	 * @param customerName the customer name, or {@code null} for the default document
	 * @param moduleName   the module name; must not be {@code null}
	 * @param documentName the document name; must not be {@code null}
	 * @return the parsed document metadata, or {@code null} when no document is available
	 */
	@Nullable DocumentMetaData loadDocument(@Nullable String customerName, @Nonnull String moduleName, @Nonnull String documentName);

	/**
	 * Loads and returns the document metadata for the referenced document; a typed shortcut for
	 * {@link #loadDocument(String, String, String)}.
	 *
	 * @param customerName the customer name, or {@code null} for the default document
	 * @param document     the compile-time document reference; must not be {@code null}
	 * @return the parsed document metadata, or {@code null} when no document is available
	 */
	default @Nullable DocumentMetaData loadDocument(@Nullable String customerName, @Nonnull ModuleDocument document) {
		return loadDocument(customerName, document.moduleName(), document.documentName());
	}

	/**
	 * Loads and returns the view metadata for {@code viewName} on the given document,
	 * optionally scoped to a specific UX/UI variant.
	 *
	 * @param customerName the customer name, or {@code null} for the default view
	 * @param moduleName   the module name; must not be {@code null}
	 * @param documentName the document name; must not be {@code null}
	 * @param uxui         the UX/UI variant such as {@code "desktop"} or {@code "responsive"},
	 *                     or {@code null} for the default variant
	 * @param viewName     the view name; must not be {@code null}
	 * @return the parsed view metadata, or {@code null} when no view is available
	 */
	@Nullable ViewMetaData loadView(@Nullable String customerName, @Nonnull String moduleName, @Nonnull String documentName, @Nullable String uxui, @Nonnull String viewName);

	/**
	 * Loads and returns the view metadata for {@code viewName} on the given document,
	 * optionally scoped to a specific UX/UI variant; a typed shortcut for
	 * {@link #loadView(String, String, String, String, String)}.
	 *
	 * @param customerName the customer name, or {@code null} for the default view
	 * @param document     the compile-time document reference; must not be {@code null}
	 * @param uxui         the UX/UI variant such as {@code "desktop"} or {@code "responsive"},
	 *                     or {@code null} for the default variant
	 * @param viewName     the view name; must not be {@code null}
	 * @return the parsed view metadata, or {@code null} when no view is available
	 */
	default @Nullable ViewMetaData loadView(@Nullable String customerName, @Nonnull ModuleDocument document, @Nullable String uxui, @Nonnull String viewName) {
		return loadView(customerName, document.moduleName(), document.documentName(), uxui, viewName);
	}

	/**
	 * Loads and returns the action metadata for {@code actionName} on the given document.
	 *
	 * @param customerName the customer name, or {@code null} for the default action
	 * @param moduleName   the module name; must not be {@code null}
	 * @param documentName the document name; must not be {@code null}
	 * @param actionName   the action name; must not be {@code null}
	 * @return the parsed action metadata, or {@code null} when no action is available
	 */
	@Nullable ActionMetaData loadMetaDataAction(@Nullable String customerName, @Nonnull String moduleName, @Nonnull String documentName, @Nonnull String actionName);

	/**
	 * Loads and returns the action metadata for {@code actionName} on the given document; a typed shortcut for
	 * {@link #loadMetaDataAction(String, String, String, String)}.
	 *
	 * @param customerName the customer name, or {@code null} for the default action
	 * @param document     the compile-time document reference; must not be {@code null}
	 * @param actionName   the action name; must not be {@code null}
	 * @return the parsed action metadata, or {@code null} when no action is available
	 */
	default @Nullable ActionMetaData loadMetaDataAction(@Nullable String customerName, @Nonnull ModuleDocument document, @Nonnull String actionName) {
		return loadMetaDataAction(customerName, document.moduleName(), document.documentName(), actionName);
	}

	/**
	 * Loads and returns a module's agent task, from {@code modules/<module>/tasks/<taskName>.xml}, or with a customer
	 * from {@code customers/<customer>/modules/<module>/tasks/<taskName>.xml}.
	 *
	 * <p>This default loads none, so that a repository written before agent tasks compiles and has no tasks.
	 *
	 * @param customerName the customer name, or {@code null} for the module's own task
	 * @param moduleName   the module name; must not be {@code null}
	 * @param taskName     the task name, which is its file's name; must not be {@code null}
	 * @return the parsed task, or {@code null} when this repository loads no task files
	 * @throws org.skyve.metadata.MetaDataException if the file cannot be read, is not valid against {@code task.xsd},
	 * 			or names a task other than its file
	 * @since 12.0
	 */
	default @Nullable TaskMetaData loadTask(@Nullable String customerName, @Nonnull String moduleName, @Nonnull String taskName) {
		return null;
	}

	/**
	 * Loads and returns the bizlet metadata for the given document.
	 *
	 * @param customerName the customer name, or {@code null} for the default bizlet
	 * @param moduleName   the module name; must not be {@code null}
	 * @param documentName the document name; must not be {@code null}
	 * @return the parsed bizlet metadata, or {@code null} when no bizlet is available
	 */
	@Nullable BizletMetaData loadMetaDataBizlet(@Nullable String customerName, @Nonnull String moduleName, @Nonnull String documentName);

	/**
	 * Loads and returns the bizlet metadata for the given document; a typed shortcut for
	 * {@link #loadMetaDataBizlet(String, String, String)}.
	 *
	 * @param customerName the customer name, or {@code null} for the default bizlet
	 * @param document     the compile-time document reference; must not be {@code null}
	 * @return the parsed bizlet metadata, or {@code null} when no bizlet is available
	 */
	default @Nullable BizletMetaData loadMetaDataBizlet(@Nullable String customerName, @Nonnull ModuleDocument document) {
		return loadMetaDataBizlet(customerName, document.moduleName(), document.documentName());
	}

	/**
	 * Returns the last-modified timestamp of the router source, in milliseconds since
	 * the epoch.
	 *
	 * @return last-modified time, or {@code Long.MIN_VALUE} if not available
	 */
	long routerLastModifiedMillis();

	/**
	 * Returns the last-modified timestamp of the customer source for
	 * {@code customerName}, in milliseconds since the epoch.
	 *
	 * @param customerName the customer name; must not be {@code null}
	 * @return last-modified time, or {@code Long.MIN_VALUE} if not available
	 */
	long customerLastModifiedMillis(@Nonnull String customerName);

	/**
	 * Returns the last-modified timestamp of the module source for
	 * {@code moduleName}, in milliseconds since the epoch.
	 *
	 * @param customerName the customer name, or {@code null} for the default module
	 * @param moduleName   the module name; must not be {@code null}
	 * @return last-modified time, or {@code Long.MIN_VALUE} if not available
	 */
	long moduleLastModifiedMillis(@Nullable String customerName, @Nonnull String moduleName);

	/**
	 * Returns the last-modified timestamp of the document source for
	 * {@code documentName} within the given module, in milliseconds since the epoch.
	 *
	 * @param customerName the customer name, or {@code null} for the default document
	 * @param moduleName   the module name; must not be {@code null}
	 * @param documentName the document name; must not be {@code null}
	 * @return last-modified time, or {@code Long.MIN_VALUE} if not available
	 */
	long documentLastModifiedMillis(@Nullable String customerName, @Nonnull String moduleName, @Nonnull String documentName);

	/**
	 * Returns the last-modified timestamp of the document source for
	 * the referenced document, in milliseconds since the epoch; a typed shortcut for
	 * {@link #documentLastModifiedMillis(String, String, String)}.
	 *
	 * @param customerName the customer name, or {@code null} for the default document
	 * @param document     the compile-time document reference; must not be {@code null}
	 * @return last-modified time, or {@code Long.MIN_VALUE} if not available
	 */
	default long documentLastModifiedMillis(@Nullable String customerName, @Nonnull ModuleDocument document) {
		return documentLastModifiedMillis(customerName, document.moduleName(), document.documentName());
	}

	/**
	 * Returns the last-modified timestamp of the view source for {@code viewName}
	 * on the given document, in milliseconds since the epoch.
	 *
	 * @param customerName the customer name, or {@code null} for the default view
	 * @param moduleName   the module name; must not be {@code null}
	 * @param documentName the document name; must not be {@code null}
	 * @param uxui         the UX/UI variant, or {@code null} for the default variant
	 * @param viewName     the view name; must not be {@code null}
	 * @return last-modified time, or {@code Long.MIN_VALUE} if not available
	 */
	long viewLastModifiedMillis(@Nullable String customerName, @Nonnull String moduleName, @Nonnull String documentName, @Nullable String uxui, @Nonnull String viewName);

	/**
	 * Returns the last-modified timestamp of the view source for {@code viewName}
	 * on the given document, in milliseconds since the epoch; a typed shortcut for
	 * {@link #viewLastModifiedMillis(String, String, String, String, String)}.
	 *
	 * @param customerName the customer name, or {@code null} for the default view
	 * @param document     the compile-time document reference; must not be {@code null}
	 * @param uxui         the UX/UI variant, or {@code null} for the default variant
	 * @param viewName     the view name; must not be {@code null}
	 * @return last-modified time, or {@code Long.MIN_VALUE} if not available
	 */
	default long viewLastModifiedMillis(@Nullable String customerName, @Nonnull ModuleDocument document, @Nullable String uxui, @Nonnull String viewName) {
		return viewLastModifiedMillis(customerName, document.moduleName(), document.documentName(), uxui, viewName);
	}

	/**
	 * Returns the last-modified timestamp of the action source for
	 * {@code actionName} on the given document, in milliseconds since the epoch.
	 *
	 * @param customerName the customer name, or {@code null} for the default action
	 * @param moduleName   the module name; must not be {@code null}
	 * @param documentName the document name; must not be {@code null}
	 * @param actionName   the action name; must not be {@code null}
	 * @return last-modified time, or {@code Long.MIN_VALUE} if not available
	 */
	long metaDataActionLastModifiedMillis(@Nullable String customerName, @Nonnull String moduleName, @Nonnull String documentName, @Nonnull String actionName);

	/**
	 * Returns the last-modified timestamp of the action source for
	 * {@code actionName} on the given document, in milliseconds since the epoch; a typed shortcut for
	 * {@link #metaDataActionLastModifiedMillis(String, String, String, String)}.
	 *
	 * @param customerName the customer name, or {@code null} for the default action
	 * @param document     the compile-time document reference; must not be {@code null}
	 * @param actionName   the action name; must not be {@code null}
	 * @return last-modified time, or {@code Long.MIN_VALUE} if not available
	 */
	default long metaDataActionLastModifiedMillis(@Nullable String customerName, @Nonnull ModuleDocument document, @Nonnull String actionName) {
		return metaDataActionLastModifiedMillis(customerName, document.moduleName(), document.documentName(), actionName);
	}

	/**
	 * Returns when a module's agent task file was last modified, so that dev mode can reload it.
	 *
	 * <p>This default has no file, so dev mode never reloads a task of a repository that does not override it.
	 *
	 * @param customerName the customer name, or {@code null} for the module's own task
	 * @param moduleName   the module name; must not be {@code null}
	 * @param taskName     the task name; must not be {@code null}
	 * @return milliseconds since the epoch, or {@link Long#MIN_VALUE} when there is no such file
	 * @since 12.0
	 */
	default long taskLastModifiedMillis(@Nullable String customerName, @Nonnull String moduleName, @Nonnull String taskName) {
		return Long.MIN_VALUE;
	}

	/**
	 * Returns the last-modified timestamp of the bizlet source for the given
	 * document, in milliseconds since the epoch.
	 *
	 * @param customerName the customer name, or {@code null} for the default bizlet
	 * @param moduleName   the module name; must not be {@code null}
	 * @param documentName the document name; must not be {@code null}
	 * @return last-modified time, or {@code Long.MIN_VALUE} if not available
	 */
	long metaDataBizletLastModifiedMillis(@Nullable String customerName, @Nonnull String moduleName, @Nonnull String documentName);

	/**
	 * Returns the last-modified timestamp of the bizlet source for the given
	 * document, in milliseconds since the epoch; a typed shortcut for
	 * {@link #metaDataBizletLastModifiedMillis(String, String, String)}.
	 *
	 * @param customerName the customer name, or {@code null} for the default bizlet
	 * @param document     the compile-time document reference; must not be {@code null}
	 * @return last-modified time, or {@code Long.MIN_VALUE} if not available
	 */
	default long metaDataBizletLastModifiedMillis(@Nullable String customerName, @Nonnull ModuleDocument document) {
		return metaDataBizletLastModifiedMillis(customerName, document.moduleName(), document.documentName());
	}
}
