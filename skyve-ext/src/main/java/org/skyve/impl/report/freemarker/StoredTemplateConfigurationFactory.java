package org.skyve.impl.report.freemarker;

import java.io.IOException;

import freemarker.cache.TemplateConfigurationFactory;
import freemarker.cache.TemplateLoader;
import freemarker.core.TemplateConfiguration;
import freemarker.template.Configuration;
import freemarker.template.Template;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Marks the templates stored as data in <code>admin.ReportTemplate</code> rows, so that directives evaluate their
 * expressions in the data mode (see {@link #isStored(Template)}). Project template files on the classpath are not marked.
 *
 * <p>FreeMarker hands the factory the source wrapped by its <code>MultiTemplateLoader</code>, which cannot be unwrapped,
 * so the factory asks the datastore loader again. A string template with the name of a stored template is marked too,
 * which errs on the safe side.
 */
final class StoredTemplateConfigurationFactory extends TemplateConfigurationFactory {
	/**
	 * The custom attribute set to {@link Boolean#TRUE} on a stored template.
	 */
	static final String STORED_ATTRIBUTE = "skyve.storedTemplate";

	private final TemplateLoader storedLoader;
	private final TemplateConfiguration stored = new TemplateConfiguration();

	/**
	 * Creates the factory.
	 *
	 * @param storedLoader	The loader of the templates stored as data.
	 */
	StoredTemplateConfigurationFactory(@Nonnull TemplateLoader storedLoader) {
		this.storedLoader = storedLoader;
		stored.setCustomAttribute(STORED_ATTRIBUTE, Boolean.TRUE);
	}

	/**
	 * Returns the configuration that marks a template as stored when the stored loader finds the source name.
	 *
	 * @return	The marking configuration, or {@code null} for a template that is not stored.
	 * @throws IOException	When the stored templates cannot be read.
	 */
	@Override
	public @Nullable TemplateConfiguration get(@SuppressWarnings("null") @Nonnull String sourceName,
												@SuppressWarnings("null") @Nonnull Object templateSource)
	throws IOException {
		return (storedLoader.findTemplateSource(sourceName) == null) ? null : stored;
	}

	/**
	 * Sets the configuration as the parent of the marking configuration.
	 */
	@Override
	protected void setConfigurationOfChildren(@SuppressWarnings("null") @Nonnull Configuration cfg) {
		stored.setParentConfiguration(cfg);
	}

	/**
	 * Determines whether a template was loaded from an <code>admin.ReportTemplate</code> row.
	 *
	 * @param template	The template, or {@code null}.
	 * @return	{@code true} when the template is marked as stored.
	 */
	static boolean isStored(@Nullable Template template) {
		return (template != null) && Boolean.TRUE.equals(template.getCustomAttribute(STORED_ATTRIBUTE));
	}
}
