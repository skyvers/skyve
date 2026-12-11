package org.skyve.impl.report.freemarker;

import freemarker.cache.TemplateConfigurationFactory;
import freemarker.core.TemplateConfiguration;
import freemarker.template.Configuration;
import freemarker.template.Template;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Tells project templates from the templates stored as data in <code>admin.ReportTemplate</code> rows, so that
 * directives evaluate the expressions of stored templates in the data mode (see {@link #isStored(Template)}).
 *
 * <p>It fails safe: it marks a template as a project template, with an object that a template cannot produce, only when
 * the source FreeMarker loaded it from was found by a project loader of {@link SkyveTemplateLoader}, and every other
 * template counts as stored. A stored template can set the marking
 * attribute in its <code>#ftl</code> header, and FreeMarker keeps a value that a template sets itself, but such a value
 * is a literal, never the marking object, so the template still counts as stored. A template made in any other way
 * (<code>?interpret</code>, say) is not marked either.
 *
 * <p>The decision rests on the loaded source alone, never on a second lookup, so a stored row that changes while it is
 * loaded cannot be taken for a project template.
 */
final class StoredTemplateConfigurationFactory extends TemplateConfigurationFactory {
	/**
	 * The custom attribute that marks a project template.
	 */
	static final String PROJECT_ATTRIBUTE = "skyve.projectTemplate";

	/**
	 * The value of {@link #PROJECT_ATTRIBUTE} on a project template, compared by identity.
	 */
	static final Object PROJECT = new Object();

	private final TemplateConfiguration projectConfiguration = new TemplateConfiguration();

	/**
	 * Creates the factory.
	 */
	StoredTemplateConfigurationFactory() {
		projectConfiguration.setCustomAttribute(PROJECT_ATTRIBUTE, PROJECT);
	}

	/**
	 * Returns the configuration that marks a template as a project template when a project loader of
	 * {@link SkyveTemplateLoader} found its source.
	 *
	 * @return	The marking configuration, or {@code null} for any other template.
	 */
	@Override
	public @Nullable TemplateConfiguration get(@SuppressWarnings("null") @Nonnull String sourceName,
												@SuppressWarnings("null") @Nonnull Object templateSource) {
		return ((templateSource instanceof SkyveTemplateLoader.Source source) && source.project()) ? projectConfiguration : null;
	}

	/**
	 * Sets the configuration as the parent of the marking configuration.
	 */
	@Override
	protected void setConfigurationOfChildren(@SuppressWarnings("null") @Nonnull Configuration cfg) {
		projectConfiguration.setParentConfiguration(cfg);
	}

	/**
	 * Determines whether a template is to be treated as stored as data: any template not marked as a project template.
	 *
	 * @param template	The template, or {@code null}.
	 * @return	{@code false} only for a template that this factory marked as a project template.
	 */
	static boolean isStored(@Nullable Template template) {
		return (template == null) || (template.getCustomAttribute(PROJECT_ATTRIBUTE) != PROJECT);
	}
}
