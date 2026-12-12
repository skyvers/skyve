package org.skyve.impl.report.freemarker;

import java.io.IOException;
import java.io.Reader;
import java.util.Arrays;
import java.util.Objects;

import freemarker.cache.TemplateLoader;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Finds a template in each of its loaders in turn, as FreeMarker's <code>MultiTemplateLoader</code> does, and records
 * in the template source which loader found it, so that {@link StoredTemplateConfigurationFactory} can tell a project
 * template from one stored as data by the source FreeMarker actually loads, never by a second lookup.
 */
final class SkyveTemplateLoader implements TemplateLoader {
	/**
	 * A template source and the loader that found it.
	 *
	 * @param loader	The loader that found the source.
	 * @param source	The loader's own source.
	 * @param project	{@code true} when the loader is a project loader, not the loader of templates stored as data.
	 */
	record Source(@Nonnull TemplateLoader loader, @Nonnull Object source, boolean project) {
		/**
		 * Returns the loader's source, for diagnostics.
		 */
		@Override
		public @Nonnull String toString() {
			return source.toString();
		}
	}

	private final TemplateLoader[] loaders;
	private final @Nullable TemplateLoader storedLoader;

	/**
	 * Creates the loader.
	 *
	 * @param loaders	The loaders, in the order a template is looked for; one of them may be the stored loader.
	 * @param storedLoader	The loader of the templates stored as data, or {@code null} when every loader is a project
	 * 						loader; every other loader is a project loader.
	 */
	SkyveTemplateLoader(@Nonnull TemplateLoader[] loaders, @Nullable TemplateLoader storedLoader) {
		this.loaders = loaders.clone();
		this.storedLoader = storedLoader;
	}

	/**
	 * Finds the template in the first loader that has it.
	 *
	 * @return	The source, recording the loader that found it, or {@code null} when no loader has the template.
	 * @throws IOException	When a loader cannot be read.
	 */
	@Override
	public @Nullable Object findTemplateSource(@SuppressWarnings("null") @Nonnull String name) throws IOException {
		for (TemplateLoader loader : loaders) {
			Object source = loader.findTemplateSource(name);
			if (source != null) {
				return new Source(loader, source, loader != storedLoader);
			}
		}
		return null;
	}

	/**
	 * Asks the loader that found the source.
	 */
	@Override
	public long getLastModified(@SuppressWarnings("null") @Nonnull Object templateSource) {
		Source source = (Source) templateSource;
		return source.loader().getLastModified(source.source());
	}

	/**
	 * Asks the loader that found the source.
	 *
	 * @throws IOException	When the template cannot be read.
	 */
	@Override
	@SuppressWarnings("resource") // FreeMarker closes the reader it asks for
	public @Nonnull Reader getReader(@SuppressWarnings("null") @Nonnull Object templateSource,
										@SuppressWarnings("null") @Nonnull String encoding)
	throws IOException {
		Source source = (Source) templateSource;
		return Objects.requireNonNull(source.loader().getReader(source.source(), encoding));
	}

	/**
	 * Asks the loader that found the source.
	 *
	 * @throws IOException	When the source cannot be closed.
	 */
	@Override
	public void closeTemplateSource(@SuppressWarnings("null") @Nonnull Object templateSource) throws IOException {
		Source source = (Source) templateSource;
		source.loader().closeTemplateSource(source.source());
	}

	/**
	 * Lists the loaders, for the message of a template that is not found.
	 */
	@Override
	public @Nonnull String toString() {
		return "SkyveTemplateLoader" + Arrays.toString(loaders);
	}
}
