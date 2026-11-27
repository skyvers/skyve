package org.skyve.impl.web.service.smartclient;

import org.skyve.metadata.view.TextOutput.Sanitisation;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

class ViewFormat {
	private String format;
	private boolean escape;
	private Sanitisation sanitise;
	private boolean markup;
	
	/**
	 * Creates a format for a view value template.
	 *
	 * @param format the value template
	 * @param escape whether the server escapes the substituted values for HTML
	 * @param sanitise the sanitisation policy for the substituted values, if any
	 * @param markup whether the client shows the formatted value as markup; {@code false} when it shows it as text
	 */
	ViewFormat(@Nonnull String format, boolean escape, @Nullable Sanitisation sanitise, boolean markup) {
		this.format = format;
		this.escape = escape;
		this.sanitise = sanitise;
		this.markup = markup;
	}
	
	@Nonnull String getFormat() {
		return format;
	}
	
	boolean isEscape() {
		return escape;
	}
	
	@Nullable Sanitisation getSanitise() {
		return sanitise;
	}

	/**
	 * Indicates whether the client shows the formatted value as markup rather than as text.
	 *
	 * @return {@code true} when the substituted values should stay sanitised HTML
	 */
	boolean isMarkup() {
		return markup;
	}
}
