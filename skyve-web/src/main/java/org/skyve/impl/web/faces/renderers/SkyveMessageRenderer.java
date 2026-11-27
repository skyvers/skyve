package org.skyve.impl.web.faces.renderers;

import java.io.IOException;

import org.primefaces.component.message.MessageRenderer;
import org.skyve.metadata.view.TextOutput.Sanitisation;
import org.skyve.util.OWASP;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;
import jakarta.faces.context.ResponseWriter;

/**
 * PrimeFaces message renderer that keeps field-message icon tooltips plain text.
 *
 * <p>PrimeFaces field {@code p:message}, global {@code p:messages}, and
 * {@code p:growl} components consume the same JSF {@code FacesMessage}. This
 * renderer strips markup only at the field-message icon {@code title} attribute
 * boundary, leaving the shared message value available for global message
 * components that intentionally render trusted markup.
 */
public class SkyveMessageRenderer extends MessageRenderer {
	@Override
	protected void encodeIcon(@SuppressWarnings("null") @Nonnull ResponseWriter writer,
								@SuppressWarnings("null") @Nonnull String severity,
								@Nullable String title,
								boolean iconOnly) throws IOException {
		// the title is plain text: PrimeFaces escapes it as an attribute
		super.encodeIcon(writer, severity, iconOnly ? OWASP.unescapeHtmlChars(OWASP.sanitise(Sanitisation.text, title)) : title, iconOnly);
	}
}
