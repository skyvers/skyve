package org.skyve.metadata.model.document.fluent;

import org.skyve.impl.metadata.model.document.AbstractInverse;

import jakarta.annotation.Nonnull;

/**
 * Provides a fluent builder for FluentInverse metadata.
 */
public abstract class FluentInverse<T extends FluentInverse<T>> extends FluentAttribute<T> {
	/**
	 * Creates a fluent builder instance.
	 */
	protected FluentInverse() {
		// nothing to see
	}
	
	/**
	 * Copies inverse relationship metadata, including cascade semantics.
	 */
	@SuppressWarnings("unchecked")
	protected @Nonnull T from(@Nonnull AbstractInverse inverse) {
		super.from(inverse);
		documentName(inverse.getDocumentName());
		referenceName(inverse.getReferenceName());
		cascade(Boolean.TRUE.equals(inverse.getCascade()));
		return (T) this;
	}
	
	/**
	 * Updates metadata on this fluent builder.
	 */
	@SuppressWarnings("unchecked")
	public @Nonnull T documentName(@Nonnull String documentName) {
		get().setDocumentName(documentName);
		return (T) this;
	}

	/**
	 * Sets the name of the reference in the related document that this inverse is the other side of.
	 *
	 * <p>Side effects: sets the inverse's reference name; its document name is left as it is.
	 *
	 * @param referenceName the name of the association or collection in the related document
	 * @return this builder
	 */
	@SuppressWarnings("unchecked")
	public @Nonnull T referenceName(@Nonnull String referenceName) {
		get().setReferenceName(referenceName);
		return (T) this;
	}

	/**
	 * Updates metadata on this fluent builder.
	 */
	@SuppressWarnings("unchecked")
	public @Nonnull T cascade(boolean cascade) {
		get().setCascade(cascade ? Boolean.TRUE : Boolean.FALSE);
		return (T) this;
	}

	@Override
	public abstract @Nonnull AbstractInverse get();
}
