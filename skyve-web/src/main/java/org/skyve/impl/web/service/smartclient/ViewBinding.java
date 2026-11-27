package org.skyve.impl.web.service.smartclient;

import org.skyve.metadata.view.TextOutput.Sanitisation;

import jakarta.annotation.Nullable;

/**
 * Implements internal web-module behavior for this Skyve runtime concern.
 */
public class ViewBinding {
	private boolean mutable = false;
	private boolean escape = false;
	private Sanitisation sanitise;
	private boolean instantiate; // Call BindUtil.instantiateAndGet()
	private boolean markup; // The client shows the value as markup, not as text
	
	/**
	 * Creates a view binding state used while collecting widget binding behaviour.
	 *
	 * @param mutable Whether the binding can be written during apply operations.
	 * @param escape Whether the value should be escaped before rendering.
	 * @param sanitise The sanitisation level to apply, if any.
	 * @param instantiate Whether missing binding paths should be instantiated.
	 * @param markup Whether the client shows the value as markup rather than as text.
	 */
	ViewBinding(boolean mutable, boolean escape, @Nullable Sanitisation sanitise, boolean instantiate, boolean markup) {
		this.mutable = mutable;
		this.escape = escape;
		this.sanitise = sanitise;
		this.instantiate = instantiate;
		this.markup = markup;
	}
	
	/**
	 * Merges binding flags from another binding declaration.
	 *
	 * <p>Merge rules are monotonic: boolean flags are promoted by true values,
	 * and sanitisation adopts the highest ordinal level.
	 *
	 * @param mutable Incoming mutable flag.
	 * @param escape Incoming escape flag.
	 * @param sanitise Incoming sanitisation level.
	 * @param instantiate Incoming instantiate flag.
	 * @param markup Incoming markup flag.
	 */
	void merge(@SuppressWarnings("hiding") boolean mutable,
				@SuppressWarnings("hiding") boolean escape,
				@SuppressWarnings("hiding") @Nullable Sanitisation sanitise,
				@SuppressWarnings("hiding") boolean instantiate,
				@SuppressWarnings("hiding") boolean markup) {
		// Set mutable - true trumps false
		if (mutable && (! this.mutable)) {
			this.mutable = mutable;
		}

		// Set escape - true trumps false
		if (escape && (! this.escape)) {
			this.escape = escape;
		}
		
		// Set sanitise - higher ordinal trumps lower
		if (sanitise != null) {
			if (this.sanitise == null) {
				this.sanitise = sanitise;
			}
			else if (sanitise.ordinal() > this.sanitise.ordinal()) {
				this.sanitise = sanitise;
			}
		}
		
		// Set instantiate - true trumps false
		if (instantiate && (! this.instantiate)) {
			this.instantiate = instantiate;
		}

		// Set markup - true trumps false, so a value shown as markup anywhere stays sanitised HTML
		if (markup && (! this.markup)) {
			this.markup = markup;
		}
	}
	
	/**
	 * Indicates whether this binding participates in mutable apply operations.
	 */
	public boolean isMutable() {
		return mutable;
	}
	
	/**
	 * Indicates whether this binding should be escaped before render.
	 */
	public boolean isEscape() {
		return escape;
	}
	
	/**
	 * Returns the configured sanitisation policy for this binding.
	 */
	public @Nullable Sanitisation getSanitise() {
		return sanitise;
	}

	/**
	 * Indicates whether missing intermediate bindings should be instantiated during resolution.
	 */
	public boolean isInstantiate() {
		return instantiate;
	}

	/**
	 * Indicates whether the client shows the value as markup rather than as text.
	 */
	public boolean isMarkup() {
		return markup;
	}
}
