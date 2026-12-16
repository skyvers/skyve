package org.skyve.impl.web.service.agent.draft;

import java.util.List;

import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.user.User;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Builds a task draft from the steps of a session or a script (R5.2's deterministic part): the steps a draft keeps,
 * statements for the calls, values classified against what the answers showed, {@code find} for references, rows as
 * {@code find} with {@code <where>}, same-shaped groups folded into {@code forEach}, the effect and confirmation
 * derived, the saver's own identity replaced by {@code {USERID}}-style expressions, never a literal bizId or a
 * {@code personal} value as a constant; with the decisions and the steps it could not carry.
 *
 * <p>Seam (3c): S7 builds it; the SAIL converter (S8) calls it with the calls it derives from a script.
 *
 * <p>Threading: stateless.
 */
public final class TaskDraftBuilder {
	/**
	 * Prevents instances.
	 */
	private TaskDraftBuilder() {
	}

	/**
	 * Builds a draft.
	 *
	 * @param customer the customer whose metadata types the values and finds the documents; never {@code null}
	 * @param saver the user the draft is for, whose own identity is replaced by expressions, or {@code null} when there
	 * 			is none (a script's conversion)
	 * @param name the task's name, or {@code null} for one the builder derives
	 * @param steps the steps, in order; never {@code null}
	 * @return the draft; never {@code null}
	 */
	public static @Nonnull TaskDraft build(@Nonnull Customer customer,
											@Nullable User saver,
											@Nullable String name,
											@Nonnull List<DraftStep> steps) {
		throw new UnsupportedOperationException("The draft builder is not built yet");
	}
}
