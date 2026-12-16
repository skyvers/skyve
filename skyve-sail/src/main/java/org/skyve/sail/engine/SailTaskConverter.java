package org.skyve.sail.engine;

import java.util.ArrayList;
import java.util.List;

import org.skyve.CORE;
import org.skyve.impl.web.service.agent.draft.DraftCall;
import org.skyve.impl.web.service.agent.draft.DraftStep;
import org.skyve.impl.web.service.agent.draft.TaskDraftBuilder;
import org.skyve.metadata.customer.Customer;
import org.skyve.metadata.sail.language.Automation;

import jakarta.annotation.Nonnull;
import jakarta.annotation.Nullable;

/**
 * Converts a SAIL script to task drafts, without running it (plan_agent_mcp_3.md, scope item 17; P20; research R5.4):
 * each step becomes the calls the engine executor ({@link SailEngineExecutor}) makes for it, carries nothing (a check,
 * a login, a context step, a tab), or cannot cross (a step a task cannot take, such as a browser-only navigation, or
 * whose value only a run would know). The calls are {@link org.skyve.impl.web.service.agent.draft.DraftCall}s that are
 * not answered, and a step that cannot cross is a
 * {@link org.skyve.impl.web.service.agent.draft.DraftUnresolved}, which the task draft builder writes as an
 * {@code <unresolved>} element that the validator refuses in every runnable task. The executor is the oracle: a test
 * runs the kitchen-sink and converters scripts through it and asserts that the calls are the same, with each difference
 * named.
 *
 * <p>The converter writes only the plan's statements (decision 44): a SAIL step name reaches a draft only as the name of
 * an {@code <unresolved>} step. It never writes a literal bizId as a value a run would know: a record a lookup, list or
 * grid row found by text, the row a grid's New made, and a value a {@code captureValue} kept are
 * {@code DraftCall.answerOf(n)} of the call whose answer gives it, with the text that chose it in the call's
 * {@code shown}. A value with {@code {run}} or a {@code {var:x}} the script does not capture is kept as written, as a
 * candidate input. A value typed as display text is typed with the attribute's converter as the executor types it
 * ({@link DisplayText}), so a number typed with more places than its converter shows is the number as shown, as a
 * browser stores it; the report says so.
 *
 * <p>Each part's steps are then drafted ({@link TaskDraftBuilder}, with no saver, named from the part): the draft's XML is
 * a task document holding an {@code <unresolved>} element for each step that cannot cross (and for any call the
 * builder has no statement for), which the validator refuses until it is written or removed; a literal bizId a script
 * opens becomes an input, and a typed value a candidate input bound to the attribute it sets.
 *
 * <p>The unit of a draft is a part of the script: an interaction with its before and after steps, or the automation's
 * before or after steps. The converter follows the contexts across the whole automation as the executor does, but a
 * step in a conversation another part opened, or using a value another part captured, cannot cross: a task opens its
 * own records.
 *
 * <p>Threading: stateless; each call converts on the calling thread, which must have a user of the customer
 * ({@code CORE.getUser()}), as the executor's thread has, since a list's driving document is resolved as the executor
 * resolves it.
 */
public final class SailTaskConverter {
	/**
	 * Prevents instances.
	 */
	private SailTaskConverter() {
	}

	/**
	 * Converts an automation, part by part.
	 *
	 * <p>Complexity: O(s) in the automation's steps, each reading the metadata of its view, plus the task draft
	 * builder's pass over each part's steps.
	 *
	 * @param customer the customer whose metadata types the values and finds the documents and views; never
	 * 			{@code null}
	 * @param automation the automation, as {@code XMLMetaData.unmarshalSAILScenarioString} reads it; never
	 * 			{@code null}
	 * @return the parts: the automation's before steps if it has any, each interaction, then its after steps if it has
	 * 			any; each with its task draft, or none when no call of the part names a module; never {@code null}
	 * @throws IllegalArgumentException if the thread's user is not of the customer
	 */
	public static @Nonnull List<SailConversion> convert(@Nonnull Customer customer, @Nonnull Automation automation) {
		String customerName = customer.getName();
		String userCustomerName = CORE.getUser().getCustomerName();
		if (! customerName.equals(userCustomerName)) {
			throw new IllegalArgumentException("The SAIL converter converts for customer " + customerName +
												" on a thread whose user is of customer " + userCustomerName);
		}
		List<SailConversion> parts = new SailStepMapper(customer).convert(automation);
		List<SailConversion> result = new ArrayList<>(parts.size());
		for (SailConversion part : parts) {
			String name = part.name();
			List<DraftStep> steps = part.steps();
			result.add(new SailConversion(name,
											steps,
											part.report(),
											namesAModule(steps) ? TaskDraftBuilder.build(customer, null, taskName(name), steps) : null));
		}
		return result;
	}

	/**
	 * Indicates whether a call of the steps names a module, which a task draft needs.
	 *
	 * @param steps the draft steps; never {@code null}
	 * @return {@code true} if one does
	 */
	private static boolean namesAModule(@Nonnull List<DraftStep> steps) {
		for (DraftStep step : steps) {
			if ((step instanceof DraftCall call) && (call.module() != null)) {
				return true;
			}
		}
		return false;
	}

	/**
	 * Returns a task name made of a part's name: its words, each from a capital, with what is not a letter or digit
	 * left out, so "Lookup values: zoom and delete" is {@code LookupValuesZoomAndDelete}.
	 *
	 * @param partName the part's name; never {@code null}
	 * @return the name, or {@code null} for the builder to derive one when the part's name does not start with a letter
	 */
	static @Nullable String taskName(@Nonnull String partName) {
		StringBuilder result = new StringBuilder(partName.length());
		boolean capital = true;
		for (int i = 0, l = partName.length(); i < l; i++) {
			char c = partName.charAt(i);
			if (Character.isLetterOrDigit(c) && (c < 128)) {
				result.append(capital ? Character.toUpperCase(c) : c);
				capital = false;
			}
			else {
				capital = true;
			}
		}
		return ((! result.isEmpty()) && Character.isLetter(result.charAt(0))) ? result.toString() : null;
	}
}
